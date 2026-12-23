(ns lesart.core
  "Definitions and references in source code and documents, by reading them.

    (def project (lesart/directory \"path/to/project\"))
    (lesart/uses project \"app.model.Task.run\")
    ;; => [{:path \"tests/test_app.py\" :line 6 :column 14 :in \"test\" …}]

  Nothing is run, built or downloaded. What `task` is in `task.run()` is known
  when the source says so, and else the use is left out. Documents are read when
  asked for, `(directory \"docs\" {:formats documents})`, see `readers`.

  A reader is a map of its `:name`, `:version` and `:extensions`, and `:read`, a
  function of the path and the bytes of one file. It returns the `:ns`, what the
  file is called, an `:error` if there is one, and `:forms` in the order of the
  text, each with

    :kind     :module, :function, :class, :method, :section, :formula …
    :role     what that is in any format, see `lesart.alias/role`
    :name     what it is called in the file, \"Task.run\"
    :text     its source, without that of other forms in it
    :defines  the names that it defines, for all files: #{\"app.model.Task.run\"}
    :uses     the names that it refers to
    :aliases  pairs of what names stand for, see `lesart.alias`

  Readers know nothing of other files, so that each can be read, and its forms be
  kept, on its own. `project` puts them together."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [lesart.alias :as alias]
            [lesart.go :as go]
            [lesart.java :as java]
            [lesart.project :as project]
            [lesart.python :as python]
            [lesart.rust :as rust]
            [lesart.office :as office]
            [lesart.syntax :as syntax]
            [lesart.typescript :as typescript])
  (:import [java.io File]
           [java.nio.file Files]
           [java.util Arrays]))

(set! *warn-on-reflection* true)

(def source "The formats of source code." [:python :typescript :java :go :rust])
(def documents "The formats of documents." [:markdown :office :pdf])

(defn- library
  "A reader that needs libraries which are only there if someone added them."
  [format reader needs]
  (fn [settings]
    ((try (requiring-resolve reader)
          (catch Exception e (throw (ex-info (str "Reading " format " files needs " needs) {:type ::missing-library} e))))
     settings)))

(def ^:private formats
  {:python python/reader :typescript typescript/reader :java java/reader :go go/reader :rust rust/reader
   :office office/reader
   :markdown (library "Markdown" 'lesart.markdown/reader "the libraries of the :markdown alias of lesart")
   :pdf (library "PDF" 'lesart.pdf/reader "org.apache.pdfbox/pdfbox")})

(defn readers
  "The readers of the `:formats`, those of `source` if not given, for the `settings`
  of a project. Of `documents`, :markdown and :pdf need other libraries."
  ([] (readers nil))
  ([{:keys [positions?] names :formats :as settings}]
   (vec (for [format (or names source)]
          ((or (formats format) (throw (ex-info (str "No reader for " format) {:type ::format})))
           (cond-> (get settings format) positions? (assoc :positions? true)))))))

(defn settings
  "What the files of a project say about its names, for `readers`: see
  `lesart.project/settings`."
  [paths read]
  (project/settings paths read))

(defn- reader-of [readers ^String path]
  (let [extension (str/lower-case (subs path (inc (.lastIndexOf path "."))))]
    (some #(when (contains? (:extensions %) extension) %) readers)))

(defn- starts-of-lines ^ints [^String text]
  (int-array (cons 0 (keep-indexed (fn [i c] (when (= \newline c) (inc (long i)))) text))))

(defn- position [^ints starts at]
  (let [found (Arrays/binarySearch starts (int at)) line (if (neg? found) (- (- found) 2) found)]
    {:line (inc line) :column (inc (- (long at) (aget starts line)))}))

(defn- read-one
  "What the reader returns, with lines and columns where there are any: a cell or
  a page has none."
  [reader path ^bytes payload]
  (let [file ((:read reader) path payload)
        starts (delay (starts-of-lines (syntax/decode payload)))
        placed (fn [at] (when at (position @starts at)))]
    (assoc file :format (:name reader)
           :forms (mapv (fn [form]
                          (-> (merge form (placed (:at form)))
                              (dissoc :at)
                              (assoc :references (if-let [references (:references form)]
                                                   (mapv (fn [[at name]] (assoc (placed at) :name name)) references)
                                                   (mapv #(hash-map :name %) (sort (:uses form)))))))
                        (:forms file)))))

(defn project
  "Reads `paths`, relative to the top of a project, of which `(read path)` returns
  the bytes. Returns the `:files` by their paths, and `:unreadable`, those that
  could not be read at all with the reason. Files of other formats are left out.

    :formats    `source` if not given, or `documents`, or any of these, like
                [:python :markdown]
    :settings   instead of what `settings` finds, merged by format
    :max-bytes  larger files are unreadable: 2 MB if not given, 25 MB for Office
                and PDF"
  ([paths read] (project paths read nil))
  ([paths read {:keys [formats max-bytes] given :settings}]
   (let [found (settings paths #(String. ^bytes (read %) "UTF-8"))
         readers (readers (assoc (merge-with merge (dissoc found :unreadable) given) :formats formats :positions? true))
         results (pmap (fn [[path reader]]
                         [path (try (let [payload (read path)]
                                      (if (< (long (or max-bytes (:max-bytes reader) 2000000)) (alength ^bytes payload)) {:failed "Too large"} (read-one reader path payload)))
                                    (catch Exception e {:failed (or (ex-message e) (str (class e)))})
                                    (catch StackOverflowError _ {:failed "Nested too deeply"}))])
                       (doall (for [path (sort paths) :let [reader (reader-of readers path)] :when reader] [path reader])))
         files (into (sorted-map) (remove (comp :failed second)) results)
         forms (for [[path {:keys [forms]}] files form forms] (assoc (dissoc form :references) :path path))
         defined (delay (reduce (fn [found form] (reduce #(update %1 %2 (fnil conj []) form) found (:defines form))) {} forms))
         aliases (delay (reduce (fn [found [name target]] (update found name (fnil conj #{}) target)) {} (mapcat :aliases forms)))
         ;; What links to a file, or to a place in one, is no alias in a module.
         path? (comp (set paths) #(first (str/split % #"#" 2)))
         resolve (memoize #(alias/resolve-name @aliases (fn [name] (or (contains? @defined name) (path? name))) %))
         touching (into {} (keep (juxt :name :touches?)) readers)
         used (delay (reduce (fn [found [name use]] (update found name (fnil conj []) use)) {}
                             (for [[path {:keys [forms]}] files {:keys [name references]} forms reference references
                                   target (resolve (:name reference))]
                               [target (-> reference (dissoc :name) (assoc :path path :in name))])))]
     {:files files
      :unreadable (merge (:unreadable found) (into {} (keep (fn [[path {:keys [failed]}]] (when failed [path failed]))) results))
      ::defined defined
      ::resolve resolve
      ::uses used
      ;; Names that stand for several, like a range of cells.
      ::touching (delay (for [[path {:keys [format forms]}] files :let [touches? (touching format)] :when touches?
                              name (into #{} (mapcat :uses) forms) :when (not (contains? @defined name))]
                          [name touches?]))})))

(def ^:private never #{"node_modules" "target" "dist" "vendor" "venv" "__pycache__"})

(defn- files-in [^File top]
  (let [root (.toPath top)]
    (->> (tree-seq (fn [^File file] (and (.isDirectory file) (not (Files/isSymbolicLink (.toPath file)))
                                         (or (= file top) (not (or (never (.getName file)) (str/starts-with? (.getName file) "."))))))
                   (fn [^File file] (.listFiles file)) top)
         (filter (fn [^File file] (and (.isFile file) (not (Files/isSymbolicLink (.toPath file))))))
         (map (fn [^File file] (str/replace (str (.relativize root (.toPath file))) File/separator "/"))))))

(defn directory
  "The `project` in a directory, with the same options. Leaves out hidden
  directories, symbolic links, and those where dependencies and results of builds
  are. For what is in Git, say, give the paths to `project`."
  ([dir] (directory dir nil))
  ([dir options]
   (let [top (.getCanonicalFile (io/file dir))]
     (when-not (.isDirectory top) (throw (ex-info (str "Not a directory: " dir) {:type ::missing})))
     (project (files-in top) #(Files/readAllBytes (.toPath (io/file top %))) options))))

(defn meanings
  "The names that `name` stands for: \"app.Task\" is #{\"app.model.Task\"}, where it
  is defined. More than one where the source leaves that open."
  [project name]
  ((::resolve project) name))

(defn definitions
  "The forms that define `name`, with their `:path`, `:line` and `:column`."
  [project name]
  (vec (distinct (mapcat #(get @(::defined project) %) (meanings project name)))))

(defn uses
  "Where the source refers to `name`: the `:path`, `:line` and `:column`, and `:in`,
  the name of the form there, nil outside of others. In Office files and PDFs
  there are no lines."
  [project name]
  (let [names (meanings project name)
        several (for [[use touches?] @(::touching project) :when (touches? use names)] use)]
    (vec (sort-by (juxt :path :line :column) (distinct (mapcat #(get @(::uses project) %) (concat names several)))))))
