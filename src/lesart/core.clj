(ns lesart.core
  "Definitions and references in source code, by reading it.

    (def project (lesart/directory \"path/to/project\"))
    (lesart/uses project \"app.model.Task.run\")
    ;; => [{:path \"tests/test_app.py\" :line 6 :column 14 :in \"test\" …}]

  Nothing is run, built or downloaded. What `task` is in `task.run()` is known
  when the source says so, and else the use is left out.

  A reader is a map of its `:name`, `:version` and `:extensions`, and `:read`, a
  function of the path and the bytes of one file. It returns the `:ns`, what the
  file is called, an `:error` if there is one, and `:forms` in the order of the
  text, each with

    :kind     :module, :function, :class, :method, :variable …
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
            [lesart.syntax :as syntax]
            [lesart.typescript :as typescript])
  (:import [java.io File]
           [java.nio.file Files]
           [java.util Arrays]))

(set! *warn-on-reflection* true)

(defn readers
  "The readers of all languages, or of those named in `:only`, for the `settings`
  of a project."
  ([] (readers nil))
  ([{:keys [only positions?] :as settings}]
   (vec (for [[language reader] [[:python python/reader] [:typescript typescript/reader] [:java java/reader] [:go go/reader] [:rust rust/reader]]
              :when (or (nil? only) (some #{language} only))]
          (reader (cond-> (get settings language) positions? (assoc :positions? true)))))))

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

(defn- read-one [reader path ^bytes payload]
  (let [{:keys [forms] :as file} ((:read reader) path payload)
        starts (starts-of-lines (syntax/decode payload))]
    (assoc file :language (:name reader)
           :forms (mapv (fn [form]
                          (-> form
                              (merge (position starts (:at form)))
                              (dissoc :at)
                              (assoc :references (mapv (fn [[at name]] (assoc (position starts at) :name name)) (:references form)))))
                        forms))))

(defn project
  "Reads `paths`, relative to the top of a project, of which `(read path)` returns
  the bytes. Returns the `:files` by their paths, and `:unreadable`, those that
  could not be read at all with the reason. Files of other languages are left out.

    :only      languages, [:python :typescript :java :go :rust]
    :settings  instead of what `settings` finds, merged by language
    :max-bytes  larger files are unreadable, 2 MB if not given"
  ([paths read] (project paths read nil))
  ([paths read {:keys [only max-bytes] given :settings}]
   (let [max-bytes (long (or max-bytes 2000000))
         found (settings paths #(String. ^bytes (read %) "UTF-8"))
         readers (readers (assoc (merge-with merge (dissoc found :unreadable) given) :only only :positions? true))
         results (pmap (fn [[path reader]]
                         [path (try (let [payload (read path)]
                                      (if (< max-bytes (alength ^bytes payload)) {:failed "Too large"} (read-one reader path payload)))
                                    (catch Exception e {:failed (or (ex-message e) (str (class e)))})
                                    (catch StackOverflowError _ {:failed "Nested too deeply"}))])
                       (doall (for [path (sort paths) :let [reader (reader-of readers path)] :when reader] [path reader])))
         files (into (sorted-map) (remove (comp :failed second)) results)
         forms (for [[path {:keys [forms]}] files form forms] (assoc (dissoc form :references) :path path))
         defined (delay (reduce (fn [found form] (reduce #(update %1 %2 (fnil conj []) form) found (:defines form))) {} forms))
         aliases (delay (reduce (fn [found [name target]] (update found name (fnil conj #{}) target)) {} (mapcat :aliases forms)))
         resolve (memoize #(alias/resolve-name @aliases (fn [name] (contains? @defined name)) %))]
     {:files files
      :unreadable (merge (:unreadable found) (into {} (keep (fn [[path {:keys [failed]}]] (when failed [path failed]))) results))
      ::defined defined
      ::resolve resolve
      ::uses (delay (reduce (fn [found [name use]] (update found name (fnil conj []) use)) {}
                            (for [[path {:keys [forms]}] files {:keys [name references]} forms reference references
                                  target (resolve (:name reference))]
                              [target (-> reference (dissoc :name) (assoc :path path :in name))])))})))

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
  the name of the form there, nil outside of others."
  [project name]
  (vec (sort-by (juxt :path :line :column) (distinct (mapcat #(get @(::uses project) %) (meanings project name))))))
