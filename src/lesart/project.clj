(ns lesart.project
  "What the files of a project say about names: where a module of `go.mod` or a
  crate of `Cargo.toml` is, and what `@/model` means by `tsconfig.json`."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]))

(set! *warn-on-reflection* true)

(defn- directory [^String path]
  (let [at (.lastIndexOf path "/")] (if (neg? at) "" (subs path 0 at))))

(defn- file-name [^String path] (subs path (inc (.lastIndexOf path "/"))))

(defn- inside
  "The path of `relative` in `dir`, nil if that is outside of the project."
  [dir relative]
  (reduce (fn [found part]
            (case part
              ("" ".") found
              ".." (if (= "" found) (reduced nil) (directory found))
              (if (= "" found) part (str found "/" part))))
          dir (str/split relative #"/")))

;; ---------------------------------------------------------------------------
;; Go and Rust

(defn- go-module [path text]
  (when-let [[_ quoted name] (re-find #"(?m)^\s*module\s+(?:\"([^\"\s]+)\"|(\S+))" text)]
    [(directory path) (or quoted name)]))

(defn- toml-names
  "The `name` and `path` of the tables in a Cargo.toml: `[table {key value}]`."
  [text]
  (->> (str/split-lines text)
       (reduce (fn [found line]
                 (if-let [[_ table] (re-matches #"\s*\[\[?\s*([^\]]+?)\s*\]\]?\s*(?:#.*)?" line)]
                   (conj found [table {}])
                   (if-let [[_ key a b] (when (seq found) (re-matches #"\s*(name|path)\s*=\s*(?:\"([^\"]*)\"|'([^']*)')\s*(?:#.*)?" line))]
                     (update-in found [(dec (count found)) 1] assoc (keyword key) (or a b))
                     found)))
               [])))

(defn- crates
  "Where the roots of a package are and what they are called. A program is called
  like the package, unless it is one of several."
  [paths path text]
  (let [dir (directory path) tables (toml-names text)
        table #(some (fn [[name values]] (when (= % name) values)) tables)
        name (:name (table "package")) lib (table "lib")
        within (inside dir "src/bin")]
    (when name
      (distinct
       (concat [[(or (some->> (:path lib) (inside dir) directory) (inside dir "src")) (or (:name lib) name)]]
               (for [[kind {:keys [path]}] tables
                     :let [root (when (and (= "bin" kind) path) (some-> (inside dir path) directory))]
                     :when (and root (not= root (inside dir "src")) (not (str/starts-with? (str root "/") (str within "/"))))]
                 [root name])
               (for [root (distinct (keep #(when (str/starts-with? % (str within "/")) (second (re-find #"^([^/]+)/" (subs % (inc (count within)))))) paths))]
                 [(str within "/" root) root]))))))

;; ---------------------------------------------------------------------------
;; TypeScript

(defn- parse-json
  "JSON as in tsconfig.json, with comments and commas at the end."
  [text]
  (let [string "\"[^\"\\\\]*+(?:\\\\.[^\"\\\\]*+)*+\""
        without (fn [text pattern] (str/replace text (re-pattern (str "(?s)(" string ")|" pattern)) (fn [[_ kept]] (or kept " "))))]
    (json/read-str (-> (str/replace text "\uFEFF" "")
                       (without "//[^\\n]*+|/\\*.*?\\*/")
                       (without ",(?=\\s*[}\\]])")))))

(defn- as-module [path] (str/replace path #"(?:/index)?\.(?:d\.)?[cm]?[jt]sx?$" ""))

(defn- directories [paths]
  (into #{} (mapcat #(take-while (fn [dir] (not= "" dir)) (iterate directory (directory %)))) paths))

(defn- mapped
  "What one line of `paths` says: `\"@app/*\": [\"./packages/*/src\"]`."
  [dirs base scope [pattern targets]]
  (when-let [target (when (sequential? targets) (some->> (first (filter string? targets)) (inside base)))]
    (let [[before after] (str/split pattern #"\*" -1)
          [target-before target-after] (str/split target #"\*" -1)]
      (cond
        (nil? after) [[pattern (as-module target) scope]]
        (nil? target-after) nil
        (and (= "" after target-after) (str/ends-with? before "/")) [[before target-before scope]]
        ;; Something after the star, so for each directory that there is.
        (= "" after)
        (for [dir dirs
              :when (and (str/starts-with? dir target-before) (str/ends-with? dir target-after)
                         (< (+ (count target-before) (count target-after)) (count dir)))
              :let [star (subs dir (count target-before) (- (count dir) (count target-after)))]
              :when (not (str/includes? star "/"))
              ending ["" "/"]]
          [(str before star ending) (str dir ending) scope])))))

(defn- tsconfig [paths dirs path text]
  (let [options (get (parse-json text) "compilerOptions") scope (directory path)
        base-url (when (map? options) (get options "baseUrl"))
        base (inside scope (if (string? base-url) base-url "."))]
    (when (and base (map? options))
      (concat (when (map? (get options "paths")) (mapcat #(mapped dirs base scope %) (get options "paths")))
              ;; `import "components/x"` from the directory `src`
              (when (and (string? base-url) (not= "" base))
                (mapcat (fn [child] [[child (str base "/" child) scope] [(str child "/") (str base "/" child "/") scope]])
                        (distinct (keep #(when (and (str/starts-with? % (str base "/")) (re-find #"\.[cm]?[jt]sx?$" %)) (as-module (first (str/split (subs % (inc (count base))) #"/")))) paths))))))))

(defn- package
  "The name of a package stands for its sources, not for what is built of them."
  [paths path text]
  (let [name (get (parse-json text) "name") dir (directory path) within #(if (= "" dir) % (str dir "/" %))]
    (when (and (string? name) (seq name))
      (when-let [root (cond (some #(re-matches #"index\.[cm]?[jt]sx?" (subs % (count (within "src/"))))
                                  (filter #(str/starts-with? % (within "src/")) paths)) (within "src")
                            (not= "" dir) dir)]
        [[name root] [(str name "/") (str root "/")]]))))

;; ---------------------------------------------------------------------------

(defn- skipped? [path] (re-find #"(?:^|/)(?:node_modules|vendor|testdata|target|dist)/" path))

(defn settings
  "What readers need to know of a project: `{:go {:modules …} :rust {:crates …}
  :typescript {:paths …} :python {:roots …}}`, each for the `reader` of that
  language. `paths` are all of its files, with `/`, and `(read path)` returns the
  text of one. Files that cannot be understood are listed in `:unreadable`."
  [paths read]
  (let [paths (remove skipped? paths)
        wanted (group-by file-name (filter #(re-matches #"go\.mod|Cargo\.toml|package\.json|(?:ts|js)config[^/]*\.json|pyproject\.toml|setup\.py" (file-name %)) paths))
        unreadable (atom {})
        try-each (fn [f files] (vec (mapcat #(try (doall (f % (read %))) (catch Exception e (swap! unreadable assoc % (str (ex-message e))) nil)) files)))
        deepest (fn [files] (sort-by (fn [path] [(- (count (re-seq #"/" path))) path]) files))
        configs (deepest (mapcat val (filter #(re-find #"^(?:ts|js)config" (key %)) wanted)))
        dirs (delay (sort (directories paths)))]
    (cond->
     {:python {:roots (into [] (comp (map directory) (remove #{""}) (distinct)) (deepest (mapcat wanted ["pyproject.toml" "setup.py"])))}
      :go {:modules (into {} (try-each #(some-> (go-module %1 %2) vector) (deepest (wanted "go.mod"))))}
      :rust {:crates (vec (distinct (try-each #(crates paths %1 %2) (deepest (wanted "Cargo.toml")))))}
      :typescript {:paths (vec (distinct (concat (try-each #(tsconfig paths @dirs %1 %2) configs)
                                                 (try-each #(package paths %1 %2) (deepest (wanted "package.json"))))))}}
      (seq @unreadable) (assoc :unreadable @unreadable))))
