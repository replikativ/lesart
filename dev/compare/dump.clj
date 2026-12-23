(ns compare.dump
  "Writes what lesart finds, for compare.py: `project files out`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [lesart.core :as lesart])
  (:import [java.io File]
           [java.nio.file Files]))

(defn -main [root files out]
  (let [root (.getCanonicalFile (io/file root))
        within #(str/replace (subs (str %) (inc (count (str root)))) File/separator "/")
        all (->> (tree-seq (fn [^File f] (and (.isDirectory f) (not (#{"node_modules" ".git"} (.getName f))) (not (Files/isSymbolicLink (.toPath f)))))
                           (fn [^File f] (.listFiles f)) root)
                 (filter (fn [^File f] (.isFile f))) (map within))
        read #(Files/readAllBytes (.toPath (io/file root ^String %)))
        settings (lesart/settings all #(String. ^bytes (read %) "UTF-8"))
        paths (remove str/blank? (str/split-lines (slurp files)))
        ;; Not the first time, when the JVM has yet to compile the parsers.
        _ (lesart/project paths read {:settings settings :max-bytes 10000000})
        start (System/nanoTime)
        project (lesart/project paths read {:settings settings :max-bytes 10000000})
        _ (count (lesart/uses project ""))
        ms (quot (- (System/nanoTime) start) 1000000)
        defines? (memoize #(boolean (seq (lesart/definitions project %))))
        meanings (memoize #(let [names (lesart/meanings project %)] (or (seq (filter defines? names)) names)))]
    (println (count (:files project)) "files," (count (filter :error (vals (:files project)))) "with syntax errors," ms "ms")
    (doseq [[path why] (:unreadable project)] (println " " path why))
    (with-open [writer (io/writer out)]
      (binding [*out* writer]
        (doseq [[path {:keys [forms]}] (:files project) {:keys [defines references]} forms]
          (doseq [name defines] (println (str "D\t" name)))
          (doseq [{:keys [name line column]} references]
            (println (str/join "\t" ["R" path line (dec (long column)) name (str/join " " (meanings name))])))))))
  (shutdown-agents))
