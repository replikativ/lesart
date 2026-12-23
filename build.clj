(ns build
  (:require [borkdude.gh-release-artifact :as gh]
            [clojure.string :as str]
            [clojure.tools.build.api :as b]
            [deps-deploy.deps-deploy :as deploy]))

(def lib 'org.replikativ/lesart)
(def class-dir "target/classes")
(def basis (delay (b/create-basis {:project "deps.edn"})))

(defn version
  "Release version. CI may pin LESART_VERSION; otherwise use the
  replikativ 0.1.<git revision count> convention."
  []
  (or (System/getenv "LESART_VERSION")
      (some-> (System/getenv "CIRCLE_TAG")
              (str/replace-first #"^v" ""))
      (format "0.1.%s" (b/git-count-revs nil))))

(defn jar-path [] (format "target/lesart-%s.jar" (version)))

(defn clean [_]
  (b/delete {:path "target"}))

(defn jar [_]
  (let [v (version)]
    (b/write-pom {:class-dir class-dir
                  :src-pom "template/pom.xml"
                  :lib lib
                  :version v
                  :basis @basis
                  :src-dirs ["src"]})
    (b/copy-dir {:src-dirs ["src" "resources"] :target-dir class-dir})
    (b/jar {:class-dir class-dir :jar-file (jar-path)})
    (println (jar-path))))

(defn install [_]
  (jar nil)
  (b/install {:basis @basis :lib lib :version (version)
              :jar-file (jar-path) :class-dir class-dir}))

(defn deploy [_]
  (jar nil)
  (deploy/deploy {:installer :remote
                  :artifact (jar-path)
                  :pom-file (b/pom-path {:lib lib :class-dir class-dir})}))

(defn release [_]
  (jar nil)
  (let [v (version)
        result (gh/overwrite-asset
                {:org "replikativ" :repo "lesart"
                 :tag (str "v" v)
                 :commit (b/git-process {:git-args "rev-parse HEAD"})
                 :file (jar-path)
                 :content-type "application/java-archive"
                 :draft false})]
    (println (:url result))))
