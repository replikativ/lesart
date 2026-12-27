(ns lesart.clojure.library
  "What functions of libraries do that matters to a check, as data. An entry has

    :danger  [[kind argument how]…]: what is there can do harm if it comes from
             outside. The argument is its number, or :all, or :shell for what
             follows \"-c\". `how` is :first for the first element of a vector
             there, as in `[\"select …\" x]`, :each for any element, and
             :inside for what is anywhere in its vectors and sequences, but not maps.
    :cleans  the kind of harm that the result cannot do any more, or :all
    :effect  what it does besides giving a value: :output, :io, :state, or :blocks
    :lazy    the arguments that its result still reads later
    :parks   true for what only works right inside of `go`

  A method has its name with a dot, `.executeQuery`, and a constructor
  `java.io.File/new`. `:library` in the options of `lesart.clojure.flow/program`
  adds to this table.")

(defn- each [names entry] (zipmap names (repeat entry)))

(defn- in [space names] (map #(str space "/" %) names))

(def functions
  (merge
   ;; --- databases. What one finds there is not the text that one looked for.
   (each (concat (for [space ["datahike.api" "datomic.api" "datomic.client.api" "datascript.core" "datalevin.core" "xtdb.api"],
                       n ["q" "pull" "pull-many" "entity" "datoms" "entid" "query"]] (str space "/" n))
                 (in "next.jdbc.sql" ["get-by-id" "find-by-keys"]))
         {:cleans :all})
   (each (in "clojure.java.jdbc" ["query" "execute!" "reducible-query" "prepare-statement"]) {:danger [[:sql 1] [:sql 1 :first]] :effect [:io :blocks] :cleans :all})
   {"clojure.java.jdbc/db-do-commands" {:danger [[:sql :all] [:sql :all :each]] :effect [:io :blocks]}
    "clojure.java.jdbc/quoted" {:cleans :sql}}
   (each (in "clojure.java.jdbc" ["insert!" "insert-multi!" "update!" "delete!"]) {:effect [:io :blocks]})
   (each (in "next.jdbc" ["execute!" "execute-one!" "plan" "prepare" "execute-batch!"]) {:danger [[:sql 1] [:sql 1 :first]] :effect [:io :blocks] :cleans :all})
   (each (in "next.jdbc.sql" ["query"]) {:danger [[:sql 1] [:sql 1 :first]] :effect [:io :blocks] :cleans :all})
   (each (in "next.jdbc.sql" ["insert!" "insert-multi!" "update!" "delete!"]) {:effect [:io :blocks]})
   (each ["honey.sql/format" "honeysql.core/format"] {:cleans :sql})
   (each [".prepareStatement" ".executeQuery" ".executeUpdate" ".executeLargeUpdate" ".addBatch" ".nativeQuery" ".prepareCall"] {:danger [[:sql 1]] :effect [:io :blocks]})
   ;; --- other programs
   {"clojure.java.shell/sh" {:danger [[:command 0] [:command :shell]] :effect [:io :blocks]}
    "java.lang.ProcessBuilder/new" {:danger [[:command 0] [:command 0 :first]]}
    "ProcessBuilder/new" {:danger [[:command 0] [:command 0 :first]]}
    ".exec" {:danger [[:command 1] [:command 1 :first]] :effect [:io]}}
   (each (in "babashka.process" ["shell" "process" "sh" "exec" "check"]) {:danger [[:command 0] [:command 0 :first] [:command :shell]] :effect [:io]})
   ;; --- code
   (each (in "clojure.core" ["eval" "load-string" "load-reader" "read-string" "requiring-resolve" "resolve" "ns-resolve" "load"]) {:danger [[:code 0]]})
   {"clojure.core/load-file" {:danger [[:code 0] [:path 0]] :effect [:io :blocks]}
    "load-string" {:danger [[:code 0]]}}
   ;; --- files
   {"clojure.core/slurp" {:danger [[:path 0]] :effect [:io :blocks]}
    "clojure.core/spit" {:danger [[:path 0]] :effect [:io :blocks]}
    "clojure.java.io/copy" {:effect [:io :blocks]}
    "clojure.java.io/delete-file" {:danger [[:path 0]] :effect [:io]}
    "clojure.java.io/make-parents" {:danger [[:path :all]] :effect [:io]}
    "clojure.java.io/file" {:danger [[:path :all]]}
    "ring.util.response/file-response" {:danger [[:path 0]]}}
   (each (in "clojure.java.io" ["reader" "writer" "input-stream" "output-stream"]) {:danger [[:path 0]] :effect [:io]})
   (each ["java.io.File/new" "File/new" "java.io.FileInputStream/new" "FileInputStream/new" "java.io.FileOutputStream/new" "FileOutputStream/new" "java.io.FileReader/new" "FileReader/new" "java.io.FileWriter/new" "FileWriter/new"
          "java.nio.file.Paths/get" "Paths/get" "java.nio.file.Path/of" "Path/of"]
         {:danger [[:path :all]]})
   ;; --- the network
   (each (for [space ["clj-http.client" "org.httpkit.client" "hato.client" "babashka.http-client"], n ["get" "post" "put" "delete" "head" "patch"]] (str space "/" n)) {:danger [[:request 0]] :effect [:io :blocks]})
   (each ["org.httpkit.client/get" "org.httpkit.client/post" "org.httpkit.client/put" "org.httpkit.client/delete"] {:danger [[:request 0]] :effect [:io]})
   (each ["java.net.URL/new" "URL/new"] {:danger [[:request 0]]})
   (each (in "ring.util.response" ["redirect" "redirect-after-post"]) {:danger [[:url 0]]})
   {"ring.util.codec/url-encode" {:cleans :all} "ring.util.codec/form-encode" {:cleans :all} "java.net.URLEncoder/encode" {:cleans :all} "URLEncoder/encode" {:cleans :all}}
   ;; --- pages
   (each ["hiccup2.core/raw" "hiccup.util/raw-string" "selmer.filters/safe"] {:danger [[:html 0]]})
   ;; Those of Hiccup 1 escape only attributes.
   (each (concat ["hiccup.core/html"] (in "hiccup.page" ["html4" "html5" "xhtml"])) {:danger [[:html :all :inside]]})
   (each ["hiccup.util/escape-html" "hiccup.core/h" "hiccup2.core/html"] {:cleans :html})
   ;; --- data that makes objects
   (each ["taoensso.nippy/thaw" "taoensso.nippy/thaw-from-string!" "java.io.ObjectInputStream/new" "ObjectInputStream/new" ".readObject"] {:danger [[:deserialize 0]]})
   ;; --- what is done besides
   (each (in "clojure.core" ["println" "print" "prn" "pr" "printf" "pprint" "newline"]) {:effect [:output]})
   {"clojure.pprint/pprint" {:effect [:output]}}
   (each (in "clojure.core" ["swap!" "reset!" "swap-vals!" "reset-vals!" "deliver" "alter-var-root"]) {:effect [:state]})
   (each (in "clojure.core.async" ["put!" "offer!" "close!"]) {:effect [:state]})
   (each (concat (in "clojure.core.async" ["<!!" ">!!" "alts!!" "alt!!"]) ["Thread/sleep" "java.lang.Thread/sleep" ".join" ".await" ".acquire"]) {:effect [:blocks]})
   (each (concat (in "clojure.core.async" ["<!" ">!" "alts!"]) (in "cljs.core.async" ["<!" ">!" "alts!"])) {:parks true})
   ;; --- what reads later
   (each ["clojure.core/line-seq" "clojure.data.csv/read-csv" "cheshire.core/parsed-seq" "clojure.data.xml/parse" "clojure.core/resultset-seq"] {:lazy [0]})))
