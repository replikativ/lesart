(ns lesart.taint
  "Where text from outside gets to places where it can do harm: rules for
  Datahike over the facts that `lesart.python.flow` finds with `:text`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [lesart.flow :as flow]
            [lesart.python.flow :as python]))

;; Text from outside is an object for each way to misuse it, like "~sql", that
;; moves as all objects do. What makes new text of it has it as well, unless
;; it rules this way out. So `html.escape(x)` still has "~sql".

(def rules
  "Those of `lesart.flow` and more:

    (finding ?function ?site ?misuse)   text from outside gets there
    (warning ?function ?site ?kind)     a call that is a problem by itself"
  (into flow/rules
        '[;; Text that is made of other text: with `+`, by a method, by a function
          ;; that nothing is known about.
          [(made-of ?n ?x) [?n :derives ?x]]
          [(made-of ?n ?b) [?n :load/base ?b]]
          [(made-of ?s ?n) [?s :calls ?n] (not (ordinary ?n))]
          [(made-of ?s ?a) (mixes ?s ?a)]
          [(mixes ?s ?a) [?s :calls ?n] (at ?n ?u) [?u :unknown true] (not (ordinary ?n)) [?q :arg/site ?s] [?q :arg/node ?a]]
          [(mixes ?s ?a) [?s :calls ?n] (at ?n ?u) [?u :unknown true] (not (ordinary ?n)) [?q :keyword/site ?s] [?q :keyword/node ?a]]
          [(mixes ?s ?a) (makes ?s ?c) [?c :textual true] [?q :arg/site ?s] [?q :arg/node ?a]]
          ;; Methods that answer no text, or for which there is a model.
          [(ordinary ?n) [?n :load/field ?m] [?m :of-number true]]
          [(ordinary ?n) [?n :load/field ?m] [?c :textual true] [?s :slot/of ?c] [?s :slot/field ?m]]

          [(at ?n ?o) (made-of ?n ?x) (at ?x ?o) [?o :taint true] (not [?n :cleans ?o])]
          [(at ?n ?o) [?n :guards ?x] (at ?x ?o) [?o :taint true] (not [?n :cleans ?o]) (not [?n :equal _])]
          [(at ?n ?o) [?n :guards ?x] [?n :equal ?y] (at ?x ?o) (at ?y ?o) [?o :taint true]]
          [(gives ?n ?o) [?n :guards ?x] (at ?x ?o) (not [?o :taint true])]
          [(at ?n ?o) [?n :derives ?x] (at ?x ?c) (inside ?c ?o) (not [?n :cleans ?o])]
          [(at ?n ?o) (mixes ?n ?x) (at ?x ?c) (inside ?c ?o) (not [?n :cleans ?o])]
          [(inside ?c ?o) [?c :container true] (holds ?c _ ?o) [?o :taint true]]
          [(inside ?c ?o) [?c :container true] (holds ?c _ ?d) (inside ?d ?o)]

          ;; What a model does not mention is unknown.
          [(gives ?n ?o) [?n :load/base ?b] [?n :load/field ?f] (at ?b ?m) [?m :model true] [?m :module true] (unmentioned ?m ?f) [?o :name "?"]]
          [(gives ?n ?o) [?n :from/module ?m] [?n :from/name ?f] [?m :model true] (unmentioned ?m ?f) [?o :name "?"]]
          [(unmentioned ?m ?f) [?m :module true] [?m :model true] (looked-up ?f) (not-join [?m ?f] [?s :slot/of ?m] [?s :slot/field ?f])]
          [(looked-up ?f) [_ :from/name ?f]]

          ;; What a function makes of the text it was given, this call gave.
          [(text-out ?g ?n ?o) [?g :returns ?n] [?o :taint true]]
          [(text-out ?g ?m ?o) (text-out ?g ?n ?o) [?n :assign ?m]]
          [(text-out ?g ?m ?o) (text-out ?g ?n ?o) (made-of ?n ?m) (not [?n :cleans ?o])]
          [(text-out ?g ?m ?o) (text-out ?g ?n ?o) [?n :guards ?m] (not [?n :cleans ?o]) (not [?n :equal _])]
          [(text-out ?g ?a ?o) (text-out ?g ?s ?o) (target ?s ?h) (text-out ?h ?p ?o) (passes ?s ?p ?a)]
          [(at ?s ?o) (target ?s ?g) (text-out ?g ?p ?o) (passes ?s ?p ?a) (at ?a ?o)]
          [(gives ?s ?o) (target ?s ?g) (text-out ?g ?n ?o) (gives ?n ?o)]
          [(passes ?s ?p ?a) (given ?s ?p ?a)]
          [(passes ?s ?p ?b) [?s :calls ?n] [?n :load/base ?b] (target ?s ?g) [?g :self ?p]]

          ;; Where it does harm, also through what a model says of a library.
          [(harms ?n ?o) [?k :sink/node ?n] [?k :sink/kind ?o]]
          [(harms ?m ?o) (harms ?n ?o) [?n :assign ?m]]
          [(harms ?m ?o) (harms ?n ?o) [?n :derives ?m] (not [?n :cleans ?o])]
          [(harms ?a ?o) (harms ?p ?o) (passes ?s ?p ?a) [?s :in ?f] [?f :model true]]
          [(finding ?f ?s ?o) (harms ?p ?o) (passes ?s ?p ?a) [?s :in ?f] (not [?f :model true]) (at ?a ?o)]
          [(finding ?f ?s ?o) (harms ?p ?o) (passes ?s ?p ?a) [?s :in ?f] (not [?f :model true]) (at ?a ?c) (inside ?c ?o)]
          [(finding ?f ?n ?o) [?f :handler true] [?f :answers ?n] [?o :name "~html"] (at ?n ?o)]

          [(warning ?f ?s ?k) [?w :warn/of ?g] [?w :warn/kind ?k] (target ?s ?h) [?h :label ?g] [?s :in ?f] (not [?f :model true])]
          [(warning ?f ?s ?k) [?w :warn/node ?p] [?w :warn/kind ?k] [?w :warn/value ?v] (passes ?s ?p ?a) (known ?a ?v) [?s :in ?f] (not [?f :model true])]
          [(known ?n ?v) [?n :says ?v]]
          [(known ?n ?v) [?n :assign ?m] (known ?m ?v)]]))

(def ^:private model-files
  ["builtins" "lxml/__init__" "lxml/etree" "flask" "html" "markupsafe" "sqlite3" "subprocess" "os/__init__" "os/path" "pathlib" "codecs" "pickle" "yaml"
   "elementpath" "ldap3/__init__" "ldap3/utils/__init__" "ldap3/utils/conv" "hashlib" "random" "shlex" "shutil" "sqlalchemy" "flask_sqlalchemy" "werkzeug/__init__" "werkzeug/utils" "werkzeug/security" "jinja2" "marshal" "dill"
   "requests" "urllib/__init__" "urllib/request" "psycopg2" "pymysql" "MySQLdb" "bleach"])

(def ^:private libraries
  (delay (into {} (for [name model-files :let [path (str name ".py")]]
                    [(str/replace (str/replace name "/__init__" "") "/" ".") (python/facts {:model true} path (slurp (io/resource (str "lesart/python/models/" path))))]))))

(defn facts
  "The facts of a program, `[path text]` for each file, together with what is
  known about the libraries that it uses. `:models` in the options says more, as
  `{path text}`: Python files that tell what a library does, or a file of the
  program, and then count instead of it."
  [{:keys [models] :as opts} files]
  (let [own (python/program (assoc opts :text true) files)
        there (into #{} (map #(python/module-name opts (first %))) (concat files models))]
    (into own (mapcat (fn [[name facts]] (when-not (there name) facts))) @libraries)))
