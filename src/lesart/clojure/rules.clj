(ns lesart.clojure.rules
  "Which values reach which places in Clojure code, and so which function calls
  which: rules for Datahike over the facts of `lesart.clojure.flow`."
  (:require [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def schema
  (into {:name {:db/unique :db.unique/identity}
         :region {:db/cardinality :db.cardinality/many}}
        (for [a [:new :assign :derives :guards :cleans :over :self :without :calls :may-call :in :label :returns :names :type :method/of :method/function :method-call/site :method-call/on :closes :receiver :unexpanded :taints
                 :load/base :load/field :store/base :store/field :store/node :slot/of :slot/field :slot/node
                 :arg/site :arg/node :param/of :param/node :rest/of :rest/node :sink/kind :sink/node]]
          [a {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many}])))

(def flow
  "What is where, and who calls whom:

    (at ?place ?object)        the object can be at the place
    (target ?site ?function)   the call at the site can run the function
    (edge ?a ?b)               code named `?a` calls that named `?b`"
  '[[(at ?n ?o) [?n :new ?o]]
    [(at ?n ?o) [?n :assign ?m] (at ?m ?o)]
    [(at ?n ?v) (read ?n ?v)]
    [(at ?n ?o) [?n :guards ?m] (at ?m ?o) (not [?o :taint true])]
    [(at ?p ?o) (given _ ?p ?a) (at ?a ?o)]
    [(at ?s ?v) (target ?s ?g) (out ?g ?n) (gives ?n ?v)]
    ;; A function that returns what it was given returns what this call gave.
    [(at ?s ?v) (target ?s ?g) (out ?g ?p) (given ?s ?p ?a) (at ?a ?v)]
    ;; It can also return a parameter of a function around it.
    [(at ?s ?v) (target ?s ?g) (out ?g ?p) [?q :param/node ?p] [?q :param/of ?f] [(not= ?f ?g)] (at ?p ?v)]

    ;; What is made here, or taken out of something.
    [(gives ?n ?o) [?n :new ?o]]
    [(gives ?n ?v) (read ?n ?v)]
    [(gives ?s ?v) (target ?s ?g) (out ?g ?n) (gives ?n ?v)]

    ;; The places from which a function returns what is there.
    [(out ?g ?n) [?g :returns ?n]]
    [(out ?g ?m) (out ?g ?n) [?n :assign ?m]]
    [(out ?g ?m) (out ?g ?n) [?n :guards ?m]]
    [(out ?g ?a) (out ?g ?s) (target ?s ?h) (out ?h ?p) (given ?s ?p ?a)]

    ;; The argument that a call gives a parameter.
    [(given ?s ?p ?a) [?x :arg/site ?s] [?x :arg/index ?i] [?x :arg/node ?a] [?s :calls _] (target ?s ?g) [?q :param/of ?g] [?q :param/index ?i] [?q :param/node ?p]]
    [(given ?s ?p ?a) [?x :arg/site ?s] [?x :arg/index ?i] [?x :arg/node ?a] [?s :calls _] (target ?s ?g) [?q :rest/of ?g] [?q :rest/index ?j] [(<= ?j ?i)] [?q :rest/node ?p]]

    [(target ?s ?g) [?s :calls ?n] (at ?n ?g) [?g :function true]]
    ;; Methods for interfaces of Java, by what kind of object it is.
    [(target ?s ?g) [?m :method-call/site ?s] [?m :method-call/on ?r] [?m :method-call/name ?n] (at ?r ?o) [?o :type ?t] [?x :method/of ?t] [?x :method/name ?n] [?x :method/function ?g]]
    [(target ?s ?g) [?s :calls ?r] (at ?r ?o) [?o :type ?t] [?x :method/of ?t] [?x :method/name "invoke"] [?x :method/function ?g]]
    [(target ?s ?g) [?s :may-call ?n] (at ?n ?g) [?g :function true]]

    ;; What one reads from a collection: what is under a key, or under one that
    ;; is not known, any of its elements, each of them in turn, or the first.
    [(read ?n ?v) [?n :load/field ?f] (not [?f :replaced true]) (read-from ?n ?p) (own ?p ?f ?v)]
    [(read ?n ?v) [?n :load/field ?f] [?f :replaced true] [?n :load/base ?b] (at ?b ?o) (has ?o ?f ?v)]
    [(read ?n ?v) [?n :load/kind :key] (read-from ?n ?p) [?s :slot/of ?p] [?s :slot/kind :any] [?s :slot/node ?m] (at ?m ?v)]
    [(read ?n ?v) [?n :load/kind :any] (read-from ?n ?p) (element ?p ?v)]
    [(read ?n ?v) [?n :load/kind :each] (read-from ?n ?p) (each ?p ?v)]
    [(read ?n ?v) [?n :load/kind :first] (read-from ?n ?p) [?p :mapping true] (each ?p ?v)]
    [(read ?n ?v) [?n :load/kind :first] (read-from ?n ?p) [?p :sequence true] [?s :slot/of ?p] [?s :slot/first true] [?s :slot/node ?m] (at ?m ?v)]
    [(element ?o ?v) [?s :slot/of ?o] [?s :slot/kind ?k] [(not= ?k :entry)] [?s :slot/node ?m] (at ?m ?v)]
    [(each ?o ?v) [?o :sequence true] (element ?o ?v)]
    [(each ?o ?v) [?o :mapping true] [?s :slot/of ?o] [?s :slot/kind :entry] [?s :slot/node ?m] (at ?m ?v)]
    [(own ?o ?f ?v) [?s :slot/of ?o] [?s :slot/field ?f] [?s :slot/node ?n] (at ?n ?v)]
    [(own ?o ?f ?v) [?s :store/base ?b] [?s :store/field ?f] [?s :store/node ?n] (at ?b ?o) (at ?n ?v)]

    ;; What `assoc` makes has all else from the map that it was given. Only for
    ;; keys that something replaces it matters who did it.
    [(read-from ?n ?p) [?n :load/base ?b] (at ?b ?o) (part ?o ?p)]
    [(part ?o ?p) [?o :self ?p]]
    [(part ?o ?p) [?o :over ?m] (at ?m ?q) (part ?q ?p)]
    [(has ?o ?f ?v) [?f :replaced true] (own ?o ?f ?v)]
    [(has ?o ?f ?v) [?f :replaced true] [?o :over ?m] (at ?m ?b) (has ?b ?f ?v) (not [?o :without ?f])]

    ;; A function in another one has its name. Running it there is no recursion.
    [(edge ?a ?b) (target ?s ?g) [?s :in ?a] [?g :label ?b] [(not= ?a ?b)]]
    [(edge ?a ?b) (target ?s ?g) [?s :in ?a] [?g :label ?b] [?g :named true] [?s :in ?b]]])

(def taint
  "Where text from outside gets:

    (finding ?code ?site ?kind)   it gets to a call where it can do harm"
  '[[(at ?n ?o) [?n :load/field ?f] [?f :outside true] [?o :taint true]]
    [(gives ?n ?o) [?n :load/field ?f] [?f :outside true] [?o :taint true]]
    [(at ?n ?o) [?n :derives ?x] (carries ?x ?o) (not [?n :cleans ?o])]
    [(at ?n ?o) [?n :guards ?x] (at ?x ?o) [?o :taint true] (not [?n :cleans ?o])]
    ;; Anything taken out of text from outside is from there as well.
    [(at ?n ?o) [?n :load/base ?b] (at ?b ?o) [?o :taint true]]
    [(at ?p ?o) [?s :may-call ?f] (at ?f ?g) [?q :param/of ?g] [?q :param/node ?p] [?s :derives ?a] (carries ?a ?o)]
    [(carries ?n ?o) (at ?n ?o) [?o :taint true]]
    [(carries ?n ?o) (at ?n ?c) (inside ?c ?o)]
    [(inside ?c ?o) [?o :taint true] (own ?c _ ?o)]
    [(inside ?c ?o) (own ?c _ ?d) (inside ?d ?o)]
    [(inside ?c ?o) [?c :over ?m] (carries ?m ?o)]

    ;; What a function makes of the text it was given, this call gave.
    [(text-out ?g ?n ?o) [?g :returns ?n] [?o :taint true]]
    [(text-out ?g ?m ?o) (text-out ?g ?n ?o) [?n :assign ?m]]
    [(text-out ?g ?m ?o) (text-out ?g ?n ?o) [?n :derives ?m] (not [?n :cleans ?o])]
    [(text-out ?g ?m ?o) (text-out ?g ?n ?o) [?n :load/base ?m]]
    [(text-out ?g ?m ?o) (text-out ?g ?n ?o) [?n :guards ?m] (not [?n :cleans ?o])]
    [(text-out ?g ?a ?o) (text-out ?g ?s ?o) (target ?s ?h) (text-out ?h ?p ?o) (given ?s ?p ?a)]
    [(at ?s ?o) (target ?s ?g) (text-out ?g ?p ?o) (given ?s ?p ?a) (at ?a ?o) [?o :taint true]]
    [(gives ?s ?o) (target ?s ?g) (text-out ?g ?n ?o) (gives ?n ?o)]

    ;; Where it does harm, also through what a model says of a library.
    [(harms ?n ?o) [?k :sink/node ?n] [?k :sink/kind ?o]]
    [(harms ?m ?o) (harms ?n ?o) [?n :assign ?m]]
    [(harms ?m ?o) (harms ?n ?o) [?n :derives ?m] (not [?n :cleans ?o])]
    [(harms ?a ?o) (harms ?p ?o) (given ?s ?p ?a) [?s :in ?f] [?f :model true]]
    [(finding ?f ?s ?o) (harms ?p ?o) (given ?s ?p ?a) [?s :in ?f] (not [?f :model true]) (carries ?a ?o)]])

(def rules (into flow taint))

(def kinds
  "The ways in which text from outside can do harm that the models know."
  ["sql" "command" "code" "path" "html" "url" "request" "deserialize"])

(def ^:private request-keys
  "Where a Ring request has what somebody sent."
  [:params :query-params :form-params :path-params :route-params :body-params :multipart-params :query-string :uri :headers :cookies :body])

(defn transaction
  "The facts as data for an empty database with `schema`. With `:outside` in the
  options, keys of maps whose values come from outside, instead of those of a
  Ring request."
  ([facts] (transaction nil facts))
  ([{:keys [outside]} facts]
   (let [ids (volatile! {}) made (volatile! 0) out (volatile! (transient []))
         add (fn [e a v] (vswap! out conj! [:db/add e a v]))
         id (fn [name] (or (@ids name) (let [n (vswap! made inc)] (vswap! ids assoc name n) (add n :name name) n)))
         row (fn [& avs] (let [e (vswap! made inc)] (doseq [[a v] (partition 2 avs)] (add e a v))))
         kind-name #(str "~" (name %))
         kinds (into (sorted-set) (concat kinds (keep (fn [[op a b]] (case op :sink (name a) :clean-of (when (not= "*" b) b) nil)) facts)))
         models (into #{} (keep (fn [[op a]] (when (= :model-of op) a))) facts)]
     (doseq [k kinds] (add (id (kind-name k)) :taint true))
     (doseq [k (or outside request-keys)] (add (id (str "['" k "']")) :outside true))
     (doseq [[op a b c d] facts]
       (case op
         :without (do (add (id a) op (id b)) (add (id b) :replaced true))
         (:new :assign :derives :guards :over :may-call :in :type :closes :receiver :names :unexpanded) (add (id a) op (id b))
         :call (add (id a) :calls (id b))
         :return (add (id a) :returns (id b))
         :function (do (add (id a) :function true) (add (id a) :label (id b)))
         (:mapping :sequence :state) (do (add (id a) :self (id a)) (add (id a) op true))
         :load (do (add (id a) :load/base (id b))
                   (case c
                     "[]" (add (id a) :load/kind :any)
                     "[*]" (add (id a) :load/kind :each)
                     "[first]" (add (id a) :load/kind :first)
                     (do (add (id a) :load/field (id c)) (when (str/starts-with? c "[") (add (id a) :load/kind :key)))))
         :slot (let [kind (case b "[]" :any "[entry]" :entry :key)]
                 (row :slot/of (id a) :slot/field (id b) :slot/node (id c) :slot/kind kind :slot/first (or (= :any kind) (= "[0]" b))))
         :store (row :store/base (id b) :store/field (id c) :store/node (id d))
         :arg (row :arg/site (id a) :arg/index b :arg/node (id c))
         :param (row :param/of (id a) :param/index b :param/node (id c))
         :method (row :method/of (id a) :method/name b :method/function (id c))
         :method-call (row :method-call/site (id a) :method-call/name b :method-call/on (id c))
         :rest (row :rest/of (id a) :rest/index b :rest/node (id c))
         :cleans (doseq [k (if (= "*" b) kinds [(name b)])] (add (id a) :cleans (id (kind-name k))))
         :source (doseq [k kinds] (add (id a) :new (id (kind-name k))))
         :sink (row :sink/kind (id (kind-name a)) :sink/node (id b))
         :region (add (id a) :region b)
         :line (add (id a) :line b)
         :named (add (id a) :named true)
         :effect (add (id a) :effect (name b))
         :defined (do (add (id a) :path b) (when c (add (id a) :line c))
                      (when (models (first (str/split a #"/" 2))) (add (id a) :model true)))
         (:unread :model-of) nil))
     (persistent! @out))))
