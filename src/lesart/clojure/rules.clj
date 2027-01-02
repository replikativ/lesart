(ns lesart.clojure.rules
  "Which values reach which places in Clojure code, and so which function calls
  which: rules for Datahike over the facts of `lesart.clojure.flow`."
  (:require [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def schema
  (into {:name {:db/unique :db.unique/identity}
         :region {:db/cardinality :db.cardinality/many}
         :effect {:db/cardinality :db.cardinality/many}}
        (for [a [:content :new :assign :derives :guards :cleans :over :without :calls :may-call :in :label :returns :names :type :method/of :method/function :method-call/site :method-call/on :unexpanded :taints
                 :load/base :load/field :store/base :store/field :store/node :slot/of :slot/field :slot/node :within :writes :lazy :danger/kind :danger/site :danger/node :leaves/resource :leaves/node :leaves/site
                 :site/target :code/calls :holds :from :uses :finding/code :finding/site :finding/kind
                 :shows :arg/site :arg/node :param/of :param/node :rest/of :rest/node :sink/kind :sink/node]]
          [a {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many}])))

(def flow
  "What is where, and who calls whom:

    (at ?place ?object)        the object can be at the place
    (target ?site ?function)   the call at the site can run the function
    (edge ?a ?b)               code named `?a` calls that named `?b`"
  '[;; Text and numbers call nothing, and neither do maps of them. So what is
    ;; followed is what matters, and what it is put into.
    [(matters ?o) [?o :matters true]]
    [(matters ?o) [?s :slot/of ?o] [?s :slot/node ?n] (at ?n _)]
    [(matters ?o) [?o :over ?m] (at ?m _)]

    [(at ?n ?o) [?n :new ?o] (matters ?o)]
    [(at ?n ?o) [?n :assign ?m] (at ?m ?o)]
    [(at ?n ?v) (read ?n ?v)]
    [(at ?n ?o) [?n :guards ?m] (at ?m ?o) (not [?o :taint true])]
    [(at ?p ?o) (given _ ?p ?a) (at ?a ?o)]
    [(at ?s ?v) (target ?s ?g) (not [?g :walks true]) (out ?g ?n) (gives ?n ?v)]
    [(at ?s ?v) (target ?s ?g) [?g :walks true] (out ?g ?n) (made ?n ?v)]
    ;; A function that returns what it was given returns what this call gave.
    [(at ?s ?v) (target ?s ?g) (out ?g ?p) (given ?s ?p ?a) (at ?a ?v)]
    ;; It can also return a parameter of a function around it.
    [(at ?s ?v) (target ?s ?g) (out ?g ?p) [?q :param/node ?p] [?q :param/of ?f] [(not= ?f ?g)] (at ?p ?v)]

    ;; What is made here, or taken out of something.
    [(gives ?n ?o) [?n :new ?o] (matters ?o)]
    [(gives ?n ?v) (read ?n ?v)]
    [(gives ?s ?v) (target ?s ?g) (not [?g :walks true]) (out ?g ?n) (gives ?n ?v)]
    [(gives ?s ?v) (target ?s ?g) [?g :walks true] (out ?g ?n) (made ?n ?v)]

    ;; A function that calls itself for the parts of what it is given, to copy or
    ;; to change any data. What it gives is taken for what it was given. Otherwise
    ;; it would give the data of all to each that calls it.
    [(out ?g ?p) [?p :whole true] [?q :param/node ?p] [?q :param/of ?g]]
    [(made ?n ?v) [?n :new ?v] [?v :function true]]
    [(made ?s ?v) [?s :calls _] (target ?s ?g) (not [?g :walks true]) (out ?g ?n) (gives ?n ?v)]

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
    [(read ?n ?v) [?n :load/field ?f] (not [?f :replaced true]) (not [?f :kept true]) (read-from ?n ?p) (own ?p ?f ?v)]
    [(read ?n ?v) [?n :load/field ?f] [?f :replaced true] [?n :load/base ?b] (at ?b ?o) (has ?o ?f ?v)]
    [(read ?n ?v) [?n :load/kind :key] (read-from ?n ?p) [?s :slot/of ?p] [?s :slot/kind :any] [?s :slot/node ?m] (at ?m ?v)]
    [(read ?n ?v) [?n :load/kind :any] (read-from ?n ?p) (element ?p ?v)]
    ;; `(get m k)` is for tables. A map with fields has what is in them under a
    ;; key that one can read, so only functions are expected behind another one.
    [(read ?n ?v) [?n :load/kind :any] (read-from ?n ?p) [?s :slot/of ?p] [?s :slot/kind :member] [?s :slot/node ?m] (at ?m ?v) [?v :function true]]
    [(read ?n ?v) [?n :load/kind :each] (read-from ?n ?p) (each ?p ?v)]
    [(read ?n ?v) [?n :load/kind :first] (read-from ?n ?p) [?p :mapping true] (each ?p ?v)]
    [(read ?n ?v) [?n :load/kind :first] (read-from ?n ?p) [?p :sequence true] [?s :slot/of ?p] [?s :slot/first true] [?s :slot/node ?m] (at ?m ?v)]
    [(element ?o ?v) [?s :slot/of ?o] [?s :slot/element true] [?s :slot/node ?m] (at ?m ?v)]
    [(each ?o ?v) [?o :sequence true] (element ?o ?v)]
    [(each ?o ?v) [?o :mapping true] [?s :slot/of ?o] [?s :slot/kind :entry] [?s :slot/node ?m] (at ?m ?v)]
    ;; What an atom holds is one map, whoever changes it, and not one for each
    ;; change. It has all from the maps that were put there.
    [(read ?n ?v) [?n :load/field ?f] [?f :kept true] (read-from ?n ?p) (own ?p ?f ?v) (not [?v :merged true])]
    [(read ?n ?c) [?n :load/field ?f] [?f :kept true] (read-from ?n ?p) (own ?p ?f ?v) [?v :merged true] [?p :content ?c]]
    [(part ?c ?p) [?o :content ?c] [?f :kept true] (own ?o ?f ?q) [?q :merged true] (part ?q ?p)]
    [(has ?c ?f ?v) [?f :replaced true] [?o :content ?c] [?k :kept true] (own ?o ?k ?q) [?q :merged true] (has ?q ?f ?v)]
    [(own ?o ?f ?v) [?s :slot/of ?o] [?s :slot/field ?f] [?s :slot/node ?n] (at ?n ?v)]
    [(own ?o ?f ?v) [?f :stored true] [?s :store/base ?b] [?s :store/field ?f] [?s :store/node ?n] (at ?b ?o) (at ?n ?v)]

    ;; What `assoc` makes has all else from the map that it was given. Only for
    ;; keys that something replaces it matters who did it.
    [(read-from ?n ?p) [?n :load/base ?b] (at ?b ?o) (part ?o ?p)]
    [(part ?o ?o) [?o :container true]]
    [(part ?o ?p) [?o :over ?m] (at ?m ?q) (part ?q ?p)]
    [(has ?o ?f ?v) [?f :replaced true] (own ?o ?f ?v)]
    [(has ?o ?f ?v) [?f :replaced true] [?o :over ?m] (at ?m ?b) (has ?b ?f ?v) (not [?o :without ?f])]

    ;; A function in another one has its name. Running it there is no recursion.
    [(edge ?a ?b) (target ?s ?g) [?s :in ?a] [?g :label ?b] [(not= ?a ?b)]]
    [(edge ?a ?a) (target ?s ?g) [?s :in ?a] [?g :label ?a] [?g :named true]]])

(def taint
  "Where text from outside gets:

    (finding ?code ?site ?kind)   it gets to a call where it can do harm"
  '[[(at ?n ?o) [?n :outside true] [?o :taint true]]
    [(gives ?n ?o) [?n :outside true] [?o :taint true]]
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

    ;; What is in a page, but not in the maps there: attributes are escaped.
    [(at ?n ?o) (shown ?n ?o) [?o :taint true]]
    [(shown ?n ?c) [?n :shows ?x] (at ?x ?c)]
    [(shown ?n ?d) (shown ?n ?c) (not [?c :mapping true]) (own ?c _ ?d)]
    [(shown ?n ?d) (shown ?n ?c) (not [?c :mapping true]) [?c :over ?m] (at ?m ?d)]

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
    [(harms ?n ?o) [?k :danger/node ?n] [?k :danger/kind ?o] [?k :danger/site ?s] [?s :in ?f] [?f :model true]]
    [(harms ?m ?o) (harms ?n ?o) [?n :assign ?m]]
    [(harms ?m ?o) (harms ?n ?o) [?n :derives ?m] (not [?n :cleans ?o])]
    [(harms ?a ?o) (harms ?p ?o) (given ?s ?p ?a) [?s :in ?f] [?f :model true]]
    [(finding ?f ?s ?o) (harms ?p ?o) (given ?s ?p ?a) [?s :in ?f] (not [?f :model true]) (carries ?a ?o)]
    [(finding ?f ?s ?o) [?k :danger/node ?a] (not [?a :stream true]) (at ?a ?o) [?k :danger/kind ?o] [?k :danger/site ?s] [?s :in ?f] (not [?f :model true])]
    [(finding ?f ?s ?o) [?k :danger/node ?a] [?a :stream true] (at ?a ?o) (not [?o :name "~path"]) [?k :danger/kind ?o] [?k :danger/site ?s] [?s :in ?f] (not [?f :model true])]])

(def rules (into flow taint))

(def kinds
  "The ways in which text from outside can do harm that the models know."
  ["sql" "command" "code" "path" "html" "url" "request" "deserialize"])

(def ^:private request-keys
  "Where a Ring request has what somebody sent."
  ["params" "query-params" "form-params" "path-params" "route-params" "body-params" "multipart-params" "query-string"])

(def ^:private common-keys
  "The same, but other maps have these as well, like what one sends. They count for
  what is called a request, or has one of the others or the `telling-keys`."
  ["uri" "headers" "cookies" "body"])

(def ^:private telling-keys ["request-method" "server-name" "remote-addr" "path-info"])

(defn- from-outside
  "The places in `facts` that read what somebody sent. `outside` has the keys of maps
  that hold it, if it is not those of a Ring request."
  [outside facts]
  (let [stored (fn [ks] (into #{} (map #(str "['" % "']")) ks))
        sure (stored (or outside (map #(str ":" %) request-keys))) common (stored (when-not outside (map #(str ":" %) common-keys)))
        telling (into sure (stored (map #(str ":" %) telling-keys)))
        requests (into #{} (keep (fn [[op a b c]] (case op :request a :load (when (telling c) b) nil))) facts)]
    (into #{} (keep (fn [[op a b c]] (when (and (= :load op) (or (sure c) (and (common c) (requests b)))) a))) facts)))

(def ^:private results
  "All that `analysis` asks for, in one go."
  '[[(result ?k ?a ?b ?c) (target ?a ?b) [(ground :target) ?k] [(identity ?a) ?c]]
    [(result ?k ?a ?b ?c) (edge ?a ?b) [(ground :calls) ?k] [(identity ?a) ?c]]
    [(result ?k ?a ?b ?c) (finding ?a ?b ?c) [(ground :finding) ?k]]
    [(result ?k ?a ?b ?c) (carries ?a ?b) [(ground :holds) ?k] [(identity ?a) ?c]]
    [(result ?k ?a ?b ?c) (from ?a ?b) [(ground :from) ?k] [(identity ?a) ?c]]

    ;; Where the value of a place was before, across calls and collections.
    [(from ?p ?a) (given _ ?p ?a)]
    [(from ?s ?n) (target ?s ?g) (not [?g :walks true]) [?g :returns ?n]]
    [(from ?s ?a) (target ?s ?g) [?g :walks true] [?p :whole true] (given ?s ?p ?a)]
    [(from ?n ?a) [?n :load/field ?f] (read-from ?n ?p) [?x :slot/of ?p] [?x :slot/field ?f] [?x :slot/node ?a]]
    [(from ?n ?a) [?n :load/kind _] (read-from ?n ?p) [?x :slot/of ?p] [?x :slot/element true] [?x :slot/node ?a]]
    [(from ?n ?a) [?n :load/kind :each] (read-from ?n ?p) [?x :slot/of ?p] [?x :slot/kind :entry] [?x :slot/node ?a]]
    [(from ?n ?a) [?n :load/field ?f] (read-from ?n ?p) [?x :store/field ?f] [?x :store/base ?b] (at ?b ?p) [?x :store/node ?a]]])

(def light
  "`rules` for programs that are too much for them, such as interpreters: there each value
  can become an argument of each function, in any list. Here maps and lists stay in the
  function that made them. For what goes from one function to another in them, only
  functions count, by the key that they are under, whichever map that is in. Who
  calls whom is found about as well, but text from outside is lost in a map."
  (conj (mapv (fn [[[head :as h] [clause] :as rule]]
                (if (and (= 'at head) (contains? '#{read given target} clause) (not-any? '#{[?o :taint true]} rule))
                  (conj rule (list 'not [(last h) :merged true]))
                  rule))
              rules)
        '[(read ?n ?v) [?n :load/field ?f] [?s :slot/field ?f] [?s :slot/kind :member] [?s :slot/node ?m] (at ?m ?v) [?v :function true]]))

(def ^:private most
  "How much the rules may find before `light` ones have to do. Most programs of 100,000 lines stay below it."
  60000000)

(def ^:private sure
  "How many functions a call can run and still tell something about each of them. A
  method has some implementations. A function out of a table by a name that is not known
  can be any of them, so that everything seems to call everything."
  8)

(defn analysis
  "What the rules find in `db`, which has a `transaction`, as data to add to it, so
  that a check does not have to work it out again:

    :site/target   the functions that a call can run
    :site/unsure   a call has this if these are many, so that each of them is a guess
    :code/calls    who calls whom, by name
    :holds         kinds of harm that a value from outside can do at a place
    :from          the places that a place has its value from, across calls and
                   collections, besides what the code itself says
    :finding/…     where such a value gets to: its code, its site, and the kind
    :light         an entity has this if only the `light` rules could be used

  `q` is the function for queries. `bounded` is one that takes a number before the
  query and gives nil if there is more to work out than that; without it nothing
  keeps large programs from taking all memory. If the light rules find too much as
  well, this throws with `:type` `:lesart.clojure/too-much`."
  [{:keys [q bounded]} db]
  (let [made (volatile! 0)
        row (fn [& avs] (let [e (str "row" (vswap! made inc))] (map (fn [[a v]] [:db/add e a v]) (partition 2 avs))))
        query '[:find ?k ?a ?b ?c :in $ % :where (result ?k ?a ?b ?c)]
        exact (if bounded (bounded most query db (into rules results)) (q query db (into rules results)))
        found (or exact
                  (if bounded (bounded (* 2 (long most)) query db (into light results)) (q query db (into light results)))
                  (throw (ex-info "This program is too much to follow" {:type :lesart.clojure/too-much})))
        targets (frequencies (keep (fn [[kind site]] (when (= :target kind) site)) found))]
    (into (cond-> (vec (for [[site n] targets :when (< sure n)] [:db/add site :site/unsure true]))
            (not exact) (conj [:db/add "light" :light true]))
          (mapcat (fn [[kind a b c]]
                    (case kind
                      :target [[:db/add a :site/target b]]
                      :calls [[:db/add a :code/calls b]]
                      :holds [[:db/add a :holds b]]
                      :from [[:db/add a :from b]]
                      :finding (row :finding/code a :finding/site b :finding/kind c))))
          found)))

(defn transaction
  "The facts as data for an empty database with `schema`. With `:outside` in the
  options, keys of maps whose values come from outside, instead of those of a
  Ring request."
  ([facts] (transaction nil facts))
  ([{:keys [outside]} facts]
   (let [ids (volatile! {}) made (volatile! 0) out (volatile! (transient []))
         add (fn [e a v] (vswap! out conj! [:db/add e a v]))
         id (fn [name] (or (@ids name) (let [n (vswap! made dec)] (vswap! ids assoc name n) (add n :name name) n)))
         row (fn [& avs] (let [e (vswap! made dec)] (doseq [[a v] (partition 2 avs)] (add e a v))))
         kind-name #(str "~" (name %))
         kinds (into (sorted-set) (concat (when (some #(= :source (first %)) facts) kinds) (keep (fn [[op a b]] (case op (:sink :danger) (name a) nil)) facts)))
         methods (into #{} (keep (fn [[op a]] (when (= :method op) a))) facts)
         typed (into #{} (keep (fn [[op a]] (when (= :type op) a))) facts)
         tables (into #{} (keep (fn [[op a]] (when (= :table op) a))) facts)
         models (into #{} (keep (fn [[op a]] (when (= :model-of op) a))) facts)]
     (doseq [k kinds] (add (id (kind-name k)) :taint true) (add (id (kind-name k)) :matters true))
     (add (id "val") :kept true)
     (doseq [place (from-outside outside facts)] (add (id place) :outside true))
     ;; Ring gives the body as a stream. To read that is not to open a file by a name.
     (doseq [[op a _ c] facts :when (and (= :load op) (= "[':body']" c))] (add (id a) :stream true))
     (doseq [[place sites] (reduce (fn [sites [op a _ c]] (if (= :load op) (update sites c (fnil conj #{}) a) sites)) {} facts)
             :when (and (str/starts-with? place "[':") (= 1 (count sites)))]
       (add (id place) :read-once true))
     (doseq [[op a b c d] facts]
       (case op
         :writes (do (add (id a) op (id b)) (add (id b) :written true))
         :without (do (add (id a) op (id b)) (add (id b) :replaced true))
         :type (do (add (id a) :type (id b)) (when (methods b) (add (id a) :matters true)))
         (:new :assign :derives :shows :guards :over :may-call :in :within :lazy :uses :names :unexpanded) (add (id a) op (id b))
         :call (add (id a) :calls (id b))
         :return (add (id a) :returns (id b))
         :function (do (add (id a) :function true) (add (id a) :matters true) (add (id a) :label (id b)))
         (:mapping :sequence :state) (do (add (id a) :container true) (add (id a) op true)
                                         (when-not (or (= :state op) (typed a)) (add (id a) :merged true))
                                         (when (= :state op)
                                           (let [c (id (str a "~"))] (add (id a) :content c) (add c :container true) (add c :merged true)))
                                         (when (= :state op) (add (id a) :matters true)))
         :load (do (add (id a) :load/base (id b))
                   (case c
                     "[]" (add (id a) :load/kind :any)
                     "[*]" (add (id a) :load/kind :each)
                     "[first]" (add (id a) :load/kind :first)
                     (do (add (id a) :load/field (id c)) (when (str/starts-with? c "[") (add (id a) :load/kind :key)))))
         :slot (let [kind (case b "[]" :any "[entry]" :entry (if (and (str/starts-with? b "[':") (not (tables a))) :member :key))]
                 (row :slot/of (id a) :slot/field (id b) :slot/node (id c) :slot/kind kind :slot/element (contains? #{:any :key} kind) :slot/first (or (= :any kind) (= "[0]" b))))
         :store (do (add (id c) :stored true) (row :store/base (id b) :store/field (id c) :store/node (id d)))
         :arg (row :arg/site (id a) :arg/index b :arg/node (id c))
         :param (row :param/of (id a) :param/index b :param/node (id c))
         :method (row :method/of (id a) :method/name b :method/function (id c))
         :method-call (row :method-call/site (id a) :method-call/name b :method-call/on (id c))
         :rest (row :rest/of (id a) :rest/index b :rest/node (id c))
         :cleans (doseq [k (if (= "*" b) kinds [(name b)])] (add (id a) :cleans (id (kind-name k))))
         :source (doseq [k kinds] (add (id a) :new (id (kind-name k))))
         :danger (row :danger/kind (id (kind-name a)) :danger/site (id b) :danger/node (id c))
         :leaves (row :leaves/site (id a) :leaves/resource (id b) :leaves/node (id c))
         (:realized :private :entry :walks :whole) (add (id a) op true)
         :sink (row :sink/kind (id (kind-name a)) :sink/node (id b))
         :region (add (id a) :region b)
         (:line :path) (add (id a) op b)
         :named (add (id a) :named true)
         :effect (add (id a) :effect (name b))
         :defined (do (add (id a) :path b) (when c (add (id a) :line c))
                      (when (models (first (str/split a #"/" 2))) (add (id a) :model true)))
         :unread (row :unread/path a :unread/line (or b 1) :unread/message c)
         (:model-of :table :request) nil))
     (persistent! @out))))
