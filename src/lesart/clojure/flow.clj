(ns lesart.clojure.flow
  "What moves where in Clojure source: facts for the rules in
  `lesart.clojure.rules`.

  Nothing is loaded. What the macros of Clojure do is written down here, and
  with `:expand` in the options somebody who has loaded the others can say what
  they turn into. The arguments of a macro that nobody knows are read as if it
  were a function, but for names that it seems to bind.

  A value is followed by the places it is at. Values in Clojure do not change,
  so a local name is no place of its own, just another word for where its value
  is. Only parameters, what `recur` sets, vars, and what is in an atom are."
  (:require [clojure.string :as str]
            [lesart.clojure :as reader :refer [head-name let-like parameters? resolve-name unqualified-name]]
            [lesart.clojure.library :as library]))

(set! *warn-on-reflection* true)

(declare value body invoke call-var function! copy! arities)

;; ---------------------------------------------------------------------------
;; Facts and places

(defn- fact [env & fact] (vswap! (:facts env) conj! (vec fact)) nil)

(defn- fresh [{:keys [file counter]}] (str file "#" (vswap! counter inc)))

;; A form that stands for the value at a place, or for nothing known.
(deftype ^:private Place [node])

(defn- place [node] (Place. node))

(defn- form-of [x] (if (instance? Place x) nil x))

(defn- at-line
  "Note where `form` is, for the place that has its value."
  [{:keys [line]} form]
  (when-let [l (:line (meta form))] (+ (long line) (dec (long l)))))

(defn- situated [{:keys [several code path] :as env} node form]
  (when-let [l (at-line env form)]
    (fact env :line node l)
    ;; The code does not say it if two files define the same, as `a.clj` and `a.cljs`.
    (when (contains? several code) (fact env :path node path)))
  node)

(defn- either
  "The place of what is at any of `nodes`."
  [env nodes]
  (let [nodes (distinct (remove nil? nodes))]
    (if (next nodes)
      (let [t (fresh env)] (doseq [n nodes] (fact env :assign t n)) t)
      (first nodes))))

(defn- derived
  "The place of something made of what is at `nodes`, like a text."
  [env nodes]
  (when-let [nodes (seq (distinct (remove nil? nodes)))]
    (let [t (fresh env)] (doseq [n nodes] (fact env :derives t n)) t)))

(defn- marked
  "Note in which code and line the place `t` is."
  [env t]
  (fact env :in t (:code env)) (situated env t (:form env)))

(defn- load! [env base key]
  (when base
    (let [t (fresh env)]
      (fact env :load t base key)
      (when (str/starts-with? key "['") (marked env t))
      t)))

(defn- store! [env base key node]
  (when (and base node) (fact env :store (fresh env) base key node)) node)

(defn- object!
  "A new collection. `slots` are pairs of a key and the place of its value. `over`
  is the place of one that it has all else from, and `type` what it is one of."
  [env kind slots & [over type]]
  (let [t (fresh env)]
    (fact env :new t t) (fact env kind t) (when (seq slots) (marked env t))
    (when over (fact env :over t over))
    (when type (fact env :type t (str "t:" type)))
    (when (:table env) (fact env :table t))
    (doseq [[key node] slots]
      (when node (fact env :slot t key node))
      (when (str/starts-with? key "['") (fact env :writes t key))
      ;; Also a constant takes the place of what was there.
      (when (and over (not (contains? #{"[]" "[entry]"} key))) (fact env :without t key)))
    t))

(defn- elements [env node] (load! env node "[*]"))

(defn- listed
  "A sequence of which any element is at one of `nodes`."
  [env & nodes]
  (when (some some? nodes) (object! env :sequence (map #(vector "[]" %) nodes))))

(defn- of-entries
  "A map of what is at `nodes`, pairs of a key and a value."
  [env nodes over]
  (object! env :mapping (mapcat (fn [e] [["[]" (load! env e "[1]")] ["[entry]" e]]) nodes) over))

(defn- entry [env k v] (when (or k v) (object! env :sequence [["[0]" k] ["[1]" v]])))

;; ---------------------------------------------------------------------------
;; Names and keys

(defn- keyword-of
  "`::name` comes out of the reader in a namespace that stands for this one."
  [env k]
  (if (= unqualified-name (namespace k)) (keyword (get-in env [:context :ns]) (name k)) k))

(defn- constant?
  [form]
  (or (keyword? form) (string? form) (number? form) (boolean? form) (nil? form) (char? form)))

(defn- key-of
  "What a value is stored under for the key `form`, `[]` if that is not known."
  [env form]
  (let [form (if (and (seq? form) (= 'quote (first form))) (second form) form)]
    (cond (keyword? form) (str "['" (keyword-of env form) "']")
          (string? form) (str "['\"" form "']")
          (integer? form) (str "[" form "]")
          :else "[]")))

(defn- local? [env symbol]
  (and (symbol? symbol) (nil? (namespace symbol)) (contains? (:locals env) (name symbol))))

(defn- full-name [env symbol] (resolve-name (:context env) symbol))

(defn- var-place [full] (str "v:" full))

;; ---------------------------------------------------------------------------
;; Destructuring

(defn- bind
  "`env` where `pattern` stands for the value at `node`."
  [env pattern node]
  (cond
    (symbol? pattern) (do (when (and node (re-matches #"(ring-|http-)?req(uest)?" (name pattern))) (fact env :request node))
                          (assoc-in env [:locals (name pattern)] node))
    (vector? pattern)
    (loop [env env i 0 [p & more :as all] pattern]
      (cond (empty? all) env
            (= '& p) (recur (bind env (first more) (if (zero? i) node (listed env (elements env node)))) i (rest more))
            (= :as p) (recur (bind env (first more) node) i (rest more))
            :else (recur (bind env p (load! env node (str "[" i "]"))) (inc i) more)))
    (map? pattern)
    (let [defaults (when (map? (:or pattern)) (:or pattern))
          ;; Defaults may use what is bound before.
          bound (reduce (fn [env [k v]]
                          (let [kind (when (keyword? k) (name k)) space (when (keyword? k) (namespace k))
                                space (if (= unqualified-name space) (get-in env [:context :ns]) space)
                                local (fn [env n key] (let [default (get defaults (symbol n)) node (load! env node key)]
                                                        (assoc-in env [:locals n] (if default (either env [node (value env default)]) node))))]
                            (cond
                              (#{"keys" "syms" "strs"} kind)
                              (reduce (fn [env x]
                                        (if-not (ident? x)
                                          env
                                          (let [x (if (keyword? x) (keyword-of env x) x) space (or (namespace x) space)]
                                            (local env (name x) (case kind
                                                                  "keys" (key-of env (keyword space (name x)))
                                                                  "strs" (key-of env (name x))
                                                                  "[]")))))
                                      env (when (vector? v) v))
                              (= :as k) (bind env v node)
                              (keyword? k) env
                              (symbol? k) (local env (name k) (key-of env v))
                              :else (bind env k (load! env node (key-of env v))))))
                        env pattern)]
      bound)
    :else env))

(defn- bindings
  "`env` after the pairs of a `let`."
  [env pairs]
  (reduce (fn [env [pattern init]] (bind env pattern (value env init))) env (partition-all 2 pairs)))

(defn- guessed
  "`env` with the names bound that a vector seems to bind."
  [env pattern]
  (if (vector? pattern) (bindings env pattern) env))

;; ---------------------------------------------------------------------------
;; Tests: what is known about a value where one holds

(def ^:private lets-nothing-through
  "Tests that only hold for a value of a kind that can do no harm."
  #{"number?" "int?" "integer?" "nat-int?" "pos-int?" "boolean?" "uuid?" "inst?" "double?" "float?"})

(defn- harmless
  "`env` where the value of a local name can do no harm, because it was checked."
  [env symbol]
  (if-let [node (when (local? env symbol) (get-in env [:locals (name symbol)]))]
    (let [t (fresh env)] (fact env :guards t node) (fact env :cleans t "*") (assoc-in env [:locals (name symbol)] t))
    env))

(defn- narrow?
  "Whether the pattern that the form `x` is lets only text through that somebody
  thought of, not anything as `.` and `[^/]` do. nil if the pattern is not known."
  [env x]
  (let [x (if (and (symbol? x) (not (local? env x))) (get-in env [:index (full-name env x) :value]) x)]
    (when (instance? java.util.regex.Pattern x)
      (let [s (str x)]
        (not (or (re-find #"\\[SDWHV]|\[\^" s)
                 (str/includes? (-> s (str/replace #"\\." "") (str/replace #"\[[^\]]*\]" "")) ".")))))))

(defn- where
  "`env` where `test` was `held?`."
  [env test held?]
  (if-not (seq? test)
    env
    (let [[head a b & more] test
          full (when (symbol? head) (when-not (local? env head) (full-name env head)))
          n (when (and full (str/starts-with? full "clojure.core/")) (subs full 13))]
      (cond
        (= "not" n) (where env a (not held?))
        (= "and" n) (if held? (reduce #(where %1 %2 true) env (rest test)) env)
        (= "or" n) (if held? env (reduce #(where %1 %2 false) env (rest test)))
        (not held?) env
        (= "re-matches" n) (if (false? (narrow? env a)) env
                               ;; Also `(re-matches #"…" (or x ""))`, `(str x)`.
                               (harmless env (if (and (seq? b) (#{"or" "str"} (head-name b)) (every? constant? (nnext b))) (second b) b)))
        (= "contains?" n) (harmless env b)
        (= "=" n) (cond more env (constant? a) (harmless env b) (constant? b) (harmless env a) :else env)
        (lets-nothing-through n) (harmless env a)
        (#{"clojure.core/parse-long" "clojure.core/parse-uuid"} full) (harmless env a)
        ;; `(#{"a" "b"} x)`, `(allowed x)` where that is a set.
        (set? head) (harmless env a)
        (and full (= :set (get-in env [:index full :value]))) (harmless env a)
        :else env))))

(defn- leaves?
  "If nothing after `form` runs, since it throws."
  [form]
  (and (seq? form)
       (case (head-name form)
         "throw" true
         "do" (leaves? (last form))
         false)))

(defn- after
  "`env` for what follows the statement `form`."
  [env form]
  (let [[_ test then else :as all] (when (seq? form) form)]
    (case (head-name form)
      ("when" "if") (cond (leaves? (if (= "when" (head-name form)) (last form) then)) (where env test false)
                          (and (= "if" (head-name form)) (= 4 (count all)) (leaves? else)) (where env test true)
                          :else env)
      ("when-not" "if-not") (if (leaves? (if (= "when-not" (head-name form)) (last form) then)) (where env test true) env)
      "assert" (where env test true)
      env)))

;; ---------------------------------------------------------------------------
;; Calls

(defn- site!
  "A new place for a call: in which code and function it is."
  [{:keys [code regions function] :as env} form]
  (let [s (fresh env)]
    (fact env :in s code)
    (when function (fact env :within s function))
    (doseq [r regions] (fact env :region s r))
    (situated env s (or form (:form env)))
    s))

(defn- library!
  "What is known about the function `full` of a library that is called at `s`."
  [{:keys [library arguments] :as env} s full nodes]
  (when-let [{:keys [danger cleans effect lazy parks]} (get library full)]
    (doseq [[kind which how] danger
            :let [shell (when (= :shell which) (first (keep-indexed (fn [i x] (when (#{"-c" "/c" "-Command"} x) (inc i))) arguments)))]
            [i node] (map-indexed vector nodes)
            :when (and node (or (= :all which) (= i which) (= i shell)))]
      (fact env :danger kind s (case how :first (load! env node "[0]") :each (load! env node "[]") :inside (let [t (fresh env)] (fact env :shows t node) t) node)))
    (when cleans (fact env :cleans s (if (= :all cleans) "*" (name cleans))))
    (doseq [e effect] (fact env :effect full e))
    (doseq [i lazy] (when-let [node (nth nodes i nil)] (fact env :lazy s node)))
    (when (and parks (:left-go env)) (fact env :region s "fn in go"))))

(defn- noted!
  "A call of a function of Clojure whose value is known, for what else it does."
  [{:keys [library] :as env} full nodes]
  (when (get library full)
    (let [s (site! env nil)]
      (fact env :names s full)
      (library! env s full nodes))))

(defn- call!
  "The value of calling what is at `function` with what is at `nodes`."
  [env function nodes & [form]]
  (when function
    (let [s (site! env form)]
      (fact env :call s function)
      (doseq [[i a] (map-indexed vector nodes) :when a] (fact env :arg s i a))
      s)))

(defn- outside!
  "The value of calling something that is not part of the program. It may call the
  functions it is given, and gives something made of its arguments."
  [env full nodes & [{:keys [nothing?]}]]
  (let [s (site! env nil)]
    (fact env :names s full)
    (library! env s full nodes)
    (doseq [[i a] (map-indexed vector nodes) :when a]
      (fact env :arg s i a) (when-not nothing? (fact env :derives s a) (fact env :may-call s a)))
    s))

(defn- method-call!
  "The value of calling the method `n` of the object at the first of `nodes`, if
  the program has methods of this name."
  [{:keys [java-methods] :as env} n nodes]
  (when (and (first nodes) (contains? java-methods n))
    (let [s (call! env (str "m:." n) nodes)] (fact env :method-call s n (first nodes)) s)))

(defn- function-of
  "A function that Clojure makes, from a function of `n` places to the place of
  what it returns."
  [env n f]
  (let [t (fresh env) places (vec (repeatedly n #(fresh env)))]
    (fact env :new t t) (fact env :function t (:code env))
    (doseq [[i p] (map-indexed vector places)] (fact env :param t i p))
    (when-let [r (f places)] (fact env :return t r))
    t))

(defn- arg [env form] {:form (form-of form) :node (value env form)})

(defn- arg-at [node] {:node node})

(defn- transducer?
  "If `form` makes a transducer, so `comp` runs it before those after it."
  [env form]
  (and (seq? form) (symbol? (first form)) (not (local? env (first form)))
       (let [full (full-name env (first form)) n (when full (when (str/starts-with? full "clojure.core/") (subs full 13)))]
         (or (and (= "comp" n) (some #(transducer? env %) (rest form)))
             (and (= 2 (count form)) (#{"map" "mapcat" "filter" "remove" "keep" "map-indexed" "take" "drop" "take-while" "drop-while" "partition-by" "partition-all" "interpose"} n))
             (and (= 1 (count form)) (#{"cat" "distinct" "dedupe"} n))))))

(defn- update-in!
  "`(update-in m path f)`, where `f` gives the new place for an old one."
  [env m path f]
  (if-let [[k & more] (seq path)]
    (let [key (key-of env k) old (load! env m key)
          new (if more (update-in! env old more f) (f old))]
      (when (or m new) (object! env :mapping [[key new] ["[entry]" (entry env nil new)]] m)))
    m))

(def ^:private same #{"seq" "vec" "set" "doall" "dorun" "reverse" "sort" "distinct" "dedupe" "take" "drop" "take-last" "drop-last" "identity" "with-meta" "vary-meta"
                      "not-empty" "to-array" "into-array" "object-array" "sequence" "eduction" "shuffle" "rseq" "cycle" "sorted-set" "transient" "persistent!" "persistent"
                      "ensure-reduced" "reduced" "unreduced" "clone" "aclone" "disj" "disj!" "realized?" "hash-set*" "take-nth" "nthnext*" "bound-fn*" "make-array" "subseq" "rsubseq" "copy"})

(def ^:private makes-text #{"str" "pr-str" "prn-str" "print-str" "println-str" "format" "subs" "name" "namespace" "keyword" "symbol" "char" "read-string" "bytes" "byte-array" "char-array" "find-keyword" "munge"
                            "re-find" "re-matches" "re-seq" "re-groups" "re-matcher" "file-seq" "tree-seq" "bean" "iterator-seq" "enumeration-seq" "resultset-seq" "xml-seq" "ex-info" "ex-message" "ex-data" "ex-cause"
                            "slurp" "gensym" "aget" "Throwable->map"})

(def ^:private tells-nothing
  "Functions whose answer holds nothing of their arguments that could be followed."
  #{"count" "=" "==" "not=" "<" ">" "<=" ">=" "contains?" "empty?" "every?" "not-every?" "not-any?" "nil?" "some?" "string?" "keyword?" "symbol?" "map?" "vector?" "set?" "seq?" "sequential?" "coll?" "fn?" "ifn?"
    "number?" "int?" "integer?" "pos?" "neg?" "zero?" "even?" "odd?" "+" "-" "*" "/" "+'" "-'" "*'" "inc" "dec" "inc'" "dec'" "quot" "rem" "mod" "max" "min" "compare" "hash" "identical?" "not" "boolean" "true?" "false?" "instance?" "satisfies?" "type" "class"
    "bit-and" "bit-or" "bit-xor" "bit-not" "bit-shift-left" "bit-shift-right" "unsigned-bit-shift-right" "bit-test" "bit-set" "bit-clear" "bit-and-not" "long" "int" "double" "float" "short" "byte" "bigint" "biginteger" "bigdec" "num" "rand" "rand-int" "range" "parse-long" "parse-double" "parse-boolean" "parse-uuid" "random-uuid" "uuid?" "ident?" "simple-symbol?" "qualified-symbol?"
    "simple-keyword?" "qualified-keyword?" "qualified-ident?" "simple-ident?" "associative?" "counted?" "sorted?" "reversible?" "indexed?" "seqable?" "list?" "record?" "char?" "boolean?" "nat-int?" "pos-int?" "neg-int?" "double?" "float?" "ratio?" "rational?" "decimal?" "inst?" "uri?" "bytes?" "any?" "var?" "delay?" "future?"
    "future-done?" "future-cancelled?" "reduced?" "volatile?" "special-symbol?" "class?" "distinct?" "unchecked-add" "unchecked-inc" "unchecked-dec" "unchecked-subtract" "unchecked-multiply" "unchecked-int" "unchecked-long" "unchecked-byte" "unchecked-char" "unchecked-add-int" "unchecked-inc-int" "unchecked-dec-int" "unchecked-subtract-int" "unchecked-multiply-int" "alength" "hash-combine" "hash-ordered-coll" "hash-unordered-coll" "mix-collection-hash" "rationalize" "numerator" "denominator" "abs" "infinite?" "NaN?" "inst-ms" "tagged-literal?"
    "unchecked-negate" "bit-count" "bit-flip" "find-ns" "ns-name" "the-ns" "all-ns" "create-ns" "ns-map" "ns-publics" "ns-interns" "ns-aliases" "ns-refers" "ns-imports" "loaded-libs" "system-time" "start" "remove-ns" "derive" "underive" "isa?" "parents" "ancestors" "descendants" "make-hierarchy" "prefer-method" "remove-method" "remove-all-methods" "prefers" "supers" "bases" "print-method" "enable-console-print!" "flush" "newline"})

(def ^:private reads-now
  "Functions that have gone through the sequence they are given when they return."
  #{"doall" "vec" "set" "sort" "reverse" "into-array" "to-array" "object-array" "shuffle" "sorted-set"})

(def ^:private reads-later #{"map" "keep" "mapcat" "map-indexed" "keep-indexed" "partition-by" "partition" "partition-all"})

(defn- mapped
  "What `f` gives for the elements of `colls`."
  [env f colls]
  (invoke env f (mapv #(arg-at (elements env (:node %))) colls)))

(defn- core
  "The place of what a function of `clojure.core` gives, `:unknown` if nothing is
  written down about it."
  [env n args]
  (let [[x y z & more] args nx (:node x) ny (:node y) nz (:node z) nodes (map :node args)
        in (fn [region] (update env :regions (fnil conj #{}) region))
        step (fn [f] (function-of env 1 (fn [[p]] (f p))))
        ;; the sequence `t` that reads the others when somebody looks at it
        later (fn [t] (if (reads-later n)
                        (let [t (or t (fresh env))] (doseq [c (rest nodes) :when c] (fact env :lazy t c)) t)
                        t))]
    (case n
      ("map" "mapv" "pmap" "keep") (if y (later (listed env (mapped env x (rest args)))) (step #(invoke env x [(arg-at %)])))
      ("map-indexed" "keep-indexed") (if y (later (listed env (invoke env x [(arg-at nil) (arg-at (elements env ny))]))) (step #(invoke env x [(arg-at nil) (arg-at %)])))
      "mapcat" (if y (later (listed env (elements env (mapped env x (rest args))))) (step #(elements env (invoke env x [(arg-at %)]))))
      ("filter" "remove" "take-while" "drop-while" "filterv")
      (if y (do (mapped env x [y]) ny) (step #(do (invoke env x [(arg-at %)]) %)))
      ("sort-by" "max-key" "min-key" "partition-by" "group-by" "dedupe-by" "split-with")
      (let [k (when y (invoke env x [(arg-at (if (#{"max-key" "min-key"} n) ny (elements env ny)))]))]
        (case n
          "group-by" (object! env :mapping [["[]" ny] ["[entry]" (entry env k ny)]])
          ("partition-by" "split-with") (listed env ny)
          ("max-key" "min-key") (either env (rest nodes))
          (last nodes)))
      ("run!" "every?" "not-any?" "not-every?") (do (mapped env x [y]) nil)
      "some" (mapped env x [y])
      ("reduce" "reductions")
      (let [t (fresh env) coll (or z y)]
        (some->> (invoke env x [(arg-at t) (arg-at (elements env (:node coll)))]) (fact env :assign t))
        (some->> (if z ny (elements env ny)) (fact env :assign t))
        (if (= "reductions" n) (listed env t) t))
      "reduce-kv"
      (let [t (fresh env) e (elements env nz)]
        (some->> (invoke env x [(arg-at t) (arg-at (load! env e "[0]")) (arg-at (either env [(load! env e "[1]") (load! env nz "[]")]))]) (fact env :assign t))
        (when ny (fact env :assign t ny))
        t)
      "transduce"
      (let [t (fresh env) coll (or (first more) z)
            element (invoke env x [(arg-at (elements env (:node coll)))])]
        (some->> (invoke env y [(arg-at t) (arg-at element)]) (fact env :assign t))
        (when (first more) (when nz (fact env :assign t nz)))
        t)
      "into" (let [e (cond z (invoke env y [(arg-at (elements env nz))]) y (elements env ny))]
               (cond (nil? y) nx
                     (map? (:form x)) (of-entries env [e] nx)
                     (coll? (:form x)) (object! env :sequence [["[]" e]] nx)
                     (or nx e) (either env [(object! env :sequence [["[]" e]] nx) (of-entries env [e] nx)])))
      ("concat" "interleave" "union") (either env nodes)
      "lazy-cat" (either env nodes)
      ("merge" "conj" "conj!" "cons")
      (case n
        "merge" (reduce (fn [a b] (cond (nil? a) b (nil? b) a :else (either env [a b]))) nil nodes)
        "cons" (if (or nx ny) (object! env :sequence [["[]" nx]] ny) nil)
        (when (some some? nodes)
          (if (vector? (:form y)) ; an entry of a map, or a vector in a list
            (either env [(object! env :sequence (map #(vector "[]" %) (rest nodes)) nx) (of-entries env (rest nodes) nx)])
            (object! env :sequence (mapcat #(vector ["[]" %] ["[entry]" %]) (rest nodes)) nx))))
      "merge-with" (let [all (either env (rest nodes)) v (load! env all "[]")] (when all (object! env :mapping [["[]" (invoke env x [(arg-at v) (arg-at v)])]] all)))
      ("first" "peek" "ffirst" "fnext" "second" "last" "rand-nth")
      (case n
        "first" (load! env nx "[first]") "second" (load! env nx "[1]") "ffirst" (load! env (load! env nx "[first]") "[first]")
        (elements env nx))
      ("rest" "next" "nthrest" "nthnext" "pop" "butlast" "subvec" "pop!") (listed env (elements env nx))
      "nth" (either env [(load! env nx (key-of env (:form y))) nz])
      ("get" "aget") (either env [(load! env nx (if (contains? y :form) (key-of env (:form y)) "[]")) nz])
      "get-in" (either env [(if (vector? (:form y)) (reduce #(load! env %1 (key-of env %2)) nx (:form y)) (derived env [nx])) nz])
      "find" (entry env ny (load! env nx (key-of env (:form y))))
      ("keys") (listed env (load! env (elements env nx) "[0]"))
      ("vals") (listed env (load! env nx "[]"))
      ("key") (load! env nx "[0]")
      ("val") (load! env nx "[1]")
      ("assoc" "assoc!" "struct-map*")
      (reduce (fn [m [k v]] (object! env :mapping [[(key-of env (:form k)) (:node v)] ["[entry]" (entry env (:node k) (:node v))]] m)) nx (partition 2 (rest args)))
      "assoc-in" (if (vector? (:form y)) (update-in! env nx (:form y) (constantly nz)) (either env [nx nz]))
      "update" (update-in! env nx [(:form y)] (fn [old] (invoke env z (cons (arg-at old) more))))
      "update-in" (if (vector? (:form y))
                    (update-in! env nx (:form y) (fn [old] (invoke env z (cons (arg-at old) more))))
                    (do (invoke env z (cons (arg-at (derived env [nx])) more)) nx))
      ("update-vals" "update-keys")
      (let [e (elements env nx) keys? (= "update-keys" n) r (invoke env y [(arg-at (load! env e (if keys? "[0]" "[1]")))])
            k (if keys? r (load! env e "[0]")) v (if keys? (load! env e "[1]") r)]
        (object! env :mapping [["[]" v] ["[entry]" (entry env k v)]]))
      ("dissoc" "dissoc!") (when nx (let [o (object! env :mapping [] nx)] (doseq [k (rest args) :let [key (key-of env (:form k))] :when (not= "[]" key)] (fact env :without o key)) o))
      "select-keys" (if (and nx (vector? (:form y))) (object! env :mapping (for [k (:form y) :let [key (key-of env k)]] [key (load! env nx key)])) nx)
      "zipmap" (let [k (elements env nx) v (elements env ny)] (object! env :mapping [["[]" v] ["[entry]" (entry env k v)]]))
      ("hash-map" "array-map" "sorted-map")
      (object! env :mapping (mapcat (fn [[k v]] [[(key-of env (:form k)) (:node v)] ["[entry]" (entry env (:node k) (:node v))]]) (partition 2 args)))
      ("list" "vector" "hash-set") (object! env :sequence (map-indexed (fn [i a] [(if (= "hash-set" n) "[]" (str "[" i "]")) a]) nodes))
      "list*" (object! env :sequence (map #(vector "[]" %) (butlast nodes)) (last nodes))
      ("partition" "partition-all" "split-at") (listed env (last nodes))
      "repeat" (listed env (last nodes))
      "repeatedly" (listed env (invoke env (last args) []))
      "iterate" (let [t (fresh env)] (when ny (fact env :assign t ny)) (some->> (invoke env x [(arg-at t)]) (fact env :assign t)) (listed env t))
      "flatten" (either env [(elements env nx) (listed env (elements env (elements env nx)))])
      "interpose" (listed env nx (elements env ny))
      "apply"
      (let [before (butlast (rest args)) end (last (rest args))]
        (if (or (nil? (:node end)) (vector? (:form end)))
          (invoke env x (concat before (if (vector? (:form end)) (map-indexed (fn [i form] {:form form :node (load! env (:node end) (str "[" i "]"))}) (:form end)) nil)))
          (let [e (elements env (:node end)) s (invoke env x (concat before (repeat 3 (arg-at e))))]
            s)))
      "partial" (function-of env 4 (fn [places] (invoke env x (concat (rest args) (map arg-at places)))))
      "comp" (let [fs (if (some #(transducer? env (:form %)) args) args (reverse args))]
               (function-of env 4 (fn [places] (:node (reduce (fn [given f] (arg-at (invoke env f (if (sequential? given) given [given])))) (mapv arg-at places) fs)))))
      ("complement" "memoize" "fnil" "bound-fn*" "completing") (if (= "complement" n) (function-of env 3 (fn [places] (invoke env x (map arg-at places)) nil)) nx)
      ("juxt") (function-of env 3 (fn [places] (object! env :sequence (map-indexed (fn [i f] [(str "[" i "]") (invoke env f (map arg-at places))]) args))))
      ("every-pred" "some-fn") (function-of env 1 (fn [[p]] (doseq [f args] (invoke env f [(arg-at p)])) nil))
      "constantly" (function-of env 0 (fn [_] nx))
      "trampoline" (let [r (invoke env x (rest args))] (either env [r (call! env r [])]))
      ("atom" "volatile!" "ref" "agent" "promise" "delay" "reduced" "chan")
      (let [o (object! env :state [["val" nx]])] o)
      ("deref" "force") (either env [(load! env nx "val") (method-call! env "deref" [nx])])
      ("reset!" "vreset!" "ref-set" "deliver" "reset-meta!") (store! env nx "val" ny)
      ("swap!" "vswap!" "alter" "commute" "send" "send-off" "swap-vals!" "reset-vals!")
      (let [v (if (= "reset-vals!" n) ny (invoke (if (#{"send" "send-off"} n) env (in n)) y (cons (arg-at (load! env nx "val")) (drop 2 args))))]
        (store! env nx "val" v)
        (if (str/ends-with? n "vals!") (listed env v (load! env nx "val")) v))
      "alter-var-root" (let [f (:form x) full (when (and (seq? f) (= 'var (first f))) (full-name env (second f))) v (invoke env y (cons (arg-at (when full (var-place full))) (drop 2 args)))]
                         (when (and full v) (fact env :assign (var-place full) v)) v)
      ("future-call" "bound-fn-call") (object! env :state [["val" (invoke env x [])]])
      ("add-watch") (do (invoke env z [(arg-at nil) (arg-at nx) (arg-at (load! env nx "val")) (arg-at (load! env nx "val"))]) nx)
      ("meta") nil
      ("ns-resolve" "resolve" "requiring-resolve" "find-var")
      (let [f (last args) s (when (seq? (:form f)) (second (:form f)))] (when (and (symbol? s) (namespace s)) (var-place (full-name (assoc-in env [:context :aliases] {}) s))))
      (cond (and (reads-now n) nx) (let [t (fresh env)] (fact env :assign t nx) (fact env :realized t) t)
            (same n) (if (#{"take" "drop" "take-last" "drop-last" "take-nth"} n) (last nodes) (either env (if (#{"disj" "with-meta" "vary-meta"} n) [nx] nodes)))
            (tells-nothing n) nil
            (= "line-seq" n) (outside! env "clojure.core/line-seq" nodes)
            (and (#{"re-find" "re-matches" "re-seq"} n) (narrow? env (:form (first args))))
            (when-let [t (derived env nodes)] (fact env :cleans t "*") t)
            (makes-text n) (if (= "slurp" n) (outside! env "clojure.core/slurp" nodes) (derived env nodes))
            :else :unknown))))

(defn- said
  "What a model says about a value, with a function of `lesart.model`."
  [env n [x y :as args]]
  (let [kind (when (keyword? (:form x)) (name (:form x)))]
    (case (if (or kind (= "from-outside" n)) n "made of")
      "from-outside" (let [t (fresh env)] (fact env :source t) t)
      "sink" (when (:node y) (fact env :sink kind (:node y)))
      "clean" (when-let [t (derived env [(:node y)])] (fact env :cleans t kind) t)
      "effect" (fact env :effect (:code env) kind)
      (derived env (map :node args)))))

(defn- room?
  "Whether there may be another copy of a function. Those that call each other many
  times would be copied without end."
  [{:keys [facts made most-copied]}]
  (< (+ (long @made) (count @facts)) (long most-copied)))

(defn- call-var
  "The value of calling the var `full` with `args`."
  [{:keys [index] :as env} full args]
  (let [nodes (map :node args) known (get index full)
        n (when (str/starts-with? full "clojure.core/") (subs full 13))
        found (if n (core env n args) :unknown)]
    (cond
      (str/starts-with? full "lesart.model/") (said env (subs full 13) args)
      (and (not= :unknown found) (not (:model known))) (do (when-not (= "slurp" n) (noted! env full nodes)) found)
      ;; `(->Point 1 2)` makes a new one here, not where `->Point` is defined.
      (:fields known) (object! env :mapping (map (fn [f node] [(str "[':" f "']") node]) (:fields known) nodes) nil (:type known))
      (= :record-of-map (:kind known)) (object! env :mapping nil (first nodes) (:type known))
      (and (:applies known) (< (count (:copies env)) 3) (not (contains? (:copies env) full))
           (room? env))
      (call! env (copy! env full known (count args)) nodes)
      known (let [{:keys [arities rest]} known n (count args)]
              (call! env (cond (contains? arities n) (str (var-place full) "|" n)
                               (and rest (>= n (long rest))) (str (var-place full) "|&")
                               :else (var-place full))
                     nodes))
      :else (outside! (assoc env :arguments (map :form args)) full nodes))))

(defn- invoke
  "The value of calling `f` with `args`, each a place and maybe the form that it is
  the value of."
  [env {:keys [form node]} args]
  (cond
    (keyword? form) (either env [(load! env (:node (first args)) (key-of env form)) (:node (second args))])
    (and (symbol? form) (not (local? env form))) (if-let [full (full-name env form)] (call-var env full args) (outside! env (str form) (map :node args)))
    (set? form) (:node (first args))
    (nil? node) (do (when (some :node args) (derived env (map :node args))))
    :else
    ;; A map or a set that is called looks something up.
    (either env [(call! env node (map :node args))
                 (when (and args (nil? (nnext args))) (either env [(load! env node (key-of env (:form (first args)))) (:node (second args))]))])))

;; ---------------------------------------------------------------------------
;; Functions

(def ^:private goes-through
  #{"map" "mapv" "keep" "mapcat" "map-indexed" "filter" "filterv" "remove" "run!" "every?" "some" "reduce" "reduce-kv" "into" "update-vals" "update-keys" "walk" "for" "doseq"
    "->" "->>" "some->" "some->>"})

(defn- walked
  "Which of `params` the function `self` with the body `forms` goes through, calling
  itself for the parts: by position."
  [self params forms]
  (let [inside? (fn [x] (some #(= self %) (tree-seq coll? seq x)))
        ;; The parameter, or `(seq x)`, `(vals x)`.
        all-of? (fn [p x] (or (= p x) (and (seq? x) (= 2 (count x)) (symbol? (first x)) (= p (second x)))))
        through (fn [x] (when (and (seq? x) (symbol? (first x)) (goes-through (name (first x))) (inside? (rest x)))
                          (let [[a] (rest x)] (if (and (#{"for" "doseq"} (name (first x))) (vector? a)) (take-nth 2 (rest a)) [a (last x)]))))
        colls (when (and self (inside? forms)) (mapcat through (tree-seq coll? seq forms)))]
    (keep-indexed (fn [i p] (when (and (symbol? p) (some #(all-of? p %) colls)) i)) params)))

(defn- arity!
  "The place of a function with these parameters. `this` is what the first one
  is for methods, and `around` gives the env from the first parameter."
  [env label [params & forms] & [around]]
  (let [g (fresh env) [fixed [_ more]] (split-with #(not= '& %) params)
        places (mapv (fn [p] (situated env (fresh env) p)) fixed) r (when more (fresh env))
        walks (walked (:self env) fixed forms)
        env (-> env (dissoc :self) (assoc :code label :function g :left-go (or (:left-go env) (contains? (:regions env) "go")) :regions #{} :recur (cond-> places r (conj r))))]
    (fact env :function g label)
    (doseq [[i p] (map-indexed vector places)] (fact env :param g i p) (marked env p))
    (doseq [i walks] (fact env :walks g) (fact env :whole (nth places i)))
    (when more
      (let [q (fresh env)]
        (fact env :rest g (count fixed) q) (fact env :new r r) (fact env (if (map? more) :mapping :sequence) r) (fact env :slot r "[]" q)))
    (let [env (cond-> env around (around (first places)))
          env (reduce (fn [env [pattern node]] (bind env pattern node)) env (map vector fixed places))
          env (if more (bind env more r) env)]
      (when-let [v (body env forms)] (fact env :return g v)))
    g))

(defn- arities
  "`[parameters form…]` of each arity in what follows the name of a function."
  [tail]
  (let [[_ more] (split-with (fn [x] (not (or (parameters? x) (and (seq? x) (parameters? (first x)))))) tail)]
    (if (vector? (first more)) [more] (filter #(and (seq? %) (parameters? (first %))) more))))

(defn- function!
  "The place of a function. `named` is called with each arity and its place."
  [env tail & [named around]]
  (let [env (dissoc env :table) t (fresh env)]
    (doseq [[params :as arity] (arities tail)]
      (let [g (arity! env (:code env) arity around)]
        (fact env :new t g)
        (when named (named params g))))
    t))

(defn- copy!
  "A function of the program by itself for one call, with `n` arguments. For one
  that applies a function it is given: otherwise each caller would get what the
  functions of all others return."
  [env full {:keys [tail context path line]} n]
  (let [t (fresh env) all (arities tail) exact (filter (fn [[params]] (and (not (some #{'&} params)) (= n (count params)))) all)
        env (-> env (assoc :context context :locals {} :self (symbol (name (symbol full))) :code full :form nil :line line :path path) (update :copies (fnil conj #{}) full))]
    (doseq [arity (or (seq exact) (seq (filter (fn [[params]] (some #{'&} params)) all)) all)]
      (let [g (arity! env full arity)] (fact env :named g) (fact env :new t g)))
    t))

(defn- fn-value [env tail]
  (if (symbol? (first tail))
    (let [t (fresh env) env (assoc-in env [:locals (name (first tail))] t)] (fact env :assign t (function! (assoc env :self (first tail)) (rest tail))) t)
    (function! env tail)))

(defn- methods!
  "The methods in `tail` of `type`, below the names of protocols and interfaces.
  `label` names a method, `fields` are what its object has."
  [env tail type label fields]
  (reduce
   (fn [protocol part]
     (cond
       (symbol? part) (full-name env part)
       (and (seq? part) (symbol? (first part)))
       (let [n (name (first part)) own (get-in env [:index protocol :methods n])
             around (fn [env this] (reduce (fn [env f] (assoc-in env [:locals (name f)] (load! env this (str "[':" (name f) "']")))) env fields))]
         (function! (assoc env :code (label n)) (rest part)
                    (fn [_ g] (if own (fact env :new (var-place own) g) (fact env :method type n g)))
                    around)
         protocol)
       :else protocol))
   nil tail)
  nil)

;; ---------------------------------------------------------------------------
;; Forms

(defn- body
  "The value of the last of `forms`."
  [env forms]
  (loop [env env [form & more] forms]
    (if more
      (do (value env form) (recur (after env form) more))
      (value env form))))

(defn- threaded
  "What a step of `->` or `->>` stands for."
  [x step last?]
  (cond (not (seq? step)) (with-meta (list step x) (meta step))
        last? (with-meta (concat step [x]) (meta step))
        :else (with-meta (list* (first step) x (rest step)) (meta step))))

(defn- thread [env x steps last?]
  (reduce (fn [node step] (value env (threaded (place node) step last?))) (value env x) steps))

(defn- looped
  "The value of `forms` where `recur` sets the names of `pairs`."
  [env pairs forms]
  (let [[env places] (reduce (fn [[env places] [pattern init]]
                               (let [t (fresh env)] (some->> (value env init) (fact env :assign t)) [(bind env pattern t) (conj places t)]))
                             [env []] (partition-all 2 pairs))]
    (body (assoc env :recur places) forms)))

(defn- each
  "`env` in the body of `for` and the like."
  [env pairs]
  (reduce (fn [env [pattern init]]
            (cond (= :let pattern) (bindings env init)
                  (keyword? pattern) (do (value env init) (where env init true))
                  :else (bind env pattern (elements env (value env init)))))
          env (partition-all 2 pairs)))

(defn- conditional [env test then else]
  (value env test)
  (either env [(when then (value (where env test true) then)) (when else (value (where env test false) else))]))

(defn- in-region
  "`env` for code that runs in `region`, :elsewhere for another thread."
  [env region]
  (if (= :elsewhere region)
    (update env :regions disj "go")
    (cond-> (update env :regions (fnil conj #{}) region)
      ;; In its own `go` it can wait again.
      (= "go" region) (dissoc :left-go))))

(def ^:private does
  "Macros that run what is in them, and give what the last form does."
  #{"do" "dosync" "time" "io!" "locking" "with-out-str" "with-in-str" "assert" "lazy-seq" "with-loading-context" "with-precision" "sync" "with-bindings" "with-bindings*" "bound-fn"})

(defn- definition!
  "The facts of a form that defines `target`. Answers the place of the var."
  [env head target tail]
  (let [full (str (get-in env [:context :ns]) "/" (name target)) v (var-place full)
        env (assoc env :code full :self target)]
    (fact env :defined full (:path env) (or (at-line env target) (:line env)))
    (when (or (= "defn-" head) (:private (meta target))) (fact env :private full))
    (when (and (= "defn" head) (= "-main" (name target))) (fact env :entry full))
    (cond
      (#{"def" "defonce"} head) (some->> (value (-> env (dissoc :self) (assoc :table true)) (last tail)) (fact env :assign v))
      :else (let [functions (function! env tail (fn [params g]
                                                  (when-not (= "defmacro" head)
                                                    (fact env :named g)
                                                    (fact env :new (str v "|" (if (some #{'&} params) "&" (count params))) g))))]
              (fact env :assign v functions)))
    v))

(defn- special
  "The value of a form of Clojure that is no call of a function, or `:none`."
  [env n [_ & args :as form]]
  (let [[a b c & more] args]
    (case n
      ("quote" "comment" "declare" "ns" "in-ns" "require" "use" "import" "refer-clojure" "defprotocol" "definterface" "gen-class" "set-warn-on-reflection") nil
      "if" (conditional env a b c)
      "if-not" (conditional env (list 'not a) b c)
      "when" (do (value env a) (body (where env a true) (rest args)))
      "when-not" (do (value env a) (body (where env a false) (rest args)))
      ("let" "let*") (body (bindings env a) (rest args))
      ("loop" "loop*") (looped env a (rest args))
      ("if-let" "if-some" "when-let" "when-some" "when-first")
      (let [[pattern init] a v (value env init) v (if (= "when-first" n) (elements env v) v)
            inner (where (bind env pattern v) init true)]
        (if (str/starts-with? n "if") (either env [(value inner b) (when c (value env c))]) (body inner (rest args))))
      "recur" (do (doseq [[t v] (map vector (:recur env) (mapv #(value env %) args)) :when v] (fact env :assign t v)) nil)
      ("fn" "fn*") (fn-value env args)
      ("letfn" "letfn*")
      (let [specs (filter seq? a) places (repeatedly (count specs) #(fresh env))
            env (reduce (fn [env [[f] t]] (assoc-in env [:locals (name f)] t)) env (map vector specs places))]
        (doseq [[[self & tail] t] (map vector specs places)] (fact env :assign t (function! (assoc env :self self) tail)))
        (body env (rest args)))
      "->" (thread env a (rest args) false)
      "->>" (thread env a (rest args) true)
      ("some->" "some->>") (thread env a (rest args) (= "some->>" n))
      ("cond->" "cond->>") (reduce (fn [node [test step]] (value env test) (either env [node (value (where env test true) (threaded (place node) step (= "cond->>" n)))])) (value env a) (partition 2 (rest args)))
      "as->" (reduce (fn [node step] (value (bind env b node) step)) (value env a) (drop 2 args))
      "doto" (let [v (value env a)] (doseq [step (rest args)] (value env (threaded (place v) step false))) v)
      ".." (value env (reduce (fn [x step] (if (seq? step) (list* '. x step) (list '. x step))) args))
      "cond" (loop [env env [[test then :as clause] & more] (partition-all 2 args) found []]
               (if-not clause
                 (either env found)
                 (do (value env test) (recur (where env test false) more (conj found (value (where env test true) then))))))
      "condp" (let [f (arg env a) x (value env b)]
                (loop [[one two three & left :as clauses] (cons c more) found []]
                  (cond (empty? clauses) (either env found)
                        (= 1 (count clauses)) (either env (conj found (value env one)))
                        :else (let [hit (invoke env f [(arg env one) (arg-at x)])
                                    ;; `(condp = x "a" …)` where `x` is one of a few.
                                    inner (if (and (constant? one) (symbol? b)) (harmless env b) env)]
                                (if (= :>> two)
                                  (recur left (conj found (invoke env (arg env three) [(arg-at hit)])))
                                  (recur (nnext clauses) (conj found (value inner two))))))))
      "case" (do (value env a)
                 (let [inner (if (symbol? a) (harmless env a) env)]
                   (either env (map (fn [[test then :as clause]] (if (next clause) (value inner then) (value env test))) (partition-all 2 (rest args))))))
      ("and" "or") (loop [env env [form & more] args found []]
                     (cond more (let [v (value env form)] (recur (where env form (= "and" n)) more (cond-> found (= "or" n) (conj v))))
                           :else (either env (conj found (value env form)))))
      ("for") (let [v (value env (second a)) t (or (listed env (value (each env (assoc (vec a) 1 (place v))) (cons 'do (rest args)))) (fresh env))]
                (when v (fact env :lazy t v))
                t)
      ("doseq") (do (body (each env a) (rest args)) nil)
      "dotimes" (do (body (bind env (first a) nil) (rest args)) nil)
      "while" (do (value env a) (body env (rest args)) nil)
      "with-open" (let [env (bindings env a)]
                    (let [v (body env (rest args)) line (site! env nil)]
                      (doseq [[pattern] (partition 2 a) :when (symbol? pattern) :let [r (get-in env [:locals (name pattern)])] :when (and v r)] (fact env :leaves line r v))
                      v))
      ("binding" "with-redefs") (do (doseq [[target init] (partition 2 a)]
                                      (let [v (value env init) full (when (symbol? target) (full-name env target))]
                                        (when (and full v (= "binding" n)) (fact env :assign (var-place full) v))))
                                    (body env (rest args)))
      "with-local-vars" (body (bindings env a) (rest args))
      "try" (let [clause (fn [form] (when (seq? form) (#{'catch 'finally} (first form))))]
              (doseq [[_ & forms] (filter #(= 'finally (clause %)) args)] (body env forms))
              (either env (cons (body env (remove clause args))
                                (for [[_ _ e & forms] (filter #(= 'catch (clause %)) args)] (body (bind env e nil) forms)))))
      "throw" (do (value env a) nil)
      ("delay" "future") (object! env :state [["val" (body env args)]])
      "var" (when (symbol? a) (some-> (full-name env a) var-place))
      "set!" (let [v (value env b)]
               (cond (symbol? a) (when-let [full (when-not (local? env a) (full-name env a))] (when v (fact env :assign (var-place full) v)))
                     (seq? a) (store! env (value env (or (second a) nil)) (str (first a)) v))
               v)
      "new" (outside! env (str (get-in env [:context :imports (str a)]) (when (get-in env [:context :imports (str a)]) ".") a "/new") (mapv #(value env %) (rest args)))
      "." (let [[method & given] (if (seq? b) b (rest args))
                method (str/replace (str method) #"^-" "")]
            (if (and (symbol? a) (not (local? env a)) (re-find #"^([^.]+\.)*[A-Z]" (name a)) (nil? (namespace a)))
              (outside! env (str a "/" method) (mapv #(value env %) given))
              (value env (list* (symbol (str "." method)) a given))))
      ("reify" "proxy" "reify*")
      (let [t (fresh env) type (str "t:" t) tail (if (= "proxy" n) (rest args) args) code (:code env)]
        (when (= "proxy" n) (run! #(value env %) (when (vector? b) b)))
        (if (= "proxy" n)
          (doseq [m (rest tail) :when (and (seq? m) (symbol? (first m)))]
            (function! env (rest m) (fn [_ g] (fact env :method type (name (first m)) g))))
          (methods! env tail type (constantly code) nil))
        (fact env :new t t) (fact env :sequence t) (fact env :type t type)
        t)
      ("deftype" "defrecord" "deftype*")
      (let [ns-name (get-in env [:context :ns]) label (str ns-name "/" (name a))]
        (fact env :defined label (:path env) (or (at-line env a) (:line env)))
        (methods! (assoc env :code label) (remove keyword? (drop 2 args)) (str "t:" label) (constantly label) (when (vector? b) b)) nil)
      ("extend-type") (do (methods! env (rest args) (str "t:" (or (when (symbol? a) (full-name env a)) a)) (constantly (:code env)) nil) nil)
      ("extend-protocol") (do (methods! env (cons a (remove symbol? (rest args))) (str "t:" a) (constantly (:code env)) nil) nil)
      "extend" (doseq [[p impl] (partition 2 (rest args)) :let [methods (get-in env [:index (when (symbol? p) (full-name env p)) :methods])]]
                 (if (map? impl)
                   (doseq [[k f] impl :let [v (value env f)] :when (and v (keyword? k))] (fact env :assign (if-let [own (get methods (name k))] (var-place own) (str "m:." (name k))) v))
                   (value env impl)))
      "defmethod" (let [full (when (symbol? a) (full-name env a)) tail (drop 2 args)
                        env (assoc env :code (or full (:code env)))]
                    (when full (some->> (fn-value env tail) (fact env :assign (var-place full)))) nil)
      "defmulti" (let [full (str (get-in env [:context :ns]) "/" (name a)) tail (drop-while #(or (string? %) (map? %)) (rest args))]
                   (fact env :defined full (:path env) (:line env))
                   ;; What picks the method gets the arguments as well.
                   (when-not (keyword? (first tail)) (some->> (value (assoc env :code full) (first tail)) (fact env :assign (var-place full)))) nil)
      ("defstruct") nil
      ("monitor-enter" "monitor-exit") nil
      (cond (does n) (body env args)
            (and (#{"def" "defn" "defn-" "defonce" "defmacro"} n) (symbol? a)) (definition! env n a (rest args))
            :else :none))))

(def ^:private known-macros
  "What macros of common libraries do with their arguments: run them one after
  the other, as Clojure's `let` does, or define something."
  {"clojure.core.async/go" [:does "go"] "clojure.core.async/thread" [:does :elsewhere] "clojure.core.async/io-thread" [:does :elsewhere] "clojure.core.async/go-loop" [:loop "go"]
   "cljs.core.async.macros/go" [:does "go"] "cljs.core.async.macros/go-loop" [:loop "go"]
   "clojure.test/testing" [:does nil] "clojure.test/is" [:does nil] "clojure.test/are" [:none] "clojure.test/deftest" [:define] "clojure.test/thrown?" [:does nil] "clojure.test/use-fixtures" [:does nil]
   "clojure.test.check.properties/for-all" [:let] "superv.async/go-try" [:does "go"] "superv.async/go-loop-try" [:loop "go"]})

(defn- called-in-template
  "The names that are called in what the syntax quotes of a macro give."
  [context tail]
  (into #{} (keep (fn [x] (when (and (seq? x) (= 'clojure.core/concat (first x)))
                            (let [[l q] (when (seq? (second x)) (second x))]
                              (when (and (= 'clojure.core/list l) (seq? q) (= 'quote (first q)) (symbol? (second q)))
                                (resolve-name context (second q)))))))
        (tree-seq coll? seq tail)))

(defn- from-templates
  "The functions that a use of the macro `full` calls, also through other macros."
  [index full]
  (loop [now [full] seen #{full} found #{}]
    (if-let [[m & more] (seq now)]
      (let [names (remove seen (:runs (get index m)))]
        (recur (into (vec more) (filter #(= :macro (:kind (get index %)))) names)
               (into seen names)
               (into found (filter #(contains? #{:function :multimethod} (:kind (get index %)))) names)))
      found)))

(defn- expanding
  "What `expand` makes of a form. It runs macros, which can fail for other reasons
  than a mistake in the form, as when their namespace is not loaded."
  [expand ns-name form]
  (try (expand ns-name form)
       (catch VirtualMachineError e (throw e))
       (catch Throwable _ nil)))

(defn- macro
  "The value of a form whose head `full` is not a function that is known, `:none`
  if it does not look like a macro."
  [{:keys [index expand context] :as env} full [head & args :as form]]
  (let [[what region] (or (known-macros full) (known-macros (str/replace full #"^cljs\." "clojure."))) n (name head) channel #(object! env :state [["val" %]])]
    (case what
      :does (let [v (body (cond-> env region (in-region region)) (cond->> args (= "superv.async/go-try" full) rest))] (if (re-find #"async/(go|thread|io-thread)" full) (channel v) v))
      :loop (channel (looped (in-region env region) (first (filter vector? args)) (rest (drop-while (complement vector?) args))))
      :let (body (bindings env (first args)) (rest args))
      :define (do (when (symbol? (first args)) (fact env :entry (str (:ns context) "/" (name (first args)))))
                  (definition! env "defn" (first args) (cons [] (rest args))))
      :none nil
      (let [expanded (when expand (expanding expand (:ns context) form))]
        (cond
          (and expanded (not= expanded form)) (value env (if (instance? clojure.lang.IObj expanded) (vary-meta expanded #(merge (meta form) %)) expanded))
          (or (= :macro (:kind (get index full))) (nil? (get index full)))
          (cond
            (and (vector? (first args)) (re-matches let-like n)) (body (guessed env (first args)) (rest args))
            (and (str/starts-with? n "def") (symbol? (first args)) (next args) (not (str/starts-with? n "default")))
            (if (seq (arities (rest args)))
              (definition! env "defn" (first args) (rest args))
              (let [env (assoc env :code (str (:ns context) "/" (name (first args)))) _ (fact env :defined (:code env) (:path env) (:line env)) v (either env (mapv #(value env %) (rest args)))]
                (when v (fact env :assign (var-place (:code env)) v))
                nil))
            (= :macro (:kind (get index full)))
            (do (fact env :unexpanded (:code env) full)
                (doseq [f (from-templates index full)] (call! env (var-place f) []))
                (if (and (vector? (first args)) (even? (count (first args))) (every? #(or (symbol? %) (map? %) (vector? %)) (take-nth 2 (first args))))
                  (body (guessed env (first args)) (rest args))
                  (last (mapv #(value env %) args))))
            :else :none)
          :else :none)))))

(defn- core-async
  "The value of a function of core.async."
  [env n args]
  (let [[x y] args nx (:node x)]
    (case n
      ("<!" "<!!" "poll!") (load! env nx "val")
      (">!" ">!!" "offer!" "put!") (do (store! env nx "val" (:node y)) (when-let [f (nth args 2 nil)] (invoke env f [])) nil)
      "take!" (invoke env y [(arg-at (load! env nx "val"))])
      ("chan" "promise-chan") (object! env :state [["val" nil]])
      nil)))

(defn- interop
  "`(.method object argument…)`: a method that the program has itself, or
  something made of the object."
  [env head args]
  (let [n (str head) nodes (mapv #(value env %) args)]
    (if (str/starts-with? n ".-")
      (load! env (first nodes) (str "[':" (subs n 2) "']"))
      (either env [(method-call! env (subs n 1) nodes) (outside! env n nodes)]))))

(defn- list-value [env [head & args :as form]]
  (let [env (if (:line (meta form)) (assoc env :form form) env)]
    (cond
      (nil? head) nil
      (not (symbol? head)) (invoke env (arg env head) (mapv #(arg env %) args))
      (local? env head) (invoke env (arg env head) (mapv #(arg env %) args))
      :else
      (let [plain (name head) full (full-name env head)
            core? (and full (str/starts-with? full "clojure.core/"))
            n (cond core? (subs full 13) (and (nil? full) (nil? (namespace head))) plain)
            found (if (and n (or core? (special-symbol? (symbol plain)) (#{"." "new" "try" "catch" "finally" "set!" "var" "quote" "def" "fn*" "let*" "loop*" "reify*" "letfn*" "case*"} plain))) (special env n form) :none)]
        (cond
          (not= :none found) found
          ;; Also `(Statement/.executeQuery statement sql)`.
          (and (nil? full) (str/starts-with? plain ".") (not= ".." plain)) (interop env (symbol plain) args)
          (and (nil? (namespace head)) (str/ends-with? plain ".") (> (count plain) 1))
          (let [c (subs plain 0 (dec (count plain))) known (get (:index env) (or (some-> (full-name env (symbol c))) (str (get-in env [:context :ns]) "/" c)))]
            (if-let [fields (:fields known)]
              (object! env :mapping (map (fn [f node] [(str "[':" f "']") node]) fields (mapv #(value env %) args)) nil (:type known))
              (outside! env (str (when-let [p (get-in env [:context :imports c])] (str p ".")) c "/new") (mapv #(value env %) args))))
          (nil? full) (let [nodes (mapv #(value env %) args) space (namespace head) package (when space (get-in env [:context :imports space]))]
                        (outside! env (str (when package (str package ".")) head) nodes))
          :else
          (let [found (if core? :none (macro env full form)) n (second (re-matches #"clojure\.core\.async/(.*)" full))]
            (cond (not= :none found) found
                  (and n (#{"<!" "<!!" ">!" ">!!" "take!" "put!" "offer!" "poll!" "chan" "promise-chan"} n))
                  (let [args (mapv #(arg env %) args)] (noted! env full (map :node args)) (core-async env n args))
                  :else (invoke env {:form head} (mapv #(arg env %) args)))))))))

(defn- value
  "The place of the value of `form`, nil if there is nothing to know."
  [env form]
  (cond
    (instance? Place form) (.-node ^Place form)
    (symbol? form) (cond (local? env form) (get-in env [:locals (name form)])
                         :else (when-let [full (full-name env form)]
                                 (cond (get (:index env) full) (var-place full)
                                       ;; A function of Clojure where a value is needed.
                                       (str/starts-with? full "clojure.core/")
                                       (when-not (or (contains? tells-nothing (subs full 13)) (:in-core env))
                                         (function-of env 3 (fn [places] (let [env (assoc env :in-core true) v (core env (subs full 13) (mapv arg-at places))] (if (= :unknown v) (derived env places) v)))))
                                       :else (var-place full))))
    (seq? form) (list-value env form)
    (map? form) (object! env :mapping (mapcat (fn [[k v]] (let [nk (value env k) nv (value env v)] [[(key-of env k) nv] ["[entry]" (entry env nk nv)]])) form))
    (vector? form) (object! env :sequence (map-indexed (fn [i x] [(str "[" i "]") (value env x)]) form))
    (set? form) (object! env :sequence (map #(vector "[]" (value env %)) form))
    :else nil))

;; ---------------------------------------------------------------------------
;; What a program has

(defn- defined
  "What a top-level form defines, as `{name description}`."
  [{:keys [ns] :as context} form]
  (let [head (head-name form) [_ target & tail] (when (seq? form) form) full (when (symbol? target) (str ns "/" (name target)))
        of-function (fn [tail] (let [params (map first (arities tail))]
                                 {:arities (into #{} (comp (remove #(some #{'&} %)) (map count)) params)
                                  :rest (some #(when (some #{'&} %) (count (take-while (complement #{'&}) %))) params)}))]
    (cond
      (contains? #{"do" "let" "when" "when-not" "if"} head) (into {} (map #(defined context %)) (rest form))
      (nil? full) nil
      :else
      (case head
        ("defn" "defn-") {full (assoc (of-function tail) :kind :function :tail tail :context context)}
        "defmacro" {full {:kind :macro :runs (called-in-template context tail)}}
        ("def" "defonce") {full (cond (set? (last tail)) {:kind :var :value :set}
                                      (instance? java.util.regex.Pattern (last tail)) {:kind :var :value (last tail)}
                                      :else {:kind :var})}
        "defmulti" {full {:kind :multimethod}}
        ("defprotocol" "defprotocol+") (let [methods (into {} (for [m tail :when (and (seq? m) (symbol? (first m)))] [(name (first m)) (str ns "/" (name (first m)))]))]
                                         (into {full {:kind :protocol :methods methods}} (for [[_ m] methods] [m {:kind :protocol-method}])))
        ("deftype" "defrecord") (let [fields (when (vector? (first tail)) (mapv name (filter symbol? (first tail)))) record {:kind :type :fields fields :type full}]
                                  (cond-> {full record (str ns "/->" (name target)) record}
                                    (= "defrecord" head) (assoc (str ns "/map->" (name target)) {:kind :record-of-map :type full})))
        "deftest" {full {:kind :function :arities #{0}}}
        "declare" (into {} (for [s (rest form) :when (symbol? s)] [(str ns "/" (name s)) {:kind :declared}]))
        (when (and head (str/starts-with? head "def") (not (#{"defmethod" "definterface" "default"} head))) {full {:kind :var}})))))

(def ^:private applying
  "Which arguments functions of Clojure call."
  (merge (zipmap ["map" "mapv" "pmap" "keep" "map-indexed" "keep-indexed" "mapcat" "filter" "filterv" "remove" "run!" "some" "every?" "reduce" "reduce-kv" "sort-by" "group-by" "partition-by"
                  "take-while" "drop-while" "iterate" "repeatedly" "trampoline" "apply" "partial" "some-fn" "every-pred" "complement" "memoize"] (repeat #{0}))
         {"update" #{2} "update-in" #{2} "update-vals" #{1} "update-keys" #{1} "swap!" #{1} "vswap!" #{1} "alter" #{1} "send" #{1} "into" #{1} "transduce" #{0 1}
          "comp" (set (range 6)) "juxt" (set (range 6))}))

(defn- message [^Throwable e] (first (str/split-lines (or (ex-message e) (str (class e))))))

(defn- applied
  "Which parameters of functions are called, `{name #{index}}`: by the function
  itself, or by one that it gives them to."
  [index]
  (let [uses (for [[n {:keys [tail context]}] index :when tail]
               [n (vec (for [[params & forms] (arities tail)
                             :let [at (into {} (keep-indexed (fn [i p] (when (symbol? p) [p i]))) (remove #{'&} params))]
                             body forms, form (tree-seq coll? seq body)
                             :when (and (seq? form) (symbol? (first form)))
                             use (let [[head & args] form]
                                   (cons (when-let [i (at head)] [i :itself])
                                         (when (and (not (at head)) (some at args))
                                           (let [full (resolve-name context head)]
                                             (keep-indexed (fn [j a] (when-let [i (at a)] [i full j])) args)))))
                             :when use]
                         use))])]
    (loop [found {}]
      (let [calls? (fn [full j] (contains? (if (str/starts-with? (str full) "clojure.core/") (applying (subs full 13)) (found full)) j))
            more (into {} (keep (fn [[n uses]] (when-let [is (seq (keep (fn [[i full j]] (when (or (= :itself full) (calls? full j)) i)) uses))] [n (set is)]))) uses)]
        (if (= more found) found (recur more))))))

(defn- unannotated
  "`form` without the types that Schema and Malli have in `(s/defn f :- s/Str [x :- s/Int] …)`."
  [form]
  (if (and (seq? form) (symbol? (first form)) (namespace (first form)) (#{"defn" "defn-" "defrecord" "defmethod"} (head-name form)))
    (let [plain (fn [xs] (loop [[x & more :as all] xs found []]
                           (cond (empty? all) found
                                 (= :- x) (recur (rest more) found)
                                 :else (recur more (conj found x)))))
          parameters (fn [x] (if (and (vector? x) (some #{:-} x)) (with-meta (plain x) (meta x)) x))]
      (with-meta (apply list (map (fn [x] (if (and (seq? x) (vector? (first x))) (with-meta (apply list (parameters (first x)) (rest x)) (meta x)) (parameters x)))
                                  (plain form)))
        (meta form)))
    form))

(defn- forms-of
  "The forms of a file as `{:form :written :context :line :text :defines}`, where
  `:written` still has the types that are not in `:form`, and in the metadata `:unread`, `[line message]` of what could not be read."
  [{:keys [platform]} path text]
  (let [slices (reader/slices text) all (reader/platforms (reader/extension path) [:clj]) platform (if (and platform (next all)) platform (first all))
        read (for [{:keys [context form line error] :as slice} (reader/read-slices slices platform {:positions true})]
               (try (let [form (unannotated form)]
                      ;; What is too deep to go through is so here, and not where all files are looked at.
                      (dorun (tree-seq coll? seq form))
                      (assoc slice :form form :written (:form slice) :defines (defined context form)))
                    (catch Exception e (assoc slice :form nil :error (or error (message e))))
                    (catch StackOverflowError _ (assoc slice :form nil :error "Nested too deeply"))))]
    (with-meta (filterv (comp some? :form) read)
      {:unread (cond-> (vec (for [{:keys [line error]} read :when error] [line error]))
                 (meta slices) (conj ((juxt :line :error) (meta slices))))})))

(defn- own-methods
  "The methods that types in `form` have for interfaces of Java."
  [form]
  (when (and (seq? form) (#{"deftype" "defrecord" "reify" "proxy" "defn" "defn-" "def" "extend-type"} (head-name form)))
    (->> (tree-seq coll? seq form) (filter seq?) (keep #(when (and (symbol? (first %)) (parameters? (second %))) (name (first %)))) set)))

(defn- used
  "What a form uses of the program, `[code name]`. `code` is the definition around
  it: some have more than one inside, as in a `let`. Also what is quoted counts,
  a macro may use it, and what is in the metadata, as in `^{:schema s} f`."
  [{:keys [index]} {:keys [context written]}]
  (let [children (fn [x] (concat (when (coll? x) (seq x)) (vals (dissoc (meta x) :line :column :end-line :end-column))))
        inner (fn [x] (when (and (seq? x) (symbol? (second x)))
                        (let [full (str (:ns context) "/" (name (second x)))]
                          (when (and (contains? index full) (contains? (defined context (unannotated x)) full)) full))))
        ;; A list, since code can be deep.
        found (volatile! (transient #{}))]
    (loop [[[code x] & left] (list [(str (:ns context)) written])]
      (let [code (or (inner x) code)]
        (when (symbol? x)
          (when-let [n (resolve-name context x)]
            (when (and (contains? index n) (not= n code)) (vswap! found conj! [code n]))))
        (let [left (into left (map #(vector code %)) (when-not (= "declare" (head-name x)) (children x)))]
          (when (seq left) (recur left)))))
    (sort (persistent! @found))))

(defn- file-facts [{:keys [names-only most] :as opts} {:keys [index several methods made most-copied] :as program} model? [path forms]]
  (let [names-only? (and names-only (names-only path))
        facts (volatile! (transient []))
        base {:facts facts :counter (volatile! 0) :file path :path path :index index :several several :java-methods methods :made made :most-copied most-copied
              :library (merge library/functions (:library opts))
              :expand (when-not model? (:expand opts)) :locals {} :regions #{}}]
    (doseq [[line message] (:unread (meta forms))] (vswap! facts conj! [:unread path line message]))
    (doseq [form forms, [code used] (used program form)] (vswap! facts conj! [:uses code used]))
    (if names-only?
      (doseq [{:keys [line defines]} forms, full (sort (keys defines))]
        (vswap! facts conj! [:defined full path line])
        ;; What nothing uses is no mistake here.
        (vswap! facts conj! [:entry full]))
      (doseq [{:keys [form context line]} forms]
        (when (and most (< (long most) (+ (long @made) (count @facts))))
          (throw (ex-info "This program is too much to follow" {:type :lesart.clojure/too-much})))
        (try
          (value (assoc base :context context :line line :code (str (:ns context)) :form nil) form)
          (catch StackOverflowError _ (vswap! facts conj! [:unread path line "Nested too deeply"]))
          (catch Exception e (vswap! facts conj! [:unread path line (message e)])))))
    (doseq [ns-name (distinct (keep (comp :ns :context) forms))]
      ;; For what is in no definition. It has no line.
      (vswap! facts conj! [:defined (str ns-name) path nil])
      (when model? (vswap! facts conj! [:model-of ns-name])))
    (let [facts (persistent! @facts)] (vswap! made + (count facts)) facts)))

(defn program
  "The facts of `files`, `[path text]` for each. The options:

    :expand    a function of the name of a namespace and a form that calls a
               macro, which answers what that turns into, or nil
    :models    more files, that say what libraries do. They count instead of
               files that define the same
    :library   what functions of more libraries do, see `lesart.clojure.library`
    :names-only  a function of the path of a file, whether to read only which names
               it defines and uses: for tests, say, which can be half of the code
    :platform  what to read of `.cljc` files, `:clj` unless told otherwise
    :most      how many facts there may be. If there are more, this throws with the
               `:type` `:lesart.clojure/too-much`"
  [{:keys [models] :as opts} files]
  (let [read (fn [files] (mapv (fn [[path text]] [path (forms-of opts path text)]) (filter #(reader/clojure-file? (first %)) files)))
        own (read files) models (read models)
        definitions (fn [read] (for [[path forms] read, {:keys [line defines]} forms, [n d] defines] [n (assoc d :path path :line line)]))
        own-index (definitions own)
        ;; What the program declares first and defines later. Models count more.
        index (-> {} (into own-index) (into (map (fn [[n d]] [n (assoc d :model true)])) (definitions models)))
        index (reduce (fn [index [n is]] (assoc-in index [n :applies] is)) index (applied index))
        ;; Definitions and namespaces that are in more than one file.
        several (into #{} (keep (fn [[n paths]] (when (next paths) n)))
                      (reduce (fn [found [n path]] (update found n (fnil conj #{}) path)) {}
                              (concat (map (fn [[n {:keys [path]}]] [n path]) own-index)
                                      (for [[path forms] own, n (distinct (map (comp str :ns :context) forms))] [n path]))))
        methods (into #{} (mapcat (fn [[_ forms]] (mapcat (comp own-methods :form) forms))) own)
        program {:index index :several several :methods methods :made (volatile! 0)
                 ;; Without copies there are some 0.2 facts for each character.
                 :most-copied (+ 2000000 (quot (long (transduce (map (comp count second)) + files)) 2))}]
    (-> (reduce (fn [found file] (into found (file-facts opts program false file))) [] own)
        (as-> found (reduce (fn [found file] (into found (file-facts opts program true file))) found models)))))
