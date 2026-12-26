(ns lesart.python.flow
  "What moves where in Python source: facts for `lesart.flow`."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [lesart.python :as python]
            [lesart.tree-sitter :as tree-sitter]))

(set! *warn-on-reflection* true)

(def ^:private text-of @#'python/text-of)
(def ^:private field @#'python/field)
(def ^:private typed @#'python/typed)
(def ^:private type? @#'python/type?)
(def ^:private undecorated @#'python/undecorated)
(def ^:private bindings @#'python/bindings)
(def ^:private absolute @#'python/absolute)
(def ^:private targets @#'python/targets)
(def ^:private module-parts @#'python/module-parts)

(declare constant either between found qualified versioned? now narrowed truthy? value bind! run! annotate subscript-name store!)

(defn- fact [env & fact] (vswap! (:facts env) conj! (vec fact)) nil)

(defn- fresh
  "A new place for a value, in the code that is being read."
  [{:keys [module counter]}]
  (str module "#" (vswap! counter inc)))

(defn- assign [env to from] (when (and to from) (fact env :assign to from)))

(defn- derived
  "The place of text made of what is at `nodes`, or of what they hold."
  [env nodes]
  (when-let [nodes (and (:text? env) (seq (remove nil? nodes)))]
    (let [t (fresh env)] (doseq [n nodes] (fact env :derives t n)) t)))

(defn- opaque
  "The place of a value of which nothing is known but that it is made of what is
  at `nodes`."
  [env & [nodes]]
  (let [t (fresh env)] (fact env :new t "?") (doseq [n nodes :when n] (fact env :derives t n)) t))

(defn- load! [{:keys [code bases] :as env} base name]
  (when base (let [t (fresh env)] (fact env :load t base name) (fact env :in t code) (vswap! bases assoc t base) t)))

(defn- call! [{:keys [code] :as env} site function arguments]
  (when function
    (fact env :call site function) (when code (fact env :in site code))
    (doseq [[i a] (map-indexed vector arguments) :when a] (fact env :arg site i a))
    site))

(defn- calls-method
  "A call that Python makes by itself, like that of `__iter__`."
  [env base name & arguments]
  (when base (call! env (fresh env) (load! env base name) arguments)))

(defn- store! [{:keys [code scopes] :as env} object name from]
  (let [t (fresh env) class (when (= object (:self env)) (some #(when (= :class (:kind %)) (:name %)) scopes))]
    (fact env :store t object name from) (fact env :in t code)
    (when class (fact env :stores class name))))

(defn- hashed!
  "The value at `key` is looked for among those of `object`."
  [{:keys [code] :as env} key object]
  (when (and key object) (let [t (fresh env)] (fact env :hashed t key object) (fact env :in t code))))

(defn- key-of [name] (str "['" name "']"))

(defn- container
  "A new list, dict or the like, with `slots` of what it holds."
  [env slots & [kind]]
  (let [t (fresh env)]
    (fact env :new t t) (fact env (if (= :hashing kind) :container (or kind :container)) t)
    (when (= :hashing kind)
      (fact env :hashing t)
      (doseq [[_ node] slots] (hashed! env node t)))
    (when (= :mapping kind)
      (doseq [[name node] slots :when (= "[key]" name)] (hashed! env node t)))
    (doseq [[name node] slots :when node] (fact env :slot t name node))
    t))

(defn- elements
  "What one gets when iterating."
  [env node & [async?]]
  (when node
    (let [t (load! env node "[*]") it (calls-method env node (if async? "__aiter__" "__iter__"))]
      (assign env t (calls-method env it (if async? "__anext__" "__next__")))
      t)))

;; ---------------------------------------------------------------------------
;; Names

(defn- place [{:keys [kind name]} variable] (str name (if (= :function kind) ":" ".") variable))

(defn- variable
  "The place of a variable, or nil if nothing binds it."
  [scopes name]
  (loop [[{:keys [kind names] :as scope} & outer] scopes inner? true]
    (when scope
      (let [found (when (or inner? (not= :class kind)) (:kind (first (get names name))))]
        (cond (nil? found) (recur outer false)
              (= :global found) (place (last (cons scope outer)) name)
              (= :nonlocal found) (recur outer false)
              :else (place scope name))))))

(defn- scope [{:keys [file]} kind name nodes extra]
  {:kind kind :name name :names (merge (bindings file nodes) (into {} (map (fn [n] [n [{:kind :variable}]])) extra))})

(defn- nodes-in
  "Those of a type in the same scope."
  [node & types]
  (filter #(apply type? % types)
          (tree-seq #(seq (:children %)) (fn [n] (remove #(type? % "function_definition" "class_definition" "lambda") (:children n))) node)))

;; ---------------------------------------------------------------------------
;; Functions and classes

(defn- parameters
  "What the parameters of a function are, in order."
  [{:keys [file]} node]
  (let [text #(text-of file %)
        name-in (fn [p] (first (filter #(type? % "identifier") (tree-seq :children :children p))))]
    (loop [[p & more] (remove #(type? % "comment") (:children (field node "parameters"))) kind :any found []]
      (if-not p
        found
        (let [splat (some #(when (type? % "list_splat_pattern" "dictionary_splat_pattern") %) (cons p (:children p)))
              base {:name (some-> (or (field p "name") (name-in p)) text) :annotation (field p "type") :default (field p "value")}]
          (case (:type p)
            ("positional_separator") (recur more kind found)
            ("keyword_separator") (recur more :keyword found)
            (cond (type? splat "list_splat_pattern") (recur more :keyword (conj found (assoc base :kind :rest)))
                  (type? splat "dictionary_splat_pattern") (recur more kind (conj found (assoc base :kind :keywords)))
                  :else (recur more kind (conj found (assoc base :kind kind))))))))))

(defn- function!
  "The facts of a function or lambda called `name`. Defaults are values of the
  scope around it."
  [{:keys [scopes] :as env} name node {:keys [class static? class-method? creates? body]}]
  (let [params (parameters env node) binds? (or creates? (not static?))
        lambda? (type? node "lambda")
        inner (scope env :function name (if lambda? [] body) (map :name params))
        inner (update inner :names (fn [names] (reduce (fn [m p] (update m p #(into [{:kind :variable}] %))) names (map :name params))))
        at #(place inner %)
        self (when binds? (first (filter #(= :any (:kind %)) params)))
        env' (cond-> (assoc env :scopes (cons inner scopes) :code name :narrowed nil :versions nil) (and class self) (assoc :self (at (:name self))))
        result (str name ":return")
        yields (if lambda? (nodes-in (field node "body") "yield") (mapcat #(nodes-in % "yield") body))
        returned (if (seq yields) (str name ":yields") result)
        binds (when (or (not static?) creates?) (str name "^"))]
    (fact env :function name name) (when (:model? env) (fact env :model name))
    (when binds
      (fact env :function binds name) (fact env (if creates? :creates :binds) name binds)
      (when self
        (fact env :self binds (at (:name self)))
        ;; An instance of the class, or of one that has this method from it.
        (when class (fact env :receives (at (:name self)) class name (if (or creates? class-method?) :class :instance)))))
    (when class-method? (fact env :class-method name))
    (when (seq yields)
      (fact env :new returned returned) (fact env :container returned) (fact env :slot returned "[]" (str name ":yield")))
    (doseq [[f shift] (cond-> [[name 0]] binds (conj [binds 1]))]
      (fact env :return f returned)
      (reduce (fn [i {:keys [name kind]}]
                (let [node (at name) j (- (long i) (long shift))]
                  (case kind
                    :any (do (when (<= 0 j) (fact env :param f j node) (fact env :param-name f (key-of name) node)) (inc (long i)))
                    :keyword (do (fact env :param-name f (key-of name) node) i)
                    :rest (do (fact env :rest f (max 0 j) (str node "[]")) i)
                    :keywords (do (fact env :keywords f node) i))))
              0 params))
    (doseq [{:keys [kind] :as param} params :when (#{:any :keyword} kind)] (fact env :parameter-of (at (:name param)) name))
    (doseq [{:keys [name kind default annotation]} params]
      (case kind
        (:rest :keywords) (let [node (at name)] (fact env :new node node) (fact env (if (= :rest kind) :container :mapping) node) (fact env :slot node "[]" (str node "[]"))
                               (when annotation (annotate env (str node "[]") annotation)))
        (do (some->> default (value env) (assign env (at name)))
            (when annotation (annotate env (at name) annotation)))))
    (some->> (field node "return_type") (annotate env result))
    (if lambda?
      (assign env' result (value env' (field node "body")))
      (run! env' body))
    name))

(defn- lambda-name [{:keys [code scopes lambdas]}]
  (let [{:keys [kind name]} (first scopes) around (if (= :class kind) name code)]
    (str around ".<lambda" (get (vswap! lambdas update around (fnil inc 0)) around) ">")))

(defn- decorated!
  "Bind what the decorators, from the last, make of the value at `node`."
  [env node decorators]
  (reduce (fn [node decorator]
            (let [f (value env decorator)]
              (if f
                (let [t (fresh env)]
                  (call! env t f [node])
                  (fact env :decorated t node f)
                  t)
                node)))
          node (reverse decorators)))

(defn- empty-base?
  "Whether a class of Python itself says nothing about its instances."
  [{:keys [file scopes]} node]
  (let [text (text-of file (if (type? node "subscript") (field node "value") node))]
    (or (and (= "object" text) (nil? (variable scopes text)))
        (re-matches #"(abc\.)?ABC|((typing|typing_extensions|t)\.)?(Generic|Protocol)" text))))

(defn- definition! [{:keys [file scopes] :as env} node]
  (let [inner (undecorated node)
        {:keys [kind] :as around} (first scopes)
        class (when (= :class kind) (:name around))
        short (text-of file (field inner "name"))
        ;; What a class or function is called follows from where it is, also
        ;; if it is a global variable.
        name (str (:name around) "." short)
        to (or (variable scopes short) (place around short))
        decorators (when (type? node "decorated_definition") (map #(first (:children %)) (typed node "decorator")))
        plain (into #{} (keep #(when (type? % "identifier") (text-of file %))) decorators)
        method (some #(when (and class (type? % "attribute")) (re-matches #".*\.(setter|getter|deleter)" (text-of file %))) decorators)
        ;; Those that say what a method is, and are called by nobody else.
        other (remove #(let [t (text-of file %)]
                         (or (and (nil? (variable scopes t)) (#{"property" "staticmethod" "classmethod"} t))
                             (and class (re-matches #".*\.(setter|getter|deleter)|(functools\.)?cached_property|(abc\.)?abstractproperty|(typing\.)?(overload|override)|(abc\.)?abstractmethod" t))))
                      decorators)
        raw (if (seq other) (str name "@") to)
        body (:children (field inner "body"))]
    (if (type? inner "class_definition")
      (let [scope (scope env :class name body nil)
            scope (assoc scope :protocol? (some #(re-matches #"((typing|typing_extensions|t)\.)?Protocol(\[[\s\S]*)?" (text-of file %)) (:children (field inner "superclasses"))))
            env' (assoc env :scopes (cons scope scopes))]
        (fact env :class name) (fact env :instance name (str name "()")) (fact env :new raw name)
        (doseq [variable (keys (:names scope))] (fact env :slot name variable (place scope variable)))
        (doseq [[i base] (map-indexed vector (:children (field inner "superclasses")))]
          (case (if (empty-base? env base) "comment" (:type base))
            "keyword_argument" (let [v (value env (field base "value"))]
                                 (when (= "metaclass" (text-of file (field base "name"))) (call! env (fresh env) v nil)))
            "comment" nil
            (when-let [n (value env (if (type? base "subscript") (field base "value") base))] (fact env :base name i n))))
        (when (field inner "superclasses")
          (let [t (fresh env)] (fact env :super t name "__init_subclass__") (fact env :super-self t raw) (fact env :in t (:code env)) (call! env (fresh env) t nil)))
        (doseq [[i field-name] (map-indexed vector (for [s body :when (type? s "expression_statement") a (:children s)
                                                         :when (and (type? a "assignment") (field a "type") (type? (field a "left") "identifier")
                                                                    (not (re-find #"ClassVar" (text-of file (field a "type")))))]
                                                     (text-of file (field a "left"))))]
          (fact env :field name i field-name (key-of field-name)))
        (run! env' body))
      (do (function! env name inner {:class class :body body
                                     :creates? (and class (= "__new__" short))
                                     :static? (and class (or (plain "staticmethod") (= "__new__" short)))
                                     :class-method? (and class (or (plain "classmethod") (#{"__init_subclass__" "__class_getitem__"} short)))})
          (fact env :new raw name)
          (when (or (some #(re-matches #"(abc\.)?abstract(method|property)" (text-of file %)) decorators)
                    (and (:protocol? around) (every? #(or (type? % "pass_statement" "comment") (and (type? % "expression_statement") (type? (first (:children %)) "string" "ellipsis"))) body)))
            (fact env :abstract name))
          (when (and class (or (some #(re-matches #"(functools\.)?(cached_)?property|(abc\.)?abstractproperty" (text-of file %)) decorators) (= "getter" (second method))))
            (fact env :property name))
          (when (= "setter" (second method)) (fact env :setter name))))
    (when (:text? env)
      (when (and (:model? env) (type? inner "class_definition") (plain "text")) (fact env :textual name))
      (when-let [route (and (type? inner "function_definition")
                            (some #(when (type? % "call")
                                     (let [f (field % "function")]
                                       (when (and (type? f "attribute") (#{"route" "get" "post" "put" "delete" "patch"} (text-of file (field f "attribute"))))
                                         (first (constant env (first (:children (field % "arguments"))))))))
                                  decorators))]
        ;; what calls it is on the other side of a network
        (when (and (string? route) (str/starts-with? route "/"))
          (fact env :handler name)
          (doseq [{:keys [name]} (parameters env inner) :when name] (fact env :source (str (str/join "." [(:name around) short]) ":" name))))))
    (when (seq other) (assign env to (decorated! env raw other)))))

;; ---------------------------------------------------------------------------
;; Annotations

(def ^:private protocols
  "The method by which a class counts as one of these, without a word about it.
  Only those that no object of Python itself has: an `Iterable` is a list more
  often than anything else."
  {"AsyncIterable" "__aiter__" "AsyncIterator" "__anext__" "AsyncContextManager" "__aenter__" "AbstractAsyncContextManager" "__aenter__"})

(defn- short-name [{:keys [file]} node] (last (str/split (str/replace (text-of file node) #"\s" "") #"\.")))

(defn- annotate
  "Whatever an annotation says that is at `to`."
  [{:keys [file] :as env} to node]
  (let [of (fn [name nodes & [kind]] (let [t (container env [[name (str to name)]] kind)] (fact env :new to t) (doseq [n nodes] (annotate env (str to name) n))))]
    (case (:type node)
      ("type" "parenthesized_expression") (some->> (first (:children node)) (annotate env to))
      ("identifier" "attribute") (do (some->> (value env node) (fact env :typed to))
                                     (some->> (protocols (short-name env node)) (fact env :implements to)))
      "string" (when-let [[file node] (@#'python/quoted file node)] (annotate (assoc env :file file) to node))
      ("binary_operator" "union_type") (doseq [n (:children node)] (annotate env to n))
      ("generic_type" "subscript")
      (let [[outer & inner] (:children node)
            inner (cond (type? node "generic_type") (:children (first inner))
                        (type? (first inner) "tuple") (:children (first inner))
                        :else inner)]
        (some->> (protocols (short-name env outer)) (fact env :implements to))
        (case (short-name env outer)
          ("Optional" "Annotated" "Final" "ClassVar" "Required" "NotRequired" "ReadOnly" "InitVar") (some->> (first inner) (annotate env to))
          "Union" (doseq [n inner] (annotate env to n))
          ("Awaitable" "Coroutine") (some->> (last inner) (annotate env to))
          ("list" "List" "Sequence" "MutableSequence" "Iterable" "Iterator" "Collection" "set" "Set" "frozenset"
                  "FrozenSet" "MutableSet" "AbstractSet" "deque" "Deque" "Generator" "AsyncIterator" "AsyncIterable" "AsyncGenerator")
          (of "[]" (take 1 inner))
          ("tuple" "Tuple") (of "[]" inner)
          ("dict" "Dict" "Mapping" "MutableMapping" "defaultdict" "DefaultDict" "OrderedDict") (of "[]" (take 1 (rest inner)) :mapping)
          ("Type" "type" "Callable" "Literal") nil
          (annotate env to outer)))
      nil)))

;; ---------------------------------------------------------------------------
;; Expressions

(defn- arguments!
  "The facts of what a call is given. Answers the places of the positional
  arguments and those by name."
  [{:keys [file] :as env} site node]
  (reduce (fn [{:keys [given] :as found} a]
            (case (:type a)
              "comment" found
              "keyword_argument" (let [name (text-of file (field a "name")) n (value env (field a "value"))]
                                   (when n (fact env :keyword site (key-of name) n))
                                   (assoc-in found [:named name] n))
              "list_splat" (do (some->> (first (:children a)) (value env) (elements env) (fact env :spread site)) found)
              "dictionary_splat" (do (some->> (first (:children a)) (value env) (fact env :spread-keywords site)) found)
              (let [n (value env a)] (when n (fact env :arg site (count given) n)) (update found :given conj n))))
          {:given [] :named {}} (if (type? node "generator_expression") [node] (:children node))))

(def ^:private protocol
  "Builtin functions that call a method of their first argument."
  {"len" "__len__", "str" "__str__", "repr" "__repr__", "bool" "__bool__", "int" "__int__", "float" "__float__", "abs" "__abs__",
   "hash" "__hash__", "format" "__format__", "bytes" "__bytes__", "round" "__round__", "dir" "__dir__", "complex" "__complex__"
   "print" "__str__"})

(defn- builtin!
  "A call of the function `name` that Python has itself."
  [{:keys [file] :as env} name node]
  (let [arguments (remove #(type? % "comment") (if (type? node "generator_expression") [node] (:children node)))
        options (into {} (for [a arguments :when (type? a "keyword_argument")] [(text-of file (field a "name")) (value env (field a "value"))]))
        given (vec (for [a arguments :when (not (type? a "keyword_argument"))]
                     (if (type? a "list_splat" "dictionary_splat") (value env (first (:children a))) (value env a))))
        [a b c] given
        constant (fn [n] (when-let [s (nth (vec (remove #(type? % "keyword_argument") arguments)) n nil)]
                           (when (and (type? s "string") (not (some #(type? % "interpolation") (:children s))))
                             (str/join (map #(text-of file %) (typed s "string_content"))))))
        ;; what a string surely starts with: f"visit_{x}", "visit_" + x, "visit_%s" % x
        prefix (fn prefix [n]
                 (case (:type n)
                   "string" (let [[start & more] (remove #(type? % "string_start") (:children n))]
                              (when (and (type? start "string_content") more) (first (str/split (text-of file start) #"[%{]" 2))))
                   "binary_operator" (prefix (first (:children n)))
                   "identifier" (some-> (get @(:last-values env) (variable (:scopes env) (text-of file n))) prefix)
                   "call" (some-> (field n "function") (field "object") prefix)
                   nil))
        apply-to (fn [f & arguments] (when f (call! env (fresh env) f arguments)))
        joined (fn [nodes] (when-let [nodes (seq (remove nil? nodes))] (let [t (fresh env)] (doseq [n nodes] (assign env t n)) t)))]
    (case name
      ("list" "tuple" "set" "frozenset" "reversed" "iter")
      (let [e (elements env a)] (when (= "reversed" name) (calls-method env a "__reversed__")) (container env [["[]" e]] (when (#{"set" "frozenset"} name) :hashing)))
      "property" (let [t (fresh env)]
                   (fact env :new t t)
                   (some->> (or a (options "fget")) (fact env :gets t))
                   (some->> (or b (options "fset")) (fact env :sets t))
                   t)
      "sorted" (let [e (elements env a)] (apply-to (options "key") e) (calls-method env e "__lt__" e) (container env [["[]" e]]))
      ("min" "max") (let [e (joined (if (next given) given [(elements env a)]))] (when-not (options "key") (calls-method env e "__lt__" e)) (apply-to (options "key") e) (joined [e (options "default")]))
      ("any" "all" "sum") (do (elements env a) nil)
      "dict" (let [t (container env (for [[k n] options] [(key-of k) n]) :mapping) held (load! env a "[]")]
               (when held (fact env :slot t "[]" held)) t)
      "map" (let [r (fresh env)] (call! env r a (map #(elements env %) (rest given))) (container env [["[]" r]]))
      "filter" (let [e (elements env b)] (apply-to a e) (container env [["[]" e]]))
      "enumerate" (container env [["[]" (container env [["[1]" (elements env a)]])]])
      "zip" (container env [["[]" (container env (map-indexed (fn [i n] [(str "[" i "]") (elements env n)]) given))]])
      "next" (joined [(load! env a "[*]") (calls-method env a "__next__") b])
      "getattr" (when a (joined [(when (and (:text? env) (not (constant 1))) (opaque env))
                                 (if-let [k (constant 1)]
                                   (load! env a k)
                                   (when-let [p (not-empty (prefix (nth (vec arguments) 1 nil)))]
                                     (let [t (fresh env)] (fact env :load-prefix t a p) (fact env :in t (:code env)) t))) c]))
      "setattr" (when-let [k (constant 1)] (when a (store! env a k c)))
      "hasattr" nil
      "type" (when-not b (load! env a "__class__"))
      "vars" nil
      ("print") (doseq [n given] (calls-method env n "__str__"))
      (do (when-let [m (protocol name)] (calls-method env a m))
          (cond (and (:text? env) (#{"str" "repr" "format" "bytes" "bytearray" "ascii"} name)) (derived env [a])
                (not (protocol name)) (opaque env))))))

(def ^:private operators
  {"+" "add" "-" "sub" "*" "mul" "/" "truediv" "//" "floordiv" "%" "mod" "**" "pow" "@" "matmul" "&" "and" "|" "or" "^" "xor" "<<" "lshift" ">>" "rshift"
   "<" "lt" ">" "gt" "<=" "le" ">=" "ge" "==" "eq" "!=" "ne"})

(defn- async? [{:keys [file]} node] (boolean (re-find #"^async\b" (text-of file node))))

(defn- subscript-name [{:keys [file]} nodes]
  (let [[a & more] nodes text (some->> a (text-of file))]
    (cond more "[]"
          (and (type? a "string") (not (some #(type? % "interpolation") (:children a)))) (key-of (str/join (map #(text-of file %) (typed a "string_content"))))
          (and (type? a "integer") (re-matches #"\d+" text)) (str "[" text "]")
          :else "[]")))

(defn- comprehension [{:keys [scopes module counter] :as env} node]
  (let [clauses (:children node)
        name (str module "#" (vswap! counter inc))
        names (for [c (typed node "for_in_clause") [t] (some-> (field c "left") targets)] (text-of (:file env) t))
        inner (assoc env :scopes (cons {:kind :function :name name :names (into {} (map (fn [n] [n [{:kind :variable}]])) names)} scopes))]
    (reduce (fn [first? c]
              (case (:type c)
                "for_in_clause" (do (bind! inner (field c "left") (elements env (value (if first? env inner) (field c "right")) (async? inner c))) false)
                "if_clause" (do (run! inner (:children c)) first?)
                first?))
            true clauses)
    (let [body (field node "body")]
      (if (type? body "pair")
        (container env [["[key]" (value inner (field body "key"))] ["[]" (value inner (field body "value"))]] :mapping)
        (container env [["[]" (value inner body)]] (when (type? node "set_comprehension") :hashing))))))

(defn- qualified
  "The full name of what an expression says that comes from an import, like
  `functools.partial`, whatever it is called here."
  [{:keys [file scopes] :as env} node]
  (case (:type node)
    "identifier" (let [name (text-of file node)
                       binding (some (fn [{:keys [names]}] (first (get names name))) scopes)]
                   (when (= :import (:kind binding)) (:target binding)))
    "attribute" (some-> (qualified env (field node "object")) (str "." (text-of file (field node "attribute"))))
    nil))

(defn- library!
  "What functions of the standard library do with their arguments."
  [env site name {[a b c] :given :keys [given named]}]
  (let [is (fn [v] (assign env site v))
        holding (fn [vs & [kind]] (is (container env (for [v vs] ["[]" v]) kind)))
        run (fn [f & arguments] (when f (call! env (fresh env) f arguments)))]
    (case name
      "copy.copy" (do (is a) (is (calls-method env a "__copy__")))
      "copy.deepcopy" (do (is a) (is (calls-method env a "__deepcopy__")))
      ("typing.cast" "typing.assert_type") (is (if (str/ends-with? name "cast") b a))
      ("asyncio.run" "asyncio.create_task" "asyncio.ensure_future" "asyncio.shield" "asyncio.wait_for" "weakref.proxy" "types.MappingProxyType") (is a)
      ("typing.TypeVar" "typing_extensions.TypeVar") (doseq [t (cons (named "bound") (rest given))] (is t))
      ("functools.partial" "functools.partialmethod")
      (let [t (fresh env) call (fresh env)]
        ;; a call that nobody makes by itself
        (call! (assoc env :code nil) call a (rest given))
        (doseq [[k v] named :when v] (fact env :keyword call (key-of k) v))
        (fact env :new t t) (fact env :partial t call) (is t))
      "functools.reduce" (let [e (elements env b) t (run a e e)] (when (and t c) (fact env :arg t 0 c)) (is t) (is c))
      ("itertools.chain" "asyncio.gather" "heapq.merge") (holding (if (= "asyncio.gather" name) given (mapv #(elements env %) given)))
      "itertools.chain.from_iterable" (holding [(elements env (elements env a))])
      ("itertools.islice" "itertools.cycle" "collections.deque" "random.sample" "itertools.compress") (holding [(elements env (if (= "random.sample" name) a a))])
      ("configparser.ConfigParser" "configparser.RawConfigParser") (is (container env [] :mapping))
      ("io.StringIO" "io.BytesIO") (is (container env [["[]" a]]))
      ("collections.OrderedDict" "collections.Counter") (let [t (container env [] :mapping)] (when a (fact env :slot t "[]" (load! env a "[]"))) (is t))
      ("itertools.takewhile" "itertools.dropwhile" "itertools.filterfalse") (let [e (elements env b)] (run a e) (holding [e]))
      "itertools.starmap" (holding [(run a (elements env (elements env b)))])
      "random.choice" (is (elements env a))
      "collections.defaultdict" (holding [(run a)] :mapping)
      "contextlib.closing" (do (is a) (calls-method env a "close"))
      ("dataclasses.field" "attr.ib" "attr.field" "attrs.field")
      (do (is (named "default")) (is (or (run (named "default_factory")) (run (named "factory")))))
      ("heapq.heappush" "bisect.insort") (when a (some->> b (store! env a "[]")) (calls-method env b "__lt__" (load! env a "[]")))
      ("heapq.heappop" "heapq.heappushpop") (let [e (load! env a "[]")] (calls-method env e "__lt__" e) (is e))
      nil)))

(defn- modelled!
  "What the functions of `lesart` say about the library that a model is for."
  [env site name {:keys [given]} arguments]
  (let [words (mapv #(first (constant env %)) (:children arguments))
        kinds (take-while string? words)]
    (case name
      "lesart.user_input" (fact env :source site)
      "lesart.sink" (doseq [n (drop (count kinds) given), kind kinds] (fact env :sink site kind n))
      "lesart.clean" (do (doseq [n (drop (count kinds) given)] (fact env :derives site n)) (doseq [kind kinds] (fact env :cleans site kind)))
      "lesart.warn" (fact env :warn (:code env) (first kinds))
      "lesart.warn_if" (doseq [v (drop 2 (:children arguments))] (fact env :warn-if site (first words) (second given) (or (some->> (constant env v) first (#(when (string? %) %))) (text-of (:file env) v))))
      nil)))

(defn- between [{:keys [file]} a b] (str/trim (text-of file {:from (:to a) :to (:from b)})))

(defn- either [env nodes]
  (when-let [nodes (seq (remove nil? nodes))] (let [t (fresh env)] (doseq [n nodes] (assign env t n)) t)))

(defn- now
  "Where the value is that the variable at `place` has at this point."
  [{:keys [versions narrowed]} place]
  (let [version (get versions place place)] (get narrowed version version)))

(defn- versioned?
  "Whether only the code that is being read changes a variable of this name, so
  that an assignment tells what it is from there on."
  [{:keys [file scopes]} name]
  (and (contains? (:names (first scopes)) name) (not (contains? (:shared file) name))))

(defn- changed-by
  "The names of the variables to which `nodes` give a value."
  [file nodes]
  (into (set (keys (bindings file nodes)))
        (comp (mapcat #(nodes-in % "augmented_assignment")) (map #(field % "left")) (filter #(type? % "identifier")) (map #(text-of file %)))
        nodes))

(defn- forgetting
  "Not to rely on a point in time for the variables that `nodes` bind."
  [{:keys [file scopes] :as env} nodes]
  (let [names (changed-by file nodes)]
    (if (and (empty? (:versions env)) (empty? (:narrowed env))) env
        (reduce (fn [env name]
                  (let [place (variable scopes name)] (-> env (update :versions dissoc place) (update :narrowed dissoc place))))
                env names))))

(defn- joined
  "What is known after branches that ended with `envs`."
  [env [one & more :as envs]]
  (cond (nil? one) (assoc env :left? true)
        (nil? more) one
        :else (assoc env :versions
                     (into {} (keep (fn [place]
                                      (let [found (distinct (map #(get (:versions %) place place) envs))]
                                        (cond (= [place] found) nil
                                              (nil? (next found)) [place (first found)]
                                              :else (let [t (fresh env)] (doseq [v found] (assign env t v)) [place t])))))
                           (into #{} (mapcat (comp keys :versions)) envs)))))

(defn- constant
  "`[value]` if an expression has the same one whenever it runs."
  [{:keys [file scopes] :as env} node]
  (let [of #(constant env %) text #(text-of file %)
        both (fn [f a b] (when-let [[x] (of a)] (when-let [[y] (of b)] (f x y))))
        number? int?]
    (case (:type node)
      "integer" (some-> (parse-long (text node)) vector)
      "string" (let [[start & more] (:children node)]
                 (when (and (re-matches #"[rbuRBU]?['\"]+" (text start)) (every? #(type? % "string_content" "string_end") more))
                   (let [said (str/join (map text (typed node "string_content")))]
                     (cond (or (not (str/includes? said "\\")) (re-find #"^[rR]" (text start))) [said]
                           (not (re-find #"\\[^nrt'\"\\]" said)) [(str/replace said #"\\(.)" (fn [[_ c]] (case c "n" "\n" "r" "\r" "t" "\t" c)))]))))
      "true" [true] "false" [false] "none" [nil]
      "identifier" (some->> (variable scopes (text node)) (get (:versions env)) (get @(:constants env)))
      "parenthesized_expression" (when (= 1 (count (:children node))) (of (first (:children node))))
      "unary_operator" (when-let [[x] (of (first (:children node)))] (when (and (number? x) (str/starts-with? (text node) "-")) [(- x)]))
      "not_operator" (when-let [[x] (of (first (:children node)))] [(not (truthy? x))])
      "binary_operator" (let [[a b] (:children node)]
                          (both (fn [x y]
                                  (let [op (between env a b)]
                                    (cond (and (number? x) (number? y))
                                          (case op "+" [(+' x y)] "-" [(-' x y)] "*" [(*' x y)] ("//" "%") (when-not (zero? y) [(if (= "%" op) (mod x y) (long (Math/floorDiv (long x) (long y))))]) nil)
                                          (and (string? x) (string? y) (= "+" op)) [(str x y)])))
                                a b))
      "comparison_operator" (let [[a b & more] (:children node)]
                              (when-not more
                                (both (fn [x y]
                                        (let [op (between env a b) order (when (or (and (number? x) (number? y)) (and (string? x) (string? y))) (compare x y))]
                                          (case op
                                            ("==" "is") [(= x y)] ("!=" "is not") [(not= x y)]
                                            "<" (when order [(neg? order)]) ">" (when order [(pos? order)]) "<=" (when order [(<= order 0)]) ">=" (when order [(>= order 0)])
                                            "in" (when (and (string? x) (string? y)) [(str/includes? y x)])
                                            "not in" (when (and (string? x) (string? y)) [(not (str/includes? y x))])
                                            nil)))
                                      a b)))
      "subscript" (let [[s] (of (field node "value")) i (first (filter #(= "subscript" (:field %)) (:children node)))]
                    (when (string? s)
                      (when-let [[i] (of i)] (when (and (number? i) (<= 0 i) (< i (count s))) [(subs s i (inc i))]))))
      nil)))

(defn- truthy? [x] (not (or (nil? x) (false? x) (= 0 x) (= "" x))))

(def ^:private url-parts #{"netloc" "hostname" "host" "scheme"})

(defn- subject
  "The variable that a check is about, as `[name kinds]`. `kinds` are those of
  the ways to misuse text that a check of this part can rule out, nil for all."
  [{:keys [file scopes] :as env} node]
  (let [text #(text-of file %) f (field node "function") name (when f (text f))]
    (case (:type node)
      "identifier" (when (variable scopes (text node)) [(text node) nil])
      "parenthesized_expression" (subject env (first (:children node)))
      "call" (cond (#{"str" "int" "float"} name) (some->> (first (:children (field node "arguments"))) (subject env))
                   (and (type? f "attribute") (#{"lower" "upper" "strip" "casefold"} (text (field f "attribute")))) (subject env (field f "object")))
      ;; `url = urlparse(x)`, and a check of `url.netloc`, is one of `x`.
      "attribute" (when (url-parts (text (field node "attribute")))
                    (let [object (field node "object") made (if (type? object "identifier") (get @(:last-values env) (variable scopes (text object))) object)]
                      (when (and (type? made "call") (re-find #"\burl(parse|split)$" (text (field made "function"))))
                        (when-let [[name] (some->> (first (:children (field made "arguments"))) (subject env))] [name ["url" "request"]]))))
      nil)))

(def ^:private harmless-letters
  "What letters and digits alone cannot do. Encoded data can consist of them."
  ["sql" "command" "path" "resolved path" "html" "url" "request" "ldap" "xpath" "session" "xxe" "code"])

(defn- misuses
  "What text cannot be misused for that has no `s` in it."
  [s]
  (cond-> []
    (re-find #"\.\.|/|\\\\" s) (into ["path" "resolved path"])
    (re-find #"//" s) (into ["url" "request"])
    (re-find #"['\"]" s) (into ["sql" "xpath"])
    (re-find #"[(*]" s) (conj "ldap")
    (re-find #"<" s) (conj "html")))

(defn- checked
  "What is safe where `condition` was `held?`, as `[name kinds]`; `kinds` is nil
  if it is safe for all, and a third one says to what it is equal."
  [{:keys [file scopes] :as env} condition held?]
  (let [text #(text-of file %)]
    (case (:type condition)
      "comparison_operator"
      (let [[a b & more] (:children condition) op (when b (between env a b)) held? (if (#{"not in" "!=" "is not"} op) (not held?) held?)]
        (when-not more
          (case op
            ("in" "not in") (if-let [[s] (constant env a)]
                              (when (and (string? s) (not held?)) (when-let [[name] (subject env b)] (when-let [kinds (seq (misuses s))] [name kinds])))
                              (when (and held? (or (constant env b) (type? b "list" "tuple" "set" "dictionary" "identifier" "attribute"))) (subject env a)))
            ("==" "!=" "is" "is not") (when held? (cond (constant env b) (subject env a) (constant env a) (subject env b)
                                                        ;; As safe as the other one is.
                                                        :else (some (fn [[x y]] (when (empty? (nodes-in y "call")) (some-> (subject env x) first (vector [] y)))) [[a b] [b a]])))
            nil)))
      "call"
      (let [f (field condition "function") [a b] (:children (field condition "arguments")) method (when (type? f "attribute") (text (field f "attribute")))]
        (when held?
          (cond (#{"isalnum" "isalpha" "isdigit" "isdecimal" "isnumeric" "isidentifier"} method) (when-let [[name] (subject env (field f "object"))] [name harmless-letters])
                (#{"startswith" "is_relative_to"} method) (when-let [[name] (subject env (field f "object"))]
                                                            (let [[s] (constant env a)]
                                                              (if (and (string? s) (re-find #"^https?://[^/]+/" s)) [name ["url" "request"]] [name ["resolved path"]])))
                (#{"match" "fullmatch"} method)
                (let [[pattern x] (if (#{"re.match" "re.fullmatch"} (qualified env f))
                                    [a b]
                                    ;; `NAME = re.compile(pattern)`
                                    (let [object (field f "object") made (when (type? object "identifier") (get @(:last-values env) (variable scopes (text object))))]
                                      (when (and made (type? made "call") (= "re.compile" (qualified env (field made "function")))) [(first (:children (field made "arguments"))) a])))]
                  (when (and pattern x (or (= "fullmatch" method) (re-find #"(\$|\\Z)['\"]$" (text pattern)))) (subject env x))))))
      nil)))

(defn- narrowed
  "The environment where `condition` was `held?`: `isinstance` tells which of the
  values that a variable has are left. Not if `nodes` give it another one."
  [{:keys [file scopes] :as env} condition held? & [nodes]]
  (let [text #(text-of file %)
        may? #(or (versioned? env %) (not (contains? (changed-by file nodes) %)))
        known (fn [env name place] (let [v (variable scopes name)] (assoc-in env [:narrowed (get (:versions env) v v)] place)))
        env (if-let [[name kinds same] (when (:text? env) (checked env condition held?))]
              (if (may? name)
                (let [t (fresh env)]
                  (fact env :guards t (now env (variable scopes name)))
                  (when same (fact env :equal t (or (value env same) "?")))
                  (doseq [kind (or kinds ["*"])] (fact env :cleans t kind))
                  (known env name t))
                env)
              env)]
    (case (:type condition)
      "parenthesized_expression" (narrowed env (first (:children condition)) held? nodes)
      "not_operator" (narrowed env (first (:children condition)) (not held?) nodes)
      "boolean_operator" (let [[a b] (:children condition) one (narrowed env a held? nodes)]
                           (if (= held? (= "and" (between env a b)))
                             (narrowed one b held? nodes)
                             ;; One of them holds, so what both say does.
                             (let [other (narrowed (narrowed env a (not held?) nodes) b held? nodes)]
                               (reduce (fn [env [place v]]
                                         (let [w (get-in other [:narrowed place])]
                                           (if (or (nil? w) (= v (get-in env [:narrowed place]))) env (assoc-in env [:narrowed place] (either env [v w])))))
                                       env (:narrowed one)))))
      "call" (let [[x class & more] (remove #(type? % "comment") (:children (field condition "arguments")))
                   v (when (and (= "isinstance" (text (field condition "function"))) class (empty? more) (nil? (variable scopes "isinstance")) (type? x "identifier"))
                       (variable scopes (text x)))]
               (if (or (nil? v) (not (may? (text x))))
                 env
                 (let [t (fresh env) classes (if (type? class "tuple") (:children class) [class])]
                   (fact env (if held? :only :except) t (now env v))
                   (when (and (:text? env) held? (every? #(#{"int" "float" "bool" "complex"} (text %)) classes)) (fact env :cleans t "*"))
                   (doseq [c classes] (some->> (value env c) (fact env :class-of t)))
                   (known env (text x) t))))
      env)))

(defn- said
  "Note that the constant `node` is at `place`."
  [env node place]
  (when-let [[v] (constant env node)] (fact env :says place (if (string? v) v (text-of (:file env) node))))
  place)

(defn- beginning
  "What an expression that makes text says, with \\0 for what is not known."
  [{:keys [file] :as env} node]
  (let [of #(beginning env %) [s :as known] (constant env node)]
    (cond (and known (string? s)) s
          (type? node "parenthesized_expression") (of (first (:children node)))
          (type? node "concatenated_string") (str/join (map of (:children node)))
          (type? node "string") (str/join (map #(case (:type %) "string_content" (text-of file %) "interpolation" "\0" "") (:children node)))
          (and (type? node "binary_operator") (= "+" (apply between env (take 2 (:children node))))) (str/join (map of (:children node)))
          :else "\0")))

(defn- settled?
  "If text after `beginning` cannot change to where a URL leads."
  [beginning]
  (not (or (re-matches #"[/\\\\]?" beginning) (re-find #"^[^/?#]*//[^/?#]*$" beginning))))

(defn- after
  "The place of what is at `place`, after `beginning` in a text."
  [env beginning place]
  (if (and place (:text? env) (settled? beginning))
    (let [t (derived env [place])] (doseq [kind ["url" "request"]] (fact env :cleans t kind)) t)
    place))

(defn- super? [{:keys [file scopes]} node]
  (and (type? node "call") (= "super" (text-of file (field node "function"))) (nil? (variable scopes "super"))))

(defn- value
  "The place of the value of an expression, nil if there is nothing to know."
  [{:keys [file scopes module code] :as env} node]
  (let [of #(value env %) text #(text-of file %)
        any (fn [nodes] (either env (mapv of nodes)))]
    (case (:type node)
      "identifier" (let [name (text node)]
                     (or (some->> (variable scopes name) (now env))
                         (if (:star? file)
                           (do (fact env :new module module) (load! env module name))
                           (when-not (#{"None" "True" "False"} name) (fact env :new (str "?" name) "?") (str "?" name)))))
      "attribute" (let [object (field node "object") name (text (field node "attribute"))]
                    (if (super? env object)
                      (when-let [class (some #(when (= :class (:kind %)) (:name %)) scopes)]
                        (let [t (fresh env) self (some (fn [{:keys [kind] :as s}] (when (= :function kind) s)) scopes)]
                          (fact env :super t class name) (fact env :in t code)
                          (when-let [self (:self env)] (fact env :super-self t self))
                          t))
                      (load! env (of object) name)))
      "subscript" (let [object (of (field node "value")) index (filter #(= "subscript" (:field %)) (:children node))
                        i (doall (map of index))]
                    (when object
                      (if (type? (first index) "slice")
                        (do (calls-method env object "__getitem__") object)
                        (let [t (load! env object (subscript-name env index))]
                          (assign env t (calls-method env object "__getitem__" (first i)))
                          (hashed! env (first i) object)
                          t))))
      "call" (let [f (field node "function") arguments (field node "arguments") name (text f)]
               (if (and (type? f "identifier") (nil? (variable scopes name)) (not (:star? file)) (not (contains? (:builtins env) name)))
                 (builtin! env name arguments)
                 (let [f (if (and (type? f "identifier") (nil? (variable scopes name)) (contains? (:builtins env) name))
                           (let [t (fresh env)] (fact env :from t "builtins" name) t)
                           (of f))
                       site (fresh env)]
                   (when (:text? env) (fact env :offset site (:from node)))
                   (when f (call! env site f nil) (fact env :callee site (text (or (field (field node "function") "attribute") (field node "function")))))
                   (when (and f (type? (field node "function") "attribute") (empty? (:children arguments)))
                     (let [base (get @(:bases env) f)]
                       (case (text (field (field node "function") "attribute"))
                         "values" (fact env :view site (container env [["[]" (load! env base "[]")]]))
                         "items" (fact env :view site (container env [["[]" (container env [["[0]" (load! env base "[key]")] ["[1]" (load! env base "[]")]])]]))
                         nil)))
                   (when (and f (type? (field node "function") "attribute") (#{"get" "pop" "setdefault"} (text (field (field node "function") "attribute"))))
                     ;; The second one is a default, but not for a `ConfigParser`.
                     (doseq [n (take 2 (:children arguments)) :let [k (subscript-name env [n])] :when (not= "[]" k)] (fact env :picks site k)))
                   (let [{:keys [named] :as given} (arguments! env site arguments) object (get @(:bases env) f)]
                     (if-let [name (qualified env (field node "function"))]
                       (if (:model? env) (modelled! env site name given arguments) (library! env site name given))
                       (case (some->> (field (field node "function") "attribute") text)
                         "sort" (let [e (load! env object "[*]")]
                                  (if-let [key (named "key")] (call! env (fresh env) key [e]) (calls-method env e "__lt__" e)))
                         "format" (let [said (field (field node "function") "object")
                                        ways (when (type? said "string" "concatenated_string") (re-seq #"\{([^{}!:.\[]*)(![rsa])?" (str/replace (text said) "{{" "")))]
                                    (when-let [[_ start] (and (:text? env) (some->> (constant env said) first str (re-find #"(?s)^([^{]*)\{")))]
                                      (when (settled? start) (doseq [kind ["url" "request"]] (fact env :cleans site kind))))
                                    (doseq [[i [_ which conversion]] (map-indexed vector ways)
                                            :let [v (cond (= "" which) (get (:given given) i) (re-matches #"\d+" which) (get (:given given) (parse-long which)) :else (get named which))]]
                                      (calls-method env v (case conversion ("!r" "!a") "__repr__" "!s" "__str__" "__format__"))))
                         "join" (doseq [v (:given given)] (elements env v))
                         ;; `config.set(section, option, value)`
                         "set" (when (= 3 (count (:given given))) (some->> (peek (:given given)) (store! env object (subscript-name env [(second (:children arguments))]))))
                         "replace" (when (:text? env)
                                     (when-let [[s] (some->> (first (:children arguments)) (constant env))]
                                       (when (string? s) (doseq [kind (misuses s) :when (not (re-find #"path|url" kind))] (fact env :cleans site kind)))))
                         nil)))
                   (when f site))))
      "lambda" (let [name (lambda-name env) t (fresh env)] (function! env name node {}) (fact env :new t name) t)
      ("parenthesized_expression" "await") (last (map of (:children node)))
      "named_expression" (let [v (of (field node "value"))] (bind! env (field node "name") v) v)
      "conditional_expression" (let [[a c b] (:children node) [known :as known?] (constant env c)]
                                 (of c)
                                 (if known? (of (if (truthy? known) a b)) (either env [(value (narrowed env c true) a) (value (narrowed env c false) b)])))
      "boolean_operator" (let [[a b] (:children node)]
                           (either env [(of a) (value (narrowed env a (not= "or" (between env a b))) b)]))
      "binary_operator" (let [[a b] (:children node) op (operators (between env a b)) l (of a) r (of b)]
                          (when (and (= "mod" op) (type? a "string" "concatenated_string"))
                            (let [ways (map (comp {"r" "__repr__", "a" "__repr__", "s" "__str__"} second) (re-seq #"%[-#0 +]*[\d*]*(?:\.[\d*]+)?([a-zA-Z])" (text a)))
                                  held (when r (get @(:tuples env) r))]
                              (if (or held (next ways))
                                (doseq [[way v] (map vector ways held) :when (and way v)] (calls-method env v way))
                                (when-let [way (first ways)] (calls-method env r way)))))
                          (when op
                            (let [t (calls-method env l (str "__" op "__") r) t' (calls-method env r (str "__r" op "__") l)]
                              (when (or t t')
                                (let [v (fresh env)]
                                  (assign env v t) (assign env v t') (assign env v (derived env (case op
                                                                                                  "add" [l (after env (beginning env a) r)]
                                                                                                  "mod" [l (after env (or (some->> (constant env a) first str (re-find #"(?s)^[^%]*")) "") r)]
                                                                                                  [l r])))
                                  ;; lists and dicts together make one with what is in both
                                  (when (#{"add" "or" "mul"} op) (doseq [x [l r] :when x] (fact env :joins v x)))
                                  v)))))
      "comparison_operator" (let [nodes (:children node) values (mapv of nodes)]
                              (dotimes [i (dec (count nodes))]
                                (let [op (between env (nth nodes i) (nth nodes (inc i))) l (values i) r (values (inc i))]
                                  (case op
                                    ("in" "not in") (do (calls-method env r "__contains__" l) (hashed! env l r))
                                    ("is" "is not") nil
                                    (when-let [op (operators op)] (calls-method env l (str "__" op "__") r)))))
                              nil)
      "unary_operator" (let [v (of (first (:children node)))] (calls-method env v (case (first (text node)) \- "__neg__" \~ "__invert__" "__pos__")))
      "not_operator" (do (calls-method env (of (first (:children node))) "__bool__") nil)
      ("tuple" "expression_list")
      (let [parts (remove #(type? % "comment") (:children node)) vs (mapv #(when-not (type? % "list_splat") (of %)) parts)
            t (container env (map-indexed (fn [i n] (if (type? n "list_splat") ["[]" (elements env (of (first (:children n))))] [(str "[" i "]") (vs i)])) parts))]
        (vswap! (:tuples env) assoc t vs)
        t)
      ("list" "set")
      (container env (map-indexed (fn [i n] (if (type? n "list_splat") ["[]" (elements env (of (first (:children n))))]
                                                [(if (type? node "set") "[]" (str "[" i "]")) (of n)]))
                                  (remove #(type? % "comment") (:children node)))
                 (when (type? node "set") :hashing))
      "dictionary" (container env (doall (mapcat (fn [n] (case (:type n)
                                                           "pair" (let [k (field n "key")] [["[key]" (of k)] [(subscript-name env [k]) (of (field n "value"))]])
                                                           "dictionary_splat" (let [v (of (first (:children n)))] [["[]" (load! env v "[]")]])
                                                           nil))
                                                 (:children node))) :mapping)
      ("list_comprehension" "set_comprehension" "dictionary_comprehension" "generator_expression") (comprehension env node)
      "yield" (let [v (any (:children node)) from? (re-find #"^yield\s+from\b" (text node))]
                (assign env (str code ":yield") (if from? (elements env v) v))
                nil)
      "string" (let [parts (doall (for [i (typed node "interpolation") :let [v (of (field i "expression"))]]
                                    (do (some->> v (#(calls-method env % (if (re-find #"!r\s*[:}]" (text i)) "__repr__" "__format__")))) (run! env (typed i "format_specifier"))
                                        (after env (beginning env {:type "string" :children (take-while #(not= % i) (:children node))}) v))))]
                 (when (:text? env) (said env node (opaque env parts))))
      ("integer" "true" "false" "none") (when (:text? env) (said env node (fresh env)))
      "concatenated_string" (let [parts (mapv of (:children node))] (when (:text? env) (opaque env parts)))
      ("comment" "float" "ellipsis" "keyword_separator") nil
      "assignment" (do (run! env [node]) nil)
      ("type") nil
      (do (doseq [n (:children node)] (of n)) nil))))

;; ---------------------------------------------------------------------------
;; Statements

(defn- bind!
  "Assign the value at `from` to a target."
  [{:keys [file scopes] :as env} target from]
  (case (:type target)
    "identifier" (assign env (variable scopes (text-of file target)) from)
    "attribute" (let [object (value env (field target "object"))]
                  (when object (store! env object (text-of file (field target "attribute")) from)))
    "subscript" (let [object (value env (field target "value")) index (filter #(= "subscript" (:field %)) (:children target)) i (doall (map #(value env %) index))]
                  (when object
                    (when from (store! env object (subscript-name env index) from))
                    (hashed! env (first i) object)
                    (calls-method env object "__setitem__" (first i) from)))
    ("pattern_list" "tuple_pattern" "list_pattern" "tuple" "list" "expression_list")
    (let [parts (remove #(type? % "comment") (:children target)) splat (first (keep-indexed (fn [i n] (when (type? n "list_splat_pattern") i)) parts))
          it (when from (calls-method env from "__iter__")) next (calls-method env it "__next__")]
      (doseq [[i part] (map-indexed vector parts)]
        (if (type? part "list_splat_pattern")
          (bind! env (first (:children part)) (when from (container env [["[]" (load! env from "[*]")]])))
          (bind! env part (when from
                            (let [t (load! env from (if (and splat (< (long splat) (long i))) "[*]" (str "[" i "]")))] (assign env t next) t))))))
    ("as_pattern_target" "parenthesized_expression") (doseq [n (:children target)] (bind! env n from))
    nil nil
    nil))

(defn- matches!
  "Bind what a pattern of `case` names of the value at `from`."
  [{:keys [file scopes] :as env} pattern from]
  (let [[n & more :as nodes] (:children pattern) text #(text-of file %)
        name! (fn [n v] (when-not (= "_" (text n)) (assign env (variable scopes (text n)) v)))]
    (case (:type pattern)
      "case_pattern" (doseq [n nodes]
                       (cond (and (type? n "dotted_name") (= 1 (count (:children n)))) (name! n from)
                             (type? n "splat_pattern") (when from (some-> (first (typed n "identifier")) (name! (container env [["[]" (load! env from "[*]")]]))))
                             :else (matches! env n from)))
      ("union_pattern" "tuple_pattern") (doseq [n nodes] (matches! env n from))
      "as_pattern" (do (matches! env n from) (name! (last nodes) from))
      ("list_pattern") (doseq [[i n] (map-indexed vector nodes)]
                         (matches! env n (if (type? (first (:children n)) "splat_pattern") from (when from (load! env from (str "[" i "]"))))))
      "dict_pattern" (doseq [n nodes :when (= "value" (:field n))] (matches! env n (when from (load! env from "[]"))))
      "class_pattern" (let [[root & fields] (:children n)
                            class (reduce (fn [v f] (load! env v (text f))) (value env root) fields) t (fresh env)]
                        (some->> class (fact env :typed t))
                        (doseq [m more :let [k (first (:children m))]]
                          (if (type? k "keyword_pattern")
                            (let [[name v] (:children k) got (load! env t (text name))]
                              (when (type? v "dotted_name") (when (= 1 (count (:children v))) (name! v got)))
                              (when-not (type? v "dotted_name") (matches! env {:type "case_pattern" :children [v]} got)))
                            (matches! env m nil))))
      nil)))

(defn- assigned
  "What is known once the variable `name` has the value at `v`, which is that of
  `node`."
  [{:keys [scopes] :as env} name v node]
  (if (versioned? env name)
    (let [t (fresh env) known (some->> node (constant env))]
      (assign env t v)
      (when known (vswap! (:constants env) assoc t known) (when (and (:text? env) (string? (first known))) (fact env :says t (first known))))
      (assoc-in env [:versions (variable scopes name)] t))
    env))

(def ^:private leaving
  "Functions that do not come back."
  #{"sys.exit" "os._exit" "os.abort" "flask.abort" "werkzeug.exceptions.abort"})

(defn- statement!
  "The facts of a statement. Answers what is known after it, or nil if that is
  what was, but for the variables that it binds."
  [{:keys [file scopes module code] :as env} node]
  (let [of #(value env %) inner #(do (run! env %) nil)
        truth (fn [n] (some-> n of (as-> v (calls-method env v "__bool__"))))]
    (case (:type node)
      ("function_definition" "class_definition" "decorated_definition") (do (definition! env node) nil)
      "assignment" (let [right (field node "right") chain? (type? right "assignment")
                         env (if chain? (run! env [right]) env)
                         v (when right (value env (if chain? (field right "left") right)))
                         left (field node "left")]
                     (when-let [t (field node "type")] (when (type? left "identifier") (annotate env (variable scopes (text-of file left)) t)))
                     (when (and right (type? left "identifier"))
                       (vswap! (:last-values env) assoc (variable scopes (text-of file left)) right))
                     (bind! env left v)
                     (let [name (when (type? left "identifier") (text-of file left))
                           after (cond (or (nil? right) (type? left "attribute" "subscript")) env
                                       (and name (nil? (field node "type"))) (assigned env name v right)
                                       :else (forgetting env [node]))]
                       (when (and name right (type? right "subscript")
                                  (#{"Union" "Optional" "Iterable" "Iterator" "AsyncIterable" "AsyncIterator" "List" "Dict" "Sequence" "Mapping" "Tuple" "list" "dict" "tuple" "Annotated"}
                                   (short-name env (field right "value"))))
                         (let [t (fresh env) place (variable scopes name)]
                           (doseq [p (distinct [place (now after place)])] (fact env :type-alias p t))
                           (annotate env t right)))
                       after))
      "augmented_assignment" (let [left (field node "left") right (field node "right") l (of left) r (of right) op (operators (str/replace (between env left right) "=" ""))]
                               (when op
                                 (let [result (cond->> (calls-method env l (str "__i" op "__") r) (:text? env) (conj [(derived env [l r])]) (:text? env) (either env))]
                                   (bind! env left result)
                                   (when (and l r (= "add" op)) (some->> (load! env r "[*]") (store! env l "[]")))
                                   (when (type? left "identifier")
                                     (assigned env (text-of file left) (either env [l result]) nil)))))
      "return_statement" (do (doseq [n (:children node) :let [v (of n)]]
                               (assign env (str code ":return") v)
                               (when (and v (:text? env))
                                 ;; `return page, 404`
                                 (let [t (fresh env)] (assign env t (or (first (get @(:tuples env) v)) v)) (fact env :offset t (:from node)) (fact env :answers code t))))
                             (assoc env :left? true))
      ("break_statement" "continue_statement") (assoc env :left? true)
      "for_statement" (let [from (of (field node "right")) env (forgetting env [node])]
                        (bind! env (field node "left") (elements env from (async? env node)))
                        (doseq [part ["body" "alternative"]] (some->> (field node part) vector (run! env)))
                        env)
      "with_statement" (do (doseq [item (mapcat :children (typed node "with_clause"))]
                             (let [n (field item "value") as (when (type? n "as_pattern") n) v (of (if as (first (:children as)) n))
                                   entered (calls-method env v (if (async? env node) "__aenter__" "__enter__")) held (when v (load! env v "[]"))]
                               (calls-method env v (if (async? env node) "__aexit__" "__exit__"))
                               (when as (let [t (fresh env)] (assign env t entered) (assign env t held) (bind! env (first (typed as "as_pattern_target")) t)))))
                           (run! (forgetting env [node]) [(field node "body")])
                           nil)
      "try_statement" (let [[body & more] (:children node) after (forgetting env [node])]
                        (let [{[last-of] true handlers false} (group-by #(type? % "finally_clause") more)
                              done (run! (run! env [body]) (filter #(type? % "else_clause") handlers))
                              after (joined after (remove :left? (cons done (mapv #(run! after [%]) (remove #(type? % "else_clause") handlers)))))]
                          (if last-of (run! after [last-of]) after)))
      ("except_clause" "except_group_clause")
      (let [[head & more] (:children node)]
        (if (type? head "as_pattern")
          (let [[e target] (:children head) t (fresh env) after (forgetting env [head])]
            (doseq [n (if (type? e "tuple") (:children e) [e])] (some->> (of n) (fact env :typed t)))
            (bind! env target t) (run! after more))
          (run! env (:children node))))
      "if_statement"
      (loop [[n & more] (cons node (filter #(= "alternative" (:field %)) (:children node))) env' env ended []]
        (let [condition (when n (field n "condition")) [known :as known?] (some->> condition (constant env'))]
          (some-> condition (->> (value env')) (as-> v (calls-method env' v "__bool__")))
          (cond (nil? n) (joined env (remove :left? (conj ended env')))
                (type? n "else_clause") (joined env (remove :left? (conj ended (run! env' (:children n)))))
                (and known? (not (truthy? known))) (recur more env' ended)
                :else (let [body [(field n "consequence")] ended (conj ended (run! (narrowed env' condition true body) body))]
                        (if known?
                          (joined env (remove :left? ended))
                          (recur more (narrowed env' condition false body) ended))))))
      "while_statement"
      (let [env (forgetting env [node]) condition (field node "condition") body [(field node "body")]]
        (some->> (value env condition) (#(calls-method env % "__bool__")))
        (run! (narrowed env condition true body) body)
        (run! env (filter #(= "alternative" (:field %)) (:children node)))
        env)
      ("import_statement")
      (doseq [n (filter #(= "name" (:field %)) (:children node))]
        (if (type? n "aliased_import")
          (fact env :import (variable scopes (text-of file (field n "alias"))) (found file (text-of file (field n "name"))))
          (let [root (first (str/split (text-of file n) #"\."))] (fact env :import (variable scopes root) (found file root)))))
      "import_from_statement"
      (when-let [from (some->> (absolute file (field node "module_name")) (found file))]
        (if (seq (typed node "wildcard_import"))
          (fact env :star module from)
          (doseq [n (filter #(= "name" (:field %)) (:children node))]
            (let [[name as] (if (type? n "aliased_import") [(field n "name") (field n "alias")] [n n])]
              (fact env :from (variable scopes (text-of file as)) from (text-of file name))))))
      ("comment" "pass_statement" "global_statement" "nonlocal_statement" "future_import_statement" "type_alias_statement") nil
      "delete_statement"
      (doseq [n (mapcat #(if (type? % "expression_list") (:children %) [%]) (:children node))]
        (case (:type n)
          "subscript" (let [object (of (field n "value")) index (doall (map of (filter #(= "subscript" (:field %)) (:children n))))]
                        (calls-method env object "__delitem__" (first index)) (hashed! env (first index) object))
          "attribute" (calls-method env (of (field n "object")) "__delattr__")
          (of n)))
      "raise_statement" (let [[e & more] (doall (map of (:children node)))]
                          (when e (let [t (fresh env)] (fact env :raises t e) (fact env :in t code)))
                          (assoc env :left? true))
      "match_statement"
      (let [subjects (filter #(= "subject" (:field %)) (:children node)) subject (either env (mapv of subjects))
            known (when (= 1 (count subjects)) (constant env (first subjects)))
            clauses (mapcat #(cond (type? % "case_clause") [%] (type? % "block") (typed % "case_clause")) (:children node))]
        (loop [[n & more] clauses ended []]
          (let [patterns (when n (typed n "case_pattern")) guard (when n (first (typed n "if_clause")))
                hit (when n (cond guard nil
                                  (= ["_"] (map #(text-of file %) patterns)) true
                                  known (let [[p :as all] (mapcat #(if (type? % "union_pattern") (:children %) [%]) (mapcat :children patterns))
                                              said (map #(constant env %) all)]
                                          (when (and p (every? some? said)) (boolean (some #{known} said))))))]
            (cond (nil? n) (joined env (remove :left? (conj ended env)))
                  (false? hit) (recur more ended)
                  :else (let [env' (forgetting env patterns)]
                          (doseq [p patterns] (matches! env' p subject))
                          (when guard (run! env' (:children guard)))
                          (let [ended (conj ended (run! env' (filter #(type? % "block") (:children n))))]
                            (if hit (joined env (remove :left? ended)) (recur more ended))))))))
      "expression_statement" (let [after (run! env (:children node)) call (first (:children node))]
                               (if (and (type? call "call") (leaving (qualified env (field call "function")))) (assoc after :left? true) after))
      ("block" "else_clause" "finally_clause") (run! env (:children node))
      "assert_statement" (do (inner (:children node)) (narrowed env (first (:children node)) true))
      ("print_statement" "format_specifier" "module") (inner (:children node))
      (do (of node) nil))))

(defn- found
  "The module that is imported as `name`. If the program has none of that name,
  it can be one next to the file, or next to a directory around it, from where the
  program is started."
  [{:keys [modules package]} name]
  (let [root (first (str/split name #"\."))]
    (or (when (and (seq modules) (not (contains? modules root)))
          (some (fn [n] (let [around (str/join "." (take n package))] (when (contains? modules (str around "." root)) (str around "." name))))
                (range (count package) 0 -1)))
        name)))

(defn- run!
  "The facts of statements. Answers what is known after them."
  [env nodes]
  (reduce (fn [env node]
            (if (:left? env)
              ;; Nothing gets here, but functions can be read.
              (do (when (type? node "function_definition" "class_definition" "decorated_definition") (definition! env node)) env)
              (let [env (if (get-in env [:file :walrus?]) (forgetting env (nodes-in node "named_expression")) env)]
                (or (statement! env node) (forgetting env [node])))))
          env nodes))

(def ^:private modelled-builtins ["eval" "exec" "compile" "open" "input" "__import__"])

(defn facts
  "The facts of a file. With `:text` in the options, also what `lesart.taint`
  needs to follow text; `:model` is for the files that say what a library does."
  [{:keys [roots model modules] with-text :text} path text]
  (let [{:keys [children]} (tree-sitter/parse :python text)
        [parts package?] (module-parts roots path)
        module (str/join "." parts)
        star? (some #(type? % "wildcard_import") (mapcat :children (nodes-in {:children children} "import_from_statement")))
        file {:text text :modules modules :module module :package (if package? parts (vec (butlast parts))) :star? (boolean star?) :walrus? (str/includes? text ":=")
              :shared (into #{} (mapcat #(re-seq #"\w+" (second %))) (re-seq #"(?m)^\s*(?:global|nonlocal)\s+(.*)" text))}
        env {:file file :module module :facts (volatile! (transient [])) :counter (volatile! 0) :lambdas (volatile! {}) :bases (volatile! {}) :last-values (volatile! {}) :tuples (volatile! {}) :constants (volatile! {}) :code module
             :text? (boolean (or with-text model)) :model? (boolean model) :builtins (when (or with-text model) (set modelled-builtins))}
        top {:kind :module :name module :names (bindings file children)}
        env (assoc env :scopes (list top))]
    (fact env :module module) (fact env :new module module) (when model (fact env :model module))
    ;; The packages around it, that need no file of their own.
    (doseq [n (range 1 (count parts)) :let [package (str/join "." (take n parts))]]
      (fact env :module package) (fact env :new package package) (fact env :slot package (nth parts n) (str/join "." (take (inc n) parts))))
    (doseq [name (keys (:names top))] (fact env :slot module name (str module "." name)))
    (run! env children)
    (persistent! @(:facts env))))

(defn module-name
  "What the file at `path` is imported as."
  [{:keys [roots]} path]
  (str/join "." (first (module-parts roots path))))

(defn program
  "The facts of all `files`, `[path text]` for each. Knows the modules that there
  are, so an import finds one that is not where its name says. `:models` in the
  options are files, too, that count instead of those with the same path."
  [{:keys [models] :as opts} files]
  (let [model? (into #{} (map first) models)
        files (concat (remove (comp model? first) files) models)
        names (map #(str/split (module-name opts (first %)) #"\.") files)
        opts (assoc opts :modules (into #{} (for [parts names, n (range (count parts))] (str/join "." (take (inc n) parts)))))]
    (into [] (mapcat (fn [[path text]] (facts (cond-> opts (model? path) (assoc :model true)) path text))) files)))
