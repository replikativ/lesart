(ns lesart.rust
  "Reads Rust. Less complete than the others: names in macros and `use x::*` of
  what has further ones are often not found. See `lesart.names`.

  Names are paths with dots, \"app.model.Task.run\". What an `impl` has is named
  after its type."
  (:require [clojure.string :as str]
            [lesart.names :as names]
            [lesart.syntax :as syntax :refer [at between but field fields member text type? typed]]))

(set! *warn-on-reflection* true)

(declare expr tpe statement patterns block)

(def ^:dynamic ^:private *module* nil)
;; The names of what a file has, which `use` may begin with.
(def ^:dynamic ^:private *items* nil)
(def ^:private identifiers #{"identifier" "type_identifier" "field_identifier" "shorthand_field_identifier"})
(defn- exprs [nodes] (keep expr nodes))
(defn- upper? [^String name] (Character/isUpperCase (.charAt name 0)))

;; What the standard library has for `use` without asking.
(def ^:private prelude #{"Option" "Some" "None" "Result" "Ok" "Err" "Vec" "String" "Box" "ToString" "ToOwned" "Clone" "Copy" "Send" "Sync" "Sized" "Drop" "Fn" "FnMut" "FnOnce" "Iterator" "IntoIterator" "Extend" "DoubleEndedIterator" "ExactSizeIterator" "Default" "PartialEq" "PartialOrd" "Eq" "Ord" "AsRef" "AsMut" "Into" "From" "TryFrom" "TryInto" "FromIterator" "drop"})

(defn- path
  "A node for a path like `crate::a::B`, in `make`, that makes one of a name."
  [node]
  (case (:type node)
    "crate" (at node :ref :target (first *module*) :silent? true)
    "self" (if (:path? node) (at node :ref :target (str/join "." *module*) :silent? true) (at node :this))
    "super" (at node :ref :target (str/join "." (butlast *module*)) :silent? true)
    "metavariable" nil
    ("identifier" "type_identifier") (if (= "Self" (text node)) (at node :this) (at node :name :name (text node) :type? (= "type_identifier" (:type node)) :head? (:path? node)))
    ("scoped_identifier" "scoped_type_identifier")
    (if-let [p (field node "path")]
      (if (and (type? p "super") (:path? node)) (member node (path p) (field node "name"))
          (member node (path (assoc p :path? true)) (field node "name")))
      (at node :name :name (text (field node "name")) :head? true))
    "generic_type" (tpe node)
    "generic_function" (path (field node "function"))
    "bracketed_type" (let [q (first (:children node))] (if (type? q "qualified_type") (at node :typed :type (tpe (field q "type")) :value (some-> (field q "alias") tpe)) (tpe q)))
    (tpe node)))

(defn- params [node]
  (let [ps (:children (field node "parameters"))]
    (for [p ps :when (type? p "parameter" "self_parameter" "identifier" "tuple_pattern" "reference_pattern" "struct_pattern" "tuple_struct_pattern" "_" "mut_pattern")]
      (case (:type p)
        "self_parameter" (at p :let :this? true :param? true :type (some-> (field p "type") tpe))
        "parameter" (at p :let :param? true :nothing? true :pattern (field p "pattern") :type (tpe (field p "type")))
        (at p :let :param? true :nothing? true :pattern p)))))

(defn- bind
  "Parameters, and statements for the patterns that they are."
  [ps]
  (let [simple (fn [{:keys [pattern] :as p}]
                 (let [found (when pattern (patterns pattern nil))]
                   (if (and (= 1 (count found)) (= :let (:op (first found))) (= "" (second (first (:bind (first found))))))
                     [(assoc p :bind (:bind (first found))) nil]
                     (if pattern
                       (let [name (str "\u0000" (:from p))]
                         [(assoc p :bind [[name "" nil]]) (patterns pattern (at p :name :name name))])
                       [(assoc p :bind []) nil]))))]
    (let [found (map simple ps)] {:params (map first found) :body (mapcat second found)})))

(defn- bounds [node] (when-let [types (seq (keep #(when-not (type? % "lifetime") (tpe %)) (:children node)))] (if (next types) (at node :all :types types) (first types))))

(defn- type-params [node]
  (let [where (into {} (for [p (:children (first (typed node "where_clause"))) :when (field p "left")] [(text (field p "left")) (field p "bounds")]))]
    (concat
     (for [p (:children (field node "type_parameters")) :when (type? p "type_parameter") :let [name (text (field p "name")) all (keep #(some-> % bounds) [(field p "bounds") (get where name)])]]
       (at p :let :param? true :type-param? true :nothing? true :bind [[name "" nil]] :type (if (next all) (at p :all :types all) (first all)) :refs [(some-> (field p "default_type") tpe)]))
     (for [p (:children (first (typed node "where_clause"))) :when (and (field p "left") (not (type? (field p "left") "type_identifier")))]
       (at p :seq :children [(tpe (field p "left")) (some-> (field p "bounds") bounds)])))))

(defn- tpe [node]
  (when node
    (let [children (:children node)]
      (case (:type node)
        ("type_identifier" "identifier" "scoped_type_identifier" "scoped_identifier" "self" "crate" "super") (path node)
        ("primitive_type" "lifetime" "never_type" "unit_type" "mutable_specifier") nil
        ("reference_type" "pointer_type") (tpe (field node "type"))
        "generic_type" (let [args (remove #(type? % "lifetime") (:children (field node "type_arguments"))) type (tpe (field node "type")) item (first (filter #(type? % "type_binding") args))]
                         (at node :generic :type (cond-> type (= :member (:op type)) identity) :args (map #(if (type? % "type_binding") (tpe (field % "type")) (tpe %)) (if item (cons item (remove #{item} args)) args))))
        "type_binding" (tpe (field node "type"))
        ("slice_type" "array_type") (at node :items :type (tpe (field node "element")) :refs [(some-> (field node "length") expr)])
        "tuple_type" (at node :tuple :types (map tpe children))
        ("dynamic_type" "abstract_type") (tpe (field node "trait"))
        ("bounded_type" "trait_bounds" "higher_ranked_trait_bound") (bounds node)
        "function_type" (at node :fn-type :params (map-indexed (fn [i p] (at p :let :param? true :bind [] :type (tpe (if (type? p "parameter") (field p "type") p)))) (:children (field node "parameters")))
                            :returns (some-> (field node "return_type") tpe))
        "macro_invocation" (expr node)
        (at node :seq :children (keep tpe children))))))

(defn- values-of
  "Wraps a value so that a place in it can be asked for."
  [value place]
  (if (= "" place) value (when value (assoc value :op :place :of value :place place))))

(defn- patterns
  "The statements that a pattern stands for, of `value`, a node or nil."
  [node value]
  (when node
    (let [children (:children node)
          of (fn [suffix] (when value {:op :part :from (:from value) :to (:to value) :of value :suffix suffix}))
          typed-value (fn [type] {:op :typed-pattern :from (:from node) :to (:to node) :type type})]
      (case (:type node)
        ("identifier" "shorthand_field_identifier")
        (if (upper? (text node)) [(at node :name :name (text node))]
            [(at node :let :bind [[(text node) "" nil]] :value value :nothing? true :silent? true)])
        "match_pattern" (concat (patterns (first (remove #(= "condition" (:field %)) children)) value) [(some-> (field node "condition") expr)])
        ("mut_pattern" "reference_pattern" "ref_pattern") (patterns (last children) value)
        "or_pattern" (mapcat #(patterns % value) children)
        "captured_pattern" (mapcat #(patterns % value) children)
        "tuple_pattern" (mapcat (fn [i c] (patterns c (of (str "." i)))) (range) children)
        "slice_pattern" (mapcat (fn [c] (patterns c (of "[]"))) children)
        "tuple_struct_pattern"
        (let [type (field node "type") name (text type) args (rest children)]
          (case name
            ("Some" "Ok") (mapcat #(patterns % value) args)
            "Err" (mapcat #(patterns % (of "#err")) args)
            (cons (path type) (mapcat (fn [i c] (patterns c {:op :part :from (:from type) :to (:to type) :of (path type) :suffix (str "." i)})) (range) args))))
        "struct_pattern"
        (let [type (path (field node "type"))]
          (cons type
                (mapcat (fn [f]
                          (when (type? f "field_pattern")
                            (let [name (field f "name") value (assoc (member name type name) :of-type? true)]
                              (if-let [p (field f "pattern")]
                                (cons value (patterns p value))
                                [value (at name :let :bind [[(text name) "" nil]] :value value :nothing? true :silent? true)]))))
                        (rest children))))
        ("scoped_identifier") [(path node)]
        "const_block" [(expr node)]
        "macro_invocation" [(expr node)]
        ("range_pattern") (map expr children)
        nil))))

(defn- function [node]
  (let [{:keys [params body]} (bind (params node)) b (field node "body")]
    {:type-params (type-params node) :params params :returns (some-> (field node "return_type") tpe)
     :body (concat body (when b (if (type? b "block") (let [{:keys [children value]} (block b)] (concat (if value (butlast children) children) (when value [{:op :return :from (:from value) :to (:to value) :value value}])))
                                    [(at b :return :value (expr b))])))}))

(def ^:private items #{"function_item" "struct_item" "enum_item" "union_item" "trait_item" "impl_item" "mod_item" "use_declaration" "const_item" "static_item" "type_item" "macro_definition" "extern_crate_declaration" "function_signature_item" "associated_type" "foreign_mod_item"})

(defn- block [node]
  (let [children (remove #(type? % "label" "empty_statement") (:children node)) tail (last children)
        value? (and tail (not (items (:type tail))) (not (type? tail "expression_statement" "let_declaration" "attribute_item" "inner_attribute_item" "macro_definition")))
        ;; `match x {}` at the end is a statement to the parser.
        value? (or value? (and tail (type? tail "expression_statement") (type? (first (:children tail)) "match_expression" "if_expression" "block" "unsafe_block") (not (str/ends-with? (text tail) ";"))))
        value (when value? (expr (if (type? tail "expression_statement") (first (:children tail)) tail)))]
    (at node :block :children (concat (keep statement (if value? (butlast children) children)) (when value [value])) :value value)))

(defn- tokens
  "What a macro is called with. The parser leaves its tokens as they are, and most
  are expressions."
  [node]
  (let [glue (fn [a b] (str/trim (between a b)))]
    (loop [[c & more :as all] (seq (:children node)) found []]
      (if-not c
        found
        (if (or (identifiers (:type c)) (type? c "self" "crate" "super"))
          (let [[e more]
                (loop [e (path (cond-> c (and (first more) (= "::" (glue c (first more)))) (assoc :path? true))) before c more more]
                  (let [n (first more) g (when n (glue before n))]
                    (cond
                      (and n (#{"." "::" "?."} g) (or (identifiers (:type n)) (type? n "integer_literal")))
                      (recur (member n e n) n (rest more))
                      (and n (= "" g) (type? n "token_tree") (str/starts-with? (text n) "("))
                      (recur (at c :call :fn e :args (tokens n)) n (rest more))
                      (and n (= "" g) (type? n "token_tree") (str/starts-with? (text n) "["))
                      (recur (at c :index :object e :args (tokens n)) n (rest more))
                      ;; name = value
                      (and n (re-matches #"=" g) (= before c)) [nil more]
                      :else [e more])))]
            (recur more (cond-> found e (conj e))))
          (recur more (into found (if (type? c "token_tree") (tokens c) nil))))))))

(defn- expr [node]
  (when node
    (let [children (:children node)]
      (case (:type node)
        ("identifier" "scoped_identifier" "generic_function" "self" "crate" "super" "bracketed_type")
        (let [e (path node)] (if (type? node "generic_function") (at node :same :value e :others (map tpe (:children (field node "type_arguments")))) e))
        "field_expression" (member node (expr (field node "value")) (field node "field"))
        "index_expression" (if (type? (second children) "range_expression") (at node :same :value (expr (first children)) :others [(expr (second children))])
                               (at node :index :object (expr (first children)) :args (exprs (rest children))))
        ("try_expression" "await_expression" "parenthesized_expression" "unary_expression") (at node :same :value (expr (last children)))
        "reference_expression" (at node :same :value (expr (field node "value")))
        "call_expression"
        (let [f (field node "function") args (exprs (:children (field node "arguments"))) name (when (type? f "identifier") (text f)) f* (expr f)]
          (case name
            ("Some" "Ok") (at node :same :value (first args) :others (rest args))
            (if (and (= :same (:op f*)) (type? f "generic_function")) (at node :call :fn (:value f*) :args args :refs (:others f*))
                (at node :call :fn f* :args args))))
        "struct_expression"
        (let [type (tpe (field node "name"))]
          (at node :typed :type type
              :value (at node :object :entries (for [f (:children (field node "body"))]
                                                 (case (:type f)
                                                   "shorthand_field_initializer" (let [n (last children) n (last (:children f))] {:name (text n) :at (:from n) :value (expr n)})
                                                   "field_initializer" {:name (text (field f "field")) :at (:from (field f "field")) :value (expr (field f "value"))}
                                                   {:name "..." :value (expr (last (:children f)))})))))
        "type_cast_expression" (at node :typed :type (tpe (field node "type")) :value (expr (field node "value")))
        "closure_expression" (merge (at node :lambda) (function node))
        "block" (block node)
        ("unsafe_block" "async_block" "const_block") (at node :same :value (some-> (first (typed node "block")) block))
        ;; Every branch is read once: twice would double with every `else if`.
        ("if_expression") (let [values [(expr (field node "consequence")) (some-> (field node "alternative") :children first expr)]]
                            (at node :block* :children [(at node :block :children (concat (some-> (field node "condition") expr vector) values)
                                                            :value (at node :any-of :values values))]))
        "let_condition" (let [value (expr (field node "value"))] (at node :seq :children (cons value (patterns (field node "pattern") value))))
        "let_chain" (at node :seq :children (exprs children))
        "match_expression"
        (let [value (expr (field node "value"))
              arms (doall (for [arm (:children (field node "body")) :when (type? arm "match_arm")]
                            (let [v (expr (field arm "value"))] (at arm :block :children (concat (patterns (field arm "pattern") value) [v]) :value v))))]
          (at node :any-of :others [value] :values arms))
        "for_expression" (let [value (expr (field node "value"))]
                           (at node :block :children (concat [value] (patterns (field node "pattern") {:op :part :from (:from node) :to (:to node) :of value :suffix "[]"}) [(expr (field node "body"))])))
        "while_expression" (at node :block :children (exprs children))
        ("array_expression") (at node :list :each "[]" :values (exprs children))
        "tuple_expression" (at node :object :entries (map-indexed (fn [i c] {:name (str i) :value (expr c)}) children))
        ("return_expression" "break_expression") (if (type? node "return_expression") (at node :return :value (expr (first children))) (at node :seq :children (exprs children)))
        "macro_invocation" (let [name (text (field node "macro")) args (tokens (first (typed node "token_tree")))
                                 macro (at node :name :name (last (str/split name #"::")) :macro? true)]
                             (case name
                               "vec" (at node :list :each "[]" :values args)
                               ("matches" "dbg") (at node :same :value (first args) :others (rest args))
                               (at node :seq :children (cons macro args))))
        ("type_arguments" "generic_type" "type_identifier" "scoped_type_identifier") (tpe node)
        ("line_comment" "block_comment" "string_literal" "integer_literal" "label") nil
        (at node :seq :children (keep statement children))))))

(defn- uses
  "`[name target position]` of `use`."
  [node prefix]
  (let [join (fn [prefix more] (if prefix (str prefix "." more) more))
        whole (fn whole [prefix n]
                (case (:type n)
                  "crate" (first *module*)
                  "self" (or prefix (str/join "." *module*))
                  "super" (if (and prefix (= prefix (str/join "." (take (count (str/split prefix #"\.")) *module*)))) (str/join "." (butlast (str/split prefix #"\."))) (str/join "." (butlast *module*)))
                  "scoped_identifier" (let [before (if-let [p (field n "path")] (whole prefix p) nil) name (field n "name")]
                                        (if (type? name "super") (str/join "." (butlast (str/split before #"\."))) (join before (text name))))
                  (join prefix (text n))))]
    (case (:type node)
      ("identifier" "scoped_identifier" "crate") [[(last (str/split (text node) #"::")) (whole prefix node) node]]
      "self" [[(last (str/split (or prefix "self") #"\.")) prefix node]]
      "use_as_clause" [[(text (field node "alias")) (whole prefix (field node "path")) node]]
      "use_list" (mapcat #(uses % prefix) (:children node))
      "scoped_use_list" (uses (field node "list") (if-let [p (field node "path")] (whole prefix p) prefix))
      "use_wildcard" [[:star (if-let [c (first (:children node))] (whole prefix c) prefix) node]]
      nil)))

(defn- shape-of [body]
  (when body
    (if (type? body "ordered_field_declaration_list")
      (map-indexed (fn [i t] {:name (str i) :type (tpe t) :node t}) (fields body "type"))
      (for [f (:children body) :when (type? f "field_declaration")] {:name (text (field f "name")) :type (tpe (field f "type")) :node f}))))

(defn- constructor
  "`Id(1)` is an Id."
  [node name]
  (at node :fn-type :returns (assoc name :silent? true)))

(defn- statement [node]
  (when node
    (let [children (:children node) name (some-> (field node "name") text)]
      (case (:type node)
        ("attribute_item" "inner_attribute_item" "empty_statement" "line_comment" "block_comment") nil
        "expression_statement" (expr (first children))
        "let_declaration"
        (let [value (some-> (field node "value") expr) type (some-> (field node "type") tpe) p (field node "pattern")
              found (patterns p value)]
          (if (and (= 1 (count found)) (:bind (first found)))
            (at node :seq :children [(assoc (first found) :to (:to node) :type type :silent? false :value value) (some-> (field node "alternative") expr)])
            (at node :seq :children (concat [type value] (map #(cond-> % (:bind %) (assoc :to (:to node))) (if type (patterns p {:op :typed :from (:from node) :to (:to node) :type type}) found)) [(some-> (field node "alternative") expr)]))))
        ("function_item" "function_signature_item") (merge (at node :function :name name :flat? (type? node "function_signature_item")) (function node))
        ("struct_item" "union_item")
        (let [body (field node "body") self (at node :name :name name)]
          (at node :class :kind :struct :name name :type-params (type-params node)
              :members (concat (for [{:keys [name type node]} (shape-of body)] (at node :field :name name :type type))
                               (when (type? body "ordered_field_declaration_list") [(at node :field :silent? true :type (constructor node self))]))))
        "enum_item"
        (let [self (at node :name :name name :silent? true)]
          (at node :class :kind :enum :name name :type-params (type-params node)
              :members (for [v (:children (field node "body")) :when (type? v "enum_variant") :let [body (field v "body") shape (when body (at v :shape :members (shape-of body)))]]
                         (at v :field :name (text (field v "name")) :type (at v :all :types (remove nil? [self (when (type? body "ordered_field_declaration_list") (constructor v self)) shape])) :refs [(some-> (field v "value") expr)]))))
        "trait_item"
        (at node :class :kind :trait :name name :type-params (type-params node) :bases (some->> (field node "bounds") :children (remove #(type? % "lifetime")) (map tpe))
            :members (keep statement (:children (field node "body"))))
        "impl_item"
        (let [members (keep statement (:children (field node "body"))) trait (field node "trait")]
          (at node :impl :kind :impl :type (tpe (field node "type")) :type-params (type-params node) :bases (when trait [(tpe trait)])
              :hidden? (and (nil? trait) (every? #(= :function (:op %)) (remove nil? members))) :members members))
        "associated_type" (at node :field :name name :type (some-> (field node "bounds") bounds))
        "type_item" (at node :class :kind :type :name name :type-params (type-params node) :bases [(tpe (field node "type"))])
        ("const_item" "static_item") (at node :let :hoisted? true :bind [[name "" nil]] :type (some-> (field node "type") tpe) :value (some-> (field node "value") expr))
        "mod_item" (if-let [body (field node "body")]
                     (binding [*module* (conj *module* name)] (at node :class :kind :namespace :name name :members (doall (keep statement (:children body)))))
                     (at node :import :bind name :target (str/join "." (conj *module* name)) :silent? true))
        "foreign_mod_item" (at node :seq :children (keep statement (:children (field node "body"))))
        "macro_definition" (at node :function :kind :macro :name name)
        "extern_crate_declaration" (let [n (or (field node "alias") (field node "name")) target (text (field node "name"))]
                                     (at node :seq :children [(at n :import :bind (text n) :target target)
                                                              (when (seq (typed node "visibility_modifier")) (at n :export :name (text n) :target target))]))
        "use_declaration"
        (let [public? (seq (typed node "visibility_modifier"))]
          (at node :seq :children
              (mapcat (fn [[name target n]]
                        (let [target (if (and target (not (str/includes? target ".")) (= target "self")) (str/join "." *module*) target)]
                          (if (= :star name) [(at n :star :target target :binds? true)]
                              [(at n :import :bind name :target target :relative? true)
                               (when public? (at n :export :name name :target target))])))
                      (for [[name target n] (uses (field node "argument") nil) :let [first* (first (str/split (str target) #"\."))]]
                        [name (if (and (or (contains? *items* first*) (and (seq first*) (upper? first*))) (not (re-find #"^(crate|self|super)\b" (str/triml (str/replace (text (field node "argument")) #"^::" "")))))
                                (str (str/join "." *module*) "." target) target) n]))))
        (expr node)))))

(def ^:private language
  (let [one (fn [names kind] (zipmap (str/split names #" ") (repeat kind)))]
    {:known prelude :sequential? true :separate-types? false :items ["[]"] :each "[]" :tuple "."
     :ambient (fn [_ name {:keys [head?]}] (when (and head? (not (upper? name))) name))
     :containers (merge (one "Box Rc Arc Option Cell RefCell Mutex RwLock Cow Pin MutexGuard RwLockReadGuard RwLockWriteGuard Ref RefMut ManuallyDrop OnceCell OnceLock LazyLock Lazy Reverse Weak Into AsRef Deref From Borrow ArcSwap" [:same 0])
                        (one "Result" [:result 0])
                        (one "Vec VecDeque HashSet BTreeSet BinaryHeap Iterator IntoIterator DoubleEndedIterator ExactSizeIterator Iter IntoIter IndexSet FxHashSet Stream Receiver SmallVec Peekable" [:slots [["[]" 0]]])
                        (one "HashMap BTreeMap IndexMap FxHashMap DashMap" [:slots [[".get()" 1] ["[].0" 0] ["[].1" 1]]]))
     :strong #{"unwrap" "expect" "clone" "as_ref" "as_mut" "to_owned" "unwrap_or_default" "unwrap_or" "unwrap_or_else" "ok_or" "ok_or_else" "as_deref" "as_deref_mut" "cloned" "copied" "map_err" "ok" "into_inner" "context" "with_context" "borrow" "borrow_mut" "take" "lock" "or_else" "expect_err"}
     :aliased {"iter" "" "iter_mut" "" "into_iter" "" "rev" "" "skip" "" "peekable" "" "drain" "" "collect" "" "as_slice" "" "to_vec" "" "filter" "" "skip_while" "" "take_while" "" "chain" "" "read" "" "write" "" "into" "" "by_ref" "" "step_by" "" "inspect" "" "fuse" "" "get_or_insert_with" "" "deref" "" "sorted" "" "load" "" "or" "" "replace" "" "as_mut_slice" "" "unwrap_unchecked" ""
               "next" "[]" "pop" "[]" "last" "[]" "first" "[]" "last_mut" "[]" "first_mut" "[]" "pop_front" "[]" "pop_back" "[]" "front" "[]" "back" "[]" "nth" "[]" "peek" "[]" "next_back" "[]" "recv" "[]" "swap_remove" "[]" "find" "[]" "min_by_key" "[]" "max_by_key" "[]" "iter().next()" "[]"
               "get" #{".get()" "[]"} "get_mut" #{".get()" "[]"} "remove" #{".get()" "[]"} "insert" ".get()" "entry" ".get()" "or_insert_with" "" "or_insert" "" "or_default" "" "values" #{:values} "values_mut" #{:values} "into_values" #{:values} "keys" #{:keys} "into_keys" #{:keys} "enumerate" #{:enumerate}}
     :callbacks (merge (zipmap ["for_each" "any" "all" "position" "filter" "find" "take_while" "skip_while" "partition" "retain" "sort_by_key" "min_by_key" "max_by_key" "inspect" "is_some_and" "is_ok_and" "map_or" "rposition"] (repeat {:params [["[]" ""]]}))
                       {"map" {:params [["[]" ""]] :returns :both} "and_then" {:params [["[]" ""]] :returns :lambda} "filter_map" {:params [["[]" ""]] :returns :both} "flat_map" {:params [["[]" ""]] :returns :lambda}
                        "find_map" {:params [["[]" ""]] :returns :lambda} "sort_by" {:params [["[]"] ["[]"]]} "map_err" {:params [["#err"]] :returns :same} "unwrap_or_else" {:params [["#err"]] :returns :same}
                        "then" {:params [] :returns :lambda}})}))

(defn- module-name [crates path]
  (let [[dir name] (first (sort-by (comp - count first) (filter #(str/starts-with? path (str (first %) "/")) crates)))
        [dir name] (if dir [dir name] (let [[_ dir name] (re-find #"^(?:(.*)/)?src/" path)] [(when dir (str dir "/src")) (last (str/split (or dir "crate") #"/"))]))
        parts (str/split (str/replace (if dir (subs path (inc (count dir))) (str/replace path #"^src/" "")) #"\.rs$" "") #"/")
        parts (if (#{"mod" "lib" "main"} (last parts)) (butlast parts) parts)]
    (into [(str/replace (or name "crate") "-" "_")] parts)))

(defn reader
  "    :crates  the names of crates by where their root is, [[\"crates/core/src\" \"app_core\"]]"
  ([] (reader nil))
  ([{:keys [crates positions?]}]
   {:name :rust :version 1 :extensions #{"rs"}
    :read (fn [path payload]
            (binding [*module* (module-name crates path)]
              (syntax/read-file :rust payload nil
                                (fn [root comments]
                                  (binding [*items* (into #{} (comp (filter #(#{"mod_item" "enum_item"} (:type %))) (map #(text (field % "name")))) (:children root))]
                                    (names/forms {:text syntax/*text* :language language :positions? positions? :comments comments :module (str/join "." *module*)
                                                  :nodes (doall (keep statement (:children root)))}))))))}))
