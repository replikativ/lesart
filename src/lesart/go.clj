(ns lesart.go
  "Reads Go. See `lesart.names`.

  Names are those by which others import something, \"example.org/app/model.Task.Run\"."
  (:require [clojure.string :as str]
            [lesart.alias :as alias]
            [lesart.names :as names]
            [lesart.syntax :as syntax :refer [at but field fields member text type? typed]]))

(set! *warn-on-reflection* true)

(declare expr tpe statement)

(def ^:private builtin
  (into #{} (str/split "append cap clear close complex copy delete imag len make max min new panic print println real recover true false nil iota error any comparable bool byte rune string int int8 int16 int32 int64 uint uint8 uint16 uint32 uint64 uintptr float32 float64 complex64 complex128 _" #" ")))

(defn- unquoted [node] (when node (str/replace (text node) #"^[\"`]|[\"`]$" "")))
(defn- exprs [node] (keep expr (:children node)))
(defn- block [node nodes] (at node :block :children (remove nil? nodes)))
(defn- statements [node] (keep statement (if (type? node "block") (mapcat #(if (type? % "statement_list") (:children %) [%]) (:children node)) (:children node))))

(defn- params [node name]
  (for [p (:children (field node name)) :when (type? p "parameter_declaration" "variadic_parameter_declaration")
        :let [rest? (type? p "variadic_parameter_declaration") type (some-> (field p "type") tpe) type (if (and rest? type) (at p :items :type type) type) names (fields p "name")]
        n (or (seq names) [nil])]
    (at p :let :param? true :nothing? true :rest? rest? :bind (when n [[(text n) "" nil]]) :type type)))

(defn- result [node]
  (when-let [r (field node "result")]
    (if (type? r "parameter_list")
      (let [types (map #(or (:type %) (at r :nothing)) (params node "result"))] (if (= 1 (count types)) (first types) (at r :tuple :types types)))
      (tpe r))))

(defn- type-params [node]
  (for [p (:children (field node "type_parameters")) n (fields p "name")]
    (at p :let :param? true :type-param? true :nothing? true :bind [[(text n) "" nil]] :type (some-> (field p "type") tpe))))

(defn- function [node]
  {:type-params (type-params node) :params (doall (params node "parameters")) :returns (result node)
   ;; What it returns has names as well.
   :body (let [body (field node "body")]
           (when body (concat (for [p (params node "result") :when (:bind p)] (dissoc p :param?)) (statements body))))})

(defn- last-name [node]
  (case (:type node) ("type_identifier" "identifier" "package_identifier") (text node) "qualified_type" (text (field node "name"))
        "generic_type" (last-name (field node "type")) (some last-name (:children node))))

(defn- members [node]
  (case (:type node)
    "struct_type" (for [f (:children (first (:children node))) :when (type? f "field_declaration") :let [type (tpe (field f "type")) names (fields f "name")]
                        n (or (seq names) [nil])]
                    {:name (if n (text n) (last-name (field f "type"))) :type type :embedded? (nil? n) :node f})
    "interface_type" (for [m (:children node) :when (type? m "method_elem")] {:name (text (field m "name")) :method (function m) :node m})
    nil))

(defn- tpe [node]
  (when node
    (let [children (:children node)]
      (case (:type node)
        ("type_identifier" "identifier") (let [name (text node)] (when-not (builtin name) (at node :name :name name :type? true)))
        "qualified_type" (member node (let [p (field node "package")] (at p :name :name (text p))) (field node "name"))
        ("pointer_type" "parenthesized_type" "type_constraint" "type_elem") (if (= 1 (count children)) (tpe (first children)) (at node :seq :children (map tpe children)))
        "generic_type" (at node :generic :type (tpe (field node "type")) :args (map tpe (:children (field node "type_arguments"))))
        ("slice_type" "array_type" "implicit_length_array_type") (at node :items :type (tpe (field node "element")) :refs [(some-> (field node "length") expr)])
        "channel_type" (at node :items :type (tpe (field node "value")))
        "map_type" (at node :items :type (tpe (field node "value")) :refs [(tpe (field node "key"))])
        "function_type" (at node :fn-type :params (params node "parameters") :returns (result node))
        ("struct_type" "interface_type")
        (at node :shape :members (for [{:keys [name type method node]} (members node)] {:name name :type (or type (merge (at node :fn-type) (dissoc method :body)))})
            :children (for [e (:children node) :when (type? e "type_elem")] (tpe e)))
        (at node :seq :children (map tpe children))))))

(def ^:private listed ["slice_type" "array_type" "map_type" "implicit_length_array_type"])

(defn- literal
  "The value in braces, of a type that may be left out."
  [node type]
  (let [element (when type (or (field type "element") (field type "value")))
        element (if (type? element "pointer_type") (first (:children element)) element)
        value (fn [e] (let [v (if (type? e "literal_element") (first (:children e)) e)] (if (type? v "literal_value") (literal v element) (expr v))))]
    (if (or (some #{(:type type)} listed) (not-any? #(and (type? % "keyed_element") (type? (first (:children (field % "key"))) "identifier")) (:children node)))
      (at node :list :each "[]" :values (for [c (:children node)] (if (type? c "keyed_element") (value (field c "value")) (value c)))
          :others (for [c (:children node) :when (type? c "keyed_element")] (value (field c "key"))))
      (at node :object :entries (for [c (:children node)]
                                  (let [key (first (:children (field c "key")))] {:name (if key (text key) "?") :at (:from key) :value (some-> (field c "value") value)}))))))

(defn- expr [node]
  (when node
    (let [children (:children node)]
      (case (:type node)
        "identifier" (when-not (builtin (text node)) (at node :name :name (text node)))
        "nil" (at node :nothing)
        "selector_expression" (member node (expr (field node "operand")) (field node "field"))
        "index_expression" (at node :index :object (expr (field node "operand")) :args [(expr (field node "index"))])
        "slice_expression" (at node :same :value (expr (field node "operand")) :others (map expr (but node "operand")))
        "parenthesized_expression" (at node :same :value (expr (first children)))
        "unary_expression" (if (str/starts-with? (text node) "<-") (at node :index :object (expr (first children))) (at node :same :value (expr (first children))))
        "type_assertion_expression" (at node :typed :type (tpe (field node "type")) :value (expr (field node "operand")))
        "type_conversion_expression" (at node :typed :type (tpe (field node "type")) :value (expr (field node "operand")))
        "composite_literal" (let [type (field node "type")] (at node :typed :type (tpe type) :value (literal (field node "body") type)))
        "literal_value" (literal node nil)
        "call_expression"
        (let [f (field node "function") args (:children (field node "arguments")) types (map tpe (:children (field node "type_arguments")))]
          (case (when (type? f "identifier") (text f))
            ("make" "new") (at node :typed :type (tpe (first args)) :value (at node :seq :children (map expr (rest args))))
            "append" (at node :same :value (expr (first args)) :others (map expr (rest args)))
            (at node :call :fn (expr f) :args (keep expr args) :refs types)))
        "func_literal" (merge (at node :lambda) (function node))
        ("type_identifier" "qualified_type" "generic_type" "slice_type" "map_type" "pointer_type" "channel_type" "function_type" "array_type" "struct_type" "interface_type" "type_elem") (tpe node)
        (at node :seq :children (exprs node))))))

(defn- lets [node left right type]
  (let [names (:children left) values (:children right) one? (= 1 (count values)) call? (and one? (type? (first values) "call_expression"))]
    (at node :seq :children
        (concat (when (and one? (< 1 (count names))) [(expr (first values))])
                (map-indexed (fn [i n]
                               (let [value (if one? (when (or (zero? (long i)) call?) (first values)) (nth values i nil))]
                                 (at n :let :to (:to node) :bind (when (type? n "identifier") [[(text n) (if (and call? (< 1 (count names))) (str "#" i) "") nil]])
                                     :type type :nothing? true :silent? (and one? (< 1 (count names))) :value (some-> value expr))))
                             names)))))

(defn- statement [node]
  (let [children (:children node)]
    (case (:type node)
      "block" (block node (statements node))
      "short_var_declaration" (lets node (field node "left") (field node "right") nil)
      ("var_declaration" "const_declaration" "var_spec_list")
      (at node :seq :children
          (loop [specs (mapcat #(if (type? % "var_spec_list") (:children %) [%]) children) before nil found []]
            (if-let [[spec & more] (seq specs)]
              (if-not (type? spec "var_spec" "const_spec")
                (recur more before found)
                (let [type (or (some-> (field spec "type") tpe) (when-not (field spec "value") before))
                      result (lets spec {:children (fields spec "name")} (field spec "value") type)
                      own (remove #(not= :let (:op %)) (:children result))
                      result (cond-> result (= 1 (count own)) (update :children (fn [all] (map #(cond-> % (and (= :let (:op %)) (= 1 (count children))) (assoc :outer {:from (:from node) :to (:to node)})) all))))]
                  (recur more (when (type? spec "const_spec") type) (conj found result))))
              found)))
      ("if_statement" "expression_switch_statement") (block node (map statement children))
      "for_statement"
      (block node (mapcat (fn [c]
                            (case (:type c)
                              "for_clause" (map statement (:children c))
                              "range_clause"
                              (let [names (:children (field c "left")) right (expr (field c "right"))
                                    new? (re-find #":=" (subs (text c) 0 (- (long (:from (field c "right"))) (long (:from c)))))]
                                (cons right
                                      (if new?
                                        (map-indexed (fn [i n] (at n :let :to (:to c) :nothing? true :silent? true :bind (when (type? n "identifier") [[(text n) "" nil]])
                                                                   :value (when (= 1 i) right) :each? (= 1 i)))
                                                     names)
                                        (map expr names))))
                              [(statement c)]))
                          children))
      ("expression_case" "default_case" "communication_case") (block node (map statement children))
      ("statement_list" "expression_statement" "go_statement" "defer_statement" "labeled_statement" "select_statement") (at node :seq :children (keep statement children))
      "receive_statement" (if (and (field node "left") (re-find #":=" (subs (text node) 0 (- (long (:from (field node "right"))) (long (:from node))))))
                            (lets node (field node "left") {:children [(field node "right")]} nil)
                            (at node :seq :children (exprs node)))
      "type_switch_statement"
      (let [alias (some-> (field node "alias") :children first) value (expr (field node "value"))]
        (block node (concat [(some-> (field node "initializer") statement) value]
                            (for [c children :when (type? c "type_case" "default_case")]
                              (let [types (fields c "type")]
                                (block c (concat (map tpe types)
                                                 (when alias [(at c :let :param? true :nothing? true :silent? true :bind [[(text alias) "" nil]] :type (when (= 1 (count types)) (tpe (first types))) :value (when (not= 1 (count types)) value))])
                                                 (map statement (but c "type")))))))))
      "return_statement" (let [values (:children (first children))] (at node :return :value (if (< 1 (count values)) (at node :tuple* :values (map expr values)) (some-> (first values) expr))))
      ("assignment_statement") (at node :seq :children (mapcat exprs (typed node "expression_list")))
      ("type_declaration")
      (at node :seq :children
          (for [spec children :when (type? spec "type_spec" "type_alias")]
            (let [type (field spec "type") found (members type) interface? (type? type "interface_type")]
              (cond-> (at spec :class :name (text (field spec "name")) :type-params (type-params spec) :kind (case (:type type) "struct_type" :struct "interface_type" :interface :type)
                          :bases (cond interface? (for [e (:children type) :when (and (type? e "type_elem") (= 1 (count (:children e))))] (tpe e))
                                       (type? type "struct_type") (map :type (filter :embedded? found))
                                       :else [(tpe type)])
                          :extra (when interface? (for [e (:children type) :when (and (type? e "type_elem") (< 1 (count (:children e))))] (tpe e)))
                          :members (concat (for [{:keys [name type method node]} found]
                                             (if method (merge (at node :function :name name) method) (at node :field :name name :type type)))
                                           (when-not (or interface? (type? type "struct_type"))
                                             ;; `ID(x)` is an ID.
                                             [(at spec :field :silent? true :type (at spec :fn-type :returns (at spec :name :name (text (field spec "name")) :type? true)))])))
                (= 1 (count children)) (assoc :outer {:from (:from node) :to (:to node)})))))
      "function_declaration" (merge (at node :function :name (text (field node "name"))) (function node))
      "method_declaration"
      (let [receiver (first (params node "receiver")) type (field (first (:children (field node "receiver"))) "type")
            type (if (type? type "pointer_type" "parenthesized_type") (first (:children type)) type)
            generic (when (type? type "generic_type") (:children (field type "type_arguments")))]
        (at node :impl :hidden? true :type (tpe (if generic (field type "type") type))
            :type-params (for [t generic] (at t :let :param? true :type-param? true :nothing? true :bind [[(text t) "" nil]]))
            :members [(let [f (function node)] (merge (at node :function :name (text (field node "name")) :extra [(:type receiver)]) (update f :body #(cons (dissoc receiver :param?) %))))]))
      "import_declaration"
      (at node :seq :children
          (for [spec (filter #(type? % "import_spec") (tree-seq :children :children node))
                :let [path (unquoted (field spec "path")) name (some-> (field spec "name") text)
                      parts (str/split path #"/") last* (last parts) last* (if (and (re-matches #"v\d+" last*) (next parts)) (last (butlast parts)) last*) last* (str/replace last* #"\.v\d+$" "")]
                bind (if name (when-not (#{"_" "."} name) [name]) (distinct [last* (str/replace last* #"^go-|[-.]go$" "")]))]
            (at (field spec "path") :import :bind bind :target path :silent? (not= bind (or name last*)))))
      ("package_clause" "comment" "break_statement" "continue_statement" "goto_statement" "fallthrough_statement") nil
      (expr node))))

(def ^:private language
  {:shared? true :sequential? true :separate-types? true
   :ambient (fn [{:keys [module]} name _] (when-not (builtin name) (alias/member module name)))
   :items ["[]"] :each "[]"})

(defn- module-name
  "The path to import it by. Without a go.mod that is the directory, or at the
  top what the package calls itself."
  [modules path root-node]
  (let [dir (str/replace path #"/?[^/]*$" "")
        [root name] (first (sort-by (comp - count key) (filter #(let [root (key %)] (or (= "" root) (= root dir) (str/starts-with? dir (str root "/")))) modules)))]
    (cond (nil? name) (if (= "" dir) (or (some-> (first (typed root-node "package_clause")) :children first text) "main") dir) (= root dir) name :else (str name "/" (if (= "" root) dir (subs dir (inc (count root))))))))

(defn reader
  "    :modules  the module of the go.mod in each directory, {\"\" \"example.org/app\"}"
  ([] (reader nil))
  ([{:keys [modules positions?]}]
   {:name :go :version 1 :extensions #{"go"}
    :read (fn [path payload]
            (syntax/read-file :go payload #(str % "\n") ; the parser wants one at the end
                              (fn [root comments]
                                (names/forms {:text syntax/*text* :language language :positions? positions? :comments comments :module (module-name modules path root)
                                              :nodes (doall (keep statement (:children root)))}))))}))
