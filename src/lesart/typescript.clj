(ns lesart.typescript
  "Reads TypeScript and JavaScript, see `lesart.names`.

  Names are the path of the module and what it exports, \"src/app/model.Task.run\"."
  (:require [clojure.string :as str]
            [lesart.names :as names]
            [lesart.syntax :as syntax :refer [at between but field fields member text type? typed]]))

(set! *warn-on-reflection* true)

(declare expr exprs tpe statement function-parts)

(defn- unquoted [node] (when node (str/replace (text node) #"^['\"`]|['\"`]$" "")))
(defn- key-name [node] (case (:type node) ("property_identifier" "private_property_identifier" "identifier" "shorthand_property_identifier") (text node)
                             ("string" "number") (unquoted node) nil))

(defn- normal [path]
  (reduce (fn [parts part] (case part ("" ".") parts ".." (if (seq parts) (pop parts) parts) (conj parts part))) [] (str/split path #"/")))

(defn- module-name [path]
  (let [name (str/replace path #"(\.d)?\.[cm]?[jt]sx?$" "")]
    (if (= name "index") name (str/replace name #"/index$" ""))))

(def ^:dynamic ^:private *source* nil)

(defn- resolved
  "The name of the module that an import names."
  [source]
  (let [{:keys [path paths]} *source*]
    (cond
      (str/starts-with? source ".") (module-name (str/join "/" (normal (str (str/replace path #"[^/]*$" "") source))))
      :else (or (some (fn [[prefix target within]]
                        (cond (and within (not= "" within) (not (str/starts-with? path (str within "/")))) nil
                              (= source prefix) target
                              (and (str/ends-with? prefix "/") (str/starts-with? source prefix)) (module-name (str/join "/" (normal (str target (subs source (count prefix))))))))
                      paths)
                source))))

(defn- patterns
  "`[name place position]` of a pattern."
  ([node] (patterns node "" nil))
  ([node place at]
   (case (:type node)
     ("identifier" "shorthand_property_identifier_pattern")
     [[(text node) (cond-> place (type? node "shorthand_property_identifier_pattern") (str "." (text node))) (or at (:from node))]]
     "object_pattern" (mapcat #(patterns % place nil) (:children node))
     "pair_pattern" (when-let [key (key-name (field node "key"))] (patterns (field node "value") (str place "." key) (:from (field node "key"))))
     ("object_assignment_pattern" "assignment_pattern") (patterns (field node "left") place at)
     "array_pattern" (mapcat (fn [i child] (patterns child (str place "#" i) nil)) (range) (:children node))
     "rest_pattern" (mapcat #(patterns % (str place (when (re-find #"[#]\d+$" place) "rest")) nil) (:children node))
     nil)))

(defn- defaults [node]
  (when node
    (mapcat (fn [n] (case (:type n)
                      ("object_assignment_pattern" "assignment_pattern") [(expr (field n "right"))]
                      "computed_property_name" [(expr n)]
                      nil))
            (tree-seq #(str/includes? (:type %) "pattern") :children node))))

(defn- type-params [node]
  (for [param (some-> (field node "type_parameters") :children) :let [name (field param "name")] :when name]
    (at param :let :param? true :bind [[(text name) "" (:from name)]] :nothing? true
        :type (some-> (or (first (:children (field param "constraint"))) (first (:children (field param "value")))) tpe)
        :refs (when (field param "constraint") [(some-> (first (:children (field param "value"))) tpe)]))))

(defn- params [node]
  (cond
    (field node "parameter") (let [p (field node "parameter")] [(at p :let :param? true :nothing? true :bind (patterns p))])
    :else (for [param (:children (field node "parameters")) :when (type? param "required_parameter" "optional_parameter")
                :let [pattern (field param "pattern") rest? (type? pattern "rest_pattern")]]
            (at param :let :param? true :bind (if (type? pattern "this") [["this" "" (:from pattern)]] (patterns pattern))
                :type (some-> (field param "type") tpe) :value (some-> (field param "value") expr)
                :nothing? true :refs (defaults pattern) :rest? rest? :this? (type? pattern "this")))))

(defn- body [node]
  (let [body (field node "body")]
    (cond (nil? body) nil
          (type? body "statement_block") (keep statement (:children body))
          :else [(at body :return :value (expr body))])))

(defn- function-parts [node]
  {:type-params (type-params node) :params (params node) :returns (some-> (field node "return_type") tpe) :body (body node)})

(defn- tpe [node]
  (let [children (:children node)]
    (case (:type node)
      ("type_annotation" "parenthesized_type" "readonly_type" "optional_type" "rest_type" "constraint" "default_type"
                         "type_predicate_annotation" "asserts_annotation" "asserts") (some-> (first children) tpe)
      "type_predicate" (at node :seq :children [(some-> (field node "type") tpe)])
      ("type_identifier" "identifier") (at node :name :name (text node) :type? true)
      ("nested_type_identifier" "nested_identifier" "member_expression")
      (member node (tpe (or (field node "module") (field node "object"))) (or (field node "name") (field node "property")))
      "generic_type" (at node :generic :type (tpe (field node "name")) :args (map tpe (:children (field node "type_arguments"))))
      "array_type" (at node :items :type (tpe (first children)))
      ("union_type") (let [flat (fn flat [n] (if (type? n "union_type") (mapcat flat (:children n)) [n]))]
                       (at node :union :types (map tpe (flat node))))
      "intersection_type" (at node :all :types (map tpe children))
      "tuple_type" (at node :tuple :types (map #(if (type? % "required_parameter" "optional_parameter") (tpe (field % "type")) (tpe %)) children))
      ("type_parameter" "mapped_type_clause") (at node :seq :children (map tpe (but node "name")))
      "computed_property_name" (expr node)
      ("function_type" "constructor_type") (at node :fn-type :type-params (type-params node) :params (params node) :returns (some-> (or (field node "return_type") (field node "type")) tpe))
      ("object_type" "interface_body")
      (at node :shape :members (for [m children :when (type? m "property_signature" "method_signature" "call_signature" "construct_signature")
                                     :let [call? (type? m "call_signature" "construct_signature") name (if call? nil (or (key-name (field m "name")) "?"))]]
                                 {:name name :type (if (or call? (type? m "method_signature")) (at m :fn-type :method? (type? m "method_signature") :type-params (type-params m) :params (params m) :returns (some-> (or (field m "return_type") (field m "type")) tpe))
                                                       (some-> (field m "type") tpe))})
          :children (concat (for [m children :when (type? m "index_signature")] (at m :seq :children (map tpe (:children m))))
                            (for [m children :let [name (field m "name")] :when (type? name "computed_property_name")] (expr name))))
      "type_query" (at node :typeof :value (expr (first children)))
      "lookup_type" (let [[object key] children literal (first (:children key))]
                      (if (and (type? key "literal_type") (type? literal "string"))
                        (at node :member :object (tpe object) :name (unquoted literal) :at (inc (long (:from literal))))
                        (at node :seq :children (map tpe children))))
      (at node :seq :children (keep #(when (:type %) (tpe %)) children)))))

(defn- exprs [nodes] (keep expr nodes))

(defn- class-node [node]
  (let [heritage (first (typed node "class_heritage"))
        extends (first (typed heritage "extends_clause"))
        implements (first (typed heritage "implements_clause"))
        members (:children (field node "body"))
        plain-heritage (when (and heritage (nil? extends) (nil? implements)) (first (:children heritage)))]
    (at node :class :name (some-> (field node "name") text) :type-params (type-params node)
        :bases (concat (for [value (concat (some-> extends (fields "value")) (when plain-heritage [plain-heritage]))] (if (type? value "identifier" "member_expression") (tpe value) (expr value)))
                       (when-not extends (map tpe (:children implements))))
        :extra (concat (when extends (concat (map tpe (:children implements)) (map tpe (mapcat :children (fields extends "type_arguments")))))
                       (mapcat #(exprs (:children %)) (typed node "decorator")))
        :members
        (concat
         (for [m members :when (type? m "method_definition") :when (= "constructor" (text (field m "name")))
               p (:children (field m "parameters"))
               :when (and (type? (field p "pattern") "identifier") (re-find #"^\s*(@\S+\s+)*(override\s+)?(public|private|protected|readonly)\b" (text p)))]
           (at p :field :name (text (field p "pattern")) :type (some-> (field p "type") tpe)))
         (for [m members
               :let [name (some-> (field m "name") key-name)]
               node [(case (:type m)
                       "method_definition"
                       (if name
                         (merge (at m :function :name name :property? (boolean (re-find #"^(\S+\s+)*?[gs]et\s+[\w#'\"]" (subs (text m) 0 (- (long (:to (field m "name"))) (long (:from m)))))))
                                (function-parts m))
                         (at m :seq :children [(some-> (field m "name") expr) (merge (at m :lambda) (function-parts m))]))
                       ("method_signature" "abstract_method_signature")
                       (when name (merge (at m :function :name name) (function-parts m)))
                       "public_field_definition"
                       (let [value (field m "value")]
                         (when name (at m :field :name name :type (some-> (field m "type") tpe) :value (some-> value expr))))
                       "class_static_block" (at m :block :children (keep statement (mapcat :children (:children m))))
                       "decorator" (at m :seq :children (exprs (:children m)))
                       nil)]
               :when node]
           node)))))

(defn- expr [node]
  (when node
    (let [children (:children node)]
      (case (:type node)
        ("identifier" "shorthand_property_identifier") (at node :name :name (text node))
        "undefined" (at node :nothing)
        "null" (at node :nothing)
        "this" (at node :this)
        "super" (at node :super)
        "member_expression" (member node (expr (field node "object")) (field node "property"))
        "subscript_expression" (at node :index :object (expr (field node "object")) :args [(expr (field node "index"))])
        "call_expression" (let [arguments (field node "arguments")
                                types (map tpe (:children (field node "type_arguments")))]
                            (cond-> (at node :call :fn (expr (field node "function"))
                                        :args (if (type? arguments "arguments") (exprs (:children arguments)) [(expr arguments)]))
                              (seq types) (assoc :op :typed-call :types types)))
        "new_expression" (let [constructor (field node "constructor")]
                           (at node :new :type (let [type (if (type? constructor "identifier" "member_expression") (tpe constructor) (expr constructor))]
                                                 (if-let [args (field node "type_arguments")] (at node :generic :type type :args (map tpe (:children args))) type))
                               :args (exprs (:children (field node "arguments")))))
        ("await_expression" "non_null_expression" "parenthesized_expression") (at node :same :value (expr (first (remove #(type? % "comment") children))))
        "as_expression" (let [[value type] children]
                          (if type (if (= "const" (text type)) (expr value) (at node :typed :value (expr value) :type (tpe type))) (expr value)))
        "satisfies_expression" (at node :typed :value (expr (first children)) :type (some-> (second children) tpe))
        "ternary_expression" (at node :any-of :others [(expr (field node "condition"))] :values [(expr (field node "consequence")) (expr (field node "alternative"))])
        "binary_expression" (let [[a b] [(field node "left") (field node "right")] op (when (and a b) (str/trim (between a b)))]
                              (case op ("||" "??") (at node :any-of :values [(expr a) (expr b)])
                                    "&&" (at node :same :value (expr b) :others [(expr a)])
                                    (at node :seq :children [(expr a) (expr b)])))
        "assignment_expression" (at node :same :value (expr (field node "right"))
                                    :others [(let [left (field node "left")] (if (type? left "object_pattern" "array_pattern") (at left :seq :children (defaults left)) (expr left)))])
        "sequence_expression" (at node :same :value (expr (last children)) :others (exprs (butlast children)))
        ("arrow_function" "function_expression" "generator_function") (merge (at node :lambda) (function-parts node))
        "spread_element" (let [value (expr (first children))] (at node :same :value {:op :part :from (:from node) :to (:to node) :of value :suffix "[*]"} :others [value]))
        "array" (at node :list :values (exprs children))
        "object" (at node :object :entries (for [c children]
                                             (case (:type c)
                                               "pair" {:name (or (key-name (field c "key")) "?") :at (:from (field c "key")) :value (cond-> (expr (field c "value"))
                                                                                                                                      (type? (field c "key") "computed_property_name") (->> (conj []) (into [(expr (first (:children (field c "key"))))]) (at c :seq :children)))}
                                               "shorthand_property_identifier" {:name (text c) :value (expr c)}
                                               "method_definition" {:name (or (key-name (field c "name")) "?") :value (merge (at c :lambda) (function-parts c))}
                                               {:name "..." :value (expr c)})))
        "class" (at node :seq :children [(assoc (class-node node) :name nil)])
        ("jsx_opening_element" "jsx_self_closing_element")
        (let [name (field node "name") component? (and name (or (type? name "member_expression") (re-find #"^[A-Z_$]" (text name))))]
          ;; <Task name={x}/> calls Task with {name: x}
          (at node :call :fn (when component? (expr name))
              :args [(at node :object :entries (for [c (but node "name")]
                                                 (if (type? c "jsx_attribute")
                                                   (let [[key value] (:children c)] {:name (text key) :at (:from key) :value (some-> value expr)})
                                                   {:name "..." :value (expr c)})))]))
        "jsx_closing_element" nil
        ("type_arguments") (at node :seq :children (map tpe children))
        ("comment" "string" "number" "property_identifier" "regex") nil
        (at node :seq :children (exprs children))))))

(defn- declared [node kind]
  (at node :let :bind (patterns (field node "name")) :type (some-> (field node "type") tpe) :value (some-> (field node "value") expr)
      :refs (defaults (field node "name")) :kind kind))

(defn- shape-fields [node shape]
  (let [{:keys [members children]} (tpe shape)]
    (concat (for [{:keys [name type]} members] (if (:method? type)
                                                 (assoc (select-keys type [:from :to :type-params :params :returns]) :op :function :name name)
                                                 (at node :field :name name :type type))) children)))

(defn- outer [node inner] (when inner (assoc inner :outer {:from (:from node) :to (:to node)})))

(defn- statement [node]
  (let [children (:children node)]
    (case (:type node)
      ("function_declaration" "generator_function_declaration" "function_signature")
      (merge (at node :function :name (some-> (field node "name") text)) (function-parts node))
      ("class_declaration" "abstract_class_declaration") (assoc (class-node node) :kind :class)
      "interface_declaration"
      (at node :class :kind :interface :name (text (field node "name")) :type-params (type-params node)
          :bases (mapcat #(map tpe (:children %)) (typed node "extends_type_clause"))
          :members (shape-fields node (field node "body")))
      "type_alias_declaration"
      (let [value (field node "value")]
        ;; type Props = Base & {x: number}
        (let [types (if (type? value "intersection_type" "union_type")
                      ((fn flat [n] (if (type? n "intersection_type" "union_type" "parenthesized_type") (mapcat flat (:children n)) [n])) value) [value])
              {shapes true others false} (group-by #(type? % "object_type") types)]
          (at node :class :kind :type :name (text (field node "name")) :type-params (type-params node)
              :bases (map tpe others) :members (mapcat #(shape-fields node %) shapes))))
      "enum_declaration"
      (let [name (text (field node "name"))]
        (at node :class :kind :enum :name name
            :members (for [m (:children (field node "body")) :let [n (or (field m "name") m) n* (key-name n)] :when n*]
                       (at m :field :name n* :value (some-> (field m "value") expr)))))
      ("lexical_declaration" "variable_declaration")
      (let [all (for [d (typed node "variable_declarator")] (declared d nil))]
        (if (= 1 (count all)) (outer node (first all)) (at node :seq :children all)))
      "export_statement"
      (let [source (some-> (field node "source") unquoted resolved)
            declaration (field node "declaration") value (field node "value")
            default? (re-find #"^export\s+default\b" (text node))]
        (cond
          declaration (let [inner (statement declaration)
                            decorators (map #(at % :seq :children (exprs (:children %))) (typed node "decorator"))
                            inner (cond-> (outer node inner) (seq decorators) (update :extra concat decorators))]
                        (if default?
                          (let [name (or (:name inner) "default")]
                            (at node :seq :children [(assoc inner :name name)
                                                     (when-not (= name "default") (at node :export :name "default" :value (at node :name :name name)))]))
                          inner))
          value (if (type? value "identifier")
                  (at node :export :name "default" :value (expr value))
                  (if (type? value "class") (outer node (assoc (class-node value) :name "default"))
                      (outer node (at node :let :bind [["default" "" nil]] :value (expr value)))))
          (seq (typed node "namespace_export")) (let [n (first (:children (first (typed node "namespace_export"))))]
                                                  (at node :export :name (text n) :target source :value (at n :ref :target source)))
          (or source (seq (typed node "export_clause")))
          (at node :seq :children
              (if-let [specs (seq (mapcat :children (typed node "export_clause")))]
                (for [spec specs :when (type? spec "export_specifier")
                      :let [name (field spec "name") alias (or (field spec "alias") name)]]
                  (at spec :export :name (text alias) :target (when source (str source "." (text name)))
                      :value (if source (at name :ref :target (str source "." (text name))) (at name :name :name (text name)))))
                (when source [(at node :star :target source)])))
          :else (at node :seq :children (exprs children))))
      "import_statement"
      (let [source* (field node "source") source (some-> source* unquoted resolved)]
        (at node :seq :children
            (when source
              (cons (at source* :ref :target source)
                    (for [clause (typed node "import_clause") child (:children clause)
                          item (case (:type child)
                                 "identifier" [[child nil "default"]]
                                 "namespace_import" [[(first (:children child)) nil nil]]
                                 "named_imports" (for [spec (:children child) :when (type? spec "import_specifier")]
                                                   [(or (field spec "alias") (field spec "name")) (field spec "name") (text (field spec "name"))])
                                 nil)
                          :let [[bind name target] item]]
                      (at (or name bind) :import :bind (text bind) :target (cond-> source target (str "." target))))))))
      "for_in_statement"
      (let [left (field node "left") right (field node "right") each? (and left right (re-find #"\bof\b" (between left right)))]
        (at node :block :children [(at left :let :to (:to right) :bind (patterns left) :value (when each? (expr right)) :nothing? true :each? true :refs (cons (when-not each? (expr right)) (defaults left)))
                                   (statement (field node "body"))]))
      "for_statement" (at node :block :children (keep statement children))
      "statement_block" (at node :block :children (keep statement children))
      "catch_clause" (at node :block :children [(when-let [p (field node "parameter")] (at p :let :nothing? true :bind (patterns p) :type (some-> (field node "type") tpe)))
                                                (statement (field node "body"))])
      ("internal_module" "module")
      (let [name (field node "name")]
        (if (type? name "string") (at node :block :children (keep statement (:children (field node "body"))))
            (at node :class :kind :namespace :name (text name)
                :members (keep statement (:children (field node "body"))))))
      "ambient_declaration" (when-let [inner (some statement children)] (outer node inner))
      "return_statement" (at node :return :value (expr (first (remove #(type? % "comment") children))))
      "comment" nil
      ("expression_statement") (if (type? (first children) "internal_module") (outer node (statement (first children))) (at node :seq :children (exprs children)))
      ("if_statement" "else_clause" "while_statement" "do_statement" "try_statement" "finally_clause" "switch_statement" "switch_body" "switch_case" "switch_default" "labeled_statement")
      (at node :seq :children (keep statement children))
      (expr node))))

(def ^:private language
  {:containers (merge (zipmap ["Promise" "PromiseLike" "Awaited" "Readonly" "Partial" "Required" "NonNullable" "Pick" "Omit" "DeepReadonly" "Exclude" "Extract"] (repeat [:same 0]))
                      (zipmap ["Array" "ReadonlyArray" "Set" "ReadonlySet" "Iterable" "AsyncIterable" "Iterator" "AsyncIterator" "Generator" "AsyncGenerator" "IterableIterator" "AsyncIterableIterator"] (repeat [:items 0]))
                      (zipmap ["Map" "ReadonlyMap" "WeakMap" "Record"] (repeat [:lookups 1]))
                      ;; React
                      (zipmap ["FC" "FunctionComponent" "ComponentType"] (repeat [:param 0]))
                      (zipmap ["RefObject" "MutableRefObject" "Ref"] (repeat [:lookups* 0 [".current" ".value"]]))
                      {"PropsWithChildren" [:same 0]})
   :items ["[*]" "[]"]
   :lookups ["[]" ".get()" "[*]#1" ".values()[*]"]
   :identity #{"filter" "slice" "reverse" "sort" "concat" "toSorted" "toReversed" "flat"}
   :callbacks (merge (zipmap ["some" "every" "findIndex"] (repeat {:params ["[*]"]}))
                     {"forEach" {:params [["[]" "[*]"]]} "map" {:params ["[*]"] :returns :lambdas} "flatMap" {:params ["[*]"] :returns :lambda}
                      "filter" {:params ["[*]"] :returns :same} "find" {:params ["[*]"] :returns :item} "findLast" {:params ["[*]"] :returns :item}
                      "sort" {:params ["[*]" "[*]"] :returns :same} "toSorted" {:params ["[*]" "[*]"] :returns :same}
                      "then" {:params [""] :returns :lambda}})
   :generic-calls {"useRef" [".current"] "useState" ["#0"] "ref" [".value"] "shallowRef" [".value"] "computed" [".value"] "useMemo" [""] "useContext" [""]}
   :functions {"Object.values" ["[]" ["[*]" "[]"]] "Object.entries" ["[]" ["[*]#1"]] "Array.from" ["[*]" ["[*]" "[]"]]}
   :external? #(str/starts-with? % "node:")})

(defn- repaired
  "The text with what the parser does not know written otherwise, at the same
  positions: call signatures without semicolons and `export type * from`."
  [text]
  (-> text
      (str/replace #"(//[^\n]*|/\*[\s\S]*?\*/)|((?:[\w\]})'\"]|(?<!=)>)[ \t]*\r?)\n(?=(?:\s+|//[^\n]*|/\*[\s\S]*?\*/)*+(?:<\s*[A-Za-z]|\())"
                   (fn [[_ comment before]] (or comment (str before ";"))))
      (str/replace #"\bexport type \*" "export      *")))

(defn- read-typescript [{:keys [paths positions?]} path payload]
  (binding [*source* {:path path :paths paths}]
    (syntax/read-file (if (re-find #"\.([jt]sx|[cm]?js)$" path) :tsx :typescript) payload repaired
                      (fn [root comments]
                        (names/forms {:text syntax/*text* :module (module-name path) :language language :positions? positions?
                                      :nodes (doall (keep statement (:children root))) :comments comments})))))

(defn reader
  "    :paths  what the names of packages and prefixes stand for, an ordered map or pairs:
            [[\"@/\" \"src/\"] [\"@app/core\" \"packages/core/src\"]]
            A third part is the directory whose files these are for."
  ([] (reader nil))
  ([opts]
   {:name :typescript :version 1 :extensions #{"ts" "tsx" "mts" "cts" "js" "jsx" "mjs" "cjs"}
    :read (fn [path payload] (read-typescript opts path payload))}))
