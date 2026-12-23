(ns lesart.java
  "Reads Java. See `lesart.names`.

  Names are those of Java with a dot everywhere, \"org.acme.Task.Kind.OPEN\".
  Overloads share theirs."
  (:require [clojure.string :as str]
            [lesart.alias :as alias]
            [lesart.names :as names]
            [lesart.syntax :as syntax :refer [at field fields member text type? typed]]))

(set! *warn-on-reflection* true)

(declare expr exprs tpe statement class-node)

(def ^:private types
  ["type_identifier" "scoped_type_identifier" "generic_type" "array_type" "annotated_type" "integral_type" "floating_point_type" "boolean_type" "void_type"])

(defn- first-type [node] (first (apply typed node types)))
(defn- upper? [^String name] (Character/isUpperCase (.charAt name 0)))

(defn- annotations [node]
  (for [m (typed node "modifiers") a (:children m)]
    (at a :seq :children (cons (some-> (field a "name") tpe)
                               (for [arg (:children (field a "arguments"))]
                                 (if (type? arg "element_value_pair") (expr (field arg "value")) (expr arg)))))))

(defn- tpe [node]
  (when node
    (let [children (:children node)]
      (case (:type node)
        ("type_identifier" "identifier") (when-not (= "var" (text node)) (at node :name :name (text node) :type? true))
        ("scoped_type_identifier" "scoped_identifier")
        (let [[scope name] (typed node "type_identifier" "scoped_type_identifier" "generic_type" "identifier" "scoped_identifier")]
          (if (re-find #"^[a-z]" (text node))
            (let [words (str/split (str/replace (text node) #"\s|<[^>]*>" "") #"\.")] (at name :ref :target (str/join "." words)))
            (member node (tpe scope) name)))
        "generic_type" (at node :generic :type (tpe (first children)) :args (map tpe (:children (first (typed node "type_arguments")))))
        "array_type" (at node :items :type (tpe (field node "element")))
        "annotated_type" (tpe (last children))
        "wildcard" (some-> (last children) tpe)
        "catch_type" (at node :union :types (map tpe children))
        (at node :seq :children (keep tpe children))))))

(defn- type-params [node]
  (for [p (:children (or (field node "type_parameters") (first (typed node "type_parameters")))) :let [name (first (typed p "type_identifier" "identifier"))] :when name]
    (at p :let :param? true :type-param? true :nothing? true :bind [[(text name) "" nil]] :type (some-> (first (:children (first (typed p "type_bound")))) tpe)
        :refs (map tpe (rest (:children (first (typed p "type_bound"))))))))

(defn- dimensions [node type] (if (and type (field node "dimensions")) {:op :items :type type} type))

(defn- params [node]
  (let [p (field node "parameters")]
    (if (type? p "identifier")
      [(at p :let :param? true :nothing? true :bind [[(text p) "" nil]])]
      (for [c (:children p) :when (type? c "formal_parameter" "spread_parameter" "identifier")]
        (case (:type c)
          "identifier" (at c :let :param? true :nothing? true :bind [[(text c) "" nil]])
          "formal_parameter" (at c :let :param? true :nothing? true :bind [[(some-> (field c "name") text) "" nil]] :type (dimensions c (tpe (field c "type"))) :refs (annotations c))
          "spread_parameter" (at c :let :param? true :nothing? true :rest? true :bind [[(some-> (first (typed c "variable_declarator")) (field "name") text) "" nil]]
                                 :type (at c :items :type (some-> (first-type c) tpe))))))))

(defn- block [node] (at node :block :children (keep statement (:children node))))

(defn- lambda-body [body]
  (cond (nil? body) nil (type? body "block") (keep statement (:children body)) :else [(at body :return :value (expr body))]))

(defn- patterns
  "What a pattern binds, as statements."
  [node]
  (case (:type node)
    ("pattern" "record_pattern_body") (mapcat patterns (:children node))
    ("type_pattern" "record_pattern_component") (let [name (last (typed node "identifier"))]
                                                  (concat [(at node :let :bind (when name [[(text name) "" nil]]) :type (some-> (first-type node) tpe))]
                                                          (mapcat patterns (typed node "record_pattern"))))
    "record_pattern" (cons (some-> (first (:children node)) tpe) (mapcat patterns (rest (:children node))))
    nil))

(defn- locals [node]
  (let [type (tpe (field node "type"))]
    (for [d (fields node "declarator")]
      (at d :let :bind [[(text (field d "name")) "" nil]] :type (dimensions d type) :value (some-> (field d "value") expr) :refs (annotations node)))))

(defn- exprs [nodes] (keep expr nodes))

(defn- type-or-expr
  "`Task.of()` or `task.of()`"
  [node]
  (expr node))

(defn- expr [node]
  (when node
    (let [children (:children node)]
      (case (:type node)
        "identifier" (at node :name :name (text node) :head? true)
        "this" (at node :this)
        "super" (at node :super)
        "null_literal" (at node :nothing)
        "parenthesized_expression" (at node :same :value (expr (first children)))
        "field_access" (let [name (field node "field")]
                         (if (type? name "this") (at node :typed :type (tpe (field node "object")))
                             (member node (type-or-expr (field node "object")) name)))
        "scoped_identifier" (member node (expr (field node "scope")) (field node "name"))
        "method_invocation" (let [object (field node "object") name (field node "name")
                                  args (exprs (:children (field node "arguments")))
                                  types (map tpe (:children (field node "type_arguments")))]
                              (at node :call :fn (if object (member node (type-or-expr object) name) (at name :name :name (text name)))
                                  :args args :refs types))
        "object_creation_expression" (let [body (first (typed node "class_body"))]
                                       (at node :new :type (tpe (field node "type")) :args (exprs (:children (field node "arguments")))
                                           :body (when body (:members (class-node node nil body)))))
        "array_creation_expression" (at node :typed :type (at node :items :type (tpe (field node "type"))) :value (at node :seq :children (exprs children)))
        ("array_initializer" "element_value_array_initializer") (at node :list :values (exprs children))
        "array_access" (at node :index :object (expr (field node "array")) :args [(expr (field node "index"))])
        "cast_expression" (at node :typed :type (tpe (field node "type")) :value (expr (field node "value")))
        "assignment_expression" (at node :same :value (expr (field node "right")) :others [(expr (field node "left"))])
        "ternary_expression" (at node :any-of :others [(expr (field node "condition"))] :values [(expr (field node "consequence")) (expr (field node "alternative"))])
        "instanceof_expression" (at node :seq :children (concat [(expr (field node "left"))]
                                                                (if-let [name (field node "name")]
                                                                  [(at node :let :bind [[(text name) "" nil]] :type (tpe (field node "right")))]
                                                                  [(some-> (field node "right") tpe)])
                                                                (some-> (field node "pattern") patterns)))
        "lambda_expression" (at node :lambda :params (params node) :body (lambda-body (field node "body")))
        "method_reference" (let [[object name] children object* (if (some #{(:type object)} (remove #{"identifier"} types)) (tpe object) (expr object))]
                             (if name (member node object* name) object*))
        "class_literal" (at node :seq :children (map tpe children))
        "switch_expression"
        (let [value (expr (field node "condition"))]
          (at node :block :children
              (cons value
                    (for [group (:children (field node "body"))]
                      (at group :block :children
                          (mapcat (fn [c]
                                    (if (type? c "switch_label")
                                      (mapcat (fn [l] (case (:type l)
                                                        "identifier" [(at l :label :name (text l) :value value)]
                                                        "lambda_expression" (concat (let [p (field l "parameters")] [(at p :label :name (text p) :value value)]) [(statement (field l "body"))])
                                                        "pattern" (patterns l)
                                                        "guard" (exprs (:children l))
                                                        [(expr l)])) (:children c))
                                      [(statement c)]))
                                  (:children group)))))))
        ("type_identifier" "generic_type" "scoped_type_identifier" "array_type") (tpe node)
        (at node :seq :children (keep statement children))))))

(defn- outer [node inner] (assoc inner :outer {:from (:from node) :to (:to node)}))

(defn- method [node name]
  (at node :function :name name :type-params (type-params node) :params (params node) :returns (dimensions node (some-> (field node "type") tpe))
      :extra (concat (annotations node) (map tpe (mapcat :children (typed node "throws")))) :body (lambda-body (field node "body"))))

(defn- class-node [node name body]
  (let [fields-of (fn [m] (let [type (tpe (field m "type")) all (fields m "declarator")]
                            (map-indexed (fn [i d] (cond-> (at d :field :name (text (field d "name")) :type (dimensions d type) :value (some-> (field d "value") expr)
                                                               :refs (when (zero? (long i)) (annotations m)))
                                                     (= 1 (count all)) (->> (outer m)))) all)))
        interface? (type? node "interface_declaration")
        abstract (when interface?
                   (filter #(and (type? % "method_declaration") (nil? (field % "body"))) (:children body)))]
    (at node :class :name name :type-params (type-params node)
        :kind (case (:type node) "interface_declaration" :interface "enum_declaration" :enum "record_declaration" :record "annotation_type_declaration" :annotation :class)
        :bases (concat (some->> (field node "superclass") :children (map tpe))
                       (mapcat #(map tpe (mapcat :children (:children %))) (concat (typed node "super_interfaces" "extends_interfaces"))))
        :extra (concat (annotations node) (mapcat #(map tpe (mapcat :children (:children %))) (typed node "permits")))
        :members
        (concat
         ;; What a lambda is, if it is one of these.
         (when (= 1 (count abstract))
           (let [m (first abstract)] [{:op :field :silent? true :type (assoc (dissoc (method m nil) :body) :op :fn-type)}]))
         (when (type? node "record_declaration")
           (for [p (params node)] (assoc (dissoc p :bind) :op :field :name (ffirst (:bind p)))))
         (mapcat (fn walk [m]
                   (case (:type m)
                     ("field_declaration" "constant_declaration") (fields-of m)
                     "method_declaration" [(method m (text (field m "name")))]
                     "constructor_declaration" [(assoc (method m (text (field m "name"))) :constructor? true)]
                     "compact_constructor_declaration" [(assoc (method m (text (field m "name"))) :params (params node) :constructor? true)]
                     "annotation_type_element_declaration" [(method m (text (field m "name")))]
                     "enum_constant" [(at m :field :name (text (field m "name")) :type {:op :name :name name :from (:from m)}
                                          :value (at m :new :args (exprs (:children (field m "arguments"))) :type {:op :name :name name}
                                                     :body (when-let [b (field m "body")] (:members (class-node m nil b)))))]
                     "enum_body_declarations" (mapcat walk (:children m))
                     "static_initializer" [(at m :block :children (keep statement (:children m)))]
                     "block" [(block m)]
                     (keep statement [m])))
                 (:children body))))))

(defn- statement [node]
  (when node
    (let [children (:children node)]
      (case (:type node)
        ("class_declaration" "interface_declaration" "enum_declaration" "record_declaration" "annotation_type_declaration")
        (class-node node (text (field node "name")) (field node "body"))
        "local_variable_declaration" (at node :seq :children (locals node))
        ("block" "constructor_body") (block node)
        "enhanced_for_statement" (at node :block :children [(at node :let :to (:from (field node "body")) :bind [[(text (field node "name")) "" nil]] :type (tpe (field node "type"))
                                                                :value (expr (field node "value")) :each? (nil? (tpe (field node "type"))))
                                                            (statement (field node "body"))])
        ("for_statement" "try_with_resources_statement") (at node :block :children (keep statement children))
        "resource" (if-let [name (field node "name")]
                     (at node :let :bind [[(text name) "" nil]] :type (tpe (field node "type")) :value (expr (field node "value")))
                     (at node :seq :children (exprs children)))
        "catch_clause" (let [p (first (typed node "catch_formal_parameter"))]
                         (at node :block :children [(at p :let :nothing? true :bind [[(text (field p "name")) "" nil]] :type (some-> (first (typed p "catch_type")) tpe))
                                                    (statement (field node "body"))]))
        "return_statement" (at node :return :value (expr (first children)))
        ("labeled_statement") (at node :seq :children (keep statement (rest children)))
        ("break_statement" "continue_statement") nil
        "package_declaration" nil
        "import_declaration"
        (let [name (text (first children)) star? (seq (typed node "asterisk")) static? (re-find #"^import\s+static\b" (text node))]
          (if star?
            (at node :star :target name :binds? (boolean static?))
            (at (or (field (first children) "name") node) :import :bind (last (str/split name #"\.")) :target name)))
        (expr node)))))

(def ^:private lang
  (into #{} (str/split "Object String Integer Long Double Float Boolean Byte Short Character Number Math StrictMath System Thread Runnable Iterable Comparable CharSequence StringBuilder StringBuffer Class ClassLoader Enum Record Void Override Deprecated SuppressWarnings SafeVarargs FunctionalInterface AutoCloseable Cloneable Appendable Readable Process ProcessBuilder Runtime ThreadLocal ThreadGroup StackTraceElement Throwable Exception Error RuntimeException IllegalArgumentException IllegalStateException NullPointerException IndexOutOfBoundsException ArrayIndexOutOfBoundsException StringIndexOutOfBoundsException ClassCastException ClassNotFoundException CloneNotSupportedException InterruptedException NumberFormatException UnsupportedOperationException ArithmeticException NegativeArraySizeException ArrayStoreException SecurityException ReflectiveOperationException NoSuchMethodException NoSuchFieldException InstantiationException IllegalAccessException AssertionError OutOfMemoryError StackOverflowError LinkageError NoClassDefFoundError ExceptionInInitializerError IncompatibleClassChangeError AbstractMethodError IllegalAccessError InstantiationError NoSuchFieldError NoSuchMethodError UnsatisfiedLinkError VerifyError VirtualMachineError InternalError Module Package StackWalker IllegalMonitorStateException IllegalThreadStateException EnumConstantNotPresentException TypeNotPresentException InheritableThreadLocal" #" ")))

(def ^:private of-packages
  "What `import java.util.*` brings in, of what is known here."
  (let [names (fn [package names] (zipmap (str/split names #" ") (repeat package)))]
    (merge (names "java.util" "Collection List Set SortedSet NavigableSet Iterator ListIterator Queue Deque ArrayList LinkedList HashSet LinkedHashSet TreeSet ArrayDeque PriorityQueue Vector Stack Optional EnumSet Map HashMap LinkedHashMap TreeMap SortedMap NavigableMap WeakHashMap IdentityHashMap EnumMap Comparator Arrays Collections Objects")
           (names "java.util.function" "Supplier Function UnaryOperator Consumer Predicate BiConsumer BiPredicate BiFunction BinaryOperator ToIntFunction ToLongFunction ToDoubleFunction")
           (names "java.util.stream" "Stream Collectors IntStream")
           (names "java.util.concurrent" "Callable CompletableFuture Future ConcurrentMap ConcurrentHashMap CopyOnWriteArrayList ConcurrentLinkedQueue BlockingQueue"))))

(defn- packages-of [root]
  (into #{} (comp (filter #(and (type? % "import_declaration") (seq (typed % "asterisk")))) (map #(text (first (:children %))))) (:children root)))

(def ^:private language
  (let [one (fn [names kind] (zipmap (str/split names #" ") (repeat kind)))]
    {:implicit-this? true :shared? true :separate-types? true
     :ambient (fn [{:keys [module packages]} name _]
                (when (and (upper? name) (not (lang name)))
                  (alias/member (or (some-> (of-packages name) packages) module) name)))
     :external? #(re-find #"^(java|javax|jdk|sun)\." %)
     :items ["[*]" "[]"]
     :containers (merge (one "Collection List Set SortedSet NavigableSet Iterable Iterator ListIterator Queue Deque Stream ArrayList LinkedList HashSet LinkedHashSet TreeSet ArrayDeque PriorityQueue Vector Stack Spliterator Optional EnumSet CopyOnWriteArrayList ConcurrentLinkedQueue BlockingQueue"
                             [:slots [["[*]" 0] [".get()" 0]]])
                        (one "Supplier Callable Provider" [:slots [["()" 0] [".get()" 0] [".call()" 0]]])
                        (one "Reference WeakReference SoftReference AtomicReference ThreadLocal CompletableFuture Future" [:slots [[".get()" 0]]])
                        (one "Class" [:slots [[".newInstance()" 0] [".cast()" 0]]])
                        (one "Function" [:slots [["(0)" 0] ["()" 1] [".apply()" 1]]])
                        (one "UnaryOperator" [:slots [["(0)" 0] ["()" 0] [".apply()" 0]]])
                        (one "Consumer Predicate ToIntFunction ToLongFunction ToDoubleFunction" [:slots [["(0)" 0]]])
                        (one "BiConsumer BiPredicate" [:slots [["(0)" 0] ["(1)" 1]]])
                        (one "BiFunction" [:slots [["(0)" 0] ["(1)" 1] ["()" 2] [".apply()" 2]]])
                        (one "Comparator BinaryOperator" [:slots [["(0)" 0] ["(1)" 0]]])
                        (one "Map HashMap LinkedHashMap TreeMap SortedMap NavigableMap ConcurrentMap ConcurrentHashMap WeakHashMap IdentityHashMap EnumMap"
                             [:slots [[".get()" 1] [".values()[*]" 1] [".entrySet()[*].getValue()" 1] [".entrySet()[*].getKey()" 0] [".keySet()[*]" 0]]])
                        (one "Entry" [:slots [[".getKey()" 0] [".getValue()" 1]]]))
     :identity #{"stream" "iterator" "listIterator" "sorted" "limit" "skip" "distinct" "subList" "parallelStream" "toList" "collect" "reversed" "clone" "requireNonNull"}
     :elements #{"next" "previous" "remove" "poll" "peek" "pop" "element" "first" "last" "getFirst" "getLast" "removeFirst" "removeLast" "peekFirst" "peekLast" "pollFirst" "pollLast" "orElse" "orElseThrow" "orElseGet" "elementAt" "nextElement"}
     :aliased {"getOrDefault" ".get()" "computeIfAbsent" ".get()" "putIfAbsent" ".get()"}
     :functions {"Objects.requireNonNull" ["" [""]] "Arrays.asList" ["" ["[*]"]] "List.of" ["" ["[*]"]] "Set.of" ["" ["[*]"]] "Arrays.stream" ["[*]" ["[*]"]] "Optional.of" ["" ["[*]"]] "Optional.ofNullable" ["" ["[*]"]] "Stream.of" ["" ["[*]"]]
                 "Collections.unmodifiableList" ["" [""]] "Collections.unmodifiableMap" ["" [""]] "Collections.singletonList" ["" ["[*]"]]}
     :callbacks (merge (zipmap ["forEach" "anyMatch" "allMatch" "noneMatch" "ifPresent" "removeIf" "mapToInt" "mapToLong" "mapToObj"] (repeat {:params ["[*]"]}))
                       {"map" {:params ["[*]"] :returns :lambdas} "flatMap" {:params ["[*]"] :returns :lambda}
                        "filter" {:params ["[*]"] :returns :same} "peek" {:params ["[*]"] :returns :same}
                        "sorted" {:params ["[*]" "[*]"] :returns :same} "sort" {:params ["[*]" "[*]"]}})}))

(defn- read-java [{:keys [positions?]} _path payload]
  (syntax/read-file :java payload nil
                    (fn [root comments]
                      (names/forms {:text syntax/*text* :language language :packages (packages-of root) :positions? positions? :comments comments
                                    :module (or (some-> (first (typed root "package_declaration")) :children last text) "")
                                    :nodes (doall (keep statement (:children root)))}))))

(defn reader
  ([] (reader nil))
  ([opts] {:name :java :version 1 :extensions #{"java"} :read (fn [path payload] (read-java opts path payload))}))
