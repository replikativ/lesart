(ns lesart.names
  "What the names in a program refer to, for readers of several languages.

  A reader translates the syntax of its language to the nodes below,
  and `forms` finds scopes, what values are, and what others need to know. A node
  has an `:op`, and `:from` and `:to` in the text. Children may be nil.

  Expressions, of which those marked * are also types
    :name*    :name
    :this :super
    :member*  :object :name, with :at, the position of the name
    :call     :fn :args
    :label    :name :value, one of what the type of the value has
    :new      :type :args, :body members of a class without a name
    :index    :object :args
    :same     :value, is what its value is: `await x`; :others next to it
    :typed    :type, :value, and :fields that are set, [{:name :at}]
    :any-of   :values, is the first of these that is known
    :list     :values, holds what these are
    :object   :entries [{:name :value :at}]
    :lambda   :params :body
    :ref      :target, a name for all files
    :seq      :children, anything else

  Types
    :generic  :type :args
    :items    :type of what it holds
    :union    :types
    :all      :types, each of them
    :tuple    :types
    :fn-type  :params :returns
    :shape    :members [{:name :type}], without a name what one can call

  Values have a type by a suffix: {\"\" \"app.Task\"} is a Task,
  {\"()\" \"app.Task\"} returns one when called and {\"(0)\" \"app.Task\"} is called
  with one.

  Statements
    :let      :bind [[name place position]] :value :type, :each? of its value,
              :refs, other expressions in the pattern
    :return   :value
    :block    :children, a scope
    :function :name :type-params :params :returns :body, :kind, :property?
    :class    :name :type-params :bases :members :kind
    :field    :name :type :value, in a class
    :impl     :type :bases :members, of a class that is elsewhere
    :import   :bind :target :at
    :star     :target, with :binds? if the file sees these names as well
    :export   :name, :target or :value, what others know something by"
  (:require [clojure.string :as str]
            [lesart.alias :as alias]))

(set! *warn-on-reflection* true)

(defn- kids [node]
  (remove nil?
          (mapcat (fn [key] (let [value (get node key)]
                              (cond (nil? value) nil (map? value) [value]
                                    (= key :entries) (map :value value)
                                    (= key :members) (map #(if (:op %) % (:type %)) value)
                                    :else value)))
                  [:type-params :bases :object :fn :type :value :values :others :entries :children :args :refs :params :types :returns :members :body])))

;; ---------------------------------------------------------------------------
;; What values are, see `lesart.python`

(defn- named
  "The names in a type, which has a set of them where it is one of several."
  [type]
  (let [found (get type "")] (cond (nil? found) nil (string? found) [found] :else found)))

(defn- one-of [names]
  (let [names (into #{} (comp (mapcat #(if (string? %) [%] %)) (take 12)) names)]
    (if (next names) names (first names))))

(defn- part [type suffix]
  (not-empty
   (merge (when-let [names (seq (named type))] {"" (one-of (map #(str % suffix) names))})
          (into {} (for [[key name] type :when (and (not= "" key) (str/starts-with? key suffix))]
                     [(subs key (count suffix)) name])))))

(defn- within [suffixes type]
  (not-empty (into {} (for [suffix suffixes [key name] type] [(str suffix key) name]))))

(defn- either [types]
  (when-let [types (seq (distinct (remove nil? types)))]
    (if (next types) (apply merge-with #(one-of [%1 %2]) types) (first types))))

;; ---------------------------------------------------------------------------
;; Scopes

(defn- bindings [nodes]
  (update-vals
   (reduce (fn [names [name binding]] (update names name (fnil conj []) binding)) {}
           (mapcat (fn walk [{:keys [op name from to] :as node}]
                     (case op
                       :let (concat (for [[name place] (:bind node)]
                                      [name (assoc node :kind :variable :place place :at (if (or (:param? node) (:hoisted? node)) -1 to))])
                                    (mapcat walk (kids node)))
                       (:function :class) (when (and name (not (:constructor? node))) [[name {:kind op :node node :at from}]])
                       :field (when name [[name (assoc node :kind :variable :place (:place node "") :at from)]])
                       :import (when (:bind node) [[(:bind node) {:kind :import :target (:target node) :at from}]])
                       (:block :lambda :impl :new) nil
                       (mapcat walk (kids node))))
                   nodes))
   (fn [bindings] (vec (sort-by :at bindings)))))

(defn- stars-of
  "What `use x::*` in a block names."
  [nodes]
  (seq (mapcat (fn walk [{:keys [op] :as node}] (case op :star (when (:binds? node) [(:target node)]) :seq (mapcat walk (:children node)) nil)) nodes)))

(defn- scope [kind nodes & more] (merge {:kind kind :names (bindings nodes) :stars (when (not= :module kind) (stars-of nodes))} (apply hash-map more)))
(defn- with-params [scopes {:keys [type-params]}]
  (if (seq type-params) (cons (scope :block type-params) scopes) scopes))

(declare type-of annotated references)

(defn- lookup
  "What `name` is, see `lesart.python`."
  [{:keys [language star?] :as file} scopes name {:keys [callable? type? at] :as how}]
  (let [{:keys [implicit-this? ambient separate-types? sequential?]} language]
    (loop [[{:keys [kind names] :as scope} & outer :as scopes] scopes inherited nil star nil]
      (if-not scope
        (or (when (and inherited (not (Character/isUpperCase (.charAt ^String name 0)))) {:target (str inherited "." name)})
            (when (and star (not (contains? (:known language) name)) (Character/isUpperCase (.charAt ^String name 0))) {:target (str star "." name)})
            (when-let [target (when ambient (ambient file name how))] {:target target})
            (when (and star? (not (contains? (:known language) name))) {:target (alias/member (:module file) name) :kind :star}))
        (let [bound (when (or (not= :class kind) implicit-this? (:visible? scope)) (get names name))
              bound (if callable? (seq (remove #(and (= :variable (:kind %)) (= :block kind)) bound)) bound)
              bound (if (and sequential? at (= :block kind))
                      (seq (remove #(and (= :variable (:kind %)) (< (long at) (long (:at %)))) bound)) bound)
              bound (if (and type? separate-types?) (seq (filter #(or (:type-param? %) (#{:class :import} (:kind %))) bound)) bound)
              {:keys [target] :as binding} (first bound)
              inherited (or inherited (when (and implicit-this? (seq (:bases scope))) (or (:name scope) (first (:bases scope)))))]
          (cond
            (nil? binding) (recur outer inherited (or star (first (:stars scope))))
            target binding
            (:name scope) {:kind (:kind binding) :target (alias/member (:name scope) name)}
            :else {:local? true :bindings (vec bound) :scopes scopes}))))))

(defn- untold? [{:keys [value type given nothing?]}] (and (nil? type) (nil? given) (or (and nothing? (nil? value)) (= :nothing (:op value)))))

(defn- returned [file scopes {:keys [returns body params] :as node}]
  (if returns
    (annotated file (with-params scopes node) returns)
    (let [scopes (cons (scope :block (concat params body)) (with-params scopes node))
          values (atom [])]
      ((fn walk [scopes nodes]
         (doseq [{:keys [op] :as node} nodes]
           (case op
             :return (when (:value node) (swap! values conj [scopes (:value node)]))
             (:function :lambda :class :new) nil
             :block (walk (cons (scope :block (:children node)) scopes) (:children node))
             (walk scopes (kids node)))))
       scopes body)
      (or (:returned node)
          (let [types (map (fn [[scopes value]] (type-of file scopes value)) (remove #(= :nothing (:op (second %))) @values))]
            (when (every? some? types) (either types)))))))

(declare binding-type)

(defn- param-types
  "What a function is called with, by the suffixes \"(0)\", \"(1)\" ..."
  [file scopes params]
  (into {} (mapcat (fn [i {:keys [rest?] :as param}]
                     (when (:type param)
                       (let [type (binding-type file scopes (assoc param :place ""))]
                         (if rest?
                           (mapcat #(within [(str "(" % ")")] (part type (:each (:language file) "[*]"))) (range i (+ (long i) 3)))
                           (within [(str "(" i ")")] type)))))
                   (range) (remove :this? params))))

(defn- expect
  "A node with what its surroundings say that it is."
  [{:keys [op] :as node} type]
  (if (or (nil? node) (empty? type)) node
      (case op
        :lambda (-> node
                    (update :params #(map-indexed (fn [i param] (let [given (part type (str "(" i ")"))] (if (and given (nil? (:type param))) (assoc param :given given) param))) %))
                    (cond-> (nil? (:returns node)) (assoc :returned (part type "()"))))
        :object (update node :entries (fn [entries] (map (fn [{:keys [name] :as entry}]
                                                           (let [name (str "." name)]
                                                             (-> entry (update :value expect (part type name)) (assoc :known (named (part type name)))))) entries)))
        :list (update node :values (fn [values] (map-indexed (fn [i value] (expect value (or (part type (:each node "[*]")) (part type (str "#" i))))) values)))
        :any-of (update node :values (fn [values] (map #(expect % type) values)))
        :same (update node :value expect type)
        node)))

(defn- function-type [file scopes node]
  (merge (within ["()"] (returned file scopes node)) (param-types file (with-params scopes node) (:params node))))

(defn- binding-type [file scopes {:keys [kind value type each? place given node]}]
  (let [found (cond given given
                    (= :function kind) (function-type file scopes node)
                    type (annotated file scopes type)
                    value (type-of file scopes value))
        found (if each? (part found (:each (:language file) "[*]")) found)]
    (if (or (nil? place) (= "" place)) found (part found place))))

(defn- local-type [file {:keys [bindings scopes]} at]
  (let [at (long at)
        file (update file :depth (fnil inc 0))
        before (loop [low 0 high (count bindings)]
                 (if (= low high) low
                     (let [middle (quot (+ low high) 2)]
                       (if (<= (long (:at (nth bindings middle) 0)) at) (recur (inc middle) high) (recur low middle)))))
        binding (or (some #(when-not (untold? %) %) (rseq (subvec bindings 0 before)))
                    (some #(when-not (untold? %) %) bindings))]
    (when binding (binding-type file scopes binding))))

(defn- this-type [scopes]
  (some (fn [{:keys [kind name base]}] (when (= :class kind) (if name {"" name} base))) scopes))

(defn- annotated
  "What a type says that a value is."
  [{:keys [depth language] :as file} scopes {:keys [op] :as node}]
  (when (< (long (or depth 0)) 10)
    (let [of #(when % (annotated file scopes %))]
      (case op
        :name (let [{:keys [target local?] :as found} (lookup file scopes (:name node) {:type? true :head? (:head? node) :at (:from node)})]
                (cond target {"" target} local? (local-type file found (:from node))))
        :this (this-type scopes)
        :member (part (of (:object node)) (str "." (:name node)))
        :ref {"" (:target node)}
        :generic (let [head (:type node) name (or (:name head) "")
                       [kind n suffixes] (get (:containers language) name)]
                   (case kind
                     :same (or (of (nth (:args node) (or n 0) nil)) (when (= :type n) (of head)))
                     :items (within (:items language ["[*]" "[]"]) (of (nth (:args node) (or n 0) nil)))
                     :lookups (within (:lookups language ["[]" ".get()"]) (of (nth (:args node) (or n 1) nil)))
                     :param (merge (of head) (within ["(0)"] (of (nth (:args node) n nil))))
                     :result (merge (of (nth (:args node) 0 nil)) (within ["#err"] (of (nth (:args node) 1 nil))))
                     :slots (apply merge (of head) (for [[suffix n] n] (within [suffix] (of (nth (:args node) n nil)))))
                     :lookups* (merge (of head) (within suffixes (of (nth (:args node) n nil))))
                     :shape (of (nth (:args node) (or n 0) nil))
                     (of head)))
        :items (within (:items language ["[*]" "[]"]) (of (:type node)))
        :map (within (:lookups language ["[]" "[*]#1"]) (of (:type node)))
        :all (reduce (fn [found type] (merge type found)) nil (map of (:types node)))
        :union (either (map of (:types node)))
        :tuple (not-empty (into {} (mapcat (fn [i type] (within [(str (:tuple language "#") i)] (of type))) (range) (:types node))))
        :fn-type (let [scopes (with-params scopes node)]
                   (merge (within ["()"] (annotated file scopes (:returns node))) (param-types file scopes (:params node))))
        :shape (not-empty (into {} (mapcat (fn [{:keys [name type]}] (when type (if name (within [(str "." name)] (of type)) (of type))))) (:members node)))
        :typeof (type-of file scopes (:value node))
        nil))))

(defn- called
  "What a call returns. That of a library is only known by what it was given, as
  a `Map<String, Task>` returns a Task."
  [{:keys [language]} type]
  (part (cond-> type
          (some (fn [name] (or ((:external? language (constantly false)) name) (str/ends-with? name ".constructor"))) (named type))
          (dissoc ""))
        "()"))

(defn- callee [{:keys [language] :as file} scopes f]
  (if (= :name (:op f))
    (let [{:keys [target local?] :as found} (lookup file scopes (:name f) {:callable? (:implicit-this? language) :head? (:head? f) :at (:from f)})]
      (cond target {"" target} local? (local-type file found (:from f))))
    (type-of file scopes f)))

(defn- given-params
  "The arguments of a call, with what the function says that they are."
  [{:keys [language] :as file} scopes {:keys [args] f :fn}]
  (let [method (when (= :member (:op f)) (get (:callbacks language) (:name f)))]
    (if-not (some (fn hint? [{:keys [op] :as arg}] (case op (:lambda :object) true (:list :any-of) (some hint? (:values arg)) :same (hint? (:value arg)) false)) args)
      args
      (let [type (if (and method (some #(= :lambda (:op %)) args))
                   (let [receiver (type-of file scopes (:object f))]
                     {:lambda (into {} (map-indexed (fn [i suffix] (within [(str "(" i ")")] (if (string? suffix) (part receiver suffix)
                                                                                                 (or (part (dissoc receiver "") (first suffix)) (either (map #(if (= "" %) receiver (part receiver %)) suffix)))))) (:params method)))})
                   (callee file scopes f))]
        (map-indexed (fn [i arg] (expect arg (or (:lambda type) (part type (str "(" i ")"))))) args)))))

(declare type-of*)

(defn- type-of
  "What the value of a node is. `:depth` counts the variables on the way there,
  which may be defined by each other."
  [{:keys [depth ^java.util.IdentityHashMap known] :as file} scopes node]
  (when (and node (< (long (or depth 0)) 10))
    (let [found (.getOrDefault known node ::none)]
      (if-not (= ::none found)
        found
        (let [found (type-of* file scopes node)]
          (when (or found (< (long (or depth 0)) 3)) (.put known node found))
          found)))))

(defn- type-of* [{:keys [language] :as file} scopes {:keys [op] :as node}]
  (let [of #(type-of file scopes %)]
    (case op
      :name (let [{:keys [target local?] :as found} (lookup file scopes (:name node) {:head? (:head? node) :at (:from node)})]
              (cond target {"" target} local? (local-type file found (:from node))))
      :this (this-type scopes)
      :ref {"" (:target node)}
      :part (part (of (:of node)) (:suffix node))
      :block (when (:value node) (type-of file (cons (scope :block (:children node)) scopes) (:value node)))
      :block* (of (first (:children node)))
      :super (some (fn [{:keys [kind bases]}] (when (= :class kind) (when (= 1 (count bases)) {"" (first bases)}))) scopes)
      :member (part (of (:object node)) (str "." (:name node)))
      :index (part (of (:object node)) "[]")
      :new (annotated file scopes (:type node))
      :typed-call (or (when-let [[suffix n] (get (:generic-calls language) (:name (:fn node)))] (within [suffix] (annotated file scopes (nth (:types node) (or n 0) nil))))
                      (of (assoc node :op :call)))
      :typed (annotated file scopes (:type node))
      :same (of (:value node))
      :any-of (some of (:values node))
      :list (within (:items language ["[*]" "[]"]) (some of (:values node)))
      :object (not-empty (into {} (mapcat (fn [{:keys [name value]}] (when value (if (= "..." name) (of value) (within [(str "." name)] (of value)))))) (:entries node)))
      :lambda (function-type file scopes node)
      :call (let [{f :fn} node
                  member? (= :member (:op f))
                  table (when member? (get (:callbacks language) (:name f)))]
              (cond
                (and member? (= :name (:op (:object f))) (get (:functions language) (str (:name (:object f)) "." (:name f))))
                (let [[from to] (get (:functions language) (str (:name (:object f)) "." (:name f)))]
                  (within to (part (of (first (:args node))) from)))
                (and member? (contains? (:identity language) (:name f)) (every? (:external? language (constantly false)) (named (of (:object f))))) (dissoc (of (:object f)) "")
                (and member? (contains? (:elements language) (:name f)) (part (dissoc (of (:object f)) "") "[*]")) (part (dissoc (of (:object f)) "") "[*]")
                (and member? (contains? (:strong language) (:name f))) (of (:object f))
                (and member? (get (:aliased language) (:name f)))
                (let [type (of (:object f)) suffix (get (:aliased language) (:name f))
                      found (either (for [suffix (if (string? suffix) [suffix] suffix)]
                                      (case suffix
                                        "" type
                                        :values (within ["[]"] (or (part (dissoc type "") ".get()") (part type "[].1")))
                                        :keys (within ["[]"] (part type "[].0"))
                                        :enumerate (within ["[].1"] (part type "[]"))
                                        (part type suffix))))]
                    ;; It may be a method of its own as well.
                  (either [found (when (get type "") (called file (part type (str "." (:name f)))))]))
                (and table (some #(= :lambda (:op %)) (:args node)))
                (let [lambda (first (filter #(= :lambda (:op %)) (given-params file scopes node)))]
                  (case (:returns table)
                    :same (of (:object f))
                    :item (part (of (:object f)) "[*]")
                    :lambda (part (of lambda) "()")
                    :both (let [type (part (of lambda) "()")] (merge type (within ["[]"] type)))
                    :lambdas (within (:items language ["[*]" "[]"]) (part (of lambda) "()"))
                    nil))
                :else
                (called file (callee file scopes f))))
      nil)))

;; ---------------------------------------------------------------------------
;; References

(defn- as-fields [{:keys [members] :as node}]
  (assoc node :members
         (mapcat (fn unfold [{:keys [op] :as inner}]
                   (case op :seq (mapcat unfold (:children inner))
                         :let (for [[name place] (:bind inner)] (assoc (dissoc inner :bind) :op :field :name name :place place))
                         [inner])) (remove nil? members))))

(defn- class-scopes
  "The scopes in a class, after its name for others, if it has one."
  [file scopes name {:keys [bases members] :as node}]
  (let [scopes (with-params scopes node)]
    (cons (assoc (scope :class members) :name name :visible? (= :namespace (:kind node))
                 :bases (vec (distinct (mapcat #(named (annotated file scopes %)) bases))))
          scopes)))

(defn- function-scopes [file scopes {:keys [params body returns returned] :as node}]
  (let [outer (with-params scopes node)]
    ;; Even if empty, this hides what the function around it returns.
    (cons (assoc (scope :block (concat params body)) :returned (or returned (when returns (annotated file outer returns)) {})) outer)))

(defn- references [file scopes {:keys [op from] :as node}]
  (let [all (fn [scopes nodes] (mapcat #(references file scopes %) (remove nil? nodes)))
        member (fn [type name at] (for [type (named type)] [(str type "." name) at]))]
    (case op
      :name (when-let [target (when-not (:silent? node) (:target (lookup file scopes (:name node) {:type? (:type? node) :head? (:head? node) :at (:from node)})))] [[target from]])
      :ref (when-not (:silent? node) [[(:target node) from]])
      :part nil
      :member (concat (all scopes [(:object node)]) (member (type-of file scopes (:object node)) (:name node) (:at node)))
      :label (or (seq (member (type-of file scopes (:value node)) (:name node) from))
                 (when-let [target (:target (lookup file scopes (:name node) nil))] [[target from]]))
      :call (let [f (:fn node)]
              (concat (all scopes (:refs node))
                      (if (= :name (:op f))
                        (when-let [target (:target (lookup file scopes (:name f) {:callable? (:implicit-this? (:language file)) :head? (:head? f) :at (:from f)}))] [[target (:from f)]])
                        (all scopes [f]))
                      (all scopes (given-params file scopes node))))
      :typed-call (concat (all scopes (:types node)) (references file scopes (assoc node :op :call)))
      :return (all scopes [(expect (:value node) (some :returned scopes))])
      :typed (concat (all scopes [(:type node)])
                     (when-let [fields (seq (:fields node))]
                       (let [type (annotated file scopes (:type node))] (mapcat #(member type (:name %) (:at %)) fields)))
                     (all scopes [(expect (:value node) (annotated file scopes (:type node)))]))
      :new (concat (all scopes (cons (:type node) (given-params file scopes (assoc node :fn (:type node)))))
                   (when-let [body (:body node)]
                     (let [base (annotated file scopes (:type node))]
                       (all (cons (assoc (scope :class body) :base base :bases (vec (named base))) scopes) body))))
      :lambda (all (function-scopes file scopes node) (concat (:type-params node) (:params node) [(:returns node)] (:body node)))
      :block (all (cons (scope :block (:children node)) scopes) (:children node))
      :function (all (function-scopes file scopes node) (concat (:type-params node) (:params node) [(:returns node)] (:extra node) (:body node)))
      :class (let [inner (class-scopes file scopes (when-let [outer (some :name (take 1 scopes))] (alias/member outer (:name node))) node)]
               (concat (all (rest inner) (concat (:type-params node) (:bases node) (:extra node))) (all inner (:members node))))
      :let (concat (all scopes (concat (when-not (:silent? node) [(:type node) (cond-> (:value node) (:type node) (expect (annotated file scopes (:type node))))]) (:refs node)))
                   ;; `{task} = props` refers to props.task
                   (when (some #(str/starts-with? (second %) ".") (:bind node))
                     (let [type (binding-type file scopes (assoc (dissoc node :bind) :place ""))]
                       (mapcat (fn [[_ place at]] (when (str/starts-with? place ".") (member type (subs place 1) at))) (:bind node)))))
      :import (when-not (:silent? node) [[(:target node) (:at node from)]])
      :field (when-not (:silent? node) (all scopes (kids node)))
      :object (mapcat (fn [{:keys [known at value]}] (concat (when at (map #(vector % at) known)) (all scopes [value]))) (:entries node))
      (all scopes (kids node)))))

;; ---------------------------------------------------------------------------
;; Forms

(defn- holding [name type]
  (for [[suffix targets] type target (named {"" targets}) :when (not= (str name suffix) target)] [(str name suffix "*") (str target "*")]))

(defn- begin
  "Where the comments and attributes right before a node begin."
  [text comments {:keys [from]}]
  (loop [from (long from)]
    (let [{at :from to :to} (some-> (.floorEntry ^java.util.TreeMap comments (int from)) .getValue)]
      (if (and to (<= (long to) from) (< (long at) from)
               (re-matches #"[ \t]*\r?\n?[ \t]*" (subs text to from))
               ;; One behind a statement is about that.
               (re-find #"(?:^|\n)[ \t]*\z" (subs text (max 0 (- (long at) 200)) at)))
        (recur (long at)) from))))

(defn- without [text from to pieces]
  (let [[from texts] (reduce (fn [[from texts] {:keys [start end]}]
                               (if (< (long start) (long from)) [from texts] [end (conj texts (subs text from start))]))
                             [from []] pieces)]
    (-> (str/join (conj texts (subs text from to)))
        (str/replace #"[ \t]+(?=\r?\n|\z)" "") (str/replace #"(?:\r?\n){2,}" "\n\n") str/trim)))

(defn- used [aliases defined open? external? name]
  (let [names (alias/resolve-name aliases defined name)
        name (if (= 1 (count names)) (first names) name)
        marks (count (re-seq #"[(\[#]" name))]
    (when-not (or (< 6 marks) (and (pos? marks) (external? name)))
      (if (defined name)
        name
        (let [holder (loop [i (dec (count name))]
                       (when (pos? i)
                         (if (and (<= 0 (.indexOf ".([#" (int (.charAt ^String name i)))) (defined (subs name 0 i))) (subs name 0 i) (recur (dec i)))))]
          (when (or (nil? holder) (open? holder)) name))))))

(defn- pieces
  "The definitions among nodes, also those in blocks that are no scope of their own."
  [nodes]
  (mapcat (fn [{:keys [op] :as node}]
            (case op (:function :class :impl :let :field) [node] :seq (pieces (:children node)) nil)) nodes))

(defn forms
  "What a reader returns for a file. `file` has the `:text`, the `:module` that its
  names are in, the `:nodes`, `:comments`, and the `:language`: a map with
    :containers  {\"Promise\" [:same 0]}, what generic types hold
    :items :lookups  suffixes by which one gets that from lists and maps
    :identity    methods that return what they are called on
    :callbacks   {\"map\" {:params [\"[*]\"] :returns :lambdas}}
    :implicit-this?  whether methods see members without `this`
    :ambient     a function of the file, a name and how it is used, that returns
                 what a name is that is not in the file
    :external?   whether calls of a name are not followed
    :shared?     whether a module has many files
    :sequential? whether variables are known only after they are declared
    :separate-types?  whether a variable and a type of the same name are two things"
  [{:keys [text module nodes comments language positions?] :as file}]
  (let [file (assoc file :known (java.util.IdentityHashMap.))
        stars (filter #(= :star (:op %)) (mapcat #(tree-seq (comp #{:seq} :op) kids %) nodes))
        file (assoc file :star? (boolean (some :binds? stars)))
        comments (java.util.TreeMap. ^java.util.Map (into {} (map (fn [{:keys [from] :as c}] [(int from) c])) comments))
        top (assoc (scope :module nodes) :name module)
        scopes (list top)
        piece (fn [node] (let [node (or (:outer node) node)] {:start (begin text comments node) :end (:to node)}))
        variable-aliases (fn [scopes name {:keys [value] :as binding}]
                           (if (and value (nil? (:type binding)) (#{:name :member} (:op value)) (= "" (:place binding "")))
                             (for [target (named (type-of file scopes value))] [name target])
                             (holding name (binding-type file scopes binding))))
        shape (fn shape [prefix {:keys [value type]}]
                (mapcat (fn members [{:keys [op] :as node}]
                          (case op
                            (:union :all) (mapcat members (:types node))
                            :same (members (:value node))
                            (:object :shape) (mapcat (fn [{:keys [name] :as entry}]
                                                       (when name (let [name (alias/member prefix name)] (cons name (shape name entry)))))
                                                     (or (:entries node) (:members node)))
                            nil))
                        [value type]))
        define
        (fn define [scopes prefix shown {:keys [op name kind] :as node}]
          (let [full (alias/member prefix name) shown* (if shown (str shown "." name) name) {:keys [start end]} (piece node)]
            (case op
              :function [{:at (:from node) :kind (or kind (if shown :method :function)) :name shown* :start start :text (subs text start end) :defines [full]
                          :aliases (if (:property? node) (holding full (returned file scopes node)) (holding full (function-type file scopes node)))
                          :references (references file scopes node)}]
              :let (let [names (map first (:bind node))]
                     [{:at (:from node) :kind (if (= :lambda (:op (:value node))) :function (or kind :variable)) :name (str/join ", " names) :start start :text (subs text start end)
                       :defines (concat (map #(alias/member prefix %) names)
                                        (when (= 1 (count names)) (shape (alias/member prefix (first names)) node)))
                       :aliases (mapcat (fn [[name place]] (variable-aliases scopes (alias/member prefix name) (assoc node :place place))) (:bind node))
                       :references (references file scopes node)}])
              (:class :impl)
              (let [node (as-fields node)
                    full (if (= :impl op) (first (named (annotated file (with-params scopes node) (:type node)))) full)
                    shown* (if (= :impl op) (some-> full alias/last-part) shown*)
                    [{:keys [bases]} :as inner] (class-scopes file scopes full node)
                    parts (filter #(#{:class :impl :function} (:op %)) (pieces (:members node)))
                    part? (set parts)
                    fields (remove part? (pieces (:members node)))]
                (when full
                  (cons (if (:hidden? node)
                          {:header (concat (mapcat #(references file (rest inner) %) (:type-params node)) (references file (rest inner) (:type node)))}
                          {:at (:from node) :kind (or kind op) :name shown* :start start :text (without text start end (map piece parts))
                           :defines (concat (when (= :class op) [full])
                                            (mapcat (fn [{:keys [name bind] :as field}]
                                                      (when name (cons (str full "." name) (shape (str full "." name) field)))) fields))
                           :aliases (concat (mapcat #(remove (fn [[a b]] (= a b)) (holding full (annotated file (rest inner) %))) (:bases node))
                                            (mapcat (fn [{:keys [name] :as field}]
                                                      (if (= :function (:op field))
                                                        (holding (str full "." name) (if (:property? field) (returned file inner field) (function-type file inner field)))
                                                        (holding (if name (str full "." name) full) (binding-type file inner field)))) fields))
                           :references (concat (mapcat #(references file (rest inner) %) (concat (:type-params node) (:bases node) (:extra node) (when (= :impl op) [(:type node)])))
                                               (mapcat #(references file inner %) (remove part? (:members node))))})
                        (mapcat #(define inner full shown* (cond-> % (and (= :namespace (:kind node)) (= :function (:op %)) (nil? (:kind %))) (assoc :kind :function))) parts))))
              nil)))
        found (pieces nodes)
        found? (set found)
        ;; What an `impl` that is not shown refers to goes with the first thing in it.
        forms (loop [[form & more :as all] (remove nil? (mapcat #(define scopes module nil %) found)) found []]
                (cond (empty? all) found
                      (:header form) (recur (if (first more) (cons (update (first more) :references #(concat (:header form) %)) (rest more)) more) found)
                      :else (recur more (conj found form))))
        exports (filter #(= :export (:op %)) (mapcat #(tree-seq (comp #{:seq} :op) kids %) nodes))
        others (fn others [node] (cond (found? node) nil (= :seq (:op node)) (mapcat others (:children node))
                                       (= :export (:op node)) (some->> (:value node) (references file scopes))
                                       :else (references file scopes node)))
        forms (cons {:kind :module :start 0 :text (without text 0 (count text) (sort-by :start (map piece found)))
                     :defines (concat (when-not (:shared? language) [module])
                                      (for [{:keys [name value]} exports :when value] (alias/member module name)))
                     :aliases (concat (for [{:keys [target]} stars :when (not= "" module)] [(str module "*") (str target "*")])
                                      (for [{:keys [name target value]} exports
                                            :let [target (or target (first (named (type-of file scopes value))))]
                                            :when (and target (not= target (alias/member module name)))] [(alias/member module name) target])
                                      (when (:imports-count? language)
                                        (for [[name [{:keys [kind target]}]] (:names top) :when (= :import kind)] [(alias/member module name) target])))
                     :references (mapcat others nodes)} forms)
        ;; An export with a name of its own is not defined where it is only renamed.
        renamed (into #{} (mapcat (fn [{:keys [aliases]}] (keep (fn [[n t]] (when-not (str/ends-with? n "*") n)) aliases))) (take 1 forms))
        forms (cons (update (first forms) :defines #(remove renamed %)) (rest forms))
        defined (into #{} (mapcat :defines) forms)
        aliases (reduce (fn [found [name target]] (update found name (fnil conj []) target)) {} (mapcat :aliases (cons (update (first forms) :aliases #(remove (fn [[name]] (= name (str module "*"))) %)) (rest forms))))
        open? (into #{module} (keep (fn [[name targets]] (when (and (str/ends-with? name "*") (next targets)) (subs name 0 (dec (count name)))))) aliases)
        external? (:external? language (constantly false))
        called (memoize #(used aliases defined open? external? %))]
    {:ns module
     :forms (vec (for [{:keys [kind name text defines aliases references] start :at} forms]
                   (cond-> {:ns module :kind kind :role (alias/role kind) :name name :text text :defines (set defines)
                            :uses (into #{} (keep (comp called first)) references) :aliases (set aliases)}
                     positions? (assoc :at (or start 0) :references (for [[target at] references :let [name (called target)] :when (and at name)] [at name])))))}))
