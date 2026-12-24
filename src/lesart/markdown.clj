(ns lesart.markdown
  "Reads Markdown files, with the links and properties of Obsidian.

  Needs the libraries of the `:markdown` alias in deps.edn, which you have to
  add. The syntax alone, and edits of it, are in `lesart.markdown.syntax`.

  Names start with the path of the file. Its forms are

    :section   \"notes/plan.md#Costs\", a heading with the text up to the next one
    :document  \"notes/plan.md\", the text before the first heading
    :property  \"notes/plan.md#property-status\", of the YAML at the top

  A section also defines \"notes/plan.md#^id\" for each block with an Obsidian
  anchor in it, and its heading as links spell it, \"notes/plan.md#open-questions\".
  Wiki links stand for these, see `lesart.alias`. What they may call a file is in
  lower case: \"[[plan]]\", \"[[notes/plan]]\", and the aliases of the note.

  Forms use what they link to: \"notes/budget.xlsx\" or \"notes/other.md#costs\" for
  links with a path, \"[[plan]]\" or \"[[plan#costs]]\" for wiki links, which stand for
  several files if these have the same name. They also
  use what inline code names in full, like `app.model.Task.run`, `load.all()` or
  `lesart.core/uses`, and have its `:keywords`, like `:lesart.core/files`."
  (:require [clj-yaml.core :as yaml]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [lesart.alias :as alias]
            [lesart.markdown.syntax :as markdown])
  (:import [java.net URLDecoder]
           [java.nio.charset CharacterCodingException]
           [java.nio.file InvalidPathException Path]
           [java.util.regex Pattern]))

(set! *warn-on-reflection* true)

(def ^:private max-nodes 200000)

(defn- slug
  "A heading as GitHub names it in links."
  [heading]
  (-> (str/lower-case heading) (str/replace #"[^\p{L}\p{M}\p{N}\p{Pc}\- ]" "") (str/replace " " "-")))

(defn- anchor
  "What a link has after the #. Of nested headings, \"A#B\", it is the last."
  [fragment]
  (when-not (str/blank? fragment)
    (if (str/starts-with? fragment "^") fragment (slug (str/trim (peek (str/split fragment #"#")))))))

(defn- with-anchor [name fragment]
  (if-let [anchor (anchor fragment)] (str name "#" anchor) name))

(defn- note [name] (str/lower-case (str/replace (str/trim name) #"(?i)\.(md|markdown)$" "")))
(defn- wiki [name] (str "[[" name "]]"))

(defn- notes
  "What wiki links may call a file: \"a/b/c\", \"b/c\" and \"c\"."
  [path]
  (map #(str/join "/" %) (take-while seq (iterate rest (str/split (note path) #"/")))))

(defn- wiki-uses [path {:keys [target fragment]}]
  (if (str/blank? target)
    (when (anchor fragment) [(with-anchor path fragment)])
    (let [target (str/replace (note target) #"^/+" "")]
      (cond-> [(wiki target)]
        (anchor fragment) (conj (wiki (with-anchor (peek (str/split target #"/")) fragment)))))))

(defn- link-use
  "The path a link leads to, nil if that is not in the repository."
  [path target]
  (when-not (re-find #"^(?:[a-zA-Z][a-zA-Z0-9+.-]*:|//)|^$" target)
    (try
      (let [decode #(URLDecoder/decode (str/replace % "+" "%2B") "UTF-8")
            [file fragment] (str/split target #"#" 2)
            file (decode (str/replace file #"\?.*" ""))
            root (Path/of "/" (make-array String 0))
            from (.resolve root ^String path)
            to (if (= "" file) from (.normalize (.resolveSibling from ^String file)))]
        (when-not (= root to)
          (with-anchor (subs (str to) 1) (some-> fragment decode))))
      (catch IllegalArgumentException _ nil)
      (catch InvalidPathException _ nil))))

(defn- descendants-of [nodes] (mapcat #(tree-seq (comp seq :children) :children %) nodes))

(defn- plain
  "The text of a heading without its formatting."
  [node]
  (let [text (fn plain-text [{:keys [text literal math reference children]}]
               (or text literal (:raw math) (:label reference) (:target reference)
                   (str/join (map plain-text children))))]
    (str/replace (str/trim (text node)) #"\s+" " ")))

(defn- block-anchors [source nodes]
  (for [{:keys [kind from to]} nodes :when (= :Paragraph kind)
        :let [[_ id] (re-find #"(?:\A|\s)(\^[A-Za-z0-9-]+)\s*\z" (subs source from to))] :when id]
    id))

(defn- named-in-code
  "What inline code names in full: \"app.model.Task.run\", \"app.load()\",
  \"example.org/app/model.Load\" or \"my.app/start!\"."
  [code]
  (or (re-matches #"[a-zA-Z][\w.*+!?<>=-]*/[a-zA-Z*+!?<>=_-][\w.*+!?<>='-]*" code)
      (second (re-matches #"((?:[\w@$.-]+/)*[A-Za-z_$][\w$]*(?:\.[A-Za-z_$][\w$]*)+)(?:\(\))?" code))))

(defn- content
  "What the syntax `nodes` use and define. `:references` are pairs of a position
  and a name."
  [path source nodes]
  (let [found (descendants-of nodes)
        code (filter #(= :Code (:kind %)) found)
        base (last (notes path))]
    {:defines (into #{} (map #(str path "#" %)) (block-anchors source found))
     :aliases (vec (for [anchor (block-anchors source found)] [(wiki (str base "#" anchor)) (str path "#" anchor)]))
     :references (vec (sort (concat
                             (for [{:keys [from kind target] :as link} (markdown/link-references {:nodes nodes})
                                   name (if (= :link kind) (some-> (link-use path target) vector) (wiki-uses path link))]
                               [from name])
                             (for [{:keys [from literal]} code :let [name (named-in-code literal)] :when name] [from name]))))
     :keywords (into #{} (comp (map :literal) (filter #(re-matches #":[a-zA-Z][\w.-]*/[a-zA-Z][\w.*+!?<>='-]*" %)) (map edn/read-string)) code)}))

(defn- form [path kind name at text {:keys [defines references keywords aliases]}]
  {:ns path :kind kind :role (alias/role kind) :name name :text text :defines (set defines)
   :uses (into #{} (map second) references) :keywords (set keywords) :aliases (vec aliases)
   :at at :references (vec references)})

(defn- properties [path {:keys [raw value-from properties]}]
  (for [[key value] properties
        :let [name (str key)
              at (let [line (re-matcher (re-pattern (str "(?m)^[\"']?" (Pattern/quote name) "[\"']?[ \t]*:")) raw)]
                   (+ (long value-from) (if (.find line) (.start line) 0)))
              ;; A link in a property is a string there.
              links (->> (filter string? (tree-seq coll? seq value))
                         (mapcat #(re-seq #"\[\[([^\[\]|#]*)(?:#([^\[\]|]*))?(?:\|[^\[\]]*)?\]\]" %))
                         (mapcat (fn [[_ target fragment]] (wiki-uses path {:target target :fragment fragment}))))]]
    (form path :property name at
          (str/trim (yaml/generate-string {name value} :dumper-options {:flow-style :block}))
          {:defines [(str path "#property-" name)] :references (map #(vector at %) links)})))

(defn- sections [path source from nodes]
  (let [starts (cons nil (filter :heading-level nodes))
        pieces (loop [nodes nodes pieces [[]]]
                 (if-let [node (first nodes)]
                   (recur (rest nodes) (if (:heading-level node) (conj pieces [node]) (conj (pop pieces) (conj (peek pieces) node))))
                   pieces))
        base (last (notes path))]
    (second
     (reduce
      (fn [[seen forms] [heading nodes next-heading]]
        (let [at (if heading (:from heading) from)
              text (str/trimr (subs source at (if next-heading (:from next-heading) (count source))))
              {:keys [defines aliases] :as content} (content path source nodes)]
          (if heading
            (let [name (plain heading)
                  slug (slug name)
                  n (get seen slug 0)
                  ;; Links count headings of the same name.
                  link (if (pos? n) (str slug "-" n) slug)]
              [(assoc seen slug (inc n))
               (conj forms (form path :section name at text
                                 (assoc content
                                        :defines (into defines [(str path "#" name) (str path "#" link)])
                                        :aliases (conj aliases [(wiki (str base "#" link)) (str path "#" link)]))))])
            [seen (conj forms (form path :document nil at (str/triml text) content))])))
      [{} []]
      (map vector starts pieces (concat (rest starts) [nil]))))))

(defn- placed
  "`forms` with positions in the text without a byte order mark, or with none."
  [source positions? forms]
  (let [mark (if (str/starts-with? source "\uFEFF") 1 0)
        place #(max 0 (- (long %) mark))]
    (mapv (if positions?
            #(-> % (update :at place) (update :references (partial mapv (fn [[at name]] [(place at) name]))))
            #(dissoc % :at :references))
          forms)))

(defn- read-markdown [positions? path payload]
  (let [source (try (markdown/decode payload)
                    (catch CharacterCodingException _ (throw (ex-info "Not UTF-8" {:type ::unreadable}))))
        {:keys [nodes body-from frontmatter diagnostics]} (markdown/parse source {:max-nodes max-nodes})
        found (:properties frontmatter)
        aliases (get found "aliases" (get found "alias"))
        aliases (filter #(and (string? %) (not (str/blank? %))) (if (sequential? aliases) aliases [aliases]))
        [document & sections] (sections path source body-from nodes)]
    (cond->
     {:ns path
      ;; Always there, for what links to the file.
      :forms (-> [(-> document
                      (update :defines conj path)
                      (update :aliases into (map #(vector (wiki %) path)) (concat (notes path) (map note aliases))))]
                 (into (if (and frontmatter (nil? found) (pos? (long (:to frontmatter))))
                         ;; Not valid, but it may still change.
                         [(form path :property nil (:value-from frontmatter) (str/trim (:raw frontmatter)) {:defines [(str path "#properties")]})]
                         (properties path frontmatter)))
                 (into sections)
                 (->> (placed source positions?)))}
      (seq diagnostics)
      (assoc :error (str "Properties are " (case (:kind (first diagnostics))
                                             :frontmatter/unclosed "not closed with ---"
                                             :frontmatter/not-a-map "no map"
                                             "no valid YAML"))))))

(defn reader
  "A reader of Markdown. It has no settings of its own."
  ([] (reader nil))
  ([{:keys [positions?]}]
   {:name :markdown :version 4 :extensions #{"md" "markdown"} :max-bytes markdown/max-source-bytes
    :read (partial read-markdown positions?)}))
