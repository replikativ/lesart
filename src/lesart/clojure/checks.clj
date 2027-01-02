(ns lesart.clojure.checks
  "Checks of Clojure code, as data: a query with a description and examples. Those
  of a project look the same, see `run`.

    :about     what is reported, and why it matters
    :query     its variables name the result: ?code and ?site tell where it is
    :rules     more rules than `rules`, if it needs them
    :in        names of the parameters that the query takes after the rules
    :reports   code that it has to report
    :passes    code that it must not report

  A question is the same without :reports, and has parameters."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [lesart.clojure.flow :as flow]
            [lesart.clojure.rules :as rules])
  (:import [java.util HashMap HashSet]))

(def rules
  "What the queries can use, over what `lesart.clojure.rules/analysis` has added:

    (reaches ?a ?b)         code `?a` calls `?b`, directly or through others
    (runs ?site ?function)  what the call at the site runs, and what that runs. It
                            leaves out calls that are :site/unsure
    (does ?site ?effect ?at) the call does something besides giving a value: `?at`
                            is the site where
    (moves ?from ?to)       a value at one place can get to the other, as it is, in
                            something, or as a part of a text
    (reads-later ?a ?b)     a lazy sequence at `?a` still has to read `?b`"
  '[[(reaches ?a ?b) [?a :code/calls ?b]]
    [(reaches ?a ?b) [?a :code/calls ?c] (reaches ?c ?b)]

    [(runs ?s ?g) (sure-target ?s ?g)]
    [(sure-target ?s ?g) [?s :site/target ?g] (not [?s :site/unsure true])]
    [(runs ?s ?g) (runs ?s ?h) [?t :within ?h] (sure-target ?t ?g)]
    [(does ?s ?e ?s) [?s :names ?l] [?l :effect ?e]]
    [(does ?s ?e ?t) (runs ?s ?g) [?t :within ?g] [?t :names ?l] [?l :effect ?e]]

    [(moves ?a ?b) (step ?a ?b)]
    [(moves ?a ?b) (step ?a ?c) (moves ?c ?b)]
    [(step ?a ?b) [?b :from ?a]]
    [(step ?a ?b) [?b :assign ?a]]
    [(step ?a ?b) [?b :derives ?a]]
    [(step ?a ?b) [?b :guards ?a]]
    [(step ?a ?b) [?b :over ?a]]
    [(step ?a ?b) [?x :slot/node ?a] [?x :slot/of ?b]]
    [(step ?a ?b) [?x :store/node ?a] [?x :store/base ?b]]
    [(step ?a ?b) [?b :load/base ?a] (not [?b :from _])]

    [(reads-later ?a ?b) [?a :lazy ?b]]
    [(reads-later ?a ?b) [?a :lazy ?c] (reads-later ?c ?b)]
    [(reads-later ?a ?b) [?a :assign ?c] (not [?a :realized true]) (reads-later ?c ?b)]
    [(reads-later ?a ?b) [?a :guards ?c] (reads-later ?c ?b)]
    [(reads-later ?a ?b) [?a :site/target ?g] [?g :returns ?r] (reads-later ?r ?p) [?q :param/node ?p] [?q :param/index ?i] [?q :param/of ?g] [?x :arg/site ?a] [?x :arg/index ?i] [?x :arg/node ?b]]
    [(reads-later ?a ?b) [?a :site/target ?g] [?g :returns ?r] (reads-later ?r ?p) [?q :param/node ?p] [?q :param/index ?i] [?q :param/of ?g] [?x :arg/site ?a] [?x :arg/index ?i] [?x :arg/node ?c] (reads-later ?c ?b)]])

(defn- from-outside [kind about reports passes]
  {:about about
   :query [:find '?code '?site :in '$ '% :where
           ['?k :name (str "~" kind)] '[?f :finding/kind ?k] '[?f :finding/code ?code] '[?f :finding/site ?site]]
   :kind kind :reports reports :passes passes})

(def checks
  {:sql-from-outside
   (from-outside "sql" "Text from a request gets into an SQL statement. Whoever sends it can read or change other data. Give it as a parameter: [\"… where id = ?\" id]."
                 "(ns a (:require [next.jdbc :as jdbc])) (defn show [db {:keys [params]}] (jdbc/execute! db [(str \"select * from t where id = \" (:id params))]))"
                 "(ns a (:require [next.jdbc :as jdbc])) (defn show [db {:keys [params]}] (jdbc/execute! db [\"select * from t where id = ?\" (:id params)]))")
   :command-from-outside
   (from-outside "command" "Text from a request decides which program runs, or gets into the command of a shell."
                 "(ns a (:require [clojure.java.shell :refer [sh]])) (defn ping [{:keys [params]}] (sh \"sh\" \"-c\" (str \"ping \" (:host params))))"
                 "(ns a (:require [clojure.java.shell :refer [sh]])) (defn ping [{:keys [params]}] (sh \"ping\" (:host params)))")
   :code-from-outside
   (from-outside "code" "Text from a request is evaluated or read as code. `clojure.core/read-string` can run code as well: use `clojure.edn/read-string`."
                 "(ns a) (defn calc [{:keys [params]}] (read-string (:x params)))"
                 "(ns a (:require [clojure.edn :as edn])) (defn calc [{:keys [params]}] (edn/read-string (:x params)))")
   :path-from-outside
   (from-outside "path" "Text from a request names a file. With `../` it can name any file. Look the name up in a list of those that are allowed, or check the canonical path."
                 "(ns a (:require [clojure.java.io :as io])) (defn page [{:keys [params]}] (slurp (io/file \"pages\" (:name params))))"
                 "(ns a (:require [clojure.java.io :as io])) (defn page [{{:keys [name]} :params}] (when (re-matches #\"[a-z]+\" name) (slurp (io/file \"pages\" name))))")
   :request-from-outside
   (from-outside "request" "Text from a request decides which address this program itself calls, also one that only it can reach."
                 "(ns a (:require [clj-http.client :as http])) (defn proxy-to [{:keys [params]}] (http/get (:url params)))"
                 "(ns a (:require [clj-http.client :as http])) (defn proxy-to [{:keys [params]}] (http/get \"https://example.org\" {:query-params {:q (:q params)}}))")
   :redirect-from-outside
   (from-outside "url" "Text from a request decides where a visitor is sent. A link to this site can lead somewhere else then."
                 "(ns a (:require [ring.util.response :as r])) (defn after [{:keys [params]}] (r/redirect (:next params)))"
                 "(ns a (:require [ring.util.response :as r])) (defn after [{:keys [params]}] (r/redirect (if (= \"home\" (:next params)) \"/home\" \"/\")))")
   :html-from-outside
   (from-outside "html" "Text from a request gets into a page without being escaped, so it can run scripts there."
                 "(ns a (:require [hiccup2.core :as h])) (defn hello [{:keys [params]}] (h/raw (str \"<b>\" (:name params) \"</b>\")))"
                 "(ns a (:require [hiccup2.core :as h])) (defn hello [{:keys [params]}] (str (h/html [:b (:name params)])))")
   :objects-from-outside
   (from-outside "deserialize" "Data from a request is turned into objects of any class, which can run code."
                 "(ns a (:require [taoensso.nippy :as nippy])) (defn load-it [request] (nippy/thaw (:body request)))"
                 "(ns a (:require [clojure.edn :as edn])) (defn load-it [request] (edn/read-string (slurp (:body request))))")

   :effect-in-swap
   {:about "A function given to `swap!`, `alter` or `commute` does something besides giving the new value. It can run more than once, if another thread was faster."
    :query '[:find ?code ?site ?effect ?at :in $ % :where
             [(ground ["swap!" "swap-vals!" "alter" "commute"]) [?region ...]] [?site :region ?region] [?site :in ?code]
             [(ground ["output" "io" "state"]) [?effect ...]] (does ?site ?effect ?at)]
    :reports "(ns a) (defn save [m k v] (println \"saved\" k) (assoc m k v)) (defn put! [state k v] (swap! state save k v))"
    :passes "(ns a) (defn save [m k v] (assoc m k v)) (defn put! [state k v] (println \"saving\" k) (swap! state save k v))"}
   :blocking-in-go
   {:about "A `go` block waits without giving its thread back. There are only a few threads for all of them, so the program can come to a stop. Use `<!`, or `async/thread` for what blocks."
    :query '[:find ?code ?site ?at :in $ % :where [?site :region "go"] [?site :in ?code] (does ?site "blocks" ?at)]
    :reports "(ns a (:require [clojure.core.async :as async])) (defn fetch [f] (slurp f)) (defn start [files] (async/go (let [f (async/<! files)] (fetch f))))"
    :passes "(ns a (:require [clojure.core.async :as async])) (defn fetch [f] (slurp f)) (defn start [files] (async/go (let [f (async/<! files)] (async/<! (async/thread (fetch f))))))"}
   :parking-in-function
   {:about "`<!`, `>!` or `alts!` in a function inside of a `go` block. `go` does not look into functions, so this throws. Use `loop`, or `go-loop` in the function."
    :query '[:find ?code ?site :in $ % :where [?site :region "fn in go"] [?site :in ?code]]
    :reports "(ns a (:require [clojure.core.async :as async])) (defn all [cs] (async/go (mapv (fn [c] (async/<! c)) cs)))"
    :passes "(ns a (:require [clojure.core.async :as async])) (defn all [cs] (async/go (loop [[c & more] cs] (when c (async/<! c) (recur more)))))"}
   :lazy-after-close
   {:about "What `with-open` gives back still reads from what it has closed: a lazy sequence. Go through it before, as with `doall` or `mapv`."
    :query '[:find ?code ?site :in $ % :where [?x :leaves/site ?site] [?x :leaves/resource ?r] [?x :leaves/node ?n] [?site :in ?code] (reads-later ?n ?r)]
    :reports "(ns a (:require [clojure.java.io :as io])) (defn lines [f] (with-open [r (io/reader f)] (map count (line-seq r))))"
    :passes "(ns a (:require [clojure.java.io :as io])) (defn lines [f] (with-open [r (io/reader f)] (mapv count (line-seq r))))"}

   :unused-private
   {:about "A private definition that nothing uses."
    :query '[:find ?code :in $ % :where [?code :private true] [?code :path _] (not [_ :uses ?code])]
    :reports "(ns a) (defn- helper [x] x) (defn f [x] x)"
    :passes "(ns a) (defn- helper [x] x) (defn f [x] (helper x))"}
   :never-reached
   {:about "Code that no other code uses, and that is neither a test nor `-main`. In a library this can be what others use: name the namespaces to look at."
    :query '[:find ?code :in $ % ?namespaces :where
             [?code :line _] [?code :name ?n] [(clojure.string/starts-with? ?n ?namespaces)] (not [?code :entry true]) (not [?code :private true]) (not [_ :uses ?code])]
    :in [:namespaces]
    :parameters {:namespaces "a"}
    :reports "(ns a) (defn old [x] x) (defn -main [& args] 1)"
    :passes "(ns a) (defn new [x] x) (defn -main [& args] (new 1))"}
   :forbidden-dependency
   {:about "Code in one part of a project uses another part that it should know nothing of. `:layers` has pairs of the beginnings of names, as [\"app.core\" \"app.web\"]."
    :query '[:find ?code ?used :in $ % [[?from ?to] ...] :where
             [?code :uses ?u] [?code :name ?n] [(clojure.string/starts-with? ?n ?from)] [?u :name ?used] [(clojure.string/starts-with? ?used ?to)]]
    :in [:layers]
    :parameters {:layers [["a.core" "a.web"]]}
    :reports "(ns a.web) (defn page [] 1) (ns a.core (:require [a.web :as web])) (defn f [] (web/page))"
    :passes "(ns a.core) (defn f [] 1) (ns a.web (:require [a.core :as core])) (defn page [] (core/f))"}
   :misspelled-key
   {:about "A key is read, at one place only, that nothing in the program writes, but for one letter it is one that something writes."
    :query '[:find ?code ?site ?key ?written :in $ % :where
             [?f :read-once true] (not [?f :written true]) [?site :load/field ?f] (not [?site :outside true]) [?f :name ?key] [?site :in ?code]
             [?w :written true] [?w :name ?written] [(clojure.string/starts-with? ?written "[':")]
             ;; The same first letter, so that not all keys are compared with all.
             [(subs ?key 0 4) ?start] [(subs ?written 0 4) ?start] [(lesart.clojure.checks/nearly? ?key ?written)]]
    :reports "(ns a) (defn make [] {:address 1}) (defn f [] (:adress (make)))"
    :passes "(ns a) (defn make [] {:address 1}) (defn f [] (:address (make)))"}})

(def questions
  {:callers {:about "Who calls a function." :in [:name]
             :query '[:find ?code :in $ % ?name :where [?f :name ?name] [?code :code/calls ?f]]}
   :callees {:about "What a function calls." :in [:name]
             :query '[:find ?code :in $ % ?name :where [?f :name ?name] [?f :code/calls ?code]]}
   :affected {:about "What can behave differently if a function changes: all that calls it, directly or through others." :in [:name]
              :query '[:find ?code :in $ % ?name :where [?f :name ?name] (reaches ?code ?f)]}
   :key-reads {:about "Where a key, as \":user/name\", is read." :in [:key]
               :query '[:find ?code ?site :in $ % ?key :where [(str "['" ?key "']") ?n] [?f :name ?n] [?site :load/field ?f] [?site :in ?code]]}
   :key-writes {:about "Where a map with a key, as \":user/name\", is made or changed." :in [:key]
                :query '[:find ?code ?site :in $ % ?key :where [(str "['" ?key "']") ?n] [?f :name ?n] [?site :writes ?f] [?site :in ?code]]}
   :ends-up {:about "Which functions of libraries can get what a function gives back, as it is, in something, or as a part of a text." :in [:name]
             :query '[:find ?code ?site ?library :in $ % ?name :where
                      [?f :name ?name] [?g :label ?f] [?g :named true] [?s :site/target ?g] (moves ?s ?m) [?x :arg/node ?m] [?x :arg/site ?site] [?site :names ?l] [?l :name ?library] [?site :in ?code]]}
   :comes-from {:about "Which functions of the program make what a function is given." :in [:name]
                :query '[:find ?code ?argument :in $ % ?name :where
                         [?f :name ?name] [?g :label ?f] [?g :named true] [?q :param/of ?g] [?q :param/index ?argument] [?q :param/node ?p] (moves ?m ?p) [?m :site/target ?h] [?h :named true] [?h :label ?code]]}
   :does {:about "What a function does besides giving a value, and where: \"output\", \"io\", \"state\", \"blocks\"." :in [:name]
          :query '[:find ?effect ?code ?site :in $ % ?name :where
                   [?f :name ?name] [?g :label ?f] [?call :within ?g] (does ?call ?effect ?site) [?site :in ?code]]}})

(defn nearly?
  "Whether two keys differ in one letter: another one, one more, or two swapped. Short
  ones do not count, and neither does the end, as in `:rename` and `:renamed`."
  [a b]
  (let [[^String a ^String b] (map #(str/replace % #"[?!*'\]]+$" "") [a b])
        n (count a) m (count b)]
    (and (< 7 (min n m)) (<= (abs (- n m)) 1)
         (let [i (long (loop [i 0] (if (and (< i (min n m)) (= (.charAt a i) (.charAt b i))) (recur (inc i)) i)))
               rest-of (fn [^String s ^long k] (if (<= k (count s)) (subs s k) ::none))]
           (and (< i (dec (min n m)))
                ;; `:mime-type` and `:mime_type` are for two languages.
                (< 3 i) (Character/isLetter (.charAt a i)) (Character/isLetter (.charAt b i))
                (not= (str/lower-case a) (str/lower-case b))
                (or (= (rest-of a (inc i)) (rest-of b (inc i)))
                    (= (rest-of a i) (rest-of b (inc i)))
                    (= (rest-of a (inc i)) (rest-of b i))
                    (and (= (rest-of a (+ i 2)) (rest-of b (+ i 2)))
                         (= (.charAt a i) (.charAt b (inc i))) (= (.charAt a (inc i)) (.charAt b i)))))))))

(defn- arguments [{:keys [in] :as check} parameters]
  (mapv (fn [k] (if (contains? parameters k) (k parameters) (throw (ex-info (str "The check needs " k) {:parameter k :about (:about check)})))) in))

(defn- places
  "Of each of the `entities` of code or places in it, the :code, :path and :line."
  [q db entities]
  (let [about (fn [a es] (into {} (q '[:find ?e ?v :in $ ?a [?e ...] :where [?e ?a ?v]] db a (vec es))))
        code (into {} (q '[:find ?e ?c :in $ [?e ...] :where [?e :in ?c]] db (vec entities)))
        all (into (set entities) (vals code))
        named (about :name all) line (about :line all) path (about :path all)]
    (into {} (for [e entities :let [c (code e e) n (str (named e))]]
               [e {:code (named c)
                   ;; What is at the top of a file is in no definition.
                   :path (or (path e) (path c) (second (re-matches #"(.*)#\d+" n)))
                   :line (line e)}]))))

(defn- result-names
  "Of what a query finds: `?code` is :code, and `(count ?code)` :count-code."
  [query]
  (mapv (fn [found]
          (let [variable (fn [v] (when (and (symbol? v) (str/starts-with? (name v) "?")) (subs (name v) 1)))
                n (or (variable found) (when (seq? found) (some->> (variable (last found)) (str (first found) "-"))))]
            (keyword (or n (throw (ex-info (str "Not known after :find: " (pr-str found) ". It takes variables, and aggregates like (count ?code).") {:query query}))))))
        (take-while (complement keyword?) (rest query))))

(defn- require-rules!
  "Datahike takes a list that calls no rule for a pattern of data, which finds
  nothing or anything. Mostly the name is misspelled."
  [query rules]
  (let [known (into #{} (map ffirst) rules)
        check! (fn check! [clause]
                 (when (seq? clause)
                   (let [[head & more] (cond-> clause (str/starts-with? (str (first clause)) "$") rest)]
                     (cond (#{'and 'or 'not} head) (run! check! more)
                           (#{'or-join 'not-join} head) (run! check! (rest more))
                           (not (contains? known head))
                           (throw (ex-info (str "There is no rule " head ", but " (str/join ", " (sort known))) {:query query :rule head}))))))]
    (run! check! (when (vector? query) (take-while (complement keyword?) (rest (drop-while #(not= :where %) query)))))
    (run! check! (mapcat rest rules))))

(defn- rows-of [q db {:keys [query] :as check} parameters]
  (require-rules! query (into rules (:rules check)))
  (apply q query db (into rules (:rules check)) (arguments check parameters)))

(defn- described
  "`rows` of places and other values as maps by `names`."
  [q db names rows]
  (let [place (places q db (into #{} (mapcat (fn [row] (keep (fn [[k v]] (when (#{:code :site :at} k) v)) (map vector names row)))) rows))
        at (fn [e] (select-keys (place e) [:path :line]))]
    (->> rows
         (map (fn [row]
                (let [{:keys [code site] :as m} (zipmap names row)]
                  (cond-> (merge (dissoc m :code :site :at) (some-> (or site code) at))
                    code (assoc :code (:code (place code)))
                    (:at m) (assoc :at (at (:at m)))))))
         distinct
         (sort-by (juxt (comp str :path) (comp #(or % 0) :line) (comp str :code) pr-str)))))

(defn ask
  "The answers to a check or a question as maps, by the names of its variables.
  A place has its code, path and line, and an aggregate is called as in :count-code. `q` is the function for queries, `db` has
  what `lesart.clojure.rules/analysis` found."
  [q db check parameters]
  (described q db (result-names (:query check)) (rows-of q db check parameters)))

(defn- by-first
  "For each place the places that follow it in `steps`, pairs of places."
  [steps]
  (persistent! (reduce (fn [m [a b]] (assoc! m a (conj (get m a []) b))) (transient {}) steps)))

(defn- came-from
  "For the places that can be reached from `sources`: the one before it on a shortest
  way. `after` has what follows a place."
  [after sources]
  (loop [before (zipmap sources (repeat nil)) now (seq sources)]
    (if-not now
      before
      (let [[before more] (reduce (fn [[before more :as state] [a b]] (if (contains? before b) state [(assoc before b a) (conj more b)]))
                                  [before []] (for [a now b (after a)] [a b]))]
        (recur before (seq more))))))

(defn- way-to
  "The places on the way that `before`, see `came-from`, has to `end`, nil without one."
  [before end]
  (when (contains? before end) (vec (reverse (take-while some? (iterate before end))))))

(defn- done
  "What a check finds that says with ?at where a call has an effect. A call that has
  many is one finding, with the nearest of them and the calls on the :way to it."
  [q db check parameters]
  (let [names (result-names (:query check))
        rows (rows-of q db check parameters)]
    (if-not (and (seq rows) (every? (set names) [:site :at]))
      (described q db names rows)
      (let [rows (map #(zipmap names %) rows)
            ;; From a call to the functions it runs, and from these to their calls.
            after (by-first (q '[:find ?a ?b :in $ % :where (or-join [?a ?b] (sure-target ?a ?b) (and [_ :site/target ?a] [?b :within ?a]))] db rules))
            ;; For each call its ways to the nearest places, or all rows that no way leads to.
            near (for [[{:keys [site]} rows] (group-by #(dissoc % :at :effect) rows)
                       :let [before (came-from after [site])
                             ways (keep (fn [row] (when-let [way (way-to before (:at row))] (assoc row :way way))) rows)
                             least (when (seq ways) (apply min (map (comp count :way) ways)))]
                       found (if least [(filter #(= least (count (:way %))) ways)] (map vector rows))]
                   found)
            place (places q db (into #{} (mapcat #(mapcat :way %)) near))
            ;; Of those that are equally near always the same one, whatever the order of the files.
            nearest (map (fn [rows] (first (sort-by (juxt (comp str :effect) (comp pr-str (juxt :code :path :line) place :at)) rows))) near)
            names (conj names :way)]
        (->> nearest
             (map (fn [row] (update row :way #(vec (dedupe (keep (fn [e] (let [p (place e)] (when (:line p) p))) %))))))
             (map (apply juxt names))
             (described q db names)
             ;; A function can be there more than once, for each that calls it.
             (group-by #(if (seq (:way %)) (dissoc % :way :at :effect) %))
             (map (fn [[_ same]] (first (sort-by (juxt (comp count :way) (comp str :effect)) same))))
             (map #(if (seq (:way %)) % (dissoc % :way)))
             (sort-by (juxt :path :line :code)))))))

(defn- steps-of
  "All steps, pairs of places, that a value can take."
  [q db]
  (q '[:find ?a ?b :in $ % :where (step ?a ?b)] db rules))

(defn paths
  "How the values from outside get to where a check from `lesart.clojure.checks/checks`
  with a :kind found them: maps with the :code, :path and :line of the place, and
  :from and :way, the places it came through, the first one where it was taken from
  outside. Often one place leads to many others. Then only the first one that can do
  harm is given, as what helps there helps the others, which are in :then."
  ([q db check] (paths q db check (delay (steps-of q db))))
  ([q db {:keys [kind]} steps]
   (let [ends (q '[:find ?site ?a ?k :in $ ?name :where [?k :name ?name] [?f :finding/kind ?k] [?f :finding/site ?site]
                   (or-join [?site ?a ?k]
                            (and [?x :danger/site ?site] [?x :danger/node ?a] [?a :holds ?k])
                            (and [?x :arg/site ?site] [?x :arg/node ?a] [?a :holds ?k]))]
                 db (str "~" kind))]
     (when (seq ends)
       (let [source (into {} (q '[:find ?t ?n :where [?t :outside true] [?t :load/field ?f] [?f :name ?n]] db))
             holds (into #{} (map first) (q '[:find ?a :in $ ?k :where [?a :holds ?k]] db (peek (first ends))))
             before (came-from (by-first (filter (fn [[a b]] (and (holds a) (holds b))) @steps)) (keys source))
             ways (into {} (for [[site ends] (group-by first ends) :let [ws (keep #(way-to before (second %)) ends)] :when (seq ws)] [site (apply min-key count ws)]))
             does-harm (into {} (map (fn [[site a]] [a site])) ends)
             first-of (fn [site] (or (some (fn [a] (let [s (does-harm a)] (when (and s (not= s site) (ways s)) s))) (butlast (ways site))) site))
             place (places q db (into (set (keys ways)) (mapcat val) ways))
             about (fn [e] (let [p (place e)] (when (:line p) p)))
             order (juxt :path :line)
             key-name (fn [n] (when n (subs n 2 (- (count n) 2))))]
         (->> (group-by (comp about first-of) (keys ways))
              (map (fn [[place sites]]
                     (let [w (apply min-key count (map (comp ways first-of) sites))]
                       (assoc place
                              :from (assoc (about (first w)) :key (key-name (source (first w))))
                              :way (vec (dedupe (concat (keep about w) [place])))
                              :then (vec (sort-by order (disj (set (keep about sites)) place)))))))
             ;; The shorter the way, the surer it is.
              (sort-by (juxt (comp count :way) order))))))))

(defn light?
  "Whether a program was too much for the exact rules, see `lesart.clojure.rules/light`."
  [q db]
  (boolean (seq (q '[:find ?e :where [?e :light true]] db))))

(defn unread
  "What could not be read or followed, as maps with the :path, :line and :message.
  What is there is in no answer, so say so to those who get one."
  [q db]
  (->> (q '[:find ?path ?line ?message :where [?e :unread/path ?path] [?e :unread/line ?line] [?e :unread/message ?message]] db)
       sort
       (mapv #(zipmap [:path :line :message] %))))

(defn- first-id
  "The id that the database gives the first entity: 1 in Datahike 0.8, and much more in 0.9."
  [{:keys [q db-with empty]}]
  (q '[:find ?e . :where [?e :name "first"]] (db-with empty [[:db/add -1 :name "first"]])))

(defn- triples
  "What is added in `transaction`, once each, and the last value of what has only one.
  Entities that `rules/transaction` counts down from -1 are counted up from `first-id`,
  and those that have a text instead of a number come after them."
  [transaction first-id]
  (let [with (fn [k v] (into #{} (keep (fn [[a entry]] (when (= v (k entry)) a))) rules/schema))
        many? (with :db/cardinality :db.cardinality/many)
        ref? (with :db/valueType :db.type/ref)
        last-id (- first-id 1 (transduce (comp (map second) (remove string?)) min 0 transaction))
        ones (HashMap.) manies (HashSet.) ids (HashMap.)
        id (fn [e] (cond (string? e) (or (.get ids e) (let [id (+ last-id 1 (.size ids))] (.put ids e id) id))
                         (neg? e) (- first-id 1 e)
                         :else e))]
    (doseq [[_ e a v] transaction :let [e (id e) v (if (ref? a) (id v) v)]]
      (if (many? a) (.add manies [e a v]) (.put ones [e a] v)))
    (concat manies (map (fn [[[e a] v]] [e a v]) ones))))

(defn database
  "`files`, `[path text]` for each, as a database with all that the checks need.
  `api` has the functions `:q` and `:db-with`, and `:empty` is a database with
  `lesart.clojure.rules/schema`. For the options see `lesart.clojure.flow/program`
  and `lesart.clojure.rules/transaction`.

  With `:load` in `api` large programs take less time: a function that makes a
  database with that schema of all `[entity attribute value]`. With `:bounded` they
  cannot take all memory, see `lesart.clojure.rules/analysis` and `light?`."
  [{:keys [db-with empty load] :as api} opts files]
  (let [transaction (rules/transaction opts (flow/program opts files))
        first-id (when load (first-id api))
        db (if load (load (triples transaction first-id)) (db-with empty transaction))
        found (rules/analysis api db)]
    ;; To make the database again is much faster than to add as much as it has.
    (if load (load (triples (concat transaction found) first-id)) (db-with db found))))

(def ^:private facts-to-ask-for
  #{:path :line :uses :code/calls :private :entry :in :names :effect :site/target :within :region :load/field :writes
    :arg/site :arg/index :arg/node :unexpanded})

(defn facts
  "What there is to ask for in `db`, for somebody who writes a query: all `[entity
  attribute value]` that the documentation explains, with the names of the entities
  that have one. For a few lines of code, as in an example."
  [q db]
  (let [name-of (into {} (q '[:find ?e ?n :where [?e :name ?n]] db))
        named (fn [e] (name-of e e))
        ref? (fn [a] (= :db.type/ref (:db/valueType (get rules/schema a))))]
    (->> (q '[:find ?e ?a ?v :in $ [?a ...] :where [?e ?a ?v]] db (vec facts-to-ask-for))
         (map (fn [[e a v]] [(named e) a (if (ref? a) (named v) v)]))
         (sort-by (fn [[e a v]] [(if (string? e) 0 1) (str e) (str a) (str v)])))))

(defn run
  "What the checks find in `db`: each finding with the name of its check, and for
  those that follow values from outside with the way, see `paths`. `parameters`
  has those of a check by its name. A check with parameters that are not there is left out."
  [q db checks & [parameters]]
  ;; All now, as the function that a query may call can be bound around this.
  (vec (for [steps [(delay (steps-of q db))]
             [n {:keys [in] :as check}] (sort-by key checks)
             :let [given (get parameters n)]
             :when (every? #(contains? given %) in)
             finding (if (:kind check) (paths q db check steps) (done q db check given))]
         (assoc finding :check n))))

(defn added
  "Those of the findings `after` a change that were not there `before` it. Lines do
  not count, since any edit moves them, nor files where there is a name: a namespace
  can move. A finding is also new if one of those in its :then is."
  [before after]
  (let [place #(if (:code %) (dissoc % :line :path) (dissoc % :line))
        each (fn [finding]
               (let [same (-> (dissoc finding :at :way :then :path :line :code) (update :from (fn [from] (when from (place from)))))]
                 (for [at (cons finding (:then finding))] (merge same (place (select-keys at [:code :path :line]))))))]
    (loop [left (frequencies (mapcat each before)) [finding & more :as after] after new []]
      (if (empty? after)
        new
        (let [[left new?] (reduce (fn [[left new?] one] (if (pos? (get left one 0)) [(update left one dec) new?] [left true])) [left false] (each finding))]
          (recur left more (cond-> new new? (conj finding))))))))

(defn failures
  "Whether checks do what their examples say, `[]` if all do: a check has to
  report what is in :reports and nothing in :passes. For `opts` see `database`."
  [api checks & [opts]]
  (vec (for [[n {:keys [reports passes parameters] :as check}] (sort-by key checks)
             [example wanted?] [[reports true] [passes false]]
             :when example
             :let [found (ask (:q api) (database api opts [["example.clj" example]]) check parameters)]
             :when (not= wanted? (boolean (seq found)))]
         {:check n :wanted (if wanted? :a-report :none) :example example :found (vec found)})))

(defn- wrong [text data] (throw (ex-info text data)))

(defn- one-form [text]
  (with-open [in (java.io.PushbackReader. (java.io.StringReader. (or text "")))]
    (let [form (edn/read {:eof {}} in)]
      (when-not (= ::end (edn/read {:eof ::end} in)) (wrong "There is more after the map" {}))
      form)))

(defn- library-entry?
  "Whether this is what `lesart.clojure.library` has for a function."
  [x]
  (and (map? x) (every? #{:danger :cleans :effect :lazy :parks} (keys x))
       (every? (fn [[k v]]
                 (case k
                   :danger (and (sequential? v)
                                (every? (fn [d] (and (vector? d) (<= 2 (count d) 3)
                                                     (let [[kind argument how] d]
                                                       (and (or (keyword? kind) (string? kind)) (or (nat-int? argument) (#{:all :shell} argument)) (contains? #{nil :first :each :inside} how)))))
                                        v))
                   :cleans (or (keyword? v) (string? v))
                   :effect (and (sequential? v) (every? #{:output :io :state :blocks} v))
                   :lazy (and (sequential? v) (every? nat-int? v))
                   :parks (boolean? v)))
               x)))

(def ^:private parameter-values
  "What the `checks` here take."
  {:layers [#(and (sequential? %) (every? (fn [pair] (and (sequential? pair) (= 2 (count pair)) (every? string? pair))) %))
            "a vector of pairs of beginnings of names, as [\"app.core\" \"app.web\"]"]
   :namespaces [string? "the beginning of names, as \"app\""]})

(defn project
  "What a project says about its checks, from the text of a file in EDN. All is optional:

    :checks      more checks, by name, see above
    :without     names of the `checks` here that it does not want
    :parameters  what checks take, by the name of the check
    :library     what functions do, also its own, see `lesart.clojure.library`
    :outside     the keys of a request that hold what somebody sent
    :platform    what to read of `.cljc` files, :clj unless told otherwise

  Gives :checks, all that count, :own, those of the project, :without, :parameters for
  `run`, and :options for `database`. `others` are names of checks that are not here,
  which :without can have as well. A query can call any function, so run only the checks
  of those whose code you would run, or bind
  `datahike.query.resolve/*symbol-resolver*` to `safe-symbol-resolver`."
  [text & [others]]
  (let [{own :checks :keys [without parameters library outside platform] :as given} (one-form text)]
    (when-not (map? given) (wrong "Checks are a map" {:given given}))
    (when-let [unknown (seq (remove #{:checks :without :parameters :library :outside :platform} (keys given)))]
      (wrong (str "Not known: " (str/join ", " unknown)) {:unknown (vec unknown)}))
    (doseq [[k right? what] [[:checks #(and (map? %) (every? keyword? (keys %)) (every? map? (vals %))) "a map of names and checks"]
                             [:without #(and (coll? %) (every? keyword? %)) "a set of names of checks"]
                             [:parameters #(and (map? %) (every? map? (vals %))) "a map of names of checks and their parameters"]
                             [:outside #(and (coll? %) (not (map? %)) (every? keyword? %)) "a set of keywords"]
                             [:platform #{:clj :cljs :cljd :bb} "one of :clj, :cljs, :cljd and :bb"]
                             [:library #(and (map? %) (every? string? (keys %)) (every? library-entry? (vals %)))
                              "a map of names, as \"my.db/run\", and what they do, see lesart.clojure.library"]]
            :let [value (get given k)]
            :when (and (some? value) (not (right? value)))]
      (wrong (str k " is " what) {:key k}))
    (doseq [[n {:keys [about query in reports passes] :as check}] own]
      (when (contains? checks n) (wrong (str "There is a check " n " already. Take another name, and :without to leave that one out") {:check n}))
      (when-not (and (string? about) (vector? query) (= :find (first query)))
        (wrong (str "The check " n " needs :about, a text, and :query, a vector with :find") {:check n}))
      (when-not (and (string? reports) (string? passes))
        (wrong (str "The check " n " needs examples: code that it :reports and code that it :passes") {:check n}))
      (when-let [unknown (seq (remove #{:about :query :rules :in :parameters :reports :passes} (keys check)))]
        (wrong (str "The check " n " has unknown " (str/join ", " unknown)) {:check n}))
      (when-let [missing (seq (remove (set (keys (:parameters check))) in))]
        (wrong (str "The check " n " needs :parameters for its examples: " (str/join ", " missing)) {:check n})))
    (doseq [[n given] parameters, [k value] given
            :let [[right? what] (when (contains? checks n) (parameter-values k))]
            :when (and right? (not (right? value)))]
      (wrong (str "The parameter " k " of " n " is " what) {:check n :parameter k}))
    (when-let [unknown (seq (remove (-> (set (keys checks)) (into (keys own)) (into others)) (concat without (keys parameters))))]
      (wrong (str "There are no checks " (str/join ", " unknown)) {:checks (vec unknown)}))
    {:own (or own {}) :without (set without)
     :checks (merge (apply dissoc checks without) own)
     ;; Those for the examples are not for the project.
     :parameters (or parameters {})
     :options (cond-> {} library (assoc :library library) outside (assoc :outside outside) platform (assoc :platform platform))}))
