(ns lesart.clojure.checks-test
  (:require [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [datahike.datom :as datom]
            [datahike.db :as db]
            [lesart.clojure.checks :as checks]
            [lesart.clojure.rules :as rules]))

(def api {:q d/q :db-with d/db-with :empty (db/empty-db rules/schema {:schema-flexibility :read :keep-history? false})})

(defn- shop [& forms] (checks/database api {} [["shop.clj" (apply str "(ns shop (:require [next.jdbc :as jdbc]))\n" (interpose "\n" forms))]]))

(deftest the-checks-do-what-their-examples-say
  (doseq [[n check] checks/checks]
    (is (and (:about check) (:reports check) (:passes check)) n))
  (is (= [] (checks/failures api checks/checks))))

(deftest a-check-of-a-kind-gives-the-way
  (let [db (shop "(defn find-by [db column value]"
                 "  (jdbc/execute! db [(str \"select * from item where \" column \" = ?\") value]))"
                 "(defn sorted [db column] (find-by db column 1))"
                 "(defn page [{:keys [params db]}]"
                 "  (sorted db (:column params)))")
        [finding :as all] (checks/run d/q db checks/checks)]
    (is (= 1 (count all)))
    (is (= {:check :sql-from-outside :code "shop/find-by" :path "shop.clj" :line 3 :then []} (dissoc finding :way :from)))
    (is (= {:key ":params" :code "shop/page" :path "shop.clj" :line 5} (:from finding)))
    (is (= ["shop/page" "shop/sorted" "shop/find-by"] (dedupe (map :code (:way finding)))))))

(deftest one-place-leads-to-others
  (let [db (checks/database api {} [["files.clj" "(ns files (:require [clojure.java.io :as io]))
(defn open [name] (io/file \"data\" name))
(defn page [{:keys [params]}] (let [f (open (:name params))]
  (spit f \"x\")
  (slurp f)))"]])
        found (checks/paths d/q db (:path-from-outside checks/checks))]
    (is (= [2] (map :line found)))
    (is (= [4 5] (map :line (:then (first found)))))))

(deftest a-database-can-be-loaded-at-once
  (let [files [["a.clj" "(ns a) (def state (atom {})) (defn f [m] (println m) (swap! state (fn [s] (println s) (assoc s :a (f m)))))"]]
        load (fn [triples] (db/init-db (map (fn [[e a v]] (datom/datom e a v)) triples) rules/schema {:schema-flexibility :read :keep-history? false}))
        facts (fn [api] (set (map (juxt :e :a :v) (d/datoms (checks/database api {} files) :eavt))))
        [one other] (map facts [api (assoc api :load load)])]
    (is (= (count one) (count other)))
    (is (= [:effect-in-swap] (map :check (checks/run d/q (checks/database (assoc api :load load) {} files) checks/checks))))))

(deftest questions
  (let [db (shop "(def state (atom {}))"
                 "(defn price [item] (:item/price item))"
                 "(defn total [items] (reduce + (map price items)))"
                 "(defn show [items] (println (total items)))"
                 "(defn item [] {:item/price 3 :item/name \"tea\"})"
                 "(defn named [] (let [i (item)] (println (str \"<\" (:item/name i) \">\")) i))"
                 "(defn -main [] (show [(item)]))")
        ask (fn [question parameters] (checks/ask d/q db (question checks/questions) parameters))
        codes (fn [question parameters] (set (map :code (ask question parameters))))]
    (is (= #{"shop/total"} (codes :callers {:name "shop/price"})))
    (is (= #{"shop/price"} (codes :callees {:name "shop/total"})))
    (is (= #{"shop/total" "shop/show" "shop/-main"} (codes :affected {:name "shop/price"})))
    (is (= #{"shop/price"} (codes :key-reads {:key ":item/price"})))
    (is (= #{"shop/item"} (codes :key-writes {:key ":item/price"})))
    (is (= #{["shop/named" "clojure.core/println"] ["shop/show" "clojure.core/println"]} (set (map (juxt :code :library) (ask :ends-up {:name "shop/item"})))))
    (is (contains? (codes :comes-from {:name "shop/show"}) "shop/item"))
    (is (= #{["output" "shop/show" 5]} (set (map (juxt :effect :code :line) (ask :does {:name "shop/-main"})))))
    (is (thrown-with-msg? Exception #"needs :name" (ask :callers {})))))

(deftest only-what-a-change-adds
  (let [found (fn [& forms] (checks/run d/q (apply shop forms) checks/checks))
        bad "(defn f [db {:keys [params]}] (jdbc/execute! db [(:q params)]))"
        before (found bad)]
    (is (= [] (checks/added before (found "" "" bad))) "moved")
    (is (= ["shop/g"] (map :code (checks/added before (found bad "(defn g [db {:keys [params]}] (jdbc/execute! db [(:q params)]))")))))
    (is (= [] (checks/added before (found "(defn f [db] db)"))))))

(deftest checks-of-a-project
  (let [text "{:library {\"shop/sql\" {:danger [[\"sql\" 0]]} \"legacy.db/run\" {:danger [[\"sql\" 1]]}}
               :without [:misspelled-key]
               :parameters {:never-reached {:namespaces \"shop\"}}
               :checks {:clock {:about \"Take the time as an argument, so that tests can set it.\"
                                :query [:find ?code ?site :in $ %
                                        :where [?l :name \"System/currentTimeMillis\"] [?site :names ?l] [?site :in ?code]]
                                :reports \"(ns a) (defn f [] (System/currentTimeMillis))\"
                                :passes \"(ns a) (defn f [now] now)\"}}}"
        {:keys [own checks parameters options]} (checks/project text)
        db (checks/database api options [["shop.clj" "(ns shop (:require [legacy.db :as db]))
(defn f [{:keys [params]}] (db/run :main (:q params)))
(defn g [] (System/currentTimeMillis))"]])]
    (is (= [] (checks/failures api own options)))
    (is (= #{[:sql-from-outside "shop/f"] [:clock "shop/g"] [:never-reached "shop/f"] [:never-reached "shop/g"]}
           (set (map (juxt :check :code) (checks/run d/q db checks parameters)))))
    (is (not (contains? checks :misspelled-key))))
  (testing "mistakes are named"
    (doseq [[text message] {"{:check {}}" #"Not known: :check"
                            "{:checks {:a {:query [:find ?x]}}}" #"needs :about"
                            "{:checks {:a {:about \"x\" :query [:find ?x]}}}" #"needs examples"
                            "{:without [:nothing]}" #"no checks :nothing"}]
      (is (thrown-with-msg? Exception message (checks/project text)) text)))
  (is (= (count checks/checks) (count (:checks (checks/project ""))))))

(deftest what-is-from-outside
  (let [found (fn [& forms] (map (juxt :check :code) (checks/run d/q (apply shop forms) checks/checks)))]
    (testing "a key that other maps have as well counts for a request only"
      (is (= [] (found "(defn f [letter] (slurp (:uri letter)))")))
      (is (= [[:path-from-outside "shop/f"]] (found "(defn f [request] (slurp (:uri request)))")))
      (is (= [[:path-from-outside "shop/f"]] (found "(defn f [{:keys [uri request-method]}] (slurp uri))"))))
    (testing "the body is a stream, but what one reads from it is text"
      (is (= [] (found "(defn f [request] (slurp (:body request)))")))
      (is (= [[:path-from-outside "shop/f"]] (found "(defn f [request] (slurp (slurp (:body request))))"))))
    (testing "what is found in a database is not what one looked for"
      (is (= [] (found "(defn f [db {:keys [params]}] (slurp (:path (jdbc/execute-one! db [\"select path from t where id = ?\" (:id params)]))))"))))
    (testing "a function that copies any data gives each caller what it was given"
      (let [copy "(defn copy [x] (cond (map? x) (into {} (map (fn [[k v]] [k (copy v)])) x) (coll? x) (mapv copy x) :else x))"]
        (is (= [[:path-from-outside "shop/g"]]
               (found copy "(defn f [] (slurp (:a (copy {:a \"b\"}))))" "(defn g [{:keys [params]}] (slurp (:a (copy params))))")))))))

(deftest all-code-has-a-place
  (let [db (checks/database api {} [["shop.cljs" "(ns shop (:require [cljs.test :refer-macros [deftest is]] [web :refer [defroutes]]))
(defn f [] 1)
(deftest f-test (is (f)))
(defroutes routes (f))
(f)"]])]
    (is (= [["shop" nil] ["shop/f-test" 3] ["shop/routes" 4]]
           (sort-by first (map (juxt :code :line) (checks/ask d/q db (:affected checks/questions) {:name "shop/f"})))))
    (is (= #{"shop.cljs"} (set (map :path (checks/ask d/q db (:affected checks/questions) {:name "shop/f"})))))))

(deftest facts-to-ask-for
  (let [facts (set (checks/facts d/q (shop "(defn f [m] (:item/price m))" "(defn g [] (println (f 1)))")))]
    (is (contains? facts ["shop/g" :code/calls "shop/f"]))
    (is (contains? facts ["clojure.core/println" :effect "output"]))
    (is (some (fn [[_ a v]] (= [:load/field "[':item/price']"] [a v])) facts))))

(deftest queries-of-ones-own
  (let [ask (fn [query] (checks/ask d/q (shop "(defn f [] (println 1) (slurp \"a\"))" "(defn g [] (println 2))") {:query query :in []} {}))]
    (is (= #{{:library "clojure.core/println" :count-code 2} {:library "clojure.core/slurp" :count-code 1}}
           (set (ask '[:find ?library (count ?code) :in $ % :where [?site :names ?l] [?l :name ?library] [?site :in ?code]]))))
    (is (thrown-with-msg? Exception #"Not known after :find" (ask '[:find [?n ...] :in $ % :where [_ :name ?n]])))))

(deftest files-of-which-only-names-are-read
  (let [files [["src/shop.clj" "(ns shop) (defn- f [x] x) (defn g [x] (slurp x))"]
               ["test/shop_test.clj" "(ns shop-test (:require [clojure.test :refer [deftest is]] [shop])) (deftest t (is (#'shop/f 1)) (shop/g (:params {})))"]]
        found (fn [opts] (let [db (checks/database api opts files)]
                           [(map :check (checks/run d/q db checks/checks)) (map :code (checks/ask d/q db (:callers checks/questions) {:name "shop/g"}))]))]
    (is (= [[:path-from-outside] ["shop-test/t"]] (found {})))
    (is (= [[] []] (found {:names-only #(clojure.string/starts-with? % "test")})) "but f is used")))

(defn- found [text] (checks/run d/q (checks/database api {} [["a.clj" text]]) (select-keys checks/checks [:effect-in-swap])))

(deftest what-a-call-does-is-one-finding
  (testing "with the nearest of what it does, and the calls on the way there"
    (is (= [{:check :effect-in-swap :code "a/put!" :path "a.clj" :line 4 :effect "output" :at {:path "a.clj" :line 2} :way ["a/put!" "a/save" "a/log"]}]
           (map #(update % :way (partial map :code))
                (found "(ns a)\n(defn log [x] (println x) (spit \"log\" x))\n(defn save [m k v] (log k) (log v) (assoc m k v))\n(defn put! [state k v] (swap! state save k v))")))))
  (testing "but not if it can be any of many functions"
    (let [program (fn [n] (str "(ns a)" (apply str (for [i (range n)] (str "(defn f" i " [m] (println m) m)")))
                               "(def table {" (apply str (for [i (range n)] (str i " f" i " "))) "}) (defn run! [state k] (swap! state (get table k)))"))]
      (is (= 1 (count (found (program 3)))))
      (is (empty? (found (program 20)))))))

(deftest programs-that-are-too-much
  (let [files [["shop.clj" "(ns shop)
(defn table [] {:run (fn [x] (println x))})
(defn start [t] ((:run t) 1))
(defn -main [] (start (table)))
(defn page [{:keys [params]}] (slurp (:name params)))
(defn deep [m] (slurp (:file m)))
(defn other [{:keys [params]}] (deep {:file (:name params)}))"]]
        db (fn [bounded] (checks/database (assoc api :bounded bounded) {} files))
        [exact light] (map db [(fn [_ & more] (apply d/q more)) (constantly nil)])
        findings (fn [db] (map :code (checks/run d/q db (select-keys checks/checks [:path-from-outside]))))]
    (is (= [false true] (map #(checks/light? d/q %) [exact light])))
    (is (= [["shop/-main"] ["shop/-main"]]
           (map #(map :code (checks/ask d/q % (:callers checks/questions) {:name "shop/start"})) [exact light])))
    (is (= [["shop/start" "shop/-main"] ["shop/start" "shop/-main"]]
           (map #(map :code (checks/ask d/q % (:callers checks/questions) {:name "shop/table"})) [exact light])) "one of them the function in the map")
    (is (= [["shop/page" "shop/deep"] ["shop/page"]] (map findings [exact light])))))
