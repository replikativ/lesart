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
    (is (= [{:check :effect-in-swap :code "a/put!" :path "a.clj" :line 4 :effect "io" :at {:path "a.clj" :line 2} :way ["a/put!" "a/save" "a/log"]}]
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
        [exact light] (map db [(fn [_ & more] (apply d/q more)) (fn [limit & more] (when (< 60000000 limit) (apply d/q more)))])
        findings (fn [db] (map :code (checks/run d/q db (select-keys checks/checks [:path-from-outside]))))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"too much" (db (constantly nil))))
    (is (= [false true] (map #(checks/light? d/q %) [exact light])))
    (is (= [["shop/-main"] ["shop/-main"]]
           (map #(map :code (checks/ask d/q % (:callers checks/questions) {:name "shop/start"})) [exact light])))
    (is (= [["shop/start" "shop/-main"] ["shop/start" "shop/-main"]]
           (map #(map :code (checks/ask d/q % (:callers checks/questions) {:name "shop/table"})) [exact light])) "one of them the function in the map")
    (is (= [["shop/page" "shop/deep"] ["shop/page"]] (map findings [exact light])))))

(defn- report [& texts]
  (map (juxt :check :code :path :line)
       (checks/run d/q (checks/database api {} (map-indexed (fn [i t] (if (vector? t) t [(str "f" i ".clj") t])) texts)) checks/checks)))

(def ^:private bad "(ns b (:require [next.jdbc :as jdbc])) (defn show [db {:keys [params]}] (jdbc/execute! db [(str \"x\" (:id params))]))")

(deftest a-key-that-is-read-once
  (let [found (fn [& forms] (map :code (checks/run d/q (apply shop forms) (select-keys checks/checks [:misspelled-key]))))
        make "(defn make [] {:address 1})" once "(defn f [] (:adress (make)))"]
    (is (= ["shop/f"] (found make once)))
    (is (= [] (found make once "(defn g [] (:adress (make)))")) "twice is no slip")
    (is (= [] (found make once "(defn g [] {:adress 2})")))))

(deftest one-file-does-not-stop-the-others
  (doseq [text ["(ns c (:refer-clojure :exclude map))" "(ns c (:refer-clojure :only 5 :rename 5))" "(ns c (:refer-clojure :exclude [[a]]))"
                "(ns c) (lesart.model/sink x y) (lesart.model/effect x)" "(ns c) (let [{:keys x} 1])" "(ns c) (let a 1)"
                "(ns c (:require [schema.core :as s])) (s/defrecord Foo [a :- [s/Int] b :- s/Str])"
                (str "(ns c) " (apply str (repeat 1000 "(do ")) (apply str (repeat 1000 ")")))
                (str "(ns c) " (apply str (repeat 12 "`")) "(a b c d e f)")]]
    (is (= [[:sql-from-outside "b/show" "f1.clj" 1]] (filter (comp #{:sql-from-outside} first) (report text bad))) text)))

(deftest what-is-not-read-is-said
  (let [unread (fn [text & [opts]] (map (juxt :path :line) (checks/unread d/q (checks/database api (or opts {}) [["a.clj" text]]))))]
    (is (= [["a.clj" 3]] (unread "(ns a)\n(defn f [] 1)\n)\n(defn g [] 2)")))
    (is (= [["a.clj" 2]] (unread "(ns a)\n(defn f [] #foo.Bar{})\n(defn g [] 2)")))
    (is (= [["a.clj" 2]] (unread "(ns a)\n(let a 1)")))
    (is (= [] (unread "(ns a)\n(defn f [] 1)")))
    (testing "nothing is lost if a macro cannot be expanded"
      (is (= [] (unread "(ns a) (defmacro m [x] x) (defn f [] (m 1))" {:expand (fn [_ _] (throw (AssertionError. "not loaded")))}))))))

(deftest a-place-is-in-its-own-file
  (is (= [[:sql-from-outside "b/show" "src/b.clj" 1]]
         (report ["src/b.clj" bad] ["src/b.cljs" "(ns b)\n(defn show [x] x)"])))
  (is (= [[:effect-in-swap "a" "src/a.clj" 3]]
         (report ["src/a.clj" "(ns a)\n(def st (atom 1))\n(swap! st (fn [x] (println x) x))"] ["src/a.cljs" "(ns a)"]))
      "also what is in no definition"))

(deftest a-go-block-in-a-function-in-a-go-block
  (is (= [] (report "(ns a (:require [clojure.core.async :as async])) (defn all [cs] (async/go (mapv (fn [c] (async/go (async/<! c))) cs)))"
                    "(ns b (:require [clojure.core.async :as async])) (defn h [f c] (async/go (f (async/<! c)))) (defn k [c] (async/go (h inc c)))"))))

(deftest ways-to-write-the-same
  (doseq [body ["(as-> params {:keys [id] :as m} (assoc m :x id) (jdbc/execute! db [(str (:x m))]))"
                "(let [s (.createStatement db)] (java.sql.Statement/.executeQuery s (:q params)))"
                "(apply sh \"sh\" \"-c\" (:q params) [])" "(apply sh [\"sh\" \"-c\" (:q params)])"]]
    (is (= 1 (count (report (str "(ns a (:require [next.jdbc :as jdbc] [clojure.java.shell :refer [sh]])) (defn show [db {:keys [params]}] " body ")")))) body))
  (testing "with types"
    (is (= [:sql-from-outside]
           (map first (report "(ns a (:require [next.jdbc :as jdbc] [schema.core :as s])) (s/defn show :- s/Str \"Shows.\" [db :- s/Any {:keys [params]} :- s/Any] (jdbc/execute! db [(str (:id params))]))"))))))

(deftest pages
  (let [page (fn [space body] (map first (report (str "(ns a (:require [" space " :as h])) (defn show [{:keys [params]}] {:body " body "})"))))]
    (is (= [:html-from-outside] (page "hiccup.core" "(h/html [:body [:b (:q params)]])")))
    (is (= [] (page "hiccup.core" "(h/html [:body [:input {:value (:q params)}]])")) "attributes are escaped")
    (is (= [:html-from-outside] (page "hiccup.core" "(h/html (into [:ul] (map (fn [x] [:li {:class 1} x]) (:q params))))")))
    (is (= [] (page "hiccup.core" "(h/html [:body [:b (h/h (:q params))]])")))
    (is (= [] (page "hiccup2.core" "(str (h/html [:body [:b (:q params)]]))")))))

(deftest who-uses-what
  (is (= [] (report "(ns a) (def ^:private sch {:a 1}) (defn ^{:schema sch} f [x] x)")) "in metadata")
  (is (= [] (report "(ns a (:require [schema.core :as s])) (def ^:private Shop {:id s/Int}) (s/defn f :- Shop [x :- Shop] x)")) "in types")
  (is (= [[:unused-private "a/b" "f0.clj" 1]] (report "(ns a) (declare c b) (defn- b [] 1) (defn c [] 1)")) "to declare is not to use")
  (is (= ["a.core/two"]
         (map :code (checks/run d/q (checks/database api {} [["w.clj" "(ns a.web) (defn page [] 1)"]
                                                             ["c.clj" "(ns a.core (:require [a.web :as w])) (let [x 1] (defn one [] 1) (defn two [] (w/page)))"]])
                                (select-keys checks/checks [:forbidden-dependency]) {:forbidden-dependency {:layers [["a.core" "a.web"]]}})))))

(deftest functions-that-call-each-other-many-times
  (let [calls (fn [n] (apply str (repeat 80 (str "(f" n " g)"))))
        text (str "(ns a) (defn f0 [g] (g)) " (apply str (for [i (range 1 5)] (str "(defn f" i " [g] (g) " (calls (dec i)) ")"))))]
    (is (vector? (checks/run d/q (checks/database api {} [["a.clj" text]]) checks/checks)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"too much" (checks/database api {:most 100000} [["a.clj" text]])))))

(deftest what-a-change-adds
  (let [run (fn [path text] (checks/run d/q (checks/database api {} [[path text]]) checks/checks))
        text (fn [drop-it] (str "(ns w (:require [clojure.java.io :as io])) (defn drop-it [q] " drop-it ") (defn store [{:keys [params]}] (let [p (:p params)] (drop-it p) (slurp p)))"))
        before (run "src/w.clj" (text "q"))]
    (is (= 1 (count before)))
    (is (= [] (checks/added before (run "src/w.cljc" (str "\n\n" (text "q"))))) "a file that moved, and lines")
    (is (= 1 (count (checks/added before (run "src/w.clj" (text "(io/delete-file q)"))))) "the same place leads to more harm")
    (is (= [] (checks/added (run "src/w.clj" (text "(io/delete-file q)")) before)))))

(deftest the-order-of-files-does-not-count
  (let [run (fn [path] (checks/run d/q (checks/database api {} (sort [["g.clj" "(ns g (:require [i :as i] [w :as w])) (defn both [x] (w/out x) (i/io x) x) (defn go [st] (swap! st both))"]
                                                                      ["w.clj" "(ns w) (defn out [x] (println x))"] [path "(ns i) (defn io [x] (spit x x))"]]))
                                   checks/checks))]
    (is (= 1 (count (run "i.clj"))))
    (is (= [] (checks/added (run "i.clj") (run "x/i.clj")) (checks/added (run "x/i.clj") (run "i.clj"))))))

(deftest for-another-platform
  (let [names (fn [platform path] (set (map first (d/q '[:find ?n :where [?c :line _] [?c :path _] [?c :name ?n]]
                                                       (checks/database api {:platform platform} [[path "(ns a) #?(:bb (defn for-bb [] 1) :clj (defn for-clj [] 1) :cljs (defn for-cljs [] 1))"]])))))]
    (is (= [#{"a/for-clj"} #{"a/for-bb"} #{"a/for-cljs"}] (map #(names % "a.cljc") [nil :bb :cljs])))))

(deftest a-project-with-mistakes
  (doseq [text ["{:library 1}" "{:library {:a {}}}" "{:library {\"a/b\" {:danger 1}}}" "{:library {\"a/b\" {:dangers []}}}" "{:outside \"params\"}" "{:platform :jvm}"
                "{:parameters {:forbidden-dependency 1}}" "{:parameters {:forbidden-dependency {:layers 5}}}" "{:parameters {:never-reached {:namespaces [\"a\"]}}}" "{:without 1}" "{:checks [1]}" "{} {:checks 5}" "[]"
                "{:checks {:effect-in-swap {:about \"x\" :query [:find ?code :where [?code :name _]] :reports \"(ns a)\" :passes \"\"}}}"]]
    (is (thrown? clojure.lang.ExceptionInfo (checks/project text)) text))
  (is (= checks/checks (:checks (checks/project "; nothing yet")) (:checks (checks/project "")) (:checks (checks/project nil))))
  (is (= {:library {"a/b" {:danger [["sql" 1]] :effect [:io]}} :outside #{:q}} (:options (checks/project "{:library {\"a/b\" {:danger [[\"sql\" 1]] :effect [:io]}} :outside #{:q}}")))))

(deftest a-rule-that-is-not-there
  (let [db (checks/database api {} [["a.clj" "(ns a) (defn f [] 1) (defn g [] (f))"]])
        ask (fn [clause] (map :code (checks/ask d/q db {:query [:find '?code :in '$ '% :where '[?f :name "a/f"] clause]} {})))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no rule reachs, but .*reaches" (ask '(or (and [?code :name "a/g"] (reachs ?code ?f)) [?code :private true]))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no rule reachs"
                          (checks/ask d/q db {:query '[:find ?code :in $ % :where (mine ?code)] :rules '[[(mine ?a) (reachs ?a ?b)]]} {})))
    (is (= ["a/g"] (ask '($ reaches ?code ?f)) (ask '(or-join [?code ?f] (reaches ?code ?f)))))))

(deftest a-check-runs-at-once
  (is (vector? (checks/run d/q (checks/database api {} [["a.clj" "(ns a)"]]) checks/checks))))
