(ns lesart.clojure.flow-test
  "What values reach in small Clojure programs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [datahike.db :as db]
            [lesart.clojure.flow :as flow]
            [lesart.clojure.rules :as rules]))

(def ^:private models
  [["db.clj" "(ns db (:require [lesart.model :as m]))
              (defn param [request] (m/from-outside))
              (defn run! [conn sql & more] (m/sink :sql sql))
              (defn quoted [x] (m/clean :sql x))"]])

(defn- database [opts files]
  (d/db-with (db/empty-db rules/schema {:schema-flexibility :read :keep-history? false})
             (rules/transaction (flow/program (merge {:models models} opts) files))))

(defn- program [lines] [["m.clj" (str "(ns m (:require [db] [clojure.string :as str]))\n" (str/join "\n" lines))]])

(defn- edges
  "Who calls whom in the namespace `m`."
  [& lines]
  (into (sorted-set) (comp (filter #(every? (fn [n] (str/starts-with? n "m/")) %)) (map (fn [names] (mapv #(subs % 2) names))))
        (d/q '[:find ?a ?b :in $ % :where (edge ?x ?y) [?x :name ?a] [?y :name ?b]] (database {} (program lines)) rules/rules)))

(defn- findings
  "The functions in which text from outside gets into a query."
  [& lines]
  (into (sorted-set) (map (fn [[f]] (subs f 2)))
        (d/q '[:find ?f :in $ % :where (finding ?x _ _) [?x :name ?f]] (database {} (program lines)) rules/rules)))

(defn- reaches?
  "Whether `x`, from outside, gets into a query in `forms`."
  [& forms]
  (= #{"f"} (apply findings (concat ["(defn f [r] (let [x (db/param r)]"] forms ["))"]))))

(deftest who-calls-whom
  (is (= #{["f" "g"]} (edges "(defn g [x] x)" "(defn f [x] (g x))")))
  (testing "functions that are values"
    (is (= #{["f" "g"]}
           (edges "(defn g [x] x)" "(defn f [xs] (map g xs))")
           (edges "(defn g [x] x)" "(defn f [xs] (map #(g %) xs))")
           (edges "(defn g [x] x)" "(defn f [xs] ((comp inc g) 1))")
           (edges "(defn g [x] x)" "(defn f [xs] ((partial g 1)))")
           (edges "(defn g [x] x)" "(defn f [xs] (apply g xs))")
           (edges "(defn g [x] x)" "(defn f [xs] (into [] (comp (filter odd?) (map g)) xs))")
           (edges "(defn g [x] x)" "(defn f [m] (update m :a g))")
           (edges "(defn g [x] x)" "(defn f [a] (swap! a g))")
           (edges "(defn g [x] x)" "(def table {:a g})" "(defn f [] ((:a table) 1))")
           (edges "(defn g [x] x)" "(def table {:a g})" "(defn f [k] ((get table k) 1))")
           (edges "(defn g [x] x)" "(defn f [xs] (reduce (fn [a x] (g x)) nil xs))")
           (edges "(defn g [x] x)" "(defn f [x] (-> x inc g))")
           (edges "(defn g [x] x)" "(defn f [x] (let [{:keys [h]} {:h g}] (h 1)))"))))
  (testing "a function given to another one"
    (is (= #{["f" "h"] ["h" "g"]} (edges "(defn g [x] x)" "(defn h [k] (k 1))" "(defn f [] (h g))"))))
  (testing "arities by themselves"
    (is (= #{["f" "h"] ["h" "g"]} (edges "(defn g [x] x)" "(defn h ([] nil) ([k] (k 1)))" "(defn f [] (h g))"))))
  (testing "protocols and multimethods"
    (is (= #{["f" "R"] ["R" "g"]} (edges "(defn g [x] x)" "(defprotocol P (p [this]))" "(defrecord R [a] P (p [_] (g a)))" "(defn f [x] (p x))")))
    (is (= #{["f" "p"] ["p" "g"]} (edges "(defn g [x] x)" "(defmulti p :kind)" "(defmethod p :a [x] (g x))" "(defn f [x] (p x))"))))
  (testing "recursion"
    (is (= #{["f" "g"] ["g" "g"]} (edges "(defn g [n] (if (pos? n) (g (dec n)) n))" "(defn f [] (g 1))")))))

(deftest values-that-move
  (is (reaches? "(db/run! nil x)"))
  (is (not (reaches? "(db/run! nil \"select 1\" x)")))
  (testing "in text"
    (is (reaches? "(db/run! nil (str \"select \" x))"))
    (is (reaches? "(db/run! nil (str/join \",\" [1 x]))"))
    (is (reaches? "(->> [x] (map str/trim) (str/join \",\") (str \"select \") (db/run! nil))"))
    (is (not (reaches? "(db/run! nil (str (count x)))"))))
  (testing "in maps, by key"
    (is (reaches? "(db/run! nil (:a {:a x :b 1}))"))
    (is (not (reaches? "(db/run! nil (:b {:a x :b \"q\"}))")))
    (is (reaches? "(let [{:keys [a]} (assoc {:b 1} :a x)] (db/run! nil a))"))
    (is (reaches? "(db/run! nil (get-in {:a {:b x}} [:a :b]))"))
    (is (reaches? "(db/run! nil (get-in (assoc-in {} [:a :b] x) [:a :b]))"))
    (is (not (reaches? "(db/run! nil (get-in (assoc-in {} [:a :b] x) [:a :c]))")))
    (is (reaches? "(doseq [[k v] {:a x}] (db/run! nil v))"))
    (is (not (reaches? "(doseq [[k v] {:a x}] (db/run! nil k))")))
    (is (reaches? "(db/run! nil (:a (merge {:a x} {:b 2})))"))
    (is (reaches? "(db/run! nil (:a (into {} [[:a x]])))")))
  (testing "maps do not change, so what `assoc` replaces is gone"
    (is (not (reaches? "(db/run! nil (:a (assoc {:a x} :a \"q\")))")))
    (is (not (reaches? "(db/run! nil (:a (dissoc {:a x} :a)))")))
    (is (not (reaches? "(db/run! nil (:a (select-keys {:a x :b 1} [:b])))")))
    (is (not (reaches? "(let [m {:a \"q\"}] (assoc m :a x) (db/run! nil (:a m)))"))))
  (testing "in sequences"
    (is (reaches? "(db/run! nil (first (filter some? [x])))"))
    (is (reaches? "(let [[a & more] [1 x]] (db/run! nil (first more)))"))
    (is (not (reaches? "(let [[a b] [1 x]] (db/run! nil a))")))
    (is (reaches? "(db/run! nil (reduce str \"\" [x]))"))
    (is (reaches? "(db/run! nil (reduce (fn [a b] (str a b)) \"\" [x]))"))
    (is (reaches? "(db/run! nil (loop [a \"\" [y & ys] [x]] (if y (recur (str a y) ys) a)))"))
    (is (reaches? "(db/run! nil (transduce (map str/trim) str \"\" [x]))")))
  (testing "in state"
    (is (reaches? "(let [a (atom {})] (swap! a assoc :b x) (db/run! nil (:b @a)))"))
    (is (reaches? "(let [a (atom nil)] (reset! a x) (db/run! nil @a))"))
    (is (reaches? "(db/run! nil @(future (str x)))"))))

(deftest values-between-functions
  (testing "for each call by itself"
    (is (= #{"f"} (findings "(defn q [x] (str \"select \" x))" "(defn f [r] (db/run! nil (q (db/param r))))" "(defn g [r] (q (db/param r)) (db/run! nil (q \"fixed\")))"))))
  (is (= #{"save"} (findings "(defn save [x] (db/run! nil x))" "(defn f [r] (save (db/param r)))")))
  (is (= #{"g"} (findings "(def state (atom {}))" "(defn f [r] (swap! state assoc :last (db/param r)))" "(defn g [] (db/run! nil (:last @state)))")))
  (testing "in records"
    (is (= #{"R"} (findings "(defprotocol P (p [this]))" "(defrecord R [a] P (p [_] (db/run! nil a)))" "(defn f [r] (p (->R (db/param r))))"
                            "(defn g [r] (p (R. \"q\")))")))
    (is (= #{} (findings "(defprotocol P (p [this]))" "(defrecord R [a b] P (p [_] (db/run! nil a)))" "(defn f [r] (p (->R \"q\" (db/param r))))"))))
  (testing "what a Ring request has"
    (is (= #{"f"} (findings "(defn f [{:keys [params]}] (db/run! nil (str \"select \" (:id params))))")))
    (is (= #{} (findings "(defn f [{:keys [id]}] (db/run! nil (str \"select \" id)))")))))

(deftest values-that-were-checked
  (is (not (reaches? "(db/run! nil (db/quoted x))")))
  (is (not (reaches? "(when (re-matches #\"[a-z]+\" x) (db/run! nil x))")))
  (is (reaches? "(when-not (re-matches #\"[a-z]+\" x) (db/run! nil x))"))
  (is (not (reaches? "(when (re-matches #\"[a-z]+\" (or x \"\")) (db/run! nil x))")))
  (is (not (reaches? "(when (#{\"a\" \"b\"} x) (db/run! nil x))")))
  (is (not (reaches? "(when-not (contains? #{\"a\"} x) (throw (ex-info \"no\" {})))" "(db/run! nil x)")))
  (is (not (reaches? "(case x \"a\" (db/run! nil x) nil)")))
  (is (not (reaches? "(db/run! nil (parse-long x))")))
  (is (reaches? "(if (= x y) (db/run! nil x) nil)")))

(deftest macros
  (let [call (fn [opts] (d/q '[:find ?b . :in $ % :where [?a :name "m/f"] (edge ?a ?y) [?y :name ?b]]
                             (database opts (program ["(defmacro with-it [[n init] & body] nil)" "(defn g [x] x)" "(defn f [x] (with-it [h g] (h 1)))"])) rules/rules))]
    (testing "that nobody expands"
      (is (= "m/g" (call {}))))
    (testing "that somebody who has loaded them expands"
      (is (= "m/g" (call {:expand (fn [_ [head [n init] & body]] (when (= 'with-it head) `(let* [~n ~init] ~@body)))})))
      (is (nil? (call {:expand (fn [_ [head]] (when (= 'with-it head) '(do nil)))}))))))

(deftest places-in-files
  (is (= #{[3 "m/f"]}
         (d/q '[:find ?l ?n :in $ % :where (finding ?x ?s _) [?s :line ?l] [?x :name ?n]]
              (database {} (program ["(defn f [r]" "  (db/run! nil (db/param r)))"])) rules/rules))))

(deftest patterns-that-check
  (testing "a pattern that lets anything through checks nothing"
    (is (reaches? "(when (re-matches #\"a.*\" x) (db/run! nil x))"))
    (is (reaches? "(when (re-matches #\"[^/]+\" x) (db/run! nil x))"))
    (is (not (reaches? "(when (re-matches #\"[a-z.]+\\.txt\" x) (db/run! nil x))"))))
  (testing "what a pattern found"
    (is (not (reaches? "(when-let [[_ y] (re-matches #\"/([a-z]+)\" x)] (db/run! nil y))")))
    (is (reaches? "(when-let [[_ y] (re-matches #\"/(.+)\" x)] (db/run! nil y))"))))
