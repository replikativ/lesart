(ns lesart.clojure.checks-test
  (:require [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [datahike.db :as db]
            [lesart.clojure.checks :as checks]
            [lesart.clojure.rules :as rules]))

(def api {:q d/q :db-with d/db-with :empty (db/empty-db rules/schema {:schema-flexibility :read :keep-history? false})})

(deftest the-checks-do-what-their-examples-say
  (is (= [] (checks/failures api checks/checks))))
