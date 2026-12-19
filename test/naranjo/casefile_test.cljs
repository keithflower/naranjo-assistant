(ns naranjo.casefile-test
  (:require [cljs.test :refer [deftest is testing]]
            [naranjo.casefile :as cf]))

(def json-ok
  "[{\"id\": \"c1\", \"drug\": \"amoxicillin\", \"event\": \"rash\", \"narrative\": \"A rash appeared.\",
     \"truth\": {\"q2\": \"yes\", \"q3\": \"Yes\", \"q4\": \"unknown\", \"q5\": [\"unknown\", \"no\"],
               \"q6\": \"unknown\", \"q7\": \"unknown\", \"q8\": \"unknown\", \"q9\": \"no\", \"q10\": \"Don't know\"}}]")

(deftest reads-json
  (let [{:keys [cases error]} (cf/parse-case-file json-ok "mine.json")]
    (is (nil? error))
    (is (= 1 (count cases)))
    (is (= [:yes] (get-in (first cases) [:truth 3])) "answers are normalised")
    (is (= [:unknown :no] (get-in (first cases) [:truth 5])))
    (is (= [:unknown] (get-in (first cases) [:truth 10])))
    (is (= [:unknown] (get-in (first cases) [:truth 1])) "Q1 defaults to Don't know")))

(deftest reads-edn
  (let [{:keys [cases error]} (cf/parse-case-file "[{:id \"e1\" :narrative \"x\" :truth {2 [:yes] 3 [:no] 4 [:unknown] 5 [:yes] 6 [:unknown] 7 [:unknown] 8 [:unknown] 9 [:unknown] 10 [:yes]}}]" "cases.edn")]
    (is (nil? error))
    (is (= [:no] (get-in (first cases) [:truth 3])))))

(deftest reports-problems
  (testing "missing reference answers"
    (is (re-find #"no reference answer for Q3" (:error (cf/parse-case-file "[{\"id\": \"c\", \"narrative\": \"x\", \"truth\": {\"q2\": \"yes\"}}]" "a.json")))))
  (testing "missing narrative"
    (is (re-find #"no narrative" (:error (cf/parse-case-file "[{\"id\": \"c\", \"truth\": {}}]" "a.json")))))
  (testing "unreadable file"
    (is (re-find #"Couldn't read" (:error (cf/parse-case-file "{nope" "a.json")))))
  (testing "empty"
    (is (= "No cases found in the file." (:error (cf/parse-case-file "[]" "a.json"))))))
