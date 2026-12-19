(ns naranjo.core-test
  (:require [cljs.test :refer [deftest is testing]]
            [naranjo.core :as core]
            [naranjo.cases :as cases]))

(deftest scale-points
  (is (= 10 (count core/questions)))
  (is (= 13 (reduce + (map #(apply max (vals (:points %))) core/questions))) "maximum score")
  (is (= -4 (reduce + (map #(apply min (vals (:points %))) core/questions))) "minimum score")
  (is (= 9 (count core/questions-for-model))))

(deftest category-thresholds
  (is (= :definite (:key (core/category 9))))
  (is (= :probable (:key (core/category 8))))
  (is (= :probable (:key (core/category 5))))
  (is (= :possible (:key (core/category 4))))
  (is (= :possible (:key (core/category 1))))
  (is (= :doubtful (:key (core/category 0))))
  (is (= :doubtful (:key (core/category -3)))))

(deftest teaching-case-q5-flip
  (let [a (core/canonical-answers (cases/case-by-id "statin-rhabdo"))]
    (is (= 7 (core/total-score a)))
    (is (= :probable (:key (core/category (core/total-score a)))))
    (is (= 4 (core/total-score (assoc a 5 :yes))))
    (is (= :possible (:key (core/category (core/total-score (assoc a 5 :yes))))))))

(deftest reference-scores
  (let [expected {"statin-rhabdo" 7 "amox-rash" 7 "digoxin-toxicity" 9 "ppi-headache" -1
                  "acei-cough" 2 "statin-nof1" 5 "nsaid-urticaria" 11 "ccb-dizziness" 4
                  "lithium-tremor" 3 "metformin-diarrhoea" 2 "coamox-dili" 7 "ssri-fatigue" 2}]
    (is (= 12 (count cases/cases)))
    (doseq [c cases/cases]
      (testing (:id c)
        (is (= (expected (:id c)) (core/total-score (core/canonical-answers c))))
        (is (= (set (range 1 11)) (set (keys (:truth c)))))
        (doseq [[_ accepted] (:truth c)]
          (is (seq accepted))
          (is (every? #{:yes :no :unknown} accepted)))))))

(deftest every-answer-is-exercised
  (let [seen (set (for [c cases/cases, n (range 2 11)] [n (first (get-in c [:truth n]))]))]
    (doseq [k [[2 :no] [3 :no] [4 :yes] [4 :no] [5 :yes] [5 :no] [6 :yes] [6 :no]
               [7 :yes] [7 :no] [8 :yes] [9 :yes] [9 :no] [10 :yes] [10 :no]]]
      (is (contains? seen k) (str "missing " k)))))

(deftest normalise-answer
  (is (= :yes (core/normalise-answer "Yes")))
  (is (= :no (core/normalise-answer " NO.")))
  (is (= :unknown (core/normalise-answer "Don't know")))
  (is (= :unknown (core/normalise-answer "not known")))
  (is (nil? (core/normalise-answer "maybe")))
  (is (nil? (core/normalise-answer nil))))

(deftest reference-category-ranges
  (testing "a case whose accepted answers span two categories accepts both"
    (is (= #{:possible :probable} (core/reference-categories (cases/case-by-id "ccb-dizziness")))))
  (testing "a case with equal-point alternatives has one category"
    (is (= #{:probable} (core/reference-categories (cases/case-by-id "statin-rhabdo")))))
  (testing "the canonical category is always included"
    (doseq [c cases/cases]
      (is (contains? (core/reference-categories c)
                     (:key (core/category (core/total-score (core/canonical-answers c)))))
          (:id c)))))
