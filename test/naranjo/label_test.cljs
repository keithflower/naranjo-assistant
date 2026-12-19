(ns naranjo.label-test
  (:require [cljs.test :refer [deftest is]]
            [naranjo.label :as label]))

(def lipitor
  {:openfda {:brand_name ["LIPITOR"] :generic_name ["ATORVASTATIN CALCIUM"]}
   :set_id "abc-123"
   :effective_time "20240315"
   :warnings_and_cautions ["5.1 Myopathy and Rhabdomyolysis Atorvastatin may cause myopathy and rhabdomyolysis. Acute kidney injury secondary to myoglobinuria has been reported."]
   :adverse_reactions ["The most common adverse reactions were nasopharyngitis, arthralgia, diarrhea, pain in extremity."]
   :drug_interactions ["Clarithromycin: increased risk of myopathy."]})

(deftest search-and-q1
  (let [s (label/search-label lipitor ["rhabdomyolysis"])]
    (is (= :yes (:answer (label/q1-from-label s))))
    (is (= :warnings_and_cautions (:section (first (:hits s)))))
    (is (re-find #"^…?Myopathy and Rhabdomyolysis|5\.1 Myopathy" (:snippet (first (:hits s)))) "section number not split"))
  (is (= :yes (:answer (label/q1-from-label (label/search-label lipitor ["diarrhoea"])))) "British spelling")
  (is (= :yes (:answer (label/q1-from-label (label/search-label lipitor ["Myalgia" "pain in extremity"])))))
  (is (= :unknown (:answer (label/q1-from-label (label/search-label lipitor ["alopecia"])))))
  (is (re-find #"interactions"
               (:note (label/q1-from-label (label/search-label {:drug_interactions ["Clarithromycin: increased risk of myopathy."]} ["myopathy"]))))))

(deftest plurals-and-regex-safety
  (is (seq (:hits (label/search-label {:adverse_reactions ["Rashes and itching."]} ["rash"]))))
  (is (empty? (:hits (label/search-label {:adverse_reactions ["Rash."]} ["(rash"])))))

(deftest summary
  (is (= {:brand "LIPITOR" :generic "ATORVASTATIN CALCIUM" :effective "2024-03-15"
          :dailymed "https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=abc-123"}
         (label/label-summary lipitor))))

(deftest pick-best-avoids-combination-products
  (let [combo {:openfda {:generic_name ["AMLODIPINE AND ATORVASTATIN"]} :adverse_reactions ["x"]}
        single {:openfda {:generic_name ["ATORVASTATIN CALCIUM"]} :adverse_reactions ["x"]}]
    (is (= single (label/pick-best [combo single] "atorvastatin")))
    (is (= combo (label/pick-best [single combo] "amlodipine and atorvastatin")))))
