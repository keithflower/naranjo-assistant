(ns naranjo.label-test
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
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

(deftest drug-lists
  (is (= ["influenza vaccine" "yellow fever vaccine" "tetanus vaccine"]
         (label/split-drugs "influenza vaccine, yellow fever vaccine; tetanus vaccine")))
  (is (= ["amoxicillin and clavulanate"] (label/split-drugs "amoxicillin and clavulanate")) "combinations stay whole")
  (is (= ["sacubitril/valsartan" "furosemide"] (label/split-drugs "sacubitril/valsartan + furosemide")))
  (is (= [] (label/split-drugs " , ")))
  (is (= "influenza vaccine" (label/normalise-drug-name "flu vaccine")))
  (is (= "zoster vaccine" (label/normalise-drug-name "shingles vaccine")))
  (is (= "fluoxetine" (label/normalise-drug-name "fluoxetine")) "flu only as a whole word"))

(defn- flu [brand generic text]
  {:openfda {:brand_name [brand] :generic_name [generic]} :set_id (str brand "-id")
   :warnings_and_cautions [text] :adverse_reactions ["Injection site pain, myalgia, headache."]})

(deftest classes-of-products
  (let [fz (flu "Fluzone High-Dose" "INFLUENZA A VIRUS A/VICTORIA/4897/2022 ANTIGEN" "5.1 Guillain-Barre Syndrome: the risk of GBS has been examined.")
        fz2 (assoc-in fz [:set_id] "other-fluzone-id")
        fx (flu "Fluarix" "INFLUENZA A VIRUS A/WISCONSIN/67/2022 ANTIGEN" "5.1 Guillain-Barre Syndrome: if GBS has occurred within 6 weeks…")
        fm (flu "FluMist" "INFLUENZA VACCINE LIVE INTRANASAL" "5.2 Wheezing in young children.")
        c (label/class-of [fz fx fz2 fm] "influenza vaccine")]
    (is (= :class (:mode c)))
    (is (= ["Fluzone High-Dose" "Fluarix" "FluMist"] (map #(get-in % [:openfda :brand_name 0]) (:labels c))) "one label per product, in order")
    (let [res (label/search-labels (:labels c) ["Guillain-Barre syndrome" "GBS"])
          d (label/q1-from-labels res "influenza vaccine")]
      (is (= :yes (:answer d)))
      (is (re-find #"2 of 3" (:note d)))
      (is (re-find #"Fluzone High-Dose, Fluarix" (:note d))))
    (let [d (label/q1-from-labels (label/search-labels (:labels c) ["alopecia"]) "influenza vaccine")]
      (is (= :unknown (:answer d)))
      (is (re-find #"any of 3" (:note d)))))
  (testing "several makers of one drug is still a single product"
    (let [generic {:openfda {:brand_name ["Atorvastatin Calcium"] :generic_name ["ATORVASTATIN CALCIUM"]} :adverse_reactions ["x"]}
          c (label/class-of [lipitor generic] "atorvastatin")]
      (is (= :single (:mode c)))
      (is (= 1 (count (:labels c))))
      (is (= :yes (:answer (label/q1-from-labels (label/search-labels (:labels c) ["rhabdomyolysis"]) "atorvastatin"))))))
  (testing "combination products are left out unless asked for"
    (let [combo {:openfda {:generic_name ["AMLODIPINE AND ATORVASTATIN"]} :adverse_reactions ["x"]}]
      (is (= :single (:mode (label/class-of [lipitor combo] "atorvastatin"))))))
  (is (= "https://dailymed.nlm.nih.gov/dailymed/search.cfm?query=tetanus+vaccine" (label/dailymed-search-url " tetanus vaccine "))))

(deftest combinations
  (is (label/combination-name? "AMLODIPINE AND ATORVASTATIN"))
  (is (label/combination-name? "sacubitril/valsartan"))
  (is (not (label/combination-name? "INFLUENZA A VIRUS A/VICTORIA/4897/2022 IVR-238 (H1N1) ANTIGEN")))
  (is (not (label/combination-name? "ATORVASTATIN CALCIUM"))))

(deftest accents-and-hyphens
  (let [l {:warnings_and_cautions ["5.1 Guillain-Barré Syndrome (GBS) If GBS has occurred within 6 weeks…"]}]
    (doseq [t ["Guillain-Barre syndrome" "guillain barre syndrome" "Guillain-Barré syndrome" "GBS"]]
      (is (seq (:hits (label/search-label l [t]))) t))
    (is (re-find #"Barré" (:snippet (first (:hits (label/search-label l ["guillain barre"]))))) "snippet keeps the accent")))

(defn- dm [brand generic title text]
  {:openfda {:brand_name [brand] :generic_name [generic]} :title title :set_id (str brand "-id")
   :warnings_and_cautions [text]})

(def vaccine-file
  [(dm "Fluzone High-Dose" "Influenza Vaccine" "FLUZONE HIGH-DOSE (influenza vaccine) injection [Sanofi]" "5.1 Guillain-Barré Syndrome")
   (dm "Fluarix" "Influenza Vaccine" "FLUARIX (influenza vaccine) injection [GSK]" "5.1 Guillain-Barré Syndrome")
   (dm "TENIVAC" "Tetanus and Diphtheria Toxoids Adsorbed" "TENIVAC (tetanus and diphtheria toxoids adsorbed) injection" "5.2 GBS")
   (dm "BOOSTRIX" "Tetanus Toxoid, Reduced Diphtheria Toxoid and Acellular Pertussis Vaccine, Adsorbed" "BOOSTRIX (tetanus toxoid…) injection" "5.3 Syncope")
   (dm "SHINGRIX" "Zoster Vaccine Recombinant, Adjuvanted" "SHINGRIX (zoster vaccine recombinant, adjuvanted) kit" "5.2 GBS")
   (dm "YF-VAX" "Yellow Fever Vaccine" "YF-VAX (yellow fever vaccine) injection" "5.2 GBS")])

(deftest vaccine-file-search
  (let [names #(set (map (fn [l] (get-in l [:openfda :brand_name 0])) %))]
    (is (= #{"Fluzone High-Dose" "Fluarix"} (names (label/search-index vaccine-file "influenza vaccine"))))
    (is (= #{"Fluzone High-Dose" "Fluarix"} (names (label/search-index vaccine-file "flu vaccine"))))
    (is (= #{"TENIVAC" "BOOSTRIX"} (names (label/search-index vaccine-file "tetanus vaccine"))) "drops 'vaccine' at the end")
    (is (= #{"SHINGRIX"} (names (label/search-index vaccine-file "Shingrix"))))
    (is (= #{"SHINGRIX"} (names (label/search-index vaccine-file "shingles vaccine"))))
    (is (= #{"YF-VAX"} (names (label/search-index vaccine-file "yellow fever vaccine"))))
    (is (empty? (label/search-index vaccine-file "atorvastatin")))
    (is (empty? (label/search-index vaccine-file ""))))
  (testing "same generic name, different brands: a class"
    (is (= :class (:mode (label/class-of (label/search-index vaccine-file "influenza vaccine") "influenza vaccine")))))
  (testing "one brand: single"
    (is (= :single (:mode (label/class-of (label/search-index vaccine-file "shingrix") "shingrix")))))
  (is (label/vaccine-name? "tetanus vaccine"))
  (is (label/vaccine-name? "Tetanus toxoid"))
  (is (not (label/vaccine-name? "atorvastatin"))))

(deftest q5-reference-text
  (is (nil? (label/q5-context [] "GBS")))
  (is (nil? (label/q5-context [{:drug "x" :decision {:answer :unknown}}] "GBS")))
  (is (= "The FDA labels of yellow fever vaccine and tetanus vaccine, also given, list \"Guillain-Barre syndrome\" (or a closely related term). A product given at the same time whose label lists this event can be an alternative cause."
         (label/q5-context [{:drug "yellow fever vaccine" :decision {:answer :yes}}
                            {:drug "tetanus vaccine" :decision {:answer :yes}}] "Guillain-Barre syndrome")))
  (is (str/includes? (label/q5-context [{:drug "ibuprofen" :decision {:answer :yes}}] "rash") "label of ibuprofen, also given, lists")))
