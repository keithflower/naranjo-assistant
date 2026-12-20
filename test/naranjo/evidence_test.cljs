(ns naranjo.evidence-test
  (:require [cljs.test :refer [deftest is]]
            [clojure.string :as str]
            [naranjo.evidence :as ev]))

(deftest terms
  (is (= ["rash" "urticaria" "hives" "exanthem"]
         (ev/event-terms-for-search "Rash" ["rash" "urticaria" " " "hives" "exanthem" "erythema"]))))

(deftest pubmed
  (let [t (ev/pubmed-term "flu vaccine" ["guillain-barre syndrome" "gbs"])]
    (is (= "(influenza vaccine) AND ((guillain-barre syndrome) OR (gbs)) AND case reports[pt]" t))
    (is (str/starts-with? (ev/pubmed-count-url t) "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi?db=pubmed&retmode=json&retmax=0&term=(influenza%20vaccine)%20AND"))
    (is (str/starts-with? (ev/pubmed-search-url t) "https://pubmed.ncbi.nlm.nih.gov/?term=")))
  (is (= 42 (ev/pubmed-count {:esearchresult {:count "42"}})))
  (is (nil? (ev/pubmed-count {:error "x"}))))

(deftest faers
  (let [u (ev/faers-count-url "atorvastatin" ["rhabdomyolysis" "muscle injury"])]
    (is (str/includes? u "patient.drug.openfda.generic_name:%22atorvastatin%22"))
    (is (str/includes? u "+AND+(patient.reaction.reactionmeddrapt:%22rhabdomyolysis%22+patient.reaction.reactionmeddrapt:%22muscle+injury%22)")))
  (is (not (str/includes? (ev/faers-count-url "atorvastatin" nil) "reactionmeddrapt")))
  (is (= 2140 (ev/faers-total {:meta {:results {:total 2140}}})))
  (is (= 0 (ev/faers-total {:error {:code "NOT_FOUND"}}))))
