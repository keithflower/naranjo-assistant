(ns naranjo.label-api-test
  (:require [cljs.test :refer [deftest is]]
            [clojure.string :as str]
            [naranjo.label-api :as api]))

(deftest search-attempts
  (let [a (api/attempts "tetanus vaccine")]
    (is (= "openfda.generic_name:%22tetanus+vaccine%22" (first a)))
    (is (some #(= "spl_product_data_elements:%22tetanus+vaccine%22" %) a))
    (is (= "spl_product_data_elements:(tetanus)" (last a)) "last try drops the generic word"))
  (is (str/includes? (first (api/attempts "flu vaccine")) "influenza+vaccine"))
  (let [a (api/attempts "atorvastatin")]
    (is (= 4 (count a)) "single word: no AND searches, nothing to drop")))
