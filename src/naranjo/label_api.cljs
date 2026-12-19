(ns naranjo.label-api
  "Fetch a drug's label from openFDA. Only the drug name is sent."
  (:require [clojure.string :as str]
            [promesa.core :as p]
            [naranjo.label :as label]))

(def base "https://api.fda.gov/drug/label.json")

(defn- phrase-query [field text]
  (str field ":%22" (str/join "+" (map js/encodeURIComponent (str/split (str/trim text) #"\s+"))) "%22"))

(defn- query [search]
  (p/let [^js res (js/fetch (str base "?search=" search "&limit=10"))]
    (cond
      (= 404 (.-status res)) []
      (not (.-ok res)) (throw (ex-info (str "openFDA returned " (.-status res)) {}))
      :else (p/let [data (.json res)]
              (vec (:results (js->clj data :keywordize-keys true)))))))

(defn- try-in-turn [attempts drug]
  (if (empty? attempts)
    (p/resolved nil)
    (p/let [results (query (first attempts))]
      (if (seq results)
        (label/pick-best results drug)
        (try-in-turn (rest attempts) drug)))))

(defn fetch-label
  "Promise of the best-matching label (keywordised map), or nil."
  [drug]
  (let [d (str/lower-case (str/trim drug))
        toks (label/drug-tokens d)]
    (if (str/blank? d)
      (p/resolved nil)
      (try-in-turn
       (cond-> [(phrase-query "openfda.generic_name" d)
                (phrase-query "openfda.brand_name" d)
                (phrase-query "openfda.substance_name" d)]
         (> (count toks) 1)
         (conj (str "openfda.generic_name:(" (str/join "+AND+" (map js/encodeURIComponent toks)) ")")))
       d))))
