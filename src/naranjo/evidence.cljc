(ns naranjo.evidence
  "Context shown next to the label lookup but never used for the score:
  PubMed case reports and FAERS report counts. Pure query builders, shared
  by the app and the tests."
  (:require [clojure.string :as str]
            [naranjo.label :as label]))

(defn- url-enc [s]
  #?(:cljs (js/encodeURIComponent s)
     :clj  (-> (java.net.URLEncoder/encode (str s) "UTF-8") (str/replace "+" "%20"))))

(defn event-terms-for-search
  "The event plus up to three suggested synonyms, without duplicates."
  [event extra]
  (->> (cons event extra)
       (map #(str/trim (str %)))
       (remove str/blank?)
       (map str/lower-case)
       distinct
       (take 4)
       vec))

;; ------------------------------------------------------------------ PubMed

(defn pubmed-term
  "PubMed query for case reports of the drug and event. Words are left
  unquoted so PubMed maps them to MeSH headings (flu vaccine -> Influenza Vaccines)."
  [drug terms]
  (str "(" (label/normalise-drug-name drug) ") AND ("
       (str/join " OR " (map #(str "(" % ")") terms))
       ") AND case reports[pt]"))

(defn pubmed-count-url [term]
  (str "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi?db=pubmed&retmode=json&retmax=0&term="
       (url-enc term)))

(defn pubmed-search-url [term]
  (str "https://pubmed.ncbi.nlm.nih.gov/?term=" (url-enc term)))

(defn pubmed-count
  "Count from an E-utilities esearch JSON reply (keywordised), or nil."
  [reply]
  (let [c (get-in reply [:esearchresult :count])]
    (cond (number? c) c
          (and (string? c) (re-matches #"\d+" c)) #?(:cljs (js/parseInt c) :clj (Long/parseLong c))
          :else nil)))

;; ------------------------------------------------------------------ FAERS (openFDA drug adverse events)

(defn- quoted [s] (str "%22" (str/join "+" (map url-enc (str/split (str/trim s) #"\s+"))) "%22"))

(defn faers-drug-clause [drug]
  (let [d (str/lower-case (label/normalise-drug-name drug))]
    (str "(" (str/join "+" (for [f ["patient.drug.openfda.generic_name"
                                     "patient.drug.openfda.brand_name"
                                     "patient.drug.medicinalproduct"]]
                             (str f ":" (quoted d))))
         ")")))

(defn faers-event-clause [terms]
  (str "(" (str/join "+" (for [t terms] (str "patient.reaction.reactionmeddrapt:" (quoted t)))) ")"))

(defn faers-count-url
  "openFDA query counting FAERS reports that list the drug (and, if terms are
  given, any of the event terms)."
  [drug terms]
  (str "https://api.fda.gov/drug/event.json?limit=1&search="
       (faers-drug-clause drug)
       (when (seq terms) (str "+AND+" (faers-event-clause terms)))))

(defn faers-total
  "Report count from an openFDA reply (keywordised); 0 for no matches."
  [reply]
  (or (get-in reply [:meta :results :total])
      (when (= "NOT_FOUND" (get-in reply [:error :code])) 0)))

(def vaers-url "https://wonder.cdc.gov/vaers.html")
