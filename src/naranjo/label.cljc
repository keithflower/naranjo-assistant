(ns naranjo.label
  "Q1 support: search a drug's FDA label (openFDA JSON, keywordised) for the
  adverse event. Pure functions; the network call lives in naranjo.label-api."
  (:require [clojure.string :as str]))

(def sections
  [[:boxed_warning "Boxed warning"]
   [:warnings_and_cautions "Warnings and precautions"]
   [:warnings "Warnings"]
   [:precautions "Precautions"]
   [:adverse_reactions "Adverse reactions"]
   [:drug_interactions "Drug interactions"]])

(def salt-words
  #{"and" "with" "hydrochloride" "hcl" "sodium" "potassium" "calcium"
    "tablets" "tablet" "capsules" "capsule" "extended" "release" "oral" "mg"})

(defn drug-tokens [drug]
  (->> (str/split (str/lower-case drug) #"[^a-z0-9]+")
       (remove #(or (< (count %) 3) (salt-words %)))))

(defn pick-best
  "Choose the most suitable label among openFDA results for the drug name."
  [results drug]
  (let [d (str/lower-case drug)
        want (remove str/blank? (str/split d #"[^a-z0-9]+"))
        wants-combo? (boolean (re-find #"\band\b|/|-" d))
        score (fn [r]
                (let [gn (str/lower-case (or (get-in r [:openfda :generic_name 0]) ""))
                      combo? (boolean (re-find #"\band\b|/" gn))]
                  (cond-> 0
                    (:adverse_reactions r) (+ 3)
                    (or (:warnings_and_cautions r) (:warnings r)) (+ 1)
                    (and combo? (not wants-combo?)) (- 5)
                    (every? #(or (str/includes? gn %) (salt-words %)) want) (+ 2))))]
    (when (seq results)
      ;; first result wins ties
      (reduce (fn [best r] (if (> (score r) (score best)) r best)) results))))

(defn spelling-variants [term]
  (let [t (str/trim (str/lower-case term))]
    (->> [t
          (-> t (str/replace "oe" "e") (str/replace "ae" "e")) ; diarrhoea -> diarrhea
          (str/replace t "isation" "ization")]
         (remove str/blank?)
         distinct)))

(defn- escape-re [s]
  (str/replace s #"[.*+?^${}()|\[\]\\]" #(str "\\" %)))

(defn- find-index
  "Index and length of the first match of re in text, or nil."
  [re text]
  #?(:clj  (let [m (re-matcher re text)]
             (when (.find m) [(.start m) (- (.end m) (.start m))]))
     :cljs (when-let [m (.exec re text)]
             [(.-index m) (count (aget m 0))])))

(defn snippet-around
  "The sentence around a match, trimmed. Sentence breaks are \". \" so section
  numbers such as \"5.1\" are not split."
  [text idx len]
  (let [back  (str/last-index-of text ". " idx)
        start (max 0 (if back (+ back 2) 0) (- idx 180))
        fwd   (str/index-of text ". " (+ idx len))
        end   (if fwd
                (min (inc fwd) (+ idx len 220))
                (min (count text) (+ idx len 220)))
        s (-> (subs text start end) (str/replace #"\s+" " ") str/trim)
        s (if (pos? start) (str "…" s) s)]
    (if (and (< end (count text)) (not (str/ends-with? s ".")))
      (str s "…")
      s)))

(defn search-label
  "Search the label's safety sections for any of the terms.
  Returns {:terms [...] :hits [{:section :section-name :term :snippet}]}."
  [label terms]
  (let [all (vec (distinct (mapcat spelling-variants (remove str/blank? terms))))
        hits (vec
              (for [[k nm] sections
                    :let [texts (get label k)]
                    :when (seq texts)
                    :let [text (str/join " " texts)
                          hit (some (fn [term]
                                      (when-let [[i len] (find-index (re-pattern (str "(?i)\\b" (escape-re term) "(s|es)?\\b")) text)]
                                        {:section k :section-name nm :term term
                                         :snippet (snippet-around text i len)}))
                                    all)]
                    :when hit]
                hit))]
    {:terms all :hits hits}))

(defn q1-from-label
  "Decide Q1 from a label search. Returns {:answer :note :hit}."
  [search]
  (if-not search
    {:answer :unknown :note "No label found." :hit nil}
    (let [hits (:hits search)
          main (first (remove #(= :drug_interactions (:section %)) hits))
          inter (first (filter #(= :drug_interactions (:section %)) hits))]
      (cond
        main  {:answer :yes :note (str "Listed on the FDA label (" (:section-name main) ").") :hit main}
        inter {:answer :yes :note "Mentioned in the label's drug interactions section." :hit inter}
        :else {:answer :unknown :note "Not found on the label. That isn't evidence that no reports exist." :hit nil}))))

(defn label-summary [label]
  (let [o (:openfda label)
        et (:effective_time label)]
    {:brand (get-in o [:brand_name 0] "")
     :generic (get-in o [:generic_name 0] "")
     :effective (if (and et (>= (count et) 8))
                  (str (subs et 0 4) "-" (subs et 4 6) "-" (subs et 6 8))
                  "")
     :dailymed (when-let [id (:set_id label)]
                 (str "https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=" id))}))
