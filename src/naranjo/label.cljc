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

(defn combination-name?
  "Does a generic name describe a combination product (\"amlodipine and
  atorvastatin\", \"sacubitril/valsartan\")? Vaccine strain and antigen lists
  (\"A/Victoria/4897/2022\") contain slashes but aren't combinations."
  [gn]
  (let [gn (str/lower-case (str gn))]
    (boolean (and (re-find #"\band\b|/" gn)
                  (not (re-find #"virus|strain|antigen" gn))))))

(defn pick-best
  "Choose the most suitable label among openFDA results for the drug name."
  [results drug]
  (let [d (str/lower-case drug)
        want (remove str/blank? (str/split d #"[^a-z0-9]+"))
        wants-combo? (boolean (re-find #"\band\b|/|-" d))
        score (fn [r]
                (let [gn (str/lower-case (or (get-in r [:openfda :generic_name 0]) ""))
                      combo? (combination-name? gn)]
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

(defn fold
  "Remove accents (Guillain-Barré -> Guillain-Barre) so spellings match."
  [s]
  #?(:clj  (-> (java.text.Normalizer/normalize (str s) java.text.Normalizer$Form/NFD)
               (str/replace #"\p{M}" ""))
     :cljs (-> (.normalize (str s) "NFD") (str/replace #"[\u0300-\u036f]" ""))))

(defn- term-pattern
  "Regex source for a term: accents ignored (text is folded too), hyphens and
  spaces interchangeable, simple plurals allowed."
  [term]
  (str "(?i)\\b"
       (str/join "[\\s\\-]+" (map escape-re (str/split (fold term) #"[\s\-]+")))
       "(s|es)?\\b"))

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
                          folded (fold text)
                          ;; show the original wording when folding kept positions
                          shown (if (= (count folded) (count text)) text folded)
                          hit (some (fn [term]
                                      (when-let [[i len] (find-index (re-pattern (term-pattern term)) folded)]
                                        {:section k :section-name nm :term term
                                         :snippet (snippet-around shown i len)}))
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

;; ------------------------------------------------------------------ several labels (a product class)

(def name-synonyms
  "Everyday names a reporter might use, mapped to label wording."
  [[#"(?i)\bflu\b" "influenza"]
   [#"(?i)\bshingles\b" "zoster"]
   [#"(?i)\bcovid\b(?!-)" "covid-19"]])

(def generic-words
  "Words that say what kind of product it is rather than which one; dropped in
  the last, broadest label search (\"tetanus vaccine\" -> tetanus)."
  #{"vaccine" "vaccines" "shot" "jab" "injection" "immunization" "immunisation" "booster"})

(defn split-drugs
  "The drug field can list several products: the first is the suspect that is
  scored, the rest were also given. Separated by commas, semicolons, + or new
  lines (not \"and\" or \"/\", which name combination products)."
  [s]
  (->> (str/split (str s) #"\s*(?:[,;+\n]|\bplus\b)\s*")
       (map str/trim)
       (remove str/blank?)
       vec))

(defn normalise-drug-name [drug]
  (reduce (fn [s [re rep]] (str/replace s re rep)) (str/trim (str drug)) name-synonyms))

(defn- first-of [label k]
  (str/lower-case (str/trim (or (get-in label [:openfda k 0]) ""))))

(defn product-key
  "What counts as one product: brand name, else generic name, else set id."
  [label]
  (let [b (first-of label :brand_name) g (first-of label :generic_name)]
    (cond (seq b) b (seq g) g :else (str (:set_id label)))))

(defn- combination? [label]
  (combination-name? (first-of label :generic_name)))

(defn- own-brand
  "The brand name if it's a real brand, not just the generic name repeated
  (generic makers often put the generic name in the brand field)."
  [label]
  (let [b (fold (first-of label :brand_name)) g (fold (first-of label :generic_name))]
    (when (and (seq b) (not (str/includes? g b)) (not (str/includes? b g)))
      b)))

(defn class-of
  "Labels to search for a drug name. Returns {:mode :single :labels [best]}
  when the results are one product (several makers of atorvastatin, say), or
  {:mode :class :labels [...]} with one label per product when the name
  covers several different products (\"influenza vaccine\")."
  [results drug]
  (let [d (str/lower-case drug)
        wants-combo? (boolean (re-find #"\band\b|/" d))
        usable (vec (remove #(and (combination? %) (not wants-combo?)) results))
        usable (if (seq usable) usable (vec results))
        generics (set (remove str/blank? (map #(first-of % :generic_name) usable)))
        brands (set (keep own-brand usable))]
    (cond
      (empty? usable) {:mode :single :labels []}
      ;; one product: copies of one generic, at most one real brand
      (and (<= (count generics) 1) (<= (count brands) 1)) {:mode :single :labels [(pick-best usable drug)]}
      :else
      {:mode :class
       :labels (->> (group-by product-key usable)
                    (sort-by (fn [[_ ls]] (.indexOf usable (first ls))))   ; keep openFDA's order
                    (mapv (fn [[_ ls]] (pick-best ls drug))))})))

(defn search-labels
  "Search each label; returns [{:sum label-summary :search {...}}]."
  [labels terms]
  (mapv (fn [l] {:sum (label-summary l) :search (search-label l terms)}) labels))

(defn- product-name [{:keys [brand generic]}]
  (if (str/blank? brand) generic brand))

(defn q1-from-labels
  "Decide Q1 from one or several searched labels. drug is the name as typed."
  [per-label drug]
  (if (<= (count per-label) 1)
    (q1-from-label (:search (first per-label)))
    (let [decided (map #(assoc % :q1 (q1-from-label (:search %))) per-label)
          found (filter #(= :yes (get-in % [:q1 :answer])) decided)
          n (count per-label)]
      (if (seq found)
        {:answer :yes
         :hit (get-in (first found) [:q1 :hit])
         :note (str "Listed on " (count found) " of " n " FDA labels for \"" drug "\" (e.g. "
                    (str/join ", " (map (comp product-name :sum) (take 3 found)))
                    (when (> (count found) 3) ", …") ").")}
        {:answer :unknown :hit nil
         :note (str "Not found on any of " n " FDA labels for \"" drug "\". That isn't evidence that no reports exist.")}))))

(defn dailymed-search-url [drug]
  (str "https://dailymed.nlm.nih.gov/dailymed/search.cfm?query="
       (str/replace (str/trim (str drug)) #"\s+" "+")))

;; ------------------------------------------------------------------ vaccine label file (from DailyMed)

(defn vaccine-name?
  "Does the product name look like a vaccine? (openFDA has no vaccine labels.)"
  [drug]
  (boolean (re-find #"(?i)vaccin|toxoid|immuni[sz]ation" (str drug))))

(defn- searchable [label]
  (str/lower-case (fold (str/join " " [(:title label) (first-of label :brand_name) (first-of label :generic_name)]))))

(defn search-index
  "Labels in the vaccine file matching a product name: the whole name first,
  then all its words except generic ones (\"tetanus vaccine\" -> tetanus).
  Returns the matches from the first try that finds any."
  [labels drug]
  (let [d (str/lower-case (fold (normalise-drug-name drug)))
        toks (vec (drug-tokens d))
        core-toks (vec (remove generic-words toks))
        word? (fn [hay w] (re-find (re-pattern (str "\\b" (escape-re w))) hay))
        ;; for "X vaccine" the class is everything containing X (a product
        ;; named "...tetanus... vaccine" shouldn't hide one named "tetanus toxoids")
        words (if (seq core-toks) core-toks toks)
        tries (cond-> [(fn [hay] (str/includes? hay d))]
                (seq words) (conj (fn [hay] (every? #(word? hay %) words))))
        indexed (map (juxt searchable identity) labels)]
    (if (str/blank? d)
      []
      (or (some (fn [t] (seq (for [[hay l] indexed :when (t hay)] l))) tries)
          []))))

(defn q5-context
  "Reference text for Q5 when other products given are labelled for the event,
  or nil. others: [{:drug :decision}] from the label lookup."
  [others event]
  (let [hits (for [{:keys [drug decision]} others :when (= :yes (:answer decision))] drug)]
    (when (seq hits)
      (str "The FDA label" (when (> (count hits) 1) "s") " of "
           (str/join " and " hits) ", also given, list" (when (= 1 (count hits)) "s")
           " \"" event "\" (or a closely related term). A product given at the same time "
           "whose label lists this event can be an alternative cause."))))
