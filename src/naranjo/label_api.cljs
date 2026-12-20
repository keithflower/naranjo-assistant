(ns naranjo.label-api
  "Fetch a product's labels: drugs from openFDA, vaccines from the label file
  built from DailyMed when the site is deployed (openFDA has no vaccines).
  Also the PubMed and FAERS counts shown as context. Only the drug name and
  event terms are sent, never case text."
  (:require [clojure.string :as str]
            [promesa.core :as p]
            [naranjo.evidence :as ev]
            [naranjo.label :as label]))

(def base "https://api.fda.gov/drug/label.json")

(def limit 25)

(defn- enc-words [text]
  (map js/encodeURIComponent (str/split (str/trim text) #"\s+")))

(defn- phrase-query [field text]
  (str field ":%22" (str/join "+" (enc-words text)) "%22"))

(defn- all-words-query [field toks]
  (str field ":(" (str/join "+AND+" (map js/encodeURIComponent toks)) ")"))

(defn- query [search]
  (p/let [^js res (js/fetch (str base "?search=" search "&limit=" limit))]
    (cond
      (= 404 (.-status res)) []
      (not (.-ok res)) (throw (ex-info (str "openFDA returned " (.-status res)) {}))
      :else (p/let [data (.json res)]
              (vec (:results (js->clj data :keywordize-keys true)))))))

(defn attempts
  "openFDA searches to try in turn, most specific first. The last ones search
  the product description, which catches class names such as \"influenza
  vaccine\" whose labels list strains rather than a generic name."
  [drug]
  (let [d (str/lower-case (label/normalise-drug-name drug))
        toks (vec (label/drug-tokens d))
        core-toks (vec (remove label/generic-words toks))
        multi? (> (count toks) 1)]
    (cond-> [(phrase-query "openfda.generic_name" d)
             (phrase-query "openfda.brand_name" d)
             (phrase-query "openfda.substance_name" d)]
      multi? (conj (all-words-query "openfda.generic_name" toks))
      true (conj (phrase-query "spl_product_data_elements" d))
      multi? (conj (all-words-query "spl_product_data_elements" toks))
      (and (seq core-toks) (not= core-toks toks)) (conj (all-words-query "spl_product_data_elements" core-toks)))))

(defn- fetch-openfda
  "Promise of {:mode :labels :source :openfda}, or nil."
  [drug]
  (let [d (str/lower-case (label/normalise-drug-name drug))]
    (if (str/blank? d)
      (p/resolved nil)
      (p/loop [qs (attempts drug)]
        (if (empty? qs)
          nil
          (p/let [results (query (first qs))]
            (if (seq results)
              (assoc (label/class-of results d) :source :openfda)
              (p/recur (rest qs)))))))))

;; ------------------------------------------------------------------ vaccine label file

(defonce ^:private vaccine-file (atom nil))

(defn load-vaccine-labels
  "Promise of {:generated :labels} from data/vaccine-labels.json (fetched
  once), or {:missing? true} if the site was deployed without it."
  []
  (or @vaccine-file
      (reset! vaccine-file
              (-> (js/fetch "data/vaccine-labels.json")
                  (p/then (fn [^js r] (if (.-ok r) (.json r) nil)))
                  (p/then (fn [data]
                            (if data
                              (let [m (js->clj data :keywordize-keys true)]
                                {:generated (:generated m) :labels (vec (:labels m))})
                              {:missing? true :labels []})))
                  (p/catch (fn [e] (js/console.warn "No vaccine label file" e)
                             (reset! vaccine-file nil)   ; allow a retry later
                             {:missing? true :labels []}))))))

(defn- fetch-vaccine [drug]
  (p/let [{:keys [labels generated missing?]} (load-vaccine-labels)
          found (label/search-index labels drug)]
    (cond
      (seq found) (assoc (label/class-of found (str/lower-case (label/normalise-drug-name drug)))
                         :source :dailymed :generated generated)
      missing? {:labels [] :vaccine-file-missing? true}
      :else nil)))

(defn fetch-labels
  "Promise of {:mode :single|:class :labels [...] :source :openfda|:dailymed}
  (labels keywordised in openFDA's shape), or a map with empty :labels.
  Vaccines are looked up in the DailyMed file first; other products on
  openFDA first, then in the vaccine file (brand names like SHINGRIX)."
  [drug]
  (if (label/vaccine-name? drug)
    (p/let [v (fetch-vaccine drug)]
      (if (seq (:labels v))
        v
        (p/let [o (fetch-openfda drug)] (or o v {:labels []}))))
    (p/let [o (fetch-openfda drug)]
      (or o
          (p/let [v (fetch-vaccine drug)]
            (if (seq (:labels v)) v {:labels []}))))))

;; ------------------------------------------------------------------ context counts

(defn- get-json [url]
  (let [ctl (js/AbortController.)
        timer (js/setTimeout #(.abort ctl) 12000)]
    (-> (js/fetch url #js {:signal (.-signal ctl)})
        (p/then (fn [^js r] (p/let [j (.json r)] (js->clj j :keywordize-keys true))))
        (p/finally (fn [_ _] (js/clearTimeout timer))))))

(defn pubmed-case-reports
  "Promise of {:count n-or-nil :url search-page}."
  [drug terms]
  (let [term (ev/pubmed-term drug terms)]
    (-> (get-json (ev/pubmed-count-url term))
        (p/then (fn [reply] {:count (ev/pubmed-count reply) :url (ev/pubmed-search-url term)}))
        (p/catch (fn [_] {:count nil :url (ev/pubmed-search-url term)})))))

(defn faers-counts
  "Promise of {:with-event n :all n} FAERS report counts, or {:error msg}."
  [drug terms]
  (-> (p/let [with-event (get-json (ev/faers-count-url drug terms))
              all (get-json (ev/faers-count-url drug nil))]
        {:with-event (ev/faers-total with-event) :all (ev/faers-total all)
         :url (ev/faers-count-url drug terms)})
      (p/catch (fn [e] {:error (str (or (ex-message e) e))}))))
