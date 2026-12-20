(ns naranjo.benchmark
  "Run the model over the synthetic cases and score it against the reference
  answers built into each case. Also saving, loading and exporting runs."
  (:require [clojure.string :as str]
            [cljs.reader :as reader]
            [promesa.core :as p]
            [naranjo.core :as core]
            [naranjo.llm :as llm]
            [naranjo.stats :as stats]
            ))

(def store-key "naranjo-bench-v2")

(defn- now [] (js/performance.now))

;; ------------------------------------------------------------------ running

(defn- mean [xs] (let [xs (filter number? xs)] (if (seq xs) (/ (reduce + xs) (count xs)) nil)))
(defn- share [pred xs] (mean (map #(if (pred %) 1 0) xs)))

(defn score-case
  "Compare one case's answers with its reference answers."
  [c answers stats]
  (let [truth (:truth c)
        ns (map :n core/questions-for-model)
        pred (into {} (for [n ns] [n (get-in answers [n :answer] :unknown)]))
        raw (into {} (for [n ns] [n (get-in answers [n :raw] (get-in answers [n :answer]))]))
        s-pred (core/total-score (assoc pred 1 (first (get truth 1))))
        s-truth (core/total-score (core/canonical-answers c))]
    {:id (:id c) :title (:title c)
     :pred pred :raw raw
     :cited (into {} (for [n ns] [n (boolean (seq (get-in answers [n :evidence])))]))
     :gated (set (for [n ns :when (= :rule (get-in answers [n :source]))] n))
     :correct (into {} (for [n ns] [n (boolean (some #{(pred n)} (truth n)))]))
     :raw-correct (into {} (for [n ns] [n (boolean (and (raw n) (some #{(raw n)} (truth n))))]))
     :score-pred s-pred :score-truth s-truth
     :cat-pred (:key (core/category s-pred)) :cat-truth (:key (core/category s-truth))
     :cat-ok (contains? (core/reference-categories c) (:key (core/category s-pred)))
     :secs (/ (:wall-ms stats) 1000)
     :stats stats
     :prefill-rate (:prefill (stats/rates stats))
     :decode-rate (:decode (stats/rates stats))}))

(defn summarise [cases meta]
  (let [ns (map :n core/questions-for-model)
        asked (for [x cases, n ns :when (#{:yes :no} (get-in x [:raw n]))] (get-in x [:cited n]))]
    (merge meta
           {:date (.toISOString (js/Date.))
            :n-cases (count cases)
            :accuracy (share true? (mapcat (comp vals :correct) cases))
            :raw-accuracy (share true? (mapcat (comp vals :raw-correct) cases))
            :category-agreement (share :cat-ok cases)
            :mean-abs-score-error (mean (map #(js/Math.abs (- (:score-pred %) (:score-truth %))) cases))
            :cited-rate (when (seq asked) (share true? asked))
            :secs-per-case (mean (map :secs cases))
            :prefill-rate (mean (map :prefill-rate cases))
            :decode-rate (mean (map :decode-rate cases))
            :output-tokens-per-case (mean (map #(get-in % [:stats :output-tokens]) cases))
            :cost-per-case (mean (map #(get-in % [:stats :cost-usd]) cases))
            :per-question (into {} (for [n ns] [n (share #(get-in % [:correct n]) cases)]))
            :cases cases})))

(defn run-benchmark
  "Promise of a run summary, or nil if stopped.
  on-progress is called with (fraction label)."
  [{:keys [engine cases set-name stop? on-progress]}]
  (let [t0 (now)
        total (count cases)]
    (p/loop [cs cases, out []]
      (cond
        @stop? nil
        (empty? cs)
        (do (on-progress 1 "Done")
            (summarise out {:model (llm/current-model engine)
                            :mode "lean"
                            :set (or set-name "built-in")
                            :secs (/ (- (now) t0) 1000)}))
        :else
        (let [c (first cs)]
          (on-progress (/ (count out) total) (str (inc (count out)) "/" total ": " (:title c)))
          (p/let [{:keys [answers stats fatal]} (llm/assess-case! engine c {:stop? stop?})]
            (cond
              fatal {:fatal fatal}
              @stop? nil
              :else (p/recur (rest cs) (conj out (score-case c answers stats))))))))))

;; ------------------------------------------------------------------ storage

(defn load-local-runs []
  (try
    (if-let [s (.getItem js/localStorage store-key)]
      (vec (reader/read-string s))
      [])
    (catch :default _ [])))

(defn save-local-run! [run]
  (try
    (let [runs (conj (load-local-runs) run)]
      (.setItem js/localStorage store-key (pr-str (vec (take-last 30 runs)))))
    (catch :default e (js/console.warn "Could not save run" e))))

(defn clear-local-runs! []
  (try (.removeItem js/localStorage store-key) (catch :default _ nil)))

;; JSON format (for Download JSON and data/results.json), camelCase keys.

(defn run->json [run]
  (let [qkey #(str "q" %)
        answers #(into {} (for [[n a] %] [(qkey n) (some-> a name)]))]
    (js/JSON.stringify
     (clj->js
      {:model (:model run) :mode (:mode run) :set (:set run) :date (:date run) :nCases (:n-cases run)
       :accuracy (:accuracy run) :rawAccuracy (:raw-accuracy run)
       :categoryAgreement (:category-agreement run)
       :meanAbsScoreError (:mean-abs-score-error run)
       :citedRate (:cited-rate run)
       :secsPerCase (:secs-per-case run) :secs (:secs run)
       :prefillTokensPerSec (:prefill-rate run) :decodeTokensPerSec (:decode-rate run)
       :outputTokensPerCase (:output-tokens-per-case run)
       :costPerCaseUsd (:cost-per-case run)
       :perQuestion (into {} (for [[n v] (:per-question run)] [(qkey n) v]))
       :cases (for [c (:cases run)]
                {:id (:id c) :title (:title c)
                 :pred (answers (:pred c)) :raw (answers (:raw c))
                 :scorePred (:score-pred c) :scoreTruth (:score-truth c)
                 :catPred (some-> (:cat-pred c) name) :catTruth (some-> (:cat-truth c) name)
                 :secs (:secs c)})})
     nil 2)))

(defn json->run
  "Summary fields of a run from its JSON form (enough for the comparison table)."
  [o]
  (let [m (js->clj o)]
    {:model (m "model") :mode (m "mode") :set (or (m "set") "built-in") :date (m "date") :n-cases (m "nCases")
     :prefill-rate (m "prefillTokensPerSec") :decode-rate (m "decodeTokensPerSec")
     :accuracy (m "accuracy") :category-agreement (m "categoryAgreement")
     :mean-abs-score-error (m "meanAbsScoreError") :secs-per-case (m "secsPerCase")
     :cost-per-case (m "costPerCaseUsd")
     :per-question (into {} (for [[k v] (m "perQuestion")
                                  :let [n (js/parseInt (subs k 1))]
                                  :when (not (js/isNaN n))]
                              [n v]))}))

(defn load-published-runs []
  (-> (js/fetch "data/results.json" #js {:cache "no-store"})
      (p/then (fn [^js r] (if (.-ok r) (.json r) #js [])))
      (p/then (fn [data] (if (array? data) (mapv json->run data) [])))
      (p/catch (fn [_] []))))

(defn pct [x] (if (nil? x) "–" (str (js/Math.round (* 100 x)) "%")))

(defn fixed1 [x] (if (number? x) (.toFixed x 1) "–"))
(defn fixed0 [x] (if (number? x) (.toFixed x 0) "–"))

(defn usd
  "Dollar amount: more decimals for small sums."
  [x]
  (cond (not (number? x)) "–"
        (< x 0.01) (str "$" (.toFixed x 4))
        (< x 1) (str "$" (.toFixed x 3))
        :else (str "$" (.toFixed x 2))))

(defn history-markdown [runs]
  (let [ns (map :n core/questions-for-model)
        qs (map #(str "Q" %) ns)]
    (str/join "\n"
              (concat
               [(str "| Model | Test set | Cases | Correct | Category | Score err | " (str/join " | " qs) " | s/case | Decode tok/s | $/case |")
                (str "|---|---|---|---|---|---|" (str/join "|" (repeat (count qs) "---")) "|---|---|---|")]
               (for [r runs]
                 (str "| " (:model r) " | " (or (:set r) "built-in") " | " (:n-cases r) " | " (pct (:accuracy r))
                      " | " (pct (:category-agreement r)) " | " (fixed1 (:mean-abs-score-error r)) " | "
                      (str/join " | " (map #(pct (get-in r [:per-question %])) ns))
                      " | " (fixed0 (:secs-per-case r)) " | " (fixed0 (:decode-rate r)) " | " (usd (:cost-per-case r)) " |"))))))
