(ns summarise
  "Rescore saved evaluation results with the current scoring code and print a
  Markdown table.

  Usage: npx nbb --classpath src:eval eval/summarise.cljs eval/results src/naranjo/cases.edn"
  (:require ["fs" :as fs]
            ["path" :as path]
            [cljs.reader :as reader]
            [clojure.string :as str]
            [naranjo.core :as core]))

(defn mean [xs] (if (seq xs) (/ (reduce + xs) (count xs)) 0))
(defn pct [x] (str (js/Math.round (* 100 x)) "%"))

(defn rescore [cases-by-id {:keys [cases] :as run}]
  (let [ns (map :n core/questions-for-model)
        rows (for [r cases
                   :let [c (cases-by-id (:id r))
                         s-pred (core/total-score (assoc (:final r) 1 (first (get-in c [:truth 1]))))]]
               (assoc r
                      :correct (into {} (for [n ns] [n (boolean (some #{(get-in r [:final n])} (get-in c [:truth n])))]))
                      :cat-ok (contains? (core/reference-categories c) (:key (core/category s-pred)))
                      :score-pred s-pred))]
    (assoc run
           :cases rows
           :accuracy (mean (map #(if % 1 0) (mapcat (comp vals :correct) rows)))
           :category-agreement (mean (map #(if (:cat-ok %) 1 0) rows))
           :per-question (into {} (for [n ns] [n (mean (map #(if (get-in % [:correct n]) 1 0) rows))])))))

(defn main [dir cases-file]
  (let [cases (reader/read-string (str (fs/readFileSync cases-file "utf8")))
        by-id (into {} (map (juxt :id identity)) cases)
        runs (->> (fs/readdirSync dir)
                  (filter #(str/ends-with? % ".edn"))
                  (map #(reader/read-string (str (fs/readFileSync (path/join dir %) "utf8"))))
                  (map #(rescore by-id %))
                  (sort-by (juxt :mode (comp - :accuracy))))
        ns (map :n core/questions-for-model)]
    (println (str "| Model | Mode | Correct | Category | Score err | " (str/join " | " (map #(str "Q" %) ns))
                  " | Calls | Prompt tok | Output tok | s/case (2-core CPU) |"))
    (println (str "|---|---|---|---|---|" (str/join "|" (repeat (count ns) "---")) "|---|---|---|---|"))
    (doseq [{:keys [label mode accuracy category-agreement mean-abs-score-error per-question per-case-stats]} runs]
      (println (str "| " label " | " mode " | **" (pct accuracy) "** | " (pct category-agreement) " | "
                    (.toFixed mean-abs-score-error 1) " | "
                    (str/join " | " (map #(pct (per-question %)) ns)) " | "
                    (.toFixed (:calls per-case-stats) 1) " | "
                    (js/Math.round (:prompt-processed per-case-stats)) " | "
                    (js/Math.round (:output-tokens per-case-stats)) " | "
                    (.toFixed (/ (:ms per-case-stats) 1000) 1) " |")))))

(apply main *command-line-args*)
