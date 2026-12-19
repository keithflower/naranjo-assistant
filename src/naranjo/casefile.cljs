(ns naranjo.casefile
  "Reading private test-case files (EDN or JSON) for the Benchmark tab. The
  file is read in the browser and never uploaded."
  (:require [clojure.string :as str]
            [cljs.reader :as reader]
            [naranjo.core :as core]))

(defn- normalise-truth [t]
  (into {}
        (for [[k v] t
              :let [n (js/parseInt (str/replace (name (if (keyword? k) k (str k))) #"^q" ""))
                    vs (if (sequential? v) v [v])]
              :when (<= 1 n 10)]
          [n (mapv #(core/normalise-answer (name %)) vs)])))

(defn parse-case-file
  "Read test cases from EDN or JSON text. Returns {:cases [...]} or {:error \"...\"}.
  Each case needs :id, :narrative and :truth for Q2-Q10 (Q1 optional)."
  [text filename]
  (try
    (let [data (if (str/ends-with? (str/lower-case (or filename "")) ".edn")
                 (reader/read-string text)
                 (js->clj (js/JSON.parse text) :keywordize-keys true))
          data (if (map? data) (or (:cases data) [data]) data)
          cases (vec (for [[i c] (map-indexed vector data)]
                       (let [truth (normalise-truth (:truth c))]
                         {:id (str (or (:id c) (str "case-" (inc i))))
                          :title (or (:title c) (str (or (:id c) (str "Case " (inc i)))))
                          :style (or (:style c) "Uploaded")
                          :drug (or (:drug c) "")
                          :event (or (:event c) "")
                          :narrative (or (:narrative c) "")
                          :truth (merge {1 [:unknown]} truth)})))
          problems (for [c cases
                         :let [missing (remove #(seq (filter some? (get-in c [:truth %]))) (range 2 11))]
                         :when (or (str/blank? (:narrative c)) (seq missing))]
                     (str (:id c) (if (str/blank? (:narrative c)) ": no narrative" (str ": no reference answer for Q" (str/join ", Q" missing)))))]
      (cond
        (empty? cases) {:error "No cases found in the file."}
        (seq problems) {:error (str "Some cases can't be scored: " (str/join "; " (take 5 problems)) (when (> (count problems) 5) "; …"))}
        :else {:cases cases}))
    (catch :default e
      {:error (str "Couldn't read the file: " (or (ex-message e) e))})))

