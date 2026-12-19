(ns naranjo.verify
  "Checks that a quote returned by the model really appears in the narrative,
  and finds where, so it can be highlighted.

  Matching ignores case, punctuation and whitespace. A quote that is not found
  verbatim is accepted as :approx if a contiguous run covering at least 80% of
  its words (and at least 3 words) is found. Quotes split with \"...\" are
  checked piece by piece."
  (:require [clojure.string :as str]))

#?(:cljs (def ^:private word-re (js/RegExp. "[\\p{L}\\p{N}]" "u")))

(defn- word-char? [^String c]
  #?(:clj  (Character/isLetterOrDigit (.charAt c 0))
     :cljs (.test word-re c)))

(defn normalise-with-map
  "Lower-cases text, keeps letters and digits, collapses everything else to
  single spaces. Returns {:norm string :map [original index of each char]}."
  [text]
  (let [n (count text)]
    (loop [i 0, chars (transient []), idx (transient []), last-space? true]
      (if (< i n)
        (let [c (str/lower-case (str (nth text i)))]
          (cond
            (word-char? c)      (recur (inc i) (conj! chars c) (conj! idx i) false)
            (not last-space?)   (recur (inc i) (conj! chars " ") (conj! idx i) true)
            :else               (recur (inc i) chars idx last-space?)))
        (let [chars (persistent! chars)
              idx   (persistent! idx)
              [chars idx] (if (= " " (peek chars)) [(pop chars) (pop idx)] [chars idx])]
          {:norm (apply str chars) :map idx})))))

(defn- tokens
  "Tokens of a normalised string with their start/end offsets."
  [norm]
  (if (str/blank? norm)
    []
    (loop [toks (str/split norm #" "), s 0, out []]
      (if-let [t (first toks)]
        (recur (rest toks) (+ s (count t) 1) (conj out {:t t :s s :e (+ s (count t))}))
        out))))

(defn- longest-common-run
  "Longest contiguous run of equal tokens. Returns [length end-index-in-narrative]."
  [nar-toks ev-toks]
  (let [m (count ev-toks)]
    (loop [i 0, prev (vec (repeat (inc m) 0)), best 0, best-end -1]
      (if (< i (count nar-toks))
        (let [ti (:t (nth nar-toks i))
              [cur best best-end]
              (loop [j 1, cur [0], best best, best-end best-end]
                (if (<= j m)
                  (if (= ti (nth ev-toks (dec j)))
                    (let [v (inc (nth prev (dec j)))]
                      (if (> v best)
                        (recur (inc j) (conj cur v) v i)
                        (recur (inc j) (conj cur v) best best-end)))
                    (recur (inc j) (conj cur 0) best best-end))
                  [cur best best-end]))]
          (recur (inc i) cur best best-end))
        [best best-end]))))

(defn- locate-piece [piece {:keys [norm toks] :as nar}]
  (let [ev (:norm (normalise-with-map piece))
        omap (:map nar)]
    (if (str/blank? ev)
      {:status :none}
      (if-let [idx (str/index-of (str " " norm " ") (str " " ev " "))]
        ;; idx in the padded string is the position of ev in norm
        {:status :exact
         :span [(nth omap idx) (inc (nth omap (dec (+ idx (count ev)))))]}
        (let [ev-toks (str/split ev #" ")
              [best best-end] (longest-common-run toks ev-toks)]
          (if (and (>= best 3) (>= best (* 0.8 (count ev-toks))))
            (let [start-tok (nth toks (inc (- best-end best)))
                  end-tok   (nth toks best-end)]
              {:status :approx
               :span [(nth omap (:s start-tok)) (inc (nth omap (dec (:e end-tok))))]})
            {:status :none}))))))

(defn locate-quote
  "Returns {:status (:exact | :approx | :none | :empty), :spans [[start end] ...]}
  with spans as indexes into the original narrative."
  [quote narrative]
  (if (str/blank? quote)
    {:status :empty :spans []}
    (let [nm  (normalise-with-map narrative)
          nar (assoc nm :toks (tokens (:norm nm)))
          pieces (->> (str/split (str/replace quote #"^[\"'“”‘’\s]+|[\"'“”‘’\s]+$" "")
                                 #"\.{3,}|…")
                      (map str/trim)
                      (remove #(str/blank? (:norm (normalise-with-map %)))))]
      (if (empty? pieces)
        {:status :empty :spans []}
        (let [results (map #(locate-piece % nar) pieces)]
          (if (some #(= :none (:status %)) results)
            {:status :none :spans []}
            {:status (if (some #(= :approx (:status %)) results) :approx :exact)
             :spans  (mapv :span results)}))))))

(defn found? [status] (contains? #{:exact :approx} status))
