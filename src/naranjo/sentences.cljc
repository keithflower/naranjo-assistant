(ns naranjo.sentences
  "Split a narrative into numbered sentences, so the model can cite evidence
  by sentence number instead of copying text (far fewer output tokens, and
  the evidence is always exactly locatable)."
  (:require [clojure.string :as str]))

(def ^:private abbreviations
  #{"approx" "e.g" "i.e" "eg" "ie" "dr" "mr" "mrs" "ms" "vs" "etc" "fig" "cf" "ca"})

(defn- ch [s i] (str (nth s i)))

(defn- space? [c] (boolean (re-matches #"\s" c)))

;; Letters (any script) or a dot. JavaScript needs the "u" flag for \p{L}.
(def ^:private word-char-re
  #?(:clj #"[\p{L}.]"
     :cljs (js/RegExp. "^[\\p{L}.]$" "u")))

(defn- word-char? [c]
  #?(:clj (boolean (re-matches word-char-re c))
     :cljs (.test word-char-re c)))

(defn- previous-word
  "The word (letters and inner dots) ending just before index i, lower-cased."
  [text i]
  (loop [j (dec i)]
    (if (and (>= j 0) (word-char? (ch text j)))
      (recur (dec j))
      (str/lower-case (subs text (inc j) i)))))

(defn- sentence-end?
  "Is the character at i the end of a sentence?"
  [text i]
  (let [c (ch text i)
        n (count text)]
    (or (= c "\n")
        (and (#{"." "!" "?"} c)
             (or (= (inc i) n) (space? (ch text (inc i))))
             (not (contains? abbreviations (previous-word text i)))))))

(defn split-sentences
  "Returns [{:id 1 :text \"...\" :span [start end]} ...] with spans as indexes
  into the original text."
  [text]
  (let [n (count text)
        skip-space (fn [i] (loop [i i] (if (and (< i n) (space? (ch text i))) (recur (inc i)) i)))
        emit (fn [out s e]
               (let [t (str/trimr (subs text s e))]
                 (if (str/blank? t)
                   out
                   (conj out {:id (inc (count out)) :text t :span [s (+ s (count t))]}))))]
    (loop [i (skip-space 0), start (skip-space 0), out []]
      (cond
        (>= i n) (emit out start n)
        (sentence-end? text i)
        (let [e (if (= "\n" (ch text i)) i (inc i))
              next-start (skip-space (inc i))]
          (recur next-start next-start (emit out start e)))
        :else (recur (inc i) start out)))))

(defn numbered
  "The narrative as numbered lines, for the prompt."
  [sentences]
  (str/join "\n" (map #(str "[" (:id %) "] " (:text %)) sentences)))

(defn valid-ids
  "Keep only sentence numbers that exist, as integers, without duplicates."
  [sentences ids]
  (let [n (count sentences)]
    (->> ids
         (keep #(cond (integer? %) %
                      (and (number? %) (== % (Math/floor %))) (long %)
                      (string? %) (some-> (re-find #"\d+" %) parse-long)
                      :else nil))
         (filter #(<= 1 % n))
         distinct
         vec)))
