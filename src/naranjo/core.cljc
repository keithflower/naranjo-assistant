(ns naranjo.core
  "The Naranjo adverse drug reaction probability scale: questions, points,
  scoring and categories.

  Naranjo CA, Busto U, Sellers EM, et al. A method for estimating the
  probability of adverse drug reactions. Clin Pharmacol Ther. 1981;30:239-245.

  Question wording is paraphrased. `:guide` is the instruction given to the
  language model; `:tip` is shown to the reviewer."
  (:require [clojure.string :as str]))

(def answers [:yes :no :unknown])

(def answer-label {:yes "Yes" :no "No" :unknown "Don't know"})

(def questions
  [{:n 1
    :text "Are there previous conclusive reports of this reaction?"
    :points {:yes 1 :no 0 :unknown 0}
    :source :label
    :tip "Filled from the FDA label, not from the narrative. 'Not found on the label' is not evidence that no reports exist."}

   {:n 2
    :text "Did the adverse event appear after the suspected drug was given?"
    :points {:yes 2 :no -1 :unknown 0}
    :guide ["yes: the event began after the suspect drug was started (this includes onset after a course of the drug had finished)."
            "no: the narrative clearly states the event began BEFORE the suspect drug was started."
            "unknown: the timing is not stated."]}

   {:n 3
    :text "Did the adverse event improve when the drug was discontinued or a specific antagonist was given?"
    :points {:yes 1 :no 0 :unknown 0}
    :guide ["yes: the event improved or resolved after the suspect drug was stopped or finished (or a specific antagonist was given), even if supportive treatment was also given."
            "no: the suspect drug was stopped and the event did NOT improve."
            "unknown: the drug was not stopped, only its dose was changed, or the outcome after stopping is not reported."]
    :tip "A dose reduction is assessed under Q8, not here."}

   {:n 4
    :text "Did the adverse event reappear when the drug was given again?"
    :points {:yes 2 :no -1 :unknown 0}
    :guide ["yes: the suspect drug was given again later and the event came back."
            "no: the suspect drug was given again and the event did NOT come back."
            "unknown: the drug was not given again, or this is not reported."]}

   {:n 5
    :text "Are there alternative causes (other than the drug) that could on their own have caused the reaction?"
    :points {:yes -1 :no 2 :unknown 0}
    :guide ["yes: the narrative describes another illness, exposure, lifestyle factor or different drug that could BY ITSELF explain the event."
            "no: the narrative says other causes were looked for and excluded (for example negative tests, or \"no other cause was found\")."
            "unknown: alternative causes are not discussed."
            "Important: a second drug that only increases exposure to the suspect drug (a drug interaction), or a condition that only makes the suspect drug's effect more likely, is NOT an alternative cause on its own."]
    :tip "Often misjudged: an interacting drug or a risk factor is not an alternative cause on its own. Check this answer."
    :watch? true}

   {:n 6
    :text "Did the reaction reappear when a placebo was given?"
    :points {:yes -1 :no 1 :unknown 0}
    :guide ["yes: a placebo was given and the event occurred during placebo."
            "no: a placebo was given and the event did NOT occur during placebo."
            "unknown: no placebo was given (true of most case reports)."]}

   {:n 7
    :text "Was the drug detected in blood (or other fluids) in concentrations known to be toxic?"
    :points {:yes 1 :no 0 :unknown 0}
    :guide ["yes: a concentration of the suspect drug was measured and reported as toxic or above the therapeutic range."
            "no: a concentration was measured and was within or below the therapeutic range."
            "unknown: no drug concentration was measured. Effect markers such as INR or CK are NOT drug concentrations."]}

   {:n 8
    :text "Was the reaction more severe when the dose was increased, or less severe when the dose was decreased?"
    :points {:yes 1 :no 0 :unknown 0}
    :guide ["yes: the event started or worsened after a dose increase, or improved after a dose reduction."
            "no: the dose was changed and the severity did not change."
            "unknown: there was no dose change."]}

   {:n 9
    :text "Did the patient have a similar reaction to the same or similar drugs in any previous exposure?"
    :points {:yes 1 :no 0 :unknown 0}
    :guide ["yes: the patient previously had a similar reaction to the same drug or a closely related drug."
            "no: the narrative states the patient had no previous exposure, or a previous exposure without a reaction."
            "unknown: previous exposure is not mentioned."]}

   {:n 10
    :text "Was the adverse event confirmed by any objective evidence?"
    :points {:yes 1 :no 0 :unknown 0}
    :guide ["yes: the event was documented by objective evidence such as laboratory tests, imaging, measured vital signs, biopsy, or direct observation by a clinician."
            "no: objective tests were done and did not confirm the event, or the narrative states nobody examined or tested it."
            "unknown: the event is only patient-reported and testing is not mentioned."]}])

(def question-by-n (into {} (map (juxt :n identity)) questions))

(def questions-for-model
  "Q1 comes from the drug label; the model answers Q2-Q10."
  (filterv #(not= 1 (:n %)) questions))

(def categories
  [{:min 9 :key :definite :label "Definite"}
   {:min 5 :key :probable :label "Probable"}
   {:min 1 :key :possible :label "Possible"}
   {:min ##-Inf :key :doubtful :label "Doubtful"}])

(defn points-for [n answer]
  (get-in (question-by-n n) [:points answer] 0))

(defn total-score
  "answers: map of question number -> :yes / :no / :unknown (missing = :unknown)."
  [answers]
  (reduce + (for [{:keys [n]} questions]
              (points-for n (get answers n :unknown)))))

(defn category [score]
  (first (filter #(>= score (:min %)) categories)))

(defn canonical-answers
  "Reference answers of a test case: the first accepted answer for each question."
  [case]
  (into {} (for [{:keys [n]} questions] [n (first (get-in case [:truth n]))])))

(defn reference-categories
  "Categories reachable from a test case's accepted answers. Where a question
  accepts answers worth different points (e.g. Don't know 0 or Yes +1), the
  reference score is a range, and any category within it counts as agreeing."
  [case]
  (let [lo (reduce + (for [{:keys [n points]} questions]
                       (apply min (map points (get-in case [:truth n])))))
        hi (reduce + (for [{:keys [n points]} questions]
                       (apply max (map points (get-in case [:truth n])))))]
    (set (map (comp :key category) (range lo (inc hi))))))

(defn normalise-answer
  "Turn a model's free-text answer into :yes / :no / :unknown, or nil."
  [raw]
  (when (some? raw)
    (let [s (-> (str raw) str/trim str/lower-case (str/replace #"[^a-z' ]" ""))]
      (cond
        (#{"yes" "y" "true"} s) :yes
        (#{"no" "n" "false"} s) :no
        (re-matches #"unknown|dont know|don't know|do not know|dk|not known|unclear|not stated|not reported|na|n a" s) :unknown
        (str/starts-with? s "yes") :yes
        (str/starts-with? s "no") :no
        :else nil))))
