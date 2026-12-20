(ns naranjo.lean
  "The lean prompt design, built for slow GPUs:
   - the narrative's sentences are numbered and the model cites evidence by
     sentence number, not by copying text;
   - no free-text reasoning by default;
   - Q6 (placebo) and Q7 (drug level) are only put to the model when the
     narrative mentions something relevant;
   - the narrative sits in the system message, so it is an identical prefix
     for every question and the runtime can reuse it (KV cache).
  Pure functions, shared by the app and the offline evaluation."
  (:require [clojure.string :as str]
            [naranjo.core :as core]
            [naranjo.sentences :as sentences]
            [naranjo.label :refer [split-drugs]]))

;; ------------------------------------------------------------------ gating

(def ^:private gates
  {6 {:re #"(?i)placebo|dummy (pill|tablet|capsule)|sham"
      :why "No placebo is mentioned, so this was not put to the model."}
   7 {:re #"(?i)\blevels?\b|concentration|serum|plasma|trough"
      :why "No drug level or concentration is mentioned, so this was not put to the model."}})

(defn gated
  "If question n can be answered without the model, returns
  {:answer :unknown :flags [...] :source :rule}; otherwise nil."
  [n narrative]
  (when-let [{:keys [re why]} (gates n)]
    (when-not (re-find re narrative)
      {:answer :unknown :evidence [] :flags [why] :source :rule})))

;; ------------------------------------------------------------------ prompts

(defn- suspect-lines
  "The suspect drug line, plus other products given when the drug field lists
  several (the first is the suspect). A single drug gives exactly the
  original wording, so evaluated prompts are unchanged."
  [drug]
  (let [[suspect & others] (split-drugs drug)]
    (str "Suspect drug: " (or suspect "(not given)") "\n"
         (when (seq others)
           (str "Other drugs or vaccines given (not the suspect): " (str/join ", " others) "\n")))))

(defn system-prompt [{:keys [drug event]} sents]
  (str "You help a pharmacovigilance reviewer apply the Naranjo adverse drug reaction probability scale to ONE case narrative.\n"
       "Use ONLY what the narrative states; do not use outside medical knowledge to fill gaps.\n"
       "If the narrative does not clearly answer a question, the answer is \"unknown\". Never answer \"no\" just because something is not mentioned.\n"
       "The narrative's sentences are numbered. \"evidence\" lists the numbers of the sentences your answer relies on (an empty list if none).\n\n"
       (suspect-lines drug)
       "Adverse event: " (if (str/blank? event) "(not given)" event) "\n\n"
       "Narrative:\n" (sentences/numbered sents)))

(def answer-schema
  {:type "object"
   :properties {:evidence {:type "array" :items {:type "integer"}}
                :answer {:type "string" :enum ["yes" "no" "unknown"]}}
   :required ["evidence" "answer"]})

(defn- guide-lines [guide]
  (str/join "\n" (map #(str "- " %) guide)))

(defn question-prompt [{:keys [n text guide]}]
  (str "Question " n ": " text "\n"
       "How to answer:\n" (guide-lines guide) "\n\n"
       "Reply with JSON only: {\"evidence\": [sentence numbers], \"answer\": \"yes\" | \"no\" | \"unknown\"}"))

(defn all-questions-schema [qs]
  {:type "object"
   :properties (into {} (for [{:keys [n]} qs] [(str "q" n) answer-schema]))
   :required (mapv #(str "q" (:n %)) qs)})

(defn all-questions-prompt [qs]
  (str "Answer each question below.\n\n"
       (str/join "\n\n" (for [{:keys [n text guide]} qs]
                          (str "q" n ": " text "\n" (guide-lines guide))))
       "\n\nReply with JSON only, one entry per question: "
       "{" (str/join ", " (for [{:keys [n]} qs] (str "\"q" n "\": {\"evidence\": [...], \"answer\": \"...\"}"))) "}"))

;; ------------------------------------------------------------------ results

(defn interpret
  "Turn one parsed model answer ({:answer \"yes\" :evidence [3]}) into a result.
  A Yes/No that cites no valid sentence becomes :unknown (the evidence rule)."
  [sents parsed]
  (let [raw (when parsed (core/normalise-answer (:answer parsed)))
        ids (sentences/valid-ids sents (let [e (:evidence parsed)] (if (sequential? e) e [])))
        base {:raw raw :evidence ids :source :model
              :flags (if parsed [] ["The model's reply could not be read."])}]
    (if (and (#{:yes :no} raw) (empty? ids))
      (assoc base :answer :unknown
             :flags [(str "The model answered " (if (= raw :yes) "Yes" "No")
                          " without citing a sentence, so this was set to Don't know.")])
      (assoc base :answer (or raw :unknown)))))

(defn evidence-spans
  "Character spans of the cited sentences, for highlighting."
  [sents ids]
  (let [by-id (into {} (map (juxt :id :span)) sents)]
    (keep by-id ids)))
