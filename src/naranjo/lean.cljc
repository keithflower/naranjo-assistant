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

(def q5-knowledge-line
  "Experimental extra guidance for Q5 (see eval/RESULTS.md)."
  "For this question you may use general medical knowledge to judge whether something the narrative mentions (an illness, infection, injury, another drug or vaccine) is a recognised cause of this kind of event. The thing itself must be in the narrative; cite the sentence that mentions it.")

(defn question-prompt
  "The prompt for one question. context is optional reference text that is not
  part of the narrative (e.g. FDA label findings for other products given).
  q5-knowledge? adds q5-knowledge-line to Q5."
  ([q] (question-prompt q nil))
  ([{:keys [n text guide]} {:keys [context q5-knowledge?]}]
   (let [guide (cond-> (vec guide) (and q5-knowledge? (= n 5)) (conj q5-knowledge-line))]
     (str "Question " n ": " text "\n"
          "How to answer:\n" (guide-lines guide) "\n"
          (when-not (str/blank? context)
            (str "\nReference information (from FDA labels, not from the narrative; you may use it for this question):\n"
                 context "\n"))
          "\nReply with JSON only: {\"evidence\": [sentence numbers], \"answer\": \"yes\" | \"no\" | \"unknown\"}"))))

;; ------------------------------------------------------------------ explanations

(defn answer-meaning
  "The question's own guidance line for an answer, e.g. for Q5 yes: \"yes: the
  narrative describes another illness ... that could BY ITSELF explain the event.\""
  [{:keys [guide]} answer]
  (first (filter #(str/starts-with? % (str (name answer) ":")) guide)))

(defn explain-instruction
  "What Explain asks for: a verdict word first, so disagreement can be shown
  instead of buried in the text. Restating what the answer means matters for
  reverse-scored questions (Q5: Yes = other causes exist), which small models
  otherwise misread."
  [{:keys [n] :as q} answer evidence]
  (str "The proposed answer to question " n " is \"" (name answer) "\""
       (when (seq evidence)
         (str ", citing sentence" (when (> (count evidence) 1) "s") " " (str/join ", " evidence)))
       "."
       (when-let [m (answer-meaning q answer)] (str " That answer means: " (str/replace m #"^\w+:\s*" "")))
       " Start your reply with AGREE if the narrative (and any reference information above) supports this answer, "
       "or DISAGREE if it doesn't. Then, in two or three short sentences of plain text (no JSON), say what supports or contradicts it. "
       "Do not end with an answer of your own."))

(defn parse-explanation
  "{:text :disagrees? :suggested} from an Explain reply. Reads a leading
  AGREE/DISAGREE, and also a trailing \"Answer: x\" that differs from the
  answer (small models add one even when asked not to); both are removed."
  [text answer]
  (let [t (str/trim (str/replace (str text) #"<think>[\s\S]*?</think>" ""))
        [_ verdict] (re-find #"(?i)^\**\s*(agree|disagree)\b" t)
        t (str/trim (str/replace t #"(?i)^\**\s*(agree|disagree)\b\**[\s:.,\-–—]*" ""))
        [tail said] (re-find #"(?i)\n?\s*\**(?:final\s+)?answer\**\s*[:=]\s*\**\"?(yes|no|unknown|don't know)\"?\**\.?\s*$" t)
        t (if tail (str/trim (subs t 0 (- (count t) (count tail)))) t)
        said (some-> said str/lower-case (#(if (= % "don't know") "unknown" %)) keyword)
        disagrees? (or (= "disagree" (some-> verdict str/lower-case))
                       (and said (not= said answer)))]
    {:text t
     :disagrees? (boolean disagrees?)
     :suggested (when (and said (not= said answer)) said)}))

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
