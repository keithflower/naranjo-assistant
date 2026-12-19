(ns naranjo.prompts
  "Model choices, prompts and the quote rule. Pure, so it is shared by the app
  and the tests (and loads on the JVM too)."
  (:require [clojure.string :as str]))

;; Curated choices. The quantisation suffix is chosen at runtime
;; (f16 if the GPU supports shader-f16, otherwise f32).
(def curated
  "Suggested models, best first. Chosen from the offline evaluation
  (eval/RESULTS.md): Qwen3.5 4B was most accurate; Qwen3.5 2B is the fallback
  for machines short of memory (its mistakes are mostly a cautious Don't know).
  Qwen3 1.7B is left out: it answered Yes too readily."
  [{:base "Qwen3.5-4B" :label "Qwen3.5 4B" :note "recommended"}
   {:base "Qwen3.5-2B" :label "Qwen3.5 2B" :note "lite, for 8 GB machines"}
   {:base "Qwen3-4B" :label "Qwen3 4B" :note nil}
   {:base "Qwen3.5-9B" :label "Qwen3.5 9B" :note "large"}
   {:base "Qwen3-8B" :label "Qwen3 8B" :note "large"}
   {:base "Llama-3.2-3B-Instruct" :label "Llama 3.2 3B" :note "not evaluated"}
   {:base "Phi-3.5-mini-instruct" :label "Phi-3.5 mini" :note "not evaluated"}])

(def default-base "Qwen3.5-4B")

(defn model-id-for [base f16?]
  (str base "-" (if f16? "q4f16_1" "q4f32_1") "-MLC"))

(defn supports-thinking? [model-id]
  (boolean (re-find #"(?i)^qwen3" (or model-id ""))))

(def system-prompt
  "You help a pharmacovigilance reviewer apply the Naranjo adverse drug reaction probability scale to ONE case narrative.
You answer ONE question at a time, using ONLY what the narrative states. Do not use outside medical knowledge to fill gaps.
If the narrative does not clearly answer the question, the answer is \"unknown\". Never answer \"no\" just because something is not mentioned.
The \"evidence\" field must be copied word for word from the narrative (one sentence or phrase), or be an empty string if nothing in the narrative is relevant.")

(def answer-schema
  {:type "object"
   :properties {:evidence {:type "string"}
                :reasoning {:type "string"}
                :answer {:type "string" :enum ["yes" "no" "unknown"]}}
   :required ["evidence" "reasoning" "answer"]})

(def terms-schema
  {:type "object"
   :properties {:terms {:type "array" :items {:type "string"}}}
   :required ["terms"]})

(defn question-prompt [{:keys [n text guide]} {:keys [drug event narrative]} think?]
  (str "Suspect drug: " (if (str/blank? drug) "(not given)" drug) "\n"
       "Adverse event: " (if (str/blank? event) "(not given)" event) "\n\n"
       "<narrative>\n" narrative "\n</narrative>\n\n"
       "Question " n ": " text "\n\n"
       "How to answer:\n" (str/join "\n" (map #(str "- " %) guide)) "\n\n"
       (if think? "Think it through, then end your reply with" "Reply with")
       " a JSON object only, in this form:\n"
       "{\"evidence\": \"<exact words copied from the narrative, or empty string>\", \"reasoning\": \"<one or two short sentences>\", \"answer\": \"yes\" | \"no\" | \"unknown\"}"))

(defn- yes-no [a] (if (= a :yes) "Yes" "No"))

(defn apply-quote-rule
  "A Yes/No whose quote can't be found in the narrative becomes :unknown."
  [{:keys [answer quote] :as r}]
  (if (and (#{:yes :no} answer) (#{:none :empty} (:status quote)))
    (-> r
        (assoc :answer :unknown)
        (update :flags conj
                (if (= :empty (:status quote))
                  (str "The model answered " (yes-no answer) " without quoting the narrative, so this was set to Don't know.")
                  (str "The model answered " (yes-no answer) ", but its quote isn't in the narrative, so this was set to Don't know."))))
    r))
