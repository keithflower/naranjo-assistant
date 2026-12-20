(ns naranjo.stats
  "Speed figures from model calls. Rates are token-weighted (total tokens
  divided by total time), not an average of per-call rates: a short follow-up
  question has a high fixed overhead, so averaging per-call rates understates
  the real reading speed.")

(def zero {:calls 0 :prompt-tokens 0 :output-tokens 0 :prefill-s 0 :decode-s 0 :ms 0})

#?(:clj (defn- nan? [x] (and (double? x) (Double/isNaN x)))
   :cljs (defn- nan? [x] (js/isNaN x)))

(defn- number-or-nil [x] (when (and (number? x) (not (nan? x))) x))

(defn add-call
  "Add one call's usage (OpenAI-style, with WebLLM's :extra timings) to stats.
  Cloud engines add :cost_usd, summed into :cost-usd (absent for local models).
  prompt_tokens is the number of tokens actually read in that call (WebLLM
  excludes tokens reused from the previous turn)."
  [stats usage ms]
  (let [pt (or (number-or-nil (:prompt_tokens usage)) 0)
        ot (or (number-or-nil (:completion_tokens usage)) 0)
        {:keys [prefill_tokens_per_s decode_tokens_per_s time_to_first_token_s time_per_output_token_s]} (:extra usage)
        pf-s (cond (number-or-nil time_to_first_token_s) time_to_first_token_s
                   (and (number-or-nil prefill_tokens_per_s) (pos? prefill_tokens_per_s)) (/ pt prefill_tokens_per_s)
                   :else 0)
        dc-s (cond (and (number-or-nil time_per_output_token_s) (pos? time_per_output_token_s)) (* ot time_per_output_token_s)
                   (and (number-or-nil decode_tokens_per_s) (pos? decode_tokens_per_s)) (/ ot decode_tokens_per_s)
                   :else 0)]
    (-> (merge zero stats)
        (update :calls inc)
        (update :prompt-tokens + pt)
        (update :output-tokens + ot)
        (update :prefill-s + pf-s)
        (update :decode-s + dc-s)
        (update :ms + (or (number-or-nil ms) 0))
        (cond-> (number-or-nil (:cost_usd usage))
          (update :cost-usd (fnil + 0) (:cost_usd usage))))))

(defn rates
  "{:prefill tokens/s reading, :decode tokens/s writing}, or nil where unknown."
  [{:keys [prompt-tokens output-tokens prefill-s decode-s]}]
  {:prefill (when (and prefill-s (pos? prefill-s)) (/ prompt-tokens prefill-s))
   :decode (when (and decode-s (pos? decode-s)) (/ output-tokens decode-s))})
