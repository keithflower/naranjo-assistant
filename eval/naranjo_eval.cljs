(ns naranjo-eval
  "Offline quality check: run the synthetic cases against any OpenAI-compatible
  chat endpoint (llama.cpp's llama-server, Ollama, LM Studio...) using the same
  .cljc scoring and prompt code as the app.

  Usage (from the repository root):
    npx nbb --classpath src:eval eval/naranjo_eval.cljs \\
      --url http://127.0.0.1:8080 --label Qwen3-4B-Q4_K_M --mode lean-per-q \\
      [--model qwen3:4b] [--out eval/results]

  Modes:
    lean-per-q   numbered sentences, evidence by sentence number, no reasoning,
                 Q6/Q7 gated, one call per question (narrative prefix cached)
    lean-chain   as lean-per-q, but asked as one growing conversation (how WebLLM
                 reuses its cache)
    lean-all     as lean-per-q, but all remaining questions in one call
    current      the original design: quoted evidence + reasoning, one call per question"
  (:require ["fs" :as fs]
            ["path" :as path]
            [cljs.reader :as reader]
            [clojure.string :as str]
            [promesa.core :as p]
            [naranjo.core :as core]
            [naranjo.lean :as lean]
            [naranjo.prompts :as prompts]
            [naranjo.reply :refer [parse-reply]]
            [naranjo.sentences :as sentences]
            [naranjo.verify :as verify]))

;; ------------------------------------------------------------------ args & IO

(defn parse-args [args]
  (loop [[k v & more] args, m {:url "http://127.0.0.1:8080" :mode "lean-per-q" :out "eval/results" :cases "src/naranjo/cases.edn"}]
    (if k (recur more (assoc m (keyword (str/replace k #"^--" "")) v)) m)))

(defn load-cases [file]
  (reader/read-string (str (fs/readFileSync file "utf8"))))

(defn now [] (js/Date.now))

;; ------------------------------------------------------------------ model call

(defn chat!
  "POST a chat completion. Returns {:text :usage :timings :ms}."
  [{:keys [url model]} messages schema max-tokens]
  (let [t0 (now)
        body (cond-> {:messages messages
                      :temperature 0
                      :max_tokens max-tokens
                      :stream false
                      :cache_prompt true
                      :chat_template_kwargs {:enable_thinking false}}
               model (assoc :model model)
               schema (assoc :response_format {:type "json_schema"
                                               :json_schema {:name "answer" :schema schema}}))]
    (p/let [res (js/fetch (str url "/v1/chat/completions")
                          #js {:method "POST"
                               :headers #js {"Content-Type" "application/json"}
                               :body (js/JSON.stringify (clj->js body))})
            json (.json res)]
      (let [r (js->clj json :keywordize-keys true)]
        (when-not (.-ok res)
          (throw (ex-info (str "HTTP " (.-status res) ": " (pr-str r)) {})))
        {:text (or (get-in r [:choices 0 :message :content]) "")
         :usage (:usage r)
         :timings (:timings r)
         :ms (- (now) t0)}))))

(defn- call-stats [{:keys [usage timings ms]}]
  {:calls 1
   :prompt-tokens (or (:prompt_tokens usage) 0)
   :prompt-processed (or (:prompt_n timings) (:prompt_tokens usage) 0)
   :output-tokens (or (:completion_tokens usage) 0)
   :ms ms})

(defn- add-stats [a b] (merge-with + a b))
(def zero-stats {:calls 0 :prompt-tokens 0 :prompt-processed 0 :output-tokens 0 :ms 0})

;; ------------------------------------------------------------------ modes

(defn parse-reply*
  "Per-question replies are a single {answer, evidence} object; parse-reply
  finds it. The all-at-once reply is keyed by q2..q10 and contains such
  objects nested inside, so the whole text must be parsed first, or
  parse-reply would return the last nested object instead."
  [text]
  (let [whole (try (js->clj (js/JSON.parse (str/trim text)) :keywordize-keys true)
                   (catch :default _ nil))]
    (if (map? whole) whole (parse-reply text))))

(defn run-lean-per-q [opts c]
  (let [sents (sentences/split-sentences (:narrative c))
        system {:role "system" :content (lean/system-prompt c sents)}]
    (p/loop [qs core/questions-for-model, answers {}, stats zero-stats]
      (if (empty? qs)
        {:answers answers :stats stats}
        (let [q (first qs)]
          (if-let [g (lean/gated (:n q) (:narrative c))]
            (p/recur (rest qs) (assoc answers (:n q) g) stats)
            (p/let [r (chat! opts [system {:role "user" :content (lean/question-prompt q {:q5-knowledge? (= "yes" (:q5-knowledge opts))})}] lean/answer-schema 60)]
              (p/recur (rest qs)
                       (assoc answers (:n q) (lean/interpret sents (parse-reply* (:text r))))
                       (add-stats stats (call-stats r))))))))))

(defn run-lean-chain
  "As lean-per-q, but the questions are asked as one growing conversation
  (system, q2, a2, q3, a3, ...), which is how WebLLM can reuse its cache:
  it only keeps the cache when a request continues the previous conversation."
  [opts c]
  (let [sents (sentences/split-sentences (:narrative c))
        system {:role "system" :content (lean/system-prompt c sents)}]
    (p/loop [qs core/questions-for-model, history [system], answers {}, stats zero-stats]
      (if (empty? qs)
        {:answers answers :stats stats}
        (let [q (first qs)]
          (if-let [g (lean/gated (:n q) (:narrative c))]
            (p/recur (rest qs) history (assoc answers (:n q) g) stats)
            (let [msgs (conj history {:role "user" :content (lean/question-prompt q {:q5-knowledge? (= "yes" (:q5-knowledge opts))})})]
              (p/let [r (chat! opts msgs lean/answer-schema 60)]
                (p/recur (rest qs)
                         (conj msgs {:role "assistant" :content (:text r)})
                         (assoc answers (:n q) (lean/interpret sents (parse-reply* (:text r))))
                         (add-stats stats (call-stats r)))))))))))

(defn run-lean-all [opts c]
  (let [sents (sentences/split-sentences (:narrative c))
        system {:role "system" :content (lean/system-prompt c sents)}
        gated (into {} (keep (fn [q] (when-let [g (lean/gated (:n q) (:narrative c))] [(:n q) g]))) core/questions-for-model)
        asked (remove #(gated (:n %)) core/questions-for-model)]
    (p/let [r (chat! opts [system {:role "user" :content (lean/all-questions-prompt asked)}]
                     (lean/all-questions-schema asked) (* 30 (count asked)))
            parsed (parse-reply* (:text r))]
      {:answers (merge gated
                       (into {} (for [{:keys [n]} asked]
                                  [n (lean/interpret sents (get parsed (keyword (str "q" n))))])))
       :stats (call-stats r)})))

(defn run-current [opts c]
  (p/loop [qs core/questions-for-model, answers {}, stats zero-stats]
    (if (empty? qs)
      {:answers answers :stats stats}
      (let [q (first qs)
            messages [{:role "system" :content prompts/system-prompt}
                      {:role "user" :content (prompts/question-prompt q c false)}]]
        (p/let [r (chat! opts messages prompts/answer-schema 400)]
          (let [obj (parse-reply (:text r))
                raw (when obj (core/normalise-answer (:answer obj)))
                ev (if (string? (:evidence obj)) (:evidence obj) "")
                res (prompts/apply-quote-rule {:answer (or raw :unknown) :raw raw :flags []
                                               :quote (verify/locate-quote ev (:narrative c))})]
            (p/recur (rest qs) (assoc answers (:n q) res) (add-stats stats (call-stats r)))))))))

(def modes {"lean-per-q" run-lean-per-q "lean-chain" run-lean-chain "lean-all" run-lean-all "current" run-current})

;; ------------------------------------------------------------------ scoring

(defn score-case [c {:keys [answers stats]}]
  (let [truth (:truth c)
        ns (map :n core/questions-for-model)
        final (into {} (for [n ns] [n (get-in answers [n :answer] :unknown)]))
        raw (into {} (for [n ns] [n (get-in answers [n :raw] (get-in answers [n :answer]))]))
        s-pred (core/total-score (assoc final 1 (first (get truth 1))))
        s-truth (core/total-score (core/canonical-answers c))]
    {:id (:id c)
     :final final
     :raw raw
     :gated (set (for [n ns :when (= :rule (get-in answers [n :source]))] n))
     :correct (into {} (for [n ns] [n (boolean (some #{(final n)} (truth n)))]))
     :raw-correct (into {} (for [n ns] [n (boolean (some #{(raw n)} (truth n)))]))
     :score-pred s-pred :score-truth s-truth
     :cat-ok (contains? (core/reference-categories c) (:key (core/category s-pred)))
     :stats stats}))

(defn mean [xs] (if (seq xs) (/ (reduce + xs) (count xs)) 0))
(defn pct [x] (str (js/Math.round (* 100 x)) "%"))

(defn summarise [label mode scored]
  (let [ns (map :n core/questions-for-model)
        cells (mapcat (comp vals :correct) scored)
        raw-cells (mapcat (comp vals :raw-correct) scored)]
    {:label label :mode mode :n-cases (count scored)
     :accuracy (mean (map #(if % 1 0) cells))
     :raw-accuracy (mean (map #(if % 1 0) raw-cells))
     :category-agreement (mean (map #(if (:cat-ok %) 1 0) scored))
     :mean-abs-score-error (mean (map #(js/Math.abs (- (:score-pred %) (:score-truth %))) scored))
     :per-question (into {} (for [n ns] [n (mean (map #(if (get-in % [:correct n]) 1 0) scored))]))
     :per-case-stats (into {} (for [k (keys zero-stats)] [k (mean (map #(get-in % [:stats k]) scored))]))
     :cases scored}))

(defn summary-line [{:keys [label mode accuracy raw-accuracy category-agreement mean-abs-score-error per-question per-case-stats]}]
  (str label " | " mode
       " | correct " (pct accuracy) " (raw " (pct raw-accuracy) ")"
       " | category " (pct category-agreement)
       " | score err " (.toFixed mean-abs-score-error 1)
       " | " (str/join " " (for [[n v] (sort per-question)] (str "Q" n ":" (pct v))))
       " | per case: " (.toFixed (:calls per-case-stats) 1) " calls, "
       (js/Math.round (:prompt-processed per-case-stats)) " prompt tok processed, "
       (js/Math.round (:output-tokens per-case-stats)) " output tok, "
       (.toFixed (/ (:ms per-case-stats) 1000) 1) " s here"))

;; ------------------------------------------------------------------ main

(defn main [& args]
  (let [{:keys [label mode out cases] :as opts} (parse-args args)
        run (modes mode)
        cs (load-cases cases)]
    (when-not (and label run)
      (println "Need --label and --mode (lean-per-q | lean-chain | lean-all | current)")
      (js/process.exit 1))
    (p/let [scored (p/loop [cs cs, out []]
                     (if (empty? cs)
                       out
                       (p/let [c (first cs)
                               r (run opts c)
                               s (score-case c r)]
                         (println (str "  " (:id c) ": " (pct (mean (map #(if % 1 0) (vals (:correct s)))))
                                       " correct, score " (:score-pred s) "/" (:score-truth s)
                                       ", " (.toFixed (/ (get-in s [:stats :ms]) 1000) 1) "s"))
                         (p/recur (rest cs) (conj out s)))))
            summary (summarise label mode scored)]
      (fs/mkdirSync out #js {:recursive true})
      (fs/writeFileSync (path/join out (str label "--" mode ".edn")) (pr-str summary))
      (println (summary-line summary)))))

(apply main *command-line-args*)
