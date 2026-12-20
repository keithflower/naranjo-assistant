(ns naranjo.llm
  "Local LLM engines (WebLLM in the browser, or a mock for UI testing) and the
  lean assessment flow: numbered sentences, evidence by sentence number, one
  question per turn of a single growing conversation (so WebLLM keeps the
  narrative in its cache), Q6/Q7 answered by rule when nothing relevant is
  mentioned, and explanations only on request."
  (:require [clojure.string :as str]
            [goog.object :as gobj]
            [promesa.core :as p]
            [shadow.esm :refer [dynamic-import]]
            [naranjo.core :as core]
            [naranjo.lean :as lean]
            [naranjo.sentences :as sentences]
            [naranjo.reply :refer [parse-reply]]
            [naranjo.prompts :refer [supports-thinking?]]
            [naranjo.stats :as stats]))

(def webllm-version "0.2.89")
(def webllm-url (str "https://esm.run/@mlc-ai/web-llm@" webllm-version))

(defonce ^:private lib (atom nil))

(defn loaded-webllm
  "The WebLLM module if it has been loaded, else nil."
  []
  @lib)

(defn load-webllm
  "Promise of the WebLLM module, loaded once from the CDN (version pinned)."
  []
  (if-let [l @lib]
    (p/resolved l)
    (p/let [l (dynamic-import webllm-url)]
      (reset! lib l)
      l)))

;; ------------------------------------------------------------------ engines

(defprotocol Engine
  (load! [this model-id on-progress] "Promise; on-progress gets {:progress :text}.")
  (chat [this opts] "Promise of {:text :finish :usage}. opts: :messages :schema :max-tokens")
  (interrupt! [this])
  (current-model [this]))

(defn- progress-fn [on-progress]
  (fn [^js report]
    (on-progress {:progress (gobj/get report "progress" 0)
                  :text (gobj/get report "text" "Loading…")})))

(defn- create-engine [^js webllm model-id on-progress]
  (let [opts #js {:initProgressCallback (progress-fn on-progress)}
        worker (try (js/Worker. "worker.js" #js {:type "module"})
                    (catch :default e
                      (js/console.warn "Web worker unavailable, running on main thread" e)
                      nil))]
    (if worker
      (.CreateWebWorkerMLCEngine webllm worker model-id opts)
      (.CreateMLCEngine webllm model-id opts))))

(defn webllm-engine []
  (let [engine (atom nil)
        model (atom nil)]
    (reify Engine
      (load! [_ model-id on-progress]
        (p/let [webllm (load-webllm)
                _ (if-let [^js e @engine]
                    (do (.setInitProgressCallback e (progress-fn on-progress))
                        (.reload e model-id))
                    (p/let [e (create-engine webllm model-id on-progress)]
                      (reset! engine e)))]
          (reset! model model-id)))

      (chat [_ {:keys [messages schema max-tokens]}]
        (let [req (cond-> {:messages messages :max_tokens max-tokens :stream false :temperature 0}
                    schema (assoc :response_format {:type "json_object" :schema (js/JSON.stringify (clj->js schema))})
                    (supports-thinking? @model) (assoc :extra_body {:enable_thinking false}))
              ^js completions (-> @engine (gobj/get "chat") (gobj/get "completions"))]
          (p/let [r (.create completions (clj->js req))]
            (let [r (js->clj r :keywordize-keys true)
                  c (first (:choices r))]
              {:text (or (get-in c [:message :content]) "")
               :finish (:finish_reason c)
               :usage (:usage r)}))))

      (interrupt! [_]
        (when-let [^js e @engine] (.interruptGenerate e)))

      (current-model [_] @model))))

(defn mock-engine
  "Development-only stand-in used with ?mock in the URL, so the interface can
  be exercised without a GPU. It is NOT a model: for the built-in examples it
  returns the reference answers. The page shows a banner whenever it is active."
  [cases]
  (let [model (atom "MOCK (not a model)")]
    (reify Engine
      (load! [_ model-id on-progress]
        (p/let [_ (on-progress {:progress 0 :text "Mock loading 0%"})
                _ (p/delay 100)
                _ (on-progress {:progress 0.5 :text "Mock loading 50%"})
                _ (p/delay 100)
                _ (on-progress {:progress 1 :text "Mock loading 100%"})]
          (reset! model (str "MOCK (" model-id ")"))))

      (chat [_ {:keys [messages]}]
        (p/let [_ (p/delay 30)]
          (let [system (:content (first messages))
                _ (when (str/includes? system "SIMULATE_GPU_LOSS")
                    (throw (js/Error. "Device was lost (simulated by the mock engine)")))
                u (:content (peek messages))
                usage {:prompt_tokens 500 :completion_tokens 10
                       :extra {:prefill_tokens_per_s 250 :decode_tokens_per_s 12}}]
            (cond
              (str/includes? u "TERMS_REQUEST")
              (let [ev (second (re-find #"Adverse event: (.*)" u))]
                {:text (js/JSON.stringify (clj->js {:terms [ev]})) :finish "stop" :usage usage})

              (str/includes? u "EXPLAIN_REQUEST")
              {:text "Mock explanation: the cited sentence states this directly." :finish "stop" :usage usage}

              :else
              (let [qn (js/parseInt (second (re-find #"Question (\d+):" u)))
                    c (first (filter #(str/includes? system (sentences/numbered (sentences/split-sentences (:narrative %)))) cases))
                    answer (if c (first (get-in c [:truth qn])) :unknown)]
                {:text (js/JSON.stringify (clj->js {:evidence (if (= answer :unknown) [] [1]) :answer (name answer)}))
                 :finish "stop" :usage usage})))))

      (interrupt! [_] nil)
      (current-model [_] @model))))

;; ------------------------------------------------------------------ assessment

(defn fatal-error?
  "Errors after which the engine can't be used again until the model is
  reloaded (typically the GPU running out of memory), or after which a cloud
  API won't answer (bad key, no credit)."
  [msg]
  (boolean (re-find #"(?i)disposed|device was lost|device lost|instance reference|out of memory|cloud api stopped" (str msg))))

(defn gpu-error?
  "Is this fatal error a local GPU problem (rather than a cloud API one)?"
  [msg]
  (and (fatal-error? msg) (not (re-find #"(?i)cloud api stopped" (str msg)))))

(defn- now [] (js/performance.now))

(defn assess-case!
  "Answer Q2-Q10 for one case. Questions are asked as one growing conversation
  so the narrative is read once. on-answer is called as (on-answer n result)
  as each answer arrives. stop? is an atom checked between questions.
  context maps question numbers to reference text (e.g. label findings for Q5).
  Promise of {:answers {n result} :sentences [...] :stats {...}}."
  [engine case-input {:keys [on-answer stop? context q5-knowledge?]
                      :or {on-answer (fn [_ _]) stop? (atom false)}}]
  (let [t0 (now)
        sents (sentences/split-sentences (:narrative case-input))
        system {:role "system" :content (lean/system-prompt case-input sents)}]
    (p/loop [qs core/questions-for-model, history [system], answers {}, st stats/zero]
      (cond
        (or (empty? qs) @stop?)
        {:answers answers :sentences sents :stats (assoc st :wall-ms (- (now) t0))}

        :else
        (let [{:keys [n] :as q} (first qs)]
          (if-let [g (lean/gated n (:narrative case-input))]
            (do (on-answer n g)
                (p/recur (rest qs) history (assoc answers n g) st))
            (let [msgs (conj history {:role "user" :content (lean/question-prompt q {:context (get context n)
                                                                                     :q5-knowledge? q5-knowledge?})})
                  tq (now)]
              (-> (p/let [r (chat engine {:messages msgs :schema lean/answer-schema :max-tokens 60})]
                    (let [res0 (lean/interpret sents (parse-reply (:text r)))
                          res (assoc res0 :spans (vec (lean/evidence-spans sents (:evidence res0))))]
                      (on-answer n res)
                      (p/recur (rest qs)
                               (conj msgs {:role "assistant" :content (:text r)})
                               (assoc answers n res)
                               (stats/add-call st (:usage r) (- (now) tq)))))
                  (p/catch (fn [e]
                             (let [msg (str (or (ex-message e) e))
                                   res {:answer :unknown :raw nil :evidence [] :spans [] :source :model
                                        :flags [(str "Model error: " msg)]}]
                               (on-answer n res)
                               (if (fatal-error? msg)
                                 ;; the engine is unusable: stop rather than fail every remaining question
                                 {:answers (assoc answers n res) :sentences sents :fatal msg
                                  :stats (assoc st :wall-ms (- (now) t0))}
                                 ;; an error ends the conversation; continue with a fresh one
                                 (p/recur (rest qs) [system] (assoc answers n res) st)))))))))))))

(defn explain!
  "Ask the model why an answer is or isn't supported. Promise of
  {:text :disagrees? :suggested} (see lean/parse-explanation). A separate
  request, so it costs one extra read of the narrative. context is the same
  reference text the question was asked with."
  ([engine case-input sents q answer] (explain! engine case-input sents q answer nil))
  ([engine case-input sents {:keys [n] :as q} {:keys [answer evidence]} context]
   (let [system {:role "system" :content (lean/system-prompt case-input sents)}
         user {:role "user"
               :content (str "EXPLAIN_REQUEST\n" (lean/question-prompt q {:context context}) "\n"
                             (lean/explain-instruction q answer evidence))}]
     (p/let [r (chat engine {:messages [system user] :max-tokens 180})]
       (lean/parse-explanation (:text r) answer)))))

(defn event-terms
  "Promise of label-style synonyms for the event (used for the Q1 label search)."
  [engine event]
  (let [schema {:type "object"
                :properties {:terms {:type "array" :items {:type "string"}}}
                :required ["terms"]}
        messages [{:role "system" :content "You list medical terminology. Reply with JSON only."}
                  {:role "user"
                   :content (str "TERMS_REQUEST\nAdverse event: " event "\n"
                                 "List up to 8 terms a US drug label might use for this adverse event: the term itself, medical synonyms, US spelling, and closely related wording (e.g. \"muscle breakdown\" -> \"rhabdomyolysis\", \"myopathy\"). Single words or short phrases only.\n"
                                 "Reply as {\"terms\": [\"...\", \"...\"]}")}]]
    (-> (chat engine {:messages messages :schema schema :max-tokens 120})
        (p/then (fn [{:keys [text]}]
                  (let [terms (:terms (parse-reply text))]
                    (if (sequential? terms)
                      (->> terms (filter string?) (remove str/blank?) (take 10) vec)
                      []))))
        (p/catch (fn [e] (js/console.warn "term expansion failed" e) [])))))

(defn mean [xs]
  (let [xs (filter number? xs)]
    (when (seq xs) (/ (reduce + xs) (count xs)))))
