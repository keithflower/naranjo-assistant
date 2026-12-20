(ns naranjo.app
  (:require [clojure.string :as str]
            [cljs.reader :as reader]
            [goog.object :as gobj]
            [promesa.core :as p]
            [reagent.core :as r]
            [reagent.dom.client :as rdc]
            [naranjo.core :as core]
            [naranjo.label :as label]
            [naranjo.label-api :as label-api]
            [naranjo.evidence :as ev]
            [naranjo.llm :as llm]
            [naranjo.prompts :as prompts]
            [naranjo.benchmark :as bench]
            [naranjo.casefile :as casefile]
            [naranjo.envinfo :as envinfo]
            [naranjo.stats :as stats]
            [naranjo.cloud :as cloud]
            [naranjo.cloud-engine :as cloud-engine]
            [naranjo.cases :as cases]))

(def mock? (.has (js/URLSearchParams. js/location.search) "mock"))

(defn blank-answers []
  (into {} (for [{:keys [n]} core/questions] [n {:answer :unknown :source :none :flags []}])))

(defonce state
  (r/atom {:gpu {:ok? false :f16? false :reason nil}
           :model-options {:curated [] :others []}
           :model-id nil
           :model-status {:text "No model loaded" :progress nil}
           :loaded? false
           :loading? false
           ;; where case text goes: {:kind :local} or {:kind :anthropic|:openai :url ...}
           :active {:kind :local}
           :cloud {:anthropic {:model cloud/default-claude-model :key ""}
                   :openai {:base-url "" :model "" :key ""}
                   :remember? false
                   :reasoning? false
                   ;; destinations (hosts) the user has confirmed, for this session only
                   :acked #{}}
           :tab :assess
           :input {:drug "" :event "" :narrative ""}
           :example-id nil
           :editing? true
           :answers (blank-answers)
           :sentences []
           :pending #{}
           :running? false
           :status ""
           :stats nil
           :snapshot nil
           :label nil
           :hot nil
           :hot-rows #{}
           :explaining #{}
           :check {:running? false :items nil :summary nil}
           :speed {:running? false :result nil :status ""}
           :bench {:running? false :progress 0 :status "" :result nil
                   :local [] :published [] :copied? false
                   :custom nil}}))

(defonce engine (atom nil))        ; the active engine
(defonce local-engine (atom nil))  ; kept so switching back to a local model reuses it
(defonce stop? (atom false))
(defonce prebuilt (atom nil))
(defonce adapter (atom nil))

(defn- now [] (js/performance.now))
(defn- target-value [e] (.. e -target -value))
(defn- err-text [e] (or (ex-message e) (str e)))
(defn- fmt1 [x] (if (number? x) (.toFixed x 1) "–"))
(defn- fmt0 [x] (if (number? x) (.toFixed x 0) "–"))

;; ================================================================== setup

(defn detect-gpu []
  (if-not (exists? js/navigator.gpu)
    (p/resolved {:ok? false :f16? false
                 :reason "This browser doesn't support WebGPU, so the model can't run here. Use a recent version of Chrome or Edge on a desktop or laptop. You can still use a cloud model, or load the examples and score cases by hand."})
    (-> (.requestAdapter (.-gpu js/navigator))
        (p/then (fn [^js a]
                  (if a
                    (do (reset! adapter a)
                        {:ok? true :f16? (.has (.-features a) "shader-f16")})
                    {:ok? false :f16? false
                     :reason "WebGPU is available but no suitable GPU was found. You can still use a cloud model, or load the examples and score cases by hand."})))
        (p/catch (fn [e] {:ok? false :f16? false :reason (str "WebGPU failed to start: " (err-text e))})))))

(defn model-options
  "Options for the model selector. prebuilt is WebLLM's model list (or nil
  before it has loaded, in which case suggested IDs are shown unvalidated)."
  [prebuilt f16?]
  (let [known (when prebuilt (into {} (map (juxt :model_id identity)) prebuilt))
        gb (fn [id] (when-let [mb (get-in known [id :vram_required_MB])]
                      (str " · ~" (.toFixed (/ mb 1024) 1) " GB")))
        curated (for [{:keys [base label note]} prompts/curated
                      :let [id (prompts/model-id-for base f16?)]
                      :when (or (nil? known) (contains? known id))]
                  {:id id :label (str label (when note (str " (" note ")")) (gb id))})
        curated-ids (set (map #(prompts/model-id-for (:base %) f16?) prompts/curated))
        others (for [{:keys [model_id]} prebuilt
                     :when (and (not (curated-ids model_id))
                                (not (re-find #"(?i)vision|embed|snowflake" model_id))
                                (or f16? (not (re-find #"q\df16" model_id))))]
                 {:id model_id :label (str model_id (gb model_id))})]
    {:curated (vec curated) :others (vec others)}))

(defn- set-model-options! [opts]
  (swap! state
         (fn [s]
           (let [ids (set (map :id (concat (:curated opts) (:others opts))))
                 default (prompts/model-id-for prompts/default-base (get-in s [:gpu :f16?]))
                 keep? (or (ids (:model-id s)) (cloud/cloud-id? (:model-id s)))]
             (assoc s
                    :model-options opts
                    :model-id (if keep? (:model-id s) default))))))

(defn- model-record [id]
  (first (filter #(= id (:model_id %)) @prebuilt)))

;; ================================================================== cloud settings

(def cloud-store-key "naranjo-cloud-v1")

(defn- save-cloud!
  "Remember cloud settings. Keys are stored only if the user asked."
  []
  (try
    (let [{:keys [anthropic openai remember?]} (:cloud @state)
          strip (fn [m] (if remember? m (dissoc m :key)))]
      (.setItem js/localStorage cloud-store-key
                (pr-str {:anthropic (strip anthropic) :openai (strip openai) :remember? remember?})))
    (catch :default e (js/console.warn "Could not save settings" e))))

(defn- load-cloud! []
  (try
    (when-let [saved (some-> (.getItem js/localStorage cloud-store-key) reader/read-string)]
      (swap! state update :cloud
             (fn [c] (-> c
                         (update :anthropic merge (select-keys (:anthropic saved) [:model :key]))
                         (update :openai merge (select-keys (:openai saved) [:base-url :model :key]))
                         (assoc :remember? (boolean (:remember? saved)))))))
    (catch :default e (js/console.warn "Could not read saved settings" e))))

(defn set-cloud! [path v]
  (swap! state assoc-in (into [:cloud] path) v)
  (save-cloud!))

(defn forget-keys! []
  (swap! state #(-> % (assoc-in [:cloud :anthropic :key] "") (assoc-in [:cloud :openai :key] "")
                    (assoc-in [:cloud :remember?] false)))
  (save-cloud!))

(defn local-model-id
  "The selected local model, or the default when a cloud model is selected."
  []
  (let [{:keys [model-id gpu]} @state]
    (if (cloud/cloud-id? model-id)
      (prompts/model-id-for prompts/default-base (:f16? gpu))
      model-id)))

;; ================================================================== model

(defn- destination
  "Host that case text would be sent to for this provider."
  [provider cfg]
  (if (= provider :anthropic)
    (cloud/host-of cloud/anthropic-url)
    (cloud/host-of (get-in cfg [:openai :base-url]))))

(defn- cloud-problem
  "Why a cloud connection can't be attempted yet, or nil."
  [provider {:keys [anthropic openai acked] :as cfg}]
  (cond
    (not (contains? acked (destination provider cfg)))
    (if (and (= provider :openai) (str/blank? (:base-url openai)))
      "Enter the server address."
      "Tick the box under the notice first.")
    (and (= provider :anthropic) (str/blank? (:key anthropic))) "Enter your Anthropic API key."
    (and (= provider :openai) (str/blank? (:base-url openai))) "Enter the server address."
    (and (= provider :openai) (not (re-find #"(?i)^https?://" (str/trim (:base-url openai)))))
    "The server address should start with https:// (or http:// for a server on this computer)."
    (and (= provider :openai) (str/blank? (:model openai))) "Enter the model ID."))

(defn- connect-cloud! [provider]
  (let [{:keys [anthropic openai reasoning?] :as cfg} (:cloud @state)]
    (if-let [problem (cloud-problem provider cfg)]
      (do (swap! state assoc :model-status {:text problem :progress nil})
          (p/resolved false))
      (let [eng (case provider
                  :anthropic (cloud-engine/anthropic-engine {:api-key (str/trim (:key anthropic)) :reasoning? reasoning?})
                  :openai (cloud-engine/openai-engine {:base-url (:base-url openai) :api-key (str/trim (:key openai))}))
            model (case provider :anthropic (:model anthropic) :openai (str/trim (:model openai)))
            url (case provider :anthropic cloud/anthropic-url :openai (cloud/normalise-base-url (:base-url openai)))]
        (swap! state assoc :loading? true :loaded? false :model-status {:text "Connecting…" :progress nil})
        (-> (llm/load! eng model (fn [{:keys [text]}] (swap! state assoc :model-status {:text text :progress nil})))
            (p/then (fn [_]
                      (reset! engine eng)
                      (swap! state assoc :loaded? true :loading? false
                             :active {:kind provider :url url}
                             :model-status {:text (str "Connected: " (llm/current-model eng)
                                                       (when (= provider :anthropic) " · billed to your API account"))
                                            :progress nil})
                      true))
            (p/catch (fn [e]
                       (js/console.error e)
                       (swap! state assoc :loading? false
                              :model-status {:text (str/replace (err-text e) cloud/stop-prefix "") :progress nil})
                       false)))))))

(defn load-model!
  "Load the selected model (or connect to the selected cloud provider).
  Returns a promise that resolves to true when ready."
  []
  (let [{:keys [loading? model-id gpu]} @state]
    (cond
      loading? (p/resolved false)

      (cloud/cloud-id? model-id)
      (connect-cloud! (cloud/provider-of model-id))

      (and (not mock?) (not (:ok? gpu)))
      (do (swap! state assoc :model-status {:text "WebGPU isn't available in this browser, so no model can be loaded." :progress nil})
          (p/resolved false))

      :else
      (do
        (swap! state assoc :loading? true :loaded? false :model-status {:text "Starting…" :progress 0})
        (when-not @local-engine
          (reset! local-engine (if mock? (llm/mock-engine cases/cases) (llm/webllm-engine))))
        (reset! engine @local-engine)
        (swap! state assoc :active {:kind :local})
        (-> (llm/load! @engine model-id
                       (fn [{:keys [progress text]}]
                         (swap! state assoc :model-status {:text text :progress progress})))
            (p/then (fn [_]
                      (swap! state assoc :loaded? true :loading? false
                             :model-status {:text (str "Ready: " (llm/current-model @engine)) :progress nil})
                      true))
            (p/catch (fn [e]
                       (js/console.error e)
                       (let [msg (err-text e)
                             network? (re-find #"(?i)failed to fetch|network|load failed" msg)]
                         (swap! state assoc :loading? false
                                :model-status {:text (if network?
                                                       (str "Couldn't download the model (" msg "). Check your connection, or open the \"Will it run here?\" tab.")
                                                       (str "Couldn't load the model: " msg ". If your GPU is short of memory, try Qwen3.5 2B."))
                                               :progress nil}))
                       false)))))))

;; ================================================================== assess

(defn reset-results! []
  (swap! state assoc :answers (blank-answers) :sentences [] :label nil :evidence nil :snapshot nil :stats nil
         :pending #{} :status "" :editing? true :hot nil :hot-rows #{} :explaining #{}))

(defn load-example! [id]
  (if-let [c (cases/example-by-id id)]
    (do (reset-results!)
        (swap! state assoc :example-id id
               :input (select-keys c [:drug :event :narrative])))
    (swap! state assoc :example-id nil)))

(defn- set-q1! [m]
  (swap! state assoc-in [:answers 1] (merge {:source :label :flags []} m)))

(defn- lookup-product
  "Promise of the label findings for one product:
  {:drug :mode :results [{:sum :search}] :decision} or {:drug :none? true}
  or {:drug :error msg}."
  [drug terms]
  (-> (p/let [found (label-api/fetch-labels drug)]
        (if (empty? (:labels found))
          {:drug drug :none? true :vaccine? (label/vaccine-name? drug)
           :vaccine-file-missing? (:vaccine-file-missing? found)}
          (let [results (label/search-labels (:labels found) terms)]
            {:drug drug :mode (:mode found) :results results
             :source (:source found) :generated (:generated found)
             :decision (label/q1-from-labels results drug)})))
      (p/catch (fn [e] (js/console.warn e) {:drug drug :error (err-text e)}))))

(defn q5-label-flags
  "Notes for Q5 when another product given is labelled for the event."
  [others]
  (for [{:keys [drug decision]} others
        :when (= :yes (:answer decision))]
    (str "The FDA label for " drug ", also given, lists this event too: consider it as an alternative cause.")))

(defn- fetch-evidence!
  "PubMed and FAERS counts for the suspect, shown as context only. Runs in
  the background; the assessment doesn't wait for it."
  [suspect terms vaccine?]
  (let [terms (ev/event-terms-for-search (first terms) (rest terms))]
    (swap! state assoc :evidence {:state :loading :drug suspect :vaccine? vaccine?})
    (p/let [pub (label-api/pubmed-case-reports suspect terms)
            faers (if vaccine? nil (label-api/faers-counts suspect terms))]
      (when (= suspect (get-in @state [:evidence :drug]))
        (swap! state assoc :evidence {:state :done :drug suspect :vaccine? vaccine?
                                      :terms terms :pubmed pub :faers faers})))))

(defn run-label-lookup!
  "Look up the FDA labels of every product in the drug field. Q1 comes from
  the first (the suspect); the others are shown and inform Q5. Returns a promise."
  [{:keys [drug event]}]
  (let [[suspect & others] (label/split-drugs drug)]
    (if (or (nil? suspect) (str/blank? event))
      (do (swap! state assoc :label {:state :skipped} :evidence nil)
          (set-q1! {:answer :unknown
                    :flags ["Enter the suspect drug and adverse event to look this up on the FDA label."]})
          (p/resolved nil))
      (do
        (swap! state assoc :label {:state :loading :drug (str/join ", " (cons suspect others))})
        (p/let [extra (if (:loaded? @state) (llm/event-terms @engine event) [])
                terms (vec (distinct (cons event extra)))
                found (p/all (map #(lookup-product % terms) (cons suspect others)))]
          (let [[primary & rest-found] found
                {:keys [decision none? error]} primary]
            ;; not awaited; a vaccine label (from DailyMed) means no FAERS lookup
            (fetch-evidence! suspect terms (or (label/vaccine-name? suspect) (= :dailymed (:source primary))))
            (swap! state assoc :label {:state :done :terms (mapcat label/spelling-variants terms)
                                       :primary primary :others (vec rest-found)})
            (cond
              error (set-q1! {:answer :unknown
                              :flags ["The label lookup failed (network or openFDA problem). Set Q1 by hand."]})
              none? (set-q1! {:answer :unknown
                              :flags [(str "No FDA label found for \"" suspect "\". Set Q1 by hand if you know of published reports.")]})
              :else (set-q1! {:answer (:answer decision) :model-answer (:answer decision)
                              :label-note (:note decision)}))))))))

(defn- stats-line [{:keys [calls wall-ms prompt-tokens output-tokens] :as st}]
  ;; for cloud models the time includes the network and there are no tok/s figures
  (let [{:keys [prefill decode]} (stats/rates st)]
    (str (fmt0 (/ wall-ms 1000)) " s for the model's part · " calls " model call" (when (not= 1 calls) "s")
         " · " prompt-tokens " tokens read, " output-tokens " written"
         (when decode (str " · ~" (fmt0 decode) " tok/s writing"))
         (when prefill (str ", ~" (fmt0 prefill) " tok/s reading"))
         (when-let [c (:cost-usd st)] (str " · ~" (bench/usd c) " (estimate)")))))

(def gpu-lost-text
  "The model stopped working, usually because the GPU ran out of memory. Close other tabs and load the model again, or choose Qwen3.5 2B.")

(defn- engine-lost! [msg]
  (js/console.error "Model engine lost:" msg)
  (swap! state assoc :loaded? false
         :model-status {:text (if (llm/gpu-error? msg)
                                gpu-lost-text
                                (str (str/replace msg cloud/stop-prefix "") " Fix this, then connect again."))
                        :progress nil}))

(defn- question-context
  "Reference text per question from the label lookup: for Q5, other products
  given whose labels list the event."
  []
  (let [{:keys [label snapshot]} @state]
    (when-let [c (label/q5-context (:others label) (str/trim (str (:event snapshot))))]
      {5 c})))

(defn run-assessment! []
  (let [{:keys [running? loading? loaded? input]} @state
        input (update-vals input str/trim)]
    (cond
      (or running? loading?) nil

      (not loaded?)
      (swap! state assoc :status "Load a model first (top of the page). You can also set the answers by hand.")

      (str/blank? (:narrative input))
      (swap! state assoc :status "Paste a narrative first.")

      :else
      (let [t0 (now)
            eng @engine]
        (reset! stop? false)
        (swap! state assoc :running? true :snapshot input :editing? false :stats nil :explaining #{}
               :answers (blank-answers) :pending (set (map :n core/questions))
               :sentences [] :status "Looking up the FDA label…")
        (p/let [_ (run-label-lookup! input)
                _ (swap! state #(-> % (update :pending disj 1) (assoc :status "Asking the model…")))
                {:keys [stats sentences fatal]}
                (llm/assess-case! eng input
                                  {:stop? stop?
                                   :context (question-context)
                                   :on-answer (fn [n res]
                                                (swap! state #(-> %
                                                                  (assoc-in [:answers n] (assoc res :model-answer (:answer res)))
                                                                  (update :pending disj n)
                                                                  (assoc :status (str "Asking the model… (" n " of 10 done)")))))})]
          (when fatal (engine-lost! fatal))
          (when-let [notes (seq (q5-label-flags (get-in @state [:label :others])))]
            (swap! state update-in [:answers 5 :flags] (fnil into []) notes))
          (swap! state assoc :running? false :pending #{} :stats stats :sentences sentences
                 :status (cond
                           fatal "Stopped: the model stopped working (see the message at the top). Answers so far are kept; you can finish by hand."
                           @stop? "Stopped."
                           :else
                           (str "Done in " (fmt0 (/ (- (now) t0) 1000)) " s with " (llm/current-model eng)
                                ". Review each answer; click to change it."))))))))

(defn set-answer! [n v]
  (swap! state update-in [:answers n]
         (fn [{:keys [model-answer source] :as a}]
           (assoc a :answer v
                  :source (cond
                            (and (some? model-answer) (= v model-answer)) (if (= n 1) :label :model)
                            (and (= source :rule) (= v :unknown)) :rule
                            :else :user)))))

(defn explain! [n]
  (let [{:keys [snapshot sentences answers]} @state
        a (answers n)]
    (when (and @engine (:loaded? @state) (not (:running? @state)))
      (swap! state update :explaining conj n)
      (-> (llm/explain! @engine snapshot sentences (core/question-by-n n)
                        {:answer (or (:model-answer a) (:answer a)) :evidence (:evidence a)}
                        (get (question-context) n))
          (p/then (fn [r] (swap! state assoc-in [:answers n :explanation] r)))
          (p/catch (fn [e] (swap! state assoc-in [:answers n :explanation] {:text (str "Couldn't double-check: " (err-text e)) :error? true})))
          (p/then (fn [_] (swap! state update :explaining disj n)))))))

(defn stop! []
  (reset! stop? true)
  (some-> @engine llm/interrupt!))

;; ================================================================== "will it run here?" check

(defn- fetch-ok?
  "Promise of true if the URL can be fetched from this page."
  [url opts]
  (-> (js/fetch url (clj->js (merge {:cache "no-store"} opts)))
      (p/then (fn [^js r] (or (.-ok r) (= 206 (.-status r)))))
      (p/catch (fn [_] false))))

(defn- gpu-info []
  (when-let [^js a @adapter]
    (let [^js info (.-info a)
          ^js limits (.-limits a)
          g (fn [o k] (when o (let [v (gobj/get o k)] (when (and (some? v) (not (str/blank? (str v)))) v))))]
      {:vendor (g info "vendor") :architecture (g info "architecture") :description (g info "description")
       :max-buffer-gb (some-> (g limits "maxBufferSize") (/ 1073741824))
       :max-binding-gb (some-> (g limits "maxStorageBufferBindingSize") (/ 1073741824))})))

(defn- builtin-ai-status []
  (if (exists? js/LanguageModel)
    (-> (.availability js/LanguageModel)
        (p/then str)
        (p/catch (fn [e] (str "error: " (err-text e)))))
    (p/resolved "not present")))

(defn- has-cached? [model-id]
  (if-let [^js l (when-not mock? (llm/loaded-webllm))]
    (-> (.hasModelInCache l model-id) (p/catch (fn [_] nil)))
    (p/resolved nil)))

(defn run-checks! []
  (let [{:keys [gpu]} @state
        model-id (local-model-id)
        rec (model-record model-id)
        hf (:model rec)
        lib-url (:model_lib rec)]
    (swap! state assoc :check {:running? true :items nil :summary nil})
    (p/let [hf-ok (if hf (fetch-ok? (str hf "/resolve/main/mlc-chat-config.json") {}) nil)
            cdn-ok (if hf (fetch-ok? (str hf "/resolve/main/params_shard_0.bin") {:headers {:Range "bytes=0-1023"}}) nil)
            lib-ok (if lib-url (fetch-ok? lib-url {:method "HEAD"}) nil)
            cached (has-cached? model-id)
            ai (builtin-ai-status)]
      (let [info (gpu-info)
            mem (when (exists? js/navigator.deviceMemory) js/navigator.deviceMemory)
            low-mem? (and mem (< mem 8))
            files-ok? (and hf-ok cdn-ok lib-ok)
            items [{:k "Browser" :status :info
                    :text (let [^js uad (.-userAgentData js/navigator)]
                            (envinfo/browser-label
                             {:ua js/navigator.userAgent
                              :brands (when uad (for [^js b (.-brands uad)] {:brand (.-brand b) :version (.-version b)}))
                              :platform (when uad (.-platform uad))}))}
                   {:k "WebGPU" :status (if (:ok? gpu) :ok :bad)
                    :text (if (:ok? gpu) "Available" (or (:reason gpu) "Not available"))}
                   {:k "Graphics" :status :info
                    :text (if info
                            (str (envinfo/gpu-label info)
                                 (when (:max-buffer-gb info) (str " · largest buffer " (fmt1 (:max-buffer-gb info)) " GB")))
                            "–")}
                   {:k "Half precision (f16)" :status (if (:f16? gpu) :ok :warn)
                    :text (if (:f16? gpu) "Supported: smaller, faster model builds"
                              "Not supported: the app uses f32 builds, which are larger and slower")}
                   {:k "Memory" :status (cond (nil? mem) :info low-mem? :warn :else :ok)
                    :text (cond (nil? mem) "Not reported by this browser"
                                (>= mem 8) "At least 8 GB (browsers don't report more than this)"
                                :else (str "About " mem " GB: use Qwen3.5 2B"))}
                   {:k "Model files (Hugging Face)" :status (case [hf-ok cdn-ok] [true true] :ok [nil nil] :info :bad)
                    :text (cond (nil? hf) "Model list not loaded yet"
                                (and hf-ok cdn-ok) "Reachable"
                                hf-ok "huggingface.co is reachable, but its download servers (*.hf.co) are blocked"
                                :else "Blocked from this network")}
                   {:k "Model code (GitHub)" :status (case lib-ok true :ok nil :info :bad)
                    :text (case lib-ok true "Reachable" nil "Model list not loaded yet" "raw.githubusercontent.com is blocked from this network")}
                   {:k "Selected model" :status :info
                    :text (str model-id (case cached true " · already downloaded" false " · not downloaded yet" ""))}
                   {:k "Browser's built-in AI" :status :info
                    :text (case ai
                            "not present" "Not available in this browser"
                            "unavailable" "Present but switched off or unsupported here"
                            "available" "Available (this app doesn't use it yet)"
                            "downloadable" "Can be downloaded (this app doesn't use it yet)"
                            "downloading" "Downloading (this app doesn't use it yet)"
                            ai)}]
            summary (cond
                      (and (:ok? gpu) files-ok?)
                      {:status :ok :text (str "This computer should be able to run the app. Suggested model: "
                                              (if low-mem? "Qwen3.5 2B" "Qwen3.5 4B")
                                              ". Run the speed test below to measure it.")}
                      (and (:ok? gpu) (or cached (and (nil? hf-ok) (nil? cdn-ok))))
                      {:status :warn :text "WebGPU works. The model files couldn't be checked, or are already downloaded; try loading the model."}
                      (:ok? gpu)
                      {:status :bad :text "WebGPU works, but the model files can't be downloaded from this network. Ask IT to allow huggingface.co, its download servers (*.hf.co) and raw.githubusercontent.com, or to host the files internally."}
                      :else
                      {:status :bad :text "A local model can't run in this browser: WebGPU isn't usable here. You can still use a cloud model, or score cases by hand."})]
        (swap! state assoc :check {:running? false :items items :summary summary})))))

(defn check-report-text []
  (let [{:keys [items summary]} (:check @state)
        {:keys [result]} (:speed @state)]
    (str "Naranjo Assistant: will it run here?\n"
         (:text summary) "\n\n"
         (str/join "\n" (for [{:keys [k text status]} items] (str "- " k ": " text " [" (name status) "]")))
         (when result
           (str "\n\nSpeed test (" (:model result) "): " (fmt0 (:secs result)) " s per case, "
                "~" (fmt0 (:decode result)) " tok/s writing, ~" (fmt0 (:prefill result)) " tok/s reading.")))))

(defn run-speed-test! []
  (when-not (or (get-in @state [:speed :running?]) (:running? @state))
    (swap! state assoc :speed {:running? true :result nil :status "Loading the model…"})
    (p/let [ready? (if (:loaded? @state) true (load-model!))]
      (if-not ready?
        (swap! state assoc :speed {:running? false :result nil :status "The model couldn't be loaded; see the message at the top."})
        (let [c (cases/case-by-id "statin-rhabdo")
              t0 (now)]
          (reset! stop? false)
          (swap! state assoc-in [:speed :status] "Assessing a test case…")
          (p/let [{:keys [stats fatal]} (llm/assess-case! @engine c {:stop? stop?})]
            (if fatal
              (do (engine-lost! fatal)
                  (swap! state assoc :speed {:running? false :result nil :status gpu-lost-text}))
              (let [secs (/ (- (now) t0) 1000)]
              (swap! state assoc :speed
                     {:running? false :status ""
                      :result {:model (llm/current-model @engine)
                               :secs secs
                               :calls (:calls stats)
                               :output-tokens (:output-tokens stats)
                               :decode (:decode (stats/rates stats))
                               :prefill (:prefill (stats/rates stats))}})))))))))

;; ================================================================== benchmark actions

(defn- bench-cases []
  (or (get-in @state [:bench :custom :cases]) cases/cases))

(defn run-bench! []
  (let [{:keys [loaded? running?]} @state]
    (when (and loaded? (not running?) (not (get-in @state [:bench :running?])))
      (reset! stop? false)
      (swap! state update :bench assoc :running? true :progress 0 :status "Starting…")
      (-> (bench/run-benchmark {:engine @engine :cases (bench-cases)
                                :set-name (or (get-in @state [:bench :custom :name]) "built-in")
                                :stop? stop?
                                :on-progress (fn [frac label]
                                               (swap! state update :bench assoc :progress frac :status label))})
          (p/then (fn [run]
                    (cond
                      (:fatal run)
                      (do (engine-lost! (:fatal run))
                          (swap! state update :bench assoc :running? false :status "Stopped: the model stopped working (see the message at the top)."))
                      (nil? run)
                      (swap! state update :bench assoc :running? false :status "Stopped.")
                      :else
                      (do (bench/save-local-run! run)
                          (swap! state update :bench assoc :running? false :result run
                                 :local (bench/load-local-runs)
                                 :status (str "Finished " (:n-cases run) " case" (when (not= 1 (:n-cases run)) "s") " in "
                                              (js/Math.round (:secs run)) " s."))))))
          (p/catch (fn [e]
                     (js/console.error e)
                     (swap! state update :bench assoc :running? false :status (str "Error: " (err-text e)))))))))

(defn load-case-file! [^js file]
  (when file
    (-> (.text file)
        (p/then (fn [text]
                  (let [{:keys [cases error]} (casefile/parse-case-file text (.-name file))]
                    (swap! state assoc-in [:bench :custom]
                           (if error
                             {:error error :name (.-name file)}
                             {:cases cases :name (.-name file)}))))))))

(defn download-run! [run]
  (let [blob (js/Blob. #js [(bench/run->json run)] #js {:type "application/json"})
        a (js/document.createElement "a")
        url (js/URL.createObjectURL blob)]
    (set! (.-href a) url)
    (set! (.-download a) (str "naranjo-bench-" (:model run) "-" (subs (:date run) 0 10) ".json"))
    (.click a)
    (js/setTimeout #(js/URL.revokeObjectURL url) 1000)))

(defn all-runs []
  (let [{:keys [published local]} (:bench @state)]
    (concat (map #(assoc % :src "published") published)
            (map #(assoc % :src "this browser") local))))

(defn copy-text! [text on-done]
  (-> (.writeText (.-clipboard js/navigator) text)
      (p/then (fn [_] (on-done)))
      (p/catch (fn [_] (js/prompt "Copy this text:" text)))))

;; ================================================================== views: shell

(defn banners []
  (let [{:keys [gpu]} @state]
    [:<>
     (when mock?
       [:div.banner.banner-warn
        "MOCK MODE: answers come from a scripted stand-in, not a language model. Remove "
        [:code "?mock"] " from the address to use a real model."])
     (when (and (not mock?) (:reason gpu) (not (:ok? gpu)))
       [:div.banner.banner-warn (:reason gpu)])]))

(defn privacy-text
  "Where case text goes with the active engine: [css-class label tooltip]."
  [{:keys [kind url]}]
  (case kind
    :anthropic ["cloud" "Cloud model: case text is sent to Anthropic"
                "The Claude model runs on Anthropic's servers. Case text, drug and event are sent there with your API key. For the label and evidence lookups, only the drug name and event terms are sent to openFDA and PubMed."]
    :openai (if (cloud/local-url? url)
              ["local" (str "Your own server: case text goes to " (cloud/host-of url))
               "The model runs on a server on this computer. For the label and evidence lookups, only the drug name and event terms are sent to openFDA and PubMed."]
              ["cloud" (str "Cloud model: case text is sent to " (cloud/host-of url))
               "The model runs on that server. Case text, drug and event are sent there. For the label and evidence lookups, only the drug name and event terms are sent to openFDA and PubMed."])
    ["local" "Runs locally: case text never leaves your device"
     "The model runs on your device via WebGPU. For the label and evidence lookups, only the drug name and event terms are sent to openFDA and PubMed."]))

(defn site-header []
  (let [[cls label tip] (privacy-text (:active @state))]
    [:header.site-header
     [:div.wrap.header-inner
      [:div
       [:h1 "Naranjo Assistant"]
       [:p.tagline "Adverse drug reaction causality scoring with a language model that runs in your browser"]]
      [:span#privacy-pill.privacy-pill {:class cls :title tip}
       [:svg {:view-box "0 0 20 20" :width 14 :height 14 :aria-hidden true}
        [:path {:fill "currentColor" :d "M10 1.5 3 4.5v5c0 4.3 2.9 7.9 7 9 4.1-1.1 7-4.7 7-9v-5l-7-3Zm0 2.2 5 2.1v3.7c0 3.2-2.1 6-5 7-2.9-1-5-3.8-5-7V5.8l5-2.1Z"}]]
       label]]]))

(defn- checkbox [id checked? on-change & label]
  (into [:label.check {:for id}
         [:input {:id id :type "checkbox" :checked (boolean checked?)
                  :on-change #(on-change (.. % -target -checked))}]]
        label))

(defn cloud-panel [provider]
  (let [{:keys [anthropic openai remember? reasoning? acked] :as cfg} (:cloud @state)
        dest (destination provider cfg)
        ack? (contains? acked dest)
        loading? (:loading? @state)
        local? (and (= provider :openai) (cloud/local-url? (:base-url openai)))
        host (if (= provider :anthropic) "Anthropic" (or (cloud/host-of (:base-url openai)) "that server"))
        site js/location.host]
    [:div.wrap.cloud-panel
     (case provider
       :anthropic
       [:div.cloud-fields
        [:label.field [:span "Claude model"]
         [:select#claude-model {:value (:model anthropic) :disabled loading?
                                :on-change #(set-cloud! [:anthropic :model] (target-value %))}
          (for [{:keys [id label note]} cloud/claude-models]
            ^{:key id}
            [:option {:value id}
             (str label " (" note "; " (cloud/cents (cloud/estimate-per-case id reasoning?)) " per case)")])]]
        [:label.field [:span "Anthropic API key"]
         [:input#cloud-key {:type "password" :auto-complete "off" :spell-check false :placeholder "sk-ant-…"
                            :value (:key anthropic) :disabled loading?
                            :on-change #(set-cloud! [:anthropic :key] (target-value %))}]]]
       :openai
       [:div.cloud-fields.three
        [:label.field [:span "Server address"]
         [:input#cloud-url {:type "url" :list "cloud-url-examples" :placeholder "https://openrouter.ai/api/v1"
                            :value (:base-url openai) :disabled loading?
                            :on-change #(set-cloud! [:openai :base-url] (target-value %))}]
         [:datalist#cloud-url-examples
          [:option {:value "https://openrouter.ai/api/v1"} "OpenRouter"]
          [:option {:value "http://localhost:11434/v1"} "Ollama on this computer"]
          [:option {:value "http://localhost:1234/v1"} "LM Studio on this computer"]]]
        [:label.field [:span "Model ID"]
         [:input#cloud-model {:type "text" :auto-complete "off" :spell-check false :placeholder "e.g. qwen3.5:4b"
                              :value (:model openai) :disabled loading?
                              :on-change #(set-cloud! [:openai :model] (target-value %))}]]
        [:label.field [:span "API key" [:span.muted " (if the server needs one)"]]
         [:input#cloud-key {:type "password" :auto-complete "off" :spell-check false
                            :value (:key openai) :disabled loading?
                            :on-change #(set-cloud! [:openai :key] (target-value %))}]]])
     [:div.cloud-options
      [checkbox "cloud-remember" remember?
       (fn [v] (if v (set-cloud! [:remember?] true) (forget-keys!)))
       "Remember the key in this browser"]
      (when (= provider :anthropic)
        [checkbox "cloud-reasoning" reasoning?
         (fn [v] (set-cloud! [:reasoning?] v))
         "Let the model reason before answering (slower, costs more; off keeps the same lean prompts as the local models)"])]
     (when remember?
       [:div.flag "The key is saved unencrypted in this browser's storage, which every page on "
        [:strong site] " can read (on GitHub Pages, that's all of this account's sites). "
        "Use a key made just for this, with a low spending limit, and untick the box to delete it."])
     [:div.cloud-notice
      (if local?
        [:p "The model runs on a server on this computer, so case text stays on this device. "
         "The server must allow requests from this page (for Ollama, set " [:code "OLLAMA_ORIGINS"] " to " [:code js/location.origin]
         "), and the browser may ask permission to reach your local network."]
        [:p [:strong "Case text, drug and event are sent to " host ". "]
         (if (= provider :anthropic)
           [:<> "API data isn't used to train models by default, and Anthropic deletes it within 30 days. Usage is billed to your API account ("
            [:a {:href "https://console.anthropic.com" :target "_blank" :rel "noopener"} "console.anthropic.com"]
            "), separately from any Claude chat plan. The key goes only to Anthropic, straight from this page."]
           "Check that provider's terms on data use and retention. The key goes only to that server, straight from this page.")])
      [checkbox "cloud-ack" ack? #(swap! state update-in [:cloud :acked] (if % conj disj) dest)
       (if local?
         "I understand"
         "I'll only send synthetic or de-identified cases, or cases my organisation has approved for this service")]]]))

(defn model-bar []
  (let [{:keys [model-options model-id model-status loading? loaded?]} @state
        {:keys [text progress]} model-status]
    [:section.model-bar
     [:div.wrap.model-inner
      [:label.field-inline
       [:span "Model"]
       [:select#model-select {:aria-label "Model" :value (or model-id "") :disabled loading?
                              :on-change #(swap! state assoc :model-id (target-value %))}
        [:optgroup {:label "Suggested"}
         (for [{:keys [id label]} (:curated model-options)]
           ^{:key id} [:option {:value id} label])]
        [:optgroup {:label "Cloud (your own API key; case text leaves this device)"}
         [:option {:value (cloud/provider-ids :anthropic)} "Claude (Anthropic API)…"]
         [:option {:value (cloud/provider-ids :openai)} "OpenAI-compatible server (OpenRouter, Ollama, LM Studio…)…"]]
        (when (seq (:others model-options))
          [:optgroup {:label "All WebLLM models (not evaluated)"}
           (for [{:keys [id label]} (:others model-options)]
             ^{:key id} [:option {:value id} label])])]]
      [:button#load-btn.btn {:disabled loading? :on-click load-model!}
       (cond (cloud/cloud-id? model-id) (if loading? "Connecting…" "Connect")
             loaded? "Switch model"
             :else "Load model")]
      [:div.model-status
       [:div#model-status-text.muted text]
       (when (some? progress)
         [:div.progress [:div.progress-fill {:style {:width (str (js/Math.round (* 100 progress)) "%")}}]])]]
     (when (cloud/cloud-id? model-id)
       [cloud-panel (cloud/provider-of model-id)])]))

(defn tabs []
  (let [tab (:tab @state)]
    [:nav.tabs.wrap {:role "tablist"}
     (for [[k label] [[:assess "Assess a case"] [:check "Will it run here?"] [:bench "Benchmark"] [:about "About"]]]
       ^{:key k}
       [:button.tab {:role "tab" :class (when (= tab k) "active") :aria-selected (= tab k)
                     :data-tab (name k)
                     :on-click #(swap! state assoc :tab k)}
        label])]))

;; ================================================================== views: assess

(defn narrative-view []
  (let [{:keys [snapshot sentences answers hot hot-rows]} @state
        text (or (:narrative snapshot) "")
        cited-by (fn [id] (set (for [{:keys [n]} core/questions
                                     :when (some #{id} (get-in answers [n :evidence]))]
                                 n)))
        hot-ids (set (get-in answers [hot :evidence]))]
    [:div.narrative-view
     (if (empty? sentences)
       text
       (for [[i {:keys [id span] :as s}] (map-indexed vector sentences)
             :let [prev-end (if (zero? i) 0 (second (:span (nth sentences (dec i)))))
                   gap (subs text prev-end (first span))
                   qs (cited-by id)]]
         ^{:key id}
         [:<>
          gap
          [:span.sent {:class (str (when (seq qs) "cited ") (when (hot-ids id) "hot"))
                       :title (when (seq qs) (str "Cited for " (str/join ", " (map #(str "Q" %) (sort qs)))))
                       :on-mouse-enter #(swap! state assoc :hot-rows qs)
                       :on-mouse-leave #(swap! state assoc :hot-rows #{})}
           [:span.sn id] (:text s)]]))]))

(defn case-panel []
  (let [{:keys [input example-id editing? running? loading? loaded? status bench stats]} @state
        {:keys [drug event narrative]} input
        ex (cases/example-by-id example-id)
        busy? (or running? loading? (:running? bench))]
    [:div.card
     [:div.card-head
      [:h2 "Case"]
      [:select#example-select {:aria-label "Load example" :value (or example-id "") :disabled running?
                               :on-change #(load-example! (target-value %))}
       [:option {:value ""} "Load an example…"]
       [:optgroup {:label "Synthetic cases (with reference answers)"}
        (for [c cases/cases] ^{:key (:id c)} [:option {:value (:id c)} (:title c)])]
       [:optgroup {:label "Real reports from VAERS (no reference answers)"}
        (for [c cases/real-cases] ^{:key (:id c)} [:option {:value (:id c)} (:title c)])]]]
     [:div.row-2
      [:label.field [:span "Suspect drug"]
       [:input#drug {:type "text" :placeholder "e.g. atorvastatin" :auto-complete "off" :value drug
                     :title "To list other drugs or vaccines given, add them after a comma. The first is the suspect that's scored."
                     :disabled (not editing?)
                     :on-change #(swap! state assoc-in [:input :drug] (target-value %))}]]
      [:label.field [:span "Adverse event"]
       [:input#event {:type "text" :placeholder "e.g. rhabdomyolysis" :auto-complete "off" :value event
                      :disabled (not editing?)
                      :on-change #(swap! state assoc-in [:input :event] (target-value %))}]]]
     [:p.small.muted.field-hint "Other drugs or vaccines given? Add them after the suspect, separated by commas. Only the first is scored; the others' labels are checked as possible alternative causes (Q5)."]
     [:div.field [:span "Narrative"]
      (if editing?
        [:textarea#narrative {:rows 11 :value narrative :aria-label "Narrative"
                              :placeholder "Paste a case narrative. Avoid real patient identifiers; this is a demo."
                              :on-change #(swap! state assoc-in [:input :narrative] (target-value %))}]
        [narrative-view])]
     [:div.actions
      [:button#assess-btn.btn.btn-primary {:disabled busy? :on-click run-assessment!}
       (if loaded? "Assess with model" "Assess with model (load a model first)")]
      (when (and (not editing?) (not running?))
        [:button.btn {:on-click #(swap! state assoc :editing? true)} "Edit narrative"])
      (when running? [:button.btn {:on-click stop!} "Stop"])
      [:button.btn.btn-ghost {:disabled running?
                              :on-click #(do (reset-results!)
                                             (swap! state assoc :example-id nil
                                                    :input {:drug "" :event "" :narrative ""}))}
       "Clear"]]
     [:p#assess-status.muted.small status]
     (when stats [:p#assess-stats.muted.small (stats-line stats)])
     (when ex
       [:div.note [:strong (:style ex) "."] " " (:note ex)
        (when-let [vid (get-in ex [:source :vaers-id])]
          [:div.small.muted {:style {:margin-top "6px"}}
           "Source: US Vaccine Adverse Event Reporting System, VAERS ID " vid
           " (public domain; text as reported, unedited). VAERS reports are unverified, and a report doesn't mean the vaccine caused the event. "
           [:a {:href (cases/vaers-url vid) :target "_blank" :rel "noopener"} "VAERS data"]])])]))

(defn score-card []
  (let [{:keys [answers]} @state
        total (core/total-score (update-vals answers :answer))
        {:keys [key label]} (core/category total)
        changed (count (filter #(= :user (:source %)) (vals answers)))]
    [:div.score-card
     [:div
      [:div.muted.small "Naranjo score"]
      [:div.score-line
       [:span#score-total.score total]
       [:span#score-cat {:class (str "cat cat-" (name key))} label]]
      [:div.cat-scale.small.muted "≥9 definite · 5–8 probable · 1–4 possible · ≤0 doubtful"]]
     [:div#override-count.small.muted
      (when (pos? changed) (str changed " answer" (when (> changed 1) "s") " set by you"))]]))

(defn- product-label [{:keys [brand generic]}]
  (if (str/blank? brand) generic brand))

(defn- dailymed-link [url text]
  (when url [:a {:href url :target "_blank" :rel "noopener"} text]))

(defn label-block
  "What the FDA labels say for one product. role is \"Suspect\" or \"Also given\"."
  [role {:keys [drug mode results decision none? error source generated vaccine? vaccine-file-missing?]}]
  [:div.label-block
   [:div [:span.tag role] " " [:strong drug]
    (when source
      [:span.small.muted " · from " (if (= source :dailymed)
                                      (str "DailyMed vaccine labels"
                                           (when generated (str ", downloaded " (subs generated 0 (min 10 (count generated))))))
                                      "openFDA")])]
   (cond
     error [:div.small.muted "Lookup failed: " error]
     none? [:div.small
            (cond
              vaccine-file-missing? "This copy of the app has no vaccine label file (it's downloaded from DailyMed when the site is deployed), and openFDA has no vaccine labels. "
              vaccine? "No matching vaccine label found. "
              :else "No label found on openFDA or among vaccine labels. ")
            [dailymed-link (label/dailymed-search-url drug) "Search DailyMed"]]
     (= mode :single)
     (let [{:keys [sum search]} (first results)
           {:keys [brand generic effective dailymed]} sum]
       [:<>
        [:div.small "FDA label: " (product-label sum)
         (when (and (not (str/blank? brand)) (not (str/blank? generic)))
           (str " (" (str/lower-case generic) ")"))
         (when-not (str/blank? effective) (str ", revised " effective))
         (when dailymed [:<> " · " [dailymed-link dailymed "DailyMed"]])]
        (if (seq (:hits search))
          (for [h (take 2 (:hits search))]
            ^{:key (:section h)}
            [:div.hit [:strong (:section-name h) ": "] (:snippet h)])
          [:div.small.muted "Not found in the boxed warning, warnings, adverse reactions or interactions sections."])])
     :else
     (let [found (filter #(seq (get-in % [:search :hits])) results)]
       [:<>
        [:div.small (:note decision)]
        (for [{:keys [sum search]} (take 2 found)
              :let [h (first (:hits search))]]
          ^{:key (:dailymed sum)}
          [:div.hit [:strong (product-label sum) ", " (str/lower-case (:section-name h)) ": "] (:snippet h)])
        [:details.small
         [:summary (count results) " labels searched"]
         [:ul.label-list
          (for [{:keys [sum search]} results]
            ^{:key (or (:dailymed sum) (product-label sum))}
            [:li (if (seq (:hits search)) "✓ " "– ")
             [dailymed-link (:dailymed sum) (product-label sum)]
             (when-not (str/blank? (:effective sum)) [:span.muted (str " (" (:effective sum) ")")])])]]]))])

(defn- n-fmt [n] (if (number? n) (.toLocaleString n "en-US") "–"))

(defn evidence-panel
  "PubMed and FAERS counts for the suspect: context, never scored."
  []
  (when-let [{st :state :keys [drug vaccine? terms pubmed faers]} (:evidence @state)]
    [:div.evidence
     [:div.muted.small [:strong "Other evidence"] " (for the reviewer; not used in the score)"]
     (if (= st :loading)
       [:div.small [:span.spinner] " Checking PubMed" (when-not vaccine? " and FAERS") "…"]
       [:<>
        [:div.small
         "PubMed: "
         (if (number? (:count pubmed))
           [:<> [:strong (n-fmt (:count pubmed))] " case report" (when (not= 1 (:count pubmed)) "s")
            " mention " drug " and " (str/join " or " terms) ". "]
           "couldn't get a count. ")
         [dailymed-link (:url pubmed) "Open in PubMed"]]
        (if vaccine?
          [:div.small "Vaccine reports go to VAERS, not FAERS. VAERS has no search service this page can use: "
           [dailymed-link ev/vaers-url "search VAERS on CDC WONDER"] "."]
          [:div.small "FAERS: "
           (if (:error faers)
             "couldn't reach openFDA."
             [:<> [:strong (n-fmt (:with-event faers))] " of " (n-fmt (:all faers)) " reports listing " drug
              " include " (str/join " or " terms) "."])])
        [:div.small.muted "Spontaneous reports are unverified and don't show that the drug caused the event; counts depend on how often a drug is used. Published case reports are what Q1 asks about; check whether they're conclusive."]])]))

(defn label-panel []
  (let [lbl (:label @state)]
    (when lbl
      [:div.label-panel
       (case (:state lbl)
         :skipped [:span.muted "Label lookup skipped: drug or event not given."]
         :loading [:<> [:span.spinner] " Looking up " [:strong (:drug lbl)] " on openFDA…"]
         :done [:<>
                [:div.muted.small "FDA labels · terms searched: " (str/join ", " (distinct (:terms lbl)))]
                [label-block "Suspect" (:primary lbl)]
                (for [o (:others lbl)]
                  ^{:key (:drug o)} [label-block "Also given" o])
                [evidence-panel]]
         nil)])))

(defn- clip [s n] (if (> (count s) n) (str (subs s 0 n) "…") s))

(defn question-detail [{:keys [n]} a ref]
  (let [{:keys [source model-answer label-note evidence flags answer explanation]} a
        {:keys [sentences loaded? running? explaining]} @state
        by-id (into {} (map (juxt :id :text)) sentences)]
    [:<>
     (case source
       :user [:span.src.user "Set by you"
              (when (some? model-answer)
                (str " (" (if (= n 1) "label" "model") " said " (core/answer-label model-answer) ")"))]
       :model [:span.src "Model"]
       :rule [:span.src "Rule"]
       :label [:span.src "FDA label"]
       nil)
     (when (and (= n 1) label-note) [:span " " label-note])
     (when (seq evidence)
       [:div.quote
        [:span.qstat.ok (str "Sentence" (when (> (count evidence) 1) "s") " " (str/join ", " evidence))]
        (for [id (take 2 evidence)]
          ^{:key id} [:q (clip (by-id id "") 180)])])
     (for [[i f] (map-indexed vector flags)]
       ^{:key i} [:div.flag f])
     (when explanation
       [:<>
        (when (:disagrees? explanation)
          [:div.flag "The double-check disagrees with this answer"
           (when-let [sug (:suggested explanation)] (str " (it suggests " (core/answer-label sug) ")"))
           ". Review it before relying on the score."])
        [:div.explanation
         (when-not (:error? explanation)
           [:strong (if (:disagrees? explanation) "Double-check: disagrees. " "Double-check: agrees. ")])
         (:text explanation)]])
     (when (and (> n 1) (some? model-answer) (not= source :rule) loaded? (not running?) (not explanation))
       [:button.btn.btn-small.btn-ghost.explain-btn
        {:disabled (contains? explaining n) :on-click #(explain! n)
         :title "Ask the model to take a fresh look at this answer and say whether the narrative supports it. It doesn't change the answer or the score."}
        (if (contains? explaining n) [:<> [:span.spinner] " Double-checking…"] "Double-check")])
     (when (and ref (> n 1) (some? model-answer))
       (let [accepted (get-in ref [:truth n])
             ok? (boolean (some #{answer} accepted))]
         [:div.small {:class (if ok? "hit-ok" "miss")}
          "Reference answer for this example: "
          (str/join " or " (map core/answer-label accepted)) (if ok? " ✓" " ✗")]))]))

(defn question-row [{:keys [n text watch? tip points] :as q}]
  (let [{:keys [answers pending running? hot-rows snapshot]} @state
        a (answers n)
        pending? (contains? pending n)
        pts (core/points-for n (:answer a))
        ref (when snapshot (first (filter #(= (:narrative %) (:narrative snapshot)) cases/cases)))]
    [:div.q {:data-q n
             :class (when (contains? hot-rows n) "hot")
             :on-mouse-enter #(swap! state assoc :hot n)
             :on-mouse-leave #(swap! state assoc :hot nil)}
     [:div.q-num (str "Q" n)]
     [:div.q-text text
      (when watch? [:span.watch {:title tip} "check"])
      (when (and (not watch?) tip) [:span.muted.small {:title tip} " ⓘ"])]
     [:div.q-right
      [:div.seg
       (for [v core/answers
             :let [p (points v)]]
         ^{:key v}
         [:button {:type "button" :data-n n :data-v (name v)
                   :class (when (= v (:answer a)) "on")
                   :title (str (when (pos? p) "+") p " points")
                   :disabled pending?
                   :on-click #(set-answer! n v)}
          (core/answer-label v)])]
      [:span.q-pts {:class (cond (pos? pts) "pos" (neg? pts) "neg")}
       (str (when (pos? pts) "+") pts)]]
     [:div.q-detail
      (if pending?
        (when running? [:<> [:span.spinner] " " [:span.muted "waiting…"]])
        [question-detail q a ref])]]))

(defn results-panel []
  [:div.card
   [score-card]
   [label-panel]
   [:div#questions.questions
    (for [q core/questions] ^{:key (:n q)} [question-row q])]
   [:p.small.muted.disclaimer
    "Decision support for a qualified reviewer, not a causality determination. Highlighted sentences are the model's cited evidence; hover a question to see its sentences. You can set any answer yourself; the score updates as you go."]])

(defn assess-tab []
  [:section#tab-assess.tab-panel
   [:div.grid-2 [case-panel] [results-panel]]])

;; ================================================================== views: will it run here?

(defn- status-icon [s]
  (case s :ok [:span.st.st-ok "✓"] :warn [:span.st.st-warn "!"] :bad [:span.st.st-bad "✗"] [:span.st.st-info "•"]))

(defn check-tab []
  (let [{:keys [check speed model-id loaded? loading? running?]} @state
        {:keys [items summary] check-running? :running?} check
        {:keys [result status] speed-running? :running?} speed]
    [:section#tab-check.tab-panel
     [:div.card
      [:h2 "Will it run here?"]
      [:p "Checks what this browser and network allow, without sending any case data. Useful on managed work laptops, where IT settings decide what's possible."]
      [:div.actions
       [:button#check-run.btn.btn-primary {:disabled check-running? :on-click run-checks!}
        (if check-running? [:<> [:span.spinner] " Checking…"] (if items "Check again" "Run the check"))]
       (when items
         [:button.btn {:on-click #(copy-text! (check-report-text) (fn [] (swap! state assoc-in [:check :copied?] true)))}
          (if (:copied? check) "Copied" "Copy report")])]
      (when summary
        [:div#check-summary {:class (str "check-summary st-" (name (:status summary)))} (:text summary)])
      (when items
        [:div.check-list
         (for [{:keys [k status text]} items]
           ^{:key k}
           [:div.check-row [status-icon status] [:span.check-k k] [:span.check-v text]])])]
     [:div.card
      [:h2 "Speed test"]
      [:p "Loads the selected model (" [:code (or model-id "–")] ") if needed, then assesses one built-in test case and reports the time. "
       "The first run includes the one-off model download, which can take several minutes."]
      [:div.actions
       [:button#speed-run.btn.btn-primary {:disabled (or speed-running? loading? running?) :on-click run-speed-test!}
        (cond speed-running? [:<> [:span.spinner] " " status]
              loaded? "Run speed test"
              :else "Load model and run speed test")]]
      (when (and (not speed-running?) (not (str/blank? status))) [:div.flag status])
      (when result
        [:div.metric-row
         [:div.metric [:div.v (str (fmt0 (:secs result)) " s")] [:div.k "Per case"]]
         [:div.metric [:div.v (fmt0 (:decode result))] [:div.k "Tokens/s writing"]]
         [:div.metric [:div.v (fmt0 (:prefill result))] [:div.k "Tokens/s reading"]]
         [:div.metric [:div.v (str "~" (fmt0 (/ (* 12 (:secs result)) 60)) " min")] [:div.k "Full benchmark (12 cases)"]]])
      (when result
        [:p.small.muted "Model: " (:model result) " · " (:calls result) " model calls · " (:output-tokens result) " tokens written. "
         (cond (< (:secs result) 30) "Comfortably fast enough."
               (< (:secs result) 60) "Usable: under a minute per case."
               :else "Slow on this machine; try Qwen3.5 2B.")])]]))

;; ================================================================== views: benchmark

(defn- shade [x]
  (when (number? x)
    {:background (str "color-mix(in srgb, var(--accent) " (js/Math.round (+ 8 (* 30 x))) "%, transparent)")}))

(defn bench-result [run]
  (let [qns (map :n core/questions-for-model)
        pct bench/pct
        by-id (into {} (map (juxt :id identity)) (concat (bench-cases) cases/cases))]
    [:div.card
     [:div.card-head
      [:h2 "Result: " (:model run) " · " (:set run)]
      [:button#bench-download.btn.btn-small {:on-click #(download-run! run)} "Download JSON"]]
     [:div.metric-row
      (for [[v k] [[(pct (:accuracy run)) "Answers correct (Q2–Q10)"]
                   [(pct (:category-agreement run)) "Same category as reference"]
                   [(bench/fixed1 (:mean-abs-score-error run)) "Mean score error (points)"]
                   [(pct (:cited-rate run)) "Yes/No answers citing a sentence"]
                   [(str (bench/fixed0 (:secs-per-case run)) " s") "Per case"]
                   (if (:cost-per-case run)
                     [(bench/usd (:cost-per-case run)) "Cost per case (estimate)"]
                     [(bench/fixed0 (:decode-rate run)) "Tokens/s writing"])]]
        ^{:key k} [:div.metric [:div.v v] [:div.k k]])]
     [:p.small.muted "Before the evidence rule the model's own answers were " (pct (:raw-accuracy run))
      " correct; after it, " (pct (:accuracy run)) ". Q6 and Q7 are answered by rule when the narrative mentions no placebo or drug level."]
     [:h3.small.muted {:style {:margin "12px 0 4px"}} "Accuracy by question"]
     (for [n qns :let [x (get-in run [:per-question n])]]
       ^{:key n}
       [:div.bar-row [:span (str "Q" n)]
        [:div.bar [:div {:style {:width (str (* 100 x) "%")}}]]
        [:span.num (pct x)]])
     [:h3.small.muted {:style {:margin "16px 0 4px"}} "By case (score shown as model / reference)"]
     [:div.table-scroll
      [:table
       [:thead [:tr [:th "Case"] (for [n qns] ^{:key n} [:th (str "Q" n)]) [:th.num "Score"] [:th "Category"] [:th.num "s"]]]
       [:tbody
        (for [x (:cases run)
              :let [c (by-id (:id x))]]
          ^{:key (:id x)}
          [:tr
           [:td (:title x)]
           (for [n qns
                 :let [ok? (get-in x [:correct n])
                       pred (get-in x [:pred n])
                       raw (get-in x [:raw n])]]
             ^{:key n}
             [:td {:class (if ok? "hit-ok" "miss")
                   :title (str "Model: " (core/answer-label pred)
                               (when (and raw (not= raw pred)) (str " (raw: " (core/answer-label raw) ")"))
                               (when (contains? (:gated x) n) " (rule)")
                               " · Reference: " (str/join " / " (map core/answer-label (get-in c [:truth n]))))}
              (if ok? "✓" (str "✗ " (core/answer-label pred)))])
           [:td.num (str (:score-pred x) " / " (:score-truth x))]
           [:td {:class (if (:cat-ok x) "hit-ok" "miss")}
            (name (:cat-pred x))
            (when-not (:cat-ok x) (str " (ref: " (name (:cat-truth x)) ")"))]
           [:td.num (bench/fixed0 (:secs x))]])]]]]))

(defn bench-history []
  (let [runs (all-runs)
        qns (map :n core/questions-for-model)
        pct bench/pct]
    (if (empty? runs)
      [:p.muted.small "No runs yet."]
      [:div.table-scroll
       [:table
        [:thead
         [:tr [:th "Model"] [:th "Test set"] [:th "Source"] [:th.num "Correct"] [:th.num "Category"] [:th.num "Score err"]
          (for [n qns] ^{:key n} [:th.num (str "Q" n)])
          [:th.num "s/case"] [:th.num "tok/s"] [:th.num "$/case"]]]
        [:tbody
         (for [[i r] (map-indexed vector runs)]
           ^{:key i}
           [:tr
            [:td (:model r)] [:td (or (:set r) "built-in")]
            [:td.small.muted (:src r) [:br] (subs (or (:date r) "") 0 (min 10 (count (or (:date r) "")))) " · " (:n-cases r) " case" (when (not= 1 (:n-cases r)) "s")]
            [:td.num [:b (pct (:accuracy r))]]
            [:td.num (pct (:category-agreement r))]
            [:td.num (bench/fixed1 (:mean-abs-score-error r))]
            (for [n qns :let [x (get-in r [:per-question n])]]
              ^{:key n} [:td.acc-cell {:style (shade x)} (pct x)])
            [:td.num (bench/fixed0 (:secs-per-case r))]
            [:td.num (bench/fixed0 (:decode-rate r))]
            [:td.num (if (:cost-per-case r) (bench/usd (:cost-per-case r)) "–")]])]]])))

(defn case-list []
  [:div
   (for [c cases/cases
         :let [s (core/total-score (core/canonical-answers c))]]
     ^{:key (:id c)}
     [:div.case-item
      [:strong (:title c)]
      [:span.tag (:style c)]
      [:span.tag (str "ref. score " s ", " (str/lower-case (:label (core/category s))))]
      [:p.small.muted
       (str/join " · " (for [{:keys [n]} core/questions-for-model]
                         (str "Q" n " " (str/join "/" (map core/answer-label (get-in c [:truth n]))))))]
      [:p.small (:note c) " "
       [:a {:href "#"
            :on-click (fn [e]
                        (.preventDefault e)
                        (load-example! (:id c))
                        (swap! state assoc :tab :assess)
                        (js/window.scrollTo #js {:top 0 :behavior "smooth"}))}
        "Open in Assess"]]])])

(defn test-set-picker []
  (let [{:keys [custom running?]} (:bench @state)]
    [:div.test-set
     [:div.actions
      [:span.small [:strong "Test set: "]
       (if (:cases custom)
         (str (:name custom) " (" (count (:cases custom)) " case" (when (not= 1 (count (:cases custom))) "s") ", loaded from your computer)")
         (str "built-in synthetic cases (" (count cases/cases) ")"))]
      [:label.btn.btn-small {:class (when running? "disabled")}
       "Load your own…"
       [:input#case-file {:type "file" :accept ".json,.edn" :hidden true :disabled running?
                          :on-change (fn [e] (load-case-file! (aget (.. e -target -files) 0))
                                       (set! (.. e -target -value) ""))}]]
      (when custom
        [:button.btn.btn-small.btn-ghost {:disabled running? :on-click #(swap! state assoc-in [:bench :custom] nil)}
         "Use built-in cases"])]
     (when (:error custom) [:div.flag (:error custom)])
     [:details.small.muted
      [:summary "File format"]
      [:p "A JSON array (or EDN vector) of cases. The file is read in your browser and never uploaded, so it can hold cases you can't publish. Each case needs "
       [:code "id"] ", " [:code "narrative"] " and reference answers for Q2–Q10; " [:code "drug"] ", " [:code "event"] ", " [:code "title"] " and Q1 are optional. Several accepted answers can be listed."]
      [:pre (str "[{\"id\": \"case-1\", \"drug\": \"amoxicillin\", \"event\": \"rash\",\n"
                 "  \"narrative\": \"A 34-year-old woman…\",\n"
                 "  \"truth\": {\"q2\": \"yes\", \"q3\": \"yes\", \"q4\": \"unknown\", \"q5\": [\"unknown\", \"no\"],\n"
                 "            \"q6\": \"unknown\", \"q7\": \"unknown\", \"q8\": \"unknown\", \"q9\": \"no\", \"q10\": \"unknown\"}}]")]]]))

(defn bench-tab []
  (let [{:keys [loaded? running? loading? bench]} @state
        {:keys [progress status result copied?]} bench
        bench-running? (:running? bench)]
    [:section#tab-bench.tab-panel
     [:div.card
      [:h2 "Benchmark"]
      [:p "Runs the selected model over a set of cases with known answers, using the same steps as the Assess tab. "
       "The built-in cases were written backwards: the intended answer to every question was chosen first, then a narrative written to fit. "
       "Q1 comes from the FDA label, so it isn't scored here."]
      [test-set-picker]
      [:div.actions {:style {:margin-top "10px"}}
       [:button#bench-run.btn.btn-primary {:disabled (or (not loaded?) running? loading? bench-running?)
                                           :on-click run-bench!}
        (if loaded? "Run benchmark" "Run benchmark (load a model first)")]
       (when bench-running? [:button.btn {:on-click stop!} "Stop"])
       [:span#bench-status.muted.small status]]
      (when bench-running?
        [:div.progress [:div.progress-fill {:style {:width (str (js/Math.round (* 100 progress)) "%")}}]])]
     (when result [bench-result result])
     [:div.card
      [:div.card-head
       [:h2 "Runs compared"]
       [:div.actions-inline
        [:button.btn.btn-small {:on-click #(copy-text! (bench/history-markdown (all-runs))
                                                       (fn [] (swap! state assoc-in [:bench :copied?] true)
                                                         (js/setTimeout (fn [] (swap! state assoc-in [:bench :copied?] false)) 1500)))}
         (if copied? "Copied" "Copy as Markdown")]
        [:button.btn.btn-small.btn-ghost {:on-click #(do (bench/clear-local-runs!)
                                                         (swap! state assoc-in [:bench :local] []))}
         "Clear saved runs"]]]
      [:p.small.muted "Runs from this browser are saved locally. Published runs come from "
       [:code "data/results.json"] " in the repository."]
      [bench-history]]
     [:div.card [:h2 "Built-in test cases"] [case-list]]]))

;; ================================================================== views: about

(defn scale-table []
  [:div.table-scroll
   [:table
    [:thead [:tr [:th "#"] [:th "Question"] [:th.num "Yes"] [:th.num "No"] [:th.num "Don't know"]]]
    [:tbody
     (for [{:keys [n text points]} core/questions]
       ^{:key n}
       [:tr [:td n] [:td text]
        (for [a core/answers :let [p (points a)]]
          ^{:key a} [:td.num (str (when (pos? p) "+") p)])])]]])

(defn about-tab []
  [:section#tab-about.tab-panel.prose
   [:div.card
    [:h2 "What this is"]
    [:p "A demonstration of a small language model doing a narrow, checkable pharmacovigilance task: proposing answers to the ten questions of the "
     [:strong "Naranjo adverse drug reaction probability scale"] " from a free-text case narrative, on ordinary laptops, with nothing leaving the device."]
    [:ul
     [:li [:strong "The model reads; code scores; the reviewer decides."]
      " For each question the model proposes Yes / No / Don't know and cites the numbered sentences it relied on. The score and category are calculated in code, and every answer can be changed."]
     [:li [:strong "Built for slow hardware."]
      " The narrative is read once and the questions are asked as one conversation. Answers are a few tokens each (sentence numbers, not copied text), and nothing else is written. Click Double-check on any answer to have the model take a fresh look at it and say, with reasons, whether the narrative supports it. That's a second look by the same model, not its original reasoning: agreement is mild reassurance, disagreement is a reason to review. Q6 (placebo) and Q7 (drug level) are answered by rule when the narrative mentions neither."]
     [:li [:strong "Every answer must cite evidence."]
      " A Yes or No that cites no sentence is set to Don't know and flagged."]
     [:li [:strong "Q1 comes from the FDA label."]
      " \"Previous conclusive reports\" can't be judged from a narrative, so the app searches the drug's FDA label (openFDA for drugs, DailyMed for vaccines), with the model suggesting label-style synonyms for the event. "
      "PubMed case report and FAERS counts are shown alongside as context, but never scored."]
     [:li [:strong "By default, everything runs locally."]
      " The model is downloaded once and runs on your GPU through "
      [:a {:href "https://github.com/mlc-ai/web-llm"} "WebLLM"] ". Only the drug name and event terms are sent out, to openFDA and PubMed."]]
    [:h2 "Cloud models (optional)"]
    [:p "For comparison, the app can also use Claude through the Anthropic API, or any OpenAI-compatible server (OpenRouter, a company gateway, or Ollama or LM Studio on your own computer). "
     "You bring your own API key; calls go straight from this page to the provider, and the label at the top of the page shows where case text is going. "
     "By default cloud models get the same lean prompts as the local ones, so benchmark results are comparable; for Claude you can let the model reason first."]
    [:ul
     [:li "Only send synthetic or de-identified cases, or cases your organisation has approved for that service."]
     [:li "The key is kept in memory and forgotten when you close the tab, unless you choose to remember it. A remembered key is readable by every page on this site's domain, so use a dedicated key with a spending limit."]
     [:li "Claude cost is roughly 0.1¢ (Haiku) to 2¢ (Sonnet) per case with lean prompts; the app shows an estimate after each case."]]
    [:h2 "Models and licences"]
    [:div.table-scroll
     [:table
      [:thead [:tr [:th "Model"] [:th "Made by"] [:th "Licence"]]]
      [:tbody
       (for [[m who lic] [["Qwen3.5 4B, 2B, 9B; Qwen3 4B, 8B" "Alibaba (Qwen)" "Apache 2.0"]
                          ["Llama 3.2 3B" "Meta" "Llama 3.2 Community License (custom: attribution, acceptable use policy, separate licence above 700 million monthly users)"]
                          ["Phi-3.5 mini" "Microsoft" "MIT"]
                          ["Other WebLLM models" "Various" "Varies: check each model card"]
                          ["Claude models" "Anthropic" "Used as a service under Anthropic's commercial terms"]]]
         ^{:key m} [:tr [:td m] [:td who] [:td lic]])]]]
    [:p.small.muted "The browser builds come from the MLC project and carry the original model's licence. Details and sources in "
     [:code "MODEL-LICENSES.md"] " in the repository. Not legal advice."]
    [:h2 "Real-world examples"]
    [:p "The examples menu includes six reports from the US Vaccine Adverse Event Reporting System (VAERS), which is public-domain US government data. "
     "They have no reference answers, so they show how the app copes with real, messier text rather than measuring accuracy. "
     "VAERS reports are unverified, and a report doesn't mean the vaccine caused the event."]
    [:h2 "Model choice"]
    [:p "In an offline evaluation on the 12 built-in cases (see " [:code "eval/RESULTS.md"] " in the repository), Qwen3.5 4B answered 96% of questions correctly, including every alternative-cause question (Q5). "
     "Qwen3.5 2B answered 83%, and its mistakes were mostly a cautious Don't know, so it's the fallback for machines short of memory. "
     "Treat these as indicative: the sample is small and the cases are synthetic."]
    [:h2 "The scale"]
    [scale-table]
    [:p.small.muted "Naranjo CA, Busto U, Sellers EM, et al. A method for estimating the probability of adverse drug reactions. "
     [:em "Clin Pharmacol Ther"] " 1981;30:239–245. Question wording here is paraphrased."]
    [:h2 "Limitations"]
    [:ul
     [:li "Naranjo was designed for clinical settings. In spontaneous reports, questions 6–8 are usually Don't know, which pulls scores toward \"possible\". Many PV teams use WHO-UMC causality categories instead."]
     [:li "Accuracy figures come from synthetic narratives, which are tidier than real reports. Treat them as optimistic."]
     [:li "Small models make mistakes. A common one is reading \"not restarted\" as No on Q4 instead of Don't know. Review every answer."]
     [:li "Not a medical device and not for clinical or regulatory decisions. Don't paste identifiable patient information."]]
    [:h2 "Requirements"]
    [:p "For local models: a browser with WebGPU (recent Chrome or Edge on desktop is the most reliable) and access to the model files on Hugging Face. The recommended model is a download of about 2.5–4 GB, cached after the first visit. The \"Will it run here?\" tab checks all of this. Without WebGPU you can still use a cloud model, or load the examples and score cases by hand."]
    [:h2 "Source"]
    [:p "Written in ClojureScript with Reagent. The scale, scoring, sentence splitting, prompts, quote check and label search are plain " [:code ".cljc"] " functions, shared with the offline evaluation."]]])

;; ================================================================== root

(defn app []
  (let [{:keys [tab]} @state]
    [:<>
     [banners]
     [site-header]
     [model-bar]
     [tabs]
     [:main.wrap
      (case tab
        :assess [assess-tab]
        :check [check-tab]
        :bench [bench-tab]
        :about [about-tab])]
     [:footer.wrap.footer.small.muted
      "Demo only. Not medical advice. Model: "
      [:span#footer-model (if (:loaded? @state) (some-> @engine llm/current-model) "none")]
      " · WebLLM " llm/webllm-version]]))

(defonce root (delay (rdc/create-root (js/document.getElementById "app"))))

(defn ^:dev/after-load render []
  (rdc/render @root [app]))

(defn init []
  (load-cloud!)
  (render)
  (swap! state assoc-in [:bench :local] (bench/load-local-runs))
  (p/let [pub (bench/load-published-runs)]
    (swap! state assoc-in [:bench :published] pub))
  (p/let [gpu (detect-gpu)]
    (swap! state assoc :gpu gpu)
    (set-model-options! (model-options nil (:f16? gpu)))
    (when-not mock?
      (-> (llm/load-webllm)
          (p/then (fn [lib]
                    (let [lst (js->clj (-> lib (gobj/get "prebuiltAppConfig") (gobj/get "model_list")) :keywordize-keys true)]
                      (reset! prebuilt lst)
                      (set-model-options! (model-options lst (:f16? gpu))))))
          (p/catch (fn [e] (js/console.warn "Couldn't load the WebLLM model list" e)))))))
