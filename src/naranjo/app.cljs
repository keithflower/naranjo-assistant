(ns naranjo.app
  (:require [clojure.string :as str]
            [goog.object :as gobj]
            [promesa.core :as p]
            [reagent.core :as r]
            [reagent.dom.client :as rdc]
            [naranjo.core :as core]
            [naranjo.label :as label]
            [naranjo.label-api :as label-api]
            [naranjo.llm :as llm]
            [naranjo.prompts :as prompts]
            [naranjo.benchmark :as bench]
            [naranjo.casefile :as casefile]
            [naranjo.envinfo :as envinfo]
            [naranjo.stats :as stats]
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

(defonce engine (atom nil))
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
                 :reason "This browser doesn't support WebGPU, so the model can't run here. Use a recent version of Chrome or Edge on a desktop or laptop. You can still load the examples and score cases by hand."})
    (-> (.requestAdapter (.-gpu js/navigator))
        (p/then (fn [^js a]
                  (if a
                    (do (reset! adapter a)
                        {:ok? true :f16? (.has (.-features a) "shader-f16")})
                    {:ok? false :f16? false
                     :reason "WebGPU is available but no suitable GPU was found. You can still load the examples and score cases by hand."})))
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
                 default (prompts/model-id-for prompts/default-base (get-in s [:gpu :f16?]))]
             (assoc s
                    :model-options opts
                    :model-id (if (ids (:model-id s)) (:model-id s) default))))))

(defn- model-record [id]
  (first (filter #(= id (:model_id %)) @prebuilt)))

;; ================================================================== model

(defn load-model!
  "Load the selected model. Returns a promise that resolves to true when ready."
  []
  (let [{:keys [loading? model-id gpu]} @state]
    (cond
      loading? (p/resolved false)

      (and (not mock?) (not (:ok? gpu)))
      (do (swap! state assoc :model-status {:text "WebGPU isn't available in this browser, so no model can be loaded." :progress nil})
          (p/resolved false))

      :else
      (do
        (swap! state assoc :loading? true :loaded? false :model-status {:text "Starting…" :progress 0})
        (when-not @engine
          (reset! engine (if mock? (llm/mock-engine cases/cases) (llm/webllm-engine))))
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
  (swap! state assoc :answers (blank-answers) :sentences [] :label nil :snapshot nil :stats nil
         :pending #{} :status "" :editing? true :hot nil :hot-rows #{} :explaining #{}))

(defn load-example! [id]
  (if-let [c (cases/case-by-id id)]
    (do (reset-results!)
        (swap! state assoc :example-id id
               :input (select-keys c [:drug :event :narrative])))
    (swap! state assoc :example-id nil)))

(defn- set-q1! [m]
  (swap! state assoc-in [:answers 1] (merge {:source :label :flags []} m)))

(defn run-label-lookup!
  "Fill Q1 from the FDA label. Returns a promise."
  [{:keys [drug event]}]
  (if (or (str/blank? drug) (str/blank? event))
    (do (swap! state assoc :label {:state :skipped})
        (set-q1! {:answer :unknown
                  :flags ["Enter the suspect drug and adverse event to look this up on the FDA label."]})
        (p/resolved nil))
    (do
      (swap! state assoc :label {:state :loading :drug drug})
      (-> (p/let [extra (if (:loaded? @state) (llm/event-terms @engine event) [])
                  lbl (label-api/fetch-label drug)]
            (if-not lbl
              (do (swap! state assoc :label {:state :none :drug drug})
                  (set-q1! {:answer :unknown
                            :flags [(str "No FDA label found for \"" drug "\". Set Q1 by hand if you know of published reports.")]}))
              (let [search (label/search-label lbl (cons event extra))
                    decision (label/q1-from-label search)]
                (swap! state assoc :label {:state :done :sum (label/label-summary lbl)
                                           :search search :decision decision})
                (set-q1! {:answer (:answer decision) :model-answer (:answer decision)
                          :label-note (:note decision)}))))
          (p/catch (fn [e]
                     (js/console.warn e)
                     (swap! state assoc :label {:state :error :message (err-text e)})
                     (set-q1! {:answer :unknown
                               :flags ["The label lookup failed (network or openFDA problem). Set Q1 by hand."]})))))))

(defn- stats-line [{:keys [calls wall-ms prompt-tokens output-tokens] :as st}]
  (let [{:keys [prefill decode]} (stats/rates st)]
    (str (fmt0 (/ wall-ms 1000)) " s for the model's part · " calls " model call" (when (not= 1 calls) "s")
         " · " prompt-tokens " tokens read, " output-tokens " written"
         (when decode (str " · ~" (fmt0 decode) " tok/s writing"))
         (when prefill (str ", ~" (fmt0 prefill) " tok/s reading")))))

(def gpu-lost-text
  "The model stopped working, usually because the GPU ran out of memory. Close other tabs and load the model again, or choose Qwen3.5 2B.")

(defn- engine-lost! [msg]
  (js/console.error "Model engine lost:" msg)
  (swap! state assoc :loaded? false
         :model-status {:text gpu-lost-text :progress nil}))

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
                                   :on-answer (fn [n res]
                                                (swap! state #(-> %
                                                                  (assoc-in [:answers n] (assoc res :model-answer (:answer res)))
                                                                  (update :pending disj n)
                                                                  (assoc :status (str "Asking the model… (" n " of 10 done)")))))})]
          (when fatal (engine-lost! fatal))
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
                        {:answer (or (:model-answer a) (:answer a)) :evidence (:evidence a)})
          (p/then (fn [text] (swap! state assoc-in [:answers n :explanation] text)))
          (p/catch (fn [e] (swap! state assoc-in [:answers n :explanation] (str "Couldn't get an explanation: " (err-text e)))))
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
  (let [{:keys [gpu model-id]} @state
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
                      {:status :bad :text "The model can't run in this browser: WebGPU isn't usable here. You can still score cases by hand."})]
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

(defn site-header []
  [:header.site-header
   [:div.wrap.header-inner
    [:div
     [:h1 "Naranjo Assistant"]
     [:p.tagline "Adverse drug reaction causality scoring with a language model that runs in your browser"]]
    [:span.privacy-pill {:title "The model runs on your device via WebGPU. Only the drug name is sent to openFDA for the label lookup."}
     [:svg {:view-box "0 0 20 20" :width 14 :height 14 :aria-hidden true}
      [:path {:fill "currentColor" :d "M10 1.5 3 4.5v5c0 4.3 2.9 7.9 7 9 4.1-1.1 7-4.7 7-9v-5l-7-3Zm0 2.2 5 2.1v3.7c0 3.2-2.1 6-5 7-2.9-1-5-3.8-5-7V5.8l5-2.1Z"}]]
     "Runs locally: case text never leaves your device"]]])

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
        (when (seq (:others model-options))
          [:optgroup {:label "All WebLLM models (not evaluated)"}
           (for [{:keys [id label]} (:others model-options)]
             ^{:key id} [:option {:value id} label])])]]
      [:button#load-btn.btn {:disabled loading? :on-click load-model!}
       (if loaded? "Switch model" "Load model")]
      [:div.model-status
       [:div#model-status-text.muted text]
       (when (some? progress)
         [:div.progress [:div.progress-fill {:style {:width (str (js/Math.round (* 100 progress)) "%")}}]])]]]))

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
        ex (cases/case-by-id example-id)
        busy? (or running? loading? (:running? bench))]
    [:div.card
     [:div.card-head
      [:h2 "Case"]
      [:select#example-select {:aria-label "Load example" :value (or example-id "") :disabled running?
                               :on-change #(load-example! (target-value %))}
       [:option {:value ""} "Load an example…"]
       (for [c cases/cases] ^{:key (:id c)} [:option {:value (:id c)} (:title c)])]]
     [:div.row-2
      [:label.field [:span "Suspect drug"]
       [:input#drug {:type "text" :placeholder "e.g. atorvastatin" :auto-complete "off" :value drug
                     :disabled (not editing?)
                     :on-change #(swap! state assoc-in [:input :drug] (target-value %))}]]
      [:label.field [:span "Adverse event"]
       [:input#event {:type "text" :placeholder "e.g. rhabdomyolysis" :auto-complete "off" :value event
                      :disabled (not editing?)
                      :on-change #(swap! state assoc-in [:input :event] (target-value %))}]]]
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
       [:div.note [:strong (:style ex) "."] " " (:note ex)])]))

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

(defn label-panel []
  (let [lbl (:label @state)]
    (when lbl
      [:div.label-panel
       (case (:state lbl)
         :skipped [:span.muted "Label lookup skipped: drug or event not given."]
         :loading [:<> [:span.spinner] " Looking up " [:strong (:drug lbl)] " on openFDA…"]
         :none [:span.muted "No FDA label found for “" (:drug lbl) "”."]
         :error [:span.muted "Label lookup failed: " (:message lbl)]
         :done (let [{:keys [sum search]} lbl
                     {:keys [brand generic effective dailymed]} sum]
                 [:<>
                  [:div [:strong "FDA label: "] (if (str/blank? brand) generic brand)
                   (when (and (not (str/blank? brand)) (not (str/blank? generic)))
                     (str " (" (str/lower-case generic) ")"))
                   (when-not (str/blank? effective) (str ", revised " effective))
                   (when dailymed
                     [:<> " · " [:a {:href dailymed :target "_blank" :rel "noopener"} "DailyMed"]])]
                  [:div.muted.small "Terms searched: " (str/join ", " (:terms search))]
                  (if (seq (:hits search))
                    (for [h (take 3 (:hits search))]
                      ^{:key (:section h)}
                      [:div.hit [:strong (:section-name h) ": "] (:snippet h)])
                    [:div.small "Not found in the boxed warning, warnings, adverse reactions or interactions sections."])])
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
     (when explanation [:div.explanation explanation])
     (when (and (> n 1) (some? model-answer) (not= source :rule) loaded? (not running?) (not explanation))
       [:button.btn.btn-small.btn-ghost.explain-btn {:disabled (contains? explaining n) :on-click #(explain! n)}
        (if (contains? explaining n) [:<> [:span.spinner] " Explaining…"] "Explain")])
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
                   [(bench/fixed0 (:decode-rate run)) "Tokens/s writing"]]]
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
          [:th.num "s/case"] [:th.num "tok/s"]]]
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
            [:td.num (bench/fixed0 (:decode-rate r))]])]]])))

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
      " The narrative is read once and the questions are asked as one conversation. Answers are a few tokens each (sentence numbers, not copied text), and explanations are written only when you click Explain. Q6 (placebo) and Q7 (drug level) are answered by rule when the narrative mentions neither."]
     [:li [:strong "Every answer must cite evidence."]
      " A Yes or No that cites no sentence is set to Don't know and flagged."]
     [:li [:strong "Q1 comes from the FDA label."]
      " \"Previous conclusive reports\" can't be judged from a narrative, so the app searches the drug's label on openFDA, with the model suggesting label-style synonyms for the event."]
     [:li [:strong "Everything runs locally."]
      " The model is downloaded once and runs on your GPU through "
      [:a {:href "https://github.com/mlc-ai/web-llm"} "WebLLM"] ". Only the drug name is sent to openFDA."]]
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
    [:p "A browser with WebGPU (recent Chrome or Edge on desktop is the most reliable) and access to the model files on Hugging Face. The recommended model is a download of about 2.5–4 GB, cached after the first visit. The \"Will it run here?\" tab checks all of this. Without WebGPU you can still load the examples and score cases by hand."]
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
