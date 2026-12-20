(ns naranjo.cloud
  "Pure parts of the cloud engines: provider and model lists, request bodies,
  response parsing, usage and cost. Shared by the app and the tests.

  Two providers:
  - :anthropic, the Claude API called directly from the browser with the
    user's own key (Messages API, structured JSON output).
  - :openai, any OpenAI-compatible chat completions endpoint (OpenRouter,
    Ollama, LM Studio, a company gateway…): base URL, optional key, model ID."
  (:require [clojure.string :as str]))

;; ------------------------------------------------------------------ choices

(def provider-ids {:anthropic "cloud:anthropic" :openai "cloud:openai"})

(defn cloud-id? [id] (boolean (and (string? id) (str/starts-with? id "cloud:"))))

(defn provider-of [id]
  (some (fn [[k v]] (when (= v id) k)) provider-ids))

(def anthropic-url "https://api.anthropic.com/v1")

;; anthropic-version 2026-10-21 removes temperature/top_p/top_k, so none are sent.
(def anthropic-version "2026-10-21")

(def claude-models
  "Prices are US$ per million tokens (input, output, cache read), checked
  20 December 2026. :thinking says how this app keeps lean mode lean:
  :disabled / :between-tools turn thinking off; :always means it can't be
  turned off, so lean mode asks for low effort and leaves room for it."
  [{:id "claude-haiku-5-5" :label "Claude Haiku 5.5" :note "fast, cheapest"
    :price {:in 0.10 :out 0.50 :cache-read 0.01} :thinking :disabled}
   {:id "claude-sonnet-5-5" :label "Claude Sonnet 5.5" :note "balanced"
    :price {:in 2 :out 10 :cache-read 0.20} :thinking :between-tools}
   {:id "claude-opus-5-5" :label "Claude Opus 5.5" :note "most capable, always thinks"
    :price {:in 4 :out 20 :cache-read 0.20} :thinking :always}
   {:id "claude-fable-5-2" :label "Claude Fable 5.2" :note "largest, always thinks"
    :price {:in 8 :out 40 :cache-read 0.80} :thinking :always}])

(def default-claude-model "claude-sonnet-5-5")

(defn claude-model [id]
  (or (first (filter #(= id (:id %)) claude-models))
      {:id id :label id :price nil :thinking :unknown}))

(defn local-url?
  "True for endpoints on the user's own machine."
  [url]
  (boolean (re-find #"(?i)^https?://(localhost|127\.0\.0\.1|\[::1\])(:\d+)?(/|$)" (str url))))

(defn host-of [url]
  (second (re-find #"(?i)^[a-z]+://([^/:?#]+)" (str url))))

(defn normalise-base-url
  "Trim, drop a trailing slash and a pasted /chat/completions."
  [url]
  (-> (str/trim (str url))
      (str/replace #"/+$" "")
      (str/replace #"/chat/completions$" "")))

;; ------------------------------------------------------------------ schemas

(defn strict-schema
  "Add additionalProperties false to every object in a JSON schema (required
  by OpenAI strict mode, recommended by Anthropic)."
  [schema]
  (cond
    (map? schema)
    (let [s (into {} (map (fn [[k v]] [k (strict-schema v)])) schema)]
      (if (= "object" (:type s)) (assoc s :additionalProperties false) s))
    (sequential? schema) (mapv strict-schema schema)
    :else schema))

;; ------------------------------------------------------------------ Anthropic

(defn- split-system [messages]
  (let [[sys rest-msgs] (if (= "system" (:role (first messages)))
                          [(:content (first messages)) (rest messages)]
                          [nil messages])]
    [sys (vec rest-msgs)]))

(defn anthropic-budget
  "max_tokens for a request. Thinking counts toward max_tokens, so when the
  model thinks, leave room for it on top of what the answer needs."
  [{:keys [thinking]} reasoning? wanted]
  (let [wanted (or wanted 400)]
    (cond
      reasoning? (+ wanted 16000)
      (= thinking :always) (+ wanted 4000)
      :else wanted)))

(defn anthropic-body
  "Request body for POST /v1/messages. opts are the Engine chat opts
  (:messages with an optional leading system message, :schema, :max-tokens)."
  [model-id reasoning? {:keys [messages schema max-tokens]}]
  (let [{:keys [thinking] :as m} (claude-model model-id)
        [sys msgs] (split-system messages)
        lean? (not reasoning?)]
    (cond-> {:model model-id
             :max_tokens (anthropic-budget m reasoning? max-tokens)
             :messages (mapv #(select-keys % [:role :content]) msgs)}
      sys (assoc :system [{:type "text" :text sys :cache_control {:type "ephemeral"}}])
      ;; lean: no thinking where it can be switched off, otherwise low effort
      (and lean? (= thinking :disabled)) (assoc :thinking {:type "disabled"})
      (and lean? (= thinking :between-tools)) (assoc :thinking {:type "between_tools"})
      lean? (assoc-in [:output_config :effort] "low")
      schema (assoc-in [:output_config :format] {:type "json_schema" :schema (strict-schema schema)}))))

(defn anthropic-cost
  "Approximate US$ cost of one call from its usage, or nil if prices are unknown.
  Cache writes are charged at 1.25x the input price (5-minute cache)."
  [model-id {:keys [input_tokens output_tokens cache_read_input_tokens cache_creation_input_tokens]}]
  (when-let [{:keys [in out cache-read]} (:price (claude-model model-id))]
    (/ (+ (* in (or input_tokens 0))
          (* 1.25 in (or cache_creation_input_tokens 0))
          (* cache-read (or cache_read_input_tokens 0))
          (* out (or output_tokens 0)))
       1e6)))

(defn parse-anthropic
  "Engine chat result from a Messages API response (keywordized)."
  [model-id {:keys [content stop_reason usage]}]
  (let [text (str/join (for [b content :when (= "text" (:type b))] (:text b)))
        {:keys [input_tokens output_tokens cache_read_input_tokens cache_creation_input_tokens]} usage]
    {:text text
     :finish stop_reason
     :usage {:prompt_tokens (+ (or input_tokens 0) (or cache_read_input_tokens 0) (or cache_creation_input_tokens 0))
             :completion_tokens (or output_tokens 0)
             :cost_usd (anthropic-cost model-id usage)}}))

;; ------------------------------------------------------------------ OpenAI-compatible

(defn openai-body
  "Request body for POST {base}/chat/completions. structured? false drops
  response_format for servers that don't support JSON schemas."
  [model-id structured? {:keys [messages schema max-tokens]}]
  (cond-> {:model model-id
           :messages (mapv #(select-keys % [:role :content]) messages)
           :max_tokens (or max-tokens 400)
           :temperature 0
           :stream false}
    (and schema structured?)
    (assoc :response_format {:type "json_schema"
                             :json_schema {:name "reply" :strict true :schema (strict-schema schema)}})))

(defn parse-openai [{:keys [choices usage]}]
  (let [c (first choices)
        cost (or (:cost usage) (:total_cost usage))]   ; OpenRouter reports cost
    {:text (or (get-in c [:message :content]) "")
     :finish (:finish_reason c)
     :usage {:prompt_tokens (or (:prompt_tokens usage) 0)
             :completion_tokens (or (:completion_tokens usage) 0)
             :cost_usd (when (number? cost) cost)}}))

(defn schema-unsupported?
  "Does this error look like the server rejecting response_format?"
  [status message]
  (boolean (and (#{400 422 404 501} status)
                (re-find #"(?i)response_format|json_schema|structured|schema" (str message)))))

;; ------------------------------------------------------------------ errors

(def stop-prefix "Cloud API stopped: ")

(defn error-text
  "Plain-language message for an HTTP error. fatal? errors stop a run instead
  of failing every remaining question."
  [provider status message]
  (let [who (if (= provider :anthropic) "Anthropic" "The server")]
    (cond
      (= status 401) {:fatal? true :text (str who " didn't accept the API key (401). Check the key and try again.")}
      (= status 403) {:fatal? true :text (str who " refused the request (403): " message)}
      (and (= status 400) (re-find #"(?i)credit balance|billing" (str message)))
      {:fatal? true :text (str "Your API account is out of credit: " message)}
      (= status 404) {:fatal? true :text (str "Not found (404). Check the model ID" (when (= provider :openai) " and the address") ": " message)}
      (= status 429) {:fatal? false :retry? true :text (str "Rate limited (429): " message)}
      (#{500 502 503 504 529} status) {:fatal? false :retry? true :text (str who " is busy or unavailable (" status "): " message)}
      :else {:fatal? false :text (str "Error " status ": " message)})))

(defn network-error-text [provider url]
  (if (and (= provider :openai) (local-url? url))
    (str "Couldn't reach " url ". Is the server running? A local server must allow requests from this page "
         "(for Ollama, set OLLAMA_ORIGINS to this site's address), and your browser may ask for permission "
         "to access devices on your local network.")
    (str "Couldn't reach " (host-of url) ". The network, a firewall or a browser extension may be blocking it"
         (when (= provider :openai) ", or the server doesn't allow requests from web pages (CORS)") ".")))

;; ------------------------------------------------------------------ cost estimate

(def typical-case
  "Rough token counts for one lean assessment of a short narrative: about 7
  model calls (Q6/Q7 usually by rule), each resending the growing
  conversation. Thinking tokens apply to models that always think."
  {:input 9000 :output 150 :thinking 2000})

(defn estimate-per-case
  "Approximate US$ per case for a Claude model, or nil if prices are unknown."
  [model-id reasoning?]
  (let [{:keys [price thinking]} (claude-model model-id)]
    (when-let [{:keys [in out]} price]
      (let [{:keys [input output] think :thinking} typical-case
            out-tokens (+ output (if (or reasoning? (= thinking :always)) (* (if reasoning? 3 1) think) 0))]
        (/ (+ (* in input) (* out out-tokens)) 1e6)))))

(defn cents
  "A small dollar amount in words, e.g. \"about 2¢\" or \"under 0.1¢\"."
  [usd]
  (let [c (* 100 usd)]
    (cond (< c 0.1) "under 0.1¢"
          (< c 1) (str "about " (/ (Math/round (* 10 c)) 10.0) "¢")
          :else (str "about " (Math/round c) "¢"))))
