(ns naranjo.cloud-engine
  "Cloud engines: the Claude API and OpenAI-compatible endpoints, called
  directly from the browser with the user's own key. They implement the same
  Engine protocol as the local model, so the assessment flow is unchanged.
  These APIs are stateless, so the growing conversation is resent on each call
  (Claude caches the narrative part to keep the cost down)."
  (:require [clojure.string :as str]
            [promesa.core :as p]
            [naranjo.cloud :as cloud]
            [naranjo.llm :as llm]))

(defn- headers-of [provider api-key]
  (case provider
    :anthropic {"content-type" "application/json"
                "x-api-key" api-key
                "anthropic-version" cloud/anthropic-version
                ;; required for calls from a web page; the key is the user's own
                "anthropic-dangerous-direct-browser-access" "true"}
    :openai (cond-> {"content-type" "application/json"}
              (not (str/blank? api-key)) (assoc "authorization" (str "Bearer " api-key)))))

(defn- read-json [^js resp]
  (-> (.text resp)
      (p/then (fn [t] (try (js->clj (js/JSON.parse t) :keywordize-keys true)
                           (catch :default _ {:raw t}))))))

(defn- error-message [body]
  (or (get-in body [:error :message])
      (when (string? (:error body)) (:error body))
      (:message body) (:detail body) (:raw body) ""))

(defn- http-error [provider status body]
  (let [{:keys [fatal? retry? text]} (cloud/error-text provider status (error-message body))]
    (ex-info (if fatal? (str cloud/stop-prefix text) text)
             {:status status :retry? retry? :message (error-message body)})))

(defn- request!
  "Promise of the parsed JSON body. Retries rate-limit and overload errors up
  to three times. abort is an atom holding the current AbortController."
  [{:keys [provider url method body api-key abort]}]
  (p/loop [attempt 1]
    (let [ctl (js/AbortController.)
          _ (when abort (reset! abort ctl))
          init (cond-> {:method (or method "POST")
                        :headers (headers-of provider api-key)
                        :signal (.-signal ctl)}
                 body (assoc :body (js/JSON.stringify (clj->js body))))]
      (-> (js/fetch url (clj->js init))
          (p/catch (fn [e]
                     (if (= "AbortError" (.-name e))
                       (throw (ex-info "Stopped." {:aborted? true}))
                       (throw (ex-info (cloud/network-error-text provider url) {:network? true})))))
          (p/then (fn [^js resp]
                    (p/let [parsed (read-json resp)]
                      (if (.-ok resp)
                        {:ok parsed}
                        (let [err (http-error provider (.-status resp) parsed)
                              wait (or (some-> (.get (.-headers resp) "retry-after") js/parseFloat)
                                       (* 2 attempt))]
                          (if (and (:retry? (ex-data err)) (< attempt 3))
                            {:retry (min 20 wait)}
                            (throw err)))))))
          (p/then (fn [{:keys [ok retry]}]
                    (if retry
                      (p/let [_ (p/delay (* 1000 retry))] (p/recur (inc attempt)))
                      ok)))))))

(defn anthropic-engine
  "Claude engine. api-key is held only by this engine (and the app state).
  reasoning? lets the model think before answering (slower, costs more)."
  [{:keys [api-key reasoning?]}]
  (let [model (atom nil)
        abort (atom nil)]
    (reify llm/Engine
      (load! [_ model-id on-progress]
        (on-progress {:progress nil :text "Checking the API key…"})
        (p/let [_ (request! {:provider :anthropic :method "GET" :api-key api-key :abort abort
                             :url (str cloud/anthropic-url "/models/" model-id)})]
          (reset! model model-id)))

      (chat [_ opts]
        (p/let [body (request! {:provider :anthropic :api-key api-key :abort abort
                                :url (str cloud/anthropic-url "/messages")
                                :body (cloud/anthropic-body @model reasoning? opts)})]
          (cloud/parse-anthropic @model body)))

      (interrupt! [_] (some-> @abort .abort))

      (current-model [_]
        (when @model (str @model (when reasoning? " + reasoning")))))))

(defn openai-engine
  "OpenAI-compatible engine: base-url like https://openrouter.ai/api/v1 or
  http://localhost:11434/v1. Uses JSON-schema output where the server supports
  it, and falls back to plain JSON (asked for in the prompt) where it doesn't."
  [{:keys [base-url api-key]}]
  (let [base (cloud/normalise-base-url base-url)
        model (atom nil)
        structured? (atom true)
        abort (atom nil)]
    (reify llm/Engine
      (load! [_ model-id on-progress]
        (on-progress {:progress nil :text (str "Connecting to " (cloud/host-of base) "…")})
        (-> (request! {:provider :openai :method "GET" :api-key api-key :abort abort
                       :url (str base "/models")})
            ;; a server without /models is fine; a bad key or unreachable server is not
            (p/catch (fn [e]
                       (let [{:keys [status network?]} (ex-data e)]
                         (when (or network? (#{401 403} status)) (throw e)))))
            (p/then (fn [_] (reset! model model-id)))))

      (chat [_ opts]
        (let [call (fn [s?] (request! {:provider :openai :api-key api-key :abort abort
                                       :url (str base "/chat/completions")
                                       :body (cloud/openai-body @model s? opts)}))]
          (-> (call @structured?)
              (p/catch (fn [e]
                         (let [{:keys [status message]} (ex-data e)]
                           (if (and @structured? (:schema opts) (cloud/schema-unsupported? status message))
                             (do (js/console.warn "Server rejected JSON schema output; asking for JSON in the prompt instead.")
                                 (reset! structured? false)
                                 (call false))
                             (throw e)))))
              (p/then cloud/parse-openai))))

      (interrupt! [_] (some-> @abort .abort))

      (current-model [_] @model))))
