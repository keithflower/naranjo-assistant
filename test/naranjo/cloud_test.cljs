(ns naranjo.cloud-test
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [naranjo.cloud :as cloud]
            [naranjo.lean :as lean]
            [naranjo.llm :as llm]
            [naranjo.stats :as stats]
            [naranjo.benchmark :as bench]
            [naranjo.cases :as cases]
            [naranjo.core :as core]))

(def msgs [{:role "system" :content "SYSTEM"}
           {:role "user" :content "Q2?"}
           {:role "assistant" :content "{\"evidence\":[1],\"answer\":\"yes\"}"}
           {:role "user" :content "Q3?"}])

(deftest ids
  (is (cloud/cloud-id? "cloud:anthropic"))
  (is (not (cloud/cloud-id? "Qwen3.5-4B-q4f16_1-MLC")))
  (is (not (cloud/cloud-id? nil)))
  (is (= :openai (cloud/provider-of "cloud:openai")))
  (is (nil? (cloud/provider-of "Qwen3.5-4B-q4f16_1-MLC"))))

(deftest urls
  (is (cloud/local-url? "http://localhost:11434/v1"))
  (is (cloud/local-url? "http://127.0.0.1:1234/v1"))
  (is (not (cloud/local-url? "https://openrouter.ai/api/v1")))
  (is (not (cloud/local-url? "https://localhost.evil.com/v1")))
  (is (= "openrouter.ai" (cloud/host-of "https://openrouter.ai/api/v1")))
  (is (= "localhost" (cloud/host-of "http://localhost:11434/v1")))
  (is (= "https://x.test/v1" (cloud/normalise-base-url " https://x.test/v1/chat/completions ")))
  (is (= "https://x.test/v1" (cloud/normalise-base-url "https://x.test/v1/"))))

(deftest strict
  (let [s (cloud/strict-schema (lean/all-questions-schema (take 2 core/questions-for-model)))]
    (is (false? (:additionalProperties s)))
    (is (false? (get-in s [:properties "q2" :additionalProperties])))
    (is (nil? (get-in s [:properties "q2" :properties :evidence :additionalProperties])))))

(deftest anthropic-request
  (testing "lean Haiku: thinking off, low effort, schema, system cached, no temperature"
    (let [b (cloud/anthropic-body "claude-haiku-5-5" false {:messages msgs :schema lean/answer-schema :max-tokens 60})]
      (is (= "claude-haiku-5-5" (:model b)))
      (is (= 60 (:max_tokens b)))
      (is (= {:type "disabled"} (:thinking b)))
      (is (= "low" (get-in b [:output_config :effort])))
      (is (= "json_schema" (get-in b [:output_config :format :type])))
      (is (false? (get-in b [:output_config :format :schema :additionalProperties])))
      (is (= [{:type "text" :text "SYSTEM" :cache_control {:type "ephemeral"}}] (:system b)))
      (is (= ["user" "assistant" "user"] (map :role (:messages b))))
      (is (not-any? #(contains? b %) [:temperature :top_p :top_k]))))
  (testing "Sonnet uses between_tools to switch thinking off"
    (is (= {:type "between_tools"} (:thinking (cloud/anthropic-body "claude-sonnet-5-5" false {:messages msgs})))))
  (testing "Opus always thinks: no thinking field, room for it in max_tokens"
    (let [b (cloud/anthropic-body "claude-opus-5-5" false {:messages msgs :max-tokens 60})]
      (is (not (contains? b :thinking)))
      (is (= 4060 (:max_tokens b)))
      (is (= "low" (get-in b [:output_config :effort])))))
  (testing "reasoning mode: model's own thinking and effort, large budget"
    (let [b (cloud/anthropic-body "claude-haiku-5-5" true {:messages msgs :max-tokens 60})]
      (is (not (contains? b :thinking)))
      (is (nil? (get-in b [:output_config :effort])))
      (is (= 16060 (:max_tokens b)))))
  (testing "no schema: no format"
    (is (nil? (get-in (cloud/anthropic-body "claude-haiku-5-5" false {:messages msgs}) [:output_config :format])))))

(deftest anthropic-response
  (let [r (cloud/parse-anthropic "claude-sonnet-5-5"
                                 {:content [{:type "thinking" :thinking "hmm"}
                                            {:type "text" :text "{\"evidence\":[2],\"answer\":\"no\"}"}]
                                  :stop_reason "end_turn"
                                  :usage {:input_tokens 100 :output_tokens 20
                                          :cache_read_input_tokens 1000 :cache_creation_input_tokens 0}})]
    (is (= "{\"evidence\":[2],\"answer\":\"no\"}" (:text r)))
    (is (= "end_turn" (:finish r)))
    (is (= 1100 (get-in r [:usage :prompt_tokens])))
    (is (= 20 (get-in r [:usage :completion_tokens])))
    ;; 100*2 + 1000*0.2 + 20*10 = 600 per million
    (is (< (js/Math.abs (- 0.0006 (get-in r [:usage :cost_usd]))) 1e-12)))
  (is (nil? (cloud/anthropic-cost "some-future-model" {:input_tokens 5}))))

(deftest openai-request-and-response
  (let [b (cloud/openai-body "qwen3.5:4b" true {:messages msgs :schema lean/answer-schema :max-tokens 60})]
    (is (= "system" (:role (first (:messages b)))))
    (is (= 0 (:temperature b)))
    (is (= "json_schema" (get-in b [:response_format :type])))
    (is (true? (get-in b [:response_format :json_schema :strict]))))
  (is (nil? (:response_format (cloud/openai-body "m" false {:messages msgs :schema lean/answer-schema}))))
  (let [r (cloud/parse-openai {:choices [{:message {:content "{}"} :finish_reason "stop"}]
                               :usage {:prompt_tokens 7 :completion_tokens 3 :cost 0.0001}})]
    (is (= {:prompt_tokens 7 :completion_tokens 3 :cost_usd 0.0001} (:usage r))))
  (is (cloud/schema-unsupported? 400 "response_format json_schema is not supported"))
  (is (not (cloud/schema-unsupported? 401 "invalid key"))))

(deftest errors
  (is (:fatal? (cloud/error-text :anthropic 401 "invalid x-api-key")))
  (is (:fatal? (cloud/error-text :anthropic 400 "Your credit balance is too low")))
  (is (not (:fatal? (cloud/error-text :anthropic 400 "bad request"))))
  (is (:retry? (cloud/error-text :anthropic 529 "Overloaded")))
  (is (:retry? (cloud/error-text :openai 429 "slow down")))
  (is (str/includes? (cloud/network-error-text :openai "http://localhost:11434/v1") "OLLAMA_ORIGINS"))
  (testing "a fatal cloud error stops a run but isn't reported as a GPU problem"
    (let [msg (str cloud/stop-prefix "Anthropic didn't accept the API key (401).")]
      (is (llm/fatal-error? msg))
      (is (not (llm/gpu-error? msg)))
      (is (llm/gpu-error? "Device was lost")))))

(deftest cost
  (is (< (cloud/estimate-per-case "claude-haiku-5-5" false) 0.002))
  (is (< 0.01 (cloud/estimate-per-case "claude-sonnet-5-5" false) 0.03))
  (is (> (cloud/estimate-per-case "claude-opus-5-5" false) (cloud/estimate-per-case "claude-sonnet-5-5" false)))
  (is (> (cloud/estimate-per-case "claude-sonnet-5-5" true) (cloud/estimate-per-case "claude-sonnet-5-5" false)))
  (is (= "under 0.1¢" (cloud/cents 0.0009)))
  (is (= "about 0.5¢" (cloud/cents 0.005)))
  (is (= "about 2¢" (cloud/cents 0.019)))
  (is (= "$0.0012" (bench/usd 0.0012)))
  (is (= "$0.034" (bench/usd 0.034)))
  (testing "stats sum cost only when reported"
    (let [st (-> stats/zero
                 (stats/add-call {:prompt_tokens 10 :completion_tokens 2 :cost_usd 0.01} 100)
                 (stats/add-call {:prompt_tokens 10 :completion_tokens 2 :cost_usd 0.02} 100))]
      (is (< (js/Math.abs (- 0.03 (:cost-usd st))) 1e-12)))
    (is (nil? (:cost-usd (stats/add-call stats/zero {:prompt_tokens 10} 5))))))

(deftest real-world-examples
  (is (= 6 (count cases/real-cases)))
  (doseq [c cases/real-cases]
    (testing (:id c)
      (is (str/starts-with? (:id c) "vaers-"))
      (is (pos-int? (get-in c [:source :vaers-id])))
      (is (every? #(not (str/blank? (% c))) [:title :drug :event :narrative :note]))
      (is (nil? (:truth c)) "real reports have no reference answers")
      ;; the drug field may use the product's proper name (for the label lookup)
      ;; where the reporter wrote a generic description such as "flu vaccine"
      (is (re-find (re-pattern (str "(?i)" (first (str/split (:drug c) #" ")) "|vaccin")) (:narrative c))
          "the suspect product is named in the narrative")
      (is (nil? (cases/case-by-id (:id c))) "not mixed into the benchmark set")
      (is (= c (cases/example-by-id (:id c)))))))
