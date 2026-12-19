(ns naranjo.reply-test
  (:require [cljs.test :refer [deftest is]]
            [naranjo.reply :refer [parse-reply]]
            [naranjo.prompts :as prompts]))

(deftest parse-reply-cases
  (is (= "yes" (:answer (parse-reply "{\"evidence\":\"x\",\"reasoning\":\"y\",\"answer\":\"yes\"}"))))
  (is (= "unknown" (:answer (parse-reply "<think>hmm {\"answer\":\"no\"}</think>\nSo: {\"evidence\":\"\",\"reasoning\":\"r\",\"answer\":\"unknown\"}"))))
  (is (= "no" (:answer (parse-reply "Reasoning...\n```json\n{\"evidence\": \"a {b}\", \"reasoning\": \"c\", \"answer\": \"no\"}\n```"))))
  (is (nil? (parse-reply "<think>still thinking and ran out")))
  (is (nil? (parse-reply "no json here")))
  (is (= ["a" "b"] (:terms (parse-reply "{\"terms\": [\"a\", \"b\"]}")))))

(deftest quote-rule
  (is (= :unknown (:answer (prompts/apply-quote-rule {:answer :no :quote {:status :empty} :flags []}))))
  (is (= :unknown (:answer (prompts/apply-quote-rule {:answer :yes :quote {:status :none} :flags []}))))
  (is (= 1 (count (:flags (prompts/apply-quote-rule {:answer :yes :quote {:status :none} :flags []})))))
  (is (= :yes (:answer (prompts/apply-quote-rule {:answer :yes :quote {:status :approx} :flags []}))))
  (is (= :unknown (:answer (prompts/apply-quote-rule {:answer :unknown :quote {:status :empty} :flags []})))))

(deftest model-ids
  (is (= "Qwen3-4B-q4f16_1-MLC" (prompts/model-id-for "Qwen3-4B" true)))
  (is (= "Qwen3-4B-q4f32_1-MLC" (prompts/model-id-for "Qwen3-4B" false)))
  (is (prompts/supports-thinking? "Qwen3.5-4B-q4f16_1-MLC"))
  (is (not (prompts/supports-thinking? "Llama-3.2-3B-Instruct-q4f16_1-MLC"))))
