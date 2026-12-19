(ns naranjo.envinfo-test
  (:require [cljs.test :refer [deftest is testing]]
            [naranjo.envinfo :as env]
            [naranjo.stats :as stats]))

(def safari-mac "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/26.5 Safari/605.1.15")
(def chrome-win "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/143.0.0.0 Safari/537.36")
(def edge-win "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/143.0.0.0 Safari/537.36 Edg/143.0.3650.66")
(def firefox-linux "Mozilla/5.0 (X11; Linux x86_64; rv:146.0) Gecko/20100101 Firefox/146.0")

(deftest browser-labels
  (testing "Safari: real version from Version/, not the frozen Mac OS 10_15_7"
    (is (= "Safari 26.5 on macOS" (env/browser-label {:ua safari-mac}))))
  (testing "user-agent fallbacks"
    (is (= "Chrome 143 on Windows" (env/browser-label {:ua chrome-win})))
    (is (= "Microsoft Edge 143 on Windows" (env/browser-label {:ua edge-win})))
    (is (= "Firefox 146 on Linux" (env/browser-label {:ua firefox-linux}))))
  (testing "client hints win, without fake brands or plain Chromium"
    (is (= "Google Chrome 143 on Windows"
           (env/browser-label {:ua chrome-win
                               :brands [{:brand "Not_A Brand" :version "24"} {:brand "Chromium" :version "143"} {:brand "Google Chrome" :version "143"}]
                               :platform "Windows"})))
    (is (= "Chromium 158 on Linux"
           (env/browser-label {:ua "x" :brands [{:brand "Not)A;Brand" :version "8"} {:brand "Chromium" :version "158"}] :platform "Linux"}))))
  (is (= "Unknown browser" (env/browser-label {:ua ""}))))

(deftest gpu-labels
  (testing "Safari's privacy-generic info is collapsed and explained"
    (is (= "Apple (model not reported by this browser)"
           (env/gpu-label {:vendor "apple" :architecture "apple" :description "apple"})))
    (is (= "Intel (model not reported by this browser)" (env/gpu-label {:vendor "intel" :architecture "" :description nil}))))
  (testing "full details are kept, without repeats"
    (is (= "Intel · Gen-12lp · Intel(R) Iris(R) Xe Graphics"
           (env/gpu-label {:vendor "intel" :architecture "gen-12lp" :description "Intel(R) Iris(R) Xe Graphics"})))
    (is (= "Google · Swiftshader" (env/gpu-label {:vendor "google" :architecture "swiftshader" :description "swiftshader"}))))
  (is (= "Not reported by this browser" (env/gpu-label {}))))

(deftest token-weighted-rates
  (let [;; first question reads the narrative (500 tokens in 2 s); follow-ups read 100 tokens in 1 s each
        st (-> stats/zero
               (stats/add-call {:prompt_tokens 500 :completion_tokens 10
                                :extra {:time_to_first_token_s 2.0 :time_per_output_token_s 0.05}} 2500)
               (stats/add-call {:prompt_tokens 100 :completion_tokens 10
                                :extra {:time_to_first_token_s 1.0 :time_per_output_token_s 0.05}} 1500)
               (stats/add-call {:prompt_tokens 100 :completion_tokens 10
                                :extra {:time_to_first_token_s 1.0 :time_per_output_token_s 0.05}} 1500))
        {:keys [prefill decode]} (stats/rates st)]
    (is (= 3 (:calls st)))
    (is (= 700 (:prompt-tokens st)))
    (is (= 175 prefill) "700 tokens / 4 s, not the per-call average of 150")
    (is (< 19.99 decode 20.01) "30 tokens / 1.5 s"))
  (testing "falls back to per-call rates when timings are missing"
    (let [st (stats/add-call stats/zero {:prompt_tokens 500 :completion_tokens 10
                                         :extra {:prefill_tokens_per_s 250 :decode_tokens_per_s 12}} 100)]
      (is (= 250 (:prefill (stats/rates st))))
      (is (< 11.99 (:decode (stats/rates st)) 12.01))))
  (testing "no data, no rate"
    (is (= {:prefill nil :decode nil} (stats/rates stats/zero)))
    (is (= {:prefill nil :decode nil} (stats/rates (stats/add-call stats/zero {} 10))))))
