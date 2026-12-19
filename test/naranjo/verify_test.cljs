(ns naranjo.verify-test
  (:require [cljs.test :refer [deftest is]]
            [naranjo.verify :as v]
            [naranjo.cases :as cases]))

(def n (:narrative (cases/case-by-id "statin-rhabdo")))

(deftest exact-match-and-span
  (let [r (v/locate-quote "CK was 18,400 U/L and urinalysis showed myoglobinuria." n)]
    (is (= :exact (:status r)))
    (is (= "CK was 18,400 U/L and urinalysis showed myoglobinuria"
           (apply subs n (first (:spans r)))))))

(deftest punctuation-and-case-insensitive
  (is (= :exact (:status (v/locate-quote "ck was 18,400 u/l AND urinalysis   showed myoglobinuria" n))))
  (is (= :none (:status (v/locate-quote "\"ck was 18400 u l and urinalysis showed myoglobinuria\"" n))) "18400 is not 18 400"))

(deftest approximate-and-missing
  (is (= :none (:status (v/locate-quote "Both drugs were stopped and she was given IV fluids" n))))
  (is (= :approx (:status (v/locate-quote "no other cause for the rhabdomyolysis was found" n))))
  (is (= :none (:status (v/locate-quote "The patient was rechallenged with atorvastatin" n))))
  (is (= :empty (:status (v/locate-quote "" n))))
  (is (= :empty (:status (v/locate-quote "  \"\" " n)))))

(deftest ellipsis-pieces
  (let [r (v/locate-quote "Both drugs were stopped ... her symptoms resolved" n)]
    (is (= :exact (:status r)))
    (is (= 2 (count (:spans r))))))

(deftest whole-words-only
  (is (= :none (:status (v/locate-quote "statin" "Atorvastatin was given")))))

(deftest unicode-letters
  (is (= :exact (:status (v/locate-quote "bilirubin 98 µmol/L" "Bilirubin 98 µmol/L on day 3.")))))
