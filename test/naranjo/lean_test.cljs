(ns naranjo.lean-test
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [naranjo.cases :as cases]
            [naranjo.core :as core]
            [naranjo.lean :as lean]
            [naranjo.sentences :as s]))

(deftest sentence-splitting
  (let [t "62F commenced lisinopril 10 mg od in March. Developed dry cough approx. 3 weeks later. Serum digoxin 3.1 ng/mL (range 0.5-2.0). Stopped!"
        ss (s/split-sentences t)]
    (is (= ["62F commenced lisinopril 10 mg od in March."
            "Developed dry cough approx. 3 weeks later."
            "Serum digoxin 3.1 ng/mL (range 0.5-2.0)."
            "Stopped!"]
           (map :text ss)))
    (is (= [1 2 3 4] (map :id ss)))
    (doseq [{:keys [text span]} ss]
      (is (= text (apply subs t span)) "spans index the original text")))
  (testing "newlines split; blank lines ignored"
    (is (= ["Line one" "Line two."] (map :text (s/split-sentences "Line one\n\n  Line two.")))))
  (testing "lower-case social media text still splits on sentence punctuation"
    (is (= 2 (count (s/split-sentences "i feel SO tired all the time. stopped taking it 3 days ago lol")))))
  (testing "every test narrative splits into sensible sentences"
    (doseq [c cases/cases
            :let [ss (s/split-sentences (:narrative c))]]
      (is (<= 1 (count ss) 12) (:id c))
      (is (= (str/replace (:narrative c) #"\s+" "")
             (str/replace (apply str (map :text ss)) #"\s+" ""))
          (str (:id c) ": no text lost")))))

(deftest valid-ids
  (let [ss (s/split-sentences "One. Two. Three.")]
    (is (= [1 3] (s/valid-ids ss [1 3 3 7 0 -1])))
    (is (= [2] (s/valid-ids ss ["S2"])))
    (is (= [] (s/valid-ids ss [])))))

(deftest gating
  (let [by-id cases/case-by-id]
    (is (some? (lean/gated 6 (:narrative (by-id "statin-rhabdo")))) "no placebo -> not asked")
    (is (nil? (lean/gated 6 (:narrative (by-id "statin-nof1")))) "placebo mentioned -> asked")
    (is (nil? (lean/gated 7 (:narrative (by-id "digoxin-toxicity")))) "serum level -> asked")
    (is (nil? (lean/gated 7 (:narrative (by-id "lithium-tremor")))) "lithium level -> asked")
    (is (some? (lean/gated 7 (:narrative (by-id "amox-rash")))))
    (is (nil? (lean/gated 5 "anything")) "only Q6 and Q7 are gated"))
  (testing "gating never contradicts a reference answer"
    (doseq [c cases/cases, n [6 7]
            :when (lean/gated n (:narrative c))]
      (is (some #{:unknown} (get-in c [:truth n])) (str (:id c) " Q" n)))))

(deftest interpret-and-evidence-rule
  (let [ss (s/split-sentences "One. Two. Three.")]
    (is (= :yes (:answer (lean/interpret ss {:answer "yes" :evidence [2]}))))
    (is (= [2] (:evidence (lean/interpret ss {:answer "yes" :evidence [2 9]}))))
    (is (= :unknown (:answer (lean/interpret ss {:answer "no" :evidence []}))) "no citation -> unknown")
    (is (= :no (:raw (lean/interpret ss {:answer "no" :evidence []}))))
    (is (= :unknown (:answer (lean/interpret ss {:answer "yes" :evidence [9]}))) "only invalid citations -> unknown")
    (is (= :unknown (:answer (lean/interpret ss {:answer "unknown" :evidence []}))))
    (is (= :unknown (:answer (lean/interpret ss nil))))
    (is (= [[5 9]] (lean/evidence-spans ss [2])))))

(deftest prompts
  (let [c (cases/case-by-id "statin-rhabdo")
        ss (s/split-sentences (:narrative c))
        sys (lean/system-prompt c ss)]
    (is (str/includes? sys "[1] A 71-year-old woman"))
    (is (str/includes? sys "Suspect drug: atorvastatin"))
    (is (not (str/includes? (lean/question-prompt (core/question-by-n 5)) "71-year-old"))
        "question prompt carries no narrative, so the system prefix is shared")
    (is (= ["q2" "q5"] (:required (lean/all-questions-schema [(core/question-by-n 2) (core/question-by-n 5)]))))))

(deftest several-products
  (let [sents (naranjo.sentences/split-sentences "He got three vaccines. He developed GBS.")
        one (naranjo.lean/system-prompt {:drug "influenza vaccine" :event "GBS"} sents)
        many (naranjo.lean/system-prompt {:drug "influenza vaccine, yellow fever vaccine, tetanus vaccine" :event "GBS"} sents)]
    (is (clojure.string/includes? one "Suspect drug: influenza vaccine\nAdverse event"))
    (is (not (clojure.string/includes? one "Other drugs")))
    (is (clojure.string/includes? many "Suspect drug: influenza vaccine\nOther drugs or vaccines given (not the suspect): yellow fever vaccine, tetanus vaccine\nAdverse event"))))
