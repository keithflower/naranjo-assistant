(ns naranjo.cases
  "Example cases, inlined from EDN at compile time.
  cases: synthetic, with reference answers (used for benchmarking).
  real-cases: real VAERS reports, no reference answers (for trying the app)."
  (:require [cljs.reader :as reader]
            [shadow.resource :as rc]))

(def cases (reader/read-string (rc/inline "./cases.edn")))

(def real-cases (reader/read-string (rc/inline "./real_cases.edn")))

(def case-by-id (into {} (map (juxt :id identity)) cases))

(def example-by-id (into case-by-id (map (juxt :id identity)) real-cases))

(defn vaers-url
  "Where to check a VAERS report. The official search needs a form, so this
  points to the data download page; the ID identifies the report."
  [_id]
  "https://vaers.hhs.gov/data.html")
