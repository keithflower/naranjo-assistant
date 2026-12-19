(ns naranjo.cases
  "Synthetic test cases, inlined from cases.edn at compile time."
  (:require [cljs.reader :as reader]
            [shadow.resource :as rc]))

(def cases (reader/read-string (rc/inline "./cases.edn")))

(def case-by-id (into {} (map (juxt :id identity)) cases))
