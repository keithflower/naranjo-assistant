(ns naranjo.reply
  "Reading JSON out of a model's reply."
  (:require [clojure.string :as str]))

(defn- try-parse [s]
  (try
    (js->clj (js/JSON.parse s) :keywordize-keys true)
    (catch :default _ nil)))

(defn- indexes-of [s ch]
  (keep-indexed (fn [i c] (when (= c ch) i)) s))

(defn parse-reply
  "Pull the last JSON object with an :answer or :terms key out of a reply.
  Handles <think> blocks, prose around the JSON and ``` fences. Returns nil
  if none is found, including when thinking was cut off."
  [text]
  (when-not (str/blank? text)
    (let [t (str/replace text #"<think>[\s\S]*?</think>" "")]
      (when-not (str/includes? t "<think>")
        (let [t (str/replace t #"```(?:json)?" "")
              opens (vec (indexes-of t "{"))]
          (first
           (for [end (reverse (indexes-of t "}"))
                 start (reverse (filter #(< % end) opens))
                 :let [obj (try-parse (subs t start (inc end)))]
                 :when (and (map? obj) (or (contains? obj :answer) (contains? obj :terms)))]
             obj)))))))
