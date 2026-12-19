(ns naranjo.envinfo
  "Readable descriptions of the browser and GPU for the \"Will it run here?\"
  check. Pure functions over what the browser reports."
  (:require [clojure.string :as str]))

(defn- os-from-ua [ua]
  (cond
    (re-find #"iPhone|iPad|iPod" ua) "iOS/iPadOS"
    (re-find #"Macintosh|Mac OS X" ua) "macOS"
    (re-find #"Windows" ua) "Windows"
    (re-find #"CrOS" ua) "ChromeOS"
    (re-find #"Android" ua) "Android"
    (re-find #"Linux" ua) "Linux"
    :else nil))

(defn- major [v] (first (str/split (or v "") #"\.")))

(defn- browser-from-ua
  "Browser name and version from a user-agent string. Order matters: Edge and
  Opera also say Chrome, and Chrome also says Safari. Safari's real version
  is in Version/x.y (its Mac OS version is frozen at 10_15_7)."
  [ua]
  (let [v (fn [re] (second (re-find re ua)))]
    (cond
      (v #"Edg[A-Za-z]*/([\d.]+)") (str "Microsoft Edge " (major (v #"Edg[A-Za-z]*/([\d.]+)")))
      (v #"OPR/([\d.]+)") (str "Opera " (major (v #"OPR/([\d.]+)")))
      (v #"Firefox/([\d.]+)") (str "Firefox " (major (v #"Firefox/([\d.]+)")))
      (v #"(?:Chrome|CriOS)/([\d.]+)") (str "Chrome " (major (v #"(?:Chrome|CriOS)/([\d.]+)")))
      (and (re-find #"Safari/" ua) (v #"Version/([\d.]+)")) (str "Safari " (v #"Version/([\d.]+)"))
      :else nil)))

(defn- browser-from-brands
  "Browser from User-Agent Client Hints brands (Chromium-based browsers).
  Drops the deliberately fake \"Not A Brand\" entries and prefers a specific
  brand (Google Chrome, Microsoft Edge) over plain Chromium."
  [brands]
  (let [real (remove #(re-find #"(?i)not.?a.?brand" (:brand %)) brands)
        pick (or (first (remove #(= "Chromium" (:brand %)) real)) (first real))]
    (when pick (str (:brand pick) " " (:version pick)))))

(defn- normalise-platform [p]
  (case p
    ("macOS" "Mac OS X") "macOS"
    ("Chrome OS" "ChromeOS" "Chromium OS") "ChromeOS"
    ("" nil) nil
    p))

(defn browser-label
  "e.g. \"Safari 26.5 on macOS\", \"Google Chrome 143 on Windows\".
  brands: [{:brand :version}] from navigator.userAgentData, if available."
  [{:keys [ua brands platform]}]
  (let [ua (or ua "")
        name (or (when (seq brands) (browser-from-brands brands))
                 (browser-from-ua ua)
                 "Unknown browser")
        os (or (normalise-platform platform) (os-from-ua ua))]
    (str name (when os (str " on " os)))))

(defn- capitalise [s]
  (if (str/blank? s) s (str (str/upper-case (subs s 0 1)) (subs s 1))))

(defn gpu-label
  "Readable GPU description from WebGPU adapter info. Removes repeats (Safari
  reports the same generic word in every field, for privacy) and says when
  the browser withholds the details."
  [{:keys [vendor architecture description]}]
  (let [parts (reduce (fn [acc p]
                        (if (or (str/blank? p)
                                (some #(= (str/lower-case %) (str/lower-case p)) acc))
                          acc
                          (conj acc p)))
                      [] [vendor architecture description])]
    (cond
      (empty? parts) "Not reported by this browser"
      (and (= 1 (count parts)) (str/blank? description))
      (str (capitalise (first parts)) " (model not reported by this browser)")
      (and (= 1 (count parts)) (= (str/lower-case (first parts)) (str/lower-case (or description ""))))
      (str (capitalise (first parts)) " (model not reported by this browser)")
      :else (str/join " · " (map capitalise parts)))))
