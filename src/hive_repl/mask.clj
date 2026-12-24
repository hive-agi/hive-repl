(ns hive-repl.mask
  "Hides what looks like a secret in code and output. A help, not a guarantee:
   a secret of an unknown shape stays readable."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def redacted "<redacted>")

(def token-shapes
  "[prefix shortest]: a token is PREFIX at the start of a word, then at least
   SHORTEST token characters."
  [["sk-" 16] ["ghp_" 20] ["gho_" 20] ["ghu_" 20] ["ghs_" 20] ["ghr_" 20] ["github_pat_" 20]
   ["glpat-" 16] ["xoxb-" 16] ["xoxp-" 16] ["AKIA" 16] ["eyJ" 40] ["Bearer " 16] ["bearer " 16]])

(def secret-names
  "A string after a keyword whose name contains one of these is hidden."
  ["password" "passwd" "passphrase" "secret" "token" "api-key" "api_key" "apikey"])

(def ^:private key-begin "-----BEGIN ")
(def ^:private key-end "-----END ")

(defn- token-char? [c]
  (or (Character/isLetterOrDigit (char c)) (contains? #{\_ \- \.} c)))

(defn- name-char? [c] (or (token-char? c) (contains? #{\/ \* \? \!} c)))

(defn- run-end
  "The index where the run of PRED characters from FROM on ends in S."
  [^String s from pred]
  (loop [i (long from)]
    (if (and (< i (.length s)) (pred (.charAt s i))) (recur (inc i)) i)))

(defn- starts-word? [^String s at]
  (or (zero? at) (not (token-char? (.charAt s (dec at))))))

(defn- replace-found
  "S with each [from to] span that FIND answers replaced. FIND takes S and the
   index to look from, and answers [from to hide?] or nil; a span not to hide
   is copied."
  [^String s find]
  (loop [out (StringBuilder.) from 0]
    (if-let [[a b hide?] (find s from)]
      (let [^String span (if hide? redacted (subs s a b))]
        (recur (.append (.append ^StringBuilder out s (int from) (int a)) span) (long b)))
      (if (zero? from) s (str (.append ^StringBuilder out s (int from) (.length s)))))))

(defn- token-span [[^String prefix shortest]]
  (fn [^String s from]
    (let [at (.indexOf s prefix (int from))]
      (when-not (neg? at)
        (let [begin (+ at (count prefix)) end (run-end s begin token-char?)]
          (if (and (starts-word? s at) (<= shortest (- end begin)))
            [at end true]
            [at begin false]))))))

(defn- closing-quote [^String s from]
  (loop [i (long from)]
    (when (< i (.length s))
      (case (.charAt s i)
        \\ (recur (+ i 2))
        \" i
        (recur (inc i))))))

(defn- keyed-span
  "The string after the next keyword named like a secret."
  [^String s from]
  (let [at (.indexOf s ":" (int from))]
    (when-not (neg? at)
      (let [end    (run-end s (inc at) name-char?)
            nm     (str/lower-case (subs s at end))
            quoted (run-end s end #(Character/isWhitespace (char %)))
            close  (when (and (< quoted (.length s)) (= \" (.charAt s quoted))
                              (some #(str/includes? nm %) secret-names))
                     (closing-quote s (inc quoted)))]
        (if close
          [(inc quoted) close true]
          [at (max end (inc at)) false])))))

(defn- private-key-span [^String s from]
  (let [at (.indexOf s ^String key-begin (int from))]
    (when-not (neg? at)
      (let [begin (+ at (count key-begin))
            head  (.indexOf s "-----" (int begin))
            end   (.indexOf s ^String key-end (int begin))]
        (if (and (nat-int? head) (str/includes? (subs s begin head) "PRIVATE KEY"))
          [at (if (neg? end) (.length s) end) true]
          [at begin false])))))

(defn mask
  "S without what looks like a secret: known token shapes, private keys, and
   the string after a keyword such as :db/password."
  [s]
  (reduce replace-found s
          (into [private-key-span keyed-span] (map token-span) token-shapes)))

(m/=> mask [:=> [:cat :string] :string])
