(ns advent-05.core)

(require '[clojure.pprint :as pp])
(require '[clojure.repl :refer :all])
(require '[clojure.string :as str])
(require '[clojure.math :as math])
(require '[clojure.set :as set])
(require '[clojure.test :refer :all])

(def small-input "small-input.txt")
(def large-input "large-input.txt")

(defn- read-lines [f]
  (with-open [rdr (clojure.java.io/reader f)]
    (doall(line-seq rdr))))

(def profile-times (atom {}))

(defmacro profile [name exp]
  `(let [start# (System/nanoTime)
         result# (doall ~exp)
         elapsed# (/ (double (- (System/nanoTime) start#)) 1000000.0)]
     (swap! profile-times update ~name #(+ (or % 0) elapsed#))
     result#))

(defn parse-input [input]
  (str/split
   (->> input
        (read-lines)
        (first))
   #" "))

;; Part 1
;; Find the sum of every number reachable in three button presses or fewer.
(defn f-number [label]
  (let [n (parse-long (second (re-find #"\[(\d)\]" label)))]
    (fn [displayed]
      (if (= 0 displayed)
        n
        (parse-long (str/join [(str displayed) (str n)]))))))

(defn f-mult [label]
  (let [n (parse-long (second (re-find #"\[\*(\d)\]" label)))]
    (fn [displayed]
      (* n displayed))))

(defn f-div [label]
  (let [n (parse-long (second (re-find #"\[\/(\d)\]" label)))]
    (fn [displayed]
      (quot displayed n))))

(defn f-replace [label]
  (let [[a b] (map parse-long (rest (re-find #"\[(\d)\-\>(\d)\]" label)))]
    (fn [displayed]
      (parse-long (str/replace (str displayed) (re-pattern (str a)) (str b))))))

(defn f-oct []
  (fn [displayed]
    (parse-long (format "%o" displayed))))

(defn f-bksp []
  (fn [displayed]
    (let [new-str (str/join (butlast (str displayed)))]
      (if (empty? new-str)
        0
        (parse-long new-str)))))

(defn generate-function [label]
  (cond (re-find #"bksp" label) [label (f-bksp)]
        (re-find #"oct" label) [label (f-oct)]
        (re-find #"\-\>" label) [label (f-replace label)]
        (re-find #"\/" label) [label (f-div label)]
        (re-find #"\*" label) [label (f-mult label)]
        :else [label (f-number label)]))

(defn permute [prefix vs depth]
  (if (= depth 0)
    (list prefix)
    (mapcat #(permute % vs (dec depth))
            (map #(conj prefix %) vs))))

(defn press-buttons [f-map buttons]
  (reduce (fn [acc b]
            (if b
              (apply (get f-map b) [acc])
              acc))
          0
          buttons))

(defn generate-numbers [input max-presses]
  (let [buttons (parse-input input)
        f-map (into {} (map generate-function buttons))
        sequences (apply concat
                         (for [i (range (inc max-presses))]
                           (permute [] buttons i)))
        numbers (for [s sequences]
                  (press-buttons f-map s))
        _ (println (distinct numbers))]
    (apply + (distinct numbers))))


;; advent-05.core> (time (generate-numbers small-input 3))
;; (0 9 99 81 4 11 999 891 49 143 819 729 40 89 121 8 36 2 119 5 13 1)
;; "Elapsed time: 1.7159 msecs"
;; 4268
;; advent-05.core> (time (generate-numbers large-input 3))
;; (0 9 3 4 99 93 54 81 11 39 33 1 18 27 49 43 24 36 999 993 594 891 143 939 933 31 558 837 135 549 543 324 5 486 66 819 813 8 729 121 89 119 113 13 399 393 234 351 47 339 333 198 297 41 19 6 189 183 108 162 22 98 279 273 2 243 499 493 16 294 441 61 439 433 14 258 387 53 249 144 216 30 369 363 12 44)
;; "Elapsed time: 3.7563 msecs"
;; 21505


;; Part 2
;; With a display limited to 4 digits, what's the sum of every number reachable with any number of button presses?
(defn generate-more-numbers [input limit]
  (let [buttons (parse-input input)
        f-map (into {} (map generate-function buttons))]
    (loop [answers #{}
           latest-numbers #{0}
           iteration 0]
      (cond (= iteration limit)
            [:iteration-limit (count answers) (apply + answers)]
            (empty? latest-numbers)
            (str "Result: " (apply + answers) " (" (count answers) ") values")
            :else
            (let [press-results (for [n latest-numbers
                                      f (vals f-map)]
                                  (apply f [n]))
                  reduced-results (set (distinct (remove #(>= % 10000) press-results)))
                  unique-results (set/difference reduced-results answers)]
              (recur (set/union answers unique-results)
                     unique-results
                     (inc iteration)))))))

;; advent-05.core> (time (generate-more-numbers small-input 100))
;; "Elapsed time: 57.097 msecs"
;; "Result: 35332647 (8040) values"
;; advent-05.core> (time (generate-more-numbers large-input 100))
;; "Elapsed time: 55.6347 msecs"
;; "Result: 39105514 (8467) values"
