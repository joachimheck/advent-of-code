(ns advent-04.core)

(require '[clojure.pprint :as pp])
(require '[clojure.repl :refer :all])
(require '[clojure.string :as str])
(require '[clojure.math :as math])
(require '[clojure.set :as set])
(require '[clojure.test :refer :all])

(def small-input "small-input.txt")
(def large-input "large-input.txt")
(def test-input "test-input.txt")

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
  (->> input
       (read-lines)
       (mapv vec)))

;; Part 1
;; What is the minimum number of instructions required to reprint
;; all the barcodes in the list?
(defn execute-instructions [instructions max-chars]
  (take max-chars (apply concat (repeat instructions))))

(defn barcode-matches? [barcode printed]
  (every? true? (map (fn [[c1 c2]] (or (= \? c1) (= c1 c2))) (map list barcode printed))))

(defn reprint-barcode [barcode limit]
  (let [colors (distinct (remove #{\?} barcode))]
    (if (empty? colors)
      (list [\r] (execute-instructions [\r] (count barcode)))
      (loop [n 0
             new-codes [[]]]
        (let [printed-barcodes (map #(list % (execute-instructions % (count barcode)))
                                    (remove #(empty? %) new-codes))
              match (first (filter #(barcode-matches? barcode (second %)) printed-barcodes))]
          (cond match
                match
                (= n limit)
                :limit-reached
                :else
                (let [color (nth barcode n)
                      ;; _ (println "color" color)
                      ]
                  (recur (inc n)
                         (if (not= color \?)
                           (map #(conj % color) new-codes)
                           (apply concat
                                  (map #(for [c colors]
                                          (conj % c))
                                       new-codes)))))))))))

(defn total-required-instructions [input]
  (let [damaged-codes (parse-input input)
        max-length (apply max (map count damaged-codes))]
    (->> damaged-codes
         (map #(reprint-barcode % max-length))
         (map first)
         (map count)
         (apply +))))

;; advent-04.core> (time (total-required-instructions small-input))
;; "Elapsed time: 1.2069 msecs"
;; 16
;; advent-04.core> (time (total-required-instructions large-input))
;; "Elapsed time: 82.1494 msecs"
;; 7754
