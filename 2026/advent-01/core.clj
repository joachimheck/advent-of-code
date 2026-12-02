(ns advent-01.core)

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
       (map parse-long)))

;; Part 1
;; Find the three most common IDs and multiply them together.
(defn mult-most-frequent-ids [input]
  (->> (parse-input input)
       (frequencies)
       (sort-by second)
       (reverse)
       (take 3)
       (map first)
       (apply *)))

;; advent-01.core> (time (mult-most-frequent-ids small-input))
;; "Elapsed time: 0.8668 msecs"
;; 186276
;; advent-01.core> (time (mult-most-frequent-ids large-input))
;; "Elapsed time: 3.9155 msecs"
;; 165807936


;; Part 2
;; Find the three most common IDs and multiply them together.
(defn mult-least-frequent-ids [input]
  (->> (parse-input input)
       (frequencies)
       (sort-by second)
       (take 3)
       (map first)
       (apply *)))
