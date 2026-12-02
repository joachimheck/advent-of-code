(ns advent-02.core)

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
       first))

(def waypoints [\r \o \y \g \b \v])

;; Part 1
;; What distance would a robot travel while following the program?
(defn index-of-first [p coll]
  (first (keep-indexed (fn [idx c] (when (= p c) idx)) coll)))

(defn parse-program [program]
  (to-array program))

(defn follow-program [program]
  (loop [pos 0
         distance 0
         program program]
    (if (empty? program)
      distance
      (let [instruction (first program)
            looped-waypoints (concat (drop (inc pos) waypoints) waypoints)
            next-distance (inc (index-of-first instruction looped-waypoints))
            next-pos (index-of-first instruction waypoints)
            ;; _ (println "robot travels" next-distance " to " instruction)
            ]
        (recur next-pos (+ distance next-distance) (rest program))))))

(deftest test-follow-program
  (is (= 16 (follow-program (parse-program "obbvb"))))
  (is (= 11 (follow-program (parse-program "roygbv"))))
  (is (= 30 (follow-program (parse-program "vbgyor"))))
  (is (= 35 (follow-program (parse-program "vvvvvv")))))

;; advent-02.core> (time (follow-program (parse-input small-input)))
;; "Elapsed time: 0.5805 msecs"
;; 16
;; advent-02.core> (time (follow-program (parse-input large-input)))
;; "Elapsed time: 7.0136 msecs"
;; 3840



;; Part 2
;; Reorder the program as the robot moves so it moves as far as possible.
(defn find-distances [pos letters]
  (let [looped-waypoints (concat (drop (inc pos) waypoints) waypoints)]
    (for [l (distinct letters)]
      [l (inc (index-of-first l looped-waypoints))])))

(defn find-longest-instruction [pos letters]
  (->> (find-distances pos letters)
       (sort-by second)
       (reverse)
       (first)))

(defn remove-item [i coll]
  (concat
   (take-while #(not= % i) coll)
   (rest (drop-while #(not= % i) coll))))

(defn rearrange-program [program]
  (loop [pos 0
         program program
         distance 0]
    (if (empty? program)
      distance
      (let [[instruction next-distance] (find-longest-instruction pos program)]
        (recur (index-of-first instruction waypoints)
               (remove-item instruction program)
               (+ distance next-distance))))))

(deftest test-rearrange-program
  (is (= 32 (rearrange-program (parse-program "rybryb"))))
  (is (= 33 (rearrange-program (parse-program "vrvbvg"))))
  (is (= 55 (rearrange-program (parse-program "groovyyoyo"))))
  (is (= 103 (rearrange-program (parse-program "roygbvroygbvroygbv")))))

;; advent-02.core> (time (rearrange-program (parse-input small-input)))
;; "Elapsed time: 12.7287 msecs"
;; 25
;; advent-02.core> (time (rearrange-program (parse-input large-input)))
;; "Elapsed time: 137.1811 msecs"
;; 6493
