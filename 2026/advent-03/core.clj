(ns advent-03.core)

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

(defn parse-grid [grid-input]
  (let [width (count (first grid-input))
        height (count grid-input)]
    {:width width
     :height height
     :grid (set
            (remove nil?
                    (let [grid-vectors (vec (map vec grid-input))]
                      (for [i (range width) j (range height)]
                        (if (= \# (get-in grid-vectors [i j]))
                          [i j])))))
     }))

(defn parse-input [input]
  (->> input
       (read-lines)
       (partition-by #(= % ""))
       (remove #{'("")})
       (map parse-grid)))

;; Part 1
;; How many squares does each map contain?
(defn find-squares [forest]
  (let [grid (:grid forest)
        squares (for [[ay ax :as a] grid
                      [by bx :as b] (remove #{a} grid)
                      :when (= 0 (- by ay))
                      :let [diffx (- bx ax)]
                      :when (and (some #{[(+ ay diffx) ax]} grid)
                                 (some #{[(+ ay diffx) bx]} grid))
                      ]
                  #{[ay ax] [(+ ay diffx) bx]})]
    (distinct (remove nil? squares))))

(defn count-squares [input]
  (let [parsed (parse-input input)]
    (for [i (range (count parsed))]
      {:forest i :squares (count (find-squares (nth parsed i)))})))

;; advent-03.core> (time (count-squares small-input))
;; "Elapsed time: 0.6715 msecs"
;; ({:forest 0, :squares 1}
;;  {:forest 1, :squares 1}
;;  {:forest 2, :squares 1}
;;  {:forest 3, :squares 1}
;;  {:forest 4, :squares 2}
;;  {:forest 5, :squares 2}
;;  {:forest 6, :squares 2}
;;  {:forest 7, :squares 2}
;;  {:forest 8, :squares 5}
;; {:forest 9, :squares 30})
;; advent-03.core> (time (count-squares large-input))
;; "Elapsed time: 6.6218 msecs"
;; ({:forest 0, :squares 318})


;; Part 2
;; 
