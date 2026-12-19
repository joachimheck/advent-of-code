(ns advent-07.core)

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

(defn parse-line [line]
  (condp re-matches line
    #"([A-Z]+) is at (\d+),(\d+)"
    :>> (fn [[_ name x y]] [name {:x (parse-long x) :y (parse-long y)}])
    #"([A-Z]+) is ([\+\-\d]+),([\+\-\d]+) from ([A-Z]+)"
    :>> (fn [[_ name dx dy origin]] [name {:dx (parse-long dx) :dy (parse-long dy) :origin origin}])
    #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"
    :>> (fn [[_ name left right]] [name {:left left :right right}])))

(defn parse-input [input]
  (->> (read-lines input)
       (map parse-line)
       (into {})))


;; Part 1
;; What are the coordinates of SHOVEL?
(defn solve-node [nodes node-name]
  
  (let [node (get nodes node-name)]
    (cond (:x node)
          node
          (:dx node)
          (let [origin (solve-node nodes (:origin node))
                ;; _ (println "node" node-name "is" (:dx node) "," (:dy node) "from" (:origin node))
                ]
            {:x (+ (:x origin) (:dx node)) :y (+ (:y origin) (:dy node))})
          (:left node)
          (let [left (solve-node nodes (:left node))
                right (solve-node nodes (:right node))
                x (+ (:x left) (/ (- (:x right) (:x left)) 2))
                y (+ (:y left) (/ (- (:y right) (:y left)) 2))
                ;; _ (println "node" node-name "is between" (:left node) left "and" (:right node) right "at" x y)
                ]
            {:x x :y y}))))

(defn find-shovel [input]
  (let [nodes (parse-input input)]
    (solve-node nodes "SHOVEL")))

;; (time (find-shovel small-input))
;; "Elapsed time: 0.5595 msecs"
;; {:x 10185, :y 13797}
;; advent-07.core> (time (find-shovel large-input))
;; "Elapsed time: 5.3296 msecs"
;; {:x 10475, :y 11012}


;; Part 2
;; What are the coordinates of "X"?
