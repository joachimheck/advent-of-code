(ns advent-06.core)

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
  (let [[id-str others-str](str/split line #"-")
        id (parse-long id-str)
        others (map parse-long (map second (re-seq #"(\d+)" others-str)))]
    (map #(set [id %]) others)))

(defn parse-input [input]
  (let [connections (->> input
                         (read-lines)
                         (map parse-line)
                         (apply concat))]
    {:ids (set (sort (distinct (apply concat connections))))
     :connections connections}))

;; Part 1
;; Find the center node of the graph.
(defn find-center [input]
  (let [{ids :ids connections :connections} (parse-input input)]
    (loop [open-id-set [(first ids)]
           position-map {(first ids) [0 0]}
           found-ids #{}]
      ;; (println "loop open-id-set" open-id-set "found-ids" found-ids)
      (if (empty? open-id-set)
        found-ids
        (let [id (first open-id-set)
              nearbys (mapcat #(remove #{id} %) (filter #(some #{id} %) connections))
              ;;_ (println "id" id "nearbys" nearbys)
              ]
          (recur (remove found-ids (concat (rest open-id-set) nearbys))
                 position-map
                 (conj found-ids id)
                 ))))))

;; TODO: obviously find the relationships between the points
;; TODO: write a printer function?
