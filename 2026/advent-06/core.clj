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
(defn find-ids-with-n-connections [ids connections n]
  (map first
       (filter #(= (count (second %)) n)
               (for [id ids]
                 (list id (filter #(some #{id} %) connections))))))

(defn find-corners [ids connections]
  (find-ids-with-n-connections ids connections 2))

(defn find-sides [ids connections]
  (find-ids-with-n-connections ids connections 3))

(defn get-connecteds [id connections]
  (set (remove #{id} (apply concat (filter #(some #{id} %) connections)))))

(defn find-outside-edge [ids connections]
  (let [corners (find-corners ids connections)
        sides (find-sides ids connections)
        outsides (concat corners sides)]
    (loop [current-id (first corners)
           open-ids (remove #{current-id} outsides)
           outside-edge []
           n 0]
      (cond (>= n (* 4 41))
            [ :limit-exceeded n outside-edge]
            (empty? open-ids)
            (conj outside-edge current-id)
            :else
            (let [connecteds (filter (set open-ids) (get-connecteds current-id connections))
                  next (first connecteds)]
              (if (nil? next)
                [current-id connecteds next]
                (recur next
                       (remove #{next} open-ids)
                       (conj outside-edge current-id)
                       (inc n))))))))

(defn find-center [input]
  (let [{:keys [ids connections]} (parse-input input)]
    (loop [ids ids
           connections connections]
      (if (= 1 (count ids))
        ids
        (let [outside-edge (set (find-outside-edge ids connections))
              new-ids (remove outside-edge ids)
              new-connections (remove #(some outside-edge %) connections)]
          (recur new-ids new-connections))))))

;; advent-06.core> (time (find-center small-input))
;; "Elapsed time: 2.2972 msecs"
;; (6)
;; advent-06.core> (time (find-center large-input))
;; "Elapsed time: 15946.5217 msecs"
;; (1657)
