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

(defn parse-lines [lines]
  (let [connections (->> lines
                         (map parse-line)
                         (apply concat))]
    {:ids (set (sort (distinct (apply concat connections))))
     :connections connections}))

(defn parse-input [input]
  (parse-lines (read-lines input)))
  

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

(defn find-rings [ids connections]
  (loop [ids ids
         connections connections
         rings []
         n 0]
    (if (>= n 6)
      [:iteration-limit rings]
      (if (= 1 (count ids))
        {:center (first ids) :rings rings}
        (let [outside-edge (find-outside-edge ids connections)
              outside-edge-set (set outside-edge)
              new-ids (remove outside-edge-set ids)
              new-connections (remove #(some outside-edge-set %) connections)]
          (recur new-ids new-connections (conj rings outside-edge) (inc n)))))))

(defn find-center [input]
  (let [{:keys [ids connections]} (parse-input input)]
    (:center (find-rings ids connections))))

;; advent-06.core> (time (find-center small-input))
;; "Elapsed time: 2.2972 msecs"
;; (6)
;; advent-06.core> (time (find-center large-input))
;; "Elapsed time: 15946.5217 msecs"
;; (1657)


;; Part 2
;; With the square oriented correctly, what are the coordinates of node 2026?

;; 0102030405
;; 0607080910
;; 1112131415
;; 1617181920
;; 2122232425
(def test-input [
                 "1-2,6"
                 "2-3,7"
                 "3-4,8"
                 "4-5,9"
                 "5-10"
                 "6-7,11"
                 "7-8,12"
                 "8-9,13"
                 "9-10,14"
                 "10-15"
                 "11-12,16"
                 "12-13,17"
                 "13-14,18"
                 "14-15,19"
                 "15-20"
                 "16-17,21"
                 "17-18,22"
                 "18-19,23"
                 "19-20,24"
                 "20-25"
                 "21-22"
                 "22-23"
                 "23-24"
                 "24-25"])

(defn print-grid [grid]
  (let [points (keys grid)
        maxx (apply max (map first points))
        maxy (apply max (map second points))
        ids (vals grid)
        maxid (apply max ids)
        digits (count (format "%d" maxid))]
    (for [j (range (inc maxy))]
      (println (str/join
                (for [i (range (inc maxx))]
                  (format (str "%" digits "d ") (get grid [i j]))))))))

(defn place-ring [grid center ring]
  (println "place-ring" ring)
  (let [ring-size (/ (count ring) 4)
        directions (concat (repeat ring-size [1 0]) (repeat ring-size [0 1]) (repeat ring-size [-1 0]) (repeat ring-size [0 -1]))
        [cx cy] (first (first (filter #(= center (second %)) grid)))
        _ (println "[cx cy]" [cx cy])]
    (loop [p [(- cx (/ ring-size 2)) (- cy (/ ring-size 2))]
           directions directions
           ring ring
           grid grid
           n 0]
      (if (>= n 100)
        [:iteration-limit ring]
        (if (empty? ring)
          grid
          (recur [(+ (first p) (first (first directions))) (+ (second p) (second (first directions)))]
                 (rest directions)
                 (rest ring)
                 (assoc grid p (first ring))
                 (inc n)))))))

(defn place-rings [center rings [cx cy :as center-pos]]
  (reduce (fn [grid ring]
            (place-ring grid center ring))
          {center-pos center}
          (sort-by count rings)))
  

                  
