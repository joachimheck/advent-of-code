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
    :>> (fn [[_ name x y]] [[name {:x (parse-long x) :y (parse-long y)}]])
    #"([A-Z]+) is ([\+\-\d]+),([\+\-\d]+) from ([A-Z]+)"
    :>> (fn [[_ name dx dy origin]] [[name {:dx (parse-long dx) :dy (parse-long dy) :origin origin}]
                                     [origin {:dx (- (parse-long dx)) :dy (- (parse-long dy)) :origin name}]])
    #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"
    :>> (fn [[_ name left right]] [[name {:left left :center name :right right}]
                                   [left {:left left :center name :right right}]
                                   [right {:left left :center name :right right}]])))

(defn parse-input [input]
  (let [[m1 m2]
        (->> (read-lines input)
             (map parse-line)
             (reduce (fn [[m1 m2] coll]
                       (let [[k v] (first coll)]
                         [(into m1 (list (first coll)))
                          (into m2 (rest coll))]))
                     [{} {}]))]
    (reduce (fn [m [k v]]
              (if (not (get m k))
                (assoc m k v)
                m))
            m1
            m2)))


;; Part 1
;; What are the coordinates of SHOVEL?
(defn solve-node [nodes solved node-name]
  (println "solving node" node-name)
  (if-let [node (get solved node-name)]
    node
    (let [node (get nodes node-name)
          ;; _ (println "solving node" node-name node)
          ]
      (cond (:x node)
            node
            (:dx node)
            (let [origin (solve-node nodes solved (:origin node))
                  ;; _ (println "node" node-name "is" (:dx node) "," (:dy node) "from" (:origin node))
                  ]
              {:x (+ (:x origin) (:dx node)) :y (+ (:y origin) (:dy node))})
            (:left node)
            (let [left (if (not= (:left node) node-name)
                         (solve-node nodes solved (:left node)))
                  solved (if (not= (:left node) node-name)
                           (assoc solved (:left node) left))
                  right (if (not= (:right node) node-name)
                          (solve-node nodes solved (:right node)))
                  solved (if (not= (:right node) node-name)
                           (assoc solved (:right node) right))
                  center (if (not= (:center node) node-name)
                           (solve-node nodes solved (:center node)))
                  solved (if (not= (:center node) node-name)
                           (assoc solved (:center node) center))
                  [x y] (cond (= node-name (:center node))
                              [(+ (:x left) (/ (- (:x right) (:x left)) 2))
                               (+ (:y left) (/ (- (:y right) (:y left)) 2))]
                              (= node-name (:left node))
                              [(- (:x center) (- (:x right) (:x center)))
                               (- (:y center) (- (:y right) (:y center)))]
                              (= node-name (:right node))
                              [(+ (:x center) (- (:x center) (:x left)))
                               (+ (:y center) (- (:y center) (:y left)))]
                              )
                  ;; _ (println "node" node-name "is between" (:left node) left "and" (:right node) right "at" x y)
                  ]
              {:x x :y y})))))

(defn find-shovel [input]
  (let [nodes (parse-input input)]
    (solve-node nodes {} "SHOVEL")))

;; (time (find-shovel small-input))
;; "Elapsed time: 0.5595 msecs"
;; {:x 10185, :y 13797}
;; advent-07.core> (time (find-shovel large-input))
;; "Elapsed time: 5.3296 msecs"
;; {:x 10475, :y 11012}


;; Part 2
;; What are the coordinates of "X"?
(defn find-x [input]
  (let [nodes (parse-input input)]
    (solve-node nodes {} "X")))

(defn reduce-nodes [input]
  (let [nodes (->> (read-lines input)
                   (map parse-line)
                   (map first)
                   (into {}))
        defined-nodes (map first (filter #(:x (second %)) nodes))
        undefined-nodes (remove (set defined-nodes) (keys nodes))]
    (loop [undefined-nodes undefined-nodes
           unsolveable {}
           defined-nodes defined-nodes
           nodes nodes
           n 0]
      (println "loop" "undefined-nodes" undefined-nodes "defined nodes" defined-nodes)
      (if (>= n 50)
        {:iteration-limit defined-nodes}
        (if (empty? undefined-nodes)
          {:defined defined-nodes :unsolveable unsolveable}
          (let [node-name (first undefined-nodes)
                node (get nodes node-name)
                _ (println "reducing node" node-name node)]
            (cond (:origin node)
                  (if-let [origin (if (some #{(:origin node)} defined-nodes)
                                    (get nodes (:origin node)))]
                    (recur (rest undefined-nodes)
                           unsolveable
                           (conj defined-nodes node-name)
                           (assoc nodes node-name {:x (+ (:x origin) (:dx node)) :y (+ (:y origin) (:dy node))})
                           (inc n))
                    (recur (concat (rest undefined-nodes) (list node-name))
                           unsolveable
                           defined-nodes
                           nodes
                           (inc n)))
                  (:left node)
                  (if (every? #(some #{%} (map first defined-nodes)) (remove #{node-name} [(:left node) (:center node) (:right node)]))
                    (recur (rest undefined-nodes)
                           unsolveable
                           (concat defined-nodes (list node-name))
                           (let [left (if (not= (:left node) node-name) (get defined-nodes (:left node)))
                                 right (if (not= (:right node) node-name) (get defined-nodes (:right node)))
                                 center (if (not= (:center node) node-name) (get defined-nodes (:center node)))
                                 [x y] (cond (= node-name (:center node))
                                             [(+ (:x left) (/ (- (:x right) (:x left)) 2))
                                              (+ (:y left) (/ (- (:y right) (:y left)) 2))]
                                             (= node-name (:left node))
                                             [(- (:x center) (- (:x right) (:x center)))
                                              (- (:y center) (- (:y right) (:y center)))]
                                             (= node-name (:right node))
                                             [(+ (:x center) (- (:x center) (:x left)))
                                              (+ (:y center) (- (:y center) (:y left)))]
                                             )]
                             (assoc nodes node-name {:x x :y y}))
                           (inc n))
                    (recur (concat (rest undefined-nodes) (list node-name))
                           unsolveable
                           defined-nodes
                           nodes
                           (inc n)))
                  :else
                  {:unknown-node node :defined-nodes defined-nodes})))))))
