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

(defn get-subnode-type [subnode]
  (cond (:x subnode)
        :position
        (:dx subnode)
        :relative
        (:left subnode)
        :between))

(defn parse-input [input]
  (let [node-map
        (->> (read-lines input)
             (map parse-line))]
    (reduce (fn [m coll]
              (reduce (fn [m [k v]]
                        (if (get m k)
                          (let [node (get m k)
                                subnode-type (get-subnode-type v)]
                            (if (subnode-type node)
                              (assoc m k (assoc node subnode-type (conj (get-in m [k subnode-type]) v)))
                              (assoc m k (assoc node subnode-type [v]))))
                          (assoc m k {(get-subnode-type v) [v]})))
                      m
                      coll))
            {}
            node-map)))

;; Part 1
;; What are the coordinates of SHOVEL?
(defn solve-node [nodes node-name required]
  (let [node (get nodes node-name)
        _ (println "solving node" node-name node required)]
    (cond (:position node)
          node
          (some #{node-name} required)
          nil
          (:relative node)
          (let [origin (solve-node nodes (:origin (:relative node)) (conj required node-name))
                ;; _ (println "node" node-name "is" (:dx node) "," (:dy node) "from" (:origin node))
                ]
            (assoc node :position {:x (+ (:x origin) (:dx node)) :y (+ (:y origin) (:dy node))}))
          (:between node)
          (let [subnode (:between node)
                left (if (not= (:left subnode) node-name)
                       (solve-node nodes (:left subnode) (conj required node-name)))
                right (if (not= (:right subnode) node-name)
                        (solve-node nodes (:right subnode) (conj required node-name)))
                center (if (not= (:center subnode) node-name)
                         (solve-node nodes (:center subnode) (conj required node-name)))
                [x y] (cond (= node-name (:center subnode))
                            [(+ (:x left) (/ (- (:x right) (:x left)) 2))
                             (+ (:y left) (/ (- (:y right) (:y left)) 2))]
                            (= node-name (:left subnode))
                            [(- (:x center) (- (:x right) (:x center)))
                             (- (:y center) (- (:y right) (:y center)))]
                            (= node-name (:right subnode))
                            [(+ (:x center) (- (:x center) (:x left)))
                             (+ (:y center) (- (:y center) (:y left)))]
                            )
                ;; _ (println "node" node-name "is between" (:left subnode) left "and" (:right subnode) right "at" x y)
                ]
            (assoc node :position {:x x :y y})))))

;; TODO: I need to change solve-node to generate one more layer of the chain required
;; to solve the node, then once a chain is complete I can actually solve it.
(defn solve-node-2 [nodes node-name solved]
  (let [node (get nodes node-name)]
    (cond (:position node)
          {:node node :nodes nodes :solved (conj solved node-name)}
          (:relative node)
          (let [relatives (:relative node)
                relative-origins (set (map #(:origin %) relatives))
                solved-relatives (set/intersection relative-origins solved)
                ;; _ (println "relatives" relatives "relative-origins" relative-origins "solved-relatives" solved-relatives)
                ]
            (if (not (empty? solved-relatives))
              (let [relative (first relatives)
                    origin (get nodes (:origin relative))
                    position (first (:position origin))
                    new-node (assoc node :position [{:x (+ (:x position) (:dx relative)) :y (+ (:y position) (:dy relative))}])]
                {:node new-node :nodes (assoc nodes node-name new-node) :solved (conj solved node-name)}))
))))



(defn make-chains [nodes node-name visited]
  (let [node (get nodes node-name)]
    (cond (nil? node-name)
          nil
          (some #{node-name} visited)
          node-name
          (:position node)
          [node-name]
          :else
          (let [relatives (:relative node)
                betweens (:between node)
                new-visited (conj visited node-name)]
            (apply concat
                   (remove nil?
                           [(if relatives
                              (map (fn [relative] [:relative (:origin relative) (make-chains nodes (:origin relative) new-visited)])
                                   relatives))
                            (if betweens
                              (map (fn [between]
                                     [:between
                                      (if (:left between)
                                        [(:left between) (make-chains nodes (:left between) new-visited)])
                                      (if (:center between)
                                        [(:center between) (make-chains nodes (:center between) new-visited)])
                                      (if (:right between)
                                        [(:right between) (make-chains nodes (:right between) new-visited)])])
                                   betweens))]))))))


(defn find-shovel [input]
  (let [nodes (parse-input input)]
    (solve-node nodes "SHOVEL" #{})))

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
           unsolveable #{}
           defined-nodes defined-nodes
           nodes nodes
           n 0]
      ;; (println "loop" "undefined-nodes" undefined-nodes "defined nodes" defined-nodes)
      (cond (>= n 1000)
            {:end-condition :iteration-limit :defined-nodes defined-nodes :undefined-nodes undefined-nodes :unsolveable unsolveable}
            (or (empty? undefined-nodes))
            {:end-condition :success :defined-nodes defined-nodes :undefined-nodes undefined-nodes :unsolveable unsolveable}
            :else
            (let [node-name (first undefined-nodes)
                  node (get nodes node-name)]
              (cond (or (and (:origin node) (not (some #{(:origin node)} (map first nodes))))
                        (and (:left node) (not (some (set (remove nil? [(:left node) (:center node) (:right node)])) (map first nodes)))))
                    (recur (rest undefined-nodes)
                           (conj unsolveable node-name)
                           defined-nodes
                           nodes
                           n)
                    (some #{(:origin node)} defined-nodes)
                    (let [origin (get nodes (:origin node))]
                      (recur (rest undefined-nodes)
                             unsolveable
                             (conj defined-nodes node-name)
                             (assoc nodes node-name {:x (+ (:x origin) (:dx node)) :y (+ (:y origin) (:dy node))})
                             n))
                    (some (set (remove #{node-name} [(:left node) (:center node) (:right node)])) defined-nodes)
                    (if (every? #(some #{%} defined-nodes) (remove #{node-name} [(:left node) (:center node) (:right node)]))
                      (recur (rest undefined-nodes)
                             unsolveable
                             (concat defined-nodes (list node-name))
                             (let [left (if (not= (:left node) node-name) (get nodes (:left node)))
                                   right (if (not= (:right node) node-name) (get nodes (:right node)))
                                   center (if (not= (:center node) node-name) (get nodes (:center node)))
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
                             n)
                      (recur (concat (rest undefined-nodes) (list node-name))
                             unsolveable
                             defined-nodes
                             nodes
                             (inc n)))
                    :else
                    (recur (concat (rest undefined-nodes) (list node-name))
                           unsolveable
                           defined-nodes
                           nodes
                           (inc n))))))))
