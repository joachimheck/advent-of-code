(ns advent-07.core)

(require '[clojure.pprint :as pp])
(require '[clojure.repl :refer :all])
(require '[clojure.string :as str])
(require '[clojure.math :as math])
(require '[clojure.set :as set])
(require '[clojure.test :refer :all])
(require '[clojure.core.matrix :as m])
(require '[clojure.core.matrix.linear :as lin])

(def small-input "small-input.txt")
(def large-input "large-input.txt")
(def test-input-1 "test-input-1.txt")
(def test-input-2 "test-input-2.txt")

(m/set-current-implementation :vectorz)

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

(defn parse-line-double [line]
  (condp re-matches line
    #"([A-Z]+) is at (\d+),(\d+)"
    :>> (fn [[_ name x y]] [[name {:x (* 2 (parse-long x)) :y (* 2 (parse-long y))}]])
    #"([A-Z]+) is ([\+\-\d]+),([\+\-\d]+) from ([A-Z]+)"
    :>> (fn [[_ name dx dy origin]] [[name {:dx (* 2 (parse-long dx)) :dy (* 2 (parse-long dy)) :origin origin}]
                                     [origin {:dx (- (* 2 (parse-long dx))) :dy (- (* 2 (parse-long dy))) :origin name}]])
    #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"
    :>> (fn [[_ name left right]] [[name {:left left :center name :right right}]
                                   [left {:left left :center name :right right}]
                                   [right {:left left :center name :right right}]])))

(defn get-subnode-type [subnode]
  (cond (:x subnode)
        :position
        (:dx subnode)
        :relatives
        (:left subnode)
        :betweens))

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
                          (assoc m k {:name k (get-subnode-type v) [v]})))
                      m
                      coll))
            {}
            node-map)))

(defn parse-input-double [input]
  (let [node-map
        (->> (read-lines input)
             (map parse-line-double))]
    (reduce (fn [m coll]
              (reduce (fn [m [k v]]
                        (if (get m k)
                          (let [node (get m k)
                                subnode-type (get-subnode-type v)]
                            (if (subnode-type node)
                              (assoc m k (assoc node subnode-type (conj (get-in m [k subnode-type]) v)))
                              (assoc m k (assoc node subnode-type [v]))))
                          (assoc m k {:name k (get-subnode-type v) [v]})))
                      m
                      coll))
            {}
            node-map)))

;; Part 1
;; What are the coordinates of SHOVEL?
;; (defn solve-node [nodes node-name required]
;;   (let [node (get nodes node-name)
;;         _ (println "solving node" node-name node required)]
;;     (cond (:position node)
;;           node
;;           (some #{node-name} required)
;;           nil
;;           (:relatives node)
;;           (let [origin (solve-node nodes (:origin (:relatives node)) (conj required node-name))
;;                 ;; _ (println "node" node-name "is" (:dx node) "," (:dy node) "from" (:origin node))
;;                 ]
;;             (assoc node :position {:x (+ (:x origin) (:dx node)) :y (+ (:y origin) (:dy node))}))
;;           (:betweens node)
;;           (let [subnode (:betweens node)
;;                 left (if (not= (:left subnode) node-name)
;;                        (solve-node nodes (:left subnode) (conj required node-name)))
;;                 right (if (not= (:right subnode) node-name)
;;                         (solve-node nodes (:right subnode) (conj required node-name)))
;;                 center (if (not= (:center subnode) node-name)
;;                          (solve-node nodes (:center subnode) (conj required node-name)))
;;                 [x y] (cond (= node-name (:center subnode))
;;                             [(+ (:x left) (/ (- (:x right) (:x left)) 2))
;;                              (+ (:y left) (/ (- (:y right) (:y left)) 2))]
;;                             (= node-name (:left subnode))
;;                             [(- (:x center) (- (:x right) (:x center)))
;;                              (- (:y center) (- (:y right) (:y center)))]
;;                             (= node-name (:right subnode))
;;                             [(+ (:x center) (- (:x center) (:x left)))
;;                              (+ (:y center) (- (:y center) (:y left)))]
;;                             )
;;                 ;; _ (println "node" node-name "is between" (:left subnode) left "and" (:right subnode) right "at" x y)
;;                 ]
;;             (assoc node :position {:x x :y y})))))

;; TODO: I need to change solve-node to generate one more layer of the chain required
;; to solve the node, then once a chain is complete I can actually solve it.
(defn get-referenced-nodes [node]
  (remove #{(:name node)}
          (concat
           (map :origin (:relatives node))
           (mapcat #(vector (:left %) (:center %) (:right %)) (:betweens node)))))

(defn get-position [node]
  (first (:position node)))

(defn find-relative-position [relative nodes]
  (let [origin (get nodes (:origin relative))]
    (if-let [position (get-position origin)]
      {:x (+ (:x position) (:dx relative))
       :y (+ (:y position) (:dy relative))})))

(defn find-between-position [nodes between node-name]
  ;; (println "find-between-position" between node-name)
  (let [left-pos (get-position (get nodes (:left between)))
        center-pos (get-position (get nodes (:center between)))
        right-pos (get-position (get nodes (:right between)))
        [x y] (cond (and (= node-name (:center between)) left-pos right-pos)
                    [(+ (:x left-pos) (/ (- (:x right-pos) (:x left-pos)) 2))
                     (+ (:y left-pos) (/ (- (:y right-pos) (:y left-pos)) 2))]
                    (and (= node-name (:left between)) center-pos right-pos)
                    [(- (:x center-pos) (- (:x right-pos) (:x center-pos)))
                     (- (:y center-pos) (- (:y right-pos) (:y center-pos)))]
                    (and (= node-name (:right between)) left-pos center-pos)
                    [(+ (:x center-pos) (- (:x center-pos) (:x left-pos)))
                     (+ (:y center-pos) (- (:y center-pos) (:y left-pos)))]
                    )
        ;; _ (println "find-between-position result" left-pos center-pos right-pos [x y])
        ]
    (if (and x y)
      {:x x :y y})))

(defn solve-node [nodes node-name]
  ;; (println "solve-node" node-name)
  (let [node (get nodes node-name)]
    (if (:position node)
      {:solved node}
      (let [;; _ (println "solve-node relative-position" (map #(find-relative-position % nodes) (:relatives node))
            ;;            (first (filter :x (map #(find-relative-position % nodes) (:relatives node)))))
            relative-position (first (filter :x (map #(find-relative-position % nodes) (:relatives node))))]
        (if relative-position
          {:solved (assoc node :position (list relative-position))}
          (let [relative-names (map :origin (:relatives node))
                between-position (first (filter :x (map #(find-between-position nodes % node-name) (:betweens node))))
                ;; _ (println "solving between-position" between-position)
                ]
            (if between-position
              {:solved (assoc node :position (list between-position))}
              {:required (get-referenced-nodes node)})))))))

(defn compute-reference-sets [node]
  (into {}
        (concat
         (map #(vector #{(:origin %)} %) (:relatives node))
         (map (fn [between]
                (vector (set (remove (fn [n]
                                       (= (:name node) n))
                                     (map second between)))
                        between))
              (:betweens node)))))  

(defn solve-nodes-2 [nodes node-name solved iteration-limit]
  (let [node (get nodes node-name)
        initial-node-requirements (get-referenced-nodes node)
        reference-sets (compute-reference-sets node)
        ;; _ (println "node" node "reference-sets" reference-sets)
        ]
    (loop [to-solve [node-name] ; (conj initial-node-requirements node-name)
           nodes nodes
           solved #{}
           n 0]
      ;; (println "loop to-solve" to-solve "solved" solved "keys" (keys reference-sets))
      (cond (> n iteration-limit)
            {:end-condition :iteration-limit :solved (count solved)}
            (some #{node-name} solved)
            {:end-condition :success :node (get nodes node-name)}
            :else 
            (let [current-node-name (if (first (filter #(= (set/intersection solved %) %) (keys reference-sets)))
                                      node-name
                                      (first to-solve))
                  solved-node (solve-node nodes current-node-name)
                  ;; _ (println "solving" current-node-name "solved-node" solved-node)
                  ]
              (if (:solved solved-node)
                (recur (rest to-solve)
                       (assoc nodes current-node-name (:solved solved-node))
                       (conj solved current-node-name)
                       n)
                (recur (remove solved (concat (rest to-solve) (remove (set to-solve) (:required solved-node)) (list (first to-solve))))
                       nodes
                       solved
                       (inc n))))))))

(defn make-chains [nodes node-name visited]
  (let [node (get nodes node-name)]
    (cond (nil? node-name)
          nil
          (some #{node-name} visited)
          node-name
          (:position node)
          [node-name]
          :else
          (let [relatives (:relatives node)
                betweens (:betweens node)
                new-visited (conj visited node-name)]
            (apply concat
                   (remove nil?
                           [(if relatives
                              (map (fn [relative] [:relatives (:origin relative) (make-chains nodes (:origin relative) new-visited)])
                                   relatives))
                            (if betweens
                              (map (fn [between]
                                     [:betweens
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

(defn is-solved? [node]
  (:x (first (:position node))))

(defn get-all-solved [reference-map solved]
  ;; (println "get-all-solved" 
  ;;          "every solved?" (map (fn [[k v]]
  ;;                                 [k (every? #(some #{%} solved) k)])
  ;;                               reference-map)
  ;;          "results" (filter (fn [[k v]] (every? #(some #{%} solved) k)) reference-map))

  (let [all-solved (map first (filter (fn [[k v]] (every? #(some #{%} solved) k)) reference-map))
        ;; _ (println "all-solved" all-solved)
        ]
    all-solved))

(defn pick-current-node [to-solve reference-map solved]
  ;; (println "p-c-n to-solve" to-solve "ref" (first (get-all-solved reference-map solved))
  ;;          "from map" (get reference-map (first (get-all-solved reference-map solved))))
  (if (empty? to-solve)
    (get reference-map (first (get-all-solved reference-map solved)))
    (first to-solve)))

(defn try-to-solve [nodes node-name solved]
  (let [node (get nodes node-name)
        solution (if (is-solved? node)
                   node
                   (let [reference-sets (compute-reference-sets node)
                         solved-set (first (filter (fn [[refs node]]
                                                     (= (set/intersection refs solved) refs))
                                                   reference-sets))]
                     (if solved-set
                       (if-let [relative-position (first (filter :x (map #(find-relative-position % nodes) (:relatives node))))]
                         (assoc node :position [relative-position])
                         (if-let [between-position (first (filter :x (map #(find-between-position nodes % node-name) (:betweens node))))]
                           (assoc node :position [between-position]))))))]
    ;; (println "try-to-solve " node-name "solution" solution)
    solution))

(defn solve-nodes-3 [nodes node-name iteration-limit]
  (let [result
        (loop [to-solve [node-name]
               reference-map (into {} (map #(vector % node-name) (keys (compute-reference-sets (get nodes node-name)))))
               nodes nodes
               solved #{}
               unsolved #{}
               n 0]
          (let [to-solve (if (empty? to-solve)
                           (remove solved (distinct (map #(get reference-map %) (get-all-solved reference-map solved))))
                           to-solve)
                current-node (pick-current-node to-solve reference-map solved)
                _ (if (nil? current-node)
                    (println "no current node to-solve" to-solve "solved" solved "reference-map" reference-map))
                ;; reference-map (apply dissoc reference-map (get-all-solved reference-map solved))
                ;; _ (println "all-solved" (get-all-solved reference-map solved))
                node (get nodes current-node)
                solved-node (try-to-solve nodes current-node solved)
                nodes (if solved-node
                        (assoc nodes current-node solved-node)
                        nodes)

                orm reference-map
                reference-map (reduce (fn [acc [k v]]
                                        (if (some #{v} solved)
                                          (dissoc acc k)
                                          acc))
                                      reference-map
                                      reference-map)

                ;; _ (println "loop current-node" current-node "solved?" (boolean solved-node)
                ;;            "solved" solved "unsolved" unsolved "reference-map" reference-map
                ;;            (is-solved? (get nodes node-name)) "to-solve" to-solve "orm count" (count orm) "map count" (count reference-map))
                ]
            (cond (is-solved? (get nodes node-name))
                  {:end-condition :success :iterations n :node (get nodes node-name) :nodes nodes}
                  (>= n iteration-limit)
                  {:end-condition :iteration-limit :solved (count solved)
                   :to-solve [(count (distinct to-solve)) (count to-solve)] :unsolved (count unsolved)
                   :ref-map-count (count reference-map)}
                  (nil? current-node)
                  {:end-condition :no-current-node :iterations n :ref-map-size (count reference-map)}
                  (empty? to-solve)
                  (recur unsolved
                         reference-map
                         nodes
                         solved
                         unsolved
                         (inc n))
                  ;; {:end-condition :empty-to-solve :iterations n
                  ;;  :unsolved-but-solved (remove nil? (map #(try-to-solve nodes % solved) unsolved))}
                  solved-node
                  (recur (remove #{current-node} to-solve)
                         reference-map
                         (assoc nodes current-node solved-node)
                         (conj solved current-node)
                         (disj unsolved current-node)
                         (inc n))
                  :else
                  (recur (concat (remove (set/union solved unsolved) (get-referenced-nodes node)) (rest to-solve))
                         (into reference-map (map #(vector % current-node) (keys (compute-reference-sets node))))
                         nodes
                         solved
                         (conj unsolved current-node)
                         (inc n)))))]
    result))


(defn build-tree [nodes visited node-name]
  (let [node (get nodes node-name)
        new-visited (conj visited node-name)]
    (if (get-position node)
      (list node-name)
      (let [relatives (:relatives node)
            betweens (:betweens node)]
        (concat
         (list node-name)
         ;; (list new-visited)
         (map #(build-tree nodes new-visited %) (remove new-visited (map :origin relatives)))
         (map (fn [{:keys [left center right]}]
                (map #(build-tree nodes new-visited %) (remove new-visited [left center right])))
              betweens))))))
               
(defn build-tree-2 [nodes node-name iteration-limit]
  (loop [open-nodes [node-name]
         visited #{}
         n 0]
    ;; (println "loop open-nodes" open-nodes)
    ;; (if (some #{"FFR"} open-nodes) (println "FFR!"))
    (cond (empty? open-nodes)
          {:result :success :visited visited}
          (> n iteration-limit)
          {:result :iteration-limit :open-nodes open-nodes :visited visited}
          :else
          (let [current (first open-nodes)
                node (get nodes current)
                new-visited (conj visited current)
                ;; _ (println "subnodes of" current
                ;;            (distinct (remove new-visited
                ;;                        (concat (rest open-nodes)
                ;;                                (map :origin (:relatives node))
                ;;                                (apply concat (map (fn [{:keys [left center right]}]
                ;;                                                     [left center right])
                ;;                                                   (:betweens node)))))))
                ]
            ;; (if (get-position node)
            ;;   (recur (rest open-nodes)
            ;;          new-visited
            ;;          (inc n))
              (recur (distinct (remove new-visited
                                       (concat (rest open-nodes)
                                               (map :origin (:relatives node))
                                               (apply concat (map (fn [{:keys [left center right]}]
                                                                    [left center right])
                                                                  (:betweens node))))))
                     new-visited
                     (inc n))
;; )
))))

(defn solve-with-tree [nodes node-name iteration-limit]
  (let [{result :result node-names :visited} (build-tree-2 nodes node-name iteration-limit)
        _ (println "Result" result "built tree of size" (count node-names))]
    (if (= result :success)
      (loop [to-solve node-names
             solved #{}
             nodes nodes
             n 0]
        ;; (println "loop to-solve" to-solve "solved" solved)
        (if (= 0 (mod n 100))
          (println "To-solve" (count to-solve) (count solved)))
        (cond (> n iteration-limit)
              {:result :iteration-limit-reached :iteration n :solved solved :to-solve to-solve :nodes nodes}
              (empty? to-solve)
              {:result :success :solution (get nodes node-name) :iteration n :solved solved :to-solve to-solve :nodes nodes}
              :else
              (let [new-solved (remove nil? (map #(try-to-solve nodes % solved) to-solve))
                    new-solved-names (set (map :name new-solved))
                    ;; _ (println "new solutions" new-solved-names)
                    ]
                (if (empty? new-solved)
                  {:result :no-solutions :iteration n :solved solved :to-solve to-solve :nodes nodes}
                  (recur
                   (remove new-solved-names to-solve)
                   (set/union solved new-solved-names)
                   (reduce (fn [acc n] (assoc acc (:name n) n))
                           nodes
                           new-solved)
                   (inc n)))))))))

(defn solve-input-with-tree [input node-name iteration-limit]
  (let [nodes (parse-input input)]
    (solve-with-tree nodes node-name iteration-limit)))

(defn trace-node [nodes node-name visited depth]
  (if (> depth 100)
    {:depth-limit depth :valid false}
    (let [node (get nodes node-name)]
      (if (some #{node-name} visited)
        {:node-name node-name :valid false :type :visited}
        (if (get-position node)
          {:node-name node-name :valid true :type :leaf-node}
          (let [origins (map :origin (:relatives node))
                relative-nodes (map #(trace-node nodes % (conj visited node-name) (inc depth)) origins)
                relative-valid? (some :valid relative-nodes)
                between-pairs (map (fn [{:keys [left center right]}]
                                     (remove #{node-name} [left center right]))
                                   (:betweens node))
                between-node-pairs (map #(list (trace-node nodes (first %) (conj visited node-name (second %)) (inc depth))
                                               (trace-node nodes (second %) (conj visited node-name (first %)) (inc depth)))
                                        between-pairs)
                between-valid? (some (fn [[a b]] (and (:valid a) (:valid b))) between-node-pairs)]
            {:node-name node-name
             :valid (or relative-valid? between-valid?)
             :relative-nodes relative-nodes
             :between-node-pairs between-node-pairs}))))))

(defn get-sub-nodes [node]
  (concat
   (:relatives node)
   (:betweens node)))

(defn trace-node-2 [nodes node-name unsolved depth]
  (println "trace-node-2" node-name unsolved)
  (let [node (get nodes node-name)]
    (cond (<= depth 0)
          {:status :invalid :result :max-depth-exceeded}
          (some #{node-name} unsolved)
          {:status :valid :result :unsolved}
          (:position node)
          {:status :valid :result (list [node-name (first (:position node))])}
          :else
          (let [node-name (:name node)
                new-unsolved (conj unsolved node-name)]
            (let [[rel-node rel-result] (first (filter #(= :valid (:status (second %)))
                                                       (map #(list % (trace-node-2 nodes (:origin %) new-unsolved (dec depth)))
                                                            (remove #(some #{(:origin %)} unsolved) (:relatives node)))))]
              (if rel-result
                {:status :valid :result (list node-name rel-node rel-result)}

                (let [between-nodes (map (fn [{:keys [left center right] :as between}]
                                           [(remove #{node-name} [left center right]) between])
                                         (:betweens node))
                      _ (println "solving" node-name "betweens" between-nodes)
                      result-pairs (doall (map (fn [[[n1 n2] between]]
                                           [(list n1 (trace-node-2 nodes n1 new-unsolved (dec depth)))
                                            (list n2 (trace-node-2 nodes n2 new-unsolved (dec depth)))
                                            between])
                                         between-nodes))
                      ;; result-pairs (map (fn [{:keys [left center right]}]
                      ;;               (map #(list % (trace-node-2 nodes % new-unsolved (dec depth)))
                      ;;                    (remove #{node-name} [left center right])))
                      ;;             (:betweens node))
                      _ (println "result-pairs" result-pairs)
                      valids (first (filter (fn [[res1 res2 between]]
                                                  (println "res1" res1 "res2" res2 (:status (second res1)) (:status (second res2)))
                                                  (and (= :valid (:status (second res1)))
                                                       (= :valid (:status (second res2)))))
                                                result-pairs))
                      _ (println "valids" valids)
                      [[btw1-node btw1-result] [btw2-node btw2-result] between] valids
                      _ (println "[btw1-node btw1-result] [btw2-node btw2-result]" [btw1-node btw1-result] [btw2-node btw2-result])
                      ]
                  {:status :valid :result (list node-name between [btw1-node btw1-result] [btw2-node btw2-result])})))))))



;; Looked up a hint and was informed that I should be solving linear equations.

(defn generate-equations [nodes node-numbers coordinate]
  (let [base-array (vec (repeat (count nodes) 0))
        arrays (remove empty?
                       (apply concat
                              (for [[node-name node] nodes
                                    :let [node-number (get node-numbers node-name)
                                          node-eqs (concat (if-let [position (:position node)]
                                                             (list [(assoc base-array node-number 1)
                                                                    (coordinate (first position))])
                                                             '())
                                                           (if-let [relatives (:relatives node)]
                                                             (for [{:keys [origin dx dy] :as r} relatives
                                                                   :let [origin-number (get node-numbers origin)
                                                                         _ (if nil? origin-number
                                                                               (throw (ex-info (str "missing node " origin) {:node origin})))
                                                                         _ (if (not (number? origin-number))
                                                                             (throw (ex-info (str "missing node " origin) {:node origin})))]]
                                                               [(assoc (assoc base-array origin-number -1)
                                                                       node-number 1)
                                                                (if (= coordinate :x) dx dy)])
                                                             '())
                                                           (if-let [betweens (:betweens node)]
                                                             (for [{:keys [left center right] :as between} betweens]
                                                               [(assoc (assoc (assoc base-array (get node-numbers center) 2)
                                                                              (get node-numbers left) -1)
                                                                       (get node-numbers right) -1)
                                                                0])
                                                             '()))
                                          ;; _ (println "node" node-name "eqs" node-eqs)
                                          ]]
                                node-eqs)))]
    (distinct arrays)))

(defn solve-with-matrix [input target]
  (let [input-nodes (parse-input-double input)
        visited-nodes (:visited (build-tree-2 input-nodes target 1000))
        nodes (into {} (filter #(some #{(first %)} visited-nodes) input-nodes))
        node-numbers (into {} (map vector (sort (keys nodes)) (iterate inc 0)))
        ;; _ (println "node-numbers" node-numbers)
        x-eqs-and-sols (generate-equations nodes node-numbers :x)
        _ (println "solving" (count node-numbers) "variables with" (count x-eqs-and-sols) "equations")
        x-solution-matrix (lin/least-squares (m/matrix (map first x-eqs-and-sols)) (m/matrix (map second x-eqs-and-sols)))
        y-eqs-and-sols (generate-equations nodes node-numbers :y)
        y-solution-matrix (lin/least-squares (m/matrix (map first y-eqs-and-sols)) (m/matrix (map second y-eqs-and-sols)))
        ;; _ (println "x-eqs-and-sols" x-eqs-and-sols)
        ;; _ (println "some x-eqs-and-sols" (first x-eqs-and-sols))
        _ (println "x-solution-matrix" (map #(Math/round %) (vec x-solution-matrix)))
        _ (println "y-solution-matrix" (map #(Math/round %) (vec y-solution-matrix)))
        ]
    [(/ (Math/round (get (vec x-solution-matrix) (get node-numbers target))) 2)
     (/ (Math/round (get (vec y-solution-matrix) (get node-numbers target))) 2)]
    ;; [(get (vec x-solution-matrix) (get node-numbers target))
    ;;  (get (vec y-solution-matrix) (get node-numbers target))]
    ))

;; TODO: I'm still getting the wrong answer for test-input-2.

;; Wrong answers
;; [9535 9051]
;; [13689 11777]
;; [13689 11776]
