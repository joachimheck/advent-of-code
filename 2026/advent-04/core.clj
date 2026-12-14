(ns advent-04.core)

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
       (mapv vec)))

;; Part 1
;; What is the minimum number of instructions required to reprint
;; all the barcodes in the list?
(defn execute-instructions [instructions max-chars]
  (if (empty? instructions)
    []
    (take max-chars (apply concat (repeat instructions)))))

(defn barcode-matches? [barcode printed]
  ;; (println "printed" printed)
  (and (= (count barcode) (count printed))
       (every? true? (map (fn [[c1 c2]] (or (= \? c1) (= c1 c2))) (map list barcode printed)))))

(defn barcode-valid? [barcode printed]
  (if (empty? printed)
    true
    (every? true? (map (fn [[c1 c2]] (or (= c1 c2) (= c1 \?) (= c2 \?))) (map list barcode printed)))))

(defn reprint-barcode [barcode limit codes-limit]
  (let [colors (distinct (remove #{\?} barcode))
        _ (println "colors" (count colors))]
    (if (empty? colors)
      [\r]
      (loop [n 0
             new-codes #{[]}]
        (println "n" n "new-codes" (count new-codes))
        (let [valid-barcodes (reduce (fn [acc code] (let [validation (execute-instructions code (count code))]
                                                      (if (barcode-valid? barcode validation)
                                                        (conj acc code)
                                                        acc)))
                                     #{}
                                     new-codes)
              _ (println "valid-barcodes" (count valid-barcodes))
              match (first (filter #(barcode-matches? barcode (execute-instructions % (count barcode))) valid-barcodes))
              ;; _ (println "match" match)
              ;; _ (println "valid new-codes" valid-barcodes)
              ]
          (cond match
                match
                (= n limit)
                [:iteration-limit-reached (count n)]
                (>= (count new-codes) codes-limit)
                [:codes-limit-reached (count new-codes)]
                :else
                (let [color (nth barcode n)
                      ;; _ (println "color" color)
                      ]
                  (recur (inc n)
                         (if (not= color \?)
                           (set (map #(conj % color) valid-barcodes))
                           (apply concat
                                  (map #(for [c colors]
                                          (conj % c))
                                       valid-barcodes)))))))))))

(defn total-required-instructions [input]
  (let [damaged-codes (parse-input input)
        max-length (apply max (map count damaged-codes))]
    (->> damaged-codes
         (map #(reprint-barcode % max-length))
         (map count)
         (apply +)
         )))

;; advent-04.core> (time (total-required-instructions small-input))
;; "Elapsed time: 1.2069 msecs"
;; 16
;; advent-04.core> (time (total-required-instructions large-input))
;; "Elapsed time: 82.1494 msecs"
;; 7754


;; Part 2
;; Combine all the barcodes together.
(def example-barcode [\r\r\o\?\?\?\g\?\g\?\?\?\?\?\r\?\?\?\?\?\?\?\g\?\?\?\y\y\?\v\?\o\?\?\?\v\b\?\g\?\?\?\y\?\?\v\?\o\r\?\?\?\?\r\?\o\?\?\?\?\?\?\?\?\r\?\?\v\?\r])
;; rrovbrgogryybvro

(defn compute-long-barcode [barcode limit]
  (let [colors (distinct (remove #{\?} barcode))]
    (loop [remaining-barcode barcode
           possible-barcodes [{:code [] :blanks (count barcode)}]
           n 0]
      (println "loop" n "possible-barcodes" (count possible-barcodes))
      (if (or (= n limit) (empty? remaining-barcode))
        [:iteration-limit-reached (count possible-barcodes)]
        (let [color (first remaining-barcode)
              ;; _ (println "possible-barcodes" possible-barcodes)
              extended-codes (distinct (let [expand-colors (if (= color \?) colors [color])]
                                         (for [c expand-colors
                                               {code :code blanks :blanks :as possible} possible-barcodes
                                               new-blanks (range (dec blanks) -1 -1)]
                                           {:code (conj code c) :blanks new-blanks})))
              ;; _ (println "extended-codes" extended-codes)
              valid-barcodes (filter (fn [{code :code blanks :blanks}]
                                       (barcode-valid? barcode (execute-instructions
                                                                (concat code (repeat blanks \?))
                                                                (count barcode))))
                                     extended-codes)
              ;; _ (println "valid-barcodes" valid-barcodes)
              match (first (sort-by #(+ (count (:code %)) (:blanks %))
                                    (filter #(barcode-matches? barcode (execute-instructions (:code %) (count barcode))) valid-barcodes)))
              ]
          (if match
            match
            (recur (rest remaining-barcode)
                   valid-barcodes
                   (inc n))))))))

(defn compute-partial-solutions [barcode limit]
  (let [colors (distinct (remove #{\?} barcode))
        positions (into {} (remove #(= \? (second %)) (map vector (iterate inc 0) barcode)))]
    (filter some?
            (for [m (range (count colors) limit)]
              (reduce (fn [acc [p c]]
                        (let [mod-p (mod p m)
                              color (get acc mod-p)]
                          (if (and color (not= color c))
                            (reduced nil)
                            (assoc acc mod-p c))))
                      {}
                      (sort-by #(first %) positions))))))

(defn find-barcode [barcode limit]
  (let [colors (distinct (remove #{\?} barcode))
        ;; positions (into {} (remove #(= \? (second %)) (map vector (iterate inc 0) barcode)))
        partial-solutions (compute-partial-solutions barcode limit)]
    (for [p-sol partial-solutions
          :let [solution-size (inc (apply max (keys p-sol)))
                missing-keys (for [i (range solution-size)
                                   :when (nil? (get p-sol i))]
                       i)
                multiples (inc (quot (count barcode) solution-size))]]
      (every? true?
              (for [k missing-keys
                    :let [missing-idxs (map #(apply * %) (take multiples (map list (iterate inc 1) (repeat k))))]]
                (if (= 1 (remove nil? (distinct (map #(nth barcode %) missing-idxs))))
                  true
                  false))))))

(defn minimum-barcode-size [barcode limit]
  (let [barcode-keys (keys (first (compute-partial-solutions barcode limit)))]
    (if barcode-keys
      (inc (apply max barcode-keys))
      :no-keys)))

;; advent-04.core> (time (minimum-barcode-size example-barcode 2000))
;; "Elapsed time: 0.4287 msecs"
;; 16
;; advent-04.core> advent-04.core> (time (minimum-barcode-size (apply concat (parse-input large-input)) 2000))
;; "Elapsed time: 6640.1098 msecs"
;; 1526
