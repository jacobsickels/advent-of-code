(ns advent-of-code.2026.day-06
  (:require [advent-of-code.shared.read-file :as read]
            [clojure.string :as str]))

(def data (->> (read/read-file "resources/2026/day_06.txt")))

(defn parse-line [line]
  (let [[from to] (str/split line #"-")
        a (Integer/parseInt from)]
    (for [to (str/split to #",")]
      [a (Integer/parseInt to)])))

(defn add-edge [graph [a b]]
  (-> graph
      (update a (fnil conj #{}) b)
      (update b (fnil conj #{}) a)))

(defn parse-graph [lines]
  (->> lines
       (mapcat parse-line)
       (reduce add-edge {})))

(def graph (parse-graph data))

;; ==============================================================

(defn remove-key-from-graph [input-graph key]
  (reduce (fn [g neighbor]
            (if (contains? g neighbor)
              (update g neighbor disj key)
              g))
          (dissoc input-graph key)
          (get input-graph key)))

(defn remove-outside [input-graph]
  (loop [check-keys (keys input-graph)
         keys-to-remove #{}]
    (if (empty? check-keys)
      keys-to-remove
      (if (< (count (get input-graph (first check-keys))) 4)
        (recur (rest check-keys) (conj keys-to-remove (first check-keys)))
        (recur (rest check-keys) keys-to-remove)))))

(defn remove-one-layer [input-graph]
  (reduce remove-key-from-graph input-graph (remove-outside input-graph)))

(defn remove-until-last [input-graph]
  (loop [g input-graph]
    (if (= 1 (count (keys g)))
      g
      (recur (remove-one-layer g)))))

(defn part-1 []
  (remove-until-last graph))

;; ==============================================

(def corners (filter (fn [[k v]] (= (count v) 2)) graph))

(defn is-edge? [k] (= (count (get graph k)) 3))
(defn is-corner? [k] (= (count (get graph k)) 2))

(defn follow-edge [corner-key]
  (loop [edge [corner-key]
         visited #{corner-key}]
    (let [current (last edge)
          next-keys (remove visited (get graph current))
          next-corner (first (filter is-corner? next-keys))
          next-k (first (filter is-edge? next-keys))]
      (cond
        (some? next-corner) (conj edge next-corner)
        :else (recur (conj edge next-k) (conj visited next-k))))))

(defn next-row [row row-above]
  (let [visited (into (set row) row-above)]
    (mapv (fn [k] (first (remove visited (get graph k)))) row)))

(defn all-rows []
  (loop [rows [(follow-edge 1066)]]
    (let [r (peek rows)
          above (get rows (- (count rows) 2) [])
          below (next-row r above)]
      (if (nil? (first below))
        rows
        (recur (conj rows below))))))

(def initial-grid (all-rows))

(defn find-position-for-id [id grid]
  (->> (map-indexed (fn [y row] (map-indexed (fn [x id] [id [x y]]) row)) grid)
       (apply concat)
       (filter (fn [[graph-id _]] (= id graph-id)))
       (first)
       (second)))

(defn rotate [grid]
  (->> (apply mapv vector grid)
       (mapv (comp vec reverse))))

(defn transpose [grid] (apply mapv vector grid))

(def targets [[1 [47 30]]
              [2 [29 59]]
              [3 [56 35]]])

(defn is-correct-orientation? [grid]
  (let [light-1 (find-position-for-id 1 grid)
        light-2 (find-position-for-id 2 grid)
        light-3 (find-position-for-id 3 grid)]
    (if (and (= [-18 29] (map - light-2 light-1)) ;; these are the light-2 - light-1 offsets
             (= [9 5] (map - light-3 light-1))) ;; these are the light-3 - light-1 offsets
      true
      nil)))

(defn find-correct-grid-orientation [grid]
  (let [[r0 r1 r2 r3] (take 4 (iterate rotate grid))
        t0 (transpose r0)
        t1 (transpose r1)
        t2 (transpose r2)
        t3 (transpose r3)]
    [(is-correct-orientation? r0)
     (is-correct-orientation? r1)
     (is-correct-orientation? r2)
     (is-correct-orientation? r3)
     (is-correct-orientation? t0)
     (is-correct-orientation? t1)
     (is-correct-orientation? t2) ;; this was the right orientation
     (is-correct-orientation? t3)]))

(defn part-2 [grid]
  (let [[_ _ r2] (take 3 (iterate rotate grid))
        t2 (transpose r2)]
    (map + (map - [47 30] (find-position-for-id 1 t2))
         (find-position-for-id 2026 t2))))


