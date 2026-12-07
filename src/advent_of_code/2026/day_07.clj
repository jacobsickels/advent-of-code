(ns advent-of-code.2026.day-07
  (:require [advent-of-code.shared.read-file :as read]
            [clojure.string :as str]))

(def data (->> (read/read-file "resources/2026/day_07.txt")))

(defn parse-at [line]
  (let [coords (->> (re-seq #"-?\d+" line)
                    (map #(Integer/parseInt %)))]
    {:key    (first (str/split line #" "))
     :action :at
     :coords coords}))

(defn parse-from [line]
  (let [coords (->> (re-seq #"-?\d+" line)
                    (map #(Integer/parseInt %)))
        splitted (str/split line #" ")]
    {:key    (first splitted)
     :action :from
     :coords coords
     :from   (last splitted)}))

(defn parse-between [line]
  (let [split-between (str/split line #" between ")
        [from _ to] (str/split (last split-between) #" ")]
    {:key    (first (str/split (first split-between) #" "))
     :action :between
     :to     to
     :from   from}))

(defn parse-data []
  (loop [d data
         parsed []]
    (if (empty? d)
      parsed
      (cond
        (str/includes? (first d) "at") (recur (rest d) (conj parsed (parse-at (first d))))
        (str/includes? (first d) "from") (recur (rest d) (conj parsed (parse-from (first d))))
        (str/includes? (first d) "between") (recur (rest d) (conj parsed (parse-between (first d))))))))

(defn can-add-to-graph? [instruction graph]
  (cond
    (= :at (:action instruction)) true
    (= :from (:action instruction)) (some? (get graph (:from instruction)))
    (= :between (:action instruction)) (and (some? (get graph (:from instruction)))
                                            (some? (get graph (:to instruction))))))

(defn add-at-instruction-to-graph [graph add-instruction]
  (assoc graph (:key add-instruction) (:coords add-instruction)))

(defn add-from-instruction-to-graph [graph from-instruction]
  (let [[fromX fromY]  (get graph (:from from-instruction))
        [dx dy] (:coords from-instruction)]
    (assoc graph (:key from-instruction) [(+ fromX dx) (+ fromY dy)])))

(defn add-between-instruction-to-graph [graph between-instruction]
  (let [[fromX fromY] (get graph (:from between-instruction))
        [toX toY] (get graph (:to between-instruction))]
    (assoc graph (:key between-instruction) [(quot (+ fromX toX) 2) (quot (+ fromY toY) 2)])))

(defn add-instructions-to-graph [return-key]
  (loop [instructions (parse-data)
         could-not-add-instructions []
         graph {}]
    (println could-not-add-instructions)
    (cond
      (and (empty? instructions) (empty? could-not-add-instructions)) graph

      (some? (get graph return-key)) {:found (get graph return-key)}

      (can-add-to-graph? (first instructions) graph)
      (cond
        (= :at (:action (first instructions)))
        (recur (rest instructions) could-not-add-instructions (add-at-instruction-to-graph graph (first instructions)))
        (= :from (:action (first instructions)))
        (recur (rest instructions) could-not-add-instructions (add-from-instruction-to-graph graph (first instructions)))
        (= :between (:action (first instructions)))
        (recur (rest instructions) could-not-add-instructions (add-between-instruction-to-graph graph (first instructions))))

      (empty? instructions) (recur could-not-add-instructions [] graph)

      ;; assume we couldn't add the instruction to the graph yet
      :else (recur (next instructions) (conj could-not-add-instructions (first instructions)) graph))))

(defn part-1 [] (add-instructions-to-graph "SHOVEL"))

;; ==========================


