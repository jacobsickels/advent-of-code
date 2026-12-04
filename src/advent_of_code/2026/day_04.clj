(ns advent-of-code.2026.day-04
  (:require [advent-of-code.shared.read-file :as read]
            [clojure.string :as str]))

(def data (->> (read/read-file "resources/2026/day_04.txt")))

(defn valid-group?
  [group]
  (->> group
       (remove #{\?})
       set
       count
       (>= 1)))

(defn get-partitions [input jump]
  (->> (map-indexed vector input)
       (group-by #(mod (first %) jump))
       vals
       (map #(map second %))
       (map valid-group?)))

(defn find-smallest-partition [input]
  (loop [part-num 1]
    (let [parts (get-partitions input part-num)
          is-valid-part-num? (every? true? parts)]
      (if is-valid-part-num? part-num (recur (inc part-num))))))

(defn part-1 []
  (->> (map find-smallest-partition data)
       (reduce +)))

(defn part-2 []
  (find-smallest-partition (str/join data)))