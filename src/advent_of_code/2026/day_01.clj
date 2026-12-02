(ns advent-of-code.2026.day-01
  (:require [advent-of-code.shared.read-file :as read]))


(def data (->> (read/read-file "resources/2026/day_01.txt")
               (map #(Integer/parseInt %))))

(defn part-1 []
  (->> data
       (frequencies)
       (sort-by second)
       (take-last 3)
       (map first)
       (reduce *)))

(defn part-2 []
  (->> data
       (frequencies)
       (sort-by second)
       (take 3)
       (map first)
       (reduce *)))