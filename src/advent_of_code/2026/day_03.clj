(ns advent-of-code.2026.day-03
  (:require [advent-of-code.shared.read-file :as read]
            [clojure.math.combinatorics :as combo]))

(def data (->> (read/read-file "resources/2026/day_03.txt")
               (map-indexed (fn [row line]
                              (map-indexed (fn [column character] (if (= \# character) [column row] nil))
                                           line)))
               (apply concat)
               (remove nil?)))

(def tree-set (set data))

(defn is-valid-tree? [point]
  (contains? tree-set point))

(defn make-square-points
  "p1 and p2 are the edge of a square (the x points should be the same),
  this gets the other two points on the square.
  Returns nil if the other two points aren't in the existing set of points.
  rotated?: true ignores the (zero? dy) and (pos? dx) checks for non-rotation squares."
  [[x1 y1 :as p1] [x2 y2 :as p2] rotated?]
  (let [dx (- x2 x1) ;; valid deltaX regardless of tilt
         dy (- y2 y1) ;; valid deltaY regardless of tilt
         p3 [(- x2 dy) (+ y2 dx)]
         p4 [(- x1 dy) (+ y1 dx)]]
     (when (and (or rotated? (and (zero? dy) (pos? dx)))
                (is-valid-tree? p3) (is-valid-tree? p4))
       #{p1 p2 p3 p4})))

(defn find-squares [rotated?]
  (->> (combo/permuted-combinations data 2)
       (keep (fn [[p1 p2]] (make-square-points p1 p2 rotated?)))
       set
       count))

(defn part-1 [] (find-squares false))

(defn part-2 [] (find-squares true))