(ns advent-of-code.2026.day-02
  (:require [advent-of-code.shared.read-file :as read]))

(def data (->> (read/read-file "resources/2026/day_02.txt")
               first
               seq))

(defn get-distance [in-char out-char]
  (let [char-map {\r 0 \o 1 \y 2 \g 3 \b 4 \v 5}
        distance (mod (- (get char-map out-char) (get char-map in-char)) 6)]
    (if (zero? distance) 6 distance)))

(defn distance-count [d]
  (loop [input d
         last-char \r
         count 0]
    (if (empty? input)
      count
      (recur (rest input) (first input) (+ count (get-distance last-char (first input)))))))

(defn part-1 []
  (distance-count data))

(defn part-2 []
  (let [freq (frequencies data)]
    (distance-count (concat (repeat (get freq \r 0) \r)
                            (repeat (get freq \v 0) \v)
                            (repeat (get freq \b 0) \b)
                            (repeat (get freq \g 0) \g)
                            (repeat (get freq \y 0) \y)
                            (repeat (get freq \o 0) \o)))))