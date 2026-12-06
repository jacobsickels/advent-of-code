(ns advent-of-code.2026.day_05
  (:require [clojure.string :as str]
            [clojure.math.combinatorics :as combo]))

(def instructions
  (loop [inst (str/split "[1] [*6] [8] [0->5] [/3] [oct] [bksp] [1->9] [*7]" #" ")
         parsed []]
    (if (empty? inst)
      parsed
      (cond
        (str/includes? (first inst) "*")
        (recur (rest inst) (conj parsed {:action :multiply :fn (fn [n]
                                                                 (let [value (Integer/parseInt (re-find #"\d+" (first inst)))]
                                                                   (* n value)))}))

        (str/includes? (first inst) "/")
        (recur (rest inst) (conj parsed {:action :divide :fn (fn [n]
                                                               (quot n (Integer/parseInt (re-find #"\d+" (first inst)))))}))

        (str/includes? (first inst) "oct")
        (recur (rest inst) (conj parsed {:action :octal :fn (fn [n]
                                                              (Integer/parseInt (Integer/toOctalString n)))}))

        (str/includes? (first inst) "bksp")
        (recur (rest inst) (conj parsed {:action :backspace :fn (fn [n]
                                                                  (let [check (apply str (drop-last (str n)))]
                                                                    (if (empty? check)
                                                                      0
                                                                      (Integer/parseInt check))))}))

        (str/includes? (first inst) "->")
        (let [[from to] (map #(Integer/parseInt %) (re-seq #"\d+" (first inst)))]
          (recur (rest inst) (conj parsed {:action :replace :fn (fn [n]
                                                                  (Integer/parseInt (str/replace (str n) (str from) (str to))))})))

        :else (recur (rest inst) (conj parsed {:action :press :fn (fn [n]
                                                                    (let [calc (Integer/parseInt (re-find #"\d+" (first inst)))]
                                                                      (if (zero? n)
                                                                        calc
                                                                        (Integer/parseInt (str n calc)))))}))))))

(defn calculate-instructions [instruction-list]
  (loop [insts instruction-list
         value 0]
    (if (empty? insts)
      value
      (recur (rest insts) ((get (first insts) :fn) value)))))

(defn part-1 []
  (->> (combo/selections instructions 3)
       (map calculate-instructions)
       set
       sort
       (reduce +)))

(defn make-safe [n value]
  (if (> value 9999) n value))

(def safe-instructions
  (loop [inst (str/split "[1] [*6] [8] [0->5] [/3] [oct] [bksp] [1->9] [*7]" #" ")
         parsed []]
    (if (empty? inst)
      parsed
      (cond
        (str/includes? (first inst) "*")
        (recur (rest inst) (conj parsed {:action :multiply :fn (fn [n]
                                                                 (let [value (Integer/parseInt (re-find #"\d+" (first inst)))
                                                                       calc (* n value)]
                                                                   (make-safe n calc)))}))

        (str/includes? (first inst) "/")
        (recur (rest inst) (conj parsed {:action :divide :fn (fn [n]
                                                               (let [calc (quot n (Integer/parseInt (re-find #"\d+" (first inst))))]
                                                                 (make-safe n calc)))}))

        (str/includes? (first inst) "oct")
        (recur (rest inst) (conj parsed {:action :octal :fn (fn [n]
                                                              (let [calc (Integer/parseInt (Integer/toOctalString n))]
                                                                (make-safe n calc)))}))

        (str/includes? (first inst) "bksp")
        (recur (rest inst) (conj parsed {:action :backspace :fn (fn [n]
                                                                  (let [check (apply str (drop-last (str n)))]
                                                                    (if (empty? check)
                                                                      0
                                                                      (make-safe n (Integer/parseInt check)))))}))

        (str/includes? (first inst) "->")
        (let [[from to] (map #(Integer/parseInt %) (re-seq #"\d+" (first inst)))]
          (recur (rest inst) (conj parsed {:action :replace :fn (fn [n]
                                                                  (make-safe n (Integer/parseInt (str/replace (str n) (str from) (str to)))))})))

        :else (recur (rest inst) (conj parsed {:action :press :fn (fn [n]
                                                                    (let [calc (Integer/parseInt (re-find #"\d+" (first inst)))]
                                                                      (if (zero? n)
                                                                        (make-safe n calc)
                                                                        (make-safe n (Integer/parseInt (str n calc))))))}))))))

(defn press-iteration
  "Every value one button press away from the passed in value."
  [instructions value]
  (map (fn [button] ((:fn button) value)) instructions))

(defn check-all-iterations [buttons]
  (loop [start    #{0}
         visited  #{0}]
    (if (empty? start)
      visited
      (let [found-values (->> start
                              (mapcat #(press-iteration buttons %))
                              (remove visited)
                              set)]
        (recur found-values (into visited found-values))))))

(defn part-2 []
  (reduce + (check-all-iterations safe-instructions)))