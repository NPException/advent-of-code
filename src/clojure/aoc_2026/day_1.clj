(ns aoc-2026.day-1
  (:require [aoc-utils :as u]
            [clojure.math :as math]
            [clojure.string :as str]
            [criterium.core :as crit])
  (:import (java.util Comparator)))

; (set! *warn-on-reflection* true)
; (set! *unchecked-math* :warn-on-boxed)

;; --- Day 1: Dusty Shed ---

(def task-input (u/slurp-resource "inputs/aoc_2026/day-1.txt"))

(def test-input "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76")


(defn multiply-thingies
  [input most?]
  (->> (u/read-as-vector input)
       (frequencies)
       (sort-by val (if most? (Comparator/reverseOrder) compare))
       (take 3)
       (map key)
       (apply *)))


(defn part-1
  [input]
  (multiply-thingies input true))


(defn part-2
  [input]
  (multiply-thingies input false))


(comment
  ;; Part 1
  (part-1 test-input)                                       ; => 186276
  (part-1 task-input)                                       ; => 165807936
  (crit/quick-bench (part-1 task-input))

  ;; Part 2
  (part-2 test-input)                                       ; => 193050
  (part-2 task-input)                                       ; => 302342992
  (crit/quick-bench (part-2 task-input))

  )
