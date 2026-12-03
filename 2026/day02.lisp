(defpackage #:aoc-2026-02
  (:use :cl))

(in-package #:aoc-2026-02)

(aoc:def-today-suite*)

(defun circular! (list)
  (setf (cdr (last list)) list)
  list)

(defun string->symbol-list (str)
  (map 'list #'aoc:keywordize str))

(defun read-data (file)
  (aoc:read-data file :line-parser #'string->symbol-list
                      :post-process #'first))

(defparameter +waypoints+ (string->symbol-list "roygbv"))

(defparameter +example-0+ (string->symbol-list "obbvb"))

(defparameter +example-1+ (string->symbol-list "roygbv"))

(defparameter +example-2+ (string->symbol-list "vbgyor"))

(defparameter +example-3+ (string->symbol-list "vvvvvv"))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun part1 (input)
  (do ((waypoints (circular! (copy-list +waypoints+)))
       (count 0)
       (instruction (pop input)))
      ((null instruction) (1- count))
    (when (and (= count 0) (eq instruction (car waypoints)))
      (incf count)
      (pop waypoints))
    (if (eq instruction (pop waypoints))
        (progn
          (setf instruction (pop input))
          (incf count))
        (incf count))))

(5am:def-test part1 (:suite :aoc-2026-02)
  (5am:is (= 16 (part1 +example-0+)))
  (5am:is (= 11 (part1 +example-1+)))
  (5am:is (= 30 (part1 +example-2+)))
  (5am:is (= 35 (part1 +example-3+)))
  (5am:is (= 3960 (part1 +input+))))

(defparameter +waypoint-values+
  '((:r . 6) (:v . 5) (:b . 4) (:g . 3) (:y . 2) (:o . 1))
  "relative value of each color")

(defun sort-instructions (instructions)
  (sort (copy-seq instructions) #'> :key #'(lambda (i) (cdr (assoc i +waypoint-values+)))))

(defun part2 (input)
  "rearrange input to get maximum distance"
  (part1 (sort-instructions input)))

(5am:def-test part2 (:suite :aoc-2026-02)
  (5am:is (= 32 (part2 (string->symbol-list "rybryb"))))
  (5am:is (= 33 (part2 (string->symbol-list "vrvbvg"))))
  (5am:is (= 55 (part2 (string->symbol-list "groovyyoyo"))))
  (5am:is (= 103 (part2 (string->symbol-list "roygbvroygbvroygbv"))))
  (5am:is (= 6445 (part2 +input+))))
