(defpackage #:aoc-2026-01
  (:use :cl))

(in-package #:aoc-2026-01)

(aoc:def-today-suite*)

(defun read-data (file) (aoc:read-data file :line-parser #'parse-integer))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun tally (seq)
  (let ((hash (make-hash-table :test #'equal)))
    (dolist (item seq)
      (incf (gethash item hash 0)))
    hash))

(defun sort-by-count (seq test)
  (mapcar #'car
          (sort (alexandria:hash-table-alist (tally seq))
                test :key #'cdr)))

(defun take (n seq) (subseq seq 0 n))

(defun part1 (input)
  (aoc:product (take 3 (sort-by-count input #'>))))

(5am:def-test part1 (:suite :aoc-2026-01)
  (5am:is (= 186276 (part1 +example+)))
  (5am:is (= 33712536 (part1 +input+))))

(defun part2 (input)
  (aoc:product (take 3 (sort-by-count input #'<))))

(5am:def-test part2 (:suite :aoc-2026-01)
  (5am:is (= 193050 (part2 +example+)))
  (5am:is (= 39373224 (part2 +input+))))
