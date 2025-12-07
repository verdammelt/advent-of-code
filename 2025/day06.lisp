(defpackage #:aoc-2025-06
  (:use :cl))

(in-package #:aoc-2025-06)

(aoc:def-today-suite*)

(defun read-data (file)
  (aoc:read-data file))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun parse-operator (op)
  (find-symbol op))

(defun parse-problems (input)
  (let ((problems (mapcar #'(lambda (s) (aoc:split-string-on-char #\Space s)) input)))
    (apply #'mapcar #'list
           (append (list (mapcar #'parse-operator (first (last problems))))
                   (mapcar #'(lambda (ns) (mapcar #'parse-integer ns)) (butlast problems))))))

(defun part1 (input)
  (let ((problems (parse-problems input)))
    (aoc:sum (mapcar #'(lambda (prob) (apply (first prob) (rest prob))) problems))))

(5am:def-test part1 (:suite :aoc-2025-06)
  (5am:is (= 4277556 (part1 +example+)))
  (5am:is (= 4719804927602 (part1 +input+))))

;; goal:
;; ("123" "45" "6") => (356 24 1)

(defun parse-cephalopod-column (&rest digits)
  (if (every #'(lambda (c) (char= c #\Space)) digits)
      nil
      (parse-integer (coerce digits 'string))))

(defun parse-cephalopod-numbers (rows)
  "Input is rows of numbers which need to be parsed as columns.
Groups are separated by column of entirely spaces."
  (split-sequence:split-sequence nil (apply #'mapcar #'parse-cephalopod-column rows)))

(defun parse-problems-corrected (input)
  (let ((operators (mapcar #'parse-operator (aoc:split-string-on-char #\Space (first (last input)))))
        (data-rows (mapcar #'(lambda (s) (coerce s 'list)) (butlast input))))
    (list operators (parse-cephalopod-numbers data-rows))))

(defun part2 (input)
  (let ((problems (parse-problems-corrected input)))
    (aoc:sum (apply #'mapcar #'apply problems))))

(5am:def-test part2 (:suite :aoc-2025-06)
  (5am:is (= 3263827 (part2 +example+)))
  (5am:is (= -1 (part2 +input+)))
  )
