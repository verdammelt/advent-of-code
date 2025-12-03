;; TODO: [2025-12-02] find solution without regexp
(defpackage #:aoc-2025-02
  (:use :cl))

(in-package #:aoc-2025-02)

(aoc:def-today-suite*)

(defun read-data (file)
  (aoc:read-data file
                 :pre-process #'(lambda (d) (aoc:split-string-on-char #\, (first d)))
                 :line-parser #'(lambda (l) (aoc:split-string-on-char #\- l))
                 :post-process #'(lambda (rs) (mapcar #'(lambda (r) (mapcar #'parse-integer r)) rs))))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun make-number-scanner (regexp)
  (lambda (n) (cl-ppcre:scan regexp (write-to-string n))))

(defun find-invalid-ids-in-range (predicate range)
  (let ((start (first range))
        (end (second range)))
    (do ((n start (incf n)) (mirrors (list)))
        ((> n end) (nreverse mirrors))
      (when (funcall predicate n) (push n mirrors))))  )

(defun part1 (input)
  (aoc:sum
   (aoc:flatten
    (mapcar
     #'(lambda (r) (find-invalid-ids-in-range
               (make-number-scanner "^\(.+\)\\1$")
               r))
     input))))

(5am:def-test part1 (:suite :aoc-2025-02)
  (5am:is (= 1227775554 (part1 +example+)))
  (5am:is (= 19128774598 (part1 +input+))))

(defun part2 (input)
  (aoc:sum
   (aoc:flatten
    (mapcar
     #'(lambda (r) (find-invalid-ids-in-range
               (make-number-scanner "^\(.+\)\\1+$")
               r))
     input))))

(5am:def-test part2 (:suite :aoc-2025-02)
  (5am:is (= 4174379265 (part2 +example+)))
  (5am:is (= 21932258645 (part2 +input+))))
