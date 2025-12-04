(defpackage #:aoc-2025-03
  (:use :cl))

(in-package #:aoc-2025-03)

(aoc:def-today-suite*)

(defun read-data (file)
  (aoc:read-data
   file
   :line-parser #'aoc:number-string->list-of-digits))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun max-in-list (ns) (apply #'max ns))

(defun max-joltage (bank num-batteries)
  (let ((bank-length (length bank)))
    (do ((i 0 (incf i))
         (end (1+ (- bank-length num-batteries))
              (1+ (- bank-length (- num-batteries i))))
         (start 0)
         (result 0))
        ((= i num-batteries) result)
      (let ((max-digit (max-in-list (subseq bank start end))))
        (setf result (+ (* result 10) max-digit)
              start (+ 1 start (position max-digit (subseq bank start end))))))))

(defun make-max-joltage-fn (num-batteries)
  (lambda (bank) (max-joltage bank num-batteries)))

(defun part1 (input)
    (aoc:sum (mapcar (make-max-joltage-fn 2) input)))

(5am:def-test part1 (:suite :aoc-2025-03)
  (5am:is (= 357 (part1 +example+)))
  (5am:is (= 17535 (part1 +input+))))

(defun part2 (input)
  (aoc:sum (mapcar (make-max-joltage-fn 12) input)))

(5am:def-test part2 (:suite :aoc-2025-03)
  (5am:is (= 987654321111 (max-joltage (first +example+) 12)))
  (5am:is (= 811111111119 (max-joltage (second +example+) 12)))
  (5am:is (= 434234234278 (max-joltage (third +example+) 12)))
  (5am:is (= 888911112111 (max-joltage (fourth +example+) 12)))
  (5am:is (= 3121910778619 (part2 +example+)))
  (5am:is (= 173577199527257 (part2 +input+)))
  )
