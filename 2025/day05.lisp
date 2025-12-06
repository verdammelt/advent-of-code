(defpackage #:aoc-2025-05
  (:use :cl))

(in-package #:aoc-2025-05)

(aoc:def-today-suite*)

(defun parse-range (range)
  (mapcar #'parse-integer (aoc:split-string-on-char #\- range)))

(defun parse-id (id)
  (parse-integer id))

(defun parse-ranges-and-ids (ranges-and-ids)
  (destructuring-bind (ranges ids) ranges-and-ids
    (list (mapcar #'parse-range ranges) (mapcar #'parse-id ids))))

(defun read-data (file)
  (aoc:read-data file
                 :pre-process #'aoc:split-lines-on-empty-line
                 :post-process #'parse-ranges-and-ids))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun merge-ranges (ranges)
  (let ((sorted (sort (copy-seq ranges) #'< :key #'first)))
    (do ((merged (list (pop sorted)))
         (current (pop sorted) (when sorted (pop sorted))))
        ((null current) (nreverse merged))
      (let ((head (first merged)))
        (if  (<= (first current) (second head))
             (when (>= (second current) (second head))
               (setf (second head) (second current)))
            (push current merged))))))

(defun id-in-range (id range)
  (<= (first range) id (second range)))

(defun part1 (input)
  (destructuring-bind (ranges ids) input
    (let ((merged-ranges (merge-ranges ranges))
          (fresh-foods (list)))
      (dolist (id ids)
        (when (find-if #'(lambda (r) (id-in-range id r)) merged-ranges)
          (push id fresh-foods)))
      (length fresh-foods))))

(5am:def-test part1 (:suite :aoc-2025-05)
  (5am:is (= 3 (part1 +example+)))
  (5am:is (= 558 (part1 +input+))))

(defun count-range (range)
  (1+ (- (second range) (first range))))

(defun part2 (input)
  (aoc:sum (mapcar #'count-range (merge-ranges (first input)))))

(5am:def-test part2 (:suite :aoc-2025-05)
  (5am:is (= 14 (part2 +example+)))
  (5am:is (= 344813017450467 (part2 +input+))))
