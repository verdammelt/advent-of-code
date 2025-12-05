(defpackage #:aoc-2025-04
  (:use :cl))

(in-package #:aoc-2025-04)

(aoc:def-today-suite*)

(defun read-data (file)
  (aoc:read-data file :post-process #'aoc:lists->2d-array))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun eight-neighbors (map coord)
  (let ((all-directions (mapcar #'(lambda (xy) (apply #'aoc:make-coord xy))
                                '((-1 -1) (-1 0) (-1 1)
                                  ( 0 -1)        ( 0 1)
                                  ( 1 -1)  (1 0) ( 1 1)))))
    (remove-if-not #'(lambda (c) (aoc:coord-in-bounds map c))
                   (mapcar #'(lambda (d) (aoc:coord-add coord d))
                           all-directions))))

(defun count-rolls-next-to (map coord)
  (count #\@ (mapcar #'(lambda (c) (aoc:coord-aref map c)) (eight-neighbors map coord))))

(defun mark-for-forklift (map row col)
  (let ((item (aoc:coord-aref map (aoc:make-coord row col))))
    (if (and (char= item #\@)
             (> 4 (count-rolls-next-to map (aoc:make-coord row col))))
        #\x
        item)))

(defun mark-rolls-for-removal (map)
  (aoc:map-2d-array #'mark-for-forklift map))

(defun count-marked-for-forklift (map)
  (let ((count 0))
    (aoc:map-2d-array-values
     #'(lambda (value) (when (char= value #\x) (incf count)))
     map)
    count))

(defun remove-marked-rolls (map)
  "Removes the marked rolls from the map and returns both an updated map and count of the removed items."
  (let ((count 0))
    (list (aoc:map-2d-array
           #'(lambda (arr row col)
               (let ((item (aoc:coord-aref arr (aoc:make-coord row col))))
                 (if (char= #\x item) (progn (incf count) #\.) item)))
           map)
          count)))

(defun part1 (input)
  (count-marked-for-forklift (mark-rolls-for-removal input)))

(5am:def-test part1 (:suite :aoc-2025-04)
  (5am:is (= 13 (part1 +example+)))
  (5am:is (= 1478 (part1 +input+))))

(defun part2 (input)
  (do* ((total-count 0)
        (map input)
        (stop nil))
       (stop total-count)
    (destructuring-bind (new-map count-removed)
        (remove-marked-rolls (mark-rolls-for-removal map))
      (setf map new-map)
      (incf total-count count-removed)
      (when (zerop count-removed) (setf stop t)))))

(5am:def-test part2 (:suite :aoc-2025-04)
  (5am:is (= 43 (part2 +example+)))
  (5am:is (= 9120 (part2 +input+))))
