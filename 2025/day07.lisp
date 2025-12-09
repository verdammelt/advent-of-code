(defpackage #:aoc-2025-07
  (:use :cl))

(in-package #:aoc-2025-07)

(aoc:def-today-suite*)

(defun read-data (file)
  (aoc:read-data file :post-process #'aoc:lists->2d-array))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun find-start (manifold)
  (let ((first-row (aoc:slice-2d-array manifold :row 0)))
    (list 0 (position #\S first-row))))

(defun move-tachyon-downward (tachyon)
  (aoc:coord-add tachyon (aoc:make-coord 1 0)))

(defun update-manifold (manifold tachyons)
  (aoc:map-2d-array #'(lambda (map row col)
                        (let ((coord (aoc:make-coord row col)))
                          (if (member coord tachyons :test #'aoc:coord-equal)
                              #\|
                              (aoc:coord-aref map coord))))
                    manifold))

(defparameter +down+ (aoc:make-coord 1 0))
(defparameter +left+ (aoc:make-coord 0 -1))
(defparameter +right+ (aoc:make-coord 0 1))

(defun on-splitter-p (manifold tachyon)
  (when (aoc:coord-in-bounds manifold tachyon)
   (char= (aoc:coord-aref manifold tachyon) #\^)))

(defun propagate-tachyon (manifold tachyon)
  "Move the tachyon one step downward dealing handling splitters.
Returns a list of one or two tachyons. Also returns T or NIL if the tachyon split or not."
  (let ((new-tachyon (aoc:coord-add tachyon +down+)))
    (if (on-splitter-p manifold new-tachyon)
        (values (list (aoc:coord-add new-tachyon +left+)
                      (aoc:coord-add new-tachyon +right+))
                t)
        (values (list new-tachyon) nil))))

(defun propagate-tachyons (manifold active-tachyons num-splits)
  ;; (aoc:print-2d-array manifold)
  (let ((new-tachyons
          (remove-duplicates ; remove duplicates from new tachyons
           (aoc:flatten      ; compute new tachyons (handling splitters)
            (mapcar
             #'(lambda (tachyon)
                 (multiple-value-bind (tachyons split-p)
                     (propagate-tachyon manifold tachyon)
                   (when split-p (incf num-splits))
                   tachyons))
             active-tachyons))
           :test #'aoc:coord-equal
           )))
    (let ((active-tachyons (remove-if-not #'(lambda (coord) (aoc:coord-in-bounds manifold coord))
                                          new-tachyons)))
      (if (null active-tachyons)
          num-splits
          (propagate-tachyons (update-manifold manifold active-tachyons) active-tachyons num-splits)))))

(defun part1 (input)
  (propagate-tachyons (update-manifold input '()) (list (find-start input)) 0))

(5am:def-test part1 (:suite :aoc-2025-07)
  (5am:is (= 21 (part1 +example+)))
  (5am:is (= 1662 (part1 +input+))))

(defun clear-cache () (make-hash-table :test 'equal))
(defparameter +propagation-cache+ (clear-cache))

(defun count-timelines (manifold tachyon)
  (cond ((not (aoc:coord-in-bounds manifold tachyon)) 1)
        ((gethash tachyon +propagation-cache+) (gethash tachyon +propagation-cache+))
        (t (setf (gethash tachyon +propagation-cache+)
                 (aoc:sum (mapcar #'(lambda (tach) (count-timelines manifold tach))
                                  (propagate-tachyon manifold tachyon)))))))

(defun part2 (input)
  (clear-cache)
  (let ((start (find-start input)))
    (count-timelines input start)))

(5am:def-test part2 (:suite :aoc-2025-07)
  (5am:is (= 40 (part2 +example+)))
  (5am:is (= 40941112789504 (part2 +input+))))
