(defpackage #:aoc-2025-01
  (:use :cl))

(in-package #:aoc-2025-01)

(aoc:def-today-suite*)

(defun read-data (file)
  (aoc:read-data file
                 :line-parser #'(lambda (l) (list (char l 0) (parse-integer (subseq l 1))))))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun spin (position direction click-count)
  (let ((new-position (funcall (if (char= direction #\L) #'- #'+)
                               position click-count)))
    (list (mod new-position 100)
          (+ (floor click-count 100)
             (if (or (or (zerop new-position) (>= new-position 100))
                     (and (plusp position) (minusp new-position)))
                 1 0))
          )))

;; TODO: [2025-12-02] SPIN does not work for part2... something it is counting a little too high.
(defun slow-spin (position direction clicks &optional (zeros 0))
  (let ((delta (case direction (#\L -1) (#\R 1))))
    (if (zerop clicks)
        (list (mod position 100) zeros)
        (let ((new-position (+ position delta)))
          (slow-spin new-position direction (1- clicks) (+ zeros (if (zerop (mod new-position 100)) 1 0)))))))

(defun part1 (input)
  (second
   (reduce
    #'(lambda (data turn)
        (destructuring-bind (dial-position zero-count) data
          (destructuring-bind (direction clicks) turn
            (let ((new-position (first (spin dial-position direction clicks))))
              (list new-position (+ zero-count (if (zerop new-position) 1 0)))))))
    input
    :initial-value (list 50 0))))

(5am:def-test part1 (:suite :aoc-2025-01)
  (5am:is (= 3 (part1 +example+)))
  (5am:is (= 1040 (part1 +input+))))

;; because SPIN was not working but SLOW-SPIN was i had to create this scaffold to compare them.
(defun spin-adapter (position direction clicks)
  (multiple-value-list (spin position direction clicks)))

(defun scaffold (input spinner)
  (let ((position 50))
    (mapcar #'(lambda (item)
                (destructuring-bind (direction clicks) item
                  (destructuring-bind (new-position zeros)
                      (funcall spinner position direction clicks)
                    (setq position new-position)
                    (list (list position direction clicks) new-position zeros))))
            input)))

(defun part2 (input)
  (second
   (reduce
    #'(lambda (data turn)
        (destructuring-bind (dial-position zero-count) data
          (destructuring-bind (direction clicks) turn
            (destructuring-bind (new-position zeros) (slow-spin dial-position direction clicks)
              (list new-position (+ zero-count zeros)))
            )))
    input
    :initial-value (list 50 0))))

(5am:def-test part2 (:suite :aoc-2025-01)
  (5am:is (= 6 (part2 +example+)))
  (5am:is (= 6027 (part2 +input+))))
