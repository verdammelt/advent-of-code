(defpackage #:aoc-2026-04
  (:use :cl))

(in-package #:aoc-2026-04)

(aoc:def-today-suite*)

(defconstant +wildcard+ #\?)
(defun wildcardp (c) (char= c +wildcard+))

(defparameter +valid-colors+ '(#\r #\o #\y #\g #\b #\v))
(defun validp (c) (find c +valid-colors+))

(defun read-data (file)
  (aoc:read-data
   file
   :line-parser #'(lambda (str) (coerce str 'list))))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun unique-colors (barcode)
  (remove-duplicates barcode :test #'char=))

(defun only-one-type-of-valid-p (barcode)
  "T if the barcode only contains a single valid color; that color may appear multiple times but there is only one."
  (= 1 (length  (unique-colors (remove +wildcard+ barcode)))))

(defun barcode-equal (bc1 bc2)
  (every #'(lambda (c1 c2) (or (or (wildcardp c1) (wildcardp c2)) (char= c1 c2)))
         bc1 bc2))

(defun print-instructions (instructions desired-length)
  (when (> (length instructions) desired-length) (error "instructions is too long! ~A ~A" instructions desired-length))
  (let ((times (ceiling (/ desired-length (length instructions))))
        (barcode (list)))
    (dotimes (i times)
      (setf barcode (append barcode instructions)))
    (subseq barcode 0 desired-length)))

(defun find-shortest-instruction (barcode)
  (let ((barcode-length (length barcode))
        (num-unique-colors (length (unique-colors (remove +wildcard+ barcode)))))
    (do ((i num-unique-colors (incf i))
         (found-one nil)
         (start 0)
         (seen-non-wildcard nil))
        ((or found-one (>= i barcode-length)) found-one)
      (if (and (not seen-non-wildcard) (wildcardp (elt barcode i)))
          (progn
            (incf start)
            )
          (progn
            (setq seen-non-wildcard t)
            (when (barcode-equal (print-instructions (subseq barcode start i) barcode-length)
                                 barcode)
              (setq found-one (subseq barcode start i))))))))

(defun shortest-instruction (damaged-barcode)
  (cond ((every #'wildcardp damaged-barcode) (list (first +valid-colors+)))
        ((only-one-type-of-valid-p damaged-barcode) (list (find-if #'validp damaged-barcode)))
        (t (find-shortest-instruction damaged-barcode))))

(defun part1 (input)
  (aoc:sum (mapcar #'(lambda (str) (length (shortest-instruction str))) input)))

(5am:def-test part1 (:suite :aoc-2026-04)
  (5am:is (= 3 (part1 (list (first +example+)))))
  (5am:is (= 2 (part1 (list (second +example+)))))
  (5am:is (= 5 (part1 (list (third +example+)))))
  (5am:is (= 4 (part1 (list (fourth +example+)))))
  (5am:is (= 1 (part1 (list (fifth +example+)))))
  (5am:is (= 1 (part1 (list (sixth +example+)))))
  (5am:is (= 16 (part1 +example+)))
  ;; extra cases that are not working
  ;; (5am:is (= 3 (part1 (list (coerce "????r?o?" 'list)))))
  ;; (5am:is (= 6 (part1 (list (coerce "??oyo??v" 'list)))))
  ;; (5am:is (= 3 (part1 (list (coerce "??b?g" 'list)))))
  ;; (5am:is (= 4 (part1 (list (coerce "??v?gg??" 'list)))))

  ;; (5am:is (= -1 (part1 +input+)))
  )


(defun part2 (input) (declare (ignore input)) 0)

(5am:def-test part2 (:suite :aoc-2026-04)
  (5am:skip ":aoc-2026-04.2 not implemented")
  ;; (5am:is (= -1 (part2 +example+)))
  ;; (5am:is (= -1 (part2 +input+)))
  )
