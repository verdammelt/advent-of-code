(defpackage #:aoc-2026-05
  (:use :cl)
  (:shadow :replace :append))

(in-package #:aoc-2026-05)

(aoc:def-today-suite*)

(defun read-data (file)
  (aoc:read-data
   file
   :line-parser #'(lambda (str) (aoc:split-string-on-char #\Space str))
   :post-process #'first))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun limit-display-to-4 (input new-input)
  (if (> (length new-input) 4) input new-input))

(defun backspace (input)
  (if (= 1 (length input)) "0" (subseq input 0 (1- (length input)))))

(defun octal (input)
  (format nil "~O" (parse-integer input)))

(defun replace (a b input)
  (substitute b a input))

(defun multiply (a input)
  (format nil "~D" (* (parse-integer input) (digit-char-p a))))

(defun divide (a input)
  (format nil "~D" (floor (/ (parse-integer input) (digit-char-p a)))))

(defun append (a input)
  (if (string= "0" input) (string a) (format nil "~A~A" input a)))

(defun parse-replace (cmd-str)
  "parses [A->B]"
  (let* ((dash-position (position #\- cmd-str))
         (a (char cmd-str 1))
         (b (char cmd-str (+ 2 dash-position))))
    (lambda (input) (replace a b input))))

(defun parse-multiply (cmd-str)
  (lambda (input)
    (multiply (char cmd-str 2) input)))

(defun parse-divide (cmd-str)
  (lambda (input)
    (divide (char cmd-str 2) input)))

(defun parse-append (cmd-str)
  (lambda (input) (append (char cmd-str 1) input)))

;; types of commands [A], [*A], [/A], [A->B], [oct], [bksp]
(defun parse-command (cmd-str)
  (cond ((string-equal "[bksp]" cmd-str) #'backspace)
        ((string-equal "[oct]" cmd-str) #'octal)
        ((char= #\- (char cmd-str 2)) (parse-replace cmd-str))
        ((char= #\* (char cmd-str 1)) (parse-multiply cmd-str))
        ((char= #\/ (char cmd-str 1)) (parse-divide cmd-str))
        (t (parse-append cmd-str))))

(defun compute-buttons (buttons)
  (reduce #'(lambda (input fn) (funcall fn input))
          (mapcar #'parse-command buttons)
          :initial-value "0"))

(defun repeat-input (n input)
  (let ((output (list)))
    (dotimes (x n) (setq output (cl:append output input)))
    output))

(defun compute-numbers-for-length (len input)
  (let ((sum 0)
        (seen-buttons (make-hash-table :test #'equal))
        (seen-numbers (make-hash-table)))
    (alexandria:map-combinations
     #'(lambda (c)
         (unless (gethash c seen-buttons)
           (setf (gethash c seen-buttons) c)
           (let ((n (parse-integer (compute-buttons c))))
             (unless (gethash n seen-numbers)
               (setf (gethash n seen-numbers) n)
               (incf sum n)))))
     (repeat-input len input)
     :length len)
    sum))

(defun part1 (input)
  (compute-numbers-for-length 3 input))

(5am:def-test part1 (:suite :aoc-2026-05)
  (5am:is (= 4268 (part1 +example+)))
  (5am:is (= 19034 (part1 +input+))))

;; part2: limit display to 4 but *any number* of button presses!
(defun part2 (input)
  ;; this is *not* the right idea
  ;;
  ;; maybe find a way to search from the number -> buttons
  ;;
  ;; only [0,9999] need to be considered, and if a set of buttons is found to
  ;; reach it then include it in the sum
  (compute-numbers-for-length (length input) input))

(5am:def-test part2 (:suite :aoc-2026-05)
  (5am:skip ":aoc-2026-05.2 not implemented")
  ;; (5am:is (= 35332647 (part2 +example+)))
  ;; (5am:is (= -1 (part2 +input+)))
  )
