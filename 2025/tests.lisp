(defpackage #:aoc-2025/test
  (:use :cl :5am)
  (:export :run-tests))

(in-package #:aoc-2025/test)

(def-suite :aoc-2025)

(defun run-tests (&optional day)
  (aoc:run-tests 2025 day))
