(defpackage #:aoc-2026/test
  (:use :cl :5am)
  (:export :run-tests))

(in-package #:aoc-2026/test)

(def-suite :aoc-2026)

(defun run-tests (&optional day)
  (aoc:run-tests 2026 day))
