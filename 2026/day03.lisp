(defpackage #:aoc-2026-03
  (:use :cl))

(in-package #:aoc-2026-03)

(aoc:def-today-suite*)

(defun read-data (file)
  (aoc:read-data file :post-process #'aoc:lists->2d-array))

(defun read-example (strs)
  (aoc:lists->2d-array strs))

(defparameter +example-1sq-1+
  (read-example '("#...#"
                  "....."
                  "....."
                  "....."
                  "#...#")))
(defparameter +example-1sq-2+
  (read-example '(".#..#"
                  "....."
                  "....."
                  ".#..#"
                  ".....")))

(defparameter +example-1sq-3+
  (read-example '("....."
                  "....."
                  ".##.."
                  ".##.."
                  "....." )))

(defparameter +example-1sq-4+
  (read-example '("#.###"
                  ".##.#"
                  "##.##"
                  ".#.#."
                  ".##.#" )))

(defparameter +example-1sq-rot-1+
  (read-example '(".#..."
                  "....#"
                  "....."
                  "#...."
                  "...#." )))

(defparameter +example-6sq-1+
  (read-example '("#..#..#"
                  "......."
                  "......."
                  "#..#..#"
                  "......."
                  "......."
                  "#..#..#")))

(defparameter +example-6sq-rot-1+
  (read-example '("..#...."
                  "....#.."
                  ".#....#"
                  "...#..."
                  "#....#."
                  "..#...."
                  "....#..")))

(defparameter +example-1sq-rot-2+
  (read-example '("..#.."
                  "....."
                  "#...#"
                  "....."
                  "..#..")))

(defparameter +example-1sq-rot-3+
  (read-example '("....#.."
                  "......."
                  "#......"
                  "......."
                  "......#"
                  "......."
                  "..#....")))

(defparameter +example-2sq-1+
  (read-example '("#..#"
                  ".##."
                  ".##."
                  "#..#")))

(defparameter +example-2sq-2+
  (read-example '("#...#"
                  "....."
                  "..#.#"
                  "....."
                  "#.#.#")))

(defparameter +example-2sq-3+
  (read-example '("#...#.."
                  "......."
                  "..#...#"
                  "......."
                  "#...#.."
                  "......."
                  "..#...#")))

(defparameter +example-2sq-4+
  (read-example '(".##.."
                  ".##.#"
                  "....."
                  "#.##."
                  "..##.")))

(defparameter +example-5sq-1+
  (read-example '("#.#.#"
                  "....."
                  "#.#.#"
                  "....."
                  "#.#.#")))

(defparameter +example-all-trees-5+
  (make-array '(5 5) :initial-element #\#))

(defparameter +example-all-trees-7+
  (make-array '(7 7) :initial-element #\#))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun tree-p (x) (eql x #\#))

(defun count-squares (arr coord size)
  (let ((upper-left `((,(* -1 size) 0) (0 ,(* -1 size)) (,(* -1 size) ,(* -1 size))))
        (lower-left `((,size 0) (0 ,(* -1 size)) (,size ,(* -1 size))))
        (upper-right `((,(* -1 size) 0) (0 ,size) (,(* -1 size) ,size)))
        (lower-right `((,size 0) (0 ,size) (,size ,size))))
    (count t
           (mapcar
            #'(lambda (quadrant)
                (every (complement #'null)
                       (mapcar #'(lambda (coord-delta)
                                   (tree-p
                                    (aoc:coord-safe-aref arr
                                                         (aoc:coord-add coord coord-delta))))
                               quadrant)))
            (list upper-left lower-left upper-right lower-right)))))

(defun check-for-squares (arr row col)
  (let ((size (apply #'max (array-dimensions arr)))
        (count 0)
        (coord (aoc:make-coord row col)))
    (when (char= #\# (aoc:coord-aref arr coord))
      (dotimes (s size)
        (incf count (count-squares arr coord (1+ s)))))
    (setf (aoc:coord-aref arr coord) #\.)
    count))

(defun copy-map (map)
  (aoc:map-2d-array-values #'identity map))

(defun part1 (forest-map)
  (let ((count 0))
    (aoc:map-2d-array-values
     #'(lambda (c) (incf count c))
     (aoc:map-2d-array #'check-for-squares (copy-map forest-map)))
    count))

(5am:def-test part1 (:suite :aoc-2026-03)
    (5am:is (= 1 (part1 +example-1sq-1+)))
    (5am:is (= 1 (part1 +example-1sq-2+)))
    (5am:is (= 1 (part1 +example-1sq-3+)))
    (5am:is (= 1 (part1 +example-1sq-4+)))
    (5am:is (= 2 (part1 +example-2sq-1+)))
    (5am:is (= 2 (part1 +example-2sq-2+)))
    (5am:is (= 2 (part1 +example-2sq-3+)))
    (5am:is (= 2 (part1 +example-2sq-4+)))
    (5am:is (= 5 (part1 +example-5sq-1+)))
    (5am:is (= 30 (part1 +example-all-trees-5+)))
  (5am:is (= 322 (part1 +input+))))

(defun find-all-trees (map)
  (let ((tree-hash (make-hash-table)))
    (aoc:map-2d-array
     #'(lambda (arr row col)
         (when (tree-p (aref arr row col))
           (setf (gethash (complex row col) tree-hash) t)))
     map)
    tree-hash))

(defun make-square (trees p1 p2)
  (unless (= p1 p2)
    ;;      v = t2-t1, w = (-v_y,v_x)
    ;;      p3 = p1+w, p4 = p2+w
    (let* ((v (- p2 p1))
           (w (complex (* -1 (imagpart v)) (realpart v)))
           (p3 (+ p1 w))
           (p4 (+ p2 w)))
      (when (and (gethash p3 trees) (gethash p4 trees))
        (sort (list p1 p2 p3 p4)
              #'(lambda (c1 c2)
                  (if (= (realpart c1) (realpart c2))
                      (< (imagpart c1) (imagpart c2))
                      (< (realpart c1) (realpart c2)))))))))

(defun part2 (forest-map)
  "include rotated squares in the count"
  (let ((trees (find-all-trees forest-map))
        (found-squares (make-hash-table :test #'equal)))

    (maphash #'(lambda (k1 v) (declare (ignore v))
                 (maphash #'(lambda (k2 v) (declare (ignore v))
                              (let ((square (make-square trees k1 k2)))
                                (when square (setf (gethash (list square) found-squares) t))))
                          trees))

             trees)
    (hash-table-count found-squares)))

;; answer is between 925 and 3700...o

(5am:def-test part2 (:suite :aoc-2026-03)
  (5am:is (= 1 (part2 +example-1sq-1+)))
  (5am:is (= 1 (part2 +example-1sq-rot-1+)))
  (5am:is (= 1 (part2 +example-1sq-rot-2+)))
  (5am:is (= 1 (part2 +example-1sq-rot-3+)))
  (5am:is (= 6 (part2 +example-6sq-1+)))
  (5am:is (= 6 (part2 +example-6sq-rot-1+)))
  (5am:is (= 5 (part2 +example-1sq-4+)))
  (5am:is (= 196 (part2 +example-all-trees-7+)))
  (5am:is (= 1281 (part2 +input+))))
