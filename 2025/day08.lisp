(defpackage #:aoc-2025-08
  (:use :cl))

(in-package #:aoc-2025-08)

(aoc:def-today-suite*)

(defun parse-3d-coord (str)
  (mapcar #'parse-integer (aoc:split-string-on-char #\, str)))

(defun read-data (file)
  (aoc:read-data file :line-parser #'parse-3d-coord))

(defparameter +example+
  (read-data (aoc:today-data-pathname "example")))

(defparameter +input+
  (read-data (aoc:today-data-pathname)))

(defun square (x) (* x x))

(defun distance (c1 c2)
  (destructuring-bind ((x1 y1 z1) (x2 y2 z2)) (list c1 c2)
    (sqrt (+ (square (- x2 x1)) (square (- y2 y1)) (square (- z2 z1))))))

(defun compute-distances (junctions)
  "Computes the distances between every two junctions. The keys are (c1 c2). The
opposite direction (c2 c1) is *not* added, nor is an entry added if the two
junction boxes are at the same location.."
  (let ((distances (make-hash-table :test 'equal)))
    (dolist (c1 junctions distances)
      (dolist (c2 junctions)
        (unless (or (equal c1 c2)
                    (gethash (list c1 c2) distances)
                    (gethash (list c2 c1) distances))
          (let ((distance (distance c1 c2)))
            (setf (gethash (list c1 c2) distances) distance)))))))

(defun sorted-distances (distances-hash)
  "DISTANCES-HASH is (c1 c2) => distance, the result of this function is distance
=> (c1 c2) as a list of lists"
  (let ((distances (list)))
    (maphash #'(lambda (k v) (push (list v k) distances)) distances-hash)
    (sort distances #'< :key #'first)))

(defun find-junction-in-circuits (circuits junction)
  (maphash
   #'(lambda (k v) (when (member junction v :test #'equal)
                (return-from find-junction-in-circuits k)))
   circuits))

(defun circuit-info (circuits)
  (let ((counts (sort (mapcar #'length (alexandria:hash-table-values circuits)) #'>)))
    (list (remove 1 counts) (count 1 counts))))

(defun connect-junctions (circuits junctions)
  (destructuring-bind (distance (first-junction second-junction))
      junctions
    (cond ((and (gethash first-junction circuits)
                (not (gethash second-junction circuits)))
           ;; find where second-junction lives and add first-junction to it
           (let ((key (find-junction-in-circuits circuits second-junction)))
             (if key
                 (connect-junctions circuits (list distance (list key first-junction)))
                 (error "no key for ~A" second-junction))))

          ((and (not (gethash first-junction circuits))
                (gethash second-junction circuits))
           (connect-junctions circuits (list distance (list second-junction first-junction))))

          ((gethash first-junction circuits)
           (setf (gethash first-junction circuits)
                 (append (gethash first-junction circuits)
                         (gethash second-junction circuits)))
           (remhash second-junction circuits)))

    circuits))

(defun make-circuits-hash (junctions)
  (reduce #'(lambda (hash junction) (setf (gethash junction hash) (list junction)) hash)
          junctions
          :initial-value (make-hash-table :test 'equalp)))

(defun part1 (input &optional take-n)
  (when (not take-n) (error "must specify how many to take!"))
  (let* ((junction-distances (compute-distances input))
         (sorted-distances (sorted-distances junction-distances))
         (junctions-to-connect (subseq sorted-distances 0 take-n))
         (circuits (make-circuits-hash input)))
    (dolist (junctions junctions-to-connect)
      (connect-junctions circuits junctions))
    (values
     (aoc:product
      (subseq (sort (mapcar #'length (alexandria:hash-table-values circuits)) #'>)
              0 3))
     circuits)))

(5am:def-test part1 (:suite :aoc-2025-08)
  ;; (5am:is (= 40 (part1 +example+)))
  ;; (5am:is (= -1 (part1 +input+)))
  )

(defun part2 (input) (declare (ignore input)) 0)

(5am:def-test part2 (:suite :aoc-2025-08)
  (5am:skip ":aoc-2025-08.2 not implemented")
  ;; (5am:is (= -1 (part2 +example+)))
  ;; (5am:is (= -1 (part2 +input+)))
  )
