(in-package #:advent-of-code-2026.day03)

(defun parse-input (input)
  (util:parse-string-into-array input))

(defun tl-corner-count (arr row col)
  "Determine whether ROW and COL mark the top-left corner of a square
inside ARR. Count the number of all such squares."
  (destructuring-bind (rows cols)
      (array-dimensions arr)
    (if (or (= row (1- rows))
            (= col (1- cols)))
        0
        (loop
          :for i :from 1 :below (min (- rows row) (- cols col))
          :count (and (char= #\# (aref arr (+ row i) col))
                      (char= #\# (aref arr row (+ col i)))
                      (char= #\# (aref arr (+ row i) (+ col i))))))))

(defun tl-rotated-corner-count (arr row col)
  "Check whether the element (ROW, COL) in ARR is the top-left or top
corner of a potentially rotated square."
  (destructuring-bind (rows cols)
      (array-dimensions arr)
    (if (or (= row (1- rows))
            (= col (1- cols)))
        0
        (loop
          :for r :from 0 :below (- rows row)
          :sum (loop
                 :for c :from 1 :below (- cols col)
                 :count (ignore-errors
                         (and (char= #\# (aref arr (+ row r) (+ col c)))
                              (char= #\# (aref arr (+ row c) (- col r)))
                              (char= #\# (aref arr (+ row r c) (+ col c (- r)))))))))))

(defun find-corner-candidates (arr)
  "Find all top-left corner candidates in ARR."
  (let (candidates)
   (util:array-loop (arr (row col) :item el)
     (when (char= #\# el)
       (push (list row col) candidates)))
    candidates))

(defun problem1 (&key (input *input-part-1-test*))
  (let* ((arr (parse-input input))
         (candidates (find-corner-candidates arr)))
    (loop
      :for (row col) :in candidates
      :sum (tl-corner-count arr row col))))

(defun problem2 (&key (input *input-part-1-test*))
  (let* ((arr (parse-input input))
         (candidates (find-corner-candidates arr)))
    (loop
      :for (row col) :in candidates
      :sum (tl-rotated-corner-count arr row col))))

(defparameter *input-part-1-test*
  "#...#
.....
.....
.....
#...#")

(defparameter *input-part-2-test*
  "")

(defparameter *input*
  (util:get-problem-data 2026 3))
