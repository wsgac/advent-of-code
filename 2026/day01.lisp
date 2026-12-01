(in-package #:advent-of-code-2026.day01)

(defun parse-input (input)
  (util:parse-integers input :sep '(#\newline)))

(defun first-three (input sort-fn)
  "Collect a frequency histogram of numbers in INPUT. Sort them using
SORT-FN and get the first three elements (as an alist)."
  (loop
    :with h := (make-hash-table)
    :for id :in input
    :do (incf (gethash id h 0))
    :finally (let* ((alist (alexandria:hash-table-alist h))
                    (alist-sorted (sort alist sort-fn :key #'cdr)))
               (return (subseq alist-sorted 0 3)))))

(defun problem1 (&key (input *input-part-1-test*))
  (let ((input (parse-input input)))
    (reduce #'* (first-three input #'>) :key #'car)))

(defun problem2 (&key (input *input-part-1-test*))
  (let ((input (parse-input input)))
    (reduce #'* (first-three input #'<) :key #'car)))

(defparameter *input-part-1-test*
  "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76")

(defparameter *input-part-2-test* *input-part-1-test*)

(defparameter *input*
  (util:get-problem-data 2026 1))
