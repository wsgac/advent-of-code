(in-package #:advent-of-code-2026.day02)

(defun color-to-rem (color-char)
  "Convert COLOR-CHAR into a numerical remainder for the indices occupied
by a given color."
  (ecase color-char
    (#\r 0)
    (#\o 1)
    (#\y 2)
    (#\g 3)
    (#\b 4)
    (#\v 5)))

(defun rem-to-color (remainder)
  (ecase remainder
    (0 #\r)
    (1 #\o)
    (2 #\y)
    (3 #\g)
    (4 #\b)
    (5 #\v)))

(defun parse-input (input)
  (loop
    :with h := (make-hash-table)
    :for c :across input
    :do (incf (gethash (color-to-rem c) h 0))
    :finally (return h)))

(defun next-index-with-rem (current-position target-remainder)
  "Given CURRENT-POSITION, figure out the next index resulting in a
remainder of TARGET-REMAINDER."
  (let ((current-rem (rem current-position 6)))
    (+ current-position (if (< current-rem target-remainder)
                            (- target-remainder current-rem)
                            (- target-remainder -6 current-rem))))
  #+(or)
  (loop
    :for pos :from (1+ current-position)
    :until (= (rem pos 6) target-remainder)
    :finally (return pos))
  )

#+(or)
(loop
  :for pos :from 0 :to 5
  :collect (loop
             :for target :from 0 :to 5
             :collect (next-index-with-rem pos target)))
;; => ((6 1 2 3 4 5) (6 7 2 3 4 5) (6 7 8 3 4 5) (6 7 8 9 4 5) (6 7 8 9 10 5)
;;  (6 7 8 9 10 11))

(defun problem1 (&key (input *input-part-1-test*))
  (loop
    :with pos := 0
    :for color :across input
    :do (setf pos (next-index-with-rem pos (color-to-rem color)))
    :finally (return pos)))

(defun next-furthest-move (pos moves)
  (loop
    :with r := (mod pos 6)
    :for i :from 0 :downto -5
    :for d := (mod (+ r i) 6)
    :for m := (gethash d moves)
    :when m
      :do (progn (decf (gethash d moves))
                 (when (zerop (gethash d moves))
                   (remhash d moves))
                 (return d))))

(defun problem2 (&key (input *input-part-1-test*))
  (loop
    :with moves := (parse-input input)
    :with pos := 0
    :for m := (next-furthest-move pos moves)
    :do (setf pos (next-index-with-rem pos m))
    :collect (rem-to-color m) :into rearranged
    :until (zerop (hash-table-count moves))
    :finally (return (problem1 :input (coerce rearranged 'string)))))

(defparameter *input-part-1-test*
  "roygbv")

(defparameter *input-part-2-test*
  "rybryb")

(defparameter *input*
  (util:get-problem-data 2026 2))
