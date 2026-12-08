(in-package #:advent-of-code-2026.day07)

(defun parse-row (row)
  (let* ((parts (uiop:split-string row :separator '(#\space #\,)))
         (point (a:make-keyword (first parts))))
    (cond
      ((string= "at" (third parts))
       (list :point point
             :type :at
             :x (parse-integer (fourth parts))
             :y (parse-integer (fifth parts))))
      ((string= "between" (third parts))
       (list :point point
             :type :between
             :point1 (a:make-keyword (fourth parts))
             :point2 (a:make-keyword (sixth parts))))
      (t
       (list :point point
             :type :relative
             :x (parse-integer (third parts))
             :y (parse-integer (fourth parts))
             :relative-to (a:make-keyword (sixth parts)))))))

(defun parse-input (input)
  (let ((rows (util:split-lines input)))
    (loop
      :with h := (make-hash-table)
      :for row :in rows
      :for parsed := (parse-row row)
      :do (pushnew parsed (gethash (getf parsed :point) h) :test #'equal)
      :finally (return h))))

(defun add-delta (relative-to delta)
  (cons (+ (car relative-to) (car delta))
        (+ (cdr relative-to) (cdr delta))))

(defun midpoint (p1 p2)
  (cons (truncate (+ (car p1) (car p2)) 2)
        (truncate (+ (cdr p1) (cdr p2)) 2)))

(defun track-until-absolute (hash target)
  "Track the position of `TARGET' using location info in `HASH' until
that position can be expressed solely in absolute terms."
  (let ((target-info-list (gethash target hash)))
    (loop
      :for info :in target-info-list
      :for next := (case (getf info :type)
                     (:at (cons (getf info :x)
                                (getf info :y)))
                     (:relative (add-delta (track-until-absolute hash (getf info :relative-to))
                                           (cons (getf info :x)
                                                 (getf info :y))))
                     (:between (midpoint (track-until-absolute hash (getf info :point1))
                                         (track-until-absolute hash (getf info :point2)))))
      :until next
      :finally (return next))))



(defun problem1 (&key (input *input-part-1-test*))
  (let ((locations (parse-input input)))
    (destructuring-bind (x . y)
        (track-until-absolute locations :shovel)
      (format nil "~a,~a" x y))))

(defun problem2 (&key (input *input-part-1-test*))
  (let ((locations (parse-input input)))
    (destructuring-bind (x . y)
        (track-until-absolute locations :x)
      (format nil "~a,~a" x y))))

(defparameter *input-part-1-test*
  "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B")

(defparameter *input-part-2-test*
  "")

(defparameter *input*
  (util:get-problem-data 2026 7))
