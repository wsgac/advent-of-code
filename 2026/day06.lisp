(in-package #:advent-of-code-2026.day06)

(defun parse-input (input)
  (loop
    :with h := (make-hash-table)
    :for line :in (util:split-lines input)
    :for (src . targets) := (util:parse-integers line :sep '(#\- #\,))
    :do (loop
          :for target :in targets
          :do (pushnew target (gethash src h))
              (pushnew src (gethash target h)))
    :finally (return h)))

(defun find-frame (diagram)
  (loop
    :with h := (make-hash-table)
    :for node :being :the :hash-key :in diagram
      :using (:hash-value nodes)
    :when (member (length nodes) '(2 3))
      :do (setf (gethash node h) t)
    :finally (return h)))

(defun mark-in-hash (h values-hash)
  (loop
    :for v :being :the :hash-keys :in values-hash
    :do (setf (gethash v h) t)
    :finally (return h)))

(defun inner (diagram current seen)
  "Given the total `DIAGRAM' of connectivity, a set of `SEEN' nodes, and
a hash of `CURRENT' layer, find the next layer inside."
  (loop
    :with h := (make-hash-table)
    :for curr :being :the :hash-keys :in current
    :for candidates := (gethash curr diagram)
    :do (loop
          :for candidate :in candidates
          :unless (gethash candidate seen)
            :do (setf (gethash candidate h) t)
                (setf (gethash candidate seen) t))
    :finally (return h)))

(defun problem1 (&key (input *input-part-1-test*))
  (let* ((diagram (parse-input input))
         (frame (find-frame diagram)))
   (loop
     :with seen := (mark-in-hash (make-hash-table) frame)
     :for next := (inner diagram frame seen) :then (inner diagram next seen)
     :until (= 1 (hash-table-count next))
     :finally (return (first (a:hash-table-keys next))))))

(defun distance (p1 p2)
  "Distance between `P1' and `P2' in the maximum metric."
  (max (abs (- (car p1) (car p2)))
       (abs (- (cdr p1) (cdr p2)))))

(defun problem2 (&key (input *input-part-1-test*))
  (declare (ignorable input))
  (loop
    :for x :from 1 :to 150
    :append (loop
          :for y :from 1 :to 150
          :when (and (= 35 (distance (cons x y) '(47 . 30)))
                     (= 12 (distance (cons x y) '(29 . 59)))
                     (= 39 (distance (cons x y) '(56 . 35))))
            :collect (cons x y))))

(defparameter *input-part-1-test*
  "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")

(defparameter *input-part-2-test*
  "")

(defparameter *input*
  (util:get-problem-data 2026 6))
