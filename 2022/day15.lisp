(in-package #:advent-of-code-2022.day15)

;; Solution

(defun parse-input (input)
  (let (sensors)
   (re:do-register-groups (sx sy bx by)
       ("Sensor at x=(-?[0-9]+), y=(-?[0-9]+): closest beacon is at x=(-?[0-9]+), y=(-?[0-9]+)" input)
     (push (list :sensor (cons (parse-integer sx) (parse-integer sy))
                 :beacon (cons (parse-integer bx) (parse-integer by)))
           sensors))
    sensors))

(tr:defun-match* manhattan-distace (a b)
  (((cons ax ay) (cons bx by))
   (+ (abs (- ax bx))
      (abs (- ay by)))))

(defun manhattan-sphere-cut (center radius row)
  (loop
    :with h := (make-hash-table :test #'equal)
    :for d :from 0
    :for proj := (cons (+ (car center) d) row)
    :for proj* := (cons (- (car center) d) row)
    :while (<= (manhattan-distace center proj) radius)
    :do (setf (gethash proj h) t)
    :do (setf (gethash proj* h) t)
    :finally (return (a:hash-table-keys h))))

(defun disregard-beacons (h sensors)
  (loop
    :for sensor :in sensors
    :do (remhash (getf sensor :beacon) h)
    :finally (return h)))

(defun problem-1 (&key (input *input-part-1-test*) (row 10))
  (let ((sensors (parse-input input)))
    (loop
      :with h := (make-hash-table :test #'equal)
      :for (nil (sx . sy) nil (bx . by)) :in sensors
      :for cut := (manhattan-sphere-cut (cons sx sy)
                                        (manhattan-distace (cons sx sy)
                                                           (cons bx by))
                                        row)
      :do (loop
            :for p :in cut
            :do (setf (gethash p h) t))
      :finally (return (hash-table-count (disregard-beacons h sensors))))))

(defun problem-2 (&key (input *input-part-1-test*))
  nil)

;; Data

(defparameter *input-part-1-test*
  "Sensor at x=2, y=18: closest beacon is at x=-2, y=15
Sensor at x=9, y=16: closest beacon is at x=10, y=16
Sensor at x=13, y=2: closest beacon is at x=15, y=3
Sensor at x=12, y=14: closest beacon is at x=10, y=16
Sensor at x=10, y=20: closest beacon is at x=10, y=16
Sensor at x=14, y=17: closest beacon is at x=10, y=16
Sensor at x=8, y=7: closest beacon is at x=2, y=10
Sensor at x=2, y=0: closest beacon is at x=2, y=10
Sensor at x=0, y=11: closest beacon is at x=2, y=10
Sensor at x=20, y=14: closest beacon is at x=25, y=17
Sensor at x=17, y=20: closest beacon is at x=21, y=22
Sensor at x=16, y=7: closest beacon is at x=15, y=3
Sensor at x=14, y=3: closest beacon is at x=15, y=3
Sensor at x=20, y=1: closest beacon is at x=15, y=3")


(defparameter *input-part-2-test* *input-part-1-test*)

(defparameter *input*
  (u:get-problem-data 2022 15))
