(in-package #:advent-of-code-2026.day08)

(defun parse-input (input)
  (let ((lines (mapcar #'uiop:split-string (util:split-lines input))))
    (list :seed (a:lastcar (first lines))
          :start (parse-integer (a:lastcar (second lines)))
          :length (parse-integer (a:lastcar (third lines))))))

(defun generate-pass (seed length start &key return-full)
  (loop
    :with pass := seed
    :for n :from 0
    :for section := (subseq pass n (+ n n 1))
    :do (setf pass (concatenate 'string pass (reverse section)))
    :until (>= (length pass) (+ length start))
    :finally (return (if return-full
                         pass
                         (subseq pass (1- start) (+ start length -1))))))

(defun problem1 (&key (input *input-part-1-test*))
  (let ((parsed (parse-input input)))
    (generate-pass (getf parsed :seed)
                   (getf parsed :length)
                   (getf parsed :start))))

;; Naive approach obviously not working - too little memory
#+(or)
(defun problem2 (&key (input *input-part-1-test*))
  (let ((parsed (parse-input input)))
    (generate-pass (getf parsed :seed)
                   (getf parsed :length)
                   (+ 100000000000000 (getf parsed :start)))))

;; Try a more mathematical approach: track a target index back, all
;; the way to its index within the seed.
(defun sigma (n)
  "Sum integers from 1 to `N'."
  (/ (* n (+ 1 n)) 2))

(defun reverse-sigma (n)
  "Find the lowest K, such that ΣK is >= `N'."
  (ceiling (/ (+ -1 (sqrt (+ 1 (* 4 2 n)))) 2)))

(defun find-necessary-iterations (seed-length index)
  (reverse-sigma (- index seed-length -1)))

(defun original-index (i index seed-length)
  (let* ((iteration (find-necessary-iterations seed-length index))
         (iteration-end-index (+ seed-length (sigma iteration) -1))
         (new-index (+ iteration -1 (- iteration-end-index index))))
    (if (< new-index seed-length)
        new-index
        (original-index i new-index seed-length))))

(defun find-pass (seed length start)
  (loop
    :with pass := (make-string length)
    :for i :from 0 :below length
    :do (setf (aref pass i)
              (aref seed (original-index i (+ start i -1) (length seed))))
    :finally (return pass)))

(defun problem2 (&key (input *input-part-1-test*))
  (let ((parsed (parse-input input)))
    (find-pass (getf parsed :seed)
               (getf parsed :length)
               (+ 100000000000000 (getf parsed :start)))))

(defparameter *input-part-1-test*
  "Seed: abcde
Password start: 60
Password length: 8")

(defparameter *input-part-2-test*
  "")

(defparameter *input*
  (util:get-problem-data 2026 8))
