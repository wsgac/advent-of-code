(in-package #:advent-of-code-2026.day04)

(defun parse-input (input)
  (util:parse-string-into-list input))

(defun producible? (row n)
  (flet ((consistent? (&rest items)
           (let ((set (remove-duplicates items)))
             (or (= 1 (length set))
                 (and (= 2 (length set))
                      (member #\? set))))))
   (let ((groups (util:list->groups row n :pad t :padding-value #\?)))
     (apply #'every #'consistent? groups))))

(defun minimum-instructions (row)
  (loop
    :for n :from 1 :to (length row)
    :when (producible? row n)
      :return n))

(defun problem1 (&key (input *input-part-1-test*))
  (loop
    :for row :in (parse-input input)
    :sum (minimum-instructions row)))

(defun parse-input2 (input)
  (coerce (remove #\newline input) 'list))

(defun problem2 (&key (input *input-part-1-test*))
  (minimum-instructions (parse-input2 input)))

(defparameter *input-part-1-test*
  "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???")

(defparameter *input-part-2-test*
  "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r")

(defparameter *input*
  (util:get-problem-data 2026 4))
