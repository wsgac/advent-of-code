(in-package #:advent-of-code-2026.day09)

(defun parse-input (input)
  (util:parse-string-into-array input))

(defun component->time (component)
  (case component
    (#\| 2)
    (#\- 3)
    (#\F 5)
    (#\7 7)
    (#\L 11)
    (#\J 13)
    (t 0)))

(defun right-reaching? (char &key hard)
  (member char (list* #\F #\L #\- (unless hard '(#\.)))))

(defun left-reaching? (char &key hard)
  (member char (list* #\7 #\J #\- (unless hard '(#\.)))))

(defun bottom-reaching? (char &key hard)
  (member char (list* #\F #\7 #\| (unless hard '(#\.)))))

(defun top-reaching? (char &key hard)
  (member char (list* #\L #\J #\| (unless hard '(#\.)))))

(defun occupant (array row col)
  (handler-case (aref array row col)
    (sb-int:invalid-array-index-error () nil)))

(defun dot? (item)
  (and (characterp item)
       (char= item #\.)))

(defun identify-corner (array row col)
  "Check whether the point at `ROW' and `COL' is a corner and if so,
identify the corner type by returning the associated character."
  (flet ((occupant (row col)
           (handler-case (aref array row col)
             (sb-int:invalid-array-index-error () t))))
    (let ((top (occupant (1- row) col))
          (bottom (occupant (1+ row) col))
          (right (occupant row (1+ col)))
          (left (occupant row (1- col))))
      ;; (print (list :top top :bottom bottom :left left :right right))
      (when (char= #\. (aref array row col))
        (cond
          ((and (not (bottom-reaching? top))
                (not (right-reaching? left))
                (top-reaching? bottom)
                (left-reaching? right))
           #\F)
          ((and (not (bottom-reaching? top))
                (not (left-reaching? right))
                (top-reaching? bottom)
                (right-reaching? left))
           #\7)
          ((and (not (top-reaching? bottom))
                (not (right-reaching? left))
                (bottom-reaching? top)
                (left-reaching? right))
           #\L)
          ((and (not (top-reaching? bottom))
                (not (left-reaching? right))
                (bottom-reaching? top)
                (right-reaching? left))
           #\J))))))

(defun find-stretches (array)
  (flet ((not-empty? (item)
           (not (and (characterp item)
                     (char= #\. item)))))
    (let ((visited (make-hash-table :test #'equal))
          stretches)
      (util:array-loop (array (row col) :item el)
        (when (and (char= #\. el)
                   (not (gethash (cons row col) visited)))
          ;; vertical
          (loop
            :for r :from row
            :until (not-empty? (occupant array (1+ r) col))
            :finally (push (cons (cons row col)
                                 (cons r col))
                           stretches))
          ;; horizontal
          (loop
            :for c :from col
            :until (not-empty? (occupant array row (1+ c)))
            :finally (push (cons (cons row col)
                                 (cons row c))
                           stretches))))
      stretches)))

(defun no-reachers (array start end anchor &key vertical)
  (loop
    :for i :from start :to end
    :for item := (if vertical
                     (aref array i anchor)
                     (aref array anchor i))
    :do (unless (if vertical
                    (and (not (right-reaching? (occupant array i (1- anchor)) :hard t))
                         (not (left-reaching? (occupant array i (1+ anchor)) :hard t)))
                    (and (not (top-reaching? (occupant array (1+ anchor) i) :hard t))
                         (not (bottom-reaching? (occupant array (1- anchor) i) :hard t))))
          (return-from no-reachers nil))
    :finally (return t)))

(defun fill-stretch (array stretch)
  (destructuring-bind ((s-row . s-col) . (e-row . e-col))
      stretch
    (let (;; start
          (top (occupant array (1- s-row) s-col))
          (left (occupant array s-row (1- s-col)))
          ;; end
          (bottom (occupant array (1+ e-row) e-col))
          (right (occupant array e-row (1+ e-col))))
     (cond
       ((and (bottom-reaching? top :hard t)
             (top-reaching? bottom :hard t)
             (no-reachers array s-row e-row s-col :vertical t))
        ;; vertical
        (loop
          :for row :from s-row :to e-row
          :do (setf (aref array row s-col) #\|)))
       ((and (right-reaching? left :hard t)
             (left-reaching? right :hard t)
             (no-reachers array s-col e-col s-row :vertical nil))
        ;; horizontal
        (loop
          :for col :from s-col :to e-col
          :do (setf (aref array s-row col) #\-)))))))

(defun fill-traces (array)
  (loop
    :for stretch :in (find-stretches array)
    :do (fill-stretch array stretch)
    :finally (return array)))

(defun identify-all-corners-and-traces (array)
  (destructuring-bind (rows cols)
      (array-dimensions array)
    (loop
      :for added := 0
      :do (loop
            :for row :from 0 :below rows
            :append (loop
                       :for col :from 0 :below cols
                       :for corner := (identify-corner array row col)
                       :when corner
                         :collect (list row col corner)
                         :and :do (incf added))
              :into changes
            :finally (progn
                       (format t "~%Changes: ~a" changes)
                      (loop
                        :for (row col corner) :in changes
                        :do (setf (aref array row col) corner))))

          
      :do (fill-traces array)
      :until (zerop added)
      :finally (return array))))

(defun position-factor (row col)
  (+ 1 row (* 1000 col)))

(defun measure-time (array)
  (let ((total 0))
   (u:array-loop (array (row col) :item el)
     (incf total (* (component->time el)
                    (position-factor row col))))
    total))

(defun problem1 (&key (input *input-part-1-test*))
  (let* ((parsed (parse-input input))
         (filled (identify-all-corners-and-traces parsed)))
    filled))

(defun problem2 (&key (input *input-part-1-test*))
  nil)

(defparameter *input-part-1-test*
  "...#..
......
F...F.
L..7..
......
...#..")

(defparameter *input-part-2-test*
  "")

(defparameter *input*
  (util:get-problem-data 2026 9))
