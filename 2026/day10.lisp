(in-package #:advent-of-code-2026.day10)

(defun find-separator-columns (region)
  (destructuring-bind (rows cols)
      (array-dimensions region)
    (loop
      :for col :from 1 :below (1- cols)
      :when (loop
              :for row :from 1 :below (1- rows)
              :when (char/= #\# (aref region row col))
                :do (return nil)
              :finally (return t))
        :collect col)))

(defun extract-subregions (region separator-columns)
  (destructuring-bind (rows cols)
      (array-dimensions region)
    (loop
      :for left := 0 :then right
      :for right :in (append separator-columns (list (1- cols)))
      :collect (select:select region
                 (select:range 1 (1- rows))
                 (select:range (1+ left) right)))))

(defun annotate-subregion (subregion)
  (let (result)
      (u:array-loop (subregion (row col) :item el)
        (when (char= el #\@)
          (push (list row col) result)
          (push :robot result)
          (setf (aref subregion row col) #\.))
        (when (char= el #\S)
          (push (list row col) result)
          (push :shelter result)
          (setf (aref subregion row col) #\.)))
    (list* :subregion subregion result)))

(defun split-and-annotate (region)
  (let* ((separator-columns (find-separator-columns region))
         (subregions (extract-subregions region separator-columns))
         (annotated (mapcar #'annotate-subregion subregions)))
    annotated))

(defun neighbors (arr current &key collect-non-moves)
  (destructuring-bind (row col) current
    (loop
      :for (dr dc) :in '((0 1) (1 0) (0 -1) (-1 0))
      :for item := (ignore-errors (aref arr (+ row dr) (+ col dc)))
      :for item-available := (and item (char/= #\# item))
      :when (or collect-non-moves item-available)
        :collect (if (and collect-non-moves (not item-available))
                     (list row col)
                     (list (+ row dr) (+ col dc))))))

(defun a* (arr start end)
  (let* ((pq (make-instance 'util:priority-queue-list
                            :cmp #'< :key #'car))
         (came-from (make-hash-table :test #'equal))
         (cost-so-far (make-hash-table :test #'equal)))
    (setf (gethash start came-from) nil)
    (setf (gethash start cost-so-far) 0)
    (pq-push pq (list 0 start))
    (loop
      :while (not (pq-empty? pq))
      :for (curr-cost current) := (pq-pop pq)
      ;; :do (format t "~%Current: ~a" current)
      :when (equal current end)
        :do (return curr-cost)
      :do (loop
            :for neighbor :in (neighbors arr current)
            :for new-cost := (+ curr-cost 1)
            :when (or (not (gethash neighbor cost-so-far))
                      (< new-cost (gethash neighbor cost-so-far)))
              :do (progn
                    (setf (gethash neighbor cost-so-far) new-cost)
                    (pq-push pq (list new-cost ;(+ new-cost (manhattan neighbor end))
                                      neighbor))
                    (setf (gethash neighbor came-from) current))))))

(defun parse-input (input)
  (let* ((regions-raw (str:split "

" input))
         (regions (mapcar #'util:parse-string-into-array regions-raw)))
    (mapcar #'split-and-annotate regions)))

(defun shelter-robots (region &key parallel)
  (if parallel
      (loop
        :for subregion :in region
        :collect (getf subregion :subregion) :into arrays
        :collect (getf subregion :robot) :into robots
        :collect (getf subregion :shelter) :into shelters
        :finally (return (multi-a* arrays robots shelters)))
      (loop
        :for subregion :in region
        :sum (a* (getf subregion :subregion)
                 (getf subregion :robot)
                 (getf subregion :shelter)))))

(defun problem1 (&key (input *input-part-1-test*))
  (let ((regions (parse-input input)))
    (loop
      :for region :in regions
      :collect (shelter-robots region)
        :into instructions
      :finally (return (reduce #'* instructions)))))

(defun parallel-neighbors (arrs currents)
  (loop
    :for arr :in arrs
    :for current :in currents
    :collect (neighbors arr current :collect-non-moves t)
      :into n
    :finally (return (apply #'mapcar #'list n))))

(defun multi-a* (arrs starts ends)
  (let* ((pq (make-instance 'util:priority-queue-list
                            :cmp #'< :key #'car))
         (came-from (make-hash-table :test #'equal))
         (cost-so-far (make-hash-table :test #'equal)))
    (setf (gethash starts came-from) nil)
    (setf (gethash starts cost-so-far) 0)
    (pq-push pq (list 0 starts))
    (loop
      :while (not (pq-empty? pq))
      :for (curr-cost currents) := (pq-pop pq)
      ;; :do (format t "~%Current: ~a" current)
      :when (equal currents ends)
        :do (return curr-cost)
      :do (loop
            :for neighbors :in (parallel-neighbors arrs currents)
            :for new-cost := (+ curr-cost 1)
            :when (or (not (gethash neighbors cost-so-far))
                      (< new-cost (gethash neighbors cost-so-far)))
              :do (progn
                    (setf (gethash neighbors cost-so-far) new-cost)
                    (pq-push pq (list new-cost ;(+ new-cost (manhattan neighbor end))
                                      neighbors))
                    (setf (gethash neighbors came-from) currents))))))

(defun problem2 (&key (input *input-part-1-test*))
  (let ((regions (parse-input input)))
    (loop
      :for region :in regions
      :collect (shelter-robots region :parallel t)
        :into instructions
      :finally (return (reduce #'* instructions)))))

(defparameter *input-part-1-test*
  "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################")

(defparameter *input-part-2-test*
  "")

(defparameter *input*
  (util:get-problem-data 2026 10))
