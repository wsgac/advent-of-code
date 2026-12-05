(in-package #:advent-of-code-2026.day05)

(defun raw-button-to-fn (raw)
  (let ((text (subseq raw 1 (1- (length raw)))))
    (cond
      ((char= #\* (aref text 0))
       (lambda (n)
         (* n (parse-integer (subseq text 1)))))
      ((char= #\/ (aref text 0))
       (lambda (n)
         (truncate n (parse-integer (subseq text 1)))))
      ((string= "oct" text)
       (lambda (n)
         (parse-integer (write-to-string n :base 8))))
      ((string= "bksp" text)
       (lambda (n)
         (truncate n 10)))
      ((search "->" text)
       (lambda (n)
         (let ((old (aref text 0))
               (new (aref text 3)))
           (parse-integer (substitute new old (write-to-string n))))))
      ((parse-integer text :junk-allowed t)
       (lambda (n)
         (+ (* 10 n) (parse-integer text)))))))

(defun parse-input (input)
  (let ((raw-buttons (uiop:split-string input)))
    (loop
      :for raw :in raw-buttons
      :collect (raw-button-to-fn raw))))

(defun run-combination (combination &key capped)
  (reduce (lambda (acc fn)
            (let ((val (funcall fn acc)))
              (if capped
                  (if (> val 9999) acc val)
                  val)))
          combination :initial-value 0))

(defun at-most-3 (buttons)
  (let ((bs (cons nil (mapcar #'list buttons))))
    (loop
      :for b1 :in bs
      :append (loop
                :for b2 :in bs
                :append (loop
                          :for b3 :in bs
                          :collect (append b1 b2 b3))))))



(defun problem1 (&key (input *input-part-1-test*))
  (let* ((buttons (parse-input input))
         (at-most-3 (at-most-3 buttons)))
    (loop
      :for combination :in at-most-3
      :collect (run-combination combination) :into numbers
      :finally (return numbers #+(or) (reduce #'+ (remove-duplicates numbers))))))

#+or
(defun all-combinations (buttons)
  (if (null buttons)
      '(nil)
      (let ((first (first buttons))
            (sub-combinations (all-combinations (rest buttons))))
        (append (or (mapcar (lambda (x) (cons first x))
                            sub-combinations)
                    (list first))
                sub-combinations))))

(defun at-most-n (buttons n)
  (let ((bs (cons nil (mapcar #'list buttons))))
    (if (= 1 n)
        bs
        (loop
          :for b :in bs
          :append (loop
                    :for bb :in (at-most-n buttons (1- n))
                    :collect (append b bb))))))

(defun problem2 (&key (input *input-part-1-test*))
  ;; DFS
  (let* ((buttons (parse-input input)))
    (loop
      :with seen := (a:alist-hash-table '((0 . t)))
      :with next := (make-hash-table)
      :for new := (a:alist-hash-table '((0 . t))) :then next
      :while (plusp (hash-table-count new))
      :do (loop
            :initially (setf next (make-hash-table))
            :for n :being :the :hash-keys :in new
            :do (loop
                  :for b :in buttons
                  :for val := (funcall b n)
                  :when (and (<= val 9999)
                             (not (gethash val seen)))
                    :do (setf (gethash val seen) t)
                    :and :do (setf (gethash val next) t))
            :finally (setf new next))
      :finally (return (reduce #'+ (a:hash-table-keys seen))))))

(defparameter *input-part-1-test*
  "[9] [*9] [/2] [1->9] [oct] [bksp]")

(defparameter *input-part-2-test*
  "")

(defparameter *input*
  (util:get-problem-data 2026 5))
