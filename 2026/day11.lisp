(in-package #:advent-of-code-2026.day11)

(defstruct instruction
  (op)
  (arg1)
  (arg2)
  (cond-op)
  (cond-arg2))

(defun parse-line (line)
  (let ((tokens (uiop:split-string line))
        (instr (make-instruction)))
    ;; Valid instructions can only have 5 or 9 tokens
    (assert (member (length tokens) '(5 9)))
    (assert (string= (first tokens) "acc"))
    (assert (string= (second tokens) "="))
    (assert (member (fourth tokens) '("+" "-") :test #'string=))
    (setf (instruction-op instr)
          (symbol-function (a:ensure-symbol (fourth tokens))))
    (setf (instruction-arg1 instr)
          (or (parse-integer (third tokens) :junk-allowed t)
              (a:ensure-symbol (string-upcase (third tokens)))))
    (setf (instruction-arg2 instr)
          (or (parse-integer (fifth tokens) :junk-allowed t)
              (a:ensure-symbol (string-upcase (fifth tokens)))))
    (when (string= "if" (sixth tokens))
      (setf (instruction-cond-op instr)
            (symbol-function (a:ensure-symbol (eighth tokens))))
      (setf (instruction-cond-arg2 instr)
            (parse-integer (ninth tokens))))
    instr))

(defun apply-instruction (acc instr)
  (with-slots (op arg1 arg2 cond-op cond-arg2) instr
   (when cond-op
     (unless (funcall cond-op acc cond-arg2)
       (return-from apply-instruction acc)))
    (funcall op
             (if (symbolp arg1) acc arg1)
             (if (symbolp arg2) acc arg2))))

(defun parse-input (input)
  (let* ((lines (u:split-lines input)))
    (mapcar #'parse-line lines)))

(defun run-program (init instructions)
  (reduce #'apply-instruction instructions :initial-value init))

(defun problem1 (&key (input *input-part-1-test*))
  (let ((instructions (parse-input input)))
    (run-program 2026 instructions)))

(defun complement-op (op)
  (ecase (nth-value 2 (function-lambda-expression op))
    (+ #'-)
    (- #'+)))

(defun reverse-instruction (acc instr)
  (with-slots (op arg1 arg2 cond-op cond-arg2) instr
    (if cond-op
        ;; Potentially, branch out
        (let ((reversed (ecase (nth-value 2 (function-lambda-expression op))
                          (+ (- acc arg2))
                          (- (- arg1 acc)))))
          (list* acc ; instruction not carried out
                 (when (funcall cond-op reversed cond-arg2)
                   (list reversed))))
        ;; Deterministically reverse op
        (list (ecase (nth-value 2 (function-lambda-expression op))
                (+ (- acc arg2))
                (- (- arg1 acc)))))))

(defun run-program-reverse (last-acc instructions)
  (loop
    :with accs := (list last-acc)
    :for inst :in instructions
    :do (setf accs (loop
                     :for acc :in accs
                     :append (reverse-instruction acc inst)))
    :finally (return accs)))

(defun sum-ranges (ranges)
  (loop
    :for (start . end) :in ranges
    :sum (- end start -1)))

(defun op-symbol (op)
  (and (functionp op)
   (nth-value 2 (function-lambda-expression op))))

(defun merge-ranges (ranges)
  (loop
    :with merged := nil
    :for (rs . re) :in (sort ranges #'< :key #'car)
    :if (and merged (<= rs (1+ (cdr (first merged)))))
      :do (setf (cdr (first merged)) (max re (cdr (first merged))))
    :else
      :do (push (cons rs re) merged)
    :finally (return (reverse merged))))

(defun adjust-ranges (ranges inst)
  (with-slots (op arg1 arg2 cond-op cond-arg2) inst
    (let ((upper (if (and cond-op (eql '< (op-symbol cond-op)))
                     (1- cond-arg2) most-positive-fixnum))
          (lower (if (and cond-op (eql '> (op-symbol cond-op)))
                     (1+ cond-arg2) most-negative-fixnum)))
      (loop
        :for (rs . re) :in ranges
        :for new-rs := (if (eql '+ (op-symbol op)) (- rs arg2) (- arg1 re)) 
        :for new-re := (if (eql '+ (op-symbol op)) (- re arg2) (- arg1 rs))
        :when (<= (max new-rs lower) (min new-re upper))
          :collect (cons (max new-rs lower) (min new-re upper))
            :into found
        :when (and (eql '< (op-symbol cond-op)) (<= (max rs cond-arg2) re))
          :collect (cons (max rs cond-arg2) re)
            :into found
        :when (and (eql '> (op-symbol cond-op)) (<= rs (min re cond-arg2)))
          :collect (cons rs (min re cond-arg2))
            :into found
        :finally (return (merge-ranges found))))))

(defun process-ranges-reverse (ranges instructions)
  (loop
    :with ranges := ranges
    :for inst :in instructions
    :do (setf ranges (adjust-ranges ranges inst))
    :finally (return ranges)))

(defun problem2 (&key (input *input-part-1-test*))
  ;; Brute force - NOPE!
  #+(or)
  (loop
    :with instructions := (parse-input input)
    :for location-id :from -100000 :to 100000
    :for result := (run-program location-id instructions)
    :count (= 2026 result))
  ;; Instruction reversal with branching - NOPE!
  #+(or)
  (let ((instructions (parse-input input)))
    (run-program-reverse 2026 (reverse instructions)))
  ;; Ranges - YUP!
  (let ((instructions (parse-input input))
        (ranges '((2026 . 2026))))
    (sum-ranges (process-ranges-reverse ranges (reverse instructions)))))

(defparameter *input-part-1-test*
  "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359")

(defparameter *input-part-2-test*
  "")

(defparameter *input*
  (util:get-problem-data 2026 11))
