(defpackage :aoc/2018/12 #.cl-user::*aoc-use*)
(in-package :aoc/2018/12)


(defun parse-input (data)
  (list (parse-pots (first data)) (parse-notes (cddr data))))

(defun parse-pots (string)
  (let ((pots (make-hset nil)))
    (loop :for i :from 0
          :for ch :across (subseq string 15)
          :when (eq ch #\#) :do (hset-add i pots))
    pots))

(defun parse-notes (data)
  (let ((notes (make-hset nil :test 'equal)))
    (loop :for string :in data
          :for from = (subseq string 0 5) :for to = (char string 9)
          :when (eq to #\#) :do (hset-add from notes))
    notes))

(defun pots (input) (first input))
(defun notes (input) (second input))


(defun part1 (input iterations)
  (destructuring-bind (pots notes) input
    (dotimes (i iterations)
      (setf pots (pots-next pots notes)))
    (sum-plant-positions pots)))

(defun pots-next (pots notes)
  (let ((next (make-hash-table))
        (min (find-min (hset-values pots)))
        (max (find-max (hset-values pots))))
    (loop :for i :from (- min 4) :to (+ max 4)
          :for key = (surrounding-pots pots i)
          :when (hset-contains-p key notes) :do (hset-add i next))
    next))

(defun surrounding-pots (pots i)
  (let ((string (make-string 5 :initial-element #\.)))
    (loop :for j :from (- i 2) :to (+ i 2)
          :for k :from 0
          :when (hset-contains-p j pots)
          :do (setf (char string k) #\#))
    string))

(defun sum-plant-positions (pots)
  (loop :for i :being :the :hash-keys :of pots :sum i))


(defun normalized-pots-string (pots)
  "Render POTS, from the minimum to the maximum plant position, as a string of
`#` (plant) and `.` (empty) characters."
  (let* ((min (find-min (hset-values pots)))
         (max (find-max (hset-values pots)))
         (string (make-string (1+ (- max min)) :initial-element #\.)))
    (loop :for i :being :the :hash-keys :of pots
          :do (setf (char string (- i min)) #\#))
    string))

(defun part2 (input iterations)
  (let ((pots (pots input))
        (notes (notes input)))
    (destructuring-bind (start length index)
        (looping
          (loop (cycle! (normalized-pots-string pots))
                (setf pots (pots-next pots notes))))
      (declare (ignore start))
      (assert (= length 1))
      (let* ((base (sum-plant-positions pots))
             (increment (- (sum-plant-positions (pots-next pots notes)) base)))
        (+ base (* increment (- iterations index)))))))


(define-solution (2018 12) (input parse-input)
  (values (part1 input 20) (part2 input 50000000000)))

(define-test (2018 12) (4386 5450000001166))
