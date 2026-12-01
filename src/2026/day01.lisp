(defpackage :aoc/2026/01 #.cl-user::*aoc-use*)
(in-package :aoc/2026/01)


(defun read-container-ids (&optional (strings (uiop:read-file-lines #P"src/2026/day01.txt")))
  (mapcar #'parse-integer strings))


(define-solution (2026 01) (ids read-container-ids)
  (let1 ff (sort (frequencies ids) #'> :key #'cdr)
    (values (reduce #'* ff :key #'car :end 3)
            (reduce #'* (reverse ff) :key #'car :end 3))))

(define-test (2026 01) (609261609 136550880))
