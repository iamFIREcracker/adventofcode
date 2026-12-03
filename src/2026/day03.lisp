(defpackage :aoc/2026/03 #.cl-user::*aoc-use*)
(in-package :aoc/2026/03)


(defun read-input (&optional (strings (uiop:read-file-lines #P"src/2026/day03.txt")))
  (let1 map (make-hash-table :test 'equal)
    (doeseq (i s strings)
      (doeseq (j ch s)
        (when (char= ch #\#)
          (setf (gethash (list i j) map) t))))
    (list map (length strings))))


(defun square-from (i1 j1 i2 j2)
  (let ((di (- i2 i1))
        (dj (- j2 j1)))
    (let ((i3 (+ i2 dj)) (j3 (- j2 di))
          (i4 (+ i1 dj)) (j4 (- j1 di)))
      (list i1 j1 i2 j2 i3 j3 i4 j4))))

(defun canonicalize (i1 j1 i2 j2 i3 j3 i4 j4)
  (flet ((point< (p1 p2)
           (destructuring-bind (i1 j1) p1
             (destructuring-bind (i2 j2) p2
               (or (< i1 i2)
                   (and (= i1 i2)
                        (< j1 j2)))))))
    (sort (list (list i1 j1) (list i2 j2) (list i3 j3) (list i4 j4)) #'point<)))


(defun count-squares (&optional
                      (input (read-input))
                      rotated?)
  (destructuring-bind (map side) input
    (let1 seen (make-hash-table :test 'equal)
      (dorangei (i1 0 side)
        (dorangei (j1 0 side)
          (when (gethash (list i1 j1) map)
            (dorangei (i2 i1 (if rotated? side i1))
              (dorangei (j2 j1 side)
                (unless (and (= i2 i1) (= j2 j1))
                  (when (gethash (list i2 j2) map)
                    (destructuring-bind (i3 j3 i4 j4) (cddddr (square-from i1 j1 i2 j2))
                      (when (and (gethash (list i3 j3) map)
                                 (gethash (list i4 j4) map))
                        (setf (gethash (canonicalize i1 j1 i2 j2 i3 j3 i4 j4) seen) t))))))))))
      (hash-table-count seen))))

(define-solution (2026 03) (input read-input)
  (values (count-squares input)
          (count-squares input t)))

(define-test (2026 03) (400 2228))
