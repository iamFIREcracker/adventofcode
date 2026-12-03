(defpackage :aoc/2026/03 #.cl-user::*aoc-use*)
(in-package :aoc/2026/03)


(defun read-map (&optional (strings (uiop:read-file-lines #P"src/2026/day03.txt")))
  (let1 map (make-hash-table :test 'equal)
    (doeseq (i s strings)
      (doeseq (j ch s)
        (when (char= ch #\#)
          (setf (gethash (list i j) map) t))))
    (list map (length strings))))

(destructuring-bind (map side) (read-map)
  (looping
    (dorangei (i 0 side)
      (dorangei (j 0 side)
        (when (gethash (list i j) map)
          (dorangei (j2 (1+ j) side)
            (count! (and (gethash (list i j2) map)
                         (gethash (list (+ i (- j2 j)) j) map)
                         (gethash (list (+ i (- j2 j)) j2) map)))))))))

(defun point< (p1 p2)
  (destructuring-bind (i1 j1) p1
    (destructuring-bind (i2 j2) p2
      (or (< i1 i2)
          (and (= i1 i2)
               (< j1 j2))))))

(defun canonicalize (i1 j1 i2 j2 i3 j3 i4 j4)
  (sort (list (list i1 j1) (list i2 j2) (list i3 j3) (list i4 j4)) #'point<))

(destructuring-bind (map side) (read-map)
  (let1 seen (make-hash-table :test 'equal)
    (dorangei (i 0 side)
      (dorangei (j 0 side)
        (when (gethash (list i j) map)
          (dorangei (i2 i side)
            (dorangei (j2 j side)
              (unless (and (= i2 i) (= j2 j))
                (when (gethash (list i2 j2) map)
                  (let ((di (- i2 i))
                        (dj (- j2 j)))
                    (let ((i3 (+ i2 dj)) (j3 (- j2 di))
                          (i4 (+ i dj)) (j4 (- j di)))
                      (when (and (gethash (list i3 j3) map)
                                 (gethash (list i4 j4) map))
                        (setf (gethash (canonicalize i j i2 j2 i3 j3 i4 j4) seen) t)))))))))))
    (hash-table-count seen)))
