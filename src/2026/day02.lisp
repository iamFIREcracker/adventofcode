(defpackage :aoc/2026/02 #.cl-user::*aoc-use*)
(in-package :aoc/2026/02)


(defun read-robot-program ()
  (uiop:read-file-line #P"src/2026/day02.txt"))

(defparameter *ww* "roygbv")

(defparameter *dd*
  (prog1-let m (make-hash-table :test 'equal)
    (doeseq (i ch1 *ww*)
      (doseq (ch2 *ww*)
        (setf (gethash (cons ch1 ch2) m)
              (- (position ch2 (spr *ww* *ww*) :start (1+ i)) i))))))

(let1 prev #\r
  (looping
    (doseq (next (read-robot-program))
      (sum! (dbg (gethash (dbg (cons prev next)) *dd*)))
      (setf prev next))))
3611 ; too high
2147 ; too low

(frequencies (read-robot-program))
; ((#\v . 134) (#\r . 244) (#\o . 153) (#\y . 176) (#\b . 243))
(+ (* 244 6)
   (1- (* 134 6))
   (1- (* 243 6))
  (- (* 176 6) 2)
   (- (* 153 6) 1) )
