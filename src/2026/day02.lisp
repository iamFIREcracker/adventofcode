(defpackage :aoc/2026/02 #.cl-user::*aoc-use*)
(in-package :aoc/2026/02)


(defun read-robot-program (&optional (strings (uiop:read-file-lines #P"src/2026/day02.txt")))
  (first strings))


(defparameter *waypoints* "roygbv")

(defparameter *distances*
  (aprog1 (make-hash-table :test 'equal)
    (doeseq (i ch1 *waypoints*)
      (doseq (ch2 *waypoints*)
        (setf (gethash (cons ch1 ch2) it)
              (- (position ch2 (spr *waypoints* *waypoints*) :start (1+ i)) i))))))

(defun travel-distance (&optional (program (read-robot-program)))
  (let1 prev #\r
    (looping
      (doseq (next program)
        (sum! (gethash (cons prev next) *distances*))
        (setf prev next)))))


;; To have the robot travel the most, we need to position
;; the waypoints in _reverse_ order.
;;
;; All the reds first -- 6 steps each
;; Then all the violet -- 5 steps to the first, then 6 each
;; ...
(defun waypoint< (w1 w2)
  (< (position w1 "rvbgyo")
     (position w2 "rvbgyo")))

(defun massage-part2 (&optional (program (read-robot-program)))
  (sort (copy-seq program) #'waypoint<))


(define-solution (2026 02) (program read-robot-program)
  (values (travel-distance program)
          (travel-distance (massage-part2 program))))

(define-test (2026 02) (3582 5695))
