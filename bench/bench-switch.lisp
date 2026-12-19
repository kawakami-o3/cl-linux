;;;; Switching cost when wasm_switch_to is implemented with threads + semaphores. The kernel has one CPU, so
;;;; exactly one thread runs at a time. The right to run is passed with semaphores.
;;;; sbcl --load bench-switch.lisp

(defpackage :switch-bench (:use :cl))
(in-package :switch-bench)

(defstruct task (sem (sb-thread:make-semaphore)) thread)

(defun ping-pong (n)
  "Pass the right to run back and forth n times between two tasks, and return the time per switch (ns)."
  (let* ((a (make-task)) (b (make-task))
         (done (sb-thread:make-semaphore)))
    (setf (task-thread b)
          (sb-thread:make-thread
           (lambda ()
             (dotimes (i n)
               (sb-thread:wait-on-semaphore (task-sem b))
               (sb-thread:signal-semaphore (task-sem a)))
             (sb-thread:signal-semaphore done))))
    (let ((t0 (get-internal-real-time)))
      (dotimes (i n)
        (sb-thread:signal-semaphore (task-sem b))
        (sb-thread:wait-on-semaphore (task-sem a)))
      (sb-thread:wait-on-semaphore done)
      (/ (* 1d9 (/ (- (get-internal-real-time) t0) internal-time-units-per-second))
         (* 2 n)))))

(defun many-tasks (ntasks rounds)
  "Pass the right to run around a ring of ntasks threads (an approximation for when the kernel has many
   tasks)."
  (let* ((tasks (loop repeat ntasks collect (make-task)))
         (ring (coerce tasks 'vector))
         (done (sb-thread:make-semaphore)))
    (loop for i from 0 below ntasks
          do (let ((i i))
               (setf (task-thread (aref ring i))
                     (sb-thread:make-thread
                      (lambda ()
                        (dotimes (r rounds)
                          (sb-thread:wait-on-semaphore (task-sem (aref ring i)))
                          (sb-thread:signal-semaphore (task-sem (aref ring (mod (1+ i) ntasks)))))
                        (sb-thread:signal-semaphore done))))))
    (let ((t0 (get-internal-real-time)))
      (sb-thread:signal-semaphore (task-sem (aref ring 0)))
      (dotimes (i ntasks) (sb-thread:wait-on-semaphore done))
      (/ (* 1d9 (/ (- (get-internal-real-time) t0) internal-time-units-per-second))
         (* ntasks rounds)))))

(defun deep (n) (if (zerop n) 0 (1+ (deep (1- n)))))

(format t "~&ping-pong: ~,0f ns/switch~%" (ping-pong 200000))
(format t "~&ring of 100 threads: ~,0f ns/switch~%" (many-tasks 100 2000))
(format t "~&thread stack: default control stack ~a bytes~%"
        (sb-ext:posix-getenv "SBCL_CONTROL_STACK"))
;; Check whether the per-thread control stack size can be changed (via sb-thread::*default-control-stack-size*,
;; etc.)
(format t "~&internal stack size var: ~a~%"
        (ignore-errors (symbol-value (find-symbol "THREAD-EPHEMERAL-P" :sb-thread))))
(let ((th (sb-thread:make-thread (lambda () (handler-case (deep 1000000) (sb-sys:interactive-interrupt () :int) (storage-condition () :exhausted))))))
  (format t "~&recursion 1e6 in thread: ~a~%" (sb-thread:join-thread th)))

;;; Spin approach: keep the number of the task holding the right to run in one word; waiters poll it. It
;;; avoids the OS scheduler, but uses CPU while waiting (one core per task).
(defstruct box (turn 0 :type sb-ext:word))

(defun spin-ping-pong (n)
  (let ((box (make-box)) (done (sb-thread:make-semaphore)))
    (declare (optimize speed))
    (sb-thread:make-thread
     (lambda ()
       (dotimes (i n)
         (loop until (= (sb-ext:atomic-incf (box-turn box) 0) 1) do (sb-ext:spin-loop-hint))
         (setf (box-turn box) 0)
         (sb-thread:barrier (:write)))
       (sb-thread:signal-semaphore done)))
    (let ((t0 (get-internal-real-time)))
      (dotimes (i n)
        (setf (box-turn box) 1)
        (sb-thread:barrier (:write))
        (loop until (= (sb-ext:atomic-incf (box-turn box) 0) 0) do (sb-ext:spin-loop-hint)))
      (sb-thread:wait-on-semaphore done)
      (/ (* 1d9 (/ (- (get-internal-real-time) t0) internal-time-units-per-second)) (* 2 n)))))

(format t "~&spin ping-pong: ~,0f ns/switch~%" (spin-ping-pong 1000000))
