;;;; nnhookthr.lisp - hook-block-resume and *hook-resume* / *hook-save* past thread slot 63.
(in-package :os.horizon.nn)

(defun check-eq (what got want)
  (format t "~A: ~:[FAIL (~S /= ~S)~;ok~]~%" what (equal got want) got want))

(kernel-reset)
(hook-install)

(check-eq "*hook-resume* capacity equals thread-max" (length *hook-resume*) thread-max)
(check-eq "*hook-save* capacity equals 8 * thread-max" (length *hook-save*) (* thread-max 8))

(dolist (slot (list 64 (- thread-max 1)))
  (let ((cpu (aref *k-cpu* slot))
        (addr (+ #x10000000 (* slot #x10))))
    (setf (aref *thr-state* slot) thread-ready
          *thr-current* slot
          *hook-site* 5)
    (dotimes (i 8) (setf (aref (a64-x cpu) i) (+ #x1000 (* slot #x10) i)))
    (hook-block-resume cpu wait-addr addr 0)
    (check-eq (format nil "slot ~D resume site saved" slot) (aref *hook-resume* slot) 6)
    (check-eq (format nil "slot ~D wait state" slot) (aref *thr-state* slot) thread-waiting)
    (check-eq (format nil "slot ~D x0..x7 saved" slot)
              (loop for i below 8 collect (aref *hook-save* (+ (* slot 8) i)))
              (loop for i below 8 collect (+ #x1000 (* slot #x10) i)))))

(hook-install)
(check-eq "hook-install clears high *hook-resume* slots"
          (list (aref *hook-resume* 64) (aref *hook-resume* (- thread-max 1)))
          '(0 0))

;; Per-slot hook state save/restore across unlocked sched_lock regions
(setq *hook-depth* 1 *hook-on-kcpu* 1 *hook-site* 42 *hook-resumed* 0 *hook-woke* 7 *hook-pc-set* 0)
(hook-suspend-save 0)
(check-eq "hook-suspend-save zeroes active globals"
          (list *hook-depth* *hook-on-kcpu* *hook-site* *hook-resumed* *hook-woke* *hook-pc-set*)
          '(0 0 0 0 0 0))
(setq *hook-depth* 2 *hook-on-kcpu* 0 *hook-site* 99 *hook-resumed* 1 *hook-woke* 3 *hook-pc-set* 1)
(hook-suspend-save 64)
(hook-suspend-restore 0)
(check-eq "hook-suspend-restore restores slot 0 across interleaved slot 64"
          (list *hook-depth* *hook-on-kcpu* *hook-site* *hook-resumed* *hook-woke* *hook-pc-set*)
          '(1 1 42 0 7 0))
(hook-suspend-restore 64)
(check-eq "hook-suspend-restore restores slot 64"
          (list *hook-depth* *hook-on-kcpu* *hook-site* *hook-resumed* *hook-woke* *hook-pc-set*)
          '(2 0 99 1 3 1))
