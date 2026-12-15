;;;; ps3time.lisp - the PS3's time sources together on the deterministic scheduler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The clock (src/core/sched/table.lisp) and the time base (mftb,
;;;; src/sys/ps3/lv2/sched.lisp's ppu-timebase): a sleep never ends before
;;;; its time by the time base, and lv2's clocks keep pace with it. Beside a
;;;; thread that spins and yields every few instructions, so the clock is
;;;; seldom on a whole microsecond, the main thread sleeps 1 ms
;;;; (sys_timer_usleep) 16 times, each after a filler loop of another
;;;; length, reading mftb before and after. It counts the sleeps under 79800
;;;; ticks (1 ms of the Cell's 79.8 MHz) and keeps the shortest; around the
;;;; 16 it reads mftb, sys_time_get_system_time and
;;;; sys_time_get_current_time, which must agree within 500 parts in a
;;;; million.
(in-package :sys.ps3.lv2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *pt-asm*
    `(main-t
      (lis 30 4)
      (addi 3 30 #x60) (addi 4 30 #x70) (li 5 0) (li 6 1000) (lis 7 1) (li 8 1) (addi 9 30 #x90)
      ,@(hcall "sys_ppu_thread_create")
      (mftb 24 268)
      ,@(hcall "sys_time_get_system_time") (mr 25 3)
      (addi 3 30 #x140) (addi 4 30 #x148) ,@(syscall 145)
      (li 29 0) (li 28 0) (lis 27 #x7FFF)
      (lis 26 1) (ori 26 26 #x37B8)          ; 79800
      t-try
      (mulli 5 29 7) (addi 5 5 1)
      t-fill
      (addi 5 5 -1) (cmpwi 5 0) (bne t-fill)
      (mftb 20 268)
      (li 3 1000) ,@(syscall 141)
      (mftb 21 268)
      (subf 22 20 21)
      (cmpld 22 27) (bge t-longer) (mr 27 22)
      t-longer
      (cmpld 22 26) (bge t-late) (addi 28 28 1)
      t-late
      (addi 29 29 1) (cmpwi 29 16) (bne t-try)
      (mftb 23 268) (std 23 #x118 30)
      ,@(hcall "sys_time_get_system_time") (std 3 #x128 30)
      (addi 3 30 #x150) (addi 4 30 #x158) ,@(syscall 145)
      (std 28 #x100 30) (std 27 #x108 30) (std 24 #x110 30) (std 25 #x120 30)
      (li 5 1) (stw 5 #x50 30)
      (ld 3 #x60 30) (addi 4 30 #x68) ,@(syscall 44)
      (li 3 0) ,@(syscall 41)

      spinner
      (lis 30 4)
      p-loop
      (lwz 5 #x50 30) (cmpwi 5 0) (bne p-end)
      (li 6 3)
      p-turn
      (addi 6 6 -1) (cmpwi 6 0) (bne p-turn)
      ,@(syscall 43)
      (b p-loop)
      p-end
      (li 3 0) ,@(syscall 41))))

(defconstant pt-org #x30000)

(defmacro define-pt-program (name)
  `(define-words ,name ,(ppu-assemble *pt-asm* pt-org)))

(define-pt-program *pt-prog*)

(defmacro pt-label (label) (asm-label *pt-asm* label pt-org))

(defvar *cpu* (make-ppu))
(declaim (type ppu *cpu*))

(defun pt-word (offset) (mem-read 64 (+ prog-data offset)))

(defun pt-agree (ticks us)
  "1 when US microseconds and TICKS of the time base differ by at most 500
   parts in a million of the time base's"
  (declare (type (unsigned-byte 64) ticks us))
  (let ((a (* us +ppu-timebase-hz+)) (b (* ticks 1000000)))
    (declare (type (unsigned-byte 64) a b))
    (if (<= (* (if (> a b) (- a b) (- b a)) 1000000) (* b 500)) 1 0)))

(define-entry main "main" ()
  (sched-program *cpu* (pt-label main-t))
  (dotimes (i (length *pt-prog*))
    (mem-write 32 (+ pt-org (* 4 i)) (aref *pt-prog* i)))
  (mem-write 32 (+ prog-data #x70) (pt-label spinner))
  (sched-run *cpu* 100000000)
  (let* ((tb (- (pt-word #x118) (pt-word #x110))) (sys (- (pt-word #x128) (pt-word #x120)))
         (now (- (+ (* (pt-word #x150) 1000000) (floor (pt-word #x158) 1000))
                 (+ (* (pt-word #x140) 1000000) (floor (pt-word #x148) 1000)))))
    (declare (type (unsigned-byte 64) tb sys now))
    (host-write-string "sleeps of 1 ms that ended under 79800 ticks: ") (host-write-udec (pt-word #x100))
    (host-write-string " of 16, the shortest ") (host-write-udec (pt-word #x108)) (host-newline)
    (host-write-string "over the sleeps: mftb ") (host-write-udec tb)
    (host-write-string " ticks, sys_time_get_system_time ") (host-write-udec sys)
    (host-write-string " us, sys_time_get_current_time ") (host-write-udec now) (host-write-string " us")
    (host-newline)
    (host-write-string "each within 500 parts in a million of mftb: ")
    (host-write-udec (pt-agree tb sys)) (host-write-string " ") (host-write-udec (pt-agree tb now))
    (host-newline)))

#-ctil (main)
