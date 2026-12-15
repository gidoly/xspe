;; sched-stop-world in the host mode (src/core/sched/host.lisp): program F of
;; spuhost.lisp (four PPU threads and three SPUs adding to one word of one
;; line) with a fourth SPU whose every turn, 50 of them, stops the world,
;; reads the word, waits 2 ms of host time, reads it again and lets the others
;; go on. While a stop holds, no other thread runs: the word never moves
;; between the two reads, and it still ends at 4N + 3M.
(in-package :sys.ps3.lv2)

(defvar *cpu* (make-ppu))
(declaim (type ppu *cpu*))

(declaim (type (unsigned-byte 32) *sw-slot* *sw-stops* *sw-moved*))
(defparameter *sw-slot* 99 "the stopper's slot")
(defparameter *sw-stops* 0 "stops done (the stopper's thread alone writes it)")
(defparameter *sw-moved* 0 "stops during which the word moved")
(defconstant sw-stops-max 50)

;; each SPU's slice: the stopper's turns stop the world instead of running it
(defun spu-exec-slice (slot cpu budget)
  (declare (type (unsigned-byte 32) slot) (type isa.spu:spu cpu) (type (unsigned-byte 64) budget))
  (if (and (= slot *sw-slot*) (< *sw-stops* sw-stops-max))
      (progn
        (sched-stop-world)
        (let ((a (mem-read 32 (+ prog-data #x100))) (t0 (host-sched-usec)))
          (declare (type (unsigned-byte 32) a) (type (unsigned-byte 64) t0))
          (loop (when (>= (- (host-sched-usec) t0) 2000) (return)))
          (unless (= a (mem-read 32 (+ prog-data #x100)))
            (setq *sw-moved* (+ *sw-moved* 1))))
        (setq *sw-stops* (+ *sw-stops* 1))
        (sched-resume-world)
        0)
      (isa.spu:spu-run cpu budget)))

(defun run-program-sw (cpu n m max)
  "program F (N increments a PPU thread, M an SPU) with the stopper -> the word"
  (declare (type ppu cpu) (type (unsigned-byte 32) n m) (type (unsigned-byte 64) max))
  (sched-program cpu (cas-label main-d))
  (dotimes (i (length *cas-prog*))
    (mem-write 32 (+ cas-org (* 4 i)) (aref *cas-prog* i)))
  (mem-write 32 (+ prog-data #x70) (cas-label worker-d))
  (mem-write 32 (+ prog-data #x100) 0)
  (mem-write 32 (+ prog-data #x104) n)
  (dotimes (k 3)
    (let ((slot (spu-alloc spu-owner-none 0)))
      (dotimes (i (length *spuf-prog*))
        (spu-ls-put32 slot (* 4 i) (aref *spuf-prog* i)))
      (spu-set-reg-word slot 3 #x1000)
      (spu-set-reg-word slot 4 (+ prog-data #x100))
      (spu-set-reg-word slot 5 m)
      (spu-set-reg-word slot 20 (+ #x5A000000 k))
      (spu-set-reg-word slot 21 (+ prog-data #x200 (* 16 k)))
      (spu-go slot 0)))
  ;; the stopper: its own program is one stop, run once its stops are done
  (let ((slot (spu-alloc spu-owner-none 0)))
    (spu-ls-put32 slot 0 (aref *spuh-call* 0))
    (setq *sw-slot* slot)
    (spu-go slot 0))
  (sched-run cpu max)
  (mem-read 32 (+ prog-data #x100)))

(define-entry main "main" ()
  (show-word "atomic count with three SPUs and a stopper" (run-program-sw *cpu* 20000 20000 100000000))
  (host-write-string "stops ") (host-write-udec *sw-stops*)
  (host-write-string ", the word moved during one: ") (host-write-udec *sw-moved*)
  (host-newline))
