;; an SPU and four PPU threads add to one word, after casprg.lisp: the PPU
;; threads of program D, N increments each with lwarx and stwcx., and an SPU
;; of the pool, M increments with getllar and putllc on the word's 128-byte
;; line, retrying a putllc that fails. The word must be 4N + M: in the
;; deterministic mode, and in the host mode (src/core/sched/host.lisp), where the
;; SPU runs on the run loop's thread while the PPU threads run on theirs, and
;; the reservation stores of the line take its stripe (the spu-cas and
;; ppc-cas switches, core's line-locked).
(in-package :sys.ps3.lv2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; r3 the LS buffer (0x1000), r4 the line's EA, r5 M; the word is the
  ;; first of the line, the preferred word of the quadword at r3
  (defparameter *spucas-asm*
    '(e-loop
      (wrch 16 3) (il 10 0) (wrch 17 10) (wrch 18 4) (il 11 #xD0) (wrch 21 11) (rdch 12 27)   ; getllar
      (lqd 7 0 3) (il 8 1) (fsmbi 9 #xF000) (and 8 8 9) (a 7 7 8) (stqd 7 0 3)               ; word + 1
      (wrch 16 3) (wrch 17 10) (wrch 18 4) (il 11 #xB4) (wrch 21 11) (rdch 12 27)            ; putllc
      (brnz 12 e-loop)                                                                     ; lost: again
      (ai 5 5 -1) (brnz 5 e-loop)
      (stop #x2001)))

  (defun spucas-sym (x)
    (if (and (symbolp x) x (not (keywordp x))) (intern (symbol-name x) :isa.spu) x)))

(defmacro define-spucas-program (name)
  `(define-words ,name ,(isa.spu:spu-assemble
                         (mapcar (lambda (x) (if (consp x) (mapcar #'spucas-sym x) (spucas-sym x))) *spucas-asm*))))

(define-spucas-program *spucas-prog*)

(defun run-program-e (cpu n m max)
  "program D with N increments a PPU thread and an SPU adding M, run for at
   most MAX instructions -> the word"
  (declare (type ppu cpu) (type (unsigned-byte 32) n m) (type (unsigned-byte 64) max))
  (sched-program cpu (cas-label main-d))
  (dotimes (i (length *cas-prog*))
    (mem-write 32 (+ cas-org (* 4 i)) (aref *cas-prog* i)))
  (mem-write 32 (+ prog-data #x70) (cas-label worker-d))
  (mem-write 32 (+ prog-data #x100) 0)
  (mem-write 32 (+ prog-data #x104) n)
  (let ((slot (spu-alloc spu-owner-none 0)))
    (dotimes (i (length *spucas-prog*))
      (spu-ls-put32 slot (* 4 i) (aref *spucas-prog* i)))
    (spu-set-reg-word slot 3 #x1000)
    (spu-set-reg-word slot 4 (+ prog-data #x100))
    (spu-set-reg-word slot 5 m)
    (spu-go slot 0))
  (sched-run cpu max)
  (mem-read 32 (+ prog-data #x100)))
