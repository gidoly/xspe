;; SPUs beside PPU threads in the host mode, after spucas.lisp: each SPU of
;; the pool on a host thread of its own (spu.lisp, "The host mode").
;;   F  three SPUs and the four PPU threads of program D add to one word of
;;      one line, the SPUs with getllar and putllc, M each, then each SPU
;;      puts its mark in a quadword of its own by DMA. The word must be
;;      4N + 3M and every mark there.
;;   H  a PPU thread and a SPURS task (spurs.lisp) in turn, K times: the
;;      thread signals the task (_cellSpursSendSignal), the task, parked in
;;      its WAIT_SIGNAL call, goes on (spu-go wakes its host thread), counts,
;;      puts the count by DMA and waits again; the thread waits for the count
;;      before its next signal. The count must be K, the task gone (EXIT).
;;   W  F with a watch (watch.lisp) on 4 bytes. On SPU 0's mark alone: one
;;      line, by SPU 0. On one word where SPUs 1 and 2 both put their marks:
;;      two lines in the order the run took, each by the SPU whose mark it
;;      shows (the host mode's check holds the machine lock with the SPU's
;;      instruction, so no other check names another writer).
;;   G  the three SPUs of F add M each to a job guard's count while a PPU
;;      thread takes N from it through cellSpursJobGuardNotify, whose
;;      read-modify-write takes the line's stripe (spu-shared-line), then
;;      waits for the marks. The count must be N + 1 - N + 3M: one write
;;      landing between a putllc's check and its store loses a step.
;;   L  an SPU takes the reservation of a line (getllar), finds the line's
;;      word as it last saw it and waits on SPU_RdEventStat for the
;;      reservation to be lost, with nothing else to wake it; a PPU thread
;;      sleeps half a millisecond, stores the next count in the line with a
;;      plain store, and waits for the SPU to put that count back by DMA, K
;;      times. The SPU's count must be K: each store ends the SPU's wait.
(in-package :sys.ps3.lv2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; r3 the LS buffer (0x1000), r4 the line's EA, r5 M, r20 the mark, r21 its EA
  (defparameter *spuf-asm*
    '(f-loop
      (wrch 16 3) (il 10 0) (wrch 17 10) (wrch 18 4) (il 11 #xD0) (wrch 21 11) (rdch 12 27)   ; getllar
      (lqd 7 0 3) (il 8 1) (fsmbi 9 #xF000) (and 8 8 9) (a 7 7 8) (stqd 7 0 3)               ; word + 1
      (wrch 16 3) (wrch 17 10) (wrch 18 4) (il 11 #xB4) (wrch 21 11) (rdch 12 27)            ; putllc
      (brnz 12 f-loop)                                                                     ; lost: again
      (ai 5 5 -1) (brnz 5 f-loop)
      ;; the mark: 16 bytes from LS 0x2000 to r21, tag 0, waited for
      (ila 22 #x2000) (stqd 20 0 22) (wrch 16 22) (il 23 0) (wrch 17 23) (wrch 18 21)
      (il 23 16) (wrch 19 23) (il 23 0) (wrch 20 23) (il 23 #x20) (wrch 21 23)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)
      (stop #x2003)))

  ;; the task: r21 the count's EA, r22 K; its system calls through LS 0xA70
  (defparameter *spuh-asm*
    '(h-top
      (il 3 2) (ila 70 #xA70) (bisl 0 70)                                                  ; WAIT_SIGNAL
      (ai 20 20 1)
      (ila 22 #x2000) (stqd 20 0 22) (wrch 16 22) (il 23 0) (wrch 17 23) (wrch 18 21)
      (il 23 16) (wrch 19 23) (il 23 0) (wrch 20 23) (il 23 #x20) (wrch 21 23)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)
      (ai 22 22 -1) (brnz 22 h-top)
      (il 3 0) (ila 70 #xA70) (bisl 0 70)))                                                ; EXIT

  (defun hcall-in (module name)
    "call MODULE's NAME through its HLE thunk (clobbers r0, ctr, lr)"
    (let ((a (hle-thunk-address (hfn-index (find-hle-fn module name)))))
      `((lis 0 ,(ash a -16)) (ori 0 0 ,(logand a #xFFFF)) (mtctr 0) (bctrl))))

  ;; the PPU side of H: r30 the data, r28 K, r27 the signals sent
  (defparameter *ppuh-asm*
    `(main-h
      (lis 30 4) (lwz 28 #x300 30) (li 27 0)
      h-loop
      (lwz 3 #x304 30) (li 4 0) ,@(hcall-in "cellSpurs" "_cellSpursSendSignal")
      (stw 3 #x308 30)
      (addi 27 27 1)
      h-wait
      (lwz 5 #x310 30) (cmpw 5 27) (beq h-next)
      ,@(syscall 43)
      (b h-wait)
      h-next
      (cmpw 27 28) (bne h-loop)
      (li 3 0) ,@(syscall 41)))

  ;; the PPU side of G: r30 the data, r28 N, r27 the notifies made
  (defparameter *ppug-asm*
    `(main-g
      (lis 30 4) (lwz 28 #x380 30) (li 27 0)
      g-loop
      (addi 3 30 #x400) ,@(hcall-in "cellSpurs" "cellSpursJobGuardNotify")
      (addi 27 27 1) (cmpw 27 28) (bne g-loop)
      g-wait
      (lwz 5 #x200 30) (cmpwi 5 0) (beq g-yield)
      (lwz 5 #x210 30) (cmpwi 5 0) (beq g-yield)
      (lwz 5 #x220 30) (cmpwi 5 0) (bne g-done)
      g-yield
      ,@(syscall 43) (b g-wait)
      g-done
      (li 3 0) ,@(syscall 41)))

  ;; r3 the LS buffer (0x1000), r4 the line's EA, r5 K, r6 the count last seen, r21 where its count goes
  (defparameter *spul-asm*
    '((il 6 0)
      l-top
      (wrch 16 3) (il 10 0) (wrch 17 10) (wrch 18 4) (il 11 #xD0) (wrch 21 11) (rdch 12 27)   ; getllar
      (lqd 7 0 3) (ceq 8 7 6) (brz 8 l-new)
      (il 9 #x400) (wrch 1 9) (rdch 13 0) (wrch 2 13)       ; wait for SPU_EVENT_LR, acknowledge it
      (brnz 13 l-top)
      l-new
      (or 6 7 7)
      (ila 22 #x2000) (stqd 6 0 22) (wrch 16 22) (il 23 0) (wrch 17 23) (wrch 18 21)
      (il 23 16) (wrch 19 23) (il 23 0) (wrch 20 23) (il 23 #x20) (wrch 21 23)
      (il 23 1) (wrch 22 23) (il 23 2) (wrch 23 23) (rdch 24 24)
      (ceq 8 6 5) (brz 8 l-top)
      (stop #x2003)))

  ;; the PPU side of L: r30 the data, r28 K, r27 the count
  (defparameter *ppul-asm*
    `(main-l
      (lis 30 4) (lwz 28 #x500 30) (li 27 0)
      l-loop
      (li 3 500) ,@(syscall 141)
      (addi 27 27 1) (stw 27 #x580 30)
      l-wait
      (lwz 5 #x510 30) (cmpw 5 27) (beq l-next)
      ,@(syscall 43)
      (b l-wait)
      l-next
      (cmpw 27 28) (bne l-loop)
      (li 3 0) ,@(syscall 41)))

  ;; what LS 0xA70 holds: the stop the HLE answers as the task's system call
  (defparameter *spuh-call-asm* '((stop 0))))

(defmacro define-spu-words (name asm)
  `(define-words ,name ,(isa.spu:spu-assemble
                         (mapcar (lambda (x) (if (consp x) (mapcar #'spucas-sym x) (spucas-sym x))) (symbol-value asm)))))

(define-spu-words *spuf-prog* *spuf-asm*)
(define-spu-words *spuh-prog* *spuh-asm*)
(define-spu-words *spuh-call* *spuh-call-asm*)
(define-spu-words *spul-prog* *spul-asm*)

(defconstant ppuh-org #x28000)
(defmacro define-ppuh-program (name)
  `(define-words ,name ,(ppu-assemble *ppuh-asm* ppuh-org)))
(define-ppuh-program *ppuh-prog*)
(defmacro ppuh-label (label) (asm-label *ppuh-asm* label ppuh-org))

(defconstant ppug-org #x29000)
(defmacro define-ppug-program (name)
  `(define-words ,name ,(ppu-assemble *ppug-asm* ppug-org)))
(define-ppug-program *ppug-prog*)
(defmacro ppug-label (label) (asm-label *ppug-asm* label ppug-org))

(defconstant ppul-org #x2B000)
(defmacro define-ppul-program (name)
  `(define-words ,name ,(ppu-assemble *ppul-asm* ppul-org)))
(define-ppul-program *ppul-prog*)
(defmacro ppul-label (label) (asm-label *ppul-asm* label ppul-org))

(defun run-program-l (cpu k max)
  "program L with K stores, run for at most MAX instructions -> the SPU's count"
  (declare (type ppu cpu) (type (unsigned-byte 32) k) (type (unsigned-byte 64) max))
  (sched-program cpu (ppul-label main-l))
  (dotimes (i (length *ppul-prog*))
    (mem-write 32 (+ ppul-org (* 4 i)) (aref *ppul-prog* i)))
  (mem-write 32 (+ prog-data #x500) k)
  (let ((slot (spu-alloc spu-owner-none 0)))
    (dotimes (i (length *spul-prog*))
      (spu-ls-put32 slot (* 4 i) (aref *spul-prog* i)))
    (spu-set-reg-word slot 3 #x1000)
    (spu-set-reg-word slot 4 (+ prog-data #x580))
    (spu-set-reg-word slot 5 k)
    (spu-set-reg-word slot 21 (+ prog-data #x510))
    (spu-go slot 0))
  (sched-run cpu max)
  (mem-read 32 (+ prog-data #x510)))

(defun run-program-fw (cpu n m max a0 a1 a2 watch)
  "program D with N increments a PPU thread and three SPUs adding M each,
   run for at most MAX instructions -> the word; SPU k's mark at prog-data
   + Ak, a watch on the 4 bytes at prog-data + WATCH (0: none)"
  (declare (type ppu cpu) (type (unsigned-byte 32) n m a0 a1 a2 watch) (type (unsigned-byte 64) max))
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
      (spu-set-reg-word slot 21 (+ prog-data (if (= k 0) a0 (if (= k 1) a1 a2))))
      (spu-go slot 0)))
  (unless (= watch 0) (watch-start (+ prog-data watch) 4))
  (sched-run cpu max)
  (setq *watch-len* 0)
  (mem-read 32 (+ prog-data #x100)))

(defun run-program-f (cpu n m max)
  "program F, the marks at prog-data 0x200, 0x210, 0x220, no watch"
  (declare (type ppu cpu) (type (unsigned-byte 32) n m) (type (unsigned-byte 64) max))
  (run-program-fw cpu n m max #x200 #x210 #x220 0))

(defun show-marks ()
  (dotimes (k 3)
    (show-word "mark" (mem-read 32 (+ prog-data #x200 (* 16 k))))))

(defconstant spuh-taskset #x48000)

(defun run-program-h (cpu k max)
  "program H with K signals, run for at most MAX instructions -> the count"
  (declare (type ppu cpu) (type (unsigned-byte 32) k) (type (unsigned-byte 64) max))
  (sched-program cpu (ppuh-label main-h))
  (dotimes (i (length *ppuh-prog*))
    (mem-write 32 (+ ppuh-org (* 4 i)) (aref *ppuh-prog* i)))
  (mem-write 32 (+ prog-data #x300) k)
  (mem-write 32 (+ prog-data #x304) spuh-taskset)
  (guest-fill spuh-taskset #x100 0)
  ;; a taskset of the HLE with task 0 running on a slot of the pool
  (let ((slot (spu-alloc spu-owner-spurs 0)))
    (setf (aref *ts-ea* 0) spuh-taskset
          (aref *tk-state* 0) tk-running (aref *tk-ts* 0) 0 (aref *tk-id* 0) 0 (aref *tk-signal* 0) 0
          (aref *tk-spu* 0) slot)
    (dotimes (i (length *spuh-prog*))
      (spu-ls-put32 slot (* 4 i) (aref *spuh-prog* i)))
    (spu-ls-put32 slot spurs-ls-syscall (aref *spuh-call* 0))
    (spu-set-reg-word slot 21 (+ prog-data #x310))
    (spu-set-reg-word slot 22 k)
    (spu-go slot 0))
  (sched-run cpu max)
  (mem-read 32 (+ prog-data #x310)))

(defun run-program-g (cpu n m max)
  "program G with N notifies and three SPUs adding M each, run for at most
   MAX instructions -> the guard's count; the marks at prog-data 0x200,
   0x210, 0x220"
  (declare (type ppu cpu) (type (unsigned-byte 32) n m) (type (unsigned-byte 64) max))
  (let ((guard (+ prog-data #x400)))
    (sched-program cpu (ppug-label main-g))
    (dotimes (i (length *ppug-prog*))
      (mem-write 32 (+ ppug-org (* 4 i)) (aref *ppug-prog* i)))
    (mem-write 32 (+ prog-data #x380) n)
    ;; above N from the start: no notify finds the count at 0
    (mem-write 32 (+ guard jg-ncount0) (+ n 1))
    (mem-write 32 (+ guard jg-ncount1) (+ n 1))
    (dotimes (k 3)
      (let ((slot (spu-alloc spu-owner-none 0)))
        (dotimes (i (length *spuf-prog*))
          (spu-ls-put32 slot (* 4 i) (aref *spuf-prog* i)))
        (spu-set-reg-word slot 3 #x1000)
        (spu-set-reg-word slot 4 guard)
        (spu-set-reg-word slot 5 m)
        (spu-set-reg-word slot 20 (+ #x5B000000 k))
        (spu-set-reg-word slot 21 (+ prog-data #x200 (* 16 k)))
        (spu-go slot 0)))
    (sched-run cpu max)
    (mem-read 32 (+ guard jg-ncount0))))
