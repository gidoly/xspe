;;;; runtime.lisp - what runs a C bitcode program ahead of time: its image at its base, its blocks one after another.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowered with the native memory mode (XSPE_CBC_NATIVE: the bitcode's memory
;;;; is the host's own, CTIL_WMEM_NATIVE in the resolute) and linked with the
;;;; object cbcaot wrote (src/rec/aot.lisp) and runtime.c. host-aot-load maps
;;;; the image's words at their base and the zeroed bytes after them. Each host
;;;; thread that runs bitcode has a state of its own (a slot, runtime.c's), with
;;;; its stack, its TLS block (r252) and a halt to return to (r254), from pages
;;;; runtime.c maps. A run goes from pc until an exception: each turn runs the
;;;; block at pc, which cbc_aot_table names, or interprets one instruction where
;;;; no block starts (a place the object's scan of the code did not take for
;;;; one). The blocks call aot_rec_step (rec_step in the runtime's own prefix,
;;;; aot: tools/cbcaot/CMakeLists.txt), the interpreter's step at pc, for the
;;;; instructions they have no plan for.
;;;;
;;;; Two ways in: main (runtime-main.lisp) runs an image from its entry, as a
;;;; program; aot_call runs one of its functions for a thunk of the object
;;;; (runtime.c's cbc_aot_call), its arguments from the SysV registers the thunk
;;;; saved, by the function's signature, and returns r0. A call from within a
;;;; host function the bitcode called (a callback) runs on the same state, below
;;;; the caller's stack, and gives back what the caller had. A host given a
;;;; function's address calls it there: runtime.c writes the way in over the
;;;; function's first word in the image's memory, so an instruction is never
;;;; read from there but from the object's copy of the words.

(defpackage :cbcaot
  (:use :cl :core :lib :isa.cbc))

(in-package :cbcaot)

;;; runtime.c's (the reference has no object: it maps nothing and finds no block)
(defhost host-aot-load () s32 -1)
(defhost host-aot-desc ((i u32)) u64 (declare (ignore i)) 0)
(defhost host-aot-block ((pc u64)) u32 (declare (ignore pc)) 0)
(defhost host-aot-run ((off u32) (cpu cbc)) u32 (declare (ignore off cpu)) 0)
(defhost host-aot-map ((n u64)) u64 (declare (ignore n)) 0)
(defhost host-aot-slot () u32 0)
(defhost host-aot-word ((pc u64)) u64 (cbc-fetch pc))

;; a character's code, as a constant
(defmacro aot-ch (c) (char-code c))

(defconstant +aot-threads+ 256 "the host threads that may run bitcode (runtime.c's slots)")
(defconstant +stack-size+ (* 256 1024 1024) "a thread's stack: pages the host gives when touched")
(defconstant +halt-room+ #x10000 "the page of a thread's halt, below its stack")

(declaim (type (simple-array cbc (256)) *aot-cpus*)
         (type (simple-array u64 (256)) *aot-halt* *aot-top*)
         (type (simple-array u32 (256)) *aot-depth*)
         (type u64 *aot-stepped*) (type u8 *aot-said-step*))
(defparameter *aot-cpus* (let ((v (make-array 256))) (dotimes (i 256 v) (setf (aref v i) (make-cbc)))))
(defparameter *aot-halt* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
  "each slot's halt word, 0 before its first run")
(defparameter *aot-top* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
  "each slot's stack top")
(defparameter *aot-depth* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
  "each slot's calls in progress: a callback runs below its caller's stack")
(defparameter *aot-stepped* 0 "the instructions interpreted where no block starts")
(defparameter *aot-said-step* 0 "1 once the first of them was said")
(declaim (type u8 *aot-console-error*))
(defparameter *aot-console-error* 0 "1 while the console is stderr for the whole run (runtime-main.lisp)")

;; what the runtime says goes to stderr, whatever the host program's console is between its lines
(defun aot-say-begin () (run:host-console-error 1))
(defun aot-say-end () (run:host-console-error *aot-console-error*))

;; the step the blocks call (src/rec/aot.lisp names it): the instruction INSN at pc, the word the object
;; read; true when the block must be left (an exception, or it went elsewhere than the next word)
(define-entry rec-step "rec_step" (cpu insn)
  (declare (type cbc cpu) (type u64 insn))
  (let ((pc (cbc-pc cpu)))
    (declare (type u64 pc))
    (cbc-step-word cpu insn)
    (or (/= (cbc-exc cpu) 0) (/= (cbc-pc cpu) (wrap 64 (+ pc 8))))))

(defun aot-thread (slot)
  "SLOT's stack, TLS block and halt, once -> 1, or 0 after saying why"
  (declare (type u32 slot))
  ;; Reference entry-address of the runtime entries called from AOT x86-64 blocks so ctil marks them CTIL_SYSV_ABI on Win64.
  (when (= (logior (entry-address rec-step) (entry-address isa.cbc::cbc-sys) (entry-address isa.cbc::cbc-hcall)) 0)
    (return-from aot-thread 0))
  (when (/= (aref *aot-halt* slot) 0)
    (return-from aot-thread 1))
  (let* ((tls-size (host-aot-desc 5)) (tls-init (host-aot-desc 6)) (tls-init-size (host-aot-desc 7))
         (room (+ +halt-room+ +stack-size+ (* 64 (ceiling tls-size 64))))
         (at (host-aot-map room)))
    (declare (type u64 tls-size tls-init tls-init-size room at))
    (when (= at 0)
      (aot-say-begin)
      (host-write-string "cbcaot: a thread's stack and TLS block, ") (host-write-udec room)
      (host-write-string " bytes, do not map") (host-newline)
      (aot-say-end)
      (return-from aot-thread 0))
    (let ((tls (+ at +halt-room+ +stack-size+)) (cpu (aref *aot-cpus* slot)))
      (declare (type u64 tls))
      (cbc-store 64 at (ash #x3F 56))
      (dotimes (i tls-init-size)
        (cbc-store 8 (+ tls i) (cbc-load 8 (+ tls-init i))))
      (setf (aref (cbc-r cpu) +reg-tp+) tls
            (aref *aot-top* slot) tls
            (aref *aot-halt* slot) at)
      1)))

(defun aot-loop (cpu halt)
  "the blocks from pc, until an exception; HALT the thread's halt word, which the interpreter runs as it is"
  (declare (type cbc cpu) (type u64 halt))
  (loop
    (when (/= (cbc-exc cpu) +exc-none+) (return))
    (let ((off (host-aot-block (cbc-pc cpu))))
      (declare (type u32 off))
      (if (= off 0)
          (progn
            ;; the object's scan finds every place control reaches (src/rec/aot.lisp): one it missed is said,
            ;; once, and runs in the interpreter, which calls no host function
            (when (and (= *aot-said-step* 0) (/= (cbc-pc cpu) halt))
              (setq *aot-said-step* 1)
              (aot-say-begin)
              (host-write-string "cbcaot: no block starts at pc ") (host-write-hex (cbc-pc cpu) 8)
              (host-write-string ": the instructions from there run in the interpreter") (host-newline)
              (aot-say-end))
            (cbc-step-word cpu (host-aot-word (cbc-pc cpu))) (setq *aot-stepped* (+ *aot-stepped* 1)))
          (host-aot-run (- off 1) cpu))))
  nil)

(defun aot-say-exception (cpu in-call)
  "the exception that ended a run; IN-CALL 1: a thunk's"
  (declare (type cbc cpu) (type u8 in-call))
  (aot-say-begin)
  (host-write-string "cbcaot: exception ") (host-write-udec (cbc-exc cpu))
  (cond ((= (cbc-exc cpu) +exc-illegal+) (host-write-string " (an illegal word)"))
        ((= (cbc-exc cpu) +exc-halt+) (host-write-string " (a halt)"))
        (t (host-write-string " (a division by zero)")))
  (host-write-string " at pc ") (host-write-hex (cbc-pc cpu) 8)
  (when (= in-call 1)
    (host-write-string ", in a call from the host"))
  (host-newline)
  (aot-say-end))

;; a function of the image at PC for a thunk on SLOT's state: its signature (the host table's letters) at
;; host address SIG, the SysV registers the thunk saved at REGS (rdi to r9, then xmm0 to xmm7) -> r0; a
;; run that ends otherwise than at the halt is said, and FAULT (a host address) gets 1, or 2 + 256 * the status
;; for the program's own end (exit, _Exit), which runtime.c ends the process with
(define-entry aot-call "aot_call" (slot pc sig regs fault)
  (declare (type u32 slot) (type u64 pc sig regs fault))
  (when (= (aot-thread slot) 0)
    (cbc-store 64 fault 1)
    (return-from aot-call 0))
  (let* ((cpu (aref *aot-cpus* slot)) (depth (aref *aot-depth* slot))
         (pc0 (cbc-pc cpu)) (npc0 (cbc-npc cpu)) (exc0 (cbc-exc cpu)) (lr0 (aref (cbc-r cpu) +reg-lr+))
         (ni 0) (nf 0) (a 2))
    (declare (type u32 depth ni nf a) (type u64 pc0 npc0 lr0) (type u8 exc0))
    (loop
      (let ((c (cbc-load 8 (+ sig a))))
        (declare (type u8 c))
        (when (or (= c 0) (> a 9)) (return))
        (cond ((= c (aot-ch #\i))
               (setf (aref (cbc-r cpu) (- a 2)) (cbc-load 64 (+ regs (* 8 ni)))) (setq ni (+ ni 1)))
              ((= c (aot-ch #\q))
               (setf (aref (cbc-r cpu) (- a 2))
                     (logior (logand (cbc-load 64 (+ regs (* 8 ni))) #xFFFFFFFF)
                             (ash (logand (cbc-load 64 (+ regs (* 8 (+ ni 1)))) #xFFFFFFFF) 32)))
               (setq ni (+ ni 2)))
              ((= c (aot-ch #\d))
               (setf (aref (cbc-r cpu) (- a 2)) (cbc-load 64 (+ regs 48 (* 8 nf)))) (setq nf (+ nf 1)))
              ((= c (aot-ch #\f))
               (setf (aref (cbc-r cpu) (- a 2)) (cbc-load 32 (+ regs 48 (* 8 nf)))) (setq nf (+ nf 1))))
        (setq a (+ a 1))))
    (when (= depth 0)
      (setf (aref (cbc-r cpu) +reg-sp+) (aref *aot-top* slot)))
    (setf (aref (cbc-r cpu) +reg-lr+) (aref *aot-halt* slot)
          (cbc-exc cpu) +exc-none+
          (cbc-pc cpu) pc
          (aref *aot-depth* slot) (+ depth 1))
    (aot-loop cpu (aref *aot-halt* slot))
    (setf (aref *aot-depth* slot) depth)
    (let ((r (aref (cbc-r cpu) 0)))
      (declare (type u64 r))
      (cond ((and (= (cbc-exc cpu) +exc-halt+) (= (cbc-pc cpu) (aref *aot-halt* slot))))
            ;; the program's own end below the call (exit, _Exit): FAULT says it, with the status, as
            ;; aot-main ends the process for one on the main thread
            ((= (cbc-exc cpu) +exc-halt+)
             (cbc-store 64 fault (+ 2 (* 256 (logand r #xFF)))))
            (t (aot-say-exception cpu 1)
               (cbc-store 64 fault 1)))
      (setf (cbc-pc cpu) pc0 (cbc-npc cpu) npc0 (cbc-exc cpu) exc0 (aref (cbc-r cpu) +reg-lr+) lr0)
      r)))

;; What AOT-CALL changes and puts back when it returns, kept at host address AT before it (and after it the
;; callee-saved registers and the stack pointer of the bitcode, and the run's base and limit of the native
;; stack), for AOT-EH-RESTORE: an unwind of the host's through a call into the image skips every return below
;; (runtime.c, cbc_aot_call). 17 words.
(define-entry aot-eh-save "aot_eh_save" (slot at)
  (declare (type u32 slot) (type u64 at))
  (let ((cpu (aref *aot-cpus* slot)))
    (cbc-store 64 at (aref *aot-depth* slot))
    (cbc-store 64 (+ at 8) (cbc-pc cpu))
    (cbc-store 64 (+ at 16) (cbc-npc cpu))
    (cbc-store 64 (+ at 24) (cbc-exc cpu))
    (cbc-store 64 (+ at 32) (isa.cbc::cbc-rsp-base cpu))
    (cbc-store 64 (+ at 40) (isa.cbc::cbc-rsp-lim cpu))
    ;; r244 to r251, r252 (tp), r254 (lr), r255 (sp)
    (dotimes (i 9) (cbc-store 64 (+ at 48 (* 8 i)) (aref (cbc-r cpu) (+ 244 i))))
    (cbc-store 64 (+ at 120) (aref (cbc-r cpu) +reg-lr+))
    (cbc-store 64 (+ at 128) (aref (cbc-r cpu) +reg-sp+)))
  nil)

;; The lowest host stack pointer a call of SLOT's run may be made at, 0 none: past it the call raises (runtime.c).
(define-entry aot-eh-limit "aot_eh_limit" (slot limit)
  (declare (type u32 slot) (type u64 limit))
  (setf (isa.cbc::cbc-rsp-lim (aref *aot-cpus* slot)) limit)
  nil)

(define-entry aot-eh-restore "aot_eh_restore" (slot at)
  (declare (type u32 slot) (type u64 at))
  (let ((cpu (aref *aot-cpus* slot)))
    (setf (aref *aot-depth* slot) (wrap 32 (cbc-load 64 at))
          (cbc-pc cpu) (cbc-load 64 (+ at 8))
          (cbc-npc cpu) (cbc-load 64 (+ at 16))
          (cbc-exc cpu) (wrap 8 (cbc-load 64 (+ at 24)))
          (isa.cbc::cbc-rsp-base cpu) (cbc-load 64 (+ at 32))
          (isa.cbc::cbc-rsp-lim cpu) (cbc-load 64 (+ at 40)))
    (dotimes (i 9) (setf (aref (cbc-r cpu) (+ 244 i)) (cbc-load 64 (+ at 48 (* 8 i)))))
    (setf (aref (cbc-r cpu) +reg-lr+) (cbc-load 64 (+ at 120))
          (aref (cbc-r cpu) +reg-sp+) (cbc-load 64 (+ at 128))))
  nil)

;; Reset SLOT's TLS block back to the image's initial bytes when a recycled slot starts a new thread
(define-entry aot-tls-reset "aot_tls_reset" (slot)
  (declare (type u32 slot))
  (when (and (< slot +aot-threads+) (/= (aref *aot-halt* slot) 0))
    (let* ((tls-size (host-aot-desc 5)) (tls-init (host-aot-desc 6)) (tls-init-size (host-aot-desc 7))
           (tls (aref *aot-top* slot)))
      (declare (type u64 tls-size tls-init tls-init-size tls))
      (dotimes (i tls-size)
        (cbc-store 8 (+ tls i) 0))
      (dotimes (i tls-init-size)
        (cbc-store 8 (+ tls i) (cbc-load 8 (+ tls-init i))))))
  0)
