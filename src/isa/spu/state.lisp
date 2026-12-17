;;;; state.lisp - the SPU's architected state, local store and the SPU ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One SPU with its MFC. Registers are 128 v128 values with big-endian
;;;; lanes (lane-be, src/core/vec.lisp): word lane 0 is the preferred slot;
;;;; defregs spu below declares them and the FPSCR and SRR0 for core's reg
;;;; and set-reg (docs/norm.md, topic 1). The local
;;;; store (LS) is 256 KiB of bytes, big-endian; every LS address wraps
;;;; modulo 2^18 (the LSLR mask 0x3FFFF). Other areas (HLE, the PPU side of
;;;; the MFC) read and write this struct, so slot names are fixed: slots may
;;;; be added, not renamed.

(in-package :isa.spu)

(defconstant +spu-lslr+ #x3FFFF)

;; status flags (the low bits of the SPU_Status register; stop code apart)
(defconstant +spu-running+ 1)       ; R: executing
(defconstant +spu-stopped+ 2)       ; P: stopped by stop / stopd
(defconstant +spu-halted+ 4)        ; H: halted by heq/hgt/hlgt or an MFC error
(defconstant +spu-waiting+ 8)       ; blocked on channel WAIT-CH (the rdch/wrch is retried)

(defstruct (spu (:conc-name spu-))
  (gpr (make-array 128 :element-type '(unsigned-byte 128) :initial-element 0)
   :type (simple-array (unsigned-byte 128) (128)))
  (ls (make-array 262144 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (262144)))
  (pc 0 :type (unsigned-byte 32))       ; LS address of the instruction being executed
  (npc 0 :type (unsigned-byte 32))      ; LS address of the next instruction
  (fpscr 0 :type (unsigned-byte 128))   ; FPSCR, SPU ISA layout
  (srr0 0 :type (unsigned-byte 32))     ; interrupt return address
  (ie 0 :type (unsigned-byte 8))        ; 1: interrupts enabled (exec.lisp, spu-take-interrupt)
  (status 0 :type (unsigned-byte 32))   ; +spu-running+ ... flags
  (stop-code 0 :type (unsigned-byte 32)) ; 14-bit code of the last stop / stopd
  (wait-ch 0 :type (unsigned-byte 8))   ; channel of a +spu-waiting+ stall
  (insn-count 0 :type (unsigned-byte 64))
  ;; channels (src/isa/spu/chan.lisp)
  (event-stat 0 :type (unsigned-byte 32))   ; pending events (unmasked)
  (event-mask 0 :type (unsigned-byte 32))
  (sig1 0 :type (unsigned-byte 32))
  (sig1-count 0 :type (unsigned-byte 1))
  (sig2 0 :type (unsigned-byte 32))
  (sig2-count 0 :type (unsigned-byte 1))
  ;; the decrementer (chan.lisp): the value last written, the time base
  ;; then, and whether it stands still at that value
  (dec 0 :type (unsigned-byte 32))
  (dec-tb 0 :type (unsigned-byte 64))
  (dec-frozen 0 :type (unsigned-byte 8))
  (in-mbox (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))  ; FIFO, element 0 oldest
  (in-mbox-count 0 :type (unsigned-byte 3))
  (out-mbox 0 :type (unsigned-byte 32))
  (out-mbox-count 0 :type (unsigned-byte 1))
  (out-intr-mbox 0 :type (unsigned-byte 32))
  (out-intr-mbox-count 0 :type (unsigned-byte 1))
  ;; MFC command parameters and tag state (src/isa/spu/mfc.lisp)
  (mfc-lsa 0 :type (unsigned-byte 32))
  (mfc-eah 0 :type (unsigned-byte 32))
  (mfc-eal 0 :type (unsigned-byte 32))
  (mfc-size 0 :type (unsigned-byte 32))
  (mfc-tag 0 :type (unsigned-byte 32))
  (mfc-tag-mask 0 :type (unsigned-byte 32))
  (mfc-tag-update 0 :type (unsigned-byte 32))  ; 0 immediate, 1 any, 2 all
  (mfc-tag-req 0 :type (unsigned-byte 1))      ; a tag status update request is pending
  (mfc-tag-busy 0 :type (unsigned-byte 32))    ; bit n: tag group n has commands queued
  (mfc-stall-stat 0 :type (unsigned-byte 32))
  (mfc-atomic-stat 0 :type (unsigned-byte 32))
  (mfc-atomic-count 0 :type (unsigned-byte 1))
  (mfc-error 0 :type (unsigned-byte 32))       ; command of a faulting DMA, 0 if none
  ;; that command's LSA, EA and size, and why it was refused (MFC-REFUSED in mfc.lisp)
  (mfc-fail-lsa 0 :type (unsigned-byte 32))
  (mfc-fail-ea 0 :type (unsigned-byte 32))
  (mfc-fail-size 0 :type (unsigned-byte 32))
  (mfc-fail-why 0 :type (unsigned-byte 8))
  ;; the SPU command queue (16 entries). Commands are performed as they are
  ;; enqueued, so between instructions the queue holds only the lists that
  ;; stalled (their tag marked +mfc-stalled+, with what is left of them)
  ;; and the commands that wait behind them (mfc.lisp, mfc-drain).
  (mfc-qcmd (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (16)))
  (mfc-qtag (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (16)))
  (mfc-qsize (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (mfc-qlsa (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (mfc-qea (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (16)))
  (mfc-qcount 0 :type (unsigned-byte 5))
  ;; lock-line reservation (getllar / putllc): the line's EA and a snapshot
  (llr-ea 0 :type (unsigned-byte 32))
  (llr-valid 0 :type (unsigned-byte 1))
  (llr-data (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (128)))
  (llr-monitor 0 :type (unsigned-byte 32)) ; reserved line plus one, zero after a conflicting store
  ;; the local store's write filter (defmem spu below): the recompiler's code
  ;; pages of the instance this SPU runs, which its run loop copies here from
  ;; its table (rec/lcode.lisp) so that a store reads them from the state it
  ;; already has; the pages the stores wrote, which the run loop gives back
  ;; to the table; and the pages of the last store that hit code
  (code-pages 0 :type (unsigned-byte 64))
  (written-pages 0 :type (unsigned-byte 64))
  (wanted-pages 0 :type (unsigned-byte 64))
  ;; the recompiler's spill area (rec/vec.lisp): what an instruction's plans hold past the scratch
  ;; registers, dead at the instruction's end; the interpreter never reads it
  (rec-spill (make-array 128 :element-type '(unsigned-byte 128) :initial-element 0)
   :type (simple-array (unsigned-byte 128) (128))))

;;; ---- registers and accessors used by semantics bodies (CPU is the spu) ---------

(defregs spu
  (gpr :count 128 :width 128 :role :gpr)
  (fpscr :width 128)
  (srr0 :width 32)
  (ie :width 8)
  ;; what a stop and a halt write (ctl.lisp), which a recompiled block writes as the interpreter does
  (status :width 32)
  (stop-code :width 32)
  (code-pages :width 64)
  (written-pages :width 64)
  (wanted-pages :width 64))

;; the register fields of the encodings (RT, RA, RB, RC) are 7 bits: each names all 128 registers
;; ([SPUISA], "Instruction formats"). The file has no views: a lane is reached only through a form
(defreach spu (gpr :rr 7))

;; register n as a v128: deprecated, (reg gpr n) inside an instruction
(defmacro gpr (n) `(aref (spu-gpr cpu) ,n))

;; one LS byte; addr wraps modulo the LS size
(defmacro ls-byte (addr) `(aref (spu-ls cpu) (logand ,addr ,+spu-lslr+)))

(defun spu-ls-load (cpu addr nbytes)
  "NBYTES big-endian bytes at LS address ADDR (wrapping)"
  (declare (type spu cpu) (type (unsigned-byte 32) addr) (type (unsigned-byte 5) nbytes))
  (let ((v 0))
    (declare (type (unsigned-byte 128) v))
    (dotimes (i nbytes)
      (setq v (wrap 128 (logior (ash v 8) (ls-byte (+ addr i))))))
    v))

(defun spu-ls-store (cpu addr nbytes value)
  "store the low NBYTES bytes of VALUE big-endian at LS address ADDR (wrapping)"
  (declare (type spu cpu) (type (unsigned-byte 32) addr) (type (unsigned-byte 5) nbytes)
           (type (unsigned-byte 128) value))
  (dotimes (i nbytes)
    (setf (ls-byte (+ addr i)) (ldb (byte 8 (* 8 (- nbytes 1 i))) value)))
  ;; the local store's write hook (defmem spu below): every write into the
  ;; LS from the SPU's side says its range once
  (spu-mem-wrote cpu addr nbytes)
  nil)

;; (ls-read n addr) / (ls-write n addr value): n-bit big-endian LS access,
;; the LS counterpart of mem-read / mem-write; n one of 8 16 32 64 128.
;; Quadword instructions align the address themselves (addr & 0x3FFF0).
(defmacro ls-read (n addr)
  `(the (unsigned-byte ,n) (spu-ls-load cpu ,addr ,(floor n 8))))
(defmacro ls-write (n addr value)
  `(spu-ls-store cpu ,addr ,(floor n 8) (ldb (byte ,n 0) ,value)))

;; the v128 holding x in the word preferred slot (lane 0) and 0 elsewhere
(defmacro pref32 (x) `(set-lane-be 32 0 0 ,x))

;; an all-ones lane of width w when test holds, else 0
(defmacro lane-mask (w test) `(if ,test ,(ones w) 0))

;; the word preferred slot of register n
(defmacro slot32 (n) `(lane-be 32 (reg gpr ,n) 0))

(defisa spu :width 32 :endian :big :state spu
  :doc "Cell Synergistic Processor Unit, SPU ISA 1.2")

;;; control flow (topic 4): the step sets npc to pc + 4, runs the
;;; instruction, then moves pc to npc; branch targets are LS addresses,
;;; word aligned (the 0x3FFFC mask)
(defcontrol spu :pc (spu-pc cpu) :npc (spu-npc cpu) :addr-width 18 :storage 32 :align 4 :insn-bytes 4 :rel-base :pc)

;;; memory (topic 8): the 256 KiB local store is a per-SPU wrapping secondary
;;; space, big-endian, 18-bit addresses. :instances is how many SPUs a machine
;;; may run at once: the HLE pool's 8 slots (a game gets 6 on the console)
(declaim (notinline spu-mem-wrote)) ; the SPU recompiler's write hook (src/rec/spu.lisp)
(defmem spu :order :be :addr-width 18 :space 18 :slot spu-ls :instances 16
  ;; 64 pages of 4 KiB, the recompiler's code pages (rec/lcode.lisp); every store is a quadword at a
  ;; 16-byte boundary, so none crosses a page
  :write-filter (:pages code-pages :written written-pages :wanted wanted-pages :page-shift 12 :aligned t))

;;; exceptions (topic 3): an invalid instruction halts the SPU with the
;;; invalid flag; the status is +spu-running+ alone while one runs (exec.lisp)
(defconstant +spu-invalid+ #x40)     ; status: halted on an invalid instruction
(defexceptions spu :place (spu-status cpu)
  :kinds ((:illegal (logior +spu-halted+ +spu-invalid+))))

;;; ---- instruction forms ------------------------------------------------------
;;;
;;; (defspu name form opcode (asm...) body...) is DEFINSN with the encoding
;;; string of one of the SPU's instruction forms, the opcode given as a number
;;; (11 bits for RR/RI7, 10 RI8, 8 RI10, 9 RI16, 7 RI18, 4 RRR). Fields:
;;;   :rr   op:11 rb:7 ra:7 rt:7        :rrr  op:4 rt:7 rb:7 ra:7 rc:7
;;;   :ri7  op:11 i7:7 ra:7 rt:7        :ri8  op:10 i8:8 ra:7 rt:7
;;;   :ri10 op:8 i10:10 ra:7 rt:7       :ri16 op:9 i16:16 rt:7
;;;   :ri18 op:7 i18:18 rt:7
;;; ASM is the assembler operand list (src/isa/spu/asm.lisp).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spu-encoding (form op)
    (ecase form
      (:rr (format nil "~11,'0B rb:7 ra:7 rt:7" op))
      (:rrr (format nil "~4,'0B rt:7 rb:7 ra:7 rc:7" op))
      (:ri7 (format nil "~11,'0B i7:7 ra:7 rt:7" op))
      (:ri8 (format nil "~10,'0B i8:8 ra:7 rt:7" op))
      (:ri10 (format nil "~8,'0B i10:10 ra:7 rt:7" op))
      (:ri16 (format nil "~9,'0B i16:16 rt:7" op))
      (:ri18 (format nil "~7,'0B i18:18 rt:7" op)))))

(defmacro defspu (name form op asm &body body)
  `(definsn spu ,name ,(spu-encoding form op)
     (:asm ,(string-downcase (symbol-name name)) ,@asm)
     ,@body))
