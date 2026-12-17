;;;; state.lisp - the state of one SM86 lane and of its warp, in the normalized vocabulary (docs/norm.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An Ampere shader (the Switch 2's GPU) runs in warps of +WARP+ (32)
;;;; lanes, as SM53's (src/isa/sm53/state.lisp). The ISA's state (SM86, what
;;;; every semantics body sees as CPU) is one lane: R0-R254 and RZ (255),
;;;; the predicates (one register: P0-P6 its bits 0-6, PT bit 7, always 1),
;;;; its local memory and the pc. SM86 has no condition
;;;; code: carries are predicates (IADD3's p and q). Instruction words are
;;;; 128 bits; the scheduling bits (105-125: stall, yield, the barriers,
;;;; wait, reuse) change nothing a body computes.
;;;;
;;;; What the warp shares is global state, as SM53's constant buffers: the
;;;; uniform registers UR0-UR62 and URZ (63) and the uniform predicates
;;;; UP0-UP6 and UPT (7) (*SM86-UR*, *SM86-UP*: a register file DEFREGS
;;;; reaches through the slot macros SM86-UR and SM86-UP, which take the
;;;; lane and give the warp's array: a candidate, README.md), the constant
;;;; buffers and the block's shared memory.
;;;;
;;;; The uniform files are :UNIFORM in DEFREGS (docs/norm.md, topic 1): one
;;;; file for the warp, which isel's front names (the Switch 2 plan's Q8,
;;;; the maintainer chose (a), and H2). A uniform instruction (UIADD3 ...)
;;;; reads and writes only them, so its result is the same in each lane.
;;;;
;;;; The attribute and system value spaces are the lane's, as SM53's: AIN
;;;; and AOUT, a word for each 4-byte attribute address 0x000-0x3FC, and SV,
;;;; the system registers by S2R's number (io.lisp).
;;;;
;;;; Where the warp width is used (for the transpiler): +WARP+ sizes the
;;;; warp's lane array; SM86-WARP-STEP (exec.lisp) runs a body once for each
;;;; active lane, so a body is one lane's semantics. The warp instructions
;;;; (SHFL, VOTE, MATCH, REDUX, BAR) are the only ones that read other lanes.
;;;;
;;;; The integer, predicate, uniform and I/O bodies are written (int.lisp,
;;;; pred.lisp, io.lisp); gen/stubs.lisp has the Sail of the others.

(in-package :isa.nvsass)

(defisa sm86 :width 128 :endian :little :state sm86
  :doc "NVIDIA Ampere (SM86) shaders: scaffolds from ScarletNX's Sail, docs/a64-from-sail.md")

(defconstant +warp+ 32)
(defconstant +cb-words+ 16384)          ; 64 KiB a bank, 32 banks (the bank field is 5 bits)
(defconstant +shared-words+ 25600)      ; 100 KiB
(defconstant +local-words+ 4096)        ; 16 KiB a lane
(defconstant +attr-words+ 256)          ; an attribute space: addresses 0x000-0x3FC
(defconstant +isbe-words+ 4096)         ; 16 KiB per ISBE half (input and output staging buffers)

;;; one lane
(defstruct (sm86 (:conc-name sm86-))
  (r (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (pr #x80 :type (unsigned-byte 8))     ; P0-P6 at bits 0-6, PT at bit 7 (always 1)
  (local (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4096)))
  (lane 0 :type (unsigned-byte 5))
  (pc 0 :type (unsigned-byte 64))
  (npc 0 :type (unsigned-byte 64))
  (done 0 :type (unsigned-byte 1))
  (killed 0 :type (unsigned-byte 1))
  (exc 0 :type (unsigned-byte 8))
  ;; the attribute and system value spaces (io.lisp)
  (ain (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (aout (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (sv (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  ;; geometry stage output counters and stub bracket state (io.lisp, flow.lisp)
  (gs-emits 0 :type (unsigned-byte 32))
  (gs-cuts 0 :type (unsigned-byte 32))
  (gs-stream 0 :type (unsigned-byte 32))
  (stub-active 0 :type (unsigned-byte 1)))

;;; the warp
(defstruct (sm86-warp (:conc-name sm86-warp-))
  (lanes (let ((v (make-array 32)))
           (dotimes (i 32 v) (setf (aref v i) (make-sm86 :lane i))))
   :type (simple-array sm86 (32)))
  (mask #xFFFFFFFF :type (unsigned-byte 32))
  (pc 0 :type (unsigned-byte 64))
  (exc 0 :type (unsigned-byte 8))
  (started 0 :type (unsigned-byte 1)))

;;; what the lanes share
(declaim (type (simple-array (unsigned-byte 32) (64)) *sm86-ur*)
         (type (unsigned-byte 8) *sm86-up*)
         (type (simple-array (unsigned-byte 32) (524288)) *sm86-cb*)
         (type (simple-array (unsigned-byte 32) (25600)) *sm86-shared*)
         (type (simple-array (unsigned-byte 32) (8192)) *sm86-isbe*)
         (type (unsigned-byte 32) *sm86-warp-active* *sm86-warp-p0*)
         (type (simple-array (unsigned-byte 32) (32))
               *sm86-warp-r0* *sm86-warp-r1* *sm86-warp-r2* *sm86-warp-r3*
               *sm86-warp-b0* *sm86-warp-b1*))
(defvar *sm86-ur* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm86-up* #x80)                 ; UP0-UP6 at bits 0-6, UPT at bit 7 (always 1)
(defvar *sm86-cb* (make-array (* 32 16384) :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm86-shared* (make-array 25600 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm86-isbe* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
;; Pre-step per-lane snapshots captured by SM86-WARP-STEP for warp collectives
;; and matrix ops (SHFL, VOTE, UVOTE, MATCH, REDUX, MOVM, LDSM, HMMA).
;; *SM86-WARP-ACTIVE* is 0 outside SM86-WARP-STEP (single-lane execution).
(defvar *sm86-warp-active* 0)
(defvar *sm86-warp-p0* 0)
(defvar *sm86-warp-r0* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm86-warp-r1* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm86-warp-r2* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm86-warp-r3* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm86-warp-b0* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm86-warp-b1* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
;; the slots of the uniform files: the warp's arrays, whichever lane runs
(defmacro sm86-ur (cpu) (declare (ignore cpu)) '*sm86-ur*)
(defmacro sm86-up (cpu) (declare (ignore cpu)) '*sm86-up*)

(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-refused+ 2)         ; a form the description does not give yet (its body says which)

;;; the register files (docs/norm.md, topic 1): RZ and URZ are zero
;;; registers; the predicates and the uniform predicates are one register
;;; each, as SM53's: bits 0-6, and bit 7 (PT, UPT) always 1. The uniform
;;; files are the warp's (:uniform)
(defregs sm86
  (gpr :count 256 :width 32 :zero 255 :role :gpr :slot sm86-r)
  (pr :width 8 :slot sm86-pr :fields ((p 0 1 :count 8)))
  (ugpr :count 64 :width 32 :zero 63 :slot sm86-ur :uniform t)
  (upr :width 8 :slot sm86-up :fields ((p 0 1 :count 8)) :uniform t)
  ;; 1 after EXIT: the lane runs no more (a translator stops there)
  (done :width 1 :role :end :slot sm86-done)
  ;; 1 after KILL: the fragment is discarded (a translator's stage discards it at the end)
  (killed :width 1 :role :discard :slot sm86-killed)
  ;; the attribute spaces (io.lisp): word a/4 of each
  (ain :count 256 :width 32 :slot sm86-ain)
  (aout :count 256 :width 32 :slot sm86-aout))

(defexceptions sm86 :place (sm86-exc cpu)
  :kinds ((:illegal +exc-illegal+) (:not-described +exc-refused+)))

;; a branch's target counts from the next instruction (sm86_decode.c
;; sm86_branch_target: the offset in units of 4 bytes from it)
(defcontrol sm86 :pc (sm86-pc cpu) :npc (sm86-npc cpu) :addr-width 64 :insn-bytes 16 :rel-base :next)

(defmem sm86 :order :le :addr-width 64)

;;; predicate n of PR or UPR: its bit; PT and UPT (7) are bit 7, always 1.
;;; A read of index 7 is true with no read of the register ((pred 7) is 1,
;;; a field index is tested for 7 first), and a write to it is dropped
;;; ((set-pred 7 v) is nothing)
(defmacro pred-of (file n)
  (cond ((eql n 7) 1)
        ((integerp n) `(reg-field ,file p ,n))
        (t (let ((g (gensym "N"))) `(let ((,g ,n)) (if (= ,g 7) 1 (reg-field ,file p ,g)))))))
(defmacro set-pred-of (file n v)
  (cond ((eql n 7) nil)
        ((integerp n) `(set-reg-field ,file (p ,n) ,v))
        (t `(unless (= ,n 7) (set-reg-field ,file (p ,n) ,v)))))
(defmacro pred (n) `(pred-of pr ,n))
(defmacro set-pred (n v) `(set-pred-of pr ,n ,v))
(defmacro upred (n) `(pred-of upr ,n))
(defmacro set-upred (n v) `(set-pred-of upr ,n ,v))

;;; c[bank][offset]: the word at a byte offset (its low 2 bits ignored)
(defmacro cbuf (bank offset)
  `(aref *sm86-cb* (+ (* ,bank +cb-words+) (wrap 14 (ash ,offset -2)))))
