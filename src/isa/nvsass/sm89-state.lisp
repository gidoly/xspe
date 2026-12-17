;;;; state.lisp - the state of one SM89 (Ada Lovelace) lane and warp, in the normalized vocabulary (docs/norm.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An Ada Lovelace (SM89) shader runs in warps of +WARP+ (32) lanes, sharing
;;;; the 128-bit instruction format and register file structure of Ampere
;;;; (src/isa/nvsass/sm86-state.lisp). Each lane holds R0-R254 and RZ (255), P0-P6
;;;; and PT (bit 7, always 1), local memory, attribute spaces (AIN, AOUT),
;;;; system values (SV), and pc/npc/exc. The warp shares uniform registers
;;;; UR0-UR62 and URZ (63), uniform predicates UP0-UP6 and UPT (7), constant
;;;; buffers, and shared memory (100 KiB per CTA).
;;;;
;;;; Bits 105-125 of each 128-bit word carry the hardware scheduling control
;;;; code ([DOCUMENTSASS] sm_89_instructions.txt): stall count (105-108, 4 bits),
;;;; yield flag (109), write scoreboard barrier (110-112, 3 bits, 7 = none),
;;;; read scoreboard barrier (113-115, 3 bits, 7 = none), wait barrier bitmask
;;;; (116-121, 6 bits), and register reuse flags (122-125, 4 bits). These do
;;;; not change the architectural value computed by a lane, but are modelled
;;;; explicitly for the host emitter and DocumentSASS scheduler.

(in-package :isa.nvsass)

(defisa sm89 :width 128 :endian :little :state sm89
  :doc "NVIDIA Ada Lovelace (SM89) shaders: host<->guest ISA with [DOCUMENTSASS] scheduling model")

(defconstant +warp+ 32)
(defconstant +cb-words+ 16384)          ; 64 KiB a bank, 32 banks (5-bit bank field)
(defconstant +shared-words+ 25600)      ; 100 KiB
(defconstant +local-words+ 4096)        ; 16 KiB a lane
(defconstant +attr-words+ 256)          ; attribute space: addresses 0x000-0x3FC
(defconstant +isbe-words+ 4096)         ; 16 KiB per ISBE half (input and output staging buffers)

;;; one lane
(defstruct (sm89 (:conc-name sm89-))
  (r (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (pr #x80 :type (unsigned-byte 8))     ; P0-P6 at bits 0-6, PT at bit 7 (always 1)
  (local (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4096)))
  (lane 0 :type (unsigned-byte 5))
  (pc 0 :type (unsigned-byte 64))
  (npc 0 :type (unsigned-byte 64))
  (exc 0 :type (unsigned-byte 8))
  (done 0 :type (unsigned-byte 1))
  (killed 0 :type (unsigned-byte 1))
  ;; attribute and system value spaces (io.lisp)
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
(defstruct (sm89-warp (:conc-name sm89-warp-))
  (lanes (let ((v (make-array 32)))
           (dotimes (i 32 v) (setf (aref v i) (make-sm89 :lane i))))
   :type (simple-array sm89 (32)))
  (mask #xFFFFFFFF :type (unsigned-byte 32))
  (pc 0 :type (unsigned-byte 64))
  (exc 0 :type (unsigned-byte 8))
  (diverged 0 :type (unsigned-byte 1)))

;;; what the lanes share
(declaim (type (simple-array (unsigned-byte 32) (64)) *sm89-ur*)
         (type (unsigned-byte 8) *sm89-up*)
         (type (simple-array (unsigned-byte 32) (524288)) *sm89-cb*)
         (type (simple-array (unsigned-byte 32) (25600)) *sm89-shared*)
         (type (simple-array (unsigned-byte 32) (8192)) *sm89-isbe*)
         (type (unsigned-byte 32) *sm89-warp-active* *sm89-warp-p0*)
         (type (simple-array (unsigned-byte 32) (32))
               *sm89-warp-r0* *sm89-warp-r1* *sm89-warp-r2* *sm89-warp-r3*
               *sm89-warp-b0* *sm89-warp-b1*))
(defvar *sm89-ur* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm89-up* #x80)                 ; UP0-UP6 at bits 0-6, UPT at bit 7 (always 1)
(defvar *sm89-cb* (make-array (* 32 16384) :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm89-shared* (make-array 25600 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm89-isbe* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
;; Pre-step per-lane snapshots captured by SM89-WARP-STEP for warp collectives
;; and matrix ops (SHFL, VOTE, UVOTE, MATCH, REDUX, MOVM, LDSM, HMMA).
;; *SM89-WARP-ACTIVE* is 0 outside SM89-WARP-STEP (single-lane execution).
(defvar *sm89-warp-active* 0)
(defvar *sm89-warp-p0* 0)
(defvar *sm89-warp-r0* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm89-warp-r1* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm89-warp-r2* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm89-warp-r3* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm89-warp-b0* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sm89-warp-b1* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))

;; uniform file slots: the warp's storage, whichever lane runs
(defmacro sm89-ur (cpu) (declare (ignore cpu)) '*sm89-ur*)
(defmacro sm89-up (cpu) (declare (ignore cpu)) '*sm89-up*)

(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-refused+ 2)

(defregs sm89
  (gpr :count 256 :width 32 :zero 255 :role :gpr :slot sm89-r)
  (pr :width 8 :slot sm89-pr :fields ((p 0 1 :count 8)))
  (ugpr :count 64 :width 32 :zero 63 :slot sm89-ur :uniform t)
  (upr :width 8 :slot sm89-up :fields ((p 0 1 :count 8)) :uniform t)
  (done :width 1 :role :end :slot sm89-done))

(defexceptions sm89 :place (sm89-exc cpu)
  :kinds ((:illegal +exc-illegal+) (:not-described +exc-refused+)))

(defcontrol sm89 :pc (sm89-pc cpu) :npc (sm89-npc cpu) :addr-width 64 :insn-bytes 16 :rel-base :next)

(defmem sm89 :order :le :addr-width 64)

;;; predicate n of PR or UPR: its bit; PT and UPT (7) are bit 7, always 1.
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
  `(aref *sm89-cb* (+ (* ,bank +cb-words+) (wrap 14 (ash ,offset -2)))))

(defmacro shared-word (i)
  `(aref *sm89-shared* (mod ,i +shared-words+)))

(defmacro local-word (i)
  `(aref (sm89-local cpu) (mod ,i +local-words+)))

;;; scheduling control-code bitfields in bits 105..125 ([DOCUMENTSASS] sm_89_instructions.txt)
(defun sm89-ctrl-stall (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 105 4))

(defun sm89-ctrl-yield (word)
  (declare (type (unsigned-byte 128) word))
  (bit-at word 109))

(defun sm89-ctrl-wr-bar (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 110 3))

(defun sm89-ctrl-rd-bar (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 113 3))

(defun sm89-ctrl-wait-mask (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 116 6))

(defun sm89-ctrl-reuse (word)
  (declare (type (unsigned-byte 128) word))
  (bit-field word 122 4))

(defun sm89-ctrl-pack (stall yield wr-bar rd-bar wait-mask reuse)
  (declare (type (unsigned-byte 4) stall reuse)
           (type (unsigned-byte 1) yield)
           (type (unsigned-byte 3) wr-bar rd-bar)
           (type (unsigned-byte 6) wait-mask))
  (logior (ash stall 105)
          (ash yield 109)
          (ash wr-bar 110)
          (ash rd-bar 113)
          (ash wait-mask 116)
          (ash reuse 122)))
