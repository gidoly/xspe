;;;; state.lisp - FTDI FT32 architectural state: 32x32-bit GPRs ($r0..$r28, $fp=$r29, $cc=$r30, $sp=$r31),
;;;;              exceptions, 7-bit condition flags, and 32-bit little-endian memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

;;; Dedicated GPR indices (FT32 Programmer's Reference / ft32-sim.h)
(defconstant +r-fp+ 29)
(defconstant +r-cc+ 30)
(defconstant +r-sp+ 31)

;;; Condition code bits in $cc ($r30), matching sim/ft32/interp.c
(defconstant +cc-z+  0)   ; Zero
(defconstant +cc-c+  1)   ; Carry / Borrow
(defconstant +cc-v+  2)   ; Overflow
(defconstant +cc-s+  3)   ; Sign / Negative
(defconstant +cc-ge+ 4)   ; Signed >= (S == V)
(defconstant +cc-g+  5)   ; Signed >  ((S == V) && !Z)
(defconstant +cc-a+  6)   ; Unsigned above (!C && !Z)

;;; Pending exception codes (ft32-exc)
(defconstant +exc-none+    0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-divzero+ 2)
(defconstant +exc-halt+    3)
(defconstant +exc-break+   4)

(defstruct (ft32 (:conc-name ft32-))
  ;; 32 x 32-bit GPRs: r0..r28 general, r29=$fp, r30=$cc, r31=$sp
  (r (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
     :type (simple-array (unsigned-byte 32) (32)))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8))
  (stop 0 :type (unsigned-byte 8)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ft32-prop (key)
    (model-prop (isa-model 'ft32) key))
  (defun ft32-model-has (feature)
    (model-has-all (isa-model 'ft32) (list feature))))

(defregs ft32
  (gpr :count 32 :width 32 :role :gpr :slot ft32-r))

(defcontrol ft32
  :pc (ft32-pc cpu)
  :npc (ft32-npc cpu)
  :addr-width 32
  :insn-bytes 4
  :rel-base :pc)

(defexceptions ft32
  :place (ft32-exc cpu)
  :exit (return-from ft32-sem 0)
  :kinds ((:illegal +exc-illegal+)
          (:divzero +exc-divzero+)
          (:halt    +exc-halt+)
          (:break   +exc-break+)))

(defmem ft32 :order :le :addr-width 32)

;;; N-bit little-endian memory access helpers for code outside an instruction
(defmacro ft32-load (n a) `(with-isa (ft32) (mem ,n ,a)))
(defmacro ft32-store (n a v) `(with-isa (ft32) (set-mem ,n ,a ,v)))

(defun ft32-k15 (k15)
  "Decode FT32 15-bit offset field (bit 7 XORs bits 14:8 before sign extension from bit 14)."
  (declare (type (unsigned-byte 32) k15))
  (let* ((v (logand k15 #x7FFF))
         (v (if (/= (logand v #x80) 0) (logxor v #x7F00) v)))
    (if (/= (logand v #x4000) 0)
        (- v #x8000)
        v)))

(defun ft32-enc-k15 (off)
  "Encode signed 15-bit offset (-16384..16383) into FT32 K15 bitfield."
  (let* ((v (logand off #x7FFF)))
    (if (/= (logand v #x80) 0)
        (logxor v #x7F00)
        v)))

(defun ft32-flip (x b)
  "Implement FT32 FLIP butterfly bit-reversal on X masked by low 5 bits of B."
  (declare (type (unsigned-byte 32) x b))
  (let ((v (logand x #xFFFFFFFF)))
    (declare (type (unsigned-byte 32) v))
    (when (/= (logand b 1) 0)
      (setq v (logior (ash (logand v #x55555555) 1)
                      (ash (logand v #xAAAAAAAA) -1))))
    (when (/= (logand b 2) 0)
      (setq v (logior (ash (logand v #x33333333) 2)
                      (ash (logand v #xCCCCCCCC) -2))))
    (when (/= (logand b 4) 0)
      (setq v (logior (ash (logand v #x0F0F0F0F) 4)
                      (ash (logand v #xF0F0F0F0) -4))))
    (when (/= (logand b 8) 0)
      (setq v (logior (ash (logand v #x00FF00FF) 8)
                      (ash (logand v #xFF00FF00) -8))))
    (when (/= (logand b 16) 0)
      (setq v (logior (ash (logand v #x0000FFFF) 16)
                      (ash (logand v #xFFFF0000) -16))))
    (logand v #xFFFFFFFF)))

(defun ft32-push-word (cpu val)
  "Decrement $sp ($r31) by 4 and store 32-bit VAL little-endian."
  (declare (type ft32 cpu) (type (unsigned-byte 32) val))
  (let ((sp (wrap 32 (- (aref (ft32-r cpu) +r-sp+) 4))))
    (declare (type (unsigned-byte 32) sp))
    (setf (aref (ft32-r cpu) +r-sp+) sp)
    (ft32-store 32 sp (wrap 32 val))
    sp))

(defun ft32-pop-word (cpu)
  "Load 32-bit little-endian word from $sp ($r31) and increment $sp by 4."
  (declare (type ft32 cpu))
  (let* ((sp (aref (ft32-r cpu) +r-sp+))
         (val (ft32-load 32 sp)))
    (declare (type (unsigned-byte 32) sp val))
    (setf (aref (ft32-r cpu) +r-sp+) (wrap 32 (+ sp 4)))
    val))

(defun ft32-cc-flags (bits dwsiz r1 op2 res is-sub)
  "Compute 7-bit FT32 $cc value for width DWSIZ (7/15/31)."
  (declare (type (unsigned-byte 32) bits dwsiz r1 op2 res is-sub))
  (let* ((dwmask (if (= dwsiz 7) #xFF (if (= dwsiz 15) #xFFFF #xFFFFFFFF)))
         (zero (if (= (logand res dwmask) 0) 1 0))
         (sign (logand (ash res (- dwsiz)) 1))
         (ahi (logand (ash r1 (- dwsiz)) 1))
         (bhi (logand (ash op2 (- dwsiz)) 1))
         (overflow (if (and (/= sign ahi) (= ahi (logxor bhi 1))) 1 0))
         (ra (logand r1 dwmask))
         (rb (logand op2 dwmask))
         (carry (if (= is-sub 0)
                    (logand (ash (+ ra rb) (- bits)) 1)
                    (if (= is-sub 2)
                        (logand (ash (- ra rb) (- bits)) 1)
                        0)))
         (above (if (and (= carry 0) (= zero 0)) 1 0))
         (ge (if (= sign overflow) 1 0))
         (g (if (and (= ge 1) (= zero 0)) 1 0)))
    (declare (type (unsigned-byte 32) dwmask zero sign ahi bhi overflow ra rb carry above ge g))
    (logior (ash above 6)
            (ash g 5)
            (ash ge 4)
            (ash sign 3)
            (ash overflow 2)
            (ash carry 1)
            zero)))
