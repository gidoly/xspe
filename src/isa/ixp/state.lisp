;;;; state.lisp - Intel IXP2400/IXP2800 Microengine v2 state, registers, memories, and helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ixp)

;;; Bank selectors
(defconstant +bank-a+       0)
(defconstant +bank-b+       1)
(defconstant +bank-none+    2)
(defconstant +bank-sram-rd+ 3)
(defconstant +bank-sram-wr+ 4)
(defconstant +bank-dram-rd+ 5)
(defconstant +bank-dram-wr+ 6)
(defconstant +bank-nn+      7)

;;; GPR addressing modes (context-relative 0..15 vs absolute 0..127)
(defconstant +addr-rel+ 0)
(defconstant +addr-abs+ 1)

;;; Exception codes
(defconstant +exc-none+          0)
(defconstant +exc-lmem-range+    1)
(defconstant +exc-sram-range+    2)
(defconstant +exc-dram-range+    3)
(defconstant +exc-scratch-range+ 4)
(defconstant +exc-refused+       5)
(defconstant +exc-ctx-range+     6)

;;; Memory windows in core's 28-bit big-endian space
(defconstant +scratch-base+  #x00000000)
(defconstant +scratch-bytes+ #x00004000)
(defconstant +sram-base+     #x01000000)
(defconstant +sram-bytes+    #x01000000)
(defconstant +dram-base+     #x04000000)
(defconstant +dram-bytes+    #x04000000)

;;; ALU operations (alu / alu_shf)
(defconstant +alu-b+        0)
(defconstant +alu-not-b+    1)
(defconstant +alu-add+      2)
(defconstant +alu-sub+      3)
(defconstant +alu-rsub+     4)
(defconstant +alu-adc+      5)
(defconstant +alu-sbb+      6)
(defconstant +alu-and+      7)
(defconstant +alu-or+       8)
(defconstant +alu-xor+      9)
(defconstant +alu-and-not+  10)
(defconstant +alu-not-and+  11)
(defconstant +alu-add16+    12)
(defconstant +alu-add-sat+  13)
(defconstant +alu-popcount+ 14)
(defconstant +alu-ffs+      15)

;;; Barrel shifter modes
(defconstant +shf-none+ 0)
(defconstant +shf-lsl+  1)
(defconstant +shf-lsr+  2)
(defconstant +shf-asr+  3)
(defconstant +shf-ror+  4)

;;; Hardware CRC modes
(defconstant +crc-32-be+ 0)
(defconstant +crc-32-le+ 1)
(defconstant +crc-ccitt+ 2)

;;; Branch condition codes
(defconstant +br-always+ 0)
(defconstant +br-eq0+    1)
(defconstant +br-ne0+    2)
(defconstant +br-lt0+    3)
(defconstant +br-ge0+    4)
(defconstant +br-cs+     5)
(defconstant +br-cc+     6)

(defstruct (ixp (:conc-name ixp-))
  ;; 8 hardware contexts (threads)
  (ctx 0 :type (unsigned-byte 8))
  (ctx-enables 1 :type (unsigned-byte 8))
  (ctx-pc (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
          :type (simple-array (unsigned-byte 32) (8)))
  (ctx-sig (make-array 8 :element-type '(unsigned-byte 16) :initial-element 0)
           :type (simple-array (unsigned-byte 16) (8)))
  (ctx-wait (make-array 8 :element-type '(unsigned-byte 16) :initial-element 0)
            :type (simple-array (unsigned-byte 16) (8)))
  ;; Dual-bank 32-bit GPRs (128 per bank = 16 per context)
  (gpra (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (128)))
  (gprb (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (128)))
  ;; SRAM and DRAM read/write transfer registers (128 per bank)
  (sram-rd (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (128)))
  (sram-wr (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (128)))
  (dram-rd (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (128)))
  (dram-wr (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (128)))
  ;; Next-Neighbor (NN) 128-word ring buffer
  (nn (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (128)))
  (nn-get-ptr 0 :type (unsigned-byte 8))
  (nn-put-ptr 0 :type (unsigned-byte 8))
  ;; 640 x 32-bit Local Memory words and 4 LM address registers
  (lmem (make-array 640 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (640)))
  (lm-addr (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0)
           :type (simple-array (unsigned-byte 16) (4)))
  ;; 16-entry Content-Addressable Memory (CAM)
  (cam-tag (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
           :type (simple-array (unsigned-byte 32) (16)))
  (cam-state (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
             :type (simple-array (unsigned-byte 8) (16)))
  (cam-lru (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
           :type (simple-array (unsigned-byte 8) (16)))
  ;; CRC remainder and 32x32 multiplier result
  (crc-rem #xFFFFFFFF :type (unsigned-byte 32))
  (mul-lo 0 :type (unsigned-byte 32))
  (mul-hi 0 :type (unsigned-byte 32))
  ;; Condition codes
  (cc-z 0 :type (unsigned-byte 8))
  (cc-n 0 :type (unsigned-byte 8))
  (cc-c 0 :type (unsigned-byte 8))
  (cc-v 0 :type (unsigned-byte 8))
  ;; Control and status
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (halted 0 :type (unsigned-byte 8))
  (steps 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8))
  (fault 0 :type (unsigned-byte 32)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ixp-prop (key)
    "Look up model property KEY for the active IXP model."
    (model-prop (isa-model 'ixp) key))
  (defun ixp-model-has (feature)
    "Return non-nil when the active IXP model includes FEATURE."
    (model-has-all (isa-model 'ixp) (list feature))))

(defregs ixp
  (gpra :count 128 :width 32 :role :gpr :slot ixp-gpra)
  (gprb :count 128 :width 32 :slot ixp-gprb)
  (ctx  :width 8 :slot ixp-ctx :doc "active hardware context 0..7"))

(defcontrol ixp
  :pc (ixp-pc cpu)
  :npc (ixp-npc cpu)
  :addr-width 32
  :insn-bytes 5
  :rel-base :pc)

(defexceptions ixp
  :place (ixp-exc cpu)
  :record ((:address (ixp-fault cpu) 32))
  :kinds ((:lmem-range    +exc-lmem-range+)
          (:sram-range    +exc-sram-range+)
          (:dram-range    +exc-dram-range+)
          (:scratch-range +exc-scratch-range+)
          (:refused       +exc-refused+)
          (:ctx-range     +exc-ctx-range+)))

(defmem ixp :order :be :addr-width 32 :space 28)

(defmacro with-ixp (&body body)
  `(with-isa (ixp) ,@body))

(defun ixp-byte (a)
  "Read 8-bit byte at byte address A in IXP big-endian wide space."
  (declare (type (unsigned-byte 32) a))
  (with-ixp (the (unsigned-byte 8) (mem 8 a))))

(defun ixp-set-byte (a v)
  "Write 8-bit byte V to byte address A in IXP big-endian wide space."
  (declare (type (unsigned-byte 32) a) (type (unsigned-byte 8) v))
  (with-ixp (set-mem 8 a v))
  nil)

(defun ixp-word32 (a)
  "Read big-endian 32-bit word at byte address A."
  (declare (type (unsigned-byte 32) a))
  (with-ixp (the (unsigned-byte 32) (mem 32 a))))

(defun ixp-set-word32 (a v)
  "Write big-endian 32-bit word V at byte address A."
  (declare (type (unsigned-byte 32) a) (type (unsigned-byte 32) v))
  (with-ixp (set-mem 32 a (wrap 32 v)))
  nil)

(defun ixp-gpr-idx (cpu reg mode)
  "Resolve register index REG (0..15 context-relative or 0..127 absolute)."
  (declare (type ixp cpu) (type (unsigned-byte 8) reg mode))
  (if (= mode +addr-abs+)
      (logand reg 127)
      (logand (+ (* (logand (ixp-ctx cpu) 7) 16) (logand reg 15)) 127)))

(defun ixp-gpr-get (cpu bank reg mode)
  "Read 32-bit register from BANK (+bank-a+, +bank-b+, transfer, or +bank-nn+)."
  (declare (type ixp cpu) (type (unsigned-byte 8) bank reg mode))
  (let ((idx (ixp-gpr-idx cpu reg mode)))
    (declare (type (unsigned-byte 8) idx))
    (cond
      ((= bank +bank-a+)       (aref (ixp-gpra cpu) idx))
      ((= bank +bank-b+)       (aref (ixp-gprb cpu) idx))
      ((= bank +bank-sram-rd+) (aref (ixp-sram-rd cpu) idx))
      ((= bank +bank-sram-wr+) (aref (ixp-sram-wr cpu) idx))
      ((= bank +bank-dram-rd+) (aref (ixp-dram-rd cpu) idx))
      ((= bank +bank-dram-wr+) (aref (ixp-dram-wr cpu) idx))
      ((= bank +bank-nn+)      (aref (ixp-nn cpu) idx))
      (t 0))))

(defun ixp-gpr-set (cpu bank reg mode val)
  "Write 32-bit VAL to register in BANK; ignores +bank-none+."
  (declare (type ixp cpu) (type (unsigned-byte 8) bank reg mode) (type (unsigned-byte 32) val))
  (let ((idx (ixp-gpr-idx cpu reg mode))
        (w (wrap 32 val)))
    (declare (type (unsigned-byte 8) idx) (type (unsigned-byte 32) w))
    (cond
      ((= bank +bank-a+)       (setf (aref (ixp-gpra cpu) idx) w))
      ((= bank +bank-b+)       (setf (aref (ixp-gprb cpu) idx) w))
      ((= bank +bank-sram-rd+) (setf (aref (ixp-sram-rd cpu) idx) w))
      ((= bank +bank-sram-wr+) (setf (aref (ixp-sram-wr cpu) idx) w))
      ((= bank +bank-dram-rd+) (setf (aref (ixp-dram-rd cpu) idx) w))
      ((= bank +bank-dram-wr+) (setf (aref (ixp-dram-wr cpu) idx) w))
      ((= bank +bank-nn+)      (setf (aref (ixp-nn cpu) idx) w)))
    nil))

(defun ixp-reset (cpu)
  "Reset Microengine state (8 contexts, context 0 enabled, LRU initialized 0..15)."
  (declare (type ixp cpu))
  (setf (ixp-ctx cpu) 0
        (ixp-ctx-enables cpu) 1
        (ixp-nn-get-ptr cpu) 0
        (ixp-nn-put-ptr cpu) 0
        (ixp-crc-rem cpu) #xFFFFFFFF
        (ixp-mul-lo cpu) 0
        (ixp-mul-hi cpu) 0
        (ixp-cc-z cpu) 0
        (ixp-cc-n cpu) 0
        (ixp-cc-c cpu) 0
        (ixp-cc-v cpu) 0
        (ixp-pc cpu) 0
        (ixp-npc cpu) 0
        (ixp-halted cpu) 0
        (ixp-steps cpu) 0
        (ixp-exc cpu) +exc-none+
        (ixp-fault cpu) 0)
  (dotimes (i 8)
    (setf (aref (ixp-ctx-pc cpu) i) 0
          (aref (ixp-ctx-sig cpu) i) 0
          (aref (ixp-ctx-wait cpu) i) 0))
  (dotimes (i 4) (setf (aref (ixp-lm-addr cpu) i) 0))
  (dotimes (i 16)
    (setf (aref (ixp-cam-tag cpu) i) 0
          (aref (ixp-cam-state cpu) i) 0
          (aref (ixp-cam-lru cpu) i) i))
  (dotimes (i 128)
    (setf (aref (ixp-gpra cpu) i) 0
          (aref (ixp-gprb cpu) i) 0
          (aref (ixp-sram-rd cpu) i) 0
          (aref (ixp-sram-wr cpu) i) 0
          (aref (ixp-dram-rd cpu) i) 0
          (aref (ixp-dram-wr cpu) i) 0
          (aref (ixp-nn cpu) i) 0))
  (dotimes (i 640) (setf (aref (ixp-lmem cpu) i) 0))
  nil)
