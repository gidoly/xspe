;;;; state.lisp - TI PRU architectural state: 32x32-bit GPRs (with .b0..b3/.w0..w2 slices),
;;;;              carry flag, 32-entry constant table, scratchpad/MAC XFR, hardware loop,
;;;;              exceptions, and 32-bit little-endian memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

;;; ABI register aliases
(defconstant +r-sp+ 2)
(defconstant +r-ra+ 3)
(defconstant +r-fp+ 4)

;;; 3-bit RSEL slice selectors (matching include/opcode/pru.h)
(defconstant +rsel-b0+   0)   ; bits [7:0]
(defconstant +rsel-b1+   1)   ; bits [15:8]
(defconstant +rsel-b2+   2)   ; bits [23:16]
(defconstant +rsel-b3+   3)   ; bits [31:24]
(defconstant +rsel-w0+   4)   ; bits [15:0]
(defconstant +rsel-w1+   5)   ; bits [23:8]
(defconstant +rsel-w2+   6)   ; bits [31:16]
(defconstant +rsel-full+ 7)   ; bits [31:0]

;;; Pending exception codes (pru-exc)
(defconstant +exc-none+    0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-halt+    2)
(defconstant +exc-slp+     3)

(defstruct (pru (:conc-name pru-))
  ;; 32 x 32-bit GPRs (r0..r31; ABI: sp=r2, ra=r3, fp=r4)
  (r (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
     :type (simple-array (unsigned-byte 32) (32)))
  ;; 32-entry constant table c0..c31 (base addresses for LBCO / SBCO)
  (ctable (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
          :type (simple-array (unsigned-byte 32) (32)))
  ;; Scratchpad RAM: banks 10, 11, 12 -> 3 x 32 words (128 bytes/bank, 384 bytes total)
  (spad (make-array 384 :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (384)))
  (mac-mode 0 :type (unsigned-byte 32))
  (mac-acc-lo 0 :type (unsigned-byte 32))
  (mac-acc-hi 0 :type (unsigned-byte 32))
  (carry 0 :type (unsigned-byte 8))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (loop-active 0 :type (unsigned-byte 8))
  (loop-top 0 :type (unsigned-byte 32))
  (loop-end 0 :type (unsigned-byte 32))
  (loop-cnt 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8))
  (stop 0 :type (unsigned-byte 8)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pru-prop (key)
    (model-prop (isa-model 'pru) key))
  (defun pru-model-has (feature)
    (model-has-all (isa-model 'pru) (list feature))))

(defregs pru
  (gpr :count 32 :width 32 :role :gpr :slot pru-r))

(defcontrol pru
  :pc (pru-pc cpu)
  :npc (pru-npc cpu)
  :addr-width 32
  :insn-bytes 4
  :rel-base :pc)

(defexceptions pru
  :place (pru-exc cpu)
  :exit (return-from pru-sem 0)
  :kinds ((:illegal +exc-illegal+)
          (:halt    +exc-halt+)
          (:slp     +exc-slp+)))

(defmem pru :order :le :addr-width 32)

(defmacro pru-load (n a) `(with-isa (pru) (mem ,n ,a)))
(defmacro pru-store (n a v) `(with-isa (pru) (set-mem ,n ,a ,v)))

(defun pru-rsel-width (sel)
  "Return bit width (8, 16, or 32) of 3-bit RSEL selector SEL."
  (declare (type (unsigned-byte 32) sel))
  (let ((s (logand sel 7)))
    (if (<= s 3) 8 (if (<= s 6) 16 32))))

(defun pru-rsel-shift (sel)
  "Return bit shift (0, 8, 16, or 24) of 3-bit RSEL selector SEL."
  (declare (type (unsigned-byte 32) sel))
  (let ((s (logand sel 7)))
    (if (= s 1) 8
        (if (= s 2) 16
            (if (= s 3) 24
                (if (= s 5) 8
                    (if (= s 6) 16 0)))))))

(defun pru-read-slice (cpu reg sel)
  "Read zero-extended byte/halfword/word slice SEL from register REG."
  (declare (type pru cpu) (type (unsigned-byte 32) reg sel))
  (let* ((v (aref (pru-r cpu) (logand reg 31)))
         (w (pru-rsel-width sel))
         (sh (pru-rsel-shift sel))
         (mask (if (= w 8) #xFF (if (= w 16) #xFFFF #xFFFFFFFF))))
    (declare (type (unsigned-byte 32) v w sh mask))
    (logand (ash v (- sh)) mask)))

(defun pru-write-slice (cpu reg sel val)
  "Write byte/halfword/word VAL into slice SEL of register REG, preserving other bits."
  (declare (type pru cpu) (type (unsigned-byte 32) reg sel val))
  (let* ((k (logand reg 31))
         (w (pru-rsel-width sel)))
    (declare (type (unsigned-byte 32) k w))
    (if (= w 32)
        (setf (aref (pru-r cpu) k) (wrap 32 val))
        (let* ((sh (pru-rsel-shift sel))
               (mask (if (= w 8) #xFF #xFFFF))
               (cur (aref (pru-r cpu) k))
               (clr (wrap 32 (lognot (wrap 32 (ash mask sh)))))
               (ins (wrap 32 (ash (logand val mask) sh))))
          (declare (type (unsigned-byte 32) sh mask cur clr ins))
          (setf (aref (pru-r cpu) k) (logior (logand cur clr) ins))))
    0))

(defun pru-reg-byte-get (cpu idx)
  (declare (type pru cpu) (type (unsigned-byte 32) idx))
  (if (< idx 128)
      (let ((reg (ash idx -2))
            (b (logand idx 3)))
        (declare (type (unsigned-byte 32) reg b))
        (logand (ash (aref (pru-r cpu) reg) (* -8 b)) #xFF))
      0))

(defun pru-reg-byte-set (cpu idx val)
  (declare (type pru cpu) (type (unsigned-byte 32) idx val))
  (when (< idx 128)
    (let* ((reg (ash idx -2))
           (sh (* 8 (logand idx 3)))
           (cur (aref (pru-r cpu) reg))
           (clr (wrap 32 (lognot (wrap 32 (ash #xFF sh)))))
           (ins (wrap 32 (ash (logand val #xFF) sh))))
      (declare (type (unsigned-byte 32) reg sh cur clr ins))
      (setf (aref (pru-r cpu) reg) (logior (logand cur clr) ins))))
  0)

(defun pru-burst-bytes (cpu bl)
  "Decode 7-bit BURSTLEN/XFR_LENGTH (0..123 -> bl+1; 124..127 -> byte of r0)."
  (declare (type pru cpu) (type (unsigned-byte 32) bl))
  (let ((b (logand bl #x7F)))
    (declare (type (unsigned-byte 32) b))
    (if (< b 124)
        (+ b 1)
        (let ((r0 (aref (pru-r cpu) 0))
              (sh (* 8 (- b 124))))
          (declare (type (unsigned-byte 32) r0 sh))
          (logand (ash r0 (- sh)) #xFF)))))

(defun pru-dmem-to-regs (cpu addr nbytes rd rdb)
  "Copy NBYTES little-endian bytes from DMEM[ADDR..] into register file starting at r[RD].b[RDB]."
  (declare (type pru cpu) (type (unsigned-byte 32) addr nbytes rd rdb))
  (let ((base (+ (* (logand rd 31) 4) (logand rdb 3)))
        (i 0))
    (declare (type (unsigned-byte 32) base i))
    (loop while (and (< i nbytes) (< (+ base i) 128)) do
      (pru-reg-byte-set cpu (+ base i) (pru-load 8 (wrap 32 (+ addr i))))
      (setq i (+ i 1)))
    0))

(defun pru-regs-to-dmem (cpu addr nbytes rd rdb)
  "Copy NBYTES little-endian bytes from register file r[RD].b[RDB] into DMEM[ADDR..]."
  (declare (type pru cpu) (type (unsigned-byte 32) addr nbytes rd rdb))
  (let ((base (+ (* (logand rd 31) 4) (logand rdb 3)))
        (i 0))
    (declare (type (unsigned-byte 32) base i))
    (loop while (and (< i nbytes) (< (+ base i) 128)) do
      (pru-store 8 (wrap 32 (+ addr i)) (pru-reg-byte-get cpu (+ base i)))
      (setq i (+ i 1)))
    0))

(defun pru-xfr (cpu op wba rd rdb nbytes)
  "Execute XIN (op=1), XOUT (op=2), or XCHG (op=3) for wide-bus address WBA."
  (declare (type pru cpu) (type (unsigned-byte 32) op wba rd rdb nbytes))
  (let ((base (+ (* (logand rd 31) 4) (logand rdb 3)))
        (i 0))
    (declare (type (unsigned-byte 32) base i))
    (cond
      ((and (= op 1) (or (= wba 254) (= wba 255)))
       ;; FILL (254 -> 0xFF) / ZERO (255 -> 0x00)
       (let ((fv (if (= wba 254) #xFF 0)))
         (declare (type (unsigned-byte 32) fv))
         (loop while (and (< i nbytes) (< (+ base i) 128)) do
           (pru-reg-byte-set cpu (+ base i) fv)
           (setq i (+ i 1)))))
      ((= wba 0)
       ;; Hardware MAC unit (r25 = mode, r26 = prod_lo, r27 = prod_hi, ops = r28 * r29)
       (when (= op 2)
         (let* ((p (* (aref (pru-r cpu) 28) (aref (pru-r cpu) 29)))
                (plo (wrap 32 p))
                (phi (wrap 32 (ash p -32))))
           (if (= (logand (pru-mac-mode cpu) 1) 1)
               (let* ((cur (+ (ash (pru-mac-acc-hi cpu) 32) (pru-mac-acc-lo cpu)))
                      (nxt (+ cur p)))
                 (setf (pru-mac-acc-lo cpu) (wrap 32 nxt)
                       (pru-mac-acc-hi cpu) (wrap 32 (ash nxt -32))))
               (setf (pru-mac-acc-lo cpu) plo
                     (pru-mac-acc-hi cpu) phi)))
         (when (= (logand rd 31) 25)
           (setf (pru-mac-mode cpu) (aref (pru-r cpu) 25))
           (when (/= (logand (pru-mac-mode cpu) 2) 0)
             (setf (pru-mac-acc-lo cpu) 0
                   (pru-mac-acc-hi cpu) 0))))
       (when (and (= op 1) (>= (logand rd 31) 25) (<= (+ base nbytes) 112))
         (let* ((p (* (aref (pru-r cpu) 28) (aref (pru-r cpu) 29)))
                (lo (if (= (logand (pru-mac-mode cpu) 1) 1) (pru-mac-acc-lo cpu) (wrap 32 p)))
                (hi (if (= (logand (pru-mac-mode cpu) 1) 1) (pru-mac-acc-hi cpu) (wrap 32 (ash p -32)))))
           (loop while (< i nbytes) do
             (let* ((ri (+ base i))
                    (rno (ash ri -2))
                    (sh (* 8 (logand ri 3)))
                    (src (if (= rno 25) (pru-mac-mode cpu) (if (= rno 26) lo hi))))
               (pru-reg-byte-set cpu ri (logand (ash src (- sh)) #xFF)))
             (setq i (+ i 1))))))
      ((and (>= wba 10) (<= wba 12))
       ;; Scratchpad banks 10, 11, 12 (128 bytes each)
       (let ((sbase (* (- wba 10) 128)))
         (declare (type (unsigned-byte 32) sbase))
         (loop while (and (< i nbytes) (< (+ base i) 128)) do
           (let ((ri (+ base i))
                 (si (+ sbase (logand (+ base i) 127))))
             (declare (type (unsigned-byte 32) ri si))
             (cond
               ((= op 1) (pru-reg-byte-set cpu ri (aref (pru-spad cpu) si)))
               ((= op 2) (setf (aref (pru-spad cpu) si) (pru-reg-byte-get cpu ri)))
               ((= op 3)
                (let ((rv (pru-reg-byte-get cpu ri))
                      (sv (aref (pru-spad cpu) si)))
                  (declare (type (unsigned-byte 32) rv sv))
                  (pru-reg-byte-set cpu ri sv)
                  (setf (aref (pru-spad cpu) si) rv)))))
           (setq i (+ i 1))))))
    0))

(defun pru-mvi (cpu len rdmode rs1mode rd rdsel rs1 rs1sel)
  "Execute PRU MVIB (len=0), MVIW (len=1), or MVID (len=2)."
  (declare (type pru cpu) (type (unsigned-byte 32) len rdmode rs1mode rd rdsel rs1 rs1sel))
  (let* ((nbytes (if (= len 0) 1 (if (= len 1) 2 4)))
         (sval (pru-read-slice cpu rs1 rs1sel))
         (dval (pru-read-slice cpu rd rdsel))
         (sidx (if (= rs1mode 0) (* (logand rs1 31) 4)
                   (if (= rs1mode 3) (wrap 32 (- sval nbytes)) sval)))
         (didx (if (= rdmode 0) (* (logand rd 31) 4)
                   (if (= rdmode 3) (wrap 32 (- dval nbytes)) dval)))
         (i 0))
    (declare (type (unsigned-byte 32) nbytes sval dval sidx didx i))
    (when (= rs1mode 3)
      (pru-write-slice cpu rs1 rs1sel sidx))
    (when (= rdmode 3)
      (pru-write-slice cpu rd rdsel didx))
    (loop while (< i nbytes) do
      (pru-reg-byte-set cpu (+ didx i) (pru-reg-byte-get cpu (+ sidx i)))
      (setq i (+ i 1)))
    (when (= rs1mode 2)
      (pru-write-slice cpu rs1 rs1sel (wrap 32 (+ sval nbytes))))
    (when (= rdmode 2)
      (pru-write-slice cpu rd rdsel (wrap 32 (+ dval nbytes))))
    0))

(defun pru-lmbd-calc (val width bitval)
  "Leftmost bit detect on low WIDTH bits of VAL matching (BITVAL & 1); returns 32 if absent."
  (declare (type (unsigned-byte 32) val width bitval))
  (let ((target (logand bitval 1))
        (i (- (if (> width 32) 32 width) 1))
        (found 32))
    (declare (type (signed-byte 32) i) (type (unsigned-byte 32) target found))
    (loop while (and (>= i 0) (= found 32)) do
      (if (= (logand (ash val (- i)) 1) target)
          (setq found i)
          (setq i (- i 1))))
    found))
