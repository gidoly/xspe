;;;; state.lisp - PowerVR Rogue USC state, register banks, Mesa PCO constants, predicates.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rogue)

(defconstant +exc-none+    0)
(defconstant +exc-illegal+ 1)

;; Register banks (Mesa pco_isa.py F_REGBANK)
(defconstant +bank-special+   0)
(defconstant +bank-temp+      1)
(defconstant +bank-vtxin+     2)
(defconstant +bank-coeff+     3)
(defconstant +bank-shared+    4)
(defconstant +bank-coeff-alt+ 5)
(defconstant +bank-idx0+      6)
(defconstant +bank-idx1+      7)

;; ALU types (Mesa pco_isa.py F_ALUTYPE)
(defconstant +alu-main+    0)
(defconstant +alu-bitwise+ 2)
(defconstant +alu-control+ 3)

(defstruct (rogue-usc (:conc-name rogue-usc-))
  (temp     (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (vtxin    (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (coeff    (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (shared   (make-array 128 :element-type 'u32 :initial-element 0) :type (simple-array u32 (128)))
  (pixout   (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (idx      (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (intern   (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (global   (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (p0       0 :type u8)
  (pe       1 :type u8)
  (pe-stack (make-array 16 :element-type 'u8 :initial-element 1) :type (simple-array u8 (16)))
  (pe-sp    0 :type u8)
  (pc       0 :type u32)
  (npc      0 :type u32)
  (link     0 :type u32)
  (code     (make-array 1024 :element-type 'u32 :initial-element 0) :type (simple-array u32 (1024)))
  (code-len 0 :type u32)
  (exc      0 :type u8)
  (stop     0 :type u8))

(defregs rogue-usc
  (temp :count 256 :width 32 :role :gpr :slot rogue-usc-temp))

(defcontrol rogue-usc
  :pc (rogue-usc-pc cpu)
  :npc (rogue-usc-npc cpu)
  :addr-width 32
  :insn-bytes 16
  :rel-base :pc)

(defexceptions rogue-usc
  :place (rogue-usc-exc cpu)
  :exit (return-from rogue-sem 0)
  :kinds ((:illegal +exc-illegal+)))

(defmem rogue-usc :order :le :addr-width 32)

(defun rogue-rd32 (addr)
  (declare (type u32 addr))
  (with-isa (rogue) (mem 32 addr)))

(defun rogue-wr32 (addr val)
  (declare (type u32 addr val))
  (with-isa (rogue) (set-mem 32 addr (wrap 32 val))))

(defun rogue-const-val (idx)
  "Lookup constant register value by index IDX from Mesa pco_const_imms.c."
  (declare (type u32 idx))
  (cond
    ((<= idx 31) idx)
    ((= idx 64) #x3F800000) ; 1.0f
    ((= idx 65) #x40000000) ; 2.0f
    ((= idx 66) #x40800000) ; 4.0f
    ((= idx 72) #x3F000000) ; 0.5f
    ((= idx 127) #xFFFFFFFF)
    ((= idx 147) #x0000007F)
    (t 0)))

(defun rogue-read-reg (usc bank idx)
  "Read 32-bit value from Rogue register BANK and index IDX."
  (declare (type rogue-usc usc) (type u8 bank) (type u32 idx))
  (case (logand bank 7)
    (0 (cond
         ((<= 32 idx 35) (aref (rogue-usc-pixout usc) (- idx 32)))
         ((<= 164 idx 167) (aref (rogue-usc-pixout usc) (+ 4 (- idx 164))))
         ((<= 36 idx 43) (aref (rogue-usc-intern usc) (- idx 36)))
         ((<= 104 idx 111) (aref (rogue-usc-global usc) (- idx 104)))
         (t (rogue-const-val idx))))
    (1 (aref (rogue-usc-temp usc) (logand idx 255)))
    (2 (aref (rogue-usc-vtxin usc) (logand idx 63)))
    ((3 5) (aref (rogue-usc-coeff usc) (logand idx 63)))
    (4 (aref (rogue-usc-shared usc) (logand idx 127)))
    (6 (aref (rogue-usc-temp usc) (logand (+ (aref (rogue-usc-idx usc) 0) idx) 255)))
    (t (aref (rogue-usc-temp usc) (logand (+ (aref (rogue-usc-idx usc) 1) idx) 255)))))

(defun rogue-write-reg (usc bank idx val)
  "Write 32-bit VAL to Rogue register BANK and index IDX."
  (declare (type rogue-usc usc) (type u8 bank) (type u32 idx val))
  (let ((v (wrap 32 val)))
    (declare (type u32 v))
    (case (logand bank 7)
      (0 (cond
           ((<= 32 idx 35) (setf (aref (rogue-usc-pixout usc) (- idx 32)) v))
           ((<= 164 idx 167) (setf (aref (rogue-usc-pixout usc) (+ 4 (- idx 164))) v))
           ((<= 36 idx 43) (setf (aref (rogue-usc-intern usc) (- idx 36)) v))
           ((<= 104 idx 111) (setf (aref (rogue-usc-global usc) (- idx 104)) v))))
      (1 (setf (aref (rogue-usc-temp usc) (logand idx 255)) v))
      (2 (setf (aref (rogue-usc-vtxin usc) (logand idx 63)) v))
      ((3 5) (setf (aref (rogue-usc-coeff usc) (logand idx 63)) v))
      (4 (setf (aref (rogue-usc-shared usc) (logand idx 127)) v))
      (6 (setf (aref (rogue-usc-temp usc) (logand (+ (aref (rogue-usc-idx usc) 0) idx) 255)) v))
      (t (setf (aref (rogue-usc-temp usc) (logand (+ (aref (rogue-usc-idx usc) 1) idx) 255)) v)))
    v))

(defun rogue-cc-active-p (usc cc)
  "Evaluate F_CC execution condition (0=e1_zx, 1=e1_z1(p0), 2=ex_zx(ignorepe), 3=e1_z0(!p0))."
  (declare (type rogue-usc usc) (type u8 cc))
  (let ((pe (/= (rogue-usc-pe usc) 0))
        (p0 (/= (rogue-usc-p0 usc) 0)))
    (case (logand cc 3)
      (0 pe)
      (1 (and pe p0))
      (2 t)
      (t (and pe (not p0))))))

(defun rogue-pcnd-p (usc pcnd)
  "Evaluate F_PCND branch condition (0=always, 1=p0_true, 2=never, 3=p0_false)."
  (declare (type rogue-usc usc) (type u8 pcnd))
  (let ((p0 (/= (rogue-usc-p0 usc) 0)))
    (case (logand pcnd 3)
      (0 t)
      (1 p0)
      (2 nil)
      (t (not p0)))))
