;;;; state.lisp - CRX CPU state, PSR flags, condition codes, CST4 map, and helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

(defconstant +exc-none+     0)
(defconstant +exc-illegal+  1)
(defconstant +exc-trap+     2)
(defconstant +exc-halt+     3)
(defconstant +exc-div-zero+ 4)
(defconstant +exc-priv+     5)

(defconstant +psr-c+  0)
(defconstant +psr-t+  1)
(defconstant +psr-l+  2)
(defconstant +psr-u+  3)
(defconstant +psr-f+  5)
(defconstant +psr-z+  6)
(defconstant +psr-n+  7)
(defconstant +psr-e+  9)
(defconstant +psr-p+ 10)
(defconstant +psr-i+ 11)

(defstruct (crx-cpu (:conc-name crx-cpu-))
  (r       (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (u       (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (hi      0 :type u32)
  (lo      0 :type u32)
  (uhi     0 :type u32)
  (ulo     0 :type u32)
  (psr     0 :type u32)
  (intbase 0 :type u32)
  (isp     0 :type u32)
  (cfg     0 :type u32)
  (cpcfg   0 :type u32)
  (cen     0 :type u32)
  (pc      0 :type u32)
  (npc     0 :type u32)
  (exc     0 :type u8)
  (exc-vec 0 :type u8)
  (stop    0 :type u8))

(defregs crx-cpu
  (gpr :count 16 :width 32 :role :gpr :slot crx-cpu-r))

(defcontrol crx-cpu
  :pc (crx-cpu-pc cpu)
  :npc (crx-cpu-npc cpu)
  :addr-width 32
  :insn-bytes :variable
  :rel-base :pc)

(defexceptions crx-cpu
  :place (crx-cpu-exc cpu)
  :exit (return-from crx-sem 0)
  :kinds ((:illegal +exc-illegal+)
          (:trap +exc-trap+)
          (:halt +exc-halt+)
          (:div-zero +exc-div-zero+)
          (:priv +exc-priv+)))

(defmem crx-cpu :order :le :addr-width 32)

(defun crx-psr-flag (psr bit)
  "Extract single flag bit BIT from PSR."
  (declare (type u32 psr) (type u8 bit))
  (logand (ash psr (- bit)) 1))

(defun crx-set-psr-bit (cpu bit val)
  "Set or clear PSR flag BIT in CPU according to LSB of VAL."
  (declare (type crx-cpu cpu) (type u8 bit) (type u32 val))
  (let ((mask (ash 1 bit)))
    (declare (type u32 mask))
    (if (/= (logand val 1) 0)
        (setf (crx-cpu-psr cpu) (logior (crx-cpu-psr cpu) mask))
        (setf (crx-cpu-psr cpu) (logand (crx-cpu-psr cpu) (logxor #xFFFFFFFF mask)))))
  0)

(defun crx-cond-p (cond4 psr)
  "Evaluate 4-bit CRX condition code COND4 (0..14) against PSR."
  (declare (type (unsigned-byte 4) cond4) (type u32 psr))
  (let ((c (crx-psr-flag psr +psr-c+))
        (l (crx-psr-flag psr +psr-l+))
        (f (crx-psr-flag psr +psr-f+))
        (z (crx-psr-flag psr +psr-z+))
        (n (crx-psr-flag psr +psr-n+)))
    (declare (type u8 c l f z n))
    (case cond4
      (0  (= z 1))                   ; eq
      (1  (= z 0))                   ; ne
      (2  (= c 1))                   ; cs
      (3  (= c 0))                   ; cc
      (4  (= l 1))                   ; hi (unsigned >)
      (5  (= l 0))                   ; ls (unsigned <=)
      (6  (= n 1))                   ; gt (signed >)
      (7  (= n 0))                   ; le (signed <=)
      (8  (= f 1))                   ; fs
      (9  (= f 0))                   ; fc
      (10 (and (= z 0) (= l 0)))     ; lo (unsigned <)
      (11 (or (= z 1) (= l 1)))      ; hs (unsigned >=)
      (12 (and (= z 0) (= n 0)))     ; lt (signed <)
      (13 (or (= z 1) (= n 1)))      ; ge (signed >=)
      (14 t)                         ; br / jump (unconditional)
      (t  nil))))

(defun crx-cst4 (n)
  "Decode 4-bit CRX cst4 code N (0..13) using GNU binutils crx_cst4_map as u32."
  (declare (type (unsigned-byte 4) n))
  (case n
    (0  0)
    (1  1)
    (2  2)
    (3  3)
    (4  4)
    (5  #xFFFFFFFC) ; -4
    (6  #xFFFFFFFF) ; -1
    (7  7)
    (8  8)
    (9  16)
    (10 32)
    (11 20)
    (12 12)
    (13 48)
    (t  0)))

(defun crx-sign32 (v width)
  "Sign-extend low WIDTH bits (8, 16, 32) of V to signed 64-bit integer."
  (declare (type u32 v) (type u8 width))
  (let* ((mask (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
         (signbit (ash 1 (1- width)))
         (lv (logand v mask)))
    (declare (type u32 mask signbit lv))
    (if (/= (logand lv signbit) 0)
        (- (the (signed-byte 64) lv) (the (signed-byte 64) (ash 1 width)))
        (the (signed-byte 64) lv))))

(defun crx-set-cf (cpu c f)
  "Update PSR.C and PSR.F flags in CPU."
  (declare (type crx-cpu cpu) (type u8 c f))
  (let ((clear-mask (logxor #xFFFFFFFF (logior (ash 1 +psr-c+) (ash 1 +psr-f+))))
        (bits (logior (if (/= c 0) (ash 1 +psr-c+) 0)
                      (if (/= f 0) (ash 1 +psr-f+) 0))))
    (declare (type u32 clear-mask bits))
    (setf (crx-cpu-psr cpu) (logior (logand (crx-cpu-psr cpu) clear-mask) bits)))
  0)

(defun crx-cmp-flags (cpu width src dst)
  "Update PSR Z, L, N from comparing DST against SRC at WIDTH bits (8, 16, 32)."
  (declare (type crx-cpu cpu) (type u8 width) (type u32 src dst))
  (let* ((mask (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
         (ud (logand dst mask))
         (us (logand src mask))
         (sd (crx-sign32 ud width))
         (ss (crx-sign32 us width))
         (z (if (= ud us) (ash 1 +psr-z+) 0))
         (l (if (> ud us) (ash 1 +psr-l+) 0))
         (n (if (> sd ss) (ash 1 +psr-n+) 0))
         (clear-mask (logxor #xFFFFFFFF (logior (ash 1 +psr-z+) (ash 1 +psr-l+) (ash 1 +psr-n+)))))
    (declare (type u32 mask ud us z l n clear-mask)
             (type (signed-byte 64) sd ss))
    (setf (crx-cpu-psr cpu) (logior (logand (crx-cpu-psr cpu) clear-mask) z l n)))
  0)

(defmacro crx-read-gpr-w (idx width)
  "Read low WIDTH bits (8, 16, 32) of GPR IDX."
  (case width
    (8  `(logand (reg gpr ,idx) #xFF))
    (16 `(logand (reg gpr ,idx) #xFFFF))
    (t  `(reg gpr ,idx))))

(defmacro crx-write-gpr-w (idx width val)
  "Write low WIDTH bits of VAL into GPR IDX, preserving upper bits for 8/16-bit writes."
  (case width
    (8  `(let ((__i ,idx) (__v (logand ,val #xFF)))
           (set-reg gpr __i (logior (logand (reg gpr __i) #xFFFFFF00) __v))))
    (16 `(let ((__i ,idx) (__v (logand ,val #xFFFF)))
           (set-reg gpr __i (logior (logand (reg gpr __i) #xFFFF0000) __v))))
    (t  `(set-reg gpr ,idx (wrap 32 ,val)))))

(defmacro crx-w2 ()
  "Fetch third 16-bit halfword w2 at insn-pc + 4 for 48-bit CRX instructions."
  `(mem 16 (wrap 32 (+ (insn-pc) 4))))

(defmacro crx-i32 (w1)
  "Assemble 32-bit immediate/displacement from w1 (upper 16) and w2 (lower 16)."
  `(logior (ash (logand ,w1 #xFFFF) 16) (crx-w2)))

(defun crx-read-preg (cpu idx)
  "Read CRX processor/special register IDX for mfpr."
  (declare (type crx-cpu cpu) (type (unsigned-byte 8) idx))
  (cond
    ((<= idx #x0F) (aref (crx-cpu-r cpu) idx))
    ((= idx #x10)  (crx-cpu-hi cpu))
    ((= idx #x11)  (crx-cpu-lo cpu))
    ((= idx #x12)  (crx-cpu-psr cpu))
    ((= idx #x13)  (crx-cpu-intbase cpu))
    ((= idx #x14)  (crx-cpu-isp cpu))
    ((= idx #x15)  (crx-cpu-cfg cpu))
    ((= idx #x16)  (crx-cpu-cpcfg cpu))
    ((= idx #x17)  (crx-cpu-cen cpu))
    ((and (>= idx #x80) (<= idx #x8F)) (aref (crx-cpu-u cpu) (logand idx #xF)))
    ((= idx #x90)  (crx-cpu-uhi cpu))
    ((= idx #x91)  (crx-cpu-ulo cpu))
    (t 0)))

(defun crx-write-preg (cpu idx val)
  "Write 32-bit VAL to CRX processor/special register IDX for mtpr."
  (declare (type crx-cpu cpu) (type (unsigned-byte 8) idx) (type u32 val))
  (cond
    ((<= idx #x0F) (setf (aref (crx-cpu-r cpu) idx) val))
    ((= idx #x10)  (setf (crx-cpu-hi cpu) val))
    ((= idx #x11)  (setf (crx-cpu-lo cpu) val))
    ((= idx #x12)  (setf (crx-cpu-psr cpu) val))
    ((= idx #x13)  (setf (crx-cpu-intbase cpu) val))
    ((= idx #x14)  (setf (crx-cpu-isp cpu) val))
    ((= idx #x15)  (setf (crx-cpu-cfg cpu) val))
    ((= idx #x16)  (setf (crx-cpu-cpcfg cpu) val))
    ((= idx #x17)  (setf (crx-cpu-cen cpu) val))
    ((and (>= idx #x80) (<= idx #x8F)) (setf (aref (crx-cpu-u cpu) (logand idx #xF)) val))
    ((= idx #x90)  (setf (crx-cpu-uhi cpu) val))
    ((= idx #x91)  (setf (crx-cpu-ulo cpu) val)))
  0)
