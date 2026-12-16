;;;; alu.lisp - STM8 8-bit/16-bit ALU operations, multiply/divide, and branch condition evaluation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.stm8)

;;; ---- Branch Condition Evaluation (PM0044) ----

(defun stm8-cond-p (prefix op cc)
  "Evaluate STM8 conditional jump condition for PREFIX (0 or #x90), OP (#x20..#x2F), and CC."
  (declare (type u8 prefix op cc))
  (let ((c  (if (/= (logand cc +cc-c+)  0) 1 0))
        (z  (if (/= (logand cc +cc-z+)  0) 1 0))
        (n  (if (/= (logand cc +cc-n+)  0) 1 0))
        (h  (if (/= (logand cc +cc-h+)  0) 1 0))
        (v  (if (/= (logand cc +cc-v+)  0) 1 0))
        (i0 (if (/= (logand cc +cc-i0+) 0) 1 0))
        (i1 (if (/= (logand cc +cc-i1+) 0) 1 0)))
    (declare (type u8 c z n h v i0 i1))
    (if (= prefix #x90)
        (case op
          (#x28 (= h 0))                     ; JRNH
          (#x29 (/= h 0))                    ; JRH
          (#x2C (not (and (= i0 1) (= i1 1)))) ; JRNM
          (#x2D (and (= i0 1) (= i1 1)))     ; JRM
          (#x2E (= i0 0))                    ; JRIL (interrupt pin low semantics -> i0/ext)
          (#x2F (/= i0 0))                   ; JRIH
          (t nil))
        (case op
          (#x20 t)                           ; JRA / JRT
          (#x21 nil)                         ; JRF
          (#x22 (and (= c 0) (= z 0)))       ; JRUGT
          (#x23 (or (/= c 0) (/= z 0)))      ; JRULE
          (#x24 (= c 0))                     ; JRNC / JRUGE
          (#x25 (/= c 0))                    ; JRC / JRULT
          (#x26 (= z 0))                     ; JRNE
          (#x27 (= z 1))                     ; JREQ
          (#x28 (= v 0))                     ; JRNV
          (#x29 (= v 1))                     ; JRV
          (#x2A (= n 0))                     ; JRPL
          (#x2B (= n 1))                     ; JRMI
          (#x2C (and (= z 0) (= (logxor n v) 0))) ; JRSGT
          (#x2D (or (= z 1) (/= (logxor n v) 0))) ; JRSLE
          (#x2E (= (logxor n v) 0))          ; JRSGE
          (#x2F (/= (logxor n v) 0))         ; JRSLT
          (t nil)))))

;;; ---- 8-bit ALU & Shift Helpers ----

(defun stm8-add8 (cpu a b cin update-hc)
  (declare (type stm8-cpu cpu) (type u8 a b cin update-hc))
  (let* ((cc (logand cin 1))
         (sum (+ (the u16 a) (the u16 b) (the u16 cc)))
         (res (logand sum #xFF))
         (hf (if (> (+ (logand a #xF) (logand b #xF) cc) #xF) +cc-h+ 0))
         (vf (if (and (= (logand a #x80) (logand b #x80))
                      (/= (logand a #x80) (logand res #x80)))
                 +cc-v+ 0))
         (nf (if (/= (logand res #x80) 0) +cc-n+ 0))
         (zf (if (= res 0) +cc-z+ 0))
         (cf (if (> sum #xFF) +cc-c+ 0))
         (mask (logior +cc-v+ +cc-n+ +cc-z+ +cc-c+
                       (if (/= update-hc 0) +cc-h+ 0)))
         (bits (logior vf nf zf cf (if (/= update-hc 0) hf 0))))
    (declare (type u16 sum) (type u8 cc res hf vf nf zf cf mask bits))
    (setf (stm8-cpu-cc cpu) (logior (logand (stm8-cpu-cc cpu) (logxor #xFF mask)) bits))
    res))

(defun stm8-sub8 (cpu a b bin)
  "Compute A - B - BIN, updating V, N, Z, C."
  (declare (type stm8-cpu cpu) (type u8 a b bin))
  (let* ((bb (logand bin 1))
         (diff (- (the (signed-byte 32) a) (the (signed-byte 32) b) (the (signed-byte 32) bb)))
         (res (logand diff #xFF))
         (vf (if (and (/= (logand a #x80) (logand b #x80))
                      (/= (logand a #x80) (logand res #x80)))
                 +cc-v+ 0))
         (nf (if (/= (logand res #x80) 0) +cc-n+ 0))
         (zf (if (= res 0) +cc-z+ 0))
         (cf (if (< diff 0) +cc-c+ 0))
         (mask (logior +cc-v+ +cc-n+ +cc-z+ +cc-c+)))
    (declare (type (signed-byte 32) diff) (type u8 bb res vf nf zf cf mask))
    (setf (stm8-cpu-cc cpu) (logior (logand (stm8-cpu-cc cpu) (logxor #xFF mask))
                                    (logior vf nf zf cf)))
    res))

(defun stm8-neg8 (cpu v)
  (declare (type stm8-cpu cpu) (type u8 v))
  (let* ((res (logand (- 256 (the u16 v)) #xFF))
         (vf (if (= v #x80) +cc-v+ 0))
         (cf (if (/= res 0) +cc-c+ 0))
         (nf (if (/= (logand res #x80) 0) +cc-n+ 0))
         (zf (if (= res 0) +cc-z+ 0))
         (mask (logior +cc-v+ +cc-n+ +cc-z+ +cc-c+)))
    (declare (type u8 res vf cf nf zf mask))
    (setf (stm8-cpu-cc cpu) (logior (logand (stm8-cpu-cc cpu) (logxor #xFF mask))
                                    (logior vf nf zf cf)))
    res))

(defun stm8-cpl8 (cpu v)
  (declare (type stm8-cpu cpu) (type u8 v))
  (let ((res (logxor v #xFF)))
    (declare (type u8 res))
    (stm8-set-cc-nz cpu res 0)
    (stm8-set-cc-flag cpu +cc-c+ 1)
    res))

(defun stm8-inc8 (cpu v)
  (declare (type stm8-cpu cpu) (type u8 v))
  (let* ((res (logand (1+ (the u16 v)) #xFF))
         (vf (if (= v #x7F) +cc-v+ 0))
         (nf (if (/= (logand res #x80) 0) +cc-n+ 0))
         (zf (if (= res 0) +cc-z+ 0))
         (mask (logior +cc-v+ +cc-n+ +cc-z+)))
    (declare (type u8 res vf nf zf mask))
    (setf (stm8-cpu-cc cpu) (logior (logand (stm8-cpu-cc cpu) (logxor #xFF mask))
                                    (logior vf nf zf)))
    res))

(defun stm8-dec8 (cpu v)
  (declare (type stm8-cpu cpu) (type u8 v))
  (let* ((res (logand (1- (the (signed-byte 16) v)) #xFF))
         (vf (if (= v #x80) +cc-v+ 0))
         (nf (if (/= (logand res #x80) 0) +cc-n+ 0))
         (zf (if (= res 0) +cc-z+ 0))
         (mask (logior +cc-v+ +cc-n+ +cc-z+)))
    (declare (type u8 res vf nf zf mask))
    (setf (stm8-cpu-cc cpu) (logior (logand (stm8-cpu-cc cpu) (logxor #xFF mask))
                                    (logior vf nf zf)))
    res))

(defun stm8-shift8 (cpu sub v)
  "Execute unary shift/rotate SUB (#x4 srl, #x6 rrc, #x7 sra, #x8 sll, #x9 rlc) on 8-bit V."
  (declare (type stm8-cpu cpu) (type u8 sub v))
  (let ((cin (if (/= (logand (stm8-cpu-cc cpu) +cc-c+) 0) 1 0))
        (cout 0)
        (res 0))
    (declare (type u8 cin cout res))
    (case sub
      (#x4 (setq cout (logand v 1) res (ash v -1))) ; SRL
      (#x6 (setq cout (logand v 1) res (logior (ash v -1) (ash cin 7)))) ; RRC
      (#x7 (setq cout (logand v 1) res (logior (ash v -1) (logand v #x80)))) ; SRA
      (#x8 (setq cout (logand (ash v -7) 1) res (logand (ash v 1) #xFF))) ; SLL/SLA
      (#x9 (setq cout (logand (ash v -7) 1) res (logior (logand (ash v 1) #xFF) cin))) ; RLC
      (t   (setq res v)))
    (stm8-set-cc-nz cpu res 0)
    (stm8-set-cc-flag cpu +cc-c+ cout)
    res))

(defun stm8-rmw8 (cpu sub v)
  "Execute unary RMW op SUB (low nibble 0..F) on 8-bit V; return (u8 result)."
  (declare (type stm8-cpu cpu) (type u8 sub v))
  (case sub
    (#x0 (stm8-neg8 cpu v))
    (#x3 (stm8-cpl8 cpu v))
    ((#x4 #x6 #x7 #x8 #x9) (stm8-shift8 cpu sub v))
    (#xA (stm8-dec8 cpu v))
    (#xC (stm8-inc8 cpu v))
    (#xD (stm8-set-cc-nz cpu v 0) v) ; TNZ
    (#xE (let ((res (logior (ash (logand v #x0F) 4) (ash v -4)))) ; SWAP
           (declare (type u8 res))
           (stm8-set-cc-nz cpu res 0)
           res))
    (#xF (stm8-set-cc-nz cpu 0 0) 0) ; CLR
    (t v)))

;;; ---- 16-bit ALU & Shift Helpers ----

(defun stm8-addw (cpu a b)
  (declare (type stm8-cpu cpu) (type u16 a b))
  (let* ((sum (+ (the u32 a) (the u32 b)))
         (res (logand sum #xFFFF))
         (hf (if (> (+ (logand a #xFF) (logand b #xFF)) #xFF) +cc-h+ 0))
         (vf (if (and (= (logand a #x8000) (logand b #x8000))
                      (/= (logand a #x8000) (logand res #x8000)))
                 +cc-v+ 0))
         (nf (if (/= (logand res #x8000) 0) +cc-n+ 0))
         (zf (if (= res 0) +cc-z+ 0))
         (cf (if (> sum #xFFFF) +cc-c+ 0))
         (mask (logior +cc-v+ +cc-h+ +cc-n+ +cc-z+ +cc-c+)))
    (declare (type u32 sum) (type u16 res) (type u8 hf vf nf zf cf mask))
    (setf (stm8-cpu-cc cpu) (logior (logand (stm8-cpu-cc cpu) (logxor #xFF mask))
                                    (logior vf hf nf zf cf)))
    res))

(defun stm8-subw (cpu a b)
  (declare (type stm8-cpu cpu) (type u16 a b))
  (let* ((diff (- (the (signed-byte 32) a) (the (signed-byte 32) b)))
         (res (logand diff #xFFFF))
         (hf (if (< (logand a #xFF) (logand b #xFF)) +cc-h+ 0))
         (vf (if (and (/= (logand a #x8000) (logand b #x8000))
                      (/= (logand a #x8000) (logand res #x8000)))
                 +cc-v+ 0))
         (nf (if (/= (logand res #x8000) 0) +cc-n+ 0))
         (zf (if (= res 0) +cc-z+ 0))
         (cf (if (< diff 0) +cc-c+ 0))
         (mask (logior +cc-v+ +cc-h+ +cc-n+ +cc-z+ +cc-c+)))
    (declare (type (signed-byte 32) diff) (type u16 res) (type u8 hf vf nf zf cf mask))
    (setf (stm8-cpu-cc cpu) (logior (logand (stm8-cpu-cc cpu) (logxor #xFF mask))
                                    (logior vf hf nf zf cf)))
    res))

(defun stm8-rmw16 (cpu sub v)
  "Execute 16-bit unary op SUB (#x0..#xF) on X/Y value V."
  (declare (type stm8-cpu cpu) (type u8 sub) (type u16 v))
  (let ((cin (if (/= (logand (stm8-cpu-cc cpu) +cc-c+) 0) 1 0)))
    (declare (type u8 cin))
    (case sub
      (#x0 (let* ((res (logand (- 65536 (the u32 v)) #xFFFF))
                  (vf (if (= v #x8000) +cc-v+ 0))
                  (cf (if (/= res 0) +cc-c+ 0))
                  (nf (if (/= (logand res #x8000) 0) +cc-n+ 0))
                  (zf (if (= res 0) +cc-z+ 0))
                  (mask (logior +cc-v+ +cc-n+ +cc-z+ +cc-c+)))
             (declare (type u16 res) (type u8 vf cf nf zf mask))
             (setf (stm8-cpu-cc cpu) (logior (logand (stm8-cpu-cc cpu) (logxor #xFF mask))
                                             (logior vf nf zf cf)))
             res))
      (#x3 (let ((res (logxor v #xFFFF)))
             (declare (type u16 res))
             (stm8-set-cc-nz cpu res 1)
             (stm8-set-cc-flag cpu +cc-c+ 1)
             res))
      (#x4 (let ((res (ash v -1)) (cout (logand v 1)))
             (declare (type u16 res) (type u8 cout))
             (stm8-set-cc-nz cpu res 1) (stm8-set-cc-flag cpu +cc-c+ cout) res))
      (#x6 (let ((res (logior (ash v -1) (ash (the u16 cin) 15))) (cout (logand v 1)))
             (declare (type u16 res) (type u8 cout))
             (stm8-set-cc-nz cpu res 1) (stm8-set-cc-flag cpu +cc-c+ cout) res))
      (#x7 (let ((res (logior (ash v -1) (logand v #x8000))) (cout (logand v 1)))
             (declare (type u16 res) (type u8 cout))
             (stm8-set-cc-nz cpu res 1) (stm8-set-cc-flag cpu +cc-c+ cout) res))
      (#x8 (let ((res (logand (ash v 1) #xFFFF)) (cout (logand (ash v -15) 1)))
             (declare (type u16 res) (type u8 cout))
             (stm8-set-cc-nz cpu res 1) (stm8-set-cc-flag cpu +cc-c+ cout) res))
      (#x9 (let ((res (logior (logand (ash v 1) #xFFFF) cin)) (cout (logand (ash v -15) 1)))
             (declare (type u16 res) (type u8 cout))
             (stm8-set-cc-nz cpu res 1) (stm8-set-cc-flag cpu +cc-c+ cout) res))
      (#xA (let ((res (logand (1- (the (signed-byte 32) v)) #xFFFF)))
             (declare (type u16 res))
             (stm8-set-cc-nz cpu res 1)
             (stm8-set-cc-flag cpu +cc-v+ (if (= v #x8000) 1 0))
             res))
      (#xC (let ((res (logand (1+ (the u32 v)) #xFFFF)))
             (declare (type u16 res))
             (stm8-set-cc-nz cpu res 1)
             (stm8-set-cc-flag cpu +cc-v+ (if (= v #x7FFF) 1 0))
             res))
      (#xD (stm8-set-cc-nz cpu v 1) v)
      (#xE (let ((res (logior (ash (logand v #xFF) 8) (ash v -8))))
             (declare (type u16 res))
             (stm8-set-cc-nz cpu res 1)
             res))
      (#xF (stm8-set-cc-nz cpu 0 1) 0)
      (t v))))
