;;;; alu.lisp - CRX arithmetic, logic, shift, rotate, multiply/MAC, and bit ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

;;; ---- Helpers for CRX arithmetic / MAC / bit manipulation ----

(defun crx-alu-add (cpu width dst src carry set-flags)
  "Compute DST + SRC + CARRY at WIDTH (8/16/32), optionally updating C and F."
  (declare (type crx-cpu cpu) (type u8 width carry set-flags) (type u32 dst src))
  (let* ((mask (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
         (sign (ash 1 (1- width)))
         (a (logand dst mask))
         (b (logand src mask))
         (cc (logand carry 1))
         (sum (+ (the (unsigned-byte 64) a) (the (unsigned-byte 64) b) (the (unsigned-byte 64) cc)))
         (res (logand sum mask)))
    (declare (type u32 mask sign a b res) (type u8 cc) (type (unsigned-byte 64) sum))
    (when (/= set-flags 0)
      (let ((cbit (if (> sum (the (unsigned-byte 64) mask)) 1 0))
            (fbit (if (and (= (logand a sign) (logand b sign))
                           (/= (logand a sign) (logand res sign)))
                      1 0)))
        (declare (type u8 cbit fbit))
        (crx-set-cf cpu cbit fbit)))
    res))

(defun crx-alu-sub (cpu width dst src borrow set-flags)
  "Compute DST - SRC - BORROW at WIDTH (8/16/32), updating C and F."
  (declare (type crx-cpu cpu) (type u8 width borrow set-flags) (type u32 dst src))
  (let* ((mask (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
         (sign (ash 1 (1- width)))
         (a (logand dst mask))
         (b (logand src mask))
         (cc (logand borrow 1))
         (sub (+ (the (unsigned-byte 64) b) (the (unsigned-byte 64) cc)))
         (res (logand (wrap 32 (- (the (signed-byte 64) a) (the (signed-byte 64) sub))) mask)))
    (declare (type u32 mask sign a b res) (type u8 cc) (type (unsigned-byte 64) sub))
    (when (/= set-flags 0)
      (let ((cbit (if (< (the (unsigned-byte 64) a) sub) 1 0))
            (fbit (if (and (/= (logand a sign) (logand b sign))
                           (/= (logand a sign) (logand res sign)))
                      1 0)))
        (declare (type u8 cbit fbit))
        (crx-set-cf cpu cbit fbit)))
    res))

(defun crx-alu-op (cpu opc width rd-val src-val)
  "Execute CRX arithmetic opcode OPC (0..10) at WIDTH bits; returns result u32."
  (declare (type crx-cpu cpu) (type u8 opc width) (type u32 rd-val src-val))
  (let* ((mask (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
         (a (logand rd-val mask))
         (b (logand src-val mask)))
    (declare (type u32 mask a b))
    (case opc
      (0  (crx-alu-add cpu width a b 0 0))                                   ; addu
      (1  (crx-alu-add cpu width a b 0 1))                                   ; add
      (2  (crx-alu-add cpu width a b (crx-psr-flag (crx-cpu-psr cpu) +psr-c+) 1)) ; addc
      (3  (logand a b))                                                      ; and
      (4  (progn (crx-cmp-flags cpu width b a) a))                           ; cmp
      (5  b)                                                                 ; mov
      (6  (logior a b))                                                      ; or
      (7  (crx-alu-sub cpu width a b 0 1))                                   ; sub
      (8  (crx-alu-sub cpu width a b (crx-psr-flag (crx-cpu-psr cpu) +psr-c+) 1)) ; subc
      (9  (logxor a b))                                                      ; xor
      (t  (logand (wrap 32 (* (the (unsigned-byte 64) a)
                              (the (unsigned-byte 64) b)))
                  mask)))))                                                  ; mul

(defun crx-mac64-add (cpu prod)
  "Accumulate signed 64-bit PROD into 64-bit HI:LO accumulator."
  (declare (type crx-cpu cpu) (type (signed-byte 64) prod))
  (let* ((acc (the (signed-byte 64)
                   (logior (ash (the (signed-byte 64) (crx-cpu-hi cpu)) 32)
                           (the (unsigned-byte 64) (crx-cpu-lo cpu)))))
         (next (+ acc prod)))
    (declare (type (signed-byte 64) acc next))
    (setf (crx-cpu-lo cpu) (logand next #xFFFFFFFF)
          (crx-cpu-hi cpu) (logand (ash next -32) #xFFFFFFFF)))
  0)

(defun crx-rot (val amt width dir)
  "Rotate low WIDTH bits of VAL left (DIR=0) or right (DIR=1) by AMT."
  (declare (type u32 val) (type u8 amt width dir))
  (let* ((mask (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
         (v (logand val mask))
         (a (mod amt width)))
    (declare (type u32 mask v) (type u8 a))
    (if (= a 0)
        v
        (if (= dir 0)
            (logand (logior (ash v a) (ash v (- a width))) mask)
            (logand (logior (ash v (- a)) (ash v (- width a))) mask)))))

(defun crx-cnt-lead (val bit width)
  "Count leading BIT (0 or 1) bits in low WIDTH bits of VAL."
  (declare (type u32 val) (type u8 bit width))
  (let ((c 0)
        (pos (1- width)))
    (declare (type u8 c) (type (signed-byte 16) pos))
    (loop while (and (>= pos 0) (= (logand (ash val (- pos)) 1) bit))
          do (setq c (1+ c) pos (1- pos)))
    c))

(defun crx-popcnt (val width)
  "Count 1 bits in low WIDTH bits of VAL."
  (declare (type u32 val) (type u8 width))
  (let ((c 0) (v val))
    (declare (type u8 c) (type u32 v))
    (dotimes (i width)
      (when (/= (logand v 1) 0) (setq c (1+ c)))
      (setq v (ash v -1)))
    c))

(defun crx-sra (val amt width)
  "Arithmetic right shift of WIDTH-bit value VAL by AMT."
  (declare (type u32 val) (type u8 amt width))
  (let ((mask (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
        (sv (crx-sign32 val width)))
    (declare (type u32 mask) (type (signed-byte 64) sv))
    (logand (ash sv (- amt)) mask)))

(defun crx-abs (val width)
  "Absolute value of signed WIDTH-bit VAL modulo 2^WIDTH."
  (declare (type u32 val) (type u8 width))
  (let ((mask (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
        (sv (crx-sign32 val width)))
    (declare (type u32 mask) (type (signed-byte 64) sv))
    (logand (if (< sv 0) (- sv) sv) mask)))

;;; ---- 1. Arithmetic families (cst4 / i16 / i32 escapes + reg-reg) ----

(defmacro def-crx-arith-family (prefix base width allow-i32)
  "Define cst4/i16/(i32) and reg-reg CRX arithmetic opcodes for WIDTH starting at BASE."
  (let ((specs '((0 "addu") (1 "add") (2 "addc") (3 "and") (4 "cmp")
                 (5 "mov")  (6 "or")  (7 "sub")  (8 "subc") (9 "xor") (10 "mul"))))
    `(progn
       ,@(mapcar
          (lambda (sp)
            (let* ((sub (first sp))
                   (stem (second sp))
                   (opc-imm (+ base sub))
                   (opc-reg (+ base #x40 sub))
                   (n-imm (intern (format nil "~:@(~A~A-IMM~)" prefix stem)))
                   (n-reg (intern (format nil "~:@(~A~A-REG~)" prefix stem)))
                   (pat-imm (format nil "~8,'0B s4:4 rd:4 w1:16" opc-imm))
                   (pat-reg (format nil "~8,'0B rs:4 rd:4 ----------------" opc-reg)))
              `(progn
                 (defcrx ,n-imm ,pat-imm
                   (:asm ,(format nil "~A~A" stem (ecase width (8 "b") (16 "w") (32 "d"))) s4 rd w1)
                   (let ((imm 0))
                     (declare (type u32 imm))
                     (cond
                       ((= s4 14) (setq imm (wrap 32 (sext 16 w1))))
                       ,@(if allow-i32
                             `(((= s4 15) (setq imm (crx-i32 w1))))
                             `(((= s4 15) (raise :illegal))))
                       (t (setq imm (crx-cst4 s4))))
                     (let ((res (crx-alu-op cpu ,sub ,width (crx-read-gpr-w rd ,width) imm)))
                       (declare (type u32 res))
                       (when (/= ,sub 4) (crx-write-gpr-w rd ,width res)))))
                 (defcrx ,n-reg ,pat-reg
                   (:asm ,(format nil "~A~A" stem (ecase width (8 "b") (16 "w") (32 "d"))) rs rd)
                   (let ((res (crx-alu-op cpu ,sub ,width (crx-read-gpr-w rd ,width) (crx-read-gpr-w rs ,width))))
                     (declare (type u32 res))
                     (when (/= ,sub 4) (crx-write-gpr-w rd ,width res)))))))
          specs))))

(def-crx-arith-family crx-b #x00 8  nil)
(def-crx-arith-family crx-w #x10 16 nil)
(def-crx-arith-family crx-d #x20 32 t)

;;; ---- 2. Shift & rotate instructions ----

;; Byte shifts/rot: 0x1F8..0x1FB (ui3), 0x4D..0x4F (reg)
(defcrx sllb-i "111111000 u3:3 rd:4 ----------------"
  (:asm "sllb" u3 rd)
  (crx-write-gpr-w rd 8 (ash (crx-read-gpr-w rd 8) u3)))
(defcrx srlb-i "111111001 u3:3 rd:4 ----------------"
  (:asm "srlb" u3 rd)
  (crx-write-gpr-w rd 8 (ash (crx-read-gpr-w rd 8) (- u3))))
(defcrx srab-i "111111010 u3:3 rd:4 ----------------"
  (:asm "srab" u3 rd)
  (crx-write-gpr-w rd 8 (crx-sra (crx-read-gpr-w rd 8) u3 8)))
(defcrx rotb-i "111111011 u3:3 rd:4 ----------------"
  (:asm "rotb" u3 rd)
  (crx-write-gpr-w rd 8 (crx-rot (crx-read-gpr-w rd 8) u3 8 1)))

(defcrx sllb-r "01001101 rs:4 rd:4 ----------------"
  (:asm "sllb" rs rd)
  (crx-write-gpr-w rd 8 (ash (crx-read-gpr-w rd 8) (logand (reg gpr rs) 7))))
(defcrx srlb-r "01001110 rs:4 rd:4 ----------------"
  (:asm "srlb" rs rd)
  (crx-write-gpr-w rd 8 (ash (crx-read-gpr-w rd 8) (- (logand (reg gpr rs) 7)))))
(defcrx srab-r "01001111 rs:4 rd:4 ----------------"
  (:asm "srab" rs rd)
  (crx-write-gpr-w rd 8 (crx-sra (crx-read-gpr-w rd 8) (logand (reg gpr rs) 7) 8)))

;; Word shifts/rot: 0xB6..0xB9 (ui4), 0x5D..0x5F (reg)
(defcrx sllw-i "10110110 u4:4 rd:4 ----------------"
  (:asm "sllw" u4 rd)
  (crx-write-gpr-w rd 16 (ash (crx-read-gpr-w rd 16) u4)))
(defcrx srlw-i "10110111 u4:4 rd:4 ----------------"
  (:asm "srlw" u4 rd)
  (crx-write-gpr-w rd 16 (ash (crx-read-gpr-w rd 16) (- u4))))
(defcrx sraw-i "10111000 u4:4 rd:4 ----------------"
  (:asm "sraw" u4 rd)
  (crx-write-gpr-w rd 16 (crx-sra (crx-read-gpr-w rd 16) u4 16)))
(defcrx rotw-i "10111001 u4:4 rd:4 ----------------"
  (:asm "rotw" u4 rd)
  (crx-write-gpr-w rd 16 (crx-rot (crx-read-gpr-w rd 16) u4 16 1)))

(defcrx sllw-r "01011101 rs:4 rd:4 ----------------"
  (:asm "sllw" rs rd)
  (crx-write-gpr-w rd 16 (ash (crx-read-gpr-w rd 16) (logand (reg gpr rs) 15))))
(defcrx srlw-r "01011110 rs:4 rd:4 ----------------"
  (:asm "srlw" rs rd)
  (crx-write-gpr-w rd 16 (ash (crx-read-gpr-w rd 16) (- (logand (reg gpr rs) 15)))))
(defcrx sraw-r "01011111 rs:4 rd:4 ----------------"
  (:asm "sraw" rs rd)
  (crx-write-gpr-w rd 16 (crx-sra (crx-read-gpr-w rd 16) (logand (reg gpr rs) 15) 16)))

;; Dword shifts/rot: 0x78..0x7A (ui5, 7-bit top), 0x6D..0x6F (reg), 0x180478 (rotd ui5)
(defcrx slld-i "1111000 u5:5 rd:4 ----------------"
  (:asm "slld" u5 rd)
  (set-reg gpr rd (wrap 32 (ash (reg gpr rd) u5))))
(defcrx srld-i "1111001 u5:5 rd:4 ----------------"
  (:asm "srld" u5 rd)
  (set-reg gpr rd (wrap 32 (ash (reg gpr rd) (- u5)))))
(defcrx srad-i "1111010 u5:5 rd:4 ----------------"
  (:asm "srad" u5 rd)
  (set-reg gpr rd (crx-sra (reg gpr rd) u5 32)))
(defcrx rotd-i "00110000 00001000 1111000 u5:5 rd:4"
  (:asm "rotd" u5 rd)
  (set-reg gpr rd (crx-rot (reg gpr rd) u5 32 1)))

(defcrx slld-r "01101101 rs:4 rd:4 ----------------"
  (:asm "slld" rs rd)
  (set-reg gpr rd (wrap 32 (ash (reg gpr rd) (logand (reg gpr rs) 31)))))
(defcrx srld-r "01101110 rs:4 rd:4 ----------------"
  (:asm "srld" rs rd)
  (set-reg gpr rd (wrap 32 (ash (reg gpr rd) (- (logand (reg gpr rs) 31))))))
(defcrx srad-r "01101111 rs:4 rd:4 ----------------"
  (:asm "srad" rs rd)
  (set-reg gpr rd (crx-sra (reg gpr rd) (logand (reg gpr rs) 31) 32)))

;;; ---- 3. SCond (0xBB cc rd) and CMOVccD (0x3008 70..7D) ----

(defcrx scond "1011 1011 cc:4 rd:4 ----------------"
  (:asm "scond" cc rd)
  (when (> cc 13) (raise :illegal))
  (set-reg gpr rd (if (crx-cond-p cc (crx-cpu-psr cpu)) 1 0)))

(defcrx cmovcond "00110000 00001000 0111 cc:4 rs:4 rd:4"
  (:asm "cmov" cc rs rd)
  (when (> cc 13) (raise :illegal))
  (when (crx-cond-p cc (crx-cpu-psr cpu))
    (set-reg gpr rd (reg gpr rs))))

;;; ---- 4. Register-to-register extensions, swaps, multiplies, MAC, DSP ----

(defcrx sextbw "00110000 00001000 00110000 rs:4 rd:4"
  (:asm "sextbw" rs rd)
  (crx-write-gpr-w rd 16 (logand (wrap 32 (sext 8 (logand (reg gpr rs) #xFF))) #xFFFF)))
(defcrx sextbd "00110000 00001000 00110001 rs:4 rd:4"
  (:asm "sextbd" rs rd)
  (set-reg gpr rd (wrap 32 (sext 8 (logand (reg gpr rs) #xFF)))))
(defcrx sextwd "00110000 00001000 00110010 rs:4 rd:4"
  (:asm "sextwd" rs rd)
  (set-reg gpr rd (wrap 32 (sext 16 (logand (reg gpr rs) #xFFFF)))))

(defcrx zextbw "00110000 00001000 00110100 rs:4 rd:4"
  (:asm "zextbw" rs rd)
  (crx-write-gpr-w rd 16 (logand (reg gpr rs) #xFF)))
(defcrx zextbd "00110000 00001000 00110101 rs:4 rd:4"
  (:asm "zextbd" rs rd)
  (set-reg gpr rd (logand (reg gpr rs) #xFF)))
(defcrx zextwd "00110000 00001000 00110110 rs:4 rd:4"
  (:asm "zextwd" rs rd)
  (set-reg gpr rd (logand (reg gpr rs) #xFFFF)))

(defcrx bswap "00110000 00001000 00111111 rs:4 rd:4"
  (:asm "bswap" rs rd)
  (let ((v (reg gpr rs)))
    (declare (type u32 v))
    (set-reg gpr rd
             (logior (ash (logand v #xFF) 24)
                     (ash (logand (ash v -8) #xFF) 16)
                     (ash (logand (ash v -16) #xFF) 8)
                     (logand (ash v -24) #xFF)))))

(defcrx mulsbw "00110000 00001000 00111011 rs:4 rd:4"
  (:asm "mulsbw" rs rd)
  (let ((a (crx-sign32 (reg gpr rs) 8))
        (b (crx-sign32 (reg gpr rd) 8)))
    (declare (type (signed-byte 64) a b))
    (crx-write-gpr-w rd 16 (logand (* a b) #xFFFF))))

(defcrx mulubw "00110000 00001000 00111100 rs:4 rd:4"
  (:asm "mulubw" rs rd)
  (crx-write-gpr-w rd 16 (logand (* (logand (reg gpr rs) #xFF) (logand (reg gpr rd) #xFF)) #xFFFF)))

(defcrx mulswd "00110000 00001000 00111101 rs:4 rd:4"
  (:asm "mulswd" rs rd)
  (let ((a (crx-sign32 (reg gpr rs) 16))
        (b (crx-sign32 (reg gpr rd) 16)))
    (declare (type (signed-byte 64) a b))
    (set-reg gpr rd (wrap 32 (* a b)))))

(defcrx muluwd "00110000 00001000 00111110 rs:4 rd:4"
  (:asm "muluwd" rs rd)
  (set-reg gpr rd (wrap 32 (* (the (unsigned-byte 64) (logand (reg gpr rs) #xFFFF))
                              (the (unsigned-byte 64) (logand (reg gpr rd) #xFFFF))))))

(defcrx mullsd "00110000 00001000 01100101 rs:4 rd:4"
  (:asm "mullsd" rs rd)
  (let* ((a (crx-sign32 (reg gpr rs) 32))
         (b (crx-sign32 (reg gpr rd) 32))
         (p (* a b)))
    (declare (type (signed-byte 64) a b p))
    (setf (crx-cpu-lo cpu) (logand p #xFFFFFFFF)
          (crx-cpu-hi cpu) (logand (ash p -32) #xFFFFFFFF))))

(defcrx mullud "00110000 00001000 01100110 rs:4 rd:4"
  (:asm "mullud" rs rd)
  (let* ((a (the (unsigned-byte 64) (reg gpr rs)))
         (b (the (unsigned-byte 64) (reg gpr rd)))
         (p (* a b)))
    (declare (type (unsigned-byte 64) a b p))
    (setf (crx-cpu-lo cpu) (logand p #xFFFFFFFF)
          (crx-cpu-hi cpu) (logand (ash p -32) #xFFFFFFFF))))

;; MAC family (0x40..0x42 b, 0x50..0x52 w, 0x60..0x62 d)
(defcrx macsb "00110000 00001000 01000000 rs:4 rd:4"
  (:asm "macsb" rs rd)
  (crx-mac64-add cpu (* (crx-sign32 (reg gpr rs) 8) (crx-sign32 (reg gpr rd) 8))))
(defcrx macub "00110000 00001000 01000001 rs:4 rd:4"
  (:asm "macub" rs rd)
  (crx-mac64-add cpu (the (signed-byte 64) (* (logand (reg gpr rs) #xFF) (logand (reg gpr rd) #xFF)))))
(defcrx macqb "00110000 00001000 01000010 rs:4 rd:4"
  (:asm "macqb" rs rd)
  (crx-mac64-add cpu (ash (* (crx-sign32 (reg gpr rs) 8) (crx-sign32 (reg gpr rd) 8)) 1)))

(defcrx macsw "00110000 00001000 01010000 rs:4 rd:4"
  (:asm "macsw" rs rd)
  (crx-mac64-add cpu (* (crx-sign32 (reg gpr rs) 16) (crx-sign32 (reg gpr rd) 16))))
(defcrx macuw "00110000 00001000 01010001 rs:4 rd:4"
  (:asm "macuw" rs rd)
  (crx-mac64-add cpu (the (signed-byte 64) (* (logand (reg gpr rs) #xFFFF) (logand (reg gpr rd) #xFFFF)))))
(defcrx macqw "00110000 00001000 01010010 rs:4 rd:4"
  (:asm "macqw" rs rd)
  (crx-mac64-add cpu (ash (* (crx-sign32 (reg gpr rs) 16) (crx-sign32 (reg gpr rd) 16)) 1)))

(defcrx macsd "00110000 00001000 01100000 rs:4 rd:4"
  (:asm "macsd" rs rd)
  (crx-mac64-add cpu (* (crx-sign32 (reg gpr rs) 32) (crx-sign32 (reg gpr rd) 32))))
(defcrx macud "00110000 00001000 01100001 rs:4 rd:4"
  (:asm "macud" rs rd)
  (crx-mac64-add cpu (the (signed-byte 64) (* (the (unsigned-byte 64) (reg gpr rs))
                                              (the (unsigned-byte 64) (reg gpr rd))))))
(defcrx macqd "00110000 00001000 01100010 rs:4 rd:4"
  (:asm "macqd" rs rd)
  (crx-mac64-add cpu (ash (* (crx-sign32 (reg gpr rs) 32) (crx-sign32 (reg gpr rd) 32)) 1)))

;; Reg2 DSP/scalar ALU ops: 0x3008 [8|9|A][0..E] rs rd (width 8 / 16 / 32)
(defmacro def-crx-dsp-family (prefix base width)
  `(progn
     (defcrx ,(intern (format nil "~:@(~A-MAXS~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" base)
       (:asm "maxs" rs rd)
       (let ((a (crx-sign32 (crx-read-gpr-w rd ,width) ,width))
             (b (crx-sign32 (crx-read-gpr-w rs ,width) ,width)))
         (declare (type (signed-byte 64) a b))
         (when (> b a) (crx-write-gpr-w rd ,width (crx-read-gpr-w rs ,width)))))
     (defcrx ,(intern (format nil "~:@(~A-MINS~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 1))
       (:asm "mins" rs rd)
       (let ((a (crx-sign32 (crx-read-gpr-w rd ,width) ,width))
             (b (crx-sign32 (crx-read-gpr-w rs ,width) ,width)))
         (declare (type (signed-byte 64) a b))
         (when (< b a) (crx-write-gpr-w rd ,width (crx-read-gpr-w rs ,width)))))
     (defcrx ,(intern (format nil "~:@(~A-MAXU~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 2))
       (:asm "maxu" rs rd)
       (let ((a (crx-read-gpr-w rd ,width)) (b (crx-read-gpr-w rs ,width)))
         (declare (type u32 a b))
         (when (> b a) (crx-write-gpr-w rd ,width b))))
     (defcrx ,(intern (format nil "~:@(~A-MINU~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 3))
       (:asm "minu" rs rd)
       (let ((a (crx-read-gpr-w rd ,width)) (b (crx-read-gpr-w rs ,width)))
         (declare (type u32 a b))
         (when (< b a) (crx-write-gpr-w rd ,width b))))
     (defcrx ,(intern (format nil "~:@(~A-ABS~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 4))
       (:asm "abs" rs rd)
       (crx-write-gpr-w rd ,width (crx-abs (crx-read-gpr-w rs ,width) ,width)))
     (defcrx ,(intern (format nil "~:@(~A-NEG~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 5))
       (:asm "neg" rs rd)
       (crx-write-gpr-w rd ,width (wrap 32 (- (the (signed-byte 64) (crx-read-gpr-w rs ,width))))))
     (defcrx ,(intern (format nil "~:@(~A-CNTL0~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 6))
       (:asm "cntl0" rs rd)
       (crx-write-gpr-w rd ,width (crx-cnt-lead (crx-read-gpr-w rs ,width) 0 ,width)))
     (defcrx ,(intern (format nil "~:@(~A-CNTL1~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 7))
       (:asm "cntl1" rs rd)
       (crx-write-gpr-w rd ,width (crx-cnt-lead (crx-read-gpr-w rs ,width) 1 ,width)))
     (defcrx ,(intern (format nil "~:@(~A-POPCNT~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 8))
       (:asm "popcnt" rs rd)
       (crx-write-gpr-w rd ,width (crx-popcnt (crx-read-gpr-w rs ,width) ,width)))
     (defcrx ,(intern (format nil "~:@(~A-ROTL~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 9))
       (:asm "rotl" rs rd)
       (crx-write-gpr-w rd ,width (crx-rot (crx-read-gpr-w rd ,width) (logand (reg gpr rs) 31) ,width 0)))
     (defcrx ,(intern (format nil "~:@(~A-ROTR~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 10))
       (:asm "rotr" rs rd)
       (crx-write-gpr-w rd ,width (crx-rot (crx-read-gpr-w rd ,width) (logand (reg gpr rs) 31) ,width 1)))
     (defcrx ,(intern (format nil "~:@(~A-MULQ~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 11))
       (:asm "mulq" rs rd)
       (let* ((a (crx-sign32 (crx-read-gpr-w rs ,width) ,width))
              (b (crx-sign32 (crx-read-gpr-w rd ,width) ,width)))
         (declare (type (signed-byte 64) a b))
         (crx-write-gpr-w rd ,width (wrap 32 (ash (* a b) (- 1 ,width))))))
     (defcrx ,(intern (format nil "~:@(~A-ADDQ~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 12))
       (:asm "addq" rs rd)
       (let* ((s (+ (crx-sign32 (crx-read-gpr-w rd ,width) ,width)
                    (crx-sign32 (crx-read-gpr-w rs ,width) ,width)))
              (hi (1- (ash 1 (1- ,width))))
              (lo (- (ash 1 (1- ,width)))))
         (declare (type (signed-byte 64) s hi lo))
         (crx-write-gpr-w rd ,width (wrap 32 (max lo (min hi s))))))
     (defcrx ,(intern (format nil "~:@(~A-SUBQ~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 13))
       (:asm "subq" rs rd)
       (let* ((s (- (crx-sign32 (crx-read-gpr-w rd ,width) ,width)
                    (crx-sign32 (crx-read-gpr-w rs ,width) ,width)))
              (hi (1- (ash 1 (1- ,width))))
              (lo (- (ash 1 (1- ,width)))))
         (declare (type (signed-byte 64) s hi lo))
         (crx-write-gpr-w rd ,width (wrap 32 (max lo (min hi s))))))
     (defcrx ,(intern (format nil "~:@(~A-CNTLS~)" prefix)) ,(format nil "00110000 00001000 ~8,'0B rs:4 rd:4" (+ base 14))
       (:asm "cntls" rs rd)
       (let* ((v (crx-read-gpr-w rs ,width))
              (sbit (logand (ash v (- (1- ,width))) 1)))
         (declare (type u32 v) (type u8 sbit))
         (crx-write-gpr-w rd ,width (crx-cnt-lead v sbit ,width))))))

(def-crx-dsp-family crx-dsp-b #x80 8)
(def-crx-dsp-family crx-dsp-w #x90 16)
(def-crx-dsp-family crx-dsp-d #xA0 32)

;; cbitd / sbitd / tbitd register variants (0x300838..0x3A and 0x18047B..0x7D)
(defcrx cbitd-reg "00110000 00001000 00111000 rs:4 rd:4"
  (:asm "cbitd" rs rd)
  (let ((b (logand (reg gpr rs) 31)))
    (declare (type u8 b))
    (crx-set-psr-bit cpu +psr-f+ (logand (ash (reg gpr rd) (- b)) 1))
    (set-reg gpr rd (logand (reg gpr rd) (wrap 32 (lognot (ash 1 b)))))))

(defcrx sbitd-reg "00110000 00001000 00111001 rs:4 rd:4"
  (:asm "sbitd" rs rd)
  (let ((b (logand (reg gpr rs) 31)))
    (declare (type u8 b))
    (crx-set-psr-bit cpu +psr-f+ (logand (ash (reg gpr rd) (- b)) 1))
    (set-reg gpr rd (logior (reg gpr rd) (ash 1 b)))))

(defcrx tbitd-reg "00110000 00001000 00111010 rs:4 rd:4"
  (:asm "tbitd" rs rd)
  (let ((b (logand (reg gpr rs) 31)))
    (declare (type u8 b))
    (crx-set-psr-bit cpu +psr-f+ (logand (ash (reg gpr rd) (- b)) 1))))

(defcrx cbitd-imm-reg "00110000 00001000 1111011 u5:5 rd:4"
  (:asm "cbitd" u5 rd)
  (crx-set-psr-bit cpu +psr-f+ (logand (ash (reg gpr rd) (- u5)) 1))
  (set-reg gpr rd (logand (reg gpr rd) (wrap 32 (lognot (ash 1 u5))))))

(defcrx sbitd-imm-reg "00110000 00001000 1111100 u5:5 rd:4"
  (:asm "sbitd" u5 rd)
  (crx-set-psr-bit cpu +psr-f+ (logand (ash (reg gpr rd) (- u5)) 1))
  (set-reg gpr rd (logior (reg gpr rd) (ash 1 u5))))

(defcrx tbitd-imm-reg "00110000 00001000 1111101 u5:5 rd:4"
  (:asm "tbitd" u5 rd)
  (crx-set-psr-bit cpu +psr-f+ (logand (ash (reg gpr rd) (- u5)) 1)))

;; ram / rim (field extract/insert bitfields: 0x3E0..0x3E8)
(defcrx ram-insn "001111100 p:5 q:5 m:5 rs:4 rd:4"
  (:asm "ram" p q m rs rd)
  (let* ((sv (reg gpr rs))
         (rot (crx-rot sv (mod (- 32 p) 32) 32 0))
         (w (1+ (logand (- q p) 31)))
         (mask (if (= w 32) #xFFFFFFFF (1- (ash 1 w)))))
    (declare (type u32 sv rot mask) (type u8 w))
    (set-reg gpr rd (logand rot mask))))

(defcrx rim-insn "001111101 p:5 q:5 m:5 rs:4 rd:4"
  (:asm "rim" p q m rs rd)
  (let* ((sv (crx-rot (reg gpr rs) p 32 0))
         (w (1+ (logand (- q p) 31)))
         (mask (ash (if (= w 32) #xFFFFFFFF (1- (ash 1 w))) p)))
    (declare (type u32 sv mask) (type u8 w))
    (set-reg gpr rd (logior (logand (reg gpr rd) (wrap 32 (lognot mask))) (logand sv mask)))))
