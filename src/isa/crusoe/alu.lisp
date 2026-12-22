;;;; alu.lisp - ALU0, ALU1, Special Register, and divstep core:definsn semantics for Crusoe VLIW.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

;;; Hardware-verified (TM5900 [BF-INSIDE]) operations:
(defcrusoe alu-addk     :alu1 #x008 :register  t "addk (hardware-verified)")
(defcrusoe alu-sari     :alu1 #x08B :immediate t "sari (hardware-verified)")
(defcrusoe alu-shli     :alu1 #x093 :immediate t "shli (hardware-verified)")
(defcrusoe alu-shlf1c   :alu1 #x095 :no-reg    t "shl_f1.c (hardware-verified)")
(defcrusoe alu-shri     :alu1 #x09B :immediate t "shri (hardware-verified)")
(defcrusoe alu-inc16c   :alu0 #x0C6 :no-reg    t "inc16.c (hardware-verified)")
(defcrusoe alu-inc32c   :alu0 #x0C7 :immediate t "inc32.c (hardware-verified)")
(defcrusoe alu-zxtb     :alu0 #x0C8 :register  t "zxtb (hardware-verified)")
(defcrusoe alu-shl1s    :alu0 #x0D3 :immediate t "shl1s (hardware-verified)")
(defcrusoe alu-shl1sf1c :alu0 #x0D5 :no-reg    t "shl1s_f1.c (hardware-verified)")
(defcrusoe alu-shl1sf2c :alu0 #x0D6 :no-reg    t "shl1s_f2.c (hardware-verified)")
(defcrusoe alu-shl1sc   :alu0 #x0D7 :immediate t "shl1s.c (hardware-verified)")
(defcrusoe alu-dec16c   :alu0 #x0F6 :no-reg    t "dec16.c (hardware-verified)")
(defcrusoe alu-dec32c   :alu0 #x0F7 :immediate t "dec32.c (hardware-verified)")
(defcrusoe alu-add      :alu0 #x100 :register  t "add (hardware-verified)")
(defcrusoe alu-addc     :alu0 #x104 :register  t "add.c (hardware-verified)")
(defcrusoe alu-andn     :alu1 #x110 :register  t "andn (hardware-verified)")
(defcrusoe alu-and      :alu0 #x120 :register  t "and (hardware-verified)")
(defcrusoe alu-andc     :alu0 #x124 :register  t "and.c (hardware-verified)")
(defcrusoe alu-sbb      :alu1 #x128 :register  t "sbb (hardware-verified)")
(defcrusoe alu-orc      :alu0 #x13C :register  t "or.c (hardware-verified)")
(defcrusoe alu-nop2-0   :alu0 #x148 :register  t "nop.2 ALU0 (hardware-verified)")
(defcrusoe alu-nop2-1   :alu1 #x148 :register  t "nop.2 ALU1 (hardware-verified)")
(defcrusoe alu-nop      :alu1 #x14B :immediate t "nop filler ALU1 (hardware-verified)")
(defcrusoe alu-andi2c   :alu1 #x163 :immediate t "andi_2.c (hardware-verified)")
(defcrusoe alu-sel2c2   :alu1 #x1A0 :register  t "sel_2.c2 (hardware-verified)")
(defcrusoe alu-selc2    :alu1 #x1A8 :register  t "sel.c2 (hardware-verified)")
(defcrusoe alu-andil2c  :alu0 #x1E3 :long-imm  t "andil_2.c (hardware-verified)")

;;; Image-inferred CMS 4.x operations (UNVERIFIED on silicon):
(defcrusoe alu-addi     :alu0 #x103 :immediate nil "addi (UNVERIFIED CMS image)")
(defcrusoe alu-addil    :alu0 #x183 :long-imm  nil "addil (UNVERIFIED CMS image)")
(defcrusoe alu-sub      :alu0 #x170 :register  nil "sub / cmp (UNVERIFIED CMS image)")
(defcrusoe alu-subi     :alu0 #x173 :immediate nil "subi / cmpi (UNVERIFIED CMS image)")
(defcrusoe alu-subil    :alu0 #x1F3 :long-imm  nil "subil / cmpil (UNVERIFIED CMS image)")
(defcrusoe alu-or       :alu0 #x138 :register  nil "or (UNVERIFIED CMS image)")
(defcrusoe alu-ori      :alu0 #x13B :immediate nil "ori (UNVERIFIED CMS image)")
(defcrusoe alu-oril     :alu0 #x1BB :long-imm  nil "oril (UNVERIFIED CMS image)")
(defcrusoe alu-xor      :alu0 #x118 :register  nil "xor (UNVERIFIED CMS image)")
(defcrusoe alu-xoril    :alu0 #x19B :long-imm  nil "xoril (UNVERIFIED CMS image)")
(defcrusoe alu-rdsr     :alu1 #x060 :register  nil "rdsr bank 0 (UNVERIFIED CMS image)")
(defcrusoe alu-wrsr     :alu1 #x068 :register  nil "wrsr / divstep (UNVERIFIED CMS image)")
(defcrusoe alu-rdsr1    :alu1 #x0E0 :register  nil "rdsr1 bank 1 (UNVERIFIED CMS image)")
(defcrusoe alu-rdsr2    :alu1 #x160 :register  nil "rdsr2 bank 2 (UNVERIFIED CMS image)")
(defcrusoe alu-rdsr3    :alu1 #x1E0 :register  nil "rdsr3 bank 3 (UNVERIFIED CMS image)")
(defcrusoe alu-scidx    :alu1 #x050 :register  nil "scaled_index (UNVERIFIED CMS image)")
(defcrusoe alu-scidx2   :alu1 #x048 :register  nil "scaled_index2 (UNVERIFIED CMS image)")
(defcrusoe alu-scidx8   :alu1 #x058 :register  nil "scaled_index8 (UNVERIFIED CMS image)")

(defun crusoe-sext32 (x)
  "Convert unsigned 32-bit X into signed 64-bit value."
  (declare (type (unsigned-byte 32) x))
  (if (/= (logand x #x80000000) 0) (- x #x100000000) x))

(defun crusoe-snap-get (cpu r)
  "Read GPR R from the current bundle's register snapshot (%r63 -> 0)."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 8) r))
  (if (>= r 63) 0 (aref (crusoe-atom-snap cpu) r)))

(defun crusoe-simm8 (imm8)
  "Sign-extend 8-bit immediate to 32-bit unsigned."
  (declare (type (unsigned-byte 8) imm8))
  (let ((s (if (>= imm8 #x80) (- imm8 #x100) imm8)))
    (declare (type (signed-byte 32) s))
    (wrap 32 s)))

(defun crusoe-atom-wb (cpu rd v)
  "Stage a GPR writeback for RD if RD < 62 (%sink/%zero discard writes)."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 8) rd) (type (unsigned-byte 32) v))
  (when (< rd 62)
    (setf (crusoe-atom-wrote cpu) 1
          (crusoe-atom-wreg cpu) rd
          (crusoe-atom-wval cpu) v))
  nil)

(defun crusoe-atom-flags (cpu kind fa fb)
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 8) kind) (type (unsigned-byte 32) fa fb))
  (setf (crusoe-atom-fkind cpu) kind
        (crusoe-atom-fa cpu) fa
        (crusoe-atom-fb cpu) fb)
  nil)

(defun crusoe-atom-pub (cpu bit)
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 8) bit))
  (setf (crusoe-atom-pubv cpu) 1
        (crusoe-atom-pubb cpu) bit)
  nil)

;;; ---- Declarative core:definsn ALU Table (34-bit: slot [33:32] = 0-/00/01, atom [31:0]) ----------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun crusoe-alu-enc (slot-bits op)
    (format nil "~A btype:3 ~9,'0B rd:6 ra:6 rb:6 w:2" slot-bits op))

  (defun crusoe-sym (&rest parts)
    (intern (apply #'concatenate 'string (mapcar #'string parts)) :isa.crusoe)))

(defmacro def-crusoe-alu-ops (slot-bits prefix ops doc &body body)
  "Emit one core:definsn per 9-bit ALU opcode in OPS."
  `(progn
     ,@(mapcar (lambda (op)
                 (let ((name (crusoe-sym prefix "-" (format nil "~3,'0X" op))))
                   `(definsn crusoe ,name ,(crusoe-alu-enc slot-bits op)
                      (:doc ,(format nil "~A (#x~3,'0X)" doc op))
                      (let* ((imm8 (logior (ash rb 2) w))
                             (a (crusoe-snap-get cpu ra))
                             (b (crusoe-snap-get cpu rb))
                             (si (crusoe-simm8 imm8))
                             (op-const ,op))
                        (declare (type (unsigned-byte 8) imm8)
                                 (type (unsigned-byte 16) op-const)
                                 (type (unsigned-byte 32) a b si)
                                 (ignorable imm8 a b si op-const))
                        ,@body)
                      nil)))
               ops)))

;;; NOPs and traps
(definsn crusoe alu-nop-filler "0- --- 101001011 rd:6 ra:6 rb:6 w:2"
  (:doc "ALU filler NOP (#x14B)")
  nil)

(definsn crusoe alu-nop2 "0- --- 101001000 000000 000000 000000 11"
  (:doc "ALU nop.2 (#x148, rd=ra=rb=0, w=3)")
  nil)

(definsn crusoe alu-nop-020 "0- --- 000100000 rd:6 ra:6 rb:6 w:2"
  (:doc "ALU nop (#x020)")
  nil)

(definsn crusoe alu-trap-eq "0- --- 000101000 rd:6 ra:6 rb:6 w:2"
  (:doc "ALU trap_eq (#x028)")
  (let ((a (crusoe-snap-get cpu ra))
        (b (crusoe-snap-get cpu rb)))
    (declare (type (unsigned-byte 32) a b))
    (when (and (= w 3) (= a b))
      (setf (crusoe-exc cpu) +exc-trap+
            (crusoe-exc-arg cpu) a)))
  nil)

;;; Special registers and divstep
(definsn crusoe alu-wrsri "0- --- 001101011 rd:6 ra:6 imm8:8"
  (:doc "ALU wrsri bank 0 (#x06B)")
  (crusoe-sr-write cpu 0 ra imm8)
  nil)

(definsn crusoe alu-rdsr "0- --- bank:2 1100000 rd:6 ra:6 rb:6 w:2"
  (:doc "ALU rdsr banks 0..3 (#x060/#x0E0/#x160/#x1E0)")
  (crusoe-atom-wb cpu rd (crusoe-sr-read cpu bank ra))
  nil)

(definsn crusoe alu-wrsr-divstep "0- btype:3 001101000 rd:6 ra:6 rb:6 w:2"
  (:doc "ALU wrsr (rd=0) / divstep (rd!=0, btype=0) (#x068)")
  (let ((a (crusoe-snap-get cpu ra))
        (b (crusoe-snap-get cpu rb)))
    (declare (type (unsigned-byte 32) a b))
    (if (= rd 0)
        (crusoe-sr-write cpu 0 ra b)
        (when (= btype 0)
          (multiple-value-bind (rem qb) (crusoe-divstep a b (crusoe-atom-qcarry cpu))
            (declare (type (unsigned-byte 32) rem)
                     (type (unsigned-byte 8) qb))
            (crusoe-atom-wb cpu rd rem)
            (crusoe-atom-pub cpu qb)))))
  nil)

;;; Addition / Subtraction
(def-crusoe-alu-ops "0-" alu-add (#x008 #x009 #x00A #x100 #x101 #x102) "ALU add reg"
  (crusoe-atom-wb cpu rd (wrap 32 (+ a b))))

(def-crusoe-alu-ops "0-" alu-addi (#x00B #x103) "ALU addi"
  (crusoe-atom-wb cpu rd (wrap 32 (+ a si))))

(def-crusoe-alu-ops "0-" alu-addil (#x183) "ALU addil"
  (crusoe-atom-wb cpu rd (wrap 32 (+ a (crusoe-atom-imm32 cpu)))))

(def-crusoe-alu-ops "0-" alu-addc (#x104 #x105 #x106 #x107 #x10C) "ALU add.c / adc.c"
  (let* ((bval (if (= op-const #x107) si b))
         (cin (if (= op-const #x10C) (logand (crusoe-sr-read cpu 0 0) 1) 0))
         (v (wrap 32 (+ a bval cin))))
    (declare (type (unsigned-byte 32) bval cin v))
    (crusoe-atom-wb cpu rd v)
    (crusoe-atom-flags cpu +flag-sub+ v 0)))

(def-crusoe-alu-ops "0-" alu-sbb (#x128 #x12C) "ALU sbb / sbb.c"
  (let* ((bin (logand (crusoe-sr-read cpu 0 0) 1))
         (v (wrap 32 (- a b bin))))
    (declare (type (unsigned-byte 32) bin v))
    (crusoe-atom-wb cpu rd v)
    (when (= op-const #x12C)
      (crusoe-atom-flags cpu +flag-sub+ a b))))

(def-crusoe-alu-ops "0-" alu-sub (#x130 #x133) "ALU sub / subi (no flags)"
  (crusoe-atom-wb cpu rd (wrap 32 (- a (if (= op-const #x133) si b)))))

(def-crusoe-alu-ops "0-" alu-subc
    (#x134 #x135 #x136 #x137 #x170 #x171 #x172 #x173 #x174 #x1B7 #x1F3)
    "ALU sub.c / cmp"
  (let* ((bval (cond ((or (= op-const #x137) (= op-const #x173)) si)
                     ((or (= op-const #x1B7) (= op-const #x1F3)) (crusoe-atom-imm32 cpu))
                     (t b)))
         (v (wrap 32 (- a bval))))
    (declare (type (unsigned-byte 32) bval v))
    (crusoe-atom-wb cpu rd v)
    (crusoe-atom-flags cpu +flag-sub+ a bval)))

;;; Slot-specific #x1A3 / #x1B3 (ALU0 long-imm vs ALU1 conditional select)
(def-crusoe-alu-ops "00" alu0-andil (#x1A3) "ALU0 andil"
  (crusoe-atom-wb cpu rd (logand a (crusoe-atom-imm32 cpu))))

(def-crusoe-alu-ops "00" alu0-subil (#x1B3) "ALU0 subil"
  (crusoe-atom-wb cpu rd (wrap 32 (- a (crusoe-atom-imm32 cpu)))))

(def-crusoe-alu-ops "01" alu1-sel-eq (#x1A3 #x1B3) "ALU1 sel.eq"
  (let ((sel-a (crusoe-cond-p cpu +cond-eq+)))
    (crusoe-atom-wb cpu rd (if sel-a a b))))

;;; Bitwise logical ops
(def-crusoe-alu-ops "0-" alu-and (#x120 #x121 #x122 #x123) "ALU and / andi"
  (crusoe-atom-wb cpu rd (logand a (if (= op-const #x123) si b))))

(def-crusoe-alu-ops "0-" alu-andc (#x124 #x125 #x127 #x163 #x1A7 #x1E3) "ALU and.c / andil.c"
  (let* ((bval (cond ((or (= op-const #x127) (= op-const #x163)) si)
                     ((or (= op-const #x1A7) (= op-const #x1E3)) (crusoe-atom-imm32 cpu))
                     (t b)))
         (v (logand a bval)))
    (declare (type (unsigned-byte 32) bval v))
    (crusoe-atom-wb cpu rd v)
    (crusoe-atom-flags cpu +flag-and+ a bval)))

(def-crusoe-alu-ops "0-" alu-andn (#x110) "ALU andn"
  (crusoe-atom-wb cpu rd (logand a (wrap 32 (lognot b)))))

(def-crusoe-alu-ops "0-" alu-xor (#x118 #x119 #x11A #x11B #x19B #x11C) "ALU xor / xori / xoril"
  (let* ((bval (cond ((= op-const #x11B) si)
                     ((= op-const #x19B) (crusoe-atom-imm32 cpu))
                     (t b)))
         (v (logxor a bval)))
    (declare (type (unsigned-byte 32) bval v))
    (crusoe-atom-wb cpu rd v)
    (when (= op-const #x11C)
      (crusoe-atom-flags cpu +flag-and+ v v))))

(def-crusoe-alu-ops "0-" alu-or (#x138 #x139 #x13A #x13B #x1BB #x13C #x13F) "ALU or / ori / oril"
  (let* ((bval (cond ((or (= op-const #x13B) (= op-const #x13F)) si)
                     ((= op-const #x1BB) (crusoe-atom-imm32 cpu))
                     (t b)))
         (v (logior a bval)))
    (declare (type (unsigned-byte 32) bval v))
    (crusoe-atom-wb cpu rd v)
    (when (or (= op-const #x13C) (= op-const #x13F))
      (crusoe-atom-flags cpu +flag-and+ v v))))

;;; Zero-extend, 16/32-bit inc/dec, ALU1 scaled index
(def-crusoe-alu-ops "0-" alu-zxtb (#x0C8) "ALU zxtb"
  (crusoe-atom-wb cpu rd (logand b #xFF)))

(def-crusoe-alu-ops "0-" alu-incdec16c (#x0C6 #x0F6) "ALU inc16.c / dec16.c"
  (let* ((delta (if (= op-const #x0C6) 1 -1))
         (low (logand (+ a delta) #xFFFF))
         (v (logior (logand a #xFFFF0000) low)))
    (declare (type (signed-byte 32) delta) (type (unsigned-byte 32) low v))
    (crusoe-atom-wb cpu rd v)
    (crusoe-atom-flags cpu +flag-sub+ low 0)))

(def-crusoe-alu-ops "0-" alu-incdec32c (#x0C7 #x0F7) "ALU inc32.c / dec32.c"
  (let* ((delta (if (= op-const #x0C7) 1 -1))
         (v (wrap 32 (+ a delta))))
    (declare (type (signed-byte 32) delta) (type (unsigned-byte 32) v))
    (crusoe-atom-wb cpu rd v)
    (crusoe-atom-flags cpu +flag-sub+ v 0)))

(def-crusoe-alu-ops "01" alu1-scidx (#x048 #x050 #x058 #x053) "ALU1 scaled_index"
  (let ((sc (cond ((= op-const #x048) 1) ((= op-const #x058) 3) (t 2)))
        (idx (if (= op-const #x053) si b)))
    (declare (type (unsigned-byte 8) sc) (type (unsigned-byte 32) idx))
    (crusoe-atom-wb cpu rd (wrap 32 (+ a (wrap 32 (ash idx sc)))))))

;;; Shifts, rotates, shl1s, and conditional select
(def-crusoe-alu-ops "0-" alu-sar (#x088 #x089 #x08A #x08B #x08C) "ALU sar / sari"
  (let* ((cnt (logand (if (= (logand op-const 3) 3) imm8 b) 31))
         (v (wrap 32 (ash (crusoe-sext32 a) (- cnt)))))
    (declare (type (unsigned-byte 8) cnt) (type (unsigned-byte 32) v))
    (crusoe-atom-wb cpu rd v)
    (when (= op-const #x08C)
      (crusoe-atom-flags cpu +flag-sub+ v 0))))

(def-crusoe-alu-ops "0-" alu-shl (#x090 #x091 #x092 #x093 #x094 #x095 #x096 #x097) "ALU shl / shli"
  (let* ((cnt (logand (if (= (logand op-const 3) 3) imm8 b) 31))
         (v (wrap 32 (ash a cnt))))
    (declare (type (unsigned-byte 8) cnt) (type (unsigned-byte 32) v))
    (crusoe-atom-wb cpu rd v)
    (when (= op-const #x097)
      (let ((sh (if (= imm8 0) 1 (if (> imm8 32) 32 imm8))))
        (declare (type (unsigned-byte 8) sh))
        (crusoe-atom-pub cpu (logand (ash a (- (- 32 sh))) 1))))
    (when (/= (logand op-const 4) 0)
      (crusoe-atom-flags cpu +flag-sub+ v 0))))

(def-crusoe-alu-ops "0-" alu-shr (#x098 #x099 #x09A #x09B #x09C #x09F) "ALU shr / shri"
  (let* ((cnt (logand (if (= (logand op-const 3) 3) imm8 b) 31))
         (v (ash a (- cnt))))
    (declare (type (unsigned-byte 8) cnt) (type (unsigned-byte 32) v))
    (crusoe-atom-wb cpu rd v)
    (when (/= (logand op-const 4) 0)
      (crusoe-atom-flags cpu +flag-sub+ v 0))))

(def-crusoe-alu-ops "0-" alu-rol (#x0A0 #x0A1 #x0A3 #x0A4) "ALU rol"
  (let* ((cnt (logand (if (= (logand op-const 3) 3) imm8 b) 31))
         (v (if (= cnt 0) a (wrap 32 (logior (ash a cnt) (ash a (- (- 32 cnt))))))))
    (declare (type (unsigned-byte 8) cnt) (type (unsigned-byte 32) v))
    (crusoe-atom-wb cpu rd v)
    (when (= op-const #x0A4)
      (crusoe-atom-flags cpu +flag-sub+ v 0))))

(def-crusoe-alu-ops "0-" alu-ror (#x0A9 #x0AA #x0AB #x0AC) "ALU ror"
  (let* ((cnt (logand (if (= (logand op-const 3) 3) imm8 b) 31))
         (v (if (= cnt 0) a (wrap 32 (logior (ash a (- cnt)) (ash a (- 32 cnt)))))))
    (declare (type (unsigned-byte 8) cnt) (type (unsigned-byte 32) v))
    (crusoe-atom-wb cpu rd v)
    (when (= op-const #x0AC)
      (crusoe-atom-flags cpu +flag-sub+ v 0))))

(def-crusoe-alu-ops "0-" alu-shl1s (#x0D1 #x0D2 #x0D3 #x0D5 #x0D6 #x0D7) "ALU shl1s"
  (let ((v (wrap 32 (logior (ash a 1) (logand (crusoe-atom-qbit cpu) 1)))))
    (declare (type (unsigned-byte 32) v))
    (crusoe-atom-wb cpu rd v)
    (when (/= (logand op-const 4) 0)
      (crusoe-atom-pub cpu (logand (ash a -31) 1))
      (crusoe-atom-flags cpu +flag-sub+ v 0))))

(def-crusoe-alu-ops "0-" alu-sel (#x1A0 #x1A8 #x1AB #x1B0) "ALU sel.c2"
  (let ((sel-a (crusoe-cond-p cpu +cond-eq+))
        (other (if (= op-const #x1AB) si b)))
    (declare (type (unsigned-byte 32) other))
    (crusoe-atom-wb cpu rd (if sel-a a other))))
