;;;; exec.lisp - Signetics 2650 8-bit microprocessor decoder and executor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s2650)

;;; ---- Register, Stack & Status Helpers ----------------------------------------------------

(defun s2650-reg-slot (cpu r)
  (declare (type s2650 cpu) (type u32 r))
  (let ((rn (logand r 3)))
    (declare (type u32 rn))
    (if (= rn 0)
        0
        (if (/= (logand (s2650-psl cpu) +psl-rs+) 0)
            (+ rn 3)
            rn))))

(defun s2650-reg-read (cpu r)
  (declare (type s2650 cpu) (type u32 r))
  (aref (s2650-reg cpu) (s2650-reg-slot cpu r)))

(defun s2650-reg-write (cpu r v)
  (declare (type s2650 cpu) (type u32 r) (type u8 v))
  (setf (aref (s2650-reg cpu) (s2650-reg-slot cpu r)) v)
  nil)

(defun s2650-set-cc (cpu cc)
  (declare (type s2650 cpu) (type u8 cc))
  (setf (s2650-psl cpu)
        (logior (logand (s2650-psl cpu) #x3F) (ash (logand cc 3) 6)))
  nil)

(defun s2650-cc-from-val (cpu v)
  "set PSL CC: 0=zero, 1=positive (01h..7Fh), 2=negative (80h..FFh)"
  (declare (type s2650 cpu) (type u8 v))
  (s2650-set-cc cpu (cond ((= v 0) 0) ((>= v #x80) 2) (t 1)))
  nil)

(defun s2650-get-cc (cpu)
  (declare (type s2650 cpu))
  (logand (ash (s2650-psl cpu) -6) 3))

(defun s2650-cond-match-p (cpu cc)
  (declare (type s2650 cpu) (type u32 cc))
  (if (or (= cc 3) (= (s2650-get-cc cpu) cc)) 1 0))

(defun s2650-get-psu (cpu)
  (declare (type s2650 cpu))
  (let ((s (if (/= (s2650-sense-read) 0) +psu-s+ 0)))
    (declare (type u8 s))
    (logior (logand (s2650-psu cpu) #x67) s)))

(defun s2650-set-psu (cpu v)
  (declare (type s2650 cpu) (type u8 v))
  (let ((nv (logand v #x67)))
    (declare (type u8 nv))
    (setf (s2650-psu cpu) nv)
    (s2650-flag-write (if (/= (logand nv +psu-f+) 0) 1 0)))
  nil)

(defun s2650-push-pc (cpu)
  (declare (type s2650 cpu))
  (let* ((psu (s2650-psu cpu))
         (sp (logand psu +psu-sp-mask+)))
    (declare (type u8 psu sp))
    (setf (aref (s2650-ras cpu) sp) (logand (s2650-pc cpu) #x7FFF))
    (setf (s2650-psu cpu) (logior (logand psu #xF8) (logand (+ sp 1) 7))))
  nil)

(defun s2650-pop-pc (cpu)
  (declare (type s2650 cpu))
  (let* ((psu (s2650-psu cpu))
         (sp (logand (- (logand psu +psu-sp-mask+) 1) 7)))
    (declare (type u8 psu sp))
    (setf (s2650-psu cpu) (logior (logand psu #xF8) sp))
    (setf (s2650-pc cpu) (logand (aref (s2650-ras cpu) sp) #x7FFF)))
  nil)

;;; ---- Paged PC & Addressing Modes ---------------------------------------------------------

(defun s2650-page-add (base delta)
  "add signed DELTA to BASE within BASE's 8 KiB page"
  (declare (type u32 base) (type s32 delta))
  (logior (logand base #x6000)
          (logand (+ (logand base #x1FFF) delta) #x1FFF)))

(defun s2650-fetch8 (cpu)
  (declare (type s2650 cpu))
  (let* ((pc (logand (s2650-pc cpu) #x7FFF))
         (b (s2650-read8 pc)))
    (declare (type u32 pc) (type u8 b))
    (setf (s2650-pc cpu) (s2650-page-add pc 1))
    b))

(defun s2650-read-ptr15 (ea)
  (declare (type u32 ea))
  (let ((hi (logand (s2650-read8 ea) #x7F))
        (lo (s2650-read8 (s2650-page-add ea 1))))
    (declare (type u32 hi lo))
    (logior (ash hi 8) lo)))

(defun s2650-sext7 (b)
  (declare (type u8 b))
  (let ((d (logand b #x7F)))
    (declare (type s32 d))
    (if (>= d 64) (- d 128) d)))

(defun s2650-ea-rel (cpu)
  "resolve relative (optional indirect) effective address"
  (declare (type s2650 cpu))
  (let* ((b (s2650-fetch8 cpu))
         (ea (s2650-page-add (s2650-pc cpu) (s2650-sext7 b))))
    (declare (type u8 b) (type u32 ea))
    (if (/= (logand b #x80) 0)
        (s2650-read-ptr15 ea)
        ea)))

(defun s2650-ea-zrel (b)
  "resolve zero-page relative (optional indirect) effective address from operand byte B"
  (declare (type u8 b))
  (let ((ea (logand (s2650-sext7 b) #x1FFF)))
    (declare (type u32 ea))
    (if (/= (logand b #x80) 0)
        (s2650-read-ptr15 ea)
        ea)))

(defun s2650-ea-branch-abs (cpu)
  "resolve 15-bit absolute (optional indirect) branch target"
  (declare (type s2650 cpu))
  (let* ((b1 (s2650-fetch8 cpu))
         (b2 (s2650-fetch8 cpu))
         (ea (logior (ash (logand b1 #x7F) 8) b2)))
    (declare (type u8 b1 b2) (type u32 ea))
    (if (/= (logand b1 #x80) 0)
        (s2650-read-ptr15 ea)
        ea)))

(defun s2650-ea-data-abs (cpu r)
  "resolve absolute data addressing; returns (ea | (dest-reg << 16))"
  (declare (type s2650 cpu) (type u32 r))
  (let* ((b1 (s2650-fetch8 cpu))
         (b2 (s2650-fetch8 cpu))
         (ind (logand (ash b1 -7) 1))
         (idx (logand (ash b1 -5) 3))
         (off (logior (ash (logand b1 #x1F) 8) b2))
         (base (logior (logand (s2650-pc cpu) #x6000) off))
         (dest r))
    (declare (type u8 b1 b2) (type u32 ind idx off base dest))
    (when (/= ind 0)
      (setq base (s2650-read-ptr15 base)))
    (when (/= idx 0)
      (setq dest 0)
      (let ((rv (s2650-reg-read cpu r)))
        (declare (type u32 rv))
        (cond
          ((= idx 1) (setq rv (logand (+ rv 1) #xFF)) (s2650-reg-write cpu r rv))
          ((= idx 2) (setq rv (logand (- rv 1) #xFF)) (s2650-reg-write cpu r rv)))
        (setq base (s2650-page-add base rv))))
    (logior (logand base #x7FFF) (ash dest 16))))

;;; ---- ALU Operations ----------------------------------------------------------------------

(defun s2650-add (cpu a b)
  (declare (type s2650 cpu) (type u8 a b))
  (let* ((psl (s2650-psl cpu))
         (cin (if (and (/= (logand psl +psl-wc+) 0) (/= (logand psl +psl-c+) 0)) 1 0))
         (sum (+ a b cin))
         (res (logand sum #xFF))
         (cy (if (>= sum #x100) +psl-c+ 0))
         (idc (if (>= (+ (logand a #x0F) (logand b #x0F) cin) #x10) +psl-idc+ 0))
         (ovf (if (/= (logand (logand (logxor (logxor a b) #xFF)
                                      (logxor a res))
                              #x80)
                      0)
                  +psl-ovf+ 0)))
    (declare (type u32 psl cin sum res cy idc ovf))
    (setf (s2650-psl cpu)
          (logior (logand psl (logxor (logior +psl-c+ +psl-idc+ +psl-ovf+) #xFF))
                  cy idc ovf))
    (s2650-cc-from-val cpu res)
    res))

(defun s2650-sub (cpu a b)
  "compute A - B (with borrow if WC=1): A + (~B) + (WC ? C : 1)"
  (declare (type s2650 cpu) (type u8 a b))
  (let* ((psl (s2650-psl cpu))
         (cin (if (/= (logand psl +psl-wc+) 0)
                  (if (/= (logand psl +psl-c+) 0) 1 0)
                  1))
         (inv (logxor b #xFF))
         (sum (+ a inv cin))
         (res (logand sum #xFF))
         (cy (if (>= sum #x100) +psl-c+ 0))
         (idc (if (>= (+ (logand a #x0F) (logand inv #x0F) cin) #x10) +psl-idc+ 0))
         (ovf (if (/= (logand (logand (logxor a b)
                                      (logxor a res))
                              #x80)
                      0)
                  +psl-ovf+ 0)))
    (declare (type u32 psl cin inv sum res cy idc ovf))
    (setf (s2650-psl cpu)
          (logior (logand psl (logxor (logior +psl-c+ +psl-idc+ +psl-ovf+) #xFF))
                  cy idc ovf))
    (s2650-cc-from-val cpu res)
    res))

(defun s2650-cmp (cpu a b)
  (declare (type s2650 cpu) (type u8 a b))
  (if (= a b)
      (s2650-set-cc cpu 0)
      (if (/= (logand (s2650-psl cpu) +psl-com+) 0)
          ;; Logical (unsigned) compare
          (s2650-set-cc cpu (if (> a b) 1 2))
          ;; Arithmetic (signed) compare
          (let ((sa (if (>= a #x80) (- a 256) a))
                (sb (if (>= b #x80) (- b 256) b)))
            (declare (type s32 sa sb))
            (s2650-set-cc cpu (if (> sa sb) 1 2)))))
  nil)

(defun s2650-rot-left (cpu v)
  (declare (type s2650 cpu) (type u8 v))
  (let* ((psl (s2650-psl cpu))
         (wc (/= (logand psl +psl-wc+) 0))
         (old-c (logand psl +psl-c+))
         (bit7 (logand (ash v -7) 1))
         (res (logand (logior (ash v 1) (if wc old-c bit7)) #xFF))
         (idc (if (/= (logand res #x20) 0) +psl-idc+ 0))
         (ovf (if (/= (logand (logxor v res) #x80) 0) +psl-ovf+ 0)))
    (declare (type u32 psl old-c bit7 res idc ovf))
    (setf (s2650-psl cpu)
          (logior (logand psl (logxor (logior +psl-c+ +psl-idc+ +psl-ovf+) #xFF))
                  bit7 idc ovf))
    (s2650-cc-from-val cpu res)
    res))

(defun s2650-rot-right (cpu v)
  (declare (type s2650 cpu) (type u8 v))
  (let* ((psl (s2650-psl cpu))
         (wc (/= (logand psl +psl-wc+) 0))
         (old-c (logand psl +psl-c+))
         (bit0 (logand v 1))
         (res (logior (ash v -1) (ash (if wc old-c bit0) 7)))
         (idc (if (/= (logand res #x20) 0) +psl-idc+ 0))
         (ovf (if (/= (logand (logxor v res) #x80) 0) +psl-ovf+ 0)))
    (declare (type u32 psl old-c bit0 res idc ovf))
    (setf (s2650-psl cpu)
          (logior (logand psl (logxor (logior +psl-c+ +psl-idc+ +psl-ovf+) #xFF))
                  bit0 idc ovf))
    (s2650-cc-from-val cpu res)
    res))

(defun s2650-dar (cpu v)
  "Decimal Adjust Register (2650 DAR: adds A0h if C=0, adds 0Ah to low nibble if IDC=0)"
  (declare (type s2650 cpu) (type u8 v))
  (let* ((psl (s2650-psl cpu))
         (hi (logand v #xF0))
         (lo (logand v #x0F)))
    (declare (type u32 psl hi lo))
    (when (= (logand psl +psl-c+) 0)
      (setq hi (logand (+ hi #xA0) #xF0)))
    (when (= (logand psl +psl-idc+) 0)
      (setq lo (logand (+ lo #x0A) #x0F)))
    (let ((res (logior hi lo)))
      (declare (type u8 res))
      (s2650-cc-from-val cpu res)
      res)))

;;; ---- Reset & Interrupts ------------------------------------------------------------------

(defun s2650-reset (cpu)
  (declare (type s2650 cpu))
  (dotimes (i 7) (setf (aref (s2650-reg cpu) i) 0))
  (dotimes (i 8) (setf (aref (s2650-ras cpu) i) 0))
  (setf (s2650-psu cpu) +psu-ii+
        (s2650-psl cpu) 0
        (s2650-pc cpu) 0
        (s2650-npc cpu) 0
        (s2650-halt cpu) 0
        (s2650-irq cpu) 0
        (s2650-irq-vec cpu) 0
        (s2650-cycles cpu) 0
        (s2650-exc cpu) 0
        (s2650-refused cpu) 0)
  nil)

(defun s2650-raise-irq (cpu vec)
  "latch a vectored interrupt (VEC is a zero-page relative byte as in ZBSR)"
  (declare (type s2650 cpu) (type u8 vec))
  (setf (s2650-irq cpu) 1
        (s2650-irq-vec cpu) vec)
  nil)

;;; ---- Main Opcode Step --------------------------------------------------------------------

(defun s2650-alu-op (cpu grp dest val)
  "apply ALU group GRP (0=LOD, 1=EOR, 2=AND, 3=IOR, 4=ADD, 5=SUB, 7=COM) to DEST and VAL"
  (declare (type s2650 cpu) (type u32 grp dest) (type u8 val))
  (cond
    ((= grp 0) (s2650-reg-write cpu dest val) (s2650-cc-from-val cpu val))
    ((= grp 1)
     (let ((res (logxor (s2650-reg-read cpu dest) val)))
       (declare (type u8 res))
       (s2650-reg-write cpu dest res) (s2650-cc-from-val cpu res)))
    ((= grp 2)
     (let ((res (logand (s2650-reg-read cpu dest) val)))
       (declare (type u8 res))
       (s2650-reg-write cpu dest res) (s2650-cc-from-val cpu res)))
    ((= grp 3)
     (let ((res (logior (s2650-reg-read cpu dest) val)))
       (declare (type u8 res))
       (s2650-reg-write cpu dest res) (s2650-cc-from-val cpu res)))
    ((= grp 4)
     (s2650-reg-write cpu dest (s2650-add cpu (s2650-reg-read cpu dest) val)))
    ((= grp 5)
     (s2650-reg-write cpu dest (s2650-sub cpu (s2650-reg-read cpu dest) val)))
    ((= grp 7)
     (s2650-cmp cpu (s2650-reg-read cpu dest) val)))
  nil)

;;; ---- Instruction Definitions (core:definsn) ----------------------------------------------

(defmacro defs2650-alu (prefix hi-bits grp &key exclude-z0)
  "define the 4 addressing-mode DEFINSNs (Z, I, R, A) for ALU group GRP"
  (let ((z-name (intern (concatenate 'string (symbol-name prefix) "Z")))
        (i-name (intern (concatenate 'string (symbol-name prefix) "I")))
        (r-name (intern (concatenate 'string (symbol-name prefix) "R")))
        (a-name (intern (concatenate 'string (symbol-name prefix) "A")))
        (z-enc (concatenate 'string hi-bits " 00 " (if exclude-z0 "r:2!00" "r:2")))
        (i-enc (concatenate 'string hi-bits " 01 r:2"))
        (r-enc (concatenate 'string hi-bits " 10 r:2"))
        (a-enc (concatenate 'string hi-bits " 11 r:2")))
    `(progn
       (definsn s2650 ,z-name ,z-enc
         (:asm ,(string-downcase (symbol-name z-name)) r)
         (s2650-alu-op cpu ,grp 0 (s2650-reg-read cpu r))
         2)
       (definsn s2650 ,i-name ,i-enc
         (:asm ,(string-downcase (symbol-name i-name)) r)
         (s2650-alu-op cpu ,grp r (s2650-fetch8 cpu))
         2)
       (definsn s2650 ,r-name ,r-enc
         (:asm ,(string-downcase (symbol-name r-name)) r)
         (s2650-alu-op cpu ,grp r (s2650-read8 (s2650-ea-rel cpu)))
         3)
       (definsn s2650 ,a-name ,a-enc
         (:asm ,(string-downcase (symbol-name a-name)) r)
         (let ((packed (s2650-ea-data-abs cpu r)))
           (declare (type u32 packed))
           (s2650-alu-op cpu ,grp (logand (ash packed -16) 3)
                         (s2650-read8 (logand packed #x7FFF))))
         4))))

(defmacro defs2650-branch (prefix hi-bits &key exclude-r3 call test)
  "define the relative (R) and absolute (A) branch/subroutine DEFINSNs for odd high nibble HI-BITS"
  (let ((r-name (intern (concatenate 'string (symbol-name prefix) "R")))
        (a-name (intern (concatenate 'string (symbol-name prefix) "A")))
        (r-enc (concatenate 'string hi-bits " 10 " (if exclude-r3 "r:2!11" "r:2")))
        (a-enc (concatenate 'string hi-bits " 11 " (if exclude-r3 "r:2!11" "r:2"))))
    `(progn
       (definsn s2650 ,r-name ,r-enc
         (:asm ,(string-downcase (symbol-name r-name)) r)
         (let ((ea (s2650-ea-rel cpu)))
           (declare (type u32 ea))
           (when ,test
             ,@(when call '((s2650-push-pc cpu)))
             (setf (s2650-pc cpu) (logand ea #x7FFF))))
         3)
       (definsn s2650 ,a-name ,a-enc
         (:asm ,(string-downcase (symbol-name a-name)) r)
         (let ((ea (s2650-ea-branch-abs cpu)))
           (declare (type u32 ea))
           (when ,test
             ,@(when call '((s2650-push-pc cpu)))
             (setf (s2650-pc cpu) (logand ea #x7FFF))))
         3))))

;; Special single-byte & status opcodes
(definsn s2650 halt "0100 0000"
  (:asm "halt")
  (setf (s2650-halt cpu) 1)
  2)

(definsn s2650 nop "1100 0000"
  (:asm "nop")
  2)

(definsn s2650 spsu "0001 0010"
  (:asm "spsu")
  (let ((v (s2650-get-psu cpu)))
    (declare (type u8 v))
    (s2650-reg-write cpu 0 v)
    (s2650-cc-from-val cpu v))
  2)

(definsn s2650 spsl "0001 0011"
  (:asm "spsl")
  (let ((v (s2650-psl cpu)))
    (declare (type u8 v))
    (s2650-reg-write cpu 0 v)
    (s2650-cc-from-val cpu v))
  2)

(definsn s2650 lpsu "1001 0010"
  (:asm "lpsu")
  (s2650-set-psu cpu (s2650-reg-read cpu 0))
  2)

(definsn s2650 lpsl "1001 0011"
  (:asm "lpsl")
  (setf (s2650-psl cpu) (s2650-reg-read cpu 0))
  2)

(definsn s2650 cpsu "0111 0100"
  (:asm "cpsu")
  (s2650-set-psu cpu (logand (s2650-psu cpu) (logxor (s2650-fetch8 cpu) #xFF)))
  3)

(definsn s2650 cpsl "0111 0101"
  (:asm "cpsl")
  (setf (s2650-psl cpu) (logand (s2650-psl cpu) (logxor (s2650-fetch8 cpu) #xFF)))
  3)

(definsn s2650 ppsu "0111 0110"
  (:asm "ppsu")
  (s2650-set-psu cpu (logior (s2650-psu cpu) (s2650-fetch8 cpu)))
  3)

(definsn s2650 ppsl "0111 0111"
  (:asm "ppsl")
  (setf (s2650-psl cpu) (logior (s2650-psl cpu) (s2650-fetch8 cpu)))
  3)

(definsn s2650 tpsu "1011 0100"
  (:asm "tpsu")
  (let ((m (s2650-fetch8 cpu)))
    (declare (type u8 m))
    (s2650-set-cc cpu (if (= (logand (s2650-get-psu cpu) m) m) 0 2)))
  3)

(definsn s2650 tpsl "1011 0101"
  (:asm "tpsl")
  (let ((m (s2650-fetch8 cpu)))
    (declare (type u8 m))
    (s2650-set-cc cpu (if (= (logand (s2650-psl cpu) m) m) 0 2)))
  3)

;; Even high nibbles (0,2,4,6,8,A,C,E): LOD, EOR, AND, IOR, ADD, SUB, STR, COM
(defs2650-alu lod "0000" 0)
(defs2650-alu eor "0010" 1)
(defs2650-alu and "0100" 2 :exclude-z0 t)
(defs2650-alu ior "0110" 3)
(defs2650-alu add "1000" 4)
(defs2650-alu sub "1010" 5)
(defs2650-alu com "1110" 7)

;; STR (C1-C3=STRZ, C8-CB=STRR, CC-CF=STRA; C0=NOP above; C4-C7 illegal)
(definsn s2650 strz "1100 00 r:2!00"
  (:asm "strz" r)
  (let ((v (s2650-reg-read cpu 0)))
    (declare (type u8 v))
    (s2650-reg-write cpu r v)
    (s2650-cc-from-val cpu v))
  2)

(definsn s2650 strr "1100 10 r:2"
  (:asm "strr" r)
  (s2650-write8 (s2650-ea-rel cpu) (s2650-reg-read cpu r))
  3)

(definsn s2650 stra "1100 11 r:2"
  (:asm "stra" r)
  (let ((packed (s2650-ea-data-abs cpu r)))
    (declare (type u32 packed))
    (s2650-write8 (logand packed #x7FFF)
                  (s2650-reg-read cpu (logand (ash packed -16) 3))))
  4)

;; Returns: RETC (14-17), RETE (34-37)
(definsn s2650 retc "0001 01 r:2"
  (:asm "retc" r)
  (when (/= (s2650-cond-match-p cpu r) 0)
    (s2650-pop-pc cpu))
  3)

(definsn s2650 rete "0011 01 r:2"
  (:asm "rete" r)
  (when (/= (s2650-cond-match-p cpu r) 0)
    (s2650-pop-pc cpu)
    (setf (s2650-psu cpu) (logand (s2650-psu cpu) (logxor +psu-ii+ #xFF))))
  3)

;; Rotates, DAR, TMI, I/O
(definsn s2650 redc "0011 00 r:2"
  (:asm "redc" r)
  (let ((v (s2650-io-read8 +io-ctrl+)))
    (declare (type u8 v))
    (s2650-reg-write cpu r v)
    (s2650-cc-from-val cpu v))
  2)

(definsn s2650 rrr "0101 00 r:2"
  (:asm "rrr" r)
  (s2650-reg-write cpu r (s2650-rot-right cpu (s2650-reg-read cpu r)))
  2)

(definsn s2650 rede "0101 01 r:2"
  (:asm "rede" r)
  (let ((v (s2650-io-read8 (s2650-fetch8 cpu))))
    (declare (type u8 v))
    (s2650-reg-write cpu r v)
    (s2650-cc-from-val cpu v))
  3)

(definsn s2650 redd "0111 00 r:2"
  (:asm "redd" r)
  (let ((v (s2650-io-read8 +io-data+)))
    (declare (type u8 v))
    (s2650-reg-write cpu r v)
    (s2650-cc-from-val cpu v))
  2)

(definsn s2650 dar "1001 01 r:2"
  (:asm "dar" r)
  (s2650-reg-write cpu r (s2650-dar cpu (s2650-reg-read cpu r)))
  3)

(definsn s2650 wrtc "1011 00 r:2"
  (:asm "wrtc" r)
  (s2650-io-write8 +io-ctrl+ (s2650-reg-read cpu r))
  2)

(definsn s2650 rrl "1101 00 r:2"
  (:asm "rrl" r)
  (s2650-reg-write cpu r (s2650-rot-left cpu (s2650-reg-read cpu r)))
  2)

(definsn s2650 wrte "1101 01 r:2"
  (:asm "wrte" r)
  (s2650-io-write8 (s2650-fetch8 cpu) (s2650-reg-read cpu r))
  3)

(definsn s2650 wrtd "1111 00 r:2"
  (:asm "wrtd" r)
  (s2650-io-write8 +io-data+ (s2650-reg-read cpu r))
  2)

(definsn s2650 tmi "1111 01 r:2"
  (:asm "tmi" r)
  (let ((m (s2650-fetch8 cpu)))
    (declare (type u8 m))
    (s2650-set-cc cpu (if (= (logand (s2650-reg-read cpu r) m) m) 0 2)))
  3)

;; Special branches & calls: ZBRR (9B), ZBSR (BB), BXA (9F), BSXA (BF)
(definsn s2650 zbrr "1001 1011"
  (:asm "zbrr")
  (setf (s2650-pc cpu) (s2650-ea-zrel (s2650-fetch8 cpu)))
  3)

(definsn s2650 zbsr "1011 1011"
  (:asm "zbsr")
  (let ((ea (s2650-ea-zrel (s2650-fetch8 cpu))))
    (declare (type u32 ea))
    (s2650-push-pc cpu)
    (setf (s2650-pc cpu) ea))
  3)

(definsn s2650 bxa "1001 1111"
  (:asm "bxa")
  (let ((ea (s2650-ea-branch-abs cpu)))
    (declare (type u32 ea))
    (setf (s2650-pc cpu) (logand (+ ea (s2650-reg-read cpu 3)) #x7FFF)))
  3)

(definsn s2650 bsxa "1011 1111"
  (:asm "bsxa")
  (let ((ea (s2650-ea-branch-abs cpu)))
    (declare (type u32 ea))
    (s2650-push-pc cpu)
    (setf (s2650-pc cpu) (logand (+ ea (s2650-reg-read cpu 3)) #x7FFF)))
  3)

;; Relative & absolute branches/calls
(defs2650-branch bct "0001" :test (/= (s2650-cond-match-p cpu r) 0))
(defs2650-branch bst "0011" :call t :test (/= (s2650-cond-match-p cpu r) 0))
(defs2650-branch brn "0101" :test (/= (s2650-reg-read cpu r) 0))
(defs2650-branch bsn "0111" :call t :test (/= (s2650-reg-read cpu r) 0))
(defs2650-branch bcf "1001" :exclude-r3 t :test (/= (s2650-get-cc cpu) r))
(defs2650-branch bsf "1011" :exclude-r3 t :call t :test (/= (s2650-get-cc cpu) r))
(defs2650-branch bir "1101"
  :test (let ((nv (logand (+ (s2650-reg-read cpu r) 1) #xFF)))
          (declare (type u8 nv))
          (s2650-reg-write cpu r nv)
          (/= nv 0)))
(defs2650-branch bdr "1111"
  :test (let ((nv (logand (- (s2650-reg-read cpu r) 1) #xFF)))
          (declare (type u8 nv))
          (s2650-reg-write cpu r nv)
          (/= nv 0)))

(defun s2650-illegal (cpu insn)
  (declare (type s2650 cpu) (type (unsigned-byte 8) insn) (ignore insn))
  (setf (s2650-exc cpu) +exc-refused+
        (s2650-refused cpu) 1)
  2)

(define-decoder s2650-decode s2650)
(define-executor s2650-execute s2650 :illegal s2650-illegal)

(defun s2650-step (cpu)
  "execute one Signetics 2650 instruction (or service IRQ) and return clock cycles"
  (declare (type s2650 cpu))
  ;; Interrupt service when II=0
  (when (and (/= (s2650-irq cpu) 0)
             (= (logand (s2650-psu cpu) +psu-ii+) 0))
    (let ((vec (s2650-irq-vec cpu)))
      (declare (type u8 vec))
      (setf (s2650-irq cpu) 0
            (s2650-halt cpu) 0
            (s2650-psu cpu) (logior (s2650-psu cpu) +psu-ii+))
      (s2650-push-pc cpu)
      (setf (s2650-pc cpu) (s2650-ea-zrel vec)
            (s2650-npc cpu) (s2650-pc cpu)
            (s2650-cycles cpu) (wrap 64 (+ (s2650-cycles cpu) 9)))
      (return-from s2650-step 9)))
  (when (/= (s2650-halt cpu) 0)
    (setf (s2650-cycles cpu) (wrap 64 (+ (s2650-cycles cpu) 3)))
    (return-from s2650-step 3))
  (let* ((op (s2650-fetch8 cpu))
         (cyc (s2650-execute cpu op)))
    (declare (type u8 op) (type u32 cyc))
    (setf (s2650-npc cpu) (s2650-pc cpu)
          (s2650-cycles cpu) (wrap 64 (+ (s2650-cycles cpu) cyc)))
    cyc))

(defun s2650-run (cpu max-insns)
  "run up to MAX-INSNS instructions (stopping early on exc or halt)"
  (declare (type s2650 cpu) (type u32 max-insns))
  (let ((n 0))
    (declare (type u32 n))
    (loop while (and (< n max-insns)
                     (= (s2650-exc cpu) 0)
                     (= (s2650-halt cpu) 0)) do
      (s2650-step cpu)
      (setq n (+ n 1)))
    n))
