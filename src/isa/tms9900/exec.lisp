;;;; exec.lisp - Texas Instruments TMS9900 Formats I-IX decoder and executor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tms9900)

;;; ---- Workspace Register Helpers ----------------------------------------------------------

(defun tms-reg-addr (cpu r)
  (declare (type tms9900 cpu) (type u32 r))
  (logand (+ (tms9900-wp cpu) (ash (logand r #x0F) 1)) #xFFFE))

(defun tms9900-reg-read (cpu r)
  (declare (type tms9900 cpu) (type u32 r))
  (tms9900-read16 (tms-reg-addr cpu r)))

(defun tms9900-reg-write (cpu r v)
  (declare (type tms9900 cpu) (type u32 r) (type u16 v))
  (tms9900-write16 (tms-reg-addr cpu r) v)
  nil)

(defun tms-fetch16 (cpu)
  (declare (type tms9900 cpu))
  (let* ((pc (logand (tms9900-pc cpu) #xFFFE))
         (w (tms9900-read16 pc)))
    (declare (type u32 pc) (type u16 w))
    (setf (tms9900-pc cpu) (logand (+ pc 2) #xFFFE))
    w))

;;; ---- Status Flag Helpers -----------------------------------------------------------------

(defun tms-odd-parity8 (b)
  (declare (type u8 b))
  (let* ((x (logxor b (ash b -4)))
         (y (logxor x (ash x -2)))
         (z (logxor y (ash y -1))))
    (declare (type u32 x y z))
    (logand z 1)))

(defun tms-set-cmp16 (cpu a b)
  "set L>, A>, EQ from comparing 16-bit A against B"
  (declare (type tms9900 cpu) (type u16 a b))
  (let* ((st (logand (tms9900-st cpu) (logxor (logior +st-lgt+ +st-agt+ +st-eq+) #xFFFF)))
         (sa (logand (ash a -15) 1))
         (sb (logand (ash b -15) 1))
         (lgt (if (> a b) +st-lgt+ 0))
         (agt (if (if (= sa sb) (> a b) (= sa 0)) +st-agt+ 0))
         (eqf (if (= a b) +st-eq+ 0)))
    (declare (type u32 st sa sb lgt agt eqf))
    (setf (tms9900-st cpu) (logior st lgt agt eqf)))
  nil)

(defun tms-set-cmp8 (cpu a b)
  "set L>, A>, EQ from comparing 8-bit A against B"
  (declare (type tms9900 cpu) (type u8 a b))
  (let* ((st (logand (tms9900-st cpu) (logxor (logior +st-lgt+ +st-agt+ +st-eq+) #xFFFF)))
         (sa (logand (ash a -7) 1))
         (sb (logand (ash b -7) 1))
         (lgt (if (> a b) +st-lgt+ 0))
         (agt (if (if (= sa sb) (> a b) (= sa 0)) +st-agt+ 0))
         (eqf (if (= a b) +st-eq+ 0)))
    (declare (type u32 st sa sb lgt agt eqf))
    (setf (tms9900-st cpu) (logior st lgt agt eqf)))
  nil)

(defun tms-set-op (cpu b)
  "set Odd Parity (OP) from byte B"
  (declare (type tms9900 cpu) (type u8 b))
  (let ((st (logand (tms9900-st cpu) (logxor +st-op+ #xFFFF))))
    (declare (type u32 st))
    (setf (tms9900-st cpu) (if (/= (tms-odd-parity8 b) 0) (logior st +st-op+) st)))
  nil)

(defun tms-set-c-ov (cpu carry ovf)
  (declare (type tms9900 cpu) (type u8 carry ovf))
  (let ((st (logand (tms9900-st cpu) (logxor (logior +st-c+ +st-ov+) #xFFFF))))
    (declare (type u32 st))
    (setf (tms9900-st cpu)
          (logior st (if (/= carry 0) +st-c+ 0) (if (/= ovf 0) +st-ov+ 0))))
  nil)

(defun tms-set-eq (cpu bit)
  (declare (type tms9900 cpu) (type u8 bit))
  (let ((st (logand (tms9900-st cpu) (logxor +st-eq+ #xFFFF))))
    (declare (type u32 st))
    (setf (tms9900-st cpu) (if (/= bit 0) (logior st +st-eq+) st)))
  nil)

;;; ---- General Operand Effective Address (Ts=0..3) -----------------------------------------

(defun tms-ea (cpu mode reg inc)
  "resolve TMS9900 addressing mode (0=Rn, 1=*Rn, 2=@sym/@idx(Rn), 3=*Rn+ with INC=1 or 2)"
  (declare (type tms9900 cpu) (type u32 mode reg inc))
  (cond
    ((= mode 0) (tms-reg-addr cpu reg))
    ((= mode 1) (tms9900-reg-read cpu reg))
    ((= mode 2)
     (let ((disp (tms-fetch16 cpu)))
       (declare (type u32 disp))
       (if (= reg 0)
           disp
           (logand (+ disp (tms9900-reg-read cpu reg)) #xFFFF))))
    (t
     (let ((ea (tms9900-reg-read cpu reg)))
       (declare (type u32 ea))
       (tms9900-reg-write cpu reg (logand (+ ea inc) #xFFFF))
       ea))))

;;; ---- Context Switch (BLWP / XOP / IRQ) ---------------------------------------------------

(defun tms-context-switch (cpu new-wp new-pc)
  (declare (type tms9900 cpu) (type u16 new-wp new-pc))
  (let ((old-wp (tms9900-wp cpu))
        (old-pc (tms9900-pc cpu))
        (old-st (tms9900-st cpu))
        (wp (logand new-wp #xFFFE))
        (pc (logand new-pc #xFFFE)))
    (declare (type u16 old-wp old-pc old-st wp pc))
    (setf (tms9900-wp cpu) wp
          (tms9900-pc cpu) pc)
    (tms9900-reg-write cpu 13 old-wp)
    (tms9900-reg-write cpu 14 old-pc)
    (tms9900-reg-write cpu 15 old-st))
  nil)

;;; ---- ALU Helpers -------------------------------------------------------------------------

(defun tms-add16 (cpu dst src)
  (declare (type tms9900 cpu) (type u16 dst src))
  (let* ((sum (+ dst src))
         (res (logand sum #xFFFF))
         (cy (if (>= sum #x10000) 1 0))
         (ov (if (/= (logand (logand (logxor (logxor dst src) #xFFFF)
                                     (logxor dst res))
                             #x8000)
                     0)
                 1 0)))
    (declare (type u32 sum res) (type u8 cy ov))
    (tms-set-cmp16 cpu res 0)
    (tms-set-c-ov cpu cy ov)
    res))

(defun tms-sub16 (cpu dst src)
  "compute DST - SRC = DST + (~SRC & FFFF) + 1 with TMS9900 carry and overflow"
  (declare (type tms9900 cpu) (type u16 dst src))
  (let* ((inv (logxor src #xFFFF))
         (sum (+ dst inv 1))
         (res (logand sum #xFFFF))
         (cy (if (>= sum #x10000) 1 0))
         (ov (if (/= (logand (logand (logxor dst src)
                                     (logxor dst res))
                             #x8000)
                     0)
                 1 0)))
    (declare (type u32 inv sum res) (type u8 cy ov))
    (tms-set-cmp16 cpu res 0)
    (tms-set-c-ov cpu cy ov)
    res))

(defun tms-add8 (cpu dst src)
  (declare (type tms9900 cpu) (type u8 dst src))
  (let* ((sum (+ dst src))
         (res (logand sum #xFF))
         (cy (if (>= sum #x100) 1 0))
         (ov (if (/= (logand (logand (logxor (logxor dst src) #xFF)
                                     (logxor dst res))
                             #x80)
                     0)
                 1 0)))
    (declare (type u32 sum res) (type u8 cy ov))
    (tms-set-cmp8 cpu res 0)
    (tms-set-c-ov cpu cy ov)
    (tms-set-op cpu res)
    res))

(defun tms-sub8 (cpu dst src)
  (declare (type tms9900 cpu) (type u8 dst src))
  (let* ((inv (logxor src #xFF))
         (sum (+ dst inv 1))
         (res (logand sum #xFF))
         (cy (if (>= sum #x100) 1 0))
         (ov (if (/= (logand (logand (logxor dst src)
                                     (logxor dst res))
                             #x80)
                     0)
                 1 0)))
    (declare (type u32 inv sum res) (type u8 cy ov))
    (tms-set-cmp8 cpu res 0)
    (tms-set-c-ov cpu cy ov)
    (tms-set-op cpu res)
    res))

;;; ---- Reset & Interrupts ------------------------------------------------------------------

(defun tms9900-reset (cpu)
  (declare (type tms9900 cpu))
  (setf (tms9900-wp cpu) (logand (tms9900-read16 0) #xFFFE)
        (tms9900-pc cpu) (logand (tms9900-read16 2) #xFFFE)
        (tms9900-npc cpu) (tms9900-pc cpu)
        (tms9900-st cpu) 0
        (tms9900-idle cpu) 0
        (tms9900-irq-pend cpu) 0
        (tms9900-irq-level cpu) 15
        (tms9900-cycles cpu) 0
        (tms9900-exc cpu) 0
        (tms9900-refused cpu) 0)
  nil)

(defun tms9900-irq (cpu level)
  "request hardware interrupt at priority LEVEL (1..15); latched until serviced"
  (declare (type tms9900 cpu) (type u8 level))
  (let ((lv (logand level #x0F)))
    (declare (type u8 lv))
    (when (or (= (tms9900-irq-pend cpu) 0)
              (< lv (tms9900-irq-level cpu)))
      (setf (tms9900-irq-pend cpu) 1
            (tms9900-irq-level cpu) lv)))
  nil)

(defun tms-check-irq (cpu)
  (declare (type tms9900 cpu))
  (if (and (/= (tms9900-irq-pend cpu) 0)
           (<= (tms9900-irq-level cpu) (logand (tms9900-st cpu) +st-im-mask+)))
      (let* ((lv (tms9900-irq-level cpu))
             (vec (ash lv 2))
             (nwp (tms9900-read16 vec))
             (npc (tms9900-read16 (+ vec 2)))
             (nmask (if (> lv 0) (- lv 1) 0)))
        (declare (type u32 lv vec nmask) (type u16 nwp npc))
        (setf (tms9900-irq-pend cpu) 0
              (tms9900-irq-level cpu) 15
              (tms9900-idle cpu) 0)
        (tms-context-switch cpu nwp npc)
        (setf (tms9900-st cpu)
              (logior (logand (tms9900-st cpu) #xFFF0) nmask))
        (setf (tms9900-cycles cpu) (wrap 64 (+ (tms9900-cycles cpu) 22)))
        22)
      0))

;;; ---- Shift / Branch / CRU Helpers --------------------------------------------------------

(defun tms-shift-count (cpu c0)
  (declare (type tms9900 cpu) (type u32 c0))
  (if (/= c0 0)
      c0
      (let ((r0c (logand (tms9900-reg-read cpu 0) #x0F)))
        (declare (type u32 r0c))
        (if (/= r0c 0) r0c 16))))

(defun tms-set-c (cpu carry)
  (declare (type tms9900 cpu) (type u8 carry))
  (let ((st (logand (tms9900-st cpu) (logxor +st-c+ #xFFFF))))
    (declare (type u32 st))
    (setf (tms9900-st cpu) (if (/= carry 0) (logior st +st-c+) st)))
  nil)

(defun tms-branch (cpu disp take)
  (declare (type tms9900 cpu) (type u32 disp) (type u8 take))
  (if (/= take 0)
      (let ((sdisp (if (>= disp #x80) (- disp 256) disp)))
        (declare (type s32 sdisp))
        (setf (tms9900-pc cpu) (logand (+ (tms9900-pc cpu) (* sdisp 2)) #xFFFE))
        10)
      8))

(defun tms-cru-bit-addr (cpu disp)
  (declare (type tms9900 cpu) (type u32 disp))
  (let* ((sdisp (if (>= disp #x80) (- disp 256) disp))
         (base (ash (tms9900-reg-read cpu 12) -1)))
    (declare (type s32 sdisp) (type u32 base))
    (logand (+ base sdisp) #xFFF)))

;;; ---- Format V: Shifts (0800h..0BFFh) -----------------------------------------------------

(definsn tms9900 sra "0000 1000 c:4 r:4"
  (:asm "sra" r c)
  (:doc "Shift Right Arithmetic")
  (let* ((cnt (tms-shift-count cpu c))
         (val (tms9900-reg-read cpu r))
         (sgn (logand val #x8000))
         (cy 0))
    (declare (type u32 cnt val sgn) (type u8 cy))
    (dotimes (i cnt)
      (setq cy (logand val 1))
      (setq val (logior (ash val -1) sgn)))
    (tms9900-reg-write cpu r (logand val #xFFFF))
    (tms-set-cmp16 cpu (logand val #xFFFF) 0)
    (tms-set-c cpu cy)
    (+ 12 (* 2 cnt))))

(definsn tms9900 srl "0000 1001 c:4 r:4"
  (:asm "srl" r c)
  (:doc "Shift Right Logical")
  (let* ((cnt (tms-shift-count cpu c))
         (val (tms9900-reg-read cpu r))
         (cy 0))
    (declare (type u32 cnt val) (type u8 cy))
    (dotimes (i cnt)
      (setq cy (logand val 1))
      (setq val (ash val -1)))
    (tms9900-reg-write cpu r (logand val #xFFFF))
    (tms-set-cmp16 cpu (logand val #xFFFF) 0)
    (tms-set-c cpu cy)
    (+ 12 (* 2 cnt))))

(definsn tms9900 sla "0000 1010 c:4 r:4"
  (:asm "sla" r c)
  (:doc "Shift Left Arithmetic")
  (let* ((cnt (tms-shift-count cpu c))
         (val (tms9900-reg-read cpu r))
         (cy 0)
         (ov 0))
    (declare (type u32 cnt val) (type u8 cy ov))
    (dotimes (i cnt)
      (let ((old-s (logand val #x8000)))
        (declare (type u32 old-s))
        (setq cy (logand (ash val -15) 1))
        (setq val (logand (ash val 1) #xFFFF))
        (when (/= (logand val #x8000) old-s)
          (setq ov 1))))
    (tms9900-reg-write cpu r (logand val #xFFFF))
    (tms-set-cmp16 cpu (logand val #xFFFF) 0)
    (tms-set-c-ov cpu cy ov)
    (+ 12 (* 2 cnt))))

(definsn tms9900 src "0000 1011 c:4 r:4"
  (:asm "src" r c)
  (:doc "Shift Right Circular")
  (let* ((cnt (tms-shift-count cpu c))
         (val (tms9900-reg-read cpu r))
         (cy 0))
    (declare (type u32 cnt val) (type u8 cy))
    (dotimes (i cnt)
      (setq cy (logand val 1))
      (setq val (logior (ash val -1) (if (/= cy 0) #x8000 0))))
    (tms9900-reg-write cpu r (logand val #xFFFF))
    (tms-set-cmp16 cpu (logand val #xFFFF) 0)
    (tms-set-c cpu cy)
    (+ 12 (* 2 cnt))))

;;; ---- Format VI: Single-Operand Instructions (0400h..077Fh) -------------------------------

(definsn tms9900 blwp "0000 0100 00 ts:2 s:4"
  (:asm "blwp" ts s)
  (:doc "Branch and Load Workspace Pointer")
  (let* ((ea (tms-ea cpu ts s 2))
         (nwp (tms9900-read16 ea))
         (npc (tms9900-read16 (logand (+ ea 2) #xFFFE))))
    (declare (type u32 ea) (type u16 nwp npc))
    (tms-context-switch cpu nwp npc))
  26)

(definsn tms9900 b "0000 0100 01 ts:2 s:4"
  (:asm "b" ts s)
  (:doc "Branch")
  (let ((ea (tms-ea cpu ts s 2)))
    (declare (type u32 ea))
    (setf (tms9900-pc cpu) (logand ea #xFFFE)))
  8)

(definsn tms9900 x "0000 0100 10 ts:2 s:4"
  (:asm "x" ts s)
  (:doc "Execute (indirectly resolved in tms9900-step)")
  (tms-ea cpu ts s 2)
  8)

(definsn tms9900 clr "0000 0100 11 ts:2 s:4"
  (:asm "clr" ts s)
  (:doc "Clear Operand")
  (let ((ea (tms-ea cpu ts s 2)))
    (declare (type u32 ea))
    (tms9900-write16 ea 0))
  10)

(definsn tms9900 neg "0000 0101 00 ts:2 s:4"
  (:asm "neg" ts s)
  (:doc "Negate Operand")
  (let* ((ea (tms-ea cpu ts s 2))
         (v (tms9900-read16 ea))
         (res (logand (- #x10000 v) #xFFFF)))
    (declare (type u32 ea v res))
    (tms9900-write16 ea res)
    (tms-set-cmp16 cpu res 0)
    (tms-set-c-ov cpu (if (= v 0) 1 0) (if (= v #x8000) 1 0)))
  12)

(definsn tms9900 inv "0000 0101 01 ts:2 s:4"
  (:asm "inv" ts s)
  (:doc "Invert Operand")
  (let* ((ea (tms-ea cpu ts s 2))
         (res (logxor (tms9900-read16 ea) #xFFFF)))
    (declare (type u32 ea) (type u16 res))
    (tms9900-write16 ea res)
    (tms-set-cmp16 cpu res 0))
  10)

(definsn tms9900 inc "0000 0101 10 ts:2 s:4"
  (:asm "inc" ts s)
  (:doc "Increment Operand by 1")
  (let* ((ea (tms-ea cpu ts s 2))
         (res (tms-add16 cpu (tms9900-read16 ea) 1)))
    (declare (type u32 ea) (type u16 res))
    (tms9900-write16 ea res))
  10)

(definsn tms9900 inct "0000 0101 11 ts:2 s:4"
  (:asm "inct" ts s)
  (:doc "Increment Operand by 2")
  (let* ((ea (tms-ea cpu ts s 2))
         (res (tms-add16 cpu (tms9900-read16 ea) 2)))
    (declare (type u32 ea) (type u16 res))
    (tms9900-write16 ea res))
  10)

(definsn tms9900 dec "0000 0110 00 ts:2 s:4"
  (:asm "dec" ts s)
  (:doc "Decrement Operand by 1")
  (let* ((ea (tms-ea cpu ts s 2))
         (res (tms-sub16 cpu (tms9900-read16 ea) 1)))
    (declare (type u32 ea) (type u16 res))
    (tms9900-write16 ea res))
  10)

(definsn tms9900 dect "0000 0110 01 ts:2 s:4"
  (:asm "dect" ts s)
  (:doc "Decrement Operand by 2")
  (let* ((ea (tms-ea cpu ts s 2))
         (res (tms-sub16 cpu (tms9900-read16 ea) 2)))
    (declare (type u32 ea) (type u16 res))
    (tms9900-write16 ea res))
  10)

(definsn tms9900 bl "0000 0110 10 ts:2 s:4"
  (:asm "bl" ts s)
  (:doc "Branch and Link")
  (let ((ea (tms-ea cpu ts s 2)))
    (declare (type u32 ea))
    (tms9900-reg-write cpu 11 (tms9900-pc cpu))
    (setf (tms9900-pc cpu) (logand ea #xFFFE)))
  12)

(definsn tms9900 swpb "0000 0110 11 ts:2 s:4"
  (:asm "swpb" ts s)
  (:doc "Swap Bytes")
  (let* ((ea (tms-ea cpu ts s 2))
         (v (tms9900-read16 ea))
         (res (logior (ash (logand v #xFF) 8) (logand (ash v -8) #xFF))))
    (declare (type u32 ea) (type u16 v res))
    (tms9900-write16 ea res))
  10)

(definsn tms9900 seto "0000 0111 00 ts:2 s:4"
  (:asm "seto" ts s)
  (:doc "Set to Ones")
  (let ((ea (tms-ea cpu ts s 2)))
    (declare (type u32 ea))
    (tms9900-write16 ea #xFFFF))
  10)

(definsn tms9900 abs "0000 0111 01 ts:2 s:4"
  (:asm "abs" ts s)
  (:doc "Absolute Value")
  (let* ((ea (tms-ea cpu ts s 2))
         (v (tms9900-read16 ea))
         (neg (/= (logand v #x8000) 0))
         (res (if neg (logand (- #x10000 v) #xFFFF) v)))
    (declare (type u32 ea v res))
    (tms-set-cmp16 cpu v 0)
    (tms-set-c-ov cpu 0 (if (= v #x8000) 1 0))
    (when neg (tms9900-write16 ea res)))
  14)

;;; ---- Formats VII & VIII: Immediate & Control Instructions (0200h..03FFh) -----------------

(definsn tms9900 li "0000 0010 000 - r:4"
  (:asm "li" r)
  (:doc "Load Immediate")
  (let ((imm (tms-fetch16 cpu)))
    (declare (type u16 imm))
    (tms9900-reg-write cpu r imm)
    (tms-set-cmp16 cpu imm 0))
  12)

(definsn tms9900 ai "0000 0010 001 - r:4"
  (:asm "ai" r)
  (:doc "Add Immediate")
  (let* ((imm (tms-fetch16 cpu))
         (res (tms-add16 cpu (tms9900-reg-read cpu r) imm)))
    (declare (type u16 imm res))
    (tms9900-reg-write cpu r res))
  14)

(definsn tms9900 andi "0000 0010 010 - r:4"
  (:asm "andi" r)
  (:doc "AND Immediate")
  (let* ((imm (tms-fetch16 cpu))
         (res (logand (tms9900-reg-read cpu r) imm)))
    (declare (type u16 imm res))
    (tms9900-reg-write cpu r res)
    (tms-set-cmp16 cpu res 0))
  14)

(definsn tms9900 ori "0000 0010 011 - r:4"
  (:asm "ori" r)
  (:doc "OR Immediate")
  (let* ((imm (tms-fetch16 cpu))
         (res (logior (tms9900-reg-read cpu r) imm)))
    (declare (type u16 imm res))
    (tms9900-reg-write cpu r res)
    (tms-set-cmp16 cpu res 0))
  14)

(definsn tms9900 ci "0000 0010 100 - r:4"
  (:asm "ci" r)
  (:doc "Compare Immediate")
  (let ((imm (tms-fetch16 cpu)))
    (declare (type u16 imm))
    (tms-set-cmp16 cpu (tms9900-reg-read cpu r) imm))
  14)

(definsn tms9900 stwp "0000 0010 101 - r:4"
  (:asm "stwp" r)
  (:doc "Store Workspace Pointer")
  (tms9900-reg-write cpu r (tms9900-wp cpu))
  8)

(definsn tms9900 stst "0000 0010 110 - r:4"
  (:asm "stst" r)
  (:doc "Store Status Register")
  (tms9900-reg-write cpu r (tms9900-st cpu))
  8)

(definsn tms9900 lwpi "0000 0010 111 -----"
  (:asm "lwpi")
  (:doc "Load Workspace Pointer Immediate")
  (setf (tms9900-wp cpu) (logand (tms-fetch16 cpu) #xFFFE))
  10)

(definsn tms9900 limi "0000 0011 000 -----"
  (:asm "limi")
  (:doc "Load Interrupt Mask Immediate")
  (let ((imm (tms-fetch16 cpu)))
    (declare (type u16 imm))
    (setf (tms9900-st cpu)
          (logior (logand (tms9900-st cpu) #xFFF0) (logand imm #x000F))))
  16)

(definsn tms9900 idle "0000 0011 010 -----"
  (:asm "idle")
  (:doc "Idle until Interrupt")
  (setf (tms9900-idle cpu) 1)
  12)

(definsn tms9900 rset "0000 0011 011 -----"
  (:asm "rset")
  (:doc "Reset Interrupt Mask")
  (setf (tms9900-st cpu) (logand (tms9900-st cpu) #xFFF0))
  12)

(definsn tms9900 rtwp "0000 0011 100 -----"
  (:asm "rtwp")
  (:doc "Return with Workspace Pointer")
  (let ((old-wp (tms9900-reg-read cpu 13))
        (old-pc (tms9900-reg-read cpu 14))
        (old-st (tms9900-reg-read cpu 15)))
    (declare (type u16 old-wp old-pc old-st))
    (setf (tms9900-wp cpu) (logand old-wp #xFFFE)
          (tms9900-pc cpu) (logand old-pc #xFFFE)
          (tms9900-st cpu) old-st))
  14)

(definsn tms9900 ckon "0000 0011 101 -----"
  (:asm "ckon")
  (:doc "Clock On (external)")
  12)

(definsn tms9900 ckof "0000 0011 110 -----"
  (:asm "ckof")
  (:doc "Clock Off (external)")
  12)

(definsn tms9900 lrex "0000 0011 111 -----"
  (:asm "lrex")
  (:doc "Load or Restart Execution (external)")
  12)

;;; ---- Format II: Jumps & Single-Bit CRU (1000h..1FFFh) ------------------------------------

(definsn tms9900 jmp "0001 0000 disp:8"
  (:asm "jmp" disp)
  (:doc "Unconditional Jump")
  (tms-branch cpu disp 1))

(definsn tms9900 jlt "0001 0001 disp:8"
  (:asm "jlt" disp)
  (:doc "Jump if Less Than (signed: A>=0 and EQ=0)")
  (let ((st (tms9900-st cpu)))
    (declare (type u32 st))
    (tms-branch cpu disp (if (and (= (logand st +st-agt+) 0) (= (logand st +st-eq+) 0)) 1 0))))

(definsn tms9900 jle "0001 0010 disp:8"
  (:asm "jle" disp)
  (:doc "Jump if Logical Low or Equal (L>=0 or EQ=1)")
  (let ((st (tms9900-st cpu)))
    (declare (type u32 st))
    (tms-branch cpu disp (if (or (= (logand st +st-lgt+) 0) (/= (logand st +st-eq+) 0)) 1 0))))

(definsn tms9900 jeq "0001 0011 disp:8"
  (:asm "jeq" disp)
  (:doc "Jump if Equal (EQ=1)")
  (tms-branch cpu disp (if (/= (logand (tms9900-st cpu) +st-eq+) 0) 1 0)))

(definsn tms9900 jhe "0001 0100 disp:8"
  (:asm "jhe" disp)
  (:doc "Jump if Logical High or Equal (L>=1 or EQ=1)")
  (let ((st (tms9900-st cpu)))
    (declare (type u32 st))
    (tms-branch cpu disp (if (or (/= (logand st +st-lgt+) 0) (/= (logand st +st-eq+) 0)) 1 0))))

(definsn tms9900 jgt "0001 0101 disp:8"
  (:asm "jgt" disp)
  (:doc "Jump if Greater Than (signed: A>=1)")
  (tms-branch cpu disp (if (/= (logand (tms9900-st cpu) +st-agt+) 0) 1 0)))

(definsn tms9900 jne "0001 0110 disp:8"
  (:asm "jne" disp)
  (:doc "Jump if Not Equal (EQ=0)")
  (tms-branch cpu disp (if (= (logand (tms9900-st cpu) +st-eq+) 0) 1 0)))

(definsn tms9900 jnc "0001 0111 disp:8"
  (:asm "jnc" disp)
  (:doc "Jump if No Carry (C=0)")
  (tms-branch cpu disp (if (= (logand (tms9900-st cpu) +st-c+) 0) 1 0)))

(definsn tms9900 joc "0001 1000 disp:8"
  (:asm "joc" disp)
  (:doc "Jump on Carry (C=1)")
  (tms-branch cpu disp (if (/= (logand (tms9900-st cpu) +st-c+) 0) 1 0)))

(definsn tms9900 jno "0001 1001 disp:8"
  (:asm "jno" disp)
  (:doc "Jump if No Overflow (OV=0)")
  (tms-branch cpu disp (if (= (logand (tms9900-st cpu) +st-ov+) 0) 1 0)))

(definsn tms9900 jl "0001 1010 disp:8"
  (:asm "jl" disp)
  (:doc "Jump if Logical Low (L>=0 and EQ=0)")
  (let ((st (tms9900-st cpu)))
    (declare (type u32 st))
    (tms-branch cpu disp (if (and (= (logand st +st-lgt+) 0) (= (logand st +st-eq+) 0)) 1 0))))

(definsn tms9900 jh "0001 1011 disp:8"
  (:asm "jh" disp)
  (:doc "Jump if Logical High (L>=1 and EQ=0)")
  (let ((st (tms9900-st cpu)))
    (declare (type u32 st))
    (tms-branch cpu disp (if (and (/= (logand st +st-lgt+) 0) (= (logand st +st-eq+) 0)) 1 0))))

(definsn tms9900 jop "0001 1100 disp:8"
  (:asm "jop" disp)
  (:doc "Jump on Odd Parity (OP=1)")
  (tms-branch cpu disp (if (/= (logand (tms9900-st cpu) +st-op+) 0) 1 0)))

(definsn tms9900 sbo "0001 1101 disp:8"
  (:asm "sbo" disp)
  (:doc "Set CRU Bit to One")
  (tms9900-cru-write (tms-cru-bit-addr cpu disp) 1)
  12)

(definsn tms9900 sbz "0001 1110 disp:8"
  (:asm "sbz" disp)
  (:doc "Set CRU Bit to Zero")
  (tms9900-cru-write (tms-cru-bit-addr cpu disp) 0)
  12)

(definsn tms9900 tb "0001 1111 disp:8"
  (:asm "tb" disp)
  (:doc "Test CRU Bit")
  (tms-set-eq cpu (tms9900-cru-read (tms-cru-bit-addr cpu disp)))
  12)

;;; ---- Formats III, IV, IX (2000h..3FFFh) --------------------------------------------------

(definsn tms9900 coc "0010 00 d:4 ts:2 s:4"
  (:asm "coc" ts s d)
  (:doc "Compare Ones Corresponding")
  (let* ((ea (tms-ea cpu ts s 2))
         (sv (tms9900-read16 ea))
         (dv (tms9900-reg-read cpu d)))
    (declare (type u32 ea) (type u16 sv dv))
    (tms-set-eq cpu (if (= (logand sv (logxor dv #xFFFF)) 0) 1 0)))
  14)

(definsn tms9900 czc "0010 01 d:4 ts:2 s:4"
  (:asm "czc" ts s d)
  (:doc "Compare Zeros Corresponding")
  (let* ((ea (tms-ea cpu ts s 2))
         (sv (tms9900-read16 ea))
         (dv (tms9900-reg-read cpu d)))
    (declare (type u32 ea) (type u16 sv dv))
    (tms-set-eq cpu (if (= (logand sv dv) 0) 1 0)))
  14)

(definsn tms9900 xor "0010 10 d:4 ts:2 s:4"
  (:asm "xor" ts s d)
  (:doc "Exclusive OR")
  (let* ((ea (tms-ea cpu ts s 2))
         (res (logxor (tms9900-read16 ea) (tms9900-reg-read cpu d))))
    (declare (type u32 ea) (type u16 res))
    (tms9900-reg-write cpu d res)
    (tms-set-cmp16 cpu res 0))
  14)

(definsn tms9900 xop "0010 11 d:4 ts:2 s:4"
  (:asm "xop" ts s d)
  (:doc "Extended Operation")
  (let* ((ea (tms-ea cpu ts s 2))
         (vec (+ #x0040 (ash d 2)))
         (nwp (tms9900-read16 vec))
         (npc (tms9900-read16 (+ vec 2))))
    (declare (type u32 ea vec) (type u16 nwp npc))
    (tms-context-switch cpu nwp npc)
    (tms9900-reg-write cpu 11 (logand ea #xFFFF))
    (setf (tms9900-st cpu) (logior (tms9900-st cpu) +st-x+)))
  36)

(definsn tms9900 ldcr "0011 00 c:4 ts:2 s:4"
  (:asm "ldcr" ts s c)
  (:doc "Load Communication Register")
  (let* ((cnt (if (= c 0) 16 c))
         (byte-p (<= cnt 8))
         (ea (tms-ea cpu ts s (if byte-p 1 2)))
         (val (if byte-p (tms9900-read8 ea) (tms9900-read16 ea)))
         (base (ash (tms9900-reg-read cpu 12) -1)))
    (declare (type u32 cnt ea val base))
    (if byte-p
        (progn
          (tms-set-cmp8 cpu (logand val #xFF) 0)
          (tms-set-op cpu (logand val #xFF)))
        (tms-set-cmp16 cpu (logand val #xFFFF) 0))
    (dotimes (i cnt)
      (tms9900-cru-write (logand (+ base i) #xFFF) (logand (ash val (- i)) 1)))
    (+ 20 (* 2 cnt))))

(definsn tms9900 stcr "0011 01 c:4 ts:2 s:4"
  (:asm "stcr" ts s c)
  (:doc "Store Communication Register")
  (let* ((cnt (if (= c 0) 16 c))
         (byte-p (<= cnt 8))
         (ea (tms-ea cpu ts s (if byte-p 1 2)))
         (base (ash (tms9900-reg-read cpu 12) -1))
         (val 0))
    (declare (type u32 cnt ea base val))
    (dotimes (i cnt)
      (when (/= (tms9900-cru-read (logand (+ base i) #xFFF)) 0)
        (setq val (logior val (ash 1 i)))))
    (if byte-p
        (let ((b (logand val #xFF)))
          (declare (type u8 b))
          (tms9900-write8 ea b)
          (tms-set-cmp8 cpu b 0)
          (tms-set-op cpu b))
        (let ((w (logand val #xFFFF)))
          (declare (type u16 w))
          (tms9900-write16 ea w)
          (tms-set-cmp16 cpu w 0)))
    (+ 42 (* 2 cnt))))

(definsn tms9900 mpy "0011 10 d:4 ts:2 s:4"
  (:asm "mpy" ts s d)
  (:doc "Unsigned 16x16 Multiply into Rd:R(d+1)")
  (let* ((ea (tms-ea cpu ts s 2))
         (sv (tms9900-read16 ea))
         (dv (tms9900-reg-read cpu d))
         (prod (* (the u32 sv) (the u32 dv))))
    (declare (type u32 ea sv dv prod))
    (tms9900-reg-write cpu d (logand (ash prod -16) #xFFFF))
    (tms9900-reg-write cpu (logand (+ d 1) #x0F) (logand prod #xFFFF)))
  52)

(definsn tms9900 div "0011 11 d:4 ts:2 s:4"
  (:asm "div" ts s d)
  (:doc "Unsigned 32/16 Divide Rd:R(d+1) by S")
  (let* ((ea (tms-ea cpu ts s 2))
         (sv (tms9900-read16 ea))
         (hi (tms9900-reg-read cpu d))
         (lo (tms9900-reg-read cpu (logand (+ d 1) #x0F))))
    (declare (type u32 ea sv hi lo))
    (if (<= sv hi)
        (setf (tms9900-st cpu) (logior (tms9900-st cpu) +st-ov+))
        (let* ((num (logior (ash hi 16) lo))
               (q (truncate num sv))
               (r (- num (* q sv))))
          (declare (type u32 num q r))
          (setf (tms9900-st cpu) (logand (tms9900-st cpu) (logxor +st-ov+ #xFFFF)))
          (tms9900-reg-write cpu d (logand q #xFFFF))
          (tms9900-reg-write cpu (logand (+ d 1) #x0F) (logand r #xFFFF)))))
  92)

;;; ---- Format I: Dual-Operand Instructions (4000h..FFFFh) ----------------------------------

(definsn tms9900 szc "0100 td:2 d:4 ts:2 s:4"
  (:asm "szc" ts s td d)
  (:doc "Set Zeros Corresponding (word)")
  (let* ((sea (tms-ea cpu ts s 2))
         (dea (tms-ea cpu td d 2))
         (sv (tms9900-read16 sea))
         (res (logand (tms9900-read16 dea) (logxor sv #xFFFF))))
    (declare (type u32 sea dea) (type u16 sv res))
    (tms9900-write16 dea res)
    (tms-set-cmp16 cpu res 0))
  14)

(definsn tms9900 szcb "0101 td:2 d:4 ts:2 s:4"
  (:asm "szcb" ts s td d)
  (:doc "Set Zeros Corresponding (byte)")
  (let* ((sea (tms-ea cpu ts s 1))
         (dea (tms-ea cpu td d 1))
         (sv (tms9900-read8 sea))
         (res (logand (tms9900-read8 dea) (logxor sv #xFF))))
    (declare (type u32 sea dea) (type u8 sv res))
    (tms9900-write8 dea res)
    (tms-set-cmp8 cpu res 0)
    (tms-set-op cpu res))
  14)

(definsn tms9900 s "0110 td:2 d:4 ts:2 s:4"
  (:asm "s" ts s td d)
  (:doc "Subtract Words")
  (let* ((sea (tms-ea cpu ts s 2))
         (dea (tms-ea cpu td d 2))
         (sv (tms9900-read16 sea))
         (res (tms-sub16 cpu (tms9900-read16 dea) sv)))
    (declare (type u32 sea dea) (type u16 sv res))
    (tms9900-write16 dea res))
  14)

(definsn tms9900 sb "0111 td:2 d:4 ts:2 s:4"
  (:asm "sb" ts s td d)
  (:doc "Subtract Bytes")
  (let* ((sea (tms-ea cpu ts s 1))
         (dea (tms-ea cpu td d 1))
         (sv (tms9900-read8 sea))
         (res (tms-sub8 cpu (tms9900-read8 dea) sv)))
    (declare (type u32 sea dea) (type u8 sv res))
    (tms9900-write8 dea res))
  14)

(definsn tms9900 c "1000 td:2 d:4 ts:2 s:4"
  (:asm "c" ts s td d)
  (:doc "Compare Words")
  (let* ((sea (tms-ea cpu ts s 2))
         (dea (tms-ea cpu td d 2))
         (sv (tms9900-read16 sea)))
    (declare (type u32 sea dea) (type u16 sv))
    (tms-set-cmp16 cpu sv (tms9900-read16 dea)))
  14)

(definsn tms9900 cb "1001 td:2 d:4 ts:2 s:4"
  (:asm "cb" ts s td d)
  (:doc "Compare Bytes")
  (let* ((sea (tms-ea cpu ts s 1))
         (dea (tms-ea cpu td d 1))
         (sv (tms9900-read8 sea))
         (dv (tms9900-read8 dea)))
    (declare (type u32 sea dea) (type u8 sv dv))
    (tms-set-cmp8 cpu sv dv)
    (tms-set-op cpu sv))
  14)

(definsn tms9900 a "1010 td:2 d:4 ts:2 s:4"
  (:asm "a" ts s td d)
  (:doc "Add Words")
  (let* ((sea (tms-ea cpu ts s 2))
         (dea (tms-ea cpu td d 2))
         (sv (tms9900-read16 sea))
         (res (tms-add16 cpu (tms9900-read16 dea) sv)))
    (declare (type u32 sea dea) (type u16 sv res))
    (tms9900-write16 dea res))
  14)

(definsn tms9900 ab "1011 td:2 d:4 ts:2 s:4"
  (:asm "ab" ts s td d)
  (:doc "Add Bytes")
  (let* ((sea (tms-ea cpu ts s 1))
         (dea (tms-ea cpu td d 1))
         (sv (tms9900-read8 sea))
         (res (tms-add8 cpu (tms9900-read8 dea) sv)))
    (declare (type u32 sea dea) (type u8 sv res))
    (tms9900-write8 dea res))
  14)

(definsn tms9900 mov "1100 td:2 d:4 ts:2 s:4"
  (:asm "mov" ts s td d)
  (:doc "Move Word")
  (let* ((sea (tms-ea cpu ts s 2))
         (dea (tms-ea cpu td d 2))
         (sv (tms9900-read16 sea)))
    (declare (type u32 sea dea) (type u16 sv))
    (tms9900-write16 dea sv)
    (tms-set-cmp16 cpu sv 0))
  14)

(definsn tms9900 movb "1101 td:2 d:4 ts:2 s:4"
  (:asm "movb" ts s td d)
  (:doc "Move Byte")
  (let* ((sea (tms-ea cpu ts s 1))
         (dea (tms-ea cpu td d 1))
         (sv (tms9900-read8 sea)))
    (declare (type u32 sea dea) (type u8 sv))
    (tms9900-write8 dea sv)
    (tms-set-cmp8 cpu sv 0)
    (tms-set-op cpu sv))
  14)

(definsn tms9900 soc "1110 td:2 d:4 ts:2 s:4"
  (:asm "soc" ts s td d)
  (:doc "Set Ones Corresponding (word)")
  (let* ((sea (tms-ea cpu ts s 2))
         (dea (tms-ea cpu td d 2))
         (sv (tms9900-read16 sea))
         (res (logior (tms9900-read16 dea) sv)))
    (declare (type u32 sea dea) (type u16 sv res))
    (tms9900-write16 dea res)
    (tms-set-cmp16 cpu res 0))
  14)

(definsn tms9900 socb "1111 td:2 d:4 ts:2 s:4"
  (:asm "socb" ts s td d)
  (:doc "Set Ones Corresponding (byte)")
  (let* ((sea (tms-ea cpu ts s 1))
         (dea (tms-ea cpu td d 1))
         (sv (tms9900-read8 sea))
         (res (logior (tms9900-read8 dea) sv)))
    (declare (type u32 sea dea) (type u8 sv res))
    (tms9900-write8 dea res)
    (tms-set-cmp8 cpu res 0)
    (tms-set-op cpu res))
  14)

;;; ---- Decoder & Executor ------------------------------------------------------------------

(defun tms9900-illegal (cpu insn)
  (declare (type tms9900 cpu) (type (unsigned-byte 16) insn) (ignore insn))
  (setf (tms9900-exc cpu) +exc-refused+
        (tms9900-refused cpu) 1)
  6)

(define-decoder tms9900-decode tms9900)
(define-executor tms9900-execute tms9900 :illegal tms9900-illegal)

;;; ---- Step & Run --------------------------------------------------------------------------

(defun tms9900-step (cpu)
  "execute one TMS9900 instruction (or service a pending interrupt) and return cycles consumed"
  (declare (type tms9900 cpu))
  (let ((ic (tms-check-irq cpu)))
    (declare (type u32 ic))
    (when (> ic 0)
      (setf (tms9900-npc cpu) (tms9900-pc cpu))
      (return-from tms9900-step ic)))
  (when (/= (tms9900-idle cpu) 0)
    (setf (tms9900-cycles cpu) (wrap 64 (+ (tms9900-cycles cpu) 6)))
    (return-from tms9900-step 6))
  (let ((op (tms-fetch16 cpu))
        (cyc 0)
        (xdepth 0))
    (declare (type u16 op) (type u32 cyc xdepth))
    ;; Resolve X (execute indirect, 0480h..04BFh) without recursion
    (loop while (and (= (logand op #xFFC0) #x0480) (< xdepth 4)) do
      (let* ((ts (logand (ash op -4) 3))
             (s (logand op #x0F))
             (ea (tms-ea cpu ts s 2)))
        (declare (type u32 ts s ea))
        (setq op (tms9900-read16 ea)
              cyc (+ cyc 8)
              xdepth (+ xdepth 1))))
    (setq cyc (+ cyc (tms9900-execute cpu op)))
    (setf (tms9900-npc cpu) (tms9900-pc cpu)
          (tms9900-cycles cpu) (wrap 64 (+ (tms9900-cycles cpu) cyc)))
    cyc))

(defun tms9900-run (cpu max-insns)
  "run up to MAX-INSNS instructions (stopping early on exc or idle)"
  (declare (type tms9900 cpu) (type u32 max-insns))
  (let ((n 0))
    (declare (type u32 n))
    (loop while (and (< n max-insns)
                     (= (tms9900-exc cpu) 0)
                     (= (tms9900-idle cpu) 0)) do
      (tms9900-step cpu)
      (setq n (+ n 1)))
    n))
