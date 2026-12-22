;;;; exec.lisp - Intel MCS-48 complete opcode interpreter, timer/counter, interrupts and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mcs48)

;;; ---- Internal RAM, Register Banks & Stack -------------------------------------------------------

(defun mcs48-ram-read (cpu addr)
  (declare (type mcs48 cpu) (type u8 addr))
  (aref (mcs48-ram cpu) (logand addr (mcs48-ram-mask cpu))))

(defun mcs48-ram-write (cpu addr val)
  (declare (type mcs48 cpu) (type u8 addr val))
  (setf (aref (mcs48-ram cpu) (logand addr (mcs48-ram-mask cpu))) val)
  nil)

(defun mcs48-reg-addr (cpu r)
  (declare (type mcs48 cpu) (type u8 r))
  (let ((base (if (/= (logand (mcs48-psw cpu) +psw-bs+) 0) #x18 #x00)))
    (declare (type u8 base))
    (logior base (logand r 7))))

(defun mcs48-reg-read (cpu r)
  (declare (type mcs48 cpu) (type u8 r))
  (mcs48-ram-read cpu (mcs48-reg-addr cpu r)))

(defun mcs48-reg-write (cpu r val)
  (declare (type mcs48 cpu) (type u8 r val))
  (mcs48-ram-write cpu (mcs48-reg-addr cpu r) val)
  nil)

(defun mcs48-fetch8 (cpu)
  (declare (type mcs48 cpu))
  (let* ((pc (mcs48-pc cpu))
         (v (mcs48-rom-read8 pc)))
    (declare (type u16 pc) (type u8 v))
    (setf (mcs48-pc cpu) (logior (logand pc #x800) (logand (+ pc 1) #x7FF)))
    v))

(defun mcs48-push-pc (cpu)
  (declare (type mcs48 cpu))
  (let* ((psw (mcs48-psw cpu))
         (sp (logand psw +psw-sp-mask+))
         (slot (+ #x08 (* sp 2)))
         (pc (mcs48-pc cpu)))
    (declare (type u8 psw sp slot) (type u16 pc))
    (mcs48-ram-write cpu slot (logand pc #xFF))
    (mcs48-ram-write cpu (+ slot 1) (logior (logand psw #xF0) (logand (ash pc -8) #x0F)))
    (setf (mcs48-psw cpu) (logior (logand psw #xF8) (logand (+ sp 1) 7) +psw-fixed+)))
  nil)

(defun mcs48-pop-pc (cpu restore-psw)
  (declare (type mcs48 cpu) (type u8 restore-psw))
  (let* ((psw (mcs48-psw cpu))
         (sp (logand (- (logand psw +psw-sp-mask+) 1) 7))
         (slot (+ #x08 (* sp 2)))
         (lo (mcs48-ram-read cpu slot))
         (hi (mcs48-ram-read cpu (+ slot 1))))
    (declare (type u8 psw sp slot lo hi))
    (setf (mcs48-pc cpu) (logior (ash (logand hi #x0F) 8) lo))
    (if (/= restore-psw 0)
        (setf (mcs48-psw cpu) (logior (logand hi #xF0) +psw-fixed+ sp)
              (mcs48-in-irq cpu) 0)
        (setf (mcs48-psw cpu) (logior (logand psw #xF8) +psw-fixed+ sp))))
  nil)

;;; ---- Timer / Counter ----------------------------------------------------------------------------

(defun mcs48-inc-timer (cpu)
  (declare (type mcs48 cpu))
  (let ((nt (logand (+ (mcs48-timer cpu) 1) #xFF)))
    (declare (type u8 nt))
    (setf (mcs48-timer cpu) nt)
    (when (= nt 0)
      (setf (mcs48-tf cpu) 1)
      (when (/= (mcs48-tirq-en cpu) 0)
        (setf (mcs48-tirq-pend cpu) 1))))
  nil)

(defun mcs48-tick-timer (cpu mcycles)
  (declare (type mcs48 cpu) (type u32 mcycles))
  (setf (mcs48-cycles cpu) (wrap 64 (+ (mcs48-cycles cpu) mcycles)))
  (when (= (mcs48-tmode cpu) 1)
    (let ((p (+ (mcs48-tprescale cpu) mcycles)))
      (declare (type u32 p))
      (loop while (>= p 32) do
        (setq p (- p 32))
        (mcs48-inc-timer cpu))
      (setf (mcs48-tprescale cpu) (logand p #x1F))))
  nil)

(defun mcs48-set-t1 (cpu level)
  "drive T1 test/counter input; falling edge (1->0) increments T in counter mode"
  (declare (type mcs48 cpu) (type u8 level))
  (let ((l (if (/= level 0) 1 0)))
    (declare (type u8 l))
    (when (and (= (mcs48-tmode cpu) 2) (= (mcs48-t1-last cpu) 1) (= l 0))
      (mcs48-inc-timer cpu))
    (setf (mcs48-t1-last cpu) l
          (mcs48-t1 cpu) l))
  nil)

;;; ---- ALU Helpers --------------------------------------------------------------------------------

(defun mcs48-add (cpu val carry-in)
  (declare (type mcs48 cpu) (type u8 val carry-in))
  (let* ((a (mcs48-a cpu))
         (lo (+ (logand a #x0F) (logand val #x0F) carry-in))
         (sum (+ a val carry-in))
         (psw (logand (mcs48-psw cpu) #x3F)))
    (declare (type u8 a psw) (type u16 lo sum))
    (when (> lo #x0F) (setq psw (logior psw +psw-ac+)))
    (when (> sum #xFF) (setq psw (logior psw +psw-cy+)))
    (setf (mcs48-a cpu) (logand sum #xFF)
          (mcs48-psw cpu) (logior psw +psw-fixed+)))
  nil)

(defun mcs48-daa (cpu)
  (declare (type mcs48 cpu))
  (let* ((a (mcs48-a cpu))
         (psw (mcs48-psw cpu))
         (cy (if (/= (logand psw +psw-cy+) 0) 1 0))
         (ac (if (/= (logand psw +psw-ac+) 0) 1 0))
         (res a))
    (declare (type u8 a psw cy ac) (type u16 res))
    (when (or (> (logand res #x0F) 9) (= ac 1))
      (setq res (+ res 6))
      (when (> res #xFF) (setq cy 1)))
    (when (or (> (logand (ash res -4) #x0F) 9) (= cy 1))
      (setq res (+ res #x60))
      (when (> res #xFF) (setq cy 1)))
    (setf (mcs48-a cpu) (logand res #xFF)
          (mcs48-psw cpu) (logior (logand psw #x7F) (if (= cy 1) +psw-cy+ 0) +psw-fixed+)))
  nil)

(defun mcs48-jcc (cpu cond-p)
  (declare (type mcs48 cpu) (type u8 cond-p))
  (let ((addr (mcs48-fetch8 cpu)))
    (declare (type u8 addr))
    (when (/= cond-p 0)
      (setf (mcs48-pc cpu) (logior (logand (mcs48-pc cpu) #xF00) addr))))
  nil)

(defun mcs48-jmp-target (cpu op addr)
  (declare (type mcs48 cpu) (type u8 op addr))
  (let ((page (logand (ash op -5) 7))
        (bank (if (= (mcs48-in-irq cpu) 0) (ash (logand (mcs48-dbf cpu) 1) 11) 0)))
    (declare (type u16 page bank))
    (logior bank (ash page 8) addr)))

;;; ---- Interrupt Handling & Reset -----------------------------------------------------------------

(defun mcs48-check-irqs (cpu)
  "check external /INT (003h) and timer overflow (007h); returns 1 if an interrupt was taken"
  (declare (type mcs48 cpu))
  (if (/= (mcs48-in-irq cpu) 0)
      0
      (cond
        ((and (/= (mcs48-irq-en cpu) 0) (/= (mcs48-irq cpu) 0))
         (mcs48-push-pc cpu)
         (setf (mcs48-in-irq cpu) 1
               (mcs48-pc cpu) +vec-irq+)
         (mcs48-tick-timer cpu 2)
         1)
        ((and (/= (mcs48-tirq-en cpu) 0) (/= (mcs48-tirq-pend cpu) 0))
         (mcs48-push-pc cpu)
         (setf (mcs48-tirq-pend cpu) 0
               (mcs48-in-irq cpu) 1
               (mcs48-pc cpu) +vec-timer+)
         (mcs48-tick-timer cpu 2)
         1)
        (t 0))))

(defun mcs48-reset (cpu &optional (ram-mask #x7F))
  "reset MCS-48 MCU to power-on state (RAM-MASK 3Fh=64B 8048/8035, 7Fh=128B 8049/8039)"
  (declare (type mcs48 cpu) (type u8 ram-mask))
  (dotimes (i 256) (setf (aref (mcs48-ram cpu) i) 0))
  (setf (mcs48-a cpu) 0
        (mcs48-psw cpu) +psw-fixed+
        (mcs48-f1 cpu) 0
        (mcs48-pc cpu) +vec-reset+
        (mcs48-npc cpu) +vec-reset+
        (mcs48-dbf cpu) 0
        (mcs48-timer cpu) 0
        (mcs48-tprescale cpu) 0
        (mcs48-tmode cpu) 0
        (mcs48-tf cpu) 0
        (mcs48-tirq-en cpu) 0
        (mcs48-tirq-pend cpu) 0
        (mcs48-irq-en cpu) 0
        (mcs48-irq cpu) 0
        (mcs48-in-irq cpu) 0
        (mcs48-t0 cpu) 0
        (mcs48-t1 cpu) 0
        (mcs48-t1-last cpu) 0
        (mcs48-p1 cpu) #xFF
        (mcs48-p2 cpu) #xFF
        (mcs48-bus cpu) #xFF
        (mcs48-ram-mask cpu) ram-mask
        (mcs48-cycles cpu) 0
        (mcs48-exc cpu) 0
        (mcs48-refused cpu) 0)
  nil)

;;; ---- Instruction Definitions (core:definsn) -----------------------------------------------------

;; Branch, call & bit-test instructions
(definsn mcs48 jmp "page:3 00100"
  (:asm "jmp" (imm page))
  (let ((lo (mcs48-fetch8 cpu)))
    (declare (type u8 lo))
    (setf (mcs48-pc cpu) (mcs48-jmp-target cpu insn lo)))
  2)

(definsn mcs48 call "page:3 10100"
  (:asm "call" (imm page))
  (let ((lo (mcs48-fetch8 cpu)))
    (declare (type u8 lo))
    (mcs48-push-pc cpu)
    (setf (mcs48-pc cpu) (mcs48-jmp-target cpu insn lo)))
  2)

(definsn mcs48 jb "b:3 10010"
  (:asm "jb" (imm b))
  (mcs48-jcc cpu (if (logbitp b (mcs48-a cpu)) 1 0))
  2)

;; Register-indexed ops (bits 2:0 = r)
(definsn mcs48 inc-r "0001 1 r:3"
  (:asm "inc" r)
  (mcs48-reg-write cpu r (logand (+ (mcs48-reg-read cpu r) 1) #xFF))
  1)

(definsn mcs48 xch-r "0010 1 r:3"
  (:asm "xch" r)
  (let ((v (mcs48-reg-read cpu r)))
    (declare (type u8 v))
    (mcs48-reg-write cpu r (mcs48-a cpu))
    (setf (mcs48-a cpu) v))
  1)

(definsn mcs48 orl-r "0100 1 r:3"
  (:asm "orl" r)
  (setf (mcs48-a cpu) (logior (mcs48-a cpu) (mcs48-reg-read cpu r)))
  1)

(definsn mcs48 anl-r "0101 1 r:3"
  (:asm "anl" r)
  (setf (mcs48-a cpu) (logand (mcs48-a cpu) (mcs48-reg-read cpu r)))
  1)

(definsn mcs48 add-r "0110 1 r:3"
  (:asm "add" r)
  (mcs48-add cpu (mcs48-reg-read cpu r) 0)
  1)

(definsn mcs48 addc-r "0111 1 r:3"
  (:asm "addc" r)
  (mcs48-add cpu (mcs48-reg-read cpu r)
             (if (/= (logand (mcs48-psw cpu) +psw-cy+) 0) 1 0))
  1)

(definsn mcs48 mov-r-a "1010 1 r:3"
  (:asm "mov" r)
  (mcs48-reg-write cpu r (mcs48-a cpu))
  1)

(definsn mcs48 mov-r-imm "1011 1 r:3"
  (:asm "movi" r)
  (mcs48-reg-write cpu r (mcs48-fetch8 cpu))
  2)

(definsn mcs48 dec-r "1100 1 r:3"
  (:asm "dec" r)
  (mcs48-reg-write cpu r (logand (- (mcs48-reg-read cpu r) 1) #xFF))
  1)

(definsn mcs48 xrl-r "1101 1 r:3"
  (:asm "xrl" r)
  (setf (mcs48-a cpu) (logxor (mcs48-a cpu) (mcs48-reg-read cpu r)))
  1)

(definsn mcs48 djnz-r "1110 1 r:3"
  (:asm "djnz" r)
  (let ((nv (logand (- (mcs48-reg-read cpu r) 1) #xFF)))
    (declare (type u8 nv))
    (mcs48-reg-write cpu r nv)
    (mcs48-jcc cpu (if (/= nv 0) 1 0)))
  2)

(definsn mcs48 mov-a-r "1111 1 r:3"
  (:asm "mova" r)
  (setf (mcs48-a cpu) (mcs48-reg-read cpu r))
  1)

;; Expander 4-bit port ops P4..P7
(definsn mcs48 movd-a-p "0000 11 p:2"
  (:asm "movd-a" (imm p))
  (setf (mcs48-a cpu) (logand (mcs48-io-read8 (+ 4 p)) #x0F))
  2)

(definsn mcs48 movd-p-a "0011 11 p:2"
  (:asm "movd-p" (imm p))
  (mcs48-io-write8 (+ 4 p) (logand (mcs48-a cpu) #x0F))
  2)

(definsn mcs48 orld-p-a "1000 11 p:2"
  (:asm "orld" (imm p))
  (let* ((port (+ 4 p))
         (nv (logior (logand (mcs48-io-read8 port) #x0F) (logand (mcs48-a cpu) #x0F))))
    (declare (type u8 port nv))
    (mcs48-io-write8 port nv))
  2)

(definsn mcs48 anld-p-a "1001 11 p:2"
  (:asm "anld" (imm p))
  (let* ((port (+ 4 p))
         (nv (logand (mcs48-io-read8 port) (mcs48-a cpu) #x0F)))
    (declare (type u8 port nv))
    (mcs48-io-write8 port nv))
  2)

;; Indirect @Ri ops (bit 0 = i)
(definsn mcs48 inc-ri "0001 000 i:1"
  (:asm "inc-ri" i)
  (let ((ea (mcs48-reg-read cpu i)))
    (declare (type u8 ea))
    (mcs48-ram-write cpu ea (logand (+ (mcs48-ram-read cpu ea) 1) #xFF)))
  1)

(definsn mcs48 xch-ri "0010 000 i:1"
  (:asm "xch-ri" i)
  (let* ((ea (mcs48-reg-read cpu i))
         (v (mcs48-ram-read cpu ea)))
    (declare (type u8 ea v))
    (mcs48-ram-write cpu ea (mcs48-a cpu))
    (setf (mcs48-a cpu) v))
  1)

(definsn mcs48 xchd-ri "0011 000 i:1"
  (:asm "xchd-ri" i)
  (let* ((ea (mcs48-reg-read cpu i))
         (v (mcs48-ram-read cpu ea))
         (a (mcs48-a cpu)))
    (declare (type u8 ea v a))
    (mcs48-ram-write cpu ea (logior (logand v #xF0) (logand a #x0F)))
    (setf (mcs48-a cpu) (logior (logand a #xF0) (logand v #x0F))))
  1)

(definsn mcs48 orl-ri "0100 000 i:1"
  (:asm "orl-ri" i)
  (setf (mcs48-a cpu) (logior (mcs48-a cpu) (mcs48-ram-read cpu (mcs48-reg-read cpu i))))
  1)

(definsn mcs48 anl-ri "0101 000 i:1"
  (:asm "anl-ri" i)
  (setf (mcs48-a cpu) (logand (mcs48-a cpu) (mcs48-ram-read cpu (mcs48-reg-read cpu i))))
  1)

(definsn mcs48 add-ri "0110 000 i:1"
  (:asm "add-ri" i)
  (mcs48-add cpu (mcs48-ram-read cpu (mcs48-reg-read cpu i)) 0)
  1)

(definsn mcs48 addc-ri "0111 000 i:1"
  (:asm "addc-ri" i)
  (mcs48-add cpu (mcs48-ram-read cpu (mcs48-reg-read cpu i))
             (if (/= (logand (mcs48-psw cpu) +psw-cy+) 0) 1 0))
  1)

(definsn mcs48 movx-a-ri "1000 000 i:1"
  (:asm "movx-a" i)
  (setf (mcs48-a cpu) (mcs48-xram-read8 (mcs48-reg-read cpu i)))
  2)

(definsn mcs48 movx-ri-a "1001 000 i:1"
  (:asm "movx-ri" i)
  (mcs48-xram-write8 (mcs48-reg-read cpu i) (mcs48-a cpu))
  2)

(definsn mcs48 mov-ri-a "1010 000 i:1"
  (:asm "mov-ri-a" i)
  (mcs48-ram-write cpu (mcs48-reg-read cpu i) (mcs48-a cpu))
  1)

(definsn mcs48 mov-ri-imm "1011 000 i:1"
  (:asm "mov-ri-imm" i)
  (mcs48-ram-write cpu (mcs48-reg-read cpu i) (mcs48-fetch8 cpu))
  2)

(definsn mcs48 xrl-ri "1101 000 i:1"
  (:asm "xrl-ri" i)
  (setf (mcs48-a cpu) (logxor (mcs48-a cpu) (mcs48-ram-read cpu (mcs48-reg-read cpu i))))
  1)

(definsn mcs48 mov-a-ri "1111 000 i:1"
  (:asm "mov-a-ri" i)
  (setf (mcs48-a cpu) (mcs48-ram-read cpu (mcs48-reg-read cpu i)))
  1)

;; Fixed 8-bit opcodes
(definsn mcs48 nop "0000 0000" (:asm "nop") 1)

(definsn mcs48 outl-bus-a "0000 0010"
  (:asm "outl-bus-a")
  (setf (mcs48-bus cpu) (mcs48-a cpu))
  (mcs48-io-write8 0 (mcs48-a cpu))
  2)

(definsn mcs48 add-imm "0000 0011"
  (:asm "add-imm")
  (mcs48-add cpu (mcs48-fetch8 cpu) 0)
  2)

(definsn mcs48 en-i "0000 0101"
  (:asm "en-i")
  (setf (mcs48-irq-en cpu) 1)
  1)

(definsn mcs48 dec-a "0000 0111"
  (:asm "dec-a")
  (setf (mcs48-a cpu) (logand (- (mcs48-a cpu) 1) #xFF))
  1)

(definsn mcs48 ins-a-bus "0000 1000"
  (:asm "ins-a-bus")
  (setf (mcs48-a cpu) (mcs48-io-read8 0))
  2)

(definsn mcs48 in-a-p1 "0000 1001"
  (:asm "in-a-p1")
  (setf (mcs48-a cpu) (logand (mcs48-p1 cpu) (mcs48-io-read8 1)))
  2)

(definsn mcs48 in-a-p2 "0000 1010"
  (:asm "in-a-p2")
  (setf (mcs48-a cpu) (logand (mcs48-p2 cpu) (mcs48-io-read8 2)))
  2)

(definsn mcs48 addc-imm "0001 0011"
  (:asm "addc-imm")
  (mcs48-add cpu (mcs48-fetch8 cpu)
             (if (/= (logand (mcs48-psw cpu) +psw-cy+) 0) 1 0))
  2)

(definsn mcs48 dis-i "0001 0101"
  (:asm "dis-i")
  (setf (mcs48-irq-en cpu) 0)
  1)

(definsn mcs48 jtf "0001 0110"
  (:asm "jtf")
  (let ((f (mcs48-tf cpu)))
    (declare (type u8 f))
    (setf (mcs48-tf cpu) 0)
    (mcs48-jcc cpu f))
  2)

(definsn mcs48 inc-a "0001 0111"
  (:asm "inc-a")
  (setf (mcs48-a cpu) (logand (+ (mcs48-a cpu) 1) #xFF))
  1)

(definsn mcs48 mov-a-imm "0010 0011"
  (:asm "mov-a-imm")
  (setf (mcs48-a cpu) (mcs48-fetch8 cpu))
  2)

(definsn mcs48 en-tcnti "0010 0101"
  (:asm "en-tcnti")
  (setf (mcs48-tirq-en cpu) 1)
  1)

(definsn mcs48 jnt0 "0010 0110"
  (:asm "jnt0")
  (mcs48-jcc cpu (if (= (mcs48-t0 cpu) 0) 1 0))
  2)

(definsn mcs48 clr-a "0010 0111"
  (:asm "clr-a")
  (setf (mcs48-a cpu) 0)
  1)

(definsn mcs48 dis-tcnti "0011 0101"
  (:asm "dis-tcnti")
  (setf (mcs48-tirq-en cpu) 0 (mcs48-tirq-pend cpu) 0)
  1)

(definsn mcs48 jt0 "0011 0110"
  (:asm "jt0")
  (mcs48-jcc cpu (if (/= (mcs48-t0 cpu) 0) 1 0))
  2)

(definsn mcs48 cpl-a "0011 0111"
  (:asm "cpl-a")
  (setf (mcs48-a cpu) (logxor (mcs48-a cpu) #xFF))
  1)

(definsn mcs48 outl-p1-a "0011 1001"
  (:asm "outl-p1-a")
  (setf (mcs48-p1 cpu) (mcs48-a cpu))
  (mcs48-io-write8 1 (mcs48-a cpu))
  2)

(definsn mcs48 outl-p2-a "0011 1010"
  (:asm "outl-p2-a")
  (setf (mcs48-p2 cpu) (mcs48-a cpu))
  (mcs48-io-write8 2 (mcs48-a cpu))
  2)

(definsn mcs48 mov-a-t "0100 0010"
  (:asm "mov-a-t")
  (setf (mcs48-a cpu) (mcs48-timer cpu))
  1)

(definsn mcs48 orl-imm "0100 0011"
  (:asm "orl-imm")
  (setf (mcs48-a cpu) (logior (mcs48-a cpu) (mcs48-fetch8 cpu)))
  2)

(definsn mcs48 strt-cnt "0100 0101"
  (:asm "strt-cnt")
  (setf (mcs48-tmode cpu) 2)
  1)

(definsn mcs48 jnt1 "0100 0110"
  (:asm "jnt1")
  (mcs48-jcc cpu (if (= (mcs48-t1 cpu) 0) 1 0))
  2)

(definsn mcs48 swap-a "0100 0111"
  (:asm "swap-a")
  (let ((a (mcs48-a cpu)))
    (declare (type u8 a))
    (setf (mcs48-a cpu) (logior (logand (ash a 4) #xF0) (ash a -4))))
  1)

(definsn mcs48 anl-imm "0101 0011"
  (:asm "anl-imm")
  (setf (mcs48-a cpu) (logand (mcs48-a cpu) (mcs48-fetch8 cpu)))
  2)

(definsn mcs48 strt-t "0101 0101"
  (:asm "strt-t")
  (setf (mcs48-tmode cpu) 1)
  1)

(definsn mcs48 jt1 "0101 0110"
  (:asm "jt1")
  (mcs48-jcc cpu (if (/= (mcs48-t1 cpu) 0) 1 0))
  2)

(definsn mcs48 da-a "0101 0111"
  (:asm "da-a")
  (mcs48-daa cpu)
  1)

(definsn mcs48 mov-t-a "0110 0010"
  (:asm "mov-t-a")
  (setf (mcs48-timer cpu) (mcs48-a cpu))
  1)

(definsn mcs48 stop-tcnt "0110 0101"
  (:asm "stop-tcnt")
  (setf (mcs48-tmode cpu) 0)
  1)

(definsn mcs48 rrc-a "0110 0111"
  (:asm "rrc-a")
  (let* ((a (mcs48-a cpu))
         (cy (if (/= (logand (mcs48-psw cpu) +psw-cy+) 0) #x80 0))
         (nc (if (/= (logand a 1) 0) +psw-cy+ 0)))
    (declare (type u8 a cy nc))
    (setf (mcs48-a cpu) (logior (ash a -1) cy)
          (mcs48-psw cpu) (logior (logand (mcs48-psw cpu) #x7F) nc +psw-fixed+)))
  1)

(definsn mcs48 ent0-clk "0111 0101" (:asm "ent0-clk") 1)

(definsn mcs48 jf1 "0111 0110"
  (:asm "jf1")
  (mcs48-jcc cpu (mcs48-f1 cpu))
  2)

(definsn mcs48 rr-a "0111 0111"
  (:asm "rr-a")
  (let ((a (mcs48-a cpu)))
    (declare (type u8 a))
    (setf (mcs48-a cpu) (logior (ash a -1) (if (/= (logand a 1) 0) #x80 0))))
  1)

(definsn mcs48 ret "1000 0011"
  (:asm "ret")
  (mcs48-pop-pc cpu 0)
  2)

(definsn mcs48 clr-f0 "1000 0101"
  (:asm "clr-f0")
  (setf (mcs48-psw cpu) (logand (mcs48-psw cpu) (logxor #xFF +psw-f0+)))
  1)

(definsn mcs48 jni "1000 0110"
  (:asm "jni")
  (mcs48-jcc cpu (if (/= (mcs48-irq cpu) 0) 1 0))
  2)

(definsn mcs48 orl-bus-imm "1000 1000"
  (:asm "orl-bus-imm")
  (let ((nv (logior (mcs48-bus cpu) (mcs48-fetch8 cpu))))
    (declare (type u8 nv))
    (setf (mcs48-bus cpu) nv)
    (mcs48-io-write8 0 nv))
  2)

(definsn mcs48 orl-p1-imm "1000 1001"
  (:asm "orl-p1-imm")
  (let ((nv (logior (mcs48-p1 cpu) (mcs48-fetch8 cpu))))
    (declare (type u8 nv))
    (setf (mcs48-p1 cpu) nv)
    (mcs48-io-write8 1 nv))
  2)

(definsn mcs48 orl-p2-imm "1000 1010"
  (:asm "orl-p2-imm")
  (let ((nv (logior (mcs48-p2 cpu) (mcs48-fetch8 cpu))))
    (declare (type u8 nv))
    (setf (mcs48-p2 cpu) nv)
    (mcs48-io-write8 2 nv))
  2)

(definsn mcs48 retr "1001 0011"
  (:asm "retr")
  (mcs48-pop-pc cpu 1)
  2)

(definsn mcs48 cpl-f0 "1001 0101"
  (:asm "cpl-f0")
  (setf (mcs48-psw cpu) (logxor (mcs48-psw cpu) +psw-f0+))
  1)

(definsn mcs48 jnz "1001 0110"
  (:asm "jnz")
  (mcs48-jcc cpu (if (/= (mcs48-a cpu) 0) 1 0))
  2)

(definsn mcs48 clr-c "1001 0111"
  (:asm "clr-c")
  (setf (mcs48-psw cpu) (logand (mcs48-psw cpu) #x7F))
  1)

(definsn mcs48 anl-bus-imm "1001 1000"
  (:asm "anl-bus-imm")
  (let ((nv (logand (mcs48-bus cpu) (mcs48-fetch8 cpu))))
    (declare (type u8 nv))
    (setf (mcs48-bus cpu) nv)
    (mcs48-io-write8 0 nv))
  2)

(definsn mcs48 anl-p1-imm "1001 1001"
  (:asm "anl-p1-imm")
  (let ((nv (logand (mcs48-p1 cpu) (mcs48-fetch8 cpu))))
    (declare (type u8 nv))
    (setf (mcs48-p1 cpu) nv)
    (mcs48-io-write8 1 nv))
  2)

(definsn mcs48 anl-p2-imm "1001 1010"
  (:asm "anl-p2-imm")
  (let ((nv (logand (mcs48-p2 cpu) (mcs48-fetch8 cpu))))
    (declare (type u8 nv))
    (setf (mcs48-p2 cpu) nv)
    (mcs48-io-write8 2 nv))
  2)

(definsn mcs48 movp-a "1010 0011"
  (:asm "movp-a")
  (setf (mcs48-a cpu) (mcs48-rom-read8 (logior (logand (mcs48-pc cpu) #xF00) (mcs48-a cpu))))
  2)

(definsn mcs48 clr-f1 "1010 0101"
  (:asm "clr-f1")
  (setf (mcs48-f1 cpu) 0)
  1)

(definsn mcs48 cpl-c "1010 0111"
  (:asm "cpl-c")
  (setf (mcs48-psw cpu) (logxor (mcs48-psw cpu) +psw-cy+))
  1)

(definsn mcs48 jmpp-a "1011 0011"
  (:asm "jmpp-a")
  (let* ((base (logand (mcs48-pc cpu) #xF00))
         (lo (mcs48-rom-read8 (logior base (mcs48-a cpu)))))
    (declare (type u16 base) (type u8 lo))
    (setf (mcs48-pc cpu) (logior base lo)))
  2)

(definsn mcs48 cpl-f1 "1011 0101"
  (:asm "cpl-f1")
  (setf (mcs48-f1 cpu) (logxor (mcs48-f1 cpu) 1))
  1)

(definsn mcs48 jf0 "1011 0110"
  (:asm "jf0")
  (mcs48-jcc cpu (if (/= (logand (mcs48-psw cpu) +psw-f0+) 0) 1 0))
  2)

(definsn mcs48 sel-rb0 "1100 0101"
  (:asm "sel-rb0")
  (setf (mcs48-psw cpu) (logand (mcs48-psw cpu) (logxor #xFF +psw-bs+)))
  1)

(definsn mcs48 jz "1100 0110"
  (:asm "jz")
  (mcs48-jcc cpu (if (= (mcs48-a cpu) 0) 1 0))
  2)

(definsn mcs48 mov-a-psw "1100 0111"
  (:asm "mov-a-psw")
  (setf (mcs48-a cpu) (logior (mcs48-psw cpu) +psw-fixed+))
  1)

(definsn mcs48 xrl-imm "1101 0011"
  (:asm "xrl-imm")
  (setf (mcs48-a cpu) (logxor (mcs48-a cpu) (mcs48-fetch8 cpu)))
  2)

(definsn mcs48 sel-rb1 "1101 0101"
  (:asm "sel-rb1")
  (setf (mcs48-psw cpu) (logior (mcs48-psw cpu) +psw-bs+))
  1)

(definsn mcs48 mov-psw-a "1101 0111"
  (:asm "mov-psw-a")
  (setf (mcs48-psw cpu) (logior (mcs48-a cpu) +psw-fixed+))
  1)

(definsn mcs48 movp3-a "1110 0011"
  (:asm "movp3-a")
  (setf (mcs48-a cpu) (mcs48-rom-read8 (logior #x300 (mcs48-a cpu))))
  2)

(definsn mcs48 sel-mb0 "1110 0101"
  (:asm "sel-mb0")
  (setf (mcs48-dbf cpu) 0)
  1)

(definsn mcs48 jnc "1110 0110"
  (:asm "jnc")
  (mcs48-jcc cpu (if (= (logand (mcs48-psw cpu) +psw-cy+) 0) 1 0))
  2)

(definsn mcs48 rl-a "1110 0111"
  (:asm "rl-a")
  (let ((a (mcs48-a cpu)))
    (declare (type u8 a))
    (setf (mcs48-a cpu) (logior (logand (ash a 1) #xFE) (if (/= (logand a #x80) 0) 1 0))))
  1)

(definsn mcs48 sel-mb1 "1111 0101"
  (:asm "sel-mb1")
  (setf (mcs48-dbf cpu) 1)
  1)

(definsn mcs48 jc "1111 0110"
  (:asm "jc")
  (mcs48-jcc cpu (if (/= (logand (mcs48-psw cpu) +psw-cy+) 0) 1 0))
  2)

(definsn mcs48 rlc-a "1111 0111"
  (:asm "rlc-a")
  (let* ((a (mcs48-a cpu))
         (cy (if (/= (logand (mcs48-psw cpu) +psw-cy+) 0) 1 0))
         (nc (if (/= (logand a #x80) 0) +psw-cy+ 0)))
    (declare (type u8 a cy nc))
    (setf (mcs48-a cpu) (logior (logand (ash a 1) #xFE) cy)
          (mcs48-psw cpu) (logior (logand (mcs48-psw cpu) #x7F) nc +psw-fixed+)))
  1)

(defun mcs48-illegal (cpu insn)
  (declare (type mcs48 cpu) (type (unsigned-byte 8) insn))
  (setf (mcs48-exc cpu) +exc-refused+
        (mcs48-refused cpu) insn)
  1)

(define-decoder mcs48-decode mcs48)
(define-executor mcs48-execute mcs48 :illegal mcs48-illegal)

;;; ---- Single Instruction Execution ---------------------------------------------------------------

(defun mcs48-step (cpu)
  "execute one MCS-48 instruction or pending interrupt"
  (declare (type mcs48 cpu))
  (when (= (mcs48-check-irqs cpu) 1)
    (setf (mcs48-npc cpu) (mcs48-pc cpu))
    (return-from mcs48-step nil))
  (let* ((op (mcs48-fetch8 cpu))
         (cyc (mcs48-execute cpu op)))
    (declare (type u8 op) (type u32 cyc))
    (mcs48-tick-timer cpu cyc)
    (setf (mcs48-npc cpu) (mcs48-pc cpu)))
  nil)

(defun mcs48-run (cpu n)
  "execute up to N MCS-48 instructions, stopping on refusal"
  (declare (type mcs48 cpu) (type u32 n))
  (dotimes (i n)
    (when (/= (mcs48-exc cpu) 0) (return))
    (mcs48-step cpu))
  nil)
