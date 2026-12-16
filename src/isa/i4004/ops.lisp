;;;; src/isa/i4004/ops.lisp - Intel 4004 (MCS-4) 46-instruction set definitions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.i4004)

;;; ---- No Operation & Flow Control ----

(definsn i4004 nop "0000 0000"
  (:asm "nop")
  (:doc "No operation.")
  nil)

(definsn i4004 jcn "0001 c4:4"
  (:asm "jcn" (imm c4))
  (:doc "Jump within page if condition C4 holds (bit3=inv, bit2=A==0, bit1=CY==1, bit0=TEST==0).")
  (let ((a8 (i4004-next-u8 cpu)))
    (when (i4004-jcn-p cpu c4)
      (setf (i4004-npc cpu)
            (logior (logand (i4004-npc cpu) #xF00) a8)))))

(definsn i4004 fim "0010 rp:3 0"
  (:asm "fim" (imm rp))
  (:doc "Fetch 8-bit immediate ROM byte into register pair RP (R[2*rp], R[2*rp+1]).")
  (let* ((d8 (i4004-next-u8 cpu))
         (r0 (ash rp 1)))
    (set-reg gpr r0 (ash d8 -4))
    (set-reg gpr (+ r0 1) (logand d8 #xF))))

(definsn i4004 src "0010 rp:3 1"
  (:asm "src" (imm rp))
  (:doc "Send register control: latch R[2*rp]:R[2*rp+1] into SRC address register.")
  (let ((r0 (ash rp 1)))
    (setf (i4004-src cpu)
          (logior (ash (logand (reg gpr r0) #xF) 4)
                  (logand (reg gpr (+ r0 1)) #xF)))))

(definsn i4004 fin "0011 rp:3 0"
  (:asm "fin" (imm rp))
  (:doc "Fetch indirect from current ROM page at {R0,R1} into register pair RP.")
  (let* ((idx (logior (ash (logand (reg gpr 0) #xF) 4)
                      (logand (reg gpr 1) #xF)))
         (addr (logior (logand (i4004-npc cpu) #xF00) idx))
         (d8 (mem 8 addr))
         (r0 (ash rp 1)))
    (setf (i4004-cycles cpu) (+ (i4004-cycles cpu) 1))
    (set-reg gpr r0 (ash d8 -4))
    (set-reg gpr (+ r0 1) (logand d8 #xF))))

(definsn i4004 jin "0011 rp:3 1"
  (:asm "jin" (imm rp))
  (:doc "Jump indirect within current ROM page to {R[2*rp], R[2*rp+1]}.")
  (let ((r0 (ash rp 1)))
    (setf (i4004-npc cpu)
          (logior (logand (i4004-npc cpu) #xF00)
                  (ash (logand (reg gpr r0) #xF) 4)
                  (logand (reg gpr (+ r0 1)) #xF)))))

(definsn i4004 jun "0100 a4:4"
  (:asm "jun" (imm a4))
  (:doc "Jump unconditional to 12-bit address {(a4<<8)|next_u8}.")
  (let ((a8 (i4004-next-u8 cpu)))
    (setf (i4004-npc cpu) (logior (ash a4 8) a8))))

(definsn i4004 jms "0101 a4:4"
  (:asm "jms" (imm a4))
  (:doc "Push return PC to 3-level stack and jump to 12-bit subroutine address.")
  (let ((a8 (i4004-next-u8 cpu)))
    (i4004-push-pc cpu (i4004-npc cpu))
    (setf (i4004-npc cpu) (logior (ash a4 8) a8))))

(definsn i4004 inc "0110 r:4"
  (:asm "inc" r)
  (:doc "Increment index register R[r] modulo 16; carry unaffected.")
  (set-reg gpr r (logand (+ (reg gpr r) 1) #xF)))

(definsn i4004 isz "0111 r:4"
  (:asm "isz" r)
  (:doc "Increment R[r]; if result is non-zero, jump to page-local a8.")
  (let ((a8 (i4004-next-u8 cpu))
        (v (logand (+ (reg gpr r) 1) #xF)))
    (set-reg gpr r v)
    (when (/= v 0)
      (setf (i4004-npc cpu) (logior (logand (i4004-npc cpu) #xF00) a8)))))

;;; ---- Index Register <-> Accumulator & Immediate ----

(definsn i4004 add "1000 r:4"
  (:asm "add" r)
  (:doc "Add R[r] and CY to A; update CY with carry-out.")
  (let ((sum (+ (logand (reg a) #xF) (logand (reg gpr r) #xF) (reg-field cy c))))
    (set-reg a (logand sum #xF))
    (set-reg-field cy c (ash sum -4))))

(definsn i4004 sub "1001 r:4"
  (:asm "sub" r)
  (:doc "Subtract R[r] from A with borrow (A + ~R[r] + ~CY); CY=1 if no borrow.")
  (let ((sum (+ (logand (reg a) #xF)
                (logxor (logand (reg gpr r) #xF) #xF)
                (logxor (reg-field cy c) 1))))
    (set-reg a (logand sum #xF))
    (set-reg-field cy c (ash sum -4))))

(definsn i4004 ld "1010 r:4"
  (:asm "ld" r)
  (:doc "Load accumulator A from index register R[r].")
  (set-reg a (logand (reg gpr r) #xF)))

(definsn i4004 xch "1011 r:4"
  (:asm "xch" r)
  (:doc "Exchange accumulator A and index register R[r].")
  (let ((tmp (logand (reg a) #xF)))
    (set-reg a (logand (reg gpr r) #xF))
    (set-reg gpr r tmp)))

(definsn i4004 bbl "1100 d4:4"
  (:asm "bbl" (imm d4))
  (:doc "Branch back to popped stack address and load A with 4-bit immediate d4.")
  (set-reg a d4)
  (setf (i4004-npc cpu) (i4004-pop-pc cpu)))

(definsn i4004 ldm "1101 d4:4"
  (:asm "ldm" (imm d4))
  (:doc "Load 4-bit immediate d4 into accumulator A.")
  (set-reg a (wrap 4 d4)))

;;; ---- I/O and RAM Instructions (1110 xxxx, 16 instructions) ----

(definsn i4004 wrm "1110 0000"
  (:asm "wrm")
  (:doc "Write A to currently addressed 4002 DATA RAM main character.")
  (setf (aref (i4004-ram-main cpu) (i4004-ram-main-idx cpu))
        (logand (reg a) #xF)))

(definsn i4004 wmp "1110 0001"
  (:asm "wmp")
  (:doc "Write A to 4002 DATA RAM output port.")
  (setf (aref (i4004-ram-out cpu) (i4004-ram-out-idx cpu))
        (logand (reg a) #xF)))

(definsn i4004 wrr "1110 0010"
  (:asm "wrr")
  (:doc "Write A to 4001 ROM I/O port selected by SRC[7:4].")
  (setf (aref (i4004-rom-port cpu) (logand (ash (i4004-src cpu) -4) #xF))
        (logand (reg a) #xF)))

(definsn i4004 wpm "1110 0011"
  (:asm "wpm")
  (:doc "Write program memory nibble pair: latch high nibble first, commit byte on second WPM.")
  (let ((nib (logand (reg a) #xF)))
    (if (= (i4004-wpm-latch cpu) 0)
        (setf (i4004-wpm-hi cpu) nib
              (i4004-wpm-latch cpu) 1)
        (let ((addr (logior (ash (logand (i4004-bank cpu) #xF) 8)
                            (logand (i4004-src cpu) #xFF)))
              (byte (logior (ash (i4004-wpm-hi cpu) 4) nib)))
          (set-mem 8 addr byte)
          (setf (i4004-wpm-latch cpu) 0)))))

(definsn i4004 wr0 "1110 0100"
  (:asm "wr0")
  (:doc "Write A to 4002 DATA RAM status character 0.")
  (setf (aref (i4004-ram-stat cpu) (i4004-ram-stat-idx cpu 0))
        (logand (reg a) #xF)))

(definsn i4004 wr1 "1110 0101"
  (:asm "wr1")
  (:doc "Write A to 4002 DATA RAM status character 1.")
  (setf (aref (i4004-ram-stat cpu) (i4004-ram-stat-idx cpu 1))
        (logand (reg a) #xF)))

(definsn i4004 wr2 "1110 0110"
  (:asm "wr2")
  (:doc "Write A to 4002 DATA RAM status character 2.")
  (setf (aref (i4004-ram-stat cpu) (i4004-ram-stat-idx cpu 2))
        (logand (reg a) #xF)))

(definsn i4004 wr3 "1110 0111"
  (:asm "wr3")
  (:doc "Write A to 4002 DATA RAM status character 3.")
  (setf (aref (i4004-ram-stat cpu) (i4004-ram-stat-idx cpu 3))
        (logand (reg a) #xF)))

(definsn i4004 sbm "1110 1000"
  (:asm "sbm")
  (:doc "Subtract DATA RAM main character from A with borrow; CY=1 if no borrow.")
  (let* ((m (logand (aref (i4004-ram-main cpu) (i4004-ram-main-idx cpu)) #xF))
         (sum (+ (logand (reg a) #xF)
                 (logxor m #xF)
                 (logxor (reg-field cy c) 1))))
    (set-reg a (logand sum #xF))
    (set-reg-field cy c (ash sum -4))))

(definsn i4004 rdm "1110 1001"
  (:asm "rdm")
  (:doc "Read 4002 DATA RAM main character into A.")
  (set-reg a (logand (aref (i4004-ram-main cpu) (i4004-ram-main-idx cpu)) #xF)))

(definsn i4004 rdr "1110 1010"
  (:asm "rdr")
  (:doc "Read 4001 ROM I/O port selected by SRC[7:4] into A.")
  (set-reg a (logand (aref (i4004-rom-port cpu) (logand (ash (i4004-src cpu) -4) #xF)) #xF)))

(definsn i4004 adm "1110 1011"
  (:asm "adm")
  (:doc "Add 4002 DATA RAM main character and CY to A; update CY.")
  (let* ((m (logand (aref (i4004-ram-main cpu) (i4004-ram-main-idx cpu)) #xF))
         (sum (+ (logand (reg a) #xF) m (reg-field cy c))))
    (set-reg a (logand sum #xF))
    (set-reg-field cy c (ash sum -4))))

(definsn i4004 rd0 "1110 1100"
  (:asm "rd0")
  (:doc "Read 4002 DATA RAM status character 0 into A.")
  (set-reg a (logand (aref (i4004-ram-stat cpu) (i4004-ram-stat-idx cpu 0)) #xF)))

(definsn i4004 rd1 "1110 1101"
  (:asm "rd1")
  (:doc "Read 4002 DATA RAM status character 1 into A.")
  (set-reg a (logand (aref (i4004-ram-stat cpu) (i4004-ram-stat-idx cpu 1)) #xF)))

(definsn i4004 rd2 "1110 1110"
  (:asm "rd2")
  (:doc "Read 4002 DATA RAM status character 2 into A.")
  (set-reg a (logand (aref (i4004-ram-stat cpu) (i4004-ram-stat-idx cpu 2)) #xF)))

(definsn i4004 rd3 "1110 1111"
  (:asm "rd3")
  (:doc "Read 4002 DATA RAM status character 3 into A.")
  (set-reg a (logand (aref (i4004-ram-stat cpu) (i4004-ram-stat-idx cpu 3)) #xF)))

;;; ---- Accumulator Group Instructions (1111 xxxx, 14 instructions) ----

(definsn i4004 clb "1111 0000"
  (:asm "clb")
  (:doc "Clear both accumulator A and carry bit CY.")
  (set-reg a 0)
  (set-reg-field cy c 0))

(definsn i4004 clc "1111 0001"
  (:asm "clc")
  (:doc "Clear carry bit CY.")
  (set-reg-field cy c 0))

(definsn i4004 iac "1111 0010"
  (:asm "iac")
  (:doc "Increment A; set CY on 4-bit wrap.")
  (let ((sum (+ (reg a) 1)))
    (set-reg a (wrap 4 sum))
    (set-reg-field cy c (ash sum -4))))

(definsn i4004 cmc "1111 0011"
  (:asm "cmc")
  (:doc "Complement carry bit CY.")
  (set-reg-field cy c (logxor (reg-field cy c) 1)))

(definsn i4004 cma "1111 0100"
  (:asm "cma")
  (:doc "Complement every bit of accumulator A.")
  (set-reg a (wrap 4 (logxor (reg a) #xF))))

(definsn i4004 ral "1111 0101"
  (:asm "ral")
  (:doc "Rotate A left 1 bit through carry CY.")
  (let ((av (logand (reg a) #xF))
        (c0 (reg-field cy c)))
    (set-reg a (logior (logand (ash av 1) #xE) c0))
    (set-reg-field cy c (logand (ash av -3) 1))))

(definsn i4004 rar "1111 0110"
  (:asm "rar")
  (:doc "Rotate A right 1 bit through carry CY.")
  (let ((av (logand (reg a) #xF))
        (c0 (reg-field cy c)))
    (set-reg a (logior (ash c0 3) (ash av -1)))
    (set-reg-field cy c (logand av 1))))

(definsn i4004 tcc "1111 0111"
  (:asm "tcc")
  (:doc "Transmit carry CY to A bit 0 and clear CY.")
  (set-reg a (reg-field cy c))
  (set-reg-field cy c 0))

(definsn i4004 dac "1111 1000"
  (:asm "dac")
  (:doc "Decrement A; CY=1 if no borrow, CY=0 if A was 0.")
  (let ((sum (+ (reg a) #xF)))
    (set-reg a (wrap 4 sum))
    (set-reg-field cy c (ash sum -4))))

(definsn i4004 tcs "1111 1001"
  (:asm "tcs")
  (:doc "Transfer carry subtract: A <- (CY ? 10 : 9), clear CY.")
  (let ((c0 (reg-field cy c)))
    (set-reg a (if (/= c0 0) 10 9))
    (set-reg-field cy c 0)))

(definsn i4004 stc "1111 1010"
  (:asm "stc")
  (:doc "Set carry bit CY to 1.")
  (set-reg-field cy c 1))

(definsn i4004 daa "1111 1011"
  (:asm "daa")
  (:doc "Decimal adjust A: if A>9 or CY=1 add 6; sets CY on carry-out, never clears CY.")
  (let ((av (logand (reg a) #xF))
        (c0 (reg-field cy c)))
    (when (or (> av 9) (/= c0 0))
      (let ((sum (+ av 6)))
        (set-reg a (logand sum #xF))
        (when (/= (ash sum -4) 0)
          (set-reg-field cy c 1))))))

(definsn i4004 kbp "1111 1100"
  (:asm "kbp")
  (:doc "Keyboard process: map 1-of-4 bit in A to 1..4; 0->0; multiple->15.")
  (set-reg a (i4004-kbp (reg a))))

(definsn i4004 dcl "1111 1101"
  (:asm "dcl")
  (:doc "Designate command line: select DATA RAM bank from A[2:0].")
  (setf (i4004-bank cpu) (logand (reg a) 7)))
