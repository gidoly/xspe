;;;; flow.lisp - TI PRU branches, jumps, calls, hardware LOOP, HALT, and SLP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

;;; ---- Format 2 (#b001): JMP, JAL, LOOP, HALT, SLP ----

(defpru jmp "001 0000 0 rs2sel:3 rs2:5 ----------------"
  (:asm "jmp" rs2 rs2sel)
  (:doc "Jump indirect to IMEM word address in rs2.rs2sel")
  (branch-to (wrap 32 (ash (pru-read-slice cpu rs2 rs2sel) 2))))

(defpru jmpi "001 0000 1 imm16:16 --------"
  (:asm "jmpi" imm16)
  (:doc "Jump direct to 16-bit IMEM word address imm16")
  (branch-to (wrap 32 (ash imm16 2))))

(defpru jal "001 0001 0 rs2sel:3 rs2:5 -------- rdsel:3 rd:5"
  (:asm "jal" rd rdsel rs2 rs2sel)
  (:doc "Jump and link indirect: rd = (pc + 4) >> 2; pc = rs2 << 2")
  (let ((target (wrap 32 (ash (pru-read-slice cpu rs2 rs2sel) 2))))
    (pru-write-slice cpu rd rdsel (ash (pru-npc cpu) -2))
    (branch-to target)))

(defpru jali "001 0001 1 imm16:16 rdsel:3 rd:5"
  (:asm "jali" rd rdsel imm16)
  (:doc "Jump and link direct: rd = (pc + 4) >> 2; pc = imm16 << 2")
  (pru-write-slice cpu rd rdsel (ash (pru-npc cpu) -2))
  (branch-to (wrap 32 (ash imm16 2))))

(defpru halt "001 0101 -------------------------"
  (:asm "halt")
  (:doc "Halt PRU processor")
  (setf (pru-stop cpu) 1)
  (raise :halt))

(defpru slp "001 1111 - wake:1 -----------------------"
  (:asm "slp" wake)
  (:doc "Sleep until wake event; when wake=0 halts execution with :slp")
  (when (= wake 0)
    (setf (pru-stop cpu) 1)
    (raise :slp)))

(defpru loop_r "001 1000 0 rs2sel:3 rs2:5 il:1 ------- jmpoffs:8"
  (:asm "loop_r" il jmpoffs rs2 rs2sel)
  (:doc "Hardware loop with register iteration count; if 0 jumps past loop")
  (let ((cnt (logand (pru-read-slice cpu rs2 rs2sel) #xFFFF))
        (end-addr (pc-rel (ash jmpoffs 2))))
    (if (= cnt 0)
        (branch-to end-addr)
        (setf (pru-loop-top cpu) (pru-npc cpu)
              (pru-loop-end cpu) end-addr
              (pru-loop-cnt cpu) cnt
              (pru-loop-active cpu) (+ 1 (logand il 0))))))

(defpru loop_i "001 1000 1 imm8:8 il:1 ------- jmpoffs:8"
  (:asm "loop_i" il jmpoffs imm8)
  (:doc "Hardware loop with immediate iteration count imm8+1")
  (let ((cnt (+ imm8 1))
        (end-addr (pc-rel (ash jmpoffs 2))))
    (setf (pru-loop-top cpu) (pru-npc cpu)
          (pru-loop-end cpu) end-addr
          (pru-loop-cnt cpu) cnt
          (pru-loop-active cpu) (+ 1 (logand il 0)))))

;;; ---- Format 4 (#b01): Quick Branches QBA, QBEQ, QBNE, QBGT, QBGE, QBLT, QBLE ----
;;; Note: PRU evaluates OP2 <cond> RS1 (e.g. QBGT label, r1, r2 jumps if r2 > r1).

(defpru qb_r "01 gt:1 eq:1 lt:1 broff98:2 0 rs2sel:3 rs2:5 rs1sel:3 rs1:5 broff70:8"
  (:asm "qb_r" gt eq lt rs1 rs1sel rs2 rs2sel broff98 broff70)
  (:doc "Quick branch register compare: jump pc + sext10(broff)*4 if op2 <gt/eq/lt> rs1")
  (let* ((op2 (pru-read-slice cpu rs2 rs2sel))
         (r1 (pru-read-slice cpu rs1 rs1sel))
         (take (or (and (/= gt 0) (> op2 r1))
                   (and (/= eq 0) (= op2 r1))
                   (and (/= lt 0) (< op2 r1)))))
    (when take
      (branch-to (pc-rel (ash (sext 10 (logior (ash broff98 8) broff70)) 2))))))

(defpru qb_i "01 gt:1 eq:1 lt:1 broff98:2 1 imm8:8 rs1sel:3 rs1:5 broff70:8"
  (:asm "qb_i" gt eq lt rs1 rs1sel imm8 broff98 broff70)
  (:doc "Quick branch immediate compare: jump pc + sext10(broff)*4 if imm8 <gt/eq/lt> rs1")
  (let* ((op2 imm8)
         (r1 (pru-read-slice cpu rs1 rs1sel))
         (take (or (and (/= gt 0) (> op2 r1))
                   (and (/= eq 0) (= op2 r1))
                   (and (/= lt 0) (< op2 r1)))))
    (when take
      (branch-to (pc-rel (ash (sext 10 (logior (ash broff98 8) broff70)) 2))))))

;;; ---- Format 5 (#b110): Quick Branch Bit Test QBBS, QBBC ----

(defpru qbb_r "110 bs:1 bc:1 broff98:2 0 rs2sel:3 rs2:5 rs1sel:3 rs1:5 broff70:8"
  (:asm "qbb_r" bs bc rs1 rs1sel rs2 rs2sel broff98 broff70)
  (:doc "Quick branch bit test register: jump if bit (rs2 & 31) of rs1 matches bs/bc")
  (let* ((bitno (logand (pru-read-slice cpu rs2 rs2sel) 31))
         (val (logand (ash (pru-read-slice cpu rs1 rs1sel) (- bitno)) 1))
         (take (or (and (/= bs 0) (= val 1))
                   (and (/= bc 0) (= val 0)))))
    (when take
      (branch-to (pc-rel (ash (sext 10 (logior (ash broff98 8) broff70)) 2))))))

(defpru qbb_i "110 bs:1 bc:1 broff98:2 1 imm8:8 rs1sel:3 rs1:5 broff70:8"
  (:asm "qbb_i" bs bc rs1 rs1sel imm8 broff98 broff70)
  (:doc "Quick branch bit test immediate: jump if bit (imm8 & 31) of rs1 matches bs/bc")
  (let* ((bitno (logand imm8 31))
         (val (logand (ash (pru-read-slice cpu rs1 rs1sel) (- bitno)) 1))
         (take (or (and (/= bs 0) (= val 1))
                   (and (/= bc 0) (= val 0)))))
    (when take
      (branch-to (pc-rel (ash (sext 10 (logior (ash broff98 8) broff70)) 2))))))
