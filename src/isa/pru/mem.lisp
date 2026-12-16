;;;; mem.lisp - TI PRU Format 6 memory (LBBO/SBBO/LBCO/SBCO) and Format 2 MVI/XFR instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

;;; ---- Format 6AB (#b111): Specialized 32-bit word tiles (bl=3 -> 4 bytes, rdb=0) ----

(defpru lbbo4i "111 1 000 1 imm8:8 001 rs1:5 1 00 rd:5"
  (:asm "lbbo4i" rd rs1 imm8)
  (:doc "Load 32-bit little-endian word: rd = mem32[rs1 + imm8]")
  (set-reg gpr rd (mem 32 (wrap 32 (+ (reg gpr rs1) imm8)))))

(defpru sbbo4i "111 0 000 1 imm8:8 001 rs1:5 1 00 rd:5"
  (:asm "sbbo4i" rd rs1 imm8)
  (:doc "Store 32-bit little-endian word: mem32[rs1 + imm8] = rd")
  (set-mem 32 (wrap 32 (+ (reg gpr rs1) imm8)) (reg gpr rd)))

;;; ---- Format 6AB (#b111): General burst LBBO / SBBO ----

(defpru lbbo "111 1 bl64:3 0 rs2sel:3 rs2:5 bl31:3 rs1:5 bl0:1 rdb:2 rd:5"
  (:asm "lbbo" rd rdb rs1 rs2 rs2sel bl64 bl31 bl0)
  (:doc "Load burst bytes from DMEM[rs1 + rs2] into registers starting at rd.b[rdb]")
  (let* ((ea (wrap 32 (+ (reg gpr rs1) (pru-read-slice cpu rs2 rs2sel))))
         (bl (logior (ash bl64 4) (ash bl31 1) bl0))
         (cnt (pru-burst-bytes cpu bl)))
    (pru-dmem-to-regs cpu ea cnt rd rdb)))

(defpru lbboi "111 1 bl64:3 1 imm8:8 bl31:3 rs1:5 bl0:1 rdb:2 rd:5"
  (:asm "lbboi" rd rdb rs1 imm8 bl64 bl31 bl0)
  (:doc "Load burst bytes from DMEM[rs1 + imm8] into registers starting at rd.b[rdb]")
  (let* ((ea (wrap 32 (+ (reg gpr rs1) imm8)))
         (bl (logior (ash bl64 4) (ash bl31 1) bl0))
         (cnt (pru-burst-bytes cpu bl)))
    (pru-dmem-to-regs cpu ea cnt rd rdb)))

(defpru sbbo "111 0 bl64:3 0 rs2sel:3 rs2:5 bl31:3 rs1:5 bl0:1 rdb:2 rd:5"
  (:asm "sbbo" rd rdb rs1 rs2 rs2sel bl64 bl31 bl0)
  (:doc "Store burst bytes from registers rd.b[rdb] into DMEM[rs1 + rs2]")
  (let* ((ea (wrap 32 (+ (reg gpr rs1) (pru-read-slice cpu rs2 rs2sel))))
         (bl (logior (ash bl64 4) (ash bl31 1) bl0))
         (cnt (pru-burst-bytes cpu bl)))
    (pru-regs-to-dmem cpu ea cnt rd rdb)))

(defpru sbboi "111 0 bl64:3 1 imm8:8 bl31:3 rs1:5 bl0:1 rdb:2 rd:5"
  (:asm "sbboi" rd rdb rs1 imm8 bl64 bl31 bl0)
  (:doc "Store burst bytes from registers rd.b[rdb] into DMEM[rs1 + imm8]")
  (let* ((ea (wrap 32 (+ (reg gpr rs1) imm8)))
         (bl (logior (ash bl64 4) (ash bl31 1) bl0))
         (cnt (pru-burst-bytes cpu bl)))
    (pru-regs-to-dmem cpu ea cnt rd rdb)))

;;; ---- Format 6CD (#b100): Constant-table offset LBCO / SBCO ----

(defpru lbco "100 1 bl64:3 0 rs2sel:3 rs2:5 bl31:3 cb:5 bl0:1 rdb:2 rd:5"
  (:asm "lbco" rd rdb cb rs2 rs2sel bl64 bl31 bl0)
  (:doc "Load burst bytes from DMEM[ctable[cb] + rs2] into registers rd.b[rdb]")
  (let* ((ea (wrap 32 (+ (aref (pru-ctable cpu) cb) (pru-read-slice cpu rs2 rs2sel))))
         (bl (logior (ash bl64 4) (ash bl31 1) bl0))
         (cnt (pru-burst-bytes cpu bl)))
    (pru-dmem-to-regs cpu ea cnt rd rdb)))

(defpru lbcoi "100 1 bl64:3 1 imm8:8 bl31:3 cb:5 bl0:1 rdb:2 rd:5"
  (:asm "lbcoi" rd rdb cb imm8 bl64 bl31 bl0)
  (:doc "Load burst bytes from DMEM[ctable[cb] + imm8] into registers rd.b[rdb]")
  (let* ((ea (wrap 32 (+ (aref (pru-ctable cpu) cb) imm8)))
         (bl (logior (ash bl64 4) (ash bl31 1) bl0))
         (cnt (pru-burst-bytes cpu bl)))
    (pru-dmem-to-regs cpu ea cnt rd rdb)))

(defpru sbco "100 0 bl64:3 0 rs2sel:3 rs2:5 bl31:3 cb:5 bl0:1 rdb:2 rd:5"
  (:asm "sbco" rd rdb cb rs2 rs2sel bl64 bl31 bl0)
  (:doc "Store burst bytes from registers rd.b[rdb] into DMEM[ctable[cb] + rs2]")
  (let* ((ea (wrap 32 (+ (aref (pru-ctable cpu) cb) (pru-read-slice cpu rs2 rs2sel))))
         (bl (logior (ash bl64 4) (ash bl31 1) bl0))
         (cnt (pru-burst-bytes cpu bl)))
    (pru-regs-to-dmem cpu ea cnt rd rdb)))

(defpru sbcoi "100 0 bl64:3 1 imm8:8 bl31:3 cb:5 bl0:1 rdb:2 rd:5"
  (:asm "sbcoi" rd rdb cb imm8 bl64 bl31 bl0)
  (:doc "Store burst bytes from registers rd.b[rdb] into DMEM[ctable[cb] + imm8]")
  (let* ((ea (wrap 32 (+ (aref (pru-ctable cpu) cb) imm8)))
         (bl (logior (ash bl64 4) (ash bl31 1) bl0))
         (cnt (pru-burst-bytes cpu bl)))
    (pru-regs-to-dmem cpu ea cnt rd rdb)))

;;; ---- Format 2 MVIX (#b001 #b0110) and XFR (#b001 #b0111) ----

(defpru mvix "001 0110 rdmode:2 rs1mode:2 --- len:2 rs1sel:3 rs1:5 rdsel:3 rd:5"
  (:asm "mvix" rd rdsel rdmode rs1 rs1sel rs1mode len)
  (:doc "Move register-indirect byte/word/dword (MVIB/MVIW/MVID) with pre-dec / post-inc")
  (pru-mvi cpu len rdmode rs1mode rd rdsel rs1 rs1sel))

(defpru xfr "001 0111 xop:2 wba:8 - xlen:7 rdb:2 rd:5"
  (:asm "xfr" xop wba rd rdb xlen)
  (:doc "Wide-bus XFR operation (1=XIN, 2=XOUT, 3=XCHG) on peripheral/scratchpad WBA")
  (pru-xfr cpu xop wba rd rdb (pru-burst-bytes cpu xlen)))
