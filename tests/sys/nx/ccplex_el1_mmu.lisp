;;;; ccplex_el1_mmu.lisp - tests of T210 CCPLEX A57 EL3->EL1 drop (SCR_EL3/SPSR_EL3/ELR_EL3/ERET)
;;;; and ARMv8 4 KiB stage-1 MMU bringup (TTBR0_EL1/TCR_EL1/MAIR_EL1/SCTLR_EL1) with DRAM read/write via VA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +car+ #x60006000)
(defconstant +flow+ #x60007000)
(defconstant +sb+ #x6000C000)
(defconstant +pmc+ #x7000E400)
(defconstant +tzram+ #x7C010000)
(defconstant +pt-base+ #x80000000)
(defconstant +dram-va+ #x80001000)
(defconstant +alias-va+ #xC0001000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun test-el3-to-el1-and-mmu ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; L1 translation table at DRAM base (0x80000000), T0SZ=25 (39-bit IA, 1 GiB blocks, 4 KiB granule):
  ;;   Entry 1 (0x40000000..0x7FFFFFFF) -> PA 0x40000000 (TZRAM executable, Normal AttrIndx=1, AF=1, EL1 RW)
  ;;   Entry 2 (0x80000000..0xBFFFFFFF) -> PA 0x80000000 (identity-mapped DRAM)
  ;;   Entry 3 (0xC0000000..0xFFFFFFFF) -> PA 0x80000000 (aliased VA -> DRAM PA 0x80000000)
  (w64 (+ +pt-base+ (* 1 8)) #x40000405)
  (w64 (+ +pt-base+ (* 2 8)) #x80000405)
  (w64 (+ +pt-base+ (* 3 8)) #x80000405)
  ;; Seed DRAM target with a sentinel before the CPU writes via VA
  (w32 +dram-va+ #x11223344)
  ;; TZRAM program:
  ;;   EL3: set SCR_EL3 (RW=1, NS=0), SPSR_EL3 (EL1h, DAIF masked), ELR_EL3=0x7C010028, ISB, ERET
  ;;   EL1: configure MAIR_EL1/TCR_EL1/TTBR0_EL1, enable SCTLR_EL1.M, ISB,
  ;;        write 0xBABECAFE to VA 0x80001000, read back via identity VA and aliased VA 0xC0001000
  (let ((prog '(#xD2808000                    ; movz x0, #0x400 (SCR_EL3: RW=1, NS=0)
                #xD51E1100                    ; msr scr_el3, x0
                #xD28078A0                    ; movz x0, #0x3C5 (SPSR_EL3: EL1h, DAIF masked)
                #xD51E4000                    ; msr spsr_el3, x0
                #xD2800500                    ; movz x0, #0x0028
                #xF2AF8020                    ; movk x0, #0x7C01, lsl #16
                #xD51E4020                    ; msr elr_el3, x0
                #xD5033FDF                    ; isb
                #xD69F03E0                    ; eret
                #xD503201F                    ; nop (pad to 0x7C010028)
                #xD29FE001                    ; movz x1, #0xFF00 (MAIR_EL1: idx0=Dev, idx1=Normal WB)
                #xD518A201                    ; msr mair_el1, x1
                #xD2800322                    ; movz x2, #0x0019 (TCR_EL1: T0SZ=25, TG0=4KB, IPS=32b)
                #xD5182042                    ; msr tcr_el1, x2
                #xD2B00003                    ; movz x3, #0x8000, lsl #16 (TTBR0_EL1 = 0x80000000)
                #xD5182003                    ; msr ttbr0_el1, x3
                #xD5381004                    ; mrs x4, sctlr_el1
                #xD2800025                    ; movz x5, #1
                #xAA050084                    ; orr x4, x4, x5 (M=1)
                #xD5181004                    ; msr sctlr_el1, x4
                #xD5033FDF                    ; isb
                #xD2820006                    ; movz x6, #0x1000
                #xF2B00006                    ; movk x6, #0x8000, lsl #16 (x6 = 0x80001000)
                #xD2995FC7                    ; movz x7, #0xCAFE
                #xF2B757C7                    ; movk x7, #0xBABE, lsl #16 (x7 = 0xBABECAFE)
                #xB90000C7                    ; str w7, [x6]
                #xB94000C8                    ; ldr w8, [x6]
                #xD2820009                    ; movz x9, #0x1000
                #xF2B80009                    ; movk x9, #0xC000, lsl #16 (x9 = 0xC0001000 alias)
                #xB940012A                    ; ldr w10, [x9]
                #xD503201F)))                 ; nop
    (loop for insn in prog
          for i from 0
          do (w32 (+ +tzram+ (* i 4)) insn)))
  ;; Power CRAIL (0), C0NC (15), CE0 (14) and release core 0
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)                    ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+)                ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)                      ; SB_AA64_RESET_HIGH
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0)))
    ;; 9 instructions at EL3: movz..eret
    (dotimes (i 9) (ccplex-step))
    (check "core 0 dropped from EL3 to EL1 via ERET"
           (list (a64-el c) (a64-pc c) (a64-exc c))
           '(1 #x7C010028 0))
    ;; 11 instructions at EL1: configure MMU and enable SCTLR_EL1.M
    (dotimes (i 11) (ccplex-step))
    (check "core 0 enabled EL1 stage-1 MMU with TTBR0_EL1=0x80000000"
           (list (a64-el c) (a64-pc c) (aref (a64-sr c) +sr-ttbr0-el1+)
                 (aref (a64-sr c) isa.a64::+sr-sctlr-el1+) (a64-exc c))
           '(1 #x7C010054 #x80000000 #x00C50839 0))
    ;; 9 instructions at EL1 with MMU enabled: DRAM write + identity read + aliased VA read
    (dotimes (i 9) (ccplex-step))
    (check "DRAM write/read via identity VA and aliased VA succeeded"
           (list (a64-pc c) (a64-exc c)
                 (aref (a64-x c) 8) (aref (a64-x c) 10) (r32 +dram-va+))
           '(#x7C010078 0 #xBABECAFE #xBABECAFE #xBABECAFE)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_el1_mmu: all passed~%"))

(test-el3-to-el1-and-mmu)
