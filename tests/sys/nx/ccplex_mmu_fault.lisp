;;;; ccplex_mmu_fault.lisp - tests of T210 CCPLEX A57 EL1 stage-1 MMU Data Abort
;;;; (ESR_EL1 EC=0x25 DFSC=0x05, FAR_EL1, ELR_EL1, VBAR_EL1+0x200), page-table
;;;; demand-mapping recovery with TLBI VMALLE1 + ERET retry.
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
(defconstant +vbar+ #x7C010800)
(defconstant +pt-base+ #x80000000)
(defconstant +dram-va+ #x80001000)
(defconstant +alias-va+ #xC0001000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun test-mmu-data-abort-recovery ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; L1 translation table at DRAM base (0x80000000), T0SZ=25 (39-bit IA, 1 GiB blocks, 4 KiB granule):
  ;;   Entry 1 (0x40000000..0x7FFFFFFF) -> PA 0x40000000 (TZRAM executable, Normal AttrIndx=1, AF=1, EL1 RW)
  ;;   Entry 2 (0x80000000..0xBFFFFFFF) -> PA 0x80000000 (identity-mapped DRAM)
  ;;   Entry 3 (0xC0000000..0xFFFFFFFF) -> initially 0 (UNMAPPED -> level-1 Translation fault)
  (w64 (+ +pt-base+ (* 1 8)) #x40000405)
  (w64 (+ +pt-base+ (* 2 8)) #x80000405)
  (w64 (+ +pt-base+ (* 3 8)) 0)
  ;; Seed DRAM target with a sentinel value to read back after demand-mapping
  (w32 +dram-va+ #x13572468)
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
                #xD2810000                    ; movz x0, #0x0800
                #xF2AF8020                    ; movk x0, #0x7C01, lsl #16 (VBAR_EL1 = 0x7C010800)
                #xD518C000                    ; msr vbar_el1, x0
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
                #xF2B80006                    ; movk x6, #0xC000, lsl #16 (x6 = 0xC0001000 unmapped)
                #xB94000C7                    ; ldr w7, [x6] -> Data Abort!
                #xD503201F))                  ; nop
        ;; Current EL with SPx synchronous vector at VBAR_EL1 + 0x200 (0x7C010A00):
        ;;   capture ESR_EL1/FAR_EL1/ELR_EL1, map L1 entry 3 -> PA 0x80000000, TLBI VMALLE1, ISB, ERET
        (vec '(#xD5385201                     ; mrs x1, esr_el1
               #xD5386002                     ; mrs x2, far_el1
               #xD5384023                     ; mrs x3, elr_el1
               #xD28080A8                     ; movz x8, #0x0405
               #xF2B00008                     ; movk x8, #0x8000, lsl #16 (x8 = 0x80000405)
               #xD2800309                     ; movz x9, #0x0018 (L1 entry 3 offset)
               #xF2B00009                     ; movk x9, #0x8000, lsl #16 (x9 = 0x80000018)
               #xF9000128                     ; str x8, [x9]
               #xD508871F                     ; tlbi vmalle1
               #xD5033FDF                     ; isb
               #xD69F03E0)))                  ; eret
    (loop for insn in prog for i from 0 do (w32 (+ +tzram+ (* i 4)) insn))
    (loop for insn in vec for i from 0 do (w32 (+ +vbar+ #x200 (* i 4)) insn)))
  ;; Power CRAIL (0), C0NC (15), CE0 (14) and release core 0
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)                    ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+)                ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)                      ; SB_AA64_RESET_HIGH
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0)))
    ;; 9 instructions at EL3: drop to EL1h at 0x7C010028
    (dotimes (i 9) (ccplex-step))
    (check "core 0 dropped from EL3 to EL1h via ERET"
           (list (a64-el c) (a64-pc c) (a64-exc c))
           '(1 #x7C010028 0))
    ;; 14 instructions at EL1h: set VBAR_EL1, configure MMU, enable SCTLR_EL1.M
    (dotimes (i 14) (ccplex-step))
    (check "core 0 enabled EL1 stage-1 MMU with VBAR_EL1=0x7C010800"
           (list (a64-el c) (a64-pc c) (aref (a64-sr c) +sr-vbar-el1+)
                 (aref (a64-sr c) +sr-ttbr0-el1+) (a64-exc c))
           '(1 #x7C010060 #x7C010800 #x80000000 0))
    ;; 3 instructions: load unmapped VA 0xC0001000 -> Data Abort to VBAR_EL1 + 0x200
    (dotimes (i 3) (ccplex-step))
    (let ((esr (aref (a64-sr c) +sr-esr-el1+)))
      (check "unmapped VA triggered EL1 Data Abort with EC=0x25 DFSC=0x05 FAR=0xC0001000"
             (list (a64-el c) (a64-pc c) (ash esr -26) (logand esr #x3F)
                   (aref (a64-sr c) +sr-far-el1+) (aref (a64-sr c) +sr-elr-el1+))
             '(1 #x7C010A00 #x25 #x05 #xC0001000 #x7C010068)))
    ;; 11 instructions in sync handler: map L1 entry 3, TLBI VMALLE1, ISB, ERET
    (dotimes (i 11) (ccplex-step))
    (check "sync handler mapped entry 3 and returned to faulting ldr"
           (list (a64-el c) (a64-pc c) (a64-exc c)
                 (aref (a64-x c) 1) (aref (a64-x c) 2) (aref (a64-x c) 3))
           '(1 #x7C010068 0 #x96000005 #xC0001000 #x7C010068))
    ;; 2 instructions: retry ldr w7, [x6] cleanly + nop
    (dotimes (i 2) (ccplex-step))
    (check "retried load read DRAM sentinel via newly mapped VA and continued"
           (list (a64-pc c) (a64-exc c) (aref (a64-x c) 7))
           '(#x7C010070 0 #x13572468)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_mmu_fault: all passed~%"))

(test-mmu-data-abort-recovery)
