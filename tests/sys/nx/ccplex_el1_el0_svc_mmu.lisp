;;;; ccplex_el1_el0_svc_mmu.lisp - tests of T210 CCPLEX A57 split TTBR0/TTBR1 stage-1 MMU,
;;;; EL1h->EL0t drop, SP_EL0/SP_EL1 separation, and Horizon-style SVC dispatch (QueryMemory,
;;;; OutputDebugString, ExitProcess) via VBAR_EL1 + 0x400 with clean ERET back to EL0t.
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
(defconstant +vbar-pa+ #x7C010800)
(defconstant +vbar-va+ #xFFFFFF807C010800)
(defconstant +mmu-pt-user+ #x80000000)
(defconstant +pt-kern+ #x80001000)
(defconstant +ubuf-pa+ #x80002000)
(defconstant +klog-pa+ #x80003000)
(defconstant +kexit-pa+ #x80003004)
(defconstant +sp-el0+ #x80004000)
(defconstant +sp-el1+ #xFFFFFF8080008000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))
(defun r64 (pa)
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun load-words (pa words)
  (loop for w in words
        for i from 0
        do (w32 (+ pa (* i 4)) w)))

(defun test-el1-el0-svc-mmu ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; User L1 table (TTBR0_EL1 = 0x80000000, T0SZ=25, 4 KiB granule, 1 GiB blocks):
  ;;   Entry 1 (0x40000000..0x7FFFFFFF) -> PA 0x40000000 (AF=1, AP=11 RO, AttrIndx=1)
  ;;   Entry 2 (0x80000000..0xBFFFFFFF) -> PA 0x80000000 (AF=1, AP=01 RW EL1+EL0, AttrIndx=1)
  (w64 (+ +mmu-pt-user+ (* 1 8)) #x400004C5)
  (w64 (+ +mmu-pt-user+ (* 2 8)) #x80000445)
  ;; Kernel L1 table (TTBR1_EL1 = 0x80001000, T1SZ=25, 4 KiB granule, 1 GiB blocks):
  ;;   Entry 1 (0xFFFFFF80_40000000..7FFFFFFF) -> PA 0x40000000 (AF=1, AP=00 EL1-only RW, AttrIndx=1)
  ;;   Entry 2 (0xFFFFFF80_80000000..BFFFFFFF) -> PA 0x80000000 (AF=1, AP=00 EL1-only RW, AttrIndx=1)
  (w64 (+ +pt-kern+ (* 1 8)) #x40000405)
  (w64 (+ +pt-kern+ (* 2 8)) #x80000405)
  ;; Seed kernel log and exit slots
  (w32 +klog-pa+ 0)
  (w32 +kexit-pa+ 0)
  (let (;; EL3 (0x7C010000, 9 insns): drop to EL1h at 0x7C010024
        (el3 '(#xD2808000                     ; movz x0, #0x400 (SCR_EL3: RW=1, NS=0)
               #xD51E1100                     ; msr scr_el3, x0
               #xD28078A0                     ; movz x0, #0x3C5 (SPSR_EL3: EL1h, DAIF masked)
               #xD51E4000                     ; msr spsr_el3, x0
               #xD2800480                     ; movz x0, #0x0024
               #xF2AF8020                     ; movk x0, #0x7C01, lsl #16
               #xD51E4020                     ; msr elr_el3, x0
               #xD5033FDF                     ; isb
               #xD69F03E0))                   ; eret
        ;; EL1h MMU setup (0x7C010024, 19 insns): enable split TTBR0/TTBR1 and jump to high VA
        (el1-mmu '(#xD29FE001                 ; movz x1, #0xFF00 (MAIR_EL1)
                   #xD518A201                 ; msr mair_el1, x1
                   #xD2800322                 ; movz x2, #0x0019 (TCR_EL1: T0SZ=25, TG0=4KB)
                   #xF2B00322                 ; movk x2, #0x8019, lsl #16 (T1SZ=25, TG1=4KB)
                   #xD5182042                 ; msr tcr_el1, x2
                   #xD2B00003                 ; movz x3, #0x8000, lsl #16 (TTBR0_EL1)
                   #xD5182003                 ; msr ttbr0_el1, x3
                   #xD2820003                 ; movz x3, #0x1000
                   #xF2B00003                 ; movk x3, #0x8000, lsl #16 (TTBR1_EL1)
                   #xD5182023                 ; msr ttbr1_el1, x3
                   #x92C00FE5                 ; movn x5, #0x7F, lsl #32
                   #xF2801005                 ; movk x5, #0x0080
                   #xF2AF8025                 ; movk x5, #0x7C01, lsl #16 (0xFFFFFF80_7C010080)
                   #xD5381004                 ; mrs x4, sctlr_el1
                   #xD2800026                 ; movz x6, #1
                   #xAA060084                 ; orr x4, x4, x6 (M=1)
                   #xD5181004                 ; msr sctlr_el1, x4
                   #xD5033FDF                 ; isb
                   #xD61F00A0))               ; br x5
        ;; EL1h high kernel VA setup (0x7C010080, 18 insns): set VBAR_EL1/SP_EL1/SP_EL0 and ERET to EL0t
        (el1-high '(#x92C00FE0                ; movn x0, #0x7F, lsl #32
                    #xF2810000                ; movk x0, #0x0800
                    #xF2AF8020                ; movk x0, #0x7C01, lsl #16 (VBAR_EL1)
                    #xD518C000                ; msr vbar_el1, x0
                    #x92C00FE0                ; movn x0, #0x7F, lsl #32
                    #xF2900000                ; movk x0, #0x8000
                    #xF2B00000                ; movk x0, #0x8000, lsl #16 (SP_EL1)
                    #x9100001F                ; mov sp, x0
                    #xD2880000                ; movz x0, #0x4000
                    #xF2B00000                ; movk x0, #0x8000, lsl #16 (SP_EL0)
                    #xD5184100                ; msr sp_el0, x0
                    #xD2807800                ; movz x0, #0x3C0 (SPSR_EL1: EL0t, DAIF masked)
                    #xD5184000                ; msr spsr_el1, x0
                    #xD2802000                ; movz x0, #0x0100
                    #xF2AF8020                ; movk x0, #0x7C01, lsl #16 (EL0 entry)
                    #xD5184020                ; msr elr_el1, x0
                    #xD5033FDF                ; isb
                    #xD69F03E0))              ; eret
        ;; EL0t userland (0x7C010100, 16 insns)
        (el0-user '(#xD2840008                ; movz x8, #0x2000
                    #xF2B00008                ; movk x8, #0x8000, lsl #16 (user buf VA)
                    #xD28A4929                ; movz x9, #0x5249
                    #xF2A909E9                ; movk x9, #0x484F, lsl #16 ('HORI')
                    #xB9000109                ; str w9, [x8]
                    #x91000100                ; mov x0, x8
                    #xD40000C1                ; svc #0x06 (QueryMemory)
                    #xD10043FF                ; sub sp, sp, #16
                    #xF90003E0                ; str x0, [sp]
                    #xF90007E1                ; str x1, [sp, #8]
                    #x91000100                ; mov x0, x8
                    #xD2800081                ; movz x1, #4
                    #xD40004E1                ; svc #0x27 (OutputDebugString)
                    #xD2800000                ; movz x0, #0
                    #xD40000E1                ; svc #0x07 (ExitProcess)
                    #xD503201F))              ; nop
        ;; Lower-EL AArch64 sync vector at VBAR_EL1 + 0x400 (PA 0x7C010C00, 34 insns)
        (svc-vec '(#xD10043FF                 ; sub sp, sp, #16 (SP_EL1)
                   #xF90003EA                 ; str x10, [sp]
                   #xF90007EB                 ; str x11, [sp, #8]
                   #xD538520A                 ; mrs x10, esr_el1
                   #xD3403D4A                 ; ubfx x10, x10, #0, #16 (ISS)
                   #xF100195F                 ; cmp x10, #0x06 (QueryMemory)
                   #x540000C0                 ; b.eq query
                   #xF1009D5F                 ; cmp x10, #0x27 (OutputDebugString)
                   #x540000E0                 ; b.eq dbg
                   #xF1001D5F                 ; cmp x10, #0x07 (ExitProcess)
                   #x54000180                 ; b.eq exit
                   #x14000013                 ; b done
                   #xD2800000                 ; query: movz x0, #0
                   #xD2B00001                 ; movz x1, #0x8000, lsl #16
                   #x14000010                 ; b done
                   #xB940000A                 ; dbg: ldr w10, [x0] (TTBR0 read)
                   #x92C00FEB                 ; movn x11, #0x7F, lsl #32
                   #xF286000B                 ; movk x11, #0x3000
                   #xF2B0000B                 ; movk x11, #0x8000, lsl #16 (klog VA)
                   #xB900016A                 ; str w10, [x11] (TTBR1 write)
                   #xD2800000                 ; movz x0, #0
                   #x14000009                 ; b done
                   #xD29757CA                 ; exit: movz x10, #0xBABE
                   #xF2B95FCA                 ; movk x10, #0xCAFE, lsl #16
                   #x92C00FEB                 ; movn x11, #0x7F, lsl #32
                   #xF286008B                 ; movk x11, #0x3004
                   #xF2B0000B                 ; movk x11, #0x8000, lsl #16 (kexit VA)
                   #xB900016A                 ; str w10, [x11]
                   #xD28000F4                 ; movz x20, #0x0007
                   #xF2BBD5B4                 ; movk x20, #0xDEAD, lsl #16
                   #xF94003EA                 ; done: ldr x10, [sp]
                   #xF94007EB                 ; ldr x11, [sp, #8]
                   #x910043FF                 ; add sp, sp, #16 (SP_EL1)
                   #xD69F03E0)))              ; eret
    (load-words +tzram+ el3)
    (load-words (+ +tzram+ #x24) el1-mmu)
    (load-words (+ +tzram+ #x80) el1-high)
    (load-words (+ +tzram+ #x100) el0-user)
    (load-words (+ +vbar-pa+ #x400) svc-vec))
  ;; Power CRAIL (0), C0NC (15), CE0 (14) and release core 0
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0)))
    ;; EL3 -> EL1h
    (dotimes (i 9) (ccplex-step))
    (check "EL3 dropped to EL1h via ERET"
           (list (a64-el c) (a64-pc c) (a64-exc c))
           '(1 #x7C010024 0))
    ;; EL1h enables split TTBR0/TTBR1 MMU and enters high kernel VA
    (dotimes (i 19) (ccplex-step))
    (check "EL1h enabled split TTBR0/TTBR1 MMU and entered high VA"
           (list (a64-el c) (a64-pc c)
                 (aref (a64-sr c) +sr-ttbr0-el1+)
                 (aref (a64-sr c) isa.a64::+sr-ttbr1-el1+)
                 (a64-exc c))
           '(1 #xFFFFFF807C010080 #x80000000 #x80001000 0))
    ;; EL1h sets VBAR_EL1/SP_EL1/SP_EL0 and drops to EL0t
    (dotimes (i 18) (ccplex-step))
    (check "EL1h dropped to EL0t with separated SP_EL0 and SP_EL1"
           (list (a64-el c) (a64-pc c) (aref (a64-sr c) +sr-vbar-el1+)
                 (isa.a64::a64-sp-of c 0) (isa.a64::a64-sp-of c 1) (a64-exc c))
           (list 0 #x7C010100 +vbar-va+ +sp-el0+ +sp-el1+ 0))
    ;; EL0t writes user buffer and invokes SVC #0x06 (QueryMemory)
    (dotimes (i 7) (ccplex-step))
    (let ((esr (aref (a64-sr c) +sr-esr-el1+)))
      (check "SVC #0x06 trapped to high VBAR_EL1+0x400 with SP_EL1 active"
             (list (a64-el c) (a64-pc c) (ash esr -26) (logand esr #xFFFF)
                   (aref (a64-sr c) +sr-elr-el1+)
                   (aref (a64-x c) 31) (isa.a64::a64-sp-of c 0))
             (list 1 (+ +vbar-va+ #x400) #x15 #x06 #x7C01011C +sp-el1+ +sp-el0+)))
    ;; EL1h handles QueryMemory and returns to EL0t
    (dotimes (i 14) (ccplex-step))
    (check "QueryMemory returned to EL0t with x0=0 x1=0x80000000 and SP_EL0 restored"
           (list (a64-el c) (a64-pc c) (aref (a64-x c) 0) (aref (a64-x c) 1)
                 (aref (a64-x c) 31) (a64-exc c))
           (list 0 #x7C01011C 0 #x80000000 +sp-el0+ 0))
    ;; EL0t saves result onto user stack and invokes SVC #0x27 (OutputDebugString)
    (dotimes (i 6) (ccplex-step))
    (let ((esr (aref (a64-sr c) +sr-esr-el1+)))
      (check "SVC #0x27 trapped with EC=0x15 ISS=0x27"
             (list (a64-el c) (ash esr -26) (logand esr #xFFFF)
                   (aref (a64-sr c) +sr-elr-el1+) (r64 (- +sp-el0+ 8)))
             '(1 #x15 #x27 #x7C010134 #x80000000)))
    ;; EL1h copies user buffer via TTBR0 into kernel log via TTBR1 and returns
    (dotimes (i 20) (ccplex-step))
    (check "OutputDebugString bridged TTBR0 user buffer to TTBR1 kernel log"
           (list (a64-el c) (a64-pc c) (aref (a64-x c) 0) (r32 +klog-pa+) (a64-exc c))
           '(0 #x7C010134 0 #x484F5249 0))
    ;; EL0t invokes SVC #0x07 (ExitProcess)
    (dotimes (i 2) (ccplex-step))
    (let ((esr (aref (a64-sr c) +sr-esr-el1+)))
      (check "SVC #0x07 trapped with EC=0x15 ISS=0x07"
             (list (a64-el c) (ash esr -26) (logand esr #xFFFF)
                   (aref (a64-sr c) +sr-elr-el1+)
                   (aref *ccplex-svcs* #x06) (aref *ccplex-svcs* #x27) (aref *ccplex-svcs* #x07))
             '(1 #x15 #x07 #x7C01013C 1 1 1)))
    ;; EL1h handles ExitProcess and returns to EL0t nop
    (dotimes (i 24) (ccplex-step))
    (check "ExitProcess recorded kernel exit code and returned cleanly to EL0t"
           (list (a64-el c) (a64-pc c) (r32 +kexit-pa+) (aref (a64-x c) 20) (a64-exc c))
           '(0 #x7C010140 #xCAFEBABE #xDEAD0007 0)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_el1_el0_svc_mmu: all passed~%"))

(test-el1-el0-svc-mmu)
