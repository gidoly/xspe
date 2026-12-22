;;;; ccplex_el0_svc.lisp - tests of T210 CCPLEX A57 EL3->EL1h->EL0t drop and SVC trap/return
;;;; via VBAR_EL1 + 0x400 (Lower EL AArch64 sync), inspecting ESR_EL1 (EC=0x15, ISS=imm16) and ELR_EL1.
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

(defun w32 (pa v) (soc-write32 pa v +all+))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun test-el0-drop-and-svc ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; Main program in TZRAM at 0x7C010000:
  ;;   EL3  (0x7C010000, 9 insns): SCR_EL3=RW, SPSR_EL3=EL1h, ELR_EL3=0x7C010024, ISB, ERET
  ;;   EL1h (0x7C010024, 10 insns): VBAR_EL1=0x7C010800, SPSR_EL1=EL0t, ELR_EL1=0x7C01004C, ISB, ERET
  ;;   EL0t (0x7C01004C, 3 insns): movz x0, #0x42; svc #0x21; nop
  (let ((prog '(#xD2808000                    ; movz x0, #0x400 (SCR_EL3: RW=1, NS=0)
                #xD51E1100                    ; msr scr_el3, x0
                #xD28078A0                    ; movz x0, #0x3C5 (SPSR_EL3: EL1h, DAIF masked)
                #xD51E4000                    ; msr spsr_el3, x0
                #xD2800480                    ; movz x0, #0x0024
                #xF2AF8020                    ; movk x0, #0x7C01, lsl #16
                #xD51E4020                    ; msr elr_el3, x0
                #xD5033FDF                    ; isb
                #xD69F03E0                    ; eret
                #xD2810000                    ; movz x0, #0x0800
                #xF2AF8020                    ; movk x0, #0x7C01, lsl #16 (VBAR_EL1 = 0x7C010800)
                #xD518C000                    ; msr vbar_el1, x0
                #xD2807800                    ; movz x0, #0x3C0 (SPSR_EL1: EL0t, DAIF masked)
                #xD5184000                    ; msr spsr_el1, x0
                #xD2800980                    ; movz x0, #0x004C
                #xF2AF8020                    ; movk x0, #0x7C01, lsl #16
                #xD5184020                    ; msr elr_el1, x0
                #xD5033FDF                    ; isb
                #xD69F03E0                    ; eret
                #xD2800840                    ; movz x0, #0x42
                #xD4000421                    ; svc #0x21
                #xD503201F))                  ; nop
        ;; Lower EL AArch64 synchronous vector at VBAR_EL1 + 0x400 (0x7C010C00):
        (vec '(#xD5385201                     ; mrs x1, esr_el1
               #xD5384022                     ; mrs x2, elr_el1
               #x91040000                     ; add x0, x0, #0x100
               #xD69F03E0)))                  ; eret
    (loop for insn in prog
          for i from 0
          do (w32 (+ +tzram+ (* i 4)) insn))
    (loop for insn in vec
          for i from 0
          do (w32 (+ +vbar+ #x400 (* i 4)) insn)))
  ;; Power CRAIL (0), C0NC (15), CE0 (14) and release core 0
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)                    ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+)                ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)                      ; SB_AA64_RESET_HIGH
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0)))
    ;; 9 instructions at EL3: drop to EL1h at 0x7C010024
    (dotimes (i 9) (ccplex-step))
    (check "core 0 dropped from EL3 to EL1h via ERET"
           (list (a64-el c) (a64-pc c) (a64-exc c))
           '(1 #x7C010024 0))
    ;; 10 instructions at EL1h: set VBAR_EL1 and drop to EL0t at 0x7C01004C
    (dotimes (i 10) (ccplex-step))
    (check "core 0 dropped from EL1h to EL0t via ERET with VBAR_EL1 set"
           (list (a64-el c) (a64-pc c) (aref (a64-sr c) +sr-vbar-el1+) (a64-exc c))
           '(0 #x7C01004C #x7C010800 0))
    ;; 2 instructions at EL0t: movz x0, #0x42; svc #0x21
    (dotimes (i 2) (ccplex-step))
    (let ((esr (aref (a64-sr c) +sr-esr-el1+)))
      (check "SVC #0x21 trapped to VBAR_EL1+0x400 with EC=0x15 ISS=0x21"
             (list (a64-el c) (a64-pc c) (ash esr -26) (logand esr #xFFFF)
                   (aref (a64-sr c) +sr-elr-el1+) (aref *ccplex-svcs* #x21))
             '(1 #x7C010C00 #x15 #x21 #x7C010054 1)))
    ;; 4 instructions in EL1h sync handler: read ESR/ELR, modify x0, ERET to EL0t
    (dotimes (i 4) (ccplex-step))
    (check "ERET returned to EL0t at 0x7C010054 with modified x0 and captured ESR/ELR"
           (list (a64-el c) (a64-pc c) (a64-exc c)
                 (aref (a64-x c) 0) (aref (a64-x c) 1) (aref (a64-x c) 2))
           '(0 #x7C010054 0 #x142 #x56000021 #x7C010054))
    ;; 1 instruction at EL0t: nop
    (ccplex-step)
    (check "EL0t continued executing past SVC"
           (list (a64-el c) (a64-pc c) (a64-exc c))
           '(0 #x7C010058 0)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_el0_svc: all passed~%"))

(test-el0-drop-and-svc)
