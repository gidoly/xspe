;;;; ccplex_bpmp_coupled_ipc.lisp - Slice 129: Coupled Live BPMP (ARM7TDMI) +
;;;;   CCPLEX (AArch64 Core 0) Boot & Inter-Processor IPC over IRAM + RES_SEMA + FLOW_CTLR:
;;;;   - BPMP boots live in IRAM (+iram-code+ = #x40010000), initializes FLOW_CTLR_RAM_REPAIR,
;;;;     PMC_PWRGATE_TOGGLE (CRAIL/C0NC/CE0), SB_AA64_RESET_LOW/HIGH, and CAR RST_CPUG_CMPLX_CLR
;;;;     to release CCPLEX Core 0 from reset, then polls RES_SEMA.SHRD_SMP_STA bit 0.
;;;;   - CCPLEX Core 0 boots live inside the SAME bpmp-run-frame loop from Secure EL3 at
;;;;     TZRAM (#x7C010000) -> NS EL1h (#x80010000) with HCR_EL2.RW=1 (#x80000000) and
;;;;     SCR_EL3=#x501, writes IPC command #xB007C0DE to RES_SEMA.SHRD_INBOX (#x60001010),
;;;;     sets semaphore bit 0 (SHRD_SMP_SET #x60001004), and polls SHRD_SMP_STA bit 1.
;;;;   - BPMP observes bit 0, reads SHRD_INBOX, computes (in ^ #x5A5A5A5A), writes the reply
;;;;     to SHRD_OUTBOX (#x60001020) and IRAM mailbox (#x4001F000), clears bit 0, sets bit 1,
;;;;     and halts itself via FLOW_CTLR_HALT_COP_EVENTS (#x60007004).
;;;;   - CCPLEX Core 0 observes bit 1, reads SHRD_OUTBOX and IRAM mailbox, checks SHRD_SMP_STA,
;;;;     writes completion marker #xCAFE1290, confirms zero unexpected EL1 faults and
;;;;     sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-bpmp-coupled-ipc
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-bpmp-coupled-ipc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+         #xFFFFFFFF)
(defconstant +iram-code+   #x40010000)
(defconstant +iram-lit+    #x40010800)
(defconstant +iram-mbox+   #x4001F000)
(defconstant +res-sema+    #x60001000)
(defconstant +car+         #x60006000)
(defconstant +flow+        #x60007000)
(defconstant +sb+          #x6000C200)
(defconstant +pmc+         #x7000E400)
(defconstant +tzram+       #x7C010000)

;; DRAM layout
(defconstant +el1-code+    #x80010000)
(defconstant +vbar-el1+    #x80011000)
(defconstant +sp-el1+      #x80018000)
(defconstant +shared+      #x80020000)

;; IPC values & completion marker
(defconstant +ipc-cmd+     #xB007C0DE)
(defconstant +ipc-key+     #x5A5A5A5A)
(defconstant +ipc-reply+   #xEA5D9A84) ; (logxor #xB007C0DE #x5A5A5A5A)
(defconstant +done-mark+   #xCAFE1290)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xE0200000 (ash rn 16) (ash rd 12) rm))
(defun arm-tst-imm (rn imm8)
  (declare (type u32 rn imm8))
  (logior #xE3100000 (ash rn 16) (logand imm8 #xFF)))

(defconstant +arm-b-self+  #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-msr-vbar-el1 (rt)
  (declare (type u32 rt))
  (logior #xD518C000 rt))
(defun a64-msr-hcr-el2 (rt)
  (declare (type u32 rt))
  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4020 rt))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))

(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFCLR, #2 (unmask IRQ)
(defconstant +insn-b-self+  #x14000000)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +flow+ #x40)                  ; 0: FLOW_CTLR_RAM_REPAIR
                       1                                ; 1: RAM_REPAIR request
                       (+ +pmc+ #x30)                   ; 2: PMC_PWRGATE_TOGGLE
                       #x100                            ; 3: CRAIL (0)
                       #x10F                            ; 4: C0NC (15)
                       #x10E                            ; 5: CE0 (14)
                       (+ +sb+ #x30)                    ; 6: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 7: TZRAM | 1
                       (+ +sb+ #x34)                    ; 8: SB_AA64_RESET_HIGH
                       0                                ; 9: 0
                       (+ +car+ #x454)                  ; 10: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 11: release CPU0
                       (+ +res-sema+ #x00)              ; 12: SHRD_SMP_STA
                       (+ +res-sema+ #x04)              ; 13: SHRD_SMP_SET
                       (+ +res-sema+ #x08)              ; 14: SHRD_SMP_CLR
                       (+ +res-sema+ #x10)              ; 15: SHRD_INBOX
                       (+ +res-sema+ #x20)              ; 16: SHRD_OUTBOX
                       +iram-mbox+                      ; 17: IRAM mailbox (#x4001F000)
                       +ipc-key+                        ; 18: XOR key (#x5A5A5A5A)
                       1                                ; 19: semaphore bit 0
                       2                                ; 20: semaphore bit 1
                       (+ +flow+ #x04)                  ; 21: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 22: HALT mode 2 (stop until IRQ)
  (emit-at +iram-code+)
  ;; Load R0 = +iram-lit+ (#x40010800)
  (emit #xE3A00101)                     ; MOV R0, #0x40000000
  (emit #xE3800801)                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                     ; ORR R0, R0, #0x00000800
  ;; Bring up CCPLEX Core 0
  (emit-bpmp-store-lit 0 1)             ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 2 3)             ; power on CRAIL
  (emit-bpmp-store-lit 2 4)             ; power on C0NC
  (emit-bpmp-store-lit 2 5)             ; power on CE0
  (emit-bpmp-store-lit 6 7)             ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 8 9)             ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 10 11)           ; CAR RST_CPUG_CMPLX_CLR = release CPU0
  ;; Poll RES_SEMA.SHRD_SMP_STA for bit 0
  (emit (arm-ldr 1 0 (* 4 12)))         ; R1 = SHRD_SMP_STA
  ;; poll_cmd:
  (emit (arm-ldr 2 1 0))                ; R2 = *SHRD_SMP_STA
  (emit (arm-tst-imm 2 1))              ; TST R2, #1
  (emit #x0AFFFFFC)                     ; BEQ poll_cmd (-16 bytes from PC+8)
  ;; Read command from SHRD_INBOX, XOR with +ipc-key+, write to SHRD_OUTBOX & IRAM mbox
  (emit (arm-ldr 1 0 (* 4 15)))         ; R1 = SHRD_INBOX
  (emit (arm-ldr 2 1 0))                ; R2 = cmd
  (emit (arm-ldr 3 0 (* 4 18)))         ; R3 = +ipc-key+
  (emit (arm-eor 2 2 3))                ; R2 = cmd ^ +ipc-key+
  (emit (arm-ldr 1 0 (* 4 16)))         ; R1 = SHRD_OUTBOX
  (emit (arm-str 2 1 0))                ; *SHRD_OUTBOX = reply
  (emit (arm-ldr 1 0 (* 4 17)))         ; R1 = +iram-mbox+
  (emit (arm-str 2 1 0))                ; *+iram-mbox+ = reply
  ;; Signal completion via RES_SEMA: clear bit 0, set bit 1
  (emit-bpmp-store-lit 14 19)           ; SHRD_SMP_CLR = 1
  (emit-bpmp-store-lit 13 20)           ; SHRD_SMP_SET = 2
  ;; Halt BPMP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 21 22)           ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))                  ; B .

(defun emit-el1-vectors ()
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 16) do
      (let ((slot (+ +vbar-el1+ (* i #x80))))
        (declare (type u64 slot))
        (emit-at slot)
        (emit-imm32 28 +shared+)
        (emit (a64-ldrw 29 28 #x14))
        (emit (a64-addw-imm 29 29 1))
        (emit (a64-strw 29 28 #x14))
        (emit +insn-wfi+))
      (setq i (+ i 1)))))

(defun emit-el3-entry ()
  ;; x20 = +shared+
  (emit-at +tzram+)
  (emit-imm32 20 +shared+)
  ;; HCR_EL2.RW=1 (#x80000000) before ERET to NS EL1h
  (emit-imm32 1 #x80000000)
  (emit (a64-msr-hcr-el2 1))
  (emit-imm32 1 #x501)                  ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 1))
  (emit-imm32 1 #x3C5)                  ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 1))
  (emit-imm32 1 +el1-code+)
  (emit (a64-msr-elr-el3 1))
  (emit +insn-eret+))

(defun emit-el1-code ()
  (emit-at +el1-code+)
  (emit-imm32 1 +vbar-el1+)
  (emit (a64-msr-vbar-el1 1))
  (emit-imm32 1 +sp-el1+)
  (emit (a64-mov-sp 1))
  (emit +insn-daifclr+)                 ; MSR DAIFCLR, #2 (unmask IRQ)
  ;; Send IPC command to BPMP via RES_SEMA
  (emit-imm32 21 +res-sema+)
  (emit-mmio-w32 21 #x10 +ipc-cmd+)     ; SHRD_INBOX = #xB007C0DE
  (emit-mmio-w32 21 #x04 1)             ; SHRD_SMP_SET = 1 (bit 0)
  ;; Poll SHRD_SMP_STA for bit 1
  (emit (a64-ldrw 2 21 #x00))           ; w2 = SHRD_SMP_STA
  (emit #x360FFFE2)                     ; TBZ w2, #1, -4 (back to LDR)
  ;; Read SHRD_OUTBOX, IRAM mailbox, and SHRD_SMP_STA
  (emit (a64-ldrw 2 21 #x20))           ; w2 = SHRD_OUTBOX
  (emit (a64-strw 2 20 #x00))           ; [shared+00] = SHRD_OUTBOX
  (emit-imm32 22 +iram-mbox+)
  (emit (a64-ldrw 2 22 #x00))           ; w2 = IRAM mailbox
  (emit (a64-strw 2 20 #x04))           ; [shared+04] = IRAM mailbox
  (emit (a64-ldrw 2 21 #x00))           ; w2 = SHRD_SMP_STA
  (emit (a64-strw 2 20 #x08))           ; [shared+08] = SHRD_SMP_STA
  ;; Completion marker
  (emit-mmio-w32 20 #x10 +done-mark+)   ; [shared+10] = #xCAFE1290
  (emit +insn-b-self+))

(defun run-test ()
  (soc-reset)
  (emit-bpmp-program)
  (emit-el1-vectors)
  (emit-el3-entry)
  (emit-el1-code)
  ;; Reset BPMP at +iram-code+ (#x40010000); CCPLEX stays in reset until BPMP releases it
  (bpmp-reset +iram-code+)
  ;; Coupled lockstep execution of BPMP (ARM7TDMI) and CCPLEX (AArch64 Core 0)
  (bpmp-run-frame 400)
  (check "CCPLEX completion marker set with zero unexpected EL1 faults"
         (list (r32 (+ +shared+ #x10)) (r32 (+ +shared+ #x14)))
         (list +done-mark+ 0))
  (check "BPMP FLOW_CTLR_RAM_REPAIR completed and COP halted"
         (list (r32 (+ +flow+ #x40)) (flow-cop-halted-p))
         '(3 1))
  (check "RES_SEMA IPC command, reply, and IRAM mailbox matched"
         (list (r32 (+ +res-sema+ #x10))
               (r32 (+ +shared+ #x00))
               (r32 (+ +shared+ #x04))
               (r32 (+ +shared+ #x08)))
         (list +ipc-cmd+ +ipc-reply+ +ipc-reply+ 2))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(run-test)
(format t "nx_ccplex_bpmp_coupled_ipc: all passed~%")
