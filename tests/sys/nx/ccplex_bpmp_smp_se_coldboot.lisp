;;;; ccplex_bpmp_smp_se_coldboot.lisp - Slice 130: Milestone Coupled Live BPMP (ARM7TDMI) +
;;;;   4-Core CCPLEX (AArch64) + SE Keyslot Lock + GICv2 SGI + BPMP IPC Full Cold-Boot Integration:
;;;;   - Stage 1 (BPMP ARM7TDMI in IRAM +iram-code+ = #x40010000): initializes
;;;;     FLOW_CTLR_RAM_REPAIR, powers on Core 0 (CRAIL/C0NC/CE0), sets SB_AA64_RESET_LOW/HIGH
;;;;     to +tzram+ | 1, releases Core 0 via CAR RST_CPUG_CMPLX_CLR, then polls
;;;;     RES_SEMA.SHRD_SMP_STA bit 0 for Core 0's ready handshake.
;;;;   - Stage 2 (CCPLEX Core 0 Secure EL3 at +tzram+ = #x7C010000): loads NIST AES-128 key & IV
;;;;     into SE keyslot 4, locks SE_CRYPTO_KEYTABLE_ACCESS[4] (#x294) to #x7C (sticky check #x7F),
;;;;     runs live SE AES-128-CBC encrypt of a 16-byte NIST boot block in DRAM, configures
;;;;     GICD + GICC (GICC_CTLR=3 in Secure EL3) + SB_AA64_RESET for secondary Cores 1..3,
;;;;     powers on & releases Cores 1..3, sets HCR_EL2.RW=1 (#x80000000), and ERETs to NS EL1h.
;;;;   - Stage 3 (Cores 1..3 EL3 -> NS EL1h): configure banked GICD_IGROUPR0 / GICD_ISENABLER0 /
;;;;     GICC_PMR / GICC_CTLR, atomically increment secondary-ready counter (== 3), and receive
;;;;     Core 0's GICD_SGIR SGI 4 (TargetListFilter=01, all-except-self, NSATT=1) with IAR == 4.
;;;;   - Stage 4 (Coupled Handshake & Verification): Core 0 rings RES_SEMA bit 0 with SE
;;;;     ciphertext word 0 in SHRD_INBOX; BPMP reads SHRD_INBOX, XORs with #xA5A5A5A5, writes
;;;;     reply to SHRD_OUTBOX and IRAM mailbox (#x4001F000), clears bit 0, sets bit 1, and
;;;;     halts via FLOW_CTLR_HALT_COP_EVENTS. Core 0 reads reply, runs live SE AES-128-CBC
;;;;     decrypt via locked keyslot 4 to recover plaintext, and writes completion marker.
;;;;   - All inside a single (bpmp-run-frame ...) lockstep run; zero unexpected EL1 faults,
;;;;     gic-irq == 0 on all 4 cores, and sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-bpmp-smp-se-coldboot
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-bpmp-smp-se-coldboot)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+         #xFFFFFFFF)
(defconstant +iram-code+   #x40010000)
(defconstant +iram-lit+    #x40010800)
(defconstant +iram-mbox+   #x4001F000)
(defconstant +gicd+        #x50041000)
(defconstant +gicc+        #x50042000)
(defconstant +res-sema+    #x60001000)
(defconstant +car+         #x60006000)
(defconstant +flow+        #x60007000)
(defconstant +sb+          #x6000C200)
(defconstant +pmc+         #x7000E400)
(defconstant +se+          #x70012000)
(defconstant +tzram+       #x7C010000)
(defconstant +tzram-sec+   #x7C010400)

;; DRAM layout
(defconstant +el1-core0+   #x80010000)
(defconstant +el1-sec+     #x80010200)
(defconstant +irq-helper+  #x80011000)
(defconstant +vbar-base+   #x80012000)
(defconstant +sp-base+     #x80018000)
(defconstant +shared+      #x80020000)

;; SE DMA buffers (16-byte single AES-128-CBC block)
(defconstant +in-ll-enc+   #x80100000)
(defconstant +out-ll-enc+  #x80100040)
(defconstant +in-ll-dec+   #x80100080)
(defconstant +out-ll-dec+  #x801000C0)
(defconstant +pt-buf+      #x80100200)
(defconstant +ct-buf+      #x80100300)
(defconstant +dec-buf+     #x80100400)

(defconstant +keyslot+     4)
(defconstant +se-kta4+     #x294) ; SE_CRYPTO_KEYTABLE_ACCESS[4] = #x284 + 4*4
(defconstant +sgi-mask+    #x0000FFFF)
(defconstant +sgi-num+     4)
(defconstant +ipc-key+     #xA5A5A5A5)
(defconstant +ipc-reply+   #x090EECD3) ; (logxor #xACAB4976 #xA5A5A5A5)
(defconstant +done-mark+   #xCAFE1300)

(defconstant +cond-eq+     0)
(defconstant +cond-ne+     1)

;; NIST SP 800-38A F.2.1 / FIPS-197 CBC-AES128 (first 16-byte block, LE u32 words)
(defun nist-key () '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defun nist-iv  () '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
(defun nist-pt  () '(#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373))
(defun nist-ct  () '(#xACAB4976 #x46B21981 #x9B8EE9CE #x7D19E912))

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun write-words (pa words)
  (declare (type u64 pa))
  (let ((off 0))
    (declare (type u32 off))
    (dolist (w words)
      (w32 (+ pa off) w)
      (setq off (+ off 4)))))

(defun read-words (pa count)
  (declare (type u64 pa) (type u32 count))
  (let ((res nil) (i count))
    (declare (type u32 i))
    (loop while (> i 0) do
      (setq i (- i 1))
      (setq res (cons (r32 (+ pa (* i 4))) res)))
    res))

(defun se-ll (ll-pa buf-pa size)
  (declare (type u64 ll-pa buf-pa) (type u32 size))
  (w32 ll-pa 0)
  (w32 (+ ll-pa 4) (logand buf-pa #xFFFFFFFF))
  (w32 (+ ll-pa 8) size))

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
(defun a64-mrs-mpidr (rt)
  (declare (type u32 rt))
  (logior #xD53800A0 rt))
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
(defun a64-and-imm3 (rd rn)
  (declare (type u32 rd rn))
  (logior #x12000400 (ash rn 5) rd))
(defun a64-and-imm15 (rd rn)
  (declare (type u32 rd rn))
  (logior #x12000C00 (ash rn 5) rd))
(defun a64-lsl2 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531E7400 (ash rn 5) rd))
(defun a64-lsl11 (rd rn)
  (declare (type u32 rd rn))
  (logior #x53155000 (ash rn 5) rd))
(defun a64-lsl12 (rd rn)
  (declare (type u32 rd rn))
  (logior #x53144C00 (ash rn 5) rd))
(defun a64-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-imm (rd rn i)
  (declare (type u32 rd rn i))
  (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)
  (declare (type u32 rn i))
  (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-ldxr (rt rn)
  (declare (type u32 rt rn))
  (logior #x885F7C00 (ash rn 5) rt))
(defun a64-stxr (rs rt rn)
  (declare (type u32 rs rt rn))
  (logior #x88007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-cbnz (rt off)
  (declare (type u32 rt) (type fixnum off))
  (logior #x35000000 (ash (logand off #x7FFFF) 5) rt))
(defun a64-b (off)
  (declare (type fixnum off))
  (logior #x14000000 (logand off #x3FFFFFF)))
(defun a64-bcond (cond off)
  (declare (type u32 cond) (type fixnum off))
  (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))

(defconstant +insn-isb+     #xD5033FDF)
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

(defun emit-b-to (target)
  (declare (type u64 target))
  (emit (a64-b (ash (- target *emit-pc*) -2))))

(defun patch-bcond-at (addr target cond)
  (declare (type u64 addr target) (type u32 cond))
  (w32 addr (a64-bcond cond (ash (- target addr) -2))))

(defun patch-b-at (addr target)
  (declare (type u64 addr target))
  (w32 addr (a64-b (ash (- target addr) -2))))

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

(defun emit-se-key-w (base-reg slot word val)
  (declare (type u32 base-reg slot word val))
  (emit-mmio-w32 base-reg #x31C (logior (ash slot 4) word))
  (emit-mmio-w32 base-reg #x320 val))

(defun emit-drop-ns-el1h (target-pa)
  (declare (type u64 target-pa))
  (emit-imm32 15 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 15))
  (emit-imm32 15 #x00000501)             ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 15))
  (emit-imm32 15 #x000003C5)             ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 target-pa)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (emit (a64-ldxr val-reg addr-reg))
  (emit (a64-add-imm val-reg val-reg 1))
  (emit (a64-stxr status-reg val-reg addr-reg))
  (emit (a64-cbnz status-reg -3)))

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

;; Stage 1 + Stage 4 (BPMP side): ARM7TDMI in IRAM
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
                       +ipc-key+                        ; 18: XOR key (#xA5A5A5A5)
                       1                                ; 19: semaphore bit 0
                       2                                ; 20: semaphore bit 1
                       (+ +flow+ #x04)                  ; 21: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 22: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800)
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
  ;; Read SE ciphertext word 0 from SHRD_INBOX, XOR with +ipc-key+, write reply
  (emit (arm-ldr 1 0 (* 4 15)))         ; R1 = SHRD_INBOX
  (emit (arm-ldr 2 1 0))                ; R2 = cmd
  (emit (arm-ldr 3 0 (* 4 18)))         ; R3 = #xA5A5A5A5
  (emit (arm-eor 2 2 3))                ; R2 = cmd ^ #xA5A5A5A5
  (emit (arm-ldr 1 0 (* 4 16)))         ; R1 = SHRD_OUTBOX
  (emit (arm-str 2 1 0))                ; *SHRD_OUTBOX = reply
  (emit (arm-ldr 1 0 (* 4 17)))         ; R1 = +iram-mbox+
  (emit (arm-str 2 1 0))                ; *+iram-mbox+ = reply
  ;; Clear bit 0, set bit 1
  (emit-bpmp-store-lit 14 19)           ; SHRD_SMP_CLR = 1
  (emit-bpmp-store-lit 13 20)           ; SHRD_SMP_SET = 2
  ;; Halt BPMP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 21 22)           ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))                  ; B .

;; Stage 2: Core 0 Secure EL3 at +tzram+
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm32 19 +se+)
  (emit-imm32 20 +shared+)
  ;; 1) Load NIST AES-128 key & IV into SE keyslot 4
  (let ((i 0))
    (declare (type u32 i))
    (dolist (w (nist-key))
      (emit-se-key-w 19 +keyslot+ i w)
      (setq i (+ i 1))))
  (let ((i 0))
    (declare (type u32 i))
    (dolist (w (nist-iv))
      (emit-se-key-w 19 +keyslot+ (+ 8 i) w)
      (setq i (+ i 1))))
  ;; 2) Lock SE_CRYPTO_KEYTABLE_ACCESS[4] to #x7C and verify sticky write #x7F
  (emit-mmio-w32 19 +se-kta4+ #x7C)
  (emit (a64-ldrw 2 19 +se-kta4+))
  (emit (a64-strw 2 20 #x30))           ; [shared+30] = #x7C
  (emit-mmio-w32 19 +se-kta4+ #x7F)
  (emit (a64-ldrw 2 19 +se-kta4+))
  (emit (a64-strw 2 20 #x34))           ; [shared+34] = #x7C
  ;; 3) Run live SE AES-128-CBC encrypt of 16-byte boot block using locked keyslot 4
  (emit-mmio-w32 19 #x010 #x1001A)      ; W1C INT_STATUS
  (emit-mmio-w32 19 #x804 #x4)          ; W1C ERR_STATUS
  (emit-mmio-w32 19 #x014 (ash 1 12))   ; ALG_AES 128-bit encrypt, dst=memory
  (emit-mmio-w32 19 #x304 (logior (ash +keyslot+ 24) (ash 1 8) (ash 2 5) (ash 2 1)))
  (emit-mmio-w32 19 #x318 0)            ; 1 block (16 bytes)
  (emit-mmio-w32 19 #x018 +in-ll-enc+)
  (emit-mmio-w32 19 #x024 +out-ll-enc+)
  (emit-mmio-w32 19 #x008 1)            ; START
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x38))           ; [shared+38] = INT_STATUS (#x1A)
  (emit (a64-ldrw 2 19 #x804))
  (emit (a64-strw 2 20 #x3C))           ; [shared+3C] = ERR_STATUS (0)
  ;; 4) Configure GICv2 Distributor and Core 0 CPU interface (Secure EL3: GICC_CTLR=3)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))          ; GICD_CTLR = 3
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x080))          ; GICD_IGROUPR0 = all Group 1 (banked CPU 0)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR = 3 (EnableGrp0|EnableGrp1)
  ;; 5) Stage secondary EL3 reset vector and power on / release Cores 1..3
  (emit-imm32 11 +sb+)
  (emit-imm32 9 +tzram-sec+)
  (emit (a64-strw 9 11 #x30))           ; SB_AA64_RESET_LOW
  (emit-imm32 9 0)
  (emit (a64-strw 9 11 #x34))           ; SB_AA64_RESET_HIGH
  (emit-imm32 12 +pmc+)
  (dolist (part '(9 10 11))
    (emit-imm32 9 (logior #x100 part))
    (emit (a64-strw 9 12 #x30)))        ; PMC_PWRGATE_TOGGLE CE1..CE3
  (emit-imm32 13 +car+)
  (emit-imm32 9 (logior #xE (ash #xE 16)))
  (emit (a64-strw 9 13 #x454))          ; RST_CPUG_CMPLX_CLR cores 1..3
  ;; 6) Drop Core 0 to NS EL1h
  (emit-drop-ns-el1h +el1-core0+))

;; Stage 3: Secondary Cores 1..3 EL3 at +tzram-sec+
(defun emit-sec-el3 ()
  (emit-at +tzram-sec+)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x080))          ; GICD_IGROUPR0 = all Group 1 (banked CPU n)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR = 3 (Secure EL3)
  (emit-drop-ns-el1h +el1-sec+))

;; Per-core EL1 exception vectors: IRQ slot (+0x280) jumps to +irq-helper+,
;; all other slots log an unexpected EL1 fault per core and park in WFI.
(defun emit-vbar-slots ()
  (dotimes (core-id 4)
    (let ((vbar (+ +vbar-base+ (* core-id #x800))))
      (declare (type u64 vbar))
      (dotimes (slot 16)
        (emit-at (+ vbar (* slot #x80)))
        (if (= slot 5) ; +0x280 Current EL SPx IRQ
            (emit-b-to +irq-helper+)
            (progn
              (emit (a64-mrs-mpidr 28))
              (emit (a64-and-imm3 28 28))
              (emit (a64-lsl2 28 28))
              (emit-imm32 29 +shared+)
              (emit (a64-add-reg 28 29 28))
              (emit (a64-ldrw 29 28 #x70))
              (emit (a64-add-imm 29 29 1))
              (emit (a64-strw 29 28 #x70))
              (emit +insn-wfi+)))))))

;; Shared IRQ helper: handles GICv2 SGI 4, exact spurious check == 1023
(defun emit-irq-helper ()
  (emit-at +irq-helper+)
  (let ((b-spurious 0)
        (b-not4 0)
        (b-eoi4 0)
        (lbl-not4 0)
        (lbl-eoi 0)
        (lbl-spurious 0))
    (declare (type u64 b-spurious b-not4 b-eoi4 lbl-not4 lbl-eoi lbl-spurious))
    (emit (a64-mrs-mpidr 8))
    (emit (a64-and-imm3 8 8))           ; w8 = core_id (0..3)
    (emit (a64-lsl2 9 8))               ; w9 = core_id * 4
    (emit-imm32 10 +gicc+)
    (emit (a64-ldrw 11 10 #x00C))       ; w11 = GICC_IAR
    (emit (a64-cmp-imm 11 1023))
    (setq b-spurious *emit-pc*)
    (emit 0)                            ; B.EQ lbl-spurious (spurious 1023 only!)
    (emit (a64-and-imm15 12 11))        ; w12 = SGIINTID
    (emit-imm32 13 +shared+)
    (emit (a64-add-reg 13 13 9))        ; x13 = +shared+ + core_id * 4
    (emit (a64-cmp-imm 12 +sgi-num+))
    (setq b-not4 *emit-pc*)
    (emit 0)                            ; B.NE lbl-not4
    (emit (a64-strw 11 13 #x00))        ; [shared+00+cid*4] = IAR
    (emit (a64-ldrw 14 13 #x10))
    (emit (a64-add-imm 14 14 1))
    (emit (a64-strw 14 13 #x10))        ; [shared+10+cid*4] += 1
    (setq b-eoi4 *emit-pc*)
    (emit 0)                            ; B lbl-eoi
    (setq lbl-not4 *emit-pc*)
    (emit (a64-ldrw 14 13 #x20))
    (emit (a64-add-imm 14 14 1))
    (emit (a64-strw 14 13 #x20))        ; unexpected IRQ/SGI
    (setq lbl-eoi *emit-pc*)
    (emit (a64-strw 11 10 #x010))       ; GICC_EOIR
    (setq lbl-spurious *emit-pc*)
    (emit +insn-eret+)
    (patch-bcond-at b-spurious lbl-spurious +cond-eq+)
    (patch-bcond-at b-not4 lbl-not4 +cond-ne+)
    (patch-b-at b-eoi4 lbl-eoi)))

;; Stage 3 (NS EL1h): Secondary Cores 1..3
(defun emit-sec-el1 ()
  (emit-at +el1-sec+)
  (emit (a64-mrs-mpidr 0))
  (emit (a64-and-imm3 1 0))             ; w1 = core_id (1..3)
  (emit (a64-lsl11 4 1))
  (emit-imm32 15 +vbar-base+)
  (emit (a64-add-reg 15 15 4))
  (emit (a64-msr-vbar-el1 15))
  (emit (a64-lsl12 4 1))
  (emit-imm32 15 +sp-base+)
  (emit (a64-add-reg 15 15 4))
  (emit (a64-mov-sp 15))
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR = 1 (Group 1)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 +sgi-mask+)
  (emit (a64-strw 9 10 #x100))          ; GICD_ISENABLER0 (banked CPU n)
  (emit +insn-daifclr+)                 ; MSR DAIFCLR, #2
  ;; Signal secondary ready (+0x80) and wait for SGI 4
  (emit-imm32 5 (+ +shared+ #x80))
  (emit-atomic-inc 5 6 7)
  (emit +insn-b-self+))

;; Stage 4 (NS EL1h): Core 0 SGI 4 broadcast + RES_SEMA IPC + SE decrypt verify
(defun emit-core0-el1 ()
  (emit-at +el1-core0+)
  (emit-imm32 19 +se+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-sema+)
  (emit-imm32 23 +gicd+)
  (emit-imm32 24 +gicc+)
  ;; Install Core 0 VBAR_EL1 and SP_EL1
  (emit-imm32 15 +vbar-base+)
  (emit (a64-msr-vbar-el1 15))
  (emit-imm32 15 +sp-base+)
  (emit (a64-mov-sp 15))
  ;; Enable Core 0 GIC-400 CPU interface and banked SGIs 0..15
  (emit-mmio-w32 24 #x004 #xFF)         ; GICC_PMR = 0xFF
  (emit-mmio-w32 24 #x000 1)            ; GICC_CTLR = 1 (Group 1)
  (emit-mmio-w32 23 #x100 +sgi-mask+)   ; GICD_ISENABLER0
  (emit +insn-daifclr+)                 ; MSR DAIFCLR, #2
  ;; Wait until all 3 secondary cores are ready (+0x80 == 3)
  (emit (a64-ldrw 6 20 #x80))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond +cond-ne+ -2))
  ;; Send SGI 4 all-except-self (TargetListFilter=01, NSATT=1)
  (emit-mmio-w32 23 #xF00 (logior (ash 1 24) (ash 1 15) +sgi-num+))
  ;; Ring BPMP via RES_SEMA bit 0 with SE ciphertext word 0 in SHRD_INBOX
  (emit-imm32 22 +ct-buf+)
  (emit (a64-ldrw 2 22 0))              ; w2 = ct[0] (#xACAB4976)
  (emit (a64-strw 2 20 #x90))           ; [shared+90] = ct[0]
  (emit (a64-strw 2 21 #x10))           ; SHRD_INBOX = ct[0]
  (emit-mmio-w32 21 #x04 1)             ; SHRD_SMP_SET = 1 (bit 0)
  ;; Poll SHRD_SMP_STA for bit 1
  (emit (a64-ldrw 2 21 #x00))           ; w2 = SHRD_SMP_STA
  (emit #x360FFFE2)                     ; TBZ w2, #1, -4
  ;; Read SHRD_OUTBOX, IRAM mailbox, and SHRD_SMP_STA
  (emit (a64-ldrw 2 21 #x20))
  (emit (a64-strw 2 20 #x40))           ; [shared+40] = SHRD_OUTBOX
  (emit-imm32 22 +iram-mbox+)
  (emit (a64-ldrw 2 22 #x00))
  (emit (a64-strw 2 20 #x44))           ; [shared+44] = IRAM mailbox
  (emit (a64-ldrw 2 21 #x00))
  (emit (a64-strw 2 20 #x48))           ; [shared+48] = SHRD_SMP_STA
  ;; Decrypt 16-byte ciphertext via locked SE keyslot 4 -> +dec-buf+
  (emit-mmio-w32 19 #x010 #x1001A)      ; W1C INT_STATUS
  (emit-mmio-w32 19 #x804 #x4)          ; W1C ERR_STATUS
  (emit-mmio-w32 19 #x014 (ash 1 8))    ; ALG_AES 128-bit decrypt, dst=memory
  (emit-mmio-w32 19 #x304 (logior (ash +keyslot+ 24) (ash 3 5) (ash 3 1)))
  (emit-mmio-w32 19 #x318 0)            ; 1 block (16 bytes)
  (emit-mmio-w32 19 #x018 +in-ll-dec+)
  (emit-mmio-w32 19 #x024 +out-ll-dec+)
  (emit-mmio-w32 19 #x008 1)            ; START
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x50))           ; [shared+50] = INT_STATUS (#x1A)
  (emit (a64-ldrw 2 19 #x804))
  (emit (a64-strw 2 20 #x54))           ; [shared+54] = ERR_STATUS (0)
  ;; Completion marker and park
  (emit-mmio-w32 20 #x60 +done-mark+)
  (emit +insn-b-self+))

(defun run-test ()
  (soc-reset)
  ;; Clear shared DRAM state (64 words)
  (dotimes (i 64)
    (w32 (+ +shared+ (* i 4)) 0))
  ;; Seed NIST plaintext and SE DMA linked lists in DRAM
  (write-words +pt-buf+ (nist-pt))
  (se-ll +in-ll-enc+  +pt-buf+  16)
  (se-ll +out-ll-enc+ +ct-buf+  16)
  (se-ll +in-ll-dec+  +ct-buf+  16)
  (se-ll +out-ll-dec+ +dec-buf+ 16)
  ;; Emit BPMP and 4-core CCPLEX programs
  (emit-bpmp-program)
  (emit-core0-el3)
  (emit-sec-el3)
  (emit-vbar-slots)
  (emit-irq-helper)
  (emit-sec-el1)
  (emit-core0-el1)
  ;; Reset BPMP at +iram-code+; CCPLEX stays in reset until BPMP releases Core 0
  (bpmp-reset +iram-code+)
  ;; Single lockstep coupled run: BPMP + CCPLEX Cores 0..3 + SE + GICv2 + RES_SEMA + FLOW_CTLR
  (bpmp-run-frame 1500)
  (check "all 4 cores online in NS EL1h and secondary ready == 3"
         (list (loop for n below 4 collect (sys.nx.ccplex::a64-el (aref sys.nx.ccplex::*ccplex* n)))
               (r32 (+ +shared+ #x80)))
         '((1 1 1 1) 3))
  (check "SGI 4 (filter=01) delivered to cores 1..3 with IAR == 4"
         (list (loop for n below 4 collect (r32 (+ +shared+ #x10 (* n 4))))
               (loop for n below 4 collect (r32 (+ +shared+ #x00 (* n 4))))
               (loop for n below 4 collect (r32 (+ +shared+ #x20 (* n 4)))))
         '((0 1 1 1) (0 4 4 4) (0 0 0 0)))
  (check "SE keyslot 4 sticky lock #x7C and AES-128-CBC encrypt/decrypt NIST match"
         (list (r32 (+ +shared+ #x30))
               (r32 (+ +shared+ #x34))
               (r32 (+ +shared+ #x38))
               (r32 (+ +shared+ #x3C))
               (r32 (+ +shared+ #x50))
               (r32 (+ +shared+ #x54))
               (read-words +ct-buf+ 4)
               (read-words +dec-buf+ 4))
         (list #x7C #x7C #x1A 0 #x1A 0 (nist-ct) (nist-pt)))
  (check "BPMP RES_SEMA IPC reply, IRAM mailbox, RAM_REPAIR, and COP halt matched"
         (list (r32 (+ +res-sema+ #x10))
               (r32 (+ +shared+ #x90))
               (r32 (+ +shared+ #x40))
               (r32 (+ +shared+ #x44))
               (r32 (+ +shared+ #x48))
               (r32 (+ +flow+ #x40))
               (flow-cop-halted-p))
         (list (car (nist-ct)) (car (nist-ct)) +ipc-reply+ +ipc-reply+ 2 3 1))
  (check "completion marker set, gic-irq == 0, and zero unexpected EL1 faults"
         (list (r32 (+ +shared+ #x60))
               (loop for n below 4 collect (dev.irq.gic:gic-irq sys.nx.soc::*gic* n))
               (loop for n below 4 collect (r32 (+ +shared+ #x70 (* n 4)))))
         (list +done-mark+ '(0 0 0 0) '(0 0 0 0)))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(run-test)
(format t "nx_ccplex_bpmp_smp_se_coldboot: all passed~%")
