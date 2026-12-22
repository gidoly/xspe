;;;; live_native_firm_cro_wx_pabt_port_session_batch121.lisp - 3DS (CTR) LLE Batch 121:
;;;;   Live NATIVE_FIRM W^X CRO/RO Dynamic Code-Module Loader (XN=1 PABT Recovery ->
;;;;   SVC #0x01 ControlMemory RW+XN -> RO+X + Live BLX Execution of Dynamically Loaded
;;;;   ARM Code) + SVC #0x2D ConnectToPort / SVC #0x23 CloseHandle Session Table +
;;;;   ARM9 Process9 Hardware SHA-256 Module Verification:
;;;;   1) ARM11 CRO W^X Dynamic Module Page (VA #x00102000 -> PA #x20014000, RW + XN=1):
;;;;      - Initial L2 4 KiB Small Page PTE is #x20014033 (AP=3 User+Kernel RW, XN=1).
;;;;      - Userland (#x10) writes a live 3-instruction ARM function directly into #x00102000:
;;;;          ADD r0, r0, r1    (#xE0800001)
;;;;          EOR r0, r0, #0x79 (#xE2200079)
;;;;          BX  lr            (#xE12FFF1E)
;;;;        plus module tag "CRO0" (#x304F5243) at +0x0C (64-byte zero-padded CRO page).
;;;;   2) Step A - Live W^X XN=1 Prefetch Abort (PABT) Trap & Clean Userland Recovery:
;;;;      - Userland calls BLX #x00102000 with r0=#x1200, r1=#x0021 while XN=1.
;;;;      - Triggers live ARM11 HIVECS PABT (+0x0C): IFSR=#x0000000F (Page Permission Fault),
;;;;        faulting VA (LR_abt - 4) == #x00102000, SPSR_abt == #x000000D0, mode == #x17.
;;;;      - PABT handler logs fault, reads LR_usr via System mode (#xDF), restores LR_abt =
;;;;        LR_usr (post-BLX PC), and returns cleanly to User mode (#x10) via MOVS pc, lr.
;;;;      - Userland verifies r0 is still #x1200 (CRO code did not execute while XN=1).
;;;;   3) Step B - SVC #0x2D ConnectToPort ("ro:0") -> SVC #0x32 Process9 SHA-256 ->
;;;;      SVC #0x01 ControlMemory (RO + X):
;;;;      - Userland calls SVC #0x2D with "ro:0" -> kernel allocates session handle #x00010001.
;;;;      - Userland sends CRO verification request via SVC #0x32 -> PXI11->9 (IRQ9 #12, #xC1).
;;;;      - ARM9 Process9 hashes the 64-byte CRO page at PA #x20014000 via hardware SHA-256
;;;;        (#x1000A000, mode 0, IRQ9 #21), verifies all 8 words H0..H7 on-CPU, and replies
;;;;        with H0 (#xC696FA12) over PXI9->11 (GIC SPI #x50, #x91).
;;;;      - Userland calls SVC #0x01 (OP_PROT=4) to re-protect #x00102000 to User-RO + X
;;;;        (AP=2, XN=0 -> #x20014022) + TLBIALL + ICIALLU + DSB + ISB (IMB).
;;;;   4) Step C - Live BLX Execution of Dynamically Written CRO Code + SVC #0x23 CloseHandle:
;;;;      - Userland calls BLX #x00102000 with r0=#x1200, r1=#x0021 -> executes live and
;;;;        returns (#x1221 ^ #x79) = #x1258 with zero second PABT (pabt_count stays 1).
;;;;      - Userland closes handle #x00010001 via SVC #0x23 (CloseHandle -> 0) and verifies
;;;;        post-close SVC #0x32 returns ERR_INVALID_HANDLE (#xD8E007F7).
;;;;      - ARM11 parks in User mode #x10, ARM9 parks in SVC mode #x13, *lle-fault* == 0,
;;;;        arm-irq-line == 0, IRQ9_IF == 0, GICC_IAR == 1023, *lle-unmapped* == u0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit*)
         (type u8 *emit-arm9*))
(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)
(defparameter *emit-arm9* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-core-id (id core)
  (declare (type u32 id) (type u8 core))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8))
         (tmask (ash 1 core)))
    (declare (type u32 word bit tw tb tmask))
    (setq *bus-master* (arm11-core-master core))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (when (>= id 32)
      (lle-write32 0 (+ #x17E01800 tw)
                   (logior (lle-read32 0 (+ #x17E01800 tw)) (ash tmask tb))))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1)
    (setq *bus-master* 0))
  nil)

;;; ---- A32 Emitters --------------------------------------------------------

(defun emit-w (word)
  (declare (type u32 word))
  (lle-phys-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let* ((l64 *emit-lit*)
         (p64 (+ *emit-pc* 8))
         (off (- l64 p64)))
    (declare (type s64 l64 p64 off))
    (when (or (< off 0) (> off #xFFF))
      (error "emit-lit offset out of range"))
    (lle-phys-write32 *emit-arm9* *emit-lit* val)
    (setq *emit-lit* (+ *emit-lit* 4))
    (emit-w (logior #xE59F0000 (ash (logand rd #xF) 12) (logand off #xFFF))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-mov-reg (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE1A00000 (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-mov-lsr (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00020
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE0800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE3800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (emit-w (logior #xE1500000 (ash (logand rn #xF) 16) (logand rm #xF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-branch (cond-hi target)
  (declare (type u32 cond-hi target))
  (let* ((t64 target)
         (p64 (+ *emit-pc* 8))
         (delta (- t64 p64))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s64 t64 p64 delta) (type u32 imm24))
    (emit-w (logior cond-hi imm24)))
  nil)

(defun emit-b (target)
  (declare (type u32 target))
  (emit-branch #xEA000000 target))

(defun emit-beq (target)
  (declare (type u32 target))
  (emit-branch #x0A000000 target))

(defun emit-bne (target)
  (declare (type u32 target))
  (emit-branch #x1A000000 target))

(defun emit-bx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF10 (logand rm #xF)))
  nil)

(defun emit-blx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF30 (logand rm #xF)))
  nil)

(defun emit-swi (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #xFFFFFF)))
  nil)

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-mrs-spsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE14F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF)))
  nil)

(defun emit-msr-cpsr-f-zero ()
  (emit-w #xE328F000)
  nil)

(defun emit-mcr-p15 (rd crn crm op2)
  (declare (type u32 rd crn crm op2))
  (emit-w (logior #xEE000F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand op2 #x7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-mrc-p15 (rd crn crm op2)
  (declare (type u32 rd crn crm op2))
  (emit-w (logior #xEE100F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand op2 #x7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-wfi ()
  ;; MCR p15, 0, r0, c7, c0, 4 (Wait For Interrupt on ARM11 and ARM946E-S)
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun emit-chk-reg (reg exp-val)
  "XOR REG against EXP-VAL into r1 and OR into mismatch accumulator r8 (clobbers r0, r1)."
  (declare (type u32 reg exp-val))
  (emit-lit 0 exp-val)
  (emit-eor 1 reg 0)
  (emit-orr 8 8 1)
  nil)

;;; ---- Main Batch 121 Live Execution Test ----------------------------------

(defun test-live-native-firm-cro-wx-pabt-port-session-batch121 ()
  (lle-reset)
  (let ((u0              *lle-unmapped*)
        (insns11-0       *lle-insns*)
        (insns9-0        *lle-arm9-insns*)
        ;; VMSA L1/L2 page tables in FCRAM (16 KiB aligned TTBR0)
        (ttbr0-a         #x20000000)        ; Core 0 Process A (ASID=1)
        (l2-vec          #x20008000)        ; Shared HIVECS L2 table
        (l2-a            #x20009000)        ; Process A L2 table for VA #x00100000..#x001FFFFF
        (sha-out         #x2000B300)        ; 8-word SHA-256 digest H0..H7 from Process9
        ;; Physical backing page & VA for dynamic W^X CRO code module
        (cro-pa          #x20014000)        ; PA backing VA #x00102000
        (cro-va          #x00102000)        ; Starts RW + XN=1 (#x20014033) -> RO + X (#x20014022)
        (ctx-a           #x00010001)        ; CONTEXTIDR: PROCID=0x000100, ASID=1
        ;; Dynamically written 3-instruction ARM CRO function + tag
        (cro-insn0       #xE0800001)        ; ADD r0, r0, r1
        (cro-insn1       #xE2200079)        ; EOR r0, r0, #0x79
        (cro-insn2       #xE12FFF1E)        ; BX  lr
        (cro-tag         #x304F5243)        ; "CRO0"
        (cro-arg0        #x00001200)
        (cro-arg1        #x00000021)
        (cro-exp         #x00001258)        ; (#x1200 + #x0021) ^ #x79 = #x1258
        ;; Port / Session constants
        (port-ro0        #x303A6F72)        ; "ro:0" (LE ASCII)
        (ro-handle       #x00010001)
        (err-inv-handle  #xD8E007F7)
        ;; Python-verified SHA-256 of 64-byte CRO page at PA #x20014000:
        ;;   <4I (0xE0800001, 0xE2200079, 0xE12FFF1E, 0x304F5243) + 48 zero bytes
        (sha-h0          #xC696FA12)
        (sha-h1          #x263603D9)
        (sha-h2          #xEDFA4470)
        (sha-h3          #xE6C4B0CE)
        (sha-h4          #x376B349E)
        (sha-h5          #x513FC9A6)
        (sha-h6          #x9666810C)
        (sha-h7          #xAD936387)
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern        #x1FF80000)        ; NATIVE_FIRM kernel init
        (a11-user0       #x1FF81000)        ; Process A userland (mode #x10)
        (kern-log        #x1FF82000)        ; Kernel SVC + PABT telemetry log
        (sess-tab        #x1FF82200)        ; Kernel session handle table
        (user0-log       #x1FF82400)        ; Userland telemetry log
        (tls-a           #x1FF83000)        ; Core 0 TPIDRURO TLS base (IPC cmdbuf at +0x80)
        (usr-sp0         #x1FF83800)        ; Core 0 SP_usr
        (svc-sp0         #x1FFF0800)        ; Core 0 SP_svc
        (abt-sp0         #x1FFF1000)        ; Core 0 SP_abt
        (hivecs-pa       #x1FFF4000)        ; PA backing HIVECS VA #xFFFF0000 (AP=1)
        ;; ARM946E-S Process9 layout
        (p9-entry        #x08000000)
        (p9-log          #x08001000)
        ;; Assembly-time trackers
        (pabt-ret-pc     0)
        (a11-park0       0)
        (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0-a l2-vec l2-a sha-out cro-pa cro-va ctx-a
                   cro-insn0 cro-insn1 cro-insn2 cro-tag cro-arg0 cro-arg1 cro-exp
                   port-ro0 ro-handle err-inv-handle
                   sha-h0 sha-h1 sha-h2 sha-h3 sha-h4 sha-h5 sha-h6 sha-h7
                   a11-kern a11-user0 kern-log sess-tab user0-log tls-a
                   usr-sp0 svc-sp0 abt-sp0 hivecs-pa p9-entry p9-log
                   pabt-ret-pc a11-park0 a9-park))

    ;; 1) Enable GIC SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id #x50 0)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11, #21 = SHA1) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, CRO backing page, SHA output, session table, TLS, and logs
    (lle-zero-range ttbr0-a #xC000)
    (lle-zero-range cro-pa #x1000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ sess-tab (* i 4)) 0)
      (lle-phys-write32 0 (+ user0-log (* i 4)) 0)
      (lle-phys-write32 0 (+ tls-a (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log (* i 4)) 0))

    ;; 4) Build ARM11 VMSA L1/L2 Page Tables for Process A (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC): AP=1 Kernel-only
    ;;    - #xFFF -> l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    ;;    - #x001 -> l2-a   -> entry #x02: VA #x00102000 -> PA #x20014000 (AP=3 RW + XN=1: #x33)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0-a (ash #x001 2)) (logior l2-a 1))

    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))
    (lle-phys-write32 0 (+ l2-a   (ash #x02 2)) (logior cro-pa #x33))

    ;; 5) Assemble NATIVE_FIRM ARM11 HIVECS (PABT + SVC #0x01/#0x2D/#0x23/#0x32) at PA #x1FFF4000
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #x600))
    (setq *emit-pc* (+ hivecs-pa #x08)) (emit-b (+ hivecs-pa #x0C0)) ; SVC  -> #xFFFF00C0
    (setq *emit-pc* (+ hivecs-pa #x0C)) (emit-b (+ hivecs-pa #x040)) ; PABT -> #xFFFF0040

    ;; 5a) PABT Handler at PA #x1FFF4040 (VA #xFFFF0040):
    ;;     Logs IFSR, faulting VA (LR_abt - 4), SPSR_abt, LR_abt, Abort mode (#x17),
    ;;     reads LR_usr via System mode (#xDF), restores LR_abt = LR_usr, returns via MOVS pc, lr.
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D003F)                     ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 1)                  ; r0 = IFSR (#x0000000F Page Perm Fault)
    (emit-sub-imm 1 14 4)                   ; r1 = faulting VA (LR_abt - 4 = #x00102000)
    (emit-mrs-spsr 2)                       ; r2 = SPSR_abt (#x000000D0)
    (emit-lit 3 kern-log)
    (emit-ldr 4 3 #x20)
    (emit-add-imm 4 4 1)
    (emit-str 4 3 #x20)                     ; kern-log[0x20] = pabt_count (1)
    (emit-str 0 3 #x24)                     ; kern-log[0x24] = IFSR (#x0000000F)
    (emit-str 1 3 #x28)                     ; kern-log[0x28] = faulting VA / IFAR (#x00102000)
    (emit-str 2 3 #x2C)                     ; kern-log[0x2C] = SPSR_abt (#x000000D0)
    (emit-str 14 3 #x30)                    ; kern-log[0x30] = LR_abt (#x00102004)
    (emit-mrs-cpsr 4)
    (emit-and-imm 4 4 #x1F)
    (emit-str 4 3 #x34)                     ; kern-log[0x34] = #x17 (Abort mode)
    ;; Read LR_usr via System mode (#xDF) without disturbing SPSR_abt
    (emit-msr-cpsr-c #xDF)                  ; System mode (shares r14 with User mode)
    (emit-mov-reg 4 14)                     ; r4 = LR_usr (post-BLX return PC)
    (emit-msr-cpsr-c #xD7)                  ; Back to Abort mode (SPSR_abt intact!)
    (emit-str 4 3 #x38)                     ; kern-log[0x38] = LR_usr (pabt-ret-pc)
    (emit-mov-reg 14 4)                     ; LR_abt = LR_usr
    (emit-w #xE8BD003F)                     ; LDMFD sp!, {r0-r5}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr -> User mode #x10 at pabt-ret-pc
    (when (> *emit-pc* (+ hivecs-pa #x0C0))
      (error "PABT handler overflow"))

    ;; 5b) SVC Dispatcher at PA #x1FFF40C0 (VA #xFFFF00C0):
    (setq *emit-pc* (+ hivecs-pa #x0C0))
    (emit-w #xE92D4FFE)                     ; STMFD sp!, {r1-r11, lr} (saved r1 at [sp, #0])
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrs-spsr 5)                       ; r5 = SPSR_svc
    (emit-mrs-cpsr 6)
    (emit-and-imm 6 6 #x1F)                 ; r6 = #x13 (SVC mode)
    (emit-mrc-p15 7 13 0 3)                 ; r7 = TPIDRURO
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x01)
    (emit-beq (+ hivecs-pa #x140))          ; SVC #0x01 -> ControlMemory
    (emit-cmp-imm 4 #x2D)
    (emit-beq (+ hivecs-pa #x1E0))          ; SVC #0x2D -> ConnectToPort
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x280))          ; SVC #0x23 -> CloseHandle
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x300))          ; SVC #0x32 -> SendSyncRequest
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x140))
      (error "SVC dispatcher overflow"))

    ;; 5c) SVC #0x01 (ControlMemory OP_PROT=4: RW+XN -> RO+X) at PA #x1FFF4140:
    ;;     r0 = op (4=OP_PROT), r1 = VA (#x00102000), r3 = perm (#x05 R|X)
    (setq *emit-pc* (+ hivecs-pa #x140))
    (emit-ldr 9 11 #x00)
    (emit-add-imm 9 9 1)
    (emit-str 9 11 #x00)                    ; kern-log[0x00] = svc01_count (1)
    (emit-and-imm 5 5 #x1F)
    (emit-str 5 11 #x04)                    ; kern-log[0x04] = SPSR_svc mode (#x10)
    (emit-str 6 11 #x08)                    ; kern-log[0x08] = CPSR mode (#x13)
    (emit-mrc-p15 9 13 0 1)                 ; r9 = CONTEXTIDR (#x00010001)
    (emit-str 9 11 #x0C)                    ; kern-log[0x0C] = CONTEXTIDR
    ;; Compute &l2-a[(VA >> 12) & #xFF] into r8
    (emit-mov-lsr 9 1 12)
    (emit-and-imm 9 9 #xFF)
    (emit-lit 8 l2-a)
    (emit-add-lsl 8 8 9 2)                  ; r8 = &l2-a[2] (#x20009008)
    (emit-ldr 9 8 0)                        ; r9 = old PTE (#x20014033: RW + XN=1)
    (emit-str 9 11 #x10)                    ; kern-log[0x10] = pre-prot PTE (#x20014033)
    (emit-lit 4 #xFFFFF000)
    (emit-and-reg 9 9 4)
    (emit-orr-imm 9 9 #x22)                 ; r9 = PA | #x22 (AP=2 User-RO + XN=0 Executable)
    (emit-str 9 8 0)                        ; patch l2-a[2] -> #x20014022
    (emit-str 9 11 #x14)                    ; kern-log[0x14] = post-prot PTE (#x20014022)
    ;; TLBIALL + ICIALLU + DSB + ISB (IMB)
    (emit-mov 9 0)
    (emit-mcr-p15 9 8 7 0)                  ; TLBIALL
    (emit-mcr-p15 9 7 5 0)                  ; ICIALLU
    (emit-mcr-p15 9 7 10 4)                 ; DSB
    (emit-mcr-p15 9 7 5 4)                  ; ISB / IMB
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1E0))
      (error "SVC #0x01 handler overflow"))

    ;; 5d) SVC #0x2D (ConnectToPort "ro:0") at PA #x1FFF41E0:
    ;;     r1 = port_name_ptr -> returns r0 = 0, r1 = session handle (#x00010001)
    (setq *emit-pc* (+ hivecs-pa #x1E0))
    (emit-ldr 2 1 0)                        ; r2 = port_name[0..3] ("ro:0")
    (emit-ldr 3 1 4)                        ; r3 = port_name[4..7] (0)
    (emit-lit 8 port-ro0)
    (emit-cmp-reg 2 8)
    (emit-bne (+ hivecs-pa #x260))          ; port mismatch -> ERR_INVALID_HANDLE
    (emit-cmp-imm 3 0)
    (emit-bne (+ hivecs-pa #x260))
    (emit-lit 8 sess-tab)
    (emit-lit 9 ro-handle)                  ; r9 = #x00010001
    (emit-str 9 8 #x00)                     ; sess-tab[0x00] = handle (#x00010001)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; sess-tab[0x04] = state (1 = open)
    (emit-str 2 8 #x08)                     ; sess-tab[0x08] = "ro:0"
    (emit-ldr 3 11 #x40)
    (emit-add-imm 3 3 1)
    (emit-str 3 11 #x40)                    ; kern-log[0x40] = connect_count (1)
    (emit-str 9 11 #x44)                    ; kern-log[0x44] = ro-handle (#x00010001)
    (emit-str 2 11 #x48)                    ; kern-log[0x48] = "ro:0" (#x303A6F72)
    (emit-str 9 13 0)                       ; write handle into saved r1 on SP_svc!
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)                     ; restores r1 = #x00010001
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x260))
      (error "SVC #0x2D success path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x260))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x280))
      (error "SVC #0x2D handler overflow"))

    ;; 5e) SVC #0x23 (CloseHandle) at PA #x1FFF4280:
    ;;     r0 = handle (#x00010001) -> clears session slot, returns r0 = 0
    (setq *emit-pc* (+ hivecs-pa #x280))
    (emit-lit 8 sess-tab)
    (emit-ldr 2 8 #x04)                     ; state
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x2E0))
    (emit-ldr 3 8 #x00)                     ; open handle
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x2E0))
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; clear handle -> 0
    (emit-str 2 8 #x04)                     ; clear state  -> 0 (closed)
    (emit-ldr 3 11 #x4C)
    (emit-add-imm 3 3 1)
    (emit-str 3 11 #x4C)                    ; kern-log[0x4C] = close_count (1)
    (emit-str 0 11 #x50)                    ; kern-log[0x50] = closed handle (#x00010001)
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x2E0))
      (error "SVC #0x23 success path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x2E0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x300))
      (error "SVC #0x23 handler overflow"))

    ;; 5f) SVC #0x32 (SendSyncRequest -> ARM9 Process9 SHA-256) at PA #x1FFF4300:
    (setq *emit-pc* (+ hivecs-pa #x300))
    ;; Validate open handle in sess-tab
    (emit-lit 8 sess-tab)
    (emit-ldr 2 8 #x04)                     ; state == 1?
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x3F0))
    (emit-ldr 3 8 #x00)                     ; handle == r0?
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x3F0))
    ;; Valid open "ro:0" session -> forward (header, cro-pa, 64) over PXI11->9
    (emit-str 4 11 #x58)                    ; kern-log[0x58] = #x32
    (emit-str 0 11 #x5C)                    ; kern-log[0x5C] = handle (#x00010001)
    (emit-ldr 2 7 #x80)                     ; cmdbuf[0] = #x00010080
    (emit-ldr 3 7 #x84)                     ; cmdbuf[1] = cro-pa (#x20014000)
    (emit-ldr 9 7 #x88)                     ; cmdbuf[2] = 64
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-str 2 4 #x08)                     ; PXI_SEND11 word 0 = #x00010080
    (emit-str 3 4 #x08)                     ; PXI_SEND11 word 1 = #x20014000
    (emit-str 9 4 #x08)                     ; PXI_SEND11 word 2 = 64
    (emit-lit 1 #xA000C100)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xC1
    (emit-str 1 4 #x00)                     ; PXI_SYNC11 -> wakes ARM9 Process9
    ;; Wait in WFI for ARM9 Process9 SHA-256 reply (PXI_SYNC9 -> GIC SPI #x50)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x91
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x91
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11 word 0 = Process9 result (0)
    (emit-ldr 9 4 #x0C)                     ; PXI_RECV11 word 1 = SHA-256 H0 (#xC696FA12)
    (emit-str 8 11 #x68)                    ; kern-log[0x68] = result (0)
    (emit-str 9 11 #x6C)                    ; kern-log[0x6C] = SHA-256 H0 (#xC696FA12)
    ;; Write reply into userland TLS cmdbuf ([r7 + #x80..#x88])
    (emit-lit 1 #x000100C0)
    (emit-str 1 7 #x80)                     ; cmdbuf[0] = #x000100C0
    (emit-str 8 7 #x84)                     ; cmdbuf[1] = result (0)
    (emit-str 9 7 #x88)                     ; cmdbuf[2] = SHA-256 H0 (#xC696FA12)
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User Mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x3F0))
      (error "SVC #0x32 open path overflow"))
    ;; Invalid / closed handle path at PA #x1FFF43F0
    (setq *emit-pc* (+ hivecs-pa #x3F0))
    (emit-ldr 3 11 #x54)
    (emit-add-imm 3 3 1)
    (emit-str 3 11 #x54)                    ; kern-log[0x54] = invalid_handle_count (1)
    (emit-lit 0 err-inv-handle)             ; r0 = #xD8E007F7
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x600))
      (error "SVC #0x32 handler overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS literal pool overflow"))

    ;; 6) Assemble NATIVE_FIRM ARM11 Kernel Init at #x1FF80000 (literal pool #x1FF80300)
    (setq *emit-arm9* 0 *emit-pc* a11-kern *emit-lit* (+ a11-kern #x300))
    (emit-lit 13 svc-sp0)                   ; SP_svc = #x1FFF0800
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)                  ; TTBCR = 0
    (emit-lit 0 ttbr0-a)
    (emit-mcr-p15 0 2 0 0)                  ; TTBR0 = #x20000000
    (emit-lit 0 ctx-a)
    (emit-mcr-p15 0 13 0 1)                 ; CONTEXTIDR = #x00010001 (ASID=1)
    (emit-mov 0 1)
    (emit-mcr-p15 0 3 0 0)                  ; DACR = 1 (Dom0=Client)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)                  ; TLBIALL
    (emit-lit 0 #x00052079)                 ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)
    (emit-lit 0 tls-a)
    (emit-mcr-p15 0 13 0 3)                 ; TPIDRURO = #x1FF83000
    ;; Enable PXI11 FIFO + PXI_SYNC11 IRQ_EN on Core 0
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)
    (emit-lit 0 #x80000000) (emit-str 0 4 #x00)
    ;; Drop Core 0 to User Mode (#xD0) -> a11-user0
    (emit-lit 1 a11-user0)
    (emit-msr-cpsr-c #xD0)
    (emit-lit 13 usr-sp0)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x300))
      (error "Kernel init overflow"))

    ;; 7) Assemble Process A Userland (Core 0, Mode #x10) at #x1FF81000 (literal pool #x1FF81400)
    (setq *emit-arm9* 0 *emit-pc* a11-user0 *emit-lit* (+ a11-user0 #x400))
    (emit-mov 8 0)                          ; r8 = Userland on-CPU mismatch accumulator
    (emit-lit 11 user0-log)                 ; r11 = user0-log (#x1FF82400)
    ;; Verify User Mode (#x10) and TLS (TPIDRURO == #x1FF83000)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x00)                    ; user0-log[0x00] = #x10
    (emit-chk-reg 2 #x10)
    (emit-mrc-p15 7 13 0 3)                 ; r7 = TPIDRURO (#x1FF83000)
    (emit-str 7 11 #x04)                    ; user0-log[0x04] = #x1FF83000
    (emit-chk-reg 7 tls-a)

    ;; Write live 3-instruction ARM CRO function into VA #x00102000 (starts RW + XN=1)
    (emit-lit 4 cro-va)
    (emit-lit 2 cro-insn0) (emit-str 2 4 #x00) ; ADD r0, r0, r1
    (emit-lit 2 cro-insn1) (emit-str 2 4 #x04) ; EOR r0, r0, #0x79
    (emit-lit 2 cro-insn2) (emit-str 2 4 #x08) ; BX  lr
    (emit-lit 2 cro-tag)   (emit-str 2 4 #x0C) ; "CRO0"
    (emit-ldr 2 4 #x00)
    (emit-str 2 11 #x08)                    ; user0-log[0x08] = #xE0800001
    (emit-chk-reg 2 cro-insn0)

    ;; Step A: Attempt BLX #x00102000 while XN=1 -> traps to HIVECS PABT -> returns to pabt-ret-pc!
    (emit-lit 4 cro-va)
    (emit-lit 0 cro-arg0)                   ; r0 = #x1200
    (emit-mov 1 cro-arg1)                   ; r1 = #x0021
    (emit-msr-cpsr-f-zero)                  ; deterministic SPSR_abt == #x000000D0
    (emit-blx 4)                            ; FAULTS (XN=1 PABT)! Handler restores LR_usr -> next insn
    (setq pabt-ret-pc *emit-pc*)
    ;; Verify r0 is still #x1200 (CRO did NOT execute) and mode is User #x10
    (emit-mov-reg 5 0)
    (emit-str 5 11 #x0C)                    ; user0-log[0x0C] = #x1200 (unchanged!)
    (emit-chk-reg 5 cro-arg0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x10)                    ; user0-log[0x10] = #x10 (post-PABT User mode)
    (emit-chk-reg 2 #x10)

    ;; Step B1: SVC #0x2D (ConnectToPort "ro:0") -> handle #x00010001 in r1
    (emit-lit 2 port-ro0) (emit-str 2 7 #x40) ; [tls + #x40] = "ro:0"
    (emit-mov 2 0)        (emit-str 2 7 #x44) ; NUL terminator
    (emit-mov 0 0)
    (emit-add-imm 1 7 #x40)                 ; r1 = &port_name ("ro:0")
    (emit-swi #x2D)
    (emit-mov-reg 2 0)                      ; r2 = rc (0)
    (emit-mov-reg 6 1)                      ; r6 = session handle (#x00010001)
    (emit-str 2 11 #x14)                    ; user0-log[0x14] = connect rc (0)
    (emit-chk-reg 2 0)
    (emit-str 6 11 #x18)                    ; user0-log[0x18] = ro-handle (#x00010001)
    (emit-chk-reg 6 ro-handle)

    ;; Step B2: SVC #0x32 (SendSyncRequest -> ARM9 Process9 SHA-256 of 64B CRO page)
    (emit-lit 2 #x00010080) (emit-str 2 7 #x80) ; cmdbuf[0] = #x00010080
    (emit-lit 2 cro-pa)     (emit-str 2 7 #x84) ; cmdbuf[1] = PA #x20014000
    (emit-mov 2 64)         (emit-str 2 7 #x88) ; cmdbuf[2] = 64 bytes
    (emit-mov-reg 0 6)                      ; r0 = #x00010001
    (emit-swi #x32)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x1C)                    ; user0-log[0x1C] = svc32 rc (0)
    (emit-chk-reg 2 0)
    (emit-ldr 2 7 #x80)
    (emit-chk-reg 2 #x000100C0)
    (emit-ldr 2 7 #x84)
    (emit-str 2 11 #x20)                    ; user0-log[0x20] = Process9 result (0)
    (emit-chk-reg 2 0)
    (emit-ldr 3 7 #x88)
    (emit-str 3 11 #x24)                    ; user0-log[0x24] = SHA-256 H0 (#xC696FA12)
    (emit-chk-reg 3 sha-h0)

    ;; Step B3: SVC #0x01 (ControlMemory OP_PROT=4: re-protect #x00102000 to RO + X)
    (emit-mov 0 4)                          ; r0 = OP_PROT (4)
    (emit-lit 1 cro-va)                     ; r1 = #x00102000
    (emit-mov 2 0)
    (emit-mov 3 5)                          ; r3 = R | X
    (emit-swi #x01)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x28)                    ; user0-log[0x28] = prot rc (0)
    (emit-chk-reg 2 0)

    ;; Step C1: Live BLX #x00102000 -> executes dynamically written CRO code -> r0 = #x1258!
    (emit-lit 4 cro-va)
    (emit-lit 0 cro-arg0)                   ; r0 = #x1200
    (emit-mov 1 cro-arg1)                   ; r1 = #x0021
    (emit-blx 4)                            ; EXECUTES LIVE -> r0 = (#x1221 ^ #x79) = #x1258!
    (emit-mov-reg 5 0)
    (emit-str 5 11 #x2C)                    ; user0-log[0x2C] = #x1258
    (emit-chk-reg 5 cro-exp)

    ;; Step C2: SVC #0x23 (CloseHandle #x00010001) + verify post-close SVC #0x32 -> #xD8E007F7
    (emit-mov-reg 0 6)                      ; r0 = #x00010001
    (emit-swi #x23)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x30)                    ; user0-log[0x30] = close rc (0)
    (emit-chk-reg 2 0)
    (emit-mov-reg 0 6)                      ; r0 = #x00010001 (now closed!)
    (emit-swi #x32)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x34)                    ; user0-log[0x34] = #xD8E007F7 (ERR_INVALID_HANDLE)
    (emit-chk-reg 2 err-inv-handle)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x38)                    ; user0-log[0x38] = #x10 (final User mode)
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x3C)                    ; user0-log[0x3C] = Userland on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user0 #x400))
      (error "Process A userland overflow"))

    ;; 8) Assemble ARM946E-S Process9 SHA-256 Verifier at #x08000000 (literal pool #x08000400)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x400))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08001000)
    ;; Woken from WFI on PXI_SYNC11 (IRQ9 #12): ack IRQ9_IF, read sync & PXI request
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xC1
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xC1
    (emit-chk-reg 2 #xC1)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV9 word 0 = #x00010080
    (emit-str 2 11 #x08)                    ; p9-log[0x08] = #x00010080
    (emit-chk-reg 2 #x00010080)
    (emit-ldr 9 4 #x0C)                     ; r9 = cro-pa (#x20014000)
    (emit-str 9 11 #x0C)                    ; p9-log[0x0C] = #x20014000
    (emit-chk-reg 9 cro-pa)
    (emit-ldr 6 4 #x0C)                     ; r6 = 64
    (emit-str 6 11 #x10)                    ; p9-log[0x10] = 64
    (emit-chk-reg 6 64)
    ;; Hardware SHA-256 (#x1000A000, mode 0, OUT_BE bit 3=1, IRQ9 #21) over 64B CRO page
    (emit-lit 5 #x1000A000)
    (emit-mov 1 #x0D) (emit-str 1 5 #x00)   ; INIT | IRQ_EN | OUT_BE | mode=0 (SHA-256)
    (emit-mov-reg 2 9)                      ; r2 = PA #x20014000
    (emit-mov 3 16)                         ; 16 words = 64 bytes
    (let ((sha-feed *emit-pc*))
      (declare (type u32 sha-feed))
      (emit-ldr-post 1 2 4)
      (emit-str 1 5 #x80)                   ; SHA_INFIFO
      (emit-sub-imm 3 3 1)
      (emit-cmp-imm 3 0)
      (emit-bne sha-feed))
    (emit-mov 1 #x0E) (emit-str 1 5 #x00)   ; FINAL | IRQ_EN | OUT_BE | mode=0
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000 (bit 21 = SHA1)
    (emit-str 3 11 #x14)                    ; p9-log[0x14] = #x00200000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-chk-reg 3 #x00200000)
    ;; Read & verify all 8 SHA-256 digest words H0..H7
    (emit-lit 2 sha-out)
    (emit-ldr 7 5 #x40) (emit-str 7 2 #x00) (emit-chk-reg 7 sha-h0)
    (emit-ldr 3 5 #x44) (emit-str 3 2 #x04) (emit-chk-reg 3 sha-h1)
    (emit-ldr 3 5 #x48) (emit-str 3 2 #x08) (emit-chk-reg 3 sha-h2)
    (emit-ldr 3 5 #x4C) (emit-str 3 2 #x0C) (emit-chk-reg 3 sha-h3)
    (emit-ldr 3 5 #x50) (emit-str 3 2 #x10) (emit-chk-reg 3 sha-h4)
    (emit-ldr 3 5 #x54) (emit-str 3 2 #x14) (emit-chk-reg 3 sha-h5)
    (emit-ldr 3 5 #x58) (emit-str 3 2 #x18) (emit-chk-reg 3 sha-h6)
    (emit-ldr 3 5 #x5C) (emit-str 3 2 #x1C) (emit-chk-reg 3 sha-h7)
    (emit-str 7 11 #x18)                    ; p9-log[0x18] = SHA-256 H0 (#xC696FA12)
    (emit-str 8 11 #x1C)                    ; p9-log[0x1C] = Process9 on-CPU diff (0)
    ;; Reply (result=r8, H0=r7) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x91)
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 7 4 #x08)                     ; PXI_SEND9 word 1 = SHA-256 H0 (#xC696FA12)
    (emit-lit 1 #xA0009100)                 ; IRQ_EN | trigger ARM11 SPI #x50 | sync #x91
    (emit-str 1 4 #x00)                     ; PXI_SYNC9 -> wakes ARM11 Core 0 SVC #0x32
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x400))
      (error "ARM9 Process9 overflow"))

    ;; 9) Configure ARM11 Core 0 (SVC #xD3 + banked SP_abt) and ARM9 (halted in WFI)
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ abt-sp0)
    (setq *bus-master* 0)

    ;; 10) Step live 2-CPU execution until both CPUs finish and park cleanly
    (dotimes (i 4000) (lle-step))

    ;; 11) Verify both CPUs executed live code and parked cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park0)
    (check-eq 4  (arm-pc *arm9*)    a9-park)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm9*)    0)
    (check-eq 7  (logand (arm-cpsr *arm11-0*) #x1F) #x10) ; ARM11 parked in User mode #x10
    (check-eq 8  (logand (arm-cpsr *arm9*)    #x1F) #x13) ; ARM9 parked in SVC mode #x13
    (check-eq 9  (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+)     ttbr0-a)
    (check-eq 10 (aref (arm-cp15 *arm11-0*) +cp15-contextid+) ctx-a)
    (check-eq 11 (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)

    ;; 12) Verify Step A: W^X XN=1 PABT Trap & Clean Userland Recovery
    (check-eq 12 (lle-phys-read32 0 (+ kern-log #x20)) 1)             ; pabt_count == 1 (no 2nd fault!)
    (check-eq 13 (lle-phys-read32 0 (+ kern-log #x24)) #x0000000F)    ; IFSR == Page Permission Fault
    (check-eq 14 (lle-phys-read32 0 (+ kern-log #x28)) cro-va)        ; faulting VA / IFAR == #x00102000
    (check-eq 15 (lle-phys-read32 0 (+ kern-log #x2C)) #x000000D0)    ; SPSR_abt == User #xD0
    (check-eq 16 (lle-phys-read32 0 (+ kern-log #x30)) (+ cro-va 4))  ; LR_abt == #x00102004
    (check-eq 17 (lle-phys-read32 0 (+ kern-log #x34)) #x00000017)    ; Abort mode #x17
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x38)) pabt-ret-pc)   ; LR_usr == post-BLX PC
    (check-eq 19 (lle-phys-read32 0 (+ user0-log #x00)) #x00000010)   ; User mode #x10
    (check-eq 20 (lle-phys-read32 0 (+ user0-log #x04)) tls-a)        ; TPIDRURO
    (check-eq 21 (lle-phys-read32 0 (+ user0-log #x08)) cro-insn0)    ; CRO code written
    (check-eq 22 (lle-phys-read32 0 (+ user0-log #x0C)) cro-arg0)     ; r0 unchanged on XN=1 fault
    (check-eq 23 (lle-phys-read32 0 (+ user0-log #x10)) #x00000010)   ; post-PABT User mode #x10

    ;; 13) Verify Step B: SVC #0x2D ConnectToPort, SVC #0x32 Process9 SHA-256, SVC #0x01 RO+X
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x40)) 1)             ; connect_count == 1
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x44)) ro-handle)     ; ro-handle == #x00010001
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x48)) port-ro0)      ; "ro:0"
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x58)) #x00000032)    ; SVC #0x32
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x5C)) ro-handle)     ; handle == #x00010001
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)    ; GIC SPI #x50
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x64)) #x00000091)    ; PXI_SYNC11 byte #x91
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x68)) 0)             ; Process9 result == 0
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x6C)) sha-h0)        ; SHA-256 H0
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x00)) 1)             ; svc01_count == 1
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x04)) #x00000010)    ; SPSR_svc User mode
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x08)) #x00000013)    ; CPSR SVC mode
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x0C)) ctx-a)         ; CONTEXTIDR ASID=1
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x10)) (logior cro-pa #x33)) ; pre-prot RW+XN
    (check-eq 38 (lle-phys-read32 0 (+ kern-log #x14)) (logior cro-pa #x22)) ; post-prot RO+X
    (check-eq 39 (lle-phys-read32 0 (+ l2-a 8))        (logior cro-pa #x22)) ; live L2 PTE RO+X
    (check-eq 40 (lle-phys-read32 0 (+ user0-log #x14)) 0)            ; ConnectToPort rc == 0
    (check-eq 41 (lle-phys-read32 0 (+ user0-log #x18)) ro-handle)    ; returned handle
    (check-eq 42 (lle-phys-read32 0 (+ user0-log #x1C)) 0)            ; SendSyncRequest rc == 0
    (check-eq 43 (lle-phys-read32 0 (+ user0-log #x20)) 0)            ; Process9 result == 0
    (check-eq 44 (lle-phys-read32 0 (+ user0-log #x24)) sha-h0)       ; SHA-256 H0 in TLS
    (check-eq 45 (lle-phys-read32 0 (+ user0-log #x28)) 0)            ; ControlMemory rc == 0

    ;; 14) Verify ARM9 Process9 Hardware SHA-256 H0..H7 & PXI Telemetry
    (check-eq 46 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)      ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 47 (lle-phys-read32 1 (+ p9-log #x04)) #x000000C1)      ; PXI_SYNC9 byte #xC1
    (check-eq 48 (lle-phys-read32 1 (+ p9-log #x08)) #x00010080)      ; IPC header
    (check-eq 49 (lle-phys-read32 1 (+ p9-log #x0C)) cro-pa)          ; PA #x20014000
    (check-eq 50 (lle-phys-read32 1 (+ p9-log #x10)) 64)              ; 64 bytes
    (check-eq 51 (lle-phys-read32 1 (+ p9-log #x14)) #x00200000)      ; IRQ9 #21 (SHA1)
    (check-eq 52 (lle-phys-read32 1 (+ p9-log #x18)) sha-h0)          ; SHA-256 H0
    (check-eq 53 (lle-phys-read32 1 (+ p9-log #x1C)) 0)               ; Process9 on-CPU diff == 0
    (check-eq 54 (lle-phys-read32 1 (+ sha-out #x00)) sha-h0)
    (check-eq 55 (lle-phys-read32 1 (+ sha-out #x04)) sha-h1)
    (check-eq 56 (lle-phys-read32 1 (+ sha-out #x08)) sha-h2)
    (check-eq 57 (lle-phys-read32 1 (+ sha-out #x0C)) sha-h3)
    (check-eq 58 (lle-phys-read32 1 (+ sha-out #x10)) sha-h4)
    (check-eq 59 (lle-phys-read32 1 (+ sha-out #x14)) sha-h5)
    (check-eq 60 (lle-phys-read32 1 (+ sha-out #x18)) sha-h6)
    (check-eq 61 (lle-phys-read32 1 (+ sha-out #x1C)) sha-h7)

    ;; 15) Verify Step C: Live CRO Execution (#x1258) + CloseHandle + Post-Close Error
    (check-eq 62 (lle-phys-read32 0 (+ user0-log #x2C)) cro-exp)      ; BLX CRO -> #x1258!
    (check-eq 63 (lle-phys-read32 0 (+ user0-log #x30)) 0)            ; CloseHandle rc == 0
    (check-eq 64 (lle-phys-read32 0 (+ user0-log #x34)) err-inv-handle) ; post-close SVC #0x32
    (check-eq 65 (lle-phys-read32 0 (+ user0-log #x38)) #x00000010)   ; final User mode #x10
    (check-eq 66 (lle-phys-read32 0 (+ user0-log #x3C)) 0)            ; Userland on-CPU diff == 0
    (check-eq 67 (lle-phys-read32 0 (+ kern-log #x4C)) 1)             ; close_count == 1
    (check-eq 68 (lle-phys-read32 0 (+ kern-log #x50)) ro-handle)     ; closed handle
    (check-eq 69 (lle-phys-read32 0 (+ kern-log #x54)) 1)             ; invalid_handle_count == 1
    (check-eq 70 (lle-phys-read32 0 (+ sess-tab #x00)) 0)             ; session handle cleared
    (check-eq 71 (lle-phys-read32 0 (+ sess-tab #x04)) 0)             ; session state closed

    ;; 16) Verify Clean Final Hardware State
    (check-eq 72 *lle-fault* 0)
    (check-eq 73 (arm-irq-line *arm11-0*) 0)
    (check-eq 74 (arm-irq-line *arm9*)    0)
    (check-eq 75 (lle-phys-read32 1 #x10001004) 0)                     ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 76 (lle-phys-read32 0 #x17E0010C) 1023)                  ; Core 0 GICC_IAR == 1023
    (check-eq 77 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-cro-wx-pabt-port-session-batch121)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_cro_wx_pabt_port_session_batch121 failed"))
  (say 0 "ctr_lle_live_native_firm_cro_wx_pabt_port_session_batch121: PASS")
  nil)

(main)
