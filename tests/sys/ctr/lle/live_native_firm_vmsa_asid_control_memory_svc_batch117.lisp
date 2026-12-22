;;;; live_native_firm_vmsa_asid_control_memory_svc_batch117.lisp - 3DS (CTR) LLE Batch 117:
;;;;   Live NATIVE_FIRM ARM11 Multi-Process VMSA TTBR0/CONTEXTIDR ASID Isolation +
;;;;   SVC #0x01 ControlMemory Dynamic L2 Page Mapping/Protect/Unmap +
;;;;   Live User-RO DABT Recovery + ARM9 Process9 PXI Confirmation:
;;;;   1) Two Isolated 3DS Userland Processes on ARM11 Core 0 & Core 1:
;;;;      - Core 0 (Process A): TTBR0=#x20000000, CONTEXTIDR=#x00010001 (ASID=1),
;;;;        TPIDRURO=#x1FF83000; maps user VA #x00100000 -> PA #x20010000 (L2 4 KiB AP=3).
;;;;      - Core 1 (Process B): TTBR0=#x20004000, CONTEXTIDR=#x00020002 (ASID=2),
;;;;        TPIDRURO=#x1FF83200; maps the exact same user VA #x00100000 -> PA #x20011000.
;;;;      - Both cores drop to User Mode (#x10), write distinct secrets (#x50524F41 vs
;;;;        #x50524F42) to VA #x00100000, synchronize across a 2-core barrier, and verify
;;;;        zero cross-process clobbering.
;;;;   2) Dynamic SVC #0x01 (ControlMemory Map/Protect/Unmap) + Live RO DABT Recovery:
;;;;      - Core 0 initially has VA #x00101000 unmapped (L2 PTE == 0).
;;;;      - Calls SVC #0x01 (OP_MAP=3): Kernel patches Core 0's L2 PTE to PA #x20012000
;;;;        (AP=3 RW, #x20012032), executes TLBIALL (MCR p15,0,r0,c8,c7,0), returns 0 to
;;;;        User Mode (#x10). Userland writes #xC0170117 to #x00101000 and verifies readback.
;;;;      - Calls SVC #0x01 (OP_PROT=4): Kernel patches L2 PTE to User-RO (AP=2, #x20012022)
;;;;        + TLBIALL, returns 0 to User Mode (#x10).
;;;;      - Userland verifies read succeeds (#xC0170117), then attempts a write (#xBAD00117)
;;;;        to #x00101000 -> triggers live ARM11 HIVECS DABT (DFSR=#x0000080F,
;;;;        DFAR=#x00101000, SPSR_abt=#x000000D0, LR_abt=dabt_pc+8); DABT handler logs
;;;;        fault and skips faulting STR via SUBS pc, lr, #4; userland verifies #x00101000
;;;;        still holds #xC0170117.
;;;;      - Calls SVC #0x01 (OP_UNMAP=1): Kernel clears L2 PTE to 0 + TLBIALL, returns 0.
;;;;   3) ARM9 Process9 PXI Confirmation & Clean Final Hardware State:
;;;;      - Core 0 sends combined verification digest (#xC007191B) via SVC #0x32 -> PXI11->9
;;;;        + PXI_SYNC11 (IRQ9 #12, sync #xB7); ARM9 Process9 verifies digest on-CPU and
;;;;        replies (#x65A2180C) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x97).
;;;;      - All 3 CPUs parked cleanly (ARM11 Core 0 & Core 1 in User Mode #x10, ARM9 in SVC
;;;;        Mode #x13), *lle-fault* == 0, arm-irq-line == 0, IRQ9_IF == 0, GICC_IAR == 1023,
;;;;        *lle-unmapped* == u0.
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

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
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

;;; ---- Main Batch 117 Live Execution Test ----------------------------------

(defun test-live-native-firm-vmsa-asid-control-memory-svc-batch117 ()
  (lle-reset)
  (let ((u0              *lle-unmapped*)
        (insns11-0       *lle-insns*)
        (insns9-0        *lle-arm9-insns*)
        ;; Distinct VMSA L1/L2 page tables in FCRAM (16 KiB aligned TTBR0)
        (ttbr0-a         #x20000000)        ; Core 0 / Process A (ASID=1)
        (ttbr0-b         #x20004000)        ; Core 1 / Process B (ASID=2)
        (l2-vec          #x20008000)        ; Shared HIVECS L2 table
        (l2-a            #x20009000)        ; Process A L2 table for VA #x00100000..#x001FFFFF
        (l2-b            #x2000A000)        ; Process B L2 table for VA #x00100000..#x001FFFFF
        ;; Distinct physical backing pages in FCRAM
        (proc-a-pa       #x20010000)        ; Process A PA for VA #x00100000
        (proc-b-pa       #x20011000)        ; Process B PA for VA #x00100000
        (dyn-pa          #x20012000)        ; Process A dynamic PA for VA #x00101000
        ;; Shared user VAs
        (shared-va       #x00100000)        ; Mapped to proc-a-pa on Core 0, proc-b-pa on Core 1
        (dyn-va          #x00101000)        ; Initially unmapped on Core 0; mapped via SVC #0x01
        ;; Process ASIDs / CONTEXTIDR values
        (ctx-a           #x00010001)        ; PROCID=0x000100, ASID=1
        (ctx-b           #x00020002)        ; PROCID=0x000200, ASID=2
        ;; Process secrets & dynamic page payload
        (secret-a        #x50524F41)        ; "PROA"
        (secret-b        #x50524F42)        ; "PROB"
        (dyn-val         #xC0170117)
        ;; Python-verified combined & reply digests:
        ;;   user-digest     = #x50524F41 ^ #x50524F42 ^ #xC0170117 = #xC0170114
        ;;   combined-digest = user-digest ^ DFSR (#x0000080F) ^ DFAR (#x00101000) = #xC007191B
        ;;   reply-digest    = combined-digest ^ #xA5A50117 = #x65A2180C
        (user-digest     #xC0170114)
        (combined-digest #xC007191B)
        (reply-digest    #x65A2180C)
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern        #x1FF80000)        ; Shared NATIVE_FIRM kernel init (Core 0 & Core 1)
        (a11-user0       #x1FF81000)        ; Process A userland (Core 0, mode #x10)
        (a11-user1       #x1FF81800)        ; Process B userland (Core 1, mode #x10)
        (kern-log        #x1FF82000)        ; Kernel SVC + DABT telemetry log
        (user0-log       #x1FF82400)        ; Core 0 Process A telemetry log
        (user1-log       #x1FF82800)        ; Core 1 Process B telemetry log
        (sync-bar        #x1FF82C00)        ; 2-core barrier & handoff struct
        (tls-a           #x1FF83000)        ; Core 0 TPIDRURO TLS base (IPC cmdbuf at +0x80)
        (tls-b           #x1FF83200)        ; Core 1 TPIDRURO TLS base
        (usr-sp0         #x1FF83800)        ; Core 0 SP_usr
        (usr-sp1         #x1FF83A00)        ; Core 1 SP_usr
        (svc-sp0         #x1FFF0800)        ; Core 0 SP_svc
        (svc-sp1         #x1FFF0C00)        ; Core 1 SP_svc
        (abt-sp0         #x1FFF1000)        ; Core 0 SP_abt
        (abt-sp1         #x1FFF1400)        ; Core 1 SP_abt
        (hivecs-pa       #x1FFF4000)        ; PA backing HIVECS VA #xFFFF0000 (AP=1)
        ;; ARM946E-S Process9 layout
        (p9-entry        #x08000000)
        (p9-log          #x08001000)
        ;; Assembly-time trackers
        (dabt-pc         0)
        (a11-park0       0)
        (a11-park1       0)
        (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0-a ttbr0-b l2-vec l2-a l2-b proc-a-pa proc-b-pa dyn-pa
                   shared-va dyn-va ctx-a ctx-b secret-a secret-b dyn-val
                   user-digest combined-digest reply-digest
                   a11-kern a11-user0 a11-user1 kern-log user0-log user1-log sync-bar
                   tls-a tls-b usr-sp0 usr-sp1 svc-sp0 svc-sp1 abt-sp0 abt-sp1
                   hivecs-pa p9-entry p9-log dabt-pc a11-park0 a11-park1 a9-park))

    ;; 1) Enable GIC SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id #x50 0)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11) & pre-enable PXI9 FIFO/SYNC
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (ash 1 12))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, backing pages, TLS, barrier, and logs
    (lle-zero-range ttbr0-a #xB000)
    (lle-zero-range proc-a-pa #x3000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user0-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user1-log (* i 4)) 0)
      (lle-phys-write32 0 (+ sync-bar (* i 4)) 0)
      (lle-phys-write32 0 (+ tls-a (* i 4)) 0)
      (lle-phys-write32 0 (+ tls-b (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log (* i 4)) 0))

    ;; 4) Build Distinct ARM11 VMSA L1/L2 Page Tables for Process A (Core 0) & Process B (Core 1):
    ;;    Shared L1 mappings in both TTBR0 tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC): AP=1 Kernel-only
    ;;    - #xFFF -> l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    ;;    Process-private L1 #x001 (VA #x00100000..#x001FFFFF):
    ;;    - Process A (ttbr0-a): #x001 -> l2-a -> entry 0: VA #x00100000 -> PA #x20010000 (AP=3)
    ;;                                         -> entry 1: VA #x00101000 -> 0 (initially unmapped!)
    ;;    - Process B (ttbr0-b): #x001 -> l2-b -> entry 0: VA #x00100000 -> PA #x20011000 (AP=3)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0-a (ash #x001 2)) (logior l2-a 1))

    (lle-phys-write32 0 (+ ttbr0-b (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0-b (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0-b (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0-b (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0-b (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0-b (ash #x001 2)) (logior l2-b 1))

    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))
    (lle-phys-write32 0 (+ l2-a   (ash 0    2)) (logior proc-a-pa #x32))
    (lle-phys-write32 0 (+ l2-b   (ash 0    2)) (logior proc-b-pa #x32))

    ;; 5) Assemble NATIVE_FIRM ARM11 HIVECS (DABT + SVC #0x01 + SVC #0x32) at PA #x1FFF4000
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #x600))
    (setq *emit-pc* (+ hivecs-pa #x08)) (emit-b (+ hivecs-pa #x0A0)) ; SVC  -> #xFFFF00A0
    (setq *emit-pc* (+ hivecs-pa #x10)) (emit-b (+ hivecs-pa #x040)) ; DABT -> #xFFFF0040

    ;; 5a) DABT Handler at PA #x1FFF4040 (VA #xFFFF0040):
    ;;     Logs DFSR/DFAR/SPSR_abt/LR_abt and skips faulting User-RO STR via SUBS pc, lr, #4.
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D003F)                     ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 0)                  ; r0 = DFSR (#x0000080F)
    (emit-mrc-p15 1 6 0 0)                  ; r1 = DFAR (#x00101000)
    (emit-mrs-spsr 2)                       ; r2 = SPSR_abt (#x000000D0)
    (emit-lit 3 kern-log)
    (emit-ldr 4 3 #x20)
    (emit-add-imm 4 4 1)
    (emit-str 4 3 #x20)                     ; kern-log[0x20] = dabt_count (1)
    (emit-str 0 3 #x24)                     ; kern-log[0x24] = DFSR
    (emit-str 1 3 #x28)                     ; kern-log[0x28] = DFAR
    (emit-str 2 3 #x2C)                     ; kern-log[0x2C] = SPSR_abt
    (emit-str 14 3 #x30)                    ; kern-log[0x30] = LR_abt (dabt-pc + 8)
    (emit-w #xE8BD003F)                     ; LDMFD sp!, {r0-r5}
    (emit-w #xE25EF004)                     ; SUBS pc, lr, #4 (skip faulting STR -> User #x10)
    (when (> *emit-pc* (+ hivecs-pa #x0A0))
      (error "DABT handler overflow"))

    ;; 5b) SVC Dispatcher at PA #x1FFF40A0 (VA #xFFFF00A0):
    ;;     Preserves r0..r3 (SVC arguments) for handlers; r4=svc#, r5=SPSR, r6=CPSR_mode,
    ;;     r7=TPIDRURO, r10=GICC, r11=kern-log.
    (setq *emit-pc* (+ hivecs-pa #x0A0))
    (emit-w #xE92D4FFE)                     ; STMFD sp!, {r1-r11, lr}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number (#x01 or #x32)
    (emit-mrs-spsr 5)                       ; r5 = SPSR_svc
    (emit-mrs-cpsr 6)
    (emit-and-imm 6 6 #x1F)                 ; r6 = #x13 (SVC mode)
    (emit-mrc-p15 7 13 0 3)                 ; r7 = TPIDRURO
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x01)
    (emit-beq (+ hivecs-pa #x100))          ; SVC #0x01 -> ControlMemory
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x240))          ; SVC #0x32 -> SendSyncRequest (pxi:pm)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x100))
      (error "SVC dispatcher overflow"))

    ;; 5c) SVC #0x01 (ControlMemory) at PA #x1FFF4100 (VA #xFFFF0100):
    ;;     r0 = op (3=OP_MAP RW, 4=OP_PROT User-RO, 1=OP_UNMAP), r1 = VA, r2 = PA
    (setq *emit-pc* (+ hivecs-pa #x100))
    (emit-ldr 9 11 #x00)
    (emit-add-imm 9 9 1)
    (emit-str 9 11 #x00)                    ; kern-log[0x00] = svc01_count (reaches 3)
    (emit-and-imm 5 5 #x1F)
    (emit-str 5 11 #x04)                    ; kern-log[0x04] = SPSR_svc mode (#x10 User)
    (emit-str 6 11 #x08)                    ; kern-log[0x08] = CPSR mode (#x13 SVC)
    (emit-mrc-p15 9 13 0 1)                 ; r9 = CONTEXTIDR (#x00010001, ASID=1)
    (emit-str 9 11 #x0C)                    ; kern-log[0x0C] = CONTEXTIDR
    ;; Compute &l2-a[(VA >> 12) & #xFF] into r8
    (emit-mov-lsr 9 1 12)
    (emit-and-imm 9 9 #xFF)
    (emit-lit 8 l2-a)
    (emit-add-lsl 8 8 9 2)                  ; r8 = &l2-a[idx] (#x20009004 for VA #x00101000)
    (emit-cmp-imm 0 3)                      ; OP_MAP (3)?
    (emit-beq (+ hivecs-pa #x170))
    (emit-cmp-imm 0 4)                      ; OP_PROT (4)?
    (emit-beq (+ hivecs-pa #x1B0))
    (emit-cmp-imm 0 1)                      ; OP_UNMAP (1)?
    (emit-beq (+ hivecs-pa #x1F0))
    (emit-mov 0 2)                          ; unsupported op -> return 2
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x170))
      (error "SVC #0x01 dispatch overflow"))

    ;; OP_MAP (3): verify old PTE == 0, install Small Page AP=3 RW (PA | #x32), TLBIALL
    (setq *emit-pc* (+ hivecs-pa #x170))
    (emit-ldr 9 8 0)
    (emit-str 9 11 #x10)                    ; kern-log[0x10] = pre-map PTE (0)
    (emit-orr-imm 9 2 #x32)                 ; r9 = dyn-pa | #x32 (Small Page AP=3 RW)
    (emit-str 9 8 0)                        ; patch l2-a[1]
    (emit-str 9 11 #x14)                    ; kern-log[0x14] = mapped RW PTE (#x20012032)
    (emit-mov 9 0)
    (emit-mcr-p15 9 8 7 0)                  ; TLBIALL
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1B0))
      (error "SVC #0x01 OP_MAP overflow"))

    ;; OP_PROT (4): change existing PTE to User-RO (AP=2 -> #x22), TLBIALL
    (setq *emit-pc* (+ hivecs-pa #x1B0))
    (emit-ldr 9 8 0)
    (emit-lit 4 #xFFFFF000)
    (emit-and-reg 9 9 4)
    (emit-orr-imm 9 9 #x22)                 ; r9 = PA | #x22 (Small Page AP=2 User-RO)
    (emit-str 9 8 0)                        ; patch l2-a[1]
    (emit-str 9 11 #x18)                    ; kern-log[0x18] = User-RO PTE (#x20012022)
    (emit-mov 9 0)
    (emit-mcr-p15 9 8 7 0)                  ; TLBIALL
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1F0))
      (error "SVC #0x01 OP_PROT overflow"))

    ;; OP_UNMAP (1): clear L2 PTE to 0, TLBIALL
    (setq *emit-pc* (+ hivecs-pa #x1F0))
    (emit-mov 9 0)
    (emit-str 9 8 0)                        ; clear l2-a[1] -> 0
    (emit-str 9 11 #x1C)                    ; kern-log[0x1C] = unmapped PTE (0)
    (emit-mcr-p15 9 8 7 0)                  ; TLBIALL
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x240))
      (error "SVC #0x01 OP_UNMAP overflow"))

    ;; 5d) SVC #0x32 (SendSyncRequest -> ARM9 Process9) at PA #x1FFF4240 (VA #xFFFF0240):
    (setq *emit-pc* (+ hivecs-pa #x240))
    (emit-str 4 11 #x34)                    ; kern-log[0x34] = #x32
    (emit-str 0 11 #x38)                    ; kern-log[0x38] = handle (#x00070001)
    ;; Read user IPC cmdbuf ([r7 + #x80..#x84]), fold DABT DFSR/DFAR -> combined-digest
    (emit-ldr 2 7 #x80)                     ; cmdbuf[0] = #x00070080
    (emit-ldr 3 7 #x84)                     ; cmdbuf[1] = user-digest (#xC0170114)
    (emit-ldr 8 11 #x24)                    ; DABT DFSR (#x0000080F)
    (emit-ldr 9 11 #x28)                    ; DABT DFAR (#x00101000)
    (emit-eor 3 3 8)
    (emit-eor 3 3 9)                        ; r3 = combined-digest (#xC007191B)
    (emit-str 3 11 #x3C)                    ; kern-log[0x3C] = combined-digest
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-str 2 4 #x08)                     ; PXI_SEND11 word 0 = IPC header
    (emit-str 3 4 #x08)                     ; PXI_SEND11 word 1 = combined-digest
    (emit-lit 1 #xA000B700)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xB7
    (emit-str 1 4 #x00)                     ; PXI_SYNC11 -> wakes ARM9 Process9
    ;; Wait in WFI for ARM9 Process9 reply (PXI_SYNC9 -> GIC SPI #x50)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x40)                    ; kern-log[0x40] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x97
    (emit-str 2 11 #x44)                    ; kern-log[0x44] = #x97
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11 word 0 = Process9 result (0)
    (emit-ldr 9 4 #x0C)                     ; PXI_RECV11 word 1 = reply-digest (#x65A2180C)
    (emit-str 8 11 #x48)                    ; kern-log[0x48] = result (0)
    (emit-str 9 11 #x4C)                    ; kern-log[0x4C] = reply-digest
    ;; Write reply into userland TLS cmdbuf ([r7 + #x80..#x88])
    (emit-lit 1 #x000700C0)
    (emit-str 1 7 #x80)                     ; cmdbuf[0] = #x000700C0
    (emit-str 8 7 #x84)                     ; cmdbuf[1] = result (0)
    (emit-str 9 7 #x88)                     ; cmdbuf[2] = reply-digest (#x65A2180C)
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User Mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x600))
      (error "SVC #0x32 handler overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS literal pool overflow"))

    ;; 6) Assemble Shared NATIVE_FIRM ARM11 Kernel Init at #x1FF80000 (literal pool #x1FF80300):
    ;;    Branches on MPIDR[1:0]: Core 0 -> Process A (TTBR0-A, ASID=1), Core 1 -> Process B (TTBR0-B, ASID=2).
    (setq *emit-arm9* 0 *emit-pc* a11-kern *emit-lit* (+ a11-kern #x300))
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR
    (emit-and-imm 9 9 3)                    ; r9 = core_id (0 or 1)
    (emit-cmp-imm 9 0)
    (emit-bne (+ a11-kern #x100))           ; Core 1 -> init Process B
    ;; Core 0 (Process A, ASID=1):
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
    (when (> *emit-pc* (+ a11-kern #x100))
      (error "Core 0 kernel init overflow"))

    ;; Core 1 (Process B, ASID=2) at #x1FF80100:
    (setq *emit-pc* (+ a11-kern #x100))
    (emit-lit 13 svc-sp1)                   ; SP_svc = #x1FFF0C00
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)                  ; TTBCR = 0
    (emit-lit 0 ttbr0-b)
    (emit-mcr-p15 0 2 0 0)                  ; TTBR0 = #x20004000
    (emit-lit 0 ctx-b)
    (emit-mcr-p15 0 13 0 1)                 ; CONTEXTIDR = #x00020002 (ASID=2)
    (emit-mov 0 1)
    (emit-mcr-p15 0 3 0 0)                  ; DACR = 1 (Dom0=Client)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)                  ; TLBIALL
    (emit-lit 0 #x00052079)                 ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)
    (emit-lit 0 tls-b)
    (emit-mcr-p15 0 13 0 3)                 ; TPIDRURO = #x1FF83200
    ;; Drop Core 1 to User Mode (#xD0) -> a11-user1
    (emit-lit 1 a11-user1)
    (emit-msr-cpsr-c #xD0)
    (emit-lit 13 usr-sp1)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x300))
      (error "Core 1 kernel init overflow"))

    ;; 7) Assemble Process A Userland (Core 0, Mode #x10) at #x1FF81000 (literal pool #x1FF81380)
    (setq *emit-arm9* 0 *emit-pc* a11-user0 *emit-lit* (+ a11-user0 #x380))
    (emit-mov 8 0)                          ; r8 = Process A on-CPU mismatch accumulator
    (emit-lit 10 sync-bar)                  ; r10 = sync-bar (#x1FF82C00)
    (emit-lit 11 user0-log)                 ; r11 = user0-log (#x1FF82400)
    ;; Verify User Mode (#x10) and Process A TLS (TPIDRURO == #x1FF83000)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x00)                    ; user0-log[0x00] = #x10
    (emit-chk-reg 2 #x10)
    (emit-mrc-p15 7 13 0 3)                 ; r7 = TPIDRURO (#x1FF83000)
    (emit-str 7 11 #x04)                    ; user0-log[0x04] = #x1FF83000
    (emit-chk-reg 7 tls-a)

    ;; Phase 1: Write Process A secret (#x50524F41) to shared VA #x00100000, sync with Core 1
    (emit-lit 4 shared-va)
    (emit-lit 2 secret-a)
    (emit-str 2 4 0)                        ; [#x00100000] = #x50524F41 -> PA #x20010000
    (emit-lit 2 #xAA110001)
    (emit-str 2 4 4)                        ; [#x00100004] = #xAA110001
    (emit-mov 2 1)
    (emit-str 2 10 #x00)                    ; sync-bar[0x00] = 1 (core0_wrote)
    ;; Spin until Core 1 has written its secret to the exact same VA #x00100000
    (let ((wait-c1 *emit-pc*))
      (declare (type u32 wait-c1))
      (emit-ldr 2 10 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne wait-c1))
    ;; Read back VA #x00100000 -> verify zero cross-process clobbering!
    (emit-ldr 5 4 0)                        ; r5 = secret-a (#x50524F41)
    (emit-str 5 11 #x08)                    ; user0-log[0x08] = #x50524F41
    (emit-chk-reg 5 secret-a)
    (emit-ldr 2 4 4)
    (emit-str 2 11 #x0C)                    ; user0-log[0x0C] = #xAA110001
    (emit-chk-reg 2 #xAA110001)

    ;; Phase 2: Dynamic SVC #0x01 ControlMemory (OP_MAP -> Write -> OP_PROT -> RO DABT -> OP_UNMAP)
    ;; 2a) Map VA #x00101000 -> PA #x20012000 (RW AP=3) via SVC #0x01
    (emit-mov 0 3)                          ; r0 = OP_MAP (3)
    (emit-lit 1 dyn-va)                     ; r1 = #x00101000
    (emit-lit 2 dyn-pa)                     ; r2 = #x20012000
    (emit-mov 3 3)                          ; r3 = RW
    (emit-swi #x01)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x10)                    ; user0-log[0x10] = map rc (0)
    (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-chk-reg 2 #x10)
    ;; Write #xC0170117 to newly mapped VA #x00101000 and verify readback
    (emit-lit 4 dyn-va)
    (emit-lit 2 dyn-val)
    (emit-str 2 4 0)                        ; [#x00101000] = #xC0170117 -> PA #x20012000
    (emit-ldr 6 4 0)                        ; r6 = #xC0170117
    (emit-str 6 11 #x14)                    ; user0-log[0x14] = #xC0170117
    (emit-chk-reg 6 dyn-val)

    ;; 2b) Re-protect VA #x00101000 to User-RO (AP=2) via SVC #0x01
    (emit-mov 0 4)                          ; r0 = OP_PROT (4)
    (emit-lit 1 dyn-va)                     ; r1 = #x00101000
    (emit-mov 2 0)
    (emit-mov 3 1)                          ; r3 = RO
    (emit-swi #x01)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x18)                    ; user0-log[0x18] = prot rc (0)
    (emit-chk-reg 2 0)
    ;; Verify User read still succeeds, then attempt User write -> live HIVECS DABT!
    (emit-ldr 2 4 0)
    (emit-str 2 11 #x1C)                    ; user0-log[0x1C] = #xC0170117 (pre-fault RO read)
    (emit-chk-reg 2 dyn-val)
    (emit-lit 3 #xBAD00117)
    (emit-msr-cpsr-f-zero)                  ; deterministic SPSR_abt == #x000000D0
    (setq dabt-pc *emit-pc*)
    (emit-str 3 4 0)                        ; FAULTS! DABT handler logs & skips via SUBS pc,lr,#4
    ;; Verify VA #x00101000 still holds #xC0170117 and mode is still User #x10
    (emit-ldr 6 4 0)
    (emit-str 6 11 #x20)                    ; user0-log[0x20] = #xC0170117 (unmodified!)
    (emit-chk-reg 6 dyn-val)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x24)                    ; user0-log[0x24] = #x10 (post-DABT User mode)
    (emit-chk-reg 2 #x10)

    ;; 2c) Unmap VA #x00101000 via SVC #0x01 (OP_UNMAP=1)
    (emit-mov 0 1)                          ; r0 = OP_UNMAP (1)
    (emit-lit 1 dyn-va)                     ; r1 = #x00101000
    (emit-mov 2 0)
    (emit-mov 3 0)
    (emit-swi #x01)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x28)                    ; user0-log[0x28] = unmap rc (0)
    (emit-chk-reg 2 0)

    ;; Phase 3: Wait for Core 1 completion, compute user-digest, send via SVC #0x32 -> Process9
    (let ((wait-c1-done *emit-pc*))
      (declare (type u32 wait-c1-done))
      (emit-ldr 2 10 #x0C)
      (emit-cmp-imm 2 1)
      (emit-bne wait-c1-done))
    (emit-ldr 2 10 #x08)                    ; r2 = Core 1 verified secret-b (#x50524F42)
    (emit-chk-reg 2 secret-b)
    ;; user-digest = secret-a (r5) ^ secret-b (r2) ^ dyn-val (r6) = #xC0170114
    (emit-eor 3 5 2)
    (emit-eor 3 3 6)
    (emit-str 3 11 #x2C)                    ; user0-log[0x2C] = user-digest (#xC0170114)
    (emit-chk-reg 3 user-digest)
    ;; Write 3DS IPC request into [TLS + #x80..#x84] and invoke SVC #0x32
    (emit-lit 2 #x00070080)
    (emit-str 2 7 #x80)                     ; cmdbuf[0] = #x00070080
    (emit-str 3 7 #x84)                     ; cmdbuf[1] = user-digest (#xC0170114)
    (emit-lit 0 #x00070001)                 ; r0 = pxi:pm session handle
    (emit-swi #x32)
    ;; Verify SVC #0x32 reply in User Mode (#x10)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x30)                    ; user0-log[0x30] = #x10
    (emit-chk-reg 2 #x10)
    (emit-ldr 2 7 #x80)
    (emit-chk-reg 2 #x000700C0)
    (emit-ldr 2 7 #x84)
    (emit-str 2 11 #x34)                    ; user0-log[0x34] = Process9 result (0)
    (emit-chk-reg 2 0)
    (emit-ldr 3 7 #x88)
    (emit-str 3 11 #x38)                    ; user0-log[0x38] = reply-digest (#x65A2180C)
    (emit-chk-reg 3 reply-digest)
    (emit-str 8 11 #x3C)                    ; user0-log[0x3C] = Process A on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user0 #x380))
      (error "Process A userland overflow"))

    ;; 8) Assemble Process B Userland (Core 1, Mode #x10) at #x1FF81800 (literal pool #x1FF81B00)
    (setq *emit-arm9* 0 *emit-pc* a11-user1 *emit-lit* (+ a11-user1 #x300))
    (emit-mov 8 0)                          ; r8 = Process B on-CPU mismatch accumulator
    (emit-lit 10 sync-bar)                  ; r10 = sync-bar (#x1FF82C00)
    (emit-lit 11 user1-log)                 ; r11 = user1-log (#x1FF82800)
    ;; Verify User Mode (#x10) and Process B TLS (TPIDRURO == #x1FF83200)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x00)                    ; user1-log[0x00] = #x10
    (emit-chk-reg 2 #x10)
    (emit-mrc-p15 7 13 0 3)                 ; r7 = TPIDRURO (#x1FF83200)
    (emit-str 7 11 #x04)                    ; user1-log[0x04] = #x1FF83200
    (emit-chk-reg 7 tls-b)
    ;; Write Process B secret (#x50524F42) to the exact same user VA #x00100000!
    (emit-lit 4 shared-va)
    (emit-lit 2 secret-b)
    (emit-str 2 4 0)                        ; [#x00100000] = #x50524F42 -> PA #x20011000
    (emit-lit 2 #xBB220002)
    (emit-str 2 4 4)                        ; [#x00100004] = #xBB220002
    (emit-mov 2 1)
    (emit-str 2 10 #x04)                    ; sync-bar[0x04] = 1 (core1_wrote)
    ;; Spin until Core 0 has written its secret to VA #x00100000
    (let ((wait-c0 *emit-pc*))
      (declare (type u32 wait-c0))
      (emit-ldr 2 10 #x00)
      (emit-cmp-imm 2 1)
      (emit-bne wait-c0))
    ;; Read back VA #x00100000 -> verify zero cross-process clobbering!
    (emit-ldr 5 4 0)                        ; r5 = secret-b (#x50524F42)
    (emit-str 5 11 #x08)                    ; user1-log[0x08] = #x50524F42
    (emit-chk-reg 5 secret-b)
    (emit-ldr 2 4 4)
    (emit-str 2 11 #x0C)                    ; user1-log[0x0C] = #xBB220002
    (emit-chk-reg 2 #xBB220002)
    ;; Publish verified secret-b and signal core1_done to Core 0
    (emit-str 5 10 #x08)                    ; sync-bar[0x08] = #x50524F42
    (emit-mov 2 1)
    (emit-str 2 10 #x0C)                    ; sync-bar[0x0C] = 1 (core1_done)
    (emit-str 8 11 #x10)                    ; user1-log[0x10] = Process B on-CPU diff (0)
    (setq a11-park1 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user1 #x300))
      (error "Process B userland overflow"))

    ;; 9) Assemble ARM946E-S Process9 PXI Confirmation at #x08000000 (literal pool #x08000400)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x400))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08001000)
    ;; Woken from WFI on PXI_SYNC11 (IRQ9 #12): ack IRQ9_IF, read sync & verify digest
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xB7
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xB7
    (emit-chk-reg 2 #xB7)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV9 word 0 = #x00070080
    (emit-str 2 11 #x08)                    ; p9-log[0x08] = #x00070080
    (emit-chk-reg 2 #x00070080)
    (emit-ldr 6 4 #x0C)                     ; r6 = combined-digest (#xC007191B)
    (emit-str 6 11 #x0C)                    ; p9-log[0x0C] = #xC007191B
    (emit-chk-reg 6 combined-digest)
    ;; Compute reply-digest = combined-digest ^ #xA5A50117 = #x65A2180C
    (emit-lit 2 #xA5A50117)
    (emit-eor 7 6 2)                        ; r7 = reply-digest (#x65A2180C)
    (emit-str 7 11 #x10)                    ; p9-log[0x10] = #x65A2180C
    (emit-chk-reg 7 reply-digest)
    (emit-str 8 11 #x14)                    ; p9-log[0x14] = Process9 on-CPU diff (0)
    ;; Send reply (result=r8, reply-digest=r7) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50)
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 7 4 #x08)                     ; PXI_SEND9 word 1 = reply-digest (#x65A2180C)
    (emit-lit 1 #xA0009700)                 ; IRQ_EN | trigger ARM11 SPI #x50 | sync #x97
    (emit-str 1 4 #x00)                     ; PXI_SYNC9 -> wakes ARM11 Core 0 SVC #0x32
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x400))
      (error "ARM9 Process9 overflow"))

    ;; 10) Configure ARM11 Core 0 & Core 1 (SVC #xD3 + banked SP_abt) and ARM9 (halted in WFI)
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) a11-kern (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ abt-sp0)
    (arm-set-mode-r13 *arm11-1* +mode-abt+ abt-sp1)
    (setq *bus-master* 0
          *arm11-1-awake* 1)

    ;; 11) Step live 3-CPU execution until all 3 CPUs finish and park cleanly
    (dotimes (i 4000) (lle-step))

    ;; 12) Verify all 3 CPUs executed live code and parked cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park0)
    (check-eq 4  (arm-pc *arm11-1*) a11-park1)
    (check-eq 5  (arm-pc *arm9*)    a9-park)
    (check-eq 6  (arm-halted *arm11-0*) 0)
    (check-eq 7  (arm-halted *arm11-1*) 0)
    (check-eq 8  (arm-halted *arm9*)    0)
    (check-eq 9  (logand (arm-cpsr *arm11-0*) #x1F) #x10) ; Core 0 parked in User mode #x10
    (check-eq 10 (logand (arm-cpsr *arm11-1*) #x1F) #x10) ; Core 1 parked in User mode #x10
    (check-eq 11 (logand (arm-cpsr *arm9*)    #x1F) #x13) ; ARM9 parked in SVC mode #x13

    ;; 13) Verify Distinct Per-Core CP15 VMSA TTBR0 & CONTEXTIDR (ASID=1 vs ASID=2)
    (check-eq 12 (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+)     ttbr0-a)
    (check-eq 13 (aref (arm-cp15 *arm11-1*) +cp15-ttbr0+)     ttbr0-b)
    (check-eq 14 (aref (arm-cp15 *arm11-0*) +cp15-contextid+) ctx-a)
    (check-eq 15 (aref (arm-cp15 *arm11-1*) +cp15-contextid+) ctx-b)
    (check-eq 16 (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)
    (check-eq 17 (logand (aref (arm-cp15 *arm11-1*) +cp15-control+) #x2001) #x2001)

    ;; 14) Verify Process A (Core 0) & Process B (Core 1) VMSA Isolation & Backing Pages
    (check-eq 18 (lle-phys-read32 0 (+ user0-log #x00)) #x00000010) ; Core 0 User mode
    (check-eq 19 (lle-phys-read32 0 (+ user0-log #x04)) tls-a)      ; Core 0 TPIDRURO
    (check-eq 20 (lle-phys-read32 0 (+ user0-log #x08)) secret-a)   ; VA #x00100000 -> "PROA"
    (check-eq 21 (lle-phys-read32 0 (+ user0-log #x0C)) #xAA110001) ; VA #x00100004 intact
    (check-eq 22 (lle-phys-read32 0 (+ user1-log #x00)) #x00000010) ; Core 1 User mode
    (check-eq 23 (lle-phys-read32 0 (+ user1-log #x04)) tls-b)      ; Core 1 TPIDRURO
    (check-eq 24 (lle-phys-read32 0 (+ user1-log #x08)) secret-b)   ; VA #x00100000 -> "PROB"
    (check-eq 25 (lle-phys-read32 0 (+ user1-log #x0C)) #xBB220002) ; VA #x00100004 intact
    (check-eq 26 (lle-phys-read32 0 (+ user1-log #x10)) #x00000000) ; Core 1 on-CPU diff == 0
    (check-eq 27 (lle-phys-read32 0 (+ proc-a-pa #x00)) secret-a)   ; PA #x20010000 == "PROA"
    (check-eq 28 (lle-phys-read32 0 (+ proc-a-pa #x04)) #xAA110001)
    (check-eq 29 (lle-phys-read32 0 (+ proc-b-pa #x00)) secret-b)   ; PA #x20011000 == "PROB"
    (check-eq 30 (lle-phys-read32 0 (+ proc-b-pa #x04)) #xBB220002)

    ;; 15) Verify SVC #0x01 ControlMemory (Map/Protect/Unmap) & Live User-RO DABT Recovery
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x00)) 3)                 ; 3x SVC #0x01 calls
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x04)) #x00000010)        ; SPSR_svc User mode
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x08)) #x00000013)        ; CPSR SVC mode
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x0C)) ctx-a)             ; CONTEXTIDR ASID=1
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x10)) #x00000000)        ; pre-map PTE == 0
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x14)) (logior dyn-pa #x32)) ; RW PTE
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x18)) (logior dyn-pa #x22)) ; User-RO PTE
    (check-eq 38 (lle-phys-read32 0 (+ kern-log #x1C)) #x00000000)        ; unmapped PTE == 0
    (check-eq 39 (lle-phys-read32 0 (+ l2-a 4))        #x00000000)        ; phys L2 PTE unmapped
    (check-eq 40 (lle-phys-read32 0 (+ kern-log #x20)) 1)                 ; dabt_count == 1
    (check-eq 41 (lle-phys-read32 0 (+ kern-log #x24)) #x0000080F)        ; DFSR: Dom0 Page Perm Write
    (check-eq 42 (lle-phys-read32 0 (+ kern-log #x28)) dyn-va)            ; DFAR == #x00101000
    (check-eq 43 (lle-phys-read32 0 (+ kern-log #x2C)) #x000000D0)        ; SPSR_abt == User #xD0
    (check-eq 44 (lle-phys-read32 0 (+ kern-log #x30)) (+ dabt-pc 8))     ; LR_abt == dabt-pc + 8
    (check-eq 45 (lle-phys-read32 0 (+ user0-log #x10)) 0)                ; OP_MAP rc == 0
    (check-eq 46 (lle-phys-read32 0 (+ user0-log #x14)) dyn-val)          ; write/readback #xC0170117
    (check-eq 47 (lle-phys-read32 0 (+ user0-log #x18)) 0)                ; OP_PROT rc == 0
    (check-eq 48 (lle-phys-read32 0 (+ user0-log #x1C)) dyn-val)          ; pre-fault RO read
    (check-eq 49 (lle-phys-read32 0 (+ user0-log #x20)) dyn-val)          ; post-DABT intact!
    (check-eq 50 (lle-phys-read32 0 (+ user0-log #x24)) #x00000010)       ; post-DABT User mode
    (check-eq 51 (lle-phys-read32 0 (+ user0-log #x28)) 0)                ; OP_UNMAP rc == 0
    (check-eq 52 (lle-phys-read32 0 (+ dyn-pa #x00))    dyn-val)          ; PA #x20012000 intact!

    ;; 16) Verify SVC #0x32 -> ARM9 Process9 PXI Confirmation
    (check-eq 53 (lle-phys-read32 0 (+ kern-log #x34)) #x00000032)        ; SVC #0x32
    (check-eq 54 (lle-phys-read32 0 (+ kern-log #x38)) #x00070001)        ; pxi:pm handle
    (check-eq 55 (lle-phys-read32 0 (+ kern-log #x3C)) combined-digest)   ; combined-digest
    (check-eq 56 (lle-phys-read32 0 (+ kern-log #x40)) #x00000050)        ; GIC SPI #x50
    (check-eq 57 (lle-phys-read32 0 (+ kern-log #x44)) #x00000097)        ; PXI_SYNC11 byte #x97
    (check-eq 58 (lle-phys-read32 0 (+ kern-log #x48)) #x00000000)        ; Process9 result == 0
    (check-eq 59 (lle-phys-read32 0 (+ kern-log #x4C)) reply-digest)      ; reply-digest
    (check-eq 60 (lle-phys-read32 0 (+ user0-log #x2C)) user-digest)      ; user-digest
    (check-eq 61 (lle-phys-read32 0 (+ user0-log #x30)) #x00000010)       ; post-SVC #0x32 User mode
    (check-eq 62 (lle-phys-read32 0 (+ user0-log #x34)) #x00000000)       ; Process9 result == 0
    (check-eq 63 (lle-phys-read32 0 (+ user0-log #x38)) reply-digest)     ; reply-digest in TLS
    (check-eq 64 (lle-phys-read32 0 (+ user0-log #x3C)) #x00000000)       ; Core 0 on-CPU diff == 0
    (check-eq 65 (lle-phys-read32 1 (+ p9-log #x00))    #x00001000)       ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 66 (lle-phys-read32 1 (+ p9-log #x04))    #x000000B7)       ; PXI_SYNC9 byte #xB7
    (check-eq 67 (lle-phys-read32 1 (+ p9-log #x08))    #x00070080)       ; IPC header
    (check-eq 68 (lle-phys-read32 1 (+ p9-log #x0C))    combined-digest)  ; combined-digest on ARM9
    (check-eq 69 (lle-phys-read32 1 (+ p9-log #x10))    reply-digest)     ; reply-digest on ARM9
    (check-eq 70 (lle-phys-read32 1 (+ p9-log #x14))    #x00000000)       ; Process9 on-CPU diff == 0

    ;; 17) Verify Clean Final Hardware State
    (check-eq 71 *lle-fault* 0)
    (check-eq 72 (arm-irq-line *arm11-0*) 0)
    (check-eq 73 (arm-irq-line *arm11-1*) 0)
    (check-eq 74 (arm-irq-line *arm9*)    0)
    (check-eq 75 (lle-phys-read32 1 #x10001004) 0)                        ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 76 (lle-phys-read32 0 #x17E0010C) 1023)                     ; Core 0 GICC_IAR == 1023
    (setq *bus-master* 1)
    (check-eq 77 (lle-phys-read32 0 #x17E0010C) 1023)                     ; Core 1 GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 78 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-vmsa-asid-control-memory-svc-batch117)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_vmsa_asid_control_memory_svc_batch117 failed"))
  (say 0 "ctr_lle_live_native_firm_vmsa_asid_control_memory_svc_batch117: PASS")
  nil)

(main)
