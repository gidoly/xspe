;;;; live_native_firm_quad_arm11_reply_receive_event_aes_ctr_batch122.lisp - 3DS (CTR) LLE Batch 122:
;;;;   Live NATIVE_FIRM Quad-ARM11 Userland Server (SVC #0x4F ReplyAndReceive) +
;;;;   3 Concurrent Clients (SVC #0x32 SendSyncRequest + GIC SGI #3) +
;;;;   SVC #0x17/#0x18/#0x24 Event Sync (GIC SGI #2) + SVC #0x71/#0x2D/#0x23 Port/Session Table +
;;;;   ARM9 Process9 Hardware AES-128-CTR (#x10009000, IRQ9 #15) over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC #x17E AP=1 Kernel-only 1 MiB Sections;
;;;;        HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 Coarse Page Table #xFFF -> L2 Small Page
;;;;        #xF0 AP=1 Kernel-only) + SCTLR M=1, V=1 (HIVECS).
;;;;      - Each core sets disjoint SP_svc (#x1FFF0800 + (c+1)*#x200), per-core TPIDRURO TLS
;;;;        (#x1FF81000 + c*#x100), and drops to User mode (#x10) with disjoint SP_usr.
;;;;   2) Kernel Event + Named Service Port ("fs:U" = #x553A7366):
;;;;      - Core 0 creates completion event handle #x000E0001 via SVC #0x17 (CreateEvent) and
;;;;        registers named service port "fs:U" via SVC #0x71 (CreatePort -> #x00020001).
;;;;      - Cores 1..3 each run a negative SVC #0x2D (ConnectToPort "bad:") -> ERR_NOT_FOUND
;;;;        (#xD88007FA), then connect to "fs:U" -> unique session handles #x00010001..#x00010003.
;;;;   3) True Userland Server Loop (SVC #0x4F ReplyAndReceive) + 3 Clients (SVC #0x32):
;;;;      - Core 0 enters a User mode (#x10) server loop calling SVC #0x4F ReplyAndReceive.
;;;;      - Each client (Cores 1..3) writes a distinct request word into its TLS cmdbuf
;;;;        ([#x1FF81000 + core*#x100 + #x80..#x84]) and calls SVC #0x32 SendSyncRequest,
;;;;        acquiring the kernel IPC mailbox and waking Core 0 via GIC SGI #3 (#x00010003).
;;;;      - Core 0 receives the client command in its TLS, builds a 16-byte plaintext block,
;;;;        and forwards it via SVC #0x32(pxi_handle) -> PXI11->9 (IRQ9 #12, sync #xC2) to
;;;;        ARM9 Process9 for hardware AES-128-CTR encryption (#x10009000, slot #x11, mode 3,
;;;;        IN_BE|OUT_BE, IRQ9 #15) with per-client 128-bit CTR nonce.
;;;;      - ARM9 Process9 stores all 4 ciphertext words ct0..ct3 to FCRAM (#x20008000 + (c-1)*#x10)
;;;;        and replies (result=0, ct0, ct1) over PXI9->11 (GIC SPI #x50, sync #x92).
;;;;      - Core 0 loops SVC #0x4F to deliver each reply and receive the next request; after
;;;;        serving all 3 clients, Core 0 delivers the 3rd reply (SVC #0x4F reply-only),
;;;;        signals the completion event via SVC #0x18 (SignalEvent -> GIC SGI #2 #x000E0002),
;;;;        and parks cleanly in User mode (#x10).
;;;;      - Each client verifies its exact Python-verified AES-128-CTR ciphertext words ct0/ct1,
;;;;        closes its handle via SVC #0x23 (CloseHandle -> 0), verifies post-close SVC #0x32 ->
;;;;        ERR_INVALID_HANDLE (#xD8E007F7), waits on completion event via SVC #0x24
;;;;        (WaitSynchronization1 -> wakes on GIC SGI #2), and parks cleanly in User mode (#x10).
;;;;   4) Final Clean Hardware State:
;;;;      - All 4 ARM11 cores parked in User mode #x10, ARM9 parked in SVC mode #x13,
;;;;        *lle-fault* == 0, arm-irq-line == 0 on all 5 CPUs, IRQ9_IF == 0,
;;;;        GICC_IAR == 1023 on all 4 ARM11 cores, *lle-unmapped* == u0.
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

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7800100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrex (rt rn)
  (declare (type u32 rt rn))
  (emit-w (logior #xE1900F9F (ash (logand rn #xF) 16) (ash (logand rt #xF) 12)))
  nil)

(defun emit-strex (rd rt rn)
  (declare (type u32 rd rt rn))
  (emit-w (logior #xE1800F90 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rt #xF)))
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

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF)))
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

(defun emit-dmb-reg (tmp)
  (declare (type u32 tmp))
  (emit-mov tmp 0)
  (emit-mcr-p15 tmp 7 10 5)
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

;;; ---- Main Batch 122 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-reply-receive-event-aes-ctr-batch122 ()
  (lle-reset)
  (let ((u0              *lle-unmapped*)
        (insns11-0       *lle-insns*)
        (insns9-0        *lle-arm9-insns*)
        ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
        (ttbr0           #x20000000)
        (l2-vec          #x20004000)
        ;; FCRAM AES-128-CTR output buffer (3 clients x 16 bytes = 48 bytes)
        (aes-out         #x20008000)
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern        #x1FF80000)        ; Shared Quad-ARM11 NATIVE_FIRM kernel init
        (tls-base        #x1FF81000)        ; Per-core TPIDRURO TLS (#x100B x 4)
        (user-sp0        #x1FF81400)        ; Per-core SP_usr (+ (core+1)*#x100)
        (a11-user        #x1FF82000)        ; Shared Quad-ARM11 userland entry (server + clients)
        (kern-log        #x1FF83000)        ; Kernel SVC telemetry log
        (port-tab        #x1FF83200)        ; Kernel named port + event sync table
        (sess-tab        #x1FF83300)        ; Kernel per-core session table (4 x 16B)
        (ipc-box         #x1FF83400)        ; Kernel IPC mailbox (SVC #0x32 <-> SVC #0x4F)
        (user-log        #x1FF83800)        ; Per-core userland telemetry (#x80B x 4)
        (svc-sp0         #x1FFF0800)        ; Per-core SP_svc (+ (core+1)*#x200)
        (hivecs-pa       #x1FFF4000)        ; PA backing HIVECS VA #xFFFF0000 (AP=1)
        ;; ARM946E-S Process9 layout
        (p9-entry        #x08000000)        ; Process9 AES-128-CTR PXI service loop
        (p9-log          #x08001000)        ; Process9 telemetry log
        ;; Service / Handle / Error constants
        (port-fsu        #x553A7366)        ; "fs:U" (LE ASCII)
        (port-bad        #x3A646162)        ; "bad:" (LE ASCII)
        (evt-handle      #x000E0001)        ; SVC #0x17 CreateEvent handle
        (srv-port-h      #x00020001)        ; SVC #0x71 CreatePort server handle
        (pxi-handle      #x00030009)        ; Core 0 -> Process9 PXI handle
        (err-not-found   #xD88007FA)        ; ERR_NOT_FOUND
        (err-inv-handle  #xD8E007F7)        ; ERR_INVALID_HANDLE
        ;; Distinct client request words
        (req-w1          #x1111C101)
        (req-w2          #x2222C202)
        (req-w3          #x3333C303)
        ;; NIST FIPS-197 AES-128 key (slot #x11) & CTR nonce base
        (aes-k0          #x2B7E1516)
        (aes-k1          #x28AED2A6)
        (aes-k2          #xABF71588)
        (aes-k3          #x09CF4F3C)
        (aes-iv0         #xF0F1F2F3)
        (aes-iv1         #xF4F5F6F7)
        (aes-iv2         #xF8F9FAFB)
        (aes-iv3-base    #xFCFD0000)
        ;; Python-verified AES-128-CTR ciphertext words (BE words, IN_BE|OUT_BE):
        ;;   Client c (1..3):
        ;;     IV  = (F0F1F2F3, F4F5F6F7, F8F9FAFB, FCFD0000 | c)
        ;;     PT  = (req_w[c], 33445300 | c, 46535500 | c, B1220000 | c)
        (ct1-0           #xC324D217)
        (ct1-1           #x184683F6)
        (ct1-2           #x6C10F7FF)
        (ct1-3           #xFB7D97AA)
        (ct2-0           #x63CB9939)
        (ct2-1           #x83E6BBDF)
        (ct2-2           #x012A54E6)
        (ct2-3           #x4D8A94C2)
        (ct3-0           #x02E70156)
        (ct3-1           #x890642ED)
        (ct3-2           #xFA6CB121)
        (ct3-3           #xE55ACBFE)
        ;; Assembly-time park PCs
        (a11-park0       0)
        (a11-park-c      0)
        (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec aes-out a11-kern tls-base user-sp0 a11-user
                   kern-log port-tab sess-tab ipc-box user-log svc-sp0 hivecs-pa
                   p9-entry p9-log port-fsu port-bad evt-handle srv-port-h pxi-handle
                   err-not-found err-inv-handle req-w1 req-w2 req-w3
                   aes-k0 aes-k1 aes-k2 aes-k3 aes-iv0 aes-iv1 aes-iv2 aes-iv3-base
                   ct1-0 ct1-1 ct1-2 ct1-3 ct2-0 ct2-1 ct2-2 ct2-3 ct3-0 ct3-1 ct3-2 ct3-3
                   a11-park0 a11-park-c a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9) + GIC SGI #3 (Client SVC #0x32 wakeup)
    ;;    - Cores 1..3: GIC SGI #2 (Core 0 SVC #0x18 SignalEvent broadcast)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 3 0)
    (gic-enable-core-id 2 1)
    (gic-enable-core-id 2 2)
    (gic-enable-core-id 2 3)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11, #15 = AES) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, AES output buffer, TLS pages, kernel tables, and telemetry logs
    (lle-zero-range ttbr0 #x5000)
    (dotimes (i 16)
      (lle-phys-write32 0 (+ aes-out (* i 4)) 0))
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ port-tab (* i 4)) 0)
      (lle-phys-write32 0 (+ sess-tab (* i 4)) 0)
      (lle-phys-write32 0 (+ ipc-box  (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))

    ;; 4) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC): AP=1 Kernel-only 1 MiB Sections
    ;;    - #xFFF -> L2 l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))

    ;; 5) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handlers at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xC00))
    (setq *emit-pc* (+ hivecs-pa #x08))
    (emit-b (+ hivecs-pa #x040))            ; HIVECS SVC vector (+0x08) -> #xFFFF0040

    ;; 5a) SVC Dispatcher at PA #x1FFF4040 (VA #xFFFF0040):
    ;;     Preserves r4-r11, lr; r0-r3 pass SVC args in and return values out (3DS SVC ABI).
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr} (per-core SP_svc)
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x17)
    (emit-beq (+ hivecs-pa #x100))          ; SVC #0x17 -> CreateEvent
    (emit-cmp-imm 4 #x71)
    (emit-beq (+ hivecs-pa #x180))          ; SVC #0x71 -> CreatePort
    (emit-cmp-imm 4 #x2D)
    (emit-beq (+ hivecs-pa #x200))          ; SVC #0x2D -> ConnectToPort
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x320))          ; SVC #0x23 -> CloseHandle
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x400))          ; SVC #0x32 -> SendSyncRequest
    (emit-cmp-imm 4 #x4F)
    (emit-beq (+ hivecs-pa #x660))          ; SVC #0x4F -> ReplyAndReceive
    (emit-cmp-imm 4 #x18)
    (emit-beq (+ hivecs-pa #x820))          ; SVC #0x18 -> SignalEvent
    (emit-cmp-imm 4 #x24)
    (emit-beq (+ hivecs-pa #x920))          ; SVC #0x24 -> WaitSynchronization1
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x100))
      (error "SVC dispatcher overflow"))

    ;; 5b) SVC #0x17 (CreateEvent) at +0x100:
    ;;     Returns r0 = 0, r1 = evt-handle (#x000E0001)
    (setq *emit-pc* (+ hivecs-pa #x100))
    (emit-lit 8 port-tab)
    (emit-lit 1 evt-handle)
    (emit-str 1 8 #x08)                     ; port-tab[0x08] = evt-handle (#x000E0001)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x17
    (emit-str 1 11 #x04)                    ; kern-log[0x04] = #x000E0001
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x180))
      (error "SVC #0x17 handler overflow"))

    ;; 5c) SVC #0x71 (CreatePort) at +0x180:
    ;;     r0 = port_name_ptr ("fs:U") -> registers port, sets port_ready=1, returns r0=0, r1=#x00020001
    (setq *emit-pc* (+ hivecs-pa #x180))
    (emit-ldr 2 0 0)                        ; r2 = "fs:U" (#x553A7366)
    (emit-lit 8 port-tab)
    (emit-str 2 8 #x00)                     ; port-tab[0x00] = "fs:U"
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; port-tab[0x04] = 1 (port_ready)
    (emit-dmb-reg 3)
    (emit-str 4 11 #x08)                    ; kern-log[0x08] = #x71
    (emit-str 2 11 #x0C)                    ; kern-log[0x0C] = "fs:U"
    (emit-lit 1 srv-port-h)                 ; r1 = #x00020001
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x200))
      (error "SVC #0x71 handler overflow"))

    ;; 5d) SVC #0x2D (ConnectToPort) at +0x200:
    ;;     r1 = port_name_ptr -> returns r0=0, r1=#x00010000+core on "fs:U", else ERR_NOT_FOUND (#xD88007FA)
    (setq *emit-pc* (+ hivecs-pa #x200))
    (emit-ldr 2 1 0)                        ; r2 = port_name[0..3]
    (emit-ldr 3 1 4)                        ; r3 = port_name[4..7]
    (emit-lit 8 port-tab)
    (emit-ldr 6 8 #x04)                     ; port_ready == 1?
    (emit-cmp-imm 6 1)
    (emit-bne (+ hivecs-pa #x2C0))
    (emit-ldr 6 8 #x00)                     ; registered port name ("fs:U")
    (emit-cmp-reg 2 6)
    (emit-bne (+ hivecs-pa #x2C0))
    (emit-cmp-imm 3 0)
    (emit-bne (+ hivecs-pa #x2C0))
    ;; Match! Allocate deterministic unique session handle #x00010000 + core_id
    (emit-lit 6 #x00010000)
    (emit-add-reg 6 6 9)                    ; r6 = #x00010001..#x00010003
    (emit-lit 7 sess-tab)
    (emit-add-lsl 7 7 9 4)                  ; r7 = sess-tab + core_id * #x10
    (emit-str 6 7 #x00)                     ; sess[core].handle = #x00010000 + core
    (emit-mov 3 1)
    (emit-str 3 7 #x04)                     ; sess[core].state  = 1 (open)
    (emit-str 2 7 #x08)                     ; sess[core].port   = "fs:U"
    ;; Atomically increment port-tab[0x14] (connect_count)
    (emit-add-imm 7 8 #x14)
    (let ((c-inc *emit-pc*))
      (declare (type u32 c-inc))
      (emit-ldrex 2 7)
      (emit-add-imm 2 2 1)
      (emit-strex 3 2 7)
      (emit-cmp-imm 3 0)
      (emit-bne c-inc))
    (emit-add-imm 7 11 #x10)
    (emit-str-idx4 6 7 9)                   ; kern-log[0x10 + core*4] = handle
    (emit-mov-reg 1 6)                      ; r1 = session handle
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x2C0))
      (error "SVC #0x2D match path overflow"))
    ;; Not-found path at +0x2C0
    (setq *emit-pc* (+ hivecs-pa #x2C0))
    (emit-add-imm 7 8 #x18)                 ; &port-tab[0x18] (neg_connect_count)
    (let ((nc-inc *emit-pc*))
      (declare (type u32 nc-inc))
      (emit-ldrex 2 7)
      (emit-add-imm 2 2 1)
      (emit-strex 3 2 7)
      (emit-cmp-imm 3 0)
      (emit-bne nc-inc))
    (emit-lit 0 err-not-found)              ; r0 = #xD88007FA
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x320))
      (error "SVC #0x2D handler overflow"))

    ;; 5e) SVC #0x23 (CloseHandle) at +0x320:
    ;;     r0 = handle -> clears sess-tab[core], returns r0=0, else ERR_INVALID_HANDLE
    (setq *emit-pc* (+ hivecs-pa #x320))
    (emit-lit 7 sess-tab)
    (emit-add-lsl 7 7 9 4)                  ; r7 = sess-tab + core * #x10
    (emit-ldr 2 7 #x04)                     ; state == 1?
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x3D0))
    (emit-ldr 3 7 #x00)                     ; handle == r0?
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x3D0))
    (emit-mov 2 0)
    (emit-str 2 7 #x00)                     ; clear handle
    (emit-str 2 7 #x04)                     ; clear state (closed)
    (emit-lit 8 port-tab)
    (emit-add-imm 8 8 #x1C)                 ; &port-tab[0x1C] (close_count)
    (let ((cl-inc *emit-pc*))
      (declare (type u32 cl-inc))
      (emit-ldrex 2 8)
      (emit-add-imm 2 2 1)
      (emit-strex 3 2 8)
      (emit-cmp-imm 3 0)
      (emit-bne cl-inc))
    (emit-add-imm 7 11 #x20)
    (emit-str-idx4 0 7 9)                   ; kern-log[0x20 + core*4] = closed handle
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x3D0))
      (error "SVC #0x23 match path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x3D0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x400))
      (error "SVC #0x23 handler overflow"))

    ;; 5f) SVC #0x32 (SendSyncRequest) at +0x400:
    ;;     - r0 == pxi-handle (#x00030009): Core 0 -> ARM9 Process9 over PXI11->9 (IRQ9 #12)
    ;;     - r0 == open client session: acquires ipc-box, wakes Core 0 via GIC SGI #3, waits reply
    ;;     - else: ERR_INVALID_HANDLE (#xD8E007F7)
    (setq *emit-pc* (+ hivecs-pa #x400))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-beq (+ hivecs-pa #x540))          ; Core 0 -> Process9 PXI path
    ;; Client session path: validate open handle in sess-tab[core]
    (emit-lit 7 sess-tab)
    (emit-add-lsl 7 7 9 4)                  ; r7 = sess-tab + core * #x10
    (emit-ldr 2 7 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x600))          ; closed -> ERR_INVALID_HANDLE
    (emit-ldr 3 7 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x600))
    ;; Acquire ipc_lock at [ipc-box + #x00] via LDREX/STREX
    (emit-lit 8 ipc-box)
    (let ((ipc-acq *emit-pc*))
      (declare (type u32 ipc-acq))
      (emit-ldrex 2 8)
      (emit-cmp-imm 2 0)
      (emit-bne ipc-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 8)
      (emit-cmp-imm 6 0)
      (emit-bne ipc-acq))
    (emit-dmb-reg 2)
    ;; Wait until Core 0 server is waiting in SVC #0x4F receive WFI (srv_ready == 1)
    (let ((wait-srv *emit-pc*))
      (declare (type u32 wait-srv))
      (emit-ldr 2 8 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne wait-srv))
    ;; Populate request fields in ipc-box from client TLS ([r5 + #x80..#x84])
    (emit-mov 2 0)
    (emit-str 2 8 #x1C)                     ; ipc.reply_ready = 0
    (emit-str 0 8 #x0C)                     ; ipc.req_handle = handle
    (emit-str 9 8 #x10)                     ; ipc.req_core   = core_id (1..3)
    (emit-ldr 2 5 #x80) (emit-str 2 8 #x14) ; ipc.req_cmd0   = cmdbuf[0]
    (emit-ldr 2 5 #x84) (emit-str 2 8 #x18) ; ipc.req_cmd1   = cmdbuf[1] (distinct req_w)
    (emit-dmb-reg 2)
    (emit-mov 2 1)
    (emit-str 2 8 #x08)                     ; ipc.req_valid  = 1
    (emit-dmb-reg 2)
    ;; Trigger GIC SGI #3 to Core 0 (GICD_SGIR = #x00010003) -> wakes Core 0 SVC #0x4F!
    (emit-lit 6 #x17E01000)
    (emit-lit 7 #x00010003)
    (emit-str 7 6 #xF00)
    ;; Wait until Core 0 delivers reply (ipc.reply_ready == 1)
    (let ((wait-rep *emit-pc*))
      (declare (type u32 wait-rep))
      (emit-ldr 2 8 #x1C)
      (emit-cmp-imm 2 1)
      (emit-bne wait-rep))
    (emit-dmb-reg 2)
    ;; Copy reply into client TLS ([r5 + #x80..#x8C])
    (emit-ldr 2 8 #x20) (emit-str 2 5 #x80) ; cmdbuf[0] = #x000500C0
    (emit-ldr 2 8 #x24) (emit-str 2 5 #x84) ; cmdbuf[1] = result (0)
    (emit-ldr 2 8 #x28) (emit-str 2 5 #x88) ; cmdbuf[2] = AES-128-CTR ct0
    (emit-ldr 2 8 #x2C) (emit-str 2 5 #x8C) ; cmdbuf[3] = AES-128-CTR ct1
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 8 #x1C)                     ; ack reply consumed (ipc.reply_ready = 0)
    (emit-dmb-reg 2)
    (emit-str 2 8 #x00)                     ; release ipc_lock = 0
    (emit-dmb-reg 2)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x540))
      (error "SVC #0x32 client path overflow"))

    ;; Core 0 -> ARM9 Process9 PXI path at +0x540
    (setq *emit-pc* (+ hivecs-pa #x540))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; PXI_SEND11[0] = client_id (1..3)
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; PXI_SEND11[1] = pt0
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; PXI_SEND11[2] = pt1
    (emit-ldr 2 5 #x8C) (emit-str 2 4 #x08) ; PXI_SEND11[3] = pt2
    (emit-ldr 2 5 #x90) (emit-str 2 4 #x08) ; PXI_SEND11[4] = pt3
    (emit-lit 1 #xA000C200)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xC2
    (emit-str 1 4 #x00)                     ; PXI_SYNC11 -> wakes ARM9 Process9
    ;; Wait in WFI for ARM9 Process9 AES-128-CTR reply (GIC SPI #x50)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x92
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x92
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = ct0
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11[2] = ct1
    (emit-lit 1 #x000500C0)
    (emit-str 1 5 #x80)                     ; Core 0 TLS cmdbuf[0] = #x000500C0
    (emit-str 6 5 #x84)                     ; Core 0 TLS cmdbuf[1] = result (0)
    (emit-str 7 5 #x88)                     ; Core 0 TLS cmdbuf[2] = ct0
    (emit-str 8 5 #x8C)                     ; Core 0 TLS cmdbuf[3] = ct1
    (emit-ldr 2 11 #x68)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x68)                    ; kern-log[0x68] = pxi_count (reaches 3)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x600))
      (error "SVC #0x32 PXI path overflow"))

    ;; Invalid / closed handle path at +0x600
    (setq *emit-pc* (+ hivecs-pa #x600))
    (emit-lit 8 port-tab)
    (emit-add-imm 8 8 #x20)                 ; &port-tab[0x20] (inv_handle_count)
    (let ((ih-inc *emit-pc*))
      (declare (type u32 ih-inc))
      (emit-ldrex 2 8)
      (emit-add-imm 2 2 1)
      (emit-strex 3 2 8)
      (emit-cmp-imm 3 0)
      (emit-bne ih-inc))
    (emit-lit 0 err-inv-handle)             ; r0 = #xD8E007F7
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x660))
      (error "SVC #0x32 handler overflow"))

    ;; 5g) SVC #0x4F (ReplyAndReceive) at +0x660:
    ;;     r0 = reply_target_handle (0 if none), r1 = recv_flag (1=receive next, 0=reply-only)
    ;;     Returns r0=0, r1=req_handle (or 0), r2=req_core (or 0)
    (setq *emit-pc* (+ hivecs-pa #x660))
    (emit-lit 8 ipc-box)
    (emit-ldr 2 11 #x70)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x70)                    ; kern-log[0x70] = svc4f_count (reaches 4)
    ;; Reply phase (skip if r0 == 0)
    (emit-cmp-imm 0 0)
    (emit-beq (+ hivecs-pa #x710))
    (emit-ldr 2 5 #x80) (emit-str 2 8 #x20) ; ipc.reply_cmd0 = TLS[0x80]
    (emit-ldr 2 5 #x84) (emit-str 2 8 #x24) ; ipc.reply_cmd1 = TLS[0x84]
    (emit-ldr 2 5 #x88) (emit-str 2 8 #x28) ; ipc.reply_cmd2 = TLS[0x88] (ct0)
    (emit-ldr 2 5 #x8C) (emit-str 2 8 #x2C) ; ipc.reply_cmd3 = TLS[0x8C] (ct1)
    (emit-dmb-reg 2)
    (emit-mov 2 1)
    (emit-str 2 8 #x1C)                     ; ipc.reply_ready = 1
    (emit-dmb-reg 2)
    ;; Wait until client consumes reply (ipc.reply_ready == 0)
    (let ((wait-ack *emit-pc*))
      (declare (type u32 wait-ack))
      (emit-ldr 2 8 #x1C)
      (emit-cmp-imm 2 0)
      (emit-bne wait-ack))
    (emit-ldr 2 11 #x74)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x74)                    ; kern-log[0x74] = reply_count (reaches 3)
    (when (> *emit-pc* (+ hivecs-pa #x710))
      (error "SVC #0x4F reply phase overflow"))

    ;; Receive phase at +0x710 (skip if r1 == 0)
    (setq *emit-pc* (+ hivecs-pa #x710))
    (emit-cmp-imm 1 0)
    (emit-beq (+ hivecs-pa #x7E0))          ; reply-only -> return
    (emit-mov 2 0)
    (emit-str 2 8 #x08)                     ; ipc.req_valid = 0
    (emit-dmb-reg 2)
    (emit-mov 2 1)
    (emit-str 2 8 #x04)                     ; ipc.srv_ready = 1
    (emit-dmb-reg 2)
    ;; Wait in WFI for client GIC SGI #3
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR (SGI #3)
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-mov 2 0)
    (emit-str 2 8 #x04)                     ; ipc.srv_ready = 0
    (emit-dmb-reg 2)
    (emit-lit 6 #x000003FF)
    (emit-and-reg 2 3 6)                    ; r2 = IRQ ID (must be 3 = SGI #3)
    (emit-ldr 6 8 #x0C)                     ; r6 = req_handle (#x00010001..#x00010003)
    (emit-ldr 7 8 #x10)                     ; r7 = req_core   (1..3)
    (emit-add-imm 3 11 #x30)
    (emit-str-idx4 2 3 7)                   ; kern-log[0x30 + req_core*4] = 3 (SGI #3)
    (emit-ldr 2 8 #x14) (emit-str 2 5 #x80) ; Core 0 TLS[0x80] = req_cmd0
    (emit-ldr 2 8 #x18) (emit-str 2 5 #x84) ; Core 0 TLS[0x84] = req_cmd1
    (emit-ldr 2 11 #x78)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x78)                    ; kern-log[0x78] = recv_count (reaches 3)
    (emit-mov 0 0)
    (emit-mov-reg 1 6)                      ; r1 = req_handle
    (emit-mov-reg 2 7)                      ; r2 = req_core
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x7E0))
      (error "SVC #0x4F receive phase overflow"))
    ;; Reply-only return at +0x7E0
    (setq *emit-pc* (+ hivecs-pa #x7E0))
    (emit-mov 0 0)
    (emit-mov 1 0)
    (emit-mov 2 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x820))
      (error "SVC #0x4F handler overflow"))

    ;; 5h) SVC #0x18 (SignalEvent) at +0x820:
    ;;     Waits until waiters_ready == 3, sets event_signaled = 1, broadcasts GIC SGI #2 (#x000E0002)
    (setq *emit-pc* (+ hivecs-pa #x820))
    (emit-str 4 11 #x80)                    ; kern-log[0x80] = #x18
    (emit-str 0 11 #x84)                    ; kern-log[0x84] = evt-handle (#x000E0001)
    (emit-lit 8 port-tab)
    (let ((wait3 *emit-pc*))
      (declare (type u32 wait3))
      (emit-ldr 6 8 #x0C)                   ; waiters_ready
      (emit-cmp-imm 6 3)
      (emit-bne wait3))
    (emit-str 6 11 #x88)                    ; kern-log[0x88] = 3
    (emit-mov 6 1)
    (emit-str 6 8 #x10)                     ; port-tab[0x10] = 1 (event_signaled)
    (emit-dmb-reg 2)
    (emit-lit 6 #x17E01000)                 ; GICD base
    (emit-lit 7 #x000E0002)                 ; filter=0, target=Cores 1..3 (#x0E), SGI #2
    (emit-str 7 11 #x8C)                    ; kern-log[0x8C] = #x000E0002
    (emit-str 7 6 #xF00)                    ; GICD_SGIR -> wakes Cores 1..3 from WFI!
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x920))
      (error "SVC #0x18 handler overflow"))

    ;; 5i) SVC #0x24 (WaitSynchronization1) at +0x920:
    ;;     Atomically increments waiters_ready, enters WFI for GIC SGI #2, acks GICC_IAR/EOIR
    (setq *emit-pc* (+ hivecs-pa #x920))
    (emit-add-imm 6 11 #x40)
    (emit-str-idx4 0 6 9)                   ; kern-log[0x40 + core*4] = evt-handle
    (emit-lit 8 port-tab)
    (emit-add-imm 8 8 #x0C)                 ; &port-tab[0x0C] (waiters_ready)
    (let ((w-inc *emit-pc*))
      (declare (type u32 w-inc))
      (emit-ldrex 6 8)
      (emit-add-imm 6 6 1)
      (emit-strex 7 6 8)
      (emit-cmp-imm 7 0)
      (emit-bne w-inc))
    (emit-dmb-reg 2)
    ;; Park in WFI waiting for Core 0's GIC SGI #2 broadcast
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x00000002
    (emit-add-imm 6 11 #x50)
    (emit-str-idx4 3 6 9)                   ; kern-log[0x50 + core*4] = #x00000002
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x00000002
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xC00))
      (error "SVC #0x24 handler overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS literal pool overflow"))

    ;; 6) Assemble Shared Quad-ARM11 NATIVE_FIRM Kernel Init at #x1FF80000 (lit #x1FF80300)
    (setq *emit-arm9* 0 *emit-pc* a11-kern *emit-lit* (+ a11-kern #x300))
    (emit-mrc-p15 5 0 0 5)                  ; r5 = MPIDR core_id (0..3)
    (emit-add-imm 6 5 1)
    (emit-lit 13 svc-sp0)
    (emit-add-lsl 13 13 6 9)                ; SP_svc = svc-sp0 + (core+1)*#x200
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)                  ; TTBCR = 0
    (emit-lit 0 ttbr0)
    (emit-mcr-p15 0 2 0 0)                  ; TTBR0 = #x20000000
    (emit-mov 0 1)
    (emit-mcr-p15 0 3 0 0)                  ; DACR = 1 (Dom0=Client)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)                  ; TLBIALL
    (emit-lit 0 #x00052079)                 ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)
    ;; Set per-core TPIDRURO = tls-base (#x1FF81000) + core_id * #x100
    (emit-lit 2 tls-base)
    (emit-add-lsl 2 2 5 8)
    (emit-mcr-p15 2 13 0 3)
    (emit-str 5 2 #x00)                     ; [TLS + #x00] = core_id
    ;; Only Core 0 initializes PXI11 FIFO + PXI_SYNC11 IRQ_EN
    (emit-cmp-imm 5 0)
    (let ((skip-pxi (+ *emit-pc* 24)))
      (declare (type u32 skip-pxi))
      (emit-bne skip-pxi)
      (emit-lit 4 #x10163000)
      (emit-lit 0 #x00008000)
      (emit-str 0 4 #x04)
      (emit-lit 0 #x80000000)
      (emit-str 0 4 #x00)
      (when (/= *emit-pc* skip-pxi)
        (error "skip-pxi offset mismatch")))
    ;; Drop to User Mode (#xD0 -> CPSR[4:0]=#x10) with per-core SP_usr and enter a11-user
    (emit-lit 3 user-sp0)
    (emit-add-lsl 3 3 6 8)
    (emit-lit 1 a11-user)
    (emit-msr-cpsr-c #xD0)
    (emit-mov-reg 13 3)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x300))
      (error "ARM11 kernel init overflow"))

    ;; 7) Assemble Quad-ARM11 Userland (Core 0 Server + Cores 1..3 Clients) at #x1FF82000 (lit #x1FF82600)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x600))
    (emit-mov 8 0)                          ; r8 = per-core userland on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO (#x1FF81000 + core*#x100)
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (0..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core_id * #x80
    ;; Verify User Mode (#x10) and distinct TPIDRURO TLS pointer
    (emit-str 5 11 #x00)                    ; user-log[core][0x00] = core_id
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[core][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[core][0x08] = TPIDRURO
    (emit-lit 0 tls-base)
    (emit-add-lsl 0 0 5 8)
    (emit-eor 1 4 0)
    (emit-orr 8 8 1)
    ;; Branch: Core 0 -> Userland Server; Cores 1..3 -> Userland Clients (+0x240)
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-user #x240))

    ;; 7a) Core 0 Userland "fs:U" Server (Mode #x10):
    ;;     1. SVC #0x17 CreateEvent -> evt-handle (#x000E0001) in r6
    (emit-mov 0 0)
    (emit-swi #x17)
    (emit-mov-reg 2 0)
    (emit-mov-reg 6 1)                      ; r6 = evt-handle (#x000E0001)
    (emit-str 2 11 #x0C)                    ; user-log[0][0x0C] = create_evt rc (0)
    (emit-chk-reg 2 0)
    (emit-str 6 11 #x10)                    ; user-log[0][0x10] = evt-handle (#x000E0001)
    (emit-chk-reg 6 evt-handle)
    ;;     2. SVC #0x71 CreatePort("fs:U") -> srv-port-h (#x00020001)
    (emit-lit 2 port-fsu) (emit-str 2 4 #x40)
    (emit-mov 2 0)        (emit-str 2 4 #x44)
    (emit-add-imm 0 4 #x40)
    (emit-swi #x71)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 2 11 #x14)                    ; user-log[0][0x14] = create_port rc (0)
    (emit-chk-reg 2 0)
    (emit-str 3 11 #x18)                    ; user-log[0][0x18] = srv-port-h (#x00020001)
    (emit-chk-reg 3 srv-port-h)
    ;;     3. Server loop: SVC #0x4F ReplyAndReceive x3 + ARM9 Process9 AES-128-CTR
    (emit-mov 7 0)                          ; r7 = reply_target_handle (0 initially)
    (emit-mov 9 0)                          ; r9 = served_count (0..3)
    (let ((srv-loop *emit-pc*))
      (declare (type u32 srv-loop))
      (emit-mov-reg 0 7)                    ; r0 = reply_target_handle
      (emit-mov 1 1)                        ; r1 = recv_flag = 1
      (emit-swi #x4F)
      (emit-mov-reg 3 0)                    ; r3 = rc (0)
      (emit-mov-reg 7 1)                    ; r7 = new req_handle (#x00010001..#x00010003)
      (emit-mov-reg 10 2)                   ; r10 = req_core (1..3)
      (emit-chk-reg 3 0)
      ;; Verify incoming IPC header (#x00050040) and load client req_w from Core 0 TLS
      (emit-ldr 2 4 #x80)
      (emit-chk-reg 2 #x00050040)
      (emit-ldr 3 4 #x84)                   ; r3 = client req_w
      ;; Build 16-byte plaintext block in Core 0 TLS for Process9 AES-128-CTR
      (emit-str 10 4 #x80)                  ; [TLS+0x80] = client_id (1..3)
      (emit-str 3  4 #x84)                  ; [TLS+0x84] = pt0 (req_w)
      (emit-lit 2 #x33445300) (emit-orr 2 2 10) (emit-str 2 4 #x88) ; pt1
      (emit-lit 2 #x46535500) (emit-orr 2 2 10) (emit-str 2 4 #x8C) ; pt2
      (emit-lit 2 #xB1220000) (emit-orr 2 2 10) (emit-str 2 4 #x90) ; pt3
      ;; Forward to ARM9 Process9 over PXI via SVC #0x32(pxi-handle)
      (emit-lit 0 pxi-handle)
      (emit-swi #x32)
      (emit-mov-reg 2 0)
      (emit-chk-reg 2 0)
      ;; Log ct0 ([TLS+0x88]) into user-log[0][0x1C + (client_id-1)*4]
      (emit-ldr 2 4 #x88)
      (emit-sub-imm 3 10 1)
      (emit-add-imm 0 11 #x1C)
      (emit-str-idx4 2 0 3)
      (emit-add-imm 9 9 1)
      (emit-cmp-imm 9 3)
      (emit-bne srv-loop))
    ;;     4. Final 3rd reply (SVC #0x4F reply-only: r0 = 3rd client handle, r1 = 0)
    (emit-mov-reg 0 7)
    (emit-mov 1 0)
    (emit-swi #x4F)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    ;;     5. Signal completion event via SVC #0x18 SignalEvent(evt-handle)
    (emit-mov-reg 0 6)
    (emit-swi #x18)
    (emit-mov-reg 2 0)
    (emit-str 9 11 #x28)                    ; user-log[0][0x28] = 3 (served_count)
    (emit-str 2 11 #x2C)                    ; user-log[0][0x2C] = signal rc (0)
    (emit-chk-reg 2 0)
    ;;     6. Verify final User mode (#x10), log on-CPU diff, and park
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x30)                    ; user-log[0][0x30] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x34)                    ; user-log[0][0x34] = Core 0 on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x240))
      (error "Core 0 userland server overflow"))

    ;; 7b) Cores 1..3 Userland Clients (Mode #x10) at +0x240:
    (setq *emit-pc* (+ a11-user #x240))
    ;;     1. Wait until Core 0 has registered port "fs:U" (port-tab[0x04] == 1)
    (emit-lit 9 port-tab)
    (let ((wait-port *emit-pc*))
      (declare (type u32 wait-port))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne wait-port))
    ;;     2. Negative ConnectToPort("bad:") -> ERR_NOT_FOUND (#xD88007FA)
    (emit-lit 2 port-bad) (emit-str 2 4 #x40)
    (emit-mov 2 0)        (emit-str 2 4 #x44)
    (emit-mov 0 0)
    (emit-add-imm 1 4 #x40)
    (emit-swi #x2D)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x0C)                    ; user-log[c][0x0C] = #xD88007FA
    (emit-chk-reg 2 err-not-found)
    ;;     3. Positive ConnectToPort("fs:U") -> unique handle #x00010001..#x00010003
    (emit-lit 2 port-fsu) (emit-str 2 4 #x40)
    (emit-mov 2 0)        (emit-str 2 4 #x44)
    (emit-mov 0 0)
    (emit-add-imm 1 4 #x40)
    (emit-swi #x2D)
    (emit-mov-reg 2 0)
    (emit-mov-reg 6 1)                      ; r6 = session handle (#x00010001..#x00010003)
    (emit-str 2 11 #x10)                    ; user-log[c][0x10] = connect rc (0)
    (emit-chk-reg 2 0)
    (emit-str 6 11 #x14)                    ; user-log[c][0x14] = handle
    (emit-lit 0 #x00010000)
    (emit-add-reg 0 0 5)
    (emit-eor 1 6 0)
    (emit-orr 8 8 1)
    ;;     4. Select per-client (req_w -> r2, exp_ct0 -> r7, exp_ct1 -> r10)
    (emit-cmp-imm 5 1)
    (emit-beq (+ a11-user #x360))
    (emit-cmp-imm 5 2)
    (emit-beq (+ a11-user #x380))
    ;; Core 3 constants
    (emit-lit 2 req-w3)
    (emit-lit 7 ct3-0)
    (emit-lit 10 ct3-1)
    (emit-b (+ a11-user #x3A0))
    (when (> *emit-pc* (+ a11-user #x360))
      (error "Client connect block overflow"))
    (setq *emit-pc* (+ a11-user #x360))
    ;; Core 1 constants
    (emit-lit 2 req-w1)
    (emit-lit 7 ct1-0)
    (emit-lit 10 ct1-1)
    (emit-b (+ a11-user #x3A0))
    (setq *emit-pc* (+ a11-user #x380))
    ;; Core 2 constants
    (emit-lit 2 req-w2)
    (emit-lit 7 ct2-0)
    (emit-lit 10 ct2-1)
    (emit-b (+ a11-user #x3A0))
    ;;     5. SendSyncRequest(handle) with distinct req_w in TLS -> Core 0 -> Process9 AES-128-CTR
    (setq *emit-pc* (+ a11-user #x3A0))
    (emit-lit 3 #x00050040)
    (emit-str 3 4 #x80)                     ; [TLS+0x80] = #x00050040
    (emit-str 2 4 #x84)                     ; [TLS+0x84] = req_w[c]
    (emit-mov-reg 0 6)                      ; r0 = session handle
    (emit-swi #x32)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 #x000500C0)
    (emit-ldr 2 4 #x84) (emit-chk-reg 2 0)
    ;; Verify exact Python-verified AES-128-CTR ciphertext words ct0 & ct1
    (emit-ldr 2 4 #x88)                     ; r2 = ct0
    (emit-ldr 3 4 #x8C)                     ; r3 = ct1
    (emit-str 2 11 #x18)                    ; user-log[c][0x18] = ct0
    (emit-str 3 11 #x1C)                    ; user-log[c][0x1C] = ct1
    (emit-eor 1 2 7)  (emit-orr 8 8 1)      ; verify ct0 == exp_ct0
    (emit-eor 1 3 10) (emit-orr 8 8 1)      ; verify ct1 == exp_ct1
    ;;     6. CloseHandle(handle) + verify post-close SVC #0x32 -> ERR_INVALID_HANDLE (#xD8E007F7)
    (emit-mov-reg 0 6)
    (emit-swi #x23)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x20)                    ; user-log[c][0x20] = close rc (0)
    (emit-chk-reg 2 0)
    (emit-mov-reg 0 6)
    (emit-swi #x32)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x24)                    ; user-log[c][0x24] = #xD8E007F7
    (emit-chk-reg 2 err-inv-handle)
    ;;     7. WaitSynchronization1(evt-handle) -> wakes on Core 0's SVC #0x18 GIC SGI #2
    (emit-ldr 0 9 #x08)                     ; r0 = port-tab[0x08] = evt-handle (#x000E0001)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x28)                    ; user-log[c][0x28] = wait rc (0)
    (emit-chk-reg 2 0)
    (emit-ldr 2 9 #x10)                     ; port-tab[0x10] = event_signaled (1)
    (emit-str 2 11 #x2C)                    ; user-log[c][0x2C] = 1
    (emit-chk-reg 2 1)
    ;;     8. Verify final User mode (#x10), log on-CPU diff, and park
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x30)                    ; user-log[c][0x30] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x34)                    ; user-log[c][0x34] = client on-CPU diff (0)
    (setq a11-park-c *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x600))
      (error "Client userland overflow"))
    (when (> *emit-lit* (+ a11-user #xC00))
      (error "Userland literal pool overflow"))

    ;; 8) Assemble ARM946E-S Process9 Hardware AES-128-CTR Service Loop at #x08000000 (lit #x08000400)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x400))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 5 #x10009000)                 ; r5 = AES engine base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08001000)
    ;; Load NIST FIPS-197 AES-128 key into slot #x11 via AES_KEYSEL/KEYCNT + AES_KEYFIFO
    (emit-lit 0 #x00009111)                 ; KEYSEL=#x11 | KEYCNT=(#x80 | #x11)
    (emit-str 0 5 #x10)
    (emit-lit 0 aes-k0) (emit-str 0 5 #x100)
    (emit-lit 0 aes-k1) (emit-str 0 5 #x100)
    (emit-lit 0 aes-k2) (emit-str 0 5 #x100)
    (emit-lit 0 aes-k3) (emit-str 0 5 #x100)
    (emit-mov 12 0)                         ; r12 = served_cnt (0..3)
    ;; Service loop: serves 3 PXI AES-128-CTR requests, waking on IRQ9 #12 each time
    (let ((p9-loop *emit-pc*))
      (declare (type u32 p9-loop))
      ;; Ack PXI_SYNC11 (IRQ9 #12 = #x00001000)
      (emit-ldr 3 10 #x04)
      (emit-str 3 10 #x04)                  ; W1C ack IRQ9 #12
      (emit-chk-reg 3 #x00001000)
      ;; Verify PXI_SYNC9 byte 0 == #xC2
      (emit-ldrb 2 4 #x00)
      (emit-chk-reg 2 #xC2)
      ;; Pop client_id (1..3) from PXI_RECV9
      (emit-ldr 6 4 #x0C)                   ; r6 = client_id (1..3)
      ;; Program per-client 128-bit AES-128-CTR nonce into AES_CTR (#x10009020..#x1000902C)
      (emit-lit 0 aes-iv0) (emit-str 0 5 #x20)
      (emit-lit 0 aes-iv1) (emit-str 0 5 #x24)
      (emit-lit 0 aes-iv2) (emit-str 0 5 #x28)
      (emit-lit 0 aes-iv3-base)
      (emit-orr 0 0 6)
      (emit-str 0 5 #x2C)                   ; AES_CTR[3] = #xFCFD0000 | client_id
      ;; Program AES_BLKCNT = 1 block & AES_CNT = START | IRQ_EN | MODE=3 (CTR) | IN_BE | OUT_BE | FLUSH
      (emit-lit 0 #x00010000)
      (emit-str 0 5 #x04)
      (emit-lit 0 #xD8C00C00)
      (emit-str 0 5 #x00)
      ;; Stream 4 plaintext words from PXI_RECV9 straight into AES_WRFIFO (#x10009008)
      (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08) ; pt0
      (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08) ; pt1
      (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08) ; pt2
      (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08) ; pt3 -> runs hardware AES-128-CTR & raises IRQ9 #15!
      ;; Verify & W1C-ack AES IRQ9 #15 (#x00008000)
      (emit-ldr 3 10 #x04)
      (emit-str 3 10 #x04)
      (emit-chk-reg 3 #x00008000)
      ;; Store all 4 ciphertext words ct0..ct3 to FCRAM aes-out + (client_id - 1) * #x10
      (emit-sub-imm 0 6 1)
      (emit-lit 2 aes-out)
      (emit-add-lsl 2 2 0 4)
      (emit-ldr 7 5 #x0C) (emit-str 7 2 #x00) ; ct0
      (emit-ldr 9 5 #x0C) (emit-str 9 2 #x04) ; ct1
      (emit-ldr 3 5 #x0C) (emit-str 3 2 #x08) ; ct2
      (emit-ldr 3 5 #x0C) (emit-str 3 2 #x0C) ; ct3
      ;; Log ct0 per client in p9-log[0x10 + (client_id - 1)*4]
      (emit-sub-imm 0 6 1)
      (emit-add-imm 2 11 #x10)
      (emit-str-idx4 7 2 0)
      ;; Reply (result=r8, ct0=r7, ct1=r9) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x92)
      (emit-str 8 4 #x08)
      (emit-str 7 4 #x08)
      (emit-str 9 4 #x08)
      (emit-lit 1 #xA0009200)
      (emit-str 1 4 #x00)
      ;; Increment served_cnt; if < 3, WFI for next PXI request
      (emit-add-imm 12 12 1)
      (emit-cmp-imm 12 3)
      (let ((p9-done (+ *emit-pc* 12)))
        (declare (type u32 p9-done))
        (emit-beq p9-done)
        (emit-wfi)
        (emit-b p9-loop)
        (when (/= *emit-pc* p9-done)
          (error "p9-done offset mismatch"))))
    (emit-str 12 11 #x00)                   ; p9-log[0x00] = 3 (served_cnt)
    (emit-str 8  11 #x04)                   ; p9-log[0x04] = 0 (Process9 on-CPU diff)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x400))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #x800))
      (error "ARM9 literal pool overflow"))

    ;; 9) Launch all 4 ARM11 cores in NATIVE_FIRM SVC (#xD3) and ARM9 Process9 halted in WFI
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) a11-kern (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) a11-kern (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) a11-kern (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; 10) Step live 5-CPU execution with generous budget until all 5 CPUs park cleanly
    (dotimes (i 6000) (lle-step))

    ;; 11) Verify all 5 CPUs executed live code and parked cleanly (4x ARM11 User #x10, ARM9 SVC #x13)
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park0)
    (check-eq 4  (arm-pc *arm11-1*) a11-park-c)
    (check-eq 5  (arm-pc *arm11-2*) a11-park-c)
    (check-eq 6  (arm-pc *arm11-3*) a11-park-c)
    (check-eq 7  (arm-pc *arm9*)    a9-park)
    (check-eq 8  (arm-halted *arm11-0*) 0)
    (check-eq 9  (arm-halted *arm11-1*) 0)
    (check-eq 10 (arm-halted *arm11-2*) 0)
    (check-eq 11 (arm-halted *arm11-3*) 0)
    (check-eq 12 (arm-halted *arm9*)    0)
    (check-eq 13 (logand (arm-cpsr *arm11-0*) #x1F) #x10)
    (check-eq 14 (logand (arm-cpsr *arm11-1*) #x1F) #x10)
    (check-eq 15 (logand (arm-cpsr *arm11-2*) #x1F) #x10)
    (check-eq 16 (logand (arm-cpsr *arm11-3*) #x1F) #x10)
    (check-eq 17 (logand (arm-cpsr *arm9*)    #x1F) #x13)

    ;; 12) Verify Kernel Event, Port "fs:U", Session Table, ReplyAndReceive & SGI #2/#3 Telemetry
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000017)  ; SVC #0x17 CreateEvent
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) evt-handle)  ; #x000E0001
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) #x00000071)  ; SVC #0x71 CreatePort
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) port-fsu)    ; "fs:U"
    (check-eq 22 (lle-phys-read32 0 (+ port-tab #x00)) port-fsu)    ; registered "fs:U"
    (check-eq 23 (lle-phys-read32 0 (+ port-tab #x04)) 1)           ; port_ready == 1
    (check-eq 24 (lle-phys-read32 0 (+ port-tab #x08)) evt-handle)  ; evt-handle
    (check-eq 25 (lle-phys-read32 0 (+ port-tab #x0C)) 3)           ; waiters_ready == 3
    (check-eq 26 (lle-phys-read32 0 (+ port-tab #x10)) 1)           ; event_signaled == 1
    (check-eq 27 (lle-phys-read32 0 (+ port-tab #x14)) 3)           ; connect_count == 3
    (check-eq 28 (lle-phys-read32 0 (+ port-tab #x18)) 3)           ; neg_connect_count == 3 ("bad:")
    (check-eq 29 (lle-phys-read32 0 (+ port-tab #x1C)) 3)           ; close_count == 3
    (check-eq 30 (lle-phys-read32 0 (+ port-tab #x20)) 3)           ; inv_handle_count == 3
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)  ; PXI_SYNC9 GIC SPI #x50
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x64)) #x00000092)  ; PXI_SYNC11 byte #x92
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x68)) 3)           ; pxi_count == 3
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x70)) 4)           ; svc4f_count == 4 (1+2+1)
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x74)) 3)           ; reply_count == 3
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x78)) 3)           ; recv_count == 3
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x80)) #x00000018)  ; SVC #0x18 SignalEvent
    (check-eq 38 (lle-phys-read32 0 (+ kern-log #x84)) evt-handle)
    (check-eq 39 (lle-phys-read32 0 (+ kern-log #x88)) 3)           ; waiters_ready == 3
    (check-eq 40 (lle-phys-read32 0 (+ kern-log #x8C)) #x000E0002)  ; GICD_SGIR SGI #2 -> Cores 1..3
    ;; Per-client kernel logs: allocated handle, closed handle, SGI #3 wakeup, evt_handle, SGI #2 ack
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (off  (* c 4))
             (h    (+ #x00010000 c))
             (base (+ 41 (* i 5))))
        (declare (type u32 c off h base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ kern-log #x10 off)) h)           ; allocated handle
        (check-eq (+ base 1) (lle-phys-read32 0 (+ kern-log #x20 off)) h)           ; closed handle
        (check-eq (+ base 2) (lle-phys-read32 0 (+ kern-log #x30 off)) 3)           ; GIC SGI #3
        (check-eq (+ base 3) (lle-phys-read32 0 (+ kern-log #x40 off)) evt-handle)  ; SVC #0x24 evt
        (check-eq (+ base 4) (lle-phys-read32 0 (+ kern-log #x50 off)) #x00000002))); GIC SGI #2
    ;; Verify all 3 session table slots are cleanly closed
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (slot (+ sess-tab (* c #x10)))
             (base (+ 56 (* i 2))))
        (declare (type u32 c slot base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ slot #x00)) 0)
        (check-eq (+ base 1) (lle-phys-read32 0 (+ slot #x04)) 0)))

    ;; 13) Verify Core 0 Userland Server Telemetry
    (check-eq 62 (lle-phys-read32 0 (+ user-log #x00)) 0)           ; core 0
    (check-eq 63 (lle-phys-read32 0 (+ user-log #x04)) #x10)        ; User mode #x10
    (check-eq 64 (lle-phys-read32 0 (+ user-log #x08)) tls-base)    ; TPIDRURO = #x1FF81000
    (check-eq 65 (lle-phys-read32 0 (+ user-log #x0C)) 0)           ; CreateEvent rc
    (check-eq 66 (lle-phys-read32 0 (+ user-log #x10)) evt-handle)
    (check-eq 67 (lle-phys-read32 0 (+ user-log #x14)) 0)           ; CreatePort rc
    (check-eq 68 (lle-phys-read32 0 (+ user-log #x18)) srv-port-h)
    (check-eq 69 (lle-phys-read32 0 (+ user-log #x1C)) ct1-0)       ; Client 1 AES-128-CTR ct0
    (check-eq 70 (lle-phys-read32 0 (+ user-log #x20)) ct2-0)       ; Client 2 AES-128-CTR ct0
    (check-eq 71 (lle-phys-read32 0 (+ user-log #x24)) ct3-0)       ; Client 3 AES-128-CTR ct0
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x28)) 3)           ; served_count == 3
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x2C)) 0)           ; SignalEvent rc == 0
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x30)) #x10)        ; final User mode #x10
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x34)) 0)           ; Core 0 on-CPU diff == 0

    ;; 14) Verify Cores 1..3 Userland Client Telemetry & Exact AES-128-CTR Ciphertext Words
    (dotimes (i 3)
      (let* ((c      (+ i 1))
             (ul     (+ user-log (* c #x80)))
             (etls   (+ tls-base (* c #x100)))
             (eh     (+ #x00010000 c))
             (ect0   (case c (1 ct1-0) (2 ct2-0) (t ct3-0)))
             (ect1   (case c (1 ct1-1) (2 ct2-1) (t ct3-1)))
             (base   (+ 76 (* i 12))))
        (declare (type u32 c ul etls eh ect0 ect1 base))
        (check-eq (+ base 0)  (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1)  (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2)  (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3)  (lle-phys-read32 0 (+ ul #x0C)) err-not-found)
        (check-eq (+ base 4)  (lle-phys-read32 0 (+ ul #x10)) 0)
        (check-eq (+ base 5)  (lle-phys-read32 0 (+ ul #x14)) eh)
        (check-eq (+ base 6)  (lle-phys-read32 0 (+ ul #x18)) ect0)
        (check-eq (+ base 7)  (lle-phys-read32 0 (+ ul #x1C)) ect1)
        (check-eq (+ base 8)  (lle-phys-read32 0 (+ ul #x20)) 0)
        (check-eq (+ base 9)  (lle-phys-read32 0 (+ ul #x24)) err-inv-handle)
        (check-eq (+ base 10) (lle-phys-read32 0 (+ ul #x28)) 0)
        (check-eq (+ base 11) (lle-phys-read32 0 (+ ul #x34)) 0)))  ; client on-CPU diff == 0

    ;; 15) Verify ARM9 Process9 Telemetry & All 12 Hardware AES-128-CTR Ciphertext Words in FCRAM
    (check-eq 112 (lle-phys-read32 1 (+ p9-log #x00)) 3)            ; Process9 served_cnt == 3
    (check-eq 113 (lle-phys-read32 1 (+ p9-log #x04)) 0)            ; Process9 on-CPU diff == 0
    (check-eq 114 (lle-phys-read32 1 (+ p9-log #x10)) ct1-0)
    (check-eq 115 (lle-phys-read32 1 (+ p9-log #x14)) ct2-0)
    (check-eq 116 (lle-phys-read32 1 (+ p9-log #x18)) ct3-0)
    (check-eq 117 (lle-phys-read32 0 (+ aes-out #x00)) ct1-0)
    (check-eq 118 (lle-phys-read32 0 (+ aes-out #x04)) ct1-1)
    (check-eq 119 (lle-phys-read32 0 (+ aes-out #x08)) ct1-2)
    (check-eq 120 (lle-phys-read32 0 (+ aes-out #x0C)) ct1-3)
    (check-eq 121 (lle-phys-read32 0 (+ aes-out #x10)) ct2-0)
    (check-eq 122 (lle-phys-read32 0 (+ aes-out #x14)) ct2-1)
    (check-eq 123 (lle-phys-read32 0 (+ aes-out #x18)) ct2-2)
    (check-eq 124 (lle-phys-read32 0 (+ aes-out #x1C)) ct2-3)
    (check-eq 125 (lle-phys-read32 0 (+ aes-out #x20)) ct3-0)
    (check-eq 126 (lle-phys-read32 0 (+ aes-out #x24)) ct3-1)
    (check-eq 127 (lle-phys-read32 0 (+ aes-out #x28)) ct3-2)
    (check-eq 128 (lle-phys-read32 0 (+ aes-out #x2C)) ct3-3)

    ;; 16) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 129 *lle-fault* 0)
    (check-eq 130 (arm-irq-line *arm11-0*) 0)
    (check-eq 131 (arm-irq-line *arm11-1*) 0)
    (check-eq 132 (arm-irq-line *arm11-2*) 0)
    (check-eq 133 (arm-irq-line *arm11-3*) 0)
    (check-eq 134 (arm-irq-line *arm9*)    0)
    (check-eq 135 (lle-phys-read32 1 #x10001004) 0)                 ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 136 c) (lle-phys-read32 0 #x17E0010C) 1023))     ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 140 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-reply-receive-event-aes-ctr-batch122)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_reply_receive_event_aes_ctr_batch122 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_reply_receive_event_aes_ctr_batch122: PASS")
  nil)

(main)
