;;;; live_native_firm_quad_arm11_accept_arb_querymem_ndma_sha256_batch129.lisp - 3DS (CTR) LLE Batch 129:
;;;;   Live NATIVE_FIRM Quad-ARM11 Dynamic Port Accept (SVC #0x71 CreatePort / SVC #0x2D ConnectToPort /
;;;;   SVC #0x4A AcceptSession) + Address Arbiter (SVC #0x11 CreateAddressArbiter / SVC #0x21 ArbitrateAddress) +
;;;;   VMSA QueryMemory (SVC #0x02 QueryMemory) + ARM9 Process9 Live Hardware NDMA0 Copy (#x10002004, IRQ9 #0) +
;;;;   Hardware SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21) over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC #x17E AP=1 Kernel-only 1 MiB Sections;
;;;;        HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 #xFFF -> L2 #xF0 AP=1; User payload
;;;;        buffer VA #x00104000 -> PA #x20008000 via L1 #x001 -> L2 #x04 AP=3 XN=1) +
;;;;        SCTLR M=1, V=1 (HIVECS) + per-core TPIDRURO TLS, then drop to User mode (#x10).
;;;;   2) Dynamic Port Accept (SVC #0x71 / #0x2D / #0x4A):
;;;;      - Core 0 creates named port "ndm:" (#x3A6D646E) via SVC #0x71 -> server port handle #x00020001.
;;;;      - Cores 1..3 connect to "ndm:" via SVC #0x2D -> client handles #x00010001..#x00010003.
;;;;      - Core 0 accepts all 3 sessions via SVC #0x4A AcceptSession(#x00020001) -> server session
;;;;        handles #x00080001..#x00080003, plus negative empty accept -> ERR_NOT_FOUND (#xD88007FA).
;;;;   3) Address Arbiter (SVC #0x11 / #0x21) & VMSA QueryMemory (SVC #0x02):
;;;;      - Core 0 creates AddressArbiter #x000A0001 (SVC #0x11); Cores 1..3 block on shared arb_word
;;;;        (value == 0) via SVC #0x21 ArbitrateAddress(WAIT_IF_LESS_THAN, val=1) (sleeping in WFI).
;;;;      - Core 0 sets arb_word = 1 and wakes all 3 via SVC #0x21 ArbitrateAddress(SIGNAL, count=-1)
;;;;        (GIC SGI #4, #x000E0004) -> Cores 1..3 wake, query VA #x00104000 via SVC #0x02 QueryMemory
;;;;        (walking live TTBR0 L1/L2 page tables -> base=#x00104000, size=#x1000, perm=3 RW), and park
;;;;        cleanly in User mode (#x10).
;;;;   4) ARM9 Process9 Live Hardware NDMA0 Copy (#x10002004) + SHA-256 (#x1000A000) over PXI:
;;;;      - Core 0 writes a 64-byte payload ("N129" + 15 deterministic words) into FCRAM #x20008000
;;;;        (via User VA #x00104000) and sends PXI11->9 (IRQ9 #12, sync #xC9) to ARM9 Process9.
;;;;      - ARM9 Process9 copies 64 bytes from #x20008000 -> #x20009000 via hardware NDMA0 (#x10002004,
;;;;        16 words, immediate mode, IRQ9 #0), hashes #x20009000 (64 bytes, BE words) with hardware
;;;;        SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21, SHA_BLKCNT=2), stores H0..H7 to FCRAM
;;;;        #x20009400, and replies (0, H0) over PXI9->11 (GIC SPI #x50, sync #x99).
;;;;      - Core 0 verifies exact Python-verified H0..H7, closes all 5 handles (#x00020001,
;;;;        #x00080001..#x00080003, #x000A0001) via SVC #0x23 CloseHandle, and parks in User #x10.
;;;;   5) Clean Final Hardware State:
;;;;      - All 4 ARM11 cores in User mode #x10, ARM9 in SVC mode #x13, *lle-fault* == 0,
;;;;        arm-irq-line == 0 on all 5 CPUs, IRQ9_IF == 0, GICC_IAR == 1023 on all 4 ARM11 cores,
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
    (format t "FAIL #~D: got=#x~8,'0X exp=#x~8,'0X~%" id got exp)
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

(defun emit-lsl-reg (rd rm rs)
  (declare (type u32 rd rm rs))
  (emit-w (logior #xE1A00010
                  (ash (logand rd #xF) 12)
                  (ash (logand rs #xF) 8)
                  (logand rm #xF)))
  nil)

(defun emit-lsr-imm (rd rm sh)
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

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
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

(defun emit-bic (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-ldr-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7900100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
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

(defun emit-bge (target)
  (declare (type u32 target))
  (emit-branch #xAA000000 target))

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

;;; ---- Main Batch 129 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-accept-arb-querymem-ndma-sha256-batch129 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)
         (l2-usr          #x20005000)       ; L2 table for L1 #x001 (VA #x00104000 -> PA #x20008000)
         ;; FCRAM Process9 buffers (NDMA0 src/dst + SHA-256 digest)
         (fcram-src       #x20008000)       ; 64-byte payload buffer (User RW via pt-va)
         (pt-va           #x00104000)       ; User-mapped VA for fcram-src (L1 #x001, L2 #x04)
         (pt-pte          (logior fcram-src #x33)) ; AP=3 User+Kernel RW + XN=1 Small Page
         (fcram-dst       #x20009000)       ; 64-byte NDMA0 destination buffer (AP=1)
         (sha-out         #x20009400)       ; 32-byte SHA-256 digest H0..H7 (AP=1)
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Per-core SP_usr = user-sp0 + (core+1)*#x100
         (a11-user        #x1FF82000)       ; Core 0 main (#x1FF82000) + Cores 1..3 worker (#x1FF82700)
         (a11-worker      (+ a11-user #x700))
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log
         (port-obj        #x1FF83200)       ; Kernel Port object ("ndm:", handle, counts, lock)
         (sess-tbl        #x1FF83280)       ; Server session table (3 x 8B + sess_close_count)
         (arb-obj         #x1FF83300)       ; Kernel AddressArbiter object + arb_word (+0x20) + lock (+0x24)
         (arb-word        (+ arb-obj #x20)) ; Shared AddressArbiter target word
         (arb-work        #x1FF83380)       ; Shared worker done_mask/done_count/qmem_count/total_close_count
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000 (AP=1)
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 NDMA0 + SHA-256 PXI service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Handle / Error / Port constants
         (port-name       #x3A6D646E)       ; "ndm:" (LE 32-bit word)
         (port-hdl        #x00020001)       ; Server port handle (SVC #0x71 CreatePort)
         (cli-hdl-base    #x00010000)       ; Client session handle base (#x00010001..#x00010003)
         (srv-hdl-base    #x00080000)       ; Server session handle base (#x00080001..#x00080003)
         (srv-hdl1        #x00080001)
         (srv-hdl2        #x00080002)
         (srv-hdl3        #x00080003)
         (arb-hdl         #x000A0001)       ; AddressArbiter handle (SVC #0x11 CreateAddressArbiter)
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (err-not-found   #xD88007FA)       ; ERR_NOT_FOUND (empty AcceptSession)
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         ;; 64-byte payload ("N129" + 15 deterministic words):
         ;;   w0..w15 = #x4E313239, #x12901111, #x12902222, ..., #x1290FFFF
         ;; Python-verified SHA-256 over big-endian 64-byte serialization:
         ;;   H0..H7 = #xC24B0496 #x6EF5FC44 #x64E952B8 #x5972FFA2
         ;;            #xD11F38F4 #xDF33083A #x42CB4AE8 #x3A8D191E
         (w0              #x4E313239)
         (w1              #x12901111)
         (w2              #x12902222)
         (w3              #x12903333)
         (w4              #x12904444)
         (w5              #x12905555)
         (w6              #x12906666)
         (w7              #x12907777)
         (w8              #x12908888)
         (w9              #x12909999)
         (w10             #x1290AAAA)
         (w11             #x1290BBBB)
         (w12             #x1290CCCC)
         (w13             #x1290DDDD)
         (w14             #x1290EEEE)
         (w15             #x1290FFFF)
         (exp-h0          #xC24B0496)
         (exp-h1          #x6EF5FC44)
         (exp-h2          #x64E952B8)
         (exp-h3          #x5972FFA2)
         (exp-h4          #xD11F38F4)
         (exp-h5          #xDF33083A)
         (exp-h6          #x42CB4AE8)
         (exp-h7          #x3A8D191E)
         ;; Assembly-time park PCs
         (a11-park0       0)
         (a11-park-w      0)
         (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec l2-usr fcram-src pt-va pt-pte fcram-dst sha-out
                   a11-kern tls-base user-sp0 a11-user a11-worker
                   kern-log port-obj sess-tbl arb-obj arb-word arb-work user-log svc-sp0 hivecs-pa
                   p9-entry p9-log
                   port-name port-hdl cli-hdl-base srv-hdl-base srv-hdl1 srv-hdl2 srv-hdl3
                   arb-hdl pxi-handle err-not-found err-inv-handle
                   w0 w1 w2 w3 w4 w5 w6 w7 w8 w9 w10 w11 w12 w13 w14 w15
                   exp-h0 exp-h1 exp-h2 exp-h3 exp-h4 exp-h5 exp-h6 exp-h7
                   a11-park0 a11-park-w a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9)
    ;;    - Cores 1..3: GIC SGI #4 (AddressArbiter SIGNAL wakeup)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 4 1)
    (gic-enable-core-id 4 2)
    (gic-enable-core-id 4 3)

    ;; 2) Configure ARM9 IRQ9 controller (#0 = NDMA0, #12 = PXI_SYNC11, #21 = SHA) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 0) (ash 1 12) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, FCRAM buffers, TLS, kernel objects, and logs
    (lle-zero-range ttbr0 #x6000)
    (lle-zero-range fcram-src #x1000)
    (lle-zero-range fcram-dst #x1000)
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 32)
      (lle-phys-write32 0 (+ port-obj (* i 4)) 0)
      (lle-phys-write32 0 (+ arb-obj  (* i 4)) 0))
    (dotimes (i 16)
      (lle-phys-write32 0 (+ sess-tbl (* i 4)) 0)
      (lle-phys-write32 0 (+ arb-work (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))

    ;; 4) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM): AP=1 Kernel-only 1 MiB Section (#x20000402)
    ;;    - #x101 (PXI11): AP=1 Kernel-only 1 MiB Section (#x10100402)
    ;;    - #x17E (GIC):   AP=1 Kernel-only 1 MiB Section (#x17E00402)
    ;;    - #xFFF -> l2-vec -> #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    ;;    - #x001 -> l2-usr -> #x04: VA #x00104000 -> PA #x20008000 (AP=3 RW + XN=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #x001 2)) (logior l2-usr 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))
    (lle-phys-write32 0 (+ l2-usr (ash #x04 2)) pt-pte)

    ;; 5) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handlers at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xC80))
    (setq *emit-pc* (+ hivecs-pa #x08))
    (emit-b (+ hivecs-pa #x040))            ; HIVECS SVC vector (+0x08) -> #xFFFF0040

    ;; 5a) SVC Dispatcher at +0x040:
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x71)
    (emit-beq (+ hivecs-pa #x100))          ; SVC #0x71 -> CreatePort
    (emit-cmp-imm 4 #x2D)
    (emit-beq (+ hivecs-pa #x180))          ; SVC #0x2D -> ConnectToPort
    (emit-cmp-imm 4 #x4A)
    (emit-beq (+ hivecs-pa #x260))          ; SVC #0x4A -> AcceptSession
    (emit-cmp-imm 4 #x11)
    (emit-beq (+ hivecs-pa #x3A0))          ; SVC #0x11 -> CreateAddressArbiter
    (emit-cmp-imm 4 #x21)
    (emit-beq (+ hivecs-pa #x420))          ; SVC #0x21 -> ArbitrateAddress
    (emit-cmp-imm 4 #x02)
    (emit-beq (+ hivecs-pa #x660))          ; SVC #0x02 -> QueryMemory
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x7E0))          ; SVC #0x23 -> CloseHandle
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x9C0))          ; SVC #0x32 -> SendSyncRequest (PXI)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x100))
      (error "SVC dispatcher overflow"))

    ;; 5b) SVC #0x71 (CreatePort) at +0x100:
    ;;     r1 = port_name (#x3A6D646E = "ndm:"), r2 = max_sessions (3).
    ;;     Creates server port #x00020001 and returns r0=0, r1=#x00020001.
    (setq *emit-pc* (+ hivecs-pa #x100))
    (emit-lit 8 port-obj)
    (emit-lit 6 port-hdl)
    (emit-str 6 8 #x00)                     ; port.hdl = #x00020001
    (emit-str 1 8 #x08)                     ; port.name = "ndm:"
    (emit-mov 2 0)
    (emit-str 2 8 #x0C)                     ; port.conn_count = 0
    (emit-str 2 8 #x10)                     ; port.pending_count = 0
    (emit-str 2 8 #x14)                     ; port.accept_count = 0
    (emit-str 2 8 #x18)                     ; port.empty_accept_count = 0
    (emit-str 2 8 #x1C)                     ; port.conn_mask = 0
    (emit-dmb-reg 2)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; port.valid = 1
    (emit-dmb-reg 2)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x71
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = #x00020001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x180))
      (error "SVC #0x71 handler overflow"))

    ;; 5c) SVC #0x2D (ConnectToPort) at +0x180:
    ;;     r1 = port_name (#x3A6D646E). Under port.lock, verifies valid & name, enqueues pending
    ;;     connection (conn_count++, pending_count++, conn_mask |= 1<<core), returns r0=0,
    ;;     r1=#x00010000 + core_id (#x00010001..#x00010003).
    (setq *emit-pc* (+ hivecs-pa #x180))
    (emit-lit 8 port-obj)
    (emit-add-imm 6 8 #x20)                 ; r6 = &port.lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x04)                     ; port.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x238))
    (emit-ldr 2 8 #x08)                     ; port.name
    (emit-cmp-reg 1 2)
    (emit-bne (+ hivecs-pa #x238))
    (emit-ldr 2 8 #x0C) (emit-add-imm 2 2 1) (emit-str 2 8 #x0C) ; conn_count++
    (emit-ldr 2 8 #x10) (emit-add-imm 2 2 1) (emit-str 2 8 #x10) ; pending_count++
    (emit-mov 7 1)
    (emit-lsl-reg 7 7 9)                    ; 1 << core_id
    (emit-ldr 2 8 #x1C) (emit-orr 2 2 7) (emit-str 2 8 #x1C)     ; conn_mask |= (1<<core)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock port.lock
    (emit-lit 1 cli-hdl-base)
    (emit-add-reg 1 1 9)                    ; r1 = #x00010000 + core_id
    (emit-str 4 11 #x08)                    ; kern-log[0x08] = #x2D
    (emit-add-imm 2 11 #x40)
    (emit-str-idx4 1 2 9)                   ; kern-log[0x40 + core*4] = client handle
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x238))
      (error "SVC #0x2D main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x238))
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock port.lock
    (emit-lit 0 err-not-found)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x260))
      (error "SVC #0x2D handler overflow"))

    ;; 5d) SVC #0x4A (AcceptSession) at +0x260:
    ;;     r0 = server port handle (#x00020001). Under port.lock:
    ;;     - If pending_count == 0 -> empty_accept_count++, returns r0=ERR_NOT_FOUND (#xD88007FA), r1=0.
    ;;     - Else pending_count--, accept_count++, records session #x00080000+accept_count in sess-tbl,
    ;;       returns r0=0, r1=#x00080001..#x00080003.
    (setq *emit-pc* (+ hivecs-pa #x260))
    (emit-lit 8 port-obj)
    (emit-add-imm 6 8 #x20)                 ; r6 = &port.lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x04)                     ; port.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x378))
    (emit-ldr 2 8 #x00)                     ; port.hdl
    (emit-cmp-reg 0 2)
    (emit-bne (+ hivecs-pa #x378))
    (emit-ldr 2 8 #x10)                     ; r2 = pending_count
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x340))          ; empty -> ERR_NOT_FOUND
    (emit-subs-imm 2 2 1)
    (emit-str 2 8 #x10)                     ; pending_count--
    (emit-ldr 3 8 #x14)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x14)                     ; accept_count++ (1..3)
    (emit-lit 1 srv-hdl-base)
    (emit-add-reg 1 1 3)                    ; r1 = #x00080000 + accept_count
    ;; Store into sess-tbl[(accept_count - 1) * 8]
    (emit-subs-imm 2 3 1)
    (emit-lit 7 sess-tbl)
    (emit-add-lsl 7 7 2 3)                  ; r7 = sess-tbl + (accept_count-1)*8
    (emit-str 1 7 #x00)                     ; sess.hdl = #x00080001..#x00080003
    (emit-mov 2 1)
    (emit-str 2 7 #x04)                     ; sess.valid = 1
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock port.lock
    (emit-str 4 11 #x0C)                    ; kern-log[0x0C] = #x4A
    (emit-str 1 11 #x10)                    ; kern-log[0x10] = last accepted session handle
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x340))
      (error "SVC #0x4A main path overflow"))
    ;; Empty queue path at +0x340 -> ERR_NOT_FOUND (#xD88007FA)
    (setq *emit-pc* (+ hivecs-pa #x340))
    (emit-ldr 3 8 #x18)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x18)                     ; port.empty_accept_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock port.lock
    (emit-lit 0 err-not-found)
    (emit-str 0 11 #x14)                    ; kern-log[0x14] = ERR_NOT_FOUND
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x378))
      (error "SVC #0x4A empty path overflow"))
    ;; Invalid handle path at +0x378
    (setq *emit-pc* (+ hivecs-pa #x378))
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock port.lock
    (emit-lit 0 err-inv-handle)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x3A0))
      (error "SVC #0x4A handler overflow"))

    ;; 5e) SVC #0x11 (CreateAddressArbiter) at +0x3A0:
    ;;     Creates AddressArbiter #x000A0001, publishes arb.valid=1, returns r0=0, r1=#x000A0001.
    (setq *emit-pc* (+ hivecs-pa #x3A0))
    (emit-lit 8 arb-obj)
    (emit-lit 6 arb-hdl)
    (emit-str 6 8 #x00)                     ; arb.hdl = #x000A0001
    (emit-mov 2 0)
    (emit-str 2 8 #x08)                     ; arb.wait_count = 0
    (emit-str 2 8 #x0C)                     ; arb.wake_ack_count = 0
    (emit-str 2 8 #x10)                     ; arb.sig_count = 0
    (emit-str 2 8 #x14)                     ; arb.sgi4_count = 0
    (emit-str 2 8 #x18)                     ; arb.close_count = 0
    (emit-str 2 8 #x1C)                     ; arb.wait_mask = 0
    (emit-dmb-reg 2)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; arb.valid = 1
    (emit-dmb-reg 2)
    (emit-str 4 11 #x18)                    ; kern-log[0x18] = #x11
    (emit-str 6 11 #x20)                    ; kern-log[0x20] = #x000A0001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x420))
      (error "SVC #0x11 handler overflow"))

    ;; 5f) SVC #0x21 (ArbitrateAddress) at +0x420:
    ;;     r0 = arb_hdl (#x000A0001), r1 = addr (&arb_word), r2 = type (0=SIGNAL, 1=WAIT_IF_LESS_THAN),
    ;;     r3 = value (-1 for SIGNAL, 1 for WAIT_IF_LESS_THAN).
    (setq *emit-pc* (+ hivecs-pa #x420))
    (emit-lit 8 arb-obj)
    (emit-ldr 6 8 #x04)                     ; arb.valid
    (emit-cmp-imm 6 1)
    (emit-bne (+ hivecs-pa #x640))
    (emit-ldr 6 8 #x00)                     ; arb.hdl
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x640))
    (emit-str 4 11 #x24)                    ; kern-log[0x24] = #x21
    (emit-add-imm 6 8 #x24)                 ; r6 = &arb.lock
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x590))          ; type 0 = SIGNAL
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x640))          ; only 0 and 1 supported
    ;; WAIT_IF_LESS_THAN path:
    (let ((spin1 *emit-pc*))
      (declare (type u32 spin1))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin1)
      (emit-mov 7 1) (emit-strex 2 7 6) (emit-cmp-imm 2 0) (emit-bne spin1))
    (emit-dmb-reg 7)
    (emit-ldr 7 1 #x00)                     ; r7 = *addr (arb_word)
    (emit-cmp-reg 7 3)
    (emit-bge (+ hivecs-pa #x570))          ; *addr >= val -> return immediately
    ;; *addr < val -> publish wait_mask, unlock, WFI until GIC SGI #4
    (emit-ldr 2 8 #x08) (emit-add-imm 2 2 1) (emit-str 2 8 #x08) ; arb.wait_count++
    (emit-mov 7 1)
    (emit-lsl-reg 7 7 9)                    ; r7 = (1 << core_id)
    (emit-ldr 2 8 #x1C) (emit-orr 2 2 7) (emit-str 2 8 #x1C)     ; arb.wait_mask |= (1<<core)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock arb.lock
    (emit-wfi)                              ; sleep until Core 0 fires GIC SGI #4
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> 4
    (emit-str 3 10 #x10)                    ; GICC_EOIR = 4
    (emit-add-imm 2 11 #x30)
    (emit-str-idx4 3 2 9)                   ; kern-log[0x30 + core*4] = 4
    ;; Clear bit from wait_mask under lock, increment wake_ack_count, return r1 = *addr
    (let ((spin2 *emit-pc*))
      (declare (type u32 spin2))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin2)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin2))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x1C) (emit-bic 2 2 7) (emit-str 2 8 #x1C)     ; wait_mask &= ~(1<<core)
    (emit-ldr 2 8 #x0C) (emit-add-imm 2 2 1) (emit-str 2 8 #x0C) ; wake_ack_count++
    (emit-ldr 1 1 #x00)                     ; r1 = *addr (now 1)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock arb.lock
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x570))
      (error "SVC #0x21 wait path overflow"))
    ;; Immediate return (*addr >= val) at +0x570:
    (setq *emit-pc* (+ hivecs-pa #x570))
    (emit-mov-reg 1 7)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock arb.lock
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x590))
      (error "SVC #0x21 fast return overflow"))
    ;; SIGNAL path at +0x590:
    (setq *emit-pc* (+ hivecs-pa #x590))
    (let ((spin3 *emit-pc*))
      (declare (type u32 spin3))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin3)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin3))
    (emit-dmb-reg 3)
    (emit-ldr 3 8 #x10) (emit-add-imm 3 3 1) (emit-str 3 8 #x10) ; arb.sig_count++
    (emit-ldr 7 8 #x1C)                     ; r7 = arb.wait_mask
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock arb.lock
    (emit-cmp-imm 7 0)
    (emit-beq (+ hivecs-pa #x628))
    (emit-ldr 3 8 #x14) (emit-add-imm 3 3 1) (emit-str 3 8 #x14) ; arb.sgi4_count++
    (emit-lit 6 #x17E01F00)
    (emit-lit 7 #x000E0004)
    (emit-str 7 6 #x00)                     ; GICD_SGIR = #x000E0004 (SGI #4 -> Cores 1..3)
    (emit-str 7 11 #x1C)                    ; kern-log[0x1C] = #x000E0004
    (when (> *emit-pc* (+ hivecs-pa #x628))
      (error "SVC #0x21 signal path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x628))
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x640))
      (error "SVC #0x21 signal return overflow"))
    (setq *emit-pc* (+ hivecs-pa #x640))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x660))
      (error "SVC #0x21 handler overflow"))

    ;; 5g) SVC #0x02 (QueryMemory) at +0x660:
    ;;     r0 = va. Walks live TTBR0 VMSA L1/L2 page tables -> returns r0=0, r1=base_va,
    ;;     r2=size, r3=ap_perm (for VA #x00104000: base=#x00104000, size=#x1000, perm=3 RW).
    (setq *emit-pc* (+ hivecs-pa #x660))
    (emit-mov-reg 6 0)                      ; r6 = query va
    (emit-mrc-p15 7 2 0 0)                  ; r7 = TTBR0
    (emit-lit 8 #xFFFFC000)
    (emit-and-reg 7 7 8)                    ; r7 = L1 table base (#x20000000)
    (emit-lsr-imm 8 6 20)                   ; r8 = L1 index (va >> 20)
    (emit-ldr-idx4 7 7 8)                   ; r7 = L1 descriptor
    (emit-and-imm 8 7 #x03)                 ; r8 = L1 type bits [1:0]
    (emit-cmp-imm 8 2)
    (emit-beq (+ hivecs-pa #x6C0))          ; Section (1 MiB)
    (emit-cmp-imm 8 1)
    (emit-beq (+ hivecs-pa #x6E8))          ; Coarse Page Table -> L2 walk
    ;; Unmapped / fault descriptor
    (emit-mov 0 1) (emit-mov 1 0) (emit-mov 2 0) (emit-mov 3 0)
    (emit-b (+ hivecs-pa #x770))
    (when (> *emit-pc* (+ hivecs-pa #x6C0))
      (error "SVC #0x02 header overflow"))
    ;; L1 Section (1 MiB) decode at +0x6C0
    (setq *emit-pc* (+ hivecs-pa #x6C0))
    (emit-lit 8 #xFFF00000)
    (emit-and-reg 1 6 8)                    ; r1 = base_va
    (emit-lit 2 #x00100000)                 ; r2 = 1 MiB
    (emit-lsr-imm 3 7 10)
    (emit-and-imm 3 3 #x03)                 ; r3 = AP[1:0]
    (emit-mov 0 0)
    (emit-b (+ hivecs-pa #x770))
    (when (> *emit-pc* (+ hivecs-pa #x6E8))
      (error "SVC #0x02 section overflow"))
    ;; L1 Coarse Page Table -> L2 Small Page (4 KiB) walk at +0x6E8
    (setq *emit-pc* (+ hivecs-pa #x6E8))
    (emit-lit 8 #xFFFFFC00)
    (emit-and-reg 7 7 8)                    ; r7 = L2 table base (#x20005000)
    (emit-lsr-imm 8 6 12)
    (emit-and-imm 8 8 #xFF)                 ; r8 = L2 index ((va >> 12) & #xFF)
    (emit-ldr-idx4 7 7 8)                   ; r7 = L2 descriptor
    (emit-and-imm 8 7 #x02)                 ; bit 1 = Small Page
    (emit-cmp-imm 8 2)
    (emit-bne (+ hivecs-pa #x758))
    (emit-lit 8 #xFFFFF000)
    (emit-and-reg 1 6 8)                    ; r1 = base_va (#x00104000)
    (emit-lit 2 #x00001000)                 ; r2 = 4 KiB (#x1000)
    (emit-lsr-imm 3 7 4)
    (emit-and-imm 3 3 #x03)                 ; r3 = AP[1:0] = 3 (RW)
    (emit-mov 0 0)
    (emit-b (+ hivecs-pa #x770))
    (when (> *emit-pc* (+ hivecs-pa #x758))
      (error "SVC #0x02 L2 walk overflow"))
    (setq *emit-pc* (+ hivecs-pa #x758))
    (emit-mov 0 1) (emit-mov 1 0) (emit-mov 2 0) (emit-mov 3 0)
    ;; SVC #0x02 epilogue at +0x770: log #x02 & lock-free atomic qmem_count++
    (setq *emit-pc* (+ hivecs-pa #x770))
    (emit-str 4 11 #x28)                    ; kern-log[0x28] = #x02
    (emit-lit 6 (+ arb-work #x0C))          ; &arb-work.qmem_count
    (let ((q-inc *emit-pc*))
      (declare (type u32 q-inc))
      (emit-ldrex 7 6)
      (emit-add-imm 7 7 1)
      (emit-strex 8 7 6)
      (emit-cmp-imm 8 0)
      (emit-bne q-inc))
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x7E0))
      (error "SVC #0x02 handler overflow"))

    ;; 5h) SVC #0x23 (CloseHandle) at +0x7E0:
    ;;     Closes port (#x00020001), arbiter (#x000A0001), or server sessions (#x00080001..#x00080003).
    (setq *emit-pc* (+ hivecs-pa #x7E0))
    ;; Check port-obj
    (emit-lit 8 port-obj)
    (emit-ldr 2 8 #x04) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x834))
    (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x834))
    (emit-mov 3 0)
    (emit-str 3 8 #x00)                     ; port.hdl = 0
    (emit-str 3 8 #x04)                     ; port.valid = 0
    (emit-ldr 3 8 #x24) (emit-add-imm 3 3 1) (emit-str 3 8 #x24) ; port.close_count++
    (emit-b (+ hivecs-pa #x950))
    (when (> *emit-pc* (+ hivecs-pa #x834))
      (error "SVC #0x23 port branch overflow"))
    ;; Check arb-obj at +0x834
    (setq *emit-pc* (+ hivecs-pa #x834))
    (emit-lit 8 arb-obj)
    (emit-ldr 2 8 #x04) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x888))
    (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x888))
    (emit-mov 3 0)
    (emit-str 3 8 #x00)                     ; arb.hdl = 0
    (emit-str 3 8 #x04)                     ; arb.valid = 0
    (emit-ldr 3 8 #x18) (emit-add-imm 3 3 1) (emit-str 3 8 #x18) ; arb.close_count++
    (emit-b (+ hivecs-pa #x950))
    (when (> *emit-pc* (+ hivecs-pa #x888))
      (error "SVC #0x23 arb branch overflow"))
    ;; Check sess-tbl[0..2] at +0x888
    (setq *emit-pc* (+ hivecs-pa #x888))
    (emit-lit 8 sess-tbl)
    (emit-mov 6 3)                          ; 3 session slots
    (let ((sloop *emit-pc*))
      (declare (type u32 sloop))
      (emit-ldr 2 8 #x04) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x8F0))
      (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x8F0))
      (emit-mov 3 0)
      (emit-str 3 8 #x00)                   ; sess.hdl = 0
      (emit-str 3 8 #x04)                   ; sess.valid = 0
      (emit-lit 7 sess-tbl)
      (emit-ldr 3 7 #x18) (emit-add-imm 3 3 1) (emit-str 3 7 #x18) ; sess_close_count++
      (emit-b (+ hivecs-pa #x950))
      (when (> *emit-pc* (+ hivecs-pa #x8F0))
        (error "SVC #0x23 sess match overflow"))
      (setq *emit-pc* (+ hivecs-pa #x8F0))
      (emit-add-imm 8 8 8)
      (emit-subs-imm 6 6 1)
      (emit-bne sloop))
    ;; Not found -> ERR_INVALID_HANDLE
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x950))
      (error "SVC #0x23 sess branch overflow"))
    ;; CloseHandle common success at +0x950
    (setq *emit-pc* (+ hivecs-pa #x950))
    (emit-lit 7 arb-work)
    (emit-ldr 3 7 #x10) (emit-add-imm 3 3 1) (emit-str 3 7 #x10) ; total_close_count++
    (emit-str 4 11 #x2C)                    ; kern-log[0x2C] = #x23
    (emit-str 0 11 #x50)                    ; kern-log[0x50] = last closed handle
    (emit-dmb-reg 3)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x9C0))
      (error "SVC #0x23 handler overflow"))

    ;; 5i) SVC #0x32 (SendSyncRequest — Core 0 -> ARM9 Process9 NDMA0 + SHA-256) at +0x9C0:
    ;;     Forwards (cmd, fcram-src, fcram-dst, sha-out, word-cnt=16) from Core 0 TLS [0x80..0x90]
    ;;     over PXI11->9 (IRQ9 #12, sync #xC9), waits in WFI for GIC SPI #x50 (sync #x99), pops
    ;;     (result, H0) into TLS [0x80..0x84], and copies H0..H7 (TLS [0xB0..0xCC]) from FCRAM.
    (setq *emit-pc* (+ hivecs-pa #x9C0))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xC40))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; PXI_SEND11[0] = #x00030081
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; PXI_SEND11[1] = fcram-src (#x20008000)
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; PXI_SEND11[2] = fcram-dst (#x20009000)
    (emit-ldr 2 5 #x8C) (emit-str 2 4 #x08) ; PXI_SEND11[3] = sha-out (#x20009400)
    (emit-ldr 2 5 #x90) (emit-str 2 4 #x08) ; PXI_SEND11[4] = 16 words (64 bytes)
    (emit-lit 1 #xA000C900)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xC9
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x99
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x99
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = H0
    (emit-str 6 5 #x80)                     ; TLS[0x80] = result (0)
    (emit-str 7 5 #x84)                     ; TLS[0x84] = H0
    ;; Copy H0..H7 -> TLS [0xB0..0xCC]
    (emit-lit 6 sha-out)
    (dotimes (i 8)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xB0 (* i 4))))
    (emit-ldr 2 11 #x68)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x68)                    ; kern-log[0x68] = pxi_count (1)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xC40))
      (error "SVC #0x32 PXI path overflow"))
    (setq *emit-pc* (+ hivecs-pa #xC40))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xC80))
      (error "SVC #0x32 handler overflow"))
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
    ;; Compute per-core SP_usr = user-sp0 + (core+1)*#x100
    (emit-lit 3 user-sp0)
    (emit-add-lsl 3 3 6 8)
    ;; Branch: Cores 1..3 -> drop directly to User mode #x10 at a11-worker
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-kern #x100))
    ;; Core 0: initialize PXI11 FIFO + PXI_SYNC11 IRQ_EN, drop to User mode #x10 -> a11-user
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)
    (emit-lit 1 a11-user)
    (emit-msr-cpsr-c #xD0)                  ; User mode (#x10)
    (emit-mov-reg 13 3)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x100))
      (error "ARM11 Core 0 kernel init overflow"))
    ;; Secondary cores (1..3): drop to User mode #x10 -> a11-worker
    (setq *emit-pc* (+ a11-kern #x100))
    (emit-lit 1 a11-worker)
    (emit-msr-cpsr-c #xD0)                  ; User mode (#x10)
    (emit-mov-reg 13 3)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x300))
      (error "ARM11 secondary kernel init overflow"))

    ;; 7) Assemble Quad-ARM11 Userland (Core 0 Main + Cores 1..3 Workers) at #x1FF82000 (lit #x1FF82A00)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #xA00))

    ;; 7a) Core 0 Userland Main (Mode #x10):
    (emit-mov 8 0)                          ; r8 = Core 0 on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO (#x1FF81000)
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (0)
    (emit-lit 11 user-log)                  ; r11 = user-log[0]
    (emit-str 5 11 #x00)                    ; user-log[0][0x00] = 0
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[0][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[0][0x08] = #x1FF81000
    (emit-chk-reg 4 tls-base)

    ;;     1. SVC #0x71 CreatePort("ndm:", 3) -> r6 = #x00020001
    (emit-lit 1 port-name)
    (emit-mov 2 3)
    (emit-swi #x71)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)   ; r6 = port-hdl (#x00020001)
    (emit-str 6 11 #x0C)                    ; user-log[0][0x0C] = #x00020001
    (emit-chk-reg 2 0) (emit-chk-reg 6 port-hdl)

    ;;     2. Spin until Cores 1..3 connect to "ndm:" (port.conn_mask == #x0E)
    (emit-lit 9 port-obj)
    (let ((wait-c *emit-pc*))
      (declare (type u32 wait-c))
      (emit-ldr 2 9 #x1C)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-c))

    ;;     3. SVC #0x4A AcceptSession(#x00020001) x 3 -> #x00080001..#x00080003 + negative empty -> ERR_NOT_FOUND
    (emit-mov-reg 0 6)
    (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x10)                    ; user-log[0][0x10] = #x00080001
    (emit-chk-reg 2 0) (emit-chk-reg 3 srv-hdl1)

    (emit-mov-reg 0 6)
    (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x14)                    ; user-log[0][0x14] = #x00080002
    (emit-chk-reg 2 0) (emit-chk-reg 3 srv-hdl2)

    (emit-mov-reg 0 6)
    (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x18)                    ; user-log[0][0x18] = #x00080003
    (emit-chk-reg 2 0) (emit-chk-reg 3 srv-hdl3)

    ;; Negative empty accept -> ERR_NOT_FOUND (#xD88007FA), r1 == 0
    (emit-mov-reg 0 6)
    (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 2 11 #x1C)                    ; user-log[0][0x1C] = ERR_NOT_FOUND
    (emit-chk-reg 2 err-not-found) (emit-chk-reg 3 0)

    ;;     4. SVC #0x11 CreateAddressArbiter -> r7 = #x000A0001
    (emit-swi #x11)
    (emit-mov-reg 2 0) (emit-mov-reg 7 1)   ; r7 = arb-hdl (#x000A0001)
    (emit-str 7 11 #x20)                    ; user-log[0][0x20] = #x000A0001
    (emit-chk-reg 2 0) (emit-chk-reg 7 arb-hdl)

    ;;     5. Wait until Cores 1..3 are sleeping in WFI on arb_word (arb.wait_mask == #x0E)
    (emit-lit 9 arb-obj)
    (let ((wait-w *emit-pc*))
      (declare (type u32 wait-w))
      (emit-ldr 2 9 #x1C)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-w))

    ;;     6. Set arb_word = 1 and wake all 3 via SVC #0x21 ArbitrateAddress(SIGNAL, count=-1)
    (emit-mov 3 1)
    (emit-str 3 9 #x20)                     ; arb_word = 1
    (emit-dmb-reg 3)
    (emit-mov-reg 0 7)                      ; r0 = arb-hdl
    (emit-lit 1 arb-word)                   ; r1 = &arb_word
    (emit-mov 2 0)                          ; r2 = 0 (SIGNAL)
    (emit-lit 3 #xFFFFFFFF)                 ; r3 = -1 (wake all waiters)
    (emit-swi #x21)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x24)                    ; user-log[0][0x24] = 0 (SIGNAL rc)
    (emit-chk-reg 2 0)

    ;;     7. Wait until Cores 1..3 finish QueryMemory and record done_mask == #x0E
    (emit-lit 9 arb-work)
    (let ((wait-d *emit-pc*))
      (declare (type u32 wait-d))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-d))

    ;;     8. Write 64-byte payload ("N129" + 15 deterministic words) into FCRAM via pt-va (#x00104000)
    (emit-lit 9 pt-va)
    (emit-lit 2 w0)  (emit-str 2 9 #x00)
    (emit-lit 2 w1)  (emit-str 2 9 #x04)
    (emit-lit 2 w2)  (emit-str 2 9 #x08)
    (emit-lit 2 w3)  (emit-str 2 9 #x0C)
    (emit-lit 2 w4)  (emit-str 2 9 #x10)
    (emit-lit 2 w5)  (emit-str 2 9 #x14)
    (emit-lit 2 w6)  (emit-str 2 9 #x18)
    (emit-lit 2 w7)  (emit-str 2 9 #x1C)
    (emit-lit 2 w8)  (emit-str 2 9 #x20)
    (emit-lit 2 w9)  (emit-str 2 9 #x24)
    (emit-lit 2 w10) (emit-str 2 9 #x28)
    (emit-lit 2 w11) (emit-str 2 9 #x2C)
    (emit-lit 2 w12) (emit-str 2 9 #x30)
    (emit-lit 2 w13) (emit-str 2 9 #x34)
    (emit-lit 2 w14) (emit-str 2 9 #x38)
    (emit-lit 2 w15) (emit-str 2 9 #x3C)

    ;;     9. Send PXI11->9 request to ARM9 Process9: NDMA0 Copy (64B) + SHA-256
    (emit-lit 2 #x00030081) (emit-str 2 4 #x80)
    (emit-lit 2 fcram-src)  (emit-str 2 4 #x84)
    (emit-lit 2 fcram-dst)  (emit-str 2 4 #x88)
    (emit-lit 2 sha-out)    (emit-str 2 4 #x8C)
    (emit-mov 2 16)         (emit-str 2 4 #x90)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;;     10. Verify PXI reply (0, H0) and full SHA-256 digest H0..H7 in User mode
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x28) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #xB0) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #xB4) (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 4 #xB8) (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 4 #xBC) (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 4 #xC0) (emit-chk-reg 2 exp-h4)
    (emit-ldr 2 4 #xC4) (emit-chk-reg 2 exp-h5)
    (emit-ldr 2 4 #xC8) (emit-chk-reg 2 exp-h6)
    (emit-ldr 2 4 #xCC) (emit-chk-reg 2 exp-h7)

    ;;     11. Close all 5 handles via SVC #0x23 CloseHandle (#x00020001, #x00080001..#x00080003, #x000A0001)
    (emit-mov-reg 0 6)   (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0) ; port-hdl
    (emit-lit 0 srv-hdl1) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 srv-hdl2) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 srv-hdl3) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 7)   (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0) ; arb-hdl

    ;;     12. Verify final User mode (#x10), log Core 0 on-CPU diff (r8 == 0), and park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x2C)                    ; user-log[0][0x2C] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x30)                    ; user-log[0][0x30] = Core 0 on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* a11-worker)
      (error "ARM11 Core 0 userland overflow"))

    ;; 7b) Cores 1..3 Userland Worker Body at #x1FF82700 (Mode #x10):
    (setq *emit-pc* a11-worker)
    (emit-mov 8 0)                          ; r8 = worker on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = per-core TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (1..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core_id * #x80
    (emit-str 5 11 #x00)                    ; user-log[c][0x00] = core_id
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[c][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[c][0x08] = TPIDRURO

    ;;     1. Spin until Core 0 creates port "ndm:" (port.valid == 1), then SVC #0x2D ConnectToPort
    (emit-lit 9 port-obj)
    (let ((wait-p *emit-pc*))
      (declare (type u32 wait-p))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne wait-p))
    (emit-lit 1 port-name)
    (emit-swi #x2D)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x0C)                    ; user-log[c][0x0C] = client handle (#x00010001..#x00010003)
    (emit-chk-reg 2 0)
    (emit-lit 2 cli-hdl-base)
    (emit-add-reg 2 2 5)                    ; expected #x00010000 + core_id
    (emit-eor 1 3 2) (emit-orr 8 8 1)

    ;;     2. Spin until Core 0 creates AddressArbiter (arb.valid == 1), then block in SVC #0x21 WFI
    (emit-lit 9 arb-obj)
    (let ((wait-a *emit-pc*))
      (declare (type u32 wait-a))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne wait-a))
    (emit-lit 0 arb-hdl)
    (emit-lit 1 arb-word)
    (emit-mov 2 1)                          ; WAIT_IF_LESS_THAN
    (emit-mov 3 1)                          ; val = 1 (arb_word == 0 < 1 -> sleeps in WFI)
    (emit-swi #x21)
    (emit-mov-reg 2 0) (emit-mov-reg 7 1)
    (emit-str 2 11 #x10)                    ; user-log[c][0x10] = ArbitrateAddress rc (0)
    (emit-str 7 11 #x14)                    ; user-log[c][0x14] = arb_word after wakeup (1)
    (emit-chk-reg 2 0) (emit-chk-reg 7 1)

    ;;     3. Query VA #x00104000 via SVC #0x02 QueryMemory -> base=#x00104000, size=#x1000, perm=3 (RW)
    (emit-lit 0 pt-va)
    (emit-swi #x02)
    (emit-mov-reg 6 0)                      ; r6 = rc (0)
    (emit-mov-reg 7 1)                      ; r7 = base (#x00104000)
    (emit-mov-reg 9 2)                      ; r9 = size (#x1000)
    (emit-mov-reg 10 3)                     ; r10 = perm (3 = RW)
    (emit-str 7  11 #x18)                   ; user-log[c][0x18] = #x00104000
    (emit-str 9  11 #x1C)                   ; user-log[c][0x1C] = #x00001000
    (emit-str 10 11 #x20)                   ; user-log[c][0x20] = 3
    (emit-chk-reg 6 0)
    (emit-chk-reg 7 pt-va)
    (emit-chk-reg 9 #x1000)
    (emit-chk-reg 10 3)

    ;;     4. Atomically update arb-work (done_mask, done_count) under spinlock
    (emit-lit 6 arb-work)
    (let ((wspin *emit-pc*))
      (declare (type u32 wspin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne wspin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne wspin))
    (emit-ldr 2 6 #x08) (emit-add-imm 2 2 1) (emit-str 2 6 #x08) ; done_count++
    (emit-mov 3 1)
    (emit-lsl-reg 3 3 5)                    ; 1 << core_id
    (emit-ldr 2 6 #x04) (emit-orr 2 2 3)     (emit-str 2 6 #x04) ; done_mask |= (1<<core)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock arb-work

    ;;     5. Verify final User mode (#x10), log worker on-CPU diff (r8 == 0), and park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x24)                    ; user-log[c][0x24] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x28)                    ; user-log[c][0x28] = worker on-CPU diff (0)
    (setq a11-park-w *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #xA00))
      (error "ARM11 worker userland overflow"))
    (when (> *emit-lit* (+ a11-user #x1000))
      (error "ARM11 userland literal pool overflow"))

    ;; 8) Assemble ARM946E-S Process9 Live NDMA0 Copy (64B) + SHA-256 at #x08000000
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x600))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 controller
    (emit-lit 11 p9-log)                    ; r11 = p9-log
    ;; Woken from initial WFI on IRQ9 #12 (PXI_SYNC11)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xC9
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xC9
    (emit-chk-reg 2 #xC9)
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x08)  (emit-chk-reg 2 #x00030081)
    (emit-ldr 6 4 #x0C)  (emit-str 6 11 #x0C)  (emit-chk-reg 6 fcram-src)  ; r6  = fcram-src
    (emit-ldr 9 4 #x0C)  (emit-str 9 11 #x10)  (emit-chk-reg 9 fcram-dst)  ; r9  = fcram-dst
    (emit-ldr 12 4 #x0C) (emit-str 12 11 #x14) (emit-chk-reg 12 sha-out)   ; r12 = sha-out
    (emit-ldr 7 4 #x0C)  (emit-str 7 11 #x18)  (emit-chk-reg 7 16)         ; r7  = 16 words

    ;; 8a) Hardware NDMA0 (#x10002000 / #x10002004, IRQ9 #0): 16-word (64B) immediate FCRAM copy
    (emit-lit 5 #x10002000)                 ; r5 = NDMA base
    (emit-mov 1 1)
    (emit-str 1 5 #x00)                     ; NDMA_GCNT = 1 (global enable)
    (emit-str 6 5 #x04)                     ; NDMA0_SAD = fcram-src (#x20008000)
    (emit-str 9 5 #x08)                     ; NDMA0_DAD = fcram-dst (#x20009000)
    (emit-str 7 5 #x0C)                     ; NDMA0_TCNT = 16 words
    (emit-str 7 5 #x10)                     ; NDMA0_WCNT = 16 words
    (emit-lit 1 #xD0000000)                 ; ENABLE | IRQ_EN | IMMEDIATE
    (emit-str 1 5 #x1C)                     ; NDMA0_CNT -> copies 64B + raises IRQ9 #0
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00000001 (bit 0)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #0
    (emit-str 3 11 #x1C)                    ; p9-log[0x1C] = #x00000001
    (emit-chk-reg 3 #x00000001)
    (emit-ldr 3 5 #x1C)                     ; NDMA0_CNT -> #x50000000 (bit 31 cleared)
    (emit-str 3 11 #x20)                    ; p9-log[0x20] = #x50000000
    (emit-chk-reg 3 #x50000000)

    ;; 8b) Hardware SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21) over 16 BE words at fcram-dst
    (emit-lit 5 #x1000A000)                 ; r5 = ARM9 SHA base
    (emit-mov 0 #x0D)                       ; INIT | IRQ_EN | OUT_BE | MODE=0 (SHA-256)
    (emit-str 0 5 #x00)
    (emit-mov-reg 6 9)                      ; r6 = cursor (fcram-dst)
    (let ((sha-loop *emit-pc*))
      (declare (type u32 sha-loop))
      (emit-ldr-post 2 6 4)                 ; r2 = *cursor++
      (emit-lsr-imm 1 2 24) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 16) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 8)  (emit-strb 1 5 #x80)
      (emit-strb 2 5 #x80)
      (emit-subs-imm 7 7 1)
      (emit-bne sha-loop))
    (emit-mov 0 #x0E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=0 -> IRQ9 #21
    (emit-str 0 5 #x00)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000 (bit 21)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-str 3 11 #x24)                    ; p9-log[0x24] = #x00200000
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 5 #x04)                     ; SHA_BLKCNT -> 2 (64B data block + 64B pad block)
    (emit-str 2 11 #x28)                    ; p9-log[0x28] = 2
    (emit-chk-reg 2 2)
    ;; Store H0..H7 to FCRAM sha-out (r12) and p9-log[0x2C..0x48]
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (emit-str 2 12 (* i 4))
      (emit-str 2 11 (+ #x2C (* i 4))))
    (emit-ldr 6 5 #x40)                     ; r6 = H0
    (emit-chk-reg 6 exp-h0)
    (emit-str 8 11 #x4C)                    ; p9-log[0x4C] = Process9 on-CPU diff (0)

    ;; Reply (result=r8, H0=r6) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x99)
    (emit-str 8 4 #x08)
    (emit-str 6 4 #x08)
    (emit-lit 1 #xA0009900)                 ; IRQ_EN | GIC SPI #x50 | sync #x99
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x600))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #xA00))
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
    (dotimes (i 8000) (lle-step))

    ;; 11) Verify all 5 CPUs executed live code and parked cleanly (4x ARM11 User #x10, ARM9 SVC #x13)
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park0)
    (check-eq 4  (arm-pc *arm11-1*) a11-park-w)
    (check-eq 5  (arm-pc *arm11-2*) a11-park-w)
    (check-eq 6  (arm-pc *arm11-3*) a11-park-w)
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

    ;; 12) Verify Kernel SVC Telemetry Log
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000071)   ; SVC #0x71 CreatePort
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) port-hdl)     ; #x00020001
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) #x0000002D)   ; SVC #0x2D ConnectToPort
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) #x0000004A)   ; SVC #0x4A AcceptSession
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) srv-hdl3)     ; last accepted #x00080003
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) err-not-found) ; empty AcceptSession -> ERR_NOT_FOUND
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) #x00000011)   ; SVC #0x11 CreateAddressArbiter
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) #x000E0004)   ; GICD_SGIR SGI #4 -> Cores 1..3
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) arb-hdl)      ; #x000A0001
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x24)) #x00000021)   ; SVC #0x21 ArbitrateAddress
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x28)) #x00000002)   ; SVC #0x02 QueryMemory
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x2C)) #x00000023)   ; SVC #0x23 CloseHandle
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x34)) 4)            ; Core 1 SGI #4 acked
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x38)) 4)            ; Core 2 SGI #4 acked
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x3C)) 4)            ; Core 3 SGI #4 acked
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x44)) #x00010001)   ; Core 1 client handle
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x48)) #x00010002)   ; Core 2 client handle
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x4C)) #x00010003)   ; Core 3 client handle
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x50)) arb-hdl)      ; last closed handle (#x000A0001)
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)   ; PXI_SYNC9 GIC SPI #x50
    (check-eq 38 (lle-phys-read32 0 (+ kern-log #x64)) #x00000099)   ; PXI_SYNC11 byte #x99
    (check-eq 39 (lle-phys-read32 0 (+ kern-log #x68)) 1)            ; pxi_count == 1

    ;; 13) Verify Kernel Port, Session Table, AddressArbiter & Worker Final State
    (check-eq 40 (lle-phys-read32 0 (+ port-obj #x00)) 0)            ; port.hdl == 0 (closed)
    (check-eq 41 (lle-phys-read32 0 (+ port-obj #x04)) 0)            ; port.valid == 0 (closed)
    (check-eq 42 (lle-phys-read32 0 (+ port-obj #x08)) port-name)    ; "ndm:"
    (check-eq 43 (lle-phys-read32 0 (+ port-obj #x0C)) 3)            ; port.conn_count == 3
    (check-eq 44 (lle-phys-read32 0 (+ port-obj #x10)) 0)            ; port.pending_count == 0
    (check-eq 45 (lle-phys-read32 0 (+ port-obj #x14)) 3)            ; port.accept_count == 3
    (check-eq 46 (lle-phys-read32 0 (+ port-obj #x18)) 1)            ; port.empty_accept_count == 1
    (check-eq 47 (lle-phys-read32 0 (+ port-obj #x1C)) #x0000000E)   ; port.conn_mask == bits 1..3
    (check-eq 48 (lle-phys-read32 0 (+ port-obj #x24)) 1)            ; port.close_count == 1
    (check-eq 49 (lle-phys-read32 0 (+ sess-tbl #x04)) 0)            ; sess[0].valid == 0 (closed)
    (check-eq 50 (lle-phys-read32 0 (+ sess-tbl #x0C)) 0)            ; sess[1].valid == 0 (closed)
    (check-eq 51 (lle-phys-read32 0 (+ sess-tbl #x14)) 0)            ; sess[2].valid == 0 (closed)
    (check-eq 52 (lle-phys-read32 0 (+ sess-tbl #x18)) 3)            ; sess_close_count == 3
    (check-eq 53 (lle-phys-read32 0 (+ arb-obj  #x00)) 0)            ; arb.hdl == 0 (closed)
    (check-eq 54 (lle-phys-read32 0 (+ arb-obj  #x04)) 0)            ; arb.valid == 0 (closed)
    (check-eq 55 (lle-phys-read32 0 (+ arb-obj  #x08)) 3)            ; arb.wait_count == 3
    (check-eq 56 (lle-phys-read32 0 (+ arb-obj  #x0C)) 3)            ; arb.wake_ack_count == 3
    (check-eq 57 (lle-phys-read32 0 (+ arb-obj  #x10)) 1)            ; arb.sig_count == 1
    (check-eq 58 (lle-phys-read32 0 (+ arb-obj  #x14)) 1)            ; arb.sgi4_count == 1
    (check-eq 59 (lle-phys-read32 0 (+ arb-obj  #x18)) 1)            ; arb.close_count == 1
    (check-eq 60 (lle-phys-read32 0 (+ arb-obj  #x1C)) 0)            ; arb.wait_mask == 0
    (check-eq 61 (lle-phys-read32 0 (+ arb-obj  #x20)) 1)            ; arb_word == 1
    (check-eq 62 (lle-phys-read32 0 (+ arb-work #x04)) #x0000000E)   ; done_mask == bits 1..3
    (check-eq 63 (lle-phys-read32 0 (+ arb-work #x08)) 3)            ; done_count == 3
    (check-eq 64 (lle-phys-read32 0 (+ arb-work #x0C)) 3)            ; qmem_count == 3
    (check-eq 65 (lle-phys-read32 0 (+ arb-work #x10)) 5)            ; total_close_count == 5

    ;; 14) Verify Core 0 Userland Telemetry
    (check-eq 66 (lle-phys-read32 0 (+ user-log #x00)) 0)            ; core 0
    (check-eq 67 (lle-phys-read32 0 (+ user-log #x04)) #x10)         ; User mode #x10
    (check-eq 68 (lle-phys-read32 0 (+ user-log #x08)) tls-base)     ; TPIDRURO
    (check-eq 69 (lle-phys-read32 0 (+ user-log #x0C)) port-hdl)     ; CreatePort #x00020001
    (check-eq 70 (lle-phys-read32 0 (+ user-log #x10)) srv-hdl1)     ; AcceptSession #1
    (check-eq 71 (lle-phys-read32 0 (+ user-log #x14)) srv-hdl2)     ; AcceptSession #2
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x18)) srv-hdl3)     ; AcceptSession #3
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x1C)) err-not-found) ; empty AcceptSession -> ERR_NOT_FOUND
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x20)) arb-hdl)      ; CreateAddressArbiter #x000A0001
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x24)) 0)            ; ArbitrateAddress(SIGNAL) rc == 0
    (check-eq 76 (lle-phys-read32 0 (+ user-log #x28)) exp-h0)       ; PXI reply SHA-256 H0
    (check-eq 77 (lle-phys-read32 0 (+ user-log #x2C)) #x10)         ; final User mode #x10
    (check-eq 78 (lle-phys-read32 0 (+ user-log #x30)) 0)            ; Core 0 on-CPU diff == 0

    ;; 15) Verify Cores 1..3 Worker Userland Telemetry
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (ehdl (+ cli-hdl-base c))
             (base (+ 79 (* i 11))))
        (declare (type u32 c ul etls ehdl base))
        (check-eq (+ base 0)  (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1)  (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2)  (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3)  (lle-phys-read32 0 (+ ul #x0C)) ehdl)  ; ConnectToPort client handle
        (check-eq (+ base 4)  (lle-phys-read32 0 (+ ul #x10)) 0)     ; ArbitrateAddress rc == 0
        (check-eq (+ base 5)  (lle-phys-read32 0 (+ ul #x14)) 1)     ; arb_word == 1 after wakeup
        (check-eq (+ base 6)  (lle-phys-read32 0 (+ ul #x18)) pt-va) ; QueryMemory base == #x00104000
        (check-eq (+ base 7)  (lle-phys-read32 0 (+ ul #x1C)) #x1000) ; QueryMemory size == #x1000
        (check-eq (+ base 8)  (lle-phys-read32 0 (+ ul #x20)) 3)     ; QueryMemory perm == 3 (RW)
        (check-eq (+ base 9)  (lle-phys-read32 0 (+ ul #x24)) #x10)  ; final User mode #x10
        (check-eq (+ base 10) (lle-phys-read32 0 (+ ul #x28)) 0)))   ; worker on-CPU diff == 0

    ;; 16) Verify ARM9 Process9 Telemetry, 64-byte NDMA0 Copy in FCRAM, and SHA-256 H0..H7
    (check-eq 112 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)    ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 113 (lle-phys-read32 1 (+ p9-log #x04)) #x000000C9)    ; PXI_SYNC9 byte #xC9
    (check-eq 114 (lle-phys-read32 1 (+ p9-log #x08)) #x00030081)    ; cmd
    (check-eq 115 (lle-phys-read32 1 (+ p9-log #x0C)) fcram-src)     ; fcram-src
    (check-eq 116 (lle-phys-read32 1 (+ p9-log #x10)) fcram-dst)     ; fcram-dst
    (check-eq 117 (lle-phys-read32 1 (+ p9-log #x14)) sha-out)       ; sha-out
    (check-eq 118 (lle-phys-read32 1 (+ p9-log #x18)) 16)            ; word count == 16
    (check-eq 119 (lle-phys-read32 1 (+ p9-log #x1C)) #x00000001)    ; NDMA0 IRQ9 #0
    (check-eq 120 (lle-phys-read32 1 (+ p9-log #x20)) #x50000000)    ; NDMA0_CNT bit 31 cleared
    (check-eq 121 (lle-phys-read32 1 (+ p9-log #x24)) #x00200000)    ; SHA-256 IRQ9 #21
    (check-eq 122 (lle-phys-read32 1 (+ p9-log #x28)) 2)             ; SHA_BLKCNT == 2
    (check-eq 123 (lle-phys-read32 1 (+ p9-log #x4C)) 0)             ; Process9 on-CPU diff == 0
    (check-eq 124 (lle-phys-read32 0 (+ fcram-dst #x00)) w0)
    (check-eq 125 (lle-phys-read32 0 (+ fcram-dst #x04)) w1)
    (check-eq 126 (lle-phys-read32 0 (+ fcram-dst #x08)) w2)
    (check-eq 127 (lle-phys-read32 0 (+ fcram-dst #x0C)) w3)
    (check-eq 128 (lle-phys-read32 0 (+ fcram-dst #x10)) w4)
    (check-eq 129 (lle-phys-read32 0 (+ fcram-dst #x14)) w5)
    (check-eq 130 (lle-phys-read32 0 (+ fcram-dst #x18)) w6)
    (check-eq 131 (lle-phys-read32 0 (+ fcram-dst #x1C)) w7)
    (check-eq 132 (lle-phys-read32 0 (+ fcram-dst #x20)) w8)
    (check-eq 133 (lle-phys-read32 0 (+ fcram-dst #x24)) w9)
    (check-eq 134 (lle-phys-read32 0 (+ fcram-dst #x28)) w10)
    (check-eq 135 (lle-phys-read32 0 (+ fcram-dst #x2C)) w11)
    (check-eq 136 (lle-phys-read32 0 (+ fcram-dst #x30)) w12)
    (check-eq 137 (lle-phys-read32 0 (+ fcram-dst #x34)) w13)
    (check-eq 138 (lle-phys-read32 0 (+ fcram-dst #x38)) w14)
    (check-eq 139 (lle-phys-read32 0 (+ fcram-dst #x3C)) w15)
    (check-eq 140 (lle-phys-read32 0 (+ sha-out   #x00)) exp-h0)
    (check-eq 141 (lle-phys-read32 0 (+ sha-out   #x04)) exp-h1)
    (check-eq 142 (lle-phys-read32 0 (+ sha-out   #x08)) exp-h2)
    (check-eq 143 (lle-phys-read32 0 (+ sha-out   #x0C)) exp-h3)
    (check-eq 144 (lle-phys-read32 0 (+ sha-out   #x10)) exp-h4)
    (check-eq 145 (lle-phys-read32 0 (+ sha-out   #x14)) exp-h5)
    (check-eq 146 (lle-phys-read32 0 (+ sha-out   #x18)) exp-h6)
    (check-eq 147 (lle-phys-read32 0 (+ sha-out   #x1C)) exp-h7)

    ;; 17) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 148 *lle-fault* 0)
    (check-eq 149 (arm-irq-line *arm11-0*) 0)
    (check-eq 150 (arm-irq-line *arm11-1*) 0)
    (check-eq 151 (arm-irq-line *arm11-2*) 0)
    (check-eq 152 (arm-irq-line *arm11-3*) 0)
    (check-eq 153 (arm-irq-line *arm9*)    0)
    (check-eq 154 (lle-phys-read32 1 #x10001004) 0)                  ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 155 c) (lle-phys-read32 0 #x17E0010C) 1023))      ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 159 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-accept-arb-querymem-ndma-sha256-batch129)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_accept_arb_querymem_ndma_sha256_batch129 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_accept_arb_querymem_ndma_sha256_batch129: PASS")
  nil)

(main)
