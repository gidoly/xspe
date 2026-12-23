;;;; live_native_firm_quad_arm11_port_session_ndma_ecb_sha1_batch134.lisp - 3DS (CTR) LLE Batch 134:
;;;;   Live NATIVE_FIRM Quad-ARM11 Authentic CTR Port/Session & Notification SVCs
;;;;   (SVC #0x47 CreatePort with duplicate-name ERR_ALREADY_EXISTS rejection /
;;;;   SVC #0x2D ConnectToPort across Cores 1..3 with 4th-connect ERR_MAX_SESSIONS rejection /
;;;;   SVC #0x4A AcceptSession x3 + empty ERR_NOT_FOUND / SVC #0x48 CreateSessionToPort /
;;;;   SVC #0x49 CreateSession anonymous pair / SVC #0x3C Break notification-only debug telemetry /
;;;;   SVC #0x23 CloseHandle cleanup + invalid-handle negative checks) + ARM9 Process9 Live
;;;;   Hardware NDMA0 (#x10002000, IRQ9 #0) -> AES-128-ECB Encrypt (mode 7) & Decrypt (mode 6)
;;;;   Round-Trip (#x10009000, IRQ9 #15) -> SHA-1 (#x1000A000, mode 2, OUT_BE, IRQ9 #21) over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC/PTimer #x17E AP=1 Kernel-only 1 MiB
;;;;        Sections; HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 #xFFF -> L2 #xF0 AP=1) +
;;;;        SCTLR M=1, V=1 (HIVECS) + per-core TPIDRURO TLS, then drop to User mode (#x10).
;;;;   2) Quad-ARM11 Port/Session & Notification SVCs across all 4 cores:
;;;;      - Core 0 creates named port "ecb:" (max_sessions=3) via SVC #0x47 CreatePort -> returns
;;;;        server/client port pair (#x00020001, #x00020002); duplicate CreatePort("ecb:", 3)
;;;;        rejected with ERR_ALREADY_EXISTS (#xD8E007F6); bad ConnectToPort("bad:") rejected with
;;;;        ERR_NOT_FOUND (#xD88007FA).
;;;;      - Cores 1..3 connect to "ecb:" via SVC #0x2D ConnectToPort -> client session handles
;;;;        #x00010001..#x00010003 (conn_count -> 3, conn_mask -> #x0E).
;;;;      - Core 0 attempts 4th ConnectToPort("ecb:") -> rejected with ERR_MAX_SESSIONS (#xD86007F4),
;;;;        accepts all 3 client sessions via SVC #0x4A AcceptSession(#x00020001) ->
;;;;        #x00080001..#x00080003, and verifies 4th empty AcceptSession -> ERR_NOT_FOUND.
;;;;      - Cores 1..3 wait for accept_count == 3, close their client session handles via
;;;;        SVC #0x23 CloseHandle, mark completion in work-st (done_mask -> #x0E, done_count -> 3),
;;;;        and park cleanly in User mode (#x10).
;;;;      - Core 0 creates direct client session via SVC #0x48 CreateSessionToPort(#x00020002) ->
;;;;        #x00040001, creates paired anonymous server/client sessions via SVC #0x49 CreateSession ->
;;;;        (#x00050001, #x00050002), invokes notification-only SVC #0x3C Break(#x4) recording
;;;;        debug telemetry without halting, verifies ERR_INVALID_HANDLE (#xD8E007F7) on 4 SVCs
;;;;        (#x4A/#x48/#x23/#x32) with #xDEADBEEF (inv_hdl_count -> 4), waits for Cores 1..3, and
;;;;        closes all 8 Core 0 handles via SVC #0x23 CloseHandle (total close_count -> 11).
;;;;   3) ARM9 Process9 Live Hardware NDMA0 + AES-128-ECB Round-Trip + SHA-1 over PXI:
;;;;      - Core 0 sends PXI11->9 (IRQ9 #12, sync #xD4, cmd #x00030134) to ARM9 Process9.
;;;;      - ARM9 Process9 copies 16-byte NIST FIPS-197 plaintext PT[0..3] from fcram-src (#x20015000)
;;;;        to fcram-stage (#x20016000) via live NDMA0 (#x10002000, 4 words, IRQ9 #0), encrypts
;;;;        fcram-stage -> fcram-ct (#x20017000) via hardware AES-128-ECB (mode 7, keyslot #x11,
;;;;        IN_BE | OUT_BE, IRQ9 #15), decrypts fcram-ct -> fcram-stage+0x10 via hardware
;;;;        AES-128-ECB (mode 6, keyslot #x11, IN_BE | OUT_BE, IRQ9 #15) verifying bit-exact
;;;;        plaintext recovery, hashes 16-byte BE CT[0..3] with hardware SHA-1 (#x1000A000,
;;;;        mode 2, OUT_BE, IRQ9 #21, SHA_BLKCNT=1), stores H0..H4 to sha-out (#x20017400), and
;;;;        replies (0, ct0, H0) over PXI9->11 (GIC SPI #x50, sync #x9E).
;;;;      - Core 0 verifies NDMA0-staged PT[0..3], Python-verified AES-128-ECB CT[0..3], decrypted
;;;;        PT[0..3] == original PT[0..3], and SHA-1 H0..H4 in User mode (#x10), then parks cleanly.
;;;;   4) Clean Final Hardware State:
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

(defun emit-sub-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-bcs (target)
  (declare (type u32 target))
  (emit-branch #x2A000000 target))

(defun emit-bls (target)
  (declare (type u32 target))
  (emit-branch #x9A000000 target))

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

(defun emit-chk-reg-reg (reg exp-reg)
  "XOR REG against EXP-REG into r1 and OR into mismatch accumulator r8 (clobbers r1)."
  (declare (type u32 reg exp-reg))
  (emit-eor 1 reg exp-reg)
  (emit-orr 8 8 1)
  nil)

;;; ---- Main Batch 134 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-port-session-ndma-ecb-sha1-batch134 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)
         ;; Process9 FCRAM buffers
         (fcram-src       #x20015000)       ; +0x00..+0x0C: 16-byte plaintext PT[0..3]
         (fcram-stage     #x20016000)       ; +0x00..+0x0C: NDMA0 staging PT[0..3], +0x10..+0x1C: decrypted PT[0..3]
         (fcram-ct        #x20017000)       ; +0x00..+0x0C: AES-128-ECB ciphertext CT[0..3]
         (sha-out         #x20017400)       ; +0x00..+0x10: SHA-1 digest H0..H4
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Per-core SP_usr = user-sp0 + (core+1)*#x100
         (a11-user        #x1FF82000)       ; Core 0 main (#x1FF82000) + Cores 1..3 worker (#x1FF82800)
         (a11-worker      (+ a11-user #x800))
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log
         (port-obj        #x1FF83200)       ; Port/Session/Break kernel state + spinlock (+0x00)
         (work-st         #x1FF83400)       ; Shared worker completion mask/count + spinlock (+0x00)
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000 (AP=1)
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 NDMA0 + AES-128-ECB round-trip + SHA-1 PXI service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Authentic CTR Port/Session handles, names & error constants
         (srv-port-hdl    #x00020001)       ; SVC #0x47 CreatePort server port handle
         (cli-port-hdl    #x00020002)       ; SVC #0x47 CreatePort client port handle
         (cli-sess-base   #x00010000)       ; SVC #0x2D ConnectToPort client handles (#x00010001..#x00010003)
         (srv-sess-base   #x00080000)       ; SVC #0x4A AcceptSession server handles (#x00080001..#x00080003)
         (direct-sess-hdl #x00040001)       ; SVC #0x48 CreateSessionToPort handle
         (anon-srv-hdl    #x00050001)       ; SVC #0x49 CreateSession server handle
         (anon-cli-hdl    #x00050002)       ; SVC #0x49 CreateSession client handle
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (port-name       #x3A626365)       ; "ecb:"
         (bad-port-name   #x3A646162)       ; "bad:"
         (break-notify    #x00000004)       ; USERBREAK_PANIC / notification-only reason (#x4)
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         (err-already     #xD8E007F6)       ; ERR_ALREADY_EXISTS
         (err-max-sess    #xD86007F4)       ; ERR_MAX_SESSIONS
         (err-not-found   #xD88007FA)       ; ERR_NOT_FOUND
         ;; NIST FIPS-197 Appendix B AES-128-ECB key & plaintext (BE):
         ;;   Key     = #x2B7E1516 #x28AED2A6 #xABF71588 #x09CF4F3C
         ;;   PT[0..3]= #x3243F6A8 #x885A308D #x313198A2 #xE0370734
         ;; Python-verified AES-128-ECB ciphertext CT[0..3] (mode 7 enc / mode 6 dec):
         ;;   CT[0..3]= #x3925841D #x02DC09FB #xDC118597 #x196A0B32
         ;; Python-verified SHA-1 over 16-byte BE CT[0..3] (mode 2, OUT_BE):
         ;;   H0..H4  = #x6E413713 #x65B40BA6 #x9B3DA9F1 #x7BD35B56 #x1EF2220F
         (pt0             #x3243F6A8)
         (pt1             #x885A308D)
         (pt2             #x313198A2)
         (pt3             #xE0370734)
         (aes-k0          #x2B7E1516)
         (aes-k1          #x28AED2A6)
         (aes-k2          #xABF71588)
         (aes-k3          #x09CF4F3C)
         (exp-ct0         #x3925841D)
         (exp-ct1         #x02DC09FB)
         (exp-ct2         #xDC118597)
         (exp-ct3         #x196A0B32)
         (exp-h0          #x6E413713)
         (exp-h1          #x65B40BA6)
         (exp-h2          #x9B3DA9F1)
         (exp-h3          #x7BD35B56)
         (exp-h4          #x1EF2220F)
         (break-ret-pc    0)
         (c0-park         0)
         (wk-park         0)
         (a9-park         0))
    (declare (type u32 u0 insns11-0 insns9-0 ttbr0 l2-vec
                   fcram-src fcram-stage fcram-ct sha-out a11-kern tls-base user-sp0
                   a11-user a11-worker kern-log port-obj work-st user-log
                   svc-sp0 hivecs-pa p9-entry p9-log
                   srv-port-hdl cli-port-hdl cli-sess-base srv-sess-base
                   direct-sess-hdl anon-srv-hdl anon-cli-hdl pxi-handle
                   port-name bad-port-name break-notify
                   err-inv-handle err-already err-max-sess err-not-found
                   pt0 pt1 pt2 pt3 aes-k0 aes-k1 aes-k2 aes-k3
                   exp-ct0 exp-ct1 exp-ct2 exp-ct3
                   exp-h0 exp-h1 exp-h2 exp-h3 exp-h4
                   break-ret-pc c0-park wk-park a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9)
    (gic-enable-core-id #x50 0)

    ;; 2) Configure ARM9 IRQ9 controller (#0 = NDMA0, #12 = PXI_SYNC11, #15 = AES, #21 = SHA) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 0) (ash 1 12) (ash 1 15) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, FCRAM buffers, TLS, kernel objects, and logs
    (lle-zero-range ttbr0 #x5000)
    (lle-zero-range fcram-src #x3000)
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ port-obj (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 32)
      (lle-phys-write32 0 (+ work-st (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))

    ;; 3b) Seed 16-byte plaintext PT[0..3] in FCRAM source buffer for live NDMA0 transfer
    (lle-phys-write32 0 (+ fcram-src #x00) pt0)
    (lle-phys-write32 0 (+ fcram-src #x04) pt1)
    (lle-phys-write32 0 (+ fcram-src #x08) pt2)
    (lle-phys-write32 0 (+ fcram-src #x0C) pt3)

    ;; 4) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM): AP=1 Kernel-only 1 MiB Section (#x20000402)
    ;;    - #x101 (PXI11): AP=1 Kernel-only 1 MiB Section (#x10100402)
    ;;    - #x17E (GIC/PTimer): AP=1 Kernel-only 1 MiB Section (#x17E00402)
    ;;    - #xFFF -> l2-vec -> #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))

    ;; 5) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handlers at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xBC0))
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
    (emit-cmp-imm 4 #x47)
    (emit-beq (+ hivecs-pa #x120))          ; SVC #0x47 -> CreatePort
    (emit-cmp-imm 4 #x2D)
    (emit-beq (+ hivecs-pa #x220))          ; SVC #0x2D -> ConnectToPort
    (emit-cmp-imm 4 #x4A)
    (emit-beq (+ hivecs-pa #x3A0))          ; SVC #0x4A -> AcceptSession
    (emit-cmp-imm 4 #x48)
    (emit-beq (+ hivecs-pa #x500))          ; SVC #0x48 -> CreateSessionToPort
    (emit-cmp-imm 4 #x49)
    (emit-beq (+ hivecs-pa #x5C0))          ; SVC #0x49 -> CreateSession
    (emit-cmp-imm 4 #x3C)
    (emit-beq (+ hivecs-pa #x660))          ; SVC #0x3C -> Break (notification-only)
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x700))          ; SVC #0x23 -> CloseHandle
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x880))          ; SVC #0x32 -> SendSyncRequest (PXI)
    (emit-b (+ hivecs-pa #xB20))
    (when (> *emit-pc* (+ hivecs-pa #x120))
      (error "SVC dispatcher overflow"))

    ;; 5b) SVC #0x47 (CreatePort) at +0x120:
    ;;     r1 = port_name ("ecb:"), r2 = max_sessions (3)
    ;;     -> r0 = 0, r1 = srv-port-hdl (#x00020001), r2 = cli-port-hdl (#x00020002)
    ;;     Rejects duplicate name with ERR_ALREADY_EXISTS (#xD8E007F6).
    (setq *emit-pc* (+ hivecs-pa #x120))
    (emit-lit 8 port-obj)
    (emit-ldr 6 8 #x04)                     ; port.valid
    (emit-cmp-imm 6 1)
    (emit-bne (+ hivecs-pa #x13C))          ; not yet created -> create
    (emit-ldr 6 8 #x10)                     ; port.name
    (emit-cmp-reg 6 1)
    (emit-beq (+ hivecs-pa #x1E0))          ; duplicate name -> ERR_ALREADY_EXISTS
    (setq *emit-pc* (+ hivecs-pa #x13C))
    (emit-lit 6 srv-port-hdl)
    (emit-lit 7 cli-port-hdl)
    (emit-str 6 8 #x08)                     ; port.srv_hdl = #x00020001
    (emit-str 7 8 #x0C)                     ; port.cli_hdl = #x00020002
    (emit-str 1 8 #x10)                     ; port.name = "ecb:"
    (emit-str 2 8 #x14)                     ; port.max_sessions = 3
    (emit-mov 3 0)
    (emit-str 3 8 #x18)                     ; port.conn_count = 0
    (emit-str 3 8 #x1C)                     ; port.pending_count = 0
    (emit-str 3 8 #x20)                     ; port.accept_count = 0
    (emit-str 3 8 #x24)                     ; port.conn_mask = 0
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; port.valid = 1
    (emit-dmb-reg 3)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x47
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = #x00020001
    (emit-str 7 11 #x08)                    ; kern-log[0x08] = #x00020002
    (emit-mov-reg 1 6)
    (emit-mov-reg 2 7)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1E0))
      (error "SVC #0x47 main path overflow"))
    ;; Duplicate name rejection -> ERR_ALREADY_EXISTS
    (setq *emit-pc* (+ hivecs-pa #x1E0))
    (emit-ldr 2 8 #x28) (emit-add-imm 2 2 1) (emit-str 2 8 #x28) ; dup_reject_count++
    (emit-lit 0 err-already)
    (emit-str 0 11 #x24)                    ; kern-log[0x24] = ERR_ALREADY_EXISTS
    (emit-mov 1 0)
    (emit-mov 2 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x220))
      (error "SVC #0x47 handler overflow"))

    ;; 5c) SVC #0x2D (ConnectToPort) at +0x220:
    ;;     r1 = port_name. Under port.lock:
    ;;     - If !valid or name mismatch -> not_found_count++, ERR_NOT_FOUND (#xD88007FA)
    ;;     - If conn_count >= max_sessions -> max_reject_count++, ERR_MAX_SESSIONS (#xD86007F4)
    ;;     - Else conn_count++, pending_count++, conn_mask |= 1<<core, r1 = #x00010000 + core
    (setq *emit-pc* (+ hivecs-pa #x220))
    (emit-lit 8 port-obj)
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 8) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 6 3 8) (emit-cmp-imm 6 0) (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x04)                     ; port.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x310))          ; not found
    (emit-ldr 2 8 #x10)                     ; port.name
    (emit-cmp-reg 1 2)
    (emit-bne (+ hivecs-pa #x310))          ; name mismatch -> ERR_NOT_FOUND
    (emit-ldr 2 8 #x18)                     ; r2 = conn_count
    (emit-ldr 3 8 #x14)                     ; r3 = max_sessions (3)
    (emit-cmp-reg 2 3)
    (emit-bcs (+ hivecs-pa #x350))          ; conn_count >= max_sessions -> ERR_MAX_SESSIONS
    (emit-add-imm 2 2 1) (emit-str 2 8 #x18) ; conn_count++
    (emit-ldr 2 8 #x1C) (emit-add-imm 2 2 1) (emit-str 2 8 #x1C) ; pending_count++
    (emit-mov 7 1) (emit-lsl-reg 7 7 9)     ; 1 << core_id
    (emit-ldr 2 8 #x24) (emit-orr 2 2 7) (emit-str 2 8 #x24)     ; conn_mask |= (1<<core)
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 8 #x00)      ; unlock port.lock
    (emit-dmb-reg 3)
    (emit-lit 1 cli-sess-base)
    (emit-add-reg 1 1 9)                    ; r1 = #x00010000 + core_id
    (emit-str 4 11 #x0C)                    ; kern-log[0x0C] = #x2D
    (emit-add-imm 2 11 #x40)
    (emit-str-idx4 1 2 9)                   ; kern-log[0x40 + core*4] = client handle
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x310))
      (error "SVC #0x2D main path overflow"))
    ;; ConnectToPort ERR_NOT_FOUND path at +0x310
    (setq *emit-pc* (+ hivecs-pa #x310))
    (emit-ldr 2 8 #x44) (emit-add-imm 2 2 1) (emit-str 2 8 #x44) ; not_found_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 8 #x00)      ; unlock port.lock
    (emit-lit 0 err-not-found)
    (emit-str 0 11 #x28)                    ; kern-log[0x28] = ERR_NOT_FOUND
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x350))
      (error "SVC #0x2D not-found path overflow"))
    ;; ConnectToPort ERR_MAX_SESSIONS path at +0x350
    (setq *emit-pc* (+ hivecs-pa #x350))
    (emit-ldr 2 8 #x2C) (emit-add-imm 2 2 1) (emit-str 2 8 #x2C) ; max_reject_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 8 #x00)      ; unlock port.lock
    (emit-lit 0 err-max-sess)
    (emit-str 0 11 #x2C)                    ; kern-log[0x2C] = ERR_MAX_SESSIONS
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x3A0))
      (error "SVC #0x2D handler overflow"))

    ;; 5d) SVC #0x4A (AcceptSession) at +0x3A0:
    ;;     r1 = server_port_hdl (#x00020001). Under port.lock:
    ;;     - If !valid or r1 != srv_hdl -> unlock + ERR_INVALID_HANDLE
    ;;     - If pending_count == 0 -> empty_accept_count++, unlock + ERR_NOT_FOUND
    ;;     - Else pending_count--, accept_count++, stores #x00080000+accept_count, returns r0=0, r1=hdl
    (setq *emit-pc* (+ hivecs-pa #x3A0))
    (emit-lit 8 port-obj)
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 8) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 6 3 8) (emit-cmp-imm 6 0) (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x04)                     ; port.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x4D0))
    (emit-ldr 2 8 #x08)                     ; port.srv_hdl
    (emit-cmp-reg 1 2)
    (emit-bne (+ hivecs-pa #x4D0))
    (emit-ldr 2 8 #x1C)                     ; r2 = pending_count
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x488))          ; empty -> ERR_NOT_FOUND
    (emit-subs-imm 2 2 1)
    (emit-str 2 8 #x1C)                     ; pending_count--
    (emit-ldr 3 8 #x20)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x20)                     ; accept_count++ (1..3)
    (emit-lit 1 srv-sess-base)
    (emit-add-reg 1 1 3)                    ; r1 = #x00080000 + accept_count
    (emit-subs-imm 2 3 1)                   ; r2 = accept_count - 1 (0..2)
    (emit-add-imm 7 8 #x48)
    (emit-str-idx4 1 7 2)                   ; port-obj[0x48 + (accept_count-1)*4] = r1
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 8 #x00)      ; unlock port.lock
    (emit-dmb-reg 3)
    (emit-str 4 11 #x10)                    ; kern-log[0x10] = #x4A
    (emit-str 1 11 #x14)                    ; kern-log[0x14] = last accepted session handle
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x488))
      (error "SVC #0x4A main path overflow"))
    ;; AcceptSession empty queue -> ERR_NOT_FOUND at +0x488
    (setq *emit-pc* (+ hivecs-pa #x488))
    (emit-ldr 2 8 #x30) (emit-add-imm 2 2 1) (emit-str 2 8 #x30) ; empty_accept_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 8 #x00)      ; unlock port.lock
    (emit-lit 0 err-not-found)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x4D0))
      (error "SVC #0x4A empty path overflow"))
    ;; AcceptSession invalid handle -> unlock + shared ERR_INVALID_HANDLE at +0x4D0
    (setq *emit-pc* (+ hivecs-pa #x4D0))
    (emit-mov 3 0) (emit-str 3 8 #x00)      ; unlock port.lock
    (emit-b (+ hivecs-pa #xB20))
    (when (> *emit-pc* (+ hivecs-pa #x500))
      (error "SVC #0x4A handler overflow"))

    ;; 5e) SVC #0x48 (CreateSessionToPort) at +0x500:
    ;;     r1 = cli-port-hdl (#x00020002) -> r0 = 0, r1 = direct-sess-hdl (#x00040001)
    (setq *emit-pc* (+ hivecs-pa #x500))
    (emit-lit 8 port-obj)
    (emit-ldr 2 8 #x04)                     ; port.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #xB20))
    (emit-ldr 2 8 #x0C)                     ; port.cli_hdl (#x00020002)
    (emit-cmp-reg 1 2)
    (emit-bne (+ hivecs-pa #xB20))
    (emit-ldr 2 8 #x34) (emit-add-imm 2 2 1) (emit-str 2 8 #x34) ; direct_sess_count++
    (emit-lit 1 direct-sess-hdl)
    (emit-str 1 8 #x54)                     ; port.direct_hdl = #x00040001
    (emit-str 4 11 #x18)                    ; kern-log[0x18] = #x48
    (emit-str 1 11 #x1C)                    ; kern-log[0x1C] = #x00040001
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x5C0))
      (error "SVC #0x48 handler overflow"))

    ;; 5f) SVC #0x49 (CreateSession) at +0x5C0:
    ;;     Creates paired anonymous server/client session handles:
    ;;     r0 = 0, r1 = anon-srv-hdl (#x00050001), r2 = anon-cli-hdl (#x00050002)
    (setq *emit-pc* (+ hivecs-pa #x5C0))
    (emit-lit 8 port-obj)
    (emit-ldr 2 8 #x38) (emit-add-imm 2 2 1) (emit-str 2 8 #x38) ; anon_pair_count++
    (emit-lit 1 anon-srv-hdl)
    (emit-lit 2 anon-cli-hdl)
    (emit-str 1 8 #x58)                     ; port.anon_srv_hdl = #x00050001
    (emit-str 2 8 #x5C)                     ; port.anon_cli_hdl = #x00050002
    (emit-str 4 11 #x20)                    ; kern-log[0x20] = #x49
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x660))
      (error "SVC #0x49 handler overflow"))

    ;; 5g) SVC #0x3C (Break — notification-only USERBREAK_PANIC / debug telemetry) at +0x660:
    ;;     r0 = reason (#x4). Records debug telemetry in port-obj[0x60..0x70] and returns r0=0 WITHOUT halting.
    (setq *emit-pc* (+ hivecs-pa #x660))
    (emit-lit 8 port-obj)
    (emit-ldr 2 8 #x60) (emit-add-imm 2 2 1) (emit-str 2 8 #x60) ; break_count++
    (emit-str 0 8 #x64)                     ; break_reason = #x4
    (emit-str 9 8 #x68)                     ; break_core = core_id (0)
    (emit-str 14 8 #x6C)                    ; break_lr = return PC in Core 0 userland
    (emit-mov 2 1)
    (emit-str 2 8 #x70)                     ; break_notify_flag = 1
    (emit-str 4 11 #x30)                    ; kern-log[0x30] = #x3C
    (emit-str 0 11 #x34)                    ; kern-log[0x34] = reason (#x4)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x700))
      (error "SVC #0x3C handler overflow"))

    ;; 5h) SVC #0x23 (CloseHandle) at +0x700:
    ;;     r0 = handle. Validates against live port/session handles, increments close_count under
    ;;     port.lock (and clears port.valid on server port close), else ERR_INVALID_HANDLE.
    (setq *emit-pc* (+ hivecs-pa #x700))
    (emit-lit 8 port-obj)
    (let ((close-ok (+ hivecs-pa #x7D0)))
      (declare (type u32 close-ok))
      (emit-lit 6 srv-port-hdl) (emit-cmp-reg 0 6) (emit-beq close-ok)
      (emit-lit 6 cli-port-hdl) (emit-cmp-reg 0 6) (emit-beq close-ok)
      (emit-lit 6 direct-sess-hdl) (emit-cmp-reg 0 6) (emit-beq close-ok)
      (emit-lit 6 anon-srv-hdl) (emit-cmp-reg 0 6) (emit-beq close-ok)
      (emit-lit 6 anon-cli-hdl) (emit-cmp-reg 0 6) (emit-beq close-ok)
      (emit-lit 6 (+ cli-sess-base 1))
      (emit-sub-reg 2 0 6) (emit-cmp-imm 2 2) (emit-bls close-ok)
      (emit-lit 6 (+ srv-sess-base 1))
      (emit-sub-reg 2 0 6) (emit-cmp-imm 2 2) (emit-bls close-ok)
      (emit-b (+ hivecs-pa #xB20))
      (when (> *emit-pc* close-ok)
        (error "SVC #0x23 dispatch overflow"))
      (setq *emit-pc* close-ok)
      (let ((spin *emit-pc*))
        (declare (type u32 spin))
        (emit-ldrex 2 8) (emit-cmp-imm 2 0) (emit-bne spin)
        (emit-mov 3 1) (emit-strex 6 3 8) (emit-cmp-imm 6 0) (emit-bne spin))
      (emit-dmb-reg 3)
      (emit-ldr 2 8 #x3C) (emit-add-imm 2 2 1) (emit-str 2 8 #x3C) ; close_count++
      (emit-lit 6 srv-port-hdl)
      (emit-cmp-reg 0 6)
      (emit-bne (+ *emit-pc* 12))
      (emit-mov 2 0)
      (emit-str 2 8 #x04)                   ; closing server port clears port.valid = 0
      (emit-dmb-reg 3)
      (emit-mov 3 0) (emit-str 3 8 #x00)    ; unlock port.lock
      (emit-dmb-reg 3)
      (emit-str 4 11 #x38)                  ; kern-log[0x38] = #x23
      (emit-mov 0 0)
      (emit-w #xE8BD4FF0)
      (emit-w #xE1B0F00E))
    (when (> *emit-pc* (+ hivecs-pa #x880))
      (error "SVC #0x23 handler overflow"))

    ;; 5i) SVC #0x32 (SendSyncRequest — Core 0 -> ARM9 Process9 PXI) at +0x880:
    ;;     Sends (cmd=#x00030134, fcram-src, fcram-stage, fcram-ct, sha-out) over PXI11->9
    ;;     (IRQ9 #12, sync #xD4), waits in WFI for ARM9 reply (GIC SPI #x50, sync #x9E),
    ;;     pops (result, ct0, sha1_h0), and copies staged PT[0..3], CT[0..3], decrypted PT[0..3],
    ;;     and SHA-1 H0..H4 into Core 0 TLS.
    (setq *emit-pc* (+ hivecs-pa #x880))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xB20))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-lit 2 #x00030134) (emit-str 2 4 #x08) ; PXI_SEND11[0] = cmd
    (emit-lit 2 fcram-src)   (emit-str 2 4 #x08) ; PXI_SEND11[1] = fcram-src
    (emit-lit 2 fcram-stage) (emit-str 2 4 #x08) ; PXI_SEND11[2] = fcram-stage
    (emit-lit 2 fcram-ct)    (emit-str 2 4 #x08) ; PXI_SEND11[3] = fcram-ct
    (emit-lit 2 sha-out)     (emit-str 2 4 #x08) ; PXI_SEND11[4] = sha-out
    (emit-lit 1 #xA000D400)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xD4
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x9E
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x9E
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = ct0
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11[2] = sha1_h0
    (emit-str 6 5 #x80)                     ; TLS[0x80] = result (0)
    (emit-str 7 5 #x84)                     ; TLS[0x84] = ct0
    (emit-str 8 5 #x88)                     ; TLS[0x88] = sha1_h0
    ;; Copy NDMA0-staged PT[0..3] -> TLS [0x90..0x9C] and decrypted PT[0..3] -> TLS [0xB0..0xBC]
    (emit-lit 6 fcram-stage)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #x90 (* i 4)))
      (emit-ldr 2 6 (+ #x10 (* i 4)))
      (emit-str 2 5 (+ #xB0 (* i 4))))
    ;; Copy AES-128-ECB CT[0..3] -> TLS [0xA0..0xAC]
    (emit-lit 6 fcram-ct)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xA0 (* i 4))))
    ;; Copy SHA-1 H0..H4 -> TLS [0xC0..0xD0]
    (emit-lit 6 sha-out)
    (dotimes (i 5)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xC0 (* i 4))))
    (emit-ldr 2 11 #x68) (emit-add-imm 2 2 1) (emit-str 2 11 #x68) ; kern-log[0x68] = pxi_count (1)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xB20))
      (error "SVC #0x32 handler overflow"))

    ;; 5j) Shared ERR_INVALID_HANDLE return at +0xB20:
    (setq *emit-pc* (+ hivecs-pa #xB20))
    (emit-lit 8 port-obj)
    (emit-ldr 2 8 #x40) (emit-add-imm 2 2 1) (emit-str 2 8 #x40) ; inv_hdl_count++
    (emit-lit 0 err-inv-handle)
    (emit-str 0 11 #x3C)                    ; kern-log[0x3C] = ERR_INVALID_HANDLE
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xBC0))
      (error "Shared ERR_INVALID_HANDLE overflow"))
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

    ;; 7) Assemble Quad-ARM11 Userland (Core 0 Main + Cores 1..3 Workers) at #x1FF82000 (lit #x1FF82C00)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #xC00))

    ;; 7a) Core 0 Userland Main (Mode #x10):
    (emit-mov 8 0)                          ; r8 = Core 0 on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO (#x1FF81000)
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (0)
    (emit-lit 11 user-log)                  ; r11 = user-log[0]
    (emit-str 5 11 #x00)                    ; user-log[0][0x00] = 0
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[0][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[0][0x08] = tls-base
    (emit-chk-reg 4 tls-base)

    ;; Step 1: SVC #0x47 CreatePort("ecb:", 3) -> (#x00020001, #x00020002) + duplicate ERR_ALREADY_EXISTS
    (emit-lit 1 port-name) (emit-mov 2 3)
    (emit-swi #x47)
    (emit-mov-reg 3 0) (emit-mov-reg 6 1) (emit-mov-reg 7 2)
    (emit-str 6 11 #x0C)                    ; user-log[0][0x0C] = srv-port-hdl (#x00020001)
    (emit-str 7 11 #x10)                    ; user-log[0][0x10] = cli-port-hdl (#x00020002)
    (emit-chk-reg 3 0)
    (emit-chk-reg 6 srv-port-hdl)
    (emit-chk-reg 7 cli-port-hdl)
    ;; Duplicate CreatePort("ecb:", 3) -> ERR_ALREADY_EXISTS (#xD8E007F6)
    (emit-lit 1 port-name) (emit-mov 2 3)
    (emit-swi #x47)
    (emit-mov-reg 2 0) (emit-str 2 11 #x14) ; user-log[0][0x14] = ERR_ALREADY_EXISTS
    (emit-chk-reg 2 err-already)
    ;; Bad name ConnectToPort("bad:") -> ERR_NOT_FOUND (#xD88007FA)
    (emit-lit 1 bad-port-name)
    (emit-swi #x2D)
    (emit-mov-reg 2 0) (emit-str 2 11 #x18) ; user-log[0][0x18] = ERR_NOT_FOUND
    (emit-chk-reg 2 err-not-found)

    ;; Step 2: Wait for Cores 1..3 to connect (port.conn_mask == #x0E), then verify 4th ConnectToPort -> ERR_MAX_SESSIONS
    (emit-lit 7 port-obj)
    (let ((w-conn *emit-pc*))
      (declare (type u32 w-conn))
      (emit-ldr 2 7 #x24)
      (emit-cmp-imm 2 #x0E)
      (emit-bne w-conn))
    (emit-lit 1 port-name)
    (emit-swi #x2D)
    (emit-mov-reg 2 0) (emit-str 2 11 #x1C) ; user-log[0][0x1C] = ERR_MAX_SESSIONS (#xD86007F4)
    (emit-chk-reg 2 err-max-sess)

    ;; Step 3: Accept all 3 client sessions via SVC #0x4A AcceptSession(#x00020001) + empty 4th -> ERR_NOT_FOUND
    (emit-lit 1 srv-port-hdl) (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1) (emit-str 6 11 #x20)
    (emit-chk-reg 2 0) (emit-chk-reg 6 (+ srv-sess-base 1))
    (emit-lit 1 srv-port-hdl) (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1) (emit-str 6 11 #x24)
    (emit-chk-reg 2 0) (emit-chk-reg 6 (+ srv-sess-base 2))
    (emit-lit 1 srv-port-hdl) (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1) (emit-str 6 11 #x28)
    (emit-chk-reg 2 0) (emit-chk-reg 6 (+ srv-sess-base 3))
    (emit-lit 1 srv-port-hdl) (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-str 2 11 #x2C) ; user-log[0][0x2C] = empty AcceptSession ERR_NOT_FOUND
    (emit-chk-reg 2 err-not-found)

    ;; Step 4: SVC #0x48 CreateSessionToPort(#x00020002) + SVC #0x49 CreateSession + SVC #0x3C Break(#x4)
    (emit-lit 1 cli-port-hdl) (emit-swi #x48)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1) (emit-str 6 11 #x30)
    (emit-chk-reg 2 0) (emit-chk-reg 6 direct-sess-hdl)
    (emit-swi #x49)
    (emit-mov-reg 3 0) (emit-mov-reg 6 1) (emit-mov-reg 7 2)
    (emit-str 6 11 #x34)                    ; user-log[0][0x34] = anon-srv-hdl (#x00050001)
    (emit-str 7 11 #x38)                    ; user-log[0][0x38] = anon-cli-hdl (#x00050002)
    (emit-chk-reg 3 0)
    (emit-chk-reg 6 anon-srv-hdl)
    (emit-chk-reg 7 anon-cli-hdl)
    (emit-mov 0 break-notify)               ; reason = #x4 (notification-only, does NOT halt)
    (emit-swi #x3C)
    (setq break-ret-pc *emit-pc*)
    (emit-mov-reg 2 0) (emit-str 2 11 #x3C) ; user-log[0][0x3C] = Break rc (0)
    (emit-chk-reg 2 0)

    ;; Step 5: Invalid-handle (#xDEADBEEF) negative checks on #x4A, #x48, #x23, #x32
    (emit-lit 6 #xDEADBEEF)
    (emit-mov-reg 1 6) (emit-swi #x4A) (emit-mov-reg 2 0) (emit-str 2 11 #x40) (emit-chk-reg 2 err-inv-handle)
    (emit-mov-reg 1 6) (emit-swi #x48) (emit-mov-reg 2 0) (emit-str 2 11 #x44) (emit-chk-reg 2 err-inv-handle)
    (emit-mov-reg 0 6) (emit-swi #x23) (emit-mov-reg 2 0) (emit-str 2 11 #x48) (emit-chk-reg 2 err-inv-handle)
    (emit-mov-reg 0 6) (emit-swi #x32) (emit-mov-reg 2 0) (emit-str 2 11 #x4C) (emit-chk-reg 2 err-inv-handle)

    ;; Step 6: Wait for Cores 1..3 to close their client sessions & mark done (done_mask == #x0E)
    (emit-lit 7 work-st)
    (let ((w-done *emit-pc*))
      (declare (type u32 w-done))
      (emit-ldr 2 7 #x04)
      (emit-cmp-imm 2 #x0E)
      (emit-bne w-done))

    ;; Step 7: Close all 8 Core 0 handles via SVC #0x23 CloseHandle
    (emit-lit 0 (+ srv-sess-base 1)) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 (+ srv-sess-base 2)) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 (+ srv-sess-base 3)) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 direct-sess-hdl)     (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 anon-srv-hdl)        (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 anon-cli-hdl)        (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 cli-port-hdl)        (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 srv-port-hdl)        (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; Step 8: PXI SendSyncRequest to ARM9 Process9 (NDMA0 + AES-128-ECB enc/dec + SHA-1)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)       ; PXI reply result == 0
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x50) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x88) (emit-str 2 11 #x54) (emit-chk-reg 2 exp-h0)
    ;; Verify NDMA0-staged PT[0..3], AES-128-ECB CT[0..3], decrypted PT[0..3], and SHA-1 H0..H4 in Core 0 TLS
    (emit-ldr 2 4 #x90) (emit-chk-reg 2 pt0)
    (emit-ldr 2 4 #x94) (emit-chk-reg 2 pt1)
    (emit-ldr 2 4 #x98) (emit-chk-reg 2 pt2)
    (emit-ldr 2 4 #x9C) (emit-chk-reg 2 pt3)
    (emit-ldr 2 4 #xA0) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #xA4) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 4 #xA8) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 4 #xAC) (emit-chk-reg 2 exp-ct3)
    (emit-ldr 2 4 #xB0) (emit-chk-reg 2 pt0)
    (emit-ldr 2 4 #xB4) (emit-chk-reg 2 pt1)
    (emit-ldr 2 4 #xB8) (emit-chk-reg 2 pt2)
    (emit-ldr 2 4 #xBC) (emit-chk-reg 2 pt3)
    (emit-ldr 2 4 #xC0) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #xC4) (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 4 #xC8) (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 4 #xCC) (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 4 #xD0) (emit-chk-reg 2 exp-h4)

    ;; Final User mode check + park
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x58)                    ; user-log[0][0x58] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x5C)                    ; user-log[0][0x5C] = Core 0 on-CPU diff (0)
    (setq c0-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* a11-worker)
      (error "ARM11 Core 0 userland overflow"))

    ;; 7b) Cores 1..3 Worker Userland (Mode #x10) at a11-worker (#x1FF82800):
    (setq *emit-pc* a11-worker)
    (emit-mov 8 0)                          ; r8 = worker on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = per-core TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (1..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core_id * #x80
    (emit-str 5 11 #x00)                    ; user-log[c][0x00] = c
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[c][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[c][0x08] = per-core TPIDRURO

    ;; Wait for Core 0 to create port "ecb:" (port.valid == 1)
    (emit-lit 7 port-obj)
    (let ((w-port *emit-pc*))
      (declare (type u32 w-port))
      (emit-ldr 2 7 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne w-port))

    ;; Connect to "ecb:" via SVC #0x2D ConnectToPort -> r6 = #x00010000 + core_id
    (emit-lit 1 port-name)
    (emit-swi #x2D)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x0C)                    ; user-log[c][0x0C] = client handle (#x00010001..#x00010003)
    (emit-chk-reg 2 0)
    (emit-lit 9 cli-sess-base) (emit-add-reg 9 9 5)
    (emit-chk-reg-reg 6 9)

    ;; Wait for Core 0 to accept all 3 sessions (port.accept_count == 3), then close client handle
    (let ((w-acc *emit-pc*))
      (declare (type u32 w-acc))
      (emit-ldr 2 7 #x20)
      (emit-cmp-imm 2 3)
      (emit-bne w-acc))
    (emit-mov-reg 0 6)
    (emit-swi #x23)
    (emit-mov-reg 2 0) (emit-str 2 11 #x10) ; user-log[c][0x10] = CloseHandle rc (0)
    (emit-chk-reg 2 0)

    ;; Atomically mark completion in work-st under LDREX/STREX spinlock
    (emit-lit 7 work-st)
    (let ((wk-acq *emit-pc*))
      (declare (type u32 wk-acq))
      (emit-ldrex 2 7)
      (emit-cmp-imm 2 0)
      (emit-bne wk-acq)
      (emit-mov 3 1)
      (emit-strex 9 3 7)
      (emit-cmp-imm 9 0)
      (emit-bne wk-acq))
    (emit-dmb-reg 2)
    (emit-mov 2 1) (emit-lsl-reg 2 2 5)
    (emit-ldr 3 7 #x04) (emit-orr 3 3 2) (emit-str 3 7 #x04) ; done_mask |= (1 << core)
    (emit-ldr 2 7 #x08) (emit-add-imm 2 2 1) (emit-str 2 7 #x08) ; done_count++
    (emit-dmb-reg 2)
    (emit-mov 2 0) (emit-str 2 7 #x00)      ; release spinlock
    (emit-dmb-reg 2)

    ;; Final User mode check + park
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x14)                    ; user-log[c][0x14] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x18)                    ; user-log[c][0x18] = worker on-CPU diff (0)
    (setq wk-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #xC00))
      (error "ARM11 worker userland overflow"))
    (when (> *emit-lit* (+ a11-user #xFF8))
      (error "ARM11 userland literal pool overflow"))

    ;; 8) Assemble ARM946E-S Process9 Live Hardware NDMA0 + AES-128-ECB Round-Trip + SHA-1 at #x08000000
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x800))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 controller
    (emit-lit 11 p9-log)                    ; r11 = p9-log
    ;; Woken from initial WFI on IRQ9 #12 (PXI_SYNC11)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xD4
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xD4
    (emit-chk-reg 2 #xD4)
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x08)  (emit-chk-reg 2 #x00030134)
    (emit-ldr 7 4 #x0C)  (emit-str 7 11 #x0C)  (emit-chk-reg 7 fcram-src)   ; r7  = fcram-src
    (emit-ldr 6 4 #x0C)  (emit-str 6 11 #x10)  (emit-chk-reg 6 fcram-stage) ; r6  = fcram-stage
    (emit-ldr 9 4 #x0C)  (emit-str 9 11 #x14)  (emit-chk-reg 9 fcram-ct)    ; r9  = fcram-ct
    (emit-ldr 12 4 #x0C) (emit-str 12 11 #x18) (emit-chk-reg 12 sha-out)    ; r12 = sha-out

    ;; 8a) Live Hardware NDMA0 (#x10002000, IRQ9 #0): 4-word (16B) immediate transfer fcram-src -> fcram-stage
    (emit-lit 5 #x10002000)                 ; r5 = NDMA base
    (emit-mov 1 1)
    (emit-str 1 5 #x00)                     ; NDMA_GCNT = 1 (global enable)
    (emit-str 7 5 #x04)                     ; NDMA0_SAD = fcram-src (#x20015000)
    (emit-str 6 5 #x08)                     ; NDMA0_DAD = fcram-stage (#x20016000)
    (emit-mov 2 4)
    (emit-str 2 5 #x0C)                     ; NDMA0_TCNT = 4 words (16B)
    (emit-str 2 5 #x10)                     ; NDMA0_WCNT = 4 words (16B)
    (emit-lit 1 #xD0000000)                 ; ENABLE | IRQ_EN | IMMEDIATE
    (emit-str 1 5 #x1C)                     ; NDMA0_CNT -> copies 16B + raises IRQ9 #0
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00000001 (bit 0)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #0
    (emit-str 3 11 #x1C)                    ; p9-log[0x1C] = #x00000001 (NDMA0 IRQ9 #0)
    (emit-chk-reg 3 #x00000001)
    (emit-ldr 3 5 #x1C)                     ; NDMA0_CNT -> #x50000000 (bit 31 cleared)
    (emit-str 3 11 #x20)                    ; p9-log[0x20] = #x50000000
    (emit-chk-reg 3 #x50000000)

    ;; 8b) Hardware AES-128-ECB ENCRYPT (#x10009000, mode 7, IRQ9 #15): fcram-stage -> fcram-ct
    (emit-lit 5 #x10009000)                 ; r5 = AES engine base
    (emit-lit 0 #x00009111)                 ; KEYSEL=#x11 | KEYCNT=(#x80 | #x11)
    (emit-str 0 5 #x10)
    (emit-lit 0 aes-k0) (emit-str 0 5 #x100)
    (emit-lit 0 aes-k1) (emit-str 0 5 #x100)
    (emit-lit 0 aes-k2) (emit-str 0 5 #x100)
    (emit-lit 0 aes-k3) (emit-str 0 5 #x100)
    (emit-lit 0 #x00010000)                 ; AES_BLKCNT = 1 block
    (emit-str 0 5 #x04)
    (emit-lit 0 #xF8C00C00)                 ; START | IRQ_EN | MODE=7 (ECB-ENC) | IN_BE | OUT_BE | FLUSH
    (emit-str 0 5 #x00)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 #x08))                  ; feed NDMA0-staged PT[0..3] -> AES_WRFIFO
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-str 3 11 #x24)                    ; p9-log[0x24] = #x00008000 (AES ECB-ENC IRQ9 #15)
    (emit-chk-reg 3 #x00008000)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x00) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x04) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x08) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x0C) (emit-chk-reg 2 exp-ct3)

    ;; 8c) Hardware AES-128-ECB DECRYPT ROUND-TRIP (#x10009000, mode 6, IRQ9 #15): fcram-ct -> fcram-stage+0x10
    (emit-lit 0 #x00010000)                 ; AES_BLKCNT = 1 block
    (emit-str 0 5 #x04)
    (emit-lit 0 #xF0C00C00)                 ; START | IRQ_EN | MODE=6 (ECB-DEC) | IN_BE | OUT_BE | FLUSH
    (emit-str 0 5 #x00)
    (dotimes (i 4)
      (emit-ldr 2 9 (* i 4))
      (emit-str 2 5 #x08))                  ; feed CT[0..3] -> AES_WRFIFO
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-str 3 11 #x28)                    ; p9-log[0x28] = #x00008000 (AES ECB-DEC IRQ9 #15)
    (emit-chk-reg 3 #x00008000)
    (emit-ldr 2 5 #x0C) (emit-str 2 6 #x10) (emit-chk-reg 2 pt0)
    (emit-ldr 2 5 #x0C) (emit-str 2 6 #x14) (emit-chk-reg 2 pt1)
    (emit-ldr 2 5 #x0C) (emit-str 2 6 #x18) (emit-chk-reg 2 pt2)
    (emit-ldr 2 5 #x0C) (emit-str 2 6 #x1C) (emit-chk-reg 2 pt3)

    ;; 8d) Hardware SHA-1 (#x1000A000, mode 2, OUT_BE, IRQ9 #21) over CT[0..3] (16 BE bytes)
    (emit-lit 5 #x1000A000)                 ; r5 = ARM9 SHA base
    (emit-mov 0 #x2D)                       ; INIT | IRQ_EN | OUT_BE | MODE=2 (SHA-1)
    (emit-str 0 5 #x00)
    (dotimes (i 4)
      (emit-ldr 2 9 (* i 4))
      (emit-lsr-imm 1 2 24) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 16) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 8)  (emit-strb 1 5 #x80)
      (emit-strb 2 5 #x80))
    (emit-mov 0 #x2E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=2 -> IRQ9 #21
    (emit-str 0 5 #x00)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000 (bit 21)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-str 3 11 #x2C)                    ; p9-log[0x2C] = #x00200000 (SHA-1 IRQ9 #21)
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 5 #x04)                     ; SHA_BLKCNT -> 1
    (emit-str 2 11 #x30)                    ; p9-log[0x30] = 1
    (emit-chk-reg 2 1)
    ;; Store SHA-1 H0..H4 to FCRAM sha-out and p9-log[0x34..0x44]
    (dotimes (i 5)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (emit-str 2 12 (* i 4))
      (emit-str 2 11 (+ #x34 (* i 4))))
    (emit-ldr 2 5 #x40)
    (emit-chk-reg 2 exp-h0)
    (emit-str 8 11 #x48)                    ; p9-log[0x48] = Process9 on-CPU diff (0)

    ;; Reply (result=r8, ct0, sha1_h0) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x9E)
    (emit-ldr 6 9 #x00)                     ; r6 = ct0
    (emit-ldr 7 12 #x00)                    ; r7 = sha1_h0
    (emit-str 8 4 #x08)
    (emit-str 6 4 #x08)
    (emit-str 7 4 #x08)
    (emit-lit 1 #xA0009E00)                 ; IRQ_EN | GIC SPI #x50 | sync #x9E
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x800))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #xE00))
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
    (dotimes (i 12000) (lle-step))

    ;; 11) Verify all 5 CPUs executed live code and parked cleanly (4x ARM11 User #x10, ARM9 SVC #x13)
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) c0-park)
    (check-eq 4  (arm-pc *arm11-1*) wk-park)
    (check-eq 5  (arm-pc *arm11-2*) wk-park)
    (check-eq 6  (arm-pc *arm11-3*) wk-park)
    (check-eq 7  (arm-pc *arm9*)    a9-park)
    (check-eq 8  (logand (arm-cpsr *arm11-0*) #x1F) #x10)
    (check-eq 9  (logand (arm-cpsr *arm11-1*) #x1F) #x10)
    (check-eq 10 (logand (arm-cpsr *arm11-2*) #x1F) #x10)
    (check-eq 11 (logand (arm-cpsr *arm11-3*) #x1F) #x10)
    (check-eq 12 (logand (arm-cpsr *arm9*)    #x1F) #x13)
    (check-eq 13 (arm-halted *arm11-0*) 0)
    (check-eq 14 (arm-halted *arm11-1*) 0)
    (check-eq 15 (arm-halted *arm11-2*) 0)
    (check-eq 16 (arm-halted *arm11-3*) 0)
    (check-eq 17 (arm-halted *arm9*)    0)

    ;; 12) Verify Kernel SVC Telemetry Log & PXI Confirmation (#18..#39)
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000047)     ; SVC #0x47 CreatePort
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) srv-port-hdl)   ; server port handle
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) cli-port-hdl)   ; client port handle
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) #x0000002D)     ; SVC #0x2D ConnectToPort
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) #x0000004A)     ; SVC #0x4A AcceptSession
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) (+ srv-sess-base 3)) ; 3rd accepted session
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) #x00000048)     ; SVC #0x48 CreateSessionToPort
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) direct-sess-hdl)
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) #x00000049)     ; SVC #0x49 CreateSession
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x24)) err-already)    ; ERR_ALREADY_EXISTS
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x28)) err-not-found)  ; ERR_NOT_FOUND
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x2C)) err-max-sess)   ; ERR_MAX_SESSIONS
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x30)) #x0000003C)     ; SVC #0x3C Break
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x34)) break-notify)   ; Break reason #x4
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x38)) #x00000023)     ; SVC #0x23 CloseHandle
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x3C)) err-inv-handle) ; ERR_INVALID_HANDLE
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x44)) (+ cli-sess-base 1)) ; Core 1 client handle
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x48)) (+ cli-sess-base 2)) ; Core 2 client handle
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x4C)) (+ cli-sess-base 3)) ; Core 3 client handle
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)     ; PXI_SYNC9 GIC SPI #x50
    (check-eq 38 (lle-phys-read32 0 (+ kern-log #x64)) #x0000009E)     ; PXI_SYNC11 byte #x9E
    (check-eq 39 (lle-phys-read32 0 (+ kern-log #x68)) 1)              ; pxi_count == 1

    ;; 13) Verify Quad-ARM11 Port/Session/Break Kernel State & Worker Completion (#40..#67)
    (check-eq 40 (lle-phys-read32 0 (+ port-obj #x00)) 0)              ; port.lock == 0
    (check-eq 41 (lle-phys-read32 0 (+ port-obj #x04)) 0)              ; port.valid == 0 (closed)
    (check-eq 42 (lle-phys-read32 0 (+ port-obj #x08)) srv-port-hdl)
    (check-eq 43 (lle-phys-read32 0 (+ port-obj #x0C)) cli-port-hdl)
    (check-eq 44 (lle-phys-read32 0 (+ port-obj #x10)) port-name)
    (check-eq 45 (lle-phys-read32 0 (+ port-obj #x14)) 3)              ; max_sessions == 3
    (check-eq 46 (lle-phys-read32 0 (+ port-obj #x18)) 3)              ; conn_count == 3
    (check-eq 47 (lle-phys-read32 0 (+ port-obj #x1C)) 0)              ; pending_count == 0
    (check-eq 48 (lle-phys-read32 0 (+ port-obj #x20)) 3)              ; accept_count == 3
    (check-eq 49 (lle-phys-read32 0 (+ port-obj #x24)) #x0E)           ; conn_mask == bits 1..3
    (check-eq 50 (lle-phys-read32 0 (+ port-obj #x28)) 1)              ; dup_reject_count == 1
    (check-eq 51 (lle-phys-read32 0 (+ port-obj #x2C)) 1)              ; max_reject_count == 1
    (check-eq 52 (lle-phys-read32 0 (+ port-obj #x30)) 1)              ; empty_accept_count == 1
    (check-eq 53 (lle-phys-read32 0 (+ port-obj #x34)) 1)              ; direct_sess_count == 1
    (check-eq 54 (lle-phys-read32 0 (+ port-obj #x38)) 1)              ; anon_pair_count == 1
    (check-eq 55 (lle-phys-read32 0 (+ port-obj #x3C)) 11)             ; close_count == 11 (3 workers + 8 core 0)
    (check-eq 56 (lle-phys-read32 0 (+ port-obj #x40)) 4)              ; inv_hdl_count == 4
    (check-eq 57 (lle-phys-read32 0 (+ port-obj #x44)) 1)              ; not_found_count == 1
    (check-eq 58 (lle-phys-read32 0 (+ port-obj #x48)) (+ srv-sess-base 1))
    (check-eq 59 (lle-phys-read32 0 (+ port-obj #x4C)) (+ srv-sess-base 2))
    (check-eq 60 (lle-phys-read32 0 (+ port-obj #x50)) (+ srv-sess-base 3))
    (check-eq 61 (lle-phys-read32 0 (+ port-obj #x60)) 1)              ; break_count == 1
    (check-eq 62 (lle-phys-read32 0 (+ port-obj #x64)) break-notify)   ; break_reason == #x4
    (check-eq 63 (lle-phys-read32 0 (+ port-obj #x68)) 0)              ; break_core == 0
    (check-eq 64 (lle-phys-read32 0 (+ port-obj #x6C)) break-ret-pc)   ; break_lr == exact return PC
    (check-eq 65 (lle-phys-read32 0 (+ port-obj #x70)) 1)              ; break_notify_flag == 1
    (check-eq 66 (lle-phys-read32 0 (+ work-st #x00)) 0)               ; work-st.spin == 0
    (check-eq 67 (lle-phys-read32 0 (+ work-st #x04)) #x0E)            ; done_mask == bits 1..3
    (check-eq 68 (lle-phys-read32 0 (+ work-st #x08)) 3)               ; done_count == 3

    ;; 14) Verify Core 0 Userland Telemetry (#69..#92)
    (check-eq 69 (lle-phys-read32 0 (+ user-log #x00)) 0)
    (check-eq 70 (lle-phys-read32 0 (+ user-log #x04)) #x10)
    (check-eq 71 (lle-phys-read32 0 (+ user-log #x08)) tls-base)
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x0C)) srv-port-hdl)
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x10)) cli-port-hdl)
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x14)) err-already)
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x18)) err-not-found)
    (check-eq 76 (lle-phys-read32 0 (+ user-log #x1C)) err-max-sess)
    (check-eq 77 (lle-phys-read32 0 (+ user-log #x20)) (+ srv-sess-base 1))
    (check-eq 78 (lle-phys-read32 0 (+ user-log #x24)) (+ srv-sess-base 2))
    (check-eq 79 (lle-phys-read32 0 (+ user-log #x28)) (+ srv-sess-base 3))
    (check-eq 80 (lle-phys-read32 0 (+ user-log #x2C)) err-not-found)
    (check-eq 81 (lle-phys-read32 0 (+ user-log #x30)) direct-sess-hdl)
    (check-eq 82 (lle-phys-read32 0 (+ user-log #x34)) anon-srv-hdl)
    (check-eq 83 (lle-phys-read32 0 (+ user-log #x38)) anon-cli-hdl)
    (check-eq 84 (lle-phys-read32 0 (+ user-log #x3C)) 0)              ; Break rc == 0
    (check-eq 85 (lle-phys-read32 0 (+ user-log #x40)) err-inv-handle) ; #x4A invalid handle
    (check-eq 86 (lle-phys-read32 0 (+ user-log #x44)) err-inv-handle) ; #x48 invalid handle
    (check-eq 87 (lle-phys-read32 0 (+ user-log #x48)) err-inv-handle) ; #x23 invalid handle
    (check-eq 88 (lle-phys-read32 0 (+ user-log #x4C)) err-inv-handle) ; #x32 invalid handle
    (check-eq 89 (lle-phys-read32 0 (+ user-log #x50)) exp-ct0)
    (check-eq 90 (lle-phys-read32 0 (+ user-log #x54)) exp-h0)
    (check-eq 91 (lle-phys-read32 0 (+ user-log #x58)) #x10)
    (check-eq 92 (lle-phys-read32 0 (+ user-log #x5C)) 0)              ; Core 0 on-CPU diff == 0

    ;; 15) Verify Cores 1..3 Worker Userland Telemetry (7 checks x 3 = 21 checks: #93..#113)
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (ehdl (+ cli-sess-base c))
             (base (+ 93 (* i 7))))
        (declare (type u32 c ul etls ehdl base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1) (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2) (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3) (lle-phys-read32 0 (+ ul #x0C)) ehdl)
        (check-eq (+ base 4) (lle-phys-read32 0 (+ ul #x10)) 0)
        (check-eq (+ base 5) (lle-phys-read32 0 (+ ul #x14)) #x10)
        (check-eq (+ base 6) (lle-phys-read32 0 (+ ul #x18)) 0)))

    ;; 16) Verify ARM9 Process9 Telemetry, NDMA0-Staged PT[0..3], AES-128-ECB CT[0..3],
    ;;     Decrypted PT[0..3] == PT[0..3], and SHA-1 H0..H4 (#114..#144)
    (check-eq 114 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)      ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 115 (lle-phys-read32 1 (+ p9-log #x04)) #x000000D4)      ; PXI_SYNC9 byte #xD4
    (check-eq 116 (lle-phys-read32 1 (+ p9-log #x08)) #x00030134)      ; cmd
    (check-eq 117 (lle-phys-read32 1 (+ p9-log #x0C)) fcram-src)       ; fcram-src
    (check-eq 118 (lle-phys-read32 1 (+ p9-log #x10)) fcram-stage)     ; fcram-stage
    (check-eq 119 (lle-phys-read32 1 (+ p9-log #x14)) fcram-ct)        ; fcram-ct
    (check-eq 120 (lle-phys-read32 1 (+ p9-log #x18)) sha-out)         ; sha-out
    (check-eq 121 (lle-phys-read32 1 (+ p9-log #x1C)) #x00000001)      ; NDMA0 IRQ9 #0
    (check-eq 122 (lle-phys-read32 1 (+ p9-log #x20)) #x50000000)      ; NDMA0_CNT bit 31 cleared
    (check-eq 123 (lle-phys-read32 1 (+ p9-log #x24)) #x00008000)      ; AES-128-ECB enc IRQ9 #15
    (check-eq 124 (lle-phys-read32 1 (+ p9-log #x28)) #x00008000)      ; AES-128-ECB dec IRQ9 #15
    (check-eq 125 (lle-phys-read32 1 (+ p9-log #x2C)) #x00200000)      ; SHA-1 IRQ9 #21
    (check-eq 126 (lle-phys-read32 1 (+ p9-log #x30)) 1)               ; SHA_BLKCNT == 1
    (check-eq 127 (lle-phys-read32 1 (+ p9-log #x48)) 0)               ; Process9 on-CPU diff == 0
    (check-eq 128 (lle-phys-read32 0 (+ fcram-stage #x00)) pt0)        ; NDMA0 staged PT[0]
    (check-eq 129 (lle-phys-read32 0 (+ fcram-stage #x04)) pt1)        ; NDMA0 staged PT[1]
    (check-eq 130 (lle-phys-read32 0 (+ fcram-stage #x08)) pt2)        ; NDMA0 staged PT[2]
    (check-eq 131 (lle-phys-read32 0 (+ fcram-stage #x0C)) pt3)        ; NDMA0 staged PT[3]
    (check-eq 132 (lle-phys-read32 0 (+ fcram-ct    #x00)) exp-ct0)    ; AES-128-ECB CT[0]
    (check-eq 133 (lle-phys-read32 0 (+ fcram-ct    #x04)) exp-ct1)    ; AES-128-ECB CT[1]
    (check-eq 134 (lle-phys-read32 0 (+ fcram-ct    #x08)) exp-ct2)    ; AES-128-ECB CT[2]
    (check-eq 135 (lle-phys-read32 0 (+ fcram-ct    #x0C)) exp-ct3)    ; AES-128-ECB CT[3]
    (check-eq 136 (lle-phys-read32 0 (+ fcram-stage #x10)) pt0)        ; decrypted PT[0] == PT[0]
    (check-eq 137 (lle-phys-read32 0 (+ fcram-stage #x14)) pt1)        ; decrypted PT[1] == PT[1]
    (check-eq 138 (lle-phys-read32 0 (+ fcram-stage #x18)) pt2)        ; decrypted PT[2] == PT[2]
    (check-eq 139 (lle-phys-read32 0 (+ fcram-stage #x1C)) pt3)        ; decrypted PT[3] == PT[3]
    (check-eq 140 (lle-phys-read32 0 (+ sha-out     #x00)) exp-h0)     ; SHA-1 H0
    (check-eq 141 (lle-phys-read32 0 (+ sha-out     #x04)) exp-h1)     ; SHA-1 H1
    (check-eq 142 (lle-phys-read32 0 (+ sha-out     #x08)) exp-h2)     ; SHA-1 H2
    (check-eq 143 (lle-phys-read32 0 (+ sha-out     #x0C)) exp-h3)     ; SHA-1 H3
    (check-eq 144 (lle-phys-read32 0 (+ sha-out     #x10)) exp-h4)     ; SHA-1 H4

    ;; 17) Verify Clean Final Hardware State across all 5 CPUs (#145..#156)
    (check-eq 145 *lle-fault* 0)
    (check-eq 146 (arm-irq-line *arm11-0*) 0)
    (check-eq 147 (arm-irq-line *arm11-1*) 0)
    (check-eq 148 (arm-irq-line *arm11-2*) 0)
    (check-eq 149 (arm-irq-line *arm11-3*) 0)
    (check-eq 150 (arm-irq-line *arm9*)    0)
    (check-eq 151 (lle-phys-read32 1 #x10001004) 0)                    ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 152 c) (lle-phys-read32 0 #x17E0010C) 1023))        ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 156 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-port-session-ndma-ecb-sha1-batch134)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_port_session_ndma_ecb_sha1_batch134 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_port_session_ndma_ecb_sha1_batch134: PASS")
  nil)

(main)
