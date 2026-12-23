(in-package :sys.ctr.lle)

;;; ============================================================================
;;; Phase 2 3DS (CTR) LLE -- Grand Milestone Batch 130
;;; Unified Live 5-CPU (Quad-ARM11 + ARM946E-S Process9) NATIVE_FIRM OS Storage,
;;; Memory, Introspection & Hardware Crypto Suite:
;;;   Stage 1 (SharedMemoryBlock + OutputDebugString + ResourceLimit +
;;;            DuplicateHandle + ClearEvent):
;;;     - Core 0 creates SharedMemoryBlock #x00070001 (SVC #0x1E), maps RW at
;;;       VA #x00103000 (SVC #0x1F), writes 4 words, logs "CTR130GM" via
;;;       SVC #0x3D OutputDebugString (verified verbatim on host).
;;;     - Core 0 fetches ResourceLimit (SVC #0x38/#0x39/#0x3A), creates Event
;;;       #x000E0001 (SVC #0x17, refcount=1, cur[EVENT]=1), duplicates it
;;;       (SVC #0x27 -> #x000E0002, refcount=2, cur[EVENT]=1), exercises
;;;       SignalEvent -> ClearEvent -> WaitSynchronization1(timeout=0) ->
;;;       ERR_TIMEOUT (#x09401BFE), closes original #x000E0001 (refcount=1),
;;;       and signals duplicate #x000E0002 (GIC SGI #4) to wake Cores 1..3.
;;;   Stage 2 (AcceptSession + AddressArbiter + QueryMemory +
;;;            GetSystemInfo / GetProcessInfo / GetThreadInfo):
;;;     - Core 0 queries GetSystemInfo (#x2B) and GetProcessInfo (#x2C),
;;;       registers "gm3:" (SVC #0x71), creates AddressArbiter (SVC #0x11);
;;;       Cores 1..3 connect (SVC #0x2D); Core 0 accepts all 3 sessions
;;;       (SVC #0x4A, plus 4th empty accept -> ERR_NOT_FOUND #xD88007FA).
;;;     - Cores 1..3 verify SharedMemoryBlock at VA #x00103000, query
;;;       SVC #0x02 QueryMemory(#x00103000) (base=#x00103000, size=#x1000,
;;;       perm=3 RW) + SVC #0x2E GetThreadInfo, block on AddressArbiter
;;;       (SVC #0x21 WAIT_IF_LESS_THAN), wake via Core 0's SVC #0x21 SIGNAL
;;;       (GIC SGI #4), close client sessions, and park cleanly in User #x10.
;;;     - Core 0 unmaps SharedMemoryBlock (SVC #0x20, L2 PTE == 0) and closes
;;;       all handles (SVC #0x23, plus negative ERR_INVALID_HANDLE check).
;;;   Stage 3 (ARM9 Process9 Chained Hardware Pipeline over PXI):
;;;     - Core 0 writes a 64-byte payload ("G130" + 15 deterministic words)
;;;       into FCRAM #x20008000 (via VA #x00104000) and triggers ARM9 Process9
;;;       over PXI11->9 (IRQ9 #12):
;;;       1. TMIO0 CMD25 writes LBA 8 -> CMD18 reads LBA 8 into #x20009000 (IRQ9 #16).
;;;       2. NDMA0 (#x10002004) copies 64B #x20009000 -> #x2000A000 (IRQ9 #0).
;;;       3. AES-128-CBC encrypts first 16B of #x2000A000 (mode 5, IRQ9 #15) ->
;;;          ct0..ct3 (#x2000A100), then decrypts ct0..ct3 (mode 4, same IV) ->
;;;          dec0..dec3 == pt0..pt3 (#x2000A200).
;;;       4. SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21) hashes 64B at
;;;          #x2000A000 -> H0..H7 (#x2000A400), replies (0, ct0, H0) over
;;;          PXI9->11 (GIC SPI #x50).
;;;     - Core 0 verifies exact Python-verified ct0..ct3, dec0..dec3 == pt0..pt3,
;;;       and H0..H7 in User #x10, and parks cleanly.
;;; ============================================================================

(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)
(defparameter *emit-arm9* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (format t "FAIL #~D: got ~X exp ~X~%" id got exp)
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-core-id (id core)
  (declare (type u32 id core))
  (let* ((word (ash id -5))
         (bit  (ash 1 (logand id #x1F)))
         (treg (logand id #xFFFFFFFC))
         (tsh  (* (logand id 3) 8)))
    (declare (type u32 word bit treg tsh))
    (setq *bus-master* (arm11-core-master core))
    (lle-phys-write32 0 #x17E01000 1)
    (lle-phys-write32 0 #x17E00100 1)
    (lle-phys-write32 0 #x17E00104 #xFF)
    (lle-phys-write32 0 (+ #x17E01100 (* word 4)) bit)
    (when (>= id 32)
      (let* ((cur (lle-phys-read32 0 (+ #x17E01800 treg)))
             (nv  (logior cur (ash (ash 1 core) tsh))))
        (declare (type u32 cur nv))
        (lle-phys-write32 0 (+ #x17E01800 treg) nv)))
    (setq *bus-master* 0))
  nil)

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
    (declare (type u64 l64 p64) (type s64 off))
    (when (or (< off 0) (> off #xFFF))
      (error "emit-lit offset out of range"))
    (lle-phys-write32 *emit-arm9* *emit-lit* val)
    (setq *emit-lit* (+ *emit-lit* 4))
    (emit-w (logior #xE59F0000 (ash rd 12) (logand off #xFFF))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF)))
  nil)

(defun emit-mov-reg (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE1A00000 (ash rd 12) rm))
  nil)

(defun emit-lsl-reg (rd rm rs)
  (declare (type u32 rd rm rs))
  (emit-w (logior #xE1A00010 (ash rd 12) (ash rs 8) rm))
  nil)

(defun emit-lsr-imm (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00020 (ash rd 12) (ash (logand sh #x1F) 7) rm))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))
  nil)

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-add-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE0800000 (ash rn 16) (ash rd 12) (ash (logand sh #x1F) 7) rm))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0000000 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-bic (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1C00000 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash rn 16) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (emit-w (logior #xE1500000 (ash rn 16) rm))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
  nil)

(defun emit-ldr-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
  nil)

(defun emit-ldr-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7900100 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
  nil)

(defun emit-str-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
  nil)

(defun emit-str-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7800100 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
  nil)

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
  nil)

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (let* ((hi (ash (logand off #xF0) 4))
         (lo (logand off #x0F)))
    (declare (type u32 hi lo))
    (emit-w (logior #xE1C000B0 (ash rn 16) (ash rd 12) hi lo)))
  nil)

(defun emit-ldrex (rt rn)
  (declare (type u32 rt rn))
  (emit-w (logior #xE1900F9F (ash rn 16) (ash rt 12)))
  nil)

(defun emit-strex (rd rt rn)
  (declare (type u32 rd rt rn))
  (emit-w (logior #xE1800F90 (ash rn 16) (ash rd 12) rt))
  nil)

(defun emit-branch (cond-hi target)
  (declare (type u32 cond-hi target))
  (let* ((t64 target)
         (p64 (+ *emit-pc* 8))
         (diff (- t64 p64))
         (imm24 (logand (ash diff -2) #x00FFFFFF)))
    (declare (type u64 t64 p64) (type s64 diff) (type u32 imm24))
    (emit-w (logior (ash cond-hi 28) #x0A000000 imm24)))
  nil)

(defun emit-b (target)
  (declare (type u32 target))
  (emit-branch #xE target)
  nil)

(defun emit-beq (target)
  (declare (type u32 target))
  (emit-branch #x0 target)
  nil)

(defun emit-bne (target)
  (declare (type u32 target))
  (emit-branch #x1 target)
  nil)

(defun emit-bge (target)
  (declare (type u32 target))
  (emit-branch #xA target)
  nil)

(defun emit-bx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF10 rm))
  nil)

(defun emit-swi (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #x00FFFFFF)))
  nil)

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash rd 12)))
  nil)

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF)))
  nil)

(defun emit-mcr-p15 (rd crn crm op2)
  (declare (type u32 rd crn crm op2))
  (emit-w (logior #xEE000F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd  #xF) 12)
                  (ash (logand op2 #x7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-mrc-p15 (rd crn crm op2)
  (declare (type u32 rd crn crm op2))
  (emit-w (logior #xEE100F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd  #xF) 12)
                  (ash (logand op2 #x7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-dmb-reg (tmp)
  (declare (type u32 tmp))
  (emit-mov tmp 0)
  (emit-mcr-p15 tmp 7 10 5)
  nil)

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun emit-chk-reg (reg exp-val)
  (declare (type u32 reg exp-val))
  (emit-lit 0 exp-val)
  (emit-eor 1 reg 0)
  (emit-orr 8 8 1)
  nil)

(defun test-live-native-firm-storage-mem-crypto-grand-milestone-batch130 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)       ; 2-page 8 KiB HIVECS L2 table (#xF0, #xF1)
         (l2-usr          #x20005000)       ; User L2 table (#x03 -> shm-pa, #x04 -> fcram-wr)
         ;; FCRAM buffers & SharedMemoryBlock backing page
         (fcram-wr        #x20008000)       ; 512B TMIO0 LBA 8 write buffer (User RW via wr-va)
         (fcram-rd        #x20009000)       ; 512B TMIO0 LBA 8 readback buffer (AP=1)
         (fcram-dma       #x2000A000)       ; 64B NDMA0 destination buffer (AP=1)
         (fcram-ct        #x2000A100)       ; 16B AES-128-CBC ciphertext ct0..ct3 (AP=1)
         (fcram-dec       #x2000A200)       ; 16B AES-128-CBC decrypted dec0..dec3 (AP=1)
         (sha-out         #x2000A400)       ; 32B SHA-256 digest H0..H7 (AP=1)
         (shm-pa          #x20015000)       ; 4 KiB SharedMemoryBlock backing PA
         (shm-va          #x00103000)       ; SharedMemoryBlock VA (L1 #x001, L2 #x03)
         (shm-pte         (logior shm-pa #x33))    ; AP=3 RW + XN=1 Small Page (#x20015033)
         (wr-va           #x00104000)       ; User-mapped VA for fcram-wr (L1 #x001, L2 #x04)
         (wr-pte          (logior fcram-wr #x33))  ; AP=3 RW + XN=1 Small Page (#x20008033)
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Per-core SP_usr = user-sp0 + (core+1)*#x100
         (a11-user        #x1FF82000)       ; Core 0 main (#x1FF82000..#x1FF827FF, lit #x1FF82800)
         (a11-worker      #x1FF82C00)       ; Cores 1..3 worker (#x1FF82C00..#x1FF82EFF, lit #x1FF82F00)
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log (256B)
         (shm-tab         #x1FF83100)       ; SharedMemoryBlock kernel object (64B)
         (evt-obj         #x1FF83140)       ; Ref-counted Event kernel object (64B)
         (rlim-tab        #x1FF83180)       ; ResourceLimit table: max[0..4]@+0x00, cur[0..4]@+0x20
         (sys-tbl         #x1FF831C0)       ; System/Process/Thread introspection table (64B)
         (port-obj        #x1FF83200)       ; Server Port object ("gm3:") (64B)
         (sess-tbl        #x1FF83240)       ; Server session table (3 x 8B + sess_close_count)
         (arb-obj         #x1FF83280)       ; AddressArbiter object + arb_word (+0x20) + lock (+0x24)
         (arb-word        (+ arb-obj #x20)) ; Shared AddressArbiter target word
         (arb-work        #x1FF832C0)       ; Shared worker done_mask/done_count/qmem/close counters
         (dbg-buf         #x1FF83300)       ; Kernel SVC #0x3D OutputDebugString buffer
         (user-str        #x1FF83320)       ; Userland debug string buffer ("CTR130GM")
         (rlim-names      #x1FF83340)       ; Userland LimitableResource ID array [1,2,3,4]
         (rlim-out        #x1FF83360)       ; Userland ResourceLimit query output buffer
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; 2-page 8 KiB PA backing VA #xFFFF0000..#xFFFF1FFF
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 TMIO0 + NDMA0 + AES-CBC + SHA-256 service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Handle / Error / Constant definitions
         (shm-handle      #x00070001)       ; SVC #0x1E CreateMemoryBlock handle
         (evt-hdl0        #x000E0001)       ; SVC #0x17 CreateEvent handle
         (evt-hdl1        #x000E0002)       ; SVC #0x27 DuplicateHandle handle
         (rlim-handle     #x00090001)       ; SVC #0x38 GetResourceLimit handle
         (port-hdl        #x00020001)       ; SVC #0x71 CreatePort handle
         (cli-hdl-base    #x00010000)       ; Client session handle base (#x00010001..#x00010003)
         (srv-hdl-base    #x00080000)       ; Server session handle base (#x00080001..#x00080003)
         (srv-hdl1        #x00080001)
         (srv-hdl2        #x00080002)
         (srv-hdl3        #x00080003)
         (arb-hdl         #x000A0001)       ; SVC #0x11 CreateAddressArbiter handle
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (proc-cur        #xFFFF8001)       ; Current process pseudo-handle
         (thr-cur         #xFFFF8000)       ; Current thread pseudo-handle
         (err-timeout     #x09401BFE)       ; ERR_TIMEOUT
         (err-not-found   #xD88007FA)       ; ERR_NOT_FOUND
         (err-not-impl    #xD8C007F2)       ; ERR_NOT_IMPLEMENTED
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         (rlim-max-commit #x04000000)       ; Max COMMIT = 64 MiB
         (rlim-cur-commit #x00100000)       ; Cur COMMIT = 1 MiB
         (rlim-max-thread 32)
         (rlim-cur-thread 4)
         (rlim-max-event  16)
         (rlim-max-mutex  16)
         (fcram-used      #x00400000)       ; GetSystemInfo(0): 4 MiB
         (fcram-total     #x08000000)       ; GetSystemInfo(1): 128 MiB
         (proc-priv-mem   #x00100000)       ; GetProcessInfo(0): 1 MiB
         ;; Stage 1 SharedMemoryBlock words & OutputDebugString "CTR130GM" & Stage 2 port "gm3:"
         (msg-w0          #x3D513001)
         (msg-w1          #x3D513002)
         (msg-w2          #x3D513003)
         (msg-w3          #x3D513004)
         (dbg-w0          #x31525443)       ; "CTR1" (LE)
         (dbg-w1          #x4D473033)       ; "30GM" (LE)
         (port-name       #x3A336D67)       ; "gm3:" (LE)
         ;; Stage 3 SDMC LBA 8 64-byte payload ("G130" + 15 words), NIST AES-128 key & CBC IV:
         ;;   w0..w15 = #x47313330, #x13001111, #x13002222, ..., #x1300FFFF
         ;;   key     = #x2B7E1516 #x28AED2A6 #xABF71588 #x09CF4F3C
         ;;   iv      = #x00010203 #x04050607 #x08090A0B #x0C0D0E0F
         ;;   Python-verified AES-128-CBC(key, iv, w0..w3):
         ;;     ct    = #x9C61FE37 #x129D2315 #xEEEDF70D #x28C7C07A
         ;;   Python-verified SHA-256(BE 64B w0..w15):
         ;;     H0..7 = #xB4381761 #xFE1E5341 #x88826446 #x1E166CD5
         ;;             #xD25233BC #xB76C5A42 #x53046660 #x9BB6FCB6
         (sd-lba          8)
         (sd-ftr          #xCAFE0130)
         (w0              #x47313330)
         (w1              #x13001111)
         (w2              #x13002222)
         (w3              #x13003333)
         (w4              #x13004444)
         (w5              #x13005555)
         (w6              #x13006666)
         (w7              #x13007777)
         (w8              #x13008888)
         (w9              #x13009999)
         (w10             #x1300AAAA)
         (w11             #x1300BBBB)
         (w12             #x1300CCCC)
         (w13             #x1300DDDD)
         (w14             #x1300EEEE)
         (w15             #x1300FFFF)
         (aes-k0          #x2B7E1516)
         (aes-k1          #x28AED2A6)
         (aes-k2          #xABF71588)
         (aes-k3          #x09CF4F3C)
         (aes-iv0         #x00010203)
         (aes-iv1         #x04050607)
         (aes-iv2         #x08090A0B)
         (aes-iv3         #x0C0D0E0F)
         (exp-ct0         #x9C61FE37)
         (exp-ct1         #x129D2315)
         (exp-ct2         #xEEEDF70D)
         (exp-ct3         #x28C7C07A)
         (exp-h0          #xB4381761)
         (exp-h1          #xFE1E5341)
         (exp-h2          #x88826446)
         (exp-h3          #x1E166CD5)
         (exp-h4          #xD25233BC)
         (exp-h5          #xB76C5A42)
         (exp-h6          #x53046660)
         (exp-h7          #x9BB6FCB6)
         ;; Assembly-time park PCs
         (a11-park0       0)
         (a11-park-w      0)
         (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec l2-usr
                   fcram-wr fcram-rd fcram-dma fcram-ct fcram-dec sha-out
                   shm-pa shm-va shm-pte wr-va wr-pte
                   a11-kern tls-base user-sp0 a11-user a11-worker
                   kern-log shm-tab evt-obj rlim-tab sys-tbl port-obj sess-tbl
                   arb-obj arb-word arb-work dbg-buf user-str rlim-names rlim-out
                   user-log svc-sp0 hivecs-pa p9-entry p9-log
                   shm-handle evt-hdl0 evt-hdl1 rlim-handle port-hdl
                   cli-hdl-base srv-hdl-base srv-hdl1 srv-hdl2 srv-hdl3
                   arb-hdl pxi-handle proc-cur thr-cur
                   err-timeout err-not-found err-not-impl err-inv-handle
                   rlim-max-commit rlim-cur-commit rlim-max-thread rlim-cur-thread
                   rlim-max-event rlim-max-mutex fcram-used fcram-total proc-priv-mem
                   msg-w0 msg-w1 msg-w2 msg-w3 dbg-w0 dbg-w1 port-name
                   sd-lba sd-ftr
                   w0 w1 w2 w3 w4 w5 w6 w7 w8 w9 w10 w11 w12 w13 w14 w15
                   aes-k0 aes-k1 aes-k2 aes-k3 aes-iv0 aes-iv1 aes-iv2 aes-iv3
                   exp-ct0 exp-ct1 exp-ct2 exp-ct3
                   exp-h0 exp-h1 exp-h2 exp-h3 exp-h4 exp-h5 exp-h6 exp-h7
                   a11-park0 a11-park-w a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9)
    ;;    - Cores 1..3: GIC SGI #4 (Event + AddressArbiter wakeups)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 4 1)
    (gic-enable-core-id 4 2)
    (gic-enable-core-id 4 3)

    ;; 2) Configure ARM9 IRQ9 controller (#0=NDMA0, #12=PXI_SYNC11, #15=AES, #16=TMIO0, #21=SHA) & PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000
                      (logior (ash 1 0) (ash 1 12) (ash 1 15) (ash 1 16) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Prepare clean TMIO0 SDMC card (LBA 8 initially zeroed; ARM9 CMD25 writes it live)
    (tmio-sd-clear)
    (tmio-sd-set-inserted 1)

    ;; 4) Zero page tables, FCRAM buffers, SharedMemory backing page, TLS, kernel objects, and logs
    (lle-zero-range ttbr0 #x6000)
    (lle-zero-range fcram-wr #x3000)
    (lle-zero-range shm-pa #x1000)
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 256)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 1 (+ p9-log (* i 4)) 0))

    ;; Seed ResourceLimit table & System/Process introspection table
    (lle-phys-write32 0 (+ rlim-tab #x04) rlim-max-commit) ; max[1=COMMIT] = #x04000000
    (lle-phys-write32 0 (+ rlim-tab #x08) rlim-max-thread) ; max[2=THREAD] = 32
    (lle-phys-write32 0 (+ rlim-tab #x0C) rlim-max-event)  ; max[3=EVENT]  = 16
    (lle-phys-write32 0 (+ rlim-tab #x10) rlim-max-mutex)  ; max[4=MUTEX]  = 16
    (lle-phys-write32 0 (+ rlim-tab #x24) rlim-cur-commit) ; cur[1=COMMIT] = #x00100000
    (lle-phys-write32 0 (+ rlim-tab #x28) rlim-cur-thread) ; cur[2=THREAD] = 4
    (lle-phys-write32 0 (+ rlim-tab #x2C) 0)               ; cur[3=EVENT]  = 0
    (lle-phys-write32 0 (+ rlim-tab #x30) 0)               ; cur[4=MUTEX]  = 0

    (lle-phys-write32 0 (+ sys-tbl #x00) fcram-used)       ; GetSystemInfo(0) = 4 MiB
    (lle-phys-write32 0 (+ sys-tbl #x04) fcram-total)      ; GetSystemInfo(1) = 128 MiB
    (lle-phys-write32 0 (+ sys-tbl #x08) proc-priv-mem)    ; GetProcessInfo(0) = 1 MiB
    (lle-phys-write32 0 (+ sys-tbl #x0C) 4)                ; GetProcessInfo(1) = 4

    ;; 5) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC): AP=1 Kernel-only 1 MiB Sections
    ;;    - #xFFF -> l2-vec: 2-page 8 KiB HIVECS (#xF0 -> hivecs-pa, #xF1 -> hivecs-pa+#x1000)
    ;;    - #x001 -> l2-usr: #x03 starts 0 (mapped dynamically by SVC #0x1F), #x04 -> wr-pte
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #x001 2)) (logior l2-usr 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))
    (lle-phys-write32 0 (+ l2-vec (ash #xF1 2)) (logior (+ hivecs-pa #x1000) #x12))
    (lle-phys-write32 0 (+ l2-usr (ash #x04 2)) wr-pte)

    ;; =========================================================================
    ;; 6) Assemble NATIVE_FIRM ARM11 2-Page (8 KiB) HIVECS at PA #x1FFF4000..#x1FFF5FFF
    ;; =========================================================================
    ;; ---- HIVECS Page 0 (+0x0000..+0x0FFF, literal pool 0 at +0x0D00..+0x0FFF) ----
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #x0D00))
    (setq *emit-pc* (+ hivecs-pa #x08))
    (emit-b (+ hivecs-pa #x0040))           ; SVC vector -> +0x0040

    ;; 6a) Unified SVC Dispatcher at +0x0040:
    (setq *emit-pc* (+ hivecs-pa #x0040))
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4]
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    ;; Page 0 SVCs (Stage 1 + Stage 3 PXI)
    (emit-cmp-imm 4 #x1E) (emit-beq (+ hivecs-pa #x01A0)) ; CreateMemoryBlock
    (emit-cmp-imm 4 #x1F) (emit-beq (+ hivecs-pa #x0220)) ; MapMemoryBlock
    (emit-cmp-imm 4 #x20) (emit-beq (+ hivecs-pa #x02E0)) ; UnmapMemoryBlock
    (emit-cmp-imm 4 #x3D) (emit-beq (+ hivecs-pa #x03A0)) ; OutputDebugString
    (emit-cmp-imm 4 #x38) (emit-beq (+ hivecs-pa #x0420)) ; GetResourceLimit
    (emit-cmp-imm 4 #x39) (emit-beq (+ hivecs-pa #x04A0)) ; GetResourceLimitLimitValues
    (emit-cmp-imm 4 #x3A) (emit-beq (+ hivecs-pa #x0560)) ; GetResourceLimitCurrentValues
    (emit-cmp-imm 4 #x17) (emit-beq (+ hivecs-pa #x0620)) ; CreateEvent
    (emit-cmp-imm 4 #x27) (emit-beq (+ hivecs-pa #x06E0)) ; DuplicateHandle
    (emit-cmp-imm 4 #x18) (emit-beq (+ hivecs-pa #x07A0)) ; SignalEvent
    (emit-cmp-imm 4 #x19) (emit-beq (+ hivecs-pa #x08A0)) ; ClearEvent
    (emit-cmp-imm 4 #x24) (emit-beq (+ hivecs-pa #x0980)) ; WaitSynchronization1
    (emit-cmp-imm 4 #x32) (emit-beq (+ hivecs-pa #x0B40)) ; SendSyncRequest (PXI)
    ;; Page 1 SVCs (Stage 2 + unified CloseHandle)
    (emit-cmp-imm 4 #x71) (emit-beq (+ hivecs-pa #x1000)) ; CreatePort
    (emit-cmp-imm 4 #x2D) (emit-beq (+ hivecs-pa #x1080)) ; ConnectToPort
    (emit-cmp-imm 4 #x4A) (emit-beq (+ hivecs-pa #x1160)) ; AcceptSession
    (emit-cmp-imm 4 #x11) (emit-beq (+ hivecs-pa #x12A0)) ; CreateAddressArbiter
    (emit-cmp-imm 4 #x21) (emit-beq (+ hivecs-pa #x1320)) ; ArbitrateAddress
    (emit-cmp-imm 4 #x02) (emit-beq (+ hivecs-pa #x1560)) ; QueryMemory
    (emit-cmp-imm 4 #x2B) (emit-beq (+ hivecs-pa #x16E0)) ; GetSystemInfo
    (emit-cmp-imm 4 #x2C) (emit-beq (+ hivecs-pa #x17A0)) ; GetProcessInfo
    (emit-cmp-imm 4 #x2E) (emit-beq (+ hivecs-pa #x1880)) ; GetThreadInfo
    (emit-cmp-imm 4 #x23) (emit-beq (+ hivecs-pa #x1960)) ; CloseHandle
    (emit-mov 0 1)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x01A0))
      (error "SVC dispatcher overflow"))

    ;; 6b) SVC #0x1E (CreateMemoryBlock) at +0x01A0:
    (setq *emit-pc* (+ hivecs-pa #x01A0))
    (emit-lit 8 shm-tab)
    (emit-lit 6 shm-handle)
    (emit-lit 7 shm-pa)
    (emit-str 6 8 #x00)                     ; shm.handle = #x00070001
    (emit-str 7 8 #x08)                     ; shm.pa = #x20015000
    (emit-str 2 8 #x0C)                     ; shm.size = #x1000
    (emit-str 3 8 #x18)                     ; shm.perm = 3
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; shm.valid = 1
    (emit-dmb-reg 3)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x1E
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = #x00070001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0220))
      (error "SVC #0x1E overflow"))

    ;; 6c) SVC #0x1F (MapMemoryBlock) at +0x0220:
    (setq *emit-pc* (+ hivecs-pa #x0220))
    (emit-lit 8 shm-tab)
    (emit-lit 6 shm-handle)
    (emit-cmp-reg 0 6) (emit-bne (+ hivecs-pa #x02C0))
    (emit-ldr 3 8 #x04) (emit-cmp-imm 3 1) (emit-bne (+ hivecs-pa #x02C0))
    (emit-lit 6 shm-va) (emit-cmp-reg 1 6) (emit-bne (+ hivecs-pa #x02C0))
    (emit-cmp-imm 2 3) (emit-bne (+ hivecs-pa #x02C0))
    (emit-lit 6 l2-usr)
    (emit-lit 7 shm-pte)
    (emit-str 7 6 (ash #x03 2))             ; l2-usr[#x03] = #x20015033
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-mcr-p15 3 8 7 0)                  ; TLBIALL
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x10)                     ; shm.mapped = 1
    (emit-str 1 8 #x14)                     ; shm.mapped_va = #x00103000
    (emit-str 2 8 #x18)                     ; shm.my_perm = 3
    (emit-ldr 3 8 #x1C) (emit-add-imm 3 3 1) (emit-str 3 8 #x1C) ; shm.map_count++
    (emit-str 4 11 #x08)                    ; kern-log[0x08] = #x1F
    (emit-str 7 11 #x0C)                    ; kern-log[0x0C] = #x20015033
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x02C0))
      (error "SVC #0x1F main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x02C0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x02E0))
      (error "SVC #0x1F overflow"))

    ;; 6d) SVC #0x20 (UnmapMemoryBlock) at +0x02E0:
    (setq *emit-pc* (+ hivecs-pa #x02E0))
    (emit-lit 8 shm-tab)
    (emit-lit 6 shm-handle)
    (emit-cmp-reg 0 6) (emit-bne (+ hivecs-pa #x0380))
    (emit-ldr 3 8 #x10) (emit-cmp-imm 3 1) (emit-bne (+ hivecs-pa #x0380))
    (emit-lit 6 shm-va) (emit-cmp-reg 1 6) (emit-bne (+ hivecs-pa #x0380))
    (emit-lit 6 l2-usr)
    (emit-mov 7 0)
    (emit-str 7 6 (ash #x03 2))             ; l2-usr[#x03] = 0
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-mcr-p15 3 8 7 0)                  ; TLBIALL
    (emit-dmb-reg 3)
    (emit-str 7 8 #x10)                     ; shm.mapped = 0
    (emit-str 7 8 #x14)                     ; shm.mapped_va = 0
    (emit-ldr 3 8 #x20) (emit-add-imm 3 3 1) (emit-str 3 8 #x20) ; shm.unmap_count++
    (emit-str 4 11 #x10)                    ; kern-log[0x10] = #x20
    (emit-str 7 11 #x14)                    ; kern-log[0x14] = 0
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0380))
      (error "SVC #0x20 main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x0380))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x03A0))
      (error "SVC #0x20 overflow"))

    ;; 6e) SVC #0x3D (OutputDebugString) at +0x03A0:
    (setq *emit-pc* (+ hivecs-pa #x03A0))
    (emit-mov-reg 3 0)
    (emit-mov-reg 2 1)
    (emit-lit 6 dbg-buf)
    (let ((dbg-loop *emit-pc*))
      (declare (type u32 dbg-loop))
      (emit-ldrb 7 3 0)
      (emit-strb 7 6 0)
      (emit-add-imm 3 3 1)
      (emit-add-imm 6 6 1)
      (emit-subs-imm 2 2 1)
      (emit-bne dbg-loop))
    (emit-str 4 11 #x18)                    ; kern-log[0x18] = #x3D
    (emit-str 1 11 #x1C)                    ; kern-log[0x1C] = 8
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0420))
      (error "SVC #0x3D overflow"))

    ;; 6f) SVC #0x38 (GetResourceLimit) at +0x0420:
    (setq *emit-pc* (+ hivecs-pa #x0420))
    (emit-lit 6 proc-cur)
    (emit-cmp-reg 1 6) (emit-bne (+ hivecs-pa #x0480))
    (emit-lit 1 rlim-handle)
    (emit-str 4 11 #x20)                    ; kern-log[0x20] = #x38
    (emit-str 1 11 #x24)                    ; kern-log[0x24] = #x00090001
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0480))
      (error "SVC #0x38 main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x0480))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x04A0))
      (error "SVC #0x38 overflow"))

    ;; 6g) SVC #0x39 (GetResourceLimitLimitValues) at +0x04A0:
    (setq *emit-pc* (+ hivecs-pa #x04A0))
    (emit-lit 6 rlim-handle)
    (emit-cmp-reg 1 6) (emit-bne (+ hivecs-pa #x0540))
    (emit-lit 8 rlim-tab)
    (emit-mov-reg 6 0)
    (emit-mov-reg 7 2)
    (let ((lim-loop *emit-pc*))
      (declare (type u32 lim-loop))
      (emit-ldr-post 2 7 4)
      (emit-ldr-idx4 1 8 2)
      (emit-str-post 1 6 4)
      (emit-subs-imm 3 3 1)
      (emit-bne lim-loop))
    (emit-ldr 2 11 #x28) (emit-add-imm 2 2 1) (emit-str 2 11 #x28) ; rlim_limit_calls++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0540))
      (error "SVC #0x39 main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x0540))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0560))
      (error "SVC #0x39 overflow"))

    ;; 6h) SVC #0x3A (GetResourceLimitCurrentValues) at +0x0560:
    (setq *emit-pc* (+ hivecs-pa #x0560))
    (emit-lit 6 rlim-handle)
    (emit-cmp-reg 1 6) (emit-bne (+ hivecs-pa #x0600))
    (emit-lit 8 (+ rlim-tab #x20))
    (emit-mov-reg 6 0)
    (emit-mov-reg 7 2)
    (let ((cur-loop *emit-pc*))
      (declare (type u32 cur-loop))
      (emit-ldr-post 2 7 4)
      (emit-ldr-idx4 1 8 2)
      (emit-str-post 1 6 4)
      (emit-subs-imm 3 3 1)
      (emit-bne cur-loop))
    (emit-ldr 2 11 #x2C) (emit-add-imm 2 2 1) (emit-str 2 11 #x2C) ; rlim_cur_calls++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0600))
      (error "SVC #0x3A main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x0600))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0620))
      (error "SVC #0x3A overflow"))

    ;; 6i) SVC #0x17 (CreateEvent) at +0x0620:
    ;;     evt-obj layout: +0x00 hdl0, +0x04 hdl1, +0x08 valid, +0x0C refcount,
    ;;     +0x10 signaled, +0x14 clear_count, +0x18 timeout_count, +0x1C dup_count,
    ;;     +0x20 sgi4_count, +0x24 phase_ready, +0x28 wait_mask, +0x2C lock
    (setq *emit-pc* (+ hivecs-pa #x0620))
    (emit-lit 8 evt-obj)
    (emit-lit 6 evt-hdl0)
    (emit-str 6 8 #x00)                     ; evt.hdl0 = #x000E0001
    (emit-mov 2 0)
    (emit-str 2 8 #x04)                     ; evt.hdl1 = 0
    (emit-str 2 8 #x10)                     ; evt.signaled = 0
    (emit-mov 3 1)
    (emit-str 3 8 #x0C)                     ; evt.refcount = 1
    (emit-dmb-reg 2)
    (emit-str 3 8 #x08)                     ; evt.valid = 1
    (emit-dmb-reg 2)
    (emit-lit 7 rlim-tab)
    (emit-ldr 2 7 #x2C) (emit-add-imm 2 2 1) (emit-str 2 7 #x2C) ; cur[EVENT]++
    (emit-str 4 11 #x30)                    ; kern-log[0x30] = #x17
    (emit-str 6 11 #x34)                    ; kern-log[0x34] = #x000E0001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x06E0))
      (error "SVC #0x17 overflow"))

    ;; 6j) SVC #0x27 (DuplicateHandle) at +0x06E0:
    (setq *emit-pc* (+ hivecs-pa #x06E0))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x08) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x0780))
    (emit-ldr 2 8 #x00) (emit-cmp-imm 1 0) (emit-beq (+ hivecs-pa #x0780))
    (emit-cmp-reg 1 2) (emit-bne (+ hivecs-pa #x0780))
    (emit-ldr 2 8 #x04) (emit-cmp-imm 2 0) (emit-bne (+ hivecs-pa #x0780))
    (emit-lit 6 evt-hdl1)
    (emit-str 6 8 #x04)                     ; evt.hdl1 = #x000E0002
    (emit-ldr 3 8 #x0C) (emit-add-imm 3 3 1) (emit-str 3 8 #x0C) ; refcount = 2
    (emit-ldr 2 8 #x1C) (emit-add-imm 2 2 1) (emit-str 2 8 #x1C) ; dup_count++
    (emit-dmb-reg 2)
    (emit-str 4 11 #x38)                    ; kern-log[0x38] = #x27
    (emit-str 6 11 #x3C)                    ; kern-log[0x3C] = #x000E0002
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0780))
      (error "SVC #0x27 main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x0780))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x07A0))
      (error "SVC #0x27 overflow"))

    ;; 6k) SVC #0x18 (SignalEvent) at +0x07A0:
    ;;     Validates evt.hdl0 or evt.hdl1. Fires GIC SGI #4 only if wait_mask != 0.
    (setq *emit-pc* (+ hivecs-pa #x07A0))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x08) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x0888))
    (emit-cmp-imm 0 0) (emit-beq (+ hivecs-pa #x0888))
    (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-beq (+ hivecs-pa #x07E4))
    (emit-ldr 2 8 #x04) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x0888))
    (when (> *emit-pc* (+ hivecs-pa #x07E4))
      (error "SVC #0x18 validate overflow"))
    (setq *emit-pc* (+ hivecs-pa #x07E4))
    (emit-add-imm 6 8 #x2C)                 ; r6 = &evt.lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x10)                     ; evt.signaled = 1
    (emit-ldr 7 8 #x28)                     ; r7 = evt.wait_mask
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-cmp-imm 7 0)
    (emit-beq (+ hivecs-pa #x0870))
    (emit-ldr 3 8 #x20) (emit-add-imm 3 3 1) (emit-str 3 8 #x20) ; sgi4_count++
    (emit-lit 6 #x17E01F00)
    (emit-lit 7 #x000E0004)
    (emit-str 7 6 #x00)                     ; GICD_SGIR = SGI #4 -> Cores 1..3
    (emit-str 0 11 #x40)                    ; kern-log[0x40] = signaled handle (#x000E0002)
    (emit-str 7 11 #x44)                    ; kern-log[0x44] = #x000E0004
    (when (> *emit-pc* (+ hivecs-pa #x0870))
      (error "SVC #0x18 main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x0870))
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0888))
      (error "SVC #0x18 ret overflow"))
    (setq *emit-pc* (+ hivecs-pa #x0888))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x08A0))
      (error "SVC #0x18 overflow"))

    ;; 6l) SVC #0x19 (ClearEvent) at +0x08A0:
    (setq *emit-pc* (+ hivecs-pa #x08A0))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x08) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x0960))
    (emit-cmp-imm 0 0) (emit-beq (+ hivecs-pa #x0960))
    (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-beq (+ hivecs-pa #x08E4))
    (emit-ldr 2 8 #x04) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x0960))
    (when (> *emit-pc* (+ hivecs-pa #x08E4))
      (error "SVC #0x19 validate overflow"))
    (setq *emit-pc* (+ hivecs-pa #x08E4))
    (emit-add-imm 6 8 #x2C)                 ; r6 = &evt.lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 8 #x10)                     ; evt.signaled = 0
    (emit-ldr 3 8 #x14) (emit-add-imm 3 3 1) (emit-str 3 8 #x14) ; clear_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-str 4 11 #x48)                    ; kern-log[0x48] = #x19
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0960))
      (error "SVC #0x19 main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x0960))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0980))
      (error "SVC #0x19 overflow"))

    ;; 6m) SVC #0x24 (WaitSynchronization1) at +0x0980:
    ;;     r0 = handle (hdl0 or hdl1), r2 = timeout (0 = non-blocking, != 0 = blocking WFI).
    (setq *emit-pc* (+ hivecs-pa #x0980))
    (emit-lit 8 evt-obj)
    (emit-ldr 3 8 #x08) (emit-cmp-imm 3 1) (emit-bne (+ hivecs-pa #x0B18))
    (emit-cmp-imm 0 0) (emit-beq (+ hivecs-pa #x0B18))
    (emit-ldr 3 8 #x00) (emit-cmp-reg 0 3) (emit-beq (+ hivecs-pa #x09C4))
    (emit-ldr 3 8 #x04) (emit-cmp-reg 0 3) (emit-bne (+ hivecs-pa #x0B18))
    (when (> *emit-pc* (+ hivecs-pa #x09C4))
      (error "SVC #0x24 validate overflow"))
    (setq *emit-pc* (+ hivecs-pa #x09C4))
    (emit-add-imm 6 8 #x2C)                 ; r6 = &evt.lock
    (let ((spin1 *emit-pc*))
      (declare (type u32 spin1))
      (emit-ldrex 1 6) (emit-cmp-imm 1 0) (emit-bne spin1)
      (emit-mov 3 1) (emit-strex 1 3 6) (emit-cmp-imm 1 0) (emit-bne spin1))
    (emit-dmb-reg 3)
    (emit-ldr 1 8 #x10)                     ; evt.signaled
    (emit-cmp-imm 1 1)
    (emit-beq (+ hivecs-pa #x0AC0))
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x0AE8))         ; timeout == 0 & unsignaled -> ERR_TIMEOUT
    ;; Blocking WFI path
    (emit-mov 7 1)
    (emit-lsl-reg 7 7 9)                    ; 1 << core_id
    (emit-ldr 2 8 #x28) (emit-orr 2 2 7) (emit-str 2 8 #x28) ; wait_mask |= 1<<core
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-wfi)                              ; sleep until Core 0 fires GIC SGI #4
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> 4
    (emit-str 3 10 #x10)                    ; GICC_EOIR = 4
    (emit-add-imm 2 11 #x50)
    (emit-str-idx4 3 2 9)                   ; kern-log[0x50 + core*4] = 4 (Stage 1 SGI #4)
    (let ((spin2 *emit-pc*))
      (declare (type u32 spin2))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin2)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin2))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x28) (emit-bic 2 2 7) (emit-str 2 8 #x28) ; clear wait_mask bit
    (emit-ldr 1 8 #x10)                     ; r1 = evt.signaled (1)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0AC0))
      (error "SVC #0x24 wait overflow"))
    ;; Already signaled at +0x0AC0
    (setq *emit-pc* (+ hivecs-pa #x0AC0))
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-mov 0 0) (emit-mov 1 1)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0AE8))
      (error "SVC #0x24 imm overflow"))
    ;; Non-blocking timeout at +0x0AE8
    (setq *emit-pc* (+ hivecs-pa #x0AE8))
    (emit-ldr 3 8 #x18) (emit-add-imm 3 3 1) (emit-str 3 8 #x18) ; timeout_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 0 err-timeout)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0B18))
      (error "SVC #0x24 timeout overflow"))
    ;; Invalid handle at +0x0B18
    (setq *emit-pc* (+ hivecs-pa #x0B18))
    (emit-lit 0 err-inv-handle)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0B40))
      (error "SVC #0x24 overflow"))

    ;; 6n) SVC #0x32 (SendSyncRequest -- Core 0 -> ARM9 Process9 Stage 3 Pipeline) at +0x0B40:
    ;;     Sends (cmd, lba, fcram-wr, fcram-rd, fcram-dma) from TLS[0x80..0x90] over PXI11->9
    ;;     (IRQ9 #12, sync #xC0), waits in WFI for GIC SPI #x50 (sync #x90), pops (res, ct0, H0)
    ;;     to TLS[0x80..0x88], and copies ct0..ct3 -> TLS[0x90..0x9C], dec0..dec3 -> TLS[0xA0..0xAC],
    ;;     H0..H7 -> TLS[0xB0..0xCC].
    (setq *emit-pc* (+ hivecs-pa #x0B40))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6) (emit-bne (+ hivecs-pa #x0CE0))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; cmd
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; sd-lba (8)
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; fcram-wr (#x20008000)
    (emit-ldr 2 5 #x8C) (emit-str 2 4 #x08) ; fcram-rd (#x20009000)
    (emit-ldr 2 5 #x90) (emit-str 2 4 #x08) ; fcram-dma (#x2000A000)
    (emit-lit 1 #xA000C000)                 ; IRQ_EN | IRQ9 #12 | sync #xC0
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x90
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x90
    (emit-ldr 6 4 #x0C) (emit-str 6 5 #x80) ; TLS[0x80] = result (0)
    (emit-ldr 6 4 #x0C) (emit-str 6 5 #x84) ; TLS[0x84] = ct0
    (emit-ldr 6 4 #x0C) (emit-str 6 5 #x88) ; TLS[0x88] = H0
    ;; Copy ct0..ct3 (#x2000A100) -> TLS[0x90..0x9C]
    (emit-lit 6 fcram-ct)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #x90 (* i 4))))
    ;; Copy dec0..dec3 (#x2000A200) -> TLS[0xA0..0xAC]
    (emit-lit 6 fcram-dec)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xA0 (* i 4))))
    ;; Copy H0..H7 (#x2000A400) -> TLS[0xB0..0xCC]
    (emit-lit 6 sha-out)
    (dotimes (i 8)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xB0 (* i 4))))
    (emit-ldr 2 11 #x68) (emit-add-imm 2 2 1) (emit-str 2 11 #x68) ; pxi_count++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0CE0))
      (error "SVC #0x32 main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x0CE0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0D00))
      (error "SVC #0x32 overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS Page 0 literal pool overflow"))

    ;; ---- HIVECS Page 1 (+0x1000..+0x1FFF, literal pool 1 at +0x1D00..+0x1FFF) ----
    (setq *emit-lit* (+ hivecs-pa #x1D00))

    ;; 6o) SVC #0x71 (CreatePort) at +0x1000:
    (setq *emit-pc* (+ hivecs-pa #x1000))
    (emit-lit 8 port-obj)
    (emit-lit 6 port-hdl)
    (emit-str 6 8 #x00)                     ; port.hdl = #x00020001
    (emit-str 1 8 #x08)                     ; port.name = "gm3:"
    (emit-mov 3 0)
    (emit-str 3 8 #x0C)                     ; port.conn_count = 0
    (emit-str 3 8 #x10)                     ; port.pending_count = 0
    (emit-str 3 8 #x14)                     ; port.accept_count = 0
    (emit-str 3 8 #x18)                     ; port.empty_accept_count = 0
    (emit-str 3 8 #x1C)                     ; port.conn_mask = 0
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; port.valid = 1
    (emit-dmb-reg 3)
    (emit-str 4 11 #x70)                    ; kern-log[0x70] = #x71
    (emit-str 6 11 #x74)                    ; kern-log[0x74] = #x00020001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1080))
      (error "SVC #0x71 overflow"))

    ;; 6p) SVC #0x2D (ConnectToPort) at +0x1080:
    (setq *emit-pc* (+ hivecs-pa #x1080))
    (emit-lit 8 port-obj)
    (emit-add-imm 6 8 #x20)                 ; r6 = &port.lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x04) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x1138))
    (emit-ldr 2 8 #x08) (emit-cmp-reg 1 2) (emit-bne (+ hivecs-pa #x1138))
    (emit-ldr 2 8 #x0C) (emit-add-imm 2 2 1) (emit-str 2 8 #x0C) ; conn_count++
    (emit-ldr 2 8 #x10) (emit-add-imm 2 2 1) (emit-str 2 8 #x10) ; pending_count++
    (emit-mov 7 1) (emit-lsl-reg 7 7 9)
    (emit-ldr 2 8 #x1C) (emit-orr 2 2 7) (emit-str 2 8 #x1C)     ; conn_mask |= 1<<core
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 1 cli-hdl-base)
    (emit-add-reg 1 1 9)                    ; r1 = #x00010000 + core_id
    (emit-str 4 11 #x78)                    ; kern-log[0x78] = #x2D
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1138))
      (error "SVC #0x2D main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1138))
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 0 err-not-found) (emit-mov 1 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1160))
      (error "SVC #0x2D overflow"))

    ;; 6q) SVC #0x4A (AcceptSession) at +0x1160:
    (setq *emit-pc* (+ hivecs-pa #x1160))
    (emit-lit 8 port-obj)
    (emit-add-imm 6 8 #x20)                 ; r6 = &port.lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x04) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x1278))
    (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x1278))
    (emit-ldr 2 8 #x10) (emit-cmp-imm 2 0) (emit-beq (+ hivecs-pa #x1240))
    (emit-subs-imm 2 2 1) (emit-str 2 8 #x10) ; pending_count--
    (emit-ldr 3 8 #x14) (emit-add-imm 3 3 1) (emit-str 3 8 #x14) ; accept_count++
    (emit-lit 1 srv-hdl-base) (emit-add-reg 1 1 3) ; #x00080001..#x00080003
    (emit-subs-imm 2 3 1)
    (emit-lit 7 sess-tbl) (emit-add-lsl 7 7 2 3)
    (emit-str 1 7 #x00)
    (emit-mov 2 1) (emit-str 2 7 #x04)
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-str 4 11 #x7C)                    ; kern-log[0x7C] = #x4A
    (emit-str 1 11 #x80)                    ; kern-log[0x80] = last accepted srv handle
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1240))
      (error "SVC #0x4A main overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1240))
    (emit-ldr 3 8 #x18) (emit-add-imm 3 3 1) (emit-str 3 8 #x18) ; empty_accept_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 0 err-not-found) (emit-mov 1 0)
    (emit-str 0 11 #x84)                    ; kern-log[0x84] = ERR_NOT_FOUND
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1278))
      (error "SVC #0x4A empty overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1278))
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 0 err-inv-handle) (emit-mov 1 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x12A0))
      (error "SVC #0x4A overflow"))

    ;; 6r) SVC #0x11 (CreateAddressArbiter) at +0x12A0:
    (setq *emit-pc* (+ hivecs-pa #x12A0))
    (emit-lit 8 arb-obj)
    (emit-lit 6 arb-hdl)
    (emit-str 6 8 #x00)                     ; arb.hdl = #x000A0001
    (emit-mov 2 0)
    (emit-str 2 8 #x08) (emit-str 2 8 #x0C) (emit-str 2 8 #x10)
    (emit-str 2 8 #x14) (emit-str 2 8 #x18) (emit-str 2 8 #x1C)
    (emit-dmb-reg 2)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; arb.valid = 1
    (emit-dmb-reg 2)
    (emit-str 4 11 #x88)                    ; kern-log[0x88] = #x11
    (emit-str 6 11 #x8C)                    ; kern-log[0x8C] = #x000A0001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1320))
      (error "SVC #0x11 overflow"))

    ;; 6s) SVC #0x21 (ArbitrateAddress) at +0x1320:
    (setq *emit-pc* (+ hivecs-pa #x1320))
    (emit-lit 8 arb-obj)
    (emit-ldr 6 8 #x04) (emit-cmp-imm 6 1) (emit-bne (+ hivecs-pa #x1540))
    (emit-ldr 6 8 #x00) (emit-cmp-reg 0 6) (emit-bne (+ hivecs-pa #x1540))
    (emit-str 4 11 #x90)                    ; kern-log[0x90] = #x21
    (emit-add-imm 6 8 #x24)                 ; r6 = &arb.lock
    (emit-cmp-imm 2 0) (emit-beq (+ hivecs-pa #x1490)) ; SIGNAL
    (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x1540)) ; WAIT_IF_LESS_THAN
    ;; WAIT_IF_LESS_THAN
    (let ((spin1 *emit-pc*))
      (declare (type u32 spin1))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin1)
      (emit-mov 7 1) (emit-strex 2 7 6) (emit-cmp-imm 2 0) (emit-bne spin1))
    (emit-dmb-reg 7)
    (emit-ldr 7 1 #x00)                     ; r7 = *addr
    (emit-cmp-reg 7 3)
    (emit-bge (+ hivecs-pa #x1470))
    (emit-ldr 2 8 #x08) (emit-add-imm 2 2 1) (emit-str 2 8 #x08) ; wait_count++
    (emit-mov 7 1) (emit-lsl-reg 7 7 9)
    (emit-ldr 2 8 #x1C) (emit-orr 2 2 7) (emit-str 2 8 #x1C)     ; wait_mask |= 1<<core
    (emit-dmb-reg 2)
    (emit-mov 2 0) (emit-str 2 6 #x00)      ; unlock arb.lock
    (emit-wfi)                              ; sleep until Core 0 SIGNAL -> GIC SGI #4
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> 4
    (emit-str 3 10 #x10)                    ; GICC_EOIR = 4
    (emit-add-imm 2 11 #xA0)
    (emit-str-idx4 3 2 9)                   ; kern-log[0xA0 + core*4] = 4 (Stage 2 SGI #4)
    (let ((spin2 *emit-pc*))
      (declare (type u32 spin2))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin2)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin2))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x1C) (emit-bic 2 2 7) (emit-str 2 8 #x1C)     ; clear wait_mask bit
    (emit-ldr 2 8 #x0C) (emit-add-imm 2 2 1) (emit-str 2 8 #x0C) ; wake_ack_count++
    (emit-ldr 1 1 #x00)                     ; r1 = *addr (1)
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1470))
      (error "SVC #0x21 wait overflow"))
    ;; Fast return at +0x1470
    (setq *emit-pc* (+ hivecs-pa #x1470))
    (emit-mov-reg 1 7) (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-mov 0 0) (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1490))
      (error "SVC #0x21 fast overflow"))
    ;; SIGNAL at +0x1490
    (setq *emit-pc* (+ hivecs-pa #x1490))
    (let ((spin3 *emit-pc*))
      (declare (type u32 spin3))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin3)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin3))
    (emit-dmb-reg 3)
    (emit-ldr 3 8 #x10) (emit-add-imm 3 3 1) (emit-str 3 8 #x10) ; sig_count++
    (emit-ldr 7 8 #x1C)
    (emit-dmb-reg 3)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-cmp-imm 7 0) (emit-beq (+ hivecs-pa #x1528))
    (emit-ldr 3 8 #x14) (emit-add-imm 3 3 1) (emit-str 3 8 #x14) ; sgi4_count++
    (emit-lit 6 #x17E01F00)
    (emit-lit 7 #x000E0004)
    (emit-str 7 6 #x00)
    (emit-str 7 11 #x94)                    ; kern-log[0x94] = #x000E0004
    (when (> *emit-pc* (+ hivecs-pa #x1528))
      (error "SVC #0x21 signal overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1528))
    (emit-mov 0 0) (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1540))
      (error "SVC #0x21 sigret overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1540))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1560))
      (error "SVC #0x21 overflow"))

    ;; 6t) SVC #0x02 (QueryMemory) at +0x1560:
    (setq *emit-pc* (+ hivecs-pa #x1560))
    (emit-mov-reg 6 0)
    (emit-mrc-p15 7 2 0 0)                  ; TTBR0
    (emit-lit 8 #xFFFFC000) (emit-and-reg 7 7 8)
    (emit-lsr-imm 8 6 20)
    (emit-ldr-idx4 7 7 8)
    (emit-and-imm 8 7 #x03)
    (emit-cmp-imm 8 2) (emit-beq (+ hivecs-pa #x15C0))
    (emit-cmp-imm 8 1) (emit-beq (+ hivecs-pa #x15E8))
    (emit-mov 0 1) (emit-mov 1 0) (emit-mov 2 0) (emit-mov 3 0)
    (emit-b (+ hivecs-pa #x1670))
    (when (> *emit-pc* (+ hivecs-pa #x15C0))
      (error "SVC #0x02 hdr overflow"))
    (setq *emit-pc* (+ hivecs-pa #x15C0))
    (emit-lit 8 #xFFF00000) (emit-and-reg 1 6 8)
    (emit-lit 2 #x00100000)
    (emit-lsr-imm 3 7 10) (emit-and-imm 3 3 #x03)
    (emit-mov 0 0) (emit-b (+ hivecs-pa #x1670))
    (when (> *emit-pc* (+ hivecs-pa #x15E8))
      (error "SVC #0x02 sec overflow"))
    (setq *emit-pc* (+ hivecs-pa #x15E8))
    (emit-lit 8 #xFFFFFC00) (emit-and-reg 7 7 8)
    (emit-lsr-imm 8 6 12) (emit-and-imm 8 8 #xFF)
    (emit-ldr-idx4 7 7 8)
    (emit-and-imm 8 7 #x02) (emit-cmp-imm 8 2) (emit-bne (+ hivecs-pa #x1658))
    (emit-lit 8 #xFFFFF000) (emit-and-reg 1 6 8)
    (emit-lit 2 #x00001000)
    (emit-lsr-imm 3 7 4) (emit-and-imm 3 3 #x03) ; AP = 3 (RW)
    (emit-mov 0 0) (emit-b (+ hivecs-pa #x1670))
    (when (> *emit-pc* (+ hivecs-pa #x1658))
      (error "SVC #0x02 L2 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1658))
    (emit-mov 0 1) (emit-mov 1 0) (emit-mov 2 0) (emit-mov 3 0)
    (setq *emit-pc* (+ hivecs-pa #x1670))
    (emit-str 4 11 #x98)                    ; kern-log[0x98] = #x02
    (emit-lit 6 (+ arb-work #x0C))          ; &arb-work.qmem_count
    (let ((q-inc *emit-pc*))
      (declare (type u32 q-inc))
      (emit-ldrex 7 6) (emit-add-imm 7 7 1) (emit-strex 8 7 6)
      (emit-cmp-imm 8 0) (emit-bne q-inc))
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x16E0))
      (error "SVC #0x02 overflow"))

    ;; 6u) SVC #0x2B (GetSystemInfo) at +0x16E0:
    (setq *emit-pc* (+ hivecs-pa #x16E0))
    (emit-lit 7 sys-tbl)
    (emit-ldr 3 7 #x10) (emit-add-imm 3 3 1) (emit-str 3 7 #x10) ; sysinfo_calls++
    (emit-str 4 11 #xB0)                    ; kern-log[0xB0] = #x2B
    (emit-cmp-imm 1 0) (emit-beq (+ hivecs-pa #x1758))
    (emit-cmp-imm 1 1) (emit-beq (+ hivecs-pa #x1774))
    (emit-add-imm 6 7 #x20)
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin))
    (emit-ldr 3 7 #x1C) (emit-add-imm 3 3 1) (emit-str 3 7 #x1C)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 0 err-not-impl) (emit-mov 1 0) (emit-mov 2 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1758))
      (error "SVC #0x2B inv overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1758))
    (emit-ldr 1 7 #x00) (emit-mov 2 0) (emit-mov 0 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1774))
      (error "SVC #0x2B t0 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1774))
    (emit-ldr 1 7 #x04) (emit-mov 2 0) (emit-mov 0 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x17A0))
      (error "SVC #0x2B overflow"))

    ;; 6v) SVC #0x2C (GetProcessInfo) at +0x17A0:
    (setq *emit-pc* (+ hivecs-pa #x17A0))
    (emit-lit 6 proc-cur) (emit-cmp-reg 1 6) (emit-bne (+ hivecs-pa #x1860))
    (emit-lit 7 sys-tbl)
    (emit-ldr 3 7 #x14) (emit-add-imm 3 3 1) (emit-str 3 7 #x14) ; procinfo_calls++
    (emit-str 4 11 #xB4)                    ; kern-log[0xB4] = #x2C
    (emit-cmp-imm 2 0) (emit-beq (+ hivecs-pa #x1828))
    (emit-cmp-imm 2 1) (emit-beq (+ hivecs-pa #x1840))
    (emit-add-imm 6 7 #x20)
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 1 6) (emit-cmp-imm 1 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 1 3 6) (emit-cmp-imm 1 0) (emit-bne spin))
    (emit-ldr 3 7 #x1C) (emit-add-imm 3 3 1) (emit-str 3 7 #x1C)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 0 err-not-impl) (emit-mov 1 0) (emit-mov 2 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1828))
      (error "SVC #0x2C inv overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1828))
    (emit-ldr 1 7 #x08) (emit-mov 2 0) (emit-mov 0 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1840))
      (error "SVC #0x2C t0 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1840))
    (emit-ldr 1 7 #x0C) (emit-mov 2 0) (emit-mov 0 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1860))
      (error "SVC #0x2C t1 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1860))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1880))
      (error "SVC #0x2C overflow"))

    ;; 6w) SVC #0x2E (GetThreadInfo) at +0x1880:
    (setq *emit-pc* (+ hivecs-pa #x1880))
    (emit-lit 6 thr-cur) (emit-cmp-reg 1 6) (emit-bne (+ hivecs-pa #x1940))
    (emit-lit 7 sys-tbl)
    (emit-add-imm 6 7 #x20)
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 1 6) (emit-cmp-imm 1 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 1 3 6) (emit-cmp-imm 1 0) (emit-bne spin))
    (emit-ldr 3 7 #x18) (emit-add-imm 3 3 1) (emit-str 3 7 #x18) ; threadinfo_calls++
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-str 4 11 #xB8)                    ; kern-log[0xB8] = #x2E
    (emit-cmp-imm 2 0) (emit-beq (+ hivecs-pa #x1908))
    (emit-cmp-imm 2 1) (emit-beq (+ hivecs-pa #x1924))
    (emit-lit 0 err-not-impl) (emit-mov 1 0) (emit-mov 2 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1908))
      (error "SVC #0x2E inv overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1908))
    (emit-mov-reg 1 5) (emit-mov 2 0) (emit-mov 0 0) ; type 0 = TLS base (TPIDRURO)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1924))
      (error "SVC #0x2E t0 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1924))
    (emit-mov-reg 1 9) (emit-mov 2 0) (emit-mov 0 0) ; type 1 = ideal core
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1940))
      (error "SVC #0x2E t1 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1940))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1960))
      (error "SVC #0x2E overflow"))

    ;; 6x) SVC #0x23 (Unified Ref-Counted CloseHandle) at +0x1960:
    (setq *emit-pc* (+ hivecs-pa #x1960))
    ;; 1) SharedMemoryBlock handle (#x00070001)
    (emit-lit 8 shm-tab)
    (emit-ldr 2 8 #x04) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x19B0))
    (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x19B0))
    (emit-mov 3 0)
    (emit-str 3 8 #x00) (emit-str 3 8 #x04)
    (emit-ldr 3 8 #x24) (emit-add-imm 3 3 1) (emit-str 3 8 #x24) ; shm.close_count++
    (emit-b (+ hivecs-pa #x1C60))
    (when (> *emit-pc* (+ hivecs-pa #x19B0))
      (error "SVC #0x23 shm branch overflow"))
    ;; 2) Ref-counted Event handles (#x000E0001 / #x000E0002) at +0x19B0
    (setq *emit-pc* (+ hivecs-pa #x19B0))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x08) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x1A70))
    (emit-cmp-imm 0 0) (emit-beq (+ hivecs-pa #x1A70))
    (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x19F0))
    (emit-mov 3 0) (emit-str 3 8 #x00)      ; clear evt.hdl0
    (emit-b (+ hivecs-pa #x1A10))
    (when (> *emit-pc* (+ hivecs-pa #x19F0))
      (error "SVC #0x23 evt hdl0 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x19F0))
    (emit-ldr 2 8 #x04) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x1A70))
    (emit-mov 3 0) (emit-str 3 8 #x04)      ; clear evt.hdl1
    (when (> *emit-pc* (+ hivecs-pa #x1A10))
      (error "SVC #0x23 evt hdl1 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1A10))
    (emit-ldr 3 8 #x0C) (emit-subs-imm 3 3 1) (emit-str 3 8 #x0C) ; refcount--
    (emit-cmp-imm 3 0) (emit-bne (+ hivecs-pa #x1C60))
    (emit-str 3 8 #x08)                     ; evt.valid = 0 when refcount == 0
    (emit-lit 7 rlim-tab)
    (emit-ldr 2 7 #x2C) (emit-subs-imm 2 2 1) (emit-str 2 7 #x2C) ; cur[EVENT]--
    (emit-b (+ hivecs-pa #x1C60))
    (when (> *emit-pc* (+ hivecs-pa #x1A70))
      (error "SVC #0x23 evt dec overflow"))
    ;; 3) ResourceLimit handle (#x00090001) at +0x1A70
    (setq *emit-pc* (+ hivecs-pa #x1A70))
    (emit-lit 6 rlim-handle) (emit-cmp-reg 0 6) (emit-bne (+ hivecs-pa #x1AA0))
    (emit-b (+ hivecs-pa #x1C60))
    (when (> *emit-pc* (+ hivecs-pa #x1AA0))
      (error "SVC #0x23 rlim branch overflow"))
    ;; 4) Port handle (#x00020001) at +0x1AA0
    (setq *emit-pc* (+ hivecs-pa #x1AA0))
    (emit-lit 8 port-obj)
    (emit-ldr 2 8 #x04) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x1AF0))
    (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x1AF0))
    (emit-mov 3 0) (emit-str 3 8 #x00) (emit-str 3 8 #x04)
    (emit-ldr 3 8 #x24) (emit-add-imm 3 3 1) (emit-str 3 8 #x24) ; port.close_count++
    (emit-b (+ hivecs-pa #x1C60))
    (when (> *emit-pc* (+ hivecs-pa #x1AF0))
      (error "SVC #0x23 port branch overflow"))
    ;; 5) AddressArbiter handle (#x000A0001) at +0x1AF0
    (setq *emit-pc* (+ hivecs-pa #x1AF0))
    (emit-lit 8 arb-obj)
    (emit-ldr 2 8 #x04) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x1B40))
    (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x1B40))
    (emit-mov 3 0) (emit-str 3 8 #x00) (emit-str 3 8 #x04)
    (emit-ldr 3 8 #x18) (emit-add-imm 3 3 1) (emit-str 3 8 #x18) ; arb.close_count++
    (emit-b (+ hivecs-pa #x1C60))
    (when (> *emit-pc* (+ hivecs-pa #x1B40))
      (error "SVC #0x23 arb branch overflow"))
    ;; 6) Server sessions (#x00080001..#x00080003) at +0x1B40
    (setq *emit-pc* (+ hivecs-pa #x1B40))
    (emit-lit 8 sess-tbl)
    (emit-mov 6 3)
    (let ((sloop *emit-pc*))
      (declare (type u32 sloop))
      (emit-ldr 2 8 #x04) (emit-cmp-imm 2 1) (emit-bne (+ hivecs-pa #x1BA8))
      (emit-ldr 2 8 #x00) (emit-cmp-reg 0 2) (emit-bne (+ hivecs-pa #x1BA8))
      (emit-mov 3 0) (emit-str 3 8 #x00) (emit-str 3 8 #x04)
      (emit-lit 7 sess-tbl)
      (emit-ldr 3 7 #x18) (emit-add-imm 3 3 1) (emit-str 3 7 #x18) ; sess_close_count++
      (emit-b (+ hivecs-pa #x1C60))
      (when (> *emit-pc* (+ hivecs-pa #x1BA8))
        (error "SVC #0x23 sess match overflow"))
      (setq *emit-pc* (+ hivecs-pa #x1BA8))
      (emit-add-imm 8 8 8)
      (emit-subs-imm 6 6 1)
      (emit-bne sloop))
    ;; 7) Client sessions (#x00010001..#x00010003) at +0x1BC0
    (when (> *emit-pc* (+ hivecs-pa #x1BC0))
      (error "SVC #0x23 sess loop overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1BC0))
    (emit-lit 6 cli-hdl-base)
    (emit-add-reg 6 6 9)                    ; expected #x00010000 + core_id
    (emit-cmp-reg 0 6) (emit-bne (+ hivecs-pa #x1C40))
    (emit-lit 6 (+ arb-work #x14))          ; &arb-work.cli_close_count
    (let ((c-inc *emit-pc*))
      (declare (type u32 c-inc))
      (emit-ldrex 7 6) (emit-add-imm 7 7 1) (emit-strex 8 7 6)
      (emit-cmp-imm 8 0) (emit-bne c-inc))
    (emit-b (+ hivecs-pa #x1C60))
    (when (> *emit-pc* (+ hivecs-pa #x1C40))
      (error "SVC #0x23 cli branch overflow"))
    ;; Not found -> ERR_INVALID_HANDLE at +0x1C40
    (setq *emit-pc* (+ hivecs-pa #x1C40))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1C60))
      (error "SVC #0x23 err overflow"))
    ;; Common atomic CloseHandle success at +0x1C60
    (setq *emit-pc* (+ hivecs-pa #x1C60))
    (emit-lit 6 (+ arb-work #x10))          ; &arb-work.total_close_count
    (let ((t-inc *emit-pc*))
      (declare (type u32 t-inc))
      (emit-ldrex 7 6) (emit-add-imm 7 7 1) (emit-strex 8 7 6)
      (emit-cmp-imm 8 0) (emit-bne t-inc))
    (emit-str 4 11 #xBC)                    ; kern-log[0xBC] = #x23
    (emit-dmb-reg 3)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0) (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1D00))
      (error "SVC #0x23 overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x2000))
      (error "HIVECS Page 1 literal pool overflow"))

    ;; =========================================================================
    ;; 7) Assemble Shared Quad-ARM11 NATIVE_FIRM Kernel Init at #x1FF80000
    ;; =========================================================================
    (setq *emit-pc* a11-kern *emit-lit* (+ a11-kern #x300))
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-add-imm 1 9 1)
    (emit-lit 13 svc-sp0)
    (emit-add-lsl 13 13 1 9)                ; SP_svc = svc-sp0 + (core+1)*#x200
    (emit-lit 4 tls-base)
    (emit-add-lsl 4 4 9 8)                  ; r4 = tls-base + core*#x100
    (emit-str 9 4 #x00)                     ; TLS[0x00] = core_id
    (emit-mcr-p15 4 13 0 3)                 ; TPIDRURO = per-core TLS
    (emit-lit 0 ttbr0) (emit-mcr-p15 0 2 0 0) ; TTBR0
    (emit-mov 0 1)     (emit-mcr-p15 0 3 0 0) ; DACR = Domain 0 Client
    (emit-mov 0 0)     (emit-mcr-p15 0 8 7 0) ; TLBIALL
    (emit-lit 0 #x00002001) (emit-mcr-p15 0 1 0 0) ; SCTLR: M=1 | V=1 (HIVECS)
    (emit-cmp-imm 9 0)
    (emit-bne (+ a11-kern #x80))
    ;; Core 0: enable PXI11 (#x10163000)
    (emit-lit 2 #x10163000)
    (emit-lit 3 #x00008000) (emit-str 3 2 #x04)
    (emit-lit 3 #x80000000) (emit-str 3 2 #x00)
    (emit-lit 6 a11-user)
    (emit-b (+ a11-kern #x90))
    (when (> *emit-pc* (+ a11-kern #x80))
      (error "ARM11 kernel Core 0 init overflow"))
    ;; Cores 1..3: jump to worker body
    (setq *emit-pc* (+ a11-kern #x80))
    (emit-lit 6 a11-worker)
    (when (> *emit-pc* (+ a11-kern #x90))
      (error "ARM11 kernel worker init overflow"))
    ;; Drop to User mode (#x10)
    (setq *emit-pc* (+ a11-kern #x90))
    (emit-msr-cpsr-c #xDF)                  ; System mode
    (emit-lit 13 user-sp0)
    (emit-add-lsl 13 13 1 8)                ; SP_usr = user-sp0 + (core+1)*#x100
    (emit-msr-cpsr-c #xD0)                  ; User mode #x10 (IRQ/FIQ masked)
    (emit-bx 6)
    (when (> *emit-pc* (+ a11-kern #x300))
      (error "ARM11 kernel init overflow"))
    (when (> *emit-lit* (+ a11-kern #x400))
      (error "ARM11 kernel init literal pool overflow"))

    ;; =========================================================================
    ;; 8) Assemble Quad-ARM11 Userland (Core 0 Main + Cores 1..3 Workers)
    ;; =========================================================================
    ;; 8a) Core 0 Userland Main at #x1FF82000 (lit #x1FF82800..#x1FF82BFF):
    (setq *emit-pc* a11-user *emit-lit* (+ a11-user #x800))
    (emit-mov 8 0)                          ; r8 = Core 0 on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = Core 0 TLS
    (emit-ldr 5 4 #x00)                     ; r5 = 0
    (emit-lit 11 user-log)                  ; r11 = user-log[0]
    (emit-str 5 11 #x00)                    ; user-log[0][0x00] = 0
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04) (emit-chk-reg 2 #x10) ; User mode #x10
    (emit-str 4 11 #x08)

    ;; --- Stage 1: SharedMemoryBlock + OutputDebugString + ResourceLimit + DupHdl + ClearEvent ---
    ;; 1. SVC #0x1E CreateMemoryBlock
    (emit-lit 2 #x00001000) (emit-mov 3 3)
    (emit-swi #x1E)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x0C) (emit-chk-reg 2 0) (emit-chk-reg 6 shm-handle)
    ;; 2. SVC #0x1F MapMemoryBlock at VA #x00103000 (RW) & write 4 words
    (emit-mov-reg 0 6) (emit-lit 1 shm-va) (emit-mov 2 3)
    (emit-swi #x1F)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 7 shm-va)
    (emit-lit 2 msg-w0) (emit-str 2 7 #x00)
    (emit-lit 2 msg-w1) (emit-str 2 7 #x04)
    (emit-lit 2 msg-w2) (emit-str 2 7 #x08)
    (emit-lit 2 msg-w3) (emit-str 2 7 #x0C)
    ;; 3. SVC #0x3D OutputDebugString("CTR130GM", 8)
    (emit-lit 7 user-str)
    (emit-lit 2 dbg-w0) (emit-str 2 7 #x00)
    (emit-lit 2 dbg-w1) (emit-str 2 7 #x04)
    (emit-mov-reg 0 7) (emit-mov 1 8)
    (emit-swi #x3D)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    ;; 4. SVC #0x38/#0x39/#0x3A ResourceLimit queries (before CreateEvent: cur[EVENT]==0)
    (emit-lit 1 proc-cur)
    (emit-swi #x38)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x10) (emit-chk-reg 2 0) (emit-chk-reg 6 rlim-handle)
    (emit-lit 7 rlim-names)
    (emit-mov 2 1) (emit-str 2 7 #x00)
    (emit-mov 2 2) (emit-str 2 7 #x04)
    (emit-mov 2 3) (emit-str 2 7 #x08)
    (emit-mov 2 4) (emit-str 2 7 #x0C)
    (emit-lit 0 rlim-out) (emit-mov-reg 1 6) (emit-mov-reg 2 7) (emit-mov 3 4)
    (emit-swi #x39)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 7 rlim-out)
    (emit-ldr 2 7 #x00) (emit-chk-reg 2 rlim-max-commit)
    (emit-ldr 2 7 #x08) (emit-chk-reg 2 rlim-max-event)
    (emit-lit 0 rlim-out) (emit-mov-reg 1 6) (emit-lit 2 rlim-names) (emit-mov 3 4)
    (emit-swi #x3A)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 7 rlim-out)
    (emit-ldr 2 7 #x08) (emit-chk-reg 2 0)  ; cur[EVENT] == 0 before CreateEvent
    ;; 5. SVC #0x17 CreateEvent -> #x000E0001; SVC #0x27 DuplicateHandle -> #x000E0002 (refcount=2)
    (emit-mov 1 1)
    (emit-swi #x17)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x14) (emit-chk-reg 2 0) (emit-chk-reg 6 evt-hdl0)
    (emit-mov-reg 1 6)
    (emit-swi #x27)
    (emit-mov-reg 2 0) (emit-mov-reg 7 1)
    (emit-str 7 11 #x18) (emit-chk-reg 2 0) (emit-chk-reg 7 evt-hdl1)
    ;; Re-check cur[EVENT] == 1 (DuplicateHandle does not double-charge quota)
    (emit-lit 0 rlim-out) (emit-lit 1 rlim-handle) (emit-lit 2 rlim-names) (emit-mov 3 4)
    (emit-swi #x3A)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 7 rlim-out) (emit-ldr 2 7 #x08) (emit-chk-reg 2 1)
    ;; 6. SignalEvent(#x000E0001) -> ClearEvent(#x000E0001) -> Wait1(timeout=0) -> ERR_TIMEOUT
    (emit-lit 0 evt-hdl0) (emit-swi #x18) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 evt-hdl0) (emit-swi #x19) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 evt-hdl0) (emit-mov 2 0) (emit-swi #x24)
    (emit-mov-reg 2 0) (emit-str 2 11 #x1C) (emit-chk-reg 2 err-timeout)
    ;; 7. Close original #x000E0001 (refcount 2 -> 1), publish phase_ready=1, wait for Cores 1..3
    (emit-lit 0 evt-hdl0) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 9 evt-obj)
    (emit-mov 2 1) (emit-str 2 9 #x24)      ; evt.phase_ready = 1
    (let ((w-evt1 *emit-pc*))
      (declare (type u32 w-evt1))
      (emit-ldr 2 9 #x28) (emit-cmp-imm 2 #x0E) (emit-bne w-evt1))
    ;; Signal duplicate #x000E0002 -> fires GIC SGI #4 to wake Cores 1..3
    (emit-lit 0 evt-hdl1) (emit-swi #x18) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    ;; Wait for all 3 workers to exit Stage 1 WaitSynchronization1 (wait_mask == 0)
    (let ((w-evt2 *emit-pc*))
      (declare (type u32 w-evt2))
      (emit-ldr 2 9 #x28) (emit-cmp-imm 2 0) (emit-bne w-evt2))

    ;; --- Stage 2: GetSystemInfo/ProcessInfo + CreatePort/AcceptSession + AddressArbiter ---
    ;; 8. SVC #0x2B GetSystemInfo & SVC #0x2C GetProcessInfo
    (emit-mov 1 0) (emit-swi #x2B)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1) (emit-chk-reg 2 0) (emit-chk-reg 3 fcram-used)
    (emit-mov 1 1) (emit-swi #x2B)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1) (emit-chk-reg 2 0) (emit-chk-reg 3 fcram-total)
    (emit-mov 1 #x63) (emit-swi #x2B)
    (emit-mov-reg 2 0) (emit-chk-reg 2 err-not-impl)
    (emit-lit 1 proc-cur) (emit-mov 2 0) (emit-swi #x2C)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1) (emit-chk-reg 2 0) (emit-chk-reg 3 proc-priv-mem)
    (emit-lit 1 proc-cur) (emit-mov 2 #x63) (emit-swi #x2C)
    (emit-mov-reg 2 0) (emit-chk-reg 2 err-not-impl)
    ;; 9. SVC #0x71 CreatePort("gm3:") + SVC #0x11 CreateAddressArbiter()
    (emit-lit 1 port-name) (emit-mov 2 3)
    (emit-swi #x71)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x20) (emit-chk-reg 2 0) (emit-chk-reg 6 port-hdl)
    (emit-swi #x11)
    (emit-mov-reg 2 0) (emit-mov-reg 7 1)
    (emit-str 7 11 #x24) (emit-chk-reg 2 0) (emit-chk-reg 7 arb-hdl)
    ;; Wait for all 3 workers to ConnectToPort("gm3:")
    (emit-lit 9 port-obj)
    (let ((w-conn *emit-pc*))
      (declare (type u32 w-conn))
      (emit-ldr 2 9 #x0C) (emit-cmp-imm 2 3) (emit-bne w-conn))
    ;; Accept 3 sessions + 4th empty accept -> ERR_NOT_FOUND
    (emit-lit 0 port-hdl) (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1) (emit-str 3 11 #x28)
    (emit-chk-reg 2 0) (emit-chk-reg 3 srv-hdl1)
    (emit-lit 0 port-hdl) (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1) (emit-str 3 11 #x2C)
    (emit-chk-reg 2 0) (emit-chk-reg 3 srv-hdl2)
    (emit-lit 0 port-hdl) (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1) (emit-str 3 11 #x30)
    (emit-chk-reg 2 0) (emit-chk-reg 3 srv-hdl3)
    (emit-lit 0 port-hdl) (emit-swi #x4A)
    (emit-mov-reg 2 0) (emit-str 2 11 #x34) (emit-chk-reg 2 err-not-found)
    ;; Wait for Cores 1..3 to block on AddressArbiter (arb.wait_mask == #x0E)
    (emit-lit 9 arb-obj)
    (let ((w-arb *emit-pc*))
      (declare (type u32 w-arb))
      (emit-ldr 2 9 #x1C) (emit-cmp-imm 2 #x0E) (emit-bne w-arb))
    ;; Set arb_word = 1 & SIGNAL all 3 workers via GIC SGI #4
    (emit-mov 2 1) (emit-str 2 9 #x20)
    (emit-lit 0 arb-hdl) (emit-lit 1 arb-word) (emit-mov 2 0) (emit-lit 3 #xFFFFFFFF)
    (emit-swi #x21)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    ;; Wait for all 3 workers to finish (arb-work.done_mask == #x0E)
    (emit-lit 9 arb-work)
    (let ((w-done *emit-pc*))
      (declare (type u32 w-done))
      (emit-ldr 2 9 #x04) (emit-cmp-imm 2 #x0E) (emit-bne w-done))
    ;; 10. Unmap SharedMemoryBlock (L2 PTE -> 0) & CloseHandle all open handles
    (emit-lit 0 shm-handle) (emit-lit 1 shm-va)
    (emit-swi #x20)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 shm-handle)  (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 shm-handle)  (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 err-inv-handle)
    (emit-lit 0 evt-hdl1)    (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 rlim-handle) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 srv-hdl1)    (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 srv-hdl2)    (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 srv-hdl3)    (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 port-hdl)    (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 0 arb-hdl)     (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; --- Stage 3: Write 64B payload ("G130" + 15 words) -> PXI Process9 Chained Pipeline ---
    (emit-lit 7 wr-va)
    (emit-lit 2 w0) (emit-str 2 7 #x00)
    (emit-add-imm 10 7 4)
    (emit-lit 3 #x13000000)
    (emit-lit 6 #x00001111)
    (emit-mov 9 15)
    (let ((pay-loop *emit-pc*))
      (declare (type u32 pay-loop))
      (emit-add-reg 3 3 6)
      (emit-str-post 3 10 4)
      (emit-subs-imm 9 9 1)
      (emit-bne pay-loop))
    (emit-lit 2 sd-ftr) (emit-str 2 7 #x1FC)
    ;; Populate Core 0 TLS [0x80..0x90] and call SVC #0x32 SendSyncRequest(pxi-handle)
    (emit-lit 2 #x00050130) (emit-str 2 4 #x80)
    (emit-mov 2 sd-lba)     (emit-str 2 4 #x84)
    (emit-lit 2 fcram-wr)   (emit-str 2 4 #x88)
    (emit-lit 2 fcram-rd)   (emit-str 2 4 #x8C)
    (emit-lit 2 fcram-dma)  (emit-str 2 4 #x90)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    ;; Verify PXI reply (0, ct0, H0), ct0..ct3, dec0..dec3 == w0..w3, and H0..H7 in User #x10
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x38) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x88) (emit-str 2 11 #x3C) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #x90) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x94) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 4 #x98) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 4 #x9C) (emit-chk-reg 2 exp-ct3)
    (emit-ldr 2 4 #xA0) (emit-chk-reg 2 w0)
    (emit-ldr 2 4 #xA4) (emit-chk-reg 2 w1)
    (emit-ldr 2 4 #xA8) (emit-chk-reg 2 w2)
    (emit-ldr 2 4 #xAC) (emit-chk-reg 2 w3)
    (emit-ldr 2 4 #xB0) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #xB4) (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 4 #xB8) (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 4 #xBC) (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 4 #xC0) (emit-chk-reg 2 exp-h4)
    (emit-ldr 2 4 #xC4) (emit-chk-reg 2 exp-h5)
    (emit-ldr 2 4 #xC8) (emit-chk-reg 2 exp-h6)
    (emit-ldr 2 4 #xCC) (emit-chk-reg 2 exp-h7)
    ;; Verify final User mode #x10, log r8 == 0, and park cleanly
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x40) (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x44)                    ; user-log[0][0x44] = Core 0 on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x800))
      (error "ARM11 Core 0 userland overflow"))
    (when (> *emit-lit* a11-worker)
      (error "ARM11 Core 0 literal pool overflow"))

    ;; 8b) Cores 1..3 Userland Worker Body at #x1FF82C00 (lit #x1FF82F00..#x1FF82FFF):
    (setq *emit-pc* a11-worker *emit-lit* (+ a11-worker #x300))
    (emit-mov 8 0)                          ; r8 = worker on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = per-core TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (1..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core*#x80
    (emit-str 5 11 #x00)
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04) (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)

    ;; Stage 1: Wait for evt.phase_ready == 1, then WaitSynchronization1(evt-hdl1, timeout=1)
    (emit-lit 9 evt-obj)
    (let ((w-p1 *emit-pc*))
      (declare (type u32 w-p1))
      (emit-ldr 2 9 #x24) (emit-cmp-imm 2 1) (emit-bne w-p1))
    (emit-lit 0 evt-hdl1) (emit-mov 2 1)
    (emit-swi #x24)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 2 11 #x0C) (emit-str 3 11 #x10)
    (emit-chk-reg 2 0) (emit-chk-reg 3 1)

    ;; Stage 2: Spin until arb.valid == 1 (guarantees port "gm3:" & AddressArbiter exist)
    (emit-lit 9 arb-obj)
    (let ((w-p2 *emit-pc*))
      (declare (type u32 w-p2))
      (emit-ldr 2 9 #x04) (emit-cmp-imm 2 1) (emit-bne w-p2))
    ;; ConnectToPort("gm3:")
    (emit-lit 1 port-name)
    (emit-swi #x2D)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)   ; r6 = cli handle (#x00010000 + core)
    (emit-str 6 11 #x14) (emit-chk-reg 2 0)
    ;; Verify SharedMemoryBlock 4 words at VA #x00103000
    (emit-lit 7 shm-va)
    (emit-ldr 2 7 #x00) (emit-chk-reg 2 msg-w0)
    (emit-ldr 2 7 #x04) (emit-chk-reg 2 msg-w1)
    (emit-ldr 2 7 #x08) (emit-chk-reg 2 msg-w2)
    (emit-ldr 2 7 #x0C) (emit-chk-reg 2 msg-w3)
    ;; SVC #0x02 QueryMemory(#x00103000) -> base=#x00103000, size=#x1000, perm=3 (RW)
    (emit-lit 0 shm-va)
    (emit-swi #x02)
    (emit-str 1 11 #x18) (emit-str 2 11 #x1C) (emit-str 3 11 #x20)
    (emit-mov-reg 12 1)
    (emit-mov-reg 7 0) (emit-chk-reg 7 0)
    (emit-chk-reg 12 shm-va) (emit-chk-reg 2 #x00001000) (emit-chk-reg 3 3)
    ;; SVC #0x2E GetThreadInfo(thr-cur, 0=TLS, 1=core_id)
    (emit-lit 1 thr-cur) (emit-mov 2 0) (emit-swi #x2E)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1) (emit-str 3 11 #x24)
    (emit-chk-reg 2 0) (emit-eor 1 3 4) (emit-orr 8 8 1)
    (emit-lit 1 thr-cur) (emit-mov 2 1) (emit-swi #x2E)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1) (emit-str 3 11 #x28)
    (emit-chk-reg 2 0) (emit-eor 1 3 5) (emit-orr 8 8 1)
    ;; SVC #0x21 ArbitrateAddress(arb-hdl, &arb_word, WAIT_IF_LESS_THAN=1, 1) -> WFI -> SGI #4
    (emit-lit 0 arb-hdl) (emit-lit 1 arb-word) (emit-mov 2 1) (emit-mov 3 1)
    (emit-swi #x21)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 2 11 #x2C) (emit-str 3 11 #x30)
    (emit-chk-reg 2 0) (emit-chk-reg 3 1)
    ;; Close client session handle
    (emit-mov-reg 0 6) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    ;; Atomically publish done_count++ & done_mask |= (1<<core)
    (emit-lit 6 arb-work)
    (let ((wspin *emit-pc*))
      (declare (type u32 wspin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne wspin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne wspin))
    (emit-ldr 2 6 #x08) (emit-add-imm 2 2 1) (emit-str 2 6 #x08)
    (emit-mov 3 1) (emit-lsl-reg 3 3 5)
    (emit-ldr 2 6 #x04) (emit-orr 2 2 3) (emit-str 2 6 #x04)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    ;; Verify final User mode #x10, log r8 == 0, and park cleanly
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x34) (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x38)                    ; user-log[c][0x38] = worker on-CPU diff (0)
    (setq a11-park-w *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-worker #x300))
      (error "ARM11 worker userland overflow"))
    (when (> *emit-lit* (+ a11-worker #x400))
      (error "ARM11 worker literal pool overflow"))

    ;; =========================================================================
    ;; 9) Assemble ARM946E-S Process9 Chained Hardware Pipeline at #x08000000
    ;;    TMIO0 CMD25 Write -> CMD18 Readback -> NDMA0 Copy -> AES-128-CBC RT -> SHA-256
    ;; =========================================================================
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x800))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 controller
    (emit-lit 11 p9-log)                    ; r11 = p9-log
    ;; Woken from initial WFI on IRQ9 #12 (PXI_SYNC11)
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x00) (emit-str 3 10 #x04)
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00) (emit-str 2 11 #x04) (emit-chk-reg 2 #xC0)
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x08) (emit-chk-reg 2 #x00050130)
    (emit-ldr 9 4 #x0C)  (emit-str 9 11 #x0C) (emit-chk-reg 9 sd-lba)     ; r9  = LBA 8
    (emit-ldr 6 4 #x0C)  (emit-str 6 11 #x10) (emit-chk-reg 6 fcram-wr)   ; r6  = fcram-wr
    (emit-ldr 12 4 #x0C) (emit-str 12 11 #x14) (emit-chk-reg 12 fcram-rd) ; r12 = fcram-rd
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x18) (emit-chk-reg 2 fcram-dma)

    ;; 9a) TMIO0 (#x10006000) SDMC CMD25 512B LBA 8 WRITE (fcram-wr -> SDMC)
    (emit-lit 5 #x10006000)
    (emit-lit 1 #x0000FFFA) (emit-strh 1 5 #x20) (emit-strh 1 5 #x1C)
    (emit-mov 1 0) (emit-strh 1 5 #x02)     ; SD_PORTSEL = 0 (SD)
    (emit-mov 1 2) (emit-str 1 5 #x100)     ; SD_DATA32_CTL = DATA32 enable
    (emit-lit 1 #x00000100) (emit-str 1 5 #x104) ; SD_DATA32_BLKLEN = 256B
    (emit-mov 1 2) (emit-str 1 5 #x108)     ; SD_DATA32_BLKCNT = 2 blocks (512B)
    (emit-str 9 5 #x004)                    ; SD_ARG = LBA 8
    (emit-mov 1 25) (emit-strh 1 5 #x00)    ; CMD25
    (emit-lit 1 #x0000FFFE) (emit-strh 1 5 #x1C)
    (emit-lit 3 #x00010000) (emit-str 3 10 #x04) ; ack CMD_RESP_END IRQ9 #16
    (emit-mov-reg 2 6) (emit-mov 7 32)
    (let ((wr-loop *emit-pc*))
      (declare (type u32 wr-loop))
      (dotimes (u 4)
        (emit-ldr-post 1 2 4)
        (emit-str 1 5 #x10C))
      (emit-subs-imm 7 7 1)
      (emit-bne wr-loop))
    (emit-ldr 2 5 #x108) (emit-str 2 11 #x1C) (emit-chk-reg 2 0)
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x20)
    (emit-lit 1 #x0000FFFA) (emit-strh 1 5 #x1C)
    (emit-str 3 10 #x04) (emit-chk-reg 3 #x00010000)

    ;; 9b) TMIO0 (#x10006000) SDMC CMD18 512B LBA 8 READBACK (SDMC -> fcram-rd)
    (emit-mov 1 2) (emit-str 1 5 #x108)
    (emit-str 9 5 #x004)
    (emit-mov 1 18) (emit-strh 1 5 #x00)    ; CMD18
    (emit-lit 1 #x0000FFFE) (emit-strh 1 5 #x1C)
    (emit-lit 3 #x00010000) (emit-str 3 10 #x04)
    (emit-mov-reg 2 12) (emit-mov 7 32)
    (let ((rd-loop *emit-pc*))
      (declare (type u32 rd-loop))
      (dotimes (u 4)
        (emit-ldr 1 5 #x10C)
        (emit-str-post 1 2 4))
      (emit-subs-imm 7 7 1)
      (emit-bne rd-loop))
    (emit-ldr 2 5 #x108) (emit-str 2 11 #x24) (emit-chk-reg 2 0)
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x28)
    (emit-lit 1 #x0000FFFA) (emit-strh 1 5 #x1C)
    (emit-str 3 10 #x04) (emit-chk-reg 3 #x00010000)
    (emit-ldr 2 12 #x000) (emit-chk-reg 2 w0)
    (emit-ldr 2 12 #x1FC) (emit-chk-reg 2 sd-ftr)

    ;; 9c) NDMA0 (#x10002000 / #x10002004, IRQ9 #0): copy 64B (16 words) fcram-rd -> fcram-dma
    (emit-lit 5 #x10002000)
    (emit-mov 1 1) (emit-str 1 5 #x00)      ; NDMA_GCNT = 1
    (emit-str 12 5 #x04)                    ; NDMA0_SAD = fcram-rd (#x20009000)
    (emit-lit 6 fcram-dma)
    (emit-str 6 5 #x08)                     ; NDMA0_DAD = fcram-dma (#x2000A000)
    (emit-mov 7 16)
    (emit-str 7 5 #x0C) (emit-str 7 5 #x10) ; TCNT = 16, WCNT = 16
    (emit-lit 1 #xD0000000) (emit-str 1 5 #x1C) ; ENABLE | IRQ_EN | IMMEDIATE
    (emit-ldr 3 10 #x04) (emit-str 3 10 #x04)
    (emit-str 3 11 #x2C) (emit-chk-reg 3 #x00000001) ; IRQ9 #0
    (emit-ldr 3 5 #x1C) (emit-str 3 11 #x30) (emit-chk-reg 3 #x50000000)

    ;; 9d) AES-128-CBC (#x10009000, IRQ9 #15): encrypt first 16B of fcram-dma -> fcram-ct,
    ;;     then decrypt fcram-ct (same IV) -> fcram-dec == pt0..pt3
    (emit-lit 5 #x10009000)
    (emit-lit 9 fcram-ct)
    (emit-lit 12 fcram-dec)
    (emit-lit 0 #x00009111) (emit-str 0 5 #x10) ; KEYSEL=#x11 | KEYCNT=(#x80|#x11)
    (emit-lit 0 aes-k0)  (emit-str 0 5 #x100)
    (emit-lit 0 aes-k1)  (emit-str 0 5 #x100)
    (emit-lit 0 aes-k2)  (emit-str 0 5 #x100)
    (emit-lit 0 aes-k3)  (emit-str 0 5 #x100)
    (emit-lit 0 aes-iv0) (emit-str 0 5 #x20)
    (emit-lit 0 aes-iv1) (emit-str 0 5 #x24)
    (emit-lit 0 aes-iv2) (emit-str 0 5 #x28)
    (emit-lit 0 aes-iv3) (emit-str 0 5 #x2C)
    (emit-lit 0 #x00010000) (emit-str 0 5 #x04) ; 1 block
    (emit-lit 0 #xE8C00C00) (emit-str 0 5 #x00) ; CBC-ENC (mode 5)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 #x08))
    (emit-ldr 3 10 #x04) (emit-str 3 10 #x04)
    (emit-str 3 11 #x34) (emit-chk-reg 3 #x00008000) ; IRQ9 #15
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x00) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x04) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x08) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x0C) (emit-chk-reg 2 exp-ct3)
    ;; CBC-DEC (mode 4, reload same IV)
    (emit-lit 0 aes-iv0) (emit-str 0 5 #x20)
    (emit-lit 0 aes-iv1) (emit-str 0 5 #x24)
    (emit-lit 0 aes-iv2) (emit-str 0 5 #x28)
    (emit-lit 0 aes-iv3) (emit-str 0 5 #x2C)
    (emit-lit 0 #x00010000) (emit-str 0 5 #x04)
    (emit-lit 0 #xE0C00C00) (emit-str 0 5 #x00) ; CBC-DEC (mode 4)
    (dotimes (i 4)
      (emit-ldr 2 9 (* i 4))
      (emit-str 2 5 #x08))
    (emit-ldr 3 10 #x04) (emit-str 3 10 #x04)
    (emit-str 3 11 #x38) (emit-chk-reg 3 #x00008000) ; IRQ9 #15
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x00) (emit-chk-reg 2 w0)
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x04) (emit-chk-reg 2 w1)
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x08) (emit-chk-reg 2 w2)
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x0C) (emit-chk-reg 2 w3)

    ;; 9e) SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21) over 64B BE words at fcram-dma (r6)
    (emit-lit 5 #x1000A000)
    (emit-mov 0 #x0D) (emit-str 0 5 #x00)   ; INIT | IRQ_EN | OUT_BE | MODE=0
    (emit-mov 7 16)
    (let ((sha-loop *emit-pc*))
      (declare (type u32 sha-loop))
      (emit-ldr-post 2 6 4)
      (emit-lsr-imm 1 2 24) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 16) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 8)  (emit-strb 1 5 #x80)
      (emit-strb 2 5 #x80)
      (emit-subs-imm 7 7 1)
      (emit-bne sha-loop))
    (emit-mov 0 #x0E) (emit-str 0 5 #x00)   ; FINAL -> IRQ9 #21
    (emit-ldr 3 10 #x04) (emit-str 3 10 #x04)
    (emit-str 3 11 #x3C) (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 5 #x04) (emit-str 2 11 #x40) (emit-chk-reg 2 2) ; SHA_BLKCNT == 2
    (emit-lit 7 sha-out)
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (emit-str 2 7 (* i 4))
      (emit-str 2 11 (+ #x44 (* i 4))))
    (emit-ldr 7 5 #x40) (emit-chk-reg 7 exp-h0) ; r7 = H0
    (emit-str 8 11 #x64)                    ; p9-log[0x64] = Process9 on-CPU diff (0)

    ;; Reply (0, ct0, H0) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x90)
    (emit-ldr 6 9 #x00)                     ; r6 = ct0
    (emit-str 8 4 #x08)
    (emit-str 6 4 #x08)
    (emit-str 7 4 #x08)
    (emit-lit 1 #xA0009000)                 ; IRQ_EN | GIC SPI #x50 | sync #x90
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x800))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #xC00))
      (error "ARM9 Process9 literal pool overflow"))

    ;; =========================================================================
    ;; 10) Boot all 5 CPUs live and run generous 16000-cycle lle-step budget
    ;; =========================================================================
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) a11-kern (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) a11-kern (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) a11-kern (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    (dotimes (_ 16000) (lle-step))

    ;; =========================================================================
    ;; 11) Verify Final 5-CPU Parked PCs, Modes, MMU/HIVECS, and Progress
    ;; =========================================================================
    (check-eq 1  (arm-pc *arm11-0*) a11-park0)
    (check-eq 2  (arm-pc *arm11-1*) a11-park-w)
    (check-eq 3  (arm-pc *arm11-2*) a11-park-w)
    (check-eq 4  (arm-pc *arm11-3*) a11-park-w)
    (check-eq 5  (arm-pc *arm9*)    a9-park)
    (check-eq 6  (logand (arm-cpsr *arm11-0*) #x1F) #x10)
    (check-eq 7  (logand (arm-cpsr *arm11-1*) #x1F) #x10)
    (check-eq 8  (logand (arm-cpsr *arm11-2*) #x1F) #x10)
    (check-eq 9  (logand (arm-cpsr *arm11-3*) #x1F) #x10)
    (check-eq 10 (logand (arm-cpsr *arm9*)    #x1F) #x13)
    (check-eq 11 (if (> (- *lle-insns* insns11-0) 400) 1 0) 1)
    (check-eq 12 (if (> (- *lle-arm9-insns* insns9-0) 400) 1 0) 1)

    ;; 12) Verify Stage 1: SharedMemoryBlock, OutputDebugString "CTR130GM", ResourceLimit, DupHdl, ClearEvent
    (check-eq 13 (lle-phys-read32 0 (+ kern-log #x00)) #x1E)
    (check-eq 14 (lle-phys-read32 0 (+ kern-log #x08)) #x1F)
    (check-eq 15 (lle-phys-read32 0 (+ kern-log #x0C)) shm-pte)
    (check-eq 16 (lle-phys-read32 0 (+ kern-log #x10)) #x20)
    (check-eq 17 (lle-phys-read32 0 (+ l2-usr (ash #x03 2))) 0)       ; L2 PTE unmapped == 0
    (check-eq 18 (lle-phys-read32 0 (+ shm-pa #x00)) msg-w0)
    (check-eq 19 (lle-phys-read32 0 (+ shm-pa #x04)) msg-w1)
    (check-eq 20 (lle-phys-read32 0 (+ shm-pa #x08)) msg-w2)
    (check-eq 21 (lle-phys-read32 0 (+ shm-pa #x0C)) msg-w3)
    (check-eq 22 (lle-phys-read32 0 (+ shm-tab #x04)) 0)              ; shm.valid == 0 (closed)
    (check-eq 23 (lle-phys-read32 0 (+ shm-tab #x10)) 0)              ; shm.mapped == 0
    (check-eq 24 (lle-phys-read32 0 (+ shm-tab #x1C)) 1)              ; shm.map_count == 1
    (check-eq 25 (lle-phys-read32 0 (+ shm-tab #x20)) 1)              ; shm.unmap_count == 1
    (check-eq 26 (lle-phys-read32 0 (+ shm-tab #x24)) 1)              ; shm.close_count == 1
    ;; OutputDebugString "CTR130GM" verbatim check
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x18)) #x3D)
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x1C)) 8)
    (check-eq 29 (lle-phys-read32 0 (+ dbg-buf  #x00)) dbg-w0)        ; "CTR1"
    (check-eq 30 (lle-phys-read32 0 (+ dbg-buf  #x04)) dbg-w1)        ; "30GM"
    ;; ResourceLimit & Ref-counted Event + ClearEvent + ERR_TIMEOUT
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x20)) #x38)
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x28)) 1)             ; rlim_limit_calls == 1
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x2C)) 2)             ; rlim_cur_calls == 2
    (check-eq 34 (lle-phys-read32 0 (+ rlim-tab #x2C)) 0)             ; cur[EVENT] == 0 after close
    (check-eq 35 (lle-phys-read32 0 (+ evt-obj  #x00)) 0)             ; evt.hdl0 == 0
    (check-eq 36 (lle-phys-read32 0 (+ evt-obj  #x04)) 0)             ; evt.hdl1 == 0
    (check-eq 37 (lle-phys-read32 0 (+ evt-obj  #x08)) 0)             ; evt.valid == 0
    (check-eq 38 (lle-phys-read32 0 (+ evt-obj  #x0C)) 0)             ; evt.refcount == 0
    (check-eq 39 (lle-phys-read32 0 (+ evt-obj  #x14)) 1)             ; evt.clear_count == 1
    (check-eq 40 (lle-phys-read32 0 (+ evt-obj  #x18)) 1)             ; evt.timeout_count == 1
    (check-eq 41 (lle-phys-read32 0 (+ evt-obj  #x1C)) 1)             ; evt.dup_count == 1
    (check-eq 42 (lle-phys-read32 0 (+ evt-obj  #x20)) 1)             ; evt.sgi4_count == 1
    (check-eq 43 (lle-phys-read32 0 (+ kern-log #x40)) evt-hdl1)      ; signaled via dup #x000E0002
    (check-eq 44 (lle-phys-read32 0 (+ kern-log #x54)) 4)             ; Core 1 Stage 1 SGI #4
    (check-eq 45 (lle-phys-read32 0 (+ kern-log #x58)) 4)             ; Core 2 Stage 1 SGI #4
    (check-eq 46 (lle-phys-read32 0 (+ kern-log #x5C)) 4)             ; Core 3 Stage 1 SGI #4

    ;; 13) Verify Stage 2: Port "gm3:", AcceptSession, AddressArbiter, QueryMemory, Introspection
    (check-eq 47 (lle-phys-read32 0 (+ port-obj #x04)) 0)             ; port.valid == 0 (closed)
    (check-eq 48 (lle-phys-read32 0 (+ port-obj #x0C)) 3)             ; port.conn_count == 3
    (check-eq 49 (lle-phys-read32 0 (+ port-obj #x10)) 0)             ; port.pending_count == 0
    (check-eq 50 (lle-phys-read32 0 (+ port-obj #x14)) 3)             ; port.accept_count == 3
    (check-eq 51 (lle-phys-read32 0 (+ port-obj #x18)) 1)             ; port.empty_accept_count == 1
    (check-eq 52 (lle-phys-read32 0 (+ port-obj #x1C)) #x0000000E)    ; port.conn_mask == bits 1..3
    (check-eq 53 (lle-phys-read32 0 (+ sess-tbl #x18)) 3)             ; sess_close_count == 3
    (check-eq 54 (lle-phys-read32 0 (+ arb-obj  #x04)) 0)             ; arb.valid == 0 (closed)
    (check-eq 55 (lle-phys-read32 0 (+ arb-obj  #x08)) 3)             ; arb.wait_count == 3
    (check-eq 56 (lle-phys-read32 0 (+ arb-obj  #x0C)) 3)             ; arb.wake_ack_count == 3
    (check-eq 57 (lle-phys-read32 0 (+ arb-obj  #x10)) 1)             ; arb.sig_count == 1
    (check-eq 58 (lle-phys-read32 0 (+ arb-obj  #x14)) 1)             ; arb.sgi4_count == 1
    (check-eq 59 (lle-phys-read32 0 (+ arb-obj  #x20)) 1)             ; arb_word == 1
    (check-eq 60 (lle-phys-read32 0 (+ kern-log #xA4)) 4)             ; Core 1 Stage 2 SGI #4
    (check-eq 61 (lle-phys-read32 0 (+ kern-log #xA8)) 4)             ; Core 2 Stage 2 SGI #4
    (check-eq 62 (lle-phys-read32 0 (+ kern-log #xAC)) 4)             ; Core 3 Stage 2 SGI #4
    (check-eq 63 (lle-phys-read32 0 (+ arb-work #x04)) #x0000000E)    ; done_mask == bits 1..3
    (check-eq 64 (lle-phys-read32 0 (+ arb-work #x08)) 3)             ; done_count == 3
    (check-eq 65 (lle-phys-read32 0 (+ arb-work #x0C)) 3)             ; qmem_count == 3
    (check-eq 66 (lle-phys-read32 0 (+ arb-work #x14)) 3)             ; cli_close_count == 3
    (check-eq 67 (lle-phys-read32 0 (+ arb-work #x10)) 12)            ; total_close_count == 12
    (check-eq 68 (lle-phys-read32 0 (+ sys-tbl  #x10)) 3)             ; sysinfo_calls == 3
    (check-eq 69 (lle-phys-read32 0 (+ sys-tbl  #x14)) 2)             ; procinfo_calls == 2
    (check-eq 70 (lle-phys-read32 0 (+ sys-tbl  #x18)) 6)             ; threadinfo_calls == 6
    (check-eq 71 (lle-phys-read32 0 (+ sys-tbl  #x1C)) 2)             ; inv_type_count == 2

    ;; 14) Verify Core 0 & Cores 1..3 Userland Telemetry
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x0C)) shm-handle)
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x10)) rlim-handle)
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x14)) evt-hdl0)
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x18)) evt-hdl1)
    (check-eq 76 (lle-phys-read32 0 (+ user-log #x1C)) err-timeout)
    (check-eq 77 (lle-phys-read32 0 (+ user-log #x20)) port-hdl)
    (check-eq 78 (lle-phys-read32 0 (+ user-log #x24)) arb-hdl)
    (check-eq 79 (lle-phys-read32 0 (+ user-log #x34)) err-not-found)
    (check-eq 80 (lle-phys-read32 0 (+ user-log #x38)) exp-ct0)
    (check-eq 81 (lle-phys-read32 0 (+ user-log #x3C)) exp-h0)
    (check-eq 82 (lle-phys-read32 0 (+ user-log #x40)) #x10)
    (check-eq 83 (lle-phys-read32 0 (+ user-log #x44)) 0)             ; Core 0 on-CPU diff == 0
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (ehdl (+ cli-hdl-base c))
             (base (+ 84 (* i 9))))
        (declare (type u32 c ul etls ehdl base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1) (lle-phys-read32 0 (+ ul #x10)) 1)       ; Stage 1 evt.signaled == 1
        (check-eq (+ base 2) (lle-phys-read32 0 (+ ul #x14)) ehdl)    ; ConnectToPort handle
        (check-eq (+ base 3) (lle-phys-read32 0 (+ ul #x18)) shm-va)  ; QueryMemory base
        (check-eq (+ base 4) (lle-phys-read32 0 (+ ul #x1C)) #x1000)  ; QueryMemory size
        (check-eq (+ base 5) (lle-phys-read32 0 (+ ul #x20)) 3)       ; QueryMemory perm == 3 RW
        (check-eq (+ base 6) (lle-phys-read32 0 (+ ul #x24)) etls)    ; GetThreadInfo TLS
        (check-eq (+ base 7) (lle-phys-read32 0 (+ ul #x30)) 1)       ; arb_word == 1
        (check-eq (+ base 8) (lle-phys-read32 0 (+ ul #x38)) 0)))     ; worker on-CPU diff == 0

    ;; 15) Verify Stage 3: ARM9 Process9 Chained Hardware Pipeline (TMIO0 -> NDMA0 -> AES-CBC -> SHA-256)
    (check-eq 111 (lle-phys-read32 0 (+ kern-log #x60)) #x50)         ; Core 0 GIC SPI #x50
    (check-eq 112 (lle-phys-read32 0 (+ kern-log #x64)) #x90)         ; PXI_SYNC11 byte #x90
    (check-eq 113 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)     ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 114 (lle-phys-read32 1 (+ p9-log #x04)) #x000000C0)     ; PXI_SYNC9 byte #xC0
    (check-eq 115 (lle-phys-read32 1 (+ p9-log #x1C)) 0)              ; TMIO0 CMD25 blkcnt == 0
    (check-eq 116 (lle-phys-read32 1 (+ p9-log #x20)) #x00010000)     ; TMIO0 CMD25 IRQ9 #16
    (check-eq 117 (lle-phys-read32 1 (+ p9-log #x24)) 0)              ; TMIO0 CMD18 blkcnt == 0
    (check-eq 118 (lle-phys-read32 1 (+ p9-log #x28)) #x00010000)     ; TMIO0 CMD18 IRQ9 #16
    (check-eq 119 (lle-phys-read32 1 (+ p9-log #x2C)) #x00000001)     ; NDMA0 IRQ9 #0
    (check-eq 120 (lle-phys-read32 1 (+ p9-log #x30)) #x50000000)     ; NDMA0_CNT cleared
    (check-eq 121 (lle-phys-read32 1 (+ p9-log #x34)) #x00008000)     ; AES CBC-ENC IRQ9 #15
    (check-eq 122 (lle-phys-read32 1 (+ p9-log #x38)) #x00008000)     ; AES CBC-DEC IRQ9 #15
    (check-eq 123 (lle-phys-read32 1 (+ p9-log #x3C)) #x00200000)     ; SHA-256 IRQ9 #21
    (check-eq 124 (lle-phys-read32 1 (+ p9-log #x40)) 2)              ; SHA_BLKCNT == 2
    (check-eq 125 (lle-phys-read32 1 (+ p9-log #x64)) 0)              ; Process9 on-CPU diff == 0
    ;; Verify NDMA0 64B copy + AES-128-CBC ct0..ct3 + dec0..dec3 == w0..w3 + SHA-256 H0..H7
    (check-eq 126 (lle-phys-read32 0 (+ fcram-dma #x00)) w0)
    (check-eq 127 (lle-phys-read32 0 (+ fcram-dma #x3C)) w15)
    (check-eq 128 (lle-phys-read32 0 (+ fcram-ct  #x00)) exp-ct0)
    (check-eq 129 (lle-phys-read32 0 (+ fcram-ct  #x04)) exp-ct1)
    (check-eq 130 (lle-phys-read32 0 (+ fcram-ct  #x08)) exp-ct2)
    (check-eq 131 (lle-phys-read32 0 (+ fcram-ct  #x0C)) exp-ct3)
    (check-eq 132 (lle-phys-read32 0 (+ fcram-dec #x00)) w0)
    (check-eq 133 (lle-phys-read32 0 (+ fcram-dec #x04)) w1)
    (check-eq 134 (lle-phys-read32 0 (+ fcram-dec #x08)) w2)
    (check-eq 135 (lle-phys-read32 0 (+ fcram-dec #x0C)) w3)
    (check-eq 136 (lle-phys-read32 0 (+ sha-out   #x00)) exp-h0)
    (check-eq 137 (lle-phys-read32 0 (+ sha-out   #x04)) exp-h1)
    (check-eq 138 (lle-phys-read32 0 (+ sha-out   #x08)) exp-h2)
    (check-eq 139 (lle-phys-read32 0 (+ sha-out   #x0C)) exp-h3)
    (check-eq 140 (lle-phys-read32 0 (+ sha-out   #x10)) exp-h4)
    (check-eq 141 (lle-phys-read32 0 (+ sha-out   #x14)) exp-h5)
    (check-eq 142 (lle-phys-read32 0 (+ sha-out   #x18)) exp-h6)
    (check-eq 143 (lle-phys-read32 0 (+ sha-out   #x1C)) exp-h7)

    ;; 16) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 144 *lle-fault* 0)
    (check-eq 145 (arm-irq-line *arm11-0*) 0)
    (check-eq 146 (arm-irq-line *arm11-1*) 0)
    (check-eq 147 (arm-irq-line *arm11-2*) 0)
    (check-eq 148 (arm-irq-line *arm11-3*) 0)
    (check-eq 149 (arm-irq-line *arm9*)    0)
    (check-eq 150 (lle-phys-read32 1 #x10001004) 0)                   ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 151 c) (lle-phys-read32 0 #x17E0010C) 1023))       ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 155 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-storage-mem-crypto-grand-milestone-batch130)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_storage_mem_crypto_grand_milestone_batch130 failed"))
  (say 0 "ctr_lle_live_native_firm_storage_mem_crypto_grand_milestone_batch130: PASS")
  nil)

(main)
