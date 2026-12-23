;;;; Phase 2 3DS (CTR) LLE — Grand Milestone Batch 125
;;;; Unified NATIVE_FIRM Quad-ARM11 OS Kernel & Process9 Crypto Suite
;;;;
;;;; Unifies Batches 121, 122, 123, and 124 into one single live 5-CPU execution
;;;; (Quad-ARM11 MPCore + ARM946E-S Process9) proving end-to-end:
;;;;   - Stage 1 (CRO W^X XN PABT Recovery -> Process9 SHA-256 -> RO+X Live BLX):
;;;;     Core 0 maps VA #x00102000 -> PA #x20014000 RW + XN=1 (#x20014033), writes
;;;;     a live 3-instruction ARM CRO function ("CRO5"), traps HIVECS PABT (IFSR=#xF),
;;;;     recovers cleanly to User mode #x10, sends CRO PA over PXI11->9 to ARM9
;;;;     Process9 for hardware SHA-256 (#x1000A000, IRQ9 #21), re-protects RO + X
;;;;     (#x20014022) via SVC #0x01 ControlMemory + TLBIALL/ICIALLU, and executes
;;;;     BLX #x00102000 live -> #x0000125C!
;;;;   - Stage 2 (Quad-ARM11 Userland IPC Server SVC #0x4F ReplyAndReceive + 3 Clients
;;;;     SVC #0x32 + Process9 AES-128-CTR):
;;;;     Core 0 registers port "fs:U" (SVC #0x71), serves Cores 1..3 via SVC #0x4F
;;;;     ReplyAndReceive (GIC SGI #3), forwarding each client's 16-byte plaintext
;;;;     block to ARM9 Process9 for hardware AES-128-CTR (#x10009000, slot #x11,
;;;;     IRQ9 #15) over PXI; clients verify Python-verified ciphertext words, close
;;;;     handles via SVC #0x23 CloseHandle, and verify post-close ERR_INVALID_HANDLE.
;;;;   - Stage 3 (Kernel Mutex + Semaphore + PTimer Kernel Timer + GetSystemTick):
;;;;     Core 0 creates Kernel Mutex (SVC #0x13), Semaphore (SVC #0x15, max=3), and
;;;;     PTimer-backed Kernel Timer (SVC #0x1A/#0x1B firing real GIC PPI #x1D +
;;;;     SVC #0x1C cancel/ERR_TIMEOUT); Cores 1..3 block on Semaphore, wake via
;;;;     SVC #0x16 ReleaseSemaphore(3) (GIC SGI #4), acquire/release Kernel Mutex
;;;;     (SVC #0x24/#0x14, GIC SGI #5 on contention), log strictly monotonic
;;;;     SVC #0x2A GetSystemTick values, and signal completion.
;;;;   - Clean Final Hardware State:
;;;;     All 4 ARM11 cores parked in User mode #x10, ARM9 parked in SVC mode #x13,
;;;;     *lle-fault* == 0, arm-irq-line == 0 on all 5 CPUs, IRQ9_IF == 0,
;;;;     GICC_IAR == 1023 on all 4 ARM11 cores, *lle-unmapped* == u0.

(in-package :sys.ctr.lle)

(defvar *fail* 0)
(declaim (type u32 *fail*))

(defvar *emit-pc* 0)
(defvar *emit-lit* 0)
(defvar *emit-arm9* 0)
(declaim (type u32 *emit-pc* *emit-lit* *emit-arm9*))

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (format t "FAIL #~D: got=#x~8,'0X exp=#x~8,'0X~%" id got exp)
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-core-id (id core)
  (declare (type u32 id) (type u8 core))
  (let ((old-m *bus-master*))
    (declare (type u32 old-m))
    (setq *bus-master* (arm11-core-master core))
    (lle-phys-write32 0 #x17E01000 1)
    (lle-phys-write32 0 #x17E00100 1)
    (lle-phys-write32 0 #x17E00104 #xFF)
    (let* ((reg (ash id -5))
           (bit (logand id 31))
           (off (+ #x100 (ash reg 2)))
           (cur (lle-phys-read32 0 (+ #x17E01000 off))))
      (declare (type u32 reg bit off cur))
      (lle-phys-write32 0 (+ #x17E01000 off) (logior cur (ash 1 bit))))
    (when (>= id 32)
      (let* ((t-off (+ #x800 (logand id #xFFFFFFFC)))
             (t-sh  (* (logand id 3) 8))
             (t-cur (lle-phys-read32 0 (+ #x17E01000 t-off))))
        (declare (type u32 t-off t-sh t-cur))
        (lle-phys-write32 0 (+ #x17E01000 t-off) (logior t-cur (ash (ash 1 core) t-sh)))))
    (setq *bus-master* old-m))
  nil)

;;; ---- A32 Emitters --------------------------------------------------------

(defun emit-w (word)
  (declare (type u32 word))
  (lle-phys-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((lit *emit-lit*))
    (declare (type u32 lit))
    (lle-phys-write32 *emit-arm9* lit val)
    (setq *emit-lit* (+ lit 4))
    (let ((off (- lit (+ *emit-pc* 8))))
      (declare (type i32 off))
      (when (or (< off 0) (> off 4095))
        (error "emit-lit offset out of range"))
      (emit-w (logior #xE59F0000 (ash rd 12) (logand off #xFFF)))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash rd 12) (logand imm8 #xFF)))
  nil)

(defun emit-mov-reg (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE1A00000 (ash rd 12) rm))
  nil)

(defun emit-lsl-imm (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00000 (ash rd 12) (ash (logand sh 31) 7) rm))
  nil)

(defun emit-lsr-imm (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00020 (ash rd 12) (ash (logand sh 31) 7) rm))
  nil)

(defun emit-lsl-reg (rd rm rs)
  (declare (type u32 rd rm rs))
  (emit-w (logior #xE1A00010 (ash rd 12) (ash rs 8) rm))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))
  nil)

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-adds-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0900000 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-adc-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2A00000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE0800000 (ash rn 16) (ash rd 12) (ash (logand sh 31) 7) rm))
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

(defun emit-orr-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE3800000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))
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

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
  nil)

(defun emit-str-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7800100 (ash rn 16) (ash rd 12) rm))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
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
  (let* ((diff (logand (- target (+ *emit-pc* 8)) #xFFFFFFFF))
         (imm24 (logand (ash diff -2) #xFFFFFF)))
    (declare (type u32 diff imm24))
    (emit-w (logior (ash cond-hi 28) #x0A000000 imm24)))
  nil)

(defun emit-b   (target) (declare (type u32 target)) (emit-branch #xE target) nil)
(defun emit-beq (target) (declare (type u32 target)) (emit-branch #x0 target) nil)
(defun emit-bne (target) (declare (type u32 target)) (emit-branch #x1 target) nil)
(defun emit-bcc (target) (declare (type u32 target)) (emit-branch #x3 target) nil)

(defun emit-bx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF10 rm))
  nil)

(defun emit-blx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF30 rm))
  nil)

(defun emit-swi (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #xFFFFFF)))
  nil)

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash rd 12)))
  nil)

(defun emit-mrs-spsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE14F0000 (ash rd 12)))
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
  (emit-w (logior #xEE000F10 (ash crn 16) (ash rd 12) (ash op2 5) crm))
  nil)

(defun emit-mrc-p15 (rd crn crm op2)
  (declare (type u32 rd crn crm op2))
  (emit-w (logior #xEE100F10 (ash crn 16) (ash rd 12) (ash op2 5) crm))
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

;; Note: clobbers r0 and r1; accumulates mismatches into r8.
(defun emit-chk-reg (reg exp-val)
  (declare (type u32 reg exp-val))
  (emit-lit 0 exp-val)
  (emit-eor 1 reg 0)
  (emit-orr 8 8 1)
  nil)

;;; ---- Main Grand Milestone Batch 125 Live Execution Test ------------------

(defun test-live-native-firm-kernel-ipc-sync-grand-milestone-batch125 ()
  (lle-reset)
  (let ((u0              *lle-unmapped*)
        (insns11-0       *lle-insns*)
        (insns9-0        *lle-arm9-insns*)
        ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
        (ttbr0           #x20000000)
        (l2-vec          #x20008000)        ; Shared HIVECS L2 table (2x 4 KiB pages)
        (l2-a            #x20009000)        ; L2 table for VA #x00100000..#x001FFFFF
        ;; FCRAM crypto output & CRO backing page
        (sha-out         #x2000B300)        ; 8-word SHA-256 digest H0..H7 from Process9
        (aes-out         #x2000B400)        ; 3 clients x 16B AES-128-CTR ciphertext
        (cro-pa          #x20014000)        ; PA backing VA #x00102000
        (cro-va          #x00102000)        ; Starts RW + XN=1 (#x33) -> RO + X (#x22)
        (ctx-a           #x00010001)        ; CONTEXTIDR: PROCID=#x000100, ASID=1
        ;; Stage 1: Dynamically written 3-instruction ARM CRO function + tag "CRO5"
        (cro-insn0       #xE0800001)        ; ADD r0, r0, r1
        (cro-insn1       #xE2200079)        ; EOR r0, r0, #0x79
        (cro-insn2       #xE12FFF1E)        ; BX  lr
        (cro-tag         #x354F5243)        ; "CRO5"
        (cro-arg0        #x00001200)
        (cro-arg1        #x00000025)
        (cro-exp         #x0000125C)        ; (#x1200 + #x25) ^ #x79 = #x125C
        ;; Python-verified SHA-256 of 64-byte CRO page at PA #x20014000:
        ;;   <4I (0xE0800001, 0xE2200079, 0xE12FFF1E, 0x354F5243) + 48 zero bytes
        (sha-h0          #xEB3FA8E3)
        (sha-h1          #x35F20D73)
        (sha-h2          #x1DAB2040)
        (sha-h3          #xB488CDAD)
        (sha-h4          #xD829CC4F)
        (sha-h5          #xAF2EA185)
        (sha-h6          #x472FECDC)
        (sha-h7          #x9C1AEC9A)
        ;; Stage 2: IPC Port/Session + NIST FIPS-197 AES-128-CTR constants
        (port-fsu        #x553A7366)        ; "fs:U" (LE ASCII)
        (port-bad        #x3A646162)        ; "bad:" (LE ASCII)
        (srv-port-h      #x00020001)        ; SVC #0x71 CreatePort handle
        (pxi-sha-h       #x00030008)        ; Core 0 -> Process9 SHA-256 PXI handle
        (pxi-aes-h       #x00030009)        ; Core 0 -> Process9 AES-128-CTR PXI handle
        ;; Stage 3: Mutex / Semaphore / Timer handles & error codes
        (mtx-handle      #x00030001)        ; SVC #0x13 CreateMutex
        (sem-handle      #x00050001)        ; SVC #0x15 CreateSemaphore
        (tmr-handle      #x00060001)        ; SVC #0x1A CreateTimer
        (err-not-found   #xD88007FA)        ; ERR_NOT_FOUND
        (err-inv-handle  #xD8E007F7)        ; ERR_INVALID_HANDLE
        (err-out-range   #xE0E01BF5)        ; ERR_OUT_OF_RANGE
        (err-timeout     #x09401BFE)        ; ERR_TIMEOUT
        ;; Distinct client request words & AES-128-CTR key/nonce/ciphertexts
        (req-w1          #x1111C101)
        (req-w2          #x2222C202)
        (req-w3          #x3333C303)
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
        ;;     IV = (F0F1F2F3, F4F5F6F7, F8F9FAFB, FCFD0000 | c)
        ;;     PT = (req_w[c], 33445300 | c, 46535500 | c, B1250000 | c)
        (ct1-0           #xC324D217)
        (ct1-1           #x184683F6)
        (ct1-2           #x6C10F7FF)
        (ct1-3           #xFB7A97AA)
        (ct2-0           #x63CB9939)
        (ct2-1           #x83E6BBDF)
        (ct2-2           #x012A54E6)
        (ct2-3           #x4D8D94C2)
        (ct3-0           #x02E70156)
        (ct3-1           #x890642ED)
        (ct3-2           #xFA6CB121)
        (ct3-3           #xE55DCBFE)
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern        #x1FF80000)        ; Shared Quad-ARM11 NATIVE_FIRM kernel init
        (tls-base        #x1FF81000)        ; Per-core TPIDRURO TLS (#x100B x 4)
        (user-sp0        #x1FF81400)        ; Per-core SP_usr (+ (core+1)*#x100)
        (a11-user        #x1FF82000)        ; Shared Quad-ARM11 userland (Core 0 + Cores 1..3)
        (kern-log        #x1FF83000)        ; Kernel SVC + PABT telemetry log (512B)
        (port-tab        #x1FF83200)        ; Port & session counters
        (sess-tab        #x1FF83300)        ; Per-core client session table (4 x 16B)
        (ipc-box         #x1FF83400)        ; Kernel IPC mailbox (SVC #0x32 <-> SVC #0x4F)
        (mtx-tab         #x1FF83500)        ; Kernel Mutex object table
        (sem-tab         #x1FF83600)        ; Kernel Semaphore object table
        (tmr-tab         #x1FF83700)        ; Kernel Timer object table
        (tick-tab        #x1FF83800)        ; Shared 64-bit monotonic tick state
        (shared          #x1FF83900)        ; Shared mutex crit_cnt/crit_sum/done_mask
        (user-log        #x1FF83A00)        ; Per-core userland telemetry (#x80B x 4)
        (svc-sp0         #x1FFF0800)        ; Per-core SP_svc (+ (core+1)*#x200)
        (abt-sp0         #x1FFF1800)        ; Core 0 SP_abt
        (hivecs-pa       #x1FFF4000)        ; PA backing HIVECS VA #xFFFF0000..#xFFFF1FFF (AP=1)
        ;; ARM946E-S Process9 layout
        (p9-entry        #x08000000)        ; Process9 SHA-256 + AES-128-CTR service
        (p9-log          #x08001000)        ; Process9 telemetry log
        ;; Assembly-time trackers
        (pabt-ret-pc     0)
        (a11-park0       0)
        (a11-park-c      0)
        (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec l2-a sha-out aes-out cro-pa cro-va ctx-a
                   cro-insn0 cro-insn1 cro-insn2 cro-tag cro-arg0 cro-arg1 cro-exp
                   sha-h0 sha-h1 sha-h2 sha-h3 sha-h4 sha-h5 sha-h6 sha-h7
                   port-fsu port-bad srv-port-h pxi-sha-h pxi-aes-h
                   mtx-handle sem-handle tmr-handle
                   err-not-found err-inv-handle err-out-range err-timeout
                   req-w1 req-w2 req-w3
                   aes-k0 aes-k1 aes-k2 aes-k3 aes-iv0 aes-iv1 aes-iv2 aes-iv3-base
                   ct1-0 ct1-1 ct1-2 ct1-3 ct2-0 ct2-1 ct2-2 ct2-3 ct3-0 ct3-1 ct3-2 ct3-3
                   a11-kern tls-base user-sp0 a11-user kern-log port-tab sess-tab
                   ipc-box mtx-tab sem-tab tmr-tab tick-tab shared user-log
                   svc-sp0 abt-sp0 hivecs-pa p9-entry p9-log
                   pabt-ret-pc a11-park0 a11-park-c a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: PPI #x1D (PTimer), SPI #x50 (PXI_SYNC9), SGI #3 (IPC ReplyAndReceive)
    ;;    - Cores 1..3: SGI #4 (ReleaseSemaphore), SGI #5 (ReleaseMutex)
    (gic-enable-core-id #x1D 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 3 0)
    (gic-enable-core-id 4 1)
    (gic-enable-core-id 4 2)
    (gic-enable-core-id 4 3)
    (gic-enable-core-id 5 1)
    (gic-enable-core-id 5 2)
    (gic-enable-core-id 5 3)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11, #15 = AES, #21 = SHA1) & PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, CRO backing page, crypto buffers, TLS, kernel tables, and logs
    (lle-zero-range ttbr0 #xC000)
    (lle-zero-range cro-pa #x1000)
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))
    (dotimes (i 16)
      (lle-phys-write32 0 (+ port-tab (* i 4)) 0)
      (lle-phys-write32 0 (+ sess-tab (* i 4)) 0)
      (lle-phys-write32 0 (+ ipc-box  (* i 4)) 0)
      (lle-phys-write32 0 (+ mtx-tab  (* i 4)) 0)
      (lle-phys-write32 0 (+ sem-tab  (* i 4)) 0)
      (lle-phys-write32 0 (+ tmr-tab  (* i 4)) 0)
      (lle-phys-write32 0 (+ tick-tab (* i 4)) 0)
      (lle-phys-write32 0 (+ shared   (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 1 (+ p9-log (* i 4)) 0))
    ;; Seed initial 64-bit tick near 32-bit wrap (#xFFFFFF00) to prove 64-bit carry!
    (lle-phys-write32 0 (+ tick-tab #x04) #xFFFFFF00)
    (lle-phys-write32 0 (+ tick-tab #x08) 0)

    ;; 4) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC/PTimer): AP=1 Kernel-only Sections
    ;;    - #xFFF -> l2-vec: #xF0 -> hivecs-pa (#x1FFF4000), #xF1 -> hivecs-pa+#x1000 (#x1FFF5000)
    ;;    - #x001 -> l2-a:   #x02 -> cro-pa (#x20014000 | #x33 = AP=3 RW + XN=1)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #x001 2)) (logior l2-a 1))

    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))
    (lle-phys-write32 0 (+ l2-vec (ash #xF1 2)) (logior (+ hivecs-pa #x1000) #x12))
    (lle-phys-write32 0 (+ l2-a   (ash #x02 2)) (logior cro-pa #x33))

    ;; 5) Assemble NATIVE_FIRM ARM11 2-Page HIVECS (PA #x1FFF4000..#x1FFF5FFF)
    ;;    Page 0 literal pool at +0x0D00..+0x0FFF
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #x0D00))
    (setq *emit-pc* (+ hivecs-pa #x08)) (emit-b (+ hivecs-pa #x0100)) ; SVC  -> +0x0100
    (setq *emit-pc* (+ hivecs-pa #x0C)) (emit-b (+ hivecs-pa #x0040)) ; PABT -> +0x0040

    ;; 5a) PABT Handler at +0x0040 (Stage 1 W^X XN=1 trap & clean Userland recovery):
    (setq *emit-pc* (+ hivecs-pa #x0040))
    (emit-w #xE92D003F)                     ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 1)                  ; r0 = IFSR (#x0000000F Page Perm Fault)
    (emit-sub-imm 1 14 4)                   ; r1 = faulting VA (LR_abt - 4 = #x00102000)
    (emit-mrs-spsr 2)                       ; r2 = SPSR_abt (#x000000D0)
    (emit-lit 3 kern-log)
    (emit-ldr 4 3 #x18)
    (emit-add-imm 4 4 1)
    (emit-str 4 3 #x18)                     ; kern-log[0x18] = pabt_count (1)
    (emit-str 0 3 #x1C)                     ; kern-log[0x1C] = IFSR (#x0000000F)
    (emit-str 1 3 #x20)                     ; kern-log[0x20] = faulting VA (#x00102000)
    (emit-str 2 3 #x24)                     ; kern-log[0x24] = SPSR_abt (#x000000D0)
    (emit-str 14 3 #x28)                    ; kern-log[0x28] = LR_abt (#x00102004)
    (emit-mrs-cpsr 4)
    (emit-and-imm 4 4 #x1F)
    (emit-str 4 3 #x2C)                     ; kern-log[0x2C] = #x17 (Abort mode)
    ;; Read LR_usr via System mode (#xDF) without disturbing SPSR_abt
    (emit-msr-cpsr-c #xDF)
    (emit-mov-reg 4 14)                     ; r4 = LR_usr (post-BLX return PC)
    (emit-msr-cpsr-c #xD7)                  ; back to Abort mode
    (emit-str 4 3 #x30)                     ; kern-log[0x30] = LR_usr (pabt-ret-pc)
    (emit-mov-reg 14 4)                     ; LR_abt = LR_usr
    (emit-w #xE8BD003F)                     ; LDMFD sp!, {r0-r5}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr -> User mode #x10 at pabt-ret-pc
    (when (> *emit-pc* (+ hivecs-pa #x0100))
      (error "PABT handler overflow"))

    ;; 5b) Unified SVC Dispatcher at +0x0100:
    ;;     Preserves r4-r11, lr; r0-r3 pass args in / return values out.
    (setq *emit-pc* (+ hivecs-pa #x0100))
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    ;; Page 0 SVCs (Stage 1 + Stage 2)
    (emit-cmp-imm 4 #x01) (emit-beq (+ hivecs-pa #x0220)) ; ControlMemory
    (emit-cmp-imm 4 #x71) (emit-beq (+ hivecs-pa #x0320)) ; CreatePort
    (emit-cmp-imm 4 #x2D) (emit-beq (+ hivecs-pa #x03C0)) ; ConnectToPort
    (emit-cmp-imm 4 #x32) (emit-beq (+ hivecs-pa #x0500)) ; SendSyncRequest
    (emit-cmp-imm 4 #x4F) (emit-beq (+ hivecs-pa #x0800)) ; ReplyAndReceive
    ;; Page 1 SVCs (Stage 3 + CloseHandle)
    (emit-cmp-imm 4 #x13) (emit-beq (+ hivecs-pa #x1000)) ; CreateMutex
    (emit-cmp-imm 4 #x14) (emit-beq (+ hivecs-pa #x10A0)) ; ReleaseMutex
    (emit-cmp-imm 4 #x15) (emit-beq (+ hivecs-pa #x1200)) ; CreateSemaphore
    (emit-cmp-imm 4 #x16) (emit-beq (+ hivecs-pa #x12A0)) ; ReleaseSemaphore
    (emit-cmp-imm 4 #x1A) (emit-beq (+ hivecs-pa #x1440)) ; CreateTimer
    (emit-cmp-imm 4 #x1B) (emit-beq (+ hivecs-pa #x14E0)) ; SetTimer
    (emit-cmp-imm 4 #x1C) (emit-beq (+ hivecs-pa #x15E0)) ; CancelTimer
    (emit-cmp-imm 4 #x24) (emit-beq (+ hivecs-pa #x16C0)) ; WaitSynchronization1
    (emit-cmp-imm 4 #x2A) (emit-beq (+ hivecs-pa #x1A60)) ; GetSystemTick
    (emit-cmp-imm 4 #x23) (emit-beq (+ hivecs-pa #x1B40)) ; CloseHandle
    (emit-mov 0 1)                          ; unknown SVC -> 1
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0220))
      (error "SVC dispatcher overflow"))

    ;; 5c) SVC #0x01 (ControlMemory OP_PROT=4: RW+XN -> RO+X) at +0x0220:
    ;;     r0 = op (4), r1 = VA (#x00102000), r3 = perm (#x05 R|X)
    (setq *emit-pc* (+ hivecs-pa #x0220))
    (emit-ldr 6 11 #x00)
    (emit-add-imm 6 6 1)
    (emit-str 6 11 #x00)                    ; kern-log[0x00] = svc01_count (1)
    (emit-mrs-spsr 6)
    (emit-and-imm 6 6 #x1F)
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = SPSR_svc mode (#x10)
    (emit-mrs-cpsr 6)
    (emit-and-imm 6 6 #x1F)
    (emit-str 6 11 #x08)                    ; kern-log[0x08] = CPSR mode (#x13)
    (emit-mrc-p15 6 13 0 1)                 ; CONTEXTIDR (#x00010001)
    (emit-str 6 11 #x0C)                    ; kern-log[0x0C] = CONTEXTIDR
    ;; Compute &l2-a[(VA >> 12) & #xFF] into r8
    (emit-lsr-imm 6 1 12)
    (emit-and-imm 6 6 #xFF)
    (emit-lit 8 l2-a)
    (emit-add-lsl 8 8 6 2)                  ; r8 = &l2-a[2]
    (emit-ldr 6 8 0)                        ; old PTE (#x20014033)
    (emit-str 6 11 #x10)                    ; kern-log[0x10] = pre-prot PTE
    (emit-lit 7 #xFFFFF000)
    (emit-and-reg 6 6 7)
    (emit-orr-imm 6 6 #x22)                 ; PA | #x22 (AP=2 User-RO + XN=0 Executable)
    (emit-str 6 8 0)                        ; patch l2-a[2] -> #x20014022
    (emit-str 6 11 #x14)                    ; kern-log[0x14] = post-prot PTE
    ;; TLBIALL + ICIALLU + DSB + ISB
    (emit-mov 6 0)
    (emit-mcr-p15 6 8 7 0)                  ; TLBIALL
    (emit-mcr-p15 6 7 5 0)                  ; ICIALLU
    (emit-mcr-p15 6 7 10 4)                 ; DSB
    (emit-mcr-p15 6 7 5 4)                  ; ISB
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0320))
      (error "SVC #0x01 handler overflow"))

    ;; 5d) SVC #0x71 (CreatePort "fs:U") at +0x0320:
    (setq *emit-pc* (+ hivecs-pa #x0320))
    (emit-ldr 2 0 0)                        ; r2 = "fs:U" (#x553A7366)
    (emit-lit 8 port-tab)
    (emit-str 2 8 #x00)                     ; port-tab[0x00] = "fs:U"
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; port-tab[0x04] = 1 (port_ready)
    (emit-dmb-reg 3)
    (emit-str 4 11 #x40)                    ; kern-log[0x40] = #x71
    (emit-str 2 11 #x44)                    ; kern-log[0x44] = "fs:U"
    (emit-lit 1 srv-port-h)                 ; r1 = #x00020001
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x03C0))
      (error "SVC #0x71 handler overflow"))

    ;; 5e) SVC #0x2D (ConnectToPort) at +0x03C0:
    (setq *emit-pc* (+ hivecs-pa #x03C0))
    (emit-ldr 2 1 0)                        ; port_name[0..3]
    (emit-ldr 3 1 4)                        ; port_name[4..7]
    (emit-lit 8 port-tab)
    (emit-ldr 6 8 #x04)                     ; port_ready == 1?
    (emit-cmp-imm 6 1)
    (emit-bne (+ hivecs-pa #x04A0))
    (emit-ldr 6 8 #x00)                     ; registered port name ("fs:U")
    (emit-cmp-reg 2 6)
    (emit-bne (+ hivecs-pa #x04A0))
    (emit-cmp-imm 3 0)
    (emit-bne (+ hivecs-pa #x04A0))
    ;; Allocate unique session handle #x00010000 + core_id
    (emit-lit 6 #x00010000)
    (emit-add-reg 6 6 9)
    (emit-lit 7 sess-tab)
    (emit-add-lsl 7 7 9 4)                  ; sess-tab + core_id * #x10
    (emit-str 6 7 #x00)                     ; sess.handle
    (emit-mov 3 1)
    (emit-str 3 7 #x04)                     ; sess.state = 1 (open)
    (emit-str 2 7 #x08)                     ; sess.port  = "fs:U"
    (emit-add-imm 7 8 #x14)                 ; &port-tab[0x14] (connect_count)
    (let ((c-inc *emit-pc*))
      (declare (type u32 c-inc))
      (emit-ldrex 2 7)
      (emit-add-imm 2 2 1)
      (emit-strex 3 2 7)
      (emit-cmp-imm 3 0)
      (emit-bne c-inc))
    (emit-add-imm 7 11 #x60)
    (emit-str-idx4 6 7 9)                   ; kern-log[0x60 + core*4] = handle
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x04A0))
      (error "SVC #0x2D match path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x04A0))
    (emit-add-imm 7 8 #x18)                 ; &port-tab[0x18] (neg_connect_count)
    (let ((nc-inc *emit-pc*))
      (declare (type u32 nc-inc))
      (emit-ldrex 2 7)
      (emit-add-imm 2 2 1)
      (emit-strex 3 2 7)
      (emit-cmp-imm 3 0)
      (emit-bne nc-inc))
    (emit-lit 0 err-not-found)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0500))
      (error "SVC #0x2D handler overflow"))

    ;; 5f) SVC #0x32 (SendSyncRequest) at +0x0500:
    ;;     - pxi-sha-h (#x00030008): Core 0 -> Process9 SHA-256 (Stage 1)
    ;;     - pxi-aes-h (#x00030009): Core 0 -> Process9 AES-128-CTR (Stage 2)
    ;;     - open client session:    Cores 1..3 -> Core 0 ReplyAndReceive (GIC SGI #3)
    ;;     - else:                   ERR_INVALID_HANDLE (#xD8E007F7)
    (setq *emit-pc* (+ hivecs-pa #x0500))
    (emit-lit 6 pxi-sha-h)
    (emit-cmp-reg 0 6)
    (emit-beq (+ hivecs-pa #x0660))
    (emit-lit 6 pxi-aes-h)
    (emit-cmp-reg 0 6)
    (emit-beq (+ hivecs-pa #x0700))
    ;; Client session path: validate sess-tab[core]
    (emit-lit 7 sess-tab)
    (emit-add-lsl 7 7 9 4)
    (emit-ldr 2 7 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x07A0))
    (emit-ldr 3 7 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x07A0))
    ;; Acquire ipc_lock at [ipc-box + #x00]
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
    ;; Wait until Core 0 is waiting in SVC #0x4F (srv_ready == 1)
    (let ((wait-srv *emit-pc*))
      (declare (type u32 wait-srv))
      (emit-ldr 2 8 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne wait-srv))
    (emit-mov 2 0)
    (emit-str 2 8 #x1C)                     ; ipc.reply_ready = 0
    (emit-str 0 8 #x0C)                     ; ipc.req_handle
    (emit-str 9 8 #x10)                     ; ipc.req_core
    (emit-ldr 2 5 #x80) (emit-str 2 8 #x14) ; ipc.req_cmd0
    (emit-ldr 2 5 #x84) (emit-str 2 8 #x18) ; ipc.req_cmd1 (req_w)
    (emit-dmb-reg 2)
    (emit-mov 2 1)
    (emit-str 2 8 #x08)                     ; ipc.req_valid = 1
    (emit-dmb-reg 2)
    ;; Trigger GIC SGI #3 to Core 0 (#x00010003)
    (emit-lit 6 #x17E01000)
    (emit-lit 7 #x00010003)
    (emit-str 7 6 #xF00)
    ;; Wait for Core 0 reply (ipc.reply_ready == 1)
    (let ((wait-rep *emit-pc*))
      (declare (type u32 wait-rep))
      (emit-ldr 2 8 #x1C)
      (emit-cmp-imm 2 1)
      (emit-bne wait-rep))
    (emit-dmb-reg 2)
    (emit-ldr 2 8 #x20) (emit-str 2 5 #x80) ; cmdbuf[0] = #x000500C0
    (emit-ldr 2 8 #x24) (emit-str 2 5 #x84) ; cmdbuf[1] = 0
    (emit-ldr 2 8 #x28) (emit-str 2 5 #x88) ; cmdbuf[2] = ct0
    (emit-ldr 2 8 #x2C) (emit-str 2 5 #x8C) ; cmdbuf[3] = ct1
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 8 #x1C)                     ; ack reply_ready = 0
    (emit-dmb-reg 2)
    (emit-str 2 8 #x00)                     ; release ipc_lock = 0
    (emit-dmb-reg 2)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0660))
      (error "SVC #0x32 client path overflow"))

    ;; Core 0 -> Process9 SHA-256 PXI path at +0x0660
    (setq *emit-pc* (+ hivecs-pa #x0660))
    (emit-lit 4 #x10163000)
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; PXI_SEND11[0] = #x00010080
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; PXI_SEND11[1] = cro-pa
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; PXI_SEND11[2] = 64
    (emit-lit 1 #xA000C100)                 ; IRQ_EN | ARM9 IRQ9 #12 | sync #xC1
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x34)                    ; kern-log[0x34] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x91
    (emit-str 2 11 #x38)                    ; kern-log[0x38] = #x91
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = SHA-256 H0
    (emit-str 7 11 #x3C)                    ; kern-log[0x3C] = SHA-256 H0
    (emit-lit 1 #x000100C0)
    (emit-str 1 5 #x80)
    (emit-str 6 5 #x84)
    (emit-str 7 5 #x88)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0700))
      (error "SVC #0x32 PXI SHA path overflow"))

    ;; Core 0 -> Process9 AES-128-CTR PXI path at +0x0700
    (setq *emit-pc* (+ hivecs-pa #x0700))
    (emit-lit 4 #x10163000)
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; PXI_SEND11[0] = client_id (1..3)
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; PXI_SEND11[1] = pt0
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; PXI_SEND11[2] = pt1
    (emit-ldr 2 5 #x8C) (emit-str 2 4 #x08) ; PXI_SEND11[3] = pt2
    (emit-ldr 2 5 #x90) (emit-str 2 4 #x08) ; PXI_SEND11[4] = pt3
    (emit-lit 1 #xA000C200)                 ; IRQ_EN | ARM9 IRQ9 #12 | sync #xC2
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x54)                    ; kern-log[0x54] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x92
    (emit-str 2 11 #x58)                    ; kern-log[0x58] = #x92
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = ct0
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11[2] = ct1
    (emit-lit 1 #x000500C0)
    (emit-str 1 5 #x80)
    (emit-str 6 5 #x84)
    (emit-str 7 5 #x88)
    (emit-str 8 5 #x8C)
    (emit-ldr 2 11 #x5C)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x5C)                    ; kern-log[0x5C] = pxi_aes_count (3)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x07A0))
      (error "SVC #0x32 PXI AES path overflow"))

    ;; Invalid / closed handle path at +0x07A0
    (setq *emit-pc* (+ hivecs-pa #x07A0))
    (emit-lit 8 port-tab)
    (emit-add-imm 8 8 #x20)                 ; &port-tab[0x20] (inv_handle_count)
    (let ((ih-inc *emit-pc*))
      (declare (type u32 ih-inc))
      (emit-ldrex 2 8)
      (emit-add-imm 2 2 1)
      (emit-strex 3 2 8)
      (emit-cmp-imm 3 0)
      (emit-bne ih-inc))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0800))
      (error "SVC #0x32 handler overflow"))

    ;; 5g) SVC #0x4F (ReplyAndReceive) at +0x0800:
    ;;     r0 = reply_target_handle (0 if none), r1 = recv_flag (1=receive, 0=reply-only)
    (setq *emit-pc* (+ hivecs-pa #x0800))
    (emit-lit 8 ipc-box)
    (emit-ldr 2 11 #x48)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x48)                    ; kern-log[0x48] = svc4f_count (4)
    (emit-cmp-imm 0 0)
    (emit-beq (+ hivecs-pa #x08C0))
    (emit-ldr 2 5 #x80) (emit-str 2 8 #x20)
    (emit-ldr 2 5 #x84) (emit-str 2 8 #x24)
    (emit-ldr 2 5 #x88) (emit-str 2 8 #x28)
    (emit-ldr 2 5 #x8C) (emit-str 2 8 #x2C)
    (emit-dmb-reg 2)
    (emit-mov 2 1)
    (emit-str 2 8 #x1C)                     ; ipc.reply_ready = 1
    (emit-dmb-reg 2)
    (let ((wait-ack *emit-pc*))
      (declare (type u32 wait-ack))
      (emit-ldr 2 8 #x1C)
      (emit-cmp-imm 2 0)
      (emit-bne wait-ack))
    (emit-ldr 2 11 #x4C)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x4C)                    ; kern-log[0x4C] = reply_count (3)
    (when (> *emit-pc* (+ hivecs-pa #x08C0))
      (error "SVC #0x4F reply phase overflow"))
    ;; Receive phase at +0x08C0
    (setq *emit-pc* (+ hivecs-pa #x08C0))
    (emit-cmp-imm 1 0)
    (emit-beq (+ hivecs-pa #x09A0))
    (emit-mov 2 0)
    (emit-str 2 8 #x08)                     ; ipc.req_valid = 0
    (emit-dmb-reg 2)
    (emit-mov 2 1)
    (emit-str 2 8 #x04)                     ; ipc.srv_ready = 1
    (emit-dmb-reg 2)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR (SGI #3)
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-mov 2 0)
    (emit-str 2 8 #x04)                     ; ipc.srv_ready = 0
    (emit-dmb-reg 2)
    (emit-lit 6 #x000003FF)
    (emit-and-reg 2 3 6)                    ; r2 = 3 (SGI #3)
    (emit-ldr 6 8 #x0C)                     ; r6 = req_handle
    (emit-ldr 7 8 #x10)                     ; r7 = req_core (1..3)
    (emit-add-imm 3 11 #x80)
    (emit-str-idx4 2 3 7)                   ; kern-log[0x80 + req_core*4] = 3
    (emit-ldr 2 8 #x14) (emit-str 2 5 #x80)
    (emit-ldr 2 8 #x18) (emit-str 2 5 #x84)
    (emit-ldr 2 11 #x50)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x50)                    ; kern-log[0x50] = recv_count (3)
    (emit-mov 0 0)
    (emit-mov-reg 1 6)
    (emit-mov-reg 2 7)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x09A0))
      (error "SVC #0x4F receive phase overflow"))
    (setq *emit-pc* (+ hivecs-pa #x09A0))
    (emit-mov 0 0)
    (emit-mov 1 0)
    (emit-mov 2 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x0D00))
      (error "HIVECS Page 0 code overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS Page 0 literal pool overflow"))

    ;; ---- HIVECS Page 1 (+0x1000..+0x1FFF, literal pool 1 at +0x1D00..+0x1FFF) ----
    (setq *emit-lit* (+ hivecs-pa #x1D00))

    ;; 5h) SVC #0x13 (CreateMutex) at +0x1000:
    (setq *emit-pc* (+ hivecs-pa #x1000))
    (emit-lit 8 mtx-tab)
    (emit-lit 6 mtx-handle)
    (emit-str 6 8 #x00)                     ; mtx.handle = #x00030001
    (emit-str 1 8 #x0C)                     ; mtx.locked = initially_locked (0)
    (emit-mov 2 0)
    (emit-str 2 8 #x10)                     ; mtx.owner  = 0
    (emit-dmb-reg 2)
    (emit-mov 2 1)
    (emit-str 2 8 #x04)                     ; mtx.valid  = 1
    (emit-dmb-reg 2)
    (emit-str 4 11 #x90)                    ; kern-log[0x90] = #x13
    (emit-str 6 11 #x94)                    ; kern-log[0x94] = #x00030001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x10A0))
      (error "SVC #0x13 handler overflow"))

    ;; 5i) SVC #0x14 (ReleaseMutex) at +0x10A0:
    (setq *emit-pc* (+ hivecs-pa #x10A0))
    (emit-lit 8 mtx-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x11D0))
    (emit-ldr 2 8 #x00)
    (emit-cmp-reg 2 0)
    (emit-bne (+ hivecs-pa #x11D0))
    (emit-add-imm 7 8 #x08)                 ; &mtx.spin
    (let ((ms-acq *emit-pc*))
      (declare (type u32 ms-acq))
      (emit-ldrex 2 7)
      (emit-cmp-imm 2 0)
      (emit-bne ms-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 7)
      (emit-cmp-imm 6 0)
      (emit-bne ms-acq))
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 8 #x0C)                     ; mtx.locked = 0
    (emit-str 2 8 #x10)                     ; mtx.owner  = 0
    (emit-ldr 2 8 #x1C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x1C)                     ; mtx.rel_count++
    (emit-ldr 6 8 #x14)                     ; mtx.wait_mask
    (emit-cmp-imm 6 0)
    (emit-beq (+ hivecs-pa #x11A0))
    (emit-mov 2 0)
    (emit-str 2 8 #x14)                     ; mtx.wait_mask = 0
    (emit-ldr 2 8 #x24)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x24)                     ; mtx.sgi5_count++
    (emit-dmb-reg 2)
    (emit-lsl-imm 2 6 16)
    (emit-mov 3 5)
    (emit-orr 2 2 3)                        ; GICD_SGIR = (wait_mask << 16) | 5 (SGI #5)
    (emit-lit 3 #x17E01000)
    (emit-str 2 3 #xF00)
    (when (> *emit-pc* (+ hivecs-pa #x11A0))
      (error "SVC #0x14 wake path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x11A0))
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 7 #x00)                     ; release mtx.spin = 0
    (emit-dmb-reg 2)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x11D0))
      (error "SVC #0x14 release path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x11D0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1200))
      (error "SVC #0x14 handler overflow"))

    ;; 5j) SVC #0x15 (CreateSemaphore) at +0x1200:
    (setq *emit-pc* (+ hivecs-pa #x1200))
    (emit-lit 8 sem-tab)
    (emit-lit 6 sem-handle)
    (emit-str 6 8 #x00)                     ; sem.handle    = #x00050001
    (emit-str 1 8 #x0C)                     ; sem.count     = 0
    (emit-str 2 8 #x10)                     ; sem.max_count = 3
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; sem.valid     = 1 (publish to Cores 1..3)
    (emit-dmb-reg 3)
    (emit-str 4 11 #x98)                    ; kern-log[0x98] = #x15
    (emit-str 6 11 #x9C)                    ; kern-log[0x9C] = #x00050001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x12A0))
      (error "SVC #0x15 handler overflow"))

    ;; 5k) SVC #0x16 (ReleaseSemaphore) at +0x12A0:
    (setq *emit-pc* (+ hivecs-pa #x12A0))
    (emit-lit 8 sem-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x1410))
    (emit-ldr 2 8 #x00)
    (emit-cmp-reg 2 0)
    (emit-bne (+ hivecs-pa #x1410))
    (emit-add-imm 7 8 #x08)                 ; &sem.spin
    (let ((ss-acq *emit-pc*))
      (declare (type u32 ss-acq))
      (emit-ldrex 2 7)
      (emit-cmp-imm 2 0)
      (emit-bne ss-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 7)
      (emit-cmp-imm 6 0)
      (emit-bne ss-acq))
    (emit-dmb-reg 2)
    (emit-cmp-imm 1 0)
    (emit-beq (+ hivecs-pa #x13C0))
    (emit-ldr 2 8 #x0C)                     ; prev_count
    (emit-ldr 3 8 #x10)                     ; max_count
    (emit-add-reg 6 2 1)                    ; new_count
    (emit-cmp-reg 3 6)
    (emit-bcc (+ hivecs-pa #x13C0))          ; new_count > max_count -> ERR_OUT_OF_RANGE
    (emit-str 6 8 #x0C)                     ; sem.count = new_count
    (emit-ldr 3 8 #x1C)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x1C)                     ; sem.rel_count++
    (emit-str 4 11 #xA4)                    ; kern-log[0xA4] = #x16
    (emit-ldr 6 8 #x14)                     ; sem.wait_mask
    (emit-cmp-imm 6 0)
    (emit-beq (+ hivecs-pa #x1390))
    (emit-mov 3 0)
    (emit-str 3 8 #x14)                     ; sem.wait_mask = 0
    (emit-ldr 3 8 #x24)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x24)                     ; sem.sgi4_count++
    (emit-dmb-reg 3)
    (emit-lsl-imm 3 6 16)
    (emit-mov 1 4)
    (emit-orr 3 3 1)                        ; GICD_SGIR = (wait_mask << 16) | 4 (SGI #4)
    (emit-str 3 11 #xA8)                    ; kern-log[0xA8] = #x000E0004
    (emit-lit 1 #x17E01000)
    (emit-str 3 1 #xF00)
    (when (> *emit-pc* (+ hivecs-pa #x1390))
      (error "SVC #0x16 wake path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1390))
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 7 #x00)                     ; release sem.spin = 0
    (emit-dmb-reg 3)
    (emit-mov-reg 1 2)                      ; r1 = prev_count (0)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x13C0))
      (error "SVC #0x16 return path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x13C0))
    (emit-ldr 3 8 #x28)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x28)                     ; sem.oob_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 7 #x00)
    (emit-dmb-reg 3)
    (emit-lit 0 err-out-range)
    (emit-str 0 11 #xA0)                    ; kern-log[0xA0] = #xE0E01BF5
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1410))
      (error "SVC #0x16 oob path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1410))
    (emit-lit 0 err-inv-handle)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1440))
      (error "SVC #0x16 handler overflow"))

    ;; 5l) SVC #0x1A (CreateTimer) at +0x1440:
    (setq *emit-pc* (+ hivecs-pa #x1440))
    (emit-lit 8 tmr-tab)
    (emit-lit 6 tmr-handle)
    (emit-str 6 8 #x00)                     ; tmr.handle = #x00060001
    (emit-mov 2 1)
    (emit-str 2 8 #x04)                     ; tmr.valid  = 1
    (emit-str 1 8 #x08)                     ; tmr.reset_type = 0
    (emit-mov 2 0)
    (emit-str 2 8 #x0C)                     ; tmr.armed    = 0
    (emit-str 2 8 #x10)                     ; tmr.signaled = 0
    (emit-str 4 11 #xAC)                    ; kern-log[0xAC] = #x1A
    (emit-str 6 11 #xB0)                    ; kern-log[0xB0] = #x00060001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x14E0))
      (error "SVC #0x1A handler overflow"))

    ;; 5m) SVC #0x1B (SetTimer -> ARM11 MPCore PTimer #x17E00600, PPI #x1D) at +0x14E0:
    (setq *emit-pc* (+ hivecs-pa #x14E0))
    (emit-lit 8 tmr-tab)
    (emit-ldr 3 8 #x04)
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #x15B0))
    (emit-ldr 3 8 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x15B0))
    (emit-mov 3 1)
    (emit-str 3 8 #x0C)                     ; tmr.armed    = 1
    (emit-mov 3 0)
    (emit-str 3 8 #x10)                     ; tmr.signaled = 0
    (emit-str 1 8 #x14)                     ; tmr.load     = initial_ticks
    (emit-ldr 3 8 #x18)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x18)                     ; tmr.arm_count++
    (emit-str 4 11 #xB4)                    ; kern-log[0xB4] = #x1B
    (emit-lit 6 #x17E00600)
    (emit-mov 3 0)
    (emit-str 3 6 #x08)                     ; PTIMER_CTL = 0
    (emit-mov 3 1)
    (emit-str 3 6 #x0C)                     ; PTIMER_ISR = 1 (W1C)
    (emit-str 1 6 #x00)                     ; PTIMER_LOAD = initial_ticks
    (emit-mov 3 5)
    (emit-str 3 6 #x08)                     ; PTIMER_CTL = 5 (enable | IRQ, one-shot -> PPI #x1D)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x15B0))
      (error "SVC #0x1B main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x15B0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x15E0))
      (error "SVC #0x1B handler overflow"))

    ;; 5n) SVC #0x1C (CancelTimer) at +0x15E0:
    (setq *emit-pc* (+ hivecs-pa #x15E0))
    (emit-lit 8 tmr-tab)
    (emit-ldr 3 8 #x04)
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #x1690))
    (emit-ldr 3 8 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x1690))
    (emit-lit 6 #x17E00600)
    (emit-mov 3 0)
    (emit-str 3 6 #x08)                     ; PTIMER_CTL = 0
    (emit-mov 2 1)
    (emit-str 2 6 #x0C)                     ; PTIMER_ISR = 1 (W1C)
    (emit-str 3 8 #x0C)                     ; tmr.armed    = 0
    (emit-str 3 8 #x10)                     ; tmr.signaled = 0
    (emit-ldr 3 8 #x20)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x20)                     ; tmr.cancel_count++
    (emit-str 4 11 #xBC)                    ; kern-log[0xBC] = #x1C
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1690))
      (error "SVC #0x1C main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1690))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x16C0))
      (error "SVC #0x1C handler overflow"))

    ;; 5o) SVC #0x24 (WaitSynchronization1 — Mutex, Semaphore, or Timer) at +0x16C0:
    (setq *emit-pc* (+ hivecs-pa #x16C0))
    (emit-lit 6 mtx-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x17E0))
    ;; --- Mutex wait path (+0x16CC..+0x17DF) ---
    (emit-lit 8 mtx-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x1A40))
    (emit-add-imm 7 8 #x08)                 ; &mtx.spin
    (let ((mtx-try *emit-pc*))
      (declare (type u32 mtx-try))
      (let ((sp-acq *emit-pc*))
        (declare (type u32 sp-acq))
        (emit-ldrex 2 7)
        (emit-cmp-imm 2 0)
        (emit-bne sp-acq)
        (emit-mov 3 1)
        (emit-strex 6 3 7)
        (emit-cmp-imm 6 0)
        (emit-bne sp-acq))
      (emit-dmb-reg 2)
      (emit-ldr 2 8 #x0C)
      (emit-cmp-imm 2 0)
      (emit-bne (+ hivecs-pa #x1760))
      ;; Unlocked! Acquire mutex
      (emit-mov 2 1)
      (emit-str 2 8 #x0C)                   ; mtx.locked = 1
      (emit-str 9 8 #x10)                   ; mtx.owner  = core_id
      (emit-ldr 2 8 #x18)
      (emit-add-imm 2 2 1)
      (emit-str 2 8 #x18)                   ; mtx.acq_count++
      (emit-dmb-reg 2)
      (emit-mov 2 0)
      (emit-str 2 7 #x00)                   ; release mtx.spin = 0
      (emit-dmb-reg 2)
      (emit-mov 0 0)
      (emit-w #xE8BD4FF0)
      (emit-w #xE1B0F00E)
      (when (> *emit-pc* (+ hivecs-pa #x1760))
        (error "SVC #0x24 mtx acquire path overflow"))
      ;; Contended mutex -> wait in WFI for SGI #5
      (setq *emit-pc* (+ hivecs-pa #x1760))
      (emit-mov 2 1)
      (emit-lsl-reg 2 2 9)
      (emit-ldr 3 8 #x14)
      (emit-orr 3 3 2)
      (emit-str 3 8 #x14)                   ; mtx.wait_mask |= (1 << core)
      (emit-ldr 2 8 #x20)
      (emit-add-imm 2 2 1)
      (emit-str 2 8 #x20)                   ; mtx.contend_count++
      (emit-dmb-reg 2)
      (emit-mov 2 0)
      (emit-str 2 7 #x00)
      (emit-dmb-reg 2)
      (emit-wfi)
      (emit-ldr 3 10 #x0C)                  ; GICC_IAR (SGI #5)
      (emit-str 3 10 #x10)                  ; GICC_EOIR
      (emit-lit 6 #x000003FF)
      (emit-and-reg 2 3 6)                  ; r2 = 5
      (emit-add-imm 6 11 #xE0)
      (emit-str-idx4 2 6 9)                 ; kern-log[0xE0 + core*4] = 5
      (emit-b mtx-try))
    (when (> *emit-pc* (+ hivecs-pa #x17E0))
      (error "SVC #0x24 mtx contend path overflow"))

    ;; --- Semaphore wait path (+0x17E0..+0x191F) ---
    (setq *emit-pc* (+ hivecs-pa #x17E0))
    (emit-lit 6 sem-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x1920))
    (emit-lit 8 sem-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x1A40))
    (emit-add-imm 7 8 #x08)                 ; &sem.spin
    (let ((sem-try *emit-pc*))
      (declare (type u32 sem-try))
      (let ((sp-acq *emit-pc*))
        (declare (type u32 sp-acq))
        (emit-ldrex 2 7)
        (emit-cmp-imm 2 0)
        (emit-bne sp-acq)
        (emit-mov 3 1)
        (emit-strex 6 3 7)
        (emit-cmp-imm 6 0)
        (emit-bne sp-acq))
      (emit-dmb-reg 2)
      (emit-ldr 2 8 #x0C)
      (emit-cmp-imm 2 0)
      (emit-beq (+ hivecs-pa #x1890))
      (emit-sub-imm 2 2 1)
      (emit-str 2 8 #x0C)                   ; sem.count--
      (emit-ldr 2 8 #x18)
      (emit-add-imm 2 2 1)
      (emit-str 2 8 #x18)                   ; sem.acq_count++
      (emit-dmb-reg 2)
      (emit-mov 2 0)
      (emit-str 2 7 #x00)
      (emit-dmb-reg 2)
      (emit-mov 0 0)
      (emit-w #xE8BD4FF0)
      (emit-w #xE1B0F00E)
      (when (> *emit-pc* (+ hivecs-pa #x1890))
        (error "SVC #0x24 sem acquire path overflow"))
      ;; Zero-count -> block in WFI for GIC SGI #4
      (setq *emit-pc* (+ hivecs-pa #x1890))
      (emit-mov 2 1)
      (emit-lsl-reg 2 2 9)
      (emit-ldr 3 8 #x14)
      (emit-orr 3 3 2)
      (emit-str 3 8 #x14)                   ; sem.wait_mask |= (1 << core)
      (emit-ldr 2 8 #x20)
      (emit-add-imm 2 2 1)
      (emit-str 2 8 #x20)                   ; sem.block_count++
      (emit-dmb-reg 2)
      (emit-mov 2 0)
      (emit-str 2 7 #x00)
      (emit-dmb-reg 2)
      (emit-wfi)
      (emit-ldr 3 10 #x0C)                  ; GICC_IAR (SGI #4)
      (emit-str 3 10 #x10)                  ; GICC_EOIR
      (emit-lit 6 #x000003FF)
      (emit-and-reg 2 3 6)                  ; r2 = 4
      (emit-add-imm 6 11 #xD0)
      (emit-str-idx4 2 6 9)                 ; kern-log[0xD0 + core*4] = 4
      (emit-b sem-try))
    (when (> *emit-pc* (+ hivecs-pa #x1920))
      (error "SVC #0x24 sem block path overflow"))

    ;; --- Timer wait path (+0x1920..+0x1A3F) ---
    (setq *emit-pc* (+ hivecs-pa #x1920))
    (emit-lit 6 tmr-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x1A40))
    (emit-lit 8 tmr-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x1A40))
    (emit-ldr 2 8 #x10)
    (emit-cmp-imm 2 1)
    (emit-beq (+ hivecs-pa #x19F0))
    (emit-ldr 2 8 #x0C)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x1A00))          ; unarmed/cancelled -> ERR_TIMEOUT
    ;; Armed! Wait in WFI for real ARM11 PTimer GIC PPI #x1D
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR (#x1D)
    (emit-lit 6 #x17E00600)
    (emit-mov 2 1)
    (emit-str 2 6 #x0C)                     ; PTIMER_ISR = 1 (W1C)
    (emit-mov 2 0)
    (emit-str 2 6 #x08)                     ; PTIMER_CTL = 0
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-lit 6 #x000003FF)
    (emit-and-reg 3 3 6)                    ; r3 = #x1D
    (emit-str 3 8 #x28)                     ; tmr.ptimer_iar = #x1D
    (emit-str 3 11 #xB8)                    ; kern-log[0xB8] = #x1D
    (emit-mov 2 0)
    (emit-str 2 8 #x0C)                     ; tmr.armed    = 0
    (emit-mov 2 1)
    (emit-str 2 8 #x10)                     ; tmr.signaled = 1
    (emit-ldr 2 8 #x1C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x1C)                     ; tmr.fire_count++
    (when (> *emit-pc* (+ hivecs-pa #x19F0))
      (error "SVC #0x24 timer wait path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x19F0))
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1A00))
      (error "SVC #0x24 timer ok path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1A00))
    (emit-ldr 2 8 #x24)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x24)                     ; tmr.timeout_count++
    (emit-lit 0 err-timeout)
    (emit-str 0 11 #xC0)                    ; kern-log[0xC0] = #x09401BFE
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1A40))
      (error "SVC #0x24 timer timeout path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1A40))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1A60))
      (error "SVC #0x24 handler overflow"))

    ;; 5p) SVC #0x2A (GetSystemTick) at +0x1A60:
    (setq *emit-pc* (+ hivecs-pa #x1A60))
    (emit-lit 8 tick-tab)
    (let ((tk-acq *emit-pc*))
      (declare (type u32 tk-acq))
      (emit-ldrex 2 8)
      (emit-cmp-imm 2 0)
      (emit-bne tk-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 8)
      (emit-cmp-imm 6 0)
      (emit-bne tk-acq))
    (emit-dmb-reg 2)
    (emit-ldr 0 8 #x04)                     ; tick_lo
    (emit-ldr 1 8 #x08)                     ; tick_hi
    (emit-mov 2 1)
    (emit-lsl-imm 2 2 8)                    ; #x100
    (emit-adds-reg 0 0 2)                   ; tick_lo += #x100 (sets C on wrap)
    (emit-adc-imm 1 1 0)                    ; tick_hi += carry
    (emit-str 0 8 #x04)
    (emit-str 1 8 #x08)
    (emit-ldr 2 8 #x0C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x0C)                     ; tick.call_count++
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; release tick.spin = 0
    (emit-dmb-reg 2)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1B40))
      (error "SVC #0x2A handler overflow"))

    ;; 5q) SVC #0x23 (CloseHandle — Mutex, Semaphore, Timer, or Client Session) at +0x1B40:
    (setq *emit-pc* (+ hivecs-pa #x1B40))
    ;; Check mtx-handle
    (emit-lit 6 mtx-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x1B80))
    (emit-lit 8 mtx-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x1CA0))
    (emit-mov 2 0)
    (emit-str 2 8 #x00)
    (emit-str 2 8 #x04)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1B80))
      (error "SVC #0x23 mtx path overflow"))
    ;; Check sem-handle
    (setq *emit-pc* (+ hivecs-pa #x1B80))
    (emit-lit 6 sem-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x1BC0))
    (emit-lit 8 sem-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x1CA0))
    (emit-mov 2 0)
    (emit-str 2 8 #x00)
    (emit-str 2 8 #x04)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1BC0))
      (error "SVC #0x23 sem path overflow"))
    ;; Check tmr-handle
    (setq *emit-pc* (+ hivecs-pa #x1BC0))
    (emit-lit 6 tmr-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x1C00))
    (emit-lit 8 tmr-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x1CA0))
    (emit-mov 2 0)
    (emit-str 2 8 #x00)
    (emit-str 2 8 #x04)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1C00))
      (error "SVC #0x23 tmr path overflow"))
    ;; Check per-core client session in sess-tab[core]
    (setq *emit-pc* (+ hivecs-pa #x1C00))
    (emit-lit 7 sess-tab)
    (emit-add-lsl 7 7 9 4)
    (emit-ldr 2 7 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x1CA0))
    (emit-ldr 3 7 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x1CA0))
    (emit-mov 2 0)
    (emit-str 2 7 #x00)
    (emit-str 2 7 #x04)
    (emit-lit 8 port-tab)
    (emit-add-imm 8 8 #x1C)                 ; &port-tab[0x1C] (close_count)
    (let ((cl-inc *emit-pc*))
      (declare (type u32 cl-inc))
      (emit-ldrex 2 8)
      (emit-add-imm 2 2 1)
      (emit-strex 3 2 8)
      (emit-cmp-imm 3 0)
      (emit-bne cl-inc))
    (emit-add-imm 7 11 #x70)
    (emit-str-idx4 0 7 9)                   ; kern-log[0x70 + core*4] = closed handle
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1CA0))
      (error "SVC #0x23 session path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1CA0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1D00))
      (error "HIVECS Page 1 code overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x2000))
      (error "HIVECS Page 1 literal pool overflow"))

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
    (emit-lit 0 ctx-a)
    (emit-mcr-p15 0 13 0 1)                 ; CONTEXTIDR = #x00010001 (ASID=1)
    (emit-mov 0 1)
    (emit-mcr-p15 0 3 0 0)                  ; DACR = 1 (Dom0=Client)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)                  ; TLBIALL
    (emit-lit 0 #x00052079)                 ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)
    ;; Set per-core TPIDRURO = tls-base + core_id * #x100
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
    (when (> *emit-lit* (+ a11-kern #x400))
      (error "ARM11 kernel init literal pool overflow"))

    ;; 7) Assemble Quad-ARM11 Userland at #x1FF82000 (lit #x1FF82B00..#x1FF82EFF)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #xB00))
    (emit-mov 8 0)                          ; r8 = per-core userland mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (0..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core_id * #x80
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
    ;; Branch: Core 0 -> Unified Coordinator; Cores 1..3 -> Workers (+0x600)
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-user #x600))

    ;; =========================================================================
    ;; 7a) Core 0 Userland: Stage 1 (CRO W^X) -> Stage 2 (IPC Server) -> Stage 3
    ;; =========================================================================

    ;; --- Stage 1: Write CRO ("CRO5") to RW+XN page, trap PABT, SHA-256, RO+X, BLX ---
    (emit-lit 6 cro-va)
    (emit-lit 2 cro-insn0) (emit-str 2 6 #x00)
    (emit-lit 2 cro-insn1) (emit-str 2 6 #x04)
    (emit-lit 2 cro-insn2) (emit-str 2 6 #x08)
    (emit-lit 2 cro-tag)   (emit-str 2 6 #x0C)
    ;; Attempt BLX #x00102000 while XN=1 -> traps PABT -> recovers to pabt-ret-pc!
    (emit-lit 0 cro-arg0)
    (emit-mov 1 cro-arg1)
    (emit-msr-cpsr-f-zero)                  ; deterministic SPSR_abt == #x000000D0
    (emit-blx 6)
    (setq pabt-ret-pc *emit-pc*)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x0C)                    ; user-log[0][0x0C] = #x1200 (unchanged!)
    (emit-chk-reg 2 cro-arg0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x10)                    ; user-log[0][0x10] = #x10 (post-PABT User mode)
    (emit-chk-reg 2 #x10)
    ;; Send CRO PA to ARM9 Process9 for hardware SHA-256 via SVC #0x32(pxi-sha-h)
    (emit-lit 2 #x00010080) (emit-str 2 4 #x80)
    (emit-lit 2 cro-pa)     (emit-str 2 4 #x84)
    (emit-mov 2 64)         (emit-str 2 4 #x88)
    (emit-lit 0 pxi-sha-h)
    (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 #x000100C0)
    (emit-ldr 2 4 #x84) (emit-chk-reg 2 0)
    (emit-ldr 3 4 #x88)
    (emit-str 3 11 #x14)                    ; user-log[0][0x14] = SHA-256 H0 (#xEB3FA8E3)
    (emit-chk-reg 3 sha-h0)
    ;; Re-protect VA #x00102000 to RO + X via SVC #0x01 ControlMemory
    (emit-mov 0 4)
    (emit-lit 1 cro-va)
    (emit-mov 2 0)
    (emit-mov 3 5)
    (emit-swi #x01)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    ;; Execute live CRO function via BLX #x00102000 -> #x0000125C!
    (emit-lit 0 cro-arg0)
    (emit-mov 1 cro-arg1)
    (emit-blx 6)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x18)                    ; user-log[0][0x18] = #x0000125C
    (emit-chk-reg 2 cro-exp)

    ;; --- Stage 2: Register "fs:U" port & serve 3 clients via SVC #0x4F + Process9 AES-CTR ---
    (emit-lit 2 port-fsu) (emit-str 2 4 #x40)
    (emit-mov 2 0)        (emit-str 2 4 #x44)
    (emit-add-imm 0 4 #x40)
    (emit-swi #x71)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-chk-reg 2 0)
    (emit-str 3 11 #x1C)                    ; user-log[0][0x1C] = srv-port-h (#x00020001)
    (emit-chk-reg 3 srv-port-h)
    (emit-mov 7 0)                          ; r7 = reply_target_handle
    (emit-mov 9 0)                          ; r9 = served_count (0..3)
    (let ((srv-loop *emit-pc*))
      (declare (type u32 srv-loop))
      (emit-mov-reg 0 7)
      (emit-mov 1 1)
      (emit-swi #x4F)
      (emit-mov-reg 3 0)
      (emit-mov-reg 7 1)                    ; r7 = req_handle
      (emit-mov-reg 10 2)                   ; r10 = req_core (1..3)
      (emit-chk-reg 3 0)
      (emit-ldr 2 4 #x80) (emit-chk-reg 2 #x00050040)
      (emit-ldr 3 4 #x84)                   ; r3 = client req_w
      ;; Build 16B plaintext in Core 0 TLS for Process9 AES-128-CTR
      (emit-str 10 4 #x80)
      (emit-str 3  4 #x84)
      (emit-lit 2 #x33445300) (emit-orr 2 2 10) (emit-str 2 4 #x88)
      (emit-lit 2 #x46535500) (emit-orr 2 2 10) (emit-str 2 4 #x8C)
      (emit-lit 2 #xB1250000) (emit-orr 2 2 10) (emit-str 2 4 #x90)
      (emit-lit 0 pxi-aes-h)
      (emit-swi #x32)
      (emit-mov-reg 2 0) (emit-chk-reg 2 0)
      ;; Log ct0 into user-log[0][0x20 + (client_id-1)*4]
      (emit-ldr 2 4 #x88)
      (emit-sub-imm 3 10 1)
      (emit-add-imm 0 11 #x20)
      (emit-str-idx4 2 0 3)
      (emit-add-imm 9 9 1)
      (emit-cmp-imm 9 3)
      (emit-bne srv-loop))
    ;; Final 3rd reply (reply-only)
    (emit-mov-reg 0 7)
    (emit-mov 1 0)
    (emit-swi #x4F)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-str 9 11 #x2C)                    ; user-log[0][0x2C] = 3 (served_count)

    ;; --- Stage 3: Mutex + Semaphore + PTimer Kernel Timer + GetSystemTick ---
    ;; 3.1 CreateMutex (initially_locked=0) -> r6 = mtx-handle
    (emit-mov 0 0) (emit-mov 1 0)
    (emit-swi #x13)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-chk-reg 2 0)
    (emit-str 6 11 #x30)                    ; user-log[0][0x30] = mtx-handle
    (emit-chk-reg 6 mtx-handle)
    ;; 3.2 CreateSemaphore (initial=0, max=3) -> r7 = sem-handle (publishes sem.valid=1)
    (emit-mov 0 0) (emit-mov 1 0) (emit-mov 2 3)
    (emit-swi #x15)
    (emit-mov-reg 2 0) (emit-mov-reg 7 1)
    (emit-chk-reg 2 0)
    (emit-str 7 11 #x34)                    ; user-log[0][0x34] = sem-handle
    (emit-chk-reg 7 sem-handle)
    ;; 3.3 CreateTimer (one-shot=0) -> r9 = tmr-handle
    (emit-mov 0 0) (emit-mov 1 0)
    (emit-swi #x1A)
    (emit-mov-reg 2 0) (emit-mov-reg 9 1)
    (emit-chk-reg 2 0)
    (emit-str 9 11 #x38)                    ; user-log[0][0x38] = tmr-handle
    (emit-chk-reg 9 tmr-handle)
    ;; 3.4 SetTimer(tmr, 40) + WaitSynchronization1(tmr) -> real PTimer PPI #x1D!
    (emit-mov-reg 0 9) (emit-mov 1 40) (emit-mov 2 0)
    (emit-swi #x1B)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 9) (emit-mov 1 0)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x3C)                    ; user-log[0][0x3C] = 0
    (emit-chk-reg 2 0)
    ;; 3.5 SetTimer(tmr, 10000) + CancelTimer(tmr) + WaitSynchronization1(tmr) -> ERR_TIMEOUT
    (emit-mov-reg 0 9) (emit-lit 1 10000) (emit-mov 2 0)
    (emit-swi #x1B)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 9)
    (emit-swi #x1C)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 9) (emit-mov 1 0)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x40)                    ; user-log[0][0x40] = #x09401BFE
    (emit-chk-reg 2 err-timeout)
    ;; 3.6 Initial monotonic GetSystemTick (triggers 32->64-bit carry!)
    (emit-swi #x2A)
    (emit-mov-reg 10 0)                     ; r10 = t0_lo (0x00000000, t0_hi=1)
    (emit-mov-reg 2 1)
    (emit-str 10 11 #x4C)                   ; user-log[0][0x4C] = t0_lo
    (emit-chk-reg 2 1)                      ; verify tick_hi wrapped to 1!
    ;; 3.7 Wait until all 3 workers are blocked on Semaphore (sem.wait_mask == #x0E)
    (emit-lit 3 sem-tab)
    (let ((wait-sem3 *emit-pc*))
      (declare (type u32 wait-sem3))
      (emit-ldr 2 3 #x14)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-sem3))
    ;; 3.8 Negative ReleaseSemaphore(sem, 4) -> ERR_OUT_OF_RANGE (#xE0E01BF5)
    (emit-mov-reg 0 7) (emit-mov 1 4)
    (emit-swi #x16)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x44)                    ; user-log[0][0x44] = #xE0E01BF5
    (emit-chk-reg 2 err-out-range)
    ;; 3.9 Positive ReleaseSemaphore(sem, 3) -> wakes Cores 1..3 via GIC SGI #4!
    (emit-mov-reg 0 7) (emit-mov 1 3)
    (emit-swi #x16)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 2 11 #x48)                    ; user-log[0][0x48] = 0
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 0)                      ; prev_count == 0
    ;; 3.10 Wait until all 3 workers complete Mutex + GetSystemTick (shared[0x08] == #x0E)
    (emit-lit 3 shared)
    (let ((wait-done *emit-pc*))
      (declare (type u32 wait-done))
      (emit-ldr 2 3 #x08)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-done))
    ;; 3.11 Final GetSystemTick (verify strictly greater than t0_lo)
    (emit-swi #x2A)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 2 11 #x50)                    ; user-log[0][0x50] = t_end_lo
    (emit-chk-reg 3 1)                      ; tick_hi == 1
    ;; 3.12 Close Mutex, Semaphore, and Timer handles via SVC #0x23
    (emit-mov-reg 0 6) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 7) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 9) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    ;; 3.13 Verify final User mode (#x10), log on-CPU diff, and park
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x54)                    ; user-log[0][0x54] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x58)                    ; user-log[0][0x58] = Core 0 on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x600))
      (error "Core 0 userland overflow"))

    ;; =========================================================================
    ;; 7b) Cores 1..3 Userland Workers at +0x600: Stage 2 (IPC) -> Stage 3 (Sync)
    ;; =========================================================================
    (setq *emit-pc* (+ a11-user #x600))
    ;; Stage 2.1: Wait for Core 0 to register port "fs:U" (port-tab[0x04] == 1)
    (emit-lit 9 port-tab)
    (let ((wait-port *emit-pc*))
      (declare (type u32 wait-port))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne wait-port))
    ;; Stage 2.2: Negative ConnectToPort("bad:") -> ERR_NOT_FOUND
    (emit-lit 2 port-bad) (emit-str 2 4 #x40)
    (emit-mov 2 0)        (emit-str 2 4 #x44)
    (emit-mov 0 0) (emit-add-imm 1 4 #x40)
    (emit-swi #x2D)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x0C)
    (emit-chk-reg 2 err-not-found)
    ;; Stage 2.3: Positive ConnectToPort("fs:U") -> unique handle #x00010001..#x00010003
    (emit-lit 2 port-fsu) (emit-str 2 4 #x40)
    (emit-mov 2 0)        (emit-str 2 4 #x44)
    (emit-mov 0 0) (emit-add-imm 1 4 #x40)
    (emit-swi #x2D)
    (emit-mov-reg 2 0)
    (emit-mov-reg 6 1)                      ; r6 = session handle
    (emit-str 2 11 #x10)
    (emit-chk-reg 2 0)
    (emit-str 6 11 #x14)
    (emit-lit 0 #x00010000) (emit-add-reg 0 0 5)
    (emit-eor 1 6 0) (emit-orr 8 8 1)
    ;; Stage 2.4: Select per-client (req_w -> r2, exp_ct0 -> r7, exp_ct1 -> r10)
    (emit-cmp-imm 5 1) (emit-beq (+ a11-user #x740))
    (emit-cmp-imm 5 2) (emit-beq (+ a11-user #x760))
    ;; Core 3 constants
    (emit-lit 2 req-w3) (emit-lit 7 ct3-0) (emit-lit 10 ct3-1)
    (emit-b (+ a11-user #x780))
    (when (> *emit-pc* (+ a11-user #x740))
      (error "Client connect block overflow"))
    (setq *emit-pc* (+ a11-user #x740))
    (emit-lit 2 req-w1) (emit-lit 7 ct1-0) (emit-lit 10 ct1-1)
    (emit-b (+ a11-user #x780))
    (setq *emit-pc* (+ a11-user #x760))
    (emit-lit 2 req-w2) (emit-lit 7 ct2-0) (emit-lit 10 ct2-1)
    (emit-b (+ a11-user #x780))
    ;; Stage 2.5: SendSyncRequest(handle) -> Core 0 -> Process9 AES-128-CTR
    (setq *emit-pc* (+ a11-user #x780))
    (emit-lit 3 #x00050040)
    (emit-str 3 4 #x80)
    (emit-str 2 4 #x84)
    (emit-mov-reg 0 6)
    (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 #x000500C0)
    (emit-ldr 2 4 #x84) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x88) (emit-ldr 3 4 #x8C)
    (emit-str 2 11 #x18)                    ; user-log[c][0x18] = ct0
    (emit-str 3 11 #x1C)                    ; user-log[c][0x1C] = ct1
    (emit-eor 1 2 7)  (emit-orr 8 8 1)
    (emit-eor 1 3 10) (emit-orr 8 8 1)
    ;; Stage 2.6: CloseHandle(handle) + verify post-close ERR_INVALID_HANDLE
    (emit-mov-reg 0 6) (emit-swi #x23)
    (emit-mov-reg 2 0) (emit-str 2 11 #x20) (emit-chk-reg 2 0)
    (emit-mov-reg 0 6) (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-str 2 11 #x24) (emit-chk-reg 2 err-inv-handle)

    ;; Stage 3.1: Wait until Core 0 creates & publishes Semaphore (sem.valid == 1)
    (emit-lit 9 sem-tab)
    (let ((wait-sem-v *emit-pc*))
      (declare (type u32 wait-sem-v))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne wait-sem-v))
    ;; Stage 3.2: Block on Semaphore via SVC #0x24 -> wakes on Core 0 ReleaseSemaphore(3) SGI #4
    (emit-lit 0 sem-handle) (emit-mov 1 0)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x28)                    ; user-log[c][0x28] = sem_wait_rc (0)
    (emit-chk-reg 2 0)
    ;; Stage 3.3: Acquire Kernel Mutex via SVC #0x24 (contends with SGI #5!)
    (emit-lit 0 mtx-handle) (emit-mov 1 0)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x2C)                    ; user-log[c][0x2C] = mtx_acq_rc (0)
    (emit-chk-reg 2 0)
    ;; Critical section protected by Kernel Mutex: crit_cnt++, crit_sum += core_id, tick1
    (emit-lit 9 shared)
    (emit-ldr 2 9 #x00) (emit-add-imm 2 2 1) (emit-str 2 9 #x00)
    (emit-ldr 2 9 #x04) (emit-add-reg 2 2 5) (emit-str 2 9 #x04)
    (emit-swi #x2A)
    (emit-mov-reg 7 0)                      ; r7 = tick1_lo
    (emit-str 7 11 #x34)                    ; user-log[c][0x34] = tick1_lo
    ;; Release Kernel Mutex via SVC #0x14 (wakes any waiter via GIC SGI #5)
    (emit-lit 0 mtx-handle)
    (emit-swi #x14)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x30)                    ; user-log[c][0x30] = mtx_rel_rc (0)
    (emit-chk-reg 2 0)
    ;; Stage 3.4: Second GetSystemTick -> strictly monotonic tick2_lo > tick1_lo
    (emit-swi #x2A)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x38)                    ; user-log[c][0x38] = tick2_lo
    ;; Atomically set (1 << core_id) in shared[0x08] (done_mask)
    (emit-add-imm 9 9 #x08)
    (emit-mov 6 1)
    (emit-lsl-reg 6 6 5)
    (let ((done-or *emit-pc*))
      (declare (type u32 done-or))
      (emit-ldrex 2 9)
      (emit-orr 2 2 6)
      (emit-strex 3 2 9)
      (emit-cmp-imm 3 0)
      (emit-bne done-or))
    ;; Verify final User mode (#x10), log on-CPU diff, and park
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x3C)                    ; user-log[c][0x3C] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x40)                    ; user-log[c][0x40] = client on-CPU diff (0)
    (setq a11-park-c *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #xB00))
      (error "Client userland overflow"))
    (when (> *emit-lit* (+ a11-user #xF00))
      (error "Userland literal pool overflow"))

    ;; 8) Assemble ARM946E-S Process9 Service (Stage 1 SHA-256 + Stage 2 3x AES-128-CTR)
    ;;    at #x08000000 (literal pool #x08000600..#x080009FF)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x600))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log

    ;; --- Process9 Stage 1: Woken on IRQ9 #12 (sync #xC1) -> Hardware SHA-256 of CRO ---
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xC1
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xC1
    (emit-chk-reg 2 #xC1)
    (emit-ldr 2 4 #x0C) (emit-chk-reg 2 #x00010080)
    (emit-ldr 9 4 #x0C) (emit-str 9 11 #x08) (emit-chk-reg 9 cro-pa)
    (emit-ldr 6 4 #x0C) (emit-chk-reg 6 64)
    ;; Hardware SHA-256 (#x1000A000, mode 0, OUT_BE=1, IRQ9 #21)
    (emit-lit 5 #x1000A000)
    (emit-mov 1 #x0D) (emit-str 1 5 #x00)
    (emit-mov-reg 2 9)
    (emit-mov 3 16)
    (let ((sha-feed *emit-pc*))
      (declare (type u32 sha-feed))
      (emit-ldr-post 1 2 4)
      (emit-str 1 5 #x80)
      (emit-sub-imm 3 3 1)
      (emit-cmp-imm 3 0)
      (emit-bne sha-feed))
    (emit-mov 1 #x0E) (emit-str 1 5 #x00)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000 (bit 21)
    (emit-str 3 11 #x0C)                    ; p9-log[0x0C] = #x00200000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-chk-reg 3 #x00200000)
    (emit-lit 2 sha-out)
    (emit-ldr 7 5 #x40) (emit-str 7 2 #x00) (emit-chk-reg 7 sha-h0)
    (emit-ldr 3 5 #x44) (emit-str 3 2 #x04) (emit-chk-reg 3 sha-h1)
    (emit-ldr 3 5 #x48) (emit-str 3 2 #x08) (emit-chk-reg 3 sha-h2)
    (emit-ldr 3 5 #x4C) (emit-str 3 2 #x0C) (emit-chk-reg 3 sha-h3)
    (emit-ldr 3 5 #x50) (emit-str 3 2 #x10) (emit-chk-reg 3 sha-h4)
    (emit-ldr 3 5 #x54) (emit-str 3 2 #x14) (emit-chk-reg 3 sha-h5)
    (emit-ldr 3 5 #x58) (emit-str 3 2 #x18) (emit-chk-reg 3 sha-h6)
    (emit-ldr 3 5 #x5C) (emit-str 3 2 #x1C) (emit-chk-reg 3 sha-h7)
    (emit-str 7 11 #x10)                    ; p9-log[0x10] = SHA-256 H0
    ;; Reply (0, H0) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x91)
    (emit-str 8 4 #x08)
    (emit-str 7 4 #x08)
    (emit-lit 1 #xA0009100)
    (emit-str 1 4 #x00)

    ;; --- Process9 Stage 2: Load AES-128 key & serve 3x AES-128-CTR PXI requests ---
    (emit-lit 5 #x10009000)                 ; r5 = AES engine base
    (emit-lit 0 #x00009111) (emit-str 0 5 #x10)
    (emit-lit 0 aes-k0)     (emit-str 0 5 #x100)
    (emit-lit 0 aes-k1)     (emit-str 0 5 #x100)
    (emit-lit 0 aes-k2)     (emit-str 0 5 #x100)
    (emit-lit 0 aes-k3)     (emit-str 0 5 #x100)
    (emit-mov 12 0)                         ; r12 = aes_served_cnt (0..3)
    (let ((p9-aes-loop *emit-pc*))
      (declare (type u32 p9-aes-loop))
      (emit-wfi)                            ; wait for Core 0 PXI_SYNC11 (IRQ9 #12)
      (emit-ldr 3 10 #x04)
      (emit-str 3 10 #x04)                  ; W1C ack IRQ9 #12
      (emit-chk-reg 3 #x00001000)
      (emit-ldrb 2 4 #x00)
      (emit-chk-reg 2 #xC2)
      (emit-ldr 6 4 #x0C)                   ; r6 = client_id (1..3)
      (emit-lit 0 aes-iv0) (emit-str 0 5 #x20)
      (emit-lit 0 aes-iv1) (emit-str 0 5 #x24)
      (emit-lit 0 aes-iv2) (emit-str 0 5 #x28)
      (emit-lit 0 aes-iv3-base) (emit-orr 0 0 6) (emit-str 0 5 #x2C)
      (emit-lit 0 #x00010000) (emit-str 0 5 #x04)
      (emit-lit 0 #xD8C00C00) (emit-str 0 5 #x00) ; START|IRQ_EN|CTR|IN_BE|OUT_BE|FLUSH
      (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08)
      (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08)
      (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08)
      (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08)
      (emit-ldr 3 10 #x04)
      (emit-str 3 10 #x04)                  ; W1C ack IRQ9 #15 (AES)
      (emit-chk-reg 3 #x00008000)
      ;; Store ct0..ct3 to aes-out + (client_id - 1)*#x10
      (emit-sub-imm 0 6 1)
      (emit-lit 2 aes-out)
      (emit-add-lsl 2 2 0 4)
      (emit-ldr 7 5 #x0C) (emit-str 7 2 #x00)
      (emit-ldr 9 5 #x0C) (emit-str 9 2 #x04)
      (emit-ldr 3 5 #x0C) (emit-str 3 2 #x08)
      (emit-ldr 3 5 #x0C) (emit-str 3 2 #x0C)
      ;; Log ct0 in p9-log[0x20 + (client_id - 1)*4]
      (emit-sub-imm 0 6 1)
      (emit-add-imm 2 11 #x20)
      (emit-str-idx4 7 2 0)
      ;; Reply (0, ct0, ct1) over PXI9->11 + PXI_SYNC9 (sync #x92)
      (emit-str 8 4 #x08)
      (emit-str 7 4 #x08)
      (emit-str 9 4 #x08)
      (emit-lit 1 #xA0009200)
      (emit-str 1 4 #x00)
      (emit-add-imm 12 12 1)
      (emit-cmp-imm 12 3)
      (emit-bne p9-aes-loop))
    (emit-str 12 11 #x14)                   ; p9-log[0x14] = 3
    (emit-str 8  11 #x18)                   ; p9-log[0x18] = 0
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x600))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #xA00))
      (error "ARM9 literal pool overflow"))

    ;; 9) Launch all 4 ARM11 cores in SVC (#xD3) + Core 0 SP_abt, and ARM9 halted in WFI
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) a11-kern (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) a11-kern (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) a11-kern (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ abt-sp0)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; 10) Step live 5-CPU execution with generous budget until all 5 CPUs park cleanly
    (dotimes (i 16000) (lle-step))

    ;; 11) Verify all 5 CPUs executed live code and parked cleanly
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
    (check-eq 18 (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+)     ttbr0)
    (check-eq 19 (aref (arm-cp15 *arm11-0*) +cp15-contextid+) ctx-a)
    (check-eq 20 (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)

    ;; 12) Verify Stage 1: CRO W^X XN=1 PABT -> Process9 SHA-256 -> RO+X Live BLX
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x18)) 1)                    ; pabt_count == 1
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x1C)) #x0000000F)           ; IFSR == Page Perm Fault
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x20)) cro-va)               ; faulting VA == #x00102000
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x24)) #x000000D0)           ; SPSR_abt == User #xD0
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x28)) (+ cro-va 4))         ; LR_abt == #x00102004
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x2C)) #x00000017)           ; Abort mode #x17
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x30)) pabt-ret-pc)          ; LR_usr == post-BLX PC
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x00)) 1)                    ; svc01_count == 1
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x04)) #x00000010)           ; SPSR_svc User mode
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x08)) #x00000013)           ; CPSR SVC mode
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x0C)) ctx-a)                ; CONTEXTIDR
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x10)) (logior cro-pa #x33)) ; pre-prot RW+XN
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x14)) (logior cro-pa #x22)) ; post-prot RO+X
    (check-eq 34 (lle-phys-read32 0 (+ l2-a 8))        (logior cro-pa #x22)) ; live L2 PTE RO+X
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x34)) #x00000050)           ; SHA PXI GIC SPI #x50
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x38)) #x00000091)           ; SHA PXI sync #x91
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x3C)) sha-h0)               ; SHA-256 H0
    (check-eq 38 (lle-phys-read32 0 (+ user-log #x0C)) cro-arg0)             ; r0 unchanged on PABT
    (check-eq 39 (lle-phys-read32 0 (+ user-log #x10)) #x00000010)           ; post-PABT User mode
    (check-eq 40 (lle-phys-read32 0 (+ user-log #x14)) sha-h0)               ; userland SHA-256 H0
    (check-eq 41 (lle-phys-read32 0 (+ user-log #x18)) cro-exp)              ; live BLX CRO -> #x125C!
    (check-eq 42 (lle-phys-read32 1 (+ sha-out #x00))  sha-h0)
    (check-eq 43 (lle-phys-read32 1 (+ sha-out #x04))  sha-h1)
    (check-eq 44 (lle-phys-read32 1 (+ sha-out #x08))  sha-h2)
    (check-eq 45 (lle-phys-read32 1 (+ sha-out #x0C))  sha-h3)
    (check-eq 46 (lle-phys-read32 1 (+ sha-out #x10))  sha-h4)
    (check-eq 47 (lle-phys-read32 1 (+ sha-out #x14))  sha-h5)
    (check-eq 48 (lle-phys-read32 1 (+ sha-out #x18))  sha-h6)
    (check-eq 49 (lle-phys-read32 1 (+ sha-out #x1C))  sha-h7)

    ;; 13) Verify Stage 2: Quad-ARM11 IPC Server (SVC #0x4F) + 3 Clients + Process9 AES-128-CTR
    (check-eq 50 (lle-phys-read32 0 (+ kern-log #x40)) #x00000071)           ; SVC #0x71 CreatePort
    (check-eq 51 (lle-phys-read32 0 (+ kern-log #x44)) port-fsu)             ; "fs:U"
    (check-eq 52 (lle-phys-read32 0 (+ port-tab #x00)) port-fsu)
    (check-eq 53 (lle-phys-read32 0 (+ port-tab #x04)) 1)
    (check-eq 54 (lle-phys-read32 0 (+ port-tab #x14)) 3)                    ; connect_count == 3
    (check-eq 55 (lle-phys-read32 0 (+ port-tab #x18)) 3)                    ; neg_connect_count == 3
    (check-eq 56 (lle-phys-read32 0 (+ port-tab #x1C)) 3)                    ; close_count == 3
    (check-eq 57 (lle-phys-read32 0 (+ port-tab #x20)) 3)                    ; inv_handle_count == 3
    (check-eq 58 (lle-phys-read32 0 (+ kern-log #x48)) 4)                    ; svc4f_count == 4
    (check-eq 59 (lle-phys-read32 0 (+ kern-log #x4C)) 3)                    ; reply_count == 3
    (check-eq 60 (lle-phys-read32 0 (+ kern-log #x50)) 3)                    ; recv_count == 3
    (check-eq 61 (lle-phys-read32 0 (+ kern-log #x54)) #x00000050)           ; AES PXI GIC SPI #x50
    (check-eq 62 (lle-phys-read32 0 (+ kern-log #x58)) #x00000092)           ; AES PXI sync #x92
    (check-eq 63 (lle-phys-read32 0 (+ kern-log #x5C)) 3)                    ; pxi_aes_count == 3
    (check-eq 64 (lle-phys-read32 0 (+ user-log #x1C)) srv-port-h)
    (check-eq 65 (lle-phys-read32 0 (+ user-log #x20)) ct1-0)
    (check-eq 66 (lle-phys-read32 0 (+ user-log #x24)) ct2-0)
    (check-eq 67 (lle-phys-read32 0 (+ user-log #x28)) ct3-0)
    (check-eq 68 (lle-phys-read32 0 (+ user-log #x2C)) 3)
    ;; Full 12 ciphertext words (3 clients x 4 words) in FCRAM aes-out
    (check-eq 69 (lle-phys-read32 1 (+ aes-out #x00))  ct1-0)
    (check-eq 70 (lle-phys-read32 1 (+ aes-out #x04))  ct1-1)
    (check-eq 71 (lle-phys-read32 1 (+ aes-out #x08))  ct1-2)
    (check-eq 72 (lle-phys-read32 1 (+ aes-out #x0C))  ct1-3)
    (check-eq 73 (lle-phys-read32 1 (+ aes-out #x10))  ct2-0)
    (check-eq 74 (lle-phys-read32 1 (+ aes-out #x14))  ct2-1)
    (check-eq 75 (lle-phys-read32 1 (+ aes-out #x18))  ct2-2)
    (check-eq 76 (lle-phys-read32 1 (+ aes-out #x1C))  ct2-3)
    (check-eq 77 (lle-phys-read32 1 (+ aes-out #x20))  ct3-0)
    (check-eq 78 (lle-phys-read32 1 (+ aes-out #x24))  ct3-1)
    (check-eq 79 (lle-phys-read32 1 (+ aes-out #x28))  ct3-2)
    (check-eq 80 (lle-phys-read32 1 (+ aes-out #x2C))  ct3-3)
    ;; ARM9 Process9 telemetry
    (check-eq 81 (lle-phys-read32 1 (+ p9-log #x00))   #x00001000)           ; IRQ9 #12
    (check-eq 82 (lle-phys-read32 1 (+ p9-log #x04))   #x000000C1)           ; sync #xC1
    (check-eq 83 (lle-phys-read32 1 (+ p9-log #x08))   cro-pa)
    (check-eq 84 (lle-phys-read32 1 (+ p9-log #x0C))   #x00200000)           ; IRQ9 #21 (SHA)
    (check-eq 85 (lle-phys-read32 1 (+ p9-log #x10))   sha-h0)
    (check-eq 86 (lle-phys-read32 1 (+ p9-log #x14))   3)                    ; aes_served_cnt == 3
    (check-eq 87 (lle-phys-read32 1 (+ p9-log #x18))   0)                    ; p9 on-CPU diff == 0
    (check-eq 88 (lle-phys-read32 1 (+ p9-log #x20))   ct1-0)
    (check-eq 89 (lle-phys-read32 1 (+ p9-log #x24))   ct2-0)
    (check-eq 90 (lle-phys-read32 1 (+ p9-log #x28))   ct3-0)

    ;; 14) Verify Stage 3: Mutex + Semaphore + PTimer Kernel Timer + GetSystemTick
    (check-eq 91  (lle-phys-read32 0 (+ kern-log #x90)) #x00000013)          ; SVC #0x13 CreateMutex
    (check-eq 92  (lle-phys-read32 0 (+ kern-log #x94)) mtx-handle)
    (check-eq 93  (lle-phys-read32 0 (+ kern-log #x98)) #x00000015)          ; SVC #0x15 CreateSemaphore
    (check-eq 94  (lle-phys-read32 0 (+ kern-log #x9C)) sem-handle)
    (check-eq 95  (lle-phys-read32 0 (+ kern-log #xA0)) err-out-range)       ; ReleaseSemaphore(4) OOB
    (check-eq 96  (lle-phys-read32 0 (+ kern-log #xA4)) #x00000016)          ; SVC #0x16 ReleaseSemaphore
    (check-eq 97  (lle-phys-read32 0 (+ kern-log #xA8)) #x000E0004)          ; GICD_SGIR SGI #4
    (check-eq 98  (lle-phys-read32 0 (+ kern-log #xAC)) #x0000001A)          ; SVC #0x1A CreateTimer
    (check-eq 99  (lle-phys-read32 0 (+ kern-log #xB0)) tmr-handle)
    (check-eq 100 (lle-phys-read32 0 (+ kern-log #xB4)) #x0000001B)          ; SVC #0x1B SetTimer
    (check-eq 101 (lle-phys-read32 0 (+ kern-log #xB8)) #x0000001D)          ; PTimer PPI #x1D!
    (check-eq 102 (lle-phys-read32 0 (+ kern-log #xBC)) #x0000001C)          ; SVC #0x1C CancelTimer
    (check-eq 103 (lle-phys-read32 0 (+ kern-log #xC0)) err-timeout)         ; cancelled timer ERR_TIMEOUT
    ;; Object table invariants (all 3 objects closed cleanly after use)
    (check-eq 104 (lle-phys-read32 0 (+ mtx-tab #x04))  0)                   ; mtx closed
    (check-eq 105 (lle-phys-read32 0 (+ mtx-tab #x18))  3)                   ; mtx.acq_count == 3
    (check-eq 106 (lle-phys-read32 0 (+ mtx-tab #x1C))  3)                   ; mtx.rel_count == 3
    (check-eq 107 (lle-phys-read32 0 (+ sem-tab #x04))  0)                   ; sem closed
    (check-eq 108 (lle-phys-read32 0 (+ sem-tab #x0C))  0)                   ; sem.count == 0
    (check-eq 109 (lle-phys-read32 0 (+ sem-tab #x18))  3)                   ; sem.acq_count == 3
    (check-eq 110 (lle-phys-read32 0 (+ sem-tab #x1C))  1)                   ; sem.rel_count == 1
    (check-eq 111 (lle-phys-read32 0 (+ sem-tab #x20))  3)                   ; sem.block_count == 3
    (check-eq 112 (lle-phys-read32 0 (+ sem-tab #x24))  1)                   ; sem.sgi4_count == 1
    (check-eq 113 (lle-phys-read32 0 (+ sem-tab #x28))  1)                   ; sem.oob_count == 1
    (check-eq 114 (lle-phys-read32 0 (+ tmr-tab #x04))  0)                   ; tmr closed
    (check-eq 115 (lle-phys-read32 0 (+ tmr-tab #x18))  2)                   ; tmr.arm_count == 2
    (check-eq 116 (lle-phys-read32 0 (+ tmr-tab #x1C))  1)                   ; tmr.fire_count == 1
    (check-eq 117 (lle-phys-read32 0 (+ tmr-tab #x20))  1)                   ; tmr.cancel_count == 1
    (check-eq 118 (lle-phys-read32 0 (+ tmr-tab #x24))  1)                   ; tmr.timeout_count == 1
    (check-eq 119 (lle-phys-read32 0 (+ tmr-tab #x28))  #x0000001D)          ; tmr.ptimer_iar == #x1D
    ;; Shared critical section & 64-bit monotonic tick (2 Core0 + 6 Worker = 8 calls)
    (check-eq 120 (lle-phys-read32 0 (+ shared #x00))   3)                   ; crit_cnt == 3
    (check-eq 121 (lle-phys-read32 0 (+ shared #x04))   6)                   ; crit_sum == 1+2+3 == 6
    (check-eq 122 (lle-phys-read32 0 (+ shared #x08))   #x0E)                ; done_mask == Cores 1..3
    (check-eq 123 (lle-phys-read32 0 (+ tick-tab #x0C)) 8)                   ; tick.call_count == 8
    (check-eq 124 (lle-phys-read32 0 (+ tick-tab #x08)) 1)                   ; 64-bit carry: tick_hi == 1
    (check-eq 125 (lle-phys-read32 0 (+ tick-tab #x04)) #x00000700)          ; #xFFFFFF00 + 8*#x100 = 1:#x700
    (check-eq 126 (lle-phys-read32 0 (+ user-log #x54)) #x10)                ; Core 0 final User mode
    (check-eq 127 (lle-phys-read32 0 (+ user-log #x58)) 0)                   ; Core 0 on-CPU diff == 0

    ;; 15) Verify Per-Client Telemetry (Cores 1..3: IPC + Semaphore + Mutex + Monotonic Tick)
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (off  (* c 4))
             (h    (+ #x00010000 c))
             (ulog (+ user-log (* c #x80)))
             (slot (+ sess-tab (* c #x10)))
             (t1   (lle-phys-read32 0 (+ ulog #x34)))
             (t2   (lle-phys-read32 0 (+ ulog #x38)))
             (base (+ 128 (* i 11))))
        (declare (type u32 c off h ulog slot t1 t2 base))
        (check-eq (+ base 0)  (lle-phys-read32 0 (+ kern-log #x60 off)) h)
        (check-eq (+ base 1)  (lle-phys-read32 0 (+ kern-log #x70 off)) h)
        (check-eq (+ base 2)  (lle-phys-read32 0 (+ kern-log #x80 off)) 3)   ; SGI #3
        (check-eq (+ base 3)  (lle-phys-read32 0 (+ kern-log #xD0 off)) 4)   ; SGI #4
        (check-eq (+ base 4)  (lle-phys-read32 0 (+ slot #x00))         0)   ; session closed
        (check-eq (+ base 5)  (lle-phys-read32 0 (+ ulog #x0C))         err-not-found)
        (check-eq (+ base 6)  (lle-phys-read32 0 (+ ulog #x24))         err-inv-handle)
        (check-eq (+ base 7)  (lle-phys-read32 0 (+ ulog #x28))         0)   ; sem_wait_rc
        (check-eq (+ base 8)  (if (> t2 t1) 1 0)                        1)   ; monotonic tick2 > tick1
        (check-eq (+ base 9)  (lle-phys-read32 0 (+ ulog #x3C))         #x10)
        (check-eq (+ base 10) (lle-phys-read32 0 (+ ulog #x40))         0))) ; client on-CPU diff == 0

    ;; 16) Verify Clean Final Hardware State
    (check-eq 161 *lle-fault* 0)
    (check-eq 162 (arm-irq-line *arm11-0*) 0)
    (check-eq 163 (arm-irq-line *arm11-1*) 0)
    (check-eq 164 (arm-irq-line *arm11-2*) 0)
    (check-eq 165 (arm-irq-line *arm11-3*) 0)
    (check-eq 166 (arm-irq-line *arm9*)    0)
    (check-eq 167 (lle-phys-read32 1 #x10001004) 0)                          ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 168 (lle-phys-read32 0 #x17E0010C) 1023)                       ; Core 0 GICC_IAR == 1023
    (check-eq 169 (lle-phys-read32 0 #x17E00608) 0)                          ; PTIMER_CTL == 0
    (check-eq 170 (lle-phys-read32 0 #x17E0060C) 0)                          ; PTIMER_ISR == 0
    (setq *bus-master* (arm11-core-master 1))
    (check-eq 171 (lle-phys-read32 0 #x17E0010C) 1023)                       ; Core 1 GICC_IAR == 1023
    (setq *bus-master* (arm11-core-master 2))
    (check-eq 172 (lle-phys-read32 0 #x17E0010C) 1023)                       ; Core 2 GICC_IAR == 1023
    (setq *bus-master* (arm11-core-master 3))
    (check-eq 173 (lle-phys-read32 0 #x17E0010C) 1023)                       ; Core 3 GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 174 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-kernel-ipc-sync-grand-milestone-batch125)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_kernel_ipc_sync_grand_milestone_batch125 failed"))
  (say 0 "ctr_lle_live_native_firm_kernel_ipc_sync_grand_milestone_batch125: PASS")
  nil)

(main)
