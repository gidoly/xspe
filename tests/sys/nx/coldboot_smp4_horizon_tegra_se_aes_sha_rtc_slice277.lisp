;;;; coldboot_smp4_horizon_tegra_se_aes_sha_rtc_slice277.lisp - Slice 277:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon Kernel + Tegra X1 Hardware SE
;;;;   AES-128-CBC Encrypt/Decrypt + SHA-256 + RTC/TMRUS Driver SVCs
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2770004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR) -> NS EL2h -> EL1h with
;;;;      Stage-1 4 KiB MMU enabled mapping Device MMIO (AP=00 EL1-only):
;;;;        - GICD (#x50041000) & GICC (#x50042000)
;;;;        - Tegra TMR (#x60005000)
;;;;        - RTC / PMC (#x7000E000), Tegra SE (#x70012000)
;;;;   3) Horizon EL1 VBAR_EL1 + #x400 exposes live Tegra X1 crypto & SoC SVCs:
;;;;      - SVC #0x32 SeAesCbcRoundTrip(pt_ptr, ct_out_ptr, dec_out_ptr):
;;;;        spinlock-serialized live Tegra X1 SE (#x70012000) keyslot 0 load
;;;;        (NIST SP 800-38A F.2.1 key & IV) -> AES-128-CBC encrypt ->
;;;;        AES-128-CBC decrypt round-trip via DRAM linked-list descriptors.
;;;;        Returns X0=enc_int, X1=enc_err, X2=dec_int, X3=dec_err.
;;;;      - SVC #0x33 SeSha256Hash(msg_ptr, digest_out_ptr):
;;;;        spinlock-serialized live Tegra X1 SE (#x70012000) hardware SHA-256
;;;;        over a 16-byte buffer, reading SE_HASH_RESULT_0..7.
;;;;        Returns X0=sha_int, X1=sha_err.
;;;;      - SVC #0x34 RtcRead():
;;;;        reads live Tegra X1 RTC (#x7000E000: BUSY, MILLI_SECONDS, SHADOW_SECONDS,
;;;;        SECONDS) and TMRUS_CNTR_1US (#x60005010).
;;;;        Returns X0=busy, X1=sec, X2=shadow_sec, X3=ms, X4=tmr_us.
;;;;      - SVC #0x07 ExitProcess: marks core exited, writes PMC_SCRATCH3=4 and
;;;;        PMC_SCRATCH4=#xD2770000 on the 4th core.
;;;;   4) All 4 cores in EL0t (no MPIDR_EL1 read in EL0t; core_id passed in X0):
;;;;      - Invoke SVC #0x32, SVC #0x33, SVC #0x34 with per-core 16-byte plaintext
;;;;        (Core 0 = exact NIST SP 800-38A F.2.1; Cores 1..3 = byte 0 XOR core_id).
;;;;      - Store verification records to +shared+ + #x400 + core_id * #x100,
;;;;        exit via SVC #0x07, zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-tegra-se-aes-sha-rtc-slice277
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-tegra-se-aes-sha-rtc-slice277)

(defvar *fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

;; Hardware / SoC physical addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +tmr+           #x60005000) ; TMRUS_CNTR_1US (#x010)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +rtc+           #x7000E000) ; BUSY (#x04), SEC (#x08), SHADOW (#x0C), MS (#x10)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +se+            #x70012000) ; OP (#x008), INT (#x010), CFG (#x014), ERR (#x804)
(defconstant +sysctr+        #x700F0000)

;; TZRAM layout (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +pt-base+       #x80020800) ; per-core 16-byte plaintext buffers (4 x 16)
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200
(defconstant +kdata+         #x80030000) ; L3[#x30] AP=00 (EL1-only RW)

;; Kernel data offsets (+kdata+)
(defconstant +kd-se-lock+    #x000)
(defconstant +kd-se-key+     #x040)      ; 16 bytes: NIST AES-128 key
(defconstant +kd-se-iv+      #x050)      ; 16 bytes: NIST AES-128 IV
(defconstant +kd-se-ll-in+   #x100)      ; {count-1, addr, size}
(defconstant +kd-se-ll-out+  #x110)      ; {count-1, addr, size}
(defconstant +kd-se-ct-buf+  #x140)      ; 16 bytes: AES-128-CBC ciphertext
(defconstant +kd-se-pt-buf+  #x160)      ; 16 bytes: AES-128-CBC recovered plaintext
(defconstant +kd-se-in-buf+  #x180)      ; 16 bytes: input block copied from EL0

;; Shared Stage-1 4 KiB page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)
(defconstant +pt-l3-tmr+     #x8002B000)

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 / EL0 layout
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050A00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core

;; Control register & GIC constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +isenabler0+    #x08000010) ; PPI 27 (CNTV) | SGI #4
(defconstant +iprio-r1+      #x00000020) ; ID 4 (SGI #4) = #x20
(defconstant +iprio-r6+      #x20000000) ; ID 27 (CNTV) = #x20

;; Test constants
(defconstant +boot-seed+     #xB2770004)
(defconstant +done-mark+     #xD2770000)
(defconstant +done-magic+    #x53525400) ; "SRT\0"
(defconstant +rtc-base-sec+  #x65000000)
(defconstant +se-int-done+   #x10)       ; SE_INT_STATUS.OP_DONE (bit 4)
(defconstant +se-int-w1c+    #x1A)       ; IN_DONE | OUT_DONE | OP_DONE

;; SE configuration constants (verified against src/dev/soc/tegra/se.lisp)
(defconstant +se-cfg-aes-enc+    #x00001000) ; enc_alg=1 (AES), enc_mode=0 (128), dst=0 (mem)
(defconstant +se-cfg-aes-dec+    #x00000100) ; dec_alg=1 (AES), dec_mode=0 (128), dst=0 (mem)
(defconstant +se-cfg-sha256+     #x05003004) ; enc_mode=5 (SHA-256), enc_alg=3 (SHA), dst=1 (hash regs)
(defconstant +se-crypto-cbc-enc+ #x00000144) ; enc=1, iv_sel=0, vct=2, input=0, xor=2 (before)
(defconstant +se-crypto-cbc-dec+ #x00000066) ; enc=0, iv_sel=0, vct=3, input=0, xor=3 (after)

;; NIST SP 800-38A F.2.1 AES-128-CBC vectors (verified in Python)
(defparameter *aes-key* '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defparameter *s277-aes-iv*  '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
(defparameter *core-pts*
  '((#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373)
    (#xE2BEC16A #x969F402E #x117E3DE9 #x2A179373)
    (#xE2BEC169 #x969F402E #x117E3DE9 #x2A179373)
    (#xE2BEC168 #x969F402E #x117E3DE9 #x2A179373)))
(defparameter *core-cts*
  '((#xACAB4976 #x46B21981 #x9B8EE9CE #x7D19E912)
    (#x3DFD4989 #x904E1E6D #xC1BE130B #xA665C010)
    (#xE0BB3D2F #xDB85F965 #xC1FFD443 #x7CF94F11)
    (#x7E49706D #x85D9C7BD #x059E6220 #x96B548A1)))
;; SHA-256 digests (FIPS 180-4 big-endian u32 words, verified via Python hashlib.sha256)
(defparameter *core-shas*
  '((#xA063DF83 #xA8C28A49 #xDAF4AEBA #x0E29EE7B #x2177E851 #x1072944C #x3D299CF7 #x7DC83E7A)
    (#xBA7DD6C4 #x18739251 #x3B36E0E1 #x5B61BDDE #xA0FA8476 #xCD2FE6AA #xEC558EF5 #x41C1D51B)
    (#x41F57850 #x9B7527D4 #x7E9141EE #xFAC71D3D #x6F1A0A9A #xDBD0297B #x9714A96F #x62683575)
    (#xAF958AD1 #x55F37102 #x1D40DA44 #xD735CD32 #x8BD14C81 #x88E9A179 #x1FDFAB17 #x6A9DA698)))

;; Horizon driver SVCs
(defconstant +svc-exit+      #x07)
(defconstant +svc-se-aes+    #x32)
(defconstant +svc-se-sha+    #x33)
(defconstant +svc-rtc-read+  #x34)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+       #x000) ; 4 words
(defconstant +mb-el2-cur+       #x010) ; 4 words
(defconstant +mb-el1-cur+       #x020) ; 4 words
(defconstant +mb-aes-cnt+       #x040) ; scalar: SVC #0x32 calls (expect 4)
(defconstant +mb-sha-cnt+       #x044) ; scalar: SVC #0x33 calls (expect 4)
(defconstant +mb-rtc-cnt+       #x048) ; scalar: SVC #0x34 calls (expect 4)
(defconstant +mb-svc-done-cnt+  #x060) ; scalar
(defconstant +mb-done-flag+     #x064) ; scalar
(defconstant +mb-unexp-cnt+     #x068) ; scalar
(defconstant +mb-unexp-esr+     #x06C) ; scalar
(defconstant +mb-unexp-el+      #x070) ; scalar
(defconstant +mb-bar-init+      #x0F8) ; scalar
(defconstant +mb-bar-done+      #x0FC) ; scalar

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-ct+           #x00)  ; 4 words: AES-128-CBC ciphertext
(defconstant +rec-dec+          #x10)  ; 4 words: AES-128-CBC recovered plaintext
(defconstant +rec-sha+          #x20)  ; 8 words: SHA-256 digest
(defconstant +rec-aes-enc-int+  #x40)
(defconstant +rec-aes-enc-err+  #x44)
(defconstant +rec-aes-dec-int+  #x48)
(defconstant +rec-aes-dec-err+  #x4C)
(defconstant +rec-sha-int+      #x50)
(defconstant +rec-sha-err+      #x54)
(defconstant +rec-rtc-busy+     #x58)
(defconstant +rec-rtc-sec+      #x5C)
(defconstant +rec-rtc-shadow+   #x60)
(defconstant +rec-rtc-ms+       #x64)
(defconstant +rec-tmr-us+       #x68)
(defconstant +rec-magic+        #x6C)  ; #x53525400 | core_id
(defconstant +rec-core-id+      #x70)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))

;; ARM7TDMI helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfe ()                 #xD503205F)
(defun a64-sev ()                 #xD503209F)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir #x3F) 16) (ash (logand is #x3F) 10) (ash rn 5) rd))
(defun a64-ubfx-x (rd rn lsb w)   (a64-ubfm-x rd rn lsb (+ lsb w -1)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

;; Emitter
(defvar *emit-pc* 0)
(defun emit-at (addr) (setq *emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *emit-pc* insn)
  (incf *emit-pc* 4))
(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))
(defun emit-imm64 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))
(defun emit-copy-words (dst-reg src-reg n tmp-reg)
  (dotimes (i n)
    (let ((off (* i 4)))
      (emit (a64-ldrw tmp-reg src-reg off))
      (emit (a64-strw tmp-reg dst-reg off)))))
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *emit-pc*) -2)))))
(defun emit-spin-lock (lock-addr-reg tmp-reg status-reg)
  (let ((acq *emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-reg 0))
    (let ((b-wait (- *emit-pc* 4)))
      (emit-imm32 tmp-reg 1)
      (emit (a64-stlxr-w status-reg tmp-reg lock-addr-reg))
      (emit (a64-cbnz-w status-reg (ash (- acq *emit-pc*) -2)))
      (let ((b-done *emit-pc*)) (emit 0)
        (patch32 b-wait (a64-cbnz-w tmp-reg (ash (- *emit-pc* b-wait) -2)))
        (emit (a64-wfe))
        (emit (a64-b (ash (- acq *emit-pc*) -2)))
        (patch32 b-done (a64-b (ash (- *emit-pc* b-done) -2)))))))
(defun emit-spin-unlock (lock-addr-reg tmp-reg status-reg)
  (let ((rel *emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-stlxr-w status-reg 31 lock-addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- rel *emit-pc*) -2))))
  (emit (a64-dsb-ish))
  (emit (a64-sev)))
(defun emit-barrier (mb-off)
  (emit-imm32 9 (+ +shared+ mb-off))
  (emit-atomic-inc 9 10 11)
  (emit (a64-dsb-ish))
  (let ((spin *emit-pc*))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-cmp-w-imm 10 4))
    (emit (a64-b-ne (ash (- spin *emit-pc*) -2)))))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (arm-ldr 1 0 (* addr-idx 4)))
  (emit (arm-ldr 2 0 (* val-idx 4)))
  (emit (arm-str 2 1 0)))
(defun put-bpmp-lits (vals)
  (let ((addr +iram-lit+))
    (dolist (v vals)
      (w32 addr v)
      (incf addr 4))))
(defun emit-vec-branch (base off target)
  (let ((va (+ base off)))
    (w32 va (a64-b (ash (- target va) -2)))))
(defun emit-unexp-handler (addr el-tag)
  (emit-at addr)
  (emit-imm32 24 +shared+)
  (emit-imm32 26 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 26 27 28)
  (emit (a64-mrs 3 el-tag 5 2 0 25))
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit-imm32 25 el-tag)
  (emit (a64-strw 25 24 +mb-unexp-el+))
  (emit (a64-b 0)))

;; Shared Stage-1 4 KiB identity page tables
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+
                    +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+ +pt-l3-tmr+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: GICD (#x50041000), GICC (#x50042000)
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: Tegra TMR (#x60005000)
  (w64 (+ +pt-l2-dev+ (* 256 8)) (logior +pt-l3-tmr+ +pte-table+))
  (w64 (+ +pt-l3-tmr+ (* 5 8))   (logior +tmr+ +pte-el1-dev+))
  ;; Device: RTC / PMC (#x7000E000), Tegra SE (#x70012000)
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior +rtc+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 18 8))  (logior +se+ +pte-el1-dev+))
  ;; DRAM d0/d1
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+))
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; User RW pages in d0: +shared+ and +tls-base+ (+kdata+ stays EL1-only AP=00!)
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+)))

;; Stage 1: BPMP ARM7TDMI wakes CCPLEX Core 0 and halts
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800)
  (emit #xE3A00101)
  (emit #xE3800801)
  (emit #xE3800C08)
  (emit-bpmp-store-lit 0 1)
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + release Cores 1..3 -> NS EL2h)
(defun emit-ccplex-el3 ()
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))                   ; CurrentEL = 12
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +scr-el3-ns+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = #x505
  (emit (a64-isb))

  ;; Core 0 enables GICD, SYSCTR, and releases Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))                            ; SYSCTR enable
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))       ; CE1
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))       ; CE2
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))       ; CE3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (patch32 b-sec (a64-b-ne (ash (- *emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 #x0B)
  (emit (a64-strw 9 8 #x000))

  ;; Drop EL3 -> NS EL2h
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-unexp-handler +el3-unexp+ 6))

;; Stage 2b: 4-Core NS EL2 -> NS EL1h
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)                                  ; EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 9))
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 3: 4-Core EL0t userland test program (no MPIDR_EL1 read in EL0t!)
;; On entry from EL1: X0 = core_id, SP_EL0 = +sp0-base+ + core_id * #x2000
;; Preserves: X19=core_id, X20=+shared+, X21=&res[core_id], X22=&pt[core_id]
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]
  (emit-imm32 22 +pt-base+)
  (emit (a64-add-x-lsl 22 22 19 4))                     ; X22 = &pt[core_id] (16B stride)

  (emit-barrier +mb-bar-init+)

  ;; 1) SVC #0x32: SeAesCbcRoundTrip(pt_ptr, ct_out_ptr, dec_out_ptr)
  (emit (a64-add-x-imm 0 22 0))                         ; X0 = &pt[core_id]
  (emit (a64-add-x-imm 1 21 +rec-ct+))                  ; X1 = &res[core_id].ct
  (emit (a64-add-x-imm 2 21 +rec-dec+))                 ; X2 = &res[core_id].dec
  (emit (a64-svc +svc-se-aes+))
  (emit (a64-strw 0 21 +rec-aes-enc-int+))
  (emit (a64-strw 1 21 +rec-aes-enc-err+))
  (emit (a64-strw 2 21 +rec-aes-dec-int+))
  (emit (a64-strw 3 21 +rec-aes-dec-err+))

  ;; 2) SVC #0x33: SeSha256Hash(msg_ptr, digest_out_ptr)
  (emit (a64-add-x-imm 0 22 0))                         ; X0 = &pt[core_id]
  (emit (a64-add-x-imm 1 21 +rec-sha+))                 ; X1 = &res[core_id].sha
  (emit (a64-svc +svc-se-sha+))
  (emit (a64-strw 0 21 +rec-sha-int+))
  (emit (a64-strw 1 21 +rec-sha-err+))

  ;; 3) SVC #0x34: RtcRead() -> X0=busy, X1=sec, X2=shadow_sec, X3=ms, X4=tmr_us
  (emit (a64-svc +svc-rtc-read+))
  (emit (a64-strw 0 21 +rec-rtc-busy+))
  (emit (a64-strw 1 21 +rec-rtc-sec+))
  (emit (a64-strw 2 21 +rec-rtc-shadow+))
  (emit (a64-strw 3 21 +rec-rtc-ms+))
  (emit (a64-strw 4 21 +rec-tmr-us+))

  (emit-barrier +mb-bar-done+)

  ;; Record magic, core_id, and exit via SVC #0x07
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + SE AES/SHA + RTC/TMRUS driver SVCs)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1
  (emit-imm32 9 1)
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1.EL0PCTEN = 1

  ;; Enable Stage-1 MMU
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm32 9 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 9))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; NS GICv2 per-core interface
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))
  (emit-imm32 9 +iprio-r6+)
  (emit (a64-strw 9 8 #x418))

  ;; Per-core TPIDRRO_EL0 & SP_EL0, pass X0 = core_id, ERET to EL0t
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t, DAIF unmasked
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))
  (emit (a64-add-x-imm 0 19 0))                         ; X0 = core_id
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; Spurious-safe SPx IRQ handler (VBAR_EL1 + #x280 / #x480)
  (emit-at +el1-irq-spx+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400): SE AES/SHA, RTC, Exit
  ;; Uses X0..X15 only; preserves X19..X23 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-ubfx-x 15 14 26 6))                        ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit (a64-ubfx-x 15 14 0 16))                      ; imm16

    ;; SVC #0x32: SeAesCbcRoundTrip(X0=pt_ptr, X1=ct_out_ptr, X2=dec_out_ptr)
    ;;            -> X0=enc_int, X1=enc_err, X2=dec_int, X3=dec_err
    (emit (a64-cmp-w-imm 15 +svc-se-aes+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 9 (+ +kdata+ +kd-se-lock+))
      (emit-spin-lock 9 10 11)
      (emit-imm32 10 +se+)
      ;; Copy 16-byte plaintext from EL0 pointer X0 into EL1-only staging buffer
      (emit-imm32 11 (+ +kdata+ +kd-se-in-buf+))
      (emit-copy-words 11 0 4 12)
      ;; Load AES-128 key into slot 0 words 0..3
      (emit-imm32 11 (+ +kdata+ +kd-se-key+))
      (dotimes (w 4)
        (emit-imm32 12 w)
        (emit (a64-strw 12 10 #x31C))                   ; SE_CRYPTO_KEYTABLE_ADDR
        (emit (a64-ldrw 13 11 (* w 4)))
        (emit (a64-strw 13 10 #x320)))                  ; SE_CRYPTO_KEYTABLE_DATA
      ;; Load original IV into slot 0 words 8..11
      (emit-imm32 11 (+ +kdata+ +kd-se-iv+))
      (dotimes (w 4)
        (emit-imm32 12 (+ 8 w))
        (emit (a64-strw 12 10 #x31C))                   ; SE_CRYPTO_KEYTABLE_ADDR
        (emit (a64-ldrw 13 11 (* w 4)))
        (emit (a64-strw 13 10 #x320)))                  ; SE_CRYPTO_KEYTABLE_DATA
      ;; Point IN_LL -> in-buf (16B), OUT_LL -> ct-buf (16B)
      (emit-imm32 11 (+ +kdata+ +kd-se-ll-in+))
      (emit-imm32 12 (+ +kdata+ +kd-se-in-buf+))
      (emit (a64-strw 12 11 4))
      (emit (a64-strw 11 10 #x018))                     ; SE_IN_LL_ADDR
      (emit-imm32 11 (+ +kdata+ +kd-se-ll-out+))
      (emit-imm32 12 (+ +kdata+ +kd-se-ct-buf+))
      (emit (a64-strw 12 11 4))
      (emit (a64-strw 11 10 #x024))                     ; SE_OUT_LL_ADDR
      ;; AES-128-CBC encrypt (1 block)
      (emit-imm32 12 +se-cfg-aes-enc+)
      (emit (a64-strw 12 10 #x014))                     ; SE_CONFIG
      (emit-imm32 12 +se-crypto-cbc-enc+)
      (emit (a64-strw 12 10 #x304))                     ; SE_CRYPTO_CONFIG
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x318))                     ; SE_CRYPTO_LAST_BLOCK = 0
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))                     ; SE_OPERATION = START
      (emit (a64-ldrw 4 10 #x010))                      ; X4 = enc SE_INT_STATUS
      (emit (a64-ldrw 5 10 #x804))                      ; X5 = enc SE_ERR_STATUS
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))                     ; W1C SE_INT_STATUS
      ;; Copy 16-byte ciphertext out to [X1]
      (emit-imm32 11 (+ +kdata+ +kd-se-ct-buf+))
      (emit-copy-words 1 11 4 12)
      ;; Point IN_LL -> ct-buf (16B), OUT_LL -> pt-buf (16B)
      (emit-imm32 11 (+ +kdata+ +kd-se-ll-in+))
      (emit-imm32 12 (+ +kdata+ +kd-se-ct-buf+))
      (emit (a64-strw 12 11 4))
      (emit (a64-strw 11 10 #x018))                     ; SE_IN_LL_ADDR
      (emit-imm32 11 (+ +kdata+ +kd-se-ll-out+))
      (emit-imm32 12 (+ +kdata+ +kd-se-pt-buf+))
      (emit (a64-strw 12 11 4))
      (emit (a64-strw 11 10 #x024))                     ; SE_OUT_LL_ADDR
      ;; AES-128-CBC decrypt (1 block)
      (emit-imm32 12 +se-cfg-aes-dec+)
      (emit (a64-strw 12 10 #x014))                     ; SE_CONFIG
      (emit-imm32 12 +se-crypto-cbc-dec+)
      (emit (a64-strw 12 10 #x304))                     ; SE_CRYPTO_CONFIG
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x318))                     ; SE_CRYPTO_LAST_BLOCK = 0
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))                     ; SE_OPERATION = START
      (emit (a64-ldrw 6 10 #x010))                      ; X6 = dec SE_INT_STATUS
      (emit (a64-ldrw 7 10 #x804))                      ; X7 = dec SE_ERR_STATUS
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))                     ; W1C SE_INT_STATUS
      ;; Copy 16-byte recovered plaintext out to [X2]
      (emit-imm32 11 (+ +kdata+ +kd-se-pt-buf+))
      (emit-copy-words 2 11 4 12)
      ;; Return status words in X0..X3
      (emit (a64-add-x-imm 0 4 0))
      (emit (a64-add-x-imm 1 5 0))
      (emit (a64-add-x-imm 2 6 0))
      (emit (a64-add-x-imm 3 7 0))
      (emit-imm32 13 (+ +shared+ +mb-aes-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-spin-unlock 9 10 11)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x33: SeSha256Hash(X0=msg_ptr, X1=digest_out_ptr)
    ;;            -> X0=sha_int, X1=sha_err
    (emit (a64-cmp-w-imm 15 +svc-se-sha+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 9 (+ +kdata+ +kd-se-lock+))
      (emit-spin-lock 9 10 11)
      (emit-imm32 10 +se+)
      ;; Copy 16-byte message from EL0 pointer X0 into EL1-only staging buffer
      (emit-imm32 11 (+ +kdata+ +kd-se-in-buf+))
      (emit-copy-words 11 0 4 12)
      ;; Configure SHA-256 (16 bytes = 128 bits, new hash)
      (emit-imm32 12 +se-cfg-sha256+)
      (emit (a64-strw 12 10 #x014))                     ; SE_CONFIG
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x200))                     ; SE_SHA_CONFIG = INIT
      (emit-imm32 12 128)
      (emit (a64-strw 12 10 #x204))                     ; SE_SHA_MSG_LENGTH_0 = 128 bits
      (emit (a64-strw 12 10 #x214))                     ; SE_SHA_MSG_LEFT_0   = 128 bits
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x208))                     ; SE_SHA_MSG_LENGTH_1 = 0
      (emit (a64-strw 12 10 #x218))                     ; SE_SHA_MSG_LEFT_1   = 0
      ;; Point IN_LL -> in-buf (16B)
      (emit-imm32 11 (+ +kdata+ +kd-se-ll-in+))
      (emit-imm32 12 (+ +kdata+ +kd-se-in-buf+))
      (emit (a64-strw 12 11 4))
      (emit (a64-strw 11 10 #x018))                     ; SE_IN_LL_ADDR
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))                     ; SE_OPERATION = START
      (emit (a64-ldrw 4 10 #x010))                      ; X4 = SE_INT_STATUS
      (emit (a64-ldrw 5 10 #x804))                      ; X5 = SE_ERR_STATUS
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))                     ; W1C SE_INT_STATUS
      ;; Read SE_HASH_RESULT_0..7 (#x030..#x04C) to [X1 + 0..28]
      (dotimes (i 8)
        (let ((off (* i 4)))
          (emit (a64-ldrw 12 10 (+ #x030 off)))
          (emit (a64-strw 12 1 off))))
      (emit (a64-add-x-imm 0 4 0))
      (emit (a64-add-x-imm 1 5 0))
      (emit-imm32 13 (+ +shared+ +mb-sha-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-spin-unlock 9 10 11)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x34: RtcRead() -> X0=busy, X1=sec, X2=shadow_sec, X3=ms, X4=tmr_us
    (emit (a64-cmp-w-imm 15 +svc-rtc-read+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 10 +rtc+)
      (emit (a64-ldrw 0 10 #x004))                      ; W0 = APBDEV_RTC_BUSY_0
      (emit (a64-ldrw 3 10 #x010))                      ; W3 = MILLI_SECONDS (latches shadow)
      (emit (a64-ldrw 2 10 #x00C))                      ; W2 = APBDEV_RTC_SHADOW_SECONDS_0
      (emit (a64-ldrw 1 10 #x008))                      ; W1 = APBDEV_RTC_SECONDS_0
      (emit-imm32 10 +tmr+)
      (emit (a64-ldrw 4 10 #x010))                      ; W4 = TMRUS_CNTR_1US
      (emit-imm32 13 (+ +shared+ +mb-rtc-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2770000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun read-words (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128) (w32 (+ +kdata+ (* i 4)) 0))
  ;; Seed live Tegra X1 RTC seconds
  (w32 (+ +rtc+ #x08) +rtc-base-sec+)
  ;; Populate AES-128 key & IV in EL1-only +kdata+
  (dotimes (w 4)
    (w32 (+ +kdata+ +kd-se-key+ (* w 4)) (nth w *aes-key*))
    (w32 (+ +kdata+ +kd-se-iv+  (* w 4)) (nth w *s277-aes-iv*)))
  ;; Initialize SE linked-list descriptors: {count-1=0, addr=in-buf, size=16}
  (w32 (+ +kdata+ +kd-se-ll-in+  0) 0)
  (w32 (+ +kdata+ +kd-se-ll-in+  4) (+ +kdata+ +kd-se-in-buf+))
  (w32 (+ +kdata+ +kd-se-ll-in+  8) 16)
  (w32 (+ +kdata+ +kd-se-ll-out+ 0) 0)
  (w32 (+ +kdata+ +kd-se-ll-out+ 4) (+ +kdata+ +kd-se-ct-buf+))
  (w32 (+ +kdata+ +kd-se-ll-out+ 8) 16)
  ;; Populate per-core 16-byte plaintexts in +pt-base+
  (dotimes (c 4)
    (let ((pt (nth c *core-pts*))
          (base (+ +pt-base+ (* c 16))))
      (dotimes (w 4)
        (w32 (+ base (* w 4)) (nth w pt)))))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 280000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4))

  (let ((ok t))
    (dotimes (c 4)
      (let* ((rb (+ +res-base+ (* c #x100)))
             (ct (read-words (+ rb +rec-ct+) 4))
             (dec (read-words (+ rb +rec-dec+) 4))
             (enc-int (r32 (+ rb +rec-aes-enc-int+)))
             (enc-err (r32 (+ rb +rec-aes-enc-err+)))
             (dec-int (r32 (+ rb +rec-aes-dec-int+)))
             (dec-err (r32 (+ rb +rec-aes-dec-err+))))
        (when (or (not (equal ct (nth c *core-cts*)))
                  (not (equal dec (nth c *core-pts*)))
                  (zerop (logand enc-int +se-int-done+))
                  (/= enc-err 0)
                  (zerop (logand dec-int +se-int-done+))
                  (/= dec-err 0))
          (setq ok nil))))
    (check "Tegra SE AES-128-CBC round-trip (SVC #0x32) bit-exact on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-aes-cnt+)))
           (list t 4)))

  (let ((ok t))
    (dotimes (c 4)
      (let* ((rb (+ +res-base+ (* c #x100)))
             (sha (read-words (+ rb +rec-sha+) 8))
             (sha-int (r32 (+ rb +rec-sha-int+)))
             (sha-err (r32 (+ rb +rec-sha-err+))))
        (when (or (not (equal sha (nth c *core-shas*)))
                  (zerop (logand sha-int +se-int-done+))
                  (/= sha-err 0))
          (setq ok nil))))
    (check "Tegra SE SHA-256 (SVC #0x33) bit-exact on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-sha-cnt+)))
           (list t 4)))

  (let ((ok t))
    (dotimes (c 4)
      (let* ((rb (+ +res-base+ (* c #x100)))
             (busy (r32 (+ rb +rec-rtc-busy+)))
             (sec (r32 (+ rb +rec-rtc-sec+)))
             (shadow (r32 (+ rb +rec-rtc-shadow+)))
             (ms (r32 (+ rb +rec-rtc-ms+)))
             (tmr (r32 (+ rb +rec-tmr-us+)))
             (magic (r32 (+ rb +rec-magic+)))
             (cid (r32 (+ rb +rec-core-id+))))
        (when (or (/= busy 0)
                  (< sec +rtc-base-sec+)
                  (< shadow +rtc-base-sec+)
                  (>= ms 1000)
                  (not (>= tmr 0))
                  (/= magic (logior +done-magic+ c))
                  (/= cid c))
          (setq ok nil))))
    (check "Tegra RTC + TMRUS (SVC #0x34) verified on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-rtc-cnt+)))
           (list t 4)))

  (check "4-core ExitProcess, PMC_SCRATCH3/4, zero unexpected faults"
         (list (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 4 1 4 +done-mark+
               0 0 0))

  (when (zerop *fails*)
    (format t "nx_coldboot_smp4_horizon_tegra_se_aes_sha_rtc_slice277: all passed~%")))

(run-test)
