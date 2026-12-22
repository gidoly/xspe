;;;; coldboot_smp4_a64_crc32_crypto_ext_slice266.lisp - Slice 266:
;;;;   Live 4-Core SMP BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t
;;;;   AArch64 CRC32/CRC32C (8/16/32/64-bit) + PMULL/PMULL2 + AES/SHA-256 Suite
;;;;   1) Enable CPTR_EL3=0, CPTR_EL2=0, CPACR_EL1=#x00300000 (FPEN=11).
;;;;   2) On all 4 cores in EL1h (outputs at +shared+ + #x400 + core_id * #x100):
;;;;      - Chained CRC32B/H/W/X (IEEE 802.3, per-core inputs)
;;;;      - Chained CRC32CB/H/W/X (Castagnoli, per-core inputs)
;;;;      - PMULL/PMULL2 (8B->8H, 16B->8H, 1D->1Q, 2D->1Q)
;;;;      - FIPS-197 AES-128 full 10-round AESE/AESMC encrypt + AESD/AESIMC decrypt
;;;;      - SHA256H / SHA256H2 / SHA256SU0 / SHA256SU1
;;;;   3) Clean EL0t SVC #0x7F completion, PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2660000,
;;;;      zero unexpected faults, zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-crc32-crypto-ext-slice266
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-crc32-crypto-ext-slice266)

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
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)

;; TZRAM layout (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +data-base+     #x80022000)

;; EL2 / EL0 layout
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050A00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Control register & protocol constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2660004)
(defconstant +done-mark+     #xD2660000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+      #x000)
(defconstant +mb-el2-cur+      #x010)
(defconstant +mb-el1-cur+      #x020)
(defconstant +mb-el0-spsr+     #x030)
(defconstant +mb-done-esr+     #x040)
(defconstant +mb-cpacr-el1+    #x050)
(defconstant +mb-svc-done-cnt+ #x060) ; scalar
(defconstant +mb-done-flag+    #x064) ; scalar
(defconstant +mb-unexp-cnt+    #x068) ; scalar
(defconstant +mb-unexp-esr+    #x06C) ; scalar
(defconstant +mb-unexp-el+     #x070) ; scalar

;; Input offsets (+data-base+)
(defconstant +in-crc-base+   #x000) ; 4 cores x #x20: seed, vb, vh, vw, vx_lo, vx_hi
(defconstant +in-pmull-a+    #x080) ; 16B
(defconstant +in-pmull-b+    #x090) ; 16B
(defconstant +in-aes-pt+     #x0A0) ; 16B
(defconstant +in-aes-rk+     #x0B0) ; 11 x 16B = #xB0 (#x0B0..#x15F)
(defconstant +in-sha-h0+     #x160) ; 16B
(defconstant +in-sha-h1+     #x170) ; 16B
(defconstant +in-sha-m0+     #x180) ; 16B
(defconstant +in-sha-m1+     #x190) ; 16B
(defconstant +in-sha-m2+     #x1A0) ; 16B
(defconstant +in-sha-m3+     #x1B0) ; 16B
(defconstant +in-sha-k0+     #x1C0) ; 16B
(defconstant +in-sha-k1+     #x1D0) ; 16B

;; Per-core output offsets (+res-base+ + core_id * #x100)
(defconstant +out-crc32+     #x00) ; 4 words: b, h, w, x
(defconstant +out-crc32c+    #x10) ; 4 words: cb, ch, cw, cx
(defconstant +out-pmull-8b+  #x20) ; 16B (8H from 8B)
(defconstant +out-pmull2-8b+ #x30) ; 16B (8H from 16B)
(defconstant +out-pmull-1d+  #x40) ; 16B (1Q from 1D)
(defconstant +out-pmull2-1d+ #x50) ; 16B (1Q from 2D)
(defconstant +out-aes-ct+    #x60) ; 16B (AES-128 ciphertext)
(defconstant +out-aes-pt+    #x70) ; 16B (AES-128 round-trip plaintext)
(defconstant +out-sha-s0+    #x80) ; 16B (SHA256H output)
(defconstant +out-sha-s1+    #x90) ; 16B (SHA256H2 output)
(defconstant +out-sha-wnext+ #xA0) ; 16B (SHA256SU0/SU1 output W[16..19])

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun put-u32s (base vals)
  (let ((off 0))
    (dolist (v vals)
      (w32 (+ base off) v)
      (incf off 4))))
(defun read-vec4 (base)
  (list (r32 base) (r32 (+ base 4)) (r32 (+ base 8)) (r32 (+ base 12))))

;; ARM7TDMI self-branch
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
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
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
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
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))

;; AdvSIMD / CRC32 / PMULL / AES / SHA-256 encoders (verified vs enc.lisp)
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-orr-v16b (rd rn rm)    (logior #x4EA01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-v16b (rd rn)       (a64-orr-v16b rd rn rn))
(defun a64-eor-v16b (rd rn rm)    (logior #x6E201C00 (ash rm 16) (ash rn 5) rd))
(defun a64-add-v4s (rd rn rm)     (logior #x4EA08400 (ash rm 16) (ash rn 5) rd))

(defun a64-crc32 (rd rn rm sz)    (logior #x1AC04000 (ash rm 16) (ash (logand sz 3) 10) (ash rn 5) rd))
(defun a64-crc32x (rd rn rm)      (logior #x9AC04C00 (ash rm 16) (ash rn 5) rd))
(defun a64-crc32c (rd rn rm sz)   (logior #x1AC05000 (ash rm 16) (ash (logand sz 3) 10) (ash rn 5) rd))
(defun a64-crc32cx (rd rn rm)     (logior #x9AC05C00 (ash rm 16) (ash rn 5) rd))

(defun a64-pmull-8b (rd rn rm)    (logior #x0E20E000 (ash rm 16) (ash rn 5) rd))
(defun a64-pmull2-8b (rd rn rm)   (logior #x4E20E000 (ash rm 16) (ash rn 5) rd))
(defun a64-pmull-1d (rd rn rm)    (logior #x0EE0E000 (ash rm 16) (ash rn 5) rd))
(defun a64-pmull2-1d (rd rn rm)   (logior #x4EE0E000 (ash rm 16) (ash rn 5) rd))

(defun a64-aese (rd rn)           (logior #x4E284800 (ash rn 5) rd))
(defun a64-aesd (rd rn)           (logior #x4E285800 (ash rn 5) rd))
(defun a64-aesmc (rd rn)          (logior #x4E286800 (ash rn 5) rd))
(defun a64-aesimc (rd rn)         (logior #x4E287800 (ash rn 5) rd))

(defun a64-sha256h (rd rn rm)     (logior #x5E004000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256h2 (rd rn rm)    (logior #x5E005000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256su0 (rd rn)      (logior #x5E282800 (ash rn 5) rd))
(defun a64-sha256su1 (rd rn rm)   (logior #x5E006000 (ash rm 16) (ash rn 5) rd))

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
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *emit-pc*) -2)))))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (logior #xE5901000 (logand (* addr-idx 4) #xFFF)))
  (emit (logior #xE5902000 (logand (* val-idx 4) #xFFF)))
  (emit #xE5812000))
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

;; Seed inputs
(defun seed-inputs ()
  ;; Per-core CRC32 / CRC32C inputs
  (dotimes (c 4)
    (let* ((base (+ +data-base+ +in-crc-base+ (* c #x20)))
           (seed (logand (+ #xA5000266 c) #xFFFFFFFF))
           (vb   (logand (+ #x5A (* c #x11)) #xFF))
           (vh   (logand (logxor #xBEEF (* c #x0101)) #xFFFF))
           (vw   (logand (+ #xCAFEBABE (* c #x100)) #xFFFFFFFF))
           (vx   (logand (+ #x0123456789ABCDEF (* c #x01010101)) #xFFFFFFFFFFFFFFFF)))
      (put-u32s base (list seed vb vh vw
                           (logand vx #xFFFFFFFF)
                           (logand (ash vx -32) #xFFFFFFFF)))))
  ;; PMULL inputs
  (put-u32s (+ +data-base+ +in-pmull-a+) '(#xC3D2E1F0 #x8796A5B4 #x4B5A6978 #x0F1E2D3C))
  (put-u32s (+ +data-base+ +in-pmull-b+) '(#xDDEEFF01 #x99AABBCC #x55667788 #x11223344))
  ;; AES-128 FIPS-197 Appendix B plaintext & 11 round keys (LE 32-bit words)
  (put-u32s (+ +data-base+ +in-aes-pt+)  '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
  (put-u32s (+ +data-base+ +in-aes-rk+)
            '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09   ; RK0
              #x17FEFAA0 #xB12C5488 #x3939A323 #x05766C2A   ; RK1
              #xF295C2F2 #x43B9967A #x7A803559 #x7FF65973   ; RK2
              #x7D47803D #x3EFE1647 #x447E231E #x3B887A6D   ; RK3
              #x41A544EF #x7F5B52A8 #x3B2571B6 #x00AD0BDB   ; RK4
              #xF8C6D1D4 #x879D837C #xBCB8F2CA #xBC15F911   ; RK5
              #x7AA3886D #xFD3E0B11 #x4186F9DB #xFD9300CA   ; RK6
              #x0EF7544E #xF3C95F5F #xB24FA684 #x4FDCA64E   ; RK7
              #x2173D2EA #xD2BA8DB5 #x60F52B31 #x2F298D7F   ; RK8
              #xF36677AC #x21DCFA19 #x4129D128 #x6E005C57   ; RK9
              #xA8F914D0 #x8925EEC9 #xC80C3FE1 #xA60C63B6)) ; RK10
  ;; SHA-256 initial state & "abc" block + K[0..7]
  (put-u32s (+ +data-base+ +in-sha-h0+) '(#x6A09E667 #xBB67AE85 #x3C6EF372 #xA54FF53A))
  (put-u32s (+ +data-base+ +in-sha-h1+) '(#x510E527F #x9B05688C #x1F83D9AB #x5BE0CD19))
  (put-u32s (+ +data-base+ +in-sha-m0+) '(#x61626380 #x00000000 #x00000000 #x00000000))
  (put-u32s (+ +data-base+ +in-sha-m1+) '(#x00000000 #x00000000 #x00000000 #x00000000))
  (put-u32s (+ +data-base+ +in-sha-m2+) '(#x00000000 #x00000000 #x00000000 #x00000000))
  (put-u32s (+ +data-base+ +in-sha-m3+) '(#x00000000 #x00000000 #x00000000 #x00000018))
  (put-u32s (+ +data-base+ +in-sha-k0+) '(#x428A2F98 #x71374491 #xB5C0FBCF #xE9B5DBA5))
  (put-u32s (+ +data-base+ +in-sha-k1+) '(#x3956C25B #x59F111F1 #x923F82A4 #xAB1C5ED5)))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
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

;; Stage 2a: 4-Core CCPLEX EL3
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
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +scr-el3-ns+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3
  (emit (a64-isb))
  ;; Core 0 wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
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

;; Stage 2b: 4-Core NS EL2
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

;; Stage 2c: 4-Core EL0t (clean SVC #0x7F only; no MPIDR_EL1 read in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2d: 4-Core EL1h CRC32/CRC32C + PMULL/PMULL2 + AES-128 + SHA-256 suite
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
  ;; Enable FP/SIMD/Crypto
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1 = #x00300000
  (emit (a64-isb))
  (emit (a64-mrs 3 0 1 0 2 9))
  (emit (a64-strw 9 21 +mb-cpacr-el1+))

  ;; X22 = +res-base+ + core_id * #x100
  (emit-imm32 22 +res-base+)
  (emit (a64-add-x-lsl 22 22 19 8))
  ;; X23 = +data-base+
  (emit-imm32 23 +data-base+)
  ;; X24 = per-core CRC input base (+data-base+ + core_id * #x20)
  (emit (a64-add-x-lsl 24 23 19 5))

  ;; 1) Chained CRC32B/H/W/X (IEEE 802.3) & CRC32CB/H/W/X (Castagnoli)
  (emit (a64-ldrw 10 24 #x00))                          ; seed
  (emit (a64-ldrw 11 24 #x04))                          ; vb
  (emit (a64-ldrw 12 24 #x08))                          ; vh
  (emit (a64-ldrw 13 24 #x0C))                          ; vw
  (emit (a64-ldrx 14 24 #x10))                          ; vx (64-bit)
  ;; IEEE
  (emit (a64-crc32 15 10 11 0))                         ; CRC32B
  (emit (a64-strw 15 22 (+ +out-crc32+ 0)))
  (emit (a64-crc32 15 15 12 1))                         ; CRC32H
  (emit (a64-strw 15 22 (+ +out-crc32+ 4)))
  (emit (a64-crc32 15 15 13 2))                         ; CRC32W
  (emit (a64-strw 15 22 (+ +out-crc32+ 8)))
  (emit (a64-crc32x 15 15 14))                          ; CRC32X
  (emit (a64-strw 15 22 (+ +out-crc32+ 12)))
  ;; Castagnoli
  (emit (a64-crc32c 15 10 11 0))                        ; CRC32CB
  (emit (a64-strw 15 22 (+ +out-crc32c+ 0)))
  (emit (a64-crc32c 15 15 12 1))                        ; CRC32CH
  (emit (a64-strw 15 22 (+ +out-crc32c+ 4)))
  (emit (a64-crc32c 15 15 13 2))                        ; CRC32CW
  (emit (a64-strw 15 22 (+ +out-crc32c+ 8)))
  (emit (a64-crc32cx 15 15 14))                         ; CRC32CX
  (emit (a64-strw 15 22 (+ +out-crc32c+ 12)))

  ;; 2) PMULL / PMULL2 (8B->8H, 16B->8H, 1D->1Q, 2D->1Q)
  (emit (a64-ldr-q 0 23 +in-pmull-a+))
  (emit (a64-ldr-q 1 23 +in-pmull-b+))
  (emit (a64-pmull-8b 2 0 1))
  (emit (a64-str-q 2 22 +out-pmull-8b+))
  (emit (a64-pmull2-8b 3 0 1))
  (emit (a64-str-q 3 22 +out-pmull2-8b+))
  (emit (a64-pmull-1d 4 0 1))
  (emit (a64-str-q 4 22 +out-pmull-1d+))
  (emit (a64-pmull2-1d 5 0 1))
  (emit (a64-str-q 5 22 +out-pmull2-1d+))

  ;; 3) FIPS-197 AES-128 full 10-round encrypt (AESE/AESMC) + decrypt (AESD/AESIMC)
  (emit (a64-ldr-q 0 23 +in-aes-pt+))
  (dotimes (r 9)
    (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* r 16))))
    (emit (a64-aese 0 1))
    (emit (a64-aesmc 0 0)))
  (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 9 16))))
  (emit (a64-aese 0 1))
  (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 10 16))))
  (emit (a64-eor-v16b 0 0 1))
  (emit (a64-str-q 0 22 +out-aes-ct+))
  ;; Equivalent Inverse Cipher decrypt using AESD / AESIMC
  (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 10 16))))
  (emit (a64-aesd 0 1))
  (emit (a64-aesimc 0 0))
  (loop for r from 9 downto 2 do
    (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* r 16))))
    (emit (a64-aesimc 1 1))
    (emit (a64-aesd 0 1))
    (emit (a64-aesimc 0 0)))
  (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 1 16))))
  (emit (a64-aesimc 1 1))
  (emit (a64-aesd 0 1))
  (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ 0)))
  (emit (a64-eor-v16b 0 0 1))
  (emit (a64-str-q 0 22 +out-aes-pt+))

  ;; 4) SHA-256 (SHA256H / SHA256H2 / SHA256SU0 / SHA256SU1)
  (emit (a64-ldr-q 0 23 +in-sha-h0+))                   ; s0
  (emit (a64-ldr-q 1 23 +in-sha-h1+))                   ; s1
  (emit (a64-ldr-q 2 23 +in-sha-m0+))                   ; M0
  (emit (a64-ldr-q 3 23 +in-sha-m1+))                   ; M1
  (emit (a64-ldr-q 4 23 +in-sha-m2+))                   ; M2
  (emit (a64-ldr-q 5 23 +in-sha-m3+))                   ; M3
  (emit (a64-ldr-q 6 23 +in-sha-k0+))                   ; K0
  (emit (a64-ldr-q 7 23 +in-sha-k1+))                   ; K1
  ;; Round group 0: W = M0 + K0
  (emit (a64-add-v4s 8 2 6))
  (emit (a64-mov-v16b 9 0))
  (emit (a64-sha256h 0 1 8))
  (emit (a64-sha256h2 1 9 8))
  ;; Message schedule W[16..19] via SU0 + SU1
  (emit (a64-mov-v16b 10 2))
  (emit (a64-sha256su0 10 3))
  (emit (a64-sha256su1 10 4 5))
  (emit (a64-str-q 10 22 +out-sha-wnext+))
  ;; Round group 1: W = W[16..19] + K1
  (emit (a64-add-v4s 8 10 7))
  (emit (a64-mov-v16b 9 0))
  (emit (a64-sha256h 0 1 8))
  (emit (a64-sha256h2 1 9 8))
  (emit (a64-str-q 0 22 +out-sha-s0+))
  (emit (a64-str-q 1 22 +out-sha-s1+))

  ;; Drop EL1h -> EL0t
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; EL1 Lower-EL AArch64 Sync handler (SVC #0x7F completion)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; safe in EL1
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; EC
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))
    (emit (a64-cmp-w-imm 28 +svc-imm-done+))
    (let ((b-unexp2 *emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*)) (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2660000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 64)  (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (seed-inputs)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 80000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h with CPACR_EL1 FPEN=11"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-cpacr-el1+ 0)) (r32 (+ +shared+ +mb-cpacr-el1+ 4))
               (r32 (+ +shared+ +mb-cpacr-el1+ 8)) (r32 (+ +shared+ +mb-cpacr-el1+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+))

  (let ((want-ieee '((#x2FCA7C85 #xEA780F7B #xD4B13DCA #xAE28BB0A)
                     (#x09134C29 #xA00FEB3C #x8B2C08BA #x2D4E8E9A)
                     (#x1A7FD47F #x001E1B8D #x1B66C4E8 #xD2D470FB)
                     (#xA7C22663 #xDBC6698A #x88E66E13 #x30B5F8A5)))
        (want-cast '((#x7D058663 #x926734E6 #x470DE006 #x4A9BB822)
                     (#x4DE6CFD2 #xE248A90C #x946D0FD6 #x5EDF39F1)
                     (#xD7615072 #x8D0CB12E #x4E641764 #xB91A12B7)
                     (#x240F3F07 #xB161DB5E #x12DDF13A #xD2DC130E)))
        (ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-crc32+))  (nth c want-ieee)))
                  (not (equal (read-vec4 (+ rb +out-crc32c+)) (nth c want-cast))))
          (setq ok nil))))
    (check "4-core chained CRC32 (B/H/W/X) and CRC32C (B/H/W/X)" ok t))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-pmull-8b+))  '(#x5F5F00F0 #x58A743BC #x48B77070 #x4F4F5C5C)))
                  (not (equal (read-vec4 (+ rb +out-pmull2-8b+)) '(#x10EF3FC0 #x17171C1C #x07070FF0 #x00FF03FC)))
                  (not (equal (read-vec4 (+ rb +out-pmull-1d+))  '(#x937DB1F0 #x2F3E0DE4 #xB758B7D7 #x4F5F4F87)))
                  (not (equal (read-vec4 (+ rb +out-pmull2-1d+)) '(#x1F0F1FC0 #xE708E7D0 #xF8F8F817 #x00FF0007))))
          (setq ok nil))))
    (check "4-core PMULL/PMULL2 (8B->8H, 16B->8H, 1D->1Q, 2D->1Q)" ok t))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-aes-ct+))    '(#x1D842539 #xFB09DC02 #x978511DC #x320B6A19)))
                  (not (equal (read-vec4 (+ rb +out-aes-pt+))    '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0)))
                  (not (equal (read-vec4 (+ rb +out-sha-s0+))    '(#x5968252A #x6154BED6 #x38A8F88A #x65A2FDEA)))
                  (not (equal (read-vec4 (+ rb +out-sha-s1+))    '(#x90FAA231 #xCADD360C #xCF849E56 #xA51005C5)))
                  (not (equal (read-vec4 (+ rb +out-sha-wnext+)) '(#x61626380 #x000F0000 #x7DA86405 #x600003C6))))
          (setq ok nil))))
    (check "4-core AES-128 (AESE/AESMC + AESD/AESIMC) and SHA-256 (H/H2/SU0/SU1)" ok t))

  (check "EL0t SVC #0x7F completion, PMC_SCRATCH3/4 marker, zero faults, no unmapped SoC"
         (list (r32 (+ +shared+ +mb-el0-spsr+ 0)) (r32 (+ +shared+ +mb-el0-spsr+ 4))
               (r32 (+ +shared+ +mb-el0-spsr+ 8)) (r32 (+ +shared+ +mb-el0-spsr+ 12))
               (r32 (+ +shared+ +mb-done-esr+ 0)) (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8)) (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 0 0 0 0
               +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+
               4 1 4 +done-mark+
               0 0 0))

  (when (zerop *fails*)
    (format t "nx_coldboot_smp4_a64_crc32_crypto_ext_slice266: all passed~%")))

(run-test)
