;;;; coldboot_smp4_a64_crypto_crc_wfe_slice238.lisp - Switch/NX LLE Slice 238:
;;;; Live 4-Core SMP AArch64 Crypto Extensions + CRC32/CRC32C + Cross-Core WFE/SEV:
;;;;   - Cold-boots all 4 CCPLEX cores from BPMP -> EL3 -> EL2 -> EL1h -> EL0t.
;;;;   - Enables FP/SIMD/Crypto via CPTR_EL3=0, CPTR_EL2=0, CPACR_EL1.FPEN=3.
;;;;   - Enables EL0 WFE via SCTLR_EL1.nTWE=1 (with MMU Normal memory).
;;;;   - Core 0 (EL0t): Live 10-round FIPS-197 AES-128 encrypt (AESE/AESMC) +
;;;;     decrypt (AESD/AESIMC) round-trip, then signals Core 3 via DMB SY + SEV.
;;;;   - Core 1 (EL0t): Live FIPS 180-4 SHA-256 compression on "abc" using
;;;;     SHA256H / SHA256H2 / SHA256SU0 / SHA256SU1.
;;;;   - Core 2 (EL0t): Live PMULL / PMULL2 (64x64->128 carry-less multiply) +
;;;;     CRC32B / CRC32H / CRC32W / CRC32X + CRC32CB / CRC32CH / CRC32CW / CRC32CX.
;;;;   - Core 3 (EL0t): Cross-core SEVL/WFE wait for Core 0's SEV, then live
;;;;     FIPS 180-4 SHA-1 compression on "abc" using SHA1C/P/M/H/SU0/SU1.
;;;;   - Verifies PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2380000, zero unexpected faults,
;;;;     and zero unmapped SoC accesses.
;;;;
;;;; Note: Never reads MPIDR_EL1 from EL0 (core ID is passed in X19 from EL3).
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-coldboot-smp4-a64-crypto-crc-wfe-slice238
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-a64-crypto-crc-wfe-slice238)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn (format t "FAIL ~a: got ~s want ~s~%" label got want) (fail))))

;; Hardware addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)

;; TZRAM (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM (EL1h, EL2h, EL0t, shared mailbox, crypto inputs/outputs)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el1h+ #x80014800)
(defconstant +el1-sync-el0t+ #x80014900)
(defconstant +el1-unexp+     #x80014D00)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000)
(defconstant +data-base+     #x80021000) ; crypto input tables
(defconstant +out-base+      #x80022000) ; crypto output buffers
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Crypto input table offsets from +data-base+
(defconstant +in-aes-pt+     #x000) ; 16 bytes
(defconstant +in-aes-rk+     #x010) ; 11 * 16 = 176 bytes (#x010..#x0BF)
(defconstant +in-sha256-h+   #x100) ; 32 bytes (H0..H7)
(defconstant +in-sha256-msg+ #x120) ; 64 bytes (16 uint32 words)
(defconstant +in-sha256-k+   #x160) ; 256 bytes (64 uint32 words)
(defconstant +in-pmull-a+    #x260) ; 16 bytes
(defconstant +in-pmull-b+    #x270) ; 16 bytes
(defconstant +in-sha1-h+     #x280) ; 16 bytes (H0..H3) + H4 at #x290
(defconstant +in-sha1-msg+   #x2A0) ; 64 bytes (16 uint32 words)
(defconstant +in-sha1-k+     #x2E0) ; 16 bytes (4 uint32 words)

;; Crypto output buffer offsets from +out-base+
(defconstant +out-aes-ct+    #x000) ; 16 bytes (Core 0)
(defconstant +out-aes-pt+    #x010) ; 16 bytes (Core 0)
(defconstant +out-sha256+    #x020) ; 32 bytes (Core 1)
(defconstant +out-pmull-lo+  #x040) ; 16 bytes (Core 2)
(defconstant +out-pmull-hi+  #x050) ; 16 bytes (Core 2)
(defconstant +out-crc32+     #x060) ; 16 bytes (b, h, w, x) (Core 2)
(defconstant +out-crc32c+    #x070) ; 16 bytes (b, h, w, x) (Core 2)
(defconstant +out-sha1+      #x080) ; 20 bytes (H0..H4) (Core 3)

;; Boot & completion constants
(defconstant +scr-el3-init+  #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2380004)
(defconstant +done-mark+     #xD2380000)
(defconstant +sev-magic+     #x5E70C0DE)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, imm16=0x07F

;; Mailbox offsets from +shared+
(defconstant +mb-el3-cur+      #x000) ; 4 words
(defconstant +mb-el2-cur+      #x010) ; 4 words
(defconstant +mb-el1-cur+      #x020) ; 4 words
(defconstant +mb-el0-seen+     #x030) ; 4 words
(defconstant +mb-el0-spsr+     #x040) ; 4 words
(defconstant +mb-done-esr+     #x050) ; 4 words
(defconstant +mb-c3-wfe-ready+ #x060) ; Core 3 sets 1 before WFE wait
(defconstant +mb-c0-go+        #x064) ; Core 0 writes +sev-magic+ before SEV
(defconstant +mb-c3-go-seen+   #x068) ; Core 3 writes observed +mb-c0-go+
(defconstant +mb-c0-aes-done+  #x06C) ; Core 0 sets 1 after AES round-trip
(defconstant +mb-c1-sha-done+  #x070) ; Core 1 sets 1 after SHA-256
(defconstant +mb-c2-crc-done+  #x074) ; Core 2 sets 1 after PMULL+CRC32
(defconstant +mb-c3-sha-done+  #x078) ; Core 3 sets 1 after SHA-1
(defconstant +mb-svc-done-cnt+ #x1D0)
(defconstant +mb-done-flag+    #x1D4)
(defconstant +mb-unexp-cnt+    #x1D8)
(defconstant +mb-unexp-esr+    #x1DC)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun put-words (base words)
  (let ((off 0))
    (declare (type u64 base) (type u32 off))
    (dolist (w words)
      (w32 (+ base off) w)
      (setq off (+ off 4)))))

;; ARM7TDMI encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 scalar & system encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-wfe ()                 #xD503205F)
(defun a64-sev ()                 #xD503209F)
(defun a64-sevl ()                #xD50320BF)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-dmb-sy ()              #xD5033FBF)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-x (rd rn sh)       (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

;; AArch64 FP/SIMD, Crypto, PMULL & CRC32 encoders
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldr-s (rt rn off)      (logior #xBD400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-s (rt rn off)      (logior #xBD000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-orr-v16b (rd rn rm)    (logior #x4EA01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-v16b (rd rn)       (a64-orr-v16b rd rn rn))
(defun a64-eor-v16b (rd rn rm)    (logior #x6E201C00 (ash rm 16) (ash rn 5) rd))
(defun a64-add-v4s (rd rn rm)     (logior #x4EA08400 (ash rm 16) (ash rn 5) rd))
(defun a64-dup-v4s (rd rn)        (logior #x4E040C00 (ash rn 5) rd))

(defun a64-aese (rd rn)           (logior #x4E284800 (ash rn 5) rd))
(defun a64-aesd (rd rn)           (logior #x4E285800 (ash rn 5) rd))
(defun a64-aesmc (rd rn)          (logior #x4E286800 (ash rn 5) rd))
(defun a64-aesimc (rd rn)         (logior #x4E287800 (ash rn 5) rd))

(defun a64-sha256h (rd rn rm)     (logior #x5E004000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256h2 (rd rn rm)    (logior #x5E005000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256su0 (rd rn)      (logior #x5E282800 (ash rn 5) rd))
(defun a64-sha256su1 (rd rn rm)   (logior #x5E006000 (ash rm 16) (ash rn 5) rd))

(defun a64-sha1c (rd rn rm)       (logior #x5E000000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha1p (rd rn rm)       (logior #x5E001000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha1m (rd rn rm)       (logior #x5E002000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha1h (rd rn)          (logior #x5E280800 (ash rn 5) rd))
(defun a64-sha1su0 (rd rn rm)     (logior #x5E003000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha1su1 (rd rn)        (logior #x5E281800 (ash rn 5) rd))

(defun a64-pmull (rd rn rm)       (logior #x0EE0E000 (ash rm 16) (ash rn 5) rd))
(defun a64-pmull2 (rd rn rm)      (logior #x4EE0E000 (ash rm 16) (ash rn 5) rd))

(defun a64-crc32 (rd rn rm sz)    (logior #x1AC04000 (ash rm 16) (ash (logand sz 3) 10) (ash rn 5) rd))
(defun a64-crc32x (rd rn rm)      (logior #x9AC04C00 (ash rm 16) (ash rn 5) rd))
(defun a64-crc32c (rd rn rm sz)   (logior #x1AC05000 (ash rm 16) (ash (logand sz 3) 10) (ash rn 5) rd))
(defun a64-crc32cx (rd rn rm)     (logior #x9AC05C00 (ash rm 16) (ash rn 5) rd))

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u64 addr) (type u32 insn))
  (w32 addr insn))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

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

(defun emit-vec-branch (base off target)
  (let ((pc (+ base off)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 0 5 2 0 25))                         ; ESR_EL1
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Stage 0: Populate crypto input tables in DRAM
(defun init-crypto-inputs ()
  ;; AES-128 FIPS-197 Appendix B plaintext & 11 round keys (LE 32-bit words)
  (put-words (+ +data-base+ +in-aes-pt+)
             '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
  (put-words (+ +data-base+ +in-aes-rk+)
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
  ;; SHA-256 initial state H[0..7]
  (put-words (+ +data-base+ +in-sha256-h+)
             '(#x6A09E667 #xBB67AE85 #x3C6EF372 #xA54FF53A
               #x510E527F #x9B05688C #x1F83D9AB #x5BE0CD19))
  ;; SHA-256 / SHA-1 message block for "abc" (16 big-endian words)
  (let ((abc-block '(#x61626380 #x00000000 #x00000000 #x00000000
                     #x00000000 #x00000000 #x00000000 #x00000000
                     #x00000000 #x00000000 #x00000000 #x00000000
                     #x00000000 #x00000000 #x00000000 #x00000018)))
    (put-words (+ +data-base+ +in-sha256-msg+) abc-block)
    (put-words (+ +data-base+ +in-sha1-msg+) abc-block))
  ;; SHA-256 K[0..63]
  (put-words (+ +data-base+ +in-sha256-k+)
             '(#x428A2F98 #x71374491 #xB5C0FBCF #xE9B5DBA5
               #x3956C25B #x59F111F1 #x923F82A4 #xAB1C5ED5
               #xD807AA98 #x12835B01 #x243185BE #x550C7DC3
               #x72BE5D74 #x80DEB1FE #x9BDC06A7 #xC19BF174
               #xE49B69C1 #xEFBE4786 #x0FC19DC6 #x240CA1CC
               #x2DE92C6F #x4A7484AA #x5CB0A9DC #x76F988DA
               #x983E5152 #xA831C66D #xB00327C8 #xBF597FC7
               #xC6E00BF3 #xD5A79147 #x06CA6351 #x14292967
               #x27B70A85 #x2E1B2138 #x4D2C6DFC #x53380D13
               #x650A7354 #x766A0ABB #x81C2C92E #x92722C85
               #xA2BFE8A1 #xA81A664B #xC24B8B70 #xC76C51A3
               #xD192E819 #xD6990624 #xF40E3585 #x106AA070
               #x19A4C116 #x1E376C08 #x2748774C #x34B0BCB5
               #x391C0CB3 #x4ED8AA4A #x5B9CCA4F #x682E6FF3
               #x748F82EE #x78A5636F #x84C87814 #x8CC70208
               #x90BEFFFA #xA4506CEB #xBEF9A3F7 #xC67178F2))
  ;; PMULL operands (lane 0 = lo64, lane 1 = hi64, little-endian uint32 pairs)
  (put-words (+ +data-base+ +in-pmull-a+)
             '(#x89ABCDEF #x01234567 #xEF8A2C3B #x66E94BD4))
  (put-words (+ +data-base+ +in-pmull-b+)
             '(#x76543210 #xFEDCBA98 #xCA342B2E #x884CFA59))
  ;; SHA-1 initial state H[0..4] and K[0..3]
  (put-words (+ +data-base+ +in-sha1-h+)
             '(#x67452301 #xEFCDAB89 #x98BADCFE #x10325476
               #xC3D2E1F0))
  (put-words (+ +data-base+ +in-sha1-k+)
             '(#x5A827999 #x6ED9EBA1 #x8F1BBCDC #xCA62C1D6)))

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
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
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

;; Stage 2a: 4-Core CCPLEX EL3 (+tzram+) -> EL2h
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
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0 (TFP=0)
  (emit (a64-msr 3 6 1 3 1 9))                          ; MDCR_EL3 = 0
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | NS
  ;; Core 0 releases Cores 1..3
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
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h (+el2-entry+) -> EL1h
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit (a64-movz 9 #x8000 1))                          ; HCR_EL2 = RW(31)
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0 (TFP=0)
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Helper: Core 0 EL0 workload (AES-128 enc+dec round-trip + SEV wake to Core 3)
(defun emit-core0-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  ;; Load plaintext into V0 and round keys RK0..RK10 into V1..V11
  (emit (a64-ldr-q 0 22 +in-aes-pt+))
  (dotimes (r 11)
    (emit (a64-ldr-q (+ 1 r) 22 (+ +in-aes-rk+ (* r 16)))))
  ;; AES-128 encrypt: 9x (AESE, AESMC) + AESE(RK9) + EOR(RK10)
  (dotimes (r 9)
    (emit (a64-aese 0 (+ 1 r)))
    (emit (a64-aesmc 0 0)))
  (emit (a64-aese 0 10))
  (emit (a64-eor-v16b 0 0 11))
  (emit (a64-str-q 0 23 +out-aes-ct+))
  ;; AES-128 decrypt: AESD(RK10)+AESIMC, 8x (AESD(AESIMC(RKr))+AESIMC), AESD(AESIMC(RK1))+EOR(RK0)
  (emit (a64-aesd 0 11))
  (emit (a64-aesimc 0 0))
  (loop for r from 9 downto 2 do
    (emit (a64-aesimc 12 (+ 1 r)))
    (emit (a64-aesd 0 12))
    (emit (a64-aesimc 0 0)))
  (emit (a64-aesimc 12 2))
  (emit (a64-aesd 0 12))
  (emit (a64-eor-v16b 0 0 1))
  (emit (a64-str-q 0 23 +out-aes-pt+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c0-aes-done+))
  ;; Wait until Core 3 signals WFE ready, then write +sev-magic+ and send SEV
  (let ((wait-lbl *emit-pc*))
    (emit (a64-ldrw 9 20 +mb-c3-wfe-ready+))
    (emit (a64-cbz-w 9 (ash (- wait-lbl *emit-pc*) -2))))
  (emit-imm32 9 +sev-magic+)
  (emit (a64-strw 9 20 +mb-c0-go+))
  (emit (a64-dmb-sy))
  (emit (a64-sev)))

;; Helper: Core 1 EL0 workload (SHA-256 compression on "abc")
(defun emit-core1-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  ;; V0=H[0..3], V1=H[4..7], V2=a0 (copy of V0), V3=a1 (copy of V1)
  (emit (a64-ldr-q 0 22 +in-sha256-h+))
  (emit (a64-ldr-q 1 22 (+ +in-sha256-h+ 16)))
  (emit (a64-mov-v16b 2 0))
  (emit (a64-mov-v16b 3 1))
  ;; V4..V7 = W[0..3]
  (dotimes (i 4)
    (emit (a64-ldr-q (+ 4 i) 22 (+ +in-sha256-msg+ (* i 16)))))
  ;; 16 groups of 4 rounds (64 rounds total)
  (dotimes (r 16)
    (let* ((i0 (mod r 4))
           (i1 (mod (+ r 1) 4))
           (i2 (mod (+ r 2) 4))
           (i3 (mod (+ r 3) 4))
           (w0 (+ 4 i0))
           (w1 (+ 4 i1))
           (w2 (+ 4 i2))
           (w3 (+ 4 i3)))
      (emit (a64-ldr-q 8 22 (+ +in-sha256-k+ (* r 16)))) ; V8 = K[4r..4r+3]
      (emit (a64-add-v4s 8 8 w0))                         ; V8 = W + K
      (emit (a64-mov-v16b 9 2))                           ; V9 = old a0
      (emit (a64-sha256h 2 3 8))                          ; a0 = hash(a0, a1, wk, part1)
      (emit (a64-sha256h2 3 9 8))                         ; a1 = hash(old a0, a1, wk, part2)
      (when (< r 12)
        (emit (a64-sha256su0 w0 w1))
        (emit (a64-sha256su1 w0 w2 w3)))))
  ;; Add initial hash state back and store digest
  (emit (a64-add-v4s 0 0 2))
  (emit (a64-add-v4s 1 1 3))
  (emit (a64-str-q 0 23 +out-sha256+))
  (emit (a64-str-q 1 23 (+ +out-sha256+ 16)))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c1-sha-done+)))

;; Helper: Core 2 EL0 workload (PMULL/PMULL2 + CRC32B/H/W/X + CRC32CB/CH/CW/CX)
(defun emit-core2-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  ;; PMULL / PMULL2 (64x64 -> 128 carry-less multiply)
  (emit (a64-ldr-q 0 22 +in-pmull-a+))
  (emit (a64-ldr-q 1 22 +in-pmull-b+))
  (emit (a64-pmull 2 0 1))
  (emit (a64-pmull2 3 0 1))
  (emit (a64-str-q 2 23 +out-pmull-lo+))
  (emit (a64-str-q 3 23 +out-pmull-hi+))
  ;; CRC32 chain: init=0xFFFFFFFF, b=0xA5, h=0xBEEF, w=0xDEADBEEF, x=0x0123456789ABCDEF
  (emit-imm32 10 #xFFFFFFFF)
  (emit-imm32 11 #xA5)
  (emit (a64-crc32 10 10 11 0))                         ; CRC32B
  (emit (a64-strw 10 23 +out-crc32+))
  (emit-imm32 11 #xBEEF)
  (emit (a64-crc32 10 10 11 1))                         ; CRC32H
  (emit (a64-strw 10 23 (+ +out-crc32+ 4)))
  (emit-imm32 11 #xDEADBEEF)
  (emit (a64-crc32 10 10 11 2))                         ; CRC32W
  (emit (a64-strw 10 23 (+ +out-crc32+ 8)))
  (emit-imm64 11 #x0123456789ABCDEF)
  (emit (a64-crc32x 10 10 11))                          ; CRC32X
  (emit (a64-strw 10 23 (+ +out-crc32+ 12)))
  ;; CRC32C chain (Castagnoli)
  (emit-imm32 10 #xFFFFFFFF)
  (emit-imm32 11 #xA5)
  (emit (a64-crc32c 10 10 11 0))                        ; CRC32CB
  (emit (a64-strw 10 23 +out-crc32c+))
  (emit-imm32 11 #xBEEF)
  (emit (a64-crc32c 10 10 11 1))                        ; CRC32CH
  (emit (a64-strw 10 23 (+ +out-crc32c+ 4)))
  (emit-imm32 11 #xDEADBEEF)
  (emit (a64-crc32c 10 10 11 2))                        ; CRC32CW
  (emit (a64-strw 10 23 (+ +out-crc32c+ 8)))
  (emit-imm64 11 #x0123456789ABCDEF)
  (emit (a64-crc32cx 10 10 11))                         ; CRC32CX
  (emit (a64-strw 10 23 (+ +out-crc32c+ 12)))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c2-crc-done+)))

;; Helper: Core 3 EL0 workload (SEVL/WFE wait for Core 0 SEV, then SHA-1 on "abc")
(defun emit-core3-work ()
  ;; Signal ready, clear event register via SEVL; WFE, then wait in WFE until Core 0 wakes us
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c3-wfe-ready+))
  (emit (a64-dmb-sy))
  (emit (a64-sevl))
  (emit (a64-wfe))
  (let ((loop-lbl *emit-pc*))
    (emit (a64-ldrw 9 20 +mb-c0-go+))
    (let ((b-got *emit-pc*))
      (emit 0)
      (emit (a64-wfe))
      (emit (a64-b (ash (- loop-lbl *emit-pc*) -2)))
      (let ((got-lbl *emit-pc*))
        (patch32 b-got (a64-cbnz-w 9 (ash (- got-lbl b-got) -2))))))
  (emit (a64-strw 9 20 +mb-c3-go-seen+))
  ;; SHA-1 compression on "abc" using SHA1C/P/M/H/SU0/SU1
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  (emit (a64-ldr-q 0 22 +in-sha1-h+))                   ; V0 = H[0..3]
  (emit (a64-ldr-s 1 22 (+ +in-sha1-h+ 16)))            ; S1 = H[4]
  (emit (a64-mov-v16b 2 0))                             ; V2 = abcd
  (emit (a64-mov-v16b 3 1))                             ; S3 = e
  (dotimes (i 4)
    (emit (a64-ldr-q (+ 4 i) 22 (+ +in-sha1-msg+ (* i 16))))) ; V4..V7 = W[0..3]
  ;; Load K[0..3] into V12..V15 via DUP.4S
  (dotimes (g 4)
    (emit (a64-ldrw 9 22 (+ +in-sha1-k+ (* g 4))))
    (emit (a64-dup-v4s (+ 12 g) 9)))
  ;; 20 groups of 4 rounds (80 rounds total)
  (dotimes (r 20)
    (let* ((i0 (mod r 4))
           (i1 (mod (+ r 1) 4))
           (i2 (mod (+ r 2) 4))
           (i3 (mod (+ r 3) 4))
           (w0 (+ 4 i0))
           (w1 (+ 4 i1))
           (w2 (+ 4 i2))
           (w3 (+ 4 i3))
           (kreg (+ 12 (floor r 5))))
      (emit (a64-add-v4s 8 w0 kreg))                    ; V8 = W + K
      (emit (a64-mov-v16b 9 3))                         ; S9 = old e
      (emit (a64-sha1h 3 2))                            ; S3 = ROL30(a)
      (cond ((< r 5)  (emit (a64-sha1c 2 9 8)))
            ((< r 10) (emit (a64-sha1p 2 9 8)))
            ((< r 15) (emit (a64-sha1m 2 9 8)))
            (t        (emit (a64-sha1p 2 9 8))))
      (when (< r 16)
        (emit (a64-sha1su0 w0 w1 w2))
        (emit (a64-sha1su1 w0 w3)))))
  (emit (a64-add-v4s 0 0 2))
  (emit (a64-add-v4s 1 1 3))
  (emit (a64-str-q 0 23 +out-sha1+))
  (emit (a64-str-s 1 23 (+ +out-sha1+ 16)))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c3-sha-done+)))

;; Stage 3: 4-Core EL0t (+el0-entry+, X19 holds core_id)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  ;; Dispatch per core ID (in X19, never reading MPIDR_EL1 at EL0)
  (let ((b0 0) (b1 0) (b2 0) (done-patches nil))
    (emit (a64-cmp-w-imm 19 0))
    (setq b0 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 19 1))
    (setq b1 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 19 2))
    (setq b2 *emit-pc*) (emit 0)
    ;; Core 3 falls through
    (emit-core3-work)
    (push *emit-pc* done-patches) (emit 0)
    ;; Core 0
    (patch32 b0 (a64-b-eq (ash (- *emit-pc* b0) -2)))
    (emit-core0-work)
    (push *emit-pc* done-patches) (emit 0)
    ;; Core 1
    (patch32 b1 (a64-b-eq (ash (- *emit-pc* b1) -2)))
    (emit-core1-work)
    (push *emit-pc* done-patches) (emit 0)
    ;; Core 2
    (patch32 b2 (a64-b-eq (ash (- *emit-pc* b2) -2)))
    (emit-core2-work)
    ;; Common exit barrier
    (let ((exit-lbl *emit-pc*))
      (dolist (p done-patches)
        (patch32 p (a64-b (ash (- exit-lbl p) -2))))))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 4: 4-Core CCPLEX EL1h (+el1-entry+) & VBAR_EL1 (+vbar-el1+)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  ;; Identity Stage-1 MMU so 0x80000000 DRAM is Normal memory
  (emit-imm32 9 #x000000FF)
  (emit (a64-msr 3 0 10 2 0 9))                         ; MAIR_EL1
  (emit-imm32 9 #x00000019)
  (emit (a64-msr 3 0 2 0 2 9))                          ; TCR_EL1: T0SZ=25
  (emit-imm32 9 #x80024000)
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1
  ;; CPACR_EL1.FPEN = 3 (bits 21:20 -> #x300000): enable FP/SIMD/Crypto at EL1 & EL0
  (emit-imm32 9 #x300000)
  (emit (a64-msr 3 0 1 0 2 9))
  ;; SCTLR_EL1 = nTWE(18) | C(2) | M(0) (#x40005): MMU + allow WFE at EL0
  (emit-imm32 9 #x40005)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))
  ;; Drop to EL0t
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x280 #x300 #x380 #x480 #x500 #x580 #x600 #x680 #x700 #x780))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x200 +el1-sync-el1h+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+)
  (emit-unexp-handler +el1-sync-el1h+)

  ;; EL0t synchronous handler: only expects SVC #0x7F completion barrier
  (emit-at +el1-sync-el0t+)
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 19 2))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-lsr-x 28 27 26))                           ; EC
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit-imm32 29 #xFFFF)
    (emit (a64-and-x 29 27 29))
    (emit (a64-cmp-w-imm 29 +svc-imm-done+))
    (let ((b-not-done *emit-pc*))
      (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))                     ; SPSR_EL1
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*))
        (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2380000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (let ((lbl *emit-pc*))
          (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
      (emit (a64-b 0))
      (let ((lbl *emit-pc*))
        (patch32 b-not-done (a64-b-ne (ash (- lbl b-not-done) -2)))))
    (let ((lbl *emit-pc*))
      (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit-imm32 24 +shared+)
  (emit (a64-strw 27 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 64)  (w32 (+ +out-base+ (* i 4)) 0))
  ;; Stage-1 identity page tables:
  ;;   L1[1] -> 0x40000000..0x7FFFFFFF (Device MMIO/TZRAM, 1GB block)
  ;;   L1[2] -> L2 (#x80025000):
  ;;     L2[0] -> L3_el1 (#x80026000):
  ;;       idx 16..31 (0x80010000..0x8001FFFF): Normal EL1 RWX (EL1 code, VBAR_EL1, SP1)
  ;;       idx 32..35 (0x80020000..0x80023FFF): Normal EL0+EL1 RW (+shared+, +data-base+, +out-base+)
  ;;       idx 80..95 (0x80050000..0x8005FFFF): Normal EL1 RWX (EL2 code, SP2)
  ;;     L2[1] -> L3_el0 (#x80027000):
  ;;       idx 0..31 (0x80200000..0x8021FFFF): Normal EL0+EL1 RWX (EL0 code, SP0)
  (dotimes (i 512)
    (w32 (+ #x80024000 (* i 8)) 0) (w32 (+ #x80024000 (* i 8) 4) 0)
    (w32 (+ #x80025000 (* i 8)) 0) (w32 (+ #x80025000 (* i 8) 4) 0)
    (w32 (+ #x80026000 (* i 8)) 0) (w32 (+ #x80026000 (* i 8) 4) 0)
    (w32 (+ #x80027000 (* i 8)) 0) (w32 (+ #x80027000 (* i 8) 4) 0))
  (w32 #x80024008 #x40000405) (w32 #x8002400C 0)
  (w32 #x80024010 #x80025003) (w32 #x80024014 0)
  (w32 #x80025000 #x80026003) (w32 #x80025004 0)
  (w32 #x80025008 #x80027003) (w32 #x8002500C 0)
  (loop for idx from 16 to 31
        for pa = (+ #x80000000 (* idx #x1000))
        do (w32 (+ #x80026000 (* idx 8)) (logior pa #x703))
           (w32 (+ #x80026000 (* idx 8) 4) 0))
  (loop for idx from 32 to 35
        for pa = (+ #x80000000 (* idx #x1000))
        do (w32 (+ #x80026000 (* idx 8)) (logior pa #x743))
           (w32 (+ #x80026000 (* idx 8) 4) 0))
  (loop for idx from 80 to 95
        for pa = (+ #x80000000 (* idx #x1000))
        do (w32 (+ #x80026000 (* idx 8)) (logior pa #x703))
           (w32 (+ #x80026000 (* idx 8) 4) 0))
  (loop for idx from 0 to 31
        for pa = (+ #x80200000 (* idx #x1000))
        do (w32 (+ #x80027000 (* idx 8)) (logior pa #x743))
           (w32 (+ #x80027000 (* idx 8) 4) 0))
  (init-crypto-inputs)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 40000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0))
               (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8))
               (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0))
               (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8))
               (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0))
               (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8))
               (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el0-seen+ 0))
               (r32 (+ +shared+ +mb-el0-seen+ 4))
               (r32 (+ +shared+ +mb-el0-seen+ 8))
               (r32 (+ +shared+ +mb-el0-seen+ 12)))
         (list 12 12 12 12 8 8 8 8 4 4 4 4 1 1 1 1))
  (check "Core 0 AES-128 encrypt + decrypt round-trip (FIPS-197 Appendix B)"
         (list (r32 (+ +shared+ +mb-c0-aes-done+))
               (r32 (+ +out-base+ +out-aes-ct+ 0))
               (r32 (+ +out-base+ +out-aes-ct+ 4))
               (r32 (+ +out-base+ +out-aes-ct+ 8))
               (r32 (+ +out-base+ +out-aes-ct+ 12))
               (r32 (+ +out-base+ +out-aes-pt+ 0))
               (r32 (+ +out-base+ +out-aes-pt+ 4))
               (r32 (+ +out-base+ +out-aes-pt+ 8))
               (r32 (+ +out-base+ +out-aes-pt+ 12)))
         (list 1
               #x1D842539 #xFB09DC02 #x978511DC #x320B6A19
               #xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
  (check "Core 1 SHA-256('abc') compression (FIPS 180-4)"
         (list (r32 (+ +shared+ +mb-c1-sha-done+))
               (r32 (+ +out-base+ +out-sha256+ 0))
               (r32 (+ +out-base+ +out-sha256+ 4))
               (r32 (+ +out-base+ +out-sha256+ 8))
               (r32 (+ +out-base+ +out-sha256+ 12))
               (r32 (+ +out-base+ +out-sha256+ 16))
               (r32 (+ +out-base+ +out-sha256+ 20))
               (r32 (+ +out-base+ +out-sha256+ 24))
               (r32 (+ +out-base+ +out-sha256+ 28)))
         (list 1
               #xBA7816BF #x8F01CFEA #x414140DE #x5DAE2223
               #xB00361A3 #x96177A9C #xB410FF61 #xF20015AD))
  (check "Core 2 PMULL/PMULL2 and CRC32/CRC32C b/h/w/x"
         (list (r32 (+ +shared+ +mb-c2-crc-done+))
               (r32 (+ +out-base+ +out-pmull-lo+ 0))
               (r32 (+ +out-base+ +out-pmull-lo+ 4))
               (r32 (+ +out-base+ +out-pmull-lo+ 8))
               (r32 (+ +out-base+ +out-pmull-lo+ 12))
               (r32 (+ +out-base+ +out-pmull-hi+ 0))
               (r32 (+ +out-base+ +out-pmull-hi+ 4))
               (r32 (+ +out-base+ +out-pmull-hi+ 8))
               (r32 (+ +out-base+ +out-pmull-hi+ 12))
               (r32 (+ +out-base+ +out-crc32+ 0))
               (r32 (+ +out-base+ +out-crc32+ 4))
               (r32 (+ +out-base+ +out-crc32+ 8))
               (r32 (+ +out-base+ +out-crc32+ 12))
               (r32 (+ +out-base+ +out-crc32c+ 0))
               (r32 (+ +out-base+ +out-crc32c+ 4))
               (r32 (+ +out-base+ +out-crc32c+ 8))
               (r32 (+ +out-base+ +out-crc32c+ 12)))
         (list 1
               #x28C810F0 #x40A07898 #x688850B0 #x00E038D8
               #x7C86FB22 #x7F800A0B #x2A3DE384 #x3058DA92
               #x8B414715 #x2A32C8CE #x04FB7C69 #x4FA073FB
               #x3A380D14 #x4C2CFE5A #x96119975 #x030F9975))
  (check "Core 3 WFE/SEV wake handshake and SHA-1('abc') compression"
         (list (r32 (+ +shared+ +mb-c3-wfe-ready+))
               (r32 (+ +shared+ +mb-c0-go+))
               (r32 (+ +shared+ +mb-c3-go-seen+))
               (r32 (+ +shared+ +mb-c3-sha-done+))
               (r32 (+ +out-base+ +out-sha1+ 0))
               (r32 (+ +out-base+ +out-sha1+ 4))
               (r32 (+ +out-base+ +out-sha1+ 8))
               (r32 (+ +out-base+ +out-sha1+ 12))
               (r32 (+ +out-base+ +out-sha1+ 16)))
         (list 1 +sev-magic+ +sev-magic+ 1
               #xA9993E36 #x4706816A #xBA3E2571 #x7850C26C #x9CD0D89D))
  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (logand (r32 (+ +shared+ +mb-el0-spsr+ 0)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el0-spsr+ 4)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el0-spsr+ 8)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el0-spsr+ 12)) #x0FFFFFFF)
               (r32 (+ +shared+ +mb-done-esr+ 0))
               (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8))
               (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               sys.nx.soc::*soc-unmapped*)
         (list 0 0 0 0
               +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+
               4 4 +done-mark+ 1 0 0 0))
  (format t "nx_coldboot_smp4_a64_crypto_crc_wfe_slice238: all passed~%"))

(run-test)
