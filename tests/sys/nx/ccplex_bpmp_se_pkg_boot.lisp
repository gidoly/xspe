;;;; ccplex_bpmp_se_pkg_boot.lisp - Coupled BPMP (ARM7TDMI bpmp-run-frame) +
;;;; Tegra Security Engine (7001_2000h) AES-128-CBC / SHA-256 package decrypt
;;;; + MC TrustZone carveout lock + CCPLEX Core 0 EL3 -> NS EL1h handoff:
;;;;   1. BPMP enables PMC_CRYPTO_OP and SE_INT_ENABLE (OP_DONE -> GIC SPI 58),
;;;;      loads AES-128 key + IV into keyslot 10, encrypts a 32-byte Package1
;;;;      blob in IRAM via SE AES-128-CBC, decrypts it into TZRAM (7C01_1000h),
;;;;      and hashes the decrypted blob via SE SHA-256 into TZRAM (7C01_1100h).
;;;;   2. BPMP locks down SE keyslot 10 (SE_CRYPTO_SECURITY_PERKEY bit 10 = 0,
;;;;      leaving slot 11 NS-accessible; KEYTABLE_ACCESS[10] clears KEYREAD and
;;;;      KEYWRITE while retaining KEYUSE), locks MC_SECURITY_CFG0/1/3 (TZDRAM
;;;;      at 8010_0000h, 1 MiB) and MC_SECURITY_CARVEOUT2 (8020_0000h, 1 MiB),
;;;;      and brings CCPLEX Core 0 out of reset at Secure EL3 (7C01_0000h).
;;;;   3. CCPLEX Core 0 Secure EL3 verifies the decrypted Package1 words and
;;;;      SHA-256 digest in TZRAM, confirms KEYREAD is cleared on slot 10,
;;;;      writes Secure secrets to TZDRAM and Carveout2, configures GIC-400
;;;;      (GICD_CTLR=3, GICC_CTLR=3, IGROUPR0..3), observes SPI 58 pending from
;;;;      SE OP_DONE, clears SE_INT_STATUS (W1C), seeds NS slot 11, and drops
;;;;      to NS EL1h (8001_0000h).
;;;;   4. CCPLEX Core 0 NS EL1h verifies TZRAM/TZDRAM/Carveout2 reads are RAZ
;;;;      and writes are denied (*soc-tzram-denied*=2, *soc-tzdram-denied*=4),
;;;;      slot 10 is hidden while slot 11 is readable, locked MC carveout
;;;;      writes are ignored, and signals BPMP via DRAM mailbox to complete.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-bpmp-se-pkg-boot
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-bpmp-se-pkg-boot)

(defconstant +all+          #xFFFFFFFF)
(defconstant +iram-code+    #x40010000)
(defconstant +iram-lit+     #x40010800)
(defconstant +iram-out+     #x40010A00)
(defconstant +iram-ll-in+   #x40020000)
(defconstant +iram-ll-out+  #x40020020)
(defconstant +iram-plain+   #x40020100)
(defconstant +iram-ct+      #x40020200)

(defconstant +car+          #x60006000)
(defconstant +flow+         #x60007000)
(defconstant +sb+           #x6000C000)
(defconstant +pmc+          #x7000E400)
(defconstant +se+           #x70012000)
(defconstant +mc+           #x70019000)
(defconstant +gicd+         #x50041000)
(defconstant +gicc+         #x50042000)

(defconstant +tzram-el3+    #x7C010000)
(defconstant +tzram-pkg1+   #x7C011000)
(defconstant +tzram-hash+   #x7C011100)

;; DRAM layout (identity-mapped PA)
(defconstant +el1-code+     #x80010000)
(defconstant +shared+       #x80020000)
(defconstant +tzdram+       #x80100000)
(defconstant +carveout2+    #x80200000)

(defconstant +spi58-bit+    #x04000000) ; GIC INTID 90 (SPI 58) in bank 2
(defconstant +tz-secret1+   #x5EC10001)
(defconstant +tz-secret2+   #x5EC20002)
(defconstant +slot11-val+   #x11223344)
(defconstant +done-mark+    #xCAFE0101)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

;;; ---- Minimal ARMv4T emitter (BPMP) ----------------------------------------

(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) off))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) off))
(defun arm-cmp (rn rm)     (logior #xE1500000 (ash rn 16) rm))
(defun arm-add-imm (rd rn imm8) (logior #xE2800000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))

(defvar *arm-pc* 0)

(defun arm-begin ()
  (setq *arm-pc* +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800)
  (arm-emit #xE3A00101) ; MOV R0, #0x40000000
  (arm-emit #xE3800801) ; ORR R0, R0, #0x00010000
  (arm-emit #xE3800C08) ; ORR R0, R0, #0x00000800
  nil)

(defun arm-emit (insn)
  (w32 *arm-pc* insn)
  (setq *arm-pc* (+ *arm-pc* 4))
  nil)

(defun arm-store-lit (addr-idx val-idx)
  (arm-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (arm-emit (arm-ldr 2 0 (* 4 val-idx)))
  (arm-emit (arm-str 2 1 0)))

(defun arm-read-to-out (addr-idx out-idx)
  (arm-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (arm-emit (arm-ldr 2 1 0))
  (arm-emit (arm-str 2 0 (+ #x200 (* 4 out-idx)))))

(defun put-lits (vals)
  (loop for v in vals for i from 0 do (w32 (+ +iram-lit+ (* 4 i)) v)))

(defun get-out (i) (r32 (+ +iram-out+ (* 4 i))))

;;; ---- Minimal AArch64 emitter (CCPLEX) -------------------------------------

(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))

(defconstant +insn-isb+    #xD5033FDF)
(defconstant +insn-eret+   #xD69F03E0)
(defconstant +insn-b-self+ #x14000000)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32 *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base-reg off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

;;; ---- Package1 payload & FIPS 180-4 SHA-256 reference ----------------------

(defparameter *pkg1-words*
  (list #x31474B50 #x00010000 #xCAFEBABE #x12345678
        #xA5A55A5A #xDEADC0DE #x01020304 #x89ABCDEF))

;; SHA-256 of little-endian *pkg1-words* (32 bytes), big-endian u32 words
(defparameter *pkg1-sha256*
  (list #x9CCA536A #xA80FEE16 #x58948CE6 #x73C2BF01
        #x10F45E0F #x6C3517CD #xE1557E19 #x0721277A))

;;; ---- CCPLEX Core 0 Secure EL3 & NS EL1h programs --------------------------

(defun emit-core0-el3 ()
  (emit-at +tzram-el3+ nil)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +tzram-pkg1+)
  (emit-imm32 22 +tzram-hash+)
  (emit-imm32 23 +se+)
  ;; Publish decrypted Package1 word 0, word 7, and SHA-256 word 0
  (emit (a64-ldrw 1 21 0))
  (emit (a64-strw 1 20 #x00))
  (emit (a64-ldrw 1 21 28))
  (emit (a64-strw 1 20 #x04))
  (emit (a64-ldrw 1 22 0))
  (emit (a64-strw 1 20 #x08))
  ;; Attempt Secure EL3 read of SE keyslot 10 word 0 (KEYREAD cleared -> RAZ)
  (emit-mmio-w32 23 #x31C #xA0)
  (emit (a64-ldrw 1 23 #x320))
  (emit (a64-strw 1 20 #x0C))
  ;; Write Secure secrets into locked TZDRAM and MC carveout2
  (emit-imm32 24 +tzdram+)
  (emit-imm32 1 +tz-secret1+)
  (emit (a64-strw 1 24 0))
  (emit-imm32 25 +carveout2+)
  (emit-imm32 1 +tz-secret2+)
  (emit (a64-strw 1 25 0))
  ;; Configure GIC-400 in Secure EL3 (Group 0 + Group 1)
  (emit-imm32 26 +gicd+)
  (emit-imm32 27 +gicc+)
  (emit-mmio-w32 26 #x000 3)           ; GICD_CTLR = 3
  (emit-mmio-w32 27 #x000 3)           ; GICC_CTLR = 3
  (emit-mmio-w32 26 #x080 +all+)       ; GICD_IGROUPR0
  (emit-mmio-w32 26 #x084 +all+)       ; GICD_IGROUPR1
  (emit-mmio-w32 26 #x088 +all+)       ; GICD_IGROUPR2
  (emit-mmio-w32 26 #x08C +all+)       ; GICD_IGROUPR3
  (emit-mmio-w32 26 #x108 +spi58-bit+) ; GICD_ISENABLER2 (SPI 58)
  ;; Observe GICD_ISPENDR2 for SE OP_DONE (SPI 58), then clear SE_INT_STATUS
  (emit (a64-ldrw 1 26 #x208))
  (emit (a64-strw 1 20 #x10))
  (emit-mmio-w32 23 #x010 +all+)
  ;; Seed NS-accessible SE keyslot 11 word 0
  (emit-mmio-w32 23 #x31C #xB0)
  (emit-mmio-w32 23 #x320 +slot11-val+)
  ;; Drop EL3 -> NS EL1h at +el1-code+ (set HCR_EL2.RW=1 so EL1 is AArch64)
  (emit-imm32 1 #x80000000)            ; HCR_EL2.RW = 1
  (emit (logior #xD51C1100 1))         ; MSR HCR_EL2, X1
  (emit-imm32 1 #x401)                 ; SCR_EL3: RW=1, NS=1
  (emit (a64-msr-scr-el3 1))
  (emit-imm32 1 #x3C5)                 ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 1))
  (emit-imm32 1 +el1-code+)
  (emit (a64-msr-elr-el3 1))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-core0-el1 ()
  (emit-at +el1-code+ t)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +tzram-pkg1+)
  (emit-imm32 23 +se+)
  (emit-imm32 24 +tzdram+)
  (emit-imm32 25 +carveout2+)
  (emit-imm32 26 +mc+)
  (emit-imm32 9 #xDEADBEEF)
  ;; NS read/write attempts on TZRAM (denied -> RAZ, *soc-tzram-denied* = 2)
  (emit (a64-ldrw 1 21 0))
  (emit (a64-strw 1 20 #x20))
  (emit (a64-strw 9 21 0))
  ;; NS read/write attempts on TZDRAM (denied -> RAZ)
  (emit (a64-ldrw 1 24 0))
  (emit (a64-strw 1 20 #x24))
  (emit (a64-strw 9 24 0))
  ;; NS read/write attempts on MC carveout2 (denied -> RAZ, *soc-tzdram-denied* = 4)
  (emit (a64-ldrw 1 25 0))
  (emit (a64-strw 1 20 #x28))
  (emit (a64-strw 9 25 0))
  ;; NS read of Secure-only SE keyslot 10 (RAZ) vs NS-allowed slot 11
  (emit-mmio-w32 23 #x31C #xA0)
  (emit (a64-ldrw 1 23 #x320))
  (emit (a64-strw 1 20 #x2C))
  (emit-mmio-w32 23 #x31C #xB0)
  (emit (a64-ldrw 1 23 #x320))
  (emit (a64-strw 1 20 #x30))
  ;; Attempt NS writes to locked MC_SECURITY_CFG3 and CARVEOUT2 registers
  (emit-mmio-w32 26 #x9BC 0)
  (emit-mmio-w32 26 #x678 0)
  (emit-mmio-w32 26 #x670 #x99900000)
  ;; Signal completion to BPMP and park
  (emit-mmio-w32 20 #x80 +done-mark+)
  (emit +insn-b-self+))

;;; ---- BPMP ARMv4T SE + TrustZone lock + CCPLEX bring-up --------------------

(defun emit-bpmp-pkg-boot ()
  (put-lits (list (+ +pmc+ #x0F4)                    ;  0: PMC_CRYPTO_OP
                  0                                  ;  1: 0
                  (+ +se+ #x00C)                     ;  2: SE_INT_ENABLE
                  #x10                               ;  3: OP_DONE bit 4
                  (+ +se+ #x010)                     ;  4: SE_INT_STATUS
                  +all+                              ;  5: W1C mask
                  (+ +se+ #x014)                     ;  6: SE_CONFIG
                  (+ +se+ #x018)                     ;  7: SE_IN_LL_ADDR
                  (+ +se+ #x024)                     ;  8: SE_OUT_LL_ADDR
                  (+ +se+ #x008)                     ;  9: SE_OPERATION
                  1                                  ; 10: OP_START
                  (+ +se+ #x304)                     ; 11: SE_CRYPTO_CONFIG
                  (+ +se+ #x318)                     ; 12: SE_CRYPTO_LAST_BLOCK
                  (+ +se+ #x31C)                     ; 13: SE_CRYPTO_KEYTABLE_ADDR
                  (+ +se+ #x320)                     ; 14: SE_CRYPTO_KEYTABLE_DATA
                  #x00001000                         ; 15: SE_CONFIG AES-128 enc
                  #x0A000144                         ; 16: SE_CRYPTO_CONFIG CBC enc slot 10
                  #x00000100                         ; 17: SE_CONFIG AES-128 dec
                  #x0A000066                         ; 18: SE_CRYPTO_CONFIG CBC dec slot 10
                  #x05003000                         ; 19: SE_CONFIG SHA-256
                  (+ +se+ #x200)                     ; 20: SE_SHA_CONFIG
                  (+ +se+ #x204)                     ; 21: SE_SHA_MSG_LENGTH_0
                  (+ +se+ #x208)                     ; 22: SE_SHA_MSG_LENGTH_1
                  (+ +se+ #x214)                     ; 23: SE_SHA_MSG_LEFT_0
                  (+ +se+ #x218)                     ; 24: SE_SHA_MSG_LEFT_1
                  256                                ; 25: 32 bytes in bits
                  +iram-ll-in+                       ; 26: IN_LL addr
                  +iram-ll-out+                      ; 27: OUT_LL addr
                  (+ +iram-ll-in+ 4)                 ; 28: IN_LL.buf_addr
                  (+ +iram-ll-out+ 4)                ; 29: OUT_LL.buf_addr
                  +iram-ct+                          ; 30: ciphertext addr
                  +tzram-pkg1+                       ; 31: decrypted Package1 in TZRAM
                  (+ +se+ #x030)                     ; 32: SE_HASH_RESULT_0
                  +tzram-hash+                       ; 33: TZRAM hash out
                  (+ +se+ #x280)                     ; 34: SE_CRYPTO_SECURITY_PERKEY
                  #xFBFF                             ; 35: clear bit 10 (slot 10 Secure-only)
                  (+ +se+ #x2AC)                     ; 36: SE_CRYPTO_KEYTABLE_ACCESS[10]
                  #x7C                               ; 37: clear KEYREAD/KEYWRITE, keep KEYUSE
                  (+ +mc+ #x070)                     ; 38: MC_SECURITY_CFG0
                  +tzdram+                           ; 39: TZDRAM base
                  (+ +mc+ #x074)                     ; 40: MC_SECURITY_CFG1
                  (+ +mc+ #x9BC)                     ; 41: MC_SECURITY_CFG3
                  (+ +mc+ #x670)                     ; 42: MC_SECURITY_CARVEOUT2_BOM
                  +carveout2+                        ; 43: Carveout2 base
                  (+ +mc+ #x674)                     ; 44: MC_SECURITY_CARVEOUT2_SIZE
                  (+ +mc+ #x678)                     ; 45: MC_SECURITY_CARVEOUT2_CFG0
                  (+ +sb+ #x230)                     ; 46: SB_AA64_RESET_LOW
                  (logior +tzram-el3+ 1)             ; 47: Core 0 EL3 reset vector
                  (+ +sb+ #x234)                     ; 48: SB_AA64_RESET_HIGH
                  (+ +sb+ #x200)                     ; 49: SB_CSR
                  2                                  ; 50: NS_RST_VEC_WR_DIS
                  (+ +pmc+ #x030)                    ; 51: PMC_PWRGATE_TOGGLE
                  #x100                              ; 52: CRAIL (0)
                  #x10F                              ; 53: C0NC (15)
                  #x10E                              ; 54: CE0 (14)
                  (+ +pmc+ #x034)                    ; 55: PMC_REMOVE_CLAMPING_CMD
                  (logior 1 (ash 1 15) (ash 1 14))   ; 56: clamp mask
                  (+ +car+ #x454)                    ; 57: RST_CPUG_CMPLX_CLR
                  (logior 1 (ash 1 16) (ash 1 29))   ; 58: Core 0 reset clear mask
                  (+ +shared+ #x80)                  ; 59: CCPLEX done mailbox
                  +done-mark+                        ; 60: completion marker
                  (+ +flow+ #x040)                   ; 61: FLOW_CTLR_RAM_REPAIR
                  #xA0                               ; 62: keyslot 10 word 0 sel
                  #xA8))                             ; 63: keyslot 10 IV word 0 sel
  (arm-begin)
  ;; Enable crypto and SE OP_DONE interrupt
  (arm-store-lit 0 1)         ; PMC_CRYPTO_OP = 0
  (arm-store-lit 2 3)         ; SE_INT_ENABLE = OP_DONE (bit 4)
  ;; Load AES-128 key into keyslot 10 words 0..3
  (arm-emit (arm-ldr 1 0 (* 4 13))) ; R1 = SE_CRYPTO_KEYTABLE_ADDR
  (arm-emit (arm-ldr 2 0 (* 4 14))) ; R2 = SE_CRYPTO_KEYTABLE_DATA
  (arm-emit (arm-ldr 3 0 (* 4 62))) ; R3 = #xA0
  (loop for kw in '(#x00010203 #x04050607 #x08090A0B #x0C0D0E0F)
        for i from 0 do
          (w32 (+ +iram-lit+ (* 4 (+ 64 i))) kw)
          (arm-emit (arm-str 3 1 0))
          (arm-emit (arm-ldr 4 0 (* 4 (+ 64 i))))
          (arm-emit (arm-str 4 2 0))
          (arm-emit (arm-add-imm 3 3 1)))
  ;; Load AES-128-CBC IV into keyslot 10 words 8..11
  (arm-emit (arm-ldr 3 0 (* 4 63))) ; R3 = #xA8
  (loop for ivw in '(#x10111213 #x14151617 #x18191A1B #x1C1D1E1F)
        for i from 0 do
          (w32 (+ +iram-lit+ (* 4 (+ 68 i))) ivw)
          (arm-emit (arm-str 3 1 0))
          (arm-emit (arm-ldr 4 0 (* 4 (+ 68 i))))
          (arm-emit (arm-str 4 2 0))
          (arm-emit (arm-add-imm 3 3 1)))
  ;; Step 1: AES-128-CBC Encrypt +iram-plain+ -> +iram-ct+ (2 blocks = 32 B)
  (arm-store-lit 4 5)         ; clear SE_INT_STATUS
  (arm-store-lit 7 26)        ; SE_IN_LL_ADDR
  (arm-store-lit 8 27)        ; SE_OUT_LL_ADDR
  (arm-store-lit 6 15)        ; SE_CONFIG = AES-128 enc
  (arm-store-lit 11 16)       ; SE_CRYPTO_CONFIG = CBC enc slot 10
  (arm-store-lit 12 10)       ; SE_CRYPTO_LAST_BLOCK = 1 (2 blocks)
  (arm-store-lit 9 10)        ; SE_OPERATION = OP_START
  (arm-read-to-out 4 0)       ; out[0] = SE_INT_STATUS (expect #x1A)
  ;; Step 2: AES-128-CBC Decrypt +iram-ct+ -> +tzram-pkg1+ (2 blocks = 32 B)
  (arm-store-lit 28 30)       ; IN_LL.buf_addr = +iram-ct+
  (arm-store-lit 29 31)       ; OUT_LL.buf_addr = +tzram-pkg1+
  (arm-store-lit 4 5)         ; clear SE_INT_STATUS
  (arm-store-lit 6 17)        ; SE_CONFIG = AES-128 dec
  (arm-store-lit 11 18)       ; SE_CRYPTO_CONFIG = CBC dec slot 10
  (arm-store-lit 12 10)       ; SE_CRYPTO_LAST_BLOCK = 1
  (arm-store-lit 9 10)        ; SE_OPERATION = OP_START
  (arm-read-to-out 4 1)       ; out[1] = SE_INT_STATUS (expect #x1A)
  ;; Step 3: SHA-256 over decrypted +tzram-pkg1+ (32 B = 256 bits)
  (arm-store-lit 28 31)       ; IN_LL.buf_addr = +tzram-pkg1+
  (arm-store-lit 4 5)         ; clear SE_INT_STATUS
  (arm-store-lit 6 19)        ; SE_CONFIG = SHA-256
  (arm-store-lit 20 10)       ; SE_SHA_CONFIG = HW_INIT_HASH
  (arm-store-lit 21 25)       ; SE_SHA_MSG_LENGTH_0 = 256
  (arm-store-lit 22 1)        ; SE_SHA_MSG_LENGTH_1 = 0
  (arm-store-lit 23 25)       ; SE_SHA_MSG_LEFT_0 = 256
  (arm-store-lit 24 1)        ; SE_SHA_MSG_LEFT_1 = 0
  (arm-store-lit 9 10)        ; SE_OPERATION = OP_START
  (arm-read-to-out 4 2)       ; out[2] = SE_INT_STATUS (expect #x1A)
  ;; Copy SE_HASH_RESULT_0..7 into +tzram-hash+
  (arm-emit (arm-ldr 1 0 (* 4 32))) ; R1 = SE_HASH_RESULT_0
  (arm-emit (arm-ldr 2 0 (* 4 33))) ; R2 = +tzram-hash+
  (dotimes (i 8)
    (arm-emit (arm-ldr 3 1 (* 4 i)))
    (arm-emit (arm-str 3 2 (* 4 i))))
  ;; Step 4: Lock down SE slot 10 and MC TrustZone carveouts
  (arm-store-lit 34 35)       ; SE_CRYPTO_SECURITY_PERKEY: clear bit 10
  (arm-store-lit 36 37)       ; SE_CRYPTO_KEYTABLE_ACCESS[10]: clear RW
  (arm-store-lit 38 39)       ; MC_SECURITY_CFG0 = +tzdram+
  (arm-store-lit 40 10)       ; MC_SECURITY_CFG1 = 1 MiB
  (arm-store-lit 41 10)       ; MC_SECURITY_CFG3 = lock
  (arm-store-lit 42 43)       ; MC_SECURITY_CARVEOUT2_BOM = +carveout2+
  (arm-store-lit 44 10)       ; MC_SECURITY_CARVEOUT2_SIZE = 1 MiB
  (arm-store-lit 45 10)       ; MC_SECURITY_CARVEOUT2_CFG0 = lock
  ;; Step 5: Release CCPLEX Core 0 at Secure EL3
  (arm-store-lit 46 47)       ; SB_AA64_RESET_LOW = +tzram-el3+ | 1
  (arm-store-lit 48 1)        ; SB_AA64_RESET_HIGH = 0
  (arm-store-lit 49 50)       ; SB_CSR = NS_RST_VEC_WR_DIS
  (arm-store-lit 61 10)       ; FLOW_CTLR_RAM_REPAIR = 1
  (arm-store-lit 51 52)       ; PMC_PWRGATE_TOGGLE = CRAIL
  (arm-store-lit 51 53)       ; PMC_PWRGATE_TOGGLE = C0NC
  (arm-store-lit 51 54)       ; PMC_PWRGATE_TOGGLE = CE0
  (arm-store-lit 55 56)       ; PMC_REMOVE_CLAMPING_CMD
  (arm-store-lit 57 58)       ; CAR RST_CPUG_CMPLX_CLR (Core 0)
  ;; Poll DRAM mailbox until CCPLEX NS EL1h writes +done-mark+
  (arm-emit (arm-ldr 1 0 (* 4 59)))
  (arm-emit (arm-ldr 2 0 (* 4 60)))
  (arm-emit (arm-ldr 3 1 0))
  (arm-emit (arm-cmp 3 2))
  (arm-emit #x1AFFFFFC)       ; BNE -4 (back to LDR R3, [R1])
  (arm-emit (arm-str 3 0 (+ #x200 (* 4 3)))) ; out[3] = +done-mark+
  (arm-emit #xEAFFFFFE))      ; B .

(defun test-bpmp-se-pkg-boot ()
  (soc-reset)
  ;; Stage initial Package1 plaintext and SE linked lists in IRAM
  (loop for w in *pkg1-words* for i from 0 do (w32 (+ +iram-plain+ (* 4 i)) w))
  (w32 (+ +iram-ll-in+ 0) 0)
  (w32 (+ +iram-ll-in+ 4) +iram-plain+)
  (w32 (+ +iram-ll-in+ 8) 32)
  (w32 (+ +iram-ll-out+ 0) 0)
  (w32 (+ +iram-ll-out+ 4) +iram-ct+)
  (w32 (+ +iram-ll-out+ 8) 32)
  (emit-core0-el3)
  (emit-core0-el1)
  (emit-bpmp-pkg-boot)
  (nx-cpu-direct-reset)
  ;; Run coupled BPMP (ARM7TDMI) + CCPLEX Core 0 (A57)
  (bpmp-run-frame 8000)

  (check "BPMP SE AES-128-CBC encrypt/decrypt and SHA-256 reported OP_DONE"
         (list (get-out 0) (get-out 1) (get-out 2))
         (list #x1A #x1A #x1A))
  (check "AES-128-CBC ciphertext differs from plaintext"
         (not (equal (loop for i from 0 below 8 collect (r32 (+ +iram-ct+ (* 4 i))))
                     *pkg1-words*))
         t)
  (check "decrypted Package1 in TZRAM matches original plaintext"
         (loop for i from 0 below 8 collect (r32 (+ +tzram-pkg1+ (* 4 i))))
         *pkg1-words*)
  (check "SE SHA-256 digest in TZRAM matches FIPS 180-4 reference"
         (loop for i from 0 below 8 collect (r32 (+ +tzram-hash+ (* 4 i))))
         *pkg1-sha256*)
  (check "CCPLEX Core 0 EL3 received decrypted Package1 and SHA-256 digest"
         (list (dev-dma-read32 (+ +shared+ #x00))
               (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08)))
         (list (first *pkg1-words*) (nth 7 *pkg1-words*) (first *pkg1-sha256*)))
  (check "SE KEYREAD cleared on slot 10 even for Secure EL3"
         (dev-dma-read32 (+ +shared+ #x0C))
         0)
  (check "GIC-400 SPI 58 pending from SE OP_DONE in Secure EL3"
         (logand (dev-dma-read32 (+ +shared+ #x10)) +spi58-bit+)
         +spi58-bit+)
  (check "NS reads of TZRAM, TZDRAM, Carveout2, and SE slot 10 are RAZ"
         (list (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C)))
         (list 0 0 0 0))
  (check "NS read of SE slot 11 succeeds"
         (dev-dma-read32 (+ +shared+ #x30))
         +slot11-val+)
  (check "TrustZone denied counters (TZRAM=2, TZDRAM=4)"
         (list sys.nx.soc::*soc-tzram-denied* sys.nx.soc::*soc-tzdram-denied*)
         (list 2 4))
  (check "Secure TZDRAM/Carveout2 secrets and MC lock registers intact"
         (list (dev-dma-read32 +tzdram+)
               (dev-dma-read32 +carveout2+)
               (r32 (+ +mc+ #x9BC))
               (r32 (+ +mc+ #x678))
               (r32 (+ +mc+ #x670)))
         (list +tz-secret1+ +tz-secret2+ 1 1 +carveout2+))
  (check "BPMP observed CCPLEX NS EL1h completion marker"
         (get-out 3)
         +done-mark+)
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (host-write-string "nx_ccplex_bpmp_se_pkg_boot: all passed")
  (host-newline))

(test-bpmp-se-pkg-boot)
