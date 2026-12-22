;;;; bpmp_ccplex_se_sha_fuse_i2c_slice217.lisp - Slice 217: Dual-Processor BPMP (ARM7TDMI) +
;;;;   CCPLEX (AArch64) Hardware Integration over Tegra X1 SE SHA-256, FUSE, and I2C5 PMIC:
;;;;   - Stage 1 (BPMP ARM7TDMI live code in IRAM +iram-code+ = #x40010000):
;;;;     1) Reads Tegra X1 FUSE registers (#x7000F800): FUSE_FUSECTRL (#x000),
;;;;        FUSE_SKU_INFO (#x110), and FUSE_RESERVED_ODM4 (#x1D8); stores them in
;;;;        IRAM mailbox (+iram-mbox+ = #x4001F000) and mirrors SKU_INFO to PMC_SCRATCH0.
;;;;     2) Runs live Tegra X1 SE (Security Engine, #x70012000) SHA-256 hardware hash
;;;;        over FIPS-180-4 test message "abc" (3 bytes), storing INT_STATUS, ERR_STATUS,
;;;;        and all 8 SE_HASH_RESULT words (#x030..#x04C) in IRAM mailbox.
;;;;     3) Performs live I2C5 (#x7000D000) normal-mode register reads of MAX77620 PMIC
;;;;        (#x3C): CID4 (#x5C -> #x35) and LDO0_CFG2 (#x24 -> #x08 POK), mirroring both
;;;;        into PMC_SCRATCH1/2 and IRAM mailbox, then writes mailbox magic #xB217C0DE.
;;;;     4) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH (#x6000C230/#x6000C234) to +tzram+ | 1,
;;;;        releases CCPLEX Core 0 via CAR RST_CPUG_CMPLX_CLR (#x60006454), and halts
;;;;        COP via FLOW_CTLR_HALT_COP_EVENTS (#x60007004).
;;;;   - Stage 2 (CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+ = #x7C010000):
;;;;     1) Enables FP/SIMD at EL3 (CPTR_EL3 = 0) and independently computes SHA-256("abc")
;;;;        using live AArch64 crypto instructions (SHA256H / SHA256H2 / SHA256SU0 / SHA256SU1).
;;;;     2) Compares all 8 digest words against the SE hardware SHA-256 digest stored by
;;;;        BPMP in IRAM mailbox, recording the per-word match count in +shared+.
;;;;     3) Reads FUSE registers, PMC_SCRATCH0..2, and mailbox magic from the CCPLEX side,
;;;;        verifying cross-processor consistency, then writes ack token #xC217ACCA to
;;;;        PMC_SCRATCH3 and completion marker #xD2170000 to PMC_SCRATCH4.
;;;;   - Stage 3 (Verification):
;;;;     1) Verify BPMP and CCPLEX executed live code and BPMP halted.
;;;;     2) Verify SE SHA-256 OP_DONE, ERR_STATUS=0, and all 8 digest words match both
;;;;        AArch64 SHA256H/H2/SU0/SU1 output and FIPS-180-4 "abc" bit-for-bit.
;;;;     3) Verify FUSE readbacks, I2C5 MAX77620 CID4/LDO0_CFG2 readbacks, PMC_SCRATCH0..4
;;;;        + IRAM mailbox handoff, and sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-se-sha-fuse-i2c-slice217
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-se-sha-fuse-i2c-slice217)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +iram-mbox+     #x4001F000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +i2c5+          #x7000D000)
(defconstant +pmc+           #x7000E400)
(defconstant +fuse+          #x7000F800)
(defconstant +se+            #x70012000)
(defconstant +tzram+         #x7C010000)

;; DRAM layout
(defconstant +shared+        #x80020000)
(defconstant +in-ll+         #x80100000)
(defconstant +msg-buf+       #x80100100)
(defconstant +sha-data+      #x80100200)
(defconstant +a64-sha-buf+   #x80100400)

(defconstant +off-sha-h0+    #x000)
(defconstant +off-sha-w0+    #x020)
(defconstant +off-sha-k+     #x060)

(defconstant +mbox-magic+    #xB217C0DE)
(defconstant +ack-token+     #xC217ACCA)
(defconstant +done-mark+     #xD2170000)

;; MAX77620 PMIC on I2C5 (7-bit address #x3C)
(defconstant +pmic-addr-w+   #x78) ; (#x3C << 1) | 0
(defconstant +pmic-addr-r+   #x79) ; (#x3C << 1) | 1
(defconstant +pmic-cid4+     #x5C) ; expected #x35
(defconstant +pmic-ldo0-c2+  #x24) ; expected #x08 (POK)

;; FIPS-180-4 SHA-256("abc") expected digest
(defun fips-sha256-abc ()
  '(#xBA7816BF #x8F01CFEA #x414140DE #x5DAE2223
    #xB00361A3 #x96177A9C #xB410FF61 #xF20015AD))

(defun sha256-h0-words ()
  '(#x6A09E667 #xBB67AE85 #x3C6EF372 #xA54FF53A
    #x510E527F #x9B05688C #x1F83D9AB #x5BE0CD19))

(defun sha256-abc-w0-words ()
  '(#x61626380 #x00000000 #x00000000 #x00000000
    #x00000000 #x00000000 #x00000000 #x00000000
    #x00000000 #x00000000 #x00000000 #x00000000
    #x00000000 #x00000000 #x00000000 #x00000018))

(defun sha256-k-words ()
  '(#x428A2F98 #x71374491 #xB5C0FBCF #xE9B5DBA5 #x3956C25B #x59F111F1 #x923F82A4 #xAB1C5ED5
    #xD807AA98 #x12835B01 #x243185BE #x550C7DC3 #x72BE5D74 #x80DEB1FE #x9BDC06A7 #xC19BF174
    #xE49B69C1 #xEFBE4786 #x0FC19DC6 #x240CA1CC #x2DE92C6F #x4A7484AA #x5CB0A9DC #x76F988DA
    #x983E5152 #xA831C66D #xB00327C8 #xBF597FC7 #xC6E00BF3 #xD5A79147 #x06CA6351 #x14292967
    #x27B70A85 #x2E1B2138 #x4D2C6DFC #x53380D13 #x650A7354 #x766A0ABB #x81C2C92E #x92722C85
    #xA2BFE8A1 #xA81A664B #xC24B8B70 #xC76C51A3 #xD192E819 #xD6990624 #xF40E3585 #x106AA070
    #x19A4C116 #x1E376C08 #x2748774C #x34B0BCB5 #x391C0CB3 #x4ED8AA4A #x5B9CCA4F #x682E6FF3
    #x748F82EE #x78A5636F #x84C87814 #x8CC70208 #x90BEFFFA #xA4506CEB #xBEF9A3F7 #xC67178F2))

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun write-words (pa words)
  (declare (type u64 pa))
  (let ((off 0))
    (declare (type u32 off))
    (dolist (w words)
      (w32 (+ pa off) w)
      (setq off (+ off 4)))))

(defun read-words (pa count)
  (declare (type u64 pa) (type u32 count))
  (let ((res nil) (i count))
    (declare (type u32 i))
    (loop while (> i 0) do
      (setq i (- i 1))
      (setq res (cons (r32 (+ pa (* i 4))) res)))
    res))

(defun se-ll (ll-pa buf-pa size)
  (declare (type u64 ll-pa buf-pa) (type u32 size))
  (w32 ll-pa 0)
  (w32 (+ ll-pa 4) (logand buf-pa #xFFFFFFFF))
  (w32 (+ ll-pa 8) size))

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldr-q (rt rn off)
  (declare (type u32 rt rn off))
  (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)
  (declare (type u32 rt rn off))
  (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-mov-v16b (vd vn)
  (declare (type u32 vd vn))
  (logior #x4EA01C00 (ash vn 16) (ash vn 5) vd))
(defun a64-add-4s (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x4EA08400 (ash vm 16) (ash vn 5) vd))
(defun a64-sha256h (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x5E004000 (ash vm 16) (ash vn 5) vd))
(defun a64-sha256h2 (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x5E005000 (ash vm 16) (ash vn 5) vd))
(defun a64-sha256su0 (vd vn)
  (declare (type u32 vd vn))
  (logior #x5E282800 (ash vn 5) vd))
(defun a64-sha256su1 (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x5E006000 (ash vm 16) (ash vn 5) vd))
(defun a64-msr-cptr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E1140 rt))
(defun a64-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cset-eq (rd)
  (declare (type u32 rd))
  (logior #x1A9F17E0 rd))
(defun a64-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x0B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-b (off)
  (declare (type fixnum off))
  (logior #x14000000 (logand (ash off -2) #x03FFFFFF)))

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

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

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 9 val)
  (emit (a64-strw 9 base-reg off)))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun emit-bpmp-copy-reg (src-addr-idx dst-base-reg dst-off)
  (declare (type u32 src-addr-idx dst-base-reg dst-off))
  (emit (arm-ldr 1 0 (* 4 src-addr-idx)))
  (emit (arm-ldr 2 1 0))
  (emit (arm-str 2 dst-base-reg dst-off)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list +iram-mbox+                        ; 0: IRAM mailbox base
                       (+ +fuse+ #x000)                   ; 1: FUSE_FUSECTRL
                       (+ +fuse+ #x110)                   ; 2: FUSE_SKU_INFO
                       (+ +fuse+ #x1D8)                   ; 3: FUSE_RESERVED_ODM4
                       (+ +pmc+ #x050)                    ; 4: PMC_SCRATCH0
                       (+ +pmc+ #x054)                    ; 5: PMC_SCRATCH1
                       (+ +pmc+ #x058)                    ; 6: PMC_SCRATCH2
                       (+ +se+ #x010)                     ; 7: SE_INT_STATUS
                       #x1001A                            ; 8: W1C INT_STATUS mask
                       (+ +se+ #x804)                     ; 9: SE_ERR_STATUS
                       #x4                                ; 10: W1C ERR_STATUS mask
                       (+ +se+ #x014)                     ; 11: SE_CONFIG
                       #x05003004                         ; 12: SHA-256 (mode 5), enc=3, dst=HASH_REG(1)
                       (+ +se+ #x200)                     ; 13: SE_SHA_CONFIG
                       1                                  ; 14: start new hash / START / RAM_REPAIR
                       (+ +se+ #x204)                     ; 15: SE_SHA_MSG_LENGTH_0
                       24                                 ; 16: "abc" = 3 bytes = 24 bits
                       (+ +se+ #x208)                     ; 17: SE_SHA_MSG_LENGTH_1
                       0                                  ; 18: 0
                       (+ +se+ #x214)                     ; 19: SE_SHA_MSG_LEFT_0
                       (+ +se+ #x218)                     ; 20: SE_SHA_MSG_LEFT_1
                       (+ +se+ #x018)                     ; 21: SE_IN_LL_ADDR
                       +in-ll+                            ; 22: input LL for "abc"
                       (+ +se+ #x008)                     ; 23: SE_OPERATION
                       (+ +se+ #x030)                     ; 24: SE_HASH_RESULT[0]
                       (+ +i2c5+ #x00)                    ; 25: I2C5_CNFG
                       (+ +i2c5+ #x04)                    ; 26: I2C5_CMD_ADDR0
                       (+ +i2c5+ #x0C)                    ; 27: I2C5_CMD_DATA1
                       +pmic-addr-w+                      ; 28: MAX77620 write addr (#x78)
                       +pmic-addr-r+                      ; 29: MAX77620 read addr (#x79)
                       +pmic-cid4+                        ; 30: CID4 reg (#x5C)
                       +pmic-ldo0-c2+                     ; 31: LDO0_CFG2 reg (#x24)
                       #x0200                             ; 32: CNFG: 1-byte write, NORMAL_MODE_GO
                       #x0240                             ; 33: CNFG: 1-byte read, NORMAL_MODE_GO
                       +mbox-magic+                       ; 34: mailbox magic
                       (+ +flow+ #x40)                    ; 35: FLOW_CTLR_RAM_REPAIR
                       (+ +pmc+ #x30)                     ; 36: PMC_PWRGATE_TOGGLE
                       #x100                              ; 37: CRAIL (0)
                       #x10F                              ; 38: C0NC (15)
                       #x10E                              ; 39: CE0 (14)
                       (+ +sb+ #x30)                      ; 40: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)                 ; 41: TZRAM | 1
                       (+ +sb+ #x34)                      ; 42: SB_AA64_RESET_HIGH
                       (+ +car+ #x454)                    ; 43: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29))   ; 44: release Core 0
                       (+ +flow+ #x04)                    ; 45: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                       ; 46: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                       ; MOV R0, #0x40000000
  (emit #xE3800801)                                       ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                       ; ORR R0, R0, #0x00000800
  (emit (arm-ldr 4 0 (* 4 0)))                            ; R4 = +iram-mbox+
  ;; Read FUSE registers into mailbox[0x00..0x08] and mirror SKU_INFO to PMC_SCRATCH0
  (emit-bpmp-copy-reg 1 4 #x00)                           ; mbox[0x00] = FUSE_FUSECTRL
  (emit-bpmp-copy-reg 2 4 #x04)                           ; mbox[0x04] = FUSE_SKU_INFO
  (emit-bpmp-copy-reg 3 4 #x08)                           ; mbox[0x08] = FUSE_RESERVED_ODM4
  (emit (arm-ldr 1 0 (* 4 4)))                            ; R1 = PMC_SCRATCH0
  (emit (arm-ldr 2 4 #x04))                               ; R2 = SKU_INFO
  (emit (arm-str 2 1 0))                                  ; SCRATCH0 = SKU_INFO
  ;; Execute live SE SHA-256 over "abc"
  (emit-bpmp-store-lit 7 8)                               ; W1C INT_STATUS
  (emit-bpmp-store-lit 9 10)                              ; W1C ERR_STATUS
  (emit-bpmp-store-lit 11 12)                             ; SE_CONFIG = SHA-256
  (emit-bpmp-store-lit 13 14)                             ; SE_SHA_CONFIG = 1 (new hash)
  (emit-bpmp-store-lit 15 16)                             ; MSG_LENGTH_0 = 24
  (emit-bpmp-store-lit 17 18)                             ; MSG_LENGTH_1 = 0
  (emit-bpmp-store-lit 19 16)                             ; MSG_LEFT_0 = 24
  (emit-bpmp-store-lit 20 18)                             ; MSG_LEFT_1 = 0
  (emit-bpmp-store-lit 21 22)                             ; IN_LL = +in-ll+
  (emit-bpmp-store-lit 23 14)                             ; SE_OPERATION = START
  ;; Save SE status and 8 SHA-256 digest words into mailbox
  (emit-bpmp-copy-reg 7 4 #x0C)                           ; mbox[0x0C] = INT_STATUS
  (emit-bpmp-copy-reg 9 4 #x10)                           ; mbox[0x10] = ERR_STATUS
  (emit (arm-ldr 1 0 (* 4 24)))                           ; R1 = SE_HASH_RESULT[0]
  (dotimes (i 8)
    (emit (arm-ldr 2 1 (* 4 i)))
    (emit (arm-str 2 4 (+ #x20 (* 4 i)))))                ; mbox[0x20 + 4i] = H[i]
  ;; I2C5 normal-mode read of MAX77620 CID4 (#x5C)
  (emit-bpmp-store-lit 26 28)                             ; CMD_ADDR0 = write #x3C
  (emit-bpmp-store-lit 27 30)                             ; CMD_DATA1 = CID4 (#x5C)
  (emit-bpmp-store-lit 25 32)                             ; CNFG = 1B write GO
  (emit-bpmp-store-lit 26 29)                             ; CMD_ADDR0 = read #x3C
  (emit-bpmp-store-lit 25 33)                             ; CNFG = 1B read GO
  (emit-bpmp-copy-reg 27 4 #x14)                          ; mbox[0x14] = CID4
  (emit (arm-ldr 1 0 (* 4 5)))                            ; R1 = PMC_SCRATCH1
  (emit (arm-ldr 2 4 #x14))
  (emit (arm-str 2 1 0))                                  ; SCRATCH1 = CID4
  ;; I2C5 normal-mode read of MAX77620 LDO0_CFG2 (#x24)
  (emit-bpmp-store-lit 26 28)                             ; CMD_ADDR0 = write #x3C
  (emit-bpmp-store-lit 27 31)                             ; CMD_DATA1 = LDO0_CFG2 (#x24)
  (emit-bpmp-store-lit 25 32)                             ; CNFG = 1B write GO
  (emit-bpmp-store-lit 26 29)                             ; CMD_ADDR0 = read #x3C
  (emit-bpmp-store-lit 25 33)                             ; CNFG = 1B read GO
  (emit-bpmp-copy-reg 27 4 #x18)                          ; mbox[0x18] = LDO0_CFG2
  (emit (arm-ldr 1 0 (* 4 6)))                            ; R1 = PMC_SCRATCH2
  (emit (arm-ldr 2 4 #x18))
  (emit (arm-str 2 1 0))                                  ; SCRATCH2 = LDO0_CFG2
  ;; Write mailbox magic
  (emit (arm-ldr 2 0 (* 4 34)))
  (emit (arm-str 2 4 #x1C))                               ; mbox[0x1C] = magic
  ;; Bring up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR
  (emit-bpmp-store-lit 35 14)                             ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 36 37)                             ; power on CRAIL
  (emit-bpmp-store-lit 36 38)                             ; power on C0NC
  (emit-bpmp-store-lit 36 39)                             ; power on CE0
  (emit-bpmp-store-lit 40 41)                             ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 42 18)                             ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 43 44)                             ; CAR RST_CPUG_CMPLX_CLR = release Core 0
  ;; Halt BPMP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 45 46)                             ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

;; Stage 2: CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +iram-mbox+)
  (emit-imm32 22 +sha-data+)
  (emit-imm32 23 +a64-sha-buf+)
  (emit-imm32 24 +fuse+)
  ;; Enable FP/SIMD in EL3 (CPTR_EL3 = 0)
  (emit-imm32 9 0)
  (emit (a64-msr-cptr-el3 9))
  ;; Full 64-round SHA-256("abc") via live AArch64 SHA256H/H2/SU0/SU1
  (emit (a64-ldr-q 0 22 +off-sha-h0+))
  (emit (a64-ldr-q 1 22 (+ +off-sha-h0+ 16)))
  (emit (a64-mov-v16b 2 0))
  (emit (a64-mov-v16b 3 1))
  (emit (a64-ldr-q 4 22 +off-sha-w0+))
  (emit (a64-ldr-q 5 22 (+ +off-sha-w0+ 16)))
  (emit (a64-ldr-q 6 22 (+ +off-sha-w0+ 32)))
  (emit (a64-ldr-q 7 22 (+ +off-sha-w0+ 48)))
  (dotimes (i 16)
    (declare (type u32 i))
    (let ((w0 (+ 4 (mod i 4)))
          (w1 (+ 4 (mod (+ i 1) 4)))
          (w2 (+ 4 (mod (+ i 2) 4)))
          (w3 (+ 4 (mod (+ i 3) 4))))
      (emit (a64-ldr-q 16 22 (+ +off-sha-k+ (* i 16))))
      (emit (a64-add-4s 17 w0 16))
      (emit (a64-mov-v16b 18 2))
      (emit (a64-sha256h 2 3 17))
      (emit (a64-sha256h2 3 18 17))
      (when (< i 12)
        (emit (a64-sha256su0 w0 w1))
        (emit (a64-sha256su1 w0 w2 w3)))))
  (emit (a64-add-4s 2 2 0))
  (emit (a64-add-4s 3 3 1))
  (emit (a64-str-q 2 23 0))
  (emit (a64-str-q 3 23 16))
  ;; Compare all 8 words of +a64-sha-buf+ (x23) vs SE digest in mbox[0x20..0x3C] (x21)
  (emit-imm32 12 0)
  (dotimes (i 8)
    (let ((off (* 4 i)))
      (emit (a64-ldrw 10 23 off))
      (emit (a64-ldrw 11 21 (+ #x20 off)))
      (emit (a64-cmp-reg 10 11))
      (emit (a64-cset-eq 13))
      (emit (a64-add-reg 12 12 13))))
  (emit (a64-strw 12 20 #x00))                            ; shared[0] = SHA-256 match count (want 8)
  ;; Read FUSE, PMC_SCRATCH0..2, and mailbox magic from CCPLEX side
  (emit (a64-ldrw 2 24 #x110)) (emit (a64-strw 2 20 #x04)) ; shared[1] = FUSE_SKU_INFO
  (emit (a64-ldrw 2 24 #x1D8)) (emit (a64-strw 2 20 #x08)) ; shared[2] = FUSE_RESERVED_ODM4
  (emit (a64-ldrw 2 19 #x050)) (emit (a64-strw 2 20 #x0C)) ; shared[3] = PMC_SCRATCH0 (SKU_INFO)
  (emit (a64-ldrw 2 19 #x054)) (emit (a64-strw 2 20 #x10)) ; shared[4] = PMC_SCRATCH1 (CID4)
  (emit (a64-ldrw 2 19 #x058)) (emit (a64-strw 2 20 #x14)) ; shared[5] = PMC_SCRATCH2 (LDO0_CFG2)
  (emit (a64-ldrw 2 21 #x1C))  (emit (a64-strw 2 20 #x18)) ; shared[6] = mbox[0x1C] (magic)
  ;; Write ack token and completion marker
  (emit-mmio-w32 19 #x05C +ack-token+)                    ; PMC_SCRATCH3 = ack token
  (emit-mmio-w32 19 #x060 +done-mark+)                    ; PMC_SCRATCH4 = completion marker
  ;; Spin cleanly until test completes
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  ;; Stage "abc" message for SE SHA-256 and constants for AArch64 SHA-256
  (w32 +msg-buf+ #x00636261) ; "abc\0" little-endian
  (se-ll +in-ll+ +msg-buf+ 3)
  (write-words (+ +sha-data+ +off-sha-h0+) (sha256-h0-words))
  (write-words (+ +sha-data+ +off-sha-w0+) (sha256-abc-w0-words))
  (write-words (+ +sha-data+ +off-sha-k+) (sha256-k-words))
  (write-words +a64-sha-buf+ '(0 0 0 0 0 0 0 0))
  ;; Emit live BPMP ARM7TDMI and CCPLEX AArch64 programs
  (emit-bpmp-program)
  (emit-core0-el3)
  ;; Reset CPUs and run coupled lockstep execution
  (nx-cpu-direct-reset)
  (bpmp-run-frame 1200)
  (let* ((se-int (r32 (+ +iram-mbox+ #x0C)))
         (se-err (r32 (+ +iram-mbox+ #x10)))
         (se-digest (read-words (+ +iram-mbox+ #x20) 8))
         (a64-digest (read-words +a64-sha-buf+ 8))
         (match-cnt (r32 (+ +shared+ #x00)))
         (c0 (aref *ccplex* 0)))
    (check "BPMP and CCPLEX executed live code and BPMP halted"
           (list (> *bpmp-insns* 0)
                 (> (isa.a64::a64-pc c0) +tzram+)
                 (flow-cop-halted-p))
           '(t t 1))
    (check "BPMP SE SHA-256 OP_DONE and ERR_STATUS=0"
           (list (ldb (byte 1 4) se-int) se-err)
           '(1 0))
    (check "SE SHA-256 digest matches AArch64 SHA256H/H2/SU0/SU1 and FIPS-180-4"
           (list (equal se-digest (fips-sha256-abc))
                 (equal a64-digest (fips-sha256-abc))
                 match-cnt)
           '(t t 8))
    (check "FUSE registers read consistently by BPMP and CCPLEX"
           (list (r32 (+ +iram-mbox+ #x00))
                 (r32 (+ +iram-mbox+ #x04))
                 (r32 (+ +iram-mbox+ #x08))
                 (r32 (+ +shared+ #x04))
                 (r32 (+ +shared+ #x08)))
           '(#x00040000 #x83 #x204 #x83 #x204))
    (check "I2C5 MAX77620 PMIC CID4/LDO0_CFG2 and PMC_SCRATCH0..4 handoff verified"
           (list (r32 (+ +iram-mbox+ #x14))
                 (r32 (+ +iram-mbox+ #x18))
                 (r32 (+ +shared+ #x0C))
                 (r32 (+ +shared+ #x10))
                 (r32 (+ +shared+ #x14))
                 (r32 (+ +shared+ #x18))
                 (r32 (+ +pmc+ #x05C))
                 (r32 (+ +pmc+ #x060)))
           (list #x35 #x08 #x83 #x35 #x08 +mbox-magic+ +ack-token+ +done-mark+))
    (check "no unmapped SoC accesses"
           sys.nx.soc::*soc-unmapped*
           0))
  (format t "nx_bpmp_ccplex_se_sha_fuse_i2c_slice217: all passed~%"))

(run-test)
