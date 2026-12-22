;;;; ccplex_se_tz_keyslot_lock.lisp - Slice 121: CCPLEX Live EL3 Secure -> NS EL1
;;;;   Tegra X1 Security Engine (SE) AES-128-CBC / SHA-256 / Keyslot Lock & TZRAM Isolation:
;;;;   - Core 0 boots in Secure EL3 at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Writes a secret cookie to TZRAM (+tzram-cookie+ = #x7C010F00).
;;;;     2. Loads NIST SP 800-38A / FIPS-197 AES-128 key & IV into SE keyslot 5 via
;;;;        SE_CRYPTO_KEYTABLE_ADDR (#x31C) / SE_CRYPTO_KEYTABLE_DATA (#x320).
;;;;     3. Locks SE_CRYPTO_KEYTABLE_ACCESS[5] (#x298) to #x7C (KEYREAD=0, KEYUPDATE=0,
;;;;        OIV/UIV=1, KEYUSE=1), verifies sticky write attempting #x7F keeps #x7C,
;;;;        and verifies Secure readback of keyslot 5 word 0 returns 0.
;;;;     4. Runs live SE AES-128-CBC encrypt of a 32-byte NIST plaintext buffer in DRAM
;;;;        via IN_LL_ADDR (#x018) / OUT_LL_ADDR (#x024), verifying INT_STATUS=#x1A,
;;;;        ERR_STATUS=0, and exact ciphertext match.
;;;;     5. Runs live SE SHA-256 hash of the 32-byte plaintext and saves SE_HASH_RESULT_0..7.
;;;;     6. Installs VBAR_EL3 with a Lower-EL AArch64 SMC #0 handler returning a sealed
;;;;        response, then ERETs to NS EL1h (+el1-code+ = #x80010000).
;;;;   - In NS EL1h:
;;;;     1. Confirms TZRAM cookie read returns 0 (RAZ) and write is dropped
;;;;        (*soc-tzram-denied* == 2, cookie preserved).
;;;;     2. Confirms locked keyslot 5 words 0..3 read back as 0 and overwrite is dropped.
;;;;     3. Runs live SE AES-128-CBC decrypt using locked keyslot 5 to recover the exact
;;;;        32-byte plaintext.
;;;;     4. Issues SMC #0 back to Secure EL3 and records the sealed response.
;;;;     5. Writes completion marker and halts in WFI.
;;;;   - Zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C000)
(defconstant +pmc+           #x7000E400)
(defconstant +se+            #x70012000)
(defconstant +tzram+         #x7C010000)
(defconstant +tzram-cookie+  #x7C010F00)
(defconstant +vbar-el3+      #x7C011000)

;; DRAM layout
(defconstant +el1-code+      #x80010000)
(defconstant +vbar-el1+      #x80011000)
(defconstant +sp-el1+        #x80018000)
(defconstant +shared+        #x80020000)

(defconstant +in-ll-enc+     #x80100000)
(defconstant +out-ll-enc+    #x80100040)
(defconstant +in-ll-dec+     #x80100080)
(defconstant +out-ll-dec+    #x801000C0)
(defconstant +pt-buf+        #x80100200)
(defconstant +ct-buf+        #x80100300)
(defconstant +dec-buf+       #x80100400)

(defconstant +keyslot+       5)
(defconstant +se-kta5+       #x298) ; SE_CRYPTO_KEYTABLE_ACCESS[5] = #x284 + 4*5
(defconstant +cookie-val+    #x5EC0DE42)
(defconstant +done-mark+     #xCAFE1210)
(defconstant +smc-fid+       #xC2000001)
(defconstant +smc-arg+       #x12345678)
(defconstant +smc-seal-key+  #x5EA1ED00)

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

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-eorw (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-msr-vbar-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)
  (declare (type u32 rt))
  (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4020 rt))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))

(defconstant +insn-smc0+ #xD4000003)
(defconstant +insn-eret+ #xD69F03E0)
(defconstant +insn-wfi+  #xD503207F)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

(defun emit-se-key-w (base-reg slot word val)
  (declare (type u32 base-reg slot word val))
  (emit-mmio-w32 base-reg #x31C (logior (ash slot 4) word))
  (emit-mmio-w32 base-reg #x320 val))

(defun emit-se-key-r (base-reg rd slot word)
  (declare (type u32 base-reg rd slot word))
  (emit-mmio-w32 base-reg #x31C (logior (ash slot 4) word))
  (emit (a64-ldrw rd base-reg #x320)))

;; NIST SP 800-38A F.2.1 / FIPS-197 CBC-AES128 (little-endian u32 words)
(defun nist-key () '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defun nist-iv  () '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
(defun nist-pt  () '(#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373
                     #x578A2DAE #x9CAC031E #xAC6FB79E #x518EAF45))
(defun nist-ct  () '(#xACAB4976 #x46B21981 #x9B8EE9CE #x7D19E912
                     #x9BCB8650 #xEE197250 #x3A11DB95 #xB2787691))
(defun nist-sha256 () '(#xB9A9C636 #xA2553AD6 #xA826BE94 #x755DC55A
                        #xA7013C9F #xB23ABDC0 #xB61499CE #x32DD6FD5))

(defun emit-el3-vectors ()
  ;; Lower EL AArch64 Sync handler at VBAR_EL3 + 0x400: sealed SMC #0 response
  (emit-at (+ +vbar-el3+ #x400))
  (emit-imm32 10 +smc-seal-key+)
  (emit (a64-eorw 0 1 10))
  (emit-imm32 1 1)
  (emit +insn-eret+))

(defun emit-el1-vectors ()
  ;; Unexpected fault logger for all 16 vector entries at +vbar-el1+
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 16) do
      (emit-at (+ +vbar-el1+ (* i #x80)))
      (emit-imm32 28 +shared+)
      (emit (a64-ldrw 29 28 #x04))
      (emit (a64-addw-imm 29 29 1))
      (emit (a64-strw 29 28 #x04))
      (emit +insn-wfi+)
      (setq i (+ i 1)))))

(defun emit-el3-entry ()
  ;; x19 = +se+, x20 = +shared+, x24 = +tzram-cookie+
  (emit-at +tzram+)
  (emit-imm32 19 +se+)
  (emit-imm32 20 +shared+)
  (emit-imm32 24 +tzram-cookie+)

  ;; 1) Write secret cookie to TZRAM (SE_TZRAM_SECURITY reset value is 1 = secure-only)
  (emit-mmio-w32 24 0 +cookie-val+)

  ;; 2) Load AES-128 key & original IV into SE keyslot 5
  (let ((i 0))
    (declare (type u32 i))
    (dolist (w (nist-key))
      (emit-se-key-w 19 +keyslot+ i w)
      (setq i (+ i 1))))
  (let ((i 0))
    (declare (type u32 i))
    (dolist (w (nist-iv))
      (emit-se-key-w 19 +keyslot+ (+ 8 i) w)
      (setq i (+ i 1))))

  ;; 3) Lock SE_CRYPTO_KEYTABLE_ACCESS[5] to #x7C (KEYREAD=0, KEYUPDATE=0, KEYUSE=1)
  (emit-mmio-w32 19 +se-kta5+ #x7C)
  (emit (a64-ldrw 2 19 +se-kta5+))
  (emit (a64-strw 2 20 #x08))          ; [shared+08] = #x7C
  ;; Sticky check: attempt to re-enable bits 0/1 with #x7F
  (emit-mmio-w32 19 +se-kta5+ #x7F)
  (emit (a64-ldrw 2 19 +se-kta5+))
  (emit (a64-strw 2 20 #x0C))          ; [shared+0C] = #x7C
  ;; Secure readback of locked keyslot 5 word 0 must be 0
  (emit-se-key-r 19 2 +keyslot+ 0)
  (emit (a64-strw 2 20 #x10))          ; [shared+10] = 0

  ;; 4) SE AES-128-CBC encrypt 32-byte plaintext using locked keyslot 5
  (emit-mmio-w32 19 #x010 #x1001A)     ; W1C INT_STATUS
  (emit-mmio-w32 19 #x804 #x4)         ; W1C ERR_STATUS
  (emit-mmio-w32 19 #x014 (ash 1 12))  ; ALG_AES 128-bit encrypt, dst=memory
  (emit-mmio-w32 19 #x304 (logior (ash +keyslot+ 24) (ash 1 8) (ash 2 5) (ash 2 1)))
  (emit-mmio-w32 19 #x318 1)           ; 2 blocks (32 bytes)
  (emit-mmio-w32 19 #x018 +in-ll-enc+)
  (emit-mmio-w32 19 #x024 +out-ll-enc+)
  (emit-mmio-w32 19 #x008 1)           ; START
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x34))          ; [shared+34] = INT_STATUS (#x1A)
  (emit (a64-ldrw 2 19 #x804))
  (emit (a64-strw 2 20 #x38))          ; [shared+38] = ERR_STATUS (0)

  ;; 5) SE SHA-256 hash of 32-byte plaintext (256 bits)
  (emit-mmio-w32 19 #x010 #x1001A)     ; W1C INT_STATUS
  (emit-mmio-w32 19 #x014 (logior (ash 5 24) (ash 3 12) (ash 1 2))) ; SHA-256 -> HASH_REG
  (emit-mmio-w32 19 #x200 1)           ; HASH_INIT = 1
  (emit-mmio-w32 19 #x204 256)         ; MSG_LENGTH = 256 bits
  (emit-mmio-w32 19 #x208 0)
  (emit-mmio-w32 19 #x20C 0)
  (emit-mmio-w32 19 #x210 0)
  (emit-mmio-w32 19 #x214 256)         ; MSG_LEFT = 256 bits
  (emit-mmio-w32 19 #x218 0)
  (emit-mmio-w32 19 #x21C 0)
  (emit-mmio-w32 19 #x220 0)
  (emit-mmio-w32 19 #x018 +in-ll-enc+)
  (emit-mmio-w32 19 #x008 1)           ; START
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x3C))          ; [shared+3C] = INT_STATUS (#x1A)
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 8) do
      (emit (a64-ldrw 2 19 (+ #x030 (* i 4))))
      (emit (a64-strw 2 20 (+ #x50 (* i 4))))
      (setq i (+ i 1))))

  ;; 6) Install VBAR_EL3, set HCR_EL2.RW=1, and drop to NS EL1h at +el1-code+
  (emit-imm32 1 +vbar-el3+)
  (emit (a64-msr-vbar-el3 1))
  (emit-imm32 1 #x80000000)            ; HCR_EL2.RW = 1 (AArch64 at EL1)
  (emit (logior #xD51C1100 1))          ; MSR HCR_EL2, x1
  (emit-imm32 1 #x501)                 ; SCR_EL3: RW=1, HCE=1, NS=1 (SMD=0)
  (emit (a64-msr-scr-el3 1))
  (emit-imm32 1 #x3C5)                 ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 1))
  (emit-imm32 1 +el1-code+)
  (emit (a64-msr-elr-el3 1))
  (emit +insn-eret+))

(defun emit-el1-code ()
  (emit-at +el1-code+)
  (emit-imm32 1 +vbar-el1+)
  (emit (a64-msr-vbar-el1 1))
  (emit-imm32 1 +sp-el1+)
  (emit (a64-mov-sp 1))

  ;; 1) TZRAM isolation in NS EL1h: read returns 0 (RAZ), write dropped
  (emit (a64-ldrw 2 24 0))
  (emit (a64-strw 2 20 #x14))          ; [shared+14] = 0
  (emit-mmio-w32 24 0 #xDEADBEEF)      ; denied write

  ;; 2) Locked keyslot 5 readback returns 0 for words 0..3 and overwrite is dropped
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 4) do
      (emit-se-key-r 19 2 +keyslot+ i)
      (emit (a64-strw 2 20 (+ #x18 (* i 4))))
      (setq i (+ i 1))))
  (emit-se-key-w 19 +keyslot+ 0 #xDEADBEEF)
  (emit-se-key-r 19 2 +keyslot+ 0)
  (emit (a64-strw 2 20 #x28))          ; [shared+28] = 0

  ;; 3) SE AES-128-CBC decrypt 32-byte ciphertext using locked keyslot 5
  (emit-mmio-w32 19 #x010 #x1001A)     ; W1C INT_STATUS
  (emit-mmio-w32 19 #x804 #x4)         ; W1C ERR_STATUS
  (emit-mmio-w32 19 #x014 (ash 1 8))   ; ALG_AES 128-bit decrypt, dst=memory
  (emit-mmio-w32 19 #x304 (logior (ash +keyslot+ 24) (ash 3 5) (ash 3 1)))
  (emit-mmio-w32 19 #x318 1)           ; 2 blocks (32 bytes)
  (emit-mmio-w32 19 #x018 +in-ll-dec+)
  (emit-mmio-w32 19 #x024 +out-ll-dec+)
  (emit-mmio-w32 19 #x008 1)           ; START
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x40))          ; [shared+40] = INT_STATUS (#x1A)
  (emit (a64-ldrw 2 19 #x804))
  (emit (a64-strw 2 20 #x44))          ; [shared+44] = ERR_STATUS (0)

  ;; 4) Issue SMC #0 back to Secure EL3 and record sealed response
  (emit-imm32 0 +smc-fid+)
  (emit-imm32 1 +smc-arg+)
  (emit +insn-smc0+)
  (emit (a64-strw 0 20 #x2C))          ; [shared+2C] = sealed response
  (emit (a64-strw 1 20 #x30))          ; [shared+30] = status (1)

  ;; 5) Completion marker and halt
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))
  (emit +insn-wfi+))

(defun test-se-tz-keyslot-lock ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc:*soc-cpu* 0 sys.nx.soc:*soc-ns* 0)

  ;; Seed plaintext and linked lists in DRAM
  (write-words +pt-buf+ (nist-pt))
  (se-ll +in-ll-enc+  +pt-buf+  32)
  (se-ll +out-ll-enc+ +ct-buf+  32)
  (se-ll +in-ll-dec+  +ct-buf+  32)
  (se-ll +out-ll-dec+ +dec-buf+ 32)

  ;; Emit Secure EL3 vectors/entry and NS EL1h vectors/code
  (emit-el3-vectors)
  (emit-el3-entry)
  (emit-el1-vectors)
  (emit-el1-code)

  ;; Power on Core 0 at +tzram+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Run Core 0 until completion marker or step budget
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 400) (/= (r32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared+) (r32 (+ +shared+ #x04)))
         (list +done-mark+ 0))

  (check "Secure EL3 locked KEYTABLE_ACCESS[5] to #x7C and sticky write kept #x7C"
         (list (r32 (+ +shared+ #x08))
               (r32 (+ +shared+ #x0C))
               (r32 (+ +shared+ #x10)))
         '(#x7C #x7C 0))

  (check "Secure EL3 SE AES-128-CBC encrypt matches NIST SP 800-38A vector"
         (list (r32 (+ +shared+ #x34))
               (r32 (+ +shared+ #x38))
               (read-words +ct-buf+ 8))
         (list #x1A 0 (nist-ct)))

  (check "Secure EL3 SE SHA-256 hash matches exact 32-byte digest"
         (list (r32 (+ +shared+ #x3C))
               (read-words (+ +shared+ #x50) 8))
         (list #x1A (nist-sha256)))

  ;; Switch to Secure view on host to verify TZRAM cookie was preserved
  (setq sys.nx.soc:*soc-ns* 0)
  (check "TZRAM isolation blocked NS read/write and preserved Secure cookie"
         (list (r32 (+ +shared+ #x14))
               sys.nx.soc::*soc-tzram-denied*
               (r32 +tzram-cookie+))
         (list 0 2 +cookie-val+))

  (check "NS EL1h locked keyslot 5 reads back 0 and drops overwrite"
         (list (read-words (+ +shared+ #x18) 4)
               (r32 (+ +shared+ #x28)))
         '((0 0 0 0) 0))

  (check "NS EL1h SE AES-128-CBC decrypt via locked keyslot 5 recovers plaintext"
         (list (r32 (+ +shared+ #x40))
               (r32 (+ +shared+ #x44))
               (read-words +dec-buf+ 8))
         (list #x1A 0 (nist-pt)))

  (check "SMC #0 round-trip to Secure EL3 returned sealed response"
         (list (r32 (+ +shared+ #x2C))
               (r32 (+ +shared+ #x30)))
         (list (logxor +smc-seal-key+ +smc-arg+) 1))

  (check "no unmapped SoC accesses" sys.nx.soc:*soc-unmapped* 0))

(test-se-tz-keyslot-lock)
(format t "nx_ccplex_se_tz_keyslot_lock: all passed~%")
