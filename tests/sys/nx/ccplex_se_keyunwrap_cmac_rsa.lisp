;;;; ccplex_se_keyunwrap_cmac_rsa.lisp - Slice 122: CCPLEX Live Tegra X1 SE
;;;;   AES-CMAC + Keyslot-to-Keyslot Key-Unwrap (DST=KEYTABLE) + 2048-bit RSA:
;;;;   - Core 0 boots in Secure EL3 at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Loads master key into SE keyslot 12, locks KEYTABLE_ACCESS[12] (#x2B4)
;;;;        to #x7C (KEYREAD=0, KEYUPDATE=0, KEYUSE=1), and verifies readback = 0.
;;;;     2. Runs live SE AES-128-ECB decrypt with DST=KEYTABLE (#x014 bit 3) and
;;;;        SE_CRYPTO_KEYTABLE_DST (#x330) targeting keyslot 6 word quad 0,
;;;;        unwrapping a 16-byte key directly into keyslot 6 without exposing it
;;;;        in DRAM.
;;;;     3. Uses derived keyslot 6 to run live SE AES-128-ECB encrypt on a 16-byte
;;;;        test block and verifies the ciphertext matches the exact FIPS-197 vector.
;;;;     4. Computes live SE AES-128-CMAC (RFC 4493 Example 2, 16-byte message
;;;;        pre-XORed with K1) using HASH_ENB=1 and DST=HASH_REG, verifying
;;;;        SE_HASH_RESULT_0..3 match the exact 16-byte CMAC tag.
;;;;     5. Loads a 2048-bit odd RSA modulus N and exponent e=3 into RSA keyslot 0,
;;;;        runs live SE RSA modular exponentiation (M^3 > N, DST=RSA_OUTPUT),
;;;;        and verifies all 64 output limbs match pow(M, e, N).
;;;;     6. Sets HCR_EL2.RW=1, SCR_EL3=#x501, and ERETs to NS EL1h (+el1-code+).
;;;;   - In NS EL1h: writes completion marker and halts in WFI.
;;;;   - Zero unexpected EL1 faults, *soc-unmapped* == 0.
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

;; DRAM layout
(defconstant +el1-code+      #x80010000)
(defconstant +vbar-el1+      #x80011000)
(defconstant +sp-el1+        #x80018000)
(defconstant +shared+        #x80020000)

(defconstant +in-ll-unwrap+  #x80100000)
(defconstant +in-ll-enc+     #x80100040)
(defconstant +out-ll-enc+    #x80100080)
(defconstant +in-ll-cmac+    #x801000C0)
(defconstant +in-ll-rsa+     #x80100100)

(defconstant +wrapped-buf+   #x80100200)
(defconstant +pt-buf+        #x80100240)
(defconstant +ct-buf+        #x80100280)
(defconstant +cmac-buf+      #x801002C0)
(defconstant +rsa-mod-buf+   #x80100400)
(defconstant +rsa-in-buf+    #x80100600)
(defconstant +rsa-out-buf+   #x80100800)

(defconstant +master-slot+   12)
(defconstant +derived-slot+  6)
(defconstant +cmac-slot+     7)
(defconstant +se-kta12+      #x2B4) ; SE_CRYPTO_KEYTABLE_ACCESS[12] = #x284 + 4*12
(defconstant +done-mark+     #xCAFE1220)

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
(defun a64-addx-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-subsw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x71000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-b-ne (imm19)
  (declare (type u32 imm19))
  (logior #x54000001 (ash (logand imm19 #x7FFFF) 5)))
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

;; Test vectors (little-endian u32 words), verified against FIPS-197 & RFC 4493
(defun master-key  () '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defun wrapped-key () '(#xAAE9F48D #x3A57C7C5 #x55D0D827 #x4BD6E4D6))
(defun test-pt     () '(#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373))
(defun want-ct     () '(#x2074370F #x31AEE1BB #x7E51F918 #x2268CEC1))
(defun cmac-mlast  () '(#xFA682F90 #xF0AC311B #x9E9EB895 #xF4BFA501))
(defun cmac-tag    () '(#xB4160A07 #x44414D6B #x9DDD9BF7 #x7C284AD0))

;; 2048-bit odd RSA modulus N, e=3, message M (big-endian bytes in DRAM),
;; and expected C = pow(M, 3, N) (64 little-endian u32 limbs)
(defun seed-rsa-modulus (pa)
  (declare (type u64 pa))
  (w32 (+ pa (* 0 4))  #x76543211)
  (w32 (+ pa (* 1 4))  #xFEDCBA98)
  (w32 (+ pa (* 31 4)) #xBCDEF000)
  (w32 (+ pa (* 32 4)) #x3456789A)
  (w32 (+ pa (* 33 4)) #x00000012)
  (w32 (+ pa (* 63 4)) #x80000000))

(defun seed-rsa-input (pa)
  (declare (type u64 pa))
  (w32 (+ pa (* 42 4)) #x00000010)
  (w32 (+ pa (* 60 4)) #x26594131)
  (w32 (+ pa (* 61 4)) #x93975853)
  (w32 (+ pa (* 62 4)) #x64628423)
  (w32 (+ pa (* 63 4)) #x95278333))

(defun want-rsa-c ()
  '(#x87A506AD #x4F6EDB6F #xA71BF517 #xC66DF225
    #x67543658 #x4ECA591B #xEDE76C3E #xDD54A68F
    #x624CE179 #x7D09390B #xC7286032 #x01D2C947
    #x00000000 #x00000000 #x00000000 #x00000000
    #x00000000 #x00000000 #x00000000 #x00000000
    #x00000000 #xB0000000 #xCB3D6362 #xEC85F901
    #x42AF7418 #xEAC5771D #x4A6C13FC #xB3D6DC2A
    #xD313DBA1 #x01C6E3E6 #x00000000 #x00000000
    #x00000000 #xECA86422 #xFDB97530 #xFFFFFFFF
    #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF
    #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF #xBEFFFFFF
    #x2C9A8976 #xB96A8D27 #x72FA09C6 #x0093C40B
    #x00000000 #x00000000 #x00000000 #x00000000
    #x00000000 #x00000000 #x00000000 #x00000000
    #x00000000 #x00000000 #x00000000 #x00000000
    #x00000000 #x00000000 #x00000000 #x00000000))

(defun emit-el1-vectors ()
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
  ;; x19 = +se+, x20 = +shared+
  (emit-at +tzram+)
  (emit-imm32 19 +se+)
  (emit-imm32 20 +shared+)

  ;; 1) Load master key into SE keyslot 12 and lock KEYTABLE_ACCESS[12] = #x7C
  (let ((i 0))
    (declare (type u32 i))
    (dolist (w (master-key))
      (emit-se-key-w 19 +master-slot+ i w)
      (setq i (+ i 1))))
  (emit-mmio-w32 19 +se-kta12+ #x7C)
  (emit (a64-ldrw 2 19 +se-kta12+))
  (emit (a64-strw 2 20 #x08))          ; [shared+08] = #x7C
  (emit-se-key-r 19 2 +master-slot+ 0)
  (emit (a64-strw 2 20 #x0C))          ; [shared+0C] = 0

  ;; 2) AES-128-ECB key-unwrap: decrypt wrapped-key using locked slot 12 -> DST=KEYTABLE slot 6
  (emit-mmio-w32 19 #x010 #x1001A)     ; W1C INT_STATUS
  (emit-mmio-w32 19 #x804 #x4)         ; W1C ERR_STATUS
  (emit-mmio-w32 19 #x014 (logior (ash 1 8) (ash 2 2))) ; DEC_ALG=AES, DST=KEYTABLE (2)
  (emit-mmio-w32 19 #x304 (ash +master-slot+ 24))       ; ECB decrypt, slot 12
  (emit-mmio-w32 19 #x330 (ash +derived-slot+ 8))       ; KEYTABLE_DST = slot 6, quad 0
  (emit-mmio-w32 19 #x318 0)                            ; 1 block (16 bytes)
  (emit-mmio-w32 19 #x018 +in-ll-unwrap+)
  (emit-mmio-w32 19 #x008 1)                            ; START
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x10))          ; [shared+10] = INT_STATUS (#x1A)
  (emit (a64-ldrw 2 19 #x804))
  (emit (a64-strw 2 20 #x14))          ; [shared+14] = ERR_STATUS (0)

  ;; 3) AES-128-ECB encrypt using derived keyslot 6 (never exposed in DRAM)
  (emit-mmio-w32 19 #x010 #x1001A)
  (emit-mmio-w32 19 #x804 #x4)
  (emit-mmio-w32 19 #x014 (ash 1 12))                   ; ENC_ALG=AES, DST=MEMORY (0)
  (emit-mmio-w32 19 #x304 (logior (ash +derived-slot+ 24) (ash 1 8))) ; ECB encrypt, slot 6
  (emit-mmio-w32 19 #x318 0)                            ; 1 block (16 bytes)
  (emit-mmio-w32 19 #x018 +in-ll-enc+)
  (emit-mmio-w32 19 #x024 +out-ll-enc+)
  (emit-mmio-w32 19 #x008 1)                            ; START
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x18))          ; [shared+18] = INT_STATUS (#x1A)
  (emit (a64-ldrw 2 19 #x804))
  (emit (a64-strw 2 20 #x1C))          ; [shared+1C] = ERR_STATUS (0)

  ;; 4) AES-128-CMAC (RFC 4493 Example 2: 16-byte msg XORed with K1) in keyslot 7
  (let ((i 0))
    (declare (type u32 i))
    (dolist (w (master-key))
      (emit-se-key-w 19 +cmac-slot+ i w)
      (setq i (+ i 1))))
  (emit-mmio-w32 19 #x010 #x1001A)
  (emit-mmio-w32 19 #x804 #x4)
  (emit-mmio-w32 19 #x014 (logior (ash 1 12) (ash 1 2))) ; ENC_ALG=AES, DST=HASH_REG (1)
  (emit-mmio-w32 19 #x304 (logior (ash +cmac-slot+ 24) (ash 1 8) (ash 2 5) (ash 2 1) 1))
  (emit-mmio-w32 19 #x318 0)                            ; 1 block (16 bytes)
  (emit-mmio-w32 19 #x018 +in-ll-cmac+)
  (emit-mmio-w32 19 #x008 1)                            ; START
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x20))          ; [shared+20] = INT_STATUS (#x1A)
  (emit (a64-ldrw 2 19 #x804))
  (emit (a64-strw 2 20 #x24))          ; [shared+24] = ERR_STATUS (0)
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 4) do
      (emit (a64-ldrw 2 19 (+ #x030 (* i 4))))
      (emit (a64-strw 2 20 (+ #x30 (* i 4))))
      (setq i (+ i 1))))

  ;; 5) 2048-bit RSA modular exponentiation (slot 0, e=3, DST=SE_RSA_OUTPUT)
  (emit-mmio-w32 19 #x400 0)          ; SE_RSA_CONFIG: keyslot 0
  (emit-mmio-w32 19 #x404 3)          ; SE_RSA_KEY_SIZE: 3 => 64 words (2048-bit)
  (emit-mmio-w32 19 #x408 1)          ; SE_RSA_EXP_SIZE: 1 word
  ;; Write exponent word 0 = 3 (ty=0, slot=0, word=0)
  (emit-mmio-w32 19 #x420 0)
  (emit-mmio-w32 19 #x424 3)
  ;; Load 64 modulus limbs from +rsa-mod-buf+ into SE_RSA_KEYTABLE (ty=1, slot=0)
  (emit-imm32 3 +rsa-mod-buf+)
  (emit-imm32 4 #x40)
  (emit-imm32 5 64)
  (emit (a64-strw 4 19 #x420))
  (emit (a64-ldrw 2 3 0))
  (emit (a64-strw 2 19 #x424))
  (emit (a64-addx-imm 3 3 4))
  (emit (a64-addw-imm 4 4 1))
  (emit (a64-subsw-imm 5 5 1))
  (emit (a64-b-ne #x7FFFA))            ; -6 instructions
  ;; Execute RSA modexp -> SE_RSA_OUTPUT (#x428..#x524)
  (emit-mmio-w32 19 #x010 #x1001A)
  (emit-mmio-w32 19 #x804 #x4)
  (emit-mmio-w32 19 #x014 (logior (ash 4 12) (ash 4 2))) ; ENC_ALG=RSA (4), DST=RSA_OUTPUT (4)
  (emit-mmio-w32 19 #x018 +in-ll-rsa+)
  (emit-mmio-w32 19 #x008 1)                            ; START
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x28))          ; [shared+28] = INT_STATUS (#x1A)
  (emit (a64-ldrw 2 19 #x804))
  (emit (a64-strw 2 20 #x2C))          ; [shared+2C] = ERR_STATUS (0)
  ;; Copy 64 SE_RSA_OUTPUT words to +rsa-out-buf+
  (emit-imm32 3 (+ +se+ #x428))
  (emit-imm32 4 +rsa-out-buf+)
  (emit-imm32 5 64)
  (emit (a64-ldrw 2 3 0))
  (emit (a64-strw 2 4 0))
  (emit (a64-addx-imm 3 3 4))
  (emit (a64-addx-imm 4 4 4))
  (emit (a64-subsw-imm 5 5 1))
  (emit (a64-b-ne #x7FFFB))            ; -5 instructions

  ;; 6) Set HCR_EL2.RW=1 and drop to NS EL1h at +el1-code+
  (emit-imm32 1 #x80000000)
  (emit (logior #xD51C1100 1))          ; MSR HCR_EL2, x1
  (emit-imm32 1 #x501)                 ; SCR_EL3: RW=1, HCE=1, NS=1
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
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))
  (emit +insn-wfi+))

(defun test-se-keyunwrap-cmac-rsa ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc:*soc-cpu* 0 sys.nx.soc:*soc-ns* 0)

  ;; Seed DRAM buffers and linked lists
  (write-words +wrapped-buf+ (wrapped-key))
  (write-words +pt-buf+ (test-pt))
  (write-words +cmac-buf+ (cmac-mlast))
  (seed-rsa-modulus +rsa-mod-buf+)
  (seed-rsa-input +rsa-in-buf+)

  (se-ll +in-ll-unwrap+ +wrapped-buf+ 16)
  (se-ll +in-ll-enc+    +pt-buf+      16)
  (se-ll +out-ll-enc+   +ct-buf+      16)
  (se-ll +in-ll-cmac+   +cmac-buf+    16)
  (se-ll +in-ll-rsa+    +rsa-in-buf+  256)

  ;; Emit Secure EL3 entry and NS EL1h vectors/code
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
    (loop while (and (< steps 2000) (/= (r32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared+) (r32 (+ +shared+ #x04)))
         (list +done-mark+ 0))

  (check "Secure EL3 locked keyslot 12 KEYTABLE_ACCESS to #x7C with readback 0"
         (list (r32 (+ +shared+ #x08)) (r32 (+ +shared+ #x0C)))
         '(#x7C 0))

  (check "SE AES-128-ECB key-unwrap (DST=KEYTABLE) into keyslot 6 succeeded"
         (list (r32 (+ +shared+ #x10)) (r32 (+ +shared+ #x14)))
         '(#x1A 0))

  (check "derived keyslot 6 AES-128-ECB encrypt matches exact FIPS-197 vector"
         (list (r32 (+ +shared+ #x18))
               (r32 (+ +shared+ #x1C))
               (read-words +ct-buf+ 4))
         (list #x1A 0 (want-ct)))

  (check "SE AES-128-CMAC matches RFC 4493 Example 2 tag"
         (list (r32 (+ +shared+ #x20))
               (r32 (+ +shared+ #x24))
               (read-words (+ +shared+ #x30) 4))
         (list #x1A 0 (cmac-tag)))

  (check "SE 2048-bit RSA modular exponentiation (e=3) matches pow(M, e, N)"
         (list (r32 (+ +shared+ #x28))
               (r32 (+ +shared+ #x2C))
               (read-words +rsa-out-buf+ 64))
         (list #x1A 0 (want-rsa-c)))

  (check "no unmapped SoC accesses" sys.nx.soc:*soc-unmapped* 0))

(test-se-keyunwrap-cmac-rsa)
(format t "nx_ccplex_se_keyunwrap_cmac_rsa: all passed~%")
