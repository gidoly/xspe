;;;; ccplex_pk11_pk21_secmon_boot.lisp - T210 NX LLE Package1.1 -> Package2 (PK21) boot chain:
;;;;   Exercises xspe's AArch64 CPU and Tegra X1 SoC models (UNVERIFIED live boot):
;;;;   EL3 SecMon in TZRAM unwraps keyslot 8 from a synthetic/invented TSEC root key in keyslot 13
;;;;   via SE KEYTABLE_DST, locks keyslots 12/13 (NS-denied) and keyslot 8 (KEYREAD/KEYUPDATE-disabled,
;;;;   KEYUSE kept), decrypts the published 64-byte (4-block) NIST SP 800-38A F.5.1 AES-128-CTR test
;;;;   vector via SE AES-128-CTR, locks SB_CSR.NS_RST_VEC_WR_DIS, confirms SE_TZRAM_SECURITY=1, and
;;;;   drops to NS EL1 in normal DRAM; NS EL1 verifies decrypted plaintext, verifies TZRAM/keyslot/SB
;;;;   lock enforcement (reading SB_AA64_RESET_LOW immediately before SmcCpuOn), and invokes
;;;;   Atmosphere/Exosphere SMCs (SmcSetConfig, SmcGetConfig, SmcGenerateRandomBytes via SE RNG x2,
;;;;   SmcCpuOn powering on Core 1 via PMC/CAR/SB -> TZRAM EL3 stub -> NS EL1 DRAM entry).
;;;; Sources:
;;;;   - Atmosphere (secmon_smc_handler.cpp, secmon_smc_info.cpp, kern_secure_monitor.hpp) for SMC IDs,
;;;;     argument registers, config item 65000 (ExosphereApiVersion), and result codes 0 and 2.
;;;;   - NIST SP 800-38A Section F.5.1 (CTR-AES128.Encrypt / Decrypt) for the 4-block AES-128-CTR vector.
;;;;   - Note: tsec-root-key is an invented/synthetic test key; the AES-128-CTR key/IV/PT/CT are
;;;;     published NIST SP 800-38A F.5.1 test data.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-pk11-pk21-secmon-boot
  (:use :cl :core :lib :dev :dev.soc.tegra :isa.a64 :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-pk11-pk21-secmon-boot)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C200)
(defconstant +pmc+             #x7000E400)
(defconstant +se+              #x70012000)

;; Secure TZRAM layout (EL3 SecMon only; SE_TZRAM_SECURITY resets to 1)
(defconstant +tzram+           #x7C010000)
(defconstant +core1-el3-stub+  #x7C010400)
(defconstant +secmon-state+    #x7C010800) ; +00 cfg_val, +08 core1_entry, +10 core1_ctx
(defconstant +vbar-el3+        #x7C011000)
(defconstant +smc-dispatch+    #x7C011800)

;; Normal DRAM layout (NS EL1 Horizon Kernel1 / Core 1 + SE DMA buffers)
(defconstant +pk2-pt+          #x80200000) ; 64-byte decrypted PK21 image (4 CTR blocks)
(defconstant +el1-entry+       #x80200800) ; NS EL1 Kernel1 entry (Core 0)
(defconstant +core1-entry+     #x80200C00) ; NS EL1 entry (Core 1)
(defconstant +mbox+            #x80201000) ; shared test result mailbox

(defconstant +pk2-key-ll+      #x80300000)
(defconstant +pk2-wrapped-key+ #x80300020)
(defconstant +pk2-in-ll+       #x80300040)
(defconstant +pk2-out-ll+      #x80300060)
(defconstant +pk2-ct+          #x80300100)
(defconstant +rng-ll+          #x80300200)
(defconstant +rng-buf+         #x80300220)
(defconstant +scratch+         #x80300300)

;; Mailbox offsets (at +mbox+)
(defconstant +mb-tzram-read+   #x00)
(defconstant +mb-key13-read+   #x04)
(defconstant +mb-cfg-rc+       #x08)
(defconstant +mb-cfg-val+      #x0C)
(defconstant +mb-rnd1-lo+      #x10)
(defconstant +mb-rnd1-hi+      #x18)
(defconstant +mb-rnd2-lo+      #x20)
(defconstant +mb-rnd2-hi+      #x28)
(defconstant +mb-cpuon-rc+     #x30)
(defconstant +mb-core0-done+   #x34)
(defconstant +mb-sb-after-ns+  #x38)
(defconstant +mb-core1-cookie+ #x40)
(defconstant +mb-core1-mpidr+  #x44)
(defconstant +mb-core1-ctx+    #x48)

;; Exosphere SMC IDs (Atmosphere: kern_secure_monitor.hpp, secmon_smc_handler.cpp, secmon_smc_info.cpp)
(defconstant +smc-set-config+  #xC3000401)
(defconstant +smc-get-config+  #xC3000002)
(defconstant +smc-gen-random+  #xC3000006)
(defconstant +smc-cpu-on+      #xC4000003)

(defconstant +cfg-item-exo+    65000)      ; ExosphereApiVersion (secmon_smc_info.cpp)
(defconstant +cfg-val-exo+     #x00130000)
(defconstant +core1-ctx-val+   #xC04E0001)
(defconstant +core1-cookie+    #x43314F4B) ; "C1OK"

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r64 (pa) (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun read-words (pa count)
  (loop for i below count collect (dev-dma-read32 (+ pa (* 4 i)))))
(defun write-words (pa words)
  (loop for w in words for i from 0 do (dev-dma-write32 (+ pa (* 4 i)) w)))

(defun se-ll (ll-pa buf-pa size)
  (dev-dma-write32 ll-pa 0)
  (dev-dma-write32 (+ ll-pa 4) buf-pa)
  (dev-dma-write32 (+ ll-pa 8) size))

(defun host-load-keyslot (slot words)
  (loop for w in words for i from 0 do
    (w32 (+ +se+ #x31C) (logior (ash slot 4) i))
    (w32 (+ +se+ #x320) w)))

(defun host-se-aes128-ecb-enc (slot key pt-words out-pa)
  (write-words +scratch+ pt-words)
  (se-ll +pk2-key-ll+ +scratch+ 16)
  (se-ll +pk2-out-ll+ out-pa 16)
  (host-load-keyslot slot key)
  (w32 (+ +se+ #x014) (ash 1 12)) ; ENC_ALG=AES, 128-bit, dst=memory
  (w32 (+ +se+ #x304) (logior (ash 1 8) (ash slot 24)))
  (w32 (+ +se+ #x318) 0)
  (w32 (+ +se+ #x018) +pk2-key-ll+)
  (w32 (+ +se+ #x024) +pk2-out-ll+)
  (w32 (+ +se+ #x008) 1)
  (read-words out-pa 4))

(defun host-se-aes128-ctr (slot key iv-words pt-words out-pa)
  (let* ((nbytes (* 4 (length pt-words)))
         (blocks (/ nbytes 16)))
    (write-words +scratch+ pt-words)
    (se-ll +pk2-in-ll+ +scratch+ nbytes)
    (se-ll +pk2-out-ll+ out-pa nbytes)
    (host-load-keyslot slot key)
    (loop for w in iv-words for i from 0 do
      (w32 (+ +se+ #x308 (* 4 i)) w))
    (w32 (+ +se+ #x014) (ash 1 12)) ; ENC_ALG=AES, 128-bit, dst=memory
    (w32 (+ +se+ #x304) (logior (ash slot 24) (ash 1 11) (ash 1 8) (ash 3 3) (ash 3 1)))
    (w32 (+ +se+ #x318) (- blocks 1))
    (w32 (+ +se+ #x018) +pk2-in-ll+)
    (w32 (+ +se+ #x024) +pk2-out-ll+)
    (w32 (+ +se+ #x008) 1)
    (read-words out-pa (length pt-words))))

;; ---- Minimal AArch64 assembler with label fixups ----
(defvar *pc* 0)
(defvar *labels* nil)
(defvar *fixups* nil)

(defun asm-begin (pa) (setq *pc* pa *labels* nil *fixups* nil))
(defun emit (insn) (w32 *pc* insn) (setq *pc* (+ *pc* 4)))
(defun label (name) (push (cons name *pc*) *labels*))
(defun emit-b (name) (push (list *pc* :b name) *fixups*) (emit #x14000000))
(defun emit-beq (name) (push (list *pc* :beq name) *fixups*) (emit #x54000000))
(defun emit-bne (name) (push (list *pc* :bne name) *fixups*) (emit #x54000001))
(defun emit-cbz (rt name) (push (list *pc* :cbz name rt) *fixups*) (emit #x34000000))

(defun asm-finish ()
  (dolist (fx *fixups*)
    (let* ((at (first fx))
           (kind (second fx))
           (pair (assoc (third fx) *labels*))
           (target (if pair (cdr pair) (error "missing label ~S" (third fx))))
           (off (ash (- target at) -2)))
      (cond ((eq kind :b)
             (w32 at (logior #x14000000 (logand off #x3FFFFFF))))
            ((eq kind :beq)
             (w32 at (logior #x54000000 (ash (logand off #x7FFFF) 5))))
            ((eq kind :bne)
             (w32 at (logior #x54000001 (ash (logand off #x7FFFF) 5))))
            ((eq kind :cbz)
             (w32 at (logior #x34000000 (ash (logand off #x7FFFF) 5) (fourth fx)))))))
  (setq *labels* nil *fixups* nil))

(defun a64-movz (rd imm16 hw) (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw) (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off) (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off) (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off) (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off) (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-cmp-reg (rn rm) (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-orr-reg (rd rn rm) (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-reg (rd rm) (logior #xAA0003E0 (ash rm 16) rd))
(defun a64-ubfx2 (rd rn) (logior #xD3400400 (ash rn 5) rd)) ; ubfx rd, rn, #0, #2

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-st32 (base-reg off val)
  (emit-imm32 10 val)
  (emit (a64-strw 10 base-reg off)))

(defun emit-branch-abs (from-pa target-pa)
  (w32 from-pa (logior #x14000000 (logand (ash (- target-pa from-pa) -2) #x3FFFFFF))))

(defun power-on-core0 ()
  (w32 (+ +pmc+ #x30) #x100) ; CRAIL (0)
  (w32 (+ +pmc+ #x30) #x10F) ; C0NC  (15)
  (w32 (+ +pmc+ #x30) #x10E) ; CE0   (14)
  (w32 (+ +flow+ #x040) 1)   ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x030) (logior +tzram+ 1))
  (w32 (+ +sb+ #x034) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun step-until (pred limit label-name)
  (dotimes (i limit
              (let ((c0 (aref *ccplex* 0)) (c1 (aref *ccplex* 1)))
                (error "TIMEOUT ~A after ~D steps (c0 pc=~X el=~D exc=~D esr3=~X elr3=~X spsr3=~X, c1 pc=~X el=~D exc=~D)"
                       label-name limit
                       (a64-pc c0) (a64-el c0) (a64-exc c0)
                       (aref (a64-sr c0) +sr-esr-el3+)
                       (aref (a64-sr c0) +sr-elr-el3+)
                       (aref (a64-sr c0) isa.a64::+sr-spsr-el3+)
                       (a64-pc c1) (a64-el c1) (a64-exc c1))))
    (let ((c0 (aref *ccplex* 0)))
      (when (= (a64-pc c0) (+ +vbar-el3+ #x200))
        (error "EL3-SYNC at step ~D: esr3=~X elr3=~X spsr3=~X x0=~X x9=~X x10=~X"
               i
               (aref (a64-sr c0) +sr-esr-el3+)
               (aref (a64-sr c0) +sr-elr-el3+)
               (aref (a64-sr c0) isa.a64::+sr-spsr-el3+)
               (aref (a64-x c0) 0)
               (aref (a64-x c0) 9)
               (aref (a64-x c0) 10))))
    (when (funcall pred) (return i))
    (ccplex-step)))

(defun test-pk11-pk21-secmon-boot ()
  ;; Synthetic/invented TSEC root key + published NIST SP 800-38A F.5.1 AES-128-CTR 4-block vector
  ;; (little-endian 32-bit words matching Tegra SE DMA byte layout).
  (let ((tsec-root-key '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001))
        ;; NIST SP 800-38A F.5.1 Key: 2b7e1516 28aed2a6 abf71588 09cf4f3c
        (pk2-key       '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
        ;; NIST SP 800-38A F.5.1 Init Counter: f0f1f2f3 f4f5f6f7 f8f9fafb fcfdfeff
        (pk2-iv        '(#xF3F2F1F0 #xF7F6F5F4 #xFBFAF9F8 #xFFFEFDFC))
        ;; NIST SP 800-38A F.5.1 4-block Plaintext (64 bytes)
        (pk2-pt        '(#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373
                         #x578A2DAE #x9CAC031E #xAC6FB79E #x518EAF45
                         #x461CC830 #x11E45CA3 #x19C1FBE5 #xEF520A1A
                         #x45249FF6 #x179B4FDF #x7B412BAD #x10376CE6))
        ;; NIST SP 800-38A F.5.1 4-block Published Ciphertext (64 bytes, independent of SE)
        (pk2-ct        '(#x91614D87 #x26E320B6 #x6468EF1B #xCEB60D99
                         #x6BF60698 #xFFFD7079 #x7B181786 #xFFFDFFB9
                         #x3EDFE45A #x5ED3D5DB #x02094F5B #xAB3EB00D
                         #xDA1D031E #xD103BE2F #xA0702179 #xEE9C00F3))
        (wrapped-key nil))
    ;; Precompute wrapped key blob via SE ECB before cold reset; ciphertext is published NIST F.5.1
    (soc-reset)
    (setq wrapped-key (host-se-aes128-ecb-enc 13 tsec-root-key pk2-key +pk2-wrapped-key+))
    ;; Full cold reset: wipe keyslots, RNG counter, mailbox, and decrypted output
    (soc-reset)
    (host-load-keyslot 13 tsec-root-key)
    (write-words +pk2-wrapped-key+ wrapped-key)
    (write-words +pk2-ct+ pk2-ct)
    (se-ll +pk2-key-ll+ +pk2-wrapped-key+ 16)
    (se-ll +pk2-in-ll+ +pk2-ct+ 64)
    (se-ll +pk2-out-ll+ +pk2-pt+ 64)
    (se-ll +rng-ll+ +rng-buf+ 16)
    (dotimes (i 16) (w32 (+ +pk2-pt+ (* 4 i)) 0))
    (dotimes (i 24) (w32 (+ +mbox+ (* 4 i)) 0))
    (dotimes (i 8)  (w32 (+ +secmon-state+ (* 4 i)) 0))

    ;; ---- EL3 SecMon entry in TZRAM (+tzram+) ----
    (asm-begin +tzram+)
    (emit-imm32 9 +se+)
    ;; 1) Unwrap PK21 key from slot 13 -> slot 8 via KEYTABLE_DST
    (emit-st32 9 #x014 #x00000108)           ; DEC_ALG=AES(1), DST=KEYTABLE(2)
    (emit-st32 9 #x304 (ash 13 24))          ; slot 13, ECB decrypt
    (emit-st32 9 #x330 (ash 8 8))            ; DST slot 8, quad 0
    (emit-st32 9 #x318 0)                    ; 1 block
    (emit-st32 9 #x018 +pk2-key-ll+)
    (emit-st32 9 #x024 0)
    (emit-st32 9 #x008 1)                    ; START
    ;; 2) Lock keyslots 12/13 from NS access (SE_CRYPTO_SECURITY_PERKEY)
    (emit-st32 9 #x280 #xCFFF)
    ;; 3) Lock slot 8 KEYREAD/KEYUPDATE while keeping KEYUSE (bit 6)
    (emit-st32 9 (+ #x284 (* 4 8)) #x7C)
    ;; 4) Decrypt 64-byte (4-block) PK21 image via SE AES-128-CTR into DRAM (+pk2-pt+)
    (loop for w in pk2-iv for i from 0 do
      (emit-st32 9 (+ #x308 (* 4 i)) w))
    (emit-st32 9 #x014 (ash 1 12))           ; ENC_ALG=AES(1), DST=MEMORY(0)
    (emit-st32 9 #x304 (logior (ash 8 24) (ash 1 11) (ash 1 8) (ash 3 3) (ash 3 1)))
    (emit-st32 9 #x318 3)                    ; 4 blocks (64 bytes)
    (emit-st32 9 #x018 +pk2-in-ll+)
    (emit-st32 9 #x024 +pk2-out-ll+)
    (emit-st32 9 #x008 1)                    ; START
    ;; 5) Lock SB_CSR.NS_RST_VEC_WR_DIS (bit 1) so NS EL1 cannot alter reset vector
    (emit-imm32 9 +sb+)
    (emit-st32 9 #x000 #x02)
    ;; 6) Set VBAR_EL3, HCR_EL2.RW=1 (NS EL1 AArch64), and drop to NS EL1 in DRAM (+el1-entry+)
    (emit-imm32 0 +vbar-el3+)
    (emit #xD51EC000)                         ; msr vbar_el3, x0
    (emit (a64-movz 0 #x8000 1))             ; HCR_EL2: RW=1 (bit 31)
    (emit #xD51C1100)                         ; msr hcr_el2, x0
    (emit (a64-movz 0 #x501 0))              ; SCR_EL3: RW=1, HCE=1, SMD=0, NS=1
    (emit #xD51E1100)                         ; msr scr_el3, x0
    (emit (a64-movz 0 #x3C5 0))              ; SPSR_EL3: EL1h, DAIF masked
    (emit #xD51E4000)                         ; msr spsr_el3, x0
    (emit-imm32 0 +el1-entry+)
    (emit #xD51E4020)                         ; msr elr_el3, x0
    (emit #xD5033FDF)                         ; isb
    (emit #xD69F03E0)                         ; eret
    (asm-finish)

    ;; VBAR_EL3 + 0x200 slot (catch first unexpected EL3 sync exception)
    (w32 (+ +vbar-el3+ #x200) #x14000000)
    ;; VBAR_EL3 + 0x400 slot (128 bytes): branch to full SMC dispatcher
    (emit-branch-abs (+ +vbar-el3+ #x400) +smc-dispatch+)

    ;; ---- EL3 SMC dispatcher (+smc-dispatch+) ----
    (asm-begin +smc-dispatch+)
    (emit-imm32 10 +smc-set-config+)
    (emit (a64-cmp-reg 0 10))
    (emit-beq 'smc-set-cfg)
    (emit-imm32 10 +smc-get-config+)
    (emit (a64-cmp-reg 0 10))
    (emit-beq 'smc-get-cfg)
    (emit-imm32 10 +smc-gen-random+)
    (emit (a64-cmp-reg 0 10))
    (emit-beq 'smc-rng)
    (emit-imm32 10 +smc-cpu-on+)
    (emit (a64-cmp-reg 0 10))
    (emit-beq 'smc-cpu-on)
    (emit (a64-movz 0 1 0))                  ; unknown SMC
    (emit #xD69F03E0)

    (label 'smc-set-cfg)
    (emit-imm32 10 +cfg-item-exo+)
    (emit (a64-cmp-reg 1 10))
    (emit-bne 'smc-err)
    (emit-imm32 9 +secmon-state+)
    (emit (a64-strw 3 9 0))                  ; SmcSetConfig passes value in x3 (secmon_smc_info.cpp)
    (emit (a64-movz 0 0 0))
    (emit #xD69F03E0)

    (label 'smc-get-cfg)
    (emit-imm32 10 +cfg-item-exo+)
    (emit (a64-cmp-reg 1 10))
    (emit-bne 'smc-err)
    (emit-imm32 9 +secmon-state+)
    (emit (a64-ldrw 1 9 0))
    (emit (a64-movz 0 0 0))
    (emit #xD69F03E0)

    (label 'smc-rng)
    (emit-imm32 9 +se+)
    (emit-st32 9 #x014 (ash 2 12))           ; ENC_ALG=RNG(2), DST=MEMORY(0)
    (emit-st32 9 #x304 0)
    (emit-st32 9 #x318 0)                    ; 1 block (16 bytes)
    (emit-st32 9 #x024 +rng-ll+)
    (emit-st32 9 #x008 1)                    ; START
    (emit-imm32 9 +rng-buf+)
    (emit (a64-ldrx 1 9 0))
    (emit (a64-ldrx 2 9 8))
    (emit (a64-movz 0 0 0))
    (emit #xD69F03E0)

    (label 'smc-cpu-on)
    (emit-imm32 9 +secmon-state+)
    (emit (a64-strx 2 9 #x08))               ; save Core 1 NS EL1 entry
    (emit (a64-strx 3 9 #x10))               ; save Core 1 context
    (emit-imm32 9 +sb+)
    (emit-st32 9 #x030 (logior +core1-el3-stub+ 1))
    (emit-st32 9 #x034 0)
    (emit-imm32 9 +pmc+)
    (emit-st32 9 #x030 #x109)               ; toggle CE1 (partid 9) ON
    (emit-imm32 9 +car+)
    (emit-st32 9 #x454 #x00020002)          ; release CPURESET1 | CORERESET1
    (emit (a64-movz 0 0 0))
    (emit #xD69F03E0)

    (label 'smc-err)
    (emit (a64-movz 0 2 0))
    (emit #xD69F03E0)
    (asm-finish)

    ;; ---- Core 1 cold-reset EL3 stub in TZRAM (+core1-el3-stub+) ----
    (asm-begin +core1-el3-stub+)
    (emit #xD53800A0)                        ; mrs x0, mpidr_el1
    (emit (a64-ubfx2 0 0))
    (emit (a64-movz 1 1 0))
    (emit (a64-cmp-reg 0 1))
    (emit-bne 'c1-park)
    (emit-imm32 9 +secmon-state+)
    (emit (a64-ldrx 10 9 #x08))              ; NS EL1 entry
    (emit (a64-ldrx 0 9 #x10))               ; context -> x0
    (emit (a64-movz 1 #x8000 1))              ; HCR_EL2: RW=1 (bit 31)
    (emit #xD51C1101)                        ; msr hcr_el2, x1
    (emit (a64-movz 1 #x501 0))              ; SCR_EL3: RW=1, HCE=1, NS=1
    (emit #xD51E1101)                        ; msr scr_el3, x1
    (emit (a64-movz 1 #x3C5 0))              ; SPSR_EL3: EL1h, DAIF masked
    (emit #xD51E4001)                        ; msr spsr_el3, x1
    (emit #xD51E402A)                        ; msr elr_el3, x10
    (emit #xD5033FDF)                        ; isb
    (emit #xD69F03E0)                        ; eret
    (label 'c1-park)
    (emit #xD503205F)                        ; wfe
    (emit-b 'c1-park)
    (asm-finish)

    ;; ---- Core 0 NS EL1 Horizon Kernel1 entry in DRAM (+el1-entry+) ----
    (asm-begin +el1-entry+)
    (emit-imm32 19 +mbox+)
    ;; Attempt NS read of TZRAM (must return 0 and increment sys.nx.soc::*soc-tzram-denied*)
    (emit-imm32 9 +tzram+)
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 19 +mb-tzram-read+))
    ;; Attempt NS read of locked SE keyslot 13 word 0 (must return 0)
    (emit-imm32 9 +se+)
    (emit-st32 9 #x31C (ash 13 4))
    (emit (a64-ldrw 10 9 #x320))
    (emit (a64-strw 10 19 +mb-key13-read+))
    ;; Attempt NS write to SB_AA64_RESET_LOW (must be ignored by NS_RST_VEC_WR_DIS)
    ;; Read it back immediately at NS EL1 before SmcCpuOn overwrites it from EL3.
    (emit-imm32 9 +sb+)
    (emit-st32 9 #x030 #xDEADBEE1)
    (emit (a64-ldrw 10 9 #x030))
    (emit (a64-strw 10 19 +mb-sb-after-ns+))
    ;; SmcSetConfig(item=65000, sub=0, val=0x00130000 in x3) + SmcGetConfig
    (emit-imm32 0 +smc-set-config+)
    (emit-imm32 1 +cfg-item-exo+)
    (emit (a64-movz 2 0 0))
    (emit-imm32 3 +cfg-val-exo+)
    (emit #xD4000003)                        ; smc #0
    (emit-imm32 0 +smc-get-config+)
    (emit-imm32 1 +cfg-item-exo+)
    (emit #xD4000003)                        ; smc #0
    (emit (a64-strw 0 19 +mb-cfg-rc+))
    (emit (a64-strw 1 19 +mb-cfg-val+))
    ;; SmcGenerateRandomBytes x2 (backed by real Tegra SE RNG)
    (emit-imm32 0 +smc-gen-random+)
    (emit #xD4000003)
    (emit (a64-strx 1 19 +mb-rnd1-lo+))
    (emit (a64-strx 2 19 +mb-rnd1-hi+))
    (emit-imm32 0 +smc-gen-random+)
    (emit #xD4000003)
    (emit (a64-strx 1 19 +mb-rnd2-lo+))
    (emit (a64-strx 2 19 +mb-rnd2-hi+))
    ;; SmcCpuOn(target=1, entry=+core1-entry+, ctx=+core1-ctx-val+)
    (emit-imm32 0 +smc-cpu-on+)
    (emit (a64-movz 1 1 0))
    (emit-imm32 2 +core1-entry+)
    (emit-imm32 3 +core1-ctx-val+)
    (emit #xD4000003)
    (emit (a64-strw 0 19 +mb-cpuon-rc+))
    ;; Wait for Core 1 to publish C1OK in shared mailbox
    (label 'wait-c1)
    (emit (a64-ldrw 10 19 +mb-core1-cookie+))
    (emit-cbz 10 'wait-c1)
    (emit-st32 19 +mb-core0-done+ 1)
    (label 'c0-done)
    (emit #xD503205F)                        ; wfe
    (emit-b 'c0-done)
    (asm-finish)

    ;; ---- Core 1 NS EL1 entry in DRAM (+core1-entry+) ----
    (asm-begin +core1-entry+)
    (emit-imm32 19 +mbox+)
    (emit (a64-strw 0 19 +mb-core1-ctx+))    ; x0 = context from SmcCpuOn
    (emit #xD53800A1)                        ; mrs x1, mpidr_el1
    (emit (a64-ubfx2 1 1))
    (emit (a64-strw 1 19 +mb-core1-mpidr+))
    (emit-st32 19 +mb-core1-cookie+ +core1-cookie+)
    (emit #xD503209F)                        ; sev
    (label 'c1-done)
    (emit #xD503205F)                        ; wfe
    (emit-b 'c1-done)
    (asm-finish)

    ;; Power on Core 0 and run full boot chain
    (power-on-core0)
    (step-until (lambda () (= (r32 (+ +mbox+ +mb-core0-done+)) 1)) 2000 "core0-done")

    ;; Verify every stage
    (check "PK21 ciphertext differs from plaintext" (not (equal pk2-ct pk2-pt)) t)
    (check "SecMon unwrapped PK21 keyslot 8 and decrypted 64-byte PK21 via SE AES-128-CTR"
           (read-words +pk2-pt+ 16) pk2-pt)
    (check "SE slot 8 KEYREAD/KEYUPDATE locked while KEYUSE kept, slots 12/13 NS-locked"
           (list (dev-reg *se* #x280) (dev-reg *se* (+ #x284 (* 4 8))) (dev-reg *se* #x004))
           '(#xCFFF #x7C 1))
    (check "NS EL1 denied TZRAM read and locked SE keyslot 13 read"
           (list (r32 (+ +mbox+ +mb-tzram-read+))
                 (if (> sys.nx.soc::*soc-tzram-denied* 0) 1 0)
                 (r32 (+ +mbox+ +mb-key13-read+)))
           '(0 1 0))
    (check "NS EL1 SB_AA64_RESET_LOW write blocked by SB_CSR.NS_RST_VEC_WR_DIS"
           (list (logbitp 1 (dev-reg *sb* #x200))
                 (r32 (+ +mbox+ +mb-sb-after-ns+))
                 (soc-cpu-reset-vector))
           (list t (logior +tzram+ 1) +core1-el3-stub+))
    (check "SmcSetConfig / SmcGetConfig round-tripped Exosphere config item"
           (list (r32 (+ +mbox+ +mb-cfg-rc+)) (r32 (+ +mbox+ +mb-cfg-val+)))
           (list 0 +cfg-val-exo+))
    (let ((r1-lo (r64 (+ +mbox+ +mb-rnd1-lo+)))
          (r1-hi (r64 (+ +mbox+ +mb-rnd1-hi+)))
          (r2-lo (r64 (+ +mbox+ +mb-rnd2-lo+)))
          (r2-hi (r64 (+ +mbox+ +mb-rnd2-hi+))))
      (check "SmcGenerateRandomBytes returned two distinct non-zero 128-bit SE RNG values"
             (and (or (/= r1-lo 0) (/= r1-hi 0))
                  (or (/= r2-lo 0) (/= r2-hi 0))
                  (or (/= r1-lo r2-lo) (/= r1-hi r2-hi)))
             t))
    (check "SmcCpuOn booted Core 1 through TZRAM EL3 stub into NS EL1 DRAM entry"
           (list (r32 (+ +mbox+ +mb-cpuon-rc+))
                 (r32 (+ +mbox+ +mb-core1-cookie+))
                 (r32 (+ +mbox+ +mb-core1-mpidr+))
                 (r32 (+ +mbox+ +mb-core1-ctx+))
                 (a64-el (aref *ccplex* 0))
                 (a64-el (aref *ccplex* 1))
                 (a64-exc (aref *ccplex* 0))
                 (a64-exc (aref *ccplex* 1)))
           (list 0 +core1-cookie+ 1 +core1-ctx-val+ 1 1 0 0))
    (check "no unmapped SoC accesses" *soc-unmapped* 0)))

(test-pk11-pk21-secmon-boot)
(format t "nx_ccplex_pk11_pk21_secmon_boot: all passed~%")
