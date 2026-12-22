;;;; ccplex_pkg1_pkg2_boot.lisp - T210 synthetic full LLE boot chain:
;;;;   Bootrom/eMMC BOOT0 -> BPMP (ARM7TDMI) reads Pkg1 via SDMMC4 SDMA + decrypts via SE AES-128
;;;;   -> stages SecMon/TZDRAM -> powers on CCPLEX A57 core 0 via PMC/FLOW/SB/CAR
;;;;   -> CCPLEX EL3 SecMon sets VBAR_EL3, decrypts synthetic Pkg2 via SE AES-128 into DRAM, ERETs to EL1
;;;;   -> Horizon EL1 kernel enables 4 KiB Stage-1 MMU (with aliased VA 0xC0000000 -> PA 0x80000000),
;;;;      reads decrypted Pkg2 via aliased VA, writes kernel cookie, executes SMC #0 -> EL3 -> ERET to EL1.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-pkg1-pkg2-boot
  (:use :cl :core :lib :dev :dev.soc.tegra :dev.storage.sdcard :dev.storage.sdhci
        :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-pkg1-pkg2-boot)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+         #xFFFFFFFF)
(defconstant +iram-code+   #x40010000)
(defconstant +iram-lit+    #x40010800)
(defconstant +iram-out+    #x40010900)
(defconstant +car+         #x60006000)
(defconstant +flow+        #x60007000)
(defconstant +sb+          #x6000C200)
(defconstant +pmc+         #x7000E400)
(defconstant +se+          #x70012000)
(defconstant +mc+          #x70019000)
(defconstant +sdmmc4+      #x700B0600)
(defconstant +tzram+       #x7C010000)
(defconstant +el1-entry+   #x7C010200)
(defconstant +tzram-smon+  #x7C010400)
(defconstant +vbar-el3+    #x7C011000)
(defconstant +smc-vec+     #x7C011400)
(defconstant +pt-base+     #x80000000)
(defconstant +tzdram-base+ #x80100000)
(defconstant +pkg2-pt+     #x80200200)
(defconstant +pkg2-out+    #x80200300)
(defconstant +pkg2-pt-va+  #xC0200200)
(defconstant +pkg2-out-va+ #xC0200300)
(defconstant +pkg1-ll-in+  #x80300000)
(defconstant +pkg1-ll-out+ #x80300020)
(defconstant +pkg1-ct+     #x80300100)
(defconstant +pkg1-pt+     #x80300140)
(defconstant +pkg2-ll-in+  #x80300180)
(defconstant +pkg2-ll-out+ #x803001A0)
(defconstant +pkg2-ct+     #x80300200)
(defconstant +scratch-pt+  #x80400000)
(defconstant +scratch-ct+  #x80400100)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defun read-words (pa count)
  (loop for i below count collect (dev-dma-read32 (+ pa (* 4 i)))))
(defun write-words (pa words)
  (loop for w in words for i from 0 do (dev-dma-write32 (+ pa (* 4 i)) w)))

(defun se-ll (ll-pa buf-pa size)
  (dev-dma-write32 ll-pa 0)
  (dev-dma-write32 (+ ll-pa 4) buf-pa)
  (dev-dma-write32 (+ ll-pa 8) size))

;; ---- ARMv4T (BPMP) minimal emitter ----
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) off))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) off))
(defun arm-strh0 (rd rn)    (logior #xE1C000B0 (ash rn 16) (ash rd 12)))

(defvar *bp-pc* 0)
(defvar *bp-n* 0)

(defun bp-begin ()
  (setq *bp-pc* +iram-code+ *bp-n* 0)
  (w32 *bp-pc* #xE3A00101) (setq *bp-pc* (+ *bp-pc* 4) *bp-n* (+ *bp-n* 1)) ; MOV R0, #0x40000000
  (w32 *bp-pc* #xE3800801) (setq *bp-pc* (+ *bp-pc* 4) *bp-n* (+ *bp-n* 1)) ; ORR R0, R0, #0x00010000
  (w32 *bp-pc* #xE3800C08) (setq *bp-pc* (+ *bp-pc* 4) *bp-n* (+ *bp-n* 1))) ; ORR R0, R0, #0x00000800

(defun bp-emit (insn)
  (w32 *bp-pc* insn)
  (setq *bp-pc* (+ *bp-pc* 4) *bp-n* (+ *bp-n* 1)))

(defun bp-store-lit (addr-idx val-idx)
  (bp-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (bp-emit (arm-ldr 2 0 (* 4 val-idx)))
  (bp-emit (arm-str 2 1 0)))

(defun bp-storeh-lit (addr-idx val-idx)
  (bp-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (bp-emit (arm-ldr 2 0 (* 4 val-idx)))
  (bp-emit (arm-strh0 2 1)))

(defun bp-read-to-out (addr-idx out-idx)
  (bp-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (bp-emit (arm-ldr 2 1 0))
  (bp-emit (arm-str 2 0 (+ #x100 (* 4 out-idx)))))

(defun bp-run ()
  (bp-emit #xEAFFFFFE) ; B .
  (nx-cpu-direct-reset)
  (bpmp-run-frame *bp-n*))

(defun put-lits (vals)
  (loop for v in vals for i from 0 do (w32 (+ +iram-lit+ (* 4 i)) v)))

;; ---- AArch64 (CCPLEX A57) minimal emitter ----
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defvar *a64-pc* 0)
(defvar *a64-n* 0)

(defun a64-begin (base)
  (setq *a64-pc* base *a64-n* 0))

(defun a64-emit (insn)
  (w32 *a64-pc* insn)
  (setq *a64-pc* (+ *a64-pc* 4) *a64-n* (+ *a64-n* 1)))

(defun a64-imm32 (rd val)
  (a64-emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (a64-emit (a64-movk rd hi 1)))))

(defun a64-w32 (off val)
  (a64-imm32 1 val)
  (a64-emit (a64-strw 1 0 off)))

(defun a64-se-key-w (slot word val)
  (a64-w32 #x31C (logior (ash slot 4) word))
  (a64-w32 #x320 val))

;; ---- Synthetic eMMC / SE helpers ----
(defun attach-synthetic-emmc (boot0-words)
  (let* ((card (sdhci-card sys.nx.soc::*sdmmc4*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 3 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.blk::blk-overlay med) sys.nx.soc::+sd-overlay-base+
          (sd-mmc card) 1
          (sd-window card) 0
          (sd-blocks card) 8192)
    (dev.storage.sdcard::sd-mmc-power-up card)
    (dotimes (i 512) (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ i) 0))
    (loop for w in boot0-words for wi from 0 do
      (dotimes (bi 4)
        (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ (* wi 4) bi) (ldb (byte 8 (* 8 bi)) w))))
    (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) 1)
    ;; Switch EXT_CSD[179] to BOOT_ACK=1, BOOT0
    (sd-command card 1 #x40FF8080)
    (sd-command card 2 0)
    (sd-command card 3 (ash 1 16))
    (sd-command card 7 (ash 1 16))
    (sd-command card 6 (logior (ash 3 24) (ash 179 16) (ash #x48 8)))
    card))

(defun host-se-aes128-ecb-enc (slot key pt-words out-pa)
  (write-words +scratch-pt+ pt-words)
  (se-ll +pkg1-ll-in+ +scratch-pt+ 16)
  (se-ll +pkg1-ll-out+ out-pa 16)
  (loop for w in key for i from 0 do
    (w32 (+ +se+ #x31C) (logior (ash slot 4) i))
    (w32 (+ +se+ #x320) w))
  (w32 (+ +se+ #x014) (ash 1 12)) ; ALG_AES 128-bit encrypt, dst=memory
  (w32 (+ +se+ #x304) (logior (ash 1 8) (ash slot 24)))
  (w32 (+ +se+ #x318) 0)          ; 1 block
  (w32 (+ +se+ #x018) +pkg1-ll-in+)
  (w32 (+ +se+ #x024) +pkg1-ll-out+)
  (w32 (+ +se+ #x008) 1)
  (read-words out-pa 4))

(defun test-pkg1-pkg2-boot-chain ()
  (soc-reset)
  (ccplex-reset)
  (let* ((pkg1-key '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
         (pkg2-key '(#x13121110 #x17161514 #x1B1A1918 #x1F1E1D1C))
         (pkg1-pt  (list #x504B3131 +tzram+ +tzdram-base+ #x00000001)) ; "PK11"
         (pkg2-pt  '(#x504B3231 #x80200000 #x00000001 #xCAFEBABE))     ; "PK21"
         (pkg1-ct  (host-se-aes128-ecb-enc 0 pkg1-key pkg1-pt +scratch-ct+))
         (pkg2-ct  (host-se-aes128-ecb-enc 1 pkg2-key pkg2-pt +pkg2-ct+)))
    (check "synthetic Pkg1/Pkg2 ciphertexts differ from plaintexts"
           (list (not (equal pkg1-ct pkg1-pt)) (not (equal pkg2-ct pkg2-pt)))
           '(t t))
    ;; Clear host scratch and reset SE/devices cleanly while keeping Pkg2 ciphertext staged in DRAM
    (soc-reset)
    (write-words +pkg2-ct+ pkg2-ct)
    (write-words +pkg1-pt+ '(0 0 0 0))
    (write-words +pkg2-pt+ '(0 0 0 0))
    (write-words +pkg2-out+ '(0 0))
    (se-ll +pkg1-ll-in+ +pkg1-ct+ 16)
    (se-ll +pkg1-ll-out+ +pkg1-pt+ 16)
    (se-ll +pkg2-ll-in+ +pkg2-ct+ 16)
    (se-ll +pkg2-ll-out+ +pkg2-pt+ 16)
    ;; L1 1 GiB block translation table at 0x80000000 (T0SZ=25, 4 KiB granule):
    ;;   entry 1 (0x40000000..0x7FFFFFFF) -> PA 0x40000000 (TZRAM exec)
    ;;   entry 2 (0x80000000..0xBFFFFFFF) -> PA 0x80000000 (DRAM identity)
    ;;   entry 3 (0xC0000000..0xFFFFFFFF) -> PA 0x80000000 (DRAM alias)
    (w64 (+ +pt-base+ (* 1 8)) #x40000405)
    (w64 (+ +pt-base+ (* 2 8)) #x80000405)
    (w64 (+ +pt-base+ (* 3 8)) #x80000405)
    ;; Attach synthetic eMMC BOOT0 containing encrypted Pkg1
    (attach-synthetic-emmc pkg1-ct)
    ;; ---- Stage CCPLEX A57 EL3 SecMon (0x7C010000) ----
    (a64-begin +tzram+)
    ;; Set VBAR_EL3 = 0x7C011000
    (a64-imm32 0 +vbar-el3+)
    (a64-emit #xD51EC000)               ; msr vbar_el3, x0
    ;; Verify TZDRAM write/read from EL3 (Secure)
    (a64-imm32 0 +tzdram-base+)
    (a64-w32 0 #x5345434D)             ; "SECM"
    (a64-emit (a64-ldrw 12 0 0))        ; x12 = TZDRAM sentinel
    ;; Decrypt synthetic Pkg2 via SE AES-128 ECB (keyslot 1) into DRAM 0x80200200
    (a64-imm32 0 +se+)
    (loop for w in pkg2-key for i from 0 do (a64-se-key-w 1 i w))
    (a64-w32 #x014 (ash 1 8))           ; ALG_AES 128-bit decrypt, dst=memory
    (a64-w32 #x304 (ash 1 24))          ; slot=1, enc=0, ECB
    (a64-w32 #x318 0)                   ; 1 block
    (a64-w32 #x018 +pkg2-ll-in+)
    (a64-w32 #x024 +pkg2-ll-out+)
    (a64-w32 #x008 1)                   ; START
    ;; Drop EL3 -> EL1h (SCR_EL3.RW=1, NS=0, SMD=0 so SMC is enabled)
    (a64-emit #xD2808000)               ; movz x0, #0x400
    (a64-emit #xD51E1100)               ; msr scr_el3, x0
    (a64-emit #xD28078A0)               ; movz x0, #0x3C5
    (a64-emit #xD51E4000)               ; msr spsr_el3, x0
    (a64-imm32 0 +el1-entry+)
    (a64-emit #xD51E4020)               ; msr elr_el3, x0
    (a64-emit #xD5033FDF)               ; isb
    (a64-emit #xD69F03E0)               ; eret
    (let ((n-el3 *a64-n*))
      ;; ---- Stage CCPLEX A57 EL3 SMC handler (VBAR_EL3 + 0x400 = 0x7C011400) ----
      (a64-begin +smc-vec+)
      (a64-emit #xD53E520E)             ; mrs x14, esr_el3
      (a64-emit #xD288660F)             ; movz x15, #0x4330
      (a64-emit #xF2AA69AF)             ; movk x15, #0x534D, lsl #16 ("SMC0")
      (a64-emit #x8B0101E0)             ; add x0, x15, x1
      (a64-emit #xD69F03E0)             ; eret
      (let ((n-smc *a64-n*))
        ;; ---- Stage CCPLEX A57 EL1 Horizon Kernel (0x7C010200) ----
        (a64-begin +el1-entry+)
        (a64-emit #xD29FE001)           ; movz x1, #0xFF00 (MAIR_EL1)
        (a64-emit #xD518A201)           ; msr mair_el1, x1
        (a64-emit #xD2800322)           ; movz x2, #0x0019 (TCR_EL1)
        (a64-emit #xD5182042)           ; msr tcr_el1, x2
        (a64-emit #xD2B00003)           ; movz x3, #0x8000, lsl #16 (TTBR0_EL1)
        (a64-emit #xD5182003)           ; msr ttbr0_el1, x3
        (a64-emit #xD5381004)           ; mrs x4, sctlr_el1
        (a64-emit #xD2800025)           ; movz x5, #1
        (a64-emit #xAA050084)           ; orr x4, x4, x5 (M=1)
        (a64-emit #xD5181004)           ; msr sctlr_el1, x4
        (a64-emit #xD5033FDF)           ; isb
        ;; Read decrypted Pkg2 magic via aliased VA 0xC0200200
        (a64-imm32 8 +pkg2-pt-va+)
        (a64-emit (a64-ldrw 11 8 0))    ; w11 = Pkg2 magic ("PK21")
        ;; Write kernel alive cookie to aliased VA 0xC0200300
        (a64-imm32 9 +pkg2-out-va+)
        (a64-imm32 10 #x4B45524E)       ; "KERN"
        (a64-emit (a64-strw 10 9 0))
        ;; SMC roundtrip to EL3 SecMon (x1 = 0x12 -> returns x0 = 0x534D4342)
        (a64-emit #xD2800241)           ; movz x1, #0x12
        (a64-emit #xD4000003)           ; smc #0
        (let ((n-el1-pre *a64-n*))
          (a64-emit (a64-strw 0 9 4))   ; store SMC result at 0xC0200304 (PA 0x80200304)
          (a64-emit #x14000000)         ; b .
          ;; ---- Stage 1: BPMP (ARM7TDMI) reads Pkg1 from BOOT0, decrypts via SE, wakes CCPLEX ----
          (put-lits (list (+ +sdmmc4+ #x28) #x00000100      ; 0,1: HOST_CONTROL
                          (+ +sdmmc4+ #x2C) #x00000005      ; 2,3: CLOCK_CONTROL
                          (+ +sdmmc4+ #x00) +pkg1-ct+       ; 4,5: SDMA_SYS_ADDR
                          (+ +sdmmc4+ #x04) (logior (ash 1 16) 512) ; 6,7: BLOCK_COUNT/SIZE
                          (+ +sdmmc4+ #x0C) #x0011          ; 8,9: TRNMOD (read + DMA)
                          (+ +sdmmc4+ #x104) #x00000011     ; 10,11: VENDOR_BOOT_CNTRL BOOT_EN
                          (+ +se+ #x31C)    0               ; 12,13: KEYTABLE_ADDR, slot0[0]
                          (+ +se+ #x320)    (first pkg1-key); 14,15: KEYTABLE_DATA
                          1 (second pkg1-key)               ; 16,17: slot0[1]
                          2 (third pkg1-key)                ; 18,19: slot0[2]
                          3 (fourth pkg1-key)               ; 20,21: slot0[3]
                          (+ +se+ #x014)    (ash 1 8)       ; 22,23: CONFIG AES-128 decrypt
                          (+ +se+ #x304)    0               ; 24,25: CRYPTO_CONFIG slot0 ECB dec
                          (+ +se+ #x318)    0               ; 26,27: CRYPTO_LAST_BLOCK = 0
                          (+ +se+ #x018)    +pkg1-ll-in+    ; 28,29: IN_LL_ADDR
                          (+ +se+ #x024)    +pkg1-ll-out+   ; 30,31: OUT_LL_ADDR
                          (+ +se+ #x008)    1               ; 32,33: OPERATION START
                          +tzram-smon+      #x534D4F4E      ; 34,35: SecMon staged flag ("SMON")
                          (+ +mc+ #x070)    +tzdram-base+   ; 36,37: MC_SECURITY_CFG0
                          (+ +mc+ #x074)    1               ; 38,39: MC_SECURITY_CFG1
                          (+ +pmc+ #x030)   #x100           ; 40,41: CRAIL (0)
                          #x10F             #x10E           ; 42,43: C0NC (15), CE0 (14)
                          (+ +flow+ #x040)  1               ; 44,45: FLOW_CTLR_RAM_REPAIR
                          (+ +sb+ #x030)    (logior +tzram+ 1) ; 46,47: SB_AA64_RESET_LOW
                          (+ +sb+ #x034)    0               ; 48,49: SB_AA64_RESET_HIGH
                          (+ +car+ #x454)   (logior 1 (ash 1 16) (ash 1 29)))) ; 50,51: CAR release CPU0
          (bp-begin)
          ;; Read Pkg1 from SDMMC4 BOOT0 into DRAM staging buffer
          (bp-store-lit 0 1)
          (bp-store-lit 2 3)
          (bp-store-lit 4 5)
          (bp-store-lit 6 7)
          (bp-storeh-lit 8 9)
          (bp-store-lit 10 11)
          ;; Load keyslot 0 and decrypt Pkg1 via SE AES-128 ECB
          (bp-store-lit 12 13) (bp-store-lit 14 15)
          (bp-store-lit 12 16) (bp-store-lit 14 17)
          (bp-store-lit 12 18) (bp-store-lit 14 19)
          (bp-store-lit 12 20) (bp-store-lit 14 21)
          (bp-store-lit 22 23)
          (bp-store-lit 24 25)
          (bp-store-lit 26 27)
          (bp-store-lit 28 29)
          (bp-store-lit 30 31)
          (bp-store-lit 32 33)
          ;; Stage SecMon marker, configure TZDRAM, power on CCPLEX core 0
          (bp-store-lit 34 35)
          (bp-store-lit 36 37)
          (bp-store-lit 38 39)
          (bp-store-lit 40 41)
          (bp-store-lit 40 42)
          (bp-store-lit 40 43)
          (bp-store-lit 44 45)
          (bp-store-lit 46 47)
          (bp-store-lit 48 49)
          (bp-store-lit 50 51)
          (bp-run)
          (check "BPMP read and SE-decrypted synthetic Pkg1 from SDMMC4 BOOT0"
                 (read-words +pkg1-pt+ 4) pkg1-pt)
          (check "BPMP staged SecMon marker in TZRAM and released CCPLEX core 0"
                 (list (r32 +tzram-smon+) (soc-cpu-running 0) (soc-cpu-reset-vector))
                 (list #x534D4F4E 1 +tzram+))
          ;; ---- Stage 2: CCPLEX A57 EL3 SecMon -> decrypt Pkg2 -> ERET EL1 -> MMU -> SMC -> EL3 -> EL1 ----
          (let ((c (aref *ccplex* 0)))
            ;; BPMP's bpmp-run-frame steps CCPLEX in lockstep once CPU0 is released, so stop at EL1 entry.
            (dotimes (i n-el3) (when (= (isa.a64:a64-el c) 3) (ccplex-step)))
            (unless (equal (read-words +pkg2-pt+ 4) pkg2-pt)
              (error "FAIL Pkg2 SE decrypt: cfg=~X cc=~X last=~X in=~X out=~X int=~X err=~X pkg2-pt=~S"
                     (r32 (+ +se+ #x014)) (r32 (+ +se+ #x304)) (r32 (+ +se+ #x318))
                     (r32 (+ +se+ #x018)) (r32 (+ +se+ #x024)) (r32 (+ +se+ #x010))
                     (r32 (+ +se+ #x804)) (read-words +pkg2-pt+ 4)))
            (check "CCPLEX EL3 SecMon verified TZDRAM, decrypted Pkg2, and dropped to EL1"
                   (list (isa.a64:a64-el c) (isa.a64:a64-pc c) (aref (isa.a64:a64-x c) 12) (read-words +pkg2-pt+ 4) (isa.a64:a64-exc c))
                   (list 1 +el1-entry+ #x5345434D pkg2-pt 0))
            ;; Verify TZDRAM blocks NS access while preserving Secure word
            (setf *soc-ns* 1)
            (let ((ns-val (r32 +tzdram-base+)))
              (setf *soc-ns* 0)
              (check "CCPLEX TZDRAM denies NS read while preserving SecMon sentinel"
                     (list ns-val (r32 +tzdram-base+)) '(0 #x5345434D)))
            ;; Step EL1 kernel up through SMC #0 into EL3 vector
            (dotimes (i n-el1-pre) (when (= (isa.a64:a64-el c) 1) (ccplex-step)))
            (check "Horizon EL1 kernel enabled MMU, read Pkg2 via alias VA, and trapped SMC to EL3"
                   (list (isa.a64:a64-el c) (isa.a64:a64-pc c) (aref (isa.a64:a64-x c) 11) (r32 +pkg2-out+))
                   (list 3 +smc-vec+ #x504B3231 #x4B45524E))
            ;; Step EL3 SMC handler (returns to EL1 via ERET) and EL1 post-SMC store
            (dotimes (i (+ n-smc 2)) (ccplex-step))
            (check "EL3 SMC handler returned to EL1 and recorded SMC result via aliased VA"
                   (list (isa.a64:a64-el c) (ldb (byte 6 26) (aref (isa.a64:a64-x c) 14))
                         (aref (isa.a64:a64-x c) 0) (r32 (+ +pkg2-out+ 4)) (isa.a64:a64-exc c))
                   '(1 #x17 #x534D4342 #x534D4342 0))))))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)))

(test-pkg1-pkg2-boot-chain)
(format t "nx_ccplex_pkg1_pkg2_boot: all passed~%")
