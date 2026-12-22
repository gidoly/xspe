;;;; bpmp_ccplex_sdmmc_mc_rtc_slice218.lisp - Slice 218: Dual-Processor BPMP (ARM7TDMI) +
;;;;   CCPLEX (AArch64) Hardware Integration over Tegra X1 SDMMC4 (eMMC BOOT0), RTC, MC
;;;;   (IRAM Carveout + Sticky Lock), and UART-A:
;;;;   - Stage 1 (BPMP ARM7TDMI live code in IRAM +iram-code+ = #x40010000):
;;;;     1) Configures SDMMC4 (#x700B0600) for a 1x512-byte SDMA read into DRAM (+sector-buf+
;;;;        = #x80100000) using a 16-bit halfword write (STRH) to TRNMOD (#x0C) so no spurious
;;;;        CMD0 fires, then triggers VENDOR_BOOT_CNTRL.BOOT_EN (#x104) to stream BOOT0 block 0.
;;;;        Stores header magic/version and post-clear VENDOR_BOOT_CNTRL in IRAM mailbox.
;;;;     2) Programs RTC_SECONDS (#x7000E008), reads RTC_MILLI_SECONDS (#x7000E010) to latch
;;;;        RTC_SHADOW_SECONDS (#x7000E00C), reads SHADOW_SECONDS, saves both in IRAM mailbox,
;;;;        and mirrors SHADOW_SECONDS to PMC_SCRATCH0.
;;;;     3) Programs MC_IRAM_BOM (#x7001965C) / MC_IRAM_TOM (#x70019660), sets sticky-1 lock
;;;;        MC_IRAM_REG_CTRL (#x70019664) = 1, attempts an overwrite to MC_IRAM_BOM (which must
;;;;        be ignored), reads back both, mirrors them to PMC_SCRATCH1/2 and IRAM mailbox,
;;;;        reads UART-A LSR (#x70006014), and writes mailbox magic #xB218C0DE.
;;;;     4) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH (#x6000C230/#x6000C234) to +tzram+ | 1,
;;;;        releases CCPLEX Core 0 via CAR RST_CPUG_CMPLX_CLR (#x60006454), and halts
;;;;        COP via FLOW_CTLR_HALT_COP_EVENTS (#x60007004).
;;;;   - Stage 2 (CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+ = #x7C010000):
;;;;     1) Reads the 512-byte eMMC BOOT0 sector loaded into DRAM by BPMP and computes a live
;;;;        IEEE 802.3 CRC-32 using AArch64 CRC32W over all 128 32-bit little-endian words.
;;;;     2) Compares the computed CRC-32 against the expected CRC-32, recording both in +shared+.
;;;;     3) Reads RTC_SHADOW_SECONDS, MC_IRAM_BOM, MC_IRAM_REG_CTRL, PMC_SCRATCH0..2, and
;;;;        mailbox magic from the CCPLEX side, verifying cross-processor consistency, then
;;;;        writes ack token #xC218ACCA to PMC_SCRATCH3 and completion marker #xD2180000
;;;;        to PMC_SCRATCH4.
;;;;   - Stage 3 (Verification):
;;;;     1) Verify BPMP and CCPLEX executed live code and BPMP halted.
;;;;     2) Verify SDMMC4 BOOT0 512-byte DMA transfer header, VENDOR_BOOT_CNTRL BOOT_EN
;;;;        self-clear, and live AArch64 CRC32W match.
;;;;     3) Verify RTC shadow seconds, MC IRAM carveout sticky lock, PMC_SCRATCH0..4 +
;;;;        IRAM mailbox handoff, and sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-sdmmc-mc-rtc-slice218
  (:use :cl :core :lib :dev.soc.tegra :dev.storage.sdcard :dev.storage.sdhci
        :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-sdmmc-mc-rtc-slice218)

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
(defconstant +uarta+         #x70006000)
(defconstant +rtc+           #x7000E000)
(defconstant +pmc+           #x7000E400)
(defconstant +mc+            #x70019000)
(defconstant +sdmmc4+        #x700B0600)
(defconstant +tzram+         #x7C010000)

;; DRAM layout
(defconstant +shared+        #x80020000)
(defconstant +sector-buf+    #x80100000)

(defconstant +mbox-magic+    #xB218C0DE)
(defconstant +ack-token+     #xC218ACCA)
(defconstant +done-mark+     #xD2180000)

(defconstant +bct-magic+     #x53424354) ; "SBCT"
(defconstant +bct-ver+       #x00000218)
(defconstant +rtc-seed-sec+  #x5A5A1234)
(defconstant +mc-iram-bom+   #x40010000)
(defconstant +mc-iram-tom+   #x40040000)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun make-sector-words ()
  "Deterministic 128-word (512-byte) synthetic eMMC BOOT0 BCT sector."
  (let ((words nil)
        (i 128))
    (declare (type u32 i))
    (loop while (> i 0) do
      (setq i (- i 1))
      (let ((w (cond ((= i 0) +bct-magic+)
                     ((= i 1) +bct-ver+)
                     ((= i 2) #xDEADBEEF)
                     ((= i 3) #xCAFEBABE)
                     (t (logand (+ (* i #x01030507) #xA5A50000) #xFFFFFFFF)))))
        (setq words (cons w words))))
    words))

(defun ref-crc32-words (words)
  "Reference IEEE 802.3 CRC-32 (LSB-first poly #xEDB88320, init/final XOR #xFFFFFFFF)."
  (let ((crc #xFFFFFFFF))
    (declare (type u32 crc))
    (dolist (w words)
      (declare (type u32 w))
      (dotimes (b 4)
        (let ((byte (ldb (byte 8 (* 8 b)) w)))
          (setq crc (logxor crc byte))
          (dotimes (k 8)
            (if (/= (logand crc 1) 0)
                (setq crc (logxor (ash crc -1) #xEDB88320))
                (setq crc (ash crc -1)))))))
    (logand (logxor crc #xFFFFFFFF) #xFFFFFFFF)))

(defun attach-synthetic-emmc (sector-words)
  "Attach synthetic eMMC on SDMMC4 with BOOT0 sector 0 seeded from SECTOR-WORDS."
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
    (let ((wi 0))
      (declare (type u32 wi))
      (dolist (w sector-words)
        (dotimes (bi 4)
          (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ (* wi 4) bi) (ldb (byte 8 (* 8 bi)) w)))
        (setq wi (+ wi 1))))
    ;; Mark overlay block 0 as written
    (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) 1)
    ;; Transition eMMC to TRAN and enable BOOT0 partition (EXT_CSD[179] = #x48)
    (sd-command card 1 #x40FF8080)
    (sd-command card 2 0)
    (sd-command card 3 (ash 1 16))
    (sd-command card 7 (ash 1 16))
    (sd-command card 6 (logior (ash 3 24) (ash 179 16) (ash #x48 8)))
    card))

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-strh0 (rd rn)
  (declare (type u32 rd rn))
  (logior #xE1C000B0 (ash rn 16) (ash rd 12)))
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
(defun a64-add-imm64 (rd rn imm12)
  (declare (type u32 rd rn imm12))
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-subs-imm32 (rd rn imm12)
  (declare (type u32 rd rn imm12))
  (logior #x71000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-crc32w (wd wn wm)
  (declare (type u32 wd wn wm))
  (logior #x1AC04800 (ash wm 16) (ash wn 5) wd))
(defun a64-mvn-w (wd wm)
  (declare (type u32 wd wm))
  (logior #x2A2003E0 (ash wm 16) wd))
(defun a64-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cset-eq (rd)
  (declare (type u32 rd))
  (logior #x1A9F17E0 rd))
(defun a64-bne (off)
  (declare (type fixnum off))
  (logior #x54000001 (ash (logand (ash off -2) #x7FFFF) 5)))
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

(defun emit-bpmp-storeh-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-strh0 2 1)))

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
                       (+ +sdmmc4+ #x28)                  ; 1: SDMMC4_HOST_CTRL
                       #x00000100                         ; 2: bus power, SDMA
                       (+ +sdmmc4+ #x2C)                  ; 3: SDMMC4_CLK_CTRL
                       #x00000005                         ; 4: internal clock + SD clock
                       (+ +sdmmc4+ #x00)                  ; 5: SDMMC4_SDMA_SYS_ADDR
                       +sector-buf+                       ; 6: DRAM target buffer
                       (+ +sdmmc4+ #x04)                  ; 7: SDMMC4_BLK_SIZE_CNT
                       (logior (ash 1 16) 512)            ; 8: 1 block x 512 bytes
                       (+ +sdmmc4+ #x0C)                  ; 9: SDMMC4_TRNMOD (use STRH)
                       #x00000011                         ; 10: TRNMOD read+DMA / VENDOR_BOOT_CNTRL BOOT_EN
                       (+ +sdmmc4+ #x104)                 ; 11: SDMMC4_VENDOR_BOOT_CNTRL
                       (+ +rtc+ #x08)                     ; 12: RTC_SECONDS
                       +rtc-seed-sec+                     ; 13: seeded epoch seconds
                       (+ +rtc+ #x10)                     ; 14: RTC_MILLI_SECONDS
                       (+ +rtc+ #x0C)                     ; 15: RTC_SHADOW_SECONDS
                       (+ +pmc+ #x050)                    ; 16: PMC_SCRATCH0
                       (+ +mc+ #x65C)                     ; 17: MC_IRAM_BOM
                       +mc-iram-bom+                      ; 18: #x40010000
                       (+ +mc+ #x660)                     ; 19: MC_IRAM_TOM
                       +mc-iram-tom+                      ; 20: #x40040000
                       (+ +mc+ #x664)                     ; 21: MC_IRAM_REG_CTRL
                       1                                  ; 22: sticky-1 lock / RAM_REPAIR
                       #xDEAD0000                         ; 23: blocked overwrite test value
                       (+ +pmc+ #x054)                    ; 24: PMC_SCRATCH1
                       (+ +pmc+ #x058)                    ; 25: PMC_SCRATCH2
                       (+ +uarta+ #x14)                   ; 26: UART_A_LSR
                       +mbox-magic+                       ; 27: mailbox magic
                       (+ +flow+ #x40)                    ; 28: FLOW_CTLR_RAM_REPAIR
                       (+ +pmc+ #x30)                     ; 29: PMC_PWRGATE_TOGGLE
                       #x100                              ; 30: CRAIL (0)
                       #x10F                              ; 31: C0NC (15)
                       #x10E                              ; 32: CE0 (14)
                       (+ +sb+ #x30)                      ; 33: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)                 ; 34: TZRAM | 1
                       (+ +sb+ #x34)                      ; 35: SB_AA64_RESET_HIGH
                       0                                  ; 36: 0
                       (+ +car+ #x454)                    ; 37: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29))   ; 38: release Core 0
                       (+ +flow+ #x04)                    ; 39: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                       ; 40: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                       ; MOV R0, #0x40000000
  (emit #xE3800801)                                       ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                       ; ORR R0, R0, #0x00000800
  (emit (arm-ldr 4 0 (* 4 0)))                            ; R4 = +iram-mbox+
  ;; 1) Configure SDMMC4 and trigger VENDOR_BOOT_CNTRL.BOOT_EN DMA read of BOOT0 sector 0
  (emit-bpmp-store-lit 1 2)                               ; HOST_CTRL = bus power, SDMA
  (emit-bpmp-store-lit 3 4)                               ; CLK_CTRL = internal + SD clock
  (emit-bpmp-store-lit 5 6)                               ; SDMA_SYS_ADDR = +sector-buf+
  (emit-bpmp-store-lit 7 8)                               ; BLK_SIZE_CNT = 1 x 512
  (emit-bpmp-storeh-lit 9 10)                             ; TRNMOD (16-bit halfword) = read + DMA
  (emit-bpmp-store-lit 11 10)                             ; VENDOR_BOOT_CNTRL = 0x10 | BOOT_EN(1)
  ;; Record BOOT0 header magic/version from DRAM and VENDOR_BOOT_CNTRL in mailbox
  (emit (arm-ldr 1 0 (* 4 6)))                            ; R1 = +sector-buf+
  (emit (arm-ldr 2 1 0))                                  ; R2 = sector[0] (magic)
  (emit (arm-str 2 4 #x00))                               ; mbox[0x00] = magic
  (emit (arm-ldr 2 1 4))                                  ; R2 = sector[1] (version)
  (emit (arm-str 2 4 #x04))                               ; mbox[0x04] = version
  (emit-bpmp-copy-reg 11 4 #x08)                          ; mbox[0x08] = VENDOR_BOOT_CNTRL (want #x10)
  ;; 2) Program RTC_SECONDS, latch SHADOW_SECONDS by reading MILLI_SECONDS, mirror to SCRATCH0
  (emit-bpmp-store-lit 12 13)                             ; RTC_SECONDS = +rtc-seed-sec+
  (emit-bpmp-copy-reg 14 4 #x10)                          ; mbox[0x10] = RTC_MILLI_SECONDS (latches shadow)
  (emit-bpmp-copy-reg 15 4 #x0C)                          ; mbox[0x0C] = RTC_SHADOW_SECONDS
  (emit (arm-ldr 1 0 (* 4 16)))                           ; R1 = PMC_SCRATCH0
  (emit (arm-ldr 2 4 #x0C))
  (emit (arm-str 2 1 0))                                  ; SCRATCH0 = RTC_SHADOW_SECONDS
  ;; 3) Program MC IRAM carveout, lock sticky-1 REG_CTRL, verify write ignored, mirror to SCRATCH1/2
  (emit-bpmp-store-lit 17 18)                             ; MC_IRAM_BOM = #x40010000
  (emit-bpmp-store-lit 19 20)                             ; MC_IRAM_TOM = #x40040000
  (emit-bpmp-store-lit 21 22)                             ; MC_IRAM_REG_CTRL = 1 (lock)
  (emit-bpmp-store-lit 17 23)                             ; attempt MC_IRAM_BOM = #xDEAD0000 (ignored)
  (emit-bpmp-copy-reg 17 4 #x14)                          ; mbox[0x14] = MC_IRAM_BOM
  (emit-bpmp-copy-reg 21 4 #x18)                          ; mbox[0x18] = MC_IRAM_REG_CTRL
  (emit (arm-ldr 1 0 (* 4 24)))                           ; R1 = PMC_SCRATCH1
  (emit (arm-ldr 2 4 #x14))
  (emit (arm-str 2 1 0))                                  ; SCRATCH1 = MC_IRAM_BOM
  (emit (arm-ldr 1 0 (* 4 25)))                           ; R1 = PMC_SCRATCH2
  (emit (arm-ldr 2 4 #x18))
  (emit (arm-str 2 1 0))                                  ; SCRATCH2 = MC_IRAM_REG_CTRL
  ;; Read UART-A LSR (side-effect-free) and write mailbox magic
  (emit-bpmp-copy-reg 26 4 #x20)                          ; mbox[0x20] = UART_A_LSR
  (emit (arm-ldr 2 0 (* 4 27)))
  (emit (arm-str 2 4 #x1C))                               ; mbox[0x1C] = magic
  ;; 4) Bring up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR
  (emit-bpmp-store-lit 28 22)                             ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 29 30)                             ; power on CRAIL
  (emit-bpmp-store-lit 29 31)                             ; power on C0NC
  (emit-bpmp-store-lit 29 32)                             ; power on CE0
  (emit-bpmp-store-lit 33 34)                             ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 35 36)                             ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 37 38)                             ; CAR RST_CPUG_CMPLX_CLR = release Core 0
  ;; Halt BPMP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 39 40)                             ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

;; Stage 2: CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+
(defun emit-core0-el3 (expected-crc)
  (declare (type u32 expected-crc))
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +iram-mbox+)
  (emit-imm32 22 +rtc+)
  (emit-imm32 23 +mc+)
  ;; Compute IEEE 802.3 CRC-32 over 128 words (512 bytes) at +sector-buf+ using CRC32W
  (emit-imm32 0 #xFFFFFFFF)                               ; w0 = crc init
  (emit-imm32 1 +sector-buf+)                             ; x1 = ptr
  (emit-imm32 2 128)                                      ; w2 = word count
  (let ((loop-pc *emit-pc*))
    (emit (a64-ldrw 3 1 0))                               ; w3 = [x1]
    (emit (a64-crc32w 0 0 3))                             ; w0 = crc32w(w0, w3)
    (emit (a64-add-imm64 1 1 4))                          ; x1 += 4
    (emit (a64-subs-imm32 2 2 1))                         ; w2 -= 1
    (emit (a64-bne (- loop-pc *emit-pc*))))               ; b.ne loop
  (emit (a64-mvn-w 0 0))                                  ; w0 = ~w0 (final XOR)
  (emit (a64-strw 0 20 #x00))                             ; shared[0] = computed CRC-32
  (emit-imm32 4 expected-crc)
  (emit (a64-cmp-reg 0 4))
  (emit (a64-cset-eq 5))
  (emit (a64-strw 5 20 #x04))                             ; shared[1] = CRC match (want 1)
  ;; Read RTC, MC, PMC_SCRATCH0..2, and mailbox magic from CCPLEX side
  (emit (a64-ldrw 2 22 #x00C)) (emit (a64-strw 2 20 #x08)) ; shared[2] = RTC_SHADOW_SECONDS
  (emit (a64-ldrw 2 23 #x65C)) (emit (a64-strw 2 20 #x0C)) ; shared[3] = MC_IRAM_BOM
  (emit (a64-ldrw 2 23 #x664)) (emit (a64-strw 2 20 #x10)) ; shared[4] = MC_IRAM_REG_CTRL
  (emit (a64-ldrw 2 19 #x050)) (emit (a64-strw 2 20 #x14)) ; shared[5] = PMC_SCRATCH0
  (emit (a64-ldrw 2 19 #x054)) (emit (a64-strw 2 20 #x18)) ; shared[6] = PMC_SCRATCH1
  (emit (a64-ldrw 2 19 #x058)) (emit (a64-strw 2 20 #x1C)) ; shared[7] = PMC_SCRATCH2
  (emit (a64-ldrw 2 21 #x01C)) (emit (a64-strw 2 20 #x20)) ; shared[8] = mbox[0x1C] (magic)
  ;; Write ack token and completion marker
  (emit-mmio-w32 19 #x05C +ack-token+)                    ; PMC_SCRATCH3 = ack token
  (emit-mmio-w32 19 #x060 +done-mark+)                    ; PMC_SCRATCH4 = completion marker
  ;; Spin cleanly until test completes
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (let* ((sector-words (make-sector-words))
         (want-crc (ref-crc32-words sector-words)))
    (attach-synthetic-emmc sector-words)
    ;; Clear DRAM target buffer so we prove DMA actually populated it
    (dotimes (i 128) (w32 (+ +sector-buf+ (* 4 i)) 0))
    ;; Emit live BPMP ARM7TDMI and CCPLEX AArch64 programs
    (emit-bpmp-program)
    (emit-core0-el3 want-crc)
    ;; Reset CPUs and run coupled lockstep execution
    (nx-cpu-direct-reset)
    (bpmp-run-frame 2400)
    (let ((c0 (aref *ccplex* 0)))
      (check "BPMP and CCPLEX executed live code and BPMP halted"
             (list (> *bpmp-insns* 0)
                   (> (isa.a64::a64-pc c0) +tzram+)
                   (flow-cop-halted-p))
             '(t t 1))
      (check "SDMMC4 BOOT0 DMA header and VENDOR_BOOT_CNTRL self-clear"
             (list (r32 (+ +iram-mbox+ #x00))
                   (r32 (+ +iram-mbox+ #x04))
                   (r32 (+ +iram-mbox+ #x08)))
             (list +bct-magic+ +bct-ver+ #x10))
      (check "CCPLEX live AArch64 CRC32W matches 512-byte eMMC BOOT0 sector"
             (list (r32 (+ +shared+ #x00))
                   (r32 (+ +shared+ #x04)))
             (list want-crc 1))
      (check "RTC shadow seconds consistent between BPMP and CCPLEX"
             (list (r32 (+ +iram-mbox+ #x0C))
                   (r32 (+ +shared+ #x08))
                   (r32 (+ +shared+ #x14)))
             (list +rtc-seed-sec+ +rtc-seed-sec+ +rtc-seed-sec+))
      (check "MC IRAM carveout sticky lock enforced and consistent"
             (list (r32 (+ +iram-mbox+ #x14))
                   (r32 (+ +iram-mbox+ #x18))
                   (r32 (+ +shared+ #x0C))
                   (r32 (+ +shared+ #x10))
                   (r32 (+ +shared+ #x18))
                   (r32 (+ +shared+ #x1C)))
             (list +mc-iram-bom+ 1 +mc-iram-bom+ 1 +mc-iram-bom+ 1))
      (check "IRAM mailbox magic and PMC_SCRATCH3/4 handoff verified"
             (list (r32 (+ +shared+ #x20))
                   (r32 (+ +pmc+ #x05C))
                   (r32 (+ +pmc+ #x060)))
             (list +mbox-magic+ +ack-token+ +done-mark+))
      (check "no unmapped SoC accesses"
             sys.nx.soc::*soc-unmapped*
             0)))
  (format t "nx_bpmp_ccplex_sdmmc_mc_rtc_slice218: all passed~%"))

(run-test)
