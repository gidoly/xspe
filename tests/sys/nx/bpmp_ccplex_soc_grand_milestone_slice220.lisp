;;;; bpmp_ccplex_soc_grand_milestone_slice220.lisp - Grand Milestone Slice 220:
;;;;   Unified Dual-Processor Tegra X1 SoC Hardware Grand Milestone.
;;;;   A single live BPMP (ARM7TDMI) -> CCPLEX (AArch64 EL3) cold-boot run combining
;;;;   all 4 Tegra X1 hardware pillars from Slices 216-219:
;;;;   - Stage 1 (BPMP ARM7TDMI live code in IRAM +iram-code+ = #x40010000):
;;;;     * Pillar A (Crypto + FUSE + PMIC):
;;;;       Reads TMRUS_CNTR_1US t0, reads FUSE_FUSECTRL/SKU_INFO/RESERVED_ODM4,
;;;;       runs SE AES-128-ECB (keyslot 5 sticky lock #x7C, FIPS-197 Appendix B),
;;;;       runs SE SHA-256("abc", FIPS-180-4), and reads I2C5 MAX77620 PMIC
;;;;       CID4 (#x5C -> #x35) / LDO0_CFG2 (#x24 -> #x08 POK).
;;;;     * Pillar B (Storage + MC + RTC):
;;;;       Streams seeded 512-byte eMMC BOOT0 sector 0 via SDMMC4 SDMA (STRH on
;;;;       TRNMOD, VENDOR_BOOT_CNTRL.BOOT_EN self-clear), programs RTC_SECONDS and
;;;;       latches RTC_SHADOW_SECONDS, configures & sticky-locks MC_IRAM_BOM/TOM/
;;;;       REG_CTRL (verifying overwrite is ignored), and reads UART-A LSR.
;;;;     * Pillar C (Host1x + Display + GPIO):
;;;;       Configures GPIO Port A plain + masked OUT (#x0602 -> #x03), SPI1
;;;;       DMA_BLK_SIZE, arms HOST1X syncpoint 5 threshold (3) + CPU incr (0->1),
;;;;       configures DISP1/DC_A Window A (1280x720 B8G8R8A8 at #x80200000) and
;;;;       fires DC_CMD_GENERAL_INCR_SYNCPT (1->2).
;;;;     * Handoff:
;;;;       Reads TMRUS_CNTR_1US t1, writes boot magic #xB2200001 / mailbox ptr / t0
;;;;       into PMC_SCRATCH0..2 and mailbox magic #xB220C0DE into IRAM mailbox,
;;;;       powers on CCPLEX Core 0 via FLOW_CTLR/PMC/SB/CAR, and halts COP.
;;;;   - Stage 2 (CCPLEX Core 0 live AArch64 EL3 code at +tzram+ = #x7C010000):
;;;;     * Independently verifies SE AES-128 via AESE/AESMC/EOR, SE SHA-256 via
;;;;       SHA256H/SHA256H2/SHA256SU0/SHA256SU1, and 512-byte BOOT0 via CRC32W.
;;;;     * Crosses HOST1X syncpoint 5 threshold (2->3) observing CPU0_INT_STATUS_0
;;;;       and HOST1X_SYNC_INTSTATUS.
;;;;     * Reads back active DISP1/DC_A Window A registers, GPIO Port A, FUSE,
;;;;       RTC_SHADOW_SECONDS, MC_IRAM_BOM/REG_CTRL, PMC_SCRATCH0..2, and mailbox magic.
;;;;     * Reads TMRUS_CNTR_1US t2, writes ack #xC220ACCA (PMC_SCRATCH3), completion
;;;;       marker #xD2200000 (PMC_SCRATCH4), t2 (PMC_SCRATCH5), and arms TMR3
;;;;       one-shot through LIC1 IRQ 41 -> GICD_ISPENDR2.
;;;;   - Stage 3 (Verification):
;;;;     * Verifies all 4 pillars, TMRUS monotonic advance (t0 <= t1 <= t2, t2 > t0),
;;;;       TMR3 -> LIC1 -> GICD_ISPENDR2 IRQ, and sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-ccplex-soc-grand-milestone-slice220
  (:use :cl :core :lib :dev.soc.tegra :dev.storage.sdcard :dev.storage.sdhci :dev.video.fb
        :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-ccplex-soc-grand-milestone-slice220)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +iram-mbox+     #x4001F000)
(defconstant +host1x+        #x50000000)
(defconstant +gicd-ispendr2+ #x50041208)
(defconstant +dc-a+          #x54200000)
(defconstant +lic1+          #x60004100)
(defconstant +tmr+           #x60005000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +gpio+          #x6000D000)
(defconstant +uarta+         #x70006000)
(defconstant +i2c5+          #x7000D000)
(defconstant +spi1+          #x7000D400)
(defconstant +rtc+           #x7000E000)
(defconstant +pmc+           #x7000E400)
(defconstant +fuse+          #x7000F800)
(defconstant +se+            #x70012000)
(defconstant +mc+            #x70019000)
(defconstant +sdmmc4+        #x700B0600)
(defconstant +tzram+         #x7C010000)

;; Disjoint DRAM layout
(defconstant +shared+        #x80020000)
(defconstant +sector-buf+    #x80100000) ; 512 bytes (128 words)
(defconstant +aes-in-ll+     #x80100200)
(defconstant +aes-out-ll+    #x80100240)
(defconstant +aes-pt-buf+    #x80100280)
(defconstant +aes-ct-buf+    #x801002C0)
(defconstant +aes-rk-buf+    #x80100300) ; 176 bytes (44 words)
(defconstant +a64-ct-buf+    #x801003C0)
(defconstant +sha-in-ll+     #x80100400)
(defconstant +sha-msg-buf+   #x80100440)
(defconstant +sha-data+      #x80100500)
(defconstant +off-sha-h0+    #x000)
(defconstant +off-sha-w0+    #x020)
(defconstant +off-sha-k+     #x060)
(defconstant +a64-sha-buf+   #x80100700)
(defconstant +fb-addr+       #x80200000)

;; Handoff & milestone constants
(defconstant +keyslot+       5)
(defconstant +se-kta5+       #x298) ; SE_CRYPTO_KEYTABLE_ACCESS[5] = #x284 + 5*4
(defconstant +boot-magic+    #xB2200001)
(defconstant +mbox-magic+    #xB220C0DE)
(defconstant +ack-token+     #xC220ACCA)
(defconstant +done-mark+     #xD2200000)

;; Pillar A: MAX77620 PMIC on I2C5 (7-bit addr #x3C)
(defconstant +pmic-addr-w+   #x78)
(defconstant +pmic-addr-r+   #x79)
(defconstant +pmic-cid4+     #x5C) ; expected #x35
(defconstant +pmic-ldo0-c2+  #x24) ; expected #x08 (POK)

;; Pillar B: eMMC BOOT0, RTC, MC
(defconstant +bct-magic+     #x53424354) ; "SBCT"
(defconstant +bct-ver+       #x00000220)
(defconstant +rtc-seed-sec+  #x5A5A1234)
(defconstant +mc-iram-bom+   #x40010000)
(defconstant +mc-iram-tom+   #x40040000)

;; Pillar C: HOST1X, DISP1/DC_A, GPIO, SPI1
(defconstant +syncpt-id+     5)
(defconstant +syncpt-mask+   (ash 1 +syncpt-id+))     ; #x20
(defconstant +syncpt-thresh+ 3)
(defconstant +syncpt-base0+  #x0100)
(defconstant +win-enable+    #x40000000)
(defconstant +win-depth+     #x0000000C)              ; B8G8R8A8
(defconstant +fb-width+      1280)
(defconstant +fb-height+     720)
(defconstant +win-size+      (logior (ash +fb-height+ 16) +fb-width+)) ; #x02D00500
(defconstant +fb-stride+     5120)                    ; 1280 * 4 = #x1400
(defconstant +gpio-cnf-val+  #x0F)
(defconstant +gpio-oe-val+   #x05)
(defconstant +gpio-out-msk+  #x0602)                  ; mask bits 1,2; val bit 1 -> #x03
(defconstant +gpio-out-want+ #x03)
(defconstant +spi-blk-size+  #x0003)

;; FIPS-197 Appendix B AES-128 test vector (LE u32 words)
(defun fips-key () '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defun fips-pt  () '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
(defun fips-ct  () '(#x1D842539 #xFB09DC02 #x978511DC #x320B6A19))

(defun s220-aes-sub-word (w)
  (declare (type u32 w))
  (logior (aref *aes-sbox* (logand w #xFF))
          (ash (aref *aes-sbox* (logand (ash w -8) #xFF)) 8)
          (ash (aref *aes-sbox* (logand (ash w -16) #xFF)) 16)
          (ash (aref *aes-sbox* (logand (ash w -24) #xFF)) 24)))

(defun s220-aes-rot-word (w)
  (declare (type u32 w))
  (logior (logand (ash w -8) #xFFFFFF)
          (ash (logand w #xFF) 24)))

(defun expand-aes128-keys (key-words)
  "Expand 4 LE u32 key words into 44 LE u32 words (11 AES-128 round keys)."
  (let ((w (make-array 44 :initial-element 0))
        (rcon #(#x01 #x02 #x04 #x08 #x10 #x20 #x40 #x80 #x1B #x36)))
    (let ((i 0))
      (dolist (kw key-words)
        (setf (aref w i) kw)
        (setq i (+ i 1))))
    (loop for i from 4 below 44 do
      (let ((tmp (aref w (- i 1))))
        (when (= (logand i 3) 0)
          (setq tmp (logxor (s220-aes-sub-word (s220-aes-rot-word tmp))
                            (aref rcon (- (ash i -2) 1)))))
        (setf (aref w i) (logxor (aref w (- i 4)) tmp))))
    (loop for i below 44 collect (aref w i))))

;; FIPS-180-4 SHA-256("abc") vectors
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

;; Low-level SoC helpers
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

;; Synthetic eMMC BOOT0 sector 0 + CRC-32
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
    (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) 1)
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
(defun a64-ldr-q (rt rn off)
  (declare (type u32 rt rn off))
  (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)
  (declare (type u32 rt rn off))
  (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-aese (rd rn)
  (declare (type u32 rd rn))
  (logior #x4E284800 (ash rn 5) rd))
(defun a64-aesmc (rd rn)
  (declare (type u32 rd rn))
  (logior #x4E286800 (ash rn 5) rd))
(defun a64-eor-v16b (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x6E201C00 (ash rm 16) (ash rn 5) rd))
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

;; Stage 1: BPMP ARM7TDMI live code in IRAM (+iram-code+ = #x40010000)
(defun emit-bpmp-program ()
  (let ((key (fips-key)))
    (put-bpmp-lits
     (list
      ;; 0..5: Common / TMR / PMC
      (+ +tmr+ #x010)                         ; 0: TMRUS_CNTR_1US
      (+ +pmc+ #x050)                         ; 1: PMC_SCRATCH0
      +boot-magic+                            ; 2: #xB2200001
      (+ +pmc+ #x054)                         ; 3: PMC_SCRATCH1
      +iram-mbox+                             ; 4: +iram-mbox+
      (+ +pmc+ #x058)                         ; 5: PMC_SCRATCH2
      ;; 6..8: FUSE
      (+ +fuse+ #x000)                        ; 6: FUSE_FUSECTRL
      (+ +fuse+ #x110)                        ; 7: FUSE_SKU_INFO
      (+ +fuse+ #x1D8)                        ; 8: FUSE_RESERVED_ODM4
      ;; 9..36: SE AES-128-ECB (keyslot 5)
      (+ +se+ #x31C)                          ; 9: SE_CRYPTO_KEYTABLE_ADDR
      (+ +se+ #x320)                          ; 10: SE_CRYPTO_KEYTABLE_DATA
      (logior (ash +keyslot+ 4) 0)            ; 11: slot 5 word 0
      (nth 0 key)                             ; 12: key word 0
      (logior (ash +keyslot+ 4) 1)            ; 13: slot 5 word 1
      (nth 1 key)                             ; 14: key word 1
      (logior (ash +keyslot+ 4) 2)            ; 15: slot 5 word 2
      (nth 2 key)                             ; 16: key word 2
      (logior (ash +keyslot+ 4) 3)            ; 17: slot 5 word 3
      (nth 3 key)                             ; 18: key word 3
      (+ +se+ +se-kta5+)                      ; 19: KEYTABLE_ACCESS[5]
      #x7C                                    ; 20: lock R/W
      #x7F                                    ; 21: sticky verify attempt
      (+ +se+ #x010)                          ; 22: SE_INT_STATUS
      #x1001A                                 ; 23: W1C INT_STATUS mask
      (+ +se+ #x804)                          ; 24: SE_ERR_STATUS
      #x4                                     ; 25: W1C ERR_STATUS mask
      (+ +se+ #x014)                          ; 26: SE_CONFIG
      #x00001000                              ; 27: AES-128 encrypt -> mem
      (+ +se+ #x304)                          ; 28: SE_CRYPTO_CONFIG
      (logior (ash +keyslot+ 24) (ash 1 8))   ; 29: slot 5, enc=1, ECB
      (+ +se+ #x318)                          ; 30: SE_CRYPTO_LAST_BLOCK
      0                                       ; 31: 0 (1 block / high word)
      (+ +se+ #x018)                          ; 32: SE_IN_LL_ADDR
      +aes-in-ll+                             ; 33: AES input LL
      (+ +se+ #x024)                          ; 34: SE_OUT_LL_ADDR
      +aes-out-ll+                            ; 35: AES output LL
      (+ +se+ #x008)                          ; 36: SE_OPERATION
      1                                       ; 37: START / SHA new hash / MC lock / RAM_REPAIR
      +aes-ct-buf+                            ; 38: AES ciphertext DRAM buffer
      ;; 39..46: SE SHA-256("abc")
      #x05003004                              ; 39: SE_CONFIG SHA-256 -> HASH_REG
      (+ +se+ #x200)                          ; 40: SE_SHA_CONFIG
      (+ +se+ #x204)                          ; 41: SE_SHA_MSG_LENGTH_0
      24                                      ; 42: "abc" = 3 bytes = 24 bits
      (+ +se+ #x208)                          ; 43: SE_SHA_MSG_LENGTH_1
      (+ +se+ #x214)                          ; 44: SE_SHA_MSG_LEFT_0
      (+ +se+ #x218)                          ; 45: SE_SHA_MSG_LEFT_1
      +sha-in-ll+                             ; 46: SHA input LL
      (+ +se+ #x030)                          ; 47: SE_HASH_RESULT[0]
      ;; 48..56: I2C5 MAX77620 PMIC
      (+ +i2c5+ #x00)                         ; 48: I2C5_CNFG
      (+ +i2c5+ #x04)                         ; 49: I2C5_CMD_ADDR0
      (+ +i2c5+ #x0C)                         ; 50: I2C5_CMD_DATA1
      +pmic-addr-w+                           ; 51: write #x3C
      +pmic-addr-r+                           ; 52: read #x3C
      +pmic-cid4+                             ; 53: CID4 reg (#x5C)
      +pmic-ldo0-c2+                          ; 54: LDO0_CFG2 reg (#x24)
      #x0200                                  ; 55: CNFG 1B write GO
      #x0240                                  ; 56: CNFG 1B read GO
      ;; 57..67: SDMMC4 eMMC BOOT0
      (+ +sdmmc4+ #x28)                       ; 57: SDMMC4_HOST_CTRL
      #x00000100                              ; 58: bus power, SDMA
      (+ +sdmmc4+ #x2C)                       ; 59: SDMMC4_CLK_CTRL
      #x00000005                              ; 60: internal + SD clock
      (+ +sdmmc4+ #x00)                       ; 61: SDMMC4_SDMA_SYS_ADDR
      +sector-buf+                            ; 62: DRAM target buffer
      (+ +sdmmc4+ #x04)                       ; 63: SDMMC4_BLK_SIZE_CNT
      (logior (ash 1 16) 512)                 ; 64: 1 x 512 bytes
      (+ +sdmmc4+ #x0C)                       ; 65: SDMMC4_TRNMOD (STRH)
      #x00000011                              ; 66: read+DMA / BOOT_EN
      (+ +sdmmc4+ #x104)                      ; 67: SDMMC4_VENDOR_BOOT_CNTRL
      ;; 68..71: RTC
      (+ +rtc+ #x08)                          ; 68: RTC_SECONDS
      +rtc-seed-sec+                          ; 69: seeded epoch seconds
      (+ +rtc+ #x10)                          ; 70: RTC_MILLI_SECONDS
      (+ +rtc+ #x0C)                          ; 71: RTC_SHADOW_SECONDS
      ;; 72..78: MC + UART-A
      (+ +mc+ #x65C)                          ; 72: MC_IRAM_BOM
      +mc-iram-bom+                           ; 73: #x40010000
      (+ +mc+ #x660)                          ; 74: MC_IRAM_TOM
      +mc-iram-tom+                           ; 75: #x40040000
      (+ +mc+ #x664)                          ; 76: MC_IRAM_REG_CTRL
      #xDEAD0000                              ; 77: blocked overwrite test value
      (+ +uarta+ #x14)                        ; 78: UART_A_LSR
      ;; 79..87: GPIO + SPI1
      (+ +gpio+ #x00)                         ; 79: GPIO_CNF_A
      +gpio-cnf-val+                          ; 80: #x0F
      (+ +gpio+ #x10)                         ; 81: GPIO_OE_A
      +gpio-oe-val+                           ; 82: #x05
      (+ +gpio+ #x20)                         ; 83: GPIO_OUT_A
      (+ +gpio+ #xA0)                         ; 84: GPIO_MSK_OUT_A
      +gpio-out-msk+                          ; 85: #x0602 -> #x03
      (+ +spi1+ #x24)                         ; 86: SPI1_DMA_BLK_SIZE
      +spi-blk-size+                          ; 87: 3
      ;; 88..95: HOST1X
      (+ +host1x+ #x2700)                     ; 88: SYNCPT_BASE_0
      +syncpt-base0+                          ; 89: #x0100
      (+ +host1x+ #x3380 (* 4 +syncpt-id+))   ; 90: SYNCPT_THRESH_5
      +syncpt-thresh+                         ; 91: 3
      (+ +host1x+ #x3020)                     ; 92: SYNCPT_THRESH_INT_ENABLE_CPU0_0
      +syncpt-mask+                           ; 93: #x20
      (+ +host1x+ #x3060)                     ; 94: SYNCPT_CPU_INCR_0
      (+ +host1x+ #x3080 (* 4 +syncpt-id+))   ; 95: SYNCPT_5
      ;; 96..113: DISP1 / DC_A Window A
      (+ +dc-a+ #x108)                        ; 96: DISPLAY_WINDOW_HEADER
      #x10                                    ; 97: Window A select
      (+ +dc-a+ #x1C00)                       ; 98: WIN_OPTIONS
      +win-enable+                            ; 99: WIN_ENABLE
      (+ +dc-a+ #x1C0C)                       ; 100: COLOR_DEPTH
      +win-depth+                             ; 101: B8G8R8A8
      (+ +dc-a+ #x1C14)                       ; 102: WIN_SIZE
      +win-size+                              ; 103: 1280x720
      (+ +dc-a+ #x1C28)                       ; 104: LINE_STRIDE
      +fb-stride+                             ; 105: 5120
      (+ +dc-a+ #x2000)                       ; 106: WINBUF_START_ADDR
      +fb-addr+                               ; 107: #x80200000
      (+ +dc-a+ #x104)                        ; 108: STATE_CONTROL
      #x03                                    ; 109: GENERAL|WIN_A ACT_REQ
      (+ +dc-a+ #x0C8)                        ; 110: DISPLAY_COMMAND
      #x20                                    ; 111: C_DISPLAY
      (+ +dc-a+ #x000)                        ; 112: GENERAL_INCR_SYNCPT
      +syncpt-id+                             ; 113: syncpt 5 immediate
      ;; 114..125: Mailbox magic + CCPLEX Core 0 bringup + COP halt
      +mbox-magic+                            ; 114: #xB220C0DE
      (+ +flow+ #x40)                         ; 115: FLOW_CTLR_RAM_REPAIR
      (+ +pmc+ #x30)                          ; 116: PMC_PWRGATE_TOGGLE
      #x100                                   ; 117: CRAIL (0)
      #x10F                                   ; 118: C0NC (15)
      #x10E                                   ; 119: CE0 (14)
      (+ +sb+ #x30)                           ; 120: SB_AA64_RESET_LOW
      (logior +tzram+ 1)                      ; 121: TZRAM | 1
      (+ +sb+ #x34)                           ; 122: SB_AA64_RESET_HIGH
      (+ +car+ #x454)                         ; 123: RST_CPUG_CMPLX_CLR
      (logior 1 (ash 1 16) (ash 1 29))        ; 124: release Core 0
      (+ +flow+ #x04)                         ; 125: FLOW_CTLR_HALT_COP_EVENTS
      #x40000000)))                           ; 126: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)                                       ; MOV R0, #0x40000000
  (emit #xE3800801)                                       ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                       ; ORR R0, R0, #0x00000800
  (emit (arm-ldr 4 0 (* 4 4)))                            ; R4 = +iram-mbox+
  ;; Read t0 = TMRUS_CNTR_1US -> mbox[0x00] and PMC_SCRATCH2
  (emit (arm-ldr 1 0 (* 4 0)))
  (emit (arm-ldr 2 1 0))
  (emit (arm-str 2 4 #x00))                               ; mbox[0x00] = t0
  (emit (arm-ldr 3 0 (* 4 5)))
  (emit (arm-str 2 3 0))                                  ; SCRATCH2 = t0
  ;; Write PMC_SCRATCH0 = boot magic, PMC_SCRATCH1 = +iram-mbox+
  (emit-bpmp-store-lit 1 2)
  (emit-bpmp-store-lit 3 4)
  ;; --- Pillar A: FUSE + SE AES-128-ECB + SE SHA-256 + I2C5 PMIC ---
  (emit-bpmp-copy-reg 6 4 #x04)                           ; mbox[0x04] = FUSE_FUSECTRL
  (emit-bpmp-copy-reg 7 4 #x08)                           ; mbox[0x08] = FUSE_SKU_INFO
  (emit-bpmp-copy-reg 8 4 #x0C)                           ; mbox[0x0C] = FUSE_RESERVED_ODM4
  ;; SE AES-128-ECB keyslot 5 + sticky lock #x7C
  (emit-bpmp-store-lit 9 11)  (emit-bpmp-store-lit 10 12)
  (emit-bpmp-store-lit 9 13)  (emit-bpmp-store-lit 10 14)
  (emit-bpmp-store-lit 9 15)  (emit-bpmp-store-lit 10 16)
  (emit-bpmp-store-lit 9 17)  (emit-bpmp-store-lit 10 18)
  (emit-bpmp-store-lit 19 20)                             ; lock KTA[5] = #x7C
  (emit-bpmp-store-lit 19 21)                             ; sticky verify attempt #x7F
  (emit-bpmp-copy-reg 19 4 #x18)                          ; mbox[0x18] = KTA[5]
  (emit-bpmp-store-lit 22 23)                             ; W1C INT_STATUS
  (emit-bpmp-store-lit 24 25)                             ; W1C ERR_STATUS
  (emit-bpmp-store-lit 26 27)                             ; SE_CONFIG = AES-128 enc -> mem
  (emit-bpmp-store-lit 28 29)                             ; SE_CRYPTO_CONFIG = slot 5 ECB enc
  (emit-bpmp-store-lit 30 31)                             ; LAST_BLOCK = 0
  (emit-bpmp-store-lit 32 33)                             ; IN_LL = +aes-in-ll+
  (emit-bpmp-store-lit 34 35)                             ; OUT_LL = +aes-out-ll+
  (emit-bpmp-store-lit 36 37)                             ; START
  (emit-bpmp-copy-reg 22 4 #x10)                          ; mbox[0x10] = AES INT_STATUS
  (emit-bpmp-copy-reg 24 4 #x14)                          ; mbox[0x14] = AES ERR_STATUS
  (emit (arm-ldr 1 0 (* 4 38)))                           ; R1 = +aes-ct-buf+
  (emit (arm-ldr 2 1 #x00)) (emit (arm-str 2 4 #x20))
  (emit (arm-ldr 2 1 #x04)) (emit (arm-str 2 4 #x24))
  (emit (arm-ldr 2 1 #x08)) (emit (arm-str 2 4 #x28))
  (emit (arm-ldr 2 1 #x0C)) (emit (arm-str 2 4 #x2C))
  ;; SE SHA-256("abc")
  (emit-bpmp-store-lit 22 23)                             ; W1C INT_STATUS
  (emit-bpmp-store-lit 24 25)                             ; W1C ERR_STATUS
  (emit-bpmp-store-lit 26 39)                             ; SE_CONFIG = SHA-256 -> HASH_REG
  (emit-bpmp-store-lit 40 37)                             ; SE_SHA_CONFIG = 1 (new hash)
  (emit-bpmp-store-lit 41 42)                             ; MSG_LENGTH_0 = 24
  (emit-bpmp-store-lit 43 31)                             ; MSG_LENGTH_1 = 0
  (emit-bpmp-store-lit 44 42)                             ; MSG_LEFT_0 = 24
  (emit-bpmp-store-lit 45 31)                             ; MSG_LEFT_1 = 0
  (emit-bpmp-store-lit 32 46)                             ; IN_LL = +sha-in-ll+
  (emit-bpmp-store-lit 36 37)                             ; START
  (emit-bpmp-copy-reg 22 4 #x30)                          ; mbox[0x30] = SHA INT_STATUS
  (emit-bpmp-copy-reg 24 4 #x34)                          ; mbox[0x34] = SHA ERR_STATUS
  (emit (arm-ldr 1 0 (* 4 47)))                           ; R1 = SE_HASH_RESULT[0]
  (dotimes (i 8)
    (emit (arm-ldr 2 1 (* 4 i)))
    (emit (arm-str 2 4 (+ #x40 (* 4 i)))))                ; mbox[0x40 + 4i] = H[i]
  ;; I2C5 MAX77620 PMIC CID4 & LDO0_CFG2
  (emit-bpmp-store-lit 49 51) (emit-bpmp-store-lit 50 53) (emit-bpmp-store-lit 48 55)
  (emit-bpmp-store-lit 49 52) (emit-bpmp-store-lit 48 56)
  (emit-bpmp-copy-reg 50 4 #x38)                          ; mbox[0x38] = CID4
  (emit-bpmp-store-lit 49 51) (emit-bpmp-store-lit 50 54) (emit-bpmp-store-lit 48 55)
  (emit-bpmp-store-lit 49 52) (emit-bpmp-store-lit 48 56)
  (emit-bpmp-copy-reg 50 4 #x3C)                          ; mbox[0x3C] = LDO0_CFG2
  ;; --- Pillar B: SDMMC4 BOOT0 + RTC + MC + UART-A ---
  (emit-bpmp-store-lit 57 58)                             ; HOST_CTRL = bus power, SDMA
  (emit-bpmp-store-lit 59 60)                             ; CLK_CTRL = internal + SD clock
  (emit-bpmp-store-lit 61 62)                             ; SDMA_SYS_ADDR = +sector-buf+
  (emit-bpmp-store-lit 63 64)                             ; BLK_SIZE_CNT = 1 x 512
  (emit-bpmp-storeh-lit 65 66)                            ; TRNMOD (16-bit STRH) = read + DMA
  (emit-bpmp-store-lit 67 66)                             ; VENDOR_BOOT_CNTRL = #x10 | BOOT_EN
  (emit (arm-ldr 1 0 (* 4 62)))                           ; R1 = +sector-buf+
  (emit (arm-ldr 2 1 0)) (emit (arm-str 2 4 #x60))        ; mbox[0x60] = sector[0]
  (emit (arm-ldr 2 1 4)) (emit (arm-str 2 4 #x64))        ; mbox[0x64] = sector[1]
  (emit-bpmp-copy-reg 67 4 #x68)                          ; mbox[0x68] = VENDOR_BOOT_CNTRL
  (emit-bpmp-store-lit 68 69)                             ; RTC_SECONDS = +rtc-seed-sec+
  (emit-bpmp-copy-reg 70 4 #x70)                          ; mbox[0x70] = RTC_MILLI_SECONDS (latch)
  (emit-bpmp-copy-reg 71 4 #x6C)                          ; mbox[0x6C] = RTC_SHADOW_SECONDS
  (emit-bpmp-store-lit 72 73)                             ; MC_IRAM_BOM = #x40010000
  (emit-bpmp-store-lit 74 75)                             ; MC_IRAM_TOM = #x40040000
  (emit-bpmp-store-lit 76 37)                             ; MC_IRAM_REG_CTRL = 1 (lock)
  (emit-bpmp-store-lit 72 77)                             ; overwrite attempt (ignored)
  (emit-bpmp-copy-reg 72 4 #x74)                          ; mbox[0x74] = MC_IRAM_BOM
  (emit-bpmp-copy-reg 76 4 #x78)                          ; mbox[0x78] = MC_IRAM_REG_CTRL
  (emit-bpmp-copy-reg 78 4 #x88)                          ; mbox[0x88] = UART_A_LSR
  ;; --- Pillar C: GPIO + SPI1 + HOST1X + DISP1/DC_A ---
  (emit-bpmp-store-lit 79 80)                             ; GPIO_CNF_A = #x0F
  (emit-bpmp-store-lit 81 82)                             ; GPIO_OE_A  = #x05
  (emit-bpmp-store-lit 83 82)                             ; GPIO_OUT_A = #x05
  (emit-bpmp-store-lit 84 85)                             ; GPIO_MSK_OUT_A = #x0602 -> #x03
  (emit-bpmp-copy-reg 83 4 #x7C)                          ; mbox[0x7C] = GPIO_OUT_A
  (emit-bpmp-store-lit 86 87)                             ; SPI1_DMA_BLK_SIZE = 3
  (emit-bpmp-copy-reg 86 4 #x8C)                          ; mbox[0x8C] = SPI1_DMA_BLK_SIZE
  (emit-bpmp-store-lit 88 89)                             ; SYNCPT_BASE_0 = #x0100
  (emit-bpmp-store-lit 90 91)                             ; SYNCPT_THRESH_5 = 3
  (emit-bpmp-store-lit 92 93)                             ; SYNCPT_THRESH_INT_ENABLE_CPU0_0 = #x20
  (emit-bpmp-store-lit 94 93)                             ; SYNCPT_CPU_INCR_0 (syncpt5: 0 -> 1)
  (emit-bpmp-store-lit 96 97)                             ; DISPLAY_WINDOW_HEADER = Window A
  (emit-bpmp-store-lit 98 99)                             ; WIN_OPTIONS = WIN_ENABLE
  (emit-bpmp-store-lit 100 101)                           ; COLOR_DEPTH = B8G8R8A8
  (emit-bpmp-store-lit 102 103)                           ; SIZE = 1280x720
  (emit-bpmp-store-lit 104 105)                           ; LINE_STRIDE = 5120
  (emit-bpmp-store-lit 106 107)                           ; WINBUF_START_ADDR = +fb-addr+
  (emit-bpmp-store-lit 108 109)                           ; STATE_CONTROL = GENERAL|WIN_A ACT_REQ
  (emit-bpmp-store-lit 110 111)                           ; DISPLAY_COMMAND = C_DISPLAY
  (emit-bpmp-store-lit 112 113)                           ; GENERAL_INCR_SYNCPT (syncpt5: 1 -> 2)
  (emit-bpmp-copy-reg 95 4 #x80)                          ; mbox[0x80] = SYNCPT_5 (want 2)
  ;; Record t1, mailbox magic, wake CCPLEX Core 0, and halt COP
  (emit-bpmp-copy-reg 0 4 #x84)                           ; mbox[0x84] = t1
  (emit (arm-ldr 2 0 (* 4 114)))
  (emit (arm-str 2 4 #x1C))                               ; mbox[0x1C] = +mbox-magic+
  (emit-bpmp-store-lit 115 37)                            ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 116 117)                           ; power on CRAIL
  (emit-bpmp-store-lit 116 118)                           ; power on C0NC
  (emit-bpmp-store-lit 116 119)                           ; power on CE0
  (emit-bpmp-store-lit 120 121)                           ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 122 31)                            ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 123 124)                           ; CAR RST_CPUG_CMPLX_CLR = release Core 0
  (emit-bpmp-store-lit 125 126)                           ; HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

;; Stage 2: CCPLEX Core 0 live AArch64 code in Secure EL3 at +tzram+
(defun emit-core0-el3 (expected-crc)
  (declare (type u32 expected-crc))
  (emit-at +tzram+)
  (emit-imm32 19 +pmc+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +iram-mbox+)
  ;; Enable FP/SIMD at EL3 (CPTR_EL3 = 0)
  (emit-imm32 9 0)
  (emit (a64-msr-cptr-el3 9))
  ;; 1) Verify SE AES-128-ECB via live AArch64 AESE/AESMC/EOR
  (emit-imm32 22 +aes-pt-buf+)
  (emit-imm32 23 +aes-rk-buf+)
  (emit-imm32 24 +a64-ct-buf+)
  (emit-imm32 25 +aes-ct-buf+)
  (emit (a64-ldr-q 0 22 0))
  (loop for r from 0 to 10 do
    (emit (a64-ldr-q (+ 1 r) 23 (* r 16))))
  (loop for r from 0 to 8 do
    (emit (a64-aese 0 (+ 1 r)))
    (emit (a64-aesmc 0 0)))
  (emit (a64-aese 0 10))
  (emit (a64-eor-v16b 0 0 11))
  (emit (a64-str-q 0 24 0))
  (emit-imm32 12 0)
  (loop for off in '(0 4 8 12) do
    (emit (a64-ldrw 10 24 off))
    (emit (a64-ldrw 11 25 off))
    (emit (a64-cmp-reg 10 11))
    (emit (a64-cset-eq 13))
    (emit (a64-add-reg 12 12 13)))
  (emit (a64-strw 12 20 #x00))                            ; shared[0x00] = AES match count (want 4)
  ;; 2) Verify SE SHA-256("abc") via live AArch64 SHA256H/H2/SU0/SU1
  (emit-imm32 22 +sha-data+)
  (emit-imm32 23 +a64-sha-buf+)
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
  (emit-imm32 12 0)
  (dotimes (i 8)
    (let ((off (* 4 i)))
      (emit (a64-ldrw 10 23 off))
      (emit (a64-ldrw 11 21 (+ #x40 off)))
      (emit (a64-cmp-reg 10 11))
      (emit (a64-cset-eq 13))
      (emit (a64-add-reg 12 12 13))))
  (emit (a64-strw 12 20 #x04))                            ; shared[0x04] = SHA-256 match count (want 8)
  ;; 3) Verify 512-byte eMMC BOOT0 sector via live AArch64 CRC32W
  (emit-imm32 0 #xFFFFFFFF)
  (emit-imm32 1 +sector-buf+)
  (emit-imm32 2 128)
  (let ((loop-pc *emit-pc*))
    (emit (a64-ldrw 3 1 0))
    (emit (a64-crc32w 0 0 3))
    (emit (a64-add-imm64 1 1 4))
    (emit (a64-subs-imm32 2 2 1))
    (emit (a64-bne (- loop-pc *emit-pc*))))
  (emit (a64-mvn-w 0 0))
  (emit (a64-strw 0 20 #x08))                             ; shared[0x08] = computed CRC-32
  (emit-imm32 4 expected-crc)
  (emit (a64-cmp-reg 0 4))
  (emit (a64-cset-eq 5))
  (emit (a64-strw 5 20 #x0C))                             ; shared[0x0C] = CRC match (want 1)
  ;; 4) Cross HOST1X syncpoint 5 threshold (2 -> 3)
  (emit-imm32 22 +host1x+)
  (let ((sp-off (+ #x3080 (* 4 +syncpt-id+))))
    (emit (a64-ldrw 2 22 sp-off)) (emit (a64-strw 2 20 #x10)) ; shared[0x10] = SYNCPT_5 before (want 2)
    (emit (a64-ldrw 2 22 #x2F80)) (emit (a64-strw 2 20 #x14)) ; shared[0x14] = CPU0_INT_STATUS_0 before (want 0)
    (emit-mmio-w32 22 #x3060 +syncpt-mask+)
    (emit (a64-ldrw 2 22 sp-off)) (emit (a64-strw 2 20 #x18)) ; shared[0x18] = SYNCPT_5 after (want 3)
    (emit (a64-ldrw 2 22 #x2F80)) (emit (a64-strw 2 20 #x1C)) ; shared[0x1C] = CPU0_INT_STATUS_0 after (want #x20)
    (emit (a64-ldrw 2 22 #x2100)) (emit (a64-strw 2 20 #x20)) ; shared[0x20] = HOST1X_SYNC_INTSTATUS (#x40000000)
    (emit (a64-ldrw 2 22 #x2700)) (emit (a64-strw 2 20 #x24))) ; shared[0x24] = SYNCPT_BASE_0 (#x0100)
  ;; 5) Read back active DISP1/DC_A Window A registers
  (emit-imm32 23 +dc-a+)
  (emit-mmio-w32 23 #x0100 2)                             ; DC_CMD_STATE_ACCESS = READ_MUX active
  (emit (a64-ldrw 2 23 #x1C00)) (emit (a64-strw 2 20 #x28)) ; shared[0x28] = WIN_OPTIONS
  (emit (a64-ldrw 2 23 #x1C14)) (emit (a64-strw 2 20 #x2C)) ; shared[0x2C] = WIN_SIZE
  (emit (a64-ldrw 2 23 #x1C28)) (emit (a64-strw 2 20 #x30)) ; shared[0x30] = WIN_LINE_STRIDE
  (emit (a64-ldrw 2 23 #x2000)) (emit (a64-strw 2 20 #x34)) ; shared[0x34] = WINBUF_START_ADDR
  ;; 6) Read back GPIO, FUSE, RTC, MC, PMC_SCRATCH0..2, and mailbox magic
  (emit-imm32 24 +gpio+)
  (emit (a64-ldrw 2 24 #x00))  (emit (a64-strw 2 20 #x38)) ; shared[0x38] = GPIO_CNF_A
  (emit (a64-ldrw 2 24 #x10))  (emit (a64-strw 2 20 #x3C)) ; shared[0x3C] = GPIO_OE_A
  (emit (a64-ldrw 2 24 #x20))  (emit (a64-strw 2 20 #x40)) ; shared[0x40] = GPIO_OUT_A
  (emit-imm32 24 +fuse+)
  (emit (a64-ldrw 2 24 #x110)) (emit (a64-strw 2 20 #x44)) ; shared[0x44] = FUSE_SKU_INFO
  (emit (a64-ldrw 2 24 #x1D8)) (emit (a64-strw 2 20 #x48)) ; shared[0x48] = FUSE_RESERVED_ODM4
  (emit-imm32 24 +rtc+)
  (emit (a64-ldrw 2 24 #x00C)) (emit (a64-strw 2 20 #x4C)) ; shared[0x4C] = RTC_SHADOW_SECONDS
  (emit-imm32 24 +mc+)
  (emit (a64-ldrw 2 24 #x65C)) (emit (a64-strw 2 20 #x50)) ; shared[0x50] = MC_IRAM_BOM
  (emit (a64-ldrw 2 24 #x664)) (emit (a64-strw 2 20 #x54)) ; shared[0x54] = MC_IRAM_REG_CTRL
  (emit (a64-ldrw 2 19 #x050)) (emit (a64-strw 2 20 #x58)) ; shared[0x58] = PMC_SCRATCH0
  (emit (a64-ldrw 2 19 #x054)) (emit (a64-strw 2 20 #x5C)) ; shared[0x5C] = PMC_SCRATCH1
  (emit (a64-ldrw 2 19 #x058)) (emit (a64-strw 2 20 #x60)) ; shared[0x60] = PMC_SCRATCH2
  (emit (a64-ldrw 2 21 #x01C)) (emit (a64-strw 2 20 #x64)) ; shared[0x64] = mbox[0x1C] (magic)
  ;; 7) Read t2, write ack/done/t2, and arm TMR3 one-shot -> LIC1 IRQ 41 -> GICD_ISPENDR2
  (emit-imm32 25 +tmr+)
  (emit-imm32 26 +lic1+)
  (emit (a64-ldrw 4 25 #x010))
  (emit-mmio-w32 19 #x05C +ack-token+)                    ; PMC_SCRATCH3 = ack token
  (emit-mmio-w32 19 #x060 +done-mark+)                    ; PMC_SCRATCH4 = completion marker
  (emit (a64-strw 4 19 #x064))                            ; PMC_SCRATCH5 = t2
  (emit-mmio-w32 26 #x24 (ash 1 9))                       ; LIC1 enable IRQ 41
  (emit-mmio-w32 25 #x050 (logior (ash 1 31) 4))          ; TMR3 one-shot EN=1, PTV=4 us
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (let* ((sector-words (make-sector-words))
         (want-crc (ref-crc32-words sector-words)))
    ;; Stage Pillar A: AES-128-ECB and SHA-256("abc") vectors + SE descriptors
    (write-words +aes-pt-buf+ (fips-pt))
    (write-words +aes-rk-buf+ (expand-aes128-keys (fips-key)))
    (write-words +aes-ct-buf+ '(0 0 0 0))
    (write-words +a64-ct-buf+ '(0 0 0 0))
    (se-ll +aes-in-ll+ +aes-pt-buf+ 16)
    (se-ll +aes-out-ll+ +aes-ct-buf+ 16)
    (w32 +sha-msg-buf+ #x00636261) ; "abc\0" LE
    (se-ll +sha-in-ll+ +sha-msg-buf+ 3)
    (write-words (+ +sha-data+ +off-sha-h0+) (sha256-h0-words))
    (write-words (+ +sha-data+ +off-sha-w0+) (sha256-abc-w0-words))
    (write-words (+ +sha-data+ +off-sha-k+) (sha256-k-words))
    (write-words +a64-sha-buf+ '(0 0 0 0 0 0 0 0))
    ;; Stage Pillar B: synthetic eMMC BOOT0 sector 0 and clear DMA target buffer
    (attach-synthetic-emmc sector-words)
    (dotimes (i 128) (w32 (+ +sector-buf+ (* 4 i)) 0))
    ;; Emit live BPMP ARM7TDMI and CCPLEX AArch64 EL3 programs
    (emit-bpmp-program)
    (emit-core0-el3 want-crc)
    ;; Reset CPUs and run coupled lockstep execution
    (nx-cpu-direct-reset)
    (bpmp-run-frame 4000)
    (soc-advance 10)
    (let* ((t0 (r32 (+ +pmc+ #x058)))
           (t1 (r32 (+ +iram-mbox+ #x84)))
           (t2 (r32 (+ +pmc+ #x064)))
           (se-ct (read-words +aes-ct-buf+ 4))
           (a64-ct (read-words +a64-ct-buf+ 4))
           (mbox-ct (read-words (+ +iram-mbox+ #x20) 4))
           (se-digest (read-words (+ +iram-mbox+ #x40) 8))
           (a64-digest (read-words +a64-sha-buf+ 8))
           (c0 (aref *ccplex* 0))
           (dc sys.nx.soc::*dc*))
      (check "BPMP and CCPLEX executed live code and BPMP halted"
             (list (> *bpmp-insns* 0)
                   (> (isa.a64::a64-pc c0) +tzram+)
                   (flow-cop-halted-p))
             '(t t 1))
      (check "Pillar A: FUSE, SE AES-128-ECB/AESE, SE SHA-256/SHA256H, and I2C5 PMIC verified"
             (list (r32 (+ +iram-mbox+ #x04))
                   (r32 (+ +iram-mbox+ #x08))
                   (r32 (+ +iram-mbox+ #x0C))
                   (r32 (+ +shared+ #x44))
                   (r32 (+ +shared+ #x48))
                   (r32 (+ +iram-mbox+ #x18))
                   (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x10)))
                   (r32 (+ +iram-mbox+ #x14))
                   (equal se-ct (fips-ct))
                   (equal a64-ct (fips-ct))
                   (equal mbox-ct (fips-ct))
                   (r32 (+ +shared+ #x00))
                   (ldb (byte 1 4) (r32 (+ +iram-mbox+ #x30)))
                   (r32 (+ +iram-mbox+ #x34))
                   (equal se-digest (fips-sha256-abc))
                   (equal a64-digest (fips-sha256-abc))
                   (r32 (+ +shared+ #x04))
                   (r32 (+ +iram-mbox+ #x38))
                   (r32 (+ +iram-mbox+ #x3C)))
             '(#x00040000 #x83 #x204 #x83 #x204
               #x7C 1 0 t t t 4
               1 0 t t 8
               #x35 #x08))
      (check "Pillar B: SDMMC4 BOOT0 CRC32W, RTC shadow seconds, and MC sticky lock verified"
             (list (r32 (+ +iram-mbox+ #x60))
                   (r32 (+ +iram-mbox+ #x64))
                   (r32 (+ +iram-mbox+ #x68))
                   (r32 (+ +shared+ #x08))
                   (r32 (+ +shared+ #x0C))
                   (r32 (+ +iram-mbox+ #x6C))
                   (r32 (+ +shared+ #x4C))
                   (r32 (+ +iram-mbox+ #x74))
                   (r32 (+ +iram-mbox+ #x78))
                   (r32 (+ +shared+ #x50))
                   (r32 (+ +shared+ #x54)))
             (list +bct-magic+ +bct-ver+ #x10 want-crc 1
                   +rtc-seed-sec+ +rtc-seed-sec+
                   +mc-iram-bom+ 1 +mc-iram-bom+ 1))
      (check "Pillar C: GPIO masked write, HOST1X syncpoint threshold IRQ, and DISP1 Window A verified"
             (list (r32 (+ +iram-mbox+ #x7C))
                   (r32 (+ +shared+ #x38))
                   (r32 (+ +shared+ #x3C))
                   (r32 (+ +shared+ #x40))
                   (r32 (+ +iram-mbox+ #x8C))
                   (r32 (+ +iram-mbox+ #x80))
                   (r32 (+ +shared+ #x10))
                   (r32 (+ +shared+ #x14))
                   (r32 (+ +shared+ #x18))
                   (r32 (+ +shared+ #x1C))
                   (r32 (+ +shared+ #x20))
                   (r32 (+ +shared+ #x24))
                   (r32 (+ +shared+ #x28))
                   (r32 (+ +shared+ #x2C))
                   (r32 (+ +shared+ #x30))
                   (r32 (+ +shared+ #x34))
                   (fb-enabled dc)
                   (fb-width dc)
                   (fb-height dc)
                   (fb-stride dc)
                   (fb-addr dc))
             (list +gpio-out-want+ +gpio-cnf-val+ +gpio-oe-val+ +gpio-out-want+ +spi-blk-size+
                   2 2 0 +syncpt-thresh+ +syncpt-mask+ #x40000000 +syncpt-base0+
                   +win-enable+ +win-size+ +fb-stride+ +fb-addr+
                   1 +fb-width+ +fb-height+ +fb-stride+ +fb-addr+))
      (check "PMC_SCRATCH0..5, IRAM mailbox handoff, TMRUS monotonic, and TMR3 -> LIC1 -> GICD IRQ"
             (list (r32 (+ +shared+ #x58))
                   (r32 (+ +shared+ #x5C))
                   (r32 (+ +shared+ #x60))
                   (r32 (+ +shared+ #x64))
                   (r32 (+ +iram-mbox+ #x1C))
                   (r32 (+ +pmc+ #x05C))
                   (r32 (+ +pmc+ #x060))
                   (<= t0 t1)
                   (<= t1 t2)
                   (> t2 t0)
                   (logbitp 30 (r32 (+ +tmr+ #x054)))
                   (logbitp 9 (r32 (+ +lic1+ #x10)))
                   (logbitp 9 (r32 +gicd-ispendr2+)))
             (list +boot-magic+ +iram-mbox+ t0 +mbox-magic+ +mbox-magic+
                   +ack-token+ +done-mark+ t t t t t t))
      (check "no unmapped SoC accesses"
             sys.nx.soc::*soc-unmapped*
             0)))
  (format t "nx_bpmp_ccplex_soc_grand_milestone_slice220: all passed~%"))

(run-test)
