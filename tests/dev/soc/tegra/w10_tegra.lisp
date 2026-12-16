;;;; w10_tegra.lisp - Wave 10 Tegra LLE register sequence tests (XUSB mailbox, DSI DCS state, DC NC_DISPLAY, GM20B INTR_EN/PTIMER).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.soc.tegra)

(defparameter *w10-tegra-fails* 0)

(defun w10-check (label got want)
  (let ((ok (equal got want)))
    (format t "~:[FAIL~;ok~] ~A~:[ (got ~S, want ~S)~;~2*~]~%" ok label ok got want)
    (unless ok (incf *w10-tegra-fails*))))

(defconstant +all+ #xFFFFFFFF)

;;; ---- 1. XUSB: ARU Falcon mailbox HLE ----
(let ((x (make-tegra-xusb)))
  (txusb-reset x)
  ;; Start XUSB Falcon firmware first
  (txusb-write x 2 #x41C (ash #x100 -9) +all+)
  (txusb-write x 2 (+ #x800 (logand #x100 #x1FF)) 2 +all+)
  ;; Send CMD_MSG_ENABLED (1) with payload 0x123456
  (txusb-write x 2 #xF0 2 +all+)
  (txusb-write x 2 #xE8 #x01123456 +all+)
  (txusb-write x 2 #xE4 #xC0000000 +all+)
  (w10-check "xusb mailbox CMD_MSG_ENABLED ACK + payload + DEST_SMI + OWNER_FW"
             (list (txusb-read x 2 #xEC) (logand (txusb-read x 2 #xE4) #x60000000) (txusb-read x 2 #xF0))
             '(#x80123456 #x20000000 1))
  ;; Host clears DEST_SMI
  (txusb-write x 2 #xE4 #x20000000 +all+)
  (w10-check "xusb mailbox DEST_SMI cleared" (logand (txusb-read x 2 #xE4) #x20000000) 0)
  ;; Unknown command -> CMD_NACK (0x81)
  (txusb-write x 2 #xE8 #x55000001 +all+)
  (txusb-write x 2 #xE4 #xC0000000 +all+)
  (w10-check "xusb mailbox unknown cmd returns CMD_NACK" (txusb-read x 2 #xEC) #x81000000))

;;; ---- 2. DSI: MIPI DCS panel state tracking ----
(defun w10-dsi-read-dcs (s cmd)
  (tdsi-write s (* 4 #x0A) (logior #x37 (ash 1 8)) +all+)
  (tdsi-write s (* 4 #x0A) (logior #x06 (ash cmd 8)) +all+)
  (tdsi-write s (* 4 #x13) 2 +all+)
  (tdsi-write s (* 4 #x0F) 8 +all+)
  (tdsi-read s (* 4 #x09)) ; ack
  (tdsi-read s (* 4 #x09)) ; long read hdr
  (logand (tdsi-read s (* 4 #x09)) #xFF))

(let ((s (make-tegra-dsi)))
  (tdsi-reset s)
  (w10-check "dsi initial power mode (sleep on, disp off)" (w10-dsi-read-dcs s #x0A) #x80)
  (w10-check "dsi initial pixel format 0x77" (w10-dsi-read-dcs s #x0C) #x77)
  ;; EXIT_SLEEP_MODE (11h), SET_DISPLAY_ON (29h), SET_TEAR_ON (35h), SET_PIXEL_FORMAT (3Ah, 0x55)
  (tdsi-write s (* 4 #x0A) (logior #x05 (ash #x11 8)) +all+)
  (tdsi-write s (* 4 #x0A) (logior #x05 (ash #x29 8)) +all+)
  (tdsi-write s (* 4 #x0A) (logior #x15 (ash #x35 8) (ash 0 16)) +all+)
  (tdsi-write s (* 4 #x0A) (logior #x15 (ash #x3A 8) (ash #x55 16)) +all+)
  (tdsi-write s (* 4 #x13) 2 +all+)
  (w10-check "dsi DCS state after wake + on + tear + pixfmt"
             (list (w10-dsi-read-dcs s #x0A) (w10-dsi-read-dcs s #x0C) (w10-dsi-read-dcs s #x0D))
             '(#x9C #x55 1))
  ;; ENTER_SLEEP_MODE (10h) + SET_DISPLAY_OFF (28h)
  (tdsi-write s (* 4 #x0A) (logior #x05 (ash #x28 8)) +all+)
  (tdsi-write s (* 4 #x0A) (logior #x05 (ash #x10 8)) +all+)
  (tdsi-write s (* 4 #x13) 2 +all+)
  (w10-check "dsi DCS power mode after sleep + off" (w10-dsi-read-dcs s #x0A) #x80))

;;; ---- 3. DC: NC_DISPLAY one-shot frame + reset ----
(let ((d (make-tegra-dc)))
  (tdc-reset d)
  (tdc-write d (* 4 #x42) #x10 +all+)           ; Window A
  (tdc-write d (* 4 #x700) (ash 1 30) +all+)     ; WIN_ENABLE
  (tdc-write d (* 4 #x703) #x0C +all+)           ; B8G8R8A8
  (tdc-write d (* 4 #x705) (logior (ash 720 16) 1280) +all+)
  (tdc-write d (* 4 #x70A) (* 1280 4) +all+)
  (tdc-write d (* 4 #x41) 2 +all+)               ; WIN_A_ACT_REQ
  (tdc-write d (* 4 #x32) (ash 2 5) +all+)       ; NC_DISPLAY (2)
  (w10-check "dc NC_DISPLAY enables scanout before frame"
             (list (fb-enabled d) (ldb (byte 2 5) (tdc-read d (* 4 #x32))))
             '(1 2))
  (tdc-frame d)
  (w10-check "dc NC_DISPLAY stops after one frame"
             (list (fb-frames d) (fb-enabled d) (ldb (byte 2 5) (tdc-read d (* 4 #x32)))
                   (logand (tdc-read d (* 4 #x37)) 6))
             '(1 0 0 6))
  (tdc-reset d)
  (w10-check "dc reset clears frames and INT_STATUS"
             (list (fb-frames d) (tdc-read d (* 4 #x37)))
             '(0 0)))

;;; ---- 4. GM20B: NV_PMC_INTR_EN_SET/CLEAR_0 & NV_PTIMER ----
(tgm20b-write #x148 #xFFFFFFFF +all+)
(tgm20b-write #x144 #x00001001 +all+)
(w10-check "gm20b INTR_EN_SET_0 sets bits in INTR_EN_0" (tgm20b-read #x140) #x00001001)
(tgm20b-write #x148 #x00000001 +all+)
(w10-check "gm20b INTR_EN_CLEAR_0 clears bit 0 only" (tgm20b-read #x144) #x00001000)
(let ((t0 (tgm20b-read #x9400))
      (t1 (tgm20b-read #x9400)))
  (w10-check "gm20b PTIMER TIME_0 advances monotonically" (< t0 t1) t))

;;; ---- 5. Wave 13: Host1x T210 syncpts/mlocks/IRQ mask ----
(let ((h (make-tegra-host1x)))
  (th1x-reset h)
  (th1x-write h #x338C 2 +all+)                   ; SYNCPT_THRESH[3] = 2
  (th1x-write h #x3020 (ash 1 3) +all+)           ; INT_ENABLE_CPU0[0] bit 3
  (th1x-write h #x3060 (ash 1 3) +all+)           ; CPU_INCR[0] bit 3 -> cnt = 1
  (w10-check "host1x CPU_INCR 1 below thresh 2 keeps IRQ clear"
             (list (th1x-read h #x308C) (th1x-read h #x2F80) (dev-irq h))
             '(1 0 0))
  (th1x-write h #x3060 (ash 1 3) +all+)           ; cnt = 2 == thresh
  (w10-check "host1x CPU_INCR reaching thresh raises CPU0_INT_STATUS + INTSTATUS bit 30 + IRQ"
             (list (logbitp 3 (th1x-read h #x2F80)) (logbitp 30 (th1x-read h #x2100)) (dev-irq h))
             '(t t 1))
  (th1x-write h #x38DC 0 +all+)                   ; SYNCPT_INTMASK = 0 suppresses IRQ
  (w10-check "host1x SYNCPT_INTMASK=0 suppresses IRQ" (dev-irq h) 0)
  (th1x-write h #x38DC 1 +all+)
  (w10-check "host1x SYNCPT_INTMASK=1 restores IRQ" (dev-irq h) 1)
  (th1x-write h #x3000 (ash 1 3) +all+)           ; INT_DISABLE bit 3
  (th1x-write h #x2F80 (ash 1 3) +all+)           ; W1C CPU0_INT_STATUS
  (w10-check "host1x INT_DISABLE + W1C clears IRQ"
             (list (th1x-read h #x2F80) (dev-irq h)) '(0 0))
  (th1x-write h #x2700 #x1234 +all+)
  (let ((a1 (th1x-read h #x23C0))
        (a2 (th1x-read h #x23C0))
        (own (th1x-read h #x2440)))
    (th1x-write h #x23C0 0 +all+)
    (w10-check "host1x MLOCK acquire/owner/release + SYNCPT_BASE_0"
               (list a1 a2 own (th1x-read h #x2440) (th1x-read h #x2700))
               '(0 0 2 0 #x1234))))

;;; ---- 6. Wave 13: DC syncpt ctrl, direct Win B alias, error W1C ----
(let ((d (make-tegra-dc)))
  (tdc-reset d)
  (tdc-write d (* 4 #x42) #x20 +all+)             ; WIN_ACTIVATE = Win B (bit 5)
  (tdc-write d (* 4 #x700) #xCAFE0001 +all+)      ; Win B assembly
  (tdc-write d (* 4 #x41) #x00000400 +all+)      ; ACT_REQ Win B (bit 10) — wait: bit 2 = Win B update
  (tdc-write d (* 4 #xD80) #xBEEF0002 +all+)      ; Direct Win B alias (#xC00 + #x180 -> #x700)
  (w10-check "dc direct Win B alias reads back assembly value"
             (tdc-read d (* 4 #x700)) #xBEEF0002)
  (tdc-write d (* 4 #x01) 1 +all+)
  (w10-check "dc CMD_GENERAL_INCR_SYNCPT_CNTRL soft reset self-clears"
             (tdc-read d (* 4 #x01)) 0))

;;; ---- 7. Wave 13: DSI PERIPH_RESET, ADDRESS_MODE, TX overflow refusal ----
(let ((s (make-tegra-dsi)))
  (tdsi-reset s)
  (tdsi-write s (* 4 #x0A) #x00D43615 +all+)      ; DCS short write SET_ADDRESS_MODE = 0xD4
  (tdsi-write s (* 4 #x13) 2 +all+)
  (w10-check "dsi GET_ADDRESS_MODE returns 0xD4" (w10-dsi-read-dcs s #x0B) #xD4)
  (tdsi-write s (* 4 #x0F) #x80 +all+)            ; PERIPH_RESET
  (w10-check "dsi PERIPH_RESET self-clears and resets DCS addr_mode + pixfmt"
             (list (logbitp 7 (tdsi-read s (* 4 #x0F))) (w10-dsi-read-dcs s #x0B) (w10-dsi-read-dcs s #x0C))
             '(nil 0 #x77))
  (dotimes (i 65) (tdsi-write s (* 4 #x0A) i +all+))
  (w10-check "dsi TX FIFO overflow (>64 words) triggers dev-refuse"
             (/= (dev-refused s) 0) t))

;;; ---- 8. Wave 13: GPIO/SDMMC/XUSB bounds + GM20B BOOT_42/FECS + SPI FIFO_STATUS ----
(let ((g (make-tegra-gpio))
      (sd (make-tegra-sdmmc))
      (xu (make-tegra-xusb))
      (sp (make-tegra-spi)))
  (tgpio-reset g)
  (tgpio-write g #xB0 #xFF5A +all+)
  (tgpio-write g #x800 #xDEAD +all+)
  (w10-check "gpio DB_CTRL masked write + >=0x800 bounds guard"
             (list (tgpio-read g #xB0) (tgpio-read g #x800)) '(#x5A 0))
  (tsdmmc-reset sd)
  (tsdmmc-write sd #x200 #x1234 +all+)
  (w10-check "sdmmc >=0x200 bounds guard + reset clears IRQ"
             (list (tsdmmc-read sd #x200) (dev-irq sd)) '(0 0))
  (txusb-reset xu)
  (txusb-write xu 6 #x58 #xFFFF +all+)
  (txusb-write xu 10 0 #x1234 +all+)
  (w10-check "xusb EP_RELOAD reads 0 + out-of-range block returns 0"
             (list (txusb-read xu 6 #x58) (txusb-read xu 10 0) (txusb-read xu 0 #x1000))
             '(0 0 0))
  (tspi-reset sp)
  (tspi-write sp #x20 #x20000000 +all+)
  (tspi-write sp #x24 0 +all+)
  (tspi-write sp #x108 #xAA +all+)
  (tspi-write sp #x00 #xC0401807 +all+)
  (let ((fs-after (tspi-read sp #x14)))
    (tspi-write sp #x14 #xC0000000 +all+)
    (w10-check "spi tspi-end latches FRAME_END/CS_INACTIVE in FIFO_STATUS and W1C clears"
               (list (logand fs-after #xC0000000) (logand (tspi-read sp #x14) #xC0000000))
               '(#xC0000000 0))))
(tgm20b-write #x409100 2 +all+)
(w10-check "gm20b BOOT_42 + INTR_READ_0 + FECS CPUCTL"
           (list (tgm20b-read #xA8) (tgm20b-read #x110) (tgm20b-read #x409100) (tgm20b-read #x409130))
           '(#x12B000A1 0 #x10 #x10))

;;; ---- 9. Wave 13: SE AES-CMAC HASH_ENABLE + decrypt refusal + SHA MSG_LEFT ----
(host-wmem-reserve 39)
(let ((se (make-tegra-se)))
  (tse-reset se)
  ;; Negative: HASH_ENABLE + decrypt (ENC=0) must fail
  (tse-write se #x14 #x00000104 +all+)             ; DEC_ALG=AES (1), DST=HASH_REG (1)
  (tse-write se #x304 #x00000001 +all+)            ; HASH_ENABLE=1, ENC=0
  (tse-write se #x08 1 +all+)
  (w10-check "se AES HASH_ENABLE decrypt refused with ERR_STATUS"
             (list (logbitp 2 (tse-read se #x804)) (/= (dev-refused se) 0)) '(t t))
  ;; Positive: AES-128 CMAC 2 zero blocks -> HASH_RESULT_0..3 (#x30..#x3C)
  (tse-reset se)
  (tse-write se #x14 #x00001004 +all+)             ; ENC_ALG=AES (1), AES_128 (0), DST=HASH_REG (1)
  (tse-write se #x304 #x01000105 +all+)            ; ENC=1, VCT=2 (last AES out), XOR=2 (before), HASH_ENABLE=1
  (tse-write se #x318 1 +all+)                     ; 2 blocks (LAST_BLOCK = 1)
  (tse-write se #x08 1 +all+)
  (w10-check "se AES-128 HASH_ENABLE writes final block to HASH_REG and raises INT_STATUS"
             (list (logand (tse-read se #x10) #x1A) (/= (tse-read se #x30) 0))
             '(#x1A t))
  ;; Positive: SHA-256 final zero-byte message clears SE_SHA_MSG_LEFT (#x214..#x218)
  (tse-reset se)
  (tse-write se #x14 #x05003000 +all+)             ; SHA-256, ENC_ALG=3
  (tse-write se #x200 1 +all+)
  (tse-write se #x204 0 +all+)
  (tse-write se #x214 0 +all+)
  (tse-write se #x08 1 +all+)
  (w10-check "se SHA-256 final clears SE_SHA_MSG_LEFT and produces NIST empty SHA-256 word 0"
             (list (tse-read se #x214) (tse-read se #x218) (tse-read se #x30))
             '(0 0 #xE3B0C442)))

;;; ---- 10. Wave 14: GPIO MSK_INT_*, APBDMA CSR.HOLD, DFLL bounds ----
(let ((g (make-tegra-gpio))
      (a (make-tegra-apbdma))
      (d (make-tegra-dfll)))
  (tgpio-reset g)
  (tgpio-write g #x60 #x010205 +all+)
  (tgpio-write g #xE0 #x0302 +all+)
  (w10-check "gpio MSK_INT_LVL updates masked lvl bits and preserves EDGE/DELTA without refuse"
             (list (tgpio-read g #x60) (tgpio-read g #xE0) (dev-refused g))
             '(#x010206 #x06 0))
  (tgpio-reset g)
  (tgpio-write g #x00 #x03 +all+)
  (tgpio-write g #x60 #x03 +all+)
  (tgpio-write g #x50 #x03 +all+)
  (tgpio-drive g 0 3 1)
  (tgpio-drive g 0 3 0)
  (let ((latched (tgpio-read g #x40)))
    (tgpio-write g #xC0 #x0101 +all+)
    (let ((after-clr0 (tgpio-read g #x40)))
      (tgpio-write g #xC0 #x0404 +all+)
      (w10-check "gpio MSK_INT_STA W1C clears selected latched bit and never sets bits"
                 (list latched after-clr0 (tgpio-read g #x40))
                 '(#x03 #x02 #x02))))
  (tapb-reset a)
  (tapb-write a #x00 #x80000000 +all+)
  (tapb-write a #x1010 #x80001000 +all+)
  (tapb-write a #x1020 12 +all+)
  (tapb-write a #x1000 #xA8000000 +all+)
  (tapb-moved a 0 4)
  (tapb-write a #x1050 #x80001000 +all+)
  (tapb-write a #x1060 12 +all+)
  (tapb-write a #x1040 #x88000000 +all+)
  (tapb-moved a 1 4)
  (w10-check "apbdma CSR.HOLD holds AHB_PTR without refuse while non-HOLD advances"
             (list (tapb-ahb a 0) (tapb-ahb a 1) (dev-refused a))
             '(#x80001000 #x80001004 0))
  (tdfll-reset d)
  (tdfll-write d #x200 #x12345678 +all+ 0)
  (w10-check "dfll <0x400 register read/write leaves dev-refused clear"
             (list (tdfll-read d #x200 0) (dev-refused d))
             '(#x12345678 0))
  (tdfll-write d #x400 #xDEAD +all+ 0)
  (tdfll-write d #x404 #xBEEF +all+ 0)
  (w10-check "dfll >=0x400 write/read refused by name and reads 0"
             (list (tdfll-read d #x400 0) (tdfll-read d #x404 0) (dev-refused d))
             '(0 0 3)))

;;; ---- 11. Wave 15: BM92T36 power-on ALERT_STATUS, read-clear, SYS_RESET ----
(let ((b (make-i2c-bus)))
  (i2c-attach b #x18 +bm92t36+)
  (let* ((idx (i2c-find b #x18))
         (at-reset (i2c-reg16 b idx #x02)))
    (i2c-start b #x18 0) (i2c-put b #x02)
    (i2c-start b #x18 1)
    (let* ((lo (i2c-get b)) (hi (i2c-get b))
           (val (logior lo (ash hi 8))))
      (i2c-stop b)
      (let ((after-read (i2c-reg16 b idx #x02)))
        (i2c-start b #x18 0) (i2c-put b #x05) (i2c-put b #x0D) (i2c-put b #x0D) (i2c-stop b)
        (w10-check "bm92t36 power-on alert 0008h clears on read and SYS_RESET sets 000Ch"
                   (list at-reset val after-read (i2c-reg16 b idx #x02))
                   '(#x0008 #x0008 0 #x000C))))))

(when (/= *w10-tegra-fails* 0)
  (error "w10_tegra failed: ~D checks failed" *w10-tegra-fails*))
