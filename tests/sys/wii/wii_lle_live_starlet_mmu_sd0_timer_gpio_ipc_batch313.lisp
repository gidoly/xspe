;;;; wii_lle_live_starlet_mmu_sd0_timer_gpio_ipc_batch313.lisp - Wii LLE Batch 313:
;;;; Live Starlet ARM926EJ-S CP15 MMU + Hollywood HW_TIMER/HW_ALARM (0D800010h/0D800014h) +
;;;; GPIO/GPIOB (0D8000C0h..0D8000FCh) + SD0 SDHCI (0D070000h) + 4-round Broadway /dev/sdio/slot0 IPC.
;;;;   1. Identity-maps MEM1, Hollywood MMIO+SRAM (0D000000h..0DF00000h), MEM2,
;;;;      high vectors, and non-identity alias VA 20000000h -> PA 13E00000h.
;;;;   2. Arms HW_ALARM = HW_TIMER + 2, waits for monotonic HW_TIMER advance and
;;;;      +hw-irq-timer+ (00000001h) latch in HW_ARMIRQFLAG, then W1Cs it on ARM.
;;;;   3. Configures HW_GPIO_DIR/OUT and HW_GPIOB_DIR/OUT, verifying masked loopback
;;;;      with externally driven input pins (0000035Ah / 00000C3Ch).
;;;;   4. Exercises SD0 SDHCI (0D070000h): capabilities, clock stable, CMD8 R7 echo,
;;;;      512-byte SDMA write/read of block 2 (seeded via VA 20000000h -> PA 13E00000h),
;;;;      +hw-irq-sd0+ (00000080h) latch & clear via INT_STATUS W1C, and 128-word verify.
;;;;   5. Releases HW_RESETS before unlocking HW_AHBPROT, serves 4-round /dev/sdio/slot0
;;;;      IPC sharing (timer_delta, gpio_val, sd0_rd0, ok_flag) with Broadway PPC32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem1-read32-le (pa)
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (+ pa 1)) 8)
          (ash (sys.gc::gc-read8 (+ pa 2)) 16)
          (ash (sys.gc::gc-read8 (+ pa 3)) 24)))

;;; Shared MEM1 / MEM2 layout (Broadway EA = PA | 80000000h for MEM1):
;;;   00004000h: IPC mailbox & verify
;;;     +00h: reply_ptr    (LE, #x60C0)
;;;     +04h: ipc_done     (LE)
;;;     +08h: round_count  (LE -> 4)
;;;     +10h: verify       (BE, 600D0313h pass / DEAD0313h fail)
;;;   00005000h..00005067h: Starlet telemetry block (LE)
;;;     +00h: ios_boot      (B0070313h)   +34h: timer_delta   (00000002h)
;;;     +04h: rst_post      (FFFFFFFFh)   +38h: timer_irq     (00000001h)
;;;     +08h: ahbprot_pre   (00000000h)   +3Ch: alarm_val     (00000102h)
;;;     +0Ch: ahbprot_post  (FFFFFFFFh)   +40h: gpio_dir      (000000FFh)
;;;     +10h: open_count    (1)           +44h: gpio_val      (0000035Ah)
;;;     +14h: ioctl_count   (2)           +48h: gpiob_val     (00000C3Ch)
;;;     +18h: close_count   (1)           +4Ch: sd0_caps      (010032B2h)
;;;     +1Ch: fd_open       (0)           +50h: sd0_clk       (00000003h)
;;;     +20h: last_cmd      (2)           +54h: sd0_r7        (000001AAh)
;;;     +24h: sctlr_saved   (00002079h)   +58h: sd0_rd0       (C0DE0313h)
;;;     +28h: ttbr0_saved   (13F00000h)   +5Ch: sd0_rd1       (0000035Ah)
;;;     +2Ch: dacr_saved    (00000001h)   +60h: sd0_irq       (00000080h)
;;;     +30h: ack_token     (5A5A0313h)   +64h: ok_flag       (1)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006403h: Broadway input buffer
;;;   00006480h..0000648Bh: Starlet ACK output buffer (LE)
;;;     Round 2 out: [5A5A0313h, timer_delta (00000002h), gpio_val (0000035Ah)]
;;;     Round 3 out: [5A5A0313h, sd0_rd0 (C0DE0313h), ok_flag (1)]
;;;   MEM2 SD0 buffers:  13E00000h (src sector, 512B), 13E01000h (readback sector, 512B)
;;;   MEM2 page table:   13F00000h (L1, 16 KiB)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h..50FFh), IPC/IO buffers (6000h..64FFh),
;; and L1 table (13F00000h..13F03FFFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 4096)
  (sys.gc::gc-write32 (+ #x13F00000 (ash i 2)) 0))

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; Seed HW_TIMER to 00000100h and drive external GPIO/GPIOB input pins.
(setq sys.gc::*now* 0)
(sys.gc::hw-write32 #x010 #x00000100)
(sys.gc::hw-gpio-drive #x300 #x300)
(sys.gc::hw-gpiob-drive #xC00 #xC00)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA0000BE) ; Reset -> main (300h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq  (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS /dev/sdio/slot0 IRQ handler @ SRAM 080h (78 words).
;;    Preserves R10 = 0D800000h. Serves 4 rounds (OPEN "SD00", IOCTL, IOCTL, CLOSE) with MMU ON.
(let ((irq-words
       '(#xE59FA11C #xE59F711C #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000D #xE3510002 #x0A00002A #xEA000034 #xE598200C #xE59F30F0 #xE1520003 #x1A000030
         #xE3A02008 #xE5882004 #xE587201C #xE5972010 #xE2822001 #xE5872010 #xEA00002B #xE5982008
         #xE3520008 #x1A000026 #xE598200C #xE59F30BC #xE1520003 #x1A000022 #xE5985018 #xE5972014
         #xE3520000 #x1A000007 #xE5979034 #xE597C044 #xE59FB09C #xE585B000 #xE5859004 #xE585C008
         #xE587B030 #xEA000005 #xE5979058 #xE597C064 #xE59FB07C #xE585B000 #xE5859004 #xE585C008
         #xE3A02000 #xE5882004 #xE5972014 #xE2822001 #xE5872014 #xEA00000C #xE5982008 #xE597301C
         #xE1520003 #x1A000006 #xE3A02000 #xE587201C #xE5882004 #xE5972018 #xE2822001 #xE5872018
         #xEA000001 #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038
         #xE25EF004 #x0D800000 #x00005000 #x53443030 #x00006013 #x5A5A0313))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 300h (190 words).
(let ((main-words
       '(#xE59FA294 #xE59F7294 #xE59F1294 #xE5871000 #xE59F0290 #xE59F1290 #xE3A03000 #xE7801103
         #xE2811601 #xE2833001 #xE3530018 #x1AFFFFFA #xE59F1278 #xE3A030D0 #xE7801103 #xE2811601
         #xE2833001 #xE35300E0 #x1AFFFFFA #xE59F1260 #xE59F3260 #xE59F4260 #xE7801103 #xE2811601
         #xE2833001 #xE1530004 #x1AFFFFFA #xE59F224C #xE59F324C #xE7802003 #xE59F2248 #xE5802800
         #xEE020F10 #xE5870028 #xE3A02001 #xEE032F10 #xE587202C #xE3A02000 #xEE082F17 #xEE112F10
         #xE3822001 #xEE012F10 #xEE112F10 #xE5872024 #xE59A4010 #xE2845002 #xE58A5014 #xE587503C
         #xE3A010FF #xE58A10E4 #xE59A10E4 #xE5871040 #xE3A0105A #xE58A10E0 #xE59A50E8 #xE5875044
         #xE3A010FF #xE58A10C4 #xE3A0103C #xE58A10C0 #xE59A60C8 #xE5876048 #xE59F81CC #xE5981040
         #xE587104C #xE3A01001 #xE588102C #xE598102C #xE5871050 #xE3A01003 #xE5881034 #xE5881038
         #xE59F11A8 #xE5881008 #xE59F11A4 #xE588100C #xE5981010 #xE5871054 #xE3A01003 #xE5881030
         #xE59F9190 #xE59F1190 #xE5891000 #xE5895004 #xE5896008 #xE59F2184 #xE3A03003 #xE7892103
         #xE2822001 #xE2833001 #xE3530080 #x1AFFFFFA #xE59F116C #xE5881000 #xE59F1168 #xE5881004
         #xE3A01002 #xE5881008 #xE59F115C #xE588100C #xE59A1038 #xE2011080 #xE5871060 #xE3A01003
         #xE5881030 #xE59FB144 #xE3A02000 #xE3A03000 #xE78B2103 #xE2833001 #xE3530080 #x1AFFFFFB
         #xE588B000 #xE59F111C #xE5881004 #xE3A01002 #xE5881008 #xE59F1118 #xE588100C #xE3A01003
         #xE5881030 #xE59B1000 #xE5871058 #xE59B1004 #xE587105C #xE3A0C000 #xE3A03000 #xE7991103
         #xE79B2103 #xE1510002 #x128CC001 #xE2833001 #xE3530080 #x1AFFFFF8 #xE59A1010 #xE0412004
         #xE3520002 #x3AFFFFFB #xE5872034 #xE59A1038 #xE2011001 #xE5871038 #xE3A02001 #xE58A2038
         #xE3A03000 #xE35C0000 #x1A000001 #xE3510001 #x03A03001 #xE5873064 #xE3A02010 #xE58A200C
         #xE3A02101 #xE58A203C #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064
         #xE5873008 #xE3E02000 #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000
         #x00005000 #xB0070313 #x13F00000 #x00000C02 #x0D000C02 #x10000C02 #x00000100 #x00000140
         #xFFF00C02 #x00003FFC #x13E00C02 #x0D070000 #x000001AA #x08020000 #x20000000 #xC0DE0313
         #x31300003 #x13E00000 #x00010200 #x18200001 #x13E01000 #x11200011))
      (off #x300))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Install Broadway real-mode External IRQ (#x500) handler (MSR[DR]=0, PA 00004000h).
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG = reply struct PA
    (lis 12 #x0000) (ori 12 12 #x4000)   ; physical PA 00004000h (MSR[DR]=0)
    (li 8 #x00) (stwbrx 11 12 8)         ; mailbox.reply_ptr = reply_ptr (LE)
    (li 8 #x08) (lwbrx 9 12 8)           ; mailbox.round_count++
    (addi 9 9 1)
    (stwbrx 9 12 8)
    (li 9 1)
    (li 8 #x04) (stwbrx 9 12 8)          ; mailbox.ipc_done = 1 (LE)
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 5. Broadway main at physical 00010000h (EA 80010000h).
(let ((prog
       '((mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
         (lis 15 #x8000) (ori 15 15 #x4000)     ; r15 = mailbox (80004000h)
         (lis 16 #x8000) (ori 16 16 #x6000)     ; r16 = ipc_base (80006000h)
         (lis 17 #x8000) (ori 17 17 #x6400)     ; r17 = in_buf (80006400h)
         (lis 19 #x8000) (ori 19 19 #x6480)     ; r19 = out_buf (80006480h)
         (lis 20 #x8000) (ori 20 20 #x5000)     ; r20 = starlet telem (80005000h)
         ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)
         (li 4 #x4000) (stw 4 4 3)
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)

         ;; === Round 1: IOS_OPEN "/dev/sdio/slot0" (53443030h) @ 6000h ===
         (li 6 1) (li 8 #x00) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x08) (stwbrx 6 16 8)
         (lis 6 #x5344) (ori 6 6 #x3030) (li 8 #x0C) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (lis 6 #x0000) (ori 6 6 #x6000) (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r1
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r1)
         (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 8) (bne fail)

         ;; === Round 2: IOS_IOCTL (fd=8, ioctl=6013h) @ 6040h ===
         ;; Starlet returns [5A5A0313h, timer_delta (00000002h), gpio_val (0000035Ah)].
         (li 6 6) (li 8 #x40) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x44) (stwbrx 6 16 8)
         (li 6 8) (li 8 #x48) (stwbrx 6 16 8)
         (li 6 #x6013) (li 8 #x4C) (stwbrx 6 16 8)
         (lis 6 #x0000) (ori 6 6 #x6400) (li 8 #x50) (stwbrx 6 16 8)
         (li 6 4) (li 8 #x54) (stwbrx 6 16 8)
         (lis 6 #x0000) (ori 6 6 #x6480) (li 8 #x58) (stwbrx 6 16 8)
         (li 6 12) (li 8 #x5C) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (lis 6 #x0000) (ori 6 6 #x6040) (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r2
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r2)
         (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
         (li 8 #x44) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0313) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (li 9 2) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (li 9 #x035A) (cmpw 7 9) (bne fail)

         ;; === Round 3: IOS_IOCTL (fd=8, ioctl=6013h) @ 6080h ===
         ;; Starlet returns [5A5A0313h, sd0_rd0 (C0DE0313h), ok_flag (1)].
         (li 6 6) (li 8 #x80) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x84) (stwbrx 6 16 8)
         (li 6 8) (li 8 #x88) (stwbrx 6 16 8)
         (li 6 #x6013) (li 8 #x8C) (stwbrx 6 16 8)
         (lis 6 #x0000) (ori 6 6 #x6400) (li 8 #x90) (stwbrx 6 16 8)
         (li 6 4) (li 8 #x94) (stwbrx 6 16 8)
         (lis 6 #x0000) (ori 6 6 #x6480) (li 8 #x98) (stwbrx 6 16 8)
         (li 6 12) (li 8 #x9C) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (lis 6 #x0000) (ori 6 6 #x6080) (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r3
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r3)
         (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
         (li 8 #x84) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0313) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (lis 9 #xC0DE) (ori 9 9 #x0313) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (li 9 1) (cmpw 7 9) (bne fail)

         ;; === Round 4: IOS_CLOSE (fd=8) @ 60C0h ===
         (li 6 2) (li 8 #xC0) (stwbrx 6 16 8)
         (li 6 0) (li 8 #xC4) (stwbrx 6 16 8)
         (li 6 8) (li 8 #xC8) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (lis 6 #x0000) (ori 6 6 #x60C0) (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r4
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r4)
         (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
         (li 8 #xC4) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)

         ;; Verify Starlet MMU, Timer, GPIO, and SD0 telemetry
         (li 8 #x24) (lwbrx 7 20 8) (li 9 #x2079) (cmpw 7 9) (bne fail)
         (li 8 #x28) (lwbrx 7 20 8) (lis 9 #x13F0) (cmpw 7 9) (bne fail)
         (li 8 #x2C) (lwbrx 7 20 8) (li 9 #x0001) (cmpw 7 9) (bne fail)
         (li 8 #x34) (lwbrx 7 20 8) (li 9 2) (cmpw 7 9) (bne fail)
         (li 8 #x38) (lwbrx 7 20 8) (li 9 1) (cmpw 7 9) (bne fail)
         (li 8 #x44) (lwbrx 7 20 8) (li 9 #x035A) (cmpw 7 9) (bne fail)
         (li 8 #x48) (lwbrx 7 20 8) (li 9 #x0C3C) (cmpw 7 9) (bne fail)
         (li 8 #x4C) (lwbrx 7 20 8) (lis 9 #x0100) (ori 9 9 #x32B2) (cmpw 7 9) (bne fail)
         (li 8 #x50) (lwbrx 7 20 8) (li 9 3) (cmpw 7 9) (bne fail)
         (li 8 #x54) (lwbrx 7 20 8) (li 9 #x01AA) (cmpw 7 9) (bne fail)
         (li 8 #x60) (lwbrx 7 20 8) (li 9 #x0080) (cmpw 7 9) (bne fail)
         (li 8 #x64) (lwbrx 7 20 8) (li 9 1) (cmpw 7 9) (bne fail)

         (lis 9 #x600D) (ori 9 9 #x0313)
         (stw 9 #x10 15)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0313)
         (stw 9 #x10 15)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Start Broadway PC at 80010000h (held in reset until Starlet finishes MMU + Timer + GPIO + SD0 bring-up).
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 8192 4)

(let ((sctlr (mem1-read32-le #x00005024)))
  (format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
          (mem1-read32-le #x00005000)
          (mem1-read32-le #x00005004)
          (mem1-read32-le #x00005008)
          (mem1-read32-le #x0000500C))
  (format t "mmu-cfg: ttbr0 ~8,'0X dacr ~8,'0X sctlr ~8,'0X sctlr-m ~D sctlr-v ~D l1-200 ~8,'0X mmu-faults ~D~%"
          (mem1-read32-le #x00005028)
          (mem1-read32-le #x0000502C)
          sctlr
          (logand sctlr 1)
          (logand (ash sctlr -13) 1)
          (mem1-read32-le #x13F00800)
          *starlet-mmu-faults*)
  (format t "timer: alarm ~8,'0X delta ~D irq ~8,'0X~%"
          (mem1-read32-le #x0000503C)
          (mem1-read32-le #x00005034)
          (mem1-read32-le #x00005038))
  (format t "gpio: dir ~8,'0X in ~8,'0X gpiob-in ~8,'0X~%"
          (mem1-read32-le #x00005040)
          (mem1-read32-le #x00005044)
          (mem1-read32-le #x00005048))
  (format t "sd0: caps ~8,'0X clk ~8,'0X r7 ~8,'0X rd0 ~8,'0X rd1 ~8,'0X irq ~8,'0X ok ~D~%"
          (mem1-read32-le #x0000504C)
          (mem1-read32-le #x00005050)
          (mem1-read32-le #x00005054)
          (mem1-read32-le #x00005058)
          (mem1-read32-le #x0000505C)
          (mem1-read32-le #x00005060)
          (mem1-read32-le #x00005064))
  (format t "ipc-summary: rounds ~D open ~D ioctl ~D close ~D last ~D reply ~8,'0X fd-open ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
          (mem1-read32-le #x00004008)
          (mem1-read32-le #x00005010)
          (mem1-read32-le #x00005014)
          (mem1-read32-le #x00005018)
          (mem1-read32-le #x00005020)
          (mem1-read32-le #x00004000)
          (mem1-read32-le #x0000501C)
          (sys.gc::gc-read32 #x00004010)
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030))
  (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
