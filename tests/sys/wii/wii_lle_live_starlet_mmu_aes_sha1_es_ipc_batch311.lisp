;;;; wii_lle_live_starlet_mmu_aes_sha1_es_ipc_batch311.lisp - Wii LLE Batch 311:
;;;; Live Starlet ARM926EJ-S CP15 MMU + Hollywood AES-128-CBC (0D020000h) +
;;;; SHA-1 (0D030000h) DMA engines + 4-round Broadway /dev/es IPC.
;;;;   1. Identity-maps MEM1, Hollywood MMIO+SRAM (0D000000h..0DF00000h), MEM2,
;;;;      high vectors, and non-identity alias VA 20000000h -> PA 13E00000h.
;;;;   2. Writes FIPS-197 16-byte plaintext via VA 20000000h, reads back from PA 13E00000h.
;;;;   3. Runs live Hollywood AES-128-CBC encrypt (13E00000h -> 13E00100h, 16B) and
;;;;      decrypt (13E00100h -> 13E00200h, 16B), verifying bit-exact plaintext recovery.
;;;;   4. Runs live Hollywood SHA-1 DMA over the 64-byte ciphertext buffer (13E00100h)
;;;;      and records all 5 digest words H0..H4.
;;;;   5. Releases HW_RESETS before unlocking HW_AHBPROT, serves 4-round /dev/es IPC
;;;;      sharing (ct0, sha0, dec0, dec_ok) with Broadway PPC32.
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
;;;     +10h: verify       (BE, 600D0311h pass / DEAD0311h fail)
;;;   00005000h..0000509Fh: Starlet telemetry block (LE)
;;;     +00h: ios_boot      (B0070311h)   +38h: aes_dec_irq   (00000004h)
;;;     +04h: rst_post      (FFFFFFFFh)   +3Ch: sha_irq       (00000008h)
;;;     +08h: ahbprot_pre   (00000000h)   +40h..+4Ch: pt[0..3]
;;;     +0Ch: ahbprot_post  (FFFFFFFFh)   +50h..+5Ch: ct[0..3]
;;;     +10h: open_count    (1)           +60h..+6Ch: dec[0..3]
;;;     +14h: ioctl_count   (2)           +70h..+80h: sha_h[0..4]
;;;     +18h: close_count   (1)           +84h: dec_ok        (1)
;;;     +1Ch: fd_open       (0)
;;;     +20h: last_cmd      (2)
;;;     +24h: sctlr_saved   (00002079h)
;;;     +28h: ttbr0_saved   (13F00000h)
;;;     +2Ch: dacr_saved    (00000001h)
;;;     +30h: ack_token     (5A5A0311h)
;;;     +34h: aes_enc_irq   (00000004h)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006403h: Broadway input buffer
;;;   00006480h..0000648Bh: Starlet ACK output buffer (LE)
;;;     Round 2 out: [5A5A0311h, ct0 (1D842539h), sha0 (9F955DF3h)]
;;;     Round 3 out: [5A5A0311h, dec0 (A8F64332h), dec_ok (1)]
;;;   MEM2 crypto buffers: 13E00000h (PT, 16B), 13E00100h (CT, 64B), 13E00200h (DEC, 16B)
;;;   MEM2 page table:     13F00000h (L1, 16 KiB)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h..50FFh), IPC/IO buffers (6000h..64FFh),
;; MEM2 crypto buffers (13E00000h..13E0023Fh), and L1 table (13F00000h..13F03FFFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x13E00000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x13E00100 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x13E00200 (ash i 2)) 0))
(dotimes (i 4096)
  (sys.gc::gc-write32 (+ #x13F00000 (ash i 2)) 0))

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA0000BE) ; Reset -> main (300h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq  (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS /dev/es IRQ handler @ SRAM 080h (78 words).
;;    Preserves R10 = 0D800000h. Serves 4 rounds (OPEN "ES00", IOCTL, IOCTL, CLOSE) with MMU ON.
(let ((irq-words
       '(#xE59FA11C #xE59F711C #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000D #xE3510002 #x0A00002A #xEA000034 #xE598200C #xE59F30F0 #xE1520003 #x1A000030
         #xE3A02008 #xE5882004 #xE587201C #xE5972010 #xE2822001 #xE5872010 #xEA00002B #xE5982008
         #xE3520008 #x1A000026 #xE598200C #xE59F30BC #xE1520003 #x1A000022 #xE5985018 #xE5972014
         #xE3520000 #x1A000007 #xE5979050 #xE597C070 #xE59FB09C #xE585B000 #xE5859004 #xE585C008
         #xE587B030 #xEA000005 #xE5979060 #xE597C084 #xE59FB07C #xE585B000 #xE5859004 #xE585C008
         #xE3A02000 #xE5882004 #xE5972014 #xE2822001 #xE5872014 #xEA00000C #xE5982008 #xE597301C
         #xE1520003 #x1A000006 #xE3A02000 #xE587201C #xE5882004 #xE5972018 #xE2822001 #xE5872018
         #xEA000001 #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038
         #xE25EF004 #x0D800000 #x00005000 #x45533030 #x00006011 #x5A5A0311))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 300h (206 words).
(let ((main-words
       '(#xE59FA2B0 #xE59F72B0 #xE59F12B0 #xE5871000 #xE59F02AC #xE59F12AC #xE3A03000 #xE7801103
         #xE2811601 #xE2833001 #xE3530018 #x1AFFFFFA #xE59F1294 #xE3A030D0 #xE7801103 #xE2811601
         #xE2833001 #xE35300E0 #x1AFFFFFA #xE59F127C #xE3A03C01 #xE7801103 #xE2811601 #xE2833001
         #xE3530D05 #x1AFFFFFA #xE59F2264 #xE59F3264 #xE7802003 #xE59F2260 #xE5802800 #xEE020F10
         #xE5870028 #xE3A02001 #xEE032F10 #xE587202C #xE3A02000 #xEE082F17 #xEE112F10 #xE3822001
         #xEE012F10 #xEE112F10 #xE5872024 #xE59F422C #xE59F522C #xE59F122C #xE5841000 #xE59F1228
         #xE5841004 #xE59F1224 #xE5841008 #xE59F1220 #xE584100C #xE5951000 #xE5871040 #xE5951004
         #xE5871044 #xE5951008 #xE5871048 #xE595100C #xE587104C #xE59F41FC #xE59F11FC #xE584100C
         #xE59F11F8 #xE584100C #xE59F11F4 #xE584100C #xE59F11F0 #xE584100C #xE3A01000 #xE5841010
         #xE5841010 #xE5841010 #xE5841010 #xE59F51B0 #xE59F61D4 #xE5845004 #xE5846008 #xE59F11CC
         #xE5841000 #xE59A1038 #xE5871034 #xE3A01004 #xE58A1038 #xE5961000 #xE5871050 #xE5961004
         #xE5871054 #xE5961008 #xE5871058 #xE596100C #xE587105C #xE3A01000 #xE5841010 #xE5841010
         #xE5841010 #xE5841010 #xE59F8184 #xE5846004 #xE5848008 #xE59F117C #xE5841000 #xE59A1038
         #xE5871038 #xE3A01004 #xE58A1038 #xE3A09001 #xE5981000 #xE5871060 #xE5972040 #xE1510002
         #x13A09000 #xE5981004 #xE5871064 #xE5972044 #xE1510002 #x13A09000 #xE5981008 #xE5871068
         #xE5972048 #xE1510002 #x13A09000 #xE598100C #xE587106C #xE597204C #xE1510002 #x13A09000
         #xE5879084 #xE59F4110 #xE59F1110 #xE5841008 #xE59F110C #xE584100C #xE59F1108 #xE5841010
         #xE59F1104 #xE5841014 #xE59F1100 #xE5841018 #xE5846004 #xE59F10F8 #xE5841000 #xE59A1038
         #xE587103C #xE3A01008 #xE58A1038 #xE5941008 #xE5871070 #xE594100C #xE5871074 #xE5941010
         #xE5871078 #xE5941014 #xE587107C #xE5941018 #xE5871080 #xE3A02010 #xE58A200C #xE3A02101
         #xE58A203C #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008
         #xE3E02000 #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000
         #xB0070311 #x13F00000 #x00000C02 #x0D000C02 #x10000C02 #xFFF00C02 #x00003FFC #x13E00C02
         #x20000000 #x13E00000 #xA8F64332 #x8D305A88 #xA2983131 #x340737E0 #x0D020000 #x2B7E1516
         #x28AED2A6 #xABF71588 #x09CF4F3C #x13E00100 #xD0000000 #x13E00200 #xD8000000 #x0D030000
         #x67452301 #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0 #xC0000000))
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

         ;; === Round 1: IOS_OPEN "/dev/es" (45533030h) @ 6000h ===
         (li 6 1) (li 8 #x00) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x08) (stwbrx 6 16 8)
         (lis 6 #x4553) (ori 6 6 #x3030) (li 8 #x0C) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (lis 6 #x0000) (ori 6 6 #x6000) (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r1
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r1)
         (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 8) (bne fail)

         ;; === Round 2: IOS_IOCTL (fd=8, ioctl=6011h) @ 6040h ===
         ;; Starlet returns [5A5A0311h, ct0 (1D842539h), sha0 (9F955DF3h)].
         (li 6 6) (li 8 #x40) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x44) (stwbrx 6 16 8)
         (li 6 8) (li 8 #x48) (stwbrx 6 16 8)
         (li 6 #x6011) (li 8 #x4C) (stwbrx 6 16 8)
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
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0311) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (lis 9 #x1D84) (ori 9 9 #x2539) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (lis 9 #x9F95) (ori 9 9 #x5DF3) (cmpw 7 9) (bne fail)

         ;; === Round 3: IOS_IOCTL (fd=8, ioctl=6011h) @ 6080h ===
         ;; Starlet returns [5A5A0311h, dec0 (A8F64332h), dec_ok (1)].
         (li 6 6) (li 8 #x80) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x84) (stwbrx 6 16 8)
         (li 6 8) (li 8 #x88) (stwbrx 6 16 8)
         (li 6 #x6011) (li 8 #x8C) (stwbrx 6 16 8)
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
         (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0311) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (lis 9 #xA8F6) (ori 9 9 #x4332) (cmpw 7 9) (bne fail)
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

         ;; Verify Starlet crypto & MMU telemetry
         (li 8 #x24) (lwbrx 7 20 8) (li 9 #x2079) (cmpw 7 9) (bne fail)
         (li 8 #x28) (lwbrx 7 20 8) (lis 9 #x13F0) (cmpw 7 9) (bne fail)
         (li 8 #x2C) (lwbrx 7 20 8) (li 9 #x0001) (cmpw 7 9) (bne fail)
         (li 8 #x34) (lwbrx 7 20 8) (li 9 #x0004) (cmpw 7 9) (bne fail)
         (li 8 #x38) (lwbrx 7 20 8) (li 9 #x0004) (cmpw 7 9) (bne fail)
         (li 8 #x3C) (lwbrx 7 20 8) (li 9 #x0008) (cmpw 7 9) (bne fail)
         (li 8 #x84) (lwbrx 7 20 8) (li 9 #x0001) (cmpw 7 9) (bne fail)

         (lis 9 #x600D) (ori 9 9 #x0311)
         (stw 9 #x10 15)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0311)
         (stw 9 #x10 15)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Start Broadway PC at 80010000h (held in reset until Starlet finishes MMU + crypto bring-up).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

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
  (format t "aes-pt: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (mem1-read32-le #x00005040)
          (mem1-read32-le #x00005044)
          (mem1-read32-le #x00005048)
          (mem1-read32-le #x0000504C))
  (format t "aes-ct: ~8,'0X ~8,'0X ~8,'0X ~8,'0X enc-irq ~8,'0X~%"
          (mem1-read32-le #x00005050)
          (mem1-read32-le #x00005054)
          (mem1-read32-le #x00005058)
          (mem1-read32-le #x0000505C)
          (mem1-read32-le #x00005034))
  (format t "aes-dec: ~8,'0X ~8,'0X ~8,'0X ~8,'0X dec-irq ~8,'0X ok ~D~%"
          (mem1-read32-le #x00005060)
          (mem1-read32-le #x00005064)
          (mem1-read32-le #x00005068)
          (mem1-read32-le #x0000506C)
          (mem1-read32-le #x00005038)
          (mem1-read32-le #x00005084))
  (format t "sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X sha-irq ~8,'0X~%"
          (mem1-read32-le #x00005070)
          (mem1-read32-le #x00005074)
          (mem1-read32-le #x00005078)
          (mem1-read32-le #x0000507C)
          (mem1-read32-le #x00005080)
          (mem1-read32-le #x0000503C))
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
