;;;; wii_lle_live_starlet_sdhc_usb_otp_mem2_broadway_ipc_batch241.lisp - Wii LLE Batch 241:
;;;; Live dual-CPU Starlet ARM926EJ-S + Broadway PPC32 MEM2 & Hollywood I/O test:
;;;;   1. Starlet executes live Hollywood I/O into MEM2 (PA 10010000h):
;;;;      - SDHC0 (#x0D070000) CMD17 SDMA 512-byte read (sector 1 -> PA 10010000h..100101FFh)
;;;;      - OTP (#x0D8001EC/#x0D8001F0) words 0..3 -> PA 10010400h..1001040Ch
;;;;      - USB EHCI (#x0D040000) & OHCI0 (#x0D050000) version/caps -> PA 10010410h..1001041Ch
;;;;      - GPIO (#x0D8000C0/#x0D8000C4) HW_GPIOB_DIR/OUT toggle + readback -> PA 10010428h
;;;;      - Releases Broadway via HW_RESETS (#x0D800194 = FFFFFFFFh) and enters WFI.
;;;;   2. Broadway reads Starlet-populated MEM2 via cached DBAT4 alias (EA 90010000h),
;;;;      exchanges Hollywood IPC ping/ACK (A5A50241h) with Starlet's straight-line IRQ handler,
;;;;      reloads base regs after 0x500, verifies every SDHC0/OTP/USB/GPIO word on-CPU,
;;;;      and stamps verify = 600D0241h.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem2-read32-le (pa)
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (+ pa 1)) 8)
          (ash (sys.gc::gc-read8 (+ pa 2)) 16)
          (ash (sys.gc::gc-read8 (+ pa 3)) 24)))

;;; Shared MEM2 layout (PA 10010000h / Broadway cached EA 90010000h via default DBAT4):
;;;   10010000h..100101FFh: 512B SDHC0 CMD17 SDMA buffer (BE: w0=53444800h, w127=5344487Fh)
;;;   10010400h..1001040Ch: OTP words 0..3 (LE from Starlet)
;;;   10010410h: ehci_ver       (LE: 01000010h)
;;;   10010414h: ehci_hcs       (LE: 00001114h)
;;;   10010418h: ohci_rev       (LE: 00000010h)
;;;   1001041Ch: ohci_rha       (LE: 00000002h)
;;;   10010420h: sdhc_int       (LE: 00000003h)
;;;   10010424h: sdhc_irq       (LE: 00000080h)
;;;   10010428h: gpiob_out      (LE: 000000A5h)
;;;   1001042Ch: sdhc_addr_post (LE: 10010200h)
;;;   10010430h: sdhc_caps      (LE: 010032B2h)
;;;   10010434h: sdhc_clk       (LE: 000E0103h)
;;;   10010500h: ipc_ack        (LE: A5A50241h from Starlet IRQ handler)
;;;   10010504h: ipc_done       (LE: 00000001h from Broadway 0x500 IRQ handler)
;;;   10010508h: status_irq     (LE: A5A50241h copied by Broadway 0x500 IRQ handler)
;;;   1001050Ch: verify         (BE: 600D0241h pass / DEAD0241h fail)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed synthetic 512-byte SD sector 1 (offset 200h) with 128 big-endian words (53444800h + i).
(dotimes (i 128)
  (let ((w (+ #x53444800 i))
        (off (+ #x200 (ash i 2))))
    (starlet-sdhc-poke8 0 off       (logand (ash w -24) #xFF))
    (starlet-sdhc-poke8 0 (+ off 1) (logand (ash w -16) #xFF))
    (starlet-sdhc-poke8 0 (+ off 2) (logand (ash w -8) #xFF))
    (starlet-sdhc-poke8 0 (+ off 3) (logand w #xFF))))

;; Seed Hollywood OTP words 0..3.
(starlet-set-otp-word 0 #x11223344)
(starlet-set-otp-word 1 #x55667788)
(starlet-set-otp-word 2 #x99AABBCC)
(starlet-set-otp-word 3 #xDDEEFF00)

;; Clear MEM2 buffers used by this test.
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10010000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x10010400 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x10010500 (ash i 2)) 0))

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet finishes MEM2 I/O.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0B0h),
;;    main Hollywood I/O pipeline + Broadway release (200h..304h), literals (380h..3A0h).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; Straight-line IPC IRQ handler (080h): NO BL so LR_irq is never clobbered.
(starlet-sram-write32 #x080 #xE59FA024) ; 080: LDR R10, =0D800000h (0ACh)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50241h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ipc_ack
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT HW_BASE
(starlet-sram-write32 #x0B0 #xA5A50241) ; 0B0: LIT ipc_ack

;; Main entry (200h..304h): SDHC0 CMD17 SDMA -> OTP -> USB EHCI/OHCI0 -> GPIOB -> release Broadway -> WFI.
(starlet-sram-write32 #x200 #xE59F0178) ; 200: LDR R0, =HW_BASE (380h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59F1170) ; 20C: LDR R1, =MEM2_DATA (384h)
(starlet-sram-write32 #x210 #xE59F4174) ; 210: LDR R4, =SD0_BASE (38Ch)
(starlet-sram-write32 #x214 #xE5946040) ; 214: LDR R6, [R4, #0x40] ; CAPABILITIES
(starlet-sram-write32 #x218 #xE5816030) ; 218: STR R6, [R1, #0x30] ; save sdhc_caps
(starlet-sram-write32 #x21C #xE59F616C) ; 21C: LDR R6, =SD_CLK_EN (390h)
(starlet-sram-write32 #x220 #xE584602C) ; 220: STR R6, [R4, #0x2C] ; CLOCK_CONTROL
(starlet-sram-write32 #x224 #xE594602C) ; 224: LDR R6, [R4, #0x2C] ; readback CLOCK_CONTROL
(starlet-sram-write32 #x228 #xE5816034) ; 228: STR R6, [R1, #0x34] ; save sdhc_clk
(starlet-sram-write32 #x22C #xE3A06003) ; 22C: MOV R6, #0x03 ; CMD_COMPLETE|XFER_COMPLETE
(starlet-sram-write32 #x230 #xE5846034) ; 230: STR R6, [R4, #0x34] ; INT_STATUS_EN
(starlet-sram-write32 #x234 #xE5846038) ; 234: STR R6, [R4, #0x38] ; INT_SIGNAL_EN
(starlet-sram-write32 #x238 #xE59F2148) ; 238: LDR R2, =MEM2_SD_BUF (388h)
(starlet-sram-write32 #x23C #xE5842000) ; 23C: STR R2, [R4, #0x00] ; SDMA_SYSADDR = 10010000h
(starlet-sram-write32 #x240 #xE59F614C) ; 240: LDR R6, =SD_BLK_1x512 (394h)
(starlet-sram-write32 #x244 #xE5846004) ; 244: STR R6, [R4, #0x04] ; BLOCK_SIZE_CNT = 1x512B
(starlet-sram-write32 #x248 #xE3A06001) ; 248: MOV R6, #1 ; sector 1 (offset 200h)
(starlet-sram-write32 #x24C #xE5846008) ; 24C: STR R6, [R4, #0x08] ; ARGUMENT
(starlet-sram-write32 #x250 #xE59F6140) ; 250: LDR R6, =SD_CMD17 (398h)
(starlet-sram-write32 #x254 #xE584600C) ; 254: STR R6, [R4, #0x0C] ; COMMAND (CMD17 DMA read)
(starlet-sram-write32 #x258 #xE5946000) ; 258: LDR R6, [R4, #0x00] ; SDMA_SYSADDR post-DMA
(starlet-sram-write32 #x25C #xE581602C) ; 25C: STR R6, [R1, #0x2C] ; save sdhc_addr_post
(starlet-sram-write32 #x260 #xE5946030) ; 260: LDR R6, [R4, #0x30] ; INT_STATUS
(starlet-sram-write32 #x264 #xE5816020) ; 264: STR R6, [R1, #0x20] ; save sdhc_int
(starlet-sram-write32 #x268 #xE5906038) ; 268: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x26C #xE5816024) ; 26C: STR R6, [R1, #0x24] ; save sdhc_irq
(starlet-sram-write32 #x270 #xE3A06003) ; 270: MOV R6, #0x03
(starlet-sram-write32 #x274 #xE5846030) ; 274: STR R6, [R4, #0x30] ; W1C SDHC INT_STATUS
(starlet-sram-write32 #x278 #xE3A06080) ; 278: MOV R6, #0x80 ; +hw-irq-sdhc+
(starlet-sram-write32 #x27C #xE5806038) ; 27C: STR R6, [R0, #0x38] ; W1C HW_ARMIRQFLAG.SDHC
(starlet-sram-write32 #x280 #xE3A02000) ; 280: MOV R2, #0 ; OTP index
(starlet-sram-write32 #x284 #xE3826102) ; 284: ORR R6, R2, #0x80000000 ; OTP_READ
(starlet-sram-write32 #x288 #xE58061EC) ; 288: STR R6, [R0, #0x1EC] ; HW_OTP_CMD
(starlet-sram-write32 #x28C #xE59061F0) ; 28C: LDR R6, [R0, #0x1F0] ; HW_OTP_DATA
(starlet-sram-write32 #x290 #xE7816102) ; 290: STR R6, [R1, R2, LSL #2] ; save otp[i]
(starlet-sram-write32 #x294 #xE2822001) ; 294: ADD R2, R2, #1
(starlet-sram-write32 #x298 #xE3520004) ; 298: CMP R2, #4
(starlet-sram-write32 #x29C #xBAFFFFF8) ; 29C: BLT 284h
(starlet-sram-write32 #x2A0 #xE59F40F4) ; 2A0: LDR R4, =EHCI_BASE (39Ch)
(starlet-sram-write32 #x2A4 #xE5946000) ; 2A4: LDR R6, [R4, #0x00] ; CAPLENGTH/HCIVERSION
(starlet-sram-write32 #x2A8 #xE5816010) ; 2A8: STR R6, [R1, #0x10] ; save ehci_ver
(starlet-sram-write32 #x2AC #xE5946004) ; 2AC: LDR R6, [R4, #0x04] ; HCSPARAMS
(starlet-sram-write32 #x2B0 #xE5816014) ; 2B0: STR R6, [R1, #0x14] ; save ehci_hcs
(starlet-sram-write32 #x2B4 #xE59F40E4) ; 2B4: LDR R4, =OHCI0_BASE (3A0h)
(starlet-sram-write32 #x2B8 #xE5946000) ; 2B8: LDR R6, [R4, #0x00] ; HcRevision
(starlet-sram-write32 #x2BC #xE5816018) ; 2BC: STR R6, [R1, #0x18] ; save ohci_rev
(starlet-sram-write32 #x2C0 #xE5946048) ; 2C0: LDR R6, [R4, #0x48] ; HcRhDescriptorA
(starlet-sram-write32 #x2C4 #xE581601C) ; 2C4: STR R6, [R1, #0x1C] ; save ohci_rha
(starlet-sram-write32 #x2C8 #xE3A060FF) ; 2C8: MOV R6, #0xFF
(starlet-sram-write32 #x2CC #xE58060C4) ; 2CC: STR R6, [R0, #0xC4] ; HW_GPIOB_DIR
(starlet-sram-write32 #x2D0 #xE3A060A5) ; 2D0: MOV R6, #0xA5
(starlet-sram-write32 #x2D4 #xE58060C0) ; 2D4: STR R6, [R0, #0xC0] ; HW_GPIOB_OUT
(starlet-sram-write32 #x2D8 #xE59060C0) ; 2D8: LDR R6, [R0, #0xC0] ; readback HW_GPIOB_OUT
(starlet-sram-write32 #x2DC #xE5816028) ; 2DC: STR R6, [R1, #0x28] ; save gpiob_out
(starlet-sram-write32 #x2E0 #xE3A02010) ; 2E0: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x2E4 #xE580200C) ; 2E4: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x2E8 #xE3A02101) ; 2E8: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x2EC #xE580203C) ; 2EC: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x2F0 #xE3E02000) ; 2F0: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x2F4 #xE5802194) ; 2F4: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x2F8 #xE321F053) ; 2F8: MSR CPSR_c, #0x53 ; SVC, I=0, F=1
(starlet-sram-write32 #x2FC #xE3A02000) ; 2FC: MOV R2, #0
(starlet-sram-write32 #x300 #xEE072F90) ; 300: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x304 #xEAFFFFFC) ; 304: B wfi_loop (2FCh)

;; Literal pool (380h..3A0h):
(starlet-sram-write32 #x380 #x0D800000) ; 380: LIT HW_BASE
(starlet-sram-write32 #x384 #x10010400) ; 384: LIT MEM2_DATA
(starlet-sram-write32 #x388 #x10010000) ; 388: LIT MEM2_SD_BUF
(starlet-sram-write32 #x38C #x0D070000) ; 38C: LIT SD0_BASE
(starlet-sram-write32 #x390 #x000E0101) ; 390: LIT SD_CLK_EN
(starlet-sram-write32 #x394 #x00010200) ; 394: LIT SD_BLK_1x512
(starlet-sram-write32 #x398 #x11200011) ; 398: LIT SD_CMD17
(starlet-sram-write32 #x39C #x0D040000) ; 39C: LIT EHCI_BASE
(starlet-sram-write32 #x3A0 #x0D050000) ; 3A0: LIT OHCI0_BASE

;; 2. Broadway external interrupt handler at physical 00000500h (runs in real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10010500h)
    (li 8 0)
    (lwbrx 12 11 8)                      ; ipc_ack (LE->BE) = [10010500h]
    (li 8 8)
    (stwbrx 12 11 8)                     ; save status_irq at 10010508h (LE)
    (li 9 1)
    (li 8 4)
    (stwbrx 9 11 8)                      ; ipc_done = 1 at 10010504h (LE)
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG (+hw-irq-ipc+)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at PA 00010000h (EA 80010000h):
(let ((prog
       '((lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
         ;; Send IPC ping pointing to MEM2 mailbox PA 10010500h.
         (lis 6 #x1001) (ori 6 6 #x0500)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10010500h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         ;; Cached MEM2 base via default DBAT4 (EA 90010000h -> PA 10010000h).
         (lis 5 #x9001)
         wait
         (li 8 #x504)
         (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait)
         ;; Reload base reg after 0x500 external interrupt.
         (lis 5 #x9001)
         ;; Verify IPC ACK and status_irq == A5A50241h.
         (li 8 #x500) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0241)
         (cmpw 7 9) (bne fail)
         (li 8 #x508) (lwbrx 7 5 8)
         (cmpw 7 9) (bne fail)
         ;; Verify SDHC0 CMD17 SDMA sector words (BE) & status/addr/caps/clk (LE).
         (lwz 7 #x000 5)
         (lis 9 #x5344) (ori 9 9 #x4800)
         (cmpw 7 9) (bne fail)
         (lwz 7 #x1FC 5)
         (lis 9 #x5344) (ori 9 9 #x487F)
         (cmpw 7 9) (bne fail)
         (li 8 #x420) (lwbrx 7 5 8)
         (cmpwi 7 3) (bne fail)
         (li 8 #x424) (lwbrx 7 5 8)
         (cmpwi 7 #x80) (bne fail)
         (li 8 #x42C) (lwbrx 7 5 8)
         (lis 9 #x1001) (ori 9 9 #x0200)
         (cmpw 7 9) (bne fail)
         (li 8 #x430) (lwbrx 7 5 8)
         (lis 9 #x0100) (ori 9 9 #x32B2)
         (cmpw 7 9) (bne fail)
         (li 8 #x434) (lwbrx 7 5 8)
         (lis 9 #x000E) (ori 9 9 #x0103)
         (cmpw 7 9) (bne fail)
         ;; Verify OTP words 0..3 (LE).
         (li 8 #x400) (lwbrx 7 5 8)
         (lis 9 #x1122) (ori 9 9 #x3344)
         (cmpw 7 9) (bne fail)
         (li 8 #x404) (lwbrx 7 5 8)
         (lis 9 #x5566) (ori 9 9 #x7788)
         (cmpw 7 9) (bne fail)
         (li 8 #x408) (lwbrx 7 5 8)
         (lis 9 #x99AA) (ori 9 9 #xBBCC)
         (cmpw 7 9) (bne fail)
         (li 8 #x40C) (lwbrx 7 5 8)
         (lis 9 #xDDEE) (ori 9 9 #xFF00)
         (cmpw 7 9) (bne fail)
         ;; Verify USB EHCI & OHCI0 versions/caps (LE).
         (li 8 #x410) (lwbrx 7 5 8)
         (lis 9 #x0100) (ori 9 9 #x0010)
         (cmpw 7 9) (bne fail)
         (li 8 #x414) (lwbrx 7 5 8)
         (li 9 #x1114)
         (cmpw 7 9) (bne fail)
         (li 8 #x418) (lwbrx 7 5 8)
         (cmpwi 7 #x10) (bne fail)
         (li 8 #x41C) (lwbrx 7 5 8)
         (cmpwi 7 2) (bne fail)
         ;; Verify HW_GPIOB_OUT readback (LE).
         (li 8 #x428) (lwbrx 7 5 8)
         (cmpwi 7 #xA5) (bne fail)
         ;; Stamp verify = 600D0241h.
         (lis 9 #x600D) (ori 9 9 #x0241)
         (stw 9 #x50C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0241)
         (stw 9 #x50C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet completes MEM2 I/O).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

(format t "sdhc0: caps ~8,'0X clk ~8,'0X int ~8,'0X irq ~8,'0X addr ~8,'0X w0 ~8,'0X w127 ~8,'0X~%"
        (mem2-read32-le #x10010430)
        (mem2-read32-le #x10010434)
        (mem2-read32-le #x10010420)
        (mem2-read32-le #x10010424)
        (mem2-read32-le #x1001042C)
        (sys.gc::gc-read32 #x10010000)
        (sys.gc::gc-read32 #x100101FC))
(format t "otp0-3: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (mem2-read32-le #x10010400)
        (mem2-read32-le #x10010404)
        (mem2-read32-le #x10010408)
        (mem2-read32-le #x1001040C))
(format t "usb: ehci-ver ~8,'0X ehci-hcs ~8,'0X ohci-rev ~8,'0X ohci-rha ~8,'0X~%"
        (mem2-read32-le #x10010410)
        (mem2-read32-le #x10010414)
        (mem2-read32-le #x10010418)
        (mem2-read32-le #x1001041C))
(format t "gpio: gpiob-out ~8,'0X~%"
        (mem2-read32-le #x10010428))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem2-read32-le #x10010500)
        (mem2-read32-le #x10010508)
        (mem2-read32-le #x10010504)
        (sys.gc::gc-read32 #x1001050C)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
