;;;; wii_lle_live_dualcpu_sd_usb_di_mmu_batch218.lisp - Wii LLE Batch 218:
;;;; Live dual-CPU Broadway PPC32 + Starlet ARM926EJ-S Hollywood IPC round-trip
;;;; driving SDHC0 (#x0D070000), USB EHCI/OHCI0 (#x0D040000/#x0D050000),
;;;; DI (#x0D006000), and Starlet ARM926EJ-S CP15 MMU (TTBR0/DACR/SCTLR.M=1)
;;;; translating virtual alias 20004000h -> MEM2 PA 10004000h.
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

;;; ==== Live Dual-CPU Broadway <-> Starlet IPC + SDHC0 + USB + DI + MMU Round-Trip ====
;;; Starlet executes in native LE mode (SCTLR.B = 0) so live MCR p15 enables SCTLR.M = 1.
;;; Broadway uses lwbrx/stwbrx for Starlet-written words in shared MEM2 (PA 10004000h)
;;; and lwz for raw SDHC0 DMA big-endian bytes (PA 10004200h).
;;;   10004000h (VA 20004000h): cmd           (Broadway -> Starlet: 00000003h)
;;;   10004004h (VA 20004004h): status        (Starlet  -> Broadway: A5A50003h)
;;;   10004008h (VA 20004008h): sdhc_caps     (010032B2h)
;;;   1000400Ch (VA 2000400Ch): sdhc_clk      (000E0103h)
;;;   10004010h (VA 20004010h): sdhc_int      (00000003h)
;;;   10004014h (VA 20004014h): sdhc_irq      (40000080h)
;;;   10004018h (VA 20004018h): ehci_ver      (01000010h)
;;;   1000401Ch (VA 2000401Ch): ehci_hcs      (00001114h)
;;;   10004020h (VA 20004020h): ohci_rev      (00000010h)
;;;   10004024h (VA 20004024h): ohci_rha      (00000002h)
;;;   10004028h (VA 20004028h): di_cvr        (00000000h)
;;;   1000402Ch (VA 2000402Ch): di_sr         (00000018h)
;;;   10004030h (VA 20004030h): di_irq        (40000004h)
;;;   10004034h (VA 20004034h): status_irq    (Broadway IPC IRQ handler saves status)
;;;   10004038h (VA 20004038h): done          (Broadway IPC IRQ handler sets 1)
;;;   1000403Ch (VA 2000403Ch): verify_ok     (Broadway main writes BE 600D0218h on pass)
;;;   10004040h (VA 20004040h): sctlr_saved   (Starlet SCTLR readback with M=1, V=1)
;;;   10004044h (VA 20004044h): req_va_saved  (Starlet aliased VA: 20004000h)
;;;   10004100h..1000411Fh:     32B DI INQUIRY DMA destination buffer
;;;   10004200h..1000423Fh:     64B SDHC0 CMD17 DMA destination buffer

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
;; Disable boot0 ROM so Starlet executes internal SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)

;; Mount tiny synthetic 512-byte disc image so DI commands execute and DI_CVR reads closed (0).
(let ((img (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0)))
  (ref-host-file-put "batch218_di.gcm" img)
  (setq *ref-host-args* '("batch218_di.gcm")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x200))

;; Seed SDHC0 card sector 1 (offset 200h) with 16 big-endian words (53443137h + i, "SD17"..).
(dotimes (i 16)
  (let ((w (+ #x53443137 i))
        (off (+ #x200 (ash i 2))))
    (starlet-sdhc-poke8 0 off       (logand (ash w -24) #xFF))
    (starlet-sdhc-poke8 0 (+ off 1) (logand (ash w -16) #xFF))
    (starlet-sdhc-poke8 0 (+ off 2) (logand (ash w -8) #xFF))
    (starlet-sdhc-poke8 0 (+ off 3) (logand w #xFF))))

;; Build ARMv5TEJ L1 section table in MEM1 at PA 00004000h (little-endian descriptors):
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (high SRAM vectors)
(mem-write 32 #x00004340 #x0D000C02 :le) ; L1[0x0D0]: VA 0D000000h -> PA 0D000000h (Hollywood MMIO mirror)
(mem-write 32 #x00004360 #x0D800C02 :le) ; L1[0x0D8]: VA 0D800000h -> PA 0D800000h (Hollywood MMIO primary)
(mem-write 32 #x00004800 #x10000C02 :le) ; L1[0x200]: VA 20000000h -> PA 10000000h (MEM2 virtual alias)

;; Starlet vector table at FFFF0000h (SRAM offset 0):
(starlet-sram-write32 #x00 #xEA00000E)  ; Reset -> FFFF0040h
(starlet-sram-write32 #x04 #xEAFFFFFE)  ; UND   -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE)  ; SVC   -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE)  ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE)  ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)  ; rsvd  -> B .
(starlet-sram-write32 #x18 #xEA00001C)  ; IRQ   -> FFFF0090h
(starlet-sram-write32 #x1C #xEAFFFFFE)  ; FIQ   -> B .

;; Starlet reset handler at FFFF0040h:
;;   configure TTBR0=00004000h, DACR=3, enable CP15 MMU (SCTLR.M=1),
;;   enable HW_IPC_ARMCTRL.IY1 (#x10), HW_ARMIRQMASK=+hw-irq-ipc+, clear CPSR.I, enter WFI.
(starlet-sram-write32 #x40 #xE59F003C)  ; LDR R0, [PC, #0x3C]     ; -> 00004000h (L1 table)
(starlet-sram-write32 #x44 #xEE020F10)  ; MCR p15, 0, R0, c2, c0, 0 ; TTBR0
(starlet-sram-write32 #x48 #xE3A00003)  ; MOV R0, #3              ; domain 0 manager
(starlet-sram-write32 #x4C #xEE030F10)  ; MCR p15, 0, R0, c3, c0, 0 ; DACR
(starlet-sram-write32 #x50 #xEE110F10)  ; MRC p15, 0, R0, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x54 #xE3800001)  ; ORR R0, R0, #1          ; SCTLR.M = 1
(starlet-sram-write32 #x58 #xEE010F10)  ; MCR p15, 0, R0, c1, c0, 0 ; enable MMU
(starlet-sram-write32 #x5C #xE59F001C)  ; LDR R0, [PC, #0x1C]     ; -> 0D800000h (HW_BASE)
(starlet-sram-write32 #x60 #xE3A01010)  ; MOV R1, #0x10           ; IY1
(starlet-sram-write32 #x64 #xE580100C)  ; STR R1, [R0, #0x0C]     ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x68 #xE3A01101)  ; MOV R1, #0x40000000     ; +hw-irq-ipc+
(starlet-sram-write32 #x6C #xE580103C)  ; STR R1, [R0, #0x3C]     ; HW_ARMIRQMASK
(starlet-sram-write32 #x70 #xE321F053)  ; MSR CPSR_c, #0x53       ; SVC, IRQ enabled
(starlet-sram-write32 #x74 #xE3A00000)  ; MOV R0, #0
(starlet-sram-write32 #x78 #xEE070F90)  ; MCR p15, 0, R0, c7, c0, 4 ; WFI
(starlet-sram-write32 #x7C #xEAFFFFFD)  ; B FFFF0078h
(starlet-sram-write32 #x80 #x0D800000)  ; HW_BASE
(starlet-sram-write32 #x84 #x00004000)  ; L1_TABLE_PA

;; Starlet IRQ handler at FFFF0090h:
;;   Uses MMU-translated virtual alias R1 = req_pa + 10000000h (VA 20004000h -> PA 10004000h)
;;   to record SDHC0, USB EHCI/OHCI0, DI, and MMU results into shared MEM2, then replies via IPC.
(starlet-sram-write32 #x090 #xE59F0128) ; LDR R0, [PC, #0x128]    ; -> 0D800000h (HW_BASE)
(starlet-sram-write32 #x094 #xE5905000) ; LDR R5, [R0, #0x00]     ; HW_IPC_PPCMSG = req_pa
(starlet-sram-write32 #x098 #xE2851410) ; ADD R1, R5, #0x10000000 ; R1 = VA 20004000h
(starlet-sram-write32 #x09C #xE5811044) ; STR R1, [R1, #0x44]     ; save req_va_saved
(starlet-sram-write32 #x0A0 #xEE116F10) ; MRC p15, 0, R6, c1, c0, 0 ; read SCTLR
(starlet-sram-write32 #x0A4 #xE5816040) ; STR R6, [R1, #0x40]     ; save sctlr_saved
;; SDHC0 (0D070000h): CAPABILITIES, CLOCK_CONTROL, CMD17 SDMA read -> PA 10004200h
(starlet-sram-write32 #x0A8 #xE59F4114) ; LDR R4, [PC, #0x114]    ; -> 0D070000h (SD0_BASE)
(starlet-sram-write32 #x0AC #xE5946040) ; LDR R6, [R4, #0x40]     ; CAPABILITIES
(starlet-sram-write32 #x0B0 #xE5816008) ; STR R6, [R1, #0x08]     ; save sdhc_caps
(starlet-sram-write32 #x0B4 #xE59F610C) ; LDR R6, [PC, #0x10C]    ; -> 000E0101h (SD_CLK_EN)
(starlet-sram-write32 #x0B8 #xE584602C) ; STR R6, [R4, #0x2C]     ; CLOCK_CONTROL
(starlet-sram-write32 #x0BC #xE594602C) ; LDR R6, [R4, #0x2C]     ; readback CLOCK_CONTROL
(starlet-sram-write32 #x0C0 #xE581600C) ; STR R6, [R1, #0x0C]     ; save sdhc_clk
(starlet-sram-write32 #x0C4 #xE3A06003) ; MOV R6, #0x03           ; CMD_COMPLETE | TRANSFER_COMPLETE
(starlet-sram-write32 #x0C8 #xE5846034) ; STR R6, [R4, #0x34]     ; INT_STATUS_EN
(starlet-sram-write32 #x0CC #xE5846038) ; STR R6, [R4, #0x38]     ; INT_SIGNAL_EN
(starlet-sram-write32 #x0D0 #xE2852C02) ; ADD R2, R5, #0x200      ; PA 10004200h (SDMA dest)
(starlet-sram-write32 #x0D4 #xE5842000) ; STR R2, [R4, #0x00]     ; SDMA_SYSADDR
(starlet-sram-write32 #x0D8 #xE59F60EC) ; LDR R6, [PC, #0x0EC]    ; -> 00010040h (1 blk x 64B)
(starlet-sram-write32 #x0DC #xE5846004) ; STR R6, [R4, #0x04]     ; BLOCK_SIZE_CNT
(starlet-sram-write32 #x0E0 #xE3A06001) ; MOV R6, #1              ; sector 1 (offset 200h)
(starlet-sram-write32 #x0E4 #xE5846008) ; STR R6, [R4, #0x08]     ; ARGUMENT
(starlet-sram-write32 #x0E8 #xE59F60E0) ; LDR R6, [PC, #0x0E0]    ; -> 11200011h (CMD17 DMA read)
(starlet-sram-write32 #x0EC #xE584600C) ; STR R6, [R4, #0x0C]     ; COMMAND
(starlet-sram-write32 #x0F0 #xE5946030) ; LDR R6, [R4, #0x30]     ; INT_STATUS
(starlet-sram-write32 #x0F4 #xE5816010) ; STR R6, [R1, #0x10]     ; save sdhc_int
(starlet-sram-write32 #x0F8 #xE5906038) ; LDR R6, [R0, #0x38]     ; HW_ARMIRQFLAG
(starlet-sram-write32 #x0FC #xE5816014) ; STR R6, [R1, #0x14]     ; save sdhc_irq
(starlet-sram-write32 #x100 #xE3A06003) ; MOV R6, #0x03
(starlet-sram-write32 #x104 #xE5846030) ; STR R6, [R4, #0x30]     ; W1C SDHC INT_STATUS
(starlet-sram-write32 #x108 #xE3A06080) ; MOV R6, #0x80           ; +hw-irq-sdhc+
(starlet-sram-write32 #x10C #xE5806038) ; STR R6, [R0, #0x38]     ; W1C HW_ARMIRQFLAG.SDHC
;; USB EHCI (0D040000h) & OHCI0 (0D050000h)
(starlet-sram-write32 #x110 #xE59F40BC) ; LDR R4, [PC, #0x0BC]    ; -> 0D040000h (EHCI_BASE)
(starlet-sram-write32 #x114 #xE5946000) ; LDR R6, [R4, #0x00]     ; CAPLENGTH/HCIVERSION
(starlet-sram-write32 #x118 #xE5816018) ; STR R6, [R1, #0x18]     ; save ehci_ver
(starlet-sram-write32 #x11C #xE5946004) ; LDR R6, [R4, #0x04]     ; HCSPARAMS
(starlet-sram-write32 #x120 #xE581601C) ; STR R6, [R1, #0x1C]     ; save ehci_hcs
(starlet-sram-write32 #x124 #xE59F40AC) ; LDR R4, [PC, #0x0AC]    ; -> 0D050000h (OHCI0_BASE)
(starlet-sram-write32 #x128 #xE5946000) ; LDR R6, [R4, #0x00]     ; HcRevision
(starlet-sram-write32 #x12C #xE5816020) ; STR R6, [R1, #0x20]     ; save ohci_rev
(starlet-sram-write32 #x130 #xE5946048) ; LDR R6, [R4, #0x48]     ; HcRhDescriptorA
(starlet-sram-write32 #x134 #xE5816024) ; STR R6, [R1, #0x24]     ; save ohci_rha
;; DI (0D006000h): CVR + INQUIRY DMA -> PA 10004100h
(starlet-sram-write32 #x138 #xE59F409C) ; LDR R4, [PC, #0x09C]    ; -> 0D006000h (DI_BASE)
(starlet-sram-write32 #x13C #xE5946004) ; LDR R6, [R4, #0x04]     ; DI_CVR
(starlet-sram-write32 #x140 #xE5816028) ; STR R6, [R1, #0x28]     ; save di_cvr
(starlet-sram-write32 #x144 #xE3A06008) ; MOV R6, #0x08           ; TCINTMSK
(starlet-sram-write32 #x148 #xE5846000) ; STR R6, [R4, #0x00]     ; DI_SR
(starlet-sram-write32 #x14C #xE59F608C) ; LDR R6, [PC, #0x08C]    ; -> 12000000h (INQUIRY)
(starlet-sram-write32 #x150 #xE5846008) ; STR R6, [R4, #0x08]     ; DI_CMDBUF0
(starlet-sram-write32 #x154 #xE2852C01) ; ADD R2, R5, #0x100      ; PA 10004100h (DI_MAR)
(starlet-sram-write32 #x158 #xE5842014) ; STR R2, [R4, #0x14]     ; DI_MAR
(starlet-sram-write32 #x15C #xE3A06020) ; MOV R6, #0x20           ; 32 bytes
(starlet-sram-write32 #x160 #xE5846018) ; STR R6, [R4, #0x18]     ; DI_LENGTH
(starlet-sram-write32 #x164 #xE3A06003) ; MOV R6, #0x03           ; DMA | TSTART
(starlet-sram-write32 #x168 #xE584601C) ; STR R6, [R4, #0x1C]     ; DI_CR
(starlet-sram-write32 #x16C #xE5946000) ; LDR R6, [R4, #0x00]     ; DI_SR
(starlet-sram-write32 #x170 #xE581602C) ; STR R6, [R1, #0x2C]     ; save di_sr
(starlet-sram-write32 #x174 #xE5906038) ; LDR R6, [R0, #0x38]     ; HW_ARMIRQFLAG
(starlet-sram-write32 #x178 #xE5816030) ; STR R6, [R1, #0x30]     ; save di_irq
(starlet-sram-write32 #x17C #xE3A06018) ; MOV R6, #0x18           ; W1C TCINT, keep TCINTMSK
(starlet-sram-write32 #x180 #xE5846000) ; STR R6, [R4, #0x00]     ; DI_SR ack
(starlet-sram-write32 #x184 #xE3A06004) ; MOV R6, #0x04           ; +hw-irq-di+
(starlet-sram-write32 #x188 #xE5806038) ; STR R6, [R0, #0x38]     ; W1C HW_ARMIRQFLAG.DI
;; Reply to Broadway via HW_IPC_ARMMSG / HW_IPC_ARMCTRL and W1C IPC IRQ
(starlet-sram-write32 #x18C #xE5912000) ; LDR R2, [R1, #0x00]     ; read cmd via MMU alias
(starlet-sram-write32 #x190 #xE59F604C) ; LDR R6, [PC, #0x04C]    ; -> A5A50000h (STAT_MASK)
(starlet-sram-write32 #x194 #xE0222006) ; EOR R2, R2, R6          ; status = A5A50003h
(starlet-sram-write32 #x198 #xE5812004) ; STR R2, [R1, #0x04]     ; write status via MMU alias
(starlet-sram-write32 #x19C #xE5805008) ; STR R5, [R0, #0x08]     ; HW_IPC_ARMMSG = 10004000h
(starlet-sram-write32 #x1A0 #xE3A06015) ; MOV R6, #0x15           ; IY1|Y1|X1
(starlet-sram-write32 #x1A4 #xE580600C) ; STR R6, [R0, #0x0C]     ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x1A8 #xE3A06101) ; MOV R6, #0x40000000     ; +hw-irq-ipc+
(starlet-sram-write32 #x1AC #xE5806038) ; STR R6, [R0, #0x38]     ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x1B0 #xE25EF004) ; SUBS PC, LR, #4
;; Literal pool at FFFF01C0h:
(starlet-sram-write32 #x1C0 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x1C4 #x0D070000) ; SD0_BASE
(starlet-sram-write32 #x1C8 #x000E0101) ; SD_CLK_EN
(starlet-sram-write32 #x1CC #x00010040) ; SD_BLK_1x64
(starlet-sram-write32 #x1D0 #x11200011) ; SD_CMD17_DMA_READ
(starlet-sram-write32 #x1D4 #x0D040000) ; EHCI_BASE
(starlet-sram-write32 #x1D8 #x0D050000) ; OHCI0_BASE
(starlet-sram-write32 #x1DC #x0D006000) ; DI_BASE
(starlet-sram-write32 #x1E0 #x12000000) ; DI_CMD_INQUIRY
(starlet-sram-write32 #x1E4 #xA5A50000) ; STAT_MASK

;; Broadway external interrupt handler at physical 00000500h (runs in real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 4)
    (lwbrx 12 11 8)                      ; status (LE->BE) = [req_pa + 4]
    (li 8 #x34)
    (stwbrx 12 11 8)                     ; save status_irq at 10004034h (LE)
    (li 9 1)
    (li 8 #x38)
    (stwbrx 9 11 8)                      ; done = 1 at 10004038h (LE)
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG (+hw-irq-ipc+)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; Broadway main at physical 00004000h (EA 80004000h):
(write-ppc-words
 #x00004000
 (sys.gc::ppu-assemble
  '((lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
    (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
    (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
    (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = REQ_EA (D0004000h)
    (li 6 3) (li 8 0) (stwbrx 6 5 8)    ; cmd = 00000003h (LE)
    (li 6 -1) (li 8 4) (stwbrx 6 5 8)   ; status sentinel (LE)
    (li 6 0)
    (li 8 #x34) (stwbrx 6 5 8)          ; status_irq = 0
    (li 8 #x38) (stwbrx 6 5 8)          ; done = 0
    (stw 6 #x3C 5)                      ; verify_ok = 0
    (lis 6 #x1000) (ori 6 6 #x4000)
    (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
    (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
    wait
    (li 8 #x38) (lwbrx 7 5 8)
    (cmpwi 7 0)
    (beq wait)
    ;; Verify status_irq, sdhc_caps, sdhc_int, sdhc_w0, ehci_ver, ohci_rev, di_sr, req_va_saved.
    (li 8 #x34) (lwbrx 7 5 8)
    (lis 9 #xA5A5) (ori 9 9 #x0003)
    (cmpw 7 9) (bne fail)
    (li 8 #x08) (lwbrx 7 5 8)
    (lis 9 #x0100) (ori 9 9 #x32B2)
    (cmpw 7 9) (bne fail)
    (li 8 #x10) (lwbrx 7 5 8)
    (cmpwi 7 3) (bne fail)
    (lwz 7 #x200 5)
    (lis 9 #x5344) (ori 9 9 #x3137)
    (cmpw 7 9) (bne fail)
    (li 8 #x18) (lwbrx 7 5 8)
    (lis 9 #x0100) (ori 9 9 #x0010)
    (cmpw 7 9) (bne fail)
    (li 8 #x20) (lwbrx 7 5 8)
    (cmpwi 7 #x10) (bne fail)
    (li 8 #x2C) (lwbrx 7 5 8)
    (cmpwi 7 #x18) (bne fail)
    (li 8 #x44) (lwbrx 7 5 8)
    (lis 9 #x2000) (ori 9 9 #x4000)
    (cmpw 7 9) (bne fail)
    (lis 9 #x600D) (ori 9 9 #x0218)
    (stw 9 #x3C 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0218)
    (stw 9 #x3C 5)
    spin
    (b spin))
  #x80004000))

;; Start Broadway at 80004000h.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)

;; Step Starlet first so it enables CP15 MMU, IY1/HW_ARMIRQMASK, clears CPSR.I, and enters WFI.
(starlet-step 16)
(let ((halted-pre (arm-halted *starlet*)))
  ;; Run live dual-CPU interleaved execution.
  (starlet-step-dual 1024 2)
  (let ((sctlr (mem2-read32-le #x10004040)))
    (format t "dual-ipc-hw: halted-pre ~D status ~8,'0X status-irq ~8,'0X done ~D verify ~8,'0X~%"
            halted-pre
            (mem2-read32-le #x10004004)
            (mem2-read32-le #x10004034)
            (mem2-read32-le #x10004038)
            (sys.gc::gc-read32 #x1000403C))
    (format t "sdhc0: caps ~8,'0X clk ~8,'0X int ~8,'0X irq ~8,'0X w0 ~8,'0X w15 ~8,'0X~%"
            (mem2-read32-le #x10004008)
            (mem2-read32-le #x1000400C)
            (mem2-read32-le #x10004010)
            (mem2-read32-le #x10004014)
            (sys.gc::gc-read32 #x10004200)
            (sys.gc::gc-read32 #x1000423C))
    (format t "usb: ehci-ver ~8,'0X ehci-hcs ~8,'0X ohci-rev ~8,'0X ohci-rha ~8,'0X~%"
            (mem2-read32-le #x10004018)
            (mem2-read32-le #x1000401C)
            (mem2-read32-le #x10004020)
            (mem2-read32-le #x10004024))
    (format t "di: cvr ~8,'0X sr ~8,'0X irq ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
            (mem2-read32-le #x10004028)
            (mem2-read32-le #x1000402C)
            (mem2-read32-le #x10004030)
            (sys.gc::hw-read32 #x038)
            (sys.gc::hw-read32 #x030))
    (format t "mmu: va ~8,'0X sctlr-m ~D sctlr-v ~D faults-mmu ~D~%"
            (mem2-read32-le #x10004044)
            (logand sctlr 1)
            (logand (ash sctlr -13) 1)
            *starlet-mmu-faults*)
    (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
