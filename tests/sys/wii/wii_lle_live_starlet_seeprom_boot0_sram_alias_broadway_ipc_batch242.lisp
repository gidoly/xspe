;;;; wii_lle_live_starlet_seeprom_boot0_sram_alias_broadway_ipc_batch242.lisp - Wii LLE Batch 242:
;;;; Live dual-CPU Starlet ARM926EJ-S + Broadway PPC32 boot/security/SEEPROM/SRAM-alias test:
;;;;   1. Starlet executes live Hollywood boot/security I/O into MEM1 (PA 00005000h):
;;;;      - HW_BOOT0 (#x0D80018C = #x1000) readback -> PA 00005034h
;;;;      - 93C56 SEEPROM bit-bang READ of words 0..3 over HW_GPIO (#x0D8000E0/#x0D8000E4/#x0D8000E8)
;;;;        -> PA 00005000h..0000500Ch (5345h, 0242h, BEEFh, CAFEh)
;;;;      - DDR/MEM2 controller (#x0D8B4220/#x0D8B4288 sticky bit 0, #x0D8B4200) -> PA 00005010h..00005018h
;;;;      - HW_AHBPROT (#x0D800064) pre (locked 0) / unlock / post (FFFFFFFFh) -> PA 0000501Ch..00005020h
;;;;      - HW_SRNPROT (#x0D800060) bit 5 SRAM Bank 0/1 aliasing via mirrored Bank 1 trampoline
;;;;        (#x102BC..#x102C4) and restore -> PA 00005024h..00005030h
;;;;      - Releases Broadway via HW_RESETS (#x0D800194 = FFFFFFFFh) and enters WFI.
;;;;   2. Broadway executes from PA 00010000h (EA 80010000h), exchanges Hollywood IPC ping/ACK
;;;;      (A5A50242h) with Starlet's straight-line IRQ handler (no BL), reloads base regs after
;;;;      0x500, verifies all 4 SEEPROM words + DDR + AHBPROT + BOOT0 + SRAM alias sentinels +
;;;;      IPC ACK on-CPU, and stamps verify = 600D0242h.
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

;;; Shared MEM1 layout (PA 00005000h / Broadway cached EA 80005000h):
;;;   00005000h..0000500Ch: SEEPROM words 0..3 (LE: 5345h, 0242h, BEEFh, CAFEh)
;;;   00005010h: ddr_init_post (LE: 000000A1h, bit 0 sticky)
;;;   00005014h: ddr_phy_post  (LE: 00000055h, bit 0 sticky)
;;;   00005018h: ddr_prot      (LE: 00001234h)
;;;   0000501Ch: ahbprot_pre   (LE: 00000000h)
;;;   00005020h: ahbprot_post  (LE: FFFFFFFFh)
;;;   00005024h: srnprot_pre   (LE: FFFFFFFFh)
;;;   00005028h: sram_bank0    (LE: 5352414Dh 'SRAM' via FFFF0800h with SRNPROT.5=1)
;;;   0000502Ch: sram_bank1    (LE: 414C5431h 'ALT1' via FFFF0800h with SRNPROT.5=0)
;;;   00005030h: srnprot_post  (LE: FFFFFFFFh, restored)
;;;   00005034h: boot0_val     (LE: 00001000h)
;;;   00005040h: ipc_ack       (LE: A5A50242h from Starlet IRQ handler)
;;;   00005044h: ipc_done      (LE: 00000001h from Broadway 0x500 IRQ handler)
;;;   00005048h: status_irq    (LE: A5A50242h copied by Broadway 0x500 IRQ handler)
;;;   0000504Ch: verify        (BE: 600D0242h pass / DEAD0242h fail)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed synthetic 93C56 SEEPROM words 0..3.
(starlet-set-seeprom-word 0 #x5345)
(starlet-set-seeprom-word 1 #x0242)
(starlet-set-seeprom-word 2 #xBEEF)
(starlet-set-seeprom-word 3 #xCAFE)

;; Clear MEM1 mailbox/result region used by this test.
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT, and hold Broadway in reset until Starlet is ready.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x064 #x00000000)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0B0h),
;;    main boot/SEEPROM/DDR/AHBPROT/SRNPROT pipeline + Broadway release (200h..2F4h),
;;    seeprom_read helper (340h..3B4h), literals (3C0h..3DCh), Bank 1 trampoline mirror (102BCh..102C4h).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; Straight-line IPC IRQ handler (080h): NO BL so LR_irq is never clobbered.
(starlet-sram-write32 #x080 #xE59FA024) ; 080: LDR R10, =HW_BASE (0ACh)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50242h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ipc_ack
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT HW_BASE
(starlet-sram-write32 #x0B0 #xA5A50242) ; 0B0: LIT ipc_ack

;; Main entry (200h..2F4h).
(starlet-sram-write32 #x200 #xE59F01B8) ; 200: LDR R0, =HW_BASE (3C0h)
(starlet-sram-write32 #x204 #xE59F11B8) ; 204: LDR R1, =MEM1_DATA (3C4h)
(starlet-sram-write32 #x208 #xE3A02A01) ; 208: MOV R2, #0x1000
(starlet-sram-write32 #x20C #xE580218C) ; 20C: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x210 #xE590218C) ; 210: LDR R2, [R0, #0x18C] ; readback HW_BOOT0
(starlet-sram-write32 #x214 #xE5812034) ; 214: STR R2, [R1, #0x34] ; save boot0_val
(starlet-sram-write32 #x218 #xE3A02C1C) ; 218: MOV R2, #0x1C00
(starlet-sram-write32 #x21C #xE58020E4) ; 21C: STR R2, [R0, #0xE4] ; HW_GPIO_DIR (CS|CLK|MOSI)
(starlet-sram-write32 #x220 #xE3A04000) ; 220: MOV R4, #0 ; seeprom word index
(starlet-sram-write32 #x224 #xEB000045) ; 224: BL seeprom_read (340h)
(starlet-sram-write32 #x228 #xE7815104) ; 228: STR R5, [R1, R4, LSL #2] ; save seeprom[i]
(starlet-sram-write32 #x22C #xE2844001) ; 22C: ADD R4, R4, #1
(starlet-sram-write32 #x230 #xE3540004) ; 230: CMP R4, #4
(starlet-sram-write32 #x234 #xBAFFFFFA) ; 234: BLT seep_loop (224h)
(starlet-sram-write32 #x238 #xE59FB188) ; 238: LDR R11, =DDR_BASE (3C8h)
(starlet-sram-write32 #x23C #xE3A020A0) ; 23C: MOV R2, #0xA0
(starlet-sram-write32 #x240 #xE58B2220) ; 240: STR R2, [R11, #0x220] ; MEM_DDR_INIT (bit 0 sticky)
(starlet-sram-write32 #x244 #xE59B2220) ; 244: LDR R2, [R11, #0x220] ; readback -> A1h
(starlet-sram-write32 #x248 #xE5812010) ; 248: STR R2, [R1, #0x10] ; save ddr_init_post
(starlet-sram-write32 #x24C #xE3A02054) ; 24C: MOV R2, #0x54
(starlet-sram-write32 #x250 #xE58B2288) ; 250: STR R2, [R11, #0x288] ; DDR_PHY (bit 0 sticky)
(starlet-sram-write32 #x254 #xE59B2288) ; 254: LDR R2, [R11, #0x288] ; readback -> 55h
(starlet-sram-write32 #x258 #xE5812014) ; 258: STR R2, [R1, #0x14] ; save ddr_phy_post
(starlet-sram-write32 #x25C #xE3A02C12) ; 25C: MOV R2, #0x1200
(starlet-sram-write32 #x260 #xE3822034) ; 260: ORR R2, R2, #0x34 ; 1234h
(starlet-sram-write32 #x264 #xE58B2200) ; 264: STR R2, [R11, #0x200] ; DDR_PROT
(starlet-sram-write32 #x268 #xE59B2200) ; 268: LDR R2, [R11, #0x200] ; readback -> 1234h
(starlet-sram-write32 #x26C #xE5812018) ; 26C: STR R2, [R1, #0x18] ; save ddr_prot
(starlet-sram-write32 #x270 #xE5902064) ; 270: LDR R2, [R0, #0x64] ; HW_AHBPROT pre (0)
(starlet-sram-write32 #x274 #xE581201C) ; 274: STR R2, [R1, #0x1C] ; save ahbprot_pre
(starlet-sram-write32 #x278 #xE3E02000) ; 278: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x27C #xE5802064) ; 27C: STR R2, [R0, #0x64] ; unlock HW_AHBPROT
(starlet-sram-write32 #x280 #xE5902064) ; 280: LDR R2, [R0, #0x64] ; readback FFFFFFFFh
(starlet-sram-write32 #x284 #xE5812020) ; 284: STR R2, [R1, #0x20] ; save ahbprot_post
(starlet-sram-write32 #x288 #xE5908060) ; 288: LDR R8, [R0, #0x60] ; HW_SRNPROT pre (FFFFFFFFh)
(starlet-sram-write32 #x28C #xE5818024) ; 28C: STR R8, [R1, #0x24] ; save srnprot_pre
(starlet-sram-write32 #x290 #xE59F4134) ; 290: LDR R4, =0D400800h (3CCh)
(starlet-sram-write32 #x294 #xE59F5134) ; 294: LDR R5, =FFFF0800h (3D0h)
(starlet-sram-write32 #x298 #xE59F6138) ; 298: LDR R6, ='SRAM' (3D8h)
(starlet-sram-write32 #x29C #xE5846000) ; 29C: STR R6, [R4, #0] ; Bank 0 sentinel
(starlet-sram-write32 #x2A0 #xE5952000) ; 2A0: LDR R2, [R5, #0] ; read via FFFF0800h (Bank 0)
(starlet-sram-write32 #x2A4 #xE5812028) ; 2A4: STR R2, [R1, #0x28] ; save sram_bank0
(starlet-sram-write32 #x2A8 #xE59F7124) ; 2A8: LDR R7, =0D410800h (3D4h)
(starlet-sram-write32 #x2AC #xE59F6128) ; 2AC: LDR R6, ='ALT1' (3DCh)
(starlet-sram-write32 #x2B0 #xE5876000) ; 2B0: STR R6, [R7, #0] ; Bank 1 sentinel
(starlet-sram-write32 #x2B4 #xE3C89020) ; 2B4: BIC R9, R8, #0x20 ; clear SRNPROT.5
(starlet-sram-write32 #x2B8 #xE5809060) ; 2B8: STR R9, [R0, #0x60] ; switch FFFF0000h -> Bank 1
;; Mirror the 3 bank-switch trampoline instructions into Bank 1 (0D4102BCh..0D4102C4h).
(starlet-sram-write32 #x102BC #xE5952000) ; Bank 1 2BC: LDR R2, [R5, #0] ; read via FFFF0800h (Bank 1)
(starlet-sram-write32 #x102C0 #xE581202C) ; Bank 1 2C0: STR R2, [R1, #0x2C] ; save sram_bank1
(starlet-sram-write32 #x102C4 #xE5808060) ; Bank 1 2C4: STR R8, [R0, #0x60] ; restore HW_SRNPROT (Bank 0)
(starlet-sram-write32 #x2BC #xE5952000) ; 2BC: LDR R2, [R5, #0] ; read via FFFF0800h (Bank 1)
(starlet-sram-write32 #x2C0 #xE581202C) ; 2C0: STR R2, [R1, #0x2C] ; save sram_bank1
(starlet-sram-write32 #x2C4 #xE5808060) ; 2C4: STR R8, [R0, #0x60] ; restore HW_SRNPROT (Bank 0)
(starlet-sram-write32 #x2C8 #xE5902060) ; 2C8: LDR R2, [R0, #0x60] ; readback HW_SRNPROT post
(starlet-sram-write32 #x2CC #xE5812030) ; 2CC: STR R2, [R1, #0x30] ; save srnprot_post
(starlet-sram-write32 #x2D0 #xE3A02010) ; 2D0: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x2D4 #xE580200C) ; 2D4: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x2D8 #xE3A02101) ; 2D8: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x2DC #xE580203C) ; 2DC: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x2E0 #xE3E02000) ; 2E0: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x2E4 #xE5802194) ; 2E4: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x2E8 #xE321F053) ; 2E8: MSR CPSR_c, #0x53 ; SVC, I=0, F=1
(starlet-sram-write32 #x2EC #xE3A02000) ; 2EC: MOV R2, #0
(starlet-sram-write32 #x2F0 #xEE072F90) ; 2F0: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x2F4 #xEAFFFFFC) ; 2F4: B wfi_loop (2ECh)

;; Subroutine seeprom_read (340h..3B4h): R0=HW_BASE, R4=word addr -> R5=16-bit word.
(starlet-sram-write32 #x340 #xE3A06000) ; 340: MOV R6, #0 ; CS=0
(starlet-sram-write32 #x344 #xE58060E0) ; 344: STR R6, [R0, #0xE0] ; HW_GPIO_OUT
(starlet-sram-write32 #x348 #xE3842C03) ; 348: ORR R2, R4, #0x300 ; READ cmd
(starlet-sram-write32 #x34C #xE3A0300A) ; 34C: MOV R3, #10
(starlet-sram-write32 #x350 #xE3A06C04) ; 350: MOV R6, #0x400 ; CS=1
(starlet-sram-write32 #x354 #xE3120C02) ; 354: TST R2, #0x200
(starlet-sram-write32 #x358 #x13866C10) ; 358: ORRNE R6, R6, #0x1000 ; MOSI=1
(starlet-sram-write32 #x35C #xE58060E0) ; 35C: STR R6, [R0, #0xE0] ; CLK=0
(starlet-sram-write32 #x360 #xE3866C08) ; 360: ORR R6, R6, #0x800 ; CLK=1
(starlet-sram-write32 #x364 #xE58060E0) ; 364: STR R6, [R0, #0xE0] ; rising CLK
(starlet-sram-write32 #x368 #xE3C66C08) ; 368: BIC R6, R6, #0x800 ; CLK=0
(starlet-sram-write32 #x36C #xE58060E0) ; 36C: STR R6, [R0, #0xE0] ; falling CLK
(starlet-sram-write32 #x370 #xE1A02082) ; 370: LSL R2, R2, #1
(starlet-sram-write32 #x374 #xE2533001) ; 374: SUBS R3, R3, #1
(starlet-sram-write32 #x378 #x1AFFFFF4) ; 378: BNE rd_cmd (350h)
(starlet-sram-write32 #x37C #xE3A05000) ; 37C: MOV R5, #0
(starlet-sram-write32 #x380 #xE3A03010) ; 380: MOV R3, #16
(starlet-sram-write32 #x384 #xE3A06C0C) ; 384: MOV R6, #0xC00 ; CS=1, CLK=1
(starlet-sram-write32 #x388 #xE58060E0) ; 388: STR R6, [R0, #0xE0]
(starlet-sram-write32 #x38C #xE59070E8) ; 38C: LDR R7, [R0, #0xE8] ; HW_GPIO_IN
(starlet-sram-write32 #x390 #xE1A05085) ; 390: LSL R5, R5, #1
(starlet-sram-write32 #x394 #xE3170C20) ; 394: TST R7, #0x2000 ; MISO
(starlet-sram-write32 #x398 #x13855001) ; 398: ORRNE R5, R5, #1
(starlet-sram-write32 #x39C #xE3A06C04) ; 39C: MOV R6, #0x400 ; CS=1, CLK=0
(starlet-sram-write32 #x3A0 #xE58060E0) ; 3A0: STR R6, [R0, #0xE0]
(starlet-sram-write32 #x3A4 #xE2533001) ; 3A4: SUBS R3, R3, #1
(starlet-sram-write32 #x3A8 #x1AFFFFF5) ; 3A8: BNE rd_data (384h)
(starlet-sram-write32 #x3AC #xE3A06000) ; 3AC: MOV R6, #0 ; CS=0
(starlet-sram-write32 #x3B0 #xE58060E0) ; 3B0: STR R6, [R0, #0xE0]
(starlet-sram-write32 #x3B4 #xE12FFF1E) ; 3B4: BX LR

;; Literal pool (3C0h..3DCh):
(starlet-sram-write32 #x3C0 #x0D800000) ; 3C0: LIT HW_BASE
(starlet-sram-write32 #x3C4 #x00005000) ; 3C4: LIT MEM1_DATA
(starlet-sram-write32 #x3C8 #x0D8B4000) ; 3C8: LIT DDR_BASE
(starlet-sram-write32 #x3CC #x0D400800) ; 3CC: LIT SRAM_LO
(starlet-sram-write32 #x3D0 #xFFFF0800) ; 3D0: LIT SRAM_HI
(starlet-sram-write32 #x3D4 #x0D410800) ; 3D4: LIT SRAM_ALT
(starlet-sram-write32 #x3D8 #x5352414D) ; 3D8: LIT 'SRAM'
(starlet-sram-write32 #x3DC #x414C5431) ; 3DC: LIT 'ALT1'

;; 2. Broadway external interrupt handler at physical 00000500h (runs in real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00005040h)
    (li 8 0)
    (lwbrx 12 11 8)                      ; ipc_ack (LE->BE) = [00005040h]
    (li 8 8)
    (stwbrx 12 11 8)                     ; save status_irq at 00005048h (LE)
    (li 9 1)
    (li 8 4)
    (stwbrx 9 11 8)                      ; ipc_done = 1 at 00005044h (LE)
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
         ;; Send IPC ping pointing to MEM1 mailbox PA 00005040h.
         (li 6 #x5040)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 00005040h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         ;; Cached MEM1 base (EA 80005000h -> PA 00005000h).
         (lis 5 #x8000) (ori 5 5 #x5000)
         wait
         (li 8 #x44)
         (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait)
         ;; Reload base reg after 0x500 external interrupt.
         (lis 5 #x8000) (ori 5 5 #x5000)
         ;; Verify IPC ACK and status_irq == A5A50242h.
         (li 8 #x40) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0242)
         (cmpw 7 9) (bne fail)
         (li 8 #x48) (lwbrx 7 5 8)
         (cmpw 7 9) (bne fail)
         ;; Verify 93C56 SEEPROM words 0..3 (LE).
         (li 8 #x00) (lwbrx 7 5 8)
         (li 9 #x5345) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 5 8)
         (li 9 #x0242) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #x0000) (ori 9 9 #xBEEF) (cmpw 7 9) (bne fail)
         (li 8 #x0C) (lwbrx 7 5 8)
         (lis 9 #x0000) (ori 9 9 #xCAFE) (cmpw 7 9) (bne fail)
         ;; Verify DDR controller sticky bits & prot (LE).
         (li 8 #x10) (lwbrx 7 5 8)
         (cmpwi 7 #xA1) (bne fail)
         (li 8 #x14) (lwbrx 7 5 8)
         (cmpwi 7 #x55) (bne fail)
         (li 8 #x18) (lwbrx 7 5 8)
         (li 9 #x1234) (cmpw 7 9) (bne fail)
         ;; Verify HW_AHBPROT pre=0 / post=FFFFFFFFh (LE).
         (li 8 #x1C) (lwbrx 7 5 8)
         (cmpwi 7 0) (bne fail)
         (li 8 #x20) (lwbrx 7 5 8)
         (cmpwi 7 -1) (bne fail)
         ;; Verify HW_SRNPROT & SRAM Bank 0/1 aliasing sentinels (LE).
         (li 8 #x24) (lwbrx 7 5 8)
         (cmpwi 7 -1) (bne fail)
         (li 8 #x28) (lwbrx 7 5 8)
         (lis 9 #x5352) (ori 9 9 #x414D) (cmpw 7 9) (bne fail)
         (li 8 #x2C) (lwbrx 7 5 8)
         (lis 9 #x414C) (ori 9 9 #x5431) (cmpw 7 9) (bne fail)
         (li 8 #x30) (lwbrx 7 5 8)
         (cmpwi 7 -1) (bne fail)
         ;; Verify HW_BOOT0 readback == 1000h (LE).
         (li 8 #x34) (lwbrx 7 5 8)
         (li 9 #x1000) (cmpw 7 9) (bne fail)
         ;; Stamp verify = 600D0242h.
         (lis 9 #x600D) (ori 9 9 #x0242)
         (stw 9 #x4C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0242)
         (stw 9 #x4C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet completes MEM1 I/O).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

(format t "seeprom0-3: ~4,'0X ~4,'0X ~4,'0X ~4,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C))
(format t "ddr: init ~8,'0X phy ~8,'0X prot ~8,'0X~%"
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018))
(format t "prot: boot0 ~8,'0X ahb-pre ~8,'0X ahb-post ~8,'0X srn-pre ~8,'0X srn-post ~8,'0X~%"
        (mem1-read32-le #x00005034)
        (mem1-read32-le #x0000501C)
        (mem1-read32-le #x00005020)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005030))
(format t "sram-alias: bank0 ~8,'0X bank1 ~8,'0X~%"
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x00005044)
        (sys.gc::gc-read32 #x0000504C)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
