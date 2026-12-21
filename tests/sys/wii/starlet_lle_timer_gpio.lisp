;;;; starlet_lle_timer_gpio.lisp - Wii LLE Slice 7: HW_TIMER/HW_ALARM IRQ, Starlet GPIO 93C56 SEEPROM bit-bang, and AHB/AIP/COMPAT protection registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)

;; Disable boot0 ROM so Starlet executes internal SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)
;; Hold Broadway in reset while Starlet runs under starlet-step-dual.
(sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30))

;;; ==== Test 1: ARM926EJ-S HW_TIMER / HW_ALARM IRQ (+hw-irq-timer+ bit 0) ====
;; Vector table at FFFF0000h:
(starlet-sram-write32 #x00 #xEA00000E)  ; Reset -> FFFF0040h
(starlet-sram-write32 #x04 #xEAFFFFFE)  ; UND   -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE)  ; SVC   -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE)  ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE)  ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)  ; rsvd  -> B .
(starlet-sram-write32 #x18 #xEA000018)  ; IRQ   -> FFFF0080h
(starlet-sram-write32 #x1C #xEAFFFFFE)  ; FIQ   -> B .

;; Reset handler at FFFF0040h:
;;   enable +hw-irq-timer+ in HW_ARMIRQMASK, set HW_ALARM = HW_TIMER + 2, clear CPSR.I, WFI loop
(starlet-sram-write32 #x40 #xE59F002C)  ; LDR R0, [PC, #0x2C]   ; -> 0D800000h
(starlet-sram-write32 #x44 #xE3A01001)  ; MOV R1, #1            ; +hw-irq-timer+
(starlet-sram-write32 #x48 #xE5801038)  ; STR R1, [R0, #0x38]   ; W1C HW_ARMIRQFLAG
(starlet-sram-write32 #x4C #xE580103C)  ; STR R1, [R0, #0x3C]   ; HW_ARMIRQMASK = bit 0
(starlet-sram-write32 #x50 #xE5902010)  ; LDR R2, [R0, #0x10]   ; read HW_TIMER
(starlet-sram-write32 #x54 #xE2822002)  ; ADD R2, R2, #2        ; alarm = HW_TIMER + 2
(starlet-sram-write32 #x58 #xE5802014)  ; STR R2, [R0, #0x14]   ; write HW_ALARM
(starlet-sram-write32 #x5C #xE321F053)  ; MSR CPSR_c, #0x53     ; SVC, IRQ enabled
(starlet-sram-write32 #x60 #xE3A03000)  ; MOV R3, #0
(starlet-sram-write32 #x64 #xEE073F90)  ; MCR p15,0,R3,c7,c0,4  ; WFI
(starlet-sram-write32 #x68 #xEAFFFFFD)  ; B FFFF0064h
(starlet-sram-write32 #x74 #x0D800000)  ; Hollywood MMIO base

;; IRQ handler at FFFF0080h:
;;   read HW_ARMIRQFLAG -> SRAM[800h], bump count SRAM[804h], W1C ack, read post-ack -> SRAM[808h], return
(starlet-sram-write32 #x80 #xE59F0024)  ; LDR R0, [PC, #0x24]   ; -> 0D800000h
(starlet-sram-write32 #x84 #xE5901038)  ; LDR R1, [R0, #0x38]   ; HW_ARMIRQFLAG
(starlet-sram-write32 #x88 #xE59F2020)  ; LDR R2, [PC, #0x20]   ; -> 0D400800h
(starlet-sram-write32 #x8C #xE5821000)  ; STR R1, [R2, #0x00]   ; observed flag
(starlet-sram-write32 #x90 #xE5923004)  ; LDR R3, [R2, #0x04]   ; count
(starlet-sram-write32 #x94 #xE2833001)  ; ADD R3, R3, #1
(starlet-sram-write32 #x98 #xE5823004)  ; STR R3, [R2, #0x04]
(starlet-sram-write32 #x9C #xE5801038)  ; STR R1, [R0, #0x38]   ; W1C ack
(starlet-sram-write32 #xA0 #xE5901038)  ; LDR R1, [R0, #0x38]   ; post-ack flag
(starlet-sram-write32 #xA4 #xE5821008)  ; STR R1, [R2, #0x08]
(starlet-sram-write32 #xA8 #xE25EF004)  ; SUBS PC, LR, #4
(starlet-sram-write32 #xAC #x0D800000)  ; Hollywood MMIO base
(starlet-sram-write32 #xB0 #x0D400800)  ; Scratch SRAM base

(setq sys.gc::*now* 0)
(sys.gc::hw-write32 #x010 #x00000100)
(starlet-step 12)
(let ((pre-halt (arm-halted *starlet*))
      (alarm (sys.gc::hw-read32 #x014)))
  ;; 1024 core cycles = 2.66 HW_TIMER ticks (>= 2 ticks -> fires HW_ALARM)
  (starlet-step-dual 1024 1)
  (format t "timer-irq: pre-halt ~D alarm ~8,'0X flag ~8,'0X count ~D post ~8,'0X line ~D~%"
          pre-halt
          alarm
          (starlet-sram-read32 #x800)
          (starlet-sram-read32 #x804)
          (starlet-sram-read32 #x808)
          (arm-irq-line *starlet*)))

;;; ==== Tests 2 & 3: Starlet 93C56 SEEPROM Bit-Bang Read & AHB/AIP/COMPAT Registers ====
(starlet-set-seeprom-word 5 #xBEEF)
(starlet-set-seeprom-word 17 #x1234)

;; Subroutine seeprom_read at FFFF0100h (R0=0D800000h, R4=7-bit word addr -> R5=16-bit word):
(starlet-sram-write32 #x100 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x104 #xE58010E0) ; STR R1, [R0, #0xE0]   ; CS=0
(starlet-sram-write32 #x108 #xE3842C03) ; ORR R2, R4, #0x300    ; READ cmd (110 + 7-bit addr)
(starlet-sram-write32 #x10C #xE3A0300A) ; MOV R3, #10           ; 10 command bits
(starlet-sram-write32 #x110 #xE3A01B01) ; MOV R1, #0x400        ; CS=1
(starlet-sram-write32 #x114 #xE3120C02) ; TST R2, #0x200        ; bit 9
(starlet-sram-write32 #x118 #x13811B04) ; ORRNE R1, R1, #0x1000 ; MOSI=1
(starlet-sram-write32 #x11C #xE58010E0) ; STR R1, [R0, #0xE0]   ; CS=1, CLK=0, MOSI=bit
(starlet-sram-write32 #x120 #xE3811B02) ; ORR R1, R1, #0x800    ; CLK=1
(starlet-sram-write32 #x124 #xE58010E0) ; STR R1, [R0, #0xE0]   ; rising CLK edge
(starlet-sram-write32 #x128 #xE3C11B02) ; BIC R1, R1, #0x800    ; CLK=0
(starlet-sram-write32 #x12C #xE58010E0) ; STR R1, [R0, #0xE0]   ; falling CLK edge
(starlet-sram-write32 #x130 #xE1A02082) ; MOV R2, R2, LSL #1
(starlet-sram-write32 #x134 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x138 #x1AFFFFF4) ; BNE FFFF0110h
(starlet-sram-write32 #x13C #xE3A05000) ; MOV R5, #0
(starlet-sram-write32 #x140 #xE3A03010) ; MOV R3, #16           ; 16 data bits
(starlet-sram-write32 #x144 #xE3A01B03) ; MOV R1, #0xC00        ; CS=1, CLK=1 (rising edge)
(starlet-sram-write32 #x148 #xE58010E0) ; STR R1, [R0, #0xE0]
(starlet-sram-write32 #x14C #xE59060E8) ; LDR R6, [R0, #0xE8]   ; read HW_GPIO_IN
(starlet-sram-write32 #x150 #xE1A05085) ; MOV R5, R5, LSL #1
(starlet-sram-write32 #x154 #xE3160B08) ; TST R6, #0x2000       ; MISO (bit 13)
(starlet-sram-write32 #x158 #x13855001) ; ORRNE R5, R5, #1
(starlet-sram-write32 #x15C #xE3A01B01) ; MOV R1, #0x400        ; CS=1, CLK=0
(starlet-sram-write32 #x160 #xE58010E0) ; STR R1, [R0, #0xE0]
(starlet-sram-write32 #x164 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x168 #x1AFFFFF5) ; BNE FFFF0144h
(starlet-sram-write32 #x16C #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x170 #xE58010E0) ; STR R1, [R0, #0xE0]   ; CS=0
(starlet-sram-write32 #x174 #xE12FFF1E) ; BX LR

;; Main test stub at FFFF0180h:
(starlet-sram-write32 #x180 #xE59F0060) ; LDR R0, [PC, #0x60]   ; -> 0D800000h
(starlet-sram-write32 #x184 #xE59F7060) ; LDR R7, [PC, #0x60]   ; -> 0D400800h
(starlet-sram-write32 #x188 #xE3A01B07) ; MOV R1, #0x1C00       ; CS|CLK|MOSI output, MISO input
(starlet-sram-write32 #x18C #xE58010E4) ; STR R1, [R0, #0xE4]   ; HW_GPIO_DIR
(starlet-sram-write32 #x190 #xE3A04005) ; MOV R4, #5
(starlet-sram-write32 #x194 #xEBFFFFD9) ; BL FFFF0100h
(starlet-sram-write32 #x198 #xE5875010) ; STR R5, [R7, #0x10]   ; word 5
(starlet-sram-write32 #x19C #xE3A04011) ; MOV R4, #17
(starlet-sram-write32 #x1A0 #xEBFFFFD6) ; BL FFFF0100h
(starlet-sram-write32 #x1A4 #xE5875014) ; STR R5, [R7, #0x14]   ; word 17
(starlet-sram-write32 #x1A8 #xE5901064) ; LDR R1, [R0, #0x64]   ; HW_AHBPROT reset
(starlet-sram-write32 #x1AC #xE5871020) ; STR R1, [R7, #0x20]
(starlet-sram-write32 #x1B0 #xE59F1038) ; LDR R1, [PC, #0x38]   ; -> 0000A55Ah
(starlet-sram-write32 #x1B4 #xE5801064) ; STR R1, [R0, #0x64]   ; write HW_AHBPROT
(starlet-sram-write32 #x1B8 #xE5901064) ; LDR R1, [R0, #0x64]   ; readback HW_AHBPROT
(starlet-sram-write32 #x1BC #xE5871024) ; STR R1, [R7, #0x24]
(starlet-sram-write32 #x1C0 #xE59F102C) ; LDR R1, [PC, #0x2C]   ; -> 00000001h
(starlet-sram-write32 #x1C4 #xE5801070) ; STR R1, [R0, #0x70]   ; write HW_AIPPROT
(starlet-sram-write32 #x1C8 #xE5901070) ; LDR R1, [R0, #0x70]   ; readback HW_AIPPROT
(starlet-sram-write32 #x1CC #xE5871028) ; STR R1, [R7, #0x28]
(starlet-sram-write32 #x1D0 #xE59F1020) ; LDR R1, [PC, #0x20]   ; -> 00000101h
(starlet-sram-write32 #x1D4 #xE5801180) ; STR R1, [R0, #0x180]  ; write HW_COMPAT (0D800180h)
(starlet-sram-write32 #x1D8 #xE5901180) ; LDR R1, [R0, #0x180]  ; readback HW_COMPAT
(starlet-sram-write32 #x1DC #xE587102C) ; STR R1, [R7, #0x2C]
(starlet-sram-write32 #x1E0 #xEAFFFFFE) ; B .
(starlet-sram-write32 #x1E8 #x0D800000)
(starlet-sram-write32 #x1EC #x0D400800)
(starlet-sram-write32 #x1F0 #x0000A55A)
(starlet-sram-write32 #x1F4 #x00000001)
(starlet-sram-write32 #x1F8 #x00000101)

(setf (arm-halted *starlet*) 0
      (arm-cpsr *starlet*) #xD3
      (arm-pc *starlet*) #xFFFF0180)
(starlet-step 1000)

(format t "seeprom: w5 ~4,'0X w17 ~4,'0X~%"
        (starlet-sram-read32 #x810)
        (starlet-sram-read32 #x814))
(format t "prot: ahb-rst ~8,'0X ahb-rw ~8,'0X aip-rw ~8,'0X compat-rw ~8,'0X unmapped ~D~%"
        (starlet-sram-read32 #x820)
        (starlet-sram-read32 #x824)
        (starlet-sram-read32 #x828)
        (starlet-sram-read32 #x82C)
        *starlet-unmapped*)
