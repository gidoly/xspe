;;;; starlet_lle_batch93.lisp - Wii LLE Batch 93: Coupled live Starlet Boot0 -> Boot1 -> Boot2/IOS
;;;; boot chain + Hollywood HW_MEM_PROT / HW_AHBPROT / HW_RESETS / HW_CLOCKS / HW_COMPAT audit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)

;; Configure Broadway IBAT0/DBAT0 (80000000h -> MEM1 00000000h) and start at 80003100h.
(let ((cpu sys.gc::*cpu*))
  (setf (aref (sys.gc::ppu-spr cpu) 528) #x80001FFF  ; IBAT0U
        (aref (sys.gc::ppu-spr cpu) 529) #x00000002  ; IBAT0L
        (aref (sys.gc::ppu-spr cpu) 536) #x80001FFF  ; DBAT0U
        (aref (sys.gc::ppu-spr cpu) 537) #x00000002  ; DBAT0L
        (sys.gc::ppu-msr cpu) #x00000030             ; IR | DR
        (sys.gc::ppu-pc cpu)  #x80003100
        (aref (sys.gc::ppu-gpr cpu) 3) 0))

;; Minimal Broadway PPC32 stub at 80003100h (PA 00003100h):
;;   lis r4, 0x9000       ; 3C809000
;;   ori r4, r4, 0x8000   ; 60848000 (MEM2 public VA -> PA 10008000h)
;;   lwz r3, 0(r4)        ; 80640000 (BE read of LE CAFEBABEh -> BEBAFECAh)
;;   b .                  ; 48000000
(sys.gc::gc-write32 #x00003100 #x3C809000)
(sys.gc::gc-write32 #x00003104 #x60848000)
(sys.gc::gc-write32 #x00003108 #x80640000)
(sys.gc::gc-write32 #x0000310C #x48000000)

;; Seed OTP slot 3 and 93C56 SEEPROM word 2.
(starlet-set-otp-word 3 #xBEEF0003)
(starlet-set-seeprom-word 2 #x5AA5)

;; Hold Broadway in reset via HW_RESETS active-low RSTB_CPU (bit 4) and SRSTB_CPU (bit 5).
(sys.gc::hw-write32 #x194 #xFFFFFFCF)

;; Clear Starlet boot state words at SRAM 0D401000h.
(dotimes (i 8)
  (starlet-sram-write32 (+ #x1000 (ash i 2)) 0))

;; Seed 64-byte SHA-1 padded Boot1 payload ("WII-BOOT1-STAGE-OK") at SRAM 0D400400h.
;; Expected FIPS 180-4 SHA-1 H0 = 91172E7Ch.
(dotimes (i 64)
  (starlet-sram-write8 (+ #x0400 i) 0))
(starlet-sram-write8 #x0400 #x57) ; W
(starlet-sram-write8 #x0401 #x49) ; I
(starlet-sram-write8 #x0402 #x49) ; I
(starlet-sram-write8 #x0403 #x2D) ; -
(starlet-sram-write8 #x0404 #x42) ; B
(starlet-sram-write8 #x0405 #x4F) ; O
(starlet-sram-write8 #x0406 #x4F) ; O
(starlet-sram-write8 #x0407 #x54) ; T
(starlet-sram-write8 #x0408 #x31) ; 1
(starlet-sram-write8 #x0409 #x2D) ; -
(starlet-sram-write8 #x040A #x53) ; S
(starlet-sram-write8 #x040B #x54) ; T
(starlet-sram-write8 #x040C #x41) ; A
(starlet-sram-write8 #x040D #x47) ; G
(starlet-sram-write8 #x040E #x45) ; E
(starlet-sram-write8 #x040F #x2D) ; -
(starlet-sram-write8 #x0410 #x4F) ; O
(starlet-sram-write8 #x0411 #x4B) ; K
(starlet-sram-write8 #x0412 #x80) ; pad
(starlet-sram-write8 #x043F #x90) ; 18 * 8 = 144 (0x90) bits

;; Stage 0: Boot0 ROM at FFFF0000h (read-only while HW_BOOT0 bit 12 is clear).
;; Reads OTP[3], hashes Boot1 payload via HW_SHA, locks sticky HW_BOOT0 bit 12,
;; attempts to clear bit 12, and branches to Boot1 trampoline in low SRAM (0D400200h).
(starlet-boot0-write32 #x00 #xE59F10B8) ; LDR R1, =HW_OTP_CMD
(starlet-boot0-write32 #x04 #xE59F20BC) ; LDR R2, =80000003h
(starlet-boot0-write32 #x08 #xE5812000) ; STR R2, [R1]
(starlet-boot0-write32 #x0C #xE59F10B0) ; LDR R1, =HW_OTP_DATA
(starlet-boot0-write32 #x10 #xE5910000) ; LDR R0, [R1]
(starlet-boot0-write32 #x14 #xE59F90B0) ; LDR R9, =STATE_BASE (0D401000h)
(starlet-boot0-write32 #x18 #xE5890000) ; STR R0, [R9, #0x00] (otp3)
(starlet-boot0-write32 #x1C #xE59F40AC) ; LDR R4, =HW_SHA_CTRL (0D030000h)
(starlet-boot0-write32 #x20 #xE59F00AC) ; LDR R0, =BOOT1_PAYLOAD_PA
(starlet-boot0-write32 #x24 #xE5840004) ; STR R0, [R4, #0x04] (HW_SHA_SRC)
(starlet-boot0-write32 #x28 #xE59F00A8) ; LDR R0, =SHA_H0
(starlet-boot0-write32 #x2C #xE5840008) ; STR R0, [R4, #0x08]
(starlet-boot0-write32 #x30 #xE59F00A4) ; LDR R0, =SHA_H1
(starlet-boot0-write32 #x34 #xE584000C) ; STR R0, [R4, #0x0C]
(starlet-boot0-write32 #x38 #xE59F00A0) ; LDR R0, =SHA_H2
(starlet-boot0-write32 #x3C #xE5840010) ; STR R0, [R4, #0x10]
(starlet-boot0-write32 #x40 #xE59F009C) ; LDR R0, =SHA_H3
(starlet-boot0-write32 #x44 #xE5840014) ; STR R0, [R4, #0x14]
(starlet-boot0-write32 #x48 #xE59F0098) ; LDR R0, =SHA_H4
(starlet-boot0-write32 #x4C #xE5840018) ; STR R0, [R4, #0x18]
(starlet-boot0-write32 #x50 #xE59F0094) ; LDR R0, =80000000h (EXEC 1 blk)
(starlet-boot0-write32 #x54 #xE5840000) ; STR R0, [R4, #0x00]
(starlet-boot0-write32 #x58 #xE5940008) ; LDR R0, [R4, #0x08] (H0)
(starlet-boot0-write32 #x5C #xE5890004) ; STR R0, [R9, #0x04] (sha0)
(starlet-boot0-write32 #x60 #xE59F1088) ; LDR R1, =HW_BOOT0
(starlet-boot0-write32 #x64 #xE59F0088) ; LDR R0, =1000h
(starlet-boot0-write32 #x68 #xE5810000) ; STR R0, [R1] (lock HW_BOOT0 bit 12 -> FFFF0000h switches to SRAM)
;; Mirror post-lock instructions in Starlet SRAM at +6Ch..+78h (and literal +F8h) so fall-through executes cleanly.
(starlet-sram-write32  #x6C #xE3A00000) ; MOV R0, #0
(starlet-sram-write32  #x70 #xE5810000) ; STR R0, [R1] (attempt clear sticky bit 12)
(starlet-sram-write32  #x74 #xE59F007C) ; LDR R0, =BOOT1_TRAMP_PA (0D400200h)
(starlet-sram-write32  #x78 #xE12FFF10) ; BX R0
(starlet-sram-write32  #xF8 #x0D400200) ; BOOT1_TRAMP_PA

;; Boot0 literal pool at FFFF00C0h.
(starlet-boot0-write32 #xC0 #x0D8001EC) ; HW_OTP_CMD
(starlet-boot0-write32 #xC4 #x0D8001F0) ; HW_OTP_DATA
(starlet-boot0-write32 #xC8 #x80000003) ; OTP_CMD_READ_SLOT3
(starlet-boot0-write32 #xCC #x0D401000) ; STATE_BASE
(starlet-boot0-write32 #xD0 #x0D030000) ; HW_SHA_CTRL
(starlet-boot0-write32 #xD4 #x0D400400) ; BOOT1_PAYLOAD_PA
(starlet-boot0-write32 #xD8 #x67452301) ; SHA_H0
(starlet-boot0-write32 #xDC #xEFCDAB89) ; SHA_H1
(starlet-boot0-write32 #xE0 #x98BADCFE) ; SHA_H2
(starlet-boot0-write32 #xE4 #x10325476) ; SHA_H3
(starlet-boot0-write32 #xE8 #xC3D2E1F0) ; SHA_H4
(starlet-boot0-write32 #xEC #x80000000) ; SHA_EXEC_1BLK
(starlet-boot0-write32 #xF0 #x0D80018C) ; HW_BOOT0
(starlet-boot0-write32 #xF4 #x00001000) ; BOOT0_DISABLE_BIT12
(starlet-boot0-write32 #xF8 #x0D400200) ; BOOT1_TRAMP_PA

;; Stage 1: Boot1 low-SRAM trampoline at 0D400200h (SRAM offset 0200h).
(starlet-sram-write32 #x0200 #xE59F9038) ; LDR R9, =STATE_BASE
(starlet-sram-write32 #x0204 #xE59F0038) ; LDR R0, =BOOT1_MARKER
(starlet-sram-write32 #x0208 #xE5890008) ; STR R0, [R9, #0x08]
(starlet-sram-write32 #x020C #xE59F0034) ; LDR R0, =BOOT2_IOS_PA
(starlet-sram-write32 #x0210 #xE12FFF10) ; BX R0
(starlet-sram-write32 #x0240 #x0D401000) ; STATE_BASE
(starlet-sram-write32 #x0244 #xB0010001) ; BOOT1_MARKER
(starlet-sram-write32 #x0248 #x10000000) ; BOOT2_IOS_PA

;; Stage 2: Boot2/IOS in MEM2 at 10000000h.
;; Protects MEM2 13400000h..13FFFFFFh, locks HW_AHBPROT.PPC=0, configures HW_CLOCKS/HW_COMPAT,
;; signals IPC Y1|IY1, and releases Broadway from reset via HW_RESETS.
(mem-write 32 #x10000000 #xE59F9078 :le) ; LDR R9, =STATE_BASE
(mem-write 32 #x10000004 #xE59F0078 :le) ; LDR R0, =BOOT2_MARKER
(mem-write 32 #x10000008 #xE589000C :le) ; STR R0, [R9, #0x0C]
(mem-write 32 #x1000000C #xE59F1074 :le) ; LDR R1, =MEM2_SEC_PA
(mem-write 32 #x10000010 #xE59F0074 :le) ; LDR R0, =1055EC00h
(mem-write 32 #x10000014 #xE5810000 :le) ; STR R0, [R1]
(mem-write 32 #x10000018 #xE59F1070 :le) ; LDR R1, =MEM2_PUB_PA
(mem-write 32 #x1000001C #xE59F0070 :le) ; LDR R0, =CAFEBABEh
(mem-write 32 #x10000020 #xE5810000 :le) ; STR R0, [R1]
(mem-write 32 #x10000024 #xE59F106C :le) ; LDR R1, =MEM_DDR_BASE
(mem-write 32 #x10000028 #xE59F006C :le) ; LDR R0, =13FF1340h
(mem-write 32 #x1000002C #xE581000C :le) ; STR R0, [R1, #0x0C] (MEM_PROT_START/END)
(mem-write 32 #x10000030 #xE59F0068 :le) ; LDR R0, =00010055h
(mem-write 32 #x10000034 #xE5810008 :le) ; STR R0, [R1, #0x08] (MEM_PROT enable)
(mem-write 32 #x10000038 #xE59F1064 :le) ; LDR R1, =HW_BASE
(mem-write 32 #x1000003C #xE59F0064 :le) ; LDR R0, =00200001h
(mem-write 32 #x10000040 #xE5810064 :le) ; STR R0, [R1, #0x64] (HW_AHBPROT)
(mem-write 32 #x10000044 #xE59F0060 :le) ; LDR R0, =00000123h
(mem-write 32 #x10000048 #xE5810190 :le) ; STR R0, [R1, #0x190] (HW_CLOCKS)
(mem-write 32 #x1000004C #xE59F005C :le) ; LDR R0, =00000456h
(mem-write 32 #x10000050 #xE5810198 :le) ; STR R0, [R1, #0x198] (HW_COMPAT)
(mem-write 32 #x10000054 #xE59F0058 :le) ; LDR R0, =00000014h
(mem-write 32 #x10000058 #xE581000C :le) ; STR R0, [R1, #0x0C] (HW_IPC_ARMCTRL)
(mem-write 32 #x1000005C #xE59F0054 :le) ; LDR R0, =FFFFFFFFh
(mem-write 32 #x10000060 #xE5810194 :le) ; STR R0, [R1, #0x194] (HW_RESETS)
(mem-write 32 #x10000064 #xE59F0050 :le) ; LDR R0, =D00E0093h
(mem-write 32 #x10000068 #xE5890010 :le) ; STR R0, [R9, #0x10] (done)
(mem-write 32 #x1000006C #xEAFFFFFE :le) ; B .

;; Boot2 literal pool at 10000080h.
(mem-write 32 #x10000080 #x0D401000 :le) ; STATE_BASE
(mem-write 32 #x10000084 #xB0020002 :le) ; BOOT2_MARKER
(mem-write 32 #x10000088 #x13400000 :le) ; MEM2_SEC_PA
(mem-write 32 #x1000008C #x1055EC00 :le) ; MEM2_SEC_VAL
(mem-write 32 #x10000090 #x10008000 :le) ; MEM2_PUB_PA
(mem-write 32 #x10000094 #xCAFEBABE :le) ; MEM2_PUB_VAL
(mem-write 32 #x10000098 #x0D8B4200 :le) ; MEM_DDR_BASE
(mem-write 32 #x1000009C #x13FF1340 :le) ; MEM_PROT_RANGE (1340..13FF)
(mem-write 32 #x100000A0 #x00010055 :le) ; MEM_PROT_ENABLE
(mem-write 32 #x100000A4 #x0D800000 :le) ; HW_BASE
(mem-write 32 #x100000A8 #x00200001 :le) ; AHBPROT_LOCKED (MEM|EHCI, PPC=0)
(mem-write 32 #x100000AC #x00000123 :le) ; HW_CLOCKS_VAL
(mem-write 32 #x100000B0 #x00000456 :le) ; HW_COMPAT_VAL
(mem-write 32 #x100000B4 #x00000014 :le) ; IPC_ARMCTRL_Y1_IY1
(mem-write 32 #x100000B8 #xFFFFFFFF :le) ; HW_RESETS_RELEASE_PPC
(mem-write 32 #x100000BC #xD00E0093 :le) ; DONE_MARKER

;; Phase 1: Broadway held in reset while Starlet runs Boot0.
(starlet-step-dual 1 20)
(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (pc-held (sys.gc::ppu-pc sys.gc::*cpu*)))
  (declare (type u32 rst-before pc-held))

  ;; Phase 2: Starlet finishes Boot0 -> Boot1 -> Boot2/IOS and releases Broadway.
  (starlet-step 80)

  ;; Phase 3: Coupled dual-CPU step runs Broadway stub reading public MEM2.
  (starlet-step-dual 8 4)

  ;; Verify Broadway with HW_AHBPROT.PPC=0 cannot overwrite HW_CLOCKS, HW_COMPAT, or HW_RESETS.
  (sys.gc::hw-write32 #x190 #xDEADBEEF)
  (sys.gc::hw-write32 #x198 #xCAFEBABE)
  (sys.gc::hw-write32 #x194 #x00000000)

  (format t "boot-chain: otp=~8,'0X sha0=~8,'0X boot0=~8,'0X b1=~8,'0X b2=~8,'0X done=~8,'0X~%"
          (starlet-sram-read32 #x1000)
          (starlet-sram-read32 #x1004)
          (sys.gc::hw-read32-raw #x18C)
          (starlet-sram-read32 #x1008)
          (starlet-sram-read32 #x100C)
          (starlet-sram-read32 #x1010))
  (format t "hw-prot: resets=~8,'0X clocks=~8,'0X compat=~8,'0X ahbprot=~8,'0X memprot=~8,'0X memrange=~8,'0X~%"
          (sys.gc::hw-read32-raw #x194)
          (sys.gc::hw-read32-raw #x190)
          (sys.gc::hw-read32-raw #x198)
          (sys.gc::hw-read32-raw #x064)
          (sys.gc::hw-read32-raw #xB4208)
          (sys.gc::hw-read32-raw #xB420C))
  (format t "ahb-gate: clocks-after=~8,'0X compat-after=~8,'0X resets-after=~8,'0X~%"
          (sys.gc::hw-read32-raw #x190)
          (sys.gc::hw-read32-raw #x198)
          (sys.gc::hw-read32-raw #x194))
  (format t "mem-prot: starlet-sec=~8,'0X ppc-sec=~8,'0X ppc-pub=~8,'0X~%"
          (starlet-phys-read32 #x13400000)
          (sys.gc::hw-ppc-mem2-read32 #x13400000)
          (sys.gc::hw-ppc-mem2-read32 #x10008000))
  (format t "broadway-ipc: in-reset=~D held-pc=~8,'0X released=~D ipc-ppc=~8,'0X ppc-r3=~8,'0X~%"
          rst-before
          pc-held
          (if (sys.gc::hw-ppc-in-reset-p) 0 1)
          (sys.gc::hw-read32-raw #x004)
          (aref (sys.gc::ppu-gpr sys.gc::*cpu*) 3))
  (format t "seeprom: w2=~4,'0X~%"
          (sys.gc::hw-get-seeprom-word 2))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
