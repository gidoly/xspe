;;;; starlet_lle_batch100.lisp - Wii LLE Batch 100 (Milestone): Coupled live Starlet + Broadway
;;;; 2-stage IOS reload cycle and full Hollywood subsystem verification.
;;;; Stage 1 (IOS A): OTP, SEEPROM, HW_BOOT0 lock, HW_IPC, HW_AES, HW_SHA, HW_SDHC0 DMA -> 10510001h.
;;;; Reload: starlet-reset unlocks HW_BOOT0, clears HW_ARMIRQFLAG/MASK and HW_MEM_PROT, preserves Broadway.
;;;; Stage 2 (IOS B): HW_DI, HW_NAND Read ID, HW_GPIO, HW_MEM_PROT, HW_AHBPROT unlock -> 10520002h.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Seed deterministic subsystem fixtures:
;;   SEEPROM word 0 = 5A3Ch
;;   HW_AES src (10011000h) = 02015AA5h (LE)
;;   HW_SHA src (10011200h) = 64 zero bytes -> H0 = 92B404E5h
;;   HW_SDHC0 card offset 0 = 31304453h ("SD01" LE)
(sys.gc::hw-set-seeprom-word 0 #x5A3C)
(dotimes (i #x200)
  (mem-write 32 (+ #x10010000 (ash i 2)) 0 :le))
(mem-write 32 #x10011000 #x02015AA5 :le)
(setf (aref sys.gc::*hw-sdhc-data* 0) #x53
      (aref sys.gc::*hw-sdhc-data* 1) #x44
      (aref sys.gc::*hw-sdhc-data* 2) #x30
      (aref sys.gc::*hw-sdhc-data* 3) #x31)

;; Release Broadway and configure BATs (IBAT0/DBAT0 MEM1, DBAT1 MEM2, DBAT2 Hollywood, DBAT3 GC/DSP)
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)
(sys.gc::hw-write32-raw #x004 #x00000010) ; HW_IPC_PPCCTRL.IY1 = 1
(sys.gc::hw-write32-raw #x034 sys.gc::+hw-irq-ipc+) ; HW_PPCIRQMASK = IPC
(let ((cpu sys.gc::*cpu*))
  (setf (aref (sys.gc::ppu-spr cpu) 528) #x80001FFF  ; IBAT0U
        (aref (sys.gc::ppu-spr cpu) 529) #x00000002  ; IBAT0L
        (aref (sys.gc::ppu-spr cpu) 536) #x80001FFF  ; DBAT0U
        (aref (sys.gc::ppu-spr cpu) 537) #x00000002  ; DBAT0L
        (aref (sys.gc::ppu-spr cpu) 538) #x90001FFF  ; DBAT1U
        (aref (sys.gc::ppu-spr cpu) 539) #x10000002  ; DBAT1L
        (aref (sys.gc::ppu-spr cpu) 540) #xCD0001FF  ; DBAT2U
        (aref (sys.gc::ppu-spr cpu) 541) #x0D00002A  ; DBAT2L
        (aref (sys.gc::ppu-spr cpu) 542) #xCC0001FF  ; DBAT3U
        (aref (sys.gc::ppu-spr cpu) 543) #x0C00002A  ; DBAT3L
        (sys.gc::ppu-msr cpu) #x00000030             ; IR | DR
        (sys.gc::ppu-pc cpu)  #x80003100
        (aref (sys.gc::ppu-gpr cpu) 3) 0
        (aref (sys.gc::ppu-gpr cpu) 4) 0
        (aref (sys.gc::ppu-gpr cpu) 5) 0
        (aref (sys.gc::ppu-gpr cpu) 6) 0))

;; === Broadway PPC32 program at 80003100h (PA 00003100h, persists across IOS reload) ===
(sys.gc::gc-write32 #x00003100 #x3D409001) ; lis r10, 0x9001 (MEM2 IPC 90010000h)
(sys.gc::gc-write32 #x00003104 #x3D60CD80) ; lis r11, 0xCD80 (HW_IPC CD800000h)
(sys.gc::gc-write32 #x00003108 #x3D201051) ; lis r9, 0x1051
(sys.gc::gc-write32 #x0000310C #x6129A001) ; ori r9, r9, 0xA001
(sys.gc::gc-write32 #x00003110 #x912A0000) ; stw r9, 0(r10) (Stage 1 marker)
(sys.gc::gc-write32 #x00003114 #x3D201001) ; lis r9, 0x1001 (IPC_REQ PA)
(sys.gc::gc-write32 #x00003118 #x912B0000) ; stw r9, 0(r11) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000311C #x39200011) ; li r9, 0x11 (IY1 | X1)
(sys.gc::gc-write32 #x00003120 #x912B0004) ; stw r9, 4(r11) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003124 #x812B0004) ; lwz r9, 4(r11) (poll Y1 stage 1)
(sys.gc::gc-write32 #x00003128 #x71290004) ; andi. r9, r9, 4
(sys.gc::gc-write32 #x0000312C #x4182FFF8) ; beq poll_y1_s1
(sys.gc::gc-write32 #x00003130 #x806A0104) ; lwz r3, 0x104(r10) (Stage 1 reply -> 10510001h)
(sys.gc::gc-write32 #x00003134 #x39200014) ; li r9, 0x14 (IY1 | Y1 W1C)
(sys.gc::gc-write32 #x00003138 #x912B0004) ; stw r9, 4(r11) (clear Y1)
(sys.gc::gc-write32 #x0000313C #x812A0004) ; lwz r9, 4(r10) (poll reload-ready flag)
(sys.gc::gc-write32 #x00003140 #x2C090000) ; cmpwi r9, 0
(sys.gc::gc-write32 #x00003144 #x4182FFF8) ; beq poll_reload
(sys.gc::gc-write32 #x00003148 #x3D201052) ; lis r9, 0x1052
(sys.gc::gc-write32 #x0000314C #x6129B002) ; ori r9, r9, 0xB002
(sys.gc::gc-write32 #x00003150 #x912A0000) ; stw r9, 0(r10) (Stage 2 marker)
(sys.gc::gc-write32 #x00003154 #x3D201001) ; lis r9, 0x1001 (IPC_REQ PA)
(sys.gc::gc-write32 #x00003158 #x912B0000) ; stw r9, 0(r11) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000315C #x39200011) ; li r9, 0x11 (IY1 | X1)
(sys.gc::gc-write32 #x00003160 #x912B0004) ; stw r9, 4(r11) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003164 #x812B0004) ; lwz r9, 4(r11) (poll Y1 stage 2)
(sys.gc::gc-write32 #x00003168 #x71290004) ; andi. r9, r9, 4
(sys.gc::gc-write32 #x0000316C #x4182FFF8) ; beq poll_y1_s2
(sys.gc::gc-write32 #x00003170 #x808A0104) ; lwz r4, 0x104(r10) (Stage 2 reply -> 10520002h)
(sys.gc::gc-write32 #x00003174 #x80AB0064) ; lwz r5, 0x64(r11) (HW_AHBPROT -> FFFFFFFFh)
(sys.gc::gc-write32 #x00003178 #x80CA0000) ; lwz r6, 0(r10) (Stage 2 marker -> 1052B002h)
(sys.gc::gc-write32 #x0000317C #x48000000) ; b .

;; === Starlet high vector table (HIVECS FFFF0000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x10000000) ; INIT
(starlet-sram-write32  #x18 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x38
(starlet-sram-write32  #x38 #x10000100) ; IRQ_HANDLER

;; === Starlet L1 MMU page table at 10008000h ===
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))
(mem-write 32 (+ #x10008000 (ash #x0D0 2)) #x0D000C12 :le) ; NAND/AES/SHA/SDHC0 MMIO
(mem-write 32 (+ #x10008000 (ash #x0D8 2)) #x0D800C12 :le) ; IPC/OTP/GPIO/DI/MEM_PROT/AHBPROT
(mem-write 32 (+ #x10008000 (ash #x100 2)) #x10000C12 :le) ; MEM2 code/stack/IPC/DMA
(mem-write 32 (+ #x10008000 (ash #xFFF 2)) #xFFF00C12 :le) ; HIVECS Boot0/SRAM

;; === Starlet Stage 1 (IOS A) INIT (10000000h) ===
(mem-write 32 #x10000000 #xE59F0044 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000004 #xE59F1044 :le) ; LDR R1, =0x00001000 (HW_BOOT0 disable)
(mem-write 32 #x10000008 #xE580118C :le) ; STR R1, [R0, #0x18C]
(mem-write 32 #x1000000C #xE59F1040 :le) ; LDR R1, =L1_TABLE
(mem-write 32 #x10000010 #xEE021F10 :le) ; MCR p15, 0, R1, c2, c0, 0 (TTBR0)
(mem-write 32 #x10000014 #xE3A01001 :le) ; MOV R1, #1 (Domain 0 Client)
(mem-write 32 #x10000018 #xEE031F10 :le) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(mem-write 32 #x1000001C #xE59F1034 :le) ; LDR R1, =0x00002001 (HIVECS | MMU)
(mem-write 32 #x10000020 #xEE011F10 :le) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
(mem-write 32 #x10000024 #xE321F0D2 :le) ; MSR CPSR_c, #0xD2 (IRQ, I=1, F=1)
(mem-write 32 #x10000028 #xE59FD02C :le) ; LDR SP, =SP_IRQ
(mem-write 32 #x1000002C #xE321F0D3 :le) ; MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(mem-write 32 #x10000030 #xE59FD028 :le) ; LDR SP, =SP_SVC
(mem-write 32 #x10000034 #xE3A01010 :le) ; MOV R1, #0x10 (IY1)
(mem-write 32 #x10000038 #xE580100C :le) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x1000003C #xE59F1020 :le) ; LDR R1, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x10000040 #xE580103C :le) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(mem-write 32 #x10000044 #xE321F053 :le) ; MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(mem-write 32 #x10000048 #xEAFFFFFE :le) ; B . (wait for HW_IPC IX1 IRQ)
(mem-write 32 #x1000004C #x0D800000 :le) ; .word 0x0D800000
(mem-write 32 #x10000050 #x00001000 :le) ; .word 0x00001000
(mem-write 32 #x10000054 #x10008000 :le) ; .word 0x10008000
(mem-write 32 #x10000058 #x00002001 :le) ; .word 0x00002001
(mem-write 32 #x1000005C #x10004000 :le) ; .word 0x10004000
(mem-write 32 #x10000060 #x10004100 :le) ; .word 0x10004100
(mem-write 32 #x10000064 #x40000000 :le) ; .word 0x40000000

;; === Starlet Stage 1 (IOS A) IRQ_HANDLER (10000100h) ===
(mem-write 32 #x10000100 #xE59F00FC :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000104 #xE59F10FC :le) ; LDR R1, =STAGE1_STATS
(mem-write 32 #x10000108 #xE5912000 :le) ; LDR R2, [R1, #0] (irq_count_1)
(mem-write 32 #x1000010C #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x10000110 #xE5812000 :le) ; STR R2, [R1, #0]
(mem-write 32 #x10000114 #xE5902038 :le) ; LDR R2, [R0, #0x038] (HW_ARMIRQFLAG)
(mem-write 32 #x10000118 #xE5812004 :le) ; STR R2, [R1, #4] (ipc_flag_1)
(mem-write 32 #x1000011C #xE3A02011 :le) ; MOV R2, #0x11 (IY1 | X1 W1C)
(mem-write 32 #x10000120 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000124 #xE59F20E0 :le) ; LDR R2, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x10000128 #xE5802038 :le) ; STR R2, [R0, #0x038] (W1C HW_ARMIRQFLAG.IPC)
(mem-write 32 #x1000012C #xE59F20DC :le) ; LDR R2, =0x80000009 (OTP read word 9)
(mem-write 32 #x10000130 #xE58021EC :le) ; STR R2, [R0, #0x1EC] (HW_OTP_CMD)
(mem-write 32 #x10000134 #xE59021F0 :le) ; LDR R2, [R0, #0x1F0] (HW_OTP_DATA)
(mem-write 32 #x10000138 #xE5812008 :le) ; STR R2, [R1, #8] (otp_ng_id)
(mem-write 32 #x1000013C #xE590218C :le) ; LDR R2, [R0, #0x18C] (HW_BOOT0)
(mem-write 32 #x10000140 #xE581200C :le) ; STR R2, [R1, #12] (boot0_stage1)
(mem-write 32 #x10000144 #xE59F40C8 :le) ; LDR R4, =HW_AES_BASE
(mem-write 32 #x10000148 #xE59F20C8 :le) ; LDR R2, =AES_SRC
(mem-write 32 #x1000014C #xE5842004 :le) ; STR R2, [R4, #4] (HW_AES_SRC)
(mem-write 32 #x10000150 #xE59F30C4 :le) ; LDR R3, =AES_DST
(mem-write 32 #x10000154 #xE5843008 :le) ; STR R3, [R4, #8] (HW_AES_DST)
(mem-write 32 #x10000158 #xE59F20C0 :le) ; LDR R2, =0xC0000000 (AES exec + IRQ)
(mem-write 32 #x1000015C #xE5842000 :le) ; STR R2, [R4, #0] (HW_AES_CTRL)
(mem-write 32 #x10000160 #xE5932000 :le) ; LDR R2, [R3, #0] (AES dst word 0)
(mem-write 32 #x10000164 #xE5812010 :le) ; STR R2, [R1, #16] (aes_w0)
(mem-write 32 #x10000168 #xE59F40B4 :le) ; LDR R4, =HW_SHA_BASE
(mem-write 32 #x1000016C #xE59F20B4 :le) ; LDR R2, =SHA_SRC
(mem-write 32 #x10000170 #xE5842004 :le) ; STR R2, [R4, #4] (HW_SHA_SRC)
(mem-write 32 #x10000174 #xE59F20B0 :le) ; LDR R2, =SHA_H0
(mem-write 32 #x10000178 #xE5842008 :le) ; STR R2, [R4, #8]
(mem-write 32 #x1000017C #xE59F20AC :le) ; LDR R2, =SHA_H1
(mem-write 32 #x10000180 #xE584200C :le) ; STR R2, [R4, #12]
(mem-write 32 #x10000184 #xE59F20A8 :le) ; LDR R2, =SHA_H2
(mem-write 32 #x10000188 #xE5842010 :le) ; STR R2, [R4, #16]
(mem-write 32 #x1000018C #xE59F20A4 :le) ; LDR R2, =SHA_H3
(mem-write 32 #x10000190 #xE5842014 :le) ; STR R2, [R4, #20]
(mem-write 32 #x10000194 #xE59F20A0 :le) ; LDR R2, =SHA_H4
(mem-write 32 #x10000198 #xE5842018 :le) ; STR R2, [R4, #24]
(mem-write 32 #x1000019C #xE59F207C :le) ; LDR R2, =0xC0000000 (SHA exec + IRQ)
(mem-write 32 #x100001A0 #xE5842000 :le) ; STR R2, [R4, #0] (HW_SHA_CTRL)
(mem-write 32 #x100001A4 #xE5942008 :le) ; LDR R2, [R4, #8] (SHA H0)
(mem-write 32 #x100001A8 #xE5812014 :le) ; STR R2, [R1, #20] (sha_h0)
(mem-write 32 #x100001AC #xE59F408C :le) ; LDR R4, =HW_SDHC0_BASE
(mem-write 32 #x100001B0 #xE59F308C :le) ; LDR R3, =SDHC_BUF
(mem-write 32 #x100001B4 #xE5843000 :le) ; STR R3, [R4, #0] (SDHC0 SYSADDR)
(mem-write 32 #x100001B8 #xE59F2088 :le) ; LDR R2, =0x00010200 (1x512B)
(mem-write 32 #x100001BC #xE5842004 :le) ; STR R2, [R4, #4] (SDHC0 BLKSIZE/CNT)
(mem-write 32 #x100001C0 #xE3A02000 :le) ; MOV R2, #0 (sector 0)
(mem-write 32 #x100001C4 #xE5842008 :le) ; STR R2, [R4, #8] (SDHC0 ARG)
(mem-write 32 #x100001C8 #xE3A02003 :le) ; MOV R2, #3 (CMD/XFER INT_ENA)
(mem-write 32 #x100001CC #xE5842034 :le) ; STR R2, [R4, #0x34] (SDHC0 INT_STATUS_EN)
(mem-write 32 #x100001D0 #xE59F2074 :le) ; LDR R2, =0x00200011 (DATA_PRESENT|READ|DMA_EN)
(mem-write 32 #x100001D4 #xE584200C :le) ; STR R2, [R4, #0x0C] (SDHC0 CMD)
(mem-write 32 #x100001D8 #xE5932000 :le) ; LDR R2, [R3, #0] (SDHC0 dma w0)
(mem-write 32 #x100001DC #xE5812018 :le) ; STR R2, [R1, #24] (sdhc_dma_w0)
(mem-write 32 #x100001E0 #xE59FB068 :le) ; LDR R11, =IPC_REPLY
(mem-write 32 #x100001E4 #xE3A02000 :le) ; MOV R2, #0 (status OK)
(mem-write 32 #x100001E8 #xE58B2000 :le) ; STR R2, [R11, #0]
(mem-write 32 #x100001EC #xE59F2060 :le) ; LDR R2, =0x10510001 (IOS A reply)
(mem-write 32 #x100001F0 #xE58B2004 :le) ; STR R2, [R11, #4]
(mem-write 32 #x100001F4 #xE580B008 :le) ; STR R11, [R0, #0x008] (HW_IPC_ARMMSG)
(mem-write 32 #x100001F8 #xE3A02014 :le) ; MOV R2, #0x14 (IY1 | Y1 W1S)
(mem-write 32 #x100001FC #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000200 #xE25EF004 :le) ; SUBS PC, LR, #4
(mem-write 32 #x10000204 #x0D800000 :le) ; .word 0x0D800000
(mem-write 32 #x10000208 #x10010200 :le) ; .word 0x10010200
(mem-write 32 #x1000020C #x40000000 :le) ; .word 0x40000000
(mem-write 32 #x10000210 #x80000009 :le) ; .word 0x80000009
(mem-write 32 #x10000214 #x0D020000 :le) ; .word 0x0D020000
(mem-write 32 #x10000218 #x10011000 :le) ; .word 0x10011000
(mem-write 32 #x1000021C #x10011100 :le) ; .word 0x10011100
(mem-write 32 #x10000220 #xC0000000 :le) ; .word 0xC0000000
(mem-write 32 #x10000224 #x0D030000 :le) ; .word 0x0D030000
(mem-write 32 #x10000228 #x10011200 :le) ; .word 0x10011200
(mem-write 32 #x1000022C #x67452301 :le) ; .word 0x67452301
(mem-write 32 #x10000230 #xEFCDAB89 :le) ; .word 0xEFCDAB89
(mem-write 32 #x10000234 #x98BADCFE :le) ; .word 0x98BADCFE
(mem-write 32 #x10000238 #x10325476 :le) ; .word 0x10325476
(mem-write 32 #x1000023C #xC3D2E1F0 :le) ; .word 0xC3D2E1F0
(mem-write 32 #x10000240 #x0D070000 :le) ; .word 0x0D070000
(mem-write 32 #x10000244 #x10011300 :le) ; .word 0x10011300
(mem-write 32 #x10000248 #x00010200 :le) ; .word 0x00010200
(mem-write 32 #x1000024C #x00200011 :le) ; .word 0x00200011
(mem-write 32 #x10000250 #x10010100 :le) ; .word 0x10010100
(mem-write 32 #x10000254 #x10510001 :le) ; .word 0x10510001

;; Phase 1: Boot Starlet IOS A, run coupled dual-CPU Stage 1
(starlet-step 36)
(starlet-step-dual 200 6)

(let ((pre-boot0 (sys.gc::hw-read32-raw #x18C))
      (pre-irq   (sys.gc::hw-read32-raw #x038))
      (seeprom0  (sys.gc::hw-get-seeprom-word 0)))
  (format t "stage1: irq=~D ipc-flag=~8,'0X otp=~8,'0X seeprom=~4,'0X boot0=~8,'0X aes=~8,'0X sha=~8,'0X sdhc=~8,'0X sctlr=~8,'0X reply=~8,'0X~%"
          (mem-read 32 #x10010200 :le)
          (mem-read 32 #x10010204 :le)
          (mem-read 32 #x10010208 :le)
          seeprom0
          (mem-read 32 #x1001020C :le)
          (mem-read 32 #x10010210 :le)
          (mem-read 32 #x10010214 :le)
          (mem-read 32 #x10010218 :le)
          (aref (arm-cp15 *starlet*) +cp15-control+)
          (mem-read 32 #x10010104 :le))

  ;; Phase 2: Simulated IOS Reload (starlet-reset unlocks HW_BOOT0, clears ARM IRQs/masks/MEM_PROT)
  (starlet-reset)
  (let ((post-boot0 (sys.gc::hw-read32-raw #x18C))
        (post-irq   (sys.gc::hw-read32-raw #x038))
        (post-mask  (sys.gc::hw-read32-raw #x03C))
        (post-mprot (if (sys.gc::hw-mem-prot-enabled-p) 1 0)))
    (format t "reload: pre-boot0=~8,'0X pre-irq=~8,'0X post-boot0=~8,'0X post-irq=~8,'0X post-mask=~8,'0X post-mprot=~D~%"
            pre-boot0 pre-irq post-boot0 post-irq post-mask post-mprot)))

;; Re-enable LLE IPC and reload HIVECS + Starlet Stage 2 (IOS B)
(starlet-set-ipc-lle 1)
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x10000000) ; INIT
(starlet-sram-write32  #x18 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x38
(starlet-sram-write32  #x38 #x10000100) ; IRQ_HANDLER

;; === Starlet Stage 2 (IOS B) IRQ_HANDLER (10000100h) ===
(mem-write 32 #x10000100 #xE59F00A8 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000104 #xE59F10A8 :le) ; LDR R1, =STAGE2_STATS
(mem-write 32 #x10000108 #xE5912000 :le) ; LDR R2, [R1, #0] (irq_count_2)
(mem-write 32 #x1000010C #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x10000110 #xE5812000 :le) ; STR R2, [R1, #0]
(mem-write 32 #x10000114 #xE5902038 :le) ; LDR R2, [R0, #0x038] (HW_ARMIRQFLAG)
(mem-write 32 #x10000118 #xE5812004 :le) ; STR R2, [R1, #4] (ipc_flag_2)
(mem-write 32 #x1000011C #xE3A02011 :le) ; MOV R2, #0x11 (IY1 | X1 W1C)
(mem-write 32 #x10000120 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000124 #xE59F208C :le) ; LDR R2, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x10000128 #xE5802038 :le) ; STR R2, [R0, #0x038] (W1C HW_ARMIRQFLAG.IPC)
(mem-write 32 #x1000012C #xE59F4088 :le) ; LDR R4, =HW_DI_BASE
(mem-write 32 #x10000130 #xE5942000 :le) ; LDR R2, [R4, #0] (DI_SR)
(mem-write 32 #x10000134 #xE5812008 :le) ; STR R2, [R1, #8] (di_sr)
(mem-write 32 #x10000138 #xE59F4080 :le) ; LDR R4, =HW_NAND_BASE
(mem-write 32 #x1000013C #xE59F3080 :le) ; LDR R3, =NAND_BUF
(mem-write 32 #x10000140 #xE5843010 :le) ; STR R3, [R4, #0x10] (HW_NAND_DATABUF)
(mem-write 32 #x10000144 #xE59F207C :le) ; LDR R2, =0x90900004 (Read ID 4B RD=1)
(mem-write 32 #x10000148 #xE5842000 :le) ; STR R2, [R4, #0] (HW_NAND_CTRL)
(mem-write 32 #x1000014C #xE5932000 :le) ; LDR R2, [R3, #0] (NAND ID)
(mem-write 32 #x10000150 #xE581200C :le) ; STR R2, [R1, #12] (nand_id)
(mem-write 32 #x10000154 #xE3A02020 :le) ; MOV R2, #0x20 (disc slot LED)
(mem-write 32 #x10000158 #xE58020E4 :le) ; STR R2, [R0, #0x0E4] (HW_GPIO_DIR)
(mem-write 32 #x1000015C #xE58020E0 :le) ; STR R2, [R0, #0x0E0] (HW_GPIO_OUT)
(mem-write 32 #x10000160 #xE59020E0 :le) ; LDR R2, [R0, #0x0E0] (readback HW_GPIO_OUT)
(mem-write 32 #x10000164 #xE5812010 :le) ; STR R2, [R1, #16] (gpio_out)
(mem-write 32 #x10000168 #xE59F405C :le) ; LDR R4, =HW_MEM_PROT_W
(mem-write 32 #x1000016C #xE59F205C :le) ; LDR R2, =0x00010000 (enable HW_MEM_PROT)
(mem-write 32 #x10000170 #xE5842000 :le) ; STR R2, [R4, #0]
(mem-write 32 #x10000174 #xE5942000 :le) ; LDR R2, [R4, #0]
(mem-write 32 #x10000178 #xE5812014 :le) ; STR R2, [R1, #20] (mem_prot)
(mem-write 32 #x1000017C #xE59F2050 :le) ; LDR R2, =0xFFFFFFFF (AHBPROT all open)
(mem-write 32 #x10000180 #xE5802064 :le) ; STR R2, [R0, #0x064] (HW_AHBPROT)
(mem-write 32 #x10000184 #xE5902064 :le) ; LDR R2, [R0, #0x064]
(mem-write 32 #x10000188 #xE5812018 :le) ; STR R2, [R1, #24] (ahbprot)
(mem-write 32 #x1000018C #xE59FB044 :le) ; LDR R11, =IPC_REPLY
(mem-write 32 #x10000190 #xE3A02000 :le) ; MOV R2, #0 (status OK)
(mem-write 32 #x10000194 #xE58B2000 :le) ; STR R2, [R11, #0]
(mem-write 32 #x10000198 #xE59F203C :le) ; LDR R2, =0x10520002 (IOS B reply)
(mem-write 32 #x1000019C #xE58B2004 :le) ; STR R2, [R11, #4]
(mem-write 32 #x100001A0 #xE580B008 :le) ; STR R11, [R0, #0x008] (HW_IPC_ARMMSG)
(mem-write 32 #x100001A4 #xE3A02014 :le) ; MOV R2, #0x14 (IY1 | Y1 W1S)
(mem-write 32 #x100001A8 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x100001AC #xE25EF004 :le) ; SUBS PC, LR, #4
(mem-write 32 #x100001B0 #x0D800000 :le) ; .word 0x0D800000
(mem-write 32 #x100001B4 #x10010300 :le) ; .word 0x10010300
(mem-write 32 #x100001B8 #x40000000 :le) ; .word 0x40000000
(mem-write 32 #x100001BC #x0D806000 :le) ; .word 0x0D806000
(mem-write 32 #x100001C0 #x0D010000 :le) ; .word 0x0D010000
(mem-write 32 #x100001C4 #x10011500 :le) ; .word 0x10011500
(mem-write 32 #x100001C8 #x90900004 :le) ; .word 0x90900004
(mem-write 32 #x100001CC #x0D8B4208 :le) ; .word 0x0D8B4208
(mem-write 32 #x100001D0 #x00010000 :le) ; .word 0x00010000
(mem-write 32 #x100001D4 #xFFFFFFFF :le) ; .word 0xFFFFFFFF
(mem-write 32 #x100001D8 #x10010100 :le) ; .word 0x10010100
(mem-write 32 #x100001DC #x10520002 :le) ; .word 0x10520002

;; Signal Broadway that IOS B is loaded and boot Starlet IOS B
(mem-write 32 #x10010004 #x22222222 :le)
(starlet-step 36)
(starlet-step-dual 200 6)

(let ((cpu sys.gc::*cpu*))
  (format t "stage2: irq=~D ipc-flag=~8,'0X di=~8,'0X nand=~8,'0X gpio=~8,'0X memprot=~8,'0X ahbprot=~8,'0X sctlr=~8,'0X reply=~8,'0X~%"
          (mem-read 32 #x10010300 :le)
          (mem-read 32 #x10010304 :le)
          (mem-read 32 #x10010308 :le)
          (mem-read 32 #x1001030C :le)
          (mem-read 32 #x10010310 :le)
          (mem-read 32 #x10010314 :le)
          (mem-read 32 #x10010318 :le)
          (aref (arm-cp15 *starlet*) +cp15-control+)
          (mem-read 32 #x10010104 :le))
  (format t "broadway: r3=~8,'0X r4=~8,'0X r5=~8,'0X r6=~8,'0X~%"
          (aref (sys.gc::ppu-gpr cpu) 3)
          (aref (sys.gc::ppu-gpr cpu) 4)
          (aref (sys.gc::ppu-gpr cpu) 5)
          (aref (sys.gc::ppu-gpr cpu) 6))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
