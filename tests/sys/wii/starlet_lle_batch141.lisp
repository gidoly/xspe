;;;; starlet_lle_batch141.lisp - Wii LLE Milestone Batch 141: Coupled Dual-CPU
;;;; Broadway Lazy FPU Enable (FP Unavailable 0x800) + Paired-Singles Quantized
;;;; Load/Store (psq_l/psq_st with GQR, ps_madd) + Starlet HW_DI disc read DMA.
;;;;   Starlet (ARM926EJ-S): Boot0 -> SRAM, HW_DI DVD sector 0 DMA -> MEM2
;;;;     10050000h, IPC notify to Broadway, waits for ACK, verifies Broadway
;;;;     quantized s16 output at 10050800h.
;;;;   Broadway (PPC32): MSR.FP=0, HID2=LSQE|PSE, GQR0=f32, GQR2=u16>>4 / s16<<2,
;;;;     executes psq_l -> FP Unavailable (0x800) -> handler sets SRR1.FP=1 ->
;;;;     rfi retries cleanly -> ps_madd -> psq_st s16 -> MEM2 10050800h -> ACK.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet locks HW_BOOT0, enables IY1, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM2 telemetry blocks (10004000h-100041FFh) and data buffers (10050000h-100508FFh).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 576)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Mount synthetic 4 KiB (2 x 2 KiB sector) disc image seeded with quantized u16
;; vector a=[16,32,48,64] (dequantize 2^-4 -> 1.0,2.0,3.0,4.0) plus float32
;; constants c=(2.0,-3.0) and b=(0.5,1.0) at sector 0 offset 00h..17h.
(let ((img (make-array #x1000 :element-type '(unsigned-byte 8) :initial-element 0)))
  (dotimes (i #x1000)
    (setf (aref img i) (logand (+ (* i 3) 5) #xFF)))
  (let ((seed #(#x00 #x10 #x00 #x20 #x00 #x30 #x00 #x40   ; u16 BE: 16, 32, 48, 64
                #x40 #x00 #x00 #x00 #xC0 #x40 #x00 #x00   ; f32 BE: 2.0, -3.0
                #x3F #x00 #x00 #x00 #x3F #x80 #x00 #x00))) ; f32 BE: 0.5, 1.0
    (dotimes (i 24)
      (setf (aref img i) (aref seed i))))
  (ref-host-file-put "starlet_di_b141.gcm" img)
  (setq *ref-host-args* '("starlet_di_b141.gcm")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x1000))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs; start with MSR = EE|IR|DR (0x8030), FP=0!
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
        (sys.gc::ppu-msr cpu) #x00008030             ; EE | IR | DR (FP=0)
        (sys.gc::ppu-pc cpu)  #x80003100))

;; === Broadway real-mode exception vector 0x500: IPC External IRQ handler ===
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10)
(sys.gc::gc-write32 #x00000514 #x812C0040) ; lwz r9, 0x40(r12)
(sys.gc::gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000051C #x912C0040) ; stw r9, 0x40(r12)
(sys.gc::gc-write32 #x00000520 #x71694000) ; andi. r9, r11, 0x4000
(sys.gc::gc-write32 #x00000524 #x4182002C) ; beq 0x550
(sys.gc::gc-write32 #x00000528 #x3D400D00) ; lis r10, 0x0D00
(sys.gc::gc-write32 #x0000052C #x812A0008) ; lwz r9, 0x08(r10)
(sys.gc::gc-write32 #x00000530 #x912C0004) ; stw r9, 0x04(r12)
(sys.gc::gc-write32 #x00000534 #x39200016) ; li r9, 0x0016
(sys.gc::gc-write32 #x00000538 #x912A0004) ; stw r9, 0x04(r10)
(sys.gc::gc-write32 #x0000053C #x3D204000) ; lis r9, 0x4000
(sys.gc::gc-write32 #x00000540 #x912A0030) ; stw r9, 0x30(r10)
(sys.gc::gc-write32 #x00000544 #x812C0000) ; lwz r9, 0x00(r12)
(sys.gc::gc-write32 #x00000548 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000054C #x912C0000) ; stw r9, 0x00(r12)
(sys.gc::gc-write32 #x00000550 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000554 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x800: FP Unavailable lazy-enable handler ===
(sys.gc::gc-write32 #x00000800 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000804 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000808 #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x0000080C #x812C0008) ; lwz r9, 0x08(r12)
(sys.gc::gc-write32 #x00000810 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000814 #x912C0008) ; stw r9, 0x08(r12)
(sys.gc::gc-write32 #x00000818 #x7D3A02A6) ; mfspr r9, 26
(sys.gc::gc-write32 #x0000081C #x912C000C) ; stw r9, 0x0C(r12)
(sys.gc::gc-write32 #x00000820 #x7D5B02A6) ; mfspr r10, 27
(sys.gc::gc-write32 #x00000824 #x914C0010) ; stw r10, 0x10(r12)
(sys.gc::gc-write32 #x00000828 #x614A2000) ; ori r10, r10, 0x2000
(sys.gc::gc-write32 #x0000082C #x7D5B03A6) ; mtspr 27, r10
(sys.gc::gc-write32 #x00000830 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000834 #x4C000064) ; rfi

;; === Broadway main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000
(sys.gc::gc-write32 #x00003108 #x3DE09005) ; lis r15, 0x9005
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00
(sys.gc::gc-write32 #x00003114 #x3E409005) ; lis r18, 0x9005
(sys.gc::gc-write32 #x00003118 #x62520800) ; ori r18, r18, 0x0800
(sys.gc::gc-write32 #x0000311C #x3E60A000) ; lis r19, 0xA000
(sys.gc::gc-write32 #x00003120 #x7E78E3A6) ; mtspr 920, r19
(sys.gc::gc-write32 #x00003124 #x926E001C) ; stw r19, 0x1C(r14)
(sys.gc::gc-write32 #x00003128 #x3A600000) ; li r19, 0x0000
(sys.gc::gc-write32 #x0000312C #x7E70E3A6) ; mtspr 912, r19
(sys.gc::gc-write32 #x00003130 #x926E0014) ; stw r19, 0x14(r14)
(sys.gc::gc-write32 #x00003134 #x3E600405) ; lis r19, 0x0405
(sys.gc::gc-write32 #x00003138 #x62730207) ; ori r19, r19, 0x0207
(sys.gc::gc-write32 #x0000313C #x7E72E3A6) ; mtspr 914, r19
(sys.gc::gc-write32 #x00003140 #x926E0018) ; stw r19, 0x18(r14)
(sys.gc::gc-write32 #x00003144 #x3A604000) ; li r19, 0x4000
(sys.gc::gc-write32 #x00003148 #x92703004) ; stw r19, 0x3004(r16)
(sys.gc::gc-write32 #x0000314C #x3E604000) ; lis r19, 0x4000
(sys.gc::gc-write32 #x00003150 #x92710034) ; stw r19, 0x34(r17)
(sys.gc::gc-write32 #x00003154 #x3A600000) ; li r19, 0x0000
(sys.gc::gc-write32 #x00003158 #x92710000) ; stw r19, 0x00(r17)
(sys.gc::gc-write32 #x0000315C #x3A600011) ; li r19, 0x0011
(sys.gc::gc-write32 #x00003160 #x92710004) ; stw r19, 0x04(r17)
(sys.gc::gc-write32 #x00003164 #x826E0000) ; lwz r19, 0x00(r14)
(sys.gc::gc-write32 #x00003168 #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x0000316C #x4182FFF8) ; beq 0x3164
(sys.gc::gc-write32 #x00003170 #xE00F2000) ; psq_l f0, 0(r15), 0, 2
(sys.gc::gc-write32 #x00003174 #xE02F2004) ; psq_l f1, 4(r15), 0, 2
(sys.gc::gc-write32 #x00003178 #xE04F0008) ; psq_l f2, 8(r15), 0, 0
(sys.gc::gc-write32 #x0000317C #xE06F0010) ; psq_l f3, 16(r15), 0, 0
(sys.gc::gc-write32 #x00003180 #x108018BA) ; ps_madd f4, f0, f2, f3
(sys.gc::gc-write32 #x00003184 #x10A118BA) ; ps_madd f5, f1, f2, f3
(sys.gc::gc-write32 #x00003188 #xF0922000) ; psq_st f4, 0(r18), 0, 2
(sys.gc::gc-write32 #x0000318C #xF0B22004) ; psq_st f5, 4(r18), 0, 2
(sys.gc::gc-write32 #x00003190 #x82920000) ; lwz r20, 0x00(r18)
(sys.gc::gc-write32 #x00003194 #x928E0020) ; stw r20, 0x20(r14)
(sys.gc::gc-write32 #x00003198 #x82B20004) ; lwz r21, 0x04(r18)
(sys.gc::gc-write32 #x0000319C #x92AE0024) ; stw r21, 0x24(r14)
(sys.gc::gc-write32 #x000031A0 #x3E60000A) ; lis r19, 0x000A
(sys.gc::gc-write32 #x000031A4 #x6273FFEC) ; ori r19, r19, 0xFFEC
(sys.gc::gc-write32 #x000031A8 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031AC #x4082001C) ; bne 0x31C8
(sys.gc::gc-write32 #x000031B0 #x3E60001A) ; lis r19, 0x001A
(sys.gc::gc-write32 #x000031B4 #x6273FFD4) ; ori r19, r19, 0xFFD4
(sys.gc::gc-write32 #x000031B8 #x7C159800) ; cmpw r21, r19
(sys.gc::gc-write32 #x000031BC #x4082000C) ; bne 0x31C8
(sys.gc::gc-write32 #x000031C0 #x3A600001) ; li r19, 0x0001
(sys.gc::gc-write32 #x000031C4 #x926E0028) ; stw r19, 0x28(r14)
(sys.gc::gc-write32 #x000031C8 #x3E60B141) ; lis r19, 0xB141
(sys.gc::gc-write32 #x000031CC #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x000031D0 #x92710000) ; stw r19, 0x00(r17)
(sys.gc::gc-write32 #x000031D4 #x3A600011) ; li r19, 0x0011
(sys.gc::gc-write32 #x000031D8 #x92710004) ; stw r19, 0x04(r17)
(sys.gc::gc-write32 #x000031DC #x3E60B141) ; lis r19, 0xB141
(sys.gc::gc-write32 #x000031E0 #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x000031E4 #x926E003C) ; stw r19, 0x3C(r14)
(sys.gc::gc-write32 #x000031E8 #x48000000) ; b 0x31E8

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0138) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F4138) ; LDR R4, =DI_BASE (0x0D806000)
(starlet-sram-write32 #x0048 #xE59F5138) ; LDR R5, =MBOX_BASE (0x10004100)
(starlet-sram-write32 #x004C #xE59F1138) ; LDR R1, =BOOT0_LOCK (0x1000)
(starlet-sram-write32 #x0050 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0054 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0058 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x005C #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x0060 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0064 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x0068 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x006C #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0070 #xE5908000) ; LDR R8, [R0, #0x000] (sector offset from Broadway)
(starlet-sram-write32 #x0074 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0078 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x007C #xE59F110C) ; LDR R1, =FFFFFFFFh
(starlet-sram-write32 #x0080 #xE5801038) ; STR R1, [R0, #0x038] (W1C HW_ARMIRQFLAG)
(starlet-sram-write32 #x0084 #xE3A01004) ; MOV R1, #0x04 (+hw-irq-di+)
(starlet-sram-write32 #x0088 #xE580103C) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x008C #xE3A0100A) ; MOV R1, #0x0A (DEINTMSK|TCINTMSK)
(starlet-sram-write32 #x0090 #xE5841000) ; STR R1, [R4, #0x000] (DI_SR)
(starlet-sram-write32 #x0094 #xE59F10F8) ; LDR R1, =A8000000h (DVD READ)
(starlet-sram-write32 #x0098 #xE5841008) ; STR R1, [R4, #0x008] (DI_CMDBUF0)
(starlet-sram-write32 #x009C #xE584800C) ; STR R8, [R4, #0x00C] (DI_CMDBUF1 = sector offset 0)
(starlet-sram-write32 #x00A0 #xE59F10F4) ; LDR R1, =00000800h
(starlet-sram-write32 #x00A4 #xE5841010) ; STR R1, [R4, #0x010] (DI_CMDBUF2)
(starlet-sram-write32 #x00A8 #xE5841018) ; STR R1, [R4, #0x018] (DI_LENGTH)
(starlet-sram-write32 #x00AC #xE59F30E4) ; LDR R3, =10050000h (DI_DST)
(starlet-sram-write32 #x00B0 #xE5843014) ; STR R3, [R4, #0x014] (DI_MAR)
(starlet-sram-write32 #x00B4 #xE3A01003) ; MOV R1, #0x03 (DMA|TSTART)
(starlet-sram-write32 #x00B8 #xE584101C) ; STR R1, [R4, #0x01C] (DI_CR execute)
(starlet-sram-write32 #x00BC #xE5941000) ; LDR R1, [R4, #0x000] (DI_SR -> 0000001A)
(starlet-sram-write32 #x00C0 #xE5851000) ; STR R1, [R5, #0x00] (di_sr LE)
(starlet-sram-write32 #x00C4 #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG -> 00000004)
(starlet-sram-write32 #x00C8 #xE5851004) ; STR R1, [R5, #0x04] (di_irq LE)
(starlet-sram-write32 #x00CC #xE5941014) ; LDR R1, [R4, #0x014] (DI_MAR -> 10050800)
(starlet-sram-write32 #x00D0 #xE585100C) ; STR R1, [R5, #0x0C] (di_mar LE)
(starlet-sram-write32 #x00D4 #xE5941018) ; LDR R1, [R4, #0x018] (DI_LENGTH -> 00000000)
(starlet-sram-write32 #x00D8 #xE5851010) ; STR R1, [R5, #0x10] (di_len LE)
(starlet-sram-write32 #x00DC #xE3A0101A) ; MOV R1, #0x1A (W1C TCINT)
(starlet-sram-write32 #x00E0 #xE5841000) ; STR R1, [R4, #0x000] (DI_SR ack)
(starlet-sram-write32 #x00E4 #xE3A01004) ; MOV R1, #0x04 (W1C +hw-irq-di+)
(starlet-sram-write32 #x00E8 #xE5801038) ; STR R1, [R0, #0x038] (HW_ARMIRQFLAG ack)
(starlet-sram-write32 #x00EC #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG -> 0)
(starlet-sram-write32 #x00F0 #xE5851008) ; STR R1, [R5, #0x08] (di_ack LE)
(starlet-sram-write32 #x00F4 #xE5803008) ; STR R3, [R0, #0x008] (HW_IPC_ARMMSG = 0x10050000)
(starlet-sram-write32 #x00F8 #xE3A01014) ; MOV R1, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x00FC #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0100 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1 ack)
(starlet-sram-write32 #x0104 #xE3110001) ; TST R1, #1
(starlet-sram-write32 #x0108 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x010C #xE5909000) ; LDR R9, [R0, #0x000] (HW_IPC_PPCMSG = ppc_ack)
(starlet-sram-write32 #x0110 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0114 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0118 #xE59F6080) ; LDR R6, =10050800h (PS_OUT)
(starlet-sram-write32 #x011C #xE5961000) ; LDR R1, [R6, #0x00] (out_w0 LE)
(starlet-sram-write32 #x0120 #xE59F207C) ; LDR R2, =ECFF0A00h
(starlet-sram-write32 #x0124 #xE1510002) ; CMP R1, R2
(starlet-sram-write32 #x0128 #x1A000005) ; BNE arm_finish (0x0144)
(starlet-sram-write32 #x012C #xE5961004) ; LDR R1, [R6, #0x04] (out_w1 LE)
(starlet-sram-write32 #x0130 #xE59F2070) ; LDR R2, =D4FF1A00h
(starlet-sram-write32 #x0134 #xE1510002) ; CMP R1, R2
(starlet-sram-write32 #x0138 #x1A000001) ; BNE arm_finish (0x0144)
(starlet-sram-write32 #x013C #xE3A01001) ; MOV R1, #1
(starlet-sram-write32 #x0140 #xE5851018) ; STR R1, [R5, #0x18] (arm_match=1 LE)
(starlet-sram-write32 #x0144 #xE59F2060) ; LDR R2, =CAFEBABEh
(starlet-sram-write32 #x0148 #xE5852044) ; STR R2, [R5, #0x44] (arm_done LE)
(starlet-sram-write32 #x014C #xE5859048) ; STR R9, [R5, #0x48] (ppc_ack LE)
(starlet-sram-write32 #x0150 #xEAFFFFFE) ; B . (halt)
;; Literal pool
(starlet-sram-write32 #x0180 #x0D800000) ; .word HW_BASE
(starlet-sram-write32 #x0184 #x0D806000) ; .word DI_BASE
(starlet-sram-write32 #x0188 #x10004100) ; .word MBOX_BASE
(starlet-sram-write32 #x018C #x00001000) ; .word BOOT0_LOCK
(starlet-sram-write32 #x0190 #xFFFFFFFF) ; .word ALL_ONES
(starlet-sram-write32 #x0194 #xA8000000) ; .word DVD_READ
(starlet-sram-write32 #x0198 #x10050000) ; .word DI_DST
(starlet-sram-write32 #x019C #x00000800) ; .word DI_LEN
(starlet-sram-write32 #x01A0 #x10050800) ; .word PS_OUT
(starlet-sram-write32 #x01A4 #xECFF0A00) ; .word EXP_W0_LE
(starlet-sram-write32 #x01A8 #xD4FF1A00) ; .word EXP_W1_LE
(starlet-sram-write32 #x01AC #xCAFEBABE) ; .word ARM_DONE

(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  (loop while (and (< steps 4000)
                   (or (/= (sys.gc::gc-read32 #x1000403C) #xB141D00E)
                       (/= (mem-read 32 #x10004144 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "di-dma: sr=~8,'0X irq=~8,'0X ack=~8,'0X mar=~8,'0X len=~8,'0X seed=~8,'0X ~8,'0X~%"
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x1000410C :le)
          (mem-read 32 #x10004110 :le)
          (sys.gc::gc-read32 #x10050000)
          (sys.gc::gc-read32 #x10050004))
  (format t "ppc-fpu: cnt=~D srr0=~8,'0X srr1=~8,'0X hid2=~8,'0X gqr0=~8,'0X gqr2=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018))
  (format t "ps-out: w0=~8,'0X w1=~8,'0X ppc-match=~D arm-match=~D~%"
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (mem-read 32 #x10004118 :le))
  (format t "ipc: irq-cnt=~D armmsg=~8,'0X ppc-ack=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X total-irqs=~D~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (mem-read 32 #x10004148 :le)
          rst-before
          (if (sys.gc::hw-ppc-in-reset-p) 1 0)
          (mem-read 32 #x10004144 :le)
          (sys.gc::gc-read32 #x1000403C)
          (sys.gc::gc-read32 #x10004040))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch141: done~%"))
