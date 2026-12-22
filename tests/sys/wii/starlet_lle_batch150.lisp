;;;; starlet_lle_batch150.lisp - Wii LLE Grand Milestone Batch 150: Unified Dual-CPU
;;;; Starlet & Broadway full hardware stacks in a single deterministic run.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks HW_BOOT0,
;;;;     enables CP15 MMU, releases Broadway, handles start X1, reads seeded HW_OTP
;;;;     slot 5, bit-bangs 93C56 SEEPROM slot 9 via HW_GPIO_OUT/IN, programs & reads
;;;;     back HW_NAND page 70, decrypts via HW_AES-128-CBC, hashes via HW_SHA-1 into
;;;;     MEM2 10050000h..100504FFh, notifies Broadway via HW_IPC_ARMMSG, waits for ACK.
;;;;   Broadway (PPC32, telemetry 10004000h BE): Segmented Hashed Page Table MMU
;;;;     (SDR1 + SR[3]), DEC 0x900 (2 ticks), PI_INTMR (VI|PE_TOKEN|PE_FINISH|IPC),
;;;;     ISI 0x400 (Secondary PTEG H=1), lazy FP Unavailable 0x800 -> psq_l/ps_madd/
;;;;     psq_st, lwarx/stwcx. CAS, VI DI0 + PE Token (0x1500) + PE Finish, verifies
;;;;     Starlet OTP/SEEPROM/NAND/AES/SHA-1 results via EA 0x30050000, sends final X1
;;;;     ACK (0xB150AC00), writes ppc_done=0xB150D00E, halts cleanly.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Seed Hollywood OTP slot 5 (Common Key word).
(starlet-set-otp-word 5 #xC0FFE150)

;; Hold Broadway in reset until Starlet locks HW_BOOT0, enables CP15 MMU, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear non-overlapping MEM2 telemetry blocks (Broadway 10004000h-100040FFh,
;; Starlet 10004100h-100041FFh) and shared MEM2 buffers (10050000h-100508FFh).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 576)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Clear 64 KiB Broadway Hashed Page Table (HTABORG = 00100000h, HTABMASK = 0).
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Clear Starlet 16 KiB L1 page table (10008000h).
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))

;; Seed NIST SP 800-38A F.2.2 AES-128-CBC key & IV @ MEM2 10005100h.
(mem-write 32 #x10005100 #x2B7E1516 :le) ; key[0]
(mem-write 32 #x10005104 #x28AED2A6 :le) ; key[1]
(mem-write 32 #x10005108 #xABF71588 :le) ; key[2]
(mem-write 32 #x1000510C #x09CF4F3C :le) ; key[3]
(mem-write 32 #x10005110 #x00010203 :le) ; iv[0]
(mem-write 32 #x10005114 #x04050607 :le) ; iv[1]
(mem-write 32 #x10005118 #x08090A0B :le) ; iv[2]
(mem-write 32 #x1000511C #x0C0D0E0F :le) ; iv[3]

;; Seed 16-byte AES-128-CBC ciphertext block #1 @ MEM2 10050200h (NAND page 70 program source).
(let ((ct #(#x76 #x49 #xAB #xAC #x81 #x19 #xB2 #x46 #xCE #xE9 #x8E #x9B #x12 #xE9 #x19 #x7D)))
  (dotimes (i 16)
    (mem-write 8 (+ #x10050200 i) (aref ct i) :le)))

;; Seed paired-singles input vector @ MEM2 10050700h (VA 90050700h).
(let ((seed #(#x00 #x10 #x00 #x20 #x00 #x30 #x00 #x40   ; u16 BE: 16, 32, 48, 64
              #x40 #x00 #x00 #x00 #xC0 #x40 #x00 #x00   ; f32 BE: 2.0, -3.0
              #x3F #x00 #x00 #x00 #x3F #x80 #x00 #x00))) ; f32 BE: 0.5, 1.0
  (dotimes (i 24)
    (mem-write 8 (+ #x10050700 i) (aref seed i) :le)))

;; Seed Broadway lwarx/stwcx. target word (80005100h) and different-address granule (80005200h).
(sys.gc::gc-write32 #x00005100 #x11223344)
(sys.gc::gc-write32 #x00005200 #x00000000)

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs (EA 30000000h-3FFFFFFFh unmapped by BATs -> Hashed Page Table).
;; Start with MSR = EE | IR | DR (0x8030), FP=0 for lazy FP Unavailable (0x800).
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

;; === Broadway real-mode exception vector 0x400: ISI Secondary PTEG (H=1) handler ===
(sys.gc::gc-write32 #x00000400 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000404 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000408 #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x0000040C #x812C0010) ; lwz r9, 0x10(r12) (isi_cnt)
(sys.gc::gc-write32 #x00000410 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000414 #x912C0010) ; stw r9, 0x10(r12)
(sys.gc::gc-write32 #x00000418 #x7D3A02A6) ; mfspr r9, SRR0 (26)
(sys.gc::gc-write32 #x0000041C #x912C0014) ; stw r9, 0x14(r12) (isi_srr0)
(sys.gc::gc-write32 #x00000420 #x3D600010) ; lis r11, 0x0010
(sys.gc::gc-write32 #x00000424 #x616BE280) ; ori r11, r11, 0xE280 (code PTEG2 PA, H=1)
(sys.gc::gc-write32 #x00000428 #x3D408000) ; lis r10, 0x8000
(sys.gc::gc-write32 #x0000042C #x614A1AC0) ; ori r10, r10, 0x1AC0 (V=1|VSID=0x35|H=1|API=0)
(sys.gc::gc-write32 #x00000430 #x914B0000) ; stw r10, 0x00(r11)
(sys.gc::gc-write32 #x00000434 #x3D401004) ; lis r10, 0x1004
(sys.gc::gc-write32 #x00000438 #x614A0002) ; ori r10, r10, 0x0002 (RPN=0x10040|PP=10 RW)
(sys.gc::gc-write32 #x0000043C #x914B0004) ; stw r10, 0x04(r11)
(sys.gc::gc-write32 #x00000440 #x7C004A64) ; tlbie r9
(sys.gc::gc-write32 #x00000444 #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00000448 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x0000044C #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x500: multi-source PI External IRQ handler ===
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x812C0028) ; lwz r9, 0x28(r12) (total_irqs)
(sys.gc::gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000051C #x912C0028) ; stw r9, 0x28(r12)
(sys.gc::gc-write32 #x00000520 #x71690100) ; andi. r9, r11, 0x0100 (VI)
(sys.gc::gc-write32 #x00000524 #x41820018) ; beq check_pe_tok
(sys.gc::gc-write32 #x00000528 #x39201000) ; li r9, 0x1000
(sys.gc::gc-write32 #x0000052C #xB12A2030) ; sth r9, 0x2030(r10) (VI_DI0 ack)
(sys.gc::gc-write32 #x00000530 #x812C0018) ; lwz r9, 0x18(r12) (vi_cnt)
(sys.gc::gc-write32 #x00000534 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000538 #x912C0018) ; stw r9, 0x18(r12)
(sys.gc::gc-write32 #x0000053C #x71690200) ; andi. r9, r11, 0x0200 (PE_TOKEN)
(sys.gc::gc-write32 #x00000540 #x41820020) ; beq check_pe_fin
(sys.gc::gc-write32 #x00000544 #xA12A100E) ; lhz r9, 0x100E(r10) (PE_TOKEN)
(sys.gc::gc-write32 #x00000548 #x912C0020) ; stw r9, 0x20(r12) (pe_token_val)
(sys.gc::gc-write32 #x0000054C #x39200007) ; li r9, 0x0007
(sys.gc::gc-write32 #x00000550 #xB12A100A) ; sth r9, 0x100A(r10) (PE_INTR ack token)
(sys.gc::gc-write32 #x00000554 #x812C001C) ; lwz r9, 0x1C(r12) (pe_tok_cnt)
(sys.gc::gc-write32 #x00000558 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000055C #x912C001C) ; stw r9, 0x1C(r12)
(sys.gc::gc-write32 #x00000560 #x71690400) ; andi. r9, r11, 0x0400 (PE_FINISH)
(sys.gc::gc-write32 #x00000564 #x41820018) ; beq check_ipc
(sys.gc::gc-write32 #x00000568 #x3920000B) ; li r9, 0x000B
(sys.gc::gc-write32 #x0000056C #xB12A100A) ; sth r9, 0x100A(r10) (PE_INTR ack finish)
(sys.gc::gc-write32 #x00000570 #x812C0024) ; lwz r9, 0x24(r12) (pe_fin_cnt)
(sys.gc::gc-write32 #x00000574 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000578 #x912C0024) ; stw r9, 0x24(r12)
(sys.gc::gc-write32 #x0000057C #x71694000) ; andi. r9, r11, 0x4000 (ACR/IPC)
(sys.gc::gc-write32 #x00000580 #x4182002C) ; beq irq_done
(sys.gc::gc-write32 #x00000584 #x3D400D00) ; lis r10, 0x0D00
(sys.gc::gc-write32 #x00000588 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x0000058C #x912C0004) ; stw r9, 0x04(r12) (last_armmsg)
(sys.gc::gc-write32 #x00000590 #x39200016) ; li r9, 0x0016 (IY1 | Y1_W1C | Y2_W1C)
(sys.gc::gc-write32 #x00000594 #x912A0004) ; stw r9, 0x0004(r10) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000598 #x3D204000) ; lis r9, 0x4000
(sys.gc::gc-write32 #x0000059C #x912A0030) ; stw r9, 0x0030(r10) (HW_PPCIRQFLAG W1C)
(sys.gc::gc-write32 #x000005A0 #x812C0000) ; lwz r9, 0x00(r12) (ipc_cnt)
(sys.gc::gc-write32 #x000005A4 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x000005A8 #x912C0000) ; stw r9, 0x00(r12)
(sys.gc::gc-write32 #x000005AC #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x000005B0 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x800: lazy FP Unavailable handler ===
(sys.gc::gc-write32 #x00000800 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000804 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000808 #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x0000080C #x812C002C) ; lwz r9, 0x2C(r12) (fp_cnt)
(sys.gc::gc-write32 #x00000810 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000814 #x912C002C) ; stw r9, 0x2C(r12)
(sys.gc::gc-write32 #x00000818 #x7D5B02A6) ; mfspr r10, SRR1 (27)
(sys.gc::gc-write32 #x0000081C #x614A2000) ; ori r10, r10, 0x2000 (MSR.FP=1)
(sys.gc::gc-write32 #x00000820 #x7D5B03A6) ; mtspr SRR1 (27), r10
(sys.gc::gc-write32 #x00000824 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000828 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x900: periodic Decrementer (DEC) handler ===
(sys.gc::gc-write32 #x00000900 #x7D600026) ; mfcr r11
(sys.gc::gc-write32 #x00000904 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000908 #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x0000090C #x812C0008) ; lwz r9, 0x08(r12) (dec_cnt)
(sys.gc::gc-write32 #x00000910 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000914 #x912C0008) ; stw r9, 0x08(r12)
(sys.gc::gc-write32 #x00000918 #x2C090001) ; cmpwi r9, 1
(sys.gc::gc-write32 #x0000091C #x40820018) ; bne tick2
(sys.gc::gc-write32 #x00000920 #x7D2C42E6) ; mftb r9
(sys.gc::gc-write32 #x00000924 #x912C0030) ; stw r9, 0x30(r12) (tb_tick1)
(sys.gc::gc-write32 #x00000928 #x39200001) ; li r9, 1
(sys.gc::gc-write32 #x0000092C #x7D3603A6) ; mtdec r9
(sys.gc::gc-write32 #x00000930 #x48000020) ; b dec_done
(sys.gc::gc-write32 #x00000934 #x2C090002) ; cmpwi r9, 2
(sys.gc::gc-write32 #x00000938 #x4082000C) ; bne dec_stop
(sys.gc::gc-write32 #x0000093C #x7D2C42E6) ; mftb r9
(sys.gc::gc-write32 #x00000940 #x912C0034) ; stw r9, 0x34(r12) (tb_tick2)
(sys.gc::gc-write32 #x00000944 #x3D207FFF) ; lis r9, 0x7FFF
(sys.gc::gc-write32 #x00000948 #x6129FFFF) ; ori r9, r9, 0xFFFF
(sys.gc::gc-write32 #x0000094C #x7D3603A6) ; mtdec r9 (disarm DEC)
(sys.gc::gc-write32 #x00000950 #x7D6FF120) ; mtcrf 0xFF, r11
(sys.gc::gc-write32 #x00000954 #x4C000064) ; rfi

;; === Broadway MEM2 stub (PA 10040000h / EA 30040000h via Secondary PTEG H=1) ===
(sys.gc::gc-write32 #x10040000 #x3E60B150) ; lis r19, 0xB150
(sys.gc::gc-write32 #x10040004 #x6273C0DE) ; ori r19, r19, 0xC0DE
(sys.gc::gc-write32 #x10040008 #x926E0038) ; stw r19, 0x38(r14) (isi_stub_mark)
(sys.gc::gc-write32 #x1004000C #x4E800020) ; blr

;; === Broadway PPC32 main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (telemetry VA 90004000h)
(sys.gc::gc-write32 #x00003108 #x3DE03005) ; lis r15, 0x3005 (shared MEM2 EA via HPT 30050000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3E40CC00) ; lis r18, 0xCC00
(sys.gc::gc-write32 #x00003118 #x62528000) ; ori r18, r18, 0x8000 (WGP 0xCC008000)
(sys.gc::gc-write32 #x0000311C #x3E600010) ; lis r19, 0x0010 (HTABORG=00100000h, MASK=0)
(sys.gc::gc-write32 #x00003120 #x7E7903A6) ; mtspr SDR1(25), r19
(sys.gc::gc-write32 #x00003124 #x3A600035) ; li r19, 0x0035 (VSID=0x35)
(sys.gc::gc-write32 #x00003128 #x7E6301A4) ; mtsr 3, r19
(sys.gc::gc-write32 #x0000312C #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00003130 #x3D608010) ; lis r11, 0x8010
(sys.gc::gc-write32 #x00003134 #x616B1940) ; ori r11, r11, 0x1940 (data PTEG1 VA)
(sys.gc::gc-write32 #x00003138 #x3E608000) ; lis r19, 0x8000
(sys.gc::gc-write32 #x0000313C #x62731A80) ; ori r19, r19, 0x1A80 (V=1|VSID=0x35|H=0|API=0)
(sys.gc::gc-write32 #x00003140 #x926B0000) ; stw r19, 0x00(r11)
(sys.gc::gc-write32 #x00003144 #x3E601005) ; lis r19, 0x1005
(sys.gc::gc-write32 #x00003148 #x62730002) ; ori r19, r19, 0x0002 (RPN=0x10050|PP=10 RW)
(sys.gc::gc-write32 #x0000314C #x926B0004) ; stw r19, 0x04(r11)
(sys.gc::gc-write32 #x00003150 #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00003154 #x3A604700) ; li r19, 0x4700
(sys.gc::gc-write32 #x00003158 #x92703004) ; stw r19, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000315C #x3E604000) ; lis r19, 0x4000
(sys.gc::gc-write32 #x00003160 #x92710034) ; stw r19, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003164 #x3E603004) ; lis r19, 0x3004
(sys.gc::gc-write32 #x00003168 #x7E6803A6) ; mtlr r19
(sys.gc::gc-write32 #x0000316C #x4E800021) ; blrl (EA 30040000h -> ISI H=1)
(sys.gc::gc-write32 #x00003170 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x00003174 #x7E7603A6) ; mtdec r19
(sys.gc::gc-write32 #x00003178 #x826E0008) ; lwz r19, 0x08(r14) (dec_cnt)
(sys.gc::gc-write32 #x0000317C #x2C130002) ; cmpwi r19, 2
(sys.gc::gc-write32 #x00003180 #x4180FFF8) ; blt wait_dec
(sys.gc::gc-write32 #x00003184 #x3E60B150) ; lis r19, 0xB150
(sys.gc::gc-write32 #x00003188 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000318C #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003190 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003194 #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003198 #x3E60A000) ; lis r19, 0xA000 (HID2 LSQE|PSE)
(sys.gc::gc-write32 #x0000319C #x7E78E3A6) ; mtspr 920, r19 (HID2)
(sys.gc::gc-write32 #x000031A0 #x3A600000) ; li r19, 0
(sys.gc::gc-write32 #x000031A4 #x7E70E3A6) ; mtspr 912, r19 (GQR0)
(sys.gc::gc-write32 #x000031A8 #x3E600405) ; lis r19, 0x0405
(sys.gc::gc-write32 #x000031AC #x62730207) ; ori r19, r19, 0x0207
(sys.gc::gc-write32 #x000031B0 #x7E72E3A6) ; mtspr 914, r19 (GQR2)
(sys.gc::gc-write32 #x000031B4 #x3EC09005) ; lis r22, 0x9005
(sys.gc::gc-write32 #x000031B8 #x62D60700) ; ori r22, r22, 0x0700 (PS input VA)
(sys.gc::gc-write32 #x000031BC #x3EE09005) ; lis r23, 0x9005
(sys.gc::gc-write32 #x000031C0 #x62F70800) ; ori r23, r23, 0x0800 (PS output VA)
(sys.gc::gc-write32 #x000031C4 #xE0162000) ; psq_l f0, 0(r22), 0, 2 (triggers FP Unavail 0x800)
(sys.gc::gc-write32 #x000031C8 #xE0362004) ; psq_l f1, 4(r22), 0, 2
(sys.gc::gc-write32 #x000031CC #xE0560008) ; psq_l f2, 8(r22), 0, 0
(sys.gc::gc-write32 #x000031D0 #xE0760010) ; psq_l f3, 16(r22), 0, 0
(sys.gc::gc-write32 #x000031D4 #x108018BA) ; ps_madd f4, f0, f2, f3
(sys.gc::gc-write32 #x000031D8 #x10A118BA) ; ps_madd f5, f1, f2, f3
(sys.gc::gc-write32 #x000031DC #xF0972000) ; psq_st f4, 0(r23), 0, 2
(sys.gc::gc-write32 #x000031E0 #xF0B72004) ; psq_st f5, 4(r23), 0, 2
(sys.gc::gc-write32 #x000031E4 #x82970000) ; lwz r20, 0(r23)
(sys.gc::gc-write32 #x000031E8 #x928E003C) ; stw r20, 0x3C(r14) (ps_w0)
(sys.gc::gc-write32 #x000031EC #x82B70004) ; lwz r21, 4(r23)
(sys.gc::gc-write32 #x000031F0 #x92AE0040) ; stw r21, 0x40(r14) (ps_w1)
(sys.gc::gc-write32 #x000031F4 #x3E608000) ; lis r19, 0x8000
(sys.gc::gc-write32 #x000031F8 #x62735100) ; ori r19, r19, 0x5100 (CAS target VA)
(sys.gc::gc-write32 #x000031FC #x3F008000) ; lis r24, 0x8000
(sys.gc::gc-write32 #x00003200 #x63185200) ; ori r24, r24, 0x5200 (other VA)
(sys.gc::gc-write32 #x00003204 #x7E809828) ; lwarx r20, 0, r19
(sys.gc::gc-write32 #x00003208 #x3EA05A5A) ; lis r21, 0x5A5A
(sys.gc::gc-write32 #x0000320C #x62B51234) ; ori r21, r21, 0x1234
(sys.gc::gc-write32 #x00003210 #x7EA0992D) ; stwcx. r21, 0, r19 (expect CR0.EQ=1)
(sys.gc::gc-write32 #x00003214 #x7EC00026) ; mfcr r22
(sys.gc::gc-write32 #x00003218 #x56D6273E) ; rlwinm r22, r22, 4, 28, 31
(sys.gc::gc-write32 #x0000321C #x82F30000) ; lwz r23, 0(r19)
(sys.gc::gc-write32 #x00003220 #x92EE0044) ; stw r23, 0x44(r14) (cas_ok_val)
(sys.gc::gc-write32 #x00003224 #x92CE0048) ; stw r22, 0x48(r14) (cas_ok_cr0)
(sys.gc::gc-write32 #x00003228 #x7E809828) ; lwarx r20, 0, r19
(sys.gc::gc-write32 #x0000322C #x7E80C12D) ; stwcx. r20, 0, r24 (clears reserve)
(sys.gc::gc-write32 #x00003230 #x3EA0BAD0) ; lis r21, 0xBAD0
(sys.gc::gc-write32 #x00003234 #x62B5BEEF) ; ori r21, r21, 0xBEEF
(sys.gc::gc-write32 #x00003238 #x7EA0992D) ; stwcx. r21, 0, r19 (expect CR0.EQ=0)
(sys.gc::gc-write32 #x0000323C #x7EC00026) ; mfcr r22
(sys.gc::gc-write32 #x00003240 #x56D6273E) ; rlwinm r22, r22, 4, 28, 31
(sys.gc::gc-write32 #x00003244 #x92CE004C) ; stw r22, 0x4C(r14) (cas_fail_cr0)
(sys.gc::gc-write32 #x00003248 #x3A600003) ; li r19, 0x0003
(sys.gc::gc-write32 #x0000324C #xB270100A) ; sth r19, 0x100A(r16) (PE_INTR enable)
(sys.gc::gc-write32 #x00003250 #x3A609001) ; li r19, 0xFFFF9001
(sys.gc::gc-write32 #x00003254 #xB2702030) ; sth r19, 0x2030(r16) (VI_DI0 fire)
(sys.gc::gc-write32 #x00003258 #x3A600061) ; li r19, 0x61 (LOAD_BP_REG)
(sys.gc::gc-write32 #x0000325C #x9A720000) ; stb r19, 0(r18) (WGP 0xCC008000)
(sys.gc::gc-write32 #x00003260 #x3E604800) ; lis r19, 0x4800
(sys.gc::gc-write32 #x00003264 #x62731500) ; ori r19, r19, 0x1500 (Token 0x1500)
(sys.gc::gc-write32 #x00003268 #x92720000) ; stw r19, 0(r18) (WGP)
(sys.gc::gc-write32 #x0000326C #x3A600061) ; li r19, 0x61 (LOAD_BP_REG)
(sys.gc::gc-write32 #x00003270 #x9A720000) ; stb r19, 0(r18) (WGP 0xCC008000)
(sys.gc::gc-write32 #x00003274 #x3E604500) ; lis r19, 0x4500
(sys.gc::gc-write32 #x00003278 #x62730002) ; ori r19, r19, 0x0002 (DrawDone)
(sys.gc::gc-write32 #x0000327C #x92720000) ; stw r19, 0(r18) (WGP)
(sys.gc::gc-write32 #x00003280 #x826E0000) ; lwz r19, 0x00(r14) (ipc_cnt)
(sys.gc::gc-write32 #x00003284 #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x00003288 #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x0000328C #x828F0000) ; lwz r20, 0x0(r15) (pt_w0)
(sys.gc::gc-write32 #x00003290 #x3E606BC1) ; lis r19, 0x6BC1
(sys.gc::gc-write32 #x00003294 #x6273BEE2) ; ori r19, r19, 0xBEE2
(sys.gc::gc-write32 #x00003298 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x0000329C #x408200FC) ; bne send_ack
(sys.gc::gc-write32 #x000032A0 #x828F0004) ; lwz r20, 0x4(r15) (pt_w1)
(sys.gc::gc-write32 #x000032A4 #x3E602E40) ; lis r19, 0x2E40
(sys.gc::gc-write32 #x000032A8 #x62739F96) ; ori r19, r19, 0x9F96
(sys.gc::gc-write32 #x000032AC #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000032B0 #x408200E8) ; bne send_ack
(sys.gc::gc-write32 #x000032B4 #x828F0008) ; lwz r20, 0x8(r15) (pt_w2)
(sys.gc::gc-write32 #x000032B8 #x3E60E93D) ; lis r19, 0xE93D
(sys.gc::gc-write32 #x000032BC #x62737E11) ; ori r19, r19, 0x7E11
(sys.gc::gc-write32 #x000032C0 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000032C4 #x408200D4) ; bne send_ack
(sys.gc::gc-write32 #x000032C8 #x828F000C) ; lwz r20, 0xC(r15) (pt_w3)
(sys.gc::gc-write32 #x000032CC #x3E607393) ; lis r19, 0x7393
(sys.gc::gc-write32 #x000032D0 #x6273172A) ; ori r19, r19, 0x172A
(sys.gc::gc-write32 #x000032D4 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000032D8 #x408200C0) ; bne send_ack
(sys.gc::gc-write32 #x000032DC #x828F0080) ; lwz r20, 0x80(r15) (sha_w0)
(sys.gc::gc-write32 #x000032E0 #x3E602137) ; lis r19, 0x2137
(sys.gc::gc-write32 #x000032E4 #x6273B53F) ; ori r19, r19, 0xB53F
(sys.gc::gc-write32 #x000032E8 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000032EC #x408200AC) ; bne send_ack
(sys.gc::gc-write32 #x000032F0 #x828F0084) ; lwz r20, 0x84(r15) (sha_w1)
(sys.gc::gc-write32 #x000032F4 #x3E60EF34) ; lis r19, 0xEF34
(sys.gc::gc-write32 #x000032F8 #x6273D0D3) ; ori r19, r19, 0xD0D3
(sys.gc::gc-write32 #x000032FC #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003300 #x40820098) ; bne send_ack
(sys.gc::gc-write32 #x00003304 #x828F0088) ; lwz r20, 0x88(r15) (sha_w2)
(sys.gc::gc-write32 #x00003308 #x3E601EC3) ; lis r19, 0x1EC3
(sys.gc::gc-write32 #x0000330C #x627388C3) ; ori r19, r19, 0x88C3
(sys.gc::gc-write32 #x00003310 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003314 #x40820084) ; bne send_ack
(sys.gc::gc-write32 #x00003318 #x828F008C) ; lwz r20, 0x8C(r15) (sha_w3)
(sys.gc::gc-write32 #x0000331C #x3E60966E) ; lis r19, 0x966E
(sys.gc::gc-write32 #x00003320 #x6273DE21) ; ori r19, r19, 0xDE21
(sys.gc::gc-write32 #x00003324 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003328 #x40820070) ; bne send_ack
(sys.gc::gc-write32 #x0000332C #x828F0090) ; lwz r20, 0x90(r15) (sha_w4)
(sys.gc::gc-write32 #x00003330 #x3E605F50) ; lis r19, 0x5F50
(sys.gc::gc-write32 #x00003334 #x6273D07B) ; ori r19, r19, 0xD07B
(sys.gc::gc-write32 #x00003338 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x0000333C #x4082005C) ; bne send_ack
(sys.gc::gc-write32 #x00003340 #x828F0400) ; lwz r20, 0x400(r15) (otp_key)
(sys.gc::gc-write32 #x00003344 #x3E60C0FF) ; lis r19, 0xC0FF
(sys.gc::gc-write32 #x00003348 #x6273E150) ; ori r19, r19, 0xE150
(sys.gc::gc-write32 #x0000334C #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003350 #x40820048) ; bne send_ack
(sys.gc::gc-write32 #x00003354 #x828F0404) ; lwz r20, 0x404(r15) (seeprom_rd)
(sys.gc::gc-write32 #x00003358 #x3E600000) ; lis r19, 0x0000
(sys.gc::gc-write32 #x0000335C #x6273B150) ; ori r19, r19, 0xB150
(sys.gc::gc-write32 #x00003360 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003364 #x40820034) ; bne send_ack
(sys.gc::gc-write32 #x00003368 #x828F0408) ; lwz r20, 0x408(r15) (seeprom_match)
(sys.gc::gc-write32 #x0000336C #x3E600000) ; lis r19, 0x0000
(sys.gc::gc-write32 #x00003370 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x00003374 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003378 #x40820020) ; bne send_ack
(sys.gc::gc-write32 #x0000337C #x828F040C) ; lwz r20, 0x40C(r15) (nand_match)
(sys.gc::gc-write32 #x00003380 #x3E600000) ; lis r19, 0x0000
(sys.gc::gc-write32 #x00003384 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x00003388 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x0000338C #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x00003390 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x00003394 #x926E0050) ; stw r19, 0x50(r14) (ppc_verify_ok=1)
(sys.gc::gc-write32 #x00003398 #x3E60B150) ; lis r19, 0xB150
(sys.gc::gc-write32 #x0000339C #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x000033A0 #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x000033A4 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x000033A8 #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000033AC #x3E60B150) ; lis r19, 0xB150
(sys.gc::gc-write32 #x000033B0 #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x000033B4 #x926E0054) ; stw r19, 0x54(r14) (ppc_done)
(sys.gc::gc-write32 #x000033B8 #x48000000) ; b . (halt)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F041C) ; LDR R0, =0x0D800000 (HW_BASE)
(starlet-sram-write32 #x0044 #xE59F841C) ; LDR R8, =0x10004100 (ARM_STATS)
(starlet-sram-write32 #x0048 #xE59F141C) ; LDR R1, =0x00001000 (BOOT0_LOCK)
(starlet-sram-write32 #x004C #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0050 #xE59F4418) ; LDR R4, =0x10008000 (L1_TABLE)
(starlet-sram-write32 #x0054 #xE59F1418) ; LDR R1, =0x0D000C12 (SEC_0D0)
(starlet-sram-write32 #x0058 #xE5841340) ; STR R1, [R4, #0x340]
(starlet-sram-write32 #x005C #xE59F1414) ; LDR R1, =0x0D400C12 (SEC_0D4)
(starlet-sram-write32 #x0060 #xE5841350) ; STR R1, [R4, #0x350]
(starlet-sram-write32 #x0064 #xE59F1410) ; LDR R1, =0x0D800C12 (SEC_0D8)
(starlet-sram-write32 #x0068 #xE5841360) ; STR R1, [R4, #0x360]
(starlet-sram-write32 #x006C #xE59F140C) ; LDR R1, =0x10000C12 (SEC_100)
(starlet-sram-write32 #x0070 #xE5841400) ; STR R1, [R4, #0x400]
(starlet-sram-write32 #x0074 #xE59F1408) ; LDR R1, =0xFFF00C12 (SEC_FFF)
(starlet-sram-write32 #x0078 #xE2842DFF) ; ADD R2, R4, #0x3FC0
(starlet-sram-write32 #x007C #xE582103C) ; STR R1, [R2, #0x3C]
(starlet-sram-write32 #x0080 #xE3A01001) ; MOV R1, #0x01 (Dom0=Client)
(starlet-sram-write32 #x0084 #xEE031F10) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(starlet-sram-write32 #x0088 #xEE024F10) ; MCR p15, 0, R4, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x008C #xE59F13F4) ; LDR R1, =0x00002079 (SCTLR_VAL)
(starlet-sram-write32 #x0090 #xEE011F10) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x0094 #xEE111F10) ; MRC p15, 0, R1, c1, c0, 0
(starlet-sram-write32 #x0098 #xE5881004) ; STR R1, [R8, #0x04] (arm_sctlr)
(starlet-sram-write32 #x009C #xEE121F10) ; MRC p15, 0, R1, c2, c0, 0
(starlet-sram-write32 #x00A0 #xE5881008) ; STR R1, [R8, #0x08] (arm_ttbr)
(starlet-sram-write32 #x00A4 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x00A8 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00AC #xE3E02000) ; MVN R2, #0
(starlet-sram-write32 #x00B0 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x00B4 #xE590100C) ; LDR R1, [R0, #0x00C]
(starlet-sram-write32 #x00B8 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x00BC #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x00C0 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x00C4 #xE5883000) ; STR R3, [R8, #0x00] (arm_start_ppcmsg)
(starlet-sram-write32 #x00C8 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00CC #xE580100C) ; STR R1, [R0, #0x00C]
(starlet-sram-write32 #x00D0 #xE5802038) ; STR R2, [R0, #0x038] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x00D4 #xE59F93B0) ; LDR R9, =0x10050400 (SHARED_RESULTS)
(starlet-sram-write32 #x00D8 #xE59F13B0) ; LDR R1, =0x80000005 (OTP_SLOT5)
(starlet-sram-write32 #x00DC #xE58011EC) ; STR R1, [R0, #0x1EC] (HW_OTPCMD)
(starlet-sram-write32 #x00E0 #xE59021F0) ; LDR R2, [R0, #0x1F0] (HW_OTPDATA)
(starlet-sram-write32 #x00E4 #xE588200C) ; STR R2, [R8, #0x0C] (arm_otp_key LE)
(starlet-sram-write32 #x00E8 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x00EC #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x00F0 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x00F4 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x00F8 #xE5892000) ; STR R2, [R9, #0x00] (otp_key BE @ 10050400h)
(starlet-sram-write32 #x00FC #xE3A0AC04) ; MOV R10, #0x0400 (CS)
(starlet-sram-write32 #x0100 #xE3A0BC08) ; MOV R11, #0x0800 (CLK)
(starlet-sram-write32 #x0104 #xE3A0CC10) ; MOV R12, #0x1000 (MOSI)
(starlet-sram-write32 #x0108 #xE3A06C20) ; MOV R6, #0x2000 (MISO)
(starlet-sram-write32 #x010C #xE18A100B) ; ORR R1, R10, R11
(starlet-sram-write32 #x0110 #xE181100C) ; ORR R1, R1, R12 (0x1C00)
(starlet-sram-write32 #x0114 #xE58010E4) ; STR R1, [R0, #0x0E4] (HW_GPIO_DIR)
(starlet-sram-write32 #x0118 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x011C #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x0120 #xE59F436C) ; LDR R4, =0x00000260 (EWEN)
(starlet-sram-write32 #x0124 #xE3A0500A) ; MOV R5, #10
(starlet-sram-write32 #x0128 #xEB0000BB) ; BL send_bits
(starlet-sram-write32 #x012C #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x0130 #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x0134 #xE59F435C) ; LDR R4, =0x00000289 (WRITE slot 9)
(starlet-sram-write32 #x0138 #xE3A0500A) ; MOV R5, #10
(starlet-sram-write32 #x013C #xEB0000B6) ; BL send_bits
(starlet-sram-write32 #x0140 #xE59F4354) ; LDR R4, =0x0000B150 (SEEPROM_VAL)
(starlet-sram-write32 #x0144 #xE5884010) ; STR R4, [R8, #0x10] (arm_seeprom_wr)
(starlet-sram-write32 #x0148 #xE3A05010) ; MOV R5, #16
(starlet-sram-write32 #x014C #xEB0000B2) ; BL send_bits
(starlet-sram-write32 #x0150 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x0154 #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x0158 #xE59F4340) ; LDR R4, =0x00000309 (READ slot 9)
(starlet-sram-write32 #x015C #xE3A0500A) ; MOV R5, #10
(starlet-sram-write32 #x0160 #xEB0000AD) ; BL send_bits
(starlet-sram-write32 #x0164 #xE3A07000) ; MOV R7, #0 (readback accum)
(starlet-sram-write32 #x0168 #xE3A05010) ; MOV R5, #16
(starlet-sram-write32 #x016C #xE580A0E0) ; STR R10, [R0, #0x0E0] (CS, CLK=0)
(starlet-sram-write32 #x0170 #xE18A100B) ; ORR R1, R10, R11 (CS|CLK)
(starlet-sram-write32 #x0174 #xE58010E0) ; STR R1, [R0, #0x0E0] (rising edge)
(starlet-sram-write32 #x0178 #xE59020E8) ; LDR R2, [R0, #0x0E8] (HW_GPIO_IN)
(starlet-sram-write32 #x017C #xE1A07087) ; LSL R7, R7, #1
(starlet-sram-write32 #x0180 #xE1120006) ; TST R2, R6 (MISO)
(starlet-sram-write32 #x0184 #x13877001) ; ORRNE R7, R7, #1
(starlet-sram-write32 #x0188 #xE2555001) ; SUBS R5, R5, #1
(starlet-sram-write32 #x018C #x1AFFFFF6) ; BNE read_loop
(starlet-sram-write32 #x0190 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x0194 #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x0198 #xE5887014) ; STR R7, [R8, #0x14] (arm_seeprom_rd)
(starlet-sram-write32 #x019C #xE59F4300) ; LDR R4, =0x00000200 (EWDS)
(starlet-sram-write32 #x01A0 #xE3A0500A) ; MOV R5, #10
(starlet-sram-write32 #x01A4 #xEB00009C) ; BL send_bits
(starlet-sram-write32 #x01A8 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x01AC #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x01B0 #xE59F42E4) ; LDR R4, =0x0000B150 (SEEPROM_VAL)
(starlet-sram-write32 #x01B4 #xE3A03000) ; MOV R3, #0
(starlet-sram-write32 #x01B8 #xE1570004) ; CMP R7, R4
(starlet-sram-write32 #x01BC #x03A03001) ; MOVEQ R3, #1
(starlet-sram-write32 #x01C0 #xE5883018) ; STR R3, [R8, #0x18] (arm_seeprom_match)
(starlet-sram-write32 #x01C4 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x01C8 #xE5C91004) ; STRB R1, [R9, #4]
(starlet-sram-write32 #x01CC #xE5C91005) ; STRB R1, [R9, #5]
(starlet-sram-write32 #x01D0 #xE1A02427) ; LSR R2, R7, #8
(starlet-sram-write32 #x01D4 #xE5C92006) ; STRB R2, [R9, #6]
(starlet-sram-write32 #x01D8 #xE5C97007) ; STRB R7, [R9, #7]
(starlet-sram-write32 #x01DC #xE5C91008) ; STRB R1, [R9, #8]
(starlet-sram-write32 #x01E0 #xE5C91009) ; STRB R1, [R9, #9]
(starlet-sram-write32 #x01E4 #xE5C9100A) ; STRB R1, [R9, #10]
(starlet-sram-write32 #x01E8 #xE5C9300B) ; STRB R3, [R9, #11]
(starlet-sram-write32 #x01EC #xE59F42B4) ; LDR R4, =0x0D010000 (HW_NAND_BASE)
(starlet-sram-write32 #x01F0 #xE59FA2B4) ; LDR R10, =0x10050200 (NAND_SRC_CT)
(starlet-sram-write32 #x01F4 #xE59FB2B4) ; LDR R11, =0x10050100 (NAND_RD_CT)
(starlet-sram-write32 #x01F8 #xE3A0C000) ; MOV R12, #0 (nand_irq_cnt)
(starlet-sram-write32 #x01FC #xE3A01046) ; MOV R1, #70 (NAND page 70)
(starlet-sram-write32 #x0200 #xE584100C) ; STR R1, [R4, #0x00C] (HW_NAND_ADDR1)
(starlet-sram-write32 #x0204 #xE584A010) ; STR R10, [R4, #0x010] (DATABUF=SRC)
(starlet-sram-write32 #x0208 #xE59F12A4) ; LDR R1, =0xC8800010 (NAND_PROG_80)
(starlet-sram-write32 #x020C #xE5841000) ; STR R1, [R4, #0x000]
(starlet-sram-write32 #x0210 #xEB00008D) ; BL nand_irq_ack
(starlet-sram-write32 #x0214 #xE59F129C) ; LDR R1, =0xC8100010 (NAND_PROG_10)
(starlet-sram-write32 #x0218 #xE5841000) ; STR R1, [R4, #0x000]
(starlet-sram-write32 #x021C #xEB00008A) ; BL nand_irq_ack
(starlet-sram-write32 #x0220 #xE584B010) ; STR R11, [R4, #0x010] (DATABUF=RD)
(starlet-sram-write32 #x0224 #xE59F1290) ; LDR R1, =0xD0300010 (NAND_READ_30)
(starlet-sram-write32 #x0228 #xE5841000) ; STR R1, [R4, #0x000]
(starlet-sram-write32 #x022C #xEB000086) ; BL nand_irq_ack
(starlet-sram-write32 #x0230 #xE588C01C) ; STR R12, [R8, #0x1C] (arm_nand_irq_cnt)
(starlet-sram-write32 #x0234 #xE59B5000) ; LDR R5, [R11, #0]
(starlet-sram-write32 #x0238 #xE5885024) ; STR R5, [R8, #0x24] (arm_nand_rd0)
(starlet-sram-write32 #x023C #xE3A03000) ; MOV R3, #0
(starlet-sram-write32 #x0240 #xE59A5000) ; LDR R5, [R10, #0]
(starlet-sram-write32 #x0244 #xE59B6000) ; LDR R6, [R11, #0]
(starlet-sram-write32 #x0248 #xE1550006) ; CMP R5, R6
(starlet-sram-write32 #x024C #x1A00000C) ; BNE nand_cmp_done
(starlet-sram-write32 #x0250 #xE59A5004) ; LDR R5, [R10, #4]
(starlet-sram-write32 #x0254 #xE59B6004) ; LDR R6, [R11, #4]
(starlet-sram-write32 #x0258 #xE1550006) ; CMP R5, R6
(starlet-sram-write32 #x025C #x1A000008) ; BNE nand_cmp_done
(starlet-sram-write32 #x0260 #xE59A5008) ; LDR R5, [R10, #8]
(starlet-sram-write32 #x0264 #xE59B6008) ; LDR R6, [R11, #8]
(starlet-sram-write32 #x0268 #xE1550006) ; CMP R5, R6
(starlet-sram-write32 #x026C #x1A000004) ; BNE nand_cmp_done
(starlet-sram-write32 #x0270 #xE59A500C) ; LDR R5, [R10, #12]
(starlet-sram-write32 #x0274 #xE59B600C) ; LDR R6, [R11, #12]
(starlet-sram-write32 #x0278 #xE1550006) ; CMP R5, R6
(starlet-sram-write32 #x027C #x1A000000) ; BNE nand_cmp_done
(starlet-sram-write32 #x0280 #xE3A03001) ; MOV R3, #1
(starlet-sram-write32 #x0284 #xE5883020) ; STR R3, [R8, #0x20] (arm_nand_match)
(starlet-sram-write32 #x0288 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x028C #xE5C9100C) ; STRB R1, [R9, #12]
(starlet-sram-write32 #x0290 #xE5C9100D) ; STRB R1, [R9, #13]
(starlet-sram-write32 #x0294 #xE5C9100E) ; STRB R1, [R9, #14]
(starlet-sram-write32 #x0298 #xE5C9300F) ; STRB R3, [R9, #15] (nand_match BE @ 1005040Ch)
(starlet-sram-write32 #x029C #xE59F421C) ; LDR R4, =0x0D020000 (HW_AES_BASE)
(starlet-sram-write32 #x02A0 #xE59F621C) ; LDR R6, =0x10005100 (KEY_IV_BASE)
(starlet-sram-write32 #x02A4 #xE5962000) ; LDR R2, [R6, #0] (key[0])
(starlet-sram-write32 #x02A8 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x02AC #xE5962004) ; LDR R2, [R6, #4] (key[1])
(starlet-sram-write32 #x02B0 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x02B4 #xE5962008) ; LDR R2, [R6, #8] (key[2])
(starlet-sram-write32 #x02B8 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x02BC #xE596200C) ; LDR R2, [R6, #12] (key[3])
(starlet-sram-write32 #x02C0 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x02C4 #xE5962010) ; LDR R2, [R6, #16] (iv[0])
(starlet-sram-write32 #x02C8 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x02CC #xE5962014) ; LDR R2, [R6, #20] (iv[1])
(starlet-sram-write32 #x02D0 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x02D4 #xE5962018) ; LDR R2, [R6, #24] (iv[2])
(starlet-sram-write32 #x02D8 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x02DC #xE596201C) ; LDR R2, [R6, #28] (iv[3])
(starlet-sram-write32 #x02E0 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x02E4 #xE584B004) ; STR R11, [R4, #0x04] (HW_AES_SRC=10050100h)
(starlet-sram-write32 #x02E8 #xE59F31D8) ; LDR R3, =0x10050000 (PT_DST)
(starlet-sram-write32 #x02EC #xE5843008) ; STR R3, [R4, #0x08] (HW_AES_DST=10050000h)
(starlet-sram-write32 #x02F0 #xE59F21D4) ; LDR R2, =0x98000000 (AES_DEC_CTL)
(starlet-sram-write32 #x02F4 #xE5842000) ; STR R2, [R4, #0x00] (HW_AES_CTRL)
(starlet-sram-write32 #x02F8 #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x02FC #xE5832014) ; STR R2, [R3, #0x14] (pad 0)
(starlet-sram-write32 #x0300 #xE5832018) ; STR R2, [R3, #0x18] (pad 0)
(starlet-sram-write32 #x0304 #xE583201C) ; STR R2, [R3, #0x1C] (pad 0)
(starlet-sram-write32 #x0308 #xE5832020) ; STR R2, [R3, #0x20] (pad 0)
(starlet-sram-write32 #x030C #xE5832024) ; STR R2, [R3, #0x24] (pad 0)
(starlet-sram-write32 #x0310 #xE5832028) ; STR R2, [R3, #0x28] (pad 0)
(starlet-sram-write32 #x0314 #xE583202C) ; STR R2, [R3, #0x2C] (pad 0)
(starlet-sram-write32 #x0318 #xE5832030) ; STR R2, [R3, #0x30] (pad 0)
(starlet-sram-write32 #x031C #xE5832034) ; STR R2, [R3, #0x34] (pad 0)
(starlet-sram-write32 #x0320 #xE5832038) ; STR R2, [R3, #0x38] (pad 0)
(starlet-sram-write32 #x0324 #xE3A02080) ; MOV R2, #0x80
(starlet-sram-write32 #x0328 #xE5832010) ; STR R2, [R3, #0x10] (SHA pad 0x80)
(starlet-sram-write32 #x032C #xE59F219C) ; LDR R2, =0x80000000 (SHA_LEN_LE)
(starlet-sram-write32 #x0330 #xE583203C) ; STR R2, [R3, #0x3C] (128 bits BE)
(starlet-sram-write32 #x0334 #xE59F4198) ; LDR R4, =0x0D030000 (HW_SHA_BASE)
(starlet-sram-write32 #x0338 #xE59F2198) ; LDR R2, =0x67452301 (SHA_H0)
(starlet-sram-write32 #x033C #xE5842008) ; STR R2, [R4, #0x8]
(starlet-sram-write32 #x0340 #xE59F2194) ; LDR R2, =0xEFCDAB89 (SHA_H1)
(starlet-sram-write32 #x0344 #xE584200C) ; STR R2, [R4, #0xC]
(starlet-sram-write32 #x0348 #xE59F2190) ; LDR R2, =0x98BADCFE (SHA_H2)
(starlet-sram-write32 #x034C #xE5842010) ; STR R2, [R4, #0x10]
(starlet-sram-write32 #x0350 #xE59F218C) ; LDR R2, =0x10325476 (SHA_H3)
(starlet-sram-write32 #x0354 #xE5842014) ; STR R2, [R4, #0x14]
(starlet-sram-write32 #x0358 #xE59F2188) ; LDR R2, =0xC3D2E1F0 (SHA_H4)
(starlet-sram-write32 #x035C #xE5842018) ; STR R2, [R4, #0x18]
(starlet-sram-write32 #x0360 #xE5843004) ; STR R3, [R4, #0x04] (HW_SHA_SRC=10050000h)
(starlet-sram-write32 #x0364 #xE59F2164) ; LDR R2, =0x80000000 (SHA_CTRL)
(starlet-sram-write32 #x0368 #xE5842000) ; STR R2, [R4, #0x00] (HW_SHA_CTRL)
(starlet-sram-write32 #x036C #xE59F6178) ; LDR R6, =0x10050080 (DIGEST_DST)
(starlet-sram-write32 #x0370 #xE5942008) ; LDR R2, [R4, #0x8] (H0)
(starlet-sram-write32 #x0374 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0378 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x037C #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0380 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0384 #xE5862000) ; STR R2, [R6, #0x0] (H0 BE)
(starlet-sram-write32 #x0388 #xE594200C) ; LDR R2, [R4, #0xC] (H1)
(starlet-sram-write32 #x038C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0390 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0394 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0398 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x039C #xE5862004) ; STR R2, [R6, #0x4] (H1 BE)
(starlet-sram-write32 #x03A0 #xE5942010) ; LDR R2, [R4, #0x10] (H2)
(starlet-sram-write32 #x03A4 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x03A8 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x03AC #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x03B0 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x03B4 #xE5862008) ; STR R2, [R6, #0x8] (H2 BE)
(starlet-sram-write32 #x03B8 #xE5942014) ; LDR R2, [R4, #0x14] (H3)
(starlet-sram-write32 #x03BC #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x03C0 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x03C4 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x03C8 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x03CC #xE586200C) ; STR R2, [R6, #0xC] (H3 BE)
(starlet-sram-write32 #x03D0 #xE5942018) ; LDR R2, [R4, #0x18] (H4)
(starlet-sram-write32 #x03D4 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x03D8 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x03DC #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x03E0 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x03E4 #xE5862010) ; STR R2, [R6, #0x10] (H4 BE)
(starlet-sram-write32 #x03E8 #xE5803008) ; STR R3, [R0, #0x08] (HW_IPC_ARMMSG=10050000h)
(starlet-sram-write32 #x03EC #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x03F0 #xE580200C) ; STR R2, [R0, #0x0C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x03F4 #xE590100C) ; LDR R1, [R0, #0x0C]
(starlet-sram-write32 #x03F8 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x03FC #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x0400 #xE5903000) ; LDR R3, [R0, #0x00] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0404 #xE5883028) ; STR R3, [R8, #0x28] (arm_ack_ppcmsg)
(starlet-sram-write32 #x0408 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x040C #xE580100C) ; STR R1, [R0, #0x0C]
(starlet-sram-write32 #x0410 #xE59F20D8) ; LDR R2, =0xCAFEBABE (ARM_DONE)
(starlet-sram-write32 #x0414 #xE588202C) ; STR R2, [R8, #0x2C] (arm_done)
(starlet-sram-write32 #x0418 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x041C #xE2555001) ; SUBS R5, R5, #1
(starlet-sram-write32 #x0420 #xE3A03001) ; MOV R3, #1
(starlet-sram-write32 #x0424 #xE1A03513) ; LSL R3, R3, R5
(starlet-sram-write32 #x0428 #xE1A0100A) ; MOV R1, R10 (CS)
(starlet-sram-write32 #x042C #xE1140003) ; TST R4, R3
(starlet-sram-write32 #x0430 #x1181100C) ; ORRNE R1, R1, R12 (| MOSI)
(starlet-sram-write32 #x0434 #xE58010E0) ; STR R1, [R0, #0x0E0] (CLK=0)
(starlet-sram-write32 #x0438 #xE181200B) ; ORR R2, R1, R11 (| CLK)
(starlet-sram-write32 #x043C #xE58020E0) ; STR R2, [R0, #0x0E0] (CLK=1)
(starlet-sram-write32 #x0440 #xE3550000) ; CMP R5, #0
(starlet-sram-write32 #x0444 #x1AFFFFF4) ; BNE send_bits
(starlet-sram-write32 #x0448 #xE12FFF1E) ; BX LR
(starlet-sram-write32 #x044C #xE5905038) ; LDR R5, [R0, #0x038] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x0450 #xE3150002) ; TST R5, #2 (NAND)
(starlet-sram-write32 #x0454 #x128CC001) ; ADDNE R12, R12, #1
(starlet-sram-write32 #x0458 #xE3A05002) ; MOV R5, #2
(starlet-sram-write32 #x045C #xE5805038) ; STR R5, [R0, #0x038] (W1C NAND)
(starlet-sram-write32 #x0460 #xE12FFF1E) ; BX LR
;; Literal pool
(starlet-sram-write32 #x0464 #x0D800000) ; .word HW_BASE
(starlet-sram-write32 #x0468 #x10004100) ; .word ARM_STATS
(starlet-sram-write32 #x046C #x00001000) ; .word BOOT0_LOCK
(starlet-sram-write32 #x0470 #x10008000) ; .word L1_TABLE
(starlet-sram-write32 #x0474 #x0D000C12) ; .word SEC_0D0
(starlet-sram-write32 #x0478 #x0D400C12) ; .word SEC_0D4
(starlet-sram-write32 #x047C #x0D800C12) ; .word SEC_0D8
(starlet-sram-write32 #x0480 #x10000C12) ; .word SEC_100
(starlet-sram-write32 #x0484 #xFFF00C12) ; .word SEC_FFF
(starlet-sram-write32 #x0488 #x00002079) ; .word SCTLR_VAL
(starlet-sram-write32 #x048C #x10050400) ; .word SHARED_RESULTS
(starlet-sram-write32 #x0490 #x80000005) ; .word OTP_SLOT5
(starlet-sram-write32 #x0494 #x00000260) ; .word EWEN
(starlet-sram-write32 #x0498 #x00000289) ; .word WRITE slot 9
(starlet-sram-write32 #x049C #x0000B150) ; .word SEEPROM_VAL
(starlet-sram-write32 #x04A0 #x00000309) ; .word READ slot 9
(starlet-sram-write32 #x04A4 #x00000200) ; .word EWDS
(starlet-sram-write32 #x04A8 #x0D010000) ; .word HW_NAND_BASE
(starlet-sram-write32 #x04AC #x10050200) ; .word NAND_SRC_CT
(starlet-sram-write32 #x04B0 #x10050100) ; .word NAND_RD_CT
(starlet-sram-write32 #x04B4 #xC8800010) ; .word NAND_PROG_80
(starlet-sram-write32 #x04B8 #xC8100010) ; .word NAND_PROG_10
(starlet-sram-write32 #x04BC #xD0300010) ; .word NAND_READ_30
(starlet-sram-write32 #x04C0 #x0D020000) ; .word HW_AES_BASE
(starlet-sram-write32 #x04C4 #x10005100) ; .word KEY_IV_BASE
(starlet-sram-write32 #x04C8 #x10050000) ; .word PT_DST
(starlet-sram-write32 #x04CC #x98000000) ; .word AES_DEC_CTL
(starlet-sram-write32 #x04D0 #x80000000) ; .word SHA_LEN_LE
(starlet-sram-write32 #x04D4 #x0D030000) ; .word HW_SHA_BASE
(starlet-sram-write32 #x04D8 #x67452301) ; .word SHA_H0
(starlet-sram-write32 #x04DC #xEFCDAB89) ; .word SHA_H1
(starlet-sram-write32 #x04E0 #x98BADCFE) ; .word SHA_H2
(starlet-sram-write32 #x04E4 #x10325476) ; .word SHA_H3
(starlet-sram-write32 #x04E8 #xC3D2E1F0) ; .word SHA_H4
(starlet-sram-write32 #x04EC #x10050080) ; .word DIGEST_DST
(starlet-sram-write32 #x04F0 #xCAFEBABE) ; .word ARM_DONE

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 12000)
                   (or (/= (sys.gc::gc-read32 #x10004054) #xB150D00E)
                       (/= (mem-read 32 #x1000412C :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "arm-boot: sctlr=~8,'0X ttbr=~8,'0X start=~8,'0X ack=~8,'0X arm-done=~8,'0X~%"
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004128 :le)
          (mem-read 32 #x1000412C :le))
  (format t "arm-io: otp=~8,'0X see-wr=~4,'0X see-rd=~4,'0X see-ok=~D nand-irq=~D nand-ok=~D nand-rd0=~8,'0X~%"
          (mem-read 32 #x1000410C :le)
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004114 :le)
          (mem-read 32 #x10004118 :le)
          (mem-read 32 #x1000411C :le)
          (mem-read 32 #x10004120 :le)
          (mem-read 32 #x10004124 :le))
  (format t "ppc-mmu-irq: isi=~D srr0=~8,'0X stub=~8,'0X dec=~D tb-adv=~D vi=~D tok-cnt=~D tok=~4,'0X fin=~D ipc=~D~%"
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004038)
          (sys.gc::gc-read32 #x10004008)
          (if (> (sys.gc::gc-read32 #x10004034) (sys.gc::gc-read32 #x10004030)) 1 0)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004000))
  (format t "ppc-compute: fp=~D ps=~8,'0X ~8,'0X cas-val=~8,'0X cas-ok=~D cas-fail=~D verify=~D ppc-done=~8,'0X~%"
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x1000403C)
          (sys.gc::gc-read32 #x10004040)
          (sys.gc::gc-read32 #x10004044)
          (sys.gc::gc-read32 #x10004048)
          (sys.gc::gc-read32 #x1000404C)
          (sys.gc::gc-read32 #x10004050)
          (sys.gc::gc-read32 #x10004054))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch150: done~%"))
