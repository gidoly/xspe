;;;; wii_hle_batch113.lisp - Wii HLE/MLE/LLE Batch 113: Live Broadway PPC32
;;;; Hollywood IPC (0D000000h + 0x500 PI IRQ) /dev/di, /dev/sdio/slot0 & /dev/net/ip/top.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 (00004000h..0000427Fh) and MEM2 (10004000h..1000417Fh) mailboxes & buffers.
(dotimes (i 32)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x00004100 (ash i 2)) 0)
  (gc-write32 (+ #x00004200 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0)
  (gc-write32 (+ #x10004100 (ash i 2)) 0))

;; Write NUL-terminated IOS device paths in MEM1:
;; "/dev/di" (0x4200), "/dev/sdio/slot0" (0x4210), "/dev/net/ip/top" (0x4220).
(gc-write32 #x00004200 #x2F646576) ; "/dev"
(gc-write32 #x00004204 #x2F646900) ; "/di\0"
(gc-write32 #x00004210 #x2F646576) ; "/dev"
(gc-write32 #x00004214 #x2F736469) ; "/sdi"
(gc-write32 #x00004218 #x6F2F736C) ; "o/sl"
(gc-write32 #x0000421C #x6F743000) ; "ot0\0"
(gc-write32 #x00004220 #x2F646576) ; "/dev"
(gc-write32 #x00004224 #x2F6E6574) ; "/net"
(gc-write32 #x00004228 #x2F69702F) ; "/ip/"
(gc-write32 #x0000422C #x746F7000) ; "top\0"

;; Pre-seed sentinels in MEM2 output buffers so IOS writes are proven.
(gc-write32 #x10004100 #xDEADBEEF) ; DI Inquiry word 0
(gc-write32 #x10004104 #xDEADBEEF) ; DI Inquiry word 1
(gc-write32 #x10004120 #xDEADBEEF) ; DI CoverRegister
(gc-write32 #x10004130 #xDEADBEEF) ; SDIO GETSTATUS
(gc-write32 #x10004140 #xDEADBEEF) ; SO_GETHOSTID

;; Clear initial PI_INTSR causes (keep +rsw-up+ = 00010000h) and mask all IRQs.
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write32 #x0C003004 0)

;; === Exception vector 0x500: External Interrupt (real mode, MSR.IR=0 DR=0 EE=0) ===
(gc-write32 #x00000500 #x7D000026) ; mfcr r8
(gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (PI MMIO PA)
(gc-write32 #x00000508 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000050C #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(gc-write32 #x00000510 #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(gc-write32 #x00000514 #x41820030) ; beq done_irq (#x544)
(gc-write32 #x00000518 #x916C0008) ; stw r11, 0x08(r12) (save last_pi_intsr)
(gc-write32 #x0000051C #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(gc-write32 #x00000520 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(gc-write32 #x00000524 #x912C0004) ; stw r9, 0x04(r12) (save last_armmsg)
(gc-write32 #x00000528 #x39200016) ; li r9, 0x0016 (IY1 | Y1_W1C | Y2_W1C)
(gc-write32 #x0000052C #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(gc-write32 #x00000530 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(gc-write32 #x00000534 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(gc-write32 #x00000538 #x812C0000) ; lwz r9, 0x00(r12) (ipc_irq_cnt)
(gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000540 #x912C0000) ; stw r9, 0x00(r12)
(gc-write32 #x00000544 #x7D0FF120) ; mtcrf 0xFF, r8
(gc-write32 #x00000548 #x4C000064) ; rfi

;; === Main Broadway PPC32 routine at VA 0x80003100 (PA 0x00003100, MSR.EE|IR|DR) ===
(gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000
(gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MEM1 mailbox VA)
(gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(gc-write32 #x0000310C #x61EF4000) ; ori r15, r15, 0x4000 (MEM2 mailbox VA)
(gc-write32 #x00003110 #x3E00CC00) ; lis r16, 0xCC00
(gc-write32 #x00003114 #x62103000) ; ori r16, r16, 0x3000 (PI MMIO VA)
(gc-write32 #x00003118 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(gc-write32 #x0000311C #x3E408000) ; lis r18, 0x8000
(gc-write32 #x00003120 #x62524100) ; ori r18, r18, 0x4100 (IPC cmd block VA)
(gc-write32 #x00003124 #x3A600000) ; li r19, 0 (expected ipc_irq_cnt)
(gc-write32 #x00003128 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(gc-write32 #x0000312C #x91310034) ; stw r9, 0x0034(r17) (HW_PPCIRQMASK)
(gc-write32 #x00003130 #x39204000) ; li r9, 0x4000 (+int-acr+)
(gc-write32 #x00003134 #x91300004) ; stw r9, 0x0004(r16) (PI_INTMR)
(gc-write32 #x00003138 #x39200010) ; li r9, 0x0010 (IY1)
(gc-write32 #x0000313C #x91310004) ; stw r9, 0x0004(r17) (HW_IPC_PPCCTRL)
(gc-write32 #x00003140 #x39200001) ; li r9, 1 (IOS_Open /dev/di)
(gc-write32 #x00003144 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003148 #x39204200) ; li r9, 0x4200 (PA /dev/di)
(gc-write32 #x0000314C #x9132000C) ; stw r9, 0x0C(r18) (arg0=path_pa)
(gc-write32 #x00003150 #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x00003154 #x91320010) ; stw r9, 0x10(r18) (arg1=mode)
(gc-write32 #x00003158 #x480003A9) ; bl ipc_call (Open /dev/di)
(gc-write32 #x0000315C #x7D344B78) ; mr r20, r9 (fd)
(gc-write32 #x00003160 #x928E000C) ; stw r20, 0x0C(r14)
(gc-write32 #x00003164 #x39200006) ; li r9, 6 (IOS_Ioctl DVDLowInquiry)
(gc-write32 #x00003168 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x0000316C #x92920008) ; stw r20, 0x08(r18) (fd)
(gc-write32 #x00003170 #x39200012) ; li r9, 0x12 (DVDLowInquiry)
(gc-write32 #x00003174 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x00003178 #x39200000) ; li r9, 0 (in_pa=0)
(gc-write32 #x0000317C #x91320010) ; stw r9, 0x10(r18) (arg1=in_pa)
(gc-write32 #x00003180 #x91320014) ; stw r9, 0x14(r18) (arg2=in_len)
(gc-write32 #x00003184 #x3D201000) ; lis r9, 0x1000
(gc-write32 #x00003188 #x61294100) ; ori r9, r9, 0x4100 (MEM2 out PA)
(gc-write32 #x0000318C #x91320018) ; stw r9, 0x18(r18) (arg3=out_pa)
(gc-write32 #x00003190 #x39200020) ; li r9, 32 (out_len)
(gc-write32 #x00003194 #x9132001C) ; stw r9, 0x1C(r18) (arg4=out_len)
(gc-write32 #x00003198 #x48000369) ; bl ipc_call (DVDLowInquiry)
(gc-write32 #x0000319C #x912E0010) ; stw r9, 0x10(r14)
(gc-write32 #x000031A0 #x39200006) ; li r9, 6 (IOS_Ioctl DVDLowGetCoverRegister)
(gc-write32 #x000031A4 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031A8 #x92920008) ; stw r20, 0x08(r18) (fd)
(gc-write32 #x000031AC #x3920007A) ; li r9, 0x7A (DVDLowGetCoverRegister)
(gc-write32 #x000031B0 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x000031B4 #x39200000) ; li r9, 0 (in_pa=0)
(gc-write32 #x000031B8 #x91320010) ; stw r9, 0x10(r18) (arg1=in_pa)
(gc-write32 #x000031BC #x91320014) ; stw r9, 0x14(r18) (arg2=in_len)
(gc-write32 #x000031C0 #x3D201000) ; lis r9, 0x1000
(gc-write32 #x000031C4 #x61294120) ; ori r9, r9, 0x4120 (MEM2 out PA)
(gc-write32 #x000031C8 #x91320018) ; stw r9, 0x18(r18) (arg3=out_pa)
(gc-write32 #x000031CC #x39200004) ; li r9, 4 (out_len)
(gc-write32 #x000031D0 #x9132001C) ; stw r9, 0x1C(r18) (arg4=out_len)
(gc-write32 #x000031D4 #x4800032D) ; bl ipc_call (DVDLowGetCoverRegister)
(gc-write32 #x000031D8 #x912E0014) ; stw r9, 0x14(r14)
(gc-write32 #x000031DC #x39200002) ; li r9, 2 (IOS_Close /dev/di)
(gc-write32 #x000031E0 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031E4 #x92920008) ; stw r20, 0x08(r18) (fd)
(gc-write32 #x000031E8 #x48000319) ; bl ipc_call (Close /dev/di)
(gc-write32 #x000031EC #x912E0018) ; stw r9, 0x18(r14)
(gc-write32 #x000031F0 #x39200001) ; li r9, 1 (IOS_Open /dev/sdio/slot0)
(gc-write32 #x000031F4 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031F8 #x39204210) ; li r9, 0x4210 (PA /dev/sdio/slot0)
(gc-write32 #x000031FC #x9132000C) ; stw r9, 0x0C(r18) (arg0=path_pa)
(gc-write32 #x00003200 #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x00003204 #x91320010) ; stw r9, 0x10(r18) (arg1=mode)
(gc-write32 #x00003208 #x480002F9) ; bl ipc_call (Open /dev/sdio/slot0)
(gc-write32 #x0000320C #x7D354B78) ; mr r21, r9 (fd)
(gc-write32 #x00003210 #x92AE001C) ; stw r21, 0x1C(r14)
(gc-write32 #x00003214 #x39200006) ; li r9, 6 (IOS_Ioctl IOCTL_SDIO_GETSTATUS)
(gc-write32 #x00003218 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x0000321C #x92B20008) ; stw r21, 0x08(r18) (fd)
(gc-write32 #x00003220 #x3920000B) ; li r9, 0x0B (IOCTL_SDIO_GETSTATUS)
(gc-write32 #x00003224 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x00003228 #x39200000) ; li r9, 0 (in_pa=0)
(gc-write32 #x0000322C #x91320010) ; stw r9, 0x10(r18) (arg1=in_pa)
(gc-write32 #x00003230 #x91320014) ; stw r9, 0x14(r18) (arg2=in_len)
(gc-write32 #x00003234 #x3D201000) ; lis r9, 0x1000
(gc-write32 #x00003238 #x61294130) ; ori r9, r9, 0x4130 (MEM2 out PA)
(gc-write32 #x0000323C #x91320018) ; stw r9, 0x18(r18) (arg3=out_pa)
(gc-write32 #x00003240 #x39200004) ; li r9, 4 (out_len)
(gc-write32 #x00003244 #x9132001C) ; stw r9, 0x1C(r18) (arg4=out_len)
(gc-write32 #x00003248 #x480002B9) ; bl ipc_call (IOCTL_SDIO_GETSTATUS)
(gc-write32 #x0000324C #x912E0020) ; stw r9, 0x20(r14)
(gc-write32 #x00003250 #x39200002) ; li r9, 2 (IOS_Close /dev/sdio/slot0)
(gc-write32 #x00003254 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003258 #x92B20008) ; stw r21, 0x08(r18) (fd)
(gc-write32 #x0000325C #x480002A5) ; bl ipc_call (Close /dev/sdio/slot0)
(gc-write32 #x00003260 #x912E0024) ; stw r9, 0x24(r14)
(gc-write32 #x00003264 #x39200001) ; li r9, 1 (IOS_Open /dev/net/ip/top)
(gc-write32 #x00003268 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x0000326C #x39204220) ; li r9, 0x4220 (PA /dev/net/ip/top)
(gc-write32 #x00003270 #x9132000C) ; stw r9, 0x0C(r18) (arg0=path_pa)
(gc-write32 #x00003274 #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x00003278 #x91320010) ; stw r9, 0x10(r18) (arg1=mode)
(gc-write32 #x0000327C #x48000285) ; bl ipc_call (Open /dev/net/ip/top)
(gc-write32 #x00003280 #x7D364B78) ; mr r22, r9 (fd)
(gc-write32 #x00003284 #x92CE0028) ; stw r22, 0x28(r14)
(gc-write32 #x00003288 #x39200006) ; li r9, 6 (IOS_Ioctl SO_GETHOSTID)
(gc-write32 #x0000328C #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003290 #x92D20008) ; stw r22, 0x08(r18) (fd)
(gc-write32 #x00003294 #x39200014) ; li r9, 0x14 (SO_GETHOSTID)
(gc-write32 #x00003298 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x0000329C #x39200000) ; li r9, 0 (in_pa=0)
(gc-write32 #x000032A0 #x91320010) ; stw r9, 0x10(r18) (arg1=in_pa)
(gc-write32 #x000032A4 #x91320014) ; stw r9, 0x14(r18) (arg2=in_len)
(gc-write32 #x000032A8 #x3D201000) ; lis r9, 0x1000
(gc-write32 #x000032AC #x61294140) ; ori r9, r9, 0x4140 (MEM2 out PA)
(gc-write32 #x000032B0 #x91320018) ; stw r9, 0x18(r18) (arg3=out_pa)
(gc-write32 #x000032B4 #x39200004) ; li r9, 4 (out_len)
(gc-write32 #x000032B8 #x9132001C) ; stw r9, 0x1C(r18) (arg4=out_len)
(gc-write32 #x000032BC #x48000245) ; bl ipc_call (SO_GETHOSTID)
(gc-write32 #x000032C0 #x912E002C) ; stw r9, 0x2C(r14)
(gc-write32 #x000032C4 #x39200002) ; li r9, 2 (IOS_Close /dev/net/ip/top)
(gc-write32 #x000032C8 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000032CC #x92D20008) ; stw r22, 0x08(r18) (fd)
(gc-write32 #x000032D0 #x48000231) ; bl ipc_call (Close /dev/net/ip/top)
(gc-write32 #x000032D4 #x912E0030) ; stw r9, 0x30(r14)
(gc-write32 #x000032D8 #x812E0000) ; lwz r9, 0x00(r14) (ipc_irq_cnt)
(gc-write32 #x000032DC #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x000032E0 #x812E000C) ; lwz r9, 0x0C(r14) (di_fd)
(gc-write32 #x000032E4 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x000032E8 #x812E0010) ; lwz r9, 0x10(r14) (di_inq)
(gc-write32 #x000032EC #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x000032F0 #x812E0014) ; lwz r9, 0x14(r14) (di_cvr)
(gc-write32 #x000032F4 #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x000032F8 #x812E0018) ; lwz r9, 0x18(r14) (di_cls)
(gc-write32 #x000032FC #x912F0010) ; stw r9, 0x10(r15)
(gc-write32 #x00003300 #x812E001C) ; lwz r9, 0x1C(r14) (sd_fd)
(gc-write32 #x00003304 #x912F0014) ; stw r9, 0x14(r15)
(gc-write32 #x00003308 #x812E0020) ; lwz r9, 0x20(r14) (sd_res)
(gc-write32 #x0000330C #x912F0018) ; stw r9, 0x18(r15)
(gc-write32 #x00003310 #x812E0024) ; lwz r9, 0x24(r14) (sd_cls)
(gc-write32 #x00003314 #x912F001C) ; stw r9, 0x1C(r15)
(gc-write32 #x00003318 #x812E0028) ; lwz r9, 0x28(r14) (net_fd)
(gc-write32 #x0000331C #x912F0020) ; stw r9, 0x20(r15)
(gc-write32 #x00003320 #x812E002C) ; lwz r9, 0x2C(r14) (net_res)
(gc-write32 #x00003324 #x912F0024) ; stw r9, 0x24(r15)
(gc-write32 #x00003328 #x812E0030) ; lwz r9, 0x30(r14) (net_cls)
(gc-write32 #x0000332C #x912F0028) ; stw r9, 0x28(r15)
(gc-write32 #x00003330 #x3D20B113) ; lis r9, 0xB113
(gc-write32 #x00003334 #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x00003338 #x912E0034) ; stw r9, 0x34(r14) (MEM1 done)
(gc-write32 #x0000333C #x912F002C) ; stw r9, 0x2C(r15) (MEM2 done - LAST)
(gc-write32 #x00003340 #x48000000) ; b .

;; === ipc_call helper at VA 0x80003500 (PA 0x00003500) ===
(gc-write32 #x00003500 #x3A730001) ; addi r19, r19, 1 (expected irq cnt)
(gc-write32 #x00003504 #x39204100) ; li r9, 0x4100 (IPC cmd block PA)
(gc-write32 #x00003508 #x91310000) ; stw r9, 0x0000(r17) (HW_IPC_PPCMSG)
(gc-write32 #x0000350C #x39200011) ; li r9, 0x0011 (IY1 | X1)
(gc-write32 #x00003510 #x91310004) ; stw r9, 0x0004(r17) (HW_IPC_PPCCTRL)
(gc-write32 #x00003514 #x812E0000) ; poll_ipc: lwz r9, 0x00(r14) (ipc_irq_cnt)
(gc-write32 #x00003518 #x7C099800) ; cmpw r9, r19
(gc-write32 #x0000351C #x4180FFF8) ; blt poll_ipc
(gc-write32 #x00003520 #x81320004) ; lwz r9, 0x04(r18) (reply result)
(gc-write32 #x00003524 #x4E800020) ; blr

;; Execute Broadway PPC32 with MSR.EE|IR|DR until MEM2 done marker appears.
(let ((cpu *cpu*))
  (setf (ppu-pc cpu) #x80003100
        (ppu-npc cpu) #x80003100
        (ppu-msr cpu) #x00008030
        (aref (ppu-gpr cpu) 0) 0)
  (dotimes (i 2500)
    (when (/= (gc-read32 #x1000402C) #xB113D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((irq-cnt (gc-read32 #x00004000))
        (arm-msg (gc-read32 #x00004004))
        (pi-last (gc-read32 #x00004008))
        (di-fd   (gc-read32 #x0000400C))
        (di-inq  (gc-read32 #x00004010))
        (di-cvr  (gc-read32 #x00004014))
        (di-cls  (gc-read32 #x00004018))
        (sd-fd   (gc-read32 #x0000401C))
        (sd-res  (gc-read32 #x00004020))
        (sd-cls  (gc-read32 #x00004024))
        (net-fd  (gc-read32 #x00004028))
        (net-res (gc-read32 #x0000402C))
        (net-cls (gc-read32 #x00004030))
        (m1-done (gc-read32 #x00004034))
        (m2-irq  (gc-read32 #x10004000))
        (m2-difd (gc-read32 #x10004004))
        (m2-diin (gc-read32 #x10004008))
        (m2-dicv (gc-read32 #x1000400C))
        (m2-dicl (gc-read32 #x10004010))
        (m2-sdfd (gc-read32 #x10004014))
        (m2-sdre (gc-read32 #x10004018))
        (m2-sdcl (gc-read32 #x1000401C))
        (m2-ntfd (gc-read32 #x10004020))
        (m2-ntre (gc-read32 #x10004024))
        (m2-ntcl (gc-read32 #x10004028))
        (m2-done (gc-read32 #x1000402C))
        (di-w0   (gc-read32 #x10004100))
        (di-w1   (gc-read32 #x10004104))
        (di-cvrw (gc-read32 #x10004120))
        (sd-stat (gc-read32 #x10004130))
        (net-hid (gc-read32 #x10004140))
        (pi-end  (gc-read32 #x0C003000))
        (pend    (if (pi-pending-p) 1 0)))
    (declare (type u32 irq-cnt arm-msg pi-last
                   di-fd di-inq di-cvr di-cls
                   sd-fd sd-res sd-cls
                   net-fd net-res net-cls m1-done
                   m2-irq m2-difd m2-diin m2-dicv m2-dicl
                   m2-sdfd m2-sdre m2-sdcl
                   m2-ntfd m2-ntre m2-ntcl m2-done
                   di-w0 di-w1 di-cvrw sd-stat net-hid
                   pi-end pend))
    (format t "ipc-irq: cnt ~D last-msg ~8,'0X last-pi ~8,'0X end-pi ~8,'0X pend ~D~%"
            irq-cnt arm-msg pi-last pi-end pend)
    (format t "dev-di: fd ~D inq ~D cvr ~D close ~D w0 ~8,'0X w1 ~8,'0X cvr-reg ~8,'0X~%"
            di-fd di-inq di-cvr di-cls di-w0 di-w1 di-cvrw)
    (format t "dev-sdio: fd ~D res ~D close ~D status ~8,'0X~%"
            sd-fd sd-res sd-cls sd-stat)
    (format t "dev-net: fd ~D res ~D close ~D hostid ~8,'0X~%"
            net-fd net-res net-cls net-hid)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~D/~D/~D/~D/~D/~D/~D/~D/~D/~D/~8,'0X~%"
            m1-done m2-irq m2-difd m2-diin m2-dicv m2-dicl
            m2-sdfd m2-sdre m2-sdcl m2-ntfd m2-ntre m2-ntcl m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch113: done~%")
