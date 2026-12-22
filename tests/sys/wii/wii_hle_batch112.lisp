;;;; wii_hle_batch112.lisp - Wii HLE/MLE/LLE Batch 112: Live Broadway PPC32
;;;; Hollywood IPC (0D000000h + 0x500 PI IRQ) /dev/aes, /dev/sha & /dev/stm/immediate.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 (00004000h..000043BFh) and MEM2 (10004000h..100041FFh) mailboxes & buffers.
(dotimes (i 32)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x00004100 (ash i 2)) 0)
  (gc-write32 (+ #x00004200 (ash i 2)) 0)
  (gc-write32 (+ #x00004300 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0)
  (gc-write32 (+ #x10004100 (ash i 2)) 0)
  (gc-write32 (+ #x10004180 (ash i 2)) 0))

;; Write NUL-terminated IOS device paths in MEM1:
;; "/dev/aes" (0x4200), "/dev/sha" (0x4210), "/dev/stm/immediate" (0x4220).
(gc-write32 #x00004200 #x2F646576) ; "/dev"
(gc-write32 #x00004204 #x2F616573) ; "/aes"
(gc-write32 #x00004208 #x00000000) ; "\0"
(gc-write32 #x00004210 #x2F646576) ; "/dev"
(gc-write32 #x00004214 #x2F736861) ; "/sha"
(gc-write32 #x00004218 #x00000000) ; "\0"
(gc-write32 #x00004220 #x2F646576) ; "/dev"
(gc-write32 #x00004224 #x2F73746D) ; "/stm"
(gc-write32 #x00004228 #x2F696D6D) ; "/imm"
(gc-write32 #x0000422C #x65646961) ; "edia"
(gc-write32 #x00004230 #x74650000) ; "te\0"

;; Seed NIST SP 800-38A F.2.1 AES-128-CBC 16-byte plaintext, key, and IV in MEM2.
;; PT  @ 0x10004100: 6BC1BEE2 2E409F96 E93D7E11 7393172A
(gc-write32 #x10004100 #x6BC1BEE2)
(gc-write32 #x10004104 #x2E409F96)
(gc-write32 #x10004108 #xE93D7E11)
(gc-write32 #x1000410C #x7393172A)
;; KEY @ 0x10004110: 2B7E1516 28AED2A6 ABF71588 09CF4F3C
(gc-write32 #x10004110 #x2B7E1516)
(gc-write32 #x10004114 #x28AED2A6)
(gc-write32 #x10004118 #xABF71588)
(gc-write32 #x1000411C #x09CF4F3C)
;; IV  @ 0x10004120: 00010203 04050607 08090A0B 0C0D0E0F
(gc-write32 #x10004120 #x00010203)
(gc-write32 #x10004124 #x04050607)
(gc-write32 #x10004128 #x08090A0B)
(gc-write32 #x1000412C #x0C0D0E0F)
;; CT  @ 0x10004130 (16B out), DEC @ 0x10004140 (16B out)

;; Seed SHA-1 input "abc" (3 bytes) @ 0x10004150, CTX @ 0x10004160 (28B), DIG @ 0x10004180 (20B).
(gc-write32 #x10004150 #x61626300)

;; Sentinel in STM GET_IDLEMODE output buffer @ 0x100041A0.
(gc-write32 #x100041A0 #xDEADBEEF)

;; IOS_Ioctlv vector for AES_ENCRYPT (0x4300): 2 in (PT, KEY), 2 out (CT, IV).
(gc-write32 #x00004300 #x10004100) (gc-write32 #x00004304 #x00000010)
(gc-write32 #x00004308 #x10004110) (gc-write32 #x0000430C #x00000010)
(gc-write32 #x00004310 #x10004130) (gc-write32 #x00004314 #x00000010)
(gc-write32 #x00004318 #x10004120) (gc-write32 #x0000431C #x00000010)

;; IOS_Ioctlv vector for AES_DECRYPT (0x4320): 2 in (CT, KEY), 2 out (DEC, IV).
(gc-write32 #x00004320 #x10004130) (gc-write32 #x00004324 #x00000010)
(gc-write32 #x00004328 #x10004110) (gc-write32 #x0000432C #x00000010)
(gc-write32 #x00004330 #x10004140) (gc-write32 #x00004334 #x00000010)
(gc-write32 #x00004338 #x10004120) (gc-write32 #x0000433C #x00000010)

;; IOS_Ioctlv vector for SHA_INIT (0x4340): 0 in, 1 out (CTX, 28B).
(gc-write32 #x00004340 #x10004160) (gc-write32 #x00004344 #x0000001C)

;; IOS_Ioctlv vector for SHA_FINAL (0x4350): 1 in (MSG, 3B), 2 out (CTX 28B, DIG 20B).
(gc-write32 #x00004350 #x10004150) (gc-write32 #x00004354 #x00000003)
(gc-write32 #x00004358 #x10004160) (gc-write32 #x0000435C #x0000001C)
(gc-write32 #x00004360 #x10004180) (gc-write32 #x00004364 #x00000014)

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
;; Enable HW_PPCIRQMASK.IPC, PI_INTMR.+int-acr+, and HW_IPC_PPCCTRL.IY1
(gc-write32 #x00003128 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(gc-write32 #x0000312C #x91310034) ; stw r9, 0x0034(r17) (HW_PPCIRQMASK)
(gc-write32 #x00003130 #x39204000) ; li r9, 0x4000 (+int-acr+)
(gc-write32 #x00003134 #x91300004) ; stw r9, 0x0004(r16) (PI_INTMR)
(gc-write32 #x00003138 #x39200010) ; li r9, 0x0010 (IY1)
(gc-write32 #x0000313C #x91310004) ; stw r9, 0x0004(r17) (HW_IPC_PPCCTRL)
;; (a1) IOS_Open("/dev/aes", 0)
(gc-write32 #x00003140 #x39200001) ; li r9, 1 (IOS_Open)
(gc-write32 #x00003144 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003148 #x39204200) ; li r9, 0x4200 (PA /dev/aes)
(gc-write32 #x0000314C #x9132000C) ; stw r9, 0x0C(r18) (arg0=path_pa)
(gc-write32 #x00003150 #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x00003154 #x91320010) ; stw r9, 0x10(r18) (arg1=mode)
(gc-write32 #x00003158 #x480003A9) ; bl ipc_call (Open /dev/aes)
(gc-write32 #x0000315C #x3A890000) ; mr r20, r9 (aes_fd)
(gc-write32 #x00003160 #x928E000C) ; stw r20, 0x0C(r14) (MEM1 aes_fd)
;; (a2) IOS_Ioctlv(aes_fd, AES_ENCRYPT=2, in_cnt=2, out_cnt=2, vec_pa=0x4300)
(gc-write32 #x00003164 #x39200007) ; li r9, 7 (IOS_Ioctlv)
(gc-write32 #x00003168 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x0000316C #x92920008) ; stw r20, 0x08(r18) (fd=aes_fd)
(gc-write32 #x00003170 #x39200002) ; li r9, 2 (AES_ENCRYPT)
(gc-write32 #x00003174 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x00003178 #x39200002) ; li r9, 2 (in_cnt=2)
(gc-write32 #x0000317C #x91320010) ; stw r9, 0x10(r18) (arg1=in_cnt)
(gc-write32 #x00003180 #x39200002) ; li r9, 2 (out_cnt=2)
(gc-write32 #x00003184 #x91320014) ; stw r9, 0x14(r18) (arg2=out_cnt)
(gc-write32 #x00003188 #x39204300) ; li r9, 0x4300 (vec_pa)
(gc-write32 #x0000318C #x91320018) ; stw r9, 0x18(r18) (arg3=vec_pa)
(gc-write32 #x00003190 #x48000371) ; bl ipc_call (AES_ENCRYPT)
(gc-write32 #x00003194 #x912E0010) ; stw r9, 0x10(r14) (MEM1 aes_enc_res)
;; (a3) Restore initial AES IV in MEM2 (00010203 04050607 08090A0B 0C0D0E0F)
(gc-write32 #x00003198 #x3D200001) ; lis r9, 0x0001
(gc-write32 #x0000319C #x61290203) ; ori r9, r9, 0x0203
(gc-write32 #x000031A0 #x912F0120) ; stw r9, 0x120(r15)
(gc-write32 #x000031A4 #x3D200405) ; lis r9, 0x0405
(gc-write32 #x000031A8 #x61290607) ; ori r9, r9, 0x0607
(gc-write32 #x000031AC #x912F0124) ; stw r9, 0x124(r15)
(gc-write32 #x000031B0 #x3D200809) ; lis r9, 0x0809
(gc-write32 #x000031B4 #x61290A0B) ; ori r9, r9, 0x0A0B
(gc-write32 #x000031B8 #x912F0128) ; stw r9, 0x128(r15)
(gc-write32 #x000031BC #x3D200C0D) ; lis r9, 0x0C0D
(gc-write32 #x000031C0 #x61290E0F) ; ori r9, r9, 0x0E0F
(gc-write32 #x000031C4 #x912F012C) ; stw r9, 0x12C(r15)
;; (a4) IOS_Ioctlv(aes_fd, AES_DECRYPT=3, in_cnt=2, out_cnt=2, vec_pa=0x4320)
(gc-write32 #x000031C8 #x39200007) ; li r9, 7 (IOS_Ioctlv)
(gc-write32 #x000031CC #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031D0 #x92920008) ; stw r20, 0x08(r18) (fd=aes_fd)
(gc-write32 #x000031D4 #x39200003) ; li r9, 3 (AES_DECRYPT)
(gc-write32 #x000031D8 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x000031DC #x39200002) ; li r9, 2 (in_cnt=2)
(gc-write32 #x000031E0 #x91320010) ; stw r9, 0x10(r18) (arg1=in_cnt)
(gc-write32 #x000031E4 #x39200002) ; li r9, 2 (out_cnt=2)
(gc-write32 #x000031E8 #x91320014) ; stw r9, 0x14(r18) (arg2=out_cnt)
(gc-write32 #x000031EC #x39204320) ; li r9, 0x4320 (vec_pa)
(gc-write32 #x000031F0 #x91320018) ; stw r9, 0x18(r18) (arg3=vec_pa)
(gc-write32 #x000031F4 #x4800030D) ; bl ipc_call (AES_DECRYPT)
(gc-write32 #x000031F8 #x912E0014) ; stw r9, 0x14(r14) (MEM1 aes_dec_res)
;; (a5) IOS_Close(aes_fd)
(gc-write32 #x000031FC #x39200002) ; li r9, 2 (IOS_Close)
(gc-write32 #x00003200 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003204 #x92920008) ; stw r20, 0x08(r18) (fd=aes_fd)
(gc-write32 #x00003208 #x480002F9) ; bl ipc_call (Close aes_fd)
(gc-write32 #x0000320C #x912E0018) ; stw r9, 0x18(r14) (MEM1 aes_close_res)
;; (b1) IOS_Open("/dev/sha", 0)
(gc-write32 #x00003210 #x39200001) ; li r9, 1 (IOS_Open)
(gc-write32 #x00003214 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003218 #x39204210) ; li r9, 0x4210 (PA /dev/sha)
(gc-write32 #x0000321C #x9132000C) ; stw r9, 0x0C(r18) (arg0=path_pa)
(gc-write32 #x00003220 #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x00003224 #x91320010) ; stw r9, 0x10(r18) (arg1=mode)
(gc-write32 #x00003228 #x480002D9) ; bl ipc_call (Open /dev/sha)
(gc-write32 #x0000322C #x3AA90000) ; mr r21, r9 (sha_fd)
(gc-write32 #x00003230 #x92AE001C) ; stw r21, 0x1C(r14) (MEM1 sha_fd)
;; (b2) IOS_Ioctlv(sha_fd, SHA_INIT=0, in_cnt=0, out_cnt=1, vec_pa=0x4340)
(gc-write32 #x00003234 #x39200007) ; li r9, 7 (IOS_Ioctlv)
(gc-write32 #x00003238 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x0000323C #x92B20008) ; stw r21, 0x08(r18) (fd=sha_fd)
(gc-write32 #x00003240 #x39200000) ; li r9, 0 (SHA_INIT)
(gc-write32 #x00003244 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x00003248 #x39200000) ; li r9, 0 (in_cnt=0)
(gc-write32 #x0000324C #x91320010) ; stw r9, 0x10(r18) (arg1=in_cnt)
(gc-write32 #x00003250 #x39200001) ; li r9, 1 (out_cnt=1)
(gc-write32 #x00003254 #x91320014) ; stw r9, 0x14(r18) (arg2=out_cnt)
(gc-write32 #x00003258 #x39204340) ; li r9, 0x4340 (vec_pa)
(gc-write32 #x0000325C #x91320018) ; stw r9, 0x18(r18) (arg3=vec_pa)
(gc-write32 #x00003260 #x480002A1) ; bl ipc_call (SHA_INIT)
(gc-write32 #x00003264 #x912E0020) ; stw r9, 0x20(r14) (MEM1 sha_init_res)
;; (b3) IOS_Ioctlv(sha_fd, SHA_FINAL=2, in_cnt=1, out_cnt=2, vec_pa=0x4350)
(gc-write32 #x00003268 #x39200007) ; li r9, 7 (IOS_Ioctlv)
(gc-write32 #x0000326C #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003270 #x92B20008) ; stw r21, 0x08(r18) (fd=sha_fd)
(gc-write32 #x00003274 #x39200002) ; li r9, 2 (SHA_FINAL)
(gc-write32 #x00003278 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x0000327C #x39200001) ; li r9, 1 (in_cnt=1)
(gc-write32 #x00003280 #x91320010) ; stw r9, 0x10(r18) (arg1=in_cnt)
(gc-write32 #x00003284 #x39200002) ; li r9, 2 (out_cnt=2)
(gc-write32 #x00003288 #x91320014) ; stw r9, 0x14(r18) (arg2=out_cnt)
(gc-write32 #x0000328C #x39204350) ; li r9, 0x4350 (vec_pa)
(gc-write32 #x00003290 #x91320018) ; stw r9, 0x18(r18) (arg3=vec_pa)
(gc-write32 #x00003294 #x4800026D) ; bl ipc_call (SHA_FINAL)
(gc-write32 #x00003298 #x912E0024) ; stw r9, 0x24(r14) (MEM1 sha_fin_res)
;; (b4) IOS_Close(sha_fd)
(gc-write32 #x0000329C #x39200002) ; li r9, 2 (IOS_Close)
(gc-write32 #x000032A0 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000032A4 #x92B20008) ; stw r21, 0x08(r18) (fd=sha_fd)
(gc-write32 #x000032A8 #x48000259) ; bl ipc_call (Close sha_fd)
(gc-write32 #x000032AC #x912E0028) ; stw r9, 0x28(r14) (MEM1 sha_close_res)
;; (c1) IOS_Open("/dev/stm/immediate", 0)
(gc-write32 #x000032B0 #x39200001) ; li r9, 1 (IOS_Open)
(gc-write32 #x000032B4 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000032B8 #x39204220) ; li r9, 0x4220 (PA /dev/stm/immediate)
(gc-write32 #x000032BC #x9132000C) ; stw r9, 0x0C(r18) (arg0=path_pa)
(gc-write32 #x000032C0 #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x000032C4 #x91320010) ; stw r9, 0x10(r18) (arg1=mode)
(gc-write32 #x000032C8 #x48000239) ; bl ipc_call (Open /dev/stm/immediate)
(gc-write32 #x000032CC #x3AC90000) ; mr r22, r9 (stm_fd)
(gc-write32 #x000032D0 #x92CE002C) ; stw r22, 0x2C(r14) (MEM1 stm_fd)
;; (c2) IOS_Ioctl(stm_fd, IOCTL_STM_GET_IDLEMODE=0x3001, in=0, in_len=0, out=0x100041A0, out_len=4)
(gc-write32 #x000032D4 #x39200006) ; li r9, 6 (IOS_Ioctl)
(gc-write32 #x000032D8 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000032DC #x92D20008) ; stw r22, 0x08(r18) (fd=stm_fd)
(gc-write32 #x000032E0 #x39203001) ; li r9, 0x3001 (IOCTL_STM_GET_IDLEMODE)
(gc-write32 #x000032E4 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x000032E8 #x39200000) ; li r9, 0
(gc-write32 #x000032EC #x91320010) ; stw r9, 0x10(r18) (arg1=in_pa)
(gc-write32 #x000032F0 #x91320014) ; stw r9, 0x14(r18) (arg2=in_len)
(gc-write32 #x000032F4 #x3D201000) ; lis r9, 0x1000
(gc-write32 #x000032F8 #x612941A0) ; ori r9, r9, 0x41A0 (MEM2 stm out PA)
(gc-write32 #x000032FC #x91320018) ; stw r9, 0x18(r18) (arg3=out_pa)
(gc-write32 #x00003300 #x39200004) ; li r9, 4
(gc-write32 #x00003304 #x9132001C) ; stw r9, 0x1C(r18) (arg4=out_len)
(gc-write32 #x00003308 #x480001F9) ; bl ipc_call (IOCTL_STM_GET_IDLEMODE)
(gc-write32 #x0000330C #x912E0030) ; stw r9, 0x30(r14) (MEM1 stm_ioctl_res)
;; (c3) IOS_Close(stm_fd)
(gc-write32 #x00003310 #x39200002) ; li r9, 2 (IOS_Close)
(gc-write32 #x00003314 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003318 #x92D20008) ; stw r22, 0x08(r18) (fd=stm_fd)
(gc-write32 #x0000331C #x480001E5) ; bl ipc_call (Close stm_fd)
(gc-write32 #x00003320 #x912E0034) ; stw r9, 0x34(r14) (MEM1 stm_close_res)
;; (d) Mirror results to MEM2 and write done marker LAST
(gc-write32 #x00003324 #x812E0000) ; lwz r9, 0x00(r14) (ipc_irq_cnt)
(gc-write32 #x00003328 #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x0000332C #x812E000C) ; lwz r9, 0x0C(r14) (aes_fd)
(gc-write32 #x00003330 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x00003334 #x812E0010) ; lwz r9, 0x10(r14) (aes_enc_res)
(gc-write32 #x00003338 #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x0000333C #x812E0014) ; lwz r9, 0x14(r14) (aes_dec_res)
(gc-write32 #x00003340 #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x00003344 #x812E0018) ; lwz r9, 0x18(r14) (aes_close_res)
(gc-write32 #x00003348 #x912F0010) ; stw r9, 0x10(r15)
(gc-write32 #x0000334C #x812E001C) ; lwz r9, 0x1C(r14) (sha_fd)
(gc-write32 #x00003350 #x912F0014) ; stw r9, 0x14(r15)
(gc-write32 #x00003354 #x812E0020) ; lwz r9, 0x20(r14) (sha_init_res)
(gc-write32 #x00003358 #x912F0018) ; stw r9, 0x18(r15)
(gc-write32 #x0000335C #x812E0024) ; lwz r9, 0x24(r14) (sha_fin_res)
(gc-write32 #x00003360 #x912F001C) ; stw r9, 0x1C(r15)
(gc-write32 #x00003364 #x812E0028) ; lwz r9, 0x28(r14) (sha_close_res)
(gc-write32 #x00003368 #x912F0020) ; stw r9, 0x20(r15)
(gc-write32 #x0000336C #x812E002C) ; lwz r9, 0x2C(r14) (stm_fd)
(gc-write32 #x00003370 #x912F0024) ; stw r9, 0x24(r15)
(gc-write32 #x00003374 #x812E0030) ; lwz r9, 0x30(r14) (stm_ioctl_res)
(gc-write32 #x00003378 #x912F0028) ; stw r9, 0x28(r15)
(gc-write32 #x0000337C #x812E0034) ; lwz r9, 0x34(r14) (stm_close_res)
(gc-write32 #x00003380 #x912F002C) ; stw r9, 0x2C(r15)
(gc-write32 #x00003384 #x3D20B112) ; lis r9, 0xB112
(gc-write32 #x00003388 #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x0000338C #x912E0038) ; stw r9, 0x38(r14) (MEM1 done)
(gc-write32 #x00003390 #x912F0030) ; stw r9, 0x30(r15) (MEM2 done - LAST)
(gc-write32 #x00003394 #x48000000) ; b .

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
    (when (/= (gc-read32 #x10004030) #xB112D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((irq-cnt   (gc-read32 #x00004000))
        (arm-msg   (gc-read32 #x00004004))
        (pi-last   (gc-read32 #x00004008))
        (aes-fd    (gc-read32 #x0000400C))
        (aes-enc   (gc-read32 #x00004010))
        (aes-dec   (gc-read32 #x00004014))
        (aes-cls   (gc-read32 #x00004018))
        (sha-fd    (gc-read32 #x0000401C))
        (sha-init  (gc-read32 #x00004020))
        (sha-fin   (gc-read32 #x00004024))
        (sha-cls   (gc-read32 #x00004028))
        (stm-fd    (gc-read32 #x0000402C))
        (stm-res   (gc-read32 #x00004030))
        (stm-cls   (gc-read32 #x00004034))
        (m1-done   (gc-read32 #x00004038))
        (m2-irq    (gc-read32 #x10004000))
        (m2-aesfd  (gc-read32 #x10004004))
        (m2-aesenc (gc-read32 #x10004008))
        (m2-aesdec (gc-read32 #x1000400C))
        (m2-aescls (gc-read32 #x10004010))
        (m2-shafd  (gc-read32 #x10004014))
        (m2-shaini (gc-read32 #x10004018))
        (m2-shafin (gc-read32 #x1000401C))
        (m2-shacls (gc-read32 #x10004020))
        (m2-stmfd  (gc-read32 #x10004024))
        (m2-stmres (gc-read32 #x10004028))
        (m2-stmcls (gc-read32 #x1000402C))
        (m2-done   (gc-read32 #x10004030))
        (ct0       (gc-read32 #x10004130))
        (ct1       (gc-read32 #x10004134))
        (ct2       (gc-read32 #x10004138))
        (ct3       (gc-read32 #x1000413C))
        (aes-rt    (if (and (= (gc-read32 #x10004140) #x6BC1BEE2)
                            (= (gc-read32 #x10004144) #x2E409F96)
                            (= (gc-read32 #x10004148) #xE93D7E11)
                            (= (gc-read32 #x1000414C) #x7393172A))
                       1 0))
        (dig0      (gc-read32 #x10004180))
        (dig1      (gc-read32 #x10004184))
        (dig2      (gc-read32 #x10004188))
        (dig3      (gc-read32 #x1000418C))
        (dig4      (gc-read32 #x10004190))
        (sha-match (if (and (= (gc-read32 #x10004180) #xA9993E36)
                            (= (gc-read32 #x10004184) #x4706816A)
                            (= (gc-read32 #x10004188) #xBA3E2571)
                            (= (gc-read32 #x1000418C) #x7850C26C)
                            (= (gc-read32 #x10004190) #x9CD0D89D))
                       1 0))
        (stm-idle  (gc-read32 #x100041A0))
        (pi-end    (gc-read32 #x0C003000))
        (pend      (if (pi-pending-p) 1 0)))
    (declare (type u32 irq-cnt arm-msg pi-last
                   aes-fd aes-enc aes-dec aes-cls
                   sha-fd sha-init sha-fin sha-cls
                   stm-fd stm-res stm-cls m1-done
                   m2-irq m2-aesfd m2-aesenc m2-aesdec m2-aescls
                   m2-shafd m2-shaini m2-shafin m2-shacls
                   m2-stmfd m2-stmres m2-stmcls m2-done
                   ct0 ct1 ct2 ct3 aes-rt
                   dig0 dig1 dig2 dig3 dig4 sha-match
                   stm-idle pi-end pend))
    (format t "ipc-irq: cnt ~D last-msg ~8,'0X last-pi ~8,'0X end-pi ~8,'0X pend ~D~%"
            irq-cnt arm-msg pi-last pi-end pend)
    (format t "dev-aes: fd ~D enc ~D dec ~D close ~D ct ~8,'0X~8,'0X~8,'0X~8,'0X rt ~D~%"
            aes-fd aes-enc aes-dec aes-cls ct0 ct1 ct2 ct3 aes-rt)
    (format t "dev-sha: fd ~D init ~D fin ~D close ~D dig ~8,'0X~8,'0X~8,'0X~8,'0X~8,'0X match ~D~%"
            sha-fd sha-init sha-fin sha-cls dig0 dig1 dig2 dig3 dig4 sha-match)
    (format t "dev-stm: fd ~D res ~D close ~D idle ~8,'0X~%"
            stm-fd stm-res stm-cls stm-idle)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~D/~D/~D/~D/~D/~D/~D/~D/~D/~D/~D/~8,'0X~%"
            m1-done m2-irq m2-aesfd m2-aesenc m2-aesdec m2-aescls
            m2-shafd m2-shaini m2-shafin m2-shacls
            m2-stmfd m2-stmres m2-stmcls m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch112: done~%")
