;;;; wii_hle_batch115.lisp - Wii HLE/MLE/LLE Batch 115: Live Broadway PPC32
;;;; Hollywood IPC (0D000000h + 0x500 PI IRQ) /dev/fs full NAND file lifecycle.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 (00004000h..000043FFh) and MEM2 (10004000h..100041FFh) mailboxes & buffers.
(dotimes (i 64)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x00004100 (ash i 2)) 0)
  (gc-write32 (+ #x00004200 (ash i 2)) 0)
  (gc-write32 (+ #x00004300 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0)
  (gc-write32 (+ #x10004100 (ash i 2)) 0))

;; Write NUL-terminated IOS device and NAND paths in MEM1:
;; "/dev/fs" (0x4200), "/tmp/b115/dat.bin" (0x4220).
(gc-write32 #x00004200 #x2F646576) ; "/dev"
(gc-write32 #x00004204 #x2F667300) ; "/fs\0"
(gc-write32 #x00004220 #x2F746D70) ; "/tmp"
(gc-write32 #x00004224 #x2F623131) ; "/b11"
(gc-write32 #x00004228 #x352F6461) ; "5/da"
(gc-write32 #x0000422C #x742E6269) ; "t.bi"
(gc-write32 #x00004230 #x6E000000) ; "n\0\0\0"

;; 76-byte FSAttr struct at 0x4300 for ISFS_CreateDir("/tmp/b115").
(gc-write32 #x00004304 #x00002F74) ; gid=0, path[0..1]="/t"
(gc-write32 #x00004308 #x6D702F62) ; "mp/b"
(gc-write32 #x0000430C #x31313500) ; "115\0"
(gc-write32 #x00004344 #x00000303) ; owner_perm=3, group_perm=3
(gc-write32 #x00004348 #x03000000) ; other_perm=3, attr=0

;; 76-byte FSAttr struct at 0x4380 for ISFS_CreateFile("/tmp/b115/dat.bin").
(gc-write32 #x00004384 #x00002F74) ; gid=0, path[0..1]="/t"
(gc-write32 #x00004388 #x6D702F62) ; "mp/b"
(gc-write32 #x0000438C #x3131352F) ; "115/"
(gc-write32 #x00004390 #x6461742E) ; "dat."
(gc-write32 #x00004394 #x62696E00) ; "bin\0"
(gc-write32 #x000043C4 #x00000303) ; owner_perm=3, group_perm=3
(gc-write32 #x000043C8 #x03000000) ; other_perm=3, attr=0

;; Seed 16-byte write pattern at MEM2 0x10004100 and sentinels in read/stats buffers.
(gc-write32 #x10004100 #xCAFEBABE)
(gc-write32 #x10004104 #x11223344)
(gc-write32 #x10004108 #x55667788)
(gc-write32 #x1000410C #x99AABBCC)
(gc-write32 #x10004120 #xDEADBEEF)
(gc-write32 #x10004124 #xDEADBEEF)
(gc-write32 #x10004128 #xDEADBEEF)
(gc-write32 #x1000412C #xDEADBEEF)
(gc-write32 #x10004140 #xDEADBEEF) ; ISFS_GetFileStats size
(gc-write32 #x10004144 #xDEADBEEF) ; ISFS_GetFileStats pos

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
;; 1. IOS_Open("/dev/fs", 0) -> fs_fd (r20)
(gc-write32 #x00003140 #x39200001) ; li r9, 1 (IOS_Open /dev/fs)
(gc-write32 #x00003144 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003148 #x39204200) ; li r9, 0x4200 (PA /dev/fs)
(gc-write32 #x0000314C #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x00003150 #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x00003154 #x91320010) ; stw r9, 0x10(r18)
(gc-write32 #x00003158 #x480003A9) ; bl ipc_call (Open /dev/fs)
(gc-write32 #x0000315C #x7D344B78) ; mr r20, r9 (fs_fd)
(gc-write32 #x00003160 #x928E000C) ; stw r20, 0x0C(r14)
;; 2. ISFS_CreateDir("/tmp/b115") (ioctl 0x03)
(gc-write32 #x00003164 #x39200006) ; li r9, 6 (IOS_Ioctl ISFS_CreateDir)
(gc-write32 #x00003168 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x0000316C #x92920008) ; stw r20, 0x08(r18) (fs_fd)
(gc-write32 #x00003170 #x39200003) ; li r9, 0x03 (ISFS_CreateDir)
(gc-write32 #x00003174 #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x00003178 #x39204300) ; li r9, 0x4300 (FSAttr PA)
(gc-write32 #x0000317C #x91320010) ; stw r9, 0x10(r18)
(gc-write32 #x00003180 #x3920004C) ; li r9, 76 (in_len)
(gc-write32 #x00003184 #x91320014) ; stw r9, 0x14(r18)
(gc-write32 #x00003188 #x39200000) ; li r9, 0 (out_pa=0)
(gc-write32 #x0000318C #x91320018) ; stw r9, 0x18(r18)
(gc-write32 #x00003190 #x9132001C) ; stw r9, 0x1C(r18)
(gc-write32 #x00003194 #x4800036D) ; bl ipc_call (ISFS_CreateDir)
(gc-write32 #x00003198 #x912E0010) ; stw r9, 0x10(r14)
;; 3. ISFS_CreateFile("/tmp/b115/dat.bin") (ioctl 0x09)
(gc-write32 #x0000319C #x39200006) ; li r9, 6 (IOS_Ioctl ISFS_CreateFile)
(gc-write32 #x000031A0 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031A4 #x92920008) ; stw r20, 0x08(r18) (fs_fd)
(gc-write32 #x000031A8 #x39200009) ; li r9, 0x09 (ISFS_CreateFile)
(gc-write32 #x000031AC #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x000031B0 #x39204380) ; li r9, 0x4380 (FSAttr PA)
(gc-write32 #x000031B4 #x91320010) ; stw r9, 0x10(r18)
(gc-write32 #x000031B8 #x3920004C) ; li r9, 76 (in_len)
(gc-write32 #x000031BC #x91320014) ; stw r9, 0x14(r18)
(gc-write32 #x000031C0 #x39200000) ; li r9, 0 (out_pa=0)
(gc-write32 #x000031C4 #x91320018) ; stw r9, 0x18(r18)
(gc-write32 #x000031C8 #x9132001C) ; stw r9, 0x1C(r18)
(gc-write32 #x000031CC #x48000335) ; bl ipc_call (ISFS_CreateFile)
(gc-write32 #x000031D0 #x912E0014) ; stw r9, 0x14(r14)
;; 4. IOS_Open("/tmp/b115/dat.bin", mode=3 RW) -> file_fd (r21)
(gc-write32 #x000031D4 #x39200001) ; li r9, 1 (IOS_Open /tmp/b115/dat.bin)
(gc-write32 #x000031D8 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031DC #x39204220) ; li r9, 0x4220 (PA /tmp/b115/dat.bin)
(gc-write32 #x000031E0 #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x000031E4 #x39200003) ; li r9, 3 (mode=RW)
(gc-write32 #x000031E8 #x91320010) ; stw r9, 0x10(r18)
(gc-write32 #x000031EC #x48000315) ; bl ipc_call (Open file RW)
(gc-write32 #x000031F0 #x7D354B78) ; mr r21, r9 (file_fd)
(gc-write32 #x000031F4 #x92AE0018) ; stw r21, 0x18(r14)
;; 5. IOS_Write(file_fd, 0x10004100, 16)
(gc-write32 #x000031F8 #x39200004) ; li r9, 4 (IOS_Write)
(gc-write32 #x000031FC #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003200 #x92B20008) ; stw r21, 0x08(r18) (file_fd)
(gc-write32 #x00003204 #x3D201000) ; lis r9, 0x1000
(gc-write32 #x00003208 #x61294100) ; ori r9, r9, 0x4100 (MEM2 write buf PA)
(gc-write32 #x0000320C #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x00003210 #x39200010) ; li r9, 16 (len)
(gc-write32 #x00003214 #x91320010) ; stw r9, 0x10(r18)
(gc-write32 #x00003218 #x480002E9) ; bl ipc_call (IOS_Write)
(gc-write32 #x0000321C #x912E001C) ; stw r9, 0x1C(r14)
;; 6. IOS_Seek(file_fd, 0, SEEK_SET=0)
(gc-write32 #x00003220 #x39200005) ; li r9, 5 (IOS_Seek)
(gc-write32 #x00003224 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003228 #x92B20008) ; stw r21, 0x08(r18) (file_fd)
(gc-write32 #x0000322C #x39200000) ; li r9, 0 (where=0)
(gc-write32 #x00003230 #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x00003234 #x91320010) ; stw r9, 0x10(r18) (whence=SEEK_SET)
(gc-write32 #x00003238 #x480002C9) ; bl ipc_call (IOS_Seek)
(gc-write32 #x0000323C #x912E0020) ; stw r9, 0x20(r14)
;; 7. IOS_Read(file_fd, 0x10004120, 16)
(gc-write32 #x00003240 #x39200003) ; li r9, 3 (IOS_Read)
(gc-write32 #x00003244 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003248 #x92B20008) ; stw r21, 0x08(r18) (file_fd)
(gc-write32 #x0000324C #x3D201000) ; lis r9, 0x1000
(gc-write32 #x00003250 #x61294120) ; ori r9, r9, 0x4120 (MEM2 read buf PA)
(gc-write32 #x00003254 #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x00003258 #x39200010) ; li r9, 16 (len)
(gc-write32 #x0000325C #x91320010) ; stw r9, 0x10(r18)
(gc-write32 #x00003260 #x480002A1) ; bl ipc_call (IOS_Read)
(gc-write32 #x00003264 #x912E0024) ; stw r9, 0x24(r14)
;; 8. ISFS_GetFileStats(file_fd) (ioctl 0x0B)
(gc-write32 #x00003268 #x39200006) ; li r9, 6 (IOS_Ioctl ISFS_GetFileStats)
(gc-write32 #x0000326C #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003270 #x92B20008) ; stw r21, 0x08(r18) (file_fd)
(gc-write32 #x00003274 #x3920000B) ; li r9, 0x0B (ISFS_GetFileStats)
(gc-write32 #x00003278 #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x0000327C #x39200000) ; li r9, 0 (in_pa=0)
(gc-write32 #x00003280 #x91320010) ; stw r9, 0x10(r18)
(gc-write32 #x00003284 #x91320014) ; stw r9, 0x14(r18)
(gc-write32 #x00003288 #x3D201000) ; lis r9, 0x1000
(gc-write32 #x0000328C #x61294140) ; ori r9, r9, 0x4140 (MEM2 stats PA)
(gc-write32 #x00003290 #x91320018) ; stw r9, 0x18(r18)
(gc-write32 #x00003294 #x39200008) ; li r9, 8 (out_len)
(gc-write32 #x00003298 #x9132001C) ; stw r9, 0x1C(r18)
(gc-write32 #x0000329C #x48000265) ; bl ipc_call (ISFS_GetFileStats)
(gc-write32 #x000032A0 #x912E0028) ; stw r9, 0x28(r14)
;; 9. IOS_Close(file_fd)
(gc-write32 #x000032A4 #x39200002) ; li r9, 2 (IOS_Close file_fd)
(gc-write32 #x000032A8 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000032AC #x92B20008) ; stw r21, 0x08(r18)
(gc-write32 #x000032B0 #x48000251) ; bl ipc_call (Close file_fd)
(gc-write32 #x000032B4 #x912E002C) ; stw r9, 0x2C(r14)
;; 10. ISFS_Delete("/tmp/b115/dat.bin") (ioctl 0x07)
(gc-write32 #x000032B8 #x39200006) ; li r9, 6 (IOS_Ioctl ISFS_Delete)
(gc-write32 #x000032BC #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000032C0 #x92920008) ; stw r20, 0x08(r18) (fs_fd)
(gc-write32 #x000032C4 #x39200007) ; li r9, 0x07 (ISFS_Delete)
(gc-write32 #x000032C8 #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x000032CC #x39204220) ; li r9, 0x4220 (PA /tmp/b115/dat.bin)
(gc-write32 #x000032D0 #x91320010) ; stw r9, 0x10(r18)
(gc-write32 #x000032D4 #x39200040) ; li r9, 64 (in_len)
(gc-write32 #x000032D8 #x91320014) ; stw r9, 0x14(r18)
(gc-write32 #x000032DC #x39200000) ; li r9, 0 (out_pa=0)
(gc-write32 #x000032E0 #x91320018) ; stw r9, 0x18(r18)
(gc-write32 #x000032E4 #x9132001C) ; stw r9, 0x1C(r18)
(gc-write32 #x000032E8 #x48000219) ; bl ipc_call (ISFS_Delete)
(gc-write32 #x000032EC #x912E0030) ; stw r9, 0x30(r14)
;; 11. IOS_Open("/tmp/b115/dat.bin", mode=1 R) -> expect ENOENT (-106 / FFFFFF96)
(gc-write32 #x000032F0 #x39200001) ; li r9, 1 (IOS_Open deleted file)
(gc-write32 #x000032F4 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000032F8 #x39204220) ; li r9, 0x4220 (PA /tmp/b115/dat.bin)
(gc-write32 #x000032FC #x9132000C) ; stw r9, 0x0C(r18)
(gc-write32 #x00003300 #x39200001) ; li r9, 1 (mode=R)
(gc-write32 #x00003304 #x91320010) ; stw r9, 0x10(r18)
(gc-write32 #x00003308 #x480001F9) ; bl ipc_call (Reopen expect ENOENT)
(gc-write32 #x0000330C #x912E0034) ; stw r9, 0x34(r14)
;; 12. IOS_Close(fs_fd)
(gc-write32 #x00003310 #x39200002) ; li r9, 2 (IOS_Close fs_fd)
(gc-write32 #x00003314 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003318 #x92920008) ; stw r20, 0x08(r18)
(gc-write32 #x0000331C #x480001E5) ; bl ipc_call (Close fs_fd)
(gc-write32 #x00003320 #x912E0038) ; stw r9, 0x38(r14)
;; Mirror results to MEM2 and write done marker LAST.
(gc-write32 #x00003324 #x812E0000) ; lwz r9, 0x00(r14) (ipc_irq_cnt)
(gc-write32 #x00003328 #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x0000332C #x812E000C) ; lwz r9, 0x0C(r14) (fs_fd)
(gc-write32 #x00003330 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x00003334 #x812E0010) ; lwz r9, 0x10(r14) (mkdir_res)
(gc-write32 #x00003338 #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x0000333C #x812E0014) ; lwz r9, 0x14(r14) (mkfile_res)
(gc-write32 #x00003340 #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x00003344 #x812E0018) ; lwz r9, 0x18(r14) (file_fd)
(gc-write32 #x00003348 #x912F0010) ; stw r9, 0x10(r15)
(gc-write32 #x0000334C #x812E001C) ; lwz r9, 0x1C(r14) (wr_res)
(gc-write32 #x00003350 #x912F0014) ; stw r9, 0x14(r15)
(gc-write32 #x00003354 #x812E0020) ; lwz r9, 0x20(r14) (seek_res)
(gc-write32 #x00003358 #x912F0018) ; stw r9, 0x18(r15)
(gc-write32 #x0000335C #x812E0024) ; lwz r9, 0x24(r14) (rd_res)
(gc-write32 #x00003360 #x912F001C) ; stw r9, 0x1C(r15)
(gc-write32 #x00003364 #x812E0028) ; lwz r9, 0x28(r14) (stats_res)
(gc-write32 #x00003368 #x912F0020) ; stw r9, 0x20(r15)
(gc-write32 #x0000336C #x812E002C) ; lwz r9, 0x2C(r14) (fcls_res)
(gc-write32 #x00003370 #x912F0024) ; stw r9, 0x24(r15)
(gc-write32 #x00003374 #x812E0030) ; lwz r9, 0x30(r14) (del_res)
(gc-write32 #x00003378 #x912F0028) ; stw r9, 0x28(r15)
(gc-write32 #x0000337C #x812E0034) ; lwz r9, 0x34(r14) (reopen_res)
(gc-write32 #x00003380 #x912F002C) ; stw r9, 0x2C(r15)
(gc-write32 #x00003384 #x812E0038) ; lwz r9, 0x38(r14) (fscls_res)
(gc-write32 #x00003388 #x912F0030) ; stw r9, 0x30(r15)
(gc-write32 #x0000338C #x3D20B115) ; lis r9, 0xB115
(gc-write32 #x00003390 #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x00003394 #x912E003C) ; stw r9, 0x3C(r14) (MEM1 done)
(gc-write32 #x00003398 #x912F0034) ; stw r9, 0x34(r15) (MEM2 done - LAST)
(gc-write32 #x0000339C #x48000000) ; b .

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
  (dotimes (i 4000)
    (when (/= (gc-read32 #x10004034) #xB115D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((irq-cnt (gc-read32 #x00004000))
        (arm-msg (gc-read32 #x00004004))
        (pi-last (gc-read32 #x00004008))
        (fs-fd   (gc-read32 #x0000400C))
        (mkd-res (gc-read32 #x00004010))
        (mkf-res (gc-read32 #x00004014))
        (file-fd (gc-read32 #x00004018))
        (wr-res  (gc-read32 #x0000401C))
        (sk-res  (gc-read32 #x00004020))
        (rd-res  (gc-read32 #x00004024))
        (st-res  (gc-read32 #x00004028))
        (fcl-res (gc-read32 #x0000402C))
        (del-res (gc-read32 #x00004030))
        (reo-res (gc-read32 #x00004034))
        (sck-res (gc-read32 #x00004038))
        (m1-done (gc-read32 #x0000403C))
        (m2-irq  (gc-read32 #x10004000))
        (m2-fsfd (gc-read32 #x10004004))
        (m2-mkd  (gc-read32 #x10004008))
        (m2-mkf  (gc-read32 #x1000400C))
        (m2-ffd  (gc-read32 #x10004010))
        (m2-wr   (gc-read32 #x10004014))
        (m2-sk   (gc-read32 #x10004018))
        (m2-rd   (gc-read32 #x1000401C))
        (m2-st   (gc-read32 #x10004020))
        (m2-fcl  (gc-read32 #x10004024))
        (m2-del  (gc-read32 #x10004028))
        (m2-reo  (gc-read32 #x1000402C))
        (m2-sck  (gc-read32 #x10004030))
        (m2-done (gc-read32 #x10004034))
        (rd0     (gc-read32 #x10004120))
        (rd1     (gc-read32 #x10004124))
        (rd2     (gc-read32 #x10004128))
        (rd3     (gc-read32 #x1000412C))
        (st-sz   (gc-read32 #x10004140))
        (st-pos  (gc-read32 #x10004144))
        (pi-end  (gc-read32 #x0C003000))
        (pend    (if (pi-pending-p) 1 0)))
    (declare (type u32 irq-cnt arm-msg pi-last
                   fs-fd mkd-res mkf-res file-fd
                   wr-res sk-res rd-res st-res fcl-res
                   del-res reo-res sck-res m1-done
                   m2-irq m2-fsfd m2-mkd m2-mkf m2-ffd
                   m2-wr m2-sk m2-rd m2-st m2-fcl
                   m2-del m2-reo m2-sck m2-done
                   rd0 rd1 rd2 rd3 st-sz st-pos
                   pi-end pend))
    (format t "ipc-irq: cnt ~D last-msg ~8,'0X last-pi ~8,'0X end-pi ~8,'0X pend ~D~%"
            irq-cnt arm-msg pi-last pi-end pend)
    (format t "fs-setup: fd ~D mkdir ~D mkfile ~D file-fd ~D~%"
            fs-fd mkd-res mkf-res file-fd)
    (format t "fs-rw: wr ~D seek ~D rd ~D data ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
            wr-res sk-res rd-res rd0 rd1 rd2 rd3)
    (format t "fs-stats: res ~D size ~D pos ~D fclose ~D~%"
            st-res st-sz st-pos fcl-res)
    (format t "fs-del: res ~D reopen ~8,'0X fsclose ~D~%"
            del-res reo-res sck-res)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~D/~D/~D/~D/~D/~D/~D/~D/~D/~D/~8,'0X/~D/~8,'0X~%"
            m1-done m2-irq m2-fsfd m2-mkd m2-mkf m2-ffd
            m2-wr m2-sk m2-rd m2-st m2-fcl
            m2-del m2-reo m2-sck m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch115: done~%")
