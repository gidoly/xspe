;;;; wii_hle_batch111.lisp - Wii HLE/MLE/LLE Batch 111: Live Broadway PPC32
;;;; Hollywood IPC (0D000000h + 0x500 PI IRQ) /dev/es & /dev/fs integration.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 (00004000h..0000433Fh) and MEM2 (10004000h..1000413Fh) mailboxes & buffers.
(dotimes (i 16)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x00004100 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0)
  (gc-write32 (+ #x10004100 (ash i 2)) 0))

;; Write NUL-terminated IOS device paths in MEM1: "/dev/es" (0x4200), "/dev/fs" (0x4210).
(gc-write32 #x00004200 #x2F646576) ; "/dev"
(gc-write32 #x00004204 #x2F657300) ; "/es\0"
(gc-write32 #x00004210 #x2F646576) ; "/dev"
(gc-write32 #x00004214 #x2F667300) ; "/fs\0"

;; IOS_Ioctlv vector for ES_GetDeviceId (0 in, 1 out -> MEM2 0x10004100, len 4).
(gc-write32 #x00004300 #x10004100)
(gc-write32 #x00004304 #x00000004)

;; Clear initial PI_INTSR causes (keep +rsw-up+ = 00010000h) and mask all IRQs.
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write32 #x0C003004 0)

;; === Exception vector 0x500: External Interrupt (real mode, MSR.IR=0 DR=0 EE=0) ===
;; Checks PI_INTSR for Hollywood IPC (+int-acr+ = 0x4000), reads HW_IPC_ARMMSG,
;; acks HW_IPC_PPCCTRL (keep IY1=0x10, W1C Y1|Y2=0x06), clears HW_PPCIRQFLAG.IPC,
;; stores last reply pointer + increments ipc_irq_cnt in MEM1, and returns via rfi.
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
;; (a1) IOS_Open("/dev/es", 0)
(gc-write32 #x00003140 #x39200001) ; li r9, 1 (IOS_Open)
(gc-write32 #x00003144 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003148 #x39204200) ; li r9, 0x4200 (PA /dev/es)
(gc-write32 #x0000314C #x9132000C) ; stw r9, 0x0C(r18) (arg0=path_pa)
(gc-write32 #x00003150 #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x00003154 #x91320010) ; stw r9, 0x10(r18) (arg1=mode)
(gc-write32 #x00003158 #x480001A9) ; bl ipc_call (Open /dev/es)
(gc-write32 #x0000315C #x3A890000) ; mr r20, r9 (es_fd)
(gc-write32 #x00003160 #x928E000C) ; stw r20, 0x0C(r14) (MEM1 es_fd)
;; (a2) IOS_Ioctlv(es_fd, ES_GetDeviceId=7, in_cnt=0, out_cnt=1, vec_pa=0x4300)
(gc-write32 #x00003164 #x39200007) ; li r9, 7 (IOS_Ioctlv)
(gc-write32 #x00003168 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x0000316C #x92920008) ; stw r20, 0x08(r18) (fd=es_fd)
(gc-write32 #x00003170 #x39200007) ; li r9, 7 (ES_GETDEVICEID)
(gc-write32 #x00003174 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x00003178 #x39200000) ; li r9, 0 (in_cnt=0)
(gc-write32 #x0000317C #x91320010) ; stw r9, 0x10(r18) (arg1=in_cnt)
(gc-write32 #x00003180 #x39200001) ; li r9, 1 (out_cnt=1)
(gc-write32 #x00003184 #x91320014) ; stw r9, 0x14(r18) (arg2=out_cnt)
(gc-write32 #x00003188 #x39204300) ; li r9, 0x4300 (vec_pa)
(gc-write32 #x0000318C #x91320018) ; stw r9, 0x18(r18) (arg3=vec_pa)
(gc-write32 #x00003190 #x48000171) ; bl ipc_call (ES_GetDeviceId)
(gc-write32 #x00003194 #x912E0010) ; stw r9, 0x10(r14) (MEM1 es_ioctlv_res)
;; (a3) IOS_Close(es_fd)
(gc-write32 #x00003198 #x39200002) ; li r9, 2 (IOS_Close)
(gc-write32 #x0000319C #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031A0 #x92920008) ; stw r20, 0x08(r18) (fd=es_fd)
(gc-write32 #x000031A4 #x4800015D) ; bl ipc_call (Close es_fd)
(gc-write32 #x000031A8 #x912E0014) ; stw r9, 0x14(r14) (MEM1 es_close_res)
;; (b1) IOS_Open("/dev/fs", 0)
(gc-write32 #x000031AC #x39200001) ; li r9, 1 (IOS_Open)
(gc-write32 #x000031B0 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031B4 #x39204210) ; li r9, 0x4210 (PA /dev/fs)
(gc-write32 #x000031B8 #x9132000C) ; stw r9, 0x0C(r18) (arg0=path_pa)
(gc-write32 #x000031BC #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x000031C0 #x91320010) ; stw r9, 0x10(r18) (arg1=mode)
(gc-write32 #x000031C4 #x4800013D) ; bl ipc_call (Open /dev/fs)
(gc-write32 #x000031C8 #x3AA90000) ; mr r21, r9 (fs_fd)
(gc-write32 #x000031CC #x92AE0018) ; stw r21, 0x18(r14) (MEM1 fs_fd)
;; (b2) IOS_Ioctl(fs_fd, ISFS_GetStats=2, in=0, in_len=0, out=0x10004120, out_len=28)
(gc-write32 #x000031D0 #x39200006) ; li r9, 6 (IOS_Ioctl)
(gc-write32 #x000031D4 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031D8 #x92B20008) ; stw r21, 0x08(r18) (fd=fs_fd)
(gc-write32 #x000031DC #x39200002) ; li r9, 2 (ISFS_GETSTATS)
(gc-write32 #x000031E0 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x000031E4 #x39200000) ; li r9, 0
(gc-write32 #x000031E8 #x91320010) ; stw r9, 0x10(r18) (arg1=in_pa)
(gc-write32 #x000031EC #x91320014) ; stw r9, 0x14(r18) (arg2=in_len)
(gc-write32 #x000031F0 #x3D201000) ; lis r9, 0x1000
(gc-write32 #x000031F4 #x61294120) ; ori r9, r9, 0x4120 (MEM2 stats out PA)
(gc-write32 #x000031F8 #x91320018) ; stw r9, 0x18(r18) (arg3=out_pa)
(gc-write32 #x000031FC #x3920001C) ; li r9, 28
(gc-write32 #x00003200 #x9132001C) ; stw r9, 0x1C(r18) (arg4=out_len)
(gc-write32 #x00003204 #x480000FD) ; bl ipc_call (ISFS_GetStats)
(gc-write32 #x00003208 #x912E001C) ; stw r9, 0x1C(r14) (MEM1 fs_ioctl_res)
;; (b3) IOS_Close(fs_fd)
(gc-write32 #x0000320C #x39200002) ; li r9, 2 (IOS_Close)
(gc-write32 #x00003210 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003214 #x92B20008) ; stw r21, 0x08(r18) (fd=fs_fd)
(gc-write32 #x00003218 #x480000E9) ; bl ipc_call (Close fs_fd)
(gc-write32 #x0000321C #x912E0020) ; stw r9, 0x20(r14) (MEM1 fs_close_res)
;; (c) Mirror results to MEM2 and write done marker LAST
(gc-write32 #x00003220 #x812E0000) ; lwz r9, 0x00(r14) (ipc_irq_cnt)
(gc-write32 #x00003224 #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x00003228 #x812E000C) ; lwz r9, 0x0C(r14) (es_fd)
(gc-write32 #x0000322C #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x00003230 #x812E0010) ; lwz r9, 0x10(r14) (es_ioctlv_res)
(gc-write32 #x00003234 #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x00003238 #x812E0014) ; lwz r9, 0x14(r14) (es_close_res)
(gc-write32 #x0000323C #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x00003240 #x812E0018) ; lwz r9, 0x18(r14) (fs_fd)
(gc-write32 #x00003244 #x912F0010) ; stw r9, 0x10(r15)
(gc-write32 #x00003248 #x812E001C) ; lwz r9, 0x1C(r14) (fs_ioctl_res)
(gc-write32 #x0000324C #x912F0014) ; stw r9, 0x14(r15)
(gc-write32 #x00003250 #x812E0020) ; lwz r9, 0x20(r14) (fs_close_res)
(gc-write32 #x00003254 #x912F0018) ; stw r9, 0x18(r15)
(gc-write32 #x00003258 #x3D20B111) ; lis r9, 0xB111
(gc-write32 #x0000325C #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x00003260 #x912E0024) ; stw r9, 0x24(r14) (MEM1 done)
(gc-write32 #x00003264 #x912F001C) ; stw r9, 0x1C(r15) (MEM2 done - LAST)
(gc-write32 #x00003268 #x48000000) ; b .

;; === ipc_call helper at VA 0x80003300 (PA 0x00003300) ===
(gc-write32 #x00003300 #x3A730001) ; addi r19, r19, 1 (expected irq cnt)
(gc-write32 #x00003304 #x39204100) ; li r9, 0x4100 (IPC cmd block PA)
(gc-write32 #x00003308 #x91310000) ; stw r9, 0x0000(r17) (HW_IPC_PPCMSG)
(gc-write32 #x0000330C #x39200011) ; li r9, 0x0011 (IY1 | X1)
(gc-write32 #x00003310 #x91310004) ; stw r9, 0x0004(r17) (HW_IPC_PPCCTRL)
(gc-write32 #x00003314 #x812E0000) ; poll_ipc: lwz r9, 0x00(r14) (ipc_irq_cnt)
(gc-write32 #x00003318 #x7C099800) ; cmpw r9, r19
(gc-write32 #x0000331C #x4180FFF8) ; blt poll_ipc
(gc-write32 #x00003320 #x81320004) ; lwz r9, 0x04(r18) (reply result)
(gc-write32 #x00003324 #x4E800020) ; blr

;; Execute Broadway PPC32 with MSR.EE|IR|DR until MEM2 done marker appears.
(let ((cpu *cpu*))
  (setf (ppu-pc cpu) #x80003100
        (ppu-npc cpu) #x80003100
        (ppu-msr cpu) #x00008030
        (aref (ppu-gpr cpu) 0) 0)
  (dotimes (i 1000)
    (when (/= (gc-read32 #x1000401C) #xB111D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((irq-cnt  (gc-read32 #x00004000))
        (arm-msg  (gc-read32 #x00004004))
        (pi-last  (gc-read32 #x00004008))
        (es-fd    (gc-read32 #x0000400C))
        (es-res   (gc-read32 #x00004010))
        (es-cls   (gc-read32 #x00004014))
        (fs-fd    (gc-read32 #x00004018))
        (fs-res   (gc-read32 #x0000401C))
        (fs-cls   (gc-read32 #x00004020))
        (m1-done  (gc-read32 #x00004024))
        (m2-irq   (gc-read32 #x10004000))
        (m2-esfd  (gc-read32 #x10004004))
        (m2-esres (gc-read32 #x10004008))
        (m2-escls (gc-read32 #x1000400C))
        (m2-fsfd  (gc-read32 #x10004010))
        (m2-fsres (gc-read32 #x10004014))
        (m2-fscls (gc-read32 #x10004018))
        (m2-done  (gc-read32 #x1000401C))
        (dev-id   (gc-read32 #x10004100))
        (st-bsz   (gc-read32 #x10004120))
        (st-fblk  (gc-read32 #x10004124))
        (st-ublk  (gc-read32 #x10004128))
        (st-bblk  (gc-read32 #x1000412C))
        (st-rblk  (gc-read32 #x10004130))
        (st-fino  (gc-read32 #x10004134))
        (st-uino  (gc-read32 #x10004138))
        (pi-end   (gc-read32 #x0C003000))
        (pend     (if (pi-pending-p) 1 0)))
    (declare (type u32 irq-cnt arm-msg pi-last es-fd es-res es-cls fs-fd fs-res fs-cls
                   m1-done m2-irq m2-esfd m2-esres m2-escls m2-fsfd m2-fsres m2-fscls
                   m2-done dev-id st-bsz st-fblk st-ublk st-bblk st-rblk st-fino st-uino
                   pi-end pend))
    (format t "ipc-irq: cnt ~D last-msg ~8,'0X last-pi ~8,'0X end-pi ~8,'0X pend ~D~%"
            irq-cnt arm-msg pi-last pi-end pend)
    (format t "dev-es: fd ~D res ~D close ~D dev-id ~8,'0X~%"
            es-fd es-res es-cls dev-id)
    (format t "dev-fs: fd ~D res ~D close ~D bsz ~8,'0X blk ~D/~D/~D/~D ino ~D/~D~%"
            fs-fd fs-res fs-cls st-bsz st-fblk st-ublk st-bblk st-rblk st-fino st-uino)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~D/~D/~D/~D/~D/~D/~8,'0X~%"
            m1-done m2-irq m2-esfd m2-esres m2-escls m2-fsfd m2-fsres m2-fscls m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch111: done~%")
