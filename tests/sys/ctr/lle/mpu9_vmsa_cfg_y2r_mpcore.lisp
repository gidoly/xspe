;;;; mpu9_vmsa_cfg_y2r_mpcore.lisp - Batch 10 LLE tests: ARM946E-S MPU priority/permissions,
;;;;                                 ARM11 VMSA DACR/AP/APX, CFG/PDN/SYSPROT subword & lockout,
;;;;                                 Y2R subword lanes, and MPCore/L2C-310 subword lanes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun test-arm9-mpu-priority-and-perms ()
  ;; Group 1: ARM946E-S CP15 MPU enable, region 7..0 priority, extended AP, and c5 standard/ext mirroring.
  (lle-reset)
  (lle-write32 1 #x08000000 #x11111111)
  (lle-write32 1 #x08001000 #x22222222)
  (lle-write32 1 #x08002000 #x33333333)
  (setf (arm-cpsr *arm9*) #xD3) ; SVC (privileged)
  ;; Enable MPU (CP15 c1 bit 0 = 1) with no enabled regions -> background fault
  (setf (aref (arm-cp15 *arm9*) +cp15-control+)
        (logior (aref (arm-cp15 *arm9*) +cp15-control+) 1))
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    (check-eq 1 (lle-read32 1 #x08000000) 0)
    (check-eq 2 (if (> *lle-unmapped* u0) 1 0) 1))
  ;; Region 0: 4 GiB catch-all (base=0, sz=31, E=1 -> #x0000003F), AP=3 (RW/RW)
  ;; Region 2: 4 KiB at #x08001000 (sz=11, E=1 -> #x08001017), AP=5 (Priv RO, User None)
  ;; Region 5: 4 KiB at #x08002000 (sz=11, E=1 -> #x08002017), AP=2 (Priv RW, User RO)
  (setf (aref (arm-cp15 *arm9*) (+ +cp15-region+ 0)) #x0000003F
        (aref (arm-cp15 *arm9*) (+ +cp15-region+ 2)) #x08001017
        (aref (arm-cp15 *arm9*) (+ +cp15-region+ 5)) #x08002017
        (aref (arm-cp15 *arm9*) (+ +cp15-dap+ 2)) #x00200503)
  ;; Region 0 allows RW at #x08000000
  (check-eq 3 (lle-read32 1 #x08000000) #x11111111)
  (lle-write32 1 #x08000000 #x12345678)
  (check-eq 4 (lle-read32 1 #x08000000) #x12345678)
  ;; Region 2 overrides Region 0 at #x08001000: Priv RO allows read, denies write
  (check-eq 5 (lle-read32 1 #x08001000) #x22222222)
  (let ((u1 *lle-unmapped*))
    (declare (type u64 u1))
    (lle-write32 1 #x08001000 #xDEADBEEF)
    (check-eq 6 (if (> *lle-unmapped* u1) 1 0) 1)
    (check-eq 7 (lle-read32 1 #x08001000) #x22222222))
  ;; Switch ARM9 to User mode (#xD0): Region 2 denies read, Region 5 allows read & denies write
  (setf (arm-cpsr *arm9*) #xD0)
  (let ((u2 *lle-unmapped*))
    (declare (type u64 u2))
    (check-eq 8 (lle-read32 1 #x08001000) 0)
    (check-eq 9 (if (> *lle-unmapped* u2) 1 0) 1))
  (check-eq 10 (lle-read32 1 #x08002000) #x33333333)
  (let ((u3 *lle-unmapped*))
    (declare (type u64 u3))
    (lle-write32 1 #x08002000 #x44444444)
    (check-eq 11 (if (> *lle-unmapped* u3) 1 0) 1)
    (check-eq 12 (lle-read32 1 #x08002000) #x33333333))
  ;; Back to SVC: Region 5 allows write
  (setf (arm-cpsr *arm9*) #xD3)
  (lle-write32 1 #x08002000 #x44444444)
  (check-eq 13 (lle-read32 1 #x08002000) #x44444444)
  ;; Test CP15 c5 standard <-> extended mirroring hook on ARM9
  (setq *bus-master* 2)
  (arm-cp15-written *arm9* #x0500 #x000000E4) ; r0=0, r1=1, r2=2, r3=3
  (check-eq 14 (aref (arm-cp15 *arm9*) (+ +cp15-dap+ 2)) #x00003210)
  (arm-cp15-written *arm9* #x0502 #x00006531) ; r0=1, r1=3, r2=5(&3=1), r3=6(&3=2)
  (check-eq 15 (aref (arm-cp15 *arm9*) +cp15-dap+) #x0000009D)
  (setq *bus-master* 0)
  ;; Disable MPU -> #x08001000 is writable again
  (setf (aref (arm-cp15 *arm9*) +cp15-control+)
        (logandc2 (aref (arm-cp15 *arm9*) +cp15-control+) 1))
  (lle-write32 1 #x08001000 #x99887766)
  (check-eq 16 (lle-read32 1 #x08001000) #x99887766)
  nil)

(defun test-arm11-vmsa-dacr-and-apx ()
  ;; Group 2: ARM11 VMSA DACR (No Access / Client / Manager) and AP/APX permission checks.
  (lle-reset)
  (lle-write32 0 #x20020000 #xCAFE0001)
  (lle-write32 0 #x20021000 #xCAFE0002)
  (lle-write32 0 #x20100000 #xCAFE0003)
  (lle-write32 0 #x20200000 #xCAFE0004)
  ;; L1 at PA #x20000000, L2 at PA #x20010000
  ;; VA #x40000000 -> 1 MiB Section PA #x20100000, Domain 1, AP=01, APX=0 (Priv RW, User None)
  (lle-write32 0 (+ #x20000000 (ash #x400 2)) #x20100422)
  ;; VA #x40100000 -> 1 MiB Section PA #x20200000, Domain 2, AP=01, APX=1 (Priv RO, User None)
  (lle-write32 0 (+ #x20000000 (ash #x401 2)) #x20208442)
  ;; VA #x50000000 -> L2 coarse table #x20010000, Domain 3
  (lle-write32 0 (+ #x20000000 (ash #x500 2)) #x20010061)
  ;; L2[0] (VA #x50000000) -> 4 KiB Small Page PA #x20020000, AP=10, APX=0 (Priv RW, User RO)
  (lle-write32 0 (+ #x20010000 (ash #x00 2)) #x20020022)
  ;; L2[1] (VA #x50001000) -> 4 KiB Small Page PA #x20021000, AP=10, APX=1 (Priv RO, User RO)
  (lle-write32 0 (+ #x20010000 (ash #x01 2)) #x20021222)
  ;; VA #x80000000..#x80FFFFFF -> 16 MiB Supersection PA #x20000000, AP=11, APX=0, bits[8:5]=7
  ;; (Supersection MUST use Domain 0, ignoring bits[8:5]=7 which is No Access in DACR)
  (dotimes (i 16)
    (lle-write32 0 (+ #x20000000 (ash (+ #x800 i) 2)) #x20040CE2))
  (setq *bus-master* 0)
  (setf (arm-cpsr *arm11-0*) #xD3 ; SVC
        (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) #x20000000
        (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
        ;; Domains 0..3 = Client (01), Domain 7 = No Access (00)
        (aref (arm-cp15 *arm11-0*) +cp15-dacr+) #x00000055
        (aref (arm-cp15 *arm11-0*) +cp15-control+)
        (logior (aref (arm-cp15 *arm11-0*) +cp15-control+) 1))
  ;; Supersection uses Domain 0 (Client, AP=11) -> succeeds despite bits[8:5]=7
  (check-eq 20 (lle-read32 0 #x80100000) #xCAFE0003)
  ;; Domain 1 (AP=01, APX=0): SVC RW allowed
  (check-eq 21 (lle-read32 0 #x40000000) #xCAFE0003)
  (lle-write32 0 #x40000000 #xABCD0003)
  (check-eq 22 (lle-read32 0 #x40000000) #xABCD0003)
  ;; Domain 2 (AP=01, APX=1): SVC RO allowed, SVC write denied
  (check-eq 23 (lle-read32 0 #x40100000) #xCAFE0004)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    (lle-write32 0 #x40100000 #xBAD00004)
    (check-eq 24 (if (> *lle-unmapped* u0) 1 0) 1)
    (check-eq 25 (lle-read32 0 #x40100000) #xCAFE0004))
  ;; User mode checks
  (setf (arm-cpsr *arm11-0*) #xD0)
  (let ((u1 *lle-unmapped*))
    (declare (type u64 u1))
    (check-eq 26 (lle-read32 0 #x40000000) 0)
    (check-eq 27 (if (> *lle-unmapped* u1) 1 0) 1))
  ;; Small Page 0 (AP=10, APX=0): User read allowed, User write denied
  (check-eq 28 (lle-read32 0 #x50000000) #xCAFE0001)
  (let ((u2 *lle-unmapped*))
    (declare (type u64 u2))
    (lle-write32 0 #x50000000 #xDEAD0001)
    (check-eq 29 (if (> *lle-unmapped* u2) 1 0) 1)
    (check-eq 30 (lle-read32 0 #x50000000) #xCAFE0001))
  ;; Small Page 1 (AP=10, APX=1): User read allowed, SVC write denied
  (check-eq 31 (lle-read32 0 #x50001000) #xCAFE0002)
  (setf (arm-cpsr *arm11-0*) #xD3)
  (lle-write32 0 #x50000000 #x12345678)
  (check-eq 32 (lle-read32 0 #x50000000) #x12345678)
  (let ((u3 *lle-unmapped*))
    (declare (type u64 u3))
    (lle-write32 0 #x50001000 #xBAD00002)
    (check-eq 33 (if (> *lle-unmapped* u3) 1 0) 1)
    (check-eq 34 (lle-read32 0 #x50001000) #xCAFE0002))
  ;; Domain 2 -> No Access (00): SVC read faults
  (setf (aref (arm-cp15 *arm11-0*) +cp15-dacr+) #x00000045)
  (let ((u4 *lle-unmapped*))
    (declare (type u64 u4))
    (check-eq 35 (lle-read32 0 #x40100000) 0)
    (check-eq 36 (if (> *lle-unmapped* u4) 1 0) 1))
  ;; Domain 2 -> Manager (11): User write bypasses AP/APX
  (setf (aref (arm-cp15 *arm11-0*) +cp15-dacr+) #x00000075
        (arm-cpsr *arm11-0*) #xD0)
  (lle-write32 0 #x40100000 #x77778888)
  (check-eq 37 (lle-read32 0 #x40100000) #x77778888)
  nil)

(defun test-cfg-pdn-subword-and-sysprot ()
  ;; Group 3: CFG/PDN subword lanes and CFG9_SYSPROT9/11 sticky lockout of boot9/boot11/OTP.
  (lle-reset)
  ;; ARM9 CFG9_BOOTENV (#x10010000) & CFG9_UNITINFO (#x10010010) byte/halfword lanes
  (lle-write32 1 #x10010000 #x11223344)
  (lle-write8  1 #x10010001 #xAA)
  (lle-write16 1 #x10010002 #xBBCC)
  (check-eq 40 (lle-read32 1 #x10010000) #xBBCCAA44)
  (check-eq 41 (lle-read8  1 #x10010002) #xCC)
  (check-eq 42 (lle-read16 1 #x10010000) #xAA44)
  (lle-write8  1 #x10010013 #x5A)
  (check-eq 43 (lle-read32 1 #x10010010) #x5A000000)
  ;; ARM11 PDN_WAKE_ENABLE (#x10141008), PDN_WAKE_REASON (#x1014100C), CFG11_GPU_CNT (#x10141200)
  (lle-write32 0 #x10141008 #x01020304)
  (lle-write16 0 #x1014100A #xFACE)
  (check-eq 44 (lle-read32 0 #x10141008) #xFACE0304)
  (check-eq 45 (lle-read8  0 #x1014100B) #xFA)
  (lle-write8  0 #x1014100D #x77)
  (check-eq 46 (lle-read32 0 #x1014100C) #x00007700)
  (lle-write16 0 #x10141202 #x1234)
  (check-eq 47 (lle-read32 0 #x10141200) #x12340000)
  ;; New3DS CFG11_BR_OVL_VAL (#x10140424) & CFG11_MP_CLKCNT (#x10141300) subword lanes
  (lle-write8  0 #x10140425 #xBE)
  (lle-write16 0 #x10140426 #xDEAD)
  (check-eq 48 (lle-read32 0 #x10140424) #xDEADBE00)
  ;; PDN_LGR_SOCMODE (#x10141300) only implements bits 2:0; reserved byte 1 (#x10141301) is masked to 0
  (lle-write8  0 #x10141301 #x05)
  (check-eq 49 (lle-read16 0 #x10141300) #x0000)
  ;; Seed flat boot9, boot11, and OTP, then test SYSPROT9/11 sticky OR-latch + lockout
  (mem-write 32 (+ +boot9+ #x0000) #xB9000001 :le)
  (mem-write 32 (+ +boot9+ #x8000) #xB9800002 :le)
  (mem-write 32 (+ +boot11+ #x0000) #xB1000003 :le)
  (mem-write 32 (+ +boot11+ #x8000) #xB1800004 :le)
  (mem-write 32 (+ +otp+ #x0000) #x07900005 :le)
  (check-eq 50 (lle-read32 1 #xFFFF0000) #xB9000001)
  (check-eq 51 (lle-read32 1 #xFFFF8000) #xB9800002)
  (check-eq 52 (lle-read32 1 #x10012000) #x07900005)
  (check-eq 53 (lle-read32 0 #xFFFF8000) #xB1800004)
  ;; Lock boot9 upper (bit 0) + OTP (bit 1) + boot11 upper (sysprot11 bit 0) via 16-bit write
  (lle-write16 1 #x10000000 #x0103)
  (lle-write16 1 #x10000000 #x0000) ; write-once sticky: cannot clear
  (check-eq 54 (lle-read16 1 #x10000000) #x0103)
  ;; Lower 32 KiB boot9/boot11 stay readable; upper 32 KiB and OTP are locked out
  (check-eq 55 (lle-read32 1 #xFFFF0000) #xB9000001)
  (check-eq 56 (lle-read32 1 #xFFFF8000) 0)
  (check-eq 57 (lle-read32 1 #x10012000) 0)
  (check-eq 58 (lle-read32 0 #xFFFF0000) #xB1000003)
  (check-eq 59 (lle-read32 0 #xFFFF8000) 0)
  nil)

(defun test-y2r-subword-lanes ()
  ;; Group 4: Y2R subword lanes and partial-write preservation on Y2R_CNT/DIM/ALPHA/COEFF.
  (lle-reset)
  ;; Byte/halfword R/W on Y2R_DIM (#x10102004), Y2R_ALPHA (#x10102008), Y2R_COEFF0 (#x10102010)
  (lle-write8  0 #x10102004 #x40)
  (lle-write8  0 #x10102005 #x01)
  (lle-write8  0 #x10102006 #xF0)
  (lle-write8  0 #x10102007 #x00)
  (check-eq 60 (lle-read32 0 #x10102004) #x00F00140)
  (check-eq 61 (lle-read8  0 #x10102005) #x01)
  (lle-write16 0 #x10102008 #x0080)
  (check-eq 62 (lle-read8  0 #x10102008) #x80)
  ;; Set COEFF0 = #x0100 (1.0) via byte writes at +0x10/+0x11
  (lle-write8  0 #x10102010 #x00)
  (lle-write8  0 #x10102011 #x01)
  (check-eq 63 (lle-read16 0 #x10102010) #x0100)
  ;; Set Y2R_CNT IRQ_EN (bit 29) via byte 3, then set format=RGB565 (3 -> bits 9:8) via byte 1
  (lle-write8  0 #x10102003 #x20)
  (lle-write8  0 #x10102001 #x03)
  (check-eq 64 (lle-read32 0 #x10102000) #x20000300)
  ;; Push 1 pixel (Y=255, U=0, V=0) and trigger START|IRQ_EN via byte 3 write (#xA0)
  (lle-write32 0 #x10102030 255)
  (lle-write32 0 #x10102034 0)
  (lle-write32 0 #x10102038 0)
  (lle-write8  0 #x10102003 #xA0)
  ;; Bit 31 cleared, bit 30 (IRQ pending) set, format=3 in byte 1 preserved!
  (check-eq 65 (lle-read32 0 #x10102000) #x60000300)
  (check-eq 66 (lle-read32 0 #x10102040) #x0000FFFF)
  nil)

(defun test-mpcore-and-l2c-subword-lanes ()
  ;; Group 5: ARM11 MPCore SCU / Private Timer / Watchdog and L2C-310 subword lanes.
  (lle-reset)
  (setq *bus-master* 0)
  ;; SCU_CTRL (#x17E00000) and SCU_CONFIG (#x17E00004) subword R/W
  (lle-write8  0 #x17E00000 #x05)
  (check-eq 70 (lle-read8  0 #x17E00000) #x05)
  ;; SCU_CONFIG reports 4 CPUs (#x03) on New3DS default
  (check-eq 71 (lle-read8  0 #x17E00004) #x03)
  ;; Private Timer LOAD (#x17E00600) & CTL (#x17E00608) subword R/W
  (lle-write16 0 #x17E00600 #x1234)
  (lle-write16 0 #x17E00602 #x5678)
  (check-eq 72 (lle-read32 0 #x17E00600) #x56781234)
  (check-eq 73 (lle-read8  0 #x17E00601) #x12)
  ;; Write prescaler byte (#x17E00609) and control byte (#x17E00608) independently
  (lle-write8  0 #x17E00609 #x07)
  (lle-write8  0 #x17E00608 #x05) ; ENABLE | IRQ_EN
  (check-eq 74 (lle-read32 0 #x17E00608) #x00000705)
  ;; Watchdog CTL (#x17E00628): set WDT mode bit 3, then write prescaler byte without losing bit 3
  (lle-write8  0 #x17E00628 #x09)
  (lle-write8  0 #x17E00629 #x03)
  (check-eq 75 (lle-read32 0 #x17E00628) #x00000309)
  ;; L2C-310 (#x17E10000..#x17E10FFF) subword R/W on New3DS (default SOCINFO=7)
  (check-eq 76 (lle-read8  0 #x17E10000) #xC8)
  (check-eq 77 (lle-read8  0 #x17E10003) #x41)
  ;; L2C_AUX_CTRL (#x17E10104) masks writes with #x7FFF3C01 (low half #xBEEF -> #x3C01)
  (lle-write16 0 #x17E10104 #xBEEF)
  (check-eq 78 (lle-read32 0 #x17E10104) #x02023C01)
  (lle-write8  0 #x17E10214 #x55)
  (lle-write8  0 #x17E10215 #x01)
  (check-eq 79 (lle-read32 0 #x17E10214) #x00000155)
  (lle-write8  0 #x17E10C03 #x20)
  (lle-write8  0 #x17E10C00 #x01)
  (check-eq 80 (lle-read32 0 #x17E10C00) #x20000001)
  (lle-write8  0 #x17E10900 #xA5)
  (check-eq 81 (lle-read8  0 #x17E10900) #xA5)
  nil)

(defun run-mpu9-vmsa-cfg-y2r-mpcore-tests ()
  (setq *fail* 0)
  (test-arm9-mpu-priority-and-perms)
  (test-arm11-vmsa-dacr-and-apx)
  (test-cfg-pdn-subword-and-sysprot)
  (test-y2r-subword-lanes)
  (test-mpcore-and-l2c-subword-lanes)
  (say 0 "ctr_lle_mpu9_vmsa_cfg_y2r_mpcore: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-mpu9-vmsa-cfg-y2r-mpcore-tests) 0)
  (error "ctr_lle_mpu9_vmsa_cfg_y2r_mpcore failed"))
