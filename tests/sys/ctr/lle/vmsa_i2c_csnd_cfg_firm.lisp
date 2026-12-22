;;;; vmsa_i2c_csnd_cfg_firm.lisp - Unit tests for 3DS LLE ARM11 VMSA DFSR/FAR & OTP RO faults,
;;;;                               I2C1 Gyro/Accel & New3DS I2C2 C-Stick, CODEC P03 Z/AUX,
;;;;                               CSND PCM8/PCM16 capture mixing, CFG/PDN subword lanes,
;;;;                               and FIRM loader section bounds validation (Batch 13).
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

(defun test-vmsa-dfsr-far-and-otp-ro ()
  (lle-reset)
  (let ((l1-base #x20004000)
        (l2-base #x20005000))
    (declare (type u32 l1-base l2-base))
    ;; Clear L1 (16 KiB) and L2 (1 KiB) tables
    (lle-zero-range l1-base #x4000)
    (lle-zero-range l2-base #x0400)
    ;; Identity-map FCRAM #x20000000 (1 MiB section, domain 0, AP=3 RW)
    (mem-write 32 (+ l1-base (ash #x200 2)) (logior #x20000000 #x00000C02) :le)
    ;; #x30100000 -> L1 entry 0 (Section Translation Fault)
    ;; #x30200000 -> Section in domain 3 (No Access -> Section Domain Fault #x39)
    (mem-write 32 (+ l1-base (ash #x302 2)) (logior #x20000000 (ash 3 5) #x00000C02) :le)
    ;; #x30300000 -> Section in domain 2 (Client), AP=1 APX=1 (priv RO -> Section Perm Fault #x82D on write)
    (mem-write 32 (+ l1-base (ash #x303 2)) (logior #x20000000 (ash 1 15) (ash 1 10) (ash 2 5) #x00000002) :le)
    ;; #x30400000 -> Coarse L2 table in domain 4 (Client)
    (mem-write 32 (+ l1-base (ash #x304 2)) (logior l2-base (ash 4 5) 1) :le)
    ;; #x30500000 -> Coarse L2 table in domain 5 (No Access -> Page Domain Fault #x85B on write)
    (mem-write 32 (+ l1-base (ash #x305 2)) (logior l2-base (ash 5 5) 1) :le)
    ;; L2 page 1 (#x30401000) = 0 (Page Translation Fault #x47)
    ;; L2 page 2 (#x30402000) -> #x20006000, small page (type 2), AP=1 APX=1 (priv RO -> Page Perm Fault #x84F)
    (mem-write 32 (+ l2-base (ash 2 2)) (logior #x20006000 (ash 1 9) (ash 1 4) 2) :le)
    (mem-write 32 #x20000080 #xAABB1122 :le)
    (mem-write 32 #x20006020 #xCCDD3344 :le)

    ;; Configure ARM11 Core 0: SVC mode, TTBR0=l1-base, TTBCR=0,
    ;; DACR: dom0=Manager(3), dom2=Client(1), dom3=NoAccess(0), dom4=Client(1), dom5=NoAccess(0)
    (setf (arm-cpsr *arm11-0*) #xD3
          (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) l1-base
          (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-dacr+) (logior 3 (ash 1 4) (ash 1 8))
          (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)
    (setq *bus-master* 0)

    ;; 1. Section Translation Fault (read & write)
    (check-eq 1 (lle-read32 0 #x30100124) 0)
    (check-eq 2 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000005)
    (check-eq 3 (aref (arm-cp15 *arm11-0*) +cp15-far+) #x30100124)
    (lle-write32 0 #x30100124 #x12345678)
    (check-eq 4 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000805)
    (check-eq 5 (aref (arm-cp15 *arm11-0*) +cp15-far+) #x30100124)

    ;; 2. Section Domain Fault (domain 3, read)
    (check-eq 6 (lle-read32 0 #x30200040) 0)
    (check-eq 7 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000039)
    (check-eq 8 (aref (arm-cp15 *arm11-0*) +cp15-far+) #x30200040)

    ;; 3. Section Permission Fault (domain 2, priv RO: read ok, write faults)
    (check-eq 9 (lle-read32 0 #x30300080) #xAABB1122)
    (lle-write32 0 #x30300080 #x99999999)
    (check-eq 10 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x0000082D)
    (check-eq 11 (aref (arm-cp15 *arm11-0*) +cp15-far+) #x30300080)
    (check-eq 12 (lle-read32 0 #x30300080) #xAABB1122)

    ;; 4. Page Translation Fault (domain 4, read)
    (check-eq 13 (lle-read32 0 #x3040100C) 0)
    (check-eq 14 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000047)
    (check-eq 15 (aref (arm-cp15 *arm11-0*) +cp15-far+) #x3040100C)

    ;; 5. Page Domain Fault (domain 5, write to mapped L2 page 2; unmapped L2 page 0 is Page Translation #x7 per ARMv6)
    (lle-write32 0 #x30502010 #xCAFEBABE)
    (check-eq 16 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x0000085B)
    (check-eq 17 (aref (arm-cp15 *arm11-0*) +cp15-far+) #x30502010)

    ;; 6. Page Permission Fault (domain 4, priv RO: read ok, write faults)
    (check-eq 18 (lle-read32 0 #x30402020) #xCCDD3344)
    (lle-write32 0 #x30402020 #xDEADBEEF)
    (check-eq 19 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x0000084F)
    (check-eq 20 (aref (arm-cp15 *arm11-0*) +cp15-far+) #x30402020)
    (check-eq 21 (lle-read32 0 #x30402020) #xCCDD3344)

    ;; Disable MMU before OTP checks
    (setf (aref (arm-cp15 *arm11-0*) +cp15-control+) 0))

  ;; 7. ARM9 OTP (#x10012000..#x100120FF) read-only write-fault isolation
  (mem-write 32 +otp+ #x11223344 :le)
  (check-eq 22 (lle-read32 1 #x10012000) #x11223344)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    (lle-write8 1 #x10012000 #xFF)
    (lle-write16 1 #x10012000 #xEEEE)
    (lle-write32 1 #x10012000 #xDDDDCCCC)
    (check-eq 23 (wrap 32 (- *lle-unmapped* u0)) 3)
    (check-eq 24 (lle-read32 1 #x10012000) #x11223344))
  nil)

(defun i2c-reg-read (base addr7 reg)
  (declare (type u32 base) (type u8 addr7 reg))
  (lle-write8 0 base (ash addr7 1))
  (lle-write8 0 (+ base 1) #x82)
  (lle-write8 0 base reg)
  (lle-write8 0 (+ base 1) #x80)
  (lle-write8 0 base (logior (ash addr7 1) 1))
  (lle-write8 0 (+ base 1) #x82)
  (lle-write8 0 (+ base 1) #xA1)
  (lle-read8 0 base))

(defun i2c-reg-write (base addr7 reg val)
  (declare (type u32 base) (type u8 addr7 reg val))
  (lle-write8 0 base (ash addr7 1))
  (lle-write8 0 (+ base 1) #x82)
  (lle-write8 0 base reg)
  (lle-write8 0 (+ base 1) #x80)
  (lle-write8 0 base val)
  (lle-write8 0 (+ base 1) #x81)
  nil)

(defun codec-select-page (page)
  (declare (type u8 page))
  (lle-write32 0 #x10160008 2)
  (lle-write32 0 #x10160000 #xA000)
  (lle-write32 0 #x1016000C (logior 0 (ash page 8)))
  (lle-write32 0 #x10160004 1)
  nil)

(defun codec-read-reg (reg)
  (declare (type u8 reg))
  (lle-write32 0 #x10160008 1)
  (lle-write32 0 #x10160000 #xA000)
  (lle-write32 0 #x1016000C (logior (ash reg 1) 1))
  (lle-write32 0 #x10160008 1)
  (lle-write32 0 #x10160000 #x8000)
  (let ((v (logand (lle-read32 0 #x1016000C) #xFF)))
    (declare (type u8 v))
    (lle-write32 0 #x10160004 1)
    v))

(defun test-i2c-sensors-and-codec-p03 ()
  (lle-reset)
  ;; 1. I2C1 Gyroscope (#x68)
  (check-eq 30 (i2c-reg-read #x10144000 #x68 #x00) #x68) ; WHO_AM_I
  (i2c-reg-write #x10144000 #x68 #x00 #x99)             ; RO
  (check-eq 31 (i2c-reg-read #x10144000 #x68 #x00) #x68)
  (i2c-reg-write #x10144000 #x68 #x16 #x18)             ; DLPF_FS R/W
  (check-eq 32 (i2c-reg-read #x10144000 #x68 #x16) #x18)
  (i2c-gyro-set-raw #x1234 #xFED0 #x0055)
  ;; Sequential 6-byte big-endian read starting at #x1D
  (lle-write8 0 #x10144000 (ash #x68 1))
  (lle-write8 0 #x10144001 #x82)
  (lle-write8 0 #x10144000 #x1D)
  (lle-write8 0 #x10144001 #x80)
  (lle-write8 0 #x10144000 (logior (ash #x68 1) 1))
  (lle-write8 0 #x10144001 #x82)
  (lle-write8 0 #x10144001 #xB0) (check-eq 33 (lle-read8 0 #x10144000) #x12)
  (lle-write8 0 #x10144001 #xB0) (check-eq 34 (lle-read8 0 #x10144000) #x34)
  (lle-write8 0 #x10144001 #xB0) (check-eq 35 (lle-read8 0 #x10144000) #xFE)
  (lle-write8 0 #x10144001 #xB0) (check-eq 36 (lle-read8 0 #x10144000) #xD0)
  (lle-write8 0 #x10144001 #xB0) (check-eq 37 (lle-read8 0 #x10144000) #x00)
  (lle-write8 0 #x10144001 #xA1) (check-eq 38 (lle-read8 0 #x10144000) #x55)

  ;; 2. I2C1 Accelerometer (#x18) with ST bit-7 auto-increment
  (check-eq 39 (i2c-reg-read #x10144000 #x18 #x0F) #x32) ; WHO_AM_I
  (check-eq 40 (i2c-reg-read #x10144000 #x18 #x27) #x0F) ; STATUS_REG
  ;; Without bit 7, repeated reads stay on reg #x2A (default Y low = #x00)
  (lle-write8 0 #x10144000 (ash #x18 1))
  (lle-write8 0 #x10144001 #x82)
  (lle-write8 0 #x10144000 #x2A)
  (lle-write8 0 #x10144001 #x80)
  (lle-write8 0 #x10144000 (logior (ash #x18 1) 1))
  (lle-write8 0 #x10144001 #x82)
  (lle-write8 0 #x10144001 #xB0) (check-eq 41 (lle-read8 0 #x10144000) #x00)
  (lle-write8 0 #x10144001 #xA1) (check-eq 42 (lle-read8 0 #x10144000) #x00)
  ;; With bit 7 (#xA8), reads auto-increment through X/Y/Z little-endian
  (i2c-accel-set-raw #x0102 #x0304 #xF0E0)
  (lle-write8 0 #x10144000 (ash #x18 1))
  (lle-write8 0 #x10144001 #x82)
  (lle-write8 0 #x10144000 #xA8)
  (lle-write8 0 #x10144001 #x80)
  (lle-write8 0 #x10144000 (logior (ash #x18 1) 1))
  (lle-write8 0 #x10144001 #x82)
  (lle-write8 0 #x10144001 #xB0) (check-eq 43 (lle-read8 0 #x10144000) #x02)
  (lle-write8 0 #x10144001 #xB0) (check-eq 44 (lle-read8 0 #x10144000) #x01)
  (lle-write8 0 #x10144001 #xB0) (check-eq 45 (lle-read8 0 #x10144000) #x04)
  (lle-write8 0 #x10144001 #xB0) (check-eq 46 (lle-read8 0 #x10144000) #x03)
  (lle-write8 0 #x10144001 #xB0) (check-eq 47 (lle-read8 0 #x10144000) #xE0)
  (lle-write8 0 #x10144001 #xA1) (check-eq 48 (lle-read8 0 #x10144000) #xF0)

  ;; 3. I2C2 New3DS C-Stick / ZL / ZR (#x2A), gated by CFG11_SOCINFO bit 2
  (i2c-cstick-set #x9A #x44 #x06)
  (lle-write8 0 #x10148000 (logior (ash #x2A 1) 1))
  (lle-write8 0 #x10148001 #x82)
  (check-eq 49 (logand (lle-read8 0 #x10148001) #x10) #x10) ; ACK on N3DS
  (lle-write8 0 #x10148001 #xB0) (check-eq 50 (lle-read8 0 #x10148000) #x00)
  (lle-write8 0 #x10148001 #xB0) (check-eq 51 (lle-read8 0 #x10148000) #x9A)
  (lle-write8 0 #x10148001 #xB0) (check-eq 52 (lle-read8 0 #x10148000) #x44)
  (lle-write8 0 #x10148001 #xB0) (check-eq 53 (lle-read8 0 #x10148000) #x06)
  (lle-write8 0 #x10148001 #xB0) (check-eq 54 (lle-read8 0 #x10148000) #x10)
  (lle-write8 0 #x10148001 #xA1) (check-eq 55 (lle-read8 0 #x10148000) #x00)
  ;; Switch to Old3DS (SOCINFO = 1) -> #x2A NACKs and reads #xFF
  (lle-write32 0 #x10140FFC 1)
  (lle-write8 0 #x10148000 (logior (ash #x2A 1) 1))
  (lle-write8 0 #x10148001 #x82)
  (check-eq 56 (logand (lle-read8 0 #x10148001) #x10) 0)
  (lle-write8 0 #x10148001 #xA1)
  (check-eq 57 (lle-read8 0 #x10148000) #xFF)
  (lle-write32 0 #x10140FFC 7)

  ;; 4. CODEC Page 0x03 Z1/Z2 pressure & AUX/Circle Pad X/Y
  (setq *codec-touch-down* 1 *codec-cpad-x* #x0ABC *codec-cpad-y* #x0543)
  (codec-select-page #x03)
  (check-eq 58 (codec-read-reg #x14) #x08)
  (check-eq 59 (codec-read-reg #x16) #x04)
  (check-eq 60 (codec-read-reg #x18) #x0A)
  (check-eq 61 (codec-read-reg #x19) #xBC)
  (check-eq 62 (codec-read-reg #x1A) #x05)
  (check-eq 63 (codec-read-reg #x1B) #x43)
  (setq *codec-touch-down* 0)
  (check-eq 64 (codec-read-reg #x14) #x00)
  (check-eq 65 (codec-read-reg #x16) #x00)
  nil)

(defun test-csnd-capture-mixing-and-subword ()
  (lle-reset)
  ;; Ch0 PCM16 at #x20040000: +4096, +28672, -32768, +256
  (lle-write16 0 #x20040000 #x1000)
  (lle-write16 0 #x20040002 #x7000)
  (lle-write16 0 #x20040004 #x8000)
  (lle-write16 0 #x20040006 #x0100)
  ;; Ch1 PCM8 at #x20040100: +16 (+4096), +127 (+32512), -128 (-32768), -2 (-512)
  (lle-write8 0 #x20040100 #x10)
  (lle-write8 0 #x20040101 #x7F)
  (lle-write8 0 #x20040102 #x80)
  (lle-write8 0 #x20040103 #xFE)

  ;; Start Ch0 (PCM16 = #x1000, one-shot) and Ch1 (PCM8 = #x0000, one-shot)
  (lle-write32 0 #x10103408 #x20040000)
  (lle-write32 0 #x1010340C 8)
  (lle-write32 0 #x10103400 #x80001800)
  (lle-write32 0 #x10103418 #x20040100)
  (lle-write32 0 #x1010341C 4)
  (lle-write32 0 #x10103410 #x80000800)

  ;; Trigger CAP0 (16-bit one-shot) via byte-3 subword write to #x10103803
  (lle-write32 0 #x10103804 #x20041000)
  (lle-write32 0 #x10103808 8)
  (lle-write8 0 #x10103803 #x80)
  (check-eq 70 (lle-read16 0 #x20041000) #x2000) ; +4096 + +4096
  (check-eq 71 (lle-read16 0 #x20041002) #x7FFF) ; saturated +32767
  (check-eq 72 (lle-read16 0 #x20041004) #x8000) ; saturated -32768
  (check-eq 73 (lle-read16 0 #x20041006) #xFF00) ; +256 + -512 = -256
  (check-eq 74 (lle-read32 0 #x10103800) 0)      ; one-shot cleared PLAY

  ;; Trigger CAP1 (8-bit repeat: bit 0 = 1, bit 1 = 1)
  (lle-write32 0 #x10103814 #x20041100)
  (lle-write32 0 #x10103818 4)
  (lle-write32 0 #x10103810 #x80000003)
  (check-eq 75 (lle-read8 0 #x20041100) #x20)
  (check-eq 76 (lle-read8 0 #x20041101) #x7F)
  (check-eq 77 (lle-read8 0 #x20041102) #x80)
  (check-eq 78 (lle-read8 0 #x20041103) #xFF)
  (check-eq 79 (lle-read32 0 #x10103810) #x80000003)

  ;; Pause Ch1 (bit 30 = 1) -> only Ch0 mixes into CAP0
  (lle-write8 0 #x10103413 #xC0)
  (lle-write8 0 #x10103803 #x80)
  (check-eq 80 (lle-read16 0 #x20041000) #x1000)
  (check-eq 81 (lle-read16 0 #x20041002) #x7000)
  (check-eq 82 (lle-read16 0 #x20041004) #x8000)
  (check-eq 83 (lle-read16 0 #x20041006) #x0100)
  nil)

(defun test-cfg-pdn-subword-and-firm-bounds ()
  (lle-reset)
  ;; 1. CFG11_SOCINFO 16-bit subword lanes on #x10140FFC and #x10000FFC
  (lle-write8 0 #x10140FFD #x05)
  (check-eq 90 (lle-read16 0 #x10140FFC) #x0507)
  (check-eq 91 (lle-read8 0 #x10000FFD) #x05)
  (check-eq 92 (lle-read16 0 #x10000FFE) #x0000)
  ;; 2. CFG9_SYSPROT9/11 upper-lane write does not touch byte 0/1; byte 0/1 stay sticky-1
  (lle-write16 1 #x10000002 #xFFFF)
  (check-eq 93 (lle-read32 1 #x10000000) #x00000000)
  (lle-write8 1 #x10000000 #x02)
  (lle-write8 1 #x10000001 #x01)
  (check-eq 94 (lle-read16 1 #x10000000) #x0102)
  (check-eq 95 (lle-read8 1 #x10000002) #x00)
  ;; 3. CFG11_SPI_CNT (#x101401C0) 3-bit mask & PDN_DSP_CNT (#x10141230) subword lanes
  (lle-write32 0 #x101401C0 #x123456FF)
  (check-eq 96 (lle-read8 0 #x101401C0) #x07)
  (check-eq 97 (lle-read8 0 #x101401C1) #x00)
  (lle-write8 0 #x10141230 #x03)
  (check-eq 98 (lle-read32 0 #x10141230) #x00000003)
  (check-eq 99 (lle-read8 0 #x10141231) #x00)

  ;; 4. FIRM loader section bounds validation
  (let ((ea #x20050000))
    (declare (type u32 ea))
    (lle-zero-range ea #x400)
    (mem-write 32 ea #x4D524946 :le)           ; "FIRM"
    (mem-write 32 (+ ea #x08) #x1FF80000 :le)  ; ARM11 entry
    (mem-write 32 (+ ea #x0C) #x08000000 :le)  ; ARM9 entry
    (setf (arm-pc *arm11-0*) #x11110000
          (arm-pc *arm9*) #x22220000)
    ;; Case A: section offset < #x200 (overlaps FIRM header) -> rejected
    (mem-write 32 (+ ea #x40) #x00000100 :le)
    (mem-write 32 (+ ea #x44) #x08002000 :le)
    (mem-write 32 (+ ea #x48) 16 :le)
    (mem-write 32 (+ ea #x4C) 1 :le)
    (check-eq 100 (lle-load-firm-mem ea #x300) 0)
    (check-eq 101 *firm-ok* 0)
    (check-eq 102 (arm-pc *arm11-0*) #x11110000)
    (check-eq 103 (arm-pc *arm9*) #x22220000)
    ;; Case B: section extends past buffer size -> rejected, RAM untouched
    (lle-write32 1 #x08002000 #x55555555)
    (mem-write 32 (+ ea #x40) #x00000200 :le)
    (mem-write 32 (+ ea #x48) #x00000400 :le)
    (check-eq 104 (lle-load-firm-mem ea #x300) 0)
    (check-eq 105 *firm-ok* 0)
    (check-eq 106 (lle-read32 1 #x08002000) #x55555555)
    ;; Case C: valid section inside [#x200, #x300) -> accepted, copied, PCs set
    (mem-write 32 (+ ea #x200) #xCAFE1234 :le)
    (mem-write 32 (+ ea #x40) #x00000200 :le)
    (mem-write 32 (+ ea #x48) 4 :le)
    (check-eq 107 (lle-load-firm-mem ea #x300) 1)
    (check-eq 108 *firm-ok* 1)
    (check-eq 109 (lle-read32 1 #x08002000) #xCAFE1234)
    (check-eq 110 (arm-pc *arm11-0*) #x1FF80000)
    (check-eq 111 (arm-pc *arm9*) #x08000000))
  nil)

(defun main ()
  (setq *fail* 0)
  (test-vmsa-dfsr-far-and-otp-ro)
  (test-i2c-sensors-and-codec-p03)
  (test-csnd-capture-mixing-and-subword)
  (test-cfg-pdn-subword-and-firm-bounds)
  (say 0 "ctr_lle_vmsa_i2c_csnd_cfg_firm: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_vmsa_i2c_csnd_cfg_firm failed"))
