;;;; starlet_lle_batch38.lisp - Wii LLE Batch 38: Hollywood NAND flash lifecycle,
;;;; AES KEY/IV FIFO subword write-only safety, MEM_DDR ready sticky bit 0,
;;;; USB EHCI/OHCI RO/FRINDEX/HCHalted guards, and HW protection/ID register defaults.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. Hollywood NAND (#x0D010000): Erase, Read ID, Read Status, Program AND (1->0 only), and ECCBUF read.
;; UNVERIFIED against live Hollywood hardware.
(arm-bus-write32 #x0D010010 #x00010000) ; HW_NAND_DATABUF
(arm-bus-write32 #x0D010014 #x00011000) ; HW_NAND_ECCBUF
(arm-bus-write32 #x0D01000C 3)          ; HW_NAND_ADDR1 = page 3
(arm-bus-write32 #x0D010000 #x80D00000) ; Block Erase -> all 0xFF
(arm-bus-write32 #x0D010000 #x90900004) ; Read ID (4 bytes, RD=1)
(let ((id (arm-bus-read32 #x00010000)))
  (arm-bus-write32 #x0D010000 #x80700001) ; Read Status (ready, no WP, no err)
  (let ((sts (arm-bus-read8 #x00010000)))
    (arm-bus-write8 #x00010000 #xF0)
    (arm-bus-write8 #x00010800 #xAA)
    (arm-bus-write32 #x0D010000 #x88100804) ; Program pass 1 (data + 4B spare)
    (arm-bus-write8 #x00010000 #x3C)
    (arm-bus-write8 #x00010800 #x5F)
    (arm-bus-write32 #x0D010000 #x88100804) ; Program pass 2 (ANDs to 0x30 / 0x0A)
    (arm-bus-write8 #x00010000 0)
    (arm-bus-write8 #x00010800 0)
    (arm-bus-write8 #x00011000 0)
    (arm-bus-write32 #x0D010000 #x90300804) ; Page Read (data + 4B spare + ECCBUF)
    (format t "nand-flash: id ~8,'0X sts ~2,'0X d0 ~2,'0X s0 ~2,'0X e0 ~2,'0X~%"
            id sts
            (arm-bus-read8 #x00010000)
            (arm-bus-read8 #x00010800)
            (arm-bus-read8 #x00011000))))

;; 2. AES KEY/IV FIFO (#x0D02000C/#x0D020010): left-shift eviction, read-as-0, subword write-only push.
(arm-bus-write32 #x0D02000C #x11223344)
(arm-bus-write32 #x0D02000C #x55667788)
(arm-bus-write32 #x0D02000C #x99AABBCC)
(arm-bus-write32 #x0D02000C #xDDEEFF00)
(arm-bus-write32 #x0D02000C #xCAFEBABE) ; evicts 11223344h
(arm-bus-write8  #x0D020010 #x7F)       ; subword write pushes 0000007Fh without dead RMW read
(format t "aes-fifo: k0 ~2,'0X k15 ~2,'0X rk ~8,'0X riv ~8,'0X iv15 ~2,'0X~%"
        (aref sys.gc::*hw-aes-key* 0)
        (aref sys.gc::*hw-aes-key* 15)
        (arm-bus-read32 #x0D02000C)
        (arm-bus-read32 #x0D020010)
        (aref sys.gc::*hw-aes-iv* 15))

;; 3. MEM_DDR (#x0D8B4220 / #x0D8B4288) retains bit 0 ready across 32-bit and subword writes.
(arm-bus-write32 #x0D8B4220 #x00000010)
(let ((r1 (arm-bus-read32 #x0D8B4220)))
  (arm-bus-write8 #x0D8B4220 #x00)
  (let ((r2 (arm-bus-read32 #x0D8B4220)))
    (arm-bus-write32 #x0D8B4288 #x00000000)
    (format t "ddr-ready: r1 ~8,'0X r2 ~8,'0X r3 ~8,'0X~%"
            r1 r2 (arm-bus-read32 #x0D8B4288))))

;; 4. USB EHCI/OHCI RO capability/revision guards, FRINDEX 14-bit mask, and USBSTS.HCHalted.
(arm-bus-write32 #x0D040000 #xDEADBEEF)
(arm-bus-write32 #x0D040004 #xDEADBEEF)
(arm-bus-write32 #x0D040008 #xDEADBEEF)
(arm-bus-write32 #x0D050000 #xDEADBEEF)
(arm-bus-write32 #x0D050048 #xDEADBEEF)
(arm-bus-write32 #x0D04001C #xFFFFFFFF) ; FRINDEX masks to 14 bits (#x3FFF)
(let ((s0 (arm-bus-read32 #x0D040014)))
  (arm-bus-write32 #x0D040010 #x00000001) ; USBCMD.RS = 1 clears HCHalted
  (let ((s1 (arm-bus-read32 #x0D040014)))
    (arm-bus-write32 #x0D040010 #x00000000) ; USBCMD.RS = 0 re-asserts HCHalted
    (format t "usb-ro-halted: cap ~8,'0X hcs ~8,'0X hcc ~8,'0X orev ~8,'0X orhd ~8,'0X fri ~8,'0X sts ~8,'0X/~8,'0X/~8,'0X~%"
            (arm-bus-read32 #x0D040000)
            (arm-bus-read32 #x0D040004)
            (arm-bus-read32 #x0D040008)
            (arm-bus-read32 #x0D050000)
            (arm-bus-read32 #x0D050048)
            (arm-bus-read32 #x0D04001C)
            s0 s1 (arm-bus-read32 #x0D040014))))

;; 5. HW_SRNPROT/HW_AHBPROT/HW_AIPPROT defaults & R/W, HW_GPIOB_IN RO, HW_VERSION RO.
(let ((d-srn (arm-bus-read32 #x0D800060))
      (d-ahb (arm-bus-read32 #x0D800064))
      (d-aip (arm-bus-read32 #x0D800070)))
  (arm-bus-write32 #x0D800064 #x12345678)
  (arm-bus-write32 #x0D800070 #x00000001)
  (arm-bus-write32 #x0D8000C8 #xDEADBEEF) ; HW_GPIOB_IN is read-only
  (arm-bus-write32 #x0D800214 #x12345678) ; HW_VERSION is read-only
  (format t "hw-prot-ro: def ~8,'0X/~8,'0X/~8,'0X wr ~8,'0X/~8,'0X gpin ~8,'0X ver ~8,'0X~%"
          d-srn d-ahb d-aip
          (arm-bus-read32 #x0D800064)
          (arm-bus-read32 #x0D800070)
          (arm-bus-read32 #x0D8000C8)
          (arm-bus-read32 #x0D800214)))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
