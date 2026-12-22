;;;; starlet_lle_batch44.lisp - Wii LLE Batch 44: Starlet ARM926EJ-S MMU Coarse
;;;; Extended Small pages / non-uniform 64 KiB Large page subpage isolation /
;;;; L2 type 0 fault, Hollywood 93C56 SEEPROM abort/no-op/lockout, NAND flash
;;;; ID guards / bit-AND program / ECC read / erase / dual IRQ, and DI command /
;;;; error / seek / BRK / level-sensitive PI +INT-DI+ reassertion & bounds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. Starlet ARM926EJ-S MMU: Coarse L2 Type 3 Extended Small page (single AP[5:4],
;;    cached in 4 KiB TLB even when bits [11:6] are 0), L2 Type 0 Page Translation
;;    Fault (DFSR=07h), and non-uniform 64 KiB Large page (4 x 16 KiB subpages,
;;    never cached in 4 KiB TLB).
;; UNVERIFIED against live Starlet/ARM926EJ-S MMU hardware.
(sys.gc::hw-write32 #x18C #x1000) ; disable boot0 ROM overlay
(dotimes (i 64) (arm-bus-write32 (+ #x00010000 (* i 4)) 0))
(dotimes (i 64) (arm-bus-write32 (+ #x00014000 (* i 4)) 0))
;; L1[0] -> Coarse L2 table at 00014000h, domain 0, type 1.
(arm-bus-write32 #x00010000 #x00014001)
;; L2[0]: Extended Small (type 3), PA 00020000h, AP[5:4]=10b (priv RW, user RO), bits[11:6]=0.
(arm-bus-write32 #x00014000 #x00020023)
;; L2[1]: Type 0 (Page Translation Fault).
(arm-bus-write32 #x00014004 #x00000000)
;; L2[16..31]: 64 KiB Large (type 1), PA 00030000h, non-uniform AP: s0=11, s1=10, s2=01, s3=00.
(dotimes (i 16)
  (arm-bus-write32 (+ #x00014040 (* i 4)) #x000301B1))
(setf (aref (arm-cp15 *starlet*) +cp15-ttbr0+) #x00010000
      (aref (arm-cp15 *starlet*) +cp15-dacr+) #x00000001 ; domain 0 = client
      (aref (arm-cp15 *starlet*) +cp15-control+) #x2001) ; V=1, M=1, S=0, R=0
(starlet-tlb-flush)
(let* ((ext-pw (starlet-mmu-translate-access *starlet* *starlet-sram* #x00000C00 0 1))
       (tlb-ev (aref *starlet-tlb-valid* 0))
       (tlb-ef (aref *starlet-tlb-flags* 0)))
  (setf (arm-cpsr *starlet*) #x10) ; User mode
  (let* ((ext-ur (starlet-mmu-translate-access *starlet* *starlet-sram* #x00000C00 0 0))
         (ext-uw (starlet-mmu-translate-access *starlet* *starlet-sram* #x00000C00 0 1))
         (ext-fsr (aref (arm-cp15 *starlet*) +cp15-dfsr+))
         (pt0-ur (starlet-mmu-translate-access *starlet* *starlet-sram* #x00001004 0 0))
         (pt0-fsr (aref (arm-cp15 *starlet*) +cp15-dfsr+))
         (lg-s0w (starlet-mmu-translate-access *starlet* *starlet-sram* #x00010000 0 1))
         (lg-s1r (starlet-mmu-translate-access *starlet* *starlet-sram* #x00014000 0 0))
         (lg-s1w (starlet-mmu-translate-access *starlet* *starlet-sram* #x00014000 0 1))
         (lg-s2r (starlet-mmu-translate-access *starlet* *starlet-sram* #x00018000 0 0))
         (lg-s3r (starlet-mmu-translate-access *starlet* *starlet-sram* #x0001C000 0 0)))
    (setf (arm-cpsr *starlet*) #xD3) ; Supervisor mode
    (let ((lg-s2pw (starlet-mmu-translate-access *starlet* *starlet-sram* #x00018000 0 1))
          (lg-s3pr (starlet-mmu-translate-access *starlet* *starlet-sram* #x0001C000 0 0))
          (tlb-l0 (aref *starlet-tlb-valid* 16))
          (tlb-l1 (aref *starlet-tlb-valid* 20)))
      (format t "mmu-ext-lg: ext ~8,'0X/~8,'0X/~D/~2,'0X/~D/~2,'0X pt0 ~D/~2,'0X lg ~8,'0X/~8,'0X/~D/~D/~D/~8,'0X/~D tlb ~D/~D flt ~D~%"
              ext-pw ext-ur ext-uw ext-fsr tlb-ev tlb-ef
              pt0-ur pt0-fsr
              lg-s0w lg-s1r lg-s1w lg-s2r lg-s3r lg-s2pw lg-s3pr
              tlb-l0 tlb-l1 *starlet-mmu-faults*))))

;; 2. Hollywood 93C56 SEEPROM (HW_GPIO_OUT 0D8000E0h): CS deassertion mid-command
;;    abort, op=0 sub=1/2 no-op preserves EWEN, MSB-first write asserts MISO=1 ready,
;;    and EWDS lockout vs EWEN erase.
;; UNVERIFIED against live Hollywood 93C56 SEEPROM hardware.
(defun seeprom-bit (b)
  (let ((mosi (if (/= b 0) sys.gc::+hw-gpio-eep-mosi+ 0)))
    (sys.gc::hw-write32 #xE0 (logior sys.gc::+hw-gpio-eep-cs+ mosi))
    (sys.gc::hw-write32 #xE0 (logior sys.gc::+hw-gpio-eep-cs+ sys.gc::+hw-gpio-eep-clk+ mosi))))

(defun seeprom-send-bits (val nbits)
  (dotimes (i nbits)
    (seeprom-bit (logand (ash val (- (- nbits 1 i))) 1))))

(defun seeprom-cs-low ()
  (sys.gc::hw-write32 #xE0 0))

(gc-reset)
(sys.gc::hw-set-seeprom-word 5 #x1234)
;; Partial 5-bit command aborted by CS=0.
(seeprom-cs-low)
(seeprom-send-bits #b10100 5)
(seeprom-cs-low)
(let ((ab-st sys.gc::*hw-seeprom-state*)
      (ab-bi sys.gc::*hw-seeprom-bits*)
      (ab-cm sys.gc::*hw-seeprom-cmd*)
      (ab-w5 (sys.gc::hw-get-seeprom-word 5)))
  ;; EWEN (1 00 1100000), then op=0 sub=1 and sub=2 no-ops.
  (seeprom-send-bits #b1001100000 10) (seeprom-cs-low)
  (seeprom-send-bits #b1000100000 10) (seeprom-cs-low)
  (seeprom-send-bits #b1001000000 10) (seeprom-cs-low)
  (let ((ewen-noop sys.gc::*hw-seeprom-ewen*))
    ;; WRITE word 5 = A5C3h (1 01 0000101 + 16 bits MSB-first).
    (seeprom-send-bits #b1010000101 10)
    (seeprom-send-bits #xA5C3 16)
    (let ((wr-miso sys.gc::*hw-seeprom-miso*)
          (wr-w5 (sys.gc::hw-get-seeprom-word 5)))
      (seeprom-cs-low)
      ;; EWDS (1 00 0000000), then locked ERASE word 5 (1 11 0000101).
      (seeprom-send-bits #b1000000000 10) (seeprom-cs-low)
      (seeprom-send-bits #b1110000101 10) (seeprom-cs-low)
      (let ((lk-w5 (sys.gc::hw-get-seeprom-word 5)))
        ;; EWEN, then unlocked ERASE word 5 -> FFFFh.
        (seeprom-send-bits #b1001100000 10) (seeprom-cs-low)
        (seeprom-send-bits #b1110000101 10) (seeprom-cs-low)
        (format t "seeprom-edge: abort ~D/~D/~D/~4,'0X noop ~D wr ~4,'0X/~D lk ~4,'0X er ~4,'0X~%"
                ab-st ab-bi ab-cm ab-w5 ewen-noop wr-w5 wr-miso lk-w5
                (sys.gc::hw-get-seeprom-word 5))))))

;; 3. Hollywood NAND Flash (0D810000h): Read ID len/RD guards, Read Status (E0h),
;;    Page Program flash bit-ANDing (data + spare), Page Read with ECCBUF, Block
;;    Erase to FFh, and dual-CPU +HW-IRQ-NAND+ (bit 1) assertion.
;; UNVERIFIED against live Hollywood NAND hardware.
(gc-reset)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(let ((db #x10030000)
      (eb #x10031000))
  (dotimes (i 2112) (sys.gc::mem-write 8 (+ db i) 0))
  (dotimes (i 64)   (sys.gc::mem-write 8 (+ eb i) 0))
  (sys.gc::hw-write32 #x10010 db)
  (sys.gc::hw-write32 #x10014 eb)
  (sys.gc::hw-write32 #x10000 #x90900003) ; Read ID len=3 -> skipped
  (let ((id0 (sys.gc::mem-read 8 db)))
    (sys.gc::hw-write32 #x10000 #x80900004) ; Read ID RD=0 -> skipped
    (let ((id1 (sys.gc::mem-read 8 db)))
      (sys.gc::hw-write32 #x10000 #x90900004) ; Read ID valid -> ECDC1095h
      (let ((id2 (sys.gc::mem-read 32 db)))
        (sys.gc::hw-write32 #x10000 #x80700001) ; Read Status -> E0h
        (let ((st (sys.gc::mem-read 8 db)))
          ;; Erase all, then program page 3 twice to verify flash bit-ANDing.
          (sys.gc::hw-write32 #x10000 #x80600000)
          (sys.gc::hw-write32 #x10000 #x80D00000)
          (sys.gc::hw-write32 #x1000C 3)
          (sys.gc::mem-write 8 db #x5A)
          (sys.gc::mem-write 8 (+ db 1) #xF0)
          (sys.gc::mem-write 8 (+ db 2048) #xCC)
          (sys.gc::hw-write32 #x10000 #x80800000)
          (sys.gc::hw-write32 #x10000 #x88100804)
          (sys.gc::mem-write 8 db #x3C)
          (sys.gc::mem-write 8 (+ db 1) #x0F)
          (sys.gc::mem-write 8 (+ db 2048) #x66)
          (sys.gc::hw-write32 #x10000 #x80800000)
          (sys.gc::hw-write32 #x10000 #x88100804)
          ;; Zero buffers and read back with ECC=1 + IRQ=1 (bit 30).
          (sys.gc::mem-write 8 db 0)
          (sys.gc::mem-write 8 (+ db 1) 0)
          (sys.gc::mem-write 8 (+ db 2048) 0)
          (sys.gc::mem-write 8 eb 0)
          (sys.gc::hw-write32 #x10000 #xF0300804)
          (let ((a0 (sys.gc::mem-read 8 db))
                (a1 (sys.gc::mem-read 8 (+ db 1)))
                (sp (sys.gc::mem-read 8 (+ db 2048)))
                (ec (sys.gc::mem-read 8 eb))
                (piq (ldb (byte 1 1) sys.gc::*hw-ppc-irq-flag*))
                (aiq (ldb (byte 1 1) sys.gc::*hw-arm-irq-flag*)))
            (sys.gc::hw-write32 #x10000 #x80D00000) ; Erase back to FFh
            (sys.gc::hw-write32 #x10000 #xB0300804)
            (format t "nand-edge: id ~D/~D/~8,'0X st ~2,'0X and ~2,'0X/~2,'0X/~2,'0X/~2,'0X irq ~D/~D er ~2,'0X/~2,'0X~%"
                    id0 id1 id2 st a0 a1 sp ec piq aiq
                    (sys.gc::mem-read 8 db) (sys.gc::mem-read 8 eb))))))))

;; 4. DI (0C006000h): DIMAR/DILENGTH masks, DICFG RO, invalid sub-cmd + E0h/E2h,
;;    ABh Seek bounds, A8h sub-40h header DMA, level-sensitive PI +INT-DI+ reassertion,
;;    DISR.BRK, and out-of-range >= 28h accounting.
;; UNVERIFIED against live Hollywood/GC DI hardware.
(gc-reset)
(let ((img (make-array #x1000 :element-type '(unsigned-byte 8) :initial-element 0)))
  (dotimes (i #x1000)
    (setf (aref img i) (logand (+ i #x10) #xFF)))
  (ref-host-file-put "starlet_batch44.gcm" img)
  (setq *ref-host-args* '("starlet_batch44.gcm")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x1000))
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C006014 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C006018 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C006024 #xDEAD)
(let ((mmask (sys.gc::gc-read32 #x0C006014))
      (lmask (sys.gc::gc-read32 #x0C006018))
      (cfg   (sys.gc::gc-read32 #x0C006024)))
  (sys.gc::gc-write32 #x0C006000 #x2A) ; enable DE/TC/BRK masks
  ;; A8h invalid sub-cmd (01h) -> DEINT + error 052400h.
  (sys.gc::gc-write32 #x0C006008 #xA8000001)
  (sys.gc::gc-write32 #x0C00601C #x01)
  (let ((sr-bad (sys.gc::gc-read32 #x0C006000)))
    ;; E0h REQUEST_ERROR reads 052400h into DIIMMBUF and clears error.
    (sys.gc::gc-write32 #x0C006000 #x2E) ; W1C DEINT
    (sys.gc::gc-write32 #x0C006008 #xE0000000)
    (sys.gc::gc-write32 #x0C00601C #x01)
    (let ((err-e0 (sys.gc::gc-read32 #x0C006020)))
      ;; E2h clears DIIMMBUF.
      (sys.gc::gc-write32 #x0C006000 #x3A) ; W1C TCINT
      (sys.gc::gc-write32 #x0C006008 #xE2000000)
      (sys.gc::gc-write32 #x0C00601C #x01)
      (let ((err-e2 (sys.gc::gc-read32 #x0C006020)))
        ;; ABh Seek out-of-range (offset 4000h > 1000h) -> DEINT.
        (sys.gc::gc-write32 #x0C006000 #x3A)
        (sys.gc::gc-write32 #x0C006008 #xAB000000)
        (sys.gc::gc-write32 #x0C00600C #x1000)
        (sys.gc::gc-write32 #x0C00601C #x01)
        (let ((sr-sk (sys.gc::gc-read32 #x0C006000)))
          ;; A8h sub-40h header DMA (20h bytes into 10032000h).
          (sys.gc::gc-write32 #x0C006000 #x2E)
          (sys.gc::gc-write32 #x0C006014 #x10032000)
          (sys.gc::gc-write32 #x0C006018 #x20)
          (sys.gc::gc-write32 #x0C006008 #xA8000040)
          (sys.gc::gc-write32 #x0C00601C #x03)
          (let ((hdr0 (sys.gc::mem-read 32 #x10032000))
                (mar1 (sys.gc::gc-read32 #x0C006014))
                (len1 (sys.gc::gc-read32 #x0C006018))
                (pi-on (ldb (byte 1 2) (sys.gc::gc-read32 #x0C003000))))
            ;; Level-sensitive PI +INT-DI+ reassertion on PI INTSR W1C.
            (sys.gc::gc-write32 #x0C003000 sys.gc::+int-di+)
            (let ((pi-re (ldb (byte 1 2) (sys.gc::gc-read32 #x0C003000))))
              (sys.gc::gc-write32 #x0C006000 #x3A) ; W1C TCINT
              (let ((pi-off (ldb (byte 1 2) (sys.gc::gc-read32 #x0C003000))))
                ;; DISR.BRK sets BRKINT (bit 6) and asserts PI +INT-DI+.
                (sys.gc::gc-write32 #x0C006000 #x2B)
                (let ((sr-brk (sys.gc::gc-read32 #x0C006000))
                      (pi-brk (ldb (byte 1 2) (sys.gc::gc-read32 #x0C003000)))
                      (u0 sys.gc::*io-unknown-count*))
                  (sys.gc::gc-write32 #x0C006000 #x6A) ; W1C BRKINT
                  (sys.gc::gc-read32 #x0C006028)
                  (format t "di-edge: mask ~8,'0X/~8,'0X cfg ~D sr ~2,'0X/~2,'0X/~2,'0X err ~6,'0X/~D hdr ~8,'0X mar ~8,'0X/~D pi ~D/~D/~D/~D du ~D~%"
                          mmask lmask cfg sr-bad sr-sk sr-brk err-e0 err-e2 hdr0 mar1 len1
                          pi-on pi-re pi-off pi-brk
                          (- sys.gc::*io-unknown-count* u0)))))))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
