;;;; starlet_lle_batch53.lisp - Wii LLE Batch 53: 93C56 SEEPROM ERAL & write-protect,
;;;; Hollywood NAND Read ID/Status/bit-AND program/ECC spare DMA/erase IRQ,
;;;; /dev/usb/kbd ioctl bounds guards & ring FIFO wrap, and Starlet MMU Fine L2
;;;; 1 KiB Tiny page + FCSE PID + SCTLR.A alignment fault + TLB MVA invalidation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun b53-eep-bit (b)
  (let ((mosi (if (/= b 0) sys.gc::+hw-gpio-eep-mosi+ 0)))
    (sys.gc::hw-write32 #x0E0 (logior sys.gc::+hw-gpio-eep-cs+ mosi))
    (sys.gc::hw-write32 #x0E0 (logior sys.gc::+hw-gpio-eep-cs+
                                      sys.gc::+hw-gpio-eep-clk+
                                      mosi))))

(defun b53-eep-cmd (op addr)
  (b53-eep-bit 1)
  (b53-eep-bit (logand (ash op -1) 1))
  (b53-eep-bit (logand op 1))
  (dotimes (i 7)
    (b53-eep-bit (logand (ash addr (- i 6)) 1))))

(defun b53-eep-write-word (addr val)
  (b53-eep-cmd 1 addr)
  (dotimes (i 16)
    (b53-eep-bit (logand (ash val (- i 15)) 1)))
  (sys.gc::hw-write32 #x0E0 0))

(defun b53-eep-read-word (addr)
  (b53-eep-cmd 2 addr)
  (let ((val 0))
    (dotimes (i 16)
      (b53-eep-bit 0)
      (let ((miso (if (/= (logand (sys.gc::hw-read32 #x0E8) sys.gc::+hw-gpio-eep-miso+) 0)
                      1
                      0)))
        (setq val (logior (ash val 1) miso))))
    (sys.gc::hw-write32 #x0E0 0)
    val))

;; 1. 93C56 SEEPROM bit-bang EWDS/EWEN/WRITE/READ/ERASE/ERAL write-protect lifecycle.
;; UNVERIFIED against live Hollywood GPIO/93C56 timing.
(gc-reset)
(starlet-reset)
(sys.gc::hw-write32 #x0E4 (logior sys.gc::+hw-gpio-eep-cs+
                                  sys.gc::+hw-gpio-eep-clk+
                                  sys.gc::+hw-gpio-eep-mosi+))
(b53-eep-write-word 3 #x1111)
(let ((wp-wr (sys.gc::hw-get-seeprom-word 3)))
  ;; EWEN
  (b53-eep-cmd 0 #x60)
  (sys.gc::hw-write32 #x0E0 0)
  (b53-eep-write-word 3 #x1234)
  (b53-eep-write-word 7 #xABCD)
  (let ((rd3 (b53-eep-read-word 3)))
    ;; ERASE slot 3
    (b53-eep-cmd 3 3)
    (sys.gc::hw-write32 #x0E0 0)
    (let ((er3 (sys.gc::hw-get-seeprom-word 3)))
      ;; EWDS then ERAL (must not erase slot 7)
      (b53-eep-cmd 0 #x00)
      (sys.gc::hw-write32 #x0E0 0)
      (b53-eep-cmd 0 #x40)
      (sys.gc::hw-write32 #x0E0 0)
      (let ((wp7 (sys.gc::hw-get-seeprom-word 7)))
        ;; EWEN then ERAL (erases all words to FFFFh)
        (b53-eep-cmd 0 #x60)
        (sys.gc::hw-write32 #x0E0 0)
        (b53-eep-cmd 0 #x40)
        (sys.gc::hw-write32 #x0E0 0)
        (let ((ea7 (sys.gc::hw-get-seeprom-word 7))
              (ea0 (sys.gc::hw-get-seeprom-word 0))
              (oob (sys.gc::hw-get-seeprom-word 128)))
          (format t "seeprom: wp ~X rd ~X er ~X wp7 ~X ea ~X/~X oob ~X~%"
                  wp-wr rd3 er3 wp7 ea7 ea0 oob))))))

;; 2. Hollywood NAND Read ID, Read Status, bit-AND Page Program, ECC spare DMA, IRQ W1C, and Erase.
;; UNVERIFIED against live Hollywood NAND controller flags.
(gc-reset)
(starlet-reset)
(let ((dbuf #x10020000)
      (ebuf #x10021000))
  (sys.gc::hw-write32 #x10010 dbuf)
  (sys.gc::hw-write32 #x10014 ebuf)
  (sys.gc::hw-write32 #x1000C 5)
  ;; Read ID (#x90)
  (sys.gc::hw-write32 #x10000 #x90900004)
  (let ((id0 (sys.gc::gc-read32 dbuf)))
    ;; Read Status (#x70)
    (sys.gc::hw-write32 #x10000 #x80700001)
    (let ((sts (sys.gc::gc-read8 dbuf)))
      ;; Erase block (#xD0) so page 5 starts at FFh
      (sys.gc::hw-write32 #x10000 #x80D00000)
      ;; Program page 5 with 2048 bytes AAh + 4 spare bytes 5Ah..5Dh
      (dotimes (i 2048)
        (sys.gc::gc-write8 (+ dbuf i) #xAA))
      (sys.gc::gc-write8 (+ dbuf 2048) #x5A)
      (sys.gc::gc-write8 (+ dbuf 2049) #x5B)
      (sys.gc::gc-write8 (+ dbuf 2050) #x5C)
      (sys.gc::gc-write8 (+ dbuf 2051) #x5D)
      (sys.gc::hw-write32 #x10000 #x88100804)
      ;; Re-program byte 0 with CCh without erase -> bit-AND 88h
      (sys.gc::gc-write8 dbuf #xCC)
      (sys.gc::hw-write32 #x10000 #x88100001)
      ;; Read page 5 with ECC=1 and IRQ=1, len=2048
      (dotimes (i 2052)
        (sys.gc::gc-write8 (+ dbuf i) 0))
      (dotimes (i 64)
        (sys.gc::gc-write8 (+ ebuf i) 0))
      (sys.gc::hw-write32 #x10000 #xF0300800)
      (let* ((d0   (sys.gc::gc-read8 dbuf))
             (d1   (sys.gc::gc-read8 (+ dbuf 1)))
             (e0   (sys.gc::gc-read8 ebuf))
             (e3   (sys.gc::gc-read8 (+ ebuf 3)))
             (irq1 (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-nand+)))
        (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-nand+)
        (let ((irq2 (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-nand+)))
          ;; Erase block and re-read page 5 data+spare -> FFh
          (sys.gc::hw-write32 #x10000 #x80D00000)
          (sys.gc::hw-write32 #x10000 #x90300804)
          (let ((er-d0 (sys.gc::gc-read8 dbuf))
                (er-e0 (sys.gc::gc-read8 (+ dbuf 2048))))
            (format t "nand-ll: id ~X sts ~X and ~X/~X ecc ~X/~X irq ~D/~D er ~X/~X~%"
                    id0 sts d0 d1 e0 e3 irq1 irq2 er-d0 er-e0)))))))

;; 3. /dev/usb/kbd ioctl bounds guards and 16-slot ring buffer FIFO overflow/drain.
;; UNVERIFIED against live IOS /dev/usb/kbd error codes.
(gc-reset)
(starlet-reset)
(let ((inbuf  #x10022000)
      (outbuf #x10022020))
  (let* ((bad-set (sys.gc::ios-kbd-ioctl #x00 #xFFFFFFFC 8 0 0))
         (bad-get (sys.gc::ios-kbd-ioctl #x01 0 0 #xFFFFFFFC 8)))
    (sys.gc::gc-write8 inbuf #x05)
    (let* ((r-set (sys.gc::ios-kbd-ioctl #x00 inbuf 1 0 0))
           (r-get (sys.gc::ios-kbd-ioctl #x01 0 0 outbuf 1))
           (led   (sys.gc::gc-read8 outbuf))
           (rb0   (sys.gc::ios-kbd-read 0 16))
           (rbw   (sys.gc::ios-kbd-read #xFFFFFFFC 16))
           (rbs   (sys.gc::ios-kbd-read outbuf 8))
           (acc   0)
           (ok    0))
      (dotimes (i 18)
        (setq acc (+ acc (sys.gc::ios-kbd-push-event 2 i (+ #x10 i) 0))))
      (let* ((r0 (sys.gc::ios-kbd-read outbuf 16))
             (m0 (sys.gc::gc-read8 (+ outbuf 8)))
             (k0 (sys.gc::gc-read8 (+ outbuf 10))))
        (dotimes (k 15)
          (let ((idx (+ k 1)))
            (when (and (= (sys.gc::ios-kbd-read outbuf 16) 16)
                       (= (sys.gc::gc-read8 (+ outbuf 8)) idx)
                       (= (sys.gc::gc-read8 (+ outbuf 10)) (+ #x10 idx)))
              (setq ok (+ ok 1)))))
        (let ((re (sys.gc::ios-kbd-read outbuf 16))
              (mz (sys.gc::gc-read8 (+ outbuf 8))))
          (format t "kbd: bad ~X/~X led ~D/~D/~D rbad ~X/~X/~X q ~D/~D/~D/~X/~D/~D/~D~%"
                  bad-set bad-get r-set r-get led rb0 rbw rbs acc r0 m0 k0 ok re mz))))))

;; 4. Starlet MMU Fine L2 1 KiB Tiny page, FCSE PID, SCTLR.A alignment fault, and TLB MVA invalidation.
;; UNVERIFIED against live Starlet ARM926EJ-S MMU.
(gc-reset)
(starlet-reset)
(let ((l1 #x10004000)
      (l2 #x10008000))
  ;; L1[0x21] -> Fine L2 table (type 3, domain 0) for MVA 02100000h (FCSE PID=1, VA 00100000h)
  (arm-bus-write32 (+ l1 (* #x21 4)) (logior l2 3))
  ;; Fine L2[0] -> 1 KiB Tiny page at 10023000h, AP=1 (priv RW, user none), type 3
  (arm-bus-write32 l2 (logior #x10023000 #x13))
  (starlet-phys-write32 #x10023010 #xCAFEBABE)
  (setf (aref (arm-cp15 *starlet*) +cp15-ttbr0+) l1
        (aref (arm-cp15 *starlet*) +cp15-dacr+) 1
        (aref (arm-cp15 *starlet*) +cp15-fcse+) #x02000000
        (aref (arm-cp15 *starlet*) +cp15-control+) #x2003
        (arm-exc *starlet*) 0)
  (starlet-tlb-flush)
  (let* ((v-tiny (starlet-read32 #x00100010))
         (tlb-v  (aref *starlet-tlb-valid* (logand (ash #x02100000 -12) 63)))
         (hi-mva (starlet-mmu-mva *starlet* #x10023010)))
    ;; User-mode read -> Page Permission Fault (DFSR=0Fh) at MVA 02100010h
    (setf (arm-cpsr *starlet*) #x10
          (arm-exc *starlet*) 0)
    (starlet-read32 #x00100010)
    (let ((dfsr-u (aref (arm-cp15 *starlet*) +cp15-dfsr+))
          (far-u  (aref (arm-cp15 *starlet*) +cp15-far+)))
      ;; Back to SVC mode, unaligned read -> Alignment Fault (DFSR=01h) at MVA 02100012h
      (setf (arm-cpsr *starlet*) #x13
            (arm-exc *starlet*) 0)
      (starlet-read32 #x00100012)
      (let ((dfsr-a (aref (arm-cp15 *starlet*) +cp15-dfsr+))
            (far-a  (aref (arm-cp15 *starlet*) +cp15-far+))
            (idx    (logand (ash #x02100000 -12) 63)))
        ;; Verify CP15 c8,c7,1 invalidates matching MVA-tagged TLB entry
        (setf (aref *starlet-tlb-valid* idx) 1
              (aref *starlet-tlb-flags* idx) #x1F
              (aref *starlet-tlb-vpage* idx) (ash #x02100000 -12))
        (arm-cp15-written *starlet* #x0871 #x02100000)
        (let ((inv-mva (aref *starlet-tlb-valid* idx)))
          (format t "mmu-ext: tiny ~X/~D hi ~X usr ~X/~X aln ~X/~X inv ~D~%"
                  v-tiny tlb-v hi-mva dfsr-u far-u dfsr-a far-a inv-mva))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
