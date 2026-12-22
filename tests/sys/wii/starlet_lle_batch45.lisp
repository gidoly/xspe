;;;; starlet_lle_batch45.lisp - Wii LLE Batch 45: Starlet ARM926EJ-S CP15 TLB
;;;; invalidation by MVA (1 MiB section / 64 KiB large / 4 KiB small) and
;;;; FCSE PID retention, boot0 ROM overlay & HW_BOOT0 sticky bit 12 with
;;;; HW_SRNPROT high SRAM mirror, Hollywood HW_AES raw DMA copy & HW_SHA
;;;; execute context isolation, and symmetric LLE IPC doorbell.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. Starlet ARM926EJ-S CP15 TLB invalidation by MVA (c8, c5/c6/c7, 1),
;;    FCSE PID write retention (c13, c0, 0), and full TLB flush (c8, c7, 0).
;;    Page tables are little-endian (arm-bus-write32).
;; UNVERIFIED against live Starlet/ARM926EJ-S MMU hardware.
(sys.gc::hw-write32 #x18C #x1000) ; disable boot0 ROM overlay
(dotimes (i 64)  (arm-bus-write32 (+ #x00010000 (* i 4)) 0))
(dotimes (i 128) (arm-bus-write32 (+ #x00014000 (* i 4)) 0))
;; L1[0] -> Coarse L2 at 00014000h; L1[1] -> 1 MiB Section 00100000h; L1[2] -> 1 MiB Section 00200000h.
(arm-bus-write32 #x00010000 #x00014001)
(arm-bus-write32 #x00010004 #x00100C02)
(arm-bus-write32 #x00010008 #x00200C02)
;; L2[32..47]: 64 KiB Large page at 00020000h (uniform AP=11).
;; L2[48..63]: 64 KiB Large page at 00030000h (uniform AP=11).
(dotimes (i 16)
  (arm-bus-write32 (+ #x00014080 (* i 4)) #x00020FF1)
  (arm-bus-write32 (+ #x000140C0 (* i 4)) #x00030FF1))
;; L2[64]: 4 KiB Small page at 00040000h; L2[65]: 4 KiB Small page at 00041000h (uniform AP=11).
(arm-bus-write32 #x00014100 #x00040FF2)
(arm-bus-write32 #x00014104 #x00041FF2)
(setf (arm-cpsr *starlet*) #xD3
      (aref (arm-cp15 *starlet*) +cp15-ttbr0+) #x00010000
      (aref (arm-cp15 *starlet*) +cp15-dacr+) #x00000001 ; domain 0 = client
      (aref (arm-cp15 *starlet*) +cp15-control+) #x2001) ; V=1, M=1, S=0, R=0
(starlet-tlb-flush)
;; Populate 6 distinct TLB slots: 5 (sec1), 6 (sec2), 35 (lg2), 48 (lg3), 0 (sm40), 1 (sm41).
(let ((pa-s1 (starlet-mmu-translate-access *starlet* *starlet-sram* #x00105000 0 0))
      (pa-s2 (starlet-mmu-translate-access *starlet* *starlet-sram* #x00206000 0 0))
      (pa-l2 (starlet-mmu-translate-access *starlet* *starlet-sram* #x00023000 0 0))
      (pa-l3 (starlet-mmu-translate-access *starlet* *starlet-sram* #x00030000 0 0))
      (pa-p0 (starlet-mmu-translate-access *starlet* *starlet-sram* #x00040000 0 0))
      (pa-p1 (starlet-mmu-translate-access *starlet* *starlet-sram* #x00041000 0 0)))
  (let ((f-all (list (aref *starlet-tlb-flags* 5)
                     (aref *starlet-tlb-flags* 35)
                     (aref *starlet-tlb-flags* 0))))
    ;; FCSE PID write (c13, c0, 0) must not flush MVA-tagged TLB entries.
    (arm-cp15-written *starlet* #x0D00 #x02000000)
    (let ((fcse-kept (+ (aref *starlet-tlb-valid* 5)
                        (aref *starlet-tlb-valid* 6)
                        (aref *starlet-tlb-valid* 35)
                        (aref *starlet-tlb-valid* 48)
                        (aref *starlet-tlb-valid* 0)
                        (aref *starlet-tlb-valid* 1))))
      ;; Invalidate 1 MiB section by MVA at a different offset inside 00100000h.
      (arm-cp15-written *starlet* #x0871 #x001F0000)
      (let ((s1-v (aref *starlet-tlb-valid* 5))
            (s2-v (aref *starlet-tlb-valid* 6)))
        ;; Invalidate 64 KiB large page by MVA at a different offset inside 00020000h.
        (arm-cp15-written *starlet* #x0861 #x0002F000)
        (let ((l2-v (aref *starlet-tlb-valid* 35))
              (l3-v (aref *starlet-tlb-valid* 48)))
          ;; Invalidate 4 KiB small page by MVA inside 00040000h.
          (arm-cp15-written *starlet* #x0851 #x00040123)
          (let ((p0-v (aref *starlet-tlb-valid* 0))
                (p1-v (aref *starlet-tlb-valid* 1)))
            ;; Full TLB invalidate (c8, c7, 0) clears remaining entries.
            (arm-cp15-written *starlet* #x0870 0)
            (let ((rem (+ (aref *starlet-tlb-valid* 6)
                          (aref *starlet-tlb-valid* 48)
                          (aref *starlet-tlb-valid* 1))))
              (format t "tlb-mva: pa ~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X fl ~2,'0X/~2,'0X/~2,'0X fcse ~D sec ~D/~D lg ~D/~D sm ~D/~D rem ~D~%"
                      pa-s1 pa-s2 pa-l2 pa-l3 pa-p0 pa-p1
                      (first f-all) (second f-all) (third f-all)
                      fcse-kept s1-v s2-v l2-v l3-v p0-v p1-v rem))))))))

;; 2. boot0 ROM overlay (FFFF0000h-FFFF0FFFh), HW_BOOT0 sticky bit 12,
;;    and HW_SRNPROT bit 5 high SRAM mirror selection.
;; UNVERIFIED against live Hollywood boot0/SRAM mirror hardware.
(gc-reset)
(starlet-reset)
(starlet-boot0-write32 0 #xDEADBEEF)
(let ((act0 (starlet-boot0-active-p))
      (rom0 (arm-bus-read32 #xFFFF0000)))
  (arm-bus-write32 #xFFFF0000 #x12345678) ; must be ignored while boot0 ROM is active
  (let ((rom1 (arm-bus-read32 #xFFFF0000)))
    (sys.gc::hw-write32 #x18C #x1000) ; disable boot0 overlay
    (let ((act1 (starlet-boot0-active-p)))
      (sys.gc::hw-write32 #x18C 0) ; bit 12 must stay sticky-1
      (let ((boot0-reg sys.gc::*hw-boot0*))
        ;; With HW_SRNPROT bit 5 clear, FFFF0000h mirrors 0D410000h.
        (sys.gc::hw-write32 #x060 0)
        (arm-bus-write32 #xFFFF0000 #xCAFEBABE)
        (let ((hi-sram (arm-bus-read32 #x0D410000))
              (lo-sram (arm-bus-read32 #x0D400000)))
          ;; With HW_SRNPROT bit 5 set, FFFF0000h mirrors 0D400000h.
          (sys.gc::hw-write32 #x060 #x20)
          (arm-bus-write32 #x0D400000 #x55AA1122)
          (let ((mir-lo (arm-bus-read32 #xFFFF0000)))
            (format t "boot0-mir: act ~D/~D rom ~8,'0X/~8,'0X reg ~4,'0X hi ~8,'0X lo ~8,'0X mir ~8,'0X~%"
                    act0 act1 rom0 rom1 boot0-reg hi-sram lo-sram mir-lo)))))))

;; 3. Hollywood HW_AES raw DMA copy mode (bit 28 = 0) into Starlet SRAM and
;;    HW_SHA execute context isolation & pointer advance.
;; UNVERIFIED against live Hollywood AES/SHA DMA hardware.
(gc-reset)
(starlet-reset)
(sys.gc::hw-write32 #x034 #xFFFFFFFF)
(sys.gc::hw-write32 #x03C #xFFFFFFFF)
(let ((src #x10034000)
      (dst #x0D402000)
      (sha-src #x10035000))
  (dotimes (i 32)
    (sys.gc::mem-write 8 (+ src i) (logand (+ #xA0 i) #xFF))
    (starlet-sram-write8 (+ #x2000 i) 0))
  (sys.gc::hw-write32 #x20004 src)
  (sys.gc::hw-write32 #x20008 dst)
  (sys.gc::hw-write32 #x20000 #x80000001) ; EXEC=1, IRQ=0, AES=0, 2 blocks (32B)
  (let ((b0 (starlet-sram-read8 #x2000))
        (b31 (starlet-sram-read8 (+ #x2000 31)))
        (asrc sys.gc::*hw-aes-src*)
        (adst sys.gc::*hw-aes-dst*)
        (api0 (ldb (byte 1 2) sys.gc::*hw-ppc-irq-flag*))
        (aai0 (ldb (byte 1 2) sys.gc::*hw-arm-irq-flag*)))
    (sys.gc::hw-write32 #x20000 #xC0000000) ; EXEC=1, IRQ=1, AES=0, 1 block (16B)
    (let ((actl sys.gc::*hw-aes-ctrl*)
          (api1 (ldb (byte 1 2) sys.gc::*hw-ppc-irq-flag*))
          (aai1 (ldb (byte 1 2) sys.gc::*hw-arm-irq-flag*)))
      (dotimes (i 64) (sys.gc::mem-write 8 (+ sha-src i) 0))
      (setf (aref sys.gc::*ios-sha-h* 0) #x11223344
            (aref sys.gc::*hw-sha-h* 0)  #x67452301
            (aref sys.gc::*hw-sha-h* 1)  #xEFCDAB89
            (aref sys.gc::*hw-sha-h* 2)  #x98BADCFE
            (aref sys.gc::*hw-sha-h* 3)  #x10325476
            (aref sys.gc::*hw-sha-h* 4)  #xC3D2E1F0)
      (sys.gc::hw-write32 #x30004 sha-src)
      (sys.gc::hw-write32 #x30000 #xC0000000) ; EXEC=1, IRQ=1, 1 block (64B)
      (format t "aes-sha: dma ~2,'0X/~2,'0X ptr ~8,'0X/~8,'0X irq ~D/~D/~D/~D ctl ~8,'0X sha ~8,'0X/~D/~8,'0X/~D/~D~%"
              b0 b31 asrc adst api0 aai0 api1 aai1 actl
              sys.gc::*hw-sha-src*
              (if (/= (aref sys.gc::*hw-sha-h* 0) #x67452301) 1 0)
              (aref sys.gc::*ios-sha-h* 0)
              (ldb (byte 1 3) sys.gc::*hw-ppc-irq-flag*)
              (ldb (byte 1 3) sys.gc::*hw-arm-irq-flag*)))))

;; 4. Symmetric dual-CPU LLE IPC doorbell (HW_IPC_PPCCTRL 004h / HW_IPC_ARMCTRL 00Ch).
;; UNVERIFIED against live Hollywood IPC hardware.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80003C sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80000C #x30) ; ARM enables IY1/IY2
(sys.gc::hw-write32 #x004 #x31)        ; PPC enables IY1/IY2, sets X1
(starlet-update-irqs)
(let ((af1 (ldb (byte 1 30) sys.gc::*hw-arm-irq-flag*))
      (al1 (arm-irq-line *starlet*))
      (ac1 sys.gc::*ipc-armctrl*)
      (pc1 sys.gc::*ipc-ppcctrl*))
  (starlet-mmio-write32 #x0D80000C #x35) ; ARM W1C X1, W1S Y1, keeps IY1/IY2
  (let ((ac2 sys.gc::*ipc-armctrl*)
        (pf1 (ldb (byte 1 30) sys.gc::*hw-ppc-irq-flag*)))
    (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-ipc+)
    (let ((af2 (ldb (byte 1 30) sys.gc::*hw-arm-irq-flag*))
          (al2 (arm-irq-line *starlet*)))
      (sys.gc::hw-write32 #x004 #x34) ; PPC W1C Y1, keeps IY1/IY2
      (sys.gc::hw-write32 #x030 sys.gc::+hw-irq-ipc+)
      (format t "ipc-lle: arm ~D/~D/~2,'0X/~2,'0X ack ~2,'0X/~D clr ~D/~D/~D~%"
              af1 al1 ac1 pc1 ac2 pf1 af2 al2
              (ldb (byte 1 30) sys.gc::*hw-ppc-irq-flag*)))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
