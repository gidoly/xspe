;;;; cp_fifo.lisp - Shared GC/Wii GX CP FIFO registers, watermark/ptr lo/hi MMIO, and overflow/underflow PI IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(gc-reset)

;; Clear initial PI_INTSR (+int-vi+); +rsw-up+ (bit 16) stays asserted
(gc-write32 #x0C003000 #xFFFFFFFF)
(format t "init: cp-sr=~4,'0X cp-cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000)
        (gc-read16 #x0C000002)
        (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; 16-bit lo/hi MMIO read/write for CP FIFO registers (0C000020h..0C00003Eh)
(gc-write16 #x0C000020 #x1000) ; BASE_LO
(gc-write16 #x0C000022 #x0010) ; BASE_HI
(gc-write16 #x0C000024 #xFFE0) ; END_LO
(gc-write16 #x0C000026 #x0011) ; END_HI
(gc-write16 #x0C000028 #xC000) ; HIWATER_LO
(gc-write16 #x0C00002A #x0001) ; HIWATER_HI
(gc-write16 #x0C00002C #x4000) ; LOWATER_LO
(gc-write16 #x0C00002E #x0000) ; LOWATER_HI
(gc-write16 #x0C000030 #x0080) ; RW_DIST_LO
(gc-write16 #x0C000032 #x0000) ; RW_DIST_HI
(gc-write16 #x0C000034 #x1080) ; WRITE_PTR_LO
(gc-write16 #x0C000036 #x0010) ; WRITE_PTR_HI
(gc-write16 #x0C000038 #x1000) ; READ_PTR_LO
(gc-write16 #x0C00003A #x0010) ; READ_PTR_HI
(gc-write16 #x0C00003C #x1040) ; BP_LO
(gc-write16 #x0C00003E #x0010) ; BP_HI

(flet ((rd32 (lo) (logior (ash (gc-read16 (+ lo 2)) 16) (gc-read16 lo))))
  (format t "fifo: base=~8,'0X end=~8,'0X hi=~8,'0X lo=~8,'0X dist=~8,'0X wp=~8,'0X rp=~8,'0X bp=~8,'0X~%"
          (rd32 #x0C000020) (rd32 #x0C000024) (rd32 #x0C000028) (rd32 #x0C00002C)
          (rd32 #x0C000030) (rd32 #x0C000034) (rd32 #x0C000038) (rd32 #x0C00003C)))

;; Guest writes to CP_SR (0C000000h) are ignored (read-only on hardware)
(gc-write16 #x0C000000 #x0003)
(format t "sr-ro: sr=~4,'0X cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000) (gc-read16 #x0C000002) (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; Overflow flag (CP_SR bit 0) with IRQ disabled does not raise +int-cp+
(cp-set-status #x0001)
(format t "ovf-masked: sr=~4,'0X cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000) (gc-read16 #x0C000002) (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; Enable overflow IRQ (CP_CR bit 2) -> raises +int-cp+
(gc-write16 #x0C000002 #x0004)
(format t "ovf-en: sr=~4,'0X cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000) (gc-read16 #x0C000002) (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; CP_CLEAR bit 0 clears overflow and drops +int-cp+
(gc-write16 #x0C000004 #x0001)
(format t "ovf-clr: sr=~4,'0X cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000) (gc-read16 #x0C000002) (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; Underflow flag (CP_SR bit 1) with only overflow IRQ enabled stays masked
(cp-set-status #x0002)
(format t "udf-masked: sr=~4,'0X cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000) (gc-read16 #x0C000002) (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; Enable underflow IRQ (CP_CR bit 3) -> raises +int-cp+
(gc-write16 #x0C000002 #x000C)
(format t "udf-en: sr=~4,'0X cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000) (gc-read16 #x0C000002) (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; Both overflow and underflow set; clearing only bit 0 keeps +int-cp+ asserted
(cp-set-status #x0003)
(gc-write16 #x0C000004 #x0001)
(format t "both-clr0: sr=~4,'0X cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000) (gc-read16 #x0C000002) (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; Clearing bit 1 drops +int-cp+
(gc-write16 #x0C000004 #x0002)
(format t "both-clr1: sr=~4,'0X cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000) (gc-read16 #x0C000002) (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; Masking off CP_CR with status set drops +int-cp+
(cp-set-status #x0003)
(gc-write16 #x0C000002 #x0000)
(format t "cr-mask-off: sr=~4,'0X cr=~4,'0X pi=~8,'0X cp=~D~%"
        (gc-read16 #x0C000000) (gc-read16 #x0C000002) (gc-read32 #x0C003000)
        (if (/= (logand *pi-cause* +int-cp+) 0) 1 0))

;; Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
