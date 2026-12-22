;;;; gc_hle_exi_si_di_bounds.lisp - GameCube/Wii shared EXI, SI PAD/IOBUF, and DI bounds hardening test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial GameCube/Wii titles.

(in-package :sys.gc)

(gc-reset)
(ref-hid-reset)

;; 1. SI unaligned channel/IOBUF register bounds (must reject via io-unknown, never OOB index *si-buffer*)
(let ((old-v *fmt-verbose*))
  (setq *fmt-verbose* 0)
  (let ((r0 (si-read32 #x02))
        (r1 (si-read32 #xFE)))
    (si-write32 #x02 #x12345678)
    (si-write32 #xFE #xDEADBEEF)
    (setq *fmt-verbose* old-v)
    (let ((unk *io-unknown-count*))
      (format t "si-align: r0 ~D r1 ~D unk ~D~%" r0 r1 unk))))

;; 2. EXI DMA RW=2 (invalid/unsupported) must be refused via io-unknown, plus EXT=0 check
(let ((old-v *fmt-verbose*)
      (unk0 *io-unknown-count*))
  (setq *fmt-verbose* 0)
  (gc-write32 #x0C006800 #x100) ; ch0 CS=1 (IPL)
  (gc-write32 #x0C006810 #x20000100) ; read SRAM offset 0
  (gc-write32 #x0C00680C #x35) ; TSTART | RW=1 (write) | TLEN=4
  (gc-write32 #x0C006804 #x00100200)
  (gc-write32 #x0C006808 32)
  (gc-write32 #x0C00680C #x0B) ; TSTART | DMA | RW=2 (invalid -> refused)
  (setq *fmt-verbose* old-v)
  (let ((cr (gc-read32 #x0C00680C))
        (ext (logand (gc-read32 #x0C006800) #x1000))
        (refused (- *io-unknown-count* unk0)))
    (format t "exi-b: cr ~2,'0X refused ~D ext ~D~%" cr refused ext)))

;; 3. DI DMA and Wii partition DMA u32 physical address overflow guard
(let ((dma (di-dma-read 0 #xFFFFFFF0 32))
      (part (wii-part-dma-read 0 #xFFFFFFF0 32)))
  (format t "di-b: dma ~D part ~D~%" dma part))

(format t "gc-b-done: unmapped ~D~%" *gc-unmapped*)
