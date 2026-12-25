;;;; lc_dma.lisp - GameCube/Wii locked cache DMA (DMAU/DMAL) store, load, 128-line zero-length, wrap, and texture hash update.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(defun lc-dma-exec (dmau-val dmal-val)
  "Execute mtspr DMAU (922) and mtspr DMAL (923) in supervisor mode via the Gekko interpreter."
  (let* ((pc #x00001000)
         (code (ppu-assemble `((mtspr ,isa.ppc::+spr-dmau+ 3) (mtspr ,isa.ppc::+spr-dmal+ 4))))
         (a pc))
    (dolist (w code)
      (gc-write32 a w)
      (setq a (+ a 4)))
    (setf (ppu-msr *cpu*) 0
          (ppu-pc *cpu*) pc
          (ppu-npc *cpu*) pc
          (aref (ppu-gpr *cpu*) 3) dmau-val
          (aref (ppu-gpr *cpu*) 4) dmal-val)
    (ppu-step *cpu*)
    (ppu-step *cpu*)))

(defun lc-dmau (mem-addr lines)
  (logior (logand mem-addr #xFFFFFFE0) (ldb (byte 5 2) lines)))

(defun lc-dmal (lc-addr lines ld trig)
  (logior (logand lc-addr #xFFFFFFE0)
          (ash ld 4)
          (ash (ldb (byte 2 0) lines) 2)
          (ash trig 1)))

(gc-reset)

;; (1) Store 4 cache lines (128 bytes) from locked cache -> MEM1; verify DMAL[T] clears and GX texture hash updates
(let ((mem-dst #x00010000)
      (lc-src  #xE0000000))
  (dotimes (i 32)
    (gc-write32 (+ lc-src (* i 4)) (logior #x5A000000 (ash i 8) (logxor i #x33)))
    (gc-write32 (+ mem-dst (* i 4)) 0))
  (let ((h0 (isa.gx:gx-texture-hash *gx* mem-dst 128 0 0)))
    (lc-dma-exec (lc-dmau mem-dst 4) (lc-dmal lc-src 4 0 1))
    (let ((h1 (isa.gx:gx-texture-hash *gx* mem-dst 128 0 0))
          (bad 0))
      (dotimes (i 32)
        (when (/= (gc-read32 (+ mem-dst (* i 4))) (gc-read32 (+ lc-src (* i 4))))
          (setq bad (+ bad 1))))
      (format t "store4: bad=~D t=~D hash-changed=~D w0=~8,'0X w31=~8,'0X~%"
              bad (ldb (byte 1 1) (aref (ppu-spr *cpu*) isa.ppc::+spr-dmal+))
              (if (/= h0 h1) 1 0)
              (gc-read32 mem-dst) (gc-read32 (+ mem-dst 124))))))

;; (2) Load 2 cache lines (64 bytes) from MEM1 -> locked cache; verify adjacent line untouched
(let ((mem-src #x00012000)
      (lc-dst  #xE0000400))
  (dotimes (i 16)
    (gc-write32 (+ mem-src (* i 4)) (logior #xC3000000 (ash i 4) i))
    (gc-write32 (+ lc-dst (* i 4)) 0))
  (gc-write32 (+ lc-dst 64) #xDEADBEEF)
  (lc-dma-exec (lc-dmau mem-src 2) (lc-dmal lc-dst 2 1 1))
  (let ((bad 0))
    (dotimes (i 16)
      (when (/= (gc-read32 (+ lc-dst (* i 4))) (gc-read32 (+ mem-src (* i 4))))
        (setq bad (+ bad 1))))
    (format t "load2: bad=~D guard=~8,'0X w0=~8,'0X w15=~8,'0X~%"
            bad (gc-read32 (+ lc-dst 64)) (gc-read32 lc-dst) (gc-read32 (+ lc-dst 60)))))

;; (3) Zero-length encoding (DMA_LEN=0 => 128 cache lines = 4096 bytes)
(let ((mem-dst #x00020000)
      (lc-src  #xE0001000))
  (dotimes (i 1024)
    (gc-write32 (+ lc-src (* i 4)) (logior #x12340000 i))
    (gc-write32 (+ mem-dst (* i 4)) 0))
  (gc-write32 (+ mem-dst 4096) #xCAFEBABE)
  (lc-dma-exec (lc-dmau mem-dst 0) (lc-dmal lc-src 0 0 1))
  (let ((bad 0))
    (dotimes (i 1024)
      (when (/= (gc-read32 (+ mem-dst (* i 4))) (logior #x12340000 i))
        (setq bad (+ bad 1))))
    (format t "len0-128: bad=~D guard=~8,'0X w0=~8,'0X w1023=~8,'0X~%"
            bad (gc-read32 (+ mem-dst 4096)) (gc-read32 mem-dst) (gc-read32 (+ mem-dst 4092)))))

;; (4) 16 KiB locked cache wraparound: start at 0xE0003FC0 (2 lines before end), transfer 4 lines
(let ((mem-dst #x00024000))
  (dotimes (i 16)
    (gc-write32 (+ #xE0003FC0 (* i 4)) (logior #xA1000000 i))
    (gc-write32 (+ #xE0000000 (* i 4)) (logior #xB2000000 i)))
  (dotimes (i 32) (gc-write32 (+ mem-dst (* i 4)) 0))
  (lc-dma-exec (lc-dmau mem-dst 4) (lc-dmal #xE0003FC0 4 0 1))
  (let ((bad 0))
    (dotimes (i 16)
      (when (/= (gc-read32 (+ mem-dst (* i 4))) (logior #xA1000000 i))
        (setq bad (+ bad 1)))
      (when (/= (gc-read32 (+ mem-dst 64 (* i 4))) (logior #xB2000000 i))
        (setq bad (+ bad 1))))
    (format t "wrap: bad=~D w0=~8,'0X w16=~8,'0X~%"
            bad (gc-read32 mem-dst) (gc-read32 (+ mem-dst 64)))))

;; (5) No trigger (DMA_T=0, DMA_F=1): must not copy
(let ((mem-dst #x00028000))
  (gc-write32 mem-dst #x11223344)
  (gc-write32 #xE0000000 #x99887766)
  (lc-dma-exec (lc-dmau mem-dst 1) (logior (lc-dmal #xE0000000 1 0 0) 1))
  (format t "notrig: w0=~8,'0X~%" (gc-read32 mem-dst)))
