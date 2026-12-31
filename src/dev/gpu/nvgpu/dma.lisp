;;;; dma.lisp - the copy engine (MAXWELL_DMA_COPY_A, 0xB0B5): copies between pitch linear operands, the remap, the release.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/maxwell/dma.c (dma_method,
;;;; dma_launch, dma_decode_launch, dma_remap, dma_kind_sides,
;;;; dma_release_semaphore), maxwell_dma_regs.h, gpu.h (gpu_dma_pitch) and
;;;; tests/support/dma_ref.c (the copy on the CPU: ref_read, ref_remap,
;;;; ref_write, bl_line_offset, read_block_linear) ([SCARLETNX]), which are ported from Eden
;;;; (src/video_core/engines/maxwell_dma.cpp and maxwell_dma.h):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2025 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; The registers (method indices, open-gpu-doc's clb0b5.h divided by 4):
;;;;
;;;;   0x90, 0x91  the completion semaphore's address (bits 39:32, 31:0)
;;;;   0x92        its payload
;;;;   0xC0        LAUNCH_DMA (below)
;;;;   0x100-0x103 the source's and the destination's address
;;;;   0x104-0x105 their pitches (signed: a line may lie below the one before)
;;;;   0x106       the elements of a line, 0x107 the lines
;;;;   0x1C0-0x1C2 the remap: constants A and B, the components word
;;;;   0x1C3-0x1C8 a block linear destination's block, width, height,
;;;;               depth, layer and origin; 0x1CA-0x1CF the source's
;;;;
;;;; LAUNCH_DMA: bits 4:3 the semaphore (1 one word, the payload; 2 four
;;;; words, the payload, 0 and the 64-bit timestamp), bit 7 the source's
;;;; layout and bit 8 the destination's (1 pitch linear, 0 block linear),
;;;; bit 9 multi-line (else one line, its layouts read from the PTE kinds),
;;;; bit 10 the remap.
;;;;
;;;; An element is one byte, or with the remap the bytes of its components:
;;;; each has 1 to 4 bytes (bits 17:16 plus 1), the source has 1 to 4
;;;; (bits 21:20 plus 1) and the destination 1 to 4 (bits 25:24 plus 1).
;;;; Destination component k (its selector in bits 4k+2:4k) takes source
;;;; component 0 to 3 (0 when the source has no such component), the low
;;;; bytes of constant A (4) or B (5), or keeps its bytes (6 and 7). A
;;;; launch whose components all take a constant reads no source.
;;;;
;;;; ScarletNX copies on the GPU; its reference on the CPU reads the whole
;;;; source into a buffer (256 MiB at most), remaps it, then writes the
;;;; destination. Here the copy goes element by element, with no buffer, so
;;;; no size to fix at build time: forward, or backward from the last
;;;; element when the destination starts above the source, so that an
;;;; overlap of one line, or of lines with equal pitches and elements,
;;;; gives what the buffer gives. Other overlaps (lines of different
;;;; pitches, a remap that changes the element's size) can differ from
;;;; the buffer. A copy of more than 256 MiB is refused (ScarletNX's
;;;; DMA_MAX_BYTES: a bad register value), counted and said once.
;;;;
;;;; A block linear operand (multi-line with bit 7 or 8 clear): a surface
;;;; of SET_*_WIDTH elements by SET_*_HEIGHT rows (gob.lisp), its block in
;;;; SET_*_BLOCK_SIZE (0x1C3 the destination's, 0x1CA the source's), its
;;;; slice SET_*_LAYER, the copy's corner at SET_*_ORIGIN (X in elements).
;;;; Byte b of line k is byte ORIGIN_X x element + b of row ORIGIN_Y + k:
;;;; ScarletNX's dma_operand and dma_ref.c's bl_line_offset. A line past
;;;; the surface's rows reads as 0 and is not written. A block that the
;;;; GM20B does not use (a WIDTH other than ONE_GOB, a height or depth past
;;;; 32 GOBs) is refused, counted and said once: ScarletNX does not read
;;;; the width, and cuts the others. GOB_HEIGHT is not read (its 0 names
;;;; Tesla's 4-row GOBs; Eden and ScarletNX do not read it either).
;;;;
;;;; One line (multi-line clear) whose two sides' PTE kinds differ (pitch
;;;; and block linear, gmmu-kind at each side's start) is walked as the
;;;; copy engine walks a block linear kind's GOBs, as ScarletNX's
;;;; dma_kind_sides has it: the block linear side is a surface one GOB
;;;; (64 bytes) wide from the GOB the copy starts in, its rows the copy's
;;;; 64-byte runs, and the pitch side those runs back to back. One line
;;;; that is not in whole 64-byte GOB rows from a row's start, or with
;;;; the remap, goes as it lies, as in ScarletNX (said once).

(in-package :dev.gpu.nvgpu)

(defconstant +dma-max-bytes+ (ash 256 20))   ; ScarletNX's DMA_MAX_BYTES

(declaim (type (unsigned-byte 64) *mx-dma-copies*))
(defparameter *mx-dma-copies* 0)        ; launches that copied

(defmacro dma-addr (ch hi lo) `(logior (ash (logand (reg-dma ,ch ,hi) #xFF) 32) (reg-dma ,ch ,lo)))

;; the two operands of a launch (0 the source, 1 the destination): BL 1 block linear; the address; a pitch linear
;; one's pitch (signed); a block linear one's row bytes, rows, slice, block (log2 GOBs high and deep) and origin
;; (bytes across, rows down)
(declaim (type (simple-array (unsigned-byte 64) (2)) *mx-dma-base*)
         (type (simple-array (unsigned-byte 32) (2)) *mx-dma-bl* *mx-dma-pitch* *mx-dma-wb* *mx-dma-h* *mx-dma-z*
               *mx-dma-bh* *mx-dma-bd* *mx-dma-ox* *mx-dma-oy*))
(defparameter *mx-dma-base* (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dma-bl* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-dma-pitch* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-dma-wb* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-dma-h* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-dma-z* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-dma-bh* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-dma-bd* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-dma-ox* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-dma-oy* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))

(defun mx-dma-in (side y)
  "is line Y of operand SIDE in its surface? (a pitch linear operand has no end)"
  (declare (type (unsigned-byte 32) side y))
  (or (= (aref *mx-dma-bl* side) 0) (< (+ (aref *mx-dma-oy* side) y) (aref *mx-dma-h* side))))

(defun mx-dma-at (side y b)
  "the address of byte B of line Y of operand SIDE"
  (declare (type (unsigned-byte 32) side y b))
  (if (= (aref *mx-dma-bl* side) 0)
      (wrap 64 (+ (aref *mx-dma-base* side) (* (sext 32 (aref *mx-dma-pitch* side)) y) b))
      (wrap 64 (+ (aref *mx-dma-base* side)
                  (mx-bl-offset (wrap 32 (+ (aref *mx-dma-ox* side) b)) (wrap 32 (+ (aref *mx-dma-oy* side) y))
                                (aref *mx-dma-z* side) (aref *mx-dma-wb* side) (aref *mx-dma-h* side)
                                (aref *mx-dma-bh* side) (aref *mx-dma-bd* side))))))

(defun mx-dma-line-yz (side y)
  "the line Y base address of operand SIDE (pitch line offset or block linear (y, z) base)"
  (declare (type (unsigned-byte 32) side y))
  (if (= (aref *mx-dma-bl* side) 0)
      (wrap 64 (+ (aref *mx-dma-base* side) (* (sext 32 (aref *mx-dma-pitch* side)) y)))
      (wrap 64 (+ (aref *mx-dma-base* side)
                  (mx-bl-yz (wrap 32 (+ (aref *mx-dma-oy* side) y))
                            (aref *mx-dma-z* side) (aref *mx-dma-wb* side) (aref *mx-dma-h* side)
                            (aref *mx-dma-bh* side) (aref *mx-dma-bd* side))))))

(declaim (inline mx-dma-byte-addr))
(defun mx-dma-byte-addr (side yz b)
  "the address of byte B on a line of operand SIDE whose line base is YZ"
  (declare (type (unsigned-byte 32) side b) (type (unsigned-byte 64) yz))
  (if (= (aref *mx-dma-bl* side) 0)
      (wrap 64 (+ yz b))
      (wrap 64 (+ yz (mx-bl-x (wrap 32 (+ (aref *mx-dma-ox* side) b))
                              (aref *mx-dma-bh* side) (aref *mx-dma-bd* side))))))

(defun mx-dma-copy-line-raw (width src-in src-yz dst-yz back)
  "copy WIDTH raw bytes from line base SRC-YZ to DST-YZ (reading 0 when SRC-IN is 0), backward when BACK /= 0"
  (declare (type (unsigned-byte 32) width src-in back) (type (unsigned-byte 64) src-yz dst-yz))
  (let ((sbl (aref *mx-dma-bl* 0)) (dbl (aref *mx-dma-bl* 1))
        (sox (aref *mx-dma-ox* 0)) (dox (aref *mx-dma-ox* 1))
        (sbh (aref *mx-dma-bh* 0)) (sbd (aref *mx-dma-bd* 0))
        (dbh (aref *mx-dma-bh* 1)) (dbd (aref *mx-dma-bd* 1))
        (spg-va #xFFFFFFFFFFFFFFFF) (spg-pa 0)
        (dpg-va #xFFFFFFFFFFFFFFFF) (dpg-pa 0))
    (declare (type (unsigned-byte 32) sbl dbl sox dox sbh sbd dbh dbd)
             (type (unsigned-byte 64) spg-va spg-pa dpg-va dpg-pa))
    (if (= back 0)
        (let ((b 0))
          (declare (type (unsigned-byte 32) b))
          (loop while (< b width) do
            (let* ((sa (if (= sbl 0) (wrap 64 (+ src-yz b)) (wrap 64 (+ src-yz (mx-bl-x (wrap 32 (+ sox b)) sbh sbd)))))
                   (da (if (= dbl 0) (wrap 64 (+ dst-yz b)) (wrap 64 (+ dst-yz (mx-bl-x (wrap 32 (+ dox b)) dbh dbd)))))
                   (rem (- width b))
                   (ssec (if (= sbl 1) (- 16 (logand (wrap 32 (+ sox b)) 15)) rem))
                   (dsec (if (= dbl 1) (- 16 (logand (wrap 32 (+ dox b)) 15)) rem))
                   (spg (if (= src-in 1) (- #x1000 (logand sa #xFFF)) rem))
                   (dpg (- #x1000 (logand da #xFFF)))
                   (avail (min rem ssec dsec spg dpg))
                   (fast 0))
              (declare (type (unsigned-byte 64) sa da)
                       (type (unsigned-byte 32) rem ssec dsec spg dpg avail)
                       (type (unsigned-byte 8) fast))
              (when (>= avail 4)
                (let ((dva-base (logand da #xFFFFFFFFFFFFF000))
                      (dpa 0) (dok 0))
                  (declare (type (unsigned-byte 64) dva-base dpa) (type (unsigned-byte 8) dok))
                  (if (= dva-base dpg-va)
                      (setq dpa (logior dpg-pa (logand da #xFFF)) dok 1)
                      (let ((dsp (pt-span gmmu dva-base #x1000 +pt-write+)))
                        (declare (type (unsigned-byte 128) dsp))
                        (when (>= (ldb (byte 64 64) dsp) #x1000)
                          (setq dpg-va dva-base dpg-pa (ldb (byte 39 0) dsp)
                                dpa (logior dpg-pa (logand da #xFFF)) dok 1))))
                  (when (= dok 1)
                    (if (= src-in 1)
                        (let ((sva-base (logand sa #xFFFFFFFFFFFFF000))
                              (spa 0) (sok 0))
                          (declare (type (unsigned-byte 64) sva-base spa) (type (unsigned-byte 8) sok))
                          (if (= sva-base spg-va)
                              (setq spa (logior spg-pa (logand sa #xFFF)) sok 1)
                              (let ((ssp (pt-span gmmu sva-base #x1000 +pt-read+)))
                                (declare (type (unsigned-byte 128) ssp))
                                (when (>= (ldb (byte 64 64) ssp) #x1000)
                                  (setq spg-va sva-base spg-pa (ldb (byte 39 0) ssp)
                                        spa (logior spg-pa (logand sa #xFFF)) sok 1))))
                          (when (= sok 1)
                            (if (= avail 16)
                                (let ((q0 (wmem-read 64 spa))
                                      (q1 (wmem-read 64 (+ spa 8))))
                                  (declare (type (unsigned-byte 64) q0 q1))
                                  (wmem-write 64 dpa q0)
                                  (wmem-write 64 (+ dpa 8) q1))
                                (let ((off 0))
                                  (declare (type (unsigned-byte 32) off))
                                  (loop while (<= (+ off 8) avail) do
                                    (wmem-write 64 (+ dpa off) (wmem-read 64 (+ spa off)))
                                    (setq off (+ off 8)))
                                  (when (<= (+ off 4) avail)
                                    (wmem-write 32 (+ dpa off) (wmem-read 32 (+ spa off)))
                                    (setq off (+ off 4)))
                                  (loop while (< off avail) do
                                    (wmem-write 8 (+ dpa off) (wmem-read 8 (+ spa off)))
                                    (setq off (+ off 1)))))
                            (setq b (+ b avail) fast 1)))
                        (progn
                          (if (= avail 16)
                              (progn
                                (wmem-write 64 dpa 0)
                                (wmem-write 64 (+ dpa 8) 0))
                              (let ((off 0))
                                (declare (type (unsigned-byte 32) off))
                                (loop while (<= (+ off 8) avail) do
                                  (wmem-write 64 (+ dpa off) 0)
                                  (setq off (+ off 8)))
                                (when (<= (+ off 4) avail)
                                  (wmem-write 32 (+ dpa off) 0)
                                  (setq off (+ off 4)))
                                (loop while (< off avail) do
                                  (wmem-write 8 (+ dpa off) 0)
                                  (setq off (+ off 1)))))
                          (setq b (+ b avail) fast 1))))))
              (when (= fast 0)
                (cond ((>= avail 8)
                       (loop while (>= avail 8) do
                         (pt-write gmmu 64 da (if (= src-in 1) (pt-read gmmu 64 sa) 0))
                         (setq sa (wrap 64 (+ sa 8)) da (wrap 64 (+ da 8)) avail (- avail 8) b (+ b 8))))
                      ((>= avail 4)
                       (pt-write gmmu 32 da (if (= src-in 1) (pt-read gmmu 32 sa) 0))
                       (setq b (+ b 4)))
                      (t
                       (pt-write gmmu 8 da (if (= src-in 1) (pt-read gmmu 8 sa) 0))
                       (setq b (+ b 1))))))))
        (let ((b width))
          (declare (type (unsigned-byte 32) b))
          (loop while (> b 0) do
            (let* ((b1 (- b 1))
                   (sa1 (if (= sbl 0) (wrap 64 (+ src-yz b1)) (wrap 64 (+ src-yz (mx-bl-x (wrap 32 (+ sox b1)) sbh sbd)))))
                   (da1 (if (= dbl 0) (wrap 64 (+ dst-yz b1)) (wrap 64 (+ dst-yz (mx-bl-x (wrap 32 (+ dox b1)) dbh dbd)))))
                   (ssec (if (= sbl 1) (+ 1 (logand (wrap 32 (+ sox b1)) 15)) b))
                   (dsec (if (= dbl 1) (+ 1 (logand (wrap 32 (+ dox b1)) 15)) b))
                   (spg (if (= src-in 1) (+ 1 (logand sa1 #xFFF)) b))
                   (dpg (+ 1 (logand da1 #xFFF)))
                   (avail (min b ssec dsec spg dpg))
                   (fast 0))
              (declare (type (unsigned-byte 64) sa1 da1)
                       (type (unsigned-byte 32) b1 ssec dsec spg dpg avail)
                       (type (unsigned-byte 8) fast))
              (when (>= avail 4)
                (let* ((da0 (wrap 64 (- da1 (- avail 1))))
                       (sa0 (wrap 64 (- sa1 (- avail 1))))
                       (dva-base (logand da0 #xFFFFFFFFFFFFF000))
                       (dpa 0) (dok 0))
                  (declare (type (unsigned-byte 64) da0 sa0 dva-base dpa) (type (unsigned-byte 8) dok))
                  (if (= dva-base dpg-va)
                      (setq dpa (logior dpg-pa (logand da0 #xFFF)) dok 1)
                      (let ((dsp (pt-span gmmu dva-base #x1000 +pt-write+)))
                        (declare (type (unsigned-byte 128) dsp))
                        (when (>= (ldb (byte 64 64) dsp) #x1000)
                          (setq dpg-va dva-base dpg-pa (ldb (byte 39 0) dsp)
                                dpa (logior dpg-pa (logand da0 #xFFF)) dok 1))))
                  (when (= dok 1)
                    (if (= src-in 1)
                        (let ((sva-base (logand sa0 #xFFFFFFFFFFFFF000))
                              (spa 0) (sok 0))
                          (declare (type (unsigned-byte 64) sva-base spa) (type (unsigned-byte 8) sok))
                          (if (= sva-base spg-va)
                              (setq spa (logior spg-pa (logand sa0 #xFFF)) sok 1)
                              (let ((ssp (pt-span gmmu sva-base #x1000 +pt-read+)))
                                (declare (type (unsigned-byte 128) ssp))
                                (when (>= (ldb (byte 64 64) ssp) #x1000)
                                  (setq spg-va sva-base spg-pa (ldb (byte 39 0) ssp)
                                        spa (logior spg-pa (logand sa0 #xFFF)) sok 1))))
                          (when (= sok 1)
                            (if (= avail 16)
                                (let ((q0 (wmem-read 64 spa))
                                      (q1 (wmem-read 64 (+ spa 8))))
                                  (declare (type (unsigned-byte 64) q0 q1))
                                  (wmem-write 64 dpa q0)
                                  (wmem-write 64 (+ dpa 8) q1))
                                (let ((off avail))
                                  (declare (type (unsigned-byte 32) off))
                                  (loop while (>= off 8) do
                                    (setq off (- off 8))
                                    (wmem-write 64 (+ dpa off) (wmem-read 64 (+ spa off))))
                                  (when (>= off 4)
                                    (setq off (- off 4))
                                    (wmem-write 32 (+ dpa off) (wmem-read 32 (+ spa off))))
                                  (loop while (> off 0) do
                                    (setq off (- off 1))
                                    (wmem-write 8 (+ dpa off) (wmem-read 8 (+ spa off))))))
                            (setq b (- b avail) fast 1)))
                        (progn
                          (if (= avail 16)
                              (progn
                                (wmem-write 64 dpa 0)
                                (wmem-write 64 (+ dpa 8) 0))
                              (let ((off avail))
                                (declare (type (unsigned-byte 32) off))
                                (loop while (>= off 8) do
                                  (setq off (- off 8))
                                  (wmem-write 64 (+ dpa off) 0))
                                (when (>= off 4)
                                  (setq off (- off 4))
                                  (wmem-write 32 (+ dpa off) 0))
                                (loop while (> off 0) do
                                  (setq off (- off 1))
                                  (wmem-write 8 (+ dpa off) 0))))
                          (setq b (- b avail) fast 1))))))
              (when (= fast 0)
                (cond ((>= avail 8)
                       (let ((sa0 (wrap 64 (- sa1 7))) (da0 (wrap 64 (- da1 7))))
                         (declare (type (unsigned-byte 64) sa0 da0))
                         (pt-write gmmu 64 da0 (if (= src-in 1) (pt-read gmmu 64 sa0) 0)))
                       (setq b (- b 8)))
                      ((>= avail 4)
                       (let ((sa0 (wrap 64 (- sa1 3))) (da0 (wrap 64 (- da1 3))))
                         (declare (type (unsigned-byte 64) sa0 da0))
                         (pt-write gmmu 32 da0 (if (= src-in 1) (pt-read gmmu 32 sa0) 0)))
                       (setq b (- b 4)))
                      (t
                       (pt-write gmmu 8 da1 (if (= src-in 1) (pt-read gmmu 8 sa1) 0))
                       (setq b (- b 1))))))))))
  nil)

(defun mx-dma-copy-line-remap (ch width src-in src-yz dst-yz cs ns nd comps ein eout back)
  "copy WIDTH remapped elements on one line from SRC-YZ to DST-YZ"
  (declare (type (unsigned-byte 32) ch width src-in cs ns nd comps ein eout back)
           (type (unsigned-byte 64) src-yz dst-yz))
  (dotimes (kx width)
    (let ((x (if (= back 1) (- width 1 kx) kx)))
      (declare (type (unsigned-byte 32) x))
      (dotimes (k nd)
        (let ((sel (logand (ash comps (- (* 4 k))) 7)) (to (+ (* x eout) (* k cs))))
          (declare (type (unsigned-byte 32) sel to))
          (cond ((or (= sel (mxv :dma set-remap-components dst-x const-a))
                     (= sel (mxv :dma set-remap-components dst-x const-b)))
                 (let ((c (if (= sel (mxv :dma set-remap-components dst-x const-a))
                              (reg-dma ch set-remap-const-a)
                              (reg-dma ch set-remap-const-b))))
                   (declare (type (unsigned-byte 32) c))
                   (dotimes (j cs)
                     (pt-write gmmu 8 (mx-dma-byte-addr 1 dst-yz (+ to j)) (ldb (byte 8 (* 8 j)) c)))))
                ((< sel (mxv :dma set-remap-components dst-x const-a))
                 (dotimes (j cs)
                   (pt-write gmmu 8 (mx-dma-byte-addr 1 dst-yz (+ to j))
                             (if (and (= src-in 1) (< sel ns))
                                 (pt-read gmmu 8 (mx-dma-byte-addr 0 src-yz (+ (* x ein) (* sel cs) j)))
                                 0)))))))))
  nil)

(defun mx-dma-copy (ch width lines remap cs ns nd comps)
  "LINES lines of WIDTH elements between the operands, backward when the destination starts above the source"
  (declare (type (unsigned-byte 32) ch width lines remap cs ns nd comps))
  (let ((ein (if (= remap 1) (* cs ns) 1)) (eout (if (= remap 1) (* cs nd) 1))
        (back (if (> (aref *mx-dma-base* 1) (aref *mx-dma-base* 0)) 1 0)))
    (declare (type (unsigned-byte 32) ein eout back))
    (dotimes (ly lines)
      (let ((y (if (= back 1) (- lines 1 ly) ly)))
        (declare (type (unsigned-byte 32) y))
        (when (mx-dma-in 1 y)
          (let ((src-in (if (mx-dma-in 0 y) 1 0))
                (src-yz (mx-dma-line-yz 0 y))
                (dst-yz (mx-dma-line-yz 1 y)))
            (declare (type (unsigned-byte 32) src-in) (type (unsigned-byte 64) src-yz dst-yz))
            (if (= remap 0)
                (mx-dma-copy-line-raw width src-in src-yz dst-yz back)
                (mx-dma-copy-line-remap ch width src-in src-yz dst-yz cs ns nd comps ein eout back)))))))
  nil)

(defmacro mx-dma-side (ch side addr bl pitch elem blk width height layer origin)
  "operand SIDE from its registers: block linear when BL, its row bytes WIDTH x ELEM, its origin's X in elements"
  `(let ((b ,blk) (o ,origin))
     (declare (type (unsigned-byte 32) b o))
     (setf (aref *mx-dma-base* ,side) ,addr (aref *mx-dma-bl* ,side) ,bl
           (aref *mx-dma-pitch* ,side) ,pitch
           (aref *mx-dma-wb* ,side) (wrap 32 (* ,width ,elem)) (aref *mx-dma-h* ,side) ,height
           (aref *mx-dma-z* ,side) ,layer
           (aref *mx-dma-bh* ,side) (mxf :dma set-dst-block-size height b)
           (aref *mx-dma-bd* ,side) (mxf :dma set-dst-block-size depth b)
           (aref *mx-dma-ox* ,side) (wrap 32 (* (mxf :dma set-dst-origin x o) ,elem))
           (aref *mx-dma-oy* ,side) (mxf :dma set-dst-origin y o))
     ;; pitch linear, or a block the GM20B uses: one GOB wide, at most 32 GOBs high and deep. GOB_HEIGHT is not
     ;; read: ScarletNX and Eden do not read it, and its 0 is Tesla's 4-row GOBs
     (or (= ,bl 0)
         (and (= (mxf :dma set-dst-block-size width b) (mxv :dma set-dst-block-size width one-gob))
              (<= (aref *mx-dma-bh* ,side) 5) (<= (aref *mx-dma-bd* ,side) 5)))))

(defun mx-dma-kind-sides (wb)
  "one line of WB bytes between a pitch and a block linear PTE kind: the block linear side a surface one GOB wide
   from the GOB the copy starts in, its rows the line's 64-byte runs; the pitch side those runs 64 bytes apart.
   Gives the rows"
  (declare (type (unsigned-byte 32) wb))
  (let* ((b (if (= (gmmu-kind (aref *mx-dma-base* 0)) +gmmu-kind-pitch+) 1 0)) (p (- 1 b))
         (a (aref *mx-dma-base* b)) (rows (ash wb -6)) (oy (ash (logand a 511) -6)))
    (declare (type (unsigned-byte 32) b p rows oy) (type (unsigned-byte 64) a))
    (setf (aref *mx-dma-bl* b) 1 (aref *mx-dma-bh* b) 0 (aref *mx-dma-bd* b) 0 (aref *mx-dma-wb* b) 64
          (aref *mx-dma-oy* b) oy (aref *mx-dma-base* b) (logand a (lognot 511)) (aref *mx-dma-h* b) (+ oy rows)
          (aref *mx-dma-z* b) 0 (aref *mx-dma-ox* b) 0
          (aref *mx-dma-bl* p) 0 (aref *mx-dma-pitch* p) 64)
    rows))

(defun mx-dma-sync (side multi width lines elem kinds-differ &optional (write-p 0) (dense-ok 0))
  "flush dirty render targets before reading/overwriting operand SIDE (WRITE-P 0), or note writes to it (WRITE-P 1).
   When SIDE=1, WRITE-P=0, and the destination span is 100% densely overwritten (DENSE-OK=1 and contiguous),
   prune strictly covered gfx-win-wb windows via mx-before-sem-write before flushing only partial overlaps / dirty RTs."
  (declare (type (unsigned-byte 32) side multi width lines elem) (type (unsigned-byte 8) kinds-differ write-p dense-ok))
  (when (= write-p 0) (mx-i2m-flush-all))
  (let ((base (aref *mx-dma-base* side)))
    (declare (type (unsigned-byte 64) base))
    (flet ((notify (addr span dense-p)
             (declare (type (unsigned-byte 64) addr span) (type (unsigned-byte 8) dense-p))
             (if (= write-p 1)
                 (mx-wrote addr span)
                 (if (and (= side 1) (= dense-p 1))
                     (mx-before-sem-write addr span)
                     (progn
                       (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p addr span) 0))
                         (mx-zpass-flush))
                       (mx-before-read addr span))))))
      (cond ((and (= multi 0) (= kinds-differ 1) (/= (gmmu-kind base) +gmmu-kind-pitch+))
             (let ((oy (ash (logand base 511) -6))
                   (gobs (+ (ash (+ (* width elem) 63) -6) 1)))
               (declare (type (unsigned-byte 32) oy gobs))
               (notify (logand base (lognot 511)) (mx-bl-size 64 (+ oy gobs) 1 0 0) 0)))
            ((= multi 0)
             (notify base (* width elem) dense-ok))
            ((= (aref *mx-dma-bl* side) 0)
             (let* ((p (sext 32 (aref *mx-dma-pitch* side)))
                    (rb (* width elem))
                    (delta (* (- lines 1) p))
                    (lo (if (< delta 0) (wrap 64 (+ base delta)) base))
                    (span (+ (if (< delta 0) (- delta) delta) rb))
                    (abs-p (if (< p 0) (- p) p))
                    (dense-p (if (and (= dense-ok 1) (or (= lines 1) (<= abs-p (the (signed-byte 64) rb)))) 1 0)))
               (declare (type (signed-byte 64) p delta abs-p) (type (unsigned-byte 64) lo span)
                        (type (unsigned-byte 32) rb) (type (unsigned-byte 8) dense-p))
               (notify lo span dense-p)))
            (t
             (notify base (mx-bl-size (aref *mx-dma-wb* side) (aref *mx-dma-h* side)
                                      (+ (aref *mx-dma-z* side) 1)
                                      (aref *mx-dma-bh* side) (aref *mx-dma-bd* side))
                     0)))))
  nil)

(declaim (type (unsigned-byte 64) *mx-dma-gpu-copies* *mx-dma-gpu-bl-copies*
               *mx-dma-gpu-2d-copies* *mx-dma-gpu-bl2bl-copies* *mx-dma-gpu-fills*)
         (notinline mx-try-gpu-dma mx-try-gpu-dma-bl mx-try-gpu-dma-2d mx-try-gpu-dma-bl2bl mx-try-gpu-dma-fill))
(defparameter *mx-dma-gpu-copies* 0)
(defparameter *mx-dma-gpu-bl-copies* 0)
(defparameter *mx-dma-gpu-2d-copies* 0)
(defparameter *mx-dma-gpu-bl2bl-copies* 0)
(defparameter *mx-dma-gpu-fills* 0)

(defun mx-try-gpu-dma (ch src dst bytes)
  "Host-presenter override hook for GPU-to-GPU linear DMA buffer copies (returns T when handled without CPU stall)."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) src dst bytes)
           (ignore ch src dst bytes))
  nil)

(defun mx-try-gpu-dma-bl (ch src dst sbl dbl width lines lin-pitch bl-wb bl-h bl-bh bl-bd bl-size)
  "Host-presenter override hook for GPU-to-GPU word-aligned block-linear <-> pitch-linear DMA (returns T on GPU hit)."
  (declare (type (unsigned-byte 32) ch sbl dbl width lines lin-pitch bl-wb bl-h bl-bh bl-bd)
           (type (unsigned-byte 64) src dst bl-size)
           (ignore ch src dst sbl dbl width lines lin-pitch bl-wb bl-h bl-bh bl-bd bl-size))
  nil)

(defun mx-try-gpu-dma-2d (ch src dst width lines src-pitch dst-pitch src-span dst-span)
  "Host-presenter override hook for GPU-to-GPU word-aligned 2D pitch-to-pitch DMA (returns T on GPU hit)."
  (declare (type (unsigned-byte 32) ch width lines src-pitch dst-pitch)
           (type (unsigned-byte 64) src dst src-span dst-span)
           (ignore ch src dst width lines src-pitch dst-pitch src-span dst-span))
  nil)

(defun mx-try-gpu-dma-bl2bl (ch src dst width lines swb sh sbh sbd sox soy soz src-span
                             dwb dh dbh dbd dox doy doz dst-span)
  "Host-presenter override hook for GPU-to-GPU word-aligned BL-to-BL DMA (returns T on GPU hit)."
  (declare (type (unsigned-byte 32) ch width lines swb sh sbh sbd sox soy soz dwb dh dbh dbd dox doy doz)
           (type (unsigned-byte 64) src dst src-span dst-span)
           (ignore ch src dst width lines swb sh sbh sbd sox soy soz src-span dwb dh dbh dbd dox doy doz dst-span))
  nil)

(defun mx-try-gpu-dma-fill (ch dst dbl row-bytes lines dst-pitch dwb dh dbh dbd dox doy doz dst-span
                            pat0 pat1 pat2 pat3)
  "Host-presenter override hook for GPU constant DMA fill into linear or block-linear dst (returns T on GPU hit)."
  (declare (type (unsigned-byte 32) ch dbl row-bytes lines dst-pitch dwb dh dbh dbd dox doy doz pat0 pat1 pat2 pat3)
           (type (unsigned-byte 64) dst dst-span)
           (ignore ch dst dbl row-bytes lines dst-pitch dwb dh dbh dbd dox doy doz dst-span pat0 pat1 pat2 pat3))
  nil)

(defun mx-dma-fill-pattern-word (word-idx cs nd comps ca cb)
  "Pack 32-bit constant fill pattern word WORD-IDX (0..3) for element size EOUT = CS * ND in {1, 2, 4, 8, 16}."
  (declare (type (unsigned-byte 32) word-idx cs nd comps ca cb))
  (let ((eout (* cs nd)) (acc 0))
    (declare (type (unsigned-byte 32) eout acc))
    (dotimes (bi 4)
      (let* ((eb (mod (+ (* 4 word-idx) bi) eout))
             (k (floor eb cs))
             (j (mod eb cs))
             (sel (logand (ash comps (- (* 4 k))) 7))
             (c (if (= sel (mxv :dma set-remap-components dst-x const-a)) ca cb))
             (byte (ldb (byte 8 (* 8 j)) c)))
        (declare (type (unsigned-byte 32) eb k j sel c byte))
        (setq acc (logior acc (ash byte (* 8 bi))))))
    acc))

(defun mx-dma-release (ch type)
  "the completion semaphore (Eden's ReleaseSemaphore): one word, or the payload, 0 and the timestamp"
  (declare (type (unsigned-byte 32) ch type))
  (let ((a (dma-addr ch set-semaphore-a set-semaphore-b)))
    (declare (type (unsigned-byte 64) a))
    (when (or (= type (mxv :dma launch-dma semaphore-type release-one-word-semaphore))
              (= type (mxv :dma launch-dma semaphore-type release-four-word-semaphore)))
      (let* ((four (if (= type (mxv :dma launch-dma semaphore-type release-four-word-semaphore)) 1 0))
             (bytes (if (= four 1) 16 4))
             (payload (reg-dma ch set-semaphore-payload)))
        (declare (type (unsigned-byte 32) four bytes payload))
        ;; Keep ZPASS and I2M coherent before GPU semaphore release; only flush targets on CPU fallback.
        (mx-zpass-flush)
        (mx-i2m-flush-all)
        (unless (and (= (mx-syncpt-shim-find a) +no-syncpt+)
                     (/= (mx-try-gpu-semaphore a payload 0 four) 0))
          (mx-flush-targets)
          (mx-before-sem-write a bytes)
          (mx-write32 a payload)
          (when (= four 1)
            (mx-write32 (+ a 4) 0)
            (mx-write32 (+ a 8) (ldb (byte 32 0) *maxwell-ticks*))
            (mx-write32 (+ a 12) (ldb (byte 32 32) *maxwell-ticks*))))
        (mx-stream-note-signal +mx-q-dma+ (mx-stream-sync-id-gva a) payload))))
  nil)

(defmethod-mx :dma launch-dma (ch v i last)
  (let* ((multi (mxf :dma launch-dma multi-line-enable v)) (remap (mxf :dma launch-dma remap-enable v))
         (width (reg-dma ch line-length-in)) (lines (if (= multi 1) (reg-dma ch line-count) 1))
         (comps (reg-dma ch set-remap-components))
         (cs (+ (mxf :dma set-remap-components component-size comps) 1))
         (ns (+ (mxf :dma set-remap-components num-src-components comps) 1))
         (nd (+ (mxf :dma set-remap-components num-dst-components comps) 1))
         (ein (if (= remap 1) (* cs ns) 1)) (eout (if (= remap 1) (* cs nd) 1))
         (src (dma-addr ch offset-in-upper offset-in-lower)) (dst (dma-addr ch offset-out-upper offset-out-lower))
         (fill 1))
    (declare (type (unsigned-byte 32) multi remap width lines comps cs ns nd ein eout) (type (unsigned-byte 64) src dst)
             (type (unsigned-byte 8) fill))
    (if (= remap 1)
        (dotimes (k nd)
          (let ((sel (logand (ash comps (- (* 4 k))) 7)))
            (declare (type (unsigned-byte 32) sel))
            (unless (or (= sel (mxv :dma set-remap-components dst-x const-a))
                        (= sel (mxv :dma set-remap-components dst-x const-b)))
              (setq fill 0))))
        (setq fill 0))
    (when (and (> width 0) (> lines 0))
      (let ((wl (* (the (unsigned-byte 64) width) lines))
            (kinds-differ (/= (if (= (gmmu-kind src) +gmmu-kind-pitch+) 1 0)
                              (if (= (gmmu-kind dst) +gmmu-kind-pitch+) 1 0)))
            (sbl (if (and (= multi 1) (mx-is :dma launch-dma src-memory-layout blocklinear v)) 1 0))
            (dbl (if (and (= multi 1) (mx-is :dma launch-dma dst-memory-layout blocklinear v)) 1 0)))
        (declare (type (unsigned-byte 64) wl) (type (unsigned-byte 32) sbl dbl))
        (cond ((or (> wl +dma-max-bytes+) (and (= fill 0) (> (* wl ein) +dma-max-bytes+))
                   (> (* wl eout) +dma-max-bytes+))
               (mx-refuse-once 1))
              ((not (and (mx-dma-side ch 0 src sbl (reg-dma ch pitch-in) ein (reg-dma ch set-src-block-size)
                                      (reg-dma ch set-src-width) (reg-dma ch set-src-height) (reg-dma ch set-src-layer)
                                      (reg-dma ch set-src-origin))
                         (mx-dma-side ch 1 dst dbl (reg-dma ch pitch-out) eout (reg-dma ch set-dst-block-size)
                                      (reg-dma ch set-dst-width) (reg-dma ch set-dst-height) (reg-dma ch set-dst-layer)
                                      (reg-dma ch set-dst-origin))))
               (mx-refuse-once 4))
              ((and (= multi 0) kinds-differ (= remap 0) (= (logand width 63) 0)
                    (= (logand (if (= (gmmu-kind src) +gmmu-kind-pitch+) dst src) 63) 0))
               (when (= fill 0) (mx-dma-sync 0 0 width 1 1 1))
               (mx-dma-sync 1 0 width 1 1 1 0 1)
               (setq *mx-dma-copies* (+ *mx-dma-copies* 1))
               (mx-dma-copy ch 64 (mx-dma-kind-sides width) 0 cs ns nd comps)
               (mx-stream-note-dma src dst width 1)
               (mx-dma-sync 1 0 width 1 1 1 1))
              ((and (= remap 0) (= fill 0) (not kinds-differ) (= sbl 0) (= dbl 0)
                    (or (= multi 0) (= lines 1)) (/= src dst)
                    (progn (mx-i2m-flush-all) (mx-try-gpu-dma ch src dst width)))
               (setq *mx-dma-copies* (+ *mx-dma-copies* 1))
               (mx-stream-note-dma src dst width 0))
              ((and (= remap 0) (= fill 0) (not kinds-differ) (= multi 1) (/= sbl dbl) (/= src dst)
                    (= (logand width 3) 0) (= (logand src 3) 0) (= (logand dst 3) 0)
                    (let* ((bl-side (if (= sbl 1) 0 1))
                           (lin-side (- 1 bl-side))
                           (lp (sext 32 (aref *mx-dma-pitch* lin-side)))
                           (bwb (aref *mx-dma-wb* bl-side))
                           (bh-rows (aref *mx-dma-h* bl-side))
                           (bbh (aref *mx-dma-bh* bl-side))
                           (bbd (aref *mx-dma-bd* bl-side))
                           (box (aref *mx-dma-ox* bl-side))
                           (boy (aref *mx-dma-oy* bl-side))
                           (boz (aref *mx-dma-z* bl-side)))
                      (declare (type (signed-byte 64) lp)
                               (type (unsigned-byte 32) bl-side lin-side bwb bh-rows bbh bbd box boy boz))
                      (and (= box 0) (= boy 0) (= boz 0)
                           (>= lp width) (<= lp #xFFFFFFFF) (= (logand lp 3) 0)
                           (= (logand bwb 3) 0) (<= width bwb) (<= lines bh-rows)
                           (let* ((lp32 (wrap 32 lp))
                                  (lin-span (* (the (unsigned-byte 64) lp32) lines))
                                  (bl-span (mx-bl-size bwb bh-rows 1 bbh bbd))
                                  (src-span (if (= sbl 1) bl-span lin-span))
                                  (dst-span (if (= dbl 1) bl-span lin-span)))
                             (declare (type (unsigned-byte 32) lp32)
                                      (type (unsigned-byte 64) lin-span bl-span src-span dst-span))
                             (and (> lin-span 0) (> bl-span 0)
                                  (not (and (< src (wrap 64 (+ dst dst-span)))
                                            (< dst (wrap 64 (+ src src-span)))))
                                  (progn (mx-i2m-flush-all)
                                         (mx-try-gpu-dma-bl ch src dst sbl dbl width lines lp32
                                                            bwb bh-rows bbh bbd bl-span)))))))
               (setq *mx-dma-copies* (+ *mx-dma-copies* 1))
               (let ((eout64 eout))
                 (declare (type u64 eout64))
                 (mx-stream-note-dma src dst (* wl eout64) 1)))
              ((and (= remap 0) (= fill 0) (not kinds-differ) (= multi 1) (= sbl 0) (= dbl 0) (> lines 1) (/= src dst)
                    (= (logand width 3) 0) (= (logand src 3) 0) (= (logand dst 3) 0)
                    (let* ((sp (sext 32 (aref *mx-dma-pitch* 0)))
                           (dp (sext 32 (aref *mx-dma-pitch* 1))))
                      (declare (type (signed-byte 64) sp dp))
                      (and (>= sp 0) (<= sp #xFFFFFFFF) (= (logand sp 3) 0)
                           (>= dp width) (<= dp #xFFFFFFFF) (= (logand dp 3) 0)
                           (let* ((sp32 (wrap 32 sp))
                                  (dp32 (wrap 32 dp))
                                  (src-span (+ (* (the (unsigned-byte 64) (- lines 1)) sp32) width))
                                  (dst-span (+ (* (the (unsigned-byte 64) (- lines 1)) dp32) width)))
                             (declare (type (unsigned-byte 32) sp32 dp32)
                                      (type (unsigned-byte 64) src-span dst-span))
                             (and (> src-span 0) (> dst-span 0)
                                  (<= src (- #xFFFFFFFFFFFFFFFF src-span))
                                  (<= dst (- #xFFFFFFFFFFFFFFFF dst-span))
                                  (not (and (< src (+ dst dst-span)) (< dst (+ src src-span))))
                                  (progn (mx-i2m-flush-all)
                                         (mx-try-gpu-dma-2d ch src dst width lines sp32 dp32 src-span dst-span)))))))
               (setq *mx-dma-copies* (+ *mx-dma-copies* 1))
               (mx-stream-note-dma src dst wl 0))
              ((and (= remap 0) (= fill 0) (not kinds-differ) (= multi 1) (= sbl 1) (= dbl 1) (/= src dst)
                    (= (logand width 3) 0) (= (logand src 3) 0) (= (logand dst 3) 0)
                    (let* ((swb (aref *mx-dma-wb* 0)) (sh (aref *mx-dma-h* 0))
                           (sbh (aref *mx-dma-bh* 0)) (sbd (aref *mx-dma-bd* 0))
                           (sox (aref *mx-dma-ox* 0)) (soy (aref *mx-dma-oy* 0)) (soz (aref *mx-dma-z* 0))
                           (dwb (aref *mx-dma-wb* 1)) (dh (aref *mx-dma-h* 1))
                           (dbh (aref *mx-dma-bh* 1)) (dbd (aref *mx-dma-bd* 1))
                           (dox (aref *mx-dma-ox* 1)) (doy (aref *mx-dma-oy* 1)) (doz (aref *mx-dma-z* 1)))
                      (declare (type (unsigned-byte 32) swb sh sbh sbd sox soy soz dwb dh dbh dbd dox doy doz))
                      (and (= (logand sox 3) 0) (= (logand dox 3) 0)
                           (= (logand swb 3) 0) (= (logand dwb 3) 0)
                           (<= (+ (the (unsigned-byte 64) sox) width) swb)
                           (<= (+ (the (unsigned-byte 64) dox) width) dwb)
                           (<= soz #xFFFF) (<= doz #xFFFF)
                           (let* ((src-span (mx-bl-size swb sh (+ soz 1) sbh sbd))
                                  (dst-span (mx-bl-size dwb dh (+ doz 1) dbh dbd)))
                             (declare (type (unsigned-byte 64) src-span dst-span))
                             (and (> src-span 0) (> dst-span 0)
                                  (<= src (- #xFFFFFFFFFFFFFFFF src-span))
                                  (<= dst (- #xFFFFFFFFFFFFFFFF dst-span))
                                  (not (and (< src (+ dst dst-span)) (< dst (+ src src-span))))
                                  (progn (mx-i2m-flush-all)
                                         (mx-try-gpu-dma-bl2bl ch src dst width lines
                                                               swb sh sbh sbd sox soy soz src-span
                                                               dwb dh dbh dbd dox doy doz dst-span)))))))
               (setq *mx-dma-copies* (+ *mx-dma-copies* 1))
               (mx-stream-note-dma src dst wl 1))
              ((and (= fill 1) (= remap 1) (not kinds-differ)
                    (<= cs 4) (/= cs 3) (<= nd 4) (/= nd 3)
                    (= (logand dst 3) 0)
                    (let ((rb64 (* (the (unsigned-byte 64) width) eout)))
                      (declare (type (unsigned-byte 64) rb64))
                      (and (> rb64 0) (<= rb64 #xFFFFFFFF) (= (logand rb64 3) 0)
                           (let* ((rb32 (wrap 32 rb64))
                                  (ca (reg-dma ch set-remap-const-a))
                                  (cb (reg-dma ch set-remap-const-b))
                                  (pat0 (mx-dma-fill-pattern-word 0 cs nd comps ca cb))
                                  (pat1 (mx-dma-fill-pattern-word 1 cs nd comps ca cb))
                                  (pat2 (mx-dma-fill-pattern-word 2 cs nd comps ca cb))
                                  (pat3 (mx-dma-fill-pattern-word 3 cs nd comps ca cb)))
                             (declare (type (unsigned-byte 32) rb32 ca cb pat0 pat1 pat2 pat3))
                             (if (= dbl 0)
                                 (let ((dp (if (= multi 1) (sext 32 (aref *mx-dma-pitch* 1)) (the (signed-byte 64) rb32))))
                                   (declare (type (signed-byte 64) dp))
                                   (and (>= dp rb32) (<= dp #xFFFFFFFF) (= (logand dp 3) 0)
                                        (let* ((dp32 (wrap 32 dp))
                                               (dst-span (+ (* (the (unsigned-byte 64) (- lines 1)) dp32) rb32)))
                                          (declare (type (unsigned-byte 32) dp32) (type (unsigned-byte 64) dst-span))
                                          (and (> dst-span 0) (<= dst (- #xFFFFFFFFFFFFFFFF dst-span))
                                               (progn (mx-i2m-flush-all)
                                                      (mx-try-gpu-dma-fill ch dst 0 rb32 lines dp32
                                                                           0 0 0 0 0 0 0 dst-span
                                                                           pat0 pat1 pat2 pat3))))))
                                 (let* ((dwb (aref *mx-dma-wb* 1)) (dh (aref *mx-dma-h* 1))
                                        (dbh (aref *mx-dma-bh* 1)) (dbd (aref *mx-dma-bd* 1))
                                        (dox (aref *mx-dma-ox* 1)) (doy (aref *mx-dma-oy* 1)) (doz (aref *mx-dma-z* 1)))
                                   (declare (type (unsigned-byte 32) dwb dh dbh dbd dox doy doz))
                                   (and (= (logand dox 3) 0) (= (logand dwb 3) 0)
                                        (<= (+ (the (unsigned-byte 64) dox) rb32) dwb)
                                        (<= doz #xFFFF)
                                        (let ((dst-span (mx-bl-size dwb dh (+ doz 1) dbh dbd)))
                                          (declare (type (unsigned-byte 64) dst-span))
                                          (and (> dst-span 0) (<= dst (- #xFFFFFFFFFFFFFFFF dst-span))
                                               (progn (mx-i2m-flush-all)
                                                      (mx-try-gpu-dma-fill ch dst 1 rb32 lines 0
                                                                           dwb dh dbh dbd dox doy doz dst-span
                                                                           pat0 pat1 pat2 pat3)))))))))))
               (setq *mx-dma-copies* (+ *mx-dma-copies* 1))
               (let ((eout64 eout))
                 (declare (type u64 eout64))
                 (mx-stream-note-dma src dst (* wl eout64) (if (= dbl 1) 1 0))))
              (t (when (= fill 0) (mx-dma-sync 0 multi width lines ein (if kinds-differ 1 0)))
                 (mx-dma-sync 1 multi width lines eout (if kinds-differ 1 0) 0 (if (or (= remap 0) (= fill 1)) 1 0))
                 (when (and (= multi 0) kinds-differ (mx-say-once 11))
                   (say 0 "maxwell: a DMA copy of one line between a pitch and a block linear PTE kind is not in"
                        " whole 64-byte GOB rows from a row's start: its bytes go as they lie"))
                 (setq *mx-dma-copies* (+ *mx-dma-copies* 1))
                 (mx-dma-copy ch width lines remap cs ns nd comps)
                 (let ((eout64 eout))
                   (declare (type u64 eout64))
                   (mx-stream-note-dma src dst (* wl eout64)
                                       (if (or kinds-differ (= sbl 1) (= dbl 1)) 1 0)))
                 (mx-dma-sync 1 multi width lines eout (if kinds-differ 1 0) 1)))))
    (mx-dma-release ch (mxf :dma launch-dma semaphore-type v))))
