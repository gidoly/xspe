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

(in-package :isa.sm53)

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

(defun mx-dma-read (y b)
  "byte B of source line Y: 0 past a block linear source's rows"
  (declare (type (unsigned-byte 32) y b))
  (if (mx-dma-in 0 y) (mx-read8 (mx-dma-at 0 y b)) 0))

(defun mx-dma-element (ch y x remap cs ns nd comps ein eout)
  "element X of line Y: its byte, or with REMAP its components; nothing past a block linear destination's rows"
  (declare (type (unsigned-byte 32) ch y x remap cs ns nd comps ein eout))
  (when (mx-dma-in 1 y)
    (if (= remap 0)
        (mx-write8 (mx-dma-at 1 y x) (mx-dma-read y x))
        (dotimes (k nd)
          (let ((sel (logand (ash comps (- (* 4 k))) 7)) (to (+ (* x eout) (* k cs))))
            (declare (type (unsigned-byte 32) sel to))
            (cond ((or (= sel (mxv :dma set-remap-components dst-x const-a))
                       (= sel (mxv :dma set-remap-components dst-x const-b)))
                   (let ((c (if (= sel (mxv :dma set-remap-components dst-x const-a))
                                (reg-dma ch set-remap-const-a)
                                (reg-dma ch set-remap-const-b))))
                     (declare (type (unsigned-byte 32) c))
                     (dotimes (j cs) (mx-write8 (mx-dma-at 1 y (+ to j)) (ldb (byte 8 (* 8 j)) c)))))
                  ((< sel (mxv :dma set-remap-components dst-x const-a))          ; src-x to src-w
                   (dotimes (j cs)
                     (mx-write8 (mx-dma-at 1 y (+ to j))
                                (if (< sel ns) (mx-dma-read y (+ (* x ein) (* sel cs) j)) 0)))))))))
  nil)

(defun mx-dma-copy (ch width lines remap cs ns nd comps)
  "LINES lines of WIDTH elements between the operands, backward when the destination starts above the source"
  (declare (type (unsigned-byte 32) ch width lines remap cs ns nd comps))
  (let ((ein (if (= remap 1) (* cs ns) 1)) (eout (if (= remap 1) (* cs nd) 1))
        (n (* width lines)) (back (> (aref *mx-dma-base* 1) (aref *mx-dma-base* 0))))
    (declare (type (unsigned-byte 32) ein eout n))
    (dotimes (s n)
      (let* ((k (if back (- n 1 s) s)) (y (floor k width)) (x (- k (* y width))))
        (declare (type (unsigned-byte 32) k y x))
        (mx-dma-element ch y x remap cs ns nd comps ein eout))))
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

(defun mx-dma-sync (side multi width lines elem kinds-differ &optional (write-p 0))
  "flush dirty render targets before reading/overwriting operand SIDE (WRITE-P 0), or note writes to it (WRITE-P 1)"
  (declare (type (unsigned-byte 32) side multi width lines elem) (type (unsigned-byte 8) kinds-differ write-p))
  (let ((base (aref *mx-dma-base* side)))
    (declare (type (unsigned-byte 64) base))
    (flet ((notify (addr span)
             (if (= write-p 1) (mx-wrote addr span) (mx-before-read addr span))))
      (cond ((and (= multi 0) (= kinds-differ 1) (/= (gmmu-kind base) +gmmu-kind-pitch+))
             (let ((oy (ash (logand base 511) -6))
                   (gobs (+ (ash (+ (* width elem) 63) -6) 1)))
               (declare (type (unsigned-byte 32) oy gobs))
               (notify (logand base (lognot 511)) (mx-bl-size 64 (+ oy gobs) 1 0 0))))
            ((= multi 0)
             (notify base (* width elem)))
            ((= (aref *mx-dma-bl* side) 0)
             (let* ((p (sext 32 (aref *mx-dma-pitch* side)))
                    (rb (* width elem))
                    (delta (* (- lines 1) p))
                    (lo (if (< delta 0) (wrap 64 (+ base delta)) base))
                    (span (+ (if (< delta 0) (- delta) delta) rb)))
               (declare (type (signed-byte 64) p delta) (type (unsigned-byte 64) lo span)
                        (type (unsigned-byte 32) rb))
               (notify lo span)))
            (t
             (notify base (mx-bl-size (aref *mx-dma-wb* side) (aref *mx-dma-h* side)
                                      (+ (aref *mx-dma-z* side) 1)
                                      (aref *mx-dma-bh* side) (aref *mx-dma-bd* side)))))))
  nil)

(defun mx-dma-release (ch type)
  "the completion semaphore (Eden's ReleaseSemaphore): one word, or the payload, 0 and the timestamp"
  (declare (type (unsigned-byte 32) ch type))
  (let ((a (dma-addr ch set-semaphore-a set-semaphore-b)))
    (declare (type (unsigned-byte 64) a))
    (when (or (= type (mxv :dma launch-dma semaphore-type release-one-word-semaphore))
              (= type (mxv :dma launch-dma semaphore-type release-four-word-semaphore)))
      (mx-write32 a (reg-dma ch set-semaphore-payload))
      (when (= type (mxv :dma launch-dma semaphore-type release-four-word-semaphore))
        (mx-write32 (+ a 4) 0)
        (mx-write32 (+ a 8) (ldb (byte 32 0) *maxwell-ticks*))
        (mx-write32 (+ a 12) (ldb (byte 32 32) *maxwell-ticks*)))))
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
      (let ((wl (* width lines))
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
               (mx-dma-sync 1 0 width 1 1 1)
               (setq *mx-dma-copies* (+ *mx-dma-copies* 1))
               (mx-dma-copy ch 64 (mx-dma-kind-sides width) 0 cs ns nd comps)
               (mx-dma-sync 1 0 width 1 1 1 1))
              (t (when (= fill 0) (mx-dma-sync 0 multi width lines ein (if kinds-differ 1 0)))
                 (mx-dma-sync 1 multi width lines eout (if kinds-differ 1 0))
                 (when (and (= multi 0) kinds-differ (mx-say-once 11))
                   (say 0 "maxwell: a DMA copy of one line between a pitch and a block linear PTE kind is not in"
                        " whole 64-byte GOB rows from a row's start: its bytes go as they lie"))
                 (setq *mx-dma-copies* (+ *mx-dma-copies* 1))
                 (mx-dma-copy ch width lines remap cs ns nd comps)
                 (mx-dma-sync 1 multi width lines eout (if kinds-differ 1 0) 1)))))
    (mx-dma-release ch (mxf :dma launch-dma semaphore-type v))))
