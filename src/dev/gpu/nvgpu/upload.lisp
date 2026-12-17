;;;; upload.lisp - inline to memory: a launch latches a destination, and the data words that follow write it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/gpu.c (i2m_launch, i2m_data,
;;;; upload_linear, gpu_i2m_block_now) and src/nx/gpu/maxwell/inline_to_memory_regs.h
;;;; ([SCARLETNX]), which are ported from Eden
;;;; (src/video_core/engines/engine_upload.cpp and engine_upload.h):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2019 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; The 3D engine, compute and the inline-to-memory class each have the
;;;; same block of upload registers at method 0x60 (Eden's
;;;; Upload::Registers), with the launch at 0x6C and the data at 0x6D:
;;;;
;;;;   0x60 the bytes of a line      0x64 the destination's pitch (bytes)
;;;;   0x61 the lines                0x65 to 0x6B a block linear
;;;;   0x62 the destination's            destination's block, size, layer
;;;;        address, bits 39:32          and origin
;;;;   0x63 its bits 31:0            0x6C the launch: bit 0, a pitch linear
;;;;                                      destination
;;;;
;;;; The launch owes (bytes of a line) x (lines) bytes; each data word
;;;; brings 4 of them, the low byte first, and a byte goes to its line's
;;;; place: line k at the address plus k x pitch. A data word past the
;;;; bytes owed does nothing.
;;;;
;;;; A block linear destination (the launch's bit 0 clear) is a surface of
;;;; SET_DST_WIDTH bytes by SET_DST_HEIGHT rows in blocks of SET_DST_
;;;; BLOCK_SIZE (gob.lisp): byte c of line k goes to byte ORIGIN_BYTES_X + c
;;;; of row ORIGIN_SAMPLES_Y + k of slice SET_DST_LAYER, as ScarletNX's
;;;; gpu_i2m_block_now (Eden's SwizzleSubrect) places it. A block height
;;;; or depth past the header's THIRTYTWO_GOBS (5) is refused (counted,
;;;; said once): ScarletNX cuts it to 5.
;;;;
;;;; ScarletNX collects the bytes in a buffer that grows to the launch's
;;;; size (64 MiB at most), and writes them all with the last data word.
;;;; Here each data word writes its bytes as it comes, as the engine
;;;; streams its data to memory: no buffer, so no size to fix at build
;;;; time. The bytes in memory at the end are the same; only a read of the
;;;; destination between two data words of one launch sees the difference.
;;;; A launch of more than 64 MiB is still refused (ScarletNX's I2M_MAX: a
;;;; bad register value), counted and said once.
;;;;
;;;; Not done yet: a block linear destination (the launch's bit 0 clear).
;;;; Its data words are taken and dropped; the launch is counted
;;;; (*MX-UNRUN*) and named once. It comes with the block linear layout.

(in-package :dev.gpu.nvgpu)

(defconstant +i2m-max+ (ash 64 20))     ; ScarletNX's I2M_MAX

;; the three classes' upload blocks lie at the same methods, with the same launch fields (gen/methods.lisp)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (m '(line-length-in line-count offset-out-upper offset-out pitch-out set-dst-block-size set-dst-width
               set-dst-height set-dst-depth set-dst-layer set-dst-origin-bytes-x set-dst-origin-samples-y launch-dma
               load-inline-data))
    (unless (= (mx-method-index :3d m) (mx-method-index :compute m) (mx-method-index :i2m m))
      (error "the upload method ~A differs between the 3D, compute and inline-to-memory classes" m)))
  (unless (equal (mx-field-find :3d 'launch-dma 'dst-memory-layout) (mx-field-find :i2m 'launch-dma 'dst-memory-layout))
    (error "the upload's launch differs between the 3D and inline-to-memory classes")))

(defun mx-i2m-launch (ch e len lines hi lo pitch exec)
  "the launch of engine E's upload block on channel CH: the destination latched, the bytes owed"
  (declare (type (unsigned-byte 32) ch len lines hi lo pitch exec) (type (unsigned-byte 8) e))
  (let ((size (* len lines)))
    (declare (type (unsigned-byte 64) size))
    (setf (aref *mx-i2m-off* ch) 0 (aref *mx-i2m-size* ch) 0)
    (if (> size +i2m-max+)
        (mx-refuse-once 0)
        (progn
          (setf (aref *mx-i2m-addr* ch) (logior (ash (logand hi #xFF) 32) lo) (aref *mx-i2m-len* ch) len
                (aref *mx-i2m-pitch* ch) pitch (aref *mx-i2m-size* ch) size
                (aref *mx-i2m-linear* ch) (mxf :i2m launch-dma dst-memory-layout exec))
          (when (mx-is :i2m launch-dma dst-memory-layout blocklinear exec)
            (macrolet ((latch (reg)
                         `(let ((blk (,reg ch set-dst-block-size)))
                            (setf (aref *mx-i2m-x* ch) (,reg ch set-dst-origin-bytes-x)
                                  (aref *mx-i2m-y* ch) (,reg ch set-dst-origin-samples-y)
                                  (aref *mx-i2m-layer* ch) (,reg ch set-dst-layer)
                                  (aref *mx-i2m-width* ch) (,reg ch set-dst-width)
                                  (aref *mx-i2m-height* ch) (,reg ch set-dst-height)
                                  (aref *mx-i2m-blk* ch) (logior (mxf :i2m set-dst-block-size height blk)
                                                                 (ash (mxf :i2m set-dst-block-size depth blk) 4))))))
              (case e (0 (latch reg-3d)) (1 (latch reg-comp)) (otherwise (latch reg-i2m))))
            ;; the origin's fields: the 3D and compute classes' X is 20 bits and Y 16, the I2M class's 21 and 17
            ;; (ScarletNX takes the whole words)
            (setf (aref *mx-i2m-x* ch) (if (= e 2)
                                           (mxf :i2m set-dst-origin-bytes-x v (aref *mx-i2m-x* ch))
                                           (mxf :3d set-dst-origin-bytes-x v (aref *mx-i2m-x* ch)))
                  (aref *mx-i2m-y* ch) (if (= e 2)
                                           (mxf :i2m set-dst-origin-samples-y v (aref *mx-i2m-y* ch))
                                           (mxf :3d set-dst-origin-samples-y v (aref *mx-i2m-y* ch))))
            (when (or (> (logand (aref *mx-i2m-blk* ch) 15) 5) (> (ash (aref *mx-i2m-blk* ch) -4) 5))
              (setf (aref *mx-i2m-size* ch) 0)
              (mx-refuse-once 3))))))
  nil)

(defun mx-i2m-data (ch v)
  "a data word of channel CH's launch: its bytes, the low first, up to the bytes owed"
  (declare (type (unsigned-byte 32) ch v))
  (let ((off (aref *mx-i2m-off* ch)) (size (aref *mx-i2m-size* ch)))
    (declare (type (unsigned-byte 32) off size))
    (when (< off size)
      (let ((n (min 4 (- size off))) (len (aref *mx-i2m-len* ch)))
        (declare (type (unsigned-byte 32) n len))
        (dotimes (k n)
          (let* ((o (+ off k)) (line (floor o len)) (col (- o (* line len))))
            (declare (type (unsigned-byte 32) o line col))
            (mx-write8 (if (= (aref *mx-i2m-linear* ch) 1)
                           (+ (aref *mx-i2m-addr* ch) (* line (aref *mx-i2m-pitch* ch)) col)
                           (let ((blk (aref *mx-i2m-blk* ch)))
                             (declare (type (unsigned-byte 32) blk))
                             (wrap 64 (+ (aref *mx-i2m-addr* ch)
                                         (mx-bl-offset (wrap 32 (+ (aref *mx-i2m-x* ch) col))
                                                       (wrap 32 (+ (aref *mx-i2m-y* ch) line))
                                                       (aref *mx-i2m-layer* ch) (aref *mx-i2m-width* ch)
                                                       (aref *mx-i2m-height* ch) (logand blk 15) (ash blk -4))))))
                       (ldb (byte 8 (* 8 k)) v))))
        (setf (aref *mx-i2m-off* ch) (+ off n)))))
  nil)
