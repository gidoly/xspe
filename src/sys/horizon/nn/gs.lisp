;;;; gs.lisp - nn::gs::sdk's user image reads (nv12).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/gs.c and its gs.hook's gs family ([SCARLETNX]).
;;;;
;;;; ReadUserImageNv12 copies a rectangle of a pitch-linear NV12 image (a
;;;; type 0xA CpuUserImageDescriptor from native video decoding) into the
;;;; caller's luma and chroma buffers. The rectangle (x, y, width, height) is
;;;; passed after the eight register arguments as four 16-bit values in four
;;;; 8-byte stack slots at SP. UNVERIFIED.

(in-package :sys.horizon.nn)

(defconstant +gs-nv12-pitch-linear+ #xA)
(defconstant +gs-bad-descriptor+ #x100F3)

(declaim (type (unsigned-byte 8) *gs-unsupported-said*))
(defparameter *gs-unsupported-said* 0)

(defun gs-reset ()
  "reset nn::gs hook logging state"
  (setq *gs-unsupported-said* 0)
  nil)

(defun gs-read-nv12 (cpu dst-y pitch-y dst-uv pitch-uv descriptor src)
  "copy the pitch-linear NV12 rectangle on CPU's stack from SRC/DESCRIPTOR to DST-Y/DST-UV -> result (UNVERIFIED)"
  (declare (type a64 cpu) (type (unsigned-byte 64) dst-y pitch-y dst-uv pitch-uv descriptor src))
  (let* ((sp (aref (a64-x cpu) 31))
         (x (wr16 sp))
         (y (wr16 (+ sp 8)))
         (w (wr16 (+ sp 16)))
         (h (wr16 (+ sp 24)))
         (kind (wr8 descriptor)))
    (declare (type (unsigned-byte 64) sp)
             (type (unsigned-byte 32) x y w h)
             (type (unsigned-byte 8) kind))
    (when (/= kind +gs-nv12-pitch-linear+)
      (when (and (<= +gs-nv12-pitch-linear+ kind) (<= kind #x15) (= *gs-unsupported-said* 0))
        (setq *gs-unsupported-said* 1)
        (say 1 "nn::gs: ReadUserImageNv12 of descriptor type 0x" (hex kind 2) ": nothing read"))
      (return-from gs-read-nv12 +gs-bad-descriptor+))
    (let ((y-at (+ src (wr32 (+ descriptor 8))))
          (y-pitch (wr64 (+ descriptor #x10)))
          (c-at (+ src (wr32 (+ descriptor #x18))))
          (c-pitch (wr64 (+ descriptor #x20))))
      (declare (type (unsigned-byte 64) y-at y-pitch c-at c-pitch))
      (dotimes (r h)
        (mem-move (+ dst-y (* r pitch-y))
                  (+ y-at x (* (logand (+ y r) #xFFFF) y-pitch))
                  w))
      (when (>= h 2)
        (let ((ch (ash h -1))
              (cx (logand x #xFFFE))
              (cw (logand w #xFFFE))
              (cy (ash y -1)))
          (declare (type (unsigned-byte 32) ch cx cw cy))
          (dotimes (r ch)
            (mem-move (+ dst-uv (* r pitch-uv))
                      (+ c-at cx (* (logand (+ cy r) #xFFFF) c-pitch))
                      cw)))))
    0))

(defhook gs-read-user-image-nv12 "_ZN2nn2gs3sdk17ReadUserImageNv12EPvmmS2_mmRKNS_3gsv22CpuUserImageDescriptorEPKvtttt"
  :family gs :ret :u32
  :args ((dst-y :addr) (size-y :u64) (pitch-y :u64) (dst-uv :addr) (size-uv :u64) (pitch-uv :u64)
         (descriptor :addr) (src :addr))
  (gs-read-nv12 cpu dst-y pitch-y dst-uv pitch-uv descriptor src))
