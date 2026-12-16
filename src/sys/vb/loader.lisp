;;;; loader.lisp - Virtual Boy ROM loader (.vb raw power-of-2 mirrored at FFFFFFE0h..FFFFFFFFh reset vector).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.vb)

(defun vb-calc-rom-mask (size)
  (declare (type u32 size))
  (let ((s (min +rom-max+ (max 2048 size)))
        (pow2 1))
    (declare (type u32 s pow2))
    (loop
      (when (>= pow2 s) (return (- pow2 1)))
      (setq pow2 (wrap 32 (* pow2 2))))))

(defun rom-parse-bytes (buf size)
  (declare (type u32 buf size))
  (if (or (< size 16) (> size +rom-max+))
      fmt-e-format
      (let ((mask (vb-calc-rom-mask size)))
        (declare (type u32 mask))
        (dotimes (i (+ mask 1))
          (mem-write 8 (+ +rom+ i) (if (< i size) (mem-read 8 (+ buf i)) 0)))
        (setq *rom-size* size
              *rom-mask* mask
              *entry-pc* #xFFFFFFF0)
        0)))

(defun rom-load (path-arg)
  (declare (type u32 path-arg))
  (let ((buf 0))
    (declare (type u32 buf))
    (arg-file-load (size path-arg (setq buf (stage-alloc size)) 16 +rom-max+)
                   "vb" "the Virtual Boy ROM"
      (rom-parse-bytes buf size))))
