;;;; gpushow.lisp - the DS's two screens through the presenter: one picture of 256 x 384, the upper screen above.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only, after the presenter (as src/sys/ps1/show.lisp
;;;; is). The frame is the display's own (gpu.lisp: the 2D engines' lines,
;;;; the 3D picture as the processor draws it), 6 bits a channel, widened
;;;; to 8 as the console's LCD has no such step: c << 2 | c >> 4, as
;;;; [SCARLETNX-NDSGPU]'s compose.comp does. The 3D engine's polygons are
;;;; not drawn by the presenter on the GPU: the abstract state's draws with
;;;; rules nds-spans, the toon texture functions, fog source depth-table
;;;; and the polygon IDs have no presenter path yet (a gap, said here once).

(in-package :sys.nds)

(declaim (type u8 *gx-raster-said*))
(defvar *gx-raster-said* 0)

(defun c6to8 (c) (declare (type u32 c)) (logior (ash c 2) (ash c -4)))

(defun nds-gpu-show ()
  (when (= *gx-raster-said* 0)
    (setq *gx-raster-said* 1)
    (host-write-string "nds: the 3D engine's draws are not described for the presenter (rules nds-spans); the processor draws the picture")
    (host-newline))
  (if (/= (present:present-picture 256 384) 1)
      (present:present-show-black)
      (progn
        (dotimes (i 98304)
          (let ((c (aref *nds-frame* i)))
            (declare (type u32 c))
            (present:present-picture-put i (logior #xFF000000 (c6to8 (bit-field c 0 8)) (ash (c6to8 (bit-field c 8 8)) 8)
                                                   (ash (c6to8 (bit-field c 16 8)) 16)))))
        (present:present-show)))
  nil)
