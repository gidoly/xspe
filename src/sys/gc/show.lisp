;;;; show.lisp - the GameCube through the presenter: the VI's picture shown.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only (XSPE_MACHINE_MAIN), after the presenter. The
;;;; picture the VI scans out (present.lisp), or the display copy GX keeps on
;;;; the GPU whose lines it is, becomes a picture of its size
;;;; (src/present/picture.lisp), blitted to the window or, offscreen, to the
;;;; image the device layer reads back and, with --dump-frames, writes as a
;;;; PPM. A VI that shows nothing shows black.

(in-package :sys.gc)

;; the presenter's picture from the XFB, hoisting VI geometry and decoding Y0 Cb Y1 Cr pairs per scanline
;; (gpuvk.lisp overrides GC-SHOW to show a kept GX display copy when one matches;
;; gpugen.lisp calls GC-SHOW-MEMORY directly)
(defun gc-show-memory ()
  (let* ((s (xfb-picture-size)) (w (logand s #xFFFF)) (h (ash s -16)))
    (declare (type u32 s w h))
    (if (or (= w 0) (= h 0) (/= (present:present-picture w h) 1))
        (present:present-show-black)
        (let* ((interlaced (vi-interlaced-p))
               (top (vi-xfb-address 0))
               (bot (if interlaced (vi-xfb-address 1) top))
               (stride (vi-stride-bytes))
               (w-pairs (ash w -1))
               (line-bytes (ash w-pairs 2))
               (odd-tail (= (logand w 1) 1))
               (row 0))
          (declare (type u32 top bot stride w-pairs line-bytes row))
          (dotimes (y h)
            (let* ((base (if (and interlaced (= (logand y 1) 1)) bot top))
                   (line (if interlaced (ash y -1) y))
                   (la (+ (the u64 base) (* (the u64 line) stride))))
              (declare (type u32 base line) (type u64 la))
              (if (and (< la #x100000000) (/= (gc-ram-span-p (wrap 32 la) line-bytes) 0))
                  (let ((p (wrap 32 la)) (x 0))
                    (declare (type u32 p x))
                    (gc-gx-touch-range p line-bytes)
                    (dotimes (k w-pairs)
                      (let* ((word (mem-read 32 p))
                             (b (- (the (signed-byte 32) (ldb (byte 8 16) word)) 128))
                             (r (- (the (signed-byte 32) (ldb (byte 8 0) word)) 128))
                             (cr-r (+ (* 409 r) 128))
                             (cg (- 128 (* 100 b) (* 208 r)))
                             (cb-b (+ (* 516 b) 128))
                             (c0 (* 298 (- (the (signed-byte 32) (ldb (byte 8 24) word)) 16)))
                             (c1 (* 298 (- (the (signed-byte 32) (ldb (byte 8 8) word)) 16)))
                             (px0 (logior (ash (xfb-clamp8 (ash (+ c0 cr-r) -8)) 24)
                                          (ash (xfb-clamp8 (ash (+ c0 cg) -8)) 16)
                                          (ash (xfb-clamp8 (ash (+ c0 cb-b) -8)) 8)
                                          #xFF))
                             (px1 (logior (ash (xfb-clamp8 (ash (+ c1 cr-r) -8)) 24)
                                          (ash (xfb-clamp8 (ash (+ c1 cg) -8)) 16)
                                          (ash (xfb-clamp8 (ash (+ c1 cb-b) -8)) 8)
                                          #xFF)))
                        (declare (type u32 word px0 px1)
                                 (type (signed-byte 32) b r cr-r cg cb-b c0 c1))
                        ;; #xRRGGBBAA to R G B A bytes (#xAABBGGRR)
                        (present:present-picture-put (+ row x) (bswap 32 px0))
                        (present:present-picture-put (+ row x 1) (bswap 32 px1))
                        (setq p (+ p 4) x (+ x 2))))
                    (when odd-tail
                      (present:present-picture-put (+ row (- w 1)) (bswap 32 (xfb-pixel (- w 1) y)))))
                  (dotimes (x w)
                    (present:present-picture-put (+ row x) (bswap 32 (xfb-pixel x y))))))
            (setq row (+ row w)))
          (present:present-show))))
  nil)

(defun run:machine-open ()
  ;; the Wii's SYSCONF sets IPL.AR = 1 (16:9 widescreen, src/sys/wii/ios_fs.lisp); the GameCube is 4:3
  (if (= +gc-wii+ 1)
      (present:present-video-mode 854 480 16 9)
      (present:present-video-mode 640 480 4 3))
  0)
