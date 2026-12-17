;; The GPU's formats (src/dev/gpu/nvgpu/fmtdef.lisp, src/dev/gpu/nvgpu/format.lisp, src/dev/gpu/nvgpu/gen/formats.lisp): each format's block through the
;; run-time lookups, against the sizes that ScarletNX's renderer gives the same codes ([SCARLETNX]
;; src/nx/gpu/vk/format.c: rt_format's, vk_zt_format's and tic_format's bytes for each texel or block, and TC's
;; and TA's blocks). A line ends "ok" when the two agree, "differs" when they do not, and "-" when ScarletNX gives
;; the code no size. Then a row's bytes for some widths.

(in-package :dev.gpu.nvgpu)

;; ScarletNX's sizes: (code bytes) for a texel, or (code bytes w h) for a block
(defparameter *snx-color*
  '((#xC0 16) (#xC1 16) (#xC2 16) (#xC3 16) (#xC4 16) (#xC5 16) (#xC6 8) (#xC7 8) (#xC8 8) (#xC9 8) (#xCA 8)
    (#xCB 8) (#xCC 8) (#xCD 8) (#xCE 8) (#xCF 4) (#xD0 4) (#xD1 4) (#xD2 4) (#xD5 4) (#xD6 4) (#xD7 4) (#xD8 4)
    (#xD9 4) (#xDA 4) (#xDB 4) (#xDC 4) (#xDD 4) (#xDE 4) (#xDF 4) (#xE0 4) (#xE3 4) (#xE4 4) (#xE5 4) (#xE6 4)
    (#xE7 4) (#xE8 2) (#xE9 2) (#xEA 2) (#xEB 2) (#xEC 2) (#xED 2) (#xEE 2) (#xEF 2) (#xF0 2) (#xF1 2) (#xF2 2)
    (#xF3 1) (#xF4 1) (#xF5 1) (#xF6 1) (#xF8 2) (#xF9 4) (#xFA 4)))
(defparameter *snx-zeta* '((#x0A 4) (#x13 2) (#x14 4) (#x15 4) (#x16 4) (#x17 1) (#x18 4) (#x19 8)))
(defparameter *snx-texture*
  '((#x01 16) (#x02 12) (#x03 8) (#x04 8) (#x07 4) (#x08 4) (#x09 4) (#x06 8 4 4) (#x0A 8 4 4) (#x0B 16 4 4)
    (#x19 8 4 4) (#x1A 16 4 4) (#x0C 4) (#x0F 4) (#x12 2) (#x13 2) (#x14 2) (#x15 2) (#x18 2) (#x1B 2) (#x1C 1)
    (#x1D 1) (#x20 4) (#x21 4) (#x24 8 4 4) (#x25 16 4 4) (#x26 16 4 4) (#x27 8 4 4) (#x28 16 4 4) (#x17 16 4 4)
    (#x10 16 4 4) (#x11 16 4 4) (#x40 16 4 4) (#x50 16 5 4) (#x41 16 5 5) (#x51 16 6 5) (#x42 16 6 6)
    (#x55 16 8 5) (#x52 16 8 6) (#x44 16 8 8) (#x56 16 10 5) (#x57 16 10 6) (#x53 16 10 8) (#x45 16 10 10)
    (#x54 16 12 10) (#x46 16 12 12) (#x0D 4) (#x0E 4) (#x29 4) (#x2A 4) (#x2B 4) (#x2F 4) (#x30 8) (#x3A 2)))

(defvar *agree* 0)
(defvar *differ* 0)
(defun show (kind code name bw bh bits bytes snx)
  (format t "~A ~2,'0X ~(~A~): ~Dx~D ~D bits ~D bytes" kind code name bw bh bits bytes)
  (cond ((null snx) (format t " -~%"))
        ((and (= bytes (second snx)) (= bw (or (third snx) 1)) (= bh (or (fourth snx) 1)))
         (incf *agree*) (format t " ok~%"))
        (t (incf *differ*) (format t " differs: ScarletNX ~D bytes ~Dx~D~%" (second snx) (or (third snx) 1)
                                    (or (fourth snx) 1)))))

(dolist (f (mx-formats-of :texture))
  (let ((c (second f)))
    (show "texture" c (first f) (mx-tex-bw c) (mx-tex-bh c) (mx-tex-bits c) (mx-tex-bytes c) (assoc c *snx-texture*))))
(dolist (f (mx-formats-of :color))
  (let ((c (second f)))
    (show "color" c (first f) (mx-color-bw c) (mx-color-bh c) (mx-color-bits c) (mx-color-bytes c)
          (assoc c *snx-color*))))
(dolist (f (mx-formats-of :zeta))
  (let ((c (second f)))
    (show "zeta" c (first f) (mx-zeta-bw c) (mx-zeta-bh c) (mx-zeta-bits c) (mx-zeta-bytes c) (assoc c *snx-zeta*))))
(format t "agree ~D, differ ~D, of ScarletNX's ~D sizes~%" *agree* *differ*
        (+ (length *snx-texture*) (length *snx-color*) (length *snx-zeta*)))

;; a code that names no format, and a row's bytes
(format t "no format: texture 0 ~D, color 0 ~D, zeta 0 ~D~%" (mx-tex-bits 0) (mx-color-bits 0) (mx-zeta-bits 0))
(format t "rows: dxt1 13 wide ~D, astc 10x8 25 wide ~D, r32-g32-b32 7 wide ~D, g8b8g8r8 5 wide ~D, r1 64 wide ~D~%"
        (mx-tex-row-bytes (mx-format :texture dxt1) 13) (mx-tex-row-bytes (mx-format :texture astc-2d-10x8) 25)
        (mx-tex-row-bytes (mx-format :texture r32-g32-b32) 7) (mx-tex-row-bytes (mx-format :texture g8b8g8r8) 5)
        (mx-tex-row-bytes (mx-format :texture r1) 64))
(format t "block rows: dxt1 13 high ~D, astc 10x8 17 high ~D~%" (mx-tex-block-rows (mx-format :texture dxt1) 13)
        (mx-tex-block-rows (mx-format :texture astc-2d-10x8) 17))
