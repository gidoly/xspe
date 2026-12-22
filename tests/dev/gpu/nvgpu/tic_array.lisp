;;;; tic_array.lisp - array/cube texture decoding, mip clamping, base-level, border, and shadow-array TSC tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defun mk-tic (w0 w1 w2 w3 w4 w5 w6 w7)
  (let ((a (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
    (setf (aref a 0) w0 (aref a 1) w1 (aref a 2) w2 (aref a 3) w3
          (aref a 4) w4 (aref a 5) w5 (aref a 6) w6 (aref a 7) w7)
    a))

(defun check-eq (label got want)
  (unless (= got want)
    (error "~A: got ~D want ~D" label got want)))

(let ((gfx *mx-gfx*)
      (cmp-tsc (mk-tic (ash 1 9) 0 0 0 0 0 0 0)))
  ;; ONE_D_ARRAY (type=4): width=32, height field ignored (1), depth=5 -> layers=5, d2-array
  (let ((t-1da (mk-tic #x58D24908 0 #x600000 0 (logior (ash 4 23) 31) (logior (ash 4 16) 7) 0 0)))
    (check-eq "1da-ok" (mx-tic-texture gfx 0 t-1da) 1)
    (check-eq "1da-kind" (gs texture 0 kind) (gfx-code texture-kind d2-array))
    (check-eq "1da-w" (gs texture 0 width) 32)
    (check-eq "1da-h" (gs texture 0 height) 1)
    (check-eq "1da-d" (gs texture 0 depth) 1)
    (check-eq "1da-layers" (gs texture 0 layers) 5)
    (check-eq "1da-base-layer" (gs texture 0 base-layer) 0)
    (mx-tsc-sampler gfx 0 cmp-tsc)
    (check-eq "1da-shadow" (gs texture 0 kind) (gfx-code texture-kind d2-array-shadow))
    (mx-tsc-sampler gfx 0 cmp-tsc)
    (check-eq "1da-shadow-idem" (gs texture 0 kind) (gfx-code texture-kind d2-array-shadow)))

  ;; TWO_D_ARRAY (type=5): 16x8, 4 layers, max-mip=15 clamped to 5 (16->8->4->2->1), res-view-min-mip=2, border-sampler-color
  (let ((t-2da (mk-tic #x58D24908 0 #x600000 (ash 15 28)
                       (logior (ash (mxtv :tic-bl border-size border-sampler-color) 29) (ash 5 23) 15)
                       (logior (ash 3 16) 7)
                       0 2)))
    (check-eq "2da-ok" (mx-tic-texture gfx 1 t-2da) 1)
    (check-eq "2da-kind" (gs texture 1 kind) (gfx-code texture-kind d2-array))
    (check-eq "2da-layers" (gs texture 1 layers) 4)
    (check-eq "2da-levels" (gs texture 1 levels) 5)
    (check-eq "2da-base-lvl" (gs texture 1 base-level) 2)
    (check-eq "2da-border" (gs texture 1 border) 0))

  ;; CUBEMAP (type=3): layers=6, shadow -> cube-shadow
  (let ((t-cube (mk-tic #x58D24908 0 #x600000 0 (logior (ash 3 23) 15) 15 0 0)))
    (check-eq "cube-ok" (mx-tic-texture gfx 2 t-cube) 1)
    (check-eq "cube-kind" (gs texture 2 kind) (gfx-code texture-kind cube))
    (check-eq "cube-layers" (gs texture 2 layers) 6)
    (check-eq "cube-border" (gs texture 2 border) 1)
    (mx-tsc-sampler gfx 2 cmp-tsc)
    (check-eq "cube-shadow" (gs texture 2 kind) (gfx-code texture-kind cube-shadow)))

  ;; CUBEMAP_ARRAY (type=8): depth-minus-one=2 -> 3 cubes -> layers=18, shadow -> cube-array-shadow
  (let ((t-ca (mk-tic #x58D24908 0 #x600000 0 (logior (ash 8 23) 15) (logior (ash 2 16) 15) 0 0)))
    (check-eq "ca-ok" (mx-tic-texture gfx 3 t-ca) 1)
    (check-eq "ca-kind" (gs texture 3 kind) (gfx-code texture-kind cube-array))
    (check-eq "ca-layers" (gs texture 3 layers) 18)
    (mx-tsc-sampler gfx 3 cmp-tsc)
    (check-eq "ca-shadow" (gs texture 3 kind) (gfx-code texture-kind cube-array-shadow))
    (mx-tsc-sampler gfx 3 cmp-tsc)
    (check-eq "ca-shadow-idem" (gs texture 3 kind) (gfx-code texture-kind cube-array-shadow)))

  ;; ONE_D (type=0): height=1, layers=1
  (let ((t-1d (mk-tic #x58D24908 0 #x600000 0 (logior (ash 0 23) 63) 15 0 0)))
    (check-eq "1d-ok" (mx-tic-texture gfx 4 t-1d) 1)
    (check-eq "1d-h" (gs texture 4 height) 1)
    (check-eq "1d-layers" (gs texture 4 layers) 1))

  ;; All-zero TIC resets stale layers/base-level/border from prior state on unit 1
  (check-eq "zero-ok" (mx-tic-texture gfx 1 (mk-tic 0 0 0 0 0 0 0 0)) 1)
  (check-eq "zero-layers" (gs texture 1 layers) 1)
  (check-eq "zero-base-lvl" (gs texture 1 base-level) 0)
  (check-eq "zero-border" (gs texture 1 border) 0))

(format t "PASS~%")
