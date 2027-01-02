;;;; tic_view_compat.lisp - Maxwell TIC header versions 0..7 and 3D-as-2D/1D view helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defun make-w8 (w0 w1 w2 w3 w4 w5 w6 w7)
  (let ((w (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
    (setf (aref w 0) w0 (aref w 1) w1 (aref w 2) w2 (aref w 3) w3
          (aref w 4) w4 (aref w 5) w5 (aref w 6) w6 (aref w 7) w7)
    w))

(defconstant +guest+ #x1000000000)
(defconstant +ch+ 2)
(maxwell-reset)
(gmmu-map 0 +guest+ #x100000 0)

(setf (reg-3d +ch+ set-tex-header-pool-a) 0
      (reg-3d +ch+ set-tex-header-pool-b) #x10000
      (reg-3d +ch+ set-tex-header-pool-c) 15)

;; 1) Header versions 0..4 are valid; 5..7 are unknown and rejected by mx-tic-version-ok-p and mx-tic-peek.
(dotimes (v 5)
  (assert (mx-tic-version-ok-p v)))
(dolist (v '(5 6 7))
  (assert (not (mx-tic-version-ok-p v))))

(let ((tics (list
              ;; v0: SELECT_ONE_D_BUFFER (type=6 one-d-buffer, R32 float, width=256, addr=#x100001234)
              (make-w8 #x7FF8F #x1234 #x000001 0 #x30000FF 0 0 0)
              ;; v1: SELECT_PITCH_COLOR_KEY (A8B8G8R8, pitch=512, addr=#x230001000)
              (make-w8 #x58D24908 #x30001000 #x200002 #x10 #x380003F #x8000001F 0 0)
              ;; v2: SELECT_PITCH (A8B8G8R8, pitch=512, addr=#x230002000)
              (make-w8 #x58D24908 #x30002000 #x400002 #x10 #x380003F #x8000001F 0 0)
              ;; v3: SELECT_BLOCKLINEAR (A8B8G8R8, addr=#x120001000)
              (make-w8 #x58D24908 #x20001000 #x600001 #x20 #x80003F #x8000001F 0 0)
              ;; v4: SELECT_BLOCKLINEAR_COLOR_KEY (A8B8G8R8, addr=#x120002000)
              (make-w8 #x58D24908 #x20002000 #x800001 #x20 #x80003F #x8000001F 0 0)
              ;; v5, v6, v7: unknown header versions
              (make-w8 #x58D24908 #x20003000 #xA00001 #x20 #x80003F #x8000001F 0 0)
              (make-w8 #x58D24908 #x20004000 #xC00001 #x20 #x80003F #x8000001F 0 0)
              (make-w8 #x58D24908 #x20005000 #xE00001 #x20 #x80003F #x8000001F 0 0)))
      (gfx *mx-gfx*)
      (ok-cnt 0)
      (peek-ok 0))
  (loop for tic in tics for idx from 0 do
    (dotimes (i 8)
      (wmem-write 32 (gmmu-translate (+ #x10000 (* idx 32) (* 4 i))) (aref tic i)))
    (let ((tok (mx-tic-texture gfx idx tic)))
      (multiple-value-bind (pok pcode pcomps paddr pswz) (mx-tic-peek +ch+ idx *mx-tic*)
        (declare (ignore pcomps pswz))
        (if (< idx 5)
            (progn
              (assert (= tok 1))
              (assert (and pok (/= pcode 0) (/= paddr 0)))
              (setq ok-cnt (+ ok-cnt 1) peek-ok (+ peek-ok 1)))
            (progn
              (assert (= tok 0))
              (assert (and (not pok) (= pcode 0) (= paddr 0))))))))
  (format t "tic-versions: ok=~D peek-ok=~D refused=~D~%" ok-cnt peek-ok *mx-tex-refused*))

;; 2) 3D A8B8G8R8 sRGB TIC (kind=2 d3) sampled as 1D/2D (dim=0/1) -> shared core:gfx 3D-as-2D slice view helpers.
(let* ((gfx *mx-gfx*)
       ;; 3D block-linear A8B8G8R8 sRGB, 32x32x8, 4 levels, at #x300000000
       (tic3d (make-w8 #x58D24908 #x0 #x600003 #x30000048 #x140001F #x8007001F 0 0))
       (d1 (gfx-code shade-dim dim-1d))
       (d2 (gfx-code shade-dim dim-2d))
       (d3 (gfx-code shade-dim dim-3d))
       (dc (gfx-code shade-dim dim-cube)))
  (assert (= (mx-tic-texture gfx 10 tic3d) 1))
  (assert (= (gs texture 10 kind) (gfx-code texture-kind d3)))
  (assert (= (gs texture 10 depth) 8))
  (assert (/= (gs texture 10 srgb) 0))
  (assert (gfx-texture-dim-2d-p d1))
  (assert (gfx-texture-dim-2d-p d2))
  (assert (not (gfx-texture-dim-2d-p d3)))
  (assert (not (gfx-texture-dim-2d-p dc)))
  (assert (gfx-texture-3d-as-2d-view-p t d1))
  (assert (gfx-texture-3d-as-2d-view-p t d2))
  (assert (gfx-texture-3d-as-2d-view-p t d1 nil))
  (assert (gfx-texture-3d-as-2d-view-p t d2 nil))
  ;; Depth 3D images omit VK_IMAGE_CREATE_2D_ARRAY_COMPATIBLE_BIT (VUID-06728), so never allow 3D-as-2D.
  (assert (not (gfx-texture-3d-as-2d-view-p t d1 t)))
  (assert (not (gfx-texture-3d-as-2d-view-p t d2 t)))
  (assert (not (gfx-texture-3d-as-2d-view-p t d3)))
  (assert (not (gfx-texture-3d-as-2d-view-p t dc)))
  (assert (not (gfx-texture-3d-as-2d-view-p nil d2)))
  ;; Texcache layout key separates 2D vs 3D (bit 7) while preserving layout bits 0..6.
  (let ((bl (gfx-code texture-layout block-linear)))
    (assert (= (gfx-texcache-layout-key bl nil) bl))
    (assert (= (gfx-texcache-layout-key bl t) (logior bl #x80)))
    (assert (/= (gfx-texcache-layout-key bl nil) (gfx-texcache-layout-key bl t))))
  (assert (= (gfx-texture-3d-slice-layers 8 0 0) 1))
  (assert (= (gfx-texture-3d-slice-layers 8 0 1) 8))
  (assert (= (gfx-texture-3d-slice-layers 8 1 1) 4))
  (assert (= (gfx-texture-3d-slice-layers 8 5 1) 1))
  (format t "3d-as-2d: kind=~D depth=~D srgb=~D l0=~D l1=~D l5=~D~%"
          (gs texture 10 kind) (gs texture 10 depth) (gs texture 10 srgb)
          (gfx-texture-3d-slice-layers 8 0 0)
          (gfx-texture-3d-slice-layers 8 1 1)
          (gfx-texture-3d-slice-layers 8 5 1)))
(format t "PASS~%")
