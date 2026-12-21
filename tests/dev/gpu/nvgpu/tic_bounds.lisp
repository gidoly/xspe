;;;; tic_bounds.lisp - Maxwell TIC/TSC pool bounds, colour-key header versions, and component data-type checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defun make-w8 (w0 w1 w2 w3 w4 w5 w6 w7)
  (let ((w (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
    (setf (aref w 0) w0 (aref w 1) w1 (aref w 2) w2 (aref w 3) w3
          (aref w 4) w4 (aref w 5) w5 (aref w 6) w6 (aref w 7) w7)
    w))

(defun make-w0 (comps rt gt bt at xs ys zs ws)
  (logior comps (ash rt 7) (ash gt 10) (ash bt 13) (ash at 16)
          (ash xs 19) (ash ys 22) (ash zs 25) (ash ws 28)))

(defconstant +guest+ #x1000000000)
(defconstant +ch+ 2)
(maxwell-reset)
(gmmu-map 0 +guest+ #x100000 0)

;;; Write a valid 2D BL A8B8G8R8 TIC at header pool index 1 (#x10000) and a custom TSC at sampler pool index 1 (#x20000).
(let ((tic (make-w8 #x58D24908 #x23456000 #x600001 #x80000010 #xC000FF #x8000007F 0 #x80))
      (tsc (make-w8 #x700088 #x1E800E2 #xD00000 0 0 0 0 0)))
  (dotimes (i 8)
    (wmem-write 32 (gmmu-translate (+ #x10000 (* 1 32) (* 4 i))) (aref tic i))
    (wmem-write 32 (gmmu-translate (+ #x20000 (* 1 32) (* 4 i))) (aref tsc i))))
(setf (reg-3d +ch+ set-tex-header-pool-a) 0 (reg-3d +ch+ set-tex-header-pool-b) #x10000
      (reg-3d +ch+ set-tex-header-pool-c) 3
      (reg-3d +ch+ set-tex-sampler-pool-a) 0 (reg-3d +ch+ set-tex-sampler-pool-b) #x20000
      (reg-3d +ch+ set-tex-sampler-pool-c) 2)

(let ((gfx *mx-gfx*))
  ;; 1) TIC in-range (1), TSC out-of-range (5 > 2): keeps valid texture, uses default sampler, 0 refusals.
  (let ((ok (mx-derive-texture +ch+ 0 (logior 1 (ash 5 20)))))
    (assert (= ok 1))
    (assert (= (gs texture 0 enable) 1))
    (assert (= (gs texture 0 address) #x123456000))
    (assert (= (gs texture 0 width) 256))
    (assert (= (gs sampler 0 address-u) (gfx-code address-mode repeat)))
    (assert (= (gs sampler 0 mipmap-mode) (gfx-code mipmap-mode none)))
    (format t "tsc-oob: ok=~D addr=~X w=~D au=~D mip=~D~%"
            ok (gs texture 0 address) (gs texture 0 width)
            (gs sampler 0 address-u) (gs sampler 0 mipmap-mode)))

  ;; 2) TIC out-of-range (9 > 3), TSC in-range (1): yields 1x1 zero-swizzled null texture + valid TSC, 0 refusals.
  (let ((ok (mx-derive-texture +ch+ 1 (logior 9 (ash 1 20)))))
    (assert (= ok 1))
    (assert (= (gs texture 1 enable) 1))
    (assert (= (gs texture 1 address) 0))
    (assert (= (gs texture 1 width) 1))
    (assert (= (gs texture 1 swizzle-r) (gfx-code component-swizzle zero)))
    (assert (= (gs sampler 1 address-v) (gfx-code address-mode mirrored-repeat)))
    (assert (= (gs sampler 1 address-w) (gfx-code address-mode clamp-to-edge)))
    (format t "tic-oob: ok=~D addr=~X w=~D swzr=~D av=~D aw=~D~%"
            ok (gs texture 1 address) (gs texture 1 width)
            (gs texture 1 swizzle-r) (gs sampler 1 address-v) (gs sampler 1 address-w)))

  ;; 3) Both TIC and TSC out-of-range: null texture + default sampler, 0 refusals.
  (let ((ok (mx-derive-texture +ch+ 2 (logior 99 (ash 77 20)))))
    (assert (= ok 1))
    (assert (= (gs texture 2 enable) 1))
    (assert (= (gs texture 2 address) 0))
    (assert (= (gs sampler 2 address-u) (gfx-code address-mode repeat)))
    (format t "both-oob: ok=~D addr=~X au=~D~%"
            ok (gs texture 2 address) (gs sampler 2 address-u)))

  ;; 4) Pool base VA = 0 (unmapped): safe zero fallback, 0 refusals.
  (setf (reg-3d +ch+ set-tex-header-pool-b) 0)
  (let ((ok (mx-derive-texture +ch+ 3 (logior 1 (ash 1 20)))))
    (assert (= ok 1))
    (assert (= (gs texture 3 address) 0))
    (format t "pool-va0: ok=~D addr=~X~%" ok (gs texture 3 address)))
  (setf (reg-3d +ch+ set-tex-header-pool-b) #x10000)

  ;; 5) Colour-key header versions: 4 (SELECT_BLOCKLINEAR_COLOR_KEY) and 1 (SELECT_PITCH_COLOR_KEY) succeed; 5 refused.
  (let ((bl-ck (make-w8 #x58D24908 #x20001000 #x800001 #x20 #x80003F #x8000001F 0 0))
        (pt-ck (make-w8 #x58D24908 #x30001000 #x200002 #x10 #x380003F #x8000001F 0 0))
        (bad-hv (make-w8 #x58D24908 #x20001000 #xA00001 #x20 #x80003F #x8000001F 0 0)))
    (assert (= (mx-tic-texture gfx 4 bl-ck) 1))
    (assert (= (gs texture 4 layout) (gfx-code texture-layout block-linear)))
    (assert (= (gs texture 4 address) #x120001000))
    (assert (= (mx-tic-texture gfx 5 pt-ck) 1))
    (assert (= (gs texture 5 layout) (gfx-code texture-layout linear)))
    (assert (= (gs texture 5 address) #x230001000))
    (assert (= (gs texture 5 pitch) 512))
    ;; Also check mx-tic-peek decodes block-linear colour-key address with bits 31:9.
    (dotimes (i 8) (wmem-write 32 (gmmu-translate (+ #x10000 (* 2 32) (* 4 i))) (aref bl-ck i)))
    (multiple-value-bind (pok pcode pcomps paddr pswz) (mx-tic-peek +ch+ 2 *mx-tic*)
      (declare (ignore pcode pcomps pswz))
      (assert (and pok (= paddr #x120001000))))
    (assert (= (mx-tic-texture gfx 6 bad-hv) 0))
    (format t "color-key: bl=~X pt=~X pitch=~D bad-refused=~D~%"
            (gs texture 4 address) (gs texture 5 address) (gs texture 5 pitch) *mx-tex-refused*))

  ;; 6) Mixed component data types:
  ;;    a) G8R24 (#x0D) with R=UNORM(2), G=UINT(4) -> accepted
  ;;    b) G24R8 (#x0E) with R=UINT(4), G=UNORM(2) -> accepted
  ;;    c) R32 (#x0F) with R=FLOAT(7), G=B=A=0 -> accepted
  ;;    d) R16_G16 (#x0C) with R=G=FLOAT(7), B=A=0 -> accepted
  ;;    e) X8B8G8R8 (#x07) with R=G=B=UNORM(2), A=0 -> accepted
  ;;    f) A8B8G8R8 (#x08) with R=G=B=UNORM(2), A=UINT(4), swizzle=(R,G,B,ONE_FLOAT) -> accepted
  ;;    g) A8B8G8R8 (#x08) with R=UNORM(2), G=UNORM_FORCE_FP16(6), B=A=UNORM(2), swizzle=(R,G,B,A) -> accepted
  ;;    h) A8B8G8R8 (#x08) with R=UNORM(2), G=SNORM(1), B=A=UNORM(2), swizzle=(R,G,B,A) -> STILL refused
  (let ((g8r24 (make-w8 (make-w0 #x0D 2 4 0 0 2 2 2 2) #x1000 #x600000 0 #x80000F #x8000000F 0 0))
        (g24r8 (make-w8 (make-w0 #x0E 4 2 0 0 2 2 2 2) #x1000 #x600000 0 #x80000F #x8000000F 0 0))
        (r32   (make-w8 (make-w0 #x0F 7 0 0 0 2 0 0 7) #x1000 #x600000 0 #x80000F #x8000000F 0 0))
        (rg16  (make-w8 (make-w0 #x0C 7 7 0 0 2 3 0 7) #x1000 #x600000 0 #x80000F #x8000000F 0 0))
        (xrgb  (make-w8 (make-w0 #x07 2 2 2 0 2 3 4 7) #x1000 #x600000 0 #x80000F #x8000000F 0 0))
        (swza  (make-w8 (make-w0 #x08 2 2 2 4 2 3 4 7) #x1000 #x600000 0 #x80000F #x8000000F 0 0))
        (fp16  (make-w8 (make-w0 #x08 2 6 2 2 2 3 4 5) #x1000 #x600000 0 #x80000F #x8000000F 0 0))
        (badm  (make-w8 (make-w0 #x08 2 1 2 2 2 3 4 5) #x1000 #x600000 0 #x80000F #x8000000F 0 0)))
    (assert (= (mx-tic-texture gfx 7 g8r24) 1))
    (assert (= (mx-tic-texture gfx 8 g24r8) 1))
    (assert (= (mx-tic-texture gfx 9 r32) 1))
    (assert (= (mx-tic-texture gfx 10 rg16) 1))
    (assert (= (mx-tic-texture gfx 11 xrgb) 1))
    (assert (= (mx-tic-texture gfx 12 swza) 1))
    (assert (= (mx-tic-texture gfx 13 fp16) 1))
    (assert (= (mx-tic-texture gfx 14 badm) 0))
    (format t "mixed-types: ok=7 bad-refused=~D~%" *mx-tex-refused*)))

(format t "PASS~%")
