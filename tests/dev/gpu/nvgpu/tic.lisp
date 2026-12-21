;; The texture headers and samplers (src/dev/gpu/nvgpu/tic.lisp, gen/tex.lisp) on hand-built words: each
;; descriptor's raw fields, then what the abstract state's texture and sampler units become. The lines before
;; "kit:" are those that txref.c prints from ScarletNX's tic_decode and tsc_decode (descriptor.h) for the same
;; words (maxwell_tex_scarletnx); the rest are this test's own. The words were encoded from the field table of
;; clb197tex.h ([OPENGPUDOC]); the comment of each says what it holds. A block linear header's word 1 has its low
;; 9 bits clear and each magnification filter fits 2 bits, where ScarletNX's reading is wider (tic.lisp).

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

;;; the case {
;;; each entry: a texture header's 8 words, then a sampler's 8 words
(defparameter *descriptors*
 '(
;;; 2D block linear A8B8G8R8 sRGB, 256 x 128, 9 levels, blocks 4 GOBs high, at #x1_2345_6000; repeat, mirrored, clamp to edge; linear, linear, linear; 16x; bias -1.5; lod 0 to 13
  (#x58D24908 #x23456000 #x600001 #x80000010 #xC000FF #x8000007F #x0 #x80
   #x700088 #x1E800E2 #xD00000 #x0 #x0 #x0 #x0 #x0)
;;; 2D pitch R16_G16 float, 100 x 50, pitch 256, no mipmap, swizzle R G 0 1, at #x2_0000_1000; border on each axis; point, point, no mipmap; border colour 1.0 0.5 0.25 1.0; unnormalised coordinates forced
  (#x70D7FF8C #x1000 #x400002 #x8 #x3800063 #x80000031 #x0 #x0
   #xDB #x2000051 #x0 #x0 #x3F800000 #x3F000000 #x3E800000 #x3F800000)
;;; 3D block linear R8, 32 x 32 x 8, blocks 2 GOBs high and 2 deep, at #x3_0000_0000; GL clamp, mirror once to edge, mirror once to border; point mipmaps; a minimum reduction (said once)
  (#x6012491D #x0 #x600003 #x48 #x100001F #x8007001F #x0 #x0
   #x1AC #x491 #x0 #x0 #x0 #x0 #x0 #x0)
;;; cube block linear DXT1, 64 x 64, 7 levels, at #x3_1000_0000; mirror once GL clamp; a VCAA 4-tap magnification (said once), anisotropic minification; lod 1.0 to 6.0
  (#x58D24924 #x10000000 #x600003 #x60000000 #x180003F #x8000003F #x0 #x60
   #x2001FF #xF3 #x600100 #x0 #x0 #x0 #x0 #x0)
;;; 2D block linear Z24S8 (R unorm, G uint), 128 x 128, sampled with a depth compare: d2-shadow; clamp to edge; compare LEQUAL; linear
  (#x24949129 #x20000000 #x600003 #x20 #x80007F #x8000007F #x0 #x0
   #xE92 #x62 #x0 #x0 #x0 #x0 #x0 #x0)
;;; refused: a 2D array; zero
  (#x58D24908 #x0 #x600000 #x0 #x280000F #x8003000F #x0 #x0
   #x0 #x0 #x0 #x0 #x0 #x0 #x0 #x0)
;;; one-D buffer (header-version 0), 1024 x 1 linear at #x4000; zero sampler
  (#x7FF8F #x4000 #x0 #x0 #x30003FF #x0 #x0 #x0
   #x0 #x0 #x0 #x0 #x0 #x0 #x0 #x0)
;;; refused: R unorm and G snorm; zero
  (#x58D24508 #x0 #x600000 #x0 #x800007 #x80000007 #x0 #x0
   #x0 #x0 #x0 #x0 #x0 #x0 #x0 #x0)
;;; refused: ETC2_RGB, a format with no description; zero
  (#x58D24906 #x0 #x600000 #x0 #x800007 #x80000007 #x0 #x0
   #x0 #x0 #x0 #x0 #x0 #x0 #x0 #x0)
;;; refused: 2 x 2 samples; zero
  (#x58D24908 #x0 #x600000 #x0 #x800007 #x80000007 #x0 #x200
   #x0 #x0 #x0 #x0 #x0 #x0 #x0 #x0)
  ))
;;; }

(defun words (list)
  (let ((w (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
    (loop for x in list for i from 0 do (setf (aref w i) x))
    w))

;; the raw fields, as txref.c prints ScarletNX's
(defun raw (tic tsc)
  (let ((version (mxt :tic-bl tic header-version)))
    (format t "tic address ~X header ~D width ~D height ~D depth ~D type ~D srgb ~D levels ~D bh ~D bd ~D pitch ~D ~
               msaa ~D view ~D ~D~%"
            (cond ((= version 3) (logior (ash (mxt :tic-bl tic address-bits47to32) 32)
                                         (ash (mxt :tic-bl tic address-bits31to9) 9)))
                  ((= version 2) (logior (ash (mxt :tic-pitch tic address-bits47to32) 32)
                                         (ash (mxt :tic-pitch tic address-bits31to5) 5)))
                  (t (logior (ash (mxt :tic-1d tic address-bits47to32) 32) (mxt :tic-1d tic address-bits31to0))))
            version (+ 1 (mxt :tic-bl tic width-minus-one)) (+ 1 (mxt :tic-bl tic height-minus-one))
            (+ 1 (mxt :tic-bl tic depth-minus-one)) (mxt :tic-bl tic texture-type) (mxt :tic-bl tic s-r-g-b-conversion)
            (+ 1 (mxt :tic-bl tic max-mip-level)) (mxt :tic-bl tic gobs-per-block-height)
            (mxt :tic-bl tic gobs-per-block-depth) (ash (mxt :tic-pitch tic pitch-bits20to5) 5)
            (mxt :tic-bl tic multi-sample-count) (mxt :tic-bl tic res-view-min-mip-level)
            (mxt :tic-bl tic res-view-max-mip-level)))
  (format t "tsc wrap ~D ~D ~D compare ~D ~D aniso ~D mag ~D min ~D mip ~D red ~D bias ~D lod ~D ~D border ~X ~X ~X ~X~%"
          (mxt :tsc tsc address-u) (mxt :tsc tsc address-v) (mxt :tsc tsc address-p) (mxt :tsc tsc depth-compare)
          (mxt :tsc tsc depth-compare-func) (mxt :tsc tsc max-anisotropy) (mxt :tsc tsc mag-filter)
          (mxt :tsc tsc min-filter) (mxt :tsc tsc mip-filter) (mxt :tsc tsc reduction-filter)
          (sext 13 (mxt :tsc tsc mip-lod-bias)) (mxt :tsc tsc min-lod-clamp) (mxt :tsc tsc max-lod-clamp)
          (mxt :tsc tsc border-color-r) (mxt :tsc tsc border-color-g) (mxt :tsc tsc border-color-b)
          (mxt :tsc tsc border-color-a)))

(dolist (d *descriptors*)
  (raw (words (subseq d 0 8)) (words (subseq d 8 16))))
(format t "kit:~%")

;; a float in thousandths
(defun m (x) (round (* x 1000)))

;; unit U of the state, as the presenter reads it
(defun unit (gfx u ok)
  (if (= (gs texture u enable) 0)
      (format t "unit ~D refused (~D)~%" u ok)
      (format t "unit ~D kind ~D format ~X (key ~X) address ~X layout ~D tile ~X pitch ~D size ~D ~D ~D levels ~D ~
                 swizzle ~D ~D ~D ~D srgb ~D unnormalized ~D~%"
              u (gs texture u kind) (gs texture u format) (mx-texfmt-gpu (gs texture u format)) (gs texture u address)
              (gs texture u layout) (gs texture u tile-mode) (gs texture u pitch) (gs texture u width)
              (gs texture u height) (gs texture u depth) (gs texture u levels) (gs texture u swizzle-r)
              (gs texture u swizzle-g) (gs texture u swizzle-b) (gs texture u swizzle-a) (gs texture u srgb)
              (gs texture u unnormalized)))
;; the floats in thousandths
  (format t "sampler ~D address ~D ~D ~D compare ~D ~D filter ~D ~D ~D lod ~D ~D ~D anisotropy ~D ~
             border ~D ~D ~D ~D~%"
          u (gs sampler u address-u) (gs sampler u address-v) (gs sampler u address-w) (gs sampler u compare-enable)
          (gs sampler u compare) (gs sampler u mag-filter) (gs sampler u min-filter) (gs sampler u mipmap-mode)
          (m (gs sampler u lod-bias)) (m (gs sampler u min-lod)) (m (gs sampler u max-lod)) (m (gs sampler u anisotropy))
          (m (gs sampler u border-r)) (m (gs sampler u border-g)) (m (gs sampler u border-b)) (m (gs sampler u border-a))))

(let ((gfx *mx-gfx*))
  (loop for d in *descriptors* for u from 0
        do (let ((ok (mx-tic-texture gfx u (words (subseq d 0 8)))))
             (mx-tsc-sampler gfx u (words (subseq d 8 16)))
             (unit gfx u ok))))
(format t "derived ~D refused ~D~%" *mx-tex-derived* *mx-tex-refused*)

;;; through the pools of a channel: the first entry's header at index 5 of the header pool at GPU #x10000 (largest
;;; index 7), its sampler at index 2 of the sampler pool at #x20000 (largest 3); a handle of header 5 and sampler 2
;;; (bits 31:20), then with SET_SAMPLER_BINDING VIA_HEADER_BINDING (sampler 5: past the largest -> default sampler)
(defconstant +guest+ #x1000000000)
(maxwell-reset)
(gmmu-map 0 +guest+ #x100000 0)
(defconstant +ch+ 3)
(let ((d (first *descriptors*)))
  (loop for x in d for i from 0
        do (wmem-write 32 (gmmu-translate (if (< i 8) (+ #x10000 (* 5 32) (* 4 i)) (+ #x20000 (* 2 32) (* 4 (- i 8))))) x)))
(setf (reg-3d +ch+ set-tex-header-pool-a) 0 (reg-3d +ch+ set-tex-header-pool-b) #x10000
      (reg-3d +ch+ set-tex-header-pool-c) 7 (reg-3d +ch+ set-tex-sampler-pool-a) 0
      (reg-3d +ch+ set-tex-sampler-pool-b) #x20000 (reg-3d +ch+ set-tex-sampler-pool-c) 3)
(let ((gfx *mx-gfx*))
  (unit gfx 12 (mx-derive-texture +ch+ 12 (logior 5 (ash 2 20))))
  (setf (reg-3d +ch+ set-sampler-binding) (mxv :3d set-sampler-binding v via-header-binding))
  (unit gfx 13 (mx-derive-texture +ch+ 13 (logior 5 (ash 2 20)))))
(format t "derived ~D refused ~D~%" *mx-tex-derived* *mx-tex-refused*)
;;; colour-key header-version (4) is block-linear; high-address 1D buffer works; width > 65535 refused
(let ((gfx *mx-gfx*))
  (unit gfx 14 (mx-tic-texture gfx 14 (words '(#x58D24908 #x0 #x800000 #x0 #x800007 #x80000007 #x0 #x0))))
  (unit gfx 15 (mx-tic-texture gfx 15 (words '(#x7FF8F #x1234 #x1 #x0 #x30000FF #x0 #x0 #x0))))
  (unit gfx 14 (mx-tic-texture gfx 14 (words '(#x7FF8F #x1234 #x1 #x1 #x3000009 #x0 #x0 #x0)))))
(format t "derived ~D refused ~D~%" *mx-tex-derived* *mx-tex-refused*)
