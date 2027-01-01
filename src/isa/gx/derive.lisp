;;;; derive.lisp - GX's registers said in the abstract graphics state, for a GPU host to draw: the TEV, the tests, blending, culling, the scissor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the reference rasterizer (raster.lisp) reads from the BP registers,
;;;; written into the abstract state (src/core/gfx.lisp) a draw is made from:
;;;;
;;;;   tev-stage, tev-swap, tev-alpha   the TEV's stages as GX has them (the
;;;;          fields are GX's codes; envshade.lisp writes the integer
;;;;          shader), its swap tables and its alpha test
;;;;   depth  the test (BP 40h bit 0), the update (bit 4), the compare (bits
;;;;          1-3: GX's codes are Vulkan's order)
;;;;   blend 0, logic-op  BP 41h: subtract (reverse subtract, destination
;;;;          minus source), the factors (GX's source 2-3 are the destination
;;;;          colour, its destination 2-3 the source colour), a logic
;;;;          operation (GX's codes are Vulkan's order); colour and alpha
;;;;          updates as the write mask (alpha only in RGBA6_Z24)
;;;;   raster cull-mode, front-face  BP 00h bits 14-15 (1 the back, 2 the
;;;;          front), front faces clockwise on the screen (+gap-cull+)
;;;;   scissor 0  BP 20h-21h less 342, moved by the offset (59h)
;;;;
;;;; The per-draw values (the TEV registers' first values, the constants,
;;;; the alpha references and indirect transforms) come from GX-DRAW-WORD.

(in-package :isa.gx)

(defun blend-code (gx-factor dst)
  "GX's blend factor (0-7) as the abstract state's; DST 1 for a destination factor"
  (declare (type (unsigned-byte 3) gx-factor) (type (unsigned-byte 1) dst))
  (case gx-factor
    (0 (gfx-code blend-factor zero))
    (1 (gfx-code blend-factor one))
    (2 (if (= dst 1) (gfx-code blend-factor src-color) (gfx-code blend-factor dst-color)))
    (3 (if (= dst 1) (gfx-code blend-factor one-minus-src-color) (gfx-code blend-factor one-minus-dst-color)))
    (4 (gfx-code blend-factor src-alpha))
    (5 (gfx-code blend-factor one-minus-src-alpha))
    (6 (gfx-code blend-factor dst-alpha))
    (t (gfx-code blend-factor one-minus-dst-alpha))))

(defun gx-derive (g gfx)
  "G's registers into the abstract state GFX"
  (declare (type flipper g) (type gfx gfx))
  (let ((stages (+ (gx-get g GEN_MODE stages) 1)))
    (declare (type (unsigned-byte 5) stages))
    (setf (gs tev-stage count) stages)
    (dotimes (s stages)
      (let* ((order (gx-reg g TEV_ORDER (ash s -1))) (odd (logand s 1))
             (c (gx-reg g TEV_COLOR (* 2 s))) (a (gx-reg g TEV_ALPHA (* 2 s))) (k (gx-reg g TEV_K_RG (ash s -1))))
        (declare (type u32 order c a k) (type (unsigned-byte 1) odd))
        (derive-indirect g gfx s (gx-field2 TEV_ORDER coord0 coord1 odd order))
        (setf (gs tev-stage s color-d) (gx-field TEV_COLOR d c) (gs tev-stage s color-c) (gx-field TEV_COLOR c c)
              (gs tev-stage s color-b) (gx-field TEV_COLOR b c) (gs tev-stage s color-a) (gx-field TEV_COLOR a c)
              (gs tev-stage s color-bias) (gx-field TEV_COLOR bias c)
              (gs tev-stage s color-sub) (gx-field TEV_COLOR subtract c)
              (gs tev-stage s color-clamp) (gx-field TEV_COLOR clamp c)
              (gs tev-stage s color-scale) (gx-field TEV_COLOR scale c)
              (gs tev-stage s color-dest) (gx-field TEV_COLOR dest c)
              (gs tev-stage s ras-swap) (gx-field TEV_ALPHA ras-swap a)
              (gs tev-stage s tex-swap) (gx-field TEV_ALPHA tex-swap a)
              (gs tev-stage s alpha-d) (gx-field TEV_ALPHA d a) (gs tev-stage s alpha-c) (gx-field TEV_ALPHA c a)
              (gs tev-stage s alpha-b) (gx-field TEV_ALPHA b a) (gs tev-stage s alpha-a) (gx-field TEV_ALPHA a a)
              (gs tev-stage s alpha-bias) (gx-field TEV_ALPHA bias a)
              (gs tev-stage s alpha-sub) (gx-field TEV_ALPHA subtract a)
              (gs tev-stage s alpha-clamp) (gx-field TEV_ALPHA clamp a)
              (gs tev-stage s alpha-scale) (gx-field TEV_ALPHA scale a)
              (gs tev-stage s alpha-dest) (gx-field TEV_ALPHA dest a)
              (gs tev-stage s konst-color) (gx-field2 TEV_K_RG color0 color1 odd k)
              (gs tev-stage s konst-alpha) (gx-field2 TEV_K_RG alpha0 alpha1 odd k)
              (gs tev-stage s texture) (gx-field2 TEV_ORDER map0 map1 odd order)
              (gs tev-stage s coordinate) (gx-field2 TEV_ORDER coord0 coord1 odd order)
              (gs tev-stage s texture-enable) (gx-field2 TEV_ORDER on0 on1 odd order)
              (gs tev-stage s ras) (gx-field2 TEV_ORDER ras0 ras1 odd order)))))
  (dotimes (n 4)
    (let ((rg (gx-reg g TEV_K_RG (* 2 n))) (ba (gx-reg g TEV_K_BA (* 2 n))))
      (declare (type u32 rg ba))
      (setf (gs tev-swap n r) (gx-field TEV_K_RG red rg) (gs tev-swap n g) (gx-field TEV_K_RG green rg)
            (gs tev-swap n b) (gx-field TEV_K_BA blue ba) (gs tev-swap n a) (gx-field TEV_K_BA alpha ba))))
  (let ((at (gx-reg g ALPHA_TEST)) (fc (gx-reg g FOG_C)))
    (declare (type u32 at fc))
    (setf (gs tev-alpha enable) 1 (gs tev-alpha compare0) (gx-field ALPHA_TEST func0 at)
          (gs tev-alpha compare1) (gx-field ALPHA_TEST func1 at) (gs tev-alpha logic) (gx-field ALPHA_TEST logic at)
          (gs tev-fog type) (gx-field FOG_C type fc)
          (gs tev-fog proj) (gx-field FOG_C projection fc)))
  ;; the depth test
  (let ((z (gx-reg g Z_MODE)))
    (declare (type u32 z))
    (setf (gs depth test) (gx-field Z_MODE test z) (gs depth compare) (gx-field Z_MODE func z)
          (gs depth write) (if (= (gx-field Z_MODE test z) 1) (gx-field Z_MODE update z) 0)))
  ;; blending
  (let* ((cm (gx-reg g BLEND_MODE)) (rgba6 (= (gx-get g PE_CONTROL format) 1)))
    (declare (type u32 cm))
    (setf (gs blend count) 1
          (gs blend 0 enable) (if (or (gx-flag BLEND_MODE blend cm) (gx-flag BLEND_MODE subtract cm)) 1 0)
          (gs blend 0 src-color) (if (gx-flag BLEND_MODE subtract cm)
                                     (gfx-code blend-factor one)
                                     (blend-code (gx-field BLEND_MODE src cm) 0))
          (gs blend 0 dst-color) (if (gx-flag BLEND_MODE subtract cm)
                                     (gfx-code blend-factor one)
                                     (blend-code (gx-field BLEND_MODE dst cm) 1))
          (gs blend 0 color-op) (if (gx-flag BLEND_MODE subtract cm)
                                    (gfx-code blend-op reverse-subtract)
                                    (gfx-code blend-op add))
          (gs blend 0 src-alpha) (gs blend 0 src-color) (gs blend 0 dst-alpha) (gs blend 0 dst-color)
          (gs blend 0 alpha-op) (gs blend 0 color-op)
          (gs blend 0 write-mask) (logior (if (gx-flag BLEND_MODE color cm) 7 0)
                                          (if (and rgba6 (gx-flag BLEND_MODE alpha cm)) 8 0))
          (gs logic-op enable) (if (and (gx-flag BLEND_MODE logic cm) (not (gx-flag BLEND_MODE blend cm))
                                        (not (gx-flag BLEND_MODE subtract cm)))
                                   1 0)
          (gs logic-op op) (gx-field BLEND_MODE op cm)))
  ;; culling: front faces clockwise on the screen
  (setf (gs raster front-face) (gfx-code front-face clockwise)
        (gs raster cull-mode) (case (gx-get g GEN_MODE cull)
                                (0 (gfx-code cull-mode none)) (1 (gfx-code cull-mode back))
                                (2 (gfx-code cull-mode front)) (t (gfx-code cull-mode front-and-back))))
  ;; the scissor, in EFB pixels
  (let* ((s20 (gx-reg g SCISSOR_TL)) (s21 (gx-reg g SCISSOR_BR)) (off (gx-reg g SCISSOR_OFFSET))
         (ox (- (* 2 (gx-field SCISSOR_OFFSET x off)) 342)) (oy (- (* 2 (gx-field SCISSOR_OFFSET y off)) 342))
         (x0 (max 0 (- (gx-field SCISSOR_TL x s20) 342 ox))) (y0 (max 0 (- (gx-field SCISSOR_TL y s20) 342 oy)))
         (x1 (min +efb-width+ (+ (- (gx-field SCISSOR_BR x s21) 342 ox) 1)))
         (y1 (min +efb-height+ (+ (- (gx-field SCISSOR_BR y s21) 342 oy) 1))))
    (declare (type u32 s20 s21 off) (type (signed-byte 32) ox oy x0 y0 x1 y1))
    (setf (gs scissor count) 1 (gs scissor 0 x) x0 (gs scissor 0 y) y0
          (gs scissor 0 width) (max 0 (- x1 x0)) (gs scissor 0 height) (max 0 (- y1 y0))))
  nil)

(defun gx-draw-word (g k)
  "word K of a draw's data block (envshade.lisp's GX layout): 0-15 the TEV registers' first values
   PREV, C0-C2 as r g b a, each 11 bits signed in the low half; 16-19 the constants K0-K3 as
   #xAABBGGRR; 20 the alpha test's references, ref0 in bits 0-7 and ref1 in 8-15;
   from 21, eight f32 words per stage from the most recent GX-DERIVE"
  (declare (type flipper g) (type u32 k))
  (cond ((< k 16)
         (let* ((r (ash k -2)) (c (logand k 3))
                (ra (gx-reg g TEV_REG_AR (* 2 r))) (bg (gx-reg g TEV_REG_GB (* 2 r))))
           (declare (type u32 r c ra bg))
           (ldb (byte 11 (case c (0 0) (1 12) (2 0) (t 12))) (if (or (= c 0) (= c 3)) ra bg))))
        ((< k 20)
         (let* ((n (- k 16)) (ra (aref (fl-kreg g) (* 2 n))) (bg (aref (fl-kreg g) (+ (* 2 n) 1))))
           (declare (type u32 n ra bg))
           (logior (gx-field TEV_KONST_AR red ra) (ash (gx-field TEV_KONST_GB green bg) 8)
                   (ash (gx-field TEV_KONST_GB blue bg) 16)
                   (ash (gx-field TEV_KONST_AR alpha ra) 24))))
        ((= k 20) (ldb (byte 16 0) (gx-reg g ALPHA_TEST)))
        ((< k core:+gx-fog-base+)
         (let* ((gfx (fl-gfx g)) (i (- k core:+gx-ind-base+)) (s (floor i core:+gx-ind-stride+)))
           (declare (type gfx gfx) (type u32 i s))
           (case (mod i core:+gx-ind-stride+)
             (0 (gfx-ref gfx tev-stage s ind-s))
             (1 (gfx-ref gfx tev-stage s ind-t))
             (2 (gfx-ref gfx tev-stage s ind-sa))
             (3 (gfx-ref gfx tev-stage s ind-sb))
             (4 (gfx-ref gfx tev-stage s ind-sg))
             (5 (gfx-ref gfx tev-stage s ind-ta))
             (6 (gfx-ref gfx tev-stage s ind-tb))
             (t (gfx-ref gfx tev-stage s ind-tg)))))
        ((< k core:+gx-draw-words+)
         (case (- k core:+gx-fog-base+)
           (0 (f32-bits (gx-fog-a-float g)))
           (1 (f32-bits (gx-fog-b-float g)))
           (2 (ash (ldb (byte 20 0) (gx-reg g FOG_C)) 12))
           (3 (f32-bits (/ (float (gx-get g FOG_COLOR red) 1.0) 255.0)))
           (4 (f32-bits (/ (float (gx-get g FOG_COLOR green) 1.0) 255.0)))
           (t (f32-bits (/ (float (gx-get g FOG_COLOR blue) 1.0) 255.0)))))
        (t 0)))
