;;;; raster.lisp - GX's reference rasterizer: a triangle's pixels, the TEV's stages, the alpha and depth tests, blending, the EFB.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What GX draws, pixel by pixel, from its registers (state.lisp) and a
;;;; triangle's three vertex slots (vtx.lisp fills them):
;;;;
;;;;   - coverage: the vertices in 12.4 fixed point, a pixel taken when its
;;;;     centre is inside the triangle, an edge through the centre taking it
;;;;     on a top or left edge (the rule is the usual one; no document gives
;;;;     GX's); inside the scissor (BP 20h top 0-10, left 12-22; 21h bottom,
;;;;     right, inclusive; each 342 more than the pixel, [LIBOGC]
;;;;     GX_SetScissor) moved by its offset (BP 59h: x 0-9, y 10-19, in 2
;;;;     pixels, 342 more); culling by BP 00h bits 14-15 (1 the back, 2 the
;;;;     front, 3 both: [LIBOGC] GX_SetCullMode's cm2hw), front faces taken
;;;;     as clockwise on the screen (+gap-cull+);
;;;;   - attributes: depth linear in screen space, 24 bits; colours and
;;;;     texture coordinates perspective-correct by the vertices' w, a
;;;;     colour rounded to the nearest of 0-255;
;;;;   - the TEV ([LIBOGC] GX_SetTevColorOp: d + ((1 - c) a + c b) + bias,
;;;;     times the scale), in [DOLPHIN]'s integers, measured on consoles
;;;;     (VideoBackends/Software/Tev.cpp): a, b and c of 8 bits, c + (c >> 7)
;;;;     as 256ths, a (256 - c) + b c shifted by the scale, rounded by 128 (127
;;;;     subtracting, 0 halving), >> 8; d of 11 bits signed plus the bias (0,
;;;;     128, -128); clamped to 0-255, or to 11 bits signed. The compare
;;;;     operations (bias 3) add c where a's red, green-red, blue-green-red or
;;;;     each channel exceeds or equals b's. The registers (BP E0h-E7h, RA
;;;;     and BG: red or blue bits 0-10, alpha or green 12-22) start each pixel
;;;;     as written, the constants (bit 23 set) are kept apart; the stages'
;;;;     order (BP 28h-2Fh), colour and alpha operations (C0h-DFh), constant
;;;;     selections and swap tables (F6h-FDh) as [LIBOGC] writes them. A stage
;;;;     with no texture enabled reads white, as [DOLPHIN] does. The result is
;;;;     the last stage's destination register;
;;;;   - the alpha test (BP F3h: two compares joined by and, or, xor, xnor),
;;;;     the depth test (BP 40h), before the TEV when BP 43h bit 6 says so
;;;;     (and then written even if the alpha test drops the pixel), after it
;;;;     otherwise;
;;;;   - blending (BP 41h): subtract, or the factors ([DOLPHIN] f + (f >> 7)
;;;;     as 256ths, the sum >> 8), or a logic operation, or the source; the
;;;;     colour and alpha updates; the constant alpha (BP 42h);
;;;;   - the EFB's formats (BP 43h bits 0-2): RGB8_Z24 (no alpha: it reads
;;;;     255), RGBA6_Z24 (each channel's 6 high bits); the others are a gap;
;;;;   - lines, line strips and points: expanded to screen-space quads of two
;;;;     triangles without backface culling, sized by BP 22h (bits 0-7 line
;;;;     width and 8-15 point size in sixths of a pixel, bit 22 half vertical
;;;;     aspect ratio for lines, bits 16-18 and 19-21 texture coordinate
;;;;     offsets applied where BP 30h + 2n bit 18 or 19 enables them: [LIBOGC]
;;;;     GX_SetLineWidth, GX_SetPointSize, GX_EnableTexOffsets,
;;;;     GX_SetFieldMode).

(in-package :isa.gx)

(defun clamp8 (v)
  (declare (type (signed-byte 32) v))
  (cond ((< v 0) 0) ((> v 255) 255) (t v)))

(defun f32-nan-p (f)
  (declare (type single-float f))
  (let ((bits (f32-bits f)))
    (declare (type u32 bits))
    (and (= (ldb (byte 8 23) bits) #xFF) (/= (ldb (byte 23 0) bits) 0))))

(defun round8 (f)
  "a colour channel as a single float, rounded to the nearest of 0-255 (NaN gives 0)"
  (declare (type single-float f))
  (cond ((or (f32-nan-p f) (<= f 0.0)) 0) ((>= f 255.0) 255) (t (the (unsigned-byte 8) (floor (+ f 0.5))))))

(defun round24 (f)
  "a 24-bit depth value as a single float, rounded to 0-#xFFFFFF (NaN gives 0)"
  (declare (type single-float f))
  (cond ((or (f32-nan-p f) (<= f 0.0)) 0) ((>= f 16777215.0) #xFFFFFF) (t (f32-round-half-up f))))

(defun w-behind-p (w)
  "T when clip W is non-positive or NaN (behind the eye or invalid)"
  (declare (type single-float w))
  (or (f32-nan-p w) (<= w 0.0)))

;;; ---- the TEV ---------------------------------------------------------------------------------

(defun tev-load-into (g tr)
  "the TEV's registers PREV, C0-C2 as BP E0h-E7h hold them, loaded into register array TR"
  (declare (type flipper g) (type (simple-array (signed-byte 16) (16)) tr))
  (dotimes (r 4)
    (let ((ra (gx-reg g TEV_REG_AR (* 2 r))) (bg (gx-reg g TEV_REG_GB (* 2 r))))
      (declare (type u32 ra bg))
      (setf (aref tr (* 4 r)) (sext 11 (gx-field TEV_REG_AR red ra))
            (aref tr (+ (* 4 r) 1)) (sext 11 (gx-field TEV_REG_GB green bg))
            (aref tr (+ (* 4 r) 2)) (sext 11 (gx-field TEV_REG_GB blue bg))
            (aref tr (+ (* 4 r) 3)) (sext 11 (gx-field TEV_REG_AR alpha ra)))))
  nil)

(defun tev-load (g)
  "the TEV's registers PREV, C0-C2 as BP E0h-E7h hold them"
  (declare (type flipper g))
  (tev-load-into g (fl-tr g)))

(defun konst (g sel channel)
  "constant selection SEL (BP F6h-FDh's kcsel or kasel) in channel CHANNEL (0 r, 1 g, 2 b, 3 a)"
  (declare (type flipper g) (type (unsigned-byte 5) sel) (type (unsigned-byte 2) channel))
  (if (< sel 8)
      ;; 1, 7/8, ... 1/8 of 256, less 1 ([DOLPHIN] PixelShaderGen's konst fractions)
      (- (* 32 (- 8 sel)) 1)
      (let* ((k (logand sel 3))
             (ra (aref (fl-kreg g) (* 2 k))) (bg (aref (fl-kreg g) (+ (* 2 k) 1)))
             (which (cond ((< sel 16) channel) (t (ldb (byte 2 2) sel)))))
        (declare (type u32 ra bg) (type (unsigned-byte 2) which))
        ;; 12-15 K0-K3 as they are; 16+ one channel of K0-K3 (r, g, b, a) in every channel
        (if (< sel 12)
            0
            (case which
              (0 (gx-field TEV_KONST_AR red ra))
              (1 (gx-field TEV_KONST_GB green bg))
              (2 (gx-field TEV_KONST_GB blue bg))
              (t (gx-field TEV_KONST_AR alpha ra)))))))

(defun swapped (c table g)
  "colour C (#xRRGGBBAA) through swap table TABLE (BP F6h + 2 TABLE: red, green; F7h: blue, alpha)"
  (declare (type u32 c) (type (unsigned-byte 2) table) (type flipper g))
  (let ((rg (gx-reg g TEV_K_RG (* 2 table))) (ba (gx-reg g TEV_K_BA (* 2 table))))
    (declare (type u32 rg ba))
    (rgba (ch c (gx-field TEV_K_RG red rg)) (ch c (gx-field TEV_K_RG green rg)) (ch c (gx-field TEV_K_BA blue ba))
          (ch c (gx-field TEV_K_BA alpha ba)))))

(defun tev-color-arg-tr (tr arg channel ras tex k)
  "colour operand ARG (0-15) in channel CHANNEL (0-2) from TEV register array TR"
  (declare (type (simple-array (signed-byte 16) (16)) tr) (type (unsigned-byte 4) arg) (type (unsigned-byte 2) channel)
           (type u32 ras tex) (type (unsigned-byte 8) k))
  (case arg
    ((0 2 4 6) (aref tr (+ (* 2 arg) channel)))
    ((1 3 5 7) (aref tr (+ (* 2 (1- arg)) 3)))
    (8 (ch tex channel)) (9 (ch tex 3)) (10 (ch ras channel)) (11 (ch ras 3))
    (12 255) (13 128) (14 k) (t 0)))

(defun tev-color-arg (g arg channel ras tex k)
  "colour operand ARG (0-15) in channel CHANNEL (0-2)"
  (declare (type flipper g) (type (unsigned-byte 4) arg) (type (unsigned-byte 2) channel) (type u32 ras tex)
           (type (unsigned-byte 8) k))
  (tev-color-arg-tr (fl-tr g) arg channel ras tex k))

(defun tev-alpha-arg-tr (tr arg ras tex k)
  "alpha operand ARG (0-7) from TEV register array TR"
  (declare (type (simple-array (signed-byte 16) (16)) tr) (type (unsigned-byte 3) arg) (type u32 ras tex)
           (type (unsigned-byte 8) k))
  (case arg
    ((0 1 2 3) (aref tr (+ (* 4 arg) 3)))
    (4 (ch tex 3)) (5 (ch ras 3)) (6 k) (t 0)))

(defun tev-alpha-arg (g arg ras tex k)
  (declare (type flipper g) (type (unsigned-byte 3) arg) (type u32 ras tex) (type (unsigned-byte 8) k))
  (tev-alpha-arg-tr (fl-tr g) arg ras tex k))

;;; ---- declarative pixel pipeline rules (DEFISA GX-PIXEL) ---------------------------------------

(defstruct (gx-pixel-regs (:conc-name gxp-))
  (a 0 :type u32) (b 0 :type u32) (c 0 :type u32) (d 0 :type u32)
  (src 0 :type u32) (dst 0 :type u32) (old 0 :type u32)
  (p0 0 :type u32) (p1 0 :type u32) (dalpha 0 :type u32)
  (out 0 :type u32))

(defregs gx-pixel-regs
  (a :width 32 :slot gxp-a) (b :width 32 :slot gxp-b)
  (c :width 32 :slot gxp-c) (d :width 32 :slot gxp-d)
  (src :width 32 :slot gxp-src) (dst :width 32 :slot gxp-dst) (old :width 32 :slot gxp-old)
  (p0 :width 32 :slot gxp-p0) (p1 :width 32 :slot gxp-p1) (dalpha :width 32 :slot gxp-dalpha)
  (out :width 32 :slot gxp-out))

(defisa gx-pixel :width 16 :state gx-pixel-regs
  :doc "GX TEV integer combine/compare/clamp, alpha/depth compare, blending, ROP, and EFB masking rules")

(defun blend-factor (code src dst c alpha-src-dst)
  "a blend factor CODE for channel C of SRC and DST (#xRRGGBBAA) as 256ths; ALPHA-SRC-DST 0 for a
   source factor (code 2, 3 the destination colour), 1 for a destination one (the source colour)"
  (declare (type (unsigned-byte 3) code) (type u32 src dst) (type (unsigned-byte 2) c) (type (unsigned-byte 1) alpha-src-dst))
  (let* ((base (case (ash code -1)
                 (0 0) (1 (ch (if (= alpha-src-dst 0) dst src) c))
                 (2 (ch src 3)) (t (ch dst 3))))
         (f (if (logbitp 0 code) (- 255 base) base)))
    (declare (type u8 base f))
    (+ f (ash f -7))))

(defun logic-op (op s d)
  "4-bit boolean ROP OP on 8-bit channels S and D (bits 0..3 select minterms s&d, s&~d, ~s&d, ~s&~d)"
  (declare (type (unsigned-byte 4) op) (type u8 s d))
  (let ((ns (logxor s 255)) (nd (logxor d 255)))
    (declare (type u8 ns nd))
    (logior (if (logbitp 0 op) (logand s d) 0)
            (if (logbitp 1 op) (logand s nd) 0)
            (if (logbitp 2 op) (logand ns d) 0)
            (if (logbitp 3 op) (logand ns nd) 0))))

(definsn gx-pixel TEV_COMBINE "00000000 00 sub:1 sc:2 bi:2 0"
  (:doc "TEV channel combine: (d + bias) +/- ((1-c)*a + c*b) scaled by SC -> signed OUT")
  (let* ((a8 (logand (reg a) 255)) (b8 (logand (reg b) 255)) (c8 (logand (reg c) 255))
         (dv (sext 32 (reg d)))
         (cc (+ c8 (ash c8 -7)))
         (lerp (+ (* a8 (- 256 cc)) (* b8 cc)))
         (shl (case sc (1 1) (2 2) (t 0)))
         (tmp (ash (+ (ash lerp shl) (cond ((= sc 3) 0) ((= sub 1) 127) (t 128))) -8))
         (dd (+ dv (case bi (1 128) (2 -128) (t 0))))
         (res (ash (+ (ash dd shl) (if (= sub 1) (- tmp) tmp)) (if (= sc 3) -1 0))))
    (declare (type u8 a8 b8 c8) (type (unsigned-byte 2) shl) (type (unsigned-byte 9) cc)
             (type (signed-byte 32) dv lerp tmp dd res))
    (set-reg out (wrap 32 res))))

(definsn gx-pixel TEV_CLAMP "00000001 0000000 cl:1"
  (:doc "TEV output clamp on signed OUT: [0, 255] when CL=1, [-1024, 1023] when CL=0")
  (let ((v (sext 32 (reg out))))
    (declare (type (signed-byte 32) v))
    (set-reg out (wrap 32 (if (= cl 1)
                              (clamp8 v)
                              (cond ((< v -1024) -1024) ((> v 1023) 1023) (t v)))))))

(definsn gx-pixel TEV_COMPARE "00000010 00000 mode:3"
  (:doc "TEV compare MODE (R8, GR16, BGR24, RGB8; > or ==) on packed SRC/DST -> 3-bit mask in OUT")
  (let* ((s (reg src)) (dt (reg dst))
         (ar (ch s 0)) (ag (ch s 1)) (ab (ch s 2))
         (br (ch dt 0)) (bg (ch dt 1)) (bb (ch dt 2))
         (eqp (logbitp 0 mode)))
    (declare (type u32 s dt) (type u8 ar ag ab br bg bb))
    (macrolet ((cmp (x y) `(if eqp (= ,x ,y) (> ,x ,y))))
      (set-reg out
        (case (ash mode -1)
          (0 (if (cmp ar br) 7 0))
          (1 (if (cmp (logior (ash ag 8) ar) (logior (ash bg 8) br)) 7 0))
          (2 (if (cmp (logior (ash ab 16) (ash ag 8) ar) (logior (ash bb 16) (ash bg 8) br)) 7 0))
          (t (logior (if (cmp ar br) 1 0) (if (cmp ag bg) 2 0) (if (cmp ab bb) 4 0))))))))

(definsn gx-pixel CMP_OP "00000011 00000 fn:3"
  (:doc "unsigned compare FN (0 never..7 always) of A against B -> 0 or 1 in OUT")
  (let ((av (reg a)) (bv (reg b)))
    (declare (type u32 av bv))
    (set-reg out (if (case fn (0 nil) (1 (< av bv)) (2 (= av bv)) (3 (<= av bv))
                       (4 (> av bv)) (5 (/= av bv)) (6 (>= av bv)) (t t))
                     1 0))))

(definsn gx-pixel ALPHA_LOGIC "00000100 000000 op:2"
  (:doc "two-clause alpha-test combiner OP (0 AND, 1 OR, 2 XOR, 3 XNOR) on P0, P1 -> 0 or 1 in OUT")
  (let ((x (/= (reg p0) 0)) (y (/= (reg p1) 0)))
    (set-reg out (if (case op (0 (and x y)) (1 (or x y)) (2 (not (eq x y))) (t (eq x y))) 1 0))))

(definsn gx-pixel BLEND_SUB "00000101 00000000"
  (:doc "reverse-subtract pixel blend clamp8(DST - SRC) per channel -> OUT")
  (let ((s (reg src)) (dt (reg dst)) (res 0))
    (declare (type u32 s dt res))
    (dotimes (i 4)
      (setq res (wrap 32 (logior (ash res 8) (clamp8 (- (ch dt i) (ch s i)))))))
    (set-reg out res)))

(definsn gx-pixel BLEND_FAC "00000110 00 sf:3 df:3"
  (:doc "factor pixel blend min(255, (s*SF + d*DF) >> 8) per channel -> OUT")
  (let ((s (reg src)) (dt (reg dst)) (res 0))
    (declare (type u32 s dt res))
    (dotimes (i 4)
      (let ((sc (ch s i)) (dc (ch dt i)))
        (declare (type u8 sc dc))
        (setq res (wrap 32 (logior (ash res 8)
                                   (min 255 (ash (+ (* sc (blend-factor sf s dt i 0))
                                                    (* dc (blend-factor df s dt i 1)))
                                                 -8)))))))
    (set-reg out res)))

(definsn gx-pixel ROP_PIX "00000111 0000 op:4"
  (:doc "4-bit boolean ROP OP on SRC and DST per channel -> OUT")
  (let ((s (reg src)) (dt (reg dst)) (res 0))
    (declare (type u32 s dt res))
    (dotimes (i 4)
      (setq res (wrap 32 (logior (ash res 8) (logic-op op (ch s i) (ch dt i))))))
    (set-reg out res)))

(definsn gx-pixel EFB_MASK "00001000 0000 da:1 rgb6:1 cm:1 am:1"
  (:doc "apply constant alpha (DA), RGBA6 6-bit quantization (RGB6), and colour/alpha write masks (CM, AM) to OUT against OLD")
  (let ((res (reg out)) (ov (reg old)))
    (declare (type u32 res ov))
    (when (= da 1)
      (setq res (logior (logand res #xFFFFFF00) (logand (reg dalpha) #xFF))))
    (when (= rgb6 1)
      (setq res (rgba (texfmt-widen (ldb (byte 6 26) res) 6 8) (texfmt-widen (ldb (byte 6 18) res) 6 8)
                      (texfmt-widen (ldb (byte 6 10) res) 6 8) (texfmt-widen (ldb (byte 6 2) res) 6 8))))
    (set-reg out (logior (if (= cm 1) (logand res #xFFFFFF00) (logand ov #xFFFFFF00))
                         (if (and (= am 1) (= rgb6 1)) (logand res #xFF) (logand ov #xFF))))))

(define-executor gx-pixel-step gx-pixel)

(declaim (type gx-pixel-regs *gx-pixel-regs*))
(defvar *gx-pixel-regs* (make-gx-pixel-regs))

(defun tev-combine-with (st a b c d env)
  "one channel of a stage on scratch state ST: A B C D through the operation ENV"
  (declare (type gx-pixel-regs st) (type (signed-byte 16) a b c d) (type u32 env))
  (let ((bias (gx-field TEV_COLOR bias env))
        (sub (gx-field TEV_COLOR subtract env))
        (scale (gx-field TEV_COLOR scale env)))
    (declare (type (unsigned-byte 2) bias scale) (type (unsigned-byte 1) sub))
    (setf (gxp-a st) (wrap 32 a) (gxp-b st) (wrap 32 b)
          (gxp-c st) (wrap 32 c) (gxp-d st) (wrap 32 d))
    (gx-pixel-step st (logior (ash sub 5) (ash scale 3) (ash bias 1)))
    (sext 32 (gxp-out st))))

(defun tev-combine (a b c d env)
  "one channel of a stage: A B C D through the operation ENV (a colour or alpha environment word)"
  (declare (type (signed-byte 16) a b c d) (type u32 env))
  (tev-combine-with *gx-pixel-regs* a b c d env))

(defun tev-clamp-with (st v env)
  (declare (type gx-pixel-regs st) (type (signed-byte 32) v) (type u32 env))
  (setf (gxp-out st) (wrap 32 v))
  (gx-pixel-step st (logior #x0100 (if (gx-flag TEV_COLOR clamp env) 1 0)))
  (sext 32 (gxp-out st)))

(defun tev-clamp (v env)
  (declare (type (signed-byte 32) v) (type u32 env))
  (tev-clamp-with *gx-pixel-regs* v env))

(defun tev-compare-color-with (st ar ag ab br bg bb mode)
  "whether a compare operation MODE ((scale << 1) | sub) holds for colour operands A and B, per
   channel for 6-7: bit 0 red, 1 green, 2 blue, using scratch state ST"
  (declare (type gx-pixel-regs st) (type (unsigned-byte 8) ar ag ab br bg bb) (type (unsigned-byte 3) mode))
  (setf (gxp-src st) (rgba ar ag ab 0) (gxp-dst st) (rgba br bg bb 0))
  (gx-pixel-step st (logior #x0200 mode))
  (ldb (byte 3 0) (gxp-out st)))

(defun tev-compare-color (ar ag ab br bg bb mode)
  "whether a compare operation MODE ((scale << 1) | sub) holds for colour operands A and B, per
   channel for 6-7: bit 0 red, 1 green, 2 blue"
  (declare (type (unsigned-byte 8) ar ag ab br bg bb) (type (unsigned-byte 3) mode))
  (tev-compare-color-with *gx-pixel-regs* ar ag ab br bg bb mode))

(defun tev-compare-with (st g tr cenv kc ras tex mode)
  "TEV-COMPARE-COLOR-WITH of MODE on the colour operands A and B of a stage using TR and ST"
  (declare (type gx-pixel-regs st) (type flipper g) (type (simple-array (signed-byte 16) (16)) tr)
           (type u32 cenv ras tex) (type (unsigned-byte 5) kc) (type (unsigned-byte 3) mode))
  (macrolet ((operand (field i) `(logand (tev-color-arg-tr tr (gx-field TEV_COLOR ,field cenv) ,i ras tex (konst g kc ,i)) 255)))
    (tev-compare-color-with st (operand a 0) (operand a 1) (operand a 2) (operand b 0) (operand b 1) (operand b 2) mode)))

(defun tev-compare (g cenv kc ras tex mode)
  "TEV-COMPARE-COLOR of MODE on the colour operands A and B of a stage: its colour word CENV and constant
   selection KC, RAS and TEX swapped. An alpha compare of red, green-red or blue-green-red reads them too"
  (declare (type flipper g) (type u32 cenv ras tex) (type (unsigned-byte 5) kc) (type (unsigned-byte 3) mode))
  (tev-compare-with *gx-pixel-regs* g (fl-tr g) cenv kc ras tex mode))

(defun tev-stage-into (g tr st s ras0 ras1 tex gap-p)
  "TEV stage S on a pixel using register array TR and scratch state ST (thread-safe when GAP-P is 0)"
  (declare (type flipper g) (type (simple-array (signed-byte 16) (16)) tr) (type gx-pixel-regs st)
           (type (unsigned-byte 4) s) (type u32 ras0 ras1 tex) (type u1 gap-p))
  (let* ((order (gx-reg g TEV_ORDER (ash s -1))) (odd (logand s 1))
         (chan (gx-field2 TEV_ORDER ras0 ras1 odd order))
         (cenv (gx-reg g TEV_COLOR (* 2 s))) (aenv (gx-reg g TEV_ALPHA (* 2 s)))
         (ksel (gx-reg g TEV_K_RG (ash s -1)))
         (kc (gx-field2 TEV_K_RG color0 color1 odd ksel)) (ka (gx-field2 TEV_K_RG alpha0 alpha1 odd ksel))
         (ras (swapped (case chan (0 ras0) (1 ras1) (t 0)) (gx-field TEV_ALPHA ras-swap aenv) g))
         (tx (swapped tex (gx-field TEV_ALPHA tex-swap aenv) g))
         (cdest (gx-field TEV_COLOR dest cenv)) (adest (gx-field TEV_ALPHA dest aenv))
         (ccmp (= (gx-field TEV_COLOR bias cenv) 3)) (acmp (= (gx-field TEV_ALPHA bias aenv) 3))
         (mode (logior (ash (gx-field TEV_COLOR scale cenv) 1) (gx-field TEV_COLOR subtract cenv)))
         (amode (logior (ash (gx-field TEV_ALPHA scale aenv) 1) (gx-field TEV_ALPHA subtract aenv)))
         (out0 0) (out1 0) (out2 0) (out3 0))
    (declare (type u32 order cenv aenv ksel ras tx) (type (unsigned-byte 1) odd) (type (unsigned-byte 3) chan mode amode)
             (type (unsigned-byte 5) kc ka) (type (unsigned-byte 2) cdest adest)
             (type (signed-byte 32) out0 out1 out2 out3))
    (when (and (= gap-p 1) (>= chan 5)) (unless (= chan 7) (gx-gap g +gap-indirect+)))
    ;; colour: each channel's operands, then all three written at once (a stage reads the registers
    ;; as they were before it)
    (let ((cmp (if ccmp (tev-compare-with st g tr cenv kc ras tx mode) 0)))
      (declare (type (unsigned-byte 3) cmp))
      (macrolet ((carg (f) `(tev-color-arg-tr tr (gx-field TEV_COLOR ,f cenv) i ras tx (konst g kc i))))
        (dotimes (i 3)
          (let* ((a (carg a)) (b (carg b)) (c (carg c)) (d (carg d))
                 (v (tev-clamp-with st (if ccmp (+ d (if (logbitp i cmp) (logand c 255) 0)) (tev-combine-with st a b c d cenv)) cenv)))
            (declare (type (signed-byte 16) a b c d) (type (signed-byte 32) v))
            (case i (0 (setq out0 v)) (1 (setq out1 v)) (t (setq out2 v)))))))
    ;; alpha
    (macrolet ((aarg (f) `(tev-alpha-arg-tr tr (gx-field TEV_ALPHA ,f aenv) ras tx (konst g ka 3))))
      (let* ((a (aarg a)) (b (aarg b)) (c (aarg c)) (d (aarg d))
             (hold (if acmp
                       (if (>= amode 6)
                           (if (if (= amode 6) (> (logand a 255) (logand b 255)) (= (logand a 255) (logand b 255))) 1 0)
                           ;; R8, GR16, BGR24: the colour operands' comparison, as [DOLPHIN] makes it
                           (logand 1 (tev-compare-with st g tr cenv kc ras tx amode)))
                       0)))
        (declare (type (signed-byte 16) a b c d) (type (unsigned-byte 1) hold))
        (setq out3 (tev-clamp-with st (if acmp (+ d (if (= hold 1) (logand c 255) 0)) (tev-combine-with st a b c d aenv)) aenv))))
    (setf (aref tr (* 4 cdest)) out0
          (aref tr (+ (* 4 cdest) 1)) out1
          (aref tr (+ (* 4 cdest) 2)) out2
          (aref tr (+ (* 4 adest) 3)) out3)
    nil))

(defun tev-stage (g s ras0 ras1 tex)
  "TEV stage S on a pixel whose channels are RAS0 RAS1 and whose stage texel is TEX (#xRRGGBBAA)"
  (declare (type flipper g) (type (unsigned-byte 4) s) (type u32 ras0 ras1 tex))
  (tev-stage-into g (fl-tr g) *gx-pixel-regs* s ras0 ras1 tex 1))

;;; ---- the pixel engine --------------------------------------------------------------------------

(defun compare-holds-with (st func a b)
  "a compare function (0 never, 1 <, 2 =, 3 <=, 4 >, 5 /=, 6 >=, 7 always) of A against B on scratch state ST"
  (declare (type gx-pixel-regs st) (type (unsigned-byte 3) func) (type u32 a b))
  (setf (gxp-a st) a (gxp-b st) b)
  (gx-pixel-step st (logior #x0300 func))
  (/= (gxp-out st) 0))

(defun compare-holds (func a b)
  "a compare function (0 never, 1 <, 2 =, 3 <=, 4 >, 5 /=, 6 >=, 7 always) of A against B"
  (declare (type (unsigned-byte 3) func) (type u32 a b))
  (compare-holds-with *gx-pixel-regs* func a b))

(defun alpha-test-passes-with (g st a)
  (declare (type flipper g) (type gx-pixel-regs st) (type u8 a))
  (let* ((w (gx-reg g ALPHA_TEST))
         (p0 (if (compare-holds-with st (gx-field ALPHA_TEST func0 w) a (gx-field ALPHA_TEST ref0 w)) 1 0))
         (p1 (if (compare-holds-with st (gx-field ALPHA_TEST func1 w) a (gx-field ALPHA_TEST ref1 w)) 1 0)))
    (declare (type u32 w p0 p1))
    (setf (gxp-p0 st) p0 (gxp-p1 st) p1)
    (gx-pixel-step st (logior #x0400 (gx-field ALPHA_TEST logic w)))
    (/= (gxp-out st) 0)))

(defun alpha-test-passes (g a)
  (declare (type flipper g) (type u8 a))
  (alpha-test-passes-with g *gx-pixel-regs* a))

(defun depth-test (g i z)
  "the depth test of pixel I at Z: true when it passes (or is off); Z written when it passes and
   the update is on"
  (declare (type flipper g) (type u32 i z))
  (let ((w (gx-reg g Z_MODE)))
    (declare (type u32 w))
    (if (= (gx-field Z_MODE test w) 0)
        t
        (if (compare-holds (gx-field Z_MODE func w) z (aref (fl-depth g) i))
            (progn (when (gx-flag Z_MODE update w) (setf (aref (fl-depth g) i) z)) t)
            nil))))

(defun efb-store (g i src)
  "the pixel I of the EFB after blending SRC (#xRRGGBBAA) into it, as BP 41h-43h say"
  (declare (type flipper g) (type u32 i src))
  (let* ((cm (gx-reg g BLEND_MODE)) (fmt (gx-get g PE_CONTROL format))
         (old (aref (fl-color g) i))
         (dst (if (= fmt 1) old (logior (logand old #xFFFFFF00) #xFF)))
         (st *gx-pixel-regs*))
    (declare (type u32 cm old dst) (type (unsigned-byte 3) fmt))
    (unless (<= fmt 1) (gx-gap g +gap-format+))
    (setf (gxp-src st) src (gxp-dst st) dst (gxp-old st) old (gxp-out st) src
          (gxp-dalpha st) (gx-get g DST_ALPHA alpha))
    (cond
      ((gx-flag BLEND_MODE subtract cm) (gx-pixel-step st #x0500))
      ((gx-flag BLEND_MODE blend cm)
       (gx-pixel-step st (logior #x0600 (ash (gx-field BLEND_MODE src cm) 3) (gx-field BLEND_MODE dst cm))))
      ((gx-flag BLEND_MODE logic cm)
       (gx-pixel-step st (logior #x0700 (gx-field BLEND_MODE op cm)))))
    (gx-pixel-step st (logior #x0800
                              (if (gx-flag DST_ALPHA on (gx-reg g DST_ALPHA)) 8 0)
                              (if (= fmt 1) 4 0)
                              (if (gx-flag BLEND_MODE color cm) 2 0)
                              (if (gx-flag BLEND_MODE alpha cm) 1 0)))
    (setf (aref (fl-color g) i) (gxp-out st))
    nil))

;;; ---- a triangle ------------------------------------------------------------------------------

(defun edge (ax ay bx by px py)
  (declare (type (signed-byte 32) ax ay bx by px py))
  (- (* (- bx ax) (- py ay)) (* (- by ay) (- px ax))))

(defun top-left-p (ax ay bx by)
  "an edge from A to B of a triangle clockwise on the screen takes the pixels it passes through
   when it is a top edge (flat, going right) or a left one (going up)"
  (declare (type (signed-byte 32) ax ay bx by))
  (or (< by ay) (and (= by ay) (> bx ax))))

(defun fix4 (f) (declare (type single-float f)) (floor-s32 (+ (* f 16.0) 0.5)))

(defun interp (la lb lc wa wb wc fa fb fc)
  "an attribute's value at weights LA LB LC, perspective-correct by the reciprocals WA WB WC"
  (declare (type single-float la lb lc wa wb wc fa fb fc))
  (/ (+ (* la wa fa) (* lb wb fb) (* lc wc fc)) (+ (* la wa) (* lb wb) (* lc wc))))

(defun chan-interp (la lb lc wa wb wc ca cb cc)
  "a colour (#xRRGGBBAA) at weights LA LB LC from the vertices' colours CA CB CC"
  (declare (type single-float la lb lc wa wb wc) (type u32 ca cb cc))
  (let ((out 0))
    (declare (type u32 out))
    (dotimes (i 4)
      (setq out (wrap 32 (logior (ash out 8)
                                 (round8 (interp la lb lc wa wb wc (float (ch ca i) 1.0) (float (ch cb i) 1.0)
                                                 (float (ch cc i) 1.0)))))))
    out))

(defun indirect-offset (sample bias ca cb cg)
  (declare (type u32 sample bias ca cb cg))
  (macrolet ((term (coef bit channel)
               `(* (bits-f32 ,coef) (float (- (ch sample ,channel) (if (logbitp ,bit bias) 128 0)) 1.0))))
    (+ (term ca 0 3) (term cb 1 2) (term cg 2 1))))

(defun f32-exp2-neg (x)
  "approximate 2^(-X) for X >= 0 (clamped to [0, 1], accurate to < 2e-5)"
  (declare (type single-float x))
  (cond ((<= x 0.0) 1.0)
        ((>= x 16.0) 0.0)
        (t
         (let* ((n (floor-s32 x))
                (f (- x (float n 1.0)))
                (t0 (* -0.6931472 f))
                (p (+ 1.0 (* t0 (+ 1.0 (* t0 (+ 0.5 (* t0 (+ 0.16666667 (* t0 (+ 0.041666668 (* t0 0.008333334)))))))))))
                (scale (bits-f32 (ash (- 127 n) 23))))
           (declare (type (signed-byte 32) n) (type single-float f t0 p scale))
           (* scale p)))))

(defun gx-fog-b-float (g)
  "GX BP fog B parameter as a single-float (magnitude * 2^(shift - 24))"
  (declare (type flipper g))
  (let* ((mag (gx-get g FOG_B magnitude))
         (sh (gx-get g FOG_B_SHIFT shift))
         (scale (bits-f32 (ash (+ 103 sh) 23))))
    (declare (type u32 mag sh) (type single-float scale))
    (* (float mag 1.0) scale)))

(defun gx-fog-a-float (g)
  "GX BP fog A parameter as a single-float (scaled by 2^(b_shift - 1) in perspective projection)"
  (declare (type flipper g))
  (let ((a (bits-f32 (ash (ldb (byte 20 0) (gx-reg g FOG_A)) 12))))
    (declare (type single-float a))
    (if (= (gx-get g FOG_C projection) 1)
        a
        (* a (bits-f32 (ash (+ 126 (gx-get g FOG_B_SHIFT shift)) 23))))))

(defun gx-fog-factor (g z)
  "GX BP fog blend factor in [0.0, 1.0] for 24-bit depth Z"
  (declare (type flipper g) (type u32 z))
  (let* ((fc (gx-reg g FOG_C))
         (kind (gx-field FOG_C type fc)))
    (declare (type u32 fc) (type (unsigned-byte 3) kind))
    (when (or (= kind 0) (= kind 1) (= kind 3))
      (return-from gx-fog-factor 0.0))
    (let* ((a (gx-fog-a-float g))
           (c (bits-f32 (ash (ldb (byte 20 0) fc) 12)))
           (zn (/ (float z 1.0) 16777216.0))
           (ze (if (= (gx-field FOG_C projection fc) 1)
                   (* a zn)
                   (let ((den (- (gx-fog-b-float g) zn)))
                     (declare (type single-float den))
                     (if (= den 0.0) 1.0 (/ a den)))))
           (zf (min 1.0 (max 0.0 (- ze c)))))
      (declare (type single-float a c zn ze zf))
      (min 1.0 (max 0.0
                    (case kind
                      (2 zf)
                      (4 (- 1.0 (f32-exp2-neg (* 8.0 zf))))
                      (5 (- 1.0 (f32-exp2-neg (* 8.0 zf zf))))
                      (6 (f32-exp2-neg (* 8.0 (- 1.0 zf))))
                      (t (let ((iz (- 1.0 zf)))
                           (declare (type single-float iz))
                           (f32-exp2-neg (* 8.0 iz iz))))))))))

(defun gx-apply-fog (g out z)
  "apply GX BP fog to #xRRGGBBAA colour OUT at 24-bit depth Z (alpha is preserved)"
  (declare (type flipper g) (type u32 out z))
  (let ((f (gx-fog-factor g z)))
    (declare (type single-float f))
    (if (<= f 0.0)
        out
        (let* ((inv (- 1.0 f))
               (fr (float (gx-get g FOG_COLOR red) 1.0))
               (fg (float (gx-get g FOG_COLOR green) 1.0))
               (fb (float (gx-get g FOG_COLOR blue) 1.0))
               (r (round8 (+ (* (float (ch out 0) 1.0) inv) (* fr f))))
               (gr (round8 (+ (* (float (ch out 1) 1.0) inv) (* fg f))))
               (b (round8 (+ (* (float (ch out 2) 1.0) inv) (* fb f)))))
          (declare (type single-float inv fr fg fb) (type (unsigned-byte 8) r gr b))
          (rgba r gr b (ch out 3))))))

(defun pixel-texel (g s la lb lc wa wb wc ia ib ic)
  "the texel stage S reads at weights LA LB LC of the vertices in slots IA IB IC"
  (declare (type flipper g) (type (unsigned-byte 4) s) (type single-float la lb lc wa wb wc)
           (type (unsigned-byte 3) ia ib ic))
  (let* ((order (gx-reg g TEV_ORDER (ash s -1))) (odd (logand s 1))
         (enabled (gx-field2 TEV_ORDER on0 on1 odd order))
         (map (gx-field2 TEV_ORDER map0 map1 odd order)) (coord (gx-field2 TEV_ORDER coord0 coord1 odd order)))
    (declare (type u32 order) (type (unsigned-byte 1) odd enabled) (type (unsigned-byte 3) map coord))
    (if (= enabled 0)
        #xFFFFFFFF
        (let* ((vt (fl-vt g)) (o (* 3 coord))
               (sa (aref vt (+ (* 24 ia) o))) (sb (aref vt (+ (* 24 ib) o))) (sc (aref vt (+ (* 24 ic) o)))
               (ta (aref vt (+ (* 24 ia) o 1))) (tb (aref vt (+ (* 24 ib) o 1))) (tc (aref vt (+ (* 24 ic) o 1)))
               (qa (aref vt (+ (* 24 ia) o 2))) (qb (aref vt (+ (* 24 ib) o 2))) (qc (aref vt (+ (* 24 ic) o 2)))
               (q (interp la lb lc wa wb wc qa qb qc))
               (s0 (interp la lb lc wa wb wc sa sb sc))
               (t0 (interp la lb lc wa wb wc ta tb tc))
               (base-lod 0.0))
          (declare (type single-float sa sb sc ta tb tc qa qb qc q s0 t0 base-lod) (type u32 o))
          (unless (= q 0.0) (setq s0 (/ s0 q) t0 (/ t0 q)))
          (let* ((hi (if (>= map 4) #x20 0)) (m (logand map 3))
                 (mode0 (gx-reg g TEX_MODE_0 (+ hi m))) (mode1 (gx-reg g TEX_MODE_1 (+ hi m))))
            (declare (type u32 hi m mode0 mode1))
            (when (or (/= (gx-field TEX_MODE_1 max-lod mode1) 0)
                      (/= (gx-field TEX_MODE_0 mag mode0) (gx-field TEX_MODE_0 min mode0))
                      (/= (gx-field TEX_MODE_0 bias mode0) 0))
              (let* ((dlx (fl-dlx g)) (dly (fl-dly g))
                     (lax (+ la (aref dlx 0))) (lbx (+ lb (aref dlx 1))) (lcx (+ lc (aref dlx 2)))
                     (lay (+ la (aref dly 0))) (lby (+ lb (aref dly 1))) (lcy (+ lc (aref dly 2)))
                     (qx (interp lax lbx lcx wa wb wc qa qb qc))
                     (sx (interp lax lbx lcx wa wb wc sa sb sc))
                     (tx (interp lax lbx lcx wa wb wc ta tb tc))
                     (qy (interp lay lby lcy wa wb wc qa qb qc))
                     (sy (interp lay lby lcy wa wb wc sa sb sc))
                     (ty (interp lay lby lcy wa wb wc ta tb tc))
                     (su (float (+ (gx-get g COORD_S size (* 2 coord)) 1) 1.0))
                     (sv (float (+ (gx-get g COORD_T size (* 2 coord)) 1) 1.0)))
                (declare (type single-float lax lbx lcx lay lby lcy qx sx tx qy sy ty su sv))
                (unless (= qx 0.0) (setq sx (/ sx qx) tx (/ tx qx)))
                (unless (= qy 0.0) (setq sy (/ sy qy) ty (/ ty qy)))
                (let* ((dux (* (- sx s0) su)) (dvx (* (- tx t0) sv))
                       (duy (* (- sy s0) su)) (dvy (* (- ty t0) sv))
                       (rho2 (max (+ (* dux dux) (* dvx dvx)) (+ (* duy duy) (* dvy dvy)))))
                  (declare (type single-float dux dvx duy dvy rho2))
                  (setq base-lod (* 0.5 (f32-log2 rho2)))))))
          (let ((gfx (fl-gfx g)))
            (when (> (gfx-ref gfx tev-stage s indirect) 0)
              (macrolet ((component (k)
                           `(interp la lb lc wa wb wc (aref vt (+ (* 24 ia) off ,k))
                                    (aref vt (+ (* 24 ib) off ,k)) (aref vt (+ (* 24 ic) off ,k)))))
                (let* ((u (- (gfx-ref gfx tev-stage s indirect) 1)) (v (gfx-ref gfx tev-stage s ind-coord))
                       (off (* 3 v)) (iq (component 2)) (div (if (= iq 0.0) 1.0 iq))
                       (scale (gx-reg g IND_SCALE (ash (gx-get g TEV_INDIRECT stage s) -1)))
                       (odd-i (logand (gx-get g TEV_INDIRECT stage s) 1))
                       (ss (gx-field2 IND_SCALE s0 s1 odd-i scale)) (tt (gx-field2 IND_SCALE t0 t1 odd-i scale))
                       (sample (tex-sample g u v (/ (component 0) (* div (float (ash 1 ss) 1.0)))
                                                  (/ (component 1) (* div (float (ash 1 tt) 1.0)))))
                       (bias (gfx-ref gfx tev-stage s ind-bias)))
                  (declare (type u32 u v off scale odd-i ss tt sample bias) (type single-float iq div))
                  (setq s0 (+ s0 (indirect-offset sample bias (gfx-ref gfx tev-stage s ind-sa)
                                                   (gfx-ref gfx tev-stage s ind-sb) (gfx-ref gfx tev-stage s ind-sg)))
                        t0 (+ t0 (indirect-offset sample bias (gfx-ref gfx tev-stage s ind-ta)
                                                   (gfx-ref gfx tev-stage s ind-tb) (gfx-ref gfx tev-stage s ind-tg))))))))
          (tex-sample-lod g map coord s0 t0 base-lod)))))

(defun gx-pixel (g x y la lb lc ia ib ic)
  "pixel (X, Y) of the triangle in slots IA IB IC, at the weights LA LB LC"
  (declare (type flipper g) (type u32 x y) (type single-float la lb lc) (type (unsigned-byte 3) ia ib ic))
  (let* ((i (+ (* y +efb-width+) x))
         (zf (+ (* la (aref (fl-vz g) ia)) (* lb (aref (fl-vz g) ib)) (* lc (aref (fl-vz g) ic))))
         (z (round24 zf))
         (early (= (gx-get g PE_CONTROL early) 1)))
    (declare (type u32 i z) (type single-float zf))
    (when (or (not early) (depth-test g i z))
      (let* ((wa (/ 1.0 (aref (fl-vw g) ia))) (wb (/ 1.0 (aref (fl-vw g) ib))) (wc (/ 1.0 (aref (fl-vw g) ic)))
             (c0 (chan-interp la lb lc wa wb wc (aref (fl-vc0 g) ia) (aref (fl-vc0 g) ib) (aref (fl-vc0 g) ic)))
             (c1 (chan-interp la lb lc wa wb wc (aref (fl-vc1 g) ia) (aref (fl-vc1 g) ib) (aref (fl-vc1 g) ic)))
             (stages (+ (gx-get g GEN_MODE stages) 1)))
        (declare (type single-float wa wb wc) (type u32 c0 c1) (type (unsigned-byte 5) stages))
        (tev-load g)
        (dotimes (s stages)
          (tev-stage g s c0 c1 (pixel-texel g s la lb lc wa wb wc ia ib ic)))
        ;; the last stage's destinations hold the result
        (let* ((cd (gx-get g TEV_COLOR dest (* 2 (1- stages)))) (ad (gx-get g TEV_ALPHA dest (* 2 (1- stages))))
               (tr (fl-tr g))
               (out (rgba (logand (aref tr (* 4 cd)) 255) (logand (aref tr (+ (* 4 cd) 1)) 255)
                          (logand (aref tr (+ (* 4 cd) 2)) 255) (logand (aref tr (+ (* 4 ad) 3)) 255))))
          (declare (type (unsigned-byte 2) cd ad) (type u32 out))
          (when (/= (gx-get g FOG_C type) 0) (setq out (gx-apply-fog g out z)))
          (when (and (alpha-test-passes g (ch out 3)) (or early (depth-test g i z)))
            (efb-store g i out)
            (setf (fl-pixels g) (wrap 64 (+ (fl-pixels g) 1))))))))
  nil)

(defun gx-cover (g ax ay bx by cx cy ia ib ic area)
  "the pixels a triangle clockwise on the screen (12.4 vertices A B C of slots IA IB IC, twice its
   area AREA in 256ths of a pixel) covers inside the scissor and the EFB"
  (declare (type flipper g) (type (signed-byte 32) ax ay bx by cx cy) (type (unsigned-byte 3) ia ib ic)
           (type (signed-byte 64) area))
  (let* ((s20 (gx-reg g SCISSOR_TL)) (s21 (gx-reg g SCISSOR_BR)) (off (gx-reg g SCISSOR_OFFSET))
         ;; the scissor in screen pixels; a screen pixel lands in the EFB moved back by the offset
         (ox (- (* 2 (gx-field SCISSOR_OFFSET x off)) 342)) (oy (- (* 2 (gx-field SCISSOR_OFFSET y off)) 342))
         (left (max (- (gx-field SCISSOR_TL x s20) 342) ox)) (top (max (- (gx-field SCISSOR_TL y s20) 342) oy))
         (right (min (- (gx-field SCISSOR_BR x s21) 342) (+ ox (- +efb-width+ 1))))
         (bottom (min (- (gx-field SCISSOR_BR y s21) 342) (+ oy (- +efb-height+ 1))))
         (x0 (max left (ash (min ax bx cx) -4))) (x1 (min right (ash (+ (max ax bx cx) 15) -4)))
         (y0 (max top (ash (min ay by cy) -4))) (y1 (min bottom (ash (+ (max ay by cy) 15) -4)))
         (fa (/ 1.0 (float area 1.0)))
         (dlx (fl-dlx g)) (dly (fl-dly g))
         (tab (top-left-p ax ay bx by)) (tbc (top-left-p bx by cx cy)) (tca (top-left-p cx cy ax ay))
         (y y0))
    (declare (type u32 s20 s21 off) (type (signed-byte 32) ox oy left top right bottom x0 x1 y0 y1 y)
             (type single-float fa))
    ;; barycentric derivatives per +1 screen pixel (16 in 12.4) for texture LOD
    (setf (aref dlx 0) (* 16.0 (float (- by cy) 1.0) fa)
          (aref dlx 1) (* 16.0 (float (- cy ay) 1.0) fa)
          (aref dlx 2) (* 16.0 (float (- ay by) 1.0) fa)
          (aref dly 0) (* 16.0 (float (- cx bx) 1.0) fa)
          (aref dly 1) (* 16.0 (float (- ax cx) 1.0) fa)
          (aref dly 2) (* 16.0 (float (- bx ax) 1.0) fa))
    ;; BP state is constant across the triangle. Decode each active stage once so stale state clears.
    (dotimes (s (+ 1 (gx-get g GEN_MODE stages)))
      (let ((order (gx-reg g TEV_ORDER (ash s -1))))
        (declare (type u32 order))
        (derive-indirect g (fl-gfx g) s (gx-field2 TEV_ORDER coord0 coord1 (logand s 1) order))))
    (loop
      (when (> y y1) (return))
      (let ((x x0))
        (declare (type (signed-byte 32) x))
        (loop
          (when (> x x1) (return))
          (let* ((px (+ (* 16 x) 8)) (py (+ (* 16 y) 8))
                 (eab (edge ax ay bx by px py)) (ebc (edge bx by cx cy px py)) (eca (edge cx cy ax ay px py)))
            (declare (type (signed-byte 32) px py) (type (signed-byte 64) eab ebc eca))
            (when (and (or (> eab 0) (and (= eab 0) tab)) (or (> ebc 0) (and (= ebc 0) tbc))
                       (or (> eca 0) (and (= eca 0) tca)))
              (gx-pixel g (the u32 (- x ox)) (the u32 (- y oy)) (* (float ebc 1.0) fa) (* (float eca 1.0) fa)
                        (* (float eab 1.0) fa) ia ib ic)))
          (setq x (1+ x))))
      (setq y (1+ y))))
  nil)

(defun clip-copy-slot (g dst src)
  "copy vertex slot SRC into clip scratch slot DST"
  (declare (type flipper g) (type (unsigned-byte 3) dst src))
  (setf (aref (fl-vx g) dst) (aref (fl-vx g) src)
        (aref (fl-vy g) dst) (aref (fl-vy g) src)
        (aref (fl-vz g) dst) (aref (fl-vz g) src)
        (aref (fl-vw g) dst) (aref (fl-vw g) src)
        (aref (fl-vcx g) dst) (aref (fl-vcx g) src)
        (aref (fl-vcy g) dst) (aref (fl-vcy g) src)
        (aref (fl-vcz g) dst) (aref (fl-vcz g) src)
        (aref (fl-vclip g) dst) (aref (fl-vclip g) src)
        (aref (fl-vc0 g) dst) (aref (fl-vc0 g) src)
        (aref (fl-vc1 g) dst) (aref (fl-vc1 g) src))
  (let ((vt (fl-vt g)) (doff (* 24 dst)) (soff (* 24 src)))
    (declare (type u32 doff soff))
    (dotimes (k 24) (setf (aref vt (+ doff k)) (aref vt (+ soff k)))))
  nil)

(defun clip-lerp-rgba (cu cv tt)
  "linearly interpolate two #xRRGGBBAA colours CU and CV at TT in [0, 1]"
  (declare (type u32 cu cv) (type single-float tt))
  (let ((inv (- 1.0 tt)) (out 0))
    (declare (type single-float inv) (type u32 out))
    (dotimes (i 4)
      (setq out (wrap 32 (logior (ash out 8)
                                 (round8 (+ (* inv (float (ch cu i) 1.0)) (* tt (float (ch cv i) 1.0))))))))
    out))

(defun clip-interp-slot (g dst u v tt)
  "linearly interpolate vertex slots U and V in clip space at TT in [0, 1] into slot DST"
  (declare (type flipper g) (type (unsigned-byte 3) dst u v) (type single-float tt))
  (let* ((inv (- 1.0 tt))
         (xc (+ (* inv (aref (fl-vcx g) u)) (* tt (aref (fl-vcx g) v))))
         (yc (+ (* inv (aref (fl-vcy g) u)) (* tt (aref (fl-vcy g) v))))
         (zc (+ (* inv (aref (fl-vcz g) u)) (* tt (aref (fl-vcz g) v))))
         (w (max 1.0e-5 (+ (* inv (aref (fl-vw g) u)) (* tt (aref (fl-vw g) v)))))
         (iw (/ 1.0 w))
         (vt (fl-vt g)) (doff (* 24 dst)) (uoff (* 24 u)) (voff (* 24 v)))
    (declare (type single-float inv xc yc zc w iw) (type u32 doff uoff voff))
    (setf (aref (fl-vx g) dst) (- (+ (* xc iw (xr-float g (gx-address VIEWPORT 0)))
                                     (xr-float g (gx-address VIEWPORT 3))) 342.0)
          (aref (fl-vy g) dst) (- (+ (* yc iw (xr-float g (gx-address VIEWPORT 1)))
                                     (xr-float g (gx-address VIEWPORT 4))) 342.0)
          (aref (fl-vz g) dst) (+ (* zc iw (xr-float g (gx-address VIEWPORT 2)))
                                  (xr-float g (gx-address VIEWPORT 5)))
          (aref (fl-vw g) dst) w
          (aref (fl-vcx g) dst) xc
          (aref (fl-vcy g) dst) yc
          (aref (fl-vcz g) dst) zc
          (aref (fl-vclip g) dst) 1
          (aref (fl-vc0 g) dst) (clip-lerp-rgba (aref (fl-vc0 g) u) (aref (fl-vc0 g) v) tt)
          (aref (fl-vc1 g) dst) (clip-lerp-rgba (aref (fl-vc1 g) u) (aref (fl-vc1 g) v) tt))
    (dotimes (k 24)
      (setf (aref vt (+ doff k)) (+ (* inv (aref vt (+ uoff k))) (* tt (aref vt (+ voff k)))))))
  nil)

(defun gx-clip-triangle (g ia ib ic)
  "Sutherland-Hodgman near-plane clip of triangle (IA IB IC): returns -1 if no clipping is needed,
   0 if rejected/NaN, or 3/4 clipped polygon vertices written into scratch slots 4..7"
  (declare (type flipper g) (type (unsigned-byte 3) ia ib ic))
  (let ((wa (aref (fl-vw g) ia)) (wb (aref (fl-vw g) ib)) (wc (aref (fl-vw g) ic)))
    (declare (type single-float wa wb wc))
    (when (or (f32-nan-p wa) (f32-nan-p wb) (f32-nan-p wc))
      (gx-gap g +gap-clip+)
      (return-from gx-clip-triangle 0))
    (let ((has-clip (and (= (aref (fl-vclip g) ia) 1) (= (aref (fl-vclip g) ib) 1) (= (aref (fl-vclip g) ic) 1))))
      (when (and (> wa 0.0) (> wb 0.0) (> wc 0.0)
                 (or (not has-clip)
                     (and (>= (+ (aref (fl-vcz g) ia) wa) 0.0)
                          (>= (+ (aref (fl-vcz g) ib) wb) 0.0)
                          (>= (+ (aref (fl-vcz g) ic) wc) 0.0))))
        (return-from gx-clip-triangle -1))
      (unless has-clip (return-from gx-clip-triangle 0))
      (let* ((za (+ (aref (fl-vcz g) ia) wa))
             (zb (+ (aref (fl-vcz g) ib) wb))
             (zc (+ (aref (fl-vcz g) ic) wc))
             (use-z (not (or (and (>= za 0.0) (<= wa 0.0))
                             (and (>= zb 0.0) (<= wb 0.0))
                             (and (>= zc 0.0) (<= wc 0.0)))))
             (da (if use-z za (- wa 1.0e-4)))
             (db (if use-z zb (- wb 1.0e-4)))
             (dc (if use-z zc (- wc 1.0e-4)))
             (n 0))
        (declare (type single-float za zb zc da db dc) (type (signed-byte 32) n))
        (when (and (< da 0.0) (< db 0.0) (< dc 0.0)) (return-from gx-clip-triangle 0))
        (dotimes (e 3)
          (let* ((u (case e (0 ia) (1 ib) (t ic)))
                 (v (case e (0 ib) (1 ic) (t ia)))
                 (du (case e (0 da) (1 db) (t dc)))
                 (dv (case e (0 db) (1 dc) (t da)))
                 (in-u (>= du 0.0))
                 (in-v (>= dv 0.0)))
            (declare (type (unsigned-byte 3) u v) (type single-float du dv))
            (cond
              ((and in-u in-v)
               (when (< n 4) (clip-copy-slot g (+ 4 n) v) (setq n (1+ n))))
              ((and in-u (not in-v))
               (when (< n 4)
                 (let ((den (- du dv)))
                   (declare (type single-float den))
                   (clip-interp-slot g (+ 4 n) u v (if (= den 0.0) 0.0 (/ du den))))
                 (setq n (1+ n))))
              ((and (not in-u) in-v)
               (when (< n 4)
                 (let ((den (- du dv)))
                   (declare (type single-float den))
                   (clip-interp-slot g (+ 4 n) u v (if (= den 0.0) 0.0 (/ du den))))
                 (setq n (1+ n)))
               (when (< n 4) (clip-copy-slot g (+ 4 n) v) (setq n (1+ n)))))))
        n))))

(defun gx-triangle-emit (g ia ib ic)
  "rasterize a valid (post-clip) triangle of vertex slots IA IB IC into the EFB"
  (declare (type flipper g) (type (unsigned-byte 3) ia ib ic))
  (let* ((ax (fix4 (aref (fl-vx g) ia))) (ay (fix4 (aref (fl-vy g) ia)))
         (bx (fix4 (aref (fl-vx g) ib))) (by (fix4 (aref (fl-vy g) ib)))
         (cx (fix4 (aref (fl-vx g) ic))) (cy (fix4 (aref (fl-vy g) ic)))
         (area (edge ax ay bx by cx cy))
         (cull (gx-get g GEN_MODE cull)))
    (declare (type (signed-byte 32) ax ay bx by cx cy) (type (signed-byte 64) area) (type (unsigned-byte 2) cull))
    (when (/= cull 0) (gx-gap g +gap-cull+))
    (when (or (= area 0) (= cull 3) (and (= cull 1) (< area 0)) (and (= cull 2) (> area 0)))
      (return-from gx-triangle-emit nil))
    (setf (fl-triangles g) (wrap 64 (+ (fl-triangles g) 1)))
    ;; clockwise on the screen, the order the edge tests take: B and C swapped for a counter-clockwise one
    (if (< area 0)
        (gx-cover g ax ay cx cy bx by ia ic ib (- area))
        (gx-cover g ax ay bx by cx cy ia ib ic area))
    nil))

(defun gx-triangle (g ia ib ic)
  "the triangle of vertex slots IA IB IC into the EFB"
  (declare (type flipper g) (type (unsigned-byte 2) ia ib ic))
  (let ((n (gx-clip-triangle g ia ib ic)))
    (declare (type (signed-byte 32) n))
    (cond ((= n -1) (gx-triangle-emit g ia ib ic))
          ((= n 3)  (gx-triangle-emit g 4 5 6))
          ((= n 4)  (gx-triangle-emit g 4 5 6) (gx-triangle-emit g 4 6 7))))
  nil)

;;; ---- lines and points ------------------------------------------------------------------------

(defun tex-offset (code)
  "line or point texture coordinate offset for BP 22h code CODE ([LIBOGC] GX_TO_*)"
  (declare (type (unsigned-byte 3) code))
  (case code (1 0.0625) (2 0.125) (3 0.25) (4 0.5) (5 1.0) (t 0.0)))

(defun set-slot (g slot x y z w c0 c1)
  (declare (type flipper g) (type (unsigned-byte 3) slot) (type single-float x y z w) (type u32 c0 c1))
  (setf (aref (fl-vx g) slot) x (aref (fl-vy g) slot) y (aref (fl-vz g) slot) z (aref (fl-vw g) slot) w
        (aref (fl-vclip g) slot) 0
        (aref (fl-vc0 g) slot) c0 (aref (fl-vc1 g) slot) c1)
  nil)

(defun set-slot-vt (g slot coord s tt q)
  (declare (type flipper g) (type (unsigned-byte 2) slot) (type (unsigned-byte 3) coord) (type single-float s tt q))
  (let ((o (+ (* 24 slot) (* 3 coord))))
    (declare (type u32 o))
    (setf (aref (fl-vt g) o) s (aref (fl-vt g) (1+ o)) tt (aref (fl-vt g) (+ o 2)) q))
  nil)

(defun emit-unculled-quad (g)
  "the quad in vertex slots 0-3 drawn without backface culling (lines and points are never culled)"
  (declare (type flipper g))
  (let* ((gm (gx-reg g GEN_MODE)) (cull (gx-field GEN_MODE cull gm)))
    (declare (type u32 gm) (type (unsigned-byte 2) cull))
    (when (/= cull 0)
      (gx-host-flush g)
      (setf (aref (fl-bp g) #x00) (logand gm #xFF3FFF)))
    (gx-host-triangle g 0 1 2)
    (gx-host-triangle g 0 2 3)
    (when (/= cull 0)
      (gx-host-flush g)
      (setf (aref (fl-bp g) #x00) gm)))
  nil)

(defun gx-line (g ia ib)
  "the line segment from slot IA to slot IB, expanded by BP 22h into a screen-space quad; slot IB is preserved for line strips"
  (declare (type flipper g) (type (unsigned-byte 2) ia ib))
  (let* ((ax (aref (fl-vx g) ia)) (ay (aref (fl-vy g) ia)) (az (aref (fl-vz g) ia)) (aw (aref (fl-vw g) ia))
         (ac0 (aref (fl-vc0 g) ia)) (ac1 (aref (fl-vc1 g) ia))
         (bx (aref (fl-vx g) ib)) (by (aref (fl-vy g) ib)) (bz (aref (fl-vz g) ib)) (bw (aref (fl-vw g) ib))
         (bc0 (aref (fl-vc0 g) ib)) (bc1 (aref (fl-vc1 g) ib))
         (lsize (gx-get g LINE_POINT line)))
    (declare (type single-float ax ay az aw bx by bz bw) (type u32 ac0 ac1 bc0 bc1) (type u8 lsize))
    (when (or (w-behind-p aw) (w-behind-p bw)) (gx-gap g +gap-clip+) (return-from gx-line nil))
    (when (= lsize 0) (return-from gx-line nil))
    (let* ((adx (abs (- bx ax))) (ady (abs (- by ay))))
      (declare (type single-float adx ady))
      (when (and (= adx 0.0) (= ady 0.0)) (return-from gx-line nil))
      (let* ((hw (/ (float lsize 1.0) 12.0)) (half (= (gx-get g LINE_POINT half) 1))
             (xmaj (>= adx (if half (* ady 2.0) ady)))
             (ox (if xmaj 0.0 hw)) (oy (if xmaj (if half (* hw 0.5) hw) 0.0))
             (loff (tex-offset (gx-get g LINE_POINT line-offset)))
             (vt (fl-vt g)) (va (fl-vt-a g)) (vb (fl-vt-b g)) (oa (* 24 ia)) (ob (* 24 ib)))
        (declare (type single-float hw ox oy loff) (type u32 oa ob))
        (dotimes (i 24) (setf (aref va i) (aref vt (+ oa i)) (aref vb i) (aref vt (+ ob i))))
        (set-slot g 0 (- ax ox) (- ay oy) az aw ac0 ac1) (set-slot g 1 (- bx ox) (- by oy) bz bw bc0 bc1)
        (set-slot g 2 (+ bx ox) (+ by oy) bz bw bc0 bc1) (set-slot g 3 (+ ax ox) (+ ay oy) az aw ac0 ac1)
        (dotimes (n 8)
          (let* ((k (* 3 n)) (as (aref va k)) (at (aref va (1+ k))) (aq (aref va (+ k 2)))
                 (bs (aref vb k)) (bt (aref vb (1+ k))) (bq (aref vb (+ k 2)))
                 (en (gx-flag COORD_S line (gx-reg g COORD_S (* 2 n))))
                 (da (if en (if (= aq 0.0) loff (* loff aq)) 0.0))
                 (db (if en (if (= bq 0.0) loff (* loff bq)) 0.0)))
            (declare (type u32 k) (type single-float as at aq bs bt bq da db))
            (set-slot-vt g 0 n as at aq) (set-slot-vt g 1 n bs bt bq)
            (set-slot-vt g 2 n (+ bs db) bt bq) (set-slot-vt g 3 n (+ as da) at aq)))
        (emit-unculled-quad g)
        ;; restore slot IB so LINE_STRIP keeps the previous endpoint intact
        (set-slot g ib bx by bz bw bc0 bc1)
        (dotimes (i 24) (setf (aref vt (+ ob i)) (aref vb i))))))
  nil)

(defun gx-point (g ia)
  "the point in slot IA, expanded by BP 22h into a square screen-space quad"
  (declare (type flipper g) (type (unsigned-byte 2) ia))
  (let* ((px (aref (fl-vx g) ia)) (py (aref (fl-vy g) ia)) (pz (aref (fl-vz g) ia)) (pw (aref (fl-vw g) ia))
         (c0 (aref (fl-vc0 g) ia)) (c1 (aref (fl-vc1 g) ia)) (psize (gx-get g LINE_POINT point)))
    (declare (type single-float px py pz pw) (type u32 c0 c1) (type u8 psize))
    (when (w-behind-p pw) (gx-gap g +gap-clip+) (return-from gx-point nil))
    (when (= psize 0) (return-from gx-point nil))
    (let* ((r (/ (float psize 1.0) 12.0)) (poff (tex-offset (gx-get g LINE_POINT point-offset)))
           (vt (fl-vt g)) (va (fl-vt-a g)) (oa (* 24 ia)))
      (declare (type single-float r poff) (type u32 oa))
      (dotimes (i 24) (setf (aref va i) (aref vt (+ oa i))))
      (set-slot g 0 (- px r) (- py r) pz pw c0 c1) (set-slot g 1 (+ px r) (- py r) pz pw c0 c1)
      (set-slot g 2 (+ px r) (+ py r) pz pw c0 c1) (set-slot g 3 (- px r) (+ py r) pz pw c0 c1)
      (dotimes (n 8)
        (let* ((k (* 3 n)) (s (aref va k)) (tt (aref va (1+ k))) (q (aref va (+ k 2)))
               (en (gx-flag COORD_S point (gx-reg g COORD_S (* 2 n))))
               (d (if en (if (= q 0.0) poff (* poff q)) 0.0)))
          (declare (type u32 k) (type single-float s tt q d))
          (set-slot-vt g 0 n s tt q) (set-slot-vt g 1 n (+ s d) tt q)
          (set-slot-vt g 2 n (+ s d) (+ tt d) q) (set-slot-vt g 3 n s (+ tt d) q)))
      (emit-unculled-quad g)))
  nil)

;;; ---- the GPU host's hooks ------------------------------------------------------------------------
;;; A machine that draws GX on a GPU host defines these again (src/sys/gc/gpuvk.lisp): the
;;; triangles go to it instead, it may take the copies (keeping them, state.lisp's
;;; GX-HOST-WRITE-BACK), and the CPU's side of the EFB is brought up to date before anything
;;; reads it there (a copy the host does not take, the CPU's read), cleared where such a copy
;;; clears, and handed back where the CPU writes it.

(declaim (notinline gx-host-triangle gx-host-sync gx-host-clear gx-host-flush gx-host-clock gx-host-copy
                    gx-host-sync-depth gx-host-poked))

(defun gx-host-clock ()
  "the host's real time in microseconds, to time the vertices' transform (0: not timed)"
  0)

(defun gx-host-triangle (g ia ib ic)
  "a triangle of slots IA IB IC to draw"
  (declare (type flipper g) (type (unsigned-byte 2) ia ib ic))
  (gx-triangle g ia ib ic))

(defun gx-host-sync (g)
  "before the EFB's colour (FL-COLOR) is read: what the host drew written there"
  (declare (type flipper g) (ignorable g))
  nil)

(defun gx-host-sync-depth (g)
  "before the EFB's depth (FL-DEPTH) is read: what the host drew written there"
  (declare (type flipper g) (ignorable g))
  nil)

(defun gx-host-poked (g depth)
  "the CPU wrote the CPU's side of the EFB's colour (DEPTH 0) or depth (1): the host takes it from there"
  (declare (type flipper g) (type (unsigned-byte 1) depth) (ignorable g depth))
  nil)

(defun gx-host-clear (g x0 y0 w h)
  "the rectangle the CPU's side just cleared (EFB-CLEAR), to clear on the host"
  (declare (type flipper g) (type u32 x0 y0 w h) (ignorable g x0 y0 w h))
  nil)

(defun gx-host-copy (g)
  "the copy BP 52h asks for, and its clear, taken by the host -> 1, or 0 for the CPU's side to make"
  (declare (type flipper g) (ignorable g))
  0)

(defun gx-host-flush (g)
  "before a register changes: the triangles the host holds drawn with the state they were given in"
  (declare (type flipper g) (ignorable g))
  nil)
