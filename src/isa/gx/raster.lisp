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

(defun round8 (f)
  "a colour channel as a single float, rounded to the nearest of 0-255"
  (declare (type single-float f))
  (cond ((< f 0.0) 0) ((> f 255.0) 255) (t (the (unsigned-byte 8) (floor (+ f 0.5))))))

;;; ---- the TEV ---------------------------------------------------------------------------------

(defun tev-load (g)
  "the TEV's registers PREV, C0-C2 as BP E0h-E7h hold them"
  (declare (type flipper g))
  (dotimes (r 4)
    (let ((ra (bp g (+ #xE0 (* 2 r)))) (bg (bp g (+ #xE1 (* 2 r)))))
      (declare (type u32 ra bg))
      (setf (aref (fl-tr g) (* 4 r)) (sext 11 (ldb (byte 11 0) ra))
            (aref (fl-tr g) (+ (* 4 r) 1)) (sext 11 (ldb (byte 11 12) bg))
            (aref (fl-tr g) (+ (* 4 r) 2)) (sext 11 (ldb (byte 11 0) bg))
            (aref (fl-tr g) (+ (* 4 r) 3)) (sext 11 (ldb (byte 11 12) ra)))))
  nil)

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
              (0 (ldb (byte 8 0) ra))
              (1 (ldb (byte 8 12) bg))
              (2 (ldb (byte 8 0) bg))
              (t (ldb (byte 8 12) ra)))))))

(defun swapped (c table g)
  "colour C (#xRRGGBBAA) through swap table TABLE (BP F6h + 2 TABLE: red, green; F7h: blue, alpha)"
  (declare (type u32 c) (type (unsigned-byte 2) table) (type flipper g))
  (let ((rg (bp g (+ #xF6 (* 2 table)))) (ba (bp g (+ #xF7 (* 2 table)))))
    (declare (type u32 rg ba))
    (rgba (ch c (ldb (byte 2 0) rg)) (ch c (ldb (byte 2 2) rg)) (ch c (ldb (byte 2 0) ba))
          (ch c (ldb (byte 2 2) ba)))))

(defun tev-color-arg (g arg channel ras tex k)
  "colour operand ARG (0-15) in channel CHANNEL (0-2)"
  (declare (type flipper g) (type (unsigned-byte 4) arg) (type (unsigned-byte 2) channel) (type u32 ras tex)
           (type (unsigned-byte 8) k))
  (case arg
    ((0 2 4 6) (aref (fl-tr g) (+ (* 2 arg) channel)))
    ((1 3 5 7) (aref (fl-tr g) (+ (* 2 (- arg 1)) 3)))
    (8 (ch tex channel)) (9 (ch tex 3)) (10 (ch ras channel)) (11 (ch ras 3))
    (12 255) (13 128) (14 k) (t 0)))

(defun tev-alpha-arg (g arg ras tex k)
  (declare (type flipper g) (type (unsigned-byte 3) arg) (type u32 ras tex) (type (unsigned-byte 8) k))
  (case arg
    (0 (aref (fl-tr g) 3)) (1 (aref (fl-tr g) 7)) (2 (aref (fl-tr g) 11)) (3 (aref (fl-tr g) 15))
    (4 (ch tex 3)) (5 (ch ras 3)) (6 k) (t 0)))

(defun tev-combine (a b c d env)
  "one channel of a stage: A B C D through the operation ENV (a colour or alpha environment word)"
  (declare (type (signed-byte 16) a b c d) (type u32 env))
  (let* ((a8 (logand a 255)) (b8 (logand b 255)) (c8 (logand c 255))
         (bias (ldb (byte 2 16) env)) (sub (ldb (byte 1 18) env)) (scale (ldb (byte 2 20) env))
         (cc (+ c8 (ash c8 -7)))
         (lerp (+ (* a8 (- 256 cc)) (* b8 cc)))
         (shl (case scale (1 1) (2 2) (t 0)))
         (tmp (ash (+ (ash lerp shl) (cond ((= scale 3) 0) ((= sub 1) 127) (t 128))) -8))
         (dd (+ d (case bias (1 128) (2 -128) (t 0))))
         (result (ash (+ (ash dd shl) (if (= sub 1) (- tmp) tmp)) (if (= scale 3) -1 0))))
    (declare (type (unsigned-byte 8) a8 b8 c8) (type (unsigned-byte 2) bias scale shl) (type (unsigned-byte 1) sub)
             (type (unsigned-byte 9) cc) (type (signed-byte 32) lerp tmp dd result))
    result))

(defun tev-clamp (v env)
  (declare (type (signed-byte 32) v) (type u32 env))
  (if (logbitp 19 env)
      (clamp8 v)
      (cond ((< v -1024) -1024) ((> v 1023) 1023) (t v))))

(defun tev-compare-color (ar ag ab br bg bb mode)
  "whether a compare operation MODE ((scale << 1) | sub) holds for colour operands A and B, per
   channel for 6-7: bit 0 red, 1 green, 2 blue"
  (declare (type (unsigned-byte 8) ar ag ab br bg bb) (type (unsigned-byte 3) mode))
  (let ((a16 (logior (ash ag 8) ar)) (b16 (logior (ash bg 8) br))
        (a24 (logior (ash ab 16) (ash ag 8) ar)) (b24 (logior (ash bb 16) (ash bg 8) br)))
    (declare (type u32 a16 b16 a24 b24))
    (case mode
      (0 (if (> ar br) 7 0)) (1 (if (= ar br) 7 0))
      (2 (if (> a16 b16) 7 0)) (3 (if (= a16 b16) 7 0))
      (4 (if (> a24 b24) 7 0)) (5 (if (= a24 b24) 7 0))
      (6 (logior (if (> ar br) 1 0) (if (> ag bg) 2 0) (if (> ab bb) 4 0)))
      (t (logior (if (= ar br) 1 0) (if (= ag bg) 2 0) (if (= ab bb) 4 0))))))

(defun tev-stage (g s ras0 ras1 tex)
  "TEV stage S on a pixel whose channels are RAS0 RAS1 and whose stage texel is TEX (#xRRGGBBAA)"
  (declare (type flipper g) (type (unsigned-byte 4) s) (type u32 ras0 ras1 tex))
  (let* ((order (bp g (+ #x28 (ash s -1)))) (odd (logand s 1))
         (chan (ldb (byte 3 (if (= odd 1) 19 7)) order))
         (cenv (bp g (+ #xC0 (* 2 s)))) (aenv (bp g (+ #xC1 (* 2 s))))
         (ksel (bp g (+ #xF6 (ash s -1))))
         (kc (ldb (byte 5 (if (= odd 1) 14 4)) ksel)) (ka (ldb (byte 5 (if (= odd 1) 19 9)) ksel))
         (ras (swapped (case chan (0 ras0) (1 ras1) (t 0)) (ldb (byte 2 0) aenv) g))
         (tx (swapped tex (ldb (byte 2 2) aenv) g))
         (cdest (ldb (byte 2 22) cenv)) (adest (ldb (byte 2 22) aenv))
         (ccmp (= (ldb (byte 2 16) cenv) 3)) (acmp (= (ldb (byte 2 16) aenv) 3))
         (mode (logior (ash (ldb (byte 2 20) cenv) 1) (ldb (byte 1 18) cenv)))
         (amode (logior (ash (ldb (byte 2 20) aenv) 1) (ldb (byte 1 18) aenv)))
         (out0 0) (out1 0) (out2 0) (out3 0))
    (declare (type u32 order cenv aenv ksel ras tx) (type (unsigned-byte 1) odd) (type (unsigned-byte 3) chan mode amode)
             (type (unsigned-byte 5) kc ka) (type (unsigned-byte 2) cdest adest)
             (type (signed-byte 32) out0 out1 out2 out3))
    (when (>= chan 5) (unless (= chan 7) (gx-gap g +gap-indirect+)))
    ;; colour: each channel's operands, then all three written at once (a stage reads the registers
    ;; as they were before it)
    (let ((cmp (if ccmp
                   (tev-compare-color (logand (tev-color-arg g (ldb (byte 4 12) cenv) 0 ras tx (konst g kc 0)) 255)
                                      (logand (tev-color-arg g (ldb (byte 4 12) cenv) 1 ras tx (konst g kc 1)) 255)
                                      (logand (tev-color-arg g (ldb (byte 4 12) cenv) 2 ras tx (konst g kc 2)) 255)
                                      (logand (tev-color-arg g (ldb (byte 4 8) cenv) 0 ras tx (konst g kc 0)) 255)
                                      (logand (tev-color-arg g (ldb (byte 4 8) cenv) 1 ras tx (konst g kc 1)) 255)
                                      (logand (tev-color-arg g (ldb (byte 4 8) cenv) 2 ras tx (konst g kc 2)) 255)
                                      mode)
                   0)))
      (declare (type (unsigned-byte 3) cmp))
      (dotimes (i 3)
        (let* ((a (tev-color-arg g (ldb (byte 4 12) cenv) i ras tx (konst g kc i)))
               (b (tev-color-arg g (ldb (byte 4 8) cenv) i ras tx (konst g kc i)))
               (c (tev-color-arg g (ldb (byte 4 4) cenv) i ras tx (konst g kc i)))
               (d (tev-color-arg g (ldb (byte 4 0) cenv) i ras tx (konst g kc i)))
               (v (tev-clamp (if ccmp (+ d (if (logbitp i cmp) (logand c 255) 0)) (tev-combine a b c d cenv)) cenv)))
          (declare (type (signed-byte 16) a b c d) (type (signed-byte 32) v))
          (case i (0 (setq out0 v)) (1 (setq out1 v)) (t (setq out2 v))))))
    ;; alpha
    (let* ((a (tev-alpha-arg g (ldb (byte 3 13) aenv) ras tx (konst g ka 3)))
           (b (tev-alpha-arg g (ldb (byte 3 10) aenv) ras tx (konst g ka 3)))
           (c (tev-alpha-arg g (ldb (byte 3 7) aenv) ras tx (konst g ka 3)))
           (d (tev-alpha-arg g (ldb (byte 3 4) aenv) ras tx (konst g ka 3)))
           (hold (if acmp
                     (if (>= amode 6)
                         (if (if (= amode 6) (> (logand a 255) (logand b 255)) (= (logand a 255) (logand b 255))) 1 0)
                         ;; R8, GR16, BGR24: the colour operands' comparison, as [DOLPHIN] makes it
                         (logand 1 (tev-compare-color
                                    (logand (tev-color-arg g (ldb (byte 4 12) cenv) 0 ras tx 0) 255)
                                    (logand (tev-color-arg g (ldb (byte 4 12) cenv) 1 ras tx 0) 255)
                                    (logand (tev-color-arg g (ldb (byte 4 12) cenv) 2 ras tx 0) 255)
                                    (logand (tev-color-arg g (ldb (byte 4 8) cenv) 0 ras tx 0) 255)
                                    (logand (tev-color-arg g (ldb (byte 4 8) cenv) 1 ras tx 0) 255)
                                    (logand (tev-color-arg g (ldb (byte 4 8) cenv) 2 ras tx 0) 255)
                                    amode)))
                     0)))
      (declare (type (signed-byte 16) a b c d) (type (unsigned-byte 1) hold))
      (setq out3 (tev-clamp (if acmp (+ d (if (= hold 1) (logand c 255) 0)) (tev-combine a b c d aenv)) aenv)))
    (setf (aref (fl-tr g) (* 4 cdest)) out0
          (aref (fl-tr g) (+ (* 4 cdest) 1)) out1
          (aref (fl-tr g) (+ (* 4 cdest) 2)) out2
          (aref (fl-tr g) (+ (* 4 adest) 3)) out3)
    nil))

;;; ---- the pixel engine --------------------------------------------------------------------------

(defun compare-holds (func a b)
  "a compare function (0 never, 1 <, 2 =, 3 <=, 4 >, 5 /=, 6 >=, 7 always) of A against B"
  (declare (type (unsigned-byte 3) func) (type u32 a b))
  (case func
    (0 nil) (1 (< a b)) (2 (= a b)) (3 (<= a b)) (4 (> a b)) (5 (/= a b)) (6 (>= a b)) (t t)))

(defun alpha-test-passes (g a)
  (declare (type flipper g) (type u8 a))
  (let* ((w (bp g #xF3))
         (p0 (compare-holds (ldb (byte 3 16) w) a (ldb (byte 8 0) w)))
         (p1 (compare-holds (ldb (byte 3 19) w) a (ldb (byte 8 8) w))))
    (case (ldb (byte 2 22) w)
      (0 (and p0 p1)) (1 (or p0 p1)) (2 (not (eq p0 p1))) (t (eq p0 p1)))))

(defun depth-test (g i z)
  "the depth test of pixel I at Z: true when it passes (or is off); Z written when it passes and
   the update is on"
  (declare (type flipper g) (type u32 i z))
  (let ((w (bp g #x40)))
    (declare (type u32 w))
    (if (= (ldb (byte 1 0) w) 0)
        t
        (if (compare-holds (ldb (byte 3 1) w) z (aref (fl-depth g) i))
            (progn (when (logbitp 4 w) (setf (aref (fl-depth g) i) z)) t)
            nil))))

(defun blend-factor (code src dst c alpha-src-dst)
  "a blend factor CODE for channel C of SRC and DST (#xRRGGBBAA) as 256ths; ALPHA-SRC-DST 0 for a
   source factor (code 2, 3 the destination colour), 1 for a destination one (the source colour)"
  (declare (type (unsigned-byte 3) code) (type u32 src dst) (type (unsigned-byte 2) c) (type (unsigned-byte 1) alpha-src-dst))
  (let ((f (case code
             (0 0) (1 255)
             (2 (ch (if (= alpha-src-dst 0) dst src) c)) (3 (- 255 (ch (if (= alpha-src-dst 0) dst src) c)))
             (4 (ch src 3)) (5 (- 255 (ch src 3)))
             (6 (ch dst 3)) (t (- 255 (ch dst 3))))))
    (declare (type u8 f))
    (+ f (ash f -7))))

(defun logic-op (op s d)
  (declare (type (unsigned-byte 4) op) (type u8 s d))
  (logand 255 (case op
                (0 0) (1 (logand s d)) (2 (logand s (lognot d))) (3 s) (4 (logand (lognot s) d)) (5 d) (6 (logxor s d))
                (7 (logior s d)) (8 (lognot (logior s d))) (9 (lognot (logxor s d))) (10 (lognot d))
                (11 (logior s (lognot d))) (12 (lognot s)) (13 (logior (lognot s) d)) (14 (lognot (logand s d))) (t 255))))

(defun efb-store (g i src)
  "the pixel I of the EFB after blending SRC (#xRRGGBBAA) into it, as BP 41h-43h say"
  (declare (type flipper g) (type u32 i src))
  (let* ((cm (bp g #x41)) (fmt (bpf g #x43 0 3))
         (old (aref (fl-color g) i))
         (dst (if (= fmt 1) old (logior (logand old #xFFFFFF00) #xFF)))
         (out 0))
    (declare (type u32 cm old dst out) (type (unsigned-byte 3) fmt))
    (unless (<= fmt 1) (gx-gap g +gap-format+))
    (dotimes (c 4)
      (let ((s (ch src c)) (d (ch dst c)))
        (declare (type u8 s d))
        (setq out (logior (ash out 8)
                          (cond ((logbitp 11 cm) (clamp8 (- d s)))
                                ((logbitp 0 cm)
                                 (min 255 (ash (+ (* s (blend-factor (ldb (byte 3 8) cm) src dst c 0))
                                                  (* d (blend-factor (ldb (byte 3 5) cm) src dst c 1)))
                                               -8)))
                                ((logbitp 1 cm) (logic-op (ldb (byte 4 12) cm) s d))
                                (t s))))))
    ;; the constant alpha, then each channel's 6 high bits in RGBA6
    (when (logbitp 8 (bp g #x42)) (setq out (logior (logand out #xFFFFFF00) (bpf g #x42 0 8))))
    (when (= fmt 1)
      (setq out (rgba (x6 (ldb (byte 6 26) out)) (x6 (ldb (byte 6 18) out)) (x6 (ldb (byte 6 10) out))
                      (x6 (ldb (byte 6 2) out)))))
    (setf (aref (fl-color g) i)
          (logior (if (logbitp 3 cm) (logand out #xFFFFFF00) (logand old #xFFFFFF00))
                  (if (and (logbitp 4 cm) (= fmt 1)) (logand out #xFF) (logand old #xFF))))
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

(defun fix4 (f) (declare (type single-float f)) (clamp-s32 (floor (+ (* f 16.0) 0.5))))

(defun interp (la lb lc wa wb wc fa fb fc)
  "an attribute's value at weights LA LB LC, perspective-correct by the reciprocals WA WB WC"
  (declare (type single-float la lb lc wa wb wc fa fb fc))
  (let ((denom (+ (* la wa) (* lb wb) (* lc wc))))
    (declare (type single-float denom))
    (if (= denom 0.0) 0.0 (/ (+ (* la wa fa) (* lb wb fb) (* lc wc fc)) denom))))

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

(defun ind-scale (val sexp)
  "multiply signed integer VAL by 2^(SEXP - 27) as single-float for IND_MTX"
  (declare (type (signed-byte 32) val) (type (unsigned-byte 6) sexp))
  (* (float val 1.0) (the single-float (expt 2.0f0 (float (- (the (signed-byte 32) sexp) 27) 1.0)))))

(defun pixel-texel (g s la lb lc wa wb wc ia ib ic)
  "the texel stage S reads at weights LA LB LC of the vertices in slots IA IB IC"
  (declare (type flipper g) (type (unsigned-byte 4) s) (type single-float la lb lc wa wb wc) (type (unsigned-byte 2) ia ib ic))
  (let* ((order (bp g (+ #x28 (ash s -1)))) (odd (logand s 1))
         (enabled (ldb (byte 1 (if (= odd 1) 18 6)) order))
         (map (ldb (byte 3 (if (= odd 1) 12 0)) order)) (coord (ldb (byte 3 (if (= odd 1) 15 3)) order)))
    (declare (type u32 order) (type (unsigned-byte 1) odd enabled) (type (unsigned-byte 3) map coord))
    (if (= enabled 0)
        #xFFFFFFFF
        (let* ((vt (fl-vt g)) (o (* 3 coord))
               (q (interp la lb lc wa wb wc (aref vt (+ (* 24 ia) o 2)) (aref vt (+ (* 24 ib) o 2)) (aref vt (+ (* 24 ic) o 2))))
               (s0 (interp la lb lc wa wb wc (aref vt (+ (* 24 ia) o)) (aref vt (+ (* 24 ib) o)) (aref vt (+ (* 24 ic) o))))
               (t0 (interp la lb lc wa wb wc (aref vt (+ (* 24 ia) o 1)) (aref vt (+ (* 24 ib) o 1)) (aref vt (+ (* 24 ic) o 1))))
               (sn (if (= q 0.0) s0 (/ s0 q)))
               (tn (if (= q 0.0) t0 (/ t0 q)))
               (ind (bp g (+ #x10 s)))
               (mid (ldb (byte 4 9) ind)))
          (declare (type single-float q s0 t0 sn tn) (type u32 o ind) (type (unsigned-byte 4) mid))
          (if (or (< mid 1) (> mid 3))
              (tex-sample g map coord sn tn)
              (let* ((bt (ldb (byte 2 0) ind))
                     (fmt (ldb (byte 2 2) ind))
                     (bias-bits (ldb (byte 3 4) ind))
                     (iref (bp g #x27))
                     (imap (ldb (byte 3 (* 6 bt)) iref))
                     (icoord (ldb (byte 3 (+ (* 6 bt) 3)) iref))
                     (io (* 3 icoord))
                     (iq (interp la lb lc wa wb wc (aref vt (+ (* 24 ia) io 2)) (aref vt (+ (* 24 ib) io 2)) (aref vt (+ (* 24 ic) io 2))))
                     (is0 (interp la lb lc wa wb wc (aref vt (+ (* 24 ia) io)) (aref vt (+ (* 24 ib) io)) (aref vt (+ (* 24 ic) io))))
                     (it0 (interp la lb lc wa wb wc (aref vt (+ (* 24 ia) io 1)) (aref vt (+ (* 24 ib) io 1)) (aref vt (+ (* 24 ic) io 1))))
                     (isn (if (= iq 0.0) is0 (/ is0 iq)))
                     (itn (if (= iq 0.0) it0 (/ it0 iq)))
                     (itex (tex-sample g imap icoord isn itn))
                     (mask (case fmt (0 #xFF) (1 #x1F) (2 #x0F) (t #x07)))
                     (bias (if (= fmt 0) -128 1))
                     (bs (+ (logand (ch itex 3) mask) (if (logbitp 0 bias-bits) bias 0)))
                     (btv (+ (logand (ch itex 2) mask) (if (logbitp 1 bias-bits) bias 0)))
                     (bu (+ (logand (ch itex 1) mask) (if (logbitp 2 bias-bits) bias 0)))
                     (mbase (+ #x06 (* 3 (- mid 1))))
                     (r0 (bp g mbase)) (r1 (bp g (+ mbase 1))) (r2 (bp g (+ mbase 2)))
                     (m00 (sext 11 (ldb (byte 11 0) r0))) (m10 (sext 11 (ldb (byte 11 11) r0)))
                     (m01 (sext 11 (ldb (byte 11 0) r1))) (m11 (sext 11 (ldb (byte 11 11) r1)))
                     (m02 (sext 11 (ldb (byte 11 0) r2))) (m12 (sext 11 (ldb (byte 11 11) r2)))
                     (sexp (logior (ldb (byte 2 22) r0) (ash (ldb (byte 2 22) r1) 2) (ash (ldb (byte 2 22) r2) 4)))
                     (su (float (+ (bpf g (+ #x30 (* 2 coord)) 0 16) 1) 1.0))
                     (sv (float (+ (bpf g (+ #x31 (* 2 coord)) 0 16) 1) 1.0))
                     (ds (ind-scale (+ (* m00 bs) (* m01 btv) (* m02 bu)) sexp))
                     (dt (ind-scale (+ (* m10 bs) (* m11 btv) (* m12 bu)) sexp)))
                (declare (type (unsigned-byte 2) bt fmt) (type (unsigned-byte 3) bias-bits imap icoord)
                         (type u32 iref io itex mask mbase r0 r1 r2)
                         (type (unsigned-byte 6) sexp)
                         (type (signed-byte 32) bias bs btv bu m00 m10 m01 m11 m02 m12)
                         (type single-float iq is0 it0 isn itn su sv ds dt))
                (tex-sample g map coord (+ sn (/ ds su)) (+ tn (/ dt sv)))))))))

(defun fog-f20 (reg)
  "20-bit GX fog float in BP EEh / F1h (sign 19, exp 18..11, mant 10..0) as single-float"
  (declare (type u32 reg))
  (bits-f32 (logior (ash (ldb (byte 1 19) reg) 31)
                    (ash (ldb (byte 8 11) reg) 23)
                    (ash (ldb (byte 11 0) reg) 12))))

(defun apply-fog (g color z)
  "apply GX BP fog (EEh-F2h) to RGBA COLOR at 24-bit depth Z; fsel=0 is an exact no-op"
  (declare (type flipper g) (type u32 color z))
  (let* ((f3 (bp g #xF1))
         (fsel (ldb (byte 3 21) f3)))
    (declare (type u32 f3) (type (unsigned-byte 3) fsel))
    (cond
      ((= fsel 0) color)
      ((or (= fsel 2) (>= fsel 4))
       (let* ((a (fog-f20 (bp g #xEE)))
              (c (fog-f20 f3))
              (proj (ldb (byte 1 20) f3))
              (raw (if (= proj 1)
                       (- (* a (/ (float z 1.0) 16777216.0)) c)
                       (let* ((bmag (float (ldb (byte 24 0) (bp g #xEF)) 1.0))
                              (bsh (ldb (byte 5 0) (bp g #xF0)))
                              (zs (ash z (- bsh 24)))
                              (denom (- bmag (float zs 1.0))))
                         (declare (type single-float bmag denom)
                                  (type (unsigned-byte 5) bsh)
                                  (type u32 zs))
                         (if (= denom 0.0) 1.0 (- (/ a denom) c)))))
              (f0 (cond ((< raw 0.0) 0.0) ((> raw 1.0) 1.0) (t raw)))
              (f (case fsel
                   (4 (- 1.0 (the single-float (expt 2.0f0 (* -8.0 f0)))))
                   (5 (- 1.0 (the single-float (expt 2.0f0 (* -8.0 f0 f0)))))
                   (6 (let ((u (- 1.0 f0)))
                        (declare (type single-float u))
                        (the single-float (expt 2.0f0 (* -8.0 u)))))
                   (7 (let ((u (- 1.0 f0)))
                        (declare (type single-float u))
                        (the single-float (expt 2.0f0 (* -8.0 u u)))))
                   (t f0)))
              (inv (- 1.0 f))
              (fc (bp g #xF2))
              (r (round8 (+ (* inv (float (ch color 0) 1.0)) (* f (float (ldb (byte 8 16) fc) 1.0)))))
              (gr (round8 (+ (* inv (float (ch color 1) 1.0)) (* f (float (ldb (byte 8 8) fc) 1.0)))))
              (b (round8 (+ (* inv (float (ch color 2) 1.0)) (* f (float (ldb (byte 8 0) fc) 1.0))))))
         (declare (type single-float a c raw f0 f inv) (type (unsigned-byte 1) proj) (type u32 fc))
         (rgba r gr b (ch color 3))))
      (t
       (gx-gap g +gap-fog+)
       color))))

(defun gx-pixel (g x y la lb lc ia ib ic)
  "pixel (X, Y) of the triangle in slots IA IB IC, at the weights LA LB LC"
  (declare (type flipper g) (type u32 x y) (type single-float la lb lc) (type (unsigned-byte 2) ia ib ic))
  (let* ((i (+ (* y +efb-width+) x))
         (zf (+ (* la (aref (fl-vz g) ia)) (* lb (aref (fl-vz g) ib)) (* lc (aref (fl-vz g) ic))))
         (z (cond ((< zf 0.0) 0) ((> zf 16777215.0) #xFFFFFF) (t (the u32 (floor (+ zf 0.5))))))
         (zop (bpf g #xF5 2 2))
         (early (and (= (bpf g #x43 6 1) 1) (= zop 0))))
    (declare (type u32 i z) (type (unsigned-byte 2) zop) (type single-float zf))
    (when (or (not early) (depth-test g i z))
      (let* ((wa (/ 1.0 (aref (fl-vw g) ia))) (wb (/ 1.0 (aref (fl-vw g) ib))) (wc (/ 1.0 (aref (fl-vw g) ic)))
             (c0 (chan-interp la lb lc wa wb wc (aref (fl-vc0 g) ia) (aref (fl-vc0 g) ib) (aref (fl-vc0 g) ic)))
             (c1 (chan-interp la lb lc wa wb wc (aref (fl-vc1 g) ia) (aref (fl-vc1 g) ib) (aref (fl-vc1 g) ic)))
             (stages (+ (bpf g #x00 10 4) 1))
             (last-tex 0))
        (declare (type single-float wa wb wc) (type u32 c0 c1 last-tex) (type (unsigned-byte 5) stages))
        (tev-load g)
        (dotimes (s stages)
          (let ((tx (pixel-texel g s la lb lc wa wb wc ia ib ic)))
            (declare (type u32 tx))
            (setq last-tex tx)
            (tev-stage g s c0 c1 tx)))
        ;; Z-texture (BP F4h bias, BP F5h type bits 0-1, op bits 2-3: 0 off, 1 add, 2 replace)
        (when (/= zop 0)
          (let* ((ztype (bpf g #xF5 0 2))
                 (zbias (bpf g #xF4 0 24))
                 (ztex (case ztype
                         (0 (ch last-tex 3))
                         (1 (logior (ash (ch last-tex 3) 8) (ch last-tex 2)))
                         (2 (logior (ash (ch last-tex 0) 16) (ash (ch last-tex 1) 8) (ch last-tex 2)))
                         (t 0))))
            (declare (type (unsigned-byte 2) ztype) (type u32 zbias ztex))
            (setq z (logand (if (= zop 1) (+ z ztex zbias) (+ ztex zbias)) #xFFFFFF))))
        ;; the last stage's destinations hold the result
        (let* ((cd (bpf g (+ #xC0 (* 2 (- stages 1))) 22 2)) (ad (bpf g (+ #xC1 (* 2 (- stages 1))) 22 2))
               (tr (fl-tr g))
               (out (rgba (logand (aref tr (* 4 cd)) 255) (logand (aref tr (+ (* 4 cd) 1)) 255)
                          (logand (aref tr (+ (* 4 cd) 2)) 255) (logand (aref tr (+ (* 4 ad) 3)) 255))))
          (declare (type (unsigned-byte 2) cd ad) (type u32 out))
          (setq out (apply-fog g out z))
          (when (and (alpha-test-passes g (ch out 3)) (or early (depth-test g i z)))
            (efb-store g i out)
            (setf (fl-pixels g) (wrap 64 (+ (fl-pixels g) 1))))))))
  nil)

(defun gx-cover (g ax ay bx by cx cy ia ib ic area)
  "the pixels a triangle clockwise on the screen (12.4 vertices A B C of slots IA IB IC, twice its
   area AREA in 256ths of a pixel) covers inside the scissor and the EFB"
  (declare (type flipper g) (type (signed-byte 32) ax ay bx by cx cy) (type (unsigned-byte 2) ia ib ic)
           (type (signed-byte 64) area))
  (let* ((s20 (bp g #x20)) (s21 (bp g #x21)) (off (bp g #x59))
         ;; the scissor in screen pixels; a screen pixel lands in the EFB moved back by the offset
         (ox (- (* 2 (ldb (byte 10 0) off)) 342)) (oy (- (* 2 (ldb (byte 10 10) off)) 342))
         (left (max (- (ldb (byte 11 12) s20) 342) ox)) (top (max (- (ldb (byte 11 0) s20) 342) oy))
         (right (min (- (ldb (byte 11 12) s21) 342) (+ ox (- +efb-width+ 1))))
         (bottom (min (- (ldb (byte 11 0) s21) 342) (+ oy (- +efb-height+ 1))))
         (x0 (max left (ash (min ax bx cx) -4))) (x1 (min right (ash (+ (max ax bx cx) 15) -4)))
         (y0 (max top (ash (min ay by cy) -4))) (y1 (min bottom (ash (+ (max ay by cy) 15) -4)))
         (fa (/ 1.0 (float area 1.0)))
         (tab (top-left-p ax ay bx by)) (tbc (top-left-p bx by cx cy)) (tca (top-left-p cx cy ax ay))
         (y y0))
    (declare (type u32 s20 s21 off) (type (signed-byte 32) ox oy left top right bottom x0 x1 y0 y1 y)
             (type single-float fa))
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
          (setq x (+ x 1))))
      (setq y (+ y 1))))
  nil)

(defun gx-triangle (g ia ib ic)
  "the triangle of vertex slots IA IB IC into the EFB"
  (declare (type flipper g) (type (unsigned-byte 2) ia ib ic))
  (when (or (<= (aref (fl-vw g) ia) 0.0) (<= (aref (fl-vw g) ib) 0.0) (<= (aref (fl-vw g) ic) 0.0))
    (gx-gap g +gap-clip+)
    (return-from gx-triangle nil))
  (let* ((ax (fix4 (aref (fl-vx g) ia))) (ay (fix4 (aref (fl-vy g) ia)))
         (bx (fix4 (aref (fl-vx g) ib))) (by (fix4 (aref (fl-vy g) ib)))
         (cx (fix4 (aref (fl-vx g) ic))) (cy (fix4 (aref (fl-vy g) ic)))
         (area (edge ax ay bx by cx cy))
         (cull (bpf g #x00 14 2)))
    (declare (type (signed-byte 32) ax ay bx by cx cy) (type (signed-byte 64) area) (type (unsigned-byte 2) cull))
    (when (/= cull 0) (gx-gap g +gap-cull+))
    (when (or (= area 0) (= cull 3) (and (= cull 1) (< area 0)) (and (= cull 2) (> area 0)))
      (return-from gx-triangle nil))
    (setf (fl-triangles g) (wrap 64 (+ (fl-triangles g) 1)))
    ;; clockwise on the screen, the order the edge tests take: B and C swapped for a counter-clockwise one
    (if (< area 0)
        (gx-cover g ax ay cx cy bx by ia ic ib (- area))
        (gx-cover g ax ay bx by cx cy ia ib ic area))
    nil))

;;; ---- lines and points ------------------------------------------------------------------------

(defun tex-offset (code)
  "line or point texture coordinate offset for BP 22h code CODE ([LIBOGC] GX_TO_*)"
  (declare (type (unsigned-byte 3) code))
  (case code (1 0.0625) (2 0.125) (3 0.25) (4 0.5) (5 1.0) (t 0.0)))

(defun set-slot (g slot x y z w c0 c1)
  (declare (type flipper g) (type (unsigned-byte 2) slot) (type single-float x y z w) (type u32 c0 c1))
  (setf (aref (fl-vx g) slot) x (aref (fl-vy g) slot) y (aref (fl-vz g) slot) z (aref (fl-vw g) slot) w
        (aref (fl-vc0 g) slot) c0 (aref (fl-vc1 g) slot) c1)
  nil)

(defun set-slot-vt (g slot coord s tt q)
  (declare (type flipper g) (type (unsigned-byte 2) slot) (type (unsigned-byte 3) coord) (type single-float s tt q))
  (let ((o (+ (* 24 slot) (* 3 coord))))
    (declare (type u32 o))
    (setf (aref (fl-vt g) o) s (aref (fl-vt g) (+ o 1)) tt (aref (fl-vt g) (+ o 2)) q))
  nil)

(defun emit-unculled-quad (g)
  "the quad in vertex slots 0-3 drawn without backface culling (lines and points are never culled)"
  (declare (type flipper g))
  (let* ((gm (bp g #x00)) (cull (ldb (byte 2 14) gm)))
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
         (lsize (bpf g #x22 0 8)))
    (declare (type single-float ax ay az aw bx by bz bw) (type u32 ac0 ac1 bc0 bc1) (type u8 lsize))
    (when (or (<= aw 0.0) (<= bw 0.0))
      (gx-gap g +gap-clip+)
      (return-from gx-line nil))
    (when (= lsize 0) (return-from gx-line nil))
    (let* ((dx (- bx ax)) (dy (- by ay))
           (adx (if (< dx 0.0) (- dx) dx)) (ady (if (< dy 0.0) (- dy) dy)))
      (declare (type single-float dx dy adx ady))
      (when (and (= adx 0.0) (= ady 0.0)) (return-from gx-line nil))
      (let* ((hw (/ (float lsize 1.0) 12.0))
             (half (= (bpf g #x22 22 1) 1))
             (xmaj (>= adx (if half (* ady 2.0) ady)))
             (ox (if xmaj 0.0 hw))
             (oy (if xmaj (if half (* hw 0.5) hw) 0.0))
             (loff (tex-offset (bpf g #x22 16 3)))
             (vt (fl-vt g)) (va (fl-vt-a g)) (vb (fl-vt-b g))
             (oa (* 24 ia)) (ob (* 24 ib)))
        (declare (type single-float hw ox oy loff) (type u32 oa ob))
        (dotimes (i 24)
          (setf (aref va i) (aref vt (+ oa i))
                (aref vb i) (aref vt (+ ob i))))
        (set-slot g 0 (- ax ox) (- ay oy) az aw ac0 ac1)
        (set-slot g 1 (- bx ox) (- by oy) bz bw bc0 bc1)
        (set-slot g 2 (+ bx ox) (+ by oy) bz bw bc0 bc1)
        (set-slot g 3 (+ ax ox) (+ ay oy) az aw ac0 ac1)
        (dotimes (n 8)
          (let* ((k (* 3 n))
                 (as (aref va k)) (at (aref va (+ k 1))) (aq (aref va (+ k 2)))
                 (bs (aref vb k)) (bt (aref vb (+ k 1))) (bq (aref vb (+ k 2)))
                 (en (logbitp 18 (bp g (+ #x30 (* 2 n)))))
                 (da (if en (if (= aq 0.0) loff (* loff aq)) 0.0))
                 (db (if en (if (= bq 0.0) loff (* loff bq)) 0.0)))
            (declare (type u32 k) (type single-float as at aq bs bt bq da db))
            (set-slot-vt g 0 n as at aq)
            (set-slot-vt g 1 n bs bt bq)
            (set-slot-vt g 2 n (+ bs db) bt bq)
            (set-slot-vt g 3 n (+ as da) at aq)))
        (emit-unculled-quad g)
        ;; restore slot IB so LINE_STRIP keeps the previous endpoint intact
        (set-slot g ib bx by bz bw bc0 bc1)
        (dotimes (i 24) (setf (aref vt (+ ob i)) (aref vb i))))))
  nil)

(defun gx-point (g ia)
  "the point in slot IA, expanded by BP 22h into a square screen-space quad"
  (declare (type flipper g) (type (unsigned-byte 2) ia))
  (let* ((px (aref (fl-vx g) ia)) (py (aref (fl-vy g) ia)) (pz (aref (fl-vz g) ia)) (pw (aref (fl-vw g) ia))
         (c0 (aref (fl-vc0 g) ia)) (c1 (aref (fl-vc1 g) ia))
         (psize (bpf g #x22 8 8)))
    (declare (type single-float px py pz pw) (type u32 c0 c1) (type u8 psize))
    (when (<= pw 0.0)
      (gx-gap g +gap-clip+)
      (return-from gx-point nil))
    (when (= psize 0) (return-from gx-point nil))
    (let* ((r (/ (float psize 1.0) 12.0))
           (poff (tex-offset (bpf g #x22 19 3)))
           (vt (fl-vt g)) (va (fl-vt-a g)) (oa (* 24 ia)))
      (declare (type single-float r poff) (type u32 oa))
      (dotimes (i 24) (setf (aref va i) (aref vt (+ oa i))))
      (set-slot g 0 (- px r) (- py r) pz pw c0 c1)
      (set-slot g 1 (+ px r) (- py r) pz pw c0 c1)
      (set-slot g 2 (+ px r) (+ py r) pz pw c0 c1)
      (set-slot g 3 (- px r) (+ py r) pz pw c0 c1)
      (dotimes (n 8)
        (let* ((k (* 3 n))
               (s (aref va k)) (tt (aref va (+ k 1))) (q (aref va (+ k 2)))
               (en (logbitp 19 (bp g (+ #x30 (* 2 n)))))
               (d (if en (if (= q 0.0) poff (* poff q)) 0.0)))
          (declare (type u32 k) (type single-float s tt q d))
          (set-slot-vt g 0 n s tt q)
          (set-slot-vt g 1 n (+ s d) tt q)
          (set-slot-vt g 2 n (+ s d) (+ tt d) q)
          (set-slot-vt g 3 n s (+ tt d) q)))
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
