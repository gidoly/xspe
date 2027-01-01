;;;; tex.lisp - GX's textures: the eleven formats' tiles and texels, the TLUTs in texture memory, sampling.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A texture map (0-7) is four BP registers ([LIBOGC] gx.c, _gxtex*ids):
;;;; SETMODE0 (80h-83h, A0h-A3h: wrap s bits 0-1, wrap t 2-3, the
;;;; magnification filter bit 4, the minification's 5-7), SETIMAGE0 (88h-8Bh,
;;;; A8h-ABh: width - 1 bits 0-9, height - 1 10-19, format 20-23), SETIMAGE3
;;;; (94h-97h, B4h-B7h: the image's address / 32) and SETTLUT (98h-9Bh,
;;;; B8h-BBh: the TLUT's place in texture memory's upper half, in 512-byte
;;;; units, bits 0-9; its format, IA8 0, RGB565 1, RGB5A3 2, bits 10-11).
;;;;
;;;; The formats, their tiles in reading order, each tile's texels in reading
;;;; order, big-endian ([LIBOGC] GX_GetTexBufferSize for the tiles' sizes;
;;;; [YAGCD] chapter 17 for the texels' fields; devkitPro's gxtexconv, the
;;;; SDK's encoder, for the order of a tile's bytes):
;;;;
;;;;   0 I4      8 x 8, the even column's in the high nibble    i, i, i, i
;;;;   1 I8      8 x 4                                         i, i, i, i
;;;;   2 IA4     8 x 4, alpha in the high nibble
;;;;   3 IA8     4 x 4, alpha in the high byte
;;;;   4 RGB565  4 x 4                                         opaque
;;;;   5 RGB5A3  4 x 4: bit 15 set RGB555 opaque; clear, alpha 3 bits, RGB444
;;;;   6 RGBA8   4 x 4 in 64 bytes: alpha and red pairs, then green and blue
;;;;   8 CI4     8 x 8 indices, 9 CI8 8 x 4, 10 CI14X2 4 x 4 (the low 14 bits)
;;;;  14 CMPR    8 x 8: four 4 x 4 blocks in reading order, each two RGB565
;;;;             colours and sixteen 2-bit indices, a row a byte from its high
;;;;             bits
;;;;
;;;; A channel of n bits becomes 8 by repeating its bits (v * 17 for 4,
;;;; (v << 3) | (v >> 2) for 5): the documents give v / (2^n - 1) of full
;;;; scale, and the repetition is within one of it. An intensity texture's
;;;; alpha is its intensity, which no document gives ([DOLPHIN]
;;;; TextureDecoder_Common.cpp does so). CMPR's third and fourth colours are
;;;; [DOLPHIN]'s, measured on consoles: in a block of four colours 5/8 of the
;;;; nearer stored colour and 3/8 of the other (YAGCD's thirds are within 11
;;;; of it), in a block of three the mean, and the fourth that mean,
;;;; transparent.
;;;;
;;;; Sampling: the coordinate times the size the texture coordinate's SU
;;;; register gives (BP 30h + 2n, 31h + 2n: size - 1, bits 0-15), then the
;;;; nearest texel, or the four around it weighted in 128ths when the
;;;; magnification filter is linear ([DOLPHIN] VideoBackends/Software
;;;; TextureSampler.cpp: the weights' products summed, then >> 14); clamp,
;;;; repeat or mirror. The level of detail is not computed: the base level,
;;;; through the magnification filter (a gap, +gap-lod+).

(in-package :isa.gx)

;; GX's 11 texture formats (#x18000 + fmt) and RGB5A3's two 16-bit word layouts (#x18010..#x18011).
(macrolet ((def-gx-fmts (&rest specs)
             `(progn
                ,@(loop for (name code tile tlut . rest) in specs
                        for props = (if tlut `(:tile ,tile :tlut-bytes ,tlut) `(:tile ,tile))
                        collect (if (stringp (car rest))
                                    `(deftexfmt ,name (:code ,(+ #x18000 code) :usage (:texture)
                                                       :codec ,(car rest) :block ,tile :props ,props))
                                    `(deftexfmt ,name (:code ,(+ #x18000 code) :usage (:texture)
                                                       ,@(when (car rest) `(:channels ,(car rest))) :props ,props)
                                       ,(cadr rest)))))))
  (def-gx-fmts
    (gx-tex-i4     0  (8 8 32) nil  "GX_I4")
    (gx-tex-i8     1  (8 4 32) nil  (i i i i) (8 (i 8 unorm)))
    (gx-tex-ia4    2  (8 4 32) nil  (i i i a) (8 (a 4 unorm) (i 4 unorm)))
    (gx-tex-ia8    3  (4 4 32) nil  (i i i a) (16 (a 8 unorm) (i 8 unorm)))
    (gx-tex-rgb565 4  (4 4 32) nil  nil       (16 (r 5 unorm) (g 6 unorm) (b 5 unorm)))
    (gx-tex-rgb5a3 5  (4 4 32) nil  "GX_RGB5A3")
    (gx-tex-rgba8  6  (4 4 64) nil  "GX_RGBA8")
    (gx-tex-ci4    8  (8 8 32) 32   "GX_CI4")
    (gx-tex-ci8    9  (8 4 32) 512  "GX_CI8")
    (gx-tex-ci14x2 10 (4 4 32) 2048 "GX_CI14X2")
    (gx-tex-cmpr   14 (8 8 32) nil  "GX_CMPR")
    (gx-rgb555     16 (4 4 32) nil  nil       (16 (x 1 unorm) (r 5 unorm) (g 5 unorm) (b 5 unorm)))
    (gx-a3rgb4     17 (4 4 32) nil  nil       (16 (x 1 unorm) (a 3 unorm) (r 4 unorm) (g 4 unorm) (b 4 unorm)))))

(defun rgba (r g b a) (declare (type u8 r g b a)) (logior (ash r 24) (ash g 16) (ash b 8) a))
(defmacro ch (c i) `(ldb (byte 8 (- 24 (* 8 ,i))) ,c))
(defmacro x6 (v) `(texfmt-widen ,v 6 8))

(defmacro gx-decode (name v)
  "Derive #xRRGGBBAA decode form for word-based DEFTEXFMT NAME over word V."
  (let* ((f (texfmt-find name))
         (binds (mapcar (lambda (s)
                          `(,s (texfmt-widen ,(core::texfmt-field-value-form f s `((0 . ,v)))
                                             ,(second (texfmt-field f s)) 8)))
                        (core::texfmt-used-fields f))))
    (flet ((chan (c) (cond ((eql c 0) 0) ((eql c 1) 255) (t c))))
      (destructuring-bind (r g b a) (core::tf-channels f)
        `(let ,binds (rgba ,(chan r) ,(chan g) ,(chan b) ,(chan a)))))))

(defun rgb565 (v) (declare (type u16 v)) (gx-decode gx-tex-rgb565 v))
(defun rgb5a3 (v) (declare (type u16 v)) (if (logbitp 15 v) (gx-decode gx-rgb555 v) (gx-decode gx-a3rgb4 v)))

(defmacro tile-offset (x y w tw th &optional (tbytes 32))
  (let ((sx (if (= tw 8) -3 -2)) (sy (if (= th 8) -3 -2)))
    `(* ,tbytes (+ (* (ash ,y ,sy) (ash (+ ,w ,(1- tw)) ,sx)) (ash ,x ,sx)))))

;;; ---- declarative texture addressing, decode, wrap, and filter rules (DEFISA GX-TEX) -------------

(defstruct (gx-tex-regs (:conc-name gxt-))
  (w 0 :type u32) (x 0 :type u32) (y 0 :type u32)
  (raw0 0 :type u32) (raw1 0 :type u32)
  (t00 0 :type u32) (t10 0 :type u32) (t01 0 :type u32) (t11 0 :type u32)
  (fu 0 :type u32) (fv 0 :type u32)
  (coord 0 :type u32) (size 0 :type u32)
  (out 0 :type u32))

(defregs gx-tex-regs
  (w :width 32 :slot gxt-w) (x :width 32 :slot gxt-x) (y :width 32 :slot gxt-y)
  (raw0 :width 32 :slot gxt-raw0) (raw1 :width 32 :slot gxt-raw1)
  (t00 :width 32 :slot gxt-t00) (t10 :width 32 :slot gxt-t10)
  (t01 :width 32 :slot gxt-t01) (t11 :width 32 :slot gxt-t11)
  (fu :width 32 :slot gxt-fu) (fv :width 32 :slot gxt-fv)
  (coord :width 32 :slot gxt-coord) (size :width 32 :slot gxt-size)
  (out :width 32 :slot gxt-out))

(defisa gx-tex :width 8 :state gx-tex-regs
  :doc "GX texture addressing, format decode, TLUT lookup, CMPR sub-block, wrap, and bilinear filter rules")

(definsn gx-tex TEX_WRAP "000000 wm:2"
  (:doc "wrap signed texel coordinate COORD into [0, SIZE) by mode WM (0/3 clamp, 1 repeat, 2 mirror)")
  (let ((i (sext 32 (reg coord))) (n (reg size)))
    (declare (type (signed-byte 32) i) (type u32 n))
    (set-reg out
      (case wm
        (1 (wrap 32 (mod i n)))
        (2 (let ((k (mod i (* 2 n)))) (wrap 32 (if (< k n) k (- (* 2 n) 1 k)))))
        (t (cond ((< i 0) 0) ((>= i n) (wrap 32 (1- n))) (t (wrap 32 i))))))))

(definsn gx-tex TEX_LERP "00000100"
  (:doc "bilinear 4-tap filter over T00/T10/T01/T11 with 7-bit fractional weights FU, FV -> OUT")
  (let ((t00 (reg t00)) (t10 (reg t10)) (t01 (reg t01)) (t11 (reg t11))
        (fu (logand (reg fu) 127)) (fv (logand (reg fv) 127)) (res 0))
    (declare (type u32 t00 t10 t01 t11 fu fv res))
    (dotimes (i 4)
      (setq res (wrap 32 (logior (ash res 8)
                                 (ash (+ (* (ch t00 i) (- 128 fu) (- 128 fv)) (* (ch t10 i) fu (- 128 fv))
                                         (* (ch t01 i) (- 128 fu) fv) (* (ch t11 i) fu fv))
                                      -14)))))
    (set-reg out res)))

(definsn gx-tex TLUT_DECODE "000010 tf:2"
  (:doc "decode 16-bit TLUT entry RAW0 in format TF (0 IA8, 1 RGB565, 2/3 RGB5A3) -> #xRRGGBBAA")
  (let ((v (logand (reg raw0) #xFFFF)))
    (declare (type u16 v))
    (set-reg out (case tf (0 (gx-decode gx-tex-ia8 v)) (1 (rgb565 v)) (t (rgb5a3 v))))))

(definsn gx-tex CMPR_BLOCK "000011 idx:2"
  (:doc "decode CMPR/DXT1 sub-block endpoints RAW0/RAW1 at 2-bit palette code IDX -> #xRRGGBBAA")
  (let* ((c0 (logand (reg raw0) #xFFFF)) (c1 (logand (reg raw1) #xFFFF))
         (k0 (rgb565 c0)) (k1 (rgb565 c1)))
    (declare (type u16 c0 c1) (type u32 k0 k1))
    (set-reg out
      (case idx
        (0 k0) (1 k1)
        (t (let ((rgb 0))
             (declare (type u32 rgb))
             (dotimes (i 3)
               (let ((p (ch k0 i)) (q (ch k1 i)))
                 (declare (type u8 p q))
                 (setq rgb (logior (ash rgb 8)
                                   (cond ((<= c0 c1) (ash (+ p q) -1))
                                         ((= idx 2) (ash (+ (* 5 p) (* 3 q)) -3))
                                         (t (ash (+ (* 3 p) (* 5 q)) -3)))))))
             ;; in a block of three colours the fourth is transparent
             (logior (ash rgb 8) (if (and (<= c0 c1) (= idx 3)) 0 255))))))))

(definsn gx-tex TILE_ADDR "0001 fmt:4"
  (:doc "tiled texel byte offset within a texture of width W at (X, Y) for format FMT -> OUT")
  (let ((w (reg w)) (x (reg x)) (y (reg y)))
    (declare (type u32 w x y))
    (set-reg out
      (case fmt
        ((0 8) (wrap 32 (+ (tile-offset x y w 8 8) (* 4 (logand y 7)) (ash (logand x 7) -1))))
        ((1 2 9) (wrap 32 (+ (tile-offset x y w 8 4) (* 8 (logand y 3)) (logand x 7))))
        ((3 4 5 10) (wrap 32 (+ (tile-offset x y w 4 4) (* 2 (+ (* 4 (logand y 3)) (logand x 3))))))
        (6 (wrap 32 (+ (tile-offset x y w 4 4 64) (* 2 (+ (* 4 (logand y 3)) (logand x 3))))))
        (14 (wrap 32 (+ (tile-offset x y w 8 8) (* 8 (+ (* 2 (ldb (byte 1 2) y)) (ldb (byte 1 2) x))))))
        (t 0)))))

(definsn gx-tex DECODE_RAW "0010 fmt:4"
  (:doc "decode raw texel bytes RAW0/RAW1 of non-paletted format FMT (0..6) -> #xRRGGBBAA")
  (let ((r0 (reg raw0)) (r1 (reg raw1)))
    (declare (type u32 r0 r1))
    (set-reg out
      (case fmt
        (0 (let ((i (texfmt-widen (logand r0 15) 4 8))) (rgba i i i i)))
        (1 (gx-decode gx-tex-i8 (logand r0 #xFF)))
        (2 (gx-decode gx-tex-ia4 (logand r0 #xFF)))
        (3 (gx-decode gx-tex-ia8 (logand r0 #xFFFF)))
        (4 (rgb565 (logand r0 #xFFFF)))
        (5 (rgb5a3 (logand r0 #xFFFF)))
        (6 (rgba (ldb (byte 8 0) r0) (ldb (byte 8 8) r1) (ldb (byte 8 0) r1) (ldb (byte 8 8) r0)))
        (t 0)))))

(define-executor gx-tex-step gx-tex)

(declaim (type gx-tex-regs *gx-tex-regs*))
(defvar *gx-tex-regs* (make-gx-tex-regs))

(defun tlut-color-with (st g tlut index)
  "entry INDEX of the TLUT SETTLUT word TLUT names, as #xRRGGBBAA, using scratch state ST"
  (declare (type gx-tex-regs st) (type flipper g) (type u32 tlut index))
  (let* ((a (logand (+ (* 512 (gx-field TEX_TLUT at tlut)) (* 2 index)) (- +tmem-size+ 2)))
         (v (logior (ash (aref (fl-tmem g) a) 8) (aref (fl-tmem g) (1+ a)))))
    (declare (type u32 a) (type u16 v))
    (setf (gxt-raw0 st) v)
    (gx-tex-step st (logior #x08 (logand (gx-field TEX_TLUT format tlut) 3)))
    (gxt-out st)))

(defun tlut-color (g tlut index)
  "entry INDEX of the TLUT SETTLUT word TLUT names, as #xRRGGBBAA"
  (declare (type flipper g) (type u32 tlut index))
  (tlut-color-with *gx-tex-regs* g tlut index))

(defun cmpr-texel-with (st g base x y w)
  (declare (type gx-tex-regs st) (type flipper g) (type u32 base x y w))
  (setf (gxt-w st) w (gxt-x st) x (gxt-y st) y)
  (gx-tex-step st #x1E)
  (let* ((b (+ base (gxt-out st)))
         (c0 (gx-mem-read16 g b +gx-who-tex+ 0))
         (c1 (gx-mem-read16 g (wrap 32 (+ b 2)) +gx-who-tex+ 0))
         (index (ldb (byte 2 (- 6 (* 2 (logand x 3)))) (gx-mem-read8 g (wrap 32 (+ b 4 (logand y 3))) +gx-who-tex+ 0))))
    (declare (type u32 b) (type u16 c0 c1) (type (unsigned-byte 2) index))
    (setf (gxt-raw0 st) c0 (gxt-raw1 st) c1)
    (gx-tex-step st (logior #x0C index))
    (gxt-out st)))

(defun cmpr-texel (g base x y w)
  (declare (type flipper g) (type u32 base x y w))
  (cmpr-texel-with *gx-tex-regs* g base x y w))

(defun tex-texel-with (st g fmt base w x y tlut)
  "texel (X, Y) of a texture of format FMT, W texels wide, at BASE, as #xRRGGBBAA, using scratch state ST"
  (declare (type gx-tex-regs st) (type flipper g) (type (unsigned-byte 4) fmt) (type u32 base w x y tlut))
  (setf (gxt-w st) w (gxt-x st) x (gxt-y st) y)
  (case fmt
    ((0 8) (gx-tex-step st (logior #x10 fmt))
           (let* ((b (gx-mem-read8 g (wrap 32 (+ base (gxt-out st))) +gx-who-tex+ 0))
                  (v (if (= (logand x 1) 0) (ash b -4) (logand b 15))))
             (declare (type u8 b v))
             (if (= fmt 8) (tlut-color-with st g tlut v)
                 (progn (setf (gxt-raw0 st) v) (gx-tex-step st #x20) (gxt-out st)))))
    ((1 2 9) (gx-tex-step st (logior #x10 fmt))
             (let ((b (gx-mem-read8 g (wrap 32 (+ base (gxt-out st))) +gx-who-tex+ 0)))
               (declare (type u8 b))
               (if (= fmt 9) (tlut-color-with st g tlut b)
                   (progn (setf (gxt-raw0 st) b) (gx-tex-step st (logior #x20 fmt)) (gxt-out st)))))
    ((3 4 5 10) (gx-tex-step st (logior #x10 fmt))
                (let ((v (gx-mem-read16 g (wrap 32 (+ base (gxt-out st))) +gx-who-tex+ 0)))
                  (declare (type u16 v))
                  (if (= fmt 10) (tlut-color-with st g tlut (logand v #x3FFF))
                      (progn (setf (gxt-raw0 st) v) (gx-tex-step st (logior #x20 fmt)) (gxt-out st)))))
    (6 (gx-tex-step st #x16)
       (let ((b (+ base (gxt-out st))))
         (declare (type u32 b))
         (setf (gxt-raw0 st) (logior (ash (gx-mem-read8 g b +gx-who-tex+ 0) 8)
                                     (gx-mem-read8 g (wrap 32 (1+ b)) +gx-who-tex+ 0))
               (gxt-raw1 st) (logior (ash (gx-mem-read8 g (wrap 32 (+ b 32)) +gx-who-tex+ 0) 8)
                                     (gx-mem-read8 g (wrap 32 (+ b 33)) +gx-who-tex+ 0)))
         (gx-tex-step st #x26)
         (gxt-out st)))
    (14 (cmpr-texel-with st g base x y w))
    (t (gx-gap g +gap-format+) 0)))

(defun tex-texel (g fmt base w x y tlut)
  "texel (X, Y) of a texture of format FMT, W texels wide, at BASE, as #xRRGGBBAA"
  (declare (type flipper g) (type (unsigned-byte 4) fmt) (type u32 base w x y tlut))
  (tex-texel-with *gx-tex-regs* g fmt base w x y tlut))

(defun wrap-coord (i n mode)
  "texel coordinate I of a size N, clamped (MODE 0), repeated (1) or mirrored (2)"
  (declare (type (signed-byte 32) i) (type u32 n) (type (unsigned-byte 2) mode))
  (let ((st *gx-tex-regs*))
    (setf (gxt-coord st) (wrap 32 i) (gxt-size st) n)
    (gx-tex-step st (logand mode 3))
    (gxt-out st)))

(defun derive-indirect (g gfx s coord)
  "Decode the ordinary 2x3 indirect matrix into displacements in normalized texture space."
  (declare (type flipper g) (type gfx gfx) (type u8 s coord))
  (let* ((order0 (gx-reg g TEV_ORDER (ash s -1)))
         (enabled (gx-field2 TEV_ORDER on0 on1 (logand s 1) order0))
         (cmd (gx-reg g TEV_INDIRECT s)) (i (gx-field TEV_INDIRECT stage cmd))
         (fmt (gx-field TEV_INDIRECT fmt cmd)) (bump (gx-field TEV_INDIRECT bump cmd))
         (m (gx-field TEV_INDIRECT matrix cmd))
         (wrap-s (gx-field TEV_INDIRECT wrap-s cmd)) (wrap-t (gx-field TEV_INDIRECT wrap-t cmd))
         (add-prev (gx-field TEV_INDIRECT add-prev cmd)) (nind (gx-get g GEN_MODE indirect)))
    (declare (type u32 order0 enabled cmd i fmt bump m wrap-s wrap-t add-prev nind))
    (setf (gfx-ref gfx tev-stage s indirect) 0)
    (when (= enabled 1)
      (when (or (/= wrap-s 0) (/= wrap-t 0) (/= add-prev 0)
                (and (< i nind)
                     (or (/= bump 0)
                         (and (/= m 0) (or (> m 3) (/= fmt 0))))))
        (gx-gap g +gap-indirect+))
      (when (and (< i nind) (<= 1 m) (<= m 3)
                 (= fmt 0) (= wrap-s 0) (= wrap-t 0) (= add-prev 0))
        (let* ((o (* 3 (1- m))) (a (gx-reg g IND_MATRIX_A o)) (b (gx-reg g IND_MATRIX_B o))
               (c (gx-reg g IND_MATRIX_C o))
               (expn (logior (gx-field IND_MATRIX_A scale a) (ash (gx-field IND_MATRIX_B scale b) 2)
                             (ash (gx-field IND_MATRIX_C scale c) 4)))
               ;; The exponent is biased by 17 and the signed coefficients have ten fraction bits.
               (factor (bits-f32 (ash (+ (- 127 17 10) expn) 23)))
               (ds (/ factor (float (+ 1 (gx-get g COORD_S size (* 2 coord))) 1.0)))
               (dt (/ factor (float (+ 1 (gx-get g COORD_T size (* 2 coord))) 1.0)))
               (order (gx-reg g IND_ORDER)) (scale (gx-reg g IND_SCALE (ash i -1)))
               (u (gx-fieldn IND_ORDER map0 (* 2 i) order))
               (v (gx-fieldn IND_ORDER coord0 (* 2 i) order))
               (ss (gx-field2 IND_SCALE s0 s1 (logand i 1) scale))
               (tt (gx-field2 IND_SCALE t0 t1 (logand i 1) scale))
               (img (gx-reg g TEX_IMAGE_0 (+ (if (>= u 4) #x20 0) (logand u 3)))))
          (declare (type u32 o a b c expn order scale u v ss tt img) (type single-float factor ds dt))
          (setf (gfx-ref gfx tev-stage s indirect) (1+ u)
                (gfx-ref gfx tev-stage s ind-coord) v
                (gfx-ref gfx tev-stage s ind-bias) (gx-field TEV_INDIRECT bias cmd)
                (gfx-ref gfx tev-stage s ind-s)
                (f32-bits (/ (float (+ 1 (gx-get g COORD_S size (* 2 v))) 1.0)
                             (float (ash (+ 1 (gx-field TEX_IMAGE_0 width img)) ss) 1.0)))
                (gfx-ref gfx tev-stage s ind-t)
                (f32-bits (/ (float (+ 1 (gx-get g COORD_T size (* 2 v))) 1.0)
                             (float (ash (+ 1 (gx-field TEX_IMAGE_0 height img)) tt) 1.0)))
                (gfx-ref gfx tev-stage s ind-sa) (f32-bits (* ds (float (sext 11 (gx-field IND_MATRIX_A ma a)) 1.0)))
                (gfx-ref gfx tev-stage s ind-sb) (f32-bits (* ds (float (sext 11 (gx-field IND_MATRIX_B mc b)) 1.0)))
                (gfx-ref gfx tev-stage s ind-sg) (f32-bits (* ds (float (sext 11 (gx-field IND_MATRIX_C me c)) 1.0)))
                (gfx-ref gfx tev-stage s ind-ta) (f32-bits (* dt (float (sext 11 (gx-field IND_MATRIX_A mb a)) 1.0)))
                (gfx-ref gfx tev-stage s ind-tb) (f32-bits (* dt (float (sext 11 (gx-field IND_MATRIX_B md b)) 1.0)))
                (gfx-ref gfx tev-stage s ind-tg) (f32-bits (* dt (float (sext 11 (gx-field IND_MATRIX_C mf c)) 1.0))))))))
  nil)

(defun tex-level-bytes (fmt w h)
  "byte size of one mipmap level of format FMT and dimensions W x H"
  (declare (type (unsigned-byte 4) fmt) (type u32 w h))
  (case fmt
    ((0 8 14) (* 32 (ash (+ w 7) -3) (ash (+ h 7) -3)))
    ((1 2 9)  (* 32 (ash (+ w 7) -3) (ash (+ h 3) -2)))
    (6        (* 64 (ash (+ w 3) -2) (ash (+ h 3) -2)))
    (t        (* 32 (ash (+ w 3) -2) (ash (+ h 3) -2)))))

(defun f32-log2 (x)
  "approximate log2(X) for positive single-float X (accurate to ~5e-5)"
  (declare (type single-float x))
  (when (<= x 0.0) (return-from f32-log2 -126.0))
  (let* ((bits (f32-bits x))
         (exp (- (the (signed-byte 32) (ldb (byte 8 23) bits)) 127))
         (m (bits-f32 (logior #x3F800000 (ldb (byte 23 0) bits))))
         (y (/ (- m 1.0) (+ m 1.0)))
         (y2 (* y y)))
    (declare (type u32 bits) (type (signed-byte 32) exp) (type single-float m y y2))
    (+ (float exp 1.0)
       (* 2.8853901 y (+ 1.0 (* y2 (+ 0.33333334 (* y2 (+ 0.2 (* y2 0.14285715))))))))))

(defun tex-sample-level (g fmt base w h ws wt tlut lvl u v linear-p)
  "sample mip level LVL of texture at BASE (base size W x H) at base-level texel coords (U, V)"
  (declare (type flipper g) (type (unsigned-byte 4) fmt) (type u32 base w h tlut)
           (type (unsigned-byte 2) ws wt) (type (unsigned-byte 5) lvl)
           (type single-float u v) (type (unsigned-byte 1) linear-p))
  (let ((off base) (lw w) (lh h))
    (declare (type u32 off lw lh))
    (dotimes (k lvl)
      (when (and (= lw 1) (= lh 1)) (return))
      (setq off (logand (wrap 32 (+ off (tex-level-bytes fmt lw lh))) (gx-addr-mask g))
            lw (max 1 (ash lw -1))
            lh (max 1 (ash lh -1))))
    (let ((lu (if (= lvl 0) u (* u (/ (float lw 1.0) (float w 1.0)))))
          (lv (if (= lvl 0) v (* v (/ (float lh 1.0) (float h 1.0))))))
      (declare (type single-float lu lv))
      (if (= linear-p 0)
          (tex-texel g fmt off lw (wrap-coord (floor-s32 lu) lw ws) (wrap-coord (floor-s32 lv) lh wt) tlut)
          (let* ((uf (- (* lu 128.0) 64.0)) (vf (- (* lv 128.0) 64.0))
                 (ui (floor-s32 uf)) (vi (floor-s32 vf))
                 (fu (logand ui 127)) (fv (logand vi 127))
                 (x0 (wrap-coord (ash ui -7) lw ws)) (x1 (wrap-coord (+ (ash ui -7) 1) lw ws))
                 (y0 (wrap-coord (ash vi -7) lh wt)) (y1 (wrap-coord (+ (ash vi -7) 1) lh wt))
                 (t00 (tex-texel g fmt off lw x0 y0 tlut)) (t10 (tex-texel g fmt off lw x1 y0 tlut))
                 (t01 (tex-texel g fmt off lw x0 y1 tlut)) (t11 (tex-texel g fmt off lw x1 y1 tlut))
                 (st *gx-tex-regs*))
            (declare (type (signed-byte 32) ui vi) (type (unsigned-byte 7) fu fv)
                     (type u32 x0 x1 y0 y1 t00 t10 t01 t11))
            (setf (gxt-t00 st) t00 (gxt-t10 st) t10 (gxt-t01 st) t01 (gxt-t11 st) t11
                  (gxt-fu st) fu (gxt-fv st) fv)
            (gx-tex-step st #x04)
            (gxt-out st))))))

(defun tex-blend-rgba (c0 c1 frac)
  "linearly blend two #xRRGGBBAA colours C0 and C1 by FRAC in [0, 1]"
  (declare (type u32 c0 c1) (type single-float frac))
  (let ((inv (- 1.0 frac)) (out 0))
    (declare (type single-float inv) (type u32 out))
    (dotimes (i 4)
      (let* ((a (float (ch c0 i) 1.0)) (b (float (ch c1 i) 1.0))
             (v (floor (+ (* a inv) (* b frac) 0.5))))
        (declare (type single-float a b) (type (signed-byte 32) v))
        (setq out (wrap 32 (logior (ash out 8) (max 0 (min 255 v)))))))
    out))

(defun tex-sample-lod (g map coord s tc base-lod)
  "texture map MAP at normalized coordinates S TC of COORD with level-of-detail BASE-LOD, as #xRRGGBBAA"
  (declare (type flipper g) (type (unsigned-byte 3) map coord) (type single-float s tc base-lod))
  (let* ((hi (if (>= map 4) #x20 0)) (m (logand map 3))
         (mode0 (gx-reg g TEX_MODE_0 (+ hi m))) (mode1 (gx-reg g TEX_MODE_1 (+ hi m)))
         (img0 (gx-reg g TEX_IMAGE_0 (+ hi m))) (img3 (gx-reg g TEX_IMAGE_3 (+ hi m)))
         (tlut (gx-reg g TEX_TLUT (+ hi m)))
         (w (+ (gx-field TEX_IMAGE_0 width img0) 1)) (h (+ (gx-field TEX_IMAGE_0 height img0) 1))
         (fmt (gx-field TEX_IMAGE_0 format img0))
         (base (logand (ash (gx-field TEX_IMAGE_3 address img3) 5) (gx-addr-mask g)))
         (u (* s (float (+ (gx-get g COORD_S size (* 2 coord)) 1) 1.0)))
         (v (* tc (float (+ (gx-get g COORD_T size (* 2 coord)) 1) 1.0)))
         (ws (gx-field TEX_MODE_0 wrap-s mode0)) (wt (gx-field TEX_MODE_0 wrap-t mode0))
         (bias (/ (float (sext 8 (gx-field TEX_MODE_0 bias mode0)) 1.0) 32.0))
         (min-lod (/ (float (gx-field TEX_MODE_1 min-lod mode1) 1.0) 16.0))
         (max-lod (/ (float (gx-field TEX_MODE_1 max-lod mode1) 1.0) 16.0))
         (raw-lod (+ base-lod bias))
         (lod (min max-lod (max min-lod raw-lod)))
         (mag-p (<= raw-lod 0.0))
         (linear-p (if mag-p (gx-field TEX_MODE_0 mag mode0) (gx-field TEX_MODE_0 min mode0)))
         (mip (gx-field TEX_MODE_0 mip mode0)))
    (declare (type u32 mode0 mode1 img0 img3 tlut w h base) (type single-float u v bias min-lod max-lod raw-lod lod)
             (type (unsigned-byte 4) fmt) (type (unsigned-byte 2) ws wt mip) (type (unsigned-byte 1) linear-p))
    (cond
      ((or mag-p (= mip 0) (<= lod 0.0))
       (tex-sample-level g fmt base w h ws wt tlut 0 u v linear-p))
      ((= mip 1)
       (let ((lvl (min 15 (max 0 (floor-s32 (+ lod 0.5))))))
         (declare (type (unsigned-byte 5) lvl))
         (tex-sample-level g fmt base w h ws wt tlut lvl u v linear-p)))
      (t
       (let* ((l0 (min 15 (max 0 (floor-s32 lod))))
              (frac (- lod (float l0 1.0)))
              (c0 (tex-sample-level g fmt base w h ws wt tlut l0 u v linear-p)))
         (declare (type (unsigned-byte 5) l0) (type single-float frac) (type u32 c0))
         (if (or (<= frac 0.0) (>= l0 15))
             c0
             (tex-blend-rgba c0 (tex-sample-level g fmt base w h ws wt tlut (1+ l0) u v linear-p) frac)))))))

(defun tex-sample (g map coord s tc)
  "texture map MAP at the normalized coordinates S TC of texture coordinate COORD, as #xRRGGBBAA"
  (declare (type flipper g) (type (unsigned-byte 3) map coord) (type single-float s tc))
  (tex-sample-lod g map coord s tc 0.0))
