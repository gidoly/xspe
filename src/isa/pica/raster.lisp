;;;; raster.lisp - the reference PICA200: a batch's triangles clipped, rasterized and coloured into memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the PICA's rasterizer and fragment units do with the vertex batch
;;;; of draw.lisp, into the colour and depth buffers in memory (pica-read32,
;;;; pica-write32), as [SCARLETNX] raster.c, its port of Azahar's software
;;;; rasterizer (sw_rasterizer.cpp, sw_clipper.cpp) [AZAHAR], does:
;;;;
;;;;   clipping   Sutherland-Hodgman against x = +-w, y = +-w, z = 0, z = -w,
;;;;              w = 0.00001 (and the custom plane, not described yet: its
;;;;              triangles are drawn unclipped by it, counted)
;;;;   screen     the perspective divide, the viewport (float24 half sizes,
;;;;              a signed 10-bit corner); the attributes divided by w
;;;;   coverage   pixel centres in 12.4 fixed point; the top-left rule by a
;;;;              bias of -1 on right and flat-bottom edges; culling by
;;;;              CULL_MODE; the scissor (include, exclude)
;;;;   fragments  depth z/w * DEPTH_RANGE + DEPTH_NEAR clamped (W-buffering:
;;;;              times w); the colour and texture coordinates perspective-
;;;;              correct; the textures sampled nearest (units 0-2, 2D and
;;;;              projected); the TEV stages, the alpha test, fog, stencil
;;;;              and depth, blending or the logic op, the write masks
;;;;              (frag.lisp)
;;;;
;;;; The frame buffer is in 8x8 tiles, its rows from the bottom (FB_SIZE).
;;;; Not described here, counted by PICA-RASTER-REFUSE and drawn without:
;;;; fragment lighting (its primary and secondary colours are 0), the
;;;; procedural texture (unit 3, black), cube and shadow textures and the
;;;; shadow pass, the custom clip plane.

(in-package :isa.pica)

(defconstant +pr-max-vertices+ 12)
(defconstant +pr-vertex-floats+ 27)     ; the batch's 24 words, then the screen x y z

(declaim (type (simple-array single-float (324)) *pr-a* *pr-b*)
         (type (simple-array u32 (8)) *pr-refused*)
         (type u32 *pr-pixels* *pr-triangles*))
(defvar *pr-a* (make-array 324 :element-type 'single-float :initial-element 0.0))
(defvar *pr-b* (make-array 324 :element-type 'single-float :initial-element 0.0))
(defvar *pr-refused* (make-array 8 :element-type 'u32 :initial-element 0)
  "counts of what the reference does not describe: 0 lighting, 1 proctex, 2 cube or shadow, 3 the shadow pass,
   4 the clip plane")
(defvar *pr-pixels* 0)
(defvar *pr-triangles* 0)

(defun pica-raster-refuse (why)
  (declare (type u32 why))
  (setf (aref *pr-refused* why) (wrap 32 (+ (aref *pr-refused* why) 1)))
  nil)

(defmacro pr-v (buf i k) `(aref ,buf (+ (* ,i +pr-vertex-floats+) ,k)))

(defun pr-mul (a b)
  "the PICA's product of two single floats: 0 * inf is +0 (float.lisp)"
  (declare (type single-float a b))
  (bits-f32 (pica-mul (f32-bits a) (f32-bits b))))

(defun pr-s32 (x)
  "X toward zero as a signed integer, a NaN or out of range #x80000000 as -2^31 (float.lisp's PICA-TO-S32)"
  (declare (type single-float x))
  (sext 32 (pica-to-s32 (f32-bits x))))

(defun pr-round (x)
  "X rounded to the nearest integer, halves away from zero (C's roundf)"
  (declare (type single-float x))
  (bits-f32 (fround-int :f32 :rna (f32-bits x))))

;;; ---- clipping ---------------------------------------------------------------------------------

(defun pr-edge-distance (buf i e)
  "the distance of vertex I of BUF from clipping edge E (0-6)"
  (declare (type (simple-array single-float (324)) buf) (type u32 i e))
  (let ((x (pr-v buf i 0)) (y (pr-v buf i 1)) (z (pr-v buf i 2)) (w (pr-v buf i 3)))
    (declare (type single-float x y z w))
    (case e
      (0 (+ (pr-mul x -1.0) w)) (1 (+ x w)) (2 (+ (pr-mul y -1.0) w)) (3 (+ y w))
      (4 (pr-mul z -1.0)) (5 (+ z w))
      (otherwise (+ w 0.00001)))))

(defun pr-inside (buf i e)
  "1 when vertex I of BUF is inside edge E (a margin of 1e-8)"
  (declare (type (simple-array single-float (324)) buf) (type u32 i e))
  (if (>= (pr-edge-distance buf i e) -0.00000001) 1 0))

(defun pr-lerp (from a b factor to o)
  "vertex O of TO: every attribute FACTOR of vertex A and 1 - FACTOR of vertex B of FROM (Vertex::Lerp)"
  (declare (type (simple-array single-float (324)) from to) (type u32 a b o) (type single-float factor))
  (dotimes (k 24)
    (setf (pr-v to o k)
          (if (or (= k 17) (= k 21))
              (pr-v from a k)
              (+ (pr-mul (pr-v from a k) factor) (pr-mul (pr-v from b k) (- 1.0 factor))))))
  nil)

(defun pr-copy (from a to o)
  (declare (type (simple-array single-float (324)) from to) (type u32 a o))
  (dotimes (k +pr-vertex-floats+) (setf (pr-v to o k) (pr-v from a k)))
  nil)

(defun pr-clip (e in n out)
  "the N vertices of IN clipped against edge E into OUT -> their count"
  (declare (type u32 e n) (type (simple-array single-float (324)) in out))
  (let ((count 0) (ref (- n 1)))
    (declare (type u32 count ref))
    (dotimes (i n)
      (let ((vin (pr-inside in i e)) (rin (pr-inside in ref e)))
        (declare (type u1 vin rin))
        (when (and (/= vin rin) (< count +pr-max-vertices+))
          (let ((dp (pr-edge-distance in i e)) (dpp (pr-edge-distance in ref e)))
            (declare (type single-float dp dpp))
            (pr-lerp in i ref (/ dpp (- dpp dp)) out count)
            (setq count (+ count 1))))
        (when (and (= vin 1) (< count +pr-max-vertices+))
          (pr-copy in i out count)
          (setq count (+ count 1))))
      (setq ref i))
    count))

;;; ---- the screen ----------------------------------------------------------------------------------

(defun pr-screen (g buf i)
  "vertex I: the perspective divide and the viewport (MakeScreenCoords)"
  (declare (type pica-gpu g) (type (simple-array single-float (324)) buf) (type u32 i))
  (let* ((hx (pica-f24 (pg-reg g +r-viewport-x+))) (hy (pica-f24 (pg-reg g +r-viewport-y+)))
         (corner (pg-reg g +r-viewport-corner+))
         (cx (float (sext 10 (ldb (byte 10 0) corner)) 1.0)) (cy (float (sext 10 (ldb (byte 10 16) corner)) 1.0))
         (iw (/ 1.0 (pr-v buf i 3))))
    (declare (type single-float hx hy cx cy iw) (type u32 corner))
    (setf (pr-v buf i 3) iw)
    ;; the quaternion, the colour, the texture coordinates, tc0's w and the view vector over w
    (dotimes (j 20)
      (let ((k (+ j 4)))
        (declare (type u32 k))
        (unless (or (= k 17) (= k 21))
          (setf (pr-v buf i k) (pr-mul (pr-v buf i k) iw)))))
    (setf (pr-v buf i 24) (+ (pr-mul (+ (pr-mul (pr-v buf i 0) iw) 1.0) hx) cx)
          (pr-v buf i 25) (+ (pr-mul (+ (pr-mul (pr-v buf i 1) iw) 1.0) hy) cy)
          (pr-v buf i 26) (pr-mul (pr-v buf i 2) iw)))
  nil)

(defun pr-fix (f)
  "a screen coordinate in 12.4 fixed point, as a u16 (Fix12P4: a negative one wraps)"
  (declare (type single-float f))
  (ldb (byte 16 0) (pr-s32 (pr-round (* f 16.0)))))

(defun pr-area (ax ay bx by cx cy)
  (declare (type s32 ax ay bx by cx cy))
  (- (* (- bx ax) (- cy ay)) (* (- by ay) (- cx ax))))

(defun pr-right-or-flat-bottom (vx vy ax ay bx by)
  "is the vertex V right of the edge A B, or below it when it is flat"
  (declare (type s32 vx vy ax ay bx by))
  (if (= ay by)
      (< vy ay)
      (< vx (+ ax (truncate (* (- bx ax) (- vy ay)) (- by ay))))))

(defun pica-covers (x0 y0 x1 y1 x2 y2 px py)
  "1 when the triangle of 12.4 vertices covers the pixel whose centre is (PX, PY) (12.4), as PR-PROCESS
   tests it with no culling: the vertices in the order of a positive area, each edge's weight with a bias
   of -1 when the third vertex is right of it or below it flat (PR-RIGHT-OR-FLAT-BOTTOM)"
  (declare (type s32 x0 y0 x1 y1 x2 y2 px py))
  (when (<= (pr-area x0 y0 x1 y1 x2 y2) 0)
    (return-from pica-covers (if (> (pr-area x0 y0 x2 y2 x1 y1) 0) (pica-covers x0 y0 x2 y2 x1 y1 px py) 0)))
  (let ((w0 (+ (if (pr-right-or-flat-bottom x0 y0 x1 y1 x2 y2) -1 0) (pr-area x1 y1 x2 y2 px py)))
        (w1 (+ (if (pr-right-or-flat-bottom x1 y1 x2 y2 x0 y0) -1 0) (pr-area x2 y2 x0 y0 px py)))
        (w2 (+ (if (pr-right-or-flat-bottom x2 y2 x0 y0 x1 y1) -1 0) (pr-area x0 y0 x1 y1 px py))))
    (declare (type s32 w0 w1 w2))
    (if (and (>= w0 0) (>= w1 0) (>= w2 0)) 1 0)))

;;; ---- memory ----------------------------------------------------------------------------------------

(defun pr-write-bytes (pa n v)
  "the N (1-4) low bytes of V at physical PA, little-endian"
  (declare (type u32 pa v) (type (unsigned-byte 3) n))
  (dotimes (i n)
    (let* ((a (wrap 32 (+ pa i))) (w (logand a (lognot 3))) (sh (* 8 (logand a 3))))
      (declare (type u32 a w sh))
      (pica-write32 w (logior (logand (pica-read32 w) (lognot (ash #xFF sh))) (ash (ldb (byte 8 (* 8 i)) v) sh)))))
  nil)

(defun pr-pixel-at (g base x y bpp)
  "the byte address of pixel (X, Y) of the buffer at BASE (8-byte units), rows from the bottom"
  (declare (type pica-gpu g) (type u32 base x y bpp))
  (let* ((size (pg-reg g +r-fb-size+)) (w (ldb (byte 11 0) size)) (h (ldb (byte 10 12) size)))
    (declare (type u32 size w h))
    (wrap 32 (+ (* 8 (ldb (byte 28 0) base)) (pica-tile8-offset x (wrap 32 (- h y)) w bpp)))))

(defun pr-color-format (g)
  "FB_COLOR_FORMAT as the transfers' numbering (pica-pixel-decode's)"
  (declare (type pica-gpu g))
  (case (ldb (byte 3 16) (pg-reg g +r-fb-color-format+)) (0 0) (1 1) (2 3) (3 2) (4 4) (otherwise 7)))

(defun pr-get-color (g x y)
  (declare (type pica-gpu g) (type u32 x y))
  (let* ((f (pr-color-format g)) (bpp (pica-pixel-bytes f)))
    (declare (type u32 f bpp))
    (if (= bpp 0) 0
        (pica-pixel-decode f (pica-read-bytes (pr-pixel-at g (pg-reg g +r-fb-color-addr+) x y bpp) bpp)))))

(defun pr-put-color (g x y c)
  (declare (type pica-gpu g) (type u32 x y c))
  (let* ((f (pr-color-format g)) (bpp (pica-pixel-bytes f)))
    (declare (type u32 f bpp))
    (unless (= bpp 0)
      (pr-write-bytes (pr-pixel-at g (pg-reg g +r-fb-color-addr+) x y bpp) bpp (pica-pixel-encode f c))))
  nil)

(defun pr-depth-bytes (g)
  (declare (type pica-gpu g))
  (case (ldb (byte 2 0) (pg-reg g +r-fb-depth-format+)) (0 2) (2 3) (3 4) (otherwise 0)))

(defun pr-depth-word (g x y)
  "the depth buffer's bytes at (X, Y), little-endian (the stencil the fourth byte)"
  (declare (type pica-gpu g) (type u32 x y))
  (let ((bpp (pr-depth-bytes g)))
    (if (= bpp 0) 0 (pica-read-bytes (pr-pixel-at g (pg-reg g +r-fb-depth-addr+) x y bpp) bpp))))

(defun pr-depth-put (g x y first count v)
  "bytes FIRST .. FIRST + COUNT - 1 of V into the depth buffer at (X, Y)"
  (declare (type pica-gpu g) (type u32 x y first count v))
  (let ((bpp (pr-depth-bytes g)))
    (unless (= bpp 0)
      (pr-write-bytes (+ (pr-pixel-at g (pg-reg g +r-fb-depth-addr+) x y bpp) first) count (ash v (* -8 first)))))
  nil)

(defun pr-stencil-update (g x y action old ref write)
  (declare (type pica-gpu g) (type u32 x y action old ref write))
  (let* ((st (pg-reg g +r-om-stencil+)) (mask (ldb (byte 8 8) st))
         (n (pica-stencil-action action old ref)))
    (declare (type u32 st mask n))
    (when (= write 1)
      (pr-depth-put g x y 3 1 (ash (logior (logand n mask) (logand old (logxor mask #xFF))) 24))))
  nil)

(defun pr-depth-stencil (g x y depth)
  "the stencil and depth tests at (X, Y), their writes -> 1 when the fragment passes [SCARLETNX] (raster.c
   depth_stencil)"
  (declare (type pica-gpu g) (type u32 x y) (type single-float depth))
  (let* ((st (pg-reg g +r-om-stencil+)) (op (pg-reg g +r-om-stencil-op+)) (om (pg-reg g +r-om-depth-color+))
         (zf (ldb (byte 2 0) (pg-reg g +r-fb-depth-format+)))
         (write (if (/= (ldb (byte 2 0) (pg-reg g +r-fb-depth-write+)) 0) 1 0))
         (stencil (and (logbitp 0 st) (= zf 3)))
         (ref (ldb (byte 8 16) st)) (in-mask (ldb (byte 8 24) st))
         (word (pr-depth-word g x y)) (old (ldb (byte 8 24) word))
         (z (truncate (* depth (if (= zf 0) 65535.0 16777215.0))))
         (stored (if (= zf 0) (ldb (byte 16 0) word) (ldb (byte 24 0) word))))
    (declare (type u32 st op om zf write ref in-mask word old z stored))
    (when (and stencil (= (pica-compare-op (ldb (byte 3 4) st) (logand ref in-mask) (logand old in-mask)) 0))
      (pr-stencil-update g x y (ldb (byte 3 0) op) old ref write)
      (return-from pr-depth-stencil 0))
    (when (and (logbitp 0 om) (= (pica-compare-op (ldb (byte 3 4) om) z stored) 0))
      (when stencil (pr-stencil-update g x y (ldb (byte 3 4) op) old ref write))
      (return-from pr-depth-stencil 0))
    (when (and (= write 1) (logbitp 12 om) (/= zf 1))
      (pr-depth-put g x y 0 (if (= zf 0) 2 3) z))
    (when stencil (pr-stencil-update g x y (ldb (byte 3 8) op) old ref write))
    1))

;;; ---- textures --------------------------------------------------------------------------------------

(defun pr-wrap (mode v size)
  "texel coordinate V in SIZE by wrap MODE [SCARLETNX] (raster.c wrap)"
  (declare (type u32 mode size) (type s32 v))
  (case mode
    ((0 4) (if (and (= mode 4) (< v 0)) (mod v size) (max 0 (min v (- size 1)))))
    (1 v)
    (3 (let ((c (mod v (* 2 size)))) (declare (type s32 c)) (if (>= c size) (- (* 2 size) 1 c) c)))
    (otherwise (mod v size))))

(defun pr-texture (g u s tt)
  "unit U's texel at the coordinates (S, TT), nearest -> #xAABBGGRR (TextureColor, 2D and projected)"
  (declare (type pica-gpu g) (type u32 u) (type single-float s tt))
  (let* ((at (case u (0 +r-tex0+) (1 +r-tex1+) (otherwise +r-tex2+)))
         (fmt (ldb (byte 4 0) (pg-reg g (case u (0 +r-tex0-format+) (1 +r-tex1-format+) (otherwise +r-tex2-format+)))))
         (size (pg-reg g (+ at 1))) (param (pg-reg g (+ at 2)))
         (w (ldb (byte 11 16) size)) (h (ldb (byte 11 0) size))
         (ws (ldb (byte 3 12) param)) (wt (ldb (byte 3 8) param))
         (address (* 8 (ldb (byte 28 0) (pg-reg g (+ at 4)))))
         (x (pr-s32 (pr-mul s (float w 1.0)))) (y (pr-s32 (pr-mul tt (float h 1.0)))))
    (declare (type u32 fmt size param w h ws wt address) (type s32 x y))
    (cond ((= address 0) #xFF000000)
          ((or (and (= ws 1) (or (< x 0) (>= x w))) (and (= ws 5) (>= x w))
               (and (= wt 1) (or (< y 0) (>= y h))) (and (= wt 5) (>= y h)))
           (pg-reg g at))
          ((or (= w 0) (= h 0)) 0)
          (t (pica-texel address w fmt (pr-wrap ws x w) (wrap 32 (- h 1 (pr-wrap wt y h))))))))

;;; ---- a triangle --------------------------------------------------------------------------------------

(defmacro pr-interp (buf i0 i1 i2 k w0 w1 w2 wi)
  `(pr-mul (+ (pr-mul (pr-v ,buf ,i0 ,k) ,w0) (pr-mul (pr-v ,buf ,i1 ,k) ,w1) (pr-mul (pr-v ,buf ,i2 ,k) ,w2)) ,wi))

(defun pr-fragment (g buf i0 i1 i2 px py w0 w1 w2 wsum)
  "the fragment at pixel (PX, PY) of the triangle I0 I1 I2 of BUF, its barycentric weights W0 W1 W2"
  (declare (type pica-gpu g) (type (simple-array single-float (324)) buf) (type u32 i0 i1 i2 px py)
           (type s32 w0 w1 w2 wsum))
  (let* ((f0 (float w0 1.0)) (f1 (float w1 1.0)) (f2 (float w2 1.0))
         (wi (/ 1.0 (+ (pr-mul (pr-v buf i0 3) f0) (pr-mul (pr-v buf i1 3) f1) (pr-mul (pr-v buf i2 3) f2))))
         (zw (/ (+ (* (pr-v buf i0 26) f0) (* (pr-v buf i1 26) f1) (* (pr-v buf i2 26) f2)) (float wsum 1.0)))
         (depth (+ (* zw (pica-f24 (pg-reg g +r-depth-range+))) (pica-f24 (pg-reg g +r-depth-near+))))
         (main (pg-reg g +r-tex-main+))
         (primary 0) (c 0))
    (declare (type single-float f0 f1 f2 wi zw depth) (type u32 main primary c))
    (unless (logbitp 0 (pg-reg g +r-depthmap-enable+))
      (setq depth (* depth (* wi (float wsum 1.0)))))
    (setq depth (min (max depth 0.0) 1.0))
    (dotimes (k 4)
      (setq primary (logior primary (ash (ldb (byte 8 0) (pr-s32 (pr-round (* (pr-interp buf i0 i1 i2 (+ 8 k) f0 f1 f2 wi) 255.0))))
                                         (* 8 k)))))
    (dotimes (k 8) (setf (aref *pica-tev-sources* k) 0))
    (setf (aref *pica-tev-sources* 0) primary)
    (dotimes (u 3)
      (when (logbitp u main)
        (let* ((coord (if (and (= u 2) (logbitp 13 main)) 1 u))
               (ks (case coord (0 12) (1 14) (otherwise 22)))
               (s (pr-interp buf i0 i1 i2 ks f0 f1 f2 wi)) (tt (pr-interp buf i0 i1 i2 (+ ks 1) f0 f1 f2 wi))
               (type (if (= u 0) (ldb (byte 3 28) (pg-reg g (+ +r-tex0+ 2))) 0)))
          (declare (type u32 coord ks type) (type single-float s tt))
          (cond ((= type 5) nil)
                ((or (= type 1) (= type 2) (= type 4)) (pica-raster-refuse 2))
                (t (when (= type 3)
                     (let ((q (pr-interp buf i0 i1 i2 16 f0 f1 f2 wi)))
                       (declare (type single-float q))
                       (setq s (/ s q) tt (/ tt q))))
                   (setf (aref *pica-tev-sources* (+ 3 u)) (pr-texture g u s tt)))))))
    (when (logbitp 3 main) (pica-raster-refuse 1))
    (when (= (ldb (byte 1 0) (pg-reg g +r-lighting-disable+)) 0) (pica-raster-refuse 0))
    (setq c (pica-tev g))
    (when (= (ldb (byte 2 0) (pg-reg g +r-om-mode+)) 3)
      (pica-raster-refuse 3)
      (return-from pr-fragment nil))
    (let ((at (pg-reg g +r-om-alpha-test+)))
      (declare (type u32 at))
      (when (and (logbitp 0 at) (= (pica-compare-op (ldb (byte 3 4) at) (ldb (byte 8 24) c) (ldb (byte 8 8) at)) 0))
        (return-from pr-fragment nil)))
    (setq c (pica-fog-apply g depth c))
    (when (= (pr-depth-stencil g px py depth) 0)
      (return-from pr-fragment nil))
    (let* ((om (pg-reg g +r-om-depth-color+)) (dst (pr-get-color g px py))
           (out (if (logbitp 8 (pg-reg g +r-om-mode+))
                    (pica-blend g c dst)
                    (let ((v 0) (op (pg-reg g +r-om-logic+)))
                      (declare (type u32 v op))
                      (dotimes (k 4) (setq v (logior v (ash (pica-logic (pica-chan c k) (pica-chan dst k) op) (* 8 k)))))
                      v)))
           (result 0))
      (declare (type u32 om dst out result))
      (dotimes (k 4)
        (setq result (logior result (ash (pica-chan (if (logbitp (+ 8 k) om) out dst) k) (* 8 k)))))
      (when (/= (ldb (byte 4 0) (pg-reg g +r-fb-color-write+)) 0)
        (pr-put-color g px py result)
        (setq *pr-pixels* (wrap 32 (+ *pr-pixels* 1)))))
    nil))

(defun pr-process (g buf i0 i1 i2 reversed)
  "the triangle I0 I1 I2 of BUF: culled, then its pixels (ProcessTriangle)"
  (declare (type pica-gpu g) (type (simple-array single-float (324)) buf) (type u32 i0 i1 i2) (type u1 reversed))
  (let* ((x0 (pr-fix (pr-v buf i0 24))) (y0 (pr-fix (pr-v buf i0 25)))
         (x1 (pr-fix (pr-v buf i1 24))) (y1 (pr-fix (pr-v buf i1 25)))
         (x2 (pr-fix (pr-v buf i2 24))) (y2 (pr-fix (pr-v buf i2 25)))
         (cull (ldb (byte 2 0) (pg-reg g +r-cull+))))
    (declare (type s32 x0 y0 x1 y1 x2 y2) (type u32 cull))
    (if (or (= cull 0) (= cull 3))
        (when (and (= reversed 0) (<= (pr-area x0 y0 x1 y1 x2 y2) 0))
          (return-from pr-process (pr-process g buf i0 i2 i1 1)))
        (progn
          (when (and (= reversed 0) (= cull 1))
            (return-from pr-process (pr-process g buf i0 i2 i1 1)))
          (when (<= (pr-area x0 y0 x1 y1 x2 y2) 0)
            (return-from pr-process nil))))
    (setq *pr-triangles* (wrap 32 (+ *pr-triangles* 1)))
    (let* ((fb-size (pg-reg g +r-fb-size+))
           (fb-w (ldb (byte 11 0) fb-size))
           (fb-h (+ 1 (ldb (byte 10 12) fb-size))))
      (declare (type u32 fb-size fb-w fb-h))
      (when (= fb-w 0) (return-from pr-process nil))
      (let* ((minx (max 0 (min x0 x1 x2))) (miny (max 0 (min y0 y1 y2)))
             (maxx (min (the s32 (ash fb-w 4)) (max x0 x1 x2)))
             (maxy (min (the s32 (ash fb-h 4)) (max y0 y1 y2)))
             (scissor (ldb (byte 2 0) (pg-reg g +r-scissor-mode+)))
             (s1 (pg-reg g +r-scissor-1+)) (s2 (pg-reg g +r-scissor-2+))
             (sx1 (ash (ldb (byte 10 0) s1) 4)) (sy1 (ash (ldb (byte 10 16) s1) 4))
             (sx2 (ash (+ (ldb (byte 10 0) s2) 1) 4)) (sy2 (ash (+ (ldb (byte 10 16) s2) 1) 4))
             (b0 (if (pr-right-or-flat-bottom x0 y0 x1 y1 x2 y2) -1 0))
             (b1 (if (pr-right-or-flat-bottom x1 y1 x2 y2 x0 y0) -1 0))
             (b2 (if (pr-right-or-flat-bottom x2 y2 x0 y0 x1 y1) -1 0)))
        (declare (type s32 minx miny maxx maxy sx1 sy1 sx2 sy2 b0 b1 b2) (type u32 scissor s1 s2))
        (when (= scissor 3)
          (setq minx (max minx sx1) miny (max miny sy1) maxx (min maxx sx2) maxy (min maxy sy2)))
        (setq minx (logand minx #xFFF0) miny (logand miny #xFFF0)
              maxx (logand (+ maxx 15) #xFFF0) maxy (logand (+ maxy 15) #xFFF0))
        (let ((y (+ miny 8)))
          (declare (type s32 y))
          (loop
            (when (>= y maxy) (return))
            (let ((x (+ minx 8)))
              (declare (type s32 x))
              (loop
                (when (>= x maxx) (return))
                (unless (and (= scissor 1) (>= x sx1) (< x sx2) (>= y sy1) (< y sy2))
                  (let ((w0 (+ b0 (pr-area x1 y1 x2 y2 x y))) (w1 (+ b1 (pr-area x2 y2 x0 y0 x y)))
                        (w2 (+ b2 (pr-area x0 y0 x1 y1 x y))))
                    (declare (type s32 w0 w1 w2))
                    (when (and (>= w0 0) (>= w1 0) (>= w2 0))
                      (pr-fragment g buf i0 i1 i2 (ash x -4) (ash y -4) w0 w1 w2 (+ w0 w1 w2)))))
                (setq x (+ x 16))))
            (setq y (+ y 16)))))))
  nil)

(defun pica-raster-triangle (g words at)
  "the triangle of the three vertices at word AT of WORDS (the batch's layout, +pica-vertex-words+ each):
   clipped, then rasterized into G's buffers (snx_ctr_raster_triangle)"
  (declare (type pica-gpu g) (type (simple-array (unsigned-byte 32) (73728)) words) (type u32 at))
  (let ((in *pr-a*) (out *pr-b*) (n 3))
    (declare (type (simple-array single-float (324)) in out) (type u32 n))
    (dotimes (i 3)
      (dotimes (k 24) (setf (pr-v out i k) (bits-f32 (aref words (+ at (* i 24) k))))))
    ;; the quaternions turned towards the first vertex's
    (dotimes (i 2)
      (let ((v (+ i 1)) (d 0.0))
        (declare (type u32 v) (type single-float d))
        (dotimes (k 4) (setq d (+ d (pr-mul (pr-v out v (+ 4 k)) (pr-v out 0 (+ 4 k))))))
        (when (< d 0.0)
          (dotimes (k 4) (setf (pr-v out v (+ 4 k)) (pr-mul (pr-v out v (+ 4 k)) -1.0))))))
    (dotimes (e 7)
      (let ((x in)) (setq in out out x))
      (setq n (pr-clip e in n out))
      (when (< n 3) (return-from pica-raster-triangle nil)))
    (when (logbitp 0 (pg-reg g #x047)) (pica-raster-refuse 4))
    (dotimes (i n) (pr-screen g out i))
    (dotimes (i (- n 2))
      (pr-process g out 0 (+ i 1) (+ i 2) 0)))
  nil)

(defun pica-raster-batch (g b)
  "every triangle of the batch B drawn by the reference into G's buffers"
  (declare (type pica-gpu g) (type pica-batch b))
  (let ((i 0))
    (declare (type u32 i))
    (loop
      (when (> (+ i 3) (pb-count b)) (return))
      (pica-raster-triangle g (pb-words b) (* i +pica-vertex-words+))
      (setq i (+ i 3))))
  nil)
