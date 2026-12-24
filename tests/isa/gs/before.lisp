;;;; before.lisp - how the GS's pixels were drawn before they were instructions: the judge of tests/isa/gs/pixel.lisp and prim.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written by hand for clarity, moved here from src/isa/gs/draw.lisp as it stood, but for two names: *GS-OWNED* says
;;;; whether the primitive may read its own target, which was a slot of GD, and GS-BEFORE-PRIM is what GS-DRAW-PRIM did
;;;; with a primitive once its state was said.

(in-package :isa.gs)

;;; ---- textures --------------------------------------------------------------------------------

(defun gs-expand16 (d v)
  "a 16-bit texel or CLUT entry as A8B8G8R8: 5-bit channels shifted, alpha from TEXA"
  (declare (type gd d) (type (unsigned-byte 32) v))
  (let ((rgb (logior (ash (ldb (byte 5 0) v) 3) (ash (ldb (byte 5 5) v) 11) (ash (ldb (byte 5 10) v) 19))))
    (logior rgb
            (ash (cond ((logbitp 15 v) (gd-ta1 d))
                       ((and (= (gd-aem d) 1) (= (logand v #x7FFF) 0)) 0)
                       (t (gd-ta0 d)))
                 24))))

(defun gs-clut-color (g d i)
  "CLUT entry I as A8B8G8R8"
  (declare (type gsm g) (type gd d) (type (unsigned-byte 32) i))
  (let ((e (aref (gsm-clut g) (logand i 255))))
    (if (= (gd-cpsm d) 0) e (gs-expand16 d (logand e #xFFFF)))))

(defun gs-texel (g d u v)
  "the texel at (U, V), already wrapped, as A8B8G8R8"
  (declare (type gsm g) (type gd d) (type (unsigned-byte 32) u v))
  (let* ((psm (gd-tpsm d)) (raw (gs-read-pixel g psm (gd-tbp d) (gd-tbw d) u v)))
    (case psm
      ((#x00 #x30) raw)
      ((#x01 #x31) (logior raw (ash (if (and (= (gd-aem d) 1) (= raw 0)) 0 (gd-ta0 d)) 24)))
      ((#x02 #x0A #x32 #x3A) (gs-expand16 d raw))
      ((#x13 #x1B) (gs-clut-color g d raw))
      ((#x14 #x24 #x2C) (gs-clut-color g d (+ (* 16 (gd-csa d)) raw)))
      (t raw))))

(defun gs-wrap (c size mode lo hi)
  "texel coordinate C wrapped by CLAMP's mode: 0 repeat, 1 clamp, 2 region clamp, 3 region repeat"
  (declare (type (signed-byte 64) c) (type (unsigned-byte 32) size lo hi) (type (unsigned-byte 8) mode))
  (case mode
    (0 (logand c (- size 1)))
    (1 (max 0 (min c (- size 1))))
    (2 (max lo (min c hi)))
    (t (logior (logand c lo) hi))))

(declaim (type gsm *gs-after*) (type (simple-array (unsigned-byte 8) (512)) *gs-own*)
         (type (simple-array (unsigned-byte 32) (512)) *gs-own-list*) (type (unsigned-byte 32) *gs-own-n*))
(defvar *gs-after* (make-gsm))
(defvar *gs-own* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))        ; 1: the page is in it
(defvar *gs-own-list* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))  ; those pages
(defparameter *gs-own-n* 0)

(defparameter *gs-owned* 0 "1: the texture may lie in the pages the primitive writes (GS-OWN-P)")
(declaim (type (unsigned-byte 1) *gs-owned*))

(defun gs-own-page (g psm bp bw x y)
  "the page of pixel (X, Y) of a target (a 32-, 24- or 16-bit buffer at a page) in *GS-AFTER*, before its first use"
  (declare (type gsm g) (type (unsigned-byte 8) psm) (type (unsigned-byte 32) bp bw x y))
  (let ((p (logand (+ (ash bp -5) (* (ash (logand y 2047) (if (>= (logand psm 15) 2) -6 -5)) bw) (ash (logand x 2047) -6)) 511)))
    (declare (type (unsigned-byte 32) p))
    (when (= (aref *gs-own* p) 0)
      (setf (aref *gs-own* p) 1 (aref *gs-own-list* *gs-own-n*) p)
      (setq *gs-own-n* (+ *gs-own-n* 1))
      (let ((from (gsm-mem g)) (to (gsm-mem *gs-after*)) (at (* 2048 p)))
        (declare (type (unsigned-byte 32) at))
        (dotimes (i 2048) (setf (aref to (+ at i)) (aref from (+ at i)))))))
  nil)

(defun gs-own-done (g)
  "the primitive is drawn: the pages it wrote come back from *GS-AFTER*"
  (declare (type gsm g))
  (let ((from (gsm-mem *gs-after*)) (to (gsm-mem g)))
    (dotimes (k *gs-own-n*)
      (let* ((p (aref *gs-own-list* k)) (at (* 2048 p)))
        (declare (type (unsigned-byte 32) p at))
        (dotimes (i 2048) (setf (aref to (+ at i)) (aref from (+ at i))))
        (setf (aref *gs-own* p) 0))))
  (setq *gs-own-n* 0)
  nil)

;;; ---- the pixel pipeline ------------------------------------------------------------------------

(defun gs-dither (d x y)
  "DIMX's value for pixel (X, Y): signed 3 bits"
  (declare (type gd d) (type (unsigned-byte 32) x y))
  (let ((v (ldb (byte 3 (+ (* 16 (logand y 3)) (* 4 (logand x 3)))) (gd-dimx d))))
    (if (>= v 4) (- v 8) v)))

(defmacro gs-blend-sel (sel s dd)
  `(case ,sel (0 ,s) (1 ,dd) (t 0)))

(defun gs-pixel (g d x y z color fog)
  "the pixel pipeline for pixel (X, Y) with depth Z, colour COLOR (A8B8G8R8, after the
   texture function) and fog FOG"
  (declare (type gsm g) (type gd d) (type (signed-byte 32) x y) (type (unsigned-byte 32) z color)
           (type (unsigned-byte 8) fog))
  ;; scissor and scan mask
  (when (or (< x (gd-scx0 d)) (> x (gd-scx1 d)) (< y (gd-scy0 d)) (> y (gd-scy1 d))
            (and (= (gd-scanmsk d) 2) (= (logand y 1) 0)) (and (= (gd-scanmsk d) 3) (= (logand y 1) 1)))
    (return-from gs-pixel nil))
  (let* ((r (ldb (byte 8 0) color)) (gg (ldb (byte 8 8) color)) (b (ldb (byte 8 16) color))
         (a (ldb (byte 8 24) color)) (fpsm (gd-fpsm d))
         (write-fb 1) (write-z (if (or (= (gd-zte d) 0) (= (gd-zmsk d) 1)) 0 1)) (rgb-only 0)
         (ux (wrap 32 x)) (uy (wrap 32 y))
         (own *gs-owned*) (to (if (= own 1) *gs-after* g)))      ; the memory its target is in
    (declare (type gsm to) (type (unsigned-byte 32) r gg b a) (type (unsigned-byte 1) write-fb write-z rgb-only))
    ;; fog: C = (F C + (255 - F) FOGCOL) >> 8
    (when (= (gd-fge d) 1)
      (let ((fc (gd-fogcol d)))
        (setq r (ash (+ (* fog r) (* (- 255 fog) (ldb (byte 8 0) fc))) -8)
              gg (ash (+ (* fog gg) (* (- 255 fog) (ldb (byte 8 8) fc))) -8)
              b (ash (+ (* fog b) (* (- 255 fog) (ldb (byte 8 16) fc))) -8))))
    ;; alpha test
    (when (= (gd-ate d) 1)
      (let* ((ar (gd-aref d))
             (pass (case (gd-atst d)
                     (0 nil) (1 t) (2 (< a ar)) (3 (<= a ar)) (4 (= a ar)) (5 (>= a ar)) (6 (> a ar))
                     (t (/= a ar)))))
        (unless pass
          (case (gd-afail d)
            (0 (return-from gs-pixel nil))
            (1 (setq write-z 0))
            (2 (setq write-fb 0))
            (t (setq write-z 0 rgb-only 1))))))
    ;; destination alpha test, depth test
    ;; the destination is read only when something needs it: blending, the destination alpha
    ;; test, a write mask (or RGB_ONLY's); otherwise the write replaces the pixel's bits
    (when (= own 1)
      (gs-own-page g fpsm (gd-fbp d) (gd-fbw d) ux uy)
      (when (= (gd-zte d) 1) (gs-own-page g (gd-zpsm d) (gd-zbp d) (gd-fbw d) ux uy)))
    (let* ((fw (gd-fbw d)) (fbp (gd-fbp d))
           (dst (if (or (= (gd-abe d) 1) (= (gd-date d) 1) (/= (gd-fbmsk d) 0) (= rgb-only 1))
                    (gs-read-pixel to fpsm fbp fw ux uy)
                    0)))
      (when (= (gd-date d) 1)
        (let ((bit (if (or (= fpsm #x02) (= fpsm #x0A)) (ldb (byte 1 15) dst) (ldb (byte 1 31) dst))))
          (unless (or (= fpsm #x01) (= bit (gd-datm d)))
            (return-from gs-pixel nil))))
      (when (= (gd-zte d) 1)
        (let* ((zpsm (gd-zpsm d))
               (zv (case zpsm (#x30 z) (#x31 (min z #xFFFFFF)) (t (min z #xFFFF))))
               (zd (gs-read-pixel to zpsm (gd-zbp d) fw ux uy)))
          (setq z zv)
          (case (gd-ztst d)
            (0 (return-from gs-pixel nil))
            (1)
            (2 (when (< zv zd) (return-from gs-pixel nil)))
            (t (when (<= zv zd) (return-from gs-pixel nil))))))
      (when (= write-z 1)
        (gs-write-pixel to (gd-zpsm d) (gd-zbp d) fw ux uy z))
      (when (= write-fb 0)
        (return-from gs-pixel nil))
      ;; blending: Cv = ((A - B) * C >> 7) + D
      (let* ((dc (gs-color32 fpsm dst))
             (ad (if (or (= fpsm #x01) (= fpsm #x31)) #x80 (ldb (byte 8 24) dc)))
             (cr r) (cg gg) (cb b))
        (declare (type (signed-byte 32) cr cg cb))
        (when (and (= (gd-abe d) 1) (or (= (gd-pabe d) 0) (logbitp 7 a)))
          (let ((c (case (gd-bc d) (0 a) (1 ad) (t (gd-bfix d)))))
            (setq cr (+ (ash (* (- (gs-blend-sel (gd-ba d) r (ldb (byte 8 0) dc))
                                   (gs-blend-sel (gd-bb d) r (ldb (byte 8 0) dc))) c) -7)
                        (gs-blend-sel (gd-bd d) r (ldb (byte 8 0) dc)))
                  cg (+ (ash (* (- (gs-blend-sel (gd-ba d) gg (ldb (byte 8 8) dc))
                                   (gs-blend-sel (gd-bb d) gg (ldb (byte 8 8) dc))) c) -7)
                        (gs-blend-sel (gd-bd d) gg (ldb (byte 8 8) dc)))
                  cb (+ (ash (* (- (gs-blend-sel (gd-ba d) b (ldb (byte 8 16) dc))
                                   (gs-blend-sel (gd-bb d) b (ldb (byte 8 16) dc))) c) -7)
                        (gs-blend-sel (gd-bd d) b (ldb (byte 8 16) dc))))))
        (when (and (= (gd-dthe d) 1) (or (= fpsm #x02) (= fpsm #x0A)))
          (let ((dv (gs-dither d ux uy)))
            (setq cr (+ cr dv) cg (+ cg dv) cb (+ cb dv))))
        (if (= (gd-clamp d) 1)
            (setq cr (satu 8 cr) cg (satu 8 cg) cb (satu 8 cb))
            (setq cr (logand cr 255) cg (logand cg 255) cb (logand cb 255)))
        (let* ((oa (if (= (gd-fba d) 1) (logior a #x80) a))
               (out (logior cr (ash cg 8) (ash cb 16) (ash oa 24)))
               (mask (if (= rgb-only 1) (logior (gd-fbmsk d) #xFF000000) (gd-fbmsk d))))
          (declare (type (unsigned-byte 32) out mask))
          (case fpsm
            ((#x02 #x0A)
             (let* ((v16 (logior (ash cr -3) (ash (ash cg -3) 5) (ash (ash cb -3) 10) (ash (ash oa -7) 15)))
                    (m16 (logior (ldb (byte 5 3) mask) (ash (ldb (byte 5 11) mask) 5)
                                 (ash (ldb (byte 5 19) mask) 10) (ash (ldb (byte 1 31) mask) 15))))
               (gs-write-pixel to fpsm fbp fw ux uy (logior (logand dst m16) (logand v16 (logand (lognot m16) #xFFFF))))))
            (t (gs-write-pixel to fpsm fbp fw ux uy
                               (logior (logand dst mask) (logand out (wrap 32 (lognot mask))))))))
        (setf (gsm-pixels g) (wrap 64 (+ (gsm-pixels g) 1))))))
  nil)

;;; ---- shading a pixel: texture and texture function --------------------------------------------

(defun gs-texel-at (g d u v)
  "the texel at (U, V) (whole texels, unwrapped) as A8B8G8R8"
  (declare (type gsm g) (type gd d) (type (signed-byte 64) u v))
  (gs-texel g d (gs-wrap u (gd-tw d) (gd-wms d) (gd-minu d) (gd-maxu d))
            (gs-wrap v (gd-th d) (gd-wmt d) (gd-minv d) (gd-maxv d))))

(defun gs-bilinear (g d u v)
  "the texel at (U, V) in sixteenths of a texel, filtered: the four texels around the point
   (centres at half a texel) weighted by its 4-bit fractions [GSUM] \"TEX1\" LINEAR"
  (declare (type gsm g) (type gd d) (type (signed-byte 64) u v))
  (let* ((u8 (- u 8)) (v8 (- v 8)) (u0 (ash u8 -4)) (v0 (ash v8 -4)) (fu (logand u8 15)) (fv (logand v8 15))
         (t00 (gs-texel-at g d u0 v0)) (t10 (gs-texel-at g d (+ u0 1) v0))
         (t01 (gs-texel-at g d u0 (+ v0 1))) (t11 (gs-texel-at g d (+ u0 1) (+ v0 1)))
         (out 0))
    (declare (type (unsigned-byte 32) out))
    (dotimes (k 4)
      (let ((sh (* 8 k)))
        (setq out (logior out (ash (ash (+ (* (- 16 fu) (- 16 fv) (ldb (byte 8 sh) t00)) (* fu (- 16 fv) (ldb (byte 8 sh) t10))
                                           (* (- 16 fu) fv (ldb (byte 8 sh) t01)) (* fu fv (ldb (byte 8 sh) t11)))
                                        -8)
                                   sh)))))
    out))

(defun gs-shade (g d color u v)
  "COLOR (A8B8G8R8, the vertex colour) through the texture at (U, V) (sixteenths of a texel,
   unwrapped) and TFX: the nearest texel, or the bilinear filter with TEX1.MMAG (minification
   and mipmaps are not modelled: MMAG serves every size)"
  (declare (type gsm g) (type gd d) (type (unsigned-byte 32) color) (type (signed-byte 64) u v))
  (if (= (gd-tme d) 0)
      color
      (let* ((t32 (if (= (gd-mmag d) 1) (gs-bilinear g d u v) (gs-texel-at g d (ash u -4) (ash v -4))))
             (fr (ldb (byte 8 0) color)) (fg (ldb (byte 8 8) color)) (fb (ldb (byte 8 16) color))
             (fa (ldb (byte 8 24) color))
             (tr (ldb (byte 8 0) t32)) (tg (ldb (byte 8 8) t32)) (tb (ldb (byte 8 16) t32))
             (ta (ldb (byte 8 24) t32)) (tcc (gd-tcc d)))
        (case (gd-tfx d)
          (0 (logior (satu 8 (ash (* fr tr) -7)) (ash (satu 8 (ash (* fg tg) -7)) 8)
                     (ash (satu 8 (ash (* fb tb) -7)) 16)
                     (ash (if (= tcc 1) (satu 8 (ash (* fa ta) -7)) fa) 24)))
          (1 (logior (logand t32 #xFFFFFF) (ash (if (= tcc 1) ta fa) 24)))
          (2 (logior (satu 8 (+ (ash (* fr tr) -7) fa)) (ash (satu 8 (+ (ash (* fg tg) -7) fa)) 8)
                     (ash (satu 8 (+ (ash (* fb tb) -7) fa)) 16)
                     (ash (if (= tcc 1) (satu 8 (+ ta fa)) fa) 24)))
          (t (logior (satu 8 (+ (ash (* fr tr) -7) fa)) (ash (satu 8 (+ (ash (* fg tg) -7) fa)) 8)
                     (ash (satu 8 (+ (ash (* fb tb) -7) fa)) 16)
                     (ash (if (= tcc 1) ta fa) 24)))))))

(defun gs-texel-floor (tc)
  "a texel coordinate TC (sixteenths) rounded down, past 2^30 either way held there, so CLAMP's mode decides
   the texel as for any coordinate past the texture; a quotient no comparison orders (an infinity over an
   infinity: past range both ways, no side to take) 0"
  (declare (type single-float tc))
  (cond ((< (abs tc) 1073741824.0) (floor tc))
        ((> tc 0.0) 1073741824)
        ((< tc 0.0) -1073741824)
        (t 0)))

(defun gs-texcoord (d s q size)
  "an ST coordinate S / Q as a texel coordinate (in sixteenths, as UV's) of a texture SIZE texels across"
  (declare (type gd d) (type single-float s q) (type (unsigned-byte 32) size))
  (declare (ignore d))
  (gs-texel-floor (if (= q 0.0) 0.0 (* (/ s q) (float (* 16 size) 1.0)))))

;;; ---- primitives -------------------------------------------------------------------------------

(defmacro gs-chan (c i) `(float (ldb (byte 8 ,i) ,c) 1.0))

(defun gs-lerp-color (c0 c1 c2 w1 w2)
  "the colour C0 + W1 (C1 - C0) + W2 (C2 - C0), channel by channel: from one vertex by the other two's
   differences, so that three vertices of one colour give exactly it at each pixel (three weights rounded apart
   do not add up to 1)"
  (declare (type (unsigned-byte 32) c0 c1 c2) (type single-float w1 w2))
  (let ((out 0))
    (declare (type (unsigned-byte 32) out))
    (dotimes (k 4)
      (let* ((sh (* 8 k)) (b0 (float (ldb (byte 8 sh) c0) 1.0))
             (v (+ b0 (* w1 (- (float (ldb (byte 8 sh) c1) 1.0) b0)) (* w2 (- (float (ldb (byte 8 sh) c2) 1.0) b0))))
             (iv (satu 8 (floor v))))
        (setq out (logior out (ash iv sh)))))
    out))

(defun gs-plane (v0 d1 d2 e1 e2 area)
  "V0 + (E1 D1 + E2 D2) / AREA, rounded down: what a triangle's vertices give a pixel, from the value at vertex 0, the
   other two's differences from it, and the areas E1 and E2 that the pixel makes with the edges beside those two. The
   quotient in whole numbers, so every processor and every GPU can have the same one (floats missed it by one step
   in one colour of 100000 and one depth of 20 million, and gave one pixel in 26 of a sprite drawn texel for pixel the
   texel beside its own). Inside the triangle E1 + E2 is at most AREA, itself below 2^35: the sum is below AREA times the
   largest difference, which 64 bits hold for a colour and for a texel's place, and for a depth while AREA is below 2^31"
  (declare (type (unsigned-byte 32) v0) (type (signed-byte 64) d1 d2 e1 e2 area))
  (the (unsigned-byte 32)
       (+ v0 (if (or (< area #x80000000) (< (max (abs d1) (abs d2)) 65536))
                 (floor (the (signed-byte 64) (+ (* e1 d1) (* e2 d2))) area)
                 (floor (+ (* (the (signed-byte 128) e1) d1) (* (the (signed-byte 128) e2) d2)) area)))))

(defun gs-plane-color (c0 c1 c2 e1 e2 area)
  "GS-PLANE of the vertices' colours C0 C1 C2, channel by channel"
  (declare (type (unsigned-byte 32) c0 c1 c2) (type (signed-byte 64) e1 e2 area))
  (let ((out 0))
    (declare (type (unsigned-byte 32) out))
    (dotimes (k 4)
      (let* ((sh (* 8 k)) (b0 (ldb (byte 8 sh) c0)))
        (setq out (logior out (ash (gs-plane b0 (- (ldb (byte 8 sh) c1) b0) (- (ldb (byte 8 sh) c2) b0) e1 e2 area) sh)))))
    out))

(defun gs-sprite (g d)
  "a sprite: the rectangle between vertices 0 and 1, attributes of vertex 1, coordinates interpolated: U and V, which
   are whole sixteenths of a texel, as GS-PLANE has them across one side; S and T, which are floats, in floats"
  (declare (type gsm g) (type gd d))
  (let* ((vx (gsm-vx g)) (vy (gsm-vy g)) (fst (gd-fst d))
         (l (if (> (aref vx 0) (aref vx 1)) 1 0)) (r (- 1 l)) (top (if (> (aref vy 0) (aref vy 1)) 1 0)) (low (- 1 top))
         (x0 (aref vx l)) (y0 (aref vy top)) (x1 (aref vx r)) (y1 (aref vy low))
         (z (aref (gsm-vz g) 1)) (c (aref (gsm-vc g) 1)) (f (aref (gsm-vf g) 1))
         (px0 (max (gd-scx0 d) (ash (+ x0 15) -4))) (px1 (min (+ 1 (gd-scx1 d)) (ash (+ x1 15) -4)))
         (py0 (max (gd-scy0 d) (ash (+ y0 15) -4))) (py1 (min (+ 1 (gd-scy1 d)) (ash (+ y1 15) -4)))
         (dx (max 1 (- x1 x0))) (dy (max 1 (- y1 y0)))
         (u0 (aref (gsm-vu g) l)) (u1 (aref (gsm-vu g) r)) (v0 (aref (gsm-vv g) top)) (v1 (aref (gsm-vv g) low))
         (q (max 1.0e-30 (aref (gsm-vq g) 1)))
         (s0 (/ (aref (gsm-vs g) l) q)) (s1 (/ (aref (gsm-vs g) r) q)) (t0 (/ (aref (gsm-vt g) top) q)) (t1 (/ (aref (gsm-vt g) low) q)))
    (declare (type (unsigned-byte 8) l r top low) (type (signed-byte 32) x0 y0 x1 y1 px0 px1 py0 py1 dx dy))
    (macrolet ((across (k size whole0 whole1 float0 float1 extent)      ; the coordinate K sixteenths of a pixel into a side SIZE long
                 `(if (= fst 1)
                      (gs-plane ,whole0 (- ,whole1 ,whole0) 0 ,k 0 ,size)
                      (gs-texel-floor (* (+ ,float0 (* (- ,float1 ,float0) (/ (float ,k 1.0) (float ,size 1.0))))
                                         (float (* 16 (,extent d)) 1.0))))))
      (loop for py from py0 below py1 do
        (let* ((ky (- (* py 16) y0)) (iv (across ky dy v0 v1 t0 t1 gd-th)))
          (declare (type (signed-byte 32) ky iv))
          (loop for px from px0 below px1 do
            (let* ((kx (- (* px 16) x0)) (iu (across kx dx u0 u1 s0 s1 gd-tw)))
              (declare (type (signed-byte 32) kx iu))
              (gs-pixel g d px py z (gs-shade g d c iu iv) f)))))))
  nil)

(defun gs-edge (ax ay bx by px py)
  "twice the signed area of (A, B, P): positive when P is to the left of A -> B (y down)"
  (declare (type (signed-byte 32) ax ay bx by px py))
  (the (signed-byte 64) (- (* (the (signed-byte 32) (- bx ax)) (the (signed-byte 32) (- py ay)))
                          (* (the (signed-byte 32) (- by ay)) (the (signed-byte 32) (- px ax))))))

(defun gs-triangle (g d)
  "a triangle of vertices 0, 1, 2"
  (declare (type gsm g) (type gd d))
  (let* ((vx (gsm-vx g)) (vy (gsm-vy g))
         (i1 1) (i2 2)
         (area (gs-edge (aref vx 0) (aref vy 0) (aref vx 1) (aref vy 1) (aref vx 2) (aref vy 2))))
    (declare (type (unsigned-byte 8) i1 i2))
    (when (= area 0) (return-from gs-triangle nil))
    (when (< area 0) (setq i1 2 i2 1 area (- area)))
    (let* ((x0 (aref vx 0)) (y0 (aref vy 0)) (x1 (aref vx i1)) (y1 (aref vy i1)) (x2 (aref vx i2)) (y2 (aref vy i2))
           (bx0 (max (gd-scx0 d) (ash (+ (min x0 x1 x2) 15) -4)))
           (bx1 (min (gd-scx1 d) (ash (max x0 x1 x2) -4)))
           (by0 (max (gd-scy0 d) (ash (+ (min y0 y1 y2) 15) -4)))
           (by1 (min (gd-scy1 d) (ash (max y0 y1 y2) -4)))
           (tl0 (gs-top-left-p x1 y1 x2 y2)) (tl1 (gs-top-left-p x2 y2 x0 y0)) (tl2 (gs-top-left-p x0 y0 x1 y1))
           (fa (float area 1.0)) (fst (gd-fst d)) (gouraud (gd-iip d)) (tme (gd-tme d))
           (weighed (or (and (= tme 1) (= fst 0)) (= (gd-fge d) 1)))      ; the fog, S, T and Q are weighed in floats
           (c0 (aref (gsm-vc g) 0)) (c1 (aref (gsm-vc g) i1)) (c2 (aref (gsm-vc g) i2))
           ;; flat: the colour of the vertex that kicked, the last queued, however the triangle is wound
           (cf (aref (gsm-vc g) 2)))
      (loop for py from by0 to by1 do
        (loop for px from bx0 to bx1 do
          (let* ((sx (the (signed-byte 32) (* px 16))) (sy (the (signed-byte 32) (* py 16)))
                 (e0 (gs-edge x1 y1 x2 y2 sx sy)) (e1 (gs-edge x2 y2 x0 y0 sx sy)) (e2 (gs-edge x0 y0 x1 y1 sx sy)))
            (when (and (or (> e0 0) (and (= e0 0) tl0)) (or (> e1 0) (and (= e1 0) tl1))
                       (or (> e2 0) (and (= e2 0) tl2)))
              (let* ((w0 (if weighed (/ (float e0 1.0) fa) 0.0)) (w1 (if weighed (/ (float e1 1.0) fa) 0.0))
                     (w2 (if weighed (/ (float e2 1.0) fa) 0.0))
                     (z0 (aref (gsm-vz g) 0))
                     (z (gs-plane z0 (- (aref (gsm-vz g) i1) z0) (- (aref (gsm-vz g) i2) z0) e1 e2 area))
                     (color (if (= gouraud 1) (gs-plane-color c0 c1 c2 e1 e2 area) cf))
                     (fog (satu 8 (floor (+ (* w0 (float (aref (gsm-vf g) 0) 1.0))
                                            (* w1 (float (aref (gsm-vf g) i1) 1.0))
                                            (* w2 (float (aref (gsm-vf g) i2) 1.0)))))))
                (if (= tme 0)
                    (gs-pixel g d px py z color fog)
                    (if (= fst 1)
                        (let* ((u0 (aref (gsm-vu g) 0)) (v0 (aref (gsm-vv g) 0))
                               (u (gs-plane u0 (- (aref (gsm-vu g) i1) u0) (- (aref (gsm-vu g) i2) u0) e1 e2 area))
                               (v (gs-plane v0 (- (aref (gsm-vv g) i1) v0) (- (aref (gsm-vv g) i2) v0) e1 e2 area)))
                          (gs-pixel g d px py z (gs-shade g d color u v) fog))
                        (let ((s (+ (* w0 (aref (gsm-vs g) 0)) (* w1 (aref (gsm-vs g) i1)) (* w2 (aref (gsm-vs g) i2))))
                              (tt (+ (* w0 (aref (gsm-vt g) 0)) (* w1 (aref (gsm-vt g) i1)) (* w2 (aref (gsm-vt g) i2))))
                              (q (+ (* w0 (aref (gsm-vq g) 0)) (* w1 (aref (gsm-vq g) i1)) (* w2 (aref (gsm-vq g) i2)))))
                          (gs-pixel g d px py z
                                    (gs-shade g d color (gs-texcoord d s q (gd-tw d)) (gs-texcoord d tt q (gd-th d)))
                                    fog)))))))))))
  nil)

(defun gs-line (g d)
  "a line from vertex 0 to vertex 1, its last pixel left out, coordinates interpolated"
  (declare (type gsm g) (type gd d))
  (let* ((x0 (aref (gsm-vx g) 0)) (y0 (aref (gsm-vy g) 0)) (x1 (aref (gsm-vx g) 1)) (y1 (aref (gsm-vy g) 1))
         (n (max 1 (ash (max (abs (- x1 x0)) (abs (- y1 y0))) -4)))
         (c0 (aref (gsm-vc g) 0)) (c1 (aref (gsm-vc g) 1)))
    (dotimes (i n)
      (let* ((w1 (/ (float i 1.0) (float n 1.0))) (w0 (- 1.0 w1))
             (px (ash (+ x0 (floor (* w1 (float (- x1 x0) 1.0))) 8) -4))
             (py (ash (+ y0 (floor (* w1 (float (- y1 y0) 1.0))) 8) -4))
             (z0 (float (aref (gsm-vz g) 0) 1.0d0))
             (z (floor (+ z0 (/ (* (float i 1.0d0) (- (float (aref (gsm-vz g) 1) 1.0d0) z0)) (float n 1.0d0)))))
             (color (if (= (gd-iip d) 1) (gs-lerp-color c0 c1 c1 w1 0.0) c1)))
        (gs-pixel g d px py (max 0 (min #xFFFFFFFF z))
                  (if (= (gd-tme d) 0)
                      color
                      (if (= (gd-fst d) 1)
                          (gs-shade g d color
                                    (floor (+ (* w0 (float (aref (gsm-vu g) 0) 1.0)) (* w1 (float (aref (gsm-vu g) 1) 1.0))))
                                    (floor (+ (* w0 (float (aref (gsm-vv g) 0) 1.0)) (* w1 (float (aref (gsm-vv g) 1) 1.0)))))
                          (let ((q (+ (* w0 (aref (gsm-vq g) 0)) (* w1 (aref (gsm-vq g) 1)))))
                            (gs-shade g d color
                                      (gs-texcoord d (+ (* w0 (aref (gsm-vs g) 0)) (* w1 (aref (gsm-vs g) 1))) q (gd-tw d))
                                      (gs-texcoord d (+ (* w0 (aref (gsm-vt g) 0)) (* w1 (aref (gsm-vt g) 1))) q (gd-th d))))))
                  (aref (gsm-vf g) 1)))))
  nil)

(defun gs-before-prim (g d attr)
  "the primitive of attributes ATTR, its state in D, is drawn"
  (declare (type gsm g) (type gd d) (type (unsigned-byte 32) attr))
  (setq *gs-owned* (if (gs-own-p d) 1 0))
  (case (logand attr 7)
    (0 (gs-pixel g d (ash (+ (aref (gsm-vx g) 0) 8) -4) (ash (+ (aref (gsm-vy g) 0) 8) -4)
                 (aref (gsm-vz g) 0)
                 (gs-shade g d (aref (gsm-vc g) 0) (aref (gsm-vu g) 0) (aref (gsm-vv g) 0))
                 (aref (gsm-vf g) 0)))
    ((1 2) (gs-line g d))
    ((3 4 5) (gs-triangle g d))
    (6 (gs-sprite g d)))
  (when (= *gs-owned* 1) (gs-own-done g))
  nil)
