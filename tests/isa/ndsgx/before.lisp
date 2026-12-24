;;;; before.lisp - the DS's 3D picture as it was drawn by hand before its rules were: the judge of those rules.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The text that src/isa/ndsgx/raster.lisp had, and of format.lisp and render.lisp what it alone used. While *BY-HAND* is 1 a
;;;; polygon and a pass over the picture go to it.
;;;;
;;;; What the 3D engine's rendering engine draws, pixel by pixel, from what
;;;; the abstract graphics state says of each polygon (render.lisp writes
;;;; it): its immediate vertices (screen x y, depth z, w, colour, texel
;;;; coordinates), texture 0 and sampler 0, the texture function, the alpha
;;;; test, blending, the depth test and fog; and from what is the DS's own
;;;; (the polygon's attributes: its ID, mode, alpha, the translucent depth
;;;; write; DISP3DCNT and the rendering registers). The rules, from [GBATEK]
;;;; "DS 3D Rendering", "DS 3D Polygon Attributes", "DS 3D Toon, Edge, Fog,
;;;; Alpha-Blending, Anti-Aliasing", "DS 3D Rear-Plane" *(unverified: from
;;;; memory)* and [SCARLETNX-NDSGPU]'s shaders (poly.frag, clear.frag,
;;;; post.frag, texture.glsl) where they say the same:
;;;;
;;;;   - a polygon (convex, its vertices on the screen) covers lines ytop to
;;;;     ybot - 1 (one line when they are equal); a line's span runs from
;;;;     its left edge to its right edge, the right excluded, at least one
;;;;     pixel; edges are the polygon's sides, x interpolated linearly in y
;;;;     (the console's edge slopes, with their x-major rounding, are not
;;;;     described: a gap in exactness, not refused);
;;;;   - colour (9 bits a channel) and texel coordinates (12.4) are
;;;;     interpolated along the edges and across the span, perspective-
;;;;     correct by the vertices' W; depth is Z, linear, or W with the
;;;;     W-buffer (SWAP_BUFFERS bit 1);
;;;;   - the depth test: less, or equal (POLYGON_ATTR bit 14) within 200h;
;;;;   - texels nearest, coordinates repeated, mirrored or clamped
;;;;     (TEXIMAGE_PARAM bits 16-19); texel colours 5 to 6 bits as c*2 + 1
;;;;     (0 stays 0);
;;;;   - modulation ((Ct+1)(Cv+1)-1)/64, alpha ((At+1)(Av+1)-1)/32; decal
;;;;     Ct*At + Cv*(31-At) over 32 for a partial At; toon: the vertex colour
;;;;     is the toon table's entry by its red; highlight: the red as grey,
;;;;     modulated, plus that entry;
;;;;   - a polygon of alpha 0 draws its edge pixels only, opaque
;;;;     (wireframe); a pixel of alpha 0, or at most the alpha test's
;;;;     reference (DISP3DCNT bit 2), is not drawn;
;;;;   - an opaque pixel writes colour, depth, its polygon ID, the fog flag
;;;;     and whether it is a polygon's edge; a translucent pixel is not drawn
;;;;     over one of a translucent polygon of the same ID, blends (DISP3DCNT
;;;;     bit 3) with a destination whose alpha is not 0: C = (Cs(As+1) +
;;;;     Cd(31-As))/32, A = max(As, Ad), and writes depth only with
;;;;     POLYGON_ATTR bit 11; its fog flag is the destination's AND its own;
;;;;   - shadows (polygon mode 3): a mask polygon (ID 0) sets a pixel's
;;;;     stencil bit where the depth test fails and draws nothing; a shadow
;;;;     polygon draws where the bit is set and the opaque polygon ID is not
;;;;     its own, and clears the bit;
;;;;   - the rear plane: CLEAR_COLOR (colour, fog, alpha, polygon ID) and
;;;;     CLEAR_DEPTH (z = d * 200h + 1FFh for 7FFFh), or with DISP3DCNT bit
;;;;     14 the clear bitmap: colour in texture slot 2, depth and fog in slot
;;;;     3, scrolled by CLRIMAGE_OFFSET;
;;;;   - edge marking (bit 5): an opaque edge pixel next to one of another
;;;;     polygon ID that is farther takes EDGE_COLOR[ID / 8];
;;;;   - fog (bit 7): a pixel with the fog flag mixes with FOG_COLOR by the
;;;;     density table's value at its depth (entries FOG_OFFSET + n * (400h
;;;;     >> FOG_SHIFT) apart, interpolated), colour and alpha or alpha only
;;;;     (bit 6);
;;;;   - anti-aliasing (bit 4): refused, the gap +gap-antialias+.
;;;;
;;;; The picture: per pixel COL (R G B 6 bits in bytes 0-2, alpha 5 bits in
;;;; byte 3), DEP (24 bits), ATT (bits 0-5 the opaque polygon ID, 6-11 the
;;;; translucent one, 12 fog, 13 an edge, 14 a translucent pixel, 15 the
;;;; shadow stencil).

(in-package :isa.ndsgx)

;;; ---- a texel ---------------------------------------------------------------------------------

(defmacro rgb15 (c) `(logand ,c #x7FFF))

(defun mix15 (c0 c1 w0 w1 sh)
  "each 5-bit channel of C0 times W0 plus C1's times W1, >> SH"
  (declare (type u32 c0 c1 w0 w1) (type u8 sh))
  (let ((out 0))
    (declare (type u32 out))
    (dotimes (k 3)
      (let ((a (bit-field c0 (* 5 k) 5)) (b (bit-field c1 (* 5 k) 5)))
        (setq out (logior out (ash (logand (ash (+ (* a w0) (* b w1)) (- sh)) 31) (* 5 k))))))
    out))

(defun gx-texel (gx fmt addr pal width s u zero-clear)
  "the texel (S, U) of a texture of format FMT (TEXIMAGE_PARAM's) at ADDR in texture memory,
   WIDTH texels a row, its palette at byte PAL of palette memory (PLTT_BASE x 16, x 8
   for format 2: the abstract state's clut-address): its colour (15 bits) and alpha (5 bits, bits
   16-20). ZERO-CLEAR 1: palette entry 0 of formats 2-4 is transparent (TEXIMAGE_PARAM bit 29)"
  (declare (type gx gx) (type u8 fmt zero-clear) (type u32 addr pal width s u))
  (let ((i (+ (* u width) s)))
    (declare (type u32 i))
    (macrolet ((pal16 (off) `(rgb15 (gx-texpal-read gx 16 (wrap 32 ,off))))
               (opaque (c) `(logior ,c (ash 31 16))))
      (case fmt
        (1 (let ((b (gx-tex-read gx 8 (wrap 32 (+ addr i)))))
             (logior (pal16 (+ pal (* 2 (logand b 31))))
                     (ash (+ (* 4 (ash b -5)) (ash (ash b -5) -1)) 16))))
        (2 (let ((x (bit-field (gx-tex-read gx 8 (wrap 32 (+ addr (ash i -2)))) (* 2 (logand i 3)) 2)))
             (if (and (= x 0) (= zero-clear 1)) 0 (opaque (pal16 (+ pal (* 2 x)))))))
        (3 (let ((x (bit-field (gx-tex-read gx 8 (wrap 32 (+ addr (ash i -1)))) (* 4 (logand i 1)) 4)))
             (if (and (= x 0) (= zero-clear 1)) 0 (opaque (pal16 (+ pal (* 2 x)))))))
        (4 (let ((x (gx-tex-read gx 8 (wrap 32 (+ addr i)))))
             (if (and (= x 0) (= zero-clear 1)) 0 (opaque (pal16 (+ pal (* 2 x)))))))
        (5 (let* ((blk (wrap 32 (+ addr (* 4 (+ (* (ash u -2) (ash width -2)) (ash s -2))))))
                  (x (bit-field (gx-tex-read gx 32 blk) (* 2 (+ (* 4 (logand u 3)) (logand s 3))) 2))
                  ;; the block's palette word: slot 1, at half the block's place in slot 0 or 2
                  (e (gx-tex-read gx 16 (+ #x20000 (ash (logand blk #x1FFFF) -1)
                                           (if (>= (logand blk #x7FFFF) #x40000) #x10000 0))))
                  (base (+ pal (* 4 (logand e #x3FFF))))
                  (mode (ash e -14))
                  (c0 (pal16 base)) (c1 (pal16 (+ base 2))))
             (declare (type u32 blk x e base mode c0 c1))
             (case x
               (0 (opaque c0))
               (1 (opaque c1))
               (2 (case mode
                    (1 (opaque (mix15 c0 c1 1 1 1)))
                    (3 (opaque (mix15 c0 c1 5 3 3)))
                    (t (opaque (pal16 (+ base 4))))))
               (t (case mode
                    (2 (opaque (pal16 (+ base 6))))
                    (3 (opaque (mix15 c0 c1 3 5 3)))
                    (t 0))))))
        (6 (let ((b (gx-tex-read gx 8 (wrap 32 (+ addr i)))))
             (logior (pal16 (+ pal (* 2 (logand b 7)))) (ash (ash b -3) 16))))
        (7 (let ((h (gx-tex-read gx 16 (wrap 32 (+ addr (* 2 i))))))
             (logior (rgb15 h) (if (logbitp 15 h) (ash 31 16) 0))))
        (t 0)))))

;;; ---- the picture -----------------------------------------------------------------------------




(defun rgb15-to-col (c a)
  "a 15-bit colour and a 5-bit alpha as a picture pixel"
  (declare (type u32 c a))
  (logior (c5to6 (bit-field c 0 5)) (ash (c5to6 (bit-field c 5 5)) 8) (ash (c5to6 (bit-field c 10 5)) 16) (ash a 24)))

;;; ---- the polygon being drawn -----------------------------------------------------------------

(defstruct (rpoly (:conc-name rp-))
  (attr 0 :type u32) (id 0 :type u8) (mode 0 :type u8) (alpha 0 :type u8)
  (translucent 0 :type u8) (wbuf 0 :type u8) (line 0 :type u8)
  (tex 0 :type u8) (fmt 0 :type u8) (addr 0 :type u32) (pal 0 :type u32) (tw 0 :type u32) (th 0 :type u32)
  (zero 0 :type u8) (su 0 :type u8) (sv 0 :type u8)       ; address modes: 0 clamp, 1 repeat, 2 mirror
  (func 0 :type u8) (atest 0 :type u8) (aref 0 :type u8) (blend 0 :type u8) (equal 0 :type u8)
  (ytop 0 :type s32) (ybot 0 :type s32))

(declaim (type rpoly *rp*))
(defvar *rp* (make-rpoly))

;; an edge's or a span's ends: x, depth, w, colour (9 bits), texel coordinates (12.4)
(defstruct (rend (:conc-name re-))
  (x 0 :type s32) (z 0 :type s64) (w 0 :type s64) (r 0 :type s64) (g 0 :type s64) (b 0 :type s64)
  (s 0 :type s64) (u 0 :type s64))

(declaim (type rend *el* *er* *ep*))
(defvar *el* (make-rend))
(defvar *er* (make-rend))
(defvar *ep* (make-rend))

(defun interp (a b num den)
  "A + (B - A) * NUM / DEN, truncated"
  (declare (type s64 a b num den))
  (if (= den 0) a (+ a (truncate (* (- b a) num) den))))

(defun persp (wa wb t0 len)
  "the perspective-correct factor (a fraction of 2^16) of position T0 of LEN between two ends of
   W WA and WB: T0 WA / ((LEN - T0) WB + T0 WA); linear when the Ws are equal"
  (declare (type s64 wa wb t0 len))
  (let ((den (+ (* (- len t0) wb) (* t0 wa))))
    (declare (type s64 den))
    (cond ((= len 0) 0)
          ((or (= wa wb) (<= den 0)) (truncate (* t0 65536) len))
          (t (truncate (* t0 wa 65536) den)))))

(defun rend-set (e x z w r g b s u)
  (declare (type rend e) (type s32 x) (type s64 z w r g b s u))
  (setf (re-x e) x (re-z e) z (re-w e) w (re-r e) r (re-g e) g (re-b e) b (re-s e) s (re-u e) u)
  nil)

(defun rend-mix (o a b t0 len)
  "O := the point T0 of LEN from A to B: x and (z-buffer) z linear, the rest perspective"
  (declare (type rend o a b) (type s64 t0 len))
  (let ((f (persp (re-w a) (re-w b) t0 len)))
    (declare (type s64 f))
    (setf (re-x o) (interp (re-x a) (re-x b) t0 len)
          (re-z o) (if (= (rp-wbuf *rp*) 1) (interp (re-z a) (re-z b) f 65536) (interp (re-z a) (re-z b) t0 len))
          (re-w o) (if (or (= (re-w a) 0) (= (re-w b) 0) (= len 0)) (interp (re-w a) (re-w b) t0 len)
                       (truncate (* (re-w a) (re-w b) len) (+ (* (- len t0) (re-w b)) (* t0 (re-w a)))))
          (re-r o) (interp (re-r a) (re-r b) f 65536) (re-g o) (interp (re-g a) (re-g b) f 65536)
          (re-b o) (interp (re-b a) (re-b b) f 65536)
          (re-s o) (interp (re-s a) (re-s b) f 65536) (re-u o) (interp (re-u a) (re-u b) f 65536)))
  nil)

(defmacro c8to9 (c)
  "a vertex colour channel as the state holds it (8 bits) back to the engine's 9: 2c + 1, 0 stays 0"
  `(let ((cc ,c)) (if (= cc 0) 0 (+ (* 2 cc) 1))))

(defmacro vtx-end (e i)
  "the end E from immediate vertex I"
  `(let ((c (gs immediate ,i color)))
     (rend-set ,e (gs immediate ,i x) (gs immediate ,i z) (gs immediate ,i w)
               (c8to9 (bit-field c 0 8)) (c8to9 (bit-field c 8 8)) (c8to9 (bit-field c 16 8))
               (gs immediate ,i u) (gs immediate ,i v))))

;;; ---- textures --------------------------------------------------------------------------------

(defun tex-coord (c size mode)
  "texel coordinate C (whole texels) of a SIZE-texel axis: MODE 0 clamped, 1 repeated, 2 mirrored"
  (declare (type s64 c) (type u32 size) (type u8 mode))
  (case mode
    (0 (max 0 (min (- size 1) c)))
    (1 (logand c (- size 1)))
    (t (if (logbitp 0 (ash c (- (integer-length (- size 1)))))
           (- (- size 1) (logand c (- size 1)))
           (logand c (- size 1))))))

(defun sample (gx s u)
  "the texel at texel coordinates S, U (12.4): its 15-bit colour and alpha (bits 16-20)"
  (declare (type gx gx) (type s64 s u))
  (let ((rp *rp*))
    (gx-texel gx (rp-fmt rp) (rp-addr rp) (rp-pal rp) (rp-tw rp)
              (tex-coord (ash s -4) (rp-tw rp) (rp-su rp)) (tex-coord (ash u -4) (rp-th rp) (rp-sv rp))
              (rp-zero rp))))

(defun toon-entry (gx i)
  "TOON_TABLE entry I (5 bits) as a pixel colour (6 bits a channel)"
  (declare (type gx gx) (type u32 i))
  (rgb15-to-col (raw16 (gx-rraw gx) (+ #x380 (* 2 i))) 0))

(defun shade (gx r g b s u edge)
  "the pixel of colour R G B (9 bits) and texel coordinates S U through the texture function:
   R G B 6 bits, alpha 5 (bits 24-28)"
  (declare (type gx gx) (type s64 r g b s u) (type u8 edge))
  (let* ((rp *rp*)
         (vr (ash r -3)) (vg (ash g -3)) (vb (ash b -3))
         (va (if (= (rp-alpha rp) 0) (if (= edge 1) 31 0) (rp-alpha rp))))
    (declare (type s64 vr vg vb va))
    (when (or (= (rp-func rp) (gfx-code texture-function toon)) (= (rp-func rp) (gfx-code texture-function toon-highlight)))
      (let ((tc (toon-entry gx (ash vr -1))))
        (if (= (rp-func rp) (gfx-code texture-function toon))
            (setq vr (bit-field tc 0 8) vg (bit-field tc 8 8) vb (bit-field tc 16 8))
            (setq vg vr vb vr))))
    (let ((cr vr) (cg vg) (cb vb) (ca va))
      (declare (type s64 cr cg cb ca))
      (when (= (rp-tex rp) 1)
        (let* ((tx (sample gx s u))
               (tr (c5to6 (bit-field tx 0 5))) (tg (c5to6 (bit-field tx 5 5))) (tb (c5to6 (bit-field tx 10 5)))
               (ta (bit-field tx 16 5)))
          (declare (type s64 tr tg tb ta))
          (if (= (rp-func rp) (gfx-code texture-function decal))
              (cond ((= ta 0) nil)
                    ((= ta 31) (setq cr tr cg tg cb tb))
                    (t (setq cr (ash (+ (* tr ta) (* vr (- 31 ta))) -5)
                             cg (ash (+ (* tg ta) (* vg (- 31 ta))) -5)
                             cb (ash (+ (* tb ta) (* vb (- 31 ta))) -5))))
              (setq cr (ash (- (* (+ tr 1) (+ vr 1)) 1) -6) cg (ash (- (* (+ tg 1) (+ vg 1)) 1) -6)
                    cb (ash (- (* (+ tb 1) (+ vb 1)) 1) -6) ca (ash (- (* (+ ta 1) (+ va 1)) 1) -5)))))
      (when (= (rp-func rp) (gfx-code texture-function toon-highlight))
        (let ((tc (toon-entry gx (ash r -4))))
          (setq cr (min 63 (+ cr (bit-field tc 0 8))) cg (min 63 (+ cg (bit-field tc 8 8)))
                cb (min 63 (+ cb (bit-field tc 16 8))))))
      (logior (logand cr 63) (ash (logand cg 63) 8) (ash (logand cb 63) 16) (ash (logand ca 31) 24)))))

;;; ---- pixels ----------------------------------------------------------------------------------

(defun depth-pass (rp z d)
  "the depth test of depth Z against the stored D"
  (declare (type rpoly rp) (type s64 z d))
  (if (= (rp-equal rp) 1)
      (<= (abs (- z d)) (if (= (rp-wbuf rp) 1) #xFF #x200))
      (< z d)))

(defun plot (gx x y e edge)
  "pixel X Y of the polygon at the end E (colour, depth, texel coordinates)"
  (declare (type gx gx) (type s32 x y) (type rend e) (type u8 edge))
  (let* ((rp *rp*) (i (+ x (* 256 y))) (z (max 0 (min #xFFFFFF (re-z e))))
         (att (aref (gx-att gx) i)) (d (aref (gx-dep gx) i)))
    (declare (type u32 i att d) (type s64 z))
    ;; shadow polygons
    (when (= (rp-mode rp) 3)
      (when (= (rp-id rp) 0)
        (unless (depth-pass rp z d)
          (setf (aref (gx-att gx) i) (logior att +att-stencil+)))
        (return-from plot nil))
      (when (or (= (logand att +att-stencil+) 0) (= (logand att 63) (rp-id rp)))
        (return-from plot nil))
      (setf (aref (gx-att gx) i) (logand att (lognot +att-stencil+)) att (aref (gx-att gx) i)))
    (unless (depth-pass rp z d) (return-from plot nil))
    (when (and (= (rp-alpha rp) 0) (= edge 0)) (return-from plot nil))
    (let* ((p (shade gx (re-r e) (re-g e) (re-b e) (re-s e) (re-u e) edge))
           (a (bit-field p 24 5))
           (fog (bit-at (rp-attr rp) 15)))
      (declare (type u32 p a))
      (when (or (= a 0) (and (= (rp-atest rp) 1) (<= a (rp-aref rp))))
        (return-from plot nil))
      (if (or (= a 31) (= (rp-alpha rp) 0))
          (setf (aref (gx-col gx) i) (logior (logand p #xFFFFFF) (ash 31 24))
                (aref (gx-dep gx) i) z
                (aref (gx-att gx) i) (logior (rp-id rp) (logand att +att-stencil+) (if (= fog 1) +att-fog+ 0)
                                             (if (= edge 1) +att-edge+ 0)))
          (progn
            (when (and (/= (logand att +att-trans+) 0) (= (bit-field att 6 6) (rp-id rp)))
              (return-from plot nil))
            (let* ((dst (aref (gx-col gx) i)) (da (bit-field dst 24 5)) (out p))
              (declare (type u32 dst da out))
              (when (and (= (rp-blend rp) 1) (> da 0))
                (setq out 0)
                (dotimes (k 3)
                  (let ((cs (bit-field p (* 8 k) 8)) (cd (bit-field dst (* 8 k) 8)))
                    (setq out (logior out (ash (logand (ash (+ (* cs (+ a 1)) (* cd (- 31 a))) -5) 63) (* 8 k))))))
                (setq out (logior out (ash (max a da) 24))))
              (setf (aref (gx-col gx) i) out
                    (aref (gx-att gx) i) (logior (logand att (logior 63 +att-edge+ +att-stencil+))
                                                 (ash (rp-id rp) 6) +att-trans+
                                                 (if (and (= fog 1) (/= (logand att +att-fog+) 0)) +att-fog+ 0)))
              (when (logbitp 11 (rp-attr rp))
                (setf (aref (gx-dep gx) i) z)))))
      (setf (gx-pixels gx) (wrap 64 (+ (gx-pixels gx) 1)))))
  nil)

;;; ---- polygons --------------------------------------------------------------------------------

(declaim (type rend *ea* *eb*))
(defvar *ea* (make-rend))
(defvar *eb* (make-rend))

(defun rend-copy (o a)
  (declare (type rend o a))
  (rend-set o (re-x a) (re-z a) (re-w a) (re-r a) (re-g a) (re-b a) (re-s a) (re-u a))
  nil)

(defun edge-at (gx n y side out)
  "OUT := the polygon's SIDE (0 left, 1 right) edge at line Y among its N immediate vertices -> 1,
   or 0 when no edge crosses the line"
  (declare (type gx gx) (type u8 n side) (type s32 y) (type rend out))
  (let ((gfx (gx-gfx gx)) (found 0) (a *ea*) (b *eb*))
    (declare (type u8 found))
    (dotimes (i n)
      (let* ((j (if (= (+ i 1) n) 0 (+ i 1)))
             (yi (gs immediate i y)) (yj (gs immediate j y)))
        (declare (type s32 yi yj))
        (when (/= yi yj)
          (let ((lo (if (< yi yj) i j)) (hi (if (< yi yj) j i)))
            (when (and (>= y (min yi yj)) (< y (max yi yj)))
              (vtx-end a lo) (vtx-end b hi)
              (rend-mix *ep* a b (- y (gs immediate lo y)) (- (gs immediate hi y) (gs immediate lo y)))
              (when (or (= found 0) (if (= side 0) (< (re-x *ep*) (re-x out)) (> (re-x *ep*) (re-x out))))
                (setq found 1)
                (rend-copy out *ep*)))))))
    found))

(defun raster-span (gx y top bot)
  "line Y of the polygon: its span between *EL* and *ER*"
  (declare (type gx gx) (type s32 y top bot))
  (let* ((xl (re-x *el*)) (xr (max (re-x *er*) (+ (re-x *el*) 1))) (len (- xr xl)) (x (max 0 xl)))
    (declare (type s32 xl xr len x))
    (loop while (and (< x xr) (< x 256)) do
      (rend-mix *ep* *el* *er* (- x xl) len)
      (setf (re-x *ep*) x)
      (plot gx x y *ep* (if (or (= x xl) (= x (- xr 1)) (= y top) (= y bot)) 1 0))
      (setq x (+ x 1))))
  nil)

(defun raster-polygon (gx)
  "the polygon the abstract state holds (its immediate vertices) into the picture"
  (declare (type gx gx))
  (let* ((gfx (gx-gfx gx)) (n (gs immediate count)) (rp *rp*) (top 255) (bot 0))
    (declare (type u8 n) (type s32 top bot))
    (dotimes (i n)
      (setq top (min top (gs immediate i y)) bot (max bot (gs immediate i y))))
    (setf (rp-ytop rp) top (rp-ybot rp) bot)
    (setf (gx-draws gx) (wrap 64 (+ (gx-draws gx) 1)))
    (if (= top bot)
        ;; a flat polygon: one line, from its leftmost vertex to its rightmost
        (let ((l 0) (r 0))
          (declare (type u8 l r))
          (dotimes (i n)
            (when (< (gs immediate i x) (gs immediate l x)) (setq l i))
            (when (> (gs immediate i x) (gs immediate r x)) (setq r i)))
          (when (< top 192)
            (vtx-end *el* l) (vtx-end *er* r)
            (raster-span gx top top top)))
        (let ((y top) (last (- bot 1)))
          (declare (type s32 y last))
          (loop while (and (<= y last) (< y 192)) do
            (when (and (= (edge-at gx n y 0 *el*) 1) (= (edge-at gx n y 1 *er*) 1))
              (raster-span gx y top last))
            (setq y (+ y 1))))))
  nil)

;;; ---- the rear plane, edges, fog ---------------------------------------------------------------

(defun raster-clear (gx)
  "every pixel the rear plane's: CLEAR_COLOR and CLEAR_DEPTH, or the clear bitmap (DISP3DCNT bit 14)"
  (declare (type gx gx))
  (let* ((rr (gx-rraw gx)) (cc (raw32 rr #x350)) (cd (logand (raw16 rr #x354) #x7FFF))
         (id (bit-field cc 24 6)) (fog (if (logbitp 15 cc) +att-fog+ 0)))
    (if (logbitp 14 (gx-render-disp-cnt gx))
        (let ((ox (raw8 rr #x356)) (oy (raw8 rr #x357)))
          (dotimes (y 192)
            (dotimes (x 256)
              (let* ((at (* 2 (+ (logand (+ x ox) 255) (* 256 (logand (+ y oy) 255)))))
                     (c (gx-tex-read gx 16 (+ #x40000 at))) (d (gx-tex-read gx 16 (+ #x60000 at)))
                     (dd (logand d #x7FFF)) (i (+ x (* 256 y))))
                (setf (aref (gx-col gx) i) (rgb15-to-col c (if (logbitp 15 c) 31 0))
                      (aref (gx-dep gx) i) (+ (* dd #x200) (if (= dd #x7FFF) #x1FF 0))
                      (aref (gx-att gx) i) (logior id (if (logbitp 15 d) +att-fog+ 0)))))))
        (let ((c (rgb15-to-col cc (bit-field cc 16 5))) (z (+ (* cd #x200) (if (= cd #x7FFF) #x1FF 0))))
          (dotimes (i 49152)
            (setf (aref (gx-col gx) i) c (aref (gx-dep gx) i) z (aref (gx-att gx) i) (logior id fog))))))
  nil)

(defun raster-edges (gx)
  "edge marking: an opaque edge pixel beside a farther pixel of another polygon ID"
  (declare (type gx gx))
  (let ((rr (gx-rraw gx)))
    (dotimes (y 192)
      (dotimes (x 256)
        (let* ((i (+ x (* 256 y))) (att (aref (gx-att gx) i)) (d (aref (gx-dep gx) i)) (id (logand att 63)) (mark 0))
          (declare (type u8 mark))
          (when (and (/= (logand att +att-edge+) 0) (= (logand att +att-trans+) 0))
            (macrolet ((nb (j) `(let ((k ,j))
                                  (when (and (/= (logand (aref (gx-att gx) k) 63) id) (< d (aref (gx-dep gx) k)))
                                    (setq mark 1)))))
              (when (> x 0) (nb (- i 1)))
              (when (< x 255) (nb (+ i 1)))
              (when (> y 0) (nb (- i 256)))
              (when (< y 191) (nb (+ i 256))))
            (when (= mark 1)
              (setf (aref (gx-col gx) i)
                    (logior (logand (rgb15-to-col (raw16 rr (+ #x330 (* 2 (ash id -3)))) 0) #xFFFFFF)
                            (logand (aref (gx-col gx) i) #xFF000000)))))))))
  nil)

(defun fog-density (gx z)
  "the fog density (0-128) at depth Z: the table's entries FOG_OFFSET + n * (400h >> FOG_SHIFT)
   apart, interpolated; before the first its first, past the last its last"
  (declare (type gx gx) (type u32 z))
  (let* ((rr (gx-rraw gx)) (off (* (logand (raw16 rr #x35C) #x7FFF) #x200))
         (shift (bit-field (gx-render-disp-cnt gx) 8 4))
         (d 0))
    (declare (type u32 d))
    (if (< z off)
        (setq d (logand (raw8 rr #x360) 127))
        (let* ((pos (wrap 32 (ash (ash (- z off) -2) shift))) (n (ash pos -17)) (frac (logand pos #x1FFFF)))
          (declare (type u32 pos n frac))
          (if (>= n 32)
              (setq d (logand (raw8 rr #x37F) 127))
              (let ((a (logand (raw8 rr (+ #x360 (if (= n 0) 0 (- n 1)))) 127))
                    (b (logand (raw8 rr (+ #x360 n)) 127)))
                (setq d (ash (+ (* a (- #x20000 frac)) (* b frac)) -17))))))
    (if (= d 127) 128 d)))

(defun raster-fog (gx)
  "fog: every pixel with the fog flag mixed with FOG_COLOR by its density (alpha only: bit 6)"
  (declare (type gx gx))
  (let* ((rr (gx-rraw gx)) (fc (raw32 rr #x358)) (f (rgb15-to-col fc (bit-field fc 16 5)))
         (alpha-only (bit-at (gx-render-disp-cnt gx) 6)))
    (dotimes (i 49152)
      (when (/= (logand (aref (gx-att gx) i) +att-fog+) 0)
        (let ((d (fog-density gx (aref (gx-dep gx) i))) (c (aref (gx-col gx) i)) (out 0))
          (declare (type u32 out))
          (dotimes (k 4)
            (let ((sh (* 8 k)))
              (setq out (logior out (ash (if (and (< k 3) (= alpha-only 1))
                                             (bit-field c sh 8)
                                             (ash (+ (* (bit-field f sh 8) d) (* (bit-field c sh 8) (- 128 d))) -7))
                                         sh)))))
          (setf (aref (gx-col gx) i) out)))))
  nil)

;;; ---- in the place of the rules ----------------------------------------------------------------

(declaim (type u8 *by-hand*))
(defparameter *by-hand* 0)

(defun address-code (m)
  "an abstract address mode as the rasterizer's: 0 clamp, 1 repeat, 2 mirror"
  (declare (type u8 m))
  (cond ((= m (gfx-code address-mode repeat)) 1)
        ((= m (gfx-code address-mode mirrored-repeat)) 2)
        (t 0)))

(defun polygon-by-hand (gx p)
  "what the rasterizer reads of polygon P: the state, and the DS's own; and the polygon drawn"
  (declare (type gx gx) (type u32 p))
  (let* ((gfx (gx-gfx gx)) (rp *rp*) (rr (gx-rraw gx)) (dc (gx-render-disp-cnt gx))
         (attr (aref (gx-p-attr gx) p)) (texp (aref (gx-p-texp gx) p)) (flags (aref (gx-p-flags gx) p))
         (alpha (bit-field attr 16 5)) (mode (bit-field attr 4 2)) (fmt (if (= (bit-at dc 0) 1) (bit-field texp 26 3) 0))
         (opaque (if (logbitp 2 flags) 0 1)))
    (declare (type u32 attr texp) (type u8 flags alpha mode fmt opaque))
    (setf (rp-attr rp) attr (rp-id rp) (bit-field attr 24 6) (rp-mode rp) mode (rp-alpha rp) alpha
          (rp-translucent rp) (- 1 opaque) (rp-wbuf rp) (bit-at flags 6) (rp-line rp) (bit-at flags 5)
          (rp-tex rp) (gs texture 0 enable) (rp-fmt rp) fmt (rp-addr rp) (gs texture 0 address)
          (rp-pal rp) (gs texture 0 clut-address) (rp-tw rp) (gs texture 0 width) (rp-th rp) (gs texture 0 height)
          (rp-zero rp) (gs texture 0 zero-discard)
          (rp-su rp) (address-code (gs sampler 0 address-u)) (rp-sv rp) (address-code (gs sampler 0 address-v))
          (rp-func rp) (gs texture 0 function) (rp-atest rp) (gs alpha-test enable) (rp-aref rp) (logand (raw8 rr #x340) 31)
          (rp-blend rp) (gs blend 0 enable)
          (rp-equal rp) (if (= (gs depth compare) (gfx-code compare-op equal)) 1 0))
    (raster-polygon gx))
  nil)

(defun gx-polygon (p i)
  "GX-POLYGON (draw.lisp), by hand where *BY-HAND* says so"
  (declare (type prim p) (type u32 i))
  (if (= *by-hand* 1) (polygon-by-hand p i) (px-polygon p i))
  nil)

(defun gx-pass (p end)
  "GX-PASS (draw.lisp), by hand where *BY-HAND* says so"
  (declare (type prim p) (type u8 end))
  (let ((dc (gx-render-disp-cnt p)))
    (cond ((= *by-hand* 0) (px-pass p end))
          ((= end 0) (raster-clear p))
          (t (when (logbitp 5 dc) (raster-edges p))
             (when (logbitp 7 dc) (raster-fog p)))))
  nil)
