;;;; draw.lisp - the GS's drawing: vertex kicks, primitives as the abstract state, who draws them, and the CLUT's loads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [GSUM] "Drawing": a write to XYZ2/XYZF2 queues a vertex with the
;;;; current RGBAQ, ST, UV and FOG and kicks drawing when the primitive
;;;; has its vertices (1 point, 2 line or sprite, 3 triangle); XYZ3/XYZF3
;;;; queue without a kick. Strips and fans keep their last vertices. A
;;;; flat-shaded primitive takes the colour of the vertex that kicked it.
;;;; PRIMs attributes (or PRMODE's when PRMODECONT.AC is 0) choose
;;;; Gouraud shading, texturing, fog, blending, ST or UV coordinates and
;;;; the drawing context (CTXT: the _1 or _2 registers).
;;;;
;;;; A primitive is said in the abstract graphics state (GS-STATE), for a presenter that draws it on a card. The
;;;; reference draws it into local memory here, by the rules of three programs: prim.lisp says which pixels it covers
;;;; and what they are given, pixel.lisp what a pixel then goes through. Behaviour checked against PCSX2's software
;;;; renderer and GSState [PCSX2] (pcsx2/GS/GSState.cpp, the vertex kick and queue). Not done yet: minification and
;;;; mipmaps (MMIN, the LOD: MMAG's filter serves every size), antialiasing (AA1), and the exact line rules.

(in-package :isa.gs)

;;; ---- the vertex kick ------------------------------------------------------------------------

(defsemantics gs gs-prim-attr ()
  "the primitive's attributes: PRIM's word with PRMODE's bits 3-10 when PRMODECONT.AC is 0"
  (let ((prim (reg gen #x00)))
    (if (= (gs-field PRMODECONT ac (reg gen #x1A)) 1)
        (ldb (byte 11 0) prim)
        (logior (logand prim 7) (logand (reg gen #x1B) #x7F8)))))

(defun gs-prim-vertices (p)
  "the vertices a primitive of type P takes (0 for the reserved type 7)"
  (declare (type (unsigned-byte 8) p))
  (case p (0 1) ((1 2 6) 2) ((3 4 5) 3) (t 0)))

(defsemantics gs gs-vcopy ((to (unsigned-byte 8)) (from (unsigned-byte 8)))
  "queue entry FROM into entry TO"
  (set-reg vx to (reg vx from)) (set-reg vy to (reg vy from)) (set-reg vz to (reg vz from))
  (set-reg vc to (reg vc from)) (set-reg vq to (reg vq from)) (set-reg vs to (reg vs from))
  (set-reg vt to (reg vt from)) (set-reg vu to (reg vu from)) (set-reg vv to (reg vv from))
  (set-reg vf to (reg vf from))
  nil)

(defsemantics gs gs-kick ((x (unsigned-byte 32)) (y (unsigned-byte 32)) (z (unsigned-byte 32)) (f (unsigned-byte 8))
                          (kick (unsigned-byte 1)))
  "queue a vertex at (X, Y) (12.4) with depth Z and fog F, and draw when the primitive is complete and KICK is 1:
   the queue then keeps what the next primitive of a strip or fan shares. The reserved primitive type 7 takes no
   vertex. XYOFFSET is the one that counts when a primitive is drawn, for all its vertices ([PCSX2] GSState.cpp, whose
   queue has them as given): those that wait are moved when it changes"
  (let* ((attr (gs-prim-attr cpu)) (p (logand attr 7)) (off (reg gen (+ #x18 (gs-field PRIM ctxt attr)))) (i (reg vn))
         (need (gs-prim-vertices p)) (old (reg voff)))
    (unless (= need 0)
      (unless (= old off)
        (dotimes (j i)
          (set-reg vx j (sext 32 (wrap 32 (+ (reg vx j) (- (gs-field XYOFFSET ofx old) (gs-field XYOFFSET ofx off))))))
          (set-reg vy j (sext 32 (wrap 32 (+ (reg vy j) (- (gs-field XYOFFSET ofy old) (gs-field XYOFFSET ofy off)))))))
        (set-reg voff off))
      (set-reg vx i (- (logand x #xFFFF) (gs-field XYOFFSET ofx off)))
      (set-reg vy i (- (logand y #xFFFF) (gs-field XYOFFSET ofy off)))
      (set-reg vz i z)
      (set-reg vc i (reg cur-c))
      (set-reg vq i (reg cur-q))
      (set-reg vs i (reg cur-s))
      (set-reg vt i (reg cur-t))
      (set-reg vu i (reg cur-u))
      (set-reg vv i (reg cur-v))
      (set-reg vf i f)
      (set-reg vn (+ i 1))
      (set-reg vstrip (wrap 32 (+ (reg vstrip) 1)))
      (when (>= (reg vn) need)
        (when (= kick 1)
          (gs-draw-prim cpu attr))
        (case p
          (2 (gs-vcopy cpu 0 1) (set-reg vn 1))
          (4 (gs-vcopy cpu 0 1) (gs-vcopy cpu 1 2) (set-reg vn 2))
          (5 (gs-vcopy cpu 1 2) (set-reg vn 2))
          (t (set-reg vn 0))))))
  nil)

;;; ---- the drawing state of a primitive ---------------------------------------------------------
;;; Decoded once per primitive from the context's registers.

(defstruct (gd (:conc-name gd-))
  (attr 0 :type (unsigned-byte 32))     ; PRIM's bits as they count for it
  (fbp 0 :type (unsigned-byte 32)) (fbw 0 :type (unsigned-byte 32)) (fpsm 0 :type (unsigned-byte 8))
  (fbmsk 0 :type (unsigned-byte 32))
  (zbp 0 :type (unsigned-byte 32)) (zpsm 0 :type (unsigned-byte 8)) (zmsk 0 :type (unsigned-byte 1))
  (zte 0 :type (unsigned-byte 1)) (ztst 0 :type (unsigned-byte 8))
  (ate 0 :type (unsigned-byte 1)) (atst 0 :type (unsigned-byte 8)) (aref 0 :type (unsigned-byte 8))
  (afail 0 :type (unsigned-byte 8)) (date 0 :type (unsigned-byte 1)) (datm 0 :type (unsigned-byte 1))
  (abe 0 :type (unsigned-byte 1)) (ba 0 :type (unsigned-byte 8)) (bb 0 :type (unsigned-byte 8))
  (bc 0 :type (unsigned-byte 8)) (bd 0 :type (unsigned-byte 8)) (bfix 0 :type (unsigned-byte 8))
  (pabe 0 :type (unsigned-byte 1)) (fba 0 :type (unsigned-byte 1)) (clamp 1 :type (unsigned-byte 1))
  (dthe 0 :type (unsigned-byte 1)) (dimx 0 :type (unsigned-byte 64))
  (fge 0 :type (unsigned-byte 1)) (fogcol 0 :type (unsigned-byte 32))
  (tme 0 :type (unsigned-byte 1)) (tfx 0 :type (unsigned-byte 8)) (tcc 0 :type (unsigned-byte 1))
  (tbp 0 :type (unsigned-byte 32)) (tbw 0 :type (unsigned-byte 32)) (tpsm 0 :type (unsigned-byte 8))
  (tw 1 :type (unsigned-byte 32)) (th 1 :type (unsigned-byte 32))
  (cpsm 0 :type (unsigned-byte 8)) (csa 0 :type (unsigned-byte 8))
  (wms 0 :type (unsigned-byte 8)) (wmt 0 :type (unsigned-byte 8))
  (minu 0 :type (unsigned-byte 32)) (maxu 0 :type (unsigned-byte 32))
  (minv 0 :type (unsigned-byte 32)) (maxv 0 :type (unsigned-byte 32))
  (ta0 0 :type (unsigned-byte 8)) (ta1 0 :type (unsigned-byte 8)) (aem 0 :type (unsigned-byte 1))
  (fst 0 :type (unsigned-byte 1)) (iip 0 :type (unsigned-byte 1)) (mmag 0 :type (unsigned-byte 1))
  (scx0 0 :type (signed-byte 32)) (scx1 0 :type (signed-byte 32))
  (scy0 0 :type (signed-byte 32)) (scy1 0 :type (signed-byte 32))
  (scanmsk 0 :type (unsigned-byte 8)))

(declaim (type gd *gd*))
(defvar *gd* (make-gd))
;; at the start of a cache line: the scissor is written as one and read back at once as its four numbers, and a store
;; that crosses a line or a page gives its value to no load
(define-aligned *gd* 64)

(defun gs-setup (g attr)
  "decode the registers of the primitive's context into *GD*"
  (declare (type gsm g) (type (unsigned-byte 32) attr))
  (let* ((d *gd*) (ctx (gs-field PRIM ctxt attr))
         (frame (greg frame ctx)) (zbuf (greg zbuf ctx)) (test (greg test ctx)) (alpha (greg alpha ctx))
         (tex0 (greg tex0 ctx)) (clamp (greg clamp ctx)) (sc (greg scissor ctx)) (texa (greg texa))
         (fpsm (gs-field FRAME psm frame)))
    (setf (gd-attr d) attr
          (gd-fbp d) (* 32 (gs-field FRAME fbp frame)) (gd-fbw d) (gs-field FRAME fbw frame) (gd-fpsm d) fpsm
          (gd-fbmsk d) (gs-field FRAME fbmsk frame)
          (gd-zbp d) (* 32 (gs-field ZBUF zbp zbuf)) (gd-zpsm d) (logior #x30 (gs-field ZBUF psm zbuf))
          (gd-zmsk d) (gs-field ZBUF zmsk zbuf)
          (gd-ate d) (gs-field TEST ate test) (gd-atst d) (gs-field TEST atst test)
          (gd-aref d) (gs-field TEST alpha-ref test)
          ;; AFAIL RGB_ONLY acts as FB_ONLY on a frame buffer that is not 32-bit ([PCSX2] GSRegs.h GetAFAIL)
          (gd-afail d) (let ((af (gs-field TEST afail test))) (if (and (= af 3) (/= (logand fpsm 15) 0)) 1 af))
          (gd-date d) (gs-field TEST date test) (gd-datm d) (gs-field TEST datm test)
          (gd-zte d) (gs-field TEST zte test) (gd-ztst d) (gs-field TEST ztst test)
          (gd-abe d) (gs-field PRIM abe attr) (gd-ba d) (gs-field ALPHA a alpha) (gd-bb d) (gs-field ALPHA b alpha)
          (gd-bc d) (gs-field ALPHA c alpha) (gd-bd d) (gs-field ALPHA d alpha) (gd-bfix d) (gs-field ALPHA fix alpha)
          (gd-pabe d) (logand (greg pabe) 1) (gd-fba d) (logand (greg fba ctx) 1)
          (gd-clamp d) (logand (greg colclamp) 1) (gd-dthe d) (logand (greg dthe) 1) (gd-dimx d) (greg dimx)
          (gd-fge d) (gs-field PRIM fge attr) (gd-fogcol d) (ldb (byte 24 0) (greg fogcol))
          (gd-tme d) (gs-field PRIM tme attr) (gd-tfx d) (gs-field TEX0 tfx tex0) (gd-tcc d) (gs-field TEX0 tcc tex0)
          (gd-tbp d) (gs-field TEX0 tbp0 tex0) (gd-tbw d) (gs-field TEX0 tbw tex0) (gd-tpsm d) (gs-field TEX0 psm tex0)
          (gd-tw d) (ash 1 (min 10 (gs-field TEX0 tw tex0))) (gd-th d) (ash 1 (min 10 (gs-field TEX0 th tex0)))
          (gd-cpsm d) (gs-field TEX0 cpsm tex0) (gd-csa d) (gs-field TEX0 csa tex0)
          (gd-wms d) (gs-field CLAMP wms clamp) (gd-wmt d) (gs-field CLAMP wmt clamp)
          (gd-minu d) (gs-field CLAMP minu clamp) (gd-maxu d) (gs-field CLAMP maxu clamp)
          (gd-minv d) (gs-field CLAMP minv clamp) (gd-maxv d) (gs-field CLAMP maxv clamp)
          (gd-ta0 d) (gs-field TEXA ta0 texa) (gd-aem d) (gs-field TEXA aem texa) (gd-ta1 d) (gs-field TEXA ta1 texa)
          (gd-fst d) (gs-field PRIM fst attr) (gd-iip d) (gs-field PRIM iip attr)
          (gd-mmag d) (gs-field TEX1 mmag (greg tex1 ctx))
          (gd-scx0 d) (gs-field SCISSOR scax0 sc) (gd-scx1 d) (gs-field SCISSOR scax1 sc)
          (gd-scy0 d) (gs-field SCISSOR scay0 sc) (gd-scy1 d) (gs-field SCISSOR scay1 sc)
          (gd-scanmsk d) (logand (greg scanmsk) 3)))
  nil)

;;; ---- the abstract graphics state of a primitive ----------------------------------------------
;;; What the context's registers mean for the primitive about to be drawn,
;;; said in the abstract graphics state (src/core/gfx.lisp, docs/gfx.md),
;;; so that a presenter draws it as the reference below does: written per
;;; primitive, from *GD*, since the two contexts' registers are only
;;; chosen when a primitive is drawn (PRIM.CTXT). Each kick is one
;;; primitive: the queue already resolved strips and fans.

(defun gs-psm-format (psm)
  "the texel format code of PSM (src/core/texfmt.lisp)"
  (declare (type (unsigned-byte 8) psm))
  (case psm
    (#x00 (texfmt-code a8b8g8r8)) (#x01 (texfmt-code x8b8g8r8)) ((#x02 #x0A) (texfmt-code a1b5g5r5))
    (#x13 (texfmt-code index8)) (#x14 (texfmt-code index4)) (#x1B (texfmt-code index8h))
    (#x24 (texfmt-code index4hl)) (#x2C (texfmt-code index4hh)) (#x30 (texfmt-code d32))
    (#x31 (texfmt-code x8d24)) (t (texfmt-code d16))))

(defun gs-psm-layout (psm)
  "the layout of PSM's buffers: the GS's swizzles; PSMCT16S and PSMZ16S's block order, the Z formats'"
  (declare (type (unsigned-byte 8) psm))
  (case psm
    (#x0A (gfx-code texture-layout gs-swizzle-s)) (#x3A (gfx-code texture-layout gs-swizzle-zs))
    ((#x30 #x31 #x32) (gfx-code texture-layout gs-swizzle-z))
    (t (gfx-code texture-layout gs-swizzle))))

;; TEST.ATST [GSUM]: 0 NEVER 1 ALWAYS 2 LESS 3 LEQUAL 4 EQUAL 5 GEQUAL 6 GREATER 7 NOTEQUAL
(defun gs-atst-compare (atst)
  (declare (type (unsigned-byte 8) atst))
  (case atst
    (0 (gfx-code compare-op never)) (1 (gfx-code compare-op always)) (2 (gfx-code compare-op less))
    (3 (gfx-code compare-op less-or-equal)) (4 (gfx-code compare-op equal))
    (5 (gfx-code compare-op greater-or-equal)) (6 (gfx-code compare-op greater))
    (t (gfx-code compare-op not-equal))))

;; TEST.ZTST: 0 NEVER 1 ALWAYS 2 GEQUAL 3 GREATER (a greater Z is nearer)
(defun gs-ztst-compare (ztst)
  (declare (type (unsigned-byte 8) ztst))
  (case ztst
    (0 (gfx-code compare-op never)) (1 (gfx-code compare-op always))
    (2 (gfx-code compare-op greater-or-equal)) (t (gfx-code compare-op greater))))

;; CLAMP.WMS/WMT: 0 repeat, 1 clamp, 2 region clamp, 3 region repeat
(defun gs-wrap-mode (m)
  (declare (type (unsigned-byte 8) m))
  (case m
    (0 (gfx-code address-mode repeat)) (1 (gfx-code address-mode clamp-to-edge))
    (2 (gfx-code address-mode region-clamp)) (t (gfx-code address-mode region-repeat))))

(defun gs-state (g attr)
  "the primitive of attributes ATTR, its queued vertices and *GD*'s registers as the abstract state; its draw"
  (declare (type gsm g) (type (unsigned-byte 32) attr))
  (let* ((gfx (gsm-gfx g)) (d *gd*) (p (logand attr 7)) (n (gs-prim-vertices p))
         (off (greg xyoffset (gs-field PRIM ctxt attr))) (fpsm (gd-fpsm d)) (indexed (gs-indexed-p (gd-tpsm d))))
    (setf (gs primitive topology) (case p
                                    (0 (gfx-code topology point-list)) ((1 2) (gfx-code topology line-list))
                                    (6 (gfx-code topology rectangle-list)) (t (gfx-code topology triangle-list)))
          (gs immediate count) n
          (gs coordinates offset-x) (- (ldb (byte 16 0) off)) (gs coordinates offset-y) (- (ldb (byte 16 32) off))
          (gs coordinates xy-fraction) 4 (gs coordinates uv-fraction) 4 (gs coordinates perspective) (- 1 (gd-fst d)))
    (dotimes (i n)
      (setf (gs immediate i x) (aref (gsm-vx g) i) (gs immediate i y) (aref (gsm-vy g) i)
            (gs immediate i z) (aref (gsm-vz g) i) (gs immediate i color) (aref (gsm-vc g) i)
            (gs immediate i u) (aref (gsm-vu g) i) (gs immediate i v) (aref (gsm-vv g) i)
            (gs immediate i s) (aref (gsm-vs g) i) (gs immediate i tt) (aref (gsm-vt g) i)
            (gs immediate i q) (aref (gsm-vq g) i) (gs immediate i fog) (aref (gsm-vf g) i)))
    ;; where it lands
    (setf (gs scissor count) 1 (gs scissor 0 x) (gd-scx0 d) (gs scissor 0 y) (gd-scy0 d)
          (gs scissor 0 width) (if (>= (gd-scx1 d) (gd-scx0 d)) (+ 1 (- (gd-scx1 d) (gd-scx0 d))) 0)
          (gs scissor 0 height) (if (>= (gd-scy1 d) (gd-scy0 d)) (+ 1 (- (gd-scy1 d) (gd-scy0 d))) 0)
          (gs raster shade-model) (if (= (gd-iip d) 1) (gfx-code shade-model smooth) (gfx-code shade-model flat))
          (gs raster line-skip) (gd-scanmsk d) (gs raster rules) (gfx-code raster-rules gs-corners)
          ;; DIMX applies to 16-bit frame buffers only
          (gs raster dither) (if (and (= (gd-dthe d) 1) (= (gs-psm-bits fpsm) 16)) 1 0)
          (gs color-target count) 1 (gs color-target 0 format) (gs-psm-format fpsm)
          (gs attachment 0 address) (* 256 (gd-fbp d)) (gs attachment 0 pitch) (* 64 (gd-fbw d))
          (gs attachment 0 layout) (gs-psm-layout fpsm)
          (gs blend 0 write-bits) (wrap 32 (lognot (gd-fbmsk d)))
          (gs depth-target format) (gs-psm-format (gd-zpsm d))
          (gs depth-attachment address) (* 256 (gd-zbp d)) (gs depth-attachment pitch) (* 64 (gd-fbw d))
          (gs depth-attachment layout) (gs-psm-layout (gd-zpsm d)))
    (dotimes (k 16)
      (let ((v (ldb (byte 3 (* 4 k)) (gd-dimx d))))
        (setf (gs dither-matrix k value) (if (>= v 4) (- v 8) v))))
    ;; tests
    (setf (gs alpha-test enable) (gd-ate d) (gs alpha-test compare) (gs-atst-compare (gd-atst d))
          (gs alpha-test reference) (/ (float (gd-aref d) 1.0) 255.0) (gs alpha-test fail) (gd-afail d)
          (gs mask-bit force) (gd-fba d) (gs mask-bit test) (gd-date d) (gs mask-bit pass) (gd-datm d)
          (gs depth test) (gd-zte d) (gs depth compare) (gs-ztst-compare (gd-ztst d)) (gs depth write) (- 1 (gd-zmsk d)))
    ;; colour
    (setf (gs combine enable) (gd-abe d) (gs combine a) (gd-ba d) (gs combine b) (gd-bb d)
          (gs combine c) (gd-bc d) (gs combine d) (gd-bd d) (gs combine fixed) (gd-bfix d)
          (gs combine select) (if (= (gd-pabe d) 1) (gfx-code combine-select source-alpha-msb)
                                  (gfx-code combine-select all))
          (gs combine clamp) (gd-clamp d)
          (gs fog enable) (gd-fge d) (gs fog r) (ldb (byte 8 0) (gd-fogcol d))
          (gs fog g) (ldb (byte 8 8) (gd-fogcol d)) (gs fog b) (ldb (byte 8 16) (gd-fogcol d)))
    ;; the texture: texels from local memory, a CLUT from the CLUT buffer (loaded from CBP)
    (setf (gs texture 0 enable) (gd-tme d) (gs texture 0 kind) (gfx-code texture-kind d2)
          (gs texture 0 format) (gs-psm-format (gd-tpsm d)) (gs texture 0 address) (* 256 (gd-tbp d))
          (gs texture 0 layout) (gs-psm-layout (gd-tpsm d)) (gs texture 0 pitch) (* 64 (gd-tbw d))
          (gs texture 0 width) (gd-tw d) (gs texture 0 height) (gd-th d)
          (gs texture 0 function) (gd-tfx d) (gs texture 0 use-alpha) (gd-tcc d) (gs texture 0 zero-discard) 0
          (gs texture 0 alpha0) (gd-ta0 d) (gs texture 0 alpha1) (gd-ta1 d) (gs texture 0 black-clear) (gd-aem d)
          (gs texture 0 clut-format) (if indexed
                                         (if (= (gd-cpsm d) 0) (texfmt-code a8b8g8r8) (texfmt-code a1b5g5r5))
                                         0)
          (gs texture 0 clut-offset) (if (= (gs-psm-bits (gd-tpsm d)) 4) (* 16 (gd-csa d)) 0)
          (gs sampler 0 address-u) (gs-wrap-mode (gd-wms d)) (gs sampler 0 address-v) (gs-wrap-mode (gd-wmt d))
          (gs sampler 0 region-u0) (gd-minu d) (gs sampler 0 region-u1) (gd-maxu d)
          (gs sampler 0 region-v0) (gd-minv d) (gs sampler 0 region-v1) (gd-maxv d)
          (gs sampler 0 mag-filter) (if (= (gd-mmag d) 1) (gfx-code filter linear) (gfx-code filter nearest))
          (gs sampler 0 min-filter) (if (= (gd-mmag d) 1) (gfx-code filter linear) (gfx-code filter nearest))
          (gs sampler 0 mipmap-mode) (gfx-code mipmap-mode none))
    ;; the CLUT buffer, when an indexed texture reads it and a load changed it since it was last said (not
    ;; while a presenter holds it: said when it comes back)
    (when (and indexed (= (gd-tme d) 1) (/= (gsm-clut-said g) (gsm-clut-loads g)) (= (gsm-clut-there g) 0))
      (dotimes (i 256) (setf (gs clut i value) (aref (gsm-clut g) i)))
      (setf (gsm-clut-said g) (gsm-clut-loads g)))
    (gfx-draw gfx (gfx-code draw-kind direct) n 1 0 0 0))
  nil)

;;; ---- a primitive whose texture is its own target -------------------------------------------------
;;; The texels a primitive reads are those from before it: a console reads them through its texture page buffer,
;;; which a write of the frame buffer does not reach. A game blurs a picture so, sprite by sprite into itself, and
;;; a sprite that saw its own pixels smeared each one over the next. What the page buffer holds texel by texel is
;;; not modelled: this is the rule that [PCSX2]'s software renderer has (GSState's autoflush: a texture is read
;;; before the draw, and again when a later primitive reads what an earlier one wrote), not checked on a console.
;;;
;;; The pages that such a primitive may write are copied before it is drawn, and it reads its texels in them from the
;;; copy (GS-OWN-PAGES; pixel.lisp, TEXEL-BEFORE). What it reads of its target (blending, the depth test) is local memory
;;; as it is: FRAME and ZBUF may share a page, and then a pixel reads what one before it wrote.

(defun gs-pages-meet-p (a na b nb)
  "do NA pages from A and NB from B, around the 512 of local memory, have one in common?"
  (declare (type (unsigned-byte 32) a na b nb))
  (or (< (logand (- b a) 511) na) (< (logand (- a b) 511) nb)))

(defun gs-own-p (d)
  "may the primitive of D read a texel in a page it writes? Whole rows of pages, so never no when it does"
  (declare (type gd d))
  (if (= (gd-tme d) 0)
      nil
      (let* ((psm (gd-tpsm d)) (wide (or (= psm #x13) (= psm #x14))) (across (if wide (ash (gd-tbw d) -1) (gd-tbw d)))
             (ph (case psm ((#x02 #x0A #x32 #x3A #x13) 64) (#x14 128) (t 32)))
             ;; the last texel that GS-WRAP can give: a region clamp whose MIN is the larger gives that
             (mu (case (gd-wms d) (2 (max (gd-minu d) (gd-maxu d))) (3 (logior (gd-minu d) (gd-maxu d))) (t (- (gd-tw d) 1))))
             (mv (case (gd-wmt d) (2 (max (gd-minv d) (gd-maxv d))) (3 (logior (gd-minv d) (gd-maxv d))) (t (- (gd-th d) 1))))
             (tex (ash (gd-tbp d) -5)) (nt (+ (* (floor mv ph) across) (ash mu (if wide -7 -6)) 2))
             (y1 (max 0 (gd-scy1 d))) (x1 (max 0 (gd-scx1 d))))
        (declare (type (unsigned-byte 32) across ph mu mv tex nt y1 x1))
        (flet ((target (bp fpsm)
                 (declare (type (unsigned-byte 32) bp) (type (unsigned-byte 8) fpsm))
                 (gs-pages-meet-p tex nt (ash bp -5) (+ (* (floor y1 (if (>= (logand fpsm 15) 2) 64 32)) (gd-fbw d))
                                                        (ash x1 -6) 1))))
          (or (target (gd-fbp d) (gd-fpsm d))
              (and (= (gd-zte d) 1) (= (gd-zmsk d) 0) (target (gd-zbp d) (gd-zpsm d))))))))

;;; ---- a primitive ------------------------------------------------------------------------------

(defun gs-top-left-p (ax ay bx by)
  "is the edge A -> B of a triangle of positive area (GS-EDGE's sign, y down: the inside is on the edge's right
   hand) a top or left edge: a horizontal one that runs right, or one that runs up. A triangle's rows are then
   those from its top's ceiling to under its bottom's, as [PCSX2] GSRasterizer.cpp DrawTriangle has them"
  (declare (type (signed-byte 32) ax ay bx by))
  (or (and (= ay by) (> bx ax)) (> ay by)))

(defmacro with-gs-box ((g d n px0 py0 px1 py1) &body body)
  "BODY with the pixels that the primitive of N queued vertices may write, unless there are none: their bounding box, a
   pixel wider each way, within the scissor"
  `(let ((x0 #x7FFFFFFF) (y0 #x7FFFFFFF) (x1 (- #x7FFFFFFF)) (y1 (- #x7FFFFFFF)))
     (declare (type (signed-byte 32) x0 y0 x1 y1))
     (dotimes (i ,n)
       (setq x0 (min x0 (aref (gsm-vx ,g) i)) x1 (max x1 (aref (gsm-vx ,g) i))
             y0 (min y0 (aref (gsm-vy ,g) i)) y1 (max y1 (aref (gsm-vy ,g) i))))
     (let ((,px0 (max (gd-scx0 ,d) (- (ash x0 -4) 1))) (,px1 (min (gd-scx1 ,d) (+ (ash x1 -4) 1)))
           (,py0 (max (gd-scy0 ,d) (- (ash y0 -4) 1))) (,py1 (min (gd-scy1 ,d) (+ (ash y1 -4) 1))))
       (when (and (<= ,px0 ,px1) (<= ,py0 ,py1)) ,@body))))

(defun gs-say-drawn (g d n)
  "tell a presenter (GS-WRITTEN) the pixels the primitive of N queued vertices may have written; FRAME's, and ZBUF's
   when depth is written"
  (declare (type gsm g) (type gd d) (type (unsigned-byte 8) n))
  (with-gs-box (g d n px0 py0 px1 py1)
    (gs-written g (gd-fbp d) (gd-fbw d) (gd-fpsm d) px0 py0 px1 py1)
    (when (and (= (gd-zte d) 1) (= (gd-zmsk d) 0))
      (gs-written g (gd-zbp d) (gd-fbw d) (gd-zpsm d) px0 py0 px1 py1)))
  nil)

(defun gs-own-pages (g d n)
  "OWN and BEFORE of a primitive that may read its own target: a copy of each page that it may write"
  (declare (type gsm g) (type gd d) (type (unsigned-byte 8) n))
  (let ((own (gsm-own g)) (from (gsm-mem g)) (to (gsm-before g)))
    (dotimes (p 512) (setf (aref own p) 0))
    (with-gs-box (g d n px0 py0 px1 py1)
      (flet ((target (bp psm)
               (declare (type (unsigned-byte 32) bp) (type (unsigned-byte 8) psm))
               (let ((down (if (>= (logand psm 15) 2) -6 -5)))
                 (loop for row of-type (unsigned-byte 32) from (ash (logand py0 2047) down) to (ash (logand py1 2047) down) do
                   (loop for column of-type (unsigned-byte 32) from (ash (logand px0 2047) -6) to (ash (logand px1 2047) -6) do
                     (let* ((p (logand (+ (ash bp -5) (* row (gd-fbw d)) column) 511)) (at (* 2048 p)))
                       (declare (type (unsigned-byte 32) p at))
                       (when (= (aref own p) 0)
                         (setf (aref own p) 1)
                         (dotimes (i 2048) (setf (aref to (+ at i)) (aref from (+ at i)))))))))
               nil))
        (target (gd-fbp d) (gd-fpsm d))
        (when (and (= (gd-zte d) 1) (= (gd-zmsk d) 0)) (target (gd-zbp d) (gd-zpsm d))))))
  nil)

(defun gs-draw-prim (g attr)
  "draw the primitive whose vertices are queued, with attributes ATTR"
  (declare (type gsm g) (type (unsigned-byte 32) attr))
  (gs-setup g attr)
  (gs-state g attr)
  (gs-traced g attr)
  (setf (gsm-prims g) (wrap 64 (+ (gsm-prims g) 1)))
  (let ((elsewhere (gs-drawn-elsewhere g)) (d *gd*))
    (when (= elsewhere 1)
      (setf (gsm-draws g) (wrap 64 (+ (gsm-draws g) 1)))
      (return-from gs-draw-prim nil))
    ;; the reference reads the CLUT a presenter loaded: it comes back first
    (when (and (= (gd-tme d) 1) (gs-indexed-p (gd-tpsm d)))
      (gs-clut-back g))
    (setf (gsm-owned g) (if (gs-own-p d) 1 0))
    (when (= (gsm-owned g) 1) (gs-own-pages g d (gs-prim-vertices (logand attr 7))))
    (gs-prim-run g attr)
    (unless (= elsewhere 2)
      (gs-say-drawn g d (gs-prim-vertices (logand attr 7)))))
  (setf (gsm-draws g) (wrap 64 (+ (gsm-draws g) 1)))
  nil)

;;; ---- the CLUT ---------------------------------------------------------------------------------

(defun gs-indexed-p (psm)
  "is PSM a CLUT format: PSMT8, PSMT4, PSMT8H, PSMT4HL, PSMT4HH"
  (declare (type (unsigned-byte 8) psm))
  (case psm ((#x13 #x14 #x1B #x24 #x2C) t) (t nil)))

(defsemantics gs gs-clut-control ((cld (unsigned-byte 8)) (cbp (unsigned-byte 32)) (tex0 (unsigned-byte 64)))
  "TEX0's CLD [GSUM] \"TEX0\": 0 no load, 1 load, 2 load and CBP0 <- CBP, 3 load and CBP1 <-
   CBP, 4 load if CBP0 /= CBP (and set it), 5 the same with CBP1"
  (case cld
    (1 (gs-clut-load cpu tex0))
    (2 (set-reg cbp0 cbp) (gs-clut-load cpu tex0))
    (3 (set-reg cbp1 cbp) (gs-clut-load cpu tex0))
    (4 (when (/= (reg cbp0) cbp) (set-reg cbp0 cbp) (gs-clut-load cpu tex0)))
    (5 (when (/= (reg cbp1) cbp) (set-reg cbp1 cbp) (gs-clut-load cpu tex0))))
  nil)

(defun gs-clut-load (g tex0)
  "a CLUT load for the texture of TEX0, when its format has a CLUT: 16 entries (a
   4-bit texture, at CSA * 16) or 256 (8-bit) of format CPSM from local memory: CSM1 as an
   8 x 2 or 16 x 16 block (8-bit indices with bits 3 and 4 exchanged), CSM2 from TEXCLUT's
   position, a row"
  (declare (type gsm g) (type (unsigned-byte 64) tex0))
  (let* ((cbp (gs-field TEX0 cbp tex0)) (psm (gs-field TEX0 psm tex0)) (cpsm (gs-field TEX0 cpsm tex0))
         (csm (gs-field TEX0 csm tex0)) (csa (gs-field TEX0 csa tex0))
         (cpsm-full (if (= cpsm 0) #x00 (if (= cpsm 2) #x02 #x0A))))
    (when (gs-indexed-p psm)
      (let* ((four (= (gs-psm-bits psm) 4)) (n (if four 16 256)) (base (if four (* 16 csa) 0))
             (tc (greg texclut)) (cbw (gs-field TEXCLUT cbw tc)) (cou (gs-field TEXCLUT cou tc))
             (cov (gs-field TEXCLUT cov tc)))
        (setf (gsm-clut-loads g) (wrap 32 (+ (gsm-clut-loads g) 1)))
        ;; a presenter that keeps local memory may load it from its own copy, in its order
        (let ((elsewhere (gs-clut-loaded-elsewhere g csm cbp (if (= csm 0) 1 cbw) cpsm-full (if (= csm 0) 0 (* cou 16))
                                                   (if (= csm 0) 0 cov) (if four 1 0) base)))
          (when (= elsewhere 1)
            (setf (gsm-clut-there g) 1)
            (return-from gs-clut-load nil))
          ;; the entries a 4-bit load leaves are the presenter's
          (gs-clut-back g))
        ;; what it reads: CSM1's 16 x 16 (8 x 2) block at the origin, CSM2's row at TEXCLUT's place
        (if (= csm 0)
            (gs-reading g cbp 1 cpsm-full 0 0 (if four 7 15) (if four 1 15))
            (gs-reading g cbp cbw cpsm-full (* cou 16) cov (+ (* cou 16) n -1) cov))
        (dotimes (i n)
          (let* ((x (if (= csm 0)
                        (if four
                            (logand i 7)
                            (logand (logior (logand i #xE7) (ash (logand i 8) 1) (ash (logand i 16) -1)) 15))
                        (+ (* cou 16) i)))
                 (y (if (= csm 0)
                        (if four
                            (ash i -3)
                            (ash (logior (logand i #xE7) (ash (logand i 8) 1) (ash (logand i 16) -1)) -4))
                        cov)))
            (setf (aref (gsm-clut g) (logand (+ base i) 255))
                  (gs-read-pixel g cpsm-full cbp (if (= csm 0) 1 cbw) x y)))))))
  nil)
