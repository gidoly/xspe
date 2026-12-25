;;;; vtx.lisp - GX's vertices: their size and attributes, the transform to the screen, the colour channels, texture coordinates.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A draw's vertices come in the stream one after another, each attribute
;;;; where the vertex descriptor (CP 50h, 60h) says: absent (0), in the
;;;; vertex (1), or an 8-bit (2) or 16-bit (3) index into its array (CP A0h +
;;;; n the base, B0h + n the stride; arrays 0 position, 1 normal, 2 and 3 the
;;;; colours, 4-11 the texture coordinates). In order: the position matrix
;;;; index (CP 50h bit 0), the eight texture matrix indices (bits 1-8), the
;;;; position (9-10), the normal (11-12), colour 0 (13-14) and 1 (15-16),
;;;; texture coordinates 0-7 (CP 60h, two bits each). The draw's vertex format
;;;; n (CP 70h, 80h, 90h + n) gives each one's count, type and fractional bits
;;;; ([LIBOGC] gx.c __SETVCDFMT: position count bit 0, type 1-3, shift 4-8;
;;;; normal 9, 10-12, NBT3 31; colours 13, 14-16 and 17, 18-20; texture 0
;;;; 21, 22-24, 25-29; texture 1-4 in 80h, 4-7 in 90h). Types: u8 s8 u16 s16
;;;; f32, a value v / 2^shift; colours RGB565, RGB888, RGB888x, RGBA4444,
;;;; RGBA6666, RGBA8888; normals s8 / 64, s16 / 16384, f32.
;;;;
;;;; The transform ([LIBOGC] GX_LoadPosMtxImm, GX_LoadProjectionMtx,
;;;; GX_SetViewportJitter): the position by the 3 x 4 matrix whose rows start
;;;; at XF word 4 * index (the vertex's index, or XF 1018h bits 0-5); then the
;;;; projection (XF 1020h-1025h, 1026h 0 perspective: x p0 + z p1, y p2 + z
;;;; p3, z p4 + p5, w -z; 1 orthographic: x p0 + p1, y p2 + p3, z p4 + p5, w
;;;; 1); then the viewport (101Ah-101Fh: x, y, z scale, x, y, z offset): the
;;;; screen's x = x / w * scale + offset - 342, y likewise, depth z / w * scale
;;;; + offset in 24-bit units.
;;;;
;;;; The colour channels (XF 1009h their count, 100Eh-100Fh colour 0 and 1,
;;;; 1010h-1011h alpha 0 and 1: bit 0 the material from the vertex, else from
;;;; the material register 100Ch-100Dh; bit 1 lighting): unlit, the material
;;;; colour; lit, a gap (+gap-lighting+). A vertex with no colour gives white.
;;;;
;;;; Texture coordinates (XF 103Fh their count, 1040h + n: bit 1 a 3 x 4
;;;; matrix (STQ), bit 2 the input ABC1 (else AB11), bits 4-6 the kind, 7-11
;;;; the source row: 0 the position, 1 the normal, 2 the colours, 5-12
;;;; texture coordinate 0-7): the regular kind by the matrix at 4 * index (the
;;;; vertex's, or XF 1018h bits 6-29 for 0-3 and 1019h for 4-7); kinds 2 and 3
;;;; the channel's red and green; then, with dual texturing (XF 1012h bit 0),
;;;; normalized when 1050h + n bit 8 says so and by the post matrix at 500h +
;;;; 4 (bits 0-5).

(in-package :isa.gx)

(defun comp-bytes (type) (declare (type (unsigned-byte 3) type)) (case type ((0 1) 1) ((2 3) 2) (t 4)))
(defun color-bytes (type) (declare (type (unsigned-byte 3) type)) (case type ((0 3) 2) ((1 4) 3) (t 4)))

(defun vat-a (g vat) (declare (type flipper g) (type (unsigned-byte 3) vat)) (gx-reg g VAT_A vat))
(defun vat-b (g vat) (declare (type flipper g) (type (unsigned-byte 3) vat)) (gx-reg g VAT_B vat))
(defun vat-c (g vat) (declare (type flipper g) (type (unsigned-byte 3) vat)) (gx-reg g VAT_C vat))

(defun tex-format (g vat n)
  "texture coordinate N's count (bit 0), type (bits 1-3) and shift (bits 4-8) in vertex format VAT"
  (declare (type flipper g) (type (unsigned-byte 3) vat n))
  (let ((a (vat-a g vat)) (b (vat-b g vat)) (c (vat-c g vat)))
    (declare (type u32 a b c))
    (case n
      (0 (gx-field VAT_A tex0 a))
      (1 (gx-field VAT_B tex1 b))
      (2 (gx-field VAT_B tex2 b))
      (3 (gx-field VAT_B tex3 b))
      (4 (logior (gx-field VAT_B tex4-low b) (ash (gx-field VAT_C tex4-shift c) 4)))
      (5 (gx-field VAT_C tex5 c))
      (6 (gx-field VAT_C tex6 c))
      (t (gx-field VAT_C tex7 c)))))

(defun attr-type (g attr)
  "the descriptor's type of attribute ATTR: 0 position, 1 normal, 2 3 the colours, 4-11 texture"
  (declare (type flipper g) (type (unsigned-byte 4) attr))
  (if (< attr 4)
      (gx-fieldn VCD_LOW position attr (gx-reg g VCD_LOW))
      (gx-fieldn VCD_HIGH tex0 (- attr 4) (gx-reg g VCD_HIGH))))

(defun direct-bytes (g vat attr)
  "the bytes attribute ATTR takes in the vertex when it is there whole"
  (declare (type flipper g) (type (unsigned-byte 3) vat) (type (unsigned-byte 4) attr))
  (let ((a (vat-a g vat)))
    (declare (type u32 a))
    (case attr
      (0 (* (+ 2 (gx-field VAT_A position-count a)) (comp-bytes (gx-field VAT_A position-type a))))
      (1 (* (if (gx-flag VAT_A normal-count a) 9 3) (comp-bytes (gx-field VAT_A normal-type a))))
      (2 (color-bytes (gx-field VAT_A color0-type a)))
      (3 (color-bytes (gx-field VAT_A color1-type a)))
      (t (let ((f (tex-format g vat (- attr 4))))
           (declare (type (unsigned-byte 9) f))
           (* (+ 1 (ldb (byte 1 0) f)) (comp-bytes (ldb (byte 3 1) f))))))))

(defun attr-bytes (g vat attr)
  (declare (type flipper g) (type (unsigned-byte 3) vat) (type (unsigned-byte 4) attr))
  (let ((nbt3 (and (= attr 1) (gx-flag VAT_A normal-count (vat-a g vat))
                   (gx-flag VAT_A normal-index3 (vat-a g vat)))))
    (case (attr-type g attr)
      (0 0)
      (1 (direct-bytes g vat attr))
      (2 (if nbt3 3 1))
      (t (if nbt3 6 2)))))

(defun vertex-bytes (g vat)
  "a vertex's bytes in the stream for vertex format VAT"
  (declare (type flipper g) (type (unsigned-byte 3) vat))
  (let ((n (logcount (ldb (byte 9 0) (gx-reg g VCD_LOW)))))
    (declare (type u32 n))
    (dotimes (attr 12)
      (setq n (+ n (attr-bytes g vat attr))))
    n))

;;; Reading an attribute: from the vertex's bytes (BUF) at offset A, or from memory at A (MEM 1)

(defun vbyte (g mem a)
  (declare (type flipper g) (type (unsigned-byte 1) mem) (type u32 a))
  (if (= mem 1) (gx-read8 g a) (aref (fl-buf g) (logand a 255))))

(defun vword (g mem a n)
  "N big-endian bytes at A"
  (declare (type flipper g) (type (unsigned-byte 1) mem) (type u32 a) (type (unsigned-byte 3) n))
  (if (and (= mem 1) (gx-mem-valid-p g a n))
      (cond ((= n 4) (gx-touch g a 4) (mem-read 32 a))
            ((= n 2) (gx-touch g a 2) (mem-read 16 a))
            ((= n 1) (gx-touch g a 1) (mem-read 8 a))
            (t (gx-touch g a 3) (logior (ash (the u32 (mem-read 16 a)) 8) (mem-read 8 (+ a 2)))))
      (let ((v 0))
        (declare (type u32 v))
        (dotimes (i n) (setq v (wrap 32 (logior (ash v 8) (vbyte g mem (+ a i))))))
        v)))

(defun vcomp (g mem a type shift)
  "a component of TYPE (u8 s8 u16 s16 f32) at A, divided by 2^SHIFT"
  (declare (type flipper g) (type (unsigned-byte 1) mem) (type u32 a) (type (unsigned-byte 3) type)
           (type (unsigned-byte 5) shift))
  (if (>= type 4)
      (bits-f32 (vword g mem a 4))
      (let ((raw (case type
                   (0 (float (vbyte g mem a) 1.0))
                   (1 (float (sext 8 (vbyte g mem a)) 1.0))
                   (2 (float (vword g mem a 2) 1.0))
                   (t (float (sext 16 (vword g mem a 2)) 1.0)))))
        (declare (type single-float raw))
        (if (= shift 0)
            raw
            (* raw (/ 1.0 (float (ash 1 shift) 1.0)))))))

(defun vcolor (g mem a type)
  "a colour of TYPE at A as #xRRGGBBAA"
  (declare (type flipper g) (type (unsigned-byte 1) mem) (type u32 a) (type (unsigned-byte 3) type))
  (case type
    (0 (rgb565 (vword g mem a 2)))
    (1 (logior (ash (vword g mem a 3) 8) #xFF))
    (2 (logior (logand (vword g mem a 4) #xFFFFFF00) #xFF))
    (3 (let ((v (vword g mem a 2)))
         (declare (type u32 v))
         (rgba (* 17 (ldb (byte 4 12) v)) (* 17 (ldb (byte 4 8) v)) (* 17 (ldb (byte 4 4) v)) (* 17 (ldb (byte 4 0) v)))))
    (4 (let ((v (vword g mem a 3)))
         (declare (type u32 v))
         (rgba (x6 (ldb (byte 6 18) v)) (x6 (ldb (byte 6 12) v)) (x6 (ldb (byte 6 6) v)) (x6 (ldb (byte 6 0) v)))))
    (t (vword g mem a 4))))

(defun attr-place (g attr at)
  "where attribute ATTR's data is: (values memory-flag address) packed as address + 2^32 * flag,
   the vertex's bytes at AT for a direct one, its array's element for an indexed one"
  (declare (type flipper g) (type (unsigned-byte 4) attr) (type u32 at))
  (case (attr-type g attr)
    (1 at)
    (2 (+ #x100000000 (+ (gx-reg g ARRAY_BASE attr)
                         (* (aref (fl-buf g) (logand at 255)) (gx-reg g ARRAY_STRIDE attr)))))
    (t (+ #x100000000 (+ (gx-reg g ARRAY_BASE attr) (* (vword g 0 at 2) (gx-reg g ARRAY_STRIDE attr)))))))

(defun mtx-dot (g row x y z w)
  "XF row ROW (four words) times (X Y Z W)"
  (declare (type flipper g) (type u32 row) (type single-float x y z w))
  (+ (* (xf-float g row) x) (* (xf-float g (+ row 1)) y) (* (xf-float g (+ row 2)) z) (* (xf-float g (+ row 3)) w)))

(defun channel-color (g c vtx)
  "colour channel C (0 or 1) of a vertex whose colour is VTX"
  (declare (type flipper g) (type (unsigned-byte 1) c) (type u32 vtx))
  (let* ((cc (gx-reg g CHANNEL_COLOR c)) (ac (gx-reg g CHANNEL_ALPHA c)) (mat (gx-reg g MATERIAL c))
         (rgb (if (gx-flag CHANNEL_COLOR vertex cc) vtx mat)) (a (if (gx-flag CHANNEL_ALPHA vertex ac) vtx mat)))
    (declare (type u32 cc ac mat rgb a))
    (when (or (gx-flag CHANNEL_COLOR light cc) (gx-flag CHANNEL_ALPHA light ac)) (gx-gap g +gap-lighting+))
    (logior (logand rgb #xFFFFFF00) (logand a #xFF))))

;; the projection's term and the viewport's value N, of the flipper G
(defmacro projection (n) `(xr-float g (gx-address PROJECTION ,n)))
(defmacro viewport (n) `(xr-float g (gx-address VIEWPORT ,n)))

(defun gx-vertex (g vat slot)
  "the vertex in BUF, of vertex format VAT, transformed into SLOT"
  (declare (type flipper g) (type (unsigned-byte 3) vat) (type (unsigned-byte 2) slot))
  (let* ((vcd (gx-reg g VCD_LOW)) (vcd-hi (gx-reg g VCD_HIGH)) (a (vat-a g vat)) (at 0)
         (pmi (gx-get g XF_MATRIX_A position))
         (texgens (min 8 (gx-get g TEXGENS count)))
         (tmi (fl-tmi g)) (ts (fl-ts g))
         (px 0.0) (py 0.0) (pz 0.0) (col0 #xFFFFFFFF) (col1 #xFFFFFFFF))
    (declare (type u32 vcd vcd-hi a at texgens) (type (unsigned-byte 6) pmi) (type single-float px py pz) (type u32 col0 col1))
    (when (> texgens 0)
      (dotimes (i 16) (setf (aref ts i) 0.0))
      ;; the texture matrices' indices from XF 1018h-1019h, then the vertex's own
      (let ((ma (gx-reg g XF_MATRIX_A)) (mb (gx-reg g XF_MATRIX_B)))
        (declare (type u32 ma mb))
        (dotimes (n texgens)
          (setf (aref tmi n) (if (< n 4)
                                 (gx-fieldn XF_MATRIX_A tex0 n ma)
                                 (gx-fieldn XF_MATRIX_B tex4 (- n 4) mb))))))
    (when (gx-flag VCD_LOW position-matrix vcd) (setq pmi (ldb (byte 6 0) (aref (fl-buf g) 0)) at 1))
    (when (/= (logand vcd #x1FE) 0)
      (dotimes (n 8)
        (when (logbitp (+ 1 n) vcd)
          (setf (aref tmi n) (ldb (byte 6 0) (aref (fl-buf g) (logand at 255))))
          (setq at (+ at 1)))))
    ;; the position
    (when (/= (ldb (byte 2 9) vcd) 0)
      (let* ((p (attr-place g 0 at)) (mem (ldb (byte 1 32) p)) (pa (ldb (byte 32 0) p))
             (type (gx-field VAT_A position-type a)) (shift (gx-field VAT_A position-shift a)) (step (comp-bytes type)))
        (declare (type u64 p) (type (unsigned-byte 1) mem) (type u32 pa step) (type (unsigned-byte 3) type)
                 (type (unsigned-byte 5) shift))
        (setq px (vcomp g mem pa type shift) py (vcomp g mem (+ pa step) type shift))
        (when (gx-flag VAT_A position-count a) (setq pz (vcomp g mem (+ pa (* 2 step)) type shift)))))
    (setq at (+ at (attr-bytes g vat 0) (attr-bytes g vat 1)))
    ;; the colours
    (when (/= (ldb (byte 2 13) vcd) 0)
      (let ((p (attr-place g 2 at)))
        (declare (type u64 p))
        (setq col0 (vcolor g (ldb (byte 1 32) p) (ldb (byte 32 0) p) (ldb (byte 3 14) a)))))
    (setq at (+ at (attr-bytes g vat 2)))
    (when (/= (ldb (byte 2 15) vcd) 0)
      (let ((p (attr-place g 3 at)))
        (declare (type u64 p))
        (setq col1 (vcolor g (ldb (byte 1 32) p) (ldb (byte 32 0) p) (ldb (byte 3 18) a)))))
    (setq at (+ at (attr-bytes g vat 3)))
    ;; the texture coordinates as the vertex has them
    (when (/= vcd-hi 0)
      (dotimes (n 8)
        (let ((tt (ldb (byte 2 (* 2 n)) vcd-hi)))
          (declare (type u8 tt))
          (when (/= tt 0)
            (let* ((p (attr-place g (+ 4 n) at)) (f (tex-format g vat n))
                   (mem (ldb (byte 1 32) p)) (pa (ldb (byte 32 0) p))
                   (type (ldb (byte 3 1) f)) (shift (ldb (byte 5 4) f)))
              (declare (type u64 p) (type (unsigned-byte 9) f) (type (unsigned-byte 1) mem) (type u32 pa)
                       (type (unsigned-byte 3) type) (type (unsigned-byte 5) shift))
              (setf (aref ts (* 2 n)) (vcomp g mem pa type shift))
              (when (logbitp 0 f) (setf (aref ts (+ (* 2 n) 1)) (vcomp g mem (+ pa (comp-bytes type)) type shift))))
            (setq at (+ at (attr-bytes g vat (+ 4 n))))))))
    ;; the transform
    (let* ((row (* 4 pmi))
           (ex (mtx-dot g row px py pz 1.0)) (ey (mtx-dot g (+ row 4) px py pz 1.0)) (ez (mtx-dot g (+ row 8) px py pz 1.0))
           (ortho (= (logand (gx-reg g PROJECTION_TYPE) 1) 1))
           (xc (if ortho (+ (* (projection 0) ex) (projection 1)) (+ (* (projection 0) ex) (* (projection 1) ez))))
           (yc (if ortho (+ (* (projection 2) ey) (projection 3)) (+ (* (projection 2) ey) (* (projection 3) ez))))
           (zc (+ (* (projection 4) ez) (projection 5)))
           (w (if ortho 1.0 (- ez)))
           (iw (if (= w 0.0) 0.0 (/ 1.0 w))))
      (declare (type u32 row) (type single-float ex ey ez xc yc zc w iw))
      (setf (aref (fl-vx g) slot) (- (+ (* xc iw (viewport 0)) (viewport 3)) 342.0)
            (aref (fl-vy g) slot) (- (+ (* yc iw (viewport 1)) (viewport 4)) 342.0)
            (aref (fl-vz g) slot) (+ (* zc iw (viewport 2)) (viewport 5))
            (aref (fl-vw g) slot) w
            (aref (fl-vc0 g) slot) (channel-color g 0 col0)
            (aref (fl-vc1 g) slot) (channel-color g 1 col1))
      ;; the texture coordinate generators
      (dotimes (n texgens)
        (let* ((info (gx-reg g TEXGEN n)) (kind (gx-field TEXGEN kind info)) (src (gx-field TEXGEN row info))
               (abc1 (gx-flag TEXGEN abc1 info))
               (sa 0.0) (sb 0.0) (sc 1.0)
               (o (+ (* 24 slot) (* 3 n))))
          (declare (type u32 info o) (type (unsigned-byte 3) kind) (type (unsigned-byte 5) src) (type single-float sa sb sc))
          (when (>= src 13) (gx-gap g +gap-texgen+))
          (if (or (= kind 2) (= kind 3))
              (let ((c (aref (fl-vc0 g) slot)))
                (declare (type u32 c))
                (when (= kind 3) (setq c (aref (fl-vc1 g) slot)))
                (setf (aref (fl-vt g) o) (/ (float (ch c 0) 1.0) 255.0)
                      (aref (fl-vt g) (+ o 1)) (/ (float (ch c 1) 1.0) 255.0)
                      (aref (fl-vt g) (+ o 2)) 1.0))
              (progn
                (cond ((= src 0) (setq sa px sb py sc pz))
                      ((and (>= src 5) (<= src 12))
                       (setq sa (aref ts (* 2 (- src 5))) sb (aref ts (+ (* 2 (- src 5)) 1))))
                      ((< src 5) (gx-gap g +gap-texgen+))
                      (t nil))
                (unless abc1 (setq sc 1.0))
                (let* ((mrow (* 4 (aref tmi n)))
                       (s (mtx-dot g mrow sa sb sc 1.0)) (tt (mtx-dot g (+ mrow 4) sa sb sc 1.0))
                       (q (if (gx-flag TEXGEN stq info) (mtx-dot g (+ mrow 8) sa sb sc 1.0) 1.0)))
                  (declare (type u32 mrow) (type single-float s tt q))
                  (when (= (logand (gx-reg g DUAL_TEXTURE) 1) 1)
                    (let* ((post (gx-reg g POST_TEXTURE n)) (prow (+ #x500 (* 4 (gx-field POST_TEXTURE row post)))))
                      (declare (type u32 post prow))
                      (when (gx-flag POST_TEXTURE normalize post)
                        (let ((len (sqrt (+ (* s s) (* tt tt) (* q q)))))
                          (declare (type single-float len))
                          (unless (= len 0.0) (setq s (/ s len) tt (/ tt len) q (/ q len)))))
                      (let ((s2 (mtx-dot g prow s tt q 1.0)) (t2 (mtx-dot g (+ prow 4) s tt q 1.0))
                            (q2 (mtx-dot g (+ prow 8) s tt q 1.0)))
                        (declare (type single-float s2 t2 q2))
                        (setq s s2 tt t2 q q2))))
                  (setf (aref (fl-vt g) o) s (aref (fl-vt g) (+ o 1)) tt (aref (fl-vt g) (+ o 2)) q))))))))
  nil)
