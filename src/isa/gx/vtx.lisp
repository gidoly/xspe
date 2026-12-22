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
;;;; The colour channels (XF 1009h their count, 100Ah-100Bh ambient 0 and 1,
;;;; 100Ch-100Dh material 0 and 1, 100Eh-100Fh colour 0 and 1, 1010h-1011h
;;;; alpha 0 and 1: bit 0 the material from the vertex, else from the material
;;;; register; bit 1 lighting; bits 2-5 lights 0-3, 11-14 lights 4-7; bit 6
;;;; ambient from the vertex, else from the ambient register; bits 7-8 diffuse
;;;; function: 0 none, 1 signed, 2 clamped). Lights sit at XF 600h + 16*n
;;;; (colour at +3, cos/dist atten at +4..+9, position at +10..+12, direction
;;;; at +13..+15). A vertex with no colour gives white.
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

(defun vat-a (g vat) (declare (type flipper g) (type (unsigned-byte 3) vat)) (cpr g (+ #x70 vat)))
(defun vat-b (g vat) (declare (type flipper g) (type (unsigned-byte 3) vat)) (cpr g (+ #x80 vat)))
(defun vat-c (g vat) (declare (type flipper g) (type (unsigned-byte 3) vat)) (cpr g (+ #x90 vat)))

(defun tex-format (g vat n)
  "texture coordinate N's count (bit 0), type (bits 1-3) and shift (bits 4-8) in vertex format VAT"
  (declare (type flipper g) (type (unsigned-byte 3) vat n))
  (let ((a (vat-a g vat)) (b (vat-b g vat)) (c (vat-c g vat)))
    (declare (type u32 a b c))
    (case n
      (0 (ldb (byte 9 21) a))
      (1 (ldb (byte 9 0) b))
      (2 (ldb (byte 9 9) b))
      (3 (ldb (byte 9 18) b))
      (4 (logior (ldb (byte 4 27) b) (ash (ldb (byte 5 0) c) 4)))
      (5 (ldb (byte 9 5) c))
      (6 (ldb (byte 9 14) c))
      (t (ldb (byte 9 23) c)))))

(defun attr-type (g attr)
  "the descriptor's type of attribute ATTR: 0 position, 1 normal, 2 3 the colours, 4-11 texture"
  (declare (type flipper g) (type (unsigned-byte 4) attr))
  (if (< attr 4)
      (ldb (byte 2 (+ 9 (* 2 attr))) (cpr g #x50))
      (ldb (byte 2 (* 2 (- attr 4))) (cpr g #x60))))

(defun direct-bytes (g vat attr)
  "the bytes attribute ATTR takes in the vertex when it is there whole"
  (declare (type flipper g) (type (unsigned-byte 3) vat) (type (unsigned-byte 4) attr))
  (let ((a (vat-a g vat)))
    (declare (type u32 a))
    (case attr
      (0 (* (+ 2 (ldb (byte 1 0) a)) (comp-bytes (ldb (byte 3 1) a))))
      (1 (* (if (logbitp 9 a) 9 3) (comp-bytes (ldb (byte 3 10) a))))
      (2 (color-bytes (ldb (byte 3 14) a)))
      (3 (color-bytes (ldb (byte 3 18) a)))
      (t (let ((f (tex-format g vat (- attr 4))))
           (declare (type (unsigned-byte 9) f))
           (* (+ 1 (ldb (byte 1 0) f)) (comp-bytes (ldb (byte 3 1) f))))))))

(defun attr-bytes (g vat attr)
  (declare (type flipper g) (type (unsigned-byte 3) vat) (type (unsigned-byte 4) attr))
  (let ((nbt3 (and (= attr 1) (logbitp 9 (vat-a g vat)) (logbitp 31 (vat-a g vat)))))
    (case (attr-type g attr)
      (0 0)
      (1 (direct-bytes g vat attr))
      (2 (if nbt3 3 1))
      (t (if nbt3 6 2)))))

(defun vertex-bytes (g vat)
  "a vertex's bytes in the stream for vertex format VAT"
  (declare (type flipper g) (type (unsigned-byte 3) vat))
  (let ((n (logcount (ldb (byte 9 0) (cpr g #x50)))))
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
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (i n) (setq v (wrap 32 (logior (ash v 8) (vbyte g mem (+ a i))))))
    v))

(defun vcomp (g mem a type shift)
  "a component of TYPE (u8 s8 u16 s16 f32) at A, divided by 2^SHIFT"
  (declare (type flipper g) (type (unsigned-byte 1) mem) (type u32 a) (type (unsigned-byte 3) type)
           (type (unsigned-byte 5) shift))
  (let ((scale (/ 1.0 (float (ash 1 shift) 1.0))))
    (declare (type single-float scale))
    (case type
      (0 (* (float (vbyte g mem a) 1.0) scale))
      (1 (* (float (sext 8 (vbyte g mem a)) 1.0) scale))
      (2 (* (float (vword g mem a 2) 1.0) scale))
      (3 (* (float (sext 16 (vword g mem a 2)) 1.0) scale))
      (t (bits-f32 (vword g mem a 4))))))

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
    (2 (+ #x100000000 (+ (cpr g (+ #xA0 attr)) (* (aref (fl-buf g) (logand at 255)) (cpr g (+ #xB0 attr))))))
    (t (+ #x100000000 (+ (cpr g (+ #xA0 attr)) (* (vword g 0 at 2) (cpr g (+ #xB0 attr))))))))

(defun mtx-dot (g row x y z w)
  "XF row ROW (four words) times (X Y Z W)"
  (declare (type flipper g) (type u32 row) (type single-float x y z w))
  (+ (* (xf-float g row) x) (* (xf-float g (+ row 1)) y) (* (xf-float g (+ row 2)) z) (* (xf-float g (+ row 3)) w)))

(defun norm-shift (type)
  (declare (type (unsigned-byte 3) type))
  (case type (0 7) (1 6) (2 15) (3 14) (t 0)))

(defun lit-byte (v)
  "clamp a normalized lighting channel float [0..1] to 0..255"
  (declare (type single-float v))
  (let ((c (cond ((< v 0.0) 0.0) ((> v 1.0) 1.0) (t v))))
    (declare (type single-float c))
    (clamp8 (the (signed-byte 64) (truncate (+ (* c 255.0) 0.5))))))

(defun channel-light (g ctrl amb mat nx ny nz)
  "lit RGBA channels from XF control CTRL, ambient AMB, material MAT, eye-space normal (NX NY NZ)"
  (declare (type flipper g) (type u32 ctrl amb mat) (type single-float nx ny nz))
  (let ((diff-fn (ldb (byte 2 7) ctrl))
        (mask (logior (ldb (byte 4 2) ctrl) (ash (ldb (byte 4 11) ctrl) 4)))
        (lr (/ (float (ch amb 0) 1.0) 255.0))
        (lg (/ (float (ch amb 1) 1.0) 255.0))
        (lb (/ (float (ch amb 2) 1.0) 255.0))
        (la (/ (float (ch amb 3) 1.0) 255.0)))
    (declare (type (unsigned-byte 2) diff-fn) (type (unsigned-byte 8) mask)
             (type single-float lr lg lb la))
    (dotimes (i 8)
      (when (logbitp i mask)
        (let* ((base (+ #x600 (* 16 i)))
               (lcol (aref (fl-xf g) (+ base 3)))
               (dx (xf-float g (+ base 13)))
               (dy (xf-float g (+ base 14)))
               (dz (xf-float g (+ base 15)))
               (dlen (sqrt (+ (* dx dx) (* dy dy) (* dz dz))))
               (dot 1.0))
          (declare (type u32 base lcol) (type single-float dx dy dz dlen dot))
          (when (/= diff-fn 0)
            (when (> dlen 0.0)
              (setq dx (/ dx dlen) dy (/ dy dlen) dz (/ dz dlen)))
            (setq dot (+ (* nx dx) (* ny dy) (* nz dz)))
            (when (and (= diff-fn 2) (< dot 0.0)) (setq dot 0.0)))
          (setq lr (+ lr (* dot (/ (float (ch lcol 0) 1.0) 255.0)))
                lg (+ lg (* dot (/ (float (ch lcol 1) 1.0) 255.0)))
                lb (+ lb (* dot (/ (float (ch lcol 2) 1.0) 255.0)))
                la (+ la (* dot (/ (float (ch lcol 3) 1.0) 255.0)))))))
    (rgba (lit-byte (* lr (/ (float (ch mat 0) 1.0) 255.0)))
          (lit-byte (* lg (/ (float (ch mat 1) 1.0) 255.0)))
          (lit-byte (* lb (/ (float (ch mat 2) 1.0) 255.0)))
          (lit-byte (* la (/ (float (ch mat 3) 1.0) 255.0))))))

(defun channel-color (g c vtx nx ny nz)
  "colour channel C (0 or 1) of a vertex whose colour is VTX and eye-space normal (NX NY NZ)"
  (declare (type flipper g) (type (unsigned-byte 1) c) (type u32 vtx) (type single-float nx ny nz))
  (let* ((cc (xr g (+ #x100E c))) (ac (xr g (+ #x1010 c)))
         (mat-r (xr g (+ #x100C c))) (amb-r (xr g (+ #x100A c)))
         (rgb (if (logbitp 1 cc)
                  (channel-light g cc (if (logbitp 6 cc) vtx amb-r) (if (logbitp 0 cc) vtx mat-r) nx ny nz)
                  (if (logbitp 0 cc) vtx mat-r)))
         (a (if (logbitp 1 ac)
                (channel-light g ac (if (logbitp 6 ac) vtx amb-r) (if (logbitp 0 ac) vtx mat-r) nx ny nz)
                (if (logbitp 0 ac) vtx mat-r))))
    (declare (type u32 cc ac mat-r amb-r rgb a))
    (logior (logand rgb #xFFFFFF00) (logand a #xFF))))

(defun gx-vertex (g vat slot)
  "the vertex in BUF, of vertex format VAT, transformed into SLOT"
  (declare (type flipper g) (type (unsigned-byte 3) vat) (type (unsigned-byte 2) slot))
  (let* ((vcd (cpr g #x50)) (a (vat-a g vat)) (at 0)
         (pmi (ldb (byte 6 0) (xr g #x1018)))
         (tmi (fl-tmi g)) (ts (fl-ts g))
         (px 0.0) (py 0.0) (pz 0.0) (nx 0.0) (ny 0.0) (nz 1.0) (col0 #xFFFFFFFF) (col1 #xFFFFFFFF))
    (declare (type u32 vcd a at) (type (unsigned-byte 6) pmi)
             (type single-float px py pz nx ny nz) (type u32 col0 col1))
    (dotimes (i 16) (setf (aref ts i) 0.0))
    ;; the texture matrices' indices from XF 1018h-1019h, then the vertex's own
    (dotimes (n 8)
      (setf (aref tmi n) (if (< n 4) (ldb (byte 6 (+ 6 (* 6 n))) (xr g #x1018)) (ldb (byte 6 (* 6 (- n 4))) (xr g #x1019)))))
    (when (logbitp 0 vcd) (setq pmi (ldb (byte 6 0) (aref (fl-buf g) 0)) at 1))
    (dotimes (n 8)
      (when (logbitp (+ 1 n) vcd)
        (setf (aref tmi n) (ldb (byte 6 0) (aref (fl-buf g) (logand at 255))))
        (setq at (+ at 1))))
    ;; the position
    (when (/= (attr-type g 0) 0)
      (let* ((p (attr-place g 0 at)) (mem (ldb (byte 1 32) p)) (pa (ldb (byte 32 0) p))
             (type (ldb (byte 3 1) a)) (shift (ldb (byte 5 4) a)) (step (comp-bytes type)))
        (declare (type u64 p) (type (unsigned-byte 1) mem) (type u32 pa step) (type (unsigned-byte 3) type)
                 (type (unsigned-byte 5) shift))
        (setq px (vcomp g mem pa type shift) py (vcomp g mem (+ pa step) type shift))
        (when (logbitp 0 a) (setq pz (vcomp g mem (+ pa (* 2 step)) type shift)))))
    (setq at (+ at (attr-bytes g vat 0)))
    ;; the normal
    (when (/= (attr-type g 1) 0)
      (let* ((p (attr-place g 1 at)) (mem (ldb (byte 1 32) p)) (pa (ldb (byte 32 0) p))
             (type (ldb (byte 3 10) a)) (nsh (norm-shift type)) (step (comp-bytes type)))
        (declare (type u64 p) (type (unsigned-byte 1) mem) (type u32 pa step) (type (unsigned-byte 3) type)
                 (type (unsigned-byte 5) nsh))
        (setq nx (vcomp g mem pa type nsh)
              ny (vcomp g mem (+ pa step) type nsh)
              nz (vcomp g mem (+ pa (* 2 step)) type nsh))))
    (setq at (+ at (attr-bytes g vat 1)))
    ;; the colours
    (dotimes (c 2)
      (when (/= (attr-type g (+ 2 c)) 0)
        (let* ((p (attr-place g (+ 2 c) at))
               (v (vcolor g (ldb (byte 1 32) p) (ldb (byte 32 0) p) (ldb (byte 3 (if (= c 0) 14 18)) a))))
          (declare (type u64 p) (type u32 v))
          (if (= c 0) (setq col0 v) (setq col1 v))))
      (setq at (+ at (attr-bytes g vat (+ 2 c)))))
    ;; the texture coordinates as the vertex has them
    (dotimes (n 8)
      (when (/= (attr-type g (+ 4 n)) 0)
        (let* ((p (attr-place g (+ 4 n) at)) (f (tex-format g vat n))
               (mem (ldb (byte 1 32) p)) (pa (ldb (byte 32 0) p))
               (type (ldb (byte 3 1) f)) (shift (ldb (byte 5 4) f)))
          (declare (type u64 p) (type (unsigned-byte 9) f) (type (unsigned-byte 1) mem) (type u32 pa)
                   (type (unsigned-byte 3) type) (type (unsigned-byte 5) shift))
          (setf (aref ts (* 2 n)) (vcomp g mem pa type shift))
          (when (logbitp 0 f) (setf (aref ts (+ (* 2 n) 1)) (vcomp g mem (+ pa (comp-bytes type)) type shift)))))
      (setq at (+ at (attr-bytes g vat (+ 4 n)))))
    ;; the transform
    (let* ((row (* 4 pmi))
           (nrow (+ #x400 pmi))
           (nz-any 0)
           (enx nx) (eny ny) (enz nz)
           (ex (mtx-dot g row px py pz 1.0)) (ey (mtx-dot g (+ row 4) px py pz 1.0)) (ez (mtx-dot g (+ row 8) px py pz 1.0))
           (ortho (= (logand (xr g #x1026) 1) 1))
           (xc (if ortho (+ (* (xr-float g #x1020) ex) (xr-float g #x1021)) (+ (* (xr-float g #x1020) ex) (* (xr-float g #x1021) ez))))
           (yc (if ortho (+ (* (xr-float g #x1022) ey) (xr-float g #x1023)) (+ (* (xr-float g #x1022) ey) (* (xr-float g #x1023) ez))))
           (zc (+ (* (xr-float g #x1024) ez) (xr-float g #x1025)))
           (w (if ortho 1.0 (- ez)))
           (iw (if (= w 0.0) 0.0 (/ 1.0 w))))
      (declare (type u32 row nrow nz-any) (type single-float enx eny enz ex ey ez xc yc zc w iw))
      (dotimes (k 9)
        (when (/= (aref (fl-xf g) (logand (+ nrow k) #x7FF)) 0) (setq nz-any 1)))
      (when (= nz-any 1)
        (let ((tx (+ (* (xf-float g nrow) nx) (* (xf-float g (+ nrow 1)) ny) (* (xf-float g (+ nrow 2)) nz)))
              (ty (+ (* (xf-float g (+ nrow 3)) nx) (* (xf-float g (+ nrow 4)) ny) (* (xf-float g (+ nrow 5)) nz)))
              (tz (+ (* (xf-float g (+ nrow 6)) nx) (* (xf-float g (+ nrow 7)) ny) (* (xf-float g (+ nrow 8)) nz))))
          (declare (type single-float tx ty tz))
          (setq enx tx eny ty enz tz)))
      (setf (aref (fl-vx g) slot) (- (+ (* xc iw (xr-float g #x101A)) (xr-float g #x101D)) 342.0)
            (aref (fl-vy g) slot) (- (+ (* yc iw (xr-float g #x101B)) (xr-float g #x101E)) 342.0)
            (aref (fl-vz g) slot) (+ (* zc iw (xr-float g #x101C)) (xr-float g #x101F))
            (aref (fl-vw g) slot) w
            (aref (fl-vc0 g) slot) (channel-color g 0 col0 enx eny enz)
            (aref (fl-vc1 g) slot) (channel-color g 1 col1 enx eny enz))
      ;; the texture coordinate generators
      (dotimes (n (min 8 (ldb (byte 4 0) (xr g #x103F))))
        (let* ((info (xr g (+ #x1040 n))) (kind (ldb (byte 3 4) info)) (src (ldb (byte 5 7) info))
               (abc1 (logbitp 2 info))
               (sa 0.0) (sb 0.0) (sc 1.0)
               (o (+ (* 24 slot) (* 3 n))))
          (declare (type u32 info o) (type (unsigned-byte 3) kind) (type (unsigned-byte 5) src) (type single-float sa sb sc))
          (cond ((= src 0) (setq sa px sb py sc pz))
                ((and (>= src 5) (<= src 12)) (setq sa (aref ts (* 2 (- src 5))) sb (aref ts (+ (* 2 (- src 5)) 1))))
                (t nil))
          (unless abc1 (setq sc 1.0))
          (if (or (= kind 2) (= kind 3))
              (let ((c (aref (fl-vc0 g) slot)))
                (declare (type u32 c))
                (when (= kind 3) (setq c (aref (fl-vc1 g) slot)))
                (setf (aref (fl-vt g) o) (/ (float (ch c 0) 1.0) 255.0)
                      (aref (fl-vt g) (+ o 1)) (/ (float (ch c 1) 1.0) 255.0)
                      (aref (fl-vt g) (+ o 2)) 1.0))
              (let* ((mrow (* 4 (aref tmi n)))
                     (s (mtx-dot g mrow sa sb sc 1.0)) (tt (mtx-dot g (+ mrow 4) sa sb sc 1.0))
                     (q (if (logbitp 1 info) (mtx-dot g (+ mrow 8) sa sb sc 1.0) 1.0)))
                (declare (type u32 mrow) (type single-float s tt q))
                (when (= (logand (xr g #x1012) 1) 1)
                  (let* ((post (xr g (+ #x1050 n))) (prow (+ #x500 (* 4 (ldb (byte 6 0) post)))))
                    (declare (type u32 post prow))
                    (when (logbitp 8 post)
                      (let ((len (sqrt (+ (* s s) (* tt tt) (* q q)))))
                        (declare (type single-float len))
                        (unless (= len 0.0) (setq s (/ s len) tt (/ tt len) q (/ q len)))))
                    (let ((s2 (mtx-dot g prow s tt q 1.0)) (t2 (mtx-dot g (+ prow 4) s tt q 1.0))
                          (q2 (mtx-dot g (+ prow 8) s tt q 1.0)))
                      (declare (type single-float s2 t2 q2))
                      (setq s s2 tt t2 q q2))))
                (setf (aref (fl-vt g) o) s (aref (fl-vt g) (+ o 1)) tt (aref (fl-vt g) (+ o 2)) q)))))))
  nil)
