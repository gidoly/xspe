;;;; geom.lisp - host-agnostic RDP geometry, attribute planes, tile axes, and combiner/blender eval.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Pure N64 RDP decomposition helpers extracted from the fixed-function rasterizer semantics so any
;;;; host backend can drive triangles, attribute slopes, TMEM texels, and combiner/blender samples
;;;; without duplicating RDP math:
;;;;   - geometry:   WALK-EDGES trapezoid decomposition into up to 4 triangles (*RDP-TRI*, *RDP-TRIS*)
;;;;   - planes:     per-pixel attribute start and d/dx, d/dy slopes (R G B A S T W Z) and texel windows
;;;;   - tiles:      power-of-two wrap/mirror/clamp axis sizing, coordinate mapping, TMEM load ranges
;;;;   - combiner:   2-cycle RDP combiner sample evaluation and texel baking over 8-input vectors
;;;;   - blender:    1/2-cycle RDP blender sample evaluation on a scratch RDP (5-bit channel output)

(in-package :isa.rdp)

;;; ---- geometry (WALK-EDGES trapezoids -> up to 4 triangles) ---------------------------------------

(declaim (type (simple-array s64 (24)) *rdp-tri*)
         (type u8 *rdp-tris*)
         (type s64 *rdp-p-start* *rdp-p-ddx* *rdp-p-ddy*)
         (type s32 *rdp-wfirst* *rdp-wcount*)
         (type (simple-array s32 (12)) *rdp-axis*)
         (type u64 *rdp-tmem-a0* *rdp-tmem-a1*))
(defvar *rdp-tri* (make-array 24 :element-type '(signed-byte 64) :initial-element 0))
(defvar *rdp-tris* 0) (defvar *rdp-p-start* 0) (defvar *rdp-p-ddx* 0) (defvar *rdp-p-ddy* 0)
(defvar *rdp-wfirst* 0) (defvar *rdp-wcount* 0)
(defvar *rdp-axis* (make-array 12 :element-type '(signed-byte 32) :initial-element 0))
(defvar *rdp-tmem-a0* 0) (defvar *rdp-tmem-a1* 0)

(defun rdp-edge-x (x0 k0 dxdy k)
  "an edge's X (16 fraction bits) at K (64ths of a quarter row): X0 at quarter row K0, DXDY per row"
  (declare (type s64 x0 k0 dxdy k))
  (+ (rdp-edge-align x0) (ash (* (- k (* 64 k0)) (rdp-edge-step dxdy)) -6)))

(defun rdp-minor-x (px m k)
  "the minor edge's X at K: M 0 edge XM (from YH), 1 XL (from YM)"
  (declare (type rpx px) (type u8 m) (type s64 k))
  (if (= m 0)
      (rdp-edge-x (px-e-xm px) (px-e-ystart px) (px-e-dxmdy px) k)
      (rdp-edge-x (px-e-xl px) (min (max (px-e-ym px) (px-e-yh px)) (px-e-yl px)) (px-e-dxldy px) k)))

(defun rdp-major-x (px k)
  (declare (type rpx px) (type s64 k))
  (rdp-edge-x (px-e-xh px) (px-e-ystart px) (px-e-dxhdy px) k))

(defun rdp-push-tri (x0 k0 x1 k1 x2 k2)
  (declare (type s64 x0 k0 x1 k1 x2 k2))
  (let ((o (* 6 *rdp-tris*)))
    (setf (aref *rdp-tri* o) x0 (aref *rdp-tri* (+ o 1)) k0 (aref *rdp-tri* (+ o 2)) x1
          (aref *rdp-tri* (+ o 3)) k1 (aref *rdp-tri* (+ o 4)) x2 (aref *rdp-tri* (+ o 5)) k2)
    (setq *rdp-tris* (+ *rdp-tris* 1))
    nil))

(defun rdp-quad (px m k0 k1)
  (declare (type rpx px) (type u8 m) (type s64 k0 k1))
  (rdp-push-tri (rdp-major-x px k0) k0 (rdp-minor-x px m k0) k0 (rdp-minor-x px m k1) k1)
  (rdp-push-tri (rdp-major-x px k0) k0 (rdp-minor-x px m k1) k1 (rdp-major-x px k1) k1))

(defun rdp-segment (px m k0 k1 sign)
  (declare (type rpx px) (type u8 m) (type s64 k0 k1 sign))
  (let ((d0 (* sign (- (rdp-minor-x px m k0) (rdp-major-x px k0))))
        (d1 (* sign (- (rdp-minor-x px m k1) (rdp-major-x px k1)))))
    (declare (type s64 d0 d1))
    (cond ((and (< d0 0) (< d1 0)) nil)
          ((and (>= d0 0) (>= d1 0)) (rdp-quad px m k0 k1))
          (t
           ;; crossed quarter rows clipped to a sixteenth of a row past/before the crossing sample
           (let ((kc (+ k0 (floor (* d0 (- k1 k0)) (- d0 d1)))))
             (declare (type s64 kc))
             (if (>= d0 0)
                 (let ((ke (min k1 (+ (* 256 (floor kc 256)) 16))))
                   (when (> ke k0) (rdp-quad px m k0 ke)))
                 (let ((ks (max k0 (- (* 256 (- (floor (- -1 kc) 256))) 16))))
                   (when (< ks k1) (rdp-quad px m ks k1)))))))))

(defun rdp-polygon-triangles (px)
  "decompose PX's edges into up to 4 triangles in *RDP-TRI* (*RDP-TRIS*), clipping crossed rows"
  (declare (type rpx px))
  (let* ((yh (px-e-yh px)) (yl (px-e-yl px))
         (ym (min (max (px-e-ym px) yh) yl))
         (sign (if (= (px-flip px) 1) 1 -1)))
    (setq *rdp-tris* 0)
    (when (> ym yh) (rdp-segment px 0 (* 64 yh) (* 64 ym) sign))
    (when (> yl ym) (rdp-segment px 1 (* 64 ym) (* 64 yl) sign))
    nil))

;;; ---- attribute planes ----------------------------------------------------------------------------

(defun rdp-plane-dy (px i)
  "attribute I's step per row, times 65536"
  (declare (type rpx px) (type u8 i))
  (- (* (aref (px-e-de px) i) 65536) (* (aref (px-e-dx px) i) (px-e-dxhdy px))))

(defun rdp-plane-at (px i x y)
  "attribute I's (0-3 R G B A, 4-6 S T W, 7 Z) value times 65536 at pixel corner (X, Y)"
  (declare (type rpx px) (type u8 i) (type s64 x y))
  (let ((dx (aref (px-e-dx px) i)))
    (+ (* (aref (px-e-v px) i) 65536) (* dx (- (* x 65536) (px-e-xh px)))
       (* (rdp-plane-dy px i) (- y (ash (px-e-ystart px) -2))))))

(defun rdp-plane-scale (px i x y shift mul)
  "*RDP-P-START*, *RDP-P-DDX*, *RDP-P-DDY* of attribute I at (X, Y), times MUL / 2^SHIFT"
  (declare (type rpx px) (type u8 i shift) (type s64 x y mul))
  (setq *rdp-p-start* (ash (* mul (rdp-plane-at px i x y)) (- (+ shift 16)))
        *rdp-p-ddx* (ash (* mul (aref (px-e-dx px) i)) (- shift))
        *rdp-p-ddy* (ash (* mul (rdp-plane-dy px i)) (- (+ shift 16))))
  nil)

(defun rdp-mul-shr (a b s)
  "floor (A * B / 2^S), splitting B so no intermediate product exceeds 64 bits"
  (declare (type s64 a b) (type u8 s))
  (let ((bh (ash b -16)) (bl (logand b #xFFFF)))
    (ash (+ (* a bh) (ash (* a bl) -16)) (- 16 s))))

(defun rdp-tex-plane-scale (px i x y persp shift sl lod)
  "S (I 4) or T (5) plane at (X, Y) in 14.18 level-0 texels (2^LOD per texel), shifted by SHIFT,
   offset by SL (10.2), optionally divided by W (PERSP 1)"
  (declare (type rpx px) (type u8 i persp shift lod) (type s64 x y sl))
  (let* ((sh (if (< shift 11) shift (- shift 16))) (sl (ash sl lod))
         (sv (rdp-plane-at px i x y)) (sdx (aref (px-e-dx px) i)) (sdy (rdp-plane-dy px i)))
    (declare (type s32 sh) (type s64 sv sdx sdy))
    (macrolet ((st (v n) `(ash (ash ,v (- sh)) (- lod ,n))))
      (if (= persp 1)
          (setq *rdp-p-start* (- (st sv 20) (rdp-mul-shr sl (rdp-plane-at px 6 x y) 32))
                *rdp-p-ddx* (- (st sdx 4) (rdp-mul-shr sl (aref (px-e-dx px) 6) 16))
                *rdp-p-ddy* (- (st sdy 20) (rdp-mul-shr sl (rdp-plane-dy px 6) 32)))
          (setq *rdp-p-start* (- (st sv 19) (ash sl 16))
                *rdp-p-ddx* (st sdx 3)
                *rdp-p-ddy* (st sdy 19))))
    nil))

(defun rdp-tex-window (r px i x0 y0 x1 y1 bilinear)
  "non-perspective texel range relative to SL/TL over box [X0..X1) x [Y0..Y1) -> *RDP-WFIRST*, *RDP-WCOUNT*"
  (declare (type rdp r) (type rpx px) (type u8 i bilinear) (type s32 x0 y0 x1 y1))
  (let* ((tile (px-tile px))
         (shift (if (= i 5) (aref (rdp-t-shift-t r) tile) (aref (rdp-t-shift-s r) tile)))
         (sl (if (= i 5) (aref (rdp-t-tl r) tile) (aref (rdp-t-sl r) tile)))
         (lo0 #x7FFFFFFFFFFF) (lo1 #x7FFFFFFFFFFF) (hi0 (- #x7FFFFFFFFFFF)) (hi1 (- #x7FFFFFFFFFFF)))
    (declare (type s64 lo0 lo1 hi0 hi1))
    (dotimes (c 4)
      (rdp-tex-plane-scale px i
                           (if (logbitp 0 c) (- x1 1) x0)
                           (if (logbitp 1 c) (- y1 1) y0)
                           0 shift sl 0)
      (let ((a (ash *rdp-p-start* -18)) (b (ash (+ *rdp-p-start* *rdp-p-ddx* *rdp-p-ddy*) -18)))
        (setq lo0 (min lo0 a) hi0 (max hi0 a) lo1 (min lo1 b) hi1 (max hi1 b))))
    (let* ((lo (min lo0 hi1)) (hi (max hi0 hi1)))
      (setq *rdp-wfirst* lo *rdp-wcount* (+ (- hi lo) (if (= bilinear 1) 2 1)))
      nil)))

;;; ---- tile axes, coordinates, texels, and TMEM load ranges ----------------------------------------

(defun rdp-pow2 (n)
  (declare (type s32 n))
  (let ((w 1))
    (declare (type s32 w))
    (loop while (< w n) do (setq w (* w 2)))
    w))

(defun rdp-tile-axis (r tile ta copy wfirst wcount max-dim)
  "fill *RDP-AXIS* for S (TA 0) or T (1) of TILE; -> 1 if size exceeds MAX-DIM, else 0"
  (declare (type rdp r) (type u8 tile ta copy) (type s32 wfirst wcount max-dim))
  (macrolet ((ax (s-acc t-acc) `(aref (if (= ta 1) (,t-acc r) (,s-acc r)) tile)))
    (let* ((mask (ax rdp-t-mask-s rdp-t-mask-t))
           (mirror (ax rdp-t-mirror-s rdp-t-mirror-t))
           (clamp (and (= copy 0) (or (= 1 (ax rdp-t-clamp-s rdp-t-clamp-t)) (= mask 0))))
           (lo (ax rdp-t-sl rdp-t-tl)) (hi (ax rdp-t-sh rdp-t-th))
           (ext (max 0 (- (ash hi -2) (ash lo -2)))) (off 0) (size 0) (o (* 6 ta)))
      (declare (type s32 ext off size))
      (cond ((and clamp (or (<= ext (- max-dim 1)) (= wcount 0))) (setq size (rdp-pow2 (+ ext 1))))
            (clamp
             (let ((a (min (max wfirst 0) ext)) (b (min (max (+ wfirst wcount -1) 0) ext)))
               (setq off a size (rdp-pow2 (+ (- b a) 1)))))
            ((> mask 0) (setq size (ash 1 (+ (min mask 10) (if (= mirror 1) 1 0)))))
            ((> wcount 0) (setq off wfirst size (rdp-pow2 wcount)))
            (t (setq size (* 2 max-dim))))
      (setf (aref *rdp-axis* o) size (aref *rdp-axis* (+ o 1)) (if clamp 1 0) (aref *rdp-axis* (+ o 2)) mask
            (aref *rdp-axis* (+ o 3)) mirror (aref *rdp-axis* (+ o 4)) ext (aref *rdp-axis* (+ o 5)) off)
      (if (> size max-dim) 1 0))))

(defun rdp-tile-coord (ta u)
  "RDP texel coordinate for normalized U on axis TA (0 S, 1 T)"
  (declare (type u8 ta) (type s32 u))
  (let* ((o (* 6 ta)) (u (+ u (aref *rdp-axis* (+ o 5))))
         (x (if (= (aref *rdp-axis* (+ o 1)) 1) (min (max u 0) (aref *rdp-axis* (+ o 4))) u)) (d 0))
    (declare (type s32 x d))
    (mask-coord x d (aref *rdp-axis* (+ o 2)) (aref *rdp-axis* (+ o 3)) nil)))

(defmacro rdp-pack-abgr8 (&rest chs)
  (let* ((f (texfmt-find 'rdp-abgr8)) (w (first (core::tf-words f))) (hi (first w)) (parts nil))
    (dolist (fl (rest w) `(logior ,@(nreverse parts)))
      (setq hi (- hi (second fl)))
      (let* ((k (position (symbol-name (first fl)) (core::tf-channels f) :test (lambda (n c) (and (symbolp c) (string= n (symbol-name c))))))
             (m (and k `(logand ,(nth k chs) ,(1- (ash 1 (second fl)))))))
        (when m (push (if (= hi 0) m `(ash ,m ,hi)) parts))))))

(defun rdp-tile-texel (r tile u v)
  "RDP texel at (U, V) of TILE packed as RDP-ABGR8 (R G B A from low byte)"
  (declare (type rdp r) (type u8 tile) (type s32 u v))
  (fetch-point r tile u v (other-bit r 47) 0)
  (let ((tp (px-tp (rdp-px r))))
    (rdp-pack-abgr8 (aref tp 0) (aref tp 1) (aref tp 2) (aref tp 3))))

(defun rdp-tile-differs (r tile)
  "non-nil when tile (TILE + 1) mod 8 differs from TILE"
  (declare (type rdp r) (type u8 tile))
  (let ((n (logand (+ tile 1) 7)))
    (macrolet ((d (acc) `(/= (aref (,acc r) tile) (aref (,acc r) n))))
      (or (d rdp-t-format) (d rdp-t-size) (d rdp-t-line) (d rdp-t-tmem) (d rdp-t-palette)
          (d rdp-t-mask-t) (d rdp-t-mask-s) (d rdp-t-shift-s) (d rdp-t-shift-t) (d rdp-t-sl) (d rdp-t-tl)))))

(defmacro with-rdp-fields ((insn word &rest fields) &body body)
  `(let ,(mapcar (lambda (f) `(,f (ldb ,(insn-field-byte 'rdp insn f) ,word))) fields) ,@body))

(defun rdp-tmem-load-range (r w kind)
  "conservative RDRAM byte interval [*RDP-TMEM-A0*, *RDP-TMEM-A1*) read by TMEM load W (KIND 0 TLUT, 1 Block, 2 Tile)"
  (declare (type rdp r) (type u64 w) (type u8 kind))
  (with-rdp-fields (load-tile w sl tl sh th)
    (let ((stride (ash (* (rdp-ti-width r) (ash 4 (rdp-ti-size r))) -3)) (base (rdp-ti-addr r)))
      (declare (type u64 sl tl sh th stride base))
      (if (= kind 1)
          (setq *rdp-tmem-a0* (+ base (* tl stride))
                *rdp-tmem-a1* (+ *rdp-tmem-a0* (* (+ (- sh (min sh sl)) 1) 8) 8))
          (setq *rdp-tmem-a0* (+ base (* (ash tl -2) stride))
                *rdp-tmem-a1* (+ base (* (+ (ash th -2) 1) stride) 8)))
      nil)))

;;; ---- combiner & blender pure sample evaluation ---------------------------------------------------

(defconstant +rdp-in-tx+ 0) (defconstant +rdp-in-ta+ 1) (defconstant +rdp-in-sh+ 2) (defconstant +rdp-in-sa+ 3)
(defconstant +rdp-in-k0+ 4) (defconstant +rdp-in-k0a+ 5) (defconstant +rdp-in-k1+ 6) (defconstant +rdp-in-k1a+ 7)
(defconstant +rdp-reads-tx+ 1) (defconstant +rdp-reads-ta+ 2) (defconstant +rdp-reads-sh+ 4) (defconstant +rdp-reads-sa+ 8)
(defconstant +rdp-reads-texel+ 16)
(defconstant +rdp-cc-both+ 0) (defconstant +rdp-cc-one+ 1) (defconstant +rdp-cc-first+ 2) (defconstant +rdp-cc-second+ 3)
(defconstant +rdp-cc-ok+ 0) (defconstant +rdp-cc-err-noise+ 1) (defconstant +rdp-cc-err-key+ 2) (defconstant +rdp-cc-err-input+ 3)

(declaim (type (simple-array s32 (8)) *rdp-cc-in*)
         (type (simple-array u8 (3)) *rdp-alpha-names*)
         (type u8 *rdp-alpha-count* *rdp-cc-why* *rdp-cc-reads* *rdp-comb-res* *rdp-placement* *rdp-cc-mode*
               *rdp-comb-r* *rdp-comb-ar* *rdp-cc-rc* *rdp-cc-ra*)
         (type s32 *rdp-comb* *rdp-comb-a* *rdp-cc-c* *rdp-cc-a*)
         (type rdp *rdp-brdp*))
(defvar *rdp-cc-in* (make-array 8 :element-type '(signed-byte 32) :initial-element 0))
(defvar *rdp-alpha-names* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *rdp-alpha-count* 0) (defvar *rdp-placement* 0) (defvar *rdp-cc-mode* 0)
(defvar *rdp-cc-why* 0) (defvar *rdp-cc-reads* 0)
(defvar *rdp-comb* 0) (defvar *rdp-comb-a* 0) (defvar *rdp-comb-r* 0) (defvar *rdp-comb-ar* 0)
(defvar *rdp-comb-res* 0)
(defvar *rdp-cc-c* 0) (defvar *rdp-cc-a* 0) (defvar *rdp-cc-rc* 0) (defvar *rdp-cc-ra* 0)
(defvar *rdp-brdp* (make-rdp))

(defmacro define-rdp-cc-select ()
  "Derive RDP-CC-SELECT bitfield extraction from DEFINSN RDP SET-COMBINE."
  (flet ((arms (fields)
           (loop for f in fields for i from 0
                 collect `(,(if (= i 7) 't i)
                           (,(if (< i 4) 'rgb-in 'alpha-in) ,(mod i 4) (ldb ,(insn-field-byte 'rdp 'set-combine f) cm))))))
    `(defun rdp-cc-select (cm cycle i)
       "bank place of input I (0-3 colour A B C D, 4-7 alpha) of combine word CM's cycle CYCLE"
       (declare (type u64 cm) (type u8 cycle i))
       (if (= cycle 0)
           (case i ,@(arms '(a0 b0 c0 d0 aa0 ab0 ac0 ad0)))
           (case i ,@(arms '(a1 b1 c1 d1 aa1 ab1 ac1 ad1)))))))
(define-rdp-cc-select)

(defun rdp-alpha-names (cm two)
  "*RDP-ALPHA-NAMES*: alpha constants read by CM in first-read order (0 prim, 1 env, 2 prim-lod-frac)"
  (declare (type u64 cm) (type u8 two))
  (setq *rdp-alpha-count* 0)
  (loop for cycle from (if (= two 1) 0 1) to 1 do
    (dotimes (i 8)
      (let* ((k (rdp-cc-select cm cycle i))
             (name (cond ((= k +cc-prim-a+) 0) ((= k +cc-env-a+) 1) ((= k +cc-prim-lod-frac+) 2)
                         ((and (>= i 4) (= k +cc-prim+)) 0) ((and (>= i 4) (= k +cc-env+)) 1) (t 3)))
             (seen 0))
        (dotimes (j *rdp-alpha-count*) (when (= (aref *rdp-alpha-names* j) name) (setq seen 1)))
        (when (and (< name 3) (= seen 0))
          (setf (aref *rdp-alpha-names* *rdp-alpha-count*) name)
          (setq *rdp-alpha-count* (+ *rdp-alpha-count* 1))))))
  *rdp-alpha-count*)

(defun rdp-cc-const (name value)
  (declare (type u8 name) (type s32 value))
  (let ((at 3) (swap (logand *rdp-placement* 1)))
    (dotimes (j (min *rdp-alpha-count* 2)) (when (= (aref *rdp-alpha-names* j) name) (setq at j)))
    (cond ((= at 3) value)
          ((= (logxor at swap) 0) (aref *rdp-cc-in* +rdp-in-k0a+))
          (t (aref *rdp-cc-in* +rdp-in-k1a+)))))

(defmacro cc-case (key &rest clauses)
  `(case ,key ,@(mapcar (lambda (cl) (cons (let ((k (car cl))) (cond ((eq k t) t) ((consp k) (mapcar #'symbol-value k)) (t (symbol-value k)))) (cdr cl))) clauses)))

(defun rdp-cc-in (r k alpha)
  (declare (type rdp r) (type u8 k alpha))
  (let ((prim (ldb (byte 8 0) (rdp-prim r))) (env (ldb (byte 8 0) (rdp-env r)))
        (lod (rdp-prim-lod-frac r)) (second (= *rdp-cc-mode* +rdp-cc-second+))
        (pk1 (logbitp 1 *rdp-placement*)))
    (setq *rdp-cc-reads* 0)
    (macrolet ((rd (bits idx) `(progn (setq *rdp-cc-reads* ,bits) (aref *rdp-cc-in* ,idx))))
      (cc-case k
        (+cc-combined+ (setq *rdp-cc-reads* (if (= alpha 1) *rdp-comb-ar* *rdp-comb-r*)) (if (= alpha 1) *rdp-comb-a* *rdp-comb*))
        ((+cc-tex0+ +cc-tex1+)
         (cond (second (setq *rdp-cc-reads* +rdp-reads-texel+) 0)
               ((= alpha 1) (rd +rdp-reads-ta+ +rdp-in-ta+)) (t (rd +rdp-reads-tx+ +rdp-in-tx+))))
        (+cc-prim+ (if (= alpha 1) (rdp-cc-const 0 prim) (aref *rdp-cc-in* (if pk1 +rdp-in-k1+ +rdp-in-k0+))))
        (+cc-env+ (if (= alpha 1) (rdp-cc-const 1 env) (aref *rdp-cc-in* (if pk1 +rdp-in-k0+ +rdp-in-k1+))))
        (+cc-shade+ (if (= alpha 1) (rd +rdp-reads-sa+ +rdp-in-sa+) (rd +rdp-reads-sh+ +rdp-in-sh+)))
        (+cc-one+ 256)
        ((+cc-zero+ +cc-lod-frac+) 0)
        (+cc-noise+ (setq *rdp-cc-why* +rdp-cc-err-noise+) 0)
        ((+cc-key-center+ +cc-key-scale+) (when (= alpha 0) (setq *rdp-cc-why* +rdp-cc-err-key+)) 0)
        (+cc-k4+ (sign9 (aref (rdp-convert r) 4)))
        (+cc-k5+ (sign9 (aref (rdp-convert r) 5)))
        (+cc-combined-a+ (setq *rdp-cc-reads* *rdp-comb-ar*) *rdp-comb-a*)
        ((+cc-tex0-a+ +cc-tex1-a+)
         (if second (progn (setq *rdp-cc-reads* +rdp-reads-texel+) 0) (rd +rdp-reads-ta+ +rdp-in-ta+)))
        (+cc-prim-a+ (rdp-cc-const 0 prim))
        (+cc-env-a+ (rdp-cc-const 1 env))
        (+cc-shade-a+ (rd +rdp-reads-sa+ +rdp-in-sa+))
        (+cc-prim-lod-frac+ (rdp-cc-const 2 lod))
        (t (setq *rdp-cc-why* +rdp-cc-err-input+) 0)))))

(defun rdp-cc-clamp9 (v) (declare (type s32 v)) (aref *clamp9* (logand v #x1FF)))

(defun rdp-cc-term (r k alpha s9)
  (declare (type rdp r) (type u8 k alpha s9))
  (let* ((v (rdp-cc-in r k alpha))
         (res (and (= *rdp-comb-res* 1) (or (= k +cc-combined+) (= k +cc-combined-a+)))))
    (declare (type s32 v))
    (if (= alpha 1)
        (setq *rdp-cc-ra* (logior *rdp-cc-ra* *rdp-cc-reads*))
        (setq *rdp-cc-rc* (logior *rdp-cc-rc* *rdp-cc-reads*)))
    (cond ((not res) v) ((= s9 1) (sign9 v)) (t (- v (* 512 (ash (+ v 128) -9)))))))

(defun rdp-cc-cycle (r cm cycle)
  (declare (type rdp r) (type u64 cm) (type u8 cycle))
  (setq *rdp-cc-rc* 0 *rdp-cc-ra* 0)
  (macrolet ((eval-ch (off alpha)
               `(let ((a (rdp-cc-term r (rdp-cc-select cm cycle ,off) ,alpha 0))
                      (b (rdp-cc-term r (rdp-cc-select cm cycle ,(+ off 1)) ,alpha 0))
                      (c (rdp-cc-term r (rdp-cc-select cm cycle ,(+ off 2)) ,alpha 1))
                      (d (rdp-cc-term r (rdp-cc-select cm cycle ,(+ off 3)) ,alpha 0)))
                  (declare (type s32 a b c d))
                  (logand (ash (+ (* (- a b) c) (* 256 d) 128) -8) #x1FF))))
    (setq *rdp-cc-c* (eval-ch 0 0) *rdp-cc-a* (eval-ch 4 1)))
  nil)

(defun rdp-cc-run (r cm mode)
  (declare (type rdp r) (type u64 cm) (type u8 mode))
  (setq *rdp-cc-mode* mode)
  (if (= mode +rdp-cc-second+)
      (setq *rdp-comb* (aref *rdp-cc-in* +rdp-in-tx+) *rdp-comb-a* (aref *rdp-cc-in* +rdp-in-ta+)
            *rdp-comb-r* +rdp-reads-tx+ *rdp-comb-ar* +rdp-reads-ta+ *rdp-comb-res* 0)
      (setq *rdp-comb* 0 *rdp-comb-a* 0 *rdp-comb-r* 0 *rdp-comb-ar* 0 *rdp-comb-res* 0))
  (when (or (= mode +rdp-cc-both+) (= mode +rdp-cc-first+))
    (rdp-cc-cycle r cm 0)
    (setq *rdp-comb* *rdp-cc-c* *rdp-comb-a* *rdp-cc-a* *rdp-comb-r* *rdp-cc-rc* *rdp-comb-ar* *rdp-cc-ra*
          *rdp-comb-res* 1))
  (unless (= mode +rdp-cc-first+)
    (rdp-cc-cycle r cm 1))
  nil)

(defun rdp-cc-slot-in (r i)
  "populate *RDP-CC-IN* K0/K0A/K1/K1A for channel I (0 R .. 3 A) under *RDP-PLACEMENT*"
  (declare (type rdp r) (type u8 i))
  (let ((sh (- 24 (* 8 (min i 2)))) (k1 (logbitp 1 *rdp-placement*)))
    (setf (aref *rdp-cc-in* +rdp-in-k0+) (ldb (byte 8 sh) (if k1 (rdp-env r) (rdp-prim r)))
          (aref *rdp-cc-in* +rdp-in-k1+) (ldb (byte 8 sh) (if k1 (rdp-prim r) (rdp-env r)))
          (aref *rdp-cc-in* +rdp-in-k0a+) 0 (aref *rdp-cc-in* +rdp-in-k1a+) 0)
    (dotimes (j (min *rdp-alpha-count* 2))
      (let ((name (aref *rdp-alpha-names* j))
            (to (if (= (logxor j (logand *rdp-placement* 1)) 0) +rdp-in-k0a+ +rdp-in-k1a+)))
        (setf (aref *rdp-cc-in* to) (case name
                                      (0 (ldb (byte 8 0) (rdp-prim r)))
                                      (1 (ldb (byte 8 0) (rdp-env r)))
                                      (t (rdp-prim-lod-frac r))))))
    nil))

(defun rdp-cc-bake-texel (r c placement bake target-shade)
  "evaluate RDP combiner bake on packed RGBA texel C (BAKE: 1 all, 2 first-cycle, 3 shaded-at-255)"
  (declare (type rdp r) (type u32 c) (type u8 placement bake target-shade))
  (let* ((cm (rdp-combine r)) (two (= (other-bits r 53 52) +cycle-2+)) (out 0))
    (declare (type u32 out))
    (setq *rdp-placement* placement)
    (rdp-alpha-names cm (if two 1 0))
    (dotimes (i 4)
      (rdp-cc-slot-in r i)
      (setf (aref *rdp-cc-in* +rdp-in-tx+) (ldb (byte 8 (* 8 i)) c)
            (aref *rdp-cc-in* +rdp-in-ta+) (ldb (byte 8 24) c)
            (aref *rdp-cc-in* +rdp-in-sh+) (if (= bake 3) 255 0)
            (aref *rdp-cc-in* +rdp-in-sa+) (if (= bake 3) 255 0))
      (rdp-cc-run r cm (cond ((= bake 2) +rdp-cc-first+) (two +rdp-cc-both+) (t +rdp-cc-one+)))
      (let ((v (if (= i 3) *rdp-cc-a* *rdp-cc-c*)))
        (declare (type s32 v))
        (setq v (if (= bake 2) (min 255 (max 0 v)) (rdp-cc-clamp9 v)))
        (when (and (= i 3) (/= bake 2) (= target-shade 1)) (setq v 0))
        (setq out (logior out (ash v (* 8 i))))))
    out))

(defun rdp-guest-blend-init (r)
  "prepare scratch RDP *RDP-BRDP* with R's blender modes for sample evaluation"
  (declare (type rdp r))
  (let ((s *rdp-brdp*))
    (setf (rdp-other-modes s) (rdp-other-modes r) (rdp-blend s) (rdp-blend r)
          (rdp-fog s) (rdp-fog r) (rdp-combine s) #xFFFFFFFFFFFFFF (rdp-ci-size s) +siz-16+)
    (px-init s 0 0)
    nil))

(defun rdp-guest-blend (p pa sa m5)
  "evaluate scratch RDP blender on one channel (P, PA, SA, 5-bit stored M5) -> 5-bit output"
  (declare (type u8 p pa sa m5))
  (let* ((s *rdp-brdp*) (px (rdp-px s)) (bl (px-bl px)) (bm (px-blm px))
         (two (= (px-cycle px) +cycle-2+)) (last (if two 1 0)) (k (* 4 last)) (out 0))
    (declare (type s32 out))
    (set-colour bl 0 p p p pa)
    (set-colour bl (* 4 +bl-mem+) (ash m5 3) (ash m5 3) (ash m5 3) #xE0)
    (setf (px-shade-a px) sa (px-zsa px) 0 (px-zsb px) 0)
    (when two
      (blend-cycle s 0 0 (* 4 +bl-blended+))
      (setf (aref bl (+ (* 4 +bl-blended+) 3)) (aref bl 3)))
    (if (or (= (px-force-blend px) 0) (and (= (px-partial-reject px) 1) (>= (aref bl 3) #xFF)))
        (setq out (aref bl (blend-source bm k 0 last)))
        (progn (blend-cycle s last 0 (* 4 +bl-out+))
               (setq out (aref bl (* 4 +bl-out+)))))
    (ash (logand out #xFF) -3)))
