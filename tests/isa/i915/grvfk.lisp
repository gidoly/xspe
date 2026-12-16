;;;; grvfk.lisp - grv's float kinds through the i915 back end, run and checked lane by lane against GRV-FOLD.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For each float kind, a kernel of lane w < n: out[w] = KIND(a[w], b[w], c[w]) (a bool's 1 or 0), the
;;;; operands loaded (vector values), and a second of uniform operands, the parameter words 3 to 5 (scalar
;;;; values: SIMD1). The operands: every pair of 26 IEEE special values (zeros, subnormals, the normal
;;;; extremes, one, infinities, quiet and signaling NaNs, values at rounding boundaries), then random words
;;;; and random values of near exponents (sums that cancel, products and quotients near the subnormals and
;;;; the overflow). An exact build (XSPE_FLOAT_MODEL=exact) compares every lane with GRV-FOLD; an unsafe
;;;; one reports, for a kind lowered to MATH, the largest distance in units in the last place (a NaN
;;;; against a NaN 0, a NaN against a number "NaN").
;;;;
;;;; A line per kind: "KIND: lanes N differ D" (and "max ulp U" for an approximate one), or "KIND refused,
;;;; why W" when the back end has no form (a transcendental in an exact build).
;;;;
;;;; The data buffer: the parameter block at 100h (words 0 n, 1 A, 2 B, 3 C, 4 OUT, 5 to 7 the uniform
;;;; operands; the CURBE its offset then words 0 to 6), then A, B, C and OUT of n words each.

(in-package :present)

(defconstant +gfk-block+ #x100)

(declaim (type (simple-array u32 (26)) *gfk-special*))
(defparameter *gfk-special*
  (make-array 26 :element-type 'u32
                 :initial-contents '(0 #x80000000 1 #x80000001 #x007FFFFF #x00800000 #x00400000 #x3F800000 #xBF800000
                                     #x3FC00000 #x40000000 #x40400000 #x3F7FFFFF #x7F7FFFFF #xFF7FFFFF #x7F800000
                                     #xFF800000 #x7FC00000 #x7F800001 #xFFC12345 #x437F0000 #x477FFF00 #x4B000000
                                     #x3F000000 #x0DA24260 #x4F000000)))

(defvar *gfk-seed* 13579)
(defun gfk-rnd ()
  (setq *gfk-seed* (wrap 32 (+ (* *gfk-seed* 1664525) 1013904223)))
  *gfk-seed*)

(defun gfk-near (e)
  "a random float of biased exponent E +- 3 (in 0 .. 254)"
  (declare (type u32 e))
  (let* ((r (gfk-rnd)) (ee (min 254 (max 0 (+ e (mod (ash r -28) 7) -3)))))
    (declare (type u32 r ee))
    (logior (logand r #x807FFFFF) (ash ee 23))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *gfk-kind-list*
  ;; the float kinds checked: (name operands bool)
  '(("fadd" 2 0) ("fsub" 2 0) ("fmul" 2 0) ("ffma" 3 0) ("fmad" 3 0) ("fmin" 2 0) ("fmax" 2 0) ("fmin2" 2 0) ("fmax2" 2 0)
     ("ffloor" 1 0) ("ftrunc" 1 0) ("fround" 1 0) ("ffract" 1 0) ("flt" 2 1) ("fle" 2 1) ("feq" 2 1) ("fne" 2 1)
     ("f2i" 1 0) ("f2u" 1 0) ("i2f" 1 0) ("u2f" 1 0) ("f2h" 1 0) ("h2f" 1 0) ("fquant16" 1 0)
     ("fdiv" 2 0) ("frcp" 1 0) ("fsqrt" 1 0) ("frsq" 1 0) ("fex2" 1 0) ("flg2" 1 0) ("fsin" 1 0) ("fcos" 1 0) ("fpow" 2 0)
     ("fpack-unorm8" 1 0) ("funpack-unorm8" 1 0))))

(defmacro gfk-apply (k a b c)
  "the node of float kind number K on the nodes A B C (a bool's as 1 or 0)"
  `(cond ,@(loop for (name n bool) in *gfk-kind-list*
                 collect (let ((node `(isel::grv ,name ,@(subseq (list a b c) 0 n))))
                           `((= ,k ,(isel::grv-kind-number name))
                             ,(if (= bool 1) `(isel::grv "select" ,node (sxg-const 1) (sxg-const 0)) node))))
         (t 0)))

(defmacro gfk-arity (k)
  `(cond ,@(loop for (name n bool) in *gfk-kind-list* collect `((= ,k ,(isel::grv-kind-number name)) ,n)) (t 0)))

(defmacro gfk-unsafe () "1 in an unsafe build" (if (eq isel::*grv-float-model* :unsafe) 1 0))

(defun gfk-approx-p (k)
  "1 when kind K may be MATH's approximation or contracted (:approx-ok / fmad->ffma) in this build"
  (declare (type u32 k))
  (if (and (= (gfk-unsafe) 1)
           (or (= k (isel::grv-kind "fmad"))
               (= k (isel::grv-kind "fdiv")) (= k (isel::grv-kind "frcp")) (= k (isel::grv-kind "fsqrt"))
               (= k (isel::grv-kind "frsq")) (= k (isel::grv-kind "fex2")) (= k (isel::grv-kind "flg2"))
               (= k (isel::grv-kind "fsin")) (= k (isel::grv-kind "fcos")) (= k (isel::grv-kind "fpow"))))
      1 0))

(defun gfk-kernel (k uniform)
  "kind K's kernel (UNIFORM 1: of the parameter words) -> its instructions, or 0"
  (declare (type u32 k uniform))
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((a (if (= uniform 1) (sx (param 5)) (sxg-load 0 (sx (+ (param 1) (ash w 2))))))
           (b (if (= uniform 1) (sx (param 6)) (sxg-load 0 (sx (+ (param 2) (ash w 2))))))
           (c (if (= uniform 1) (sx (param 0)) (sxg-load 0 (sx (+ (param 3) (ash w 2))))))
           (r (gfk-apply k a b c)))
      (declare (type u32 a b c r))
      (sxg-store 0 (sx (+ (param 4) (ash w 2))) r))
    (sxg-when-end m))
  (sxg-end)
  (isel::grvi915-compile))

(defun gfk-ord (v)
  "float bits V as an integer of the floats' order (-0 = +0)"
  (declare (type u32 v))
  (if (>= v #x80000000) (- #x80000000 v) v))

(defun gfk-ulp (got want)
  "the distance of GOT from WANT in units in the last place; FFFFFFFFh: a NaN against a number"
  (declare (type u32 got want))
  (let ((gn (if (fnan-p :f32 got) 1 0)) (wn (if (fnan-p :f32 want) 1 0)))
    (declare (type u32 gn wn))
    (cond ((and (= gn 1) (= wn 1)) 0)
          ((/= gn wn) #xFFFFFFFF)
          (t (min #xFFFFFFFE (abs (- (gfk-ord got) (gfk-ord want))))))))

(defparameter *gfk-at* 0 "GFK-OPERANDS's next lane")

(defun gfk-put (m n k a b c)
  "lane *GFK-AT*'s operands A B C, while it is below N (K: h2f takes A's low 16 bits)"
  (declare (type u32 m n k a b c))
  (let ((at *gfk-at*) (blk +gfk-block+))
    (declare (type u32 at blk))
    (when (< at n)
      (host-dev-map-write32 m (+ (host-dev-map-read32 m (+ blk 4)) (* 4 at))
                            (if (= k (isel::grv-kind "h2f")) (logand a #xFFFF) a))
      (host-dev-map-write32 m (+ (host-dev-map-read32 m (+ blk 8)) (* 4 at)) b)
      (host-dev-map-write32 m (+ (host-dev-map-read32 m (+ blk 12)) (* 4 at)) c)
      (setq *gfk-at* (+ at 1))))
  nil)

(defun gfk-operands (m n ar k)
  "N lanes' operands of a kind of AR operands into A B C"
  (declare (type u32 m n ar k))
  (setq *gfk-at* 0)
  (dotimes (i 26)
    (if (= ar 1)
        (gfk-put m n k (aref *gfk-special* i) 0 0)
        (dotimes (j 26)
          (gfk-put m n k (aref *gfk-special* i) (aref *gfk-special* j) (aref *gfk-special* (mod (+ i j) 26))))))
  (loop
    (when (>= *gfk-at* n) (return))
    (let ((sel (mod (gfk-rnd) 4)) (e (mod (gfk-rnd) 255)))
      (declare (type u32 sel e))
      (cond ((= sel 0) (let* ((a (gfk-rnd)) (b (gfk-rnd)) (c (gfk-rnd))) (declare (type u32 a b c)) (gfk-put m n k a b c)))
            ((= sel 1) (let* ((a (gfk-near e)) (b (gfk-near e)) (c (gfk-near (+ e 1)))) (declare (type u32 a b c))
                         (gfk-put m n k a b c)))
            ((= sel 2) (let* ((a (gfk-near (mod (gfk-rnd) 60))) (b (gfk-near (+ 120 (mod (gfk-rnd) 60)))) (c (gfk-near e)))
                         (declare (type u32 a b c)) (gfk-put m n k a b c)))
            (t (let* ((a (gfk-near (+ 190 (mod (gfk-rnd) 64)))) (b (gfk-near (mod (gfk-rnd) 70))) (c (gfk-near e)))
                 (declare (type u32 a b c)) (gfk-put m n k a b c))))))
  nil)

(defparameter *gfk-bad* 0)
(defparameter *gfk-maxulp* 0)

(defun gfk-nan-match-p (k got want)
  "1 when GOT and WANT are both valid NaNs of kind K's result format (in :unsafe mode, any NaN payload)"
  (declare (type u32 k got want))
  (if (= k (isel::grv-kind "f2h"))
      (if (and (< got #x10000) (fnan-p :f16 got) (fnan-p :f16 want)) 1 0)
      (if (and (fnan-p :f32 got) (fnan-p :f32 want)) 1 0)))

(defun gfk-check (k approx w got a b c)
  "lane W's result GOT of kind K on A B C against GRV-FOLD's: a difference counted (and the first six
   said), or for an APPROX kind the largest distance in ULPs kept"
  (declare (type u32 k approx w got a b c))
  (let ((want (wrap 32 (isel::grv-fold k a b c))))
    (declare (type u32 want))
    (if (= approx 1)
        (setq *gfk-maxulp* (max *gfk-maxulp* (gfk-ulp got want)))
        (unless (or (= got want) (and (= (gfk-unsafe) 1) (= (gfk-nan-match-p k got want) 1)))
          (when (< *gfk-bad* 6)
            (host-newline)
            (host-write-string "  lane ") (host-write-udec w)
            (host-write-string " of ") (host-write-hex a 8) (host-write-string " ")
            (host-write-hex b 8) (host-write-string " ") (host-write-hex c 8)
            (host-write-string ": ") (host-write-hex got 8)
            (host-write-string ", GRV-FOLD's ") (host-write-hex want 8))
          (setq *gfk-bad* (+ *gfk-bad* 1)))))
  nil)

(defun gfk-step (d k name n)
  "kind K (NAME) over N lanes of loaded operands, then 16 of uniform ones: run and checked -> 1 when
   every lane is GRV-FOLD's (an exact kind), or the kind was refused"
  (declare (type isa.i915::i915-drm d) (type u32 k n) (type string name))
  (let* ((m (aref (isa.i915:drm-map d) 2)) (ar (gfk-arity k)) (approx (gfk-approx-p k))
         (blk +gfk-block+) (aa (+ blk #x100)) (bb (+ aa (* 4 n))) (cc (+ bb (* 4 n))) (out (+ cc (* 4 n)))
         (lanes 0)
         (ninstr (gfk-kernel k 0)))
    (declare (type u32 m ar approx blk aa bb cc out lanes ninstr))
    (setq *gfk-bad* 0 *gfk-maxulp* 0)
    (host-write-string name)
    (when (= ninstr 0)
      (host-write-string " refused, why ")
      (host-write-udec isel::*grvi915-why*)
      (host-newline)
      (return-from gfk-step 1))
    (host-dev-map-write32 m blk n) (host-dev-map-write32 m (+ blk 4) aa) (host-dev-map-write32 m (+ blk 8) bb)
    (host-dev-map-write32 m (+ blk 12) cc) (host-dev-map-write32 m (+ blk 16) out)
    (dotimes (j 3) (host-dev-map-write32 m (+ blk 20 (* 4 j)) 0))
    (gfk-operands m n ar k)
    (dotimes (i (+ n 16)) (host-dev-map-write32 m (+ out (* 4 i)) #xDEADBEEF))
    (setf (aref *grvk-curbe* 0) blk)
    (dotimes (j 7) (setf (aref *grvk-curbe* (+ j 1)) (host-dev-map-read32 m (+ blk (* 4 j)))))
    (isa.i915::i915-cs-no-surfaces)
    (when (= (isa.i915::i915-cs-run d 0 1 2 ninstr (floor (+ n 15) 16) *grvk-curbe* 1 #xFFFF) 0)
      (host-write-string " run failed")
      (host-newline)
      (return-from gfk-step 0))
    (progn
      (dotimes (w n)
        (gfk-check k approx w (host-dev-map-read32 m (+ out (* 4 w))) (host-dev-map-read32 m (+ aa (* 4 w)))
               (host-dev-map-read32 m (+ bb (* 4 w))) (host-dev-map-read32 m (+ cc (* 4 w)))))
      (dotimes (w 16)
        (unless (= (host-dev-map-read32 m (+ out (* 4 (+ n w)))) #xDEADBEEF) (setq *gfk-bad* (+ *gfk-bad* 1))))
      ;; uniform operands: 16 cases, each a dispatch of one group (c is the word at the block: n)
      (let ((nu (gfk-kernel k 1)))
        (declare (type u32 nu))
        (if (= nu 0)
            (setq *gfk-bad* (+ *gfk-bad* 1))
            (dotimes (i 16)
              (let ((a (if (= k (isel::grv-kind "h2f")) (logand (host-dev-map-read32 m (+ aa (* 4 (* 37 i)))) #xFFFF)
                           (host-dev-map-read32 m (+ aa (* 4 (* 37 i))))))
                    (b (host-dev-map-read32 m (+ bb (* 4 (* 37 i))))))
                (declare (type u32 a b))
                (host-dev-map-write32 m (+ blk 20) a)
                (host-dev-map-write32 m (+ blk 24) b)
                (host-dev-map-write32 m (+ blk 0) 3)
                (dotimes (j 7) (setf (aref *grvk-curbe* (+ j 1)) (host-dev-map-read32 m (+ blk (* 4 j)))))
                (if (= (isa.i915::i915-cs-run d 0 1 2 nu 1 *grvk-curbe* 1 #xFFFF) 0)
                    (setq *gfk-bad* (+ *gfk-bad* 1))
                    (dotimes (w 3) (gfk-check k approx (+ n w) (host-dev-map-read32 m (+ out (* 4 w))) a b 3))))))))
    (host-dev-map-write32 m blk n)
    (host-write-string ": instructions ") (host-write-udec ninstr)
    (host-write-string ", lanes ") (host-write-udec (+ n 48))
    (if (= approx 1)
        (progn (host-write-string ", max ulp ")
               (if (= *gfk-maxulp* #xFFFFFFFF) (host-write-string "NaN") (host-write-udec *gfk-maxulp*)))
        (progn (host-write-string ", differ ") (host-write-udec *gfk-bad*)))
    (host-newline)
    (if (= *gfk-bad* 0) 1 0)))

(defmacro gfk-all (d n)
  "every kind of GFK-KINDS -> 1 when all passed"
  `(let ((ok 1))
     (declare (type u32 ok))
     ,@(loop for (name) in *gfk-kind-list*
             collect `(when (= (gfk-step ,d ,(isel::grv-kind-number name) ,name ,n) 0) (setq ok 0)))
     ok))
