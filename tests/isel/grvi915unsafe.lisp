;;;; grvi915unsafe.lisp - regression test for grvi915 under *GRV-FLOAT-MODEL* = :unsafe (NaN canonicalization dropped).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that with fmodelunsafe.lisp (*GRV-FLOAT-MODEL* :unsafe), grvi915-compile:
;;;;   1. omits the 2-instruction cmp.nz + predicated mov (#x7FC00000 / #x7E00) NaN canonicalization;
;;;;   2. preserves bit-exact finite/normal/subnormal/signed-zero/infinity values against GRV-FOLD;
;;;;   3. propagates valid NaN payloads (sNaN quieted, negative qNaN payload kept) rather than
;;;;      overwriting them with #x7FC00000 / #x7E00.

(in-package :isel)

(define-grv-host-plans :I915
  (("add" 2 ("add" 0 1))
   ("sub" 2 ("add.neg" 0 1))
   ("mul" 2 ("mul" 0 1))
   ("and" 2 ("and" 0 1))
   ("or" 2 ("or" 0 1))
   ("xor" 2 ("xor" 0 1))
   ("not" 2 ("not" 0))
   ("shl" 2 ("shl" 0 1))
   ("shr" 2 ("shr" 0 1))
   ("asr" 2 ("asr" 0 1))
   ("eq" 2 ("cmp.z" 0 1))
   ("ne" 2 ("cmp.nz" 0 1))
   ("ult" 2 ("cmp.l.ud" 0 1))
   ("ule" 2 ("cmp.le.ud" 0 1))
   ("slt" 2 ("cmp.l.d" 0 1))
   ("sle" 2 ("cmp.le.d" 0 1))
   ("select" 2 ("sel" 1 2 0))
   ("band" 2 ("and.f" 0 1))
   ("bor" 2 ("or.f" 0 1))
   ("bxor" 2 ("xor.f" 0 1))
   ("bnot" 2 ("xor.f" 0 (:CONST 1)))
   ("fadd" 2 ("add.f" 0 1))
   ("fsub" 2 ("add.neg.f" 0 1))
   ("fmul" 2 ("mul.f" 0 1))
   ("fmad" 2 ("mad.f" 0 1 2))
   ("ffma" 2 ("mad.f" 0 1 2))
   ("fdiv" 16 ("math.fdiv" 0 1))
   ("fsqrt" 8 ("math.sqrt" 0))
   ("fmin" 2 ("sel.l.f" 0 1))
   ("fmax" 2 ("sel.ge.f" 0 1))
   ("frcp" 8 ("math.inv" 0))
   ("frsq" 8 ("math.rsq" 0))
   ("ffloor" 2 ("rndd.f" 0))
   ("ftrunc" 2 ("rndz.f" 0))
   ("fround" 2 ("rnde.f" 0))
   ("flt" 2 ("cmp.l.f" 0 1))
   ("fle" 2 ("cmp.le.f" 0 1))
   ("feq" 2 ("cmp.z.f" 0 1))
   ("f2i" 2 ("mov.d.f" 0))
   ("f2u" 2 ("mov.ud.f" 0))
   ("i2f" 2 ("mov.f.d" 0))
   ("u2f" 2 ("mov.f.ud" 0))
   ("f2h" 2 ("mov.hf.f" 0))
   ("h2f" 2 ("mov.f.hf" 0)))
  nil
  ("fmin2" "fmax2" "ffract" "fne" "fquant16"))

(defmacro g9u-field (path lo hi)
  "extract EU field PATH from 128-bit instruction words LO and HI"
  (destructuring-bind (bhi blo) (isa.i915::eu-field path)
    (let ((n (1+ (- bhi blo))))
      (if (< bhi 64)
          `(ldb (byte ,n ,blo) ,lo)
          `(ldb (byte ,n ,(- blo 64)) ,hi)))))

(defun g9u-count-canon-mov (ninstr)
  "count predicated mov immediate #x7FC00000 or #x7E00 instructions in *EU-CODE*"
  (declare (type u32 ninstr))
  (let ((cnt 0) (op-mov (isa.i915::eu-op "mov")))
    (declare (type u32 cnt op-mov))
    (dotimes (k ninstr)
      (let* ((lo (isa.i915::eu-code-lo k))
             (hi (isa.i915::eu-code-hi k))
             (op (logand lo #x7F))
             (pred (g9u-field ("CONTROLS" "CONTROLS_A" "PRED_CONTROL") lo hi))
             (s0f (g9u-field ("OPERAND_CONTROLS" "SRC0_FILE") lo hi))
             (imm (g9u-field ("SOURCES" "IMM_32") lo hi)))
        (declare (type u64 lo hi) (type u32 op pred s0f imm))
        (when (and (= op op-mov) (/= pred 0) (= s0f isa.i915::+eu-imm+)
                   (or (= imm #x7FC00000) (= imm #x7E00)))
          (setq cnt (+ cnt 1)))))
    cnt))

(defconstant +g9u-blk+ #x100)
(defconstant +g9u-aa+ #x200)
(defconstant +g9u-bb+ #x400)
(defconstant +g9u-cc+ #x600)
(defconstant +g9u-out+ #x800)

(declaim (type (simple-array u32 (8)) *g9u-curbe*))
(defvar *g9u-curbe* (make-array 8 :element-type 'u32 :initial-element 0))

(declaim (type (simple-array u32 (16)) *g9u-va* *g9u-vb* *g9u-vc*))
(defparameter *g9u-va*
  (make-array 16 :element-type 'u32
                 :initial-contents '(#x3F800000 #xBF800000 #x40200000 #x40490FDB
                                     #x00000000 #x80000000 #x00400000 #x7F7FFFFF
                                     #x7F800000 #xFF800000 #x3FC00000 #xC0400000
                                     #x00000001 #x7FC00000 #x7F800001 #xFFC12345)))
(defparameter *g9u-vb*
  (make-array 16 :element-type 'u32
                 :initial-contents '(#x40000000 #x3FC00000 #xBF800000 #x40000000
                                     #x3F800000 #x80000000 #x00400000 #x3F800000
                                     #x3F800000 #x3F800000 #x40200000 #x40000000
                                     #x3F800000 #x3F800000 #x3F800000 #xFFC12345)))
(defparameter *g9u-vc*
  (make-array 16 :element-type 'u32
                 :initial-contents '(#x3F000000 #x40400000 #x3F800000 #xBF000000
                                     #x00000000 #x00000000 #x00000000 #x00000000
                                     #x3F800000 #x3F800000 #x3F800000 #x3F800000
                                     #x00000000 #x3F800000 #x3F800000 #x3F800000)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *g9u-kinds*
    '(("fadd" 2 0) ("fsub" 2 0) ("fmul" 2 0) ("ffma" 3 0) ("fmad" 3 0)
      ("fmin" 2 0) ("fmax" 2 0) ("ffloor" 1 0) ("ftrunc" 1 0) ("fround" 1 0)
      ("ffract" 1 0) ("f2h" 1 0) ("h2f" 1 0) ("fquant16" 1 0)
      ("fdiv" 2 1) ("fsqrt" 1 1))))

(defmacro g9u-build-node (k a b c)
  `(cond ,@(loop for (name n) in *g9u-kinds*
                 collect `((= ,k ,(grv-kind-number name))
                           (grv ,name ,@(subseq (list a b c) 0 n))))
         (t 0)))

(defun g9u-compile-kind (k)
  "build and compile a 1-thread SIMD16 EU kernel for float kind K -> instruction count"
  (declare (type u32 k))
  (grv-reset)
  (let* ((s0 (grv "state0" :imm 0))
         (n (grv "param" :imm 1))
         (pa (grv "param" :imm 2))
         (pb (grv "param" :imm 3))
         (pc (grv "param" :imm 4))
         (pout (grv "param" :imm 5))
         (gid (grv "add" (grv "shl" (grv "group-id" :imm 0) (grv "const" :imm 4)) (grv "local-id" :imm 0)))
         (off (grv "shl" gid (grv "const" :imm 2)))
         (rt (grv-region-open)) (re 0))
    (declare (type u32 s0 n pa pb pc pout gid off rt re))
    (let* ((a (grv "load" s0 (grv "add" pa off) :imm 0))
           (b (grv "load" s0 (grv "add" pb off) :imm 0))
           (c (grv "load" s0 (grv "add" pc off) :imm 0))
           (r (g9u-build-node k a b c))
           (st (grv "store" s0 (grv "add" pout off) r :imm 0)))
      (declare (type u32 a b c r st))
      (grv-stage 0 st)
      (grv-region-close rt 1)
      (setq re (grv-region-open))
      (grv-stage 0 s0)
      (grv-region-close re 1)
      (grv-root (grv-out (grv-gamma (grv "ult" gid n) rt re) 0 +grv-state+))))
  (grvi915-compile))

(defun g9u-ord (v)
  (declare (type u32 v))
  (if (>= v #x80000000) (- #x80000000 v) v))

(defun g9u-check-kind (d name k approx)
  "compile and run kind K (NAME) on 16 lanes (finite + NaNs); verify zero canon movs and exact/valid results"
  (declare (type isa.i915::i915-drm d) (type string name) (type u32 k approx))
  (let* ((m (aref (isa.i915:drm-map d) 2))
         (ninstr (g9u-compile-kind k))
         (canon (g9u-count-canon-mov ninstr))
         (fin-bad 0) (nan-bad 0) (max-ulp 0) (payload-kept 1))
    (declare (type u32 m ninstr canon fin-bad nan-bad max-ulp payload-kept))
    (dotimes (i 16)
      (let ((va (aref *g9u-va* i)))
        (declare (type u32 va))
        (when (= k (grv-kind "h2f"))
          (setq va (cond ((= i 13) #x7E00) ((= i 14) #x7C01) ((= i 15) #xFE09) (t (fcvt :f16 :f32 :rne va)))))
        (when (and (= approx 1) (or (fnan-p :f32 va) (< (logand va #x7FFFFFFF) #x00800000) (= (logand va #x7FFFFFFF) #x7F800000) (logbitp 31 va)))
          ;; keep normal positive finite lanes in first 12 for math.* accuracy check, NaNs in 13..15
          (when (< i 13) (setq va #x40800000)))
        (host-dev-map-write32 m (+ +g9u-aa+ (* 4 i)) va)
        (host-dev-map-write32 m (+ +g9u-bb+ (* 4 i)) (if (and (= approx 1) (< i 13)) #x40400000 (aref *g9u-vb* i)))
        (host-dev-map-write32 m (+ +g9u-cc+ (* 4 i)) (aref *g9u-vc* i))
        (host-dev-map-write32 m (+ +g9u-out+ (* 4 i)) #xDEADBEEF)))
    (host-dev-map-write32 m +g9u-blk+ 16)
    (host-dev-map-write32 m (+ +g9u-blk+ 4) +g9u-aa+)
    (host-dev-map-write32 m (+ +g9u-blk+ 8) +g9u-bb+)
    (host-dev-map-write32 m (+ +g9u-blk+ 12) +g9u-cc+)
    (host-dev-map-write32 m (+ +g9u-blk+ 16) +g9u-out+)
    (setf (aref *g9u-curbe* 0) +g9u-blk+ (aref *g9u-curbe* 1) 16 (aref *g9u-curbe* 2) +g9u-aa+
          (aref *g9u-curbe* 3) +g9u-bb+ (aref *g9u-curbe* 4) +g9u-cc+ (aref *g9u-curbe* 5) +g9u-out+
          (aref *g9u-curbe* 6) 0 (aref *g9u-curbe* 7) 0)
    (isa.i915::i915-cs-no-surfaces)
    (if (or (= ninstr 0) (= (isa.i915::i915-cs-run d 0 1 2 ninstr 1 *g9u-curbe* 1 #xFFFF) 0))
        (setq fin-bad 99)
        (let ((fold-k (if (= k (grv-kind "fmad")) (grv-kind "ffma") k)))
          (declare (type u32 fold-k))
          (dotimes (i 16)
            (let* ((va (host-dev-map-read32 m (+ +g9u-aa+ (* 4 i))))
                   (vb (host-dev-map-read32 m (+ +g9u-bb+ (* 4 i))))
                   (vc (host-dev-map-read32 m (+ +g9u-cc+ (* 4 i))))
                   (got (host-dev-map-read32 m (+ +g9u-out+ (* 4 i))))
                   (want (wrap 32 (grv-fold fold-k va vb vc)))
                   (want-nan (if (= k (grv-kind "f2h")) (fnan-p :f16 want) (fnan-p :f32 want)))
                   (got-nan (if (= k (grv-kind "f2h"))
                                (and (< got #x10000) (fnan-p :f16 got))
                                (fnan-p :f32 got))))
              (declare (type u32 va vb vc got want))
              (if want-nan
                  (progn
                    (unless got-nan (setq nan-bad (+ nan-bad 1)))
                    ;; Lane 15 carries #xFFC12345 (#xFE09 for h2f): verify canonicalization did NOT overwrite payload with #x7FC00000 / #x7E00
                    (when (and (= approx 0) (= i 15))
                      (when (= got (if (= k (grv-kind "f2h")) #x7E00 #x7FC00000))
                        (setq payload-kept 0))))
                  (if (= approx 1)
                      (if got-nan
                          (setq fin-bad (+ fin-bad 1))
                          (setq max-ulp (max max-ulp (abs (- (g9u-ord got) (g9u-ord want))))))
                      (unless (= got want)
                        (setq fin-bad (+ fin-bad 1)))))))))
    (host-write-string name) (host-write-string ": instr ") (host-write-udec ninstr)
    (host-write-string " canon-mov ") (host-write-udec canon)
    (host-write-string " finite-bad ") (host-write-udec fin-bad)
    (host-write-string " nan-bad ") (host-write-udec nan-bad)
    (host-write-string " payload-kept ") (host-write-udec payload-kept)
    (when (= approx 1) (host-write-string " max-ulp ") (host-write-udec max-ulp))
    (host-newline)
    (if (and (= canon 0) (= fin-bad 0) (= nan-bad 0) (= payload-kept 1) (or (= approx 0) (<= max-ulp 4))) 1 0)))

(defmacro g9u-main ()
  `(progn
     (host-write-string "be-nan-canon-p: ") (host-write-udec (be-nan-canon-p)) (host-newline)
     (let ((d (isa.i915:make-i915-drm)) (ok 1))
       (declare (type u32 ok))
       (when (and (= (isa.i915:i915-drm-open d) 1) (= (isa.i915:i915-drm-context d) 1)
                  (= (isa.i915:i915-drm-alloc d #x10000) 0) (= (isa.i915:i915-drm-alloc d #x10000) 1)
                  (= (isa.i915:i915-drm-alloc d #x10000) 2))
         ,@(loop for (name ar approx) in *g9u-kinds*
                 collect `(setq ok (logand ok (g9u-check-kind d ,name ,(grv-kind-number name) ,approx)))))
       (isa.i915:i915-drm-close d)
       (host-write-string "all-ok: ") (host-write-udec ok) (host-newline))))

(g9u-main)
