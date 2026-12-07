;;;; spvdxilt.lisp - run-time SPIR-V -> DXIL SM 6.0 graphics shader translator.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates binary SPIR-V modules produced by src/isa/spirv/shade.lisp (including
;;;; RSX vertex and fragment programs from rsxspvt.lisp) into valid SM 6.0 DXBC+DXIL
;;;; containers via src/isa/dxil/emit.lisp. Static Lisp subset: zero runtime consing.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(spv->dxil-graphics spvdxil-ctx make-spvdxil-ctx *spvdxil-ctx*)))

(defmacro defun-spv (name args &body body)
  (let ((n (isa.spirv::spv-total-words)))
    (labels ((sub (f)
               (cond ((equal f '(simple-array u32 (*)))
                      `(simple-array (unsigned-byte 32) (,n)))
                     ((consp f) (cons (sub (car f)) (sub (cdr f))))
                     (t f))))
      `(defun ,name ,args ,@(sub body)))))

(defconstant +spvdxil-max-id+   16384)
(defconstant +spvdxil-max-vars+ 64)
(defconstant +spvdxil-max-priv+ 512)
(defconstant +spvdxil-max-fns+  16)
(defconstant +spvdxil-max-res+  32)
(defconstant +spvdxil-max-ac+   256)

;; Context ID kinds (id-kind array)
(defconstant +sk-none+      0)
(defconstant +sk-type+      1)
(defconstant +sk-const+     2)
(defconstant +sk-priv+      3)
(defconstant +sk-priv-arr+  4)
(defconstant +sk-input+     5)
(defconstant +sk-output+    6)
(defconstant +sk-cbv+       7)
(defconstant +sk-tex+       8)
(defconstant +sk-ssa+       9)
(defconstant +sk-label+     10)
(defconstant +sk-fn+        11)
(defconstant +sk-ac-cbv+    12)
(defconstant +sk-ac-parr+   13)
(defconstant +sk-ac-clip+   14)
(defconstant +sk-sampled+   15)

;; Type sub-kinds (ty-kind)
(defconstant +tk-void+      0)
(defconstant +tk-bool+      1)
(defconstant +tk-int+       2)
(defconstant +tk-float+     3)
(defconstant +tk-vec+       4)
(defconstant +tk-ptr+       5)
(defconstant +tk-struct+    6)
(defconstant +tk-arr+       7)
(defconstant +tk-image+     8)
(defconstant +tk-sampled+   9)

;; Compile-time SPIR-V opcode / GLSL.std.450 / enum value lookups
(defmacro spv-op-num (name)
  (isa.spirv::spvi-opcode (isa.spirv::spv-find-inst (symbol-name name))))

(defmacro spv-glsl-num (name)
  (isa.spirv::spvi-opcode (isa.spirv::spv-find-inst (symbol-name name) "GLSL.std.450")))

(defmacro spv-enum-num (kind name)
  (isa.spirv::spv-enum-value kind name))

(defstruct (spvdxil-ctx (:conc-name sdc-))
  (bound 0 :type u32)
  (stage 0 :type u8)
  (entry-fn 0 :type u32)
  (glsl-import 0 :type u32)
  (overflow 0 :type u8)
  ;; Per-ID tables indexed by SPIR-V ID (0 .. +spvdxil-max-id+-1)
  (id-kind (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (16384)))
  (id-ncomp (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (16384)))
  (id-elem (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  (id-sub (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  (id-extra (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  (id-extra2 (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  ;; Up to 4 scalar DXIL vrefs (or alloca ptr vrefs) per SPIR-V ID
  (lanes (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (65536)))
  ;; Decorations per ID
  (dec-loc (make-array 16384 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
   :type (simple-array (unsigned-byte 32) (16384)))
  (dec-bi (make-array 16384 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
   :type (simple-array (unsigned-byte 32) (16384)))
  (dec-set (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  (dec-bind (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16384)))
  (dec-interp (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 2)
   :type (simple-array (unsigned-byte 8) (16384)))
  ;; Functions collected in Pass 1
  (fn-n 0 :type u32)
  (fn-id (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (fn-start (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (fn-end (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  ;; Collected variables by role
  (priv-n 0 :type u32)
  (priv-ids (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  ;; Private array backing allocas: up to 16 elements
  (parr-len 0 :type u32)
  (parr-slots (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (in-n 0 :type u32)
  (in-ids (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (out-n 0 :type u32)
  (out-ids (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (clip-mask 0 :type u8)
  (clip-var 0 :type u32)
  (clip-sig0 0 :type u32)
  (clip-sig1 0 :type u32)
  (cb-n 0 :type u32)
  (cb-ids (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (tex-n 0 :type u32)
  (tex-ids (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  ;; Block numbering counter for Pass 1b / Pass 2
  (bb-count 0 :type u32)
  (cur-bb 0 :type u32)
  (block-closed 0 :type u8))

(declaim (type spvdxil-ctx *spvdxil-ctx*))
(defvar *spvdxil-ctx* (make-spvdxil-ctx))

(defun sdc-reset (ctx bound)
  (declare (type spvdxil-ctx ctx) (type u32 bound))
  (let ((n (min bound +spvdxil-max-id+)))
    (setf (sdc-bound ctx) bound
          (sdc-stage ctx) 0
          (sdc-entry-fn ctx) 0
          (sdc-glsl-import ctx) 0
          (sdc-overflow ctx) (if (> bound +spvdxil-max-id+) 1 0)
          (sdc-fn-n ctx) 0
          (sdc-priv-n ctx) 0
          (sdc-parr-len ctx) 0
          (sdc-in-n ctx) 0
          (sdc-out-n ctx) 0
          (sdc-clip-mask ctx) 0
          (sdc-clip-var ctx) 0
          (sdc-clip-sig0 ctx) #xFFFFFFFF
          (sdc-clip-sig1 ctx) #xFFFFFFFF
          (sdc-cb-n ctx) 0
          (sdc-tex-n ctx) 0
          (sdc-bb-count ctx) 0
          (sdc-cur-bb ctx) 0
          (sdc-block-closed ctx) 0)
    (let ((k (sdc-id-kind ctx))
          (nc (sdc-id-ncomp ctx))
          (el (sdc-id-elem ctx))
          (sb (sdc-id-sub ctx))
          (ex (sdc-id-extra ctx))
          (ex2 (sdc-id-extra2 ctx))
          (dl (sdc-dec-loc ctx))
          (db (sdc-dec-bi ctx))
          (ds (sdc-dec-set ctx))
          (dbn (sdc-dec-bind ctx))
          (di (sdc-dec-interp ctx)))
      (dotimes (i n)
        (setf (aref k i) 0
              (aref nc i) 0
              (aref el i) 0
              (aref sb i) 0
              (aref ex i) 0
              (aref ex2 i) 0
              (aref dl i) #xFFFFFFFF
              (aref db i) #xFFFFFFFF
              (aref ds i) 0
              (aref dbn i) 0
              (aref di i) 2)))
    nil))

(defun sdc-lane (ctx id k)
  (declare (type spvdxil-ctx ctx) (type u32 id) (type (unsigned-byte 4) k))
  (aref (sdc-lanes ctx) (+ (* id 4) k)))

(defun sdc-set-lane (ctx id k v)
  (declare (type spvdxil-ctx ctx) (type u32 id v) (type (unsigned-byte 4) k))
  (setf (aref (sdc-lanes ctx) (+ (* id 4) k)) v))

(defun sdc-find-fn (ctx fn-id)
  (declare (type spvdxil-ctx ctx) (type u32 fn-id))
  (dotimes (i (sdc-fn-n ctx) #xFFFFFFFF)
    (when (= (aref (sdc-fn-id ctx) i) fn-id)
      (return-from sdc-find-fn i))))

(defun sdc-dim->dxil-shape (dim)
  (declare (type u32 dim))
  (case dim
    (0 isa.dxil:+dxil-shape-tex1d+)
    (1 isa.dxil:+dxil-shape-tex2d+)
    (2 isa.dxil:+dxil-shape-tex3d+)
    (3 isa.dxil:+dxil-shape-texcube+)
    (t isa.dxil:+dxil-shape-tex2d+)))

;;; ---- Pass 1: parse types, constants, decorations, globals, functions ----

(defun-spv spvdxil-pass1 (ctx words wcount dm)
  (declare (type spvdxil-ctx ctx) (type (simple-array u32 (*)) words)
           (type u32 wcount) (type isa.dxil:dxil-module dm))
  (let ((pos 5)
        (in-fn 0)
        (cur-fn-idx 0)
        (clip-var 0))
    (declare (type u32 pos cur-fn-idx clip-var) (type u8 in-fn))
    (loop while (< pos wcount) do
      (let* ((w0 (aref words pos))
             (wc (ash w0 -16))
             (op (logand w0 #xFFFF)))
        (declare (type u32 w0 wc op))
        (when (= wc 0) (setf (sdc-overflow ctx) 1) (return))
        (cond
          ((= op (spv-op-num OpExtInstImport))
           (setf (sdc-glsl-import ctx) (aref words (+ pos 1))))
          ((= op (spv-op-num OpEntryPoint))
           (let ((em (aref words (+ pos 1)))
                 (fid (aref words (+ pos 2))))
             (setf (sdc-stage ctx) (if (= em (spv-enum-num ExecutionModel Vertex))
                                       isa.dxil:+dxil-stage-vs+
                                       isa.dxil:+dxil-stage-ps+)
                   (sdc-entry-fn ctx) fid)))
          ((= op (spv-op-num OpDecorate))
           (let ((tgt (aref words (+ pos 1)))
                 (dec (aref words (+ pos 2))))
             (cond
               ((= dec (spv-enum-num Decoration BuiltIn))
                (let ((bi (aref words (+ pos 3))))
                  (setf (aref (sdc-dec-bi ctx) tgt) bi)
                  (when (= bi (spv-enum-num BuiltIn ClipDistance))
                    (setq clip-var tgt)
                    (setf (sdc-clip-var ctx) tgt))))
               ((= dec (spv-enum-num Decoration Location))
                (setf (aref (sdc-dec-loc ctx) tgt) (aref words (+ pos 3))))
               ((= dec (spv-enum-num Decoration DescriptorSet))
                (setf (aref (sdc-dec-set ctx) tgt) (aref words (+ pos 3))))
               ((= dec (spv-enum-num Decoration Binding))
                (setf (aref (sdc-dec-bind ctx) tgt) (aref words (+ pos 3))))
               ((= dec (spv-enum-num Decoration Flat))
                (setf (aref (sdc-dec-interp ctx) tgt) 1))
               ((= dec (spv-enum-num Decoration NoPerspective))
                (setf (aref (sdc-dec-interp ctx) tgt) 4)))))
          ((= op (spv-op-num OpTypeVoid))
           (let ((r (aref words (+ pos 1))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-void+)))
          ((= op (spv-op-num OpTypeBool))
           (let ((r (aref words (+ pos 1))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-bool+
                   (aref (sdc-id-ncomp ctx) r) 1
                   (aref (sdc-id-elem ctx) r) isa.dxil:+ty-i1+)))
          ((= op (spv-op-num OpTypeInt))
           (let ((r (aref words (+ pos 1))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-int+
                   (aref (sdc-id-ncomp ctx) r) 1
                   (aref (sdc-id-elem ctx) r) isa.dxil:+ty-i32+)))
          ((= op (spv-op-num OpTypeFloat))
           (let ((r (aref words (+ pos 1))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-float+
                   (aref (sdc-id-ncomp ctx) r) 1
                   (aref (sdc-id-elem ctx) r) isa.dxil:+ty-f32+)))
          ((= op (spv-op-num OpTypeVector))
           (let ((r (aref words (+ pos 1)))
                 (cty (aref words (+ pos 2)))
                 (cnt (aref words (+ pos 3))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-vec+
                   (aref (sdc-id-sub ctx) r) cty
                   (aref (sdc-id-ncomp ctx) r) (ldb (byte 8 0) cnt)
                   (aref (sdc-id-elem ctx) r) (aref (sdc-id-elem ctx) cty))))
          ((= op (spv-op-num OpTypePointer))
           (let ((r (aref words (+ pos 1)))
                 (sc (aref words (+ pos 2)))
                 (pt (aref words (+ pos 3))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-ptr+
                   (aref (sdc-id-extra2 ctx) r) sc
                   (aref (sdc-id-sub ctx) r) pt)))
          ((= op (spv-op-num OpTypeArray))
           (let ((r (aref words (+ pos 1)))
                 (et (aref words (+ pos 2)))
                 (lid (aref words (+ pos 3))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-arr+
                   (aref (sdc-id-sub ctx) r) et
                   (aref (sdc-id-extra2 ctx) r) (aref (sdc-id-extra ctx) lid))))
          ((= op (spv-op-num OpTypeStruct))
           (let ((r (aref words (+ pos 1))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-struct+
                   (aref (sdc-id-sub ctx) r) (if (> wc 2) (aref words (+ pos 2)) 0))))
          ((= op (spv-op-num OpTypeImage))
           (let ((r (aref words (+ pos 1)))
                 (dim (aref words (+ pos 3)))
                 (depth (aref words (+ pos 4))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-image+
                   (aref (sdc-id-sub ctx) r) dim
                   (aref (sdc-id-extra2 ctx) r) depth)))
          ((= op (spv-op-num OpTypeSampledImage))
           (let ((r (aref words (+ pos 1)))
                 (img (aref words (+ pos 2))))
             (setf (aref (sdc-id-kind ctx) r) +sk-type+
                   (aref (sdc-id-extra ctx) r) +tk-sampled+
                   (aref (sdc-id-sub ctx) r) img)))
          ((= op (spv-op-num OpConstantTrue))
           (let ((r (aref words (+ pos 2))))
             (setf (aref (sdc-id-kind ctx) r) +sk-const+
                   (aref (sdc-id-ncomp ctx) r) 1
                   (aref (sdc-id-elem ctx) r) isa.dxil:+ty-i1+
                   (aref (sdc-id-extra ctx) r) 1)
             (sdc-set-lane ctx r 0 (isa.dxil:dxil-const-i1 dm 1))))
          ((= op (spv-op-num OpConstantFalse))
           (let ((r (aref words (+ pos 2))))
             (setf (aref (sdc-id-kind ctx) r) +sk-const+
                   (aref (sdc-id-ncomp ctx) r) 1
                   (aref (sdc-id-elem ctx) r) isa.dxil:+ty-i1+
                   (aref (sdc-id-extra ctx) r) 0)
             (sdc-set-lane ctx r 0 (isa.dxil:dxil-const-i1 dm 0))))
          ((= op (spv-op-num OpConstant))
           (let* ((ty (aref words (+ pos 1)))
                  (r (aref words (+ pos 2)))
                  (val (aref words (+ pos 3)))
                  (ety (aref (sdc-id-elem ctx) ty)))
             (setf (aref (sdc-id-kind ctx) r) +sk-const+
                   (aref (sdc-id-ncomp ctx) r) 1
                   (aref (sdc-id-elem ctx) r) ety
                   (aref (sdc-id-extra ctx) r) val)
             (sdc-set-lane ctx r 0
                           (if (= ety isa.dxil:+ty-f32+)
                               (isa.dxil:dxil-const-f32 dm val)
                               (isa.dxil:dxil-const-i32 dm val)))))
          ((= op (spv-op-num OpConstantComposite))
           (let* ((ty (aref words (+ pos 1)))
                  (r (aref words (+ pos 2)))
                  (cnt (- wc 3))
                  (ety (aref (sdc-id-elem ctx) ty)))
             (setf (aref (sdc-id-kind ctx) r) +sk-const+
                   (aref (sdc-id-ncomp ctx) r) (ldb (byte 8 0) cnt)
                   (aref (sdc-id-elem ctx) r) ety)
             (dotimes (k (min 4 cnt))
               (let ((cid (aref words (+ pos 3 k))))
                 (sdc-set-lane ctx r k (sdc-lane ctx cid 0))))))
          ((= op (spv-op-num OpUndef))
           (let* ((ty (aref words (+ pos 1)))
                  (r (aref words (+ pos 2)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty)))
                  (ety (aref (sdc-id-elem ctx) ty))
                  (u (isa.dxil:dxil-const-undef dm ety)))
             (setf (aref (sdc-id-kind ctx) r) +sk-const+
                   (aref (sdc-id-ncomp ctx) r) nc
                   (aref (sdc-id-elem ctx) r) ety)
             (dotimes (k nc) (sdc-set-lane ctx r k u))))
          ((= op (spv-op-num OpVariable))
           (let* ((pty (aref words (+ pos 1)))
                  (r (aref words (+ pos 2)))
                  (sc (aref words (+ pos 3)))
                  (pt (aref (sdc-id-sub ctx) pty)))
             (cond
               ((or (= sc (spv-enum-num StorageClass Private))
                    (= sc (spv-enum-num StorageClass Function)))
                (let ((tk (aref (sdc-id-extra ctx) pt)))
                  (if (= tk +tk-arr+)
                      (setf (aref (sdc-id-kind ctx) r) +sk-priv-arr+
                            (aref (sdc-id-ncomp ctx) r) 1
                            (aref (sdc-id-elem ctx) r) (aref (sdc-id-elem ctx) (aref (sdc-id-sub ctx) pt))
                            (aref (sdc-id-extra ctx) r) (aref (sdc-id-extra2 ctx) pt))
                      (setf (aref (sdc-id-kind ctx) r) +sk-priv+
                            (aref (sdc-id-ncomp ctx) r) (max 1 (aref (sdc-id-ncomp ctx) pt))
                            (aref (sdc-id-elem ctx) r) (aref (sdc-id-elem ctx) pt)))
                  (let ((pn (sdc-priv-n ctx)))
                    (if (< pn +spvdxil-max-priv+)
                        (setf (aref (sdc-priv-ids ctx) pn) r
                              (sdc-priv-n ctx) (+ pn 1))
                        (setf (sdc-overflow ctx) 1)))))
               ((= sc (spv-enum-num StorageClass Input))
                (setf (aref (sdc-id-kind ctx) r) +sk-input+
                      (aref (sdc-id-ncomp ctx) r) (max 1 (aref (sdc-id-ncomp ctx) pt))
                      (aref (sdc-id-elem ctx) r) (aref (sdc-id-elem ctx) pt))
                (let ((n (sdc-in-n ctx)))
                  (when (< n +spvdxil-max-vars+)
                    (setf (aref (sdc-in-ids ctx) n) r
                          (sdc-in-n ctx) (+ n 1)))))
               ((= sc (spv-enum-num StorageClass Output))
                (setf (aref (sdc-id-kind ctx) r) +sk-output+
                      (aref (sdc-id-ncomp ctx) r) (if (= (aref (sdc-id-extra ctx) pt) +tk-arr+)
                                                      1
                                                      (max 1 (aref (sdc-id-ncomp ctx) pt)))
                      (aref (sdc-id-elem ctx) r) (if (= (aref (sdc-id-extra ctx) pt) +tk-arr+)
                                                     isa.dxil:+ty-f32+
                                                     (aref (sdc-id-elem ctx) pt)))
                (let ((n (sdc-out-n ctx)))
                  (when (< n +spvdxil-max-vars+)
                    (setf (aref (sdc-out-ids ctx) n) r
                          (sdc-out-n ctx) (+ n 1)))))
               ((= sc (spv-enum-num StorageClass Uniform))
                (setf (aref (sdc-id-kind ctx) r) +sk-cbv+)
                (let ((n (sdc-cb-n ctx)))
                  (when (< n +spvdxil-max-res+)
                    (setf (aref (sdc-cb-ids ctx) n) r
                          (sdc-cb-n ctx) (+ n 1)))))
               ((= sc (spv-enum-num StorageClass UniformConstant))
                (setf (aref (sdc-id-kind ctx) r) +sk-tex+
                      (aref (sdc-id-sub ctx) r) (aref (sdc-id-sub ctx) pt))
                (let ((n (sdc-tex-n ctx)))
                  (when (< n +spvdxil-max-res+)
                    (setf (aref (sdc-tex-ids ctx) n) r
                          (sdc-tex-n ctx) (+ n 1))))))))
          ((= op (spv-op-num OpAccessChain))
           (let ((base (aref words (+ pos 3))))
             (when (and (/= clip-var 0) (= base clip-var) (>= wc 5))
               (let ((idx-val (aref (sdc-id-extra ctx) (aref words (+ pos 4)))))
                 (when (< idx-val 6)
                   (setf (sdc-clip-mask ctx)
                         (logior (sdc-clip-mask ctx) (ash 1 idx-val))))))))
          ((= op (spv-op-num OpFunction))
           (let ((fid (aref words (+ pos 2)))
                 (fi (sdc-fn-n ctx)))
             (when (< fi +spvdxil-max-fns+)
               (setq in-fn 1 cur-fn-idx fi)
               (setf (aref (sdc-id-kind ctx) fid) +sk-fn+
                     (aref (sdc-fn-id ctx) fi) fid
                     (aref (sdc-fn-start ctx) fi) (+ pos wc)
                     (sdc-fn-n ctx) (+ fi 1)))))
          ((= op (spv-op-num OpFunctionEnd))
           (when (= in-fn 1)
             (setf (aref (sdc-fn-end ctx) cur-fn-idx) pos
                   in-fn 0))))
        (incf pos wc)))
    nil))

;;; ---- Signature & Resource setup + Pass 1b block numbering ----

(defun spvdxil-sort-vars (arr n ctx)
  (declare (type (simple-array (unsigned-byte 32) (64)) arr) (type u32 n) (type spvdxil-ctx ctx))
  ;; Insertion sort: BuiltIn Position/FragCoord first, then Location ascending, then other BuiltIns
  (loop for i from 1 below n do
    (let* ((v (aref arr i))
           (vk (spvdxil-var-order ctx v))
           (j (- i 1)))
      (loop while (and (>= j 0) (> (spvdxil-var-order ctx (aref arr j)) vk)) do
        (setf (aref arr (+ j 1)) (aref arr j))
        (decf j))
      (setf (aref arr (+ j 1)) v))))

(defun spvdxil-var-order (ctx vid)
  (declare (type spvdxil-ctx ctx) (type u32 vid))
  (let ((bi (aref (sdc-dec-bi ctx) vid))
        (loc (aref (sdc-dec-loc ctx) vid)))
    (cond
      ((or (= bi (spv-enum-num BuiltIn Position))
           (= bi (spv-enum-num BuiltIn FragCoord))) 0)
      ((/= loc #xFFFFFFFF) (+ 1 loc))
      ((= bi (spv-enum-num BuiltIn PointSize)) 100)
      ((= bi (spv-enum-num BuiltIn ClipDistance)) 101)
      ((= bi (spv-enum-num BuiltIn FrontFacing)) 102)
      ((= bi (spv-enum-num BuiltIn VertexIndex)) 103)
      ((= bi (spv-enum-num BuiltIn FragDepth)) 200)
      (t 150))))

(defun spvdxil-setup-sigs-and-res (ctx dm)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm))
  (setf (isa.dxil::dxm-stage dm) (sdc-stage ctx)
        (isa.dxil::dxm-has-ext dm) 1)
  (let ((is-vs (= (sdc-stage ctx) isa.dxil:+dxil-stage-vs+))
        (in-arr (sdc-in-ids ctx))
        (out-arr (sdc-out-ids ctx))
        (cb-arr (sdc-cb-ids ctx))
        (tex-arr (sdc-tex-ids ctx))
        (in-reg 0)
        (out-reg 0)
        (last-in-mask 0)
        (last-out-mask 0)
        (has-depth 0))
    (declare (type u32 in-reg out-reg last-in-mask last-out-mask has-depth))
    (spvdxil-sort-vars in-arr (sdc-in-n ctx) ctx)
    (spvdxil-sort-vars out-arr (sdc-out-n ctx) ctx)
    ;; Inputs
    (let ((fc-var 0) (ff-var 0) (min-loc #xFFFFFFFF) (max-loc 0) (has-fc 0) (has-ff 0))
      (declare (type u32 fc-var ff-var min-loc max-loc) (type u8 has-fc has-ff))
      (unless is-vs
        (dotimes (i (sdc-in-n ctx))
          (let* ((v (aref in-arr i))
                 (bi (aref (sdc-dec-bi ctx) v))
                 (loc (aref (sdc-dec-loc ctx) v)))
            (cond ((= bi (spv-enum-num BuiltIn FragCoord)) (setq has-fc 1 fc-var v))
                  ((= bi (spv-enum-num BuiltIn FrontFacing)) (setq has-ff 1 ff-var v))
                  ((/= loc #xFFFFFFFF)
                   (when (< loc min-loc) (setq min-loc loc))
                   (when (> loc max-loc) (setq max-loc loc)))))))
      (if (and (not is-vs)
               (or (and (/= min-loc #xFFFFFFFF) (>= min-loc 1))
                   (= has-ff 1)))
          (progn
            (let ((sig0 (isa.dxil:dxil-add-sig-in dm isa.dxil:+dxil-sem-sv-position+ 0 1 4 0 #x0F 0)))
              (when (= has-fc 1)
                (setf (aref (sdc-id-extra ctx) fc-var) sig0))
              (setq in-reg 1 last-in-mask #x0F))
            (when (= has-ff 1)
              (setq max-loc (max max-loc 15)))
            (loop for loc from 1 to max-loc do
              (let ((found #xFFFFFFFF))
                (dotimes (i (sdc-in-n ctx))
                  (let ((v (aref in-arr i)))
                    (when (and (= (aref (sdc-dec-bi ctx) v) #xFFFFFFFF)
                               (= (aref (sdc-dec-loc ctx) v) loc))
                      (setq found v)
                      (return))))
                (if (/= found #xFFFFFFFF)
                    (let* ((inp (aref (sdc-dec-interp ctx) found))
                           (sig (isa.dxil:dxil-add-sig-in dm isa.dxil:+dxil-sem-texcoord+ loc 0 inp in-reg #x0F #x0F)))
                      (setf (aref (sdc-id-extra ctx) found) sig))
                    (isa.dxil:dxil-add-sig-in dm isa.dxil:+dxil-sem-texcoord+ loc 0 2 in-reg #x0F 0))
                (setq in-reg (+ in-reg 1) last-in-mask #x0F)))
            (when (= has-ff 1)
              (let ((sigf (isa.dxil:dxil-add-sig-in dm isa.dxil:+dxil-sem-sv-isfrontface+ 0 9 1 in-reg #x01 #x01)))
                (setf (aref (sdc-id-extra ctx) ff-var) sigf)
                (setq in-reg (+ in-reg 1) last-in-mask #x01))))
          (dotimes (i (sdc-in-n ctx))
            (let* ((v (aref in-arr i))
                   (bi (aref (sdc-dec-bi ctx) v))
                   (loc (aref (sdc-dec-loc ctx) v))
                   (interp (aref (sdc-dec-interp ctx) v))
                   (sig 0)
                   (mask #x0F))
              (declare (type u32 v bi loc sig) (type u8 interp mask))
              (cond
                ((= bi (spv-enum-num BuiltIn FragCoord))
                 (setq sig (isa.dxil:dxil-add-sig-in dm isa.dxil:+dxil-sem-sv-position+ 0 1 4 in-reg #x0F 0)
                       mask #x0F in-reg (+ in-reg 1)))
                ((= bi (spv-enum-num BuiltIn FrontFacing))
                 (setq sig (isa.dxil:dxil-add-sig-in dm isa.dxil:+dxil-sem-sv-isfrontface+ 0 9 1 in-reg #x01 #x01)
                       mask #x01 in-reg (+ in-reg 1)))
                ((= bi (spv-enum-num BuiltIn VertexIndex))
                 (setq sig (isa.dxil:dxil-add-sig-in dm isa.dxil:+dxil-sem-sv-vertexid+ 0 6 0 in-reg #x01 #x01)
                       mask #x01 in-reg (+ in-reg 1)))
                (t
                 (let ((sem isa.dxil:+dxil-sem-texcoord+)
                       (sidx (if (/= loc #xFFFFFFFF) loc i))
                       (inp (if is-vs 0 interp)))
                   (setq sig (isa.dxil:dxil-add-sig-in dm sem sidx 0 inp in-reg #x0F #x0F)
                         mask #x0F in-reg (+ in-reg 1)))))
              (setf (aref (sdc-id-extra ctx) v) sig
                    last-in-mask mask)))))
    ;; Outputs
    (dotimes (i (sdc-out-n ctx))
      (let* ((v (aref out-arr i))
             (bi (aref (sdc-dec-bi ctx) v))
             (loc (aref (sdc-dec-loc ctx) v))
             (interp (aref (sdc-dec-interp ctx) v)))
        (declare (type u32 v bi loc) (type u8 interp))
        (cond
          ((= bi (spv-enum-num BuiltIn Position))
           (let ((sig (isa.dxil:dxil-add-sig-out dm isa.dxil:+dxil-sem-sv-position+ 0 1 4 out-reg #x0F #x0F)))
             (setf (aref (sdc-id-extra ctx) v) sig
                   out-reg (+ out-reg 1) last-out-mask #x0F)))
          ((= bi (spv-enum-num BuiltIn PointSize))
           (let ((sig (isa.dxil:dxil-add-sig-out dm isa.dxil:+dxil-sem-psize+ 0 0 2 out-reg #x01 1)))
             (setf (aref (sdc-id-extra ctx) v) sig
                   out-reg (+ out-reg 1) last-out-mask #x01)))
          ((= bi (spv-enum-num BuiltIn FragDepth))
           (let ((sig (isa.dxil:dxil-add-sig-out dm isa.dxil:+dxil-sem-sv-depth+ 0 65 0 #xFFFFFFFF #x01 1)))
             (setf (aref (sdc-id-extra ctx) v) sig
                   has-depth 1)))
          ((= bi (spv-enum-num BuiltIn ClipDistance))
           (let ((cm (sdc-clip-mask ctx)))
             (when (/= (logand cm #x0F) 0)
               (let* ((m0 (cond ((/= (logand cm 8) 0) #x0F) ((/= (logand cm 4) 0) #x07)
                                ((/= (logand cm 2) 0) #x03) (t #x01)))
                      (sig (isa.dxil:dxil-add-sig-out dm isa.dxil:+dxil-sem-sv-clipdistance+ 0 2 2 out-reg m0 m0)))
                 (setf (sdc-clip-sig0 ctx) sig
                       out-reg (+ out-reg 1) last-out-mask m0)))
             (when (/= (logand cm #x30) 0)
               (let* ((m1 (if (/= (logand cm #x20) 0) #x03 #x01))
                      (sig (isa.dxil:dxil-add-sig-out dm isa.dxil:+dxil-sem-sv-clipdistance+ 1 2 2 out-reg m1 m1)))
                 (setf (sdc-clip-sig1 ctx) sig
                       out-reg (+ out-reg 1) last-out-mask m1)))))
          (t
           (let* ((sem (if is-vs isa.dxil:+dxil-sem-texcoord+ isa.dxil:+dxil-sem-sv-target+))
                  (sv (if is-vs 0 64))
                  (inp (if is-vs (if (= interp 1) 1 2) 0))
                  (sidx (if (/= loc #xFFFFFFFF) loc i))
                  (sig (isa.dxil:dxil-add-sig-out dm sem sidx sv inp out-reg #x0F #x0F)))
             (setf (aref (sdc-id-extra ctx) v) sig
                   out-reg (+ out-reg 1) last-out-mask #x0F))))))
    ;; ViewIdState (conservative: outputs depend on all present input scalars)
    (let* ((in-scalars (if (> in-reg 0)
                           (+ (* 4 (- in-reg 1)) (isa.dxil::dxil-mask-cols last-in-mask))
                           0))
           (out-scalars (+ (if (> out-reg 0)
                               (+ (* 4 (- out-reg 1)) (isa.dxil::dxil-mask-cols last-out-mask))
                               0)
                           has-depth))
           (out-words (max 1 (ash (+ out-scalars 31) -5)))
           (vv (isa.dxil:dxm-viewid-vals dm)))
      (declare (type u32 in-scalars out-scalars out-words))
      (when (> in-scalars 0)
        (let ((nwords (min (- isa.dxil::+dxil-max-viewid+ 2) (* in-scalars out-words))))
          (dotimes (k in-scalars)
            (let ((base (+ 2 (* k out-words))))
              (dotimes (w out-words)
                (let* ((left (if (> out-scalars (* w 32)) (- out-scalars (* w 32)) 0))
                       (bits (min 32 left))
                       (wmask (cond ((= bits 0) 0)
                                    ((= bits 32) #xFFFFFFFF)
                                    (t (- (ash 1 bits) 1)))))
                  (when (< (+ base w) isa.dxil::+dxil-max-viewid+)
                    (setf (aref vv (+ base w)) wmask))))))
          (isa.dxil:dxil-set-viewid-arr dm in-scalars out-scalars nwords))))
    ;; Emit CBV + SRV/Sampler resources (sorted by binding)
    (dotimes (i (sdc-cb-n ctx))
      (let* ((v (aref cb-arr i))
             (reg (aref (sdc-dec-bind ctx) v)))
        (setf (aref (sdc-id-extra ctx) v) i)
        (isa.dxil:dxil-add-res dm isa.dxil:+dxil-res-cbv+ i reg 0 8256)))
    (dotimes (i (sdc-tex-n ctx))
      (let* ((v (aref tex-arr i))
             (reg (aref (sdc-dec-bind ctx) v))
             (img-ty (aref (sdc-id-sub ctx) v))
             (dim (aref (sdc-id-sub ctx) img-ty))
             (shadow (aref (sdc-id-extra2 ctx) img-ty))
             (sh (sdc-dim->dxil-shape dim)))
        (setf (aref (sdc-id-extra ctx) v) i
              (aref (sdc-id-extra2 ctx) v) sh)
        (isa.dxil:dxil-add-res dm isa.dxil:+dxil-res-srv+ i reg sh 0)
        (isa.dxil:dxil-add-res dm isa.dxil:+dxil-res-smp+ i reg 0 (if (/= shadow 0) 1 0))))
    nil))

;;; ---- Pass 1b: pre-assign sequential DXIL BB indices to all OpLabels / inline calls / OpSwitch ----

(defun-spv spvdxil-number-fn (ctx words fn-idx)
  (declare (type spvdxil-ctx ctx) (type (simple-array u32 (*)) words) (type u32 fn-idx))
  (let ((pos (aref (sdc-fn-start ctx) fn-idx))
        (end (aref (sdc-fn-end ctx) fn-idx)))
    (declare (type u32 pos end))
    (loop while (< pos end) do
      (let* ((w0 (aref words pos))
             (wc (ash w0 -16))
             (op (logand w0 #xFFFF)))
        (declare (type u32 w0 wc op))
        (when (= wc 0) (return))
        (cond
          ((= op (spv-op-num OpLabel))
           (let ((lbl (aref words (+ pos 1)))
                 (bb (sdc-bb-count ctx)))
             (setf (aref (sdc-id-kind ctx) lbl) +sk-label+
                   (aref (sdc-id-extra ctx) lbl) bb
                   (sdc-bb-count ctx) (+ bb 1))))
          ((= op (spv-op-num OpFunctionCall))
           (let* ((callee (aref words (+ pos 3)))
                  (ci (sdc-find-fn ctx callee)))
             (when (/= ci #xFFFFFFFF)
               (spvdxil-number-fn ctx words ci)
               ;; Continuation block in caller after inline return
               (setf (sdc-bb-count ctx) (+ (sdc-bb-count ctx) 1)))))
          ((= op (spv-op-num OpSwitch))
           (let ((ncases (ash (- wc 3) -1)))
             (when (> ncases 1)
               (setf (sdc-bb-count ctx) (+ (sdc-bb-count ctx) (- ncases 1)))))))
        (incf pos wc)))
    nil))

;;; ---- Helper instruction emitters (float / math / pack / tex / flow) ----

(defun spvdxil-emit-neg-f32 (dm v)
  (declare (type isa.dxil:dxil-module dm) (type u32 v))
  (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-sub+ isa.dxil:+ty-f32+
                            (isa.dxil:dxil-const-f32 dm #x80000000) v))

(defun spvdxil-emit-neg-i32 (dm v)
  (declare (type isa.dxil:dxil-module dm) (type u32 v))
  (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-sub+ isa.dxil:+ty-i32+
                            (isa.dxil:dxil-const-i32 dm 0) v))

(defun spvdxil-emit-not-i32 (dm v)
  (declare (type isa.dxil:dxil-module dm) (type u32 v))
  (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-xor+ isa.dxil:+ty-i32+
                            v (isa.dxil:dxil-const-i32 dm #xFFFFFFFF)))

(defun spvdxil-emit-not-i1 (dm v)
  (declare (type isa.dxil:dxil-module dm) (type u32 v))
  (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-xor+ isa.dxil:+ty-i1+
                            v (isa.dxil:dxil-const-i1 dm 1)))

(defun spvdxil-emit-clamp-f32 (dm x lo hi)
  (declare (type isa.dxil:dxil-module dm) (type u32 x lo hi))
  (let ((mx (isa.dxil::dxil-emit-dxop2 dm isa.dxil::+dfn-binary-f32+ isa.dxil::+ty-fn-b2f+
                                      isa.dxil::+dxop-fmax+ x lo)))
    (isa.dxil::dxil-emit-dxop2 dm isa.dxil::+dfn-binary-f32+ isa.dxil::+ty-fn-b2f+
                               isa.dxil::+dxop-fmin+ mx hi)))

(defun spvdxil-emit-pow-f32 (dm x y)
  (declare (type isa.dxil:dxil-module dm) (type u32 x y))
  (let* ((zero (isa.dxil:dxil-const-f32 dm 0))
         (one (isa.dxil:dxil-const-f32 dm #x3F800000))
         (lx (isa.dxil::dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-log+ x))
         (p (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-mul+ isa.dxil:+ty-f32+ y lx))
         (ex (isa.dxil::dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-exp+ p))
         (pos (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+fcmp-ogt+ isa.dxil:+ty-i1+ x zero))
         (y0 (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+fcmp-oeq+ isa.dxil:+ty-i1+ y zero)))
    (isa.dxil:dxil-emit-select dm isa.dxil:+ty-f32+ pos ex
                               (isa.dxil:dxil-emit-select dm isa.dxil:+ty-f32+ y0 one zero))))

(defun spvdxil-emit-unpack-unorm4x8 (ctx dm res u)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm) (type u32 res u))
  (let ((c255 (isa.dxil:dxil-const-i32 dm #xFF))
        (scale (isa.dxil:dxil-const-f32 dm #x3B808081))) ; 1/255.0
    (dotimes (k 4)
      (let* ((sh (if (= k 0) u
                     (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                               u (isa.dxil:dxil-const-i32 dm (* k 8)))))
             (b (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+ sh c255))
             (f (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-uitofp+ isa.dxil:+ty-f32+ b)))
        (sdc-set-lane ctx res k (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-mul+ isa.dxil:+ty-f32+ f scale))))))

(defun spvdxil-emit-pack-unorm4x8 (ctx dm res v)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm) (type u32 res v))
  (let ((zero (isa.dxil:dxil-const-f32 dm 0))
        (one (isa.dxil:dxil-const-f32 dm #x3F800000))
        (f255 (isa.dxil:dxil-const-f32 dm #x437F0000))
        (half (isa.dxil:dxil-const-f32 dm #x3F000000))
        (acc (isa.dxil:dxil-const-i32 dm 0)))
    (dotimes (k 4)
      (let* ((c (spvdxil-emit-clamp-f32 dm (sdc-lane ctx v k) zero one))
             (s (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-add+ isa.dxil:+ty-f32+
                                          (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-mul+ isa.dxil:+ty-f32+ c f255)
                                          half))
             (u (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-fptoui+ isa.dxil:+ty-i32+ s))
             (p (if (= k 0) u
                    (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+
                                              u (isa.dxil:dxil-const-i32 dm (* k 8))))))
        (setq acc (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+ acc p))))
    (sdc-set-lane ctx res 0 acc)))

(defun spvdxil-emit-unpack-snorm4x8 (ctx dm res u)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm) (type u32 res u))
  (let ((c24 (isa.dxil:dxil-const-i32 dm 24))
        (mone (isa.dxil:dxil-const-f32 dm #xBF800000))
        (scale (isa.dxil:dxil-const-f32 dm #x3C010204))) ; 1/127.0
    (dotimes (k 4)
      (let* ((sh (- 24 (* k 8)))
             (hi (if (= sh 0) u
                     (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+
                                               u (isa.dxil:dxil-const-i32 dm sh))))
             (sx (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-ashr+ isa.dxil:+ty-i32+ hi c24))
             (f (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-sitofp+ isa.dxil:+ty-f32+ sx))
             (v (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-mul+ isa.dxil:+ty-f32+ f scale)))
        (sdc-set-lane ctx res k
                      (isa.dxil::dxil-emit-dxop2 dm isa.dxil::+dfn-binary-f32+ isa.dxil::+ty-fn-b2f+
                                                 isa.dxil::+dxop-fmax+ v mone))))))

(defun spvdxil-emit-pack-snorm4x8 (ctx dm res v)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm) (type u32 res v))
  (let ((mone (isa.dxil:dxil-const-f32 dm #xBF800000))
        (one (isa.dxil:dxil-const-f32 dm #x3F800000))
        (f127 (isa.dxil:dxil-const-f32 dm #x42FE0000))
        (m255 (isa.dxil:dxil-const-i32 dm #xFF))
        (acc (isa.dxil:dxil-const-i32 dm 0)))
    (dotimes (k 4)
      (let* ((c (spvdxil-emit-clamp-f32 dm (sdc-lane ctx v k) mone one))
             (s (isa.dxil::dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+
                                           isa.dxil::+dxop-round-ne+
                                           (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-mul+ isa.dxil:+ty-f32+ c f127)))
             (i (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-fptosi+ isa.dxil:+ty-i32+ s))
             (b (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+ i m255))
             (p (if (= k 0) b
                    (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+
                                              b (isa.dxil:dxil-const-i32 dm (* k 8))))))
        (setq acc (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+ acc p))))
    (sdc-set-lane ctx res 0 acc)))

(defun spvdxil-emit-f16-to-f32 (dm h)
  (declare (type isa.dxil:dxil-module dm) (type u32 h))
  (let* ((sign (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+
                                         (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                                                   h (isa.dxil:dxil-const-i32 dm #x8000))
                                         (isa.dxil:dxil-const-i32 dm 16)))
         (exp (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                        (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                                                  h (isa.dxil:dxil-const-i32 dm 10))
                                        (isa.dxil:dxil-const-i32 dm #x1F)))
         (mant (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                         h (isa.dxil:dxil-const-i32 dm #x3FF)))
         (c0 (isa.dxil:dxil-const-i32 dm 0))
         (c31 (isa.dxil:dxil-const-i32 dm 31))
         (c112 (isa.dxil:dxil-const-i32 dm 112))
         (c13 (isa.dxil:dxil-const-i32 dm 13))
         (c23 (isa.dxil:dxil-const-i32 dm 23))
         (is0 (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+icmp-eq+ isa.dxil:+ty-i1+ exp c0))
         (is31 (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+icmp-eq+ isa.dxil:+ty-i1+ exp c31))
         (norm-bits (isa.dxil:dxil-emit-binop
                     dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+ sign
                     (isa.dxil:dxil-emit-binop
                      dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+
                      (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+
                                                (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-add+ isa.dxil:+ty-i32+ exp c112)
                                                c23)
                      (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+ mant c13))))
         (inf-bits (isa.dxil:dxil-emit-binop
                    dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+ sign
                    (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+
                                              (isa.dxil:dxil-const-i32 dm #x7F800000)
                                              (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+ mant c13))))
         (sub-f (isa.dxil:dxil-emit-binop
                 dm isa.dxil::+binop-mul+ isa.dxil:+ty-f32+
                 (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-uitofp+ isa.dxil:+ty-f32+ mant)
                 (isa.dxil:dxil-const-f32 dm #x33800000))) ; 2^-24
         (sub-bits (isa.dxil:dxil-emit-binop
                    dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+ sign
                    (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+ sub-f)))
         (sel1 (isa.dxil:dxil-emit-select dm isa.dxil:+ty-i32+ is31 inf-bits norm-bits))
         (res-bits (isa.dxil:dxil-emit-select dm isa.dxil:+ty-i32+ is0 sub-bits sel1)))
    (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-bitcast+ isa.dxil:+ty-f32+ res-bits)))

(defun spvdxil-emit-f32-to-f16 (dm f)
  (declare (type isa.dxil:dxil-module dm) (type u32 f))
  (let* ((bits (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-bitcast+ isa.dxil:+ty-i32+ f))
         (sign (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                         (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                                                   bits (isa.dxil:dxil-const-i32 dm 16))
                                         (isa.dxil:dxil-const-i32 dm #x8000)))
         (absb (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                         bits (isa.dxil:dxil-const-i32 dm #x7FFFFFFF)))
         (e (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-sub+ isa.dxil:+ty-i32+
                                      (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                                                absb (isa.dxil:dxil-const-i32 dm 23))
                                      (isa.dxil:dxil-const-i32 dm 112)))
         (m (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                      (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                                                absb (isa.dxil:dxil-const-i32 dm 13))
                                      (isa.dxil:dxil-const-i32 dm #x3FF)))
         (norm (isa.dxil:dxil-emit-binop
                dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+
                (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+ e (isa.dxil:dxil-const-i32 dm 10))
                m))
         (ovf (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+icmp-sgt+ isa.dxil:+ty-i1+ e (isa.dxil:dxil-const-i32 dm 30)))
         (udf (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+icmp-sle+ isa.dxil:+ty-i1+ e (isa.dxil:dxil-const-i32 dm 0)))
         (h (isa.dxil:dxil-emit-select dm isa.dxil:+ty-i32+ ovf (isa.dxil:dxil-const-i32 dm #x7C00)
                                       (isa.dxil:dxil-emit-select dm isa.dxil:+ty-i32+ udf (isa.dxil:dxil-const-i32 dm 0) norm))))
    (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+ sign h)))

(defun spvdxil-emit-unpack-half2x16 (ctx dm res u)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm) (type u32 res u))
  (let* ((lo (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                       u (isa.dxil:dxil-const-i32 dm #xFFFF)))
         (hi (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+
                                       (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                                                 u (isa.dxil:dxil-const-i32 dm 16))
                                       (isa.dxil:dxil-const-i32 dm #xFFFF))))
    (sdc-set-lane ctx res 0 (spvdxil-emit-f16-to-f32 dm lo))
    (sdc-set-lane ctx res 1 (spvdxil-emit-f16-to-f32 dm hi))))

(defun spvdxil-emit-pack-half2x16 (ctx dm res v)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm) (type u32 res v))
  (let* ((h0 (spvdxil-emit-f32-to-f16 dm (sdc-lane ctx v 0)))
         (h1 (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+
                                       (spvdxil-emit-f32-to-f16 dm (sdc-lane ctx v 1))
                                       (isa.dxil:dxil-const-i32 dm 16))))
    (sdc-set-lane ctx res 0 (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+ h0 h1))))

(defun spvdxil-emit-unpack-unorm2x16 (ctx dm res u)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm) (type u32 res u))
  (let ((mask (isa.dxil:dxil-const-i32 dm #xFFFF))
        (scale (isa.dxil:dxil-const-f32 dm #x37800080))) ; 1/65535.0
    (dotimes (k 2)
      (let* ((sh (if (= k 0) u
                     (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-lshr+ isa.dxil:+ty-i32+
                                               u (isa.dxil:dxil-const-i32 dm 16))))
             (w (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-and+ isa.dxil:+ty-i32+ sh mask))
             (f (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-uitofp+ isa.dxil:+ty-f32+ w)))
        (sdc-set-lane ctx res k (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-mul+ isa.dxil:+ty-f32+ f scale))))))

(defun spvdxil-emit-pack-unorm2x16 (ctx dm res v)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm) (type u32 res v))
  (let ((zero (isa.dxil:dxil-const-f32 dm 0))
        (one (isa.dxil:dxil-const-f32 dm #x3F800000))
        (fmax (isa.dxil:dxil-const-f32 dm #x477FFF00)) ; 65535.0
        (half (isa.dxil:dxil-const-f32 dm #x3F000000))
        (acc (isa.dxil:dxil-const-i32 dm 0)))
    (dotimes (k 2)
      (let* ((c (spvdxil-emit-clamp-f32 dm (sdc-lane ctx v k) zero one))
             (s (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-add+ isa.dxil:+ty-f32+
                                          (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-mul+ isa.dxil:+ty-f32+ c fmax)
                                          half))
             (u (isa.dxil:dxil-emit-cast dm isa.dxil::+cast-fptoui+ isa.dxil:+ty-i32+ s))
             (p (if (= k 0) u
                    (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-shl+ isa.dxil:+ty-i32+
                                              u (isa.dxil:dxil-const-i32 dm 16)))))
        (setq acc (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-or+ isa.dxil:+ty-i32+ acc p))))
    (sdc-set-lane ctx res 0 acc)))

;;; ---- Texture sample translation ----

(defun-spv spvdxil-emit-tex-sample (ctx dm words pos wc is-dref is-proj is-explicit)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm)
           (type (simple-array u32 (*)) words) (type u32 pos wc) (type u8 is-dref is-proj is-explicit))
  (let* ((ty (aref words (+ pos 1)))
         (res (aref words (+ pos 2)))
         (si (aref words (+ pos 3)))
         (coords (aref words (+ pos 4)))
         (dref-id (if (= is-dref 1) (aref words (+ pos 5)) 0))
         (opt-pos (+ pos (if (= is-dref 1) 6 5)))
         (img-ops (if (< opt-pos wc) (aref words opt-pos) 0))
         (srv (sdc-lane ctx si 0))
         (smp (sdc-lane ctx si 1))
         (sh (aref (sdc-id-extra ctx) si))
         (nc (aref (sdc-id-ncomp ctx) coords))
         (und (isa.dxil:dxil-const-undef dm isa.dxil:+ty-f32+))
         (c0 (if (>= nc 1) (sdc-lane ctx coords 0) und))
         (c1 (if (>= nc 2) (sdc-lane ctx coords 1) und))
         (c2 (if (>= nc 3) (sdc-lane ctx coords 2) und))
         (c3 (if (>= nc 4) (sdc-lane ctx coords 3) und)))
    (declare (type u32 ty res si coords dref-id opt-pos img-ops srv smp sh und c0 c1 c2 c3) (type u8 nc))
    ;; Projective divide when SampleProj (divisor is z for 2D/1D, w for 3D)
    (when (= is-proj 1)
      (let* ((pidx (if (or (= sh isa.dxil:+dxil-shape-tex3d+) (= nc 4)) (- nc 1) 2))
             (pw (sdc-lane ctx coords pidx)))
        (declare (type u32 pidx pw))
        (setq c0 (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-sdiv+ isa.dxil:+ty-f32+ c0 pw))
        (when (>= pidx 2)
          (setq c1 (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-sdiv+ isa.dxil:+ty-f32+ c1 pw)))
        (when (>= pidx 3)
          (setq c2 (isa.dxil:dxil-emit-binop dm isa.dxil::+binop-sdiv+ isa.dxil:+ty-f32+ c2 pw)))
        ;; For DXIL 2D sample, unused coords after dim are undef
        (when (and (= sh isa.dxil:+dxil-shape-tex2d+) (= pidx 2)) (setq c2 und))
        (when (= pidx 3) (setq c3 und))))
    ;; Resolve optional Bias (1), Lod (2), Grad (4)
    (let ((argp (+ opt-pos 1))
          (ret 0))
      (declare (type u32 argp ret))
      (cond
        ((= is-dref 1)
         (let ((cmp (sdc-lane ctx dref-id 0)))
           (cond
             ((and (= is-explicit 1) (/= (logand img-ops 2) 0))
              (setq ret (isa.dxil:dxil-emit-sample-cmplz dm srv smp c0 c1 c2 c3 cmp)))
             (t
              (setq ret (isa.dxil:dxil-emit-sample-cmp dm srv smp c0 c1 c2 c3 cmp))))))
        ((/= (logand img-ops 1) 0) ; Bias
         (let ((bias (sdc-lane ctx (aref words argp) 0)))
           (setq ret (isa.dxil:dxil-emit-sample-bias dm srv smp c0 c1 c2 c3 bias))))
        ((/= (logand img-ops 2) 0) ; Lod
         (let ((lod (sdc-lane ctx (aref words argp) 0)))
           (setq ret (isa.dxil:dxil-emit-sample-level dm srv smp c0 c1 c2 c3 lod))))
        ((/= (logand img-ops 4) 0) ; Grad
         (let* ((dx (aref words argp))
                (dy (aref words (+ argp 1)))
                (dxc (aref (sdc-id-ncomp ctx) dx))
                (dyc (aref (sdc-id-ncomp ctx) dy))
                (dx0 (sdc-lane ctx dx 0))
                (dx1 (if (>= dxc 2) (sdc-lane ctx dx 1) und))
                (dx2 (if (>= dxc 3) (sdc-lane ctx dx 2) und))
                (dy0 (sdc-lane ctx dy 0))
                (dy1 (if (>= dyc 2) (sdc-lane ctx dy 1) und))
                (dy2 (if (>= dyc 3) (sdc-lane ctx dy 2) und)))
           (setq ret (isa.dxil:dxil-emit-sample-grad dm srv smp c0 c1 c2 c3 dx0 dx1 dx2 dy0 dy1 dy2))))
        (t
         (setq ret (isa.dxil:dxil-emit-sample dm srv smp c0 c1 c2 c3))))
      (let ((rnc (max 1 (aref (sdc-id-ncomp ctx) ty)))
            (rety (aref (sdc-id-elem ctx) ty)))
        (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
              (aref (sdc-id-ncomp ctx) res) rnc
              (aref (sdc-id-elem ctx) res) rety)
        (dotimes (k rnc)
          (sdc-set-lane ctx res k (isa.dxil:dxil-emit-extractval dm isa.dxil:+ty-f32+ ret k)))))))

;;; ---- Pass 2: translate SPIR-V function range recursively (inlining OpFunctionCall) ----

(defun spvdxil-emit-priv-allocas (ctx dm)
  (declare (type spvdxil-ctx ctx) (type isa.dxil:dxil-module dm))
  ;; 1. Allocate scalar/vec4 private & function vars in entry block 0
  (dotimes (i (sdc-priv-n ctx))
    (let* ((v (aref (sdc-priv-ids ctx) i))
           (kind (aref (sdc-id-kind ctx) v))
           (ety (aref (sdc-id-elem ctx) v)))
      (if (= kind +sk-priv+)
          (let ((nc (aref (sdc-id-ncomp ctx) v)))
            (dotimes (k nc)
              (sdc-set-lane ctx v k (isa.dxil:dxil-emit-alloca dm ety))))
          ;; +sk-priv-arr+: allocate up to 32 element slots in parr-slots
          (let ((len (min 16 (aref (sdc-id-extra ctx) v)))
                (base (sdc-parr-len ctx)))
            (setf (aref (sdc-id-extra2 ctx) v) base)
            (dotimes (k len)
              (when (< (+ base k) 32)
                (setf (aref (sdc-parr-slots ctx) (+ base k))
                      (isa.dxil:dxil-emit-alloca dm ety))))
            (setf (sdc-parr-len ctx) (min 32 (+ base len)))))))
  ;; 2. CreateHandle for CBVs and SRV/Samplers in entry block 0 so handles dominate all blocks
  (dotimes (i (sdc-cb-n ctx))
    (let* ((v (aref (sdc-cb-ids ctx) i))
           (id (aref (sdc-id-extra ctx) v))
           (reg (aref (sdc-dec-bind ctx) v)))
      (sdc-set-lane ctx v 0 (isa.dxil:dxil-emit-create-handle dm isa.dxil:+dxil-res-cbv+ id reg))))
  (dotimes (i (sdc-tex-n ctx))
    (let* ((v (aref (sdc-tex-ids ctx) i))
           (id (aref (sdc-id-extra ctx) v))
           (reg (aref (sdc-dec-bind ctx) v)))
      (sdc-set-lane ctx v 0 (isa.dxil:dxil-emit-create-handle dm isa.dxil:+dxil-res-srv+ id reg))
      (sdc-set-lane ctx v 1 (isa.dxil:dxil-emit-create-handle dm isa.dxil:+dxil-res-smp+ id reg))))
  nil)

(defun-spv spvdxil-emit-fn (ctx words dm fn-idx ret-bb)
  (declare (type spvdxil-ctx ctx) (type (simple-array u32 (*)) words)
           (type isa.dxil:dxil-module dm) (type u32 fn-idx ret-bb))
  (let ((pos (aref (sdc-fn-start ctx) fn-idx))
        (end (aref (sdc-fn-end ctx) fn-idx))
        (is-entry (if (= fn-idx (sdc-find-fn ctx (sdc-entry-fn ctx))) 1 0))
        (first-lbl 1))
    (declare (type u32 pos end) (type u8 is-entry first-lbl))
    (loop while (< pos end) do
      (let* ((w0 (aref words pos))
             (wc (ash w0 -16))
             (op (logand w0 #xFFFF)))
        (declare (type u32 w0 wc op))
        (when (= wc 0) (return))
        (cond
          ((= op (spv-op-num OpLabel))
           (setf (sdc-cur-bb ctx) (aref (sdc-id-extra ctx) (aref words (+ pos 1)))
                 (sdc-block-closed ctx) 0)
           (when (and (= is-entry 1) (= first-lbl 1))
             (setq first-lbl 0)
             (spvdxil-emit-priv-allocas ctx dm)))
          ((or (= op (spv-op-num OpSelectionMerge)) (= op (spv-op-num OpLoopMerge))
               (= op (spv-op-num OpVariable)))
           nil)
          ((= op (spv-op-num OpFunctionCall))
           (let* ((callee (aref words (+ pos 3)))
                  (ci (sdc-find-fn ctx callee)))
             (when (/= ci #xFFFFFFFF)
               ;; Find callee's entry BB and compute continuation BB right after callee
               (let* ((c-start (aref (sdc-fn-start ctx) ci))
                      (c-entry-lbl (aref words (+ c-start 1)))
                      (c-entry-bb (aref (sdc-id-extra ctx) c-entry-lbl)))
                 (isa.dxil:dxil-emit-br dm c-entry-bb)
                 (let ((cont-bb (isa.dxil:dxm-term-n dm)))
                   ;; Allocate cont-bb slot as callee's return target by computing next-bb after callee
                   ;; Note: pass1b assigned callee BBs contiguous followed by 1 continuation block!
                   (setq cont-bb (+ c-entry-bb (spvdxil-count-fn-bbs ctx words ci)))
                   (spvdxil-emit-fn ctx words dm ci cont-bb)
                   (setf (sdc-cur-bb ctx) cont-bb
                         (sdc-block-closed ctx) 0))))))
          ((= op (spv-op-num OpBranch))
           (let ((lbl (aref words (+ pos 1))))
             (isa.dxil:dxil-emit-br dm (aref (sdc-id-extra ctx) lbl))
             (setf (sdc-block-closed ctx) 1)))
          ((= op (spv-op-num OpBranchConditional))
           (let ((cond (sdc-lane ctx (aref words (+ pos 1)) 0))
                 (tlbl (aref words (+ pos 2)))
                 (flbl (aref words (+ pos 3))))
             (isa.dxil:dxil-emit-br-cond dm cond
                                         (aref (sdc-id-extra ctx) tlbl)
                                         (aref (sdc-id-extra ctx) flbl))
             (setf (sdc-block-closed ctx) 1)))
          ((= op (spv-op-num OpSwitch))
           (let* ((sel (sdc-lane ctx (aref words (+ pos 1)) 0))
                  (def-bb (aref (sdc-id-extra ctx) (aref words (+ pos 2))))
                  (ncases (ash (- wc 3) -1)))
             (if (= ncases 0)
                 (isa.dxil:dxil-emit-br dm def-bb)
                 (let ((next-chk (+ (isa.dxil:dxm-term-n dm) 1)))
                   (dotimes (c ncases)
                     (let* ((cval (isa.dxil:dxil-const-i32 dm (aref words (+ pos 3 (* c 2)))))
                            (tbb (aref (sdc-id-extra ctx) (aref words (+ pos 4 (* c 2)))))
                            (cmp (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+icmp-eq+ isa.dxil:+ty-i1+ sel cval))
                            (fbb (if (= (+ c 1) ncases) def-bb next-chk)))
                       (isa.dxil:dxil-emit-br-cond dm cmp tbb fbb)
                       (setq next-chk (+ next-chk 1))))))
             (setf (sdc-block-closed ctx) 1)))
          ((= op (spv-op-num OpReturn))
           (if (= ret-bb #xFFFFFFFF)
               (isa.dxil:dxil-emit-ret-void dm)
               (isa.dxil:dxil-emit-br dm ret-bb))
           (setf (sdc-block-closed ctx) 1))
          ((= op (spv-op-num OpKill))
           (isa.dxil:dxil-emit-discard dm (isa.dxil:dxil-const-i1 dm 1))
           (if (= ret-bb #xFFFFFFFF)
               (isa.dxil:dxil-emit-ret-void dm)
               (isa.dxil:dxil-emit-br dm ret-bb))
           (setf (sdc-block-closed ctx) 1))
          ((= op (spv-op-num OpUnreachable))
           (if (= ret-bb #xFFFFFFFF)
               (isa.dxil:dxil-emit-ret-void dm)
               (isa.dxil:dxil-emit-br dm ret-bb))
           (setf (sdc-block-closed ctx) 1))
          ((= op (spv-op-num OpAccessChain))
           (let* ((res (aref words (+ pos 2)))
                  (base (aref words (+ pos 3)))
                  (bk (aref (sdc-id-kind ctx) base)))
             (cond
               ((= bk +sk-cbv+)
                ;; OpAccessChain ptr cbv c_0 idx -> idx is operand 5
                (let ((idx-id (aref words (+ pos (if (>= wc 6) 5 4)))))
                  (setf (aref (sdc-id-kind ctx) res) +sk-ac-cbv+
                        (aref (sdc-id-sub ctx) res) base
                        (aref (sdc-id-extra ctx) res) idx-id)))
               ((= bk +sk-priv-arr+)
                (let ((idx-id (aref words (+ pos 4))))
                  (setf (aref (sdc-id-kind ctx) res) +sk-ac-parr+
                        (aref (sdc-id-sub ctx) res) base
                        (aref (sdc-id-extra ctx) res) idx-id)))
               ((= bk +sk-output+)
                (let ((idx-val (aref (sdc-id-extra ctx) (aref words (+ pos 4)))))
                  (setf (aref (sdc-id-kind ctx) res) +sk-ac-clip+
                        (aref (sdc-id-sub ctx) res) base
                        (aref (sdc-id-extra ctx) res) idx-val))))))
          ((= op (spv-op-num OpLoad))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (ptr (aref words (+ pos 3)))
                  (pk (aref (sdc-id-kind ctx) ptr))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty)))
                  (ety (aref (sdc-id-elem ctx) ty)))
             (cond
               ((= pk +sk-priv+)
                (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                      (aref (sdc-id-ncomp ctx) res) nc
                      (aref (sdc-id-elem ctx) res) ety)
                (dotimes (k nc)
                  (sdc-set-lane ctx res k (isa.dxil:dxil-emit-load dm ety (sdc-lane ctx ptr k)))))
               ((= pk +sk-ac-cbv+)
                (let* ((cb (aref (sdc-id-sub ctx) ptr))
                       (ch (sdc-lane ctx cb 0))
                       (iv (sdc-lane ctx (aref (sdc-id-extra ctx) ptr) 0))
                       (ret (isa.dxil:dxil-emit-cbuf-load dm ch iv)))
                  (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                        (aref (sdc-id-ncomp ctx) res) nc
                        (aref (sdc-id-elem ctx) res) isa.dxil:+ty-f32+)
                  (dotimes (k nc)
                    (sdc-set-lane ctx res k (isa.dxil:dxil-emit-extractval dm isa.dxil:+ty-f32+ ret k)))))
               ((= pk +sk-ac-parr+)
                (let* ((arr (aref (sdc-id-sub ctx) ptr))
                       (len (min 16 (aref (sdc-id-extra ctx) arr)))
                       (sbase (aref (sdc-id-extra2 ctx) arr))
                       (idx-v (sdc-lane ctx (aref (sdc-id-extra ctx) ptr) 0))
                       (acc (isa.dxil:dxil-emit-load dm ety (aref (sdc-parr-slots ctx) sbase))))
                  (loop for k from 1 below len do
                    (let* ((sv (isa.dxil:dxil-emit-load dm ety (aref (sdc-parr-slots ctx) (+ sbase k))))
                           (eq (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+icmp-eq+ isa.dxil:+ty-i1+
                                                        idx-v (isa.dxil:dxil-const-i32 dm k))))
                      (setq acc (isa.dxil:dxil-emit-select dm ety eq sv acc))))
                  (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                        (aref (sdc-id-ncomp ctx) res) 1
                        (aref (sdc-id-elem ctx) res) ety)
                  (sdc-set-lane ctx res 0 acc)))
               ((= pk +sk-input+)
                (let ((sig (aref (sdc-id-extra ctx) ptr))
                      (bi (aref (sdc-dec-bi ctx) ptr)))
                  (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                        (aref (sdc-id-ncomp ctx) res) nc
                        (aref (sdc-id-elem ctx) res) ety)
                  (cond
                    ((= bi (spv-enum-num BuiltIn FrontFacing))
                     (let* ((iv (isa.dxil:dxil-emit-load-input-i32 dm sig 0 0))
                            (b (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+icmp-ne+ isa.dxil:+ty-i1+
                                                        iv (isa.dxil:dxil-const-i32 dm 0))))
                       (sdc-set-lane ctx res 0 b)))
                    ((= bi (spv-enum-num BuiltIn VertexIndex))
                     (sdc-set-lane ctx res 0 (isa.dxil:dxil-emit-load-input-i32 dm sig 0 0)))
                    (t
                     (dotimes (k nc)
                       (sdc-set-lane ctx res k (isa.dxil:dxil-emit-load-input dm sig 0 k)))))))
               ((= pk +sk-tex+)
                (setf (aref (sdc-id-kind ctx) res) +sk-sampled+
                      (aref (sdc-id-extra ctx) res) (aref (sdc-id-extra2 ctx) ptr))
                (sdc-set-lane ctx res 0 (sdc-lane ctx ptr 0))
                (sdc-set-lane ctx res 1 (sdc-lane ctx ptr 1))))))
          ((= op (spv-op-num OpStore))
           (let* ((ptr (aref words (+ pos 1)))
                  (val (aref words (+ pos 2)))
                  (pk (aref (sdc-id-kind ctx) ptr))
                  (nc (aref (sdc-id-ncomp ctx) ptr)))
             (cond
               ((= pk +sk-priv+)
                (dotimes (k nc)
                  (isa.dxil:dxil-emit-store dm (sdc-lane ctx ptr k) (sdc-lane ctx val k))))
               ((= pk +sk-ac-parr+)
                (let* ((arr (aref (sdc-id-sub ctx) ptr))
                       (len (min 16 (aref (sdc-id-extra ctx) arr)))
                       (sbase (aref (sdc-id-extra2 ctx) arr))
                       (idx-v (sdc-lane ctx (aref (sdc-id-extra ctx) ptr) 0))
                       (vv (sdc-lane ctx val 0))
                       (ety (aref (sdc-id-elem ctx) arr)))
                  (dotimes (k len)
                    (let* ((slot (aref (sdc-parr-slots ctx) (+ sbase k)))
                           (old (isa.dxil:dxil-emit-load dm ety slot))
                           (eq (isa.dxil:dxil-emit-cmp2 dm isa.dxil::+icmp-eq+ isa.dxil:+ty-i1+
                                                        idx-v (isa.dxil:dxil-const-i32 dm k)))
                           (nv (isa.dxil:dxil-emit-select dm ety eq vv old)))
                      (isa.dxil:dxil-emit-store dm slot nv)))))
               ((= pk +sk-output+)
                (let ((sig (aref (sdc-id-extra ctx) ptr)))
                  (dotimes (k nc)
                    (isa.dxil:dxil-emit-store-output dm sig 0 k (sdc-lane ctx val k)))))
               ((= pk +sk-ac-clip+)
                (let* ((idx (aref (sdc-id-extra ctx) ptr))
                       (sig (if (< idx 4) (sdc-clip-sig0 ctx) (sdc-clip-sig1 ctx)))
                       (col (if (< idx 4) idx (- idx 4))))
                  (when (/= sig #xFFFFFFFF)
                    (isa.dxil:dxil-emit-store-output dm sig 0 col (sdc-lane ctx val 0))))))))
          ((= op (spv-op-num OpCompositeConstruct))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (ety (aref (sdc-id-elem ctx) ty))
                  (out-k 0))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-elem ctx) res) ety)
             (loop for i from 3 below wc do
               (let* ((cid (aref words (+ pos i)))
                      (cnc (max 1 (aref (sdc-id-ncomp ctx) cid))))
                 (dotimes (j cnc)
                   (when (< out-k 4)
                     (sdc-set-lane ctx res out-k (sdc-lane ctx cid j))
                     (setq out-k (+ out-k 1))))))
             (setf (aref (sdc-id-ncomp ctx) res) out-k)))
          ((= op (spv-op-num OpCompositeExtract))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (vec (aref words (+ pos 3)))
                  (idx (aref words (+ pos 4))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) 1
                   (aref (sdc-id-elem ctx) res) (aref (sdc-id-elem ctx) ty))
             (sdc-set-lane ctx res 0 (sdc-lane ctx vec idx))))
          ((= op (spv-op-num OpCompositeInsert))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (obj (aref words (+ pos 3)))
                  (comp (aref words (+ pos 4)))
                  (idx (aref words (+ pos 5)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) (aref (sdc-id-elem ctx) ty))
             (dotimes (k nc)
               (sdc-set-lane ctx res k (if (= k idx) (sdc-lane ctx obj 0) (sdc-lane ctx comp k))))))
          ((= op (spv-op-num OpVectorShuffle))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (v1 (aref words (+ pos 3)))
                  (v2 (aref words (+ pos 4)))
                  (n1 (aref (sdc-id-ncomp ctx) v1))
                  (ety (aref (sdc-id-elem ctx) ty))
                  (nc (- wc 5)))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) (ldb (byte 8 0) nc)
                   (aref (sdc-id-elem ctx) res) ety)
             (dotimes (k (min 4 nc))
               (let ((lk (aref words (+ pos 5 k))))
                 (sdc-set-lane ctx res k
                               (cond ((= lk #xFFFFFFFF) (isa.dxil:dxil-const-undef dm ety))
                                     ((< lk n1) (sdc-lane ctx v1 lk))
                                     (t (sdc-lane ctx v2 (- lk n1)))))))))
          ((= op (spv-op-num OpSelect))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (c (aref words (+ pos 3)))
                  (a (aref words (+ pos 4)))
                  (b (aref words (+ pos 5)))
                  (cnc (aref (sdc-id-ncomp ctx) c))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty)))
                  (ety (aref (sdc-id-elem ctx) ty)))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) ety)
             (dotimes (k nc)
               (sdc-set-lane ctx res k
                             (isa.dxil:dxil-emit-select dm ety
                                                        (sdc-lane ctx c (if (= cnc 1) 0 k))
                                                        (sdc-lane ctx a k) (sdc-lane ctx b k))))))
          ((or (= op (spv-op-num OpBitcast))
               (= op (spv-op-num OpConvertFToS))
               (= op (spv-op-num OpConvertFToU))
               (= op (spv-op-num OpConvertSToF))
               (= op (spv-op-num OpConvertUToF)))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (src (aref words (+ pos 3)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty)))
                  (ety (aref (sdc-id-elem ctx) ty))
                  (cop (cond ((= op (spv-op-num OpBitcast)) isa.dxil::+cast-bitcast+)
                             ((= op (spv-op-num OpConvertFToS)) isa.dxil::+cast-fptosi+)
                             ((= op (spv-op-num OpConvertFToU)) isa.dxil::+cast-fptoui+)
                             ((= op (spv-op-num OpConvertSToF)) isa.dxil::+cast-sitofp+)
                             (t isa.dxil::+cast-uitofp+))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) ety)
             (dotimes (k nc)
               (sdc-set-lane ctx res k (isa.dxil:dxil-emit-cast dm cop ety (sdc-lane ctx src k))))))
          ((= op (spv-op-num OpFNegate))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (a (aref words (+ pos 3)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) isa.dxil:+ty-f32+)
             (dotimes (k nc)
               (sdc-set-lane ctx res k (spvdxil-emit-neg-f32 dm (sdc-lane ctx a k))))))
          ((= op (spv-op-num OpSNegate))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (a (aref words (+ pos 3)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) isa.dxil:+ty-i32+)
             (dotimes (k nc)
               (sdc-set-lane ctx res k (spvdxil-emit-neg-i32 dm (sdc-lane ctx a k))))))
          ((= op (spv-op-num OpNot))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (a (aref words (+ pos 3)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) isa.dxil:+ty-i32+)
             (dotimes (k nc)
               (sdc-set-lane ctx res k (spvdxil-emit-not-i32 dm (sdc-lane ctx a k))))))
          ((= op (spv-op-num OpLogicalNot))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (a (aref words (+ pos 3)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) isa.dxil:+ty-i1+)
             (dotimes (k nc)
               (sdc-set-lane ctx res k (spvdxil-emit-not-i1 dm (sdc-lane ctx a k))))))
          ((or (= op (spv-op-num OpAny)) (= op (spv-op-num OpAll)))
           (let* ((res (aref words (+ pos 2)))
                  (vec (aref words (+ pos 3)))
                  (nc (aref (sdc-id-ncomp ctx) vec))
                  (bop (if (= op (spv-op-num OpAny)) isa.dxil::+binop-or+ isa.dxil::+binop-and+))
                  (acc (sdc-lane ctx vec 0)))
             (loop for k from 1 below nc do
               (setq acc (isa.dxil:dxil-emit-binop dm bop isa.dxil:+ty-i1+ acc (sdc-lane ctx vec k))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) 1
                   (aref (sdc-id-elem ctx) res) isa.dxil:+ty-i1+)
             (sdc-set-lane ctx res 0 acc)))
          ((or (= op (spv-op-num OpDPdx)) (= op (spv-op-num OpDPdxCoarse))
               (= op (spv-op-num OpDPdy)) (= op (spv-op-num OpDPdyCoarse)))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (src (aref words (+ pos 3)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty)))
                  (is-x (or (= op (spv-op-num OpDPdx)) (= op (spv-op-num OpDPdxCoarse)))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) isa.dxil:+ty-f32+)
             (dotimes (k nc)
               (let ((sv (sdc-lane ctx src k)))
                 (sdc-set-lane ctx res k
                               (if is-x (isa.dxil:dxil-emit-derivx dm sv)
                                   (isa.dxil:dxil-emit-derivy dm sv)))))))
          ((or (= op (spv-op-num OpIsNan)) (= op (spv-op-num OpIsInf)))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (a (aref words (+ pos 3)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty)))
                  (dox (if (= op (spv-op-num OpIsNan)) isa.dxil::+dxop-isnan+ isa.dxil::+dxop-isinf+)))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) isa.dxil:+ty-i1+)
             (dotimes (k nc)
               (sdc-set-lane ctx res k
                             (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-special-f32+
                                                       isa.dxil::+ty-fn-spf+ dox (sdc-lane ctx a k))))))
          ((or (= op (spv-op-num OpFAdd)) (= op (spv-op-num OpFSub))
               (= op (spv-op-num OpFMul)) (= op (spv-op-num OpFDiv))
               (= op (spv-op-num OpFRem))
               (= op (spv-op-num OpIAdd)) (= op (spv-op-num OpISub))
               (= op (spv-op-num OpIMul)) (= op (spv-op-num OpSDiv))
               (= op (spv-op-num OpUDiv)) (= op (spv-op-num OpSRem))
               (= op (spv-op-num OpUMod))
               (= op (spv-op-num OpBitwiseAnd)) (= op (spv-op-num OpBitwiseOr))
               (= op (spv-op-num OpBitwiseXor)) (= op (spv-op-num OpShiftLeftLogical))
               (= op (spv-op-num OpShiftRightLogical)) (= op (spv-op-num OpShiftRightArithmetic))
               (= op (spv-op-num OpLogicalAnd)) (= op (spv-op-num OpLogicalOr)))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (a (aref words (+ pos 3)))
                  (b (aref words (+ pos 4)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty)))
                  (ety (aref (sdc-id-elem ctx) ty))
                  (bop (cond ((or (= op (spv-op-num OpFAdd)) (= op (spv-op-num OpIAdd))) isa.dxil::+binop-add+)
                             ((or (= op (spv-op-num OpFSub)) (= op (spv-op-num OpISub))) isa.dxil::+binop-sub+)
                             ((or (= op (spv-op-num OpFMul)) (= op (spv-op-num OpIMul))) isa.dxil::+binop-mul+)
                             ((or (= op (spv-op-num OpFDiv)) (= op (spv-op-num OpSDiv))) isa.dxil::+binop-sdiv+)
                             ((= op (spv-op-num OpUDiv)) isa.dxil::+binop-udiv+)
                             ((or (= op (spv-op-num OpFRem)) (= op (spv-op-num OpSRem))) isa.dxil::+binop-srem+)
                             ((= op (spv-op-num OpUMod)) isa.dxil::+binop-urem+)
                             ((or (= op (spv-op-num OpBitwiseAnd)) (= op (spv-op-num OpLogicalAnd))) isa.dxil::+binop-and+)
                             ((or (= op (spv-op-num OpBitwiseOr)) (= op (spv-op-num OpLogicalOr))) isa.dxil::+binop-or+)
                             ((= op (spv-op-num OpBitwiseXor)) isa.dxil::+binop-xor+)
                             ((= op (spv-op-num OpShiftLeftLogical)) isa.dxil::+binop-shl+)
                             ((= op (spv-op-num OpShiftRightLogical)) isa.dxil::+binop-lshr+)
                             (t isa.dxil::+binop-ashr+))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) ety)
             (dotimes (k nc)
               (sdc-set-lane ctx res k
                             (isa.dxil:dxil-emit-binop dm bop ety (sdc-lane ctx a k) (sdc-lane ctx b k))))))
          ((or (= op (spv-op-num OpIEqual)) (= op (spv-op-num OpINotEqual))
               (= op (spv-op-num OpLogicalEqual)) (= op (spv-op-num OpLogicalNotEqual))
               (= op (spv-op-num OpUGreaterThan)) (= op (spv-op-num OpUGreaterThanEqual))
               (= op (spv-op-num OpULessThan)) (= op (spv-op-num OpULessThanEqual))
               (= op (spv-op-num OpSGreaterThan)) (= op (spv-op-num OpSGreaterThanEqual))
               (= op (spv-op-num OpSLessThan)) (= op (spv-op-num OpSLessThanEqual))
               (= op (spv-op-num OpFOrdEqual)) (= op (spv-op-num OpFUnordEqual))
               (= op (spv-op-num OpFOrdNotEqual)) (= op (spv-op-num OpFUnordNotEqual))
               (= op (spv-op-num OpFOrdLessThan)) (= op (spv-op-num OpFUnordLessThan))
               (= op (spv-op-num OpFOrdGreaterThan)) (= op (spv-op-num OpFUnordGreaterThan))
               (= op (spv-op-num OpFOrdLessThanEqual)) (= op (spv-op-num OpFUnordLessThanEqual))
               (= op (spv-op-num OpFOrdGreaterThanEqual)) (= op (spv-op-num OpFUnordGreaterThanEqual)))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (a (aref words (+ pos 3)))
                  (b (aref words (+ pos 4)))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty)))
                  (pred (cond ((or (= op (spv-op-num OpIEqual)) (= op (spv-op-num OpLogicalEqual))) isa.dxil::+icmp-eq+)
                              ((or (= op (spv-op-num OpINotEqual)) (= op (spv-op-num OpLogicalNotEqual))) isa.dxil::+icmp-ne+)
                              ((= op (spv-op-num OpUGreaterThan)) isa.dxil::+icmp-ugt+)
                              ((= op (spv-op-num OpUGreaterThanEqual)) isa.dxil::+icmp-uge+)
                              ((= op (spv-op-num OpULessThan)) isa.dxil::+icmp-ult+)
                              ((= op (spv-op-num OpULessThanEqual)) isa.dxil::+icmp-ule+)
                              ((= op (spv-op-num OpSGreaterThan)) isa.dxil::+icmp-sgt+)
                              ((= op (spv-op-num OpSGreaterThanEqual)) isa.dxil::+icmp-sge+)
                              ((= op (spv-op-num OpSLessThan)) isa.dxil::+icmp-slt+)
                              ((= op (spv-op-num OpSLessThanEqual)) isa.dxil::+icmp-sle+)
                              ((= op (spv-op-num OpFOrdEqual)) isa.dxil::+fcmp-oeq+)
                              ((= op (spv-op-num OpFUnordEqual)) isa.dxil::+fcmp-ueq+)
                              ((= op (spv-op-num OpFOrdNotEqual)) isa.dxil::+fcmp-one+)
                              ((= op (spv-op-num OpFUnordNotEqual)) isa.dxil::+fcmp-une+)
                              ((= op (spv-op-num OpFOrdLessThan)) isa.dxil::+fcmp-olt+)
                              ((= op (spv-op-num OpFUnordLessThan)) isa.dxil::+fcmp-ult+)
                              ((= op (spv-op-num OpFOrdGreaterThan)) isa.dxil::+fcmp-ogt+)
                              ((= op (spv-op-num OpFUnordGreaterThan)) isa.dxil::+fcmp-ugt+)
                              ((= op (spv-op-num OpFOrdLessThanEqual)) isa.dxil::+fcmp-ole+)
                              ((= op (spv-op-num OpFUnordLessThanEqual)) isa.dxil::+fcmp-ule+)
                              ((= op (spv-op-num OpFOrdGreaterThanEqual)) isa.dxil::+fcmp-oge+)
                              (t isa.dxil::+fcmp-uge+))))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) isa.dxil:+ty-i1+)
             (dotimes (k nc)
               (sdc-set-lane ctx res k
                             (isa.dxil:dxil-emit-cmp2 dm pred isa.dxil:+ty-i1+ (sdc-lane ctx a k) (sdc-lane ctx b k))))))
          ((= op (spv-op-num OpExtInst))
           (let* ((ty (aref words (+ pos 1)))
                  (res (aref words (+ pos 2)))
                  (ginst (aref words (+ pos 4)))
                  (a0 (aref words (+ pos 5)))
                  (a1 (if (> wc 6) (aref words (+ pos 6)) 0))
                  (a2 (if (> wc 7) (aref words (+ pos 7)) 0))
                  (nc (max 1 (aref (sdc-id-ncomp ctx) ty)))
                  (ety (aref (sdc-id-elem ctx) ty)))
             (setf (aref (sdc-id-kind ctx) res) +sk-ssa+
                   (aref (sdc-id-ncomp ctx) res) nc
                   (aref (sdc-id-elem ctx) res) ety)
             (cond
               ((= ginst (spv-glsl-num UnpackUnorm4x8)) (spvdxil-emit-unpack-unorm4x8 ctx dm res (sdc-lane ctx a0 0)))
               ((= ginst (spv-glsl-num PackUnorm4x8))   (spvdxil-emit-pack-unorm4x8 ctx dm res a0))
               ((= ginst (spv-glsl-num UnpackSnorm4x8)) (spvdxil-emit-unpack-snorm4x8 ctx dm res (sdc-lane ctx a0 0)))
               ((= ginst (spv-glsl-num PackSnorm4x8))   (spvdxil-emit-pack-snorm4x8 ctx dm res a0))
               ((= ginst (spv-glsl-num UnpackHalf2x16)) (spvdxil-emit-unpack-half2x16 ctx dm res (sdc-lane ctx a0 0)))
               ((= ginst (spv-glsl-num PackHalf2x16))   (spvdxil-emit-pack-half2x16 ctx dm res a0))
               ((= ginst (spv-glsl-num UnpackUnorm2x16)) (spvdxil-emit-unpack-unorm2x16 ctx dm res (sdc-lane ctx a0 0)))
               ((= ginst (spv-glsl-num PackUnorm2x16))   (spvdxil-emit-pack-unorm2x16 ctx dm res a0))
               (t
                (dotimes (k nc)
                  (let ((v0 (sdc-lane ctx a0 k))
                        (v1 (if (/= a1 0) (sdc-lane ctx a1 k) 0))
                        (v2 (if (/= a2 0) (sdc-lane ctx a2 k) 0)))
                    (sdc-set-lane
                     ctx res k
                     (cond
                       ((= ginst (spv-glsl-num FAbs))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-fabs+ v0))
                       ((= ginst (spv-glsl-num Floor))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-round-ni+ v0))
                       ((= ginst (spv-glsl-num Ceil))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-round-pi+ v0))
                       ((= ginst (spv-glsl-num Trunc))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-round-z+ v0))
                       ((= ginst (spv-glsl-num RoundEven))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-round-ne+ v0))
                       ((= ginst (spv-glsl-num Fract))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-frc+ v0))
                       ((= ginst (spv-glsl-num Sqrt))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-sqrt+ v0))
                       ((= ginst (spv-glsl-num InverseSqrt))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-rsqrt+ v0))
                       ((= ginst (spv-glsl-num Exp2))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-exp+ v0))
                       ((= ginst (spv-glsl-num Log2))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-log+ v0))
                       ((= ginst (spv-glsl-num Sin))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-sin+ v0))
                       ((= ginst (spv-glsl-num Cos))
                        (isa.dxil:dxil-emit-dxop1 dm isa.dxil::+dfn-unary-f32+ isa.dxil::+ty-fn-u1f+ isa.dxil::+dxop-cos+ v0))
                       ((or (= ginst (spv-glsl-num FMin)) (= ginst (spv-glsl-num NMin)))
                        (isa.dxil::dxil-emit-dxop2 dm isa.dxil::+dfn-binary-f32+ isa.dxil::+ty-fn-b2f+ isa.dxil::+dxop-fmin+ v0 v1))
                       ((or (= ginst (spv-glsl-num FMax)) (= ginst (spv-glsl-num NMax)))
                        (isa.dxil::dxil-emit-dxop2 dm isa.dxil::+dfn-binary-f32+ isa.dxil::+ty-fn-b2f+ isa.dxil::+dxop-fmax+ v0 v1))
                       ((= ginst (spv-glsl-num FClamp))
                        (spvdxil-emit-clamp-f32 dm v0 v1 v2))
                       ((= ginst (spv-glsl-num SMin))
                        (isa.dxil::dxil-emit-dxop2 dm isa.dxil::+dfn-binary-i32+ isa.dxil::+ty-fn-b2i+ isa.dxil::+dxop-imin+ v0 v1))
                       ((= ginst (spv-glsl-num SMax))
                        (isa.dxil::dxil-emit-dxop2 dm isa.dxil::+dfn-binary-i32+ isa.dxil::+ty-fn-b2i+ isa.dxil::+dxop-imax+ v0 v1))
                       ((= ginst (spv-glsl-num UMin))
                        (isa.dxil::dxil-emit-dxop2 dm isa.dxil::+dfn-binary-i32+ isa.dxil::+ty-fn-b2i+ isa.dxil::+dxop-umin+ v0 v1))
                       ((= ginst (spv-glsl-num UMax))
                        (isa.dxil::dxil-emit-dxop2 dm isa.dxil::+dfn-binary-i32+ isa.dxil::+ty-fn-b2i+ isa.dxil::+dxop-umax+ v0 v1))
                       ((= ginst (spv-glsl-num Fma))
                        (isa.dxil::dxil-emit-dxop3 dm isa.dxil::+dfn-tertiary-f32+ isa.dxil::+ty-fn-t3f+ isa.dxil::+dxop-fma+ v0 v1 v2))
                       ((= ginst (spv-glsl-num Pow))
                        (spvdxil-emit-pow-f32 dm v0 v1))
                       (t (setf (sdc-overflow ctx) 1) v0)))))))))
          ((= op (spv-op-num OpImageSampleImplicitLod))
           (spvdxil-emit-tex-sample ctx dm words pos wc 0 0 0))
          ((= op (spv-op-num OpImageSampleExplicitLod))
           (spvdxil-emit-tex-sample ctx dm words pos wc 0 0 1))
          ((= op (spv-op-num OpImageSampleProjImplicitLod))
           (spvdxil-emit-tex-sample ctx dm words pos wc 0 1 0))
          ((= op (spv-op-num OpImageSampleProjExplicitLod))
           (spvdxil-emit-tex-sample ctx dm words pos wc 0 1 1))
          ((= op (spv-op-num OpImageSampleDrefImplicitLod))
           (spvdxil-emit-tex-sample ctx dm words pos wc 1 0 0))
          ((= op (spv-op-num OpImageSampleDrefExplicitLod))
           (spvdxil-emit-tex-sample ctx dm words pos wc 1 0 1))
          ((= op (spv-op-num OpImageSampleProjDrefImplicitLod))
           (spvdxil-emit-tex-sample ctx dm words pos wc 1 1 0))
          ((= op (spv-op-num OpImageSampleProjDrefExplicitLod))
           (spvdxil-emit-tex-sample ctx dm words pos wc 1 1 1)))
        (incf pos wc)))
    nil))

(defun-spv spvdxil-count-fn-bbs (ctx words fn-idx)
  (declare (type spvdxil-ctx ctx) (type (simple-array u32 (*)) words) (type u32 fn-idx))
  (let ((pos (aref (sdc-fn-start ctx) fn-idx))
        (end (aref (sdc-fn-end ctx) fn-idx))
        (cnt 0))
    (declare (type u32 pos end cnt))
    (loop while (< pos end) do
      (let* ((w0 (aref words pos))
             (wc (ash w0 -16))
             (op (logand w0 #xFFFF)))
        (when (= wc 0) (return))
        (cond
          ((= op (spv-op-num OpLabel)) (incf cnt))
          ((= op (spv-op-num OpFunctionCall))
           (let ((ci (sdc-find-fn ctx (aref words (+ pos 3)))))
             (when (/= ci #xFFFFFFFF)
               (incf cnt (+ 1 (spvdxil-count-fn-bbs ctx words ci))))))
          ((= op (spv-op-num OpSwitch))
           (let ((ncases (ash (- wc 3) -1)))
             (when (> ncases 1) (incf cnt (- ncases 1))))))
        (incf pos wc)))
    cnt))

(defun-spv spv->dxil-graphics (words wcount dm)
  "Translate SPIR-V binary graphics module WORDS (WCOUNT u32 words) into DXBC+DXIL
   bytes in DM. Returns DXBC byte length, or 0 on error/overflow."
  (declare (type (simple-array u32 (*)) words) (type u32 wcount) (type isa.dxil:dxil-module dm))
  (when (or (< wcount 5) (/= (aref words 0) #x07230203))
    (return-from spv->dxil-graphics 0))
  (let ((ctx *spvdxil-ctx*)
        (bound (aref words 3)))
    (declare (type spvdxil-ctx ctx) (type u32 bound))
    (sdc-reset ctx bound)
    (when (/= (sdc-overflow ctx) 0)
      (return-from spv->dxil-graphics 0))
    (isa.dxil:dxil-init-stage dm 0)
    (spvdxil-pass1 ctx words wcount dm)
    (when (or (/= (sdc-overflow ctx) 0) (= (sdc-entry-fn ctx) 0))
      (return-from spv->dxil-graphics 0))
    (spvdxil-setup-sigs-and-res ctx dm)
    (let ((efi (sdc-find-fn ctx (sdc-entry-fn ctx))))
      (when (= efi #xFFFFFFFF)
        (return-from spv->dxil-graphics 0))
      (spvdxil-number-fn ctx words efi)
      (spvdxil-emit-fn ctx words dm efi #xFFFFFFFF)
      (when (/= (sdc-overflow ctx) 0)
        (return-from spv->dxil-graphics 0))
      (isa.dxil:dxil-finish dm))))
