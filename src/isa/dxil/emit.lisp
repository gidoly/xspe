;;;; emit.lisp - static-Lisp LLVM 3.7 bitcode + DXBC container emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/emit.lisp and src/isa/cuda/emit.lisp:
;;;; builds a complete valid Direct3D 12 DXBC container holding a Shader Model
;;;; 6.0 compute shader in LLVM 3.7 bitcode ([LLVM37BC], [DXILSPEC]).
;;;; All run-time code uses the static subset (fixed-size structs and typed
;;;; arrays, fixed-width integers, no consing, no runtime strings).

(in-package :isa.dxil)

(defconstant +dxil-buf-cap+ 65536)
(defconstant +dxil-max-cst+ 256)
(defconstant +dxil-max-ins+ 512)
(defconstant +dxil-max-blk+ 8)
(defconstant +dxil-max-sig+ 8)

;; Shader stage kinds
(defconstant +dxil-stage-cs+ 0)
(defconstant +dxil-stage-vs+ 1)
(defconstant +dxil-stage-ps+ 2)

;; Built-in signature semantic name codes (static subset, zero runtime string alloc)
(defconstant +dxil-sem-texcoord+    0)
(defconstant +dxil-sem-sv-position+ 1)
(defconstant +dxil-sem-color+       2)
(defconstant +dxil-sem-sv-target+   3)

;; Canonical type indices in TYPE_BLOCK (dxil-emit-types)
(defconstant +ty-void+     0)
(defconstant +ty-i1+       1)
(defconstant +ty-i8+       2)
(defconstant +ty-i32+      3)
(defconstant +ty-f32+      4)
(defconstant +ty-f64+      5)
(defconstant +ty-md+       6)
(defconstant +ty-i8ptr+    7)
(defconstant +ty-handle+   8)
(defconstant +ty-resret+   9)
(defconstant +ty-uav-buf+  10)
(defconstant +ty-uav-ptr+  11)
(defconstant +ty-fn-main+  12)
(defconstant +ty-pfn-main+ 13)
(defconstant +ty-fn-ch+    14)  ; CreateHandle
(defconstant +ty-fn-bld+   15)  ; BufferLoad.i32
(defconstant +ty-fn-bst+   16)  ; BufferStore.i32
(defconstant +ty-fn-u1i+   17)  ; i32 (i32, i32)
(defconstant +ty-fn-b2i+   18)  ; i32 (i32, i32, i32)
(defconstant +ty-fn-t3i+   19)  ; i32 (i32, i32, i32, i32)
(defconstant +ty-fn-q4i+   20)  ; i32 (i32, i32, i32, i32, i32)
(defconstant +ty-fn-u1f+   21)  ; float (i32, float)
(defconstant +ty-fn-b2f+   22)  ; float (i32, float, float)
(defconstant +ty-fn-t3f+   23)  ; float (i32, float, float, float)
(defconstant +ty-fn-spf+   24)  ; i1 (i32, float)
(defconstant +ty-fn-atb+   25)  ; i32 (i32, handle, i32, i32, i32, i32, i32)
(defconstant +ty-fn-atcas+ 26)  ; i32 (i32, handle, i32, i32, i32, i32, i32, i32)
(defconstant +ty-fn-bar+   27)  ; void (i32, i32)
(defconstant +ty-fn-t3d+   28)  ; double (i32, double, double, double)
(defconstant +ty-i64+        29)
(defconstant +ty-count+      30)
(defconstant +ty-fn-ldin+    30) ; loadInput.f32
(defconstant +ty-fn-stout+   31) ; storeOutput.f32
(defconstant +ty-viewid-arr+ 32) ; [N x i32] for dx.viewIdState
(defconstant +ty-gfx-count+  33)

;; Intrinsic slot IDs (in dxm-fn-used bitmask, indices 0..17)
(defconstant +dfn-createhandle+    0)
(defconstant +dfn-bufferload+      1)
(defconstant +dfn-bufferstore+     2)
(defconstant +dfn-unary-i32+       3)
(defconstant +dfn-unarybits-i32+   4)
(defconstant +dfn-binary-i32+      5)
(defconstant +dfn-tertiary-i32+    6)
(defconstant +dfn-quaternary-i32+  7)
(defconstant +dfn-unary-f32+       8)
(defconstant +dfn-binary-f32+      9)
(defconstant +dfn-tertiary-f32+    10)
(defconstant +dfn-special-f32+     11)
(defconstant +dfn-atomic-bin+      12)
(defconstant +dfn-atomic-cas+      13)
(defconstant +dfn-barrier+         14)
(defconstant +dfn-tertiary-f64+    15)
(defconstant +dfn-loadinput+       16)
(defconstant +dfn-storeoutput+     17)
(defconstant +dfn-count+           18)

;; Buffered instruction kinds
(defconstant +ins-binop+       1)
(defconstant +ins-cmp2+        2)
(defconstant +ins-select+      3)
(defconstant +ins-cast+        4)
(defconstant +ins-call+        5)
(defconstant +ins-extractval+  6)
(defconstant +ins-ret+         7)

;; Value reference encoding in buffered ops:
;;   bit 31 = 0 -> constant index (0..+dxil-max-cst+-1)
;;   bit 31 = 1 -> instruction index (0..+dxil-max-ins+-1)
(defconstant +vref-ins-bit+ #x80000000)

(defstruct (dxil-module (:conc-name dxm-))
  ;; Bitcode output buffer and bitstream writer state
  (bc (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (65536)))
  (bc-len 0 :type (unsigned-byte 32))
  (bitbuf 0 :type (unsigned-byte 64))
  (bitcnt 0 :type (unsigned-byte 8))
  (cur-aw 2 :type (unsigned-byte 8))
  (blk-sp 0 :type (unsigned-byte 8))
  (blk-aw (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (blk-pos (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  ;; Final DXBC container buffer
  (out (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (65536)))
  (out-len 0 :type (unsigned-byte 32))
  (overflow 0 :type (unsigned-byte 1))
  ;; Constant pool: kind (0=int, 1=float, 2=null, 3=undef), ty, 64-bit value
  (cst-n 0 :type (unsigned-byte 32))
  (cst-kind (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (256)))
  (cst-ty (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (cst-val (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  ;; Buffered instructions in @main
  (ins-n 0 :type (unsigned-byte 32))
  (ins-kind (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (ins-op (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (ins-ty (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (ins-nargs (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (ins-args (make-array 4608 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4608)))
  (ins-has-res (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (ins-vid (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  ;; Function usage & UAV state
  (fn-used 0 :type (unsigned-byte 32))
  (fn-vid (make-array 18 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (18)))
  (uav-count 0 :type (unsigned-byte 32))
  (uav-handle-vref 0 :type (unsigned-byte 32))
  (has-uav-handle 0 :type (unsigned-byte 1))
  (has-ret 0 :type (unsigned-byte 1))
  (num-threads-x 1 :type (unsigned-byte 32))
  (num-threads-y 1 :type (unsigned-byte 32))
  (num-threads-z 1 :type (unsigned-byte 32))
  ;; Graphics shader stage & input/output signatures (stage 0=cs, 1=vs, 2=ps)
  (stage 0 :type (unsigned-byte 8))
  (sig-in-n 0 :type (unsigned-byte 8))
  (sig-in-sem (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (sig-in-idx (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (sig-in-sysval (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (sig-in-interp (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (sig-in-reg (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (sig-in-mask (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (sig-in-rw (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (sig-out-n 0 :type (unsigned-byte 8))
  (sig-out-sem (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (sig-out-idx (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (sig-out-sysval (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (sig-out-interp (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (sig-out-reg (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (sig-out-mask (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (sig-out-rw (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (viewid-n 0 :type (unsigned-byte 8))
  (viewid-vals (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (10)))
  (tmp-in (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (tmp-out (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  (tmp-offs (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (tmp-sidx (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (tmp-sidx-pos (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16))))

;;; ---- Low-level bitstream writer (static subset) ----

(defun dxil-bc-byte (m b)
  (declare (type dxil-module m) (type (unsigned-byte 8) b))
  (let ((i (dxm-bc-len m)))
    (if (< i +dxil-buf-cap+)
        (progn
          (setf (aref (dxm-bc m) i) b)
          (setf (dxm-bc-len m) (wrap 32 (+ i 1))))
        (setf (dxm-overflow m) 1)))
  0)

(defun dxil-emit-bits (m val n)
  (declare (type dxil-module m) (type (unsigned-byte 64) val) (type (unsigned-byte 8) n))
  (let* ((masked (ldb (byte n 0) val))
         (cnt (dxm-bitcnt m))
         (buf (logior (dxm-bitbuf m) (wrap 64 (ash masked cnt)))))
    (declare (type (unsigned-byte 64) masked buf) (type (unsigned-byte 8) cnt))
    (setq cnt (wrap 8 (+ cnt n)))
    (loop while (>= cnt 8) do
      (dxil-bc-byte m (ldb (byte 8 0) buf))
      (setq buf (ash buf -8))
      (setq cnt (wrap 8 (- cnt 8))))
    (setf (dxm-bitbuf m) buf
          (dxm-bitcnt m) cnt))
  0)

(defun dxil-emit-vbr (m val w)
  (declare (type dxil-module m) (type (unsigned-byte 64) val) (type (unsigned-byte 8) w))
  (let ((cur val)
        (shift (- w 1))
        (hib (ash 1 (- w 1))))
    (declare (type (unsigned-byte 64) cur hib) (type (unsigned-byte 8) shift))
    (loop
      (let ((chunk (ldb (byte shift 0) cur)))
        (setq cur (ash cur (- shift)))
        (if (> cur 0)
            (dxil-emit-bits m (logior chunk hib) w)
            (progn
              (dxil-emit-bits m chunk w)
              (return 0)))))))

(defun dxil-align32 (m)
  (declare (type dxil-module m))
  (when (> (dxm-bitcnt m) 0)
    (dxil-bc-byte m (ldb (byte 8 0) (dxm-bitbuf m)))
    (setf (dxm-bitbuf m) 0
          (dxm-bitcnt m) 0))
  (loop while (/= (mod (dxm-bc-len m) 4) 0) do
    (dxil-bc-byte m 0))
  0)

(defun dxil-emit-u32 (m v)
  (declare (type dxil-module m) (type (unsigned-byte 32) v))
  (dxil-align32 m)
  (dxil-bc-byte m (ldb (byte 8 0) v))
  (dxil-bc-byte m (ldb (byte 8 8) v))
  (dxil-bc-byte m (ldb (byte 8 16) v))
  (dxil-bc-byte m (ldb (byte 8 24) v))
  0)

(defun dxil-enter-block (m bid new-aw)
  (declare (type dxil-module m) (type (unsigned-byte 8) bid new-aw))
  (dxil-emit-bits m 1 (dxm-cur-aw m))
  (dxil-emit-vbr m bid 8)
  (dxil-emit-vbr m new-aw 4)
  (dxil-align32 m)
  (let ((sp (dxm-blk-sp m))
        (pos (dxm-bc-len m)))
    (declare (type (unsigned-byte 8) sp) (type (unsigned-byte 32) pos))
    (dxil-emit-u32 m 0)
    (when (< sp +dxil-max-blk+)
      (setf (aref (dxm-blk-aw m) sp) (dxm-cur-aw m)
            (aref (dxm-blk-pos m) sp) pos
            (dxm-blk-sp m) (wrap 8 (+ sp 1))))
    (setf (dxm-cur-aw m) new-aw))
  0)

(defun dxil-exit-block (m)
  (declare (type dxil-module m))
  (dxil-emit-bits m 0 (dxm-cur-aw m))
  (dxil-align32 m)
  (let ((sp (dxm-blk-sp m)))
    (declare (type (unsigned-byte 8) sp))
    (when (> sp 0)
      (setq sp (wrap 8 (- sp 1)))
      (setf (dxm-blk-sp m) sp)
      (let* ((pos (aref (dxm-blk-pos m) sp))
             (words (floor (- (dxm-bc-len m) (+ pos 4)) 4)))
        (declare (type (unsigned-byte 32) pos words))
        (when (< (+ pos 3) +dxil-buf-cap+)
          (setf (aref (dxm-bc m) pos)       (ldb (byte 8 0) words)
                (aref (dxm-bc m) (+ pos 1)) (ldb (byte 8 8) words)
                (aref (dxm-bc m) (+ pos 2)) (ldb (byte 8 16) words)
                (aref (dxm-bc m) (+ pos 3)) (ldb (byte 8 24) words)))
        (setf (dxm-cur-aw m) (aref (dxm-blk-aw m) sp)))))
  0)

(defun dxil-rec-hdr (m code nops)
  (declare (type dxil-module m) (type (unsigned-byte 32) code nops))
  (dxil-emit-bits m 3 (dxm-cur-aw m))
  (dxil-emit-vbr m code 6)
  (dxil-emit-vbr m nops 6)
  0)

(defun dxil-rec-op (m val)
  (declare (type dxil-module m) (type (unsigned-byte 64) val))
  (dxil-emit-vbr m val 6)
  0)

(defun dxil-rec0 (m code)
  (declare (type dxil-module m) (type (unsigned-byte 32) code))
  (dxil-rec-hdr m code 0))

(defun dxil-rec1 (m code a)
  (declare (type dxil-module m) (type (unsigned-byte 32) code) (type (unsigned-byte 64) a))
  (dxil-rec-hdr m code 1) (dxil-rec-op m a))

(defun dxil-rec2 (m code a b)
  (declare (type dxil-module m) (type (unsigned-byte 32) code) (type (unsigned-byte 64) a b))
  (dxil-rec-hdr m code 2) (dxil-rec-op m a) (dxil-rec-op m b))

(defun dxil-rec3 (m code a b c)
  (declare (type dxil-module m) (type (unsigned-byte 32) code) (type (unsigned-byte 64) a b c))
  (dxil-rec-hdr m code 3) (dxil-rec-op m a) (dxil-rec-op m b) (dxil-rec-op m c))

(defun dxil-rec4 (m code a b c d)
  (declare (type dxil-module m) (type (unsigned-byte 32) code) (type (unsigned-byte 64) a b c d))
  (dxil-rec-hdr m code 4) (dxil-rec-op m a) (dxil-rec-op m b) (dxil-rec-op m c) (dxil-rec-op m d))

(defun dxil-rec5 (m code a b c d e)
  (declare (type dxil-module m) (type (unsigned-byte 32) code) (type (unsigned-byte 64) a b c d e))
  (dxil-rec-hdr m code 5)
  (dxil-rec-op m a) (dxil-rec-op m b) (dxil-rec-op m c) (dxil-rec-op m d) (dxil-rec-op m e))

(defmacro dxil-rec-str (m code str)
  (let ((mm (gensym "M")))
    `(let ((,mm ,m))
       (dxil-rec-hdr ,mm ,code ,(length str))
       ,@(loop for i below (length str)
               collect `(dxil-rec-op ,mm ,(char-code (char str i))))
       0)))

(defmacro dxil-rec-str-pfx (m code pfx str)
  (let ((mm (gensym "M")))
    `(let ((,mm ,m))
       (dxil-rec-hdr ,mm ,code ,(+ 1 (length str)))
       (dxil-rec-op ,mm ,pfx)
       ,@(loop for i below (length str)
               collect `(dxil-rec-op ,mm ,(char-code (char str i))))
       0)))

;;; ---- Constant and instruction builders (static subset) ----

(defun dxil-zigzag-i32 (v)
  "Zig-zag encode 32-bit pattern V read as signed i32 (bit 31 sign bit)."
  (declare (type (unsigned-byte 32) v))
  (if (logbitp 31 v)
      (logior (ash (- #x100000000 v) 1) 1)
      (ash v 1)))

(defun dxil-zigzag-u64 (v)
  "Zig-zag encode unsigned 64-bit constant V >= 0."
  (declare (type (unsigned-byte 64) v))
  (wrap 64 (ash v 1)))

(defun dxil-add-cst (m kind ty val)
  (declare (type dxil-module m) (type (unsigned-byte 8) kind)
           (type (unsigned-byte 32) ty) (type (unsigned-byte 64) val))
  (let ((n (dxm-cst-n m)))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n)
      (when (and (= (aref (dxm-cst-kind m) i) kind)
                 (= (aref (dxm-cst-ty m) i) ty)
                 (= (aref (dxm-cst-val m) i) val))
        (return-from dxil-add-cst i)))
    (if (< n +dxil-max-cst+)
        (progn
          (setf (aref (dxm-cst-kind m) n) kind
                (aref (dxm-cst-ty m) n) ty
                (aref (dxm-cst-val m) n) val
                (dxm-cst-n m) (wrap 32 (+ n 1)))
          n)
        (progn (setf (dxm-overflow m) 1) 0))))

(defun dxil-const-i32 (m v)
  (declare (type dxil-module m) (type (unsigned-byte 32) v))
  (dxil-add-cst m (if (= v 0) 2 0) +ty-i32+ v))

(defun dxil-const-i1 (m v)
  (declare (type dxil-module m) (type (unsigned-byte 8) v))
  (dxil-add-cst m (if (= v 0) 2 0) +ty-i1+ (if (= v 0) 0 1)))

(defun dxil-const-i8 (m v)
  (declare (type dxil-module m) (type (unsigned-byte 8) v))
  (dxil-add-cst m (if (= v 0) 2 0) +ty-i8+ v))

(defun dxil-const-f32 (m bits)
  (declare (type dxil-module m) (type (unsigned-byte 32) bits))
  (dxil-add-cst m (if (= bits 0) 2 1) +ty-f32+ bits))

(defun dxil-const-undef (m ty)
  (declare (type dxil-module m) (type (unsigned-byte 32) ty))
  (dxil-add-cst m 3 ty 0))

(defun dxil-const-i64 (m v)
  (declare (type dxil-module m) (type (unsigned-byte 64) v))
  (dxil-add-cst m (if (= v 0) 2 0) +ty-i64+ v))

(defun dxil-push-ins (m kind op ty has-res nargs a0 a1 a2 a3 a4 a5 a6 a7 a8)
  (declare (type dxil-module m) (type (unsigned-byte 8) kind has-res nargs)
           (type (unsigned-byte 32) op ty a0 a1 a2 a3 a4 a5 a6 a7 a8))
  (let ((n (dxm-ins-n m)))
    (declare (type (unsigned-byte 32) n))
    (if (< n +dxil-max-ins+)
        (let ((base (* n 9)))
          (declare (type (unsigned-byte 32) base))
          (setf (aref (dxm-ins-kind m) n) kind
                (aref (dxm-ins-op m) n) op
                (aref (dxm-ins-ty m) n) ty
                (aref (dxm-ins-has-res m) n) has-res
                (aref (dxm-ins-nargs m) n) nargs
                (aref (dxm-ins-args m) base)       a0
                (aref (dxm-ins-args m) (+ base 1)) a1
                (aref (dxm-ins-args m) (+ base 2)) a2
                (aref (dxm-ins-args m) (+ base 3)) a3
                (aref (dxm-ins-args m) (+ base 4)) a4
                (aref (dxm-ins-args m) (+ base 5)) a5
                (aref (dxm-ins-args m) (+ base 6)) a6
                (aref (dxm-ins-args m) (+ base 7)) a7
                (aref (dxm-ins-args m) (+ base 8)) a8
                (dxm-ins-n m) (wrap 32 (+ n 1)))
          (logior +vref-ins-bit+ n))
        (progn (setf (dxm-overflow m) 1) 0))))

(defun dxil-mark-fn (m fn-slot)
  (declare (type dxil-module m) (type (unsigned-byte 8) fn-slot))
  (setf (dxm-fn-used m) (logior (dxm-fn-used m) (ash 1 fn-slot)))
  0)

(defun dxil-emit-binop (m binop ty lhs rhs)
  (declare (type dxil-module m) (type (unsigned-byte 32) binop ty lhs rhs))
  (dxil-push-ins m +ins-binop+ binop ty 1 2 lhs rhs 0 0 0 0 0 0 0))

(defun dxil-emit-cmp2 (m pred ty lhs rhs)
  (declare (type dxil-module m) (type (unsigned-byte 32) pred ty lhs rhs))
  (dxil-push-ins m +ins-cmp2+ pred ty 1 2 lhs rhs 0 0 0 0 0 0 0))

(defun dxil-emit-select (m ty cond tval fval)
  (declare (type dxil-module m) (type (unsigned-byte 32) ty cond tval fval))
  (dxil-push-ins m +ins-select+ 0 ty 1 3 tval fval cond 0 0 0 0 0 0))

(defun dxil-emit-cast (m castop dst-ty val)
  (declare (type dxil-module m) (type (unsigned-byte 32) castop dst-ty val))
  (dxil-push-ins m +ins-cast+ castop dst-ty 1 1 val 0 0 0 0 0 0 0 0))

(defun dxil-emit-dxop1 (m fn-slot fn-ty dxop a0)
  (declare (type dxil-module m) (type (unsigned-byte 8) fn-slot)
           (type (unsigned-byte 32) fn-ty dxop a0))
  (dxil-mark-fn m fn-slot)
  (let ((c-op (dxil-const-i32 m dxop)))
    (dxil-push-ins m +ins-call+ fn-slot fn-ty 1 2 c-op a0 0 0 0 0 0 0 0)))

(defun dxil-emit-dxop2 (m fn-slot fn-ty dxop a0 a1)
  (declare (type dxil-module m) (type (unsigned-byte 8) fn-slot)
           (type (unsigned-byte 32) fn-ty dxop a0 a1))
  (dxil-mark-fn m fn-slot)
  (let ((c-op (dxil-const-i32 m dxop)))
    (dxil-push-ins m +ins-call+ fn-slot fn-ty 1 3 c-op a0 a1 0 0 0 0 0 0)))

(defun dxil-emit-dxop3 (m fn-slot fn-ty dxop a0 a1 a2)
  (declare (type dxil-module m) (type (unsigned-byte 8) fn-slot)
           (type (unsigned-byte 32) fn-ty dxop a0 a1 a2))
  (dxil-mark-fn m fn-slot)
  (let ((c-op (dxil-const-i32 m dxop)))
    (dxil-push-ins m +ins-call+ fn-slot fn-ty 1 4 c-op a0 a1 a2 0 0 0 0 0)))

(defun dxil-emit-dxop4 (m fn-slot fn-ty dxop a0 a1 a2 a3)
  (declare (type dxil-module m) (type (unsigned-byte 8) fn-slot)
           (type (unsigned-byte 32) fn-ty dxop a0 a1 a2 a3))
  (dxil-mark-fn m fn-slot)
  (let ((c-op (dxil-const-i32 m dxop)))
    (dxil-push-ins m +ins-call+ fn-slot fn-ty 1 5 c-op a0 a1 a2 a3 0 0 0 0)))

(defun dxil-ensure-uav-handle (m)
  (declare (type dxil-module m))
  (when (= (dxm-has-uav-handle m) 0)
    (dxil-mark-fn m +dfn-createhandle+)
    (let ((c-op (dxil-const-i32 m +dxop-createhandle+))
          (c-cls (dxil-const-i8 m 1))
          (c-rid (dxil-const-i32 m 0))
          (c-idx (dxil-const-i32 m 0))
          (c-nu (dxil-const-i1 m 0)))
      (setf (dxm-uav-count m) 1
            (dxm-uav-handle-vref m)
            (dxil-push-ins m +ins-call+ +dfn-createhandle+ +ty-fn-ch+ 1 5
                           c-op c-cls c-rid c-idx c-nu 0 0 0 0)
            (dxm-has-uav-handle m) 1)))
  (dxm-uav-handle-vref m))

(defun dxil-emit-uav-load (m idx)
  "Emit BufferLoad.i32 at element index IDX of UAV u0; returns i32 SSA vref."
  (declare (type dxil-module m) (type (unsigned-byte 32) idx))
  (let* ((h (dxil-ensure-uav-handle m))
         (c-op (dxil-const-i32 m +dxop-bufferload+))
         (c-idx (dxil-const-i32 m idx))
         (c-wot (dxil-const-i32 m 0)))
    (dxil-mark-fn m +dfn-bufferload+)
    (let ((ret (dxil-push-ins m +ins-call+ +dfn-bufferload+ +ty-fn-bld+ 1 4
                              c-op h c-idx c-wot 0 0 0 0 0)))
      (dxil-push-ins m +ins-extractval+ 0 +ty-i32+ 1 1 ret 0 0 0 0 0 0 0 0))))

(defun dxil-emit-uav-store (m idx val)
  "Emit BufferStore.i32 at element index IDX of UAV u0 storing i32 VAL."
  (declare (type dxil-module m) (type (unsigned-byte 32) idx val))
  (let* ((h (dxil-ensure-uav-handle m))
         (c-op (dxil-const-i32 m +dxop-bufferstore+))
         (c-idx (dxil-const-i32 m idx))
         (c-wot (dxil-const-i32 m 0))
         (c-undef (dxil-const-undef m +ty-i32+))
         (c-mask (dxil-const-i8 m 1)))
    (dxil-mark-fn m +dfn-bufferstore+)
    (dxil-push-ins m +ins-call+ +dfn-bufferstore+ +ty-fn-bst+ 0 9
                   c-op h c-idx c-wot val c-undef c-undef c-undef c-mask)))

(defun dxil-emit-ret-void (m)
  (declare (type dxil-module m))
  (setf (dxm-has-ret m) 1)
  (dxil-push-ins m +ins-ret+ 0 +ty-void+ 0 0 0 0 0 0 0 0 0 0 0))

(defun dxil-init-stage (m stage)
  "Initialize DXIL-MODULE M for STAGE (+dxil-stage-cs+, +dxil-stage-vs+, or +dxil-stage-ps+)."
  (declare (type dxil-module m) (type (unsigned-byte 8) stage))
  (setf (dxm-bc-len m) 0
        (dxm-bitbuf m) 0
        (dxm-bitcnt m) 0
        (dxm-cur-aw m) 2
        (dxm-blk-sp m) 0
        (dxm-out-len m) 0
        (dxm-overflow m) 0
        (dxm-cst-n m) 0
        (dxm-ins-n m) 0
        (dxm-fn-used m) 0
        (dxm-uav-count m) 0
        (dxm-uav-handle-vref m) 0
        (dxm-has-uav-handle m) 0
        (dxm-has-ret m) 0
        (dxm-stage m) stage
        (dxm-sig-in-n m) 0
        (dxm-sig-out-n m) 0
        (dxm-viewid-n m) 0)
  0)

(defun dxil-add-sig-in (m sem idx sysval interp reg mask rw)
  (declare (type dxil-module m) (type (unsigned-byte 8) sem sysval interp mask rw)
           (type (unsigned-byte 32) idx reg))
  (let ((i (dxm-sig-in-n m)))
    (when (< i +dxil-max-sig+)
      (setf (aref (dxm-sig-in-sem m) i) sem
            (aref (dxm-sig-in-idx m) i) idx
            (aref (dxm-sig-in-sysval m) i) sysval
            (aref (dxm-sig-in-interp m) i) interp
            (aref (dxm-sig-in-reg m) i) reg
            (aref (dxm-sig-in-mask m) i) mask
            (aref (dxm-sig-in-rw m) i) rw
            (dxm-sig-in-n m) (wrap 8 (+ i 1))))
    i))

(defun dxil-add-sig-out (m sem idx sysval interp reg mask rw)
  (declare (type dxil-module m) (type (unsigned-byte 8) sem sysval interp mask rw)
           (type (unsigned-byte 32) idx reg))
  (let ((i (dxm-sig-out-n m)))
    (when (< i +dxil-max-sig+)
      (setf (aref (dxm-sig-out-sem m) i) sem
            (aref (dxm-sig-out-idx m) i) idx
            (aref (dxm-sig-out-sysval m) i) sysval
            (aref (dxm-sig-out-interp m) i) interp
            (aref (dxm-sig-out-reg m) i) reg
            (aref (dxm-sig-out-mask m) i) mask
            (aref (dxm-sig-out-rw m) i) rw
            (dxm-sig-out-n m) (wrap 8 (+ i 1))))
    i))

(defun dxil-set-viewid (m in-scalars out-scalars mask0 mask1 mask2 mask3 mask4 mask5 mask6 mask7)
  (declare (type dxil-module m)
           (type (unsigned-byte 32) in-scalars out-scalars mask0 mask1 mask2 mask3 mask4 mask5 mask6 mask7))
  (let ((v (dxm-viewid-vals m)))
    (setf (aref v 0) in-scalars
          (aref v 1) out-scalars
          (aref v 2) mask0
          (aref v 3) mask1
          (aref v 4) mask2
          (aref v 5) mask3
          (aref v 6) mask4
          (aref v 7) mask5
          (aref v 8) mask6
          (aref v 9) mask7
          (dxm-viewid-n m) (wrap 8 (+ 2 (min 8 in-scalars)))))
  0)

(defun dxil-emit-load-input (m sig-id row col)
  "Emit dx.op.loadInput.f32 for SIG-ID, ROW, COL (0..3); returns f32 SSA vref."
  (declare (type dxil-module m) (type (unsigned-byte 32) sig-id row) (type (unsigned-byte 8) col))
  (let ((c-op (dxil-const-i32 m +dxop-loadinput+))
        (c-sig (dxil-const-i32 m sig-id))
        (c-row (dxil-const-i32 m row))
        (c-col (dxil-const-i8 m col))
        (c-undef (dxil-const-undef m +ty-i32+)))
    (dxil-mark-fn m +dfn-loadinput+)
    (dxil-push-ins m +ins-call+ +dfn-loadinput+ +ty-fn-ldin+ 1 5
                   c-op c-sig c-row c-col c-undef 0 0 0 0)))

(defun dxil-emit-store-output (m sig-id row col val)
  "Emit dx.op.storeOutput.f32 storing f32 VAL to SIG-ID, ROW, COL (0..3)."
  (declare (type dxil-module m) (type (unsigned-byte 32) sig-id row val) (type (unsigned-byte 8) col))
  (let ((c-op (dxil-const-i32 m +dxop-storeoutput+))
        (c-sig (dxil-const-i32 m sig-id))
        (c-row (dxil-const-i32 m row))
        (c-col (dxil-const-i8 m col)))
    (dxil-mark-fn m +dfn-storeoutput+)
    (dxil-push-ins m +ins-call+ +dfn-storeoutput+ +ty-fn-stout+ 0 5
                   c-op c-sig c-row c-col val 0 0 0 0)))

;;; ---- Bitcode serialization helpers (static subset) ----

(defun dxil-emit-types (m)
  (declare (type dxil-module m))
  (let ((gfx (/= (dxm-stage m) +dxil-stage-cs+)))
    (dxil-enter-block m +bc-type+ (if gfx 6 5))
    (dxil-rec1 m +type-numentry+ (if gfx +ty-gfx-count+ +ty-count+))
  (dxil-rec0 m +type-void+)
  (dxil-rec1 m +type-integer+ 1)
  (dxil-rec1 m +type-integer+ 8)
  (dxil-rec1 m +type-integer+ 32)
  (dxil-rec0 m +type-float+)
  (dxil-rec0 m +type-double+)
  (dxil-rec0 m +type-metadata+)
  (dxil-rec2 m +type-pointer+ +ty-i8+ 0)
  (dxil-rec-str m +type-struct-name+ "dx.types.Handle")
  (dxil-rec2 m +type-struct-named+ 0 +ty-i8ptr+)
  (dxil-rec-str m +type-struct-name+ "dx.types.ResRet.i32")
  (dxil-rec-hdr m +type-struct-named+ 6)
  (dxil-rec-op m 0)
  (dotimes (i 5) (dxil-rec-op m +ty-i32+))
  (dxil-rec-str m +type-struct-name+ "class.RWStructuredBuffer<unsigned int>")
  (dxil-rec2 m +type-struct-named+ 0 +ty-i32+)
  (dxil-rec2 m +type-pointer+ +ty-uav-buf+ 0)
  (dxil-rec2 m +type-function+ 0 +ty-void+)
  (dxil-rec2 m +type-pointer+ +ty-fn-main+ 0)
  ;; 14: CreateHandle
  (dxil-rec-hdr m +type-function+ 7)
  (dxil-rec-op m 0) (dxil-rec-op m +ty-handle+)
  (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i8+) (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i1+)
  ;; 15: BufferLoad.i32
  (dxil-rec-hdr m +type-function+ 6)
  (dxil-rec-op m 0) (dxil-rec-op m +ty-resret+)
  (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-handle+) (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i32+)
  ;; 16: BufferStore.i32
  (dxil-rec-hdr m +type-function+ 11)
  (dxil-rec-op m 0) (dxil-rec-op m +ty-void+)
  (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-handle+)
  (dotimes (i 6) (dxil-rec-op m +ty-i32+))
  (dxil-rec-op m +ty-i8+)
  ;; 17..20: unary/binary/tertiary/quaternary i32
  (dxil-rec4 m +type-function+ 0 +ty-i32+ +ty-i32+ +ty-i32+)
  (dxil-rec5 m +type-function+ 0 +ty-i32+ +ty-i32+ +ty-i32+ +ty-i32+)
  (dxil-rec-hdr m +type-function+ 6)
  (dxil-rec-op m 0) (dxil-rec-op m +ty-i32+) (dotimes (i 4) (dxil-rec-op m +ty-i32+))
  (dxil-rec-hdr m +type-function+ 7)
  (dxil-rec-op m 0) (dxil-rec-op m +ty-i32+) (dotimes (i 5) (dxil-rec-op m +ty-i32+))
  ;; 21..23: unary/binary/tertiary f32
  (dxil-rec4 m +type-function+ 0 +ty-f32+ +ty-i32+ +ty-f32+)
  (dxil-rec5 m +type-function+ 0 +ty-f32+ +ty-i32+ +ty-f32+ +ty-f32+)
  (dxil-rec-hdr m +type-function+ 6)
  (dxil-rec-op m 0) (dxil-rec-op m +ty-f32+) (dxil-rec-op m +ty-i32+) (dotimes (i 3) (dxil-rec-op m +ty-f32+))
  ;; 24: isSpecialFloat.f32
  (dxil-rec4 m +type-function+ 0 +ty-i1+ +ty-i32+ +ty-f32+)
  ;; 25: atomicBinOp.i32
  (dxil-rec-hdr m +type-function+ 9)
  (dxil-rec-op m 0) (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-handle+)
  (dotimes (i 5) (dxil-rec-op m +ty-i32+))
  ;; 26: atomicCompareExchange.i32
  (dxil-rec-hdr m +type-function+ 10)
  (dxil-rec-op m 0) (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-handle+)
  (dotimes (i 6) (dxil-rec-op m +ty-i32+))
  ;; 27: barrier
  (dxil-rec4 m +type-function+ 0 +ty-void+ +ty-i32+ +ty-i32+)
  ;; 28: tertiary.f64
  (dxil-rec-hdr m +type-function+ 6)
  (dxil-rec-op m 0) (dxil-rec-op m +ty-f64+) (dxil-rec-op m +ty-i32+) (dotimes (i 3) (dxil-rec-op m +ty-f64+))
  ;; 29: i64
  (dxil-rec1 m +type-integer+ 64)
  (when (/= (dxm-stage m) +dxil-stage-cs+)
    ;; 30: loadInput.f32 : float (i32, i32, i32, i8, i32)
    (dxil-rec-hdr m +type-function+ 7)
    (dxil-rec-op m 0) (dxil-rec-op m +ty-f32+)
    (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i32+)
    (dxil-rec-op m +ty-i8+) (dxil-rec-op m +ty-i32+)
    ;; 31: storeOutput.f32 : void (i32, i32, i32, i8, float)
    (dxil-rec-hdr m +type-function+ 7)
    (dxil-rec-op m 0) (dxil-rec-op m +ty-void+)
    (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i32+) (dxil-rec-op m +ty-i32+)
    (dxil-rec-op m +ty-i8+) (dxil-rec-op m +ty-f32+)
    ;; 32: [viewid-n x i32]
    (dxil-rec2 m +type-array+ (max 2 (dxm-viewid-n m)) +ty-i32+))
    (dxil-exit-block m)))

(defun dxil-emit-fn-decl (m fn-ty is-proto paramattr)
  (declare (type dxil-module m) (type (unsigned-byte 32) fn-ty is-proto paramattr))
  (dxil-rec-hdr m +mod-function+ 15)
  (dxil-rec-op m fn-ty)
  (dxil-rec-op m 0)
  (dxil-rec-op m is-proto)
  (dxil-rec-op m 0)
  (dxil-rec-op m paramattr)
  (dotimes (i 10) (dxil-rec-op m 0))
  0)

(defun dxil-fn-type-of (slot)
  (declare (type (unsigned-byte 8) slot))
  (case slot
    (0 +ty-fn-ch+) (1 +ty-fn-bld+) (2 +ty-fn-bst+)
    (3 +ty-fn-u1i+) (4 +ty-fn-u1i+) (5 +ty-fn-b2i+) (6 +ty-fn-t3i+) (7 +ty-fn-q4i+)
    (8 +ty-fn-u1f+) (9 +ty-fn-b2f+) (10 +ty-fn-t3f+) (11 +ty-fn-spf+)
    (12 +ty-fn-atb+) (13 +ty-fn-atcas+) (14 +ty-fn-bar+) (15 +ty-fn-t3d+)
    (16 +ty-fn-ldin+) (17 +ty-fn-stout+)
    (t +ty-fn-u1i+)))

(defun dxil-fn-attr-of (slot)
  (declare (type (unsigned-byte 8) slot))
  (cond
    ((or (= slot +dfn-createhandle+) (= slot +dfn-bufferload+)) 2)
    ((or (= slot +dfn-bufferstore+) (= slot +dfn-atomic-bin+)
         (= slot +dfn-atomic-cas+) (= slot +dfn-barrier+)
         (= slot +dfn-storeoutput+)) 3)
    (t 1)))

(defun dxil-emit-fn-name (m slot vid)
  (declare (type dxil-module m) (type (unsigned-byte 8) slot) (type (unsigned-byte 32) vid))
  (case slot
    (0  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.createHandle"))
    (1  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.bufferLoad.i32"))
    (2  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.bufferStore.i32"))
    (3  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.unary.i32"))
    (4  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.unaryBits.i32"))
    (5  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.binary.i32"))
    (6  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.tertiary.i32"))
    (7  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.quaternary.i32"))
    (8  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.unary.f32"))
    (9  (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.binary.f32"))
    (10 (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.tertiary.f32"))
    (11 (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.isSpecialFloat.f32"))
    (12 (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.atomicBinOp.i32"))
    (13 (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.atomicCompareExchange.i32"))
    (14 (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.barrier"))
    (15 (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.tertiary.f64"))
    (16 (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.loadInput.f32"))
    (17 (dxil-rec-str-pfx m +vst-entry+ vid "dx.op.storeOutput.f32")))
  0)

(defun dxil-resolve-vref (m vref cst-base)
  (declare (type dxil-module m) (type (unsigned-byte 32) vref cst-base))
  (if (/= (logand vref +vref-ins-bit+) 0)
      (aref (dxm-ins-vid m) (logand vref #x7FFFFFFF))
      (+ cst-base vref)))

(defun dxil-md-sysval (sv)
  (declare (type (unsigned-byte 8) sv))
  (case sv (1 3) (64 16) (t 0)))

(defun dxil-emit-sem-md (m code)
  (declare (type dxil-module m) (type (unsigned-byte 8) code))
  (case code
    (0 (dxil-rec-str m +md-string+ "TEXCOORD"))
    (1 (dxil-rec-str m +md-string+ "SV_Position"))
    (2 (dxil-rec-str m +md-string+ "COLOR"))
    (t (dxil-rec-str m +md-string+ "SV_Target")))
  0)

(defun dxil-prep-gfx-consts (m)
  (declare (type dxil-module m))
  (dxil-const-i32 m 0)
  (dxil-const-i32 m 1)
  (dxil-const-i32 m 3)
  (dxil-const-i32 m 4)
  (dxil-const-i8 m 0)
  (dxil-const-i8 m 4)
  (dxil-const-i8 m 9)
  (dotimes (i (dxm-sig-in-n m))
    (dxil-const-i32 m i)
    (dxil-const-i32 m (aref (dxm-sig-in-idx m) i))
    (dxil-const-i32 m (aref (dxm-sig-in-reg m) i))
    (dxil-const-i8 m (dxil-md-sysval (aref (dxm-sig-in-sysval m) i)))
    (dxil-const-i8 m (aref (dxm-sig-in-interp m) i))
    (when (/= (aref (dxm-sig-in-rw m) i) 0)
      (dxil-const-i32 m (aref (dxm-sig-in-rw m) i))))
  (dotimes (i (dxm-sig-out-n m))
    (dxil-const-i32 m i)
    (dxil-const-i32 m (aref (dxm-sig-out-idx m) i))
    (dxil-const-i32 m (aref (dxm-sig-out-reg m) i))
    (dxil-const-i8 m (dxil-md-sysval (aref (dxm-sig-out-sysval m) i)))
    (dxil-const-i8 m (aref (dxm-sig-out-interp m) i))
    (when (/= (aref (dxm-sig-out-rw m) i) 0)
      (dxil-const-i32 m (aref (dxm-sig-out-rw m) i))))
  0)

(defun dxil-emit-gfx-sig-elem (m cst-base md-n id sem idx sv interp reg rw)
  (declare (type dxil-module m) (type (unsigned-byte 32) cst-base md-n id idx reg)
           (type (unsigned-byte 8) sem sv interp rw))
  (let* ((c-id (+ cst-base (dxil-const-i32 m id)))
         (c-idx (+ cst-base (dxil-const-i32 m idx)))
         (c-reg (+ cst-base (dxil-const-i32 m reg)))
         (c-1 (+ cst-base (dxil-const-i32 m 1)))
         (c-3 (+ cst-base (dxil-const-i32 m 3)))
         (c-i8-0 (+ cst-base (dxil-const-i8 m 0)))
         (c-i8-4 (+ cst-base (dxil-const-i8 m 4)))
         (c-i8-9 (+ cst-base (dxil-const-i8 m 9)))
         (c-sv (+ cst-base (dxil-const-i8 m (dxil-md-sysval sv))))
         (c-interp (+ cst-base (dxil-const-i8 m interp)))
         (n md-n)
         (ref-id 0) (ref-sem 0) (ref-ty9 0) (ref-sv 0) (ref-idx 0)
         (ref-idxn 0) (ref-int 0) (ref-1 0) (ref-c4 0) (ref-reg 0) (ref-c0 0) (ref-use 0))
    (declare (type (unsigned-byte 32) c-id c-idx c-reg c-1 c-3 c-i8-0 c-i8-4 c-i8-9 c-sv c-interp n
                   ref-id ref-sem ref-ty9 ref-sv ref-idx ref-idxn ref-int ref-1 ref-c4 ref-reg ref-c0 ref-use))
    (dxil-rec2 m +md-value+ +ty-i32+ c-id)      (setq ref-id (+ n 1) n (+ n 1))
    (dxil-emit-sem-md m sem)                    (setq ref-sem (+ n 1) n (+ n 1))
    (dxil-rec2 m +md-value+ +ty-i8+ c-i8-9)     (setq ref-ty9 (+ n 1) n (+ n 1))
    (dxil-rec2 m +md-value+ +ty-i8+ c-sv)       (setq ref-sv (+ n 1) n (+ n 1))
    (dxil-rec2 m +md-value+ +ty-i32+ c-idx)     (setq ref-idx (+ n 1) n (+ n 1))
    (dxil-rec1 m +md-node+ ref-idx)             (setq ref-idxn (+ n 1) n (+ n 1))
    (dxil-rec2 m +md-value+ +ty-i8+ c-interp)   (setq ref-int (+ n 1) n (+ n 1))
    (dxil-rec2 m +md-value+ +ty-i32+ c-1)       (setq ref-1 (+ n 1) n (+ n 1))
    (dxil-rec2 m +md-value+ +ty-i8+ c-i8-4)     (setq ref-c4 (+ n 1) n (+ n 1))
    (dxil-rec2 m +md-value+ +ty-i32+ c-reg)     (setq ref-reg (+ n 1) n (+ n 1))
    (dxil-rec2 m +md-value+ +ty-i8+ c-i8-0)     (setq ref-c0 (+ n 1) n (+ n 1))
    (when (/= rw 0)
      (let ((c-rw (+ cst-base (dxil-const-i32 m rw)))
            (ref-3 0) (ref-rw 0))
        (declare (type (unsigned-byte 32) c-rw ref-3 ref-rw))
        (dxil-rec2 m +md-value+ +ty-i32+ c-3)   (setq ref-3 (+ n 1) n (+ n 1))
        (dxil-rec2 m +md-value+ +ty-i32+ c-rw)  (setq ref-rw (+ n 1) n (+ n 1))
        (dxil-rec2 m +md-node+ ref-3 ref-rw)    (setq ref-use (+ n 1) n (+ n 1))))
    (dxil-rec-hdr m +md-node+ 11)
    (dxil-rec-op m ref-id)
    (dxil-rec-op m ref-sem)
    (dxil-rec-op m ref-ty9)
    (dxil-rec-op m ref-sv)
    (dxil-rec-op m ref-idxn)
    (dxil-rec-op m ref-int)
    (dxil-rec-op m ref-1)
    (dxil-rec-op m ref-c4)
    (dxil-rec-op m ref-reg)
    (dxil-rec-op m ref-c0)
    (dxil-rec-op m ref-use)
    (+ n 1)))

(defun dxil-emit-gfx-metadata (m cst-base c-1 c-0 c-7 c-6 viewid-vid)
  (declare (type dxil-module m) (type (unsigned-byte 32) cst-base c-1 c-0 c-7 c-6 viewid-vid))
  (let ((n 12)
        (in-refs (dxm-tmp-in m))
        (out-refs (dxm-tmp-out m))
        (ref-in 0) (ref-out 0) (ref-sigs 0) (ref-ep 0) (idx-vid 0))
    (declare (type (unsigned-byte 32) n ref-in ref-out ref-sigs ref-ep idx-vid))
    (dxil-enter-block m +bc-metadata+ 3)
    (dxil-rec-str m +md-string+ "xspe")                      ; 0
    (dxil-rec1 m +md-node+ 1)                               ; 1: !{!0}
    (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-1))      ; 2
    (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-0))      ; 3
    (dxil-rec2 m +md-node+ 3 4)                             ; 4: !{1, 0}
    (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-7))      ; 5
    (dxil-rec2 m +md-node+ 3 6)                             ; 6: !{1, 7}
    (if (= (dxm-stage m) +dxil-stage-vs+)
        (dxil-rec-str m +md-string+ "vs")
        (dxil-rec-str m +md-string+ "ps"))                  ; 7
    (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-6))      ; 8
    (dxil-rec3 m +md-node+ 8 9 4)                           ; 9: !{"vs"|"ps", 6, 0}
    (dxil-rec2 m +md-value+ +ty-pfn-main+ 0)                ; 10
    (dxil-rec-str m +md-string+ "main")                      ; 11
    (when (> (dxm-viewid-n m) 0)
      (dxil-rec2 m +md-value+ +ty-viewid-arr+ viewid-vid)
      (setq idx-vid n n (+ n 1))
      (dxil-rec1 m +md-node+ (+ idx-vid 1))
      (setq idx-vid n n (+ n 1)))
    (dotimes (i (dxm-sig-in-n m))
      (setq n (dxil-emit-gfx-sig-elem
               m cst-base n i
               (aref (dxm-sig-in-sem m) i) (aref (dxm-sig-in-idx m) i)
               (aref (dxm-sig-in-sysval m) i) (aref (dxm-sig-in-interp m) i)
               (aref (dxm-sig-in-reg m) i) (aref (dxm-sig-in-rw m) i)))
      (setf (aref in-refs i) n))
    (when (> (dxm-sig-in-n m) 0)
      (dxil-rec-hdr m +md-node+ (dxm-sig-in-n m))
      (dotimes (i (dxm-sig-in-n m))
        (dxil-rec-op m (aref in-refs i)))
      (setq n (+ n 1) ref-in n))
    (dotimes (i (dxm-sig-out-n m))
      (setq n (dxil-emit-gfx-sig-elem
               m cst-base n i
               (aref (dxm-sig-out-sem m) i) (aref (dxm-sig-out-idx m) i)
               (aref (dxm-sig-out-sysval m) i) (aref (dxm-sig-out-interp m) i)
               (aref (dxm-sig-out-reg m) i) (aref (dxm-sig-out-rw m) i)))
      (setf (aref out-refs i) n))
    (when (> (dxm-sig-out-n m) 0)
      (dxil-rec-hdr m +md-node+ (dxm-sig-out-n m))
      (dotimes (i (dxm-sig-out-n m))
        (dxil-rec-op m (aref out-refs i)))
      (setq n (+ n 1) ref-out n))
    (dxil-rec3 m +md-node+ ref-in ref-out 0)
    (setq n (+ n 1) ref-sigs n)
    (dxil-rec5 m +md-node+ 11 12 ref-sigs 0 0)
    (setq ref-ep n)
    (dxil-rec-str m +md-name+ "llvm.ident")     (dxil-rec1 m +md-named-node+ 1)
    (dxil-rec-str m +md-name+ "dx.version")     (dxil-rec1 m +md-named-node+ 4)
    (dxil-rec-str m +md-name+ "dx.valver")      (dxil-rec1 m +md-named-node+ 6)
    (dxil-rec-str m +md-name+ "dx.shaderModel") (dxil-rec1 m +md-named-node+ 9)
    (when (> (dxm-viewid-n m) 0)
      (dxil-rec-str m +md-name+ "dx.viewIdState") (dxil-rec1 m +md-named-node+ idx-vid))
    (dxil-rec-str m +md-name+ "dx.entryPoints") (dxil-rec1 m +md-named-node+ ref-ep)
    (dxil-exit-block m)
    0))

(defun dxil-emit-bitcode (m)
  "Serialize the complete LLVM 3.7 bitcode module into M's BC buffer."
  (declare (type dxil-module m))
  (setf (dxm-bc-len m) 0
        (dxm-bitbuf m) 0
        (dxm-bitcnt m) 0
        (dxm-cur-aw m) 2
        (dxm-blk-sp m) 0)
  (when (= (dxm-has-ret m) 0)
    (dxil-emit-ret-void m))
  (when (/= (dxm-stage m) +dxil-stage-cs+)
    (dxil-prep-gfx-consts m))
  (let* ((c-1    (dxil-const-i32 m 1))
         (c-0    (dxil-const-i32 m 0))
         (c-8    (if (= (dxm-stage m) +dxil-stage-cs+) (dxil-const-i32 m 8) (dxil-const-i32 m 7)))
         (c-6    (dxil-const-i32 m 6))
         (c-4    (dxil-const-i32 m 4))
         (c-12   (dxil-const-i32 m 12))
         (c-i1-0 (dxil-const-i1 m 0))
         (c-shf  (if (= (dxm-stage m) +dxil-stage-cs+)
                     (dxil-const-i64 m (if (> (dxm-uav-count m) 0) 16 0))
                     0))
         (c-uav  (if (and (= (dxm-stage m) +dxil-stage-cs+) (> (dxm-uav-count m) 0))
                     (dxil-const-undef m +ty-uav-ptr+)
                     0))
         (c-tx   (if (= (dxm-stage m) +dxil-stage-cs+) (dxil-const-i32 m (dxm-num-threads-x m)) 0))
         (c-ty   (if (= (dxm-stage m) +dxil-stage-cs+) (dxil-const-i32 m (dxm-num-threads-y m)) 0))
         (c-tz   (if (= (dxm-stage m) +dxil-stage-cs+) (dxil-const-i32 m (dxm-num-threads-z m)) 0))
         (next-vid 1))
    (declare (type (unsigned-byte 32) c-1 c-0 c-8 c-6 c-4 c-12 c-i1-0 c-shf c-uav c-tx c-ty c-tz next-vid))

    (dxil-emit-u32 m +dxil-bc-magic+)
    (dxil-enter-block m +bc-module+ 3)
    (dxil-rec1 m +mod-version+ 1)

    ;; ParamAttr Group Block (10)
    (dxil-enter-block m +bc-paramattr-group+ 3)
    (dxil-rec-hdr m +pa-grp-entry+ 6) (dxil-rec-op m 1) (dxil-rec-op m #xFFFFFFFF) (dxil-rec-op m 0) (dxil-rec-op m 18) (dxil-rec-op m 0) (dxil-rec-op m 20)
    (dxil-rec-hdr m +pa-grp-entry+ 6) (dxil-rec-op m 2) (dxil-rec-op m #xFFFFFFFF) (dxil-rec-op m 0) (dxil-rec-op m 18) (dxil-rec-op m 0) (dxil-rec-op m 21)
    (dxil-rec-hdr m +pa-grp-entry+ 4) (dxil-rec-op m 3) (dxil-rec-op m #xFFFFFFFF) (dxil-rec-op m 0) (dxil-rec-op m 18)
    (dxil-exit-block m)

    ;; ParamAttr Block (9)
    (dxil-enter-block m +bc-paramattr+ 3)
    (dxil-rec1 m +pa-entry+ 1)
    (dxil-rec1 m +pa-entry+ 2)
    (dxil-rec1 m +pa-entry+ 3)
    (dxil-exit-block m)

    ;; Type Block (17)
    (dxil-emit-types m)

    ;; Triple & Datalayout
    (dxil-rec-str m +mod-triple+ "dxil-ms-dx")
    (dxil-rec-str m +mod-datalayout+ "e-m:e-p:32:32-i1:32-i8:32-i16:32-i32:32-i64:64-f16:32-f32:32-f64:64-n8:16:32:64")

    ;; Function declarations: @main (vid 0), then used dx.op.* (vid 1..)
    (dxil-emit-fn-decl m +ty-fn-main+ 0 0)
    (dotimes (slot +dfn-count+)
      (when (/= (logand (dxm-fn-used m) (ash 1 slot)) 0)
        (setf (aref (dxm-fn-vid m) slot) next-vid)
        (setq next-vid (wrap 32 (+ next-vid 1)))
        (dxil-emit-fn-decl m (dxil-fn-type-of slot) 1 (dxil-fn-attr-of slot))))

    ;; Constants Block (11)
    (let ((cst-base next-vid)
          (cur-ty #xFFFFFFFF)
          (viewid-vid 0))
      (declare (type (unsigned-byte 32) cst-base cur-ty viewid-vid))
      (dxil-enter-block m +bc-constants+ 4)
      (dotimes (i (dxm-cst-n m))
        (let ((ty (aref (dxm-cst-ty m) i))
              (kind (aref (dxm-cst-kind m) i))
              (val (aref (dxm-cst-val m) i)))
          (declare (type (unsigned-byte 32) ty) (type (unsigned-byte 8) kind) (type (unsigned-byte 64) val))
          (unless (= ty cur-ty)
            (dxil-rec1 m +cst-settype+ ty)
            (setq cur-ty ty))
          (cond
            ((= kind 2) (dxil-rec0 m +cst-null+))
            ((= kind 3) (dxil-rec0 m +cst-undef+))
            ((= kind 1) (dxil-rec1 m +cst-float+ val))
            ((= ty +ty-i64+) (dxil-rec1 m +cst-integer+ (dxil-zigzag-u64 val)))
            (t (dxil-rec1 m +cst-integer+ (dxil-zigzag-i32 (ldb (byte 32 0) val)))))))
      (when (and (/= (dxm-stage m) +dxil-stage-cs+) (> (dxm-viewid-n m) 0))
        (dxil-rec1 m +cst-settype+ +ty-viewid-arr+)
        (dxil-rec-hdr m +cst-data+ (dxm-viewid-n m))
        (dotimes (k (dxm-viewid-n m))
          (dxil-rec-op m (aref (dxm-viewid-vals m) k)))
        (setq viewid-vid (wrap 32 (+ cst-base (dxm-cst-n m)))))
      (dxil-exit-block m)
      (setq next-vid (wrap 32 (+ cst-base (dxm-cst-n m)
                                 (if (and (/= (dxm-stage m) +dxil-stage-cs+) (> (dxm-viewid-n m) 0)) 1 0))))

      ;; Assign instruction value IDs before emitting metadata / function body
      (let ((iv next-vid))
        (declare (type (unsigned-byte 32) iv))
        (dotimes (i (dxm-ins-n m))
          (setf (aref (dxm-ins-vid m) i) iv)
          (when (= (aref (dxm-ins-has-res m) i) 1)
            (setq iv (wrap 32 (+ iv 1))))))

      ;; Metadata Block (15)
      (if (/= (dxm-stage m) +dxil-stage-cs+)
          (dxil-emit-gfx-metadata m cst-base c-1 c-0 c-8 c-6 viewid-vid)
          (progn
            (dxil-enter-block m +bc-metadata+ 3)
            (dxil-rec-str m +md-string+ "xspe")                      ; 0
            (dxil-rec1 m +md-node+ 1)                               ; 1: !{!0}
            (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-1))      ; 2: i32 1
            (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-0))      ; 3: i32 0
            (dxil-rec2 m +md-node+ 3 4)                             ; 4: !{1, 0}
            (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-8))      ; 5: i32 8
            (dxil-rec2 m +md-node+ 3 6)                             ; 6: !{1, 8}
            (dxil-rec-str m +md-string+ "cs")                        ; 7
            (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-6))      ; 8: i32 6
            (dxil-rec3 m +md-node+ 8 9 4)                           ; 9: !{"cs", 6, 0}
            (dxil-rec2 m +md-value+ +ty-pfn-main+ 0)                ; 10: void()* @main
            (dxil-rec-str m +md-string+ "main")                      ; 11
            (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-4))      ; 12: i32 4
            (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-tx))     ; 13
            (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-ty))     ; 14
            (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-tz))     ; 15
            (dxil-rec3 m +md-node+ 14 15 16)                        ; 16: !{tx, ty, tz}
            (if (> (dxm-uav-count m) 0)
                (progn
                  (dxil-rec2 m +md-value+ +ty-i64+ (+ cst-base c-shf))  ; 17: i64 16
                  (dxil-rec4 m +md-node+ 4 18 13 17)                    ; 18: !{0, i64 16, 4, !16}
                  (dxil-rec2 m +md-value+ +ty-uav-ptr+ (+ cst-base c-uav)) ; 19: uav* undef
                  (dxil-rec-str m +md-string+ "")                       ; 20: !""
                  (dxil-rec2 m +md-value+ +ty-i32+ (+ cst-base c-12))   ; 21: i32 12
                  (dxil-rec2 m +md-value+ +ty-i1+ (+ cst-base c-i1-0))  ; 22: i1 false
                  (dxil-rec2 m +md-node+ 3 13)                          ; 23: !{1, 4}
                  ;; 24: !{0, uav* undef, !"", 0, 0, 1, 12, false, false, false, !23}
                  (dxil-rec-hdr m +md-node+ 11)
                  (dxil-rec-op m 4) (dxil-rec-op m 20) (dxil-rec-op m 21) (dxil-rec-op m 4)
                  (dxil-rec-op m 4) (dxil-rec-op m 3) (dxil-rec-op m 22) (dxil-rec-op m 23)
                  (dxil-rec-op m 23) (dxil-rec-op m 23) (dxil-rec-op m 24)
                  (dxil-rec1 m +md-node+ 25)                            ; 25: !{!24}
                  (dxil-rec4 m +md-node+ 0 26 0 0)                      ; 26: !{null, !25, null, null}
                  (dxil-rec5 m +md-node+ 11 12 0 27 19)                 ; 27: !{@main, "main", null, !26, !18}
                  (dxil-rec-str m +md-name+ "llvm.ident")     (dxil-rec1 m +md-named-node+ 1)
                  (dxil-rec-str m +md-name+ "dx.version")     (dxil-rec1 m +md-named-node+ 4)
                  (dxil-rec-str m +md-name+ "dx.valver")      (dxil-rec1 m +md-named-node+ 6)
                  (dxil-rec-str m +md-name+ "dx.shaderModel") (dxil-rec1 m +md-named-node+ 9)
                  (dxil-rec-str m +md-name+ "dx.resources")   (dxil-rec1 m +md-named-node+ 26)
                  (dxil-rec-str m +md-name+ "dx.entryPoints") (dxil-rec1 m +md-named-node+ 27))
                (progn
                  (dxil-rec2 m +md-node+ 13 17)                         ; 17: !{4, !16}
                  (dxil-rec5 m +md-node+ 11 12 0 0 18)                  ; 18: !{@main, "main", null, null, !17}
                  (dxil-rec-str m +md-name+ "llvm.ident")     (dxil-rec1 m +md-named-node+ 1)
                  (dxil-rec-str m +md-name+ "dx.version")     (dxil-rec1 m +md-named-node+ 4)
                  (dxil-rec-str m +md-name+ "dx.valver")      (dxil-rec1 m +md-named-node+ 6)
                  (dxil-rec-str m +md-name+ "dx.shaderModel") (dxil-rec1 m +md-named-node+ 9)
                  (dxil-rec-str m +md-name+ "dx.entryPoints") (dxil-rec1 m +md-named-node+ 18)))
            (dxil-exit-block m)))

      ;; Value Symbol Table Block (14)
      (dxil-enter-block m +bc-value-symtab+ 4)
      (dxil-rec-str-pfx m +vst-entry+ 0 "main")
      (dotimes (slot +dfn-count+)
        (when (/= (logand (dxm-fn-used m) (ash 1 slot)) 0)
          (dxil-emit-fn-name m slot (aref (dxm-fn-vid m) slot))))
      (dxil-exit-block m)

      ;; Function Block (12) for @main
      (dxil-enter-block m +bc-function+ 4)
      (dxil-rec1 m +func-declareblocks+ 1)
      (dotimes (i (dxm-ins-n m))
        (let ((kind (aref (dxm-ins-kind m) i))
              (op   (aref (dxm-ins-op m) i))
              (ty   (aref (dxm-ins-ty m) i))
              (nargs (aref (dxm-ins-nargs m) i))
              (cur  (aref (dxm-ins-vid m) i))
              (base (* i 9)))
          (declare (type (unsigned-byte 8) kind nargs)
                   (type (unsigned-byte 32) op ty cur base))
          (cond
            ((= kind +ins-binop+)
             (let ((a0 (dxil-resolve-vref m (aref (dxm-ins-args m) base) cst-base))
                   (a1 (dxil-resolve-vref m (aref (dxm-ins-args m) (+ base 1)) cst-base)))
               (dxil-rec3 m +func-inst-binop+ (- cur a0) (- cur a1) op)))
            ((= kind +ins-cmp2+)
             (let ((a0 (dxil-resolve-vref m (aref (dxm-ins-args m) base) cst-base))
                   (a1 (dxil-resolve-vref m (aref (dxm-ins-args m) (+ base 1)) cst-base)))
               (dxil-rec3 m +func-inst-cmp2+ (- cur a0) (- cur a1) op)))
            ((= kind +ins-select+)
             (let ((a0 (dxil-resolve-vref m (aref (dxm-ins-args m) base) cst-base))
                   (a1 (dxil-resolve-vref m (aref (dxm-ins-args m) (+ base 1)) cst-base))
                   (a2 (dxil-resolve-vref m (aref (dxm-ins-args m) (+ base 2)) cst-base)))
               (dxil-rec3 m +func-inst-vselect+ (- cur a0) (- cur a1) (- cur a2))))
            ((= kind +ins-cast+)
             (let ((a0 (dxil-resolve-vref m (aref (dxm-ins-args m) base) cst-base)))
               (dxil-rec3 m +func-inst-cast+ (- cur a0) ty op)))
            ((= kind +ins-extractval+)
             (let ((a0 (dxil-resolve-vref m (aref (dxm-ins-args m) base) cst-base))
                   (idx (aref (dxm-ins-args m) (+ base 1))))
               (dxil-rec2 m +func-inst-extractval+ (- cur a0) idx)))
            ((= kind +ins-call+)
             (let ((fvid (aref (dxm-fn-vid m) op)))
               (declare (type (unsigned-byte 32) fvid))
               (dxil-rec-hdr m +func-inst-call+ (+ 4 nargs))
               (dxil-rec-op m 0)
               (dxil-rec-op m #x8000)
               (dxil-rec-op m ty)
               (dxil-rec-op m (- cur fvid))
               (dotimes (k nargs)
                 (let ((av (dxil-resolve-vref m (aref (dxm-ins-args m) (+ base k)) cst-base)))
                   (dxil-rec-op m (- cur av))))))
            ((= kind +ins-ret+)
             (dxil-rec0 m +func-inst-ret+)))))
      (dxil-exit-block m))

    (dxil-exit-block m)
    (dxil-align32 m)
    (dxm-bc-len m)))

;;; ---- DXBC Container Writer (static subset) ----

(defun dxil-out-byte (m b)
  (declare (type dxil-module m) (type (unsigned-byte 8) b))
  (let ((i (dxm-out-len m)))
    (if (< i +dxil-buf-cap+)
        (progn
          (setf (aref (dxm-out m) i) b)
          (setf (dxm-out-len m) (wrap 32 (+ i 1))))
        (setf (dxm-overflow m) 1)))
  0)

(defun dxil-out-u32 (m v)
  (declare (type dxil-module m) (type (unsigned-byte 32) v))
  (dxil-out-byte m (ldb (byte 8 0) v))
  (dxil-out-byte m (ldb (byte 8 8) v))
  (dxil-out-byte m (ldb (byte 8 16) v))
  (dxil-out-byte m (ldb (byte 8 24) v))
  0)

(defun dxil-out-fourcc (m a b c d)
  (declare (type dxil-module m) (type (unsigned-byte 8) a b c d))
  (dxil-out-byte m a) (dxil-out-byte m b) (dxil-out-byte m c) (dxil-out-byte m d))

(defun dxil-sem-len (code)
  (declare (type (unsigned-byte 8) code))
  (case code (0 9) (1 12) (2 6) (t 10))) ; includes trailing NUL

(defun dxil-out-sem-str (m code)
  (declare (type dxil-module m) (type (unsigned-byte 8) code))
  (case code
    (0 (dxil-out-byte m 84) (dxil-out-byte m 69) (dxil-out-byte m 88) (dxil-out-byte m 67)
       (dxil-out-byte m 79) (dxil-out-byte m 79) (dxil-out-byte m 82) (dxil-out-byte m 68)
       (dxil-out-byte m 0))
    (1 (dxil-out-byte m 83) (dxil-out-byte m 86) (dxil-out-byte m 95) (dxil-out-byte m 80)
       (dxil-out-byte m 111) (dxil-out-byte m 115) (dxil-out-byte m 105) (dxil-out-byte m 116)
       (dxil-out-byte m 105) (dxil-out-byte m 111) (dxil-out-byte m 110) (dxil-out-byte m 0))
    (2 (dxil-out-byte m 67) (dxil-out-byte m 79) (dxil-out-byte m 76) (dxil-out-byte m 79)
       (dxil-out-byte m 82) (dxil-out-byte m 0))
    (t (dxil-out-byte m 83) (dxil-out-byte m 86) (dxil-out-byte m 95) (dxil-out-byte m 84)
       (dxil-out-byte m 97) (dxil-out-byte m 114) (dxil-out-byte m 103) (dxil-out-byte m 101)
       (dxil-out-byte m 116) (dxil-out-byte m 0)))
  0)

(defun dxil-sig-str-bytes (count sems)
  (declare (type (unsigned-byte 8) count) (type (simple-array (unsigned-byte 8) (8)) sems))
  (let ((seen 0)
        (raw 0))
    (declare (type (unsigned-byte 8) seen) (type (unsigned-byte 32) raw))
    (dotimes (i count)
      (let ((c (aref sems i)))
        (when (= (logand seen (ash 1 c)) 0)
          (setq seen (logior seen (ash 1 c))
                raw (+ raw (dxil-sem-len c))))))
    (logand (+ raw 3) #xFFFFFFFC)))

(defun dxil-sig-chunk-sz (count sems)
  (declare (type (unsigned-byte 8) count) (type (simple-array (unsigned-byte 8) (8)) sems))
  (+ 8 (* 32 count) (dxil-sig-str-bytes count sems)))

(defun dxil-out-sig-chunk (m c0 c1 c2 c3 count sems idxs svs regs masks rws is-out)
  (declare (type dxil-module m)
           (type (unsigned-byte 8) c0 c1 c2 c3 count is-out)
           (type (simple-array (unsigned-byte 8) (8)) sems svs masks rws)
           (type (simple-array (unsigned-byte 32) (8)) idxs regs))
  (let ((offs (dxm-tmp-offs m))
        (seen 0)
        (str-off (+ 8 (* 32 count)))
        (raw 0)
        (sz (dxil-sig-chunk-sz count sems)))
    (declare (type (unsigned-byte 8) seen) (type (unsigned-byte 32) str-off raw sz))
    (dotimes (i 4) (setf (aref offs i) 0))
    (dotimes (i count)
      (let ((c (aref sems i)))
        (when (= (logand seen (ash 1 c)) 0)
          (setq seen (logior seen (ash 1 c)))
          (setf (aref offs c) (+ str-off raw))
          (setq raw (+ raw (dxil-sem-len c))))))
    (dxil-out-fourcc m c0 c1 c2 c3)
    (dxil-out-u32 m sz)
    (dxil-out-u32 m count)
    (dxil-out-u32 m 8)
    (dotimes (i count)
      (dxil-out-u32 m 0)
      (dxil-out-u32 m (aref offs (aref sems i)))
      (dxil-out-u32 m (aref idxs i))
      (dxil-out-u32 m (aref svs i))
      (dxil-out-u32 m 3)
      (dxil-out-u32 m (aref regs i))
      (dxil-out-u32 m (logior (aref masks i)
                              (ash (if (= is-out 1)
                                       (logand (logxor (aref masks i) (aref rws i)) #xF)
                                       (aref rws i))
                                   8)))
      (dxil-out-u32 m 0))
    (setq seen 0)
    (dotimes (i count)
      (let ((c (aref sems i)))
        (when (= (logand seen (ash 1 c)) 0)
          (setq seen (logior seen (ash 1 c)))
          (dxil-out-sem-str m c))))
    (let ((pad (- (dxil-sig-str-bytes count sems) raw)))
      (dotimes (k pad) (dxil-out-byte m 0))))
  0)

(defun dxil-finish-gfx (m bc-bytes)
  (declare (type dxil-module m) (type (unsigned-byte 32) bc-bytes))
  (let* ((dxil-words (wrap 32 (+ 6 (floor bc-bytes 4))))
         (dxil-sz (wrap 32 (* dxil-words 4)))
         (n-in (dxm-sig-in-n m))
         (n-out (dxm-sig-out-n m))
         (n-sig (+ n-in n-out))
         (isg-sz (dxil-sig-chunk-sz n-in (dxm-sig-in-sem m)))
         (osg-sz (dxil-sig-chunk-sz n-out (dxm-sig-out-sem m)))
         (str-raw 1) ; leading ""
         (in-stroff (dxm-tmp-in m))
         (out-stroff (dxm-tmp-out m))
         (main-stroff 0)
         (strtab-sz 0)
         (sidx-n 0)
         (sidx-arr (dxm-tmp-sidx m))
         (sidx-pos (dxm-tmp-sidx-pos m))
         (psv-sz 0)
         (hdr-sz 52)
         (off-sfi0 hdr-sz)
         (off-isg1 (+ off-sfi0 16))
         (off-osg1 (+ off-isg1 8 isg-sz))
         (off-psv0 (+ off-osg1 8 osg-sz))
         (off-dxil 0)
         (total 0))
    (declare (type (unsigned-byte 32) dxil-words dxil-sz n-sig isg-sz osg-sz str-raw
                   main-stroff strtab-sz sidx-n psv-sz hdr-sz off-sfi0 off-isg1 off-osg1 off-psv0 off-dxil total))
    (dotimes (i n-in)
      (if (= (aref (dxm-sig-in-sysval m) i) 0)
          (progn
            (setf (aref in-stroff i) str-raw)
            (setq str-raw (+ str-raw (dxil-sem-len (aref (dxm-sig-in-sem m) i)))))
          (setf (aref in-stroff i) 0)))
    (dotimes (i n-out)
      (if (= (aref (dxm-sig-out-sysval m) i) 0)
          (progn
            (setf (aref out-stroff i) str-raw)
            (setq str-raw (+ str-raw (dxil-sem-len (aref (dxm-sig-out-sem m) i)))))
          (setf (aref out-stroff i) 0)))
    (dotimes (i n-sig)
      (let* ((val (if (< i n-in)
                      (aref (dxm-sig-in-idx m) i)
                      (aref (dxm-sig-out-idx m) (- i n-in))))
             (found 0)
             (at 0))
        (declare (type (unsigned-byte 32) val found at))
        (dotimes (j sidx-n)
          (when (and (= found 0) (= (aref sidx-arr j) val))
            (setq found 1 at j)))
        (when (= found 0)
          (setq at sidx-n)
          (setf (aref sidx-arr at) val
                sidx-n (wrap 32 (+ sidx-n 1))))
        (setf (aref sidx-pos i) at)))
    (setq strtab-sz (logand (+ str-raw 3) #xFFFFFFFC)
          psv-sz (+ 4 48 4 4 strtab-sz 4 (* 4 sidx-n) 4 (* 16 n-sig) (* 16 n-in))
          off-dxil (+ off-psv0 8 psv-sz)
          total (+ off-dxil 8 dxil-sz))
    (setf (dxm-out-len m) 0)
    ;; DXBC header
    (dxil-out-u32 m +dxil-dxbc-magic+)
    (dotimes (i 4) (dxil-out-u32 m 0))
    (dxil-out-u32 m 1)
    (dxil-out-u32 m total)
    (dxil-out-u32 m 5)
    (dxil-out-u32 m off-sfi0)
    (dxil-out-u32 m off-isg1)
    (dxil-out-u32 m off-osg1)
    (dxil-out-u32 m off-psv0)
    (dxil-out-u32 m off-dxil)
    ;; SFI0
    (dxil-out-fourcc m 83 70 73 48) (dxil-out-u32 m 8) (dxil-out-u32 m 0) (dxil-out-u32 m 0)
    ;; ISG1 & OSG1
    (dxil-out-sig-chunk m 73 83 71 49 n-in (dxm-sig-in-sem m) (dxm-sig-in-idx m)
                        (dxm-sig-in-sysval m) (dxm-sig-in-reg m) (dxm-sig-in-mask m) (dxm-sig-in-rw m) 0)
    (dxil-out-sig-chunk m 79 83 71 49 n-out (dxm-sig-out-sem m) (dxm-sig-out-idx m)
                        (dxm-sig-out-sysval m) (dxm-sig-out-reg m) (dxm-sig-out-mask m) (dxm-sig-out-rw m) 1)
    ;; PSV0 (PSVRuntimeInfo1 = 48 bytes)
    (dxil-out-fourcc m 80 83 86 48)
    (dxil-out-u32 m psv-sz)
    (dxil-out-u32 m 48)
    (dxil-out-u32 m (if (= (dxm-stage m) +dxil-stage-vs+) 1 0))
    (dotimes (i 4) (dxil-out-u32 m 0))
    (dxil-out-u32 m #xFFFFFFFF)
    (dxil-out-u32 m (if (= (dxm-stage m) +dxil-stage-vs+) 1 0))
    (dxil-out-u32 m (logior n-in (ash n-out 8) (ash n-in 24)))
    (dxil-out-u32 m n-out)
    (dotimes (i 3) (dxil-out-u32 m 0))
    (dxil-out-u32 m 0) ; ResourceCount
    (dxil-out-u32 m strtab-sz)
    (dxil-out-byte m 0)
    (dotimes (i n-in)
      (when (= (aref (dxm-sig-in-sysval m) i) 0)
        (dxil-out-sem-str m (aref (dxm-sig-in-sem m) i))))
    (dotimes (i n-out)
      (when (= (aref (dxm-sig-out-sysval m) i) 0)
        (dxil-out-sem-str m (aref (dxm-sig-out-sem m) i))))
    (dotimes (k (- strtab-sz str-raw)) (dxil-out-byte m 0))
    (dxil-out-u32 m sidx-n)
    (dotimes (i sidx-n) (dxil-out-u32 m (aref sidx-arr i)))
    (dxil-out-u32 m 16)
    (dotimes (i n-in)
      (dxil-out-u32 m (aref in-stroff i))
      (dxil-out-u32 m (aref sidx-pos i))
      (dxil-out-u32 m (logior 1 (ash (aref (dxm-sig-in-reg m) i) 8)
                              (ash #x44 16)
                              (ash (dxil-md-sysval (aref (dxm-sig-in-sysval m) i)) 24)))
      (dxil-out-u32 m (logior 3 (ash (aref (dxm-sig-in-interp m) i) 8))))
    (dotimes (i n-out)
      (dxil-out-u32 m (aref out-stroff i))
      (dxil-out-u32 m (aref sidx-pos (+ n-in i)))
      (dxil-out-u32 m (logior 1 (ash (aref (dxm-sig-out-reg m) i) 8)
                              (ash #x44 16)
                              (ash (dxil-md-sysval (aref (dxm-sig-out-sysval m) i)) 24)))
      (dxil-out-u32 m (logior 3 (ash (aref (dxm-sig-out-interp m) i) 8))))
    (dotimes (i (* n-in 4))
      (dxil-out-u32 m (aref (dxm-viewid-vals m) (+ 2 (min 7 i)))))
    ;; DXIL chunk
    (dxil-out-fourcc m 68 88 73 76)
    (dxil-out-u32 m dxil-sz)
    (dxil-out-u32 m (if (= (dxm-stage m) +dxil-stage-vs+) #x00010060 #x00000060))
    (dxil-out-u32 m dxil-words)
    (dxil-out-u32 m +dxil-part-magic+)
    (dxil-out-u32 m #x00000100)
    (dxil-out-u32 m 16)
    (dxil-out-u32 m bc-bytes)
    (dotimes (i bc-bytes)
      (dxil-out-byte m (aref (dxm-bc m) i)))
    (if (= (dxm-overflow m) 1) 0 (dxm-out-len m))))

(defun dxil-finish (m)
  "Finalize LLVM 3.7 bitcode and wrap in a DXBC container in M's OUT buffer.
   Returns the container byte length, or 0 on overflow."
  (declare (type dxil-module m))
  (let ((bc-bytes (dxil-emit-bitcode m)))
    (declare (type (unsigned-byte 32) bc-bytes))
    (when (/= (dxm-stage m) +dxil-stage-cs+)
      (return-from dxil-finish (dxil-finish-gfx m bc-bytes)))
    (let* ((dxil-words (wrap 32 (+ 6 (floor bc-bytes 4))))
           (dxil-sz (wrap 32 (* dxil-words 4)))
           (uav-n (if (> (dxm-uav-count m) 0) 1 0))
           (psv-sz (if (> uav-n 0) 104 76))
           (hdr-sz 52) ;; 32-byte DXBC header + 5 part offsets (20 bytes)
           (off-sfi0 hdr-sz)
           (off-isg1 (+ off-sfi0 16))
           (off-osg1 (+ off-isg1 16))
           (off-psv0 (+ off-osg1 16))
           (off-dxil (+ off-psv0 8 psv-sz))
           (total    (+ off-dxil 8 dxil-sz)))
      (declare (type (unsigned-byte 32) dxil-words dxil-sz uav-n psv-sz
                     hdr-sz off-sfi0 off-isg1 off-osg1 off-psv0 off-dxil total))
      (setf (dxm-out-len m) 0)
      ;; DXBC header
      (dxil-out-u32 m +dxil-dxbc-magic+)
      (dotimes (i 4) (dxil-out-u32 m 0)) ; 16-byte digest placeholder
      (dxil-out-u32 m 1)
      (dxil-out-u32 m total)
      (dxil-out-u32 m 5)
      (dxil-out-u32 m off-sfi0)
      (dxil-out-u32 m off-isg1)
      (dxil-out-u32 m off-osg1)
      (dxil-out-u32 m off-psv0)
      (dxil-out-u32 m off-dxil)
      ;; SFI0 (8 bytes): ShaderFeatureInfo flags (64-bit, 0 for SM 6.0 baseline)
      (dxil-out-fourcc m 83 70 73 48)
      (dxil-out-u32 m 8)
      (dxil-out-u32 m 0)
      (dxil-out-u32 m 0)
      ;; ISG1 (8 bytes)
      (dxil-out-fourcc m 73 83 71 49)
      (dxil-out-u32 m 8) (dxil-out-u32 m 0) (dxil-out-u32 m 8)
      ;; OSG1 (8 bytes)
      (dxil-out-fourcc m 79 83 71 49)
      (dxil-out-u32 m 8) (dxil-out-u32 m 0) (dxil-out-u32 m 8)
      ;; PSV0
      (dxil-out-fourcc m 80 83 86 48)
      (dxil-out-u32 m psv-sz)
      (dxil-out-u32 m 52) ; sizeof(PSVRuntimeInfo2)
      (dotimes (i 5) (dxil-out-u32 m 0))
      (dxil-out-u32 m #xFFFFFFFF)
      (dxil-out-u32 m 5) ; Compute Shader
      (dxil-out-u32 m 0)
      (dxil-out-u32 m 0)
      (dxil-out-u32 m (dxm-num-threads-x m))
      (dxil-out-u32 m (dxm-num-threads-y m))
      (dxil-out-u32 m (dxm-num-threads-z m))
      (dxil-out-u32 m 1) ; EntryFunctionName offset in string table
      (dxil-out-u32 m uav-n)
      (when (> uav-n 0)
        (dxil-out-u32 m 24) ; sizeof(PSVResourceBindInfo1)
        (dxil-out-u32 m 8)  ; UAVStructured
        (dxil-out-u32 m 0)  ; Space 0
        (dxil-out-u32 m 0)  ; LowerBound 0
        (dxil-out-u32 m 0)  ; UpperBound 0
        (dxil-out-u32 m 12) ; StructuredBuffer
        (dxil-out-u32 m 0)) ; Flags
      (dxil-out-u32 m 8)    ; StringTableSize
      (dxil-out-byte m 0) (dxil-out-byte m 109) (dxil-out-byte m 97) (dxil-out-byte m 105)
      (dxil-out-byte m 110) (dxil-out-byte m 0) (dxil-out-byte m 0) (dxil-out-byte m 0)
      (dxil-out-u32 m 0)    ; SemanticIndexTableSize
      ;; DXIL part
      (dxil-out-fourcc m 68 88 73 76)
      (dxil-out-u32 m dxil-sz)
      (dxil-out-u32 m #x00050060) ; cs_6_0
      (dxil-out-u32 m dxil-words)
      (dxil-out-u32 m +dxil-part-magic+)
      (dxil-out-u32 m #x00000100) ; DXIL 1.0
      (dxil-out-u32 m 16)
      (dxil-out-u32 m bc-bytes)
      (dotimes (i bc-bytes)
        (dxil-out-byte m (aref (dxm-bc m) i)))
      (if (= (dxm-overflow m) 1) 0 (dxm-out-len m)))))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun dxil-emit-inst (m op rtype &rest args)
    "Compile-time/eval helper: emit one DXIL instruction for OP on RTYPE into M.
     ARGS are value references (from DXIL-CONST-* or previous DXIL-EMIT-*).
     Returns the resulting SSA value reference."
    (let* ((inst (dxil-find-inst op))
           (kind (dxili-kind inst))
           (code (dxili-code inst))
           (ty (dxil-type rtype))
           (ty-id (ecase (car ty)
                    (:bool +ty-i1+)
                    (:int (ecase (cadr ty) (8 +ty-i8+) (32 +ty-i32+) (64 +ty-i64+)))
                    (:float (ecase (cadr ty) (32 +ty-f32+) (64 +ty-f64+)))
                    (:void +ty-void+))))
      (ecase kind
        (:binop  (dxil-emit-binop m code ty-id (first args) (second args)))
        (:icmp   (dxil-emit-cmp2 m code +ty-i1+ (first args) (second args)))
        (:fcmp   (dxil-emit-cmp2 m code +ty-i1+ (first args) (second args)))
        (:select (dxil-emit-select m ty-id (first args) (second args) (third args)))
        (:cast   (dxil-emit-cast m code ty-id (first args)))
        (:dxop-unary
         (if (= ty-id +ty-f32+)
             (dxil-emit-dxop1 m +dfn-unary-f32+ +ty-fn-u1f+ code (first args))
             (dxil-emit-dxop1 m +dfn-unary-i32+ +ty-fn-u1i+ code (first args))))
        (:dxop-unarybits
         (dxil-emit-dxop1 m +dfn-unarybits-i32+ +ty-fn-u1i+ code (first args)))
        (:dxop-special
         (dxil-emit-dxop1 m +dfn-special-f32+ +ty-fn-spf+ code (first args)))
        (:dxop-binary
         (if (= ty-id +ty-f32+)
             (dxil-emit-dxop2 m +dfn-binary-f32+ +ty-fn-b2f+ code (first args) (second args))
             (dxil-emit-dxop2 m +dfn-binary-i32+ +ty-fn-b2i+ code (first args) (second args))))
        (:dxop-tertiary
         (cond
           ((= ty-id +ty-f32+)
            (dxil-emit-dxop3 m +dfn-tertiary-f32+ +ty-fn-t3f+ code (first args) (second args) (third args)))
           ((= ty-id +ty-f64+)
            (dxil-emit-dxop3 m +dfn-tertiary-f64+ +ty-fn-t3d+ code (first args) (second args) (third args)))
           (t
            (dxil-emit-dxop3 m +dfn-tertiary-i32+ +ty-fn-t3i+ code (first args) (second args) (third args)))))
        (:dxop-quaternary
         (dxil-emit-dxop4 m +dfn-quaternary-i32+ +ty-fn-q4i+ code
                          (first args) (second args) (third args) (fourth args))))))

  (defun dxil-bytes (m)
    "Return the emitted DXBC container as a byte vector (for tests)."
    (let* ((n (dxil-finish m))
           (v (make-array n :element-type '(unsigned-byte 8))))
      (dotimes (i n v)
        (setf (aref v i) (aref (dxm-out m) i))))))
