;;;; opt.lisp - post-emission SPIR-V word-stream pass at the inter-instruction joint.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Port of ScarletNX's src/common/utilities/spirv_opt.c (spv_opt_values,
;;;; [SCARLETNX] PR #3174 commit da7232f5a0aec17c7623b2a7a1b33a7c0b4c542b).
;;;;
;;;; Why this joint exists outside src/isel (CLAUDE.md):
;;;;   - isel covers one guest instruction at a time at build time, while
;;;;     spvxl.lisp keeps guest registers/slots in Private OpVariables across
;;;;     instructions at run time. Per-instruction covering and defrewrites
;;;;     cannot forward OpStore->OpLoad across separate guest instructions,
;;;;     nor fold shifts/masks, BitFieldInsert, or min/max across forwarded
;;;;     Private loads or adjacent runtime-emitted guest instructions.
;;;;   - Single-instruction bitfield insert (OpBitFieldInsert) is already in
;;;;     spv-int-tiles / spv-scalar-int-tiles (int.lisp); integer UMin/SMin/
;;;;     UMax/SMax already have semantics in ext450.lisp (adding them to
;;;;     spv-int-tiles / spv-scalar-int-tiles is left for the maintainer).
;;;;
;;;; Named passes inside spv-opt-values:
;;;;   1. spv-opt-sweep (forwarding): intra-block whole store->load forwarding
;;;;      for Private and Function OpVariables (invalidated on labels, calls,
;;;;      copies, partial AccessChain stores, unknown function-local pointer
;;;;      stores, and side-effecting ops) plus 32-bit known-bits constant and
;;;;      identity folding.
;;;;   2. spv-opt-try-bitfield-insert: (base & ((1 << k) - 1)) | (t << k) ->
;;;;      OpBitFieldInsert (k in 1..31, 32-k already in the module, single-use
;;;;      adjacent shift, non-pinned).
;;;;   3. spv-opt-try-minmax: cmp(x, y) ? x : y -> GLSL.std.450
;;;;      UMin/SMin/UMax/SMax across all eight signed/unsigned comparisons and
;;;;      both operand orders (GLSL.std.450 imported, single-use compare).
;;;; Followed by backward dead-code elimination (spv-opt-dce) and OpNop
;;;; compaction (spv-opt-compact) in the static Lisp subset.

(in-package :isa.spirv)

(defconstant +spv-opt-max-ids+ 65536)
(defconstant +spv-opt-max-consts+ 4096)

;; per-id flags
(defconstant +spv-opt-int+       1)
(defconstant +spv-opt-bool+      2)
(defconstant +spv-opt-const+     4)
(defconstant +spv-opt-local-var+ 8)
(defconstant +spv-opt-pinned+    16)
(defconstant +spv-opt-gone+      32)

;; opcode metadata bits (for op < 512):
;;   bits 0..15:  fixed IdRef operand bitmask (word offset k in 1..15)
;;   bit 16:      has IdResultType at word 1
;;   bit 17:      has IdResult (word 1 if no rtype, else word 2)
;;   bit 18:      pure (side-effect-free for era & dead-code elimination)
;;   bit 19:      all operands from word FIRST_TAIL onward are IdRefs
;;   bits 20..23: first trailing IdRef word index (when bit 19 is set)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spv-opt-ref-kind-p (kind)
    (member kind '("IdRef" "IdScope" "IdMemorySemantics") :test #'string=))

  (defun spv-opt-pure-class-p (class name)
    (and (member class '("Type-Declaration" "Constant-Creation" "Arithmetic" "Bit"
                         "Relational_and_Logical" "Conversion" "Composite")
                 :test #'string=)
         (not (string= name "OpUndef"))))

  (defun spv-opt-op-meta (inst)
    (let* ((op (spvi-opcode inst)) (name (spvi-name inst)) (class (spvi-class inst))
           (ops (spvi-operands inst)) (k 1) (mask 0) (has-rtype 0) (has-res 0)
           (tail 0) (tail-at 0) (pure (if (spv-opt-pure-class-p class name) 1 0)))
      (declare (ignore op))
      (dolist (o ops)
        (let ((kind (first o)) (q (third o)))
          (cond
            ((string= kind "IdResultType") (setq has-rtype 1) (incf k))
            ((string= kind "IdResult") (setq has-res 1) (incf k))
            ((eq q :*)
             (when (or (spv-opt-ref-kind-p kind) (string= kind "PairIdRefIdRef"))
               (setq tail 1 tail-at k))
             (return))
            (t
             (when (spv-opt-ref-kind-p kind)
               (when (< k 16) (setq mask (logior mask (ash 1 k)))))
             (incf k)))))
      (when (string= name "OpExtInst")
        (setq tail 1 tail-at 5))
      (logior mask (ash has-rtype 16) (ash has-res 17) (ash pure 18)
              (ash tail 19) (ash tail-at 20))))

  (defun spv-opt-meta-table ()
    (let ((v (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)))
      (dolist (i *spv-inst-list* v)
        (let ((op (spvi-opcode i)))
          (when (< op 512)
            (setf (aref v op) (spv-opt-op-meta i))))))))

(defmacro def-spv-opt-meta ()
  `(defparameter *spv-opt-meta*
     (make-array 512 :element-type '(unsigned-byte 32)
                     :initial-contents ',(coerce (spv-opt-meta-table) 'list))))
(declaim (type (simple-array u32 (512)) *spv-opt-meta*))
(def-spv-opt-meta)

(defstruct (spv-opt (:conc-name spo-))
  (def       (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (65536)))
  (type-of   (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (65536)))
  (val       (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (65536)))
  (zeros     (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (65536)))
  (ones      (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (65536)))
  (reads     (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (65536)))
  (replace   (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (65536)))
  (stored    (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (65536)))
  (stored-at (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (65536)))
  (flags     (make-array 65536 :element-type '(unsigned-byte 8)  :initial-element 0) :type (simple-array u8  (65536)))
  (ckey      (make-array 4096  :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array u64 (4096)))
  (cid       (make-array 4096  :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array u32 (4096)))
  (cn 0 :type u32)
  (glsl-id 0 :type u32)
  (first-fn 0 :type u32)
  (bound 0 :type u32))

(declaim (type spv-opt *spv-opt*))
(defparameter *spv-opt* (make-spv-opt))

(defun spv-opt-clear (opt bound)
  (declare (type spv-opt opt) (type u32 bound))
  (setf (spo-bound opt) bound (spo-cn opt) 0 (spo-glsl-id opt) 0 (spo-first-fn opt) 0)
  (dotimes (i bound)
    (setf (aref (spo-def opt) i) 0
          (aref (spo-type-of opt) i) 0
          (aref (spo-val opt) i) 0
          (aref (spo-zeros opt) i) 0
          (aref (spo-ones opt) i) 0
          (aref (spo-reads opt) i) 0
          (aref (spo-replace opt) i) 0
          (aref (spo-stored opt) i) 0
          (aref (spo-stored-at opt) i) 0
          (aref (spo-flags opt) i) 0))
  nil)

(defun spv-opt-meta-of (op)
  (declare (type u32 op))
  (cond ((< op 512) (aref *spv-opt-meta* op))
        ((= op (spv-opcode OpFmaKHR)) (logior (ash 1 3) (ash 1 4) (ash 1 5) (ash 1 16) (ash 1 17) (ash 1 18)))
        (t 0)))

(defun spv-opt-id-ref-p (op meta k)
  "is word offset K (1 <= K < width) an IdRef operand of OP (with metadata META)?"
  (declare (type u32 op meta k))
  (cond ((= op (spv-opcode OpSwitch)) (or (= k 1) (= k 2) (and (>= k 4) (= (logand k 1) 0))))
        ((and (< k 16) (logbitp k meta)) t)
        ((and (logbitp 19 meta) (>= k (ldb (byte 4 20) meta))) t)
        (t nil)))

(defmacro defun-spv-opt (name params &body body)
  (let ((n (spv-total-words)))
    `(defun ,name ,params
       ,@(mapcar (lambda (form)
                   (if (and (consp form) (eq (car form) 'declare))
                       `(declare ,@(mapcar (lambda (d)
                                             (if (and (consp d) (eq (car d) 'type)
                                                      (equal (second d) '(simple-array (unsigned-byte 32) (*))))
                                                 `(type (simple-array (unsigned-byte 32) (,n)) ,@(cddr d))
                                                 d))
                                           (cdr form)))
                       form))
                 body))))

(defun-spv-opt spv-opt-pure-inst-p (op meta words at w glsl)
  "is the instruction at AT side-effect-free (cannot modify Private/Function variables and safe to DCE)?"
  (declare (type u32 op meta at w glsl) (type (simple-array (unsigned-byte 32) (*)) words))
  (cond ((logbitp 18 meta) t)
        ((and (= op (spv-opcode OpExtInst)) (>= w 5) (/= glsl 0) (= (aref words (+ at 3)) glsl))
         (let ((eop (aref words (+ at 4))))
           (declare (type u32 eop))
           (not (or (= eop (spv-opcode Modf "GLSL.std.450"))
                    (= eop (spv-opcode ModfStruct "GLSL.std.450"))
                    (= eop (spv-opcode Frexp "GLSL.std.450"))
                    (= eop (spv-opcode FrexpStruct "GLSL.std.450"))
                    (= eop (spv-opcode InterpolateAtCentroid "GLSL.std.450"))
                    (= eop (spv-opcode InterpolateAtSample "GLSL.std.450"))
                    (= eop (spv-opcode InterpolateAtOffset "GLSL.std.450"))))))
        (t nil)))

(defun spv-opt-const-add (opt ty val id)
  (declare (type spv-opt opt) (type u32 ty val id))
  (let ((n (spo-cn opt)))
    (when (< n +spv-opt-max-consts+)
      (setf (aref (spo-ckey opt) n) (logior (ash (the u64 ty) 32) val)
            (aref (spo-cid opt) n) id
            (spo-cn opt) (1+ n))))
  nil)

(defun spv-opt-const-find (opt ty val)
  (declare (type spv-opt opt) (type u32 ty val))
  (let ((key (logior (ash (the u64 ty) 32) val)))
    (declare (type u64 key))
    (dotimes (i (spo-cn opt) 0)
      (when (= (aref (spo-ckey opt) i) key)
        (return-from spv-opt-const-find (aref (spo-cid opt) i))))))

(defun spv-opt-resolve (opt id)
  (declare (type spv-opt opt) (type u32 id))
  (let ((bound (spo-bound opt)) (cur id))
    (declare (type u32 bound cur))
    (dotimes (step 32 cur)
      (when (or (= cur 0) (>= cur bound)) (return-from spv-opt-resolve cur))
      (let ((nxt (aref (spo-replace opt) cur)))
        (when (= nxt 0) (return-from spv-opt-resolve cur))
        (setq cur nxt)))))

(defun-spv-opt spv-opt-set-nops (words at n)
  (declare (type (simple-array (unsigned-byte 32) (*)) words) (type u32 at n))
  (dotimes (k n)
    (setf (aref words (+ at k)) (logior (ash 1 16) (spv-opcode OpNop))))
  nil)

(defun-spv-opt spv-opt-valid-layout-p (words count)
  "sanity-check instruction lengths cover [5..count) without out-of-bounds reads"
  (declare (type (simple-array (unsigned-byte 32) (*)) words) (type u32 count))
  (when (or (< count 5) (/= (aref words 0) #x07230203))
    (return-from spv-opt-valid-layout-p nil))
  (let ((bound (aref words 3)))
    (when (or (= bound 0) (> bound +spv-opt-max-ids+))
      (return-from spv-opt-valid-layout-p nil)))
  (let ((i 5))
    (declare (type u32 i))
    (loop while (< i count) do
      (let ((w (ash (aref words i) -16)))
        (when (or (= w 0) (> (+ i w) count))
          (return-from spv-opt-valid-layout-p nil))
        (setq i (+ i w)))))
  t)

(defun-spv-opt spv-opt-scan-preamble (opt words count)
  "scan preamble sections up to the first OpFunction: record types, constants, GLSL.std.450,
   Private variables, and pinned ids; return the offset of the first OpFunction"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 count))
  (let ((i 5) (bound (spo-bound opt)))
    (declare (type u32 i bound))
    (loop while (< i count) do
      (let* ((hdr (aref words i)) (w (ash hdr -16)) (op (logand hdr #xFFFF)))
        (declare (type u32 hdr w op))
        (when (= op (spv-opcode OpFunction))
          (setf (spo-first-fn opt) i)
          (return-from spv-opt-scan-preamble i))
        (cond
          ;; OpExtInstImport :res "GLSL.std.450"
          ((and (= op (spv-opcode OpExtInstImport)) (= w 6)
                (= (aref words (+ i 2)) #x4C534C47)
                (= (aref words (+ i 3)) #x6474732E)
                (= (aref words (+ i 4)) #x3035342E)
                (= (aref words (+ i 5)) 0))
           (setf (spo-glsl-id opt) (aref words (+ i 1))))
          ;; OpTypeInt :res 32 signedness
          ((and (= op (spv-opcode OpTypeInt)) (= w 4) (= (aref words (+ i 2)) 32)
                (< (aref words (+ i 1)) bound))
           (let ((res (aref words (+ i 1))))
             (setf (aref (spo-flags opt) res) (logior (aref (spo-flags opt) res) +spv-opt-int+))))
          ;; OpTypeBool :res
          ((and (= op (spv-opcode OpTypeBool)) (= w 2) (< (aref words (+ i 1)) bound))
           (let ((res (aref words (+ i 1))))
             (setf (aref (spo-flags opt) res) (logior (aref (spo-flags opt) res) +spv-opt-bool+))))
          ;; OpConstant ty :res value (32-bit int)
          ((and (= op (spv-opcode OpConstant)) (= w 4)
                (< (aref words (+ i 1)) bound) (< (aref words (+ i 2)) bound)
                (logbitp 0 (aref (spo-flags opt) (aref words (+ i 1)))))
           (let ((ty (aref words (+ i 1))) (res (aref words (+ i 2))) (v (aref words (+ i 3))))
             (setf (aref (spo-type-of opt) res) ty
                   (aref (spo-val opt) res) v
                   (aref (spo-zeros opt) res) (wrap 32 (lognot v))
                   (aref (spo-ones opt) res) v
                   (aref (spo-flags opt) res) (logior (aref (spo-flags opt) res) +spv-opt-const+))
             (spv-opt-const-add opt ty v res)))
          ;; OpConstantTrue / OpConstantFalse / OpConstantNull
          ((and (= op (spv-opcode OpConstantTrue)) (= w 3)
                (< (aref words (+ i 1)) bound) (< (aref words (+ i 2)) bound)
                (logbitp 1 (aref (spo-flags opt) (aref words (+ i 1)))))
           (let ((ty (aref words (+ i 1))) (res (aref words (+ i 2))))
             (setf (aref (spo-type-of opt) res) ty
                   (aref (spo-val opt) res) 1
                   (aref (spo-flags opt) res) (logior (aref (spo-flags opt) res) +spv-opt-const+))))
          ((and (= op (spv-opcode OpConstantFalse)) (= w 3)
                (< (aref words (+ i 1)) bound) (< (aref words (+ i 2)) bound)
                (logbitp 1 (aref (spo-flags opt) (aref words (+ i 1)))))
           (let ((ty (aref words (+ i 1))) (res (aref words (+ i 2))))
             (setf (aref (spo-type-of opt) res) ty
                   (aref (spo-val opt) res) 0
                   (aref (spo-flags opt) res) (logior (aref (spo-flags opt) res) +spv-opt-const+))))
          ((and (= op (spv-opcode OpConstantNull)) (= w 3)
                (< (aref words (+ i 1)) bound) (< (aref words (+ i 2)) bound)
                (/= (logand (aref (spo-flags opt) (aref words (+ i 1))) (logior +spv-opt-int+ +spv-opt-bool+)) 0))
           (let ((ty (aref words (+ i 1))) (res (aref words (+ i 2))))
             (setf (aref (spo-type-of opt) res) ty
                   (aref (spo-val opt) res) 0
                   (aref (spo-zeros opt) res) #xFFFFFFFF
                   (aref (spo-ones opt) res) 0
                   (aref (spo-flags opt) res) (logior (aref (spo-flags opt) res) +spv-opt-const+))
             (when (logbitp 0 (aref (spo-flags opt) ty))
               (spv-opt-const-add opt ty 0 res))))
          ;; Private OpVariable in preamble (without Initializer -> safe local scalar/composite)
          ((and (= op (spv-opcode OpVariable)) (>= w 4)
                (< (aref words (+ i 1)) bound) (< (aref words (+ i 2)) bound)
                (= (aref words (+ i 3)) (spv-enum StorageClass Private)))
           (let ((ty (aref words (+ i 1))) (res (aref words (+ i 2))))
             (setf (aref (spo-type-of opt) res) ty
                   (aref (spo-flags opt) res) (logior (aref (spo-flags opt) res) +spv-opt-local-var+))))
          ;; Any id named in debug / annotation / execution mode is pinned
          ((or (= op (spv-opcode OpName)) (= op (spv-opcode OpMemberName))
               (= op (spv-opcode OpDecorate)) (= op (spv-opcode OpMemberDecorate))
               (= op (spv-opcode OpDecorateId)) (= op (spv-opcode OpDecorateString))
               (= op (spv-opcode OpMemberDecorateString)) (= op (spv-opcode OpGroupDecorate))
               (= op (spv-opcode OpExecutionMode)) (= op (spv-opcode OpExecutionModeId)))
           (let ((meta (spv-opt-meta-of op)))
             (loop for k from 1 below w do
               (when (spv-opt-id-ref-p op meta k)
                 (let ((id (aref words (+ i k))))
                   (when (< id bound)
                     (setf (aref (spo-flags opt) id) (logior (aref (spo-flags opt) id) +spv-opt-pinned+))))))))
          ((and (= op (spv-opcode OpEntryPoint)) (>= w 3))
           (when (< (aref words (+ i 2)) bound)
             (let ((eid (aref words (+ i 2))))
               (setf (aref (spo-flags opt) eid) (logior (aref (spo-flags opt) eid) +spv-opt-pinned+)))))
          (t
           ;; record result type for any other preamble definition (e.g., OpUndef, OpSpecConstant)
           (let ((meta (spv-opt-meta-of op)))
             (when (and (logbitp 16 meta) (logbitp 17 meta) (>= w 3) (< (aref words (+ i 2)) bound))
               (setf (aref (spo-type-of opt) (aref words (+ i 2))) (aref words (+ i 1)))))))
        (setq i (+ i w))))
    (setf (spo-first-fn opt) count)
    count))

(defun-spv-opt spv-opt-index-functions (opt words count)
  "re-index function instruction defs, result types, Function/Private variables, and exact IdRef read counts"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 count))
  (let ((bound (spo-bound opt)) (first-fn (spo-first-fn opt)) (i 0))
    (declare (type u32 bound first-fn i))
    (dotimes (id bound)
      (setf (aref (spo-def opt) id) 0
            (aref (spo-reads opt) id) 0
            (aref (spo-stored opt) id) 0
            (aref (spo-stored-at opt) id) 0))
    (setq i first-fn)
    (loop while (< i count) do
      (let* ((hdr (aref words i)) (w (ash hdr -16)) (op (logand hdr #xFFFF)))
        (declare (type u32 hdr w op))
        (unless (or (= op (spv-opcode OpNop)) (<= w 0))
          (let ((meta (spv-opt-meta-of op)))
            (when (and (logbitp 17 meta) (>= w 2))
              (let* ((rtype (if (logbitp 16 meta) (aref words (+ i 1)) 0))
                     (res (aref words (+ i (if (logbitp 16 meta) 2 1)))))
                (declare (type u32 rtype res))
                (when (< res bound)
                  (setf (aref (spo-def opt) res) i)
                  (when (/= rtype 0)
                    (setf (aref (spo-type-of opt) res) rtype)))))
            (when (and (= op (spv-opcode OpVariable)) (>= w 4) (< (aref words (+ i 2)) bound)
                       (or (= (aref words (+ i 3)) (spv-enum StorageClass Function))
                           (= (aref words (+ i 3)) (spv-enum StorageClass Private))))
              (let ((res (aref words (+ i 2))))
                (setf (aref (spo-flags opt) res) (logior (aref (spo-flags opt) res) +spv-opt-local-var+))))
            (loop for k from 1 below w do
              (when (spv-opt-id-ref-p op meta k)
                (let ((id (aref words (+ i k))))
                  (when (< id bound)
                    (setf (aref (spo-reads opt) id) (1+ (aref (spo-reads opt) id)))))))))
        (setq i (+ i w)))))
  nil)

(defun-spv-opt spv-opt-rewrite-refs (opt words at w op meta)
  "resolve any replaced IdRef operands in instruction at AT"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 at w op meta))
  (let ((bound (spo-bound opt)))
    (loop for k from 1 below w do
      (when (spv-opt-id-ref-p op meta k)
        (let* ((old (aref words (+ at k))) (new (spv-opt-resolve opt old)))
          (declare (type u32 old new))
          (when (and (/= new old) (< new bound))
            (setf (aref words (+ at k)) new)
            (when (and (< old bound) (> (aref (spo-reads opt) old) 0))
              (setf (aref (spo-reads opt) old) (1- (aref (spo-reads opt) old))))
            (setf (aref (spo-reads opt) new) (1+ (aref (spo-reads opt) new))))))))
  nil)

(defun-spv-opt spv-opt-propagate-bits (opt words at w op res)
  "propagate 32-bit known-zeros / known-ones for pure integer instruction at AT -> constant id or resolved id or 0"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 at w op res))
  (let ((bound (spo-bound opt)) (rtype (aref words (+ at 1))))
    (declare (type u32 bound rtype))
    (when (or (>= rtype bound) (= (logand (aref (spo-flags opt) rtype) +spv-opt-int+) 0))
      (return-from spv-opt-propagate-bits 0))
    (let ((z 0) (o 0) (fold 0))
      (declare (type u32 z o fold))
      (cond
        ((and (= op (spv-opcode OpBitwiseAnd)) (= w 5))
         (let ((a (aref words (+ at 3))) (b (aref words (+ at 4))))
           (when (and (< a bound) (< b bound))
             (let ((za (aref (spo-zeros opt) a)) (oa (aref (spo-ones opt) a))
                   (zb (aref (spo-zeros opt) b)) (ob (aref (spo-ones opt) b)))
               (setq z (logior za zb) o (logand oa ob))
               (cond ((and (/= (logand (aref (spo-flags opt) b) +spv-opt-const+) 0)
                           (= (logand (wrap 32 (lognot za)) (wrap 32 (lognot (aref (spo-val opt) b)))) 0))
                      (setq fold a))
                     ((and (/= (logand (aref (spo-flags opt) a) +spv-opt-const+) 0)
                           (= (logand (wrap 32 (lognot zb)) (wrap 32 (lognot (aref (spo-val opt) a)))) 0))
                      (setq fold b)))))))
        ((and (= op (spv-opcode OpBitwiseOr)) (= w 5))
         (let ((a (aref words (+ at 3))) (b (aref words (+ at 4))))
           (when (and (< a bound) (< b bound))
             (let ((za (aref (spo-zeros opt) a)) (oa (aref (spo-ones opt) a))
                   (zb (aref (spo-zeros opt) b)) (ob (aref (spo-ones opt) b)))
               (setq z (logand za zb) o (logior oa ob))
               (cond ((and (/= (logand (aref (spo-flags opt) b) +spv-opt-const+) 0)
                           (= (logand (aref (spo-val opt) b) (wrap 32 (lognot oa))) 0))
                      (setq fold a))
                     ((and (/= (logand (aref (spo-flags opt) a) +spv-opt-const+) 0)
                           (= (logand (aref (spo-val opt) a) (wrap 32 (lognot ob))) 0))
                      (setq fold b)))))))
        ((and (= op (spv-opcode OpBitwiseXor)) (= w 5))
         (let ((a (aref words (+ at 3))) (b (aref words (+ at 4))))
           (when (and (< a bound) (< b bound))
             (let ((za (aref (spo-zeros opt) a)) (oa (aref (spo-ones opt) a))
                   (zb (aref (spo-zeros opt) b)) (ob (aref (spo-ones opt) b)))
               (setq z (logior (logand za zb) (logand oa ob))
                     o (logior (logand za ob) (logand oa zb)))))))
        ((and (= op (spv-opcode OpNot)) (= w 4))
         (let ((a (aref words (+ at 3))))
           (when (< a bound)
             (setq z (aref (spo-ones opt) a) o (aref (spo-zeros opt) a)))))
        ((and (= op (spv-opcode OpShiftLeftLogical)) (= w 5))
         (let ((a (aref words (+ at 3))) (b (aref words (+ at 4))))
           (when (and (< a bound) (< b bound) (/= (logand (aref (spo-flags opt) b) +spv-opt-const+) 0))
             (let ((k (aref (spo-val opt) b)))
               (when (< k 32)
                 (let ((low (if (= k 0) 0 (1- (ash 1 k)))))
                   (setq z (logior (wrap 32 (ash (aref (spo-zeros opt) a) k)) low)
                         o (wrap 32 (ash (aref (spo-ones opt) a) k)))))))))
        ((and (= op (spv-opcode OpShiftRightLogical)) (= w 5))
         (let ((a (aref words (+ at 3))) (b (aref words (+ at 4))))
           (when (and (< a bound) (< b bound) (/= (logand (aref (spo-flags opt) b) +spv-opt-const+) 0))
             (let ((k (aref (spo-val opt) b)))
               (when (< k 32)
                 (let ((hi (if (= k 0) 0 (wrap 32 (ash #xFFFFFFFF (- 32 k))))))
                   (setq z (logior (ash (aref (spo-zeros opt) a) (- k)) hi)
                         o (ash (aref (spo-ones opt) a) (- k)))))))))
        ((and (= op (spv-opcode OpShiftRightArithmetic)) (= w 5))
         (let ((a (aref words (+ at 3))) (b (aref words (+ at 4))))
           (when (and (< a bound) (< b bound) (/= (logand (aref (spo-flags opt) b) +spv-opt-const+) 0))
             (let ((k (aref (spo-val opt) b)))
               (when (< k 32)
                 (let* ((za (aref (spo-zeros opt) a)) (oa (aref (spo-ones opt) a))
                        (hi (if (= k 0) 0 (wrap 32 (ash #xFFFFFFFF (- 32 k))))))
                   (setq z (logior (ash za (- k)) (if (logbitp 31 za) hi 0))
                         o (logior (ash oa (- k)) (if (logbitp 31 oa) hi 0)))))))))
        ((and (= op (spv-opcode OpBitFieldUExtract)) (= w 6))
         (let ((a (aref words (+ at 3))) (off (aref words (+ at 4))) (cnt (aref words (+ at 5))))
           (when (and (< a bound) (< off bound) (< cnt bound)
                      (/= (logand (aref (spo-flags opt) off) +spv-opt-const+) 0)
                      (/= (logand (aref (spo-flags opt) cnt) +spv-opt-const+) 0))
             (let ((kv (aref (spo-val opt) off)) (cv (aref (spo-val opt) cnt)))
               (when (<= (+ kv cv) 32)
                 (let ((m (if (= cv 32) #xFFFFFFFF (1- (ash 1 cv)))))
                   (setq z (logior (logand (ash (aref (spo-zeros opt) a) (- kv)) m) (wrap 32 (lognot m)))
                         o (logand (ash (aref (spo-ones opt) a) (- kv)) m))))))))
        ((and (= op (spv-opcode OpBitFieldInsert)) (= w 7))
         (let ((base (aref words (+ at 3))) (ins (aref words (+ at 4)))
               (off (aref words (+ at 5))) (cnt (aref words (+ at 6))))
           (when (and (< base bound) (< ins bound) (< off bound) (< cnt bound)
                      (/= (logand (aref (spo-flags opt) off) +spv-opt-const+) 0)
                      (/= (logand (aref (spo-flags opt) cnt) +spv-opt-const+) 0))
             (let ((kv (aref (spo-val opt) off)) (cv (aref (spo-val opt) cnt)))
               (when (<= (+ kv cv) 32)
                 (let ((m (wrap 32 (ash (if (= cv 32) #xFFFFFFFF (1- (ash 1 cv))) kv))))
                   (setq z (logior (logand (aref (spo-zeros opt) base) (wrap 32 (lognot m)))
                                   (logand (wrap 32 (ash (aref (spo-zeros opt) ins) kv)) m))
                         o (logior (logand (aref (spo-ones opt) base) (wrap 32 (lognot m)))
                                   (logand (wrap 32 (ash (aref (spo-ones opt) ins) kv)) m))))))))))
      (setf (aref (spo-zeros opt) res) z
            (aref (spo-ones opt) res) o)
      (when (= (logior z o) #xFFFFFFFF)
        (let ((cid (spv-opt-const-find opt rtype o)))
          (when (/= cid 0) (return-from spv-opt-propagate-bits cid))))
      fold)))

(defun-spv-opt spv-opt-trace-local-base (opt words ptr)
  "trace PTR through up to 8 OpAccessChain / OpInBoundsAccessChain steps -> base id"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 ptr))
  (let ((bound (spo-bound opt)) (base ptr))
    (declare (type u32 bound base))
    (dotimes (depth 8 base)
      (when (or (>= base bound)
                (/= (logand (aref (spo-flags opt) base) +spv-opt-local-var+) 0)
                (= (aref (spo-def opt) base) 0))
        (return-from spv-opt-trace-local-base base))
      (let* ((ai (aref (spo-def opt) base)) (ahdr (aref words ai)) (aop (logand ahdr #xFFFF)))
        (declare (type u32 ai ahdr aop))
        (when (or (and (/= aop (spv-opcode OpAccessChain))
                       (/= aop (spv-opcode OpInBoundsAccessChain)))
                  (< (ash ahdr -16) 4)
                  (>= (aref words (+ ai 3)) bound))
          (return-from spv-opt-trace-local-base base))
        (setq base (aref words (+ ai 3)))))))

(defun-spv-opt spv-opt-try-bitfield-insert (opt words prev at)
  "Rule 2: (base & ((1 << k) - 1)) | (t << k) -> OpBitFieldInsert in place across [PREV..AT+5), else 0"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 prev at))
  (let ((bound (spo-bound opt)) (rtype (aref words (+ at 1))) (res (aref words (+ at 2)))
        (op1 (aref words (+ at 3))) (op2 (aref words (+ at 4)))
        (phdr (aref words prev)))
    (declare (type u32 bound rtype res op1 op2 phdr))
    (when (or (= prev 0) (/= (+ prev (ash phdr -16)) at)
              (/= phdr (logior (ash 5 16) (spv-opcode OpShiftLeftLogical)))
              (>= rtype bound) (= (logand (aref (spo-flags opt) rtype) +spv-opt-int+) 0)
              (>= res bound) (/= (logand (aref (spo-flags opt) res) +spv-opt-pinned+) 0)
              (/= (aref words (+ prev 1)) rtype))
      (return-from spv-opt-try-bitfield-insert 0))
    (let* ((shift-res (aref words (+ prev 2)))
           (other (if (= op1 shift-res) op2 op1))
           (k-id (aref words (+ prev 4))))
      (declare (type u32 shift-res other k-id))
      (when (or (not (or (= op1 shift-res) (= op2 shift-res))) (= other shift-res)
                (>= shift-res bound) (/= (aref (spo-reads opt) shift-res) 1)
                (/= (logand (aref (spo-flags opt) shift-res) +spv-opt-pinned+) 0)
                (>= k-id bound) (= (logand (aref (spo-flags opt) k-id) +spv-opt-const+) 0)
                (>= other bound) (= (aref (spo-def opt) other) 0))
        (return-from spv-opt-try-bitfield-insert 0))
      (let ((k (aref (spo-val opt) k-id)))
        (declare (type u32 k))
        (when (or (< k 1) (> k 31))
          (return-from spv-opt-try-bitfield-insert 0))
        (let* ((ai (aref (spo-def opt) other)) (ahdr (aref words ai)))
          (declare (type u32 ai ahdr))
          (when (or (/= ahdr (logior (ash 5 16) (spv-opcode OpBitwiseAnd)))
                    (/= (aref words (+ ai 1)) rtype))
            (return-from spv-opt-try-bitfield-insert 0))
          (let ((low (1- (ash 1 k))) (high (ash #xFFFFFFFF (- k)))
                (a3 (aref words (+ ai 3))) (a4 (aref words (+ ai 4))) (base 0)
                (ins (aref words (+ prev 3))))
            (declare (type u32 low high a3 a4 base ins))
            (cond ((and (< a4 bound) (/= (logand (aref (spo-flags opt) a4) +spv-opt-const+) 0)
                        (= (aref (spo-val opt) a4) low))
                   (setq base a3))
                  ((and (< a3 bound) (/= (logand (aref (spo-flags opt) a3) +spv-opt-const+) 0)
                        (= (aref (spo-val opt) a3) low))
                   (setq base a4)))
            (when (or (= base 0) (>= base bound) (/= (aref (spo-type-of opt) base) rtype))
              (return-from spv-opt-try-bitfield-insert 0))
            ;; strip redundant mask on insert value when it preserves all bits 0..(31-k)
            (when (and (< ins bound) (/= (aref (spo-def opt) ins) 0))
              (let* ((ti (aref (spo-def opt) ins)) (thdr (aref words ti)))
                (declare (type u32 ti thdr))
                (when (and (= thdr (logior (ash 5 16) (spv-opcode OpBitwiseAnd)))
                           (= (aref words (+ ti 1)) rtype))
                  (let ((t3 (aref words (+ ti 3))) (t4 (aref words (+ ti 4))))
                    (cond ((and (< t4 bound) (/= (logand (aref (spo-flags opt) t4) +spv-opt-const+) 0)
                                (= (logand (aref (spo-val opt) t4) high) high))
                           (setq ins t3))
                          ((and (< t3 bound) (/= (logand (aref (spo-flags opt) t3) +spv-opt-const+) 0)
                                (= (logand (aref (spo-val opt) t3) high) high))
                           (setq ins t4)))))))
            (when (or (>= ins bound) (/= (aref (spo-type-of opt) ins) rtype))
              (return-from spv-opt-try-bitfield-insert 0))
            (let ((cnt-id (if (= k 16) k-id (spv-opt-const-find opt (aref (spo-type-of opt) k-id) (- 32 k)))))
              (declare (type u32 cnt-id))
              (when (= cnt-id 0)
                (return-from spv-opt-try-bitfield-insert 0))
              (spv-opt-set-nops words prev 3)
              (let ((nat (+ prev 3)))
                (setf (aref words nat)       (logior (ash 7 16) (spv-opcode OpBitFieldInsert))
                      (aref words (+ nat 1)) rtype
                      (aref words (+ nat 2)) res
                      (aref words (+ nat 3)) base
                      (aref words (+ nat 4)) ins
                      (aref words (+ nat 5)) k-id
                      (aref words (+ nat 6)) cnt-id
                      (aref (spo-def opt) res) nat
                      (aref (spo-def opt) shift-res) 0
                      (aref (spo-flags opt) shift-res) (logior (aref (spo-flags opt) shift-res) +spv-opt-gone+))
                nat))))))))

(defun-spv-opt spv-opt-try-minmax (opt words prev at)
  "Rule 3: cmp(x, y) ? x : y -> GLSL.std.450 UMin/SMin/UMax/SMax across [PREV..AT+6), else 0"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 prev at))
  (let ((bound (spo-bound opt)) (glsl (spo-glsl-id opt)) (rtype (aref words (+ at 1)))
        (res (aref words (+ at 2))) (cond-id (aref words (+ at 3)))
        (sel-t (aref words (+ at 4))) (sel-f (aref words (+ at 5)))
        (phdr (aref words prev)))
    (declare (type u32 bound glsl rtype res cond-id sel-t sel-f phdr))
    (when (or (= prev 0) (= glsl 0) (/= (+ prev (ash phdr -16)) at) (/= (ash phdr -16) 5)
              (>= rtype bound) (= (logand (aref (spo-flags opt) rtype) +spv-opt-int+) 0)
              (>= res bound) (/= (logand (aref (spo-flags opt) res) +spv-opt-pinned+) 0))
      (return-from spv-opt-try-minmax 0))
    (let ((cmp (logand phdr #xFFFF)) (cmp-res (aref words (+ prev 2)))
          (x (aref words (+ prev 3))) (y (aref words (+ prev 4))))
      (declare (type u32 cmp cmp-res x y))
      (when (or (< cmp (spv-opcode OpUGreaterThan)) (> cmp (spv-opcode OpSLessThanEqual))
                (/= cmp-res cond-id) (>= cmp-res bound) (/= (aref (spo-reads opt) cmp-res) 1)
                (/= (logand (aref (spo-flags opt) cmp-res) +spv-opt-pinned+) 0)
                (= sel-t sel-f)
                (not (or (and (= x sel-t) (= y sel-f)) (and (= x sel-f) (= y sel-t))))
                (>= x bound) (>= y bound)
                (/= (aref (spo-type-of opt) x) rtype) (/= (aref (spo-type-of opt) y) rtype))
        (return-from spv-opt-try-minmax 0))
      (let* ((signed-p (= (logand cmp 1) 1))
             (less-p (>= cmp (spv-opcode OpULessThan)))
             (straight-p (= x sel-t))
             (min-p (eq less-p straight-p))
             (eop (cond ((and min-p signed-p) (spv-opcode SMin "GLSL.std.450"))
                        (min-p (spv-opcode UMin "GLSL.std.450"))
                        (signed-p (spv-opcode SMax "GLSL.std.450"))
                        (t (spv-opcode UMax "GLSL.std.450")))))
        (spv-opt-set-nops words prev 4)
        (let ((nat (+ prev 4)))
          (setf (aref words nat)       (logior (ash 7 16) (spv-opcode OpExtInst))
                (aref words (+ nat 1)) rtype
                (aref words (+ nat 2)) res
                (aref words (+ nat 3)) glsl
                (aref words (+ nat 4)) eop
                (aref words (+ nat 5)) x
                (aref words (+ nat 6)) y
                (aref (spo-def opt) res) nat
                (aref (spo-def opt) cmp-res) 0
                (aref (spo-flags opt) cmp-res) (logior (aref (spo-flags opt) cmp-res) +spv-opt-gone+))
          nat)))))

(defun-spv-opt spv-opt-sweep (opt words count)
  "one forward pass over functions in WORDS[first-fn..count) -> 1 if any rewrite happened, else 0"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 count))
  (let ((bound (spo-bound opt)) (glsl (spo-glsl-id opt)) (era 1) (prev 0) (any 0)
        (i (spo-first-fn opt)))
    (declare (type u32 bound glsl era prev any i))
    (loop while (< i count) do
      (let* ((hdr (aref words i)) (w (ash hdr -16)) (op (logand hdr #xFFFF)))
        (declare (type u32 hdr w op))
        (if (= op (spv-opcode OpNop))
            (setq i (+ i w))
            (let ((meta (spv-opt-meta-of op)))
              (spv-opt-rewrite-refs opt words i w op meta)
              (cond
                ((= op (spv-opcode OpLabel))
                 (setq era (1+ era) prev 0 i (+ i w)))
                ((or (= op (spv-opcode OpFunction)) (= op (spv-opcode OpFunctionParameter))
                     (= op (spv-opcode OpFunctionEnd)))
                 (setq era (1+ era) prev 0 i (+ i w)))
                ((= op (spv-opcode OpVariable))
                 (setq prev 0 i (+ i w)))
                ((= op (spv-opcode OpStore))
                 (if (and (>= w 3) (< (aref words (+ i 1)) bound) (< (aref words (+ i 2)) bound))
                     (let* ((ptr (aref words (+ i 1))) (v (aref words (+ i 2)))
                            (base (spv-opt-trace-local-base opt words ptr)))
                       (declare (type u32 ptr v base))
                       (cond ((and (= base ptr) (/= (logand (aref (spo-flags opt) base) +spv-opt-local-var+) 0))
                              (if (= w 3)
                                  (setf (aref (spo-stored opt) base) v
                                        (aref (spo-stored-at opt) base) era)
                                  (setf (aref (spo-stored-at opt) base) 0)))
                             ((/= (logand (aref (spo-flags opt) base) +spv-opt-local-var+) 0)
                              (setf (aref (spo-stored-at opt) base) 0))
                             ((/= (aref (spo-def opt) base) 0)
                              (setq era (1+ era)))))
                     (setq era (1+ era)))
                 (setq prev 0 i (+ i w)))
                (t
                 (let ((pure-p (spv-opt-pure-inst-p op meta words i w glsl))
                       (res (if (and (logbitp 17 meta) (>= w 2))
                                (aref words (+ i (if (logbitp 16 meta) 2 1)))
                                0))
                       (folded 0) (did-rewrite 0))
                   (declare (type u32 res folded did-rewrite))
                   (when (and (not pure-p) (/= op (spv-opcode OpLoad)))
                     (setq era (1+ era)))
                   ;; Rule 1: intra-block Load after whole Store of Private/Function variable
                   (when (and (= op (spv-opcode OpLoad)) (= w 4) (< res bound)
                              (= (logand (aref (spo-flags opt) res) +spv-opt-pinned+) 0))
                     (let ((ptr (aref words (+ i 3))))
                       (when (and (< ptr bound)
                                  (/= (logand (aref (spo-flags opt) ptr) +spv-opt-local-var+) 0)
                                  (= (aref (spo-stored-at opt) ptr) era)
                                  (/= (aref (spo-stored opt) ptr) 0)
                                  (= (aref (spo-type-of opt) (aref (spo-stored opt) ptr)) (aref words (+ i 1))))
                         (setq folded (aref (spo-stored opt) ptr)))))
                   ;; Known-bits propagation + identity folding on 32-bit pure integer ops
                   (when (and (= folded 0) pure-p (/= res 0) (< res bound) (logbitp 16 meta)
                              (= (logand (aref (spo-flags opt) res) +spv-opt-pinned+) 0))
                     (setq folded (spv-opt-propagate-bits opt words i w op res)))
                   (when (/= folded 0)
                     (setf (aref (spo-replace opt) res) folded
                           (aref (spo-def opt) res) 0
                           (aref (spo-flags opt) res) (logior (aref (spo-flags opt) res) +spv-opt-gone+))
                     (spv-opt-set-nops words i w)
                     (setq any 1 did-rewrite 1 prev 0 i (+ i w)))
                   ;; Rule 2: OpBitFieldInsert
                   (when (and (= did-rewrite 0) (= op (spv-opcode OpBitwiseOr)) (= w 5))
                     (let ((nat (spv-opt-try-bitfield-insert opt words prev i)))
                       (when (/= nat 0)
                         (setq any 1 did-rewrite 1 prev nat i (+ nat 7)))))
                   ;; Rule 3: UMin/SMin/UMax/SMax
                   (when (and (= did-rewrite 0) (= op (spv-opcode OpSelect)) (= w 6))
                     (let ((nat (spv-opt-try-minmax opt words prev i)))
                       (when (/= nat 0)
                         (setq any 1 did-rewrite 1 prev nat i (+ nat 7)))))
                   (when (= did-rewrite 0)
                     (setq prev i i (+ i w))))))))))
    any))

(defun-spv-opt spv-opt-rewrite-all-refs (opt words count)
  "rewrite any lingering replaced IdRef operands across functions (e.g. forward phi edges)"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 count))
  (let ((i (spo-first-fn opt)))
    (declare (type u32 i))
    (loop while (< i count) do
      (let* ((hdr (aref words i)) (w (ash hdr -16)) (op (logand hdr #xFFFF)))
        (unless (or (= op (spv-opcode OpNop)) (<= w 0))
          (spv-opt-rewrite-refs opt words i w op (spv-opt-meta-of op)))
        (setq i (+ i w)))))
  nil)

(defun-spv-opt spv-opt-dce (opt words count)
  "backward-iterate DCE on pure instructions and non-volatile local loads with 0 readers"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 count))
  (let ((bound (spo-bound opt)) (glsl (spo-glsl-id opt)) (changed 1))
    (declare (type u32 bound glsl changed))
    (loop while (/= changed 0) do
      (setq changed 0)
      (spv-opt-index-functions opt words count)
      (let ((i (spo-first-fn opt)))
        (declare (type u32 i))
        (loop while (< i count) do
          (let* ((hdr (aref words i)) (w (ash hdr -16)) (op (logand hdr #xFFFF)))
            (unless (or (= op (spv-opcode OpNop)) (<= w 0))
              (let ((meta (spv-opt-meta-of op)))
                (when (and (logbitp 17 meta) (>= w 2))
                  (let ((res (aref words (+ i (if (logbitp 16 meta) 2 1)))))
                    (when (and (< res bound) (= (aref (spo-reads opt) res) 0)
                               (= (logand (aref (spo-flags opt) res) +spv-opt-pinned+) 0)
                               (or (spv-opt-pure-inst-p op meta words i w glsl)
                                   (and (= op (spv-opcode OpLoad)) (= w 4) (< (aref words (+ i 3)) bound)
                                        (/= (logand (aref (spo-flags opt) (aref words (+ i 3)))
                                                    +spv-opt-local-var+)
                                            0))))
                      (spv-opt-set-nops words i w)
                      (setq changed 1))))))
            (setq i (+ i w)))))))
  nil)

(defun-spv-opt spv-opt-compact (opt words count)
  "remove all OpNop words in [first-fn..count) and return the new total word count"
  (declare (type spv-opt opt) (type (simple-array (unsigned-byte 32) (*)) words) (type u32 count))
  (let ((dst (spo-first-fn opt)) (i (spo-first-fn opt)))
    (declare (type u32 dst i))
    (loop while (< i count) do
      (let* ((hdr (aref words i)) (w (ash hdr -16)) (op (logand hdr #xFFFF)))
        (unless (or (= op (spv-opcode OpNop)) (<= w 0))
          (unless (= dst i)
            (dotimes (k w)
              (setf (aref words (+ dst k)) (aref words (+ i k)))))
          (setq dst (+ dst w)))
        (setq i (+ i w))))
    dst))

(defun-spv-opt spv-opt-values (words count &optional (opt *spv-opt*))
  "Run SPIR-V intra-block store->load forwarding, known-bits constant/identity folding,
   OpBitFieldInsert, and integer min/max peepholes on WORDS[0..COUNT) -> new word count."
  (declare (type (simple-array (unsigned-byte 32) (*)) words) (type u32 count) (type spv-opt opt))
  (unless (spv-opt-valid-layout-p words count)
    (return-from spv-opt-values count))
  (spv-opt-clear opt (aref words 3))
  (spv-opt-scan-preamble opt words count)
  (let ((cur count))
    (declare (type u32 cur))
    (when (< (spo-first-fn opt) cur)
      (dotimes (round 4)
        (declare (ignore round))
        (spv-opt-index-functions opt words cur)
        (let ((any (spv-opt-sweep opt words cur)))
          (when (= any 0) (return))
          (spv-opt-rewrite-all-refs opt words cur)
          (spv-opt-dce opt words cur)
          (setq cur (spv-opt-compact opt words cur)))))
    cur))
