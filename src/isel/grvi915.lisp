;;;; grvi915.lisp - the i915 back end of grv: a graph of grv.lisp lowered to a gen 9 EU kernel (SIMD16), by the build's proved tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the kit's build decides (docs/meta.md, "Build time pays, run time does not"): grvrules.lisp
;;;; proves each node kind's EU form and the two-node fusions (cmake/grvi915.lisp writes them), and
;;;; DEFINE-GRV-HOST-PLANS turns that file into two switches, GRVI915-EMIT-KIND (a kind's form) and
;;;; GRVI915-FUSE-MATCH / -FUSE-EMIT (a fusion's fixed tests: the root's kind, the inner node's kind, the
;;;; leaves' equalities). What the run time does, in linear passes over the graph:
;;;;
;;;;   1. the structures' outputs made (an OUT node for each γ and θ value, found or made: hash-consing),
;;;;      dead nodes, uniform values (grv.lisp);
;;;;   2. fusion: each node tried against the fusions of its kind; an inner node only the fusion reads is
;;;;      not emitted;
;;;;   3. classes: a value is SCALAR (one dword, computed once in SIMD1 with NoMask, read as the region
;;;;      <0;1,0>) when it is uniform and its operands are scalar or direct; DIRECT when it is a constant
;;;;      (an immediate), a parameter word (r1.k) or the group's id (r0.1, r0.6, r0.7): no register; else
;;;;      VECTOR (16 dwords, two GRFs, SIMD16 under the channels' mask). A θ's values to a fixed point;
;;;;   4. positions and last uses (a walk in emission order; a value read in a loop lives to its end);
;;;;   5. the same walk again: registers by linear scan (scalars a dword each, packed; vectors two GRFs from
;;;;      the top), and the instructions written with euenc.lisp.
;;;;
;;;; Control flow: a γ is a predicated sel when its arms are a few nodes without effects and it carries
;;;; no state, else if / else / endif; a θ is a loop whose while jumps back while its predicate holds
;;;; in some channel. Its values live in one register each from before the loop to their last use; a
;;;; γ's outputs in one register written at the end of each arm. A predicate is a flag (f0.0): a bool is
;;;; a dword of 0 or ~0 (cmp writes both), and its flag is set again (cmp.nz) only when f0.0 holds
;;;; something else.
;;;;
;;;; Integer division is SIMD8 only (eusem.lisp's :max-exec): a vector's is two halves, the second of
;;;; quarter 2. A send's destination has horizontal stride code 0 (bit 61 is also SEND_EX_DESC_IS_REG).
;;;; Memory: loads and stores are data port 1's untyped surface messages (SIMD16, stateless: an address
;;;; is a byte offset from the general state's base); a binding is only an order of states here. An
;;;; image's texels are typed surface messages to its binding table entry (gpgpu.lisp's RENDER_SURFACE_STATE),
;;;; SIMD8 halves.
;;;;
;;;; A work group is one SIMD16 thread, so a barrier needs no gateway message (Mesa's brw_from_nir.cpp,
;;;; nir_intrinsic_barrier: "The whole workgroup fits in a single HW thread ... just emit a scheduling
;;;; fence"); its memory side is data port 0's memory fence with commit, as Mesa writes it on gen 9
;;;; (brw_lower_logical_sends.cpp's lower of SHADER_OPCODE_MEMORY_FENCE: r0 the header, mlen 1, rlen 1).
;;;; atomic-add is an untyped atomic add (GEN_AOP_ADD) of SIMD16, stateless, the old values returned
;;;; (brw_eu.h's brw_dp_untyped_atomic_desc): its value (OUT 0) is the node's register.
;;;;
;;;; The thread: r0 its header (r0.1 the group's x), r1 the CURBE (8 dwords: parameter words), r127 the
;;;; scratch of the lanes' ids and of the end of thread.
;;;;
;;;;   (grvi915-compile)  the graph made (roots given) -> the kernel's instructions in *EU-CODE*, or 0
;;;;                      (*GRVI915-WHY* says why)

(in-package :isel)

;;; ---- build time: the plans file's form

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun grvi915-type-class (name)
    "a type's class: 0 ud, 1 d, 2 f, 3 hf"
    (cond ((string= name "d") 1) ((string= name "f") 2) ((string= name "hf") 3) (t 0)))

  (defun grvi915-form-info (form)
    "(op cmod neg ty max-exec shape dty) of eusem's FORM: TY the sources' class (GRVI915-TYPE-CLASS), DTY
     the destination's (a conversion's; a comparison's bool a dword); SHAPE 0 an ALU form, 1 a comparison
     (a bool and the flag), 2 a sel on a predicate (its last operand), 3 a bool's logic (on dwords of 0
     or ~0), 4 mad (three sources, Align16). A form of HF is SIMD8 (mixed float mode)"
    (let* ((s (rest (isa.i915::i915-sem form))) (e (getf s :emit))
           (ty (grvi915-type-class (fourth e)))
           (dty (cond ((fifth e) (grvi915-type-class (fifth e))) (t ty))))
      (list (isa.i915::i915-op-hw (first e)) (second e) (third e) ty
            (if (or (= ty 3) (= dty 3)) (min 8 (getf s :max-exec)) (getf s :max-exec))
            (cond ((string= (first e) "cmp") 1)
                  ((string= (first e) "mad") 4)
                  ((and (eq (getf s :rkind) :u32) (member :bool (getf s :okinds))) 2)
                  ((eq (getf s :rkind) :bool) 3)
                  (t 0))
            dty)))

  (defun grvi915-ref-form (spec bind)
    "an operand of a plan: a leaf (BIND gives its node's form) or (:const n) -> the form of its ref"
    (cond ((integerp spec) (funcall bind spec))
          ((and (consp spec) (eq (car spec) :const)) `(logior #x100000000 ,(second spec)))
          (t (error "grvi915: a plan of more than one form (~S): not written yet" spec))))

  (defun grvi915-emit-call (plan x bind)
    (destructuring-bind (op cmod neg ty mx shape dty) (grvi915-form-info (first plan))
      (let ((refs (mapcar (lambda (s) (grvi915-ref-form s bind)) (rest plan))))
        `(grvi915-form ,op ,cmod ,neg ,(+ ty (* 4 dty)) ,mx ,shape ,x ,(or (first refs) 0) ,(or (second refs) 0)
                       ,(or (third refs) 0) ,(length refs)))))

  (defun grvi915-pattern-tests (p x)
    "the tests of fusion pattern P on node X, and the leaves' forms -> (values tests leaves inner-form)"
    (let ((tests nil) (leaves nil) (inner nil))
      (loop for o in (rest p) for i from 0
            do (let ((at `(grv-arg-of ,x ,i)))
                 (cond ((consp o)
                        (if (eq (car o) :const)
                            (push `(and (grv-const-p ,at) (= (grv-imm-of ,at) ,(second o))) tests)
                            (progn
                              (setq inner at)
                              (push `(= (aref *grv-kind* ,at) ,(grv-kind-number (first o))) tests)
                              (loop for o2 in (rest o) for j from 0
                                    do (let ((at2 `(grv-arg-of ,at ,j)))
                                         (cond ((and (consp o2) (eq (car o2) :const))
                                                (push `(and (grv-const-p ,at2) (= (grv-imm-of ,at2) ,(second o2))) tests))
                                               ((assoc o2 leaves) (push `(= ,at2 ,(cdr (assoc o2 leaves))) tests))
                                               (t (setq leaves (acons o2 at2 leaves)))))))))
                       ((assoc o leaves) (push `(= ,at ,(cdr (assoc o leaves))) tests))
                       (t (setq leaves (acons o at leaves))))))
      ;; in the pattern's order: an inner node's kind is tested before its operands are read
      (values (nreverse tests) leaves inner))))

(defmacro define-grv-host-plans (host kinds fusions &optional expand)
  "the back end's switches from grvrules.lisp's plans (the file cmake/grvi915.lisp writes); EXPAND the
   kinds of no form that grvexp.lisp expands (*GRV-KIND-EXPAND*, set when the kit is built)"
  (declare (ignore host))
  `(progn
     (defparameter *grvi915-expanded* (grv-expand-set ,@expand) "the kinds the back end has expanded")
     (defun grvi915-emit-kind (x)
       "node X by its kind's form -> 1, or 0: no form"
       (declare (type u32 x))
       (let ((k (aref *grv-kind* x)))
         (declare (type u32 k))
         (cond ,@(loop for (name cost plan) in kinds
                       collect `((= k ,(grv-kind-number name))
                                 ,(grvi915-emit-call plan 'x (lambda (n) `(grv-arg-of x ,n)))
                                 1))
               (t 0))))
     (defun grvi915-fuse-match (x)
       "the fusion (its number + 1) whose pattern node X is the root of, or 0"
       (declare (type u32 x))
       (let ((k (aref *grv-kind* x)))
         (declare (type u32 k))
         (cond ,@(loop for (p cost plan) in fusions for i from 1
                       collect `((and (= k ,(grv-kind-number (first p)))
                                      ,@(nth-value 0 (grvi915-pattern-tests p 'x)))
                                 ,i))
               (t 0))))
     (defun grvi915-fuse-inner (x n)
       "the inner node of fusion N rooted at X"
       (declare (type u32 x n))
       (cond ,@(loop for (p cost plan) in fusions for i from 1
                     collect `((= n ,i) ,(nth-value 2 (grvi915-pattern-tests p 'x))))
             (t 0)))
     (defun grvi915-fuse-emit (x n)
       "fusion N rooted at X written"
       (declare (type u32 x n))
       (cond ,@(loop for (p cost plan) in fusions for i from 1
                     collect (let ((leaves (nth-value 1 (grvi915-pattern-tests p 'x))))
                               `((= n ,i) ,(grvi915-emit-call plan 'x (lambda (l) (cdr (assoc l leaves)))))))
             (t nil))
       nil)
     (defun grvi915-fuse-leaf (x n k)
       "leaf K of fusion N rooted at X, or +GRV-NONE+"
       (declare (type u32 x n k))
       (cond ,@(loop for (p cost plan) in fusions for i from 1
                     collect (let ((leaves (nth-value 1 (grvi915-pattern-tests p 'x))))
                               `((= n ,i) (cond ,@(loop for (l . f) in leaves collect `((= k ,l) ,f))
                                                (t +grv-none+)))))
             (t +grv-none+)))))

;;; ---- the run time's state

(defconstant +be-none+ 0)
(defconstant +be-scalar+ 1)
(defconstant +be-vector+ 2)
(defconstant +be-direct+ 3)
(defconstant +be-max-instr+ 2040 "gpgpu.lisp's kernel space: 32 KiB, the interface descriptor after it")

(declaim (type (simple-array (unsigned-byte 8) (65536)) *be-class*)
         (type (simple-array (unsigned-byte 32) (65536)) *be-reg*)
         (type (simple-array (unsigned-byte 8) (1024)) *be-slot*)
         (type (simple-array (unsigned-byte 32) (1024)) *be-act*)
         (type (simple-array (unsigned-byte 32) (64)) *be-tmps*)
         (type u32 *be-mode* *be-p* *be-pc* *be-nact* *be-flag* *be-flag-wide* *be-why* *be-lanes*))
(defvar *be-class* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *be-reg* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "a value's first dword: GRF * 8 + its dword")
(defvar *be-tmps* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
  "a θ's next values that alias another carried output, copied first")
(defvar *be-slot* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0) "1: the dword is taken")
(defvar *be-act* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0) "the values in registers")
(defparameter *be-mode* 0 "0 the walk that numbers, 1 the walk that writes")
(defparameter *be-p* 0 "the position")
(defparameter *be-pc* 0 "the next instruction")
(defparameter *be-nact* 0)
(defparameter *be-flag* +grv-none+ "the bool f0.0 holds")
(defparameter *be-flag-wide* 0 "1: in every channel the mask has, 0: in channel 0 only (SIMD1 NoMask)")
(defparameter *be-why* 0 "0, or why the graph was not lowered: 1 a kind with no form, 2 registers, 3 the
  kernel's size, 4 the graph's capacity, 5 a node kind the back end does not take")
(defparameter *be-lanes* +grv-none+ "the lanes' ids' node")
(defparameter *be-float* 0 "1: the kernel has a float form (walk 0): it starts by setting cr0.0")
(defconstant +be-cr0-float+ #xC80
  "cr0.0's bits a float kernel sets ([KBLPRM7] cr0, page 773-774): 7 and 10 denormals kept (F, HF: the
   kit's IEEE arithmetic has them), 11 IEEE min/max (an sNaN operand's result a NaN, as minNum's). Bit 12
   stays clear: a float to integer conversion truncates (RTZ), as f2i and f2u do; bits 5:4 RTNE")
(declaim (type (simple-array u32 (4)) *be-binding-off*))
(defvar *be-binding-off* (make-array 4 :element-type 'u32 :initial-element 0)
  "stateless A32 byte offset in the data BO for each compute binding 0..3 (default 0: flat data BO)")
(defparameter *grvi915-why* 0)
(defparameter *grvi915-why-kind* 0 "why 1: the kind of node no EU form lowers")

(defun be-refuse (why) (declare (type u32 why)) (when (= *be-why* 0) (setq *be-why* why)) nil)

(defmacro be-k (name) `(grv-kind ,name))

;;; ---- 3. classes (outputs, aliases, and fusions are shared in grvpass.lisp)

(defun be-direct-p (x)
  (declare (type u32 x))
  (let ((k (aref *grv-kind* x)))
    (or (= k (be-k "const")) (= k (be-k "param")) (= k (be-k "group-id")))))

(defun be-sc (x)
  "1 when value X is scalar or direct"
  (declare (type u32 x))
  (let ((c (aref *be-class* (aref *grv-p-alias* x)))) (if (or (= c +be-scalar+) (= c +be-direct+)) 1 0)))

(defun be-class-range (first end)
  "the classes of nodes FIRST .. END - 1; a θ's values to their fixed point"
  (declare (type u32 first end))
  (let ((x first))
    (declare (type u32 x))
    (loop
      (when (>= x end) (return))
      (let ((k (aref *grv-kind* x)) (u (if (grv-uniform-p x) 1 0)))
        (declare (type u32 k u))
        (setf (aref *be-class* x)
              (cond ((be-direct-p x) +be-direct+)
                    ((= (grv-p-atomic-kind-p k) 1) +be-vector+) ; its old values (OUT 0, its alias)
                    ((or (= k (be-k "ffma")) (= k (be-k "fmad"))) +be-vector+) ; mad: Align16, a whole register
                    ((or (= (aref *grv-type* x) +grv-state+) (= (aref *grv-type* x) +grv-tuple+)) +be-none+)
                    ((or (= k (be-k "local-id")) (= k (be-k "load")) (= k (be-k "image-load"))) +be-vector+)
                    ((= k (be-k "arg")) +be-none+)
                    ((= k (be-k "out"))
                     (let* ((g (grv-arg-of x 0)) (j (grv-imm-of x)))
                       (declare (type u32 g j))
                       (cond ((= (aref *grv-kind* g) (be-k "gamma"))
                              (if (and (= u 1) (= (be-sc (grv-result (logand (aref *grv-imm* g) #xFFFF) j)) 1)
                                       (= (be-sc (grv-result (logand (ash (aref *grv-imm* g) -16) #xFFFF) j)) 1))
                                  +be-scalar+ +be-vector+))
                             ;; a θ's value: its class was set with the θ (below)
                             (t (aref *be-class* x)))))
                    ((= u 0) +be-vector+)
                    (t (let ((all 1))
                         (declare (type u32 all))
                         (dotimes (j (aref *grv-nargs* x))
                           (when (= (be-sc (grv-arg-of x j)) 0) (setq all 0)))
                         (if (= all 1) +be-scalar+ +be-vector+)))))
        (when (= k (be-k "theta"))
          ;; values start scalar where uniform; one found vector (its initial or next value is) makes
          ;; the body be swept again
          (let ((r (wrap 32 (aref *grv-imm* x))) (again 1))
            (declare (type u32 r again))
            (loop
              (when (= again 0) (return))
              (setq again 0)
              (dotimes (j (aref *grv-nargs* x))
                (let ((o (grv-p-out x j)))
                  (declare (type u32 o))
                  (when (and (= (grv-p-own-out-p x o) 1) (= (aref *be-class* o) +be-scalar+))
                    (when (or (not (grv-uniform-p o)) (= (be-sc (grv-arg-of x j)) 0) (= (be-sc (grv-result r j)) 0))
                      (setf (aref *be-class* o) +be-vector+)
                      (setq again 1)))))
              (when (= again 1) (be-class-range (aref *grv-rg-first* r) (aref *grv-rg-end* r)))))))
      (setq x (+ x 1))))
  nil)

(defun be-classes ()
  ;; a θ's outputs: scalar where uniform, until the θ says otherwise (they come after it in node order)
  (dotimes (x *grv-n*)
    (setf (aref *be-class* x)
          (if (and (= (aref *grv-kind* x) (be-k "out")) (= (aref *grv-kind* (grv-arg-of x 0)) (be-k "theta"))
                   (/= (aref *grv-type* x) +grv-state+))
              (if (grv-uniform-p x) +be-scalar+ +be-vector+)
              +be-none+)))
  (be-class-range 0 *grv-n*)
  nil)

;;; ---- registers

(defun be-free-expired ()
  "the values whose last use is before the position give their dwords back"
  (let ((j 0))
    (declare (type u32 j))
    (dotimes (i *be-nact*)
      (let ((x (aref *be-act* i)))
        (declare (type u32 x))
        (if (< (aref *grv-p-end* x) *be-p*)
            (let ((s (aref *be-reg* x)) (n (if (= (aref *be-class* x) +be-vector+) 16 1)))
              (declare (type u32 s n))
              (dotimes (d n) (setf (aref *be-slot* (+ s d)) 0)))
            (progn (setf (aref *be-act* j) x) (setq j (+ j 1))))))
    (setq *be-nact* j))
  nil)

(defun be-alloc-slots (vector)
  "a free dword (VECTOR 0: the lowest, from r2) or two free GRFs (from r125 down) -> the first dword, or
   +GRV-NONE+"
  (declare (type u32 vector))
  (if (= vector 0)
      (let ((s 16))
        (declare (type u32 s))
        (loop
          (when (>= s (* 8 126)) (return +grv-none+))
          (when (= (aref *be-slot* s) 0) (setf (aref *be-slot* s) 1) (return s))
          (setq s (+ s 1))))
      (let ((r 124))
        (declare (type u32 r))
        (loop
          (let ((free 1))
            (declare (type u32 free))
            (dotimes (d 16) (when (= (aref *be-slot* (+ (* 8 r) d)) 1) (setq free 0)))
            (when (= free 1)
              (dotimes (d 16) (setf (aref *be-slot* (+ (* 8 r) d)) 1))
              (return (* 8 r))))
          (when (<= r 2) (return +grv-none+))
          (setq r (- r 1))))))

(defun be-def (x)
  "value X made here: its position (walk 0), its register (walk 1)"
  (declare (type u32 x))
  (if (= *be-mode* 0)
      (grv-p-def-pos x *be-p*)
      (let ((c (aref *be-class* x)))
        (declare (type u32 c))
        (when (or (= c +be-scalar+) (= c +be-vector+))
          (be-free-expired)
          (let ((s (be-alloc-slots (if (= c +be-vector+) 1 0))))
            (declare (type u32 s))
            (if (or (= s +grv-none+) (>= *be-nact* 1024))
                (be-refuse 2)
                (setf (aref *be-reg* x) s (aref *be-act* *be-nact*) x *be-nact* (+ *be-nact* 1)))))))
  nil)

(defun be-use (x)
  "value X read here"
  (declare (type u32 x))
  (when (= *be-mode* 0) (grv-p-use-pos x *be-p*))
  nil)

(defun be-temp (vector)
  "a register for one instruction (freed by BE-TEMP-FREE) -> its first dword"
  (declare (type u32 vector))
  (let ((s (be-alloc-slots vector)))
    (declare (type u32 s))
    (when (= s +grv-none+) (be-refuse 2) (setq s (* 8 2)))
    s))

(defun be-temp-free (s vector)
  (declare (type u32 s vector))
  (dotimes (d (if (= vector 1) 16 1)) (setf (aref *be-slot* (+ s d)) 0))
  nil)

;;; ---- operands and instructions

(defun be-ty (ty)
  "a register's type of class TY: 0 ud, 1 d, 2 f, 3 hf"
  (declare (type u32 ty))
  (case ty (0 (isa.i915::eu-type "ud")) (1 (isa.i915::eu-type "d")) (2 (isa.i915::eu-type "f"))
    (t (isa.i915::eu-type "hf"))))
(defun be-ity (ty)
  "an immediate's type of class TY (an HF value's dword as UD)"
  (declare (type u32 ty))
  (case ty (1 (isa.i915::eu-type "d" t)) (2 (isa.i915::eu-type "f" t)) (t (isa.i915::eu-type "ud" t))))

(defun be-imm-ref-p (ref)
  "1 when operand REF is an immediate: a constant node or a value (bit 32)"
  (declare (type u64 ref))
  (cond ((>= ref #x200000000) 0)
        ((or (>= ref #x100000000) (grv-const-p (wrap 32 ref))) 1)
        (t 0)))

(defun be-imm-value (ref)
  "the immediate's dword: a bool's true is ~0, as a bool's dword in a register"
  (declare (type u64 ref))
  (cond ((>= ref #x100000000) (wrap 32 ref))
        ((and (= (aref *grv-type* (wrap 32 ref)) +grv-bool+) (/= (grv-imm-of (wrap 32 ref)) 0)) #xFFFFFFFF)
        (t (grv-imm-of (wrap 32 ref)))))

(defun be-scalar-src (slot ty)
  (declare (type u32 slot ty))
  (isa.i915::eu-opnd isa.i915::+eu-grf+ (ash slot -3) (* 4 (logand slot 7)) (be-ty ty) 0 0 0))

(defun be-src (ref ty)
  "the source operand of REF (a node, or an immediate) read as TY (0 ud, 1 d)"
  (declare (type u64 ref) (type u32 ty))
  (if (= (be-imm-ref-p ref) 1)
      (isa.i915::eu-imm (be-ity ty) (be-imm-value ref))
      (let* ((x (aref *grv-p-alias* (wrap 32 ref))) (k (aref *grv-kind* x)))
        (declare (type u32 x k))
        (cond ((= k (be-k "param")) (be-scalar-src (+ 8 (logand (grv-imm-of x) 7)) ty))
              ((= k (be-k "group-id")) (be-scalar-src (if (= (grv-imm-of x) 0) 1 (+ 5 (grv-imm-of x))) ty))
              ((= (aref *be-class* x) +be-scalar+) (be-scalar-src (aref *be-reg* x) ty))
              (t (isa.i915::eu-opnd isa.i915::+eu-grf+ (ash (aref *be-reg* x) -3) 0 (be-ty ty)
                                    (isa.i915::eu-stride 8) (isa.i915::eu-width 8) (isa.i915::eu-stride 1)))))))

(defun be-src-vector-p (ref)
  (declare (type u64 ref))
  (if (and (= (be-imm-ref-p ref) 0) (= (aref *be-class* (aref *grv-p-alias* (wrap 32 ref))) +be-vector+)) 1 0))

(defun be-src-hi (o ref)
  "operand O of REF for the second SIMD8 half: a vector's next GRF"
  (declare (type u64 o ref))
  (if (= (be-src-vector-p ref) 1) (+ o 1) o))

(defun be-dst-slot (slot vector ty)
  (declare (type u32 slot vector ty))
  (if (= vector 1)
      (isa.i915::eu-opnd isa.i915::+eu-grf+ (ash slot -3) 0 (be-ty ty) 0 0 (isa.i915::eu-stride 1))
      (isa.i915::eu-opnd isa.i915::+eu-grf+ (ash slot -3) (* 4 (logand slot 7)) (be-ty ty) 0 0 (isa.i915::eu-stride 1))))

(defun be-dst (x ty)
  (declare (type u32 x ty))
  (let ((a (aref *grv-p-alias* x)))
    (declare (type u32 a))
    (be-dst-slot (aref *be-reg* a) (if (= (aref *be-class* a) +be-vector+) 1 0) ty)))

(defun be-null (ty) (declare (type u32 ty)) (isa.i915::eu-opnd isa.i915::+eu-arf+ 0 0 (be-ty ty) 0 0 (isa.i915::eu-stride 1)))

(defun be-emit (op exec ctl dst s0 s1)
  "an ALU instruction at *BE-PC* (walk 1)"
  (declare (type u32 op exec ctl) (type u64 dst s0 s1))
  (when (= *be-mode* 1)
    (if (>= *be-pc* +be-max-instr+)
        (be-refuse 3)
        (isa.i915::eu-alu *be-pc* op exec ctl dst s0 s1))
    (setq *be-pc* (+ *be-pc* 1)))
  nil)

(defun be-ctl (vector pred cmod)
  "the control word of a vector's instruction (the mask) or a scalar's (SIMD1, NoMask)"
  (declare (type u32 vector pred cmod))
  (isa.i915::eu-ctl pred 0 (if (= vector 1) 0 1) cmod 0 0 0))

(defun be-exec (vector) (declare (type u32 vector)) (if (= vector 1) 4 0))

(defun be-mov-to (slot vector ref ty)
  "SLOT (a vector's or a scalar's) := REF"
  (declare (type u32 slot vector ty) (type u64 ref))
  (be-emit (isa.i915::eu-op "mov") (be-exec vector) (be-ctl vector 0 0) (be-dst-slot slot vector ty) (be-src ref ty) 0))

(defun be-flag-for (c wide)
  "f0.0 holds the bool C: in every channel of the mask (WIDE 1) or in channel 0 (a scalar's instruction)"
  (declare (type u32 c wide))
  (let ((a (aref *grv-p-alias* c)))
    (declare (type u32 a))
    ;; a flag set under the mask need not be set in channel 0, nor one set in channel 0 elsewhere
    (unless (and (= *be-flag* a) (= *be-flag-wide* wide))
      ;; an immediate only as the second source: a constant's in a register
      (if (= (be-imm-ref-p c) 1)
          (let ((t0 (be-temp 0)))
            (declare (type u32 t0))
            (be-mov-to t0 0 c 0)
            (be-emit (isa.i915::eu-op "cmp") (be-exec wide) (be-ctl wide 0 2) (be-null 0) (be-scalar-src t0 0)
                     (isa.i915::eu-imm (isa.i915::eu-type "ud" t) 0))
            (be-temp-free t0 0))
          (be-emit (isa.i915::eu-op "cmp") (be-exec wide) (be-ctl wide 0 2) (be-null 0) (be-src c 0)
                   (isa.i915::eu-imm (isa.i915::eu-type "ud" t) 0)))
      (setq *be-flag* a *be-flag-wide* wide)))
  nil)

(defun be-flag-lost () (setq *be-flag* +grv-none+) nil)

(defun be-src-as (ref ty)
  "REF's source of class TY: an HF value's a dword's low half (a vector's <16;8,2>, a SIMD8 half's)"
  (declare (type u64 ref) (type u32 ty))
  (let ((o (be-operand ref ty)))
    (declare (type u64 o))
    (if (and (= ty 3) (< ref #x200000000) (= (be-src-vector-p ref) 1))
        (isa.i915::eu-opnd isa.i915::+eu-grf+ (logand o #xFF) 0 (be-ty 3) (isa.i915::eu-stride 16)
                           (isa.i915::eu-width 8) (isa.i915::eu-stride 2))
        o)))

(defun be-dst-as (x ty)
  "node X's destination of class TY: an HF value the low half of each dword (horizontal stride 2)"
  (declare (type u32 x ty))
  (let ((d (be-dst x ty)))
    (declare (type u64 d))
    (if (= ty 3) (logior (logand d (lognot (ash 3 26))) (ash (isa.i915::eu-stride 2) 26)) d)))

(defun be-nan-test (ref vector)
  "f0.0 := REF (an F value) is a NaN: cmp.nz of it with itself ([KBLPRM7] cmp: .ne is true on a NaN)"
  (declare (type u64 ref) (type u32 vector))
  (be-emit (isa.i915::eu-op "cmp") (be-exec vector) (be-ctl vector 0 2) (be-null 2) (be-operand ref 2) (be-operand ref 2))
  (be-flag-lost))

(defun be-nan-set (x vector value)
  "node X := VALUE where f0.0 holds (its NaNs the kit's quiet NaN: docs/float.md \"NaN results\"; the EU
   propagates a NaN operand's payload, [KBLPRM7] \"Floating-Point NaN\")"
  (declare (type u32 x vector value))
  (be-emit (isa.i915::eu-op "mov") (be-exec vector) (be-ctl vector 1 0) (be-dst x 0)
           (isa.i915::eu-imm (isa.i915::eu-type "ud" t) value) 0))

(defun be-mad (x a b c)
  "node X := A * B + C by mad (Align16: src0 C, src1 A, src2 B), fused; an immediate or a direct value
   in a scalar temporary (three-source operands are registers), read replicated"
  (declare (type u32 x) (type u64 a b c))
  (let ((t0 +grv-none+) (t1 +grv-none+) (t2 +grv-none+) (aa a) (bb b) (cc c))
    (declare (type u32 t0 t1 t2) (type u64 aa bb cc))
    (when (= (be-imm-ref-p a) 1) (setq t0 (be-temp 0)) (be-mov-to t0 0 a 0) (setq aa (logior #x200000000 t0)))
    (when (= (be-imm-ref-p b) 1) (setq t1 (be-temp 0)) (be-mov-to t1 0 b 0) (setq bb (logior #x200000000 t1)))
    (when (= (be-imm-ref-p c) 1) (setq t2 (be-temp 0)) (be-mov-to t2 0 c 0) (setq cc (logior #x200000000 t2)))
    (when (= *be-mode* 1)
      (if (>= *be-pc* +be-max-instr+)
          (be-refuse 3)
          (isa.i915::eu-alu3 *be-pc* (isa.i915::eu-op "mad") 4 (be-ctl 1 0 0) (be-dst x 2)
                             (be-operand cc 2) (be-operand aa 2) (be-operand bb 2))))
    (when (= *be-mode* 1) (setq *be-pc* (+ *be-pc* 1)))
    (unless (= t2 +grv-none+) (be-temp-free t2 0))
    (unless (= t1 +grv-none+) (be-temp-free t1 0))
    (unless (= t0 +grv-none+) (be-temp-free t0 0)))
  nil)

(defun grvi915-form (op cmod neg tys mx shape x r0 r1 r2 n)
  "node X by an EU form: opcode OP, its condition modifier (math: its function) CMOD, the last source
   negated NEG, the sources' class and the destination's TYS (ty + 4 dty, GRVI915-TYPE-CLASS), its
   widest execution MX, its SHAPE (grvi915-form-info), the operands R0 R1 R2 (N of them). A float result
   has its NaNs made the kit's quiet NaN"
  (declare (type u32 op cmod neg tys mx shape x n) (type u64 r0 r1 r2))
  (let* ((ty (logand tys 3)) (dty (ash tys -2)) (ity (if (>= ty 2) 0 ty))
         (vector (if (= (aref *be-class* x) +be-vector+) 1 0)) (math (if (= op (isa.i915::eu-op "math")) 1 0))
         (a r0) (b r1) (tmp +grv-none+) (pred 0) (ctl-cmod (if (= shape 2) 0 cmod)))
    (declare (type u32 ty dty ity vector math tmp pred ctl-cmod) (type u64 a b))
    (when (= shape 4)
      (be-mad x r0 r1 r2)
      (be-nan-test x vector)
      (be-nan-set x vector #x7FC00000)
      (return-from grvi915-form nil))
    ;; a bool's logic on dwords of 0 or ~0: the constant 1 is ~0
    (when (= shape 3)
      (when (and (= (be-imm-ref-p a) 1) (= (be-imm-value a) 1)) (setq a (logior #x100000000 #xFFFFFFFF)))
      (when (and (= (be-imm-ref-p b) 1) (= (be-imm-value b) 1)) (setq b (logior #x100000000 #xFFFFFFFF))))
    ;; a negated immediate is the immediate's negation (a float's: its sign bit)
    (when (= neg 1)
      (if (= n 1)
          (when (= (be-imm-ref-p a) 1) (setq a (logior #x100000000 (be-neg-imm (be-imm-value a) ty))))
          (when (= (be-imm-ref-p b) 1) (setq b (logior #x100000000 (be-neg-imm (be-imm-value b) ty))))))
    ;; an immediate only as the last source (math: none): a commutative form's sources swapped, else the
    ;; immediate in a register
    (when (and (>= n 2) (= (be-imm-ref-p a) 1) (= math 0) (= (be-imm-ref-p b) 0) (= neg 0)
               (or (= op (isa.i915::eu-op "add")) (= op (isa.i915::eu-op "mul")) (= op (isa.i915::eu-op "and"))
                   (= op (isa.i915::eu-op "or")) (= op (isa.i915::eu-op "xor"))))
      (let ((s a)) (declare (type u64 s)) (setq a b b s)))
    (when (and (= (be-imm-ref-p a) 1) (or (>= n 2) (= math 1) (/= ty dty)))
      (setq tmp (be-temp 0))
      (be-mov-to tmp 0 a ity)
      (setq a (logior #x200000000 tmp)))
    (let ((tmp2 +grv-none+))
      (declare (type u32 tmp2))
      (when (and (= math 1) (>= n 2) (= (be-imm-ref-p b) 1))
        (setq tmp2 (be-temp 0))
        (be-mov-to tmp2 0 b ity)
        (setq b (logior #x200000000 tmp2)))
      ;; a sel on a predicate: f0.0 holds it
      (when (= shape 2)
        (be-flag-for (wrap 32 r2) vector)
        (setq pred 1))
      ;; binary16 from a float: its NaN found first (the source may be the destination's register)
      (when (= dty 3) (be-nan-test a vector))
      (let* ((s0 (be-src-as a ty)) (s1 (if (>= n 2) (be-src-as b ty) 0)) (dst (be-dst-as x dty))
             (ctl (be-ctl vector pred ctl-cmod)))
        (declare (type u64 s0 s1 dst) (type u32 ctl))
        (when (= neg 1) (if (= n 1) (setq s0 (be-neg-reg s0 a)) (setq s1 (be-neg-reg s1 b))))
        (if (and (= vector 1) (< mx 16))
            ;; SIMD8 halves: the second of quarter 2, a vector's next GRF
            (progn
              (be-emit op 3 ctl dst s0 s1)
              (be-emit op 3 (logior ctl (ash 1 14)) (+ dst 1) (be-operand-hi s0 a) (if (>= n 2) (be-operand-hi s1 b) 0)))
            (be-emit op (be-exec vector) ctl dst s0 s1))
        ;; binary16: the dword's high half cleared, a NaN the kit's quiet NaN (7E00h); a float: its NaN
        ;; results the kit's
        (cond ((= dty 3)
               (be-emit (isa.i915::eu-op "and") (be-exec vector) (be-ctl vector 0 0) (be-dst x 0) (be-src x 0)
                        (isa.i915::eu-imm (isa.i915::eu-type "ud" t) #xFFFF))
               (be-nan-set x vector #x7E00))
              ((and (= dty 2) (>= ty 2) (/= shape 1))
               (be-nan-test x vector)
               (be-nan-set x vector #x7FC00000))))
      (unless (= tmp2 +grv-none+) (be-temp-free tmp2 0)))
    (unless (= tmp +grv-none+) (be-temp-free tmp 0))
    ;; a comparison leaves its bool in f0.0; a sel with a condition modifier and others may change it
    (if (= shape 1)
        (setq *be-flag* (aref *grv-p-alias* x) *be-flag-wide* vector)
        (when (or (/= ctl-cmod 0) (= shape 1)) (be-flag-lost))))
  nil)

(defun be-neg-imm (v ty)
  "the immediate V negated, of class TY"
  (declare (type u32 v ty))
  (if (>= ty 2) (logxor v #x80000000) (wrap 32 (- v))))

(defun be-operand (ref ty)
  "REF's source: bit 33 a temporary scalar's dword"
  (declare (type u64 ref) (type u32 ty))
  (if (>= ref #x200000000) (be-scalar-src (wrap 32 ref) ty) (be-src ref ty)))

(defun be-operand-hi (o ref)
  (declare (type u64 o ref))
  (if (or (>= ref #x200000000) (= (be-imm-ref-p ref) 1)) o (be-src-hi o ref)))

(defun be-neg-reg (o ref)
  "O negated, when it is a register (an immediate was negated already)"
  (declare (type u64 o ref))
  (if (and (< ref #x200000000) (= (be-imm-ref-p ref) 1)) o (isa.i915::eu-neg o)))

;;; ---- sends: data port 1's untyped surface read and write, SIMD16, stateless

(defconstant +be-read16+ #x04205EFD "untyped surface read, SIMD16, R, mlen 2, rlen 2, BTI 253")
(defconstant +be-write16+ #x08025EFD "untyped surface write, SIMD16, R, mlen 4")
(defconstant +be-atomic-and16+ #x0820A1FD "untyped atomic and (GEN_AOP_AND), SIMD16, old values back: mlen 4, rlen 2, BTI 253")
(defconstant +be-atomic-or16+ #x0820A2FD "untyped atomic or (GEN_AOP_OR), SIMD16, old values back: mlen 4, rlen 2, BTI 253")
(defconstant +be-atomic-add16+ #x0820A7FD "untyped atomic add (GEN_AOP_ADD), SIMD16, old values back: mlen 4, rlen 2, BTI 253")
(defconstant +be-fence+ #x0219E000 "data port 0's memory fence, commit: a header, mlen 1, rlen 1")

(defun be-send-dst (slot)
  "a send's destination: horizontal stride code 0 (bit 61 is also SEND_EX_DESC_IS_REG)"
  (declare (type u32 slot))
  (isa.i915::eu-opnd isa.i915::+eu-grf+ (ash slot -3) 0 (isa.i915::eu-type "ud") 0 0 0))

(defun be-send (dst payload desc eot)
  (declare (type u64 dst) (type u32 payload desc eot))
  (when (= *be-mode* 1)
    (if (>= *be-pc* +be-max-instr+)
        (be-refuse 3)
        (isa.i915::eu-send *be-pc* (if (= eot 1) 3 4) (isa.i915::eu-ctl 0 0 eot 0 0 0 eot)
                           (if (= eot 1) isa.i915::+eu-sfid-ts+ isa.i915::+eu-sfid-dc1+) dst
                           (be-send-dst payload) desc))
    (setq *be-pc* (+ *be-pc* 1)))
  nil)

(defun be-send-x (exec ctl sfid dst payload desc)
  "a send to SFID of execution size 2^EXEC (not the end of the thread)"
  (declare (type u32 exec ctl sfid payload desc) (type u64 dst))
  (when (= *be-mode* 1)
    (if (>= *be-pc* +be-max-instr+)
        (be-refuse 3)
        (isa.i915::eu-send *be-pc* exec ctl sfid dst (be-send-dst payload) desc)))
  (setq *be-pc* (+ *be-pc* 1))
  nil)

(defun be-barrier ()
  "the work group's barrier: a memory fence (the group one thread: no gateway barrier), its reply a GRF"
  (let ((t0 (be-temp 1)))
    (declare (type u32 t0))
    (be-send-x 0 (isa.i915::eu-ctl 0 0 1 0 0 0 0) isa.i915::+eu-sfid-dc0+ (be-send-dst t0) 0 +be-fence+)
    (be-temp-free t0 1))
  nil)

(defun be-addr-to (slot ref off)
  "vector GRFs at SLOT := byte address REF + OFF (u32)"
  (declare (type u32 slot off) (type u64 ref))
  (cond ((= off 0) (be-mov-to slot 1 ref 0))
        ((= (be-imm-ref-p ref) 1)
         (be-mov-to slot 1 (logior #x100000000 (wrap 32 (+ (be-imm-value ref) off))) 0))
        (t (be-emit (isa.i915::eu-op "add") 4 (be-ctl 1 0 0) (be-dst-slot slot 1 0)
                    (be-src ref 0) (isa.i915::eu-imm (isa.i915::eu-type "ud" t) off))))
  nil)

(defun be-atomic (x)
  "X := each lane's old dword at its address, atomic op (add/and/or) with V: payload addr GRFs then V's"
  (declare (type u32 x))
  (let* ((t0 (be-temp-4)) (n (- (aref *grv-nargs* x) 2))
         (off (aref *be-binding-off* (logand (grv-imm-of x) 3)))
         (k (aref *grv-kind* x))
         (desc (cond ((= k (be-k "atomic-and")) +be-atomic-and16+)
                     ((= k (be-k "atomic-or")) +be-atomic-or16+)
                     (t +be-atomic-add16+))))
    (declare (type u32 t0 n off k desc))
    (be-addr-to t0 (grv-arg-of x n) off)
    (be-mov-to (+ t0 16) 1 (grv-arg-of x (+ n 1)) 0)
    (be-send (be-send-dst (aref *be-reg* x)) t0 desc 0)
    (be-temp-free t0 1)
    (be-temp-free (+ t0 16) 1))
  nil)

(defun be-load (x)
  "X := the dwords at each lane's address (+ binding base offset)"
  (declare (type u32 x))
  (let* ((a (grv-arg-of x 1)) (vec (be-src-vector-p a))
         (off (aref *be-binding-off* (logand (grv-imm-of x) 3))))
    (declare (type u32 a vec off))
    (if (and (= off 0) (= vec 1))
        (be-send (be-send-dst (aref *be-reg* x)) (aref *be-reg* (aref *grv-p-alias* a)) +be-read16+ 0)
        (let ((t0 (be-temp 1)))
          (declare (type u32 t0))
          (be-addr-to t0 a off)
          (be-send (be-send-dst (aref *be-reg* x)) t0 +be-read16+ 0)
          (be-temp-free t0 1))))
  nil)

(defun be-store (x)
  "each lane's value to its address (+ binding base offset): the payload the address's two GRFs, then the value's"
  (declare (type u32 x))
  (let ((t0 (be-temp-4))
        (off (aref *be-binding-off* (logand (grv-imm-of x) 3))))
    (declare (type u32 t0 off))
    (be-addr-to t0 (grv-arg-of x 1) off)
    (be-mov-to (+ t0 16) 1 (grv-arg-of x 2) 0)
    ;; the null register, of horizontal stride code 0 as every send's destination
    (be-send (isa.i915::eu-opnd isa.i915::+eu-arf+ 0 0 (isa.i915::eu-type "ud") 0 0 0) t0 +be-write16+ 0)
    (be-temp-free t0 1)
    (be-temp-free (+ t0 16) 1))
  nil)

(defun be-temp-4 ()
  "four free GRFs in a row -> the first dword"
  (let ((r 120))
    (declare (type u32 r))
    (loop
      (let ((free 1))
        (declare (type u32 free))
        (dotimes (d 32) (when (= (aref *be-slot* (+ (* 8 r) d)) 1) (setq free 0)))
        (when (= free 1)
          (dotimes (d 32) (setf (aref *be-slot* (+ (* 8 r) d)) 1))
          (return (* 8 r))))
      (when (<= r 2) (be-refuse 2) (return 16))
      (setq r (- r 1)))))

;;; typed surface messages: SIMD8 only ([MESAINTEL] brw_eu.h's brw_dp_typed_surface_rw_desc), a SIMD16
;;; value's in two halves of slot groups 1 and 2 (the second of quarter 2); the payload u, v, then the data

(defun be-typed-desc (write half bti)
  "the descriptor of a typed surface write (WRITE 1) or read of binding table index BTI, R only, half HALF"
  (declare (type u32 write half bti))
  (logior (logand bti #xFF) (ash (logior #xE (ash (+ half 1) 4)) 8) (ash (if (= write 1) 13 5) 14)
          (ash (if (= write 1) 0 1) 20) (ash (if (= write 1) 3 2) 25)))

(defun be-half-mov (slot ref half)
  "the GRF at SLOT := half HALF of REF (a vector's GRF of it, a scalar or an immediate as it is), SIMD8"
  (declare (type u32 slot half) (type u64 ref))
  (let ((o (be-src ref 0)))
    (declare (type u64 o))
    (be-emit (isa.i915::eu-op "mov") 3 (logior (be-ctl 1 0 0) (ash half 14)) (be-dst-slot slot 1 0)
             (if (= half 1) (be-src-hi o ref) o) 0)))

(defun be-send8 (dst payload desc half)
  "a SIMD8 send to data port 1 of quarter HALF"
  (declare (type u64 dst) (type u32 payload desc half))
  (when (= *be-mode* 1)
    (if (>= *be-pc* +be-max-instr+)
        (be-refuse 3)
        (isa.i915::eu-send *be-pc* 3 (logior (isa.i915::eu-ctl 0 0 0 0 0 0 0) (ash half 14)) isa.i915::+eu-sfid-dc1+
                           dst (be-send-dst payload) desc)))
  (setq *be-pc* (+ *be-pc* 1))
  nil)

(defun be-image (x write)
  "image-load X (WRITE 0: X := the texels) or image-store X (WRITE 1)"
  (declare (type u32 x write))
  ;; each half its own payload: no write to a payload a send before may still read
  (let ((ta (be-temp-4)) (tb (be-temp-4)) (bti (grv-imm-of x)))
    (declare (type u32 ta tb bti))
    (dotimes (h 2)
      (let ((t0 (if (= h 0) ta tb)))
       (declare (type u32 t0))
      (be-half-mov t0 (grv-arg-of x 1) h)
      (be-half-mov (+ t0 8) (grv-arg-of x 2) h)
      (if (= write 1)
          (progn (be-half-mov (+ t0 16) (grv-arg-of x 3) h)
                 (be-send8 (isa.i915::eu-opnd isa.i915::+eu-arf+ 0 0 (isa.i915::eu-type "ud") 0 0 0) t0
                           (be-typed-desc 1 h bti) h))
          (be-send8 (be-send-dst (+ (aref *be-reg* x) (* 8 h))) t0 (be-typed-desc 0 h bti) h))))
    (dotimes (k 2) (be-temp-free (+ ta (* 16 k)) 1) (be-temp-free (+ tb (* 16 k)) 1)))
  nil)

(defun be-lane-ids (x)
  "X := the lanes' ids 0 .. 15 (r127 the words' scratch)"
  (declare (type u32 x))
  (let ((uw (isa.i915::eu-type "uw")) (we (isa.i915::eu-ctl 0 0 1 0 0 0 0)) (h1 (isa.i915::eu-stride 1)))
    (declare (type u32 uw we h1))
    (be-emit (isa.i915::eu-op "mov") 3 we (isa.i915::eu-opnd isa.i915::+eu-grf+ 127 0 uw 0 0 h1)
             (isa.i915::eu-imm (isa.i915::eu-type "v" t) #x76543210) 0)
    (be-emit (isa.i915::eu-op "add") 3 we (isa.i915::eu-opnd isa.i915::+eu-grf+ 127 16 uw 0 0 h1)
             (isa.i915::eu-opnd isa.i915::+eu-grf+ 127 0 uw (isa.i915::eu-stride 8) (isa.i915::eu-width 8) h1)
             (isa.i915::eu-imm (isa.i915::eu-type "uw" t) 8))
    (be-emit (isa.i915::eu-op "mov") 4 we (be-dst x 0)
             (isa.i915::eu-opnd isa.i915::+eu-grf+ 127 0 uw (isa.i915::eu-stride 16) (isa.i915::eu-width 16) h1) 0))
  nil)

;;; ---- the walk

(defun be-branch (op jip uip)
  "a branch instruction at *BE-PC* -> its index (patched later by BE-PATCH)"
  (declare (type u32 op) (type s32 jip uip))
  (let ((k *be-pc*))
    (declare (type u32 k))
    (when (= *be-mode* 1)
      (if (>= *be-pc* +be-max-instr+)
          (be-refuse 3)
          (isa.i915::eu-branch k op 4 (isa.i915::eu-ctl (if (or (= op (isa.i915::eu-op "if")) (= op (isa.i915::eu-op "while"))) 1 0)
                                                         0 0 0 0 0 0)
                               jip uip)))
    (setq *be-pc* (+ *be-pc* 1))
    (be-flag-lost)
    k))

(defun be-patch (k op jip uip)
  "branch K rewritten with its offsets (instructions from K)"
  (declare (type u32 k op) (type s32 jip uip))
  (when (and (= *be-mode* 1) (< k +be-max-instr+))
    (isa.i915::eu-branch k op 4 (isa.i915::eu-ctl (if (= op (isa.i915::eu-op "if")) 1 0) 0 0 0 0 0 0)
                         (* 16 jip) (* 16 uip)))
  nil)

(defun be-region (r first end)
  "the live nodes of region R among FIRST .. END - 1, in order"
  (declare (type u32 r first end))
  (let ((x first))
    (declare (type u32 x))
    (loop
      (when (>= x end) (return))
      (when (and (= (aref *grv-region* x) r) (grv-live-p x) (= (aref *grv-p-absorbed* x) 0))
        (be-node x))
      (setq x (+ x 1))))
  nil)

(defun be-arm (r)
  (declare (type u32 r))
  (be-region r (aref *grv-rg-first* r) (aref *grv-rg-end* r)))

(defun be-outs-write (g r)
  "γ G's outputs := region R's results"
  (declare (type u32 g r))
  (dotimes (k (aref *grv-rg-nres* r))
    (let ((res (grv-result r k)) (o (grv-p-out g k)))
      (declare (type u32 res o))
      (when (and (/= (aref *grv-type* res) +grv-state+) (= (grv-p-own-out-p g o) 1))
        (be-use res)
        (be-mov-to (aref *be-reg* o) (if (= (aref *be-class* o) +be-vector+) 1 0) res 0))))
  nil)

(defun be-gamma (g)
  (declare (type u32 g))
  (let* ((then (logand (aref *grv-imm* g) #xFFFF)) (else (logand (ash (aref *grv-imm* g) -16) #xFFFF))
         (p (grv-arg-of g 0)) (nv (aref *grv-rg-nres* then)) (sel (grv-p-gamma-sel-p g 6)))
    (declare (type u32 then else p nv sel))
    (be-use p)
    (if (= sel 1)
        (progn
          (be-arm then)
          (be-arm else)
          (setq *be-p* (+ *be-p* 1))
          ;; the predicate read at the sels, after the arms: its register lives through them
          (be-use p)
          (dotimes (k nv)
            (let* ((a (grv-result then k)) (b (grv-result else k)) (o (grv-p-out g k)))
              (declare (type u32 a b o))
              ;; a state (both arms pass it on: GRV-P-GAMMA-SEL-P) is no register
              (when (and (/= (aref *grv-type* a) +grv-state+) (= (grv-p-own-out-p g o) 1))
                (be-use a)
                (be-use b)
                (be-def o)
                (let ((vec (if (= (aref *be-class* o) +be-vector+) 1 0)))
                  (declare (type u32 vec))
                  ;; an immediate only as the second source: the first's in a register
                  (if (= (be-imm-ref-p a) 1)
                      (let ((t0 (be-temp 0)))
                        (declare (type u32 t0))
                        (be-mov-to t0 0 a 0)
                        (be-flag-for p vec)
                        (be-emit (isa.i915::eu-op "sel") (be-exec vec) (be-ctl vec 1 0) (be-dst o 0)
                                 (be-scalar-src t0 0) (be-src b 0))
                        (be-temp-free t0 0))
                      (progn
                        (be-flag-for p vec)
                        (be-emit (isa.i915::eu-op "sel") (be-exec vec) (be-ctl vec 1 0) (be-dst o 0) (be-src a 0)
                                 (be-src b 0)))))))))
        (let ((if-k 0) (else-k 0) (end-k 0))
          (declare (type u32 if-k else-k end-k))
          ;; the outputs' registers from here to their last use
          (dotimes (k nv)
            (let ((o (grv-p-out g k)))
              (declare (type u32 o))
              (when (and (/= (aref *grv-type* (grv-result then k)) +grv-state+) (= (grv-p-own-out-p g o) 1))
                (be-def o))))
          (be-flag-for p 1)
          (setq if-k (be-branch (isa.i915::eu-op "if") 0 0))
          (setq *be-p* (+ *be-p* 1))
          (be-arm then)
          (setq *be-p* (+ *be-p* 1))
          (be-outs-write g then)
          ;; a flag an arm sets is set in the arm's channels only: not the other arm's, nor after the γ
          (unless (= *be-flag* (aref *grv-p-alias* p)) (be-flag-lost))
          (setq else-k (be-branch (isa.i915::eu-op "else") 0 0))
          (setq *be-p* (+ *be-p* 1))
          (be-arm else)
          (setq *be-p* (+ *be-p* 1))
          (be-outs-write g else)
          ;; an output read nowhere after still has its register to here: the arms write it
          (dotimes (k nv)
            (let ((o (grv-p-out g k)))
              (declare (type u32 o))
              (when (and (/= (aref *grv-type* (grv-result then k)) +grv-state+) (= (grv-p-own-out-p g o) 1))
                (be-use o))))
          (unless (= *be-flag* (aref *grv-p-alias* p)) (be-flag-lost))
          (setq end-k (be-branch (isa.i915::eu-op "endif") 16 0))
          (be-patch if-k (isa.i915::eu-op "if") (+ (- else-k if-k) 1) (- end-k if-k))
          (be-patch else-k (isa.i915::eu-op "else") (- end-k else-k) (- end-k else-k))
          (be-patch end-k (isa.i915::eu-op "endif") 1 0))))
  nil)

(defun be-theta (th)
  (declare (type u32 th))
  (let* ((r (wrap 32 (aref *grv-imm* th))) (n (aref *grv-nargs* th)) (start 0) (top 0))
    (declare (type u32 r n start top))
    (setq *be-p* (+ *be-p* 1) start *be-p*)
    ;; each value's register, its initial value in it
    (dotimes (k n)
      (when (= (grv-p-theta-carry-p th k) 1)
        (let ((init (grv-arg-of th k)) (o (grv-p-out th k)))
          (declare (type u32 init o))
          (be-use init)
          (be-def o)
          (be-mov-to (aref *be-reg* o) (if (= (aref *be-class* o) +be-vector+) 1 0) init 0))))
    (be-flag-lost)
    (setq top *be-pc*)
    (setq *be-p* (+ *be-p* 1))
    (be-arm r)
    (setq *be-p* (+ *be-p* 1))
    (let ((p (grv-result r n)) (pred-clob (grv-p-theta-pred-clobbered-p th)) (tmps *be-tmps*))
      (declare (type u32 p pred-clob) (type (simple-array (unsigned-byte 32) (64)) tmps))
      ;; when the continue predicate aliases a carried output that the back-edge overwrites,
      ;; snapshot it into f0.0 before any carried register is written (the movs leave f0.0 alone)
      (be-use p)
      (when (= pred-clob 1) (be-flag-for p 1))
      ;; the next values: any aliasing another carried output first copied (they are read before any is written)
      (dotimes (k 64) (setf (aref tmps k) +grv-none+))
      (dotimes (k (min n 64))
        (when (= (grv-p-theta-carry-p th k) 1)
          (let ((nx (grv-result r k)))
            (declare (type u32 nx))
            (be-use nx)
            (when (and (= *be-mode* 1) (= (grv-p-theta-move-kind th k) 2))
              (let ((t0 (be-temp 1)))
                (declare (type u32 t0))
                (be-mov-to t0 1 nx 0)
                (setf (aref tmps k) t0))))))
      (dotimes (k (min n 64))
        (let ((mk (grv-p-theta-move-kind th k)))
          (declare (type u32 mk))
          (when (/= mk 0)
            (let* ((nx (grv-result r k)) (o (grv-p-out th k))
                   (vec (if (= (aref *be-class* o) +be-vector+) 1 0)))
              (declare (type u32 nx o vec))
              (if (/= (aref tmps k) +grv-none+)
                  (progn (be-emit (isa.i915::eu-op "mov") (be-exec vec) (be-ctl vec 0 0) (be-dst o 0)
                                  (if (= vec 1)
                                      (isa.i915::eu-opnd isa.i915::+eu-grf+ (ash (aref tmps k) -3) 0 (isa.i915::eu-type "ud")
                                                         (isa.i915::eu-stride 8) (isa.i915::eu-width 8) (isa.i915::eu-stride 1))
                                      (be-scalar-src (aref tmps k) 0))
                                  0)
                         (be-temp-free (aref tmps k) 1))
                  (be-mov-to (aref *be-reg* o) vec nx 0))))))
      (when (> n 64) (be-refuse 5))
      ;; while the predicate holds in some channel
      (when (= pred-clob 0) (be-flag-for p 1))
      (be-branch (isa.i915::eu-op "while") (* 16 (- top *be-pc*)) 0)
      ;; set in the last pass's channels only
      (be-flag-lost))
    ;; what lives across the loop, read in it, lives to its end
    (when (= *be-mode* 0) (grv-p-theta-extend th start *be-p*)))
  nil)

(defun be-node (x)
  "node X written (or numbered)"
  (declare (type u32 x))
  (let ((k (aref *grv-kind* x)))
    (declare (type u32 k))
    (setq *be-p* (+ *be-p* 1))
    ;; a join orders by node order alone: the loads it takes are written before it, the store after it
    (cond ((or (= (aref *grv-type* x) +grv-u64+) (= (aref *grv-kind-wide* k) 1))
           (when (= *be-why* 0) (setq *grvi915-why-kind* k))
           (be-refuse 1))
          ((or (= k (be-k "const")) (= k (be-k "param")) (= k (be-k "group-id")) (= k (be-k "state0"))
               (= k (be-k "out")) (= k (be-k "arg")) (= k (be-k "join")))
           nil)
          ((= k (be-k "local-id")) (be-def x) (be-lane-ids x))
          ((= k (be-k "load")) (be-use (grv-arg-of x 1)) (be-def x) (be-load x))
          ((= k (be-k "store")) (be-use (grv-arg-of x 1)) (be-use (grv-arg-of x 2)) (be-store x))
          ((= k (be-k "image-load")) (be-use (grv-arg-of x 1)) (be-use (grv-arg-of x 2)) (be-def x) (be-image x 0))
          ((= k (be-k "image-store"))
           (be-use (grv-arg-of x 1)) (be-use (grv-arg-of x 2)) (be-use (grv-arg-of x 3)) (be-image x 1))
          ((= k (be-k "gamma")) (be-gamma x))
          ((= k (be-k "theta")) (be-theta x))
          ((= k (be-k "barrier")) (be-barrier))
          ((= (grv-p-atomic-kind-p k) 1)
           (let ((n (- (aref *grv-nargs* x) 2)))
             (declare (type u32 n))
             (be-use (grv-arg-of x n))
             (be-use (grv-arg-of x (+ n 1)))
             (be-def x)
             (be-atomic x)))
          (t
           (grv-p-uses-of x grvi915-fuse-inner grvi915-fuse-leaf be-use)
           (be-def x)
           (when (= *be-mode* 1)
             (let ((f (aref *grv-p-fuse* x)))
               (declare (type u32 f))
               (if (and (/= f 0) (= (aref *grv-p-absorbed* (grvi915-fuse-inner x f)) 1))
                   (grvi915-fuse-emit x f)
                   (when (= (grvi915-emit-kind x) 0) (when (= *be-why* 0) (setq *grvi915-why-kind* (aref *grv-kind* x))) (be-refuse 1))))))))
  nil)

(defun be-walk (mode)
  (setq *be-mode* mode *be-p* 0 *be-pc* 0 *be-nact* 0 *be-flag* +grv-none+ *be-flag-wide* 0)
  (dotimes (s 1024) (setf (aref *be-slot* s) (if (or (< s 16) (>= s (* 8 126))) 1 0)))
  ;; a float kernel: cr0.0 first (Mesa's SHADER_OPCODE_FLOAT_CONTROL_MODE)
  (when (and (= mode 1) (= *be-float* 1))
    (isa.i915::eu-cr0-or *be-pc* +be-cr0-float+ 1)
    (setq *be-pc* (+ *be-pc* 1)))
  (be-region 0 0 *grv-n*)
  nil)

(defun grvi915-compile ()
  "the graph (its roots given) as a SIMD16 kernel in *EU-CODE* -> its instructions, or 0 (*GRVI915-WHY*)"
  (setq *be-why* 0 *be-float* 0)
  (grv-dead)
  (dotimes (x *grv-n*) (when (= (aref *grv-kind-float* (aref *grv-kind* x)) 1) (setq *be-float* 1)))
  (when (= (grv-p-outs 1 0 1) 1) (be-refuse 4))
  (when (/= *be-why* 0) (setq *grvi915-why* *be-why*) (return-from grvi915-compile 0))
  (grv-uniform)
  (grv-p-fuse grvi915-fuse-match grvi915-fuse-inner)
  (be-classes)
  (grv-p-liveness-reset)
  (be-walk 0)
  (be-walk 1)
  ;; the end of the thread: r0 to r127, to the thread spawner
  (be-emit (isa.i915::eu-op "mov") 3 (isa.i915::eu-ctl 0 0 1 0 0 0 0)
           (isa.i915::eu-opnd isa.i915::+eu-grf+ 127 0 (isa.i915::eu-type "ud") 0 0 (isa.i915::eu-stride 1))
           (isa.i915::eu-opnd isa.i915::+eu-grf+ 0 0 (isa.i915::eu-type "ud") (isa.i915::eu-stride 8)
                              (isa.i915::eu-width 8) (isa.i915::eu-stride 1))
           0)
  (be-send (isa.i915::eu-opnd isa.i915::+eu-arf+ 0 0 (isa.i915::eu-type "ud") 0 0 0) (* 8 127) #x02000010 1)
  (setq *grvi915-why* *be-why*)
  (if (= *be-why* 0) *be-pc* 0))
