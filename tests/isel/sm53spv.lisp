;;;; sm53spv.lisp - SM53's integer instructions on SPIR-V's scalar tiles (isel_sm53spv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SM53's integer instructions on SPIR-V's scalar tiles through the generic
;;;; front (src/isel/front.lisp, the :spv-scalar host of src/isel/spv.lisp):
;;;; ctil solves each plan from the two descriptions, with no pair code (step
;;;; 9's rule). Each plan is checked on samples and each write proved by SAT;
;;;; the instructions with no plan are counted by their reason.
(in-package :isel)

(defparameter *isa* 'isa.nvsass::sm53)
(defparameter *host* (isel-host :spv-scalar))

;; 1. The scalar tiles: the vector tiles' operations on one lane.
(let ((tiles (spv-scalar-int-tiles)) (*print-pretty* nil))
  (format t "scalar tiles: ~D (~D on uint, ~D to bool)~%" (length tiles)
          (count :u32 tiles :key (lambda (x) (getf x :rkind)))
          (count :bool tiles :key (lambda (x) (getf x :rkind))))
  (dolist (op '("OpIAdd" "OpShiftRightArithmetic" "OpSLessThan" "OpSelect" "OpLogicalNotEqual"))
    (let ((x (find op tiles :key (lambda (x) (getf x :op)) :test #'equal)))
      (format t "~A ~(~S~) ~(~S~): ~S~%" op (getf x :rkind) (getf x :okinds) (getf x :body)))))

;; 1b. The storage-buffer window's word load and store, from the DEFSPVs of
;;     OpShiftRightLogical, OpAccessChain, OpLoad and OpStore (isa/spirv/mem.lisp).
(let ((*print-pretty* nil))
  (dolist (x (spv-window-tiles))
    (format t "window ~A ~(~S~): ~S~%  from ~S~%" (car (last (getf x :op))) (getf x :rkind)
            (getf x :body) (getf x :spec)))
  ;; the operands as registers for the prover
  (destructuring-bind (load store) (sublis '((addr . (:reg a)) (value . (:reg b))) (spv-window-tiles))
    (format t "the load's body is its composed meaning: ~(~A~)~%"
            (car (prove-same (getf load :spec) (getf load :body))))
    (format t "the store's: ~(~A~)~%" (car (prove-store-same (getf store :spec) (getf store :body))))
    (format t "a load at the byte address, not its word (false): ~(~A~)~%"
            (car (prove-same (getf load :spec) '(le-mem 32 (wrap 32 (:reg a))))))))

;; 2. The plans of every integer encoding, and of LDG and STG through the window:
;;    8 samples each, then each write proved.
(defparameter *names*
  '(isa.nvsass::iadd-r isa.nvsass::iadd-c isa.nvsass::iadd-i isa.nvsass::iadd32i
    isa.nvsass::iadd3-r isa.nvsass::iadd3-c isa.nvsass::iadd3-i
    isa.nvsass::lop-r isa.nvsass::lop-c isa.nvsass::lop-i isa.nvsass::lop32i
    isa.nvsass::lop3-r isa.nvsass::lop3-c isa.nvsass::lop3-i
    isa.nvsass::mov-r isa.nvsass::mov-c isa.nvsass::mov-i isa.nvsass::mov32i
    isa.nvsass::sel-r isa.nvsass::sel-c isa.nvsass::sel-i
    isa.nvsass::isetp-r isa.nvsass::isetp-c isa.nvsass::isetp-i isa.nvsass::iset-r isa.nvsass::iset-c isa.nvsass::iset-i
    isa.nvsass::imnmx-r isa.nvsass::imnmx-c isa.nvsass::imnmx-i
    isa.nvsass::shl-r isa.nvsass::shl-c isa.nvsass::shl-i isa.nvsass::shr-r isa.nvsass::shr-c isa.nvsass::shr-i
    isa.nvsass::bfe-r isa.nvsass::bfe-c isa.nvsass::bfe-i
    isa.nvsass::bfi-r isa.nvsass::bfi-rc isa.nvsass::bfi-cr isa.nvsass::bfi-i
    isa.nvsass::iscadd-r isa.nvsass::iscadd-c isa.nvsass::iscadd-i isa.nvsass::iscadd32i
    isa.nvsass::popc-r isa.nvsass::popc-c isa.nvsass::popc-i isa.nvsass::flo-r isa.nvsass::flo-c isa.nvsass::flo-i
    isa.nvsass::imul-r isa.nvsass::imul-c isa.nvsass::imul-i isa.nvsass::imul32i
    isa.nvsass::imad-r isa.nvsass::imad-rc isa.nvsass::imad-cr isa.nvsass::imad-i isa.nvsass::imad32i
    isa.nvsass::xmad-r isa.nvsass::xmad-rc isa.nvsass::xmad-cr isa.nvsass::xmad-i
    isa.nvsass::lea-lr isa.nvsass::lea-lc isa.nvsass::lea-li isa.nvsass::lea-hr isa.nvsass::lea-hc
    isa.nvsass::shf-lr isa.nvsass::shf-li isa.nvsass::shf-rr isa.nvsass::shf-ri
    isa.nvsass::prmt-r isa.nvsass::prmt-rc isa.nvsass::prmt-cr isa.nvsass::prmt-i
    isa.nvsass::icmp-r isa.nvsass::icmp-rc isa.nvsass::icmp-cr isa.nvsass::icmp-i
    isa.nvsass::i2i-r isa.nvsass::i2i-c isa.nvsass::i2i-i
    isa.nvsass::pset isa.nvsass::psetp isa.nvsass::cset isa.nvsass::csetp
    isa.nvsass::p2r-r isa.nvsass::p2r-c isa.nvsass::p2r-i isa.nvsass::r2p-r isa.nvsass::r2p-c isa.nvsass::r2p-i
    isa.nvsass::ldg isa.nvsass::stg))

(defparameter *tilings* (guest-search *isa* *host* :names *names* :combine isa.nvsass::*sm53-modifier-sets*))

(with-isel-host (*host*)
  (let ((*print-pretty* nil) (*prove-isa* *isa*))
    (dolist (x *tilings*)
      (dolist (v (cdr x))
        (destructuring-bind (cost guards writes assume) v
          (declare (ignore assume))
          (format t "~(~A~) [~D]" (first x) cost)
          (loop for w in writes for steps in (writes-ssa writes #'write-kind)
                do (format t " ~S: ~D steps" (car w) (length steps)))
          (when guards (format t " when ~D guards" (length guards)))
          (multiple-value-bind (ok n) (verify-guest-variant *isa* *host* (first x) v 8)
            (format t " verified ~D/~D" ok n))
          (terpri))))))
;; each proof's status; an unsupported one's reason to its colon (the rest
;; can hold a gensym, which changes from build to build)
(let ((rows (prove-guest-tilings *isa* *host* *tilings*)) (counts nil))
  (dolist (row rows)
    (destructuring-bind (name r us) row
      (declare (ignore us))
      (let ((why (and (eq (car r) :unsupported) (stringp (second r))
                      (subseq (second r) 0 (or (position #\: (second r)) (length (second r)))))))
        (format t "~(~A~): ~(~A~)~@[ (~A)~]~%" name (car r) why)
        (incf (getf counts (car r) 0)))))
  (format t "sm53 on spv: ~D coverings~{, ~(~A~) ~D~}~%" (length rows) counts))

;; 3. The report: the encodings with a plan, and the others by their reason.
;;    The front refuses an instruction whose effects it cannot read (FAIL),
;;    the cover one whose writes no tiles give (NO COVER); a variant a body
;;    refuses (RAISE :NOT-DESCRIBED) has its own plan, the write of EXC.
(let ((front (guest-front *isa* *host* :combine isa.nvsass::*sm53-modifier-sets*)) (rows nil))
  (dolist (x *tilings*)
    (let* ((insn (find-insn *isa* (car x)))
           (variants (funcall front insn))
           ;; COVERED: a plan writes a register; NO-WRITE: only plans that write nothing (RZ)
           (reason (cond ((some #'third (cdr x)) :covered)
                         ((cdr x) :no-write)
                         ((null variants) :front-fails)
                         (t :no-cover))))
      (push (cons reason (car x)) rows)))
  (dolist (r '(:covered :no-write :front-fails :no-cover))
    (let ((names (mapcar #'cdr (remove r rows :key #'car :test-not #'eq))))
      (format t "~(~A~): ~D~{ ~(~A~)~}~%" r (length names) (sort (copy-list names) #'string<)))))

;; 4. Mutants: one encoding's plan (its first that writes) against another's
;;    meaning must be refuted.
(dolist (m '((isa.nvsass::shf-li . isa.nvsass::shf-ri) (isa.nvsass::popc-r . isa.nvsass::flo-r)))
  (let ((v (find-if #'third (cdr (assoc (car m) *tilings*)))))
    (format t "~(~A~)'s plan as ~(~A~): ~(~A~)~%" (car m) (cdr m)
            (if v (car (prove-guest-variant *isa* *host* (cdr m) v)) :no-plan))))

;; 5. The float instructions (step 9e) on the scalar float tiles, under each
;;    float host: mle's policy (:exact) with denormals preserved and flushed,
;;    hle's (:any-nan). Each plan checked on samples and each write proved;
;;    a directed sum of singles is spelled as Fast2Sum's step (*PROVE-FDIR32*,
;;    src/isel/fexact.lisp's argument), as the plan gives it. Then the
;;    encodings with no plan, by host. MUFU has no plan under :exact (no
;;    SPIR-V bound is as tight as its own), FFMA and DFMA none under :exact
;;    with no OpFmaKHR (step 9's Q3), while F64 arithmetic/min-max/compares
;;    lower via PackDouble2x32/UnpackDouble2x32.
(defparameter *float-names*
  '(isa.nvsass::fadd-r isa.nvsass::fadd-c isa.nvsass::fadd-i isa.nvsass::fadd32i
    isa.nvsass::fmul-r isa.nvsass::fmul32i isa.nvsass::ffma-r isa.nvsass::fmnmx-r
    isa.nvsass::fsetp-r isa.nvsass::fset-r isa.nvsass::fcmp-r isa.nvsass::rro-r isa.nvsass::fchk-r
    isa.nvsass::mufu isa.nvsass::dadd-r))

(dolist (h '(:spv-float :spv-float-flush :spv-float-any))
  (let* ((host (isel-host h))
         (tilings (guest-search *isa* host :names *float-names* :combine isa.nvsass::*sm53-modifier-sets*))
         (*prove-fdir32* t))
    (format t "== ~(~S~)~%" h)
    (with-isel-host (host)
      (let ((*print-pretty* nil) (*prove-isa* *isa*))
        (dolist (x tilings)
          (let ((ok 0) (n 0))
            (dolist (v (cdr x))
              (multiple-value-bind (o m) (verify-guest-variant *isa* host (first x) v 8)
                (incf ok o) (incf n m)))
            (format t "~(~A~): ~D plans, verified ~D/~D~%" (first x) (length (cdr x)) ok n)))))
    ;; the plans proved, those the prover cannot read, and the others (unknown, or refuted:
    ;; under :any-nan by the relaxation, a NaN's payload or MUFU's approximation; an hle build's
    ;; sampled inputs refute some an lle build leaves unknown, so the two are one count)
    (let ((proved 0) (unsupported 0) (other 0))
      (dolist (row (prove-guest-tilings *isa* host tilings))
        (case (car (second row))
          (:proved (incf proved))
          (:unsupported (incf unsupported))
          (t (incf other))))
      (format t "~(~S~) proofs: proved ~D, unsupported ~D, not proved ~D~%" h proved unsupported other))
    (format t "~(~S~) no plan:~{ ~(~A~)~}~%" h
            (sort (mapcar #'car (remove-if (lambda (x) (some #'third (cdr x))) tilings)) #'string<))))

;; 6. Mutants. RRO's plan with no modifier (the identity) taken for |b|
;;    must be refuted. FADD's plan with its RM branch taken for RP must not
;;    be proved: the prover's floats are free values, so only an hle build's
;;    sampled inputs refute it, and an lle build's proof is unknown.
(let* ((host (isel-host :spv-float))
       (tilings (guest-search *isa* host :names '(isa.nvsass::fadd-r isa.nvsass::rro-r)))
       (*prove-fdir32* t))
  (with-isel-host (host)
    (let* ((*prove-isa* *isa*)
           ;; each the first plan that writes: no modifier set
           (add (find-if #'third (cdr (assoc 'isa.nvsass::fadd-r tilings))))
           (swapped (list* (first add) (second add)
                           (subst '(eql isa.nvsass::rnd '2) '(eql isa.nvsass::rnd '1) (third add) :test #'equal)
                           (cdddr add)))
           (rro (find-if #'third (cdr (assoc 'isa.nvsass::rro-r tilings))))
           ;; its field tests and its seed (the fields' values a sample starts from)
           (rro-abs (list (first rro)
                          (subst '(= isa.nvsass::abs-b 1) '(= isa.nvsass::abs-b 0) (second rro) :test #'equal)
                          (third rro)
                          (subst '(isa.nvsass::abs-b . 1) '(isa.nvsass::abs-b . 0) (fourth rro) :test #'equal))))
      (format t "fadd-r's plan: ~(~A~)~%" (car (prove-guest-variant *isa* host 'isa.nvsass::fadd-r add)))
      (format t "fadd-r's plan with rm for rp: ~A~%"
              (if (eq (car (prove-guest-variant *isa* host 'isa.nvsass::fadd-r swapped)) :proved) "proved" "not proved"))
      (format t "rro-r's plan: ~(~A~)~%" (car (prove-guest-variant *isa* host 'isa.nvsass::rro-r rro)))
      (format t "rro-r's plan for |b|: ~(~A~)~%" (car (prove-guest-variant *isa* host 'isa.nvsass::rro-r rro-abs))))))

;; 7. LDC at an index read at run time (Ra not RZ): the scalar host with the
;;    tile of the declared constant banks (gpuxl.lisp, (:array A): its body
;;    the guest's own (aref A i)), as the run-time translator searches it.
;;    Each variant checked on samples and each write proved; the 14-bit wrap
;;    of the word stays in the plan, under the tile's index, which the
;;    integer tiles cover through GPU-SCALAR-INDEX-ALTERNATIVES (a wrap as
;;    a mask, a shift by a constant, a bounded sum or product). Then the
;;    prover's reading of a word at an unknown index: the tile's body against
;;    the guest's word at the same index (proved), at the index wrapped to
;;    14 bits (refuted) and at the next word (refuted).
(let* ((arrays '((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 18)))
       (host (gpuxl-array-host *host* arrays #'spvxl-array-cost))
       (tilings (guest-search *isa* host :names '(isa.nvsass::ldc))))
  (format t "array tiles:~{ ~(~S~)~}~%" (mapcar (lambda (x) (getf x :op)) (gpuxl-array-tiles arrays)))
  (with-isel-host (host)
    (let ((*print-pretty* nil) (*prove-isa* *isa*))
      (dolist (x tilings)
        (dolist (v (cdr x))
          (destructuring-bind (cost guards writes assume) v
            (declare (ignore guards assume))
            (format t "~(~A~) [~D] ~:[static index~;the array's tile~]" (first x) cost
                    (mentions-p writes '(:array)))
            (multiple-value-bind (ok n) (verify-guest-variant *isa* host (first x) v 8)
              (format t " verified ~D/~D" ok n))
            (terpri))))))
  ;; a refutation names its RD: at 254 the pair's second word goes to RZ, which the front's write keeps and
  ;; the guest's drops (so does the translator, NAME-GPR-STORE)
  (dolist (row (prove-guest-tilings *isa* host tilings))
    (let ((r (second row)))
      (format t "~(~A~): ~(~A~)~@[ at rd ~D~]~%" (first row) (car r)
              (and (eq (car r) :refuted) (consp (second r)) (cdr (assoc 'isa.nvsass::rd (second r)))))))
  (let ((a 'isa.nvsass::*sm53-cb*))
    (format t "the tile's word at an unknown index: ~(~A~)~%"
            (car (prove-same `(aref ,a (wrap 32 (:reg a))) `(aref ,a (:reg a)))))
    (format t "at the index wrapped to 14 bits (false): ~(~A~)~%"
            (car (prove-same `(aref ,a (wrap 32 (:reg a))) `(aref ,a (wrap 14 (:reg a))))))
    (format t "at the next word (false): ~(~A~)~%"
            (car (prove-same `(aref ,a (wrap 32 (:reg a))) `(aref ,a (wrap 32 (+ (:reg a) 1))))))))

;; 8. Modifiers together (GUEST-FRONT's COMBINE): field sets a Switch game's programs use that a variant
;;    for one modifier at a time leaves with no plan (their first refusals in a corpus of 8248 programs).
;;    For each, the variants whose assumptions hold every one of its fields, searched with COMBINE 1 and
;;    with the sets SM53's translators plan together (*SM53-MODIFIER-SETS*), and the one of the sets checked
;;    on samples and proved. RD2 255 is RZ. For F2F (src-fmt, dst-fmt free), RND's 4-step mod-4 period
;;    locks random draws onto F16 dst-fmt 1, so verification pins F32 -> F32 (2, 2) on a covered plan.
(dolist (c '((:spv-float-fma isa.nvsass::ffma-rc ((isa.nvsass::neg-b . 1) (isa.nvsass::sat . 1)))
             (:spv-float-fma isa.nvsass::ffma-rc ((isa.nvsass::neg-c . 1) (isa.nvsass::sat . 1)))
             (:spv-float-fma isa.nvsass::ffma-r ((isa.nvsass::neg-b . 1) (isa.nvsass::sat . 1)))
             (:spv-float isa.nvsass::fadd-r ((isa.nvsass::neg-b . 1) (isa.nvsass::ftz . 1)))
             (:spv-float-flush isa.nvsass::fadd-r ((isa.nvsass::neg-b . 1) (isa.nvsass::ftz . 1)))
             (:spv-float isa.nvsass::f2f-r ((isa.nvsass::ftz . 1) (isa.nvsass::int-rnd . 1))
                         ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2)))
             (:spv-float-flush isa.nvsass::f2f-r ((isa.nvsass::ftz . 1) (isa.nvsass::int-rnd . 1))
                               ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2)))
             (:spv-float isa.nvsass::f2f-c ((isa.nvsass::ftz . 1) (isa.nvsass::int-rnd . 1))
                         ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2)))
             (:spv-float-flush isa.nvsass::f2f-c ((isa.nvsass::ftz . 1) (isa.nvsass::int-rnd . 1))
                               ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2)))
             (:spv-float-flush isa.nvsass::fsetp-r ((isa.nvsass::ftz . 1) (isa.nvsass::neg-b . 1)))
             (:spv-float isa.nvsass::f2i-r ((isa.nvsass::abs-b . 1) (isa.nvsass::signed . 1))
                         ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2) (isa.nvsass::rnd . 0)))
             (:spv-float-flush isa.nvsass::f2i-r ((isa.nvsass::ftz . 1) (isa.nvsass::signed . 1))
                               ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2) (isa.nvsass::rnd . 0)))
             (:spv-float-flush isa.nvsass::f2i-r ((isa.nvsass::ftz . 1) (isa.nvsass::neg-b . 1) (isa.nvsass::signed . 1))
                               ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2) (isa.nvsass::rnd . 0)))
             (:spv-float-flush isa.nvsass::f2i-c ((isa.nvsass::ftz . 1) (isa.nvsass::signed . 1))
                               ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2) (isa.nvsass::rnd . 0)))
             (:spv-float isa.nvsass::i2f-r ((isa.nvsass::signed . 1))
                         ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2) (isa.nvsass::rnd . 0)))
             (:spv-float isa.nvsass::i2f-r ((isa.nvsass::neg-b . 1) (isa.nvsass::signed . 1))
                         ((isa.nvsass::src-fmt . 0) (isa.nvsass::dst-fmt . 2) (isa.nvsass::rnd . 0)))
             (:spv-float isa.nvsass::i2f-r ((isa.nvsass::neg-b . 1) (isa.nvsass::signed . 0))
                         ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2) (isa.nvsass::rnd . 0)))
             (:spv-float isa.nvsass::i2f-c ((isa.nvsass::signed . 1))
                         ((isa.nvsass::src-fmt . 1) (isa.nvsass::dst-fmt . 2) (isa.nvsass::rnd . 0)))
             (:spv-float isa.nvsass::i2f-i ((isa.nvsass::neg-b . 1) (isa.nvsass::signed . 1))
                         ((isa.nvsass::src-fmt . 2) (isa.nvsass::dst-fmt . 2) (isa.nvsass::rnd . 0)))
             (:spv-float isa.nvsass::texs ((isa.nvsass::fp32 . 1) (isa.nvsass::rd2 . 255)))))
  (destructuring-bind (h name fields &optional pin) c
    (let* ((host (isel-host h))
           (*prove-fdir32* t)
           (matching (lambda (combine)
                       (remove-if-not (lambda (v)
                                        (every (lambda (f) (equal (assoc (car f) (fourth v)) f)) fields))
                                      (cdr (assoc name (guest-search *isa* host :names (list name)
                                                                                :combine combine))))))
           (one (funcall matching 1))
           (two (funcall matching isa.nvsass::*sm53-modifier-sets*)))
      (with-isel-host (host)
        (let ((*print-pretty* nil) (*prove-isa* *isa*))
          (format t "~(~A~)~{ ~(~A~)=~D~} on ~(~S~): combine 1 ~D variants, the sets ~D~{; ~A~}~%"
                  name (loop for f in fields append (list (car f) (cdr f))) h (length one) (length two)
                  (mapcar (lambda (v)
                            (let ((vv (if (and pin (some #'cdr (third v)))
                                          (list (first v) (second v) (third v) (append (fourth v) pin))
                                          v)))
                              (multiple-value-bind (ok n) (verify-guest-variant *isa* host name vv 8)
                                (format nil "verified ~D/~D, ~(~A~)" ok n
                                        (car (prove-guest-variant *isa* host name v))))))
                          two)))))))
