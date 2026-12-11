;;;; sm53dxil.lisp - SM53's instructions on the DXIL host's scalar/float tiles (isel_sm53dxil).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers SM53 integer, float and conversion instructions
;;;; against :dxil-gpu, :dxil-float and :dxil-float-any (src/isel/dxil.lisp)
;;;; through the generic front (src/isel/front.lisp) and shared GPU host view
;;;; (src/isel/host-gpu.lisp). Each plan is checked on random samples and
;;;; proved by SAT; mutants and unsupported forms are checked as on SPIR-V
;;;; and RDNA.
(in-package :isel)

(defparameter *isa* 'isa.sm53::sm53)
(defparameter *host* (isel-host :dxil-gpu))

;; 1. The scalar DXIL tiles and the shared host-gpu view.
(let ((tiles (dxil-gpu-int-tiles)) (*print-pretty* nil))
  (format t "dxil gpu int tiles: ~D (~D to a u32, ~D to a bool)~%" (length tiles)
          (count :u32 tiles :key (lambda (x) (getf x :rkind)))
          (count :bool tiles :key (lambda (x) (getf x :rkind)))))

(format t "guest view shared with host-gpu:~{ ~(~A~)~}~%"
        (list (if (eq (host-entry *host* :leaf-p) #'gpu-scalar-leaf-p) :leaf-p
                  (error ":dxil-gpu :leaf-p mismatch"))
              (if (eq (host-entry *host* :operand) #'gpu-operand-value) :operand
                  (error ":dxil-gpu :operand mismatch"))
              (if (eq (host-entry *host* :write-kind) #'gpu-scalar-write-kind) :write-kind
                  (error ":dxil-gpu :write-kind mismatch"))))

;; 1b. The UAV buffer window's word load and store (src/isel/dxil.lisp).
(let ((*print-pretty* nil))
  (destructuring-bind (load store) (sublis '((addr . (:reg a)) (value . (:reg b))) (dxil-window-tiles))
    (format t "window load spec==body: ~(~A~)~%" (car (prove-same (getf load :spec) (getf load :body))))
    (format t "window store spec==body: ~(~A~)~%" (car (prove-store-same (getf store :spec) (getf store :body))))
    (format t "window unaligned load (refuted): ~(~A~)~%"
            (car (prove-same (getf load :spec) '(le-mem 32 (wrap 32 (:reg a))))))))

;; 2. Run all worker-map search & SAT proof batches before sequential/parallel
;;    sampling so Win32 worker spawning never replays sampling loops.
(defparameter *names*
  '(isa.sm53::iadd-r isa.sm53::iadd-c isa.sm53::iadd-i isa.sm53::iadd32i
    isa.sm53::iadd3-r isa.sm53::iadd3-c isa.sm53::iadd3-i
    isa.sm53::lop-r isa.sm53::lop-c isa.sm53::lop-i isa.sm53::lop32i
    isa.sm53::lop3-r isa.sm53::lop3-c isa.sm53::lop3-i
    isa.sm53::mov-r isa.sm53::mov-c isa.sm53::mov-i isa.sm53::mov32i
    isa.sm53::sel-r isa.sm53::sel-c isa.sm53::sel-i
    isa.sm53::isetp-r isa.sm53::isetp-c isa.sm53::isetp-i isa.sm53::iset-r isa.sm53::iset-c isa.sm53::iset-i
    isa.sm53::imnmx-r isa.sm53::imnmx-c isa.sm53::imnmx-i
    isa.sm53::shl-r isa.sm53::shl-c isa.sm53::shl-i isa.sm53::shr-r isa.sm53::shr-c isa.sm53::shr-i
    isa.sm53::bfe-r isa.sm53::bfe-c isa.sm53::bfe-i
    isa.sm53::bfi-r isa.sm53::bfi-rc isa.sm53::bfi-cr isa.sm53::bfi-i
    isa.sm53::iscadd-r isa.sm53::iscadd-c isa.sm53::iscadd-i isa.sm53::iscadd32i
    isa.sm53::popc-r isa.sm53::popc-c isa.sm53::popc-i isa.sm53::flo-r isa.sm53::flo-c isa.sm53::flo-i
    isa.sm53::imul-r isa.sm53::imul-c isa.sm53::imul-i isa.sm53::imul32i
    isa.sm53::imad-r isa.sm53::imad-rc isa.sm53::imad-cr isa.sm53::imad-i isa.sm53::imad32i
    isa.sm53::xmad-r isa.sm53::xmad-rc isa.sm53::xmad-cr isa.sm53::xmad-i
    isa.sm53::lea-lr isa.sm53::lea-lc isa.sm53::lea-li isa.sm53::lea-hr isa.sm53::lea-hc
    isa.sm53::shf-lr isa.sm53::shf-li isa.sm53::shf-rr isa.sm53::shf-ri
    isa.sm53::prmt-r isa.sm53::prmt-rc isa.sm53::prmt-cr isa.sm53::prmt-i
    isa.sm53::icmp-r isa.sm53::icmp-rc isa.sm53::icmp-cr isa.sm53::icmp-i
    isa.sm53::i2i-r isa.sm53::i2i-c isa.sm53::i2i-i
    isa.sm53::pset isa.sm53::psetp isa.sm53::cset isa.sm53::csetp
    isa.sm53::p2r-r isa.sm53::p2r-c isa.sm53::p2r-i isa.sm53::r2p-r isa.sm53::r2p-c isa.sm53::r2p-i
    isa.sm53::ldg isa.sm53::stg))

(defparameter *tilings* (guest-search *isa* *host* :names *names*))
(defparameter *int-rows* (prove-guest-tilings *isa* *host* *tilings*))

(defparameter *float-names*
  '(isa.sm53::fadd-r isa.sm53::fadd-c isa.sm53::fadd-i isa.sm53::fadd32i
    isa.sm53::fmul-r isa.sm53::fmul32i isa.sm53::ffma-r isa.sm53::fmnmx-r
    isa.sm53::fsetp-r isa.sm53::fset-r isa.sm53::fcmp-r isa.sm53::rro-r isa.sm53::fchk-r
    isa.sm53::mufu isa.sm53::f2f-r isa.sm53::f2i-r isa.sm53::i2f-r isa.sm53::dadd-r))

(defparameter *float-results*
  (loop for h in '(:dxil-float :dxil-float-any)
        collect (let* ((host (isel-host h))
                       (tilings (guest-search *isa* host :names *float-names*))
                       (*prove-fdir32* t)
                       (rows (prove-guest-tilings *isa* host tilings)))
                  (list h tilings rows))))

;; 3. Verify & report integer coverings.
(with-isel-host (*host*)
  (let ((*print-pretty* nil) (*prove-isa* *isa*))
    (worker-map
     (lambda (x)
       (let ((*seed* (guest-sample-seed (first x))))
         (dolist (v (cdr x))
           (destructuring-bind (cost guards writes assume) v
             (declare (ignore assume))
             (format t "~(~A~) [~D]" (first x) cost)
             (loop for w in writes for steps in (writes-ssa writes #'write-kind)
                   do (format t " ~S: ~D steps" (car w) (length steps)))
             (when guards (format t " when ~D guards" (length guards)))
             (multiple-value-bind (ok n) (verify-guest-variant *isa* *host* (first x) v 8)
               (format t " verified ~D/~D" ok n))
             (terpri)))))
     *tilings* :what "verify integer coverings" :name #'first)))

(let ((counts nil))
  (dolist (row *int-rows*)
    (destructuring-bind (name r us) row
      (declare (ignore us))
      (let ((why (and (eq (car r) :unsupported) (stringp (second r))
                      (subseq (second r) 0 (or (position #\: (second r)) (length (second r)))))))
        (format t "~(~A~): ~(~A~)~@[ (~A)~]~%" name (car r) why)
        (incf (getf counts (car r) 0)))))
  (when (> (getf counts :refuted 0) 0)
    (error "isel_sm53dxil: refuted integer covering"))
  (format t "sm53 on dxil: ~D coverings~{, ~(~A~) ~D~}~%" (length *int-rows*) counts))

;; 4. Coverage summary.
(let ((front (guest-front *isa* *host*)) (rows nil))
  (dolist (x *tilings*)
    (let* ((insn (find-insn *isa* (car x)))
           (variants (funcall front insn))
           (reason (cond ((some #'third (cdr x)) :covered)
                         ((cdr x) :no-write)
                         ((null variants) :front-fails)
                         (t :no-cover))))
      (push (cons reason (car x)) rows)))
  (dolist (r '(:covered :no-write :front-fails :no-cover))
    (let ((names (mapcar #'cdr (remove r rows :key #'car :test-not #'eq))))
      (format t "~(~A~): ~D~{ ~(~A~)~}~%" r (length names) (sort (copy-list names) #'string<)))))

;; 5. Float + conversion results under :dxil-float and :dxil-float-any.
(dolist (entry *float-results*)
  (destructuring-bind (h tilings rows) entry
    (let ((host (isel-host h)))
      (format t "== ~(~S~)~%" h)
      (with-isel-host (host)
        (let ((*print-pretty* nil) (*prove-isa* *isa*))
          (worker-map
           (lambda (x)
             (let ((*seed* (guest-sample-seed (first x))) (ok 0) (n 0))
               (dolist (v (cdr x))
                 (multiple-value-bind (o m) (verify-guest-variant *isa* host (first x) v 8)
                   (incf ok o) (incf n m)))
               (format t "~(~A~): ~D plans, verified ~D/~D~%" (first x) (length (cdr x)) ok n)))
           tilings :what (format nil "verify ~(~S~) coverings" h) :name #'first)))
      (let ((proved 0) (unsupported 0) (other 0))
        (dolist (row rows)
          (case (car (second row))
            (:proved (incf proved))
            (:unsupported (incf unsupported))
            (t (incf other))))
        (format t "~(~S~) proofs: proved ~D, unsupported ~D, not proved ~D~%" h proved unsupported other))
      (format t "~(~S~) no plan:~{ ~(~A~)~}~%" h
              (sort (mapcar #'car (remove-if (lambda (x) (some #'third (cdr x))) tilings)) #'string<)))))

;; 6. Mutant refutation checks.
(dolist (m '((isa.sm53::shf-li . isa.sm53::shf-ri) (isa.sm53::shl-i . isa.sm53::shr-i)))
  (let ((v (find-if #'third (cdr (assoc (car m) *tilings*)))))
    (format t "~(~A~)'s plan as ~(~A~): ~(~A~)~%" (car m) (cdr m)
            (if v (car (prove-guest-variant *isa* *host* (cdr m) v)) :no-plan))))
