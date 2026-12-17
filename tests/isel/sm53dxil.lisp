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

(defparameter *isa* 'isa.nvsass::sm53)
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

(defparameter *tilings* (guest-search *isa* *host* :names *names*))
(defparameter *int-rows* (prove-guest-tilings *isa* *host* *tilings*))

(defparameter *float-names*
  '(isa.nvsass::fadd-r isa.nvsass::fadd-c isa.nvsass::fadd-i isa.nvsass::fadd32i
    isa.nvsass::fmul-r isa.nvsass::fmul32i isa.nvsass::ffma-r isa.nvsass::fmnmx-r
    isa.nvsass::fsetp-r isa.nvsass::fset-r isa.nvsass::fcmp-r isa.nvsass::rro-r isa.nvsass::fchk-r
    isa.nvsass::mufu isa.nvsass::f2f-r isa.nvsass::f2i-r isa.nvsass::i2f-r isa.nvsass::dadd-r))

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
(dolist (m '((isa.nvsass::shf-li . isa.nvsass::shf-ri) (isa.nvsass::shl-i . isa.nvsass::shr-i)))
  (let ((v (find-if #'third (cdr (assoc (car m) *tilings*)))))
    (format t "~(~A~)'s plan as ~(~A~): ~(~A~)~%" (car m) (cdr m)
            (if v (car (prove-guest-variant *isa* *host* (cdr m) v)) :no-plan))))
