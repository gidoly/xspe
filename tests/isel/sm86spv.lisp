;;;; sm86spv.lisp - SM86 integer, uniform and float instructions on SPIR-V's scalar tiles (isel_sm86spv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each plan is solved automatically by the generic front (src/isel/front.lisp)
;;;; against SPIR-V's scalar tiles (src/isel/spv.lisp), verified on random samples,
;;;; and proved by SAT where supported.
(in-package :isel)

(defparameter *isa* 'isa.sm86::sm86)
(defparameter *host* (isel-host :spv-scalar))

;; 1. Integer, predicate and uniform instructions on :spv-scalar (representative forms; sm86xl covers the rest)
(defparameter *int-names*
  '(isa.sm86::iadd3-rr isa.sm86::iadd3-ri isa.sm86::iadd3-ur isa.sm86::iadd3-ru
    isa.sm86::uiadd3-rr
    isa.sm86::imad-rr isa.sm86::imad-ur isa.sm86::imad-ru
    isa.sm86::uimad-rr
    isa.sm86::uimad-wide-rr isa.sm86::imad-hi-rr isa.sm86::uimad-hi-rr
    isa.sm86::imnmx-rr isa.sm86::imnmx-ur isa.sm86::uimnmx-rr
    isa.sm86::sel-rr isa.sm86::sel-ur isa.sm86::usel-rr isa.sm86::usel-ri
    isa.sm86::flo-rr isa.sm86::uflo-rr
    isa.sm86::popc-rr isa.sm86::upopc-rr
    isa.sm86::brev-rr isa.sm86::ubrev-rr isa.sm86::ubrev-ri
    isa.sm86::iabs-rr isa.sm86::iabs-ur
    isa.sm86::sgxt-rr isa.sm86::sgxt-ir isa.sm86::usgxt-rr
    isa.sm86::mov-rr isa.sm86::mov-ir isa.sm86::mov-ur isa.sm86::umov-ir isa.sm86::umov-ur
    isa.sm86::lea-rr isa.sm86::lea-ur isa.sm86::ulea-rr
    isa.sm86::lop3-rr isa.sm86::lop3-ur isa.sm86::ulop3-rr
    isa.sm86::shf-rr isa.sm86::shf-ri isa.sm86::shf-ur isa.sm86::ushf-rr
    isa.sm86::prmt-rr isa.sm86::prmt-ur isa.sm86::uprmt-rr
    isa.sm86::isetp-rr isa.sm86::isetp-ur isa.sm86::uisetp-rr
    isa.sm86::plop3 isa.sm86::uplop3 isa.sm86::psetp
    isa.sm86::p2r-ir isa.sm86::r2p-ir
    isa.sm86::cs2r isa.sm86::r2ur isa.sm86::s2r isa.sm86::s2ur isa.sm86::i2f64-rr))

(defparameter *tilings*
  (let ((*seed* *seed*))
    (pair-search "sm86spv int" (lambda () (guest-search *isa* *host* :names *int-names*)))))

(with-isel-host (*host*)
  (let ((*print-pretty* nil) (*prove-isa* *isa*))
    (dolist (x *tilings*)
      (let ((ok 0) (n 0))
        (dolist (v (cdr x))
          (multiple-value-bind (o m) (verify-guest-variant *isa* *host* (first x) v 8)
            (incf ok o) (incf n m)))
        (format t "~(~A~): ~D plans, verified ~D/~D~%" (first x) (length (cdr x)) ok n)))))

(let ((rows (prove-guest-tilings *isa* *host* *tilings*)) (counts nil))
  (dolist (row rows)
    (destructuring-bind (name r us) row
      (declare (ignore us))
      (let ((why (and (eq (car r) :unsupported) (stringp (second r))
                      (subseq (second r) 0 (or (position #\: (second r)) (length (second r)))))))
        (format t "~(~A~): ~(~A~)~@[ (~A)~]~%" name (car r) why)
        (incf (getf counts (car r) 0)))))
  (format t "sm86 int on spv: ~D coverings~{, ~(~A~) ~D~}~%" (length rows) counts))

;; 2. Float instructions across SPIR-V float hosts (representative forms; sm86xl covers the rest)
(dolist (spec '((:spv-float
                 (isa.sm86::fadd-rr isa.sm86::fadd-ur isa.sm86::fmul-rr
                  isa.sm86::fmnmx-rr isa.sm86::fset-rr isa.sm86::fsetp-rr isa.sm86::fsel-rr
                  isa.sm86::hsetp2-rr
                  isa.sm86::f2i-rr isa.sm86::f2ip isa.sm86::i2f-rr isa.sm86::i2fp-rr isa.sm86::frnd-rr
                  isa.sm86::f2i64-rr isa.sm86::f2i64-ir isa.sm86::f2i64-cr isa.sm86::f2i64-ur))
                (:spv-float-flush
                 (isa.sm86::fadd-rr isa.sm86::fmul-rr))
                (:spv-float-any
                 (isa.sm86::ffma-rr isa.sm86::fmnmx-rr isa.sm86::mufu-rr
                  isa.sm86::f2f-ir isa.sm86::f2fp-rr
                  isa.sm86::hadd2-rr isa.sm86::hmul2-rr isa.sm86::hmnmx2-rr
                  isa.sm86::hfma2-mma-rr isa.sm86::hfma2-mma-ri isa.sm86::hfma2-rr))))
  (destructuring-bind (h names) spec
    (let* ((host (isel-host h))
           (tilings (let ((*seed* *seed*))
                      (pair-search (format nil "sm86spv ~(~A~)" h)
                                   (lambda () (guest-search *isa* host :names names)))))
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
      (let ((proved 0) (unsupported 0) (other 0))
        (dolist (row (prove-guest-tilings *isa* host tilings))
          (case (car (second row))
            (:proved (incf proved))
            (:unsupported (incf unsupported))
            (t (incf other))))
        (format t "~(~S~) proofs: proved ~D, unsupported ~D, not proved ~D~%" h proved unsupported other))
      (format t "~(~S~) no plan:~{ ~(~A~)~}~%" h
              (sort (mapcar #'car (remove-if (lambda (x) (some #'third (cdr x))) tilings)) #'string<)))))

;; 3. Wave 2: barriers, global memory and bound/bindless/uniform texture instructions
(let* ((names '(isa.sm86::bar isa.sm86::membar isa.sm86::ldg-nou isa.sm86::stg-nou))
       (tilings (let ((*seed* *seed*))
                  (pair-search "sm86spv wave2-mem" (lambda () (guest-search *isa* *host* :names names)))))
       (total 0) (proved 0))
  (format t "== wave2 memory and barriers~%")
  (dolist (x tilings)
    (let ((*print-pretty* nil) (*prove-isa* *isa*) (ok 0) (n 0))
      (dolist (v (cdr x))
        (multiple-value-bind (o m) (verify-guest-variant *isa* *host* (first x) v 8)
          (incf ok o) (incf n m)))
      (format t "~(~A~): ~D plans, verified ~D/~D~%" (first x) (length (cdr x)) ok n)))
  (dolist (row (let ((*prove-isa* *isa*)) (prove-guest-tilings *isa* *host* tilings)))
    (incf total)
    (when (eq (first (second row)) :proved) (incf proved))
    (format t "~(~A~): ~(~A~)~%" (first row) (first (second row))))
  (format t "wave2 memory and barriers: ~D coverings, proved ~D~%" total proved))

(let* ((host (gpuxl-array-host (isel-host :spv-float)
                               '((isa.sm86::*sm86-cb* :storage t :banks 18))
                               (lambda (a) (declare (ignore a)) 500)))
       (names '(isa.sm86::txq isa.sm86::txq-b isa.sm86::txq-u))
       (tilings (let ((*seed* *seed*))
                  (pair-search "sm86spv wave2-tex" (lambda () (guest-search *isa* host :names names))))))
  (format t "== wave2 textures~%")
  (dolist (x tilings)
    (let ((covered (remove-if-not #'third (cdr x))))
      (format t "~(~A~): ~D plans, verified ~D/~D~%" (car x) (length covered)
              (count-if (lambda (v)
                          (let ((*print-pretty* nil) (*prove-isa* *isa*))
                            (multiple-value-bind (o m) (verify-guest-variant *isa* host (first x) v 8) (= o m))))
                        (cdr x))
              (length (cdr x)))))
  (let ((proved 0) (unsupported 0) (other 0))
    (dolist (row (let ((*prove-isa* *isa*)) (prove-guest-tilings *isa* host tilings)))
      (case (first (second row))
        (:proved (incf proved))
        (:unsupported (incf unsupported))
        (t (incf other))))
    (format t "wave2 textures proofs: proved ~D, unsupported ~D, not proved ~D~%" proved unsupported other))
  (format t "wave2 textures no plan:~{ ~(~A~)~}~%"
          (sort (mapcar #'car (remove-if (lambda (x) (some #'third (cdr x))) tilings)) #'string<)))

;; 64-bit destination pair writes (rd, rd+1) verified by random sampling (like FP64 pairs in sm86spvf64):
;; prove-guest-tilings leaves rd unconstrained and hits the hardware-unused rd=254 (rd+1=RZ) edge.
(let* ((names '(isa.sm86::imad-wide-rr isa.sm86::imad-wide-rc
                isa.sm86::imad-wide-ir isa.sm86::imad-wide-cr
                isa.sm86::imad-wide-ur isa.sm86::imad-wide-ru))
       (tilings (let ((*seed* *seed*))
                  (pair-search "sm86spv wide-int" (lambda () (guest-search *isa* *host* :names names))))))
  (format t "== wide int pairs~%")
  (with-isel-host (*host*)
    (let ((*print-pretty* nil) (*prove-isa* *isa*))
      (dolist (x tilings)
        (let ((ok 0) (n 0))
          (dolist (v (cdr x))
            (multiple-value-bind (o m) (verify-guest-variant *isa* *host* (first x) v 8)
              (incf ok o) (incf n m)))
          (format t "~(~A~): ~D plans, verified ~D/~D~%" (first x) (length (cdr x)) ok n))))))
