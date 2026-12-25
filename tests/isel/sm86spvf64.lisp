;;;; sm86spvf64.lisp - SM86 Float64 (Wave 2) SPIR-V coverage and module emission (isel_sm86spv_f64).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers SM86 64-bit IEEE-754 floating-point arithmetic (DADD, DMUL, DFMA
;;;; on both relaxed and OpFmaKHR hosts), F2F64 F32<->F64 conversions, and
;;;; end-to-end SPIR-V module emission with OpCapability Float64 and
;;;; SignedZeroInfNanPreserve 64.
(in-package :isel)

(defparameter *isa* 'isa.nvsass::sm86)

(dolist (spec '((:spv-float-flush isa.nvsass::dadd-rr)
                (:spv-float-flush isa.nvsass::dadd-ur)
                (:spv-float-flush isa.nvsass::dadd-ru)
                (:spv-float-flush isa.nvsass::dmul-rr)
                (:spv-float-flush isa.nvsass::dmul-ur)
                (:spv-float-flush-any isa.nvsass::dfma-rr)
                (:spv-float-flush-fma isa.nvsass::dfma-rr)))
  (let* ((h (first spec)) (name (second spec)) (host (isel-host h))
         (plans (cdr (assoc name (guest-search *isa* host :names (list name) :combine isa.nvsass:*sm86-modifier-sets*)))))
    (with-isel-host (host)
      (let ((ok 0) (n 0))
        (dolist (v plans)
          (when (third v)
            (multiple-value-bind (o m) (verify-guest-sampled *isa* host name v 8)
              (incf ok o) (incf n m))))
        (format t "~(~A~) on ~(~S~): ~D plans, verified ~D/~D~%"
                name h (count-if #'third plans) ok n)))))

(let* ((host (isel-host :spv-float))
       (f2f64 (cdr (assoc 'isa.nvsass::f2f64-rr (guest-search *isa* host :names '(isa.nvsass::f2f64-rr)))))
       (base (find-if (lambda (v)
                        (and (third v)
                             (every (lambda (f) (eql (cdr (assoc (car f) (fourth v))) 0))
                                    '((isa.nvsass::b80 . 0) (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0)))))
                      f2f64)))
  (with-isel-host (host)
    (dolist (pair '((3 2) (2 3)))
      (let ((vv (list (first base) (second base) (third base)
                      (append (fourth base)
                              (list (cons 'isa.nvsass::f75w2 (first pair))
                                    (cons 'isa.nvsass::f84w2 (second pair))
                                    (cons 'isa.nvsass::f78w2 0))))))
        (multiple-value-bind (ok n) (verify-guest-sampled *isa* host 'isa.nvsass::f2f64-rr vv 8)
          (format t "f2f64-rr (~D<-~D) verified ~D/~D~%" (first pair) (second pair) ok n))))))

(define-spv-translator sm86spv-w2 :isa isa.nvsass::sm86
  :hosts (:spv-float-any)
  :decode isa.nvsass:sm86-decode :guard isa.nvsass:sm86-guard
  :combine isa.nvsass:*sm86-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th)
  :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit
          isa.nvsass::dadd-rr isa.nvsass::dmul-rr isa.nvsass::dfma-rr isa.nvsass::dsetp-rr
          isa.nvsass::f2f64-rr isa.nvsass::isberd))

(let* ((x (make-sm86spv-w2-xl))
       (prog (isa.nvsass::sm86-program
              '((isa.nvsass::f2f64-rr :rd 4 :rb 1 :f75w2 3 :f84w2 2 :f78w2 0 :b80 0)
                (isa.nvsass::f2f64-rr :rd 6 :rb 2 :f75w2 3 :f84w2 2 :f78w2 0 :b80 0)
                (isa.nvsass::dadd-rr :rd 8 :ra 4 :rc 6 :a-neg 1)
                (isa.nvsass::dmul-rr :rd 10 :ra 8 :rb 6 :a-neg 1)
                (isa.nvsass::dfma-rr :rd 12 :ra 8 :rb 10 :rc 4 :b-neg 1)
                (isa.nvsass::f2f64-rr :rd 14 :rb 12 :f75w2 2 :f84w2 3 :f78w2 0 :b80 0)
                (isa.nvsass::exit))
              :code 0)))
  (loop for w across prog for i from 0 do (setf (aref (sm86spv-w2-code x) i) w))
  (let ((n (sm86spv-w2-translate x (length prog) 0 1))
        (has-f64 nil))
    (loop with at = 5 while (< at n)
          for w = (aref (sm86spv-w2-words x) at)
          for len = (ash w -16) for op = (logand w #xFFFF)
          do (when (and (= op 17) (= (aref (sm86spv-w2-words x) (+ at 1)) 10))
               (setq has-f64 t))
             (incf at len))
    (format t "sm86spv-w2: ok=~:[no~;yes~] why=~D floats=~D cap-f64=~:[no~;yes~]~%"
            (> n 0) (sm86spv-w2-why x) (sm86spv-w2-floats x) has-f64))
  (let ((prog2 (isa.nvsass::sm86-program
                '((isa.nvsass::f2f64-rr :rd 4 :rb 1 :f75w2 3 :f84w2 2 :f78w2 0 :b80 0)
                  (isa.nvsass::f2f64-rr :rd 6 :rb 2 :f75w2 3 :f84w2 2 :f78w2 0 :b80 0)
                  (isa.nvsass::dsetp-rr :pred-d 0 :pred-dn 7 :ra 4 :rb 6 :cmp 1 :bop 0 :pred-s 7)
                  (isa.nvsass::isberd :rd 9 :ra 255 :imm 0 :mem-type 0)
                  (isa.nvsass::exit))
                :code 0)))
    (loop for w across prog2 for i from 0 do (setf (aref (sm86spv-w2-code x) i) w))
    (let ((n2 (sm86spv-w2-translate x (length prog2) 0 1)))
      (format t "sm86spv-w7: ok=~:[no~;yes~] why=~D words>0=~:[no~;yes~]~%"
              (> n2 0) (sm86spv-w2-why x) (> n2 0)))))

;; FMA32/FMA64 separation (#4556): shaderFmaFloat32 without shaderFmaFloat64 must never emit OpFmaKHR on DFMA.
(labels ((tree-has-str (x s)
           (or (and (stringp x) (string= x s))
               (and (consp x) (or (tree-has-str (car x) s) (tree-has-str (cdr x) s))))))
  (dolist (spec '((:spv-float-flush isa.nvsass::ffma-rr nil)
                  (:spv-float-flush isa.nvsass::dfma-rr nil)
                  (:spv-float-flush-fma32 isa.nvsass::ffma-rr t)
                  (:spv-float-flush-fma32 isa.nvsass::dfma-rr nil)
                  (:spv-float-flush-any-fma32 isa.nvsass::ffma-rr t)
                  (:spv-float-flush-any-fma32 isa.nvsass::dfma-rr nil)
                  (:spv-float-flush-fma isa.nvsass::ffma-rr t)
                  (:spv-float-flush-fma isa.nvsass::dfma-rr t)))
    (let* ((h (first spec)) (nm (second spec)) (want-fma (third spec))
           (plans (cdr (assoc nm (guest-search *isa* (isel-host h) :names (list nm)))))
           (ok-plans (remove-if-not #'third plans))
           (has-fma (some (lambda (v) (tree-has-str (third v) "OpFmaKHR")) ok-plans)))
      (when (not (eq (not (null has-fma)) want-fma))
        (error "sm86 ~A on ~S: OpFmaKHR=~A expected ~A" nm h has-fma want-fma))
      (when (and (member h '(:spv-float-flush :spv-float-flush-fma32)) (not want-fma) ok-plans)
        (error "sm86 ~A on exact ~S should have 0 plans, got ~D" nm h (length ok-plans))))))

(define-spv-translator sm86spv-f32only :isa isa.nvsass::sm86
  :hosts (:spv-float-flush-any-fma32) :device-modes (:nan-preserve :denorm-flush :fma)
  :decode isa.nvsass:sm86-decode :guard isa.nvsass:sm86-guard
  :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::ffma-rr isa.nvsass::dfma-rr))

(define-spv-translator sm86spv-f64fma :isa isa.nvsass::sm86
  :hosts (:spv-float-flush-fma) :device-modes (:nan-preserve :denorm-flush :fma :fma64)
  :decode isa.nvsass:sm86-decode :guard isa.nvsass:sm86-guard
  :arrays ((isa.nvsass::*sm86-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::ffma-rr isa.nvsass::dfma-rr))

(flet ((count-fma (words n)
         (loop with at = 5 and c = 0 while (< at n)
               for w = (aref words at) for len = (ash w -16) for op = (logand w #xFFFF)
               do (when (= op 4427) (incf c)) (incf at len) finally (return c))))
  (let* ((prog (isa.nvsass::sm86-program
                '((isa.nvsass::ffma-rr :rd 4 :ra 1 :rb 2 :rc 3 :ftz 1)
                  (isa.nvsass::dfma-rr :rd 6 :ra 0 :rb 2 :rc 4)
                  (isa.nvsass::exit))
                :code 0))
         (x1 (make-sm86spv-f32only-xl))
         (x2 (make-sm86spv-f64fma-xl)))
    (loop for w across prog for i from 0
          do (setf (aref (sm86spv-f32only-code x1) i) w (aref (sm86spv-f64fma-code x2) i) w))
    (let* ((n1 (sm86spv-f32only-translate x1 (length prog) 0 1))
           (n2 (sm86spv-f64fma-translate x2 (length prog) 0 1))
           (c1 (count-fma (sm86spv-f32only-words x1) n1))
           (c2 (count-fma (sm86spv-f64fma-words x2) n2)))
      (unless (and (> n1 0) (= c1 1) (> (sm86spv-f32only-relaxed x1) 0))
        (error "sm86spv-f32only: n=~D why=~D fma=~D relaxed=~D" n1 (sm86spv-f32only-why x1) c1 (sm86spv-f32only-relaxed x1)))
      (unless (and (> n2 0) (= c2 2) (= (sm86spv-f64fma-relaxed x2) 0))
        (error "sm86spv-f64fma: n=~D why=~D fma=~D relaxed=~D" n2 (sm86spv-f64fma-why x2) c2 (sm86spv-f64fma-relaxed x2)))
      (format t "sm86spv-fma-split: f32only=~D f64fma=~D~%" c1 c2))))
