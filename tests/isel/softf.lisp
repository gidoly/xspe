;;;; softf.lisp - IEEE 754 binary32 primitives lowered to pure integer tile plans on RV64I and CDC 6600 (src/isel/softf.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Checks:
;;;;  1. Host capability detection (SOFTF-HOST-HAS-FLOAT-P, SOFTF-HOST-NEEDS-P):
;;;;     integer-only RV64I (64-bit) and CDC 6600 (60-bit ones'-complement, non-IEEE
;;;;     float) need soft-float lowering; x86-64 (with hardware IEEE SSE/AVX tiles)
;;;;     does not, and SOFTF-COVER-EXPR leaves it untouched.
;;;;  2. Host integer basis SAT proofs (SOFTF-PROVE-BASIS): every derived integer
;;;;     basis plan on RV64I and CDC 6600 is proved equal to its core-vocabulary
;;;;     specification by SAT (PROVE-SAME).
;;;;  3. Bit-for-bit verification of covered host tile plans (SOFTF-VERIFY) against
;;;;     src/core/float.lisp on exhaustive IEEE 754 edge cases (zeros, subnormals,
;;;;     normals, ties-to-even, sticky bits, overflow, underflow, infinities, NaNs,
;;;;     single-rounding FMA witnesses) plus deterministic random samples across
;;;;     rounding modes (:rne :rtz :rup :rdn) on both RV64I and CDC 6600.
;;;;  4. Expression covering (SOFTF-COVER-EXPR): single-rounded FMA vs double-rounded
;;;;     mul-then-add, verified bit-for-bit on both integer hosts.

(in-package :isel)

(defun softf-sample-f32 ()
  "deterministic binary32 sample covering zeros, subnormals, normal ranges, infinities and NaNs"
  (let* ((cls (mod (rnd 4) 8))
         (sign (ash (ash (rnd 31) -30) 31))
         (e (case cls
              (0 0)                                     ; zero or subnormal
              (1 1)                                     ; smallest normal
              (2 126)                                   ; [0.5, 1.0)
              (3 127)                                   ; [1.0, 2.0)
              (4 254)                                   ; largest finite
              (5 255)                                   ; inf or NaN
              (t (rnd 8))))
         (f (if (= (ash (rnd 31) -30) 0)
                (nth (rnd 2) '(0 1 #x7FFFFF #x400000))
                (rnd 23))))
    (logior sign (ash e 23) f)))

(let* ((*print-pretty* nil)
       (*seed* 20261212)
       (rv-host (insn-host 'isa.rv64::rv64))
       (c60-h (c60-host 'isa.cdc60::cdc6600))
       (x86-h (isel-host :x86))
       (edges '(#x00000000 #x80000000  ; +0.0, -0.0
                #x00000001 #x80000001  ; +-min subnormal
                #x007FFFFF #x807FFFFF  ; +-max subnormal
                #x00800000 #x80800000  ; +-min normal
                #x3F000000 #xBF000000  ; +-0.5
                #x3F800000 #xBF800000  ; +-1.0
                #x3F800001 #xBF800001  ; +-(1 + 2^-23)
                #x3F7FFFFF #xBF7FFFFF  ; +-(1 - 2^-24)
                #x3FC00000 #xBFC00000  ; +-1.5
                #x40000000 #xC0000000  ; +-2.0
                #x4F000000 #xCF000000  ; +-2^31
                #x4F800000             ; 2^32
                #x7F7FFFFF #xFF7FFFFF  ; +-max finite
                #x7F800000 #xFF800000  ; +-Inf
                #x7FC00000 #xFFC00001  ; qNaNs
                #x7F800001 #xFF800001  ; sNaNs
                #x33800000 #x33000000  ; 2^-24, 2^-25
                #x33000001))           ; 2^-25 + eps
       (cmp-edges (subseq edges 0 14))
       (bin-edges (list #x00000000 #x80000000 #x00000001 #x80000001 #x007FFFFF #x00800000
                        #x3F000000 #x3F800000 #xBF800000 #x3F800001 #x7F7FFFFF #xFF7FFFFF
                        #x7F800000 #xFF800000 #x7FC00000 #x7F800001))
       (tie-pairs '((#x3F800000 #x33800000)  ; 1.0 + 2^-24 (exact tie, even LSB -> 1.0)
                    (#x3F800001 #x33800000)  ; (1+ulp) + 2^-24 (exact tie, odd LSB -> round up)
                    (#x3F800000 #x33800001)  ; 1.0 + (2^-24 + eps) -> round up
                    (#x007FFFFF #x00000001)  ; max subnormal + min subnormal -> min normal
                    (#x00800000 #x80000001)  ; min normal - min subnormal -> max subnormal
                    (#x7F7FFFFF #x73800000)  ; max finite + 0.5 ulp -> overflow
                    (#x00000001 #x3F000000)  ; min subnormal * 0.5 -> 0 (tie to even)
                    (#x00000003 #x3F000000)  ; 3*min_sub * 0.5 -> 2*min_sub (tie to even)
                    (#x00000001 #x3F000001)  ; min subnormal * (0.5 + eps) -> min subnormal
                    (#x00800000 #x3F000000)  ; min normal * 0.5 -> subnormal
                    (#x7F7FFFFF #x40000000))) ; max finite * 2.0 -> overflow
       (rand-pairs (loop repeat 64 collect (list (softf-sample-f32) (softf-sample-f32))))
       (bin-vecs (append tie-pairs
                         (loop for a in bin-edges append (loop for b in bin-edges collect (list a b)))
                         rand-pairs))
       (fma-witnesses '((#x3F800001 #x3F800001 #xBF800000)  ; (1+2^-23)^2 - 1 = 2^-22 + 2^-46
                        (#x3F800001 #x3F800001 #xBF800002)  ; (1+2^-23)^2 - (1+2^-22) = 2^-46
                        (#x3F800001 #x3F7FFFFF #xBF800000)  ; (1+2^-23)*(1-2^-24) - 1
                        (#x7F7FFFFF #x40000000 #xFF7FFFFF)  ; max*2 - max = max (overflows if double-rounded)
                        (#x00800000 #x00800000 #x00000001)  ; tiny*tiny + min_sub
                        (#x00000001 #x00000001 #x00000001)  ; sub*sub + min_sub
                        (#x3F800000 #x3F800000 #xBF800000)  ; exact cancellation 1*1 - 1
                        (#x00000000 #x7F800000 #x3F800000)  ; 0 * Inf + 1 -> NaN
                        (#x00000000 #x7F800000 #x7FC00000)  ; 0 * Inf + qNaN -> NaN
                        (#x7F800000 #x3F800000 #xFF800000)  ; Inf * 1 + (-Inf) -> NaN
                        (#x7F800000 #x3F800000 #x7F800000)  ; Inf * 1 + Inf -> Inf
                        (#x80000000 #x3F800000 #x80000000)  ; -0 * 1 + -0 -> -0
                        (#x80000000 #x3F800000 #x00000000))) ; -0 * 1 + +0 -> +0 (rne) / -0 (rdn)
       (fma-rand (loop repeat 64 collect (list (softf-sample-f32) (softf-sample-f32) (softf-sample-f32))))
       (fma-grid (loop for a in '(#x00000000 #x80000000 #x00000001 #x007FFFFF #x3F800000 #xBF800000 #x7F800000 #x7FC00000)
                       append (loop for b in '(#x00000000 #x80000000 #x00800000 #x3F800000 #xBF800000 #x7F800000)
                                    append (loop for c in '(#x00000000 #x80000000 #x3F800000 #xBF800000 #x00000001 #xFF800000)
                                                 collect (list a b c)))))
       (fma-vecs (append fma-witnesses fma-grid fma-rand))
       (cmp-vecs (loop for a in cmp-edges append (loop for b in cmp-edges collect (list a b))))
       (u1-vecs (mapcar #'list edges))
       (int-vecs (mapcar #'list '(0 1 2 3 #xFFFFFF #x1000001 #x1000002 #x7FFFFFFF #x80000000 #x80000001 #xFFFFFF01 #xFFFFFFFF))))

  ;; 1. Host capability detection (hardware IEEE float vs integer-only / non-IEEE hosts)
  (format t "host detection:~%")
  (dolist (entry (list (list "rv64i" rv-host) (list "cdc6600" c60-h) (list "x86-64" x86-h)))
    (destructuring-bind (name host) entry
      (format t "  ~A (W=~D): has-fadd=~A has-fmul=~A needs-fadd=~A needs-fmul=~A needs-ffma=~A~%"
              name (softf-host-width host)
              (softf-host-has-float-p host 'fadd :f32 :rne)
              (softf-host-has-float-p host 'fmul :f32 :rne)
              (softf-host-needs-p host 'fadd :f32 :rne)
              (softf-host-needs-p host 'fmul :f32 :rne)
              (softf-host-needs-p host 'ffma :f32 :rne))))
  (format t "  x86-64 softf-cover-expr fadd: ~S~%"
          (softf-cover-expr '(fadd :f32 :rne (:reg a) (:reg b)) x86-h))

  ;; 2 & 3. Basis SAT proofs + full bit-for-bit verification on RV64I and CDC 6600
  (dolist (entry (list (list "rv64i" rv-host) (list "cdc6600" c60-h)))
    (destructuring-bind (name host) entry
      (format t "~A: IEEE binary32 lowered to ~D-bit integer tiles~%" name (softf-host-width host))
      (let ((proofs (softf-prove-basis host)))
        (format t "  basis SAT proofs: ~D/~D proved~%"
                (count :proved proofs :key #'cdr) (length proofs))
        (dolist (p proofs)
          (unless (eq (cdr p) :proved)
            (format t "  BASIS FAIL: ~S~%" p))))
      (dolist (op '(fneg fabs))
        (multiple-value-bind (m n bad sp) (softf-verify op :f32 nil host u1-vecs)
          (format t "  ~(~A~): ~D/~D exact (~D tiles)~@[ MISMATCH ~S~]~%"
                  op m n (getf sp :tile-count) bad)))
      (dolist (op '(feq flt fle funord))
        (multiple-value-bind (m n bad sp) (softf-verify op :f32 nil host cmp-vecs)
          (format t "  ~(~A~): ~D/~D exact (~D tiles)~@[ MISMATCH ~S~]~%"
                  op m n (getf sp :tile-count) bad)))
      (dolist (op '(fadd fsub fmul))
        (dolist (rm '(:rne :rtz :rup :rdn))
          (multiple-value-bind (m n bad sp) (softf-verify op :f32 rm host bin-vecs)
            (format t "  ~(~A ~A~): ~D/~D exact (~D tiles)~@[ MISMATCH ~S~]~%"
                    op rm m n (getf sp :tile-count) bad))))
      (dolist (rm '(:rne :rtz :rup :rdn))
        (multiple-value-bind (m n bad sp) (softf-verify 'ffma :f32 rm host fma-vecs)
          (format t "  ffma ~(~A~): ~D/~D exact (~D tiles)~@[ MISMATCH ~S~]~%"
                  rm m n (getf sp :tile-count) bad)))
      (multiple-value-bind (m n bad sp) (softf-verify 'int-to-f :f32 :rne host int-vecs :signed t)
        (format t "  int-to-f s32 rne: ~D/~D exact (~D tiles)~@[ MISMATCH ~S~]~%" m n (getf sp :tile-count) bad))
      (multiple-value-bind (m n bad sp) (softf-verify 'int-to-f :f32 :rne host int-vecs :signed nil)
        (format t "  int-to-f u32 rne: ~D/~D exact (~D tiles)~@[ MISMATCH ~S~]~%" m n (getf sp :tile-count) bad))
      (dolist (rm '(:rtz :rne))
        (multiple-value-bind (m n bad sp) (softf-verify 'fcvt-to-int :f32 rm host u1-vecs :lo -2147483648 :hi 2147483647)
          (format t "  fcvt-to-int s32 ~(~A~): ~D/~D exact (~D tiles)~@[ MISMATCH ~S~]~%" rm m n (getf sp :tile-count) bad))
        (multiple-value-bind (m n bad sp) (softf-verify 'fcvt-to-int :f32 rm host u1-vecs :lo 0 :hi 4294967295)
          (format t "  fcvt-to-int u32 ~(~A~): ~D/~D exact (~D tiles)~@[ MISMATCH ~S~]~%" rm m n (getf sp :tile-count) bad)))
      ;; 4. Expression-level covering: single-rounded FMA vs double-rounded mul-then-add
      (let* ((fma-p (softf-cover-expr '(ffma :f32 :rne (:reg a) (:reg b) (:reg c)) host))
             (muladd-p (softf-cover-expr '(fadd :f32 :rne (fmul :f32 :rne (:reg a) (:reg b)) (:reg c)) host))
             (fma-fn (softf-compile-plan fma-p host))
             (muladd-fn (softf-compile-plan muladd-p host))
             (r-fma1 (funcall fma-fn #x3F800001 #x3F800001 #xBF800002))
             (r-ma1  (funcall muladd-fn #x3F800001 #x3F800001 #xBF800002))
             (r-fma2 (funcall fma-fn #x7F7FFFFF #x40000000 #xFF7FFFFF))
             (r-ma2  (funcall muladd-fn #x7F7FFFFF #x40000000 #xFF7FFFFF)))
        (format t "  expr ffma vs fadd(fmul): (1+2^-23)^2-(1+2^-22) -> #x~8,'0X vs #x~8,'0X (ref #x~8,'0X vs #x~8,'0X); max*2-max -> #x~8,'0X vs #x~8,'0X~%"
                r-fma1 r-ma1
                (ffma :f32 :rne #x3F800001 #x3F800001 #xBF800002)
                (fadd :f32 :rne (fmul :f32 :rne #x3F800001 #x3F800001) #xBF800002)
                r-fma2 r-ma2)
        (format t "  host tiles used (ffma): ~{~(~A~)~^ ~}~%"
                (sort (mapcar #'symbol-name (softf-plan-ops fma-p)) #'string<))))))
