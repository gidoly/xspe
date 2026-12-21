;; Flat C e-graph (tools/ctil/src/feg.c, src/isel/feg.lisp):
;; 1. Equivalence queries (%FEG-EQUIV): commutativity, ~a+b+1 == b-a,
;;    ANDN, shift-to-mul, 8-bit modular constant folding, non-equivalence.
;; 2. Core-vocabulary encoding/decoding & opaque-leaf preservation.
;; 3. Congruence-closure rebuild & constant folding extraction.
;; 4. 10k-node scale budget check.
(in-package :isel)
(setq *print-pretty* nil)

(format t "feg equiv comm: ~A~%"
        (feg-equiv '(:add (:var 0) (:var 1)) '(:add (:var 1) (:var 0))))
(format t "feg equiv sub-from-not: ~A~%"
        (feg-equiv '(:add (:add (:not (:var 0)) (:var 1)) 1) '(:sub (:var 1) (:var 0))))
(format t "feg equiv andn: ~A~%"
        (feg-equiv '(:and (:var 1) (:not (:var 0))) '(:andn (:var 0) (:var 1))))
(format t "feg equiv shift-to-mul: ~A~%"
        (feg-equiv '(:shl (:var 0) 3) '(:mul (:var 0) 8)))
(format t "feg equiv const-fold-8: ~A~%"
        (feg-equiv '(:not (:add 200 100)) 211 :width 8))
(format t "feg equiv distinct: ~A~%"
        (feg-equiv '(:add (:var 0) 1) '(:add (:var 0) 2)))

;; Core-vocabulary rewrite with opaque (:reg ...) leaves preserved
(let ((alts-andc (feg-rewrite-alts '(logand (:reg isa.ppc::ra) (lognot (:reg isa.ppc::rb)))))
      (alts-sub  (feg-rewrite-alts '(+ (lognot (:reg isa.ppc::ra)) (:reg isa.ppc::rb) 1))))
  (format t "feg rewrite andc: ~A~%"
          (equal (first alts-andc) '(logand (wrap 64 (lognot (:reg isa.ppc::rb))) (:reg isa.ppc::ra))))
  (format t "feg rewrite not-add-1: ~A~%"
          (equal (first alts-sub) '(- (:reg isa.ppc::rb) (:reg isa.ppc::ra)))))

;; Congruence closure: (~(~a) + b) ^ (a + b) -> 0 via rebuild
(let ((r (feg-saturate '(:xor (:add (:not (:not (:var 0))) (:var 1))
                              (:add (:var 0) (:var 1))))))
  (format t "feg congruence xor-cancel: ~S (cost ~D)~%" (first r) (second r)))

;; Constant folding: (17 * 3) + (100 - 51) -> 100
(let ((r (feg-saturate '(:add (:mul 17 3) (:sub 100 51)))))
  (format t "feg const-fold-64: ~S (cost ~D)~%" (first r) (second r)))

;; 10k-node scale bound check
(let ((r (feg-saturate '(:add (:mul (:add (:var 0) (:var 1)) (:add (:var 1) (:var 2)))
                              (:add (:var 2) (:var 0)))
                       :rounds 8 :max-nodes 10000)))
  (format t "feg scale-10k: ok (~A)~%"
          (and (> (third r) 0) (<= (fourth r) 10000))))

;; Default-rules FEG saturation memo hit and invalidation on *feg-inferred-rules* change
(let* ((fe '(:and (:not (:var 0)) (:var 1)))
       (r1 (feg-saturate fe :width 64 :rounds 4 :max-nodes 4096 :max-alts 4))
       (r2 (feg-saturate fe :width 64 :rounds 4 :max-nodes 4096 :max-alts 4))
       (r3 (let ((*feg-inferred-rules* (cons '((:and (:var 0) (:var 0)) (:var 0) nil) *feg-inferred-rules*)))
             (feg-saturate fe :width 64 :rounds 4 :max-nodes 4096 :max-alts 4))))
  (format t "feg saturate memo: ok (~A)~%" (and (eq r1 r2) (equal r1 r3) (not (eq r1 r3)))))
