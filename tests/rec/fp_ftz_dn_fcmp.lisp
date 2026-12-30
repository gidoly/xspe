;;;; fp_ftz_dn_fcmp.lisp - Plan FTZ-1: dynamic host FTZ+DAZ with (:trap) NaN-guarded DN=1
;;;; and FP compare (fcmp/fcmpe) plans on x86-64, verified differentially against a64-execute.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :rec)

;;; ---- Compile-time soundness checks & hand-built A64 plans (zero plan search) ------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dn-op (op &rest children)
    (let ((tile (or (isel::x86-tile-of op) (error "fp_ftz_dn_fcmp: no x86 tile ~S" op))))
      (list* :op op (getf tile :rkind) (getf tile :okinds) children)))

  (defun make-fcmp-f32-plan (x y)
    (let* ((abs-x (dn-op 'isa.x86::and.r/m32.imm32 x '(:leaf #x7FFFFFFF)))
           (feq (dn-op '(:xmm isa.x86::cmpss.xmm.xmm/m32.imm8) x y '(:leaf 0)))
           (flt (dn-op '(:xmm isa.x86::cmpss.xmm.xmm/m32.imm8) x y '(:leaf 1)))
           ;; Bit-comb over :cmp/:const (SHL + ADD) + fused IF (|x| > Inf) a b via CMOVA
           (eq-bit (dn-op 'isa.x86::and.r/m64.imm8 feq '(:leaf 1)))
           (lt-bit (dn-op 'isa.x86::and.r/m64.imm8 flt '(:leaf 1)))
           (eq-shl (dn-op 'isa.x86::shl.r/m64.imm8 eq-bit '(:leaf 2)))
           (r-lt (dn-op '(:cc isa.x86::cmp.r/m64.imm8 isa.x86::cmove.r64.r/m64) lt-bit '(:leaf 0) '(:leaf #b0010) '(:leaf #b1000)))
           (r-eq (dn-op '(:cc isa.x86::cmp.r/m64.imm8 isa.x86::cmove.r64.r/m64) eq-shl '(:leaf 0) r-lt '(:leaf #b0110)))
           (r-x (dn-op '(:cc isa.x86::cmp.r/m32.imm32 isa.x86::cmova.r64.r/m64) abs-x '(:leaf #x7F800000) '(:leaf #b0011) r-eq)))
      (if (equal y '(:leaf 0))
          r-x
          (let ((abs-y (dn-op 'isa.x86::and.r/m32.imm32 y '(:leaf #x7FFFFFFF))))
            (dn-op '(:cc isa.x86::cmp.r/m32.imm32 isa.x86::cmova.r64.r/m64) abs-y '(:leaf #x7F800000) '(:leaf #b0011) r-x)))))

  (defun make-scalar-f32-nan-trap (res)
    (let ((abs-r (dn-op 'isa.x86::and.r/m32.imm32 res '(:leaf #x7FFFFFFF))))
      (dn-op '(:cc isa.x86::cmp.r/m32.imm32 isa.x86::seta.r/m8) abs-r '(:leaf #x7F800000))))

  (let* ((a64-grp (list (list (cons 'isel::fpcr 0) #x03C00000 0)))
         (fz-only-grp (list (list (cons 'isel::fpcr 0) #x01000000 0)))
         (rn '(:leaf (:rf isel::vreg isa.a64::rn)))
         (rm '(:leaf (:rf isel::vreg isa.a64::rm)))
         (addps (dn-op 'isa.x86::addps.xmm.xmm/m128 rn rm))
         (addpd (dn-op 'isa.x86::addpd.xmm.xmm/m128 rn rm))
         (add-static (list :static '(= isa.a64::sz 0) addps addpd))
         (add-trap-static (list :static '(= isa.a64::sz 0)
                                (dn-op 'isa.x86::cmpps.xmm.xmm/m128.imm8 addps addps '(:leaf 3))
                                (dn-op 'isa.x86::cmppd.xmm.xmm/m128.imm8 addpd addpd '(:leaf 3))))
         (mulps (dn-op 'isa.x86::mulps.xmm.xmm/m128 rn rm))
         (mul-trap (dn-op 'isa.x86::cmpps.xmm.xmm/m128.imm8 mulps mulps '(:leaf 3)))
         (fcmp-reg-writes (list (cons '(:slot isel::nzcv 4) (make-fcmp-f32-plan rn rm))))
         (fcmp-zero-writes (list (cons '(:slot isel::nzcv 4) (make-fcmp-f32-plan rn '(:leaf 0))))))
    ;; 1. float-mode-dn-bit on A64 -> (values fpcr 25)
    (multiple-value-bind (dn-slot dn-pos) (core:float-mode-dn-bit 'isa.a64::a64)
      (unless (and (core::same-name-p dn-slot 'isa.a64::fpcr) (= dn-pos 25))
        (error "fp_ftz_dn_fcmp: expected float-mode-dn-bit -> (fpcr 25), got (~S ~S)" dn-slot dn-pos)))
    ;; 2. Vector (:TRAP) NaN-guarded FADD (:STATIC 4S/2D) -> fz=#x1000000, word=#x9FC0, dn=#x2000000
    (multiple-value-bind (fz word dn)
        (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp
                             (list (cons '(:rf isel::vreg isa.a64::rd) add-static)
                                   (cons '(:trap) add-trap-static)))
      (unless (and (= fz #x01000000) (= word #x9FC0) (= dn #x02000000))
        (error "fp_ftz_dn_fcmp: fadd-advsimd (:trap) got fz=#x~X word=#x~X dn=#x~X" fz word dn)))
    ;; 3. Vector (:TRAP) NaN-guarded FMUL -> fz=#x1000000, word=#x9FC0, dn=#x2000000
    (multiple-value-bind (fz word dn)
        (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp
                             (list (cons '(:rf isel::vreg isa.a64::rd) mulps)
                                   (cons '(:trap) mul-trap)))
      (unless (and (= fz #x01000000) (= word #x9FC0) (= dn #x02000000))
        (error "fp_ftz_dn_fcmp: fmul-advsimd-vec (:trap) got fz=#x~X word=#x~X dn=#x~X" fz word dn)))
    ;; 4. Unguarded FADD (no (:trap)) -> dn-bit MUST stay 0
    (multiple-value-bind (fz word dn)
        (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp (list (cons '(:rf isel::vreg isa.a64::rd) addps)))
      (unless (and (= fz #x01000000) (= word #x9FC0) (= dn 0))
        (error "fp_ftz_dn_fcmp: unguarded fadd got fz=#x~X word=#x~X dn=#x~X" fz word dn)))
    ;; 5. Wrong (:trap) predicate (EQ=0 instead of UNORD=3) -> REJECTED
    (multiple-value-bind (fz word dn)
        (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp
                             (list (cons '(:rf isel::vreg isa.a64::rd) mulps)
                                   (cons '(:trap) (dn-op 'isa.x86::cmpps.xmm.xmm/m128.imm8 mulps mulps '(:leaf 0)))))
      (unless (and (= fz 0) (= word 0) (= dn 0))
        (error "fp_ftz_dn_fcmp: EQ trap was not rejected: fz=#x~X word=#x~X dn=#x~X" fz word dn)))
    ;; 6. (:trap) on input leaf rn instead of result mulps -> REJECTED (misses 0 * Inf)
    (multiple-value-bind (fz word dn)
        (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp
                             (list (cons '(:rf isel::vreg isa.a64::rd) mulps)
                                   (cons '(:trap) (dn-op 'isa.x86::cmpps.xmm.xmm/m128.imm8 rn rn '(:leaf 3)))))
      (unless (and (= fz 0) (= word 0) (= dn 0))
        (error "fp_ftz_dn_fcmp: input-only trap was not rejected: fz=#x~X word=#x~X dn=#x~X" fz word dn)))
    ;; 7. fcmp-float-reg & fcmp-float-zero -> fz=#x1000000, dn=0, eff-mask=0, word=#x9FC0
    (dolist (pair (list (cons "fcmp-float-reg" fcmp-reg-writes)
                        (cons "fcmp-float-zero" fcmp-zero-writes)))
      (multiple-value-bind (fz word dn)
          (seeded-dyn-ftz-info 'isa.a64::a64 fz-only-grp (cdr pair))
        (let ((eff-mask (logand #x01000000 (lognot (logior fz dn)))))
          (unless (and (= fz #x01000000) (= word #x9FC0) (= dn 0) (= eff-mask 0))
            (error "fp_ftz_dn_fcmp: ~A got fz=#x~X word=#x~X dn=#x~X eff=#x~X"
                   (car pair) fz word dn eff-mask)))))
    ;; 8. Standalone bitwise float payload (AND rn #x7FFFFFFF) without > Inf -> REJECTED
    (multiple-value-bind (fz word dn)
        (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp
                             (list (cons '(:rf isel::vreg isa.a64::rd)
                                         (dn-op 'isa.x86::and.r/m32.imm32 rn '(:leaf #x7FFFFFFF)))))
      (unless (and (= fz 0) (= word 0) (= dn 0))
        (error "fp_ftz_dn_fcmp: standalone AND float payload was not rejected")))
    ;; 9. :STATIC with one non-equivariant arm (maxps) -> REJECTED
    (multiple-value-bind (fz word dn)
        (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp
                             (list (cons '(:rf isel::vreg isa.a64::rd)
                                         (list :static '(= isa.a64::sz 0)
                                               addps
                                               (dn-op 'isa.x86::maxps.xmm.xmm/m128 rn rm)))))
      (unless (and (= fz 0) (= word 0) (= dn 0))
        (error "fp_ftz_dn_fcmp: :STATIC with maxps arm was not rejected")))
    ;; 10. Real DN=1 seed (expect=#x02000000) -> fz=#x1000000, word=#x9FC0, dn=#x2000000, eff-expect=0
    (let ((dn1-grp (list (list (cons 'isel::fpcr 0) #x03C00000 #x02000000))))
      (multiple-value-bind (fz word dn)
          (seeded-dyn-ftz-info 'isa.a64::a64 dn1-grp
                               (list (cons '(:rf isel::vreg isa.a64::rd) mulps)
                                     (cons '(:trap) mul-trap)))
        (let ((eff-expect (logand #x02000000 (lognot (logior fz dn)))))
          (unless (and (= fz #x01000000) (= word #x9FC0) (= dn #x02000000) (= eff-expect 0))
            (error "fp_ftz_dn_fcmp: DN=1 seed got fz=#x~X word=#x~X dn=#x~X eff-expect=#x~X"
                   fz word dn eff-expect)))))
    ;; 11. Scalar FP (:trap) integer magnitude NaN check: fadd-float, fmul-float, fmadd-float -> fz + dn stripped
    (let* ((ra '(:leaf (:rf isel::vreg isa.a64::ra)))
           (addss (dn-op '(:xmm isa.x86::addss.xmm.xmm/m32) rn rm))
           (mulss (dn-op '(:xmm isa.x86::mulss.xmm.xmm/m32) rn rm))
           (addsd (dn-op '(:xmm isa.x86::addsd.xmm.xmm/m64) rn rm))
           (fmaddss (dn-op '(:xmm isa.x86::vfmadd213ss.xmm.xmm.xmm/m32) rn rm ra)))
      (dolist (pair (list (cons "fadd-float" addss)
                          (cons "fmul-float" mulss)
                          (cons "fmadd-float" fmaddss)))
        (multiple-value-bind (fz word dn)
            (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp
                                 (list (cons '(:rf isel::vreg isa.a64::rd) (cdr pair))
                                       (cons '(:trap) (make-scalar-f32-nan-trap (cdr pair)))))
          (unless (and (= fz #x01000000) (= word #x9FC0) (= dn #x02000000))
            (error "fp_ftz_dn_fcmp: ~A mag-trap got fz=#x~X word=#x~X dn=#x~X" (car pair) fz word dn))))
      ;; 12. Safety: f32 mag-trap on 4-lane addps or f64 addsd MUST be rejected
      (dolist (bad (list (cons "addps+f32-mag-trap" (list (cons '(:rf isel::vreg isa.a64::rd) addps)
                                                          (cons '(:trap) (make-scalar-f32-nan-trap addps))))
                         (cons "addsd+f32-mag-trap" (list (cons '(:rf isel::vreg isa.a64::rd) addsd)
                                                          (cons '(:trap) (make-scalar-f32-nan-trap addsd))))
                         (cons "addss+negated-mag-trap"
                               (list (cons '(:rf isel::vreg isa.a64::rd) addss)
                                     (cons '(:trap)
                                           (dn-op '(:cc isa.x86::cmp.r/m32.imm32 isa.x86::setbe.r/m8)
                                                  (dn-op 'isa.x86::and.r/m32.imm32 addss '(:leaf #x7FFFFFFF))
                                                  '(:leaf #x7F800000)))))
                         (cons "fused-if-raw-float-arm"
                               (list (cons '(:rf isel::vreg isa.a64::rd)
                                           (dn-op '(:cc isa.x86::cmp.r/m32.imm32 isa.x86::cmova.r64.r/m64)
                                                  (dn-op 'isa.x86::and.r/m32.imm32 rn '(:leaf #x7FFFFFFF))
                                                  '(:leaf #x7F800000) rn '(:leaf #x7FC00000)))))
                         (cons "shl-raw-float"
                               (list (cons '(:rf isel::vreg isa.a64::rd)
                                           (dn-op 'isa.x86::shl.r/m64.imm8 rn '(:leaf 1)))))
                         (cons "sub-raw-float"
                               (list (cons '(:rf isel::vreg isa.a64::rd)
                                           (dn-op 'isa.x86::sub.r/m64.r64 rn rm))))))
        (multiple-value-bind (fz word dn) (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp (cdr bad))
          (unless (and (= fz 0) (= word 0) (= dn 0))
            (error "fp_ftz_dn_fcmp: ~A was not rejected: fz=#x~X word=#x~X dn=#x~X" (car bad) fz word dn)))))
    ;; 13. Lane shuffle (PSHUFD) -> :move (not unwrapped by ftz-unwrap-move) + fmul-advsimd-elt-fp-simd -> fz+dn
    (let* ((shuf (dn-op 'isa.x86::pshufd.xmm.xmm/m128.imm8 rm '(:leaf #xAA)))
           (elt-mul (dn-op 'isa.x86::mulps.xmm.xmm/m128 rn shuf))
           (elt-trap (dn-op 'isa.x86::cmpps.xmm.xmm/m128.imm8 elt-mul elt-mul '(:leaf 3))))
      (unless (and (eq (ftz-tile-equivariant-kind 'isa.x86::pshufd.xmm.xmm/m128.imm8) :move)
                   (equal (ftz-unwrap-move shuf) shuf))
        (error "fp_ftz_dn_fcmp: pshufd should be :move and not unwrapped"))
      (multiple-value-bind (fz word dn)
          (seeded-dyn-ftz-info 'isa.a64::a64 a64-grp
                               (list (cons '(:rf isel::vreg isa.a64::rd) elt-mul)
                                     (cons '(:trap) elt-trap)))
        (unless (and (= fz #x01000000) (= word #x9FC0) (= dn #x02000000))
          (error "fp_ftz_dn_fcmp: fmul-advsimd-elt got fz=#x~X word=#x~X dn=#x~X" fz word dn)))))

  (defparameter *dn-fcmp-plans*
    (let* ((rn '(:leaf (:rf isel::vreg isa.a64::rn)))
           (rm '(:leaf (:rf isel::vreg isa.a64::rm)))
           (ra '(:leaf (:rf isel::vreg isa.a64::ra)))
           (addps (dn-op 'isa.x86::addps.xmm.xmm/m128 rn rm))
           (addpd (dn-op 'isa.x86::addpd.xmm.xmm/m128 rn rm))
           (subps (dn-op 'isa.x86::subps.xmm.xmm/m128 rn rm))
           (mulps (dn-op 'isa.x86::mulps.xmm.xmm/m128 rn rm))
           (addss (dn-op '(:xmm isa.x86::addss.xmm.xmm/m32) rn rm))
           (mulss (dn-op '(:xmm isa.x86::mulss.xmm.xmm/m32) rn rm))
           (fmaddss (dn-op '(:xmm isa.x86::vfmadd213ss.xmm.xmm.xmm/m32) rn rm ra))
           (shuf-e2 (dn-op 'isa.x86::pshufd.xmm.xmm/m128.imm8 rm '(:leaf #xAA)))
           (elt-mul (dn-op 'isa.x86::mulps.xmm.xmm/m128 rn shuf-e2)))
      (list
       ;; FADD.4S/2D (Q=1): :STATIC + (:TRAP) unordered-NaN self-check
       (list 'isa.a64::fadd-advsimd
             (list 1 '((= isa.a64::q 1)
                       (core:seed isel::fpcr 24 1 0)
                       (core:seed isel::fpcr 25 1 0)
                       (core:seed isel::fpcr 22 2 0))
                   (list (cons '(:rf isel::vreg isa.a64::rd)
                               (list :static '(= isa.a64::sz 0) addps addpd))
                         (cons '(:trap)
                               (list :static '(= isa.a64::sz 0)
                                     (dn-op 'isa.x86::cmpps.xmm.xmm/m128.imm8 addps addps '(:leaf 3))
                                     (dn-op 'isa.x86::cmppd.xmm.xmm/m128.imm8 addpd addpd '(:leaf 3)))))
                   nil))
       ;; FSUB.4S (Q=1, sz=0): real DN=1 seed (expect bit 25 = 1) + (:TRAP) unordered-NaN self-check
       (list 'isa.a64::fsub-advsimd
             (list 1 '((= isa.a64::q 1) (= isa.a64::sz 0)
                       (core:seed isel::fpcr 24 1 0)
                       (core:seed isel::fpcr 25 1 1)
                       (core:seed isel::fpcr 22 2 0))
                   (list (cons '(:rf isel::vreg isa.a64::rd) subps)
                         (cons '(:trap) (dn-op 'isa.x86::cmpps.xmm.xmm/m128.imm8 subps subps '(:leaf 3))))
                   nil))
       ;; FMUL.4S (Q=1, sz=0): (:TRAP) unordered-NaN self-check
       (list 'isa.a64::fmul-advsimd-vec
             (list 1 '((= isa.a64::q 1) (= isa.a64::sz 0)
                       (core:seed isel::fpcr 24 1 0)
                       (core:seed isel::fpcr 25 1 0)
                       (core:seed isel::fpcr 22 2 0))
                   (list (cons '(:rf isel::vreg isa.a64::rd) mulps)
                         (cons '(:trap) (dn-op 'isa.x86::cmpps.xmm.xmm/m128.imm8 mulps mulps '(:leaf 3))))
                   nil))
       ;; FCMP Sn, Sm (ftype=0): FZ-only seeded FP compare writing NZCV
       (list 'isa.a64::fcmp-float-reg
             (list 1 '((= isa.a64::ftype 0) (core:seed isel::fpcr 24 1 0))
                   (list (cons '(:slot isel::nzcv 4) (make-fcmp-f32-plan rn rm)))
                   nil))
       ;; FCMP Sn, #0.0 (ftype=0): FZ-only seeded FP compare writing NZCV
       (list 'isa.a64::fcmp-float-zero
             (list 1 '((= isa.a64::ftype 0) (core:seed isel::fpcr 24 1 0))
                   (list (cons '(:slot isel::nzcv 4) (make-fcmp-f32-plan rn '(:leaf 0))))
                   nil))
       ;; FCMPE Sn, Sm (ftype=0)
       (list 'isa.a64::fcmpe-float-reg
             (list 1 '((= isa.a64::ftype 0) (core:seed isel::fpcr 24 1 0))
                   (list (cons '(:slot isel::nzcv 4) (make-fcmp-f32-plan rn rm)))
                   nil))
       ;; FCMPE Sn, #0.0 (ftype=0)
       (list 'isa.a64::fcmpe-float-zero
             (list 1 '((= isa.a64::ftype 0) (core:seed isel::fpcr 24 1 0))
                   (list (cons '(:slot isel::nzcv 4) (make-fcmp-f32-plan rn '(:leaf 0))))
                   nil))
       ;; FADD Sd, Sn, Sm (ftype=0): scalar FP + integer magnitude NaN (:trap)
       (list 'isa.a64::fadd-float
             (list 1 '((= isa.a64::ftype 0)
                       (core:seed isel::fpcr 24 1 0)
                       (core:seed isel::fpcr 25 1 0)
                       (core:seed isel::fpcr 22 2 0))
                   (list (cons '(:rf isel::vreg isa.a64::rd) addss)
                         (cons '(:trap) (make-scalar-f32-nan-trap addss)))
                   nil))
       ;; FMUL Sd, Sn, Sm (ftype=0): scalar FP + integer magnitude NaN (:trap)
       (list 'isa.a64::fmul-float
             (list 1 '((= isa.a64::ftype 0)
                       (core:seed isel::fpcr 24 1 0)
                       (core:seed isel::fpcr 25 1 0)
                       (core:seed isel::fpcr 22 2 0))
                   (list (cons '(:rf isel::vreg isa.a64::rd) mulss)
                         (cons '(:trap) (make-scalar-f32-nan-trap mulss)))
                   nil))
       ;; FMADD Sd, Sn, Sm, Sa (ftype=0): scalar FMA + integer magnitude NaN (:trap)
       (list 'isa.a64::fmadd-float
             (list 1 '((= isa.a64::ftype 0)
                       (core:seed isel::fpcr 24 1 0)
                       (core:seed isel::fpcr 25 1 0)
                       (core:seed isel::fpcr 22 2 0))
                   (list (cons '(:rf isel::vreg isa.a64::rd) fmaddss)
                         (cons '(:trap) (make-scalar-f32-nan-trap fmaddss)))
                   nil))
       ;; FMUL Vd.4S, Vn.4S, Vm.S[2] (Q=1, sz=0, H=1, L=0, M=0): PSHUFD lane broadcast + MULPS + CMPPS (:trap)
       (list 'isa.a64::fmul-advsimd-elt-fp-simd
             (list 1 '((= isa.a64::q 1) (= isa.a64::sz 0) (= isa.a64::h 1) (= isa.a64::l 0) (= isa.a64::m 0)
                       (core:seed isel::fpcr 24 1 0)
                       (core:seed isel::fpcr 25 1 0)
                       (core:seed isel::fpcr 22 2 0))
                   (list (cons '(:rf isel::vreg isa.a64::rd) elt-mul)
                         (cons '(:trap) (dn-op 'isa.x86::cmpps.xmm.xmm/m128.imm8 elt-mul elt-mul '(:leaf 3))))
                   nil))))))

;;; ---- C-side MXCSR verification probe and real a64-execute fallback ----------------------------

(declaim (type u32 *c-one* *c-eps* *c-sub1* *c-sub2* *interp-calls* *interp-saw-reset* *fails*))
(defparameter *c-one* #x3F800000)
(defparameter *c-eps* #x33C00000)
(defparameter *c-sub1* #x00400000)
(defparameter *c-sub2* #x00200000)
(defparameter *interp-calls* 0)
(defparameter *interp-saw-reset* 0)
(defparameter *fails* 0)

(defun dn-check (ok label)
  (declare (type string label))
  (unless ok
    (setq *fails* (+ *fails* 1))
    (host-write-string "FAIL: ") (host-write-string label) (host-newline))
  nil)

(defun c-host-is-reset-p ()
  (let ((rne (f32-bits (+ (bits-f32 *c-one*) (bits-f32 *c-eps*))))
        (sub (f32-bits (+ (bits-f32 *c-sub1*) (bits-f32 *c-sub2*)))))
    (declare (type u32 rne sub))
    (if (and (= rne #x3F800001) (= sub #x00600000)) 1 0)))

(define-entry dn-test-step "dn_test_step" (cpu insn)
  (declare (type isa.a64::a64 cpu) (type u32 insn))
  (setq *interp-calls* (+ *interp-calls* 1))
  (when (= (c-host-is-reset-p) 1)
    (setq *interp-saw-reset* (+ *interp-saw-reset* 1)))
  (isa.a64::a64-execute cpu insn)
  0)

(defun rec-step-address (insn)
  (declare (type u32 insn) (ignore insn))
  (entry-address dn-test-step))

(define-rec-emitters :a64 :isa isa.a64::a64 :prefix rec :decode isa.a64::a64-decode :plans *dn-fcmp-plans* :step (rec-step-address insn))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.a64 :rec))

;;; ---- Helpers: block compiler & differential runner --------------------------------------------

(defhost host-code-run ((entry u32) (cpu a64)) u32
  (declare (ignore entry cpu))
  0)

(defun pack4 (w0 w1 w2 w3)
  (declare (type u32 w0 w1 w2 w3))
  (logior w0 (ash w1 32) (ash w2 64) (ash w3 96)))

(defun fp-lane (v k)
  (declare (type u128 v) (type u32 k))
  (ldb (byte 32 (* 32 k)) v))

(defun make-fadd-4s (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x4E20D400 (ash rm 16) (ash rn 5) rd))

(defun make-fsub-4s (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x4EA0D400 (ash rm 16) (ash rn 5) rd))

(defun make-fmul-4s (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x6E20DC00 (ash rm 16) (ash rn 5) rd))

(defun make-fcmp-s (rn rm)
  (declare (type u32 rn rm))
  (logior #x1E202000 (ash rm 16) (ash rn 5)))

(defun make-fcmp-s-zero (rn)
  (declare (type u32 rn))
  (logior #x1E202008 (ash rn 5)))

(defun make-fcmpe-s (rn rm)
  (declare (type u32 rn rm))
  (logior #x1E202010 (ash rm 16) (ash rn 5)))

(defun make-fcmpe-s-zero (rn)
  (declare (type u32 rn))
  (logior #x1E202018 (ash rn 5)))

(defun make-fadd-s (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x1E202800 (ash rm 16) (ash rn 5) rd))

(defun make-fmul-s (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x1E200800 (ash rm 16) (ash rn 5) rd))

(defun make-fmadd-s (rd rn rm ra)
  (declare (type u32 rd rn rm ra))
  (logior #x1F000000 (ash rm 16) (ash ra 10) (ash rn 5) rd))

(defun make-fmul-4s-elt2 (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x4F809800 (ash rm 16) (ash rn 5) rd))

(declaim (type a64 *cpu-jit* *cpu-ref*) (type u32 *blk-entry*))
(defvar *cpu-jit* (make-a64))
(defvar *cpu-ref* (make-a64))
(defparameter *blk-entry* 0)

(defun compile-one (insn)
  (declare (type u32 insn))
  (rec-begin)
  (rec-vbegin-block)
  (dotimes (g *rec-gprs*) (setf (aref *rec-alias* g) 255 (aref *rec-uses* g) 0))
  (setq *rec-temps-max* 0 *rec-chain* 0 *rec-insn-pc* #x100)
  (unless (rec-native insn nil)
    (dn-check nil "compile-one pass1 not native"))
  (rec-choose-vhot)
  (setq *blk-entry* (rec-emit-prologue))
  (rec-begin-insn)
  (setq *rec-insn-pc* #x100 *rec-insn-index* 0 *rec-insn-word* insn)
  (unless (rec-native insn t)
    (dn-check nil "compile-one pass2 not native"))
  (rec-emit-end #x104 1 nil)
  (+ (host-code-commit *rec-code* *rec-pos*) *blk-entry*))

(defun diff-vec (entry insn fpcr v1 v2 want-calls label)
  (declare (type u32 entry insn fpcr want-calls) (type u128 v1 v2) (type string label))
  (setf (a64-fpcr *cpu-jit*) fpcr (a64-fpcr *cpu-ref*) fpcr
        (a64-fpsr *cpu-jit*) 0 (a64-fpsr *cpu-ref*) 0
        (aref (a64-v *cpu-jit*) 1) v1 (aref (a64-v *cpu-ref*) 1) v1
        (aref (a64-v *cpu-jit*) 2) v2 (aref (a64-v *cpu-ref*) 2) v2
        (aref (a64-v *cpu-jit*) 3) 0 (aref (a64-v *cpu-ref*) 3) 0)
  (setq *interp-calls* 0 *interp-saw-reset* 0)
  (let* ((ran (host-code-run entry *cpu-jit*))
         (c-ok (c-host-is-reset-p)))
    (declare (type u32 ran c-ok))
    (a64-execute *cpu-ref* insn)
    (let ((vj (aref (a64-v *cpu-jit*) 3))
          (vr (aref (a64-v *cpu-ref*) 3)))
      (declare (type u128 vj vr))
      (dn-check (and (= ran 1) (= c-ok 1)
                     (= *interp-calls* want-calls)
                     (= *interp-saw-reset* want-calls)
                     (= vj vr))
                label)
      vj)))

(defun diff-scalar3 (entry insn fpcr a b c want-calls label)
  (declare (type u32 entry insn fpcr a b c want-calls) (type string label))
  (setf (a64-fpcr *cpu-jit*) fpcr (a64-fpcr *cpu-ref*) fpcr
        (a64-fpsr *cpu-jit*) 0 (a64-fpsr *cpu-ref*) 0
        (aref (a64-v *cpu-jit*) 1) a (aref (a64-v *cpu-ref*) 1) a
        (aref (a64-v *cpu-jit*) 2) b (aref (a64-v *cpu-ref*) 2) b
        (aref (a64-v *cpu-jit*) 4) c (aref (a64-v *cpu-ref*) 4) c
        (aref (a64-v *cpu-jit*) 3) 0 (aref (a64-v *cpu-ref*) 3) 0)
  (setq *interp-calls* 0 *interp-saw-reset* 0)
  (let* ((ran (host-code-run entry *cpu-jit*))
         (c-ok (c-host-is-reset-p)))
    (declare (type u32 ran c-ok))
    (a64-execute *cpu-ref* insn)
    (let ((vj (aref (a64-v *cpu-jit*) 3))
          (vr (aref (a64-v *cpu-ref*) 3)))
      (declare (type u128 vj vr))
      (dn-check (and (= ran 1) (= c-ok 1)
                     (= *interp-calls* want-calls)
                     (= *interp-saw-reset* want-calls)
                     (= vj vr))
                label)
      (fp-lane vj 0))))

(defun diff-fcmp (entry insn fpcr a b label)
  (declare (type u32 entry insn fpcr a b) (type string label))
  (setf (a64-fpcr *cpu-jit*) fpcr (a64-fpcr *cpu-ref*) fpcr
        (a64-fpsr *cpu-jit*) 0 (a64-fpsr *cpu-ref*) 0
        (a64-nzcv *cpu-jit*) #xF (a64-nzcv *cpu-ref*) #xF
        (aref (a64-v *cpu-jit*) 1) a (aref (a64-v *cpu-ref*) 1) a
        (aref (a64-v *cpu-jit*) 2) b (aref (a64-v *cpu-ref*) 2) b)
  (setq *interp-calls* 0 *interp-saw-reset* 0)
  (let* ((ran (host-code-run entry *cpu-jit*))
         (c-ok (c-host-is-reset-p)))
    (declare (type u32 ran c-ok))
    (a64-execute *cpu-ref* insn)
    (let ((nj (a64-nzcv *cpu-jit*))
          (nr (a64-nzcv *cpu-ref*)))
      (declare (type u32 nj nr))
      (dn-check (and (= ran 1) (= c-ok 1) (= *interp-calls* 0) (= nj nr)) label)
      nj)))

(defun run-tests ()
  (let* ((fadd-insn (make-fadd-4s 3 1 2))
         (fsub-insn (make-fsub-4s 3 1 2))
         (fmul-insn (make-fmul-4s 3 1 2))
         (fcmp-reg-insn (make-fcmp-s 1 2))
         (fcmp-zero-insn (make-fcmp-s-zero 1))
         (fcmpe-reg-insn (make-fcmpe-s 1 2))
         (fcmpe-zero-insn (make-fcmpe-s-zero 1))
         (fadd-s-insn (make-fadd-s 3 1 2))
         (fmul-s-insn (make-fmul-s 3 1 2))
         (fmadd-s-insn (make-fmadd-s 3 1 2 4))
         (fmul-elt-insn (make-fmul-4s-elt2 3 1 2))
         (e-fadd (compile-one fadd-insn))
         (e-fsub (compile-one fsub-insn))
         (e-fmul (compile-one fmul-insn))
         (e-fcmp-reg (compile-one fcmp-reg-insn))
         (e-fcmp-zero (compile-one fcmp-zero-insn))
         (e-fcmpe-reg (compile-one fcmpe-reg-insn))
         (e-fcmpe-zero (compile-one fcmpe-zero-insn))
         (e-fadd-s (compile-one fadd-s-insn))
         (e-fmul-s (compile-one fmul-s-insn))
         (e-fmadd-s (compile-one fmadd-s-insn))
         (e-fmul-elt (compile-one fmul-elt-insn)))
    (declare (type u32 fadd-insn fsub-insn fmul-insn fcmp-reg-insn fcmp-zero-insn fcmpe-reg-insn fcmpe-zero-insn
                   fadd-s-insn fmul-s-insn fmadd-s-insn fmul-elt-insn
                   e-fadd e-fsub e-fmul e-fcmp-reg e-fcmp-zero e-fcmpe-reg e-fcmpe-zero
                   e-fadd-s e-fmul-s e-fmadd-s e-fmul-elt))
    ;; Test both FPCR = #x03000000 (DN=1|FZ=1) and FPCR = #x01000000 (DN=0|FZ=1)
    (dotimes (mode 2)
      (let ((fpcr (if (= mode 0) #x03000000 #x01000000)))
        (declare (type u32 fpcr))
        ;; 1. Normal values: 1.5 + 2.25 = 3.75 (#x40700000), -3.0 + 1.0 = -2.0 (#xC0000000) -> 0 traps
        (let ((v (diff-vec e-fadd fadd-insn fpcr
                           (pack4 #x3FC00000 #xC0400000 #x3F800000 #x40000000)
                           (pack4 #x40100000 #x3F800000 #x3F800000 #x40400000)
                           0 "fadd normal")))
          (declare (type u128 v))
          (dn-check (and (= (fp-lane v 0) #x40700000) (= (fp-lane v 1) #xC0000000)) "fadd normal bits"))
        ;; 2. Subnormal inputs (DAZ): +sub + +sub -> +0.0, -sub + -sub -> -0.0 -> 0 traps
        (let ((v (diff-vec e-fadd fadd-insn fpcr
                           (pack4 #x00400000 #x80400000 #x00000001 #x80000001)
                           (pack4 #x00200000 #x80200000 #x00000001 #x80000001)
                           0 "fadd DAZ subnormals")))
          (declare (type u128 v))
          (dn-check (and (= (fp-lane v 0) #x00000000) (= (fp-lane v 1) #x80000000)) "fadd DAZ bits"))
        ;; 3. Tiny underflowing outputs (FTZ): min_normal * 0.5 -> +0.0, -min_normal * 0.5 -> -0.0 -> 0 traps
        (let ((v (diff-vec e-fmul fmul-insn fpcr
                           (pack4 #x00800000 #x80800000 #x00800000 #x80800000)
                           (pack4 #x3F000000 #x3F000000 #x3E800000 #x3E800000)
                           0 "fmul FTZ underflow")))
          (declare (type u128 v))
          (dn-check (and (= (fp-lane v 0) #x00000000) (= (fp-lane v 1) #x80000000)) "fmul FTZ bits"))
        ;; 4. 0 * Inf -> #x7FC00000 (traps to interpreter with reset MXCSR -> default NaN)
        (let ((v (diff-vec e-fmul fmul-insn fpcr
                           (pack4 #x00000000 #x3F800000 #x40000000 #x40400000)
                           (pack4 #x7F800000 #x3F800000 #x40000000 #x40400000)
                           1 "fmul 0*Inf traps")))
          (declare (type u128 v))
          (dn-check (= (fp-lane v 0) #x7FC00000) "fmul 0*Inf default NaN"))
        ;; 5. qNaN input (#x7FC12345): DN=1 -> #x7FC00000, DN=0 -> #x7FC12345 (preserved payload)
        (let* ((v (diff-vec e-fadd fadd-insn fpcr
                            (pack4 #x7FC12345 #x3F800000 #x3F800000 #x3F800000)
                            (pack4 #x3F800000 #x3F800000 #x3F800000 #x3F800000)
                            1 "fadd qNaN traps"))
               (want (if (= mode 0) #x7FC00000 #x7FC12345)))
          (declare (type u128 v) (type u32 want))
          (dn-check (= (fp-lane v 0) want) "fadd qNaN DN vs payload"))
        ;; 6. sNaN input (#x7F812345): DN=1 -> #x7FC00000, DN=0 -> #x7FC12345 (quieted payload)
        (let* ((v (diff-vec e-fadd fadd-insn fpcr
                            (pack4 #x7F812345 #x3F800000 #x3F800000 #x3F800000)
                            (pack4 #x3F800000 #x3F800000 #x3F800000 #x3F800000)
                            1 "fadd sNaN traps"))
               (want (if (= mode 0) #x7FC00000 #x7FC12345)))
          (declare (type u128 v) (type u32 want))
          (dn-check (= (fp-lane v 0) want) "fadd sNaN DN vs quieted"))
        ;; 7. fcmp / fcmpe NZCV exact across <, =, >, unordered, +0.0 == -0.0, subnormal vs 0.0 (DAZ=1)
        (let ((n-lt (diff-fcmp e-fcmp-reg fcmp-reg-insn fpcr #x3F800000 #x40000000 "fcmp <"))
              (n-eq (diff-fcmp e-fcmp-reg fcmp-reg-insn fpcr #x40000000 #x40000000 "fcmp ="))
              (n-gt (diff-fcmp e-fcmp-reg fcmp-reg-insn fpcr #x40400000 #x40000000 "fcmp >"))
              (n-un (diff-fcmp e-fcmp-reg fcmp-reg-insn fpcr #x7FC12345 #x3F800000 "fcmp unord"))
              (n-pm (diff-fcmp e-fcmp-reg fcmp-reg-insn fpcr #x00000000 #x80000000 "fcmp +0==-0"))
              (n-dz (diff-fcmp e-fcmp-reg fcmp-reg-insn fpcr #x00400000 #x00000000 "fcmp sub==0 DAZ"))
              (n-z0 (diff-fcmp e-fcmp-zero fcmp-zero-insn fpcr #x80400000 0 "fcmp #0 -sub==0 DAZ"))
              (n-z1 (diff-fcmp e-fcmp-zero fcmp-zero-insn fpcr #x7F812345 0 "fcmp #0 sNaN"))
              (e-lt (diff-fcmp e-fcmpe-reg fcmpe-reg-insn fpcr #xBF800000 #x3F800000 "fcmpe <"))
              (e-un (diff-fcmp e-fcmpe-reg fcmpe-reg-insn fpcr #x3F800000 #x7FC00001 "fcmpe unord"))
              (e-z0 (diff-fcmp e-fcmpe-zero fcmpe-zero-insn fpcr #x00000001 0 "fcmpe #0 sub==0 DAZ")))
          (declare (type u32 n-lt n-eq n-gt n-un n-pm n-dz n-z0 n-z1 e-lt e-un e-z0))
          (dn-check (and (= n-lt #b1000) (= n-eq #b0110) (= n-gt #b0010) (= n-un #b0011)
                         (= n-pm #b0110) (= n-dz #b0110) (= n-z0 #b0110) (= n-z1 #b0011)
                         (= e-lt #b1000) (= e-un #b0011) (= e-z0 #b0110))
                    "fcmp/fcmpe NZCV exact")
          (host-write-string "fpcr=") (host-write-hex fpcr 8)
          (host-write-string ": fcmp=(lt=") (host-write-hex n-lt 1)
          (host-write-string ",eq=") (host-write-hex n-eq 1)
          (host-write-string ",gt=") (host-write-hex n-gt 1)
          (host-write-string ",un=") (host-write-hex n-un 1)
          (host-write-string ",pm0=") (host-write-hex n-pm 1)
          (host-write-string ",daz=") (host-write-hex n-dz 1)
          (host-write-string ",z0=") (host-write-hex n-z0 1)
          (host-write-string ") ok=1") (host-newline))
        ;; 7b. Scalar FP (fadd-float, fmul-float, fmadd-float) + lane-shuffle fmul-advsimd-elt-fp-simd
        (let* ((sa-norm (diff-scalar3 e-fadd-s fadd-s-insn fpcr #x3FC00000 #x40100000 0 0 "fadd-s normal"))
               (sa-daz  (diff-scalar3 e-fadd-s fadd-s-insn fpcr #x00400000 #x00200000 0 0 "fadd-s DAZ"))
               (sa-nan  (diff-scalar3 e-fadd-s fadd-s-insn fpcr #x7FC12345 #x3F800000 0 1 "fadd-s qNaN traps"))
               (sm-ftz  (diff-scalar3 e-fmul-s fmul-s-insn fpcr #x00800000 #x3F000000 0 0 "fmul-s FTZ"))
               (sm-nan  (diff-scalar3 e-fmul-s fmul-s-insn fpcr #x00000000 #x7F800000 0 1 "fmul-s 0*Inf traps"))
               (sf-norm (diff-scalar3 e-fmadd-s fmadd-s-insn fpcr #x3FC00000 #x40000000 #x3F800000 0 "fmadd-s normal"))
               (sf-daz  (diff-scalar3 e-fmadd-s fmadd-s-insn fpcr #x00400000 #x40000000 #x00200000 0 "fmadd-s DAZ"))
               (sf-nan  (diff-scalar3 e-fmadd-s fmadd-s-insn fpcr #x00000000 #x7F800000 #x3F800000 1 "fmadd-s 0*Inf+1 traps"))
               (want-qn (if (= mode 0) #x7FC00000 #x7FC12345)))
          (declare (type u32 sa-norm sa-daz sa-nan sm-ftz sm-nan sf-norm sf-daz sf-nan want-qn))
          (dn-check (and (= sa-norm #x40700000) (= sa-daz #x00000000) (= sa-nan want-qn)
                         (= sm-ftz #x00000000) (= sm-nan #x7FC00000)
                         (= sf-norm #x40800000) (= sf-daz #x00000000) (= sf-nan #x7FC00000))
                    "scalar-fp bits"))
        (let ((ve-norm (diff-vec e-fmul-elt fmul-elt-insn fpcr
                                 (pack4 #x3FC00000 #x40000000 #x00800000 #x80800000)
                                 (pack4 #x3F800000 #x40400000 #x3F000000 #x40800000)
                                 0 "fmul-elt normal+FTZ"))
              (ve-nan  (diff-vec e-fmul-elt fmul-elt-insn fpcr
                                 (pack4 #x00000000 #x3F800000 #x40000000 #x40400000)
                                 (pack4 #x3F800000 #x3F800000 #x7F800000 #x3F800000)
                                 1 "fmul-elt 0*Inf traps")))
          (declare (type u128 ve-norm ve-nan))
          (dn-check (and (= (fp-lane ve-norm 0) #x3F400000)
                         (= (fp-lane ve-norm 1) #x3F800000)
                         (= (fp-lane ve-norm 2) #x00000000)
                         (= (fp-lane ve-norm 3) #x80000000)
                         (= (fp-lane ve-nan 0) #x7FC00000))
                    "fmul-elt bits")
          (host-write-string "scalar+elt fpcr=") (host-write-hex fpcr 8)
          (host-write-string ": ok=1") (host-newline))))

    ;; 8. Real DN=1 seed (fsub-advsimd with expect bit 25 = 1): 0 traps on non-NaN, 1 trap on Inf-Inf
    (let ((v-norm (diff-vec e-fsub fsub-insn #x03000000
                            (pack4 #x40700000 #x40000000 #x3F800000 #x40400000)
                            (pack4 #x3FC00000 #x3F800000 #x3F800000 #x40000000)
                            0 "dn1-seed fsub normal"))
          (v-daz (diff-vec e-fsub fsub-insn #x03000000
                           (pack4 #x00400000 #x80400000 #x00000001 #x80000001)
                           (pack4 #x80200000 #x00200000 #x00000001 #x80000001)
                           0 "dn1-seed fsub DAZ"))
          (v-nan (diff-vec e-fsub fsub-insn #x03000000
                           (pack4 #x7F800000 #x3F800000 #x3F800000 #x3F800000)
                           (pack4 #x7F800000 #x3F800000 #x3F800000 #x3F800000)
                           1 "dn1-seed fsub Inf-Inf traps")))
      (declare (type u128 v-norm v-daz v-nan))
      (dn-check (and (= (fp-lane v-norm 0) #x40100000)
                     (= (fp-lane v-daz 0) #x00000000)
                     (= (fp-lane v-daz 1) #x80000000)
                     (= (fp-lane v-nan 0) #x7FC00000))
                "dn1-seed fsub bits")
      (host-write-string "dn1-seed: ok=1") (host-newline))

    ;; 9. Inline trap mode (*rec-tcold-on* = 0) under FPCR = DN=1|FZ=1: DAZ/FTZ stays live on fast path,
    ;;    and NaN slow path restores reset MXCSR before calling interpreter
    (setq *rec-tcold-on* 0)
    (let* ((e-fadd-in (compile-one fadd-insn))
           (e-fmul-in (compile-one fmul-insn)))
      (declare (type u32 e-fadd-in e-fmul-in))
      (setq *rec-tcold-on* 1)
      (let ((v-daz (diff-vec e-fadd-in fadd-insn #x03000000
                             (pack4 #x00400000 #x80400000 #x00000001 #x80000001)
                             (pack4 #x00200000 #x80200000 #x00000001 #x80000001)
                             0 "inline-trap fadd DAZ"))
            (v-ftz (diff-vec e-fmul-in fmul-insn #x03000000
                             (pack4 #x00800000 #x80800000 #x00800000 #x80800000)
                             (pack4 #x3F000000 #x3F000000 #x3E800000 #x3E800000)
                             0 "inline-trap fmul FTZ"))
            (v-nan (diff-vec e-fmul-in fmul-insn #x03000000
                             (pack4 #x00000000 #x3F800000 #x40000000 #x40400000)
                             (pack4 #x7F800000 #x3F800000 #x40000000 #x40400000)
                             1 "inline-trap fmul 0*Inf traps")))
        (declare (type u128 v-daz v-ftz v-nan))
        (dn-check (and (= (fp-lane v-daz 0) #x00000000) (= (fp-lane v-daz 1) #x80000000)
                       (= (fp-lane v-ftz 0) #x00000000) (= (fp-lane v-ftz 1) #x80000000)
                       (= (fp-lane v-nan 0) #x7FC00000))
                  "inline-trap DAZ/FTZ/NaN bits")
        (host-write-string "inline-trap: ok=1") (host-newline))))
  nil)

(define-entry main "main" ()
  (host-code-reset)
  (run-tests)
  (host-write-string "failures: ") (host-write-dec *fails*) (host-newline)
  *fails*)
#-ctil (main)
