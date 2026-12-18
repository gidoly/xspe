;;;; fpu.lisp - SM89 (Ada Lovelace) floating-point and Ada FP8 (F2FP) semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Floating-point arithmetic uses the normalized IEEE-754 primitives of
;;;; src/core/float.lisp and src/core/shade.lisp. Ada Lovelace FP8 (E4M3FN and
;;;; E5M2) conversions in F2FP round in Common Lisp over core bit operations.
;;;; Features outside the single-lane model (FSWZADD quad-shuffle, HFMA2-MMA
;;;; matrix FMA, F2IP, F2FP stochastic rounding .RS, E6M9, and tanh/RELU2
;;;; variants) raise :not-described cleanly.

(in-package :isa.nvsass)

;;; ---- rounding-mode and modifier helpers -----------------------------------

(defmacro defsm89-fn (name params &body body)
  "Define a hygienic, single-evaluation macro helper for SM89 instruction bodies."
  (when (stringp (car body)) (pop body))
  (loop while (and (consp (car body)) (eq (caar body) 'declare)) do (pop body))
  (let ((gs (mapcar (lambda (p) (gensym (symbol-name p))) params)))
    `(defmacro ,name ,gs
       (list 'let
             (list ,@(mapcar (lambda (p g) `(list ',p ,g)) params gs))
             ,@(mapcar (lambda (form) `',form) body)))))

;; Explicit 4-way dispatch wrappers so core macros always see literal keywords.
(defmacro sm89-fadd (fmt rnd a b)
  `(case ,rnd
     (0 (fadd ,fmt :rne ,a ,b))
     (1 (fadd ,fmt :rdn ,a ,b))
     (2 (fadd ,fmt :rup ,a ,b))
     (t (fadd ,fmt :rtz ,a ,b))))

(defmacro sm89-fmul (fmt rnd a b)
  `(case ,rnd
     (0 (fmul ,fmt :rne ,a ,b))
     (1 (fmul ,fmt :rdn ,a ,b))
     (2 (fmul ,fmt :rup ,a ,b))
     (t (fmul ,fmt :rtz ,a ,b))))

(defmacro sm89-ffma (fmt rnd a b c)
  `(case ,rnd
     (0 (ffma ,fmt :rne ,a ,b ,c))
     (1 (ffma ,fmt :rdn ,a ,b ,c))
     (2 (ffma ,fmt :rup ,a ,b ,c))
     (t (ffma ,fmt :rtz ,a ,b ,c))))

(defmacro sm89-fcvt (to-fmt from-fmt rnd a)
  `(case ,rnd
     (0 (fcvt ,to-fmt ,from-fmt :rne ,a))
     (1 (fcvt ,to-fmt ,from-fmt :rdn ,a))
     (2 (fcvt ,to-fmt ,from-fmt :rup ,a))
     (t (fcvt ,to-fmt ,from-fmt :rtz ,a))))

(defmacro sm89-fcvt-to-int (fmt rnd a lo hi)
  "Round3 float-to-int with explicit target range [LO, HI]."
  `(case ,rnd
     (0 (fcvt-to-int ,fmt :rne ,a ,lo ,hi))
     (1 (fcvt-to-int ,fmt :rdn ,a ,lo ,hi))
     (2 (fcvt-to-int ,fmt :rup ,a ,lo ,hi))
     (t (fcvt-to-int ,fmt :rtz ,a ,lo ,hi))))

(defmacro sm89-int-to-f (dst-fmt rnd i)
  `(case ,rnd
     (0 (int-to-f ,dst-fmt :rne ,i))
     (1 (int-to-f ,dst-fmt :rdn ,i))
     (2 (int-to-f ,dst-fmt :rup ,i))
     (t (int-to-f ,dst-fmt :rtz ,i))))

(defmacro sm89-fcmp (fmt cmp a b)
  "Evaluate 4-bit FCMP code CMP on FMT operands A and B as a 0/1 integer."
  `(case ,cmp
     (0  0)
     (1  (if (= (flt ,fmt ,a ,b) 1) 1 0))
     (2  (if (= (feq ,fmt ,a ,b) 1) 1 0))
     (3  (if (= (fle ,fmt ,a ,b) 1) 1 0))
     (4  (if (= (flt ,fmt ,b ,a) 1) 1 0))
     (5  (if (and (= (feq ,fmt ,a ,b) 0) (= (funord ,fmt ,a ,b) 0)) 1 0))
     (6  (if (= (fle ,fmt ,b ,a) 1) 1 0))
     (7  (if (= (funord ,fmt ,a ,b) 0) 1 0))
     (8  (if (= (funord ,fmt ,a ,b) 1) 1 0))
     (9  (if (or (= (flt ,fmt ,a ,b) 1) (= (funord ,fmt ,a ,b) 1)) 1 0))
     (10 (if (or (= (feq ,fmt ,a ,b) 1) (= (funord ,fmt ,a ,b) 1)) 1 0))
     (11 (if (or (= (fle ,fmt ,a ,b) 1) (= (funord ,fmt ,a ,b) 1)) 1 0))
     (12 (if (or (= (flt ,fmt ,b ,a) 1) (= (funord ,fmt ,a ,b) 1)) 1 0))
     (13 (if (= (feq ,fmt ,a ,b) 0) 1 0))
     (14 (if (or (= (fle ,fmt ,b ,a) 1) (= (funord ,fmt ,a ,b) 1)) 1 0))
     (t  1)))

(defsm89-fn sm89-bop (bop a b)
  "Combine 1-bit predicates A and B under 2-bit Bop (0=AND, 1=OR, 2=XOR)."
  ;; Callers guard (= bop 3) before binding sm89-bop so every branch is 1-bit.
  (case bop
    (0 (logand a b))
    (1 (logior a b))
    (t (logxor a b))))

(defsm89-fn sm89-scale-f32 (scale)
  "SM89 FMUL scale bits: 1=D8, 2=D4, 3=D2, 4=noscale, 5=M2, 6=M4, 7=M8."
  ;; Callers guard (= scale 0) so every branch returns a 32-bit float constant.
  (case scale
    (1 #x3e000000) ; 0.125
    (2 #x3e800000) ; 0.25
    (3 #x3f000000) ; 0.5
    (5 #x40000000) ; 2.0
    (6 #x40800000) ; 4.0
    (7 #x41000000) ; 8.0
    (t #x3f800000))) ; 1.0

(defsm89-fn sm89-check-reg64 (r)
  "Even non-R254 register (or RZ=255) check for 64-bit register pairs."
  (when (and (/= r 255) (or (= r 254) (= (bit-at r 0) 1)))
    (raise :illegal)))

;;; ---- single-precision floating point --------------------------------------

(defsm89-fn sm89-exec-fadd (ra-val b-raw ftz rnd sat rd)
  (let* ((a (sm89-daz :f32 ftz ra-val))
         (b (sm89-daz :f32 ftz b-raw))
         (r (sm89-ftz :f32 ftz (sm89-fadd :f32 rnd a b))))
    (set-reg gpr rd (if (= sat 1) (sm89-fsat :f32 r) r))))

(defmacro defsm89-fadd-form (name doc b-expr &optional cbuf-guard)
  `(defsm89 ,name (:doc ,doc)
     ,(let ((call `(sm89-exec-fadd (sm89-fmod :f32 (reg gpr ra) a-abs a-neg) ,b-expr ftz rnd sat rd)))
        (if cbuf-guard `(if (= cbuf-cx 1) (raise :not-described) ,call) call))))

(defsm89-fadd-form fadd-rr "FADD (register-register)"  (sm89-fmod :f32 (reg gpr rb) b-abs b-neg))
(defsm89-fadd-form fadd-ri "FADD (register-immediate)" imm)
(defsm89-fadd-form fadd-rc "FADD (register-cbuf)"      (sm89-fmod :f32 (cbuf cbuf-bank cbuf-offset) c-abs c-neg) t)
(defsm89-fadd-form fadd-ru "FADD (register-uniform)"   (sm89-fmod :f32 (reg ugpr (wrap 6 uc)) c-abs c-neg))
(defsm89-fadd-form fadd-ir "FADD (immediate-register)" imm)
(defsm89-fadd-form fadd-cr "FADD (cbuf-register)"      (sm89-fmod :f32 (cbuf cbuf-bank cbuf-offset) b-abs b-neg) t)
(defsm89-fadd-form fadd-ur "FADD (uniform-register)"   (sm89-fmod :f32 (reg ugpr (wrap 6 ub)) b-abs b-neg))

(defsm89-alu fmul (:doc "FMUL")
  (if (or (= scale 0) (and (= ftz 1) (= fmz 1)))
      (raise :illegal)
      (let* ((ftzp (logior ftz fmz))
             (a (sm89-daz :f32 ftzp (sm89-fmod :f32 op-a abs-a neg-a)))
             (b (sm89-daz :f32 ftzp (sm89-fmod :f32 op-b abs-b neg-b)))
             (prod (if (and (= fmz 1)
                            (or (fzero-p :f32 a) (fzero-p :f32 b)))
                       (ash (logxor (bit-at a 31) (bit-at b 31)) 31)
                       (sm89-fmul :f32 rnd a b)))
             (scaled (if (= scale 4)
                         prod
                         (if (and (= fmz 1) (fzero-p :f32 prod))
                             prod
                             (sm89-fmul :f32 rnd prod (sm89-scale-f32 scale)))))
             (r (sm89-ftz :f32 ftzp scaled)))
        (set-dst uni (if (= sat 1) (sm89-fsat :f32 r) r)))))

(defsm89-alu ffma (:doc "FFMA")
  (if (and (= ftz 1) (= fmz 1))
      (raise :illegal)
      (let* ((ftzp (logior ftz fmz))
             (a (sm89-daz :f32 ftzp (sm89-fmod :f32 op-a abs-a neg-a)))
             (b (sm89-daz :f32 ftzp (sm89-fmod :f32 op-b abs-b neg-b)))
             (c (sm89-daz :f32 ftzp (sm89-fmod :f32 op-c abs-c neg-c)))
             (acc (if (and (= fmz 1)
                           (or (fzero-p :f32 a) (fzero-p :f32 b)))
                      (sm89-fadd :f32 rnd (ash (logxor (bit-at a 31) (bit-at b 31)) 31) c)
                      (sm89-ffma :f32 rnd a b c)))
             (r (sm89-ftz :f32 ftzp acc)))
        (set-dst uni (if (= sat 1) (sm89-fsat :f32 r) r)))))

(defsm89-alu fmnmx (:doc "FMNMX")
  (if (= xorsign 1)
      (raise :not-described)
      (let* ((a (sm89-daz :f32 ftz (sm89-fmod :f32 op-a abs-a neg-a)))
             (b (sm89-daz :f32 ftz (sm89-fmod :f32 op-b abs-b neg-b)))
             (pp (pred-at uni pred-s pred-s-not))
             (res (if (and (= nan 1) (or (fnan-p :f32 a) (fnan-p :f32 b)))
                      (fdefault-nan :f32)
                      (if (= pp 1) (fmaxnum :f32 a b) (fminnum :f32 a b)))))
        (set-dst uni (sm89-ftz :f32 ftz res)))))

(defsm89-alu fset (:doc "FSET.BF")
  (if (= bop 3)
      (raise :illegal)
      (let* ((a (sm89-daz :f32 ftz (sm89-fmod :f32 op-a abs-a neg-a)))
             (b (sm89-daz :f32 ftz (sm89-fmod :f32 op-b abs-b neg-b)))
             (c (sm89-fcmp :f32 cmp a b))
             (pp (pred-at uni pred-s pred-s-not))
             (res (sm89-bop bop c pp)))
        (set-dst uni (if (= res 1) #x3f800000 0)))))

(defsm89-alu fsetp (:doc "FSETP")
  (if (= bop 3)
      (raise :illegal)
      (let* ((a (sm89-daz :f32 ftz (sm89-fmod :f32 op-a abs-a neg-a)))
             (b (sm89-daz :f32 ftz (sm89-fmod :f32 op-b abs-b neg-b)))
             (c (sm89-fcmp :f32 cmp a b))
             (pp (pred-at uni pred-s pred-s-not)))
        (set-pred-at uni pred-d  (sm89-bop bop c pp))
        (set-pred-at uni pred-dn (sm89-bop bop (logxor c 1) pp)))))

(defsm89-fn sm89-mufu-f32 (op x)
  "Single-precision MUFU multi-function unit operation OP (0..5, 8)."
  (case op
    (0 (fapprox :f32 :abs -204 (fcos :f32 x)))
    (1 (fapprox :f32 :abs -205 (fsin :f32 x)))
    (2 (fapprox :f32 :ulp 20 (fexp2 :f32 x)))
    (3 (fapprox :f32 :abs -220 (flog2 :f32 x)))
    (4 (fapprox :f32 :ulp 10 (fdiv :f32 :rne (fconst :f32 1.0) x)))
    (5 (fapprox :f32 :rel -229 (fdiv :f32 :rne (fconst :f32 1.0) (fsqrt :f32 :rne x))))
    (8 (fapprox :f32 :rel -230 (fsqrt :f32 :rne x)))
    (t 0)))

(defsm89-fn sm89-mufu-exec (mufuop width src hsel abs-b neg-b rd)
  (cond
    ((>= mufuop 10) (raise :illegal))
    ((= mufuop 9) (raise :not-described)) ; TANH
    ((= width 1)                          ; FP16 MUFU
     (cond
       ((or (= mufuop 6) (= mufuop 7) (> hsel 1)) (raise :illegal))
       (t (let* ((h (if (= hsel 1) (bit-field src 16 16) (wrap 16 src)))
                 (x16 (sm89-fmod :f16 h abs-b neg-b))
                 (y32 (sm89-mufu-f32 mufuop (fcvt :f32 :f16 :rne x16))))
            (set-reg gpr rd (wrap 32 (fcvt :f16 :f32 :rne y32)))))))
    ((or (= mufuop 6) (= mufuop 7))       ; RCP64H / RSQ64H
     (let* ((x64 (sm89-fmod :f64 (ash src 32) abs-b neg-b))
            (y64 (if (= mufuop 6)
                     (fapprox :f64 :none 0 (fdiv :f64 :rne (fconst :f64 1.0d0) x64))
                     (fapprox :f64 :none 0 (fdiv :f64 :rne (fconst :f64 1.0d0) (fsqrt :f64 :rne x64))))))
       (set-reg gpr rd (bit-field y64 32 32))))
    (t (set-reg gpr rd (sm89-mufu-f32 mufuop (sm89-fmod :f32 src abs-b neg-b))))))

(defmacro defsm89-unary-b (stem doc fn prefix-args &key pair-guard tail-args no-hsel no-hi)
  "Define -rr, -ir, -cr, and -ur SM89 forms forwarding B-operand to FN."
  (let ((rr (%sass128-sym stem "-RR"))
        (ir (%sass128-sym stem "-IR"))
        (cr (%sass128-sym stem "-CR"))
        (ur (%sass128-sym stem "-UR"))
        (hsel-arg (if no-hsel 0 'hsel)))
    `(progn
       (defsm89 ,rr (:doc ,(concatenate 'string doc " (register)"))
         ,@(when pair-guard `((when ,pair-guard (sm89-check-reg64 rb))))
         (,fn ,@prefix-args (reg gpr rb)
              ,@(unless no-hi (list (if pair-guard `(if (= rb 255) 0 (reg gpr (wrap 8 (+ rb 1)))) nil)))
              ,hsel-arg b-abs b-neg rd ,@tail-args))
       (defsm89 ,ir (:doc ,(concatenate 'string doc " (immediate)"))
         (,fn ,@prefix-args imm ,@(unless no-hi '(nil)) 0 0 0 rd ,@tail-args))
       (defsm89 ,cr (:doc ,(concatenate 'string doc " (cbuf)"))
         (if (= cbuf-cx 1)
             (raise :not-described)
             (,fn ,@prefix-args (cbuf cbuf-bank cbuf-offset)
                  ,@(unless no-hi (list (if pair-guard `(cbuf cbuf-bank (+ cbuf-offset 4)) nil)))
                  ,hsel-arg b-abs b-neg rd ,@tail-args)))
       (defsm89 ,ur (:doc ,(concatenate 'string doc " (uniform)"))
         ,(if pair-guard
              `(let ((u0 (wrap 6 ub)))
                 (,fn ,@prefix-args (reg ugpr u0)
                      ,@(unless no-hi `((if (= u0 63) 0 (reg ugpr (wrap 6 (+ u0 1))))))
                      ,hsel-arg b-abs b-neg rd ,@tail-args))
              `(,fn ,@prefix-args (reg ugpr (wrap 6 ub)) ,@(unless no-hi '(nil)) ,hsel-arg b-abs b-neg rd ,@tail-args))))))

(defsm89-unary-b mufu "MUFU" sm89-mufu-exec (mufuop width) :no-hi t)

;;; ---- double-precision floating point --------------------------------------

(defsm89-fn sm89-exec-dadd (a64 b64 rnd rd)
  (sm89-check-reg64 rd)
  (let ((r (sm89-fadd :f64 rnd a64 b64)))
    (set-reg gpr rd (wrap 32 r))
    (unless (= rd 255) (set-reg gpr (wrap 8 (+ rd 1)) (bit-field r 32 32)))))

(defmacro defsm89-f64-form (name doc exec-fn extra-args kind &optional reg2)
  "Define a 64-bit binary FP64 instruction form (DADD-* or DSETP-*)."
  (let* ((a-expr '(sm89-fmod :f64 (f64-pair (reg gpr ra) (reg gpr (wrap 8 (+ ra 1)))) a-abs a-neg))
         (b-expr (ecase kind
                   (:reg `(sm89-fmod :f64 (f64-pair (reg gpr ,reg2) (reg gpr (wrap 8 (+ ,reg2 1)))) c-abs c-neg))
                   (:imm '(ash imm 32))
                   (:cbuf '(sm89-fmod :f64 (f64-pair (cbuf cbuf-bank cbuf-offset) (cbuf cbuf-bank (+ cbuf-offset 4))) c-abs c-neg))
                   (:ugpr '(sm89-fmod :f64 (f64-pair (reg ugpr u0) (if (= u0 63) 0 (reg ugpr (wrap 6 (+ u0 1))))) c-abs c-neg))))
         (inner `(progn
                   (sm89-check-reg64 ra)
                   ,@(when (eq kind :reg) `((sm89-check-reg64 ,reg2)))
                   (,exec-fn ,a-expr ,b-expr ,@extra-args))))
    `(defsm89 ,name (:doc ,doc)
       ,(ecase kind
          (:cbuf `(if (= cbuf-cx 1) (raise :not-described) ,inner))
          (:ugpr `(let ((u0 (wrap 6 uc))) ,inner))
          ((:reg :imm) inner)))))

(defsm89-f64-form dadd-rr "DADD (register-register)"                       sm89-exec-dadd (rnd rd) :reg rc)
(defsm89-f64-form dadd-ri "DADD (register-immediate)"                      sm89-exec-dadd (rnd rd) :imm)
(defsm89-f64-form dadd-rc "DADD (register-cbuf)"                           sm89-exec-dadd (rnd rd) :cbuf)
(defsm89-f64-form dadd-ru "DADD (register-uniform)"                        sm89-exec-dadd (rnd rd) :ugpr)
(defsm89-f64-form dadd-ir "DADD (immediate-register, second operand in Rc)" sm89-exec-dadd (rnd rd) :reg rc)
(defsm89-f64-form dadd-cr "DADD (cbuf-register, second operand in Rc)"     sm89-exec-dadd (rnd rd) :reg rc)
(defsm89-f64-form dadd-ur "DADD (uniform-register, second operand in Rc)"  sm89-exec-dadd (rnd rd) :reg rc)

(defsm89-alu dmul (:doc "DMUL")
  (sm89-check-reg64 ra)
  (sm89-check-reg64 rd)
  (let* ((a (sm89-fmod :f64 (f64-pair op-a op-a-next) abs-a neg-a))
         (b (sm89-fmod :f64 (f64-pair op-b op-b-next) abs-b neg-b))
         (r (sm89-fmul :f64 rnd a b)))
    (set-dst uni (wrap 32 r))
    (set-dst-next uni (bit-field r 32 32))))

(defsm89-alu dfma (:doc "DFMA")
  (sm89-check-reg64 ra)
  (sm89-check-reg64 rd)
  (let* ((a (sm89-fmod :f64 (f64-pair op-a op-a-next) abs-a neg-a))
         (b (sm89-fmod :f64 (f64-pair op-b op-b-next) abs-b neg-b))
         (c (sm89-fmod :f64 (f64-pair op-c op-c-next) abs-c neg-c))
         (r (sm89-ffma :f64 rnd a b c)))
    (set-dst uni (wrap 32 r))
    (set-dst-next uni (bit-field r 32 32))))

(defsm89-fn sm89-exec-dsetp (a64 b64 cmp bop pred-s pred-s-not pred-d pred-dn)
  (cond
    ((= bop 3) (raise :illegal))
    ((or (= cmp 0) (= cmp 15)) (raise :not-described)) ; MIN / MAX modes
    (t (let ((c (sm89-fcmp :f64 cmp a64 b64))
             (pp (pred-at 0 pred-s pred-s-not)))
         (set-pred pred-d  (sm89-bop bop c pp))
         (set-pred pred-dn (sm89-bop bop (logxor c 1) pp))))))

(defsm89-f64-form dsetp-rr "DSETP (register-register)"  sm89-exec-dsetp (cmp bop pred-s pred-s-not pred-d pred-dn) :reg rb)
(defsm89-f64-form dsetp-ri "DSETP (register-immediate)" sm89-exec-dsetp (cmp bop pred-s pred-s-not pred-d pred-dn) :imm)
(defsm89-f64-form dsetp-rc "DSETP (register-cbuf)"      sm89-exec-dsetp (cmp bop pred-s pred-s-not pred-d pred-dn) :cbuf)
(defsm89-f64-form dsetp-ru "DSETP (register-uniform)"   sm89-exec-dsetp (cmp bop pred-s pred-s-not pred-d pred-dn) :ugpr)

;;; ---- scalar float/int conversions and rounding ----------------------------

(defmacro sm89-f2f-exec (srcfmt dstfmt ftz rnd lo hi hsel abs-b neg-b rd)
  (let ((g-sf (gensym "SF")) (g-df (gensym "DF")) (g-ftz (gensym "FTZ"))
        (g-rnd (gensym "RND")) (g-lo (gensym "LO"))
        (g-hsel (gensym "HSEL")) (g-abs (gensym "ABS")) (g-neg (gensym "NEG")) (g-rd (gensym "RD")))
    `(let ((,g-sf ,srcfmt) (,g-df ,dstfmt) (,g-ftz ,ftz) (,g-rnd ,rnd)
           (,g-lo ,lo) (,g-hsel ,hsel) (,g-abs ,abs-b) (,g-neg ,neg-b) (,g-rd ,rd))
       (cond
         ((or (= ,g-sf 4) (= ,g-df 5)) (raise :not-described)) ; E6M9
         ((and (= ,g-sf 1) (> ,g-hsel 1)) (raise :illegal))
         ((= ,g-sf ,g-df) (raise :illegal))
         ((= ,g-sf 1) ; :f16 -> :f32 / :f64
          (let* ((x16 (sm89-daz :f16 ,g-ftz (sm89-fmod :f16 (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo)) ,g-abs ,g-neg))))
            (case ,g-df
              (2 (set-reg gpr ,g-rd (sm89-ftz :f32 ,g-ftz (sm89-fcvt :f32 :f16 ,g-rnd x16))))
              (3 (sm89-check-reg64 ,g-rd)
                 (let ((r (sm89-fcvt :f64 :f16 ,g-rnd x16)))
                   (set-reg gpr ,g-rd (wrap 32 r))
                   (unless (= ,g-rd 255) (set-reg gpr (wrap 8 (+ ,g-rd 1)) (bit-field r 32 32)))))
              (t (raise :illegal)))))
         ((= ,g-sf 2) ; :f32 -> :f16 / :bf16 / :f64
          (let ((x32 (sm89-daz :f32 ,g-ftz (sm89-fmod :f32 ,g-lo ,g-abs ,g-neg))))
            (case ,g-df
              (1 (set-reg gpr ,g-rd (wrap 32 (sm89-ftz :f16 ,g-ftz (sm89-fcvt :f16 :f32 ,g-rnd x32)))))
              (4 (set-reg gpr ,g-rd (wrap 32 (sm89-ftz :bf16 ,g-ftz (sm89-fcvt :bf16 :f32 ,g-rnd x32)))))
              (3 (sm89-check-reg64 ,g-rd)
                 (let ((r (sm89-fcvt :f64 :f32 ,g-rnd x32)))
                   (set-reg gpr ,g-rd (wrap 32 r))
                   (unless (= ,g-rd 255) (set-reg gpr (wrap 8 (+ ,g-rd 1)) (bit-field r 32 32)))))
              (t (raise :illegal)))))
         ((= ,g-sf 3) ; :f64 -> :f16 / :f32
          (let ((x64 (sm89-fmod :f64 ,(if hi `(f64-pair ,g-lo ,hi) `(ash ,g-lo 32)) ,g-abs ,g-neg)))
            (case ,g-df
              (1 (set-reg gpr ,g-rd (wrap 32 (sm89-ftz :f16 ,g-ftz (sm89-fcvt :f16 :f64 ,g-rnd x64)))))
              (2 (set-reg gpr ,g-rd (sm89-ftz :f32 ,g-ftz (sm89-fcvt :f32 :f64 ,g-rnd x64))))
              (t (raise :illegal)))))
         (t (raise :illegal))))))

(defsm89-unary-b f2f "F2F" sm89-f2f-exec (srcfmt dstfmt ftz rnd))
(defsm89-unary-b f2f64 "F2F64" sm89-f2f-exec (srcfmt dstfmt ftz rnd) :pair-guard (= srcfmt 3))

(defmacro sm89-f2i-one (fmt dstfmt rnd ntz x)
  `(if (and (= ,ntz 1) (fnan-p ,fmt ,x))
       0
       (case ,dstfmt
         (0 (sm89-fcvt-to-int ,fmt ,rnd ,x 0 255))
         (1 (sm89-fcvt-to-int ,fmt ,rnd ,x -128 127))
         (2 (sm89-fcvt-to-int ,fmt ,rnd ,x 0 65535))
         (3 (sm89-fcvt-to-int ,fmt ,rnd ,x -32768 32767))
         (4 (sm89-fcvt-to-int ,fmt ,rnd ,x 0 ,(1- (ash 1 32))))
         (5 (sm89-fcvt-to-int ,fmt ,rnd ,x ,(- (ash 1 31)) ,(1- (ash 1 31))))
         (6 (sm89-fcvt-to-int ,fmt ,rnd ,x 0 ,(1- (ash 1 64))))
         (t (sm89-fcvt-to-int ,fmt ,rnd ,x ,(- (ash 1 63)) ,(1- (ash 1 63)))))))

(defmacro sm89-f2i-exec (srcfmt dstfmt ftz rnd ntz lo hi hsel abs-b neg-b rd is64)
  (let ((g-sf (gensym "SF")) (g-df (gensym "DF")) (g-ftz (gensym "FTZ"))
        (g-rnd (gensym "RND")) (g-ntz (gensym "NTZ")) (g-lo (gensym "LO"))
        (g-hsel (gensym "HSEL")) (g-abs (gensym "ABS")) (g-neg (gensym "NEG")) (g-rd (gensym "RD")))
    `(let ((,g-sf ,srcfmt) (,g-df ,dstfmt) (,g-ftz ,ftz) (,g-rnd ,rnd) (,g-ntz ,ntz)
           (,g-lo ,lo) (,g-hsel ,hsel) (,g-abs ,abs-b) (,g-neg ,neg-b) (,g-rd ,rd))
       (when (or ,(if is64 `(< ,g-df 4) `(or (> ,g-df 5) (= ,g-sf 3)))
                 (= ,g-sf 0)
                 (and (= ,g-sf 1) (> ,g-hsel 1)))
         (raise :illegal))
       (let ((val (case ,g-sf
                    (1 (let ((x (sm89-daz :f16 ,g-ftz (sm89-fmod :f16 (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo)) ,g-abs ,g-neg))))
                         (sm89-f2i-one :f16 ,g-df ,g-rnd ,g-ntz x)))
                    (2 (let ((x (sm89-daz :f32 ,g-ftz (sm89-fmod :f32 ,g-lo ,g-abs ,g-neg))))
                         (sm89-f2i-one :f32 ,g-df ,g-rnd ,g-ntz x)))
                    (t (let ((x (sm89-fmod :f64 ,(if hi `(f64-pair ,g-lo ,hi) `(ash ,g-lo 32)) ,g-abs ,g-neg)))
                         (sm89-f2i-one :f64 ,g-df ,g-rnd ,g-ntz x))))))
         ,(if is64
              `(if (>= ,g-df 6)
                   (progn
                     (sm89-check-reg64 ,g-rd)
                     (set-reg gpr ,g-rd (wrap 32 val))
                     (unless (= ,g-rd 255) (set-reg gpr (wrap 8 (+ ,g-rd 1)) (bit-field val 32 32))))
                   (set-reg gpr ,g-rd (wrap 32 val)))
              `(set-reg gpr ,g-rd (wrap 32 val)))))))

(defsm89-unary-b f2i "F2I" sm89-f2i-exec (srcfmt (logior (ash dstfmt-hi 1) dstfmt-lo) ftz rnd ntz)
  :pair-guard (= srcfmt 3) :tail-args (nil))
(defsm89-unary-b f2i64 "F2I64" sm89-f2i-exec (srcfmt (logior (ash dstfmt-hi 1) dstfmt-lo) ftz rnd ntz)
  :pair-guard (= srcfmt 3) :tail-args (t))

(defmacro sm89-i2f-convert (dstfmt rnd iv rd)
  `(case ,dstfmt
     (1 (set-reg gpr ,rd (wrap 32 (sm89-int-to-f :f16 ,rnd ,iv))))
     (2 (set-reg gpr ,rd (sm89-int-to-f :f32 ,rnd ,iv)))
     (3 (sm89-check-reg64 ,rd)
        (let ((r (sm89-int-to-f :f64 ,rnd ,iv)))
          (set-reg gpr ,rd (wrap 32 r))
          (unless (= ,rd 255) (set-reg gpr (wrap 8 (+ ,rd 1)) (bit-field r 32 32)))))
     (t (raise :illegal))))

(defmacro sm89-i2f-exec (srcfmt dstfmt rnd lo hi hsel rd)
  (let ((g-sf (gensym "SF")) (g-df (gensym "DF")) (g-rnd (gensym "RND"))
        (g-lo (gensym "LO")) (g-hsel (gensym "HSEL")) (g-rd (gensym "RD")))
    `(let ((,g-sf ,srcfmt) (,g-df ,dstfmt) (,g-rnd ,rnd)
           (,g-lo ,lo) (,g-hsel ,hsel) (,g-rd ,rd))
       (when (and (or (= ,g-sf 2) (= ,g-sf 3)) (> ,g-hsel 1))
         (raise :illegal))
       (case ,g-sf
         (0 (sm89-i2f-convert ,g-df ,g-rnd (bit-field ,g-lo (* ,g-hsel 8) 8) ,g-rd))
         (1 (sm89-i2f-convert ,g-df ,g-rnd (sext 8 (bit-field ,g-lo (* ,g-hsel 8) 8)) ,g-rd))
         (2 (sm89-i2f-convert ,g-df ,g-rnd (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo)) ,g-rd))
         (3 (sm89-i2f-convert ,g-df ,g-rnd (sext 16 (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo))) ,g-rd))
         (4 (sm89-i2f-convert ,g-df ,g-rnd ,g-lo ,g-rd))
         (5 (sm89-i2f-convert ,g-df ,g-rnd (sext 32 ,g-lo) ,g-rd))
         (6 (sm89-i2f-convert ,g-df ,g-rnd ,(if hi `(logior ,g-lo (ash ,hi 32)) g-lo) ,g-rd))
         (t (sm89-i2f-convert ,g-df ,g-rnd (sext 64 ,(if hi `(logior ,g-lo (ash ,hi 32)) g-lo)) ,g-rd))))))

(defmacro defsm89-i2f-forms (stem doc)
  `(progn
     (defsm89 ,(intern (format nil "~A-RR" stem) :isa.nvsass) (:doc ,(format nil "~A (register)" doc))
       (let ((sf (logior (ash srcfmt-hi 1) srcfmt-lo)))
         (when (>= sf 6) (sm89-check-reg64 rb))
         (sm89-i2f-exec sf dstfmt rnd (reg gpr rb) (if (= rb 255) 0 (reg gpr (wrap 8 (+ rb 1)))) hsel rd)))
     (defsm89 ,(intern (format nil "~A-IR" stem) :isa.nvsass) (:doc ,(format nil "~A (immediate)" doc))
       (let ((sf (logior (ash srcfmt-hi 1) srcfmt-lo)))
         (sm89-i2f-exec sf dstfmt rnd imm (if (= (bit-at sf 0) 1) (if (= (bit-at imm 31) 1) #xFFFFFFFF 0) 0) 0 rd)))
     (defsm89 ,(intern (format nil "~A-CR" stem) :isa.nvsass) (:doc ,(format nil "~A (cbuf)" doc))
       (if (= cbuf-cx 1)
           (raise :not-described)
           (sm89-i2f-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd
                          (cbuf cbuf-bank cbuf-offset) (cbuf cbuf-bank (+ cbuf-offset 4)) hsel rd)))
     (defsm89 ,(intern (format nil "~A-UR" stem) :isa.nvsass) (:doc ,(format nil "~A (uniform)" doc))
       (let ((sf (logior (ash srcfmt-hi 1) srcfmt-lo))
             (u0 (wrap 6 ub)))
         (sm89-i2f-exec sf dstfmt rnd (reg ugpr u0)
                        (if (= u0 63) 0 (reg ugpr (wrap 6 (+ u0 1)))) hsel rd)))))

(defsm89-i2f-forms i2f   "I2F")
(defsm89-i2f-forms i2f64 "I2F64")

(defsm89-fn sm89-i2fp-exec (srcfmt dstfmt rnd src rd)
  (if (or (/= dstfmt 2) (and (/= srcfmt 4) (/= srcfmt 5)) (and (/= rnd 0) (/= rnd 3)))
      (raise :illegal)
      (sm89-i2f-exec srcfmt dstfmt rnd src 0 0 rd)))

(defsm89 i2fp-rr (:doc "I2FP (register)")
  (sm89-i2fp-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd (reg gpr rb) rd))
(defsm89 i2fp-ir (:doc "I2FP (immediate)")
  (sm89-i2fp-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd imm rd))
(defsm89 i2fp-cr (:doc "I2FP (cbuf)")
  (if (= cbuf-cx 1)
      (raise :not-described)
      (sm89-i2fp-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd (cbuf cbuf-bank cbuf-offset) rd)))
(defsm89 i2fp-ur (:doc "I2FP (uniform)")
  (sm89-i2fp-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd (reg ugpr (wrap 6 ub)) rd))

(defmacro sm89-frnd-exec (fmt ftz rnd lo hi hsel abs-b neg-b rd)
  (let ((g-fmt (gensym "FMT")) (g-ftz (gensym "FTZ")) (g-rnd (gensym "RND"))
        (g-lo (gensym "LO")) (g-hsel (gensym "HSEL")) (g-abs (gensym "ABS"))
        (g-neg (gensym "NEG")) (g-rd (gensym "RD")))
    `(let ((,g-fmt ,fmt) (,g-ftz ,ftz) (,g-rnd ,rnd) (,g-lo ,lo)
           (,g-hsel ,hsel) (,g-abs ,abs-b) (,g-neg ,neg-b) (,g-rd ,rd))
       (case ,g-fmt
         (5  (when (> ,g-hsel 1) (raise :illegal))
             (let ((x (sm89-daz :f16 ,g-ftz (sm89-fmod :f16 (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo)) ,g-abs ,g-neg))))
               (set-reg gpr ,g-rd (wrap 32 (sm89-ftz :f16 ,g-ftz (sm89-fround :f16 ,g-rnd x))))))
         (10 (let ((x (sm89-daz :f32 ,g-ftz (sm89-fmod :f32 ,g-lo ,g-abs ,g-neg))))
               (set-reg gpr ,g-rd (sm89-ftz :f32 ,g-ftz (sm89-fround :f32 ,g-rnd x)))))
         (15 (sm89-check-reg64 ,g-rd)
             (let* ((x (sm89-fmod :f64 ,(if hi `(f64-pair ,g-lo ,hi) `(ash ,g-lo 32)) ,g-abs ,g-neg))
                    (r (sm89-fround :f64 ,g-rnd x)))
               (set-reg gpr ,g-rd (wrap 32 r))
               (unless (= ,g-rd 255) (set-reg gpr (wrap 8 (+ ,g-rd 1)) (bit-field r 32 32)))))
         (t (raise :illegal))))))

(defsm89-unary-b frnd "FRND" sm89-frnd-exec ((logior (ash fmt-hi 2) fmt-lo) ftz rnd))
(defsm89-unary-b frnd64 "FRND64" sm89-frnd-exec ((logior (ash fmt-hi 2) fmt-lo) ftz rnd) :pair-guard t :no-hsel t)

;;; ---- packed half/bfloat16 arithmetic --------------------------------------

(defsm89-fn sm89-hvec-extract (word iswz abs-p neg-p ftz is-bf16)
  "Extract 2x16-bit packed lanes (H1 in bits 31:16, H0 in bits 15:0) using
   ISWZB/ISWZ code (0=H1_H0, 1=invalid, 2=H0_H0, 3=H1_H1, 4=H0_NH1)."
  (when (or (= iswz 1) (> iswz 4)) (raise :illegal))
  (let* ((w0 (wrap 16 word))
         (w1 (bit-field word 16 16))
         (lo (case iswz (0 w0) (2 w0) (3 w1) (t (logxor w1 #x8000))))
         (hi (case iswz (0 w1) (2 w0) (3 w1) (t w0))))
    (if (= is-bf16 1)
        (logior (ash (sm89-daz :bf16 ftz (sm89-fmod :bf16 hi abs-p neg-p)) 16)
                (sm89-daz :bf16 ftz (sm89-fmod :bf16 lo abs-p neg-p)))
        (logior (ash (sm89-daz :f16 ftz (sm89-fmod :f16 hi abs-p neg-p)) 16)
                (sm89-daz :f16 ftz (sm89-fmod :f16 lo abs-p neg-p))))))

(defsm89-fn sm89-exec-hadd2 (wa wb ftz sat ofmt rd)
  (let* ((r0 (sm89-ftz :f16 ftz (fadd :f16 :rne (wrap 16 wa) (wrap 16 wb))))
         (r1 (sm89-ftz :f16 ftz (fadd :f16 :rne (bit-field wa 16 16) (bit-field wb 16 16))))
         (s0 (if (= sat 1) (sm89-fsat :f16 r0) r0))
         (s1 (if (= sat 1) (sm89-fsat :f16 r1) r1)))
    (if (= ofmt 1)
        (set-reg gpr rd (fcvt :f32 :f16 :rne s0))
        (set-reg gpr rd (logior (ash s1 16) s0)))))

(defmacro defsm89-hvec-form (name doc exec-fn src &key b-abs b-neg ftz-var tail wrap-let imm-daz bf)
  "Define a binary packed half/bfloat16 instruction form (HADD2/HMUL2/HMNMX2/HSETP2)."
  (let* ((fv (or ftz-var 'ftz))
         (bfv (or bf 0))
         (a-ext `(sm89-hvec-extract (reg gpr ra) iswza a-abs a-neg ,fv ,bfv))
         (b-ext (ecase src
                  (:reg `(sm89-hvec-extract (reg gpr rb) iswzb ,b-abs ,b-neg ,fv ,bfv))
                  (:imm (if imm-daz
                            `(if (= ,fv 1) (logior (ash (fdaz :f16 (bit-field imm 16 16)) 16) (fdaz :f16 (wrap 16 imm))) imm)
                            `(sm89-hvec-extract imm 0 0 0 ,fv ,bfv)))
                  (:cbuf `(sm89-hvec-extract (cbuf cbuf-bank cbuf-offset) iswzb ,b-abs ,b-neg ,fv ,bfv))
                  (:ugpr-c `(sm89-hvec-extract (reg ugpr (wrap 6 uc)) iswzb ,b-abs ,b-neg ,fv ,bfv))
                  (:ugpr-b `(sm89-hvec-extract (reg ugpr (wrap 6 ub)) iswzb ,b-abs ,b-neg ,fv ,bfv))))
         (call `(,exec-fn ,a-ext ,b-ext ,@tail))
         (wrapped (if wrap-let `(let ,wrap-let ,call) call)))
    `(defsm89 ,name (:doc ,doc)
       ,(if (eq src :cbuf) `(if (= cbuf-cx 1) (raise :not-described) ,wrapped) wrapped))))

(defsm89-hvec-form hadd2-rr "HADD2 (register-register)"  sm89-exec-hadd2 :reg    :b-abs b-abs :b-neg b-neg :tail (ftz sat ofmt rd) :imm-daz t)
(defsm89-hvec-form hadd2-ri "HADD2 (register-immediate)" sm89-exec-hadd2 :imm    :tail (ftz sat ofmt rd) :imm-daz t)
(defsm89-hvec-form hadd2-rc "HADD2 (register-cbuf)"      sm89-exec-hadd2 :cbuf   :b-abs c-abs :b-neg c-neg :tail (ftz sat ofmt rd))
(defsm89-hvec-form hadd2-ru "HADD2 (register-uniform)"   sm89-exec-hadd2 :ugpr-c :b-abs c-abs :b-neg c-neg :tail (ftz sat ofmt rd))
(defsm89-hvec-form hadd2-ir "HADD2 (immediate-register)" sm89-exec-hadd2 :imm    :tail (ftz sat ofmt rd) :imm-daz t)
(defsm89-hvec-form hadd2-cr "HADD2 (cbuf-register)"      sm89-exec-hadd2 :cbuf   :b-abs b-abs :b-neg b-neg :tail (ftz sat ofmt rd))
(defsm89-hvec-form hadd2-ur "HADD2 (uniform-register)"   sm89-exec-hadd2 :ugpr-b :b-abs b-abs :b-neg b-neg :tail (ftz sat ofmt rd))

(defsm89-fn sm89-exec-hmul2 (wa wb ftz fmz sat ofmt rd)
  (cond
    ((or (and (= ftz 1) (= fmz 1)) (= ofmt 1)) (raise :illegal))
    (t (let* ((ftzp (logior ftz fmz))
              (a0 (wrap 16 wa)) (a1 (bit-field wa 16 16))
              (b0 (wrap 16 wb)) (b1 (bit-field wb 16 16))
              (m0 (sm89-ftz :f16 ftzp (if (and (= fmz 1) (or (fzero-p :f16 a0) (fzero-p :f16 b0)))
                                          (ash (logxor (bit-at a0 15) (bit-at b0 15)) 15)
                                          (fmul :f16 :rne a0 b0))))
              (m1 (sm89-ftz :f16 ftzp (if (and (= fmz 1) (or (fzero-p :f16 a1) (fzero-p :f16 b1)))
                                          (ash (logxor (bit-at a1 15) (bit-at b1 15)) 15)
                                          (fmul :f16 :rne a1 b1))))
              (s0 (if (= sat 1) (sm89-fsat :f16 m0) m0))
              (s1 (if (= sat 1) (sm89-fsat :f16 m1) m1)))
         (set-reg gpr rd (logior (ash s1 16) s0))))))

(defsm89-hvec-form hmul2-rr "HMUL2 (register)"  sm89-exec-hmul2 :reg    :b-abs b-abs :b-neg b-neg :ftz-var ftzp :tail (ftz fmz sat ofmt rd) :wrap-let ((ftzp (logior ftz fmz))))
(defsm89-hvec-form hmul2-ir "HMUL2 (immediate)" sm89-exec-hmul2 :imm    :ftz-var ftzp :tail (ftz fmz sat ofmt rd) :wrap-let ((ftzp (logior ftz fmz))) :imm-daz t)
(defsm89-hvec-form hmul2-cr "HMUL2 (cbuf)"      sm89-exec-hmul2 :cbuf   :b-abs b-abs :b-neg b-neg :ftz-var ftzp :tail (ftz fmz sat ofmt rd) :wrap-let ((ftzp (logior ftz fmz))))
(defsm89-hvec-form hmul2-ur "HMUL2 (uniform)"   sm89-exec-hmul2 :ugpr-b :b-abs b-abs :b-neg b-neg :ftz-var ftzp :tail (ftz fmz sat ofmt rd) :wrap-let ((ftzp (logior ftz fmz))))

(defsm89-fn sm89-exec-hfma2 (wa wb wc ofmt fmz ftz satrelu rd)
  (cond
    ((or (= ofmt 1) (= satrelu 3) (and (= ftz 1) (= fmz 1))) (raise :illegal))
    ((or (= ofmt 3) (= satrelu 2)) (raise :not-described)) ; E6M9_V2 or RELU variant
    (t (let ((ftzp (logior ftz fmz))
             (a0 (wrap 16 wa)) (a1 (bit-field wa 16 16))
             (b0 (wrap 16 wb)) (b1 (bit-field wb 16 16))
             (c0 (wrap 16 wc)) (c1 (bit-field wc 16 16)))
         (if (= ofmt 2) ; BF16_V2
             (let ((r0 (sm89-ftz :bf16 ftzp (ffma :bf16 :rne a0 b0 c0)))
                   (r1 (sm89-ftz :bf16 ftzp (ffma :bf16 :rne a1 b1 c1))))
               (set-reg gpr rd (logior (ash r1 16) r0)))
             (let* ((f0 (sm89-ftz :f16 ftzp
                          (if (and (= fmz 1) (or (fzero-p :f16 a0) (fzero-p :f16 b0)))
                              (fadd :f16 :rne (ash (logxor (bit-at a0 15) (bit-at b0 15)) 15) c0)
                              (ffma :f16 :rne a0 b0 c0))))
                    (f1 (sm89-ftz :f16 ftzp
                          (if (and (= fmz 1) (or (fzero-p :f16 a1) (fzero-p :f16 b1)))
                              (fadd :f16 :rne (ash (logxor (bit-at a1 15) (bit-at b1 15)) 15) c1)
                              (ffma :f16 :rne a1 b1 c1))))
                    (s0 (if (= satrelu 1) (sm89-fsat :f16 f0) f0))
                    (s1 (if (= satrelu 1) (sm89-fsat :f16 f1) f1)))
               (set-reg gpr rd (logior (ash s1 16) s0))))))))

(defmacro defsm89-hfma2-form (name doc b-kind c-kind &optional cbuf-guard)
  "Define one HFMA2 3-operand instruction form."
  (let* ((a-ext '(sm89-hvec-extract (reg gpr ra) iswza a-abs a-neg ftzp bf))
         (b-swz '(logior (ash iswzb-hi 2) iswzb-lo))
         (b-ext (ecase b-kind
                  (:reg `(sm89-hvec-extract (reg gpr rb) ,b-swz b-abs b-neg ftzp bf))
                  (:imm '(sm89-hvec-extract imm 0 0 0 ftzp bf))
                  (:cbuf `(sm89-hvec-extract (cbuf cbuf-bank cbuf-offset) ,b-swz b-abs b-neg ftzp bf))
                  (:ugpr `(sm89-hvec-extract (reg ugpr (wrap 6 ub)) ,b-swz b-abs b-neg ftzp bf))))
         (c-ext (ecase c-kind
                  (:reg '(sm89-hvec-extract (reg gpr rc) iswzc c-abs c-neg ftzp bf))
                  (:imm '(sm89-hvec-extract imm 0 0 0 ftzp bf))
                  (:cbuf '(sm89-hvec-extract (cbuf cbuf-bank cbuf-offset) iswzc c-abs c-neg ftzp bf))
                  (:ugpr '(sm89-hvec-extract (reg ugpr (wrap 6 uc)) iswzc c-abs c-neg ftzp bf))))
         (body `(let* ((ofmt (logior (ash ofmt-hi 1) ofmt-lo))
                       (bf (if (= ofmt 2) 1 0))
                       (ftzp (logior ftz fmz)))
                  (sm89-exec-hfma2 ,a-ext ,b-ext ,c-ext ofmt fmz ftz (logior (ash sat-hi 1) sat-lo) rd))))
    `(defsm89 ,name (:doc ,doc)
       ,(if cbuf-guard `(if (= cbuf-cx 1) (raise :not-described) ,body) body))))

(defsm89-hfma2-form hfma2-rr "HFMA2 (RRR)" :reg  :reg)
(defsm89-hfma2-form hfma2-ri "HFMA2 (RRI)" :reg  :imm)
(defsm89-hfma2-form hfma2-rc "HFMA2 (RRC)" :reg  :cbuf t)
(defsm89-hfma2-form hfma2-ir "HFMA2 (RIR)" :imm  :reg)
(defsm89-hfma2-form hfma2-cr "HFMA2 (RCR)" :cbuf :reg  t)
(defsm89-hfma2-form hfma2-ur "HFMA2 (RUR)" :ugpr :reg)
(defsm89-hfma2-form hfma2-ru "HFMA2 (RRU)" :reg  :ugpr)

;; HFMA2.MMA forms live in tensor.lisp.

(defsm89-fn sm89-exec-hmnmx2 (wa wb ofmt ftz nan xorsign pp rd)
  (cond
    ((= ofmt 1) (raise :illegal))
    ((or (= ofmt 3) (= xorsign 1)) (raise :not-described))
    (t (let ((a0 (wrap 16 wa)) (a1 (bit-field wa 16 16))
             (b0 (wrap 16 wb)) (b1 (bit-field wb 16 16)))
         (if (= ofmt 2) ; BF16_V2
             (let ((r0 (if (and (= nan 1) (or (fnan-p :bf16 a0) (fnan-p :bf16 b0)))
                           (fdefault-nan :bf16)
                           (if (= pp 1) (fmaxnum :bf16 a0 b0) (fminnum :bf16 a0 b0))))
                   (r1 (if (and (= nan 1) (or (fnan-p :bf16 a1) (fnan-p :bf16 b1)))
                           (fdefault-nan :bf16)
                           (if (= pp 1) (fmaxnum :bf16 a1 b1) (fminnum :bf16 a1 b1)))))
               (set-reg gpr rd (logior (ash r1 16) r0)))
             (let ((r0 (sm89-ftz :f16 ftz
                         (if (and (= nan 1) (or (fnan-p :f16 a0) (fnan-p :f16 b0)))
                             (fdefault-nan :f16)
                             (if (= pp 1) (fmaxnum :f16 a0 b0) (fminnum :f16 a0 b0)))))
                   (r1 (sm89-ftz :f16 ftz
                         (if (and (= nan 1) (or (fnan-p :f16 a1) (fnan-p :f16 b1)))
                             (fdefault-nan :f16)
                             (if (= pp 1) (fmaxnum :f16 a1 b1) (fminnum :f16 a1 b1))))))
               (set-reg gpr rd (logior (ash r1 16) r0))))))))

(defsm89-hvec-form hmnmx2-rr "HMNMX2 (register)"  sm89-exec-hmnmx2 :reg    :b-abs b-abs :b-neg b-neg :tail (ofmt ftz nan xorsign (pred-at 0 pred-s pred-s-not) rd) :wrap-let ((ofmt (logior (ash ofmt-hi 1) ofmt-lo)) (bf (if (= ofmt 2) 1 0))) :bf bf)
(defsm89-hvec-form hmnmx2-ir "HMNMX2 (immediate)" sm89-exec-hmnmx2 :imm    :tail (ofmt ftz nan xorsign (pred-at 0 pred-s pred-s-not) rd) :wrap-let ((ofmt (logior (ash ofmt-hi 1) ofmt-lo)) (bf (if (= ofmt 2) 1 0))) :bf bf)
(defsm89-hvec-form hmnmx2-cr "HMNMX2 (cbuf)"      sm89-exec-hmnmx2 :cbuf   :b-abs b-abs :b-neg b-neg :tail (ofmt ftz nan xorsign (pred-at 0 pred-s pred-s-not) rd) :wrap-let ((ofmt (logior (ash ofmt-hi 1) ofmt-lo)) (bf (if (= ofmt 2) 1 0))) :bf bf)
(defsm89-hvec-form hmnmx2-ur "HMNMX2 (uniform)"   sm89-exec-hmnmx2 :ugpr-b :b-abs b-abs :b-neg b-neg :tail (ofmt ftz nan xorsign (pred-at 0 pred-s pred-s-not) rd) :wrap-let ((ofmt (logior (ash ofmt-hi 1) ofmt-lo)) (bf (if (= ofmt 2) 1 0))) :bf bf)

(defsm89-fn sm89-exec-hsetp2 (wa wb cmp bop h-and pred-s pred-s-not pred-d pred-dn)
  (cond
    ((= bop 3) (raise :illegal))
    ((= h-and 1) (raise :not-described))
    (t (let* ((c0 (sm89-fcmp :f16 cmp (wrap 16 wa) (wrap 16 wb)))
              (c1 (sm89-fcmp :f16 cmp (bit-field wa 16 16) (bit-field wb 16 16)))
              (pp (pred-at 0 pred-s pred-s-not)))
         (set-pred pred-d  (sm89-bop bop c0 pp))
         (set-pred pred-dn (sm89-bop bop c1 pp))))))

(defsm89-hvec-form hsetp2-rr "HSETP2 (register)"  sm89-exec-hsetp2 :reg  :b-abs b-abs :b-neg b-neg :tail (cmp bop h-and pred-s pred-s-not pred-d pred-dn))
(defsm89-hvec-form hsetp2-ri "HSETP2 (immediate)" sm89-exec-hsetp2 :imm  :tail (cmp bop h-and pred-s pred-s-not pred-d pred-dn))
(defsm89-hvec-form hsetp2-rc "HSETP2 (cbuf)"      sm89-exec-hsetp2 :cbuf :b-abs c-abs :b-neg c-neg :tail (cmp bop h-and pred-s pred-s-not pred-d pred-dn))

;;; ---- Ada Lovelace FP8 (E4M3FN / E5M2) and packed F2FP --------------------

(defsm89-fn sm89-norm-to-e5m2 (sign e sig24 rnd satfinite)
  "Round normalized (-1)^SIGN * 2^E * SIG24/2^23 to 8-bit E5M2 (bias 15)."
  (let ((be (+ e 15)))
    (cond
      ((>= be 1)
       (let* ((m (bit-field sig24 21 2))
              (g (bit-at sig24 20))
              (s (if (/= (bit-field sig24 0 20) 0) 1 0))
              (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand m 1) 1))) 1 0))
              (m2 (+ m inc))
              (be2 (if (= m2 4) (+ be 1) be))
              (mf (if (= m2 4) 0 m2)))
         (if (>= be2 31)
             (logior (ash sign 7) (if (= satfinite 1) #x7b #x7c))
             (logior (ash sign 7) (ash be2 2) mf))))
      (t (let ((sh (- 1 be)))
           (if (> sh 4)
               (ash sign 7)
               (let* ((rsh (+ 21 sh))
                      (v (ash sig24 (- rsh)))
                      (g (bit-at sig24 (- rsh 1)))
                      (s (if (/= (bit-field sig24 0 (- rsh 1)) 0) 1 0))
                      (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand v 1) 1))) 1 0))
                      (r (+ v inc)))
                 (logior (ash sign 7) r))))))))

(defsm89-fn sm89-norm-to-e4m3 (sign e sig24 rnd satfinite)
  "Round normalized (-1)^SIGN * 2^E * SIG24/2^23 to 8-bit E4M3FN (bias 7, max 448, 0x7F NaN)."
  (let ((be (+ e 7)))
    (cond
      ((>= be 1)
       (let* ((m (bit-field sig24 20 3))
              (g (bit-at sig24 19))
              (s (if (/= (bit-field sig24 0 19) 0) 1 0))
              (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand m 1) 1))) 1 0))
              (m2 (+ m inc))
              (be2 (if (= m2 8) (+ be 1) be))
              (mf (if (= m2 8) 0 m2)))
         (if (or (> be2 15) (and (= be2 15) (= mf 7)))
             (logior (ash sign 7) (if (= satfinite 1) #x7e #x7f))
             (logior (ash sign 7) (ash be2 3) mf))))
      (t (let ((sh (- 1 be)))
           (if (> sh 5)
               (ash sign 7)
               (let* ((rsh (+ 20 sh))
                      (v (ash sig24 (- rsh)))
                      (g (bit-at sig24 (- rsh 1)))
                      (s (if (/= (bit-field sig24 0 (- rsh 1)) 0) 1 0))
                      (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand v 1) 1))) 1 0))
                      (r (+ v inc)))
                 (logior (ash sign 7) r))))))))

(defsm89-fn sm89-f32-to-fp8 (x dstfmt rnd satfinite relu)
  "Convert IEEE F32 bits X to 8-bit E5M2 (DSTFMT=4) or E4M3FN (DSTFMT=5)."
  (let ((sign (bit-at x 31))
        (exp  (bit-field x 23 8))
        (frac (bit-field x 0 23)))
    (cond
      ((and (= exp 255) (/= frac 0)) (logior (ash sign 7) #x7f)) ; NaN
      ((and (= relu 1) (= sign 1)) 0)
      ((= exp 255)
       (if (= dstfmt 4)
           (logior (ash sign 7) (if (= satfinite 1) #x7b #x7c))
           (logior (ash sign 7) (if (= satfinite 1) #x7e #x7f))))
      ((= exp 0) (ash sign 7))
      ((= dstfmt 4) (sm89-norm-to-e5m2 sign (- exp 127) (logior (ash 1 23) frac) rnd satfinite))
      (t            (sm89-norm-to-e4m3 sign (- exp 127) (logior (ash 1 23) frac) rnd satfinite)))))

(defsm89-fn sm89-f16-to-fp8 (x dstfmt rnd satfinite relu)
  "Convert IEEE F16 bits X to 8-bit E5M2 (DSTFMT=4) or E4M3FN (DSTFMT=5)."
  (let ((sign (bit-at x 15))
        (exp  (bit-field x 10 5))
        (frac (bit-field x 0 10)))
    (cond
      ((and (= exp 31) (/= frac 0)) (logior (ash sign 7) #x7f)) ; NaN
      ((and (= relu 1) (= sign 1)) 0)
      ((= exp 31)
       (if (= dstfmt 4)
           (logior (ash sign 7) (if (= satfinite 1) #x7b #x7c))
           (logior (ash sign 7) (if (= satfinite 1) #x7e #x7f))))
      ((and (= exp 0) (= frac 0)) (ash sign 7))
      ((= exp 0)
       (if (= dstfmt 4)
           (let* ((m (bit-field frac 8 2))
                  (g (bit-at frac 7))
                  (s (if (/= (bit-field frac 0 7) 0) 1 0))
                  (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand m 1) 1))) 1 0)))
             (logior (ash sign 7) (+ m inc)))
           (ash sign 7)))
      ((= dstfmt 4) (sm89-norm-to-e5m2 sign (- exp 15) (ash (logior (ash 1 10) frac) 13) rnd satfinite))
      (t            (sm89-norm-to-e4m3 sign (- exp 15) (ash (logior (ash 1 10) frac) 13) rnd satfinite)))))

(defsm89-fn sm89-fp8-to-f16 (x8 srcfmt relu)
  "Upconvert 8-bit E5M2 (SRCFMT=2) or E4M3FN (SRCFMT=3) to 16-bit IEEE F16."
  (let ((sign (bit-at x8 7)))
    (if (= srcfmt 2) ; E5M2 -> F16 (identical 5-bit exponent bias 15)
        (let ((exp (bit-field x8 2 5))
              (m   (bit-field x8 0 2)))
          (cond
            ((and (= exp 31) (/= m 0)) (fdefault-nan :f16))
            ((and (= relu 1) (= sign 1)) 0)
            ((and (= exp 0) (= m 0)) (ash sign 15))
            ((= exp 31) (logior (ash sign 15) #x7c00))
            (t (logior (ash sign 15) (ash exp 10) (ash m 8)))))
        ;; E4M3FN -> F16
        (let ((exp (bit-field x8 3 4))
              (m   (bit-field x8 0 3)))
          (cond
            ((and (= exp 15) (= m 7)) (fdefault-nan :f16))
            ((and (= relu 1) (= sign 1)) 0)
            ((and (= exp 0) (= m 0)) (ash sign 15))
            ((= exp 0) ; subnormal M * 2^-9 -> exact normal F16
             (let* ((k (cond ((= (bit-at m 2) 1) 2)
                             ((= (bit-at m 1) 1) 1)
                             (t 0)))
                    (be (+ 6 k))
                    (f  (ash (logand m (- (ash 1 k) 1)) (- 10 k))))
               (logior (ash sign 15) (ash be 10) f)))
            (t (logior (ash sign 15) (ash (+ exp 8) 10) (ash m 7))))))))

(defsm89-fn sm89-f32-to-f16-sat (x rnd satfinite relu)
  (let* ((v (if (and (= relu 1) (not (fnan-p :f32 x)) (= (bit-at x 31) 1)) 0 x))
         (r (if (= rnd 3) (fcvt :f16 :f32 :rtz v) (fcvt :f16 :f32 :rne v))))
    (if (and (= satfinite 1) (finf-p :f16 r))
        (logior (ash (bit-at r 15) 15) #x7bff)
        r)))

(defsm89-fn sm89-f32-to-bf16-sat (x rnd satfinite relu)
  (let* ((v (if (and (= relu 1) (not (fnan-p :f32 x)) (= (bit-at x 31) 1)) 0 x))
         (r (if (= rnd 3) (fcvt :bf16 :f32 :rtz v) (fcvt :bf16 :f32 :rne v))))
    (if (and (= satfinite 1) (finf-p :bf16 r))
        (logior (ash (bit-at r 15) 15) #x7f7f)
        r)))

(defsm89-fn sm89-f32-to-tf32 (x rnd relu)
  "Convert IEEE F32 to TF32 (sign + 8b exp + 10b mantissa in bits 31..13)."
  (let ((sign (bit-at x 31))
        (exp  (bit-field x 23 8))
        (frac (bit-field x 0 23)))
    (cond
      ((and (= exp 255) (/= frac 0)) #x7fc00000) ; qNaN
      ((and (= relu 1) (= sign 1)) 0)
      ((= exp 255) (logand x #xFFFFE000))
      ((= exp 0) (ash sign 31))
      ((= rnd 3) (logand x #xFFFFE000))
      (t (let* ((m10 (bit-field x 13 10))
                (g   (bit-at x 12))
                (s   (if (/= (bit-field x 0 12) 0) 1 0))
                (inc (if (and (= g 1) (or (= s 1) (= (logand m10 1) 1))) 1 0))
                (rounded (wrap 32 (+ (logand x #xFFFFE000) (ash inc 13)))))
           rounded)))))

(defsm89-alu f2fp (:doc "F2FP (packed float and Ada FP8 conversion)")
  (let ((merge  (logior (ash merge-hi 1) merge-lo))
        (dstfmt (logior (ash dstfmt-hi 1) dstfmt-lo)))
    (cond
      ((>= rnd 4) (raise :not-described)) ; .RS stochastic rounding
      ((or (= dstfmt 2) (> dstfmt 5))
       (if (= dstfmt 2) (raise :not-described) (raise :illegal))) ; E6M9 refused
      ((and (/= rnd 0) (/= rnd 3)) (raise :illegal))
      (t
       (case merge
         (0 ; PACK_AB: F32 Ra -> [31:16], F32 Rb -> [15:0]
          (cond ((/= srcfmt 0) (raise :illegal))
                ((= dstfmt 0) (set-dst uni (logior (ash (sm89-f32-to-f16-sat op-a rnd satfinite relu) 16)
                                                   (sm89-f32-to-f16-sat op-b rnd satfinite relu))))
                ((= dstfmt 1) (set-dst uni (logior (ash (sm89-f32-to-bf16-sat op-a rnd satfinite relu) 16)
                                                   (sm89-f32-to-bf16-sat op-b rnd satfinite relu))))
                (t (raise :illegal))))
         (1 ; MERGE_C: Rc.extract -> [31:16], F32 Rb -> [15:0]
          (let ((hi (if (= extract 1) (bit-field op-c 16 16) (wrap 16 op-c))))
            (cond ((/= srcfmt 0) (raise :illegal))
                  ((= dstfmt 0) (set-dst uni (logior (ash hi 16) (sm89-f32-to-f16-sat op-b rnd satfinite relu))))
                  ((= dstfmt 1) (set-dst uni (logior (ash hi 16) (sm89-f32-to-bf16-sat op-b rnd satfinite relu))))
                  (t (raise :illegal)))))
         (2 ; UNPACK_B: 2x FP8 (from Rb.H0 or Rb.H1 via extract-b) -> 2x F16
          (if (or (/= dstfmt 0) (< srcfmt 2) (/= satfinite 0) (/= rnd 0))
              (raise :illegal)
              (let* ((half (if (= extract-b 1) (bit-field op-b 16 16) (wrap 16 op-b)))
                     (b0 (wrap 8 half))
                     (b1 (bit-field half 8 8)))
                (set-dst uni (logior (ash (sm89-fp8-to-f16 b1 srcfmt relu) 16)
                                     (sm89-fp8-to-f16 b0 srcfmt relu))))))
         (3 ; PACK_B: F32 Rb -> TF32 Rd
          (if (or (/= srcfmt 0) (/= dstfmt 3) (/= satfinite 0))
              (raise :illegal)
              (set-dst uni (sm89-f32-to-tf32 op-b rnd relu))))
         (4 ; UNPACK_B_MERGE_C: 2x F16 Rb -> 2x FP8 in [15:0], Rc.extract -> [31:16]
          (if (or (/= srcfmt 1) (and (/= dstfmt 4) (/= dstfmt 5)) (/= rnd 0))
              (raise :illegal)
              (let ((hi (if (= extract 1) (bit-field op-c 16 16) (wrap 16 op-c)))
                    (f0 (wrap 16 op-b))
                    (f1 (bit-field op-b 16 16)))
                (set-dst uni (logior (ash hi 16)
                                     (ash (sm89-f16-to-fp8 f1 dstfmt rnd satfinite relu) 8)
                                     (sm89-f16-to-fp8 f0 dstfmt rnd satfinite relu))))))
         (5 ; PACK_AB_MERGE_C: F32 Ra, F32 Rb -> 2x FP8 in [15:0], Rc.extract -> [31:16]
          (if (or (/= srcfmt 0) (and (/= dstfmt 4) (/= dstfmt 5)) (/= rnd 0))
              (raise :illegal)
              (let ((hi (if (= extract 1) (bit-field op-c 16 16) (wrap 16 op-c))))
                (set-dst uni (logior (ash hi 16)
                                     (ash (sm89-f32-to-fp8 op-a dstfmt rnd satfinite relu) 8)
                                     (sm89-f32-to-fp8 op-b dstfmt rnd satfinite relu))))))
         (t (raise :illegal)))))))
