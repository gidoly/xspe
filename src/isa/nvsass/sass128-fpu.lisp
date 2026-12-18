;;;; sass128-fpu.lisp - Shared 128-bit NVSASS FPU helpers, FSEL, and FSWZADD across SM86 and SM89.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

;;; ---- Shared FPU modifier, FTZ/DAZ, and bit-packing helpers ------------------

(defmacro fmod (fmt x absolute negate)
  "Apply SASS |x| then -x modifiers in float format FMT."
  (let ((v (gensym "V")))
    `(let ((,v (if (= ,absolute 1) (fabs ,fmt ,x) ,x)))
       (if (= ,negate 1) (fneg ,fmt ,v) ,v))))

(defmacro fmod32 (x absolute negate)
  `(fmod :f32 ,x ,absolute ,negate))

(defmacro sass128-daz (fmt ftz x)
  `(if (= ,ftz 1) (fdaz ,fmt ,x) ,x))

(defmacro sass128-ftz (fmt ftz x)
  `(if (= ,ftz 1) (fftz ,fmt ,x) ,x))

(defmacro daz32 (x ftz)
  `(sass128-daz :f32 ,ftz ,x))

(defmacro ftz32 (x ftz)
  `(sass128-ftz :f32 ,ftz ,x))

(defmacro sm89-fmod (fmt bits abs-p neg-p)
  `(fmod ,fmt ,bits ,abs-p ,neg-p))

(defmacro sm89-daz (fmt ftz x)
  `(sass128-daz ,fmt ,ftz ,x))

(defmacro sm89-ftz (fmt ftz x)
  `(sass128-ftz ,fmt ,ftz ,x))

(defmacro f64-pair (lo hi)
  "Combine low and high 32-bit words into a 64-bit IEEE double pattern."
  `(logior ,lo (ash ,hi 32)))

(defmacro half-at (bits idx)
  `(bit-field ,bits (* 16 ,idx) 16))

(defmacro pack-half2 (lo hi)
  `(logior (ash (wrap 16 ,hi) 16) (wrap 16 ,lo)))

;;; ---- Shared FSEL and FSWZADD definitions ------------------------------------

(defmacro define-sass128-fpu-common (isa)
  "Define shared FPU instructions (FSEL, FSWZADD) for 128-bit NVSASS ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (is-sm89 (eq isa-sym 'sm89))
         (def-mac (%sass128-sym "DEF" isa-sym))
         (defalu-mac (%sass128-sym "DEF" isa-sym "-ALU"))
         (lane-slot (%sass128-sym isa-sym "-LANE")))
    `(progn
       (,defalu-mac fsel (:doc "FSEL: floating-point select by predicate at 87")
         (set-dst uni (if (= (pred-at uni f87w3 b90) 1)
                          (fmod32 op-a abs-a neg-a)
                          (fmod32 op-b abs-b neg-b))))

       ;; UNVERIFIED: Bit 77 in f72w19 ignored per Sail mask &~0x20.
       (,def-mac fswzadd (:doc "FSWZADD: quad-lane swizzled f32 addition of Ra and Rb")
         (if (/= (logandc2 f72w19 #x20) 0)
             (raise :not-described)
             (let* ((lane (logand (,lane-slot cpu) 3))
                    (shift (- 6 (* 2 lane)))
                    (mode (bit-field f32w8 shift 2))
                    (a (reg gpr ra))
                    (b (reg gpr f64w8))
                    (x (if (= mode 1) (fneg :f32 a) a))
                    (y (if (= mode 2) (fneg :f32 b) b)))
               (set-reg gpr rd (if (= mode 3)
                                   b
                                   ,(if is-sm89
                                        `(fadd :f32 :rne x y)
                                        `(canon :f32 (fadd :f32 :rne x y)))))))))))

(defmacro define-sass128-fpu-common-for-model ()
  `(define-sass128-fpu-common ,(%sass128-sym (nvsass-model))))

(define-sass128-fpu-common-for-model)
