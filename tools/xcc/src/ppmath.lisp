;;;; ppmath.lisp - <math.h>, <float.h>, <fenv.h>, <tgmath.h>, <stdckdint.h>, <stdbit.h>.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; These headers of xcc's preprocessor (ppdata.lisp appends *MATH-PRELUDES* to its own), made when xcc is
;;;; built: the prototypes from the library's declarations (src/lib/libc), <float.h>'s values from the formats.

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ph-lines (&rest lines)
    "LINES, each ended"
    (let ((out ""))
      (dolist (l lines) (setq out (concatenate 'string out l (string #\Newline))))
      out))

  (defun ph-cat (list)
    (let ((out ""))
      (dolist (s list) (setq out (concatenate 'string out s)))
      out))

  ;;; ---- prototypes, from the declarations ---------------------------------------------------------------------

  (defun ph-type (type)
    (case type
      (:double "double")
      (:float "float")
      (:ldouble "long double")
      (:int "int")
      (:uint "unsigned int")
      (:long "long")
      (:llong "long long")
      (:dplace "double *")
      (:splace "float *")
      (:ldplace "long double *")
      (:iplace "int *")
      (:str "const char *")
      (:obj "void *")
      (:uchar "unsigned char")
      (:ushort "unsigned short")
      (:ulong "unsigned long")
      (:ullong "unsigned long long")
      (t (error "ppmath: no C type of ~S" type))))

  (defun ph-const-p (name)
    "true for a function that only reads through its pointers, but for the first of canonicalize"
    (let ((found nil))
      (dolist (n '("getpayload" "getpayloadf" "getpayloadl" "totalorder" "totalorderf" "totalorderl"
                   "totalordermag" "totalordermagf" "totalordermagl"))
        (when (string= n name) (setq found t)))
      found))

  (defun ph-proto (name args result)
    (let ((list "") (i 0))
      (dolist (a args)
        (let* ((type (ph-type (second a)))
               (const (and (or (ph-const-p name)
                               (and (= i 1) (or (string= name "canonicalize") (string= name "canonicalizef")
                                                (string= name "canonicalizel"))))
                           (member (second a) '(:dplace :splace :ldplace))))
               (text (if const (concatenate 'string "const " type) type)))
          (setq list (if (= i 0) text (concatenate 'string list ", " text))))
        (setq i (+ i 1)))
      (ph-lines (concatenate 'string (ph-type result) " " name "(" (if (= i 0) "void" list) ");"))))

  (defun ph-protos (clause &optional results)
    "the prototypes of the library's declarations of CLAUSE (a prefix of it), but the internal ones. RESULTS:
     ((prefix . text) ...), a result's C type by the name"
    (let ((out ""))
      (dolist (e libc::*libc-table*)
        (let ((name (first e)) (args (second e)) (result (third e)) (at (fourth e)))
          (when (and (>= (length at) (length clause)) (string= clause (subseq at 0 (length clause)))
                     (not (and (> (length name) 2) (string= "__" (subseq name 0 2)))))
            (let ((text (ph-proto name args result)))
              (dolist (r results)
                (when (and (>= (length name) (length (car r))) (string= (car r) (subseq name 0 (length (car r)))))
                  (setq text (concatenate 'string (cdr r) (subseq text (length (ph-type result)))))))
              (setq out (concatenate 'string out text))))))
      out))

  ;;; ---- <float.h> -----------------------------------------------------------------------------------------------

  (defun ph-log10 (n)
    "floor (N log10 2), 0 <= N <= 20000"
    (truncate (* n 30102999566398119521) 100000000000000000000))

  (defun ph-hexfloat (p e suffix)
    "the largest number of P significant bits below 2^E, as a hexadecimal constant"
    (let* ((bits (- p 1))
           (digits (truncate (+ bits 3) 4))
           (frac (ash (- (ash 1 bits) 1) (- (* 4 digits) bits))))
      (format nil "0x1.~Xp+~D~A" frac (- e 1) suffix)))

  (defun ph-power (e suffix) "2^E" (format nil "0x1p~D~A" e suffix))

  (defun ph-format (prefix p emin emax suffix)
    "<float.h>'s macros of a format of P bits, its exponents (C's, the significand below 1) from EMIN to EMAX"
    (flet ((def (name value) (ph-lines (format nil "#define ~A_~A ~A" prefix name value))))
      (ph-cat
       (list (def "MANT_DIG" (format nil "~D" p))
             (def "DECIMAL_DIG" (format nil "~D" (+ 2 (ph-log10 p))))
             (def "DIG" (format nil "~D" (ph-log10 (- p 1))))
             (def "MIN_EXP" (format nil "(~D)" emin))
             (def "MIN_10_EXP" (format nil "(-~D)" (ph-log10 (- 1 emin))))
             (def "MAX_EXP" (format nil "~D" emax))
             (def "MAX_10_EXP" (format nil "~D" (ph-log10 emax)))
             (def "MAX" (ph-hexfloat p emax suffix))
             (def "NORM_MAX" (ph-hexfloat p emax suffix))
             (def "EPSILON" (ph-power (- 1 p) suffix))
             (def "MIN" (ph-power (- emin 1) suffix))
             (def "TRUE_MIN" (ph-power (- emin p) suffix))
             (def "HAS_SUBNORM" "1")
             (def "IS_IEC_60559" "1")))))

  (defun ph-float-h ()
    (ph-cat
     (list (ph-lines "#define __STDC_VERSION_FLOAT_H__ 202311L"
                     "#define FLT_RADIX 2"
                     "#define FLT_ROUNDS 1"
                     "#define FLT_EVAL_METHOD 0"
                     "#define DECIMAL_DIG LDBL_DECIMAL_DIG"
                     "#define INFINITY __builtin_inff()"
                     "#define NAN __builtin_nanf(\"\")")
           (ph-format "FLT" 24 -125 128 "F")
           (ph-format "DBL" 53 -1021 1024 "")
           (ph-lines "#if __LDBL_MANT_DIG__ == 53")
           (ph-format "LDBL" 53 -1021 1024 "L")
           (ph-lines "#elif __LDBL_MANT_DIG__ == 64")
           (ph-format "LDBL" 64 -16381 16384 "L")
           (ph-lines "#else")
           (ph-format "LDBL" 113 -16381 16384 "L")
           (ph-lines "#endif"))))

  ;;; ---- <math.h> ------------------------------------------------------------------------------------------------

  (defun ph-math-h ()
    (ph-cat
     (list (ph-lines
            "#define __STDC_VERSION_MATH_H__ 202311L"
            "typedef float float_t; typedef double double_t;"
            "#define HUGE_VAL __builtin_huge_val()"
            "#define HUGE_VALF __builtin_huge_valf()"
            "#define HUGE_VALL __builtin_huge_vall()"
            "#define INFINITY __builtin_inff()"
            "#define NAN __builtin_nanf(\"\")"
            "#define FP_NAN 0" "#define FP_INFINITE 1" "#define FP_ZERO 2" "#define FP_SUBNORMAL 3"
            "#define FP_NORMAL 4"
            "#define FP_ILOGB0 (-__INT_MAX__ - 1)" "#define FP_ILOGBNAN (-__INT_MAX__ - 1)"
            "#define FP_LLOGB0 (-__LONG_MAX__ - 1L)" "#define FP_LLOGBNAN (-__LONG_MAX__ - 1L)"
            "#define FP_INT_UPWARD 0" "#define FP_INT_DOWNWARD 1" "#define FP_INT_TOWARDZERO 2"
            "#define FP_INT_TONEARESTFROMZERO 3" "#define FP_INT_TONEAREST 4"
            "#define MATH_ERRNO 1" "#define MATH_ERREXCEPT 2" "#define math_errhandling MATH_ERRNO")
           (ph-protos "7.12")
           (ph-protos "F.10")
           (ph-lines
            "static __inline__ int __xm_fpclassify(double __x) { union { double d; unsigned long long u; } __u; unsigned long long __m; __u.d = __x; __m = __u.u & 0x7fffffffffffffffULL; if (__m > 0x7ff0000000000000ULL) return 0; if (__m == 0x7ff0000000000000ULL) return 1; if (__m == 0) return 2; if (__m < 0x0010000000000000ULL) return 3; return 4; }"
            "static __inline__ int __xm_fpclassifyf(float __x) { union { float f; unsigned int u; } __u; unsigned int __m; __u.f = __x; __m = __u.u & 0x7fffffffU; if (__m > 0x7f800000U) return 0; if (__m == 0x7f800000U) return 1; if (__m == 0) return 2; if (__m < 0x00800000U) return 3; return 4; }"
            "static __inline__ int __xm_signbit(double __x) { union { double d; unsigned long long u; } __u; __u.d = __x; return (int)(__u.u >> 63); }"
            "static __inline__ int __xm_signbitf(float __x) { union { float f; unsigned int u; } __u; __u.f = __x; return (int)(__u.u >> 31); }"
            "static __inline__ int __xm_issignaling(double __x) { union { double d; unsigned long long u; } __u; __u.d = __x; return (__u.u & 0x7fffffffffffffffULL) > 0x7ff0000000000000ULL && (__u.u & 0x0008000000000000ULL) == 0; }"
            "static __inline__ int __xm_issignalingf(float __x) { union { float f; unsigned int u; } __u; __u.f = __x; return (__u.u & 0x7fffffffU) > 0x7f800000U && (__u.u & 0x00400000U) == 0; }"
            "#define __xm_bytype(g, x) __builtin_choose_expr(sizeof(x) == sizeof(float), g##f(x), g(x))"
            "#define fpclassify(x) __xm_bytype(__xm_fpclassify, x)"
            "#define signbit(x) __xm_bytype(__xm_signbit, x)"
            "#define issignaling(x) __xm_bytype(__xm_issignaling, x)"
            "#define isnan(x) (fpclassify(x) == FP_NAN)"
            "#define isinf(x) (fpclassify(x) == FP_INFINITE)"
            "#define iszero(x) (fpclassify(x) == FP_ZERO)"
            "#define issubnormal(x) (fpclassify(x) == FP_SUBNORMAL)"
            "#define isnormal(x) (fpclassify(x) == FP_NORMAL)"
            "#define isfinite(x) (fpclassify(x) >= FP_ZERO)"
            "#define iscanonical(x) ((void)(x), 1)"
            "#define iseqsig(x, y) ((x) == (y))"
            "#define isgreater(x, y) __builtin_isgreater(x, y)"
            "#define isgreaterequal(x, y) __builtin_isgreaterequal(x, y)"
            "#define isless(x, y) __builtin_isless(x, y)"
            "#define islessequal(x, y) __builtin_islessequal(x, y)"
            "#define islessgreater(x, y) __builtin_islessgreater(x, y)"
            "#define isunordered(x, y) __builtin_isunordered(x, y)"))))

  ;;; ---- <tgmath.h> ----------------------------------------------------------------------------------------------

  (defun ph-tg (names macro params)
    "a type-generic macro of each of NAMES with the parameters PARAMS, through MACRO"
    (ph-cat (loop for n in names
                  collect (ph-lines (format nil "#define ~A(~A) ~A(~A, ~A)" n params macro n params)))))

  (defun ph-tgmath-h ()
    (ph-cat
     (list (ph-lines
            "#include <math.h>"
            "#define __STDC_VERSION_TGMATH_H__ 202311L"
            "#define __tg_f(x) __builtin_types_compatible_p(__typeof__(+(x)), float)"
            "#define __tg_l(x) __builtin_types_compatible_p(__typeof__(+(x)), long double)"
            "#define __tg3way(isf, isl, ff, fd, fl) __builtin_choose_expr(isl, fl, __builtin_choose_expr(isf, ff, fd))"
            "#define __tg1(g, x) __tg3way(__tg_f(x), __tg_l(x), g##f(x), g(x), g##l(x))"
            "#define __tg1n(g, x, n) __tg3way(__tg_f(x), __tg_l(x), g##f(x, n), g(x, n), g##l(x, n))"
            "#define __tg1rw(g, x, r, w) __tg3way(__tg_f(x), __tg_l(x), g##f(x, r, w), g(x, r, w), g##l(x, r, w))"
            "#define __tg2(g, x, y) __tg3way(__tg_f(x) && __tg_f(y), __tg_l(x) || __tg_l(y), g##f(x, y), g(x, y), g##l(x, y))"
            "#define __tg2n(g, x, y, n) __tg3way(__tg_f(x) && __tg_f(y), __tg_l(x) || __tg_l(y), g##f(x, y, n), g(x, y, n), g##l(x, y, n))"
            "#define __tg3(g, x, y, z) __tg3way(__tg_f(x) && __tg_f(y) && __tg_f(z), __tg_l(x) || __tg_l(y) || __tg_l(z), g##f(x, y, z), g(x, y, z), g##l(x, y, z))"
            "#define __tgn2(g, x, y) __builtin_choose_expr(__tg_l(x) || __tg_l(y), g##l(x, y), g(x, y))"
            "#define __tgn3(g, x, y, z) __builtin_choose_expr(__tg_l(x) || __tg_l(y) || __tg_l(z), g##l(x, y, z), g(x, y, z))"
            "#define __tgn1(g, x) __builtin_choose_expr(__tg_l(x), g##l(x), g(x))")
           (ph-tg '("acos" "asin" "atan" "acosh" "asinh" "atanh" "cos" "sin" "tan" "cosh" "sinh" "tanh" "exp" "log"
                    "sqrt" "fabs" "cbrt" "ceil" "erf" "erfc" "exp2" "expm1" "floor" "ilogb" "lgamma" "llrint"
                    "llround" "log10" "log1p" "log2" "logb" "lrint" "lround" "nearbyint" "rint" "round" "tgamma"
                    "trunc" "acospi" "asinpi" "atanpi" "cospi" "sinpi" "tanpi" "exp10" "exp10m1" "exp2m1" "log10p1"
                    "log2p1" "logp1" "rsqrt" "roundeven" "llogb" "nextup" "nextdown")
                  "__tg1" "x")
           (ph-tg '("frexp" "ldexp" "scalbn" "scalbln" "pown" "rootn" "compoundn") "__tg1n" "x, n")
           (ph-tg '("fromfp" "ufromfp" "fromfpx" "ufromfpx") "__tg1rw" "x, r, w")
           (ph-tg '("atan2" "atan2pi" "copysign" "fdim" "fmax" "fmin" "fmod" "hypot" "nextafter" "pow" "powr"
                    "remainder" "fmaximum" "fminimum" "fmaximum_num" "fminimum_num" "fmaximum_mag" "fminimum_mag"
                    "fmaximum_mag_num" "fminimum_mag_num")
                  "__tg2" "x, y")
           (ph-tg '("remquo") "__tg2n" "x, y, n")
           (ph-tg '("fma") "__tg3" "x, y, z")
           (ph-lines
            "#define nexttoward(x, y) __tg3way(__tg_f(x), __tg_l(x), nexttowardf(x, y), nexttoward(x, y), nexttowardl(x, y))")
           (ph-tg '("fadd" "fsub" "fmul" "fdiv") "__tgn2" "x, y")
           (ph-tg '("ffma") "__tgn3" "x, y, z")
           (ph-tg '("fsqrt") "__tgn1" "x")
           ;; the functions to double are those of long double arguments
           (ph-lines
            "#define dadd(x, y) daddl(x, y)" "#define dsub(x, y) dsubl(x, y)" "#define dmul(x, y) dmull(x, y)"
            "#define ddiv(x, y) ddivl(x, y)" "#define dfma(x, y, z) dfmal(x, y, z)" "#define dsqrt(x) dsqrtl(x)"))))

  ;;; ---- <stdbit.h> ----------------------------------------------------------------------------------------------

  (defun ph-stdbit-h ()
    (ph-cat
     (list (ph-lines
            "#define __STDC_VERSION_STDBIT_H__ 202311L"
            "#define __STDC_ENDIAN_LITTLE__ __ORDER_LITTLE_ENDIAN__"
            "#define __STDC_ENDIAN_BIG__ __ORDER_BIG_ENDIAN__"
            "#define __STDC_ENDIAN_NATIVE__ __BYTE_ORDER__")
           (ph-protos "7.18" '(("stdc_has_single_bit" . "_Bool")))
           (ph-lines
            "#define __sb_t(x, T) __builtin_types_compatible_p(__typeof__(x), T)"
            "#define __sb(f, x) __builtin_choose_expr(__sb_t(x, unsigned char), f##_uc(x), __builtin_choose_expr(__sb_t(x, unsigned short), f##_us(x), __builtin_choose_expr(__sb_t(x, unsigned int), f##_ui(x), __builtin_choose_expr(__sb_t(x, unsigned long), f##_ul(x), f##_ull(x)))))")
           (ph-cat
            (loop for n in '("leading_zeros" "leading_ones" "trailing_zeros" "trailing_ones" "first_leading_zero"
                             "first_leading_one" "first_trailing_zero" "first_trailing_one" "count_zeros"
                             "count_ones" "has_single_bit" "bit_width" "bit_floor" "bit_ceil")
                  collect (ph-lines (format nil "#define stdc_~A(x) __sb(stdc_~A, x)" n n)))))))

  (defun ph-fenv-h ()
    (ph-lines
     "#define __STDC_VERSION_FENV_H__ 202311L"
     "typedef unsigned char fenv_t; typedef unsigned char femode_t; typedef unsigned char fexcept_t;"
     "#define FE_TONEAREST 0"
     "#define FE_ALL_EXCEPT 0"
     "#define FE_DFL_ENV ((const fenv_t *)0)"
     "#define FE_DFL_MODE ((const femode_t *)0)"
     "int feclearexcept(int);"
     "int fegetexceptflag(fexcept_t *, int);"
     "int feraiseexcept(int);"
     "int fesetexcept(int);"
     "int fesetexceptflag(const fexcept_t *, int);"
     "int fetestexceptflag(const fexcept_t *, int);"
     "int fetestexcept(int);"
     "int fegetmode(femode_t *);"
     "int fegetround(void);"
     "int fesetmode(const femode_t *);"
     "int fesetround(int);"
     "int fegetenv(fenv_t *);"
     "int feholdexcept(fenv_t *);"
     "int fesetenv(const fenv_t *);"
     "int feupdateenv(const fenv_t *);"))

  (defparameter *math-preludes*
    (list (list "math.h" (ph-math-h))
          (list "float.h" (ph-float-h))
          (list "tgmath.h" (ph-tgmath-h))
          (list "stdbit.h" (ph-stdbit-h))
          (list "stdckdint.h"
                (ph-lines "#define __STDC_VERSION_STDCKDINT_H__ 202311L"
                          "#define ckd_add(r, a, b) __builtin_add_overflow((a), (b), (r))"
                          "#define ckd_sub(r, a, b) __builtin_sub_overflow((a), (b), (r))"
                          "#define ckd_mul(r, a, b) __builtin_mul_overflow((a), (b), (r))"))
          (list "fenv.h" (ph-fenv-h)))))
