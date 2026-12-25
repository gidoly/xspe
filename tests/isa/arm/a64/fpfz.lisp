;; Verify fp-out FZ before-rounding underflow guard in :hle builds across :f16, :f32, and :f64:
;; normal results skip the flag evaluation completely, subnormals flush to signed zero,
;; exact |v| == min_normal rounded up from < min_normal flushes to signed zero, and
;; exact |v| == min_normal without underflow stays min_normal.
(in-package :isa.a64)

(defvar *cpu* (make-a64))
(declaim (type a64 *cpu*))
(defvar *fl-evals* 0)
(declaim (type (unsigned-byte 32) *fl-evals*))

(defun fz-check (label got want)
  (declare (type (unsigned-byte 64) got want))
  (if (= got want)
      (host-write-string "ok ")
      (host-write-string "FAIL "))
  (host-write-string label)
  (host-write-string " ")
  (host-write-hex got 16)
  (host-newline))

;; FPCR: FZ bit 24 (#x1000000), FZ16 bit 19 (#x80000)
(defconstant +fz32+ #x1000000)
(defconstant +fz16+ #x1080000)

(define-entry main "main" ()
  (let ((cpu *cpu*))
    ;; 1. Verify fp-out does not evaluate FL on normal floats (zero slow-path calls)
    (setq *fl-evals* 0)
    (let ((r16 (fp-out :f16 +fz16+ #x3C00 (progn (setq *fl-evals* (+ *fl-evals* 1)) 8)))
          (r32 (fp-out :f32 +fz32+ #x3F800000 (progn (setq *fl-evals* (+ *fl-evals* 1)) 8)))
          (r64 (fp-out :f64 +fz32+ #x3FF0000000000000 (progn (setq *fl-evals* (+ *fl-evals* 1)) 8))))
      (declare (type (unsigned-byte 16) r16) (type (unsigned-byte 32) r32) (type (unsigned-byte 64) r64))
      (fz-check "f16 normal" r16 #x3C00)
      (fz-check "f32 normal" r32 #x3F800000)
      (fz-check "f64 normal" r64 #x3FF0000000000000)
      (fz-check "normal fl evals" *fl-evals* 0))

    ;; 2. Subnormals flush to signed zero
    (fz-check "f16 +subnormal" (fp-out :f16 +fz16+ (fmul :f16 0 #x0400 #x3800) (fflags fmul :f16 0 #x0400 #x3800 :tiny :before)) #x0000)
    (fz-check "f16 -subnormal" (fp-out :f16 +fz16+ (fmul :f16 0 #x8400 #x3800) (fflags fmul :f16 0 #x8400 #x3800 :tiny :before)) #x8000)
    (fz-check "f32 +subnormal" (fp-mul-32 cpu +fz32+ #x00800000 #x3F000000) #x00000000)
    (fz-check "f32 -subnormal" (fp-mul-32 cpu +fz32+ #x80800000 #x3F000000) #x80000000)
    (fz-check "f64 +subnormal" (fp-mul-64 cpu +fz32+ #x0010000000000000 #x3FE0000000000000) #x0000000000000000)
    (fz-check "f64 -subnormal" (fp-mul-64 cpu +fz32+ #x8010000000000000 #x3FE0000000000000) #x8000000000000000)

    ;; 3. Exact |v| == min_normal rounded up from < min_normal (before-rounding underflow -> signed zero)
    (fz-check "f16 +min_norm tiny->+0" (fp-out :f16 +fz16+ (fmul :f16 0 #x0400 #x3BFF) (fflags fmul :f16 0 #x0400 #x3BFF :tiny :before)) #x0000)
    (fz-check "f16 -min_norm tiny->-0" (fp-out :f16 +fz16+ (fmul :f16 0 #x8400 #x3BFF) (fflags fmul :f16 0 #x8400 #x3BFF :tiny :before)) #x8000)
    (fz-check "f32 +min_norm tiny->+0" (fp-mul-32 cpu +fz32+ #x00800000 #x3F7FFFFF) #x00000000)
    (fz-check "f32 -min_norm tiny->-0" (fp-mul-32 cpu +fz32+ #x80800000 #x3F7FFFFF) #x80000000)
    (fz-check "f64 +min_norm tiny->+0" (fp-mul-64 cpu +fz32+ #x0010000000000000 #x3FEFFFFFFFFFFFFF) #x0000000000000000)
    (fz-check "f64 -min_norm tiny->-0" (fp-mul-64 cpu +fz32+ #x8010000000000000 #x3FEFFFFFFFFFFFFF) #x8000000000000000)
    (fz-check "f32 fma min_norm tiny->+0" (fp-muladd-32 cpu +fz32+ #x00000000 #x00800000 #x3F7FFFFF) #x00000000)

    ;; 4. Exact |v| == min_normal with no underflow stays min_normal
    (fz-check "f16 +min_norm exact" (fp-out :f16 +fz16+ (fmul :f16 0 #x0400 #x3C00) (fflags fmul :f16 0 #x0400 #x3C00 :tiny :before)) #x0400)
    (fz-check "f16 -min_norm exact" (fp-out :f16 +fz16+ (fmul :f16 0 #x8400 #x3C00) (fflags fmul :f16 0 #x8400 #x3C00 :tiny :before)) #x8400)
    (fz-check "f32 +min_norm exact" (fp-mul-32 cpu +fz32+ #x00800000 #x3F800000) #x00800000)
    (fz-check "f32 -min_norm exact" (fp-mul-32 cpu +fz32+ #x80800000 #x3F800000) #x80800000)
    (fz-check "f64 +min_norm exact" (fp-mul-64 cpu +fz32+ #x0010000000000000 #x3FF0000000000000) #x0010000000000000)
    (fz-check "f64 -min_norm exact" (fp-mul-64 cpu +fz32+ #x8010000000000000 #x3FF0000000000000) #x8010000000000000)
    (fz-check "f32 fma min_norm exact" (fp-muladd-32 cpu +fz32+ #x00000000 #x00800000 #x3F800000) #x00800000)))
