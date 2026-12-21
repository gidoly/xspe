;; A64's SIMD and FP as a guest: a program of words llvm-mc encoded (LLVM
;; 19.1.7, -mattr=+neon,+crypto,+crc), one of each group (integer three
;; same, long, by element, shifts, permutes, the modified immediates, the
;; crypto, CRC32, the vector and scalar FP under an FPCR with its modes
;; set, the loads and stores of V registers at the top of the 39-bit space),
;; run by the interpreter (a64-run). The same file is evaluated (a64_vprog:
;; ctil --eval, with run.lisp calling main) and lowered to C (lower_a64v):
;; both must print the same. tests/isa/a64/qemu checks the values.
(in-package :isa.a64)

(defconstant +org+ #x10000)
(defparameter *prog*
  (coerce
   (list
         #x4E228420    ; add v0.16b, v1.16b, v2.16b
         #x4E650C83    ; sqadd v3.8h, v4.8h, v5.8h
         #x6EE82CE6    ; uqsub v6.2d, v7.2d, v8.2d
         #x4EAB9549    ; mla v9.4s, v10.4s, v11.4s
         #x4EAEC1AC    ; smull2 v12.2d, v13.4s, v14.4s
         #x0F77320F    ; sqdmlal v15.4s, v16.4h, v7.h[3]
         #x2EB45672    ; urshl v18.2s, v19.2s, v20.2s
         #x4F0D9ED5    ; sqrshrn2 v21.16b, v22.8h, #3
         #x6F411717    ; usra v23.2d, v24.2d, #63
         #x6F1B4759    ; sri v25.8h, v26.8h, #5
         #x4E205B9B    ; cnt v27.16b, v28.16b
         #x6E600BDD    ; rev32 v29.8h, v30.8h
         #x4E71B81F    ; addv h31, v0.8h
         #x6EB03841    ; uaddlv d1, v2.4s
         #x4E052062    ; tbl v2.16b, { v3.16b, v4.16b }, v5.16b
         #x6E0848E6    ; ext v6.16b, v7.16b, v8.16b, #9
         #x4E897907    ; zip2 v7.4s, v8.4s, v9.4s
         #x0E0A1928    ; uzp1 v8.8b, v9.8b, v10.8b
         #x6F05E4C9    ; movi v9.2d, #0xff00ff0000ffff00
         #x6F00364A    ; bic v10.4s, #18, lsl #8
         #x4E16058B    ; dup v11.8h, v12.h[5]
         #x4E141C6C    ; mov v12.s[2], w3
         #x4E183DCD    ; mov x13, v14.d[1]
         #x4E1A2DEE    ; smov x14, v15.h[6]
         #x4EF2E230    ; pmull2 v16.1q, v17.2d, v18.2d
         #x4E284A93    ; aese v19.16b, v20.16b
         #x4E287AB4    ; aesimc v20.16b, v21.16b
         #x5E1742D5    ; sha256h q21, q22, v23.4s
         #x5E281AF6    ; sha1su1 v22.4s, v23.4s
         #x9AD15E0F    ; crc32cx w15, w16, x17
         #xD51B4419    ; msr FPCR, x25
         #x4E3AD738    ; fadd v24.4s, v25.4s, v26.4s
         #x4E7BCF59    ; fmla v25.2d, v26.2d, v27.2d
         #x4FBC937A    ; fmul v26.4s, v27.4s, v28.s[1]
         #x6E7DE79B    ; fcmge v27.2d, v28.2d, v29.2d
         #x4EA1DBBC    ; frecpe v28.4s, v29.4s
         #x0EBFFFDD    ; frsqrts v29.2s, v30.2s, v31.2s
         #x4F38FFFE    ; fcvtzs v30.4s, v31.4s, #8
         #x4E61D81F    ; scvtf v31.2d, v0.2d
         #x4E616820    ; fcvtn2 v0.4s, v1.2d
         #x0E617841    ; fcvtl v1.2d, v2.2s
         #x6E30C862    ; fmaxnmv s2, v3.4s
         #x7E70D883    ; faddp d3, v4.2d
         #x1F461CA4    ; fmadd d4, d5, d6, d7
         #x1E2718C5    ; fdiv s5, s6, s7
         #x1E61C0E6    ; fsqrt d6, d7
         #x1E63C107    ; fcvt h7, d8
         #x9E790132    ; fcvtzu x18, d9
         #x9E230268    ; ucvtf s8, x19
         #x1E6B2140    ; fcmp d10, d11
         #x1E2BBD49    ; fcsel s9, s10, s11, lt
         #x1E67416A    ; frintx d10, d11
         #x9EAE0174    ; fmov x20, v11.d[1]
         #xD2C00FF5    ; mov x21, #545460846592
         #x3C810EAC    ; str q12, [x21, #16]!
         #xAD7FBAAD    ; ldp q13, q14, [x21, #-16]
         #x4C9F8AAF    ; st2 { v15.4s, v16.4s }, [x21], #32
         #x4D60E6B1    ; ld4r { v17.8h, v18.8h, v19.8h, v20.8h }, [x21]
         #x4D4092B5    ; ld1 { v21.s }[3], [x21]
         #xBA1802F6    ; adcs x22, x23, x24
         #x5AC00317    ; rbit w23, w24
         #xD53B443A)   ; mrs x26, FPSR
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (62)) *prog*))
(defvar *cpu* (make-a64))
(declaim (type a64 *cpu*))

(defun show (r)
  (declare (type (unsigned-byte 8) r))
  (host-write-string "x")
  (host-write-dec r)
  (host-write-string " ")
  (host-write-hex (aref (a64-x *cpu*) r) 16)
  (host-newline))
(defun show-v (r)
  (declare (type (unsigned-byte 8) r))
  (host-write-string "v")
  (host-write-dec r)
  (host-write-string " ")
  (host-write-hex (ldb (byte 64 64) (aref (a64-v *cpu*) r)) 16)
  (host-write-hex (ldb (byte 64 0) (aref (a64-v *cpu*) r)) 16)
  (host-newline))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (host-wmem-reserve 39)
    (dotimes (i (length *prog*))
      (with-isa (a64) (set-mem 32 (+ +org+ (* 4 i)) (aref *prog* i))))
    (dotimes (r 32)
      (setf (aref (a64-x cpu) r) (wrap 64 (* (+ r 1) #x0123456789ABCDEF)))
      (setf (aref (a64-v cpu) r) (wrap 128 (* (+ r 7) #x3F8123456789ABCDEF0123456789ABCD))))
    (setf (a64-pc cpu) +org+)
    (let ((n (a64-run cpu (+ +org+ (* 4 (length *prog*))) 100)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (a64-exc cpu))
      (host-write-string " nzcv ")
      (host-write-dec (a64-nzcv cpu))
      (host-write-string " fpsr ")
      (host-write-hex (a64-fpsr cpu) 8)
      (host-newline))
    (dotimes (r 32) (show r))
    (dotimes (r 32) (show-v r))))

#-ctil (main)
