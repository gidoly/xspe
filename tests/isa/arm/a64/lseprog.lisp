;; A64's atomics (lse.lisp) as a guest program: words llvm-mc encoded (LLVM
;; 23.1.5, -mattr=+lse), run by the interpreter (a64-run) on four doublewords
;; at the top of the 39-bit space. The same file is evaluated (a64_lseprog:
;; ctil --eval, with run.lisp calling main) and lowered to C (lower_a64lse:
;; the plain read and write; lower_a64lse_cas: the unix resolute's host
;; atomics, tests/core/casmode.lisp); all three must print the same.
(in-package :isa.a64)

(defconstant +org+ #x10000)
(defconstant +data+ #x7F00000000)
(defparameter *prog*
  (coerce
   (list #xD2C00FE9    ; movz x9, #0x7f, lsl #32
         #x9100412A    ; add x10, x9, #16
         #x9100812B    ; add x11, x9, #32
         #x9100C12C    ; add x12, x9, #48
         #xF8E10122    ; ldaddal x1, x2, [x9]
         #x78234144    ; ldsmaxh w3, w4, [x10]
         #x38252166    ; ldeorb w5, w6, [x11]
         #xB8678188    ; swpl w7, w8, [x12]
         #xC8AD7D2E    ; cas x13, x14, [x9]: not equal
         #xC8EDFD2F    ; casal x13, x15, [x9]: equal
         #x48307D52    ; casp x16, x17, x18, x19, [x10]: not equal
         #x4870FD52    ; caspal x16, x17, x18, x19, [x10]: equal
         #xB8347175    ; ldumin w20, w21, [x11]
         #xF876319F    ; stsetl x22, [x12]
         #x78B71178    ; ldclrah w23, w24, [x11]
         #x3839519A)   ; ldsminb w25, w26, [x12]
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (16)) *prog*))
(defvar *cpu* (make-a64))
(declaim (type a64 *cpu*))

(defun show (what v)
  (declare (type (unsigned-byte 64) v))
  (host-write-string what)
  (host-write-hex v 16)
  (host-newline))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (host-wmem-reserve 39)
    (dotimes (i (length *prog*))
      (with-isa (a64) (set-mem 32 (+ +org+ (* 4 i)) (aref *prog* i))))
    (dotimes (i 8)
      (with-isa (a64) (set-mem 64 (+ +data+ (* 8 i)) (wrap 64 (* (+ i 1) #xF0E1D2C3B4A59687)))))
    (dotimes (r 32)
      (setf (aref (a64-x cpu) r) (wrap 64 (* (+ r 1) #x0123456789ABCDEF))))
    (setf (a64-pc cpu) +org+)
    (let ((n (a64-run cpu (+ +org+ (* 4 (length *prog*))) 100)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (a64-exc cpu))
      (host-newline))
    (dotimes (r 32)
      (host-write-string "x")
      (host-write-dec r)
      (show " " (aref (a64-x cpu) r)))
    (dotimes (i 8)
      (host-write-string "m")
      (host-write-dec (* 8 i))
      (show " " (with-isa (a64) (mem 64 (+ +data+ (* 8 i))))))))

#-ctil (main)
