;; A64's pointer authentication with the keys an HLE system gives
;; (src/isa/a64/pauth.lisp) as a guest program: words llvm-mc encoded (LLVM
;; 23.1.5, -mattr=+pauth), run by the interpreter (a64-run) in the a78c
;; model. The same file is evaluated (a64_pacprog: ctil --eval, with run.lisp
;; calling main) and lowered to C in hle and in mle (lower_a64pac_hle,
;; lower_a64pac_mle, with tests/isa/a64/pckeys.lisp's and pckmle.lisp's build
;; models); all three must print the same. tests/isa/a64/pacfold.cmake then
;; checks that the lowered C reads no key and no enable bit at run time: the
;; build's keys are literals in it.
(in-package :isa.a64)

(defconstant +org+ #x10000)
(defparameter *prog*
  (coerce
   (list #xDAC103E1    ; pacia x1, sp
         #xAA0103E2    ; mov x2, x1: the signed pointer kept
         #xDAC113E1    ; autia x1, sp: x1 again
         #xD503233F    ; paciasp: x30 signed with sp
         #xAA1E03E3    ; mov x3, x30
         #xD50323BF    ; autiasp: x30 again
         #xDAC10883    ; pacda x3, x4
         #xDAC11883    ; autda x3, x4: x3 is x30's signed value again
         #xDAC10CC5    ; pacdb x5, x6: EnDB 0, x5 kept
         #xDAC11046    ; autia x6, x2: another modifier, not canonical
         #x9ACD318B)   ; pacga x11, x12, x13: APGAKey
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (11)) *prog*))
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
    (dotimes (r 32)
      (setf (aref (a64-x cpu) r) (logand (wrap 64 (* (+ r 1) #x0123456789ABCDEF)) #x3FFFFFFFFF)))
    (setf (aref (a64-x cpu) 12) #xFB623599DA6E8127
          (aref (a64-x cpu) 13) #x477D469DEC0B8762
          (aref (a64-x cpu) 31) #x7FFFF000)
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
      (show " " (aref (a64-x cpu) r)))))

#-ctil (main)
