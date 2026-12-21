;; ARMv3 (arm7di) program evaluated (a32_v3_prog) and lowered to C (lower_a32_v3):
;; data processing loop, MUL, MLA, STR, SWP, LDR, MRS; both must print the same.
(in-package :isa.a32)

(defconstant +org+ #x10000)
(defparameter *prog*
  (coerce
   (list #xE3A00000   ;  0: mov r0, #0
         #xE3A0100A   ;  4: mov r1, #10
         #xE0800001   ;  8: add r0, r0, r1
         #xE2511001   ;  C: subs r1, r1, #1
         #x1AFFFFFC   ; 10: bne 0x10008
         #xE0020090   ; 14: mul r2, r0, r0
         #xE0230092   ; 18: mla r3, r2, r0, r0
         #xE3A04A12   ; 1C: mov r4, #0x12000
         #xE5843000   ; 20: str r3, [r4]
         #xE1045092   ; 24: swp r5, r2, [r4]
         #xE5946000   ; 28: ldr r6, [r4]
         #xE10F7000)  ; 2C: mrs r7, cpsr
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (12)) *prog*))
(defvar *cpu* (make-arm))
(declaim (type arm *cpu*))

(defun show (r)
  (declare (type (unsigned-byte 8) r))
  (host-write-string "r")
  (host-write-dec r)
  (host-write-string " ")
  (host-write-hex (aref (arm-r *cpu*) r) 8)
  (host-newline))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (arm-reset cpu)
    (dotimes (i (length *prog*))
      (with-isa (a32) (set-mem 32 (+ +org+ (* 4 i)) (aref *prog* i))))
    (setf (arm-pc cpu) +org+)
    (let ((n (arm-run cpu (+ +org+ (* 4 (length *prog*))) 200)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (arm-exc cpu))
      (host-write-string " cpsr ")
      (host-write-hex (arm-cpsr cpu) 8)
      (host-newline))
    (dotimes (r 8) (show r))))

#-ctil (main)
