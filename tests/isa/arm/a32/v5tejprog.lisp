;; ARMv5TEJ (arm926ej) program evaluated (a32_v5tej_prog) and lowered to C (lower_a32_v5tej):
;; CP15 MIDR, QADD, CLZ, SMLABB, BLX into Thumb-1 and BX return; both must print the same.
(in-package :isa.a32)

(defconstant +org+ #x10000)
(defparameter *prog*
  (coerce
   (list #x0F10 #xEE10   ;  0: mrc p15, 0, r0, c0, c0, 0  (MIDR = 0x41069265)
         #x147F #xE3A0   ;  4: mov r1, #0x7f000000
         #x18FF #xE281   ;  8: add r1, r1, #0x00ff0000
         #x1CFF #xE281   ;  C: add r1, r1, #0x0000ff00
         #x10FF #xE281   ; 10: add r1, r1, #0x000000ff
         #x2001 #xE3A0   ; 14: mov r2, #1
         #x3051 #xE102   ; 18: qadd r3, r1, r2            (0x7fffffff, Q=1)
         #x4F13 #xE16F   ; 1C: clz r4, r3                 (1)
         #x5007 #xE3A0   ; 20: mov r5, #7
         #x6009 #xE3A0   ; 24: mov r6, #9
         #x4685 #xE107   ; 28: smlabb r7, r5, r6, r4      (64)
         #x8009 #xE28F   ; 2C: add r8, pc, #9             (0x1003d, Thumb)
         #xFF38 #xE12F   ; 30: blx r8
         #x9055 #xE3A0   ; 34: mov r9, #0x55
         #x0001 #xEA00   ; 38: b 0x10044 <done>
         #x212A          ; 3C: movs r1, #42               (Thumb)
         #x187F          ; 3E: adds r7, r7, r1            (106 = 0x6a)
         #x4770          ; 40: bx lr
         #x0000)         ; 42: pad
   'vector))
(declaim (type (simple-array (unsigned-byte 16) (34)) *prog*))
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
      (with-isa (a32) (set-mem 16 (+ +org+ (* 2 i)) (aref *prog* i))))
    (setf (arm-pc cpu) +org+)
    (let ((n (arm-run cpu (+ +org+ (* 2 (length *prog*))) 200)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (arm-exc cpu))
      (host-write-string " cpsr ")
      (host-write-hex (arm-cpsr cpu) 8)
      (host-newline))
    (dotimes (r 10) (show r))))

#-ctil (main)
