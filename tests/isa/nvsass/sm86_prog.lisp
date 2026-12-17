;; SPDX-License-Identifier: GPL-3.0-or-later
;; SM86 as a guest: a program of encodings from gen/enc.lisp, laid out by the
;; assembler (asm.lisp), run by the warp step on two lanes with different
;; inputs, one step for each instruction (no control flow yet). The uniform
;; instructions write the warp's registers. The same file is evaluated
;; (sm86_prog: ctil --eval, with run.lisp calling main) and lowered to C
;; (lower_sm86): both must print the same.
(in-package :isa.nvsass)

(defconstant +org+ #x10000)
(defparameter *prog*
  (sm86-program
   (list (list 'iadd3-rr :rd 3 :ra 1 :rb 2 :rc 255 :p 0)         ; r3 = r1 + r2, P0 the carry
         (list 'iadd3-rr :rd 4 :ra 1 :rb 2 :rc 255 :b-neg 1)     ; r4 = r1 - r2
         (list 'imad-rr :rd 5 :ra 1 :rb 2 :rc 3)                 ; r5 = r1 * r2 + r3
         (list 'lop3-rr :rd 6 :ra 1 :rb 2 :rc 3 :lut #x96)
         (list 'shf-ir :rd 7 :ra 1 :imm 4 :rc 2 :right 1 :dtype 3)
         (list 'flo-rr :rd 8 :rb 2)
         (list 'isetp-rr :ra 1 :rb 2 :cmp 1 :signed 1 :pred-d 1 :pred-dn 2)
         (list 'sel-rr :rd 9 :ra 1 :rb 2 :pred-s 1)
         (list 'lea-rr :rd 10 :ra 1 :rb 2 :shift 3)
         (list 'prmt-ir :rd 11 :ra 1 :imm #x0123 :rc 255)
         (list 'imad-wide-rr :rd 12 :ra 1 :rb 2 :rc 255 :signed 1)
         (list 's2r :rd 14 :sr 0)
         (list 'umov-ir :rd 1 :imm 40)                           ; UR1 = 40
         (list 'uldc :urd 2 :bank 0 :offset 8 :type 4)           ; UR2 = c[0][8]
         (list 'uiadd3-rr :rd 3 :ra 1 :rb 2 :rc 63)              ; UR3 = UR1 + UR2
         (list 'iadd3-ur :rd 15 :ra 1 :ub 3 :rc 255)             ; r15 = r1 + UR3
         (list 'mov-ir :rd 16 :imm 99 :pred 0)                   ; @P0
         (list 'imnmx-rr :rd 17 :ra 1 :rb 2 :signed 1 :pred-s 1 :pred-s-not 1))
   :code +org+))
(declaim (type (simple-array (unsigned-byte 128) (18)) *prog*))
(defvar *warp* (make-sm86-warp))
(declaim (type sm86-warp *warp*))

(defun show (lane r)
  (declare (type (unsigned-byte 8) lane r))
  (host-write-string "lane ")
  (host-write-dec lane)
  (host-write-string " r")
  (host-write-dec r)
  (host-write-string " ")
  (host-write-hex (aref (sm86-r (aref (sm86-warp-lanes *warp*) lane)) r) 8)
  (host-newline))

(define-entry main "main" ()
  (let* ((w *warp*) (l0 (aref (sm86-warp-lanes w) 0)) (l1 (aref (sm86-warp-lanes w) 1)))
    (dotimes (i (length *prog*))
      (with-isa (sm86) (set-mem 128 (+ +org+ (* 16 i)) (aref *prog* i))))
    (setf (aref *sm86-cb* 2) 2)
    (setf (aref (sm86-r l0) 1) #xFFFFFFF0 (aref (sm86-r l0) 2) 7
          (aref (sm86-r l1) 1) 100 (aref (sm86-r l1) 2) #x80000001)
    (setf (sm86-warp-mask w) 3 (sm86-warp-pc w) +org+)
    (dotimes (i (length *prog*)) (sm86-warp-step w))
    (host-write-string "pc ")
    (host-write-hex (sm86-warp-pc w) 8)
    (host-write-string " exc ")
    (host-write-dec (sm86-warp-exc w))
    (host-write-string " ur3 ")
    (host-write-hex (aref *sm86-ur* 3) 8)
    (host-newline)
    (dotimes (lane 2)
      (let ((cpu (aref (sm86-warp-lanes w) lane)))
        (dotimes (r 17) (show lane (+ r 1)))
        (host-write-string "p0 p1 p2 ")
        (host-write-dec (bit-at (sm86-pr cpu) 0))
        (host-write-dec (bit-at (sm86-pr cpu) 1))
        (host-write-dec (bit-at (sm86-pr cpu) 2))
        (host-newline)))))

#-ctil (main)
