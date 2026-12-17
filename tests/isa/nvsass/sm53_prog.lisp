;; SM53 as a guest: a program of encodings from gen/enc.lisp, laid out by the
;; assembler (asm.lisp, with its scheduling words), run by the warp step on
;; two lanes with different inputs until both EXIT. The same file is evaluated
;; (sm53_prog: ctil --eval, with run.lisp calling main) and lowered to C
;; (lower_sm53): both must print the same.
(in-package :isa.nvsass)

(defconstant +org+ #x10000)
(defparameter *prog*
  (sm53-program
   (list (list 'iadd-r :rd 3 :ra 1 :rb 2)                          ; r3 = r1 + r2
         (list 'iadd-r :rd 4 :ra 1 :rb 2 :avg 1 :cc 1)             ; r4 = r1 - r2, CC
         (list 'iadd-r :rd 5 :ra 1 :rb 2 :x 1)                     ; r5 = r1 + r2 + C
         (list 'lop3-r :rd 6 :ra 1 :rb 2 :rc 3 :lut #x96 :pred-d 7)
         (list 'shl-i :rd 7 :ra 1 :imm 4)
         (list 'shr-i :rd 8 :ra 4 :imm 3 :signed 1)
         (list 'bfe-i :rd 9 :ra 3 :imm #x0C04 :signed 1)
         (list 'flo-r :rd 10 :rb 2)
         (list 'isetp-r :ra 1 :rb 2 :cmp 1 :signed 1 :pred-s 7 :pred-d 0 :pred-dn 1)
         (list 'sel-r :rd 11 :ra 1 :rb 2 :pred-s 0)
         (list 'iscadd-i :rd 12 :ra 1 :imm 3 :shift 2)
         (list 'mov32i :rd 13 :imm32 #x2000)
         (list 'stg :rd 3 :ra 13 :offset 0 :size 4)
         (list 'ldg :rd 14 :ra 13 :offset 0 :size 1)
         (list 'sts :rd 4 :ra 255 :offset 8 :size 4)
         (list 'lds :rd 15 :ra 255 :offset 10 :size 3)
         (list 'popc-r :rd 16 :rb 4)
         (list 'mov32i :rd 17 :imm32 99 :pred 0)                   ; @P0
         (list 'imnmx-r :rd 18 :ra 1 :rb 2 :signed 1 :pred-s 1 :pred-s-not 1)
         (list 'exit))
   :code +org+))
(declaim (type (simple-array (unsigned-byte 64) (27)) *prog*))
(defvar *warp* (make-sm53-warp))
(declaim (type sm53-warp *warp*))

(defun show (lane r)
  (declare (type (unsigned-byte 8) lane r))
  (host-write-string "lane ")
  (host-write-dec lane)
  (host-write-string " r")
  (host-write-dec r)
  (host-write-string " ")
  (host-write-hex (aref (sm53-r (aref (sm53-warp-lanes *warp*) lane)) r) 8)
  (host-newline))

(define-entry main "main" ()
  (let* ((w *warp*) (l0 (aref (sm53-warp-lanes w) 0)) (l1 (aref (sm53-warp-lanes w) 1)))
    (dotimes (i (length *prog*))
      (with-isa (sm53) (set-mem 64 (+ +org+ (* 8 i)) (aref *prog* i))))
    (setf (aref (sm53-r l0) 1) #xFFFFFFF0 (aref (sm53-r l0) 2) 7
          (aref (sm53-r l1) 1) 100 (aref (sm53-r l1) 2) #x80000001)
    (sm53-warp-start w 3 +org+ 0)
    (sm53-warp-run w 100)
    (host-write-string "pc ")
    (host-write-hex (sm53-warp-pc w) 8)
    (host-write-string " exc ")
    (host-write-dec (sm53-warp-exc w))
    (host-newline)
    (dotimes (lane 2)
      (let ((cpu (aref (sm53-warp-lanes w) lane)))
        (dotimes (r 18) (show lane (+ r 1)))
        (host-write-string "p0 p1 cc ")
        (host-write-dec (bit-at (sm53-pr cpu) 0))
        (host-write-dec (bit-at (sm53-pr cpu) 1))
        (host-write-string " ")
        (host-write-dec (sm53-cc cpu))
        (host-newline)))))

#-ctil (main)
