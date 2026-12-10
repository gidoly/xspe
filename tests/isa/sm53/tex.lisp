;; SM53's texture forms (src/isa/sm53/tex.lisp): which registers each form reads and writes. The core's
;; SHADE-TEX-SAMPLE and SHADE-TEX-FETCH are defined again here to give a tag for each component: the component k
;; (bits 31-28), the dimension (27-24), the level's kind (23-20, F for a fetch), the flags (19-16), the handle's
;; low byte (15-8) and the x coordinate's low byte (7-0). So each register shows which component it got, and from
;; which sample. The expected words come from the layouts in the header of tex.lisp ([SCARLETNX] forms.c and
;; emit_texture.c), not from a run.
;;
;;   1 TEXS 2D (ttype 1), Ra R10 (x), Rb R11, RD2 R2, swz 4 (xyzw), handle word 3: R0-R3 components 0-3
;;   2 TEXS 2D, RD2 RZ, swz 6 (yw), Rd R4: R4 component 1, R5 component 3
;;   3 TEXS ARRAY_2D (ttype 7), Ra R12 (the layer, then x in R13): flags 4 (array), x R13's byte
;;   4 TEX 2D, mask 1010 (y and w), Rd R6: R6 component 1, R7 component 3
;;   5 TLDS 2D.LZ (ttype 2), Rd R8, RD2 RZ, swz 4 (xy): a fetch, R8 component 0, R9 component 1
;;   6 TEX.B 2D (ttype 1), Rb R20 (handle #x77), mask 1010 (y and w), Rd R16: R16 component 1, R17 component 3
;;   7 TLD.B 2D (ttype 1), Rb R20 (handle #x77), R21 (level), mask 0011 (x and y), Rd R18: R18 component 0, R19 component 1
(in-package :isa.sm53)

(defun core::shade-tex-sample (k handle dim lod-kind flags x y z ref lod)
  (declare (type (unsigned-byte 32) k handle dim lod-kind flags x y z ref lod) (ignore y z ref lod))
  (logior (ash k 28) (ash dim 24) (ash lod-kind 20) (ash flags 16) (ash (logand handle 255) 8) (logand x 255)))

(defun core::shade-tex-fetch (k handle dim flags x y z lod)
  (declare (type (unsigned-byte 32) k handle dim flags x y z lod) (ignore y z lod))
  (logior (ash k 28) (ash dim 24) (ash 15 20) (ash flags 16) (ash (logand handle 255) 8) (logand x 255)))

(defconstant +org+ #x10000)
(defparameter *prog*
  (sm53-program
   (list (list 'texs :rd 0 :ra 10 :rb 11 :rd2 2 :offset 3 :swz 4 :ttype 1 :fp32 1)
         (list 'texs :rd 4 :ra 10 :rb 11 :rd2 255 :offset 3 :swz 6 :ttype 1 :fp32 1)
         (list 'texs :rd 14 :ra 12 :rb 11 :rd2 255 :offset 3 :swz 0 :ttype 7 :fp32 1)
         (list 'tex :rd 6 :ra 10 :rb 255 :offset 3 :ttype 1 :mask 10)
         (list 'tlds :rd 8 :ra 10 :rb 11 :rd2 255 :offset 3 :swz 4 :ttype 2 :fp32 1)
         (list 'tex-b :rd 16 :ra 10 :rb 20 :ttype 1 :mask 10)
         (list 'tld-b :rd 18 :ra 10 :rb 20 :ttype 1 :lod 1 :mask 3)
         (list 'exit))
   :code +org+))
(declaim (type (simple-array (unsigned-byte 64) (11)) *prog*))
(defvar *warp* (make-sm53-warp))
(declaim (type sm53-warp *warp*))

(define-entry main "main" ()
  (let* ((w *warp*) (l0 (aref (sm53-warp-lanes w) 0)))
    (dotimes (i (length *prog*))
      (with-isa (sm53) (set-mem 64 (+ +org+ (* 8 i)) (aref *prog* i))))
    (setf (aref *sm53-th* 3) #x00100042)
    (setf (aref (sm53-r l0) 10) #x3F0000A1 (aref (sm53-r l0) 11) #x3F0000B2
          (aref (sm53-r l0) 12) 5 (aref (sm53-r l0) 13) #x3F0000C3
          (aref (sm53-r l0) 20) #x00100077 (aref (sm53-r l0) 21) 0)
    (sm53-warp-start w 1 +org+ 0)
    (sm53-warp-run w 100)
    (host-write-string "exc ") (host-write-dec (sm53-warp-exc w)) (host-newline)
    (dolist (r '(0 1 2 3 4 5 14 6 7 8 9 16 17 18 19))
      (host-write-string "r") (host-write-dec r) (host-write-string " ")
      (host-write-hex (aref (sm53-r l0) r) 8) (host-newline))))

(main)
