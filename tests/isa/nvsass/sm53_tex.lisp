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
(in-package :isa.nvsass)

(defvar *sample-log* nil)

(defun core::shade-tex-sample (k handle dim lod-kind flags x y z ref lod)
  (declare (type (unsigned-byte 32) k handle dim lod-kind flags x y z ref lod))
  (when (logtest flags 4)
    (push (list k handle dim lod-kind flags x y z ref lod) *sample-log*))
  (logior (ash k 28) (ash dim 24) (ash lod-kind 20) (ash flags 16) (ash (logand handle 255) 8) (logand x 255)))

(defvar *fetch-log* nil)

(defun core::shade-tex-fetch (k handle dim flags x y z lod)
  (declare (type (unsigned-byte 32) k handle dim flags x y z lod))
  (when (or (logtest flags 4) (logtest flags 8))
    (push (list k handle dim flags x y z lod) *fetch-log*))
  (logior (ash k 28) (ash dim 24) (ash 15 20) (ash flags 16) (ash (logand handle 255) 8) (logand x 255)))

(defun core::shade-tex-query (k handle lod)
  (declare (type (unsigned-byte 32) k handle lod) (ignorable handle lod))
  (case k (0 32) (1 16) (2 8) (t 4)))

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

;;; Check TLD and TLD.B with array=1 (1D and 2D arrays, lod 0/1, layer low 16 bits of Ra,
;;; flags=4, write mask, and :not-described refusals for 3D array, ms=1, aoffi=1).
(defun run-one-tex (insn setup-fn)
  (let* ((w (make-sm53-warp))
         (l0 (aref (sm53-warp-lanes w) 0))
         (prog (sm53-program (list insn (list 'exit)) :code (+ +org+ #x1000))))
    (setq *fetch-log* nil *sample-log* nil)
    (dotimes (i (length prog))
      (with-isa (sm53) (set-mem 64 (+ +org+ #x1000 (* 8 i)) (aref prog i))))
    (funcall setup-fn l0)
    (sm53-warp-start w 1 (+ +org+ #x1000) 0)
    (sm53-warp-run w 100)
    (list (sm53-warp-exc w) l0 (nreverse *fetch-log*))))

(defun check-tld-array ()
  (let ((d1 (tex-code 'shade-dim 'dim-1d))
        (d2 (tex-code 'shade-dim 'dim-2d)))
    ;; 1. TLD 1D array, lod=0, mask=5 (x and z -> Rd, Rd+1), ra=30 (#xBEEF0009 -> layer 9), x=r31
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tld :rd 4 :ra 30 :rb 255 :offset 5 :ttype 0 :array 1 :lod 0 :mask 5)
                     (lambda (l0)
                       (setf (aref *sm53-th* 5) #x00200051
                             (aref (sm53-r l0) 30) #xBEEF0009
                             (aref (sm53-r l0) 31) #x0000001A
                             (aref (sm53-r l0) 6) #xDEADBEEF)))
      (unless (and (= exc 0)
                   (equal log (list (list 0 #x00200051 d1 4 #x1A 0 9 0)
                                    (list 1 #x00200051 d1 4 #x1A 0 9 0)
                                    (list 2 #x00200051 d1 4 #x1A 0 9 0)
                                    (list 3 #x00200051 d1 4 #x1A 0 9 0)))
                   (= (aref (sm53-r l0) 4) (logior (ash 0 28) (ash d1 24) (ash 15 20) (ash 4 16) (ash #x51 8) #x1A))
                   (= (aref (sm53-r l0) 5) (logior (ash 2 28) (ash d1 24) (ash 15 20) (ash 4 16) (ash #x51 8) #x1A))
                   (= (aref (sm53-r l0) 6) #xDEADBEEF))
        (error "TLD 1D array lod=0 failed: exc=~S log=~S" exc log)))
    ;; 2. TLD 2D array, lod=1 (rb=4 -> r4 holds level), ra=0 (#xABCD0003 -> layer 3), x=r1, y=r2, mask=15
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tld :rd 10 :ra 0 :rb 4 :offset #x1A4 :ttype 1 :array 1 :lod 1 :mask 15)
                     (lambda (l0)
                       (setf (aref *sm53-th* #x1A4) #x00300062
                             (aref (sm53-r l0) 0) #xABCD0003
                             (aref (sm53-r l0) 1) #x0000002B
                             (aref (sm53-r l0) 2) #x0000003C
                             (aref (sm53-r l0) 4) 7)))
      (unless (and (= exc 0)
                   (equal log (list (list 0 #x00300062 d2 4 #x2B #x3C 3 7)
                                    (list 1 #x00300062 d2 4 #x2B #x3C 3 7)
                                    (list 2 #x00300062 d2 4 #x2B #x3C 3 7)
                                    (list 3 #x00300062 d2 4 #x2B #x3C 3 7)))
                   (= (aref (sm53-r l0) 10) (logior (ash 0 28) (ash d2 24) (ash 15 20) (ash 4 16) (ash #x62 8) #x2B))
                   (= (aref (sm53-r l0) 13) (logior (ash 3 28) (ash d2 24) (ash 15 20) (ash 4 16) (ash #x62 8) #x2B)))
        (error "TLD 2D array lod=1 failed: exc=~S log=~S" exc log)))
    ;; 3. TLD.B 1D array, lod=1 (rb=20 -> r20=handle, r21=level)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tld-b :rd 14 :ra 8 :rb 20 :ttype 0 :array 1 :lod 1 :mask 3)
                     (lambda (l0)
                       (setf (aref (sm53-r l0) 8) #xFFFF000C
                             (aref (sm53-r l0) 9) #x0000004D
                             (aref (sm53-r l0) 20) #x00100083
                             (aref (sm53-r l0) 21) 2
                             (aref (sm53-r l0) 16) #x12345678)))
      (unless (and (= exc 0)
                   (equal log (list (list 0 #x00100083 d1 4 #x4D 0 12 2)
                                    (list 1 #x00100083 d1 4 #x4D 0 12 2)
                                    (list 2 #x00100083 d1 4 #x4D 0 12 2)
                                    (list 3 #x00100083 d1 4 #x4D 0 12 2)))
                   (= (aref (sm53-r l0) 14) (logior (ash 0 28) (ash d1 24) (ash 15 20) (ash 4 16) (ash #x83 8) #x4D))
                   (= (aref (sm53-r l0) 15) (logior (ash 1 28) (ash d1 24) (ash 15 20) (ash 4 16) (ash #x83 8) #x4D))
                   (= (aref (sm53-r l0) 16) #x12345678))
        (error "TLD.B 1D array lod=1 failed: exc=~S log=~S" exc log)))
    ;; 4. TLD.B 2D array, lod=0 (rb=20 -> r20=handle, lod ignored=0)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tld-b :rd 18 :ra 10 :rb 20 :ttype 1 :array 1 :lod 0 :mask 10)
                     (lambda (l0)
                       (setf (aref (sm53-r l0) 10) #x12340007
                             (aref (sm53-r l0) 11) #x0000005E
                             (aref (sm53-r l0) 12) #x0000006F
                             (aref (sm53-r l0) 20) #x00100094
                             (aref (sm53-r l0) 21) 99)))
      (unless (and (= exc 0)
                   (equal log (list (list 0 #x00100094 d2 4 #x5E #x6F 7 0)
                                    (list 1 #x00100094 d2 4 #x5E #x6F 7 0)
                                    (list 2 #x00100094 d2 4 #x5E #x6F 7 0)
                                    (list 3 #x00100094 d2 4 #x5E #x6F 7 0)))
                   (= (aref (sm53-r l0) 18) (logior (ash 1 28) (ash d2 24) (ash 15 20) (ash 4 16) (ash #x94 8) #x5E))
                   (= (aref (sm53-r l0) 19) (logior (ash 3 28) (ash d2 24) (ash 15 20) (ash 4 16) (ash #x94 8) #x5E)))
        (error "TLD.B 2D array lod=0 failed: exc=~S log=~S" exc log)))
    ;; 5. Refusals: 3D array (ttype=2 array=1) -> must raise :not-described (exc /= 0)
    (dolist (bad (list (list 'tld :rd 0 :ra 0 :rb 4 :offset 3 :ttype 2 :array 1 :mask 15)
                       (list 'tld-b :rd 0 :ra 0 :rb 4 :ttype 2 :array 1 :mask 15)))
      (destructuring-bind (exc l0 log)
          (run-one-tex bad (lambda (l0) (declare (ignore l0))))
        (declare (ignore l0 log))
        (when (= exc 0)
          (error "Expected :not-described for ~S, got exc=0" bad))))))

(check-tld-array)

(defun check-aoffi-and-ms ()
  (let ((d2 (tex-code 'shade-dim 'dim-2d))
        (imp (tex-code 'shade-lod 'implicit)))
    ;; 1. TLDS ttype=4 (2D AOFFI: ox=-2 = 0xE, oy=+3 = 0x3 -> 0x3E)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tlds :rd 4 :rd2 6 :ra 0 :rb 2 :offset 5 :ttype 4 :swz 4 :fp32 1)
                     (lambda (l0)
                       (setf (aref *sm53-th* 5) #x00200051
                             (aref (sm53-r l0) 0) 10
                             (aref (sm53-r l0) 1) 20
                             (aref (sm53-r l0) 2) #x3E)))
      (declare (ignore log))
      (unless (and (= exc 0)
                   (= (aref (sm53-r l0) 4) (logior (ash 0 28) (ash d2 24) (ash 15 20) (ash 0 16) (ash #x51 8) 8)))
        (error "TLDS ttype=4 AOFFI failed: exc=~S r4=~X" exc (aref (sm53-r l0) 4))))
    ;; 2. TLDS ttype=6 (2DMS: flags=8, sample in Rb=2)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tlds :rd 4 :rd2 6 :ra 0 :rb 2 :offset 5 :ttype 6 :swz 4 :fp32 1)
                     (lambda (l0)
                       (setf (aref *sm53-th* 5) #x00200052
                             (aref (sm53-r l0) 0) 5
                             (aref (sm53-r l0) 1) 7
                             (aref (sm53-r l0) 2) 3)))
      (unless (and (= exc 0)
                   (equal log (list (list 0 #x00200052 d2 8 5 7 0 3)
                                    (list 1 #x00200052 d2 8 5 7 0 3)
                                    (list 2 #x00200052 d2 8 5 7 0 3)
                                    (list 3 #x00200052 d2 8 5 7 0 3)))
                   (= (aref (sm53-r l0) 4) (logior (ash 0 28) (ash d2 24) (ash 15 20) (ash 8 16) (ash #x52 8) 5)))
        (error "TLDS ttype=6 2DMS failed: exc=~S log=~S" exc log)))
    ;; 3. TLDS ttype=12 (2D LOD+AOFFI: r2=lod 2, r3=aoffi 0x2F -> ox=-1, oy=+2)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tlds :rd 4 :rd2 6 :ra 0 :rb 2 :offset 5 :ttype 12 :swz 4 :fp32 1)
                     (lambda (l0)
                       (setf (aref *sm53-th* 5) #x00200053
                             (aref (sm53-r l0) 0) 10
                             (aref (sm53-r l0) 1) 12
                             (aref (sm53-r l0) 2) 2
                             (aref (sm53-r l0) 3) #x2F)))
      (declare (ignore log))
      (unless (and (= exc 0)
                   (= (aref (sm53-r l0) 4) (logior (ash 0 28) (ash d2 24) (ash 15 20) (ash 0 16) (ash #x53 8) 9)))
        (error "TLDS ttype=12 LOD+AOFFI failed: exc=~S r4=~X" exc (aref (sm53-r l0) 4))))
    ;; 4. TLD 2D array with ms=1 and aoffi=1 (r4=aoffi ox=+4 oy=-1, r5=sample 2)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tld :rd 10 :ra 0 :rb 4 :offset 6 :ttype 1 :array 1 :aoffi 1 :ms 1 :mask 3)
                     (lambda (l0)
                       (setf (aref *sm53-th* 6) #x00300063
                             (aref (sm53-r l0) 0) #x00010002
                             (aref (sm53-r l0) 1) 10
                             (aref (sm53-r l0) 2) 20
                             (aref (sm53-r l0) 4) #xF4
                             (aref (sm53-r l0) 5) 2)))
      (unless (and (= exc 0)
                   (equal log (list (list 0 #x00300063 d2 12 14 19 2 2)
                                    (list 1 #x00300063 d2 12 14 19 2 2)
                                    (list 2 #x00300063 d2 12 14 19 2 2)
                                    (list 3 #x00300063 d2 12 14 19 2 2)))
                   (= (aref (sm53-r l0) 10) (logior (ash 0 28) (ash d2 24) (ash 15 20) (ash 12 16) (ash #x63 8) 14)))
        (error "TLD 2DMS array AOFFI failed: exc=~S log=~S" exc log)))
    ;; 5. TLD.B 2D ms=1 (r20=handle, r21=sample 1)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tld-b :rd 8 :ra 0 :rb 20 :ttype 1 :ms 1 :mask 1)
                     (lambda (l0)
                       (setf (aref (sm53-r l0) 0) 3
                             (aref (sm53-r l0) 1) 4
                             (aref (sm53-r l0) 20) #x00100088
                             (aref (sm53-r l0) 21) 1)))
      (unless (and (= exc 0)
                   (equal log (list (list 0 #x00100088 d2 8 3 4 0 1)
                                    (list 1 #x00100088 d2 8 3 4 0 1)
                                    (list 2 #x00100088 d2 8 3 4 0 1)
                                    (list 3 #x00100088 d2 8 3 4 0 1))))
        (error "TLD.B 2DMS failed: exc=~S log=~S" exc log)))
    ;; 6. TEX 2D array aoffi=1 dc=1 (r0=layer 5, r1=tx 0.5 (#x3F000000), r2=ty 0.5, r4=aoffi ox=+4, r5=dref 0.75 (#x3F400000))
    ;;    with shade-tex-query width=32 -> tx' = 0.5 + 4/32 = 0.625 (#x3F200000)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tex :rd 12 :ra 0 :rb 4 :offset 6 :ttype 1 :array 1 :dc 1 :lod 0 :aoffi 1 :mask 1)
                     (lambda (l0)
                       (setf (aref *sm53-th* 6) #x00300064
                             (aref (sm53-r l0) 0) 5
                             (aref (sm53-r l0) 1) #x3F000000
                             (aref (sm53-r l0) 2) #x3F000000
                             (aref (sm53-r l0) 4) #x04
                             (aref (sm53-r l0) 5) #x3F400000)))
      (declare (ignore log))
      (let ((slog (nreverse *sample-log*)))
        (unless (and (= exc 0)
                     (equal (first slog) (list 0 #x00300064 d2 imp 6 #x3F200000 #x3F000000 #x40A00000 #x3F400000 0))
                     (= (aref (sm53-r l0) 12) (logior (ash 0 28) (ash d2 24) (ash imp 20) (ash 6 16) (ash #x64 8) 0)))
          (error "TEX 2D array DC AOFFI failed: exc=~S slog=~S" exc slog))))))

(check-aoffi-and-ms)

(defun check-tex-1d-array ()
  (let ((d1 (tex-code 'shade-dim 'dim-1d))
        (imp (tex-code 'shade-lod 'implicit))
        (exp (tex-code 'shade-lod 'explicit)))
    ;; 1. TEX 1D array, lod=0, mask=5 (x and z), ra=30 (#xBEEF0009 -> layer 9), coord=r31
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tex :rd 4 :ra 30 :rb 255 :offset 5 :ttype 0 :array 1 :dc 0 :lod 0 :mask 5)
                     (lambda (l0)
                       (setf (aref *sm53-th* 5) #x00200051
                             (aref (sm53-r l0) 30) #xBEEF0009
                             (aref (sm53-r l0) 31) #x3F00001A
                             (aref (sm53-r l0) 6) #xDEADBEEF)))
      (declare (ignore log))
      (let ((slog (nreverse *sample-log*)))
        (unless (and (= exc 0)
                     (equal slog (list (list 0 #x00200051 d1 imp 4 #x3F00001A 0 #x41100000 0 0)
                                       (list 1 #x00200051 d1 imp 4 #x3F00001A 0 #x41100000 0 0)
                                       (list 2 #x00200051 d1 imp 4 #x3F00001A 0 #x41100000 0 0)
                                       (list 3 #x00200051 d1 imp 4 #x3F00001A 0 #x41100000 0 0)))
                     (= (aref (sm53-r l0) 4) (logior (ash 0 28) (ash d1 24) (ash imp 20) (ash 4 16) (ash #x51 8) #x1A))
                     (= (aref (sm53-r l0) 5) (logior (ash 2 28) (ash d1 24) (ash imp 20) (ash 4 16) (ash #x51 8) #x1A))
                     (= (aref (sm53-r l0) 6) #xDEADBEEF))
          (error "TEX 1D array lod=0 failed: exc=~S slog=~S" exc slog))))
    ;; 2. TEX 1D array with depth compare (dc=1), lod=3 (explicit: m0=r20 lod, m1=r21 ref), mask=9 (x, w)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tex :rd 8 :ra 30 :rb 20 :offset 6 :ttype 0 :array 1 :dc 1 :lod 3 :mask 9)
                     (lambda (l0)
                       (setf (aref *sm53-th* 6) #x00200062
                             (aref (sm53-r l0) 30) #xABCD0004
                             (aref (sm53-r l0) 31) #x3F80002B
                             (aref (sm53-r l0) 20) #x40000000
                             (aref (sm53-r l0) 21) #x3F0000CC)))
      (declare (ignore log))
      (let ((slog (nreverse *sample-log*)))
        (unless (and (= exc 0)
                     (equal slog (list (list 0 #x00200062 d1 exp 6 #x3F80002B 0 #x40800000 #x3F0000CC #x40000000)
                                       (list 1 #x00200062 d1 exp 6 #x3F80002B 0 #x40800000 #x3F0000CC #x40000000)
                                       (list 2 #x00200062 d1 exp 6 #x3F80002B 0 #x40800000 #x3F0000CC #x40000000)))
                     (= (aref (sm53-r l0) 8) (logior (ash 0 28) (ash d1 24) (ash exp 20) (ash 6 16) (ash #x62 8) #x2B))
                     (= (aref (sm53-r l0) 9) #x3F800000))
          (error "TEX 1D array DC lod=3 failed: exc=~S slog=~S" exc slog))))
    ;; 3. TEX.B 1D array, lod=0 (rb=20 handle)
    (destructuring-bind (exc l0 log)
        (run-one-tex (list 'tex-b :rd 12 :ra 8 :rb 20 :ttype 0 :array 1 :dc 0 :lod 0 :mask 3)
                     (lambda (l0)
                       (setf (aref (sm53-r l0) 8) #xFFFF000C
                             (aref (sm53-r l0) 9) #x3F40004D
                             (aref (sm53-r l0) 20) #x00200083)))
      (declare (ignore log))
      (let ((slog (nreverse *sample-log*)))
        (unless (and (= exc 0)
                     (equal slog (list (list 0 #x00200083 d1 imp 4 #x3F40004D 0 #x41400000 0 0)
                                       (list 1 #x00200083 d1 imp 4 #x3F40004D 0 #x41400000 0 0)
                                       (list 2 #x00200083 d1 imp 4 #x3F40004D 0 #x41400000 0 0)
                                       (list 3 #x00200083 d1 imp 4 #x3F40004D 0 #x41400000 0 0)))
                     (= (aref (sm53-r l0) 12) (logior (ash 0 28) (ash d1 24) (ash imp 20) (ash 4 16) (ash #x83 8) #x4D))
                     (= (aref (sm53-r l0) 13) (logior (ash 1 28) (ash d1 24) (ash imp 20) (ash 4 16) (ash #x83 8) #x4D)))
          (error "TEX.B 1D array lod=0 failed: exc=~S slog=~S" exc slog))))))

(check-tex-1d-array)

;;; Check compute SULD/SUST end-to-end against GMMU TIC descriptors (1D buffer, pitch 2D, block-linear 2D/2D_ARRAY/3D, mip shrinkage, formats, partial mask, OOB).
(defun write-tic-entry (pool idx w0 addr ver w3 ttype w h d &optional (min-mip 0))
  (let* ((base (+ pool (* idx 32)))
         (w1 (logand addr #xFFFFFFFF))
         (w2 (logior (ash ver 21) (ash addr -32)))
         (w4 (logior (ash ttype 23) (logand (- w 1) #xFFFF)))
         (w5 (logior (ash (max 0 (- d 1)) 16) (logand (- h 1) #xFFFF))))
    (dev.gpu.nvgpu:mx-write32 base w0)
    (dev.gpu.nvgpu:mx-write32 (+ base 4) w1)
    (dev.gpu.nvgpu:mx-write32 (+ base 8) w2)
    (dev.gpu.nvgpu:mx-write32 (+ base 12) w3)
    (dev.gpu.nvgpu:mx-write32 (+ base 16) w4)
    (dev.gpu.nvgpu:mx-write32 (+ base 20) w5)
    (dev.gpu.nvgpu:mx-write32 (+ base 24) 0)
    (dev.gpu.nvgpu:mx-write32 (+ base 28) min-mip)))

(defun run-surf-insn (insn setup-fn)
  (let* ((w (make-sm53-warp))
         (l0 (aref (sm53-warp-lanes w) 0))
         (prog (sm53-program (list insn (list 'exit)) :code (+ +org+ #x2000))))
    (dotimes (i (length prog))
      (with-isa (sm53) (set-mem 64 (+ +org+ #x2000 (* 8 i)) (aref prog i))))
    (funcall setup-fn l0)
    (sm53-launch-handles)
    (sm53-warp-start w 1 (+ +org+ #x2000) 0)
    (sm53-warp-run w 100)
    (unless (= (sm53-warp-exc w) 0)
      (error "Compute surface insn ~S raised exc=~S" insn (sm53-warp-exc w)))
    l0))

(defun check-surf-compute ()
  (host-wmem-reserve 39)
  (dev.gpu.nvgpu:maxwell-reset)
  (dev.gpu.nvgpu:gmmu-map 0 #x1000000000 #x200000 0)
  (let ((saved-code dev.gpu.nvgpu:*mx-launch-code*)
        (saved-pool dev.gpu.nvgpu:*mx-launch-tex-pool*)
        (saved-max dev.gpu.nvgpu:*mx-launch-tex-max*)
        (saved-bank dev.gpu.nvgpu:*mx-launch-tex-bank*)
        (pool #x10000)
        (swz #x58D00000))
    (unwind-protect
         (progn
           (setq dev.gpu.nvgpu:*mx-launch-code* #x80000
                 dev.gpu.nvgpu:*mx-launch-tex-pool* pool
                 dev.gpu.nvgpu:*mx-launch-tex-max* 31
                 dev.gpu.nvgpu:*mx-launch-tex-bank* 2)
           ;; c[2][36*4] = handle 0 (pitch RGBA8 UNORM, 4x4, pitch 32, base #x20000)
           (setf (cbuf 2 (* 36 4)) 0)
           (write-tic-entry pool 0 (logior swz (ash 2 7) 8) #x20000 2 1 1 4 4 1)
           (let ((l0 (run-surf-insn
                      (list 'sust :rd 4 :ra 10 :bound 1 :offset 36 :dim 3 :mask 15)
                      (lambda (l0)
                        (setf (aref (sm53-r l0) 10) 2
                              (aref (sm53-r l0) 11) 1
                              (aref (sm53-r l0) 4) #x3F800000
                              (aref (sm53-r l0) 5) #x3F000000
                              (aref (sm53-r l0) 6) #x3E800000
                              (aref (sm53-r l0) 7) 0)))))
             (declare (ignore l0))
             (let ((got (dev.gpu.nvgpu:mx-read32 (+ #x20000 (* 1 32) (* 2 4)))))
               (unless (= got #x004080FF)
                 (error "Pitch RGBA8_UNORM SUST failed: got #x~8,'0X" got))))
           ;; Partial mask=1 overwrite R only -> 0x00408000, read back raw & formatted
           (run-surf-insn
            (list 'sust :rd 4 :ra 10 :bound 1 :offset 36 :dim 3 :mask 1)
            (lambda (l0)
              (setf (aref (sm53-r l0) 10) 2 (aref (sm53-r l0) 11) 1 (aref (sm53-r l0) 4) 0)))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 1 :bound 1 :offset 36 :dim 3 :mask 4)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 2 (aref (sm53-r l0) 11) 1)))))
             (unless (= (aref (sm53-r l0) 0) #x00408000)
               (error "SULD raw=1 after partial SUST failed: got #x~8,'0X" (aref (sm53-r l0) 0))))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 0 :bound 1 :offset 36 :dim 3 :mask 15)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 2 (aref (sm53-r l0) 11) 1)))))
             (unless (and (= (aref (sm53-r l0) 0) 0)
                          (= (aref (sm53-r l0) 3) 0))
               (error "SULD formatted R/A failed: r0=#x~X r3=#x~X" (aref (sm53-r l0) 0) (aref (sm53-r l0) 3))))
           ;; 1D buffer R32_UINT (hdr-ver=0, handle 1, base #x30000)
           (setf (cbuf 2 (* 72 4)) 1)
           (write-tic-entry pool 1 (logior swz (ash 4 7) #xF) #x30000 0 0 6 16 1 1)
           (run-surf-insn
            (list 'sust :rd 4 :ra 10 :bound 1 :offset 72 :dim 1 :mask 1)
            (lambda (l0) (setf (aref (sm53-r l0) 10) 5 (aref (sm53-r l0) 4) #xCAFE1234)))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 0 :bound 1 :offset 72 :dim 1 :mask 9)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 5)))))
             (unless (and (= (aref (sm53-r l0) 0) #xCAFE1234)
                          (= (aref (sm53-r l0) 1) 1))
               (error "1D buffer R32_UINT SULD/SUST failed: r0=#x~X r1=~D" (aref (sm53-r l0) 0) (aref (sm53-r l0) 1))))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 1 :bound 1 :offset 72 :dim 1 :mask 4)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 5)))))
             (unless (= (aref (sm53-r l0) 0) #xCAFE1234)
               (error "1D buffer R32_UINT SULD raw=1 failed: got #x~8,'0X" (aref (sm53-r l0) 0))))
           ;; Block-linear 2D RGBA16F (handle 2, ver=3, bh=0, bd=0, #x40000)
           (setf (cbuf 2 (* 73 4)) 2)
           (write-tic-entry pool 2 (logior swz (ash 7 7) 3) #x40000 3 0 1 8 8 1)
           (run-surf-insn
            (list 'sust :rd 4 :ra 10 :bound 1 :offset 73 :dim 3 :mask 15)
            (lambda (l0)
              (setf (aref (sm53-r l0) 10) 3 (aref (sm53-r l0) 11) 5
                    (aref (sm53-r l0) 4) #x3F800000 (aref (sm53-r l0) 5) #xC0000000
                    (aref (sm53-r l0) 6) #x3F000000 (aref (sm53-r l0) 7) #x3E800000)))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 0 :bound 1 :offset 73 :dim 3 :mask 15)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 3 (aref (sm53-r l0) 11) 5)))))
             (unless (and (= (aref (sm53-r l0) 0) #x3F800000) (= (aref (sm53-r l0) 1) #xC0000000)
                          (= (aref (sm53-r l0) 2) #x3F000000) (= (aref (sm53-r l0) 3) #x3E800000))
               (error "BL RGBA16F failed: ~X ~X ~X ~X"
                      (aref (sm53-r l0) 0) (aref (sm53-r l0) 1) (aref (sm53-r l0) 2) (aref (sm53-r l0) 3))))
           ;; Block-linear 2D_ARRAY with mipmap (max-mip=1, min-mip=1, z=1, R32_FLOAT, handle 3, #x60000)
           (setf (cbuf 2 (* 74 4)) 3)
           (write-tic-entry pool 3 (logior swz (ash 7 7) #xF) #x60000 3 (ash 1 28) 5 16 16 2 1)
           (run-surf-insn
            (list 'sust :rd 4 :ra 10 :bound 1 :offset 74 :dim 4 :mask 1)
            (lambda (l0)
              (setf (aref (sm53-r l0) 10) 2 (aref (sm53-r l0) 11) 3 (aref (sm53-r l0) 12) #x10001
                    (aref (sm53-r l0) 4) #x40400000)))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 0 :bound 1 :offset 74 :dim 4 :mask 9)
                      (lambda (l0)
                        (setf (aref (sm53-r l0) 10) 2 (aref (sm53-r l0) 11) 3 (aref (sm53-r l0) 12) #x20001)))))
             (unless (and (= (aref (sm53-r l0) 0) #x40400000) (= (aref (sm53-r l0) 1) #x3F800000))
               (error "BL 2D_ARRAY mip=1 failed: ~X ~X" (aref (sm53-r l0) 0) (aref (sm53-r l0) 1))))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 1 :bound 1 :offset 74 :dim 4 :mask 4)
                      (lambda (l0)
                        (setf (aref (sm53-r l0) 10) 2 (aref (sm53-r l0) 11) 3 (aref (sm53-r l0) 12) #x20001)))))
             (unless (= (aref (sm53-r l0) 0) #x40400000)
               (error "BL 2D_ARRAY SULD raw=1 failed: got #x~8,'0X" (aref (sm53-r l0) 0))))
           ;; Block-linear 3D R8_UINT (ttype=2, ver=3, bd=1, handle 4, #x80000) + OOB check
           (setf (cbuf 2 (* 75 4)) 4)
           (write-tic-entry pool 4 (logior swz (ash 4 7) #x1D) #x80000 3 (ash 1 6) 2 8 8 4)
           (run-surf-insn
            (list 'sust :rd 4 :ra 10 :bound 1 :offset 75 :dim 5 :mask 1)
            (lambda (l0)
              (setf (aref (sm53-r l0) 10) 1 (aref (sm53-r l0) 11) 2 (aref (sm53-r l0) 12) 2
                    (aref (sm53-r l0) 4) #x5A)))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 0 :bound 1 :offset 75 :dim 5 :mask 9)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 1 (aref (sm53-r l0) 11) 2 (aref (sm53-r l0) 12) 2)))))
             (unless (and (= (aref (sm53-r l0) 0) #x5A) (= (aref (sm53-r l0) 1) 1))
               (error "BL 3D R8_UINT failed: ~X ~X" (aref (sm53-r l0) 0) (aref (sm53-r l0) 1))))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 1 :bound 1 :offset 75 :dim 5 :mask 4)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 1 (aref (sm53-r l0) 11) 2 (aref (sm53-r l0) 12) 2)))))
             (unless (= (aref (sm53-r l0) 0) #x5A)
               (error "BL 3D R8_UINT SULD raw=1 failed: got #x~8,'0X" (aref (sm53-r l0) 0))))
           ;; Pitch RG11B10F (#x21 FLOAT), RGB10A2_UNORM (#x09 UNORM), RGBA8_SNORM (#x08 SNORM)
           (setf (cbuf 2 (* 76 4)) 5)
           (write-tic-entry pool 5 (logior swz (ash 7 7) #x21) #x90000 2 1 1 4 4 1)
           (run-surf-insn
            (list 'sust :rd 4 :ra 10 :bound 1 :offset 76 :dim 3 :mask 15)
            (lambda (l0)
              (setf (aref (sm53-r l0) 10) 0 (aref (sm53-r l0) 11) 0
                    (aref (sm53-r l0) 4) #x3F800000 (aref (sm53-r l0) 5) #x40000000
                    (aref (sm53-r l0) 6) #x3F000000 (aref (sm53-r l0) 7) 0)))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 0 :bound 1 :offset 76 :dim 3 :mask 15)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 0 (aref (sm53-r l0) 11) 0)))))
             (unless (and (= (aref (sm53-r l0) 0) #x3F800000) (= (aref (sm53-r l0) 1) #x40000000)
                          (= (aref (sm53-r l0) 2) #x3F000000) (= (aref (sm53-r l0) 3) #x3F800000))
               (error "Pitch RG11B10F failed: ~X ~X ~X ~X"
                      (aref (sm53-r l0) 0) (aref (sm53-r l0) 1) (aref (sm53-r l0) 2) (aref (sm53-r l0) 3))))
           (setf (cbuf 2 (* 77 4)) 6)
           (write-tic-entry pool 6 (logior swz (ash 2 7) #x09) #x92000 2 1 1 4 4 1)
           (run-surf-insn
            (list 'sust :rd 4 :ra 10 :bound 1 :offset 77 :dim 3 :mask 15)
            (lambda (l0)
              (setf (aref (sm53-r l0) 10) 1 (aref (sm53-r l0) 11) 0
                    (aref (sm53-r l0) 4) #x3F800000 (aref (sm53-r l0) 5) 0
                    (aref (sm53-r l0) 6) #x3F800000 (aref (sm53-r l0) 7) #x3F800000)))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 0 :bound 1 :offset 77 :dim 3 :mask 15)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 1 (aref (sm53-r l0) 11) 0)))))
             (unless (and (= (aref (sm53-r l0) 0) #x3F800000) (= (aref (sm53-r l0) 1) 0)
                          (= (aref (sm53-r l0) 2) #x3F800000) (= (aref (sm53-r l0) 3) #x3F800000))
               (error "Pitch RGB10A2_UNORM failed: ~X ~X ~X ~X"
                      (aref (sm53-r l0) 0) (aref (sm53-r l0) 1) (aref (sm53-r l0) 2) (aref (sm53-r l0) 3))))
           (setf (cbuf 2 (* 78 4)) 7)
           (write-tic-entry pool 7 (logior swz (ash 1 7) #x08) #x94000 2 1 1 4 4 1)
           (run-surf-insn
            (list 'sust :rd 4 :ra 10 :bound 1 :offset 78 :dim 3 :mask 15)
            (lambda (l0)
              (setf (aref (sm53-r l0) 10) 0 (aref (sm53-r l0) 11) 1
                    (aref (sm53-r l0) 4) #xBF800000 (aref (sm53-r l0) 5) #x3F800000
                    (aref (sm53-r l0) 6) 0 (aref (sm53-r l0) 7) #xBF800000)))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 0 :bound 1 :offset 78 :dim 3 :mask 15)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 0 (aref (sm53-r l0) 11) 1)))))
             (unless (and (= (aref (sm53-r l0) 0) #xBF800000) (= (aref (sm53-r l0) 1) #x3F800000)
                          (= (aref (sm53-r l0) 2) 0) (= (aref (sm53-r l0) 3) #xBF800000))
               (error "Pitch RGBA8_SNORM failed: ~X ~X ~X ~X"
                      (aref (sm53-r l0) 0) (aref (sm53-r l0) 1) (aref (sm53-r l0) 2) (aref (sm53-r l0) 3))))
           ;; OOB write/read: no memory change, read returns 0
           (run-surf-insn
            (list 'sust :rd 4 :ra 10 :bound 1 :offset 75 :dim 5 :mask 1)
            (lambda (l0)
              (setf (aref (sm53-r l0) 10) 99 (aref (sm53-r l0) 11) 2 (aref (sm53-r l0) 12) 2
                    (aref (sm53-r l0) 4) #xDEADBEEF)))
           (let ((l0 (run-surf-insn
                      (list 'suld :rd 0 :ra 10 :raw 0 :bound 1 :offset 75 :dim 5 :mask 1)
                      (lambda (l0) (setf (aref (sm53-r l0) 10) 99 (aref (sm53-r l0) 11) 2 (aref (sm53-r l0) 12) 2)))))
             (unless (= (aref (sm53-r l0) 0) 0)
               (error "OOB SULD expected 0, got ~X" (aref (sm53-r l0) 0)))))
      (setq dev.gpu.nvgpu:*mx-launch-code* saved-code
            dev.gpu.nvgpu:*mx-launch-tex-pool* saved-pool
            dev.gpu.nvgpu:*mx-launch-tex-max* saved-max
            dev.gpu.nvgpu:*mx-launch-tex-bank* saved-bank))))

(check-surf-compute)

;;; Exhaustively verify all 16 4-bit write masks on TEX (including all 11 gapped masks
;;; such as #b0101 .x,.z, #b1001 .x,.w, #b1010 .y,.w, #b1101 .x,.z,.w): active components
;;; pack into consecutive Rd..Rd+popcount-1 without clobbering Rd+1 or untouched lanes.
(defun check-tex-mask-all16 ()
  (let ((d2 (tex-code 'shade-dim 'dim-2d)))
    (dotimes (mask 16)
      (destructuring-bind (exc l0 log)
          (run-one-tex (list 'tex :rd 4 :ra 10 :rb 255 :offset 3 :ttype 1 :mask mask)
                       (lambda (l0)
                         (setf (aref *sm53-th* 3) #x00200033
                               (aref (sm53-r l0) 10) #x3F000000
                               (aref (sm53-r l0) 11) #x3E800000
                               (aref (sm53-r l0) 4) #xA0000000
                               (aref (sm53-r l0) 5) #xA0000001
                               (aref (sm53-r l0) 6) #xA0000002
                               (aref (sm53-r l0) 7) #xA0000003)))
        (declare (ignore log))
        (unless (= exc 0)
          (error "TEX mask=~D failed: exc=~S" mask exc))
        (let ((out 0))
          (dotimes (k 4)
            (when (logbitp k mask)
              (let ((want (logior (ash k 28) (ash d2 24) (ash 0 20) (ash 0 16) (ash #x33 8) #x00)))
                (unless (= (aref (sm53-r l0) (+ 4 out)) want)
                  (error "TEX mask=~D lane ~D (comp ~D) expected ~X got ~X"
                         mask out k want (aref (sm53-r l0) (+ 4 out)))))
              (setq out (+ out 1))))
          (loop for u from out below 4 do
            (let ((sentinel (+ #xA0000000 u)))
              (unless (= (aref (sm53-r l0) (+ 4 u)) sentinel)
                (error "TEX mask=~D clobbered untouched R~D: expected ~X got ~X"
                       mask (+ 4 u) sentinel (aref (sm53-r l0) (+ 4 u)))))))))))

(check-tex-mask-all16)
