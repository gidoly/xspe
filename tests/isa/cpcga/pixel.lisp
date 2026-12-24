;;;; pixel.lisp - a pixel of the CPC from one text (src/isa/cpcga/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random states, every mode, both values of SHOWN, every HDISP up to 40, every
;;;; address and row: OLD-PIXEL, a dot as src/sys/cpc drew its lines before it had these rules, the instructions run by
;;;; SCREEN-STEP, and their graph (DEFINE-PIXEL-NODES). Each instruction left out in turn is missed.

(in-package :isel)

(import '(isa.cpcga:screen-memory isa.cpcga:screen-inks isa.cpcga:screen-palette isa.cpcga:screen-x isa.cpcga:screen-shown
          isa.cpcga:screen-hdisp isa.cpcga:screen-ma isa.cpcga:screen-ra isa.cpcga:screen-rgb isa.cpcga:screen-step
          isa.cpcga:screen-insn isa.cpcga:screen-colour isa.cpcga:+screen-steps+))

(declaim (type isa.cpcga:screen *screen*) (type u32 *mode* *shown* *hdisp* *ma* *ra*))
(defvar *screen* (isa.cpcga:make-screen))
(defparameter *mode* 0)
(defparameter *shown* 0)
(defparameter *hdisp* 0)
(defparameter *ma* 0)
(defparameter *ra* 0)
(define-decoder screen-number isa.cpcga:screen)
(defconstant +picture+ #x10000 "where the graph's memory is")

(defparameter *old-colours*
  (make-array 32 :element-type 'u32
              :initial-contents
              '(#x808080 #x808080 #x00FF80 #xFFFF80 #x000080 #xFF0080 #x008080 #xFF8080
                #xFF0080 #xFFFF80 #xFFFF00 #xFFFFFF #xFF0000 #xFF00FF #xFF8000 #xFF80FF
                #x000080 #x00FF80 #x00FF00 #x00FFFF #x000000 #x0000FF #x008000 #x0080FF
                #x800080 #x80FF80 #x80FF00 #x80FFFF #x800000 #x8000FF #x808000 #x8080FF)))

(defun old-bit (b k) (declare (type u32 b k)) (if (logbitp k b) 1 0))
(defun old-ink (p) (declare (type u32 p)) (aref *old-colours* (aref (screen-inks *screen*) p)))

(defun old-pixel (x y)
  (declare (type u32 x y) (ignore y))
  (let ((col (floor x 16)) (sub (floor (mod x 16) 8)) (at (mod x 8)))
    (declare (type u32 col sub at))
    (if (or (= *shown* 0) (>= col *hdisp*))
        (old-ink 16)
        (let* ((cma (logand (+ *ma* col) #x3FF))
               (address (logior (ash (logand *ma* #x3000) 2) (ash *ra* 11) (ash cma 1)))
               (b (aref (screen-memory *screen*) (logand (+ address sub) #xFFFF))))
          (declare (type u32 cma address b))
          (case *mode*
            (0 (if (< at 4)
                   (old-ink (logior (old-bit b 7) (ash (old-bit b 3) 1) (ash (old-bit b 5) 2) (ash (old-bit b 1) 3)))
                   (old-ink (logior (old-bit b 6) (ash (old-bit b 2) 1) (ash (old-bit b 4) 2) (ash (old-bit b 0) 3)))))
            (1 (let ((p (floor at 2)))
                 (declare (type u32 p))
                 (old-ink (logior (old-bit b (- 7 p)) (ash (old-bit b (- 3 p)) 1)))))
            (t (old-ink (old-bit b (- 7 at)))))))))

(defmacro screen-word (memory place)
  "a byte of the memory or of the inks, which are after it, or a word of the palette, which is in the constant bank"
  (cond ((core::same-name-p memory 'memory) `(judge-byte (grv "add" (grv "const" :imm +picture+) ,place)))
        ((core::same-name-p memory 'inks) `(judge-byte (grv "add" (grv "const" :imm (+ +picture+ #x10000)) ,place)))
        (t `(grv "cbank" ,place :imm 1))))
(define-pixel-nodes screen-nodes isa.cpcga:screen :read screen-word)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x)
        (aref *screen-nodes* (pixel-register screen-nodes shown)) (grv "const" :imm *shown*)
        (aref *screen-nodes* (pixel-register screen-nodes hdisp)) (grv "const" :imm *hdisp*)
        (aref *screen-nodes* (pixel-register screen-nodes ma)) (grv "const" :imm *ma*)
        (aref *screen-nodes* (pixel-register screen-nodes ra)) (grv "const" :imm *ra*))
  (dotimes (k +screen-steps+) (screen-nodes (screen-insn k *mode*) *screen-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "cpcga: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (aref *screen-nodes* (pixel-register screen-nodes rgb)))

(defun screen-made (x y)
  (declare (type u32 x y) (ignore y))
  (setf (screen-x *screen*) x (screen-shown *screen*) *shown* (screen-hdisp *screen*) *hdisp*
        (screen-ma *screen*) *ma* (screen-ra *screen*) *ra*)
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k *mode*)))
      (declare (type u32 w))
      (unless (judge-left-out-p (wrap 32 (screen-number w))) (screen-step *screen* w))))
  (screen-rgb *screen*))

(defun random-picture ()
  (setq *mode* (judge-below 4)
        *shown* (if (= (judge-below 6) 0) 0 1)
        *hdisp* (if (= (judge-below 3) 0) (judge-below 41) 40)
        *ma* (judge-below #x4000)
        *ra* (judge-below 8))
  (dotimes (i #x10000)
    (let ((b (judge-below 256)))
      (setf (aref (screen-memory *screen*) i) b)
      (mem-write 8 (+ +picture+ i) b)))
  (dotimes (i 32)
    (let ((ink (judge-below 32)))
      (setf (aref (screen-inks *screen*) i) ink)
      (mem-write 8 (+ +picture+ #x10000 i) ink))
    (let ((c (screen-colour i)))
      (setf (aref (screen-palette *screen*) i) c (aref *judge-banks* (+ +gf-bank+ i)) c)))
  nil)

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge cpcga-judge :size (640 200) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ((host-write-string "  mode ") (host-write-udec *mode*) (host-write-string " shown ") (host-write-udec *shown*)
        (host-write-string " hdisp ") (host-write-udec *hdisp*) (host-write-string " ma ") (host-write-hex *ma* 4)
        (host-write-string " ra ") (host-write-udec *ra*) (host-newline))
  :today ((x y) (old-pixel x y))
  :made ((x y) (screen-made x y))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.cpcga:screen)))

(define-entry main "main" () (if (= (cpcga-judge) 0) 0 1))
