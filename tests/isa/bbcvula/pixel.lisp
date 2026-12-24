;;;; pixel.lisp - a pixel of the BBC Micro from one text (src/isa/bbcvula/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random states, every class, both values of SHOWN, every HDISP, address, row and
;;;; screen size: OLD-PIXEL, a dot as src/sys/bbcmicro drew its lines before it had these rules, the instructions run by
;;;; SCREEN-STEP, and their graph (DEFINE-PIXEL-NODES). Each instruction left out in turn is missed. The class of every
;;;; value of the control register is compared by itself.

(in-package :isel)

(import '(isa.bbcvula:screen-memory isa.bbcvula:screen-pens isa.bbcvula:screen-palette isa.bbcvula:screen-x
          isa.bbcvula:screen-shown isa.bbcvula:screen-hdisp isa.bbcvula:screen-ma isa.bbcvula:screen-ra
          isa.bbcvula:screen-wrap isa.bbcvula:screen-rgb isa.bbcvula:screen-step isa.bbcvula:screen-insn
          isa.bbcvula:screen-class isa.bbcvula:screen-colour isa.bbcvula:+screen-steps+))

(declaim (type isa.bbcvula:screen *screen*) (type u32 *class* *shown* *hdisp* *ma* *ra* *wrap*))
(defvar *screen* (isa.bbcvula:make-screen))
(defparameter *class* 0)
(defparameter *shown* 0)
(defparameter *hdisp* 0)
(defparameter *ma* 0)
(defparameter *ra* 0)
(defparameter *wrap* 0)
(define-decoder screen-number isa.bbcvula:screen)
(defconstant +picture+ #x10000 "where the graph's memory is")

(defparameter *old-colours*
  (make-array 8 :element-type 'u32
              :initial-contents '(#x000000 #xFF0000 #x00FF00 #xFFFF00 #x0000FF #xFF00FF #x00FFFF #xFFFFFF)))

(defun old-class (control)
  (declare (type u32 control))
  (let ((hi (if (logbitp 4 control) 1 0)) (cgrp (logand (ash control -2) 3)))
    (declare (type u32 hi cgrp))
    (cond ((and (= hi 1) (= cgrp 3)) 0) ((and (= hi 1) (= cgrp 2)) 1) ((and (= hi 1) (= cgrp 1)) 2)
          ((and (= hi 0) (= cgrp 2)) 3) (t 4))))

(defun old-bit (b k) (declare (type u32 b k)) (if (logbitp k b) 1 0))
(defun old-rgb (pen) (declare (type u32 pen)) (aref *old-colours* (logand (aref (screen-pens *screen*) pen) 7)))

(defun old-pixel (x y)
  (declare (type u32 x y) (ignore y))
  (let* ((width (if (< *class* 3) 8 16))
         (col (floor x width))
         (at (mod x width)))
    (declare (type u32 width col at))
    (if (or (= *shown* 0) (>= col *hdisp*))
        0
        (let* ((raw (logior (ash (+ *ma* col) 3) *ra*))
               (address (if (>= raw #x8000) (logand (- raw *wrap*) #x7FFF) (logand raw #x7FFF)))
               (b (aref (screen-memory *screen*) address)))
          (declare (type u32 raw address b))
          (case *class*
            (0 (old-rgb (* 8 (old-bit b (- 7 at)))))
            (1 (let ((p (floor at 2)))
                 (declare (type u32 p))
                 (old-rgb (logior (* 8 (old-bit b (- 7 p))) (* 2 (old-bit b (- 3 p)))))))
            (2 (if (< at 4)
                   (old-rgb (logior (* 8 (old-bit b 7)) (* 4 (old-bit b 5)) (* 2 (old-bit b 3)) (old-bit b 1)))
                   (old-rgb (logior (* 8 (old-bit b 6)) (* 4 (old-bit b 4)) (* 2 (old-bit b 2)) (old-bit b 0)))))
            (3 (old-rgb (* 8 (old-bit b (- 7 (floor at 2))))))
            (t (let ((p (floor at 4)))
                 (declare (type u32 p))
                 (old-rgb (logior (* 8 (old-bit b (- 7 p))) (* 2 (old-bit b (- 3 p))))))))))))

(defmacro screen-word (memory place)
  "a byte of the memory or of the pens, which are after it, or a word of the palette, which is in the constant bank"
  (cond ((core::same-name-p memory 'memory) `(judge-byte (grv "add" (grv "const" :imm +picture+) ,place)))
        ((core::same-name-p memory 'pens) `(judge-byte (grv "add" (grv "const" :imm (+ +picture+ #x8000)) ,place)))
        (t `(grv "cbank" ,place :imm 1))))
(define-pixel-nodes screen-nodes isa.bbcvula:screen :read screen-word)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x)
        (aref *screen-nodes* (pixel-register screen-nodes shown)) (grv "const" :imm *shown*)
        (aref *screen-nodes* (pixel-register screen-nodes hdisp)) (grv "const" :imm *hdisp*)
        (aref *screen-nodes* (pixel-register screen-nodes ma)) (grv "const" :imm *ma*)
        (aref *screen-nodes* (pixel-register screen-nodes ra)) (grv "const" :imm *ra*)
        (aref *screen-nodes* (pixel-register screen-nodes wrap)) (grv "const" :imm *wrap*))
  (dotimes (k +screen-steps+) (screen-nodes (screen-insn k *class*) *screen-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "bbcvula: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (aref *screen-nodes* (pixel-register screen-nodes rgb)))

(defun screen-made (x y)
  (declare (type u32 x y) (ignore y))
  (setf (screen-x *screen*) x (screen-shown *screen*) *shown* (screen-hdisp *screen*) *hdisp*
        (screen-ma *screen*) *ma* (screen-ra *screen*) *ra* (screen-wrap *screen*) *wrap*)
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k *class*)))
      (declare (type u32 w))
      (unless (judge-left-out-p (wrap 32 (screen-number w))) (screen-step *screen* w))))
  (screen-rgb *screen*))

(defun random-picture ()
  (setq *class* (judge-below 5)
        *shown* (if (= (judge-below 6) 0) 0 1)
        *hdisp* (if (= (judge-below 3) 0) (judge-below 81) 80)
        *ma* (judge-below #x4000)
        *ra* (judge-below 8)
        *wrap* (case (judge-below 4) (0 #x2800) (1 #x2000) (2 #x5000) (t #x4000)))
  (dotimes (i #x8000)
    (let ((b (judge-below 256)))
      (setf (aref (screen-memory *screen*) i) b)
      (mem-write 8 (+ +picture+ i) b)))
  (dotimes (i 16)
    (let ((c (judge-below 8)))
      (setf (aref (screen-pens *screen*) i) c)
      (mem-write 8 (+ +picture+ #x8000 i) c)))
  (dotimes (i 8)
    (let ((c (screen-colour i)))
      (setf (aref (screen-palette *screen*) i) c (aref *judge-banks* (+ +gf-bank+ i)) c)))
  nil)

(defun classes-differ ()
  "values of the control register whose class is not the old text's, and colours that are not the old table's"
  (let ((bad 0))
    (declare (type u32 bad))
    (dotimes (c 256) (unless (= (screen-class c) (old-class c)) (setq bad (+ bad 1))))
    (dotimes (i 8) (unless (= (screen-colour i) (aref *old-colours* i)) (setq bad (+ bad 1))))
    bad))

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge bbcvula-judge :size (640 256) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ((host-write-string "  class ") (host-write-udec *class*) (host-write-string " shown ") (host-write-udec *shown*)
        (host-write-string " hdisp ") (host-write-udec *hdisp*) (host-write-string " ma ") (host-write-hex *ma* 4)
        (host-write-string " ra ") (host-write-udec *ra*) (host-newline))
  :today ((x y) (old-pixel x y))
  :made ((x y) (screen-made x y))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.bbcvula:screen)))

(define-entry main "main" ()
  (let ((classes (classes-differ)))
    (declare (type u32 classes))
    (host-write-string "bbcvula: control values and colours unlike the old text's: ") (host-write-udec classes) (host-newline)
    (if (and (= (bbcvula-judge) 0) (= classes 0)) 0 1)))
