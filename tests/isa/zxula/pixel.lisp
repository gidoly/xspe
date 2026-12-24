;;;; pixel.lisp - a pixel of the ZX Spectrum's ULA from one text (src/isa/zxula/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random memories, borders and frame counts: OLD-PIXEL, a dot as src/sys/zxspec
;;;; drew its lines before it had these rules, the instructions run by SCREEN-STEP, and their graph
;;;; (DEFINE-PIXEL-NODES). Each of the four instructions left out in turn is missed.

(in-package :isel)

(import '(isa.zxula:screen-memory isa.zxula:screen-x isa.zxula:screen-y isa.zxula:screen-border isa.zxula:screen-flash
          isa.zxula:screen-rgb isa.zxula:screen-step isa.zxula:screen-insn isa.zxula:zx-flash isa.zxula:+screen-steps+))

(declaim (type isa.zxula:screen *screen*) (type u32 *border*) (type u64 *zx-frames*))
(defvar *screen* (isa.zxula:make-screen))
(defparameter *border* 0)
(defparameter *zx-frames* 0)
(define-decoder screen-number isa.zxula:screen)
(defconstant +picture+ #x10000 "where the graph's memory is")

(defparameter *old-palette*
  (make-array 16 :element-type 'u32
              :initial-contents '(#x000000 #x0000D7 #xD70000 #xD700D7
                                  #x00D700 #x00D7D7 #xD7D700 #xD7D7D7
                                  #x000000 #x0000FF #xFF0000 #xFF00FF
                                  #x00FF00 #x00FFFF #xFFFF00 #xFFFFFF)))

(defun old-pixel (x y)
  "a dot of line Y: the border, or the paper's bit and the colours of its cell"
  (declare (type u32 x y))
  (let ((bcol (aref *old-palette* (logand *border* 7))))
    (declare (type u32 bcol))
    (if (or (< y 24) (>= y (+ 24 192)) (< x 32) (>= x (+ 32 256)))
        bcol
        (let* ((py (- y 24)) (col (ash (- x 32) -3)) (px (logand (- x 32) 7))
               (bits (aref (screen-memory *screen*)
                           (+ (logior (ash (logand py #xC0) 5) (ash (logand py #x07) 8) (ash (logand py #x38) 2)) col)))
               (attr (aref (screen-memory *screen*) (+ #x1800 (* (ash py -3) 32) col)))
               (bright (if (logbitp 6 attr) 8 0))
               (ink-i (logior (logand attr 7) bright))
               (pap-i (logior (logand (ash attr -3) 7) bright))
               (swap (and (logbitp 7 attr) (= (logand (ash *zx-frames* -4) 1) 1))))
          (declare (type u32 py col px bits attr bright ink-i pap-i))
          (if (logbitp (- 7 px) bits)
              (aref *old-palette* (if swap pap-i ink-i))
              (aref *old-palette* (if swap ink-i pap-i)))))))

(defmacro screen-word (memory place) (declare (ignore memory)) `(judge-byte (grv "add" (grv "const" :imm +picture+) ,place)))
(define-pixel-nodes screen-nodes isa.zxula:screen :read screen-word)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x) (aref *screen-nodes* (pixel-register screen-nodes y)) (judge-y)
        (aref *screen-nodes* (pixel-register screen-nodes border)) (grv "const" :imm *border*)
        (aref *screen-nodes* (pixel-register screen-nodes flash)) (grv "const" :imm (zx-flash *zx-frames*)))
  (dotimes (k +screen-steps+) (screen-nodes (screen-insn k) *screen-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "zxula: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (aref *screen-nodes* (pixel-register screen-nodes rgb)))

(defun screen-made (x y)
  (declare (type u32 x y))
  (setf (screen-x *screen*) x (screen-y *screen*) y
        (screen-border *screen*) *border* (screen-flash *screen*) (zx-flash *zx-frames*))
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k)))
      (declare (type u32 w))
      (unless (judge-left-out-p (wrap 32 (screen-number w))) (screen-step *screen* w))))
  (screen-rgb *screen*))

(defun random-picture ()
  (setq *border* (judge-below 8) *zx-frames* (judge-random))
  (dotimes (i 6912)
    (let ((b (judge-below 256)))
      (setf (aref (screen-memory *screen*) i) b)
      (mem-write 8 (+ +picture+ i) b)))
  nil)

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge zxula-judge :size (320 240) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ((host-write-string "  border ") (host-write-udec *border*) (host-write-string " frames ")
        (host-write-hex *zx-frames* 16) (host-newline))
  :today ((x y) (old-pixel x y))
  :made ((x y) (screen-made x y))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.zxula:screen)))

(define-entry main "main" () (if (= (zxula-judge) 0) 0 1))
