;;;; pixel.lisp - a pixel of the Apple II from one text (src/isa/apple2video/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random memories, the three kinds of line, both pages and flash phases:
;;;; OLD-PIXEL, a dot as src/sys/apple2 drew its lines before it had these rules, the instructions run by SCREEN-STEP,
;;;; and their graph (DEFINE-PIXEL-NODES). Each of the six instructions left out in turn is missed. The kind of a line is
;;;; no instruction: it is compared on every line with every switch.

(in-package :isel)

(import '(isa.apple2video:screen-memory isa.apple2video:screen-chargen isa.apple2video:screen-palette
          isa.apple2video:screen-x isa.apple2video:screen-y isa.apple2video:screen-page isa.apple2video:screen-flash
          isa.apple2video:screen-rgb isa.apple2video:screen-step isa.apple2video:screen-insn isa.apple2video:screen-kind
          isa.apple2video:screen-glyph isa.apple2video:screen-colour isa.apple2video:screen-phase
          isa.apple2video:+screen-steps+))

(declaim (type isa.apple2video:screen *screen*) (type u32 *kind* *page*) (type u64 *apple-frames*))
(defvar *screen* (isa.apple2video:make-screen))
(defparameter *kind* 0)
(defparameter *page* 0)
(defparameter *apple-frames* 0)
(define-decoder screen-number isa.apple2video:screen)
(defconstant +picture+ #x10000 "where the graph's memory is")

(defparameter *old-lores*
  (make-array 16 :element-type 'u32
              :initial-contents
              '(#x000000 #xDD0033 #x000099 #xDD22DD
                #x007722 #x555555 #x2222FF #x66AAFF
                #x885500 #xFF6600 #xAAAAAA #xFF9988
                #x11DD00 #xFFFF00 #x44FF99 #xFFFFFF)))

(defun old-byte (a) (declare (type u32 a)) (aref (screen-memory *screen*) a))
(defun old-text-row (row)
  (declare (type u32 row))
  (+ (if (= *page* 1) #x0800 #x0400) (ash (logand row 7) 7) (* (ash row -3) 40)))

(defun old-text (x y)
  (declare (type u32 x y))
  (let* ((col (floor x 7)) (px (- x (* 7 col))) (gy (logand y 7))
         (ch (old-byte (+ (old-text-row (ash y -3)) col)))
         (inv (cond ((< ch #x40) 1) ((< ch #x80) (if (logbitp 4 *apple-frames*) 1 0)) (t 0)))
         (bits (screen-glyph ch gy))
         (on (if (and (>= px 1) (<= px 5) (logbitp (- 5 px) bits)) 1 0))
         (lit (if (= inv 1) (logxor on 1) on)))
    (declare (type u32 col px gy ch inv bits on lit))
    (if (= lit 1) #x00FF66 #x000000)))

(defun old-lores (x y)
  (declare (type u32 x y))
  (let ((b (old-byte (+ (old-text-row (ash y -3)) (floor x 7)))))
    (declare (type u32 b))
    (aref *old-lores* (if (>= (logand y 7) 4) (ash b -4) (logand b 15)))))

(defun old-hires (x y)
  (declare (type u32 x y))
  (let* ((col (floor x 7)) (px (- x (* 7 col)))
         (addr (+ (if (= *page* 1) #x4000 #x2000) (ash (logand y 7) 10) (ash (logand (ash y -3) 7) 7) (* (ash y -6) 40)))
         (b (old-byte (+ addr col)))
         (cur (if (logbitp px b) 1 0))
         (prev (if (and (> px 0) (logbitp (- px 1) b)) 1 0))
         (next (if (and (< px 6) (logbitp (+ px 1) b)) 1 0))
         (odd (logand x 1)))
    (declare (type u32 col px addr b cur prev next odd))
    (cond ((= cur 0) #x000000)
          ((or (= prev 1) (= next 1)) #xFFFFFF)
          ((not (logbitp 7 b)) (if (= odd 1) #x11DD00 #xDD22DD))
          (t (if (= odd 1) #xFF6600 #x2222FF)))))

(defun old-pixel (x y)
  (declare (type u32 x y))
  (case *kind* (0 (old-text x y)) (1 (old-lores x y)) (t (old-hires x y))))

(defun kinds-differ ()
  "lines whose kind is not the one the old text drew, over all switches"
  (let ((bad 0))
    (declare (type u32 bad))
    (dotimes (s 8)
      (let ((text (logand s 1)) (mixed (logand (ash s -1) 1)) (hires (ash s -2)))
        (declare (type u32 text mixed hires))
        (dotimes (y 192)
          (unless (= (screen-kind text mixed hires y)
                     (cond ((or (= text 1) (and (= mixed 1) (>= y 160))) 0)
                           ((= hires 1) 2)
                           (t 1)))
            (setq bad (+ bad 1))))))
    bad))

(defmacro screen-word (memory place)
  "a byte of the memory or of the glyphs, which are after it, or a word of the palette, which is in the constant bank"
  (cond ((core::same-name-p memory 'memory) `(judge-byte (grv "add" (grv "const" :imm +picture+) ,place)))
        ((core::same-name-p memory 'chargen) `(judge-byte (grv "add" (grv "const" :imm (+ +picture+ #x10000)) ,place)))
        (t `(grv "cbank" ,place :imm 1))))
(define-pixel-nodes screen-nodes isa.apple2video:screen :read screen-word)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x) (aref *screen-nodes* (pixel-register screen-nodes y)) (judge-y)
        (aref *screen-nodes* (pixel-register screen-nodes page)) (grv "const" :imm *page*)
        (aref *screen-nodes* (pixel-register screen-nodes flash)) (grv "const" :imm (screen-phase *apple-frames*)))
  (dotimes (k +screen-steps+) (screen-nodes (screen-insn k *kind*) *screen-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "apple2video: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (aref *screen-nodes* (pixel-register screen-nodes rgb)))

(defun screen-made (x y)
  (declare (type u32 x y))
  (setf (screen-x *screen*) x (screen-y *screen*) y
        (screen-page *screen*) *page* (screen-flash *screen*) (screen-phase *apple-frames*))
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k *kind*)))
      (declare (type u32 w))
      (unless (judge-left-out-p (wrap 32 (screen-number w))) (screen-step *screen* w))))
  (screen-rgb *screen*))

(defun random-picture ()
  (setq *kind* (judge-below 3) *page* (judge-below 2) *apple-frames* (judge-random))
  (dotimes (i #x6000)
    (let ((b (judge-below 256)))
      (setf (aref (screen-memory *screen*) i) b)
      (mem-write 8 (+ +picture+ i) b)))
  (dotimes (i 512)
    (let ((b (screen-glyph (ash i -3) (logand i 7))))
      (setf (aref (screen-chargen *screen*) i) b)
      (mem-write 8 (+ +picture+ #x10000 i) b)))
  (dotimes (i 32)
    (let ((c (screen-colour i)))
      (setf (aref (screen-palette *screen*) i) c (aref *judge-banks* (+ +gf-bank+ i)) c)))
  nil)

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge apple2video-judge :size (280 192) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ((host-write-string "  kind ") (host-write-udec *kind*) (host-write-string " page ") (host-write-udec *page*)
        (host-write-string " frames ") (host-write-hex *apple-frames* 16) (host-newline))
  :today ((x y) (old-pixel x y))
  :made ((x y) (screen-made x y))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.apple2video:screen)))

(define-entry main "main" ()
  (let ((kinds (kinds-differ)))
    (declare (type u32 kinds))
    (host-write-string "apple2video: lines of a wrong kind, 8 sets of switches: ") (host-write-udec kinds) (host-newline)
    (if (and (= (apple2video-judge) 0) (= kinds 0)) 0 1)))
