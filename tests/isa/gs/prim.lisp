;;;; prim.lisp - the GS's primitives on random states: their three programs (src/isa/gs/prim.lisp, pixel.lisp) against how they were drawn before (before.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each state is a random primitive of any type in a window of 64 x 32 pixels, or far over it: vertices in sixteenths, on
;;;; whole pixels, on one another's row or column, or anywhere in the 4096 pixels that XYZ has, in X, in Y or in both; any depth, colour and
;;;; fog; its texture by U and V or by S, T and Q, floats of every size among them; Gouraud, fog, blending and the tests on
;;;; or off; the scissor whole or not; both contexts. The window is at a random place of the 2048 x 2048 pixels that a GS
;;;; draws in, and in one state of eight the scissor begins anywhere to its left, so that a row's first pixel may be as far
;;;; away as it can be. The texture is the window itself, its depths, or other pages; ZBUF's page is now and then FRAME's.
;;;;
;;;; The old code draws it into one memory, the programs into another that was the same, and the window's pages of
;;;; FRAME's and ZBUF's buffer are compared. After the first states the two memories are compared whole. Then, compiled, each
;;;; instruction of the set-up, the row, and those of the pixel that a primitive gives it, is left out in turn, and some pixel
;;;; must differ.
;;;;
;;;; In one state of six every pixel of the window is tried, as a graph does, and COVER finds the row's; not where the scissor
;;;; begins left of the window, whose pixels the old text drew too.
;;;;
;;;; Needs no GPU. The judge is tests/grv/judge.lisp's.

(defpackage :gs-prim-test
  (:use :cl :core :isa.gs)
  (:import-from :isa.gs #:*gd* #:gs-setup #:gs-before-prim #:gs-own-p #:gs-own-pages #:gs-prim-vertices #:gs-stage #:gs-program #:do-gs-rows #:gs-run-program
                #:gsm-vx #:gsm-vy #:gsm-vz #:gsm-vc #:gsm-vf #:gsm-vu #:gsm-vv #:gsm-vs #:gsm-vt #:gsm-vq #:gsm-owned #:gsm-whole #:gsm-x #:gsm-y
                #:gsm-x0 #:gsm-x1 #:gsm-y0 #:gsm-y1 #:gsm-first #:gsm-past
                #:gs-prim-run #:gs-prim-pixels #:gs-setup-program #:gs-row-program #:gs-pixel-program #:*gs-setup-program* #:*gs-row-program* #:*gs-pixel-program*
                #:gs-setup-step #:gs-row-step #:gs-pixel-step)
  (:import-from :isel #:define-judge #:judge-below #:judge-random #:judge-give #:judge-left-out-p))

(in-package :gs-prim-test)

(declaim (type gsm *a* *b*) (type u32 *attr* *drawn* *owned* *wide* *wx* *wy* *ox* *oy* *frame-page* *depth-page* *shown*) (type (unsigned-byte 1) *filled*))
(defvar *a* (make-gsm))       ; the old code draws here
(defvar *b* (make-gsm))       ; and the programs here
(defparameter *filled* 0)
(defparameter *attr* 0)
(defparameter *drawn* 0)      ; primitives drawn by both, those left out of a program among them
(defparameter *owned* 0)      ; those whose texture may lie where they draw
(defparameter *wide* 0)       ; those whose WHOLE is 2^31 or more
(defparameter *shown* 0)      ; those that wrote a colour
(defparameter *wx* 0)         ; the window's first pixel, multiples of 64 and 32
(defparameter *wy* 0)
(defparameter *ox* 0)         ; what XYOFFSET is taken to be
(defparameter *oy* 0)
(defparameter *frame-page* 0) ; and the pages of local memory that hold its colours and its depths
(defparameter *depth-page* 0)

;; a page is 2048 words: the window's 64 x 32 pixels, or, where a pixel has 16 bits, those and the 32 rows beside them. The
;; words of a page are compared in their own order, whichever pixel each belongs to
(defmacro page-word (page x y) `(+ (* 2048 ,page) (* 64 ,y) ,x))
(defun chance (n) "true once in N" (declare (type u32 n)) (= (judge-below n) 0))
(defun bits (n lsb) "N random bits at bit LSB" (declare (type (integer 1 32) n) (type (integer 0 63) lsb))
  (wrap 64 (ash (logand (judge-random) (- (ash 1 n) 1)) lsb)))

(defun both (address value)
  (declare (type (unsigned-byte 7) address) (type u64 value))
  (setf (aref (gsm-reg *a*) address) value (aref (gsm-reg *b*) address) value)
  nil)

(defun fill-memories ()
  (when (= *filled* 0)
    (setq *filled* 1)
    (dotimes (i +gs-words+) (let ((v (wrap 32 (judge-random)))) (declare (type u32 v)) (setf (aref (gsm-mem *a*) i) v (aref (gsm-mem *b*) i) v)))
    (dotimes (i 256) (let ((v (wrap 32 (judge-random)))) (declare (type u32 v)) (setf (aref (gsm-clut *a*) i) v (aref (gsm-clut *b*) i) v))))
  nil)

(defun words-apart ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i +gs-words+) (unless (= (aref (gsm-mem *a*) i) (aref (gsm-mem *b*) i)) (setq n (+ n 1))))
    n))

;;; ---- a random primitive ------------------------------------------------------------------------------------

(defun a-float (k)
  "S, T or Q: K 0 one near 1, else -2 to 2 or so; now and then any that a register can hold (no infinity, no NaN), or 0"
  (declare (type u32 k))
  (cond ((chance 24) 0.0)
        ((chance 24) (bits-f32 (logior (bits 23 0) (ash (judge-below 255) 23) (bits 1 31))))
        ((= k 0) (+ 0.5 (/ (float (judge-below 65536) 1.0) 65536.0)))
        (t (- (/ (float (judge-below 65536) 1.0) 16384.0) 2.0))))

(defun random-vertex (i far)
  "vertex I; FAR: away from the window in both. *OX* and *OY* are the primitive's offset, so that its vertices are 0 to 65535 less that"
  (declare (type (integer 0 2) i))
  (let ((x (+ (* 16 *wx*) (- (judge-below 1536) 256))) (y (+ (* 16 *wy*) (- (judge-below 1024) 256))) (k (if far 7 (judge-below 12))))
    (declare (type s32 x y) (type u32 k))
    (when (or (= k 0) (= k 7)) (setq x (- (case (judge-below 4) (0 0) (1 65535) (t (judge-below 65536))) *ox*)))
    (when (or (= k 1) (= k 7)) (setq y (- (case (judge-below 4) (0 0) (1 65535) (t (judge-below 65536))) *oy*)))
    (when (<= 2 k 4) (setq x (* 16 (ash x -4)) y (* 16 (ash y -4))))
    (when (and (> i 0) (= k 5)) (setq y (aref (gsm-vy *a*) (- i 1))))
    (when (and (> i 0) (= k 6)) (setq x (aref (gsm-vx *a*) (- i 1))))
    (macrolet ((give (&rest slots) `(progn ,@(loop for (slot v) in slots collect `(let ((v ,v)) (setf (aref (,slot *a*) i) v (aref (,slot *b*) i) v))))))
      (give (gsm-vx x) (gsm-vy y) (gsm-vz (if (chance 3) (judge-below #x1000000) (wrap 32 (judge-random)))) (gsm-vc (wrap 32 (judge-random)))
            (gsm-vf (judge-below 256)) (gsm-vu (judge-below (if (chance 2) 1024 16384))) (gsm-vv (judge-below (if (chance 2) 1024 16384)))
            (gsm-vs (a-float 1)) (gsm-vt (a-float 1)) (gsm-vq (a-float 0)))))
  nil)

(defun random-scissor ()
  "SCISSOR: the window or a part of it, and now and then what lies to its left as well"
  (let ((x0 0) (x1 63) (y0 0) (y1 31))
    (declare (type u32 x0 x1 y0 y1))
    (unless (chance 2) (setq x0 (judge-below 40) x1 (+ 30 (judge-below 34)) y0 (judge-below 20) y1 (+ 15 (judge-below 17))))
    (logior (if (chance 8) (judge-below (+ *wx* 1)) (+ *wx* x0)) (ash (+ *wx* x1) 16) (ash (+ *wy* y0) 32) (ash (+ *wy* y1) 48))))

(defun random-registers (ctx)
  (declare (type (unsigned-byte 1) ctx))
  (let* ((fpsm (case (judge-below 4) (0 #x00) (1 #x01) (2 #x02) (t #x0A))) (zpsm (case (judge-below 4) (0 0) (1 1) (2 2) (t 10)))
         (bw (judge-below 4)) (fbp (judge-below 512)) (zbp (if (chance 6) fbp (judge-below 512))) (tpage (judge-below 512)))
    (declare (type u32 fpsm zpsm bw fbp zbp tpage))
    (flet ((page (bp psm) (declare (type u32 bp psm)) (logand (+ bp (* bw (ash *wy* (if (>= psm 2) -6 -5))) (ash *wx* -6)) 511)))
      (setq *frame-page* (page fbp fpsm) *depth-page* (page zbp zpsm)))
    (case (judge-below 4) (0 (setq tpage *frame-page*)) (1 (setq tpage *depth-page*)))
    (both (+ #x4C ctx) (logior fbp (ash bw 16) (ash fpsm 24) (if (chance 6) (bits 32 32) 0)))
    (both (+ #x4E ctx) (logior zbp (ash zpsm 24) (if (chance 6) (ash 1 32) 0)))
    (both (+ #x47 ctx) (logior (if (chance 6) (logior 1 (bits 3 1) (bits 8 4) (bits 2 12)) 0) (if (chance 8) (logior (ash 1 14) (bits 1 15)) 0)
                               (if (chance 5) 0 (ash 1 16)) (ash (+ 1 (judge-below 3)) 17)))
    (both (+ #x42 ctx) (logior (bits 8 0) (bits 8 32)))
    (both (+ #x06 ctx) (logior (* 32 tpage) (if (chance 4) (judge-below 32) 0) (ash (+ 1 (judge-below 2)) 14)
                               (ash (case (judge-below 5) (0 #x01) (1 #x02) (2 #x13) (t #x00)) 20)
                               (ash (if (chance 8) (judge-below 16) (judge-below 7)) 26) (ash (if (chance 8) (judge-below 16) (judge-below 7)) 30)
                               (bits 1 34) (bits 2 35) (ash (if (chance 2) 0 2) 51)))
    (both (+ #x14 ctx) (bits 1 5))
    (both (+ #x08 ctx) (logior (bits 2 0) (bits 2 2) (bits 6 4) (bits 6 14) (bits 6 24) (bits 6 34)))
    (both (+ #x40 ctx) (random-scissor))
    (both (+ #x4A ctx) (if (chance 8) 1 0)) (both #x3B (logior (bits 8 0) (bits 1 15) (bits 8 32))) (both #x3D (bits 24 0))
    (both #x45 (if (chance 4) 1 0)) (both #x44 (logior (bits 32 0) (bits 32 32))) (both #x46 (bits 1 0)) (both #x49 (if (chance 6) 1 0))
    (both #x22 (if (chance 12) (bits 2 0) 0)))
  nil)

;;; ---- it, drawn ---------------------------------------------------------------------------------------------

(defmacro stage-of (isa name) "the stage of NAME" (ash (insn-match (find-insn isa name)) -64))
(defconstant +setup-insns+ 29)
(defconstant +row-insns+ 15)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *given* '(begin cover depth gouraud across down weigh0 weigh1 weigh2 stride haze shaded along project stretch place texel-before scissor)
    "the pixel's instructions that are judged here, not in pixel.lisp"))
(defconstant +numbers+ (+ 29 15 18))
(defmacro given-number (stage)
  `(case ,stage ,@(loop for n in *given* for k from (+ +setup-insns+ +row-insns+)
                        collect `(,(ash (insn-match (find-insn 'isa.gs::gs-pixel (intern (symbol-name n) :isa.gs))) -64) ,k))
     (t 999)))

(defun kept (program n isa)
  "the first N words of PROGRAM without the one left out -> how many. The judge's numbers: the set-up's stages (ISA 0), the row's (1),
   the pixel's as *GIVEN* has them (2)"
  (declare (type gs-program program) (type u32 n isa))
  (let ((m 0))
    (declare (type u32 m))
    (dotimes (k n)
      (let* ((w (aref program k)) (stage (wrap 8 (ash w -64))))
        (declare (type u8 stage))
        (unless (judge-left-out-p (case isa (0 stage) (1 (+ +setup-insns+ stage)) (t (given-number stage))))
          (setf (aref program m) w) (setq m (+ m 1)))))
    m))

(defun every-pixel (g rows n)
  "GS-ONE-BY-ONE, but each pixel of the window is tried in the rows"
  (declare (type gsm g) (type u32 rows n))
  (do-gs-rows (g rows y first past)
    (dotimes (i 64)
      (setf (gsm-x g) (+ *wx* i) (gsm-y g) (wrap 32 y))
      (gs-run-program g gs-pixel-step *gs-pixel-program* n)))
  nil)

(defun by-rules (g every)
  "the primitive into G by its programs, as GS-PRIM-RUN (src/isa/gs/prim.lisp) does it, but for the instruction that is left out"
  (declare (type gsm g) (type (unsigned-byte 1) every))
  (let ((n (kept *gs-setup-program* (gs-setup-program g *attr*) 0)))
    (declare (type u32 n))
    (gs-run-program g gs-setup-step *gs-setup-program* n))
  ;; without CLIP a primitive has all its rows and columns: those around the window will do
  (when (judge-left-out-p (stage-of isa.gs::gs-setup isa.gs::clip))
    (unless (<= (logand *attr* 7) 2)
      (setf (gsm-x0 g) (wrap 32 (max (sext 32 (gsm-x0 g)) *wx*)) (gsm-x1 g) (wrap 32 (min (sext 32 (gsm-x1 g)) (+ *wx* 64)))
            (gsm-y0 g) (wrap 32 (max (sext 32 (gsm-y0 g)) *wy*)) (gsm-y1 g) (wrap 32 (min (sext 32 (gsm-y1 g)) (+ *wy* 32))))))
  (let* ((rows (kept *gs-row-program* (gs-row-program g *attr*) 1)) (n (kept *gs-pixel-program* (gs-pixel-program g *attr* every) 2)))
    (declare (type u32 rows n))
    (if (= every 1) (every-pixel g rows n) (gs-prim-pixels g *attr* rows n)))
  nil)

(defun random-primitive ()
  (fill-memories)
  (setq *wx* (* 64 (judge-below 32)) *wy* (* 32 (judge-below 64)) *drawn* (+ *drawn* 1))
  (let* ((ctx (judge-below 2)) (kind (case (judge-below 12) (0 0) (1 1) (2 2) ((3 4 5) 6) (6 4) (7 5) (t 3))))
    (declare (type (unsigned-byte 1) ctx) (type u32 kind))
    (random-registers ctx)
    (setq *attr* (logior kind (bits 1 3) (if (chance 3) 0 (ash 1 4)) (if (chance 3) (ash 1 5) 0) (if (chance 3) (ash 1 6) 0) (bits 1 8) (ash ctx 9)))
    (dotimes (i 4096)
      (let ((v (if (chance 3) 0 (wrap 32 (judge-random)))) (at (+ (* 2048 (if (< i 2048) *frame-page* *depth-page*)) (logand i 2047))))
        (declare (type u32 v at))
        (setf (aref (gsm-mem *a*) at) v (aref (gsm-mem *b*) at) v)))
    (setq *ox* (+ 256 (judge-below (- 63744 (* 16 *wx*)))) *oy* (+ 256 (judge-below (- 64000 (* 16 *wy*)))))
    (let ((far (chance 6))) (dotimes (i 3) (random-vertex i far)))
    (gs-setup *a* *attr*)
    (let ((before (gsm-pixels *a*)))
      (gs-before-prim *a* *gd* *attr*)
      (unless (= before (gsm-pixels *a*)) (setq *shown* (+ *shown* 1))))
    (setf (gsm-owned *b*) (if (gs-own-p *gd*) 1 0))
    (when (= (gsm-owned *b*) 1)
      (setq *owned* (+ *owned* 1))
      (gs-own-pages *b* *gd* (gs-prim-vertices kind)))
    (by-rules *b* (if (and (>= kind 3) (>= (logand (aref (gsm-reg *b*) (+ #x40 ctx)) 2047) *wx*) (chance 6)) 1 0))
    (setq *wide* (+ *wide* (ash (gsm-whole *b*) -31))))
  nil)

(defmacro dolist-regs (addresses)
  "the state's registers of its context, by their addresses"
  `(let ((ctx (ldb (byte 1 9) *attr*)))
     (declare (type (unsigned-byte 1) ctx))
     ,@(loop for a in addresses
             collect `(progn (host-write-string "  ") (host-write-hex (+ ,a ctx) 2) (host-write-string " ") (host-write-hex (aref (gsm-reg *a*) (+ ,a ctx)) 16)))
     (host-newline)))

(defun say-state ()
  (host-write-string "  window ") (host-write-udec *wx*) (host-write-string " ") (host-write-udec *wy*)
  (host-write-string ", attributes ") (host-write-hex *attr* 3) (host-newline)
  (dotimes (i 3)
    (host-write-string "  vertex")
    (macrolet ((say (&rest forms) `(progn ,@(loop for f in forms collect `(progn (host-write-string " ") (host-write-hex (wrap 32 ,f) 8))))))
      (say (aref (gsm-vx *a*) i) (aref (gsm-vy *a*) i) (aref (gsm-vz *a*) i) (aref (gsm-vc *a*) i) (aref (gsm-vf *a*) i) (aref (gsm-vu *a*) i) (aref (gsm-vv *a*) i)
           (f32-bits (aref (gsm-vs *a*) i)) (f32-bits (aref (gsm-vt *a*) i)) (f32-bits (aref (gsm-vq *a*) i))))
    (host-newline))
  (dolist-regs (#x06 #x08 #x14 #x40 #x42 #x47 #x4C #x4E))
  nil)

(defconstant +states+ (if (boundp 'isel::*gs-prim-states*) (symbol-value 'isel::*gs-prim-states*) 40))
(defconstant +without+ (if (boundp 'isel::*gs-prim-states*) +numbers+ 0) "leaving each one out takes minutes where the test is evaluated")
(define-judge gs-prim-judge :size (64 32)
  :states +states+ :lines 32 :words 2
  :state ((random-primitive))
  :today ((x y) (progn (judge-give 1 (aref (gsm-mem *a*) (page-word *depth-page* x y))) (aref (gsm-mem *a*) (page-word *frame-page* x y))))
  :made ((x y) (progn (judge-give 1 (aref (gsm-mem *b*) (page-word *depth-page* x y))) (aref (gsm-mem *b*) (page-word *frame-page* x y))))
  :say ((say-state))
  :without +without+)

;; tests/grv/run.lisp calls it by this name
(define-entry isel::main "main" ()
  (dotimes (k +states+) (random-primitive))
  (let ((apart (words-apart)) (shown *shown*) (owned *owned*) (wide *wide*) (colours (gsm-pixels *a*)) (made (gsm-pixels *b*)))
    (declare (type u32 apart shown owned wide) (type u64 colours made))
    (host-write-udec +states+) (host-write-string " primitives, ") (host-write-udec shown) (host-write-string " of them wrote a colour, ")
    (host-write-udec owned) (host-write-string " may read their own target, ") (host-write-udec wide) (host-write-string " are wide; colours ")
    (host-write-udec (wrap 32 colours)) (host-write-string "; words of local memory apart ") (host-write-udec apart) (host-newline)
    (let ((bad (gs-prim-judge)))
      (declare (type u32 bad))
      (host-write-string "primitives, each instruction's own among them: ") (host-write-udec *drawn*) (host-newline)
      (if (= (+ bad apart (gsm-unknown *b*)) 0) 0 1))))
#-ctil (isel::main)
