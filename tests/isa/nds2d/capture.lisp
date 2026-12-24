;;;; capture.lisp - a captured pixel's instructions (src/isa/nds2d/cappixel.lisp) against the arithmetic of the capture as
;;;; written by hand, on pseudo-random sources and coefficients, every pair of source A and program.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds2d)

(declaim (type u32 *cap-seed*))
(defvar *cap-seed* #x6C8E9CF5)
(defvar *cap-program* (make-p2c))

(defun cap-random ()
  (setq *cap-seed* (logxor *cap-seed* (wrap 32 (ash *cap-seed* 13)))
        *cap-seed* (logxor *cap-seed* (ash *cap-seed* -17))
        *cap-seed* (logxor *cap-seed* (wrap 32 (ash *cap-seed* 5))))
  *cap-seed*)

(defun hand-capture-pixel (word three c source eva evb)
  "what the capture wrote by hand: source A the shown pixel or, THREE 1, the 3D picture's WORD"
  (declare (type u32 word three c source eva evb))
  (let ((a word) (aa 1) (b 0) (ba 0) (d 0) (da 0))
    (declare (type u32 a aa b ba d da))
    (when (= three 1)
      (setq a (logand word #xFFFFFF) aa (if (= (ash word -24) 0) 0 1)))
    (setq a (logior (ash (bit-field a 0 8) -1) (ash (ash (bit-field a 8 8) -1) 8) (ash (ash (bit-field a 16 8) -1) 16)))
    (setq b (logior (bit-field c 0 5) (ash (bit-field c 5 5) 8) (ash (bit-field c 10 5) 16)) ba (bit-at c 15))
    (cond ((= source 0) (setq d a da aa))
          ((= source 1) (setq d b da ba))
          (t (dotimes (i 3)
               (setq d (logior d (ash (min 31 (ash (+ (* (bit-field a (* 8 i) 8) aa eva) (* (bit-field b (* 8 i) 8) ba evb) 8) -4))
                                      (* 8 i)))))
             (setq da (logior (if (> eva 0) aa 0) (if (> evb 0) ba 0)))))
    (logior (bit-field d 0 5) (ash (bit-field d 8 5) 5) (ash (bit-field d 16 5) 10) (ash da 15))))

(defmacro p2c-stage-of (name) (p2c-stage name))

(define-entry main "main" ()
  (let ((p *cap-program*) (bad 0) (n 0))
    (declare (type u32 bad n))
    (dotimes (s 20000)
      (let* ((r (cap-random)) (three (logand r 1)) (source (logand (ash r -1) 3))
             (eva (mod (ash r -3) 17)) (evb (mod (ash r -11) 17))
             ;; an alpha of 0 is one of the 3D picture's cases that few words have
             (word (let ((w (cap-random))) (declare (type u32 w))
                     (if (= three 1) (if (= (logand r #x70000) 0) (logand w #x3F3F3F) (logand w #x1F3F3F3F))
                         (logand w #x3F3F3F))))
             (c (logand (cap-random) #xFFFF)))
        (declare (type u32 r three source eva evb word c))
        (setf (p2c-eva p) eva (p2c-evb p) evb (p2c-a p) word (p2c-c p) c)
        (p2c-step p (if (= three 1) (p2c-stage-of three) (p2c-stage-of gfx)))
        (p2c-step p (case source (0 (p2c-stage-of take-a)) (1 (p2c-stage-of take-b)) (t (p2c-stage-of blend))))
        (setq n (+ n 1))
        (unless (= (p2c-out p) (hand-capture-pixel word three c source eva evb)) (setq bad (+ bad 1)))))
    (host-write-string "nds2d-capture: ") (host-write-udec n) (host-write-string " pixels, ") (host-write-udec bad) (host-write-string " differ") (host-newline)))
