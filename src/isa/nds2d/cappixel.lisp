;;;; cappixel.lisp - a pixel of the DS's display capture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What cap.lisp's header names, as rules: source A is the engine's pixel as it is shown (GFX) or the 3D picture's
;;;; (THREE), source B the halfword of VRAM or of the main memory display, and the program ends in what is written:
;;;; TAKE-A, TAKE-B or BLEND. A is brought to 5 bits a channel, its alpha one bit.

(in-package :isa.nds2d)

(defstruct (p2c (:conc-name p2c-))
  (eva 0 :type u32) (evb 0 :type u32)
  (a 0 :type u32) (aa 0 :type u32) (c 0 :type u32) (out 0 :type u32)
  (program (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (2)))
  (steps 0 :type u32))

(defregs p2c
  (eva :width 5 :storage 32 :doc "0-16") (evb :width 5 :storage 32)
  (a :width 32 :storage 32 :doc "R G B in bytes, 6 bits a channel, and for the 3D picture alpha; then 5 a channel")
  (aa :width 1 :storage 32) (c :width 16 :storage 32 :doc "source B: 5 bits a channel and alpha")
  (out :width 16 :storage 32))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *p2c-stages* '(gfx three take-a take-b blend) "a captured pixel's stages; a stage's place is its number")
  (defun p2c-stage (name)
    (or (position name *p2c-stages*) (error "no captured pixel stage ~S" name))))

(defisa p2c :width 8 :state p2c :doc "the rules of a captured pixel: a stage alone")

(defmacro defp2c (name doc &body body)
  `(definsn p2c ,name ,(format nil "~8,'0B" (p2c-stage name)) (:doc ,doc) ,@body))

(defmacro five-bits (v)
  "R G B in bytes, each halved"
  `(logior (ash (bit-field ,v 0 8) -1) (ash (ash (bit-field ,v 8 8) -1) 8) (ash (ash (bit-field ,v 16 8) -1) 16)))
(defmacro word5 (v alpha)
  "R G B in bytes, 5 bits each, and ALPHA, as a halfword"
  `(logior (bit-field ,v 0 5) (ash (bit-field ,v 8 5) 5) (ash (bit-field ,v 16 5) 10) (ash ,alpha 15)))
(defmacro channel (i)
  "channel I of A and B blended: each by its alpha and coefficient"
  `(min 31 (ash (+ (* (bit-field (reg a) (* 8 ,i) 8) (reg aa) (reg eva))
                   (* (bit-field (reg c) (* 5 ,i) 5) (logand (ash (reg c) -15) 1) (reg evb)) 8)
                -4)))

(defp2c gfx "source A is the engine's pixel, opaque"
  (progn (set-reg aa 1) (set-reg a (five-bits (reg a)))))
(defp2c three "source A is the 3D picture's: opaque where its alpha is not 0"
  (progn (set-reg aa (if (= (ash (reg a) -24) 0) 0 1)) (set-reg a (five-bits (logand (reg a) #xFFFFFF)))))
(defp2c take-a "A alone" (set-reg out (word5 (reg a) (reg aa))))
(defp2c take-b "B alone" (set-reg out (reg c)))
(defp2c blend "A and B; opaque where a source that counts is"
  (set-reg out (logior (channel 0) (ash (channel 1) 5) (ash (channel 2) 10)
                       (ash (logior (if (> (reg eva) 0) (reg aa) 0) (if (> (reg evb) 0) (logand (ash (reg c) -15) 1) 0)) 15))))

(defun p2c-illegal (cpu insn)
  (declare (type p2c cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "nds2d: no instruction of a captured pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor p2c-step p2c :illegal p2c-illegal)
