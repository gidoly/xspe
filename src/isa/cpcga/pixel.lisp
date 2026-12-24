;;;; pixel.lisp - a pixel of the CPC's picture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 640 x 200 dots. The CRTC gives a line its address (MA), its row within a character (RA), the characters it shows
;;;; (HDISP) and whether it shows any (SHOWN); the rest of the line is the border. A character is two bytes of the base
;;;; 64 KiB, at MA's bits 13..12 as the 16 KiB block, RA as the 2 KiB within it and the low ten bits of MA. What a byte's
;;;; bits mean is the mode's: 2 dots of 16 pens, 4 of 4, or 8 of 2. The pen's ink is one of 32 hardware colours.
;;;;
;;;; An instruction's word is its step's number above the mode. From the same bodies come the processor's code
;;;; (SCREEN-STEP) and a graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.cpcga)

(defconstant +screen-width+ 640)
(defconstant +screen-height+ 200)
(defconstant +screen-steps+ 5 "the instructions of a picture's program")

(defstruct (screen (:conc-name screen-))
  (memory (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (65536)))
  (inks (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (32)))
  (palette (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (32)))
  (x 0 :type u32) (y 0 :type u32) (shown 0 :type u32) (hdisp 0 :type u32) (ma 0 :type u32) (ra 0 :type u32)
  (data 0 :type u32) (index 0 :type u32) (hardware 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 65536 :width 8 :doc "the base 64 KiB")
  (inks :count 32 :width 8 :doc "a pen's hardware colour; 16 is the border's")
  (palette :count 32 :width 24 :storage 32 :doc "the hardware colours, #xRRGGBB: SCREEN-COLOUR")
  (x :width 10 :storage 32) (y :width 8 :storage 32 :doc "the line: no step reads it") (shown :width 1 :storage 32) (hdisp :width 6 :storage 32) (ma :width 14 :storage 32)
  (ra :width 3 :storage 32)
  (data :width 8 :storage 32 :doc "the byte")
  (index :width 5 :storage 32 :doc "its pen, 16 for the border")
  (hardware :width 5 :storage 32 :doc "the pen's ink") (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of the CPC's picture: a step's number, then the mode")

(defun screen-block (ma ra)
  "where the 2 KiB begin that a line with the address MA and the row RA reads"
  (declare (type u32 ma ra))
  (logior (ash (logand ma #x3000) 2) (ash ra 11)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *screen-colours*
    '(#x808080 #x808080 #x00FF80 #xFFFF80 #x000080 #xFF0080 #x008080 #xFF8080
      #xFF0080 #xFFFF80 #xFFFF00 #xFFFFFF #xFF0000 #xFF00FF #xFF8000 #xFF80FF
      #x000080 #x00FF80 #x00FF00 #x00FFFF #x000000 #x0000FF #x008000 #x0080FF
      #x800080 #x80FF80 #x80FF00 #x80FFFF #x800000 #x8000FF #x808000 #x8080FF)
    "the Gate Array's 32 hardware colours, 27 of them different"))

(defun screen-colour (i)
  "the hardware colour I, #xRRGGBB"
  (declare (type u32 i))
  (macrolet ((colours () `(case i ,@(loop for c in *screen-colours* for n from 0 collect (list n c)) (t 0)))) (colours)))

(definsn screen fetch "000000 --" (:doc "the byte: the character's first or second")
  (set-reg data (reg memory (logand (+ (logior (ash (logand (reg ma) #x3000) 2)
                                             (ash (reg ra) 11)
                                             (ash (logand (+ (reg ma) (ash (reg x) -4)) #x3FF) 1))
                                     (logand (ash (reg x) -3) 1))
                                  #xFFFF))))

(definsn screen pen0 "00000100" (:doc "mode 0: two dots of 4, bits 7 3 5 1 for the first and 6 2 4 0 for the second")
  (let ((b (logand (ash (reg data) (logand (ash (reg x) -2) 1)) #xFF)))
    (set-reg index (logior (ash b -7) (logand (ash b -2) 2) (logand (ash b -3) 4) (logand (ash b 2) 8)))))

(definsn screen pen1 "00000101" (:doc "mode 1: four dots of 2, bit 7-p the low bit of the pen and bit 3-p the high")
  (let* ((p (logand (ash (reg x) -1) 3))
         (b (logand (ash (reg data) p) #xFF)))
    (set-reg index (logior (ash b -7) (logand (ash b -2) 2)))))

(definsn screen pen2 "0000011 -" (:doc "mode 2, and 3 as this text has it: eight dots of a bit")
  (set-reg index (logand (ash (reg data) (- (logand (- 7 (reg x)) 7))) 1)))

(definsn screen border "000010 --" (:doc "outside the characters shown it is the border's pen")
  (when (or (= (reg shown) 0) (>= (ash (reg x) -4) (reg hdisp)))
    (set-reg index 16)))

(definsn screen ink "000011 --" (:doc "the pen's hardware colour")
  (set-reg hardware (logand (reg inks (reg index)) 31)))

(definsn screen colour "000100 --" (:doc "its red, green and blue")
  (set-reg rgb (reg palette (reg hardware))))

(defun screen-insn (k mode)
  "instruction K of the program of a line in MODE"
  (declare (type u32 k mode))
  (logior (ash k 2) (logand mode 3)))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "cpcga: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
