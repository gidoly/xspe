;;;; pixel.lisp - a pixel of the BBC Micro's picture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 640 x 256 dots. The CRTC gives a line its address (MA), its row within a character (RA), the characters it shows
;;;; (HDISP) and whether it shows any (SHOWN); the rest of the line is black. A character is a byte, of 8 dots with the
;;;; fast clock and 16 with the slow one, at (MA + column) * 8 + RA in the 32 KiB; past their end the hardware takes the
;;;; screen's size (WRAP) off. What a byte's bits mean is the class's, from the ULA's control register; the pen they make
;;;; has a physical colour, of red, green and blue.
;;;;
;;;; An instruction's word is its step's number above the class. From the same bodies come the processor's code
;;;; (SCREEN-STEP) and a graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.bbcvula)

(defconstant +screen-width+ 640)
(defconstant +screen-height+ 256)
(defconstant +screen-steps+ 4 "the instructions of a picture's program")
(defconstant +mode0+ 0)
(defconstant +mode1+ 1)
(defconstant +mode2+ 2)
(defconstant +mode4+ 3)
(defconstant +mode5+ 4 "and every other setting of the control register")

(defstruct (screen (:conc-name screen-))
  (memory (make-array 32768 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (32768)))
  (pens (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (16)))
  (palette (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (x 0 :type u32) (y 0 :type u32) (shown 0 :type u32) (hdisp 0 :type u32) (ma 0 :type u32) (ra 0 :type u32) (wrap 0 :type u32)
  (column 0 :type u32) (data 0 :type u32) (index 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 32768 :width 8 :doc "the 32 KiB of main memory")
  (pens :count 16 :width 8 :doc "a pen's physical colour")
  (palette :count 8 :width 24 :storage 32 :doc "the physical colours, #xRRGGBB: SCREEN-COLOUR")
  (x :width 10 :storage 32) (y :width 8 :storage 32 :doc "the line: no step reads it")
  (shown :width 1 :storage 32) (hdisp :width 7 :storage 32) (ma :width 14 :storage 32) (ra :width 3 :storage 32)
  (wrap :width 15 :storage 32 :doc "the screen's size in memory")
  (column :width 7 :storage 32 :doc "the dot's character") (data :width 8 :storage 32 :doc "its byte")
  (index :width 4 :storage 32 :doc "the pen") (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of the BBC Micro's picture: a step's number, then the class of the mode")

(defun screen-class (control)
  "the class of the mode that the control register CONTROL sets: its clock (bit 4) and characters a line (bits 3..2)"
  (declare (type u32 control))
  (let ((fast (logand (ash control -4) 1)) (chars (logand (ash control -2) 3)))
    (declare (type u32 fast chars))
    (cond ((and (= fast 1) (= chars 3)) +mode0+)
          ((and (= fast 1) (= chars 2)) +mode1+)
          ((and (= fast 1) (= chars 1)) +mode2+)
          ((and (= fast 0) (= chars 2)) +mode4+)
          (t +mode5+))))

(defmacro address (ma column ra wrap)
  "the address of the byte of CHARACTER of a line: past the end of memory the screen's size is taken off"
  `(let ((raw (logior (ash (+ ,ma ,column) 3) ,ra)))
     (if (>= raw #x8000) (logand (- raw ,wrap) #x7FFF) (logand raw #x7FFF))))

(defun screen-address (ma column ra wrap)
  (declare (type u32 ma column ra wrap))
  (address ma column ra wrap))

(defun screen-colour (i)
  "the physical colour I: bit 0 red, bit 1 green, bit 2 blue"
  (declare (type u32 i))
  (logior (if (logbitp 0 i) #xFF0000 0) (if (logbitp 1 i) #x00FF00 0) (if (logbitp 2 i) #x0000FF 0)))

(definsn screen fast "000000 0 -" (:doc "a character of 8 dots: modes 0 and 1")
  (set-reg column (ash (reg x) -3)))
(definsn screen fast2 "00000010" (:doc "mode 2's characters are of 8 dots too")
  (set-reg column (ash (reg x) -3)))
(definsn screen slow "00000 011" (:doc "a character of 16 dots: mode 4")
  (set-reg column (ash (reg x) -4)))
(definsn screen slow5 "00000100" (:doc "mode 5's and every other setting's are of 16 dots too")
  (set-reg column (ash (reg x) -4)))

(definsn screen fetch "00001 ---" (:doc "the character's byte")
  (set-reg data (reg memory (address (reg ma) (reg column) (reg ra) (reg wrap)))))

(definsn screen pen0 "00010000" (:doc "mode 0: eight dots of a bit, pen 0 or 8")
  (set-reg index (logand (ash (logand (ash (reg data) (logand (reg x) 7)) #xFF) -4) 8)))
(definsn screen pen1 "00010001" (:doc "mode 1: four dots of 2 pixels, bit 7-p is the pen's 8 and bit 3-p its 2")
  (let ((b (logand (ash (reg data) (logand (ash (reg x) -1) 3)) #xFF)))
    (set-reg index (logior (logand (ash b -4) 8) (logand (ash b -2) 2)))))
(definsn screen pen2 "00010010" (:doc "mode 2: two dots of 4 pixels, bits 7 5 3 1 for the first and 6 4 2 0 for the second")
  (let ((b (logand (ash (reg data) (logand (ash (reg x) -2) 1)) #xFF)))
    (set-reg index (logior (logand (ash b -4) 8) (logand (ash b -3) 4) (logand (ash b -2) 2) (logand (ash b -1) 1)))))
(definsn screen pen4 "00010011" (:doc "mode 4: eight dots of 2 pixels, pen 0 or 8")
  (set-reg index (logand (ash (logand (ash (reg data) (logand (ash (reg x) -1) 7)) #xFF) -4) 8)))
(definsn screen pen5 "00010100" (:doc "mode 5: four dots of 4 pixels, as mode 1's")
  (let ((b (logand (ash (reg data) (logand (ash (reg x) -2) 3)) #xFF)))
    (set-reg index (logior (logand (ash b -4) 8) (logand (ash b -2) 2)))))

(definsn screen colour "00011 ---" (:doc "the pen's colour, black outside the characters shown")
  (set-reg rgb (if (or (= (reg shown) 0) (>= (reg column) (reg hdisp)))
                   0
                   (reg palette (logand (reg pens (reg index)) 7)))))

(defun screen-insn (k class)
  "instruction K of the program of a line of the mode's CLASS"
  (declare (type u32 k class))
  (logior (ash k 3) (logand class 7)))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "bbcvula: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
