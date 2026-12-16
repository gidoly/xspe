;;;; alu.lisp - Microchip PIC byte-oriented, literal, and Enhanced Mid-Range ALU instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

;;; ---- Mid-Range byte-oriented file register instructions ----

(defpic movwf "00 0000 001 f:7"
  (:asm f)
  (:doc "Move W to f")
  (pic-write-file cpu f (pic-w cpu)))

(defpic clrw "00 0000 010 0000000"
  (:asm)
  (:doc "Clear W")
  (setf (pic-w cpu) 0)
  (pic-set-z cpu 0))

(defpic clrf "00 0000 011 f:7"
  (:asm f)
  (:doc "Clear f")
  (pic-write-file cpu f 0)
  (pic-set-z cpu 0))

(defpic subwf "00 0000 10 d:1 f:7"
  (:asm f d)
  (:doc "Subtract W from f (C=1 if no borrow)")
  (let* ((a (pic-read-file cpu f))
         (w (pic-w cpu))
         (c (if (>= a w) 1 0))
         (dc (if (>= (logand a #xF) (logand w #xF)) 1 0))
         (r (logand (+ a (logxor #xFF w) 1) #xFF)))
    (declare (type (unsigned-byte 8) a w c dc r))
    (pic-set-cdcz cpu c dc r)
    (pic-store-result cpu f d r)))

(defpic decf "00 0000 11 d:1 f:7"
  (:asm f d)
  (:doc "Decrement f")
  (let* ((a (pic-read-file cpu f))
         (r (logand (+ a #xFF) #xFF)))
    (declare (type (unsigned-byte 8) a r))
    (pic-set-z cpu r)
    (pic-store-result cpu f d r)))

(defpic iorwf "00 0001 00 d:1 f:7"
  (:asm f d)
  (:doc "Inclusive OR W with f")
  (let ((r (logior (pic-read-file cpu f) (pic-w cpu))))
    (declare (type (unsigned-byte 8) r))
    (pic-set-z cpu r)
    (pic-store-result cpu f d r)))

(defpic andwf "00 0001 01 d:1 f:7"
  (:asm f d)
  (:doc "AND W with f")
  (let ((r (logand (pic-read-file cpu f) (pic-w cpu))))
    (declare (type (unsigned-byte 8) r))
    (pic-set-z cpu r)
    (pic-store-result cpu f d r)))

(defpic xorwf "00 0001 10 d:1 f:7"
  (:asm f d)
  (:doc "Exclusive OR W with f")
  (let ((r (logxor (pic-read-file cpu f) (pic-w cpu))))
    (declare (type (unsigned-byte 8) r))
    (pic-set-z cpu r)
    (pic-store-result cpu f d r)))

(defpic addwf "00 0001 11 d:1 f:7"
  (:asm f d)
  (:doc "Add W and f")
  (let* ((a (pic-read-file cpu f))
         (w (pic-w cpu))
         (sum (+ a w))
         (c (if (>= sum #x100) 1 0))
         (dc (if (>= (+ (logand a #xF) (logand w #xF)) #x10) 1 0))
         (r (logand sum #xFF)))
    (declare (type (unsigned-byte 8) a w c dc r) (type (unsigned-byte 16) sum))
    (pic-set-cdcz cpu c dc r)
    (pic-store-result cpu f d r)))

(defpic movf "00 0010 00 d:1 f:7"
  (:asm f d)
  (:doc "Move f")
  (let ((r (pic-read-file cpu f)))
    (declare (type (unsigned-byte 8) r))
    (pic-set-z cpu r)
    (pic-store-result cpu f d r)))

(defpic comf "00 0010 01 d:1 f:7"
  (:asm f d)
  (:doc "Complement f")
  (let ((r (logxor (pic-read-file cpu f) #xFF)))
    (declare (type (unsigned-byte 8) r))
    (pic-set-z cpu r)
    (pic-store-result cpu f d r)))

(defpic incf "00 0010 10 d:1 f:7"
  (:asm f d)
  (:doc "Increment f")
  (let ((r (logand (1+ (pic-read-file cpu f)) #xFF)))
    (declare (type (unsigned-byte 8) r))
    (pic-set-z cpu r)
    (pic-store-result cpu f d r)))

(defpic decfsz "00 0010 11 d:1 f:7"
  (:asm f d)
  (:doc "Decrement f, Skip if 0")
  (let ((r (logand (+ (pic-read-file cpu f) #xFF) #xFF)))
    (declare (type (unsigned-byte 8) r))
    (pic-store-result cpu f d r)
    (when (= r 0) (setf (pic-skip cpu) 1))))

(defpic rrf "00 0011 00 d:1 f:7"
  (:asm f d)
  (:doc "Rotate Right f through Carry")
  (let* ((a (pic-read-file cpu f))
         (cin (logand (pic-status cpu) #x01))
         (cout (logand a #x01))
         (r (logior (ash a -1) (ash cin 7))))
    (declare (type (unsigned-byte 8) a cin cout r))
    (pic-set-c cpu cout)
    (pic-store-result cpu f d r)))

(defpic rlf "00 0011 01 d:1 f:7"
  (:asm f d)
  (:doc "Rotate Left f through Carry")
  (let* ((a (pic-read-file cpu f))
         (cin (logand (pic-status cpu) #x01))
         (cout (if (/= (logand a #x80) 0) 1 0))
         (r (logand (logior (ash a 1) cin) #xFF)))
    (declare (type (unsigned-byte 8) a cin cout r))
    (pic-set-c cpu cout)
    (pic-store-result cpu f d r)))

(defpic swapf "00 0011 10 d:1 f:7"
  (:asm f d)
  (:doc "Swap Nibbles in f")
  (let* ((a (pic-read-file cpu f))
         (r (logior (ash (logand a #x0F) 4) (ash a -4))))
    (declare (type (unsigned-byte 8) a r))
    (pic-store-result cpu f d r)))

(defpic incfsz "00 0011 11 d:1 f:7"
  (:asm f d)
  (:doc "Increment f, Skip if 0")
  (let ((r (logand (1+ (pic-read-file cpu f)) #xFF)))
    (declare (type (unsigned-byte 8) r))
    (pic-store-result cpu f d r)
    (when (= r 0) (setf (pic-skip cpu) 1))))

;;; ---- Mid-Range literal instructions ----

(defpic movlw "00 1100 00 k:8"
  (:asm k)
  (:doc "Move Literal to W")
  (setf (pic-w cpu) k))

(defpic iorlw "00 1110 00 k:8"
  (:asm k)
  (:doc "Inclusive OR Literal with W")
  (let ((r (logior (pic-w cpu) k)))
    (declare (type (unsigned-byte 8) r))
    (pic-set-z cpu r)
    (setf (pic-w cpu) r)))

(defpic andlw "00 1110 01 k:8"
  (:asm k)
  (:doc "AND Literal with W")
  (let ((r (logand (pic-w cpu) k)))
    (declare (type (unsigned-byte 8) r))
    (pic-set-z cpu r)
    (setf (pic-w cpu) r)))

(defpic xorlw "00 1110 10 k:8"
  (:asm k)
  (:doc "Exclusive OR Literal with W")
  (let ((r (logxor (pic-w cpu) k)))
    (declare (type (unsigned-byte 8) r))
    (pic-set-z cpu r)
    (setf (pic-w cpu) r)))

(defpic sublw "00 1111 00 k:8"
  (:asm k)
  (:doc "Subtract W from Literal (C=1 if no borrow)")
  (let* ((w (pic-w cpu))
         (c (if (>= k w) 1 0))
         (dc (if (>= (logand k #xF) (logand w #xF)) 1 0))
         (r (logand (+ k (logxor #xFF w) 1) #xFF)))
    (declare (type (unsigned-byte 8) w c dc r))
    (pic-set-cdcz cpu c dc r)
    (setf (pic-w cpu) r)))

(defpic addlw "00 1111 10 k:8"
  (:asm k)
  (:doc "Add Literal and W")
  (let* ((w (pic-w cpu))
         (sum (+ k w))
         (c (if (>= sum #x100) 1 0))
         (dc (if (>= (+ (logand k #xF) (logand w #xF)) #x10) 1 0))
         (r (logand sum #xFF)))
    (declare (type (unsigned-byte 8) w c dc r) (type (unsigned-byte 16) sum))
    (pic-set-cdcz cpu c dc r)
    (setf (pic-w cpu) r)))

;;; ---- Enhanced Mid-Range shifts and carry arithmetic ----

(defpic lslf "00 1101 01 d:1 f:7"
  (:asm f d)
  (:doc "Logical Shift Left f")
  (let* ((a (pic-read-file cpu f))
         (c (if (/= (logand a #x80) 0) 1 0))
         (r (logand (ash a 1) #xFF)))
    (declare (type (unsigned-byte 8) a c r))
    (pic-set-cz cpu c r)
    (pic-store-result cpu f d r)))

(defpic lsrf "00 1101 10 d:1 f:7"
  (:asm f d)
  (:doc "Logical Shift Right f")
  (let* ((a (pic-read-file cpu f))
         (c (logand a #x01))
         (r (ash a -1)))
    (declare (type (unsigned-byte 8) a c r))
    (pic-set-cz cpu c r)
    (pic-store-result cpu f d r)))

(defpic asrf "00 1101 11 d:1 f:7"
  (:asm f d)
  (:doc "Arithmetic Shift Right f")
  (let* ((a (pic-read-file cpu f))
         (c (logand a #x01))
         (r (logior (logand a #x80) (ash a -1))))
    (declare (type (unsigned-byte 8) a c r))
    (pic-set-cz cpu c r)
    (pic-store-result cpu f d r)))

(defpic subwfb "00 1110 11 d:1 f:7"
  (:asm f d)
  (:doc "Subtract W and Borrow (!C) from f")
  (let* ((a (pic-read-file cpu f))
         (w (pic-w cpu))
         (borrow (if (= (logand (pic-status cpu) #x01) 0) 1 0))
         (sub-tot (+ w borrow))
         (c (if (>= a sub-tot) 1 0))
         (dc (if (>= (logand a #xF) (+ (logand w #xF) borrow)) 1 0))
         (r (logand (- (+ a #x100) sub-tot) #xFF)))
    (declare (type (unsigned-byte 8) a w borrow c dc r) (type (unsigned-byte 16) sub-tot))
    (pic-set-cdcz cpu c dc r)
    (pic-store-result cpu f d r)))

(defpic addwfc "00 1111 01 d:1 f:7"
  (:asm f d)
  (:doc "Add W and Carry (C) to f")
  (let* ((a (pic-read-file cpu f))
         (w (pic-w cpu))
         (cin (logand (pic-status cpu) #x01))
         (sum (+ a w cin))
         (c (if (>= sum #x100) 1 0))
         (dc (if (>= (+ (logand a #xF) (logand w #xF) cin) #x10) 1 0))
         (r (logand sum #xFF)))
    (declare (type (unsigned-byte 8) a w cin c dc r) (type (unsigned-byte 16) sum))
    (pic-set-cdcz cpu c dc r)
    (pic-store-result cpu f d r)))
