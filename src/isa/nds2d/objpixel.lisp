;;;; objpixel.lisp - a pixel of one object of the DS's 2D engines, or the GBA's, as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What obj.lisp does at a pixel (its header names the sources and says what the priorities do), as rules. A program
;;;; is for one object on one line: where the dot lies in the object (ACROSS), where that is in its cells (FLAT, or TURN
;;;; by its matrix), its TEXEL, and the MERGE with what the line's earlier objects left (CUR-...), which the caller takes
;;;; over the object's pixels and puts back. COLOUR has bit 16 set for a dot that shows, bit 17 for one outside the
;;;; object's texels, which counts for nothing.
;;;;
;;;; The memories: the objects' VRAM in halfwords, their 256 standard colours, and the DS's 4096 extended ones.

(in-package :isa.nds2d)

(defstruct (p2o (:conc-name p2o-))
  (ovram (make-array 131072 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (131072)))
  (opal (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (256)))
  (oext (make-array 4096 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (4096)))
  ;; the object's
  (a2 0 :type u32) (w 0 :type u32) (h 0 :type u32) (bw 0 :type u32) (bh 0 :type u32) (sx 0 :type u32) (dy 0 :type u32)
  (flip 0 :type u32) (mode 0 :type u32) (prio 0 :type u32) (mosaic 0 :type u32) (mw 0 :type u32) (cnt 0 :type u32)
  (pa 0 :type u32) (pb 0 :type u32) (pc 0 :type u32) (pd 0 :type u32)
  ;; the pixel's
  (px 0 :type u32) (k 0 :type u32) (dx 0 :type u32) (tx 0 :type u32) (ty 0 :type u32) (colour 0 :type u32)
  (cur-col 0 :type u32) (cur-prio 0 :type u32) (cur-kind 0 :type u32) (cur-alpha 0 :type u32) (cur-win 0 :type u32)
  (program (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (8)))
  (steps 0 :type u32))

(defregs p2o
  (ovram :count 131072 :width 16) (opal :count 256 :width 16) (oext :count 4096 :width 16)
  (a2 :width 16 :storage 32 :doc "the object's third attribute: tile, priority, palette")
  (w :width 7 :storage 32) (h :width 7 :storage 32) (bw :width 8 :storage 32 :doc "twice W for a double-size turned one")
  (bh :width 8 :storage 32) (sx :width 9 :storage 32 :doc "its left edge, signed") (dy :width 8 :storage 32 :doc "the line in its bounds")
  (flip :width 2 :storage 32 :doc "bit 0 across, bit 1 down; none for a turned one")
  (mode :width 2 :storage 32 :doc "1 semi-transparent, 2 the object window, 3 a bitmap")
  (prio :width 2 :storage 32) (mosaic :width 1 :storage 32) (mw :width 4 :storage 32 :doc "the mosaic block's width less one")
  (cnt :width 32 :storage 32 :doc "DISPCNT")
  (pa :width 16 :storage 32 :doc "the matrix, signed") (pb :width 16 :storage 32) (pc :width 16 :storage 32) (pd :width 16 :storage 32)
  (px :width 8 :storage 32 :doc "the screen's dot") (k :width 8 :storage 32 :doc "and its place from SX")
  (dx :width 9 :storage 32 :doc "K, or the mosaic block's, signed")
  (tx :width 8 :storage 32) (ty :width 8 :storage 32)
  (colour :width 18 :storage 32)
  (cur-col :width 16 :storage 32) (cur-prio :width 3 :storage 32) (cur-kind :width 2 :storage 32)
  (cur-alpha :width 5 :storage 32) (cur-win :width 1 :storage 32))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *p2o-stages* '(across flat turn cells-4 cells-4-agb cells-8 cells-8-agb cells-8x bitmap-1d bitmap-256
                               bitmap-128 merge merge-agb window window-agb)
    "an object pixel's stages; a stage's place is its number")
  (defun p2o-stage (name)
    (or (position name *p2o-stages*) (error "no object pixel stage ~S" name))))

(defisa p2o :width 8 :state p2o :doc "the rules of an object's pixel: a stage alone")

(defmacro defp2o (name doc &body body)
  `(definsn p2o ,name ,(format nil "~8,'0B" (p2o-stage name)) (:doc ,doc) ,@body))

(defp2o across "the dot's place in the object's bounds; outside them, under the mosaic, nothing"
  (let* ((m (+ (reg mw) 1)) (dx (if (= (reg mosaic) 1) (- (* m (floor (reg px) m)) (sext 9 (reg sx))) (reg k))))
    (set-reg dx (wrap 9 dx))
    (set-reg colour (if (and (>= dx 0) (< dx (reg bw))) 0 #x20000))))
(defp2o flat "not turned: the flips"
  (progn (set-reg tx (if (logbitp 0 (reg flip)) (wrap 8 (- (reg w) 1 (sext 9 (reg dx)))) (wrap 8 (sext 9 (reg dx)))))
         (set-reg ty (if (logbitp 1 (reg flip)) (wrap 8 (- (reg h) 1 (reg dy))) (reg dy)))))
(defp2o turn "turned: the dot through the matrix, around the centre; outside the texels it counts for nothing"
  (let* ((cx (- (sext 9 (reg dx)) (ash (reg bw) -1))) (cy (- (reg dy) (ash (reg bh) -1)))
         (x (ash (+ (* cx (sext 16 (reg pa))) (* cy (sext 16 (reg pb))) (ash (reg w) 7)) -8))
         (y (ash (+ (* cx (sext 16 (reg pc))) (* cy (sext 16 (reg pd))) (ash (reg h) 7)) -8))
         (in (and (>= x 0) (>= y 0) (< x (reg w)) (< y (reg h)))))
    (set-reg tx (wrap 8 x)) (set-reg ty (wrap 8 y))
    (set-reg colour (if in (reg colour) #x20000))))

(defmacro obyte (place)
  "the byte at PLACE of the objects' VRAM"
  `(let* ((b ,place) (h (logand (ash b -1) #x1FFFF))) (logand (ash (reg ovram h) (- (* 8 (logand b 1)))) 255)))
(defmacro keep-outside (form)
  "COLOUR is FORM, where the dot counts"
  `(set-reg colour (if (logbitp 17 (reg colour)) (reg colour) ,form)))

;; the cells: a tile of 8 x 8 dots; the mapping of one row of tiles after another (1D) or 32 by 32 (2D)
(defmacro tile-base (d1 shift)
  `(if (= ,d1 1) (ash (logand (reg a2) #x3FF) (+ 5 ,shift)) (ash (logand (reg a2) #x3FF) 5)))
(defmacro cells-16 (d1 shift bitmap-mode)
  "16 colours, 4 bits a dot; none where BITMAP-MODE keeps the tiles"
  `(let* ((d ,d1)
          (at (+ (tile-base d ,shift) (* (ash (reg ty) -3) (if (= d 1) (ash (reg w) 2) #x400)) (* (logand (reg ty) 7) 4)
                 (* (ash (reg tx) -3) 32) (ash (logand (reg tx) 7) -1)))
          (i (logand (ash (obyte at) (- (* 4 (logand (reg tx) 1)))) 15)))
     (keep-outside (if (or ,bitmap-mode (= i 0)) 0 (logior #x10000 (reg opal (+ (* (ash (reg a2) -12) 16) i)))))))
(defmacro cells-256 (d1 shift place-keeps bitmap-mode colour)
  "256 colours, a byte a dot; PLACE-KEEPS the address's bits, COLOUR of the index I"
  `(let* ((d ,d1)
          (at (+ (logand (tile-base d ,shift) ,place-keeps)
                 (* (ash (reg ty) -3) (if (= d 1) (ash (reg w) 3) #x400)) (* (logand (reg ty) 7) 8)
                 (* (ash (reg tx) -3) 64) (logand (reg tx) 7)))
          (i (obyte at)))
     (keep-outside (if (or ,bitmap-mode (= i 0)) 0 (logior #x10000 ,colour)))))
(defp2o cells-4 "the DS's tiles of 16 colours"
  (cells-16 (bit-field (reg cnt) 4 1) (bit-field (reg cnt) 20 2) nil))
(defp2o cells-4-agb "the GBA's"
  (cells-16 (bit-field (reg cnt) 6 1) 0 (and (>= (logand (reg cnt) 7) 3) (< (logand (reg a2) #x3FF) 512))))
(defp2o cells-8 "the DS's tiles of 256 colours, by the standard palette"
  (cells-256 (bit-field (reg cnt) 4 1) (bit-field (reg cnt) 20 2) -1 nil (reg opal i)))
(defp2o cells-8-agb "the GBA's: in the 2D mapping it ignores bit 0 of the tile's number"
  (cells-256 (bit-field (reg cnt) 6 1) 0 (if (= (bit-field (reg cnt) 6 1) 0) (lognot 32) -1)
             (and (>= (logand (reg cnt) 7) 3) (< (logand (reg a2) #x3FF) 512)) (reg opal i)))
(defp2o cells-8x "the DS's tiles of 256 colours, by the extended palette that the object names"
  (cells-256 (bit-field (reg cnt) 4 1) (bit-field (reg cnt) 20 2) -1 nil (reg oext (+ (* (ash (reg a2) -12) 256) i))))

(defmacro bitmap (address)
  "a bitmap object's dot at ADDRESS, shown with its bit 15"
  `(let ((c (reg ovram (logand (ash ,address -1) #x1FFFF))))
     (keep-outside (if (logbitp 15 c) (logior #x10000 c) 0))))
(defp2o bitmap-1d "a bitmap object, one row after another"
  (bitmap (+ (ash (logand (reg a2) #x3FF) (+ 7 (bit-field (reg cnt) 22 1))) (* (+ (* (reg ty) (reg w)) (reg tx)) 2))))
(defp2o bitmap-256 "in a sheet 256 dots wide"
  (bitmap (+ (ash (logand (reg a2) #x1F) 4) (ash (logand (reg a2) #x3E0) 7) (* (+ (* (reg ty) 256) (reg tx)) 2))))
(defp2o bitmap-128 "128 wide"
  (bitmap (+ (ash (logand (reg a2) #x0F) 4) (ash (logand (reg a2) #x3F0) 7) (* (+ (* (reg ty) 128) (reg tx)) 2))))

(defmacro merged (bump)
  "a dot that shows takes the place of what was there where the object's priority is better; BUMP: a transparent one
   gives its priority to a taken place"
  `(let* ((c (reg colour)) (p (reg prio)) (old (reg cur-prio)) (better (< p old))
          (shows (and better (logbitp 16 c)))
          (bumps (and ,bump better (= c 0) (< old 4))))
     (set-reg cur-col (if shows (logand c #xFFFF) (reg cur-col)))
     (set-reg cur-prio (if (or shows bumps) p old))
     (set-reg cur-kind (if shows (cond ((= (reg mode) 3) 2) ((= (reg mode) 1) 1) (t 0)) (reg cur-kind)))
     (set-reg cur-alpha (if shows (+ (ash (reg a2) -12) 1) (reg cur-alpha)))))
(defp2o merge "the DS's" (merged nil))
(defp2o merge-agb "the GBA's" (merged t))
(defp2o window "the object window: where the object shows, whatever its priority"
  (set-reg cur-win (if (logbitp 16 (reg colour)) 1 (reg cur-win))))
(defp2o window-agb "the GBA's: its transparent dots give their priority too"
  (let ((p (reg prio)) (old (reg cur-prio)))
    (set-reg cur-win (if (logbitp 16 (reg colour)) 1 (reg cur-win)))
    (set-reg cur-prio (if (and (= (reg colour) 0) (< p old) (< old 4)) p old))))

(defun p2o-illegal (cpu insn)
  (declare (type p2o cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "nds2d: no instruction of an object's pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor p2o-step p2o :illegal p2o-illegal)

(defconstant +p2o-unit-pal+ 16)
(defconstant +p2o-unit-ext+ 17)

(defun p2o-sync (p e changed)
  "the objects' memories as the board maps them for engine E, those that CHANGED names: a bit for each 16 KiB of their
   VRAM from 0, then +P2O-UNIT-PAL+ and +P2O-UNIT-EXT+"
  (declare (type p2o p) (type e2d e) (type u64 changed))
  (dotimes (u 16)
    (when (logbitp u changed)
      (let ((from (* u 8192)))
        (declare (type u32 from))
        (dotimes (i 8192) (setf (aref (p2o-ovram p) (+ from i)) (e2d-vram e 16 +sp-obj+ (* 2 (+ from i))))))))
  (when (logbitp +p2o-unit-pal+ changed)
    (dotimes (i 256) (setf (aref (p2o-opal p) i) (e2d-pal e 16 (+ (* (e2d-id e) #x400) #x200 (* 2 i))))))
  (when (and (= (e2d-agb e) 0) (logbitp +p2o-unit-ext+ changed))
    (dotimes (i 4096) (setf (aref (p2o-oext p) i) (e2d-vram e 16 +sp-objext+ (* 2 i)))))
  nil)

(defun p2o-bind (p e)
  "all of engine E's object memories"
  (declare (type p2o p) (type e2d e))
  (p2o-sync p e (- (ash 1 18) 1)))

(defmacro p2o-emit (stage)
  `(setf (aref (p2o-program p) (p2o-steps p)) ,(p2o-stage stage) (p2o-steps p) (+ (p2o-steps p) 1)))
