;;;; line.lisp - a DS 2D engine's line: the backgrounds, windows, colour effects, display modes, master brightness.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; E2D-LINE makes the line LINE (0-191) of what the engine shows, in
;;;; e2d-out (6 bits a channel, #x00BBGGRR), with the registers as they are
;;;; now. The rules are [GBATEK]'s "DS Video" sections *(unverified)* as
;;;; [SCARLETNX-NDSGPU]'s compose.comp has them (from melonDS's
;;;; GPU2D_Soft.cpp and GPU_ColorOp.h): the BG modes, the text, affine,
;;;; extended (map, 256-colour and direct bitmaps) and large backgrounds,
;;;; the 3D picture as engine A's BG0, priorities, the windows, the blends
;;;; of semi-transparent objects, bitmap objects and 3D pixels, BLDCNT's
;;;; effects, mosaic, the display modes (off, graphics, VRAM, main memory)
;;;; and the master brightness. The composition of the backgrounds, windows and effects is pixel.lisp's.
;;;;
;;;; The GBA's display is this engine's ancestor (E2D-AGB, AGB-OR):
;;;; 240 dots a line, BG modes 0-5 (3-5 BG2 a bitmap through its affine
;;;; transform, BG-AGB-BITMAP), its colour effects at 5 bits, none of the DS's
;;;; additions (the extended palettes, the 3D BG0, the display modes, the
;;;; capture, the master brightness).
;;;;
;;;; Not described: the vertical window's state machine (the window is the
;;;; lines Y1 <= y < Y2, wrapping, compared each line); the VRAM display
;;;; mode's and the capture's timing within the line, but for their order: a
;;;; line is shown, then captured, so a bank both shows what it held.

(in-package :isa.nds2d)

;; The GBA's display (E2D-AGB, AGB-OR) works at 5 bits a channel: its colour effects take
;; no rounding and saturate at 31 ([NBA] Sources/HW/PPU/Merge.cc); the line goes out at 6 bits (each
;; channel doubled), as the DS's does. Its forced blank is white too.
;; The smallest helpers of a pixel are macros: with each line's function there twice, a C compiler leaves them as calls
(defmacro rgb6 (c)
  "a 15-bit colour at the DS's 6 bits a channel (#x00BBGGRR), green's low bit the colour's bit 15"
  `(let ((c15 ,c))
     (declare (type u32 c15))
     (logior (ash (logand c15 #x1F) 1) (ash (logior (logand (ash c15 -4) #x3E) (bit-at c15 15)) 8)
             (ash (logand (ash c15 -9) #x3E) 16))))
(defmacro rgb6-agb (c)
  "a 15-bit colour at the GBA's 5 bits a channel"
  `(let ((c15 ,c))
     (declare (type u32 c15))
     (logior (logand c15 #x1F) (ash (logand (ash c15 -5) #x1F) 8) (ash (logand (ash c15 -10) #x1F) 16))))
(eval-when (:compile-toplevel :load-toplevel :execute) (pushnew 'rgb6 *kind-names*))
(defun e2d-rgb6 (c) "RGB6 for who shows the DS's colours" (declare (type u32 c)) (rgb6 c))

(defmacro ch (c i) `(bit-field ,c (* 8 ,i) 8))

(defun-kinds brighter (a f rnd)
  (declare (type u32 a f rnd))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (i 3)
      (setq r (logior r (ash (+ (ch a i) (ash (+ (* (- (ch-max) (ch a i)) f) rnd) -4)) (* 8 i)))))
    r))

(defun-kinds darker (a f rnd)
  (declare (type u32 a f rnd))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (i 3)
      (setq r (logior r (ash (- (ch a i) (ash (+ (* (ch a i) f) rnd) -4)) (* 8 i)))))
    r))

;;; ---- the 3D picture's line ----
;;; A line is composed by the board's E2D-COMPOSE, which draws by the rules of a pixel (pixel.lisp) over its own copy
;;; of the engine's memories (P2-COMPOSE, lines.lisp): each board defines it once. *BGL*'s first 256 entries are engine
;;; A's 3D pixels of the line (their alpha in byte 3, not 0; 0 where there is none), and no part of an engine's state.

(declaim (type (simple-array (unsigned-byte 32) (1024)) *bgl*))
(defvar *bgl* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))

(defmacro bgl (bg x) `(aref *bgl* (+ (* ,bg 256) ,x)))

(defun-kinds bg-3d-line (e py)
  "engine A's BG0 as the 3D picture's line PY, moved by BG0's horizontal scroll"
  (declare (type e2d e) (type u32 py))
  (let ((hofs (sext 9 (logand (reg16 e #x10) #x1FF))))
    (declare (type s32 hofs))
    (dotimes (px (e2d-width))
      (let ((x (+ px hofs)))
        (declare (type s32 x))
        (setf (bgl 0 px)
              (if (and (>= x 0) (< x 256))
                  (let ((c (e2d-3d e x py))) (declare (type u32 c)) (if (= (ash c -24) 0) 0 c))
                  0))))
    nil))

(defun-kinds make-line (e line)
  "the engine's line LINE (0-191) into e2d-out; engine A's capture of it; the affine points moved on"
  (declare (type e2d e) (type u32 line))
  (let* ((cnt (e2d-dispcnt e)) (display (agb-or 1 (logand (ash cnt -16) (if (= (e2d-id e) 0) 3 1))))
         (capturing (e2d-capturing e)) (mos (reg16 e #x4C)) (mb (reg16 e #x6C))
         (f (min 16 (bit-field mb 0 5))) (bm (bit-field mb 14 2)) (c 0))
    (declare (type u32 cnt display capturing mos mb f bm c))
    ;; the mosaic's block starts at lines that are a multiple of its height
    (when (= (mod line (+ 1 (bit-field mos 4 4))) 0)
      (dotimes (k 2)
        (setf (aref (e2d-mref-x e) k) (aref (e2d-ref-x e) k) (aref (e2d-mref-y e) k) (aref (e2d-ref-y e) k))))
    (when (and (= (e2d-on e) 1) (or (= display 1) (= capturing 1)))
      (e2d-draw-objects e line)
      (e2d-compose e line))
    (dotimes (x (e2d-width))
      (setq c (cond ((= (e2d-on e) 0) (if (= (e2d-id e) 0) 0 #x3F3F3F))
                    ((= display 0) #x3F3F3F)
                    ((= display 1) (aref (e2d-shown e) x))
                    ((= display 2) (rgb6 (e2d-vram e 16 +sp-lcdc+ (+ (* (bit-field cnt 18 2) #x20000) (* 2 (+ (* line 256) x))))))
                    (t (rgb6 (aref (e2d-mmem e) (+ (* line 256) x))))))
      ;; the master brightness: toward white (1) or black (2); the GBA's line out at 6 bits a channel
      (setf (aref (e2d-out e) x)
            (agb-or (wrap 32 (ash c 1)) (cond ((= bm 1) (brighter c f 0)) ((= bm 2) (darker c f 0)) (t c)))))
    ;; the capture after the line is shown: display mode 2 reads a bank the capture may be writing, and shows
    ;; what it held (the last frame's capture), as games that draw 3D on both screens need
    (agb-or nil (when (and (= (e2d-on e) 1) (= capturing 1)) (e2d-capture-line e line)))
    ;; BG2's and BG3's points move by PB and PD
    (dotimes (k 2)
      (let ((at (+ #x20 (* 16 k))))
        (setf (aref (e2d-ref-x e) k) (sext 32 (wrap 32 (+ (aref (e2d-ref-x e) k) (sext 16 (reg16 e (+ at 2))))))
              (aref (e2d-ref-y e) k) (sext 32 (wrap 32 (+ (aref (e2d-ref-y e) k) (sext 16 (reg16 e (+ at 6)))))))))
    (setf (e2d-lines e) (+ (e2d-lines e) 1)))
  nil)

(defun e2d-line (e line)
  "the engine's line LINE made (MAKE-LINE), as the DS's engines do or as the GBA's display"
  (declare (type e2d e) (type u32 line))
  (kind-case e (make-line-agb e line) (make-line e line))
  nil)
