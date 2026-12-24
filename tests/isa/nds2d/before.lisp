;;;; before.lisp - the composition of a 2D engine's line and its objects as they were written by hand (word for word
;;;; from src/isa/nds2d/line.lisp and obj.lisp), the other side of the judges and the hook of the tests that poke the memories without the
;;;; machine's marks. No machine loads it: a machine's E2D-COMPOSE is its own, over P2-COMPOSE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds2d)

(declaim (type (simple-array (unsigned-byte 8) (256)) *wmask*))
(defvar *wmask* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))

(defun-kinds mix (a b ea eb sh rnd)
  "each channel min((a * ea + b * eb + rnd) >> sh, 63)"
  (declare (type u32 a b ea eb sh rnd))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (i 3)
      (setq r (logior r (ash (min (ch-max) (ash (+ (* (ch a i) ea) (* (ch b i) eb) rnd) (- sh))) (* 8 i)))))
    r))

(defmacro bg-pal (e index) `(logior #x10000 (e2d-pal ,e 16 (+ (* (e2d-id ,e) #x400) (* ,index 2)))))
(defmacro bg8 (e at) `(e2d-vram ,e 8 +sp-bg+ ,at))
(defmacro bg16 (e at) `(e2d-vram ,e 16 +sp-bg+ (logand ,at (lognot 1))))

(defun-kinds bg-tiles (e cnt)
  "a background's tiles' base (engine A adds DISPCNT bits 24-26 x 64 KiB; the GBA's BGxCNT has 2 bits)"
  (declare (type e2d e) (type u32 cnt))
  (agb-or (ash (bit-field cnt 2 2) 14)
          (+ (ash (bit-field cnt 2 4) 14) (if (= (e2d-id e) 0) (ash (bit-field (e2d-dispcnt e) 24 3) 16) 0))))

(defun-kinds bg-map (e cnt)
  "a background's map's base (engine A adds DISPCNT bits 27-29 x 64 KiB)"
  (declare (type e2d e) (type u32 cnt))
  (agb-or (ash (bit-field cnt 8 5) 11)
          (+ (ash (bit-field cnt 8 5) 11) (if (= (e2d-id e) 0) (ash (bit-field (e2d-dispcnt e) 27 3) 16) 0))))

(defun-kinds bg-tiles16-line (e bg tiles map wide hofs yo)
  "a text background's line of 16-colour tiles without mosaic, a tile's row at a time: TILES the tiles' base, MAP the
   map's row's, WIDE 1 a map of 64 columns, HOFS and YO the first pixel's place in it"
  (declare (type e2d e) (type u32 bg tiles map wide hofs yo))
  (let ((px 0) (xo (logand hofs #x1FF)))
    (declare (type u32 px xo))
    (loop while (< px (e2d-width))
          do (let* ((entry (bg16 e (+ map (ash (logand xo #xF8) -2) (if (= wide 1) (ash (logand xo #x100) 3) 0))))
                    (at (+ tiles (* (logand entry #x3FF) 32)
                           (* 4 (if (= (bit-at entry 11) 1) (- 7 (logand yo 7)) (logand yo 7)))))
                    (row (logior (bg16 e at) (ash (bg16 e (+ at 2)) 16))) (flip (if (= (bit-at entry 10) 1) 7 0))
                    (colours (* (ash entry -12) 16)) (tx (logand xo 7)) (n (min (- 8 tx) (- (e2d-width) px))))
               (declare (type u32 entry at row flip colours tx n))
               (dotimes (i n)
                 (let ((index (logand (ash row (- (* 4 (logxor (logand (+ tx i) 7) flip)))) 15)))
                   (declare (type u32 index))
                   (setf (bgl bg (logand (+ px i) #xFF)) (if (= index 0) 0 (bg-pal e (+ colours index))))))
               (setq px (+ px n) xo (logand (+ xo n) #x1FF)))))
  nil)

(defun-kinds bg-text-line (e bg py)
  "a text background's line PY: its map's entry read once a tile"
  (declare (type e2d e) (type u32 bg py))
  (let* ((cnt (bgcnt e bg)) (mos (reg16 e #x4C)) (mosaic (bit-at cnt 6)) (mw (+ 1 (bit-field mos 0 4)))
         (y (if (= mosaic 1) (- py (mod py (+ 1 (bit-field mos 4 4)))) py))
         (hofs (reg16 e (+ #x10 (* 4 bg)))) (yo (logand (+ y (reg16 e (+ #x12 (* 4 bg)))) #x1FF))
         (tiles (bg-tiles e cnt)) (map (bg-map e cnt)) (wide (bit-at cnt 14))
         ;; the DS's extended palettes (DISPCNT bit 30) for 256 colours: BG0's and BG1's slot may be 2 and 3
         (ext (agb-or 0 (bit-at (e2d-dispcnt e) 30))) (slot (if (and (< bg 2) (= (bit-at cnt 13) 1)) (+ bg 2) bg))
         (tile #xFFFF) (entry 0))
    (declare (type u32 cnt mos mosaic mw y hofs yo tiles map wide ext slot tile entry))
    (if (= (bit-at cnt 15) 1)
        (progn (setq map (+ map (ash (logand yo #x1F8) 3)))
               (when (= wide 1) (setq map (+ map (ash (logand yo #x100) 3)))))
        (setq map (+ map (ash (logand yo #xF8) 3))))
    (when (and (= mosaic 0) (= (bit-at cnt 7) 0))
      (bg-tiles16-line e bg tiles map wide hofs yo)
      (return-from bg-text-line nil))
    (dotimes (px (e2d-width))
      (let* ((x (if (= mosaic 1) (- px (mod px mw)) px)) (xo (logand (+ x hofs) #x1FF)) (tx 0) (ty 0) (index 0))
        (declare (type u32 x xo tx ty index))
        (unless (= (ash xo -3) tile)
          (setq tile (ash xo -3)
                entry (bg16 e (+ map (ash (logand xo #xF8) -2) (if (= wide 1) (ash (logand xo #x100) 3) 0)))))
        (setq tx (if (= (bit-at entry 10) 1) (- 7 (logand xo 7)) (logand xo 7))
              ty (if (= (bit-at entry 11) 1) (- 7 (logand yo 7)) (logand yo 7)))
        (setf (bgl bg px)
              (if (= (bit-at cnt 7) 1)
                  (progn
                    (setq index (bg8 e (+ tiles (* (logand entry #x3FF) 64) (* ty 8) tx)))
                    (cond ((= index 0) 0)
                          ((= ext 1)
                           (logior #x10000 (e2d-vram e 16 +sp-bgext+ (+ (* slot #x2000) (* (ash entry -12) 512) (* index 2)))))
                          (t (bg-pal e index))))
                  (progn
                    (setq index (logand (ash (bg8 e (+ tiles (* (logand entry #x3FF) 32) (* ty 4) (ash tx -1)))
                                             (- (* 4 (logand tx 1))))
                                        15))
                    (if (= index 0) 0 (bg-pal e (+ (* (ash entry -12) 16) index))))))))
    nil))

(defun-kinds affine-texel (e bg cnt extended tiles map ext x y)
  "BG2's or BG3's pixel at its texel X Y: an affine map of 8-bit entries (EXTENDED 0), or the DS's extended
   background: a map of 16-bit entries, or a bitmap (BGxCNT bit 7) of 128 x 128, 256 x 256, 512 x 256 or
   512 x 512; TILES, MAP and EXT (DISPCNT bit 30) as the line has them"
  (declare (type e2d e) (type u32 bg cnt extended tiles map ext) (type s32 x y))
  (let ((size (bit-field cnt 14 2)))
    (declare (type u32 size))
    (if (and (= extended 1) (= (bit-at cnt 7) 1))
        (let ((w (cond ((= size 0) 128) ((= size 1) 256) (t 512)))
              (h (cond ((= size 0) 128) ((= size 3) 512) (t 256)))
              (base (ash (bit-field cnt 8 5) 14)) (c 0))
          (declare (type s32 w h) (type u32 base c))
          (if (= (bit-at cnt 13) 1)
              (setq x (logand x (- w 1)) y (logand y (- h 1)))
              (when (or (< x 0) (< y 0) (>= x w) (>= y h)) (return-from affine-texel 0)))
          (if (= (bit-at cnt 2) 1)
              (progn (setq c (bg16 e (+ base (* 2 (+ (* y w) x)))))
                     (if (= (bit-at c 15) 1) (logior #x10000 c) 0))
              (progn (setq c (bg8 e (+ base (* y w) x)))
                     (if (= c 0) 0 (bg-pal e c)))))
        (let ((side (ash 128 size)) (cell 0) (tx 0) (ty 0) (index 0) (entry 0))
          (declare (type s32 side) (type u32 cell tx ty index entry))
          (if (= (bit-at cnt 13) 1)
              (setq x (logand x (- side 1)) y (logand y (- side 1)))
              (when (or (< x 0) (< y 0) (>= x side) (>= y side)) (return-from affine-texel 0)))
          (setq cell (+ (ash (ash y -3) (+ 4 size)) (ash x -3)) tx (logand x 7) ty (logand y 7))
          (if (= extended 0)
              (setq index (bg8 e (+ tiles (* (bg8 e (+ map cell)) 64) (* ty 8) tx)))
              (progn
                (setq entry (bg16 e (+ map (* cell 2))))
                (when (= (bit-at entry 10) 1) (setq tx (- 7 tx)))
                (when (= (bit-at entry 11) 1) (setq ty (- 7 ty)))
                (setq index (bg8 e (+ tiles (* (logand entry #x3FF) 64) (* ty 8) tx)))))
          (cond ((= index 0) 0)
                ((and (= extended 1) (= ext 1))
                 (logior #x10000 (e2d-vram e 16 +sp-bgext+ (+ (* bg #x2000) (* (ash entry -12) 512) (* index 2)))))
                (t (bg-pal e index)))))))

(defun-kinds large-texel (e cnt x y)
  "mode 6's BG2 at its texel X Y: a 256-colour bitmap of 512 x 1024 or 1024 x 512"
  (declare (type e2d e) (type u32 cnt) (type s32 x y))
  (let ((w (if (= (bit-at cnt 14) 1) 1024 512)) (h (if (= (bit-at cnt 14) 1) 512 1024)) (c 0))
    (declare (type s32 w h) (type u32 c))
    (if (= (bit-at cnt 13) 1)
        (setq x (logand x (- w 1)) y (logand y (- h 1)))
        (when (or (< x 0) (< y 0) (>= x w) (>= y h)) (return-from large-texel 0)))
    (setq c (bg8 e (+ (* y w) x)))
    (if (= c 0) 0 (bg-pal e c))))

(defun-kinds agb-bitmap-texel (e mode frame x y)
  "the GBA's BG2 in its bitmap mode MODE at its texel X Y: mode 3 240 x 160 of 15-bit colours, mode 4 240 x 160
   of palette indices (0 transparent), mode 5 160 x 128 of 15-bit colours; FRAME (0 or A000h) the one DISPCNT
   bit 4 picks in modes 4 and 5; outside it, nothing ([NBA] Sources/HW/PPU/Background.cc)"
  (declare (type e2d e) (type u32 mode frame) (type s32 x y))
  (let ((w (if (= mode 5) 160 240)) (h (if (= mode 5) 128 160)))
    (declare (type s32 w h))
    (cond ((or (< x 0) (< y 0) (>= x w) (>= y h)) 0)
          ((= mode 4) (let ((c (bg8 e (+ frame (* y w) x)))) (declare (type u32 c)) (if (= c 0) 0 (bg-pal e c))))
          (t (logior #x10000 (logand (bg16 e (+ frame (* 2 (+ (* y w) x)))) #x7FFF))))))

(defun-kinds bg-rotated-line (e bg kind mode)
  "BG2's or BG3's line through its affine transform: each pixel's texel the internal reference point (the
   mosaic block's first line's, under mosaic) moved by PA and PC a dot; KIND 0 an affine map, 1 the DS's
   extended background, 2 mode 6's large bitmap, 3 the GBA's bitmap mode MODE"
  (declare (type e2d e) (type u32 bg kind mode))
  (let* ((k (- bg 2)) (cnt (bgcnt e bg)) (mosaic (bit-at cnt 6)) (mw (+ 1 (bit-field (reg16 e #x4C) 0 4)))
         (rx (if (= mosaic 1) (aref (e2d-mref-x e) k) (aref (e2d-ref-x e) k)))
         (ry (if (= mosaic 1) (aref (e2d-mref-y e) k) (aref (e2d-ref-y e) k)))
         (pa (sext 16 (reg16 e (+ #x20 (* 16 k))))) (pc (sext 16 (reg16 e (+ #x24 (* 16 k)))))
         (tiles (bg-tiles e cnt)) (map (bg-map e cnt)) (ext (bit-at (e2d-dispcnt e) 30))
         (frame (if (and (>= mode 4) (= (bit-at (e2d-dispcnt e) 4) 1)) #xA000 0)))
    (declare (type u32 k cnt mosaic mw tiles map ext frame) (type s32 rx ry pa pc))
    (dotimes (px (e2d-width))
      (let* ((col (if (= mosaic 1) (- px (mod px mw)) px))
             (x (ash (+ rx (* pa col)) -8)) (y (ash (+ ry (* pc col)) -8)))
        (declare (type u32 col) (type s32 x y))
        (setf (bgl bg px)
              (cond ((<= kind 1) (affine-texel e bg cnt kind tiles map ext x y))
                    ((= kind 2) (large-texel e cnt x y))
                    (t (agb-bitmap-texel e mode frame x y))))))
    nil))

(defun-kinds bg-line (e bg mode py)
  "background BG's line PY in BG mode MODE: the GBA's modes 0-5 (0 four text BGs, 1 two and BG2 affine, 2 BG2
   and BG3 affine, 3-5 BG2 a bitmap), or the DS's 0-6; nothing where the mode has no such background"
  (declare (type e2d e) (type u32 bg mode py))
  (agb-or
   (cond ((or (= mode 0) (and (= mode 1) (< bg 2))) (bg-text-line e bg py))
         ((or (and (= mode 1) (= bg 2)) (and (= mode 2) (>= bg 2))) (bg-rotated-line e bg 0 mode))
         ((and (>= mode 3) (<= mode 5) (= bg 2)) (bg-rotated-line e bg 3 mode))
         (t (dotimes (px (e2d-width)) (setf (bgl bg px) 0))))
   (cond ((= mode 6) (cond ((= bg 2) (bg-rotated-line e bg 2 mode))
                           ((= bg 0) (bg-text-line e bg py))
                           (t (dotimes (px (e2d-width)) (setf (bgl bg px) 0)))))
         ((= mode 7) (if (< bg 2) (bg-text-line e bg py) (dotimes (px (e2d-width)) (setf (bgl bg px) 0))))
         ((or (< bg 2) (and (= bg 2) (or (< mode 2) (= mode 3))) (and (= bg 3) (= mode 0))) (bg-text-line e bg py))
         ((= bg 3) (bg-rotated-line e bg (if (>= mode 3) 1 0) mode))
         (t (bg-rotated-line e bg (if (= mode 5) 1 0) mode))))
  nil)

;;; ---- windows ----

(defun-kinds in-span (v lo hi)
  (declare (type u32 v lo hi))
  (if (<= lo hi) (and (>= v lo) (< v hi)) (or (>= v lo) (< v hi))))

(defun-kinds window-line (e py)
  "the layers each pixel of line PY may show, into *WMASK*: bits 0-3 the backgrounds, 4 the objects, 5 the
   colour effects; window 0 over window 1 over the objects' window over the outside, everything without one"
  (declare (type e2d e) (type u32 py))
  (let ((cnt (e2d-dispcnt e)) (winin (reg16 e #x48)) (winout (reg16 e #x4A)))
    (declare (type u32 cnt winin winout))
    (if (= (bit-field cnt 13 3) 0)
        (dotimes (px (e2d-width)) (setf (aref *wmask* px) #x3F))
        (progn
          (dotimes (px (e2d-width))
            (setf (aref *wmask* px)
                  (if (and (= (bit-at cnt 15) 1) (= (aref (e2d-o-win e) px) 1)) (bit-field winout 8 6) (bit-field winout 0 6))))
          (dotimes (k 2)
            (let* ((w (- 1 k)) (hz (reg16 e (+ #x40 (* 2 w)))) (vt (reg16 e (+ #x44 (* 2 w)))))
              (declare (type u32 w hz vt))
              (when (and (= (bit-at cnt (+ 13 w)) 1) (in-span py (ash vt -8) (logand vt #xFF)))
                (dotimes (px (e2d-width))
                  (when (in-span px (ash hz -8) (logand hz #xFF))
                    (setf (aref *wmask* px) (bit-field winin (* 8 w) 6)))))))))
    nil))

;;; ---- the composition ----

(defun-kinds front-layers (e px mask order count)
  "the two front layers that show a pixel at PX: 0-3 a background, 4 the objects, 5 the backdrop (behind them
   all); the front one in bits 0-3, the one behind it in bits 4-7. ORDER holds the COUNT backgrounds DISPCNT
   shows, front to back (by priority, then by number), 4 bits each: the number, then the priority; the objects
   of a priority are in front of its backgrounds. MASK is the pixel's window mask"
  (declare (type e2d e) (type u32 px mask order count))
  (let ((first 5) (op (if (= (bit-at mask 4) 1) (aref (e2d-o-prio e) px) 4)) (rest order))
    (declare (type u3 first) (type u8 op) (type u32 rest))
    (dotimes (k count)
      (let ((n (bit-field rest 0 2)) (p (bit-field rest 2 2)))
        (when (<= op p)
          (when (< first 5) (return-from front-layers (logior first (ash 4 4))))
          (setq first 4 op 4))
        (when (and (= (bit-at mask n) 1) (/= (bgl n px) 0))
          (when (< first 5) (return-from front-layers (logior first (ash n 4))))
          (setq first n))
        (setq rest (ash rest -4))))
    (when (< op 4)
      (when (< first 5) (return-from front-layers (logior first (ash 4 4))))
      (setq first 4))
    (logior first (ash 5 4))))

(defun-kinds layer-rgb (e layer px three-d backdrop)
  "the colour (the engine's bits a channel) layer LAYER (as FRONT-LAYERS numbers them) shows at PX"
  (declare (type e2d e) (type u32 layer px three-d backdrop))
  (cond ((= layer 5) backdrop)
        ((= layer 4) (rgb6 (aref (e2d-o-col e) px)))
        ((and (= layer 0) (= three-d 1)) (logand (bgl 0 px) #xFFFFFF))
        (t (rgb6 (logand (bgl layer px) #xFFFF)))))

(defun-kinds front-layer-line (e order count three-d backdrop)
  "a line on which no window is on and no colour effect can show, into e2d-shown: painted from the back, the backdrop,
   then for each priority its backgrounds (ORDER and COUNT as FRONT-LAYERS takes them) and the objects over them"
  (declare (type e2d e) (type u32 order three-d backdrop) (type (integer 0 4) count))
  (let ((objects 4))
    (declare (type u8 objects))
    (dotimes (px (e2d-width)) (setf (aref (e2d-shown e) px) backdrop))
    ;; the frontmost priority an object of the line has, 4 with none on it
    (dotimes (px (e2d-width)) (setq objects (min objects (aref (e2d-o-prio e) px))))
    (dotimes (behind 4)
      (let ((p (- 3 behind)))
        (dotimes (k count)
          (let* ((layer (ash order (- (* 4 (- count 1 k))))) (n (bit-field layer 0 2)))
            (declare (type u32 layer n))
            (when (= (bit-field layer 2 2) p)
              (if (and (= n 0) (= three-d 1))
                  (dotimes (px (e2d-width))
                    (let ((c (bgl 0 px)))
                      (setf (aref (e2d-shown e) px) (if (= c 0) (aref (e2d-shown e) px) (logand c #xFFFFFF)))))
                  (dotimes (px (e2d-width))
                    (let ((c (bgl n px)))
                      (setf (aref (e2d-shown e) px)
                            (if (= c 0) (aref (e2d-shown e) px) (rgb6 (logand c #xFFFF))))))))))
        (when (<= objects p)
          (dotimes (px (e2d-width))
            (setf (aref (e2d-shown e) px)
                  (if (= (aref (e2d-o-prio e) px) p) (rgb6 (aref (e2d-o-col e) px)) (aref (e2d-shown e) px))))))))
  nil)

(defun-kinds compose-line (e py)
  "the engine's backgrounds and objects composed on line PY into e2d-shown (the engine's bits a channel): each
   shown background's line made, then at each pixel the two front layers through the windows and BLDCNT's
   colour effects, or the front one alone where neither can show (FRONT-LAYER-LINE)"
  (declare (type e2d e) (type u32 py))
  (let* ((cnt (e2d-dispcnt e)) (mode (logand cnt 7)) (bgs (bit-field cnt 8 4))
         (three-d (agb-or 0 (if (and (= (e2d-id e) 0) (= (bit-at cnt 3) 1)) 1 0)))
         (bld (reg16 e #x50)) (ab (reg16 e #x52))
         (eva (min 16 (bit-field ab 0 5))) (evb (min 16 (bit-field ab 8 5)))
         (evy (min 16 (bit-field (reg16 e #x54) 0 5)))
         (backdrop (rgb6 (e2d-pal e 16 (* (e2d-id e) #x400)))) (order 0) (count 0))
    (declare (type u32 cnt mode bgs three-d bld ab eva evb evy backdrop order) (type u3 count))
    (when (= (bit-at cnt 7) 1)
      ;; forced blank: white
      (dotimes (px (e2d-width)) (setf (aref (e2d-shown e) px) (agb-or #x1F1F1F #x3F3F3F)))
      (return-from compose-line nil))
    (dotimes (n 4)
      (when (= (bit-at bgs n) 1)
        (if (and (= n 0) (= three-d 1)) (bg-3d-line e py) (bg-line e n mode py))))
    (dotimes (p 4)
      (dotimes (n 4)
        (when (and (= (bit-at bgs n) 1) (= (logand (bgcnt e n) 3) p))
          (setq order (logior order (ash (logior n (ash p 2)) (* 4 count))) count (+ count 1)))))
    ;; no window; no second target, which each blend needs; and no brightness on a first target
    (when (and (= (bit-field cnt 13 3) 0) (= (bit-field bld 8 6) 0)
               (or (= (bit-at bld 7) 0) (= (bit-field bld 0 6) 0)))
      (front-layer-line e order count three-d backdrop)
      (return-from compose-line nil))
    (window-line e py)
    (dotimes (px (e2d-width))
      (let* ((mask (aref *wmask* px)) (front (front-layers e px mask order count))
             (top (bit-field front 0 3)) (bottom (bit-field front 4 3))
             (t-rgb (layer-rgb e top px three-d backdrop)) (b-rgb (layer-rgb e bottom px three-d backdrop))
             (t-layer (ash 1 top)) (b-layer (ash 1 bottom))
             (t-kind (cond ((= top 4) (aref (e2d-o-kind e) px)) ((and (= top 0) (= three-d 1)) 3) (t 0)))
             (t-alpha (cond ((= top 4) (aref (e2d-o-alpha e) px)) ((= t-kind 3) (ash (bgl 0 px) -24)) (t 0)))
             (second (if (= (logand bld (ash b-layer 8)) 0) 0 1)))
        (declare (type u32 mask front t-rgb b-rgb t-layer b-layer t-kind t-alpha second) (type u3 top bottom))
        (setf (aref (e2d-shown e) px)
              (cond ((and (or (= t-kind 1) (= t-kind 2)) (= second 1))
                     ;; a semi-transparent or bitmap object blends whatever BLDCNT's effect is
                     (if (= t-kind 2)
                         (mix t-rgb b-rgb t-alpha (- 16 (min 16 t-alpha)) 4 8)
                         (mix t-rgb b-rgb eva evb 4 (agb-or 0 8))))
                    ((and (= t-kind 3) (= second 1))
                     ;; a 3D pixel blends by its own alpha
                     (if (= t-alpha 31) t-rgb (mix t-rgb b-rgb (+ t-alpha 1) (- 31 t-alpha) 5 16)))
                    ((= (logand bld t-layer) 0) t-rgb)
                    ((= (bit-at mask 5) 0) t-rgb)
                    (t (let ((effect (bit-field bld 6 2)))
                         (declare (type u32 effect))
                         (cond ((and (= effect 1) (= second 1)) (mix t-rgb b-rgb eva evb 4 (agb-or 0 8)))
                               ((= effect 2) (brighter t-rgb evy (agb-or 0 8)))
                               ((= effect 3) (darker t-rgb evy (agb-or 0 7)))
                               (t t-rgb))))))))
    nil))

(defun e2d-compose (e line)
  "line LINE of engine E composed into E2D-SHOWN"
  (declare (type e2d e) (type u32 line))
  (kind-case e (compose-line-agb e line) (compose-line e line))
  nil)

;;; ---- the objects (obj.lisp's) ----

(defun-kinds obj16 (e at)
  (declare (type e2d e) (type u32 at))
  (e2d-vram e 16 +sp-obj+ (logand at (lognot 1))))

(defun-kinds obj-texel (e cnt a0 a2 w x y)
  "the colour of an object's texel X Y (of width W), bit 16 set when it is not transparent; CNT is DISPCNT"
  (declare (type e2d e) (type u32 cnt a0 a2 w x y))
  (let* ((tile (logand a2 #x3FF)) (d1 (agb-or (bit-at cnt 6) (bit-at cnt 4)))
         (address (if (= d1 1) (ash tile (+ 5 (agb-or 0 (bit-field cnt 20 2)))) (ash tile 5))) (index 0))
    (declare (type u32 tile d1 address index))
    ;; the GBA's bitmap modes keep the objects' first 16 KiB for BG2: tiles 0-511 show nothing
    (agb-or (when (and (>= (logand cnt 7) 3) (< tile 512)) (return-from obj-texel 0)) nil)
    (if (= (bit-at a0 13) 1)
        (progn
          ;; the GBA ignores bit 0 of a 256-colour object's tile number in the 2D mapping ([GBATEK] "OBJ Tile
          ;; Number"); the DS keeps it here, as [SCARLETNX-NDSGPU] does *(unverified on a console)*
          (agb-or (when (= d1 0) (setq address (logand address (lognot 32)))) nil)
          (setq address (+ address (* (ash y -3) (if (= d1 1) (ash w 3) #x400)) (* (logand y 7) 8)))
          (setq index (e2d-vram e 8 +sp-obj+ (+ address (* (ash x -3) 64) (logand x 7))))
          (if (= index 0)
              0
              (logior #x10000
                      (if (agb-or nil (= (bit-at cnt 31) 1))
                          (e2d-vram e 16 +sp-objext+ (+ (* (ash a2 -12) 512) (* index 2)))
                          (e2d-pal e 16 (+ (* (e2d-id e) #x400) #x200 (* index 2)))))))
        (progn
          (setq address (+ address (* (ash y -3) (if (= d1 1) (ash w 2) #x400)) (* (logand y 7) 4)))
          (setq index (logand (ash (e2d-vram e 8 +sp-obj+ (+ address (* (ash x -3) 32) (ash (logand x 7) -1)))
                                   (- (* 4 (logand x 1))))
                              15))
          (if (= index 0)
              0
              (logior #x10000 (e2d-pal e 16 (+ (* (e2d-id e) #x400) #x200 (* (+ (* (ash a2 -12) 16) index) 2)))))))))

(defun-kinds obj-bitmap (e cnt a2 w x y)
  "a bitmap object's pixel, bit 16 set when its bit 15 is; CNT is DISPCNT"
  (declare (type e2d e) (type u32 cnt a2 w x y))
  (let ((tile (logand a2 #x3FF)) (address 0) (c 0))
    (declare (type u32 tile address c))
    (cond ((= (bit-at cnt 6) 1)
           (when (= (bit-at cnt 5) 1) (return-from obj-bitmap 0))
           (setq address (+ (ash tile (+ 7 (bit-at cnt 22))) (* (+ (* y w) x) 2))))
          ((= (bit-at cnt 5) 1)
           (setq address (+ (ash (logand tile #x1F) 4) (ash (logand tile #x3E0) 7) (* (+ (* y 256) x) 2))))
          (t (setq address (+ (ash (logand tile #x0F) 4) (ash (logand tile #x3F0) 7) (* (+ (* y 128) x) 2)))))
    (setq c (obj16 e address))
    (if (= (bit-at c 15) 1) (logior #x10000 c) 0)))

(defun-kinds obj-pixel (e cnt a0 a1 a2 kind w h pa pb pc pd dx dy)
  "an object's pixel at DX DY of its bounds: the colour with bit 16 set, or 0, and on the GBA bit 17 alone outside a
   turned object's texels; W x H its size, PA-PD its matrix
   (an affine object's), CNT DISPCNT, all read once for the object's line"
  (declare (type e2d e) (type u32 cnt a0 a1 a2 kind w h) (type s32 pa pb pc pd dx dy))
  (let ((x 0) (y 0))
    (declare (type s32 x y))
    (if (= (logand kind 1) 1)
        (let* ((bw (if (= kind 3) (* 2 w) w)) (bh (if (= kind 3) (* 2 h) h))
               (cx (- dx (ash bw -1))) (cy (- dy (ash bh -1))))
          (declare (type s32 bw bh cx cy))
          (setq x (ash (+ (* cx pa) (* cy pb) (ash w 7)) -8)
                y (ash (+ (* cx pc) (* cy pd) (ash h 7)) -8))
          (when (or (< x 0) (< y 0) (>= x w) (>= y h)) (return-from obj-pixel (agb-or #x20000 0))))
        (setq x (if (= (bit-at a1 12) 1) (- w 1 dx) dx)
              y (if (= (bit-at a1 13) 1) (- h 1 dy) dy)))
    (if (= (bit-field a0 10 2) 3)
        (obj-bitmap e cnt a2 w x y)
        (obj-texel e cnt a0 a2 w x y))))

(defun-kinds e2d-objects (e line)
  "the objects' line LINE into o-col, o-prio, o-kind, o-alpha, o-win"
  (declare (type e2d e) (type u32 line))
  (dotimes (i 256)
    (setf (aref (e2d-o-prio e) i) 4 (aref (e2d-o-win e) i) 0 (aref (e2d-o-kind e) i) 0))
  (when (= (bit-at (e2d-dispcnt e) 12) 0) (return-from e2d-objects nil))
  (let* ((cnt (e2d-dispcnt e)) (mos (reg16 e #x4C)) (mw (+ 1 (bit-field mos 8 4))) (mh (+ 1 (bit-field mos 12 4)))
         (base (* (e2d-id e) #x400)))
    (declare (type u32 cnt mos mw mh base))
    (dotimes (n 128)
      (let* ((a0 (e2d-oam e 16 (+ base (* n 8)))) (a1 (e2d-oam e 16 (+ base (* n 8) 2)))
             (a2 (e2d-oam e 16 (+ base (* n 8) 4))) (kind (bit-field a0 8 2)))
        (declare (type u32 a0 a1 a2 kind))
        (unless (= kind 2)
          (let* ((shape (logior (ash a0 -14) (ash (logand a1 #xC000) -12)))
                 (w (aref +obj-w+ shape)) (h (aref +obj-h+ shape))
                 (bw (if (= kind 3) (* 2 w) w)) (bh (if (= kind 3) (* 2 h) h))
                 (mosaic (bit-at a0 12)) (mode (bit-field a0 10 2)) (prio (bit-field a2 10 2))
                 (dy (logand (- (if (= mosaic 1) (- line (mod line mh)) line) (logand a0 #xFF)) #xFF))
                 (sx (sext 9 (logand a1 #x1FF))))
            (declare (type u32 shape w h bw bh mosaic mode prio dy) (type s32 sx))
            (when (and (< dy bh) (not (and (= mode 3) (agb-or t (= (ash a2 -12) 0)))))
              ;; an affine object's matrix, from the OAM entries its parameter group names
              (let* ((pr (+ base (* (bit-field a1 9 5) 32))) (affine (logand kind 1))
                     (pa (if (= affine 1) (sext 16 (e2d-oam e 16 (+ pr 6))) 0))
                     (pb (if (= affine 1) (sext 16 (e2d-oam e 16 (+ pr 14))) 0))
                     (pc (if (= affine 1) (sext 16 (e2d-oam e 16 (+ pr 22))) 0))
                     (pd (if (= affine 1) (sext 16 (e2d-oam e 16 (+ pr 30))) 0)))
                (declare (type u32 pr affine) (type s32 pa pb pc pd))
                (dotimes (k bw)
                  (let ((px (+ sx k)))
                    (declare (type s32 px))
                    (when (and (>= px 0) (< px 256)
                               (or (= mode 2) (< prio (aref (e2d-o-prio e) px))))
                      (let* ((dx (if (= mosaic 1) (- (- px (mod px mw)) sx) k))
                             (c (if (and (>= dx 0) (< dx bw))
                                    (obj-pixel e cnt a0 a1 a2 kind w h pa pb pc pd dx dy)
                                    #x20000)))
                        (declare (type s32 dx) (type u32 c))
                        ;; the GBA: a transparent pixel over a taken one
                        (agb-or (when (and (= c 0) (< prio (aref (e2d-o-prio e) px)) (< (aref (e2d-o-prio e) px) 4))
                                  (setf (aref (e2d-o-prio e) px) prio))
                                nil)
                        (when (= (bit-at c 16) 1)
                          (if (= mode 2)
                              (setf (aref (e2d-o-win e) px) 1)
                              (setf (aref (e2d-o-col e) px) (logand c #xFFFF)
                                    (aref (e2d-o-prio e) px) prio
                                    (aref (e2d-o-kind e) px) (cond ((= mode 3) 2) ((= mode 1) 1) (t 0))
                                    (aref (e2d-o-alpha e) px) (+ (ash a2 -12) 1)))))))))))))))
  nil)

(defun e2d-draw-objects (e line)
  "the objects' line LINE of engine E"
  (declare (type e2d e) (type u32 line))
  (kind-case e (e2d-objects-agb e line) (e2d-objects e line))
  nil)
