;;;; draw.lisp - RDP command lists drawn into RDRAM, against hand-derived values and aether64's tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each case builds a command list (asm.lisp), runs it through
;;;; RDP-PROCESS and checks pixels: against values derived by hand from
;;;; [N64BREW] "Reality Display Processor" (the formats, fill and copy
;;;; mode, the combiner's and blender's equations, the Z format) and
;;;; written out in the case, or against the expectations of [AETHER64]'s
;;;; tests/test_rdp.c (some measured on a console with snapper64). A
;;;; failed check prints a BAD line; each case then prints its name and a
;;;; hash of the image it drew (golden: tests/golden/rdp_draw.out; the
;;;; same program lowered to C, lower_rdp_draw). Images are small.
;;;;
;;;; Run in a build without the build model's :hle (tests load core
;;;; without it): the LLE behaviour (the tail, fill-mode triangles' spans).

(in-package :isa.rdp)

(defconstant +fb+ #x100000)
(defconstant +zb+ #x180000)
(defconstant +tex+ #x8000)
(defconstant +pal+ #x9000)

(declaim (type rdp *r*))
(defvar *r* (make-rdp))

(defun done (name addr bytes)
  "the case's line: its name and the hash of the image"
  (host-write-string name)
  (say-hex " hash " (mem-hash *r* addr bytes) 16)
  (host-newline)
  nil)

(defun px32 (w x y) (declare (type u32 w x y)) (mem-read 32 (+ +fb+ (* 4 (+ (* y w) x)))))
(defun px16 (w x y) (declare (type u32 w x y)) (mem-read 16 (+ +fb+ (* 2 (+ (* y w) x)))))
(defun hid16 (w x y) (declare (type u32 w x y)) (rdp-hidden-ref *r* (+ +fb+ (* 2 (+ (* y w) x)))))

(defun e5 (v) "a 5-bit channel to 8 bits, [N64BREW] RGBA16" (declare (type u32 v)) (logior (ash v 3) (ash v -2)))

(defun setup (fmt size width modes)
  "a colour image at +FB+ (cleared), the scissor over 64 x 16 pixels, the other modes"
  (declare (type u8 fmt size) (type u32 width) (type u64 modes))
  (clear-mem *r* +fb+ (* width 16 (if (= size +siz-32+) 4 2)))
  (emit (c-color-image fmt size width +fb+))
  (emit (c-scissor 0 0 (* 4 64) (* 4 16)))
  (emit (c-other-modes modes)))

;; other modes: no RGB or alpha dither (bits 39-36 all set)
(defconstant +no-dither+ #x00F000000000)
(defconstant +mode-fill+ #x0030000000000000)
(defconstant +mode-copy+ #x0020000000000000)
(defconstant +mode-2cycle+ #x0010000000000000)

;;; ---- fill mode --------------------------------------------------------------------------------
;;; The fill register goes out as it is: 32 bits for two 16-bit pixels (the even pixel the high
;;; half), four 8-bit ones, one 32-bit one; the rectangle includes its far column and row. The
;;; hidden bits of a 16-bit word written are its lowest bit.

(defun case-fill ()
  (setup +fmt-rgba+ +siz-16+ 32 +mode-fill+)
  (emit (c-fill-color #x12345679))
  (emit (c-fill-rect (* 4 2) (* 4 1) (* 4 9) (* 4 2)))  ; x 2..9, y 1..2
  (emit (c-sync-full))
  (run-list *r*)
  (dotimes (y 4)
    (dotimes (x 12)
      (let ((in (and (<= 2 x 9) (<= 1 y 2))))
        (check-at "fill16" x y (px16 32 x y) (if in (if (evenp x) #x1234 #x5679) 0))
        (check-at "fill16 hidden" x y (hid16 32 x y) (if (and in (oddp x)) 3 0)))))
  (done "fill rgba16 2..9 x 1..2" +fb+ (* 32 4 2))
  (setup +fmt-rgba+ +siz-32+ 16 +mode-fill+)
  (emit (c-fill-color #x89ABCDEF))
  (emit (c-fill-rect (* 4 1) 0 (* 4 3) 0))
  (emit (c-sync-full))
  (run-list *r*)
  (dotimes (x 5)
    (check-at "fill32" x 0 (px32 16 x 0) (if (<= 1 x 3) #x89ABCDEF 0))
    (check-at "fill32 hidden" x 0 (rdp-hidden-ref *r* (+ +fb+ (* 4 x))) (if (<= 1 x 3) 3 0))
    (check-at "fill32 hidden 2" x 0 (rdp-hidden-ref *r* (+ +fb+ (* 4 x) 2)) (if (<= 1 x 3) 3 0)))
  (done "fill rgba32 1..3" +fb+ (* 16 4))
  (setup +fmt-i+ +siz-8+ 16 +mode-fill+)
  (emit (c-fill-color #x11223344))
  (emit (c-fill-rect (* 4 1) 0 (* 4 6) 0))
  (emit (c-sync-full))
  (run-list *r*)
  (dotimes (x 8)
    (check-at "fill8" x 0 (mem-read 8 (+ +fb+ x))
              (if (<= 1 x 6) (* #x11 (+ (logand x 3) 1)) 0)))
  (done "fill i8 1..6" +fb+ 16))

;;; ---- 1-cycle rectangles ------------------------------------------------------------------------
;;; Combiner: colour (0 - 0) * 0 + PRIM, alpha the same: ((PRIM << 8) + 80h) >> 8 = PRIM. No
;;; blending (not forced, no antialiasing): the blender passes the pixel. A 1-cycle rectangle
;;; covers the pixels whose top-left sample is inside: x XH..XL-1, y YH..YL-1. Coverage clamp
;;; with no blend stores 8 - 1 = 7: a 32-bit pixel's low byte E0h, a 16-bit pixel's low bit 1
;;; and hidden bits 3. RGBA16: R[7:3] << 11 | G[7:3] << 6 | B[7:3] << 1 | cvg >> 2.

(defun case-rect ()
  (setup +fmt-rgba+ +siz-16+ 32 +no-dither+)
  (emit (c-combine 15 15 31 3 7 7 7 3))
  (emit (c-prim-color #xFF8040FF))
  (emit (c-fill-rect (* 4 2) (* 4 1) (* 4 9) (* 4 3)))
  (emit (c-sync-full))
  (run-list *r*)
  (dotimes (y 4)
    (dotimes (x 11)
      (let ((in (and (<= 2 x 8) (<= 1 y 2))))
        (check-at "rect16" x y (px16 32 x y) (if in #xFC11 0))
        (check-at "rect16 hidden" x y (hid16 32 x y) (if in 3 0)))))
  (done "1-cycle rectangle rgba16 prim colour" +fb+ (* 32 4 2)))

;;; ---- triangles -------------------------------------------------------------------------------

(defun shade-word (r g b a)
  "four 16-bit lanes"
  (declare (type u32 r g b a))
  (logior (field r 48 16) (field g 32 16) (field b 16 16) (field a 0 16)))

(defun case-shaded ()
  ;; a triangle whose edges are vertical (XH 4.0, XM 12.0, slopes 0; Y 1..3, left major):
  ;; pixels 4..11 of rows 1 and 2 fully covered, the attributes at their corners: R = 16 +
  ;; 8 (x - 4) + 32 (y - 1), G = 200, B = 100 - 4 (x - 4) - 10 (y - 1), A = 255 (shade
  ;; gradients s15.16: integer words 0, 1, 4, 5; fractions 0). The combiner takes shade.
  (setup +fmt-rgba+ +siz-32+ 16 +no-dither+)
  (emit (c-combine 15 15 31 4 7 7 7 4))
  (emit (logior (op #x0C) (ash 1 55) (field (* 4 3) 32 14) (field (* 4 3) 16 14) (* 4 1)))
  (emit (ash (ash 12 16) 32))                 ; XL 12.0
  (emit (ash (ash 4 16) 32))                  ; XH 4.0
  (emit (ash (ash 12 16) 32))                 ; XM 12.0
  (emit (shade-word 16 200 100 255))          ; values, integer parts
  (emit (shade-word 8 0 #xFFFC 0))            ; d/dx
  (emit 0) (emit 0)                           ; fractions
  (emit (shade-word 32 0 #xFFF6 0))           ; d/de
  (emit (shade-word 32 0 #xFFF6 0))           ; d/dy
  (emit 0) (emit 0)
  (emit (c-sync-full))
  (run-list *r*)
  (dotimes (y 4)
    (dotimes (x 13)
      (check-at "shaded" x y (px32 16 x y)
                (if (and (<= 4 x 11) (<= 1 y 2))
                    (logior (ash (+ 16 (* 8 (- x 4)) (* 32 (- y 1))) 24) (ash 200 16)
                            (ash (- 100 (* 4 (- x 4)) (* 10 (- y 1))) 8) #xE0)
                    0))))
  (done "shaded triangle rgba32" +fb+ (* 16 4 4))
  ;; a sloped flat triangle: the hash only (edges walked at quarter rows)
  (setup +fmt-rgba+ +siz-16+ 32 +no-dither+)
  (emit (c-combine 15 15 31 3 7 7 7 3))
  (emit (c-prim-color #x40C0FFFF))
  (emit (logior (op #x08) (ash 1 55) (field 40 32 14) (field 20 16 14) 2))   ; left major, Y 0.5 5.0 10.0
  (emit (logior (ash (ash 22 16) 32) (wrap 32 (- (ash 5 15)))))   ; XL 22.0, -2.5 a row
  (emit (logior (ash (ash 10 16) 32) (ash 1 14)))                 ; XH 10.0, +0.25 a row
  (emit (logior (ash (ash 11 16) 32) (ash 5 15)))                 ; XM 11.0, +2.5 a row
  (emit (c-sync-full))
  (run-list *r*)
  (done "flat sloped triangle rgba16" +fb+ (* 32 12 2)))

(defun case-unshaded ()
  ;; [AETHER64] test_unshaded_triangle_shade_is_first_word: a triangle with no shade block
  ;; whose combiner takes shade; the pixels are a console's (snapper64, Undefined Shade)
  (clear-mem *r* +fb+ (* 128 105 4))
  (emit (c-other-modes #x000000F000000000))
  (emit (logior (op #x3C) #x887F1088FE7D3E))
  (emit (c-color-image +fmt-rgba+ +siz-32+ 128 +fb+))
  (emit (logior (op #x2D) #x00001FC1FC))
  (emit #x088002320213018D) (emit #x00985D80FFECF3D6) (emit #x00887C6AFFFCD358) (emit #x0087916600007F69)
  (emit (c-sync-full))
  (run-list *r*)
  (check "unshaded (124,103)" (px32 128 124 103) #x8CAB00E0)
  (check "unshaded (121,104)" (px32 128 121 104) #x8AFF30E0)
  (check "unshaded (122,104)" (px32 128 122 104) #xFFFF43E0)
  (check "unshaded (123,104)" (px32 128 123 104) #x000056E0)
  (check "unshaded (120,104)" (px32 128 120 104) 0)
  (done "unshaded triangle (aether64, console)" (+ +fb+ (* 4 128 100)) (* 128 5 4)))

(defun case-untextured ()
  ;; [AETHER64] test_untextured_triangle_takes_a_texel: a triangle without texture
  ;; coordinates still gets a texel when the combiner takes one: S = T = W = 0; with
  ;; perspective W 0 overflows the divider to the clamped tile's last texel. A third
  ;; triangle in 1-cycle mode takes TEX1 as D (cycle 1's 3-bit field at bits 8-6, beside
  ;; cycle 0's alpha D, here 1): it takes the texel too (1-cycle mode's TEX1 is TEX0)
  (let ((red #xF801) (green #x07C1) (blue #x003F))
    (dotimes (i 16) (mem-write 16 (+ +tex+ (* 2 i)) (cond ((= i 0) red) ((= i 15) blue) (t green))))
    (clear-mem *r* +fb+ (* 320 70 2))
    (emit (c-color-image +fmt-rgba+ +siz-16+ 320 +fb+))
    (emit (c-scissor 0 0 (* 4 320) (* 4 240)))
    (emit (c-tex-image +fmt-rgba+ +siz-16+ 4 +tex+))
    (emit (c-set-tile +fmt-rgba+ +siz-16+ 0 0 7 0 0 0 0 0))
    (emit (c-tile-cmd #x33 7 0 0 15 (truncate (+ 2048 1 -1) 1)))      ; load block: 16 texels, DxT 1 row a word
    (emit (c-set-tile +fmt-rgba+ +siz-16+ 1 0 0 0 2 2 2 2))           ; tile 0: 4 x 4, clamped
    (emit (c-tile-cmd #x32 0 0 0 12 12))
    (emit (c-combine 15 15 31 1 7 7 7 1))
    (dotimes (k 2)
      (let* ((persp (- 1 k)) (yh (if (= persp 1) 0 80)) (yl (+ yh 16)))
        (emit (c-other-modes (logior #x080000000000 (ash persp 51))))
        (emit (logior (op #x08) (ash 1 55) (field yl 32 14) (field yh 16 14) yh))
        (emit #x006E0000FFFC0000) (emit #x005A000000000000) (emit #x006E000000000000)))
    (emit (c-combine2 15 15 31 1 7 7 7 1  15 15 31 2 7 7 7 6))
    (emit (logior (op #x08) (ash 1 55) (field 176 32 14) (field 160 16 14) 160))
    (emit #x006E0000FFFC0000) (emit #x005A000000000000) (emit #x006E000000000000)
    (emit (c-sync-full))
    (run-list *r*)
    (check "untextured, perspective: the last texel" (logand (px16 320 94 1) #xFFFE) (logand blue #xFFFE))
    (check "untextured, no perspective: the first" (logand (px16 320 94 21) #xFFFE) (logand red #xFFFE))
    (check "untextured, TEX1 as D in 1-cycle mode: the first" (logand (px16 320 94 41) #xFFFE)
           (logand red #xFFFE))
    (check "untextured: nothing else" (logand (px16 320 94 61) #xFFFE) 0)
    (done "untextured triangles (aether64)" +fb+ (* 320 50 2))))

;;; ---- textured rectangles, every format ----------------------------------------------------------
;;; A 4 x 2 texture drawn 1:1 (DsDx = DtDy = 1.0) at (8, 4), point sampled, filter cycle 0 on
;;; (bit 43: texels as they are, not the convert unit), into an RGBA32 image: pixel (8 + i,
;;; 4 + j) is texel (i, j); then again at (8, 6) with the combiner's colour the texel's
;;; alpha ((1 - 0) * TEX0_ALPHA + 0). The expected texels are written from the formats'
;;; definitions ([N64BREW] "Reality Display Processor/TMEM" formats): RGBA16 5551, RGBA32,
;;; IA16 (8 + 8), IA8 (4 + 4, each nibble times 11h), IA4 (3 + 1: i << 5 | i << 2 | i >> 1),
;;; I8, I4 (times 11h), CI4 and CI8 through an RGBA16 palette (TLUT on).

(declaim (type (simple-array (unsigned-byte 32) (8)) *want*))
(defvar *want* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
  "the eight texels expected, #xRRGGBBAA")

(defun draw-texture (name fmt size tex-size line load-width pal)
  "texture image at +TEX+ (format FMT, TEX-SIZE, LOAD-WIDTH texels a row) loaded with Load
   Tile into TMEM 0, drawn through tile 0 (FMT SIZE, LINE), checked against *WANT*; PAL: the
   TLUT is on"
  (declare (type u8 fmt size tex-size pal) (type u16 line) (type u32 load-width))
  (setup +fmt-rgba+ +siz-32+ 16 (logior +no-dither+ #x080000000000 (ash pal 47)))
  (emit (c-tex-image fmt tex-size load-width +tex+))
  (emit (c-set-tile fmt tex-size line 0 7 0 0 0 0 0))
  (emit (c-tile-cmd #x34 7 0 0 (* 4 (- load-width 1)) 4))
  (emit (c-set-tile fmt size line 0 0 0 0 0 0 0))
  (emit (c-tile-cmd #x32 0 0 0 (* 4 3) (* 4 1)))
  (emit (c-combine 15 15 31 1 7 7 7 1))
  (emit (c-tex-rect 0 (* 4 8) (* 4 4) (* 4 12) (* 4 6) 0))
  (emit (c-tex-coords 0 0 #x400 #x400))
  (emit (c-combine 6 15 8 7 7 7 7 1))
  (emit (c-tex-rect 0 (* 4 8) (* 4 6) (* 4 12) (* 4 8) 0))
  (emit (c-tex-coords 0 0 #x400 #x400))
  (emit (c-sync-full))
  (run-list *r*)
  (dotimes (j 2)
    (dotimes (i 4)
      (let ((w (aref *want* (+ i (* 4 j)))))
        (check-at name i j (px32 16 (+ 8 i) (+ 4 j)) (logior (logand w #xFFFFFF00) #xE0))
        (check-at name i (+ j 2) (px32 16 (+ 8 i) (+ 6 j))
                  (logior (* (logand w #xFF) #x01010100) #xE0)))))
  (done name (+ +fb+ (* 4 16 4)) (* 16 4 4)))

(defun want-grey (k i a) (declare (type u32 k i a)) (setf (aref *want* k) (logior (* i #x01010100) a)))

;; the cases' texels
(deftable *rgba16* (unsigned-byte 16) (#xF801 #x07C1 #x003F #xFFFE #x8421 #x1234 #xABCD #x0001))
(deftable *nibbles* (unsigned-byte 8) (#x1E #x5B #x92 #xF7))
(deftable *pal* (unsigned-byte 16) (#x0001 #xF801 #x07C1 #x003F #xFFFF #x8421 #x4211 #xC631
                                    #x1234 #x2345 #x3456 #x4567 #x5678 #x6789 #x789A #x89AB))
(deftable *ci8* (unsigned-byte 8) (3 1 4 15 9 2 6 5))
(deftable *bilinear* (signed-byte 16) (0 100 200 200  50 150 -1 -1  100 -1 40 40  100 -1 40 40))
(deftable *wrap-tex* (unsigned-byte 16) (#xF801 #x07C1 #x003F #xFFFF #x8421 #x1235 #xABCD #x0001))
(deftable *wrap-s* (unsigned-byte 8) (0 1 2 3 3 2 1 0 0 1 2 3))
(deftable *copy-tex* (unsigned-byte 16) (#xF801 #x07C0 #x003F #xFFFF #x8421 #x1234 #xABCD #x0001))

(defun want-rgba16 (k v)
  "texel K expected from RGBA16 V"
  (declare (type u32 k v))
  (setf (aref *want* k) (logior (ash (e5 (ldb (byte 5 11) v)) 24) (ash (e5 (ldb (byte 5 6) v)) 16)
                                (ash (e5 (ldb (byte 5 1) v)) 8) (if (oddp v) 255 0))))

(defun nibble (k)
  "4-bit texel K of *NIBBLES*"
  (declare (type u32 k))
  (let ((b (aref *nibbles* (ash k -1)))) (if (evenp k) (ash b -4) (logand b 15))))

(defun case-formats ()
  (let ((rgba16 *rgba16*))
    (dotimes (k 8)
      (let ((v (aref rgba16 k)))
        (mem-write 16 (+ +tex+ (* 2 k)) v)
        (want-rgba16 k v)))
    (draw-texture "texture rgba16" +fmt-rgba+ +siz-16+ +siz-16+ 1 4 0))
  (dotimes (k 8)
    (let ((v (wrap 32 (+ #x10203040 (* k #x1F2E3D4C)))))
      (mem-write 32 (+ +tex+ (* 4 k)) v)
      (setf (aref *want* k) v)))
  (draw-texture "texture rgba32" +fmt-rgba+ +siz-32+ +siz-32+ 1 4 0)
  (dotimes (k 8)
    (let ((v (wrap 16 (+ #x1080 (* k #x2317)))))
      (mem-write 16 (+ +tex+ (* 2 k)) v)
      (want-grey k (ash v -8) (logand v #xFF))))
  (draw-texture "texture ia16" +fmt-ia+ +siz-16+ +siz-16+ 1 4 0)
  (dotimes (k 8)
    (let ((v (wrap 8 (+ #x0F (* k #x35)))))
      (mem-write 8 (+ +tex+ k) v)
      (want-grey k (* (ash v -4) #x11) (* (logand v 15) #x11))))
  (draw-texture "texture ia8" +fmt-ia+ +siz-8+ +siz-8+ 1 4 0)
  (dotimes (k 8)
    (let ((v (wrap 8 (+ #x07 (* k #x3B)))))
      (mem-write 8 (+ +tex+ k) v)
      (want-grey k v v)))
  (draw-texture "texture i8" +fmt-i+ +siz-8+ +siz-8+ 1 4 0)
  ;; 4-bit textures loaded as 8-bit texels, two a byte, as games load them
  (dotimes (k 4) (mem-write 8 (+ +tex+ k) (aref *nibbles* k)))
  (dotimes (k 8)
    (let* ((n (nibble k)) (i (ash n -1)))
      (want-grey k (logior (ash i 5) (ash i 2) (ash i -1)) (if (oddp n) 255 0))))
  (draw-texture "texture ia4" +fmt-ia+ +siz-4+ +siz-8+ 1 2 0)
  (dotimes (k 8)
    (let ((n (nibble k)))
      (want-grey k (* n #x11) (* n #x11))))
  (draw-texture "texture i4" +fmt-i+ +siz-4+ +siz-8+ 1 2 0)
  ;; the palette: 16 RGBA16 entries by Load TLUT (tile 7 at TMEM 256, 4-bit, as libultra)
  (let ((pal *pal*))
    (dotimes (k 16) (mem-write 16 (+ +pal+ (* 2 k)) (aref pal k)))
    (emit (c-tex-image +fmt-rgba+ +siz-16+ 1 +pal+))
    (emit (c-set-tile 0 0 0 256 7 0 0 0 0 0))
    (emit (c-tile-cmd #x30 7 0 0 (* 4 15) 0))
    (dotimes (k 8)
      (want-rgba16 k (aref pal (nibble k))))
    (draw-texture "texture ci4" +fmt-ci+ +siz-4+ +siz-8+ 1 2 1)
    ;; CI8: indices 0-15 of the same palette
    (dotimes (k 8)
      (let ((n (aref *ci8* k)))
        (mem-write 8 (+ +tex+ k) n)
        (want-rgba16 k (aref pal n))))
    (draw-texture "texture ci8" +fmt-ci+ +siz-8+ +siz-8+ 1 4 1)))

(defun case-yuv ()
  ;; YUV16 through the convert unit (filter cycle 0 off), the factors of a BT.601 conversion
  ;; as libultra's G_CV_K0..K5 give them: the hash only
  (dotimes (k 8) (mem-write 16 (+ +tex+ (* 2 k)) (wrap 16 (+ #x8040 (* k #x1357)))))
  (setup +fmt-rgba+ +siz-32+ 16 +no-dither+)
  (emit (logior (op #x2C) (field 175 45 9) (field (- 43) 36 9) (field (- 89) 27 9) (field 222 18 9)
                (field 114 9 9) (field 42 0 9)))
  (emit (c-tex-image +fmt-yuv+ +siz-16+ 4 +tex+))
  (emit (c-set-tile +fmt-yuv+ +siz-16+ 1 0 7 0 0 0 0 0))
  (emit (c-tile-cmd #x34 7 0 0 (* 4 3) 4))
  (emit (c-set-tile +fmt-yuv+ +siz-16+ 1 0 0 0 0 0 0 0))
  (emit (c-tile-cmd #x32 0 0 0 (* 4 3) (* 4 1)))
  (emit (c-combine 15 15 31 1 7 7 7 1))
  (emit (c-tex-rect 0 (* 4 8) (* 4 4) (* 4 12) (* 4 6) 0))
  (emit (c-tex-coords 0 0 #x400 #x400))
  (emit (c-sync-full))
  (run-list *r*)
  (done "texture yuv16 converted" (+ +fb+ (* 4 16 4)) (* 16 2 4)))

;;; ---- the filter, wrapping ----------------------------------------------------------------------

(defun case-bilinear ()
  ;; a 2 x 2 I8 texture (0 200 / 100 40) magnified two times (DsDx = DtDy = 0.5), bilinear,
  ;; clamped. Three-tap filter ([N64BREW]): below the diagonal t0 + (sf (t1 - t0) + tf (t2 -
  ;; t0) + 16) >> 5, above it t3 + ((32 - sf) (t2 - t3) + (32 - tf) (t1 - t3) + 16) >> 5.
  ;; Pixel (1, 0): sf 16: (3200 + 16) >> 5 = 100. (0, 1): tf 16: (1600 + 16) >> 5 = 50.
  ;; (1, 1): sf tf 16, above: 40 + (16 * 60 + 16 * 160 + 16) >> 5 = 40 + 110 = 150.
  ;; Pixels 2, 3 lie past the tile and clamp to texel 1 with no fraction.
  (mem-write 8 +tex+ 0) (mem-write 8 (+ +tex+ 1) 200) (mem-write 8 (+ +tex+ 2) 100) (mem-write 8 (+ +tex+ 3) 40)
  (setup +fmt-rgba+ +siz-32+ 16 (logior +no-dither+ #x2A0000000000))  ; bilinear (45), filter (43)
  (emit (c-tex-image +fmt-i+ +siz-8+ 2 +tex+))
  (emit (c-set-tile +fmt-i+ +siz-8+ 1 0 7 0 0 0 0 0))
  (emit (c-tile-cmd #x34 7 0 0 4 4))
  (emit (c-set-tile +fmt-i+ +siz-8+ 1 0 0 0 2 0 2 0))
  (emit (c-tile-cmd #x32 0 0 0 4 4))
  (emit (c-combine 15 15 31 1 7 7 7 1))
  (emit (c-tex-rect 0 0 0 (* 4 4) (* 4 4) 0))
  (emit (c-tex-coords 0 0 #x200 #x200))
  (emit (c-sync-full))
  (run-list *r*)
  (let ((want *bilinear*))
    (dotimes (y 4)
      (dotimes (x 4)
        (let ((v (aref want (+ x (* 4 y)))))
          (when (>= v 0)
            (check-at "bilinear" x y (px32 16 x y) (logior (* v #x01010100) #xE0)))))))
  (done "bilinear 2 x 2 to 4 x 4" +fb+ (* 16 4 4)))

(defun case-wrap ()
  ;; a 4 x 2 RGBA16 texture over 12 x 4 pixels, mirrored in S (mask 2) and wrapped in T
  ;; (mask 1): S texels 0 1 2 3 3 2 1 0 0 1 2 3, T rows 0 1 0 1
  (let ((tex *wrap-tex*))
    (dotimes (k 8) (mem-write 16 (+ +tex+ (* 2 k)) (aref tex k)))
    (setup +fmt-rgba+ +siz-16+ 32 (logior +no-dither+ #x080000000000))
    (emit (c-tex-image +fmt-rgba+ +siz-16+ 4 +tex+))
    (emit (c-set-tile +fmt-rgba+ +siz-16+ 1 0 7 0 0 0 0 0))
    (emit (c-tile-cmd #x34 7 0 0 12 4))
    (emit (c-set-tile +fmt-rgba+ +siz-16+ 1 0 0 0 0 1 1 2))
    (emit (c-tile-cmd #x32 0 0 0 12 4))
    (emit (c-combine 15 15 31 1 7 7 7 1))
    (emit (c-tex-rect 0 0 0 (* 4 12) (* 4 4) 0))
    (emit (c-tex-coords 0 0 #x400 #x400))
    (emit (c-sync-full))
    (run-list *r*)
    (dotimes (y 4)
      (dotimes (x 12)
        (let ((v (aref tex (+ (aref *wrap-s* x) (* 4 (logand y 1))))))
          ;; through 8 bits and back: the same 5 bits; coverage 7 stores the low bit 1
          (check-at "wrap" x y (px16 32 x y) (logior (logand v #xFFFE) 1)))))
    (done "mirror and wrap" +fb+ (* 32 4 2))))

;;; ---- copy mode ---------------------------------------------------------------------------------
;;; Texels to the image as they are, four pixels a step (DsDx 4.0 for 1:1); the rectangle
;;; includes its far column and row. With alpha compare a texel of alpha 0 is not written.

(defun case-copy ()
  (let ((tex *copy-tex*))
    (dotimes (k 8) (mem-write 16 (+ +tex+ (* 2 k)) (aref tex k)))
    (dotimes (ac 2)
      (setup +fmt-rgba+ +siz-16+ 32 (logior +mode-copy+ ac))
      (emit (c-tex-image +fmt-rgba+ +siz-16+ 4 +tex+))
      (emit (c-set-tile +fmt-rgba+ +siz-16+ 1 0 7 0 0 0 0 0))
      (emit (c-tile-cmd #x34 7 0 0 12 4))
      (emit (c-set-tile +fmt-rgba+ +siz-16+ 1 0 0 0 0 0 0 0))
      (emit (c-tile-cmd #x32 0 0 0 12 4))
      (emit (c-tex-rect 0 (* 4 8) (* 4 4) (* 4 11) (* 4 5) 0))
      (emit (c-tex-coords 0 0 #x1000 #x400))
      (emit (c-sync-full))
      (run-list *r*)
      (dotimes (y 7)
        (dotimes (x 13)
          (let* ((in (and (<= 8 x 11) (<= 4 y 5)))
                 (v (if in (aref tex (+ (- x 8) (* 4 (- y 4)))) 0))
                 (v2 (if (and (= ac 1) (evenp v)) 0 v)))
            (check-at "copy" x y (px16 32 x y) v2)
            (check-at "copy hidden" x y (hid16 32 x y) (if (oddp v2) 3 0)))))
      (done (if (= ac 0) "copy rgba16" "copy rgba16, alpha compare") +fb+ (* 32 6 2)))))

;;; ---- the blender, two cycles, dither -----------------------------------------------------------

(defun case-blend ()
  ;; memory 20406000h (fill mode), then a rectangle of prim colour C0A08080h (alpha 80h) with
  ;; the blender P = pixel, A = pixel alpha, M = memory, B = 1 - A, forced (bit 14): weights
  ;; 80h >> 3 = 16 and (~80h & FFh) >> 3 + 1 = 16, (P * 16 + M * 16) >> 5 = (P + M) / 2:
  ;; 70h 70h 70h; coverage clamp with a blend: 8 + 7 (no image read) overflows to 7
  (setup +fmt-rgba+ +siz-32+ 16 +mode-fill+)
  (emit (c-fill-color #x20406000))
  (emit (c-fill-rect 0 0 (* 4 7) (* 4 1)))
  (emit (c-other-modes (logior +no-dither+ #x400000 #x4000)))
  (emit (c-combine 15 15 31 3 7 7 7 3))
  (emit (c-prim-color #xC0A08080))
  (emit (c-fill-rect (* 4 2) 0 (* 4 6) (* 4 2)))
  (emit (c-sync-full))
  (run-list *r*)
  (dotimes (y 2)
    (dotimes (x 8)
      (check-at "blend" x y (px32 16 x y) (if (<= 2 x 5) #x707070E0 #x20406000))))
  (done "blender: half pixel, half memory" +fb+ (* 16 2 4)))

(defun case-2cycle ()
  ;; cycle 0: PRIM (C8h); cycle 1: COMBINED * ENV (80h): (200 * 128 + 128) >> 8 = 100. The
  ;; blender's cycle 0 passes the pixel (P = pixel, A = 0, M = pixel, B = 1: (M * 32) >> 5)
  (setup +fmt-rgba+ +siz-32+ 16 (logior +mode-2cycle+ +no-dither+ #x0C080000))
  (emit (c-combine2 15 15 31 3 7 7 7 3  0 15 5 7 0 7 5 7))
  (emit (c-prim-color #xC8C8C8FF))
  (emit (c-env-color #x80808080))
  (emit (c-fill-rect 0 0 (* 4 4) (* 4 2)))
  (emit (c-sync-full))
  (run-list *r*)
  (dotimes (y 2)
    (dotimes (x 5)
      (check-at "2-cycle" x y (px32 16 x y) (if (< x 4) #x646464E0 0))))
  (done "2-cycle combined * env" +fb+ (* 16 2 4)))

(defun case-dither ()
  ;; RGB dither 0, the magic square (0 6 1 7 / 4 2 5 3 / 3 5 2 4 / 7 1 6 0 [AETHER64]), no
  ;; alpha dither: a channel of 83h (low bits 3) goes up to 88h where the square is under 3,
  ;; else stays (80h in 5 bits); RGBA16 R = G = B = 10h or 11h
  (setup +fmt-rgba+ +siz-16+ 32 #x003000000000)
  (emit (c-combine 15 15 31 3 7 7 7 3))
  (emit (c-prim-color #x838383FF))
  (emit (c-fill-rect 0 0 (* 4 4) (* 4 4)))
  (emit (c-sync-full))
  (run-list *r*)
  (let ((magic *magic*))
    (dotimes (y 4)
      (dotimes (x 4)
        (let ((c (if (< (aref magic (+ x (* 4 y))) 3) #x11 #x10)))
          (check-at "dither" x y (px16 32 x y) (logior (ash c 11) (ash c 6) (ash c 1) 1))))))
  (done "dither: magic square" +fb+ (* 32 4 2)))

;;; ---- Z -----------------------------------------------------------------------------------------
;;; Z source primitive (bit 2), compare (4) and update (5), opaque. Z = PRIM_Z << 3, 18 bits;
;;; an entry stores it as a 3-bit exponent (the leading ones of the top 7 bits) and 11
;;; mantissa bits: 20000h -> 2000h, 10000h -> (10000h >> 6) << 2 = 1000h, 30000h -> 4000h;
;;; the depth range 1 (DZ) is encoded 0. A cleared Z buffer (FFFCh) is the farthest.
;;; Rectangles at Z 20000h (red, x 0..7), 30000h (green, x 4..11: behind) and 10000h (blue,
;;; x 6..9: in front).

(defun case-z ()
  (clear-mem *r* +zb+ (* 16 2 2))
  (setup +fmt-rgba+ +siz-16+ 16 +mode-fill+)
  (emit (c-color-image +fmt-rgba+ +siz-16+ 16 +zb+))
  (emit (c-fill-color #xFFFCFFFC))
  (emit (c-fill-rect 0 0 (* 4 15) (* 4 1)))
  (emit (c-color-image +fmt-rgba+ +siz-32+ 16 +fb+))
  (emit (c-z-image +zb+))
  (emit (c-other-modes (logior +no-dither+ #x34)))
  (emit (c-combine 15 15 31 3 7 7 7 3))
  (emit (c-prim-color #xFF0000FF)) (emit (c-prim-depth #x4000 1)) (emit (c-fill-rect 0 0 (* 4 8) (* 4 2)))
  (emit (c-prim-color #x00FF00FF)) (emit (c-prim-depth #x6000 1)) (emit (c-fill-rect (* 4 4) 0 (* 4 12) (* 4 2)))
  (emit (c-prim-color #x0000FFFF)) (emit (c-prim-depth #x2000 1)) (emit (c-fill-rect (* 4 6) 0 (* 4 10) (* 4 2)))
  (emit (c-sync-full))
  (clear-mem *r* +fb+ (* 16 2 4))
  (run-list *r*)
  (dotimes (y 2)
    (dotimes (x 13)
      (let ((c (cond ((< x 6) #xFF0000E0) ((< x 10) #x0000FFE0) ((< x 12) #x00FF00E0) (t 0)))
            (z (cond ((< x 6) #x2000) ((< x 10) #x1000) ((< x 12) #x4000) (t #xFFFC))))
        (check-at "z colour" x y (px32 16 x y) c)
        (check-at "z" x y (mem-read 16 (+ +zb+ (* 2 (+ x (* 16 y))))) z))))
  (check "z-compress 3FFFFh" (z-compress #x3FFFF) #xFFFC)
  (check "z-decompress FFFCh" (z-decompress #xFFFC) #x3FFFF)
  (done "z: opaque, primitive depth" +fb+ (* 16 2 4))
  (done "z: the Z image" +zb+ (* 16 2 2)))

;;; ---- the list, TMEM, the tail --------------------------------------------------------------------

(defun calc-dxt (width bytes)
  "DxT as libultra's CALC_DXT: the reciprocal (1.11) of the 64-bit words of a texture row"
  (declare (type u32 width bytes))
  (let ((words (max 1 (truncate (* width bytes) 8))))
    (truncate (+ 2048 words -1) words)))

(defun case-load-block (size width height)
  "[AETHER64] check_load_block: a texture by Load Block, every texel read back through the
   texture unit (odd rows' halves swapped, RGBA32 split between the halves)"
  (declare (type u8 size) (type u32 width height))
  (let ((bpt (if (= size +siz-32+) 4 2)) (base #x8000))
    (dotimes (tt height)
      (dotimes (s width)
        (let ((a (+ base (* (+ (* tt width) s) bpt))))
          (if (= size +siz-32+)
              (mem-write 32 a (logior (ash (wrap 8 (+ (* s 16) 1)) 24) (ash (wrap 8 (+ (* tt 32) 2)) 16)
                                      (ash (wrap 8 (+ s (* tt 8) 3)) 8) #xFF))
              (mem-write 16 a (logior (ash (logand s 31) 11) (ash (logand tt 31) 6) (ash (logand (+ s tt) 31) 1) 1))))))
    (emit (c-tex-image +fmt-rgba+ size width base))
    (emit (c-set-tile +fmt-rgba+ size 0 0 7 0 0 0 0 0))
    (emit (c-set-tile +fmt-rgba+ size (truncate (+ (* width 2) 7) 8) 0 0 0 0 0 0 0))
    (emit (c-tile-cmd #x32 0 0 0 (* 4 (- width 1)) (* 4 (- height 1))))
    (emit (c-other-modes #x080000000000))
    (emit (c-tile-cmd #x33 7 0 0 (- (* width height) 1) (calc-dxt width bpt)))
    (run-list *r*)
    (let ((cc (px-cc (rdp-px *r*))) (bad 0))
      (declare (type u32 bad))
      (dotimes (tt height)
        (dotimes (s width)
          (tex-pipeline *r* 0 (* s 32) (* tt 32) 0 +cc-tex0+ +cc-tex0+)
          (let ((r (cc-ref cc +cc-tex0+ 0)) (g (cc-ref cc +cc-tex0+ 1)) (b (cc-ref cc +cc-tex0+ 2)) (a (cc-ref cc +cc-tex0+ 3)))
            (unless (if (= size +siz-32+)
                        (and (= r (wrap 8 (+ (* s 16) 1))) (= g (wrap 8 (+ (* tt 32) 2))) (= b (wrap 8 (+ s (* tt 8) 3))) (= a #xFF))
                        (and (= r (e5 (logand s 31))) (= g (e5 (logand tt 31))) (= b (e5 (logand (+ s tt) 31)))))
              (setq bad (+ bad 1))))))
      (check "load block texels wrong" bad 0)
      (host-write-string "load block ") (host-write-udec width) (host-write-string " x ")
      (host-write-udec height) (host-write-string (if (= size +siz-32+) " rgba32" " rgba16"))
      (host-newline))))

(defun case-list ()
  ;; [AETHER64] test_dp_current_never_rewinds: the address only goes forward; an END below
  ;; it runs nothing. A command split over two calls runs once complete.
  (let ((n (rdp-commands *r*)))
    (emit (c-sync-pipe)) (emit (c-sync-pipe))
    (check "current after two words" (run-list *r*) (+ +list+ 16))
    (check "commands run" (- (rdp-commands *r*) n) 2)
    (check "end below current" (rdp-process *r* (+ +list+ 16) 0 0) (+ +list+ 16))
    (check "nothing replayed" (- (rdp-commands *r*) n) 2)
    ;; a texture rectangle's two words in two calls
    (mem-write 64 +list+ (c-tex-rect 0 0 0 0 0 0)) (mem-write 64 (+ +list+ 8) 0)
    (rdp-process *r* +list+ (+ +list+ 8) 0)
    (check "half a command waits" (- (rdp-commands *r*) n) 2)
    (rdp-process *r* (+ +list+ 8) (+ +list+ 16) 0)
    (check "then runs" (- (rdp-commands *r*) n) 3)
    (check "words of a triangle with everything" (rdp-words (op #x0F)) 22)
    (host-write-string "command list") (host-newline)))

(defun case-tail ()
  ;; [AETHER64] test_env_color_reaches_last_pixels (snapper64, "RDP Rect No-Sync-Env 1C"): a
  ;; 20 x 2 rectangle, environment white, followed by red, green and blue: white for 17
  ;; pixels, then red, green, blue, and its second row all blue; with a Sync Pipe after the
  ;; rectangle it is white throughout (LLE)
  (dotimes (synced 2)
    (setup +fmt-rgba+ +siz-32+ 64 +no-dither+)
    (emit (c-combine 8 8 16 5 7 7 7 6))
    (emit (c-env-color #xFFFFFFFF))
    (emit (c-fill-rect (* 4 4) (* 4 2) (* 4 24) (* 4 4)))
    (when (= synced 1) (emit (c-sync-pipe)))
    (emit (c-env-color #xFF0000FF)) (emit (c-env-color #x00FF00FF)) (emit (c-env-color #x0000FFFF))
    (emit (c-sync-full))
    (run-list *r*)
    (dotimes (y 2)
      (dotimes (x 20)
        (let ((want (if (= synced 1)
                        #xFFFFFF
                        (cond ((or (= y 1) (= x 19)) #x0000FF) ((= x 18) #x00FF00) ((= x 17) #xFF0000)
                              (t #xFFFFFF)))))
          (check-at "tail" (+ x 4) (+ y 2) (ash (px32 64 (+ x 4) (+ y 2)) -8) want))))
    (check "tail: past the rectangle" (px32 64 24 2) 0)
    (done (if (= synced 1) "tail: synced" "tail: three env colours") (+ +fb+ (* 4 64 2)) (* 64 2 4))))

(defun case-spill ()
  ;; [AETHER64] test_span_past_row_end: a fill rectangle to x = 320 in a 320-pixel image runs
  ;; on into the next row's first pixel
  (clear-mem *r* +fb+ (* 320 2 2))
  (emit (c-other-modes +mode-fill+))
  (emit (c-color-image +fmt-rgba+ +siz-16+ 320 +fb+))
  (emit (c-scissor 0 0 (* 4 320) (* 4 240)))
  (emit (c-fill-color #xAAAAAAAA))
  (emit (c-fill-rect 0 0 (* 4 320) 0))
  (emit (c-sync-full))
  (run-list *r*)
  (check "spilled pixel" (px16 320 0 1) #xAAAA)
  (check "and no further" (px16 320 1 1) 0)
  (done "span past the row's end" +fb+ (* 320 2 2)))

(defun case-fill-triangle ()
  ;; a fill-mode triangle into a 32-bit image: its spans from the queue of masks (LLE,
  ;; snapper64's captures in [AETHER64]); the hash only
  (setup +fmt-rgba+ +siz-32+ 32 +mode-fill+)
  (emit (c-fill-color #x5A5AA5A5))
  ;; right major (the queue takes only those): XH 22.0 -0.25, XM 21.0 -2.5, XL 10.0 +2.5
  (emit (logior (op #x08) (field 40 32 14) (field 20 16 14) 2))
  (emit (logior (ash (ash 10 16) 32) (ash 5 15)))
  (emit (logior (ash (ash 22 16) 32) (wrap 32 (- (ash 1 14)))))
  (emit (logior (ash (ash 21 16) 32) (wrap 32 (- (ash 5 15)))))
  (emit (c-sync-full))
  (run-list *r*)
  (done "fill-mode triangle rgba32" +fb+ (* 32 11 4)))

(defun case-geom-derive ()
  ;; verify DEFINSN/DEFTEXFMT/*CLAMP9*-derived helpers in geom.lisp
  (let ((cm (c-combine2 6 7 14 6 0 6 0 7 1 6 15 7 6 7 6 7)))
    (check "cc-select c0 a" (rdp-cc-select cm 0 0) +cc-one+)
    (check "cc-select c0 b" (rdp-cc-select cm 0 1) +cc-k4+)
    (check "cc-select c0 c" (rdp-cc-select cm 0 2) +cc-prim-lod-frac+)
    (check "cc-select c0 ac" (rdp-cc-select cm 0 6) +cc-lod-frac+)
    (check "cc-select c1 c" (rdp-cc-select cm 1 2) +cc-k5+)
    (check "cc-select c1 ad" (rdp-cc-select cm 1 7) +cc-zero+))
  (check "clamp9 0" (rdp-cc-clamp9 0) 0)
  (check "clamp9 255" (rdp-cc-clamp9 255) 255)
  (check "clamp9 256" (rdp-cc-clamp9 256) 255)
  (check "clamp9 383" (rdp-cc-clamp9 383) 255)
  (check "clamp9 384" (rdp-cc-clamp9 384) 0)
  (check "clamp9 511" (rdp-cc-clamp9 511) 0)
  (check "pack abgr8" (rdp-pack-abgr8 #x12 #x34 #x56 #x78) #x78563412)
  (setf (rdp-ti-addr *r*) #x1000 (rdp-ti-width *r*) 16 (rdp-ti-size *r*) +siz-16+)
  (rdp-tmem-load-range *r* (c-tile-cmd #x34 0 0 8 32 28) 2)
  (check "tmem range a0" *rdp-tmem-a0* (+ #x1000 (* 2 32)))
  (check "tmem range a1" *rdp-tmem-a1* (+ #x1000 (* 8 32) 8))
  nil)

(declaim (notinline main)) ; hle.lisp loads this file for its cases and has its own
(define-entry main "main" ()
  (setq *bad* 0)
  (rdp-reset *r*)
  (case-geom-derive)
  (case-list)
  (case-fill)
  (case-rect)
  (case-shaded)
  (case-unshaded)
  (case-untextured)
  (case-formats)
  (case-yuv)
  (case-bilinear)
  (case-wrap)
  (case-copy)
  (case-blend)
  (case-2cycle)
  (case-dither)
  (case-z)
  (case-load-block +siz-16+ 8 6)
  (case-load-block +siz-32+ 8 6)
  (case-load-block +siz-32+ 32 32)
  (case-tail)
  (case-spill)
  (case-fill-triangle)
  (host-write-string "failed checks ") (host-write-udec *bad*) (host-newline)
  (host-write-string "commands ") (host-write-udec (rdp-commands *r*))
  (host-write-string ", pixels ") (host-write-udec (rdp-pixels *r*)) (host-newline))
#-ctil (main)
