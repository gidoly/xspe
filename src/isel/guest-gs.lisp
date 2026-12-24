;;;; guest-gs.lisp - the PS2 GS shaders in SX, shared by every SX sink (SPIR-V and grv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What draws is made of the GS's own rules (GS-BATCH, src/present/pixelbatch.lisp). The transfer, the picture, the CLUT's load,
;;;; the copy of pages and the layouts that these read by are written in SX (src/present/sx.lisp on Vulkan,
;;;; src/present/sxgrv.lisp on raw GPUs). The queue that calls them loads after this file (src/sys/ps2/gsqueue.lisp).

(defpackage :gsvk
  (:use :cl :core :isa.gs :present)
  (:export #:gsvk-open #:gsvk-open-p #:gsvk-upload-pages #:gsvk-draw #:gsvk-pages-of #:gsvk-drawn #:gsvk-declined
           #:gsvk-page-mark #:gsvk-pages-clear
           #:gsvk-declined-sampling #:gsvk-declined-targets #:gsvk-pages-needed #:gsvk-bands #:gsvk-paged #:gsvk-copied
           #:gsvk-near-p #:gsvk-near-kind-p #:gsvk-page-kind
           #:gsvk-drawn-x0 #:gsvk-drawn-y0 #:gsvk-drawn-x1 #:gsvk-drawn-y1 #:gsvk-drawn-fbp #:gsvk-drawn-fbw
           #:gsvk-drawn-fpsm #:gsvk-drawn-zbp #:gsvk-drawn-zpsm #:gsvk-drawn-z #:gsvk-xfer-begin #:gsvk-xfer-word #:gsvk-xfer-flush
           #:gsvk-xfer-active-p #:gsvk-xfer-pages #:gsvk-picture #:gsvk-picture-hash #:gsvk-picture-hash-later #:gsvk-hashes #:gsvk-hash-take
           #:gsvk-hashes-settle #:gsvk-read #:gsvk-read-older-pages #:gsvk-word #:gsvk-get-span
           #:gsvk-dispatches #:gsvk-clut-load #:gsvk-clut-loads #:gsvk-clut-read #:gsvk-clut-put
           #:gsvk-uploaded-pages #:gsvk-xfer-pixels #:gsvk-xfer-declined #:gsvk-flush #:gsvk-batches #:gsvk-batched
           #:gsvk-batch-why #:gsvk-xfer-dispatches #:gsvk-xfer-chunks
           #:gsvk-xfer-why
           #:gsvk-xfer-shader #:gsvk-picture-shader #:gsvk-clut-shader #:gsvk-copy-shader
           #:gs-batch-shader #:gs-batch-walk-shader #:gs-batch-match #:gs-batch-record #:*gs-batch-state* #:+gs-batch-state-words+
           #:gs-psm-kind #:gs-psm-z #:gs-psm-s #:gs-psm-shift #:gs-psm-mask
           #:+gx-rec-words+ #:+gx-row+ #:+gx-n+ #:+gx-row0+ #:+clut-row+ #:+clut-rows+
           #:+snap-row+ #:+psm-none+))

(in-package :gsvk)

;;; ---- the shaders' parameters (words of a block; :W and :H are raster.lisp's, set by its dispatch) ----

;; the transfer shader: where its bulk data's words, records and rows start (GSVK-XFER-SHADER)
(define-sx-params (96 :gx-words) :gx-recs :gx-rows)
;; the picture shader: each circuit's DISPFB (base, width, format, the display's corner) and what it reads;
;; the shown field's line (GS-DISPLAY-FIELD) and 1 when a field row is every other line (GS-DISPLAY-HALVES)
(define-sx-params (96 :gp-en1) :gp-en2 :gp-alpha :gp-mmod
                  :gp-bp1 :gp-bw1 :gp-kind1 :gp-z1 :gp-s1 :gp-shift1 :gp-mask1 :gp-c1 :gp-x1 :gp-y1
                  :gp-bp2 :gp-bw2 :gp-kind2 :gp-z2 :gp-s2 :gp-shift2 :gp-mask2 :gp-c2 :gp-x2 :gp-y2
                  :gp-field :gp-halves)
;; the copy of pages (GSVK-COPY-SHADER): the first row, and how many rows past it the copy's lie
(define-sx-params (96 :gk-row) :gk-to)
;; the CLUT load: CSM, the entries' buffer (layout kind, PSMCT16S's block order, the mask of an entry, base,
;; width), CSM2's first pixel, FOUR 1: 16 entries from BASE, else 256; the CLUT row it makes (ROW) and the one
;; it keeps the other entries of (PREV)
(define-sx-params (96 :gc-csm) :gc-kind :gc-s :gc-mask :gc-bp :gc-bw :gc-x :gc-y :gc-four :gc-base :gc-row
                  :gc-prev)

;;; ---- gs-swizzle: core's four layouts (texfmt.lisp), read in place by SX --------------------------------

;; A pixel of a buffer is a field of a word: KIND says which layout finds the word (0 the 32-bit one,
;; 1 the 16-bit one, 2 the 8-bit one, 3 the 4-bit one), SHIFT and MASK the field in it for kind 0
;; (PSMCT24's low 24 bits, PSMT8H's and PSMT4HL/HH's top bits); the other kinds take the bit it starts at
;; from the address. GS-PSM-KIND ... give a format's on the CPU side.
(declaim (type u32 *gs-bit*))
(defparameter *gs-bit* 0)    ; GS-PIXEL-WORD's second result: the id of the bit the field starts at

(defun gs-pixel-word (kind z s bp bw x y)
  "the word index of pixel (X, Y) (an id); *GS-BIT* is set to the id of the bit its field starts at"
  (declare (type u32 kind z s bp bw x y))
  (let* ((a32 (sx (texfmt-gs-addr32 bp bw x y z))) (a16 (sx (texfmt-gs-addr16 bp bw x y s z)))
         (a8 (sx (texfmt-gs-addr8 bp bw x y))) (a4 (sx (texfmt-gs-addr4 bp bw x y))))
    (setq *gs-bit* (sx (if (= kind 0) 0 (if (= kind 1) (shl (logand a16 1) 4) (if (= kind 2) (shl (logand a8 3) 3)
                                                                                 (shl (logand a4 7) 2))))))
    (sx (if (= kind 0) a32 (if (= kind 1) (lsr a16 1) (if (= kind 2) (lsr a8 2) (lsr a4 3)))))))

(defun gs-psm-kind (psm)
  "the layout format PSM's word is found by: 0 32-bit, 1 16-bit, 2 8-bit, 3 4-bit"
  (declare (type u8 psm))
  (case psm ((#x02 #x0A #x32 #x3A) 1) (#x13 2) (#x14 3) (t 0)))

;; A PSM the GS does not name (FRAME's six bits, ZBUF's four past #x30, TEX0's, BITBLTBUF's): the reference
;; reads and writes its pixels as the words of PSMCT32's layout (GS-READ-PIXEL's and GS-WRITE-PIXEL's other
;; case), and holds such a depth to 16 bits (GS-PIXEL). GS-STATE says it as d16 in the plain layout, which
;; no Z format has; the pair names it +PSM-NONE+ (one of those PSMs), so that every format a primitive may
;; name has its layout here.
(defconstant +psm-none+ #x3F)

(defun gs-psm-z (psm)
  "1 for the Z formats' layout (their blocks in another order)"
  (declare (type u8 psm))
  (case psm ((#x30 #x31 #x32 #x3A) 1) (t 0)))
(defun gs-psm-s (psm) (declare (type u8 psm)) (if (or (= psm #x0A) (= psm #x3A)) 1 0))

(defun gs-psm-shift (psm)
  "where a pixel of PSM starts in its word, for the 32-bit layout's formats"
  (declare (type u8 psm))
  (case psm ((#x1B #x24) 24) (#x2C 28) (t 0)))

(defun gs-psm-mask (psm)
  "the mask of a pixel of PSM, at bit 0"
  (declare (type u8 psm))
  (case psm ((#x01 #x31) #xFFFFFF) ((#x02 #x0A #x32 #x3A) #xFFFF) ((#x13 #x1B) #xFF) ((#x14 #x24 #x2C) #xF)
    (t #xFFFFFFFF)))

(defun gs-word-at (w)
  "the memory's word W (an id): (mem (w mod 1024) (w div 1024))"
  (declare (type u32 w))
  (sx (mem (logand w 1023) (lsr w 10))))

(defun gs-field-read (kind z s shift mask bp bw x y)
  "the stored bits of pixel (X, Y) of a buffer read through its layout (all ids)"
  (declare (type u32 kind z s shift mask bp bw x y))
  (let* ((word (gs-pixel-word kind z s bp bw x y)) (bit *gs-bit*))
    (sx (logand (lsr (gs-word-at word) (+ bit shift)) mask))))

;;; ---- the shaders ---------------------------------------------------------------------------------

(defconstant +gx-rec-words+ 16)  ; a chunk's record: the words below
(defconstant +gx-row+ 64)        ; invocations a row
;; a record's words: the destination's layout kind, Z, S, the field's shift and mask, the bits a pixel, its
;; base and width, the rectangle's corner and width, the chunk's first pixel P0 among the transfer's, the bit
;; of its first word that pixel starts at, its first word (its index among the words, 32-bit), its pixels,
;; and its first row
(defconstant +gx-n+ 14) (defconstant +gx-row0+ 15)

(defun gsvk-xfer-shader ()
  "host to local transfers, queued (GSVK-XFER-FLUSH, XQ-DISPATCH): row GY of the dispatch (of +GX-ROW+
   invocations) belongs to the chunk whose record number is word GY of the rows (:GX-ROWS); invocation K of
   that chunk's rows stores its pixel P0 + K, whose bits start at bit SBIT + K * BITS of the chunk's words"
  (sx-begin)
  (let* ((gx (sx-gid 0)) (gy (sx-gid 1))
         (row (sx (min gy (- (param :h) 1))))
         (rec (sx (+ (param :gx-recs) (* (up (+ (param :gx-rows) row)) (sx-const +gx-rec-words+)))))
         (k (sx (+ (* (- gy (up (+ rec (sx-const +gx-row0+)))) (sx-const +gx-row+)) gx)))
         (bits (sx (up (+ rec 5))))
         (pos (sx (+ (up (+ rec 12)) (* k bits))))
         (wi (sx (+ (param :gx-words) (up (+ rec 13)) (lsr pos 5))))
         (sh (sx (logand pos 31)))
         (w0 (sx (up wi))) (w1 (sx (up (+ wi 1))))
         (mask (sx (up (+ rec 4))))
         ;; a pixel across two words (24 bits); a shift by 32 is not defined: the second word only when needed
         (v (sx (logand (logior (lsr w0 sh) (if (= sh 0) 0 (shl w1 (- 32 sh)))) mask)))
         (i (sx (+ (up (+ rec 11)) k)))
         (tw (sx (up (+ rec 10))))
         (x (sx (logand (+ (up (+ rec 8)) (rem i tw)) 2047)))
         (y (sx (logand (+ (up (+ rec 9)) (truncate i tw)) 2047))))
    (let* ((word (gs-pixel-word (sx (up rec)) (sx (up (+ rec 1))) (sx (up (+ rec 2))) (sx (up (+ rec 6)))
                                (sx (up (+ rec 7))) x y))
           (bit *gs-bit*))
      (let* ((at (sx (+ bit (up (+ rec 3)))))
             (field (sx (shl mask at)))
             (merge (sx-when-begin (sx (and (< gx (sx-const +gx-row+)) (< gy (param :h))
                                            (< k (up (+ rec (sx-const +gx-n+)))))))))
        (sx-mem-and (sx (logand word 1023)) (sx (lsr word 10)) (sx (lognot field)))
        (sx-mem-or (sx (logand word 1023)) (sx (lsr word 10)) (sx (shl v at)))
        (sx-when-end merge))))
  (sx-end))

(defmacro cparam (one k1 k2)
  "the parameter K1 of circuit 1 (ONE true) or K2 of circuit 2, as an id"
  `(sx-param (sx-const (if ,one (sx-param-index ,k1) (sx-param-index ,k2)))))

(defun gs-circuit-color (n x y)
  "circuit N's (1 or 2) pixel (X, Y) as A8B8G8R8 (src/isa/gs/priv.lisp GS-CIRCUIT-PIXEL, GS-COLOR32)"
  (declare (type u8 n) (type u32 x y))
  (let* ((one (= n 1))
         (px (sx (logand (+ (cparam one :gp-x1 :gp-x2) x) 2047)))
         (py (sx (logand (+ (cparam one :gp-y1 :gp-y2) y) 2047))))
    (let* ((word (gs-pixel-word (cparam one :gp-kind1 :gp-kind2) (cparam one :gp-z1 :gp-z2) (cparam one :gp-s1 :gp-s2)
                                (cparam one :gp-bp1 :gp-bp2) (cparam one :gp-bw1 :gp-bw2) px py))
           (bit *gs-bit*))
      (let* ((v (sx (logand (lsr (gs-word-at word) (+ bit (cparam one :gp-shift1 :gp-shift2)))
                            (cparam one :gp-mask1 :gp-mask2))))
             ;; GS-COLOR32: C 1 a 16-bit colour widened, 2 a 24-bit one, 0 as it is
             (c (cparam one :gp-c1 :gp-c2))
             (c16 (sx (logior (shl (logand v 31) 3) (shl (logand (lsr v 5) 31) 11) (shl (logand (lsr v 10) 31) 19)
                              (if (= (logand v #x8000) 0) 0 #x80000000)))))
        (sx (if (= c 1) c16 (if (= c 2) (logand v #xFFFFFF) v)))))))

(defun gsvk-picture-shader ()
  "the picture: pixel (X, Y) of what the display circuits show (GS-DISPLAY-PIXEL), into the output image.
   Line Y reads the circuits' row GS-DISPLAY-ROW: (Y - min(Y, :GP-FIELD)) >> :GP-HALVES"
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1))
         (row (sx (lsr (- y (min y (param :gp-field))) (param :gp-halves))))
         (c1 (gs-circuit-color 1 x row)) (c2 (gs-circuit-color 2 x row))
         (en1 (sx (/= (param :gp-en1) 0))) (en2 (sx (/= (param :gp-en2) 0)))
         ;; both on: the merge by ALP (MMOD 1) or circuit 1's alpha, doubled and saturated
         (a (sx (min (* 2 (if (/= (param :gp-mmod) 0) (param :gp-alpha) (lsr c1 24))) 255)))
         (mr (sx (truncate (+ (* a (logand c1 255)) (* (- 255 a) (logand c2 255))) 255)))
         (mg (sx (truncate (+ (* a (logand (lsr c1 8) 255)) (* (- 255 a) (logand (lsr c2 8) 255))) 255)))
         (mb (sx (truncate (+ (* a (logand (lsr c1 16) 255)) (* (- 255 a) (logand (lsr c2 16) 255))) 255)))
         (one (sx (if en2 c2 (if en1 c1 0))))
         (both (sx (and en1 en2)))
         (r (sx (if both mr (logand one 255))))
         (g (sx (if both mg (logand (lsr one 8) 255))))
         (b (sx (if both mb (logand (lsr one 16) 255))))
         (merge (sx-when-begin (sx (and (< x (param :w)) (< y (param :h)))))))
    (sx-out-write x y r g b)
    (sx-when-end merge))
  (sx-end))

(defconstant +clut-row+ 1024)   ; the first row of the memory the GS's CLUT buffer is kept in
(defconstant +clut-rows+ 1024)  ; the ring of CLUT rows: rows 1024 to 2047, all the rows past the GS's words

(defun gsvk-clut-shader ()
  "a CLUT load (src/isa/gs/draw.lisp, GS-CLUT-LOAD) into a new CLUT row (:GC-ROW): invocation E makes entry E.
   The load's entry I is entry (:GC-BASE + I) mod 256, I below 16 (:GC-FOUR 1) or 256: it reads that
   entry's pixel, CSM1's 8 x 2 (a 4-bit texture's) or 16 x 16 block (8-bit indices with bits 3 and 4
   exchanged) from (0, 0), or CSM2's row from (:GC-X, :GC-Y). An entry the load does not make is the one of
   the CLUT row before (:GC-PREV), as the GS's CLUT buffer keeps it"
  (sx-begin)
  (let* ((e (sx-gid 0))
         (i (sx (logand (- e (param :gc-base)) 255)))
         (four (sx (= (param :gc-four) 1)))
         (k (sx (logior (logand i #xE7) (shl (logand i 8) 1) (lsr (logand i 16) 1))))
         (csm1 (sx (= (param :gc-csm) 0)))
         (x (sx (if csm1 (if four (logand i 7) (logand k 15)) (+ (param :gc-x) i))))
         (y (sx (if csm1 (if four (lsr i 3) (lsr k 4)) (param :gc-y))))
         (loaded (gs-field-read (sx (param :gc-kind)) (sx-const 0) (sx (param :gc-s)) (sx-const 0) (sx (param :gc-mask))
                                (sx (param :gc-bp)) (sx (param :gc-bw)) x y))
         (kept (sx (mem e (param :gc-prev))))
         (merge (sx-when-begin (sx (< e (param :w))))))
    (sx-mem-write e (sx (param :gc-row)) (sx (if (or (not four) (< i 16)) loaded kept)))
    (sx-when-end merge))
  (sx-end))

;;; ---- drawing: one shader of all that the rules of a row and of a pixel can be (src/isa/gs/prim.lisp, pixel.lisp) ----------
;;; GS-ROW-PROGRAM and GS-PIXEL-PROGRAM say which of these a primitive has, and in this order. Their floats are the graphics
;;; chip's: an fdiv of 2.5 ULP can put a value that is rounded down one apart (docs/gfx.md, "Exactness"). COVER, PLACE and SCISSOR keep a
;;; pixel that is not the primitive's; a texel comes from the row TEXELS on: 0 the GS's words, +SNAP-ROW+ their copy, which has
;;; whole pages, so that TEXEL is TEXEL-BEFORE too. The CLUT is the row CLUT, an entry a word.

(define-pixel-batch (gs-batch (g gsm))
  :programs ((core::gs-gs-row-nodes *gs-row-program*
              row (bound0 bound1 bound2) (value0) (value1 value2 value3 value4) (value5 value6) (weighed0 weighed1) (weighed2) (level))
             (core::gs-gs-pixel-nodes *gs-pixel-program*
              begin cover (:while keep)
              (weigh0) (weigh1) (weigh2) (stride) (depth) (gouraud) (shaded) (haze) (across) (down) (along) (project) (stretch)
              (place scissor) (:while keep) (scanmsk)
              (texsize texpoint clamp0 (texel :also (texel-before) :rows ((vram texels))) texa)
              (filter0 clamp1 (texel :also (texel-before) :rows ((vram texels))) texa
               filter1 clamp2 (texel :also (texel-before) :rows ((vram texels))) texa
               filter2 clamp3 (texel :also (texel-before) :rows ((vram texels))) texa filter3)
              (tfx) (fog) (atest) fload (date) (zload ztest) (plain) (pabe) (blend) (dither) colclamp (fba) (zstore) fstore))
  :x x :y y
  :given (texels clut)
  :memories ((vram :card 1024) (clut :card 1024 clut)))

(defconstant +snap-row+ 2048)  ; the first row of the copy of pages a primitive samples and writes (GSVK-COPY-PAGES)

(defun gsvk-copy-shader ()
  "rows :GK-ROW to :GK-ROW + :H - 1 of the GS's words (wrapped at 1024) to :GK-TO rows past them, a word an
   invocation"
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1)) (inv (sx (and (< x (param :w)) (< y (param :h)))))
         (r (sx (logand (+ (param :gk-row) y) 1023))) (m (sx-when-begin inv)))
    (sx-mem-write x (sx (+ r (param :gk-to))) (sx (mem x r)))
    (sx-when-end m))
  (sx-end))

