;;;; rtwbgrv.lisp - shared core:grv compute shader for RT writeback retile + format pack.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Converts linear render-target readback buffers (color, depth, or depth+stencil)
;;;; directly into Tegra 16B GOB block-linear (GM20B or T239) or linear pitch layout
;;;; in one 64-lane 1D compute dispatch using coalesced inverse-GOB gather stores:
;;;;   mode 0 (+rtwb-copy+):    identity 1/2/4/8/16 B/px copy + retile
;;;;   mode 1 (+rtwb-bswap32+): 32-bit byte-swap + retile
;;;;   mode 2 (+rtwb-bswap16+): 16-bit byte-swap + retile
;;;;   mode 3 (+rtwb-z32f-s8+): 8 B/px [f32 depth, u8 stencil] + retile
;;;;   mode 4 (+rtwb-s8-z24+):  4 B/px (z24 << 8) | s8 + retile
;;;;   mode 5 (+rtwb-z24-s8+):  4 B/px z24 | (s8 << 24) + retile
;;;;   mode 6 (+rtwb-z24-x8+):  4 B/px z24 + retile
;;;;
;;;; Parameter block at binding 1 (byte offset = push-constant param 0), words 0..15:
;;;;   0   w            surface width in pixels
;;;;   1   h            surface height in pixels
;;;;   2   src-word     first u32 word offset of linear primary/depth source in binding 1
;;;;   3   aux-word     first u32 word offset of linear stencil source in binding 1 (modes 3..5)
;;;;   4   dst-word     first u32 word offset of output buffer in binding 1
;;;;   5   wb           row width in bytes (block-linear gobs-x width, or linear pitch)
;;;;   6   bh           Tegra block height log2 (0..5), or 255 for linear pitch
;;;;   7   row-bytes    valid guest bytes per row (w * guest_bpp)
;;;;   8   mode         0..6 (+rtwb-*)
;;;;   9   flags        bit 0: depth-float (1 = IEEE f32 depth -> roundEven(clamp(d,0,1)*16777215.0))
;;;;                    bit 1: t239-gob (1 = T239 GOB bit-swap, 0 = GM20B)
;;;;                    bit 2: preserve-dst (1 = skip out-of-bounds stores)
;;;;   10  src-pitch-w  primary/depth source row pitch in u32 words
;;;;   11  aux-pitch-b  stencil source row pitch in bytes
;;;;   12  dst-words    total 32-bit output words (dst-bytes >> 2)
;;;;   13  src-max-w    inclusive max valid word index in binding 1 (clamps loads)
;;;;   14  grid-w       invocations per Y row (64 * gx)
;;;;   15  reserved     0
;;;;
;;;; Expressed once in core:grv (sxgrv.lisp) so Vulkan (grvspv -> spirv-val) and
;;;; DX12 (grvdxil cs_6_0 -> dxil.dll) compile from the exact same IR graph.

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+rtwb-copy+ +rtwb-bswap32+ +rtwb-bswap16+
            +rtwb-z32f-s8+ +rtwb-s8-z24+ +rtwb-z24-s8+ +rtwb-z24-x8+
            rtwbgrv-mode-of-zcode rtwbgrv-mode-of-xfm rtwbgrv-body)))

(defconstant +rtwb-copy+    0 "Identity 1/2/4/8/16 B/px copy + retile")
(defconstant +rtwb-bswap32+ 1 "32-bit byte-swap + retile")
(defconstant +rtwb-bswap16+ 2 "16-bit byte-swap + retile")
(defconstant +rtwb-z32f-s8+ 3 "8 B/px [f32 depth, u8 stencil] + retile")
(defconstant +rtwb-s8-z24+  4 "4 B/px (z24 << 8) | s8 + retile")
(defconstant +rtwb-z24-s8+  5 "4 B/px z24 | (s8 << 24) + retile")
(defconstant +rtwb-z24-x8+  6 "4 B/px z24 + retile")

(defun rtwbgrv-mode-of-zcode (zcode)
  "Map guest Maxwell depth/stencil format ZCODE to a +RTWB-* mode, or #xFFFFFFFF if unsupported."
  (declare (type u32 zcode))
  (case zcode
    (#x13 +rtwb-copy+)
    (#x0A +rtwb-copy+)
    (#x19 +rtwb-z32f-s8+)
    (#x14 +rtwb-s8-z24+)
    (#x16 +rtwb-z24-s8+)
    (#x15 +rtwb-z24-x8+)
    (otherwise #xFFFFFFFF)))

(defun rtwbgrv-mode-of-xfm (xfm bpp host-bpp)
  "Map color writeback transform XFM (0=copy, 2=bswap16, 4=bswap32) and BPP/HOST-BPP to +RTWB-*, or #xFFFFFFFF."
  (declare (type u32 xfm bpp host-bpp))
  (cond
    ((/= bpp host-bpp) #xFFFFFFFF)
    ((and (= xfm 0) (or (= bpp 1) (= bpp 2) (= bpp 4) (= bpp 8) (= bpp 16))) +rtwb-copy+)
    ((and (= xfm 4) (or (= bpp 4) (= bpp 8) (= bpp 16))) +rtwb-bswap32+)
    ((and (= xfm 2) (or (= bpp 2) (= bpp 4) (= bpp 8) (= bpp 16))) +rtwb-bswap16+)
    (t #xFFFFFFFF)))

(defun rtwbgrv-load-clamped (widx lim)
  "Load 32-bit word WIDX from binding 1, clamped to inclusive index LIM."
  (declare (type u32 widx lim))
  (sxg-param (sxg-node "select" (sxg-node "ult" widx lim) widx lim)))

(defun rtwbgrv-store (dst-word widx val)
  "Store 32-bit word VAL at binding 1 word (DST-WORD + WIDX)."
  (declare (type u32 dst-word widx val))
  (sxg-store 1 (sxg-node "add" (sxg-node "param" :imm 0)
                         (sxg-node "shl" (sxg-node "add" dst-word widx) (sxg-const 2)))
             val))

(defun rtwbgrv-load-stencil (aux-word aux-pitch-b y px lim)
  "Load u8 stencil byte for pixel (PX, Y) from linear stencil buffer at AUX-WORD."
  (declare (type u32 aux-word aux-pitch-b y px lim))
  (let* ((boff (sxg-node "add" (sxg-node "mul" y aux-pitch-b) px))
         (sw   (rtwbgrv-load-clamped (sxg-node "add" aux-word (sxg-node "shr" boff (sxg-const 2))) lim))
         (sh   (sxg-node "shl" (sxg-node "and" boff (sxg-const 3)) (sxg-const 3))))
    (declare (type u32 boff sw sh))
    (sxg-node "and" (sxg-node "shr" sw sh) (sxg-const #xFF))))

(defun rtwbgrv-body ()
  "Build the 64-lane 1D core:grv RT writeback retile+pack compute graph -> 1."
  (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
  (sxg-begin)
  (let* ((h          (sxg-param (sxg-const 1)))
         (src-word   (sxg-param (sxg-const 2)))
         (aux-word   (sxg-param (sxg-const 3)))
         (dst-word   (sxg-param (sxg-const 4)))
         (wb         (sxg-param (sxg-const 5)))
         (bh         (sxg-param (sxg-const 6)))
         (row-bytes  (sxg-param (sxg-const 7)))
         (mode       (sxg-param (sxg-const 8)))
         (flags      (sxg-param (sxg-const 9)))
         (src-pitch  (sxg-param (sxg-const 10)))
         (aux-pitch  (sxg-param (sxg-const 11)))
         (dst-words  (sxg-param (sxg-const 12)))
         (src-lim    (sxg-param (sxg-const 13)))
         (grid-w     (sxg-param (sxg-const 14)))
         (widx       (sxg-node "add" (sxg-gid 0) (sxg-node "mul" (sxg-gid 1) grid-w)))
         (m-out      (sxg-when-begin (sxg-node "ult" widx dst-words))))
    (declare (type u32 h src-word aux-word dst-word wb bh row-bytes mode flags
                   src-pitch aux-pitch dst-words src-lim grid-w widx m-out))
    ;; Inverse-GOB (or linear) coordinate mapping for output word WIDX
    (let* ((is-lin     (sxg-node "eq" bh (sxg-const 255)))
           (byte-off   (sxg-node "shl" widx (sxg-const 2)))
           (lin-wb     (sxg-node "select" (sxg-node "eq" wb (sxg-const 0)) (sxg-const 4) wb))
           (y-lin      (sxg-node "udiv" byte-off lin-wb))
           (x-lin      (sxg-node "sub" byte-off (sxg-node "mul" y-lin lin-wb)))
           (bhc        (sxg-node "select" is-lin (sxg-const 0) (sxg-node "and" bh (sxg-const 7))))
           (gob-idx    (sxg-node "shr" widx (sxg-const 7)))
           (in-gob     (sxg-node "shl" (sxg-node "and" widx (sxg-const 127)) (sxg-const 2)))
           (is-t239    (sxg-node "ne" (sxg-node "and" flags (sxg-const 2)) (sxg-const 0)))
           (xg-gm      (sxg-node "or"
                                 (sxg-node "shr" (sxg-node "and" in-gob (sxg-const 256)) (sxg-const 3))
                                 (sxg-node "or"
                                           (sxg-node "shr" (sxg-node "and" in-gob (sxg-const 32)) (sxg-const 1))
                                           (sxg-node "and" in-gob (sxg-const 15)))))
           (yg-gm      (sxg-node "or"
                                 (sxg-node "shr" (sxg-node "and" in-gob (sxg-const 192)) (sxg-const 5))
                                 (sxg-node "shr" (sxg-node "and" in-gob (sxg-const 16)) (sxg-const 4))))
           (xg-t2      (sxg-node "or"
                                 (sxg-node "shr" (sxg-node "and" in-gob (sxg-const 256)) (sxg-const 3))
                                 (sxg-node "or"
                                           (sxg-node "shr" (sxg-node "and" in-gob (sxg-const 64)) (sxg-const 2))
                                           (sxg-node "and" in-gob (sxg-const 15)))))
           (yg-t2      (sxg-node "or"
                                 (sxg-node "shr" (sxg-node "and" in-gob (sxg-const 128)) (sxg-const 5))
                                 (sxg-node "shr" (sxg-node "and" in-gob (sxg-const 48)) (sxg-const 4))))
           (xg         (sxg-node "select" is-t239 xg-t2 xg-gm))
           (yg         (sxg-node "select" is-t239 yg-t2 yg-gm))
           (gx-raw     (sxg-node "shr" (sxg-node "add" wb (sxg-const 63)) (sxg-const 6)))
           (gobs-x     (sxg-node "select" (sxg-node "eq" gx-raw (sxg-const 0)) (sxg-const 1) gx-raw))
           (blk-rgobs  (sxg-node "shl" gobs-x bhc))
           (blk-row    (sxg-node "udiv" gob-idx blk-rgobs))
           (rem-gob    (sxg-node "sub" gob-idx (sxg-node "mul" blk-row blk-rgobs)))
           (gx-blk     (sxg-node "shr" rem-gob bhc))
           (bh-mask    (sxg-node "sub" (sxg-node "shl" (sxg-const 1) bhc) (sxg-const 1)))
           (gy-in-blk  (sxg-node "and" rem-gob bh-mask))
           (x-bl       (sxg-node "or" (sxg-node "shl" gx-blk (sxg-const 6)) xg))
           (y-bl       (sxg-node "or" (sxg-node "shl" (sxg-node "or" (sxg-node "shl" blk-row bhc) gy-in-blk) (sxg-const 3)) yg))
           (x-byte     (sxg-node "select" is-lin x-lin x-bl))
           (y          (sxg-node "select" is-lin y-lin y-bl))
           (in-x       (sxg-node "ult" x-byte row-bytes))
           (in-y       (sxg-node "ult" y h))
           (in-ok      (sxg-node "select" in-x (sxg-node "select" in-y (sxg-const 1) (sxg-const 0)) (sxg-const 0))))
      (declare (type u32 is-lin byte-off lin-wb y-lin x-lin bhc gob-idx in-gob is-t239
                     xg-gm yg-gm xg-t2 yg-t2 xg yg gx-raw gobs-x blk-rgobs blk-row
                     rem-gob gx-blk bh-mask gy-in-blk x-bl y-bl x-byte y in-x in-y in-ok))
      ;; Out-of-bounds padding words: write 0 unless preserve-dst (flags bit 2) is set
      (let ((m-pad (sxg-when-begin (sxg-node "eq" in-ok (sxg-const 0)))))
        (declare (type u32 m-pad))
        (let ((m-clr (sxg-when-begin (sxg-node "eq" (sxg-node "and" flags (sxg-const 4)) (sxg-const 0)))))
          (declare (type u32 m-clr))
          (rtwbgrv-store dst-word widx (sxg-const 0))
          (sxg-when-end m-clr))
        (sxg-when-end m-pad))
      ;; In-bounds words
      (let ((m-in (sxg-when-begin (sxg-node "ne" in-ok (sxg-const 0)))))
        (declare (type u32 m-in))
        ;; Modes 0..2: identity copy / bswap32 / bswap16
        (let ((m-col (sxg-when-begin (sxg-node "ult" mode (sxg-const +rtwb-z32f-s8+)))))
          (declare (type u32 m-col))
          (let* ((sw      (sxg-node "add" src-word
                                    (sxg-node "add" (sxg-node "mul" y src-pitch)
                                              (sxg-node "shr" x-byte (sxg-const 2)))))
                 (v       (rtwbgrv-load-clamped sw src-lim))
                 (rem-b   (sxg-node "sub" row-bytes x-byte))
                 (part-m  (sxg-node "sub" (sxg-node "shl" (sxg-const 1)
                                                    (sxg-node "shl" (sxg-node "and" rem-b (sxg-const 3)) (sxg-const 3)))
                                    (sxg-const 1)))
                 (mask    (sxg-node "select" (sxg-node "ult" rem-b (sxg-const 4)) part-m (sxg-const #xFFFFFFFF)))
                 (bs32    (sxg-node "or"
                                    (sxg-node "or"
                                              (sxg-node "shl" (sxg-node "and" v (sxg-const #xFF)) (sxg-const 24))
                                              (sxg-node "shl" (sxg-node "and" v (sxg-const #xFF00)) (sxg-const 8)))
                                    (sxg-node "or"
                                              (sxg-node "and" (sxg-node "shr" v (sxg-const 8)) (sxg-const #xFF00))
                                              (sxg-node "shr" v (sxg-const 24)))))
                 (bs16    (sxg-node "or"
                                    (sxg-node "shl" (sxg-node "and" v (sxg-const #x00FF00FF)) (sxg-const 8))
                                    (sxg-node "and" (sxg-node "shr" v (sxg-const 8)) (sxg-const #x00FF00FF))))
                 (val-raw (sxg-node "select" (sxg-node "eq" mode (sxg-const +rtwb-bswap32+)) bs32
                                    (sxg-node "select" (sxg-node "eq" mode (sxg-const +rtwb-bswap16+)) bs16 v)))
                 (out-v   (sxg-node "and" val-raw mask)))
            (declare (type u32 sw v rem-b part-m mask bs32 bs16 val-raw out-v))
            (rtwbgrv-store dst-word widx out-v))
          (sxg-when-end m-col))
        ;; Mode 3: Z32F_S8 (8 B/px: word 0 = f32 depth, word 1 = zero-extended u8 stencil)
        (let ((m-z32 (sxg-when-begin (sxg-node "eq" mode (sxg-const +rtwb-z32f-s8+)))))
          (declare (type u32 m-z32))
          (let* ((px   (sxg-node "shr" x-byte (sxg-const 3)))
                 (half (sxg-node "and" (sxg-node "shr" x-byte (sxg-const 2)) (sxg-const 1))))
            (declare (type u32 px half))
            (let ((mh0 (sxg-when-begin (sxg-node "eq" half (sxg-const 0)))))
              (declare (type u32 mh0))
              (let ((dw (rtwbgrv-load-clamped (sxg-node "add" src-word (sxg-node "add" (sxg-node "mul" y src-pitch) px))
                                              src-lim)))
                (declare (type u32 dw))
                (rtwbgrv-store dst-word widx dw))
              (sxg-when-end mh0))
            (let ((mh1 (sxg-when-begin (sxg-node "ne" half (sxg-const 0)))))
              (declare (type u32 mh1))
              (let ((s (rtwbgrv-load-stencil aux-word aux-pitch y px src-lim)))
                (declare (type u32 s))
                (rtwbgrv-store dst-word widx s))
              (sxg-when-end mh1)))
          (sxg-when-end m-z32))
        ;; Modes 4..6: S8_Z24 / Z24_S8 / Z24_X8 (4 B/px)
        (let ((m-z24 (sxg-when-begin (sxg-node "ult" (sxg-const +rtwb-z32f-s8+) mode))))
          (declare (type u32 m-z24))
          (let* ((px      (sxg-node "shr" x-byte (sxg-const 2)))
                 (d-w     (rtwbgrv-load-clamped (sxg-node "add" src-word (sxg-node "add" (sxg-node "mul" y src-pitch) px))
                                                src-lim))
                 (c0      (sxg-const #x00000000))
                 (c1      (sxg-const #x3F800000))
                 (c24     (sxg-const #x4B7FFFFF))
                 (clamped (sxg-node "fmin2" (sxg-node "fmax2" c0 d-w) c1))
                 (scaled  (sxg-node "fmul" clamped c24))
                 (z-flt   (sxg-node "and" (sxg-node "f2u" (sxg-node "fround" scaled)) (sxg-const #xFFFFFF)))
                 (z-int   (sxg-node "and" d-w (sxg-const #xFFFFFF)))
                 (z       (sxg-node "select" (sxg-node "ne" (sxg-node "and" flags (sxg-const 1)) (sxg-const 0))
                                    z-flt z-int)))
            (declare (type u32 px d-w c0 c1 c24 clamped scaled z-flt z-int z))
            ;; Mode 6: Z24_X8 skips stencil load
            (let ((mx8 (sxg-when-begin (sxg-node "eq" mode (sxg-const +rtwb-z24-x8+)))))
              (declare (type u32 mx8))
              (rtwbgrv-store dst-word widx z)
              (sxg-when-end mx8))
            ;; Modes 4..5: S8_Z24 / Z24_S8
            (let ((ms8 (sxg-when-begin (sxg-node "ne" mode (sxg-const +rtwb-z24-x8+)))))
              (declare (type u32 ms8))
              (let* ((s       (rtwbgrv-load-stencil aux-word aux-pitch y px src-lim))
                     (p-s8z24 (sxg-node "or" (sxg-node "shl" z (sxg-const 8)) s))
                     (p-z24s8 (sxg-node "or" z (sxg-node "shl" s (sxg-const 24))))
                     (packed  (sxg-node "select" (sxg-node "eq" mode (sxg-const +rtwb-s8-z24+)) p-s8z24 p-z24s8)))
                (declare (type u32 s p-s8z24 p-z24s8 packed))
                (rtwbgrv-store dst-word widx packed))
              (sxg-when-end ms8)))
          (sxg-when-end m-z24))
        (sxg-when-end m-in)))
    (sxg-when-end m-out))
  (sxg-end)
  1)
