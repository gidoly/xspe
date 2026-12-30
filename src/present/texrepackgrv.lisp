;;;; texrepackgrv.lisp - shared core:grv compute shader for texture format repack & stencil extraction.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Offloads texture format repacks (vk-repack / mxt-xfm / D24S8 depth unpack) and
;;;; depth/stencil stencil-byte extraction (D24S8 / S8D24 / D32FS8) from CPU loops onto
;;;; one shared 64-lane 1D core:grv compute shader compiled via grvspv (Vulkan) and
;;;; grvdxil cs_6_0 (DX12):
;;;;   mode 0 (+texrepack-stencil4+):  extract u8 stencil byte at st-off from 4 B/px (4 px / u32 word)
;;;;   mode 1 (+texrepack-stencil8+):  extract u8 stencil byte at st-off from 8 B/px (4 px / u32 word)
;;;;   mode 2 (+texrepack-ds-s8z24+):  extract 24-bit depth from S8_Z24: (w >> 8) & #xFFFFFF
;;;;   mode 3 (+texrepack-ds-z24+):    extract 24-bit depth from Z24_S8/Z24_X8: w & #xFFFFFF
;;;;   mode 4 (+texrepack-bswap32+):   4 B/px 32-bit byte-swap
;;;;   mode 5 (+texrepack-bswap16+):   2 B/px 16-bit byte-swap (2 px / u32 word)
;;;;   mode 6 (+texrepack-rgb8-rgba8+): 3 B/px R8G8B8 -> 4 B/px R8G8B8A8 (A = #xFF)
;;;;   mode 7 (+texrepack-rgba-bgra+): 4 B/px R<->B swap (RGBA8 <-> BGRA8)
;;;;
;;;; Parameter block at binding 1 (byte offset = push-constant param 0), words 0..15:
;;;;   0   w           width in pixels
;;;;   1   h           height in pixels
;;;;   2   d           depth slices (>= 1)
;;;;   3   src-word    first u32 word offset of source bytes in binding 1
;;;;   4   dst-word    first u32 word offset of destination words in binding 1
;;;;   5   src-wb      guest row width in bytes (block-linear gobs-x width, or linear pitch)
;;;;   6   bh          Tegra block height log2 (0..5), or 255 for linear pitch
;;;;   7   bd          Tegra block depth log2 (0..5)
;;;;   8   mode        0..7 (+texrepack-*)
;;;;   9   flags       bit 0: t239-gob (1 = T239, 0 = GM20B); bits 8..11: st-off (0..7)
;;;;   10  dst-pitch-w destination row pitch in u32 words (tight or 256B-aligned for DX12)
;;;;   11  out-words   total output u32 words (dst-pitch-w * h * d)
;;;;   12  src-lim     inclusive max valid word index in binding 1 (clamps loads)
;;;;   13  grid-w      invocations per Y row (64 * gx)
;;;;   14  src-rows    full slice height in rows (block-linear block-rows / linear slice stride)
;;;;   15  reserved    0

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+texrepack-stencil4+ +texrepack-stencil8+
            +texrepack-ds-s8z24+ +texrepack-ds-z24+
            +texrepack-bswap32+ +texrepack-bswap16+
            +texrepack-rgb8-rgba8+ +texrepack-rgba-bgra+
            texrepackgrv-ds-mode-of-comps texrepackgrv-body)))

(defconstant +texrepack-stencil4+   0 "Extract u8 stencil from 4 B/px D24S8/S8D24 (4 px/word)")
(defconstant +texrepack-stencil8+   1 "Extract u8 stencil from 8 B/px D32FS8 (4 px/word)")
(defconstant +texrepack-ds-s8z24+   2 "Unpack S8_Z24 -> 24-bit depth in low bits")
(defconstant +texrepack-ds-z24+     3 "Unpack Z24_S8/Z24_X8 -> 24-bit depth in low bits")
(defconstant +texrepack-bswap32+    4 "4 B/px 32-bit byte-swap")
(defconstant +texrepack-bswap16+    5 "2 B/px 16-bit byte-swap (2 px/word)")
(defconstant +texrepack-rgb8-rgba8+ 6 "3 B/px R8G8B8 -> 4 B/px R8G8B8A8 (A=#xFF)")
(defconstant +texrepack-rgba-bgra+  7 "4 B/px R<->B channel swap")

(defun texrepackgrv-ds-mode-of-comps (comps)
  "Map TIC COMPONENTS code COMPS to a +TEXREPACK-DS-* mode, or #xFFFFFFFF if none."
  (declare (type u32 comps))
  (case comps
    (#x29 +texrepack-ds-s8z24+)
    ((#x2A #x2B) +texrepack-ds-z24+)
    (otherwise #xFFFFFFFF)))

(defun texrepackgrv-load-clamped (widx lim)
  "Load 32-bit word WIDX from binding 1, clamped to inclusive index LIM."
  (declare (type u32 widx lim))
  (sxg-param (sxg-node "select" (sxg-node "ult" widx lim) widx lim)))

(defun texrepackgrv-read-byte (src-word boff lim)
  "Load byte at byte offset BOFF from source plane starting at SRC-WORD."
  (declare (type u32 src-word boff lim))
  (let* ((widx (sxg-node "add" src-word (sxg-node "shr" boff (sxg-const 2))))
         (w    (texrepackgrv-load-clamped widx lim))
         (sh   (sxg-node "shl" (sxg-node "and" boff (sxg-const 3)) (sxg-const 3))))
    (declare (type u32 widx w sh))
    (sxg-node "and" (sxg-node "shr" w sh) (sxg-const #xFF))))

(defun texrepackgrv-src-off (x-byte y z src-wb src-rows bh bd is-t239)
  "Compute guest byte offset for (X-BYTE, Y, Z) in linear (BH==255) or Tegra 2D/3D block-linear."
  (declare (type u32 x-byte y z src-wb src-rows bh bd is-t239))
  (let* ((is-lin    (sxg-node "eq" bh (sxg-const 255)))
         (lin       (sxg-node "add" (sxg-node "mul" (sxg-node "add" (sxg-node "mul" z src-rows) y) src-wb) x-byte))
         (bhc       (sxg-node "select" is-lin (sxg-const 0) (sxg-node "and" bh (sxg-const 7))))
         (bdc       (sxg-node "select" is-lin (sxg-const 0) (sxg-node "and" bd (sxg-const 7))))
         (gx-gm     (sxg-node "or"
                              (sxg-node "shl" (sxg-node "and" x-byte (sxg-const 32)) (sxg-const 3))
                              (sxg-node "or"
                                        (sxg-node "shl" (sxg-node "and" x-byte (sxg-const 16)) (sxg-const 1))
                                        (sxg-node "and" x-byte (sxg-const 15)))))
         (gy-gm     (sxg-node "or"
                              (sxg-node "shl" (sxg-node "shr" (sxg-node "and" y (sxg-const 7)) (sxg-const 1)) (sxg-const 6))
                              (sxg-node "shl" (sxg-node "and" y (sxg-const 1)) (sxg-const 4))))
         (gx-t2     (sxg-node "or"
                              (sxg-node "shl" (sxg-node "and" x-byte (sxg-const 32)) (sxg-const 3))
                              (sxg-node "or"
                                        (sxg-node "shl" (sxg-node "and" x-byte (sxg-const 16)) (sxg-const 2))
                                        (sxg-node "and" x-byte (sxg-const 15)))))
         (gy-t2     (sxg-node "or"
                              (sxg-node "shl" (sxg-node "and" y (sxg-const 4)) (sxg-const 5))
                              (sxg-node "shl" (sxg-node "and" y (sxg-const 3)) (sxg-const 4))))
         (gx-in     (sxg-node "select" is-t239 gx-t2 gx-gm))
         (gy-in     (sxg-node "select" is-t239 gy-t2 gy-gm))
         (bx        (sxg-node "add" (sxg-node "shl" (sxg-node "shr" x-byte (sxg-const 6))
                                              (sxg-node "add" (sxg-const 9) (sxg-node "add" bhc bdc)))
                              gx-in))
         (gy        (sxg-node "shr" y (sxg-const 3)))
         (gobs-x    (sxg-node "shr" (sxg-node "add" src-wb (sxg-const 63)) (sxg-const 6)))
         (bh-m1     (sxg-node "sub" (sxg-node "shl" (sxg-const 1) bhc) (sxg-const 1)))
         (bd-m1     (sxg-node "sub" (sxg-node "shl" (sxg-const 1) bdc) (sxg-const 1)))
         (blk-rows  (sxg-node "shr" (sxg-node "add" (sxg-node "shr" (sxg-node "add" src-rows (sxg-const 7)) (sxg-const 3))
                                              bh-m1)
                              bhc))
         (blk-sz    (sxg-node "shl" (sxg-const 512) (sxg-node "add" bhc bdc)))
         (in-blk    (sxg-node "shl" (sxg-node "add" (sxg-node "shl" (sxg-node "and" z bd-m1) bhc)
                                              (sxg-node "and" gy bh-m1))
                              (sxg-const 9)))
         (slab-row  (sxg-node "add" (sxg-node "mul" (sxg-node "shr" z bdc) blk-rows)
                              (sxg-node "shr" gy bhc)))
         (bl        (sxg-node "add" (sxg-node "add" bx (sxg-node "mul" (sxg-node "mul" slab-row gobs-x) blk-sz))
                              (sxg-node "add" in-blk gy-in))))
    (declare (type u32 is-lin lin bhc bdc gx-gm gy-gm gx-t2 gy-t2 gx-in gy-in bx gy gobs-x
                   bh-m1 bd-m1 blk-rows blk-sz in-blk slab-row bl))
    (sxg-node "select" is-lin lin bl)))

(defun texrepackgrv-store (dst-word widx val)
  "Store 32-bit word VAL at binding 1 word (DST-WORD + WIDX)."
  (declare (type u32 dst-word widx val))
  (sxg-store 1 (sxg-node "add" (sxg-node "param" :imm 0)
                         (sxg-node "shl" (sxg-node "add" dst-word widx) (sxg-const 2)))
             val))

(defun texrepackgrv-body ()
  "Build the 64-lane 1D core:grv texture repack & stencil extraction compute graph -> 1."
  (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
  (sxg-begin)
  (let* ((w          (sxg-param (sxg-const 0)))
         (h          (sxg-param (sxg-const 1)))
         (src-word   (sxg-param (sxg-const 3)))
         (dst-word   (sxg-param (sxg-const 4)))
         (src-wb     (sxg-param (sxg-const 5)))
         (bh         (sxg-param (sxg-const 6)))
         (bd         (sxg-param (sxg-const 7)))
         (mode       (sxg-param (sxg-const 8)))
         (flags      (sxg-param (sxg-const 9)))
         (dst-pw     (sxg-param (sxg-const 10)))
         (out-words  (sxg-param (sxg-const 11)))
         (src-lim    (sxg-param (sxg-const 12)))
         (grid-w     (sxg-param (sxg-const 13)))
         (src-rows   (sxg-param (sxg-const 14)))
         (widx       (sxg-node "add" (sxg-gid 0) (sxg-node "mul" (sxg-gid 1) grid-w)))
         (m-out      (sxg-when-begin (sxg-node "ult" widx out-words))))
    (declare (type u32 w h src-word dst-word src-wb bh bd mode flags dst-pw out-words src-lim grid-w src-rows widx m-out))
    (let* ((pw-safe  (sxg-node "select" (sxg-node "eq" dst-pw (sxg-const 0)) (sxg-const 1) dst-pw))
           (row-tot  (sxg-node "udiv" widx pw-safe))
           (xw       (sxg-node "sub" widx (sxg-node "mul" row-tot pw-safe)))
           (h-safe   (sxg-node "select" (sxg-node "eq" h (sxg-const 0)) (sxg-const 1) h))
           (z        (sxg-node "udiv" row-tot h-safe))
           (y        (sxg-node "sub" row-tot (sxg-node "mul" z h-safe)))
           (is-t239  (sxg-node "ne" (sxg-node "and" flags (sxg-const 1)) (sxg-const 0)))
           (st-off   (sxg-node "and" (sxg-node "shr" flags (sxg-const 8)) (sxg-const 15))))
      (declare (type u32 pw-safe row-tot xw h-safe z y is-t239 st-off))
      ;; Modes 0..1: Stencil extraction (4 B/px or 8 B/px -> 4 u8 stencil bytes packed into 1 u32 word)
      (let ((m-st (sxg-when-begin (sxg-node "ult" mode (sxg-const +texrepack-ds-s8z24+)))))
        (declare (type u32 m-st))
        (let* ((x0  (sxg-node "shl" xw (sxg-const 2)))
               (bsh (sxg-node "select" (sxg-node "eq" mode (sxg-const +texrepack-stencil4+)) (sxg-const 2) (sxg-const 3)))
               (acc (sxg-const 0)))
          (declare (type u32 x0 bsh acc))
          (dotimes (k 4)
            (let* ((xk   (sxg-node "add" x0 (sxg-const k)))
                   (in-x (sxg-node "ult" xk w))
                   (xb   (sxg-node "shl" (sxg-node "select" in-x xk (sxg-const 0)) bsh))
                   (off  (sxg-node "add" (texrepackgrv-src-off xb y z src-wb src-rows bh bd is-t239) st-off))
                   (b    (sxg-node "select" in-x (texrepackgrv-read-byte src-word off src-lim) (sxg-const 0))))
              (declare (type u32 xk in-x xb off b))
              (setq acc (sxg-node "or" acc (sxg-node "shl" b (sxg-const (* k 8)))))))
          (texrepackgrv-store dst-word widx acc))
        (sxg-when-end m-st))
      ;; Modes 2..4 & 7: 4 B/px -> 4 B/px (DS S8_Z24, DS Z24, BSWAP32, RGBA<->BGRA)
      (let ((m-4b (sxg-when-begin (sxg-node "ne"
                                            (sxg-node "select"
                                                      (sxg-node "eq" mode (sxg-const +texrepack-ds-s8z24+)) (sxg-const 1)
                                                      (sxg-node "select"
                                                                (sxg-node "eq" mode (sxg-const +texrepack-ds-z24+)) (sxg-const 1)
                                                                (sxg-node "select"
                                                                          (sxg-node "eq" mode (sxg-const +texrepack-bswap32+)) (sxg-const 1)
                                                                          (sxg-node "select"
                                                                                    (sxg-node "eq" mode (sxg-const +texrepack-rgba-bgra+))
                                                                                    (sxg-const 1) (sxg-const 0)))))
                                            (sxg-const 0)))))
        (declare (type u32 m-4b))
        (let ((m-in (sxg-when-begin (sxg-node "ult" xw w))))
          (declare (type u32 m-in))
          (let* ((off   (texrepackgrv-src-off (sxg-node "shl" xw (sxg-const 2)) y z src-wb src-rows bh bd is-t239))
                 (raw   (texrepackgrv-load-clamped (sxg-node "add" src-word (sxg-node "shr" off (sxg-const 2))) src-lim))
                 (v-s8z (sxg-node "and" (sxg-node "shr" raw (sxg-const 8)) (sxg-const #xFFFFFF)))
                 (v-z24 (sxg-node "and" raw (sxg-const #xFFFFFF)))
                 (v-bs  (sxg-node "or"
                                  (sxg-node "or"
                                            (sxg-node "shl" (sxg-node "and" raw (sxg-const #xFF)) (sxg-const 24))
                                            (sxg-node "shl" (sxg-node "and" raw (sxg-const #xFF00)) (sxg-const 8)))
                                  (sxg-node "or"
                                            (sxg-node "and" (sxg-node "shr" raw (sxg-const 8)) (sxg-const #xFF00))
                                            (sxg-node "shr" raw (sxg-const 24)))))
                 (v-rb  (sxg-node "or"
                                  (sxg-node "and" raw (sxg-const #xFF00FF00))
                                  (sxg-node "or"
                                            (sxg-node "shl" (sxg-node "and" raw (sxg-const #xFF)) (sxg-const 16))
                                            (sxg-node "and" (sxg-node "shr" raw (sxg-const 16)) (sxg-const #xFF)))))
                 (out-v (sxg-node "select" (sxg-node "eq" mode (sxg-const +texrepack-ds-s8z24+)) v-s8z
                                  (sxg-node "select" (sxg-node "eq" mode (sxg-const +texrepack-ds-z24+)) v-z24
                                            (sxg-node "select" (sxg-node "eq" mode (sxg-const +texrepack-bswap32+)) v-bs v-rb)))))
            (declare (type u32 off raw v-s8z v-z24 v-bs v-rb out-v))
            (texrepackgrv-store dst-word widx out-v))
          (sxg-when-end m-in))
        (sxg-when-end m-4b))
      ;; Mode 5: 2 B/px 16-bit byte-swap (2 pixels per u32 word)
      (let ((m-16 (sxg-when-begin (sxg-node "eq" mode (sxg-const +texrepack-bswap16+)))))
        (declare (type u32 m-16))
        (let* ((x0  (sxg-node "shl" xw (sxg-const 1)))
               (acc (sxg-const 0)))
          (declare (type u32 x0 acc))
          (dotimes (k 2)
            (let* ((xk   (sxg-node "add" x0 (sxg-const k)))
                   (in-x (sxg-node "ult" xk w))
                   (xb   (sxg-node "shl" (sxg-node "select" in-x xk (sxg-const 0)) (sxg-const 1)))
                   (off  (texrepackgrv-src-off xb y z src-wb src-rows bh bd is-t239))
                   (b0   (texrepackgrv-read-byte src-word off src-lim))
                   (b1   (texrepackgrv-read-byte src-word (sxg-node "add" off (sxg-const 1)) src-lim))
                   (sw16 (sxg-node "select" in-x (sxg-node "or" (sxg-node "shl" b0 (sxg-const 8)) b1) (sxg-const 0))))
              (declare (type u32 xk in-x xb off b0 b1 sw16))
              (setq acc (sxg-node "or" acc (sxg-node "shl" sw16 (sxg-const (* k 16)))))))
          (texrepackgrv-store dst-word widx acc))
        (sxg-when-end m-16))
      ;; Mode 6: 3 B/px R8G8B8 -> 4 B/px R8G8B8A8 (A = #xFF)
      (let ((m-24 (sxg-when-begin (sxg-node "eq" mode (sxg-const +texrepack-rgb8-rgba8+)))))
        (declare (type u32 m-24))
        (let ((m-in (sxg-when-begin (sxg-node "ult" xw w))))
          (declare (type u32 m-in))
          (let* ((xb  (sxg-node "mul" xw (sxg-const 3)))
                 (off0 (texrepackgrv-src-off xb y z src-wb src-rows bh bd is-t239))
                 (off1 (texrepackgrv-src-off (sxg-node "add" xb (sxg-const 1)) y z src-wb src-rows bh bd is-t239))
                 (off2 (texrepackgrv-src-off (sxg-node "add" xb (sxg-const 2)) y z src-wb src-rows bh bd is-t239))
                 (r    (texrepackgrv-read-byte src-word off0 src-lim))
                 (g    (texrepackgrv-read-byte src-word off1 src-lim))
                 (b    (texrepackgrv-read-byte src-word off2 src-lim))
                 (rgba (sxg-node "or" (sxg-const #xFF000000)
                                 (sxg-node "or" r
                                           (sxg-node "or" (sxg-node "shl" g (sxg-const 8))
                                                     (sxg-node "shl" b (sxg-const 16)))))))
            (declare (type u32 xb off0 off1 off2 r g b rgba))
            (texrepackgrv-store dst-word widx rgba))
          (sxg-when-end m-in))
        (sxg-when-end m-24)))
    (sxg-when-end m-out))
  (sxg-end)
  1)
