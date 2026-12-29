;;;; gob.lisp - the block linear layout: GOBs, blocks, and the offset of a byte of a surface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/texture/blocklinear.h (gob_x_offset,
;;;; gob_y_offset, bl_gobs_x, bl_block_rows, bl_block_size), src/nx/gpu/gpu.c
;;;; (bl_x, bl_yz, bl_offset), src/nx/gpu/maxwell/gob.h and
;;;; docs/layers/gpu/blocklinear.md ([SCARLETNX]), which are ported from Eden
;;;; (src/video_core/textures/decoders.h and decoders.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2025 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; The GPU keeps most surfaces in its block linear layout. Its tile is
;;;; the GOB (group of bytes): 64 bytes by 8 rows, 512 bytes. In a GOB,
;;;; the offset of byte X of row Y interleaves their bits:
;;;;
;;;;   offset bit  8 7 6 5 4 3 2 1 0
;;;;   from        x5 y2 y1 x4 y0 x3 x2 x1 x0
;;;;
;;;; so 16 bytes of a row lie next to each other (Eden's SWIZZLE_X_BITS
;;;; 0b100101111 and SWIZZLE_Y_BITS 0b011010000). GOBs make blocks of
;;;; 2^BH GOBs down and 2^BD slices deep (BH and BD 0 to 5: the class
;;;; headers' ONE_GOB to THIRTYTWO_GOBS). In a block, the GOBs go top to
;;;; bottom, then slice by slice. Blocks go across a row of blocks (the
;;;; GOBs across a row of the surface), then down the slab of 2^BD slices,
;;;; then slab after slab. A surface is whole blocks: its width rounds up
;;;; to a GOB, its height to a block.
;;;;
;;;; A byte's offset is the sum of an x part and a (y, z) part, as in
;;;; ScarletNX's bl_x and bl_yz, so that the engines can work out a row's
;;;; base once and add each column's part.
;;;;
;;;; The functions are lane functions (core DEFLANE): their bodies are kept
;;;; as data, so the presenter's detile shader (src/present/detile.lisp) is
;;;; written from MX-BL-OFFSET itself, with no second description of the
;;;; layout.
;;;;
;;;; On the Switch 2 (the T239's GA10F, model ga10f), bits 5 and 6 of the
;;;; offset in a GOB swap ([SCARLETNX] docs/platforms/nx/ounce.md and
;;;; src/nx/gpu/texture/blocklinear.h, g_gob_native; Eden's native_tiling):
;;;;
;;;;   offset bit  8 7 6 5 4 3 2 1 0
;;;;   from        x5 y2 x4 y1 y0 x3 x2 x1 x0
;;;;
;;;; The choice is resolved at transpile time by MX-MODEL-CASE around the
;;;; two DEFLANEs, so *SHADE-LANES* and the detile shader (detile.lisp) take
;;;; the model's own form directly, with no run-time test.

(in-package :dev.gpu.nvgpu)

(defconstant +gob-size-x+ 64)           ; the bytes of a GOB's row
(defconstant +gob-size-y+ 8)            ; its rows
(defconstant +gob-size+ 512)
(defconstant +gob-block-log2-max+ 5)    ; a block is at most 32 GOBs high or deep

(declaim (inline mx-gob-x mx-gob-y mx-bl-gobs-x mx-bl-block-rows mx-bl-block-size mx-bl-x))
(mx-model-case
  (:ga10f
   (deflane mx-gob-x (x)
     "where byte X of a GOB's row goes in the T239 GOB (x's bits 0 to 5; bits 5 and 6 swapped from GM20B)"
     (declare (type (unsigned-byte 32) x))
     (logior (ash (logand x 32) 3) (ash (logand x 16) 2) (logand x 15)))
   (deflane mx-gob-y (y)
     "where row Y of a GOB goes in the T239 GOB (y's bits 0 to 2; bits 5 and 6 swapped from GM20B)"
     (declare (type (unsigned-byte 32) y))
     (logior (ash (logand y 4) 5) (ash (logand y 3) 4))))
  (t
   (deflane mx-gob-x (x)
     "where byte X of a GOB's row goes in the GOB (x's bits 0 to 5)"
     (declare (type (unsigned-byte 32) x))
     (logior (ash (logand x 32) 3) (ash (logand x 16) 1) (logand x 15)))
   (deflane mx-gob-y (y)
     "where row Y of a GOB goes in the GOB (y's bits 0 to 2)"
     (declare (type (unsigned-byte 32) y))
     (logior (ash (ash (logand y 7) -1) 6) (ash (logand y 1) 4)))))

(deflane mx-bl-gobs-x (wb)
  "the GOBs across a row WB bytes wide"
  (declare (type (unsigned-byte 32) wb))
  (ash (+ wb (- +gob-size-x+ 1)) -6))

(deflane mx-bl-block-rows (h bh)
  "the rows of blocks 2^BH GOBs high in a slice H rows high"
  (declare (type (unsigned-byte 32) h bh))
  (ash (+ (ash (+ h (- +gob-size-y+ 1)) -3) (- (ash 1 bh) 1)) (- bh)))

(deflane mx-bl-block-size (bh bd)
  "the bytes of a block 2^BH GOBs high and 2^BD deep"
  (declare (type (unsigned-byte 32) bh bd))
  (ash +gob-size+ (+ bh bd)))

(deflane mx-bl-x (x bh bd)
  "the x part of byte X's offset: its block's column, and its place in its GOB's row"
  (declare (type (unsigned-byte 32) x bh bd))
  (+ (ash (ash x -6) (+ 9 bh bd)) (mx-gob-x x)))

(deflane mx-bl-yz (y z wb h bh bd)
  "the (y, z) part of the offset of row Y of slice Z, in a surface WB bytes wide and H rows high: Z's slab, the row of
   blocks Y's GOB row falls in, the GOB's place in its block (slice Z mod 2^BD, then GOB row mod 2^BH) and the row's
   place in its GOB"
  (declare (type (unsigned-byte 32) y z wb h bh bd))
  (let* ((gy (ash y -3))
         (in-block (ash (+ (ash (logand z (- (ash 1 bd) 1)) bh) (logand gy (- (ash 1 bh) 1))) 9)))
    (declare (type (unsigned-byte 32) gy) (type (unsigned-byte 64) in-block))
    (wrap 64 (+ (* (+ (* (ash z (- bd)) (mx-bl-block-rows h bh)) (ash gy (- bh))) (mx-bl-gobs-x wb)
                   (mx-bl-block-size bh bd))
                in-block (mx-gob-y y)))))

(deflane mx-bl-offset (x y z wb h bh bd)
  "the offset of byte X of row Y of slice Z of a block linear surface WB bytes wide and H rows high, in blocks of
   2^BH GOBs down and 2^BD slices deep"
  (declare (type (unsigned-byte 32) x y z wb h bh bd))
  (wrap 64 (+ (mx-bl-x x bh bd) (mx-bl-yz y z wb h bh bd))))

(defun mx-mip-bh (bh rows level)
  "the block height (log2 GOBs) of LEVEL, ROWS rows of blocks high, of a texture of BH: halved while the level is low.
   Level 0 too, whatever the header says (seen on a GTX 1050 and a GTX 1060, nvrm_place3d_hw)"
  (declare (type (unsigned-byte 32) bh rows level) (ignorable level))
  (gfx-bl-level-bh rows bh))

(defun mx-mip-bd (bd depth level)
  "the block depth (log2 GOBs) of LEVEL, DEPTH slices deep, of a texture of BD: halved as the height is, level 0's too
   (seen on a GTX 1050 and a GTX 1060, nvrm_place3d_hw)"
  (declare (type (unsigned-byte 32) bd depth level) (ignorable level))
  (gfx-bl-level-bd depth bd 0))

(defun mx-bl-size (wb h d bh bd)
  "the bytes of a surface WB bytes wide, H rows high and D slices deep: whole blocks, whole slabs"
  (declare (type (unsigned-byte 32) wb h d bh bd))
  (* (mx-bl-gobs-x wb) (mx-bl-block-rows h bh) (mx-bl-block-size bh bd) (ash (+ d (- (ash 1 bd) 1)) (- bd))))

(defun mx-band-step (window bl has-fmt dec-kind tx-mode lw lh lwb lrows lbh fmt-bh out-bpp host-bpp)
  "Choose Y-band height in block-rows for a 2D level; returns (step | gather-flag << 31), or 0 if 1 band cannot fit."
  (declare (type (unsigned-byte 32) dec-kind tx-mode lw lh lwb lrows lbh fmt-bh out-bpp host-bpp)
           (type (unsigned-byte 64) window))
  (let ((lw64 lw) (lwb64 lwb) (out64 out-bpp) (host64 host-bpp)
        (bc7-p (and (/= dec-kind 0) (= out-bpp 1))))
    (declare (type (unsigned-byte 64) lw64 lwb64 out64 host64))
    (flet ((fits-whole (r)
             (declare (type (unsigned-byte 32) r))
             (let* ((rr (min lrows r))
                    (bh-tex (min lh (* rr fmt-bh)))
                    (r64 rr) (h64 bh-tex)
                    (bsz (if bl (mx-bl-size lwb rr 1 lbh 0) (* lwb64 r64)))
                    (blin (* lwb64 r64))
                    (bdec (if bc7-p
                              (* (the (unsigned-byte 64) (floor (+ lw 3) 4)) (floor (+ bh-tex 3) 4) 16)
                              (* lw64 h64 out64)))
                    (brep (* lw64 h64 host64)))
               (declare (type (unsigned-byte 32) rr bh-tex)
                        (type (unsigned-byte 64) r64 h64 bsz blin bdec brep))
               (gfx-detile-region-band-fits-p window bl has-fmt dec-kind tx-mode bsz blin bdec brep)))
           (fits-gob (r)
             (declare (type (unsigned-byte 32) r))
             (let* ((rr (min lrows r))
                    (bh-tex (min lh (* rr fmt-bh)))
                    (r64 rr) (h64 bh-tex)
                    (bsz (mx-bl-size lwb rr 1 0 0))
                    (blin (* lwb64 r64))
                    (bdec (if bc7-p
                              (* (the (unsigned-byte 64) (floor (+ lw 3) 4)) (floor (+ bh-tex 3) 4) 16)
                              (* lw64 h64 out64)))
                    (brep (* lw64 h64 host64)))
               (declare (type (unsigned-byte 32) rr bh-tex)
                        (type (unsigned-byte 64) r64 h64 bsz blin bdec brep))
               (gfx-detile-region-band-fits-p window t has-fmt dec-kind tx-mode bsz blin bdec brep))))
      (cond
        ((not bl)
         (let ((step (min lrows (max 1 (floor (+ lrows 63) 64)))))
           (declare (type (unsigned-byte 32) step))
           (when (< step 256) (setq step (min lrows 256)))
           (if bc7-p
               (let ((align (cond ((= (logand fmt-bh 3) 0) 1)
                                  ((= (logand fmt-bh 1) 0) 2)
                                  (t 4))))
                 (declare (type (unsigned-byte 32) align))
                 (when (> align 1)
                   (setq step (min lrows (* (max 1 (floor (+ step (- align 1)) align)) align))))
                 (loop while (and (> step align) (not (fits-whole step)))
                       do (let ((half (* (max 1 (floor (ash step -1) align)) align)))
                            (declare (type (unsigned-byte 32) half))
                            (setq step (if (< half step) half (- step align)))))
                 (if (and (fits-whole step)
                          (or (= step lrows) (= (logand (* step fmt-bh) 3) 0)))
                     step 0))
               (progn
                 (loop while (and (> step 1) (not (fits-whole step)))
                       do (setq step (ash step -1)))
                 (if (fits-whole step) step 0)))))
        ((= tx-mode 0)
         (let ((unit (ash 8 lbh)))
           (declare (type (unsigned-byte 32) unit))
           (if (fits-whole unit)
               (let ((step unit))
                 (declare (type (unsigned-byte 32) step))
                 (loop while (and (< step lrows) (<= (* 2 step) lrows) (fits-whole (* 2 step)))
                       do (setq step (* 2 step)))
                 step)
               (if (fits-gob 8)
                   (let ((step 8))
                     (declare (type (unsigned-byte 32) step))
                     (loop while (and (< step lrows) (<= (* 2 step) lrows) (fits-gob (* 2 step)))
                           do (setq step (* 2 step)))
                     (logior step #x80000000))
                   0))))
        (t
         (let ((step (min lrows 256)))
           (declare (type (unsigned-byte 32) step))
           (loop while (and (> step 1) (not (fits-gob step)))
                 do (setq step (ash step -1)))
           (if (fits-gob step) (logior step #x80000000) 0)))))))

(defmacro mx-stage-bl-gob-rows (put-fn dst-at gva wb bh gy0 ngobs)
  "Gather NGOBS GOB-rows starting at GY0 from a 2D bd=0 block-linear surface into bh=0 layout at DST-AT via PUT-FN."
  (let ((da (gensym "DA")) (gv (gensym "GV")) (w (gensym "WB")) (b (gensym "BH"))
        (y0 (gensym "GY0")) (ng (gensym "NG"))
        (gobs-x (gensym "GX")) (block-bytes (gensym "BB")) (gx64 (gensym "GX64"))
        (bb64 (gensym "BB64")) (row-blk (gensym "RBB")) (bh-mask (gensym "BHM"))
        (g (gensym "G")) (gy (gensym "GY")) (by (gensym "BY")) (gl (gensym "GL"))
        (by64 (gensym "BY64")) (gl64 (gensym "GL64")) (row-base (gensym "RBASE"))
        (dst-row (gensym "DROW")) (bx (gensym "BX")) (bx64 (gensym "BX64")))
    `(let* ((,da ,dst-at) (,gv ,gva) (,w ,wb) (,b ,bh) (,y0 ,gy0) (,ng ,ngobs)
            (,gobs-x (mx-bl-gobs-x ,w))
            (,block-bytes (ash 512 ,b))
            (,gx64 ,gobs-x) (,bb64 ,block-bytes)
            (,row-blk (* ,gx64 ,bb64))
            (,bh-mask (- (ash 1 ,b) 1)))
       (declare (type (unsigned-byte 32) ,da ,w ,b ,y0 ,ng ,gobs-x ,block-bytes ,bh-mask)
                (type (unsigned-byte 64) ,gv ,gx64 ,bb64 ,row-blk))
       (dotimes (,g ,ng)
         (let* ((,gy (+ ,y0 ,g))
                (,by (ash ,gy (- ,b)))
                (,gl (logand ,gy ,bh-mask))
                (,by64 ,by) (,gl64 ,gl)
                (,row-base (wrap 64 (+ ,gv (* ,by64 ,row-blk) (* ,gl64 512))))
                (,dst-row (+ ,da (* ,g ,gobs-x 512))))
           (declare (type (unsigned-byte 32) ,gy ,by ,gl ,dst-row)
                    (type (unsigned-byte 64) ,by64 ,gl64 ,row-base))
           (dotimes (,bx ,gobs-x)
             (let ((,bx64 ,bx))
               (declare (type (unsigned-byte 64) ,bx64))
               (,put-fn (+ ,dst-row (* ,bx 512))
                        (wrap 64 (+ ,row-base (* ,bx64 ,bb64)))
                        512)))))
       nil)))

(defmacro mx-stage-bl-slice (put-fn dst-at gva slice-size wb rows bh bd z)
  "Stage block-linear slice Z into upload offset DST-AT as a 1-slice bd=0 block-linear surface via PUT-FN."
  (let ((da (gensym "DA")) (gv (gensym "GV")) (ssz (gensym "SSZ")) (w (gensym "WB"))
        (r (gensym "ROWS")) (b (gensym "BH")) (d (gensym "BD")) (zv (gensym "Z"))
        (z64 (gensym "Z64")) (gobs-x (gensym "GX")) (block-rows (gensym "BR"))
        (slice-blk (gensym "SBB")) (blk-sz (gensym "BSZ")) (gx64 (gensym "GX64"))
        (br64 (gensym "BR64")) (bs64 (gensym "BS64")) (sb64 (gensym "SB64"))
        (slab-bytes (gensym "SLAB")) (z-slab (gensym "ZSLAB")) (z-local (gensym "ZLOC"))
        (zs64 (gensym "ZS64")) (zl64 (gensym "ZL64")) (slab-base (gensym "SBASE"))
        (nblocks (gensym "NBLK")) (bi (gensym "BI")) (b64 (gensym "B64")))
    `(let ((,da ,dst-at) (,gv ,gva) (,ssz ,slice-size) (,w ,wb) (,r ,rows) (,b ,bh) (,d ,bd) (,zv ,z))
       (declare (type (unsigned-byte 32) ,da ,w ,r ,b ,d ,zv)
                (type (unsigned-byte 64) ,gv ,ssz))
       (if (= ,d 0)
           (let ((,z64 ,zv))
             (declare (type (unsigned-byte 64) ,z64))
             (,put-fn ,da (wrap 64 (+ ,gv (* ,z64 ,ssz))) (wrap 32 ,ssz)))
           (let* ((,gobs-x (mx-bl-gobs-x ,w))
                  (,block-rows (mx-bl-block-rows ,r ,b))
                  (,slice-blk (ash 512 ,b))
                  (,blk-sz (ash ,slice-blk ,d))
                  (,gx64 ,gobs-x) (,br64 ,block-rows) (,bs64 ,blk-sz) (,sb64 ,slice-blk)
                  (,slab-bytes (* ,gx64 ,br64 ,bs64))
                  (,z-slab (ash ,zv (- ,d)))
                  (,z-local (logand ,zv (- (ash 1 ,d) 1)))
                  (,zs64 ,z-slab) (,zl64 ,z-local)
                  (,slab-base (wrap 64 (+ ,gv (* ,zs64 ,slab-bytes))))
                  (,nblocks (* ,gobs-x ,block-rows)))
             (declare (type (unsigned-byte 32) ,gobs-x ,block-rows ,slice-blk ,blk-sz ,z-slab ,z-local ,nblocks)
                      (type (unsigned-byte 64) ,gx64 ,br64 ,bs64 ,sb64 ,slab-bytes ,zs64 ,zl64 ,slab-base))
             (dotimes (,bi ,nblocks)
               (let ((,b64 ,bi))
                 (declare (type (unsigned-byte 64) ,b64))
                 (,put-fn (+ ,da (* ,bi ,slice-blk))
                          (wrap 64 (+ ,slab-base (* ,b64 ,bs64) (* ,zl64 ,sb64)))
                          ,slice-blk)))))
       nil)))
