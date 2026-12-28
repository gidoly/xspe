;;;; present.lisp - the 3DS PICA200 wired to the guest-agnostic presenter layer (src/present/vkgfx.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Translates PICA200 triangle batches, 8x8-tiled colour/depth coherence, and mipmapped/cube
;;;; texture decodes into guest-agnostic present:present-vkgfx-* calls (zero Vulkan code here).

(in-package :present)

(defconstant +pv-rgba8+ 37)
(defconstant +pv-target-code+ #x17100)

(defun pv-target-bytes (p i)
  "memory byte footprint of target slot I"
  (declare (type present p) (type u32 i))
  (let* ((image (aref (pr-target-image p) i))
         (f (if (< image (present-max-images)) (aref (vgx-fmt *vkgfx*) image) 0))
         (bpp (if (>= f #x100) (isa.pica:pica-depth-bytes (- f #x100)) (isa.pica:pica-pixel-bytes f))))
    (declare (type u32 image f bpp))
    (* (aref (pr-target-width p) i) (aref (pr-target-height p) i) (max bpp 1))))

(defun pv-write-back-depth (p i)
  "write back depth target slot I into PICA physical memory (8x8 tiles, preserving stencil byte)"
  (declare (type present p) (type u32 i))
  (let* ((image (aref (pr-target-image p) i)) (w (aref (pr-target-width p) i))
         (address (wrap 32 (aref (pr-target-address p) i))) (n (- (aref (vgx-fmt *vkgfx*) image) #x100))
         (bpp (isa.pica:pica-depth-bytes n)))
    (declare (type u32 image w address n bpp))
    (unless (= bpp 0)
      (present-vkgfx-writeback-depth-pixels (*vkgfx* p i (+ #x17200 n) (isa.pica:pica-depth-bits n) x y v)
        (isa.pica:pica-write-bytes (wrap 32 (+ address (isa.pica:pica-tile8-offset x y w bpp))) (min bpp 3) v))))
  nil)

(defun pv-load-depth (p image address w h n)
  "load stale depth target IMAGE from PICA physical memory -> 1 or 0"
  (declare (type present p) (type u32 image address w h n))
  (let ((bpp (isa.pica:pica-depth-bytes n)) (bits (isa.pica:pica-depth-bits n)))
    (declare (type u32 bpp bits))
    (if (= bpp 0) 0
        (present-vkgfx-load-depth-pixels (*vkgfx* p image (+ #x17200 n) w h bits x y)
          (ldb (byte bits 0) (isa.pica:pica-read-bytes (wrap 32 (+ address (isa.pica:pica-tile8-offset x y w bpp))) bpp))))))

(defun pv-write-back (p i)
  "write back colour target slot I into PICA physical memory (8x8 tiles)"
  (declare (type present p) (type u32 i))
  (let* ((image (aref (pr-target-image p) i)) (w (aref (pr-target-width p) i))
         (address (wrap 32 (aref (pr-target-address p) i))) (n (aref (vgx-fmt *vkgfx*) image))
         (bpp (isa.pica:pica-pixel-bytes n)))
    (declare (type u32 image w address n bpp))
    (unless (= bpp 0)
      (present-vkgfx-writeback-color-pixels (*vkgfx* p i x y rgba)
        (isa.pica:pica-write-bytes (wrap 32 (+ address (isa.pica:pica-tile8-offset x y w bpp))) bpp
                                   (isa.pica:pica-pixel-encode n rgba)))))
  nil)

(defun pv-load-target (p image address w h n)
  "load stale colour target IMAGE from PICA physical memory -> 1 or 0"
  (declare (type present p) (type u32 image address w h n))
  (let ((bpp (isa.pica:pica-pixel-bytes n)))
    (declare (type u32 bpp))
    (if (= bpp 0) 0
        (present-vkgfx-load-color-pixels (*vkgfx* p image w h x y)
          (isa.pica:pica-pixel-decode n (isa.pica:pica-read-bytes (wrap 32 (+ address (isa.pica:pica-tile8-offset x y w bpp))) bpp))))))

(defun present-pica-sync (pa bytes)
  "write back dirty PICA targets overlapping [PA, PA+BYTES) and flush pending draws"
  (declare (type u32 pa bytes))
  (present-vkgfx-sync-targets (*vkgfx* pa bytes p i image (pv-target-bytes p i))
    (if (< (aref (vgx-fmt *vkgfx*) image) #x100) (pv-write-back p i) (pv-write-back-depth p i)))
  nil)

(defun pv-texture-image (p g u)
  "decode and cache PICA texture unit U -> image handle or 0"
  (declare (type present p) (type gfx g) (type u8 u))
  (let* ((c (vgx-pc *vkgfx*)) (address (wrap 32 (gfx-ref g texture u address)))
         (n (- (gfx-ref g texture u format) #x17000))
         (w (gfx-ref g texture u width)) (h (gfx-ref g texture u height))
         (levels (isa.pica:pica-levels w h (gfx-ref g texture u levels)))
         (bytes (isa.pica:pica-level-offset n w h levels))
         (cube (if (and (= u 0) (= (gfx-ref g texture u kind) (gfx-code texture-kind cube))) 1 0))
         (layers (if (= cube 1) 6 1))
         (key (logior n (ash w 8) (ash h 20) (ash levels 32) (ash cube 40))))
    (declare (type u32 address n w h levels bytes cube layers) (type u64 key))
    (when (or (> n 13) (= w 0) (= h 0) (> w 1024) (> h 1024) (= bytes 0)) (return-from pv-texture-image 0))
    (macrolet ((dec (im)
                 `(present-vkgfx-decode-tex-levels (*vkgfx* p ,im w h levels layers f k x y lw lh)
                    (isa.pica:pica-texel (wrap 32 (+ (isa.pica:pica-face g address f) (isa.pica:pica-level-offset n w h k)))
                                         lw n x y))))
      (pair-texture-ensure
        (c p address key (+ (pr-frames p) 1) image slot
         :format +pv-rgba8+ :w w :h h :layers layers :levels levels :flags cube
         :hash-form (isa.pica:pica-texture-hashes g address bytes layers)
         :on-upload-hit (when (= (dec image) 0) (setf (aref (pc-tex-hash c) slot) 0))
         :on-upload-new (when (= (dec image) 0)
                          (setf (aref (pc-tex-address c) slot) 0 (aref (pc-tex-key c) slot) 0)
                          (return-from pv-texture-image 0)))))))

(defun present-pica-draw (g b)
  "draw PICA200 triangle batch B with derived state (PG-GFX) through the guest-agnostic presenter"
  (declare (type isa.pica:pica-gpu g) (type isa.pica:pica-batch b))
  (when (< (isa.pica:pb-count b) 3) (return-from present-pica-draw nil))
  (let* ((vx *vkgfx*) (gfx (isa.pica:pg-gfx g)) (w (gfx-ref gfx pass width)) (h (gfx-ref gfx pass height))
         (n (- (gfx-ref gfx color-target 0 format) #x17100))
         (caddr (wrap 32 (gfx-ref gfx attachment 0 address)))
         (daddr (wrap 32 (gfx-ref gfx depth-attachment address)))
         (dn (- (gfx-ref gfx depth-target format) #x17200))
         (cimg 0) (dimg 0) (clear-depth 0) (fill 0))
    (declare (type u32 w h n caddr daddr dn cimg dimg clear-depth) (type u64 fill))
    (present-vkgfx-draw-vb
      (vx gfx p pg :vp-limit 4096.0 :vp-flip t
       :pre-pass-form
       (progn
         (when (or (> n 4) (= w 0) (= h 0)) (return-from present-pica-draw (present-vkgfx-skip vx p 4)))
         (setf (gfx-ref gfx color-target 0 format) +pv-target-code+)
         (unless (= caddr 0)
           (setq cimg (present-target p caddr w h +pv-target-code+))
           (present-vkgfx-note-target vx cimg n)
           (when (and (/= cimg 0) (< cimg (present-max-images)) (= (aref (vgx-stale vx) cimg) 1))
             (setf (aref (vgx-stale vx) cimg) 0) (pv-load-target p cimg caddr w h n)))
         (unless (or (= daddr 0) (> dn 3))
           (setq dimg (present-target p daddr w h (gfx-ref gfx depth-target format)))
           (present-vkgfx-note-target vx dimg (+ #x100 dn))
           (when (and (/= dimg 0) (< dimg (present-max-images)) (= (aref (vgx-stale vx) dimg) 1))
             (setf (aref (vgx-stale vx) dimg) 0)
             (setq fill (isa.pica:pica-depth-fill daddr dn)
                   clear-depth (if (= (pv-load-depth p dimg daddr w h dn) 1) (if (= dn 3) 2 0) 1)))))
       :vs-handle (progn (when (= (vgx-vs-slot vx) 0) (setf (vgx-vs-slot vx) (present-vkgfx-env-module vx p gfx 0)))
                         (if (= (vgx-vs-slot vx) 0) 0 (pair-module-at (vgx-pc vx) (- (vgx-vs-slot vx) 1))))
       :fs-handle (let ((s (present-vkgfx-env-module vx p gfx 1)))
                    (if (= s 0) 0 (pair-module-at (vgx-pc vx) (- s 1))))
       :prepare-textures (present-vkgfx-prepare-env-textures (vx p gfx 3 u)
                           (isa.pica:pica-levels (gfx-ref gfx texture u width) (gfx-ref gfx texture u height) (gfx-ref gfx texture u levels))
                           (pv-texture-image p gfx u))
       :stage-data (present-env-stage-data p gfx (isa.pica:pg-lut-light g) (isa.pica:pg-lut-proctex g))
       :vertex-offset-form (present-env-upload-vertices p (isa.pica:pb-words b) (* (isa.pica:pb-count b) isa.pica:+pica-vertex-words+))
       :clear-form (when (and (/= clear-depth 0) (/= (pr-pass-depth p) 0))
                     (present-clear-pass-rect p (logior (if (= clear-depth 1) 2 0) (if (= dn 3) 4 0)) 0 0.0 0.0 0.0 0.0
                                              (min 1.0 (max 0.0 (bits-f32 (ldb (byte 32 0) fill)))) (ldb (byte 8 32) fill) 0 0 w h))
       :vertex-input-form (progn (present-env-vertex-input pg isa.pica:+pica-vertex-words+) 0)
       :patch-pipeline (setf (gfx-ref pg raster depth-negative-one) 0)
       :vp-x (gfx-ref gfx viewport 0 x)
       :vp-y (- (float h 1.0) (+ (gfx-ref gfx viewport 0 y) (gfx-ref gfx viewport 0 height)))
       :vp-w (gfx-ref gfx viewport 0 width) :vp-h (gfx-ref gfx viewport 0 height)
       :vp-min-d (min 1.0 (max 0.0 (gfx-ref gfx viewport 0 min-depth)))
       :vp-max-d (min 1.0 (max 0.0 (gfx-ref gfx viewport 0 max-depth)))
       :sc-x (min (gfx-ref gfx scissor 0 x) (pr-pass-width p))
       :sc-y (min (let ((sy (gfx-ref gfx scissor 0 y)) (sh (gfx-ref gfx scissor 0 height)))
                    (if (> (+ sy sh) h) 0 (- h (+ sy sh))))
                  (pr-pass-height p))
       :sc-w (min (gfx-ref gfx scissor 0 width) (- (pr-pass-width p) (min (gfx-ref gfx scissor 0 x) (pr-pass-width p))))
       :sc-h (min (gfx-ref gfx scissor 0 height)
                  (- (pr-pass-height p) (min (let ((sy (gfx-ref gfx scissor 0 y)) (sh (gfx-ref gfx scissor 0 height)))
                                               (if (> (+ sy sh) h) 0 (- h (+ sy sh))))
                                             (pr-pass-height p))))
       :blend-r (gfx-ref gfx blend-constant r) :blend-g (gfx-ref gfx blend-constant g)
       :blend-b (gfx-ref gfx blend-constant b) :blend-a (gfx-ref gfx blend-constant a)
       :count-form (isa.pica:pb-count b)
       :on-drawn (progn
                   (unless (or (= cimg 0) (>= cimg (present-max-images))) (setf (aref (vgx-dirty vx) cimg) 1))
                   (unless (or (= dimg 0) (>= dimg (present-max-images)) (= (pr-pass-depth p) 0) (= (gfx-ref pg depth write) 0))
                     (setf (aref (vgx-dirty vx) dimg) 1))
                   (setf (vgx-pending vx) 1)))))
  nil)

(defun pica-vk-say-status ()
  "print PICA200 draw, skip, decode, and write-back counters"
  (let ((vx *vkgfx*) (wc (vgx-why-count *vkgfx*)))
    (lib:say 0 "picavk: draws " (udec (vgx-draws vx)) ", skipped " (udec (vgx-skips vx)) " (modules "
             (udec (aref wc 1)) ", data " (udec (aref wc 2)) ", vertices " (udec (aref wc 3)) ", pass "
             (udec (aref wc 4)) ", pipeline " (udec (aref wc 5)) ", viewport " (udec (aref wc 6)) ", descriptors "
             (udec (aref wc 8)) "), fragment modules " (udec (pc-mod-count (vgx-pc vx))) ", textures decoded "
             (udec (vgx-tex-decoded vx)) ", write-backs " (udec (vgx-writebacks vx)) ", loads " (udec (vgx-loads vx))
             ", depth write-backs " (udec (vgx-depth-writebacks vx)) ", depth loads " (udec (vgx-depth-loads vx))))
  nil)

(defmacro define-ctr-sys-hooks ()
  (when (find-package :sys.ctr)
    (let ((tr (intern "PICA-TRIANGLES" :isa.pica))
          (sync (intern "CTR-GPU-SYNC" :sys.ctr))
          (gx-sync (intern "CTR-GX-SYNC" :sys.ctr))
          (gx-side (intern "CTR-GX-SIDE-P" :sys.ctr))
          (defer-cap (intern "CTR-GX-VKGFX-DEFER-CAP" :sys.ctr))
          (flush-cap (intern "CTR-GPU-FLUSH-CAP" :sys.ctr))
          (va->pa (intern "CTR-GSP-VA->PA" :sys.ctr))
          (say (intern "CTR-GPU-SAY-HOST" :sys.ctr)))
      `(progn
         (defun ,tr (g b)
           "the batch's triangles drawn by the presenter (counted, as without it)"
           (declare (type isa.pica:pica-gpu g) (type isa.pica:pica-batch b))
           (setf (isa.pica:pb-triangles b) (wrap 32 (+ (isa.pica:pb-triangles b) (floor (isa.pica:pb-count b) 3))))
           (present-pica-draw g b)
           nil)
         (defun ,sync (va bytes)
           "drain queued GX commands and write back any dirty targets overlapping [VA, VA+BYTES)"
           (declare (type u32 va bytes))
           (,gx-sync)
           (if (= bytes 0) (present-pica-sync 0 0)
               (let ((pa (,va->pa va))) (unless (= pa 0) (present-pica-sync pa bytes))))
           nil)
         (defun ,flush-cap (mask)
           (declare (type u8 mask))
           (dotimes (k 2)
             (when (logbitp k mask) (present-vkgfx-say-cap (wrap 8 k))))
           nil)
         (defun present-vkgfx-refuse-say (kind)
           (declare (type u8 kind))
           (if (,gx-side) (,defer-cap kind) (present-vkgfx-say-cap kind))
           nil)
         (defun ,say () (pica-vk-say-status) nil)))))
(define-ctr-sys-hooks)
