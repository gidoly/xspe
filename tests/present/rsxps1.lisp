;;;; rsxps1.lisp - GPU-free end-to-end test of PS1 GPU primitives on the RSX presenter (src/present/rsxraster.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Feeds GP0 commands into the PS1 reference GPU (src/isa/psxgpu) and drives PRESENT-RASTER-* on the
;;;; RSX presenter (grvrsx VP/FP compilation, compile-time planned RSX-HD-EMIT-* FIFO, reference RSX
;;;; execution). Compares RSX VRAM pixel-by-pixel against reference VRAM across flat/Gouraud triangles
;;;; and quads, rectangles, lines, 15-bit direct and 4/8-bit CLUT textures (raw & modulated), texel
;;;; 0000h zero-discard vs 8000h opaque black, 4x4 Bayer dithering, power-of-two and non-power-of-two
;;;; texture windows, all four semi-transparency modes (untextured and textured selective STP), mask-bit
;;;; force, mask-bit test and self-overlap CPU fallbacks, 4/8-bit RTT raw-VRAM sync, multi-draw batching,
;;;; and 15-bit vs 24-bit display show.

(in-package :present)

(defvar *gpu* (isa.psxgpu:make-prim))
(defparameter *bad* 0)
(defparameter *refused-seen* 0)

(defun put-rect (x y w h)
  (let ((at (present-raster-upload-begin w h)) (o 0))
    (dotimes (j h)
      (dotimes (i w)
        (present-raster-put16 (+ at o) (isa.psxgpu:vram-ref *gpu* (logand (+ x i) 1023) (logand (+ y j) 511)))
        (incf o 2)))
    (present-raster-upload x y w h at)))

(defun isa.psxgpu:gpu-written (gpu x y w h)
  (declare (ignore gpu))
  (when (and (> w 0) (> h 0))
    (put-rect x y (min w (- 1024 x)) (min h (- 512 y)))))

(defun isa.psxgpu:gpu-drawn (gpu command)
  (declare (ignore command))
  (when (= (present-raster-draw (isa.psxgpu:gpu-gfx gpu)) 2)
    (incf *refused-seen*)
    (isa.psxgpu:gpu-written gpu (present-raster-want-x) (present-raster-want-y)
                            (present-raster-want-w) (present-raster-want-h))))

(defun gp0 (&rest words) (dolist (w words) (isa.psxgpu:gp0-write *gpu* w)))
(defun xy (x y) (logior (logand x #xFFFF) (ash (logand y #xFFFF) 16)))
(defun uv-clut (u v cx cy)
  (logior (logand u #xFF) (ash (logand v #xFF) 8)
          (ash (logior (ash cx -4) (ash cy 6)) 16)))
(defun uv-tpage (u v px py depth semi)
  (logior (logand u #xFF) (ash (logand v #xFF) 8)
          (ash (logior (ash px -6) (ash (ash py -8) 4) (ash semi 5) (ash depth 7)) 16)))
(defun rgb15 (r g b &optional (stp 0))
  (logior (logand r 31) (ash (logand g 31) 5) (ash (logand b 31) 10) (ash (logand stp 1) 15)))

(defun upload-vram-halfwords (x y w h fn)
  "Write a W x H block of 16-bit halfwords into both reference VRAM and RSX VRAM via GP0(A0h)."
  (gp0 #xA0000000 (xy x y) (xy w h))
  (let ((acc 0) (have 0))
    (dotimes (j h)
      (dotimes (i w)
        (let ((p (funcall fn i j)))
          (if (= have 0)
              (setq acc p have 1)
              (progn
                (gp0 (logior acc (ash p 16)))
                (setq acc 0 have 0))))))
    (when (= have 1) (gp0 acc))))

(defun compare-box (what x0 y0 w h &key (max-step-diff 0))
  (present-raster-read x0 y0 w h)
  (let ((n 0) (step 0) (first nil) (fp 0) (fr 0))
    (dotimes (j h)
      (dotimes (i w)
        (let ((p (present-raster-get (* 2 (+ i (* w j))) 2))
              (r (isa.psxgpu:vram-ref *gpu* (+ x0 i) (+ y0 j))))
          (unless (= p r)
            (unless first (setq first (cons (+ x0 i) (+ y0 j)) fp p fr r))
            (when (and (= (ldb (byte 1 15) p) (ldb (byte 1 15) r))
                       (loop for k below 3 always (<= (abs (- (ldb (byte 5 (* 5 k)) p) (ldb (byte 5 (* 5 k)) r))) 1)))
              (incf step))
            (incf n)))))
    (let ((ok (and (= n step) (<= n max-step-diff))))
      (unless ok (incf *bad*))
      (format t "~:[FAIL~;ok  ~] ~A: diff=~D (step1=~D)~@[ first=(~D,~D) rsx=~4,'0X ref=~4,'0X~]~%"
              ok what n step (and first (car first)) (and first (cdr first))
              (and first fp) (and first fr)))))

(defun check-cond (what ok)
  (unless ok (incf *bad*))
  (format t "~:[FAIL~;ok  ~] ~A~%" ok what))

(defun run-rsxps1 ()
  (isa.psxgpu:gpu-reset *gpu*)
  (present-open 320 240 2)
  (check-cond "present-raster-open 1024x512" (= (present-raster-open 1024 512) 0))
  ;; Draw mode: no dither, page 0; drawing area 0,0 - 255,255; offset 0,0; no mask; no tex window
  (gp0 #xE1000000 #xE2000000 #xE3000000 (logior #xE4000000 255 (ash 255 10)) #xE5000000 #xE6000000)
  (gp0 #x02203040 (xy 0 0) (xy 256 256))
  (compare-box "fill clear" 0 0 64 64)

  ;; 1. Flat triangle, flat quad, flat rectangle, axis-aligned line (bit-exact) + diagonal line
  (gp0 #x20C04020 (xy 4 4) (xy 36 4) (xy 4 36))
  (gp0 #x2820A0E0 (xy 40 4) (xy 60 4) (xy 40 28) (xy 60 28))
  (gp0 #x60E89830 (xy 8 40) (xy 24 16))
  (gp0 #x40F8F810 (xy 40 36) (xy 60 36)) ; horizontal line (exact!)
  (compare-box "flat tri/quad/rect/hline" 0 0 64 64)
  (gp0 #x4010F8F8 (xy 40 40) (xy 60 56)) ; diagonal line via line.lisp parallelogram
  (present-raster-read 40 40 24 20)
  (check-cond "diagonal line covers both endpoints"
              (and (= (present-raster-get (* 2 (+ 0 (* 24 0))) 2) (isa.psxgpu:vram-ref *gpu* 40 40))
                   (= (present-raster-get (* 2 (+ 20 (* 24 16))) 2) (isa.psxgpu:vram-ref *gpu* 60 56))))

  ;; 2. Gouraud quad + 4x4 Bayer dithering (<= 1 5-bit step float/fixed tolerance)
  (gp0 #xE1000200) ; dither on
  (gp0 #x381020F0 (xy 68 4) #xF02010 (xy 116 4) #x10F020 (xy 68 52) #xF0E0F0 (xy 116 52))
  (compare-box "Gouraud dithered quad" 64 0 64 64 :max-step-diff 120)
  ;; Flat-coloured dithered rectangle must be 100% bit-exact against Bayer table
  (gp0 #xE1000200)
  (gp0 #x287B7B7B (xy 68 68) (xy 100 68) (xy 68 100) (xy 100 100))
  (compare-box "flat dithered quad (exact 4x4 Bayer)" 64 64 40 40)
  (gp0 #xE1000000) ; dither off

  ;; 3. Upload 15-bit direct texture at (256, 0) [page x=4, y=0]: includes 0000h (discard), 8000h (opaque black),
  ;;    STP=0 and STP=1 colored texels
  (upload-vram-halfwords 256 0 16 16
    (lambda (i j)
      (cond
        ((and (< i 4) (< j 4)) #x0000) ; transparent discard
        ((and (< i 8) (< j 4)) #x8000) ; opaque black (STP=1, RGB=0)
        ((< j 8) (rgb15 (+ 4 (* i 1)) (+ 6 (* j 2)) 20 0)) ; opaque STP=0
        (t (rgb15 (+ 2 (* i 1)) 12 (+ 5 (* j 1)) 1)))))    ; semi-transparent STP=1

  ;; 15-bit direct raw rectangle (verify 0000h keeps bg, 8000h writes black+STP=1, rest exact)
  (gp0 #xE1000104) ; depth=2 (15-bit), tbx=4 (x=256), tby=0
  (gp0 #x65808080 (xy 4 68) (logior 0 (ash 0 8)) (xy 16 16))
  (compare-box "15-bit direct raw + zero-discard + 8000h" 0 64 24 24)

  ;; 15-bit direct modulated rectangle
  (gp0 #x64C06090 (xy 24 68) (logior 0 (ash 0 8)) (xy 16 16))
  (compare-box "15-bit direct modulated" 20 64 24 24)

  ;; 4. 8-bit CLUT texture at (320, 0) [tbx=5 -> 128 hw = 256 bytes wide], CLUT at (0, 256)
  (upload-vram-halfwords 0 256 256 1
    (lambda (i j)
      (declare (ignore j))
      (cond
        ((= i 0) #x0000)
        ((= i 1) #x8000)
        (t (rgb15 (mod (* i 5) 32) (mod (* i 3) 32) (mod (+ i 7) 32) (logand i 1))))))
  (upload-vram-halfwords 320 0 8 16
    (lambda (i j)
      (let ((idx0 (mod (+ (* 2 i) (* j 16)) 256))
            (idx1 (mod (+ (* 2 i) 1 (* j 16)) 256)))
        (logior idx0 (ash idx1 8)))))
  (gp0 #xE1000085) ; depth=1 (8-bit), tbx=5 (x=320), tby=0
  (gp0 #x65808080 (xy 4 96) (uv-clut 0 0 0 256) (xy 16 16))
  (gp0 #x64B070C8 (xy 24 96) (uv-clut 0 0 0 256) (xy 16 16))
  (compare-box "8-bit CLUT raw + modulated" 0 92 48 24)

  ;; 5. 4-bit CLUT texture at (384, 0) [tbx=6 -> 64 hw = 256 nibbles wide], CLUT at (0, 257)
  (upload-vram-halfwords 0 257 16 1
    (lambda (i j)
      (declare (ignore j))
      (cond
        ((= i 0) #x0000)
        ((= i 1) #x8000)
        (t (rgb15 (+ 2 (* i 2)) (- 31 i) (+ 3 i) (logand i 1))))))
  (upload-vram-halfwords 384 0 4 16
    (lambda (i j)
      (let ((n0 (mod (+ (* 4 i) 0 j) 16))
            (n1 (mod (+ (* 4 i) 1 j) 16))
            (n2 (mod (+ (* 4 i) 2 j) 16))
            (n3 (mod (+ (* 4 i) 3 j) 16)))
        (logior n0 (ash n1 4) (ash n2 8) (ash n3 12)))))
  (gp0 #xE1000006) ; depth=0 (4-bit), tbx=6 (x=384), tby=0
  (gp0 #x65808080 (xy 4 124) (uv-clut 0 0 0 257) (xy 16 16))
  (gp0 #x6490C070 (xy 24 124) (uv-clut 0 0 0 257) (xy 16 16))
  (compare-box "4-bit CLUT raw + modulated" 0 120 48 24)

  ;; 6. Power-of-two texture window (8x8 tile repeating across 24x24, offset=(8,8)) -> handled on RSX!
  ;;    GP0(E2h): mask_x=31 (bits 0..4), mask_y=31 (bits 5..9), off_x=1 (bits 10..14), off_y=1 (bits 15..19)
  (gp0 #xE1000104 (logior #xE2000000 31 (ash 31 5) (ash 1 10) (ash 1 15)))
  (let ((ref0 *rsxr-pr-refused*))
    (gp0 #x65808080 (xy 128 4) (logior 0 (ash 0 8)) (xy 24 24))
    (check-cond "POT texture window handled on RSX" (= *rsxr-pr-refused* ref0)))
  (compare-box "POT texture window (8x8 repeat @ +8,+8)" 124 0 32 32)
  ;; Non-POT texture window (mask_x=1 -> ~0x08 & 0xFF = 0xF7) -> refused cleanly to CPU fallback
  (gp0 (logior #xE2000000 1))
  (let ((ref0 *rsxr-pr-refused*))
    (gp0 #x65808080 (xy 160 4) (logior 0 (ash 0 8)) (xy 16 16))
    (check-cond "non-POT texture window refused cleanly" (= *rsxr-pr-refused* (+ ref0 1))))
  (compare-box "non-POT texture window fallback" 156 0 24 24)
  (gp0 #xE2000000)

  ;; 7. All 4 semi-transparency modes: untextured AND textured selective STP (with force=0 and force=1)
  (dotimes (mode 4)
    (let ((bx (+ 4 (* mode 52))))
      (gp0 #xE6000000)
      (gp0 #x0280A060 (xy bx 152) (xy 48 48))
      ;; Untextured semi-transparent rect (force=0)
      (gp0 (logior #xE1000000 (ash mode 5)))
      (gp0 #x62B060D0 (xy (+ bx 2) 154) (xy 18 18))
      ;; Untextured semi-transparent rect (force=1)
      (gp0 #xE6000001)
      (gp0 #x62B060D0 (xy (+ bx 24) 154) (xy 18 18))
      ;; Textured selective STP (force=0): top half opaque (STP=0), bottom half blended (STP=1)
      (gp0 #xE6000000 (logior #xE1000104 (ash mode 5)))
      (gp0 #x67808080 (xy (+ bx 2) 176) (logior 0 (ash 0 8)) (xy 16 16))
      ;; Textured selective STP (force=1): two-pass path for all 4 modes
      (gp0 #xE6000001)
      (gp0 #x67808080 (xy (+ bx 24) 176) (logior 0 (ash 0 8)) (xy 16 16))
      (compare-box (format nil "semi mode ~D (untex/tex x force 0/1)" mode) bx 152 48 48)))
  (gp0 #xE6000000 #xE1000000)

  ;; 8. Mask-bit test (E6h bit 1) refusal + CPU fallback preserves masked pixels
  (gp0 #xE6000001)
  (gp0 #x60E02020 (xy 4 208) (xy 24 24))
  (gp0 #xE6000002)
  (let ((ref0 *rsxr-pr-refused*))
    (gp0 #x6020E020 (xy 12 208) (xy 24 24))
    (check-cond "mask-bit test refused cleanly" (= *rsxr-pr-refused* (+ ref0 1))))
  (compare-box "mask-bit test fallback" 0 204 44 32)
  (gp0 #xE6000000)

  ;; 9. Self-overlapping texture/draw refusal + CPU fallback
  (gp0 #xE1000100) ; 15-bit page at (0, 0)
  (let ((ref0 *rsxr-pr-refused*))
    (gp0 #x65808080 (xy 48 208) (logior 0 (ash 0 8)) (xy 16 16))
    (check-cond "self-overlapping texture refused cleanly" (= *rsxr-pr-refused* (+ ref0 1))))
  (compare-box "self-overlap fallback" 44 204 24 24)

  ;; 10. Render-to-texture raw-VRAM sync: GPU draws into (64, 0) [tbx=1], then 8-bit CLUT reads from (64, 0)
  (gp0 #xE1000000 #xE3000000 (logior #xE4000000 255 (ash 255 10)))
  (gp0 #x605090D0 (xy 64 4) (xy 16 16))
  (gp0 #xE1000081) ; 8-bit CLUT page at tbx=1 (x=64, y=0)
  (gp0 #x65808080 (xy 80 208) (uv-clut 0 4 0 256) (xy 16 16))
  (compare-box "8-bit RTT raw-VRAM sync" 76 204 24 24)

  ;; 11. Multi-primitive batching: 12 sprites across different pages & CLUTs batch into 1 DRAW_ARRAYS
  (upload-vram-halfwords 0 258 256 1
    (lambda (i j)
      (declare (ignore j))
      (cond ((= i 0) #x0000) ((= i 1) #x8000)
            (t (rgb15 (mod (+ i 11) 32) (mod (* i 7) 32) (mod (* i 3) 32) (logand i 1))))))
  (upload-vram-halfwords 448 0 8 16
    (lambda (i j)
      (let ((idx0 (mod (+ 128 (* 2 i) (* j 16)) 256))
            (idx1 (mod (+ 128 (* 2 i) 1 (* j 16)) 256)))
        (logior idx0 (ash idx1 8)))))
  (let ((d0 *rsxr-pr-draws*) (b0 *rsxr-pr-batches*) (s0 *rsxr-pr-submits*))
    (dotimes (k 12)
      ;; Alternate between 8-bit page tbx=5 (320,0) / CLUT y=256 and tbx=7 (448,0) / CLUT y=258
      (gp0 (if (= (logand k 1) 0) #xE1000085 #xE1000087))
      (gp0 #x65808080 (xy (+ 112 (* k 8)) 208) (uv-clut 0 0 0 (if (= (logand k 1) 0) 256 258)) (xy 8 8)))
    (compare-box "12 batched 8-bit sprites (varying pages/CLUTs)" 112 208 96 16)
    (check-cond "12 sprites across pages/CLUTs batched into 1 draw"
                (and (= (- *rsxr-pr-draws* d0) 12)
                     (= (- *rsxr-pr-batches* b0) 1)
                     (= (- *rsxr-pr-submits* s0) 1))))

  ;; 12. Reversed lines (horizontal, vertical, diagonal): stay strictly inside [min, max+1) with exact endpoints
  (gp0 #xE1000000 #xE3000000 (logior #xE4000000 255 (ash 255 10)))
  (gp0 #x02102030 (xy 0 228) (xy 64 28))
  (gp0 #x40F8F810 (xy 24 232) (xy 4 232))  ; reversed horizontal
  (gp0 #x4010F8F8 (xy 32 250) (xy 32 232)) ; reversed vertical
  (compare-box "reversed horiz/vert lines (no overshoot)" 0 228 40 28)
  (let ((ap0 *rsxr-pr-approx-lines*))
    (gp0 #x40F08020 (xy 58 250) (xy 40 232)) ; reversed diagonal
    (check-cond "approx-lines counter increments for diagonal" (= *rsxr-pr-approx-lines* (+ ap0 1))))
  (present-raster-read 38 230 24 24)
  (check-cond "reversed diagonal line covers endpoints without overshoot"
              (and (= (present-raster-get (* 2 (+ 2 (* 24 2))) 2) (isa.psxgpu:vram-ref *gpu* 40 232))
                   (= (present-raster-get (* 2 (+ 20 (* 24 20))) 2) (isa.psxgpu:vram-ref *gpu* 58 250))
                   (= (present-raster-get (* 2 (+ 1 (* 24 2))) 2) (isa.psxgpu:vram-ref *gpu* 39 232))))

  ;; 13. Half-valid quad: triangle (0,1,2) valid, vertex 3 at x=-1000 (span 1092 >= 1024) -> triangle (0,1,2) drawn
  (gp0 #x02202020 (xy 68 228) (xy 32 28))
  (gp0 #x28E85030 (xy 72 230) (xy 92 230) (xy 72 250) (xy -1000 250))
  (compare-box "half-valid quad keeps valid triangle" 68 228 32 28)

  ;; 14. CLUT self-overlap refusal + CPU fallback
  (gp0 #xE3000000 (logior #xE4000000 255 (ash 280 10)))
  (gp0 #xE1000006) ; 4-bit page at (384, 0), CLUT at (0, 257)
  (let ((ref0 *rsxr-pr-refused*))
    (gp0 #x65808080 (xy 0 257) (uv-clut 0 0 0 257) (xy 16 4))
    (check-cond "CLUT self-overlap refused cleanly" (= *rsxr-pr-refused* (+ ref0 1))))
  (compare-box "CLUT self-overlap fallback" 0 256 20 8)

  ;; 15. Merged-batch write->texture barrier: same-FP 15-bit sprite writes into texpage (256,0) then next sprite reads it
  (gp0 #xE3000000 (logior #xE4000000 511 (ash 255 10)))
  (gp0 #xE1000104) ; 15-bit page at (256, 0)
  (let ((b0 *rsxr-pr-batches*))
    ;; Sprite 1 reads page (320,0) [tbx=5] and writes into (256,16)..(272,32) inside page (256,0)
    (gp0 #xE1000105)
    (gp0 #x65808080 (xy 256 16) (logior 0 (ash 0 8)) (xy 16 16))
    ;; Sprite 2 (same FP/scissor/blend) reads page (256,0) at (0,16) and writes to (216,208)
    (gp0 #xE1000104)
    (gp0 #x65808080 (xy 216 208) (logior 0 (ash 16 8)) (xy 16 16))
    (compare-box "merged-batch write->texture barrier" 212 204 24 24)
    (check-cond "write->texture hazard splits batch for barrier" (>= (- *rsxr-pr-batches* b0) 2)))

  ;; 16. Zero-dimension present-raster-read succeeds cleanly
  (check-cond "zero-size present-raster-read -> 0"
              (and (= (present-raster-read 0 0 0 16) 0) (= (present-raster-read 0 0 16 0) 0)))

  ;; 17. Flip-gen re-init must not clobber already-buffered *rsxr-fifo* draw packets
  (gp0 #xE1000000 #xE3000000 (logior #xE4000000 511 (ash 255 10)))
  (gp0 #x02203040 (xy 240 208) (xy 20 20))
  (gp0 #x60E040C0 (xy 244 212) (xy 12 12))
  (rsxr-pr-emit-batch)
  (setq *rsxr-flip-gen* (logxor *rsxr-flip-gen* 1))
  (gp0 #x6040E0C0 (xy 248 216) (xy 4 4))
  (compare-box "flip-gen re-init preserves buffered FIFO" 240 208 20 20)

  ;; 18. present-raster-show: 15-bit returns 0, 24-bit (wide=1) returns 1
  (check-cond "present-raster-show 15-bit -> 0" (= (present-raster-show 0 0 64 64 0) 0))
  (check-cond "present-raster-show 24-bit -> 1" (= (present-raster-show 0 0 64 64 1) 1))

  ;; 19. Disjoint upload coalescing: upload outside pending draw/tex/CLUT does not flush FIFO,
  ;;     while upload overlapping pending draw write bbox, sampled texpage, or wrapped CLUT flushes cleanly
  (gp0 #xE1000000 #xE3000000 (logior #xE4000000 511 (ash 255 10)))
  (gp0 #x60204080 (xy 260 208) (xy 16 16)) ; pending draw in (260,208)-(276,224)
  (let ((s0 *rsxr-pr-submits*))
    ;; Disjoint upload far away at (768, 300): zero FIFO flush
    (upload-vram-halfwords 768 300 16 8 (lambda (i j) (rgb15 (mod i 31) (mod j 31) 15 0)))
    (check-cond "disjoint upload skips FIFO submit" (= *rsxr-pr-submits* s0))
    ;; Overlapping upload at (264, 212): flushes pending draw first so upload wins
    (upload-vram-halfwords 264 212 8 8 (lambda (i j) (declare (ignore i j)) (rgb15 31 0 0 0)))
    (check-cond "overlapping write upload flushes FIFO" (= *rsxr-pr-submits* (+ s0 1))))
  (compare-box "disjoint+overlapping upload ordering" 260 208 16 16)

  ;; 20. Sampled-texpage upload hazard (tex-hit): upload overlapping queued draw's texpage flushes FIFO
  (gp0 #xE1000105) ; 15-bit page at tbx=5 (320, 0)
  (gp0 #x65808080 (xy 280 208) (logior 0 (ash 0 8)) (xy 16 16))
  (let ((s1 *rsxr-pr-submits*))
    (upload-vram-halfwords 320 0 8 8 (lambda (i j) (declare (ignore i j)) (rgb15 0 31 0 0)))
    (check-cond "overlapping texpage upload flushes FIFO" (= *rsxr-pr-submits* (+ s1 1))))
  (compare-box "tex-hit upload ordering" 280 208 16 16)

  ;; 21. Wrapped 8-bit CLUT upload hazard (clut-hit): CLUT at cx=896 (cn=256 wraps into [0,128))
  (upload-vram-halfwords 896 260 128 1
    (lambda (i j) (declare (ignore j)) (rgb15 (mod i 32) 10 20 0)))
  (upload-vram-halfwords 0 260 128 1
    (lambda (i j) (declare (ignore j)) (rgb15 20 (mod i 32) 10 0)))
  (gp0 #xE1000087) ; 8-bit CLUT page at tbx=7 (448, 0) with indices 128..255
  (gp0 #x65808080 (xy 300 208) (uv-clut 0 0 896 260) (xy 8 8))
  (let ((s2 *rsxr-pr-submits*))
    ;; Upload into wrapped [0, 128) half of the CLUT row at y=260: must flush queued draw first
    (upload-vram-halfwords 0 260 128 1 (lambda (i j) (declare (ignore i j)) (rgb15 0 0 31 0)))
    (check-cond "wrapped CLUT upload flushes FIFO" (= *rsxr-pr-submits* (+ s2 1))))
  (compare-box "wrapped clut-hit upload ordering" 300 208 8 8)

  (present-sw-raster-close)
  (when (/= *bad* 0)
    (format t "FAILED bad=~D~%" *bad*)
    (error "present_rsxps1 failed"))
  (format t "present_rsxps1: all checks passed~%"))

(run-rsxps1)
