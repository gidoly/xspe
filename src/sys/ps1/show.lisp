;;;; show.lisp - the PS1 through the presenter: its primitives drawn on Vulkan, its display area shown.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only (XSPE_MACHINE_MAIN), after the presenter.
;;;;
;;;; With *VK-RASTER* 1 (--raster 1) the presenter keeps a copy of VRAM on
;;;; the GPU (src/present/raster.lisp): every primitive the GPU draws is
;;;; drawn there from the GPU's own rules (src/isa/psxgpu/prim.lisp and
;;;; pixel.lisp, by src/present/pixeldraws.lisp), and what VRAM gets
;;;; otherwise (fills, copies, transfers from the CPU) is uploaded from the
;;;; machine's VRAM; the display area is shown from that copy. Ownership of
;;;; 2D rectangles inside the 1024x512 halfword VRAM (2048-byte pitch) is
;;;; tracked by src/core/gfx/gpuown.lisp (*GPUOWN*, configured with
;;;; page-size = 0 for transfer-command VRAM): GPU draws arm 2D ownership,
;;;; CPU/DMA uploads and fills touch and upload, and GP0(C0h) readbacks
;;;; land only overlapping GPU-owned rectangles. The processor draws every
;;;; primitive as well (src/isa/psxgpu/draw.lisp): the machine's VRAM is
;;;; what the frame hashes are made of. --raster-check N compares the two
;;;; every N frames.
;;;;
;;;; In a build whose GPU host is the Voodoo (src/present/vdraster.lisp) the
;;;; copy is the card's back buffer: a primitive the card does not draw comes
;;;; back as 2, and its rectangle is uploaded from the machine's VRAM (the
;;;; hybrid's CPU side); a 24-bit display area is shown as a picture.
;;;;
;;;; The console's output mode for the presenter (PRESENT-VIDEO-MODE): a TV's
;;;; picture, 640x480 for NTSC and 768x576 for PAL whatever the GPU's
;;;; horizontal resolution (all five fill the same 4:3 picture), in the
;;;; window's shape --video-aspect gives (4:3, 16:9, or none: stretched),
;;;; said again when the game changes between NTSC and PAL. The PS1 has no
;;;; video setting a game reads: --video-out auto changes nothing in it.
;;;;
;;;; With *VK-RASTER* 0 the display area of the machine's VRAM (present.lisp)
;;;; becomes a picture of its size (src/present/picture.lisp). Either way
;;;; the frame is blitted to the window or, offscreen, to the image the
;;;; device layer reads back and, with --dump-frames, writes as a PPM.

(in-package :sys.ps1)

(defconstant +ps1-vram-pitch+ 2048)     ; 1024 halfwords per scanline
(defconstant +ps1-vram-bytes+ 1048576)  ; 1024 x 512 x 2 bytes
(defconstant +ps1-vram-res+ 1)          ; presenter VRAM surface resource id

(declaim (type u8 *vk-raster* *video-aspect* *video-told* *ps1-own-valid*)
         (type u32 *ps1-own-sx* *ps1-own-sy* *ps1-own-sw* *ps1-own-sh*)
         (type u64 *raster-check* *raster-check-draws* *ps1-vram-gen*))
(defparameter *vk-raster* 0)
(defparameter *raster-check* 0)
(defparameter *raster-check-draws* 0)   ; --raster-check-draws: the differing draws still to name
(defparameter *video-aspect* 0)         ; --video-aspect: 0 4:3, 1 16:9, 2 stretch
(defparameter *video-told* 0)           ; the mode last told to the presenter: 0 none, 1 NTSC, 2 PAL
(defparameter *ps1-vram-gen* 1)         ; monotonic generation for core:*gpuown* entries
(defparameter *ps1-own-valid* 0)        ; 1 when last RSX scissor rect is already armed in *gpuown*
(defparameter *ps1-own-sx* 0)
(defparameter *ps1-own-sy* 0)
(defparameter *ps1-own-sw* 0)
(defparameter *ps1-own-sh* 0)
(define-run-variables *ps1-vram-gen* *ps1-own-valid* *ps1-own-sx* *ps1-own-sy* *ps1-own-sw* *ps1-own-sh*)

(defun ps1-vram-off (x y)
  "byte offset of VRAM pixel (X, Y) in the 1024x512 halfword surface (2048-byte pitch)"
  (declare (type u32 x y))
  (+ (* (the u64 y) +ps1-vram-pitch+) (* (the u64 x) 2)))

(defmacro do-ps1-vram-rect ((rx ry rw rh) x y w h &body body)
  "split wrapped PS1 VRAM rectangle (X, Y, W, H) into up to four non-wrapping pieces inside 1024x512"
  (let ((x0 (gensym "X0")) (y0 (gensym "Y0"))
        (wv (gensym "WV")) (hv (gensym "HV"))
        (w0 (gensym "W0")) (h0 (gensym "H0"))
        (w1 (gensym "W1")) (h1 (gensym "H1")))
    `(let* ((,x0 (logand ,x 1023)) (,y0 (logand ,y 511))
            (,wv ,w) (,hv ,h)
            (,w0 (min ,wv (- 1024 ,x0))) (,h0 (min ,hv (- 512 ,y0)))
            (,w1 (- (min ,wv 1024) ,w0)) (,h1 (- (min ,hv 512) ,h0)))
       (declare (type u32 ,x0 ,y0 ,wv ,hv ,w0 ,h0 ,w1 ,h1))
       (let ((,rx ,x0) (,ry ,y0) (,rw ,w0) (,rh ,h0))
         (declare (type u32 ,rx ,ry ,rw ,rh))
         (when (and (> ,rw 0) (> ,rh 0)) ,@body))
       (when (> ,w1 0)
         (let ((,rx 0) (,ry ,y0) (,rw ,w1) (,rh ,h0))
           (declare (type u32 ,rx ,ry ,rw ,rh))
           (when (> ,rh 0) ,@body)))
       (when (> ,h1 0)
         (let ((,rx ,x0) (,ry 0) (,rw ,w0) (,rh ,h1))
           (declare (type u32 ,rx ,ry ,rw ,rh))
           (when (> ,rw 0) ,@body)))
       (when (and (> ,w1 0) (> ,h1 0))
         (let ((,rx 0) (,ry 0) (,rw ,w1) (,rh ,h1))
           (declare (type u32 ,rx ,ry ,rw ,rh))
           ,@body)))))

(defun ps1-vram-own-reset ()
  "configure and reset core:*gpuown* for PS1 1024x512 transfer-command VRAM (page-size = 0)"
  (gpuown-configure *gpuown* 11 1200 120 0)
  (gpuown-reset *gpuown*)
  (setq *ps1-vram-gen* 1 *ps1-own-valid* 0)
  nil)

(defun ps1-vram-gpu-begin (x y w h tag)
  "record that the host GPU owns VRAM rectangle (X, Y, W, H) in core:*gpuown*"
  (declare (type u32 x y w h tag))
  (when (and (> w 0) (> h 0))
    (do-ps1-vram-rect (rx ry rw rh) x y w h
      (setq *ps1-vram-gen* (+ *ps1-vram-gen* 1))
      (when (= (gpuown-begin-rect *gpuown* (ps1-vram-off rx ry) +ps1-vram-pitch+
                                  (* 2 rw) rh +ps1-vram-res+ tag *ps1-vram-gen*) 0)
        ;; 512 active owners saturated: collapse conservatively into a single full-VRAM owner
        ;; (presenter VRAM already holds all 512 prior GPU rects plus every uploaded CPU write)
        (gpuown-invalidate *gpuown* 0 +ps1-vram-bytes+)
        (gpuown-begin-rect *gpuown* 0 +ps1-vram-pitch+
                           +ps1-vram-pitch+ 512 +ps1-vram-res+ tag *ps1-vram-gen*))))
  nil)

(defun ps1-vram-gpu-draw-rows (gpu from to)
  "mark the current drawing area (gfx scissor 0) intersected with rows [FROM, TO) as GPU-owned in core:*gpuown*"
  (declare (type gpu gpu) (type s32 from to))
  (let* ((gfx (gpu-gfx gpu))
         (sx (gs scissor 0 x)) (sy (gs scissor 0 y))
         (sw (gs scissor 0 width)) (sh (gs scissor 0 height)))
    (declare (type u32 sx sy sw sh))
    (when (and (> sw 0) (> sh 0) (< from to))
      (let* ((y0 (max (the s32 sy) (max 0 from)))
             (y1 (min (the s32 (+ sy sh)) (min 512 to)))
             (x0 (min sx 1023))
             (x1 (min (+ sx sw) 1024)))
        (declare (type s32 y0 y1) (type u32 x0 x1))
        (when (and (< x0 x1) (< y0 y1))
          (ps1-vram-gpu-begin x0 (wrap 32 y0) (- x1 x0) (wrap 32 (- y1 y0)) 1)))))
  nil)

(defun ps1-video-mode ()
  "the console's output mode to the presenter, when it is not the one told last"
  (let ((m (if (gpu-pal-p *gpu*) 2 1)))
    (unless (= m *video-told*)
      (setq *video-told* m)
      (present:present-video-mode (if (= m 2) 768 640) (if (= m 2) 576 480)
                                  (case *video-aspect* (0 4) (1 16) (t 0)) (case *video-aspect* (0 3) (1 9) (t 0)))))
  nil)

(defun ps1-raster-open ()
  "the presenter's copy of VRAM, from the machine's -> 0, or negative (drawn in software only then)"
  (let ((r (present:present-raster-open 1024 512)))
    (if (/= r 0)
        (setq *vk-raster* 0)
        (progn (setq *vk-raster* 1)
               (ps1-vram-own-reset)
               (raster-upload 0 0 1024 512)))
    r))

(defun raster-upload (x y w h)
  "VRAM's rectangle (in VRAM) to the presenter's copy"
  (declare (type u32 x y w h))
  (let ((at (present:present-raster-upload-begin w h)) (o 0))
    (declare (type u32 o))
    (dotimes (j h)
      (dotimes (i w)
        (present:present-raster-put16 (+ at o) (vram-ref *gpu* (+ x i) (+ y j)))
        (setq o (+ o 2))))
    (present:present-raster-upload x y w h at))
  nil)

(defun ps1-raster-land-rect (x y w h)
  "read back a GPU-owned VRAM rectangle (X, Y, W, H) from the presenter into CPU VRAM.
   Approximate backends (Voodoo, PICA200) keep CPU VRAM authoritative (bit 15 / STP and exact raster)."
  (declare (type u32 x y w h))
  (build-case
    ((:gpu-voodoo :gpu-pica) nil)
    (t (when (and (= *raster-check* 0) (= *raster-check-draws* 0)
                  (> w 0) (> h 0) (<= (+ x w) 1024) (<= (+ y h) 512)
                  (= (present:present-raster-read x y w h) 0))
         (dotimes (j h)
           (dotimes (i w)
             (vram-set *gpu* (+ x i) (+ y j)
                       (present:present-raster-get (* 2 (+ i (* j w))) 2)))))))
  nil)

(defun ps1-vram-land-from-gpuown (lc rx ry rw rh)
  "land all GPU-owned entries in go-land-*[0 .. LC - 1] into CPU VRAM using one union-bbox readback,
   copying only each GPU-owned rect so CPU-owned gaps remain untouched"
  (declare (type u32 lc rx ry rw rh))
  (let ((ux0 1024) (uy0 512) (ux1 0) (uy1 0))
    (declare (type u32 ux0 uy0 ux1 uy1))
    (dotimes (k lc)
      (when (= (aref (go-land-kind *gpuown*) k) +gpuown-kind-owner+)
        (let* ((lb (aref (go-land-base *gpuown*) k))
               (lp (aref (go-land-pitch *gpuown*) k))
               (lrw (aref (go-land-row-bytes *gpuown*) k))
               (lrh (aref (go-land-rows *gpuown*) k)))
          (declare (type u64 lb) (type u32 lp lrw lrh))
          (if (and (= lp +ps1-vram-pitch+) (> lrw 0) (> lrh 0))
              (let* ((ly (wrap 32 (floor lb +ps1-vram-pitch+)))
                     (lx (ash (wrap 32 (mod lb +ps1-vram-pitch+)) -1))
                     (lw (ash lrw -1)))
                (declare (type u32 ly lx lw))
                (setq ux0 (min ux0 lx)
                      uy0 (min uy0 ly)
                      ux1 (max ux1 (min 1024 (+ lx lw)))
                      uy1 (max uy1 (min 512 (+ ly lrh)))))
              (setq ux0 (min ux0 rx)
                    uy0 (min uy0 ry)
                    ux1 (max ux1 (min 1024 (+ rx rw)))
                    uy1 (max uy1 (min 512 (+ ry rh))))))))
    (when (and (< ux0 ux1) (< uy0 uy1))
      (let ((uw (- ux1 ux0))
            (uh (- uy1 uy0)))
        (declare (type u32 uw uh))
        (build-case
          ((:gpu-voodoo :gpu-pica) nil)
          (t (when (and (= *raster-check* 0) (= *raster-check-draws* 0)
                        (> uw 0) (> uh 0) (<= (+ ux0 uw) 1024) (<= (+ uy0 uh) 512)
                        (= (present:present-raster-read ux0 uy0 uw uh) 0))
               (dotimes (k lc)
                 (when (= (aref (go-land-kind *gpuown*) k) +gpuown-kind-owner+)
                   (let* ((lb (aref (go-land-base *gpuown*) k))
                          (lp (aref (go-land-pitch *gpuown*) k))
                          (lrw (aref (go-land-row-bytes *gpuown*) k))
                          (lrh (aref (go-land-rows *gpuown*) k))
                          (lx rx) (ly ry) (ex1 (min 1024 (+ rx rw))) (ey1 (min 512 (+ ry rh))))
                     (declare (type u64 lb) (type u32 lp lrw lrh lx ly ex1 ey1))
                     (when (and (= lp +ps1-vram-pitch+) (> lrw 0) (> lrh 0))
                       (setq ly (wrap 32 (floor lb +ps1-vram-pitch+))
                             lx (ash (wrap 32 (mod lb +ps1-vram-pitch+)) -1)
                             ex1 (min 1024 (+ lx (ash lrw -1)))
                             ey1 (min 512 (+ ly lrh))))
                     (when (and (< lx ex1) (< ly ey1))
                       (let ((lw (- ex1 lx))
                             (lh (- ey1 ly))
                             (sx0 (- lx ux0))
                             (sy0 (- ly uy0)))
                         (declare (type u32 lw lh sx0 sy0))
                         (dotimes (j lh)
                           (let ((row (* (+ sy0 j) uw)))
                             (declare (type u32 row))
                             (dotimes (i lw)
                               (vram-set *gpu* (+ lx i) (+ ly j)
                                         (present:present-raster-get (* 2 (+ sx0 i row)) 2))))))))))))))))
  nil)

(defun ps1-vram-readback (x y w h)
  "before a GP0(C0h) VRAM-to-CPU download, GP0(80h) copy, masked GP0(A0h), or state save:
   touch core:*gpuown* only if overlapping GPU owners exist, and land them into CPU VRAM"
  (declare (type u32 x y w h))
  (when (and (= *vk-raster* 1) (> w 0) (> h 0) (> (go-owners-active *gpuown*) 0))
    (do-ps1-vram-rect (rx ry rw rh) x y w h
      (when (< (gpuown-lookup-rect *gpuown* (ps1-vram-off rx ry) +ps1-vram-pitch+ (* 2 rw) rh) +gpuown-max+)
        (setq *ps1-own-valid* 0)
        (let ((lc (gpuown-touch-rect *gpuown* (ps1-vram-off rx ry) +ps1-vram-pitch+ (* 2 rw) rh 0)))
          (declare (type u32 lc))
          (ps1-vram-land-from-gpuown lc rx ry rw rh)))))
  nil)

(defun ps1-draw-check (gpu)
  "--raster-check-draws: the rectangle of the primitive the presenter drew, its pixels against the
   reference's; a draw that differs is named with its state"
  (declare (type gpu gpu))
  (let* ((gfx (gpu-gfx gpu)) (x (present:present-raster-want-x)) (y (present:present-raster-want-y))
         (w (present:present-raster-want-w)) (h (present:present-raster-want-h)) (n 0) (first 0))
    (declare (type u32 n first))
    (when (and (> w 0) (> h 0) (<= (+ x w) 1024) (<= (+ y h) 512)
               (= (present:present-raster-read x y w h) 0))
      (dotimes (j h)
        (dotimes (i w)
          (unless (= (present:present-raster-get (* 2 (+ i (* j w))) 2) (vram-ref gpu (+ x i) (+ y j)))
            (when (= n 0) (setq first (+ i (* j w))))
            (setq n (+ n 1)))))
      (unless (= n 0)
        (setq *raster-check-draws* (- *raster-check-draws* 1))
        (say 0 "raster check draw, frame " (udec *frames*) ": " (udec n) " pixels differ in " (udec x) "," (udec y)
             " " (udec w) "x" (udec h) ", the first at +" (udec (mod first w)) ",+" (udec (floor first w))
             " host " (hex (present:present-raster-get (* 2 first) 2) 4)
             " ref " (hex (vram-ref gpu (+ x (mod first w)) (+ y (floor first w))) 4)
             "; topology " (udec (gs primitive topology)) " textured " (udec (gs texture 0 enable))
             " format " (hex (gs texture 0 format) 5) " function " (udec (gs texture 0 function))
             " page " (hex (gs texture 0 address) 6) " clut " (hex (gs texture 0 clut-address) 6)
             " colour " (hex (gs immediate 0 color) 6) " uv " (udec (gs immediate 0 u)) "," (udec (gs immediate 0 v))
             " combine " (udec (gs combine enable)) " dither " (udec (gs raster dither)))
        (when (= (gs texture 0 enable) 1)
          (let* ((format (gs texture 0 format))
                 (pw (cond ((= format (texfmt-code index4)) 64) ((= format (texfmt-code index8)) 128) (t 256)))
                 (cn (cond ((= format (texfmt-code index4)) 16) ((= format (texfmt-code index8)) 256) (t 0)))
                 (px (logand (ash (gs texture 0 address) -1) 1023)) (py (ash (gs texture 0 address) -11))
                 (cx (logand (ash (gs texture 0 clut-address) -1) 1023)) (cy (ash (gs texture 0 clut-address) -11)))
            (declare (type u32 format pw cn px py cx cy))
            (say 0 "  its page " (udec px) "," (udec py) " differs in " (udec (ps1-region-diff gpu px py (min pw (- 1024 px)) (min 256 (- 512 py))))
                 " pixels, its CLUT " (udec cx) "," (udec cy) " in " (udec (ps1-region-diff gpu cx cy (min cn (- 1024 cx)) 1))))))))
  nil)

(defun ps1-region-diff (gpu x y w h)
  "how many pixels of VRAM's rectangle (X, Y, W, H) the presenter's copy has other than the reference"
  (declare (type gpu gpu) (type u32 x y w h))
  (let ((n 0))
    (declare (type u32 n))
    (when (and (> w 0) (> h 0) (= (present:present-raster-read x y w h) 0))
      (dotimes (j h)
        (dotimes (i w)
          (unless (= (present:present-raster-get (* 2 (+ i (* j w))) 2) (vram-ref gpu (+ x i) (+ y j)))
            (setq n (+ n 1))))))
    n))

(macrolet ((px-card () `(present:define-pixel-draws (px-card ,@(first *px-draws*)) ,@(rest *px-draws*)))) (px-card))

(defun gpu-drawn (gpu command)
  "the primitive the processor drew, to the presenter: by its rules, or said in the abstract state to a card with other
   means (vdraster.lisp, pcraster.lisp, rsxraster.lisp), whose 2 is the part that the processor does: the rectangle it
   wants from VRAM"
  (declare (type prim gpu) (type u32 command) (ignorable command))
  (when (= *vk-raster* 1)
    (build-case
      ((:gpu-voodoo :gpu-pica :gpu-rsx)
       (let ((r (present:present-raster-draw (gpu-gfx gpu))))
         (declare (type u8 r))
         (if (= r 2)
             (gpu-written gpu (present:present-raster-want-x) (present:present-raster-want-y)
                          (present:present-raster-want-w) (present:present-raster-want-h))
             (when (= r 1)
               (let ((ww (present:present-raster-want-w)) (wh (present:present-raster-want-h)))
                 (declare (type u32 ww wh))
                 (when (and (> ww 0) (> wh 0))
                   (ps1-vram-gpu-begin (present:present-raster-want-x) (present:present-raster-want-y)
                                       ww wh 1)))
               (when (> *raster-check-draws* 0)
                 (ps1-draw-check gpu))))))
      (t (do-px-draws (gpu command from to)
           (let ((r (px-card gpu command from to)))
             (declare (type u8 r))
             (when (= r 1)
               (ps1-vram-gpu-draw-rows gpu from to))
             r)
           (gpu-written gpu 0 (wrap 32 from) 1024 (wrap 32 (max 0 (- to from))))))))
  nil)

(build-case
  (:gpu-rsx
   (defun ps1-land-tex-and-clut (gpu)
     "before CPU fallback of a textured draw on RSX, land any GPU-owned texpage or CLUT into CPU VRAM"
     (declare (type gpu gpu))
     (let ((gfx (gpu-gfx gpu)))
       (when (= (gs texture 0 enable) 1)
         (let* ((fmt (gs texture 0 format))
                (pw (cond ((= fmt (texfmt-code index4)) 64)
                          ((= fmt (texfmt-code index8)) 128)
                          (t 256)))
                (cn (cond ((= fmt (texfmt-code index4)) 16)
                          ((= fmt (texfmt-code index8)) 256)
                          (t 0)))
                (px (logand (ash (gs texture 0 address) -1) 1023))
                (py (ash (gs texture 0 address) -11)))
           (declare (type u32 fmt pw cn px py))
           (ps1-vram-readback px py pw 256)
           (when (> cn 0)
             (let ((cx (logand (ash (gs texture 0 clut-address) -1) 1023))
                   (cy (ash (gs texture 0 clut-address) -11)))
               (declare (type u32 cx cy))
               (ps1-vram-readback cx cy cn 1))))))
     nil)

   (defun ps1-rsx-own-scissor (p)
     "arm GPU ownership at clipped drawing-area (scissor 0) granularity on RSX, cached in O(1) across draws"
     (declare (type gpu p))
     (let* ((gfx (gpu-gfx p))
            (sx (min (gs scissor 0 x) 1023))
            (sy (min (gs scissor 0 y) 511))
            (sw (min (gs scissor 0 width) (- 1024 sx)))
            (sh (min (gs scissor 0 height) (- 512 sy))))
       (declare (type u32 sx sy sw sh))
       (when (and (> sw 0) (> sh 0)
                  (not (and (= *ps1-own-valid* 1)
                            (= sx *ps1-own-sx*) (= sy *ps1-own-sy*)
                            (= sw *ps1-own-sw*) (= sh *ps1-own-sh*))))
         (ps1-vram-gpu-begin sx sy sw sh 1)
         (setq *ps1-own-sx* sx *ps1-own-sy* sy *ps1-own-sw* sw *ps1-own-sh* sh *ps1-own-valid* 1)))
     nil)

   (defun isa.psxgpu:gpu-draw (p command first more)
     "on RSX with --raster 1 (and no --raster-check*), rasterize directly on the RSX hardware and skip
      CPU software pixel loops; fall back to CPU px-draw only when RSX refuses a primitive"
     (declare (type prim p) (type u32 command first more))
     (cond
       ((and (= *vk-raster* 1) (= *raster-check* 0) (= *raster-check-draws* 0))
        (isa.psxgpu::gpu-charge p first)
        (let ((r (present:present-raster-draw (gpu-gfx p))))
          (declare (type u8 r))
          (cond
            ((= r 1)
             (let ((ww (present:present-raster-want-w))
                   (wh (present:present-raster-want-h)))
               (declare (type u32 ww wh))
               (when (and (> ww 0) (> wh 0))
                 (ps1-rsx-own-scissor p)
                 (let ((parts (if (and (= (bit-field command 29 3) 1) (logbitp 27 command)) 2 1))
                       (pix (if (= (bit-field command 29 3) 3) (* ww wh) (ash (* ww wh) -1))))
                   (declare (type u32 parts pix))
                   (setf (gpu-draws p) (wrap 64 (+ (gpu-draws p) parts))
                         (gpu-pixels p) (wrap 64 (+ (gpu-pixels p) pix)))
                   (isa.psxgpu::gpu-charge p (+ (* (if (> parts 1) 1 0) more) pix))))))
            ((= r 2)
             (let ((wx (present:present-raster-want-x))
                   (wy (present:present-raster-want-y))
                   (ww (present:present-raster-want-w))
                   (wh (present:present-raster-want-h)))
               (declare (type u32 wx wy ww wh))
               (when (and (> ww 0) (> wh 0))
                 (ps1-vram-readback wx wy ww wh))
               (ps1-land-tex-and-clut p)
               (isa.psxgpu::px-draw p command more)
               (when (and (> ww 0) (> wh 0))
                 (gpu-written p wx wy ww wh))))
            (t
             (ps1-vram-readback 0 0 1024 512)
             (setq *vk-raster* 0)
             (isa.psxgpu::px-draw p command more)))))
       (t
        (isa.psxgpu::gpu-charge p first)
        (isa.psxgpu::px-draw p command more)
        (gpu-drawn p command)))
     nil))
  (t nil))

(defun gpu-written (gpu x y w h)
  "CPU/DMA VRAM write of (X, Y, W, H), wrapped at VRAM's edges: upload the newly written pixels
   to the presenter, then subtract the overwritten rectangle from core:*gpuown* (preserving
   unwritten 2D strips of enclosing GPU targets; landing any displaced owners on 512-slot overflow)"
  (declare (type u32 x y w h) (ignorable gpu))
  (when (and (= *vk-raster* 1) (> w 0) (> h 0))
    (setq *ps1-own-valid* 0)
    (do-ps1-vram-rect (rx ry rw rh) x y w h
      (raster-upload rx ry rw rh)
      (let ((lc (gpuown-subtract-rect *gpuown* (ps1-vram-off rx ry) +ps1-vram-pitch+ (* 2 rw) rh 1)))
        (declare (type u32 lc))
        (when (> lc 0)
          (ps1-vram-land-from-gpuown lc rx ry rw rh)))))
  nil)

(defun ps1-raster-check ()
  "the presenter's VRAM against the machine's: say how many pixels differ, the first of them -> that count"
  (if (/= (present:present-raster-read 0 0 1024 512) 0)
      0
      (let ((n 0) (first #xFFFFFFFF))
        (declare (type u32 n first))
        (dotimes (i 524288)
          (unless (= (present:present-raster-get (* 2 i) 2) (aref (gpu-vram *gpu*) i))
            (when (= n 0) (setq first i))
            (setq n (+ n 1))))
        (if (= n 0)
            (say 0 "raster check frame " (udec *frames*) ": VRAM equal")
            (say 0 "raster check frame " (udec *frames*) ": " (udec n) " pixels differ, the first at "
                 (udec (logand first 1023)) "," (udec (ash first -10)) " vk " (hex (present:present-raster-get (* 2 first) 2) 4)
                 " ref " (hex (aref (gpu-vram *gpu*) first) 4)))
        n)))

(defmacro ps1-rgb555-abgr (h)
  "15-bit PS1 VRAM pixel H to presenter RGBA bytes (#xFFBBGGRR, matching (bswap 32 (logior (ash (vram-rgb H) 8) #xFF)))"
  (let ((v (gensym "H")))
    `(let ((,v ,h))
       (declare (type u32 ,v))
       (logior #xFF000000
               (ash (logand ,v #x001F) 3)
               (ash (logand ,v #x03E0) 6)
               (ash (logand ,v #x7C00) 9)))))

(defun ps1-show-pixels ()
  "upload the displayed VRAM region (or all of VRAM with *SHOW-VRAM*) to the presenter"
  (let* ((show-all (= *show-vram* 1))
         (s (if show-all (+ 1024 (* 65536 512)) (display-size)))
         (w (logand s #xFFFF))
         (h (ash s -16)))
    (declare (type u32 s w h))
    (if (or (= w 0) (= h 0) (/= (present:present-picture w h) 1))
        (present:present-show-black)
        (let ((w4 (logand w #xFFFFFFFC))
              (row 0)
              (gpu *gpu*))
          (declare (type u32 w4 row))
          (if (or show-all (not (gpu-24bit-p gpu)))
              (let ((vram (gpu-vram gpu))
                    (sx (if show-all 0 (gpu-disp-x gpu)))
                    (sy (if show-all 0 (gpu-disp-y gpu))))
                (declare (type u32 sx sy))
                (dotimes (y h)
                  (let ((vrow (+ sx (* 1024 (logand (+ sy y) 511))))
                        (x 0))
                    (declare (type u32 vrow x))
                    (loop while (< x w4) do
                      (present:present-picture-put (+ row x) (ps1-rgb555-abgr (aref vram (+ vrow x))))
                      (present:present-picture-put (+ row x 1) (ps1-rgb555-abgr (aref vram (+ vrow x 1))))
                      (present:present-picture-put (+ row x 2) (ps1-rgb555-abgr (aref vram (+ vrow x 2))))
                      (present:present-picture-put (+ row x 3) (ps1-rgb555-abgr (aref vram (+ vrow x 3))))
                      (setq x (+ x 4)))
                    (loop while (< x w) do
                      (present:present-picture-put (+ row x) (ps1-rgb555-abgr (aref vram (+ vrow x))))
                      (setq x (+ x 1))))
                  (setq row (+ row w))))
              (dotimes (y h)
                (let ((x 0))
                  (declare (type u32 x))
                  (loop while (< x w) do
                    (present:present-picture-put (+ row x) (bswap 32 (logior (ash (display-rgb gpu x y) 8) #xFF)))
                    (setq x (+ x 1))))
                (setq row (+ row w))))
          (present:present-show))))
  nil)

(defun ps1-show ()
  "show the display area (all of VRAM with *SHOW-VRAM*), or black with the display off"
  (ps1-video-mode)
  (when (= *vk-raster* 1)
    (gpuown-advance-present *gpuown*))
  (when (and (/= *raster-check* 0) (= *vk-raster* 1) (= (mod *frames* *raster-check*) 0))
    (ps1-raster-check))
  (let* ((s (if (= *show-vram* 1) (+ 1024 (* 65536 512)) (display-size))) (w (logand s #xFFFF)) (h (ash s -16)))
    (cond ((or (and (= *show-vram* 0) (not (gpu-display-enabled-p *gpu*))) (= w 0) (= h 0))
           (present:present-show-black))
          ;; 1: the presenter's memory cannot show it (24-bit on a Voodoo): the picture below
          ((and (= *vk-raster* 1)
                (= (if (= *show-vram* 1)
                       (present:present-raster-show 0 0 1024 512 0)
                       (present:present-raster-show (gpu-disp-x *gpu*) (gpu-disp-y *gpu*) w h
                                                    (if (gpu-24bit-p *gpu*) 1 0)))
                   0))
           nil)
          (t (when (= *vk-raster* 1)
               (if (= *show-vram* 1)
                   (ps1-vram-readback 0 0 1024 512)
                   (let ((hw (if (gpu-24bit-p *gpu*) (ash (+ (* w 3) 1) -1) w)))
                     (declare (type u32 hw))
                     (ps1-vram-readback (gpu-disp-x *gpu*) (gpu-disp-y *gpu*) hw h))))
             (ps1-show-pixels))))
  nil)
