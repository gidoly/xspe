;;;; gpudx12.lisp - Switch 3D engine events routed to the Maxwell Direct3D 12 lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Thin machine glue binding SM53/Maxwell engine and Horizon display callbacks
;;;; (MX-WROTE, MX-BEFORE-READ, MX-FLUSH-TARGETS, MX-EVENT, MX-SHOW, MX-SHOW-BUFFER)
;;;; to src/isel/mxdx12.lisp (package MXDX12) and src/present/dx12*.lisp.

(in-package :isa.sm53)

(defun mx-wrote (gva bytes)
  "guest GPU memory write notification (texture and render-target cache invalidation)"
  (declare (type (unsigned-byte 64) gva bytes))
  (present::texcache-wrote gva bytes)
  (mxdx12:mx-dx12-wrote gva bytes)
  nil)

(defun mx-before-read (gva bytes)
  "hook before GPU or CPU reads guest memory at [GVA, GVA + BYTES)"
  (declare (type (unsigned-byte 64) gva bytes))
  (mxdx12:mx-dx12-before-read gva bytes)
  nil)

(defun mx-flush-targets ()
  "write back dirty render targets and flush pending DX12 presenter work"
  (let ((p present:*present*))
    (when (and p (/= (present:pr-open p) 0))
      (mxdx12:mx-dx12-flush-targets p)))
  nil)

(defun mx-dx12-draw-texture (p ch)
  "execute a 3D engine DRAW_TEXTURE (0x420..0x42B) on color target 0 via a DX12 textured quad"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (present:present-frame p)
  (let ((gfx *mx-gfx*)
        (cg present::*present-clear-gfx*)
        (c mxdx12:*mx-dx12-units*))
    (mx-derive-targets ch gfx)
    (mx-derive-viewports ch gfx)
    (mx-derive-raster ch gfx)
    (mx-derive-tests ch gfx)
    (mx-derive-blend ch gfx)
    (let* ((handle (logior (ash (logand (reg-3d ch draw-texture-src-sampler) #xFFF) 20)
                           (logand (reg-3d ch draw-texture-src-texture) #xFFFFF)))
           (x0 (/ (float (sext 32 (reg-3d ch draw-texture-dst-x0)) 1d0) 4096.0d0))
           (y0 (/ (float (sext 32 (reg-3d ch draw-texture-dst-y0)) 1d0) 4096.0d0))
           (w (/ (float (sext 32 (reg-3d ch draw-texture-dst-width)) 1d0) 4096.0d0))
           (h (/ (float (sext 32 (reg-3d ch draw-texture-dst-height)) 1d0) 4096.0d0))
           (du (/ (float (sext 64 (logior (ash (reg-3d ch draw-texture-dx-du-int) 32)
                                          (reg-3d ch draw-texture-dx-du-frac))) 1d0) 4294967296.0d0))
           (dv (/ (float (sext 64 (logior (ash (reg-3d ch draw-texture-dy-dv-int) 32)
                                          (reg-3d ch draw-texture-dy-dv-frac))) 1d0) 4294967296.0d0))
           (sx0 (/ (float (sext 32 (reg-3d ch draw-texture-src-x0)) 1d0) 4096.0d0))
           (sy0 (/ (float (sext 32 (reg-3d ch draw-texture-src-y0)) 1d0) 4096.0d0))
           (lower-left (/= (gfx-ref gfx coordinates origin-bottom) 0)))
      (declare (type (unsigned-byte 32) handle) (type double-float x0 y0 w h du dv sx0 sy0))
      (when (or (= w 0.0d0) (= h 0.0d0))
        (return-from mx-dx12-draw-texture nil))
      (when lower-left
        (setq y0 (- y0 h)
              sy0 (+ sy0 (* dv h))
              dv (- dv)))
      (let ((image (mxdx12::mx-dx12-texture-at p ch 0 handle)))
        (declare (type (unsigned-byte 32) image))
        (when (or (= image 0)
                  (/= (gfx-ref gfx texture 0 kind) (gfx-code texture-kind d2))
                  (/= (mxdx12::mx-dx12-texture-kind (gfx-ref gfx texture 0 format)) 0))
          (return-from mx-dx12-draw-texture nil))
        (let* ((code (gfx-ref gfx texture 0 format))
               (dxf0 (isa.dx12:dx12-format-of code :texture))
               (srgb-dxf (if (/= (gfx-ref gfx texture 0 srgb) 0) (isa.dx12:dx12-srgb-format dxf0) 0))
               (host-dxf (if (/= srgb-dxf 0) srgb-dxf dxf0))
               (tslot (mxdx12::mx-dx12-target-slot-of image))
               (tdxf (if (< tslot (mxdx12::+mx-dx12-targets+))
                         (aref (mxdx12::mxdtc-dxgifmt mxdx12::*mx-dx12-tcache*) tslot)
                         0))
               (srv-dxf (if (and (/= tdxf 0) (isa.dx12:dx12-depth-format-p tdxf)) tdxf host-dxf))
               (tex-w (max 1 (gfx-ref gfx texture 0 width)))
               (tex-h (max 1 (gfx-ref gfx texture 0 height)))
               (levels (mxdx12::mx-dx12-tex-levels tex-w tex-h (gfx-ref gfx texture 0 depth)
                                                   nil (gfx-ref gfx texture 0 levels)))
               (srv (mxdx12::mx-dx12-srv image srv-dxf 0 (mxdx12::mx-dx12-swizzle code 0) levels))
               (smp (mxdx12::mx-dx12-sampler p 0 0 0))
               (pw (max 1 (gfx-ref gfx pass width)))
               (ph (max 1 (gfx-ref gfx pass height)))
               (ca (gfx-ref gfx attachment 0 address))
               (cf (gfx-ref gfx color-target 0 format))
               (cdxf (if (/= cf 0) (isa.dx12:dx12-format-of cf :color) 0))
               (cxfm (if (/= cf 0) (isa.dx12:dx12-format-transform cf :color) 1)))
          (declare (type (unsigned-byte 32) code dxf0 srgb-dxf host-dxf tslot tdxf srv-dxf
                         tex-w tex-h levels srv smp pw ph cf cdxf cxfm)
                   (type (unsigned-byte 64) ca))
          (when (or (= srv 0) (= smp 0) (= (gfx-ref gfx color-target count) 0)
                    (= ca 0) (= cdxf 0) (/= cxfm 0))
            (return-from mx-dx12-draw-texture nil))
          (let ((dst-img (mxdx12::mx-dx12-target ca pw ph cf nil
                                                 (gfx-ref gfx attachment 0 layout)
                                                 (gfx-ref gfx attachment 0 pitch)
                                                 (gfx-ref gfx attachment 0 tile-mode))))
            (declare (type (unsigned-byte 32) dst-img))
            (when (or (= dst-img 0) (= dst-img image))
              (return-from mx-dx12-draw-texture nil))
            (let* ((alpha-en (gfx-ref gfx alpha-test enable))
                   (alpha-cmp (logand (gfx-ref gfx alpha-test compare) 7))
                   (alpha-ref (if (= alpha-en 1) (gfx-ref gfx alpha-test reference) 0.0))
                   (vs (present:present-dx12-ensure-tex-vs p))
                   (ps (present:present-dx12-texture-ps p alpha-en alpha-cmp)))
              (declare (type (unsigned-byte 8) alpha-en alpha-cmp)
                       (type single-float alpha-ref)
                       (type (unsigned-byte 64) vs ps))
              (when (or (= vs 0) (= ps 0))
                (return-from mx-dx12-draw-texture nil))
              (present:present-target-use image 1)
              (present:present-target-use dst-img 0)
              (mxdx12::mx-dx12-mark-target-dirty dst-img)
              (setq mxdx12:*mx-dx12-last-image* dst-img)
              (let* ((fpw (float pw 1d0))
                     (fph (float ph 1d0))
                     (nx0 (float (- (/ (* 2.0d0 x0) fpw) 1.0d0) 1.0))
                     (nx1 (float (- (/ (* 2.0d0 (+ x0 w)) fpw) 1.0d0) 1.0))
                     (ny0 (float (if lower-left
                                     (- (/ (* 2.0d0 y0) fph) 1.0d0)
                                     (- 1.0d0 (/ (* 2.0d0 y0) fph)))
                                 1.0))
                     (ny1 (float (if lower-left
                                     (- (/ (* 2.0d0 (+ y0 h)) fph) 1.0d0)
                                     (- 1.0d0 (/ (* 2.0d0 (+ y0 h)) fph)))
                                 1.0))
                     (su (/ 1.0d0 (float tex-w 1d0)))
                     (sv (/ 1.0d0 (float tex-h 1d0)))
                     (u0 (float (* sx0 su) 1.0))
                     (v0 (float (* sy0 sv) 1.0))
                     (u1 (float (* (+ sx0 (* du w)) su) 1.0))
                     (v1 (float (* (+ sy0 (* dv h)) sv) 1.0))
                     (cb-off (present:present-upload 256 256)))
                (declare (type double-float fpw fph su sv)
                         (type single-float nx0 nx1 ny0 ny1 u0 v0 u1 v1)
                         (type (unsigned-byte 32) cb-off))
                (present:present-put32 (wrap 32 (+ cb-off 0)) (f32-bits nx0))
                (present:present-put32 (wrap 32 (+ cb-off 4)) (f32-bits ny0))
                (present:present-put32 (wrap 32 (+ cb-off 8)) (f32-bits nx1))
                (present:present-put32 (wrap 32 (+ cb-off 12)) (f32-bits ny1))
                (present:present-put32 (wrap 32 (+ cb-off 16)) (f32-bits u0))
                (present:present-put32 (wrap 32 (+ cb-off 20)) (f32-bits v0))
                (present:present-put32 (wrap 32 (+ cb-off 24)) (f32-bits u1))
                (present:present-put32 (wrap 32 (+ cb-off 28)) (f32-bits v1))
                (present:present-put32 (wrap 32 (+ cb-off 32)) (f32-bits alpha-ref))
                (present:present-put32 (wrap 32 (+ cb-off 36)) 0)
                (present:present-put32 (wrap 32 (+ cb-off 40)) 0)
                (present:present-put32 (wrap 32 (+ cb-off 44)) 0)
                (present:present-copy-gfx cg gfx)
                (dotimes (i 8)
                  (setf (gfx-ref cg color-target i format) 0
                        (gfx-ref cg attachment i view) 0)
                  (when (> i 0)
                    (setf (gfx-ref cg blend i enable) 0
                          (gfx-ref cg blend i write-enable) 1
                          (gfx-ref cg blend i write-mask) 0)))
                (dotimes (i 16)
                  (setf (gfx-ref cg vertex-attribute i enable) 0))
                (setf (gfx-ref cg color-target count) 1
                      (gfx-ref cg color-target 0 format) cdxf
                      (gfx-ref cg attachment 0 view) (present:present-target-view dst-img)
                      (gfx-ref cg blend count) 1
                      (gfx-ref cg depth-target format) 0
                      (gfx-ref cg depth-target stencil-format) 0
                      (gfx-ref cg depth-attachment view) 0
                      (gfx-ref cg program 0 identity) vs
                      (gfx-ref cg program 1 identity) ps
                      (gfx-ref cg primitive topology) (gfx-code topology triangle-strip)
                      (gfx-ref cg raster polygon-mode-front) (gfx-code polygon-mode fill)
                      (gfx-ref cg raster cull-mode) (gfx-code cull-mode none)
                      (gfx-ref cg raster front-face) (gfx-code front-face counter-clockwise)
                      (gfx-ref cg raster depth-clip) 1
                      (gfx-ref cg depth-bias enable) 0
                      (gfx-ref cg depth test) 0
                      (gfx-ref cg depth write) 0
                      (gfx-ref cg stencil test) 0
                      (gfx-ref cg multisample samples) 1
                      (gfx-ref cg multisample alpha-to-coverage) 0
                      (gfx-ref cg multisample sample-mask) #xFFFFFFFF
                      (gfx-ref cg vertex-binding count) 0
                      (gfx-ref cg viewport count) 1
                      (gfx-ref cg viewport 0 x) 0.0
                      (gfx-ref cg viewport 0 y) 0.0
                      (gfx-ref cg viewport 0 width) (float pw 1.0)
                      (gfx-ref cg viewport 0 height) (float ph 1.0)
                      (gfx-ref cg viewport 0 min-depth) 0.0
                      (gfx-ref cg viewport 0 max-depth) 1.0
                      (gfx-ref cg scissor count) 1)
                (unless (= (mxdx12::mx-dx12-color-kind cf) 0)
                  (setf (gfx-ref cg blend 0 enable) 0))
                ;; UNVERIFIED on RTX 4090: negative scissor rx/ry clamping in draw-texture path.
                (let* ((rx (gfx-ref gfx scissor 0 x))
                       (ry (gfx-ref gfx scissor 0 y))
                       (scx (min (max rx 0) pw))
                       (scy (min (max ry 0) ph))
                       (aw (if (< rx 0) (+ (the (signed-byte 32) (gfx-ref gfx scissor 0 width)) rx) (gfx-ref gfx scissor 0 width)))
                       (ah (if (< ry 0) (+ (the (signed-byte 32) (gfx-ref gfx scissor 0 height)) ry) (gfx-ref gfx scissor 0 height))))
                  (declare (type (signed-byte 32) rx ry scx scy aw ah))
                  (setf (gfx-ref cg scissor 0 x) scx
                        (gfx-ref cg scissor 0 y) scy
                        (gfx-ref cg scissor 0 width) (max 0 (min aw (- pw scx)))
                        (gfx-ref cg scissor 0 height) (max 0 (min ah (- ph scy)))))
                (present:present-pass cg)
                (let ((pso (present:present-pipeline cg)))
                  (declare (type (unsigned-byte 64) pso))
                  (when (/= pso 0)
                    (setf (aref (mxdx12::mxdu-unit-srvs c) 0) srv
                          (aref (mxdx12::mxdu-unit-smps c) 0) smp)
                    (present:host-dx12p-bind-textures 1
                                                      (mxdx12::mxdu-unit-srvs c)
                                                      (mxdx12::mxdu-unit-smps c))
                    (present:present-bind-cbv 0 cb-off)
                    (isa.dx12:dx12-emit-blend-factor (present:pr-arena p) (present:pr-cmd p)
                                                     (gfx-ref gfx blend-constant r)
                                                     (gfx-ref gfx blend-constant g)
                                                     (gfx-ref gfx blend-constant b)
                                                     (gfx-ref gfx blend-constant a))
                    (isa.dx12:dx12-emit-draw (present:pr-cmd p) (gfx-code topology triangle-strip) 0 4 1 0)
                    (setq mxdx12:*mx-dx12-drawn* (+ mxdx12:*mx-dx12-drawn* 1)))))))))))
  nil)

(defun mx-event (ch kind)
  "handle Maxwell clear/draw/texture-draw/compute events from puller/draw.lisp on the DX12 presenter"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (cond ((= kind +mx-event-launch+) (mx-comp-launch p ch))
          ((and p (/= (present:pr-open p) 0))
           (cond ((= kind +mx-event-clear+) (mxdx12:mx-dx12-clear p ch))
                 ((= kind +mx-event-draw+) (mxdx12:mx-dx12-draw p ch))
                 ((= kind +mx-event-draw-texture+) (mx-dx12-draw-texture p ch))))))
  nil)

(defun mx-show (gva width height)
  "present the DX12 color target at guest VA GVA (or show black when GVA = 0)"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height) (ignorable width height))
  (let ((p present:*present*))
    (when (or (null p) (= (present:pr-open p) 0))
      (return-from mx-show 0))
    (if (= gva 0)
        (progn (present:present-show-black) 0)
        (let ((img (mxdx12:mx-dx12-target-at gva)))
          (declare (type (unsigned-byte 32) img))
          (if (/= img 0)
              (progn (present:present-frame-end p img) 1)
              (if (/= mxdx12:*mx-dx12-last-image* 0)
                  (progn (present:present-frame-end p mxdx12:*mx-dx12-last-image*) 1)
                  (progn (present:present-show-black) 0)))))))

(defun mx-show-cpu-pixel (fmt v)
  "decode guest framebuffer pixel V of NvColorFormat FMT into presenter ABGR"
  (declare (type (unsigned-byte 32) fmt v))
  (case fmt
    ((1 2) v)
    (3 (logior (ash (logand v #xFF) 16) (logand v #xFF00)
               (ash (logand v #xFF0000) -16) (logand v #xFF000000)))
    (4 (let ((b (logand v #x1F))
             (g (logand (ash v -5) #x3F))
             (r (logand (ash v -11) #x1F)))
         (declare (type (unsigned-byte 32) r g b))
         (logior #xFF000000 (logior (ash r 3) (ash r -2))
                 (ash (logior (ash g 2) (ash g -4)) 8)
                 (ash (logior (ash b 3) (ash b -2)) 16))))
    (otherwise 0)))

(defun mx-show-cpu-buffer (cpu-addr width height pitch layout block-height-log2 format
                           crop-l crop-t crop-r crop-b transform cpu-bytes)
  "present a CPU-mapped guest framebuffer on DX12"
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes)
           (ignorable transform))
  (let* ((bpp (if (= format 4) 2 4))
         (cl (min crop-l width)) (ct (min crop-t height))
         (cr (if (= crop-r 0) width (min crop-r width)))
         (cb (if (= crop-b 0) height (min crop-b height)))
         (cw (if (> cr cl) (- cr cl) 0))
         (ch (if (> cb ct) (- cb ct) 0))
         (wb (if (> pitch 0) (* pitch bpp) (* width bpp)))
         (span (if (= layout 3) (mx-bl-size wb height 1 block-height-log2 0) (* wb height))))
    (declare (type (unsigned-byte 32) bpp cl ct cr cb cw ch wb span))
    (when (or (= width 0) (= height 0) (= cw 0) (= ch 0) (> span cpu-bytes))
      (present:present-show-black)
      (return-from mx-show-cpu-buffer 0))
    (present:present-picture cw ch)
    (let ((pa (ldb (byte 39 0) cpu-addr)))
      (declare (type (unsigned-byte 64) pa))
      (dotimes (dy ch)
        (dotimes (dx cw)
          (let* ((sx (+ cl dx)) (sy (+ ct dy))
                 (off (if (= layout 3)
                          (mx-bl-offset (* sx bpp) sy 0 wb height block-height-log2 0)
                          (+ (* sy wb) (* sx bpp))))
                 (raw (if (< (+ off bpp) cpu-bytes)
                          (if (= bpp 2) (wmem-read 16 (+ pa off)) (wmem-read 32 (+ pa off)))
                          0)))
            (declare (type (unsigned-byte 32) sx sy off raw))
            (present:present-picture-put (+ (* dy cw) dx) (mx-show-cpu-pixel format raw))))))
    (present:present-show)
    1))

(defun mx-show-buffer (cpu-addr width height pitch layout block-height-log2 format
                       crop-l crop-t crop-r crop-b transform cpu-bytes)
  "present GPU render target or CPU guest framebuffer through DX12"
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes))
  (let ((p present:*present*))
    (when (or (null p) (= (present:pr-open p) 0))
      (return-from mx-show-buffer 0))
    (when (= cpu-addr 0)
      (present:present-show-black)
      (return-from mx-show-buffer 0))
    (let ((img (mxdx12:mx-dx12-target-for-cpu cpu-addr width height)))
      (declare (type (unsigned-byte 32) img))
      (if (/= img 0)
          (progn (present:present-frame-end p img) 1)
          (mx-show-cpu-buffer cpu-addr width height pitch layout block-height-log2 format
                              crop-l crop-t crop-r crop-b transform cpu-bytes)))))
