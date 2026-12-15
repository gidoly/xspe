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
  (mxdx12:mx-dx12-before-read gva bytes) nil)

(defun mx-flush-targets ()
  "write back dirty render targets and flush pending DX12 presenter work"
  (let ((p present:*present*))
    (when (and p (/= (present:pr-open p) 0)) (mxdx12:mx-dx12-flush-targets p)))
  nil)

(defun mx-event (ch kind)
  "handle Maxwell clear/draw/texture-draw/compute events from puller/draw.lisp on the DX12 presenter"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (macrolet ((fx12 (r) `(/ (float (sext 32 (reg-3d ch ,r)) 1d0) 4096.0d0))
               (fx32 (hi lo) `(/ (float (sext 64 (logior (ash (reg-3d ch ,hi) 32) (reg-3d ch ,lo))) 1d0) 4294967296.0d0)))
      (cond ((= kind +mx-event-launch+) (mx-comp-launch p ch))
            ((and p (/= (present:pr-open p) 0))
             (case kind
               (#.+mx-event-clear+ (mxdx12:mx-dx12-clear p ch))
               (#.+mx-event-draw+ (mxdx12:mx-dx12-draw p ch))
               (#.+mx-event-draw-texture+
                (mxdx12:mx-dx12-draw-texture
                 p ch (logior (ash (logand (reg-3d ch draw-texture-src-sampler) #xFFF) 20)
                              (logand (reg-3d ch draw-texture-src-texture) #xFFFFF))
                 (fx12 draw-texture-dst-x0) (fx12 draw-texture-dst-y0)
                 (fx12 draw-texture-dst-width) (fx12 draw-texture-dst-height)
                 (fx32 draw-texture-dx-du-int draw-texture-dx-du-frac)
                 (fx32 draw-texture-dy-dv-int draw-texture-dy-dv-frac)
                 (fx12 draw-texture-src-x0) (fx12 draw-texture-src-y0))))))))
  nil)

(defun mx-present-image (p img)
  (declare (type present:present p) (type (unsigned-byte 32) img))
  (if (/= img 0) (progn (present:present-frame-end p img) 1) (progn (present:present-show-black) 0)))

(defun mx-show (gva width height)
  "present the DX12 color target at guest VA GVA (or show black when GVA = 0)"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height) (ignorable width height))
  (let ((p present:*present*))
    (when (or (null p) (= (present:pr-open p) 0)) (return-from mx-show 0))
    (if (= gva 0)
        (mx-present-image p 0)
        (let ((img (mxdx12:mx-dx12-target-at gva)))
          (mx-present-image p (if (/= img 0) img mxdx12:*mx-dx12-last-image*))))))

(defun mx-show-cpu-pixel (fmt v)
  "decode guest framebuffer pixel V of NvColorFormat FMT (1 RGBA8, 2 RGBX8, 4 RGB565, 5 BGRA8, 6 RGBA5551, 7 RGBA4444) into ABGR/RGBA8"
  (declare (type (unsigned-byte 32) fmt v))
  (flet ((e5 (c) (logior (ash c 3) (ash c -2))))
    (case fmt
      (1 (wrap 32 v))
      (2 (wrap 32 (logior v #xFF000000)))
      (4 (let ((r (ldb (byte 5 11) v)) (g (ldb (byte 6 5) v)) (b (ldb (byte 5 0) v)))
           (declare (type (unsigned-byte 32) r g b))
           (logior (e5 r) (ash (logior (ash g 2) (ash g -4)) 8) (ash (e5 b) 16) #xFF000000)))
      (5 (logior (logand v #xFF00FF00) (ash (logand v #xFF) 16) (ldb (byte 8 16) v)))
      (6 (let ((r (ldb (byte 5 11) v)) (g (ldb (byte 5 6) v)) (b (ldb (byte 5 1) v))
               (a (if (/= (logand v 1) 0) #xFF000000 0)))
           (declare (type (unsigned-byte 32) r g b a))
           (logior (e5 r) (ash (e5 g) 8) (ash (e5 b) 16) a)))
      (7 (let ((r (* (ldb (byte 4 12) v) 17)) (g (* (ldb (byte 4 8) v) 17))
               (b (* (ldb (byte 4 4) v) 17)) (a (* (ldb (byte 4 0) v) 17)))
           (declare (type (unsigned-byte 32) r g b a))
           (logior r (ash g 8) (ash b 16) (ash a 24))))
      (otherwise 0))))

(defun mx-show-cpu-read (addr bpp)
  "read a BPP-byte pixel (2 or 4) at physical address ADDR"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) bpp))
  (if (= bpp 2)
      (if (= (logand addr 1) 0)
          (wmem-read 16 addr)
          (logior (wmem-read 8 addr) (ash (wmem-read 8 (+ addr 1)) 8)))
      (if (= (logand addr 3) 0)
          (wmem-read 32 addr)
          (logior (wmem-read 8 addr) (ash (wmem-read 8 (+ addr 1)) 8)
                  (ash (wmem-read 8 (+ addr 2)) 16) (ash (wmem-read 8 (+ addr 3)) 24)))))

(defun mx-show-cpu-buffer (cpu-addr width height pitch layout block-height-log2 format
                           crop-l crop-t crop-r crop-b transform cpu-bytes)
  "present a CPU-mapped guest framebuffer on DX12 (with crop & transform) -> 1 when shown, 0 when refused"
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes))
  (unless (or (= format 1) (= format 2) (= format 4) (= format 5) (= format 6) (= format 7))
    (return-from mx-show-cpu-buffer 0))
  (when (or (= width 0) (= height 0) (= pitch 0) (= cpu-bytes 0))
    (return-from mx-show-cpu-buffer 0))
  (let* ((bpp (if (or (= format 4) (= format 6) (= format 7)) 2 4))
         (bh (min block-height-log2 5))
         (wb (max pitch (* width bpp)))
         (w64 width) (h64 height) (p64 pitch) (b64 bpp)
         (need (if (= layout 3) (mx-bl-size wb height 1 bh 0) (+ (* (- h64 1) p64) (* w64 b64))))
         (has-crop (and (> crop-r crop-l) (<= crop-r width) (> crop-b crop-t) (<= crop-b height)))
         (x0 (if has-crop crop-l 0)) (y0 (if has-crop crop-t 0))
         (sw (if has-crop (- crop-r crop-l) width)) (sh (if has-crop (- crop-b crop-t) height))
         (rot90 (/= (logand transform 4) 0))
         (dw (if rot90 sh sw)) (dh (if rot90 sw sh)))
    (declare (type (unsigned-byte 32) bpp bh wb x0 y0 sw sh dw dh) (type (unsigned-byte 64) w64 h64 p64 b64 need))
    (when (or (= need 0) (> need cpu-bytes) (= (present:present-picture dw dh) 0))
      (return-from mx-show-cpu-buffer 0))
    (let ((pa (ldb (byte 39 0) cpu-addr)))
      (declare (type (unsigned-byte 64) pa))
      (dotimes (dy dh)
        (dotimes (dx dw)
          (let ((px (if rot90 dy dx))
                (py (if rot90 (- (- sh 1) dx) dy)))
            (declare (type (unsigned-byte 32) px py))
            (when (/= (logand transform 1) 0) (setq px (- (- sw 1) px)))
            (when (/= (logand transform 2) 0) (setq py (- (- sh 1) py)))
            (let* ((sx (+ x0 px)) (sy (+ y0 py)) (sx64 sx) (sy64 sy)
                   (off (if (= layout 3) (mx-bl-offset (* sx bpp) sy 0 wb height bh 0) (+ (* sy64 p64) (* sx64 b64))))
                   (raw (if (<= (+ off b64) cpu-bytes) (mx-show-cpu-read (+ pa off) bpp) 0)))
              (declare (type (unsigned-byte 32) sx sy raw) (type (unsigned-byte 64) sx64 sy64 off))
              (present:present-picture-put (+ (* dy dw) dx) (mx-show-cpu-pixel format raw)))))))
    (present:present-show) 1))

(defun mx-show-buffer (cpu-addr width height pitch layout block-height-log2 format
                       crop-l crop-t crop-r crop-b transform cpu-bytes)
  "present GPU render target or CPU guest framebuffer through DX12"
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes))
  (let ((p present:*present*))
    (when (or (null p) (= (present:pr-open p) 0)) (return-from mx-show-buffer 0))
    (if (= cpu-addr 0)
        (mx-present-image p 0)
        (let ((img (mxdx12:mx-dx12-target-for-cpu cpu-addr width height)))
          (if (/= img 0)
              (mx-present-image p img)
              (mx-show-cpu-buffer cpu-addr width height pitch layout block-height-log2 format
                                  crop-l crop-t crop-r crop-b transform cpu-bytes))))))
