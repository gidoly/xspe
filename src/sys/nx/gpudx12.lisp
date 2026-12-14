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

(defun mx-event (ch kind)
  "handle Maxwell clear/draw/texture-draw/compute events from puller/draw.lisp on the DX12 presenter"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (cond ((= kind +mx-event-launch+) (mx-comp-launch p ch))
          ((and p (/= (present:pr-open p) 0))
           (cond ((= kind +mx-event-clear+) (mxdx12:mx-dx12-clear p ch))
                 ((= kind +mx-event-draw+) (mxdx12:mx-dx12-draw p ch))
                 ((= kind +mx-event-draw-texture+)
                  (mxdx12:mx-dx12-draw-texture
                   p ch
                   (logior (ash (logand (reg-3d ch draw-texture-src-sampler) #xFFF) 20)
                           (logand (reg-3d ch draw-texture-src-texture) #xFFFFF))
                   (/ (float (sext 32 (reg-3d ch draw-texture-dst-x0)) 1d0) 4096.0d0)
                   (/ (float (sext 32 (reg-3d ch draw-texture-dst-y0)) 1d0) 4096.0d0)
                   (/ (float (sext 32 (reg-3d ch draw-texture-dst-width)) 1d0) 4096.0d0)
                   (/ (float (sext 32 (reg-3d ch draw-texture-dst-height)) 1d0) 4096.0d0)
                   (/ (float (sext 64 (logior (ash (reg-3d ch draw-texture-dx-du-int) 32)
                                              (reg-3d ch draw-texture-dx-du-frac))) 1d0) 4294967296.0d0)
                   (/ (float (sext 64 (logior (ash (reg-3d ch draw-texture-dy-dv-int) 32)
                                              (reg-3d ch draw-texture-dy-dv-frac))) 1d0) 4294967296.0d0)
                   (/ (float (sext 32 (reg-3d ch draw-texture-src-x0)) 1d0) 4096.0d0)
                   (/ (float (sext 32 (reg-3d ch draw-texture-src-y0)) 1d0) 4096.0d0)))))))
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
