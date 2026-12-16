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
