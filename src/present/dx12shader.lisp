;;;; dx12shader.lisp - built-in DXIL vertex and pixel shaders for the Direct3D 12 presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Emits Shader Model 6.0 DXBC+DXIL containers using src/isa/dxil/emit.lisp
;;;; in the static subset (no consing, no external shader compiler) and places
;;;; their bytes into a dx12-arena so CreateGraphicsPipelineState takes valid
;;;; host bytecode pointers.

(in-package :present)

(declaim (type dxil-module *dx12-shader-mod*))
(defvar *dx12-shader-mod* (make-dxil-module))

(defun dx12-copy-dxil-to-arena (m a)
  "Finalize DXIL-MODULE M and copy its DXBC container into DX12-ARENA A.
   Returns host pointer (or 0 on failure); (dxm-out-len m) holds the byte length."
  (declare (type dxil-module m) (type dx12-arena a))
  (let* ((len (dxil-finish m))
         (addr (if (> len 0) (dx12a-alloc a len 16) 0)))
    (declare (type u32 len) (type u64 addr))
    (when (or (= len 0) (= addr 0))
      (return-from dx12-copy-dxil-to-arena 0))
    (let ((off (dx12a-off a addr))
          (src (dxm-out m))
          (dst (dx12a-bytes a)))
      (declare (type u32 off))
      (dotimes (i len)
        (setf (aref dst (+ off i)) (aref src i))))
    addr))

(defun present-dx12-build-vs (a)
  "Emit a vs_6_0 passthrough vertex shader (TEXCOORD0 pos, TEXCOORD1 col -> SV_Position, COLOR0)."
  (declare (type dx12-arena a))
  (let ((m *dx12-shader-mod*))
    (dxil-init-stage m +dxil-stage-vs+)
    (dxil-add-sig-in m +dxil-sem-texcoord+ 0 0 0 0 #x0F #x0F)
    (dxil-add-sig-in m +dxil-sem-texcoord+ 1 0 0 1 #x0F #x0F)
    (dxil-add-sig-out m +dxil-sem-sv-position+ 0 1 4 0 #x0F #x0F)
    (dxil-add-sig-out m +dxil-sem-color+ 0 0 2 1 #x0F #x0F)
    (dxil-set-viewid m 8 8 1 2 4 8 16 32 64 128)
    (let ((p0 (dxil-emit-load-input m 0 0 0))
          (p1 (dxil-emit-load-input m 0 0 1))
          (p2 (dxil-emit-load-input m 0 0 2))
          (p3 (dxil-emit-load-input m 0 0 3))
          (c0 (dxil-emit-load-input m 1 0 0))
          (c1 (dxil-emit-load-input m 1 0 1))
          (c2 (dxil-emit-load-input m 1 0 2))
          (c3 (dxil-emit-load-input m 1 0 3)))
      (declare (type u32 p0 p1 p2 p3 c0 c1 c2 c3))
      (dxil-emit-store-output m 0 0 0 p0)
      (dxil-emit-store-output m 0 0 1 p1)
      (dxil-emit-store-output m 0 0 2 p2)
      (dxil-emit-store-output m 0 0 3 p3)
      (dxil-emit-store-output m 1 0 0 c0)
      (dxil-emit-store-output m 1 0 1 c1)
      (dxil-emit-store-output m 1 0 2 c2)
      (dxil-emit-store-output m 1 0 3 c3))
    (dx12-copy-dxil-to-arena m a)))

(defun present-dx12-build-ps (a)
  "Emit a ps_6_0 fragment shader (SV_Position, COLOR0 -> SV_Target0)."
  (declare (type dx12-arena a))
  (let ((m *dx12-shader-mod*))
    (dxil-init-stage m +dxil-stage-ps+)
    (dxil-add-sig-in m +dxil-sem-sv-position+ 0 1 4 0 #x0F 0)
    (dxil-add-sig-in m +dxil-sem-color+ 0 0 2 1 #x0F #x0F)
    (dxil-add-sig-out m +dxil-sem-sv-target+ 0 64 0 0 #x0F #x0F)
    (dxil-set-viewid m 8 4 0 0 0 0 1 2 4 8)
    (let ((c0 (dxil-emit-load-input m 1 0 0))
          (c1 (dxil-emit-load-input m 1 0 1))
          (c2 (dxil-emit-load-input m 1 0 2))
          (c3 (dxil-emit-load-input m 1 0 3)))
      (declare (type u32 c0 c1 c2 c3))
      (dxil-emit-store-output m 0 0 0 c0)
      (dxil-emit-store-output m 0 0 1 c1)
      (dxil-emit-store-output m 0 0 2 c2)
      (dxil-emit-store-output m 0 0 3 c3))
    (dx12-copy-dxil-to-arena m a)))

(defun present-dx12-ensure-shaders (p)
  "Build and cache default VS/PS DXIL shaders in P's shader arena if not yet built."
  (when (= (pr-vs-ptr p) 0)
    (dx12a-init (pr-shader-arena p))
    (let ((vp (present-dx12-build-vs (pr-shader-arena p))))
      (declare (type u64 vp))
      (setf (pr-vs-ptr p) vp
            (pr-vs-len p) (dxm-out-len *dx12-shader-mod*)))
    (let ((pp (present-dx12-build-ps (pr-shader-arena p))))
      (declare (type u64 pp))
      (setf (pr-ps-ptr p) pp
            (pr-ps-len p) (dxm-out-len *dx12-shader-mod*))))
  0)
