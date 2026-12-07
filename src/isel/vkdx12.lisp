;;;; vkdx12.lisp - thin Vulkan -> Direct3D 12 translator derived via core:gfx and spvdxil.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Routes guest Vulkan commands (defvk -> core:gfx) through isa.dx12's
;;;; costed state/operation planners (dx12-state-change-plan, dx12-op-plan,
;;;; dx12-op-case), canonical core:texfmt format selection, and the SAT-proved
;;;; SPIR-V -> DXIL shader translator (isel:spv->dxil-translate). Runs against
;;;; the dedicated DX12 presenter (src/present/dx12*.lisp).

(defpackage :vkdx12
  (:use :cl :core)
  (:export
    #:vkdx12-state #:make-vkdx12-state #:*vkdx12*
    #:vkdx12-vk #:vkdx12-gfx #:vkdx12-arena #:vkdx12-color-img #:vkdx12-depth-img
    #:vk->dx12-format #:vk->dx12-copy-gfx
    #:vkdx12-lower-command #:vkdx12-reset #:vkdx12-set-targets
    #:vkdx12-flush-ops #:vkdx12-step
    #:vkdx12-define-compute-shader #:vkdx12-dispatch-uav))

(in-package :vkdx12)

;;; ---- 1. Derived canonical format map: VkFormat -> core:texfmt -> DXGI_FORMAT ----

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vkdx12-prefix-p (prefix s)
    (let ((n (length prefix)))
      (and (>= (length s) n) (string= s prefix :end1 n))))

  (defun vkdx12-derive-format-pairs ()
    "Derive all (vk-code . dxgi-code) pairs by matching canonical core:texfmt specs."
    (let ((vks nil)
          (dxs nil)
          (seen-vk nil)
          (out nil))
      (dolist (f core::*texfmts*)
        (when (core::tf-host f)
          (let ((nm (string (core::tf-name f))))
            (cond
              ((and (vkdx12-prefix-p "VK_FORMAT_" nm)
                    (not (member (core::tf-code f) seen-vk :test #'eql)))
               (push (core::tf-code f) seen-vk)
               (push f vks))
              ((vkdx12-prefix-p "DXGI_FORMAT_" nm)
               (push f dxs))))))
      (dolist (vf (nreverse vks))
        (let ((plan (core::texfmt-select vf (reverse dxs) :swizzle nil)))
          (when plan
            (push (cons (core::tf-code vf) (core::tf-code (getf plan :host))) out))))
      (nreverse out))))

(defmacro define-vk->dx12-format-map ()
  `(defun vk->dx12-format (vk-fmt)
     "Translate a VkFormat code to its canonical core:texfmt-derived DXGI_FORMAT code."
     (declare (type u32 vk-fmt))
     (case vk-fmt
       ,@(mapcar (lambda (p) `(,(car p) ,(cdr p))) (vkdx12-derive-format-pairs))
       (otherwise 0))))

(define-vk->dx12-format-map)

;;; ---- 2. Derived core:gfx state synchronization (defvk -> core:gfx -> DX12) ----

(defmacro define-vk->dx12-copy-gfx ()
  "Generate static-Lisp copy of core:gfx from guest vk-model, converting VkFormat fields via vk->dx12-format."
  (let ((fmt-fields '(("COLOR-TARGET" "FORMAT")
                      ("DEPTH-TARGET" "FORMAT")
                      ("DEPTH-TARGET" "STENCIL-FORMAT")
                      ("VERTEX-ATTRIBUTE" "FORMAT"))))
    `(defun vk->dx12-copy-gfx (src dst)
       (declare (type core:gfx src dst))
       ,@(mapcar (lambda (f)
                   (let* ((acc (core::gfx-sym 'gfx (core::gff-slot f)))
                          (is-fmt (member (list (symbol-name (core::gff-group f))
                                                (symbol-name (core::gff-name f)))
                                          fmt-fields :test #'equal)))
                     (if (and (core::gff-index f) (not (core::gff-count f)))
                         `(dotimes (i ,(core::gff-index f))
                            (setf (aref (,acc dst) i)
                                  ,(if is-fmt `(vk->dx12-format (aref (,acc src) i)) `(aref (,acc src) i))))
                         `(setf (,acc dst)
                                ,(if is-fmt `(vk->dx12-format (,acc src)) `(,acc src))))))
                 core::*gfx-fields*)
       0)))

(define-vk->dx12-copy-gfx)

;;; ---- 3. Derived state-change lowering from isa.vk writes -> isa.dx12 plan ----

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vkdx12-dx12-fields (fields)
    (mapcar (lambda (gf)
              (list (intern (symbol-name (first gf)) :isa.dx12)
                    (intern (symbol-name (second gf)) :isa.dx12)))
            fields))

  (defun vkdx12-emit-step-form (cmd-spec a cmd g pso-dirty-sym)
    (let ((method (second cmd-spec)))
      (cond
        ((string= method "RSSetViewports") `(isa.dx12:dx12-emit-viewports ,a ,cmd ,g))
        ((string= method "RSSetScissorRects") `(isa.dx12:dx12-emit-scissors ,a ,cmd ,g))
        ((string= method "IASetPrimitiveTopology")
         `(isa.dx12:dx12-emit-topology ,cmd (core:gfx-primitive-topology ,g)))
        ((string= method "OMSetBlendFactor")
         `(isa.dx12:dx12-emit-blend-factor ,a ,cmd
                                            (core:gfx-blend-constant-r ,g)
                                            (core:gfx-blend-constant-g ,g)
                                            (core:gfx-blend-constant-b ,g)
                                            (core:gfx-blend-constant-a ,g)))
        ((string= method "OMSetStencilRef")
         `(isa.dx12:dx12-emit-stencil-ref ,cmd (core:gfx-ref ,g stencil-face 0 reference)))
        ((string= method "IASetVertexBuffers") `(isa.dx12:dx12-emit-vertex-buffers ,a ,cmd ,g))
        ((string= method "IASetIndexBuffer")
         `(when (/= (core:gfx-index-address ,g) 0)
            (isa.dx12:dx12-emit-index-buffer ,a ,cmd (core:gfx-index-address ,g)
                                             (ldb (byte 32 0) (core:gfx-index-size ,g))
                                             (core:gfx-index-type ,g))))
        ((string= method "OMSetRenderTargets") `(isa.dx12:dx12-emit-render-targets ,a ,cmd ,g))
        ((string= method "SetPipelineState") `(setf ,pso-dirty-sym 1))
        (t nil)))))

(defmacro vkdx12-lower-command (vk-cmd-name arena cmd-list dst-gfx pso-dirty-place)
  "At compile time, plan D3D12 emissions for VK-CMD-NAME via isa.vk:vk-writes -> dx12-state-change-plan."
  (let* ((writes (vkdx12-dx12-fields (isa.vk:vk-writes vk-cmd-name)))
         (plan (isa.dx12:dx12-state-change-plan writes :pipeline-cached t))
         (forms (remove nil (mapcar (lambda (c) (vkdx12-emit-step-form c arena cmd-list dst-gfx pso-dirty-place))
                                    (getf plan :commands)))))
    `(progn ,@forms 0)))

;;; ---- 4. Translator runtime state & operation execution ----

(defstruct (vkdx12-state (:conc-name vx-))
  (vk (isa.vk:make-vk-model) :type isa.vk::vk-model)
  (gfx (core:make-gfx) :type core:gfx)
  (clear-serial 0 :type u32)
  (draw-serial 0 :type u32)
  (pso-dirty 1 :type u1)
  (color-img 0 :type u32)
  (depth-img 0 :type u32))

(declaim (type vkdx12-state *vkdx12*))
(defvar *vkdx12* (make-vkdx12-state))

(defun vkdx12-vk () (vx-vk *vkdx12*))
(defun vkdx12-gfx () (vx-gfx *vkdx12*))
(defun vkdx12-arena () (isa.vk:vkm-arena (vx-vk *vkdx12*)))

(defun vkdx12-set-targets (color-img depth-img)
  (declare (type u32 color-img depth-img))
  (setf (vx-color-img *vkdx12*) color-img
        (vx-depth-img *vkdx12*) depth-img)
  0)

(defun vkdx12-reset ()
  (let ((s *vkdx12*))
    (isa.vk:vka-reset (isa.vk:vkm-arena (vx-vk s)))
    (setf (isa.vk::vkm-pipe-count (vx-vk s)) 0
          (isa.vk::vkm-set-count (vx-vk s)) 0
          (core:gfx-clear-serial (isa.vk:vkm-gfx (vx-vk s))) 0
          (core:gfx-draw-serial (isa.vk:vkm-gfx (vx-vk s))) 0
          (vx-clear-serial s) 0
          (vx-draw-serial s) 0
          (vx-pso-dirty s) 1
          (vx-color-img s) 0
          (vx-depth-img s) 0)
    0))

(defun vkdx12-flush-ops ()
  "Sync core:gfx from guest vk-model to host DX12 state and dispatch pending clear/draw via dx12-op-case."
  (let* ((s *vkdx12*)
         (vg (isa.vk:vkm-gfx (vx-vk s)))
         (dg (vx-gfx s))
         (cimg (vx-color-img s))
         (dimg (vx-depth-img s)))
    (declare (type core:gfx vg dg) (type u32 cimg dimg))
    (vk->dx12-copy-gfx vg dg)
    (when (/= cimg 0)
      (setf (core:gfx-ref dg attachment 0 view) (present:present-target-view cimg)))
    (when (/= dimg 0)
      (setf (core:gfx-depth-attachment-view dg) (present:present-target-view dimg)))
    (let ((cs (core:gfx-clear-serial vg)))
      (declare (type u32 cs))
      (when (/= cs (vx-clear-serial s))
        (setf (vx-clear-serial s) cs)
        (let ((asp (core:gfx-clear-aspects vg)))
          (declare (type u32 asp))
          (when (/= (logand asp 1) 0)
            (isa.dx12:dx12-op-case clear (:aspects 1)
              (("ID3D12GraphicsCommandList" "ClearRenderTargetView")
               (present:present-clear cimg 0
                                      (core:gfx-clear-r vg) (core:gfx-clear-g vg)
                                      (core:gfx-clear-b vg) (core:gfx-clear-a vg)
                                      (core:gfx-clear-depth vg) (core:gfx-clear-stencil vg)
                                      (core:gfx-clear-x vg) (core:gfx-clear-y vg)
                                      (core:gfx-clear-width vg) (core:gfx-clear-height vg)
                                      1))))
          (when (/= (logand asp 6) 0)
            (isa.dx12:dx12-op-case clear (:aspects 2)
              (("ID3D12GraphicsCommandList" "ClearDepthStencilView")
               (present:present-clear 0 dimg
                                      0.0 0.0 0.0 1.0
                                      (core:gfx-clear-depth vg) (core:gfx-clear-stencil vg)
                                      (core:gfx-clear-x vg) (core:gfx-clear-y vg)
                                      (core:gfx-clear-width vg) (core:gfx-clear-height vg)
                                      (logand asp 6))))))))
    (let ((ds (core:gfx-draw-serial vg)))
      (declare (type u32 ds))
      (when (/= ds (vx-draw-serial s))
        (setf (vx-draw-serial s) ds)
        (when (= (vx-pso-dirty s) 1)
          (present:present-pipeline dg)
          (setf (vx-pso-dirty s) 0))
        (present:present-pass dg)
        (if (= (core:gfx-draw-kind vg) (core:gfx-code draw-kind direct))
            (present:present-draw dg
                                  (core:gfx-draw-count vg) (core:gfx-draw-instances vg)
                                  (core:gfx-draw-first vg) (core:gfx-draw-first-instance vg)
                                  0 0 0 0)
            (present:present-draw dg
                                  0 (core:gfx-draw-instances vg)
                                  0 (core:gfx-draw-first-instance vg)
                                  1 (core:gfx-draw-count vg)
                                  (core:gfx-draw-first vg) (core:gfx-draw-vertex-offset vg)))))
    0))

(defun vkdx12-step (vk-cmd-id)
  "Lowered command hook after a guest vk/vkCmd* executes; dirties PSO on pipeline binds and flushes ops."
  (declare (type u32 vk-cmd-id))
  (when (/= vk-cmd-id 0)
    (setf (vx-pso-dirty *vkdx12*) 1))
  (vkdx12-flush-ops))

;;; ---- 5. SPIR-V -> DXIL shader translation via isel:spv->dxil-translate ----

(defmacro vkdx12-define-compute-shader (var-name len-name ops)
  "Translate SPIR-V SSA OPS into a static DXBC+DXIL byte array using isel:spv->dxil-translate."
  (multiple-value-bind (bytes len) (isel:spv->dxil-translate ops)
    `(progn
       (declaim (type (simple-array u8 (65536)) ,var-name)
                (type u32 ,len-name))
       (defvar ,var-name
         (let ((a (make-array 65536 :element-type 'u8 :initial-element 0)))
           ,@(loop for i below len collect `(setf (aref a ,i) ,(aref bytes i)))
           a))
       (defconstant ,len-name ,len))))

(defun vkdx12-dispatch-uav (cs-bytes cs-len w0 w1 out-img)
  "Create Compute RootSig (u0) + Compute PSO from translated DXIL, run Dispatch(1,1,1) on UAV u0, and copy 4 words into OUT-IMG."
  (declare (type (simple-array u8 (65536)) cs-bytes)
           (type u32 cs-len w0 w1 out-img))
  (let* ((p present:*present*)
         (dev (present:pr-device p))
         (ar (present:pr-arena p))
         (sa (present:present-shader-stage-arena))
         (cmd (if (/= (present:pr-cmd p) 0) (present:pr-cmd p) (present:present-frame p))))
    (declare (type u64 dev cmd))
    (isa.dx12:dx12a-init sa)
    (let ((sh-ptr (isa.dx12:dx12a-alloc sa cs-len 16)))
      (declare (type u64 sh-ptr))
      (when (= sh-ptr 0) (return-from vkdx12-dispatch-uav 0))
      (let ((off (isa.dx12:dx12a-off sa sh-ptr))
            (dst (isa.dx12:dx12a-bytes sa)))
        (declare (type u32 off))
        (dotimes (i cs-len)
          (setf (aref dst (+ off i)) (aref cs-bytes i))))
      (let ((rp (isa.dx12:dx12-alloc ar "Dx12RootParamDesc"))
            (rs-desc (isa.dx12:dx12-alloc ar "Dx12RootSignatureDesc")))
        (isa.dx12:dx12-set ar "Dx12RootParamDesc" rp
                           :parameter-type (isa.dx12:dx12-value "D3D12_ROOT_PARAMETER_TYPE_UAV")
                           :shader-visibility (isa.dx12:dx12-value "D3D12_SHADER_VISIBILITY_ALL")
                           :shader-register 0
                           :register-space 0)
        (isa.dx12:dx12-set ar "Dx12RootSignatureDesc" rs-desc
                           :parameters rp
                           :num-parameters 1
                           :static-samplers 0
                           :num-static-samplers 0
                           :flags 0)
        (let ((rs (isa.dx12:host-dx12-create-root-signature dev rs-desc))
              (cso-desc (isa.dx12:dx12-alloc ar "Dx12ComputePipelineDesc")))
          (declare (type u64 rs cso-desc))
          (when (= rs 0) (return-from vkdx12-dispatch-uav 0))
          (isa.dx12:dx12-set ar "Dx12ComputePipelineDesc" cso-desc
                             :root-signature rs
                             :cs-bytecode sh-ptr
                             :cs-size cs-len)
          (let ((pso (isa.dx12:host-dx12-create-compute-pipeline-state dev cso-desc))
                (uav-buf (isa.dx12:host-dx12-create-committed-buffer
                          dev
                          (isa.dx12:dx12-value "D3D12_HEAP_TYPE_DEFAULT")
                          256
                          (isa.dx12:dx12-value "D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS")
                          (isa.dx12:dx12-value "D3D12_RESOURCE_STATE_COMMON")))
                (uoff (present:present-upload 256 256)))
            (declare (type u64 pso uav-buf) (type u32 uoff))
            (when (or (= pso 0) (= uav-buf 0))
              (when (/= pso 0) (isa.dx12:host-dx12-release pso))
              (when (/= uav-buf 0) (isa.dx12:host-dx12-release uav-buf))
              (isa.dx12:host-dx12-release rs)
              (return-from vkdx12-dispatch-uav 0))
            (present:present-put32 uoff w0)
            (present:present-put32 (wrap 32 (+ uoff 4)) w1)
            (present:present-put32 (wrap 32 (+ uoff 8)) 0)
            (present:present-put32 (wrap 32 (+ uoff 12)) 0)
            (isa.dx12:host-dx12-cmd-copy-buffer-region
             cmd uav-buf 0 (present:host-dx12p-upload-buffer 0) uoff 256)
            (isa.dx12:host-dx12-cmd-resource-barrier-transition
             cmd uav-buf
             (isa.dx12:dx12-value "D3D12_RESOURCE_STATE_COPY_DEST")
             (isa.dx12:dx12-value "D3D12_RESOURCE_STATE_UNORDERED_ACCESS")
             #xFFFFFFFF)
            (isa.dx12:host-dx12-cmd-set-compute-root-signature cmd rs)
            (isa.dx12:host-dx12-cmd-set-pipeline-state cmd pso)
            (isa.dx12:host-dx12-cmd-set-compute-root-unordered-access-view
             cmd 0 (isa.dx12:host-dx12-resource-gpu-virtual-address uav-buf))
            (isa.dx12:host-dx12-cmd-dispatch cmd 1 1 1)
            (isa.dx12:host-dx12-cmd-resource-barrier-uav cmd uav-buf)
            (isa.dx12:host-dx12-cmd-resource-barrier-transition
             cmd uav-buf
             (isa.dx12:dx12-value "D3D12_RESOURCE_STATE_UNORDERED_ACCESS")
             (isa.dx12:dx12-value "D3D12_RESOURCE_STATE_COPY_SOURCE")
             #xFFFFFFFF)
            (present:present-target-use out-img 3) ; COPY_DEST
            (let ((dst-loc (isa.dx12:dx12-alloc ar "Dx12TextureCopyLoc"))
                  (src-loc (isa.dx12:dx12-alloc ar "Dx12TextureCopyLoc")))
              (isa.dx12:dx12-set ar "Dx12TextureCopyLoc" dst-loc
                                 :resource (present:present-target-handle out-img)
                                 :is-footprint 0
                                 :subresource-index 0)
              (isa.dx12:dx12-set ar "Dx12TextureCopyLoc" src-loc
                                 :resource uav-buf
                                 :is-footprint 1
                                 :offset 0
                                 :format (isa.dx12:dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
                                 :width 4 :height 1 :depth 1 :row-pitch 256)
              (isa.dx12:host-dx12-cmd-copy-texture-region cmd dst-loc 0 0 0 src-loc 0))
            (present:present-target-use out-img 0) ; RENDER_TARGET
            (present:present-frame-end p out-img)
            (isa.dx12:host-dx12-release pso)
            (isa.dx12:host-dx12-release uav-buf)
            (isa.dx12:host-dx12-release rs)
            1))))))
