;;;; dx12vk.lisp - thin Direct3D 12 -> Vulkan translator derived via core:gfx and dxilspv.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Routes guest D3D12 commands (defdx12 -> core:gfx) through isa.vk's costed
;;;; state/operation planners (vk-state-change-plan, vk-op-plan, vk-op-case),
;;;; canonical core:texfmt format selection, and the SAT-proved DXIL -> SPIR-V
;;;; shader translator (isel:dxil->spv-translate). Runs against the Vulkan
;;;; presenter (src/present/*.lisp).

(defpackage :dx12vk
  (:use :cl :core)
  (:export
    #:dx12vk-state #:make-dx12vk-state #:*dx12vk*
    #:dx12vk-dg #:dx12vk-vg #:dx12vk-arena
    #:dx12->vk-format #:dx12->vk-copy-gfx
    #:dx12vk-lower-command #:dx12vk-open #:dx12vk-close #:dx12vk-reset
    #:dx12vk-set-target #:dx12vk-create-graphics-pipeline #:dx12vk-set-pipeline
    #:dx12vk-rs-set-viewports #:dx12vk-rs-set-scissor-rects
    #:dx12vk-om-set-render-targets #:dx12vk-ia-set-primitive-topology
    #:dx12vk-ia-set-vertex-buffers #:dx12vk-clear-rtv #:dx12vk-draw-instanced
    #:dx12vk-flush-ops #:dx12vk-end-frame
    #:dx12vk-define-compute-shader #:dx12vk-dispatch-compute))

(in-package :dx12vk)

;;; ---- 1. Derived canonical format map: DXGI_FORMAT -> core:texfmt -> VkFormat ----

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dx12vk-prefix-p (prefix s)
    (let ((n (length prefix)))
      (and (>= (length s) n) (string= s prefix :end1 n))))

  (defun dx12vk-derive-format-pairs ()
    "Derive all (dxgi-code . vk-code) pairs by matching canonical core:texfmt specs."
    (let ((dxs nil)
          (vks nil)
          (seen-dx nil)
          (out nil))
      (dolist (f core::*texfmts*)
        (when (core::tf-host f)
          (let ((nm (string (core::tf-name f))))
            (cond
              ((and (dx12vk-prefix-p "DXGI_FORMAT_" nm)
                    (not (member (core::tf-code f) seen-dx :test #'eql)))
               (push (core::tf-code f) seen-dx)
               (push f dxs))
              ((dx12vk-prefix-p "VK_FORMAT_" nm)
               (push f vks))))))
      (dolist (df (nreverse dxs))
        (let ((plan (core::texfmt-select df (reverse vks) :swizzle nil)))
          (when plan
            (push (cons (core::tf-code df) (core::tf-code (getf plan :host))) out))))
      (nreverse out))))

(defmacro define-dx12->vk-format-map ()
  `(defun dx12->vk-format (dxgi-fmt)
     "Translate a DXGI_FORMAT code to its canonical core:texfmt-derived VkFormat code."
     (declare (type u32 dxgi-fmt))
     (case dxgi-fmt
       ,@(mapcar (lambda (p) `(,(car p) ,(cdr p))) (dx12vk-derive-format-pairs))
       (otherwise 0))))

(define-dx12->vk-format-map)

;;; ---- 2. Derived core:gfx state synchronization (defdx12 -> core:gfx -> Vulkan) ----

(defmacro define-dx12->vk-copy-gfx ()
  "Generate static-Lisp copy of core:gfx from guest DX12 state, converting DXGI_FORMAT fields via dx12->vk-format."
  (let ((fmt-fields '(("COLOR-TARGET" "FORMAT")
                      ("DEPTH-TARGET" "FORMAT")
                      ("DEPTH-TARGET" "STENCIL-FORMAT")
                      ("VERTEX-ATTRIBUTE" "FORMAT"))))
    `(defun dx12->vk-copy-gfx (src dst)
       (declare (type core:gfx src dst))
       ,@(mapcar (lambda (f)
                   (let* ((acc (core::gfx-sym 'gfx (core::gff-slot f)))
                          (is-fmt (member (list (symbol-name (core::gff-group f))
                                                (symbol-name (core::gff-name f)))
                                          fmt-fields :test #'equal)))
                     (if (and (core::gff-index f) (not (core::gff-count f)))
                         `(dotimes (i ,(core::gff-index f))
                            (setf (aref (,acc dst) i)
                                  ,(if is-fmt `(dx12->vk-format (aref (,acc src) i)) `(aref (,acc src) i))))
                         `(setf (,acc dst)
                                ,(if is-fmt `(dx12->vk-format (,acc src)) `(,acc src))))))
                 core::*gfx-fields*)
       0)))

(define-dx12->vk-copy-gfx)

;;; ---- 3. Derived state-change lowering from isa.dx12 writes -> isa.vk plan ----

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dx12vk-vk-fields (fields)
    (mapcar (lambda (gf)
              (list (intern (symbol-name (first gf)) :isa.vk)
                    (intern (symbol-name (second gf)) :isa.vk)))
            fields))

  (defun dx12vk-emit-step-form (cmd a cb g pso-dirty-sym)
    (cond
      ((string= cmd "vkCmdSetViewport")
       `(isa.vk:vk-emit-viewport ,a ,cb 0
                                 (core:gfx-ref ,g viewport 0 x) (core:gfx-ref ,g viewport 0 y)
                                 (core:gfx-ref ,g viewport 0 width) (core:gfx-ref ,g viewport 0 height)
                                 (core:gfx-ref ,g viewport 0 min-depth) (core:gfx-ref ,g viewport 0 max-depth)))
      ((string= cmd "vkCmdSetScissor")
       `(isa.vk:vk-emit-scissor ,a ,cb 0
                                (core:gfx-ref ,g scissor 0 x) (core:gfx-ref ,g scissor 0 y)
                                (core:gfx-ref ,g scissor 0 width) (core:gfx-ref ,g scissor 0 height)))
      ((string= cmd "vkCmdSetDepthTestEnable")
       `(isa.vk:vk-emit-depth ,a ,cb (core:gfx-depth-test ,g) (core:gfx-depth-write ,g) (core:gfx-depth-compare ,g)))
      ((string= cmd "vkCmdSetCullMode")
       `(isa.vk:vk-emit-raster ,a ,cb (core:gfx-raster-cull-mode ,g) (core:gfx-raster-front-face ,g)))
      ((string= cmd "vkCmdSetStencilReference")
       `(isa.vk:vk-emit-stencil-reference ,a ,cb 1 (core:gfx-ref ,g stencil-face 0 reference)))
      ((string= cmd "vkCmdSetBlendConstants")
       `(isa.vk:vk-emit-blend-constants ,a ,cb
                                        (core:gfx-blend-constant-r ,g) (core:gfx-blend-constant-g ,g)
                                        (core:gfx-blend-constant-b ,g) (core:gfx-blend-constant-a ,g)))
      ((string= cmd "vkCmdBindIndexBuffer")
       `(when (/= (core:gfx-index-address ,g) 0)
          (isa.vk:vk-emit-index-buffer ,a ,cb (core:gfx-index-buffer ,g) (core:gfx-index-offset ,g)
                                       (core:gfx-index-type ,g))))
      ((string= cmd "vkCmdBeginRendering")
       `(isa.vk:vk-emit-begin-rendering ,a ,cb ,g 0))
      ((string= cmd "vkCmdBindPipeline")
       `(setf ,pso-dirty-sym 1))
      (t nil))))

(defmacro dx12vk-lower-command (dx12-iface dx12-method arena cb dst-gfx pso-dirty-place)
  "At compile time, plan Vulkan emissions for DX12-IFACE::DX12-METHOD via dx12-command-writes -> vk-state-change-plan."
  (let* ((writes (dx12vk-vk-fields (isa.dx12:dx12-command-writes dx12-iface dx12-method)))
         (plan (isa.vk:vk-state-change-plan writes :dynamic present::*present-dynamic-states*))
         (cmds (getf plan :commands))
         (forms (remove nil (mapcar (lambda (c) (dx12vk-emit-step-form c arena cb dst-gfx pso-dirty-place)) cmds))))
    `(progn
       ,@(when (eq (getf plan :pass) :restart)
           `((isa.vk:vk-emit-begin-rendering ,arena ,cb ,dst-gfx 0)))
       ,@(when (member (getf plan :pipeline) '(:switch :create))
           `((setf ,pso-dirty-place 1)))
       ,@forms
       0)))

;;; ---- 4. Static DX12 guest model + Vulkan translation state ----

(defstruct (dx12vk-state (:conc-name dv-))
  (arena (isa.dx12:make-dx12-arena) :type isa.dx12:dx12-arena)
  (dg (core:make-gfx) :type core:gfx)
  (vg (core:make-gfx) :type core:gfx)
  (pipes (let ((v (make-array 16)))
           (dotimes (i 16 v) (setf (aref v i) (core:make-gfx))))
   :type (simple-array core:gfx (16)))
  (pipe-count 0 :type u32)
  (current-pso 0 :type u32)
  (rtvs (make-array 8 :element-type 'u64 :initial-element 0) :type (simple-array u64 (8)))
  (rtv-count 0 :type u32)
  (dsv 0 :type u64)
  (vb-bufs (make-array 16 :element-type 'u64 :initial-element 0) :type (simple-array u64 (16)))
  (vb-offs (make-array 16 :element-type 'u64 :initial-element 0) :type (simple-array u64 (16)))
  (clear-serial 0 :type u32)
  (draw-serial 0 :type u32)
  (pso-dirty 1 :type u1)
  (vk-pso 0 :type u64)
  (pass-open 0 :type u1)
  (color-img 0 :type u32)
  (color-w 0 :type u32)
  (color-h 0 :type u32)
  (vs-mod 0 :type u64))

(defmacro define-dx12vk-spv-buf ()
  `(progn
     (declaim (type isa.spirv::spv-module *dx12vk-spv*)
              (type (simple-array u32 (,(isa.spirv::spv-total-words))) *dx12vk-spv-words*))
     (defvar *dx12vk-spv* (isa.spirv::make-spv-module))
     (defvar *dx12vk-spv-words* (isa.spirv::make-spv-words))))
(define-dx12vk-spv-buf)

(declaim (type dx12vk-state *dx12vk*))
(defvar *dx12vk* (make-dx12vk-state))

(defun dx12vk-dg () (dv-dg *dx12vk*))
(defun dx12vk-vg () (dv-vg *dx12vk*))
(defun dx12vk-arena () (dv-arena *dx12vk*))

(defun dx12vk-build-vs (device)
  "Build a 2-attribute SPIR-V vertex shader (loc 0 POSITION, loc 1 COLOR -> loc 0 out) for DX12 layouts."
  (declare (type u64 device))
  (let* ((m *dx12vk-spv*)
         (words *dx12vk-spv-words*)
         (a present:*present-arena*))
    (setf (isa.spirv::spvm-cap-n m) 0 (isa.spirv::spvm-ext-n m) 0 (isa.spirv::spvm-import-n m) 0
          (isa.spirv::spvm-model-n m) 0 (isa.spirv::spvm-entry-n m) 0 (isa.spirv::spvm-mode-n m) 0
          (isa.spirv::spvm-debug-n m) 0 (isa.spirv::spvm-annot-n m) 0 (isa.spirv::spvm-types-n m) 0
          (isa.spirv::spvm-code-n m) 0 (isa.spirv::spvm-bound m) 1 (isa.spirv::spvm-overflow m) 0)
    (isa.spirv:spv-op m isa.spirv::OpCapability 'isa.spirv::Shader)
    (isa.spirv:spv-op m isa.spirv::OpMemoryModel 'isa.spirv::Logical 'isa.spirv::GLSL450)
    (let* ((main (isa.spirv::spv-id m))
           (void (isa.spirv:spv-op m isa.spirv::OpTypeVoid :new))
           (fn (isa.spirv:spv-op m isa.spirv::OpTypeFunction :new void))
           (f32 (isa.spirv:spv-op m isa.spirv::OpTypeFloat :new 32))
           (v4 (isa.spirv:spv-op m isa.spirv::OpTypeVector :new f32 4))
           (in (isa.spirv:spv-op m isa.spirv::OpTypePointer :new 'isa.spirv::Input v4))
           (out (isa.spirv:spv-op m isa.spirv::OpTypePointer :new 'isa.spirv::Output v4))
           (pos (isa.spirv:spv-op-in m :types isa.spirv::OpVariable in :new 'isa.spirv::Input))
           (col (isa.spirv:spv-op-in m :types isa.spirv::OpVariable in :new 'isa.spirv::Input))
           (glpos (isa.spirv:spv-op-in m :types isa.spirv::OpVariable out :new 'isa.spirv::Output))
           (vcol (isa.spirv:spv-op-in m :types isa.spirv::OpVariable out :new 'isa.spirv::Output)))
      (isa.spirv:spv-op m isa.spirv::OpEntryPoint 'isa.spirv::Vertex main "main" pos col glpos vcol)
      (isa.spirv:spv-op m isa.spirv::OpDecorate pos 'isa.spirv::Location 0)
      (isa.spirv:spv-op m isa.spirv::OpDecorate col 'isa.spirv::Location 1)
      (isa.spirv:spv-op m isa.spirv::OpDecorate glpos 'isa.spirv::BuiltIn 'isa.spirv::Position)
      (isa.spirv:spv-op m isa.spirv::OpDecorate vcol 'isa.spirv::Location 0)
      (isa.spirv:spv-op m isa.spirv::OpFunction void main 'isa.spirv::None fn)
      (isa.spirv:spv-op m isa.spirv::OpLabel :new)
      (let ((p (isa.spirv:spv-op m isa.spirv::OpLoad v4 :new pos))
            (c (isa.spirv:spv-op m isa.spirv::OpLoad v4 :new col)))
        (isa.spirv:spv-op m isa.spirv::OpStore glpos p)
        (isa.spirv:spv-op m isa.spirv::OpStore vcol c))
      (isa.spirv:spv-op m isa.spirv::OpReturn)
      (isa.spirv:spv-op m isa.spirv::OpFunctionEnd))
    (let ((n (isa.spirv:spv-finish m words #x00010000)))
      (if (= n 0)
          0
          (let ((code (isa.vk:vk-alloc a "uint32_t" n)))
            (if (= (isa.vk:vka-overflow a) 1)
                0
                (progn
                  (dotimes (i n)
                    (isa.vk:vk-set a "uint32_t" (isa.vk:vk-elt "uint32_t" code i) (aref words i)))
                  (let ((mod (isa.vk:vk-emit-shader-module a device code (* 4 n))))
                    (isa.vk:vka-reset a)
                    mod))))))))

(defun dx12vk-reset ()
  (let ((s *dx12vk*))
    (isa.dx12:dx12a-reset (dv-arena s))
    (setf (dv-pipe-count s) 0
          (dv-current-pso s) 0
          (dv-rtv-count s) 0
          (dv-dsv s) 0
          (dv-clear-serial s) 0
          (dv-draw-serial s) 0
          (dv-pso-dirty s) 1
          (dv-pass-open s) 0
          (dv-color-img s) 0
          (dv-color-w s) 0
          (dv-color-h s) 0
          (core:gfx-clear-serial (dv-dg s)) 0
          (core:gfx-draw-serial (dv-dg s)) 0)
    (dotimes (i 16)
      (setf (aref (dv-vb-bufs s) i) 0
            (aref (dv-vb-offs s) i) 0))
    0))

(defun dx12vk-open (width height mode)
  (declare (type u32 width height mode))
  (dx12vk-reset)
  (let ((rc (present:present-open width height mode)))
    (declare (type s32 rc))
    (when (< rc 0) (return-from dx12vk-open rc))
    (setf (dv-vs-mod *dx12vk*) (dx12vk-build-vs (present:pr-device present:*present*)))
    0))

(defun dx12vk-close ()
  (let ((s *dx12vk*)
        (p present:*present*))
    (when (/= (present:pr-open p) 0)
      (present:host-vkp-wait)
      (when (/= (dv-vk-pso s) 0)
        (isa.vk:host-vk-destroy-pipeline (present:pr-device p) (dv-vk-pso s) 0)
        (setf (dv-vk-pso s) 0))
      (when (/= (dv-vs-mod s) 0)
        (isa.vk:host-vk-destroy-shader-module (present:pr-device p) (dv-vs-mod s) 0)
        (setf (dv-vs-mod s) 0))
      (present:present-close)))
  0)

(defun dx12vk-set-target (vk-img width height)
  (declare (type u32 vk-img width height))
  (let ((s *dx12vk*))
    (setf (dv-color-img s) vk-img
          (dv-color-w s) width
          (dv-color-h s) height
          (core:gfx-pass-width (dv-dg s)) width
          (core:gfx-pass-height (dv-dg s)) height
          (core:gfx-pass-layers (dv-dg s)) 1))
  0)

;;; ---- 5. Static guest DX12 commands writing core:gfx (defdx12 semantics) ----

(defun dx12vk-ensure-binding (slot g)
  (declare (type u32 slot) (type core:gfx g))
  (when (>= (+ slot 1) (core:gfx-vertex-binding-count g))
    (setf (core:gfx-vertex-binding-count g) (+ slot 1)))
  0)

(defun dx12vk-create-graphics-pipeline (desc)
  "Bake a Dx12GraphicsPipelineDesc from *dx12vk* arena into static PSO slot; returns 1-based PSO handle."
  (declare (type u64 desc))
  (let* ((s *dx12vk*)
         (a (dv-arena s))
         (idx (dv-pipe-count s)))
    (declare (type u32 idx))
    (when (>= idx 16) (return-from dx12vk-create-graphics-pipeline 0))
    (let ((g (aref (dv-pipes s) idx))
          (nrt (min (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :num-render-targets) 8))
          (topo-type (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :primitive-topology-type))
          (cull (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :cull-mode))
          (dsv-fmt (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :dsv-format))
          (nelt (min (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :num-input-elements) 16))
          (elts (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :input-elements)))
      (declare (type u32 nrt topo-type cull dsv-fmt nelt) (type u64 elts))
      (setf (core:gfx-primitive-topology g)
            (case topo-type
              (1 (core:gfx-code topology point-list))
              (2 (core:gfx-code topology line-list))
              (4 (core:gfx-code topology patch-list))
              (t (core:gfx-code topology triangle-list)))
            (core:gfx-raster-cull-mode g)
            (case cull
              (2 (core:gfx-code cull-mode front))
              (3 (core:gfx-code cull-mode back))
              (t (core:gfx-code cull-mode none)))
            (core:gfx-raster-front-face g)
            (if (/= (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :front-ccw) 0)
                (core:gfx-code front-face counter-clockwise)
                (core:gfx-code front-face clockwise))
            (core:gfx-raster-depth-clip g)
            (if (= (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :depth-clip-disable) 0) 1 0)
            (core:gfx-raster-line-width g) 1.0
            (core:gfx-depth-test g)
            (if (/= (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :depth-enable) 0) 1 0)
            (core:gfx-depth-write g)
            (if (/= (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :depth-write) 0) 1 0)
            (core:gfx-depth-compare g) (core:gfx-code compare-op less)
            (core:gfx-multisample-samples g) (max 1 (isa.dx12:dx12-read a "Dx12GraphicsPipelineDesc" desc :sample-count))
            (core:gfx-multisample-sample-mask g) 1
            (core:gfx-color-target-count g) nrt
            (core:gfx-blend-count g) (max 1 nrt)
            (core:gfx-depth-target-format g) dsv-fmt)
      (dotimes (c 8)
        (let ((fmt-addr (+ desc (isa.dx12:dx12-offsetof "Dx12GraphicsPipelineDesc" "rtv_formats") (* c 4))))
          (declare (type u64 fmt-addr))
          (setf (core:gfx-ref g color-target c format)
                (if (< c nrt) (isa.dx12::dx12a-get32 a (isa.dx12::dx12a-off a fmt-addr)) 0)
                (core:gfx-ref g blend c enable) 0
                (core:gfx-ref g blend c write-enable) 1
                (core:gfx-ref g blend c write-mask) #xF
                (core:gfx-ref g blend c src-color) (core:gfx-code blend-factor one)
                (core:gfx-ref g blend c dst-color) (core:gfx-code blend-factor zero)
                (core:gfx-ref g blend c color-op) (core:gfx-code blend-op add)
                (core:gfx-ref g blend c src-alpha) (core:gfx-code blend-factor one)
                (core:gfx-ref g blend c dst-alpha) (core:gfx-code blend-factor zero)
                (core:gfx-ref g blend c alpha-op) (core:gfx-code blend-op add))))
      (dotimes (i 16)
        (setf (core:gfx-ref g vertex-attribute i enable) 0))
      (when (and (> nelt 0) (/= elts 0))
        (dotimes (i nelt)
          (let ((e (isa.dx12:dx12-elt "Dx12InputElementDesc" elts i))
                (slot 0))
            (declare (type u64 e) (type u32 slot))
            (setf slot (isa.dx12:dx12-read a "Dx12InputElementDesc" e :input-slot))
            (setf (core:gfx-ref g vertex-attribute i enable) 1
                  (core:gfx-ref g vertex-attribute i binding) slot
                  (core:gfx-ref g vertex-attribute i format) (isa.dx12:dx12-read a "Dx12InputElementDesc" e :format)
                  (core:gfx-ref g vertex-attribute i offset) (isa.dx12:dx12-read a "Dx12InputElementDesc" e :aligned-byte-offset))
            (dx12vk-ensure-binding slot g))))
      (setf (dv-pipe-count s) (+ idx 1))
      (+ idx 1))))

(defmacro define-dx12vk-apply-pipeline ()
  "Generate static-Lisp copy of baked pipeline fields from SRC PSO into DST core:gfx."
  (let ((pipe-groups '("PROGRAM" "PRIMITIVE" "RASTER" "DEPTH-BIAS" "DEPTH" "STENCIL"
                       "STENCIL-FACE" "MULTISAMPLE" "COLOR-TARGET" "DEPTH-TARGET"
                       "BLEND" "LOGIC-OP" "VERTEX-ATTRIBUTE")))
    `(defun dx12vk-apply-pipeline-gfx (src dst)
       (declare (type core:gfx src dst))
       ,@(loop for f in core::*gfx-fields*
               for gname = (symbol-name (core::gff-group f))
               for fname = (symbol-name (core::gff-name f))
               when (or (member gname pipe-groups :test #'string=)
                        (and (string= gname "VERTEX-BINDING")
                             (member fname '("INPUT-RATE" "DIVISOR") :test #'string=)))
                 collect (let ((acc (core::gfx-sym 'gfx (core::gff-slot f))))
                           (if (and (core::gff-index f) (not (core::gff-count f)))
                               `(dotimes (i ,(core::gff-index f))
                                  (setf (aref (,acc dst) i) (aref (,acc src) i)))
                               `(setf (,acc dst) (,acc src)))))
       0)))

(define-dx12vk-apply-pipeline)

(defun dx12vk-set-pipeline (pso)
  (declare (type u32 pso))
  (let ((s *dx12vk*))
    (when (and (> pso 0) (<= pso (dv-pipe-count s)))
      (let ((src (aref (dv-pipes s) (- pso 1)))
            (dst (dv-dg s)))
        (dx12vk-apply-pipeline-gfx src dst)
        (setf (core:gfx-pipeline-handle dst) pso
              (dv-current-pso s) pso
              (dv-pso-dirty s) 1))))
  0)

(defun dx12vk-rs-set-viewports (n p-vps)
  (declare (type u32 n) (type u64 p-vps))
  (let* ((s *dx12vk*)
         (a (dv-arena s))
         (g (dv-dg s))
         (cnt (min n 16)))
    (declare (type u32 cnt))
    (setf (core:gfx-viewport-count g) cnt)
    (dotimes (i cnt)
      (let ((vp (isa.dx12:dx12-elt "D3D12_VIEWPORT" p-vps i)))
        (declare (type u64 vp))
        (setf (core:gfx-ref g viewport i x) (isa.dx12:dx12-read a "D3D12_VIEWPORT" vp :top-left-x)
              (core:gfx-ref g viewport i y) (isa.dx12:dx12-read a "D3D12_VIEWPORT" vp :top-left-y)
              (core:gfx-ref g viewport i width) (isa.dx12:dx12-read a "D3D12_VIEWPORT" vp :width)
              (core:gfx-ref g viewport i height) (isa.dx12:dx12-read a "D3D12_VIEWPORT" vp :height)
              (core:gfx-ref g viewport i min-depth) (isa.dx12:dx12-read a "D3D12_VIEWPORT" vp :min-depth)
              (core:gfx-ref g viewport i max-depth) (isa.dx12:dx12-read a "D3D12_VIEWPORT" vp :max-depth)))))
  0)

(defun dx12vk-rs-set-scissor-rects (n p-rects)
  (declare (type u32 n) (type u64 p-rects))
  (let* ((s *dx12vk*)
         (a (dv-arena s))
         (g (dv-dg s))
         (cnt (min n 16)))
    (declare (type u32 cnt))
    (setf (core:gfx-scissor-count g) cnt)
    (dotimes (i cnt)
      (let* ((r (isa.dx12:dx12-elt "D3D12_RECT" p-rects i))
             (l (isa.dx12:dx12-read a "D3D12_RECT" r :left))
             (tp (isa.dx12:dx12-read a "D3D12_RECT" r :top))
             (rt (isa.dx12:dx12-read a "D3D12_RECT" r :right))
             (bt (isa.dx12:dx12-read a "D3D12_RECT" r :bottom)))
        (declare (type u64 r) (type s32 l tp rt bt))
        (setf (core:gfx-ref g scissor i x) l
              (core:gfx-ref g scissor i y) tp
              (core:gfx-ref g scissor i width) (max 0 (- rt l))
              (core:gfx-ref g scissor i height) (max 0 (- bt tp))))))
  0)

(defun dx12vk-om-set-render-targets (n p-rtvs dsv)
  (declare (type u32 n) (type u64 p-rtvs dsv))
  (let* ((s *dx12vk*)
         (a (dv-arena s))
         (g (dv-dg s))
         (cnt (min n 8)))
    (declare (type u32 cnt))
    (setf (dv-rtv-count s) cnt
          (dv-dsv s) dsv
          (core:gfx-depth-attachment-view g) dsv)
    (dotimes (i 8)
      (let ((h (if (and (< i cnt) (/= p-rtvs 0))
                   (isa.dx12:dx12-read a "D3D12_CPU_DESCRIPTOR_HANDLE"
                                       (isa.dx12:dx12-elt "D3D12_CPU_DESCRIPTOR_HANDLE" p-rtvs i)
                                       :ptr)
                   0)))
        (declare (type u64 h))
        (setf (aref (dv-rtvs s) i) h
              (core:gfx-ref g attachment i view) h))))
  0)

(defun dx12vk-ia-set-primitive-topology (topo)
  (declare (type u32 topo))
  (setf (core:gfx-primitive-topology (dv-dg *dx12vk*))
        (case topo
          (1 (core:gfx-code topology point-list))
          (2 (core:gfx-code topology line-list))
          (3 (core:gfx-code topology line-strip))
          (5 (core:gfx-code topology triangle-strip))
          (t (core:gfx-code topology triangle-list))))
  0)

(defun dx12vk-ia-set-vertex-buffers (slot n p-views vk-buf vk-off)
  (declare (type u32 slot n) (type u64 p-views vk-buf vk-off))
  (let* ((s *dx12vk*)
         (a (dv-arena s))
         (g (dv-dg s))
         (cnt (min n 16)))
    (declare (type u32 cnt))
    (dotimes (i cnt)
      (let ((b (+ slot i))
            (v (isa.dx12:dx12-elt "Dx12VertexBufferView" p-views i)))
        (declare (type u32 b) (type u64 v))
        (when (< b 16)
          (setf (core:gfx-ref g vertex-buffer b address) (isa.dx12:dx12-read a "Dx12VertexBufferView" v :buffer-location)
                (core:gfx-ref g vertex-buffer b size) (isa.dx12:dx12-read a "Dx12VertexBufferView" v :size-in-bytes)
                (core:gfx-ref g vertex-binding b stride) (isa.dx12:dx12-read a "Dx12VertexBufferView" v :stride-in-bytes)
                (aref (dv-vb-bufs s) b) vk-buf
                (aref (dv-vb-offs s) b) vk-off)
          (dx12vk-ensure-binding b g)))))
  0)

(defun dx12vk-clear-rtv (rtv r g b alpha x y w h)
  (declare (type u64 rtv) (type single-float r g b alpha) (type u32 x y w h))
  (let* ((s *dx12vk*)
         (gfx (dv-dg s))
         (att 0))
    (declare (type u32 att))
    (dotimes (i (dv-rtv-count s))
      (when (= (aref (dv-rtvs s) i) rtv)
        (setq att i)))
    (core:gfx-clear gfx 1 att r g b alpha 0.0 0 x y w h))
  0)

(defun dx12vk-draw-instanced (vtx-count inst-count first-vtx first-inst)
  (declare (type u32 vtx-count inst-count first-vtx first-inst))
  (core:gfx-draw (dv-dg *dx12vk*) (core:gfx-code draw-kind direct) vtx-count inst-count first-vtx 0 first-inst)
  0)

;;; ---- 6. Execution on Vulkan presenter via vk-op-case + vk-emit-* ----

(defun dx12vk-flush-ops ()
  "Sync core:gfx from guest DX12 state to Vulkan state and dispatch clears/draws via vk-op-case."
  (let* ((s *dx12vk*)
         (p present:*present*)
         (a present:*present-arena*)
         (dg (dv-dg s))
         (vg (dv-vg s))
         (cimg (dv-color-img s)))
    (declare (type core:gfx dg vg) (type u32 cimg))
    (dx12->vk-copy-gfx dg vg)
    (setf (core:gfx-pass-width vg) (max 1 (dv-color-w s))
          (core:gfx-pass-height vg) (max 1 (dv-color-h s))
          (core:gfx-pass-layers vg) 1
          (core:gfx-multisample-samples vg) (max 1 (core:gfx-multisample-samples vg))
          (core:gfx-multisample-sample-mask vg) 1
          (core:gfx-raster-line-width vg) 1.0
          (core:gfx-blend-count vg) (max 1 (core:gfx-color-target-count vg))
          (core:gfx-viewport-count vg) (max 1 (core:gfx-viewport-count vg))
          (core:gfx-scissor-count vg) (max 1 (core:gfx-scissor-count vg))
          (core:gfx-ref vg program (core:gfx-code shade-stage vertex) identity) (dv-vs-mod s)
          (core:gfx-ref vg program (core:gfx-code shade-stage fragment) identity) (present::pr-fs p))
    (when (/= cimg 0)
      (setf (core:gfx-ref vg attachment 0 view) (present:host-vkp-image-view cimg)))
    (present:present-frame p)
    (let ((cb (present:pr-cb p)))
      (declare (type u64 cb))
      (when (and (= (dv-pass-open s) 0) (/= cimg 0))
        (present:host-vkp-image-use cimg 0)
        (isa.vk:vk-emit-begin-rendering a cb vg 0)
        (isa.vk:vka-reset a)
        (setf (dv-pass-open s) 1))
      (let ((cs (core:gfx-clear-serial dg)))
        (declare (type u32 cs))
        (when (/= cs (dv-clear-serial s))
          (setf (dv-clear-serial s) cs)
          (let ((asp (core:gfx-clear-aspects dg)))
            (declare (type u32 asp))
            (when (/= (logand asp 1) 0)
              (isa.vk:vk-op-case clear (:aspects 1)
                ("vkCmdClearAttachments"
                 (isa.vk:vk-emit-clear a cb vg)))
              (isa.vk:vka-reset a)))))
      (let ((ds (core:gfx-draw-serial dg)))
        (declare (type u32 ds))
        (when (/= ds (dv-draw-serial s))
          (setf (dv-draw-serial s) ds)
          (when (or (= (dv-pso-dirty s) 1) (= (dv-vk-pso s) 0))
            (let ((old (dv-vk-pso s))
                  (new-pso (isa.vk:vk-emit-graphics-pipeline a (present:pr-device p) (present:pr-layout p)
                                                             vg (present::present-dynamic))))
              (declare (type u64 old new-pso))
              (isa.vk:vka-reset a)
              (when (/= new-pso 0)
                (when (/= old 0)
                  (present:host-vkp-wait)
                  (isa.vk:host-vk-destroy-pipeline (present:pr-device p) old 0))
                (setf (dv-vk-pso s) new-pso
                      (dv-pso-dirty s) 0))))
          (when (/= (dv-vk-pso s) 0)
            (isa.vk:vk-emit-bind-pipeline a cb (dv-vk-pso s))
            (isa.vk:vk-emit-viewport a cb 0
                                     (core:gfx-ref vg viewport 0 x) (core:gfx-ref vg viewport 0 y)
                                     (core:gfx-ref vg viewport 0 width) (core:gfx-ref vg viewport 0 height)
                                     (core:gfx-ref vg viewport 0 min-depth) (core:gfx-ref vg viewport 0 max-depth))
            (isa.vk:vk-emit-scissor a cb 0
                                    (core:gfx-ref vg scissor 0 x) (core:gfx-ref vg scissor 0 y)
                                    (core:gfx-ref vg scissor 0 width) (core:gfx-ref vg scissor 0 height))
            (isa.vk:vk-emit-depth a cb (core:gfx-depth-test vg) (core:gfx-depth-write vg) (core:gfx-depth-compare vg))
            (isa.vk:vk-emit-raster a cb (core:gfx-raster-cull-mode vg) (core:gfx-raster-front-face vg))
            (isa.vk:vk-emit-stencil-reference a cb 1 (core:gfx-ref vg stencil-face 0 reference))
            (isa.vk:vk-emit-blend-constants a cb
                                             (core:gfx-blend-constant-r vg) (core:gfx-blend-constant-g vg)
                                             (core:gfx-blend-constant-b vg) (core:gfx-blend-constant-a vg))
            (dotimes (b (core:gfx-vertex-binding-count vg))
              (when (/= (aref (dv-vb-bufs s) b) 0)
                (isa.vk:vk-emit-vertex-buffer a cb b (aref (dv-vb-bufs s) b) (aref (dv-vb-offs s) b))))
            (isa.vk:vk-op-case draw (:kind 0)
              ("vkCmdDraw"
               (isa.vk:vk-emit-draw a cb
                                    (core:gfx-draw-count vg) (max 1 (core:gfx-draw-instances vg))
                                    (core:gfx-draw-first vg) (core:gfx-draw-first-instance vg))))
            (isa.vk:vka-reset a)
            (setf (present:pr-draws p) (+ (present:pr-draws p) 1)))))))
  0)

(defun dx12vk-end-frame ()
  (let ((s *dx12vk*)
        (p present:*present*)
        (a present:*present-arena*))
    (when (= (dv-pass-open s) 1)
      (isa.vk:vk-emit-end-rendering a (present:pr-cb p))
      (present:host-vkp-pass-barrier)
      (isa.vk:vka-reset a)
      (setf (dv-pass-open s) 0))
    (present:present-frame-end p (dv-color-img s)))
  0)

;;; ---- 7. DXIL -> SPIR-V shader translation via isel:dxil->spv-translate ----

(defmacro dx12vk-define-compute-shader (var-name count-name ops)
  "Translate DXIL SSA OPS into a static SPIR-V u32 word array using isel:dxil->spv-translate."
  (multiple-value-bind (words nwords) (isel:dxil->spv-translate ops)
    `(progn
       (declaim (type (simple-array u32 (65536)) ,var-name)
                (type u32 ,count-name))
       (defvar ,var-name
         (let ((a (make-array 65536 :element-type 'u32 :initial-element 0)))
           ,@(loop for i below nwords collect `(setf (aref a ,i) ,(aref words i)))
           a))
       (defconstant ,count-name ,nwords))))

(defun dx12vk-dispatch-compute (spv-words spv-nwords w0 w1 out-ea)
  "Create VkShaderModule + Compute VkPipeline from translated SPIR-V words, seed SSBO[0..1]=(W0,W1), dispatch (1,1,1) on Vulkan, and copy SSBO[2] to guest OUT-EA."
  (declare (type (simple-array u32 (65536)) spv-words)
           (type u32 spv-nwords w0 w1 out-ea))
  (let* ((p present:*present*)
         (a present:*present-arena*)
         (dev (present:pr-device p)))
    (declare (type u64 dev))
    (present:present-frame p)
    (let ((at (logand (+ (present:pr-upload p) 255) (lognot 255)))
          (code (isa.vk:vk-alloc a "uint32_t" spv-nwords)))
      (declare (type u32 at))
      (when (or (= (isa.vk:vka-overflow a) 1)
                (> (+ at 256) (present:pr-upload-size p)))
        (isa.vk:vka-reset a)
        (return-from dx12vk-dispatch-compute 0))
      (setf (present:pr-upload p) (+ at 256))
      (present:host-vkp-put32 at w0)
      (present:host-vkp-put32 (wrap 32 (+ at 4)) w1)
      (present:host-vkp-put32 (wrap 32 (+ at 8)) 0)
      (present:host-vkp-put32 (wrap 32 (+ at 12)) 0)
      (dotimes (i spv-nwords)
        (isa.vk:vk-set a "uint32_t" (isa.vk:vk-elt "uint32_t" code i) (aref spv-words i)))
      (let ((mod (isa.vk:vk-emit-shader-module a dev code (* 4 spv-nwords))))
        (declare (type u64 mod))
        (isa.vk:vka-reset a)
        (when (= mod 0) (return-from dx12vk-dispatch-compute 0))
        (let ((pipe (present:host-vkp-compute-pipeline mod)))
          (declare (type u64 pipe))
          (isa.vk:host-vk-destroy-shader-module dev mod 0)
          (when (= pipe 0) (return-from dx12vk-dispatch-compute 0))
          (present:host-vkp-compute-dispatch pipe at 0 0 1 1 1)
          (present:present-flush p)
          (present:host-vkp-wait)
          (isa.vk:host-vk-destroy-pipeline dev pipe 0)
          (present:host-vkp-upload-to-guest out-ea (wrap 32 (+ at 8)) 4)
          1)))))
