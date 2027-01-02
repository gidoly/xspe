;;;; host.lisp - Direct3D 12 host functions matching tools/ctil/resolute/dx12/dx12.h 1:1.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each host-dx12-* declaration matches the C99 function in resolute/dx12/dx12.h
;;;; for ctil --emit ... -R win32,dx12, and evaluates against *dx12-reference-model*
;;;; (plus optional *dx12-trace* logging) when run in ECL.

(in-package :isa.dx12)

(defvar *dx12-trace* nil
  "when non-nil, a list accumulating traced host_dx12_* calls (newest first)")

(defvar *dx12-reference-model* nil
  "nil, or a dx12-model updated by host-dx12-* reference implementations")

(defvar *dx12-reference-off* nil
  "list of dx12-key-hash integers disabled on the reference host")

(defvar *dx12-reference-features* nil
  "nil (all capabilities enabled unless in *dx12-reference-off*), :none, or a list of enabled capability keys/hashes")

(defparameter *dx12-capability-keys*
  '(;; D3D12_FEATURE_D3D12_OPTIONS (0)
    :rasterizer-ordered-views
    :conservative-rasterization-tier1
    :conservative-rasterization-tier2
    :conservative-rasterization-tier3
    :resource-binding-tier1
    :resource-binding-tier2
    :resource-binding-tier3
    :output-merger-logic-op
    :ps-specified-stencil-ref
    :vp-rt-array-index-no-gs
    ;; D3D12_FEATURE_D3D12_OPTIONS1 (8)
    :wave-ops
    :wave-size-32
    :int64-shader-ops
    ;; D3D12_FEATURE_D3D12_OPTIONS2 (18)
    :depth-bounds-test
    "ID3D12GraphicsCommandList1::OMSetDepthBounds"
    :programmable-sample-positions-tier1
    :programmable-sample-positions-tier2
    "ID3D12GraphicsCommandList1::SetSamplePositions"
    ;; D3D12_FEATURE_D3D12_OPTIONS3 (21)
    :barycentrics
    ;; D3D12_FEATURE_D3D12_OPTIONS4 (23)
    :native-16bit-shader-ops
    ;; D3D12_FEATURE_D3D12_OPTIONS5 (27)
    :render-passes-tier1
    :render-passes-tier2
    "ID3D12GraphicsCommandList4::BeginRenderPass"
    "ID3D12GraphicsCommandList4::EndRenderPass"
    ;; D3D12_FEATURE_D3D12_OPTIONS6 (30)
    :variable-shading-rate-tier1
    :variable-shading-rate-tier2
    "ID3D12GraphicsCommandList5::RSSetShadingRate"
    "ID3D12GraphicsCommandList5::RSSetShadingRateImage"
    ;; D3D12_FEATURE_D3D12_OPTIONS7 (32)
    :mesh-shader-tier1
    "ID3D12GraphicsCommandList6::DispatchMesh"
    ;; D3D12_FEATURE_D3D12_OPTIONS9 (37)
    :atomic-int64-typed-resource
    :atomic-int64-group-shared
    ;; D3D12_FEATURE_D3D12_OPTIONS12 (41)
    :enhanced-barriers
    "ID3D12GraphicsCommandList7::Barrier"
    ;; D3D12_FEATURE_D3D12_OPTIONS13 (42)
    :unrestricted-copy-pitch
    :unrestricted-vertex-alignment
    ;; D3D12_FEATURE_D3D12_OPTIONS14 (43)
    :independent-stencil-ref-mask
    "ID3D12GraphicsCommandList8::OMSetFrontAndBackStencilRef"
    ;; D3D12_FEATURE_D3D12_OPTIONS15 (44)
    :dynamic-index-buffer-strip-cut
    "ID3D12GraphicsCommandList9::IASetIndexBufferStripCutValue"
    ;; D3D12_FEATURE_D3D12_OPTIONS16 (45)
    :dynamic-depth-bias
    "ID3D12GraphicsCommandList9::RSSetDepthBias"
    :gpu-upload-heap
    ;; D3D12_FEATURE_SHADER_MODEL (7)
    :shader-model-5-1
    :shader-model-6-0
    :shader-model-6-1
    :shader-model-6-2
    :shader-model-6-3
    :shader-model-6-4
    :shader-model-6-5
    :shader-model-6-6
    :shader-model-6-7
    :shader-model-6-8
    ;; Derived SM 6.6 bindless descriptor heap indexing
    :dynamic-resources
    ;; Core ID3D12GraphicsCommandList conditional rendering
    :set-predication
    "ID3D12GraphicsCommandList::SetPredication"
    ;; D3D12_FEATURE_ROOT_SIGNATURE (12)
    :root-signature-1-0
    :root-signature-1-1
    :root-signature-1-2
    ;; ID3D12Device2::CreatePipelineState (D3D12_PIPELINE_STATE_STREAM_DESC)
    :pso-stream
    "ID3D12Device2::CreatePipelineState"
    ;; D3D12_FEATURE_ARCHITECTURE1 / ARCHITECTURE (16 / 1)
    :uma
    :cc-uma)
  "canonical D3D12 capability keys and command IDs matching dx12_feature_lookup in resolute/dx12/dx12.c")

(defparameter *dx12-capability-hashes*
  (mapcar #'dx12-key-hash *dx12-capability-keys*)
  "precomputed FNV-1a 32-bit hashes for *dx12-capability-keys*")

(defun dx12-capability-hash-known-p (hash)
  "true when HASH matches a hardware-probed capability key in *dx12-capability-keys*"
  (not (null (member hash *dx12-capability-hashes* :test #'eql))))

(defvar *dx12-hosts* nil
  "all declared DX12 host Lisp symbols, in declaration order")

(defun dx12-trace-call (c-name &rest args)
  (push (cons c-name args) *dx12-trace*)
  c-name)

(defun dx12-reference-call (c-name sem-fn &rest args)
  (when *dx12-trace*
    (apply #'dx12-trace-call c-name args))
  (when *dx12-reference-model*
    (apply sem-fn *dx12-reference-model* args)))

(defun dx12-trace-log (c-name &rest args)
  (push (cons c-name args) *dx12-trace*)
  (values))

(defmacro define-dx12-host (lisp-name c-name params result &body reference)
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *dx12-hosts* (append (remove ',lisp-name *dx12-hosts*) (list ',lisp-name))))
     (defhost ,lisp-name ,params ,result
       ,(format nil "resolute/dx12: ~A" c-name)
       ,@reference)))

;; ---- plan switch & debug layer ----

(defhost host-dx12-on ((key (unsigned-byte 32))) (unsigned-byte 32)
  "resolute/dx12: host_dx12_on"
  (cond
    ((member key *dx12-reference-off* :test #'eql) 0)
    ((null *dx12-reference-features*) 1)
    ((eq *dx12-reference-features* :none)
     (if (dx12-capability-hash-known-p key) 0 1))
    ((dx12-capability-hash-known-p key)
     (if (member key *dx12-reference-features*
                 :test (lambda (h entry)
                         (eql h (if (integerp entry) entry (dx12-key-hash entry)))))
         1 0))
    (t 1)))

(defun dx12-probe-host-features ()
  "Query live D3D12 host capabilities via DX12-ON into a :gpu-probe plist for DX12-DERIVE-PASS-HOST-PROPS."
  (list :ok t
        :uma (/= (dx12-on :uma) 0)
        :cc-uma (/= (dx12-on :cc-uma) 0)
        :gpu-upload-heap (/= (dx12-on :gpu-upload-heap) 0)
        :unrestricted-copy-pitch (/= (dx12-on :unrestricted-copy-pitch) 0)
        :unrestricted-vertex-alignment (/= (dx12-on :unrestricted-vertex-alignment) 0)
        :enhanced-barriers (/= (dx12-on :enhanced-barriers) 0)
        :depth-bounds-test (/= (dx12-on :depth-bounds-test) 0)
        :dynamic-depth-bias (/= (dx12-on :dynamic-depth-bias) 0)
        :independent-stencil-ref-mask (/= (dx12-on :independent-stencil-ref-mask) 0)
        :dynamic-index-buffer-strip-cut (/= (dx12-on :dynamic-index-buffer-strip-cut) 0)
        :wave-ops (/= (dx12-on :wave-ops) 0)
        :wave-size-32 (/= (dx12-on :wave-size-32) 0)
        :dynamic-resources (/= (dx12-on :dynamic-resources) 0)
        :vp-rt-array-index-no-gs (/= (dx12-on :vp-rt-array-index-no-gs) 0)
        :set-predication (and (/= (dx12-on :set-predication) 0)
                              (/= (dx12-on "ID3D12GraphicsCommandList::SetPredication") 0))
        :native-16bit-shader-ops (/= (dx12-on :native-16bit-shader-ops) 0)
        :int64-shader-ops (/= (dx12-on :int64-shader-ops) 0)
        :atomic-int64-typed-resource (/= (dx12-on :atomic-int64-typed-resource) 0)
        :atomic-int64-group-shared (/= (dx12-on :atomic-int64-group-shared) 0)
        :mesh-shader-tier1 (/= (dx12-on :mesh-shader-tier1) 0)
        :variable-shading-rate-tier1 (/= (dx12-on :variable-shading-rate-tier1) 0)
        :variable-shading-rate-tier2 (/= (dx12-on :variable-shading-rate-tier2) 0)
        :render-passes-tier1 (/= (dx12-on :render-passes-tier1) 0)
        :render-passes-tier2 (/= (dx12-on :render-passes-tier2) 0)
        :render-passes (/= (dx12-on :render-passes) 0)
        :render-passes-tier (cond
                              ((/= (dx12-on :render-passes-tier2) 0) 2)
                              ((/= (dx12-on :render-passes-tier1) 0) 1)
                              (t 0))))

(define-dx12-host host-dx12-debug-active "host_dx12_debug_active" () (unsigned-byte 32)
  0)

(define-dx12-host host-dx12-wave-lane-count-min "host_dx12_wave_lane_count_min" () (unsigned-byte 32)
  (if (/= (dx12-on :wave-ops) 0) 32 0))

(define-dx12-host host-dx12-wave-lane-count-max "host_dx12_wave_lane_count_max" () (unsigned-byte 32)
  (if (/= (dx12-on :wave-ops) 0) 32 0))

(define-dx12-host host-dx12-debug-check "host_dx12_debug_check" () (signed-byte 32)
  0)

;; ---- device, queue, allocator, command list, fence ----

(define-dx12-host host-dx12-create-command-queue "host_dx12_create_command_queue"
    ((device (unsigned-byte 64)) (type (unsigned-byte 32))
     (priority (signed-byte 32)) (flags (unsigned-byte 32)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_command_queue" device type priority flags)
  1)

(define-dx12-host host-dx12-create-command-allocator "host_dx12_create_command_allocator"
    ((device (unsigned-byte 64)) (type (unsigned-byte 32)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_command_allocator" device type)
  1)

(define-dx12-host host-dx12-command-allocator-reset "host_dx12_command_allocator_reset"
    ((allocator (unsigned-byte 64)))
    (signed-byte 32)
  (dx12-trace-log "host_dx12_command_allocator_reset" allocator)
  0)

(define-dx12-host host-dx12-create-command-list "host_dx12_create_command_list"
    ((device (unsigned-byte 64)) (node-mask (unsigned-byte 32)) (type (unsigned-byte 32))
     (allocator (unsigned-byte 64)) (initial-state (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_command_list" device node-mask type allocator initial-state)
  1)

(define-dx12-host host-dx12-command-list-close "host_dx12_command_list_close"
    ((cmd-list (unsigned-byte 64)))
    (signed-byte 32)
  (dx12-trace-log "host_dx12_command_list_close" cmd-list)
  0)

(define-dx12-host host-dx12-command-list-reset "host_dx12_command_list_reset"
    ((cmd-list (unsigned-byte 64)) (allocator (unsigned-byte 64)) (initial-state (unsigned-byte 64)))
    (signed-byte 32)
  (dx12-trace-log "host_dx12_command_list_reset" cmd-list allocator initial-state)
  0)

(define-dx12-host host-dx12-command-queue-execute-command-lists "host_dx12_command_queue_execute_command_lists"
    ((queue (unsigned-byte 64)) (count (unsigned-byte 32)) (cmd-lists (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_command_queue_execute_command_lists" queue count cmd-lists)
  (values))

(define-dx12-host host-dx12-create-fence "host_dx12_create_fence"
    ((device (unsigned-byte 64)) (initial-value (unsigned-byte 64)) (flags (unsigned-byte 32)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_fence" device initial-value flags)
  1)

(define-dx12-host host-dx12-command-queue-signal "host_dx12_command_queue_signal"
    ((queue (unsigned-byte 64)) (fence (unsigned-byte 64)) (value (unsigned-byte 64)))
    (signed-byte 32)
  (dx12-trace-log "host_dx12_command_queue_signal" queue fence value)
  0)

(define-dx12-host host-dx12-fence-wait "host_dx12_fence_wait"
    ((fence (unsigned-byte 64)) (value (unsigned-byte 64)))
    (signed-byte 32)
  (dx12-trace-log "host_dx12_fence_wait" fence value)
  0)

(define-dx12-host host-dx12-fence-get-completed-value "host_dx12_fence_get_completed_value"
    ((fence (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_fence_get_completed_value" fence)
  0)

;; ---- heaps, resources, descriptor heaps, views, root signatures & PSOs ----

(define-dx12-host host-dx12-create-descriptor-heap "host_dx12_create_descriptor_heap"
    ((device (unsigned-byte 64)) (type (unsigned-byte 32))
     (num-descriptors (unsigned-byte 32)) (flags (unsigned-byte 32)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_descriptor_heap" device type num-descriptors flags)
  1)

(define-dx12-host host-dx12-get-descriptor-handle-increment-size "host_dx12_get_descriptor_handle_increment_size"
    ((device (unsigned-byte 64)) (type (unsigned-byte 32)))
    (unsigned-byte 32)
  (dx12-trace-log "host_dx12_get_descriptor_handle_increment_size" device type)
  32)

(define-dx12-host host-dx12-descriptor-heap-cpu-start "host_dx12_descriptor_heap_cpu_start"
    ((heap (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_descriptor_heap_cpu_start" heap)
  #x1000)

(define-dx12-host host-dx12-descriptor-heap-gpu-start "host_dx12_descriptor_heap_gpu_start"
    ((heap (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_descriptor_heap_gpu_start" heap)
  #x2000)

(define-dx12-host host-dx12-create-heap "host_dx12_create_heap"
    ((device (unsigned-byte 64)) (size (unsigned-byte 64))
     (heap-type (unsigned-byte 32)) (flags (unsigned-byte 32)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_heap" device size heap-type flags)
  1)

(define-dx12-host host-dx12-create-committed-buffer "host_dx12_create_committed_buffer"
    ((device (unsigned-byte 64)) (heap-type (unsigned-byte 32)) (size (unsigned-byte 64))
     (flags (unsigned-byte 32)) (initial-state (unsigned-byte 32)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_committed_buffer" device heap-type size flags initial-state)
  1)

(define-dx12-host host-dx12-create-committed-texture-2d-shared "host_dx12_create_committed_texture_2d_shared"
    ((device (unsigned-byte 64)) (heap-type (unsigned-byte 32)) (heap-flags (unsigned-byte 32))
     (width (unsigned-byte 32)) (height (unsigned-byte 32)) (array-size (unsigned-byte 32))
     (mip-levels (unsigned-byte 32)) (format (unsigned-byte 32)) (flags (unsigned-byte 32))
     (initial-state (unsigned-byte 32)) (p-clear-value (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_committed_texture_2d_shared"
                  device heap-type heap-flags width height array-size mip-levels format flags initial-state p-clear-value)
  1)

(define-dx12-host host-dx12-create-committed-texture-2d "host_dx12_create_committed_texture_2d"
    ((device (unsigned-byte 64)) (heap-type (unsigned-byte 32)) (width (unsigned-byte 32))
     (height (unsigned-byte 32)) (array-size (unsigned-byte 32)) (mip-levels (unsigned-byte 32))
     (format (unsigned-byte 32)) (flags (unsigned-byte 32)) (initial-state (unsigned-byte 32))
     (p-clear-value (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_committed_texture_2d"
                  device heap-type width height array-size mip-levels format flags initial-state p-clear-value)
  1)

(define-dx12-host host-dx12-create-shared-handle "host_dx12_create_shared_handle"
    ((device (unsigned-byte 64)) (object (unsigned-byte 64)) (access (unsigned-byte 32)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_shared_handle" device object access)
  #x7001)

(define-dx12-host host-dx12-open-shared-handle "host_dx12_open_shared_handle"
    ((device (unsigned-byte 64)) (nt-handle (unsigned-byte 64)) (kind (unsigned-byte 32)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_open_shared_handle" device nt-handle kind)
  1)

(define-dx12-host host-dx12-close-shared-handle "host_dx12_close_shared_handle"
    ((nt-handle (unsigned-byte 64)))
    (signed-byte 32)
  (dx12-trace-log "host_dx12_close_shared_handle" nt-handle)
  0)

(define-dx12-host host-dx12-resource-gpu-virtual-address "host_dx12_resource_gpu_virtual_address"
    ((resource (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_resource_gpu_virtual_address" resource)
  #x100000)

(define-dx12-host host-dx12-resource-map "host_dx12_resource_map"
    ((resource (unsigned-byte 64)) (subresource (unsigned-byte 32)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_resource_map" resource subresource)
  0)

(define-dx12-host host-dx12-resource-unmap "host_dx12_resource_unmap"
    ((resource (unsigned-byte 64)) (subresource (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_resource_unmap" resource subresource)
  (values))

(define-dx12-host host-dx12-create-render-target-view "host_dx12_create_render_target_view"
    ((device (unsigned-byte 64)) (resource (unsigned-byte 64))
     (p-desc (unsigned-byte 64)) (cpu-handle (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_create_render_target_view" device resource p-desc cpu-handle)
  (values))

(define-dx12-host host-dx12-create-depth-stencil-view "host_dx12_create_depth_stencil_view"
    ((device (unsigned-byte 64)) (resource (unsigned-byte 64))
     (p-desc (unsigned-byte 64)) (cpu-handle (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_create_depth_stencil_view" device resource p-desc cpu-handle)
  (values))

(define-dx12-host host-dx12-create-shader-resource-view "host_dx12_create_shader_resource_view"
    ((device (unsigned-byte 64)) (resource (unsigned-byte 64))
     (p-desc (unsigned-byte 64)) (cpu-handle (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_create_shader_resource_view" device resource p-desc cpu-handle)
  (values))

(define-dx12-host host-dx12-create-constant-buffer-view "host_dx12_create_constant_buffer_view"
    ((device (unsigned-byte 64)) (gpu-va (unsigned-byte 64))
     (size (unsigned-byte 32)) (cpu-handle (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_create_constant_buffer_view" device gpu-va size cpu-handle)
  (values))

(define-dx12-host host-dx12-create-unordered-access-view "host_dx12_create_unordered_access_view"
    ((device (unsigned-byte 64)) (resource (unsigned-byte 64))
     (p-desc (unsigned-byte 64)) (cpu-handle (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_create_unordered_access_view" device resource p-desc cpu-handle)
  (values))

(define-dx12-host host-dx12-create-sampler "host_dx12_create_sampler"
    ((device (unsigned-byte 64)) (p-desc (unsigned-byte 64)) (cpu-handle (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_create_sampler" device p-desc cpu-handle)
  (when (and *dx12-reference-model* (fboundp 'dx12/create-sampler))
    (funcall 'dx12/create-sampler *dx12-reference-model* p-desc cpu-handle))
  (values))

(define-dx12-host host-dx12-create-root-signature "host_dx12_create_root_signature"
    ((device (unsigned-byte 64)) (p-desc (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_root_signature" device p-desc)
  (or (dx12-reference-call "host_dx12_create_root_signature" #'dx12/create-root-signature 0 p-desc 0 0 0)
      1))

(define-dx12-host host-dx12-create-root-signature-blob "host_dx12_create_root_signature_blob"
    ((device (unsigned-byte 64)) (blob (unsigned-byte 64)) (blob-bytes (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_root_signature_blob" device blob blob-bytes)
  1)

(defvar *dx12-next-gfx-pso* #x400000)

(define-dx12-host host-dx12-create-graphics-pipeline-state
    "host_dx12_create_graphics_pipeline_state"
    ((device (unsigned-byte 64)) (p-desc (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_graphics_pipeline_state"
                  device p-desc)
  (or (dx12-reference-call "host_dx12_create_graphics_pipeline_state"
                           #'dx12/create-graphics-pipeline-state
                           p-desc 0 0)
      (incf *dx12-next-gfx-pso*)))

(defvar *dx12-next-cs-pso* #x500000)

(define-dx12-host host-dx12-create-compute-pipeline-state "host_dx12_create_compute_pipeline_state"
    ((device (unsigned-byte 64)) (p-desc (unsigned-byte 64)))
    (unsigned-byte 64)
  (dx12-trace-log "host_dx12_create_compute_pipeline_state" device p-desc)
  (incf *dx12-next-cs-pso*))

(define-dx12-host host-dx12-release "host_dx12_release"
    ((obj (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_release" obj)
  (values))

;; ---- command-list recording ----

(define-dx12-host host-dx12-cmd-set-pipeline-state "host_dx12_cmd_set_pipeline_state"
    ((cmd-list (unsigned-byte 64)) (pso (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_pipeline_state" cmd-list pso)
  (when *dx12-reference-model*
    (dx12/set-pipeline-state *dx12-reference-model* pso))
  (values))

(define-dx12-host host-dx12-cmd-set-graphics-root-signature "host_dx12_cmd_set_graphics_root_signature"
    ((cmd-list (unsigned-byte 64)) (root-sig (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_graphics_root_signature" cmd-list root-sig)
  (when *dx12-reference-model*
    (dx12/set-graphics-root-signature *dx12-reference-model* root-sig))
  (values))

(define-dx12-host host-dx12-cmd-set-compute-root-signature "host_dx12_cmd_set_compute_root_signature"
    ((cmd-list (unsigned-byte 64)) (root-sig (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_compute_root_signature" cmd-list root-sig)
  (when *dx12-reference-model*
    (dx12/set-compute-root-signature *dx12-reference-model* root-sig))
  (values))

(define-dx12-host host-dx12-cmd-set-descriptor-heaps "host_dx12_cmd_set_descriptor_heaps"
    ((cmd-list (unsigned-byte 64)) (count (unsigned-byte 32)) (p-heaps (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_descriptor_heaps" cmd-list count p-heaps)
  (when *dx12-reference-model*
    (dx12/set-descriptor-heaps *dx12-reference-model* count p-heaps))
  (values))

(define-dx12-host host-dx12-cmd-set-graphics-root-descriptor-table "host_dx12_cmd_set_graphics_root_descriptor_table"
    ((cmd-list (unsigned-byte 64)) (root-idx (unsigned-byte 32)) (gpu-handle (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_graphics_root_descriptor_table" cmd-list root-idx gpu-handle)
  (when *dx12-reference-model*
    (dx12/set-graphics-root-descriptor-table *dx12-reference-model* root-idx gpu-handle))
  (values))

(define-dx12-host host-dx12-cmd-set-graphics-root-32bit-constants "host_dx12_cmd_set_graphics_root_32bit_constants"
    ((cmd-list (unsigned-byte 64)) (root-idx (unsigned-byte 32)) (count (unsigned-byte 32))
     (p-data (unsigned-byte 64)) (dest-offset (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_graphics_root_32bit_constants" cmd-list root-idx count p-data dest-offset)
  (when *dx12-reference-model*
    (dx12/set-graphics-root32bit-constants *dx12-reference-model* root-idx count p-data dest-offset))
  (values))

(define-dx12-host host-dx12-cmd-set-graphics-root-constant-buffer-view "host_dx12_cmd_set_graphics_root_constant_buffer_view"
    ((cmd-list (unsigned-byte 64)) (root-idx (unsigned-byte 32)) (gpu-va (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_graphics_root_constant_buffer_view" cmd-list root-idx gpu-va)
  (when *dx12-reference-model*
    (dx12/set-graphics-root-constant-buffer-view *dx12-reference-model* root-idx gpu-va))
  (values))

(define-dx12-host host-dx12-cmd-set-graphics-root-shader-resource-view "host_dx12_cmd_set_graphics_root_shader_resource_view"
    ((cmd-list (unsigned-byte 64)) (root-idx (unsigned-byte 32)) (gpu-va (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_graphics_root_shader_resource_view" cmd-list root-idx gpu-va)
  (when *dx12-reference-model*
    (dx12/set-graphics-root-shader-resource-view *dx12-reference-model* root-idx gpu-va))
  (values))

(define-dx12-host host-dx12-cmd-set-compute-root-descriptor-table "host_dx12_cmd_set_compute_root_descriptor_table"
    ((cmd-list (unsigned-byte 64)) (root-idx (unsigned-byte 32)) (gpu-handle (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_compute_root_descriptor_table" cmd-list root-idx gpu-handle)
  (values))

(define-dx12-host host-dx12-cmd-set-compute-root-32bit-constants "host_dx12_cmd_set_compute_root_32bit_constants"
    ((cmd-list (unsigned-byte 64)) (root-idx (unsigned-byte 32)) (count (unsigned-byte 32))
     (p-data (unsigned-byte 64)) (dest-offset (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_compute_root_32bit_constants" cmd-list root-idx count p-data dest-offset)
  (values))

(define-dx12-host host-dx12-cmd-set-compute-root-constant-buffer-view "host_dx12_cmd_set_compute_root_constant_buffer_view"
    ((cmd-list (unsigned-byte 64)) (root-idx (unsigned-byte 32)) (gpu-va (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_compute_root_constant_buffer_view" cmd-list root-idx gpu-va)
  (values))

(define-dx12-host host-dx12-cmd-set-compute-root-shader-resource-view "host_dx12_cmd_set_compute_root_shader_resource_view"
    ((cmd-list (unsigned-byte 64)) (root-idx (unsigned-byte 32)) (gpu-va (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_compute_root_shader_resource_view" cmd-list root-idx gpu-va)
  (values))

(define-dx12-host host-dx12-cmd-set-compute-root-unordered-access-view "host_dx12_cmd_set_compute_root_unordered_access_view"
    ((cmd-list (unsigned-byte 64)) (root-idx (unsigned-byte 32)) (gpu-va (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_set_compute_root_unordered_access_view" cmd-list root-idx gpu-va)
  (values))

(define-dx12-host host-dx12-cmd-rs-set-viewports "host_dx12_cmd_rs_set_viewports"
    ((cmd-list (unsigned-byte 64)) (count (unsigned-byte 32)) (p-viewports (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_rs_set_viewports" cmd-list count p-viewports)
  (when *dx12-reference-model*
    (dx12/rs-set-viewports *dx12-reference-model* count p-viewports))
  (values))

(define-dx12-host host-dx12-cmd-rs-set-scissor-rects "host_dx12_cmd_rs_set_scissor_rects"
    ((cmd-list (unsigned-byte 64)) (count (unsigned-byte 32)) (p-rects (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_rs_set_scissor_rects" cmd-list count p-rects)
  (when *dx12-reference-model*
    (dx12/rs-set-scissor-rects *dx12-reference-model* count p-rects))
  (values))

(define-dx12-host host-dx12-cmd-rs-set-depth-bias "host_dx12_cmd_rs_set_depth_bias"
    ((cmd-list (unsigned-byte 64)) (depth-bias single-float) (depth-bias-clamp single-float)
     (slope-scaled-depth-bias single-float))
    nil
  (dx12-trace-log "host_dx12_cmd_rs_set_depth_bias" cmd-list depth-bias depth-bias-clamp slope-scaled-depth-bias)
  (when *dx12-reference-model*
    (dx12/rs-set-depth-bias *dx12-reference-model* depth-bias depth-bias-clamp slope-scaled-depth-bias))
  (values))

(define-dx12-host host-dx12-cmd-om-set-render-targets "host_dx12_cmd_om_set_render_targets"
    ((cmd-list (unsigned-byte 64)) (rtv-count (unsigned-byte 32)) (p-rtvs (unsigned-byte 64))
     (single-handle (unsigned-byte 32)) (p-dsv (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_om_set_render_targets" cmd-list rtv-count p-rtvs single-handle p-dsv)
  (when *dx12-reference-model*
    (dx12/om-set-render-targets *dx12-reference-model* rtv-count p-rtvs single-handle p-dsv))
  (values))

(define-dx12-host host-dx12-cmd-begin-render-pass "host_dx12_cmd_begin_render_pass"
    ((cmd-list (unsigned-byte 64)) (num-render-targets (unsigned-byte 32))
     (p-render-targets (unsigned-byte 64)) (p-depth-stencil (unsigned-byte 64))
     (flags (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_begin_render_pass"
                  cmd-list num-render-targets p-render-targets p-depth-stencil flags)
  (when *dx12-reference-model*
    (let* ((m *dx12-reference-model*)
           (g (dx12-model-gfx m))
           (a (dx12-model-arena m))
           (n (min num-render-targets 8)))
      (setf (dx12-model-render-pass-active m) t
            (dx12-model-rtv-count m) n
            (gfx-pass-active g) 1)
      (dotimes (i 8)
        (let ((h (if (and (< i n) (/= p-render-targets 0))
                     (dx12-read a "Dx12RenderPassRtDesc"
                                (dx12-elt "Dx12RenderPassRtDesc" p-render-targets i)
                                :cpu-descriptor)
                     0)))
          (setf (aref (dx12-model-rtvs m) i) h
                (gfx-ref g attachment i view) h)))
      (let ((dsv (if (= p-depth-stencil 0)
                     0
                     (dx12-read a "Dx12RenderPassDsDesc" p-depth-stencil :cpu-descriptor))))
        (setf (dx12-model-dsv m) dsv
              (gfx-depth-attachment-view g) dsv))))
  (values))

(define-dx12-host host-dx12-cmd-end-render-pass "host_dx12_cmd_end_render_pass"
    ((cmd-list (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_end_render_pass" cmd-list)
  (when *dx12-reference-model*
    (dx12/end-render-pass *dx12-reference-model*))
  (values))

(define-dx12-host host-dx12-cmd-om-set-blend-factor "host_dx12_cmd_om_set_blend_factor"
    ((cmd-list (unsigned-byte 64)) (p-rgba (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_om_set_blend_factor" cmd-list p-rgba)
  (when *dx12-reference-model*
    (dx12/om-set-blend-factor *dx12-reference-model* p-rgba))
  (values))

(define-dx12-host host-dx12-cmd-om-set-stencil-ref "host_dx12_cmd_om_set_stencil_ref"
    ((cmd-list (unsigned-byte 64)) (stencil-ref (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_om_set_stencil_ref" cmd-list stencil-ref)
  (when *dx12-reference-model*
    (dx12/om-set-stencil-ref *dx12-reference-model* stencil-ref))
  (values))

(define-dx12-host host-dx12-cmd-om-set-front-and-back-stencil-ref "host_dx12_cmd_om_set_front_and_back_stencil_ref"
    ((cmd-list (unsigned-byte 64)) (front-ref (unsigned-byte 32)) (back-ref (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_om_set_front_and_back_stencil_ref" cmd-list front-ref back-ref)
  (when *dx12-reference-model*
    (dx12/om-set-front-and-back-stencil-ref *dx12-reference-model* front-ref back-ref))
  (values))

(define-dx12-host host-dx12-cmd-om-set-depth-bounds "host_dx12_cmd_om_set_depth_bounds"
    ((cmd-list (unsigned-byte 64)) (depth-min single-float) (depth-max single-float))
    nil
  (dx12-trace-log "host_dx12_cmd_om_set_depth_bounds" cmd-list depth-min depth-max)
  (when *dx12-reference-model*
    (dx12/om-set-depth-bounds *dx12-reference-model* depth-min depth-max))
  (values))

(define-dx12-host host-dx12-cmd-ia-set-primitive-topology "host_dx12_cmd_ia_set_primitive_topology"
    ((cmd-list (unsigned-byte 64)) (topology (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_ia_set_primitive_topology" cmd-list topology)
  (when *dx12-reference-model*
    (dx12/ia-set-primitive-topology *dx12-reference-model* topology))
  (values))

(define-dx12-host host-dx12-cmd-ia-set-vertex-buffers "host_dx12_cmd_ia_set_vertex_buffers"
    ((cmd-list (unsigned-byte 64)) (start-slot (unsigned-byte 32))
     (count (unsigned-byte 32)) (p-views (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_ia_set_vertex_buffers" cmd-list start-slot count p-views)
  (when *dx12-reference-model*
    (dx12/ia-set-vertex-buffers *dx12-reference-model* start-slot count p-views))
  (values))

(define-dx12-host host-dx12-cmd-ia-set-index-buffer "host_dx12_cmd_ia_set_index_buffer"
    ((cmd-list (unsigned-byte 64)) (p-view (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_ia_set_index_buffer" cmd-list p-view)
  (when *dx12-reference-model*
    (dx12/ia-set-index-buffer *dx12-reference-model* p-view))
  (values))

(define-dx12-host host-dx12-cmd-ia-set-index-buffer-strip-cut-value "host_dx12_cmd_ia_set_index_buffer_strip_cut_value"
    ((cmd-list (unsigned-byte 64)) (strip-cut-value (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_ia_set_index_buffer_strip_cut_value" cmd-list strip-cut-value)
  (when *dx12-reference-model*
    (dx12/ia-set-index-buffer-strip-cut-value *dx12-reference-model* strip-cut-value))
  (values))

(define-dx12-host host-dx12-cmd-set-predication "host_dx12_cmd_set_predication"
    ((cmd-list (unsigned-byte 64)) (buffer (unsigned-byte 64))
     (aligned-buffer-offset (unsigned-byte 64)) (operation (unsigned-byte 32)))
    nil
  (when (and (/= (dx12-on :set-predication) 0)
             (/= (dx12-on "ID3D12GraphicsCommandList::SetPredication") 0))
    (let ((off (if (zerop buffer) 0 aligned-buffer-offset))
          (op (if (zerop buffer) 0 operation)))
      (dx12-trace-log "host_dx12_cmd_set_predication" cmd-list buffer off op)
      (when *dx12-reference-model*
        (dx12/set-predication *dx12-reference-model* buffer off op))))
  (values))

(define-dx12-host host-dx12-cmd-clear-render-target-view "host_dx12_cmd_clear_render_target_view"
    ((cmd-list (unsigned-byte 64)) (rtv-cpu (unsigned-byte 64)) (p-rgba (unsigned-byte 64))
     (rect-count (unsigned-byte 32)) (p-rects (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_clear_render_target_view" cmd-list rtv-cpu p-rgba rect-count p-rects)
  (when *dx12-reference-model*
    (dx12/clear-render-target-view *dx12-reference-model* rtv-cpu p-rgba rect-count p-rects))
  (values))

(define-dx12-host host-dx12-cmd-clear-depth-stencil-view "host_dx12_cmd_clear_depth_stencil_view"
    ((cmd-list (unsigned-byte 64)) (dsv-cpu (unsigned-byte 64)) (flags (unsigned-byte 32))
     (depth single-float) (stencil (unsigned-byte 8))
     (rect-count (unsigned-byte 32)) (p-rects (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_clear_depth_stencil_view" cmd-list dsv-cpu flags depth stencil rect-count p-rects)
  (when *dx12-reference-model*
    (dx12/clear-depth-stencil-view *dx12-reference-model* dsv-cpu flags depth stencil rect-count p-rects))
  (values))

(define-dx12-host host-dx12-cmd-resource-barrier-transition "host_dx12_cmd_resource_barrier_transition"
    ((cmd-list (unsigned-byte 64)) (resource (unsigned-byte 64)) (state-before (unsigned-byte 32))
     (state-after (unsigned-byte 32)) (subresource (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_resource_barrier_transition" cmd-list resource state-before state-after subresource)
  (values))

(define-dx12-host host-dx12-cmd-resource-barrier-uav "host_dx12_cmd_resource_barrier_uav"
    ((cmd-list (unsigned-byte 64)) (resource (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_resource_barrier_uav" cmd-list resource)
  (values))

(define-dx12-host host-dx12-cmd-barrier-global "host_dx12_cmd_barrier_global"
    ((cmd-list (unsigned-byte 64)) (sync-before (unsigned-byte 32)) (sync-after (unsigned-byte 32))
     (access-before (unsigned-byte 32)) (access-after (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_barrier_global" cmd-list sync-before sync-after access-before access-after)
  (values))

(define-dx12-host host-dx12-cmd-barrier-buffer "host_dx12_cmd_barrier_buffer"
    ((cmd-list (unsigned-byte 64)) (resource (unsigned-byte 64))
     (sync-before (unsigned-byte 32)) (sync-after (unsigned-byte 32))
     (access-before (unsigned-byte 32)) (access-after (unsigned-byte 32))
     (offset (unsigned-byte 64)) (size (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_barrier_buffer"
                  cmd-list resource sync-before sync-after access-before access-after offset size)
  (values))

(define-dx12-host host-dx12-cmd-barrier-texture "host_dx12_cmd_barrier_texture"
    ((cmd-list (unsigned-byte 64)) (resource (unsigned-byte 64))
     (sync-before (unsigned-byte 32)) (sync-after (unsigned-byte 32))
     (access-before (unsigned-byte 32)) (access-after (unsigned-byte 32))
     (layout-before (unsigned-byte 32)) (layout-after (unsigned-byte 32))
     (first-mip (unsigned-byte 32)) (num-mips (unsigned-byte 32))
     (first-slice (unsigned-byte 32)) (num-slices (unsigned-byte 32))
     (first-plane (unsigned-byte 32)) (num-planes (unsigned-byte 32))
     (flags (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_barrier_texture"
                  cmd-list resource sync-before sync-after access-before access-after
                  layout-before layout-after first-mip num-mips first-slice num-slices
                  first-plane num-planes flags)
  (values))

(define-dx12-host host-dx12-cmd-draw-instanced "host_dx12_cmd_draw_instanced"
    ((cmd-list (unsigned-byte 64)) (vertex-count (unsigned-byte 32)) (instance-count (unsigned-byte 32))
     (start-vertex (unsigned-byte 32)) (start-instance (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_draw_instanced" cmd-list vertex-count instance-count start-vertex start-instance)
  (when *dx12-reference-model*
    (dx12/draw-instanced *dx12-reference-model* vertex-count instance-count start-vertex start-instance))
  (values))

(define-dx12-host host-dx12-cmd-draw-indexed-instanced "host_dx12_cmd_draw_indexed_instanced"
    ((cmd-list (unsigned-byte 64)) (index-count (unsigned-byte 32)) (instance-count (unsigned-byte 32))
     (start-index (unsigned-byte 32)) (base-vertex (signed-byte 32)) (start-instance (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_draw_indexed_instanced"
                  cmd-list index-count instance-count start-index base-vertex start-instance)
  (when *dx12-reference-model*
    (dx12/draw-indexed-instanced *dx12-reference-model*
                                 index-count instance-count start-index base-vertex start-instance))
  (values))

(define-dx12-host host-dx12-cmd-dispatch "host_dx12_cmd_dispatch"
    ((cmd-list (unsigned-byte 64)) (gx (unsigned-byte 32)) (gy (unsigned-byte 32)) (gz (unsigned-byte 32)))
    nil
  (dx12-trace-log "host_dx12_cmd_dispatch" cmd-list gx gy gz)
  (when *dx12-reference-model*
    (dx12/dispatch *dx12-reference-model* gx gy gz))
  (values))

(define-dx12-host host-dx12-cmd-copy-buffer-region "host_dx12_cmd_copy_buffer_region"
    ((cmd-list (unsigned-byte 64)) (dst (unsigned-byte 64)) (dst-off (unsigned-byte 64))
     (src (unsigned-byte 64)) (src-off (unsigned-byte 64)) (bytes (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_copy_buffer_region" cmd-list dst dst-off src src-off bytes)
  (values))

(define-dx12-host host-dx12-cmd-copy-texture-region "host_dx12_cmd_copy_texture_region"
    ((cmd-list (unsigned-byte 64)) (p-dst (unsigned-byte 64)) (dst-x (unsigned-byte 32))
     (dst-y (unsigned-byte 32)) (dst-z (unsigned-byte 32)) (p-src (unsigned-byte 64))
     (p-src-box (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_copy_texture_region" cmd-list p-dst dst-x dst-y dst-z p-src p-src-box)
  (values))

(define-dx12-host host-dx12-cmd-copy-resource "host_dx12_cmd_copy_resource"
    ((cmd-list (unsigned-byte 64)) (dst (unsigned-byte 64)) (src (unsigned-byte 64)))
    nil
  (dx12-trace-log "host_dx12_cmd_copy_resource" cmd-list dst src)
  (values))
