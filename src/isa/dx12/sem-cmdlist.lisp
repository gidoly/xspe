;;;; sem-cmdlist.lisp - Direct3D 12 command-list and command-allocator semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers command-list lifecycle, copies, resolves, barriers, compute/graphics
;;;; root bindings, stream output, UAV/bound clears, queries, predication,
;;;; raytracing, mesh shaders, work graphs, dynamic extensions, and debug
;;;; events across ID3D12CommandList, ID3D12CommandAllocator, and
;;;; ID3D12GraphicsCommandList through ID3D12GraphicsCommandList13.

(in-package :isa.dx12)

;; ---- ID3D12CommandList & ID3D12CommandAllocator ----

(defdx12 ("ID3D12CommandList" "GetType") ()
  "return the D3D12_COMMAND_LIST_TYPE of the active command list"
  (:cost :commands)
  (dx12-model-cmdlist-type m))

(defdx12 ("ID3D12CommandAllocator" "Reset") ()
  "reset the command allocator for reuse after GPU completion"
  (:cost :commands)
  (setf (dx12-model-cmdalloc-reset-count m)
        (1+ (dx12-model-cmdalloc-reset-count m)))
  0)

;; ---- ID3D12GraphicsCommandList lifecycle, copies & barriers ----

(defdx12 ("ID3D12GraphicsCommandList" "Close") ()
  "close recording on the graphics command list"
  (:cost :commands)
  (dx12-cmdlist-close m))

(defdx12 ("ID3D12GraphicsCommandList" "Reset") (p-allocator p-initial-state)
  "reset the graphics command list with P-ALLOCATOR and optional P-INITIAL-STATE"
  (:cost :commands)
  (declare (ignore p-allocator))
  (dx12-cmdlist-reset m)
  (if (/= p-initial-state 0)
      (dx12-pipeline-apply m p-initial-state)
      (setf (dx12-model-current-pso m) 0))
  0)

(defdx12 ("ID3D12GraphicsCommandList" "ClearState") (p-pipeline-state)
  "reset graphics command-list state to defaults and optionally bind P-PIPELINE-STATE"
  (:cost :commands)
  (setf (dx12-model-rtv-count m) 0
        (dx12-model-dsv m) 0
        (dx12-model-graphics-root-sig m) 0
        (dx12-model-compute-root-sig m) 0
        (dx12-model-shading-rate m) 0
        (dx12-model-shading-rate-image m) 0
        (dx12-model-view-instance-mask m) #xFFFFFFFF
        (dx12-model-ib-strip-cut-value m) 0
        (dx12-model-predication-buffer m) 0
        (dx12-model-predication-offset m) 0
        (dx12-model-predication-op m) 0)
  (dotimes (i 4)
    (setf (aref (dx12-model-desc-heaps m) i) 0
          (aref (dx12-model-so-va m) i) 0
          (aref (dx12-model-so-size m) i) 0
          (aref (dx12-model-so-filled-va m) i) 0))
  (if (/= p-pipeline-state 0)
      (dx12-pipeline-apply m p-pipeline-state)
      (setf (dx12-model-current-pso m) 0)))

(defdx12 ("ID3D12GraphicsCommandList" "CopyBufferRegion")
    (p-dst-buffer dst-offset p-src-buffer src-offset num-bytes)
  "copy NUM-BYTES between buffer resources"
  (:cost :draw)
  (declare (ignore p-dst-buffer dst-offset p-src-buffer src-offset))
  (setf (dx12-model-copy-count m) (1+ (dx12-model-copy-count m))
        (dx12-model-last-copy-bytes m) num-bytes
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList" "CopyTextureRegion")
    (p-dst dst-x dst-y dst-z p-src p-src-box)
  "copy a texture or placed footprint region from P-SRC to P-DST"
  (:cost :draw)
  (declare (ignore p-dst dst-x dst-y dst-z p-src))
  (let ((bytes (if (= p-src-box 0)
                   0
                   (let* ((w (max 1 (- (dx12-in "D3D12_BOX" p-src-box "right")
                                       (dx12-in "D3D12_BOX" p-src-box "left"))))
                          (h (max 1 (- (dx12-in "D3D12_BOX" p-src-box "bottom")
                                       (dx12-in "D3D12_BOX" p-src-box "top"))))
                          (d (max 1 (- (dx12-in "D3D12_BOX" p-src-box "back")
                                       (dx12-in "D3D12_BOX" p-src-box "front")))))
                     (* w h d 4)))))
    (setf (dx12-model-copy-count m) (1+ (dx12-model-copy-count m))
          (dx12-model-last-copy-bytes m) bytes
          (gs draw serial) (wrap 32 (+ (gs draw serial) 1)))))

(defdx12 ("ID3D12GraphicsCommandList" "CopyResource") (p-dst-resource p-src-resource)
  "copy the entire contents of P-SRC-RESOURCE into P-DST-RESOURCE"
  (:cost :draw)
  (declare (ignore p-dst-resource))
  (let* ((src-slot (dx12-resource-slot p-src-resource))
         (bytes (dx12-resource-byte-size (aref (dx12-model-resource-dim m) src-slot)
                                         (aref (dx12-model-resource-width m) src-slot)
                                         (aref (dx12-model-resource-height m) src-slot)
                                         (aref (dx12-model-resource-depth m) src-slot))))
    (setf (dx12-model-copy-count m) (1+ (dx12-model-copy-count m))
          (dx12-model-last-copy-bytes m) bytes
          (gs draw serial) (wrap 32 (+ (gs draw serial) 1)))))

(defdx12 ("ID3D12GraphicsCommandList" "CopyTiles")
    (p-tiled-resource p-tile-region-start-coordinate p-tile-region-size
     p-buffer buffer-start-offset-in-bytes flags)
  "copy tiles between a reserved resource and a linear buffer"
  (:cost :draw)
  (declare (ignore p-tiled-resource p-tile-region-start-coordinate p-tile-region-size
                   p-buffer buffer-start-offset-in-bytes flags))
  (setf (dx12-model-copy-count m) (1+ (dx12-model-copy-count m))
        (dx12-model-tile-update-count m) (1+ (dx12-model-tile-update-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList" "ResolveSubresource")
    (p-dst-resource dst-subresource p-src-resource src-subresource format)
  "resolve a multisampled subresource into a non-multisampled destination"
  (:cost :draw)
  (declare (ignore p-dst-resource dst-subresource p-src-resource src-subresource format))
  (setf (dx12-model-resolve-count m) (1+ (dx12-model-resolve-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList" "ResourceBarrier") (num-barriers p-barriers)
  "record NUM-BARRIERS legacy resource transition, aliasing, or UAV barriers"
  (:cost :commands)
  (setf (dx12-model-barrier-count m) (+ (dx12-model-barrier-count m) num-barriers))
  (when (/= p-barriers 0)
    (let ((tr-off (dx12-offsetof "D3D12_RESOURCE_BARRIER" "Transition")))
      (dotimes (i num-barriers)
        (let* ((b (dx12-elt "D3D12_RESOURCE_BARRIER" p-barriers i))
               (btype (dx12-in "D3D12_RESOURCE_BARRIER" b "Type")))
          (when (= btype 0) ; D3D12_RESOURCE_BARRIER_TYPE_TRANSITION
            (let* ((tr (+ b tr-off))
                   (res (dx12-in "D3D12_RESOURCE_TRANSITION_BARRIER" tr "pResource"))
                   (after (dx12-in "D3D12_RESOURCE_TRANSITION_BARRIER" tr "StateAfter")))
              (when (/= res 0)
                (setf (aref (dx12-model-resource-state m) (dx12-resource-slot res)) after)))))))))

(defdx12 ("ID3D12GraphicsCommandList" "ExecuteBundle") (p-command-list)
  "execute a recorded secondary bundle command list"
  (:cost :commands)
  (declare (ignore p-command-list))
  (setf (dx12-model-bundle-exec-count m) (1+ (dx12-model-bundle-exec-count m))))

;; ---- compute & graphics root argument bindings ----

(defdx12 ("ID3D12GraphicsCommandList" "SetComputeRootDescriptorTable")
    (root-parameter-index base-descriptor)
  "bind a GPU descriptor table handle for compute shaders"
  (:cost :bind)
  (when (< root-parameter-index 16)
    (setf (aref (dx12-model-compute-desc-table m) root-parameter-index) base-descriptor)))

(defdx12 ("ID3D12GraphicsCommandList" "SetComputeRoot32BitConstant")
    (root-parameter-index src-data dest-offset-in-32bit-values)
  "set a single 32-bit root constant for compute shaders"
  (:cost :bind)
  (let ((idx (logand (+ (* root-parameter-index 4) dest-offset-in-32bit-values) 63)))
    (setf (aref (dx12-model-compute-root-const m) idx) (logand src-data #xFFFFFFFF))))

(defdx12 ("ID3D12GraphicsCommandList" "SetGraphicsRoot32BitConstant")
    (root-parameter-index src-data dest-offset-in-32bit-values)
  "set a single 32-bit root constant for graphics shaders"
  (:cost :bind)
  (let ((idx (logand (+ (* root-parameter-index 4) dest-offset-in-32bit-values) 63)))
    (setf (aref (dx12-model-graphics-root-const m) idx) (logand src-data #xFFFFFFFF))))

(defdx12 ("ID3D12GraphicsCommandList" "SetComputeRoot32BitConstants")
    (root-parameter-index num-32bit-values-to-set p-src-data dest-offset-in-32bit-values)
  "set a range of 32-bit root constants for compute shaders"
  (:cost :bind)
  (when (/= p-src-data 0)
    (dotimes (i (min num-32bit-values-to-set 64))
      (let ((idx (logand (+ (* root-parameter-index 4) dest-offset-in-32bit-values i) 63)))
        (setf (aref (dx12-model-compute-root-const m) idx)
              (dx12-in "uint32_t" (dx12-elt "uint32_t" p-src-data i)))))))

(defdx12 ("ID3D12GraphicsCommandList" "SetComputeRootConstantBufferView")
    (root-parameter-index buffer-location)
  "bind a root CBV GPU virtual address for compute shaders"
  (:cost :bind)
  (when (< root-parameter-index 16)
    (setf (aref (dx12-model-compute-cbv m) root-parameter-index) buffer-location)))

(defdx12 ("ID3D12GraphicsCommandList" "SetComputeRootShaderResourceView")
    (root-parameter-index buffer-location)
  "bind a root SRV GPU virtual address for compute shaders"
  (:cost :bind)
  (when (< root-parameter-index 16)
    (setf (aref (dx12-model-compute-srv m) root-parameter-index) buffer-location)))

(defdx12 ("ID3D12GraphicsCommandList" "SetComputeRootUnorderedAccessView")
    (root-parameter-index buffer-location)
  "bind a root UAV GPU virtual address for compute shaders"
  (:cost :bind)
  (when (< root-parameter-index 16)
    (setf (aref (dx12-model-compute-uav m) root-parameter-index) buffer-location)))

(defdx12 ("ID3D12GraphicsCommandList" "SetGraphicsRootUnorderedAccessView")
    (root-parameter-index buffer-location)
  "bind a root UAV GPU virtual address for graphics shaders"
  (:cost :bind)
  (when (< root-parameter-index 16)
    (setf (aref (dx12-model-graphics-uav m) root-parameter-index) buffer-location)))

;; ---- stream output, UAV clears, discard, queries, predication & debug ----

(defdx12 ("ID3D12GraphicsCommandList" "SOSetTargets") (start-slot num-views p-views)
  "bind stream-output buffer views starting at START-SLOT"
  (:cost :bind)
  (dotimes (i num-views)
    (let ((slot (+ start-slot i)))
      (when (< slot 4)
        (if (= p-views 0)
            (setf (aref (dx12-model-so-va m) slot) 0
                  (aref (dx12-model-so-size m) slot) 0
                  (aref (dx12-model-so-filled-va m) slot) 0)
            (let ((v (dx12-elt "D3D12_STREAM_OUTPUT_BUFFER_VIEW" p-views i)))
              (setf (aref (dx12-model-so-va m) slot)
                    (dx12-in "D3D12_STREAM_OUTPUT_BUFFER_VIEW" v "BufferLocation")
                    (aref (dx12-model-so-size m) slot)
                    (dx12-in "D3D12_STREAM_OUTPUT_BUFFER_VIEW" v "SizeInBytes")
                    (aref (dx12-model-so-filled-va m) slot)
                    (dx12-in "D3D12_STREAM_OUTPUT_BUFFER_VIEW" v "BufferFilledSizeLocation"))))))))

(defdx12 ("ID3D12GraphicsCommandList" "ClearUnorderedAccessViewUint")
    (view-gpu-handle-in-current-heap view-cpu-handle p-resource values num-rects p-rects)
  "clear all elements of a UAV to unsigned integer VALUES"
  (:cost :draw)
  (declare (ignore view-gpu-handle-in-current-heap view-cpu-handle p-resource values num-rects p-rects))
  (setf (dx12-model-uav-clear-count m) (1+ (dx12-model-uav-clear-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList" "ClearUnorderedAccessViewFloat")
    (view-gpu-handle-in-current-heap view-cpu-handle p-resource values num-rects p-rects)
  "clear all elements of a UAV to floating-point VALUES"
  (:cost :draw)
  (declare (ignore view-gpu-handle-in-current-heap view-cpu-handle p-resource values num-rects p-rects))
  (setf (dx12-model-uav-clear-count m) (1+ (dx12-model-uav-clear-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList" "DiscardResource") (p-resource p-region)
  "discard the contents of P-RESOURCE over optional P-REGION"
  (:cost :commands)
  (declare (ignore p-resource p-region))
  (setf (dx12-model-discard-count m) (1+ (dx12-model-discard-count m))))

(defdx12 ("ID3D12GraphicsCommandList" "BeginQuery") (p-query-heap type index)
  "begin recording a query at INDEX in P-QUERY-HEAP"
  (:cost :commands)
  (declare (ignore p-query-heap type))
  (setf (dx12-model-query-active-count m) (1+ (dx12-model-query-active-count m))
        (aref (dx12-model-query-values m) (logand index 63)) (gs draw serial)))

(defdx12 ("ID3D12GraphicsCommandList" "EndQuery") (p-query-heap type index)
  "end recording a query at INDEX in P-QUERY-HEAP and capture its value"
  (:cost :commands)
  (declare (ignore p-query-heap type))
  (let ((slot (logand index 63)))
    (setf (dx12-model-gpu-timestamp m) (+ (dx12-model-gpu-timestamp m) 1000)
          (aref (dx12-model-query-values m) slot) (dx12-model-gpu-timestamp m))
    (when (> (dx12-model-query-active-count m) 0)
      (setf (dx12-model-query-active-count m) (1- (dx12-model-query-active-count m))))))

(defdx12 ("ID3D12GraphicsCommandList" "ResolveQueryData")
    (p-query-heap type start-index num-queries p-destination-buffer aligned-destination-buffer-offset)
  "resolve NUM-QUERIES from P-QUERY-HEAP into P-DESTINATION-BUFFER"
  (:cost :commands)
  (declare (ignore p-query-heap type start-index p-destination-buffer aligned-destination-buffer-offset))
  (setf (dx12-model-query-resolved-count m)
        (+ (dx12-model-query-resolved-count m) num-queries)))

(defdx12 ("ID3D12GraphicsCommandList" "SetPredication")
    (p-buffer aligned-buffer-offset operation)
  "set conditional rendering predication buffer, offset, and comparison mode"
  (:cost :bind)
  (setf (dx12-model-predication-buffer m) p-buffer
        (dx12-model-predication-offset m) aligned-buffer-offset
        (dx12-model-predication-op m) operation))

(defdx12 ("ID3D12GraphicsCommandList" "SetMarker") (metadata p-data size)
  "insert an instant debug marker into the command list"
  (:cost :commands)
  (declare (ignore metadata p-data size))
  (setf (dx12-model-marker-count m) (1+ (dx12-model-marker-count m))))

(defdx12 ("ID3D12GraphicsCommandList" "BeginEvent") (metadata p-data size)
  "push a scoped debug event region onto the command list"
  (:cost :commands)
  (declare (ignore metadata p-data size))
  (setf (dx12-model-event-depth m) (1+ (dx12-model-event-depth m))))

(defdx12 ("ID3D12GraphicsCommandList" "EndEvent") ()
  "pop the innermost debug event region on the command list"
  (:cost :commands)
  (when (> (dx12-model-event-depth m) 0)
    (setf (dx12-model-event-depth m) (1- (dx12-model-event-depth m)))))

;; ---- ID3D12GraphicsCommandList1..13 extensions ----

(defdx12 ("ID3D12GraphicsCommandList1" "AtomicCopyBufferUINT")
    (p-dst-buffer dst-offset p-src-buffer src-offset dependencies
     pp-dependent-resources p-dependent-subresource-ranges)
  "atomically copy a 32-bit unsigned integer between buffer resources"
  (:cost :draw)
  (declare (ignore p-dst-buffer dst-offset p-src-buffer src-offset dependencies
                   pp-dependent-resources p-dependent-subresource-ranges))
  (setf (dx12-model-copy-count m) (1+ (dx12-model-copy-count m))
        (dx12-model-last-copy-bytes m) 4
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList1" "AtomicCopyBufferUINT64")
    (p-dst-buffer dst-offset p-src-buffer src-offset dependencies
     pp-dependent-resources p-dependent-subresource-ranges)
  "atomically copy a 64-bit unsigned integer between buffer resources"
  (:cost :draw)
  (declare (ignore p-dst-buffer dst-offset p-src-buffer src-offset dependencies
                   pp-dependent-resources p-dependent-subresource-ranges))
  (setf (dx12-model-copy-count m) (1+ (dx12-model-copy-count m))
        (dx12-model-last-copy-bytes m) 8
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList1" "SetSamplePositions")
    (num-samples-per-pixel num-pixels p-sample-positions)
  "configure programmable multisample positions"
  (:cost :commands)
  (declare (ignore p-sample-positions))
  (setf (dx12-model-sample-pos-per-pixel m) num-samples-per-pixel
        (dx12-model-sample-pos-pixels m) num-pixels))

(defdx12 ("ID3D12GraphicsCommandList1" "ResolveSubresourceRegion")
    (p-dst-resource dst-subresource dst-x dst-y p-src-resource src-subresource
     p-src-rect format resolve-mode)
  "resolve a rectangular region of a multisampled subresource with RESOLVE-MODE"
  (:cost :draw)
  (declare (ignore p-dst-resource dst-subresource dst-x dst-y p-src-resource
                   src-subresource p-src-rect format resolve-mode))
  (setf (dx12-model-resolve-count m) (1+ (dx12-model-resolve-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList1" "SetViewInstanceMask") (mask)
  "set the bitmask of active view instances for instanced rendering"
  (:cost :commands)
  (setf (dx12-model-view-instance-mask m) mask))

(defdx12 ("ID3D12GraphicsCommandList2" "WriteBufferImmediate") (count p-params p-modes)
  "write COUNT immediate 32-bit values directly into GPU buffer addresses"
  (:cost :draw)
  (declare (ignore p-params p-modes))
  (setf (dx12-model-write-imm-count m) (+ (dx12-model-write-imm-count m) count)
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList3" "SetProtectedResourceSession")
    (p-protected-resource-session)
  "bind or clear the active protected resource session on the command list"
  (:cost :bind)
  (setf (dx12-model-protected-session m) p-protected-resource-session))

(defdx12 ("ID3D12GraphicsCommandList4" "InitializeMetaCommand")
    (p-meta-command p-initialization-parameters-data initialization-parameters-data-size-in-bytes)
  "initialise a driver-defined meta-command on the command list"
  (:cost :draw)
  (declare (ignore p-meta-command p-initialization-parameters-data
                   initialization-parameters-data-size-in-bytes))
  (setf (dx12-model-meta-cmd-init-count m) (1+ (dx12-model-meta-cmd-init-count m))))

(defdx12 ("ID3D12GraphicsCommandList4" "ExecuteMetaCommand")
    (p-meta-command p-execution-parameters-data execution-parameters-data-size-in-bytes)
  "execute a previously initialised meta-command"
  (:cost :draw)
  (declare (ignore p-meta-command p-execution-parameters-data
                   execution-parameters-data-size-in-bytes))
  (setf (dx12-model-meta-cmd-exec-count m) (1+ (dx12-model-meta-cmd-exec-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList4" "BuildRaytracingAccelerationStructure")
    (p-desc num-postbuild-info-descs p-postbuild-info-descs)
  "build or update a raytracing acceleration structure on the GPU"
  (:cost :draw)
  (declare (ignore p-desc num-postbuild-info-descs p-postbuild-info-descs))
  (setf (dx12-model-bvh-build-count m) (1+ (dx12-model-bvh-build-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList4" "EmitRaytracingAccelerationStructurePostbuildInfo")
    (p-desc num-source-acceleration-structures p-source-acceleration-structure-data)
  "emit compacted size or serialisation post-build information for BVHs"
  (:cost :commands)
  (declare (ignore p-desc p-source-acceleration-structure-data))
  (setf (dx12-model-query-resolved-count m)
        (+ (dx12-model-query-resolved-count m) num-source-acceleration-structures)))

(defdx12 ("ID3D12GraphicsCommandList4" "CopyRaytracingAccelerationStructure")
    (dest-acceleration-structure-data source-acceleration-structure-data mode)
  "clone, compact, serialise, or deserialise a raytracing acceleration structure"
  (:cost :draw)
  (declare (ignore dest-acceleration-structure-data source-acceleration-structure-data mode))
  (setf (dx12-model-bvh-copy-count m) (1+ (dx12-model-bvh-copy-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList4" "SetPipelineState1") (p-state-object)
  "bind a raytracing or work-graph ID3D12StateObject"
  (:cost :pipeline)
  (setf (dx12-model-active-state-object m) p-state-object))

(defdx12 ("ID3D12GraphicsCommandList4" "DispatchRays") (p-desc)
  "launch a raytracing shader table grid with dimensions from P-DESC"
  (:cost :draw)
  (let ((w (if (= p-desc 0) 1 (dx12-in "D3D12_DISPATCH_RAYS_DESC" p-desc "Width")))
        (h (if (= p-desc 0) 1 (dx12-in "D3D12_DISPATCH_RAYS_DESC" p-desc "Height")))
        (d (if (= p-desc 0) 1 (dx12-in "D3D12_DISPATCH_RAYS_DESC" p-desc "Depth"))))
    (setf (dx12-model-rays-width m) w
          (dx12-model-rays-height m) h
          (dx12-model-rays-depth m) d
          (dx12-model-rays-count m) (1+ (dx12-model-rays-count m))
          (gs draw serial) (wrap 32 (+ (gs draw serial) 1)))))

(defdx12 ("ID3D12GraphicsCommandList5" "RSSetShadingRate") (base-shading-rate combiners)
  "set variable-rate shading base rate and optional combiner operations"
  (:cost :commands)
  (setf (dx12-model-shading-rate m) base-shading-rate)
  (when (/= combiners 0)
    (setf (dx12-model-shading-rate-combiner0 m) (dx12-in "uint32_t" (dx12-elt "uint32_t" combiners 0))
          (dx12-model-shading-rate-combiner1 m) (dx12-in "uint32_t" (dx12-elt "uint32_t" combiners 1)))))

(defdx12 ("ID3D12GraphicsCommandList5" "RSSetShadingRateImage") (shading-rate-image)
  "bind the screen-space variable-rate shading image"
  (:cost :commands)
  (setf (dx12-model-shading-rate-image m) shading-rate-image))

(defdx12 ("ID3D12GraphicsCommandList6" "DispatchMesh")
    (thread-group-count-x thread-group-count-y thread-group-count-z)
  "launch amplification and mesh shader thread groups"
  (:cost :draw)
  (setf (dx12-model-mesh-x m) thread-group-count-x
        (dx12-model-mesh-y m) thread-group-count-y
        (dx12-model-mesh-z m) thread-group-count-z
        (dx12-model-mesh-count m) (1+ (dx12-model-mesh-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList7" "Barrier") (num-barrier-groups p-barrier-groups)
  "record enhanced global, texture, and buffer barrier groups"
  (:cost :bind)
  (let ((total 0))
    (if (= p-barrier-groups 0)
        (setq total num-barrier-groups)
        (dotimes (i num-barrier-groups)
          (let ((g (dx12-elt "D3D12_BARRIER_GROUP" p-barrier-groups i)))
            (incf total (dx12-in "D3D12_BARRIER_GROUP" g "NumBarriers")))))
    (setf (dx12-model-barrier-count m) (+ (dx12-model-barrier-count m) total))))

(defdx12 ("ID3D12GraphicsCommandList9" "IASetIndexBufferStripCutValue") (ib-strip-cut-value)
  "set dynamic primitive-restart index strip cut value"
  (:cost :commands)
  (setf (dx12-model-ib-strip-cut-value m) ib-strip-cut-value))

(defdx12 ("ID3D12GraphicsCommandList10" "SetProgram") (p-desc)
  "bind a work-graph or generic program state object description"
  (:cost :pipeline)
  (when (/= p-desc 0)
    (setf (dx12-model-program-type m)
          (dx12-in "D3D12_SET_PROGRAM_DESC" p-desc "Type"))))

(defdx12 ("ID3D12GraphicsCommandList10" "DispatchGraph") (p-desc)
  "dispatch a work graph using CPU or GPU node inputs from P-DESC"
  (:cost :draw)
  (declare (ignore p-desc))
  (setf (dx12-model-graph-dispatch-count m) (1+ (dx12-model-graph-dispatch-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList11" "WaitBarrier")
    (num-barrier-groups p-barrier-groups num-fences pp-fences p-fence-values)
  "record enhanced barriers combined with GPU fence waits"
  (:cost :commands)
  (declare (ignore p-barrier-groups pp-fences p-fence-values))
  (setf (dx12-model-barrier-count m)
        (+ (dx12-model-barrier-count m) num-barrier-groups num-fences)))

(defdx12 ("ID3D12GraphicsCommandList11" "SignalBarrier")
    (num-barrier-groups p-barrier-groups p-fence fence-value)
  "record enhanced barriers and signal P-FENCE to FENCE-VALUE on completion"
  (:cost :commands)
  (declare (ignore p-barrier-groups))
  (setf (dx12-model-barrier-count m) (+ (dx12-model-barrier-count m) num-barrier-groups))
  (when (/= p-fence 0)
    (setf (aref (dx12-model-fence-value m) (dx12-fence-slot p-fence)) fence-value)))

(defdx12 ("ID3D12GraphicsCommandList12" "CopyBufferRegions")
    (num-regions pp-dest-buffers p-dest-offsets pp-source-buffers p-source-offsets p-sizes)
  "batch-copy NUM-REGIONS buffer ranges"
  (:cost :draw)
  (declare (ignore pp-dest-buffers p-dest-offsets pp-source-buffers p-source-offsets))
  (let ((bytes 0))
    (when (/= p-sizes 0)
      (dotimes (i num-regions)
        (incf bytes (dx12-in "uint64_t" (dx12-elt "uint64_t" p-sizes i)))))
    (setf (dx12-model-copy-count m) (+ (dx12-model-copy-count m) num-regions)
          (dx12-model-last-copy-bytes m) bytes
          (gs draw serial) (wrap 32 (+ (gs draw serial) 1)))))

(defdx12 ("ID3D12GraphicsCommandList12" "CopyTextureRegions") (num-copy-descs p-copy-descs)
  "batch-copy NUM-COPY-DESCS texture regions"
  (:cost :draw)
  (declare (ignore p-copy-descs))
  (setf (dx12-model-copy-count m) (+ (dx12-model-copy-count m) num-copy-descs)
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList12" "CopyResources")
    (num-source-dest-pairs pp-dest-resources pp-source-resources)
  "batch-copy NUM-SOURCE-DEST-PAIRS whole resources"
  (:cost :draw)
  (declare (ignore pp-dest-resources pp-source-resources))
  (setf (dx12-model-copy-count m) (+ (dx12-model-copy-count m) num-source-dest-pairs)
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList12" "CopyTilesAsync")
    (p-tiled-resource p-tile-region-start-coordinate p-tile-region-size
     p-buffer buffer-offset flags)
  "asynchronously copy tiles between a reserved resource and a buffer"
  (:cost :draw)
  (declare (ignore p-tiled-resource p-tile-region-start-coordinate p-tile-region-size
                   p-buffer buffer-offset flags))
  (setf (dx12-model-copy-count m) (1+ (dx12-model-copy-count m))
        (dx12-model-tile-update-count m) (1+ (dx12-model-tile-update-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList12" "ResolveSubresourceRegionAsync")
    (p-dest-resource dest-subresource dest-x dest-y p-source-resource source-subresource
     p-source-rect format resolve-mode)
  "asynchronously resolve a multisampled subresource region"
  (:cost :draw)
  (declare (ignore p-dest-resource dest-subresource dest-x dest-y p-source-resource
                   source-subresource p-source-rect format resolve-mode))
  (setf (dx12-model-resolve-count m) (1+ (dx12-model-resolve-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList12" "ResolveQueryDataAsync")
    (p-query-heap type start-index num-queries p-dest-buffer dest-offset)
  "asynchronously resolve query heap results into P-DEST-BUFFER"
  (:cost :commands)
  (declare (ignore p-query-heap type start-index p-dest-buffer dest-offset))
  (setf (dx12-model-query-resolved-count m)
        (+ (dx12-model-query-resolved-count m) num-queries)))

(defdx12 ("ID3D12GraphicsCommandList12" "ClearBoundDepthStencilView")
    (clear-flags depth stencil num-regions p-regions)
  "clear the currently bound depth-stencil view over NUM-REGIONS boxes"
  (:cost :draw)
  (declare (ignore clear-flags depth stencil num-regions p-regions))
  (setf (dx12-model-uav-clear-count m) (1+ (dx12-model-uav-clear-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList12" "ClearBoundRenderTargetViews")
    (render-target-mask p-clear-values p-num-regions pp-regions)
  "clear bound render targets selected by RENDER-TARGET-MASK"
  (:cost :draw)
  (declare (ignore render-target-mask p-clear-values p-num-regions pp-regions))
  (setf (dx12-model-uav-clear-count m) (1+ (dx12-model-uav-clear-count m))
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList12" "ClearTextureSubresources")
    (num-clear-descs p-clear-descs)
  "clear NUM-CLEAR-DESCS texture subresources directly"
  (:cost :draw)
  (declare (ignore p-clear-descs))
  (setf (dx12-model-uav-clear-count m) (+ (dx12-model-uav-clear-count m) num-clear-descs)
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList12" "FillBuffers") (num-fill-descs p-fill-descs)
  "fill NUM-FILL-DESCS buffer ranges with repeating bit patterns"
  (:cost :draw)
  (declare (ignore p-fill-descs))
  (setf (dx12-model-uav-clear-count m) (+ (dx12-model-uav-clear-count m) num-fill-descs)
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))

(defdx12 ("ID3D12GraphicsCommandList13" "ConvertLinearAlgebraMatrix") (p-desc desc-count)
  "convert DESC-COUNT cooperative linear-algebra matrix layouts on the GPU"
  (:cost :draw)
  (declare (ignore p-desc))
  (setf (dx12-model-linalg-convert-count m) (+ (dx12-model-linalg-convert-count m) desc-count)
        (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))
