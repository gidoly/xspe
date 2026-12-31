;;;; hooks.lisp - NVN hook bindings into os/horizon/nn.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn.hook and nvn_loader.c ([SCARLETNX]).
;;;;
;;;; Every NVN function is a DEFHOOK form here, its prototype (first taken from
;;;; ScarletNX's src/nx/gpu/nvn/nvn.hook) and its body; those with no body are in
;;;; decls.lisp. The two routed loaders (nvnBootstrapLoader and
;;;; nvnDeviceGetProcAddress) are declared here so
;;;; hook-install traps a game's nvnBootstrapLoader export at boot; each call to
;;;; nvnBootstrapLoader or nvnDeviceGetProcAddress resolves the requested name via
;;;; os.horizon.nn:hook-resolve-stub, allocating a standard stub site in +hook-base+
;;;; (`svc #(+hook-trap+ + 1 + site)`) dispatched by os.horizon.nn:hook-trap.

(in-package :sys.nx.nvn)

;;; ---- routed loaders (nvn.hook `route` lines) ---------------------------------------------------------------

(defun nvn-bootstrap-loader (name-addr)
  "resolve NAME-ADDR through os.horizon.nn's hook table -> stub guest address, or 0 (traced at --log 4)"
  (declare (type (unsigned-byte 64) name-addr))
  (hook-lookup-trace 0 name-addr (hook-resolve-stub name-addr)))

(defun nvn-device-get-proc-address (dev name-addr)
  "resolve NAME-ADDR for NVNdevice DEV through os.horizon.nn's hook table -> stub guest address, or 0 (traced
   at --log 4)"
  (declare (type (unsigned-byte 64) dev name-addr) (ignore dev))
  (hook-lookup-trace 1 name-addr (hook-resolve-stub name-addr)))

(defhook nvn-bootstrap-loader "nvnBootstrapLoader"
  :family device :ret :addr :args ((name :addr))
  (nvn-driver-probe-bootstrap cpu)
  (nvn-bootstrap-loader name))
(defhook nvn-device-get-proc-address "nvnDeviceGetProcAddress"
  :family device :ret :addr :args ((dev :addr) (name :addr)) :nvn-ret nvn-pfnnvngenericfuncptrproc :nvn-args (nvn-const-nvndevice* nvn-const-char*)
  (nvn-device-get-proc-address dev name))

;;; ---- device ------------------------------------------------------------------------------------------------

(defhook nvn-device-builder-set-defaults "nvnDeviceBuilderSetDefaults"
  :family device :ret :void :args ((b :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvndevicebuilder*)
  (nvn-device-builder-set-defaults b))
(defhook nvn-device-builder-set-flags "nvnDeviceBuilderSetFlags"
  :family device :ret :void :args ((b :addr) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvndevicebuilder* nvn-int)
  (nvn-device-builder-set-flags b (wrap 32 flags)))
(defhook nvn-device-builder-get-flags "nvnDeviceBuilderGetFlags"
  :family device :ret :i32 :args ((b :addr))
  (nvn-device-builder-get-flags b))
(defhook nvn-device-initialize "nvnDeviceInitialize"
  :family device :ret :bool :args ((d :addr) (b :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvndevice* nvn-const-nvndevicebuilder*)
  (nvn-device-initialize d b))
(defhook nvn-device-finalize "nvnDeviceFinalize"
  :family device :ret :void :args ((d :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvndevice*)
  (nvn-device-finalize d))
(defhook nvn-device-set-window-origin-mode "nvnDeviceSetWindowOriginMode"
  :family device :ret :void :args ((d :addr) (mode :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvndevice* nvn-nvnwindoworiginmode)
  (nvn-device-set-window-origin-mode d (wrap 32 mode)))
(defhook nvn-device-get-window-origin-mode "nvnDeviceGetWindowOriginMode"
  :family device :ret :i32 :args ((d :addr)) :nvn-ret nvn-nvnwindoworiginmode :nvn-args (nvn-const-nvndevice*)
  (nvn-device-get-window-origin-mode d))
(defhook nvn-device-set-depth-mode "nvnDeviceSetDepthMode"
  :family device :ret :void :args ((d :addr) (mode :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvndevice* nvn-nvndepthmode)
  (nvn-device-set-depth-mode d (wrap 32 mode)))
(defhook nvn-device-get-depth-mode "nvnDeviceGetDepthMode"
  :family device :ret :i32 :args ((d :addr)) :nvn-ret nvn-nvndepthmode :nvn-args (nvn-const-nvndevice*)
  (nvn-device-get-depth-mode d))
(defhook nvn-device-get-integer "nvnDeviceGetInteger"
  :family device :ret :void :args ((d :addr) (what :i32) (out :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvndevice* nvn-nvndeviceinfo nvn-int*)
  (nvn-device-get-integer d (wrap 32 what) out))
(defhook nvn-device-get-texture-handle "nvnDeviceGetTextureHandle"
  :family device :ret :u64 :args ((d :addr) (tex :i32) (smp :i32)) :nvn-ret nvn-nvntexturehandle :nvn-args (nvn-const-nvndevice* nvn-int nvn-int)
  (nvn-device-get-texture-handle d (wrap 32 tex) (wrap 32 smp)))
(defhook nvn-device-get-separate-texture-handle "nvnDeviceGetSeparateTextureHandle"
  :family device :ret :u64 :args ((d :addr) (id :i32)) :nvn-ret nvn-nvnseparatetexturehandle :nvn-args (nvn-const-nvndevice* nvn-int)
  (nvn-device-get-separate-texture-handle d (wrap 32 id)))
(defhook nvn-device-get-separate-sampler-handle "nvnDeviceGetSeparateSamplerHandle"
  :family device :ret :u64 :args ((d :addr) (id :i32)) :nvn-ret nvn-nvnseparatesamplerhandle :nvn-args (nvn-const-nvndevice* nvn-int)
  (nvn-device-get-separate-sampler-handle d (wrap 32 id)))
(defhook nvn-device-get-image-handle "nvnDeviceGetImageHandle"
  :family device :ret :u64 :args ((d :addr) (id :i32)) :nvn-ret nvn-nvnimagehandle :nvn-args (nvn-const-nvndevice* nvn-int)
  (nvn-device-get-image-handle d (wrap 32 id)))
(defhook nvn-device-get-current-timestamp-in-nanoseconds "nvnDeviceGetCurrentTimestampInNanoseconds"
  :family device :ret :u64 :args ((d :addr)) :nvn-ret nvn-uint64_t :nvn-args (nvn-const-nvndevice*)
  (nvn-device-get-current-timestamp-in-nanoseconds d))

;;; ---- memory pool, buffer, texture, descriptor pools --------------------------------------------------------

(defhook nvn-memory-pool-builder-set-defaults "nvnMemoryPoolBuilderSetDefaults"
  :family memory-pool :ret :void :args ((b :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnmemorypoolbuilder*)
  (nvn-memory-pool-builder-set-defaults b))
(defhook nvn-memory-pool-builder-set-device "nvnMemoryPoolBuilderSetDevice"
  :family memory-pool :ret :void :args ((b :addr) (d :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnmemorypoolbuilder* nvn-nvndevice*)
  (nvn-memory-pool-builder-set-device b d))
(defhook nvn-memory-pool-builder-set-storage "nvnMemoryPoolBuilderSetStorage"
  :family memory-pool :ret :void :args ((b :addr) (memory :addr) (size :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvnmemorypoolbuilder* nvn-void* nvn-size_t)
  (nvn-memory-pool-builder-set-storage b memory size))
(defhook nvn-memory-pool-builder-set-flags "nvnMemoryPoolBuilderSetFlags"
  :family memory-pool :ret :void :args ((b :addr) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnmemorypoolbuilder* nvn-int)
  (nvn-memory-pool-builder-set-flags b (wrap 32 flags)))
(defhook nvn-memory-pool-initialize "nvnMemoryPoolInitialize"
  :family memory-pool :ret :bool :args ((p :addr) (b :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnmemorypool* nvn-const-nvnmemorypoolbuilder*)
  (nvn-memory-pool-initialize p b))
(defhook nvn-memory-pool-finalize "nvnMemoryPoolFinalize"
  :family memory-pool :ret :void :args ((p :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnmemorypool*)
  (nvn-memory-pool-finalize p))
(defhook nvn-memory-pool-get-buffer-address "nvnMemoryPoolGetBufferAddress"
  :family memory-pool :ret :u64 :args ((p :addr)) :nvn-ret nvn-nvnbufferaddress :nvn-args (nvn-const-nvnmemorypool*) :weak t
  (nvn-memory-pool-get-buffer-address p))
(defhook nvn-memory-pool-get-size "nvnMemoryPoolGetSize"
  :family memory-pool :ret :usize :args ((p :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvnmemorypool*)
  (nvn-memory-pool-get-size p))
(defhook nvn-memory-pool-get-flags "nvnMemoryPoolGetFlags"
  :family memory-pool :ret :i32 :args ((p :addr)) :nvn-ret nvn-nvnmemorypoolflags :nvn-args (nvn-const-nvnmemorypool*)
  (nvn-memory-pool-get-flags p))
(defhook nvn-memory-pool-map "nvnMemoryPoolMap"
  :family memory-pool :ret :addr :args ((p :addr)) :nvn-ret nvn-void* :nvn-args (nvn-const-nvnmemorypool*)
  (nvn-memory-pool-map p))

(defhook nvn-buffer-builder-set-defaults "nvnBufferBuilderSetDefaults"
  :family buffer :ret :void :args ((b :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnbufferbuilder*)
  (nvn-buffer-builder-set-defaults b))
(defhook nvn-buffer-builder-set-device "nvnBufferBuilderSetDevice"
  :family buffer :ret :void :args ((b :addr) (d :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnbufferbuilder* nvn-nvndevice*)
  (nvn-buffer-builder-set-device b d))
(defhook nvn-buffer-builder-set-storage "nvnBufferBuilderSetStorage"
  :family buffer :ret :void :args ((b :addr) (pool :addr) (offset :isize) (size :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvnbufferbuilder* nvn-nvnmemorypool* nvn-ptrdiff_t nvn-size_t)
  (nvn-buffer-builder-set-storage b pool (wrap 64 offset) size))
(defhook nvn-buffer-initialize "nvnBufferInitialize"
  :family buffer :ret :bool :args ((buf :addr) (b :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnbuffer* nvn-const-nvnbufferbuilder*)
  (nvn-buffer-initialize buf b))
(defhook nvn-buffer-finalize "nvnBufferFinalize"
  :family buffer :ret :void :args ((buf :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnbuffer*)
  (nvn-buffer-finalize buf))
(defhook nvn-buffer-get-address "nvnBufferGetAddress"
  :family buffer :ret :u64 :args ((buf :addr)) :nvn-ret nvn-nvnbufferaddress :nvn-args (nvn-const-nvnbuffer*) :weak t
  (nvn-buffer-get-address buf))
(defhook nvn-buffer-get-size "nvnBufferGetSize"
  :family buffer :ret :usize :args ((buf :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvnbuffer*)
  (nvn-buffer-get-size buf))
(defhook nvn-buffer-map "nvnBufferMap"
  :family buffer :ret :addr :args ((buf :addr)) :nvn-ret nvn-void* :nvn-args (nvn-const-nvnbuffer*)
  (nvn-buffer-map buf))

(defhook nvn-texture-builder-set-defaults "nvnTextureBuilderSetDefaults"
  :family texture :ret :void :args ((b :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder*)
  (nvn-texture-builder-set-defaults b))
(defhook nvn-texture-builder-set-device "nvnTextureBuilderSetDevice"
  :family texture :ret :void :args ((b :addr) (d :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-nvndevice*)
  (nvn-texture-builder-set-device b d))
(defhook nvn-texture-builder-set-flags "nvnTextureBuilderSetFlags"
  :family texture :ret :void :args ((b :addr) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-int)
  (nvn-texture-builder-set-flags b (wrap 32 flags)))
(defhook nvn-texture-builder-set-target "nvnTextureBuilderSetTarget"
  :family texture :ret :void :args ((b :addr) (target :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-nvntexturetarget)
  (nvn-texture-builder-set-target b (wrap 32 target)))
(defhook nvn-texture-builder-set-width "nvnTextureBuilderSetWidth"
  :family texture :ret :void :args ((b :addr) (w :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-int)
  (nvn-texture-builder-set-width b (wrap 32 w)))
(defhook nvn-texture-builder-set-height "nvnTextureBuilderSetHeight"
  :family texture :ret :void :args ((b :addr) (h :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-int)
  (nvn-texture-builder-set-height b (wrap 32 h)))
(defhook nvn-texture-builder-set-depth "nvnTextureBuilderSetDepth"
  :family texture :ret :void :args ((b :addr) (depth :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-int)
  (nvn-texture-builder-set-depth b (wrap 32 depth)))
(defhook nvn-texture-builder-set-size2-d "nvnTextureBuilderSetSize2D"
  :family texture :ret :void :args ((b :addr) (w :i32) (h :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-int nvn-int)
  (nvn-texture-builder-set-size-2d b (wrap 32 w) (wrap 32 h)))
(defhook nvn-texture-builder-set-size3-d "nvnTextureBuilderSetSize3D"
  :family texture :ret :void :args ((b :addr) (w :i32) (h :i32) (d :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-int nvn-int nvn-int)
  (nvn-texture-builder-set-size-3d b (wrap 32 w) (wrap 32 h) (wrap 32 d)))
(defhook nvn-texture-builder-set-levels "nvnTextureBuilderSetLevels"
  :family texture :ret :void :args ((b :addr) (levels :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-int)
  (nvn-texture-builder-set-levels b (wrap 32 levels)))
(defhook nvn-texture-builder-set-format "nvnTextureBuilderSetFormat"
  :family texture :ret :void :args ((b :addr) (format :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-nvnformat)
  (nvn-texture-builder-set-format b (wrap 32 format)))
(defhook nvn-texture-builder-set-samples "nvnTextureBuilderSetSamples"
  :family texture :ret :void :args ((b :addr) (samples :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-int)
  (nvn-texture-builder-set-samples b (wrap 32 samples)))
(defhook nvn-texture-builder-set-stride "nvnTextureBuilderSetStride"
  :family texture :ret :void :args ((b :addr) (stride :isize)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-ptrdiff_t)
  (nvn-texture-builder-set-stride b (wrap 32 stride)))
(defhook nvn-texture-builder-set-storage "nvnTextureBuilderSetStorage"
  :family texture :ret :void :args ((b :addr) (pool :addr) (offset :isize)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-nvnmemorypool* nvn-ptrdiff_t)
  (nvn-texture-builder-set-storage b pool (wrap 64 offset)))
(defhook nvn-texture-builder-get-storage-size "nvnTextureBuilderGetStorageSize"
  :family texture :ret :usize :args ((b :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvntexturebuilder*)
  (nvn-texture-builder-get-storage-size b))
(defhook nvn-texture-builder-get-storage-alignment "nvnTextureBuilderGetStorageAlignment"
  :family texture :ret :usize :args ((b :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvntexturebuilder*)
  (nvn-texture-builder-get-storage-alignment b))
(defhook nvn-texture-initialize "nvnTextureInitialize"
  :family texture :ret :bool :args ((tex :addr) (b :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvntexture* nvn-const-nvntexturebuilder*)
  (nvn-texture-initialize tex b))
(defhook nvn-texture-finalize "nvnTextureFinalize"
  :family texture :ret :void :args ((tex :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvntexture*)
  (nvn-texture-finalize tex))
(defhook nvn-texture-get-width "nvnTextureGetWidth"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexture*)
  (nvn-texture-get-width tex))
(defhook nvn-texture-get-height "nvnTextureGetHeight"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexture*)
  (nvn-texture-get-height tex))
(defhook nvn-texture-get-depth "nvnTextureGetDepth"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexture*)
  (nvn-texture-get-depth tex))
(defhook nvn-texture-get-format "nvnTextureGetFormat"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-nvnformat :nvn-args (nvn-const-nvntexture*)
  (nvn-texture-get-format tex))
(defhook nvn-texture-get-target "nvnTextureGetTarget"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-nvntexturetarget :nvn-args (nvn-const-nvntexture*)
  (nvn-texture-get-target tex))
(defhook nvn-texture-get-storage-size "nvnTextureGetStorageSize"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexture*)
  (nvn-texture-get-storage-size tex))
(defhook nvn-texture-get-texture-address "nvnTextureGetTextureAddress"
  :family texture :ret :u64 :args ((tex :addr)) :nvn-ret nvn-nvntextureaddress :nvn-args (nvn-const-nvntexture*)
  (nvn-texture-get-texture-address tex))

(defhook nvn-texture-pool-initialize "nvnTexturePoolInitialize"
  :family texture :ret :bool :args ((tp :addr) (pool :addr) (offset :isize) (count :i32)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvntexturepool* nvn-const-nvnmemorypool* nvn-ptrdiff_t nvn-int)
  (nvn-texture-pool-initialize tp pool (wrap 64 offset) (wrap 32 count)))
(defhook nvn-texture-pool-finalize "nvnTexturePoolFinalize"
  :family texture :ret :void :args ((tp :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturepool*)
  (nvn-texture-pool-finalize tp))
(defhook nvn-sampler-pool-initialize "nvnSamplerPoolInitialize"
  :family sampler :ret :bool :args ((sp :addr) (pool :addr) (offset :isize) (count :i32)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnsamplerpool* nvn-const-nvnmemorypool* nvn-ptrdiff_t nvn-int)
  (nvn-sampler-pool-initialize sp pool (wrap 64 offset) (wrap 32 count)))
(defhook nvn-sampler-pool-finalize "nvnSamplerPoolFinalize"
  :family sampler :ret :void :args ((sp :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnsamplerpool*)
  (nvn-sampler-pool-finalize sp))

;;; ---- queue -------------------------------------------------------------------------------------------------

(defhook nvn-queue-builder-set-defaults "nvnQueueBuilderSetDefaults"
  :family queue :ret :void :args ((b :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueuebuilder*)
  (nvn-queue-builder-set-defaults b))
(defhook nvn-queue-builder-set-device "nvnQueueBuilderSetDevice"
  :family queue :ret :void :args ((b :addr) (d :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueuebuilder* nvn-nvndevice*)
  (nvn-queue-builder-set-device b d))
(defhook nvn-queue-builder-set-flags "nvnQueueBuilderSetFlags"
  :family queue :ret :void :args ((b :addr) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueuebuilder* nvn-int)
  (nvn-queue-builder-set-flags b (wrap 32 flags)))
(defhook nvn-queue-builder-set-command-memory-size "nvnQueueBuilderSetCommandMemorySize"
  :family queue :ret :void :args ((b :addr) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueuebuilder* nvn-size_t)
  (nvn-queue-builder-set-command-memory-size b (wrap 32 sz)))
(defhook nvn-queue-builder-set-compute-memory-size "nvnQueueBuilderSetComputeMemorySize"
  :family queue :ret :void :args ((b :addr) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueuebuilder* nvn-size_t)
  (nvn-queue-builder-set-compute-memory-size b (wrap 32 sz)))
(defhook nvn-queue-builder-set-control-memory-size "nvnQueueBuilderSetControlMemorySize"
  :family queue :ret :void :args ((b :addr) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueuebuilder* nvn-size_t)
  (nvn-queue-builder-set-control-memory-size b (wrap 32 sz)))
(defhook nvn-queue-builder-set-command-flush-threshold "nvnQueueBuilderSetCommandFlushThreshold"
  :family queue :ret :void :args ((b :addr) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueuebuilder* nvn-size_t)
  (nvn-queue-builder-set-command-flush-threshold b (wrap 32 sz)))
(defhook nvn-queue-builder-get-queue-memory-size "nvnQueueBuilderGetQueueMemorySize"
  :family queue :ret :usize :args ((b :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvnqueuebuilder*)
  (nvn-queue-builder-get-queue-memory-size b))
(defhook nvn-queue-builder-set-queue-memory "nvnQueueBuilderSetQueueMemory"
  :family queue :ret :void :args ((b :addr) (mem :addr) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueuebuilder* nvn-void* nvn-size_t)
  (nvn-queue-builder-set-queue-memory b mem (wrap 32 sz)))
(defhook nvn-queue-initialize "nvnQueueInitialize"
  :family queue :ret :bool :args ((q :addr) (b :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnqueue* nvn-const-nvnqueuebuilder*)
  (nvn-queue-initialize q b))
(defhook nvn-queue-finalize "nvnQueueFinalize"
  :family queue :ret :void :args ((q :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueue*)
  (nvn-queue-finalize q))
(defhook nvn-queue-submit-commands "nvnQueueSubmitCommands"
  :family queue :ret :void :args ((q :addr) (n :i32) (handles :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueue* nvn-int nvn-const-nvncommandhandle*)
  (nvn-queue-submit-commands q (wrap 32 n) handles))
(defhook nvn-queue-flush "nvnQueueFlush"
  :family queue :ret :void :args ((q :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueue*)
  (nvn-queue-flush q))
(defhook nvn-queue-finish "nvnQueueFinish"
  :family queue :ret :void :args ((q :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueue*)
  (nvn-queue-finish q))

;;; ---- command buffer ----------------------------------------------------------------------------------------

(defhook nvn-command-buffer-initialize "nvnCommandBufferInitialize"
  :family command-buffer :ret :bool :args ((cb :addr) (d :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvncommandbuffer* nvn-nvndevice*)
  (nvn-cmd-initialize cb d))
(defhook nvn-command-buffer-finalize "nvnCommandBufferFinalize"
  :family command-buffer :ret :void :args ((cb :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer*)
  (nvn-cmd-finalize cb))
(defhook nvn-command-buffer-add-command-memory "nvnCommandBufferAddCommandMemory"
  :family command-buffer :ret :void :args ((cb :addr) (pool :addr) (off :isize) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnmemorypool* nvn-ptrdiff_t nvn-size_t)
  (nvn-cmd-add-command-memory cb pool (wrap 64 off) sz))
(defhook nvn-command-buffer-add-control-memory "nvnCommandBufferAddControlMemory"
  :family command-buffer :ret :void :args ((cb :addr) (mem :addr) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-void* nvn-size_t)
  (nvn-cmd-add-control-memory cb mem sz))
(defhook nvn-command-buffer-get-command-memory-size "nvnCommandBufferGetCommandMemorySize"
  :family command-buffer :ret :usize :args ((cb :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvncommandbuffer*) :weak t
  (nvn-cmd-get-command-memory-size cb))
(defhook nvn-command-buffer-get-command-memory-used "nvnCommandBufferGetCommandMemoryUsed"
  :family command-buffer :ret :usize :args ((cb :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvncommandbuffer*) :weak t
  (nvn-cmd-get-command-memory-used cb))
(defhook nvn-command-buffer-get-command-memory-free "nvnCommandBufferGetCommandMemoryFree"
  :family command-buffer :ret :usize :args ((cb :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvncommandbuffer*) :weak t
  (nvn-cmd-get-command-memory-free cb))
(defhook nvn-command-buffer-get-control-memory-size "nvnCommandBufferGetControlMemorySize"
  :family command-buffer :ret :usize :args ((cb :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvncommandbuffer*) :weak t
  (nvn-cmd-get-control-memory-size cb))
(defhook nvn-command-buffer-get-control-memory-used "nvnCommandBufferGetControlMemoryUsed"
  :family command-buffer :ret :usize :args ((cb :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvncommandbuffer*) :weak t
  (nvn-cmd-get-control-memory-used cb))
(defhook nvn-command-buffer-get-control-memory-free "nvnCommandBufferGetControlMemoryFree"
  :family command-buffer :ret :usize :args ((cb :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvncommandbuffer*) :weak t
  (nvn-cmd-get-control-memory-free cb))
(defhook nvn-command-buffer-begin-recording "nvnCommandBufferBeginRecording"
  :family command-buffer :ret :void :args ((cb :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer*) :weak t
  (nvn-cmd-begin-recording cb))
(defhook nvn-command-buffer-end-recording "nvnCommandBufferEndRecording"
  :family command-buffer :ret :u64 :args ((cb :addr)) :nvn-ret nvn-nvncommandhandle :nvn-args (nvn-nvncommandbuffer*)
  (nvn-cmd-end-recording cb))
(defhook nvn-command-buffer-call-commands "nvnCommandBufferCallCommands"
  :family command-buffer :ret :void :args ((cb :addr) (n :i32) (handles :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-const-nvncommandhandle*) :weak t
  (nvn-cmd-call-commands cb (wrap 32 n) handles))
(defhook nvn-command-buffer-barrier "nvnCommandBufferBarrier"
  :family command-buffer :ret :void :args ((cb :addr) (bits :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int) :weak t
  (nvn-cmd-barrier cb (wrap 32 bits)))
(defhook nvn-command-buffer-set-texture-pool "nvnCommandBufferSetTexturePool"
  :family command-buffer :ret :void :args ((cb :addr) (tp :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexturepool*) :weak t
  (nvn-cmd-set-texture-pool cb tp))
(defhook nvn-command-buffer-set-sampler-pool "nvnCommandBufferSetSamplerPool"
  :family command-buffer :ret :void :args ((cb :addr) (sp :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnsamplerpool*) :weak t
  (nvn-cmd-set-sampler-pool cb sp))

;;; ---- state objects & binds ---------------------------------------------------------------------------------

(defhook nvn-blend-state-set-defaults "nvnBlendStateSetDefaults"
  :family state :ret :void :args ((s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnblendstate*) :weak t
  (nvn-blend-state-set-defaults s))
(defhook nvn-blend-state-set-blend-target "nvnBlendStateSetBlendTarget"
  :family state :ret :void :args ((s :addr) (target :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnblendstate* nvn-int) :weak t
  (nvn-blend-state-set-blend-target s (wrap 32 target)))
(defhook nvn-blend-state-set-blend-func "nvnBlendStateSetBlendFunc"
  :family state :ret :void :args ((s :addr) (sr :i32) (dr :i32) (sa :i32) (da :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnblendstate* nvn-nvnblendfunc nvn-nvnblendfunc nvn-nvnblendfunc nvn-nvnblendfunc) :weak t
  (nvn-blend-state-set-blend-func s (wrap 32 sr) (wrap 32 dr) (wrap 32 sa) (wrap 32 da)))
(defhook nvn-blend-state-set-blend-equation "nvnBlendStateSetBlendEquation"
  :family state :ret :void :args ((s :addr) (rgb :i32) (a :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnblendstate* nvn-nvnblendequation nvn-nvnblendequation) :weak t
  (nvn-blend-state-set-blend-equation s (wrap 32 rgb) (wrap 32 a)))

(defhook nvn-color-state-set-defaults "nvnColorStateSetDefaults"
  :family state :ret :void :args ((s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncolorstate*) :weak t
  (nvn-color-state-set-defaults s))
(defhook nvn-color-state-set-blend-enable "nvnColorStateSetBlendEnable"
  :family state :ret :void :args ((s :addr) (i :i32) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvncolorstate* nvn-int nvn-nvnboolean) :weak t
  (nvn-color-state-set-blend-enable s (wrap 32 i) (wrap 32 on)))
(defhook nvn-color-state-set-logic-op "nvnColorStateSetLogicOp"
  :family state :ret :void :args ((s :addr) (op :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncolorstate* nvn-nvnlogicop) :weak t
  (nvn-color-state-set-logic-op s (wrap 32 op)))
(defhook nvn-color-state-set-alpha-test "nvnColorStateSetAlphaTest"
  :family state :ret :void :args ((s :addr) (fn :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncolorstate* nvn-nvnalphafunc) :weak t
  (nvn-color-state-set-alpha-test s (wrap 32 fn)))

(defhook nvn-channel-mask-state-set-defaults "nvnChannelMaskStateSetDefaults"
  :family state :ret :void :args ((s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnchannelmaskstate*) :weak t
  (nvn-channel-mask-state-set-defaults s))
(defhook nvn-channel-mask-state-set-channel-mask "nvnChannelMaskStateSetChannelMask"
  :family state :ret :void :args ((s :addr) (i :i32) (r :bool) (g :bool) (b :bool) (a :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvnchannelmaskstate* nvn-int nvn-nvnboolean nvn-nvnboolean nvn-nvnboolean nvn-nvnboolean) :weak t
  (nvn-channel-mask-state-set-channel-mask s (wrap 32 i) (wrap 32 r) (wrap 32 g) (wrap 32 b) (wrap 32 a)))

(defhook nvn-depth-stencil-state-set-defaults "nvnDepthStencilStateSetDefaults"
  :family state :ret :void :args ((s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvndepthstencilstate*) :weak t
  (nvn-depth-stencil-state-set-defaults s))
(defhook nvn-depth-stencil-state-set-depth-test-enable "nvnDepthStencilStateSetDepthTestEnable"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvndepthstencilstate* nvn-nvnboolean) :weak t
  (nvn-depth-stencil-state-set-depth-test-enable s (wrap 32 on)))
(defhook nvn-depth-stencil-state-set-depth-write-enable "nvnDepthStencilStateSetDepthWriteEnable"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvndepthstencilstate* nvn-nvnboolean) :weak t
  (nvn-depth-stencil-state-set-depth-write-enable s (wrap 32 on)))
(defhook nvn-depth-stencil-state-set-depth-func "nvnDepthStencilStateSetDepthFunc"
  :family state :ret :void :args ((s :addr) (fn :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvndepthstencilstate* nvn-nvndepthfunc) :weak t
  (nvn-depth-stencil-state-set-depth-func s (wrap 32 fn)))
(defhook nvn-depth-stencil-state-set-stencil-test-enable "nvnDepthStencilStateSetStencilTestEnable"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvndepthstencilstate* nvn-nvnboolean) :weak t
  (nvn-depth-stencil-state-set-stencil-test-enable s (wrap 32 on)))
(defhook nvn-depth-stencil-state-set-stencil-func "nvnDepthStencilStateSetStencilFunc"
  :family state :ret :void :args ((s :addr) (face :i32) (fn :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvndepthstencilstate* nvn-nvnface nvn-nvnstencilfunc) :weak t
  (nvn-depth-stencil-state-set-stencil-func s (wrap 32 face) (wrap 32 fn)))
(defhook nvn-depth-stencil-state-set-stencil-op "nvnDepthStencilStateSetStencilOp"
  :family state :ret :void :args ((s :addr) (face :i32) (f :i32) (zf :i32) (zp :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvndepthstencilstate* nvn-nvnface nvn-nvnstencilop nvn-nvnstencilop nvn-nvnstencilop) :weak t
  (nvn-depth-stencil-state-set-stencil-op s (wrap 32 face) (wrap 32 f) (wrap 32 zf) (wrap 32 zp)))

(defhook nvn-polygon-state-set-defaults "nvnPolygonStateSetDefaults"
  :family state :ret :void :args ((s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnpolygonstate*) :weak t
  (nvn-polygon-state-set-defaults s))
(defhook nvn-polygon-state-set-cull-face "nvnPolygonStateSetCullFace"
  :family state :ret :void :args ((s :addr) (face :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnpolygonstate* nvn-nvnface) :weak t
  (nvn-polygon-state-set-cull-face s (wrap 32 face)))
(defhook nvn-polygon-state-set-front-face "nvnPolygonStateSetFrontFace"
  :family state :ret :void :args ((s :addr) (face :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnpolygonstate* nvn-nvnfrontface) :weak t
  (nvn-polygon-state-set-front-face s (wrap 32 face)))
(defhook nvn-polygon-state-set-polygon-mode "nvnPolygonStateSetPolygonMode"
  :family state :ret :void :args ((s :addr) (mode :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnpolygonstate* nvn-nvnpolygonmode) :weak t
  (nvn-polygon-state-set-polygon-mode s (wrap 32 mode)))
(defhook nvn-polygon-state-set-polygon-offset-enables "nvnPolygonStateSetPolygonOffsetEnables"
  :family state :ret :void :args ((s :addr) (en :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnpolygonstate* nvn-int) :weak t
  (nvn-polygon-state-set-polygon-offset-enables s (wrap 32 en)))

(defhook nvn-multisample-state-set-defaults "nvnMultisampleStateSetDefaults"
  :family state :ret :void :args ((s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate*) :weak t
  (nvn-multisample-state-set-defaults s))
(defhook nvn-multisample-state-set-multisample-enable "nvnMultisampleStateSetMultisampleEnable"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-nvnboolean) :weak t
  (nvn-multisample-state-set-multisample-enable s (wrap 32 on)))
(defhook nvn-multisample-state-set-samples "nvnMultisampleStateSetSamples"
  :family state :ret :void :args ((s :addr) (n :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-int) :weak t
  (nvn-multisample-state-set-samples s (wrap 32 n)))
(defhook nvn-multisample-state-set-alpha-to-coverage-enable "nvnMultisampleStateSetAlphaToCoverageEnable"
  :family state :ret :void :args ((s :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvnmultisamplestate* nvn-nvnboolean) :weak t
  (nvn-multisample-state-set-alpha-to-coverage-enable s (wrap 32 on)))

(defhook nvn-vertex-attrib-state-set-defaults "nvnVertexAttribStateSetDefaults"
  :family state :ret :void :args ((s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnvertexattribstate*) :weak t
  (nvn-vertex-attrib-state-set-defaults s))
(defhook nvn-vertex-attrib-state-set-format "nvnVertexAttribStateSetFormat"
  :family state :ret :void :args ((s :addr) (fmt :i32) (off :isize)) :nvn-ret nvn-void :nvn-args (nvn-nvnvertexattribstate* nvn-nvnformat nvn-ptrdiff_t) :weak t
  (nvn-vertex-attrib-state-set-format s (wrap 32 fmt) (wrap 32 off)))
(defhook nvn-vertex-attrib-state-set-stream-index "nvnVertexAttribStateSetStreamIndex"
  :family state :ret :void :args ((s :addr) (i :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnvertexattribstate* nvn-int) :weak t
  (nvn-vertex-attrib-state-set-stream-index s (wrap 32 i)))

(defhook nvn-vertex-stream-state-set-defaults "nvnVertexStreamStateSetDefaults"
  :family state :ret :void :args ((s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnvertexstreamstate*) :weak t
  (nvn-vertex-stream-state-set-defaults s))
(defhook nvn-vertex-stream-state-set-stride "nvnVertexStreamStateSetStride"
  :family state :ret :void :args ((s :addr) (stride :isize)) :nvn-ret nvn-void :nvn-args (nvn-nvnvertexstreamstate* nvn-ptrdiff_t) :weak t
  (nvn-vertex-stream-state-set-stride s (wrap 32 stride)))
(defhook nvn-vertex-stream-state-set-divisor "nvnVertexStreamStateSetDivisor"
  :family state :ret :void :args ((s :addr) (div :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnvertexstreamstate* nvn-int) :weak t
  (nvn-vertex-stream-state-set-divisor s (wrap 32 div)))

(defhook nvn-command-buffer-bind-blend-state "nvnCommandBufferBindBlendState"
  :family command-buffer :ret :void :args ((cb :addr) (st :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnblendstate*) :weak t
  (nvn-cmd-bind-blend-state cb st))
(defhook nvn-command-buffer-bind-color-state "nvnCommandBufferBindColorState"
  :family command-buffer :ret :void :args ((cb :addr) (st :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvncolorstate*) :weak t
  (nvn-cmd-bind-color-state cb st))
(defhook nvn-command-buffer-bind-channel-mask-state "nvnCommandBufferBindChannelMaskState"
  :family command-buffer :ret :void :args ((cb :addr) (st :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnchannelmaskstate*) :weak t
  (nvn-cmd-bind-channel-mask-state cb st))
(defhook nvn-command-buffer-bind-depth-stencil-state "nvnCommandBufferBindDepthStencilState"
  :family command-buffer :ret :void :args ((cb :addr) (st :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvndepthstencilstate*) :weak t
  (nvn-cmd-bind-depth-stencil-state cb st))
(defhook nvn-command-buffer-bind-polygon-state "nvnCommandBufferBindPolygonState"
  :family command-buffer :ret :void :args ((cb :addr) (st :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnpolygonstate*) :weak t
  (nvn-cmd-bind-polygon-state cb st))
(defhook nvn-command-buffer-bind-multisample-state "nvnCommandBufferBindMultisampleState"
  :family command-buffer :ret :void :args ((cb :addr) (st :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnmultisamplestate*) :weak t
  (nvn-cmd-bind-multisample-state cb st))
(defhook nvn-command-buffer-bind-vertex-attrib-state "nvnCommandBufferBindVertexAttribState"
  :family command-buffer :ret :void :args ((cb :addr) (n :i32) (st :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-const-nvnvertexattribstate*) :weak t
  (nvn-cmd-bind-vertex-attrib-state cb (wrap 32 n) st))
(defhook nvn-command-buffer-bind-vertex-stream-state "nvnCommandBufferBindVertexStreamState"
  :family command-buffer :ret :void :args ((cb :addr) (n :i32) (st :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-const-nvnvertexstreamstate*) :weak t
  (nvn-cmd-bind-vertex-stream-state cb (wrap 32 n) st))
(defhook nvn-command-buffer-bind-vertex-buffer "nvnCommandBufferBindVertexBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (i :i32) (addr :u64) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-nvnbufferaddress nvn-size_t) :weak t
  (nvn-cmd-bind-vertex-buffer cb (wrap 32 i) addr sz))
(defhook nvn-command-buffer-bind-uniform-buffer "nvnCommandBufferBindUniformBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (st :i32) (i :i32) (addr :u64) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-nvnbufferaddress nvn-size_t) :weak t
  (nvn-cmd-bind-uniform-buffer cb (wrap 32 st) (wrap 32 i) addr sz))
(defhook nvn-command-buffer-set-viewport "nvnCommandBufferSetViewport"
  :family command-buffer :ret :void :args ((cb :addr) (x :i32) (y :i32) (w :i32) (h :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int nvn-int nvn-int) :weak t
  (nvn-cmd-set-viewport cb x y w h))
(defhook nvn-command-buffer-set-depth-range "nvnCommandBufferSetDepthRange"
  :family command-buffer :ret :void :args ((cb :addr) (n :f32) (f :f32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-float nvn-float) :weak t
  (nvn-cmd-set-depth-range cb n f))
(defhook nvn-command-buffer-set-scissor "nvnCommandBufferSetScissor"
  :family command-buffer :ret :void :args ((cb :addr) (x :i32) (y :i32) (w :i32) (h :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int nvn-int nvn-int) :weak t
  (nvn-cmd-set-scissor cb x y w h))
(defhook nvn-command-buffer-set-blend-color "nvnCommandBufferSetBlendColor"
  :family command-buffer :ret :void :args ((cb :addr) (rgba :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-float*) :weak t
  (nvn-cmd-set-blend-color cb rgba))
(defhook nvn-command-buffer-set-stencil-value-mask "nvnCommandBufferSetStencilValueMask"
  :family command-buffer :ret :void :args ((cb :addr) (face :i32) (mask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnface nvn-int) :weak t
  (nvn-cmd-set-stencil-value-mask cb (wrap 32 face) (wrap 32 mask)))
(defhook nvn-command-buffer-set-stencil-mask "nvnCommandBufferSetStencilMask"
  :family command-buffer :ret :void :args ((cb :addr) (face :i32) (mask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnface nvn-int) :weak t
  (nvn-cmd-set-stencil-mask cb (wrap 32 face) (wrap 32 mask)))
(defhook nvn-command-buffer-set-stencil-ref "nvnCommandBufferSetStencilRef"
  :family command-buffer :ret :void :args ((cb :addr) (face :i32) (ref :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnface nvn-int) :weak t
  (nvn-cmd-set-stencil-ref cb (wrap 32 face) (wrap 32 ref)))
(defhook nvn-command-buffer-set-line-width "nvnCommandBufferSetLineWidth"
  :family command-buffer :ret :void :args ((cb :addr) (width :f32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-float) :weak t
  (nvn-cmd-set-line-width cb width))
(defhook nvn-command-buffer-set-point-size "nvnCommandBufferSetPointSize"
  :family command-buffer :ret :void :args ((cb :addr) (sz :f32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-float) :weak t
  (nvn-cmd-set-point-size cb sz))
(defhook nvn-command-buffer-set-alpha-ref "nvnCommandBufferSetAlphaRef"
  :family command-buffer :ret :void :args ((cb :addr) (ref :f32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-float) :weak t
  (nvn-cmd-set-alpha-ref cb ref))
(defhook nvn-command-buffer-set-polygon-offset-clamp "nvnCommandBufferSetPolygonOffsetClamp"
  :family command-buffer :ret :void :args ((cb :addr) (factor :f32) (units :f32) (clamp :f32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-float nvn-float nvn-float) :weak t
  (nvn-cmd-set-polygon-offset-clamp cb factor units clamp))
(defhook nvn-command-buffer-set-primitive-restart "nvnCommandBufferSetPrimitiveRestart"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool) (idx :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnboolean nvn-int) :weak t
  (nvn-cmd-set-primitive-restart cb (wrap 32 on) (wrap 32 idx)))
(defhook nvn-command-buffer-set-rasterizer-discard "nvnCommandBufferSetRasterizerDiscard"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnboolean) :weak t
  (nvn-cmd-set-rasterizer-discard cb (wrap 32 on)))
(defhook nvn-command-buffer-set-render-targets "nvnCommandBufferSetRenderTargets"
  :family command-buffer :ret :void :args ((cb :addr) (n :i32) (colors :addr) (views :addr) (depth :addr) (dview :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-const-nvntexture*const* nvn-const-nvntextureview*const* nvn-const-nvntexture* nvn-const-nvntextureview*) :weak t
  (nvn-cmd-set-render-targets cb (wrap 32 n) colors views depth dview))

;;; ---- programs, draws, clears, compute, copies --------------------------------------------------------------

(defhook nvn-program-initialize "nvnProgramInitialize"
  :family program :ret :bool :args ((p :addr) (d :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnprogram* nvn-nvndevice*)
  (nvn-program-initialize p d))
(defhook nvn-program-finalize "nvnProgramFinalize"
  :family program :ret :void :args ((p :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnprogram*)
  (nvn-program-finalize p))
(defhook nvn-program-set-shaders "nvnProgramSetShaders"
  :family program :ret :bool :args ((p :addr) (n :i32) (sd :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnprogram* nvn-int nvn-const-nvnshaderdata*)
  (nvn-program-set-shaders p (wrap 32 n) sd))
(defhook nvn-command-buffer-bind-program "nvnCommandBufferBindProgram"
  :family command-buffer :ret :void :args ((cb :addr) (prog :addr) (stages :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnprogram* nvn-int)
  (nvn-cmd-bind-program cb prog (wrap 32 stages)))

(defhook nvn-command-buffer-draw-arrays "nvnCommandBufferDrawArrays"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (first :i32) (count :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-int nvn-int) :weak t
  (nvn-cmd-draw-arrays cb (wrap 32 prim) (wrap 32 first) (wrap 32 count)))
(defhook nvn-command-buffer-draw-arrays-instanced "nvnCommandBufferDrawArraysInstanced"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (first :i32) (count :i32) (base-inst :i32) (insts :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-int nvn-int nvn-int nvn-int) :weak t
  (nvn-cmd-draw-arrays-instanced cb (wrap 32 prim) (wrap 32 first) (wrap 32 count)
                                 (wrap 32 base-inst) (wrap 32 insts)))
(defhook nvn-command-buffer-draw-elements "nvnCommandBufferDrawElements"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (ty :i32) (count :i32) (ib :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-nvnindextype nvn-int nvn-nvnbufferaddress) :weak t
  (nvn-cmd-draw-elements cb (wrap 32 prim) (wrap 32 ty) (wrap 32 count) ib))
(defhook nvn-command-buffer-draw-elements-base-vertex "nvnCommandBufferDrawElementsBaseVertex"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (ty :i32) (count :i32) (ib :u64) (base-v :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-nvnindextype nvn-int nvn-nvnbufferaddress nvn-int) :weak t
  (nvn-cmd-draw-elements-base-vertex cb (wrap 32 prim) (wrap 32 ty) (wrap 32 count) ib (wrap 32 base-v)))
(defhook nvn-command-buffer-draw-elements-instanced "nvnCommandBufferDrawElementsInstanced"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (ty :i32) (count :i32) (ib :u64) (base-v :i32) (base-inst :i32) (insts :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-nvnindextype nvn-int nvn-nvnbufferaddress nvn-int nvn-int nvn-int) :weak t
  (nvn-cmd-draw-elements-instanced cb (wrap 32 prim) (wrap 32 ty) (wrap 32 count) ib
                                   (wrap 32 base-v) (wrap 32 base-inst) (wrap 32 insts)))
(defhook nvn-command-buffer-clear-color "nvnCommandBufferClearColor"
  :family command-buffer :ret :void :args ((cb :addr) (idx :i32) (rgba :addr) (mask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-const-float* nvn-int) :weak t
  (nvn-cmd-clear-color cb (wrap 32 idx) rgba (wrap 32 mask)))
(defhook nvn-command-buffer-clear-depth-stencil "nvnCommandBufferClearDepthStencil"
  :family command-buffer :ret :void :args ((cb :addr) (depth :f32) (dmask :bool) (stencil :i32) (smask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-float nvn-nvnboolean nvn-int nvn-int) :weak t
  (nvn-cmd-clear-depth-stencil cb depth (wrap 32 dmask) (wrap 32 stencil) (wrap 32 smask)))
(defhook nvn-command-buffer-dispatch-compute "nvnCommandBufferDispatchCompute"
  :family command-buffer :ret :void :args ((cb :addr) (x :i32) (y :i32) (z :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int nvn-int)
  (nvn-cmd-dispatch-compute cb (wrap 32 x) (wrap 32 y) (wrap 32 z)))

(defhook nvn-command-buffer-copy-buffer-to-buffer "nvnCommandBufferCopyBufferToBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (src :u64) (dst :u64) (sz :usize) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress nvn-nvnbufferaddress nvn-size_t nvn-int)
  (nvn-cmd-copy-buffer-to-buffer cb src dst sz (wrap 32 flags)))
(defhook nvn-command-buffer-copy-buffer-to-texture "nvnCommandBufferCopyBufferToTexture"
  :family command-buffer :ret :void :args ((cb :addr) (src :u64) (tex :addr) (view :addr) (reg :addr) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-int)
  (nvn-cmd-copy-buffer-to-texture cb src tex view reg (wrap 32 flags)))
(defhook nvn-command-buffer-copy-texture-to-buffer "nvnCommandBufferCopyTextureToBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (tex :addr) (view :addr) (reg :addr) (dst :u64) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-nvnbufferaddress nvn-int)
  (nvn-cmd-copy-texture-to-buffer cb tex view reg dst (wrap 32 flags)))
(defhook nvn-command-buffer-copy-texture-to-texture "nvnCommandBufferCopyTextureToTexture"
  :family command-buffer :ret :void :args ((cb :addr) (s :addr) (sv :addr) (sr :addr) (d :addr) (dv :addr) (dr :addr) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-int)
  (nvn-cmd-copy-texture-to-texture cb s sv sr d dv dr (wrap 32 flags)))
(defhook nvn-command-buffer-update-uniform-buffer "nvnCommandBufferUpdateUniformBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (buf :u64) (bsz :usize) (off :isize) (sz :usize) (data :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress nvn-size_t nvn-ptrdiff_t nvn-size_t nvn-const-void*)
  (nvn-cmd-update-uniform-buffer cb buf bsz (wrap 64 off) sz data))

;;; ---- sync and events ---------------------------------------------------------------------------------------

(defhook nvn-sync-initialize "nvnSyncInitialize"
  :family sync :ret :bool :args ((s :addr) (d :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnsync* nvn-nvndevice*)
  (nvn-sync-initialize s d))
(defhook nvn-sync-initialize-from-fenced-glsync "nvnSyncInitializeFromFencedGLSync"
  :family sync :ret :bool :args ((s :addr) (d :addr) (gl-sync :u32) (status :addr))
  (nvn-sync-initialize-from-fenced-glsync s d (wrap 32 gl-sync) status))
(defhook nvn-sync-create-glsync "nvnSyncCreateGLSync"
  :family sync :ret :i32 :args ((s :addr) (gl-sync :addr))
  (nvn-sync-create-glsync s gl-sync))
(defhook nvn-sync-finalize "nvnSyncFinalize"
  :family sync :ret :void :args ((s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnsync*)
  (nvn-sync-finalize s))
(defhook nvn-sync-wait "nvnSyncWait"
  :family sync :ret :i32 :args ((s :addr) (timeout :u64)) :nvn-ret nvn-nvnsyncwaitresult :nvn-args (nvn-const-nvnsync* nvn-uint64_t)
  (nvn-sync-wait s timeout))
(defhook nvn-sync-get-nv-rm-sync-nvx "nvnSyncGetNvRmSyncNVX"
  :family sync :ret :bool :args ((s :addr) (nvrm :addr))
  (nvn-sync-get-nv-rm-sync-nvx s nvrm))
(defhook nvn-sync-initialize-from-nv-rm-sync-nvx "nvnSyncInitializeFromNvRmSyncNVX"
  :family sync :ret :bool :args ((s :addr) (d :addr) (nvrm :addr))
  (nvn-sync-initialize-from-nv-rm-sync-nvx s d nvrm))
(defhook nvn-queue-fence-sync "nvnQueueFenceSync"
  :family queue :ret :void :args ((q :addr) (s :addr) (cond :i32) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueue* nvn-nvnsync* nvn-nvnsynccondition nvn-int)
  (nvn-queue-fence-sync q s (wrap 32 cond) (wrap 32 flags)))
(defhook nvn-queue-wait-sync "nvnQueueWaitSync"
  :family queue :ret :bool :args ((q :addr) (s :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnqueue* nvn-const-nvnsync*)
  (nvn-queue-wait-sync q s) 1)
(defhook nvn-command-buffer-fence-sync "nvnCommandBufferFenceSync"
  :family command-buffer :ret :void :args ((cb :addr) (s :addr) (cond :i32) (flags :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnsync* nvn-nvnsynccondition nvn-int)
  (nvn-cmd-fence-sync cb s (wrap 32 cond) (wrap 32 flags)))
(defhook nvn-command-buffer-wait-sync "nvnCommandBufferWaitSync"
  :family command-buffer :ret :void :args ((cb :addr) (s :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnsync*)
  (nvn-cmd-wait-sync cb s))

(defhook nvn-event-builder-set-defaults "nvnEventBuilderSetDefaults"
  :family event :ret :void :args ((b :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvneventbuilder*)
  (nvn-event-builder-set-defaults b))
(defhook nvn-event-builder-set-storage "nvnEventBuilderSetStorage"
  :family event :ret :void :args ((b :addr) (pool :addr) (off :isize)) :nvn-ret nvn-void :nvn-args (nvn-nvneventbuilder* nvn-const-nvnmemorypool* nvn-int64_t)
  (nvn-event-builder-set-storage b pool (wrap 64 off)))
(defhook nvn-event-initialize "nvnEventInitialize"
  :family event :ret :bool :args ((e :addr) (b :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnevent* nvn-const-nvneventbuilder*)
  (nvn-event-initialize e b))
(defhook nvn-event-finalize "nvnEventFinalize"
  :family event :ret :void :args ((e :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnevent*)
  (nvn-event-finalize e))
(defhook nvn-event-get-value "nvnEventGetValue"
  :family event :ret :u32 :args ((e :addr)) :nvn-ret nvn-uint32_t :nvn-args (nvn-const-nvnevent*)
  (nvn-event-get-value e))
(defhook nvn-event-signal "nvnEventSignal"
  :family event :ret :void :args ((e :addr) (mode :i32) (val :u32)) :nvn-ret nvn-void :nvn-args (nvn-nvnevent* nvn-nvneventsignalmode nvn-uint32_t)
  (nvn-event-signal e (wrap 32 mode) val))
(defhook nvn-command-buffer-signal-event "nvnCommandBufferSignalEvent"
  :family command-buffer :ret :void :args ((cb :addr) (e :addr) (mode :i32) (loc :i32) (flags :i32) (val :u32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnevent* nvn-nvneventsignalmode nvn-nvneventsignallocation nvn-int nvn-uint32_t)
  (nvn-cmd-signal-event cb e (wrap 32 mode) (wrap 32 loc) (wrap 32 flags) val))
(defhook nvn-command-buffer-wait-event "nvnCommandBufferWaitEvent"
  :family command-buffer :ret :void :args ((cb :addr) (e :addr) (mode :i32) (val :u32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnevent* nvn-nvneventwaitmode nvn-uint32_t)
  (nvn-cmd-wait-event cb e (wrap 32 mode) val))
