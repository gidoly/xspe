;;;; debug.lisp - the NVN calls for NVIDIA's debug tools: labels, markers, groups, checkpoints, the debugger.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c, nvn_cmd.c and nvn.hook ([SCARLETNX]).
;;;;
;;;; These calls name the work for NVIDIA's tools. The release driver
;;;; records nothing for them, and nothing reads them back, so each one has
;;;; no effect and gives the value that ScarletNX gives: a debug ID of 0
;;;; (only the debug layer numbers objects), no external debugger, true for
;;;; the checkpoint settings and the checkpoints, and a new debug domain ID
;;;; at each call, counting up from 0. The labels, markers and groups write
;;;; nothing into the command buffer. A game that looks one up gets a
;;;; function in place of 0.

(in-package :sys.nx.nvn)

(defun nvn-device-generate-debug-domain-id ()
  "a new debug domain ID, counting up from 0 at each call"
  (let ((id *nvn-debug-domain*))
    (declare (type (unsigned-byte 32) id))
    (setq *nvn-debug-domain* (wrap 32 (+ id 1)))
    id))

;;; ---- the device and the debugger ------------------------------------------------------------------------------

(defhook nvn-set-external-debugger-enabled-nvx "nvnSetExternalDebuggerEnabledNVX"
  :family device :ret :void :args ((enabled :bool)) :weak t
  0)
(defhook nvn-device-apply-deferred-finalizes "nvnDeviceApplyDeferredFinalizes"
  :family device :ret :void :args ((d :addr) (age :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvndevice* nvn-int) :weak t
  0)
(defhook nvn-device-generate-debug-domain-id "nvnDeviceGenerateDebugDomainId"
  :family device :ret :i32 :args ((d :addr) (name :addr)) :nvn-ret nvn-nvndebugdomainid :nvn-args (nvn-const-nvndevice* nvn-const-char*)
  (nvn-device-generate-debug-domain-id))
(defhook nvn-device-install-debug-callback "nvnDeviceInstallDebugCallback"
  :family device :ret :void :args ((d :addr) (fn :addr) (data :addr) (enable :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvndevice* nvn-const-pfnnvndebugcallbackproc nvn-void* nvn-nvnboolean) :weak t
  0)
(defhook nvn-device-is-external-debugger-attached "nvnDeviceIsExternalDebuggerAttached"
  :family device :ret :bool :args ((d :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvndevice*) :weak t
  0)
(defhook nvn-device-walk-debug-database "nvnDeviceWalkDebugDatabase"
  :family device :ret :void :args ((d :addr) (kind :i32) (fn :addr) (data :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvndevice* nvn-nvndebugobjecttype nvn-pfnnvnwalkdebugdatabasecallbackproc nvn-void*) :weak t
  0)
(defhook nvn-device-set-automatic-checkpoints-by-debug-group "nvnDeviceSetAutomaticCheckpointsByDebugGroup"
  :family device :ret :bool :args ((d :addr) (on :bool)) :weak t
  1)
(defhook nvn-device-set-automatic-checkpoints-enable "nvnDeviceSetAutomaticCheckpointsEnable"
  :family device :ret :bool :args ((d :addr) (on :bool)) :weak t
  1)
(defhook nvn-device-set-automatic-checkpoints-mask "nvnDeviceSetAutomaticCheckpointsMask"
  :family device :ret :bool :args ((d :addr) (mask :u32)) :weak t
  1)
(defhook nvn-device-set-automatic-checkpoints-sampling-interval "nvnDeviceSetAutomaticCheckpointsSamplingInterval"
  :family device :ret :bool :args ((d :addr) (interval :u32)) :weak t
  1)
(defhook nvn-device-set-checkpoint-call-stacks-enable "nvnDeviceSetCheckpointCallStacksEnable"
  :family device :ret :bool :args ((d :addr) (on :bool)) :weak t
  1)
(defhook nvn-device-set-checkpoint-max-call-stacks-depth "nvnDeviceSetCheckpointMaxCallStacksDepth"
  :family device :ret :bool :args ((d :addr) (depth :i32)) :weak t
  1)

;;; ---- the objects' labels and IDs ------------------------------------------------------------------------------

(defhook nvn-device-set-debug-label "nvnDeviceSetDebugLabel"
  :family debug :ret :void :args ((o :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvndevice* nvn-const-char*) :weak t
  0)
(defhook nvn-queue-set-debug-label "nvnQueueSetDebugLabel"
  :family debug :ret :void :args ((o :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnqueue* nvn-const-char*) :weak t
  0)
(defhook nvn-command-buffer-set-debug-label "nvnCommandBufferSetDebugLabel"
  :family debug :ret :void :args ((o :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-char*) :weak t
  0)
(defhook nvn-memory-pool-set-debug-label "nvnMemoryPoolSetDebugLabel"
  :family memory-pool :ret :void :args ((p :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnmemorypool* nvn-const-char*) :weak t
  0)
(defhook nvn-buffer-set-debug-label "nvnBufferSetDebugLabel"
  :family buffer :ret :void :args ((buf :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnbuffer* nvn-const-char*) :weak t
  0)
(defhook nvn-texture-set-debug-label "nvnTextureSetDebugLabel"
  :family texture :ret :void :args ((tex :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvntexture* nvn-const-char*) :weak t
  0)
(defhook nvn-sampler-set-debug-label "nvnSamplerSetDebugLabel"
  :family sampler :ret :void :args ((s :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnsampler* nvn-const-char*) :weak t
  0)
(defhook nvn-texture-pool-set-debug-label "nvnTexturePoolSetDebugLabel"
  :family debug :ret :void :args ((o :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturepool* nvn-const-char*) :weak t
  0)
(defhook nvn-sampler-pool-set-debug-label "nvnSamplerPoolSetDebugLabel"
  :family debug :ret :void :args ((o :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnsamplerpool* nvn-const-char*) :weak t
  0)
(defhook nvn-program-set-debug-label "nvnProgramSetDebugLabel"
  :family debug :ret :void :args ((o :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnprogram* nvn-const-char*) :weak t
  0)
(defhook nvn-sync-set-debug-label "nvnSyncSetDebugLabel"
  :family debug :ret :void :args ((o :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnsync* nvn-const-char*) :weak t
  0)
(defhook nvn-window-set-debug-label "nvnWindowSetDebugLabel"
  :family debug :ret :void :args ((o :addr) (label :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvnwindow* nvn-const-char*) :weak t
  0)
(defhook nvn-buffer-get-debug-id "nvnBufferGetDebugID"
  :family buffer :ret :u64 :args ((buf :addr)) :nvn-ret nvn-uint64_t :nvn-args (nvn-const-nvnbuffer*) :weak t
  0)
(defhook nvn-texture-get-debug-id "nvnTextureGetDebugID"
  :family texture :ret :u64 :args ((tex :addr)) :nvn-ret nvn-uint64_t :nvn-args (nvn-const-nvntexture*) :weak t
  0)
(defhook nvn-sampler-get-debug-id "nvnSamplerGetDebugID"
  :family sampler :ret :u64 :args ((s :addr)) :nvn-ret nvn-uint64_t :nvn-args (nvn-const-nvnsampler*) :weak t
  0)

;;; ---- the command buffer's markers, groups and checkpoints -----------------------------------------------------

(defhook nvn-command-buffer-insert-debug-marker "nvnCommandBufferInsertDebugMarker"
  :family command-buffer :ret :void :args ((cb :addr) (text :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-char*) :weak t
  0)
(defhook nvn-command-buffer-insert-debug-marker-dynamic "nvnCommandBufferInsertDebugMarkerCompute"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32) (text :addr)) :weak t
  0)

(defhook nvn-command-buffer-insert-debug-marker-dynamic "nvnCommandBufferInsertDebugMarkerDynamic"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32) (text :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-uint32_t nvn-const-char*) :weak t)

(defhook nvn-command-buffer-insert-debug-marker-dynamic "nvnCommandBufferInsertDebugMarkerGraphics"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32) (text :addr)) :weak t)
(defhook nvn-command-buffer-insert-debug-marker-static "nvnCommandBufferInsertDebugMarkerStatic"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32) (text :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-uint32_t nvn-const-char*) :weak t
  0)
(defhook nvn-command-buffer-push-debug-group "nvnCommandBufferPushDebugGroup"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32) (text :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-uint32_t nvn-const-char*) :weak t
  0)

(defhook nvn-command-buffer-push-debug-group "nvnCommandBufferPushDebugGroupCompute"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32) (text :addr)) :weak t)

(defhook nvn-command-buffer-push-debug-group "nvnCommandBufferPushDebugGroupGraphics"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32) (text :addr)) :weak t)
(defhook nvn-command-buffer-push-debug-group-dynamic "nvnCommandBufferPushDebugGroupDynamic"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32) (text :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-uint32_t nvn-const-char*) :weak t
  0)
(defhook nvn-command-buffer-push-debug-group-static "nvnCommandBufferPushDebugGroupStatic"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32) (text :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-uint32_t nvn-const-char*) :weak t
  0)
(defhook nvn-command-buffer-pop-debug-group "nvnCommandBufferPopDebugGroup"
  :family command-buffer :ret :void :args ((cb :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer*) :weak t
  0)
(defhook nvn-command-buffer-pop-debug-group-id "nvnCommandBufferPopDebugGroupCompute"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32)) :weak t
  0)

(defhook nvn-command-buffer-pop-debug-group-id "nvnCommandBufferPopDebugGroupGraphics"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32)) :weak t)

(defhook nvn-command-buffer-pop-debug-group-id "nvnCommandBufferPopDebugGroupId"
  :family command-buffer :ret :void :args ((cb :addr) (domain :u32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-uint32_t) :weak t)
(defhook nvn-command-buffer-insert-checkpoint-dynamic "nvnCommandBufferInsertCheckpointDynamic"
  :family command-buffer :ret :bool :args ((cb :addr) (label :addr)) :weak t
  1)
(defhook nvn-command-buffer-insert-checkpoint-static "nvnCommandBufferInsertCheckpointStatic"
  :family command-buffer :ret :bool :args ((cb :addr) (label :addr)) :weak t
  1)
