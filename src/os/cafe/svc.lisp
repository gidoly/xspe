;;;; svc.lisp - Cafe OS's calls (coreinit, gx2, vpad, proc_ui), each declared once [WUT].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (defsvc-decl ID lisp-name "symbol" :aliases ("symbol" ...) :ret type :args ((name type) ...))
;;;;
;;;; A program imports a call by its symbol (or an alias). The number is this description's, not Cafe OS's: the
;;;; place of the call's thunk. Types are src/core/hook.lisp's, and the ABI is :ppc32-eabi. :variadic and :outcomes
;;;; are DEFHOOK's.

(in-package :os.cafe)

(os:define-svc-table)

;; Core OS, clock, reporting, default heap, OSScreen, GX2, VPAD, ProcUI (IDs 0..30 preserved)
(defsvc-decl  0 exit "_Exit" :aliases ("exit") :ret :void :args ((code :u32)) :outcomes (:ended))
(defsvc-decl  1 os-get-core-id "OSGetCoreId" :ret :u32 :args ())
(defsvc-decl  2 os-get-core-count "OSGetCoreCount" :ret :u32 :args ())
(defsvc-decl  3 os-get-time "OSGetTime" :aliases ("OSGetSystemTime") :ret :u64 :args ())
(defsvc-decl  4 os-get-tick "OSGetTick" :aliases ("OSGetSystemTick") :ret :u32 :args ())
(defsvc-decl  5 os-report "OSReport" :aliases ("COSWarn" "OSVReport") :ret :u32 :args ((fmt :addr)) :variadic 1)
(defsvc-decl  6 os-alloc "OSAllocFromSystem" :aliases ("MEMAllocFromDefaultHeapEx")
  :ret :addr :args ((size :u32) (align :u32)))
(defsvc-decl  7 os-screen-init "OSScreenInit" :ret :u32 :args ())
(defsvc-decl  8 os-screen-get-buf-size "OSScreenGetBufferSizeEx" :ret :u32 :args ((disp :u32)))
(defsvc-decl  9 os-screen-set-buf "OSScreenSetBufferEx" :ret :u32 :args ((disp :u32) (addr :addr)))
(defsvc-decl 10 os-screen-enable "OSScreenEnableEx" :ret :u32 :args ((disp :u32) (enable :u32)))
(defsvc-decl 11 os-screen-clear "OSScreenClearBufferEx" :ret :u32 :args ((disp :u32) (colour :u32)))
(defsvc-decl 12 os-screen-put-pixel "OSScreenPutPixelEx"
  :ret :u32 :args ((disp :u32) (x :u32) (y :u32) (colour :u32)))
(defsvc-decl 13 os-screen-flip "OSScreenFlipBuffersEx" :ret :u32 :args ((disp :u32)))
(defsvc-decl 14 gx2-init "GX2Init" :ret :u32 :args ())
(defsvc-decl 15 gx2-shutdown "GX2Shutdown" :ret :u32 :args ())
(defsvc-decl 16 gx2-set-tv-buf "GX2SetTVBuffer" :ret :u32 :args ((addr :addr) (size :u32) (mode :u32) (fmt :u32)))
(defsvc-decl 17 gx2-set-drc-buf "GX2SetDRCBuffer" :ret :u32 :args ((addr :addr)))
(defsvc-decl 18 gx2-set-tv-enable "GX2SetTVEnable" :ret :u32 :args ((enable :u32)))
(defsvc-decl 19 gx2-set-drc-enable "GX2SetDRCEnable" :ret :u32 :args ((enable :u32)))
(defsvc-decl 20 gx2-copy-color "GX2CopyColorBufferToScanBuffer" :ret :u32 :args ((cbuf :addr) (target :u32)))
(defsvc-decl 21 gx2-swap "GX2SwapScanBuffers" :ret :u32 :args ())
(defsvc-decl 22 gx2-flush "GX2Flush" :ret :u32 :args ())
(defsvc-decl 23 gx2-wait-vsync "GX2WaitForVsync" :ret :u32 :args ())
(defsvc-decl 24 gx2-get-swap-status "GX2GetSwapStatus"
  :ret :u32 :args ((swap-ptr :addr) (flip-ptr :addr) (time-ptr :addr) (vbl-ptr :addr)))
(defsvc-decl 25 vpad-init "VPADInit" :ret :u32 :args ())
(defsvc-decl 26 vpad-read "VPADRead" :ret :u32 :args ((chan :u32) (buf :addr) (count :u32) (err-ptr :addr)))
(defsvc-decl 27 procui-init "ProcUIInit" :ret :u32 :args ())
(defsvc-decl 28 procui-process "ProcUIProcessMessages" :ret :u32 :args ())
(defsvc-decl 29 procui-shutdown "ProcUIShutdown" :ret :u32 :args ())
(defsvc-decl 30 os-free "OSFreeToSystem" :aliases ("MEMFreeToDefaultHeap") :ret :u32 :args ((ptr :addr)))

;; coreinit memory, cache, system info, heaps, allocators, threads, sync and GHS CRT [WUT]
(defsvc-decl 32 mem-alloc-default "MEMAllocFromDefaultHeap" :ret :addr :args ((size :u32)))
(defsvc-decl 33 os-block-move "OSBlockMove" :aliases ("memcpy" "memmove")
  :ret :addr :args ((dst :addr) (src :addr) (size :u32)))
(defsvc-decl 34 os-block-set "OSBlockSet" :aliases ("memset")
  :ret :addr :args ((dst :addr) (val :u32) (size :u32)))
(defsvc-decl 35 dc-zero-range "DCZeroRange" :ret :void :args ((addr :addr) (size :u32)))
(defsvc-decl 36 dc-noop "DCFlushRange"
  :aliases ("DCFlushRangeNoSync" "DCInvalidateRange" "OSMemoryBarrier" "OSCoherencyBarrier" "OSConsoleWrite")
  :ret :void :args ((addr :addr) (size :u32)))
(defsvc-decl 37 os-get-mem-bound "OSGetMemBound"
  :ret :u32 :args ((kind :u32) (out-addr :addr) (out-size :addr)))
(defsvc-decl 38 os-get-system-info "OSGetSystemInfo" :ret :addr :args ())
(defsvc-decl 39 os-is-addr-valid "OSIsAddressValid" :aliases ("OSIsAddressRangeDCValid")
  :ret :u32 :args ((addr :addr)))
(defsvc-decl 40 os-is-debugger "OSIsDebuggerPresent"
  :aliases ("OSIsDebuggerInitialized" "OSGetShutdownReason") :ret :u32 :args ())
(defsvc-decl 41 os-get-stack-ptr "OSGetStackPointer" :ret :addr :args ())
(defsvc-decl 42 os-fatal "OSFatal" :aliases ("OSPanic") :ret :void :args ((msg :addr)) :outcomes (:ended))
(defsvc-decl 43 os-get-current-thread "OSGetCurrentThread" :ret :addr :args ())
(defsvc-decl 44 os-get-thread-spec "OSGetThreadSpecific" :ret :u32 :args ((id :u32)))
(defsvc-decl 45 os-set-thread-spec "OSSetThreadSpecific" :ret :void :args ((id :u32) (val :u32)))
(defsvc-decl 46 os-get-thread-prio "OSGetThreadPriority" :ret :u32 :args ((thread :addr)))
(defsvc-decl 47 os-set-thread-prio "OSSetThreadPriority" :ret :u32 :args ((thread :addr) (prio :u32)))
(defsvc-decl 48 os-get-thread-aff "OSGetThreadAffinity" :ret :u32 :args ((thread :addr)))
(defsvc-decl 49 os-set-thread-aff "OSSetThreadAffinity" :ret :u32 :args ((thread :addr) (mask :u32)))
(defsvc-decl 50 os-set-thread-name "OSSetThreadName" :ret :void :args ((thread :addr) (name :addr)))
(defsvc-decl 51 os-yield-thread "OSYieldThread" :ret :void :args ())
(defsvc-decl 52 os-sleep-ticks "OSSleepTicks" :ret :void :args ((ticks :u64)))
(defsvc-decl 53 os-init-thread-queue "OSInitThreadQueue" :ret :void :args ((queue :addr)))
(defsvc-decl 54 os-init-mutex "OSInitMutex" :ret :void :args ((mtx :addr)))
(defsvc-decl 55 os-lock-mutex "OSLockMutex" :aliases ("OSFastMutex_Lock") :ret :void :args ((mtx :addr)))
(defsvc-decl 56 os-trylock-mutex "OSTryLockMutex" :aliases ("OSFastMutex_TryLock") :ret :u32 :args ((mtx :addr)))
(defsvc-decl 57 os-unlock-mutex "OSUnlockMutex" :aliases ("OSFastMutex_Unlock") :ret :void :args ((mtx :addr)))
(defsvc-decl 58 os-init-event "OSInitEvent" :ret :void :args ((ev :addr) (val :u32) (mode :u32)))
(defsvc-decl 59 os-signal-event "OSSignalEvent" :ret :void :args ((ev :addr)))
(defsvc-decl 60 os-reset-event "OSResetEvent" :ret :void :args ((ev :addr)))
(defsvc-decl 61 os-wait-event "OSWaitEvent" :ret :u32 :args ((ev :addr)))
(defsvc-decl 62 os-init-sema "OSInitSemaphore" :ret :void :args ((sem :addr) (count :u32)))
(defsvc-decl 63 os-signal-sema "OSSignalSemaphore" :ret :u32 :args ((sem :addr)))
(defsvc-decl 64 os-wait-sema "OSWaitSemaphore" :ret :u32 :args ((sem :addr)))
(defsvc-decl 65 os-get-sema-count "OSGetSemaphoreCount" :ret :u32 :args ((sem :addr)))
(defsvc-decl 66 os-init-msgq "OSInitMessageQueue"
  :ret :void :args ((mq :addr) (msgs :addr) (count :u32)))
(defsvc-decl 67 os-send-msg "OSSendMessage"
  :ret :u32 :args ((mq :addr) (msg :addr) (flags :u32)))
(defsvc-decl 68 os-recv-msg "OSReceiveMessage"
  :ret :u32 :args ((mq :addr) (msg :addr) (flags :u32)))
(defsvc-decl 69 os-peek-msg "OSPeekMessage" :ret :u32 :args ((mq :addr) (msg :addr)))
(defsvc-decl 70 mem-get-base-heap "MEMGetBaseHeapHandle" :ret :addr :args ((arena :u32)))
(defsvc-decl 71 mem-set-base-heap "MEMSetBaseHeapHandle" :ret :addr :args ((arena :u32) (heap :addr)))
(defsvc-decl 72 mem-create-exp-heap "MEMCreateExpHeapEx"
  :ret :addr :args ((addr :addr) (size :u32) (flags :u32)))
(defsvc-decl 73 mem-destroy-exp-heap "MEMDestroyExpHeap" :ret :addr :args ((heap :addr)))
(defsvc-decl 74 mem-alloc-exp-heap "MEMAllocFromExpHeapEx"
  :ret :addr :args ((heap :addr) (size :u32) (align :u32)))
(defsvc-decl 75 mem-free-exp-heap "MEMFreeToExpHeap" :ret :void :args ((heap :addr) (ptr :addr)))
(defsvc-decl 76 mem-exp-allocatable "MEMGetAllocatableSizeForExpHeapEx"
  :ret :u32 :args ((heap :addr) (align :u32)))
(defsvc-decl 77 mem-exp-total-free "MEMGetTotalFreeSizeForExpHeap" :ret :u32 :args ((heap :addr)))
(defsvc-decl 78 mem-create-frm-heap "MEMCreateFrmHeapEx"
  :ret :addr :args ((addr :addr) (size :u32) (flags :u32)))
(defsvc-decl 79 mem-destroy-frm-heap "MEMDestroyFrmHeap" :ret :addr :args ((heap :addr)))
(defsvc-decl 80 mem-alloc-frm-heap "MEMAllocFromFrmHeapEx"
  :ret :addr :args ((heap :addr) (size :u32) (align :u32)))
(defsvc-decl 81 mem-free-frm-heap "MEMFreeToFrmHeap" :ret :void :args ((heap :addr) (mode :u32)))
(defsvc-decl 82 mem-frm-allocatable "MEMGetAllocatableSizeForFrmHeapEx"
  :ret :u32 :args ((heap :addr) (align :u32)))
(defsvc-decl 83 mem-init-alloc-exp "MEMInitAllocatorForExpHeap"
  :ret :void :args ((alloc :addr) (heap :addr) (align :u32)))
(defsvc-decl 84 mem-init-alloc-frm "MEMInitAllocatorForFrmHeap"
  :ret :void :args ((alloc :addr) (heap :addr) (align :u32)))
(defsvc-decl 85 mem-alloc-from-allocator "MEMAllocFromAllocator"
  :ret :addr :args ((alloc :addr) (size :u32)))
(defsvc-decl 86 mem-free-to-allocator "MEMFreeToAllocator"
  :ret :void :args ((alloc :addr) (ptr :addr)))
(defsvc-decl 87 tls-get-addr "__tls_get_addr" :ret :addr :args ((ti :addr)))
(defsvc-decl 88 ghs-noop "__ghsLock"
  :aliases ("__ghsUnlock" "__ghs_mtx_init" "__ghs_mtx_dst" "__ghs_mtx_lock" "__ghs_mtx_unlock"
            "__ghs_flock_file" "__ghs_funlock_file" "__ghs_flock_ptr" "__gh_set_errno")
  :ret :u32 :args ((arg :u32)))

;; Overlay arena, GX2 display/context/event and FS/SAVE client lifecycle [WUT]
(defsvc-decl 89 os-overlay-enabled-p "OSIsEnabledOverlayArena" :ret :u32 :args ())
(defsvc-decl 90 os-enable-overlay "OSEnableOverlayArena"
  :ret :void :args ((unk :u32) (out-addr :addr) (out-size :addr)))
(defsvc-decl 91 os-disable-overlay "OSDisableOverlayArena" :ret :void :args ())
(defsvc-decl 92 os-get-overlay-range "OSGetOverlayArenaRange"
  :ret :void :args ((out-addr :addr) (out-size :addr)))
(defsvc-decl 93 gx2-setup-ctx "GX2SetupContextStateEx" :ret :void :args ((state :addr) (unk :u32)))
(defsvc-decl 94 gx2-set-ctx "GX2SetContextState" :ret :void :args ((state :addr)))
(defsvc-decl 95 gx2-set-default-state "GX2SetDefaultState" :ret :void :args ())
(defsvc-decl 96 gx2-calc-tv-size "GX2CalcTVSize"
  :ret :void :args ((mode :u32) (fmt :u32) (buf-mode :u32) (out-size :addr) (out-unk :addr)))
(defsvc-decl 97 gx2-calc-drc-size "GX2CalcDRCSize"
  :ret :void :args ((mode :u32) (fmt :u32) (buf-mode :u32) (out-size :addr) (out-unk :addr)))
(defsvc-decl 98 gx2-set-tv-scale "GX2SetTVScale" :ret :void :args ((x :u32) (y :u32)))
(defsvc-decl 99 gx2-set-drc-scale "GX2SetDRCScale" :ret :void :args ((x :u32) (y :u32)))
(defsvc-decl 100 gx2-set-swap-interval "GX2SetSwapInterval" :ret :void :args ((interval :u32)))
(defsvc-decl 101 gx2-get-swap-interval "GX2GetSwapInterval" :ret :u32 :args ())
(defsvc-decl 102 gx2-get-tv-scan-mode "GX2GetSystemTVScanMode" :ret :u32 :args ())
(defsvc-decl 103 gx2-get-drc-mode "GX2GetSystemDRCMode" :aliases ("GX2GetSystemDRCScanMode") :ret :u32 :args ())
(defsvc-decl 104 gx2-set-event-cb "GX2SetEventCallback"
  :ret :void :args ((ev-type :u32) (func :addr) (user-data :addr)))
(defsvc-decl 105 gx2-get-event-cb "GX2GetEventCallback"
  :ret :void :args ((ev-type :u32) (func-out :addr) (ud-out :addr)))
(defsvc-decl 106 fs-init "FSInit" :ret :void :args ())
(defsvc-decl 107 fs-shutdown "FSShutdown" :ret :void :args ())
(defsvc-decl 108 fs-add-client "FSAddClient" :ret :u32 :args ((client :addr) (err-mask :u32)))
(defsvc-decl 109 fs-del-client "FSDelClient" :ret :u32 :args ((client :addr) (err-mask :u32)))
(defsvc-decl 110 fs-init-cmd-block "FSInitCmdBlock" :ret :void :args ((block :addr)))
(defsvc-decl 111 fs-set-cmd-prio "FSSetCmdPriority" :ret :u32 :args ((block :addr) (prio :u32)))
(defsvc-decl 112 fs-set-state-cb "FSSetStateChangeNotification" :ret :void :args ((client :addr) (info :addr)))
(defsvc-decl 113 fs-get-vol-state "FSGetVolumeState" :ret :u32 :args ((client :addr)))
(defsvc-decl 114 fs-get-last-err "FSGetLastError" :aliases ("FSGetLastErrorCodeForViewer")
  :ret :u32 :args ((client :addr)))
(defsvc-decl 115 fs-get-cwd "FSGetCwd"
  :ret :u32 :args ((client :addr) (block :addr) (buf :addr) (max-len :u32) (err-mask :u32)))
(defsvc-decl 116 save-init "SAVEInit" :ret :u32 :args ())
(defsvc-decl 117 save-shutdown "SAVEShutdown" :ret :void :args ())
(defsvc-decl 118 save-init-dir "SAVEInitSaveDir"
  :aliases ("SAVEInitCommonSaveDir" "SAVEInitAccountSaveDir" "SAVEUpdateSaveDir")
  :ret :u32 :args ((slot :u32)))

;; Cafe OS guest thread lifecycle on src/core/sched [WUT]
(defsvc-decl 119 os-create-thread "OSCreateThread"
  :ret :u32 :args ((thread :addr) (entry :addr) (argc :u32) (argv :addr)
                   (stack :addr) (stack-size :u32) (prio :u32) (attr :u32)))
(defsvc-decl 120 os-resume-thread "OSResumeThread" :ret :u32 :args ((thread :addr)))
(defsvc-decl 121 os-suspend-thread "OSSuspendThread" :ret :u32 :args ((thread :addr)))
(defsvc-decl 122 os-join-thread "OSJoinThread" :ret :u32 :args ((thread :addr) (res-ptr :addr)))
(defsvc-decl 123 os-detach-thread "OSDetachThread" :ret :void :args ((thread :addr)))
(defsvc-decl 124 os-cancel-thread "OSCancelThread" :ret :void :args ((thread :addr)))
(defsvc-decl 125 os-exit-thread "OSExitThread" :ret :void :args ((code :u32)))
(defsvc-decl 126 os-run-thread "OSRunThread"
  :ret :u32 :args ((thread :addr) (entry :addr) (argc :u32) (argv :addr)))
(defsvc-decl 127 os-is-thread-terminated "OSIsThreadTerminated" :ret :u32 :args ((thread :addr)))
(defsvc-decl 128 os-is-thread-suspended "OSIsThreadSuspended" :ret :u32 :args ((thread :addr)))
(defsvc-decl 129 os-check-active-threads "OSCheckActiveThreads" :ret :u32 :args ())
(defsvc-decl 130 os-init-mutex-ex "OSInitMutexEx" :aliases ("OSFastMutex_Init")
  :ret :void :args ((mtx :addr) (name :addr)))
(defsvc-decl 131 os-init-cond "OSInitCond" :ret :void :args ((cond-var :addr)))
(defsvc-decl 132 os-init-cond-ex "OSInitCondEx" :aliases ("OSFastCond_Init")
  :ret :void :args ((cond-var :addr) (name :addr)))
(defsvc-decl 133 os-wait-cond "OSWaitCond" :aliases ("OSFastCond_Wait")
  :ret :void :args ((cond-var :addr) (mtx :addr)))
(defsvc-decl 134 os-signal-cond "OSSignalCond" :aliases ("OSFastCond_Signal")
  :ret :void :args ((cond-var :addr)))

;; Cafe OS host filesystem (/vol/content) [WUT]
(defsvc-decl 135 fs-open-file "FSOpenFile"
  :ret :u32 :args ((client :addr) (block :addr) (path :addr) (mode :addr) (out-handle :addr) (err-mask :u32)))
(defsvc-decl 136 fs-close-file "FSCloseFile"
  :ret :u32 :args ((client :addr) (block :addr) (handle :u32) (err-mask :u32)))
(defsvc-decl 137 fs-get-stat "FSGetStat"
  :ret :u32 :args ((client :addr) (block :addr) (path :addr) (stat :addr) (err-mask :u32)))
(defsvc-decl 138 fs-get-stat-file "FSGetStatFile"
  :ret :u32 :args ((client :addr) (block :addr) (handle :u32) (stat :addr) (err-mask :u32)))
(defsvc-decl 139 fs-read-file "FSReadFile"
  :ret :u32 :args ((client :addr) (block :addr) (buf :addr) (size :u32) (count :u32)
                   (handle :u32) (unk1 :u32) (err-mask :u32)))
(defsvc-decl 140 fs-read-file-pos "FSReadFileWithPos"
  :ret :u32 :args ((client :addr) (block :addr) (buf :addr) (size :u32) (count :u32)
                   (pos :u32) (handle :u32) (unk1 :u32) (err-mask :u32)))
(defsvc-decl 141 fs-get-pos-file "FSGetPosFile"
  :ret :u32 :args ((client :addr) (block :addr) (handle :u32) (out-pos :addr) (err-mask :u32)))
(defsvc-decl 142 fs-set-pos-file "FSSetPosFile"
  :ret :u32 :args ((client :addr) (block :addr) (handle :u32) (pos :u32) (err-mask :u32)))
(defsvc-decl 143 fs-change-dir "FSChangeDir"
  :ret :u32 :args ((client :addr) (block :addr) (path :addr) (err-mask :u32)))

;; System settings (MCP, UC), KPAD/VPAD, ProcUI and GX2 timing/fence [WUT]
(defsvc-decl 144 mcp-open "MCP_Open" :ret :u32 :args ())
(defsvc-decl 145 mcp-close "MCP_Close" :ret :u32 :args ((handle :u32)))
(defsvc-decl 146 mcp-get-sysprod "MCP_GetSysProdSettings"
  :ret :u32 :args ((handle :u32) (out :addr)))
(defsvc-decl 147 uc-open "UCOpen" :ret :u32 :args ())
(defsvc-decl 148 uc-close "UCClose" :ret :u32 :args ((handle :u32)))
(defsvc-decl 149 uc-read-sysconfig "UCReadSysConfig"
  :ret :u32 :args ((handle :u32) (count :u32) (settings :addr)))
(defsvc-decl 150 kpad-init-ex "KPADInitEx" :aliases ("KPADInit")
  :ret :void :args ((buf :addr) (count :u32)))
(defsvc-decl 151 kpad-get-mpls-size "KPADGetMplsWorkSize" :ret :u32 :args ())
(defsvc-decl 152 kpad-set-mpls-work "KPADSetMplsWorkarea" :ret :void :args ((buf :addr)))
(defsvc-decl 153 kpad-read-ex "KPADReadEx" :aliases ("KPADRead")
  :ret :u32 :args ((chan :u32) (data :addr) (count :u32) (err-out :addr)))
(defsvc-decl 154 vpad-get-tp-cal "VPADGetTPCalibratedPoint"
  :ret :void :args ((chan :u32) (cal-out :addr) (uncal-in :addr)))
(defsvc-decl 155 procui-reg-cb "ProcUIRegisterCallback" :aliases ("ProcUIRegisterCallbackCore")
  :ret :void :args ((cb-type :u32) (cb :addr) (param :addr) (prio :u32)))
(defsvc-decl 156 os-enable-home-menu "OSEnableHomeButtonMenu" :ret :u32 :args ((enable :u32)))
(defsvc-decl 157 os-is-home-menu "OSIsHomeButtonMenuEnabled" :ret :u32 :args ())
(defsvc-decl 158 gx2-draw-done "GX2DrawDone" :ret :u32 :args ())
(defsvc-decl 159 gx2-sample-gpu-cycle "GX2SampleTopGPUCycle" :aliases ("GX2SampleBottomGPUCycle")
  :ret :void :args ((out-ptr :addr)))
(defsvc-decl 160 gx2-gpu-to-cpu-time "GX2GPUTimeToCPUTime" :ret :u64 :args ((gpu-time :u64)))
(defsvc-decl 161 gx2-set-gpu-fence "GX2SetGPUFence"
  :ret :void :args ((mem :addr) (mask :u32) (op :u32) (val :u32)))

;; GX2 surfaces, samplers, textures, fetch shaders, GS ring buffers and display lists [WUT]
(defsvc-decl 162 gx2-calc-gs-in-ring "GX2CalcGeometryShaderInputRingBufferSize"
  :ret :u32 :args ((item-size :u32)))
(defsvc-decl 163 gx2-calc-gs-out-ring "GX2CalcGeometryShaderOutputRingBufferSize"
  :ret :u32 :args ((item-size :u32)))
(defsvc-decl 164 gx2-get-ctx-dl "GX2GetContextStateDisplayList"
  :ret :void :args ((state :addr) (out-dl :addr) (out-size :addr)))
(defsvc-decl 165 gx2-calc-surface "GX2CalcSurfaceSizeAndAlignment"
  :ret :void :args ((surf :addr)))
(defsvc-decl 166 gx2-init-sampler "GX2InitSampler"
  :ret :void :args ((sampler :addr) (clamp :u32) (filter :u32)))
(defsvc-decl 167 gx2-init-tex-regs "GX2InitTextureRegs"
  :ret :void :args ((tex :addr)))
(defsvc-decl 168 gx2-init-sampler-clamp "GX2InitSamplerClamping"
  :ret :void :args ((sampler :addr) (cx :u32) (cy :u32) (cz :u32)))
(defsvc-decl 169 gx2-init-sampler-xy "GX2InitSamplerXYFilter"
  :ret :void :args ((sampler :addr) (mag :u32) (min :u32) (aniso :u32)))
(defsvc-decl 170 gx2-init-sampler-zm "GX2InitSamplerZMFilter"
  :ret :void :args ((sampler :addr) (zf :u32) (mipf :u32)))
(defsvc-decl 171 gx2-init-sampler-lod "GX2InitSamplerLOD"
  :ret :void :args ((sampler :addr)))
(defsvc-decl 172 gx2-init-sampler-depth-cmp "GX2InitSamplerDepthCompare"
  :ret :void :args ((sampler :addr) (cmp :u32)))
(defsvc-decl 173 gx2-init-sampler-border "GX2InitSamplerBorderType"
  :ret :void :args ((sampler :addr) (border :u32)))
(defsvc-decl 174 gx2-copy-surface "GX2CopySurface"
  :ret :void :args ((src :addr) (src-lvl :u32) (src-slice :u32)
                    (dst :addr) (dst-lvl :u32) (dst-slice :u32)))
(defsvc-decl 175 gx2-calc-fetch-size "GX2CalcFetchShaderSizeEx"
  :aliases ("GX2CalcFetchShaderSize")
  :ret :u32 :args ((attribs :u32) (type :u32) (tess :u32)))
(defsvc-decl 176 gx2-init-fetch-shader "GX2InitFetchShaderEx"
  :aliases ("GX2InitFetchShader")
  :ret :void :args ((fs :addr) (buf :addr) (attrib-count :u32) (attribs :addr) (type :u32) (tess :u32)))
(defsvc-decl 177 gx2-init-db-hiz "GX2InitDepthBufferHiZEnable"
  :ret :void :args ((db :addr) (enable :u32)))
(defsvc-decl 178 gx2-begin-dl "GX2BeginDisplayListEx"
  :aliases ("GX2BeginDisplayList")
  :ret :void :args ((buf :addr) (bytes :u32) (prof :u32)))
(defsvc-decl 179 gx2-set-poly-ctl-reg "GX2SetPolygonControlReg"
  :ret :void :args ((reg :addr)))
(defsvc-decl 180 gx2-get-cur-dl "GX2GetCurrentDisplayList"
  :ret :u32 :args ((out-dl :addr) (out-size :addr)))
(defsvc-decl 181 gx2-end-dl "GX2EndDisplayList"
  :ret :u32 :args ((buf :addr)))
(defsvc-decl 182 gx2-dl-status "GX2GetDisplayListWriteStatus"
  :ret :u32 :args ())
(defsvc-decl 183 gx2-call-dl "GX2CallDisplayList"
  :aliases ("GX2DirectCallDisplayList")
  :ret :void :args ((buf :addr) (bytes :u32)))
(defsvc-decl 184 gx2-copy-dl "GX2CopyDisplayList"
  :ret :void :args ((buf :addr) (bytes :u32)))
(defsvc-decl 185 gx2-calc-hiz-info "GX2CalcDepthBufferHiZInfo"
  :ret :void :args ((db :addr) (out-size :addr) (out-align :addr)))
(defsvc-decl 186 gx2-calc-aux-info "GX2CalcColorBufferAuxInfo"
  :ret :void :args ((cb :addr) (out-size :addr) (out-align :addr)))
(defsvc-decl 187 gx2-get-surf-swizzle "GX2GetSurfaceSwizzle"
  :ret :u32 :args ((surf :addr)))
(defsvc-decl 188 gx2-set-surf-swizzle "GX2SetSurfaceSwizzle"
  :ret :void :args ((surf :addr) (swizzle :u32)))
(defsvc-decl 189 gx2-init-cb-regs "GX2InitColorBufferRegs"
  :ret :void :args ((cb :addr)))
(defsvc-decl 190 gx2-init-db-regs "GX2InitDepthBufferRegs"
  :ret :void :args ((db :addr)))

;; GX2 shader resource queries, pipeline bindings and draws [WUT]
(defsvc-decl 191 gx2-get-shader-gprs "GX2GetVertexShaderGPRs"
  :aliases ("GX2GetPixelShaderGPRs" "GX2GetGeometryShaderGPRs")
  :ret :u32 :args ((shader :addr)))
(defsvc-decl 192 gx2-get-shader-stack "GX2GetVertexShaderStackEntries"
  :aliases ("GX2GetPixelShaderStackEntries" "GX2GetGeometryShaderStackEntries")
  :ret :u32 :args ((shader :addr)))
(defsvc-decl 193 gx2-set-vs "GX2SetVertexShader" :ret :void :args ((shader :addr)))
(defsvc-decl 194 gx2-set-ps "GX2SetPixelShader" :ret :void :args ((shader :addr)))
(defsvc-decl 195 gx2-set-gs "GX2SetGeometryShader" :ret :void :args ((shader :addr)))
(defsvc-decl 196 gx2-set-fs "GX2SetFetchShader" :ret :void :args ((shader :addr)))
(defsvc-decl 197 gx2-set-gs-in-ring "GX2SetGeometryShaderInputRingBuffer"
  :ret :void :args ((buf :addr) (size :u32)))
(defsvc-decl 198 gx2-set-gs-out-ring "GX2SetGeometryShaderOutputRingBuffer"
  :ret :void :args ((buf :addr) (size :u32)))
(defsvc-decl 199 gx2-set-verify-level "GX2SetVerifyLevel" :ret :void :args ((level :u32)))
(defsvc-decl 200 gx2-set-vs-ubo "GX2SetVertexUniformBlock"
  :aliases ("GX2SetGeometryUniformBlock")
  :ret :void :args ((loc :u32) (size :u32) (ptr :addr)))
(defsvc-decl 201 gx2-set-ps-ubo "GX2SetPixelUniformBlock"
  :ret :void :args ((loc :u32) (size :u32) (ptr :addr)))
(defsvc-decl 202 gx2-set-attrib-buf "GX2SetAttribBuffer"
  :ret :void :args ((index :u32) (size :u32) (stride :u32) (buf :addr)))
(defsvc-decl 203 gx2-set-ps-tex "GX2SetPixelTexture"
  :ret :void :args ((tex :addr) (unit :u32)))
(defsvc-decl 204 gx2-set-ps-smp "GX2SetPixelSampler"
  :ret :void :args ((smp :addr) (unit :u32)))
(defsvc-decl 205 gx2-draw-ex "GX2DrawEx" :aliases ("GX2DrawEx2")
  :ret :void :args ((mode :u32) (count :u32) (offset :u32) (instances :u32)))
(defsvc-decl 206 gx2-draw-indexed-ex "GX2DrawIndexedEx"
  :aliases ("GX2DrawIndexedEx2" "GX2DrawIndexedImmediateEx")
  :ret :void :args ((mode :u32) (count :u32) (idx-type :u32) (indices :addr) (offset :u32) (instances :u32)))

;; Coreinit OSRendezvous and OSAlarm [WUT]
(defsvc-decl 207 os-init-rendezvous "OSInitRendezvous" :ret :void :args ((rendez :addr)))
(defsvc-decl 208 os-wait-rendezvous "OSWaitRendezvous"
  :ret :u32 :args ((rendez :addr) (mask :u32)))
(defsvc-decl 209 os-create-alarm "OSCreateAlarm" :aliases ("OSCreateAlarmEx")
  :ret :void :args ((alarm :addr) (name :addr)))
(defsvc-decl 210 os-set-alarm-ud "OSSetAlarmUserData"
  :ret :void :args ((alarm :addr) (data :addr)))
(defsvc-decl 211 os-get-alarm-ud "OSGetAlarmUserData"
  :ret :addr :args ((alarm :addr)))
(defsvc-decl 212 os-set-alarm "OSSetAlarm"
  :ret :u32 :args ((alarm :addr) (time :u64) (cb :addr)))
(defsvc-decl 213 os-set-periodic-alarm "OSSetPeriodicAlarm"
  :ret :u32 :args ((alarm :addr) (start :u64) (period :u64) (cb :addr)))
(defsvc-decl 214 os-cancel-alarm "OSCancelAlarm" :aliases ("OSCancelAlarms")
  :ret :u32 :args ((alarm :addr)))
(defsvc-decl 215 os-set-alarm-tag "OSSetAlarmTag" :ret :void :args ((alarm :addr) (group :u32)))

;; sndcore2 (AX) audio renderer, device callbacks and DRCVS settings [WUT]
(defsvc-decl 216 ax-init "AXInit" :ret :void :args ())
(defsvc-decl 217 ax-init-params "AXInitWithParams" :ret :void :args ((params :addr)))
(defsvc-decl 218 ax-quit "AXQuit" :ret :void :args ())
(defsvc-decl 219 ax-is-init "AXIsInit" :ret :u32 :args ())
(defsvc-decl 220 ax-set-mixer-sel "AXSetDefaultMixerSelect" :ret :u32 :args ((sel :u32)))
(defsvc-decl 221 ax-get-aux-cb "AXGetAuxCallback"
  :ret :u32 :args ((dev :u32) (id :u32) (bus :u32) (out-cb :addr) (out-ud :addr)))
(defsvc-decl 222 ax-reg-aux-cb "AXRegisterAuxCallback"
  :ret :u32 :args ((dev :u32) (id :u32) (bus :u32) (cb :addr) (ud :addr)))
(defsvc-decl 223 ax-get-final-cb "AXGetDeviceFinalMixCallback"
  :ret :u32 :args ((dev :u32) (out-cb :addr)))
(defsvc-decl 224 ax-reg-final-cb "AXRegisterDeviceFinalMixCallback"
  :ret :u32 :args ((dev :u32) (cb :addr)))
(defsvc-decl 225 ax-get-dev-mode "AXGetDeviceMode"
  :ret :u32 :args ((dev :u32) (out-mode :addr)))
(defsvc-decl 226 ax-get-upsample-stage "AXGetDeviceUpsampleStage"
  :ret :u32 :args ((out-post :addr)))
(defsvc-decl 227 ax-set-drcvs-mode "AXSetDRCVSMode" :ret :u32 :args ((mode :u32)))
(defsvc-decl 228 ax-get-drcvs-mode "AXGetDRCVSMode" :ret :u32 :args ((out-mode :addr)))
(defsvc-decl 229 ax-drcvs-noop "AXSetDRCVSSpeakerPosition"
  :aliases ("AXSetDRCVSSurroundDepth" "AXSetDRCVSDownmixBalance"
            "AXSetDRCVSSurroundLevelGain" "AXSetDRCVSOutputGain"
            "AXSetDRCVSLimiter" "AXSetDRCVSLimiterThreshold" "AXSetDRCVSLC")
  :ret :u32 :args ((a :u32) (b :u32)))
(defsvc-decl 230 ax-reg-app-frame-cb "AXRegisterAppFrameCallback"
  :aliases ("AXRegisterFrameCallback")
  :ret :u32 :args ((cb :addr)))
(defsvc-decl 231 ax-reg-exceed-cb "AXRegisterExceedCallback"
  :ret :u32 :args ((cb :addr)))
(defsvc-decl 232 ax-init-profile "AXInitProfile" :aliases ("AXGetSwapProfile")
  :ret :u32 :args ((prof :addr) (count :u32)))
(defsvc-decl 233 ax-get-samples-frame "AXGetInputSamplesPerFrame" :ret :u32 :args ())
(defsvc-decl 234 ax-get-samples-sec "AXGetInputSamplesPerSec" :ret :u32 :args ())

;; Calendar time, GX2 version/invalidate, nn_act, nn_boss, nn_nfp and pad gyro config [WUT]
(defsvc-decl 235 os-ticks-to-cal "OSTicksToCalendarTime"
  :ret :void :args ((ticks :u64) (out :addr)))
(defsvc-decl 236 gx2-temp-gpu-ver "GX2TempGetGPUVersion" :ret :u32 :args ())
(defsvc-decl 237 gx2-invalidate "GX2Invalidate"
  :ret :void :args ((mode :u32) (addr :addr) (size :u32)))
(defsvc-decl 238 nn-act-init "Initialize__Q2_2nn3actFv"
  :aliases ("Finalize__Q2_2nn3actFv" "Initialize__Q2_2nn4bossFv" "Finalize__Q2_2nn4bossFv"
            "Initialize__Q2_2nn3nfpFv" "Finalize__Q2_2nn3nfpFv"
            "SetActivateEvent__Q2_2nn3nfpFP7OSEvent" "SetDeactivateEvent__Q2_2nn3nfpFP7OSEvent")
  :ret :u32 :args ((a :u32)))
(defsvc-decl 239 nn-act-slot-no "GetSlotNo__Q2_2nn3actFv" :ret :u32 :args ())
(defsvc-decl 240 nn-nfp-state "GetNfpState__Q2_2nn3nfpFv" :ret :u32 :args ())
(defsvc-decl 241 pad-gyro-noop "WPADEnableURCC"
  :aliases ("VPADEnableGyroAccRevise" "VPADSetGyroAccReviseParam"
            "VPADDisableGyroDirRevise" "VPADSetGyroDirection" "VPADSetGyroZeroDriftMode")
  :ret :void :args ((a :u32)))

;; Save (nn_save), Locked L1 Cache (LC*), GX2 render state/uniforms, IM and VPAD motor [WUT]
(defsvc-decl 242 save-open-file "SAVEOpenFile"
  :ret :u32 :args ((client :addr) (block :addr) (slot :u32) (path :addr) (mode :addr)
                   (out-fh :addr) (err-mask :u32)))
(defsvc-decl 243 save-get-stat "SAVEGetStat"
  :ret :u32 :args ((client :addr) (block :addr) (slot :u32) (path :addr) (out-stat :addr)
                   (err-mask :u32)))
(defsvc-decl 244 save-flush-quota "SAVEFlushQuota"
  :ret :u32 :args ((client :addr) (block :addr) (slot :u32) (err-mask :u32)))
(defsvc-decl 245 lc-is-dma-enabled "LCIsDMAEnabled" :ret :u32 :args ())
(defsvc-decl 246 lc-enable-dma "LCEnableDMA" :ret :u32 :args ())
(defsvc-decl 247 lc-disable-dma "LCDisableDMA" :ret :void :args ())
(defsvc-decl 248 lc-get-unallocated "LCGetUnallocated" :ret :u32 :args ())
(defsvc-decl 249 lc-get-allocatable "LCGetAllocatableSize" :ret :u32 :args ())
(defsvc-decl 250 lc-alloc "LCAlloc" :ret :addr :args ((size :u32)))
(defsvc-decl 251 lc-dealloc "LCDealloc" :ret :void :args ((addr :addr)))
(defsvc-decl 252 lc-dma-blocks "LCLoadDMABlocks" :aliases ("LCStoreDMABlocks")
  :ret :u32 :args ((dst :addr) (src :addr) (blocks :u32)))
(defsvc-decl 253 lc-wait-dma "LCWaitDMAQueue" :ret :u32 :args ((len :u32)))
(defsvc-decl 254 gx2-set-shader-mode "GX2SetShaderModeEx" :aliases ("GX2SetShaderMode")
  :ret :void :args ((mode :u32)))
(defsvc-decl 255 gx2-set-viewport "GX2SetViewport" :ret :void :args ())
(defsvc-decl 256 gx2-set-scissor "GX2SetScissor"
  :ret :void :args ((x :u32) (y :u32) (w :u32) (h :u32)))
(defsvc-decl 257 gx2-set-color-buf "GX2SetColorBuffer"
  :ret :void :args ((cbuf :addr) (target :u32)))
(defsvc-decl 258 gx2-set-depth-buf "GX2SetDepthBuffer" :ret :void :args ((dbuf :addr)))
(defsvc-decl 259 gx2-clear-color "GX2ClearColor" :ret :void :args ((cbuf :addr)))
(defsvc-decl 260 gx2-clear-depth "GX2ClearDepthStencilEx" :aliases ("GX2ClearDepthStencil")
  :ret :void :args ((dbuf :addr) (stencil :u32) (flags :u32)))
(defsvc-decl 261 gx2-set-vs-ureg "GX2SetVertexUniformReg"
  :ret :void :args ((offset :u32) (count :u32) (values :addr)))
(defsvc-decl 262 gx2-set-ps-ureg "GX2SetPixelUniformReg"
  :ret :void :args ((offset :u32) (count :u32) (values :addr)))
(defsvc-decl 263 gx2-set-state-reg "GX2SetAlphaToMaskReg"
  :aliases ("GX2SetAlphaToMask" "GX2SetAAMask" "GX2SetAAMaskReg"
            "GX2SetLineWidth" "GX2SetLineWidthReg" "GX2SetPointSize" "GX2SetPointSizeReg"
            "GX2SetPointLimits" "GX2SetPointLimitsReg" "GX2SetPolygonOffset" "GX2SetPolygonOffsetReg"
            "GX2SetRasterizerClipControl" "GX2SetRasterizerClipControlEx" "GX2SetRasterizerClipControlHalfZ")
  :ret :void :args ((a :u32)))
(defsvc-decl 264 im-enable-dim "IMEnableDim"
  :aliases ("VPADStopMotor" "VPADControlMotor")
  :ret :u32 :args ((a :u32)))

;; GX2 separate vertex texture/sampler, typed render-state setters/initters, clear-buffers and prim-restart [WUT]
(defsvc-decl 265 gx2-set-vs-tex "GX2SetVertexTexture" :aliases ("GX2SetGeometryTexture")
  :ret :void :args ((tex :addr) (unit :u32)))
(defsvc-decl 266 gx2-set-vs-smp "GX2SetVertexSampler" :aliases ("GX2SetGeometrySampler")
  :ret :void :args ((smp :addr) (unit :u32)))
(defsvc-decl 267 gx2-set-depth-ctl "GX2SetDepthStencilControl"
  :ret :void :args ((z-en :u32) (z-wr :u32) (z-fn :u32) (s-en :u32)
                    (bf-en :u32) (fs-fn :u32) (fs-zp :u32) (fs-zf :u32)))
(defsvc-decl 268 gx2-set-depth-ctl-reg "GX2SetDepthStencilControlReg"
  :ret :void :args ((reg :addr)))
(defsvc-decl 269 gx2-set-blend-ctl "GX2SetBlendControl"
  :ret :void :args ((target :u32) (c-src :u32) (c-dst :u32) (c-op :u32)
                    (sep-a :u32) (a-src :u32) (a-dst :u32) (a-op :u32)))
(defsvc-decl 270 gx2-set-blend-ctl-reg "GX2SetBlendControlReg"
  :ret :void :args ((reg :addr)))
(defsvc-decl 271 gx2-set-blend-const "GX2SetBlendConstantColor"
  :ret :void :args ())
(defsvc-decl 272 gx2-set-blend-const-reg "GX2SetBlendConstantColorReg"
  :ret :void :args ((reg :addr)))
(defsvc-decl 273 gx2-set-color-ctl "GX2SetColorControl"
  :ret :void :args ((rop3 :u32) (blend-en :u32) (multi-wr :u32) (col-wr :u32)))
(defsvc-decl 274 gx2-set-color-ctl-reg "GX2SetColorControlReg"
  :ret :void :args ((reg :addr)))
(defsvc-decl 275 gx2-set-target-mask "GX2SetTargetChannelMasks"
  :ret :void :args ((m0 :u32) (m1 :u32) (m2 :u32) (m3 :u32)
                    (m4 :u32) (m5 :u32) (m6 :u32) (m7 :u32)))
(defsvc-decl 276 gx2-set-target-mask-reg "GX2SetTargetChannelMasksReg"
  :ret :void :args ((reg :addr)))
(defsvc-decl 277 gx2-set-poly-ctl "GX2SetPolygonControl"
  :ret :void :args ((face :u32) (cull-f :u32) (cull-b :u32) (pmode :u32)
                    (pf :u32) (pb :u32) (off-f :u32) (off-b :u32)))
(defsvc-decl 278 gx2-set-cull-ctl "GX2SetCullOnlyControl"
  :ret :void :args ((face :u32) (cull-f :u32) (cull-b :u32)))
(defsvc-decl 279 gx2-set-alpha-test "GX2SetAlphaTest"
  :ret :void :args ((enable :u32) (func :u32)))
(defsvc-decl 280 gx2-set-alpha-test-reg "GX2SetAlphaTestReg"
  :ret :void :args ((reg :addr)))
(defsvc-decl 281 gx2-set-stencil-mask "GX2SetStencilMask"
  :ret :void :args ((fm :u32) (fwm :u32) (fref :u32) (bm :u32) (bwm :u32) (bref :u32)))
(defsvc-decl 282 gx2-set-stencil-mask-reg "GX2SetStencilMaskReg"
  :ret :void :args ((reg :addr)))
(defsvc-decl 283 gx2-clear-buffers "GX2ClearBuffersEx"
  :ret :void :args ((cbuf :addr) (dbuf :addr) (stencil :u32) (flags :u32)))
(defsvc-decl 284 gx2-set-prim-restart "GX2SetPrimitiveRestartIndex"
  :ret :void :args ((index :u32)))
(defsvc-decl 285 gx2-init-depth-ctl-reg "GX2InitDepthStencilControlReg"
  :ret :void :args ((reg :addr) (z-en :u32) (z-wr :u32) (z-fn :u32)
                    (s-en :u32) (bf-en :u32) (fs-fn :u32) (fs-zp :u32)))
(defsvc-decl 286 gx2-init-blend-ctl-reg "GX2InitBlendControlReg"
  :ret :void :args ((reg :addr) (target :u32) (c-src :u32) (c-dst :u32)
                    (c-op :u32) (sep-a :u32) (a-src :u32) (a-dst :u32)))
(defsvc-decl 287 gx2-init-color-ctl-reg "GX2InitColorControlReg"
  :ret :void :args ((reg :addr) (rop3 :u32) (blend-en :u32) (multi-wr :u32) (col-wr :u32)))
(defsvc-decl 288 gx2-init-target-mask-reg "GX2InitTargetChannelMasksReg"
  :ret :void :args ((reg :addr) (m0 :u32) (m1 :u32) (m2 :u32)
                    (m3 :u32) (m4 :u32) (m5 :u32) (m6 :u32)))
(defsvc-decl 289 gx2-init-poly-ctl-reg "GX2InitPolygonControlReg"
  :ret :void :args ((reg :addr) (face :u32) (cull-f :u32) (cull-b :u32)
                    (pmode :u32) (pf :u32) (pb :u32) (off-f :u32)))
(defsvc-decl 290 gx2-init-blend-const-reg "GX2InitBlendConstantColorReg"
  :ret :void :args ((reg :addr)))
(defsvc-decl 291 gx2-init-alpha-test-reg "GX2InitAlphaTestReg"
  :ret :void :args ((reg :addr) (enable :u32) (func :u32)))
(defsvc-decl 292 gx2-init-stencil-mask-reg "GX2InitStencilMaskReg"
  :ret :void :args ((reg :addr) (fm :u32) (fwm :u32) (fref :u32)
                    (bm :u32) (bwm :u32) (bref :u32)))
(defsvc-decl 293 gx2-set-depth-only "GX2SetDepthOnlyControl"
  :ret :void :args ((z-en :u32) (z-wr :u32) (z-fn :u32)))
(defsvc-decl 294 os-wait-event-timeout "OSWaitEventWithTimeout"
  :ret :u32 :args ((ev :addr) (timeout :u64)))
(defsvc-decl 295 os-wait-rendezvous-timeout "OSWaitRendezvousWithTimeout"
  :ret :u32 :args ((rendez :addr) (mask :u32) (timeout :u64)))
;; sndcore2 (AX) 96-voice pool & mixer APIs [WUT sndcore2/voice.h]
(defsvc-decl 296 ax-acquire-voice "AXAcquireVoice"
  :ret :addr :args ((prio :u32) (cb :addr) (ud :addr)))
(defsvc-decl 297 ax-acquire-voice-ex "AXAcquireVoiceEx"
  :ret :addr :args ((prio :u32) (cb :addr) (ud :addr)))
(defsvc-decl 298 ax-free-voice "AXFreeVoice" :ret :void :args ((voice :addr)))
(defsvc-decl 299 ax-set-voice-state "AXSetVoiceState" :ret :void :args ((voice :addr) (state :u32)))
(defsvc-decl 300 ax-is-voice-running "AXIsVoiceRunning" :ret :u32 :args ((voice :addr)))
(defsvc-decl 301 ax-get-max-voices "AXGetMaxVoices" :ret :u32 :args ())
(defsvc-decl 302 ax-set-voice-offsets "AXSetVoiceOffsets" :ret :void :args ((voice :addr) (offs :addr)))
(defsvc-decl 303 ax-set-voice-offsets-ex "AXSetVoiceOffsetsEx"
  :ret :void :args ((voice :addr) (offs :addr) (samples :addr)))
(defsvc-decl 304 ax-get-voice-offsets "AXGetVoiceOffsets" :ret :void :args ((voice :addr) (offs :addr)))
(defsvc-decl 305 ax-set-voice-cur-off "AXSetVoiceCurrentOffset" :ret :void :args ((voice :addr) (off :u32)))
(defsvc-decl 306 ax-set-voice-loop-off "AXSetVoiceLoopOffset" :ret :void :args ((voice :addr) (off :u32)))
(defsvc-decl 307 ax-set-voice-end-off "AXSetVoiceEndOffset" :ret :void :args ((voice :addr) (off :u32)))
(defsvc-decl 308 ax-set-voice-loop "AXSetVoiceLoop" :ret :void :args ((voice :addr) (lp :u32)))
(defsvc-decl 309 ax-set-voice-type "AXSetVoiceType" :ret :void :args ((voice :addr) (vtype :u32)))
(defsvc-decl 310 ax-set-voice-ve "AXSetVoiceVe" :ret :void :args ((voice :addr) (ve :addr)))
(defsvc-decl 311 ax-set-voice-ve-delta "AXSetVoiceVeDelta" :ret :void :args ((voice :addr) (delta :u32)))
(defsvc-decl 312 ax-set-voice-dev-mix "AXSetVoiceDeviceMix"
  :ret :u32 :args ((voice :addr) (dev :u32) (bus :u32) (mix :addr)))
(defsvc-decl 313 ax-set-voice-dev-mix-old "AXSetVoiceDeviceMixOld"
  :ret :u32 :args ((voice :addr) (dev :u32) (bus :u32) (mix :addr)))
(defsvc-decl 314 ax-set-voice-src "AXSetVoiceSrc" :ret :void :args ((voice :addr) (src :addr)))
(defsvc-decl 315 ax-set-voice-src-ratio "AXSetVoiceSrcRatio" :ret :u32 :args ((voice :addr)))
(defsvc-decl 316 ax-set-voice-src-type "AXSetVoiceSrcType" :ret :void :args ((voice :addr) (stype :u32)))
(defsvc-decl 317 ax-set-voice-adpcm "AXSetVoiceAdpcm" :ret :void :args ((voice :addr) (adpcm :addr)))
(defsvc-decl 318 ax-set-voice-adpcm-loop "AXSetVoiceAdpcmLoop" :ret :void :args ((voice :addr) (loop-data :addr)))
(defsvc-decl 319 ax-set-voice-priority "AXSetVoicePriority" :ret :void :args ((voice :addr) (prio :u32)))
(defsvc-decl 320 ax-dereg-app-frame-cb "AXDeregisterAppFrameCallback" :ret :u32 :args ((cb :addr)))
(defsvc-decl 321 ax-voice-begin "AXVoiceBegin" :aliases ("AXVoiceEnd") :ret :u32 :args ((voice :addr)))
(defsvc-decl 322 ax-check-voice-offs "AXCheckVoiceOffsets" :ret :u32 :args ((offs :addr)))
(defsvc-decl 323 ax-get-voice-cur-off-ex "AXGetVoiceCurrentOffsetEx"
  :ret :u32 :args ((voice :addr) (samples :addr)))
(defsvc-decl 324 ax-get-voice-loop-count "AXGetVoiceLoopCount" :ret :u32 :args ((voice :addr)))
(defsvc-decl 325 ax-set-voice-cur-off-ex "AXSetVoiceCurrentOffsetEx"
  :ret :void :args ((voice :addr) (off :u32) (samples :addr)))
(defsvc-decl 326 ax-set-voice-loop-off-ex "AXSetVoiceLoopOffsetEx"
  :ret :void :args ((voice :addr) (off :u32) (samples :addr)))
(defsvc-decl 327 ax-set-voice-end-off-ex "AXSetVoiceEndOffsetEx"
  :ret :void :args ((voice :addr) (off :u32) (samples :addr)))
(defsvc-decl 328 ax-set-dev-vol "AXSetDeviceVolume"
  :ret :u32 :args ((dev :u32) (id :u32) (vol :u32)))
(defsvc-decl 329 ax-get-dev-vol "AXGetDeviceVolume"
  :ret :u32 :args ((dev :u32) (id :u32) (out-vol :addr)))
(defsvc-decl 330 ax-set-upsample-stage "AXSetDeviceUpsampleStage"
  :ret :u32 :args ((dev :u32) (post :u32)))
(defsvc-decl 331 ax-set-dev-comp "AXSetDeviceCompressor"
  :aliases ("AXSetDeviceLinearUpsampler")
  :ret :u32 :args ((dev :u32) (a :u32) (b :u32)))
(defsvc-decl 332 gx2-set-so-enable "GX2SetStreamOutEnable"
  :ret :void :args ((enable :u32)))
(defsvc-decl 333 gx2-set-so-buf "GX2SetStreamOutBuffer"
  :ret :void :args ((index :u32) (stream :addr)))
(defsvc-decl 334 gx2-set-so-ctx "GX2SetStreamOutContext"
  :ret :void :args ((index :u32) (stream :u32) (mode :u32)))
(defsvc-decl 335 gx2-save-so-ctx "GX2SaveStreamOutContext"
  :ret :void :args ((index :u32) (stream :addr)))
(defsvc-decl 336 gx2-set-hs "GX2SetHullShader" :ret :void :args ((shader :addr)))
(defsvc-decl 337 gx2-set-ds "GX2SetDomainShader" :ret :void :args ((shader :addr)))

(defmacro define-cafe-ids ()
  "+CAFE-name+ for each declared call, its number"
  `(progn
     ,@(loop for d in *svc-decls*
             collect `(defconstant ,(intern (format nil "+CAFE-~A+" (symbol-name (second d))) :os.cafe)
                        ,(first d)))))

(define-cafe-ids)

;; Fallback stub (ID 31) and per-symbol named unknown import slots (384..1023)
(defconstant +cafe-unknown-stub+ 31)
(defconstant +cafe-max-id+ 384)
(defconstant +cafe-unk-base+ 384)
(defconstant +cafe-unk-max+ 640)
