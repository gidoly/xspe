;;;; kps5.lisp - libkernel's PS5 memory calls (pools, batches, tool and JIT memory), GPU command writers, coredumps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Direct memory as kernel.lisp keeps it (a bump of offsets, a block mapped where first mapped):
;;;; the size available is what lies after the last offset given, up to +direct-memory-size+. A memory
;;;; pool (sceKernelMemoryPool*) takes its direct memory (Expand), its address range (Reserve, of the
;;;; kernel's memory, so always backed) and commits and decommits within it as nothing to do: pages of
;;;; the range are always there; its block statistics read 0. Batch maps (BatchMap, BatchMap2: entries
;;;; {start, offset, length, prot u8, type u8, reserved, operation int32}, 32 bytes) map direct memory
;;;; (0) where asked, unmap (1), protect (2, 4: nothing to do); a flexible map (3) has no place to put
;;;; it fixed (EINVAL). No tool memory, no JIT shared memory, no PRT apertures beyond their kept values;
;;;; the page tables report Kyty's sizes of nothing used. The GPU command writers' packets go to the
;;;; GPU through libSceAgc's (agc.lisp) and not these calls here: each writes no packet and asks no
;;;; space (0). A coredump handler is kept and never called (no crash dump). As [KYTYPS5]
;;;; src/kernel/memory.cpp, memory.h and src/libs/libKernel.cpp; [ANYPS5] core/libs/prx/libkernel
;;;; (DirectMemory/Export.cpp, SysExports.cpp, SysExports.Mapper.cpp, System/src/Coredump.cpp).

(in-package :os.orbis)

(defparameter *coredump-handler* 0)
(declaim (type u64 *coredump-handler*))
(declaim (type (simple-array u64 (8)) *prt-addr* *prt-len*))
(defparameter *prt-addr* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *prt-len* (make-array 8 :element-type 'u64 :initial-element 0))

;;; ---- direct memory --------------------------------------------------------------------------------

;; (start end align *phys *size): what follows the last offset given
(defhle "libkernel" "sceKernelAvailableDirectMemorySize" :ret :i32 :args ((start :i64) (end :i64) (align :usize) (phys :addr) (size :addr))
  (cond ((or (= phys 0) (= size 0)) #x80020016)
        ((or (logbitp 63 start) (logbitp 63 end)) (mem-write 64 phys 0 :le) (mem-write 64 size 0 :le) #x80020016)
        ((<= end start) (mem-write 64 phys 0 :le) (mem-write 64 size 0 :le) #x8002000C)
        (t (let* ((a (max #x4000 align)) (from (logand (+ (max start *dm-next*) (1- a)) (lognot (1- a))))
                  (top (min end +direct-memory-size+)))
             (if (>= from top)
                 (progn (mem-write 64 phys 0 :le) (mem-write 64 size 0 :le) #x8002000C)
                 (progn (mem-write 64 phys from :le) (mem-write 64 size (- top from) :le) 0))))))
(defhle "libkernel" "sceKernelAllocateDirectMemoryForApp" :ret :i32 :args ((start :i64) (end :i64) (len :usize) (align :usize) (type :i32) (out :addr)) (direct-alloc len align type out))
;; (*addr len type prot flags start align)
(defhle "libkernel" "sceKernelMapDirectMemory2" :ret :i32 :args ((addr :addr) (len :usize) (type :i32) (prot :i32) (flags :i32) (start :i64) (alignment :usize))
  (direct-map addr len prot flags start (stack-arg 0) 0))
;; (offset *type *start *end): the block's type and extent
(defhle "libkernel" "sceKernelGetDirectMemoryType" :ret :i32 :args ((offset :i64) (type :addr) (start :addr) (end :addr))
  (let ((i (direct-block offset)))
    (if (< i 0)
        #x80020002
        (progn (when (/= type 0) (mem-write 32 type (aref *db-type* i) :le))
               (when (/= start 0) (mem-write 64 start (aref *db-start* i) :le))
               (when (/= end 0) (mem-write 64 end (+ (aref *db-start* i) (aref *db-len* i)) :le))
               0))))
(defhle "libkernel" "sceKernelGiveDirectMemoryToMapper" :ret :i32 :args ((start :i64) (len :i64) (size :usize) (alignment :usize) (usage :i32) (offset :addr)) 0)
(defhle "libkernel" "sceKernelEnableDmemAliasing" :ret :i32 :args () 0)
(defhle "libkernel" "sceKernelProtectDirectMemoryForPID" :ret :i32 :args ((pid :i64) (start :usize) (len :i32) (prot :i32)) 0)
(defhle "libkernel" "sceKernelReleaseFlexibleMemory" :ret :i32 :args ((addr :addr) (len :usize)) (kmem-unmap addr len))
;; (*addr len prot flags name)
(defhle "libkernel" "sceKernelMapNamedSystemFlexibleMemory" :ret :i32 :args ((addr :addr) (len :usize) (prot :i32) (flags :i32) (name :addr))
  (if (or (= addr 0) (= len 0))
      #x80020016
      (let ((p (kmem-alloc len #x4000)))
        (if (= p 0)
            #x8002000C
            (progn (mem-write 64 addr p :le) (vrange-add p len 0 prot +vr-flexible+ name) 0)))))
(defhle "libkernel" "sceKernelClearVirtualRangeName" :ret :i32 :args ((addr :addr) (len :u64)) 0)
;; (*size): not known here (AnyPS5's answer: -2)
(defhle "libkernel" "sceKernelInternalMemoryGetAvailableSize" :ret :i32 :args ((out :addr)) (if (= out 0) #xFFFFFFFF #xFFFFFFFE))
;; (pid *resident *mapped): the flexible memory's pages in use, all resident
(defhle "libkernel" "sceKernelGetResidentFmemCount" :ret :i32 :args ((pid :i32) (res :addr) (mapped :addr))
  (cond ((or (= res 0) (= mapped 0)) #x8002000E)
        ((not (or (= (wrap 32 pid) 0) (= (wrap 32 pid) 1))) #x80020003)
        (t (let ((pages (floor (- *kmem-next* +kmem-base+) #x4000)))
             (mem-write 64 res pages :le) (mem-write 64 mapped pages :le) 0))))
(defhle "libkernel" "sceKernelGetTraceMemoryStats" :ret :i32 :args ((out :addr) (second :addr)) (if (= out 0) #x8002000E (progn (guest-zero (wrap 32 out) 32) 0)))
;; (*cpu_total *cpu_available *gpu_total *gpu_available)
(defhle "libkernel" "sceKernelGetPageTableStats" :ret :i32 :args ((ct :addr) (ca :addr) (gt :addr) (ga :addr))
  (if (or (= ct 0) (= ca 0) (= gt 0) (= ga 0))
      #x8002000E
      (progn (mem-write 32 ct 2048 :le) (mem-write 32 ca 2048 :le) (mem-write 32 gt 2048 :le) (mem-write 32 ga 2048 :le) 0)))
;; (*param): its size in, the mapper's ranges out (none here)
(defhle "libkernel" "sceKernelMapperGetParam" :ret :i32 :args ((param :addr))
  (cond ((= param 0) #x80020016) ((> (mem-read 64 param :le) 56) #x80020016)
        (t (let ((n (mem-read 64 param :le))) (when (> n 8) (guest-zero (wrap 32 (+ param 8)) (- n 8))) 0))))

;; PRT apertures 0..7: kept
(defhle "libkernel" "sceKernelSetPrtAperture" :ret :i32 :args ((i :i32) (addr :addr) (len :usize))
  (cond ((> (wrap 32 i) 7) #x80020016)
        ((and (/= len 0) (or (= addr 0) (/= (logand addr #xFFFF) 0) (/= (logand len #xFFFF) 0))) #x80020016)
        (t (setf (aref *prt-addr* i) (if (= len 0) 0 addr) (aref *prt-len* i) len) 0)))
(defhle "libkernel" "sceKernelGetPrtAperture" :ret :i32 :args ((i :i32) (addr :addr) (len :addr))
  (cond ((> (wrap 32 i) 7) #x80020016) ((or (= addr 0) (= len 0)) #x8002000E)
        (t (mem-write 64 addr (aref *prt-addr* i) :le) (mem-write 64 len (aref *prt-len* i) :le) 0)))

;;; ---- pools (sceKernelBatchMap/BatchMap2 live in shared src/os/orbis/hle/kobj.lisp) ------------------

;; (start end len align *phys): the pool's direct memory, in 64 KiB pages
(defhle "libkernel" "sceKernelMemoryPoolExpand" :ret :i32 :args ((start :i64) (end :i64) (len :usize) (align :usize) (phys :addr))
  (cond ((or (logbitp 63 start) (<= end start) (= len 0) (/= (logand len #xFFFF) 0) (= phys 0)
             (and (/= align 0) (or (/= (logand align (1- align)) 0) (/= (logand align #xFFFF) 0))))
         #x80020016)
        (t (direct-alloc len (max align #x10000) 0 phys))))
;; (addr len align flags *addr_out)
(defhle "libkernel" "sceKernelMemoryPoolReserve" :ret :i32 :args ((addr :addr) (len :usize) (align :usize) (flags :i32) (out :addr))
  (cond ((or (= len 0) (= out 0)) #x80020016)
        (t (let ((p (kmem-alloc len (max align #x10000))))
             (if (= p 0) #x8002000C (progn (mem-write 64 out p :le) (vrange-add p len 0 3 +vr-flexible+ 0) 0))))))
(defhle "libkernel" "sceKernelMemoryPoolCommit" :ret :i32 :args ((addr :addr) (len :usize) (type :i32) (prot :i32) (flags :i32)) (if (or (= addr 0) (= len 0)) #x80020016 0))
(defhle "libkernel" "sceKernelMemoryPoolDecommit" :ret :i32 :args ((addr :addr) (len :usize) (flags :i32)) (if (or (= addr 0) (= len 0)) #x80020016 0))
;; (entries n *processed flags): each commit, decommit, protect or move done (nothing to do)
(defhle "libkernel" "sceKernelMemoryPoolBatch" :ret :i32 :args ((entries :addr) (n :i32) (processed :addr) (flags :i32))
  (cond ((or (= entries 0) (logbitp 31 n)) #x80020016) (t (when (/= processed 0) (mem-write 32 processed (wrap 32 n) :le)) 0)))
(defhle "libkernel" "sceKernelMemoryPoolGetBlockStats" :ret :i32 :args ((out :addr) (size :usize))
  (cond ((= out 0) #x80020016) ((< size 16) #x80020016) (t (guest-zero (wrap 32 out) 16) 0)))

;;; ---- tool memory: none (JIT shared memory lives in shared src/os/orbis/hle/kobj.lisp) ---------------

(defhle "libkernel" "sceKernelAvailableToolMemorySize" :ret :i32 :args ((search-start :i64) (search-end :i64) (alignment :usize) (phys-addr-out :addr) (size-out :addr))
  (when (/= phys-addr-out 0) (mem-write 64 phys-addr-out 0 :le))
  (when (/= size-out 0) (mem-write 64 size-out 0 :le))
  0)
(defhle "libkernel" "sceKernelAllocateToolMemory" :ret :i32 :args ((len :i32) (type :i64) (out :i64) (len-2 :usize) (alignment :usize) (memory-type :i32) (phys-addr-out :addr)) #x8002000C)
(defhle "libkernel" "sceKernelMapToolMemory" :ret :i32 :args ((addr :addr) (len :usize) (prot :i32) (flags :i32) (start :i64) (alignment :usize)) #x8002000C)
(defhle "libkernel" "sceKernelReleaseToolMemory" :ret :i32 :args ((addr :i64) (len :usize)) #x80020016)
(defhle "libkernel" "sceKernelGetToolMemoryRange" :ret :i32 :args ((start :i32) (end :addr) (end-2 :addr))
  (when (/= start 0) (mem-write 64 start 0 :le)) (when (/= end 0) (mem-write 64 end 0 :le)) 0)

;;; ---- the process (PS5) ------------------------------------------------------------------------------

(defhle "libkernel" "sceKernelGetProsperoCompiledSdkVersion" :ret :i32 :args ((out :addr))
  (if (= out 0) #x80020016 (progn (mem-write 32 out (procparam-sdk) :le) 0)))
;; (*list n *count) and (handle *info): as sceKernelGetModuleList and sceKernelGetModuleInfo
(defhle "libkernel" "sceKernelGetModuleList2" :ret :i32 :args ((out :addr) (n :usize) (count :addr))
  (if (or (= count 0) (and (> n 0) (= out 0)))
      #x80020016
      (let ((k (min n *mod-count*)))
        (dotimes (i k) (mem-write 32 (+ out (* 4 i)) (1+ i) :le))
        (mem-write 64 count k :le)
        0)))
(defhle "libkernel" "sceKernelGetModuleInfo2" :ret :i32 :args ((handle :i32) (info :addr))
  (cond ((= info 0) #x80020016)
        ((or (= handle 0) (> handle *mod-count*)) #x80020003)
        (t (put-module-info (wrap 32 (1- handle)) info))))
(defhle "libkernel" "sceKernelPrintBacktraceWithModuleInfo" :ret :i32 :args () 0)

;;; ---- GPU command writers: no packet here ------------------------------------------------------------

(defmacro defcmd-writers (&rest names)
  `(progn ,@(mapcar (lambda (n) `(defhle "libkernel" ,n (buf size) 0)) names)))
(defcmd-writers "sceKernelWriteMapCommand" "sceKernelWriteMapCommand2" "sceKernelWriteMapDirectCommand"
  "sceKernelWriteMapDirectWithGpuMaskIdCommand" "sceKernelWriteMapWithGpuMaskIdCommand"
  "sceKernelWriteModifyMtypeProtectCommand" "sceKernelWriteModifyMtypeProtectWithGpuMaskIdCommand"
  "sceKernelWriteModifyProtectCommand" "sceKernelWriteModifyProtectWithGpuMaskIdCommand"
  "sceKernelWriteMultiMapCommand" "sceKernelWriteMultiMapWithGpuMaskIdCommand" "sceKernelWriteRemapCommand"
  "sceKernelWriteRemapIntoPrtCommand" "sceKernelWriteRemapWithGpuMaskIdCommand" "sceKernelWriteUnmapCommand"
  "sceKernelWriteUnmapToPrtCommand" "sceKernelWriteWaitOnCounterCommand" "sceKernelWriteWriteAddressCommand"
  "sceKernelWriteWriteCounterCommand" "sceKernelWriteEventQueueOnCompletionCommand" "sceKernelWriteThrottlingStatus")
(defhle "libkernel" "sceKernelCallIndirectBuffer" :ret :i32 :args ((buf :u32) (size :addr) (bytes :u64)) 0)
(defhle "libkernel" "sceKernelCallIndirectBuffer2" :ret :i32 :args ((buf :u32) (size :addr) (bytes :u64) (result :addr) (id :addr)) 0)
(defhle "libkernel" "sceKernelCallIndirectBuffer3" :ret :i32 :args ((buf :u32) (size :addr) (bytes :u64) (id :addr)) 0)
(defhle "libkernel" "sceKernelWaitCommandBufferCompletion" :ret :i32 :args ((a :u32)) 0)

;;; ---- coredumps ------------------------------------------------------------------------------------
;;; One handler is kept and never called (no crash dump is made). Outside a handler a call that writes
;;; to the dump is NOT_IN_COREDUMP_HANDLER (#x81180003); a user file attached before one is
;;; registered is accepted (0), after NOT_IN_COREDUMP_HANDLER; bad arguments INVALID_ARGUMENT
;;; (#x81180000). The user-file flags' check of SDK 6.50 and later is not made.

(defconstant +cd-inval+ #x81180000)
(defconstant +cd-outside+ #x81180003)
(defun cd-user-file () (if (= *coredump-handler* 0) 0 +cd-outside+))
;; (handler stack_size context)
(defhle "libkernel" "sceCoredumpRegisterCoredumpHandler" :ret :i32 :args ((fn :u64) (size :usize) (arg :u64))
  (cond ((/= *coredump-handler* 0) #x81180002)
        ((or (= fn 0) (< size #x4000) (>= size #x20000000)) +cd-inval+)
        (t (setq *coredump-handler* fn) 0)))
(defhle "libkernel" "sceCoredumpUnregisterCoredumpHandler" :ret :i32 :args ()
  (if (= *coredump-handler* 0) #x81180001 (progn (setq *coredump-handler* 0) 0)))
(defhle "libkernel" "sceCoredumpAttachUserFile" :ret :i32 :args ((flags :u32) (path :addr)) (if (= path 0) +cd-inval+ (cd-user-file)))
(defhle "libkernel" "sceCoredumpAttachMemoryRegionAsUserFile" :ret :i32 :args ((flags :u32) (mem :addr) (size :i32) (name :addr))
  (cond ((= name 0) +cd-inval+) ((logbitp 31 size) 0) (t (cd-user-file))))
(defhle "libkernel" "sceCoredumpAttachUserMemoryFile" :ret :i32 :args ((flags :u32) (mem :addr) (size :i32)) (if (logbitp 31 size) 0 +cd-outside+))
(defhle "libkernel" "sceCoredumpAttachMemoryRegion" :ret :i32 :args ((flags :u32) (mem :addr) (size :i32)) (if (logbitp 31 size) 0 +cd-outside+))
(defhle "libkernel" "sceCoredumpSetUserDataType" :ret :i32 :args ((type :i32)) 0)
(defhle "libkernel" "sceCoredumpDebugTextOut" :ret :void :args ((str :addr) (len :i32))
  (when (and (/= str 0) (/= (wrap 32 len) 0)) (say 1 "coredump: " (text (wrap 32 str) (min (wrap 32 len) 1024))))
  0)
(defhle "libkernel" "sceCoredumpWriteUserData" :ret :i64 :args ((data :addr) (size :usize)) (if (or (= data 0) (> size #x7FFFFFFF)) +cd-inval+ +cd-outside+))
(defhle "libkernel" "sceCoredumpGetStopInfoCpu" :ret :i32 :args ((info :addr) (size :usize)) (if (or (= info 0) (not (or (= size 8) (= size 16)))) +cd-inval+ +cd-outside+))
(defhle "libkernel" "sceCoredumpGetStopInfoGpu_Agc" :ret :i32 :args ((info :addr) (size :usize)) (if (= info 0) +cd-inval+ +cd-outside+))
(defhle "libkernel" "sceCoredumpGetThreadContextInfo" :ret :i32 :args ((info :addr) (size :usize)) (if (or (= info 0) (/= size 144)) +cd-inval+ +cd-outside+))
(defhle "libkernel" "sceCoredumpWriteUserString" :ret :i32 :args ((n :u32) (text :addr) (len :i32))
  (if (or (= text 0) (> (wrap 32 n) 15) (> (wrap 32 len) 256)) +cd-inval+ 0))
(defhle "libkernel" "sceCoredumpConfigDumpMode" :ret :i32 :args ((mode :i32)) (if (= (wrap 32 mode) 1) 0 +cd-inval+))

;;; ---- stream writes: no stream ------------------------------------------------------------------------
;;; each call finds no stream: SCE_KERNEL_ERROR_ENOENT, errno ENOENT ([ANYPS5] core/libs/prx/libkernel/
;;; Unimplemented.cpp, StreamWriteNoEntry)

(defun stream-write-none () (set-errno 2) #x80020002)
(defhle "libkernel" "sceKernelStreamWriteCreate" :ret :i32 :args ((out :u64)) (stream-write-none))
(defhle "libkernel" "sceKernelStreamWriteDelete" :ret :i32 :args ((s :u64)) (stream-write-none))
(defhle "libkernel" "sceKernelStreamWriteActivate" :ret :i32 :args ((s :u64)) (stream-write-none))
(defhle "libkernel" "sceKernelStreamWriteDeactivate" :ret :i32 :args ((s :u64)) (stream-write-none))
(defhle "libkernel" "sceKernelStreamWriteRead" :ret :i32 :args ((s :u64) (buf :u64) (n :u64)) (stream-write-none))
(defhle "libkernel" "sceKernelStreamWriteStat" :ret :i32 :args ((s :u64) (st :u64)) (stream-write-none))
(defhle "libkernel" "sceKernelStreamWriteWrite" :ret :i32 :args () (stream-write-none))

;; no known behaviour (AnyPS5 says NotImplemented or names none, KytyPS5 lacks them)
(defhle-todo "libkernel"
  "sceKernelGetAppInfo" :ret :i32 :args ((pid :i32) (info :addr))
  "sceKernelRdup" :ret :i32 :args ((pid :i32) (fd :i32))
  "sceKernelUnknown16" :ret :i32 :args ()
  "sceKernelWriteWaitOnAddressCommand" :ret :i32 :args ((dst :addr) (address :u64) (reference :u64) (compare :i32) (flush :i32) (out-size :addr))
  "#aAQZSjb2fho"
  "__Ux86_64_setcontext" :ret :i32 :args ())
