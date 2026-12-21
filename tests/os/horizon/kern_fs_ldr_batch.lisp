;; Horizon Kernel SVCs, Filesystem, & Loader UNVERIFIED parity batch test.
;; Tests new kernel SVCs, light sessions, named ports, unsafe/insecure memory,
;; Switch 2 ACID tracking, MOD0 init/fini arrays, R_AARCH64_ABS32, symbol visibility
;; & weak undefined symbols, NSO overlap rejection, NRO NACP metadata, and FS save/read fixes.
(in-package :os.horizon.kernel)

(defconstant +handles+ #x06100000)
(defconstant +meminfo+ #x06101000)
(defconstant +pname+   #x06102000)
(defconstant +ubuf+    #x10000000)
(defconstant +unsafe0+ #x20000000)
(defconstant +unsafe1+ #x20010000)
(defconstant +insec0+  #x20020000)

(defvar *fails* 0)

(defun cpu (slot) (aref *k-cpu* slot))
(defun xreg (slot i) (aref (a64-x (cpu slot)) i))
(defun set-xreg (slot i v) (setf (aref (a64-x (cpu slot)) i) (wrap 64 v)))

(defun call-on (slot fn &rest args)
  (let ((was *thr-current*))
    (setq *thr-current* slot)
    (loop for a in args for i from 0 do (set-xreg slot i a))
    (funcall fn (cpu slot))
    (setq *thr-current* was)
    (wrap 32 (xreg slot 0))))

(defun check (what got want)
  (format t "~A: ~S~:[  WRONG, want ~S~;~]~%" what got (equal got want) want)
  (unless (equal got want) (incf *fails*)))

(defun put-cstr (addr s)
  (dotimes (i (length s)) (ww8 (+ addr i) (char-code (char s i))))
  (ww8 (+ addr (length s)) 0))

;;; ---- 1. Kernel SVCs & Light IPC & Memory SVCs ----
(kernel-reset)
(vm-reset)
(vm-change +handles+ #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +meminfo+ #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +pname+   #x1000 7 ms-normal perm-rw ma-all 0)
(vm-change +ubuf+    #x1000 7 ms-normal perm-rw ma-all 0)

(defparameter *t0* (thread-new 0 0 #x07000000 44 0))
(defparameter *t1* (thread-new 0 0 #x07100000 44 0))
(thread-start *t0*)
(thread-start *t1*)
(setq *thr-current* *t0*)

(format t "---- Kernel SVCs (process/info/reslimit/irq/reg) ----~%")
(check "ResetSignal process handle -> InvalidState"
       (call-on *t0* #'svc-reset-signal #xFFFF8001) rc-invalid-state)
(check "ResetSignal bad handle -> InvalidHandle"
       (call-on *t0* #'svc-reset-signal #xDEAD) rc-invalid-handle)

(let ((rc (call-on *t0* #'svc-create-event 0)))
  (declare (ignorable rc))
  (let ((we (wrap 32 (xreg *t0* 1)))
        (re (wrap 32 (xreg *t0* 2))))
    (check "CreateEvent ok" rc rc-ok)
    (check "ResetSignal unsignaled event -> InvalidState"
           (call-on *t0* #'svc-reset-signal re) rc-invalid-state)
    (check "SignalEvent ok" (call-on *t0* #'svc-signal-event we) rc-ok)
    (check "ResetSignal signaled event -> ok"
           (call-on *t0* #'svc-reset-signal re) rc-ok)
    (check "ResetSignal again -> InvalidState"
           (call-on *t0* #'svc-reset-signal re) rc-invalid-state)
    (handle-close we)
    (handle-close re)))

(check "GetSystemInfo(0,0,0) == vm-total"
       (list (call-on *t0* #'svc-get-system-info 0 0 0 0) (= (xreg *t0* 1) (vm-total)))
       (list rc-ok t))
(check "GetSystemInfo(0,0,1..3)"
       (list (call-on *t0* #'svc-get-system-info 0 0 0 1) (xreg *t0* 1)
             (call-on *t0* #'svc-get-system-info 0 0 0 2) (xreg *t0* 1)
             (call-on *t0* #'svc-get-system-info 0 0 0 3) (xreg *t0* 1))
       (list rc-ok #x10000000 rc-ok #x18000000 rc-ok #x8000000))
(check "GetSystemInfo(1,0,0) == vm-used"
       (list (call-on *t0* #'svc-get-system-info 0 1 0 0) (= (xreg *t0* 1) (vm-used)))
       (list rc-ok t))
(check "GetSystemInfo(2,0,0..1)"
       (list (call-on *t0* #'svc-get-system-info 0 2 0 0) (xreg *t0* 1)
             (call-on *t0* #'svc-get-system-info 0 2 0 1) (xreg *t0* 1))
       (list rc-ok 1 rc-ok #x50))
(check "GetSystemInfo refusals"
       (list (call-on *t0* #'svc-get-system-info 0 0 1 0)
             (call-on *t0* #'svc-get-system-info 0 0 0 9)
             (call-on *t0* #'svc-get-system-info 0 9 0 0))
       (list rc-invalid-handle rc-invalid-combination rc-invalid-enum-value))

(check "GetProcessInfo(self, 0) -> state 2"
       (list (call-on *t0* #'svc-get-process-info 0 #xFFFF8001 0) (xreg *t0* 1))
       (list rc-ok 2))
(check "GetProcessInfo refusals"
       (list (call-on *t0* #'svc-get-process-info 0 #x1234 0)
             (call-on *t0* #'svc-get-process-info 0 #xFFFF8001 9))
       (list rc-invalid-handle rc-invalid-enum-value))

(check "SetProcessActivity + TerminateProcess"
       (list (call-on *t0* #'svc-set-process-activity #xFFFF8001 1)
             *process-activity*
             (call-on *t0* #'svc-set-process-activity #xFFFF8001 0)
             *process-activity*
             (call-on *t0* #'svc-set-process-activity #xFFFF8001 2)
             (call-on *t0* #'svc-terminate-process #xFFFF8001)
             (call-on *t0* #'svc-terminate-process #x1234))
       (list rc-ok 1 rc-ok 0 rc-invalid-enum-value rc-ok rc-invalid-handle))

(let ((rc (call-on *t0* #'svc-create-resource-limit)))
  (let ((rh (wrap 32 (xreg *t0* 1))))
    (check "CreateResourceLimit ok" (list rc (/= rh 0)) (list rc-ok t))
    (check "SetResourceLimitLimitValue & GetResourceLimitLimitValue"
           (list (call-on *t0* #'svc-set-resource-limit-limit-value rh 0 #x200000)
                 (call-on *t0* #'svc-get-resource-limit-limit-value 0 rh 0)
                 (xreg *t0* 1)
                 (call-on *t0* #'svc-set-resource-limit-limit-value rh 0 -1))
           (list rc-ok rc-ok #x200000 rc-out-of-range))
    (handle-close rh)))
(check "SetResourceLimitLimitValue on process reslimit handle -> InvalidState"
       (progn (call-on *t0* #'svc-get-info 0 9 0 0)
              (let ((prh (wrap 32 (xreg *t0* 1))))
                (prog1 (call-on *t0* #'svc-set-resource-limit-limit-value prh 0 #x1000)
                  (handle-close prh))))
       rc-invalid-state)

(let ((rc (call-on *t0* #'svc-create-interrupt-event 0 42 1)))
  (let ((ih (wrap 32 (xreg *t0* 1))))
    (check "CreateInterruptEvent ok + refusals"
           (list rc (/= ih 0)
                 (call-on *t0* #'svc-create-interrupt-event 0 -1 0)
                 (call-on *t0* #'svc-create-interrupt-event 0 1 2))
           (list rc-ok t rc-invalid-enum-value rc-invalid-enum-value))
    (handle-close ih)))

(check "ReadWriteRegister & SleepSystem"
       (list (call-on *t0* #'svc-read-write-register 0 #x70000000 #xF #x5)
             (wrap 32 (xreg *t0* 1))
             (progn (svc-sleep-system (cpu *t0*)) 1))
       (list rc-ok 0 1))

;; Wave 9 kernel SVC checks: ReadWriteRegister RMW + alignment, CreateInterruptEvent active uniqueness + signal,
;; QueryIoMapping apertures, and CreateSharedMemory (0x50) lifecycle.
(check "ReadWriteRegister unaligned + RMW sequence"
       (list (call-on *t0* #'svc-read-write-register 0 #x70000002 #xF #x1)
             (call-on *t0* #'svc-read-write-register 0 #x70000000 #xF0 #x30)
             (wrap 32 (xreg *t0* 1))
             (call-on *t0* #'svc-read-write-register 0 #x70000000 0 0)
             (wrap 32 (xreg *t0* 1)))
       (list rc-invalid-address rc-ok #x5 rc-ok #x35))

(let ((rc (call-on *t0* #'svc-create-interrupt-event 0 77 0)))
  (let ((ih (wrap 32 (xreg *t0* 1))))
    (check "CreateInterruptEvent dup Busy, signal & re-register after close"
           (list rc
                 (call-on *t0* #'svc-create-interrupt-event 0 77 0)
                 (irq-event-signal 77)
                 (call-on *t0* #'svc-reset-signal ih)
                 (progn (handle-close ih)
                        (let ((rc2 (call-on *t0* #'svc-create-interrupt-event 0 77 0)))
                          (when (= rc2 rc-ok) (handle-close (wrap 32 (xreg *t0* 1))))
                          rc2)))
           (list rc-ok rc-busy 1 rc-ok rc-ok))))

(check "QueryIoMapping IRAM/MMIO + refusals"
       (list (call-on *t0* #'svc-query-io-mapping 0 0 #x70006001 #x1000)
             (call-on *t0* #'svc-query-io-mapping 0 0 #x70006000 #x100)
             (call-on *t0* #'svc-query-io-mapping 0 0 #x10000000 #x1000)
             (call-on *t0* #'svc-query-io-mapping 0 0 #x70006000 #x1000)
             (> (xreg *t0* 1) +kern-region-base+)
             (xreg *t0* 2)
             (call-on *t0* #'svc-query-io-mapping 0 0 #x40000000 #x1000)
             (xreg *t0* 2))
       (list rc-invalid-address rc-invalid-size rc-not-found rc-ok t #x1000 rc-ok #x1000))

(check "CreateSharedMemory refusals"
       (list (call-on *t0* #'svc-create-shared-memory 0 0 perm-rw perm-r)
             (call-on *t0* #'svc-create-shared-memory 0 #x1000 perm-w perm-r)
             (call-on *t0* #'svc-create-shared-memory 0 #x1000 perm-rw perm-w))
       (list rc-invalid-size rc-invalid-new-memory-permission rc-invalid-new-memory-permission))
(let ((rc (call-on *t0* #'svc-create-shared-memory 0 #x1000 perm-rw perm-dontcare)))
  (let ((sh (wrap 32 (xreg *t0* 1))))
    (check "CreateSharedMemory + MapSharedMemory + UnmapSharedMemory"
           (list rc
                 (/= sh 0)
                 (call-on *t0* #'svc-map-shared-memory sh +unsafe0+ #x1000 perm-rw)
                 (progn (ww32 +unsafe0+ #xCAFE1234) (wr32 +unsafe0+))
                 (call-on *t0* #'svc-unmap-shared-memory sh +unsafe0+ #x1000))
           (list rc-ok t rc-ok #xCAFE1234 rc-ok))
    (handle-close sh)))

(format t "~%---- Unsafe Physical Memory, Insecure Memory & QueryProcessMemory ----~%")
(check "SetUnsafeLimit alignment + set"
       (list (call-on *t0* #'svc-set-unsafe-limit #x123)
             (call-on *t0* #'svc-set-unsafe-limit #x2000))
       (list rc-invalid-size rc-ok))
(check "MapPhysicalMemoryUnsafe heap/stack overlap + limit + map + QueryProcessMemory + unmap"
       (list (call-on *t0* #'svc-map-physical-memory-unsafe #x1100000000 #x1000)
             (call-on *t0* #'svc-map-physical-memory-unsafe (aspace-stack-base) #x1000)
             (call-on *t0* #'svc-map-physical-memory-unsafe +unsafe0+ #x4000)
             (call-on *t0* #'svc-map-physical-memory-unsafe +unsafe0+ #x2000)
             (call-on *t0* #'svc-query-process-memory +meminfo+ 0 #xFFFF8001 +unsafe0+)
             (wr64 +meminfo+) (wr64 (+ +meminfo+ 8)) (wr32 (+ +meminfo+ 16)) (wr32 (+ +meminfo+ 24))
             (call-on *t0* #'svc-unmap-physical-memory-unsafe +unsafe0+ #x2000)
             *phys-unsafe-mapped*)
       (list rc-invalid-memory-region rc-invalid-memory-region rc-limit-reached rc-ok
             rc-ok +unsafe0+ #x2000 (logand ms-normal #xFF) perm-rw
             rc-ok 0))
(check "MapInsecureMemory + UnmapInsecureMemory"
       (list (call-on *t0* #'svc-map-insecure-memory #x100000000 #x1000)
             (call-on *t0* #'svc-map-insecure-memory +insec0+ #x1000)
             (call-on *t0* #'svc-query-process-memory +meminfo+ 0 #xFFFF8001 +insec0+)
             (wr32 (+ +meminfo+ 16))
             (call-on *t0* #'svc-unmap-insecure-memory +insec0+ #x1000)
             (call-on *t0* #'svc-unmap-insecure-memory +insec0+ #x1000))
       (list rc-invalid-memory-region rc-ok rc-ok (logand ms-normal #xFF) rc-ok rc-invalid-current-memory))

(format t "~%---- Light Sessions, Named Ports & SendAsyncRequestWithUserBuffer ----~%")
(put-cstr +pname+ "test:p")
(let ((rc (call-on *t0* #'svc-manage-named-port 0 +pname+ 2)))
  (let ((ph (wrap 32 (xreg *t0* 1))))
    (check "ManageNamedPort ok + dup Busy + max_sessions<=0"
           (list rc (/= ph 0)
                 (call-on *t0* #'svc-manage-named-port 0 +pname+ 2)
                 (call-on *t0* #'svc-manage-named-port 0 +pname+ 0))
           (list rc-ok t rc-busy rc-out-of-range))
    (handle-close ph)
    (let ((rc2 (call-on *t0* #'svc-manage-named-port 0 +pname+ 2)))
      (let ((ph2 (wrap 32 (xreg *t0* 1))))
        (check "ManageNamedPort re-register after close" rc2 rc-ok)
        (handle-close ph2)))))

;; Light session round-trip
(call-on *t0* #'svc-create-session 0 0 1 0)
(let ((lsh (wrap 32 (xreg *t0* 1)))
      (lch (wrap 32 (xreg *t0* 2))))
  (loop for i from 1 to 7 do (set-xreg *t0* i (+ #x100 i)))
  (let ((s-rc (call-on *t0* #'svc-send-sync-request-light lch)))
    (loop for i from 1 to 7 do (set-xreg *t1* i 0))
    (let ((r-rc (call-on *t1* #'svc-reply-and-receive-light lsh)))
      (check "Light session server receives X1..X7"
             (list s-rc r-rc (xreg *t1* 1) (xreg *t1* 7))
             (list rc-ok rc-ok #x101 #x107))
      (loop for i from 1 to 7 do (set-xreg *t1* i (+ #x200 i)))
      (let ((r-rc2 (call-on *t1* #'svc-reply-and-receive-light lsh)))
        (check "Light session reply delivered to client X1..X7"
               (list r-rc2 (xreg *t0* 1) (xreg *t0* 7))
               (list rc-ok #x201 #x207)))))
  (handle-close lsh)
  (handle-close lch))

;; SendAsyncRequestWithUserBuffer
(call-on *t0* #'svc-create-session 0 0 0 0)
(let ((sh (wrap 32 (xreg *t0* 1)))
      (ch (wrap 32 (xreg *t0* 2))))
  (let ((rc (call-on *t0* #'svc-send-async-request-with-user-buffer 0 +ubuf+ #x1000 ch)))
    (let ((eh (wrap 32 (xreg *t0* 1))))
      (check "SendAsyncRequestWithUserBuffer ok & valid event"
             (list rc (/= eh 0) (call-on *t0* #'svc-reset-signal eh))
             (list rc-ok t rc-ok))
      (handle-close eh)))
  (handle-close sh)
  (handle-close ch))

(format t "~%---- Wave 11 Kernel SVCs (QueryPhysicalAddress, DeviceAddressSpace, GetProcessList, SMC) ----~%")
(check "QueryPhysicalAddress mapped + unmapped refusal"
       (list (call-on *t0* #'svc-query-physical-address 0 +handles+)
             (/= (xreg *t0* 1) 0)
             (xreg *t0* 2)
             (xreg *t0* 3)
             (call-on *t0* #'svc-query-physical-address 0 #x12340000))
       (list rc-ok t +handles+ #x3000 rc-invalid-current-memory))

(let ((rc (call-on *t0* #'svc-create-device-address-space 0 #x100000 #x100000)))
  (let ((dh (wrap 32 (xreg *t0* 1))))
    (check "CreateDeviceAddressSpace + Attach/Detach"
           (list rc (/= dh 0)
                 (call-on *t0* #'svc-attach-device-address-space 9 dh)
                 (call-on *t0* #'svc-attach-device-address-space 9 dh)
                 (call-on *t0* #'svc-detach-device-address-space 9 dh)
                 (call-on *t0* #'svc-detach-device-address-space 9 dh))
           (list rc-ok t rc-ok rc-busy rc-ok rc-not-found))
    (check "MapDeviceAddressSpaceAligned + overlap + Force + Unmap"
           (list (call-on *t0* #'svc-map-device-address-space-aligned dh #xFFFF8001 +handles+ #x1000 #x110000 3)
                 (call-on *t0* #'svc-map-device-address-space-aligned dh #xFFFF8001 +handles+ #x1000 #x110000 3)
                 (call-on *t0* #'svc-map-device-address-space-by-force dh #xFFFF8001 +handles+ #x1000 #x110000 1)
                 (call-on *t0* #'svc-map-device-address-space-aligned dh #xFFFF8001 #x12340000 #x1000 #x120000 3)
                 (call-on *t0* #'svc-unmap-device-address-space dh #xFFFF8001 +handles+ #x1000 #x110000)
                 (call-on *t0* #'svc-unmap-device-address-space dh #xFFFF8001 +handles+ #x1000 #x110000)
                 (call-on *t0* #'svc-unmap-device-address-space dh #xFFFF8001 +handles+ #x1000 #x110000))
           (list rc-ok rc-invalid-memory-region rc-ok rc-invalid-current-memory rc-ok rc-ok rc-invalid-current-memory))
    (handle-close dh)))

(check "GetProcessList returns PID 0x51"
       (list (call-on *t0* #'svc-get-process-list 0 +meminfo+ 4)
             (xreg *t0* 1)
             (wr64 +meminfo+)
             (call-on *t0* #'svc-get-process-list 0 +meminfo+ -1)
             (call-on *t0* #'svc-get-process-list 0 +meminfo+ #x10001))
       (list rc-ok 1 #x51 rc-out-of-range rc-out-of-range))
(check "GetThreadList count/wrap refusals"
       (list (call-on *t0* #'svc-get-thread-list 0 +meminfo+ -1 0)
             (call-on *t0* #'svc-get-thread-list 0 +meminfo+ #x10001 0)
             (call-on *t0* #'svc-get-thread-list 0 #xFFFFFFFFFFFFFFF8 2 0))
       (list rc-out-of-range rc-out-of-range rc-invalid-pointer))

(check "CallSecureMonitor smcGetConfig + smcGetRandomBytes + unknown"
       (list (progn (set-xreg *t0* 0 #xC3000002) (set-xreg *t0* 1 65000)
                    (svc-call-secure-monitor (cpu *t0*))
                    (list (xreg *t0* 0) (xreg *t0* 1)))
             (progn (set-xreg *t0* 0 #xC3000006) (set-xreg *t0* 1 16)
                    (svc-call-secure-monitor (cpu *t0*))
                    (list (xreg *t0* 0) (/= (xreg *t0* 1) 0) (/= (xreg *t0* 2) 0) (xreg *t0* 3)))
             (progn (set-xreg *t0* 0 #xC300FFFF)
                    (svc-call-secure-monitor (cpu *t0*))
                    (xreg *t0* 0)))
       '((0 #x01090000) (0 t t 0) 1))

;;; ---- 2. Loader batch (MOD0 init/fini arrays, ABS32, weak/hidden sym, NSO overlap) ----
(in-package :os.horizon)

(defun b-check (what got want)
  (format t "~A: ~S~:[  WRONG, want ~S~;~]~%" what got (equal got want) want)
  (unless (equal got want) (incf os.horizon.kernel::*fails*)))

(defun st-w32 (base off v)
  (mem-write 32 (+ base off) (logand v #xFFFFFFFF)))
(defun st-w64 (base off v)
  (mem-write 32 (+ base off) (logand v #xFFFFFFFF))
  (mem-write 32 (+ base (+ off 4)) (logand (ash v -32) #xFFFFFFFF)))
(defun st-cstr (base off s)
  (dotimes (i (length s)) (mem-write 8 (+ base off i) (char-code (char s i))))
  (mem-write 8 (+ base off (length s)) 0))

(format t "~%---- Loader Batch (NSO overlap, MOD0 arrays, ABS32, symbol visibility/weak) ----~%")
(stage-reset)
;; Synthetic NSO with overlapping .ro and .text segments -> must be rejected as fmt-e-format
(let ((f (stage-alloc #x200)))
  (st-w32 f 0 #x304F534E) ; "NSO0"
  ;; text: file_off=0x100, mem_off=0x0, size=0x2000, file_size=0
  (st-w32 f #x10 #x100) (st-w32 f #x14 0) (st-w32 f #x18 #x2000) (st-w32 f #x60 0)
  ;; ro: file_off=0x100, mem_off=0x1000 (overlaps text!), size=0x1000
  (st-w32 f #x20 #x100) (st-w32 f #x24 #x1000) (st-w32 f #x28 #x1000) (st-w32 f #x64 0)
  ;; data: file_off=0x100, mem_off=0x3000, size=0x1000
  (st-w32 f #x30 #x100) (st-w32 f #x34 #x3000) (st-w32 f #x38 #x1000) (st-w32 f #x68 0)
  (b-check "nso-load overlapping segments rejected"
           (nso-load f #x200 0 0) fmt-e-format))

;; Synthetic module in memory for MOD0 init/fini array + relocate-all (ABS32 + hidden + weak)
(let ((base +code-base+)
      (m 0))
  (os.horizon.kernel::vm-reset)
  (os.horizon.kernel::vm-change base #x10000 7 os.horizon.kernel::ms-code 7 0 0)
  (dotimes (i #x400) (ww32 (+ base (* i 4)) 0))
  (setq *mod-count* 1 *mod-next* (+ base #x10000))
  (setf (aref *mod-base* m) base
        (aref *mod-size* m) #x8000
        (aref *mod-text* m) 0 (aref *mod-text-size* m) #x2000
        (aref *mod-ro* m) #x2000 (aref *mod-ro-size* m) #x2000
        (aref *mod-data* m) #x4000 (aref *mod-data-size* m) #x4000
        (aref *mod-bss* m) #x5000)
  ;; Put tiny A64 routines that write distinct markers to [base + 0x4800]:
  ;; fn0 at base+0x100: MOV W9, #1; ADD X10, XZR, ... wait use simple:
  ;; STP/STR relative or load X10, [PC+#16]; STR W9, [X10]; RET
  ;; Actually simpler: X19.. are arbitrary; let's just write distinct bytes using X16=base+0x4800
  ;; MOVZ X16, #0x4800; MOVK X16, #0x0800, LSL #16 -> #xD2890010, #xF2A10010
  ;; init0 (+0x100): W9=0x11 -> STR W9, [X16, #0]; RET
  (ww32 (+ base #x100) #xD2890010) ; MOVZ X16, #0x4800
  (ww32 (+ base #x104) #xF2A10010) ; MOVK X16, #0x0800, LSL #16
  (ww32 (+ base #x108) #x52800229) ; MOVZ W9, #0x11
  (ww32 (+ base #x10C) #xB9000209) ; STR W9, [X16, #0]
  (ww32 (+ base #x110) #xD65F03C0) ; RET
  ;; init1 (+0x120): W9=0x22 -> STR W9, [X16, #4]; RET
  (ww32 (+ base #x120) #xD2890010)
  (ww32 (+ base #x124) #xF2A10010)
  (ww32 (+ base #x128) #x52800449) ; MOVZ W9, #0x22
  (ww32 (+ base #x12C) #xB9000609) ; STR W9, [X16, #4]
  (ww32 (+ base #x130) #xD65F03C0) ; RET
  ;; fini0 (+0x140): W9=0x33 -> STR W9, [X16, #8]; RET
  (ww32 (+ base #x140) #xD2890010)
  (ww32 (+ base #x144) #xF2A10010)
  (ww32 (+ base #x148) #x52800669) ; MOVZ W9, #0x33
  (ww32 (+ base #x14C) #xB9000A09) ; STR W9, [X16, #8]
  (ww32 (+ base #x150) #xD65F03C0) ; RET
  ;; Entry at base+0x180 (nn::init::Start(h, base, ready=X2, init=X3, fini=X4)):
  ;; STP X19, X30, [SP, #-16]!; MOV X19, X4; BLR X3; BLR X19; SVC #7
  (ww32 (+ base #x180) #xA9BF7BF3) ; STP X19, X30, [SP, #-16]!
  (ww32 (+ base #x184) #xAA0403F3) ; MOV X19, X4
  (ww32 (+ base #x188) #xD63F0060) ; BLR X3
  (ww32 (+ base #x18C) #xD63F0260) ; BLR X19
  (ww32 (+ base #x190) #xD40000E1) ; SVC #7
  ;; init_array at base+0x4100 (2 pointers: 0x100, 0x120)
  (ww64 (+ base #x4100) (+ base #x100))
  (ww64 (+ base #x4108) (+ base #x120))
  ;; fini_array at base+0x4120 (1 pointer: 0x140)
  (ww64 (+ base #x4120) (+ base #x140))

  ;; Strtab at base+0x2200: "\0hidden_sym\0weak_missing\0glob_ok\0"
  (let ((st (+ base #x2200)))
    (ww8 st 0)
    (loop for c across "hidden_sym" for i from 1 do (ww8 (+ st i) (char-code c)))
    (ww8 (+ st 11) 0)
    (loop for c across "weak_missing" for i from 12 do (ww8 (+ st i) (char-code c)))
    (ww8 (+ st 24) 0)
    (loop for c across "glob_ok" for i from 25 do (ww8 (+ st i) (char-code c)))
    (ww8 (+ st 32) 0))

  ;; Symtab at base+0x2300 (4 entries * 24 bytes):
  ;; sym 0: null
  ;; sym 1: "hidden_sym" (st_name=1, st_info=STB_GLOBAL(1)<<4|STT_FUNC(2)=0x12, st_other=2 (STV_HIDDEN), st_shndx=1, st_value=0x100)
  (let ((sy (+ base #x2300)))
    (ww32 (+ sy 24) 1) (ww8 (+ sy 28) #x12) (ww8 (+ sy 29) 2) (ww8 (+ sy 30) 1) (ww8 (+ sy 31) 0) (ww64 (+ sy 32) #x100)
    ;; sym 2: "weak_missing" (st_name=12, st_info=STB_WEAK(2)<<4=0x20, st_shndx=0, st_value=0)
    (ww32 (+ sy 48) 12) (ww8 (+ sy 52) #x20) (ww8 (+ sy 53) 0) (ww8 (+ sy 54) 0) (ww8 (+ sy 55) 0) (ww64 (+ sy 56) 0)
    ;; sym 3: "glob_ok" (st_name=25, st_info=0x12, st_other=0, st_shndx=1, st_value=0x1234)
    (ww32 (+ sy 72) 25) (ww8 (+ sy 76) #x12) (ww8 (+ sy 77) 0) (ww8 (+ sy 78) 1) (ww8 (+ sy 79) 0) (ww64 (+ sy 80) #x1234))

  ;; DT_HASH at base+0x2400: nbucket=1, nchain=4 -> *mod-nsyms* = 4
  (ww32 (+ base #x2400) 1)
  (ww32 (+ base #x2404) 4)

  ;; RELA at base+0x2500 (2 entries * 24 bytes):
  ;; rela 0: offset=0x4400, info=(sym 3 << 32) | 258 (R_AARCH64_ABS32), addend=0x10
  ;; rela 1: offset=0x4408, info=(sym 2 << 32) | 257 (R_AARCH64_ABS64), addend=0 (weak undefined!)
  (let ((ra (+ base #x2500)))
    (ww64 ra #x4400) (ww64 (+ ra 8) (logior (ash 3 32) +r-abs32+)) (ww64 (+ ra 16) #x10)
    (ww64 (+ ra 24) #x4408) (ww64 (+ ra 32) (logior (ash 2 32) 257)) (ww64 (+ ra 40) 0))

  ;; .dynamic at base+0x2600
  (let ((d (+ base #x2600)))
    (ww64 d 4)  (ww64 (+ d 8) #x2400)     ; DT_HASH
    (ww64 (+ d 16) 5) (ww64 (+ d 24) #x2200) ; DT_STRTAB
    (ww64 (+ d 32) 6) (ww64 (+ d 40) #x2300) ; DT_SYMTAB
    (ww64 (+ d 48) 7) (ww64 (+ d 56) #x2500) ; DT_RELA
    (ww64 (+ d 64) 8) (ww64 (+ d 72) 48)     ; DT_RELASZ
    (ww64 (+ d 80) 25) (ww64 (+ d 88) #x4100) ; DT_INIT_ARRAY
    (ww64 (+ d 96) 27) (ww64 (+ d 104) 16)    ; DT_INIT_ARRAYSZ
    (ww64 (+ d 112) 26) (ww64 (+ d 120) #x4120) ; DT_FINI_ARRAY
    (ww64 (+ d 128) 28) (ww64 (+ d 136) 8)    ; DT_FINI_ARRAYSZ
    (ww64 (+ d 144) 0) (ww64 (+ d 152) 0))

  ;; MOD0 at base+0x4 (pointed to by header offset at base+0x4 = 0x10 -> mod0 at base+0x10)
  (ww32 (+ base #x4) #x10)
  (let ((p (+ base #x10)))
    (ww32 p #x30444F4D)           ; "MOD0"
    (ww32 (+ p 4) #x25F0)         ; dynamic_off from MOD0 (0x10 + 0x25F0 = 0x2600)
    (ww32 (+ p 8) #x5000)         ; bss_start
    (ww32 (+ p 12) #x5100))       ; bss_end

  (b-check "mod0-read success + init/fini arrays parsed"
           (list (mod0-read m)
                 (aref *mod-nsyms* m)
                 (aref *mod-init-array* m)
                 (aref *mod-init-arraysz* m)
                 (aref *mod-fini-array* m)
                 (aref *mod-fini-arraysz* m))
           (list fmt-ok 4 #x4100 16 #x4120 8))

  ;; Test symbol visibility: hidden_sym invisible in module 1, resolved in self=0 via symbol-find-in & symbol-value-of
  (let ((hname (+ base #x2201))
        (gname (+ base #x2219)))
    (b-check "st_other STV_HIDDEN visibility across vs inside module"
             (list (symbol-find-in 1 hname)
                   (= (symbol-find-in 0 hname) (+ base #x100))
                   (= (symbol-value-of 0 1) (+ base #x100))
                   (= (symbol-find-in 0 gname) (+ base #x1234)))
             (list 0 t t t)))

  ;; Test relocate-all: ABS32 writes (base + 0x1234 + 0x10) lower 32 bits, weak undefined keeps unresolved=0
  (relocate-all)
  (b-check "relocate-all ABS32 + weak undefined"
           (list *rel-abs* *rel-unresolved* *rel-unknown*
                 (= (wr32 (+ base #x4400)) (ldb (byte 32 0) (+ base #x1244))))
           (list 2 0 0 t))

  ;; Test bootstrap-no-rtld: builds trampoline invoking init0, init1, Start, fini0 -> svc #7
  (b-check "bootstrap-no-rtld ok" (bootstrap-no-rtld (+ base #x180)) fmt-ok)
  (let ((cpu (make-a64)))
    (setf (a64-pc cpu) *program-entry*
          (aref (a64-x cpu) 31) #x4000000000)
    (a64-run cpu 0 10000)
    (b-check "bootstrap-no-rtld ran init_array[0..1], fini_array[0], svc #7"
             (list (wr32 (+ base #x4800))
                   (wr32 (+ base #x4804))
                   (wr32 (+ base #x4808))
                   (a64-exc cpu))
             (list #x11 #x22 #x33 +exc-syscall+)))

  ;; Test nro-assets rejects 64-bit wrap in NACP/RomFS offset+size
  (let* ((top *stage-top*)
         (f (stage-alloc #x100)))
    (dotimes (i #x100) (mem-write 8 (+ f i) 0))
    ;; NRO image size = #x80 at #x18; ASET magic at #x80
    (mem-write 32 (+ f #x18) (bswap 32 #x80))
    (mem-write 8 (+ f #x80) (char-code #\A))
    (mem-write 8 (+ f #x81) (char-code #\S))
    (mem-write 8 (+ f #x82) (char-code #\E))
    (mem-write 8 (+ f #x83) (char-code #\T))
    ;; NACP off = #xFFFFFFFFFFFFF000, len = #x2000; RomFS off = #xFFFFFFFFFFFFF000, len = #x2000
    (mem-write 32 (+ f #x80 #x18) (bswap 32 #xFFFFF000))
    (mem-write 32 (+ f #x80 #x1C) (bswap 32 #xFFFFFFFF))
    (mem-write 32 (+ f #x80 #x20) (bswap 32 #x2000))
    (mem-write 32 (+ f #x80 #x28) (bswap 32 #xFFFFF000))
    (mem-write 32 (+ f #x80 #x2C) (bswap 32 #xFFFFFFFF))
    (mem-write 32 (+ f #x80 #x30) (bswap 32 #x2000))
    (nro-assets f #x100 0 0)
    (setq *stage-top* top)
    (b-check "nro-assets rejects wrapping NACP/RomFS bounds"
             (list *nro-nacp-size* *nro-romfs-size*)
             (list 0 0)))

  ;; Test nso-load rolls back *mod-count* and *mod-next* on SHA-256 mismatch
  (let* ((top *stage-top*)
         (f (stage-alloc #x110))
         (cnt0 *mod-count*)
         (nxt0 *mod-next*))
    (dotimes (i #x110) (mem-write 8 (+ f i) 0))
    (mem-write 8 (+ f 0) (char-code #\N))
    (mem-write 8 (+ f 1) (char-code #\S))
    (mem-write 8 (+ f 2) (char-code #\O))
    (mem-write 8 (+ f 3) (char-code #\0))
    (mem-write 32 (+ f #x0C) (bswap 32 #x08)) ; bit 3 = text hash check
    (mem-write 32 (+ f #x10) (bswap 32 #x100)) ; text foff
    (mem-write 32 (+ f #x14) (bswap 32 0))     ; text moff
    (mem-write 32 (+ f #x18) (bswap 32 #x10))  ; text size
    (let ((rc (nso-load f #x110 0 0)))
      (setq *stage-top* top)
      (b-check "nso-load bad hash rolls back module slot"
               (list rc (= *mod-count* cnt0) (= *mod-next* nxt0))
               (list fmt-e-format t t)))))

;;; ---- 3. Filesystem batch (fss-save-path SaveDataAttribute + negative host-fs-read) ----
(in-package :os.horizon.fs)

(defun fs-check (what got want)
  (format t "~A: ~S~:[  WRONG, want ~S~;~]~%" what got (equal got want) want)
  (unless (equal got want) (incf os.horizon.kernel::*fails*)))

(format t "~%---- Filesystem Batch (SaveDataAttribute program_id / system_save_data_id) ----~%")
(stage-reset)
(let ((attr #x06103000)
      (buf (stage-alloc root-max)))
  (os.horizon.kernel::vm-change attr #x1000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw os.horizon.kernel::ma-all 0)
  (dotimes (i 16) (ww32 (+ attr (* i 4)) 0))
  ;; Case A: system save (kind=0) with explicit system_save_data_id at attr+0x18
  (ww64 (+ attr #x18) #x8000000000000120)
  (let* ((len0 (fss-save-path buf 0 attr 0))
         (s0 (coerce (loop for i below len0 collect (code-char (mem-read 8 (+ buf i)))) 'string)))
    (fs-check "fss-save-path system_save_data_id" s0 "/nx/save/8000000000000120/system"))
  ;; Case B: account save (kind=1) with explicit program_id at attr+0x00 and uid at attr+0x08..0x17
  (dotimes (i 16) (ww32 (+ attr (* i 4)) 0))
  (ww64 (+ attr #x00) #x0100AABB00001000)
  (ww64 (+ attr #x08) #x1122334455667788)
  (ww64 (+ attr #x10) #x99AABBCCDDEEFF00)
  (let* ((len1 (fss-save-path buf 1 attr 0))
         (s1 (coerce (loop for i below len1 collect (code-char (mem-read 8 (+ buf i)))) 'string)))
    (fs-check "fss-save-path explicit program_id + uid" s1
              "/nx/save/0100aabb00001000/user.112233445566778899aabbccddeeff00")))

(in-package :os.horizon.kernel)
(format t "~%~:[FAIL~;PASS~]~%" (= *fails* 0))
