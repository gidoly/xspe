;; Horizon's events and shared memory (src/os/horizon/kernel/event.lisp,
;; shmem.lisp): an event a service keeps, its handles, WaitSynchronization
;; on it, ClearEvent and ResetSignal with their refusals, the slot freed
;; with its last reference; a shared memory's handle, MapSharedMemory and
;; UnmapSharedMemory with their refusals and the bytes copied each way (mle,
;; horizon_kobj) or the pages shared (hle, horizon_kobj_hle: hlebuild.lisp
;; first, the shm-alias switch on). The SVCs run on thread 0's registers, as
;; the A64 code calls them. Each line: the call and its result.
(in-package :os.horizon.kernel)

(defconstant +handles+ #x06100000)   ; the handles WaitSynchronization reads
(defconstant +map+ #x10000000)       ; where the program maps the shared memory

(defun cpu0 () (aref *k-cpu* 0))
(defun x (i) (aref (a64-x (cpu0)) i))
(defun call (fn &rest args)
  "run the SVC FN with ARGS in X0.. -> X0, the result"
  (loop for a in args for i from 0 do (setf (aref (a64-x (cpu0)) i) a))
  (funcall fn (cpu0))
  (x 0))

(defun wait-on (hs timeout)
  "WaitSynchronization on the handles HS -> \"result, index\""
  (loop for h in hs for i from 0 do (ww32 (+ +handles+ (* 4 i)) h))
  (setf (aref (a64-x (cpu0)) 1) +handles+ (aref (a64-x (cpu0)) 2) (length hs) (aref (a64-x (cpu0)) 3) timeout)
  (svc-wait-synchronization (cpu0))
  (format nil "~X, index ~D" (x 0) (sext 32 (wrap 32 (x 1)))))

(kernel-reset)
(vm-change +handles+ #x1000 7 ms-normal perm-rw ma-all 0)
(setq *thr-current* 0)

(format t "~%---- events~%")
(defparameter *e* (event-new 0))
(defparameter *h* (event-new-handle *e*))
(defparameter *h2* (event-new-handle *e*))
(format t "event ~D, handles ~X ~X, references ~D~%" *e* *h* *h2* (aref *ev-refs* *e*))
(format t "WaitSynchronization, not signaled, timeout 0: ~A~%" (wait-on (list *h*) 0))
(format t "ResetSignal, not signaled: ~X~%" (call #'svc-reset-signal *h*))
(event-signal *e*)
(format t "signaled: WaitSynchronization ~A~%" (wait-on (list *h2* *h*) 0))
(format t "ClearEvent: ~X, signaled ~S~%" (call #'svc-clear-event *h*) (event-signaled-p *e*))
(event-signal *e*)
(format t "ResetSignal, signaled: ~X, signaled ~S~%" (call #'svc-reset-signal *h2*) (event-signaled-p *e*))
(format t "ClearEvent on a thread's handle: ~X~%" (call #'svc-clear-event (aref *k-handle* 0)))
(format t "ClearEvent on no handle: ~X~%" (call #'svc-clear-event #x1234))
(format t "WaitSynchronization on no handle: ~A~%" (wait-on (list #x1234) 0))
(handle-close *h*)
(handle-close *h2*)
(format t "the handles closed: references ~D~%" (aref *ev-refs* *e*))
(event-unref *e*)
(format t "the service's reference gone: references ~D, a new event takes slot ~D~%"
        (aref *ev-refs* *e*) (event-new 1))
(let ((h (event-give 1)))
  (format t "an event for one handle, signaled: ~A, then closed: ~X~%" (wait-on (list h) 0) (handle-close h)))
;; CreateEvent's two ends (Switchbrew "SVC" 0x45, 0x11, 0x12): SignalEvent takes the writable end only, ClearEvent
;; either end, a wait the readable end only; each handle keeps the event
(let* ((rc (call #'svc-create-event)) (w (x 1)) (r (x 2)) (e (handle-object r handle-event)))
  (format t "CreateEvent: ~X, the writable end's event ~D, the readable end's ~D, references ~D~%"
          rc (handle-object w handle-wevent) e (aref *ev-refs* e))
  (format t "  not signaled: WaitSynchronization ~A~%" (wait-on (list r) 0))
  (format t "  SignalEvent on the readable end: ~X; on the writable end: ~X~%"
          (call #'svc-signal-event r) (call #'svc-signal-event w))
  (format t "  signaled: WaitSynchronization ~A~%" (wait-on (list r) 0))
  (format t "  ClearEvent on the writable end: ~X, signaled ~S~%" (call #'svc-clear-event w) (event-signaled-p e))
  (format t "  WaitSynchronization on the writable end: ~A~%" (wait-on (list w) 0))
  (format t "  ResetSignal on the writable end: ~X~%" (call #'svc-reset-signal w))
  (handle-close r)
  (format t "  the readable end closed: references ~D; SignalEvent then: ~X~%" (aref *ev-refs* e) (call #'svc-signal-event w))
  (handle-close w)
  (format t "  the writable end closed: references ~D; SignalEvent then: ~X~%" (aref *ev-refs* e) (call #'svc-signal-event w)))
(let ((hs (loop for h = (event-give 0) until (= h 0) collect h)))
  (format t "CreateEvent with one handle left: ~X, " (progn (handle-close (car hs)) (call #'svc-create-event)))
  (format t "the handles then: ~D used of ~D~%" (count 1 *h-used*) handle-max)
  (mapc #'handle-close (cdr hs)))
(format t "GetCurrentProcessorNumber on thread 0 of core ~D: ~D~%" (aref *thr-core* 0) (call #'svc-get-current-processor-number))
;; CancelSynchronization ([SCARLETNX] svc.c, cancel_sync; sync.c, svc_wait_sync): a thread that does not wait keeps it,
;; and its next wait that would block answers Cancelled (EC01), index -1; a signaled object or a timeout of 0 comes first
(let ((e (event-new 0)))
  (let ((h (event-new-handle e)))
    (format t "CancelSynchronization on no handle: ~X~%" (call #'svc-cancel-synchronization #x1234))
    (format t "CancelSynchronization of the caller, which does not wait: ~X~%" (call #'svc-cancel-synchronization #xFFFF8000))
    (format t "  a wait with a timeout of 0: ~A~%" (wait-on (list h) 0))
    (format t "  a wait that would block: ~A~%" (wait-on (list h) 1000000))
    (format t "  the next wait, a timeout of 0: ~A~%" (wait-on (list h) 0))
    (call #'svc-cancel-synchronization #xFFFF8000)
    (event-signal e)
    (format t "  through the pseudo-handle, then a signaled event: ~A~%" (wait-on (list h) 1000000))
    (format t "  the cancel kept after it: ~D~%" (aref *k-cancel* 0))
    (setf (aref *k-cancel* 0) 0)
    (handle-close h))
  (event-unref e))
;; the table that the build computes (params.lisp): a device's events at fixed slots from the boot on, which an
;; unref does not free, and a request's events after them, at most one for each handle
(format t "the table: ~D slots, the devices' ~D first; hid's first event ~D kept by hid: references ~D~%"
        event-max +ev-devices+ +ev-hid+ (aref *ev-refs* +ev-hid+))
(event-unref +ev-hid+)
(format t "an unref of a device's event: references ~D~%" (aref *ev-refs* +ev-hid+))
(let ((hs (loop for h = (event-give 0) until (= h 0) collect h)))
  (format t "the handle table full of events: ~D handles, the next event at ~D~%" (length hs) (event-new 0))
  (mapc #'handle-close hs))

(format t "~%---- shared memory~%")
(defparameter *s* (shm-new #x1800 1))      ; two pages' worth, read only for the program
(ww32 (+ (shm-at *s*) #x10) #xCAFEF00D)     ; the service writes before the map
(defparameter *sh* (shm-new-handle *s*))
(format t "shared memory ~D of ~X bytes, handle ~X, at ~X~%" *s* (aref *shm-size* *s*) *sh* (shm-at *s*))
(format t "Map at an address off a page: ~X~%" (call #'svc-map-shared-memory *sh* (+ +map+ 4) #x2000 1))
(format t "Map of size 0: ~X~%" (call #'svc-map-shared-memory *sh* +map+ 0 1))
(format t "Map of a size off a page: ~X~%" (call #'svc-map-shared-memory *sh* +map+ #x1800 1))
(format t "Map that wraps: ~X~%" (call #'svc-map-shared-memory *sh* #xFFFFFFFFFFFFF000 #x2000 1))
(format t "Map with permission W: ~X~%" (call #'svc-map-shared-memory *sh* +map+ #x2000 2))
(format t "Map with permission RW, the object's R: ~X~%" (call #'svc-map-shared-memory *sh* +map+ #x2000 3))
(format t "Map of no handle: ~X~%" (call #'svc-map-shared-memory #x1234 +map+ #x2000 1))
(format t "Map: ~X, at ~X, the word ~X~%" (call #'svc-map-shared-memory *sh* +map+ #x2000 1) (shm-at *s*)
        (wr32 (+ +map+ #x10)))
(format t "Map again: ~X~%" (call #'svc-map-shared-memory *sh* (+ +map+ #x10000) #x2000 1))
(ww32 (+ (shm-at *s*) #x14) #x12345678)    ; the service writes through the mapping
(format t "the program reads ~X~%" (wr32 (+ +map+ #x14)))
(ww32 (+ +map+ #x18) #xABCD1234)             ; the program writes: hle's backing block shows it at once
(format t "the program writes at the mapping; the backing block reads ~X~%" (wr32 (+ (shm-backing *s*) #x18)))
(format t "Unmap where it is not: ~X~%" (call #'svc-unmap-shared-memory *sh* (+ +map+ #x10000) #x2000))
(format t "Unmap: ~X, at ~X, the words ~X ~X~%" (call #'svc-unmap-shared-memory *sh* +map+ #x2000) (shm-at *s*)
        (wr32 (+ (shm-at *s*) #x10)) (wr32 (+ (shm-at *s*) #x14)))
(format t "the unmapped range reads ~X ~X (mle: the bytes copied in stay; hle: zero)~%" (wr32 (+ +map+ #x10))
        (wr32 (+ +map+ #x18)))
(format t "Map with a size of more pages (mapped as its own): ~X~%" (call #'svc-map-shared-memory *sh* +map+ #x4000 1))
(format t "references: ~D; the handle closed: ~X, ~D~%" (aref *shm-refs* *s*) (handle-close *sh*) (aref *shm-refs* *s*))
(let* ((s2 (shm-new #x1000 3))
       (sh2 (shm-new-handle s2))
       (saved-vm *vm-count*))
  (setq *vm-count* vm-max)
  (let ((rc (call #'svc-map-shared-memory sh2 (+ +map+ #x20000) #x1000 3)))
    (setq *vm-count* saved-vm)
    (format t "Map when VM table full: ~X, addr ~X, refs ~D~%" rc (aref *shm-addr* s2) (aref *shm-refs* s2)))
  (handle-close sh2)
  (shm-unref s2))
(format t "a shared memory larger than a small slot, in the large slot: ~D~%" (shm-new (+ #x100000 1) 1))
(format t "another, the large slot taken: ~D; one larger than the large slot: ~D~%" (shm-new (+ #x100000 1) 1)
        (shm-new (+ #x1100000 1) 1))

(format t "~%---- thread and process ids~%")
;; GetThreadId ([SCARLETNX] svc.c, svc_GetThreadId): the ids count from 0x50 in the order the threads come, the
;; pseudo-handle 0xFFFF8000 the caller; GetProcessId (get_process_id): 0x51 for the process or one of its threads
(let* ((a (thread-new 0 0 0 44 0)) (b (thread-new 0 0 0 44 0)) (was *thr-current*) (ev (event-give 0)))
  (format t "GetThreadId of two new threads: ~X ~X, ~X ~X~%" (call #'svc-get-thread-id 0 (aref *k-handle* a)) (x 1)
          (call #'svc-get-thread-id 0 (aref *k-handle* b)) (x 1))
  (setq *thr-current* b)
  (format t "GetThreadId of the caller (the second): ~X ~X~%" (call #'svc-get-thread-id 0 #xFFFF8000) (x 1))
  (setq *thr-current* was)
  (format t "GetThreadId of an event's handle: ~X; of no handle: ~X~%" (call #'svc-get-thread-id 0 ev)
          (call #'svc-get-thread-id 0 #x1234))
  (format t "GetProcessId of the process: ~X ~X; of the caller: ~X ~X; of a thread's handle: ~X ~X~%"
          (call #'svc-get-process-id 0 #xFFFF8001) (x 1) (call #'svc-get-process-id 0 #xFFFF8000) (x 1)
          (call #'svc-get-process-id 0 (aref *k-handle* a)) (x 1))
  (format t "GetProcessId of an event's handle: ~X; of no handle: ~X~%" (call #'svc-get-process-id 0 ev)
          (call #'svc-get-process-id 0 #x1234)))
(format t "FlushDataCache: ~X~%" (call #'svc-flush-data-cache #x10000000 #x1000))

;; TLS own handle at 0x110 ([SCARLETNX] thread.c, kthread_set_own_handle): main thread, CreateThread, slot reuse
(kernel-reset)
(vm-boot +code-base+)
(let ((mh (kernel-boot #x08000000 0 #x07000000 44 0)))
  (setq *thr-current* (thread-handle mh))
  (os-setup *thr-current*)
  (format t "main thread TLS 0x110 holds own handle: ~S ~S~%"
          (/= mh 0) (= (wr32 (+ (a64-tpidrro (cpu0)) +tls-own-handle+)) mh))
  (let* ((rc (call #'svc-create-thread 0 #x08000100 0 #x07100000 44 0))
         (ch (wrap 32 (x 1)))
         (slot (thread-handle ch)))
    (os-setup slot)
    (format t "CreateThread TLS 0x110 holds child handle: ~X ~S ~S~%"
            rc (/= ch mh) (= (wr32 (+ (a64-tpidrro (aref *k-cpu* slot)) +tls-own-handle+)) ch))
    (thread-exit slot)
    (handle-close ch)
    (let* ((rc2 (call #'svc-create-thread 0 #x08000200 0 #x07200000 44 0))
           (ch2 (wrap 32 (x 1)))
           (slot2 (thread-handle ch2)))
      (os-setup slot2)
      (format t "reused slot TLS 0x110 updates to new handle: ~X ~S ~S~%"
              rc2 (/= ch2 ch) (= (wr32 (+ (a64-tpidrro (aref *k-cpu* slot2)) +tls-own-handle+)) ch2)))))
