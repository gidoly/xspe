;; nvdrv (src/os/horizon/service/nvdrv.lisp, nvmem.lisp) through sm, with the cases and values of ScarletNX's
;; tests/nvdrv_service.c at 6954af42 ([SCARLETNX]): each "ok" line checks what ScarletNX's test checks there, named
;; by its function. Where ScarletNX's test has stand-ins for the GPU, the channels of src/dev/gpu/nvgpu run here, and
;; the lines say what they did. Then the blocking waits and the syncpoint limit. In an mle build (horizon_nvdrv, no
;; build model) a submission runs the GPU before the reply, and a blocking wait parks the request in the kernel; in
;; an hle build (horizon_nvdrv_hle, hlebuild.lisp first) the GPU thread runs the submissions (its turn here as the
;; deterministic mode's, before a pick), and a blocking wait is answered Timeout at once.
(in-package :os.horizon.ipc)

(defconstant +in+ (+ +buf+ #x1000))
(defconstant +out+ (+ +buf+ #x3000))
(defconstant +x+ (+ +buf+ #x5000))
(defun put (off v) (ww32 (+ +in+ off) v))
(defun put64 (off v) (ww64 (+ +in+ off) v))
(defun got (off) (wr32 (+ +out+ off)))
(defun got64 (off) (wr64 (+ +out+ off)))
(defun clear-in (n) (dotimes (i n) (ww8 (+ +in+ i) 0)))
(defun bfill (a n v) (dotimes (i n) (ww8 (+ a i) v)))

(defparameter *test-h1x-wrote-n* 0)
(defparameter *test-h1x-wrote-va0* 0)
(defparameter *test-h1x-wrote-sz0* 0)
(defparameter *test-h1x-wrote-va1* 0)
(defparameter *test-h1x-wrote-sz1* 0)

(defun dev.gpu.nvgpu:mx-cpu-mem-wrote (cpu-va bytes)
  (declare (type (unsigned-byte 64) cpu-va bytes))
  (cond ((= *test-h1x-wrote-n* 0)
         (setq *test-h1x-wrote-va0* cpu-va *test-h1x-wrote-sz0* bytes))
        ((= *test-h1x-wrote-n* 1)
         (setq *test-h1x-wrote-va1* cpu-va *test-h1x-wrote-sz1* bytes)))
  (setq *test-h1x-wrote-n* (+ *test-h1x-wrote-n* 1))
  nil)

(boot)
(defparameter *nv* (open-service "nvdrv"))

(defun nv-open (path)
  (put-string +x+ path 64)
  (request 4 0 '() :a (list (list +x+ (length path))))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (list (reply32 0) (reply32 1)))
;; Ioctl (1) with N bytes in and out -> the NvError; Ioctl2 (11) with a second input, Ioctl3 (12) a second output.
;; Each AutoSelect buffer goes as the SDK sends it: in the A or B list, and an empty X descriptor beside each input.
(defun io (fd req n &key (cmd 1) (x 0) (xn 0) (nout n))
  (request 4 cmd (list fd req)
           :x (loop for i below (if (= cmd 11) 2 1) collect (list 0 0 i))
           :a (append (list (list +in+ n)) (when (= cmd 11) (list (list x xn))))
           :b (append (list (list +out+ nout)) (when (= cmd 12) (list (list x xn)))))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (reply32 0))
(defun nv-close (fd)
  (request 4 2 (list fd))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (reply32 0))
(defun query (fd id)
  (request 4 4 (list fd id))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (list (reply32 0) (if (first *handles*) 1 0)))

(format t "~%---- Open: the devices, another path~%")
(defparameter *nvmap* (first (nv-open "/dev/nvmap")))
(defparameter *as* (first (nv-open "/dev/nvhost-as-gpu")))
(defparameter *ctrl* (first (nv-open "/dev/nvhost-ctrl")))
(defparameter *ctrlgpu* (first (nv-open "/dev/nvhost-ctrl-gpu")))
(defparameter *gpu* (first (nv-open "/dev/nvhost-gpu")))
(check "fds 1 to 5, each its device" (list *nvmap* *as* *ctrl* *ctrlgpu* *gpu*
                                          (loop for fd from 1 to 5 collect (aref os.horizon.service::*nvf-dev* fd)))
       '(1 2 3 4 5 (1 2 3 4 5)))
(check "another path opens, its ioctls answered with success" (let ((fd (first (nv-open "/dev/nvhost-foo"))))
                                                                (list (io fd #xC0040001 4) (nv-close fd)))
       '(0 0))

;;; test_nvmap_as
(format t "~%---- nvmap (test_nvmap_as)~%")
(defun nvmap (cmd n) (io *nvmap* (logior #xC0000000 (ash n 16) (ash 1 8) cmd) n))
(defun nvmap-new (size addr)
  (clear-in 32) (put 0 size) (nvmap 1 8)
  (let ((h (got 4)))
    (clear-in 32) (put 0 h) (put64 24 addr) (nvmap 4 32)
    h))
(defun param (h p) (clear-in 12) (put 0 h) (put 4 p) (list (nvmap 9 12) (got 8)))
(defun nvfree (h) (clear-in 24) (put 0 h) (list (nvmap 5 24) (got64 8) (got 16)))
(defun alive (h) (aref os.horizon.service::*nvh-alive* h))

(defparameter *h* (nvmap-new #x2000 #x8000))
(clear-in 8) (put 0 *h*)
(check "FROM_ID: the id is the handle's number" (list (nvmap 3 8) (got 4)) (list 0 *h*))
(check "FREE of a reference not the last: no address, the handle lives" (list (nvfree *h*) (alive *h*)) '((0 0 0) 1))
(check "PARAM heap, base, alignment, size" (list (param *h* 4) (param *h* 3) (param *h* 2) (param *h* 1))
       '((0 #x40000000) (0 #x8000) (0 #x1000) (0 #x2000)))
(clear-in 8) (put 4 *h*)
(check "GET_ID" (list (nvmap #xE 8) (got 0)) (list 0 *h*))
(check "the last reference reports the memory" (list (nvfree *h*) (alive *h*)) '((0 #x8000 #x2000) 0))
(check "then FREE and PARAM answer 1" (list (first (nvfree *h*)) (first (param *h* 1))) '(1 1))
(clear-in 8) (put 4 *h*)
(check "GET_ID and FROM_ID of no live handle" (list (nvmap #xE 8) (progn (clear-in 8) (put 0 *h*) (nvmap 3 8)))
       '(1 1))
(defparameter *again* (nvmap-new #x3000 #x9000))
(check "the freed number is not the next one out" *again* (+ *h* 1))
;; the rest of the table, by the device's own function (8000 IPC requests would take long in the evaluator)
(defun direct-create (size)
  (os.horizon.service::sd32 0 size)
  (list (os.horizon.service::nvmap-create) (os.horizon.service::d32 4)))
(defparameter *last* (loop with last = 0 while (< os.horizon.service::*nvh-next* 8192)
                           do (setq last (second (direct-create #x1000))) finally (return last)))
(check "the last number, one freed" (list *last* os.horizon.service::*nvh-nfree*) (list 8191 1))
(nvfree *last*)
(nvfree *again*)
(check "the freed ones in the order they were freed"
       (list (nvmap-new #x1000 #x8000) (nvmap-new #x1000 #x8000) (nvmap-new #x1000 #x8000)) (list *h* *last* *again*))
(clear-in 8) (put 0 #x1000)
(check "a full table: InsufficientMemory, handle 0" (list (nvmap 1 8) (got 4)) '(6 0))
(loop for v from *h* below 8192 do (nvfree v))
(check "every one freed" (list os.horizon.service::*nvh-nfree* (aref os.horizon.service::*nvh-free* 0))
       (list (- 8192 *h*) *h*))
(setq *again* (nvmap-new #x3000 #x9000))
(check "the first freed goes out first" *again* *h*)

(format t "~%---- nvhost-as-gpu (test_nvmap_as)~%")
(defconstant +va-base+ (ash 1 34))
(defconstant +va-end+ (ash 1 40))
(defun as (cmd n) (io *as* (logior #xC0000000 (ash n 16) (ash #x41 8) cmd) n))
(defun tr (gva) (dev.gpu.nvgpu:gmmu-translate gva))
(defun kind (gva) (dev.gpu.nvgpu:gmmu-kind gva))
(defun as-map (flags h size gva &optional (kind 0))
  (clear-in 40) (put 0 flags) (put 4 kind) (put 8 h) (put64 24 size) (put64 32 gva)
  (if (= (as 6 40) 0) (got64 32) 'refused))
(clear-in 24) (put 0 4) (put 4 #x10000)
(check "ALLOC_SPACE: allocator VA at a multiple of the alignment, from VA_BASE up"
       (list (as 2 24) (>= (got64 16) +va-base+) (logand (got64 16) #xFFFF)) '(0 t 0))
(put 4 3) (put64 16 0)
(check "a page size that is not a power of two" (as 2 24) 4)
(defparameter *gva* (as-map 0 *again* #x2000 0))
(check "a mapping from the allocator" (list (>= *gva* +va-base+) (tr *gva*) (tr (+ *gva* #x1FFF))) '(t #x9000 #xAFFF))
(defparameter *h2* (nvmap-new #x1000 #xC000))
(defparameter *fixed* (as-map 1 *h2* #x1000 (+ *gva* #x1000)))
(check "a fixed one over its second page" (list (- *fixed* *gva*) (tr *fixed*)) '(#x1000 #xC000))
(clear-in 8) (put64 0 *gva*)
(check "UNMAP_BUFFER clears only its own pages" (list (as 5 8) (tr *gva*) (tr *fixed*)) '(0 0 #xC000))
(check "first fit takes the freed VA again" (= (as-map 0 *again* #x1000 0) *gva*) t)
(clear-in 16) (put64 0 *gva*) (put 8 2) (put 12 #x1000)
(check "FREE_SPACE clears every page of its range" (list (as 3 16) (tr *gva*) (tr *fixed*)) '(0 0 0))
(put64 0 (- +va-end+ #x1000))
(check "past the 40-bit space" (as 3 16) 4)
(setq *gva* (as-map 0 *again* #x2000 0 #xFE))
(check "MAP_BUFFER_EX's kind" (list (kind *gva*) (kind (+ *gva* #x1FFF)) (tr *gva*)) '(#xFE #xFE #x9000))
(check "its remap of the kind alone (handle 0)" (- (as-map #x100 0 #x1000 (+ *gva* #x1000) #xDB) *gva*) #x1000)
(check "the kinds, the memory kept, pitch where nothing is mapped"
       (list (kind *gva*) (kind (+ *gva* #x1000)) (tr (+ *gva* #x1000)) (kind (- +va-end+ #x1000)))
       '(#xFE #xDB #xA000 0))
(clear-in 8) (put64 0 *gva*)
(check "UNMAP_BUFFER: pitch again" (list (as 5 8) (kind *gva*)) '(0 0))
(clear-in 40)
(ww8 (+ +in+ 2) #xFE) (put 4 *h2*) (put 12 (ash (+ +va-base+ #x1000000) -16)) (put 16 1) (put 24 #x1FFF)
(check "REMAP in big pages, a bad handle skipped" (list (as #x14 40) (tr (+ +va-base+ #x1000000))
                                                        (kind (+ +va-base+ #x1000000)))
       '(0 #xC000 #xFE))
(put 4 0)
(check "REMAP with handle 0 unmaps" (list (as #x14 20) (tr (+ +va-base+ #x1000000))) '(0 0))
(clear-in 64)
(check "GET_VA_REGIONS: the big-page region starts where the allocator does"
       (list (as 8 64) (got 8) (got64 40) (got64 16) (got 48)) (list 0 48 +va-base+ (ash #x10000 10) #x10000))
(clear-in 64)
(check "ALLOC_AS_EX: 0 is 128K big pages" (list (as 9 24) os.horizon.service::*as-big-bits*) '(0 17))
(put 0 #x10000)
(check "ALLOC_AS_EX: 64K" (list (as 9 24) os.horizon.service::*as-big-bits*) '(0 16))
(clear-in 64) (put 0 #x10000) (put64 16 #x8000000) (put64 24 #xC000000000)
(as 9 40)
(clear-in 64) (as 8 64)
(check "a 128 MiB..768 GiB space with no big-page split"
       (list (got64 16) (got64 32) (got64 40) (got 48) (got64 56))
       (list #x8000000 (ash (- #xC000000000 #x8000000) -12) #xC000000000 #x10000 0))
(setq *h* (nvmap-new #x2000 #x8000))
(setq *gva* (as-map 0 *h* #x2000 0))
(check "a GPU mapping pins the handle: FREE reports no memory"
       (list (nvfree *h*) (alive *h*) (aref os.horizon.service::*nvh-pins* *h*)) '((0 0 0) 1 1))
(clear-in 8) (put64 0 *gva*)
(check "UNMAP_BUFFER of the last mapping ends it" (list (as 5 8) (alive *h*)) '(0 0))
(let ((mh (nvmap-new #x10000 #x10000))
      (kinds #(#x00 #xFE #xDB #xE9 #xF5 #x07 #x51 #x86 #xCE #x00 #xFE #xDB)))
  ;; twelve 64 KiB views of one handle 1 GiB apart (> 8 GiB span), then unmapped back
  (clear-in 240)
  (dotimes (i 12)
    (let ((o (* i 20))
          (as-off (ash (+ #x400000000 (* i #x40000000)) -16)))
      (ww8 (+ +in+ o 2) (aref kinds i))
      (put (+ o 4) mh)
      (put (+ o 12) as-off)
      (put (+ o 16) 1)))
  (check "multi-view REMAP past 8 GiB span"
         (list (as #x14 240)
               (core:pt-full-count dev.gpu.nvgpu:gmmu)
               (tr (+ #x400000000 (* 11 #x40000000)))
               (kind (+ #x400000000 (* 11 #x40000000))))
         '(0 0 #x10000 #xDB))
  (clear-in 240)
  (dotimes (i 12)
    (let ((o (* i 20))
          (as-off (ash (+ #x400000000 (* i #x40000000)) -16)))
      (put (+ o 12) as-off)
      (put (+ o 16) 1)))
  (as #x14 240)
  (check "multi-view REMAP unmapped" (tr (+ #x400000000 (* 11 #x40000000))) 0)
  (nvfree mh))

;;; test_ctrl_syncpoints, test_ctrl_get_config, test_ctrl_event_fds
(format t "~%---- nvhost-ctrl (test_ctrl_syncpoints, test_ctrl_get_config, test_ctrl_event_fds)~%")
(defun ctl (fd req n) (io fd req n))
(defun sp (id) (dev.gpu.nvgpu:maxwell-syncpt-read id))
(defun slot-ev (fd s) (+ os.horizon:+ev-nv-ctrl+ (* fd 64) s))
(defun signaled (fd s) (if (os.horizon.kernel::event-signaled-p (slot-ev fd s)) 1 0))
(defun armed (fd s) (if (logbitp s (aref os.horizon.service::*nvev-armed* fd)) 1 0))
(defun incr (fd id) (clear-in 4) (put 0 id) (ctl fd #x40040015 4))
(defun ev-wait (fd id th to slot) (clear-in 16) (put 0 id) (put 4 th) (put 8 to) (put 12 slot) (ctl fd #xC010001E 16))
(defun nv-reg (fd s) (clear-in 4) (put 0 s) (ctl fd #xC004001F 4))
(check "SYNCPT_INCR, SYNCPT_READ" (list (incr *ctrl* 40) (progn (clear-in 8) (put 0 40) (ctl *ctrl* #xC0080014 8))
                                         (got 4))
       '(0 0 1))
(check "an id past the table is refused" (list (incr *ctrl* (+ 256 40)) (sp 40)) '(4 1))
(nv-reg *ctrl* 9)
(check "an async wait arms the slot and answers Timeout" (list (ev-wait *ctrl* 40 2 100 9) (armed *ctrl* 9)) '(5 1))
(check "the event value names the slot and the syncpoint"
       (list (logand (got 12) #xF000FFFF) (ldb (byte 12 16) (got 12))) '(#x10000009 40))
(clear-in 4) (put 0 9)
(check "UNREGISTER disarms" (list (ctl *ctrl* #xC0040020 4) (armed *ctrl* 9)) '(0 0))
(check "an unregistered slot is not signaled" (list (incr *ctrl* 40) (signaled *ctrl* 9)) '(0 0))
(nv-reg *ctrl* 10)
(check "a wait for 4" (list (ev-wait *ctrl* 40 4 100 10) (armed *ctrl* 10)) '(5 1))
(clear-in 4) (put 0 10)
(check "CLEAR_WAIT cancels with no signal"
       (list (ctl *ctrl* #xC004001C 4) (armed *ctrl* 10) (signaled *ctrl* 10) (sp 40))
       '(0 0 0 2))
(check "and a later increment signals nothing" (list (incr *ctrl* 40) (signaled *ctrl* 10)) '(0 0))
(check "the event used again waits for the new value" (list (ev-wait *ctrl* 40 4 100 10) (signaled *ctrl* 10)) '(5 0))
(check "which the increment signals" (list (incr *ctrl* 40) (signaled *ctrl* 10)) '(0 1))
(clear-in 4) (put 0 10)
(check "CLEAR_WAIT clears a signaled event" (list (ctl *ctrl* #xC004001C 4) (signaled *ctrl* 10)) '(0 0))
(clear-in #x183) (put-string +in+ "nv" 2) (put-string (+ +in+ #x41) "NVWSI_FILL" 10)
(check "GET_CONFIG finds no setting" (ctl *ctrl* #xC183001B #x183) #x30006)
(defparameter *other* (first (nv-open "/dev/nvhost-ctrl")))
(nv-reg *ctrl* 0) (nv-reg *other* 0)
(check "each ctrl fd has slots of its own" (/= (slot-ev *ctrl* 0) (slot-ev *other* 0)) t)
(defparameter *base* (sp 41))
(check "two waits on slot 0 of two fds"
       (list (ev-wait *ctrl* 41 (+ *base* 1) 100 0) (ev-wait *other* 41 (+ *base* 2) 100 0)
                                              (armed *ctrl* 0) (armed *other* 0))
       '(5 5 1 1))
(check "one increment signals the first only" (list (incr *ctrl* 41) (signaled *ctrl* 0) (armed *ctrl* 0)
                                                    (signaled *other* 0) (armed *other* 0))
       '(0 1 0 0 1))
(check "polling the other's fence leaves its wait and this fd's signal"
       (list (ev-wait *other* 41 (+ *base* 2) 0 0) (armed *other* 0) (signaled *ctrl* 0)) '(5 1 1))
(check "a poll does not arm" (list (ev-wait *ctrl* 41 (+ *base* 2) 0 0) (signaled *ctrl* 0) (armed *ctrl* 0)) '(5 1 0))
(check "the next increment signals the other" (list (incr *ctrl* 41) (signaled *other* 0) (armed *other* 0)) '(0 1 0))
(check "its slots go with it" (list (nv-close *other*) (aref os.horizon.service::*nvev-reg* *other*)) '(0 0))
;; the kernel's event table, which the build computes from the devices (params.lisp: question 3 of PR #221): each
;; slot of each ctrl fd has its own event, and a register never runs out
(defparameter *third* (first (nv-open "/dev/nvhost-ctrl")))
(check "the 64 slots of a third fd register, each with its own event, none of the kernel's taken"
       (let ((free (count 0 os.horizon.kernel::*ev-refs*)))
         (list (loop for s below 64 count (= (nv-reg *third* s) 0))
               (length (remove-duplicates (loop for s below 64 collect (slot-ev *third* s))))
               (- free (count 0 os.horizon.kernel::*ev-refs*))))
       '(64 64 0))
(check "the table: am's 4, hid's 10, nvdrv's 256 fds of 64 slots and 4 events, vi's 11, then 640 for requests"
       (list os.horizon:+ev-hid+ os.horizon:+ev-nv-ctrl+ os.horizon:+ev-nv-fd+ os.horizon:+ev-vi+
             os.horizon:+ev-devices+
             os.horizon.kernel:event-max (= os.horizon:+ev-requests+
                                             (+ os.horizon.kernel:handle-max os.horizon.ipc::obj-max)))
       '(4 14 16398 17422 17433 18073 t))
(nv-close *third*)

;;; test_ioctl2: SUBMIT_GPFIFO_EX through Ioctl2
(format t "~%---- nvhost-gpu (test_ioctl2)~%")
(defconstant +sub-ex+ #xC018481B)
(defun submit-header (num flags &optional (fid 0) (fval 0))
  (clear-in #x18) (put 8 num) (put 12 flags) (put 16 fid) (put 20 fval))
(loop for e in '(#x0000000100200000 #x0000000100300000 #x0000000400400000) for i from 0 do (ww64 (+ +x+ (* 8 i)) e))
(defun gpu-sp () (aref os.horizon.service::*nvf-chan* *gpu*))
(defun gpu-turn () "the GPU thread's turn before a pick (hle); nothing in mle" (sched::os-tick))
(defun io-gpu (&rest args) "a submission, then the GPU thread's turn" (prog1 (apply #'io args) (gpu-turn)))
(submit-header 3 2)
(bfill +out+ #x18 #xCC)
(check "SUBMIT_GPFIFO_EX: three entries, FenceIncrement" (io *gpu* +sub-ex+ #x18 :cmd 11 :x +x+ :xn 24) 0)
(check "the fence promises the host's two increments" (list (<= 20 (gpu-sp) 127) (= (got 16) (gpu-sp)) (got 20))
       '(t t 2))
(check "at the reply the job ran (mle), or waits for the GPU thread, which has a turn to take (hle)"
       (list dev.gpu.nvgpu:*mx-jobs* dev.gpu.nvgpu:*mx-njobs* (sched::os-unit-ready-p 0))
       (if (build-has :gpu-thread) '(0 1 t) '(1 0 nil)))
(gpu-turn)
(check "the channel ran the job (the test's entries, ScarletNX's, have no words), the increments made"
       (list dev.gpu.nvgpu:*mx-jobs* dev.gpu.nvgpu:*mx-words* (sp (gpu-sp))) '(1 0 2))
(submit-header 2 2)
(check "two entries" (list (io-gpu *gpu* +sub-ex+ #x18 :cmd 11 :x (+ +x+ 8) :xn 16) (got 20) dev.gpu.nvgpu:*mx-jobs*)
       '(0 4 2))
(submit-header 3 0)
(check "the count cut to what the second input holds" (list (io-gpu *gpu* +sub-ex+ #x18 :cmd 11 :x +x+ :xn 8)
                                                            dev.gpu.nvgpu:*mx-jobs*)
       '(0 3))
(submit-header 1 1 7 #x1234)
(check "FenceWait: the job waits for the fence first, the ioctl returns at once"
       (list (io-gpu *gpu* +sub-ex+ #x18 :cmd 11 :x +x+ :xn 8) (dev.gpu.nvgpu:mx-parked (gpu-sp)) dev.gpu.nvgpu:*mx-jobs*)
       '(0 3 3))
(when (build-has :gpu-thread)
  (check "the GPU thread: no new work; it looks at the job still queued again 1 ms after its turn"
         (list (sched::os-unit-ready-p 0) (sched::os-busy-p) (sched::os-unit-recheck 0)
               (- (sched::os-next-deadline) (sched::clock-now)))
         '(nil nil 1000 1000)))
(submit-header 1 #x102 7 3)
(check "IncrementWithValue with FenceIncrement: the fence promises all five"
       (list (io-gpu *gpu* +sub-ex+ #x18 :cmd 11 :x +x+ :xn 8) (got 20)) '(0 9))

;;; test_ioctl3
(format t "~%---- nvhost-ctrl-gpu (test_ioctl3)~%")
(defconstant +chars+ #xC0B04705)
(clear-in #xB0) (put64 0 #xA0) (put64 8 #x7000)
(bfill +x+ #xB0 #xCC)
(check "GET_CHARACTERISTICS through Ioctl3: GM20B in the second output"
       (list (io *ctrlgpu* +chars+ #xB0 :cmd 12 :x +x+ :xn #xA0) (wr32 +x+) (wr32 (+ +x+ 4)) (wr32 (+ +x+ 8))
             (wr8 (+ +x+ #xA0)))
       '(0 #x120 #xB #xA1 #xCC))
(check "the first output: the size, the address left, the characteristics"
       (list (got64 0) (got64 8) (got 16) (got (+ 16 92)) (got64 (+ 16 #x90))) '(#xA0 #x7000 #x120 #xB197 #x6230326D67))
(bfill +x+ #xB0 #xCC)
(check "a second output of 0x10 bytes" (list (io *ctrlgpu* +chars+ #xB0 :cmd 12 :x +x+ :xn #x10) (wr32 +x+)
                                             (wr8 (+ +x+ #x10)))
       '(0 #x120 #xCC))
(bfill +x+ #xA0 #xCC)
(check "Ioctl2's second buffer is an input: nothing written to it"
       (list (io *ctrlgpu* +chars+ #xB0 :cmd 11 :x +x+ :xn #xA0) (wr8 +x+)) '(0 #xCC))
(bfill +x+ 8 #xCC) (bfill +out+ 8 #xCC)
(check "VSMS_MAPPING: {gpc, tpc} of each SM in its own buffer and the second output"
       (list (io *ctrlgpu* #xC0044714 4 :cmd 12 :x +x+ :xn 4) (got 0) (wr32 +x+) (wr8 (+ +out+ 4)))
       '(0 #x01000000 #x01000000 #xCC))
(check "ZBC_GET_ACTIVE_SLOT_MASK" (list (io *ctrlgpu* #x80084714 8) (got 0) (got 4)) '(0 7 1))
(check "GET_GPU_TIME's ticks of 16014034169 ns" (os.horizon.service::gpu-ticks-of-ns 16014034169) 9839022593)

;;; a pushbuffer of the program's own, mapped through nvhost-as-gpu and run by a second channel: SUBMIT_GPFIFO (the
;;; entry after the header), IncrementWithValue 1 and FenceIncrement; its one method is SYNCPOINTB's increment of the
;;; channel's own syncpoint, as NVN's fences make them (src/dev/gpu/nvgpu/puller.lisp)
(format t "~%---- a pushbuffer through a second channel~%")
(defparameter *gpu2* (first (nv-open "/dev/nvhost-gpu")))
(clear-in 32) (io *gpu2* #xC020481A 32)
(defparameter *sp2* (got 12))
(defparameter *pbh* (nvmap-new #x1000 #x20000))
(defparameter *pbva* (as-map 0 *pbh* #x1000 0))
(ww32 #x20000 (dev.gpu.nvgpu:pb-header 1 0 #x1D 1))
(ww32 #x20004 (logior (ash *sp2* 8) 1))
(submit-header 1 #x102 0 1)
(put64 24 (logior *pbva* (ash 2 42)))
(check "SUBMIT_GPFIFO: the fence promises three, the stream's one and the host's two, and the syncpoint reaches it"
       (list (io-gpu *gpu2* #xC0204808 32) (- (got 20) (sp *sp2*)) (sp *sp2*) (got 16)) (list 0 0 3 *sp2*))

;;; QueryEvent, Close, a bad fd
(format t "~%---- QueryEvent, Close~%")
(check "QueryEvent: a ctrl slot, a channel's event" (list (query *ctrl* 9) (query *gpu* 1)) '((0 1) (0 1)))
(check "Close and an ioctl of an fd not open answer 8" (list (nv-close 77) (io 77 #xC0080014 8) (first (query 77 1)))
       '(8 8 8))

;;; a blocking wait, the syncpoint limit
(format t "~%---- waits, the syncpoint limit~%")
(defun sync-wait (id th to) (clear-in 16) (put 0 id) (put 4 th) (put 8 to) (ctl *ctrl* #xC0100019 16))
(check "SYNCPT_WAITEX reached: the value back at 12" (list (sync-wait 40 4 100) (got 12)) '(0 4))
(check "not reached, no time: Timeout" (sync-wait 40 5 0) 5)
;; the request as thread 0's SVC sends it, at 0x10000: os-call moved the pc past it and cleared the mark
(defun cpu0 () (aref os.horizon.kernel:*k-cpu* 0))
(defun send-wait (cmd id th to)
  "the ctrl wait CMD sent, its reply not read"
  (clear-in 16) (put 0 id) (put 4 th) (put 8 to) (bfill +out+ 16 #xCC)
  (request 4 1 (list *ctrl* cmd) :x (list (list 0 0 0)) :a (list (list +in+ 16)) :b (list (list +out+ 16)))
  (setf (isa.a64:a64-pc (cpu0)) #x10004)
  (ipc-request *nv* +msg+ +msg-size+))
(defun parked () (list (= (aref sched::*thr-state* 0) sched::thread-waiting)
                       (= (aref sched::*thr-wait* 0) os.horizon.kernel:wait-request)
                       (isa.a64:a64-pc (cpu0))))
(defun deadline ()
  (let ((d (aref sched::*thr-deadline* 0))) (if (= d sched::no-deadline) :none (- d (sched::clock-now)))))
(if (build-has :nv-short-wait)
    (check "not reached with a timeout: Timeout at once, counted"
           (list (sync-wait 40 5 100) os.horizon.service::*nv-short-waits*)
           '(5 1))
    (progn
      (check "not reached with a timeout of 100 ms: the request parks, with no reply, the pc back on the SVC"
             (list (send-wait #xC0100019 40 5 100) (got 12) (logand (wr32 +msg+) #xFFFF) (parked) (deadline)
                   os.horizon.service::*nv-parked-waits*)
             '(0 #xCCCCCCCC 4 (t t #x10000) 100000 1))
      (setq *thr-current* 1)
      (check "another thread's increment reaches the value: thread 0 runs again, to send the request again"
             (list (incr *ctrl* 40) (aref sched::*thr-state* 0) (isa.a64:a64-pc (cpu0)))
             (list 0 sched::thread-ready #x10000))
      (setq *thr-current* 0)
      (check "the request again: Success, the value back" (list (sync-wait 40 5 100) (got 12)) '(0 5))
      (check "a wait for 9, 1 ms: parked" (list (send-wait #xC0100019 40 9 1) (parked) (deadline))
             '(0 (t t #x10000) 1000))
      (sched::sched-expire (+ (sched::clock-now) 1000))
      (check "its deadline passes: thread 0 runs again, late"
             (list (aref sched::*thr-state* 0) (aref os.horizon.kernel:*k-late* 0))
             (list sched::thread-ready 1))
      (check "the request again: Timeout, counted"
             (list (sync-wait 40 9 1) (got 12) os.horizon.service::*nv-late-waits*) '(5 5 1))
      (setf (aref os.horizon.kernel:*k-late* 0) 0)        ; os-call clears the mark when the SVC ends
      (check "EVENT_WAIT with no limit (timeout -1) parks with no deadline"
             (list (send-wait #xC010001D 40 6 #xFFFFFFFF) (parked) (deadline)) '(0 (t t #x10000) :none))
      ;; a second thread waits on an address with no deadline: every thread waits, and the deterministic run
      ;; stops at once as a deadlock, which names each thread, its wait and the parked word
      (let* ((s (os.horizon.kernel::thread-new #x20000 0 0 44 1)) (h (aref os.horizon.kernel:*k-handle* s)))
        (sched::sched-block s os.horizon.kernel:wait-addr #x7000123450 0)
        (let* ((t0 (sched::clock-now)) (ran (kernel-run 100000)) (stop sched::*sched-stop*))
          (os.horizon.kernel::horizon-say-stop stop)
          (check "every thread waits with no deadline: the run stops at once, a deadlock, the clock not moved"
                 (list ran stop (- (sched::clock-now) t0)) (list 0 sched::sched-stop-deadlock 0)))
        (os.horizon.kernel::thread-exit s)
        (check "the second thread gone" (list (handle-close h) (aref sched::*thr-state* s)) (list 0 sched::thread-free)))
      (setq *thr-current* 1)
      (check "the increment to 6 lets it come again" (list (incr *ctrl* 40) (aref sched::*thr-state* 0))
             (list 0 sched::thread-ready))
      (setq *thr-current* 0)
      (check "EVENT_WAIT again: Success, the value at 12" (list (ev-wait *ctrl* 40 6 #xFFFFFFFF 0) (got 12)) '(0 6))
      ;; the same through svcSendSyncRequest: the SVC that runs again reads its session handle from X0 again
      (defun svc-wait-message (cmd)
        (request 4 1 (list *ctrl* cmd) :x (list (list 0 0 0)) :a (list (list +in+ 16)) :b (list (list +out+ 16))))
      (defun svc-wait (cmd id th to)
        "the ctrl wait CMD sent through the SVC on thread 0 -> its X0 after the SVC"
        (clear-in 16) (put 0 id) (put 4 th) (put 8 to) (bfill +out+ 16 #xCC)
        (svc-wait-message cmd)
        (setf (isa.a64:a64-pc (cpu0)) #x10004 (aref (isa.a64:a64-x (cpu0)) 0) *nv*
              (aref os.horizon.kernel::*k-tls* 0) +msg+)
        (svc-send-sync-request (cpu0))
        (aref (isa.a64:a64-x (cpu0)) 0))
      (check "through the SVC: the request parks, and X0 keeps the session handle for the SVC that runs again"
             (list (svc-wait #xC0100019 40 7 100) (parked)) (list *nv* '(t t #x10000)))
      (setq *thr-current* 1)
      (incr *ctrl* 40)
      (setq *thr-current* 0)
      ;; thread 1's request took the buffer here (one TLS for both): thread 0's request goes in it again
      (svc-wait-message #xC0100019)
      (check "the SVC again: Success in X0, the value back"
             (list (progn (svc-send-sync-request (cpu0)) (aref (isa.a64:a64-x (cpu0)) 0)) (got 12)) '(0 7))
      (check "no wait was answered Timeout at once" os.horizon.service::*nv-short-waits* 0)))

;;; ---- host1x channels (/dev/nvhost-nvdec, /dev/nvhost-vic, /dev/nvhost-ctrl-vic) + IOVA + DMA decode (UNVERIFIED) ----
(format t "~%---- host1x channels: NVDEC, VIC, IOVA table, command stream, syncpoints~%")
(let* ((nvdec (first (nv-open "/dev/nvhost-nvdec")))
       (vic   (first (nv-open "/dev/nvhost-vic")))
       (vctl  (first (nv-open "/dev/nvhost-ctrl-vic")))
       (h-cb  (nvmap-new #x1000 #x30000))
       (h-st  (nvmap-new #x1000 #x31000))
       (h-pic (nvmap-new #x1000 #x32000))
       (h-b2  (nvmap-new #x20000 #x40000)))
  (check "host1x device kinds + ctrl-vic"
         (list (aref os.horizon.service::*nvf-dev* nvdec)
               (aref os.horizon.service::*nvf-dev* vic)
               (aref os.horizon.service::*nvf-dev* vctl))
         '(8 9 16))
  ;; GET_CLK_RATE & SET_CLK_RATE on channel and host1x ctrl
  (clear-in 8)
  (check "GET_CLK_RATE on vic and nvhost-ctrl-vic"
         (list (io vic #xC0080023 8) (got 0) (io vctl #xC0080023 8) (got 0) (io vctl #x40080024 8))
         '(0 614400000 0 614400000 0))
  ;; GET_SYNCPOINT & GET_WAITBASE
  (clear-in 8) (put 0 0) (io nvdec #xC0080002 8)
  (let ((sp-dec (got 4)))
    (clear-in 8) (put 0 0) (io nvdec #xC0080002 8)
    (let ((sp-dec2 (got 4)))
      (clear-in 8) (put 0 16)
      (check "GET_SYNCPOINT stable + out-of-range BadParameter + GET_WAITBASE 0"
             (list (<= 20 sp-dec 127) (= sp-dec sp-dec2) (io nvdec #xC0080002 8)
                   (progn (clear-in 8) (io nvdec #xC0080003 8)) (got 4))
             '(t t 4 0 0))
      ;; MAP_BUFFER IOVA table + iova_ptr bounds + forget on nvmap FREE
      (clear-in 28)
      (put 0 2) (put 12 h-st) (put 20 h-b2)
      (io nvdec #xC01C0009 28)
      (let ((iova-st (got 16)) (iova-b2 (got 24)))
        (clear-in 28)
        (put 0 1) (put 12 h-pic)
        (io nvdec #xC01C0009 28)
        (let ((iova-pic (got 16)))
          (check "MAP_BUFFER allocates 64 KiB-aligned IOVAs with trailing guard page"
                 (list (= iova-st #x10000000) (= iova-b2 #x10020000)
                       (= (os.horizon.service::h1x-iova-guest iova-st 16) #x31000)
                       (= (os.horizon.service::h1x-iova-guest (+ iova-st #xFFF) 1) #x31FFF)
                       (os.horizon.service::h1x-iova-guest (+ iova-st #xFFF) 2)
                       (os.horizon.service::h1x-iova-guest (+ iova-st #x1000) 1))
                 '(t t t t 0 0))
          ;; Write H.264 4x3 MB dims into pic buffer at #x64 / #x68
          (ww32 (+ #x32000 #x64) 4)
          (ww32 (+ #x32000 #x68) 3)
          ;; Build host1x command stream at #x30000 for NVDEC:
          ;;   SET_METHOD0=0x80 (CODEC_ID), SET_METHOD1=3 (H264)
          ;;   SET_METHOD0=0x101 (PICTURE_INFO), SET_METHOD1=(iova-pic >> 8)
          ;;   SET_METHOD0=0x109 (FRAME_STATS), SET_METHOD1=(iova-st >> 8)
          ;;   SET_METHOD0=0xC0 (EXECUTE), SET_METHOD1=0
          (dotimes (i 16) (ww32 (+ #x31000 (* i 4)) #xCCCCCCCC))
          (let ((words (list (logior (ash 1 28) (ash #x10 16) 2) #x80 3
                             (logior (ash 1 28) (ash #x10 16) 2) #x101 (ash iova-pic -8)
                             (logior (ash 1 28) (ash #x10 16) 2) #x109 (ash iova-st -8)
                             (logior (ash 1 28) (ash #x10 16) 2) #xC0 0)))
            (loop for w in words for i from 0 do (ww32 (+ #x30000 (* 4 i)) w))
            ;; First reject foreign syncpoint increment (id = 99 not owned by nvdec); 12-byte cmdbuf stride
            (clear-in #x34)
            (put 0 1) (put 8 1) (put 12 1)
            (put #x10 h-cb) (put #x14 0) (put #x18 (length words))
            (put #x1C 99) (put #x20 1)
            (check "host1x SUBMIT foreign syncpoint refused BadParameter"
                   (io nvdec #xC0340001 #x34) 4)
            ;; Valid submit: 1 CB (12B @ #x10), 1 syncpt_incr (20B @ #x1C, sp-dec += 2), 1 fence (4B @ #x30)
            (clear-in #x34)
            (put 0 1) (put 8 1) (put 12 1)
            (put #x10 h-cb) (put #x14 0) (put #x18 (length words))
            (put #x1C sp-dec) (put #x20 2)
            (check "host1x NVDEC SUBMIT runs stream, writes nvdec_status_s, advances syncpt"
                   (list (io nvdec #xC0340001 #x34)
                         (got #x30)
                         (sp sp-dec)
                         os.horizon.service::*h1x-nvdec-jobs*
                         (wr32 #x31000) (wr32 #x31004) (wr32 #x31008) (wr32 #x3100C))
                   '(0 2 2 1 12 0 100000 0))
            ;; VIC submit: get syncpoint, submit 1 immediate/incrementing Execute
            (clear-in 8) (put 0 0) (io vic #xC0080002 8)
            (let ((sp-vic (got 4))
                  (vwords (list (logior (ash 1 28) (ash #x10 16) 2) #xC0 0)))
              (loop for w in vwords for i from 0 do (ww32 (+ #x30100 (* 4 i)) w))
              (clear-in #x34)
              (put 0 1) (put 8 1) (put 12 1)
              (put #x10 h-cb) (put #x14 #x100) (put #x18 (length vwords))
              (put #x1C sp-vic) (put #x20 1)
              (check "host1x VIC SUBMIT runs stream and counts VIC job"
                     (list (io vic #xC0340001 #x34) (got #x30) (sp sp-vic) os.horizon.service::*h1x-vic-jobs*)
                     '(0 1 1 1))
              ;; 2-CB submit regression check: CB0 @ #x10 (12B), CB1 @ #x1C (12B), syncpt_incr @ #x28, fence @ #x3C
              (clear-in #x40)
              (put 0 2) (put 8 1) (put 12 1)
              (put #x10 h-cb) (put #x14 #x100) (put #x18 (length vwords))
              (put #x1C h-cb) (put #x20 #x100) (put #x24 (length vwords))
              (put #x28 sp-vic) (put #x2C 1)
              (check "host1x 2-CB SUBMIT uses 12-byte cmdbuf stride and runs both buffers"
                     (list (io vic #xC0400001 #x40) (got #x3C) (sp sp-vic) os.horizon.service::*h1x-vic-jobs*)
                     '(0 2 2 3)))
            ;; NVJPG submit exercising SETCLASS (0), NONINCR (2), MASK (3), IMM (4), and CH_CLASS_CONTROL (0x4E/0x50)
            (let ((nvjpg (first (nv-open "/dev/nvhost-nvjpg"))))
              (clear-in 8) (put 0 0) (io nvjpg #xC0080002 8)
              (let* ((sp-jpg (got 4))
                     (jwords (list
                              ;; SETCLASS cls=#x01 (host1x control) mask=0: 0x00000040
                              (logior (ash 0 28) (ash 1 6))
                              ;; IMM method=#x4E val=sp-jpg threshold 0
                              (logior (ash 4 28) (ash #x4E 16) 0)
                              ;; IMM method=#x50 val=sp-jpg (already reached)
                              (logior (ash 4 28) (ash #x50 16) sp-jpg)
                              ;; SETCLASS cls=#xC0 (NVJPG) mask=0
                              (logior (ash 0 28) (ash #xC0 6))
                              ;; MASK method=#x10 mask=#x3 -> reg #x10 (method), #x11 (value) with payload 0
                              (logior (ash 3 28) (ash #x10 16) #x3) #xC0 0
                              ;; NONINCR method=#x11 count=2 -> 0 then 0
                              (logior (ash 2 28) (ash #x11 16) 2) 0 0)))
                (loop for w in jwords for i from 0 do (ww32 (+ #x30200 (* 4 i)) w))
                (clear-in #x34)
                (put 0 1) (put 8 1) (put 12 1)
                (put #x10 h-cb) (put #x14 #x200) (put #x18 (length jwords))
                (put #x1C sp-jpg) (put #x20 1)
                (check "host1x NVJPG SUBMIT runs opcodes 0/2/3/4 and counts 3 NVJPG triggers"
                       (list (io nvjpg #xC0340001 #x34) (sp sp-jpg) os.horizon.service::*h1x-nvjpg-jobs*)
                       '(0 1 3)))
              (nv-close nvjpg))
            ;; H.264 SPS/PPS composer, VP8 chunk header, VP9 SNXV rebuild, and VIC YUV->RGBA + clear composition
            (dotimes (i #x300) (ww8 (+ #x32000 i) 0))
            (ww32 (+ #x32000 #x60) 1) (ww32 (+ #x32000 #x64) 4) (ww32 (+ #x32000 #x68) 3)
            (ww32 (+ #x32000 #x8C) 64) (ww32 (+ #x32000 #x90) 64)
            (ww32 (+ #x32000 #xB0) (logior 2 (ash 1 12) (ash 2 14)))
            (dotimes (i (+ (* 6 16) (* 2 64))) (ww8 (+ #x32000 #x1C0 i) 16))
            (let ((h264-n (os.horizon.service::nvdec-h264-compose-ps #x32000))
                  (vp8-hbuf (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)))
              (check "NVDEC H.264 SPS/PPS compose emits Annex B 67/68 NALs"
                     (list (> h264-n 10)
                           (aref os.horizon.service::*nvdec-hdr-buf* 0)
                           (aref os.horizon.service::*nvdec-hdr-buf* 3)
                           (aref os.horizon.service::*nvdec-hdr-buf* 4)
                           (os.horizon.service::nvdec-vp8-header t 0 51 40 24 vp8-hbuf)
                           (aref vp8-hbuf 3) (aref vp8-hbuf 4) (aref vp8-hbuf 5)
                           (aref vp8-hbuf 6) (aref vp8-hbuf 8)
                           (os.horizon.service::nvdec-vp8-header nil 0 19 40 24 vp8-hbuf))
                     '(t 0 1 #x67 10 #x9D #x01 #x2A 40 24 3)))
            (dotimes (i #x100) (ww8 (+ #x48000 i) 0))
            (dotimes (i #xEA0) (ww8 (+ #x49000 i) 128))
            (ww32 (+ #x48000 #x30) 16)
            (ww16 (+ #x48000 #x60) 64) (ww16 (+ #x48000 #x62) 64)
            (ww16 (+ #x48000 #x64) 64) (ww16 (+ #x48000 #x66) 64)
            (ww32 (+ #x48000 #x68) 1) (ww8 (+ #x48000 #x70) 8) (ww8 (+ #x48000 #x72) 20)
            (let ((vp9-n (os.horizon.service::nvdec-vp9-rebuild 31 0 #x48000 #x49000)))
              (check "NVDEC VP9 rebuild emits SNXV opaque header + VP9 keyframe sync"
                     (list (> vp9-n #xEA8)
                           (aref os.horizon.service::*vp9-out* 0)
                           (aref os.horizon.service::*vp9-out* 1)
                           (aref os.horizon.service::*vp9-out* 2)
                           (aref os.horizon.service::*vp9-out* 3)
                           (aref os.horizon.service::*vp9-out* 4)
                           (ldb (byte 2 6) (aref os.horizon.service::*vp9-out* #xEA8))
                           (aref os.horizon.service::*vp9-out* #xEA9)
                           (aref os.horizon.service::*vp9-out* #xEAA)
                           (aref os.horizon.service::*vp9-out* #xEAB))
                     '(t #x56 #x58 #x4E #x53 1 2 #x49 #x83 #x42)))
            (ww32 (+ #x48000 #x68) #x10) ; inter frame with LastShowFrame=1
            (let ((vp9-n2 (os.horizon.service::nvdec-vp9-rebuild 31 0 #x48000 #x49000)))
              (check "NVDEC VP9 inter rebuild clears last_invisible when LastShowFrame=1"
                     (list (> vp9-n2 #xEA8) (aref os.horizon.service::*vp9-out* 4))
                     '(t 0)))
            ;; VIC pitch-linear + block-linear NV12 -> A8B8G8R8 BT.601 + background clear
            (dotimes (i #x610) (ww8 (+ #x40000 i) 0))
            (dotimes (i #x400) (ww8 (+ #x41000 i) 81))
            (dotimes (i 128) (ww8 (+ #x42000 (* i 2)) 90) (ww8 (+ #x42000 (* i 2) 1) 240))
            (dotimes (i #x800) (ww8 (+ #x43000 i) #xEE) (ww8 (+ #x44000 i) #xEE))
            (ww64 (+ #x40000 #x10) (logior (ash 1023 6) (ash 100 16) (ash 200 26) (ash 300 36)))
            (ww32 (+ #x40000 #x18) (logior 0 (ash 3 16)))
            (ww32 (+ #x40000 #x1C) (logior 0 (ash 3 16)))
            (ww64 (+ #x40000 #x20) (logior 31 (ash 3 32) (ash 3 46)))
            (ww64 (+ #x40000 #x28) 63)
            (let ((sl #x40090)
                  (m20 (lambda (v) (ldb (byte 20 0) v))))
              (ww64 (+ sl #x00) 1)
              (ww64 (+ sl #x10) (logior (ash #x3FF 10) (ash #x3FF 32)))
              (ww64 (+ sl #x20) (ash 1 48))
              (ww64 (+ sl #x28) (ash 1 48))
              (ww64 (+ sl #x30) (logior (ash 1 16) (ash 1 48)))
              (ww64 (+ sl #x40) (logior 68 (ash 1 32) (ash 1 46)))
              (ww64 (+ sl #x48) (logior 255 (ash 127 32)))
              (ww64 (+ sl #x60) (logior (funcall m20 298) (ash (funcall m20 298) 20) (ash (funcall m20 298) 40)))
              (ww64 (+ sl #x68) (logior (funcall m20 0) (ash (funcall m20 -100) 20) (ash (funcall m20 516) 40) (ash 1 63)))
              (ww64 (+ sl #x70) (logior (funcall m20 409) (ash (funcall m20 -208) 20) (ash (funcall m20 0) 40)))
              (ww64 (+ sl #x78) (logior (funcall m20 (- (+ (* 298 64) (* 409 512))))
                                        (ash (funcall m20 (+ (- (* 298 64)) (* 308 512))) 20)
                                        (ash (funcall m20 (- (+ (* 298 64) (* 516 512)))) 40))))
            (let* ((sp-vic (progn (clear-in 8) (put 0 0) (io vic #xC0080002 8) (got 4)))
                   (vwords2 (list (logior (ash 1 28) (ash #x10 16) 2) #x100 (ash (+ iova-b2 #x1000) -8)
                                  (logior (ash 1 28) (ash #x10 16) 2) #x101 (ash (+ iova-b2 #x2000) -8)
                                  (logior (ash 1 28) (ash #x10 16) 2) #x1C2 (ash iova-b2 -8)
                                  (logior (ash 1 28) (ash #x10 16) 2) #x1C8 (ash (+ iova-b2 #x3000) -8)
                                  (logior (ash 1 28) (ash #x10 16) 2) #xC0 0)))
              (loop for w in vwords2 for i from 0 do (ww32 (+ #x30300 (* 4 i)) w))
              (clear-in #x34) (put 0 1) (put 8 1) (put 12 1)
              (put #x10 h-cb) (put #x14 #x300) (put #x18 (length vwords2))
              (put #x1C sp-vic) (put #x20 1)
              (setq *test-h1x-wrote-n* 0 *test-h1x-wrote-va0* 0 *test-h1x-wrote-sz0* 0)
              (check "VIC SUBMIT composes pitch-linear NV12->RGBA red slot and clears background"
                     (list (io vic #xC0340001 #x34)
                           (>= (wr8 #x43000) 250) (<= (wr8 #x43001) 5) (<= (wr8 #x43002) 5) (wr8 #x43003)
                           (wr8 (+ #x43000 (* 3 256) 12)) (wr8 (+ #x43000 (* 3 256) 13))
                           (wr8 (+ #x43000 (* 3 256) 14)) (wr8 (+ #x43000 (* 3 256) 15)))
                     '(0 t t t 255 25 50 75 255))
              (check "VIC pitch-linear notifies GPU cache invalidation hook"
                     (list *test-h1x-wrote-n* *test-h1x-wrote-va0* *test-h1x-wrote-sz0*)
                     '(1 #x43000 1024))
              ;; Switch output surface to block-linear (blk=1, bh=0) at #x44000
              (ww64 (+ #x40000 #x20) (logior 31 (ash 1 11) (ash 3 32) (ash 3 46)))
              (ww32 (+ #x30300 (* 4 11)) (ash (+ iova-b2 #x4000) -8))
              (clear-in #x34) (put 0 1) (put 8 1) (put 12 1)
              (put #x10 h-cb) (put #x14 #x300) (put #x18 (length vwords2))
              (put #x1C sp-vic) (put #x20 1)
              (setq *test-h1x-wrote-n* 0 *test-h1x-wrote-va0* 0 *test-h1x-wrote-sz0* 0)
              (let ((o33 (os.horizon.service::h1x-bl-offset 12 3 256 4 0)))
                (check "VIC SUBMIT composes block-linear A8B8G8R8 surface"
                       (list (io vic #xC0340001 #x34)
                             (>= (wr8 #x44000) 250) (<= (wr8 #x44001) 5) (wr8 #x44003)
                             (wr8 (+ #x44000 o33)) (wr8 (+ #x44000 o33 1))
                             (wr8 (+ #x44000 o33 2)) (wr8 (+ #x44000 o33 3)))
                       '(0 t t 255 25 50 75 255))
                (check "VIC block-linear notifies GPU cache invalidation hook"
                       (list *test-h1x-wrote-n* *test-h1x-wrote-va0* *test-h1x-wrote-sz0*)
                       '(1 #x44000 2048)))
              ;; Bit-exact equivalence between vic-compose-fast-1slot and vic-compose-general:
              ;; pitch & block-linear, NV12 & NV21, RGBA8 & BGRA8, BT.601 & BT.709, odd/boundary widths & offsets
              (let ((out-fast #x50000)
                    (out-gen  #x54000)
                    (src-y    #x45000)
                    (src-c    #x47000))
                (labels ((run-equiv (name fmt oblk iblk vu sw sh sx0 sy0 dx0 dy0 rw rh bt709)
                           (let* ((bh 0)
                                  (iy-pitch (if (/= iblk 0) 64 256))
                                  (ic-pitch (if (/= iblk 0) 64 256))
                                  (oy-pitch (if (/= oblk 0) 128 256))
                                  (oy-ext (os.horizon.service::vic-plane-extent oy-pitch sh bh oblk))
                                  (iy-ext (os.horizon.service::vic-plane-extent iy-pitch 8 bh iblk))
                                  (ic-ext (os.horizon.service::vic-plane-extent ic-pitch 4 bh iblk))
                                  (rb (if (= fmt 32) 2 0)))
                             (dotimes (i iy-ext) (ww8 (+ src-y i) (logand (+ (* i 37) 17) #xFF)))
                             (dotimes (i ic-ext) (ww8 (+ src-c i) (logand (+ (* i 53) 91) #xFF)))
                             (dotimes (i oy-ext) (ww8 (+ out-fast i) #xA5) (ww8 (+ out-gen i) #xA5))
                             (dotimes (s 8) (setf (aref os.horizon.service::*vic-sl-on* s) 0))
                             (setf (aref os.horizon.service::*vic-sl-on* 0) 1
                                   (aref os.horizon.service::*vic-sl-vu* 0) vu
                                   (aref os.horizon.service::*vic-sl-mat-en* 0) 1
                                   (aref os.horizon.service::*vic-sl-mat-sh* 0) 0
                                   (aref os.horizon.service::*vic-sl-sx0* 0) sx0
                                   (aref os.horizon.service::*vic-sl-sy0* 0) sy0
                                   (aref os.horizon.service::*vic-sl-dx0* 0) dx0
                                   (aref os.horizon.service::*vic-sl-dy0* 0) dy0
                                   (aref os.horizon.service::*vic-sl-w* 0) rw
                                   (aref os.horizon.service::*vic-sl-h* 0) rh
                                   (aref os.horizon.service::*vic-sl-clo* 0) 0
                                   (aref os.horizon.service::*vic-sl-chi* 0) #x3FF
                                   (aref os.horizon.service::*vic-sl-alpha* 0) #x3FF
                                   (aref os.horizon.service::*vic-sl-iy-p* 0) src-y
                                   (aref os.horizon.service::*vic-sl-iy-lim* 0) iy-ext
                                   (aref os.horizon.service::*vic-sl-iy-pitch* 0) iy-pitch
                                   (aref os.horizon.service::*vic-sl-iy-h* 0) 8
                                   (aref os.horizon.service::*vic-sl-iy-bh* 0) bh
                                   (aref os.horizon.service::*vic-sl-iy-blk* 0) iblk
                                   (aref os.horizon.service::*vic-sl-ic-p* 0) src-c
                                   (aref os.horizon.service::*vic-sl-ic-lim* 0) ic-ext
                                   (aref os.horizon.service::*vic-sl-ic-pitch* 0) ic-pitch
                                   (aref os.horizon.service::*vic-sl-ic-h* 0) 4
                                   (aref os.horizon.service::*vic-sl-ic-bh* 0) bh
                                   (aref os.horizon.service::*vic-sl-ic-blk* 0) iblk)
                             (let ((coeffs (if bt709
                                               (list 298 0 459 (- (+ (* 298 64) (* 459 512)))
                                                     298 -55 -136 (+ (- (* 298 64)) (* 191 512))
                                                     298 541 0 (- (+ (* 298 64) (* 541 512))))
                                               (list 298 0 409 (- (+ (* 298 64) (* 409 512)))
                                                     298 -100 -208 (+ (- (* 298 64)) (* 308 512))
                                                     298 516 0 (- (+ (* 298 64) (* 516 512)))))))
                               (loop for c in coeffs for k from 0 do
                                 (setf (aref os.horizon.service::*vic-sl-mat* k) c)))
                             (let ((used-fast (os.horizon.service::vic-compose-fast-1slot
                                               0 out-fast oy-ext oy-pitch sw sh bh oblk
                                               0 0 sw sh 100 200 300 1023 rb)))
                               (os.horizon.service::vic-compose-general
                                out-gen oy-ext 0 0 oy-pitch 0 sh 4 bh oblk nil
                                0 0 sw sh 100 200 300 1023 rb vu)
                               (let ((mismatches 0))
                                 (dotimes (i oy-ext)
                                   (when (/= (wr8 (+ out-fast i)) (wr8 (+ out-gen i)))
                                     (setq mismatches (+ mismatches 1))))
                                 (check name (list used-fast mismatches) '(t 0)))))))
                  (run-equiv "VIC fast==general: pitch NV12->RGBA8 BT.601 16x6" 31 0 0 0 16 6 0 0 0 0 16 6 nil)
                  (run-equiv "VIC fast==general: block-linear NV12->RGBA8 BT.709 16x8" 31 1 1 0 16 8 0 0 0 0 16 8 t)
                  (run-equiv "VIC fast==general: block-linear NV21->BGRA8 BT.601 odd 17x5 sx0=1 dx0=1"
                             32 1 1 1 24 8 1 1 1 1 17 5 nil)
                  (run-equiv "VIC fast==general: pitch NV12->BGRA8 BT.709 odd 19x7 subrect+clear"
                             32 0 0 0 24 8 0 0 3 1 19 7 t)
                  ;; bh=1 (16-row GOB blocks) bit-exact equivalence + fallback triggers
                  (let* ((bh 1) (sw 16) (sh 16) (iy-pitch 64) (ic-pitch 64) (oy-pitch 64)
                         (oy-ext (os.horizon.service::vic-plane-extent oy-pitch sh bh 1))
                         (iy-ext (os.horizon.service::vic-plane-extent iy-pitch 16 bh 1))
                         (ic-ext (os.horizon.service::vic-plane-extent ic-pitch 8 bh 1)))
                    (dotimes (i iy-ext) (ww8 (+ src-y i) (logand (+ (* i 41) 7) #xFF)))
                    (dotimes (i ic-ext) (ww8 (+ src-c i) (logand (+ (* i 67) 29) #xFF)))
                    (dotimes (i oy-ext) (ww8 (+ out-fast i) #xA5) (ww8 (+ out-gen i) #xA5))
                    (dotimes (s 8) (setf (aref os.horizon.service::*vic-sl-on* s) 0))
                    (setf (aref os.horizon.service::*vic-sl-on* 0) 1
                          (aref os.horizon.service::*vic-sl-vu* 0) 0
                          (aref os.horizon.service::*vic-sl-mat-en* 0) 1
                          (aref os.horizon.service::*vic-sl-mat-sh* 0) 0
                          (aref os.horizon.service::*vic-sl-sx0* 0) 0 (aref os.horizon.service::*vic-sl-sy0* 0) 0
                          (aref os.horizon.service::*vic-sl-dx0* 0) 0 (aref os.horizon.service::*vic-sl-dy0* 0) 0
                          (aref os.horizon.service::*vic-sl-w* 0) 16 (aref os.horizon.service::*vic-sl-h* 0) 16
                          (aref os.horizon.service::*vic-sl-clo* 0) 0 (aref os.horizon.service::*vic-sl-chi* 0) #x3FF
                          (aref os.horizon.service::*vic-sl-alpha* 0) #x3FF
                          (aref os.horizon.service::*vic-sl-iy-p* 0) src-y (aref os.horizon.service::*vic-sl-iy-lim* 0) iy-ext
                          (aref os.horizon.service::*vic-sl-iy-pitch* 0) iy-pitch (aref os.horizon.service::*vic-sl-iy-h* 0) 16
                          (aref os.horizon.service::*vic-sl-iy-bh* 0) bh (aref os.horizon.service::*vic-sl-iy-blk* 0) 1
                          (aref os.horizon.service::*vic-sl-ic-p* 0) src-c (aref os.horizon.service::*vic-sl-ic-lim* 0) ic-ext
                          (aref os.horizon.service::*vic-sl-ic-pitch* 0) ic-pitch (aref os.horizon.service::*vic-sl-ic-h* 0) 8
                          (aref os.horizon.service::*vic-sl-ic-bh* 0) bh (aref os.horizon.service::*vic-sl-ic-blk* 0) 1)
                    (let ((used-fast (os.horizon.service::vic-compose-fast-1slot
                                      0 out-fast oy-ext oy-pitch sw sh bh 1
                                      0 0 sw sh 100 200 300 1023 0)))
                      (os.horizon.service::vic-compose-general
                       out-gen oy-ext 0 0 oy-pitch 0 sh 8 bh 1 nil
                       0 0 sw sh 100 200 300 1023 0 0)
                      (let ((mm 0))
                        (dotimes (i oy-ext)
                          (when (/= (wr8 (+ out-fast i)) (wr8 (+ out-gen i)))
                            (setq mm (+ mm 1))))
                        (check "VIC fast==general: block-linear bh=1 NV12->RGBA8 16x16"
                               (list used-fast mm) '(t 0))))
                    (let ((fb-dx (os.horizon.service::vic-compose-fast-1slot
                                  0 out-fast oy-ext oy-pitch sw sh bh 1
                                  2 0 sw sh 100 200 300 1023 0))
                          (fb-tx1 (os.horizon.service::vic-compose-fast-1slot
                                   0 out-fast oy-ext oy-pitch sw sh bh 1
                                   0 0 8 sh 100 200 300 1023 0))
                          (fb-lim (os.horizon.service::vic-compose-fast-1slot
                                   0 out-fast (- oy-ext 1) oy-pitch sw sh bh 1
                                   0 0 sw sh 100 200 300 1023 0))
                          (fb-mat (progn
                                    (setf (aref os.horizon.service::*vic-sl-mat-en* 0) 0)
                                    (os.horizon.service::vic-compose-fast-1slot
                                     0 out-fast oy-ext oy-pitch sw sh bh 1
                                     0 0 sw sh 100 200 300 1023 0))))
                      (check "VIC fast-1slot fallback guards (dx0<tx0, dx0+w>tx1, oylim<ext, mat-en=0)"
                             (list fb-dx fb-tx1 fb-lim fb-mat) '(nil nil nil nil))))))
            ;; Direct coverage for nvdec-stage-wmem (len < 8 and non-multiple-of-8) and nvdec-write-pic (fast-y/c odd cols4 + row-wrap)
            (let ((mh (lib:host-media-open lib:media-jpeg)))
              (dotimes (i 20) (ww8 (+ #x4A000 i) (logand (+ (* i 19) 5) #xFF)))
              (os.horizon.service::nvdec-stage-wmem mh 0 #x4A000 5)
              (let ((ok5 t))
                (dotimes (i 5)
                  (when (/= (aref lib::*ref-media-in* i) (wr8 (+ #x4A000 i))) (setq ok5 nil)))
                (os.horizon.service::nvdec-stage-wmem mh 3 #x4A000 13)
                (let ((ok13 t))
                  (dotimes (i 13)
                    (when (/= (aref lib::*ref-media-in* (+ 3 i)) (wr8 (+ #x4A000 i))) (setq ok13 nil)))
                  (check "nvdec-stage-wmem copies len<8 and non-multiple-of-8 at offset"
                         (list ok5 ok13) '(t t))))
              (let ((tw 12) (th 4)
                    (ty (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
                    (tu (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
                    (tv (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
                (let ((orig-w (symbol-function 'lib:host-media-width))
                      (orig-h (symbol-function 'lib:host-media-height))
                      (orig-s (symbol-function 'lib:host-media-sample)))
                  (setf (symbol-function 'lib:host-media-width) (lambda (h) (declare (ignore h)) tw)
                        (symbol-function 'lib:host-media-height) (lambda (h) (declare (ignore h)) th)
                        (symbol-function 'lib:host-media-sample)
                        (lambda (h ch idx)
                          (declare (ignore h))
                          (cond ((= ch 0) (aref ty idx))
                                ((= ch 1) (aref tu idx))
                                ((= ch 2) (aref tv idx))
                                ((= ch 4)
                                 (let ((b (* idx 4)))
                                   (logior (aref ty b) (ash (aref ty (+ b 1)) 8)
                                           (ash (aref ty (+ b 2)) 16) (ash (aref ty (+ b 3)) 24))))
                                ((= ch 8)
                                 (let ((p (* idx 2)))
                                   (logior (aref tu p) (ash (aref tv p) 8)
                                           (ash (aref tu (+ p 1)) 16) (ash (aref tv (+ p 1)) 24))))
                                (t 0))))
                  ;; nvdec-write-pic Case A: dw=pw=12, dh=4 (fast-y/fast-c, odd cols4=3 -> ww64 + ww32 tail)
                  (dotimes (i 48) (setf (aref ty i) (logand (+ (* i 7) 3) #xFF)))
                  (dotimes (i 12)
                    (setf (aref tu i) (logand (+ (* i 11) 13) #xFF)
                          (aref tv i) (logand (+ (* i 17) 23) #xFF)))
                  (let ((ok-a (os.horizon.service::nvdec-write-pic
                               mh (+ iova-b2 #x8000) (+ iova-b2 #x9000) 64 64 0 12 4 0))
                        (mm-a 0))
                    (dotimes (y 4)
                      (dotimes (x 12)
                        (let ((o (os.horizon.service::h1x-bl-offset x y 64 4 0)))
                          (when (/= (wr8 (+ #x48000 o)) (aref ty (+ (* y 12) x)))
                            (setq mm-a (+ mm-a 1))))))
                    (dotimes (y 2)
                      (dotimes (x 6)
                        (let ((o0 (os.horizon.service::h1x-bl-offset (* x 2) y 64 2 0))
                              (o1 (os.horizon.service::h1x-bl-offset (+ (* x 2) 1) y 64 2 0)))
                          (when (/= (wr8 (+ #x49000 o0)) (aref tu (+ (* y 6) x)))
                            (setq mm-a (+ mm-a 1)))
                          (when (/= (wr8 (+ #x49000 o1)) (aref tv (+ (* y 6) x)))
                            (setq mm-a (+ mm-a 1))))))
                    ;; nvdec-write-pic Case B: dw=14 > surf-w=10 (row-wrap/fallback path, bh=1)
                    (setq tw 14 th 4)
                    (dotimes (i 56) (setf (aref ty i) (logand (+ (* i 13) 9) #xFF)))
                    (dotimes (i 14)
                      (setf (aref tu i) (logand (+ (* i 29) 4) #xFF)
                            (aref tv i) (logand (+ (* i 31) 6) #xFF)))
                    (let ((ok-b (os.horizon.service::nvdec-write-pic
                                 mh (+ iova-b2 #xA000) (+ iova-b2 #xC000) 64 64 1 10 4 0))
                          (mm-b 0))
                      (dotimes (y 4)
                        (dotimes (x 10)
                          (let ((o (os.horizon.service::h1x-bl-offset x y 64 4 1)))
                            (when (/= (wr8 (+ #x4A000 o)) (aref ty (+ (* y 14) x)))
                              (setq mm-b (+ mm-b 1))))))
                      (dotimes (y 2)
                        (dotimes (x 5)
                          (let ((o0 (os.horizon.service::h1x-bl-offset (* x 2) y 64 2 1))
                                (o1 (os.horizon.service::h1x-bl-offset (+ (* x 2) 1) y 64 2 1)))
                            (when (/= (wr8 (+ #x4C000 o0)) (aref tu (+ (* y 7) x)))
                              (setq mm-b (+ mm-b 1)))
                            (when (/= (wr8 (+ #x4C000 o1)) (aref tv (+ (* y 7) x)))
                              (setq mm-b (+ mm-b 1))))))
                      (check "nvdec-write-pic fast-y/c odd cols4 and row-wrap bh=1"
                             (list ok-a mm-a ok-b mm-b) '(t 0 t 0))))
                  (setf (symbol-function 'lib:host-media-width) orig-w
                        (symbol-function 'lib:host-media-height) orig-h
                        (symbol-function 'lib:host-media-sample) orig-s)))
              (lib:host-media-close mh))
              ;; Switch output surface to 2-plane pitch-linear NV12 (fmt=68) at #x5C000 (Y) + #x5D000 (UV)
              (ww64 (+ #x40000 #x20) (logior 68 (ash 3 32) (ash 3 46)))
              (ww64 (+ #x40000 #x28) (logior 255 (ash 127 32)))
              (let ((vwords3 (list (logior (ash 1 28) (ash #x10 16) 2) #x100 (ash (+ iova-b2 #x1000) -8)
                                   (logior (ash 1 28) (ash #x10 16) 2) #x101 (ash (+ iova-b2 #x2000) -8)
                                   (logior (ash 1 28) (ash #x10 16) 2) #x1C2 (ash iova-b2 -8)
                                   (logior (ash 1 28) (ash #x10 16) 2) #x1C8 (ash (+ iova-b2 #x1C000) -8)
                                   (logior (ash 1 28) (ash #x10 16) 2) #x1C9 (ash (+ iova-b2 #x1D000) -8)
                                   (logior (ash 1 28) (ash #x10 16) 2) #xC0 0)))
                (loop for w in vwords3 for i from 0 do (ww32 (+ #x30400 (* 4 i)) w))
                (clear-in #x34) (put 0 1) (put 8 1) (put 12 1)
                (put #x10 h-cb) (put #x14 #x400) (put #x18 (length vwords3))
                (put #x1C sp-vic) (put #x20 1)
                (setq *test-h1x-wrote-n* 0 *test-h1x-wrote-va0* 0 *test-h1x-wrote-sz0* 0
                      *test-h1x-wrote-va1* 0 *test-h1x-wrote-sz1* 0)
                (check "VIC 2-plane NV12 notifies both luma and chroma spans"
                       (list (io vic #xC0340001 #x34)
                             *test-h1x-wrote-n* *test-h1x-wrote-va0* *test-h1x-wrote-sz0*
                             *test-h1x-wrote-va1* *test-h1x-wrote-sz1*)
                       '(0 2 #x5C000 1024 #x5D000 512))))
            ;; host1x UNMAP_BUFFER (#xA)
            (clear-in 16) (put 0 1) (put 8 h-b2)
            (check "host1x UNMAP_BUFFER accepts unmap ioctl"
                   (io nvdec #xC014000A 16)
                   0)))))
  ;; INvDrvServices session lifecycle + ctrl 0x17/0x18
  (request 4 3 (list #x10000) :copy (list #xFFFF8001 0))
  (check "INvDrvServices Initialize" (list (ask *nv* "Initialize" 1) (reply32 0)) '(0 0))
  (request 4 5 (list *ctrl* 1) :copy (list 0))
  (check "INvDrvServices MapSharedMem" (list (ask *nv* "MapSharedMem" 1) (reply32 0)) '(0 0))
  (request 4 8 (words64 #x77) :pid t)
  (check "INvDrvServices SetAruid" (list (ask *nv* "SetAruid" 1) (reply32 0)) '(0 0))
  (request 4 10 (list #x10000) :copy (list 0))
  (check "INvDrvServices InitializeDevtools" (list (ask *nv* "InitializeDevtools" 1) (reply32 0)) '(0 0))
  (clear-in 8)
  (check "nvhost-ctrl MODULE_MUTEX (0x17) & REGRDWR (0x18)"
         (list (ctl *ctrl* #xC0080017 8) (ctl *ctrl* #xC0080018 8))
         '(0 0))
  ;; Free nvmap handles -> drops IOVAs cleanly; close host1x fds -> frees syncpoints cleanly
  (nvfree h-cb) (nvfree h-st) (nvfree h-pic) (nvfree h-b2)
  (check "nvmap FREE clears host1x IOVA table"
         os.horizon.service::*h1x-niova* 0)
  (nv-close vctl) (nv-close vic) (nv-close nvdec)))

(defparameter *taken* (loop for i from 0 below 120
                            for fd = (first (nv-open "/dev/nvhost-gpu"))
                            collect (progn (clear-in 32) (io fd #xC020481A 32) (got 12))))
(check "each channel its own syncpoint, 20 to 127, then none"
       (list (count-if (lambda (id) (<= 20 id 127)) *taken*) (count 0 *taken*) (length (remove-duplicates *taken*)))
       '(106 14 107))

(format t "~%---- host-thread mode: nvdrv-reset without sched_lock must not leak lock~%")
(let ((saved-host sched:*sched-host*))
  (setq sched:*sched-host* 1)
  (sched:host-sched-unlock)
  (check "sched_lock starts unheld in host mode" (sched:host-sched-held) 0)
  (os.horizon.service::nv-gpu-nvdec-invalidate-ch-unlocked 0)
  (check "nv-gpu-nvdec-invalidate-ch-unlocked leaves sched_lock unheld"
         (sched:host-sched-held) 0)
  (os.horizon.service::nvdrv-reset)
  (check "nvdrv-reset leaves sched_lock unheld"
         (sched:host-sched-held) 0)
  (sched:host-sched-lock)
  (let ((held-locked (sched:host-sched-held)))
    (os.horizon.service::nv-gpu-nvdec-invalidate-ch-unlocked 0)
    (let ((held-after-held-call (sched:host-sched-held)))
      (sched:host-sched-wait 0 0)
      (sched:host-sched-unlock)
      (check "subsequent host-sched-lock/invalidate/wait/unlock succeeds cleanly"
             (list held-locked held-after-held-call (sched:host-sched-held)) '(1 1 0))))
  (setq sched:*sched-host* saved-host))
