;; Unit tests for async GPU no-steal nvdrv/vi paths:
;; (a) nv-ioctl-needs-wait-idle-p returns NIL for GPU-safe ctrl/ctrlgpu/nvmap ioctls
;;     when the dedicated :gpu-thread worker is active (while NVMAP_FREE 5 still drains);
;; (b) *nv-tex-forget-pending* defers mx-tex-units-forget while *nv-gpu-busy* /= 0 and
;;     drains cleanly at the top of nv-gpu-run-unlocked;
;; (c) deterministic / non-worker / MLE modes ((nv-gpu-async-worker-p) = NIL) preserve
;;     100% identical behavior.
(in-package :os.horizon.ipc)

(defconstant +in+ (+ +buf+ #x1000))
(defconstant +out+ (+ +buf+ #x3000))
(defconstant +x+ (+ +buf+ #x5000))
(defun put (off v) (ww32 (+ +in+ off) v))
(defun got (off) (wr32 (+ +out+ off)))
(defun clear-in (n) (dotimes (i n) (ww8 (+ +in+ i) 0)))

(defparameter *test-forget-calls* 0)
(defparameter *test-coherence-calls* 0)
(defparameter *test-flush-calls* 0)
(defparameter *test-mx-held-calls* 0)
(defparameter *test-mx-held* 0)
(defparameter *test-held-clears-waiters* 0)
(defparameter *test-gpu-wake-calls* 0)
(defparameter *test-wake-clears-waiters* 0)

(defun dev.gpu.nvgpu:mx-channel-held-p (ch)
  (declare (type (unsigned-byte 32) ch) (ignorable ch))
  (setq *test-mx-held-calls* (+ *test-mx-held-calls* 1))
  (when (/= *test-held-clears-waiters* 0)
    (setq os.horizon.service::*nv-gpu-waiters* 0))
  (if (/= *test-mx-held* 0) 1 0))

(defun os.horizon.service::nv-gpu-wake-waiters ()
  (setq *test-gpu-wake-calls* (+ *test-gpu-wake-calls* 1))
  (when (/= *test-wake-clears-waiters* 0)
    (setq os.horizon.service::*nv-gpu-waiters* 0))
  nil)

(defun dev.gpu.nvgpu:mx-tex-units-forget (mask)
  (declare (type (unsigned-byte 32) mask) (ignorable mask))
  (setq *test-forget-calls* (+ *test-forget-calls* 1))
  nil)

(defun dev.gpu.nvgpu:mx-syncpt-bump-coherence ()
  (setq *test-coherence-calls* (+ *test-coherence-calls* 1))
  nil)

(defun dev.gpu.nvgpu:mx-flush-targets ()
  (setq *test-flush-calls* (+ *test-flush-calls* 1))
  nil)

(boot)
(defparameter *nv* (open-service "nvdrv"))

(defun nv-open (path)
  (put-string +x+ path 64)
  (request 4 0 '() :a (list (list +x+ (length path))))
  (ipc-request *nv* +msg+ +msg-size+)
  (reply-data)
  (list (reply32 0) (reply32 1)))

(defun make-ioctl-cmd (grp nr size)
  (logior #xC0000000 (ash size 16) (ash grp 8) nr))

(defun needs-wait (fd grp nr size)
  (os.horizon.service::nv-ioctl-needs-wait-idle-p
   fd (make-ioctl-cmd grp nr size) +in+ size size 0 0 0))

(defparameter *nvmap* (first (nv-open "/dev/nvmap")))
(defparameter *ctrl* (first (nv-open "/dev/nvhost-ctrl")))
(defparameter *ctrlgpu* (first (nv-open "/dev/nvhost-ctrl-gpu")))
(defparameter *gpu* (first (nv-open "/dev/nvhost-gpu")))

;;; ---- (c) deterministic / non-worker / MLE mode -----------------------------------------
(format t "~%---- nvdrv async: non-worker / deterministic / MLE baseline~%")
(let ((saved-host sched:*sched-host*)
      (saved-det sched::*sched-conc-deterministic*)
      (w (aref sched::*unit-worker* os.horizon.service::+nv-gpu-unit+)))
  (let ((saved-uh (aref sched::*unit-host* w)))
    (setq sched:*sched-host* 0 sched::*sched-conc-deterministic* 1)
    (setf (aref sched::*unit-host* w) 0)
    (check "nv-gpu-async-worker-p is NIL when not in host mode"
           (os.horizon.service::nv-gpu-async-worker-p) nil)
    (check "non-worker: SYNCPT_READ still drains"
           (needs-wait *ctrl* 0 #x14 8) t)
    (check "non-worker: EVENT_WAIT_ASYNC still drains"
           (needs-wait *ctrl* 0 #x1E 16) t)
    (clear-in 16) (put 0 1) (put 4 10) (put 8 0)
    (check "non-worker: SYNCPT_WAIT(timeout=0) still drains"
           (needs-wait *ctrl* 0 #x16 16) t)
    (check "non-worker: GET_GPU_TIME still drains"
           (needs-wait *ctrlgpu* #x47 #x1C 16) t)
    (check "non-worker: NVMAP_PARAM still drains"
           (needs-wait *nvmap* 1 9 12) t)
    (check "non-worker: NVMAP_FREE still drains"
           (needs-wait *nvmap* 1 5 24) t)
    ;; Even with host mode on, if unit-host is 0 or deterministic=1, async-worker-p stays NIL
    (setq sched:*sched-host* 1 sched::*sched-conc-deterministic* 1)
    (setf (aref sched::*unit-host* w) 1)
    (check "nv-gpu-async-worker-p is NIL when deterministic=1"
           (os.horizon.service::nv-gpu-async-worker-p) nil)
    (setq sched::*sched-conc-deterministic* 0)
    (setf (aref sched::*unit-host* w) 0)
    (check "nv-gpu-async-worker-p is NIL when unit-host=0"
           (os.horizon.service::nv-gpu-async-worker-p) nil)
    (setf (aref sched::*unit-host* w) saved-uh)
    (setq sched:*sched-host* saved-host sched::*sched-conc-deterministic* saved-det)))

;;; ---- (a) active :gpu-thread worker mode ------------------------------------------------
(core:build-case
 (:gpu-thread
  (format t "~%---- nvdrv async: active :gpu-thread worker mode~%")
  (let* ((saved-host sched:*sched-host*)
         (saved-det sched::*sched-conc-deterministic*)
         (saved-stop sched::*sched-stop*)
         (w (aref sched::*unit-worker* os.horizon.service::+nv-gpu-unit+))
         (saved-uh (aref sched::*unit-host* w))
         (saved-parked (aref sched::*unit-parked* w)))
    (setq sched:*sched-host* 1
          sched::*sched-conc-deterministic* 0
          sched::*sched-stop* sched::sched-stop-running)
    (setf (aref sched::*unit-host* w) 1)
    (setf (aref sched::*unit-parked* w) 0)
    (check "nv-gpu-async-worker-p is T with :gpu-thread + host + conc + unit-host=1"
           (os.horizon.service::nv-gpu-async-worker-p) t)
    (setf (aref sched::*unit-parked* w) 1)
    (check "nv-gpu-async-worker-p is NIL when unit-parked=1"
           (os.horizon.service::nv-gpu-async-worker-p) nil)
    (setf (aref sched::*unit-parked* w) 0)
    (setq sched::*sched-stop* (+ sched::sched-stop-running 1))
    (check "nv-gpu-async-worker-p is NIL when sched-stop /= running"
           (os.horizon.service::nv-gpu-async-worker-p) nil)
    (setq sched::*sched-stop* sched::sched-stop-running)
    (check "nv-gpu-async-worker-p is T again when running and unparked"
           (os.horizon.service::nv-gpu-async-worker-p) t)
    ;; dev-ctrl GPU-safe ioctls
    (check "ctrl SYNCPT_READ (#x14) skips wait-idle"
           (needs-wait *ctrl* 0 #x14 8) nil)
    (check "ctrl SYNCPT_READ_MAX (#x1A) skips wait-idle"
           (needs-wait *ctrl* 0 #x1A 8) nil)
    (check "ctrl GET_CONFIG (#x1B) skips wait-idle"
           (needs-wait *ctrl* 0 #x1B 16) nil)
    (check "ctrl MODULE_MUTEX (#x17) skips wait-idle"
           (needs-wait *ctrl* 0 #x17 8) nil)
    (check "ctrl MODULE_REGRDWR (#x18) skips wait-idle"
           (needs-wait *ctrl* 0 #x18 8) nil)
    (check "ctrl EVENT_CLEAR_WAIT (#x1C) skips wait-idle"
           (needs-wait *ctrl* 0 #x1C 4) nil)
    (check "ctrl EVENT_WAIT_ASYNC (#x1E) skips wait-idle"
           (needs-wait *ctrl* 0 #x1E 16) nil)
    (check "ctrl EVENT_REGISTER (#x1F) skips wait-idle"
           (needs-wait *ctrl* 0 #x1F 4) nil)
    (check "ctrl EVENT_UNREGISTER (#x20) skips wait-idle"
           (needs-wait *ctrl* 0 #x20 4) nil)
    (check "ctrl EVENT_KILL (#x21) skips wait-idle"
           (needs-wait *ctrl* 0 #x21 8) nil)
    (check "ctrl SYNCPT_INCR (#x15) still drains"
           (needs-wait *ctrl* 0 #x15 4) t)
    ;; dev-ctrl #x16 / #x19 / #x1D: timeout=0 or reached -> NIL; unreached + timeout>0 -> T
    (clear-in 16) (put 0 1) (put 4 50) (put 8 0)
    (check "ctrl SYNCPT_WAIT (#x16) timeout=0 skips wait-idle"
           (needs-wait *ctrl* 0 #x16 16) nil)
    (check "ctrl SYNCPT_WAITEX (#x19) timeout=0 skips wait-idle"
           (needs-wait *ctrl* 0 #x19 16) nil)
    (check "ctrl EVENT_WAIT (#x1D) timeout=0 skips wait-idle"
           (needs-wait *ctrl* 0 #x1D 16) nil)
    (clear-in 16) (put 0 1) (put 4 0) (put 8 1000)
    (check "ctrl SYNCPT_WAIT (#x16) already-reached skips wait-idle"
           (needs-wait *ctrl* 0 #x16 16) nil)
    (clear-in 16) (put 0 1) (put 4 50) (put 8 1000)
    (check "ctrl SYNCPT_WAIT (#x16) unreached + timeout>0 drains"
           (needs-wait *ctrl* 0 #x16 16) t)
    ;; dev-ctrlgpu GPU-safe ioctls
    (check "ctrlgpu GET_GPU_TIME (#x1C) skips wait-idle"
           (needs-wait *ctrlgpu* #x47 #x1C 16) nil)
    (check "ctrlgpu GET_CHARACTERISTICS (#x05) skips wait-idle"
           (needs-wait *ctrlgpu* #x47 #x05 16) nil)
    (check "ctrlgpu GET_TPC_MASKS (#x06) skips wait-idle"
           (needs-wait *ctrlgpu* #x47 #x06 20) nil)
    (check "ctrlgpu NUM_VSMS (#x13) skips wait-idle"
           (needs-wait *ctrlgpu* #x47 #x13 8) nil)
    (check "ctrlgpu VSMS_MAPPING (#x14) skips wait-idle"
           (needs-wait *ctrlgpu* #x47 #x14 8) nil)
    (check "ctrlgpu PMU_GET_GPU_LOAD (#x15) skips wait-idle"
           (needs-wait *ctrlgpu* #x47 #x15 4) nil)
    ;; dev-nvmap GPU-safe ioctls vs FREE
    (check "nvmap CREATE (1) skips wait-idle"
           (needs-wait *nvmap* 1 1 8) nil)
    (check "nvmap FROM_ID (3) skips wait-idle"
           (needs-wait *nvmap* 1 3 8) nil)
    (check "nvmap ALLOC (4) skips wait-idle"
           (needs-wait *nvmap* 1 4 32) nil)
    (check "nvmap PARAM (9) skips wait-idle"
           (needs-wait *nvmap* 1 9 12) nil)
    (check "nvmap GET_ID (#xE) skips wait-idle"
           (needs-wait *nvmap* 1 #xE 8) nil)
    (check "nvmap FREE (5) still drains"
           (needs-wait *nvmap* 1 5 24) t)
    ;; ctrl-event-wait async=1 must NOT steal into nv-gpu-run when unreached
    (let ((turns-before os.horizon.service::*nv-gpu-turns*))
      (dotimes (i 16) (setf (aref os.horizon.service::*nv-d* i) 0))
      (os.horizon.service::sd32 0 1)
      (os.horizon.service::sd32 4 50)
      (os.horizon.service::sd32 8 1000)
      (os.horizon.service::sd32 12 0)
      (let ((res (os.horizon.service::ctrl-event-wait *ctrl* 1)))
        (check "ctrl-event-wait async=1 returns nv-timeout without running GPU"
               (list res (= os.horizon.service::*nv-gpu-turns* turns-before))
               (list os.horizon.service::nv-timeout t))))
    (setf (aref sched::*unit-parked* w) saved-parked)
    (setf (aref sched::*unit-host* w) saved-uh)
    (setq sched:*sched-host* saved-host
          sched::*sched-conc-deterministic* saved-det
          sched::*sched-stop* saved-stop)))
 (t
  (format t "~%---- nvdrv async: MLE build (:gpu-thread disabled)~%")
  (let* ((saved-host sched:*sched-host*)
         (saved-det sched::*sched-conc-deterministic*)
         (w (aref sched::*unit-worker* os.horizon.service::+nv-gpu-unit+))
         (saved-uh (aref sched::*unit-host* w)))
    (setq sched:*sched-host* 1 sched::*sched-conc-deterministic* 0)
    (setf (aref sched::*unit-host* w) 1)
    (check "MLE build: nv-gpu-async-worker-p is always NIL"
           (os.horizon.service::nv-gpu-async-worker-p) nil)
    (check "MLE build: GET_GPU_TIME still drains"
           (needs-wait *ctrlgpu* #x47 #x1C 16) t)
    (setf (aref sched::*unit-host* w) saved-uh)
    (setq sched:*sched-host* saved-host sched::*sched-conc-deterministic* saved-det))))

;;; ---- (b) *nv-tex-forget-pending*, work-pending, and i2m/coherence flush ----------------
(format t "~%---- nvdrv async: *nv-tex-forget-pending* defer and drain~%")
(setq *test-forget-calls* 0 *test-coherence-calls* 0 *test-flush-calls* 0)
(setq os.horizon.service::*nv-tex-forget-pending* 0)
(setq os.horizon.service::*nv-gpu-busy* 1)
(os.horizon.service::nv-tex-units-forget-safe)
(check "when *nv-gpu-busy*=1, forget is deferred (pending=1, calls=0)"
       (list os.horizon.service::*nv-tex-forget-pending* *test-forget-calls*)
       '(1 0))
(setq os.horizon.service::*nv-gpu-busy* 0)
(os.horizon.service::nv-gpu-run-unlocked 0)
(check "nv-gpu-run-unlocked drains *nv-tex-forget-pending* (pending=0, calls=1)"
       (list os.horizon.service::*nv-tex-forget-pending* *test-forget-calls*)
       '(0 1))
(os.horizon.service::nv-tex-units-forget-safe)
(check "when *nv-gpu-busy*=0, forget runs immediately (pending=0, calls=2)"
       (list os.horizon.service::*nv-tex-forget-pending* *test-forget-calls*)
       '(0 2))
;; nv-syncpt-ok-flush: clean path calls mx-syncpt-bump-coherence; *mx-i2m-pending* triggers mx-flush-targets
(setq dev.gpu.nvgpu:*mx-i2m-pending* 0 dev.gpu.nvgpu:*mx-zpass-n* 0)
(check "mx-flush-targets-needed-p is NIL when i2m and zpass are 0"
       (dev.gpu.nvgpu:mx-flush-targets-needed-p) nil)
(os.horizon.service::nv-syncpt-ok-flush)
(check "nv-syncpt-ok-flush clean path bumps coherence without full flush"
       (list *test-flush-calls* *test-coherence-calls* *test-forget-calls*)
       '(0 1 3))
(setq dev.gpu.nvgpu:*mx-i2m-pending* 1)
(check "mx-flush-targets-needed-p is T when *mx-i2m-pending* /= 0"
       (dev.gpu.nvgpu:mx-flush-targets-needed-p) t)
(os.horizon.service::nv-syncpt-ok-flush)
(check "nv-syncpt-ok-flush with *mx-i2m-pending* runs full mx-flush-targets"
       (list *test-flush-calls* *test-coherence-calls* *test-forget-calls*)
       '(1 1 4))
(setq dev.gpu.nvgpu:*mx-i2m-pending* 0)
;; nv-gpu-work-pending-p covers mode=1 direct-submitted *mx-njobs* and *nv-gpu-kick*
(let ((saved-kick os.horizon.service::*nv-gpu-kick*)
      (saved-njobs dev.gpu.nvgpu:*mx-njobs*)
      (saved-stage os.horizon.service::*nv-stage-njobs*)
      (saved-busy os.horizon.service::*nv-gpu-busy*))
  (setq os.horizon.service::*nv-gpu-kick* 0 dev.gpu.nvgpu:*mx-njobs* 0
        os.horizon.service::*nv-stage-njobs* 0 os.horizon.service::*nv-gpu-busy* 0)
  (check "nv-gpu-work-pending-p is NIL when completely idle"
         (os.horizon.service::nv-gpu-work-pending-p) nil)
  (setq dev.gpu.nvgpu:*mx-njobs* 1)
  (check "nv-gpu-work-pending-p is T when direct-submitted *mx-njobs* > 0"
         (os.horizon.service::nv-gpu-work-pending-p) t)
  (setq dev.gpu.nvgpu:*mx-njobs* 0 os.horizon.service::*nv-gpu-kick* 1)
  (check "nv-gpu-work-pending-p is T when *nv-gpu-kick* = 1"
         (os.horizon.service::nv-gpu-work-pending-p) t)
  (setq os.horizon.service::*nv-gpu-kick* saved-kick dev.gpu.nvgpu:*mx-njobs* saved-njobs
        os.horizon.service::*nv-stage-njobs* saved-stage os.horizon.service::*nv-gpu-busy* saved-busy))
(setq os.horizon.service::*nv-tex-forget-pending* 1)
(os.horizon.service::nvdrv-reset)
(check "nvdrv-reset clears *nv-tex-forget-pending*"
       os.horizon.service::*nv-tex-forget-pending* 0)

;;; ---- (d) parked GPU worker: nv-gpu-wait-idle + services-drain deadlock/stall regression
(format t "~%---- nvdrv async: parked worker nv-gpu-wait-idle and services-drain~%")
(let* ((saved-host sched:*sched-host*)
       (saved-det sched::*sched-conc-deterministic*)
       (saved-stop sched::*sched-stop*)
       (w (aref sched::*unit-worker* os.horizon.service::+nv-gpu-unit+))
       (saved-uh (aref sched::*unit-host* w))
       (saved-parked (aref sched::*unit-parked* w))
       (saved-stage os.horizon.service::*nv-stage-njobs*)
       (saved-njobs dev.gpu.nvgpu:*mx-njobs*)
       (saved-kick os.horizon.service::*nv-gpu-kick*)
       (saved-busy os.horizon.service::*nv-gpu-busy*)
       (saved-waiters os.horizon.service::*nv-gpu-waiters*))
  (setq sched:*sched-host* 1
        sched::*sched-conc-deterministic* 0
        sched::*sched-stop* sched::sched-stop-running)
  (setf (aref sched::*unit-host* w) 1)
  (setf (aref sched::*unit-parked* w) 1)
  ;; 1. nv-gpu-wait-idle inline fallback drains direct-submitted *mx-njobs*=1 when worker is parked
  (setf (aref dev.gpu.nvgpu::*job-chan* 0) 0
        (aref dev.gpu.nvgpu::*job-n* 0) 0
        (aref dev.gpu.nvgpu::*mx-park* 0) 0)
  (setq os.horizon.service::*nv-stage-njobs* 0
        dev.gpu.nvgpu:*mx-njobs* 1
        os.horizon.service::*nv-gpu-kick* 0
        os.horizon.service::*nv-gpu-busy* 0
        os.horizon.service::*nv-gpu-waiters* 0
        *test-mx-held-calls* 0
        *test-mx-held* 0
        *test-held-clears-waiters* 0)
  (os.horizon.service::nv-gpu-wait-idle)
  (check "nv-gpu-wait-idle with unit-parked=1 drains *mx-njobs* inline"
         (list dev.gpu.nvgpu:*mx-njobs* *test-mx-held-calls*)
         '(0 1))
  ;; 2. nv-gpu-wait-idle inline fallback exits cleanly on stalled *mx-njobs*=1 (no spin)
  (setf (aref dev.gpu.nvgpu::*job-chan* 0) 0
        (aref dev.gpu.nvgpu::*job-n* 0) 0)
  (setq os.horizon.service::*nv-stage-njobs* 0
        dev.gpu.nvgpu:*mx-njobs* 1
        *test-mx-held-calls* 0
        *test-mx-held* 1)
  (os.horizon.service::nv-gpu-wait-idle)
  (check "nv-gpu-wait-idle with unit-parked=1 escapes stalled *mx-njobs* cleanly"
         (list dev.gpu.nvgpu:*mx-njobs* *test-mx-held-calls*)
         '(1 1))
  ;; 3 & 4. services-drain (active only when :threads-host is compiled in)
  (core:build-case
   (:threads-host
    ;; 3. services-drain with unit-parked=1, *nv-stage-njobs*=0, *mx-njobs*=1, *nv-gpu-waiters*=1 drains inline
    (setf (aref dev.gpu.nvgpu::*job-chan* 0) 0
          (aref dev.gpu.nvgpu::*job-n* 0) 0)
    (setq os.horizon.service::*nv-stage-njobs* 0
          dev.gpu.nvgpu:*mx-njobs* 1
          os.horizon.service::*nv-gpu-kick* 0
          os.horizon.service::*nv-gpu-busy* 0
          os.horizon.service::*nv-gpu-waiters* 1
          *test-mx-held-calls* 0
          *test-mx-held* 0
          *test-held-clears-waiters* 1)
    (os.horizon.service::services-drain)
    (check "services-drain with parked worker + waiter drains *mx-njobs* inline"
           (list dev.gpu.nvgpu:*mx-njobs* os.horizon.service::*nv-gpu-waiters* *test-mx-held-calls*)
           '(0 0 1))
    ;; 4. services-drain with parked worker + stalled *mx-njobs*=1 + waiter wakes waiters and escapes
    (setf (aref dev.gpu.nvgpu::*job-chan* 0) 0
          (aref dev.gpu.nvgpu::*job-n* 0) 0)
    (setq os.horizon.service::*nv-stage-njobs* 0
          dev.gpu.nvgpu:*mx-njobs* 1
          os.horizon.service::*nv-gpu-kick* 0
          os.horizon.service::*nv-gpu-busy* 0
          os.horizon.service::*nv-gpu-waiters* 1
          *test-mx-held-calls* 0
          *test-mx-held* 1
          *test-held-clears-waiters* 0
          *test-gpu-wake-calls* 0
          *test-wake-clears-waiters* 1)
    (os.horizon.service::services-drain)
    (check "services-drain with stalled *mx-njobs* + waiter wakes waiters and escapes"
           (list dev.gpu.nvgpu:*mx-njobs* os.horizon.service::*nv-gpu-waiters*
                 *test-mx-held-calls* *test-gpu-wake-calls*)
           '(1 0 1 1)))
   (t nil))
  (setq *test-mx-held* 0 *test-held-clears-waiters* 0 *test-wake-clears-waiters* 0)
  (setf (aref sched::*unit-parked* w) saved-parked)
  (setf (aref sched::*unit-host* w) saved-uh)
  (setq sched:*sched-host* saved-host
        sched::*sched-conc-deterministic* saved-det
        sched::*sched-stop* saved-stop
        os.horizon.service::*nv-stage-njobs* saved-stage
        dev.gpu.nvgpu:*mx-njobs* saved-njobs
        os.horizon.service::*nv-gpu-kick* saved-kick
        os.horizon.service::*nv-gpu-busy* saved-busy
        os.horizon.service::*nv-gpu-waiters* saved-waiters))
