;; NVN sync, events (puller syncpoints & semaphores) and proc-address / A64 trap dispatch tests.
(in-package :sys.nx.nvn)

(defun t-put-cstr (addr text)
  (loop for c across text for i from 0 do (nw8 (+ addr i) (char-code c)))
  (nw8 (+ addr (length text)) 0)
  addr)

(defparameter *t-forget-calls* 0)
(defun dev.gpu.nvgpu:mx-tex-units-forget (remapped)
  (declare (type (unsigned-byte 8) remapped) (ignore remapped))
  (setq *t-forget-calls* (+ *t-forget-calls* 1))
  nil)

(t-reset)

(let* ((objs (t-setup-basic))
       (dev (first objs))
       (mp (second objs))
       (q1 (third objs))
       (cb (fourth objs))
       (qb2 (+ +t-obj-base+ #x500))
       (q2 (+ +t-obj-base+ #x540))
       (snc (+ +t-obj-base+ #x600))
       (snc2 (+ +t-obj-base+ #x620))
       (evb (+ +t-obj-base+ #x640))
       (ev (+ +t-obj-base+ #x660))
       (handles (+ +t-obj-base+ #x700))
       (strbuf (+ +t-obj-base+ #x800)))
  ;; open second queue q2
  (nvn-queue-builder-set-defaults qb2)
  (nvn-queue-builder-set-device qb2 dev)
  (nvn-queue-initialize q2 qb2)

  ;; 1. QueueFenceSync -> SyncWait (syncpoint allocated from nvdrv, distinct from channel number)
  (nvn-sync-initialize snc dev)
  (nvn-sync-initialize snc2 dev)
  (t-check "SyncWait fails before anything fences it" (nvn-sync-wait snc 0) +nvn-sync-failed+)
  (t-check "SyncWait fails with timeout before anything fences it" (nvn-sync-wait snc #xffffffffffffffff) +nvn-sync-failed+)
  (nvn-queue-fence-sync q1 snc 0 0)
  (nvn-queue-fence-sync q1 snc2 0 0)
  (let ((sp1 (nr32 (+ snc +snc-syncpt+)))
        (sp2 (nr32 (+ snc2 +snc-syncpt+)))
        (ch1 (nvn-queue-channel q1)))
    (t-check "syncpoint not channel number" (/= sp1 ch1) t)
    (t-check "syncpoint in nvdrv range" (and (>= sp1 +syncpt-first+) (< sp1 +channels+)) t)
    (t-check "second sync gets distinct syncpoint" (and (/= sp2 sp1) (/= sp2 ch1)) t))
  (t-check "SyncWait satisfies after FenceSync" (nvn-sync-wait snc 0) +nvn-sync-condition-satisfied+)
  (t-check "SyncWait already signaled on 2nd call" (nvn-sync-wait snc 0) +nvn-sync-already-signaled+)
  (t-check "SyncWait satisfies snc2" (nvn-sync-wait snc2 0) +nvn-sync-already-signaled+)
  (nvn-sync-finalize snc2)
  (t-check "SyncWait fails after FinalizeSync" (nvn-sync-wait snc2 0) +nvn-sync-failed+)

  ;; 2. NVNevent: q2 waits on event == 7, then q1 signals event = 7 -> both complete
  (nvn-event-builder-set-defaults evb)
  (nvn-event-builder-set-storage evb mp #x12000)
  (nvn-event-initialize ev evb)
  (nvn-event-signal ev +nvn-event-signal-write+ 0)
  (t-check "event initial value" (nvn-event-get-value ev) 0)

  ;; record wait-event on cb, submit to q2 and flush -> q2 parks on semaphore
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-wait-event cb ev +nvn-event-wait-equal+ 7)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q2 1 handles)
  (nvn-queue-flush q2)
  (t-check "q2 parked waiting for event" (mx-parked (nvn-queue-channel q2)) 1)

  ;; record signal-event(7) on cb, submit to q1 and flush -> q1 releases semaphore, q2 wakes!
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-signal-event cb ev +nvn-event-signal-write+ 2 0 7)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q1 1 handles)
  (nvn-queue-flush q1)
  (t-check "event signaled to 7" (nvn-event-get-value ev) 7)
  (t-check "q2 unparked after signal" (mx-parked (nvn-queue-channel q2)) 0)

  ;; 2b. CommandBufferSignalEvent ADD mode (including 32-bit wrap) & WaitEvent + FenceSync wakeup
  (nvn-event-signal ev +nvn-event-signal-write+ #xa50000)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-signal-event cb ev +nvn-event-signal-add+ 2 0 #x1234)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q1 1 handles)
  (nvn-queue-flush q1)
  (t-check "event after GPU add" (nvn-event-get-value ev) #xa51234)

  (nvn-event-signal ev +nvn-event-signal-write+ #xfffffffe)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-signal-event cb ev +nvn-event-signal-add+ 2 0 5)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q1 1 handles)
  (nvn-queue-flush q1)
  (t-check "event after wrapping GPU add" (nvn-event-get-value ev) 3)

  ;; q1 waits on ev == 9 then fences snc: SyncWait times out while ev == 7, then CPU signal wakes q1
  (nvn-event-signal ev +nvn-event-signal-write+ 7)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-wait-event cb ev +nvn-event-wait-equal+ 9)
  (nvn-cmd-fence-sync cb snc 0 0)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q1 1 handles)
  (nvn-queue-flush q1)
  (t-check "SyncWait behind WaitEvent times out while ev=7" (nvn-sync-wait snc 0) +nvn-sync-timeout-expired+)
  (t-check "q1 still parked at ev=7" (mx-parked (nvn-queue-channel q1)) 1)
  (nvn-event-signal ev +nvn-event-signal-write+ 9)
  (t-check "q1 unparked by CPU EventSignal" (mx-parked (nvn-queue-channel q1)) 0)
  (t-check "SyncWait satisfied after CPU EventSignal" (nvn-sync-wait snc 0) +nvn-sync-already-signaled+)

  ;; q2 waits on wrapping GEQUAL(1) from 0xfffffffe, wakes once wrapped add reaches 1
  (nvn-event-signal ev +nvn-event-signal-write+ #xfffffffe)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-wait-event cb ev +nvn-event-wait-gequal+ 1)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q2 1 handles)
  (nvn-queue-flush q2)
  (t-check "q2 parked on GEQUAL wrap wait" (mx-parked (nvn-queue-channel q2)) 1)
  (nvn-event-signal ev +nvn-event-signal-add+ 3)
  (t-check "event wrapped to 1" (nvn-event-get-value ev) 1)
  (t-check "q2 unparked on GEQUAL wrap" (mx-parked (nvn-queue-channel q2)) 0)
  (t-check "zero skipped ops or timeouts" (list dev.gpu.nvgpu::*mx-skipped* dev.gpu.nvgpu::*mx-timeouts*) '(0 0))

  ;; 3. nvnBootstrapLoader & nvnDeviceGetProcAddress + os.horizon.nn hook-trap dispatch (int + float args)
  (hook-install)
  (let* ((p-gpa (nvn-bootstrap-loader (t-put-cstr strbuf "nvnDeviceGetProcAddress")))
         (p-th (nvn-device-get-proc-address dev (t-put-cstr (+ strbuf 64) "nvnDeviceGetTextureHandle")))
         (p-lw (nvn-device-get-proc-address dev (t-put-cstr (+ strbuf 128) "nvnCommandBufferSetLineWidth")))
         (p-unk (nvn-device-get-proc-address dev (t-put-cstr (+ strbuf 192) "nvnNonExistentFunc")))
         (cpu (make-a64)))
    (t-check "bootstrap resolves GetProcAddress" (> p-gpa 0) t)
    (t-check "GetProcAddress resolves GetTextureHandle" (> p-th 0) t)
    (t-check "GetProcAddress resolves SetLineWidth (f32)" (> p-lw 0) t)
    (t-check "unknown proc returns 0" p-unk 0)
    ;; decode SVC immediate from standard +hook-base+ stub and dispatch via os.horizon.nn:hook-trap
    (let* ((insn (nr32 p-th))
           (imm (ldb (byte 16 5) insn)))
      (setf (aref (a64-x cpu) 0) dev
            (aref (a64-x cpu) 1) #x107
            (aref (a64-x cpu) 2) #x103
            (aref (a64-x cpu) 30) #x400000)
      (t-check "hook-trap handled GetTextureHandle" (hook-trap cpu imm) 0)
      (t-check "X0 returned texture handle" (aref (a64-x cpu) 0) #x110300107)
      (t-check "PC returned to X30" (a64-pc cpu) #x400000))
    ;; verify AAPCS64 float argument (S0 in V0) through os.horizon.nn:hook-trap
    (nvn-cmd-begin-recording cb)
    (let* ((insn (nr32 p-lw))
           (imm (ldb (byte 16 5) insn)))
      (setf (aref (a64-x cpu) 0) cb
            (aref (a64-v cpu) 0) (f32-bits 2.5)
            (aref (a64-x cpu) 30) #x400008)
      (t-check "hook-trap handled SetLineWidth" (hook-trap cpu imm) 0)
      (t-check "SetLineWidth PC returned to X30" (a64-pc cpu) #x400008))
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q1 1 handles)
    (nvn-queue-finish q1)
    (t-check "Maxwell line width from hook-trap"
             (mx-r3d (nvn-queue-channel q1) (mxr :3d set-line-width-float)) (f32-bits 2.5))

    ;; 4. GL sync interop procs resolve via GetProcAddress and return failure cleanly through hook-trap
    (let ((p-fgl (nvn-device-get-proc-address dev (t-put-cstr (+ strbuf 256) "nvnSyncInitializeFromFencedGLSync")))
          (p-cgl (nvn-device-get-proc-address dev (t-put-cstr (+ strbuf 320) "nvnSyncCreateGLSync")))
          (st (+ strbuf 384)))
      (t-check "GetProcAddress resolves SyncInitializeFromFencedGLSync" (> p-fgl 0) t)
      (t-check "GetProcAddress resolves SyncCreateGLSync" (> p-cgl 0) t)
      (nw32 (+ snc2 +snc-magic+) +nvn-magic-snc+)
      (nw32 (+ snc2 +snc-fenced+) 1)
      (nw32 st 7)
      (let ((imm (ldb (byte 16 5) (nr32 p-fgl))))
        (setf (aref (a64-x cpu) 0) snc2
              (aref (a64-x cpu) 1) dev
              (aref (a64-x cpu) 2) 5
              (aref (a64-x cpu) 3) st
              (aref (a64-x cpu) 30) #x400010)
        (t-check "hook-trap handled SyncInitializeFromFencedGLSync" (hook-trap cpu imm) 0)
        (t-check "SyncInitializeFromFencedGLSync returns 0" (aref (a64-x cpu) 0) 0)
        (t-check "SyncInitializeFromFencedGLSync zeros magic" (nr32 (+ snc2 +snc-magic+)) 0)
        (t-check "SyncInitializeFromFencedGLSync zeros fenced" (nr32 (+ snc2 +snc-fenced+)) 0)
        (t-check "SyncInitializeFromFencedGLSync writes status 4" (nr32 st) 4))
      (nw64 st #x123456789ABCDEF0)
      (let ((imm (ldb (byte 16 5) (nr32 p-cgl))))
        (setf (aref (a64-x cpu) 0) snc2
              (aref (a64-x cpu) 1) st
              (aref (a64-x cpu) 30) #x400018)
        (t-check "hook-trap handled SyncCreateGLSync" (hook-trap cpu imm) 0)
        (t-check "SyncCreateGLSync returns 4" (aref (a64-x cpu) 0) 4)
        (t-check "SyncCreateGLSync leaves output untouched" (nr64 st) #x123456789ABCDEF0)))

    ;; 4b. NvRmSync interop round-trip via GetProcAddress + hook-trap (UNVERIFIED)
    (let ((p-nget (nvn-device-get-proc-address dev (t-put-cstr (+ strbuf 448) "nvnSyncGetNvRmSyncNVX")))
          (p-nini (nvn-device-get-proc-address dev (t-put-cstr (+ strbuf 512) "nvnSyncInitializeFromNvRmSyncNVX")))
          (nvrm (+ strbuf 600)))
      (t-check "GetProcAddress resolves SyncGetNvRmSyncNVX" (> p-nget 0) t)
      (t-check "GetProcAddress resolves SyncInitializeFromNvRmSyncNVX" (> p-nini 0) t)
      (t-check "SyncGetNvRmSyncNVX null refused" (nvn-sync-get-nv-rm-sync-nvx 0 nvrm) 0)
      ;; Unfenced sync exports kind=0 count=0
      (nvn-sync-initialize snc2 dev)
      (t-check "unfenced SyncGetNvRmSyncNVX ok" (nvn-sync-get-nv-rm-sync-nvx snc2 nvrm) 1)
      (t-check "unfenced NvRmSync kind=0 count=0" (list (nr32 (+ nvrm #x08)) (nr32 (+ nvrm #x0C))) '(0 0))
      ;; Export fenced snc via hook-trap, initialize snc2 from it via hook-trap, verify wait & finalize
      (let ((imm-get (ldb (byte 16 5) (nr32 p-nget))))
        (setf (aref (a64-x cpu) 0) snc
              (aref (a64-x cpu) 1) nvrm
              (aref (a64-x cpu) 30) #x400020)
        (t-check "hook-trap handled SyncGetNvRmSyncNVX" (hook-trap cpu imm-get) 0)
        (t-check "SyncGetNvRmSyncNVX returns 1" (aref (a64-x cpu) 0) 1))
      (t-check "exported NvRmSync fence matches snc"
               (list (nr32 (+ nvrm #x08)) (nr32 (+ nvrm #x0C)) (nr32 (+ nvrm #x10)) (nr32 (+ nvrm #x14)))
               (list +nvrm-sync-kind-fence+ 1 (nr32 (+ snc +snc-syncpt+)) (nr32 (+ snc +snc-value+))))
      (let ((imm-ini (ldb (byte 16 5) (nr32 p-nini))))
        (setf (aref (a64-x cpu) 0) snc2
              (aref (a64-x cpu) 1) dev
              (aref (a64-x cpu) 2) nvrm
              (aref (a64-x cpu) 30) #x400028)
        (t-check "hook-trap handled SyncInitializeFromNvRmSyncNVX" (hook-trap cpu imm-ini) 0)
        (t-check "SyncInitializeFromNvRmSyncNVX returns 1" (aref (a64-x cpu) 0) 1))
      (t-check "imported sync preserves external fence and flag"
               (list (nr32 (+ snc2 +snc-magic+)) (nr32 (+ snc2 +snc-fenced+))
                     (nr32 (+ snc2 +snc-syncpt+)) (nr32 (+ snc2 +snc-value+)) (nr32 (+ snc2 +snc-external+)))
               (list +nvn-magic-snc+ 1 (nr32 (+ snc +snc-syncpt+)) (nr32 (+ snc +snc-value+)) 1))
      (t-check "SyncWait on NvRm-imported sync satisfies" (nvn-sync-wait snc2 0) +nvn-sync-already-signaled+)
      (nvn-sync-finalize snc2)
      ;; snc must still satisfy because snc2 finalize did not free external syncpoint
      (t-check "original sync still signaled after external finalize" (nvn-sync-wait snc 0) +nvn-sync-already-signaled+)))

  ;; 5. null guards, live clock sync on EventSignal, and non-zero timeout fallback outside kcpu
  (t-check "null sync init refused" (nvn-sync-initialize 0 dev) 0)
  (t-check "null sync wait fails" (nvn-sync-wait 0 0) +nvn-sync-failed+)
  (t-check "null event init refused" (nvn-event-initialize 0 evb) 0)
  (t-check "null event get returns 0" (nvn-event-get-value 0) 0)
  (sched:clock-skip 500)
  (nvn-event-signal ev +nvn-event-signal-write+ 7)
  (t-check "EventSignal synced maxwell-ticks to clock" *maxwell-ticks* (os.horizon.service::gpu-ticks))
  (sched:clock-skip 200)
  (nvn-queue-flush q1)
  (t-check "QueueFlush synced *nvn-now* to clock" (>= *nvn-now* (sched:clock-now)) t)
  (t-check "QueueFlush synced maxwell-ticks to clock" *maxwell-ticks* (os.horizon.service::gpu-ticks))
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-wait-event cb ev +nvn-event-wait-equal+ 9)
  (nvn-cmd-fence-sync cb snc 0 0)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q1 1 handles)
  (t-check "SyncWait max timeout outside kcpu expires"
           (nvn-sync-wait snc #xffffffffffffffff) +nvn-sync-timeout-expired+)
  ;; On resume at an exact 2s boundary with the GPU parked on WaitEvent, finite SyncWait must
  ;; expire cleanly without calling nvn-sync-gpu-run and triggering Maxwell's 2s timeout rescue.
  (let ((slot sched:*thr-current*))
    (sched:clock-skip 2000000)
    (setf (aref *nvn-sync-wait-inf* slot) 0
          (aref *nvn-sync-wait-until* slot) (sched:clock-now)
          os.horizon.nn::*hook-resumed* 1)
    (nvn-sync-wait-set-armed slot 1)
    (let ((res (nvn-sync-wait snc 2000000000)))
      (setf os.horizon.nn::*hook-resumed* 0)
      (t-check "resumed SyncWait at exact 2s boundary expires without unparking"
               (list res *mx-timeouts*)
               (list +nvn-sync-timeout-expired+ 0))))
  (nvn-event-signal ev +nvn-event-signal-write+ 9)
  (t-check "SyncWait satisfied after signal"
           (nvn-sync-wait snc #xffffffffffffffff) +nvn-sync-already-signaled+)

  ;; 6. NVNevent storage bounds, alignment, stale-magic clear, and CPU-only pool (gpu=0)
  (let ((psize (nr64 (+ mp +mp-size+))))
    (nvn-event-builder-set-storage evb mp #xFFFFFFFFFFFFFFFC)
    (t-check "event negative offset refused" (nvn-event-initialize ev evb) 0)
    (t-check "failed event init clears stale magic" (nr32 (+ ev +evt-magic+)) 0)
    (nvn-event-builder-set-storage evb mp 2)
    (t-check "event unaligned offset refused" (nvn-event-initialize ev evb) 0)
    (nvn-event-builder-set-storage evb mp (- psize 2))
    (t-check "event offset near pool end refused" (nvn-event-initialize ev evb) 0)
    (nvn-event-builder-set-storage evb mp psize)
    (t-check "event offset at pool size refused" (nvn-event-initialize ev evb) 0)
    (nvn-event-builder-set-storage evb mp (- psize 4))
    (t-check "event last valid 4-byte slot accepted" (nvn-event-initialize ev evb) 1)
    (t-check "event null builder clears stale magic"
             (list (nvn-event-initialize ev 0) (nr32 (+ ev +evt-magic+))) '(0 0))
    (let ((pgpu (nr64 (+ mp +mp-gpu+))))
      (nw64 (+ mp +mp-gpu+) 0)
      (nvn-event-builder-set-storage evb mp 8)
      (t-check "event on CPU-only pool (gpu=0) keeps evt-gpu 0"
               (list (nvn-event-initialize ev evb) (nr64 (+ ev +evt-gpu+))) '(1 0))
      (nw64 (+ mp +mp-gpu+) pgpu)))

  ;; 7. Host-sync coherency: nvn-sync-wait, nvdrv EVENT_WAIT_ASYNC (nv-events-check), and SYNCPT_INCR call mx-tex-units-forget
  (nvn-queue-fence-sync q1 snc 0 0)
  (let ((c0 *t-forget-calls*))
    (t-check "SyncWait satisfied triggers mx-tex-units-forget"
             (list (nvn-sync-wait snc 0) (> *t-forget-calls* c0))
             (list +nvn-sync-condition-satisfied+ t)))
  (let ((c1 *t-forget-calls*))
    (t-check "SyncWait already-signaled triggers mx-tex-units-forget"
             (list (nvn-sync-wait snc 0) (> *t-forget-calls* c1))
             (list +nvn-sync-already-signaled+ t)))
  (let* ((sp 24)
         (cur (maxwell-syncpt-read sp))
         (c2 *t-forget-calls*))
    (setf (aref os.horizon.service::*nvev-id* 0) sp
          (aref os.horizon.service::*nvev-thresh* 0) cur
          (aref os.horizon.service::*nvev-armed* 0) 1)
    (os.horizon.service::nv-events-check)
    (t-check "nv-events-check EVENT_WAIT_ASYNC completion triggers mx-tex-units-forget"
             (> *t-forget-calls* c2) t)
    (let ((c3 *t-forget-calls*))
      (os.horizon.service::sd32 0 sp)
      (os.horizon.service::ioctl-ctrl 0 #x15 4)
      (t-check "nvdrv SYNCPT_INCR triggers mx-tex-units-forget"
               (list (maxwell-syncpt-read sp) (> *t-forget-calls* c3))
               (list (+ cur 1) t))))

  (nvn-event-finalize ev)
  (nvn-sync-finalize snc)
  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q2)
  (nvn-queue-finalize q1)
  (nvn-device-finalize dev))
