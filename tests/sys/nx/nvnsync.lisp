;; NVN sync, events (puller syncpoints & semaphores) and proc-address / A64 trap dispatch tests.
(in-package :sys.nx.nvn)

(defun t-put-cstr (addr text)
  (loop for c across text for i from 0 do (nw8 (+ addr i) (char-code c)))
  (nw8 (+ addr (length text)) 0)
  addr)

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

  ;; 3. nvnBootstrapLoader & nvnDeviceGetProcAddress + sys.horizon.nn hook-trap dispatch (int + float args)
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
    ;; decode SVC immediate from standard +hook-base+ stub and dispatch via sys.horizon.nn:hook-trap
    (let* ((insn (nr32 p-th))
           (imm (ldb (byte 16 5) insn)))
      (setf (aref (a64-x cpu) 0) dev
            (aref (a64-x cpu) 1) #x107
            (aref (a64-x cpu) 2) #x103
            (aref (a64-x cpu) 30) #x400000)
      (t-check "hook-trap handled GetTextureHandle" (hook-trap cpu imm) 0)
      (t-check "X0 returned texture handle" (aref (a64-x cpu) 0) #x110300107)
      (t-check "PC returned to X30" (a64-pc cpu) #x400000))
    ;; verify AAPCS64 float argument (S0 in V0) through sys.horizon.nn:hook-trap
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
        (t-check "SyncInitializeFromFencedGLSync writes status 1" (nr32 st) 1))
      (nw64 st #x123456789ABCDEF0)
      (let ((imm (ldb (byte 16 5) (nr32 p-cgl))))
        (setf (aref (a64-x cpu) 0) snc2
              (aref (a64-x cpu) 1) st
              (aref (a64-x cpu) 30) #x400018)
        (t-check "hook-trap handled SyncCreateGLSync" (hook-trap cpu imm) 0)
        (t-check "SyncCreateGLSync returns 4" (aref (a64-x cpu) 0) 4)
        (t-check "SyncCreateGLSync leaves output untouched" (nr64 st) #x123456789ABCDEF0))))

  (nvn-event-finalize ev)
  (nvn-sync-finalize snc)
  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q2)
  (nvn-queue-finalize q1)
  (nvn-device-finalize dev))
