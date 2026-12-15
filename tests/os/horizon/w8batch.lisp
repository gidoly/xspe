;;;; w8batch.lisp - Wave 8 Switch 1 Horizon HLE & Kernel unit tests:
;;;;   1. Services: fsp-srv IsExFatSupported, fsp-ldr OpenCodeFileSystem,
;;;;      acc IProfile/IProfileEditor GetLargeImageSize/LoadLargeImage/GetImageId,
;;;;      am ISelfController#90 GetAccumulatedSuspendedTickValue, ILibraryAppletAccessor Start/GetResult
;;;;   2. Kernel: WaitSynchronization/ReplyAndReceive handle snapshotting, CancelSynchronization
;;;;      latch clearing, ReplyAndReceive unmapped handles check, single-waiter client-close wake,
;;;;      prio-restore cycle bound
(in-package :os.horizon.ipc)

(boot)

(defparameter *w8-fails* 0)

(defun w8-check (what got want)
  (let ((ok (equal got want)))
    (format t "~:[FAIL~;ok~]: ~A~:[ (~S, not ~S)~;~2*~]~%" ok what ok got want)
    (unless ok (incf *w8-fails*))))

(defun w8-fill (a n b) (dotimes (i n) (ww8 (+ a i) b)))

(defun w8-call-on (slot fn &rest args)
  (let ((was *thr-current*))
    (setq *thr-current* slot)
    (loop for a in args for i from 0 do (setf (aref (a64-x (aref *k-cpu* slot)) i) (wrap 64 a)))
    (funcall fn (aref *k-cpu* slot))
    (setq *thr-current* was)
    (wrap 32 (aref (a64-x (aref *k-cpu* slot)) 0))))

(defun w8-xreg (slot i) (aref (a64-x (aref *k-cpu* slot)) i))

(format t "---- 1. fsp-srv / fsp-ldr~%")
(let ((fsp (open-service "fsp-srv"))
      (fsp-ldr (open-service "fsp-ldr")))
  (request 4 27 '())
  (w8-check "fsp-srv IsExFatSupported"
            (list (ask fsp "IsExFatSupported" 1) (logand (reply32 0) #xFF))
            '(0 1))
  (w8-fill +buf+ #x100 #xAA)
  (request 4 0 '(0 0 0 0) :b (list (list +buf+ #x100)))
  (w8-check "fsp-ldr OpenCodeFileSystem zeroes verification buffer and returns PartitionNotFound"
            (list (ask fsp-ldr "OpenCodeFileSystem" 0)
                  (loop for i below #x100 always (= (wr8 (+ +buf+ i)) 0)))
            (list os.horizon.service::rc-fs-partition-not-found t))
  (handle-close fsp)
  (handle-close fsp-ldr))

(format t "~%---- 2. acc IProfile / IProfileEditor large image & image id~%")
(let* ((uid (list #x89ABCDEF #x01234567 #x76543210 #xFEDCBA98))
       (acc-u0 (open-service "acc:u0"))
       (prof (ask-h acc-u0 5 uid "acc:u0 GetProfile"))
       (acc-su (open-service "acc:su"))
       (ed (ask-h acc-su 205 uid "acc:su GetProfileEditor")))
  (request 4 20 '())
  (w8-check "IProfile GetLargeImageSize"
            (list (ask prof "IProfile GetLargeImageSize" 1) (reply32 0))
            '(0 12227))
  (w8-fill +buf+ #x4000 0)
  (request 4 21 '() :b (list (list +buf+ #x4000)))
  (w8-check "IProfile LoadLargeImage JPEG SOI/EOI"
            (list (ask prof "IProfile LoadLargeImage" 1) (reply32 0)
                  (wr8 +buf+) (wr8 (+ +buf+ 1)) (wr8 (+ +buf+ 12225)) (wr8 (+ +buf+ 12226)))
            '(0 12227 #xFF #xD8 #xFF #xD9))
  (request 4 30 '())
  (w8-check "IProfile GetImageId matches user UID"
            (list (ask prof "IProfile GetImageId" 4)
                  (loop for i below 4 collect (reply32 i)))
            (list 0 uid))
  (request 4 20 '())
  (w8-check "IProfileEditor GetLargeImageSize"
            (list (ask ed "IProfileEditor GetLargeImageSize" 1) (reply32 0))
            '(0 12227))
  (w8-fill +buf+ 32 #x55)
  (request 4 21 '() :b (list (list +buf+ 16)))
  (w8-check "IProfileEditor LoadLargeImage truncated SOI"
            (list (ask ed "IProfileEditor LoadLargeImage" 1) (reply32 0)
                  (wr8 +buf+) (wr8 (+ +buf+ 1)) (wr8 (+ +buf+ 16)))
            '(0 12227 #xFF #xD8 #x55))
  (request 4 30 '())
  (w8-check "IProfileEditor GetImageId matches user UID"
            (list (ask ed "IProfileEditor GetImageId" 4)
                  (loop for i below 4 collect (reply32 i)))
            (list 0 uid))
  (handle-close ed)
  (handle-close acc-su)
  (handle-close prof)
  (handle-close acc-u0))

(format t "~%---- 3. am ISelfController#90 and ILibraryAppletAccessor Start/GetResult~%")
(let ((oe (open-service "appletOE")))
  (request 4 0 '(0 0) :pid t :copy (list #xFFFF8001))
  (ask oe "OpenApplicationProxy" 0)
  (let* ((proxy (first (last *handles*)))
         (self-ctrl (ask-h proxy 1 '() "GetSelfController"))
         (creator (ask-h proxy 11 '() "GetLibraryAppletCreator"))
         (swkbd (ask-h creator 0 '(#x11 0) "CreateLibraryApplet Swkbd Whole")))
    (request 4 90 '())
    (w8-check "ISelfController GetAccumulatedSuspendedTickValue"
              (list (ask self-ctrl "GetAccumulatedSuspendedTickValue" 2) (reply64 0))
              '(0 0))
    (request 4 10 '())
    (w8-check "ILibraryAppletAccessor Start"
              (ask swkbd "Start" 0)
              0)
    (request 4 1 '())
    (w8-check "ILibraryAppletAccessor IsCompleted after Start"
              (list (ask swkbd "IsCompleted" 1) (logand (reply32 0) #xFF))
              '(0 1))
    (request 4 30 '())
    (w8-check "ILibraryAppletAccessor GetResult"
              (ask swkbd "GetResult" 0)
              0)
    (handle-close swkbd)
    (handle-close creator)
    (handle-close self-ctrl)
    (handle-close proxy))
  (handle-close oe))

(format t "~%---- 4. Kernel WaitSynchronization snapshot, CancelSynchronization, ReplyAndReceive, prio-restore~%")
(kernel-reset)
(os.horizon.kernel::vm-reset)
(os.horizon.kernel::vm-change #x06100000 #x10000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw 0 0)
(let* ((t0 (os.horizon.kernel::thread-new 0 0 #x07000000 44 0))
       (t1 (os.horizon.kernel::thread-new 0 0 #x07100000 44 0))
       (t2 (os.horizon.kernel::thread-new 0 0 #x07200000 44 0))
       (hbuf #x06100000)
       (hbuf2 #x06101000))
  (os.horizon.kernel::thread-start t0)
  (os.horizon.kernel::thread-start t1)
  (os.horizon.kernel::thread-start t2)
  (setq *thr-current* t0)

  ;; 4a. WaitSynchronization snapshots handle array: guest overwriting array & closing handle cannot break wake
  (w8-call-on t0 #'os.horizon.kernel::svc-create-event 0)
  (let ((we (wrap 32 (w8-xreg t0 1)))
        (re (wrap 32 (w8-xreg t0 2))))
    (ww32 hbuf re)
    (w8-check "WaitSynchronization blocks on snapshotted event"
              (list (w8-call-on t0 #'os.horizon.kernel::svc-wait-synchronization 0 hbuf 1 -1)
                    (aref *thr-state* t0))
              (list 0 thread-waiting))
    (ww32 hbuf #xDEADBEEF)
    (handle-close re)
    (w8-check "SignalEvent wakes waiter despite mutated guest buffer and closed handle"
              (list (w8-call-on t1 #'os.horizon.kernel::svc-signal-event we)
                    (aref *thr-state* t0)
                    (wrap 32 (w8-xreg t0 0))
                    (wrap 32 (w8-xreg t0 1)))
              (list 0 thread-ready 0 0))
    (handle-close we))

  ;; 4b. CancelSynchronization consumes any latched *k-cancel* when waking a waiting thread
  (w8-call-on t0 #'os.horizon.kernel::svc-create-event 0)
  (let ((we (wrap 32 (w8-xreg t0 1)))
        (re (wrap 32 (w8-xreg t0 2))))
    (setf (aref os.horizon.kernel::*k-cancel* t0) 1)
    ;; Make t0 wait while signaled=0? Wait: a latched cancel cancels immediately before blocking, so clear via WaitSync
    (ww32 hbuf re)
    (w8-check "latched cancel returned before blocking and cleared"
              (list (w8-call-on t0 #'os.horizon.kernel::svc-wait-synchronization 0 hbuf 1 -1)
                    (aref os.horizon.kernel::*k-cancel* t0))
              (list #xEC01 0))
    ;; Now block t0, then set *k-cancel* and cancel via CancelSynchronization -> clears *k-cancel*
    (w8-call-on t0 #'os.horizon.kernel::svc-wait-synchronization 0 hbuf 1 -1)
    (setf (aref os.horizon.kernel::*k-cancel* t0) 1)
    (w8-call-on t1 #'os.horizon.kernel::svc-cancel-synchronization (aref *k-handle* t0))
    (w8-check "CancelSynchronization wakes waiter with Cancelled and clears *k-cancel*"
              (list (aref *thr-state* t0)
                    (wrap 32 (w8-xreg t0 0))
                    (sext 32 (wrap 32 (w8-xreg t0 1)))
                    (aref os.horizon.kernel::*k-cancel* t0)
                    (w8-call-on t0 #'os.horizon.kernel::svc-wait-synchronization 0 hbuf 1 0))
              (list thread-ready #xEC01 -1 0 #xEA01))
    (handle-close we)
    (handle-close re))

  ;; 4c. ReplyAndReceive validates handles mapping before replying, snapshots handles, and wakes one on client close
  (w8-call-on t0 #'os.horizon.kernel::svc-create-session 0 0 0 0)
  (let ((sh (wrap 32 (w8-xreg t0 1)))
        (ch (wrap 32 (w8-xreg t0 2))))
    (ww32 hbuf sh)
    (ww32 hbuf2 sh)
    ;; Client sends request; server t1 receives it (session becomes ksess-active)
    (ww32 (aref *k-tls* t0) #xCAFE0001)
    (w8-call-on t0 #'svc-send-sync-request ch)
    (w8-check "server t1 receives request"
              (list (w8-call-on t1 #'os.horizon.kernel::svc-reply-and-receive 0 hbuf 1 0 0)
                    (wr32 (aref *k-tls* t1)))
              '(0 #xCAFE0001))
    ;; Server t1 calls ReplyAndReceive with reply_target=sh and unmapped handles -> InvalidPointer BEFORE reply
    (w8-check "ReplyAndReceive unmapped handles fails before replying"
              (list (w8-call-on t1 #'os.horizon.kernel::svc-reply-and-receive 0 #x12340000 1 sh 0)
                    (aref *thr-state* t0))
              (list #xE601 thread-waiting))
    ;; Reply properly so session becomes idle
    (ww32 (aref *k-tls* t1) #xBEEF0002)
    (w8-check "ReplyAndReceive valid reply wakes client"
              (list (w8-call-on t1 #'os.horizon.kernel::svc-reply-and-receive 0 hbuf 0 sh 0)
                    (aref *thr-state* t0)
                    (wr32 (aref *k-tls* t0)))
              (list #xEA01 thread-ready #xBEEF0002))
    ;; Server t1 blocks in ReplyAndReceive on hbuf, guest mutates hbuf, client sends -> still wakes t1
    (w8-call-on t1 #'os.horizon.kernel::svc-reply-and-receive 0 hbuf 1 0 -1)
    (ww32 hbuf #xDEAD0000)
    (ww32 (aref *k-tls* t0) #x13572468)
    (w8-call-on t0 #'svc-send-sync-request ch)
    (w8-check "ReplyAndReceive snapshotted handles deliver request after buffer mutation"
              (list (aref *thr-state* t1) (wrap 32 (w8-xreg t1 0)) (wrap 32 (w8-xreg t1 1))
                    (wr32 (aref *k-tls* t1)))
              (list thread-ready 0 0 #x13572468))
    ;; Reply again so session is idle, then block both t1 and t2 in ReplyAndReceive, close client ch -> wakes only t1
    (w8-call-on t1 #'os.horizon.kernel::svc-reply-and-receive 0 hbuf 0 sh 0)
    (ww32 hbuf sh)
    (ww32 hbuf2 sh)
    (w8-call-on t1 #'os.horizon.kernel::svc-reply-and-receive 0 hbuf 1 0 -1)
    (w8-call-on t2 #'os.horizon.kernel::svc-reply-and-receive 0 hbuf2 1 0 -1)
    (handle-close ch)
    (w8-check "closing client wakes one ReplyAndReceive waiter with SessionClosed"
              (list (aref *thr-state* t1) (wrap 32 (w8-xreg t1 0)) (aref *thr-state* t2))
              (list thread-ready #xF601 thread-waiting))
    (w8-call-on t0 #'os.horizon.kernel::svc-cancel-synchronization (aref *k-handle* t2))
    (handle-close sh))

  ;; 4d. prio-restore cycle guard terminates cleanly
  (setf (aref *thr-state* t0) thread-waiting (aref *thr-wait* t0) wait-lock
        (aref os.horizon.kernel::*k-base-prio* t0) 20 (aref *thr-prio* t0) 20
        (aref os.horizon.kernel::*k-lock-owner* t0) t1
        (aref *thr-state* t1) thread-waiting (aref *thr-wait* t1) wait-lock
        (aref os.horizon.kernel::*k-base-prio* t1) 30 (aref *thr-prio* t1) 30
        (aref os.horizon.kernel::*k-lock-owner* t1) t0)
  (os.horizon.kernel::prio-restore t1)
  (w8-check "prio-restore cyclic lock ownership terminates"
            (list (aref *thr-prio* t0) (aref *thr-prio* t1))
            '(20 20)))

(format t "~%---- 5. Wave 13 Kernel: SMC GetConfig, DAS option guard, UnsafeLimit, CodeMem perm----~%")
(w8-check "smcGetConfig HardwareType/IsRetail/ExosphereApiVersion/unknown"
          (list (w8-call-on 0 #'os.horizon.kernel::svc-call-secure-monitor #xC3000002 6) (w8-xreg 0 1)
                (w8-call-on 0 #'os.horizon.kernel::svc-call-secure-monitor #xC3000002 8) (w8-xreg 0 1)
                (w8-call-on 0 #'os.horizon.kernel::svc-call-secure-monitor #xC3000002 65001) (w8-xreg 0 1)
                (w8-call-on 0 #'os.horizon.kernel::svc-call-secure-monitor #xC3000002 999))
          '(0 0 0 1 0 #x0001070000000000 2))

(w8-check "svcSetUnsafeLimit unaligned/oversize rejected, aligned accepted"
          (list (w8-call-on 0 #'os.horizon.kernel::svc-set-unsafe-limit #x123)
                (w8-call-on 0 #'os.horizon.kernel::svc-set-unsafe-limit #x10000000000)
                (w8-call-on 0 #'os.horizon.kernel::svc-set-unsafe-limit #x4000))
          '(#xCA01 #xCA01 0))

(when (= (w8-call-on 0 #'os.horizon.kernel::svc-create-device-address-space 0 #x100000 #x100000) 0)
  (let ((das (wrap 32 (w8-xreg 0 1))))
    (w8-check "das-map-impl rejects reserved option bits and bad flags"
              (list (w8-call-on 0 #'os.horizon.kernel::svc-map-device-address-space-aligned
                                das #xFFFF8001 #x06000000 #x1000 #x100000 #x1FF)
                    (w8-call-on 0 #'os.horizon.kernel::svc-map-device-address-space-aligned
                                das #xFFFF8001 #x06000000 #x1000 #x100000 #x00020003))
              '(#xD801 #xF001))
    (handle-close das)))

(when (= (w8-call-on 0 #'os.horizon.kernel::svc-set-heap-size 0 #x200000) 0)
  (let ((hbase (w8-xreg 0 1)))
    (when (= (w8-call-on 0 #'os.horizon.kernel::svc-create-code-memory 0 hbase #x2000) 0)
      (let ((cmh (wrap 32 (w8-xreg 0 1)))
            (target (os.horizon.kernel::cm-find-free #x2000)))
        (w8-check "svcControlCodeMemory rejects non-zero perm on UnmapOwner"
                  (list (w8-call-on 0 #'os.horizon.kernel::svc-control-code-memory cmh 0 target #x2000 3)
                        (w8-call-on 0 #'os.horizon.kernel::svc-control-code-memory cmh 2 target #x2000 3)
                        (w8-call-on 0 #'os.horizon.kernel::svc-control-code-memory cmh 2 target #x2000 0))
                  '(0 #xD801 0))
        (handle-close cmh)))))

(format t "~%---- 6. Wave 13 HLE Services: set:sys, rtc, pm, clkrst, pcv ----~%")
(boot)
(let ((set-u (open-service "set"))
      (set-s (open-service "set:sys"))
      (rtc (open-service "rtc"))
      (pm-i (open-service "pm:info"))
      (pm-s (open-service "pm:shell"))
      (clk (open-service "clkrst"))
      (pcv-h (session-new (obj-new (iface-of "nn::pcv::detail::IPcvService") 0)))
      (nbuf (+ +buf+ #xA000))
      (wbuf (+ +buf+ #xA100))
      (rbuf (+ +buf+ #xA200)))
  ;; set & set:sys
  (request 4 11 '() :b (list (list nbuf #x80)))
  (w8-check "set initial GetDeviceNickName"
            (list (ask set-u "set GetDeviceNickName" 0) (guest-string nbuf #x80))
            '(0 "xspe"))
  (put-string wbuf "SwitchW13" #x80)
  (request 4 78 '() :a (list (list wbuf #x80)))
  (w8-check "set:sys SetDeviceNickName" (ask set-s "set:sys SetDeviceNickName" 0) 0)
  (request 4 77 '() :b (list (list nbuf #x80)))
  (w8-check "set:sys GetDeviceNickName matches SetDeviceNickName"
            (list (ask set-s "set:sys GetDeviceNickName" 0) (guest-string nbuf #x80))
            '(0 "SwitchW13"))
  (request 4 68 '())
  (w8-check "set:sys GetSerialNumber"
            (list (ask set-s "set:sys GetSerialNumber" 6)
                  (let ((s (make-string 14)))
                    (dotimes (i 14 s)
                      (setf (char s i) (code-char (wr8 (+ +msg+ (reply-data) 16 i)))))))
            '(0 "XAW10000000001"))
  (request 4 44 '(0 2))
  (ask set-s "set:sys SetAudioOutputMode" 0)
  (request 4 43 '(0))
  (ask set-s "set:sys GetAudioOutputMode(0)" 1)
  (let ((m0 (reply32 0)))
    (request 4 43 '(9))
    (ask set-s "set:sys GetAudioOutputMode(9)" 1)
    (w8-check "set:sys AudioOutputMode(0)=2, AudioOutputMode(9)=1(default)" (list m0 (reply32 0)) '(2 1)))
  (request 4 57 '(3))
  (ask set-s "set:sys SetRegionCode" 0)
  (request 4 4 '())
  (w8-check "set GetRegionCode after set:sys SetRegionCode(3)"
            (list (ask set-u "set GetRegionCode" 1) (reply32 0))
            '(0 3))
  ;; rtc (avoid printing raw wall-clock second in golden output so second rollover never flakes)
  (request 4 1 '(0 0 1700000000 0))
  (w8-check "rtc SetTimeInSeconds" (ask rtc "rtc SetTimeInSeconds" 0) 0)
  (request 4 0 '(0))
  (ipc-request rtc +msg+ +msg-size+)
  (let* ((d (reply-data))
         (rcg (wr32 (+ +msg+ d 8)))
         (sec (if (= rcg 0) (reply64 0) 0)))
    (request 4 3 '(0))
    (w8-check "rtc GetTimeInSeconds range + GetResetDetected"
              (list rcg (<= 1700000000 sec (+ 1700000000 60))
                    (ask rtc "rtc GetResetDetected" 1) (logand (reply32 0) #xFF))
              '(0 t 0 0)))
  ;; pm:info & pm:shell
  (request 4 1 '())
  (w8-check "pm:info GetAppletCurrentResourceLimitValues"
            (list (ask pm-i "pm:info GetAppletCurrentResourceLimitValues" 6) (reply64 0) (reply32 2))
            '(0 #x20000000 96))
  (request 4 7 '(#x1000000 0))
  (w8-check "pm:shell BoostSystemMemoryResourceLimit"
            (ask pm-s "pm:shell BoostSystemMemoryResourceLimit" 0) 0)
  ;; clkrst
  (let ((ses (ask-h clk 0 '(1 0) "clkrst OpenSession")))
    (request 4 10 '(4) :b (list (list rbuf #x10)))
    (w8-check "clkrst GetPossibleClockRates"
              (list (ask ses "clkrst GetPossibleClockRates" 2) (reply32 0) (wr32 rbuf))
              '(0 4 307200000))
    (request 4 13 '(7))
    (ask ses "clkrst SetParentClock" 0)
    (request 4 12 '(7))
    (let ((is7 (progn (ask ses "clkrst IsParentClock(7)" 1) (logand (reply32 0) #xFF))))
      (request 4 12 '(8))
      (ask ses "clkrst IsParentClock(8)" 1)
      (w8-check "clkrst SetParentClock/IsParentClock" (list is7 (logand (reply32 0) #xFF)) '(1 0)))
    (handle-close ses))
  ;; pcv
  (os.horizon.service::pcv-reset)
  (request 4 2 '(5 408000000))
  (ask pcv-h "pcv SetClockRate" 0)
  (request 4 7 '(5 1))
  (ask pcv-h "pcv SetReset" 0)
  (request 4 3 '(5))
  (let ((rget (ask pcv-h "pcv GetClockRate" 1))
        (hz (reply32 0)))
    (request 4 4 '(5))
    (w8-check "pcv SetClockRate/GetClockRate/SetReset/GetState"
              (list rget hz (ask pcv-h "pcv GetState" 4) (reply64 0) (reply32 2) (reply32 3))
              '(0 408000000 0 408000000 1 1)))
  (handle-close pcv-h)
  (handle-close clk)
  (handle-close pm-s)
  (handle-close pm-i)
  (handle-close rtc)
  (handle-close set-s)
  (handle-close set-u))

(when (/= *w8-fails* 0)
  (error "w8batch failed: ~D checks failed" *w8-fails*))
