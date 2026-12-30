;; Wave 3 Switch 1 Horizon services & loader parity checks:
;;   1. vi: vsync period for swap interval <= 0 and TV-mode-change hotplug/mode events
;;   2. friends: promoted IFriendService commands signal the session completion event
;;   3. pl: IPlatformSharedResourceManager cmd 2010 (GetBuiltInFontData) matches IPlatformServiceManager
;;   4. loader/npdm: zero main_thread_stack_size falls back to default; overflow-safe ACI0 bounds check
;;   5. loader/dump: *dump-romfs-mode* reset and update RomFS mode state
(in-package :os.horizon.ipc)

(defconstant +w3-win+ (+ +buf+ #x1000))
(defconstant +w3-buf+ (+ +buf+ #x2000))

(defun w3-name-raw (s)
  (put-string (+ +buf+ #x800) s 64)
  (loop for i below 16 collect (wr32 (+ +buf+ #x800 (* 4 i)))))

(defun w3-clear-ev (h)
  (let ((cpu (aref *k-cpu* 0)))
    (setf (aref (a64-x cpu) 0) h)
    (os.horizon.kernel::svc-reset-signal cpu)))

(boot)

(format t "~%---- 1. vi vsync period and TV mode events~%")
(defparameter *w3-vi* (open-service "vi:m"))
(defparameter *w3-disp* (ask-h *w3-vi* 2 '(1) "GetDisplayService"))
(defparameter *w3-mgr* (ask-h *w3-disp* 102 '() "GetManagerDisplayService"))
(defparameter *w3-vsync* (ask-h *w3-disp* 5202 '(0 0) "GetDisplayVsyncEvent"))
(defparameter *w3-hotplug* (ask-h *w3-mgr* 2302 '(0 0) "GetDisplayHotplugEvent"))
(defparameter *w3-mode* (ask-h *w3-mgr* 2303 '(0 0) "GetDisplayModeChangedEvent"))

(check "no shown layer: 60 Hz period" (os.horizon.service::vi-vsync-period) 16667)

(request 4 2020 (append (w3-name-raw "Default") (list 1 0 #x51 0)) :pid t :b (list (list +w3-win+ #x100)))
(ask *w3-disp* "OpenLayer Default 1" 2)

(check "interval 1: 60 Hz"
       (progn (setf (aref os.horizon.service::*vi-interval* 0) 1) (os.horizon.service::vi-vsync-period))
       16667)
(check "interval 0: 120 Hz"
       (progn (setf (aref os.horizon.service::*vi-interval* 0) 0) (os.horizon.service::vi-vsync-period))
       8333)
(check "interval -1: 240 Hz"
       (progn (setf (aref os.horizon.service::*vi-interval* 0) #xFFFFFFFF) (os.horizon.service::vi-vsync-period))
       4166)
(check "interval -2: 360 Hz"
       (progn (setf (aref os.horizon.service::*vi-interval* 0) #xFFFFFFFE) (os.horizon.service::vi-vsync-period))
       2777)
(check "interval -3: 480 Hz"
       (progn (setf (aref os.horizon.service::*vi-interval* 0) #xFFFFFFFD) (os.horizon.service::vi-vsync-period))
       2083)
(check "interval -9 clamped to -3: 480 Hz"
       (progn (setf (aref os.horizon.service::*vi-interval* 0) #xFFFFFFF7) (os.horizon.service::vi-vsync-period))
       2083)

(setf (aref os.horizon.service::*vi-interval* 0) 0)
(setq os.horizon.service::*vi-last-vsync* 100000)
(w3-clear-ev *w3-vsync*)
(os.horizon.service::vi-tick 108000)
(check "interval 0 at +8000 us: vsync not yet" (poll (list *w3-vsync*)) "EA01, index -1")
(os.horizon.service::vi-tick 108333)
(check "interval 0 at +8333 us: vsync signaled" (poll (list *w3-vsync*)) "0, index 0")

(w3-clear-ev *w3-hotplug*)
(w3-clear-ev *w3-mode*)
(setq os.horizon.service::*am-docked* 0)
(os.horizon.service::vi-tick 116666)
(check "TV mode change signals hotplug and mode-changed"
       (list (poll (list *w3-hotplug*)) (poll (list *w3-mode*)))
       '("0, index 0" "0, index 0"))
(w3-clear-ev *w3-hotplug*)
(w3-clear-ev *w3-mode*)
(os.horizon.service::vi-tick 125000)
(check "steady TV mode does not re-signal hotplug or mode-changed"
       (list (poll (list *w3-hotplug*)) (poll (list *w3-mode*)))
       '("EA01, index -1" "EA01, index -1"))
(setq os.horizon.service::*am-docked* 1)

(format t "~%---- 2. friends promoted commands signal completion event~%")
(defparameter *w3-fc* (open-service "friend:u"))
(defparameter *w3-fs* (ask-h *w3-fc* 0 '() "CreateFriendService"))
(defparameter *w3-fev* (ask-h *w3-fs* 0 '() "GetCompletionEvent"))
(check "completion event starts unsignaled" (poll (list *w3-fev*)) "EA01, index -1")

(request 4 20100 '(0 0 0 0 0 0 0 0 0 0) :pid t)
(ask *w3-fs* "GetFriendCount" 1)
(check "GetFriendCount signals completion event" (poll (list *w3-fev*)) "0, index 0")
(w3-clear-ev *w3-fev*)

(request 4 20103 '(1 0 2 0))
(ask *w3-fs* "SyncFriendList" 0)
(check "SyncFriendList signals completion event" (poll (list *w3-fev*)) "0, index 0")
(w3-clear-ev *w3-fev*)

(request 4 20104 '(1 0 2 0))
(ask *w3-fs* "RequestSyncFriendList" 0)
(check "RequestSyncFriendList signals completion event" (poll (list *w3-fev*)) "0, index 0")
(w3-clear-ev *w3-fev*)

(request 4 20400 '(0 0 1 0 2 0) :b (list (list +w3-buf+ #x40)))
(ask *w3-fs* "GetBlockedUserListV1" 1)
(check "GetBlockedUserListV1 signals completion event" (poll (list *w3-fev*)) "0, index 0")

(format t "~%---- 3. pl IPlatformSharedResourceManager cmd 2010~%")
(defparameter *w3-pl* (open-service "pl:u"))
(request 4 2010 '(0))
(ask *w3-pl* "IPlatformServiceManager GetBuiltInFontData 0" 4)
(defparameter *w3-pl-ref* (list (reply32 0) (reply32 1) (reply32 2) (reply32 3)))

(defparameter *w3-plsr-obj*
  (os.horizon.service::obj-new (iface-of "nn::pl::sharedresource::detail::IPlatformSharedResourceManager") 0))
(defparameter *w3-plsr* (session-new *w3-plsr-obj*))
(request 4 2010 '(0))
(ask *w3-plsr* "IPlatformSharedResourceManager Cmd2010 0" 4)
(check "sharedresource Cmd2010 matches IPlatformServiceManager"
       (list (reply32 0) (reply32 1) (reply32 2) (reply32 3))
       *w3-pl-ref*)
(check "sharedresource Cmd2010 font 0 found and nonzero size"
       (list (logand (reply32 0) #xFF) (> (reply32 3) 0))
       '(1 t))

(request 4 2010 '(99))
(ask *w3-plsr* "IPlatformSharedResourceManager Cmd2010 invalid" 4)
(check "sharedresource Cmd2010 invalid font returns zeros"
       (list (reply32 0) (reply32 1) (reply32 2) (reply32 3))
       '(0 0 0 0))

(format t "~%---- 4. loader/npdm zero stack fallback and ACI0 overflow check~%")
(let* ((top os.horizon::*stage-top*)
       (f (os.horizon::stage-alloc #x100)))
  (dotimes (i #x100) (mem-write 8 (+ f i) 0))
  ;; "META"
  (mem-write 8 f (char-code #\M)) (mem-write 8 (+ f 1) (char-code #\E))
  (mem-write 8 (+ f 2) (char-code #\T)) (mem-write 8 (+ f 3) (char-code #\A))
  ;; flags: 64-bit, 39-bit aspace (3); stack at 0x1C = 0
  (mem-write 8 (+ f #x0C) 7)
  (mem-write 8 (+ f #x0E) 44)
  ;; aci at 0x80, size 0x40; acid_size = 0
  (mem-write 32 (+ f #x70) (bswap 32 #x80))
  (mem-write 32 (+ f #x74) (bswap 32 #x40))
  ;; "ACI0" at +0x80
  (mem-write 8 (+ f #x80) (char-code #\A)) (mem-write 8 (+ f #x81) (char-code #\C))
  (mem-write 8 (+ f #x82) (char-code #\I)) (mem-write 8 (+ f #x83) (char-code #\0))
  (check "npdm with stack=0 succeeds and uses default stack"
         (list (os.horizon::npdm-read f #x100) os.horizon::*npdm-stack*)
         (list os.horizon::fmt-ok os.horizon::+stack-size-default+))
  ;; overflow ACI0: aci = 0xFFFFFFF0, aci_size = 0x20 (sum wraps to 0x10 < 0x100)
  (mem-write 32 (+ f #x70) (bswap 32 #xFFFFFFF0))
  (mem-write 32 (+ f #x74) (bswap 32 #x20))
  (check "npdm with wrapping aci+aci_size is refused"
         (os.horizon::npdm-read f #x100)
         os.horizon::fmt-e-format)
  (setq os.horizon::*stage-top* top))

(format t "~%---- 5. loader/dump romfs mode state~%")
(setq os.horizon::*dump-romfs-mode* 2)
(os.horizon::dump-reset)
(check "dump-reset clears *dump-romfs-mode*" os.horizon::*dump-romfs-mode* 0)

(format t "~%---- 6. exact rational 60 Hz vi-tick and hid-tick accumulation & stall resync~%")
;; 6a. vi-tick: 600 ticks at 60 Hz with +/-300 us jitter -> exact 10,000,000 us, zero drift
(setf (aref os.horizon.service::*vi-interval* 0) 1)
(setq os.horizon.service::*vi-last-vsync* 0
      os.horizon.service::*vi-vsync-base* 0
      os.horizon.service::*vi-vsync-seq* 0
      os.horizon.service::*vi-vsync-hz* 60)
(let ((fired 0))
  (dotimes (i 600)
    (let* ((k (+ i 1))
           (exact (floor (* k 1000000) 60))
           (jitter (if (= (mod k 2) 0) 250 100)))
      (w3-clear-ev *w3-vsync*)
      (os.horizon.service::vi-tick (+ exact jitter))
      (when (string= (poll (list *w3-vsync*)) "0, index 0")
        (incf fired))))
  (check "vi-tick 600 ticks fire 600 times" fired 600)
  (check "vi-tick 600 ticks exact 10,000,000 us (zero drift)"
         os.horizon.service::*vi-last-vsync* 10000000)
  (check "vi-tick next deadline after 600 ticks is 10,016,666 us"
         (os.horizon.service::vi-vsync-next-deadline) 10016666))

;; 6b. vi-tick stall resync: now > deadline + 2 * period resets base=now, seq=0
(let ((stall-now 15000000))
  (w3-clear-ev *w3-vsync*)
  (os.horizon.service::vi-tick stall-now)
  (check "vi-tick stall resync signals and anchors at stall-now"
         (list (poll (list *w3-vsync*))
               os.horizon.service::*vi-last-vsync*
               os.horizon.service::*vi-vsync-base*
               os.horizon.service::*vi-vsync-seq*
               (os.horizon.service::vi-vsync-next-deadline))
         (list "0, index 0" stall-now stall-now 0 (+ stall-now 16666))))

;; 6c. hid-tick: 600 ticks at 60 Hz with jitter -> exact 10,000,000 us, zero drift, plus stall resync
(setq os.horizon.service::*hid-sampled* 1
      os.horizon.service::*hid-last* 0
      os.horizon.service::*hid-base* 0
      os.horizon.service::*hid-seq* 0)
(let ((s0 os.horizon.service::*hid-samples*))
  (dotimes (i 600)
    (let* ((k (+ i 1))
           (exact (floor (* k 1000000) 60))
           (jitter (if (= (mod k 2) 0) 250 100)))
      (os.horizon.service::hid-tick (+ exact jitter))))
  (check "hid-tick 600 ticks sample 600 times"
         (- os.horizon.service::*hid-samples* s0) 600)
  (check "hid-tick 600 ticks exact 10,000,000 us (zero drift)"
         os.horizon.service::*hid-last* 10000000)
  (let ((stall-now 15000000))
    (os.horizon.service::hid-tick stall-now)
    (check "hid-tick stall resync anchors at stall-now"
           (list os.horizon.service::*hid-last*
                 os.horizon.service::*hid-base*
                 os.horizon.service::*hid-seq*)
           (list stall-now stall-now 0))))
