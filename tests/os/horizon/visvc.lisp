;; vi (src/os/horizon/service/vi.lisp) through sm, with the cases and values of ScarletNX's tests/vi_service.c at
;; 6954af42 ([SCARLETNX]): the display service, a layer's native window, then the binder transactions of its buffer
;; queue as nvnflinger answers them. Each "ok" line checks what ScarletNX's test checks there. Where ScarletNX's test
;; has a stand-in for the presenter, the line says what vi counts in its place (*vi-shown*). Then what ScarletNX's
;; test does not have: a DEQUEUE with each buffer in use parks the request, and a CANCEL on another thread lets it
;; come again.
(in-package :os.horizon.ipc)

(defconstant +win+ (+ +buf+ #x1000))  ; the native window
(defconstant +par+ (+ +buf+ #x2000))  ; a request parcel
(defconstant +rep+ (+ +buf+ #x4000))  ; the reply parcel
(defconstant +gbuf+ #x16C)            ; an NvGraphicBuffer
(defconstant +qbi+ 84)                ; a QueueBufferInput
(defun bfill (a n v) (dotimes (i n) (ww8 (+ a i) v)))

(boot)
(defparameter *vi* (open-service "vi:m"))
(defparameter *disp* (ask-h *vi* 2 '(1) "GetDisplayService"))
(defparameter *relay* (ask-h *disp* 100 '() "GetRelayService"))

(format t "~%---- the display~%")
(defun name-raw (s) (put-string (+ +buf+ #x800) s 64) (loop for i below 16 collect (wr32 (+ +buf+ #x800 (* 4 i)))))
(request 4 1010 (name-raw "Default"))
(ask *disp* "OpenDisplay Default" 2)
(request 4 1010 (name-raw "Nowhere"))
(check "OpenDisplay of a name that is not a display: OperationFailed" (ask *disp* "OpenDisplay Nowhere" 0) #x272)
(request 4 1102 '(0 0))
(ask *disp* "GetDisplayResolution" 4)
(request 4 2460 '(1280 0 720 0))
(ask *disp* "GetIndirectLayerImageRequiredMemoryInfo 1280x720" 4)
(check "its size and alignment" (list (reply64 0) (reply64 2)) '(#x3A0000 #x1000))
(request 4 2460 (list 0 #x40000000 4 0))
(ask *disp* "GetIndirectLayerImageRequiredMemoryInfo 2^62x4" 4)
(check "the product past 64 bits: 0" (reply64 0) 0)
(defparameter *vsync* (ask-h *disp* 5202 '(0 0) "GetDisplayVsyncEvent"))
(defparameter *mgr* (ask-h *disp* 102 '() "GetManagerDisplayService"))
(defparameter *hotplug-event* (ask-h *mgr* 2302 '(0 0) "GetDisplayHotplugEvent"))
(defparameter *changed* (ask-h *mgr* 2303 '(0 0) "GetDisplayModeChangedEvent"))
(check "the hotplug and mode events: not signaled"
       (list (poll (list *hotplug-event*)) (poll (list *changed*))) '("EA01, index -1" "EA01, index -1"))

(format t "~%---- the native window~%")
(defun open-layer (name id)
  (bfill +win+ #x100 #xCC)
  (request 4 2020 (append (name-raw name) (list id 0 #x51 0)) :pid t :b (list (list +win+ #x100)))
  (ask *disp* (format nil "OpenLayer ~A ~D" name id) 2))
(open-layer "Default" 1)
(check "a parcel of one flattened binder, id 1: its size, header, type, id, \"dispdrv\""
       (list (reply64 0) (wr32 +win+) (wr32 (+ +win+ 4)) (wr32 (+ +win+ 8)) (wr32 (+ +win+ 12)) (wr32 (+ +win+ #x10))
             (wr32 (+ +win+ #x14)) (wr32 (+ +win+ #x18)) (guest-string (+ +win+ #x28) 8))
       '(#x3C #x28 #x10 4 #x38 2 1 1 "dispdrv"))
(check "OpenLayer of a display that is not there: OperationFailed" (open-layer "Nowhere" 1) #x272)
(request 4 2030 '(0 0 0 0) :b (list (list +win+ #x100)))
(ask *disp* "CreateStrayLayer" 4)
(defparameter *stray* (reply64 0))
(check "a stray layer: binder 2, its native window 0x3C bytes" (list (wr32 (+ +win+ #x18)) (reply64 2)) '(2 #x3C))

(format t "~%---- the buffer queue~%")
(defparameter *binder* 1)
(defun parcel (words)
  "a request parcel of WORDS at +PAR+: the header, the interface token, then the words -> its size"
  (let* ((tok "android.gui.IGraphicBufferProducer")
         (data (+ 8 (* 4 (ceiling (* 2 (+ (length tok) 1)) 4)) (* 4 (length words)))))
    (bfill +par+ #x400 0)
    (ww32 +par+ data) (ww32 (+ +par+ 4) 16) (ww32 (+ +par+ 8) 0) (ww32 (+ +par+ 12) (+ 16 data))
    (ww32 (+ +par+ 16) #x100) (ww32 (+ +par+ 20) (length tok))
    (dotimes (i (length tok)) (ww8 (+ +par+ 24 (* 2 i)) (char-code (char tok i))))
    (loop for w in words for i from 0 do (ww32 (+ +par+ 16 data (* -4 (length words)) (* 4 i)) w))
    (+ 16 data)))
(defun send-transact (code words)
  (let ((n (parcel words)))
    (bfill +rep+ #x400 #xCC)
    (request 4 0 (list *binder* code 0) :a (list (list +par+ n)) :b (list (list +rep+ #x400)))
    (ipc-request *relay* +msg+ +msg-size+)))
(defun transact (code words)
  "TransactParcel CODE with WORDS -> the result and the reply's data size, or the result alone when it fails"
  (send-transact code words)
  (let ((rc (wr32 (+ +msg+ (reply-data) 8))))
    (if (/= rc 0)
        rc
        (progn (check (format nil "transaction ~D: the reply's header" code)
                      (list (wr32 (+ +rep+ 4)) (wr32 (+ +rep+ 8)) (- (wr32 (+ +rep+ 12)) (wr32 +rep+))) '(16 0 16))
               (wr32 +rep+)))))
(defun r32 (i) (wr32 (+ +rep+ 16 (* 4 i))))
(defun sr32 (i) (sext 32 (r32 i)))

;; slot 0's NvGraphicBuffer: 1280x720, format 1, nvmap handle 7, block linear, pitch 5120, block height log2 4
(defparameter *gb* (make-array +gbuf+ :initial-element 0))
(defun gb-put (off v) (dotimes (i 4) (setf (aref *gb* (+ off i)) (ldb (byte 8 (* 8 i)) v))))
(gb-put 4 1280) (gb-put 8 720) (gb-put #x10 1) (gb-put #x2c 7) (gb-put #x6c 3) (gb-put #x70 5120) (gb-put #x80 4)
(defun gb-words ()
  (loop for i below (/ +gbuf+ 4) collect (loop for b below 4 sum (ash (aref *gb* (+ (* 4 i) b)) (* 8 b)))))
(defun preallocate (slot) (append (list slot 1 +gbuf+ 0) (gb-words)))
(check "SET_PREALLOCATED_BUFFER slot 0: a status, 0" (list (transact 14 (preallocate 0)) (r32 0)) '(4 0))
(check "CONNECT: the buffers' size, the hint and count, then the status"
       (list (transact 10 '(0 2 0)) (r32 0) (r32 1) (r32 4)) '(20 1280 720 0))
(check "QUERY MinUndequeuedBuffers: 0" (list (transact 9 '(3)) (r32 0) (r32 1)) '(8 0 0))
(check "QUERY the buffer count: 2 by default" (list (transact 9 '(12)) (r32 0)) '(8 2))
(check "SET_BUFFER_COUNT 3, then the query" (list (transact 2 '(3)) (r32 0) (transact 9 '(12)) (r32 0)) '(4 0 8 3))
(check "SET_BUFFER_COUNT 0 puts the default back" (list (transact 2 '(0)) (transact 9 '(12)) (r32 0)) '(4 8 2))
(check "SET_BUFFER_COUNT 65: BAD_VALUE" (list (transact 2 '(65)) (sr32 0)) '(4 -22))
(check "DEQUEUE_BUFFER: slot 0, a fence with none in it, the status"
       (list (transact 3 '(0 1280 720 1 0)) (r32 0) (r32 1) (r32 2) (r32 3) (r32 4) (r32 5) (r32 13))
       '(56 0 1 #x24 0 0 #xFFFFFFFF 0))
(let ((n (transact 1 '(0))))
  (check "REQUEST_BUFFER: the NvGraphicBuffer as it was preallocated, the status"
         (list n (r32 0) (r32 1) (equal (loop for i below (/ +gbuf+ 4) collect (r32 (+ 3 i))) (gb-words))
               (r32 (- (/ n 4) 1)))
         (list (+ 4 8 +gbuf+ 4) 1 +gbuf+ t 0)))
;; the timestamp, crop, scaling mode, transforms and async flag 0; swap interval 1; one fence (syncpoint 5 at
;; FENCE-VALUE), then three of id -1
(defun qbi (slot fence-value)
  (append (list slot +qbi+ 0) (loop for i below 11 collect 0) (list 1 1 5 fence-value)
          (loop for i below 3 append (list #xFFFFFFFF 0))))
(check "QUEUE_BUFFER: the buffers' size, the hint, one pending, the status"
       (list (transact 7 (qbi 0 0)) (r32 0) (r32 1) (r32 3) (r32 4)) '(20 1280 720 1 0))
(check "its fence is reached: the frame done (ScarletNX: shown), the slot free"
       (list os.horizon.service::*vi-shown* (aref os.horizon.service::*vi-state* 0))
       (list 1 os.horizon.service::slot-free))
(check "DEQUEUE_BUFFER again: slot 0, no wait" (list (transact 3 '(0 0 0 0 0)) (r32 0) (r32 13)) '(56 0 0))
(check "REQUEST_BUFFER of slot 64: BAD_VALUE" (list (transact 1 '(64)) (sr32 0)) '(4 -22))
(setq *binder* 9)
(check "a binder that is not there: NotFound" (transact 1 '()) #xE72)

(format t "~%---- a DEQUEUE with each buffer in use~%")
(setq *binder* 1)
(defun cpu0 () (aref os.horizon.kernel:*k-cpu* 0))
(setf (isa.a64:a64-pc (cpu0)) #x10004)
(send-transact 3 '(0 0 0 0 0))
(check "the one buffer is dequeued: the request parks, with no reply, the pc back on the SVC, for one vsync at most"
       (list (wr32 +rep+) (= (aref sched::*thr-state* 0) sched::thread-waiting)
             (= (aref sched::*thr-wait* 0) os.horizon.kernel:wait-request) (isa.a64:a64-pc (cpu0))
             (- (aref sched::*thr-deadline* 0) (sched::clock-now)) os.horizon.service::*vi-parks*)
       '(#xCCCCCCCC t t #x10000 16667 1))
(setq *thr-current* 1)
(check "another thread cancels slot 0: thread 0 runs again"
       (list (transact 8 '(0)) (r32 0) (aref sched::*thr-state* 0)) (list 4 0 sched::thread-ready))
(setq *thr-current* 0)
(check "the request again: slot 0" (list (transact 3 '(0 0 0 0 0)) (r32 0) (r32 13)) '(56 0 0))
(check "a fence the GPU has not reached (syncpoint 5 at 9): the frame waits, queued"
       (list (transact 7 (qbi 0 9)) (r32 3) os.horizon.service::*vi-shown* (aref os.horizon.service::*vi-state* 0))
       (list 20 1 1 os.horizon.service::slot-queued))

(format t "~%---- the layers closed~%")
(request 4 2031 (list (lo *stray*) (hi *stray*)))
(ask *disp* "DestroyStrayLayer" 0)
(setq *binder* 2)
(check "its binder: NotFound" (transact 1 '()) #xE72)
(request 4 2021 '(1 0))
(ask *disp* "CloseLayer 1" 0)
(setq *binder* 1)
(check "the layer's binder: NotFound, its queued frame dropped"
       (list (transact 1 '()) os.horizon.service::*vi-dropped*) '(#xE72 1))
(open-layer "Default" 2)
(check "a layer opened again: binder 1, its slots empty" (list (wr32 (+ +win+ #x18)) (transact 1 '(0)) (r32 0))
       '(1 8 0))

(format t "~%---- display/layer settings, indirect & manager services~%")
(request 4 1101 '(0 0 0 0))
(check "SetDisplayEnabled 0" (list (ask *disp* "SetDisplayEnabled 0" 0) os.horizon.service::*vi-display-enabled*) '(0 0))
(request 4 1101 '(1 0 0 0))
(check "SetDisplayEnabled 1" (list (ask *disp* "SetDisplayEnabled 1" 0) os.horizon.service::*vi-display-enabled*) '(0 1))
(request 4 2101 '(2 0 2 0))
(check "SetLayerScalingMode 2" (list (ask *disp* "SetLayerScalingMode 2" 0) os.horizon.service::*vi-layer-scaling*) '(0 2))
(request 4 1020 '(0 0))
(check "CloseDisplay" (ask *disp* "CloseDisplay" 0) 0)

(let ((sys (ask-h *disp* 101 '() "GetSystemDisplayService")))
  (request 4 2205 '(2 0 7 0))
  (ask sys "SetLayerZ 7" 0)
  (request 4 2204 '(2 0))
  (check "GetLayerZ -> 7" (list (ask sys "GetLayerZ" 2) (reply64 0)) '(0 7))
  (request 4 2207 '(2 0 0 0))
  (check "ISystemDisplayService SetLayerVisibility 0"
         (list (ask sys "Sys SetLayerVisibility 0" 0) os.horizon.service::*vi-layer-visible*) '(0 0))
  (request 4 3000 '(0 0) :b (list (list +buf+ 32)))
  (check "ListDisplayModes" (list (ask sys "ListDisplayModes" 2) (reply64 0) (wr32 +buf+) (wr32 (+ +buf+ 16)))
         '(0 2 1920 1280))
  (request 4 3000 '(0 0) :b (list (list 0 0)))
  (check "ListDisplayModes null buf0 -> 0" (list (ask sys "ListDisplayModesNull" 2) (reply64 0)) '(0 0))
  (request 4 3203 '(0 0 5 0))
  (ask sys "SetDisplayUnderscan 5" 0)
  (request 4 3202 '(0 0))
  (check "GetDisplayUnderscan 5" (list (ask sys "GetDisplayUnderscan" 2) (reply64 0)) '(0 5))
  (request 4 3205 '(0 0 2 0))
  (ask sys "SetDisplayContentType 2" 0)
  (request 4 3204 '(0 0))
  (check "GetDisplayContentType 2" (list (ask sys "GetDisplayContentType" 1) (reply32 0)) '(0 2))
  (request 4 3207 '(0 0 1 0))
  (ask sys "SetDisplayRgbRange 1" 0)
  (request 4 3206 '(0 0))
  (check "GetDisplayRgbRange 1" (list (ask sys "GetDisplayRgbRange" 1) (reply32 0)) '(0 1))
  (request 4 3209 '(0 0 3 0))
  (ask sys "SetDisplayCmuMode 3" 0)
  (request 4 3208 '(0 0))
  (check "GetDisplayCmuMode 3" (list (ask sys "GetDisplayCmuMode" 1) (reply32 0)) '(0 3))
  (request 4 3211 '(0 0 100 0))
  (ask sys "SetDisplayContrastRatio 100" 0)
  (request 4 3210 '(0 0))
  (check "GetDisplayContrastRatio 100" (list (ask sys "GetDisplayContrastRatio" 1) (reply32 0)) '(0 100))
  (request 4 3215 '(0 0 220 0))
  (ask sys "SetDisplayGamma 220" 0)
  (request 4 3214 '(0 0))
  (check "GetDisplayGamma 220" (list (ask sys "GetDisplayGamma" 1) (reply32 0)) '(0 220))
  (request 4 3217 '(0 0 50 0))
  (ask sys "SetDisplayCmuLuma 50" 0)
  (request 4 3216 '(0 0))
  (check "GetDisplayCmuLuma 50" (list (ask sys "GetDisplayCmuLuma" 1) (reply32 0)) '(0 50))
  (bfill +win+ #x40 0)
  (request 4 2400 '(0 0 0 0) :pid t :b (list (list +win+ #x40)))
  (let ((rc (ask sys "OpenIndirectLayer" 2))
        (ind os.horizon.service::*vi-indirect-layer*))
    (check "OpenIndirectLayer" (list rc (> ind 0) (> (reply64 0) 0)) '(0 t t))
    (request 4 2402 (list (lo ind) (hi ind)))
    (check "FlipIndirectLayer" (ask sys "FlipIndirectLayer" 0) 0)
    (request 4 2401 (list (lo ind) (hi ind)))
    (check "CloseIndirectLayer" (ask sys "CloseIndirectLayer" 0) 0))
  (request 4 2210 '(2 0 10 20 320 240 0 0))
  (check "ISystemDisplayService SetLayerPositionAndSize" (ask sys "Sys SetLayerPositionAndSize" 0) 0)
  (request 4 2312 '(0 0 0 0) :b (list (list +win+ #x100)))
  (let* ((rc (ask sys "Sys CreateStrayLayer" 4))
         (sl (reply64 0))
         (sz (reply64 2)))
    (check "ISystemDisplayService CreateStrayLayer" (list rc (> sl 0) sz) '(0 t #x3C))
    (request 4 2031 (list (lo sl) (hi sl)))
    (check "DestroyStrayLayer on sys stray" (ask *disp* "DestroyStrayLayer sys" 0) 0))
  (os.horizon.kernel::handle-close sys))

(request 4 2010 (list 0 0 0 0 0 0))
(let ((ml (progn (ask *mgr* "CreateManagedLayer" 2) (reply64 0))))
  (check "CreateManagedLayer" (> ml 0) t)
  (request 4 6002 (list 1 0 (lo ml) (hi ml)))
  (check "IManagerDisplayService SetLayerVisibility 1"
         (list (ask *mgr* "Mgr SetLayerVisibility 1" 0) os.horizon.service::*vi-layer-visible*) '(0 1))
  (request 4 2402 '(0 0))
  (check "GetDisplayHotplugState" (list (ask *mgr* "GetDisplayHotplugState" 1) (reply32 0)) '(0 1))
  (request 4 4209 '(0 0))
  (check "IsDisplayPanelOn" (list (ask *mgr* "IsDisplayPanelOn" 1) (logand (reply32 0) #xFF)) '(0 1))
  (request 4 2011 (list (lo ml) (hi ml)))
  (check "DestroyManagedLayer" (ask *mgr* "DestroyManagedLayer" 0) 0))

(format t "~%---- binder refcounts & indirect image map~%")
(request 4 1 (list *binder* 1 1))
(check "AdjustRefcount strong +1"
       (list (ask *relay* "AdjustRefcount +1s" 0) (aref os.horizon.service::*vi-strong-ref* 0)) '(0 2))
(request 4 1 (list *binder* #xFFFFFFFF 1))
(check "AdjustRefcount strong -1"
       (list (ask *relay* "AdjustRefcount -1s" 0) (aref os.horizon.service::*vi-strong-ref* 0)) '(0 1))
(request 4 1 (list *binder* 2 0))
(check "AdjustRefcount weak +2"
       (list (ask *relay* "AdjustRefcount +2w" 0) (aref os.horizon.service::*vi-weak-ref* 0)) '(0 2))
(request 4 1 (list *binder* #xFFFFFFFB 0))
(check "AdjustRefcount weak clamp 0"
       (list (ask *relay* "AdjustRefcount -5w" 0) (aref os.horizon.service::*vi-weak-ref* 0)) '(0 0))
(request 4 1 (list *binder* 1 2))
(check "AdjustRefcount bad type: OperationFailed" (ask *relay* "AdjustRefcount bad type" 0) #x272)
(request 4 1 '(99 1 1))
(check "AdjustRefcount missing binder: NotFound" (ask *relay* "AdjustRefcount bad binder" 0) #xE72)

(bfill +win+ 128 #xAA)
(request 4 2450 '(8 0 4 0 0 0 0 0) :pid t :b (list (list +win+ 128)))
(check "GetIndirectLayerImageMap 8x4"
       (list (ask *disp* "GetIndirectLayerImageMap" 4) (reply64 0) (reply64 2) (wr32 +win+) (wr32 (+ +win+ 124)))
       '(0 128 32 0 0))
(request 4 2450 '(0 0 4 0 0 0 0 0) :pid t :b (list (list +win+ 128)))
(check "GetIndirectLayerImageMap 0x4 rejected" (ask *disp* "GetIndirectLayerImageMap bad dims" 0) #x272)
(request 4 2450 '(8 0 4 0 0 0 0 0) :pid t :b (list (list +win+ 64)))
(check "GetIndirectLayerImageMap short buf rejected" (ask *disp* "GetIndirectLayerImageMap short buf" 0) #x272)

(bfill +win+ 128 #xBB)
(request 4 2451 '(0 0 #x3F800000 #x3F800000 8 0 4 0 0 0 0 0) :pid t :b (list (list +win+ 128)))
(check "GetIndirectLayerImageCropMap 8x4"
       (list (ask *disp* "GetIndirectLayerImageCropMap" 4) (reply64 0) (reply64 2) (wr32 +win+) (wr32 (+ +win+ 124)))
       '(0 128 32 0 0))
(request 4 2451 '(0 0 #x3F800000 #x3F800000 0 0 4 0 0 0 0 0) :pid t :b (list (list +win+ 128)))
(check "GetIndirectLayerImageCropMap 0x4 rejected" (ask *disp* "GetIndirectLayerImageCropMap bad dims" 0) #x272)

(format t "~%---- deterministic vsync wait~%")
(ww32 #x10004 #xD503201F)                               ; NOP
(setf (isa.a64:a64-pc (cpu0)) #x10004
      (aref sched:*thr-mask* 0) 1
      (aref sched:*thr-fresh* 0) 0
      (aref (isa.a64:a64-x (cpu0)) 0) #xCCCCCCCC
      (aref (isa.a64:a64-x (cpu0)) 1) #xCCCCCCCC)
(ww32 +buf+ *vsync*)
(os.horizon.kernel:event-clear os.horizon.service::vi-ev-vsync)
(sched:sched-block 0 os.horizon.kernel::wait-sync 0 sched:no-deadline)
(setf (aref sched:*thr-warg0* 0) +buf+ (aref sched:*thr-warg1* 0) 1)
(let ((t0 (sched:clock-now))
      (dl (sched:os-next-deadline)))
  (setq sched:*sched-until* #xFFFFFFFFFFFFFFFF)
  (let ((ran (kernel-run 1)))
    (check "a wait on GetDisplayVsyncEvent with no deadline jumps to vsync, signals and wakes thread 0"
           (list dl ran sched:*sched-stop* (- (sched:clock-now) t0)
                 (aref sched:*thr-state* 0)
                 (aref (isa.a64:a64-x (cpu0)) 0) (aref (isa.a64:a64-x (cpu0)) 1))
           (list (+ t0 16667) 1 sched:sched-stop-max-steps 16667 sched:thread-ready 0 0))))

(format t "~%---- parcel & null-buffer guards~%")
(os.horizon.service::parcel-open 0 #x100)
(check "parcel-open null buffer yields size 0 and parcel-skip 0"
       (list os.horizon.service::*vi-in-size* (os.horizon.service::parcel-skip 4)) '(0 0))
(bfill +buf+ 32 0)
(os.horizon.service::parcel-open +buf+ 32)
(check "parcel-skip u32 wrap-around returns 0 and clamps pos"
       (list (os.horizon.service::parcel-skip #xFFFFFFFC)
             (= os.horizon.service::*vi-in-pos* os.horizon.service::*vi-in-size*))
       '(0 t))
(check "vi-native-window null buffer does not fault"
       (os.horizon.service::vi-native-window 0 #x3C 1) 0)
(check "parcel-reply null buffer does not fault"
       (os.horizon.service::parcel-reply 0 #x40) nil)
(request 4 1000 '() :b '((0 0)))
(check "ListDisplays null buffer returns count 0"
       (list (ask *disp* "ListDisplays null buf" 2) (reply64 0)) '(0 0))
