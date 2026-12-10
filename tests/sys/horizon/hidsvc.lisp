;; hid (src/sys/horizon/service/hid.lisp) through sm, as a program's
;; nn::hid set-up calls it at its boot, then the shared memory as its reads
;; see it: the npad header of the one controller, the global condition, the
;; rings and their stamps, the samples at the virtual clock's 60 Hz, the
;; buttons and sticks by their place, the supported styles and ids with
;; the style set update event, and the empty touch screen and keyboard.
;; The host's pad is the test's own: HID slot 0 of the reference state
;; (src/lib/hid.lisp), set by SET-PAD from a button word and stick bytes. Each "ok" line checks a value against the one
;; ScarletNX's hid.c (at 6954af42) writes for a generic pad on No1 in TV
;; mode (docked=1, its default).
(in-package :sys.horizon.ipc)

(defun set-pad (pad axes)
  "slot 0: PAD (bit 32 connected, bits 0..15 the buttons), AXES the sticks' bytes (right x, right y, left x,
   left y from the top)"
  (flet ((s16 (k) (- (* 256 (ldb (byte 8 k) axes)) 32768)))
    (if (logbitp 32 pad)
        (ref-hid-set 0 (logand pad #xFFFF) (s16 8) (s16 0) (s16 24) (s16 16))
        (setf (aref *ref-hid-connected* 0) 0 (aref *ref-hid-buttons* 0) 0))))
(set-pad (ash 1 32) #x80808080)      ; connected, nothing pressed

(defconstant +va+ #x30000000)        ; where the program maps the shared memory
(defconstant +npad0+ (+ +va+ #x9a00))
(defun lifo (off) (+ +npad0+ off))
(defun entry-state (lifo i) (+ lifo #x20 (* i #x30) 8))
(defun latest (lifo) (entry-state lifo (wr64 (+ lifo #x10))))

(boot)
(defparameter *hid* (open-service "hid"))

(format t "~%---- the set-up~%")
(defparameter *res* (ask-h *hid* 0 '(0 0) "CreateAppletResource" :pid t))
(defparameter *shm* (ask-h *res* 0 '() "IAppletResource GetSharedMemoryHandle"))
(format t "MapSharedMemory 0x40000: ~X~%" (map-shm *shm* +va+ #x40000 1))
(request 4 100 (list #x1F 0 0 0) :pid t)
(ask *hid* "SetSupportedNpadStyleSet FullKey|Handheld|JoyDual|JoyLeft|JoyRight" 0)
(ww32 +buf+ 0) (ww32 (+ +buf+ 4) 1) (ww32 (+ +buf+ 8) #x20)
(request 4 102 '(0 0) :pid t :x (list (list +buf+ 12 0)))
(ask *hid* "SetSupportedNpadIdType No1 No2 Handheld" 0)
(request 4 120 (list 0 0 1 0) :pid t)
(ask *hid* "SetNpadJoyHoldType Horizontal" 0)
(request 4 106 (list 0 0 0 0 0 0) :pid t)
(ask *hid* "AcquireNpadStyleSetUpdateEventHandle No1" 0)
(defparameter *style-event* (first *handles*))
(format t "   signaled at first: WaitSynchronization ~A~%" (poll (list *style-event*)))
(request 4 106 (list 9 0 0 0 0 0) :pid t)
(check "AcquireNpadStyleSetUpdateEventHandle of id 9: InvalidNpadId" (ask *hid* "Acquire... id 9" 0) #x1589CA)
(request 4 108 '(2))
(ask *hid* "GetPlayerLedPattern No3" 2)
(check "three lights" (reply64 0) 7)
(request 4 101 '(0 0) :pid t)
(ask *hid* "GetSupportedNpadStyleSet" 1)
(request 4 121 '(0 0) :pid t)
(ask *hid* "GetNpadJoyHoldType" 2)

(format t "~%---- the shared memory~%")
(check "No1's style: FullKey" (wr32 (+ +npad0+ #x0)) 1)
(check "its colours: Ok, body and buttons; the Joy-Cons' NoController"
       (list (wr32 (+ +npad0+ #x8)) (wr32 (+ +npad0+ #xC)) (wr32 (+ +npad0+ #x10)) (wr32 (+ +npad0+ #x14)))
       (list 0 #xFF323232 #xFFE6E6E6 2))
(check "device type, properties, battery, footer: a Pro Controller"
       (list (wr32 (+ +npad0+ #x4188)) (wr64 (+ +npad0+ #x4190)) (wr32 (+ +npad0+ #x419c)) (wr8 (+ +npad0+ #x41ac)))
       (list 1 #x6800 4 12))
(check "its full-key sensor assigned" (wr8 (+ +npad0+ #x43f0)) 1)
(check "No2 and Handheld: no style" (list (wr32 (+ +npad0+ #x5000)) (wr32 (+ +npad0+ (* 8 #x5000)))) '(0 0))
(check "the condition: initialized, Horizontal, valid"
       (loop for i from 1 below 4 collect (wr32 (+ +va+ #x3e200 (* 4 i)))) '(1 1 1))
(defparameter *fk* (lifo #x28))
(check "the full-key ring after the reset's two samples: 17 entries, tail 2, count 2"
       (list (wr64 (+ *fk* 8)) (wr64 (+ *fk* #x10)) (wr64 (+ *fk* #x18))) '(17 2 2))
(check "its entries' stamps: twice the sampling numbers 1 and 2, whole"
       (list (wr64 (- (entry-state *fk* 1) 8)) (wr64 (- (entry-state *fk* 2) 8))) '(2 4))
(check "the latest state: sampling number 2, nothing pressed, the sticks centred, connected"
       (loop for i below 6 collect (wr32 (+ (latest *fk*) (* 4 i)))) '(2 0 0 0 0 0))
(check "its attributes" (wr32 (+ (latest *fk*) #x20)) 1)
(check "the handheld ring: a state with nothing in it" (wr32 (+ (latest (lifo #x378)) #x20)) 0)
(check "the touch screen: sampled, no touch"
       (list (wr64 (+ +va+ #x400 #x10)) (wr64 (+ +va+ #x400 #x20 (* 2 #x298) 8)) (wr64 (+ +va+ #x400 #x20 (* 2 #x298) 16)))
       '(2 2 0))
(check "the keyboard: sampled, no key" (list (wr64 (+ +va+ #x3800 #x18)) (wr64 (+ +va+ #x3800 #x20 (* 2 #x38) 16)))
       '(2 0))

(format t "~%---- the samples~%")
(services-tick (clock-now))
(check "no sample before a 60th of a second" (wr64 (+ *fk* #x10)) 2)
(set-pad (logior (ash 1 32) (ash 1 13) (ash 1 3) (ash 1 4))       ; Circle, Start, Up
         #xFF807F00)                                              ; right stick right; left stick up, a touch left
(clock-skip 16667)
(services-tick (clock-now))
(check "a sample after a 60th: tail 3, count 3" (list (wr64 (+ *fk* #x10)) (wr64 (+ *fk* #x18))) '(3 3))
(check "A, Plus, Up, the left stick's up, the right stick's right"
       (wr64 (+ (latest *fk*) 8)) (logior #x1 #x400 #x2000 (ash 2 16) (ash 4 20)))
(check "the sticks: left (-259, 32767), right (32767, 0)"
       (loop for i below 4 collect (sext 32 (wr32 (+ (latest *fk*) #x10 (* 4 i))))) '(-259 32767 32767 0))
(dotimes (i 20) (clock-skip 16667) (services-tick (clock-now)))
(check "after 20 more: the tail wrapped, count at most 16" (list (wr64 (+ *fk* #x10)) (wr64 (+ *fk* #x18))) '(6 16))

(format t "~%---- the styles and the Npads the program takes~%")
(request 4 100 (list #x4 0 0 0) :pid t)
(ask *hid* "SetSupportedNpadStyleSet JoyDual" 0)
(check "No1's style: JoyDual, its header a pair's"
       (list (wr32 +npad0+) (wr32 (+ +npad0+ #x14)) (wr32 (+ +npad0+ #x4188)) (wr8 (+ +npad0+ #x41ac))) '(4 0 #x30 5))
(clock-skip 16667)
(services-tick (clock-now))
(check "the JoyDual ring has the state, its attributes a pair's"
       (list (wr64 (+ (latest (lifo #x6c8)) 8)) (wr32 (+ (latest (lifo #x6c8)) #x20)))
       (list (logior #x1 #x400 #x2000 (ash 2 16) (ash 4 20)) #x15))
(ww32 +buf+ 1)
(request 4 102 '(0 0) :pid t :x (list (list +buf+ 4 0)))
(ask *hid* "SetSupportedNpadIdType No2" 0)
(check "No1 not taken: no style" (wr32 +npad0+) 0)
(set-pad 0 #x80808080)
(ww32 +buf+ 0)
(request 4 102 '(0 0) :pid t :x (list (list +buf+ 4 0)))
(ask *hid* "SetSupportedNpadIdType No1, the pad gone" 0)
(check "no controller: no style" (wr32 +npad0+) 0)

(format t "~%---- the rest~%")
(request 4 55 '() :c (list (list +buf+ 40)))
(ask *hid* "GetXpadIds" 2)
(request 4 62 '(0))
(ask *hid* "GetSixAxisSensorLifoHandle" 0)
(request 4 82 (list 0 0 0 0) :pid t)
(ask *hid* "IsSixAxisSensorAtRest" 1)
(request 4 200 (list #x10000))
(ask *hid* "GetVibrationDeviceInfo right" 2)
(request 4 202 (list 0 0 0 0) :pid t)
(ask *hid* "GetActualVibrationValue, no controller" 4)
(request 4 1001 '())
(ask *hid* "GetNpadCommunicationMode" 2)
(request 4 3110 (list 0 0 0 0) :pid t :copy (list 0))
(ask *hid* "InitializeJcms, not ported" 0)

(format t "~%---- Palma~%")
(request 4 525 '(1))
(check "SetPalmaBoostMode 1" (list (ask *hid* "SetPalmaBoostMode 1" 0) sys.horizon.service::*hid-palma-boost*) '(0 1))
(request 4 525 '(0))
(check "SetPalmaBoostMode 0" (list (ask *hid* "SetPalmaBoostMode 0" 0) sys.horizon.service::*hid-palma-boost*) '(0 0))
(request 4 527 '(1 0 0 0) :pid t)
(check "EnablePalmaBoostMode 1" (list (ask *hid* "EnablePalmaBoostMode 1" 0) sys.horizon.service::*hid-palma-boost*) '(0 1))
(request 4 500 '(9 0 0 0) :pid t)
(check "GetPalmaConnectionHandle of id 9: InvalidNpadId" (ask *hid* "GetPalmaConnectionHandle id 9" 0) #x1589CA)
(request 4 500 '(0 0 0 0) :pid t)
(ask *hid* "GetPalmaConnectionHandle No1" 2)
(defparameter *palma* (reply64 0))
(check "Palma connection handle No1" *palma* 1)
(request 4 501 (list (ldb (byte 32 0) *palma*) 0))
(check "InitializePalma" (ask *hid* "InitializePalma" 0) 0)
(defparameter *palma-ev* (ask-h *hid* 502 (list (ldb (byte 32 0) *palma*) 0) "AcquirePalmaOperationCompleteEvent"))
(check "Palma event clear at first" (poll (list *palma-ev*)) "EA01, index -1")
(request 4 506 (list (ldb (byte 32 0) *palma*) 0))
(ask *hid* "ReadPalmaStep" 0)
(check "Palma event signaled after ReadPalmaStep" (poll (list *palma-ev*)) "0, index 0")
(dotimes (i #x140) (ww8 (+ +buf+ i) #xAA))
(request 4 503 (list (ldb (byte 32 0) *palma*) 0) :b (list (list +buf+ #x140)))
(check "GetPalmaOperationInfo returns ReadPalmaStep (2), clears data and event"
       (list (ask *hid* "GetPalmaOperationInfo" 2) (reply64 0) (wr64 +buf+) (poll (list *palma-ev*)))
       '(0 2 0 "EA01, index -1"))
(request 4 519 (list (ldb (byte 32 0) *palma*) 0))
(check "GetPalmaOperationResult" (ask *hid* "GetPalmaOperationResult" 0) 0)
(request 4 516 (list 7 0 (ldb (byte 32 0) *palma*) 0))
(ask *hid* "SetPalmaDataBaseIdentificationVersion" 0)
(request 4 503 (list (ldb (byte 32 0) *palma*) 0) :b (list (list +buf+ #x140)))
(check "SetPalmaDataBaseIdentificationVersion op 13, ver 7"
       (list (ask *hid* "GetPalmaOperationInfo ver" 2) (reply64 0) (aref sys.horizon.service::*hid-palma-db-ver* 0))
       '(0 13 7))
(let ((rcs (list (prog2 (request 4 504 '(1 0 3 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 505 '(1 0 1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 507 '(1 0 1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 508 '(1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 509 '(1 0 0 0 16 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 510 '(1 0 0 0 16 0) :x (list (list +buf+ #x100 0))) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 511 '(1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 512 '(1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 513 '(1 0 0 0 1 0 0 0 2 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 514 '(1 0 0 0) :a (list (list +buf+ 16))) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 515 '(1 0 0 0 0 0 #x1000 0 64 0) :copy (list *shm*)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 517 '(1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 518 '(1 0 1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 520 '(0 0 1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 521 '(0 0 1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 522 '(1 0 0 0) :pid t) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 523 '(1 0 0 0) :pid t) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 524 '(1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 526 '(1 0)) (ipc-request *hid* +msg+ +msg-size+))
                 (prog2 (request 4 529 '(0 0) :pid t :x (list (list +buf+ 6 0))) (ipc-request *hid* +msg+ +msg-size+)))))
  (check "remaining Palma 504..529 return ok and set connectable flags"
         (list (every #'zerop rcs) sys.horizon.service::*hid-palma-all-conn* sys.horizon.service::*hid-palma-paired-conn*
               (aref sys.horizon.service::*hid-palma-step* 0))
         '(t 1 1 1)))
(request 4 528 '(1 0))
(check "GetPalmaBluetoothAddress" (list (ask *hid* "GetPalmaBluetoothAddress" 2) (reply64 0)) '(0 0))

(format t "samples: ~D; requests with no body here: ~D, to undeclared commands: ~D~%"
        sys.horizon.service::*hid-samples* *ipc-todo* *ipc-unknown*)

;; the hotplug list that the build fixes (params.lisp): the controllers on No1 to No8 and Handheld, and hid's entries
;; from it, with Other
(check "the hotplug list: npad, 9; hid's entries: 10" (list sys.horizon:*hotplug* sys.horizon.service::hid-entries)
       (list (list (list 'sys.horizon::npad 9)) 10))
