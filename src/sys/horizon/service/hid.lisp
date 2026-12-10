;;;; hid.lisp - hid: the shared memory's input rings, one controller from the host's pad, the npads' styles and ids.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/hid.c ([SCARLETNX]), which
;;;; is ported from Eden (src/hid_core/, its resources/npad/npad.cpp,
;;;; resources/ring_lifo.h, hid_result.h; src/core/hle/service/hid/hid_server.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2021, 2023 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's hid.swipc first declared them (src/sys/horizon/ipc/ifaces.lisp); the layout is hidlay.lisp's.
;;;;
;;;;   * The shared memory (0x40000 bytes, the program maps it read-only),
;;;;     made at the reset and sampled twice then, as the console's has
;;;;     been since its boot; then at each HID-TICK once a 60th of a second
;;;;     of the virtual clock has passed (the kernel's run calls it between
;;;;     its slices, src/sys/horizon/kernel/boot.lisp).
;;;;   * A sample: in each ring (17 entries; ScarletNX's hid_lifo_push) the
;;;;     next entry, its stamp the sampling number times two plus one while
;;;;     it is written and times two once it is whole; then the header's
;;;;     buffer count (17), count (16 at most) and tail.
;;;;   * One controller: HID slot 0 (src/lib/hid.lisp: HOST-HID-SAMPLE at
;;;;     each sample, the abstract state every machine's host has, with no
;;;;     SDL here), on Npad No1 while it is connected, in the first
;;;;     style of FullKey and JoyDual that the program supports (a generic
;;;;     pad, as ScarletNX takes an SDL gamepad), else JoyDual2 (bit 12) if
;;;;     supported, else none. Its buttons by their place on the pad (NX-PAD,
;;;;     solved at build time onto the abstract controls), as the 3DS's and
;;;;     the Vita's hid take them: the right face button A, the bottom B,
;;;;     the top X, the left Y; L1, R1, L2, R2 as L, R, ZL, ZR; Start and
;;;;     Select as Plus and Minus; L3 and R3 the sticks' presses; the d-pad. Each stick, -32767 to 32767 with up positive, presses
;;;;     its direction buttons past 0x4000. While *AM-DOCKED* is 0 (handheld
;;;;     mode), the handheld Npad carries the same controller too.
;;;;   * Each Npad's header (style, colours, device type, properties,
;;;;     battery, footer) is written when its style changes, and its style
;;;;     set update event signaled (all ten signaled at first). The global
;;;;     Npad condition: initialized, the hold type, valid.
;;;;   * The touch screen, the keyboard, the mouse and the debug pad are
;;;;     sampled with nothing in them (no touch, no key, no button).
;;;;   * The six-axis sensors have no source here: their rings stay empty,
;;;;     and every sensor is at rest. Vibration plays nothing: the values a
;;;;     program sends are kept for GetActualVibrationValue.
;;;;
;;;;   * An Ounce's mouse mode (Jcms, Nmouse): InitializeJcms / FinalizeJcms,
;;;;     StartJcms / StopJcms, InitializeNmouse / InitializeNmouse2 /
;;;;     FinalizeNmouse, SetNmousePointerRanges / GetNmousePointerRanges,
;;;;     EnableShowingCursor, SetNmousePointerPosition, EnableNmousePointer,
;;;;     and SetMouseLibraryVersion, sampling each active Jcms sensor ring
;;;;     and the five Nmouse pointer rings at HID-SAMPLE into the guest's
;;;;     transfer memories.
;;;;
;;;; Not ported: hid:sys, Joy-Con splits and merges (one generic pad has no
;;;; halves). Their commands answer with success and zeros, counted and
;;;; said once (*IPC-TODO*).
;;;;
;;;; Results: Switchbrew "Error codes", module 202.

(in-package :sys.horizon.service)

(defconstant rc-hid-memory-too-small #x2CA)       ; 202-1 MemoryTooSmall
(defconstant rc-hid-invalid-npad-id #x1589CA)        ; 202-709 InvalidNpadId

;; nn::hid::NpadStyleTag
(defconstant style-full-key #x1)
(defconstant style-handheld #x2)
(defconstant style-joy-dual #x4)
(defconstant style-joy-left #x8)
(defconstant style-joy-right #x10)
(defconstant style-joy-dual2 #x1000)
(defconstant style-joy-left2 #x2000)
(defconstant style-all #x307F)

(defconstant hid-entries +npad-entries+)             ; No1 to No8, Handheld, Other (params.lisp)
(defconstant hid-period 16667)                       ; a 60th of a second, microseconds
(defconstant hid-stick-press #x4000)
(defconstant hid-body-color #xFF323232)
(defconstant hid-button-color #xFFE6E6E6)
;; an Ounce's mouse mode ([SCARLETNX] hid.c)
(defconstant jcms-entry #x2C8)
(defconstant jcms-indexes 16)
(defconstant nmouse-lifo #x220)
(defconstant nmouse-entry #x818)
(defconstant nmouse-info #x8C40)
(defconstant nmouse-info-n #x1C)
(defconstant nmouse-cursor #x8E68)
(defconstant nmouse-merged 1)
(defconstant nmouse-left 2)
(defconstant nmouse-right 4)
(defconstant mouse-connected 3)                       ; transferable and connected
(defconstant npad-handheld #x20)
(defconstant nmice 5)

(declaim (type (unsigned-byte 32) *hid-shm* *hid-xpad-shm* *hid-six-shm* *hid-joysix-shm* *hid-styles-ok* *hid-ids*
               *hid-tail* *hid-entry* *hid-jcms-tmem* *hid-nmouse-tmem* *hid-jcms-on* *hid-mouse-tmp*)
         (type (unsigned-byte 64) *hid-samp* *hid-last* *hid-samples* *hid-hold* *hid-handheld-mode* *hid-comm-mode*
               *hid-jcms-addr* *hid-nmouse-addr*)
         (type (signed-byte 32) *hid-mouse-width* *hid-mouse-height* *hid-mouse-x* *hid-mouse-y*)
         (type (unsigned-byte 8) *hid-sampled* *hid-palma-boost* *hid-palma-all-conn* *hid-palma-paired-conn*)
         (type (simple-array (unsigned-byte 32) (10)) *hid-style* *hid-style-ev* *hid-palma-ev* *hid-palma-op*)
         (type (simple-array (unsigned-byte 8) (10)) *hid-palma-step*)
         (type (simple-array (signed-byte 32) (10)) *hid-palma-db-ver*)
         (type (simple-array (unsigned-byte 32) (8)) *hid-vibration*)
         (type (simple-array (unsigned-byte 32) (5)) *nmouse-type* *nmouse-npad*))
(defparameter *hid-shm* 0)
(defparameter *hid-xpad-shm* 0)
(defparameter *hid-six-shm* 0)
(defparameter *hid-joysix-shm* 0)
(defparameter *hid-styles-ok* style-all)           ; the styles the program supports
(defparameter *hid-ids* #x3FF)                     ; the Npads it takes, by entry
(defparameter *hid-hold* 0)                        ; NpadJoyHoldType: Vertical 0, Horizontal 1
(defparameter *hid-handheld-mode* 0)
(defparameter *hid-comm-mode* 0)
(defparameter *hid-samp* 0)                        ; the sampling number
(defparameter *hid-last* 0)                        ; the virtual clock at the last sample
(defparameter *hid-sampled* 0)                     ; 1 once sampled
(defparameter *hid-samples* 0)                     ; the samples taken
(defparameter *hid-tail* 0)                        ; the ring's entry hid-lifo-begin opened
(defparameter *hid-entry* 0)
(defparameter *hid-style* (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-style-ev* (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-palma-boost* 0)
(defparameter *hid-palma-all-conn* 0)
(defparameter *hid-palma-paired-conn* 0)
(defparameter *hid-palma-ev* (make-array 10 :element-type '(unsigned-byte 32) :initial-element event-max))
(defparameter *hid-palma-op* (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-palma-step* (make-array 10 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-palma-db-ver* (make-array 10 :element-type '(signed-byte 32) :initial-element 0))
;; the last vibration value of player 1's two motors: four f32 each (amplitude and frequency, low then high)
(defparameter *hid-vibration* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-jcms-tmem* tmem-max)
(defparameter *hid-nmouse-tmem* tmem-max)
(defparameter *hid-mouse-tmp* tmem-max)
(defparameter *hid-jcms-addr* 0)
(defparameter *hid-nmouse-addr* 0)
(defparameter *hid-jcms-on* 0)
(defparameter *hid-mouse-width* 0)
(defparameter *hid-mouse-height* 0)
(defparameter *hid-mouse-x* 0)
(defparameter *hid-mouse-y* 0)
(defparameter *nmouse-type*
  (make-array 5 :element-type '(unsigned-byte 32)
                :initial-contents (list nmouse-merged nmouse-left nmouse-right nmouse-left nmouse-right)))
(defparameter *nmouse-npad*
  (make-array 5 :element-type '(unsigned-byte 32)
                :initial-contents (list 0 0 0 npad-handheld npad-handheld)))

(defun hid-entry (id)
  "the entry of Npad id ID: No1 to No8 0 to 7, Handheld 8, Other 9; HID-ENTRIES for none"
  (declare (type (unsigned-byte 32) id))
  (cond ((< id 8) id) ((= id #x20) 8) ((= id #x10) 9) (t hid-entries)))

(defun hid-base () (shm-at *hid-shm*))

(defun hid-npad (e)
  (declare (type (unsigned-byte 32) e))
  (+ (hid-base) ho-npad (* e hs-npad-entry)))

;;; ---- the controller ---------------------------------------------------------------------------------

;; the controller's controls (nn::hid::NpadButton's bits) at their places on a Pro Controller, in the frame of
;; *HID-CONTROLS* (src/lib/hid.lisp): the right face button A, the bottom B, the top X, the left Y; L and R the
;; shoulders, ZL and ZR the triggers (digital), Plus and Minus the start and select of the middle, the sticks'
;; presses, the d-pad. Its sticks are its own (HID-AXIS below), each from the abstract stick the solve gives
(defhid-pad nx-pad
  (a       :button :place (40 0)    :bit 0)
  (b       :button :place (30 10)   :bit 1)
  (x       :button :place (30 -10)  :bit 2)
  (y       :button :place (20 0)    :bit 3)
  (stick-l :button :place (-15 20)  :bit 4 :role :press)
  (stick-r :button :place (15 20)   :bit 5 :role :press)
  (l       :button :place (-30 -30) :bit 6)
  (r       :button :place (30 -30)  :bit 7)
  (zl      :button :place (-30 -40) :bit 8)
  (zr      :button :place (30 -40)  :bit 9)
  (plus    :button :place (10 -5)   :bit 10 :role :start)
  (minus   :button :place (-10 -5)  :bit 11 :role :select)
  (left    :button :place (-40 0)   :bit 12)
  (up      :button :place (-30 -10) :bit 13)
  (right   :button :place (-20 0)   :bit 14)
  (down    :button :place (-30 10)  :bit 15)
  (lx      :axis   :axis :x :place (-15 20) :form :u8)
  (ly      :axis   :axis :y :place (-15 20) :form :u8)
  (rx      :axis   :axis :x :place (15 20)  :form :u8)
  (ry      :axis   :axis :y :place (15 20)  :form :u8))

(declaim (type (unsigned-byte 64) *hid-in*))
(defparameter *hid-in* 0)                          ; the controller's sample: HOST-HID-SAMPLE of slot 0

(defun hid-connected-p () (logbitp 32 (host-hid-sample 0)))

(defun hid-buttons (pad)
  "nn::hid::NpadButton from the controller's sample PAD, by the build's solve of NX-PAD"
  (declare (type (unsigned-byte 64) pad))
  (hid-pad-buttons nx-pad pad 0))

(defun hid-axis (v)
  "a stick's byte (centred at #x80, from the top or the left) as -32767..32767"
  (declare (type (unsigned-byte 32) v))
  (let ((d (- (sext 32 (logand v #xFF)) #x80)))
    (declare (type (signed-byte 32) d))
    (floor (* (max -127 d) 32767) 127)))

(defun stick-buttons (x y shift)
  "the direction buttons a stick at X, Y presses, from bit SHIFT: left, up, right, down"
  (declare (type (signed-byte 32) x y) (type (unsigned-byte 32) shift))
  (ash (logior (if (< x (- hid-stick-press)) 1 0) (if (> y hid-stick-press) 2 0)
               (if (> x hid-stick-press) 4 0) (if (< y (- hid-stick-press)) 8 0))
       shift))

;;; ---- the styles -------------------------------------------------------------------------------------

(defun hid-style-of (e)
  "the one style entry E has: the controller's on No1 (and on Handheld in handheld mode), else none"
  (declare (type (unsigned-byte 32) e))
  (let ((ok *hid-styles-ok*))
    (declare (type (unsigned-byte 32) ok))
    (cond ((not (logbitp e *hid-ids*)) 0)
          ((not (hid-connected-p)) 0)
          ((= e 0) (cond ((/= (logand ok style-full-key) 0) style-full-key)
                         ((/= (logand ok style-joy-dual) 0) style-joy-dual)
                         (t (logand ok style-joy-dual2))))
          ((and (= e 8) (= *am-docked* 0)) (logand ok style-handheld))
          (t 0))))

(defun hid-classic-style (s)
  (declare (type (unsigned-byte 32) s))
  (cond ((= s style-joy-dual2) style-joy-dual) ((= s style-joy-left2) style-joy-left) (t s)))

(defun hid-write-condition ()
  (let ((c (+ (hid-base) ho-npad-condition)))
    (declare (type (unsigned-byte 64) c))
    (ww32 (+ c ho-condition-initialized) 1)
    (ww32 (+ c ho-condition-hold-type) (ldb (byte 32 0) *hid-hold*))
    (ww32 (+ c ho-condition-valid) 1))
  nil)

(defun hid-write-header (e style)
  "entry E's header for its new STYLE, as the console sets it"
  (declare (type (unsigned-byte 32) e style))
  (let* ((n (hid-npad e)) (s (hid-classic-style style))
         (device (cond ((= s style-full-key) 1) ((= s style-handheld) #xC) ((= s style-joy-dual) #x30) (t 0)))
         (props (cond ((= s style-full-key) #x6800) ((or (= s style-handheld) (= s style-joy-dual)) #xE800) (t 0)))
         (footer (cond ((= s style-full-key) 12) ((= s style-handheld) 4) ((= s style-joy-dual) 5) (t 0))))
    (declare (type (unsigned-byte 64) n) (type (unsigned-byte 32) s device props footer))
    (ww32 (+ n ho-npad-style-set) style)
    (ww32 (+ n ho-npad-joy-assignment-mode) 0)
    (dotimes (i (+ hs-full-key-color hs-joy-color)) (ww8 (+ n ho-npad-full-key-color i) 0))
    (ww32 (+ n ho-npad-full-key-color) (if (= s 0) 2 0))                     ; ColorAttribute: Ok, NoController
    (ww32 (+ n ho-npad-joy-color) (if (= (logand s (lognot style-full-key)) 0) 2 0))
    (unless (= s 0)
      (ww32 (+ n ho-npad-full-key-color 4) hid-body-color)
      (ww32 (+ n ho-npad-full-key-color 8) hid-button-color))
    (unless (= (logand s (lognot style-full-key)) 0)
      (dotimes (i 2)
        (ww32 (+ n ho-npad-joy-color 4 (* 8 i)) hid-body-color)
        (ww32 (+ n ho-npad-joy-color 8 (* 8 i)) hid-button-color)))
    (ww32 (+ n ho-npad-device-type) device)
    (ww64 (+ n ho-npad-system-properties) props)
    (dotimes (i 3) (ww32 (+ n ho-npad-battery-level (* 4 i)) (if (= s 0) 0 4)))   ; Full
    (ww8 (+ n ho-npad-footer-type) footer)
    ;; each sensor of the new style newly assigned (SixAxisSensorProperties, after the lark and lucia types)
    (dotimes (i 6) (ww8 (+ n ho-npad-lark-type #x10 i) 0))
    (dotimes (i 5)
      (when (logbitp i s) (ww8 (+ n ho-npad-lark-type #x10 i (if (> i 2) 1 0)) 1)))
    (when (/= (logand s style-joy-dual) 0) (ww8 (+ n ho-npad-lark-type #x13) 1)))
  nil)

(defun hid-layout ()
  "each entry's style in the shared memory, and the program told of each change"
  (dotimes (e hid-entries)
    (let ((s (hid-style-of e)))
      (declare (type (unsigned-byte 32) s))
      (unless (= s (aref *hid-style* e))
        (setf (aref *hid-style* e) s)
        (hid-write-header e s)
        (event-signal (aref *hid-style-ev* e)))))
  nil)

;;; ---- the rings --------------------------------------------------------------------------------------

(defun hid-lifo-begin (lifo n)
  "the next entry of the ring at LIFO, of N bytes each, opened: its stamp odd -> the state's address"
  (declare (type (unsigned-byte 64) lifo) (type (unsigned-byte 32) n))
  (setq *hid-tail* (mod (+ (wr64 (+ lifo ho-lifo-tail)) 1) hid-lifo-entries))
  (let ((entry (+ lifo hs-lifo-header (* *hid-tail* n))))
    (declare (type (unsigned-byte 64) entry))
    (ww64 entry (logior (ash *hid-samp* 1) 1))
    (+ entry 8)))

(defun hid-lifo-end (lifo state)
  "the entry whose state is at STATE whole: its stamp even, the header moved on"
  (declare (type (unsigned-byte 64) lifo state))
  (ww64 (- state 8) (ash *hid-samp* 1))
  (ww64 (+ lifo ho-lifo-buffer-count) hid-lifo-entries)
  (let ((count (wr64 (+ lifo ho-lifo-count))))
    (declare (type (unsigned-byte 64) count))
    (when (< count (- hid-lifo-entries 1)) (ww64 (+ lifo ho-lifo-count) (+ count 1))))
  (ww64 (+ lifo ho-lifo-tail) *hid-tail*)
  nil)

(defun hid-push-empty (lifo n size)
  "a state of SIZE bytes with nothing in it but the sampling number, into the ring at LIFO"
  (declare (type (unsigned-byte 64) lifo) (type (unsigned-byte 32) n size))
  (let ((st (hid-lifo-begin lifo n)))
    (declare (type (unsigned-byte 64) st))
    (ww64 st *hid-samp*)
    (dotimes (i (- (floor size 8) 1)) (ww64 (+ st 8 (* 8 i)) 0))
    (hid-lifo-end lifo st))
  nil)

(defun hid-push-npad (lifo style)
  "an NpadCommonState of the controller in STYLE (0: none) into the ring at LIFO"
  (declare (type (unsigned-byte 64) lifo) (type (unsigned-byte 32) style))
  (if (= style 0)
      (hid-push-empty lifo hs-npad-storage hs-npad-common)
      (let* ((st (hid-lifo-begin lifo hs-npad-storage)) (pad *hid-in*)
             (lx (hid-axis (hid-pad-axis nx-pad lx 0 pad))) (ly (- (hid-axis (hid-pad-axis nx-pad ly 0 pad))))
             (rx (hid-axis (hid-pad-axis nx-pad rx 0 pad))) (ry (- (hid-axis (hid-pad-axis nx-pad ry 0 pad)))))
        (declare (type (unsigned-byte 64) st pad) (type (signed-byte 32) lx ly rx ry))
        (ww64 (+ st ho-common-sampling) *hid-samp*)
        (ww64 (+ st ho-common-buttons)
              (logior (hid-buttons pad) (stick-buttons lx ly 16) (stick-buttons rx ry 20)))
        (ww32 (+ st ho-common-stick-l) (wrap 32 lx))
        (ww32 (+ st ho-common-stick-l 4) (wrap 32 ly))
        (ww32 (+ st ho-common-stick-r) (wrap 32 rx))
        (ww32 (+ st ho-common-stick-r 4) (wrap 32 ry))
        ;; NpadAttribute: connected, and wired and each Joy-Con's for the handheld and a pair
        (ww32 (+ st ho-common-attributes)
              (cond ((= style style-handheld) #x3F) ((= style style-joy-dual) #x15) (t 1)))
        (ww32 (+ st ho-common-attributes 4) 0)
        (hid-lifo-end lifo st)))
  nil)

(defun hid-sample ()
  "a sample of every ring: the controller read once (the latest the console reads it), then the layout, as a
   controller may have come or gone"
  (setq *hid-in* (host-hid-sample 0))
  (hid-layout)
  (setq *hid-samp* (+ *hid-samp* 1) *hid-samples* (+ *hid-samples* 1))
  (dotimes (e hid-entries)
    (let ((s (hid-classic-style (aref *hid-style* e))) (n (hid-npad e)))
      (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) n))
      ;; the five styles' rings, the handheld's state in the full-key ring too, for a program reading it so
      (hid-push-npad (+ n ho-npad-full-key-lifo) (if (or (= s style-full-key) (= s style-handheld)) s 0))
      (hid-push-npad (+ n ho-npad-handheld-lifo) (if (= s style-handheld) s 0))
      (hid-push-npad (+ n ho-npad-joy-dual-lifo) (if (= s style-joy-dual) s 0))
      (hid-push-npad (+ n ho-npad-joy-left-lifo) 0)
      (hid-push-npad (+ n ho-npad-joy-right-lifo) 0)
      (hid-push-npad (+ n ho-npad-palma-lifo) 0)
      (hid-push-npad (+ n ho-npad-system-ext-lifo) s)))
  (let ((b (hid-base)))
    (declare (type (unsigned-byte 64) b))
    (hid-push-empty (+ b ho-touchscreen ho-touch-lifo) hs-touch-storage hs-touch-screen-state)
    (hid-push-empty (+ b ho-debug-pad) (+ 8 hs-debug-pad-state) hs-debug-pad-state)
    (hid-push-empty (+ b ho-mouse ho-mouse-lifo) (+ 8 hs-mouse-state) hs-mouse-state)
    (hid-push-empty (+ b ho-keyboard ho-keyboard-lifo) (+ 8 hs-keyboard-state) hs-keyboard-state))
  (hid-mouse-update)
  nil)

(defun hid-nmouse-handle (i)
  "fixed synthetic handle for Nmouse slot I"
  (declare (type (unsigned-byte 32) i))
  (logior #x4E4D000000000000 (+ i 1)))

(defun hid-mouse-update ()
  "push one sample to active Jcms and Nmouse transfer-memory rings"
  (when (/= *hid-jcms-addr* 0)
    (dotimes (i jcms-indexes)
      (when (logbitp i *hid-jcms-on*)
        (let* ((lifo (+ *hid-jcms-addr* (* i jcms-entry)))
               (st (hid-lifo-begin lifo (+ 8 #x20))))
          (declare (type (unsigned-byte 64) lifo st))
          (ww64 st 0)
          (ww64 (+ st 8) *hid-samp*)
          (ww64 (+ st #x10) 0)
          (ww32 (+ st #x18) mouse-connected)
          (ww32 (+ st #x1C) 0)
          (hid-lifo-end lifo st)))))
  (when (/= *hid-nmouse-addr* 0)
    (when (< *hid-mouse-x* 0) (setq *hid-mouse-x* 0))
    (when (< *hid-mouse-y* 0) (setq *hid-mouse-y* 0))
    (when (>= *hid-mouse-x* *hid-mouse-width*)
      (setq *hid-mouse-x* (if (> *hid-mouse-width* 0) (- *hid-mouse-width* 1) 0)))
    (when (>= *hid-mouse-y* *hid-mouse-height*)
      (setq *hid-mouse-y* (if (> *hid-mouse-height* 0) (- *hid-mouse-height* 1) 0)))
    (let ((now-ns (* (clock-now) 1000))
          (mx (wrap 32 *hid-mouse-x*))
          (my (wrap 32 *hid-mouse-y*)))
      (declare (type (unsigned-byte 64) now-ns) (type (unsigned-byte 32) mx my))
      (dotimes (i nmice)
        (let* ((lifo (+ *hid-nmouse-addr* nmouse-lifo (* i nmouse-entry)))
               (st (hid-lifo-begin lifo (+ 8 #x70)))
               (moves (/= (aref *nmouse-type* i) nmouse-left)))
          (declare (type (unsigned-byte 64) lifo st))
          (dotimes (k 14) (ww64 (+ st (* k 8)) 0))
          (ww64 st now-ns)
          (ww64 (+ st 8) *hid-samp*)
          (when moves
            (ww32 (+ st #x10) mx)
            (ww32 (+ st #x14) my))
          (ww32 (+ st #x2C) mouse-connected)
          (hid-lifo-end lifo st)))))
  nil)

;; hid's part of SERVICES-TICK (hooks.lisp): a sample once a 60th of a second of the virtual clock passed
(defun hid-tick (now)
  (declare (type (unsigned-byte 64) now))
  (when (and (/= *hid-shm* shm-max) (or (= *hid-sampled* 0) (>= now (+ *hid-last* hid-period))))
    (setq *hid-sampled* 1 *hid-last* now)
    (hid-sample))
  nil)

;; hid's part of SERVICES-RESET (hooks.lisp): every style and every Npad until the program says which it takes,
;; Joy-Cons held upright; the rings sampled twice, as the console's have been since its boot
(defun hid-reset ()
  (setq *hid-styles-ok* style-all *hid-ids* #x3FF *hid-hold* 0 *hid-handheld-mode* 0 *hid-comm-mode* 0
        *hid-samp* 0 *hid-last* 0 *hid-sampled* 0 *hid-samples* 0
        *hid-palma-boost* 0 *hid-palma-all-conn* 0 *hid-palma-paired-conn* 0
        *hid-jcms-tmem* tmem-max *hid-nmouse-tmem* tmem-max *hid-mouse-tmp* tmem-max
        *hid-jcms-addr* 0 *hid-nmouse-addr* 0 *hid-jcms-on* 0
        *hid-mouse-width* 0 *hid-mouse-height* 0 *hid-mouse-x* 0 *hid-mouse-y* 0)
  (dotimes (e hid-entries)
    (setf (aref *hid-palma-ev* e) event-max (aref *hid-palma-op* e) 0
          (aref *hid-palma-step* e) 0 (aref *hid-palma-db-ver* e) 0))
  (dotimes (i 8) (setf (aref *hid-vibration* i) 0))
  (dotimes (m 2)
    (setf (aref *hid-vibration* (+ (* 4 m) 1)) #x43200000       ; 160.0, the low band's frequency
          (aref *hid-vibration* (+ (* 4 m) 3)) #x43A00000))     ; 320.0, the high band's
  (setq *hid-shm* (shm-new hs-shm 1) *hid-xpad-shm* (shm-new #x1000 1) *hid-six-shm* (shm-new #x1000 1)
        *hid-joysix-shm* (shm-new #x1000 1))
  (if (= *hid-shm* shm-max)
      (ipc-say 0 "hid: no shared memory is free")
      (progn
        (dotimes (e hid-entries)
          (setf (aref *hid-style* e) #xFFFFFFFF (aref *hid-style-ev* e) (+ +ev-hid+ e)))
        (hid-layout)
        (dotimes (e hid-entries) (event-signal (aref *hid-style-ev* e)))
        (hid-write-condition)
        (hid-sample)
        (hid-sample)
        (setq *hid-sampled* 1 *hid-last* (clock-now))))
  nil)

;;; ---- the interfaces ---------------------------------------------------------------------------------

(defmacro hid-shm-handle (var slot)
  `(progn (setq ,var (if (= ,slot shm-max) 0 (shm-new-handle ,slot)))
          (if (= ,var 0) rc-out-of-handles rc-ok)))

(defun hid-motor-index (handle)
  "player 1's motor behind a VibrationDeviceHandle (its Npad id at bits 8..15, the side at 16) -> 0 or 1, or 2
   for one no controller has"
  (declare (type (unsigned-byte 32) handle))
  (let ((e (hid-entry (ldb (byte 8 8) handle))))
    (declare (type (unsigned-byte 32) e))
    (if (and (< e hid-entries) (/= (aref *hid-style* e) 0)) (ldb (byte 1 16) handle) 2)))

(defun hid-vibrate (handle value)
  "the VibrationValue at guest address VALUE for the motor HANDLE names, kept"
  (declare (type (unsigned-byte 32) handle) (type (unsigned-byte 64) value))
  (let ((m (hid-motor-index handle)))
    (declare (type (unsigned-byte 32) m))
    (when (< m 2)
      (dotimes (i 4) (setf (aref *hid-vibration* (+ (* 4 m) i)) (wr32 (+ value (* 4 i)))))))
  nil)

(defun hid-palma-slot (handle)
  "the slot index 0..HID-ENTRIES-1 of PalmaConnectionHandle HANDLE, or HID-ENTRIES when invalid"
  (declare (type (unsigned-byte 64) handle))
  (if (and (>= handle 1) (<= handle hid-entries)) (wrap 32 (- handle 1)) hid-entries))

(defun hid-palma-ensure-event (slot)
  "kernel operation-complete event for Palma SLOT, allocated from the dynamic request pool on first use"
  (declare (type (unsigned-byte 32) slot))
  (let ((ev (aref *hid-palma-ev* slot)))
    (declare (type (unsigned-byte 32) ev))
    (when (= ev event-max)
      (setq ev (event-new 0))
      (setf (aref *hid-palma-ev* slot) ev))
    ev))

(defun hid-palma-complete (handle op)
  "record completed Palma operation OP on connection HANDLE and signal its operation event"
  (declare (type (unsigned-byte 64) handle) (type (unsigned-byte 32) op))
  (let ((slot (hid-palma-slot handle)))
    (declare (type (unsigned-byte 32) slot))
    (if (>= slot hid-entries)
        rc-hid-invalid-npad-id
        (let ((ev (aref *hid-palma-ev* slot)))
          (declare (type (unsigned-byte 32) ev))
          (setf (aref *hid-palma-op* slot) op)
          (when (< ev event-max) (event-signal ev))
          rc-ok))))

(defipc-command "nn::hid::IHidServer" 0 "CreateAppletResource"
  :args ((aruid aruid))
  :out-objects ((resource "nn::hid::IAppletResource"))
  (let ((o (obj-new (iface-of "nn::hid::IAppletResource") (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max) rc-out-of-handles (progn (setq resource (+ o 1)) rc-ok))))

(defipc-command "nn::hid::IHidServer" 1 "ActivateDebugPad"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 11 "ActivateTouchScreen"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 21 "ActivateMouse"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 31 "ActivateKeyboard"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 32 "SendKeyboardLockKeyEvent"
  :args ((events u32) (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 40 "AcquireXpadIdEventHandle"
  :args ((unknown u64))
  :out-handles ((event copy))
  (setq event (event-give 0)) (if (= event 0) rc-out-of-handles rc-ok))

(defipc-command "nn::hid::IHidServer" 51 "ActivateXpad"
  :args ((id "nn::hid::BasicXpadId") (aruid aruid))
  :stub t)

;; the basic Xpads a program enumerates: 0 to 3, as Eden answers since 10.0.0
(defipc-command "nn::hid::IHidServer" 55 "GetXpadIds"
  :buffers ((ids #xA (bytes 4)))
  :outs ((count i64))
  (dotimes (i 4) (when (<= (* (+ i 1) 4) ids-size) (ww32 (+ ids (* 4 i)) i)))
  (setq count 4)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 56 "ActivateJoyXpad"
  :args ((id "nn::hid::JoyXpadId"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 58 "GetJoyXpadLifoHandle"
  :args ((id "nn::hid::JoyXpadId"))
  :out-handles ((lifo copy))
  (hid-shm-handle lifo *hid-xpad-shm*))

(defipc-command "nn::hid::IHidServer" 59 "GetJoyXpadIds"
  :buffers ((ids #xA (bytes 4)))
  :outs ((count i64))
  :stub t)

(defipc-command "nn::hid::IHidServer" 60 "ActivateSixAxisSensor"
  :args ((id "nn::hid::BasicXpadId"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 61 "DeactivateSixAxisSensor"
  :args ((id "nn::hid::BasicXpadId"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 62 "GetSixAxisSensorLifoHandle"
  :args ((id "nn::hid::BasicXpadId"))
  :out-handles ((lifo copy))
  (hid-shm-handle lifo *hid-six-shm*))

(defipc-command "nn::hid::IHidServer" 63 "ActivateJoySixAxisSensor"
  :args ((id "nn::hid::JoyXpadId"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 64 "DeactivateJoySixAxisSensor"
  :args ((id "nn::hid::JoyXpadId"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 65 "GetJoySixAxisSensorLifoHandle"
  :args ((id "nn::hid::JoyXpadId"))
  :out-handles ((lifo copy))
  (hid-shm-handle lifo *hid-joysix-shm*))

(defipc-command "nn::hid::IHidServer" 66 "StartSixAxisSensor"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 67 "StopSixAxisSensor"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 68 "IsSixAxisSensorFusionEnabled"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((enabled b8))
  (setq enabled 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 69 "EnableSixAxisSensorFusion"
  :args ((enabled b8) (handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 70 "SetSixAxisSensorFusionParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (parameters "nn::hid::SixAxisSensorFusionParameters") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 71 "GetSixAxisSensorFusionParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((parameters "nn::hid::SixAxisSensorFusionParameters"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 72 "ResetSixAxisSensorFusionParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 73 "SetAccelerometerParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (parameters "nn::hid::AccelerometerParameters") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 74 "GetAccelerometerParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((parameters "nn::hid::AccelerometerParameters"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 75 "ResetAccelerometerParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 76 "SetAccelerometerPlayMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (mode u32) (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 77 "GetAccelerometerPlayMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((mode u32))
  :stub t)

(defipc-command "nn::hid::IHidServer" 78 "ResetAccelerometerPlayMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 79 "SetGyroscopeZeroDriftMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (mode u32) (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 80 "GetGyroscopeZeroDriftMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((mode u32))
  :stub t)

(defipc-command "nn::hid::IHidServer" 81 "ResetGyroscopeZeroDriftMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 82 "IsSixAxisSensorAtRest"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((at-rest b8))
  (setq at-rest 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 83 "IsFirmwareUpdateAvailableForSixAxisSensor"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((available b8))
  :stub t)

(defipc-command "nn::hid::IHidServer" 91 "ActivateGesture"
  :args ((basic-gesture-id i32) (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 100 "SetSupportedNpadStyleSet"
  :args ((style-set "nn::hid::NpadStyleSet") (aruid aruid))
  (setq *hid-styles-ok* (logand style-set style-all)) (hid-layout) rc-ok)

(defipc-command "nn::hid::IHidServer" 101 "GetSupportedNpadStyleSet"
  :args ((aruid aruid))
  :outs ((style-set "nn::hid::NpadStyleSet"))
  (setq style-set *hid-styles-ok*) rc-ok)

(defipc-command "nn::hid::IHidServer" 102 "SetSupportedNpadIdType"
  :args ((aruid aruid))
  :buffers ((ids #x9 (bytes 4)))
  (let ((mask 0))
    (declare (type (unsigned-byte 32) mask))
    (dotimes (i (floor ids-size 4))
      (let ((e (hid-entry (wr32 (+ ids (* 4 i))))))
        (declare (type (unsigned-byte 32) e))
        (when (< e hid-entries) (setq mask (logior mask (ash 1 e))))))
    (setq *hid-ids* mask))
  (hid-layout)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 103 "ActivateNpad"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 104 "DeactivateNpad"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 106 "AcquireNpadStyleSetUpdateEventHandle"
  :args ((id "nn::hid::NpadIdType") (aruid aruid) (event-ptr u64))
  :out-handles ((event copy))
  (let ((e (hid-entry id)))
    (declare (type (unsigned-byte 32) e))
    (if (>= e hid-entries)
        rc-hid-invalid-npad-id
        (progn (setq event (event-new-handle (aref *hid-style-ev* e))) (if (= event 0) rc-out-of-handles rc-ok)))))

(defipc-command "nn::hid::IHidServer" 107 "DisconnectNpad"
  :args ((id "nn::hid::NpadIdType") (aruid aruid))
  :stub t)

;; the player lights: one more from the left for No1 to No4, then the console's patterns for No5 to No8
(defipc-command "nn::hid::IHidServer" 108 "GetPlayerLedPattern"
  :args ((id "nn::hid::NpadIdType"))
  :outs ((pattern u64))
  (setq pattern (case id (0 1) (1 3) (2 7) (3 #xF) (4 9) (5 5) (6 #xD) (7 6) (t 0)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 109 "ActivateNpadWithRevision"
  :args ((revision i32) (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 120 "SetNpadJoyHoldType"
  :args ((aruid aruid) (hold-type "nn::hid::NpadJoyHoldType"))
  (setq *hid-hold* hold-type) (hid-layout) (hid-write-condition) rc-ok)

(defipc-command "nn::hid::IHidServer" 121 "GetNpadJoyHoldType"
  :args ((aruid aruid))
  :outs ((hold-type "nn::hid::NpadJoyHoldType"))
  (setq hold-type *hid-hold*) rc-ok)

;; one generic pad: no Joy-Con to split or merge, the layout as it was
(defipc-command "nn::hid::IHidServer" 122 "SetNpadJoyAssignmentModeSingleByDefault"
  :args ((id "nn::hid::NpadIdType") (aruid aruid))
  (hid-layout) rc-ok)

(defipc-command "nn::hid::IHidServer" 123 "SetNpadJoyAssignmentModeSingle"
  :args ((id "nn::hid::NpadIdType") (aruid aruid) (type "nn::hid::NpadJoyDeviceType"))
  (hid-layout) rc-ok)

(defipc-command "nn::hid::IHidServer" 124 "SetNpadJoyAssignmentModeDual"
  :args ((id "nn::hid::NpadIdType") (aruid aruid))
  (hid-layout) rc-ok)

(defipc-command "nn::hid::IHidServer" 125 "MergeSingleJoyAsDualJoy"
  :args ((id1 "nn::hid::NpadIdType") (id2 "nn::hid::NpadIdType") (aruid aruid))
  (if (or (>= (hid-entry id1) hid-entries) (>= (hid-entry id2) hid-entries))
      rc-hid-invalid-npad-id
      (progn (hid-layout) rc-ok)))

(defipc-command "nn::hid::IHidServer" 126 "StartLrAssignmentMode"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 127 "StopLrAssignmentMode"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 128 "SetNpadHandheldActivationMode"
  :args ((aruid aruid) (mode "nn::hid::NpadHandheldActivationMode"))
  (setq *hid-handheld-mode* mode) rc-ok)

(defipc-command "nn::hid::IHidServer" 129 "GetNpadHandheldActivationMode"
  :args ((aruid aruid))
  :outs ((mode "nn::hid::NpadHandheldActivationMode"))
  (setq mode *hid-handheld-mode*) rc-ok)

(defipc-command "nn::hid::IHidServer" 130 "SwapNpadAssignment"
  :args ((id1 "nn::hid::NpadIdType") (id2 "nn::hid::NpadIdType") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 131 "IsUnintendedHomeButtonInputProtectionEnabled"
  :args ((id "nn::hid::NpadIdType") (aruid aruid))
  :outs ((enabled b8))
  :stub t)

(defipc-command "nn::hid::IHidServer" 132 "EnableUnintendedHomeButtonInputProtection"
  :args ((enabled b8) (id "nn::hid::NpadIdType") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 133 "SetNpadJoyAssignmentModeSingleWithDestination"
  :args ((id "nn::hid::NpadIdType") (aruid aruid) (type "nn::hid::NpadJoyDeviceType"))
  :outs ((is-reassigned b8) (new-id "nn::hid::NpadIdType"))
  (hid-layout)
  (setq is-reassigned 0 new-id id)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 134 "SetNpadAnalogStickUseCenterClamp"
  :args ((use-center-clamp b8) (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 135 "SetNpadCaptureButtonAssignment"
  :args ((style "nn::hid::NpadStyleSet") (aruid aruid) (buttons u64))
  :stub t)

(defipc-command "nn::hid::IHidServer" 136 "ClearNpadCaptureButtonAssignment"
  :args ((aruid aruid))
  :stub t)

;; a linear resonant actuator on each side
(defipc-command "nn::hid::IHidServer" 200 "GetVibrationDeviceInfo"
  :args ((handle "nn::hid::VibrationDeviceHandle"))
  :outs ((info "nn::hid::VibrationDeviceInfo"))
  (out-put info 4 1)
  (out-put (+ info 4) 4 (+ 1 (ldb (byte 1 16) handle)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 201 "SendVibrationValue"
  :args ((handle "nn::hid::VibrationDeviceHandle") (value "nn::hid::VibrationValue") (aruid aruid))
  (hid-vibrate handle value) rc-ok)

(defipc-command "nn::hid::IHidServer" 202 "GetActualVibrationValue"
  :args ((handle "nn::hid::VibrationDeviceHandle") (aruid aruid))
  :outs ((value "nn::hid::VibrationValue"))
  (let ((m (hid-motor-index handle)))
    (declare (type (unsigned-byte 32) m))
    (dotimes (i 4)
      (out-put (+ value (* 4 i)) 4
               (cond ((< m 2) (aref *hid-vibration* (+ (* 4 m) i)))
                     ((= i 1) #x43200000) ((= i 3) #x43A00000) (t 0)))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 203 "CreateActiveVibrationDeviceList"
  :out-objects ((list "nn::hid::IActiveVibrationDeviceList"))
  (let ((o (obj-new (iface-of "nn::hid::IActiveVibrationDeviceList") (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max) rc-out-of-handles (progn (setq list (+ o 1)) rc-ok))))

(defipc-command "nn::hid::IHidServer" 204 "PermitVibration"
  :args ((permitted b8))
  :stub t)

(defipc-command "nn::hid::IHidServer" 205 "IsVibrationPermitted"
  :outs ((permitted b8))
  (setq permitted 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 206 "SendVibrationValues"
  :args ((aruid "nn::applet::AppletResourceUserId"))
  :buffers ((handles #x9 (bytes 4)) (values #x9 (bytes #x10)))
  (dotimes (i (min (floor handles-size 4) (floor values-size 16)))
    (hid-vibrate (wr32 (+ handles (* 4 i))) (+ values (* 16 i))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 207 "SendVibrationGcErmCommand"
  :args ((handle "nn::hid::VibrationDeviceHandle") (aruid aruid) (command "nn::hid::VibrationGcErmCommand"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 208 "GetActualVibrationGcErmCommand"
  :args ((handle "nn::hid::VibrationDeviceHandle") (aruid aruid))
  :outs ((command "nn::hid::VibrationGcErmCommand"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 209 "BeginPermitVibrationSession"
  :args ((aruid "nn::applet::AppletResourceUserId"))
  :stub t)

(defipc-command "nn::hid::IHidServer" 210 "EndPermitVibrationSession"
  :stub t)

(defipc-command "nn::hid::IHidServer" 211 "IsVibrationDeviceMounted"
  :args ((handle "nn::hid::VibrationDeviceHandle") (aruid aruid))
  :outs ((mounted b8))
  (setq mounted (if (< (hid-motor-index handle) 2) 1 0)) rc-ok)

(defipc-command "nn::hid::IHidServer" 212 "SendVibrationValueInBool"
  :args ((value b8) (handle "nn::hid::VibrationDeviceHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 214 "SendVibrationValuesWithMode"
  :args ((mode u16) (aruid "nn::applet::AppletResourceUserId"))
  :buffers ((handles #x9 (bytes 4)) (values #x9 (bytes #x10)))
  (dotimes (i (min (floor handles-size 4) (floor values-size 16)))
    (hid-vibrate (wr32 (+ handles (* 4 i))) (+ values (* 16 i))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 300 "ActivateConsoleSixAxisSensor"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 301 "StartConsoleSixAxisSensor"
  :args ((handle "nn::hid::ConsoleSixAxisSensorHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 302 "StopConsoleSixAxisSensor"
  :args ((handle "nn::hid::ConsoleSixAxisSensorHandle") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 303 "ActivateSevenSixAxisSensor"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 304 "StartSevenSixAxisSensor"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 305 "StopSevenSixAxisSensor"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 306 "InitializeSevenSixAxisSensor"
  :args ((aruid aruid) (tmem1-size u64) (tmem2-size u64))
  :handles ((tmem1 copy) (tmem2 copy))
  :stub t)

(defipc-command "nn::hid::IHidServer" 307 "FinalizeSevenSixAxisSensor"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 308 "SetSevenSixAxisSensorFusionStrength"
  :args ((strength f32) (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 309 "GetSevenSixAxisSensorFusionStrength"
  :args ((aruid aruid))
  :outs ((strength f32))
  :stub t)

(defipc-command "nn::hid::IHidServer" 310 "ResetSevenSixAxisSensorTimestamp"
  :args ((aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 400 "IsUsbFullKeyControllerEnabled"
  :outs ((enabled b8))
  :stub t)

;; Palma (no hardware accessory attached; operations complete cleanly with zeroed data)
(defipc-command "nn::hid::IHidServer" 500 "GetPalmaConnectionHandle"
  :args ((id "nn::hid::NpadIdType") (aruid aruid))
  :outs ((handle "nn::hid::PalmaConnectionHandle"))
  (let ((e (hid-entry id)))
    (declare (type (unsigned-byte 32) e))
    (if (>= e hid-entries)
        rc-hid-invalid-npad-id
        (progn (setq handle (+ e 1)) rc-ok))))

(defipc-command "nn::hid::IHidServer" 501 "InitializePalma"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  (if (>= (hid-palma-slot handle) hid-entries) rc-hid-invalid-npad-id rc-ok))

(defipc-command "nn::hid::IHidServer" 502 "AcquirePalmaOperationCompleteEvent"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  :out-handles ((event copy))
  (let ((slot (hid-palma-slot handle)))
    (declare (type (unsigned-byte 32) slot))
    (if (>= slot hid-entries)
        rc-hid-invalid-npad-id
        (let ((ev (hid-palma-ensure-event slot)))
          (declare (type (unsigned-byte 32) ev))
          (if (= ev event-max)
              rc-out-of-handles
              (progn (setq event (event-new-handle ev)) (if (= event 0) rc-out-of-handles rc-ok)))))))

(defipc-command "nn::hid::IHidServer" 503 "GetPalmaOperationInfo"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  :buffers ((data #x6))
  :outs ((operation-type "nn::hid::PalmaOperationType"))
  (let ((slot (hid-palma-slot handle)))
    (declare (type (unsigned-byte 32) slot))
    (if (>= slot hid-entries)
        rc-hid-invalid-npad-id
        (let ((ev (aref *hid-palma-ev* slot)))
          (declare (type (unsigned-byte 32) ev))
          (when (< ev event-max) (event-clear ev))
          (when (/= data 0) (dotimes (i (min data-size #x140)) (ww8 (+ data i) 0)))
          (setq operation-type (aref *hid-palma-op* slot))
          rc-ok))))

(defipc-command "nn::hid::IHidServer" 504 "PlayPalmaActivity"
  :args ((handle "nn::hid::PalmaConnectionHandle") (activity u64))
  (hid-palma-complete handle 0))

(defipc-command "nn::hid::IHidServer" 505 "SetPalmaFrModeType"
  :args ((handle "nn::hid::PalmaConnectionHandle") (mode "nn::hid::PalmaFrModeType"))
  (hid-palma-complete handle 1))

(defipc-command "nn::hid::IHidServer" 506 "ReadPalmaStep"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  (hid-palma-complete handle 2))

(defipc-command "nn::hid::IHidServer" 507 "EnablePalmaStep"
  :args ((enabled b8) (handle "nn::hid::PalmaConnectionHandle"))
  (let ((slot (hid-palma-slot handle)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot hid-entries) (setf (aref *hid-palma-step* slot) (if (= enabled 0) 0 1))))
  (hid-palma-complete handle 3))

(defipc-command "nn::hid::IHidServer" 508 "ResetPalmaStep"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  (hid-palma-complete handle 4))

(defipc-command "nn::hid::IHidServer" 509 "ReadPalmaApplicationSection"
  :args ((handle "nn::hid::PalmaConnectionHandle") (offset u64) (size u64))
  (hid-palma-complete handle 5))

(defipc-command "nn::hid::IHidServer" 510 "WritePalmaApplicationSection"
  :args ((handle "nn::hid::PalmaConnectionHandle") (offset u64) (size u64))
  :buffers ((data #x19 (bytes #x100)))
  (hid-palma-complete handle 6))

(defipc-command "nn::hid::IHidServer" 511 "ReadPalmaUniqueCode"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  (hid-palma-complete handle 7))

(defipc-command "nn::hid::IHidServer" 512 "SetPalmaUniqueCodeInvalid"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  (hid-palma-complete handle 8))

(defipc-command "nn::hid::IHidServer" 513 "WritePalmaActivityEntry"
  :args ((handle "nn::hid::PalmaConnectionHandle") (unknown u64) (rgb-led-pattern-index u64)
         (wave-set "nn::hid::PalmaWaveSet") (wave-index u64))
  (hid-palma-complete handle 9))

(defipc-command "nn::hid::IHidServer" 514 "WritePalmaRgbLedPatternEntry"
  :args ((handle "nn::hid::PalmaConnectionHandle") (unknown u64))
  :buffers ((pattern #x5))
  (hid-palma-complete handle 10))

(defipc-command "nn::hid::IHidServer" 515 "WritePalmaWaveEntry"
  :args ((handle "nn::hid::PalmaConnectionHandle") (wave-set "nn::hid::PalmaWaveSet") (unknown u64) (tmem-size u64)
         (size u64))
  :handles ((tmem copy))
  (hid-palma-complete handle 11))

(defipc-command "nn::hid::IHidServer" 516 "SetPalmaDataBaseIdentificationVersion"
  :args ((version i32) (handle "nn::hid::PalmaConnectionHandle"))
  (let ((slot (hid-palma-slot handle)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot hid-entries) (setf (aref *hid-palma-db-ver* slot) version)))
  (hid-palma-complete handle 13))

(defipc-command "nn::hid::IHidServer" 517 "GetPalmaDataBaseIdentificationVersion"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  (hid-palma-complete handle 12))

(defipc-command "nn::hid::IHidServer" 518 "SuspendPalmaFeature"
  :args ((features "nn::hid::PalmaFeature") (handle "nn::hid::PalmaConnectionHandle"))
  (hid-palma-complete handle 14))

(defipc-command "nn::hid::IHidServer" 519 "GetPalmaOperationResult"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  (if (>= (hid-palma-slot handle) hid-entries) rc-hid-invalid-npad-id rc-ok))

(defipc-command "nn::hid::IHidServer" 520 "ReadPalmaPlayLog"
  :args ((unknown u16) (handle "nn::hid::PalmaConnectionHandle"))
  (hid-palma-complete handle 15))

(defipc-command "nn::hid::IHidServer" 521 "ResetPalmaPlayLog"
  :args ((unknown u16) (handle "nn::hid::PalmaConnectionHandle"))
  (hid-palma-complete handle 16))

(defipc-command "nn::hid::IHidServer" 522 "SetIsPalmaAllConnectable"
  :args ((all-connectable b8) (aruid aruid))
  (setq *hid-palma-all-conn* (if (= all-connectable 0) 0 1)) rc-ok)

(defipc-command "nn::hid::IHidServer" 523 "SetIsPalmaPairedConnectable"
  :args ((paired-connectable b8) (aruid aruid))
  (setq *hid-palma-paired-conn* (if (= paired-connectable 0) 0 1)) rc-ok)

(defipc-command "nn::hid::IHidServer" 524 "PairPalma"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  (if (>= (hid-palma-slot handle) hid-entries) rc-hid-invalid-npad-id rc-ok))

(defipc-command "nn::hid::IHidServer" 525 "SetPalmaBoostMode"
  :args ((boost b8))
  (setq *hid-palma-boost* (if (= boost 0) 0 1)) rc-ok)

(defipc-command "nn::hid::IHidServer" 526 "CancelWritePalmaWaveEntry"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  (if (>= (hid-palma-slot handle) hid-entries) rc-hid-invalid-npad-id rc-ok))

(defipc-command "nn::hid::IHidServer" 527 "EnablePalmaBoostMode"
  :args ((boost b8) (aruid aruid))
  (setq *hid-palma-boost* (if (= boost 0) 0 1)) rc-ok)

(defipc-command "nn::hid::IHidServer" 528 "GetPalmaBluetoothAddress"
  :args ((handle "nn::hid::PalmaConnectionHandle"))
  :outs ((address "nn::hid::BtdrvAddress"))
  (if (>= (hid-palma-slot handle) hid-entries)
      rc-hid-invalid-npad-id
      (progn (out-put address 6 0) rc-ok)))

(defipc-command "nn::hid::IHidServer" 529 "SetDisallowedPalmaConnection"
  :args ((aruid aruid))
  :buffers ((addresses #x9 (bytes 6)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 1000 "SetNpadCommunicationMode"
  :args ((aruid aruid) (mode "nn::hid::NpadCommunicationMode"))
  (setq *hid-comm-mode* mode) rc-ok)

(defipc-command "nn::hid::IHidServer" 1001 "GetNpadCommunicationMode"
  :outs ((mode "nn::hid::NpadCommunicationMode"))
  (setq mode *hid-comm-mode*) rc-ok)

(defipc-command "nn::hid::IHidServer" 1002 "SetTouchScreenConfiguration"
  :args ((config "nn::hid::TouchScreenConfigurationForNx") (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 1003 "IsFirmwareUpdateNeededForNotification"
  :args ((unknown i32) (aruid aruid))
  :outs ((needed b8))
  :stub t)

(defipc-command "nn::hid::IHidServer" 1004 "SetTouchScreenResolution"
  :args ((width i32) (height i32) (aruid aruid))
  :stub t)

;;; ---- Ounce mouse mode: Jcms & Nmouse ([SCARLETNX] hid.c) ----------------------------------------------

(defun hid-jcms-release ()
  (when (< *hid-jcms-tmem* tmem-max) (tmem-unref *hid-jcms-tmem*))
  (setq *hid-jcms-tmem* tmem-max *hid-jcms-addr* 0)
  nil)

(defun hid-nmouse-release ()
  (when (< *hid-nmouse-tmem* tmem-max) (tmem-unref *hid-nmouse-tmem*))
  (setq *hid-nmouse-tmem* tmem-max *hid-nmouse-addr* 0)
  nil)

(defun hid-mouse-memory (handle size need kind)
  "validate transfer memory HANDLE for NEED bytes, reference and zero it -> rc-ok (sets *HID-MOUSE-TMP*) or error;
   KIND 0 is Jcms, 1 is Nmouse"
  (declare (type (unsigned-byte 32) handle kind) (type (unsigned-byte 64) size need))
  (let ((m (handle-object handle handle-tmem)))
    (declare (type (unsigned-byte 32) m))
    (cond ((= m handle-none) rc-invalid-handle)
          ((or (< size need) (< (tmem-size m) need))
           (if (= kind 0)
               (ipc-say 1 "hid: Jcms's memory has " (udec (tmem-size m)) " bytes, " (udec need) " are written")
               (ipc-say 1 "hid: Nmouse's memory has " (udec (tmem-size m)) " bytes, " (udec need) " are written"))
           rc-hid-memory-too-small)
          (t
           (tmem-ref m)
           (let ((a (tmem-at m))
                 (tail (logand need 7)))
             (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) tail))
             (if (= kind 0)
                 (ipc-say 2 "hid: Jcms at " (hex a 16) ", " (udec size) " bytes")
                 (ipc-say 2 "hid: Nmouse at " (hex a 16) ", " (udec size) " bytes"))
             (dotimes (i (ash need -3)) (ww64 (+ a (* i 8)) 0))
             (dotimes (i tail) (ww8 (+ a (logand need (lognot 7)) i) 0))
             (setq *hid-mouse-tmp* m)
             rc-ok)))))

(defun hid-jcms-bit (handle)
  "bitmask bit for a Jcms handle (Npad at bits 0..7, sensor type at bits 8..15), or 0 past JCMS-INDEXES"
  (declare (type (unsigned-byte 32) handle))
  (let ((index (+ (ldb (byte 8 8) handle) (* 2 (ldb (byte 8 0) handle)))))
    (declare (type (unsigned-byte 32) index))
    (if (< index jcms-indexes) (ash 1 index) 0)))

(defun hid-nmouse-start (width height size tmem)
  "initialize Nmouse transfer memory TMEM with screen bounds WIDTH x HEIGHT -> result"
  (declare (type (signed-byte 32) width height) (type (unsigned-byte 64) size) (type (unsigned-byte 32) tmem))
  (hid-nmouse-release)
  (let ((r (hid-mouse-memory tmem size (+ nmouse-cursor 1) 1)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok)
      (setq *hid-nmouse-tmem* *hid-mouse-tmp*
            *hid-nmouse-addr* (tmem-at *hid-mouse-tmp*)
            *hid-mouse-width* width
            *hid-mouse-height* height
            *hid-mouse-x* (truncate width 2)
            *hid-mouse-y* (truncate height 2))
      (dotimes (i nmice)
        (let ((entry (+ *hid-nmouse-addr* (* i #x10)))
              (info (+ *hid-nmouse-addr* nmouse-info (* i nmouse-info-n)))
              (tp (aref *nmouse-type* i)))
          (declare (type (unsigned-byte 64) entry info) (type (unsigned-byte 32) tp))
          (ww64 entry (hid-nmouse-handle i))
          (ww8 (+ entry 8) 1)
          (ww32 info tp)
          (ww8 (+ info 4) 1)
          (ww32 (+ info 8) (aref *nmouse-npad* i))
          (ww8 (+ info #xC) (if (/= tp nmouse-merged) 1 0))
          (ww8 (+ info #x10) 1))))
    r))

(defipc-command "nn::hid::IHidServer" 3110 "InitializeJcms"
  :args ((aruid aruid) (size u64))
  :handles ((tmem copy))
  (hid-jcms-release)
  (let ((r (hid-mouse-memory tmem size (* jcms-indexes jcms-entry) 0)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok)
      (setq *hid-jcms-tmem* *hid-mouse-tmp*
            *hid-jcms-addr* (tmem-at *hid-mouse-tmp*)))
    r))

(defipc-command "nn::hid::IHidServer" 3111 "FinalizeJcms"
  :args ((aruid aruid))
  (hid-jcms-release)
  (setq *hid-jcms-on* 0)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3112 "StartJcms"
  :args ((handle u32) (aruid aruid))
  (setq *hid-jcms-on* (logior *hid-jcms-on* (hid-jcms-bit handle)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3113 "StopJcms"
  :args ((handle u32) (aruid aruid))
  (setq *hid-jcms-on* (logand *hid-jcms-on* (lognot (hid-jcms-bit handle))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3130 "InitializeNmouse"
  :args ((unknown u8) (width i32) (height i32) (aruid aruid) (size u64))
  :handles ((tmem copy))
  (hid-nmouse-start width height size tmem))

(defipc-command "nn::hid::IHidServer" 3131 "FinalizeNmouse"
  :args ((aruid aruid))
  (hid-nmouse-release)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3132 "SetNmousePointerRanges"
  :args ((width i32) (height i32) (aruid aruid))
  (setq *hid-mouse-width* width *hid-mouse-height* height)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3133 "GetNmousePointerRanges"
  :args ((aruid aruid))
  :outs ((width i32) (height i32))
  (setq width *hid-mouse-width* height *hid-mouse-height*)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3135 "EnableShowingCursor"
  :args ((enable b8) (aruid aruid))
  (when (/= *hid-nmouse-addr* 0)
    (ww8 (+ *hid-nmouse-addr* nmouse-cursor) (if (/= enable 0) 1 0)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3136 "SetNmouseButtonConfigJoyLeftJcms"
  :args ((aruid aruid) (config u64))
  :stub t)

(defipc-command "nn::hid::IHidServer" 3137 "SetNmouseButtonConfigJoyRightJcms"
  :args ((aruid aruid) (config u64))
  :stub t)

(defipc-command "nn::hid::IHidServer" 3138 "SetMergedNmouseSourceTypes"
  :args ((types u32) (aruid aruid))
  :stub t)

(defipc-command "nn::hid::IHidServer" 3139 "InitializeNmouse2"
  :args ((pointer-type u8) (width i32) (height i32) (unknown u32) (aruid aruid) (size u64))
  :handles ((tmem copy))
  (hid-nmouse-start width height size tmem))

(defipc-command "nn::hid::IHidServer" 3140 "SetNmousePointerPosition"
  :args ((x i32) (y i32) (aruid aruid) (handle u64))
  (setq *hid-mouse-x* x *hid-mouse-y* y)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3141 "EnableNmousePointer"
  :args ((enable b8) (aruid aruid) (handle u64))
  (when (/= *hid-nmouse-addr* 0)
    (let ((v (if (/= enable 0) 1 0)))
      (declare (type (unsigned-byte 8) v))
      (dotimes (i nmice)
        (when (= (hid-nmouse-handle i) handle)
          (ww8 (+ *hid-nmouse-addr* nmouse-info (* i nmouse-info-n) #x10) v)))))
  rc-ok)

;; hid keeps it for the mouse library's calls that depend on it; nothing the kit answers does
(defipc-command "nn::hid::IHidServer" 3150 "SetMouseLibraryVersion"
  :args ((version u64) (aruid aruid))
  (ipc-say 2 "hid: the mouse library at version " (udec version) " (aruid " (udec aruid) ")")
  rc-ok)

(defipc-command "nn::hid::IAppletResource" 0 "GetSharedMemoryHandle"
  :out-handles ((shared-memory copy))
  (hid-shm-handle shared-memory *hid-shm*))

;;; the commands with no body here

(defipc-command "nn::hid::IActiveVibrationDeviceList" 0 "ActivateVibrationDevice"
  :args ((handle "nn::hid::VibrationDeviceHandle"))
  :stub t)
