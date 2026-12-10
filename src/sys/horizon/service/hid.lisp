;;;; hid.lisp - hid: the shared memory's input rings, one controller from the host's pad, the npads' styles and ids.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/hid.c ([SCARLETNX]), which
;;;; is ported from Eden (src/hid_core/, its resources/npad/npad.cpp,
;;;; resources/ring_lifo.h, hid_result.h; src/core/hle/service/hid/hid_server.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2021, 2023 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are hid.swipc's (a copy of ScarletNX's, here;
;;;; src/sys/horizon/ipc/gen/ifaces.lisp); the layout is hidlay.lisp's.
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
;;;; Not ported: hid:sys, Joy-Con splits and merges (one generic pad has no
;;;; halves), an Ounce's mouse modes (Jcms, Nmouse). Their commands answer
;;;; with success and zeros, counted and said once (*IPC-TODO*).
;;;;
;;;; Results: Switchbrew "Error codes", module 202.

(in-package :sys.horizon.service)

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

(declaim (type (unsigned-byte 32) *hid-shm* *hid-xpad-shm* *hid-six-shm* *hid-joysix-shm* *hid-styles-ok* *hid-ids*
               *hid-tail* *hid-entry*)
         (type (unsigned-byte 64) *hid-samp* *hid-last* *hid-samples* *hid-hold* *hid-handheld-mode* *hid-comm-mode*)
         (type (unsigned-byte 8) *hid-sampled* *hid-palma-boost* *hid-palma-all-conn* *hid-palma-paired-conn*)
         (type (simple-array (unsigned-byte 32) (10)) *hid-style* *hid-style-ev* *hid-palma-ev* *hid-palma-op*)
         (type (simple-array (unsigned-byte 8) (10)) *hid-palma-step*)
         (type (simple-array (signed-byte 32) (10)) *hid-palma-db-ver*)
         (type (simple-array (unsigned-byte 32) (8)) *hid-vibration*))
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
        *hid-palma-boost* 0 *hid-palma-all-conn* 0 *hid-palma-paired-conn* 0)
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

(defservice hidsrv "nn::hid::IHidServer"
  (create-applet-resource
   (let ((o (obj-new (iface-of "nn::hid::IAppletResource") (aref *obj-name* self))))
     (declare (type (unsigned-byte 32) o))
     (if (= o obj-max) rc-out-of-handles (progn (setq resource (+ o 1)) rc-ok))))
  (acquire-xpad-id-event-handle (setq event (event-give 0)) (if (= event 0) rc-out-of-handles rc-ok))
  ;; the basic Xpads a program enumerates: 0 to 3, as Eden answers since 10.0.0
  (get-xpad-ids
   (dotimes (i 4) (when (<= (* (+ i 1) 4) ids-size) (ww32 (+ ids (* 4 i)) i)))
   (setq count 4)
   rc-ok)
  (get-joy-xpad-lifo-handle (hid-shm-handle lifo *hid-xpad-shm*))
  (get-six-axis-sensor-lifo-handle (hid-shm-handle lifo *hid-six-shm*))
  (get-joy-six-axis-sensor-lifo-handle (hid-shm-handle lifo *hid-joysix-shm*))
  (is-six-axis-sensor-fusion-enabled (setq enabled 1) rc-ok)
  (is-six-axis-sensor-at-rest (setq at-rest 1) rc-ok)
  (set-supported-npad-style-set (setq *hid-styles-ok* (logand style-set style-all)) (hid-layout) rc-ok)
  (get-supported-npad-style-set (setq style-set *hid-styles-ok*) rc-ok)
  (set-supported-npad-id-type
   (let ((mask 0))
     (declare (type (unsigned-byte 32) mask))
     (dotimes (i (floor ids-size 4))
       (let ((e (hid-entry (wr32 (+ ids (* 4 i))))))
         (declare (type (unsigned-byte 32) e))
         (when (< e hid-entries) (setq mask (logior mask (ash 1 e))))))
     (setq *hid-ids* mask))
   (hid-layout)
   rc-ok)
  (acquire-npad-style-set-update-event-handle
   (let ((e (hid-entry id)))
     (declare (type (unsigned-byte 32) e))
     (if (>= e hid-entries)
         rc-hid-invalid-npad-id
         (progn (setq event (event-new-handle (aref *hid-style-ev* e))) (if (= event 0) rc-out-of-handles rc-ok)))))
  ;; the player lights: one more from the left for No1 to No4, then the console's patterns for No5 to No8
  (get-player-led-pattern
   (setq pattern (case id (0 1) (1 3) (2 7) (3 #xF) (4 9) (5 5) (6 #xD) (7 6) (t 0)))
   rc-ok)
  (set-npad-joy-hold-type (setq *hid-hold* hold-type) (hid-layout) (hid-write-condition) rc-ok)
  (get-npad-joy-hold-type (setq hold-type *hid-hold*) rc-ok)
  ;; one generic pad: no Joy-Con to split or merge, the layout as it was
  (set-npad-joy-assignment-mode-single-by-default (hid-layout) rc-ok)
  (set-npad-joy-assignment-mode-single (hid-layout) rc-ok)
  (set-npad-joy-assignment-mode-single-with-destination
   (hid-layout)
   (setq is-reassigned 0 new-id id)
   rc-ok)
  (set-npad-joy-assignment-mode-dual (hid-layout) rc-ok)
  (merge-single-joy-as-dual-joy
   (if (or (>= (hid-entry id1) hid-entries) (>= (hid-entry id2) hid-entries))
       rc-hid-invalid-npad-id
       (progn (hid-layout) rc-ok)))
  (set-npad-handheld-activation-mode (setq *hid-handheld-mode* mode) rc-ok)
  (get-npad-handheld-activation-mode (setq mode *hid-handheld-mode*) rc-ok)
  ;; a linear resonant actuator on each side
  (get-vibration-device-info
   (out-put info 4 1)
   (out-put (+ info 4) 4 (+ 1 (ldb (byte 1 16) handle)))
   rc-ok)
  (send-vibration-value (hid-vibrate handle value) rc-ok)
  (get-actual-vibration-value
   (let ((m (hid-motor-index handle)))
     (declare (type (unsigned-byte 32) m))
     (dotimes (i 4)
       (out-put (+ value (* 4 i)) 4
                (cond ((< m 2) (aref *hid-vibration* (+ (* 4 m) i)))
                      ((= i 1) #x43200000) ((= i 3) #x43A00000) (t 0)))))
   rc-ok)
  (create-active-vibration-device-list
   (let ((o (obj-new (iface-of "nn::hid::IActiveVibrationDeviceList") (aref *obj-name* self))))
     (declare (type (unsigned-byte 32) o))
     (if (= o obj-max) rc-out-of-handles (progn (setq list (+ o 1)) rc-ok))))
  (is-vibration-permitted (setq permitted 1) rc-ok)
  (send-vibration-values
   (dotimes (i (min (floor handles-size 4) (floor values-size 16)))
     (hid-vibrate (wr32 (+ handles (* 4 i))) (+ values (* 16 i))))
   rc-ok)
  (send-vibration-values-with-mode
   (dotimes (i (min (floor handles-size 4) (floor values-size 16)))
     (hid-vibrate (wr32 (+ handles (* 4 i))) (+ values (* 16 i))))
   rc-ok)
  (is-vibration-device-mounted (setq mounted (if (< (hid-motor-index handle) 2) 1 0)) rc-ok)
  ;; Palma (no hardware accessory attached; operations complete cleanly with zeroed data)
  (get-palma-connection-handle
   (let ((e (hid-entry id)))
     (declare (type (unsigned-byte 32) e))
     (if (>= e hid-entries)
         rc-hid-invalid-npad-id
         (progn (setq handle (+ e 1)) rc-ok))))
  (initialize-palma (if (>= (hid-palma-slot handle) hid-entries) rc-hid-invalid-npad-id rc-ok))
  (acquire-palma-operation-complete-event
   (let ((slot (hid-palma-slot handle)))
     (declare (type (unsigned-byte 32) slot))
     (if (>= slot hid-entries)
         rc-hid-invalid-npad-id
         (let ((ev (hid-palma-ensure-event slot)))
           (declare (type (unsigned-byte 32) ev))
           (if (= ev event-max)
               rc-out-of-handles
               (progn (setq event (event-new-handle ev)) (if (= event 0) rc-out-of-handles rc-ok)))))))
  (get-palma-operation-info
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
  (play-palma-activity (hid-palma-complete handle 0))
  (set-palma-fr-mode-type (hid-palma-complete handle 1))
  (read-palma-step (hid-palma-complete handle 2))
  (enable-palma-step
   (let ((slot (hid-palma-slot handle)))
     (declare (type (unsigned-byte 32) slot))
     (when (< slot hid-entries) (setf (aref *hid-palma-step* slot) (if (= enabled 0) 0 1))))
   (hid-palma-complete handle 3))
  (reset-palma-step (hid-palma-complete handle 4))
  (read-palma-application-section (hid-palma-complete handle 5))
  (write-palma-application-section (hid-palma-complete handle 6))
  (read-palma-unique-code (hid-palma-complete handle 7))
  (set-palma-unique-code-invalid (hid-palma-complete handle 8))
  (write-palma-activity-entry (hid-palma-complete handle 9))
  (write-palma-rgb-led-pattern-entry (hid-palma-complete handle 10))
  (write-palma-wave-entry (hid-palma-complete handle 11))
  (set-palma-data-base-identification-version
   (let ((slot (hid-palma-slot handle)))
     (declare (type (unsigned-byte 32) slot))
     (when (< slot hid-entries) (setf (aref *hid-palma-db-ver* slot) version)))
   (hid-palma-complete handle 13))
  (get-palma-data-base-identification-version (hid-palma-complete handle 12))
  (suspend-palma-feature (hid-palma-complete handle 14))
  (get-palma-operation-result (if (>= (hid-palma-slot handle) hid-entries) rc-hid-invalid-npad-id rc-ok))
  (read-palma-play-log (hid-palma-complete handle 15))
  (reset-palma-play-log (hid-palma-complete handle 16))
  (set-is-palma-all-connectable (setq *hid-palma-all-conn* (if (= all-connectable 0) 0 1)) rc-ok)
  (set-is-palma-paired-connectable (setq *hid-palma-paired-conn* (if (= paired-connectable 0) 0 1)) rc-ok)
  (pair-palma (if (>= (hid-palma-slot handle) hid-entries) rc-hid-invalid-npad-id rc-ok))
  (set-palma-boost-mode (setq *hid-palma-boost* (if (= boost 0) 0 1)) rc-ok)
  (cancel-write-palma-wave-entry (if (>= (hid-palma-slot handle) hid-entries) rc-hid-invalid-npad-id rc-ok))
  (enable-palma-boost-mode (setq *hid-palma-boost* (if (= boost 0) 0 1)) rc-ok)
  (get-palma-bluetooth-address
   (if (>= (hid-palma-slot handle) hid-entries)
       rc-hid-invalid-npad-id
       (progn (out-put address 6 0) rc-ok)))
  (set-disallowed-palma-connection rc-ok)
  (set-npad-communication-mode (setq *hid-comm-mode* mode) rc-ok)
  (get-npad-communication-mode (setq mode *hid-comm-mode*) rc-ok))

(defservice hidres "nn::hid::IAppletResource"
  (get-shared-memory-handle (hid-shm-handle shared-memory *hid-shm*)))
