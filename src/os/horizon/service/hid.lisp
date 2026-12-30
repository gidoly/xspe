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
;;;; ScarletNX's hid.swipc first declared them (src/os/horizon/ipc/ifaces.lisp); the layout is hidlay.lisp's.
;;;;
;;;;   * The shared memory (0x40000 bytes, the program maps it read-only),
;;;;     made at the reset and sampled twice then, as the console's has
;;;;     been since its boot; then at each HID-TICK once a 60th of a second
;;;;     of the virtual clock has passed (the kernel's run calls it between
;;;;     its slices, src/os/horizon/kernel/boot.lisp).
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
;;;; Not ported: hid:sys command bodies (IHidSystemServer answers via stub_ok
;;;; and :unserved declarations, matching ScarletNX). Ported: 8-player
;;;; controller sources, Joy-Con split/merge and Switch 2 native/mouse
;;;; extensions, six-axis sensor LIFOs and at-rest checks (hid_motion.c),
;;;; touch screen LIFO sampling (hid_touch.c), and 8x2 motor vibration
;;;; tracking with peak hold.
;;;;
;;;; Results: Switchbrew "Error codes", module 202.

(in-package :os.horizon.service)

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

(defconstant hid-pads 8)
(defconstant hid-entries +npad-entries+)             ; No1 to No8, Handheld, Other (params.lisp)
(defconstant hid-period 16667)                       ; a 60th of a second, microseconds
(defconstant hid-stick-press #x4000)
(defconstant hid-body-color #xFF323232)
(defconstant hid-button-color #xFFE6E6E6)
;; Joy-Con split/merge, styles and six-axis offsets ([SCARLETNX] hid.c, hid_motion.c, hid_touch.c)
(defconstant hid-pad-full-key 0)
(defconstant hid-pad-joy-dual 1)
(defconstant hid-pad-joy-left 2)
(defconstant hid-pad-joy-right 3)
(defconstant hid-src-none 0)
(defconstant hid-src-pad 1)
(defconstant hid-src-left-half 2)
(defconstant hid-src-right-half 3)
(defconstant hid-src-merged 4)
(defconstant hid-src-handheld 5)
(defconstant hid-buttons-left #x30FF950)
(defconstant hid-buttons-right #xCF006AF)
(defconstant ho-six-axis-delta 0)
(defconstant ho-six-axis-sampling 8)
(defconstant ho-six-axis-gyro #x1C)
(defconstant ho-six-axis-angle #x28)
(defconstant hid-touches 16)
(defconstant hid-touch-started 1)
(defconstant hid-touch-ended 2)
(defconstant hid-touch-diameter 90)
(defconstant hid-pi 3.1415927f0)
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
               *hid-tail* *hid-entry* *hid-jcms-tmem* *hid-nmouse-tmem* *hid-jcms-on* *hid-mouse-tmp*
               *hid-touch-pressed* *hid-touch-start* *hid-touch-end* *hid-mouse-buttons* *hid-dev-p* *hid-dev-m*)
         (type (unsigned-byte 64) *hid-samp* *hid-last* *hid-base* *hid-seq* *hid-samples* *hid-hold* *hid-handheld-mode* *hid-comm-mode*
               *hid-header-hold* *hid-jcms-addr* *hid-nmouse-addr* *hid-motion-last*)
         (type (signed-byte 32) *hid-mouse-width* *hid-mouse-height* *hid-mouse-x* *hid-mouse-y*)
         (type (unsigned-byte 8) *hid-sampled* *hid-palma-boost* *hid-palma-all-conn* *hid-palma-paired-conn*
               *hid-detached*)
         (type (simple-array (unsigned-byte 32) (10)) *hid-style* *hid-style-ev* *hid-palma-ev* *hid-palma-op*)
         (type (simple-array (unsigned-byte 8) (10)) *hid-palma-step* *hid-src-kind* *hid-src-p* *hid-src-q*)
         (type (simple-array (signed-byte 32) (10)) *hid-palma-db-ver*)
         (type (simple-array (unsigned-byte 64) (8)) *hid-pad-in*)
         (type (simple-array (signed-byte 32) (8)) *hid-pad-lx* *hid-pad-ly* *hid-pad-rx* *hid-pad-ry*)
         (type (simple-array (unsigned-byte 8) (8)) *hid-pad-kind* *hid-pad-native* *hid-keep-right*
               *hid-pad-mouse-real* *hid-pad-mouse-surface*)
         (type (simple-array (unsigned-byte 32) (8)) *hid-split* *hid-merged*)
         (type (simple-array (unsigned-byte 64) (1)) *hid-pad-bt*)
         (type (simple-array (unsigned-byte 64) (8)) *hid-pad-buttons*)
         (type (simple-array (unsigned-byte 32) (64)) *hid-vibration*)
         (type (simple-array (unsigned-byte 32) (16)) *hid-rumble-peak* *hid-touch-x* *hid-touch-y*)
         (type (simple-array single-float (64)) *hid-quat*)
         (type (simple-array single-float (48)) *hid-angle* *hid-motion-acc* *hid-motion-gyro*)
         (type (simple-array (unsigned-byte 8) (16)) *hid-motion-was-valid* *hid-motion-valid*)
         (type (simple-array single-float (32)) *hid-pad-mouse*)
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
(defparameter *hid-base* 0)                        ; anchor virtual us for exact rational 60 Hz sampling
(defparameter *hid-seq* 0)                         ; sample tick count since *hid-base*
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
;; 8 players x 2 motors x 4 f32 words ([SCARLETNX] hid.h)
(defparameter *hid-vibration* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-rumble-peak* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-pad-in* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *hid-pad-buttons* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *hid-pad-lx* (make-array 8 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *hid-pad-ly* (make-array 8 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *hid-pad-rx* (make-array 8 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *hid-pad-ry* (make-array 8 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *hid-pad-kind* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-pad-native* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-split* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-keep-right* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-merged* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-src-kind* (make-array 10 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-src-p* (make-array 10 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-src-q* (make-array 10 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-header-hold* 0)
(defparameter *hid-detached* 0)
(defparameter *hid-dev-p* 0)
(defparameter *hid-dev-m* 0)
(defparameter *hid-quat* (make-array 64 :element-type 'single-float :initial-element 0.0f0))
(defparameter *hid-angle* (make-array 48 :element-type 'single-float :initial-element 0.0f0))
(defparameter *hid-motion-was-valid* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-motion-valid* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-motion-acc* (make-array 48 :element-type 'single-float :initial-element 0.0f0))
(defparameter *hid-motion-gyro* (make-array 48 :element-type 'single-float :initial-element 0.0f0))
(defparameter *hid-motion-last* 0)
(defparameter *hid-touch-pressed* 0)
(defparameter *hid-touch-start* 0)
(defparameter *hid-touch-end* 0)
(defparameter *hid-touch-x* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-touch-y* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-pad-mouse* (make-array 32 :element-type 'single-float :initial-element 0.0f0))
(defparameter *hid-pad-mouse-real* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-pad-mouse-surface* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hid-mouse-buttons* 0)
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

;; UNVERIFIED Wave 12 HID activation, six-axis, vibration, and touch state
(declaim (type (unsigned-byte 32) *hid-active-mask* *hid-kbd-lock-events* *hid-home-prot-mask*
               *hid-capture-style* *hid-six-active* *hid-six-running* *hid-six-fusion*
               *hid-seven-strength* *hid-touch-cfg* *hid-nmouse-src-types*)
         (type (signed-byte 32) *hid-npad-rev* *hid-touch-res-w* *hid-touch-res-h*)
         (type (unsigned-byte 64) *hid-capture-buttons* *hid-gc-erm-cmd* *hid-nmouse-btn-l* *hid-nmouse-btn-r*)
         (type (unsigned-byte 8) *hid-lr-assign* *hid-center-clamp* *hid-vib-permitted* *hid-vib-perm-sess*)
         (type (simple-array (unsigned-byte 32) (20)) *hid-six-fusion-p0* *hid-six-fusion-p1*
               *hid-six-accel-p0* *hid-six-accel-p1* *hid-six-play-mode* *hid-six-drift-mode*))
(defparameter *hid-active-mask* 0)
(defparameter *hid-kbd-lock-events* 0)
(defparameter *hid-npad-rev* 0)
(defparameter *hid-lr-assign* 0)
(defparameter *hid-home-prot-mask* 0)
(defparameter *hid-center-clamp* 0)
(defparameter *hid-capture-style* 0)
(defparameter *hid-capture-buttons* 0)
(defparameter *hid-vib-permitted* 1)
(defparameter *hid-vib-perm-sess* 0)
(defparameter *hid-gc-erm-cmd* 0)
(defparameter *hid-six-active* 0)
(defparameter *hid-six-running* 0)
(defparameter *hid-six-fusion* #xFFFFFFFF)
(defparameter *hid-seven-strength* #x3F000000)
(defparameter *hid-touch-res-w* 1280)
(defparameter *hid-touch-res-h* 720)
(defparameter *hid-touch-cfg* 0)
(defparameter *hid-nmouse-btn-l* 0)
(defparameter *hid-nmouse-btn-r* 0)
(defparameter *hid-nmouse-src-types* 0)
(defparameter *hid-six-fusion-p0* (make-array 20 :element-type '(unsigned-byte 32) :initial-element #x3CF5C28F))
(defparameter *hid-six-fusion-p1* (make-array 20 :element-type '(unsigned-byte 32) :initial-element #x3ECCCCCD))
(defparameter *hid-six-accel-p0* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-six-accel-p1* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-six-play-mode* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hid-six-drift-mode* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))

(defun hid-six-slot (handle)
  "slot 0..19 for a SixAxisSensorHandle, or 20 for an invalid handle"
  (declare (type (unsigned-byte 32) handle))
  (let ((e (hid-entry (ldb (byte 8 8) handle))))
    (declare (type (unsigned-byte 32) e))
    (if (>= e hid-entries) 20 (+ (* e 2) (ldb (byte 1 16) handle)))))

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

(defun hid-pad-connected-p (p)
  (declare (type (unsigned-byte 32) p))
  (and (< p hid-pads) (logbitp 32 (aref *hid-pad-in* p))))

(defun hid-single-p (p)
  (declare (type (unsigned-byte 32) p))
  (let ((k (aref *hid-pad-kind* p)))
    (declare (type (unsigned-byte 8) k))
    (or (= k hid-pad-joy-left) (= k hid-pad-joy-right))))

(defun hid-partner (p)
  (declare (type (unsigned-byte 32) p))
  (let ((m (aref *hid-merged* p)))
    (declare (type (unsigned-byte 32) m))
    (if (= m 0) hid-pads (- m 1))))

(defun hid-merged-into (p)
  (declare (type (unsigned-byte 32) p))
  (dotimes (q hid-pads hid-pads)
    (when (= (aref *hid-merged* q) (+ p 1)) (return q))))

(defun hid-attached-p ()
  (and (= *am-docked* 0) (= *hid-detached* 0)))

(defun hid-take-input ()
  "refresh all 8 controller slots from HOST-HID-SAMPLE, resetting split/merge/motion on pad changes"
  (dotimes (p hid-pads)
    (let* ((raw (host-hid-sample p))
           (was-conn (logbitp 32 (aref *hid-pad-in* p)))
           (now-conn (logbitp 32 raw)))
      (declare (type (unsigned-byte 64) raw))
      (when (not (eq was-conn now-conn))
        (setf (aref *hid-split* p) 0
              (aref *hid-merged* p) 0)
        (let ((q (hid-merged-into p)))
          (declare (type (unsigned-byte 32) q))
          (when (< q hid-pads) (setf (aref *hid-merged* q) 0)))
        (dotimes (s 2)
          (let ((si (+ (* p 2) s)))
            (declare (type (unsigned-byte 32) si))
            (setf (aref *hid-motion-was-valid* si) 0)
            (dotimes (k 4) (setf (aref *hid-quat* (+ (* si 4) k)) (if (= k 0) 1.0f0 0.0f0)))
            (dotimes (k 3) (setf (aref *hid-angle* (+ (* si 3) k)) 0.0f0)))))
      (setf (aref *hid-pad-in* p) raw
            (aref *hid-pad-buttons* p) (if now-conn (hid-pad-buttons nx-pad raw p) 0)
            (aref *hid-pad-lx* p) (if now-conn (hid-axis (hid-pad-axis nx-pad lx p raw)) 0)
            (aref *hid-pad-ly* p) (if now-conn (- (hid-axis (hid-pad-axis nx-pad ly p raw))) 0)
            (aref *hid-pad-rx* p) (if now-conn (hid-axis (hid-pad-axis nx-pad rx p raw)) 0)
            (aref *hid-pad-ry* p) (if now-conn (- (hid-axis (hid-pad-axis nx-pad ry p raw))) 0))))
  (setq *hid-in* (aref *hid-pad-in* 0))
  nil)

(defun hid-validate ()
  "drop splits and merges whose controllers or Npads no longer hold ([SCARLETNX] hid.c)"
  (dotimes (p hid-pads)
    (let ((sp (aref *hid-split* p)))
      (declare (type (unsigned-byte 32) sp))
      (when (/= sp 0)
        (let ((d (- sp 1)))
          (declare (type (unsigned-byte 32) d))
          (when (or (not (hid-pad-connected-p p))
                    (/= (aref *hid-pad-kind* p) hid-pad-joy-dual)
                    (hid-pad-connected-p d)
                    (not (logbitp d *hid-ids*))
                    (not (logbitp p *hid-ids*)))
            (setf (aref *hid-split* p) 0)))))
    (let ((q (hid-partner p)))
      (declare (type (unsigned-byte 32) q))
      (when (< q hid-pads)
        (when (or (not (hid-pad-connected-p p)) (not (hid-pad-connected-p q))
                  (not (hid-single-p p)) (not (hid-single-p q))
                  (= (aref *hid-pad-kind* p) (aref *hid-pad-kind* q)))
          (setf (aref *hid-merged* p) 0)))))
  nil)

(defun hid-sources ()
  "compute active source kind/players for all 10 Npad entries ([SCARLETNX] hid.c)"
  (dotimes (e hid-entries)
    (setf (aref *hid-src-kind* e) hid-src-none (aref *hid-src-p* e) 0 (aref *hid-src-q* e) 0))
  (dotimes (p hid-pads)
    (when (and (hid-pad-connected-p p) (= (hid-merged-into p) hid-pads))
      (let ((q (hid-partner p))
            (sp (aref *hid-split* p)))
        (declare (type (unsigned-byte 32) q sp))
        (cond ((< q hid-pads)
               (let ((p-left (= (aref *hid-pad-kind* p) hid-pad-joy-left)))
                 (setf (aref *hid-src-kind* p) hid-src-merged
                       (aref *hid-src-p* p) (if p-left p q)
                       (aref *hid-src-q* p) (if p-left q p))))
              ((/= sp 0)
               (let ((d (- sp 1))
                     (kr (/= (aref *hid-keep-right* p) 0)))
                 (declare (type (unsigned-byte 32) d))
                 (setf (aref *hid-src-kind* p) (if kr hid-src-right-half hid-src-left-half)
                       (aref *hid-src-p* p) p
                       (aref *hid-src-kind* d) (if kr hid-src-left-half hid-src-right-half)
                       (aref *hid-src-p* d) p)))
              (t (setf (aref *hid-src-kind* p) hid-src-pad (aref *hid-src-p* p) p))))))
  (when (and (hid-attached-p) (hid-pad-connected-p 0))
    (setf (aref *hid-src-kind* 8) hid-src-handheld (aref *hid-src-p* 8) 0))
  nil)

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

(defun hid-native-style (kind ok)
  "a console controller's own style from OK (0 when unsupported; [SCARLETNX] hid.c)"
  (declare (type (unsigned-byte 32) kind ok))
  (cond ((= kind hid-pad-full-key) (logand ok style-full-key))
        ((= kind hid-pad-joy-dual)
         (if (/= (logand ok style-joy-dual) 0) style-joy-dual (logand ok style-joy-dual2)))
        ((= kind hid-pad-joy-left)
         (if (/= (logand ok style-joy-left) 0) style-joy-left (logand ok style-joy-left2)))
        ((= kind hid-pad-joy-right) (logand ok style-joy-right))
        (t 0)))

(defun hid-prefer-style (kind ok)
  "nearest supported style for generic pad of KIND ([SCARLETNX] hid.c)"
  (declare (type (unsigned-byte 32) kind ok))
  (cond ((= kind hid-pad-full-key)
         (cond ((/= (logand ok style-full-key) 0) style-full-key)
               ((/= (logand ok style-joy-dual) 0) style-joy-dual)
               (t (logand ok style-joy-dual2))))
        ((= kind hid-pad-joy-dual)
         (cond ((/= (logand ok style-joy-dual) 0) style-joy-dual)
               ((/= (logand ok style-full-key) 0) style-full-key)
               (t (logand ok style-joy-dual2))))
        ((= kind hid-pad-joy-left)
         (cond ((/= (logand ok style-joy-left) 0) style-joy-left)
               ((/= (logand ok style-full-key) 0) style-full-key)
               ((/= (logand ok style-joy-dual) 0) style-joy-dual)
               (t (logand ok style-joy-dual2))))
        ((= kind hid-pad-joy-right)
         (cond ((/= (logand ok style-joy-right) 0) style-joy-right)
               ((/= (logand ok style-full-key) 0) style-full-key)
               ((/= (logand ok style-joy-dual) 0) style-joy-dual)
               (t (logand ok style-joy-dual2))))
        (t (logand ok style-joy-dual2))))

(defun hid-style-of (e)
  "the active style for entry E from HID-SOURCES ([SCARLETNX] hid.c)"
  (declare (type (unsigned-byte 32) e))
  (let ((ok *hid-styles-ok*)
        (sk (aref *hid-src-kind* e))
        (sp (aref *hid-src-p* e)))
    (declare (type (unsigned-byte 32) ok) (type (unsigned-byte 8) sk sp))
    (if (not (logbitp e *hid-ids*))
        0
        (cond ((= sk hid-src-pad)
               (if (/= (aref *hid-pad-native* sp) 0)
                   (hid-native-style (aref *hid-pad-kind* sp) ok)
                   (hid-prefer-style (aref *hid-pad-kind* sp) ok)))
              ((= sk hid-src-left-half)
               (if (/= (logand ok style-joy-left) 0) style-joy-left (logand ok style-joy-left2)))
              ((= sk hid-src-right-half) (logand ok style-joy-right))
              ((= sk hid-src-merged)
               (if (/= (logand ok style-joy-dual) 0) style-joy-dual (logand ok style-joy-dual2)))
              ((= sk hid-src-handheld) (logand ok style-handheld))
              (t 0)))))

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
  (let* ((n (hid-npad e))
         (s (hid-classic-style style))
         (vertical (/= *hid-hold* 1))
         (joy-mode (if (/= (logand s (logior style-joy-left style-joy-right)) 0) 1 0))
         (device (cond ((= s style-full-key) 1)
                       ((= s style-handheld) #xC)
                       ((= s style-joy-dual) #x30)
                       ((= s style-joy-left) #x10)
                       ((= s style-joy-right) #x20)
                       (t 0)))
         (props (cond ((= s style-full-key) #x6800)
                      ((or (= s style-handheld) (= s style-joy-dual)) #xE800)
                      ((= s style-joy-left) (logior (if vertical #x800 #x1000) #x4000))
                      ((= s style-joy-right) (logior (if vertical #x800 #x1000) #x2000))
                      (t 0)))
         (footer (cond ((= s style-full-key) 12)
                       ((= s style-handheld) 4)
                       ((= s style-joy-dual) 5)
                       ((= s style-joy-left) (if vertical 9 8))
                       ((= s style-joy-right) (if vertical 11 10))
                       (t 0))))
    (declare (type (unsigned-byte 64) n) (type (unsigned-byte 32) s joy-mode device props footer))
    (ww32 (+ n ho-npad-style-set) style)
    (ww32 (+ n ho-npad-joy-assignment-mode) joy-mode)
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
  (let ((rehold (/= *hid-hold* *hid-header-hold*)))
    (hid-take-input)
    (hid-validate)
    (hid-sources)
    (setq *hid-header-hold* *hid-hold*)
    (dotimes (e hid-entries)
      (let ((s (hid-style-of e)))
        (declare (type (unsigned-byte 32) s))
        (cond ((/= s (aref *hid-style* e))
               (setf (aref *hid-style* e) s)
               (hid-write-header e s)
               (event-signal (aref *hid-style-ev* e)))
              ((and rehold (/= (logand (hid-classic-style s) (logior style-joy-left style-joy-right)) 0))
               (hid-write-header e s))))))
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

(defun hid-push-npad (e lifo style)
  "an NpadCommonState of entry E in STYLE (0: none) into the ring at LIFO ([SCARLETNX] hid.c)"
  (declare (type (unsigned-byte 32) e style) (type (unsigned-byte 64) lifo))
  (if (= style 0)
      (hid-push-empty lifo hs-npad-storage hs-npad-common)
      (let* ((st (hid-lifo-begin lifo hs-npad-storage))
             (sk (aref *hid-src-kind* e))
             (p (aref *hid-src-p* e))
             (q (aref *hid-src-q* e))
             (lx 0) (ly 0) (rx 0) (ry 0)
             (buttons 0)
             (horiz (= *hid-hold* 1)))
        (declare (type (unsigned-byte 64) st buttons) (type (unsigned-byte 8) sk p q)
                 (type (signed-byte 32) lx ly rx ry))
        (cond ((or (= sk hid-src-pad) (= sk hid-src-handheld))
               (setq buttons (aref *hid-pad-buttons* p)
                     lx (aref *hid-pad-lx* p) ly (aref *hid-pad-ly* p)
                     rx (aref *hid-pad-rx* p) ry (aref *hid-pad-ry* p))
               (let ((pk (aref *hid-pad-kind* p)))
                 (declare (type (unsigned-byte 8) pk))
                 (cond ((= style style-joy-left)
                        (setq rx 0 ry 0)
                        (unless horiz (let ((ox lx) (oy ly)) (setq lx oy ly (- ox)))))
                       ((= style style-joy-right)
                        (setq lx 0 ly 0)
                        (unless horiz (let ((ox rx) (oy ry)) (setq rx (- oy) ry ox))))
                       ((and (= style style-joy-dual) (= pk hid-pad-joy-left))
                        (let ((ox lx) (oy ly)) (setq lx oy ly (- ox))))
                       ((and (= style style-joy-dual) (= pk hid-pad-joy-right))
                        (let ((ox rx) (oy ry)) (setq rx (- oy) ry ox))))))
              ((= sk hid-src-left-half)
               (setq buttons (logand (aref *hid-pad-buttons* p) hid-buttons-left)
                     lx (aref *hid-pad-lx* p) ly (aref *hid-pad-ly* p))
               (when horiz (let ((ox lx) (oy ly)) (setq lx (- oy) ly ox))))
              ((= sk hid-src-right-half)
               (setq buttons (logand (aref *hid-pad-buttons* p) hid-buttons-right)
                     rx (aref *hid-pad-rx* p) ry (aref *hid-pad-ry* p))
               (when horiz (let ((ox rx) (oy ry)) (setq rx oy ry (- ox)))))
              ((= sk hid-src-merged)
               (setq buttons (logior (aref *hid-pad-buttons* p) (aref *hid-pad-buttons* q))
                     lx (aref *hid-pad-lx* p) ly (aref *hid-pad-ly* p)
                     rx (aref *hid-pad-rx* q) ry (aref *hid-pad-ry* q))
               (let ((olx lx) (oly ly) (orx rx) (ory ry))
                 (setq lx oly ly (- olx) rx (- ory) ry orx))))
        (setq buttons (logior buttons (stick-buttons lx ly 16) (stick-buttons rx ry 20)))
        (when (and (= p 0) (or (/= *hid-jcms-addr* 0) (/= *hid-nmouse-addr* 0)))
          (when (logbitp 0 *hid-mouse-buttons*) (setq buttons (logior buttons (ash 1 7))))
          (when (logbitp 1 *hid-mouse-buttons*) (setq buttons (logior buttons (ash 1 9)))))
        (ww64 (+ st ho-common-sampling) *hid-samp*)
        (ww64 (+ st ho-common-buttons) buttons)
        (ww32 (+ st ho-common-stick-l) (wrap 32 lx))
        (ww32 (+ st ho-common-stick-l 4) (wrap 32 ly))
        (ww32 (+ st ho-common-stick-r) (wrap 32 rx))
        (ww32 (+ st ho-common-stick-r 4) (wrap 32 ry))
        ;; NpadAttribute: connected, and wired and each Joy-Con's
        (ww32 (+ st ho-common-attributes)
              (cond ((= style style-handheld) #x3F)
                    ((= style style-joy-dual) #x15)
                    ((= style style-joy-left) 5)
                    ((= style style-joy-right) #x11)
                    (t 1)))
        (ww32 (+ st ho-common-attributes 4) 0)
        (hid-lifo-end lifo st)))
  nil)

;;; ---- six-axis motion sensors ([SCARLETNX] hid_motion.c) -------------------------------------------

(defun hid-device (e dev)
  "set *HID-DEV-P* and *HID-DEV-M* (0/1 sensor/motor) for entry E device DEV -> 1 when mapped, 0 else"
  (declare (type (unsigned-byte 32) e dev))
  (let ((sk (aref *hid-src-kind* e))
        (sp (aref *hid-src-p* e))
        (sq (aref *hid-src-q* e)))
    (declare (type (unsigned-byte 8) sk sp sq))
    (cond ((= sk hid-src-pad)
           (setq *hid-dev-p* sp *hid-dev-m* (if (hid-single-p sp) 0 (logand dev 1))) 1)
          ((= sk hid-src-handheld)
           (setq *hid-dev-p* 0 *hid-dev-m* (logand dev 1)) 1)
          ((or (= sk hid-src-left-half) (= sk hid-src-right-half))
           (setq *hid-dev-p* sp *hid-dev-m* (if (= sk hid-src-right-half) 1 0)) 1)
          ((= sk hid-src-merged)
           (setq *hid-dev-p* (if (/= dev 0) sq sp) *hid-dev-m* 0) 1)
          (t 0))))

(defun hid-motion-at-rest-p (p sensor)
  (declare (type (unsigned-byte 32) p sensor))
  (let ((si (+ (* p 2) sensor)))
    (declare (type (unsigned-byte 32) si))
    (if (= (aref *hid-motion-valid* si) 0)
        1
        (let* ((b (* si 3))
               (ax (aref *hid-motion-acc* b))
               (ay (aref *hid-motion-acc* (+ b 1)))
               (az (aref *hid-motion-acc* (+ b 2)))
               (gx (aref *hid-motion-gyro* b))
               (gy (aref *hid-motion-gyro* (+ b 1)))
               (gz (aref *hid-motion-gyro* (+ b 2)))
               (mag (+ (* ax ax) (* ay ay) (* az az)))
               (rate (+ (* gx gx) (* gy gy) (* gz gz))))
          (declare (type (unsigned-byte 32) b) (type single-float ax ay az gx gy gz mag rate))
          (if (and (> mag 0.85f0) (< mag 1.15f0) (< rate 0.0025f0)) 1 0)))))

(defun hid-quat-mul (qbase dw dx dy dz)
  (declare (type (unsigned-byte 32) qbase) (type single-float dw dx dy dz))
  (let* ((qw (aref *hid-quat* qbase))
         (qx (aref *hid-quat* (+ qbase 1)))
         (qy (aref *hid-quat* (+ qbase 2)))
         (qz (aref *hid-quat* (+ qbase 3)))
         (w (- (* qw dw) (* qx dx) (* qy dy) (* qz dz)))
         (x (+ (* qw dx) (* qx dw) (* qy dz) (- (* qz dy))))
         (y (+ (* qw dy) (- (* qx dz)) (* qy dw) (* qz dx)))
         (z (+ (* qw dz) (* qx dy) (- (* qy dx)) (* qz dw)))
         (norm (float (sqrt (max 0.0f0 (+ (* w w) (* x x) (* y y) (* z z)))) 1.0f0)))
    (declare (type single-float qw qx qy qz w x y z norm))
    (when (> norm 0.0f0)
      (setf (aref *hid-quat* qbase) (/ w norm)
            (aref *hid-quat* (+ qbase 1)) (/ x norm)
            (aref *hid-quat* (+ qbase 2)) (/ y norm)
            (aref *hid-quat* (+ qbase 3)) (/ z norm))))
  nil)

(defun hid-six-axis-write (st qbase dt-ns ax ay az gx gy gz abase)
  (declare (type (unsigned-byte 64) st dt-ns)
           (type (unsigned-byte 32) qbase abase)
           (type single-float ax ay az gx gy gz))
  (let ((w (aref *hid-quat* qbase))
        (x (aref *hid-quat* (+ qbase 1)))
        (y (aref *hid-quat* (+ qbase 2)))
        (z (aref *hid-quat* (+ qbase 3))))
    (declare (type single-float w x y z))
    (ww64 (+ st ho-six-axis-delta) dt-ns)
    (ww64 (+ st ho-six-axis-sampling) *hid-samp*)
    (ww32 (+ st ho-six-axis-acceleration) (f32-bits ax))
    (ww32 (+ st ho-six-axis-acceleration 4) (f32-bits ay))
    (ww32 (+ st ho-six-axis-acceleration 8) (f32-bits az))
    (ww32 (+ st ho-six-axis-gyro) (f32-bits gx))
    (ww32 (+ st ho-six-axis-gyro 4) (f32-bits gy))
    (ww32 (+ st ho-six-axis-gyro 8) (f32-bits gz))
    (ww32 (+ st ho-six-axis-angle) (f32-bits (aref *hid-angle* abase)))
    (ww32 (+ st ho-six-axis-angle 4) (f32-bits (aref *hid-angle* (+ abase 1))))
    (ww32 (+ st ho-six-axis-angle 8) (f32-bits (aref *hid-angle* (+ abase 2))))
    (ww32 (+ st ho-six-axis-direction) (f32-bits (- 1.0f0 (* 2.0f0 (+ (* y y) (* z z))))))
    (ww32 (+ st ho-six-axis-direction 4) (f32-bits (* 2.0f0 (+ (* x y) (* z w)))))
    (ww32 (+ st ho-six-axis-direction 8) (f32-bits (* 2.0f0 (- (* x z) (* y w)))))
    (ww32 (+ st ho-six-axis-direction 12) (f32-bits (* 2.0f0 (- (* x y) (* z w)))))
    (ww32 (+ st ho-six-axis-direction 16) (f32-bits (- 1.0f0 (* 2.0f0 (+ (* x x) (* z z))))))
    (ww32 (+ st ho-six-axis-direction 20) (f32-bits (* 2.0f0 (+ (* y z) (* x w)))))
    (ww32 (+ st ho-six-axis-direction 24) (f32-bits (* 2.0f0 (+ (* x z) (* y w)))))
    (ww32 (+ st ho-six-axis-direction 28) (f32-bits (* 2.0f0 (- (* y z) (* x w)))))
    (ww32 (+ st ho-six-axis-direction 32) (f32-bits (- 1.0f0 (* 2.0f0 (+ (* x x) (* y y))))))
    (ww32 (+ st ho-six-axis-attributes) 1))
  nil)

(defun hid-six-axis (e lifo-off dev dt-ns)
  "integrate and push one HidSixAxisSensorState for entry E device DEV into LIFO-OFF ([SCARLETNX] hid_motion.c)"
  (declare (type (unsigned-byte 32) e lifo-off dev) (type (unsigned-byte 64) dt-ns))
  (when (/= (hid-device e dev) 0)
    (let* ((si (+ (* *hid-dev-p* 2) *hid-dev-m*))
           (qbase (* si 4))
           (abase (* si 3))
           (valid (/= (aref *hid-motion-valid* si) 0))
           (ax 0.0f0) (ay 0.0f0) (az -1.0f0)
           (gx 0.0f0) (gy 0.0f0) (gz 0.0f0)
           (cx 0.0f0) (cy 0.0f0) (cz 0.0f0)
           (cdt (if (> dt-ns 100000000) 100000000 dt-ns))
           (dt-s (* (float cdt 1.0f0) 1.0f-9)))
      (declare (type (unsigned-byte 32) si qbase abase)
               (type (unsigned-byte 64) cdt)
               (type single-float ax ay az gx gy gz cx cy cz dt-s))
      (when (and (= (aref *hid-quat* qbase) 0.0f0) (= (aref *hid-quat* (+ qbase 1)) 0.0f0)
                 (= (aref *hid-quat* (+ qbase 2)) 0.0f0) (= (aref *hid-quat* (+ qbase 3)) 0.0f0))
        (setf (aref *hid-quat* qbase) 1.0f0))
      (cond (valid
             (setq ax (aref *hid-motion-acc* abase)
                   ay (aref *hid-motion-acc* (+ abase 1))
                   az (aref *hid-motion-acc* (+ abase 2))
                   gx (aref *hid-motion-gyro* abase)
                   gy (aref *hid-motion-gyro* (+ abase 1))
                   gz (aref *hid-motion-gyro* (+ abase 2))
                   cx gx cy gy cz gz)
             (let ((gnorm (float (sqrt (max 0.0f0 (+ (* ax ax) (* ay ay) (* az az)))) 1.0f0)))
               (declare (type single-float gnorm))
               (when (and (> gnorm 0.85f0) (< gnorm 1.15f0))
                 (let ((mx (/ ax gnorm)) (my (/ ay gnorm)) (mz (/ az gnorm)))
                   (declare (type single-float mx my mz))
                   (if (= (aref *hid-motion-was-valid* si) 0)
                       (let ((w (- 1.0f0 mz)))
                         (declare (type single-float w))
                         (if (< w 0.0001f0)
                             (setf (aref *hid-quat* qbase) 0.0f0 (aref *hid-quat* (+ qbase 1)) 1.0f0
                                   (aref *hid-quat* (+ qbase 2)) 0.0f0 (aref *hid-quat* (+ qbase 3)) 0.0f0)
                             (let ((n (float (sqrt (+ (* w w) (* mx mx) (* my my))) 1.0f0)))
                               (declare (type single-float n))
                               (setf (aref *hid-quat* qbase) (/ w n)
                                     (aref *hid-quat* (+ qbase 1)) (/ (- my) n)
                                     (aref *hid-quat* (+ qbase 2)) (/ mx n)
                                     (aref *hid-quat* (+ qbase 3)) 0.0f0))))
                       (let* ((qw (aref *hid-quat* qbase)) (qx (aref *hid-quat* (+ qbase 1)))
                              (qy (aref *hid-quat* (+ qbase 2))) (qz (aref *hid-quat* (+ qbase 3)))
                              (px (* -2.0f0 (- (* qx qz) (* qy qw))))
                              (py (* -2.0f0 (+ (* qy qz) (* qx qw))))
                              (pz (+ -1.0f0 (* 2.0f0 (+ (* qx qx) (* qy qy)))))
                              (gain 2.5f0))
                         (declare (type single-float qw qx qy qz px py pz gain))
                         (setq cx (+ cx (* gain (- (* my pz) (* mz py))))
                               cy (+ cy (* gain (- (* mz px) (* mx pz))))
                               cz (+ cz (* gain (- (* mx py) (* my px))))))))))
             (setf (aref *hid-motion-was-valid* si) 1))
            ((/= (aref *hid-motion-was-valid* si) 0)
             (setf (aref *hid-motion-was-valid* si) 0
                   (aref *hid-quat* qbase) 1.0f0 (aref *hid-quat* (+ qbase 1)) 0.0f0
                   (aref *hid-quat* (+ qbase 2)) 0.0f0 (aref *hid-quat* (+ qbase 3)) 0.0f0)
             (dotimes (k 3) (setf (aref *hid-angle* (+ abase k)) 0.0f0))))
      (let* ((rate (float (sqrt (max 0.0f0 (+ (* cx cx) (* cy cy) (* cz cz)))) 1.0f0))
             (theta (* rate dt-s)))
        (declare (type single-float rate theta))
        (when (and (> rate 0.000001f0) (< rate 1000000.0f0))
          (let* ((half (* theta 0.5f0))
                 (s (/ (float (sin half) 1.0f0) rate)))
            (declare (type single-float half s))
            (hid-quat-mul qbase (float (cos half) 1.0f0) (* cx s) (* cy s) (* cz s)))))
      (let ((scale (/ 0.5f0 hid-pi)))
        (declare (type single-float scale))
        (setq gx (* gx scale) gy (* gy scale) gz (* gz scale))
        (setf (aref *hid-angle* abase) (+ (aref *hid-angle* abase) (* gx dt-s))
              (aref *hid-angle* (+ abase 1)) (+ (aref *hid-angle* (+ abase 1)) (* gy dt-s))
              (aref *hid-angle* (+ abase 2)) (+ (aref *hid-angle* (+ abase 2)) (* gz dt-s))))
      (let* ((lifo (+ (hid-npad e) lifo-off))
             (st (hid-lifo-begin lifo hs-six-axis-storage)))
        (declare (type (unsigned-byte 64) lifo st))
        (hid-six-axis-write st qbase cdt ax ay az gx gy gz abase)
        (hid-lifo-end lifo st))))
  nil)

;;; ---- touch screen ([SCARLETNX] hid_touch.c) --------------------------------------------------------

(defun hid-touch-sample (lifo)
  "push one HidTouchScreenState from HOST-POINTER 0 into LIFO ([SCARLETNX] hid_touch.c)"
  (declare (type (unsigned-byte 64) lifo))
  (let* ((ptr (host-pointer 0))
         (down (if (logbitp 32 ptr) 1 0))
         (px (ash (* (ldb (byte 16 16) ptr) 1280) -16))
         (py (ash (* (ldb (byte 16 0) ptr) 720) -16)))
    (declare (type (unsigned-byte 64) ptr) (type (unsigned-byte 32) down px py))
    (dotimes (i hid-touches)
      (let ((d (if (and (= i 0) (= down 1)) 1 0))
            (was-s (logbitp i *hid-touch-start*))
            (was-e (logbitp i *hid-touch-end*))
            (was-p (logbitp i *hid-touch-pressed*)))
        (declare (type (unsigned-byte 32) d))
        (cond (was-s (setq *hid-touch-start* (logand *hid-touch-start* (lognot (ash 1 i)))))
              (was-e (setq *hid-touch-end* (logand *hid-touch-end* (lognot (ash 1 i)))
                           *hid-touch-pressed* (logand *hid-touch-pressed* (lognot (ash 1 i)))))
              ((and (not was-p) (= d 1))
               (setq *hid-touch-pressed* (logior *hid-touch-pressed* (ash 1 i))
                     *hid-touch-start* (logior *hid-touch-start* (ash 1 i)))
               (setf (aref *hid-touch-x* i) px (aref *hid-touch-y* i) py))
              ((and was-p (= d 0))
               (setq *hid-touch-end* (logior *hid-touch-end* (ash 1 i))))
              ((= d 1)
               (setf (aref *hid-touch-x* i) px (aref *hid-touch-y* i) py)))))
    (let ((st (hid-lifo-begin lifo hs-touch-storage))
          (cnt 0))
      (declare (type (unsigned-byte 64) st) (type (unsigned-byte 32) cnt))
      (dotimes (i (floor hs-touch-screen-state 8)) (ww64 (+ st (* 8 i)) 0))
      (ww64 st *hid-samp*)
      (dotimes (i hid-touches)
        (when (logbitp i *hid-touch-pressed*)
          (let ((taddr (+ st ho-touch-touches (* cnt hs-touch)))
                (attr (logior (if (logbitp i *hid-touch-start*) hid-touch-started 0)
                              (if (logbitp i *hid-touch-end*) hid-touch-ended 0))))
            (declare (type (unsigned-byte 64) taddr) (type (unsigned-byte 32) attr))
            (ww32 (+ taddr ho-touch-attribute) attr)
            (ww32 (+ taddr ho-touch-finger) i)
            (ww32 (+ taddr ho-touch-x) (aref *hid-touch-x* i))
            (ww32 (+ taddr ho-touch-y) (aref *hid-touch-y* i))
            (ww32 (+ taddr ho-touch-diameter-x) hid-touch-diameter)
            (ww32 (+ taddr ho-touch-diameter-y) hid-touch-diameter)
            (setq cnt (+ cnt 1)))))
      (ww32 (+ st ho-touch-count) cnt)
      (hid-lifo-end lifo st)))
  nil)

(defun hid-sample ()
  "a sample of every ring: all 8 slots refreshed, layout updated, Npad/six-axis/touch/mouse rings pushed"
  (hid-layout)
  (let* ((now (clock-now))
         (dt-ns (if (= *hid-motion-last* 0) 0 (* (- now *hid-motion-last*) 1000))))
    (declare (type (unsigned-byte 64) now dt-ns))
    (setq *hid-motion-last* now
          *hid-samp* (+ *hid-samp* 1)
          *hid-samples* (+ *hid-samples* 1))
    (dotimes (e hid-entries)
      (let ((s (hid-classic-style (aref *hid-style* e))) (n (hid-npad e)))
        (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) n))
        ;; the five styles' rings, the handheld's state in the full-key ring too, for a program reading it so
        (hid-push-npad e (+ n ho-npad-full-key-lifo) (if (or (= s style-full-key) (= s style-handheld)) s 0))
        (hid-push-npad e (+ n ho-npad-handheld-lifo) (if (= s style-handheld) s 0))
        (hid-push-npad e (+ n ho-npad-joy-dual-lifo) (if (= s style-joy-dual) s 0))
        (hid-push-npad e (+ n ho-npad-joy-left-lifo) (if (= s style-joy-left) s 0))
        (hid-push-npad e (+ n ho-npad-joy-right-lifo) (if (= s style-joy-right) s 0))
        (hid-push-npad e (+ n ho-npad-palma-lifo) 0)
        (hid-push-npad e (+ n ho-npad-system-ext-lifo) s)
        (cond ((= s style-full-key) (hid-six-axis e ho-npad-full-key-six-axis 0 dt-ns))
              ((= s style-handheld) (hid-six-axis e ho-npad-handheld-six-axis 0 dt-ns))
              ((= s style-joy-dual)
               (hid-six-axis e ho-npad-joy-dual-left-six-axis 0 dt-ns)
               (hid-six-axis e ho-npad-joy-dual-right-six-axis 1 dt-ns))
              ((= s style-joy-left) (hid-six-axis e ho-npad-joy-left-six-axis 0 dt-ns))
              ((= s style-joy-right) (hid-six-axis e ho-npad-joy-right-six-axis 1 dt-ns))))))
  (let ((b (hid-base)))
    (declare (type (unsigned-byte 64) b))
    (hid-touch-sample (+ b ho-touchscreen ho-touch-lifo))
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
               (st (hid-lifo-begin lifo (+ 8 #x20)))
               (e (ash i -1))
               (dev (logand i 1))
               (ox 0) (oy 0)
               (flags mouse-connected))
          (declare (type (unsigned-byte 64) lifo st) (type (unsigned-byte 32) e dev flags)
                   (type (signed-byte 32) ox oy))
          (when (/= (hid-device e dev) 0)
            (let* ((p *hid-dev-p*) (sen *hid-dev-m*)
                   (mbase (* (+ (* p 2) sen) 2)))
              (declare (type (unsigned-byte 32) p sen mbase))
              (if (and (logbitp sen (aref *hid-pad-mouse-real* p))
                       (not (logbitp sen (aref *hid-pad-mouse-surface* p))))
                  (setq ox 0 oy 0 flags 0)
                  (let* ((fx (aref *hid-pad-mouse* mbase))
                         (fy (aref *hid-pad-mouse* (+ mbase 1))))
                    (declare (type single-float fx fy))
                    (setq ox (cond ((not (> fx -1000000.0f0)) -1000000) ((> fx 1000000.0f0) 1000000) (t (truncate fx)))
                          oy (cond ((not (> fy -1000000.0f0)) -1000000) ((> fy 1000000.0f0) 1000000) (t (truncate fy))))
                    (setf (aref *hid-pad-mouse* mbase) (- fx (float ox 1.0f0))
                          (aref *hid-pad-mouse* (+ mbase 1)) (- fy (float oy 1.0f0)))))))
          (ww64 st 0)
          (ww64 (+ st 8) *hid-samp*)
          (ww32 (+ st #x10) (wrap 32 ox))
          (ww32 (+ st #x14) (wrap 32 oy))
          (ww32 (+ st #x18) flags)
          (ww32 (+ st #x1C) 0)
          (hid-lifo-end lifo st)))))
  (when (/= *hid-nmouse-addr* 0)
    (let ((pdx 0) (pdy 0))
      (declare (type (signed-byte 32) pdx pdy))
      (when (/= (hid-device 0 1) 0)
        (let* ((p *hid-dev-p*) (sen *hid-dev-m*) (mbase (* (+ (* p 2) sen) 2))
               (fx (aref *hid-pad-mouse* mbase)) (fy (aref *hid-pad-mouse* (+ mbase 1))))
          (declare (type (unsigned-byte 32) p sen mbase) (type single-float fx fy))
          (setq pdx (cond ((not (> fx -1000000.0f0)) -1000000) ((> fx 1000000.0f0) 1000000) (t (truncate fx)))
                pdy (cond ((not (> fy -1000000.0f0)) -1000000) ((> fy 1000000.0f0) 1000000) (t (truncate fy))))
          (setf (aref *hid-pad-mouse* mbase) (- fx (float pdx 1.0f0))
                (aref *hid-pad-mouse* (+ mbase 1)) (- fy (float pdy 1.0f0)))))
      (setq *hid-mouse-x* (+ *hid-mouse-x* pdx)
            *hid-mouse-y* (+ *hid-mouse-y* pdy)))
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

;; hid's part of SERVICES-TICK (hooks.lisp): a sample on exact rational 60 Hz cadence
(defun hid-tick (now)
  (declare (type (unsigned-byte 64) now))
  (when (/= *hid-shm* shm-max)
    (if (= *hid-sampled* 0)
        (progn
          (setq *hid-sampled* 1 *hid-base* now *hid-seq* 0 *hid-last* now)
          (hid-sample))
        (progn
          (when (/= *hid-last* (+ *hid-base* (floor (* *hid-seq* 1000000) 60)))
            (setq *hid-base* *hid-last* *hid-seq* 0))
          (let ((deadline (+ *hid-base* (floor (* (+ *hid-seq* 1) 1000000) 60))))
            (declare (type (unsigned-byte 64) deadline))
            (when (>= now deadline)
              (if (> now (+ deadline (* 2 hid-period)))
                  (setq *hid-base* now *hid-seq* 0 *hid-last* now)
                  (setq *hid-seq* (+ *hid-seq* 1) *hid-last* deadline))
              (hid-sample))))))
  nil)

;; hid's part of SERVICES-RESET (hooks.lisp): every style and every Npad until the program says which it takes,
;; Joy-Cons held upright; the rings sampled twice, as the console's have been since its boot
(defun hid-reset ()
  (setq *hid-styles-ok* style-all *hid-ids* #x3FF *hid-hold* 0 *hid-handheld-mode* 0 *hid-comm-mode* 0
        *hid-header-hold* 0 *hid-detached* 0
        *hid-samp* 0 *hid-last* 0 *hid-base* 0 *hid-seq* 0 *hid-motion-last* 0 *hid-sampled* 0 *hid-samples* 0
        *hid-palma-boost* 0 *hid-palma-all-conn* 0 *hid-palma-paired-conn* 0
        *hid-jcms-tmem* tmem-max *hid-nmouse-tmem* tmem-max *hid-mouse-tmp* tmem-max
        *hid-jcms-addr* 0 *hid-nmouse-addr* 0 *hid-jcms-on* 0
        *hid-mouse-width* 0 *hid-mouse-height* 0 *hid-mouse-x* 0 *hid-mouse-y* 0 *hid-mouse-buttons* 0
        *hid-touch-pressed* 0 *hid-touch-start* 0 *hid-touch-end* 0
        *hid-active-mask* 0 *hid-kbd-lock-events* 0 *hid-npad-rev* 0 *hid-lr-assign* 0
        *hid-home-prot-mask* 0 *hid-center-clamp* 0 *hid-capture-style* 0 *hid-capture-buttons* 0
        *hid-vib-permitted* 1 *hid-vib-perm-sess* 0 *hid-gc-erm-cmd* 0
        *hid-six-active* 0 *hid-six-running* 0 *hid-six-fusion* #xFFFFFFFF *hid-seven-strength* #x3F000000
        *hid-touch-res-w* 1280 *hid-touch-res-h* 720 *hid-touch-cfg* 0
        *hid-nmouse-btn-l* 0 *hid-nmouse-btn-r* 0 *hid-nmouse-src-types* 0)
  (dotimes (i 20)
    (setf (aref *hid-six-fusion-p0* i) #x3CF5C28F (aref *hid-six-fusion-p1* i) #x3ECCCCCD
          (aref *hid-six-accel-p0* i) 0 (aref *hid-six-accel-p1* i) 0
          (aref *hid-six-play-mode* i) 0 (aref *hid-six-drift-mode* i) 0))
  (dotimes (p hid-pads)
    (setf (aref *hid-pad-in* p) 0 (aref *hid-pad-buttons* p) 0
          (aref *hid-pad-lx* p) 0 (aref *hid-pad-ly* p) 0
          (aref *hid-pad-rx* p) 0 (aref *hid-pad-ry* p) 0
          (aref *hid-pad-kind* p) hid-pad-full-key (aref *hid-pad-native* p) 0
          (aref *hid-split* p) 0 (aref *hid-keep-right* p) 0 (aref *hid-merged* p) 0
          (aref *hid-pad-mouse-real* p) 0 (aref *hid-pad-mouse-surface* p) 0))
  (dotimes (i 16)
    (setf (aref *hid-rumble-peak* i) 0 (aref *hid-motion-was-valid* i) 0 (aref *hid-motion-valid* i) 0
          (aref *hid-touch-x* i) 0 (aref *hid-touch-y* i) 0))
  (dotimes (i 64) (setf (aref *hid-quat* i) (if (= (mod i 4) 0) 1.0f0 0.0f0)))
  (dotimes (i 48) (setf (aref *hid-angle* i) 0.0f0 (aref *hid-motion-acc* i) 0.0f0 (aref *hid-motion-gyro* i) 0.0f0))
  (dotimes (i 32) (setf (aref *hid-pad-mouse* i) 0.0f0))
  (dotimes (e hid-entries)
    (setf (aref *hid-palma-ev* e) event-max (aref *hid-palma-op* e) 0
          (aref *hid-palma-step* e) 0 (aref *hid-palma-db-ver* e) 0))
  (dotimes (i 64) (setf (aref *hid-vibration* i) 0))
  (dotimes (m 16)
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
        (let ((t0 (clock-now)))
          (declare (type (unsigned-byte 64) t0))
          (setq *hid-sampled* 1 *hid-last* t0 *hid-base* t0 *hid-seq* 0))))
  nil)

;;; ---- the interfaces ---------------------------------------------------------------------------------

(defmacro hid-shm-handle (var slot)
  `(progn (setq ,var (if (= ,slot shm-max) 0 (shm-new-handle ,slot)))
          (if (= ,var 0) rc-out-of-handles rc-ok)))

(defun hid-handle-device (handle)
  "resolve SixAxisSensorHandle or VibrationDeviceHandle -> 1 (sets *HID-DEV-P*, *HID-DEV-M*) or 0"
  (declare (type (unsigned-byte 32) handle))
  (let ((e (hid-entry (ldb (byte 8 8) handle))))
    (declare (type (unsigned-byte 32) e))
    (if (>= e hid-entries)
        0
        (progn (hid-sources) (hid-device e (ldb (byte 1 16) handle))))))

(defun hid-clamp-amp (bits)
  "0..65535 amplitude from f32 BITS ([SCARLETNX] hid.c)"
  (declare (type (unsigned-byte 32) bits))
  (let ((v (bits-f32 bits)))
    (declare (type single-float v))
    (if (not (> v 0.0f0))
        0
        (if (>= v 1.0f0) 65535 (truncate (* v 65535.0f0))))))

(defun hid-vibrate (handle value)
  "the VibrationValue at guest address VALUE for HANDLE's player and motor, plus peak hold ([SCARLETNX] 1657fde82)"
  (declare (type (unsigned-byte 32) handle) (type (unsigned-byte 64) value))
  (when (and (/= *hid-vib-permitted* 0) (/= (hid-handle-device handle) 0))
    (let* ((p *hid-dev-p*) (m *hid-dev-m*)
           (base (* (+ (* p 2) m) 4))
           (mi (+ (* p 2) m))
           (lo (hid-clamp-amp (wr32 value)))
           (hi (hid-clamp-amp (wr32 (+ value 8))))
           (peak (aref *hid-rumble-peak* mi))
           (plo (ldb (byte 16 0) peak))
           (phi (ldb (byte 16 16) peak)))
      (declare (type (unsigned-byte 32) p m base mi lo hi peak plo phi))
      (dotimes (i 4) (setf (aref *hid-vibration* (+ base i)) (wr32 (+ value (* 4 i)))))
      (setf (aref *hid-rumble-peak* mi) (logior (if (> lo plo) lo plo) (ash (if (> hi phi) hi phi) 16)))))
  nil)

(defun hid-assign-single (e keep-right)
  "split combined pair on E onto first free supported Npad or unmerge ([SCARLETNX] hid.c) -> Npad or HID-PADS"
  (declare (type (unsigned-byte 32) e keep-right))
  (if (>= e hid-pads)
      hid-pads
      (cond ((/= (aref *hid-merged* e) 0)
             (setf (aref *hid-merged* e) 0) hid-pads)
            ((< (hid-merged-into e) hid-pads)
             (setf (aref *hid-merged* (hid-merged-into e)) 0) hid-pads)
            (t
             (hid-sources)
             (let ((p (aref *hid-src-p* e)))
               (declare (type (unsigned-byte 32) p))
               (if (or (/= (aref *hid-src-kind* e) hid-src-pad)
                       (/= (aref *hid-pad-kind* p) hid-pad-joy-dual))
                   hid-pads
                   (dotimes (d hid-pads hid-pads)
                     (when (and (/= d e) (not (hid-pad-connected-p d)) (logbitp d *hid-ids*))
                       (let ((taken nil))
                         (dotimes (q hid-pads)
                           (when (= (aref *hid-split* q) (+ d 1)) (setq taken t)))
                         (unless taken
                           (setf (aref *hid-split* p) (+ d 1)
                                 (aref *hid-keep-right* p) (if (/= keep-right 0) 1 0))
                           (return d)))))))))))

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
  (setq *hid-active-mask* (logior *hid-active-mask* 1)) rc-ok)

(defipc-command "nn::hid::IHidServer" 11 "ActivateTouchScreen"
  :args ((aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* 2)) rc-ok)

(defipc-command "nn::hid::IHidServer" 21 "ActivateMouse"
  :args ((aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* 4)) rc-ok)

(defipc-command "nn::hid::IHidServer" 31 "ActivateKeyboard"
  :args ((aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* 8)) rc-ok)

(defipc-command "nn::hid::IHidServer" 32 "SendKeyboardLockKeyEvent"
  :args ((events u32) (aruid aruid))
  (setq *hid-kbd-lock-events* events) rc-ok)

(defipc-command "nn::hid::IHidServer" 40 "AcquireXpadIdEventHandle"
  :args ((unknown u64))
  :out-handles ((event copy))
  (setq event (event-give 0)) (if (= event 0) rc-out-of-handles rc-ok))

(defipc-command "nn::hid::IHidServer" 51 "ActivateXpad"
  :args ((id "nn::hid::BasicXpadId") (aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* #x10)) rc-ok)

;; the basic Xpads a program enumerates: 0 to 3, as Eden answers since 10.0.0
(defipc-command "nn::hid::IHidServer" 55 "GetXpadIds"
  :buffers ((ids #xA (bytes 4)))
  :outs ((count i64))
  (dotimes (i 4) (when (<= (* (+ i 1) 4) ids-size) (ww32 (+ ids (* 4 i)) i)))
  (setq count 4)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 56 "ActivateJoyXpad"
  :args ((id "nn::hid::JoyXpadId"))
  (setq *hid-active-mask* (logior *hid-active-mask* #x20)) rc-ok)

(defipc-command "nn::hid::IHidServer" 58 "GetJoyXpadLifoHandle"
  :args ((id "nn::hid::JoyXpadId"))
  :out-handles ((lifo copy))
  (hid-shm-handle lifo *hid-xpad-shm*))

(defipc-command "nn::hid::IHidServer" 59 "GetJoyXpadIds"
  :buffers ((ids #xA (bytes 4)))
  :outs ((count i64))
  (setq count 0) rc-ok)

(defipc-command "nn::hid::IHidServer" 60 "ActivateSixAxisSensor"
  :args ((id "nn::hid::BasicXpadId"))
  (setq *hid-six-active* (logior *hid-six-active* (ash 1 (logand id 15)))) rc-ok)

(defipc-command "nn::hid::IHidServer" 61 "DeactivateSixAxisSensor"
  :args ((id "nn::hid::BasicXpadId"))
  (setq *hid-six-active* (logand *hid-six-active* (lognot (ash 1 (logand id 15))))) rc-ok)

(defipc-command "nn::hid::IHidServer" 62 "GetSixAxisSensorLifoHandle"
  :args ((id "nn::hid::BasicXpadId"))
  :out-handles ((lifo copy))
  (hid-shm-handle lifo *hid-six-shm*))

(defipc-command "nn::hid::IHidServer" 63 "ActivateJoySixAxisSensor"
  :args ((id "nn::hid::JoyXpadId"))
  (setq *hid-six-active* (logior *hid-six-active* (ash 1 (logand id 15)))) rc-ok)

(defipc-command "nn::hid::IHidServer" 64 "DeactivateJoySixAxisSensor"
  :args ((id "nn::hid::JoyXpadId"))
  (setq *hid-six-active* (logand *hid-six-active* (lognot (ash 1 (logand id 15))))) rc-ok)

(defipc-command "nn::hid::IHidServer" 65 "GetJoySixAxisSensorLifoHandle"
  :args ((id "nn::hid::JoyXpadId"))
  :out-handles ((lifo copy))
  (hid-shm-handle lifo *hid-joysix-shm*))

(defipc-command "nn::hid::IHidServer" 66 "StartSixAxisSensor"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20) (setq *hid-six-running* (logior *hid-six-running* (ash 1 s)))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 67 "StopSixAxisSensor"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20) (setq *hid-six-running* (logand *hid-six-running* (lognot (ash 1 s))))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 68 "IsSixAxisSensorFusionEnabled"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((enabled b8))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (setq enabled (if (and (< s 20) (logbitp s *hid-six-fusion*)) 1 0)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 69 "EnableSixAxisSensorFusion"
  :args ((enabled b8) (handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20)
      (let ((bit (ash 1 s)))
        (declare (type (unsigned-byte 32) bit))
        (setq *hid-six-fusion* (if (/= enabled 0) (logior *hid-six-fusion* bit) (logand *hid-six-fusion* (lognot bit)))))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 70 "SetSixAxisSensorFusionParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (parameters "nn::hid::SixAxisSensorFusionParameters") (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20)
      (setf (aref *hid-six-fusion-p0* s) (wr32 parameters)
            (aref *hid-six-fusion-p1* s) (wr32 (+ parameters 4)))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 71 "GetSixAxisSensorFusionParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((parameters "nn::hid::SixAxisSensorFusionParameters"))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20)
      (out-put parameters 4 (aref *hid-six-fusion-p0* s))
      (out-put (+ parameters 4) 4 (aref *hid-six-fusion-p1* s))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 72 "ResetSixAxisSensorFusionParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20)
      (setf (aref *hid-six-fusion-p0* s) #x3CF5C28F
            (aref *hid-six-fusion-p1* s) #x3ECCCCCD)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 73 "SetAccelerometerParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (parameters "nn::hid::AccelerometerParameters") (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20)
      (setf (aref *hid-six-accel-p0* s) (wr32 parameters)
            (aref *hid-six-accel-p1* s) (wr32 (+ parameters 4)))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 74 "GetAccelerometerParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((parameters "nn::hid::AccelerometerParameters"))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20)
      (out-put parameters 4 (aref *hid-six-accel-p0* s))
      (out-put (+ parameters 4) 4 (aref *hid-six-accel-p1* s))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 75 "ResetAccelerometerParameters"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20)
      (setf (aref *hid-six-accel-p0* s) 0 (aref *hid-six-accel-p1* s) 0)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 76 "SetAccelerometerPlayMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (mode u32) (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20) (setf (aref *hid-six-play-mode* s) mode)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 77 "GetAccelerometerPlayMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((mode u32))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (setq mode (if (< s 20) (aref *hid-six-play-mode* s) 0)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 78 "ResetAccelerometerPlayMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20) (setf (aref *hid-six-play-mode* s) 0)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 79 "SetGyroscopeZeroDriftMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (mode u32) (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20) (setf (aref *hid-six-drift-mode* s) mode)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 80 "GetGyroscopeZeroDriftMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((mode u32))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (setq mode (if (< s 20) (aref *hid-six-drift-mode* s) 0)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 81 "ResetGyroscopeZeroDriftMode"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  (let ((s (hid-six-slot handle)))
    (declare (type (unsigned-byte 32) s))
    (when (< s 20) (setf (aref *hid-six-drift-mode* s) 0)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 82 "IsSixAxisSensorAtRest"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((at-rest b8))
  (setq at-rest (if (= (hid-handle-device handle) 0) 1 (hid-motion-at-rest-p *hid-dev-p* *hid-dev-m*)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 83 "IsFirmwareUpdateAvailableForSixAxisSensor"
  :args ((handle "nn::hid::SixAxisSensorHandle") (aruid aruid))
  :outs ((available b8))
  (setq available 0) rc-ok)

(defipc-command "nn::hid::IHidServer" 91 "ActivateGesture"
  :args ((basic-gesture-id i32) (aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* #x40)) rc-ok)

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
    (when (/= ids 0)
      (dotimes (i (floor ids-size 4))
        (let ((e (hid-entry (wr32 (+ ids (* 4 i))))))
          (declare (type (unsigned-byte 32) e))
          (when (< e hid-entries) (setq mask (logior mask (ash 1 e)))))))
    (setq *hid-ids* mask))
  (hid-layout)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 103 "ActivateNpad"
  :args ((aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* #x80)) rc-ok)

(defipc-command "nn::hid::IHidServer" 104 "DeactivateNpad"
  :args ((aruid aruid))
  (setq *hid-active-mask* (logand *hid-active-mask* (lognot #x80))) rc-ok)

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
  (if (>= (hid-entry id) hid-entries) rc-hid-invalid-npad-id rc-ok))

;; the player lights: one more from the left for No1 to No4, then the console's patterns for No5 to No8
(defipc-command "nn::hid::IHidServer" 108 "GetPlayerLedPattern"
  :args ((id "nn::hid::NpadIdType"))
  :outs ((pattern u64))
  (setq pattern (case id (0 1) (1 3) (2 7) (3 #xF) (4 9) (5 5) (6 #xD) (7 6) (t 0)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 109 "ActivateNpadWithRevision"
  :args ((revision i32) (aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* #x80)
        *hid-npad-rev* revision)
  rc-ok)

(defipc-command "nn::hid::IHidServer" 120 "SetNpadJoyHoldType"
  :args ((aruid aruid) (hold-type "nn::hid::NpadJoyHoldType"))
  (setq *hid-hold* hold-type) (hid-layout) (hid-write-condition) rc-ok)

(defipc-command "nn::hid::IHidServer" 121 "GetNpadJoyHoldType"
  :args ((aruid aruid))
  :outs ((hold-type "nn::hid::NpadJoyHoldType"))
  (setq hold-type *hid-hold*) rc-ok)

(defipc-command "nn::hid::IHidServer" 122 "SetNpadJoyAssignmentModeSingleByDefault"
  :args ((id "nn::hid::NpadIdType") (aruid aruid))
  (let ((e (hid-entry id)))
    (declare (type (unsigned-byte 32) e))
    (if (>= e hid-entries)
        rc-hid-invalid-npad-id
        (progn (hid-assign-single e 0) (hid-layout) rc-ok))))

(defipc-command "nn::hid::IHidServer" 123 "SetNpadJoyAssignmentModeSingle"
  :args ((id "nn::hid::NpadIdType") (aruid aruid) (type "nn::hid::NpadJoyDeviceType"))
  (let ((e (hid-entry id)))
    (declare (type (unsigned-byte 32) e))
    (if (>= e hid-entries)
        rc-hid-invalid-npad-id
        (progn (hid-assign-single e (if (= type 1) 1 0)) (hid-layout) rc-ok))))

(defipc-command "nn::hid::IHidServer" 124 "SetNpadJoyAssignmentModeDual"
  :args ((id "nn::hid::NpadIdType") (aruid aruid))
  (let ((e (hid-entry id)))
    (declare (type (unsigned-byte 32) e))
    (if (>= e hid-entries)
        rc-hid-invalid-npad-id
        (progn
          (hid-sources)
          (let ((sk (aref *hid-src-kind* e))
                (p (aref *hid-src-p* e)))
            (declare (type (unsigned-byte 8) sk p))
            (when (or (= sk hid-src-left-half) (= sk hid-src-right-half))
              (setf (aref *hid-split* p) 0)))
          (hid-layout)
          rc-ok))))

(defun hid-unpair (p)
  (declare (type (unsigned-byte 32) p))
  (setf (aref *hid-merged* p) 0 (aref *hid-split* p) 0)
  (let ((q (hid-merged-into p)))
    (declare (type (unsigned-byte 32) q))
    (when (< q hid-pads) (setf (aref *hid-merged* q) 0)))
  nil)

(defipc-command "nn::hid::IHidServer" 125 "MergeSingleJoyAsDualJoy"
  :args ((id1 "nn::hid::NpadIdType") (id2 "nn::hid::NpadIdType") (aruid aruid))
  (let ((a (hid-entry id1)) (b (hid-entry id2)))
    (declare (type (unsigned-byte 32) a b))
    (if (or (>= a hid-entries) (>= b hid-entries))
        rc-hid-invalid-npad-id
        (progn
          (when (and (< a hid-pads) (< b hid-pads) (/= a b))
            (hid-unpair a)
            (hid-unpair b)
            (when (and (hid-pad-connected-p a) (hid-pad-connected-p b)
                       (hid-single-p a) (hid-single-p b)
                       (/= (aref *hid-pad-kind* a) (aref *hid-pad-kind* b)))
              (setf (aref *hid-merged* a) (+ b 1))))
          (hid-layout)
          rc-ok))))

(defipc-command "nn::hid::IHidServer" 126 "StartLrAssignmentMode"
  :args ((aruid aruid))
  (setq *hid-lr-assign* 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 127 "StopLrAssignmentMode"
  :args ((aruid aruid))
  (setq *hid-lr-assign* 0) rc-ok)

(defipc-command "nn::hid::IHidServer" 128 "SetNpadHandheldActivationMode"
  :args ((aruid aruid) (mode "nn::hid::NpadHandheldActivationMode"))
  (setq *hid-handheld-mode* mode) rc-ok)

(defipc-command "nn::hid::IHidServer" 129 "GetNpadHandheldActivationMode"
  :args ((aruid aruid))
  :outs ((mode "nn::hid::NpadHandheldActivationMode"))
  (setq mode *hid-handheld-mode*) rc-ok)

(defipc-command "nn::hid::IHidServer" 130 "SwapNpadAssignment"
  :args ((id1 "nn::hid::NpadIdType") (id2 "nn::hid::NpadIdType") (aruid aruid))
  (if (or (>= (hid-entry id1) hid-entries) (>= (hid-entry id2) hid-entries))
      rc-hid-invalid-npad-id
      rc-ok))

(defipc-command "nn::hid::IHidServer" 131 "IsUnintendedHomeButtonInputProtectionEnabled"
  :args ((id "nn::hid::NpadIdType") (aruid aruid))
  :outs ((enabled b8))
  (let ((e (hid-entry id)))
    (declare (type (unsigned-byte 32) e))
    (if (>= e hid-entries)
        rc-hid-invalid-npad-id
        (progn (setq enabled (if (logbitp e *hid-home-prot-mask*) 1 0)) rc-ok))))

(defipc-command "nn::hid::IHidServer" 132 "EnableUnintendedHomeButtonInputProtection"
  :args ((enabled b8) (id "nn::hid::NpadIdType") (aruid aruid))
  (let ((e (hid-entry id)))
    (declare (type (unsigned-byte 32) e))
    (if (>= e hid-entries)
        rc-hid-invalid-npad-id
        (progn (setq *hid-home-prot-mask*
                     (if (/= enabled 0)
                         (logior *hid-home-prot-mask* (ash 1 e))
                         (logand *hid-home-prot-mask* (lognot (ash 1 e)))))
               rc-ok))))

(defipc-command "nn::hid::IHidServer" 133 "SetNpadJoyAssignmentModeSingleWithDestination"
  :args ((id "nn::hid::NpadIdType") (aruid aruid) (type "nn::hid::NpadJoyDeviceType"))
  :outs ((is-reassigned b8) (new-id "nn::hid::NpadIdType"))
  (let ((d (hid-assign-single (hid-entry id) (if (= type 1) 1 0))))
    (declare (type (unsigned-byte 32) d))
    (hid-layout)
    (setq is-reassigned (if (< d hid-pads) 1 0)
          new-id (if (< d hid-pads) d id)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 134 "SetNpadAnalogStickUseCenterClamp"
  :args ((use-center-clamp b8) (aruid aruid))
  (setq *hid-center-clamp* (if (/= use-center-clamp 0) 1 0)) rc-ok)

(defipc-command "nn::hid::IHidServer" 135 "SetNpadCaptureButtonAssignment"
  :args ((style "nn::hid::NpadStyleSet") (aruid aruid) (buttons u64))
  (setq *hid-capture-style* style *hid-capture-buttons* buttons) rc-ok)

(defipc-command "nn::hid::IHidServer" 136 "ClearNpadCaptureButtonAssignment"
  :args ((aruid aruid))
  (setq *hid-capture-style* 0 *hid-capture-buttons* 0) rc-ok)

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
  (let ((found (/= (hid-handle-device handle) 0))
        (base (if (/= (hid-handle-device handle) 0) (* (+ (* *hid-dev-p* 2) *hid-dev-m*) 4) 0)))
    (declare (type (unsigned-byte 32) base))
    (dotimes (i 4)
      (out-put (+ value (* 4 i)) 4
               (cond (found (aref *hid-vibration* (+ base i)))
                     ((= i 1) #x43200000) ((= i 3) #x43A00000) (t 0)))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 203 "CreateActiveVibrationDeviceList"
  :out-objects ((list "nn::hid::IActiveVibrationDeviceList"))
  (let ((o (obj-new (iface-of "nn::hid::IActiveVibrationDeviceList") (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max) rc-out-of-handles (progn (setq list (+ o 1)) rc-ok))))

(defipc-command "nn::hid::IHidServer" 204 "PermitVibration"
  :args ((permitted b8))
  (setq *hid-vib-permitted* (if (/= permitted 0) 1 0)) rc-ok)

(defipc-command "nn::hid::IHidServer" 205 "IsVibrationPermitted"
  :outs ((permitted b8))
  (setq permitted *hid-vib-permitted*) rc-ok)

(defipc-command "nn::hid::IHidServer" 206 "SendVibrationValues"
  :args ((aruid "nn::applet::AppletResourceUserId"))
  :buffers ((handles #x9 (bytes 4)) (values #x9 (bytes #x10)))
  (when (and (/= handles 0) (/= values 0))
    (dotimes (i (min (floor handles-size 4) (floor values-size 16)))
      (hid-vibrate (wr32 (+ handles (* 4 i))) (+ values (* 16 i)))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 207 "SendVibrationGcErmCommand"
  :args ((handle "nn::hid::VibrationDeviceHandle") (aruid aruid) (command "nn::hid::VibrationGcErmCommand"))
  (setq *hid-gc-erm-cmd* command) rc-ok)

(defipc-command "nn::hid::IHidServer" 208 "GetActualVibrationGcErmCommand"
  :args ((handle "nn::hid::VibrationDeviceHandle") (aruid aruid))
  :outs ((command "nn::hid::VibrationGcErmCommand"))
  (setq command *hid-gc-erm-cmd*) rc-ok)

(defipc-command "nn::hid::IHidServer" 209 "BeginPermitVibrationSession"
  :args ((aruid "nn::applet::AppletResourceUserId"))
  (setq *hid-vib-perm-sess* 1 *hid-vib-permitted* 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 210 "EndPermitVibrationSession"
  (setq *hid-vib-perm-sess* 0) rc-ok)

(defipc-command "nn::hid::IHidServer" 211 "IsVibrationDeviceMounted"
  :args ((handle "nn::hid::VibrationDeviceHandle") (aruid aruid))
  :outs ((mounted b8))
  (setq mounted (hid-handle-device handle)) rc-ok)

(defipc-command "nn::hid::IHidServer" 212 "SendVibrationValueInBool"
  :args ((value b8) (handle "nn::hid::VibrationDeviceHandle") (aruid aruid))
  (when (and (/= *hid-vib-permitted* 0) (/= (hid-handle-device handle) 0))
    (let ((base (* (+ (* *hid-dev-p* 2) *hid-dev-m*) 4))
          (amp (if (/= value 0) #x3F800000 0)))
      (declare (type (unsigned-byte 32) base amp))
      (setf (aref *hid-vibration* base) amp
            (aref *hid-vibration* (+ base 2)) amp)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 214 "SendVibrationValuesWithMode"
  :args ((mode u16) (aruid "nn::applet::AppletResourceUserId"))
  :buffers ((handles #x9 (bytes 4)) (values #x9 (bytes #x10)))
  (when (and (/= handles 0) (/= values 0))
    (dotimes (i (min (floor handles-size 4) (floor values-size 16)))
      (hid-vibrate (wr32 (+ handles (* 4 i))) (+ values (* 16 i)))))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 300 "ActivateConsoleSixAxisSensor"
  :args ((aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* #x100)) rc-ok)

(defipc-command "nn::hid::IHidServer" 301 "StartConsoleSixAxisSensor"
  :args ((handle "nn::hid::ConsoleSixAxisSensorHandle") (aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* #x100)) rc-ok)

(defipc-command "nn::hid::IHidServer" 302 "StopConsoleSixAxisSensor"
  :args ((handle "nn::hid::ConsoleSixAxisSensorHandle") (aruid aruid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 303 "ActivateSevenSixAxisSensor"
  :args ((aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* #x200)) rc-ok)

(defipc-command "nn::hid::IHidServer" 304 "StartSevenSixAxisSensor"
  :args ((aruid aruid))
  (setq *hid-active-mask* (logior *hid-active-mask* #x200)) rc-ok)

(defipc-command "nn::hid::IHidServer" 305 "StopSevenSixAxisSensor"
  :args ((aruid aruid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 306 "InitializeSevenSixAxisSensor"
  :args ((aruid aruid) (tmem1-size u64) (tmem2-size u64))
  :handles ((tmem1 copy) (tmem2 copy))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 307 "FinalizeSevenSixAxisSensor"
  :args ((aruid aruid))
  (setq *hid-active-mask* (logand *hid-active-mask* (lognot #x200))) rc-ok)

(defipc-command "nn::hid::IHidServer" 308 "SetSevenSixAxisSensorFusionStrength"
  :args ((strength f32) (aruid aruid))
  (setq *hid-seven-strength* strength) rc-ok)

(defipc-command "nn::hid::IHidServer" 309 "GetSevenSixAxisSensorFusionStrength"
  :args ((aruid aruid))
  :outs ((strength f32))
  (setq strength *hid-seven-strength*) rc-ok)

(defipc-command "nn::hid::IHidServer" 310 "ResetSevenSixAxisSensorTimestamp"
  :args ((aruid aruid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 400 "IsUsbFullKeyControllerEnabled"
  :outs ((enabled b8))
  (setq enabled *hid-sys-usb-fk*) rc-ok)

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
  (setq *hid-touch-cfg* (wr8 config)) rc-ok)

(defipc-command "nn::hid::IHidServer" 1003 "IsFirmwareUpdateNeededForNotification"
  :args ((unknown i32) (aruid aruid))
  :outs ((needed b8))
  (setq needed 0) rc-ok)

(defipc-command "nn::hid::IHidServer" 1004 "SetTouchScreenResolution"
  :args ((width i32) (height i32) (aruid aruid))
  (setq *hid-touch-res-w* width *hid-touch-res-h* height) rc-ok)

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
  (setq *hid-nmouse-btn-l* config) rc-ok)

(defipc-command "nn::hid::IHidServer" 3137 "SetNmouseButtonConfigJoyRightJcms"
  :args ((aruid aruid) (config u64))
  (setq *hid-nmouse-btn-r* config) rc-ok)

(defipc-command "nn::hid::IHidServer" 3138 "SetMergedNmouseSourceTypes"
  :args ((types u32) (aruid aruid))
  (setq *hid-nmouse-src-types* types) rc-ok)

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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((e (os.horizon.ipc::iface-entry "nn::hid::IActiveVibrationDeviceList")))
    (unless (getf (second e) :prefix)
      (setf (second e) (copy-list (second e))
            (getf (second e) :prefix) "hidvib"))))

(defipc-command "nn::hid::IActiveVibrationDeviceList" 0 "ActivateVibrationDevice"
  :args ((handle "nn::hid::VibrationDeviceHandle"))
  (hid-handle-device handle)
  rc-ok)

;;; ---- promoted hid family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 64) *si-kv-15*)
  (type (unsigned-byte 8) *si-kv-14*)
)

(defparameter *si-kv-14* 0)
(defparameter *si-kv-15* 0)

(declaim (type (unsigned-byte 32) *hid-sys-vib-vol*)
         (type (unsigned-byte 8) *hid-sys-handheld-on* *hid-sys-rail-on* *hid-sys-usb-fk*)
         (type (simple-array (unsigned-byte 32) (18)) *hid-ev-slots*))
(defparameter *hid-sys-vib-vol* #x3F800000) ; 1.0f0
(defparameter *hid-sys-handheld-on* 1)
(defparameter *hid-sys-rail-on* 1)
(defparameter *hid-sys-usb-fk* 1)
(defparameter *hid-ev-slots*
  (make-array 18 :element-type '(unsigned-byte 32) :initial-element event-max))

(defun hid-extra-reset ()
  "reset hid batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-kv-14* 0 *si-kv-15* 0
        *hid-sys-vib-vol* #x3F800000
        *hid-sys-handheld-on* 1
        *hid-sys-rail-on* 1
        *hid-sys-usb-fk* 1)
  (dotimes (i 18) (setf (aref *hid-ev-slots* i) event-max))
  nil)

(defipc-interface "nn::hid::IHidDebugServer" :prefix "si-hid-ihiddebugs" :services ("hid:dbg") :fallback "stub_ok")

(defipc-command "nn::hid::IHidDebugServer" 0 "DeactivateDebugPad"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 1 "SetDebugPadAutoPilotState"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 2 "UnsetDebugPadAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 10 "DeactivateTouchScreen"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 11 "SetTouchScreenAutoPilotState"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 12 "UnsetTouchScreenAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 13 "GetTouchScreenConfiguration"
  :args ((pid pid))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 14 "ProcessTouchScreenAutoTune"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 15 "ForceStopTouchScreenManagement"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 16 "ForceRestartTouchScreenManagement"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 17 "IsTouchScreenManaged"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 18 "SetTouchScreenAutoPilotStateWithAruid"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 20 "DeactivateMouse"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 21 "SetMouseAutoPilotState"
  :args ((in-raw (bytes #x1c 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 22 "UnsetMouseAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 23 "AddMouseSideWheelDelta"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 25 "SetDebugMouseAutoPilotState"
  :args ((in-raw (bytes #x1c 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 26 "UnsetDebugMouseAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 30 "DeactivateKeyboard"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 31 "SetKeyboardAutoPilotState"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 32 "UnsetKeyboardAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 50 "DeactivateXpad"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 60 "ClearNpadSystemCommonPolicy"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 61 "DeactivateNpad_2"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 62 "ForceDisconnectNpad"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 91 "DeactivateGesture"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 110 "DeactivateHomeButton"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 111 "SetHomeButtonAutoPilotState"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 112 "UnsetHomeButtonAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 120 "DeactivateSleepButton"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 121 "SetSleepButtonAutoPilotState"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 122 "UnsetSleepButtonAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 130 "DeactivateCaptureButton"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 131 "SetCaptureButtonAutoPilotState"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 132 "UnsetCaptureButtonAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 133 "SetShiftAccelerometerCalibrationValue"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 134 "GetShiftAccelerometerCalibrationValue"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 135 "SetShiftGyroscopeCalibrationValue"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 136 "GetShiftGyroscopeCalibrationValue"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 137 "SetSixAxisSensorMode"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 140 "DeactivateConsoleSixAxisSensor"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 141 "GetConsoleSixAxisSensorSamplingFrequency"
  :args ((pid pid))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 142 "DeactivateSevenSixAxisSensor"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 143 "GetConsoleSixAxisSensorCountStates"
  :args ((pid pid))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 144 "GetAccelerometerFsr"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 145 "SetAccelerometerFsr"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 146 "GetAccelerometerOdr"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 147 "SetAccelerometerOdr"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 148 "GetGyroscopeFsr"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 149 "SetGyroscopeFsr"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 150 "GetGyroscopeOdr"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 151 "SetGyroscopeOdr"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 152 "GetWhoAmI"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 160 "Cmd160"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 161 "Cmd161"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 162 "Cmd162"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 170 "Cmd170"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 171 "Cmd171"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 172 "Cmd172"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 201 "ActivateFirmwareUpdate"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 202 "DeactivateFirmwareUpdate"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 203 "StartFirmwareUpdate"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 204 "GetFirmwareUpdateStage"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 205 "GetFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 206 "GetDestinationFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 207 "DiscardFirmwareInfoCacheForRevert"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 208 "StartFirmwareUpdateForRevert"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 209 "GetAvailableFirmwareVersionForRevert"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 210 "IsFirmwareUpdatingDevice"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 211 "StartFirmwareUpdateIndividual"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 212 "GetDetailFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 213 "GetFirmwareVersionStringForDevMenu"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1d 1)))
  (sysh-zero-out out-raw 29) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 214 "GetDestinationFirmwareVersionStringForDevMenu"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1d 1)))
  (sysh-zero-out out-raw 29) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 215 "SetUsbFirmwareForceUpdateEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 216 "SetAllKuinaDevicesToFirmwareUpdateMode"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 217 "StartFirmwareUpdateFromImageSet"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 221 "UpdateControllerColor"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 222 "ConnectUsbPadsAsync"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 223 "DisconnectUsbPadsAsync"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 224 "UpdateDesignInfo"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 225 "GetUniquePadDriverState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 226 "GetSixAxisSensorDriverStates"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 227 "GetRxPacketHistory"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 228 "AcquireOperationEventHandle"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 0 out-handle0))

(defipc-command "nn::hid::IHidDebugServer" 229 "ReadSerialFlash"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 230 "WriteSerialFlash"
  :args ((in-raw (bytes #x20 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 231 "GetOperationResult"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 232 "EnableShipmentMode"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 233 "ClearPairingInfo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 234 "GetUniquePadDeviceTypeSetInternal"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 235 "EnableAnalogStickPower"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 236 "RequestKuinaUartClockCal"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 237 "GetKuinaUartClockCal"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 238 "SetKuinaUartClockTrim"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 239 "KuinaLoopbackTest"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 240 "RequestBatteryVoltage"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 241 "GetBatteryVoltage"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 242 "GetUniquePadPowerInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 243 "RebootUniquePad"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 244 "RequestKuinaFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 245 "GetKuinaFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 246 "GetVidPid"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 247 "GetAnalogStickCalibrationValue"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 248 "GetUniquePadIdsFull"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 249 "ConnectUniquePad"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 250 "IsVirtual"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 251 "GetAnalogStickModuleParam"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 252 "Cmd252"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 253 "ClearStorageForShipment"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 254 "Cmd254"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 255 "Cmd255"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 256 "Cmd256"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 261 "UpdateDesignInfo12"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 266 "GetUniquePadButtonCount"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 267 "SetAnalogStickCalibration"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 268 "ResetAnalogStickCalibration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 323 "UnsetAllAutoPilotVirtualPadState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 324 "AttachHdlsWorkBuffer"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 325 "ReleaseHdlsWorkBuffer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 326 "DumpHdlsNpadAssignmentState"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 327 "DumpHdlsStates"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 328 "ApplyHdlsNpadAssignmentState"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 329 "ApplyHdlsStateList"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 330 "AttachHdlsVirtualDevice"
  :args ((in-raw (bytes #x14 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 331 "DetachHdlsVirtualDevice"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 332 "SetHdlsState"
  :args ((in-raw (bytes #x48 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 350 "AddRegisteredDevice"
  :args ((in-raw (bytes #x58 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 400 "DisableExternalMcuOnNxDevice"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 401 "DisableRailDeviceFiltering"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 402 "EnableWiredPairing"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 403 "EnableShipmentModeAutoClear"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 404 "SetRailEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 500 "SetFactoryInt"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 501 "IsFactoryBootEnabled"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 550 "SetAnalogStickModelDataTemporarily"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 551 "GetAnalogStickModelData"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x2a 2)))
  (sysh-zero-out out-raw 42) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 552 "ResetAnalogStickModelData"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 600 "ConvertPadState"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 601 "IsButtonConfigSupported"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 602 "IsButtonConfigEmbeddedSupported"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 603 "DeleteButtonConfig"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 604 "DeleteButtonConfigEmbedded"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 605 "SetButtonConfigEnabled"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 606 "SetButtonConfigEmbeddedEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-14* (wr8 in-raw)) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 607 "IsButtonConfigEnabled"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 608 "IsButtonConfigEmbeddedEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-14*) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 609 "SetButtonConfigEmbedded"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 610 "SetButtonConfigFull"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 611 "SetButtonConfigLeft"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 612 "SetButtonConfigRight"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 613 "GetButtonConfigEmbedded"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 614 "GetButtonConfigFull"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 615 "GetButtonConfigLeft"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 616 "GetButtonConfigRight"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 617 "Cmd617"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 618 "Cmd618"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 619 "Cmd619"
  :args ((in-raw (bytes #x11 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 620 "Cmd620"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 621 "Cmd621"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 622 "Cmd622"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 650 "AddButtonPlayData"
  :args ((in-raw (bytes #x70 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 651 "StartButtonPlayData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 652 "StopButtonPlayData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 700 "GetRailAttachEventCount"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 2000 "DeactivateDigitizer"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 2001 "SetDigitizerAutoPilotState"
  :args ((in-raw (bytes #x44 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 2002 "UnsetDigitizerAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 3000 "ReloadFirmwareDebugSettings"
  rc-ok)

(defipc-command "nn::hid::IHidServer" 22 "AddMouseWheelDelta"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 26 "ActivateDebugMouse"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 41 "ReleaseXpadIdEventHandle"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 84 "EnableSixAxisSensorUnalteredPassthrough"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 85 "IsSixAxisSensorUnalteredPassthroughEnabled"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 86 "StoreSixAxisSensorCalibrationParameter"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 87 "LoadSixAxisSensorCalibrationParameter"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 88 "GetSixAxisSensorIcInformation"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 89 "ResetIsSixAxisSensorDeviceNewlyAssigned"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 92 "SetGestureOutputRanges"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 137 "SetNpadGcAnalogStick8bitRawValue"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 138 "SetSceneIdForPrivateApp"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *si-kv-15* (wr64 in-raw)) rc-ok)

(defipc-command "nn::hid::IHidServer" 139 "GetSceneIdForPrivateApp"
  :args ((pid pid))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-15*) rc-ok)

(defipc-command "nn::hid::IHidServer" 213 "SendVibrationValueInMode"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 220 "IsOunceVibrationDeviceMounted"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 311 "ForceActivateConsoleSixAxisSensor"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 312 "ForceDeactivateConsoleSixAxisSensor"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 320 "EnableNpadImu"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 321 "DisableNpadImu"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 401 "EnableUsbFullKeyController"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 402 "IsUsbFullKeyControllerConnected"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 403 "HasBattery"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 404 "HasLeftRightBattery"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidServer" 405 "GetNpadInterfaceType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 406 "GetNpadLeftRightInterfaceType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidServer" 407 "GetNpadOfHighestBatteryLevel"
  :args ((pid pid))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidServer" 550 "GetGlGrButtonConfigState"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidServer" 1005 "EnableNxTouchScreenEmulationForTouchEnter"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 2000 "ActivateDigitizer"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3000 "GetDebugPadGenericPadMap"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 3001 "SetDebugPadGenericPadMap"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3002 "ResetDebugPadGenericPadMap"
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3003 "GetDebugPadKeyboardMap"
  :outs ((out-raw (bytes #x38 8)))
  (sysh-zero-out out-raw 56) rc-ok)

(defipc-command "nn::hid::IHidServer" 3004 "SetDebugPadKeyboardMap"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3005 "ResetDebugPadKeyboardMap"
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3006 "GetFullKeyGenericPadMap"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 3007 "SetFullKeyGenericPadMap"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3008 "ResetFullKeyGenericPadMap"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3009 "GetFullKeyKeyboardMap"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::hid::IHidServer" 3010 "SetFullKeyKeyboardMap"
  :args ((in-raw (bytes #x44 4)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3011 "ResetFullKeyKeyboardMap"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3012 "GetDebugPadGenericPadMap_3012"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 3013 "SetDebugPadGenericPadMap_3013"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3014 "GetDebugPadKeyboardMap_3014"
  :outs ((out-raw (bytes #x68 8)))
  (sysh-zero-out out-raw 104) rc-ok)

(defipc-command "nn::hid::IHidServer" 3015 "SetDebugPadKeyboardMap_3015"
  :args ((in-raw (bytes #x68 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3142 "RestrictNmousePointer"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3143 "Cmd3143"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

;;;; ---- nn::hid::IHidSystemServer (hid:sys, promoted Switch 1 commands, UNVERIFIED) ----

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((e (os.horizon.ipc::iface-entry "nn::hid::IHidSystemServer")))
    (unless (getf (second e) :prefix)
      (setf (second e) (copy-list (second e))
            (getf (second e) :prefix) "hidsys"))))

(defipc-command "nn::hid::IHidSystemServer" 31 "SendKeyboardLockKeyEvent_2"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 32 "SetSystemKeyboardState"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 33 "UnsetSystemKeyboardState"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 101 "AcquireHomeButtonEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 1 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 111 "ActivateHomeButton"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 121 "AcquireSleepButtonEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 2 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 131 "ActivateSleepButton"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 141 "AcquireCaptureButtonEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 3 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 151 "ActivateCaptureButton"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 161 "GetPlatformConfig"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 210 "AcquireNfcDeviceUpdateEventHandle"
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 4 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 211 "GetNpadsWithNfc"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 212 "AcquireNfcActivateEventHandle"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 5 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 213 "ActivateNfc"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 215 "IsNfcActivated"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 216 "GetAbstractedPadIdForNpadWithNfc"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 217 "SetNfcEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy) (out-handle1 copy))
  (sysh-events out-handle0 out-handle1))

(defipc-command "nn::hid::IHidSystemServer" 218 "GetNfcInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x32))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 219 "StartNfcDiscovery"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 220 "StopNfcDiscovery"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 221 "StartNtagRead"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 222 "StartNtagWrite"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 223 "SendNfcRawData"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 224 "RegisterMifareKey"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 225 "ClearMifareKey"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 226 "StartMifareRead"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 227 "StartMifareWrite"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 230 "AcquireIrSensorEventHandle"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 6 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 231 "ActivateIrSensor"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 232 "GetIrSensorState"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 233 "GetXcdHandleForNpadWithIrSensor"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 234 "GetNpadJoyHoldType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *hid-hold*) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 241 "GetDataFormat"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 242 "SetDataFormat"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 243 "GetMcuState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 244 "SetMcuState"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 245 "GetMcuVersionForNfc"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 246 "CheckNfcDevicePower"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 247 "SetMcuStateImmediate"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 301 "ActivateNpadSystem"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 303 "ApplyNpadSystemCommonPolicy"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 304 "EnableAssigningSingleOnSlSrPress"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 305 "DisableAssigningSingleOnSlSrPress"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 306 "GetLastActiveNpad"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (= *am-docked* 0) npad-handheld 0)) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 307 "GetNpadSystemExtStyle"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (let ((e (hid-entry (wr32 in-raw)))) (declare (type (unsigned-byte 32) e)) (out-put out-raw 8 (if (< e hid-entries) (aref *hid-style* e) 0)) (out-put (+ out-raw 8) 8 0)) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 308 "ApplyNpadSystemCommonPolicyFull"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 309 "GetNpadFullKeyGripColor"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 4 hid-body-color) (out-put (+ out-raw 4) 4 hid-button-color) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 310 "GetMaskedSupportedNpadStyleSet"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *hid-styles-ok*) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 311 "SetNpadPlayerLedBlinkingDevice"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 312 "SetSupportedNpadStyleSetAll"
  :args ((pid pid))
  (setq *hid-styles-ok* style-all) (hid-layout) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 313 "GetNpadCaptureButtonAssignment"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 314 "GetAppletFooterUiType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (let ((e (hid-entry (wr32 in-raw)))) (declare (type (unsigned-byte 32) e)) (out-put out-raw 1 (if (= e 8) 1 (if (< e hid-entries) 2 0)))) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 315 "GetAppletDetailedUiType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((e (hid-entry (wr32 in-raw)))) (declare (type (unsigned-byte 32) e)) (out-put out-raw 4 (if (= e 8) 1 (if (< e hid-entries) 2 0)))) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 316 "GetNpadInterfaceType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (let ((e (hid-entry (wr32 in-raw)))) (declare (type (unsigned-byte 32) e)) (out-put out-raw 1 (if (= e 8) 2 1))) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 317 "GetNpadLeftRightInterfaceType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 1 2) (out-put (+ out-raw 1) 1 2) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 318 "HasBattery"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 319 "HasLeftRightBattery"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 1 1) (out-put (+ out-raw 1) 1 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 321 "GetUniquePadsFromNpad"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 322 "SetNpadSystemExtStateEnabled"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 323 "GetLastActiveUniquePad"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 324 "GetUniquePadButtonSet"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 325 "GetUniquePadColor"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 326 "GetUniquePadAppletDetailedUiType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 327 "GetAbstractedPadIdDataFromNpad"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 328 "AttachAbstractedPadToNpad"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 329 "DetachAbstractedPadAll"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 330 "CheckAbstractedPadConnection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 332 "ConvertAppletDetailedUiTypeFromPlayReportType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 333 "SetNpadUserSpgApplet"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 334 "AcquireUniquePadButtonStateChangedEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 7 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 500 "SetAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 501 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 502 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 503 "EnableAppletToGetInput"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 504 "SetAruidValidForVibration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 505 "EnableAppletToGetSixAxisSensor"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 506 "EnableAppletToGetPadInput"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 507 "EnableAppletToGetTouchScreen"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 510 "SetVibrationMasterVolume"
  :args ((in-raw (bytes #x4 4)))
  (setq *hid-sys-vib-vol* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 511 "GetVibrationMasterVolume"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *hid-sys-vib-vol*) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 512 "BeginPermitVibrationSession"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 513 "EndPermitVibrationSession"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 514 "SendVibrationNotificationPattern"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 520 "EnableHandheldHids"
  (setq *hid-sys-handheld-on* 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 521 "DisableHandheldHids"
  (setq *hid-sys-handheld-on* 0) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 522 "SetJoyConRailEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *hid-sys-rail-on* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 523 "IsJoyConRailEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *hid-sys-rail-on*) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 524 "IsHandheldHidsEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *hid-sys-handheld-on*) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 525 "IsJoyConAttachedOnAllRail"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (and (/= *hid-sys-handheld-on* 0) (= *am-docked* 0)) 1 0)) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 526 "IsInvertedControllerConnectedOnRail"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 540 "AcquirePlayReportControllerUsageUpdateEvent"
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 8 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 541 "GetPlayReportControllerUsages"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 542 "AcquirePlayReportRegisteredDeviceUpdateEvent"
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 9 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 544 "AcquireConnectionTriggerTimeoutEvent"
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 10 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 545 "SendConnectionTrigger"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 546 "AcquireDeviceRegisteredEventForControllerSupport"
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 11 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 547 "GetAllowedBluetoothLinksCount"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 548 "GetRegisteredDevices"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 549 "GetConnectableRegisteredDevices"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 551 "GetRegisteredDevicesForControllerSupport"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 700 "ActivateUniquePad"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 702 "AcquireUniquePadConnectionEventHandle"
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 12 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 703 "GetUniquePadIds"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 711 "AcquireUniquePadConnectionOnHandheldForNsEventHandle"
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 13 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 712 "GetUniquePadColor12"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x34 4)))
  (sysh-zero-out out-raw 52) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 751 "AcquireJoyDetachOnBluetoothOffEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 14 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 800 "ListSixAxisSensorHandles"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 801 "IsSixAxisSensorUserCalibrationSupported"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 802 "ResetSixAxisSensorCalibrationValues"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 803 "StartSixAxisSensorUserCalibration"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 804 "CancelSixAxisSensorUserCalibration"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 805 "GetUniquePadBluetoothAddress"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 806 "DisconnectUniquePad"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 807 "GetUniquePadType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 808 "GetUniquePadInterface"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 809 "GetUniquePadSerialNumber"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 810 "GetUniquePadControllerNumber"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 811 "GetSixAxisSensorUserCalibrationStage"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 812 "GetConsoleUniqueSixAxisSensorHandle"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 813 "GetDeviceType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 821 "StartAnalogStickManualCalibration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 822 "RetryCurrentAnalogStickManualCalibrationStage"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 823 "CancelAnalogStickManualCalibration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 824 "ResetAnalogStickManualCalibration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 825 "GetAnalogStickState"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 826 "GetAnalogStickManualCalibrationStage"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 827 "IsAnalogStickButtonPressed"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 828 "IsAnalogStickInReleasePosition"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 829 "IsAnalogStickInCircumference"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 830 "SetNotificationLedPattern"
  :args ((in-raw (bytes #x50 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 831 "SetNotificationLedPatternWithTimeout"
  :args ((in-raw (bytes #x58 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 832 "PrepareHidsForNotificationWake"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 850 "IsUsbFullKeyControllerEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *hid-sys-usb-fk*) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 851 "EnableUsbFullKeyController"
  :args ((in-raw (bytes #x1 1)))
  (setq *hid-sys-usb-fk* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 852 "IsUsbConnected"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 870 "IsHandheldButtonPressedOnConsoleMode"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1000 "InitializeFirmwareUpdate"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1001 "GetFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1002 "GetAvailableFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1003 "IsFirmwareUpdateAvailable"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1004 "CheckFirmwareUpdateRequired"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1005 "StartFirmwareUpdate"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1006 "AbortFirmwareUpdate"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1007 "GetFirmwareUpdateState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1008 "ActivateAudioControl"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1009 "AcquireAudioControlEventHandle"
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 15 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 1010 "GetAudioControlStates"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1011 "DeactivateAudioControl"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1012 "GetFirmwareVersionStringForUserSupportPage"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1D 1)))
  (sysh-zero-out out-raw 29) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1050 "IsSixAxisSensorAccurateUserCalibrationSupported"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1051 "StartSixAxisSensorAccurateUserCalibration"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1052 "CancelSixAxisSensorAccurateUserCalibration"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1053 "GetSixAxisSensorAccurateUserCalibrationState"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1100 "GetHidbusSystemServiceObject"
  :out-objects ((out-obj0 "nn::hidbus::IHidbusSystemServer"))
  (sysmisc-give out-obj0 "nn::hidbus::IHidbusSystemServer"))

(defipc-command "nn::hid::IHidSystemServer" 1120 "SetFirmwareHotfixUpdateSkipEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1131 "FinalizeUsbFirmwareUpdate"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1132 "CheckUsbFirmwareUpdateRequired"
  :args ((pid pid))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1133 "StartUsbFirmwareUpdate"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1134 "GetUsbFirmwareUpdateState"
  :args ((pid pid))
  :outs ((out-raw (bytes #xC 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1135 "InitializeUsbFirmwareUpdateWithoutMemory"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1150 "SetTouchScreenMagnification"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1151 "GetTouchScreenFirmwareVersion"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1152 "SetTouchScreenDefaultConfiguration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1153 "GetTouchScreenDefaultConfiguration"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1154 "IsFirmwareAvailableForNotification"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1155 "SetForceHandheldStyleVibration"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1156 "SendConnectionTriggerWithoutTimeoutEvent"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1157 "CancelConnectionTrigger"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1158 "SetConnectionLimitForSplay"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1159 "ClearConnectionLimitForSplay"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1250 "IsCustomButtonConfigSupported"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1251 "IsDefaultButtonConfigEmbedded"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1252 "IsDefaultButtonConfigFull"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1253 "IsDefaultButtonConfigLeft"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1254 "IsDefaultButtonConfigRight"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1255 "IsButtonConfigStorageEmbeddedEmpty"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1256 "IsButtonConfigStorageFullEmpty"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1257 "IsButtonConfigStorageLeftEmpty"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1258 "IsButtonConfigStorageRightEmpty"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1267 "DeleteButtonConfigStorageEmbedded"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1268 "DeleteButtonConfigStorageFull"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1269 "DeleteButtonConfigStorageLeft"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1270 "DeleteButtonConfigStorageRight"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1271 "IsUsingCustomButtonConfig"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1272 "IsAnyCustomButtonConfigEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1273 "SetAllCustomButtonConfigEnabled"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1274 "SetDefaultButtonConfig"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1275 "SetAllDefaultButtonConfig"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1276 "SetHidButtonConfigEmbedded"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1277 "SetHidButtonConfigFull"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1278 "SetHidButtonConfigLeft"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1279 "SetHidButtonConfigRight"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1280 "GetHidButtonConfigEmbedded"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1281 "GetHidButtonConfigFull"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1282 "GetHidButtonConfigLeft"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1283 "GetHidButtonConfigRight"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1284 "GetButtonConfigStorageEmbedded"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16) (buf1 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1285 "GetButtonConfigStorageFull"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16) (buf1 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1286 "GetButtonConfigStorageLeft"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16) (buf1 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1287 "GetButtonConfigStorageRight"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16) (buf1 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1288 "SetButtonConfigStorageEmbedded"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x15) (buf1 #x19))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1289 "SetButtonConfigStorageFull"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x15) (buf1 #x19))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1290 "SetButtonConfigStorageLeft"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x15) (buf1 #x19))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1291 "SetButtonConfigStorageRight"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x15) (buf1 #x19))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1308 "SetButtonConfigVisible"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1309 "IsButtonConfigVisible"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1320 "WakeTouchScreenUp"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1321 "PutTouchScreenToSleep"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1322 "AcquireTouchScreenAsyncWakeCompletedEvent"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 16 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 1323 "StartTouchScreenAutoTuneForSystemSettings"
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1324 "AcquireTouchScreenAutoTuneCompletedEvent"
  :out-handles ((out-handle0 copy))
  (svc-give-event-slot *hid-ev-slots* 17 out-handle0))

(defipc-command "nn::hid::IHidSystemServer" 1325 "IsTouchScreenAutoTuneRequiredForRepairProviderReplacement"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1326 "SetTouchScreenOffset"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidSystemServer" 1420 "GetAppletResourceProperty"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #xC 4)))
  (sysh-zero-out out-raw 12) rc-ok)
