;;;; pace.lisp - frame pacing shared by the C menu (xmb.c, lowered via ui.c) and the Lisp menu (present.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;;; One rule for every menu back end (SDL 3, Win32 without SDL, X11, Wayland, Android, MS-DOS):
;;;
;;;   - A picture is drawn at most once a refresh of the display: vertical sync where the renderer has it
;;;     (VSYNC 1), else the display's refresh period as a clock (VSYNC 0).
;;;   - In front (+PACE-FRONT+), the wave moves at the display's rate, or half of it where the computer is
;;;     slow (PACE-IS-SLOW: a picture takes more than half a refresh period).
;;;   - Not in front (+PACE-BACK+), the wave moves at 30 pictures a second (or the display's rate if slower).
;;;   - Minimised or hidden (+PACE-MINIMISED+), no picture is drawn (-1).
;;;   - When nothing changed and no wave moves (ACTIVE 0, WAVE 0), no picture is drawn (-1), keeping the
;;;     "drawn on changes only" gain on slow computers.

(in-package :gui.ui)

(defconstant +pace-front+ 0)
(defconstant +pace-back+ 1)
(defconstant +pace-minimised+ 2)

(defconstant +pace-default-mhz+ 60000)
(defconstant +pace-min-mhz+ 10000)
(defconstant +pace-max-mhz+ 1000000)
(defconstant +pace-back-usec+ 33333)

(define-entry pace-refresh-usec "pace_refresh_usec" (refresh-mhz)
  "one refresh of a display at REFRESH-MHZ millihertz, in microseconds (60 Hz when unknown)"
  (declare (type (signed-byte 32) refresh-mhz))
  (let ((mhz (cond ((< refresh-mhz +pace-min-mhz+) +pace-default-mhz+)
                   ((> refresh-mhz +pace-max-mhz+) +pace-max-mhz+)
                   (t refresh-mhz))))
    (declare (type (signed-byte 32) mhz))
    (the (signed-byte 32) (floor 1000000000 mhz))))

(define-entry pace-is-slow "pace_is_slow" (draw-usec refresh-mhz)
  "1 when drawing a picture (DRAW-USEC us, excluding vsync wait) takes more than half a display refresh, else 0"
  (declare (type (signed-byte 32) draw-usec refresh-mhz))
  (the (signed-byte 32)
       (cond ((<= draw-usec 0) 0)
             ((> draw-usec 500000000) 1)
             ((> (* draw-usec 2) (pace-refresh-usec refresh-mhz)) 1)
             (t 0))))

(define-entry pace-min-gap-usec "pace_min_gap_usec" (refresh-mhz state vsync)
  "minimum gap in microseconds between active pictures, or -1 when the window is minimised"
  (declare (type (signed-byte 32) refresh-mhz state vsync))
  (the (signed-byte 32)
       (cond ((= state +pace-minimised+) -1)
             ((/= vsync 0) 0)
             (t (pace-refresh-usec refresh-mhz)))))

(define-entry pace-wave-gap-usec "pace_wave_gap_usec" (refresh-mhz state slow)
  "target gap in microseconds between idle wave pictures, or -1 when minimised"
  (declare (type (signed-byte 32) refresh-mhz state slow))
  (the (signed-byte 32)
       (if (= state +pace-minimised+)
           -1
           (let ((period (pace-refresh-usec refresh-mhz)))
             (declare (type (signed-byte 32) period))
             (cond ((= state +pace-back+)
                    (if (> +pace-back-usec+ period) +pace-back-usec+ period))
                   ((/= slow 0) (* period 2))
                   (t period))))))

(define-entry pace-step-gap-usec "pace_step_gap_usec" (refresh-mhz state slow vsync active wave)
  "required gap in microseconds since the last picture before drawing the next one, or -1 when no picture should be drawn"
  (declare (type (signed-byte 32) refresh-mhz state slow vsync active wave))
  (the (signed-byte 32)
       (cond ((= state +pace-minimised+) -1)
             ((/= active 0) (pace-min-gap-usec refresh-mhz state vsync))
             ((/= wave 0)
              (let ((wgap (pace-wave-gap-usec refresh-mhz state slow))
                    (period (pace-refresh-usec refresh-mhz)))
                (declare (type (signed-byte 32) wgap period))
                (if (/= vsync 0)
                    (if (> wgap period) (- wgap (floor period 2)) 0)
                    wgap)))
             (t -1))))
