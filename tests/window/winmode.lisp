;;;; winmode.lisp - sizing a window that follows the console's output mode (src/lib/window.lisp), evaluated and lowered.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Checks WINDOW-MODE-SIZE (small modes enlarged by the largest whole number of lines up to about two thirds
;;;; of the display's usable height in the mode's aspect, large modes kept or clamped to the display, portrait
;;;; displays, unknown display, zero aspect) and WINDOW-FOLLOW-STEP (initial enlargement, user resize leaving
;;;; same-shape modes alone, shape change resizing again, double mode before pump, fullscreen toggle, high-DPI
;;;; 1-pixel rounding, and follow=0 / offscreen / fullscreen suppression).

(in-package :lib)

(defun wm-pack (w h)
  (declare (type u32 w h))
  (logior (ldb (byte 16 0) w) (ash (ldb (byte 16 0) h) 16)))

(defun wm-size-say (label got want)
  (declare (type string label) (type u32 got want))
  (host-write-string (if (= got want) "ok " "FAIL "))
  (host-write-string label)
  (unless (= got want)
    (host-write-string ": got ")
    (host-write-udec (ldb (byte 16 0) got))
    (host-write-string "x")
    (host-write-udec (ldb (byte 16 16) got))
    (host-write-string ", want ")
    (host-write-udec (ldb (byte 16 0) want))
    (host-write-string "x")
    (host-write-udec (ldb (byte 16 16) want)))
  (host-newline)
  (if (= got want) 0 1))

(defun wm-step-apply (w h aw ah dw dh flags)
  "run WINDOW-FOLLOW-STEP against the current window state and, when non-zero, ask WANT-FIT"
  (declare (type u32 w h aw ah dw dh flags))
  (let ((sz (window-follow-step w h aw ah dw dh (host-win-get 0 win-size)
                                (host-win-get 0 win-resizes) (host-win-get 0 win-mode) flags)))
    (declare (type u32 sz))
    (when (/= sz 0)
      (host-win-want 0 win-want-fit sz))
    sz))

(define-entry main "main" ()
  (let ((fails 0))
    (declare (type u32 fails))
    ;; host-win-get extensions (none backend / reference)
    (setq fails (+ fails (wm-size-say "win-display default 0" (host-win-get 0 win-display) 0)))
    (setq fails (+ fails (wm-size-say "win-screens default 1" (host-win-get 0 win-screens) 1)))

    ;; WINDOW-MODE-SIZE: small modes enlarged in display aspect
    (setq fails (+ fails (wm-size-say "240p 4:3 on 1080p -> 960x720 (3x)"
                                      (window-mode-size 256 240 4 3 1920 1080) (wm-pack 960 720))))
    (setq fails (+ fails (wm-size-say "240p 4:3 on 1080p Win10 work area -> 960x720 (3x)"
                                      (window-mode-size 256 240 4 3 1920 1040) (wm-pack 960 720))))
    (setq fails (+ fails (wm-size-say "240p 4:3 on 1080p Win11 work area -> 960x720 (3x)"
                                      (window-mode-size 256 240 4 3 1920 1032) (wm-pack 960 720))))
    (setq fails (+ fails (wm-size-say "256x240 128:105 on 1080p -> 878x720 (3x)"
                                      (window-mode-size 256 240 128 105 1920 1080) (wm-pack 878 720))))
    (setq fails (+ fails (wm-size-say "256x240 PAL on 1080p -> 1065x720 (3x)"
                                      (window-mode-size 256 240 (* 16 2950000) (* 15 2128137) 1920 1080)
                                      (wm-pack 1065 720))))
    (setq fails (+ fails (wm-size-say "160x144 10:9 on 1080p -> 800x720 (5x)"
                                      (window-mode-size 160 144 10 9 1920 1080) (wm-pack 800 720))))
    (setq fails (+ fails (wm-size-say "240x160 240:160 on 1080p -> 960x640 (4x)"
                                      (window-mode-size 240 160 240 160 1920 1080) (wm-pack 960 640))))
    (setq fails (+ fails (wm-size-say "320x224 4:3 on 1080p -> 896x672 (3x)"
                                      (window-mode-size 320 224 4 3 1920 1080) (wm-pack 896 672))))
    (setq fails (+ fails (wm-size-say "224x256 3:4 on 1080p -> 384x512 (2x)"
                                      (window-mode-size 224 256 3 4 1920 1080) (wm-pack 384 512))))
    (setq fails (+ fails (wm-size-say "240p 4:3 on 4K -> 1920x1440 (6x)"
                                      (window-mode-size 256 240 4 3 3840 2160) (wm-pack 1920 1440))))
    (setq fails (+ fails (wm-size-say "240p 4:3 on portrait 1080x1920 -> 960x720 (width-capped 3x)"
                                      (window-mode-size 256 240 4 3 1080 1920) (wm-pack 960 720))))

    ;; large modes stay as they are, or clamp preserving aspect
    (setq fails (+ fails (wm-size-say "640x480 4:3 on 1080p stays 640x480"
                                      (window-mode-size 640 480 4 3 1920 1080) (wm-pack 640 480))))
    (setq fails (+ fails (wm-size-say "1280x720 16:9 on 1080p stays 1280x720"
                                      (window-mode-size 1280 720 16 9 1920 1080) (wm-pack 1280 720))))
    (setq fails (+ fails (wm-size-say "1920x1080 16:9 on 1080p stays 1920x1080"
                                      (window-mode-size 1920 1080 16 9 1920 1080) (wm-pack 1920 1080))))
    (setq fails (+ fails (wm-size-say "1920x1080 16:9 on 1920x1040 clamps to 1849x1040"
                                      (window-mode-size 1920 1080 16 9 1920 1040) (wm-pack 1849 1040))))
    (setq fails (+ fails (wm-size-say "1920x1080 16:9 on 1366x768 clamps to 1365x768"
                                      (window-mode-size 1920 1080 16 9 1366 768) (wm-pack 1365 768))))
    (setq fails (+ fails (wm-size-say "1920x1080 16:9 on 1280x1024 clamps to 1280x720"
                                      (window-mode-size 1920 1080 16 9 1280 1024) (wm-pack 1280 720))))
    (setq fails (+ fails (wm-size-say "unknown display keeps 1x aspect 320x240"
                                      (window-mode-size 256 240 4 3 0 0) (wm-pack 320 240))))
    (setq fails (+ fails (wm-size-say "zero aspect uses picture shape"
                                      (window-mode-size 640 480 0 0 1920 1080) (wm-pack 640 480))))
    (setq fails (+ fails (wm-size-say "degenerate 0 height -> 0"
                                      (window-mode-size 256 0 4 3 1920 1080) 0)))

    ;; WINDOW-FOLLOW-STEP: initial enlargement, pump, user drag, same shape vs new shape
    (host-win-inject win-ev-resize (wm-pack 256 240) 5000000000001)
    (host-win-pump)
    (window-follow-init 1)
    (setq fails (+ fails (wm-size-say "first mode asks 960x720"
                                      (wm-step-apply 256 240 4 3 1920 1080 win-open) (wm-pack 960 720))))
    ;; second mode before pump still sees 256x240 with same resize count: not a user pull
    (setq fails (+ fails (wm-size-say "pre-pump mode change not misread as user pull"
                                      (wm-step-apply 320 240 4 3 1920 1080 win-open) (wm-pack 960 720))))
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "pump applied 960x720"
                                      (host-win-get 0 win-size) (wm-pack 960 720))))
    ;; fullscreen toggle and back without user pull
    (host-win-want 0 win-want-mode win-borderless)
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "fullscreen suppresses resize"
                                      (wm-step-apply 640 480 4 3 1920 1080 win-open) 0)))
    (host-win-want 0 win-want-mode win-windowed)
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "windowed restored to 960x720"
                                      (host-win-get 0 win-size) (wm-pack 960 720))))
    ;; 1-pixel DPI rounding jitter is not a user pull
    (host-win-inject win-ev-resize (wm-pack 961 720) 5000000000002)
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "1px rounding jitter still follows mode to 640x480"
                                      (wm-step-apply 640 480 4 3 1920 1080 win-open) (wm-pack 640 480))))
    (host-win-pump)
    ;; user drags window to 1200x900
    (host-win-inject win-ev-resize (wm-pack 1200 900) 5000000000003)
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "user pulled: same-shape 320x240 4:3 leaves size alone"
                                      (wm-step-apply 320 240 4 3 1920 1080 win-open) 0)))
    (setq fails (+ fails (wm-size-say "user pulled: same-shape 768x576 4:3 leaves size alone"
                                      (wm-step-apply 768 576 4 3 1920 1080 win-open) 0)))
    (setq fails (+ fails (wm-size-say "window stayed at 1200x900"
                                      (host-win-get 0 win-size) (wm-pack 1200 900))))
    ;; new mode of a different shape (16:9) resizes again
    (setq fails (+ fails (wm-size-say "user pulled: different shape 1280x720 16:9 resizes"
                                      (wm-step-apply 1280 720 16 9 1920 1080 win-open) (wm-pack 1280 720))))
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "window resized to 1280x720"
                                      (host-win-get 0 win-size) (wm-pack 1280 720))))

    ;; HiDPI: 4K @ 200% (scale_q16 = 131072 -> logical 1920x1080 display) round-trips without tripping pulled
    (host-win-inject win-ev-scale 131072 5000000000004)
    (host-win-pump)
    (window-follow-init 1)
    (setq fails (+ fails (wm-size-say "hidpi 2x: 240p 4:3 on logical 1920x1080 asks 960x720"
                                      (wm-step-apply 256 240 4 3 1920 1080 win-open) (wm-pack 960 720))))
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "hidpi 2x: logical win-size is 960x720"
                                      (host-win-get 0 win-size) (wm-pack 960 720))))
    (setq fails (+ fails (wm-size-say "hidpi 2x: physical win-pixels is 1920x1440"
                                      (host-win-get 0 win-pixels) (wm-pack 1920 1440))))
    (setq fails (+ fails (wm-size-say "hidpi 2x: same-shape 640x480 still follows (not pulled)"
                                      (wm-step-apply 640 480 4 3 1920 1080 win-open) (wm-pack 640 480))))
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "hidpi 2x: logical win-size is 640x480"
                                      (host-win-get 0 win-size) (wm-pack 640 480))))

    ;; HiDPI: 150% (scale_q16 = 98304 -> 4K logical 2560x1440, plus odd PAL width 1065x720) round-trips cleanly
    (host-win-inject win-ev-scale 98304 5000000000005)
    (host-win-pump)
    (window-follow-init 1)
    (setq fails (+ fails (wm-size-say "hidpi 1.5x: 240p 4:3 on logical 2560x1440 asks 1280x960"
                                      (wm-step-apply 256 240 4 3 2560 1440 win-open) (wm-pack 1280 960))))
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "hidpi 1.5x: logical win-size is 1280x960"
                                      (host-win-get 0 win-size) (wm-pack 1280 960))))
    (setq fails (+ fails (wm-size-say "hidpi 1.5x: physical win-pixels is 1920x1440"
                                      (host-win-get 0 win-pixels) (wm-pack 1920 1440))))
    (setq fails (+ fails (wm-size-say "hidpi 1.5x: same-shape 800x600 still follows (not pulled)"
                                      (wm-step-apply 800 600 4 3 2560 1440 win-open) (wm-pack 800 600))))
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "hidpi 1.5x: PAL odd width 1065x720 asks 1065x720"
                                      (wm-step-apply 256 240 (* 16 2950000) (* 15 2128137) 1920 1080 win-open)
                                      (wm-pack 1065 720))))
    (host-win-pump)
    (setq fails (+ fails (wm-size-say "hidpi 1.5x: PAL odd width round-trips logical 1065x720"
                                      (host-win-get 0 win-size) (wm-pack 1065 720))))
    (setq fails (+ fails (wm-size-say "hidpi 1.5x: PAL same-shape 480p still follows (not pulled)"
                                      (wm-step-apply 512 480 (* 16 2950000) (* 15 2128137) 1920 1080 win-open)
                                      (wm-pack 710 480))))
    (host-win-pump)
    (host-win-inject win-ev-scale 65536 5000000000006)
    (host-win-pump)

    ;; offscreen (win-open = 0) never resizes
    (setq fails (+ fails (wm-size-say "offscreen (win-open=0) never resizes"
                                      (wm-step-apply 256 240 4 3 1920 1080 0) 0)))

    ;; follow = 0 (--width, --height, --fullscreen, --headless, --deterministic) never resizes
    (window-follow-init 0)
    (setq fails (+ fails (wm-size-say "follow=0 never resizes"
                                      (wm-step-apply 256 240 4 3 1920 1080 win-open) 0)))
    (if (= fails 0) 0 1)))
