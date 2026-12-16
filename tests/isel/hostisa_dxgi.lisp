;;;; hostisa_dxgi.lisp - DXGI copy-vs-direct present pricing and vblank anchor solver tests (src/hostisa/gpu/dx12.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun assert-dxgi-choice (facts expected)
  (let ((got (hostisa-choose 'dx12 facts)))
    (unless (equal got expected)
      (error "dx12 choice mismatch for ~S: got ~S, expected ~S" facts got expected))))

;; 1. Unoccluded borderless Independent Flip + ALLOW_TEARING + GetFrameStatistics + waitable object
(assert-dxgi-choice '(:dxgi-flip :dxgi-independent-flip :dxgi-allow-tearing :dxgi-frame-stats :dxgi-waitable)
                    '((present independent-flip) (tearing allow-tearing) (anchor frame-stats) (wait waitable)))

;; 2. DWM-composed windowed flip-model with GetFrameStatistics
(assert-dxgi-choice '(:dxgi-flip :dxgi-frame-stats)
                    '((present dwm-flip) (tearing vsync) (anchor frame-stats) (wait fence-poll)))

;; 3. Flip-model missing GetFrameStatistics, falling back to D3DKMTWaitForVerticalBlankEvent
(assert-dxgi-choice '(:dxgi-flip :d3dkmt-vblank)
                    '((present dwm-flip) (tearing vsync) (anchor d3dkmt-vblank) (wait fence-poll)))

;; 4. Blt-model copy present with D3DKMTWaitForVerticalBlankEvent (GetFrameStatistics unsupported)
(assert-dxgi-choice '(:d3dkmt-vblank)
                    '((present blt-copy) (tearing vsync) (anchor d3dkmt-vblank) (wait fence-poll)))

;; 5. Floor: missing GetFrameStatistics and D3DKMT (pacing-only fallback, no vblank anchor)
(assert-dxgi-choice nil
                    '((present blt-copy) (tearing vsync) (anchor pace) (wait fence-poll)))

;; 6. Dynamic ranking: cheapest first across every choice
(assert-dxgi-choice :dynamic
                    '((present independent-flip dwm-flip blt-copy)
                      (tearing allow-tearing vsync)
                      (anchor frame-stats d3dkmt-vblank pace)
                      (wait waitable fence-poll)))

;; Emit C defines for the four canonical fact sets + :dynamic
(dolist (facts '((:dxgi-flip :dxgi-independent-flip :dxgi-allow-tearing :dxgi-frame-stats :dxgi-waitable)
                 (:dxgi-flip :dxgi-frame-stats)
                 (:d3dkmt-vblank)
                 nil
                 :dynamic))
  (hostisa-emit-choices 'dx12 facts))

;; Verify measured RTX 4090 cost rows (median and p99)
(dolist (spec '((execute-command-lists 42500 76300)
                (present-flip 154700 382400)
                (present-flip-independent 139300 391200)
                (present-flip-tearing 144900 1247100)
                (present-blt-discard 16449500 16967600)
                (present-blt-sequential 16428100 17141500)
                (present-blt-immediate 18100 157700)
                (get-frame-statistics 1200 2000)
                (poll-frame-stats 1200 2000)
                (wait-waitable 9300 32000)
                (wait-d3dkmt-vblank 15306600 15681900)))
  (destructuring-bind (cmd med p99) spec
    (let ((got-med (hostcmd-cpu 'dx12 cmd nil :cpu))
          (got-p99 (hostcmd-cpu 'dx12 cmd nil :p99)))
      (unless (and (= got-med med) (= got-p99 p99))
        (error "dx12 ~A cost mismatch: got (~D, ~D), expected (~D, ~D)"
               cmd got-med got-p99 med p99))
      (host-write-string (format nil "~A: med ~D ns, p99 ~D ns"
                                 (string-downcase (symbol-name cmd)) got-med got-p99))
      (host-newline))))

;; Frame scheduling: Flip-model with GetFrameStatistics (:fake DWM vs :real independent flip)
(defhostframe dx12-flip-6ms :isa dx12 :threads win32 :cpu x86-64 :refresh 16666900
  :steps ((guest :work 6000000 :jitter 500000)
          (mix :work 500000 :movable t)
          (call1 :cmd (dx12 execute-command-lists))
          (present :cmd (dx12 present-flip) :scanout t))
  :fibers ((machine :gpr 6 :mxcsr t :errno t :canary t :thread 0)
           (present-tail :gpr 2 :errno t :thread 0)))

(dolist (crtc '(:fake :real))
  (let ((all (hostisa-solve 'dx12-flip-6ms crtc)))
    (unless (eq (hs-anchor (first all)) :vblank)
      (error "dx12-flip-6ms (~A) expected :vblank anchor, got ~S" crtc (hs-anchor (first all))))
    (host-write-string (format nil "== dx12-flip-6ms (~A): ~D choices, best ~(~A ~A ~A~) lead ~A us"
                               (string-downcase (symbol-name crtc)) (length all)
                               (hs-anchor (first all)) (hs-mix (first all)) (hs-way (first all))
                               (hostisa-us (hs-lead (first all)))))
    (host-newline)))

(host-write-string "--- C kit") (host-newline)
(hostisa-emit-kit 'dx12-flip-6ms)
(host-write-string "--- C kit") (host-newline)

;; Frame scheduling: Missing GetFrameStatistics / blt-copy fallback (only :pace anchor available)
(defhostframe dx12-no-stats-6ms :isa dx12 :threads win32 :cpu x86-64 :refresh 16666900
  :scanout (:issue (execute-command-lists present-blt-immediate) :poll wait-pace-timer)
  :steps ((guest :work 6000000 :jitter 500000)
          (mix :work 500000 :movable t)
          (call1 :cmd (dx12 execute-command-lists))
          (present :cmd (dx12 present-blt-immediate) :scanout t))
  :fibers ((machine :gpr 6 :mxcsr t :errno t :canary t :thread 0)
           (present-tail :gpr 2 :errno t :thread 0)))

(let ((all (hostisa-solve 'dx12-no-stats-6ms :fake)))
  (unless (every (lambda (c) (eq (hs-anchor c) :pace)) all)
    (error "dx12-no-stats-6ms expected :pace-only anchors, got ~S" (mapcar #'hs-anchor all)))
  (host-write-string (format nil "== dx12-no-stats-6ms: ~D choices, best ~(~A ~A ~A~) latency ~A us"
                             (length all)
                             (hs-anchor (first all)) (hs-mix (first all)) (hs-way (first all))
                             (hostisa-us (hs-latency (first all)))))
  (host-newline))
