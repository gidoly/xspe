;;;; vblankhz.lisp - PS3 vertical blank rate override (--vblank-hz, issue #6674).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.lv2)

(hle-reset)
(sched-host-set 0)
(plat-set-vblank-hz 0)

;; Default paced mode: 59.94 Hz (16683 us per vblank) and 50 Hz (20000 us per vblank)
(check "default: *plat-vblank-hz* is 0" *plat-vblank-hz* 0)
(check "default 59.94 Hz: vblank 1" (vblank-time 1) 16683)
(check "default 59.94 Hz: vblank 2" (vblank-time 2) 33366)
(setq *gcm-vblank-handler* 1)
(check "default 59.94 Hz: plat-next-deadline" (plat-next-deadline) 16683)
(setq *sched-run-on* 1)
(check "default 59.94 Hz: os-slice-usec" (os-slice-usec) 16683)
(setq *sched-run-on* 0)

;; Switch video mode to 50 Hz (PAL 576): default vblank follows mode refresh rate
(video-system-set 5 1 2 2)
(video-reset)
(plat-reset)
(check "default 50 Hz: vblank 1" (vblank-time 1) 20000)
(check "default 50 Hz: plat-next-deadline" (plat-next-deadline) 20000)

;; Restore 1080p 59.94 Hz
(video-system-set 1 1 2 1)
(video-reset)
(plat-reset)

;; Override to 240 Hz (4x 60 Hz): 4166 us per vblank, 1000000 us for 240 vblanks
(plat-set-vblank-hz 240)
(check "240 Hz: *plat-vblank-hz*" *plat-vblank-hz* 240)
(check "240 Hz: vblank 1" (vblank-time 1) 4166)
(check "240 Hz: vblank 2" (vblank-time 2) 8333)
(check "240 Hz: vblank 240" (vblank-time 240) 1000000)
(check "240 Hz: plat-next-deadline" (plat-next-deadline) 4166)
(setq *sched-run-on* 1)
(check "240 Hz: os-slice-usec" (os-slice-usec) 4166)
(setq *sched-run-on* 0)

;; plat-reset preserves *plat-vblank-hz* (apply-options runs before hle-reset)
(plat-reset)
(check "plat-reset preserves *plat-vblank-hz*" *plat-vblank-hz* 240)
(check "after plat-reset: vblank 1 still 4166" (vblank-time 1) 4166)

;; plat-tick delivers vblanks at 240 Hz cadence
(clock-advance-to 4166)
(plat-tick)
(check "240 Hz tick at 4166 us: 1 vblank" *plat-vblanks* 1)
(check "240 Hz tick at 4166 us: next deadline 8333" (plat-next-deadline) 8333)
(clock-advance-to 8333)
(plat-tick)
(check "240 Hz tick at 8333 us: 2 vblanks" *plat-vblanks* 2)

;; Video mode refresh rate change under override keeps 240 Hz seamless
(plat-vblank-rate-change cell_video_out_refresh_rate_50hz)
(check "240 Hz after mode rate change: vblank 3" (vblank-time 3) 12500)

;; Mid-run override change re-anchors cleanly at *plat-vblanks* = 2 (8333 us)
(plat-set-vblank-hz 120)
(check "120 Hz mid-run: vblank 3 is 8333 + 8333" (vblank-time 3) 16666)

;; Restoring default (0) mid-run re-anchors cleanly back to 59.94 Hz
(plat-set-vblank-hz 0)
(check "restored 59.94 Hz mid-run: vblank 3 is 8333 + 16683" (vblank-time 3) 25016)
(setq *gcm-vblank-handler* 0)
