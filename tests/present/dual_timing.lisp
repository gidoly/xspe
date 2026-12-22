;;;; dual_timing.lisp - regression tests for #3592 step 6 (per-unit GPU & CPU busy-time
;;;; measurement, EMA smoothing, budget-overflow detection, and capability-aware planner
;;;; selection across single-unit and dual-unit :present-sw + :present-vk paths).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Mock picture-only unit (implements :open and :picture, omits all :raster ops)
(defpackage :unit-pic-only
  (:use :cl :core)
  (:export #:present-open #:present-picture))

(in-package :unit-pic-only)

(defun present-open (width height mode)
  (declare (type u32 width height mode) (ignore width height mode))
  0)

(defun present-picture (width height)
  (declare (type u32 width height) (ignore width height))
  1)

;;; ---- test package --------------------------------------------------------------------------------

(defpackage :present-dual-timing-test
  (:use :cl :core :present))

(in-package :present-dual-timing-test)

(defun check (label got expected)
  (if (equal got expected)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, expected ~S" label got expected)))

;;; 1. Initial state & dual-unit binding metadata
(check "bound units are (:present-sw :present-vk)" *present-units* '(:present-sw :present-vk))
(check "present-unit-count = 2" (present-unit-count) 2)
(check "open family support mask = #b11" (present-family-support-mask +present-family-open+) 3)
(check "picture family support mask = #b11" (present-family-support-mask +present-family-picture+) 3)
(check "raster family support mask = #b11" (present-family-support-mask +present-family-raster+) 3)
(check "invalid family mask = 0" (present-family-support-mask 9) 0)
(check "default frame budget = 16666667 ns" (present-frame-budget-ns) +present-default-budget-ns+)
(check "timing disabled by default (zero overhead)" *present-timing-enabled* 0)
(check "initial unit 0 busy-ns = 0" (present-unit-busy-ns +present-unit-sw+) 0)
(check "initial unit 0 cpu-busy-ns = 0" (present-unit-cpu-busy-ns +present-unit-sw+) 0)
(check "initial unit 0 frame-count = 0" (present-unit-frame-count +present-unit-sw+) 0)
(check "initial unit 0 over-budget-count = 0" (present-unit-over-budget-count +present-unit-sw+) 0)

;;; 2. Per-unit GPU + CPU busy-time recording & EMA smoothing (alpha = 1/4)
;; Frame 1 seeds EMA directly (no cold-start bias)
(check "unit 0 frame 1 within budget"
       (present-record-unit-timing +present-unit-sw+ 8000000 2000000) 0)
(check "unit 0 frame 1 gpu EMA = 8000000" (present-unit-busy-ns +present-unit-sw+) 8000000)
(check "unit 0 frame 1 cpu EMA = 2000000" (present-unit-cpu-busy-ns +present-unit-sw+) 2000000)
(check "unit 0 frame 1 load-score = 8000000 + 2000000/4"
       (present-unit-load-score +present-unit-sw+) 8500000)
(check "unit 0 frame-count = 1" (present-unit-frame-count +present-unit-sw+) 1)

;; Frame 2 steps upward: gpu 8M + (12M - 8M)/4 = 9M, cpu 2M + (6M - 2M)/4 = 3M
(check "unit 0 frame 2 within budget"
       (present-record-unit-timing +present-unit-sw+ 12000000 6000000) 0)
(check "unit 0 frame 2 gpu EMA = 9000000" (present-unit-busy-ns +present-unit-sw+) 9000000)
(check "unit 0 frame 2 cpu EMA = 3000000" (present-unit-cpu-busy-ns +present-unit-sw+) 3000000)
(check "unit 0 frame 2 load-score = 9000000 + 3000000/4"
       (present-unit-load-score +present-unit-sw+) 9750000)

;; Frame 3 steps downward: gpu 9M - (9M - 5M)/4 = 8M, cpu 3M - (3M - 1M)/4 = 2.5M
(check "unit 0 frame 3 within budget"
       (present-record-unit-timing +present-unit-sw+ 5000000 1000000) 0)
(check "unit 0 frame 3 gpu EMA = 8000000" (present-unit-busy-ns +present-unit-sw+) 8000000)
(check "unit 0 frame 3 cpu EMA = 2500000" (present-unit-cpu-busy-ns +present-unit-sw+) 2500000)
(check "unit 0 last gpu = 5000000" (present-unit-gpu-last-ns +present-unit-sw+) 5000000)
(check "unit 0 last cpu = 1000000" (present-unit-cpu-last-ns +present-unit-sw+) 1000000)
(check "unit 0 total gpu = 25000000" (present-unit-gpu-total-ns +present-unit-sw+) 25000000)
(check "unit 0 total cpu = 9000000" (present-unit-cpu-total-ns +present-unit-sw+) 9000000)
(check "unit 0 frame-count = 3" (present-unit-frame-count +present-unit-sw+) 3)

;; GPU timestamp tick conversion on unit 1 (:present-vk)
(check "unit 1 gpu ticks (5000 - 1000) * 1000 ns = 4000000 ns"
       (present-record-gpu-ticks +present-unit-vk+ 1000 5000 1000 400000) 0)
(check "unit 1 gpu EMA = 4000000" (present-unit-busy-ns +present-unit-vk+) 4000000)
(check "unit 1 cpu EMA = 400000" (present-unit-cpu-busy-ns +present-unit-vk+) 400000)
(check "unit 1 load-score = 4000000 + 400000/4"
       (present-unit-load-score +present-unit-vk+) 4100000)
(check "unit 1 frame-count = 1" (present-unit-frame-count +present-unit-vk+) 1)

;;; 3. Budget-overflow detection & out-of-range unit safety
(present-set-frame-budget-ns 10000000)
(check "custom budget = 10000000" (present-frame-budget-ns) 10000000)
(check "exact budget boundary is not over budget"
       (present-record-unit-timing +present-unit-sw+ 10000000 5000000) 0)
(check "unit 0 over-budget-count still 0" (present-unit-over-budget-count +present-unit-sw+) 0)
(check "gpu > budget triggers over-budget"
       (present-record-unit-timing +present-unit-sw+ 12000000 1000000) 1)
(check "unit 0 over-budget-count = 1" (present-unit-over-budget-count +present-unit-sw+) 1)
(check "cpu > budget triggers over-budget"
       (present-record-unit-timing +present-unit-sw+ 1000000 15000000) 1)
(check "unit 0 over-budget-count = 2" (present-unit-over-budget-count +present-unit-sw+) 2)
(present-set-frame-budget-ns 0)
(check "budget = 0 disables over-budget detection"
       (present-record-unit-timing +present-unit-sw+ 50000000 50000000) 0)
(check "unit 0 over-budget-count unchanged at 2" (present-unit-over-budget-count +present-unit-sw+) 2)

;; Out-of-bounds unit index safety
(check "out-of-range record returns 0" (present-record-unit-timing 99 1000 1000) 0)
(check "out-of-range busy-ns = 0" (present-unit-busy-ns 99) 0)
(check "out-of-range cpu-busy-ns = 0" (present-unit-cpu-busy-ns 99) 0)
(check "out-of-range frame-count = 0" (present-unit-frame-count 99) 0)
(check "out-of-range over-budget-count = 0" (present-unit-over-budget-count 99) 0)
(check "out-of-range load-score = u64 max" (present-unit-load-score 99) #xFFFFFFFFFFFFFFFF)

;;; 4. Dual-unit planner selection (:present-sw vs :present-vk)
(present-timing-reset)
;; Case 4a: :present-vk faster than :present-sw
(present-record-unit-timing +present-unit-sw+ 12000000 2000000) ; score 12.5 ms
(present-record-unit-timing +present-unit-vk+ 3000000 400000)   ; score 3.1 ms
(check "choose fastest overall -> vk (1)"
       (present-choose-fastest-unit) +present-unit-vk+)
(check "choose fastest :raster -> vk (1)"
       (present-choose-fastest-unit :raster) +present-unit-vk+)
(check "choose fastest present-show-image -> vk (1)"
       (present-choose-fastest-unit 'present-show-image) +present-unit-vk+)

;; Case 4b: :present-sw MUCH faster than :present-vk, but lacks present-show-image
(present-timing-reset)
(present-record-unit-timing +present-unit-sw+ 1000000 200000)   ; score 1.05 ms
(present-record-unit-timing +present-unit-vk+ 14000000 2000000) ; score 14.5 ms
(check "choose fastest overall -> sw (0)"
       (present-choose-fastest-unit) +present-unit-sw+)
(check "choose fastest :picture -> sw (0)"
       (present-choose-fastest-unit :picture) +present-unit-sw+)
(check "choose fastest :raster -> sw (0)"
       (present-choose-fastest-unit :raster) +present-unit-sw+)
(check "choose fastest present-show-image skips faster unsupported sw -> vk (1)"
       (present-choose-fastest-unit 'present-show-image) +present-unit-vk+)
(check "present-select-fastest-unit present-show-image selects vk (1)"
       (present-select-fastest-unit 'present-show-image) +present-unit-vk+)
(check "active unit is now :present-vk" (present-active-unit-name) :present-vk)
(check "present-select-fastest-unit :raster selects faster sw (0)"
       (present-select-fastest-unit :raster) +present-unit-sw+)
(check "active unit is now :present-sw" (present-active-unit-name) :present-sw)

;; Case 4c: unsupported op across all units returns -1
(check "unsupported op returns -1"
       (present-choose-fastest-unit 'present-nonexistent-op) -1)

;; Case 4d: tie-breaking prefers lowest unit index (0)
(present-timing-reset)
(present-record-unit-timing +present-unit-sw+ 5000000 1000000)
(present-record-unit-timing +present-unit-vk+ 5000000 1000000)
(check "equal load scores tie-break to unit 0"
       (present-choose-fastest-unit :raster) +present-unit-sw+)

;;; 5. Single-unit paths & skipping faster unit lacking an entire op family (:raster)
(present-timing-reset)
(present-record-unit-timing 0 500000 100000)   ; unit 0 very fast (0.525 ms)
(present-record-unit-timing 1 8000000 1000000) ; unit 1 slower (8.25 ms)

;; Single-unit SW path
(check "single-unit (:present-sw) supports present-open -> 0"
       (present-choose-fastest-unit 'present-open '(:present-sw)) 0)
(check "single-unit (:present-sw) skips unsupported present-show-image -> -1"
       (present-choose-fastest-unit 'present-show-image '(:present-sw)) -1)
;; Single-unit VK path
(check "single-unit (:present-vk) supports present-show-image -> 0"
       (present-choose-fastest-unit 'present-show-image '(:present-vk)) 0)
;; Empty unit list
(check "empty unit list -> -1"
       (present-choose-fastest-unit :open nil) -1)
;; Static-Lisp mask core (single-unit & dual-unit)
(check "mask core single-unit eligible -> 0"
       (present-choose-fastest-unit-mask 1 1) 0)
(check "mask core single-unit ineligible -> -1"
       (present-choose-fastest-unit-mask 1 0) -1)
(check "mask core dual-unit skips faster unit 0 when bit 0 is clear -> 1"
       (present-choose-fastest-unit-mask 2 #b10) 1)

;; Op-family skipping: unit 0 (:unit-pic-only) is 15x faster than unit 1 (:present-vk),
;; supports :picture, but does NOT support :raster!
(check "faster :unit-pic-only wins for :picture -> 0"
       (present-choose-fastest-unit :picture '(:unit-pic-only :present-vk)) 0)
(check "faster :unit-pic-only skipped for unsupported :raster -> 1 (:present-vk)"
       (present-choose-fastest-unit :raster '(:unit-pic-only :present-vk)) 1)

;;; 6. Zero-overhead scoped timing hook (WITH-PRESENT-UNIT-TIMING) & PRESENT-TIMING-RESET
(present-timing-reset)
(present-timing-enable 0)
(check "disabled with-present-unit-timing returns body value"
       (with-present-unit-timing (+present-unit-sw+ :gpu-p t) 42) 42)
(check "disabled with-present-unit-timing records 0 frames"
       (present-unit-frame-count +present-unit-sw+) 0)

(present-timing-enable 1)
(check "enabled with-present-unit-timing (:gpu-p t) returns body value"
       (with-present-unit-timing (+present-unit-sw+ :gpu-p t) 77) 77)
(check "enabled :gpu-p t recorded 1 frame on unit 0"
       (present-unit-frame-count +present-unit-sw+) 1)
(check "enabled :gpu-p t recorded positive gpu busy-ns via host-dev-now-ns"
       (> (present-unit-busy-ns +present-unit-sw+) 0) t)
(check "enabled :gpu-p t left cpu busy-ns at 0"
       (present-unit-cpu-busy-ns +present-unit-sw+) 0)

(check "enabled with-present-unit-timing (:gpu-p nil) returns body value"
       (with-present-unit-timing (+present-unit-vk+ :gpu-p nil) 99) 99)
(check "enabled :gpu-p nil recorded 1 frame on unit 1"
       (present-unit-frame-count +present-unit-vk+) 1)
(check "enabled :gpu-p nil recorded positive cpu busy-ns via host-dev-now-ns"
       (> (present-unit-cpu-busy-ns +present-unit-vk+) 0) t)
(check "enabled :gpu-p nil left gpu busy-ns at 0"
       (present-unit-busy-ns +present-unit-vk+) 0)
(present-timing-enable 0)

;; Reset restores clean slate
(present-timing-reset)
(check "after reset unit 0 busy-ns = 0" (present-unit-busy-ns +present-unit-sw+) 0)
(check "after reset unit 0 frame-count = 0" (present-unit-frame-count +present-unit-sw+) 0)
(check "after reset unit 1 cpu-busy-ns = 0" (present-unit-cpu-busy-ns +present-unit-vk+) 0)
(check "after reset unit 1 frame-count = 0" (present-unit-frame-count +present-unit-vk+) 0)
(check "after reset budget restored to default"
       (present-frame-budget-ns) +present-default-budget-ns+)

(format t "ALL PRESENT_DUAL_TIMING CHECKS PASSED~%")
