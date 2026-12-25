;;;; stats_time.lisp - deterministic tests of GC/Wii --stats-time subsystem time-bucket wiring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(defun st-check (label ok)
  (if ok
      (format t "ok ~A~%" label)
      (error "FAIL ~A" label)))

(defun st-workload ()
  "exercise GC/Wii step/dev-exit/draw/audio/present/other paths"
  ;; MMIO register accesses (:dev-exit)
  (gc-read16 #x0C002000)
  (gc-write32 #x0C003004 0)
  (gc-read32 #x0C006C00)
  ;; GX write-gather pipe + EFB peek/poke (:draw)
  (gc-write32 #x0C008000 #x00000000)
  (gc-write32 #x08000000 #xFF112233)
  (gc-read32 #x08000000)
  ;; DSP audio DMA + AI event (:audio)
  (gc-write16 #x0C005036 #x8001)
  (aid-dma-event)
  (ai-event)
  ;; Stepped PPC execution (:step) + event dispatch (:other)
  (dotimes (i 4)
    (gc-write32 (+ #x3100 (* 4 i)) #x60000000)) ; ori r0, r0, 0 (NOP)
  (setf (ppu-pc *cpu*) #x3100
        (ppu-msr *cpu*) 0)
  (sched-in ev-dec 2)
  (setq *frame-limit* 0 *insn-limit* (+ *insns* 4) *gc-stop* 0 *frame-done* 0)
  (gc-run-alone)
  ;; VI field scanout (:present)
  (vi-field-done 0)
  nil)

;; 1. Disabled by default: STATS_TIME unset -> zero clock reads and zero probes
(gc-reset)
(remhash "STATS_TIME" core::*ref-host-settings*)
(time-buckets-reset)
(let ((clk0 core::*dev-now-ns*))
  (time-buckets-start)
  (st-workload)
  (time-buckets-finish)
  (time-buckets-summary)
  (st-check "off-default-zero-probes"
            (and (= *tb-inited* 1) (= *tb-enabled* 0) (= *tb-active* 0)
                 (= *tb-probes* 0) (= (- core::*dev-now-ns* clk0) 0))))

;; 2. Enabled via STATS_TIME=1: exclusive sum == total and all GC/Wii subsystems record time & calls
(gc-reset)
(setf (gethash "STATS_TIME" core::*ref-host-settings*) "1")
(time-buckets-reset)
(setq core::*dev-now-ns* 0)
(time-buckets-start)
(st-workload)
(time-buckets-finish)

(let ((sum 0))
  (dotimes (i +tb-count+)
    (setq sum (+ sum (aref *tb-ns* i))))
  (st-check "on-exclusive-sum-exact" (and (> *tb-total-ns* 0) (= sum *tb-total-ns*)))
  (st-check "on-probe-overhead" (and (> *tb-probes* 0) (> *tb-probe-ns-x10* 0) (> (time-buckets-probe-ns) 0)))
  (dolist (spec (list (cons "step" +tb-step+)
                      (cons "dev-exit" +tb-dev-exit+)
                      (cons "draw" +tb-draw+)
                      (cons "audio" +tb-audio+)
                      (cons "present" +tb-present+)
                      (cons "other" +tb-other+)))
    (let ((name (car spec)) (id (cdr spec)))
      (st-check (format nil "on-bucket-~A" name)
                (and (> (aref *tb-ns* id) 0) (> (aref *tb-calls* id) 0))))))

;; 3. Reset restores clean disabled state
(remhash "STATS_TIME" core::*ref-host-settings*)
(time-buckets-reset)
(st-check "after-reset"
          (and (= *tb-enabled* 0) (= *tb-active* 0) (= *tb-probes* 0) (= (aref *tb-ns* +tb-draw+) 0)))
