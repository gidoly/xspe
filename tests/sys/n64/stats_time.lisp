;;;; stats_time.lisp - N64 opt-in subsystem time buckets (--stats-time)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.n64)

(defun st-put32 (p v) (declare (type u32 p v)) (mips-bus-write32 p v))

(defun st-exercise ()
  "Run one deterministic N64 frame touching step, rsp, dev-exit, draw (RDP), audio (AI), present (VI), and other (events)."
  (setq *fmt-verbose* 0 *rdram-size* #x800000)
  (n64-power-on)
  (n64-reset)
  (setq *audio-on* 1 *hash-every* 0 *cpi* 997 *frame-limit* 1 *insn-limit* 0 *n64-stop* 0)
  ;; Short RSP program in IMEM (3 NOPs + BREAK) run in step by n64-run -> :rsp
  (dotimes (i 3) (mem-write 32 (+ +imem+ (* 4 i)) 0))
  (mem-write 32 (+ +imem+ 12) #x0000000D) ; BREAK
  (st-put32 #x04080000 0)                 ; SP_PC = 0
  (st-put32 #x04040010 #x00000001)        ; SP_STATUS: clear halt
  ;; Device I/O (:dev-exit) + RDP list with SYNC_FULL (:draw)
  (mem-write 32 #x2000 #x29000000)
  (mem-write 32 #x2004 0)
  (st-put32 #x04100000 #x2000)          ; DPC_START
  (st-put32 #x04100004 #x2008)          ; DPC_END -> dp-process (:draw)
  ;; Audio Interface buffer (:audio)
  (dotimes (i 16) (mem-write 32 (+ #x3000 (* 4 i)) 0))
  (st-put32 #x04500010 1520)            ; AI_DACRATE (~32 kHz)
  (st-put32 #x04500008 1)               ; AI_CONTROL enable
  (st-put32 #x04500000 #x3000)          ; AI_DRAM_ADDR
  (st-put32 #x04500004 64)              ; AI_LEN -> ai-queue -> ai-start -> ai-deliver (:audio)
  ;; Read a device register (:dev-exit)
  (mips-bus-read32 #x04300008)          ; MI_INTR
  ;; Run 1 full frame: CPU (:step), scheduler events (:other), AI buffer event (:audio), VI vblank (:present)
  (n64-run)
  nil)

;; 1. Disabled by default: zero clock calls, zero probes, no summary line
(remhash "STATS_TIME" core::*ref-host-settings*)
(time-buckets-reset)
(let ((clk0 core::*dev-now-ns*))
  (time-buckets-start)
  (st-exercise)
  (time-buckets-finish)
  (time-buckets-summary)
  (unless (and (= *tb-enabled* 0) (= *tb-probes* 0) (= (- core::*dev-now-ns* clk0) 0))
    (error "n64_stats_time: disabled run touched clock/probes"))
  (format t "off: frames=~D enabled=~D probes=~D clk-delta=~D~%"
          *frames* *tb-enabled* *tb-probes* (- core::*dev-now-ns* clk0)))

;; 2. Enabled (--stats-time 1): step, dev-exit, draw, audio, present, and other all recorded; exclusive sum == total
(time-buckets-reset)
(setf (gethash "STATS_TIME" core::*ref-host-settings*) "1")
(setq core::*dev-now-ns* 0)
(time-buckets-start)
(st-exercise)
(time-buckets-finish)

(let ((sum 0))
  (dotimes (i +tb-count+)
    (setq sum (+ sum (aref *tb-ns* i))))
  (unless (= sum *tb-total-ns*)
    (error "n64_stats_time: exclusive sum ~D /= total ~D" sum *tb-total-ns*))
  (dolist (id (list +tb-step+ +tb-rsp+ +tb-dev-exit+ +tb-draw+ +tb-audio+ +tb-present+ +tb-other+))
    (unless (and (> (aref *tb-ns* id) 0) (> (aref *tb-calls* id) 0))
      (error "n64_stats_time: bucket ~D missing time (~D) or calls (~D)"
             id (aref *tb-ns* id) (aref *tb-calls* id))))
  (format t "on: frames=~D rsp-insns=~D sum==total=~D step-calls=~D rsp-calls=~D dev-exit-calls=~D draw-calls=~D audio-calls=~D present-calls=~D other-calls=~D~%"
          *frames* *rsp-insns* (if (= sum *tb-total-ns*) 1 0)
          (aref *tb-calls* +tb-step+)
          (aref *tb-calls* +tb-rsp+)
          (aref *tb-calls* +tb-dev-exit+)
          (aref *tb-calls* +tb-draw+)
          (aref *tb-calls* +tb-audio+)
          (aref *tb-calls* +tb-present+)
          (aref *tb-calls* +tb-other+)))

;; 3. Cleanup
(remhash "STATS_TIME" core::*ref-host-settings*)
(time-buckets-reset)
(format t "reset: enabled=~D probes=~D~%" *tb-enabled* *tb-probes*)
