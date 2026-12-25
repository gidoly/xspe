;;;; stats_time.lisp - deterministic tests of PS2 --stats-time subsystem time-bucket wiring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps2)

(defun st-check (label ok)
  (if ok
      (format t "ok ~A~%" label)
      (error "FAIL ~A" label)))

(defun st-gif-packet ()
  "at #x80000: a 2-qword GIF packet (NLOOP 1, EOP, PACKED, A+D TEST_1 = 0)"
  (ram-write64 #x80000 (logior 1 (ash 1 15) (ash 1 60)))
  (ram-write64 #x80008 #xE)
  (ram-write64 #x80010 0)
  (ram-write64 #x80018 #x47))

(defun st-workload ()
  "exercise PS2 EE/IOP/dev-exit/draw/media/audio/present paths"
  ;; EE device I/O (:dev-exit) + GIF DMA channel 2 (:draw)
  (io-write32 #x1000E000 1)
  (st-gif-packet)
  (io-write32 #x1000A010 #x80000)
  (io-write32 #x1000A020 2)
  (io-write32 #x1000A000 #x101)
  (io-read32 #x1000A000)
  ;; PIO GIF FIFO (:draw) + GS privileged register read (:dev-exit)
  (io-write128 #x10006000 0)
  (ee-gs-read #x1000 8)
  ;; IPU FIFO & command (:media)
  (io-write128 #x10007010 0)
  (ipu-cmd-write #x00000000)
  ;; SPU2 audio sync (:audio)
  (setq *iop-cycles* (+ *iop-cycles* 4096))
  (iop-spu2-sync)
  ;; EE stepped execution (:step) + VBLANK scanout (:present)
  (ram-write32 #x10000 0) ; NOP
  (ram-write32 #x10004 0) ; NOP
  (setf (mips-pc *ee*) #x10000)
  (setq *cur* 1 *run-stop* 0 *kern-exit* 0)
  (ps2-run (+ *ee-insns* 4) 0 #xFFFFFFFFFFFFFFFF)
  (vblank-start)
  nil)

;; 1. Disabled by default: STATS_TIME unset -> zero clock reads and zero probes
(stage-reset)
(kern-boot #x10000 0)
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

;; 2. Enabled via STATS_TIME=1: exclusive sum == total and all PS2 subsystems record time & calls
(stage-reset)
(kern-boot #x10000 0)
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
                      (cons "media" +tb-media+)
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
