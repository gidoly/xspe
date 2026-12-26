;;;; soundstream.lisp - :STREAM unit (LIB-SOUND-OUT) for src/lib/sound.lisp + CORE:CONCPLAN verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. LIB:DEFINE-SOUND-STREAM declares LIB:LIB-SOUND-OUT (:stream, :items 16, :batch 4, :arity 2,
;;;;      :role :io-wait, :switches 1, :writes (pcm), :syncs ((audio-period ...)) with runtime self-timing).
;;;;   2. UNIT-CONC-TASKS / UNIT-CONC-SYNCS + CONCPLAN-SOLVE / CONCPLAN-VERIFY across desktop, 2-core,
;;;;      1-core, DOS, LV2 (Cell PPE 1c x 2-SMT), and --deterministic hosts.
;;;;   3. Multi-buffer 16 x 2048-byte staging pool over mocked host threads: 40 blocks (2.5x wrap-around)
;;;;      with ring-reuse backpressure syncs, bit-exact stereo f32 samples, monotonic periods, UNITS-REST
;;;;      drain, SOUND-FRAMES-RESTART drain+reset, deterministic/1-core inline fallback, and staging-full guard.

(in-package :core)

(defun ss-assert (cond msg &rest args)
  (unless cond
    (error "soundstream test failed: ~?" msg args)))

(lib:define-sound-stream)
(sched:define-unit-runs)

;; ---- 1. Unit metadata & concplan task/sync derivation ----
(ss-assert (eq (unit-kind 'lib:lib-sound-out) :stream) "lib-sound-out kind")
(ss-assert (equal (units-stream) '(lib:lib-sound-out)) "units-stream")
(ss-assert (= (unit-role-code 'lib:lib-sound-out) +cc-role-io-wait+) "lib-sound-out role")
(ss-assert (= (unit-get 'lib:lib-sound-out :items) 16) "lib-sound-out items")
(ss-assert (= (unit-get 'lib:lib-sound-out :batch) 4) "lib-sound-out batch")
(ss-assert (= (unit-get 'lib:lib-sound-out :arity) 2) "lib-sound-out arity")
(ss-assert (null (unit-get 'lib:lib-sound-out :work-ns)) "lib-sound-out omits hardcoded :work-ns")
(ss-assert (= (sched:os-unit-role 0) +cc-role-io-wait+) "os-unit-role 0")

;; ---- 2. CONCPLAN-SOLVE & CONCPLAN-VERIFY across desktop / 2core / 1core / dos / lv2 / deterministic ----
(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :ss-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :ss-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :ss-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :ss-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :ss-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :ss-desktop tasks syncs))
       (p-2c   (concplan-solve :ss-2core tasks syncs))
       (p-1c   (concplan-solve :ss-1core tasks syncs))
       (p-dos  (concplan-solve :ss-dos tasks syncs))
       (p-lv2  (concplan-solve :ss-lv2 tasks syncs))
       (p-det  (concplan-solve :ss-desktop tasks syncs :deterministic-p t)))
  (ss-assert (= (length tasks) 2) "1 main + 1 sound stream task")
  (ss-assert (= (length syncs) 1) "1 audio-period syncpoint")
  (ss-assert (eq (car (concplan-verify :ss-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (ss-assert (eq (car (concplan-verify :ss-2core tasks syncs p-2c)) :ok) "verify 2-core")
  (ss-assert (eq (car (concplan-verify :ss-1core tasks syncs p-1c)) :ok) "verify 1-core")
  (ss-assert (eq (car (concplan-verify :ss-dos tasks syncs p-dos)) :ok) "verify dos")
  (ss-assert (eq (car (concplan-verify :ss-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (ss-assert (eq (car (concplan-verify :ss-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (ss-assert (not (eq (getf p-desk :execution) :fiber)) "desktop runs sound off-thread")
  (ss-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1-core forces fiber+none")
  (ss-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos forces fiber+none")
  (ss-assert (eq (getf p-lv2 :execution) :fiber) "lv2 stays fiber under CTIL_ONE_THREAD")
  (ss-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det forces fiber+none")
  (format t "concplan: desktop=~S 2core=~S lv2=~S det=~S 1core=~S dos=~S~%"
          (getf p-desk :execution) (getf p-2c :execution) (getf p-lv2 :execution)
          (getf p-det :execution) (getf p-1c :execution) (getf p-dos :execution)))

;; ---- 3. Mocked host-thread runtime & 16-block staging pool verification ----
(defparameter *ss-self* sched:thread-max)
(defparameter *ss-blocks* nil)
(defparameter *ss-periods* nil)
(defparameter *ss-eas* nil)

(declaim (notinline sched:host-sched-self sched::host-sched-start sched:host-sched-wait))
(defun sched:host-sched-self () *ss-self*)
(defun sched::host-sched-start (who) (declare (ignore who)) 0)

(defun ss-pump-one ()
  (when (sched:os-unit-ready-p 0)
    (sched:os-unit-begin 0)
    (setq *ss-self* (sched:unit-who 0))
    (let ((n (sched:os-unit-run 0 0)))
      (setq *ss-self* sched:thread-max)
      (sched:os-unit-end 0 n))
    t))

(defun sched:host-sched-wait (who usec)
  (declare (ignore usec))
  (if (ss-pump-one)
      t
      (error "~D waits for nobody" who)))

(setf (symbol-function 'lib:host-audio-block)
      (lambda (port ea channels level)
        (ss-assert (and (= port 0) (= channels 2) (= level #x3F800000)) "host-audio-block args")
        (push ea *ss-eas*)
        (let ((frames (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)))
          (dotimes (i 256)
            (setf (aref frames (* 2 i)) (mem-read 32 (+ ea (* 8 i)))
                  (aref frames (+ (* 2 i) 1)) (mem-read 32 (+ ea (* 8 i) 4))))
          (push frames *ss-blocks*))
        nil)
      (symbol-function 'lib:host-audio-period)
      (lambda (k) (push k *ss-periods*) nil))

(defun ss-sample-l (frame-idx) (/ (float (- (mod frame-idx 257) 128) 1.0) 256.0))
(defun ss-sample-r (frame-idx) (/ (float (- 128 (mod (* frame-idx 3) 257)) 1.0) 256.0))

(defun ss-push-blocks (start-block nblocks)
  (dotimes (b nblocks)
    (dotimes (i 256)
      (let ((idx (+ (* (+ start-block b) 256) i)))
        (lib:sound-frame (ss-sample-l idx) (ss-sample-r idx))))))

(defun ss-verify-blocks (start-block nblocks base-period)
  (let ((blocks (reverse *ss-blocks*))
        (periods (reverse *ss-periods*))
        (eas (reverse *ss-eas*)))
    (ss-assert (= (length blocks) nblocks) "expected ~D blocks, got ~D" nblocks (length blocks))
    (ss-assert (= (length periods) nblocks) "expected ~D periods, got ~D" nblocks (length periods))
    (loop for blk in blocks
          for per in periods
          for ea in eas
          for b from 0 do
            (ss-assert (= per (+ base-period b)) "period mismatch at ~D: ~D vs ~D" b per (+ base-period b))
            (let ((want-ea (+ lib::*sound-block* (* (mod (+ base-period b) lib:+sound-blocks+) lib:+sound-block-bytes+))))
              (ss-assert (= ea want-ea) "slot ea mismatch at ~D: ~X vs ~X" b ea want-ea))
            (dotimes (i 256)
              (let* ((idx (+ (* (+ start-block b) 256) i))
                     (wl (f32-bits (ss-sample-l idx)))
                     (wr (f32-bits (ss-sample-r idx))))
                (ss-assert (and (= (aref blk (* 2 i)) wl) (= (aref blk (+ (* 2 i) 1)) wr))
                           "sample mismatch at block ~D frame ~D" b i))))
    (setq *ss-blocks* nil *ss-periods* nil *ss-eas* nil)))

;; (3a) Multi-core threaded mode: 40 blocks (2.5x ring wrap-around), units-rest, sound-frames-restart
(setq sched:*sched-host* 1)
(sched:sched-conc-reset)
(setf (ccrt-nclusters sched:*sched-conc-table*) 1
      (ccrt-total-cores sched:*sched-conc-table*) 4)
(sched:sched-conc-set-cluster 0 0 4 4000 15 0)
(lib:lib-sound-out-stream-reset)
(lib:sound-frames-restart)
(lib:lib-sound-out-thread-start)
(ss-assert (= lib:*lib-sound-out-thread* 1) "multi-core sound-out must be threaded")

(ss-push-blocks 0 40)
(lib:sound-stream-sync)
(ss-assert (= lib:*sound-periods* 40) "periods after 40 blocks")
(ss-assert (= lib:*lib-sound-out-submitted* 40) "submitted after 40 blocks")
(ss-assert (= lib:*lib-sound-out-completed* 40) "completed after 40 blocks")
(ss-assert (>= lib:*lib-sound-out-syncs* 3) "2 wrap-around syncs + 1 explicit sync")
(ss-assert (= lib:*lib-sound-out-in-flight* 0) "in-flight cleared")
(when (member :threads-host (core::build-features))
  (ss-assert (> lib::*lib-sound-out-work-ns* 0) "lib-sound-out self-timed work-ns > 0")
  (ss-assert (>= lib::*lib-sound-out-work-samples* 1) "lib-sound-out recorded timing samples"))
(ss-verify-blocks 0 40 0)
(format t "threaded-40: ok periods=~D syncs=~D~%" lib:*sound-periods* lib:*lib-sound-out-syncs*)

;; Push 5 more blocks and drain via UNITS-REST
(ss-push-blocks 40 5)
(units-rest)
(ss-assert (= lib:*lib-sound-out-submitted* 45) "submitted after units-rest")
(ss-assert (= lib:*lib-sound-out-completed* 45) "completed after units-rest")
(ss-assert (= lib:*lib-sound-out-in-flight* 0) "in-flight cleared by units-rest")
(ss-verify-blocks 40 5 40)

;; Push 3 more blocks and drain+reset via SOUND-FRAMES-RESTART
(ss-push-blocks 45 3)
(lib:sound-frames-restart)
(ss-assert (= lib:*lib-sound-out-submitted* 48) "submitted after restart")
(ss-assert (= lib:*lib-sound-out-completed* 48) "completed after restart")
(ss-assert (= lib:*lib-sound-out-in-flight* 0) "in-flight cleared by restart")
(ss-assert (and (= lib:*sound-periods* 0) (= lib:*sound-slot* 0) (= lib:*sound-queued* 0)) "restart reset counters")
(ss-verify-blocks 45 3 45)
(format t "drain-and-restart: ok~%")

;; (3b) Deterministic override -> inline (thread=0, syncs=0)
(sched:sched-conc-set-deterministic 1)
(sched:sched-conc-reset)
(lib:lib-sound-out-stream-reset)
(lib:sound-frames-restart)
(lib:lib-sound-out-thread-start)
(ss-assert (= lib:*lib-sound-out-thread* 0) "deterministic forces inline")
(ss-push-blocks 0 20)
(lib:sound-stream-sync)
(ss-assert (= lib:*lib-sound-out-submitted* 20) "det submitted")
(ss-assert (= lib:*lib-sound-out-completed* 20) "det completed")
(ss-assert (= lib:*lib-sound-out-syncs* 0) "det zero sync waits")
(ss-verify-blocks 0 20 0)
(format t "deterministic: thread=~D syncs=~D~%" lib:*lib-sound-out-thread* lib:*lib-sound-out-syncs*)

;; (3c) 1-core host -> inline (thread=0)
(sched:sched-conc-set-deterministic 0)
(sched:sched-conc-reset)
(setf (ccrt-nclusters sched:*sched-conc-table*) 1
      (ccrt-total-cores sched:*sched-conc-table*) 1)
(sched:sched-conc-set-cluster 0 0 1 3200 1 0)
(lib:lib-sound-out-stream-reset)
(lib:sound-frames-restart)
(lib:lib-sound-out-thread-start)
(ss-assert (= lib:*lib-sound-out-thread* 0) "1-core forces inline")
(ss-push-blocks 0 20)
(lib:sound-stream-sync)
(ss-verify-blocks 0 20 0)
(format t "one-core: thread=~D~%" lib:*lib-sound-out-thread*)

;; (3d) Staging-full guard: no writes to address 0, no blocks pushed
(let ((saved-top lib:*stage-top*)
      (saved-blk lib::*sound-block*))
  (setq lib:*fmt-verbose* 0
        lib::*sound-block* 0)
  (loop while (/= (lib:stage-alloc #x100000) 0))
  (loop while (/= (lib:stage-alloc 64) 0))
  (ss-push-blocks 0 2)
  (ss-assert (= lib::*sound-block* 1) "staging-full marks *sound-block* = 1")
  (ss-assert (null *ss-periods*) "staging-full emits no blocks")
  (setq lib:*stage-top* saved-top
        lib::*sound-block* saved-blk))

(format t "lib_sound_stream: PASS~%")
