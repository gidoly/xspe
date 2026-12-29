;;;; wb_chronological_order.lisp - verify chronological rtc-epoch writeback ordering for overlapping dirty RTs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *wb-log* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *wb-log-n* 0)
(defvar *wb-cur-slot-val* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *wb-final-val* 0)

(defun wb-log-reset ()
  (setq *wb-log-n* 0 *wb-final-val* 0)
  (dotimes (i 16) (setf (aref *wb-log* i) 0))
  nil)

(defun wb-log-push (slot val)
  (declare (type (unsigned-byte 32) slot val))
  (when (< *wb-log-n* 16)
    (setf (aref *wb-log* *wb-log-n*) slot)
    (setq *wb-log-n* (+ *wb-log-n* 1)))
  (setq *wb-final-val* val)
  nil)

(defun present::pr-open (p) (declare (ignore p)) 1)
(defun present::present-read-rect-enqueue (p img x y w h off bpp f)
  (declare (ignore p img x y w h off bpp f))
  0)
(defun present::present-read-flush-wait (p) (declare (ignore p)) nil)

(defun wb-test-get-u32 (off bytes)
  (declare (ignore off bytes))
  0)

(defun wb-test-to-wmem (wb-off pa bytes)
  (declare (type (unsigned-byte 32) wb-off bytes) (type (unsigned-byte 64) pa) (ignore wb-off pa bytes))
  nil)

(defun wb-test-clear-dirty (slot)
  (declare (type (unsigned-byte 32) slot))
  (setf (aref (present:rtc-dirty present:*rtcache*) slot) 0)
  (core::rtcache-dirty-remove present:*rtcache* slot)
  nil)

(defun wb-test-single (p slot)
  (declare (ignore p))
  (wb-log-push slot (aref *wb-cur-slot-val* slot))
  (wb-test-clear-dirty slot)
  nil)

(defun wb-test-sync (p gva bytes batchable-mask)
  (declare (type (unsigned-byte 64) gva bytes) (type (unsigned-byte 32) batchable-mask))
  (mx-sync-targets-batched p gva bytes 1 rc s gva-s span
    (if (logbitp s batchable-mask) 64 0)
    wb-test-single wb-test-get-u32
    (progn
      (wb-log-push s (aref *wb-cur-slot-val* s))
      (wb-test-clear-dirty s))))

(defun wb-setup-slot (slot img addr span epoch val)
  (declare (type (unsigned-byte 32) slot img val) (type (unsigned-byte 64) addr span epoch))
  (let ((rc present:*rtcache*))
    (present:rtcache-record slot img 1 addr 4 4 1 1 0 16 0 span 0)
    (present:rtcache-mark-dirty img)
    (setf (aref (core::rtc-epoch rc) slot) epoch
          (aref *wb-cur-slot-val* slot) val))
  nil)

(defun run-wb-chronological-order ()
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x10000 0)
  (present:rtcache-reset)
  (mx-gpuown-release-all)
  ;; 1. Verify rtcache-mark-dirty and rtcache-mark-dirty-box stamp monotonic u64 rtc-epoch.
  (let ((rc present:*rtcache*))
    (present:rtcache-record 5 105 1 #x10000000 4 4 1 1 0 16 0 #x1000 0)
    (present:rtcache-record 1 101 1 #x10000000 4 4 1 1 0 16 0 #x1000 0)
    (present:rtcache-mark-dirty 105)
    (let ((e5a (present:rtcache-epoch 105)))
      (present:rtcache-mark-dirty 101)
      (let ((e1a (present:rtcache-epoch 101)))
        (core:rtcache-mark-dirty-box rc 5 0 0 4 4)
        (let ((e5b (present:rtcache-epoch 105)))
          (format t "epoch-monotonic ~A ~A~%" (< e5a e1a) (< e1a e5b))))))
  ;; 2. Batched path: slot 5 (epoch 10, older) must write back BEFORE slot 1 (epoch 20, newer).
  (present:rtcache-reset)
  (wb-log-reset)
  (wb-setup-slot 1 101 #x10000000 #x2000 20 #xAAAAAAAA)
  (wb-setup-slot 5 105 #x10000000 #x1000 10 #x55555555)
  (let ((n (wb-test-sync nil #x10000000 #x2000 (logior (ash 1 1) (ash 1 5)))))
    (format t "batched n=~D order=(~D ~D) winner=#x~X~%"
            n (aref *wb-log* 0) (aref *wb-log* 1) *wb-final-val*))
  ;; 3. Mixed batchable + single-wb path: slot 5 (epoch 10, batchable) before slot 1 (epoch 20, single).
  (present:rtcache-reset)
  (wb-log-reset)
  (wb-setup-slot 1 101 #x10000000 #x2000 20 #xBBBBBBBB)
  (wb-setup-slot 5 105 #x10000000 #x1000 10 #x44444444)
  (let ((n (wb-test-sync nil #x10000000 #x2000 (ash 1 5))))
    (format t "mixed n=~D order=(~D ~D) winner=#x~X~%"
            n (aref *wb-log* 0) (aref *wb-log* 1) *wb-final-val*))
  ;; 4. Three overlapping slots in reverse slot order: slot 7 (ep 5) -> slot 3 (ep 15) -> slot 1 (ep 25).
  (present:rtcache-reset)
  (wb-log-reset)
  (wb-setup-slot 1 101 #x10000000 #x4000 25 #xCCCCCCCC)
  (wb-setup-slot 3 103 #x10000000 #x2000 15 #x33333333)
  (wb-setup-slot 7 107 #x10000000 #x1000  5 #x11111111)
  (let ((n (wb-test-sync nil #x10000000 #x4000 (logior (ash 1 1) (ash 1 3) (ash 1 7)))))
    (format t "three n=~D order=(~D ~D ~D) winner=#x~X~%"
            n (aref *wb-log* 0) (aref *wb-log* 1) (aref *wb-log* 2) *wb-final-val*)))

(run-wb-chronological-order)
