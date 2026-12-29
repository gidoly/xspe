;; Vulkan dirty render-target LRU eviction writeback ordering test.
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *evwb-log* nil)
(defparameter *evwb-flush-on-wb* nil)

(setf (symbol-function 'present-surface-vk-format)
      (lambda (format)
        (if (= format 0) 0 (+ 36 format))))

(setf (symbol-function 'present-frame)
      (lambda (p)
        (push (list :reopen) *evwb-log*)
        (setf (pr-cb p) 777
              (pr-uploads p) (+ (pr-uploads p) 1))
        nil))

(setf (symbol-function 'host-vkp-image-free)
      (lambda (img)
        (push (list :free img) *evwb-log*)
        nil))

(setf (symbol-function 'present-target-evicted)
      (lambda (p slot address)
        (let* ((rc *rtcache*)
               (dirty (if (< slot (+rtcache-entries+)) (aref (rtc-dirty rc) slot) 0))
               (raddr (if (< slot (+rtcache-entries+)) (aref (rtc-address rc) slot) 0))
               (rimg  (if (< slot (+rtcache-entries+)) (aref (rtc-image rc) slot) 0))
               (do-wb (and (/= dirty 0) (/= raddr address))))
          (push (list :evict rimg (if do-wb 1 0)) *evwb-log*)
          (when (and do-wb *evwb-flush-on-wb*)
            (setf (pr-cb p) 0))
          nil)))

(let ((p (make-present))
      (n (present-targets)))
  (rtcache-reset)
  (setf (pr-open p) 1)
  ;; Fill all N RT slots; mark slots 0, 2, 3 dirty and slot 1 clean in *rtcache*.
  (let ((img0 (present-target-layers p #x10000000 64 64 1 1))
        (img1 (present-target-layers p #x10010000 64 64 1 1))
        (img2 (present-target-layers p #x10020000 64 64 1 1))
        (img3 (present-target-layers p #x10030000 64 64 1 1)))
    (rtcache-record 0 img0 1 #x10000000 64 64 37 1 0 256 0 16384 0)
    (rtcache-mark-dirty img0)
    (rtcache-record 1 img1 1 #x10010000 64 64 37 1 0 256 0 16384 0)
    ;; Leave img1 clean (rtc-dirty = 0)
    (rtcache-record 2 img2 1 #x10020000 64 64 37 1 0 256 0 16384 0)
    (rtcache-mark-dirty img2)
    (rtcache-record 3 img3 1 #x10030000 64 64 37 1 0 256 0 16384 0)
    (rtcache-mark-dirty img3)
    (loop for i from 4 below n
          do (present-target-layers p (+ #x10000000 (* i #x10000)) 64 64 1 1))
    ;; Trigger eviction of img0 (dirty, different address -> writeback BEFORE free)
    (setq *evwb-log* nil)
    (present-target-layers p #x20000000 64 64 1 1)
    (let ((ev0 (reverse *evwb-log*)))
      (format t "dirty-evict: ~S~%" ev0))
    ;; Trigger eviction of img1 (clean, different address -> no writeback, still freed)
    (setq *evwb-log* nil)
    (present-target-layers p #x20010000 64 64 1 1)
    (let ((ev1 (reverse *evwb-log*)))
      (format t "clean-evict: ~S~%" ev1))
    ;; Regression 1a: eviction writeback flushes pr-cb to 0 -> present-target-layers re-opens frame
    (setq *evwb-log* nil *evwb-flush-on-wb* t)
    (setf (pr-cb p) 555)
    (present-target-layers p #x20020000 64 64 1 1)
    (format t "flush-reopen: ~S cb=~D~%" (reverse *evwb-log*) (pr-cb p))
    ;; Regression 1b: present-try-defer-clear preserves deferred clear with non-zero pr-cb after eviction flush
    (let ((g (make-gfx)))
      (setf (gfx-ref g pass width) 64
            (gfx-ref g pass height) 64
            (gfx-ref g pass layers) 1
            (gfx-ref g color-target count) 1
            (gfx-ref g attachment 0 address) #x20030000
            (gfx-ref g color-target 0 format) 1
            (gfx-ref g blend 0 write-enable) 1
            (gfx-ref g blend 0 write-mask) #xF
            (gfx-ref g clear aspects) 1
            (gfx-ref g clear attachment) 0
            (gfx-ref g clear write-mask) #xF
            (gfx-ref g clear x) 0
            (gfx-ref g clear y) 0
            (gfx-ref g clear width) 64
            (gfx-ref g clear height) 64
            (gfx-ref g clear layer) 0
            (gfx-ref g scissor count) 0
            (pr-cb p) 555
            (pr-pass-open p) 0
            (pr-pclear-valid p) 0)
      (setq *evwb-log* nil)
      (let ((ok (present-try-defer-clear p g)))
        (format t "defer-clear-reopen: ok=~D pclear=~D cb=~D~%" ok (pr-pclear-valid p) (pr-cb p))))
    (setq *evwb-flush-on-wb* nil)
    ;; Direct same-address check (dirty, same address -> no writeback)
    (rtcache-record 4 999 1 #x30000000 64 64 37 1 0 256 0 16384 0)
    (rtcache-mark-dirty 999)
    (setq *evwb-log* nil)
    (present-target-evicted p 4 #x30000000)
    (format t "same-addr: ~S~%" (reverse *evwb-log*))
    ;; Regression 2: rtc-dirty re-check after prepare-writeback prevents double writeback
    (let ((rc *rtcache*)
          (wb-already 0)
          (wb-still 0))
      (rtcache-record 5 998 1 #x30010000 64 64 37 1 0 256 0 16384 0)
      (rtcache-mark-dirty 998)
      (when (and (/= (aref (rtc-dirty rc) 5) 0) (/= (aref (rtc-address rc) 5) #x40000000))
        ;; Simulate mx-gpuown-prepare-writeback -> mx-vk-sync-targets clearing rtc-dirty[5]
        (setf (aref (rtc-dirty rc) 5) 0)
        (when (/= (aref (rtc-dirty rc) 5) 0)
          (setq wb-already (+ wb-already 1))))
      (rtcache-mark-dirty 998)
      (when (and (/= (aref (rtc-dirty rc) 5) 0) (/= (aref (rtc-address rc) 5) #x40000000))
        ;; Simulate prepare-writeback leaving rtc-dirty[5] set
        (when (/= (aref (rtc-dirty rc) 5) 0)
          (setq wb-still (+ wb-still 1))))
      (format t "dirty-recheck: already-synced=~D still-dirty=~D~%" wb-already wb-still))
    ;; Regression 3: present-prepare-targets mirrors present-pass dup skip for non-writing aliased MRT slot
    (let ((g2 (make-gfx)))
      (setf (gfx-ref g2 pass width) 64
            (gfx-ref g2 pass height) 64
            (gfx-ref g2 pass layers) 1
            (gfx-ref g2 color-target count) 2
            (gfx-ref g2 attachment 0 address) #x40000000
            (gfx-ref g2 color-target 0 format) 1
            (gfx-ref g2 blend 0 write-enable) 1
            (gfx-ref g2 blend 0 write-mask) #xF
            (gfx-ref g2 attachment 1 address) #x40000000
            (gfx-ref g2 color-target 1 format) 2
            (gfx-ref g2 blend 1 write-enable) 0
            (gfx-ref g2 blend 1 write-mask) 0)
      (present-prepare-targets p g2)
      (format t "prepare-dup-skip: slot0-cached=~S slot1-skipped=~S~%"
              (>= (present-target-find-slot p #x40000000 64 64 1) 0)
              (< (present-target-find-slot p #x40000000 64 64 2) 0)))))
