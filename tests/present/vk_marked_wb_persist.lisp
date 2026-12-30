;; Vulkan selective writeback persist-before-slot-flip regression test.
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *mw-log* nil)

(setf (symbol-function 'host-vkp-copy-up-to-ssbo)
      (lambda (ssbo-off up-off bytes)
        (push (list :up2ssbo ssbo-off up-off bytes) *mw-log*)
        1))

(setf (symbol-function 'host-vkp-copy-ssbo)
      (lambda (dst-off src-off bytes)
        (push (list :compact dst-off src-off bytes) *mw-log*)
        1))

(setf (symbol-function 'host-vkp-read-upload)
      (lambda (off bytes)
        (push (list :read-up off bytes) *mw-log*)
        0))

(setf (symbol-function 'host-vkp-read-upload-at)
      (lambda (off dst bytes)
        (push (list :read-up-at off dst bytes) *mw-log*)
        0))

(setf (symbol-function 'host-vkp-flush)
      (lambda ()
        (push (list :flush) *mw-log*)
        nil))

(setf (symbol-function 'host-vkp-wait-last)
      (lambda ()
        (push (list :wait-last) *mw-log*)
        nil))

(defun mw-count-upload-ring ()
  (let ((n (gfx-win-wb-count))
        (up 0))
    (dotimes (i n)
      (when (= (logand (gfx-win-wb-off i) #x80000000) 0)
        (setq up (+ up 1))))
    up))

(let ((p (make-present)))
  (setf (pr-open p) 1
        (pr-in-flight p) 2
        (pr-upload-total p) #x200000
        (pr-upload-chunk p) #x100000)

  ;; Case 1: unselected upload-ring windows in both slot halves are persisted to P.ssbo_buf before flush.
  (gfx-win-wb-reset)
  (setq *mw-log* nil
        *present-vk-ssbo-size* 4096
        *present-vk-ssbo-ptr* 0
        *present-vk-flushing-wb* 0)
  (setf (pr-slot p) 0 (pr-cb p) 1)
  (gfx-win-wb-record #x10000 64 #x100)
  (gfx-win-wb-record #x20000 64 #x200)
  (gfx-win-wb-record #x30000 64 #x100100)
  (gfx-win-wb-mark-range #x20000 64)
  (let ((ret (present-vk-flush-win-wb-marked p)))
    (gfx-win-wb-extract-marked)
    (format t "case1: ret=#x~X slot=~D flushing=~D rem=~D up-rem=~D ssbo-ptr=~D~%"
            ret (pr-slot p) *present-vk-flushing-wb*
            (gfx-win-wb-count) (mw-count-upload-ring) *present-vk-ssbo-ptr*)
    (format t "case1-log: ~S~%" (reverse *mw-log*)))

  ;; Case 2: P.ssbo_buf too small -> clean fallback (#xFFFFFFFF), zero read-upload commands emitted.
  (gfx-win-wb-reset)
  (setq *mw-log* nil
        *present-vk-ssbo-size* 32
        *present-vk-ssbo-ptr* 0
        *present-vk-flushing-wb* 0)
  (setf (pr-slot p) 0 (pr-cb p) 1)
  (gfx-win-wb-record #x10000 64 #x100)
  (gfx-win-wb-record #x20000 64 #x200)
  (gfx-win-wb-mark-range #x20000 64)
  (multiple-value-bind (ret tail) (present-vk-enqueue-win-wb-marked p)
    (format t "case2: ret=#x~X tail=~D flushing=~D log=~S~%"
            ret tail *present-vk-flushing-wb* (reverse *mw-log*)))

  ;; Case 3: SSBO compaction moves marked SSBO window -> read-upload uses refreshed compacted offset.
  (gfx-win-wb-reset)
  (setq *mw-log* nil
        *present-vk-ssbo-size* 256
        *present-vk-ssbo-ptr* 224
        *present-vk-flushing-wb* 0)
  (setf (pr-slot p) 0 (pr-cb p) 1)
  (gfx-win-wb-record #x10000 64 (logior #x80000000 128))
  (gfx-win-wb-record #x20000 64 #x400)
  (gfx-win-wb-mark-range #x10000 64)
  (multiple-value-bind (ret tail) (present-vk-enqueue-win-wb-marked p)
    (setq *present-vk-flushing-wb* 0)
    (format t "case3: ret=#x~X tail=~D up-rem=~D ssbo-ptr=~D~%"
            ret tail (mw-count-upload-ring) *present-vk-ssbo-ptr*)
    (format t "case3-log: ~S~%" (reverse *mw-log*))))
