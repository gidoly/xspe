;;;; wii_hle_batch17.lisp - Wii/GC Batch 17: ios-bt/di ioctlv cnt guards, bt-handle-acl-out & ios-es u32 wrap, gc-read64/write64 & gx-copied bounds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii/GC hardware.

(in-package :sys.gc)

(gc-reset)
(ios-bt-reset)
(ios-es-reset)

;; 1. ios-bt-ioctlv rejects out-of-range in-cnt/out-cnt (> 32) and u32-wrapping counts.
(format t "bt-ioctlv-guards: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (ios-bt-ioctlv 0 0 #xFFFFFFFF 3 #x1000)
        (ios-bt-ioctlv 0 1 33 0 #x1000)
        (ios-bt-ioctlv 0 2 0 33 #x1000)
        (ios-bt-ioctlv 0 0 1 0 0))

;; 2. ios-handle-di-ioctlv rejects out-of-range in-cnt/out-cnt (> 32) and wrapping counts.
(format t "di-ioctlv-guards: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (ios-handle-di-ioctlv #x8B 33 1 #x1000)
        (ios-handle-di-ioctlv #x8B 1 33 #x1000)
        (ios-handle-di-ioctlv #x8B #x20000000 1 #x1000)
        (ios-handle-di-ioctlv #x8B 1 0 0))

;; 3. bt-handle-acl-out wraps u32 addresses near #xFFFFFFFF cleanly and emits TX credit event.
(bt-handle-acl-out #xFFFFFFFC 8)
(format t "bt-acl-wrap-evt: ~D~%" *bt-evt-count*)

;; 4. ios-es-ioctlv wraps u32 addresses at #xFFFFFFFC on ES_LAUNCHTITLE (#x08) and ES_GETTITLEID (#x20).
(let ((vec #x00002000))
  (gc-write32 (+ vec 0) #xFFFFFFFC)
  (gc-write32 (+ vec 4) 8)
  (format t "es-wrap-rc: ~D ~D~%"
          (ios-es-ioctlv #x08 1 0 vec)
          (ios-es-ioctlv #x20 0 1 vec)))

;; 5. gc-read64 / gc-write64 wrap u32 (+ pa 4) at #xFFFFFFFC, and gx-copied clamps huge bytes.
(gc-write64 #xFFFFFFFC #x1122334455667788)
(format t "bus-wrap64: ~16,'0X ~S~%"
        (gc-read64 #xFFFFFFFC)
        (isa.gx:gx-copied *gx* #x00000100 #xFFFFFFF0))

(format t "hle-batch17: done~%")
