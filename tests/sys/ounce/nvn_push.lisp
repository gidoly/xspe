;;;; nvn_push.lisp - GA10F root-table push constants on Switch 2 (ounce, UNVERIFIED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.nvn)

(defun t-put-cstr (addr text)
  (loop for c across text for i from 0 do (nw8 (+ addr i) (char-code c)))
  (nw8 (+ addr (length text)) 0)
  addr)

(defun t-trap (dev name &rest args)
  "call the NVN hook stub that NAME's GetProcAddress gives via SVC trap"
  (let ((cpu (make-a64))
        (stub (nvn-device-get-proc-address dev (t-put-cstr (+ +t-obj-base+ #xC00) name))))
    (loop for a in args for i from 0 do (setf (aref (a64-x cpu) i) a))
    (setf (aref (a64-x cpu) 30) #x400000)
    (hook-trap cpu (ldb (byte 16 5) (nr32 stub)))
    (aref (a64-x cpu) 0)))

(t-reset)
(os.horizon.nn:hook-install)

(let* ((objs (t-setup-basic))
       (dev (first objs))
       (cb (fourth objs))
       (data (+ +t-pool-mem+ #x20000)))
  (nw32 data #x11223344)
  (nw32 (+ data 4) #x55667788)
  (nw32 (+ data 8) #x99AABBCC)
  (nw32 (+ data 12) #xDDEEFF00)
  (nvn-cmd-begin-recording cb)

  ;; 1. Graphics push constants: subchannel 0 (+nvn-sub-3d+), table 2, off 16, bytes 8 -> 4 words
  ;;    (#x1002 <= #x1FFF auto-inlines via +pb-inline+ in nvn-emit-1)
  (let ((cur0 (nr64 (+ cb +cb-cmd-gpu-cur+)))
        (w0 *nvn-words-written*))
    (t-trap dev "nvnCommandBufferPushGraphicsConstants" cb 2 16 8 data)
    (t-check "push-graphics words" (- *nvn-words-written* w0) 4)
    (t-check "push-graphics payload"
             (loop for i below 4 collect (mx-read32 (+ cur0 (* 4 i))))
             (list (pb-header +pb-inline+ +nvn-sub-3d+ #x141 #x1002)
                   (pb-header +pb-non-increasing+ +nvn-sub-3d+ #x142 2)
                   #x11223344 #x55667788)))

  ;; 2. Compute push constants: subchannel 1 (+nvn-sub-compute+), table 5, off 0, bytes 4 -> 3 words
  ;;    (#x0005 <= #x1FFF auto-inlines via +pb-inline+ in nvn-emit-1)
  (let ((cur1 (nr64 (+ cb +cb-cmd-gpu-cur+)))
        (w1 *nvn-words-written*))
    (t-trap dev "nvnCommandBufferPushComputeConstants" cb 5 0 4 data)
    (t-check "push-compute words" (- *nvn-words-written* w1) 3)
    (t-check "push-compute payload"
             (loop for i below 3 collect (mx-read32 (+ cur1 (* 4 i))))
             (list (pb-header +pb-inline+ +nvn-sub-compute+ #x141 #x0005)
                   (pb-header +pb-non-increasing+ +nvn-sub-compute+ #x142 1)
                   #x11223344)))

  ;; 3. Guards & clamping: bytes=3 -> 0 words; off=248 bytes=16 -> 2 words (5 total); off=256 -> 0 words
  (let ((w2 *nvn-words-written*))
    (t-trap dev "nvnCommandBufferPushGraphicsConstants" cb 0 0 3 data)
    (t-check "push bytes=3 emits 0" (- *nvn-words-written* w2) 0))
  (let ((cur3 (nr64 (+ cb +cb-cmd-gpu-cur+)))
        (w3 *nvn-words-written*))
    (t-trap dev "nvnCommandBufferPushGraphicsConstants" cb 3 248 16 data)
    (t-check "push off=248 clamped words" (- *nvn-words-written* w3) 5)
    (t-check "push off=248 clamped payload"
             (loop for i below 5 collect (mx-read32 (+ cur3 (* 4 i))))
             (list (pb-header +pb-increasing+ +nvn-sub-3d+ #x141 1)
                   #xF803
                   (pb-header +pb-non-increasing+ +nvn-sub-3d+ #x142 2)
                   #x11223344 #x55667788)))
  (let ((w4 *nvn-words-written*))
    (t-trap dev "nvnCommandBufferPushComputeConstants" cb 0 256 4 data)
    (t-check "push off=256 emits 0" (- *nvn-words-written* w4) 0)))
