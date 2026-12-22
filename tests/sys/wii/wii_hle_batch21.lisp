;;;; wii_hle_batch21.lisp - Wii/GC Batch 21: ipc-range-ok u32 wrap guards for /dev/aes, /dev/sha, /dev/sdio/slot0, USBv5/OH0, and /dev/usb/kbd.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii/GC hardware.

(in-package :sys.gc)

(gc-reset)

(defun b21-put-vec (vec-pa idx ptr len)
  (let ((off (+ vec-pa (* idx 8))))
    (gc-write32 off ptr)
    (gc-write32 (+ off 4) len)))

;; 1. /dev/aes rejects u32-wrapping vector table and key/iv/src/dst pointers.
(let ((vec #x10000)
      (buf #x10100))
  (let ((r-vec (ios-aes-ioctlv #x02 2 2 #xFFFFFFF0)))
    (b21-put-vec vec 0 buf 16)
    (b21-put-vec vec 1 #xFFFFFFF8 16)
    (b21-put-vec vec 2 buf 16)
    (b21-put-vec vec 3 buf 16)
    (let ((r-key (ios-aes-ioctlv #x02 2 2 vec)))
      (b21-put-vec vec 1 buf 16)
      (b21-put-vec vec 3 #xFFFFFFF8 16)
      (let ((r-iv (ios-aes-ioctlv #x02 2 2 vec)))
        (b21-put-vec vec 3 buf 16)
        (b21-put-vec vec 0 #xFFFFFFF8 16)
        (let ((r-src (ios-aes-ioctlv #x02 2 2 vec)))
          (b21-put-vec vec 0 buf 16)
          (b21-put-vec vec 2 #xFFFFFFF8 16)
          (let ((r-dst (ios-aes-ioctlv #x02 2 2 vec)))
            (format t "aes-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
                    r-vec r-key r-iv r-src r-dst)))))))

;; 2. /dev/sha rejects u32-wrapping vector table, ctx, and input buffers; skips wrapping digest output.
(let ((vec #x10200)
      (ctx #x10300)
      (inb #x10400))
  (let ((r-vec (ios-sha-ioctlv #x00 0 1 #xFFFFFFFC)))
    (b21-put-vec vec 0 #xFFFFFFF0 28)
    (let ((r-ctx (ios-sha-ioctlv #x00 0 1 vec)))
      (b21-put-vec vec 0 #xFFFFFFE0 64)
      (b21-put-vec vec 1 ctx 28)
      (ios-sha-ioctlv #x00 0 1 (progn (b21-put-vec (+ vec 64) 0 ctx 28) (+ vec 64)))
      (let ((r-upd (ios-sha-ioctlv #x01 1 1 vec)))
        (b21-put-vec vec 0 #xFFFFFFF8 16)
        (b21-put-vec vec 1 ctx 28)
        (let ((r-fin (ios-sha-ioctlv #x02 1 1 vec)))
          (b21-put-vec vec 0 inb 0)
          (b21-put-vec vec 1 ctx 28)
          (b21-put-vec vec 2 #xFFFFFFF8 20)
          (let ((r-dig (ios-sha-ioctlv #x02 1 2 vec)))
            (format t "sha-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~D~%"
                    r-vec r-ctx r-upd r-fin r-dig)))))))

;; 3. /dev/sdio/slot0 rejects u32-wrapping input/output buffers.
(format t "sdio-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (ios-sdio-ioctl #x02 #x10000 16 #xFFFFFFFE 4)
        (ios-sdio-ioctl #x04 0 0 #xFFFFFFFE 4)
        (ios-sdio-ioctl #x06 #xFFFFFFFE 4 0 0)
        (ios-sdio-ioctl #x09 #xFFFFFFFE 4 0 0)
        (ios-sdio-ioctl #x0B 0 0 #xFFFFFFFE 4)
        (ios-sdio-ioctl #x0C 0 0 #xFFFFFFFE 4))

;; 4. /dev/usb/ven, /dev/usb/hid, and /dev/usb/oh0 reject u32-wrapping buffers and vector tables.
(format t "usb-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (ios-usbv5-ioctl 0 #x00 #xFFFFFFFE 4)
        (ios-usbv5-ioctl 0 #x01 #xFFFFFFF0 32)
        (ios-usbv5-ioctl 0 #x03 #xFFFFFFF0 32)
        (ios-usbv5-ioctlv #x00 0 1 #xFFFFFFFC)
        (ios-usb-oh0-ioctl #x00 #xFFFFFFFE 4)
        (ios-usb-oh0-ioctl #x01 #xFFFFFFFE 4)
        (ios-usb-oh0-ioctl #x02 #xFFFFFFF0 32)
        (ios-usb-oh0-ioctlv #x00 0 1 #xFFFFFFFC))

;; 5. /dev/usb/kbd read rejects u32-wrapping buffer while valid read still dequeues.
(format t "kbd-wrap: ~8,'0X ~D ~D~%"
        (ios-kbd-read #xFFFFFFF8 16)
        (ios-kbd-push-event 2 1 4 0)
        (ios-kbd-read #x10500 16))

(format t "hle-batch21: done~%")
