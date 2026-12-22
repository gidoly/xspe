;;;; wii_hle_batch22.lisp - Wii/GC Batch 22: ipc-range-ok u32 wrap guards for /dev/es, /dev/net/*, and /dev/usb/oh1/57e/305.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii/GC hardware.

(in-package :sys.gc)

(gc-reset)

(defun b22-put-vec (vec-pa idx ptr len)
  (let ((off (+ vec-pa (* idx 8))))
    (gc-write32 off ptr)
    (gc-write32 (+ off 4) len)))

;; 1. /dev/es rejects u32-wrapping vector table and remaining ioctl pointers.
(let ((vec #x10000)
      (buf #x10100))
  (let ((r-vec (ios-es-ioctlv #x07 0 1 #xFFFFFFFC)))
    (b22-put-vec vec 0 #xFFFFFFFD 4)
    (let ((r-devid (ios-es-ioctlv #x07 0 1 vec)))
      (b22-put-vec vec 0 #xFFFFFF80 216)
      (let ((r-views (ios-es-ioctlv #x13 0 1 vec)))
        (b22-put-vec vec 0 #xFFFFFFF0 30)
        (let ((r-tdir (ios-es-ioctlv #x1D 0 1 vec)))
          (b22-put-vec vec 0 #xFFFFFF00 520)
          (let ((r-tmd (ios-es-ioctlv #x2D 0 1 vec)))
            (b22-put-vec vec 0 #xFFFFFFFD 4)
            (b22-put-vec vec 1 buf 4)
            (b22-put-vec vec 2 buf 4)
            (let ((r-seek (ios-es-ioctlv #x23 3 0 vec)))
              (format t "es-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
                      r-vec r-devid r-views r-tdir r-tmd r-seek))))))))

;; 2. /dev/net/ncd/manage rejects u32-wrapping vector table and input/output buffers.
(let ((vec #x10200))
  (let ((r-vec (ios-ncd-ioctlv #x01 0 1 #xFFFFFFFC)))
    (b22-put-vec vec 0 #xFFFFFFFD 4)
    (let ((r-lock (ios-ncd-ioctlv #x01 0 1 vec)))
      (b22-put-vec vec 0 #xFFFFFFFC 6)
      (let ((r-mac (ios-ncd-ioctlv #x06 0 1 vec)))
        (b22-put-vec vec 0 #xFFFFFFF0 32)
        (let ((r-rd (ios-ncd-ioctlv #x03 0 1 vec)))
          (let ((r-wr (ios-ncd-ioctlv #x04 1 0 vec)))
            (format t "ncd-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
                    r-vec r-lock r-mac r-rd r-wr)))))))

;; 3. /dev/net/kd/request, /dev/net/kd/time, and /dev/net/ip/top reject u32-wrapping pointers.
(format t "kd-so-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (ios-kd-ioctl #x01 0 0 #xFFFFFFFD 4)
        (ios-kd-time-ioctl #x17 #xFFFFFFFD 4 0 0)
        (ios-so-ioctlv #x0E 1 0 #xFFFFFFFC)
        (ios-so-ioctl #x03 #xFFFFFFFD 4 0 0)
        (ios-so-ioctl #x05 #xFFFFFFF8 12 0 0))

;; 4. /dev/net/ssl and /dev/net/wd/command reject wrapping vec/res; wrapping config/resolver writes are ignored.
(let ((vec #x10300)
      (buf #x10400))
  (let ((r-ssl-vec (ios-ssl-ioctlv #x01 1 1 #xFFFFFFFC)))
    (b22-put-vec vec 0 #xFFFFFFFD 4)
    (b22-put-vec vec 1 buf 4)
    (let ((r-ssl-res (ios-ssl-ioctlv #x01 1 1 vec))
          (r-wd-vec (ios-wd-ioctlv #x1001 0 1 #xFFFFFFFC))
          (r-wd-cfg (ios-wd-ioctl #x1005 #xFFFFFFFD 4 0 0))
          (r-so-dns (ios-so-ioctl #x12 #xFFFFFFFA 8 0 0)))
      (format t "ssl-wd-wrap: ~8,'0X ~8,'0X ~8,'0X ~D ~D ~D ~D~%"
              r-ssl-vec r-ssl-res r-wd-vec r-wd-cfg *wd-channel* r-so-dns *so-dns1*))))

;; 5. /dev/usb/oh1/57e/305 rejects u32-wrapping vec-pa, CTRLMSG cmd, BLKMSG data, and INTRMSG out.
(let ((vec #x10500)
      (ep #x10600))
  (gc-write8 ep #x82)
  (let ((r-vec (ios-bt-ioctlv #x10000 0 0 1 #xFFFFFFFC)))
    (b22-put-vec vec 0 #xFFFFFFFC 8)
    (let ((r-ctrl (ios-bt-ioctlv #x10000 0 1 0 vec)))
      (b22-put-vec vec 0 ep 1)
      (b22-put-vec vec 1 0 0)
      (b22-put-vec vec 2 #xFFFFFFF8 16)
      (let ((r-blk (ios-bt-ioctlv #x10000 1 2 1 vec))
            (r-intr (ios-bt-ioctlv #x10000 2 2 1 vec)))
        (format t "bt-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
                r-vec r-ctrl r-blk r-intr)))))

(format t "hle-batch22: done~%")
