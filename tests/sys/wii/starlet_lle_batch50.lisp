;;;; starlet_lle_batch50.lisp - Wii LLE Batch 50: /dev/net/ip/top, /dev/net/ssl,
;;;; and /dev/net/wd/command (/dev/wl0) ipc-range-ok u32-wrap guards, plus
;;;; WD channel clamping, resolver round-trip, and /dev/net/ncd + /dev/net/kd checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun b50-set-vec (vec-pa idx ptr len)
  (sys.gc::gc-write32 (+ vec-pa (* idx 8)) ptr)
  (sys.gc::gc-write32 (+ vec-pa (* idx 8) 4) len))

;; 1. /dev/net/ip/top ipc-range-ok u32-wrap guards & resolver round-trip.
;; UNVERIFIED against live IOS socket stack.
(gc-reset)
(starlet-reset)
(sys.gc::ios-net-reset)
(let ((in  #x10020000)
      (out #x10020040))
  (let ((w-hid (sys.gc::ios-so-ioctl #x14 0 0 #xFFFFFFFE 4))
        (w-ifc (sys.gc::ios-so-ioctl #x1F 0 0 #xFFFFFFF0 32))
        (w-gr  (sys.gc::ios-so-ioctl #x11 0 0 #xFFFFFFFC 8))
        (w-sr  (sys.gc::ios-so-ioctl #x12 #xFFFFFFFC 8 0 0))
        (w-v   (sys.gc::ios-so-ioctlv #x0F 1 1 #xFFFFFFF8)))
    (sys.gc::gc-write32 in 2)       ; AF_INET
    (sys.gc::gc-write32 (+ in 4) 1) ; SOCK_STREAM
    (sys.gc::gc-write32 (+ in 8) 0)
    (let ((fd (sys.gc::ios-so-ioctl #x0E in 12 0 0)))
      (sys.gc::gc-write32 in fd)
      (let ((w-gsn (sys.gc::ios-so-ioctl #x07 in 4 #xFFFFFFF8 16))
            (w-gso (sys.gc::ios-so-ioctl #x08 in 4 #xFFFFFFF8 16))
            (w-sso (sys.gc::ios-so-ioctl #x09 in 4 #xFFFFFFF8 16)))
        (sys.gc::gc-write32 in #x08080404)
        (sys.gc::gc-write32 (+ in 4) #x01010101)
        (let ((sr-rc (sys.gc::ios-so-ioctl #x12 in 8 0 0))
              (gr-rc (sys.gc::ios-so-ioctl #x11 0 0 out 8)))
          (format t "so-guard: wrap ~X/~X/~X/~X/~X fd ~D/~X/~X/~X dns ~D/~D/~X/~X~%"
                  w-hid w-ifc w-gr w-sr w-v
                  fd w-gsn w-gso w-sso
                  sr-rc gr-rc
                  (sys.gc::gc-read32 out)
                  (sys.gc::gc-read32 (+ out 4))))))))

;; 2. /dev/net/ssl ipc-range-ok u32-wrap guards on vec/res/arg, short arg, and NEW/SHUTDOWN.
;; UNVERIFIED against live IOS SSL driver.
(sys.gc::ios-net-reset)
(let ((vec #x10020100)
      (res #x10020140)
      (arg #x10020150))
  (let ((w-vec (sys.gc::ios-ssl-ioctlv #x01 1 1 #xFFFFFFF8)))
    (b50-set-vec vec 0 #xFFFFFFFE 4)
    (b50-set-vec vec 1 arg 4)
    (let ((w-res (sys.gc::ios-ssl-ioctlv #x01 1 1 vec)))
      (b50-set-vec vec 0 res 4)
      (b50-set-vec vec 1 #xFFFFFFFE 4)
      (let ((w-arg (sys.gc::ios-ssl-ioctlv #x01 1 1 vec)))
        (b50-set-vec vec 1 arg 2)
        (let ((w-short (sys.gc::ios-ssl-ioctlv #x01 1 1 vec)))
          (b50-set-vec vec 1 arg 4)
          (sys.gc::gc-write32 arg 0)
          (sys.gc::gc-write32 res #xDEADBEEF)
          (let ((n-rc (sys.gc::ios-ssl-ioctlv #x01 1 1 vec))
                (ctx  (sys.gc::gc-read32 res)))
            (sys.gc::gc-write32 arg ctx)
            (sys.gc::gc-write32 res #xDEADBEEF)
            (let ((sd-rc (sys.gc::ios-ssl-ioctlv #x06 1 1 vec))
                  (sd-v  (sys.gc::gc-read32 res)))
              (format t "ssl-guard: wrap ~X/~X/~X/~X new ~D/~D sd ~D/~D~%"
                      w-vec w-res w-arg w-short n-rc ctx sd-rc sd-v))))))))

;; 3. /dev/net/wd/command (/dev/wl0) ipc-range-ok guards, channel clamping, and WD_GetInfo.
;; UNVERIFIED against live IOS wireless driver.
(sys.gc::ios-net-reset)
(let ((in  #x10020200)
      (out #x10020240))
  (let ((w-mode (sys.gc::ios-wd-ioctl #x1001 0 0 #xFFFFFFFE 4))
        (w-link (sys.gc::ios-wd-ioctl #x1002 0 0 #xFFFFFFFE 4))
        (w-scan (sys.gc::ios-wd-ioctl #x1003 0 0 #xFFFFFFF0 32))
        (w-cfg  (sys.gc::ios-wd-ioctl #x1005 #xFFFFFFFE 4 0 0))
        (w-rad  (sys.gc::ios-wd-ioctl #x100B 0 0 #xFFFFFFFE 4))
        (w-asc  (sys.gc::ios-wd-ioctl #x100C 0 0 #xFFFFFFFE 4))
        (w-ch   (sys.gc::ios-wd-ioctl #x100F 0 0 #xFFFFFFFE 4))
        (w-info (sys.gc::ios-wd-ioctl #x100E 0 0 #xFFFFFFF0 #x90))
        (w-v    (sys.gc::ios-wd-ioctlv #x1001 0 1 #xFFFFFFFC)))
    (sys.gc::gc-write32 in 11)
    (let ((sc1 (sys.gc::ios-wd-ioctl #x1005 in 4 0 0)))
      (sys.gc::ios-wd-ioctl #x1001 0 0 out 4)
      (let ((m1 (sys.gc::gc-read32 out)))
        (sys.gc::ios-wd-ioctl #x100F 0 0 out 4)
        (let ((ch1 (sys.gc::gc-read32 out)))
          (sys.gc::gc-write32 in #x00020013) ; out-of-range channel 19 must not clamp over 11
          (sys.gc::ios-wd-ioctl #x1005 in 4 0 0)
          (sys.gc::ios-wd-ioctl #x1001 0 0 out 4)
          (let ((m2 (sys.gc::gc-read32 out)))
            (sys.gc::ios-wd-ioctl #x100F 0 0 out 4)
            (let ((ch2 (sys.gc::gc-read32 out))
                  (info-rc (sys.gc::ios-wd-ioctl #x100E 0 0 out #x90)))
              (let ((ch-mask (logior (ash (sys.gc::gc-read8 (+ out 8)) 8)
                                     (sys.gc::gc-read8 (+ out 9)))))
                (format t "wd-guard: wrap ~X/~X/~X/~X/~X/~X/~X/~X/~X cfg ~D/~X/~D clamp ~X/~D info ~D/~X/~X/~X~%"
                        w-mode w-link w-scan w-cfg w-rad w-asc w-ch w-info w-v
                        sc1 m1 ch1 m2 ch2
                        info-rc (sys.gc::gc-read8 (+ out 1))
                        (sys.gc::gc-read8 (+ out 6)) ch-mask)))))))))

;; 4. /dev/net/ncd/manage lock/unlock/MAC + /dev/net/kd/request & /dev/net/kd/time RTC round-trip.
;; UNVERIFIED against live IOS NCD/KD modules.
(sys.gc::ios-net-reset)
(let ((vec #x10020300)
      (in  #x10020340)
      (out #x10020360))
  (let ((w-ncd (sys.gc::ios-ncd-ioctlv #x01 0 1 #xFFFFFFFC))
        (w-kd  (sys.gc::ios-kd-ioctl #x01 0 0 #xFFFFFFFE 4))
        (w-kt  (sys.gc::ios-kd-time-ioctl #x14 0 0 #xFFFFFFF8 12)))
    (b50-set-vec vec 0 out 4)
    (let ((l-rc (sys.gc::ios-ncd-ioctlv #x01 0 1 vec))
          (l-v  (sys.gc::gc-read32 out)))
      (let ((u-rc (sys.gc::ios-ncd-ioctlv #x02 0 1 vec))
            (u-v  (sys.gc::gc-read32 out)))
        (b50-set-vec vec 0 out 6)
        (let ((m-rc (sys.gc::ios-ncd-ioctlv #x06 0 1 vec))
              (m1   (sys.gc::gc-read8 (+ out 1)))
              (m2   (sys.gc::gc-read8 (+ out 2)))
              (m5   (sys.gc::gc-read8 (+ out 5))))
          (sys.gc::gc-write32 in #x22334455)
          (sys.gc::ios-kd-time-ioctl #x17 in 4 0 0)
          (let ((kt-rc (sys.gc::ios-kd-time-ioctl #x15 0 0 out 12))
                (rtc   (sys.gc::gc-read32 (+ out 8))))
            (format t "ncd-kd: wrap ~X/~X/~X lock ~D/~D/~D/~D mac ~D/~X/~X/~X rtc ~D/~X~%"
                    w-ncd w-kd w-kt
                    l-rc l-v u-rc u-v
                    m-rc m1 m2 m5
                    kt-rc rtc)))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
