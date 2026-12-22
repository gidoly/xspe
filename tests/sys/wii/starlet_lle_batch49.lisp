;;;; starlet_lle_batch49.lisp - Wii LLE Batch 49: /dev/di ipc-range-ok guards &
;;;; inquiry/BCA/cover/error state, /dev/stm/immediate & /dev/stm/eventhook IPC
;;;; guards & release handshake, /dev/sdio/slot0 WRITEHCREG/READHCREG & clock/
;;;; present-state masking, and /dev/usb/ven, /dev/usb/hid, /dev/usb/oh0 stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun b49-set-vec (vec-pa idx ptr len)
  (sys.gc::gc-write32 (+ vec-pa (* idx 8)) ptr)
  (sys.gc::gc-write32 (+ vec-pa (* idx 8) 4) len))

;; 1. /dev/di ipc-range-ok u32-wrap guards, inquiry/BCA/cover, and error clear.
;; UNVERIFIED against live IOS DI module.
(gc-reset)
(starlet-reset)
(let ((in  #x10020000)
      (out #x10020100)
      (vec #x10020200))
  (sys.gc::gc-write32 in 0)
  (sys.gc::gc-write32 (+ in 4) 32)
  (sys.gc::gc-write32 (+ in 8) 0)
  (b49-set-vec vec 0 #xFFFFFFFC 8)
  (let ((w-id  (sys.gc::ios-handle-di-ioctl #x70 0 0 #xFFFFFFF0 32))
        (w-cvr (sys.gc::ios-handle-di-ioctl #x7A 0 0 #xFFFFFFFE 4))
        (w-st  (sys.gc::ios-handle-di-ioctl #x95 0 0 #xFFFFFFFD 4))
        (w-ct  (sys.gc::ios-handle-di-ioctl #x96 0 0 #xFFFFFFFE 4))
        (w-err (sys.gc::ios-handle-di-ioctl #xE0 0 0 #xFFFFFFFE 4))
        (w-rd  (sys.gc::ios-handle-di-ioctl #x71 in 12 #xFFFFFFF0 32))
        (w-urd (sys.gc::ios-handle-di-ioctl #x8D in 12 #xFFFFFFF0 32))
        (w-v   (sys.gc::ios-handle-di-ioctlv #x8B 1 1 #xFFFFFFF8))
        (w-i0  (sys.gc::ios-handle-di-ioctlv #x8B 1 0 vec))
        (inq-rc (sys.gc::ios-handle-di-ioctl #x12 0 0 out 32)))
    (let ((inq-w0 (sys.gc::gc-read32 out))
          (inq-w1 (sys.gc::gc-read32 (+ out 4)))
          (bca-rc (sys.gc::ios-handle-di-ioctl #x7E 0 0 out 64)))
      (let ((bca-55 (sys.gc::gc-read8 (+ out 55)))
            (cvr-rc (sys.gc::ios-handle-di-ioctl #x88 0 0 out 4)))
        (let ((cvr-v (sys.gc::gc-read32 out))
              (id-rc (sys.gc::ios-handle-di-ioctl #x70 0 0 out 32)))
          (let ((re-rc (sys.gc::ios-handle-di-ioctl #xE0 0 0 out 4)))
            (let ((re-v (sys.gc::gc-read32 out)))
              (sys.gc::ios-handle-di-ioctl #xE0 0 0 out 4)
              (let ((re-clr (sys.gc::gc-read32 out)))
                (format t "di-guard: wrap ~X/~X/~X/~X/~X/~X/~X/~X/~X inq ~D/~X/~X bca ~D/~D cvr ~D/~D id ~D err ~D/~X/~D~%"
                        w-id w-cvr w-st w-ct w-err w-rd w-urd w-v w-i0
                        inq-rc inq-w0 inq-w1 bca-rc bca-55 cvr-rc cvr-v id-rc
                        re-rc re-v re-clr)))))))))

;; 2. /dev/stm/immediate & /dev/stm/eventhook IPC guards, LED/dimming, and release handshake.
;; UNVERIFIED against live IOS STM module.
(let ((in  #x10020300)
      (out #x10020320)
      (req #x10020340))
  (let ((w-out (sys.gc::ios-stm-ioctl #x3001 0 0 #xFFFFFFFE 4))
        (w-led (sys.gc::ios-stm-ioctl #x2005 #xFFFFFFFE 4 0 0))
        (w-dim (sys.gc::ios-stm-ioctl #x5001 #xFFFFFFFE 4 0 0))
        (w-fl  (sys.gc::ios-stm-ioctl #x6001 #xFFFFFFFE 4 0 0))
        (w-eh  (sys.gc::ios-handle-ioctl req 0 9 #x1000 0 0 #xFFFFFFFE 4)))
    (sys.gc::gc-write32 in 3)
    (let ((led-rc (sys.gc::ios-stm-ioctl #x2005 in 4 0 0))
          (led-v  sys.gc::*stm-led-mode*))
      (sys.gc::gc-write32 in 1)
      (let ((dset-rc (sys.gc::ios-stm-ioctl #x5001 in 4 0 0)))
        (sys.gc::gc-write32 out 0)
        (let ((dget-rc (sys.gc::ios-stm-ioctl #x5002 0 0 out 4))
              (dget-v  (sys.gc::gc-read32 out)))
          (sys.gc::gc-write32 in 7)
          (let ((fl-rc (sys.gc::ios-stm-ioctl #x6001 in 4 0 0))
                (fl-v  sys.gc::*stm-led-flash*))
            (sys.gc::gc-write32 req 6)
            (let ((eh1 (sys.gc::ios-handle-ioctl req 0 9 #x1000 0 0 0 0))
                  (st1 sys.gc::*stm-eh-pending*))
              (let ((eh2 (sys.gc::ios-handle-ioctl req 0 9 #x1000 0 0 0 0))
                    (rel (sys.gc::ios-stm-ioctl #x3002 0 0 0 0)))
                (format t "stm-guard: wrap ~X/~X/~X/~X/~X led ~D/~D dim ~D/~D/~D fl ~D/~D eh ~X/~D/~X/~D/~D~%"
                        w-out w-led w-dim w-fl w-eh
                        led-rc led-v dset-rc dget-rc dget-v fl-rc fl-v
                        eh1 st1 eh2 rel sys.gc::*stm-eh-pending*)))))))))

;; 3. /dev/sdio/slot0 ipc-range-ok guards, CLOCK_CONTROL/PRESENT_STATE masking, and status.
;; UNVERIFIED against live IOS SDIO driver.
(sys.gc::ios-sdio-reset)
(let ((in  #x10020400)
      (out #x10020440))
  (let ((w-wr (sys.gc::ios-sdio-ioctl #x01 #xFFFFFFF0 20 0 0))
        (w-rd (sys.gc::ios-sdio-ioctl #x02 #xFFFFFFF4 16 out 4)))
    (sys.gc::gc-write32 in #x2C)
    (sys.gc::gc-write32 (+ in 12) 2)
    (sys.gc::gc-write32 (+ in 16) #x0001)
    (let ((cw-rc (sys.gc::ios-sdio-ioctl #x01 in 20 0 0))
          (cr-rc (sys.gc::ios-sdio-ioctl #x02 in 16 out 4))
          (cr-v  (sys.gc::gc-read32 out)))
      (sys.gc::gc-write32 in #x24)
      (sys.gc::gc-write32 (+ in 12) 4)
      (sys.gc::gc-write32 (+ in 16) #x00010004)
      (let ((pw-rc (sys.gc::ios-sdio-ioctl #x01 in 20 0 0))
            (pr-rc (sys.gc::ios-sdio-ioctl #x02 in 16 out 4))
            (pr-v  (sys.gc::gc-read32 out)))
        (sys.gc::gc-write32 in 25000000)
        (let ((clk-rc (sys.gc::ios-sdio-ioctl #x06 in 4 0 0)))
          (sys.gc::gc-write32 in 4)
          (let ((bw-rc  (sys.gc::ios-sdio-ioctl #x09 in 4 0 0))
                (st-rc  (sys.gc::ios-sdio-ioctl #x0B 0 0 out 4)))
            (let ((st-v   (sys.gc::gc-read32 out))
                  (cmd-i  (sys.gc::ios-sdio-ioctl #x07 0 0 0 0))
                  (cmd-iv (sys.gc::ios-sdio-ioctlv #x07))
                  (rst-rc (sys.gc::ios-sdio-ioctl #x04 0 0 out 4)))
              (let ((rst-v  (sys.gc::gc-read32 out))
                    (ocr-rc (sys.gc::ios-sdio-ioctl #x0C 0 0 out 4)))
                (format t "sdio-guard: wrap ~X/~X clk ~D/~D/~X ps ~D/~D/~X cfg ~D/~D st ~D/~D cmd ~X/~X rst ~D/~D ocr ~D/~D~%"
                        w-wr w-rd cw-rc cr-rc cr-v pw-rc pr-rc pr-v
                        clk-rc bw-rc st-rc st-v cmd-i cmd-iv
                        rst-rc rst-v ocr-rc (sys.gc::gc-read32 out))))))))))

;; 4. /dev/usb/ven, /dev/usb/hid (USBv5), and /dev/usb/oh0 (USBv0) stubs.
;; UNVERIFIED against live IOS USB drivers.
(sys.gc::ios-sdio-reset)
(let ((out #x10020500)
      (vec #x10020540))
  (let ((v-rc (sys.gc::ios-usbv5-ioctl 0 #x00 out 4))
        (v-val (sys.gc::gc-read32 out))
        (d0-a (sys.gc::ios-usbv5-ioctl 0 #x01 out 16))
        (d0-b (sys.gc::ios-usbv5-ioctl 0 #x01 out 16))
        (d1-a (sys.gc::ios-usbv5-ioctl 1 #x01 out 16))
        (d1-b (sys.gc::ios-usbv5-ioctl 1 #x01 out 16)))
    (sys.gc::ios-usbv5-on-open 0)
    (let ((d0-c (sys.gc::ios-usbv5-ioctl 0 #x01 out 16)))
      (b49-set-vec vec 0 out 4)
      (sys.gc::gc-write32 out 0)
      (let ((iv-ver (sys.gc::ios-usbv5-ioctlv #x00 0 1 vec))
            (iv-val (sys.gc::gc-read32 out))
            (iv-att (sys.gc::ios-usbv5-ioctlv #x06 0 0 0))
            (iv-ctl (sys.gc::ios-usbv5-ioctlv #x12 0 0 0)))
        (sys.gc::gc-write32 out #xDEADBEEF)
        (let ((o-dl (sys.gc::ios-usb-oh0-ioctl #x00 out 4))
              (o-dlv (sys.gc::gc-read32 out)))
          (sys.gc::gc-write32 out #xCAFEBABE)
          (let ((o-ps (sys.gc::ios-usb-oh0-ioctl #x01 out 4))
                (o-psv (sys.gc::gc-read32 out))
                (o-rd (sys.gc::ios-usb-oh0-ioctl #x02 out 16))
                (ov-dl (sys.gc::ios-usb-oh0-ioctlv #x00 0 1 vec))
                (ov-ct (sys.gc::ios-usb-oh0-ioctlv #x03 0 0 0))
                (ov-su (sys.gc::ios-usb-oh0-ioctlv #x07 0 0 0)))
            (format t "usb-stub: v5 ~D/~X dc ~D/~X/~D/~X/~D iv ~D/~X/~D/~X oh0 ~D/~D/~D/~D/~D ov ~D/~X/~D~%"
                    v-rc v-val d0-a d0-b d1-a d1-b d0-c
                    iv-ver iv-val iv-att iv-ctl
                    o-dl o-dlv o-ps o-psv o-rd
                    ov-dl ov-ct ov-su)))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
