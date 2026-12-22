;;;; starlet_lle_batch80.lisp - Wii LLE Batch 80: IOS /dev/sdio/slot0 and
;;;; /dev/usb/{ven,hid,oh0,kbd} width, bounds, wrap, shutdown, and null-pointer guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; UNVERIFIED against live commercial Wii IOS /dev/sdio and /dev/usb error codes.
(defun b80-set-vec (vec idx ptr len)
  (declare (type u32 vec idx ptr len))
  (let ((off (+ vec (ash idx 3))))
    (declare (type u32 off))
    (sys.gc::gc-write32 off ptr)
    (sys.gc::gc-write32 (+ off 4) len))
  nil)

(gc-reset)
(starlet-reset)
(sys.gc::ios-sdio-reset)

(let ((in  #x10020000)
      (out #x10020100)
      (vec #x10020200))
  (declare (type u32 in out vec))

  ;; 1. sdio-hcreg-write / sdio-hcreg-read invalid width guards (must not silently do 4-byte access)
  (sys.gc::sdio-hcreg-write #x20 4 #x11223344)
  (sys.gc::sdio-hcreg-write #x20 0 #xAABBCCDD)
  (sys.gc::sdio-hcreg-write #x20 3 #xEEFF0011)
  (let ((keep  (sys.gc::sdio-hcreg-read #x20 4))
        (rd0   (sys.gc::sdio-hcreg-read #x20 0))
        (rd3   (sys.gc::sdio-hcreg-read #x20 3))
        (rd8   (sys.gc::sdio-hcreg-read #x20 8)))
    (format t "b80-sdio-w: keep=~8,'0X r0=~D r3=~D r8=~D~%" keep rd0 rd3 rd8))

  ;; 2. IOCTL_SDIO_SENDCMD & ios-sdio-ioctlv-checked bounds/wrap guards
  (let ((cmd-ok  (sys.gc::ios-sdio-ioctl #x07 in 36 out 16))
        (cmd-ni  (sys.gc::ios-sdio-ioctl #x07 0 4 0 0))
        (cmd-wi  (sys.gc::ios-sdio-ioctl #x07 #xFFFFFFFC 8 0 0))
        (cmd-no  (sys.gc::ios-sdio-ioctl #x07 0 0 0 4))
        (cmd-wo  (sys.gc::ios-sdio-ioctl #x07 0 0 #xFFFFFFFC 8))
        (iv-big  (sys.gc::ios-sdio-ioctlv-checked #x07 33 0 vec))
        (iv-bgo  (sys.gc::ios-sdio-ioctlv-checked #x07 0 33 vec))
        (iv-nul  (sys.gc::ios-sdio-ioctlv-checked #x07 1 0 0))
        (iv-wrp  (sys.gc::ios-sdio-ioctlv-checked #x07 1 0 #xFFFFFFFC))
        (iv-ok0  (sys.gc::ios-sdio-ioctlv-checked #x07 0 0 0)))
    (b80-set-vec vec 0 in 36)
    (b80-set-vec vec 1 out 16)
    (let ((iv-ok1 (sys.gc::ios-sdio-ioctlv-checked #x07 1 1 vec))
          (iv-bad (sys.gc::ios-sdio-ioctlv-checked #x99 1 1 vec)))
      (format t "b80-sdio-cmd: ok=~8,'0X ni=~8,'0X wi=~8,'0X no=~8,'0X wo=~8,'0X iv=~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X~%"
              cmd-ok cmd-ni cmd-wi cmd-no cmd-wo
              iv-big iv-bgo iv-nul iv-wrp iv-ok0 iv-ok1 iv-bad)))

  ;; 3. /dev/usb/ven & /dev/usb/hid USBV5_SHUTDOWN resets devchange-seen flag
  (let ((d0-a (sys.gc::ios-usbv5-ioctl 0 #x01 out 16))
        (d0-b (sys.gc::ios-usbv5-ioctl 0 #x01 out 16))
        (d1-a (sys.gc::ios-usbv5-ioctl 1 #x01 out 16))
        (d1-b (sys.gc::ios-usbv5-ioctl 1 #x01 out 16))
        (sh0  (sys.gc::ios-usbv5-ioctl 0 #x02 0 0))
        (d0-c (sys.gc::ios-usbv5-ioctl 0 #x01 out 16))
        (d1-c (sys.gc::ios-usbv5-ioctl 1 #x01 out 16))
        (sh1  (sys.gc::ios-usbv5-ioctl 1 #x02 0 0))
        (d1-d (sys.gc::ios-usbv5-ioctl 1 #x01 out 16))
        (iv-w (sys.gc::ios-usbv5-ioctlv #x00 0 1 #xFFFFFFFC))
        (iv-b (sys.gc::ios-usbv5-ioctlv #x00 33 0 vec)))
    (format t "b80-usbv5: s0=~D/~8,'0X/~D/~D s1=~D/~8,'0X/~8,'0X/~D/~D iv=~8,'0X/~8,'0X~%"
            d0-a d0-b sh0 d0-c d1-a d1-b d1-c sh1 d1-d iv-w iv-b))

  ;; 4. /dev/usb/oh0 wrap/bounds guards
  (let ((dl-n (sys.gc::ios-usb-oh0-ioctl #x00 0 4))
        (dl-w (sys.gc::ios-usb-oh0-ioctl #x00 #xFFFFFFFE 4))
        (rh-w (sys.gc::ios-usb-oh0-ioctl #x01 #xFFFFFFFE 4))
        (rd-w (sys.gc::ios-usb-oh0-ioctl #x02 #xFFFFFFFE 8))
        (ov-w (sys.gc::ios-usb-oh0-ioctlv #x00 0 1 #xFFFFFFFC)))
    (format t "b80-oh0: dl=~8,'0X/~8,'0X rh=~8,'0X rd=~8,'0X ov=~8,'0X~%"
            dl-n dl-w rh-w rd-w ov-w))

  ;; 5. /dev/usb/kbd null-pointer-with-nonzero-length LED ioctl guards + wrap/empty read
  (let ((k-ns (sys.gc::ios-kbd-ioctl #x00 0 4 0 0))
        (k-ng (sys.gc::ios-kbd-ioctl #x01 0 0 0 4))
        (k-zs (sys.gc::ios-kbd-ioctl #x00 0 0 0 0))
        (k-zg (sys.gc::ios-kbd-ioctl #x01 0 0 0 0))
        (k-ws (sys.gc::ios-kbd-ioctl #x00 #xFFFFFFFE 4 0 0))
        (k-wg (sys.gc::ios-kbd-ioctl #x01 0 0 #xFFFFFFFE 4)))
    (sys.gc::gc-write8 in #x07)
    (let ((ok-s (sys.gc::ios-kbd-ioctl #x00 in 1 0 0))
          (ok-g (sys.gc::ios-kbd-ioctl #x01 0 0 out 1))
          (led  (sys.gc::gc-read8 out)))
      (dotimes (i 16) (sys.gc::gc-write8 (+ out i) #xCC))
      (let ((e-rd (sys.gc::ios-kbd-read out 16))
            (e-b0 (sys.gc::gc-read8 out))
            (p-rc (sys.gc::ios-kbd-push-event 2 #x02 #x04 #x05)))
        (let ((d-rd (sys.gc::ios-kbd-read out 16))
              (d-ty (sys.gc::gc-read32 out))
              (d-md (sys.gc::gc-read8 (+ out 8)))
              (d-k0 (sys.gc::gc-read8 (+ out 10)))
              (d-k1 (sys.gc::gc-read8 (+ out 11))))
          (format t "b80-kbd: nul=~8,'0X/~8,'0X z=~D/~D wrp=~8,'0X/~8,'0X led=~D/~D/~X rd=~D/~D/~D/~D/~D/~D/~D/~D~%"
                  k-ns k-ng k-zs k-zg k-ws k-wg ok-s ok-g led
                  e-rd e-b0 p-rc d-rd d-ty d-md d-k0 d-k1)))))

  (format t "b80-done: unmapped=~D unknown=~D~%"
          *starlet-unmapped* sys.gc::*io-unknown-count*))
