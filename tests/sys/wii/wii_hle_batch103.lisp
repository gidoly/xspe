;;;; wii_hle_batch103.lisp - Wii HLE/MLE IOS Batch 103: /dev/usb/ven, /dev/usb/hid, /dev/usb/oh0, /dev/stm/immediate, /dev/stm/eventhook, and /dev/wl0 integration.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(defun b103-write-cstr (pa s)
  (declare (type u32 pa))
  (let ((n (length s)))
    (declare (type u32 n))
    (dotimes (i n)
      (gc-write8 (+ pa i) (char-code (char s i))))
    (gc-write8 (+ pa n) 0)))

(gc-reset)

(let ((path #x10000)
      (req  #x10100)
      (vec  #x10200)
      (in   #x10300)
      (out  #x10400))
  (declare (type u32 path req vec in out))

  ;; 1. /dev/usb/ven (GETVERSION, GETDEVICECHANGE, SHUTDOWN, invalid ioctl)
  (b103-write-cstr path "/dev/usb/ven")
  (let ((venfd (ios-open path 0)))
    (declare (type u32 venfd))
    (gc-write32 out 0)
    (let ((rv (ios-usbv5-ioctl 0 #x00 out 4))
          (ver (gc-read32 out))
          (rc1 (ios-usbv5-ioctl 0 #x01 (+ out 4) 4))
          (rc2 (ios-usbv5-ioctl 0 #x01 (+ out 4) 4))
          (rsh (ios-usbv5-ioctl 0 #x02 0 0))
          (rc3 (ios-usbv5-ioctl 0 #x01 (+ out 4) 4))
          (rbad (ios-usbv5-ioctl 0 #x7F 0 0)))
      (format t "ven: open ~D ver ~D ~8,'0X chg ~D ~8,'0X shut ~D chg2 ~D bad ~8,'0X~%"
              venfd rv ver rc1 rc2 rsh rc3 rbad))

    ;; 2. /dev/usb/hid (GETVERSION, GETDEVICECHANGE, invalid ioctl)
    (b103-write-cstr path "/dev/usb/hid")
    (let ((hidfd (ios-open path 0)))
      (declare (type u32 hidfd))
      (gc-write32 out 0)
      (let ((rv (ios-usbv5-ioctl 1 #x00 out 4))
            (ver (gc-read32 out))
            (rc1 (ios-usbv5-ioctl 1 #x01 (+ out 4) 4))
            (rc2 (ios-usbv5-ioctl 1 #x01 (+ out 4) 4))
            (rbad (ios-usbv5-ioctl 1 #x7F 0 0)))
        (format t "hid: open ~D ver ~D ~8,'0X chg ~D ~8,'0X bad ~8,'0X~%"
                hidfd rv ver rc1 rc2 rbad))

      ;; 3. /dev/usb/oh0 (GETDEVLIST, GETRHPORTSTATUS, CTRL ENOENT, invalid ioctl)
      (b103-write-cstr path "/dev/usb/oh0")
      (let ((oh0fd (ios-open path 0)))
        (declare (type u32 oh0fd))
        (gc-write32 out #xDEADBEEF)
        (gc-write32 (+ out 4) #xCAFEBABE)
        (let ((rdl (ios-usb-oh0-ioctl #x00 out 4))
              (vdl (gc-read32 out))
              (rps (ios-usb-oh0-ioctl #x01 (+ out 4) 4))
              (vps (gc-read32 (+ out 4)))
              (rctrl (ios-usb-oh0-ioctlv #x03 0 0 vec))
              (rbad (ios-usb-oh0-ioctl #x7F 0 0)))
          (format t "oh0: open ~D list ~D ~D port ~D ~D ctrl ~8,'0X bad ~8,'0X~%"
                  oh0fd rdl vdl rps vps rctrl rbad))

        ;; 4. /dev/stm/immediate (VI dim set/get, LED mode, HOTRESET, READVER, invalid ioctl)
        (b103-write-cstr path "/dev/stm/immediate")
        (let ((stmfd (ios-open path 0)))
          (declare (type u32 stmfd))
          (gc-write32 in 1)
          (let ((rvds (ios-stm-ioctl #x5001 in 4 out 4))
                (rvdg (ios-stm-ioctl #x5002 0 0 (+ out 4) 4))
                (vdim (gc-read32 (+ out 4))))
            (gc-write32 in 2)
            (let ((rled (ios-stm-ioctl #x2005 in 4 out 4))
                  (lmode *stm-led-mode*)
                  (rpwr (ios-stm-ioctl #x2001 0 0 out 4))
                  (rver (ios-stm-ioctl #x7001 0 0 (+ out 8) 4))
                  (rbad (ios-stm-ioctl #x7FFF 0 0 out 4)))
              (format t "stm: open ~D dim ~D ~D ~D led ~D ~D pwr ~D ver ~D bad ~8,'0X~%"
                      stmfd rvds rvdg vdim rled lmode rpwr rver rbad)))

          ;; 5. /dev/stm/eventhook (wrap guard, invalid ioctl, register, dup reject, close clear)
          (b103-write-cstr path "/dev/stm/eventhook")
          (let ((ehfd (ios-open path 0)))
            (declare (type u32 ehfd))
            (let ((rwrap (ios-handle-ioctl #xFFFFFFFE ehfd 9 #x1000 0 0 out 4))
                  (rbad (ios-handle-ioctl req ehfd 9 #x7FFF 0 0 out 4)))
              (gc-write32 req #xCAFEBABE)
              (let ((rreg (ios-handle-ioctl req ehfd 9 #x1000 0 0 out 4))
                    (p1 *stm-eh-pending*)
                    (rdup (ios-handle-ioctl req ehfd 9 #x1000 0 0 out 4))
                    (cl-eh (ios-close ehfd))
                    (p2 *stm-eh-pending*))
                (format t "eh: open ~D wrap ~8,'0X bad ~8,'0X reg ~8,'0X p1 ~D dup ~8,'0X cl ~D p2 ~D~%"
                        ehfd rwrap rbad rreg p1 rdup cl-eh p2)))

            ;; 6. /dev/wl0 (WD_GetInfo, WD_GetChannel)
            (b103-write-cstr path "/dev/wl0")
            (let ((wlfd (ios-open path 0)))
              (declare (type u32 wlfd))
              (let ((rinfo (ios-wd-ioctl #x100E 0 0 out 10))
                    (rch (ios-wd-ioctl #x100F 0 0 (+ out 16) 4))
                    (ch (gc-read32 (+ out 16))))
                (format t "wl0: open ~D info ~D ch ~D ~D~%"
                        wlfd rinfo rch ch))

              ;; 7. Clean close of all remaining FDs and unknown I/O counter check
              (format t "close-all: ~D ~D ~D ~D ~D~%"
                      (ios-close venfd) (ios-close hidfd) (ios-close oh0fd)
                      (ios-close stmfd) (ios-close wlfd))
              (format t "io-unknown: ~D~%" *io-unknown-count*)))))))

  (format t "hle-batch103: done~%"))
