;;;; ios_usbv5.lisp - Wii IOS58 /dev/usb/ven & /dev/usb/hid USBv5 IOS_Ioctlv regression test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w8 (pa v) (gc-write8 pa v))

(defun write-cstr (pa s)
  (dotimes (i (length s))
    (w8 (+ pa i) (char-code (char s i))))
  (w8 (+ pa (length s)) 0))

(defun ipc-sync (req-pa)
  (w32 #x0D000000 req-pa)
  (w32 #x0D000004 #x11)
  (let ((res (r32 (+ req-pa 4))))
    (w32 #x0D000004 #x16)
    (w32 #x0D000030 +hw-irq-ipc+)
    res))

(defun ipc-open (req-pa path-pa path mode)
  (write-cstr path-pa path)
  (w32 req-pa 1)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) 0)
  (w32 (+ req-pa 12) path-pa)
  (w32 (+ req-pa 16) mode)
  (ipc-sync req-pa))

(defun ipc-close (req-pa fd)
  (w32 req-pa 2)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) fd)
  (ipc-sync req-pa))

(defun ipc-ioctlv (req-pa fd ioctl in-cnt out-cnt vec-pa)
  (w32 req-pa 7)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) fd)
  (w32 (+ req-pa 12) ioctl)
  (w32 (+ req-pa 16) in-cnt)
  (w32 (+ req-pa 20) out-cnt)
  (w32 (+ req-pa 24) vec-pa)
  (ipc-sync req-pa))

(gc-reset)
(dol-boot)
(w32 #x0D000034 +hw-irq-ipc+)
(w32 #x0D000004 #x10)

(let* ((req #x10001000)
       (path #x10001100)
       (vec #x10001200)
       (ven-fd (ipc-open req path "/dev/usb/ven" 0))
       (hid-fd (ipc-open req path "/dev/usb/hid" 0))
       (r-att (ipc-ioctlv req ven-fd #x06 0 0 vec))
       (r-alt (ipc-ioctlv req ven-fd #x07 1 0 vec))
       (r-sus (ipc-ioctlv req ven-fd #x08 1 0 vec))
       (r-ctrl (ipc-ioctlv req ven-fd #x12 1 1 vec))
       (r-bulk (ipc-ioctlv req ven-fd #x15 1 1 vec))
       (h-att (ipc-ioctlv req hid-fd #x06 0 0 vec))
       (h-intr (ipc-ioctlv req hid-fd #x13 1 1 vec))
       (c0 (ipc-close req ven-fd))
       (c1 (ipc-close req hid-fd)))
  (format t "usbv5-ven: fd=~D att=~D alt=~D sus=~D ctrl=~8,'0X bulk=~8,'0X~%"
          ven-fd r-att r-alt r-sus r-ctrl r-bulk)
  (format t "usbv5-hid: fd=~D att=~D intr=~8,'0X close=~D/~D~%"
          hid-fd h-att h-intr c0 c1))

(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
