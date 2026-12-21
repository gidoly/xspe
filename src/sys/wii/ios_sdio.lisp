;;;; ios_sdio.lisp - Wii IOS /dev/sdio/slot0 SDHC HLE, /dev/usb/ven & /dev/usb/hid USBv5 and /dev/usb/oh0 stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after ios_fs.lisp and before hollywood.lisp (package :sys.gc).
;;;; Status: UNVERIFIED against live Wii titles (exercised by tests/sys/wii/sdio.lisp and stm_usb.lisp).
;;;; Provides:
;;;;   - /dev/sdio/slot0 front SDHC slot HLE (no card inserted: PRESENT_STATE bit 16 = 0,
;;;;     CLOCK_CONTROL bit 1 = 1 internal clock stable, GETSTATUS = 00000002h,
;;;;     SENDCMD / IOCTLV SENDCMD = -2 / FFFFFFFEh)
;;;;   - /dev/usb/ven and /dev/usb/hid minimal USBv5 stubs (GETVERSION = 00050001h,
;;;;     GETDEVICECHANGE deferred via +IPC-PENDING+, SHUTDOWN = 0)
;;;;   - /dev/usb/oh0 minimal USBv0 hub stub (GETDEVLIST = 0 devices, GETRHPORTSTATUS = 0)

(in-package :sys.gc)

(defconstant +sdio-no-card+ #xFFFFFFFE)         ; -2: card not present / timeout
(defconstant +sdio-status-no-card+ #x00000002)  ; SDIO_STATUS_CARD_NOT_INSERTED (bit 1 = no card, bit 0 = 0)
(defconstant +usbv5-version+ #x00050001)        ; IOS58 USBv5 version

(declaim (type (simple-array u8 (256)) *sdio-hcreg*)
         (type u32 *sdio-clk* *sdio-bus-width*))

(defparameter *sdio-hcreg* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *sdio-clk* 0)
(defparameter *sdio-bus-width* 0)

(defun ios-sdio-reset ()
  "reset SDHC host controller registers and clock/bus-width state"
  (dotimes (i 256) (setf (aref *sdio-hcreg* i) 0))
  (setq *sdio-clk* 0 *sdio-bus-width* 0)
  nil)

(defun sdio-hcreg-write (reg width val)
  "write WIDTH bytes (1, 2, or 4) of VAL into *SDIO-HCREG* at offset REG"
  (declare (type u32 reg width val))
  (cond ((and (= width 1) (< reg 256))
         (setf (aref *sdio-hcreg* reg) (logand val #xFF)))
        ((and (= width 2) (<= (+ reg 2) 256))
         (setf (aref *sdio-hcreg* reg) (logand val #xFF)
               (aref *sdio-hcreg* (+ reg 1)) (logand (ash val -8) #xFF)))
        ((<= (+ reg 4) 256)
         (setf (aref *sdio-hcreg* reg) (logand val #xFF)
               (aref *sdio-hcreg* (+ reg 1)) (logand (ash val -8) #xFF)
               (aref *sdio-hcreg* (+ reg 2)) (logand (ash val -16) #xFF)
               (aref *sdio-hcreg* (+ reg 3)) (logand (ash val -24) #xFF))))
  nil)

(defun sdio-hcreg-read (reg width)
  "read WIDTH bytes (1, 2, or 4) from *SDIO-HCREG* at offset REG"
  (declare (type u32 reg width))
  (let ((v (cond ((and (= width 1) (< reg 256))
                  (the u32 (aref *sdio-hcreg* reg)))
                 ((and (= width 2) (<= (+ reg 2) 256))
                  (logior (the u32 (aref *sdio-hcreg* reg))
                          (ash (the u32 (aref *sdio-hcreg* (+ reg 1))) 8)))
                 ((<= (+ reg 4) 256)
                  (logior (the u32 (aref *sdio-hcreg* reg))
                          (ash (the u32 (aref *sdio-hcreg* (+ reg 1))) 8)
                          (ash (the u32 (aref *sdio-hcreg* (+ reg 2))) 16)
                          (ash (the u32 (aref *sdio-hcreg* (+ reg 3))) 24)))
                 (t 0))))
    (declare (type u32 v))
    ;; PRESENT_STATE (+0x24): bit 16 = 0 (no SD card inserted)
    (when (= reg #x24)
      (setq v (logandc2 v #x00010000)))
    ;; CLOCK_CONTROL (+0x2C): bit 1 = 1 (internal clock stable)
    (when (= reg #x2C)
      (setq v (logior v #x0002)))
    v))

(defun ios-sdio-ioctl (ioctl in-pa in-len out-pa out-len)
  "IOS_IOCTL handler for /dev/sdio/slot0"
  (declare (type u32 ioctl in-pa in-len out-pa out-len))
  (case ioctl
    (#x01                               ; IOCTL_SDIO_WRITEHCREG
     (if (and (/= in-pa 0) (>= in-len 20))
         (progn
           (sdio-hcreg-write (gc-read32 in-pa)
                             (gc-read32 (+ in-pa 12))
                             (gc-read32 (+ in-pa 16)))
           +ipc-ok+)
         +ipc-einval+))
    (#x02                               ; IOCTL_SDIO_READHCREG
     (if (and (/= in-pa 0) (>= in-len 16) (/= out-pa 0) (>= out-len 4))
         (progn
           (gc-write32 out-pa (sdio-hcreg-read (gc-read32 in-pa)
                                               (gc-read32 (+ in-pa 12))))
           +ipc-ok+)
         +ipc-einval+))
    (#x04                               ; IOCTL_SDIO_RESETCARD
     (when (and (/= out-pa 0) (>= out-len 4))
       (gc-write32 out-pa 0))
     +ipc-ok+)
    (#x06                               ; IOCTL_SDIO_SETCLK
     (when (and (/= in-pa 0) (>= in-len 4))
       (setq *sdio-clk* (gc-read32 in-pa)))
     +ipc-ok+)
    (#x07                               ; IOCTL_SDIO_SENDCMD
     +sdio-no-card+)
    (#x09                               ; IOCTL_SDIO_SETBUSWIDTH
     (when (and (/= in-pa 0) (>= in-len 4))
       (setq *sdio-bus-width* (gc-read32 in-pa)))
     +ipc-ok+)
    (#x0B                               ; IOCTL_SDIO_GETSTATUS
     (when (and (/= out-pa 0) (>= out-len 4))
       (gc-write32 out-pa +sdio-status-no-card+))
     +ipc-ok+)
    (#x0C                               ; IOCTL_SDIO_GETOCR
     (when (and (/= out-pa 0) (>= out-len 4))
       (gc-write32 out-pa 0))
     +ipc-ok+)
    (t +ipc-einval+)))

(defun ios-sdio-ioctlv (ioctl)
  "IOS_IOCTLV handler for /dev/sdio/slot0"
  (declare (type u32 ioctl))
  (if (= ioctl #x07)                    ; IOCTLV_SDIO_SENDCMD
      +sdio-no-card+
      +ipc-einval+))

(defun ios-usbv5-ioctl (ioctl out-pa out-len)
  "IOS_IOCTL handler for /dev/usb/ven and /dev/usb/hid (USBv5 minimal stub)"
  (declare (type u32 ioctl out-pa out-len))
  (case ioctl
    (#x00                               ; USBV5_GETVERSION
     (when (and (/= out-pa 0) (>= out-len 4))
       (gc-write32 out-pa +usbv5-version+))
     +ipc-ok+)
    (#x01                               ; USBV5_GETDEVICECHANGE (deferred until hotplug)
     +ipc-pending+)
    (#x02                               ; USBV5_SHUTDOWN
     +ipc-ok+)
    (t +ipc-einval+)))

(defun ios-usb-oh0-ioctl (ioctl out-pa out-len)
  "IOS_IOCTL handler for /dev/usb/oh0 (USBv0 minimal hub stub)"
  (declare (type u32 ioctl out-pa out-len))
  (case ioctl
    (#x00                               ; USBV0_GETDEVLIST
     (when (/= out-pa 0)
       (cond ((>= out-len 4) (gc-write32 out-pa 0))
             ((>= out-len 1) (gc-write8 out-pa 0))))
     +ipc-ok+)
    (#x01                               ; USBV0_GETRHPORTSTATUS
     (when (and (/= out-pa 0) (>= out-len 4))
       (gc-write32 out-pa 0))
     +ipc-ok+)
    (t +ipc-einval+)))

(defun ios-usb-oh0-ioctlv (ioctl in-cnt out-cnt vec-pa)
  "IOS_IOCTLV handler for /dev/usb/oh0 (USBv0 minimal hub stub)"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  (if (= ioctl #x00)                    ; USBV0_GETDEVLIST
      (progn
        (when (> out-cnt 0)
          (let* ((out0-off (* 8 in-cnt))
                 (out0-pa (gc-read32 (+ vec-pa out0-off)))
                 (out0-len (gc-read32 (+ vec-pa out0-off 4))))
            (declare (type u32 out0-off out0-pa out0-len))
            (when (/= out0-pa 0)
              (cond ((>= out0-len 4) (gc-write32 out0-pa 0))
                    ((>= out0-len 1) (gc-write8 out0-pa 0))))))
        (when (> out-cnt 1)
          (let* ((out1-off (* 8 (+ in-cnt 1)))
                 (out1-pa (gc-read32 (+ vec-pa out1-off)))
                 (out1-len (gc-read32 (+ vec-pa out1-off 4))))
            (declare (type u32 out1-off out1-pa out1-len))
            (when (/= out1-pa 0)
              (cond ((>= out1-len 4) (gc-write32 out1-pa 0))
                    ((>= out1-len 1) (gc-write8 out1-pa 0))))))
        +ipc-ok+)
      +ipc-einval+))
