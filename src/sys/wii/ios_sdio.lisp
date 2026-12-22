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
;;;;     first GETDEVICECHANGE completes with 0 devices, subsequent calls deferred via +IPC-PENDING+,
;;;;     SHUTDOWN = 0)
;;;;   - /dev/usb/oh0 minimal USBv0 hub stub (GETDEVLIST = 0 devices, GETRHPORTSTATUS = 0)
;;;;   - /dev/usb/kbd 16-slot ring buffer of 16-byte keyboard_event messages (UNVERIFIED live)

(in-package :sys.gc)

(defconstant +sdio-no-card+ #xFFFFFFFE)         ; -2: card not present / timeout
(defconstant +sdio-status-no-card+ #x00000002)  ; SDIO_STATUS_CARD_NOT_INSERTED (bit 1 = no card, bit 0 = 0)
(defconstant +usbv5-version+ #x00050001)        ; IOS58 USBv5 version

(declaim (type (simple-array u8 (256)) *sdio-hcreg* *kbd-q*)
         (type (simple-array u8 (2)) *usbv5-devchg-seen*)
         (type u32 *sdio-clk* *sdio-bus-width*
               *kbd-q-head* *kbd-q-tail* *kbd-q-count*)
         (type u8 *kbd-leds*))

(defparameter *sdio-hcreg* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *usbv5-devchg-seen* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *sdio-clk* 0)
(defparameter *sdio-bus-width* 0)
(defparameter *kbd-q* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *kbd-q-head* 0)
(defparameter *kbd-q-tail* 0)
(defparameter *kbd-q-count* 0)
(defparameter *kbd-leds* 0)

(defun ios-sdio-reset ()
  "reset SDHC host controller registers, clock/bus-width state, USBv5 devchange state, and /dev/usb/kbd queue"
  (dotimes (i 256)
    (setf (aref *sdio-hcreg* i) 0
          (aref *kbd-q* i) 0))
  (setf (aref *usbv5-devchg-seen* 0) 0
        (aref *usbv5-devchg-seen* 1) 0)
  (setq *sdio-clk* 0 *sdio-bus-width* 0
        *kbd-q-head* 0 *kbd-q-tail* 0 *kbd-q-count* 0
        *kbd-leds* 0)
  nil)

(defun ios-usbv5-on-open (slot)
  "reset first-call USBV5_GETDEVICECHANGE flag when /dev/usb/ven (0) or /dev/usb/hid (1) is opened"
  (declare (type u32 slot))
  (when (< slot 2)
    (setf (aref *usbv5-devchg-seen* slot) 0))
  nil)

(defun sdio-hcreg-write (reg width val)
  "write WIDTH bytes (1, 2, or 4) of VAL into *SDIO-HCREG* at offset REG"
  (declare (type u32 reg width val))
  (cond ((and (= width 1) (< reg 256))
         (setf (aref *sdio-hcreg* reg) (logand val #xFF)))
        ((and (= width 2) (<= (+ reg 2) 256))
         (setf (aref *sdio-hcreg* reg) (logand val #xFF)
               (aref *sdio-hcreg* (+ reg 1)) (logand (ash val -8) #xFF)))
        ((and (= width 4) (<= (+ reg 4) 256))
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
                 ((and (= width 4) (<= (+ reg 4) 256))
                  (logior (the u32 (aref *sdio-hcreg* reg))
                          (ash (the u32 (aref *sdio-hcreg* (+ reg 1))) 8)
                          (ash (the u32 (aref *sdio-hcreg* (+ reg 2))) 16)
                          (ash (the u32 (aref *sdio-hcreg* (+ reg 3))) 24)))
                 (t 0))))
    (declare (type u32 v))
    ;; PRESENT_STATE (+0x24): bit 16 (byte +0x26 bit 0) = 0 (no SD card inserted)
    (when (and (<= reg #x26) (< #x26 (+ reg width)))
      (setq v (logandc2 v (ash 1 (* 8 (- #x26 reg))))))
    ;; CLOCK_CONTROL (+0x2C): bit 1 (byte +0x2C bit 1) = 1 (internal clock stable)
    ;; UNVERIFIED against live commercial Wii titles for overlapping sub-word reads
    (when (and (<= reg #x2C) (< #x2C (+ reg width)))
      (setq v (logior v (ash #x02 (* 8 (- #x2C reg))))))
    v))

(defun ios-sdio-ioctl (ioctl in-pa in-len out-pa out-len)
  "IOS_IOCTL handler for /dev/sdio/slot0"
  (declare (type u32 ioctl in-pa in-len out-pa out-len))
  (case ioctl
    (#x01                               ; IOCTL_SDIO_WRITEHCREG
     ;; UNVERIFIED exact hardware error code for u32-wrapping SDIO IPC pointers
     (if (and (>= in-len 20) (ipc-range-ok in-pa 20))
         (let ((reg (gc-read32 in-pa))
               (width (gc-read32 (wrap 32 (+ in-pa 12))))
               (val (gc-read32 (wrap 32 (+ in-pa 16)))))
           (declare (type u32 reg width val))
           (if (and (or (= width 1) (= width 2) (= width 4))
                    (<= width 256)
                    (<= reg (- 256 width)))
               (progn
                 (sdio-hcreg-write reg width val)
                 +ipc-ok+)
               +ipc-einval+))
         +ipc-einval+))
    (#x02                               ; IOCTL_SDIO_READHCREG
     ;; UNVERIFIED exact hardware error code for u32-wrapping SDIO IPC pointers
     (if (and (>= in-len 16) (ipc-range-ok in-pa 16) (>= out-len 4) (ipc-range-ok out-pa 4))
         (let ((reg (gc-read32 in-pa))
               (width (gc-read32 (wrap 32 (+ in-pa 12)))))
           (declare (type u32 reg width))
           (if (and (or (= width 1) (= width 2) (= width 4))
                    (<= width 256)
                    (<= reg (- 256 width)))
               (progn
                 (gc-write32 out-pa (sdio-hcreg-read reg width))
                 +ipc-ok+)
               +ipc-einval+))
         +ipc-einval+))
    (#x03                               ; IOCTL_SDIO_READMCREG (no card inserted)
     (if (or (< in-len 16) (not (ipc-range-ok in-pa 16))
             (< out-len 4) (not (ipc-range-ok out-pa 4)))
         +ipc-einval+
         +sdio-no-card+))
    (#x04                               ; IOCTL_SDIO_RESETCARD
     (if (or (< out-len 4) (not (ipc-range-ok out-pa 4)))
         +ipc-einval+
         (progn
           (gc-write32 out-pa 0)
           +ipc-ok+)))
    (#x05                               ; IOCTL_SDIO_WRITEMCREG (no card inserted)
     (if (or (< in-len 20) (not (ipc-range-ok in-pa 20)))
         +ipc-einval+
         +sdio-no-card+))
    (#x06                               ; IOCTL_SDIO_SETCLK
     (if (or (< in-len 4) (not (ipc-range-ok in-pa 4)))
         +ipc-einval+
         (progn
           (setq *sdio-clk* (gc-read32 in-pa))
           +ipc-ok+)))
    (#x07                               ; IOCTL_SDIO_SENDCMD
     ;; UNVERIFIED exact hardware error code for null/wrapping SDIO SENDCMD buffers
     (if (or (and (> in-len 0) (not (ipc-range-ok in-pa (min in-len #x10000))))
             (and (> out-len 0) (not (ipc-range-ok out-pa (min out-len #x10000)))))
         +ipc-einval+
         +sdio-no-card+))
    (#x08                               ; IOCTL_SDIO_GETCONF (no card inserted)
     (if (or (< out-len 4) (not (ipc-range-ok out-pa 4)))
         +ipc-einval+
         +sdio-no-card+))
    (#x09                               ; IOCTL_SDIO_SETBUSWIDTH
     (if (or (< in-len 4) (not (ipc-range-ok in-pa 4)))
         +ipc-einval+
         (progn
           (setq *sdio-bus-width* (gc-read32 in-pa))
           +ipc-ok+)))
    (#x0A                               ; IOCTL_SDIO_GETMID (no card inserted)
     (if (or (< out-len 4) (not (ipc-range-ok out-pa 4)))
         +ipc-einval+
         +sdio-no-card+))
    (#x0B                               ; IOCTL_SDIO_GETSTATUS
     (if (or (< out-len 4) (not (ipc-range-ok out-pa 4)))
         +ipc-einval+
         (progn
           (gc-write32 out-pa +sdio-status-no-card+)
           +ipc-ok+)))
    (#x0C                               ; IOCTL_SDIO_GETOCR
     (if (or (< out-len 4) (not (ipc-range-ok out-pa 4)))
         +ipc-einval+
         (progn
           (gc-write32 out-pa 0)
           +ipc-ok+)))
    (t +ipc-einval+)))

(defun ios-sdio-ioctlv (ioctl)
  "IOS_IOCTLV handler for /dev/sdio/slot0"
  (declare (type u32 ioctl))
  (if (= ioctl #x07)                    ; IOCTLV_SDIO_SENDCMD
      +sdio-no-card+
      +ipc-einval+))

(defun ios-sdio-ioctlv-checked (ioctl in-cnt out-cnt vec-pa)
  "IOS_IOCTLV handler for /dev/sdio/slot0 with vector-count and pointer bounds validation"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  ;; UNVERIFIED exact hardware error code for invalid/wrapping SDIO IOCTLV vector arrays
  (if (or (> in-cnt 32)
          (> out-cnt 32)
          (and (or (> in-cnt 0) (> out-cnt 0))
               (not (ipc-range-ok vec-pa (* (+ in-cnt out-cnt) 8)))))
      +ipc-einval+
      (ios-sdio-ioctlv ioctl)))

(defun ios-usbv5-ioctl (slot ioctl out-pa out-len)
  "IOS_IOCTL handler for /dev/usb/ven (slot 0) and /dev/usb/hid (slot 1)"
  (declare (type u32 slot ioctl out-pa out-len))
  (case ioctl
    (#x00                               ; USBV5_GETVERSION
     (if (or (< out-len 4) (not (ipc-range-ok out-pa 4)))
         +ipc-einval+
         (progn
           (gc-write32 out-pa +usbv5-version+)
           +ipc-ok+)))
    (#x01                               ; USBV5_GETDEVICECHANGE
     (if (and (> out-len 0) (not (ipc-range-ok out-pa (min out-len #x10000))))
         +ipc-einval+
         (let ((idx (if (< slot 2) slot 0)))
           (declare (type u32 idx))
           (if (= (aref *usbv5-devchg-seen* idx) 0)
               (progn
                 (setf (aref *usbv5-devchg-seen* idx) 1)
                 (when (> out-len 0)
                   (let ((n (min out-len #x10000)))
                     (declare (type u32 n))
                     (dotimes (i n)
                       (gc-write8 (wrap 32 (+ out-pa i)) 0))))
                 +ipc-ok+)
               +ipc-pending+))))
    (#x02                               ; USBV5_SHUTDOWN
     (let ((idx (if (< slot 2) slot 0)))
       (declare (type u32 idx))
       (setf (aref *usbv5-devchg-seen* idx) 0))
     +ipc-ok+)
    (#x03                               ; USBV5_GETDEVPARAMS / GETDEVICELIST (no devices)
     (if (and (> out-len 0) (not (ipc-range-ok out-pa (min out-len #x10000))))
         +ipc-einval+
         (progn
           (when (> out-len 0)
             (let ((n (min out-len #x10000)))
               (declare (type u32 n))
               (dotimes (i n)
                 (gc-write8 (wrap 32 (+ out-pa i)) 0))))
           +ipc-ok+)))
    (t +ipc-einval+)))

(defun ios-usbv5-ioctlv (ioctl in-cnt out-cnt vec-pa)
  "IOS_IOCTLV handler for /dev/usb/ven and /dev/usb/hid (IOS58 USBv5 stub, no device attached)"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  (if (or (> in-cnt 32)
          (> out-cnt 32)
          (and (or (> in-cnt 0) (> out-cnt 0))
               (not (ipc-range-ok vec-pa (* (+ in-cnt out-cnt) 8)))))
      +ipc-einval+
      (case ioctl
        (#x00                           ; USBV5_GETVERSION
         (if (= out-cnt 0)
             +ipc-einval+
             (let ((out0-pa (ipc-vec-ptr vec-pa in-cnt))
                   (out0-len (ipc-vec-len vec-pa in-cnt)))
               (declare (type u32 out0-pa out0-len))
               (if (or (< out0-len 4) (not (ipc-range-ok out0-pa 4)))
                   +ipc-einval+
                   (progn
                     (gc-write32 out0-pa +usbv5-version+)
                     +ipc-ok+)))))
        (#x06 +ipc-ok+)                 ; USBV5_ATTACHFINISH
        (#x07 +ipc-ok+)                 ; USBV5_SETALTERNATE
        (#x08 +ipc-ok+)                 ; USBV5_SUSPEND_RESUME
        (#x09 +ipc-ok+)                 ; USBV5_CANCELENDPOINT
        ((#x12 #x13 #x14 #x15) +ipc-enoent+) ; CTRL/INTR/ISO/BULK: no device attached
        (t +ipc-enoent+))))

(defun ios-usb-oh0-ioctl (ioctl out-pa out-len)
  "IOS_IOCTL handler for /dev/usb/oh0 (USBv0 minimal hub stub)"
  (declare (type u32 ioctl out-pa out-len))
  (case ioctl
    (#x00                               ; USBV0_GETDEVLIST
     (if (and (> out-len 0)
              (not (ipc-range-ok out-pa (if (>= out-len 4) 4 1))))
         +ipc-einval+
         (progn
           (when (/= out-pa 0)
             (cond ((>= out-len 4) (gc-write32 out-pa 0))
                   ((>= out-len 1) (gc-write8 out-pa 0))))
           +ipc-ok+)))
    (#x01                               ; USBV0_GETRHPORTSTATUS
     (if (and (> out-len 0)
              (not (ipc-range-ok out-pa (min out-len 4))))
         +ipc-einval+
         (progn
           (when (and (/= out-pa 0) (>= out-len 4))
             (gc-write32 out-pa 0))
           +ipc-ok+)))
    (#x02                               ; USBV0_GETRHDESCR (zeroed, no hub devices)
     (if (and (> out-len 0) (not (ipc-range-ok out-pa (min out-len #x10000))))
         +ipc-einval+
         (progn
           (when (> out-len 0)
             (let ((n (min out-len #x10000)))
               (declare (type u32 n))
               (dotimes (i n)
                 (gc-write8 (wrap 32 (+ out-pa i)) 0))))
           +ipc-ok+)))
    ((#x05 #x06)                        ; USBV0_SETRHPORTSTATUS / USBV0_SETCFG
     +ipc-ok+)
    (t +ipc-einval+)))

(defun ios-usb-oh0-ioctlv (ioctl in-cnt out-cnt vec-pa)
  "IOS_IOCTLV handler for /dev/usb/oh0 (USBv0 minimal hub stub)"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  (if (or (> in-cnt 32)
          (> out-cnt 32)
          (and (or (> in-cnt 0) (> out-cnt 0))
               (not (ipc-range-ok vec-pa (* (+ in-cnt out-cnt) 8)))))
      +ipc-einval+
      (case ioctl
        (#x00                           ; USBV0_GETDEVLIST
         ;; UNVERIFIED exact hardware error code for u32-wrapping /dev/usb/oh0 IOCTLV pointers
         (let ((ok 1))
           (declare (type u8 ok))
           (when (> out-cnt 0)
             (let ((out0-pa (ipc-vec-ptr vec-pa in-cnt))
                   (out0-len (ipc-vec-len vec-pa in-cnt)))
               (declare (type u32 out0-pa out0-len))
               (when (and (> out0-len 0)
                          (not (ipc-range-ok out0-pa (if (>= out0-len 4) 4 1))))
                 (setq ok 0))))
           (when (and (= ok 1) (> out-cnt 1))
             (let ((out1-pa (ipc-vec-ptr vec-pa (+ in-cnt 1)))
                   (out1-len (ipc-vec-len vec-pa (+ in-cnt 1))))
               (declare (type u32 out1-pa out1-len))
               (when (and (> out1-len 0)
                          (not (ipc-range-ok out1-pa (if (>= out1-len 4) 4 1))))
                 (setq ok 0))))
           (if (= ok 0)
               +ipc-einval+
               (progn
                 (when (> out-cnt 0)
                   (let ((out0-pa (ipc-vec-ptr vec-pa in-cnt))
                         (out0-len (ipc-vec-len vec-pa in-cnt)))
                     (declare (type u32 out0-pa out0-len))
                     (cond ((>= out0-len 4) (gc-write32 out0-pa 0))
                           ((>= out0-len 1) (gc-write8 out0-pa 0)))))
                 (when (> out-cnt 1)
                   (let ((out1-pa (ipc-vec-ptr vec-pa (+ in-cnt 1)))
                         (out1-len (ipc-vec-len vec-pa (+ in-cnt 1))))
                     (declare (type u32 out1-pa out1-len))
                     (cond ((>= out1-len 4) (gc-write32 out1-pa 0))
                           ((>= out1-len 1) (gc-write8 out1-pa 0)))))
                 +ipc-ok+))))
        ((#x03 #x04 #x05 #x06)          ; CTRL/BLK/INTR/ISO: no device attached
         +ipc-enoent+)
        ((#x07 #x08 #x09)               ; SUSPENDDEV/RESUMEDEV/CANCELENDPOINT
         +ipc-ok+)
        (t +ipc-einval+))))

;;; /dev/usb/kbd HLE (16-slot ring buffer of 16-byte keyboard_event messages; UNVERIFIED live).
;;; Message layout (16 bytes BE):
;;;   [0..3]  msg_type (0=attach, 1=detach, 2=key press, 3=key release)
;;;   [4..7]  kbd_id / unknown (0)
;;;   [8]     modifiers (u8)
;;;   [9]     reserved (0)
;;;   [10..15] up to 6 USB HID keycodes (u8 each)

(defun ios-kbd-push-event (msg-type mods k0 k1)
  "push a 16-byte /dev/usb/kbd message into *KBD-Q*; returns 1 if queued, 0 if full"
  (declare (type u32 msg-type) (type u8 mods k0 k1))
  (if (< *kbd-q-count* 16)
      (let ((base (ash *kbd-q-tail* 4)))
        (declare (type u32 base))
        (setf (aref *kbd-q* base) (logand (ash msg-type -24) #xFF)
              (aref *kbd-q* (+ base 1)) (logand (ash msg-type -16) #xFF)
              (aref *kbd-q* (+ base 2)) (logand (ash msg-type -8) #xFF)
              (aref *kbd-q* (+ base 3)) (logand msg-type #xFF)
              (aref *kbd-q* (+ base 4)) 0
              (aref *kbd-q* (+ base 5)) 0
              (aref *kbd-q* (+ base 6)) 0
              (aref *kbd-q* (+ base 7)) 0
              (aref *kbd-q* (+ base 8)) (logand mods #xFF)
              (aref *kbd-q* (+ base 9)) 0
              (aref *kbd-q* (+ base 10)) (logand k0 #xFF)
              (aref *kbd-q* (+ base 11)) (logand k1 #xFF)
              (aref *kbd-q* (+ base 12)) 0
              (aref *kbd-q* (+ base 13)) 0
              (aref *kbd-q* (+ base 14)) 0
              (aref *kbd-q* (+ base 15)) 0)
        (setq *kbd-q-tail* (logand (+ *kbd-q-tail* 1) 15)
              *kbd-q-count* (+ *kbd-q-count* 1))
        1)
      0))

(defun ios-kbd-read (buf-pa len)
  "IOS_Read handler for /dev/usb/kbd (16-byte non-blocking event dequeue)"
  (declare (type u32 buf-pa len))
  (cond ((or (< len 16) (not (ipc-range-ok buf-pa 16))) +ipc-einval+)
        ((> *kbd-q-count* 0)
         (let ((base (ash *kbd-q-head* 4)))
           (declare (type u32 base))
           (dotimes (i 16)
             (gc-write8 (wrap 32 (+ buf-pa i)) (aref *kbd-q* (+ base i))))
           (setq *kbd-q-head* (logand (+ *kbd-q-head* 1) 15)
                 *kbd-q-count* (- *kbd-q-count* 1))
           16))
        (t
         (dotimes (i 16)
           (gc-write8 (wrap 32 (+ buf-pa i)) 0))
         0)))

(defun ios-kbd-ioctl (cmd in-pa in-len out-pa out-len)
  "IOS_Ioctl handler for /dev/usb/kbd (0x00 set LEDs, 0x01 get LEDs)"
  (declare (type u32 cmd in-pa in-len out-pa out-len))
  ;; UNVERIFIED exact hardware error code for null/wrapping /dev/usb/kbd LED pointers
  (case cmd
    (#x00                               ; set LEDs
     (cond ((= in-len 0) 0)
           ((not (ipc-range-ok in-pa in-len)) +ipc-einval+)
           (t (setq *kbd-leds* (logand (gc-read8 in-pa) #xFF))
              0)))
    (#x01                               ; get LEDs
     (cond ((= out-len 0) 0)
           ((not (ipc-range-ok out-pa out-len)) +ipc-einval+)
           (t (gc-write8 out-pa *kbd-leds*)
              0)))
    (t +ipc-einval+)))
