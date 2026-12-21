;;;; ios_bt.lisp - Wii IOS /dev/usb/oh1/57e/305 Bluetooth Wiimote HCI HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after ios_fs.lisp and before hollywood.lisp (package :sys.gc).
;;;; Provides:
;;;;   - USBV0 ioctlv 0 (CTRLMSG -> HCI command), 1 (BLKMSG EP 0x02/0x82),
;;;;     2 (INTRMSG EP 0x81 -> HCI event ring or deferred +IPC-PENDING+)
;;;;   - 16-slot x 64-byte HCI event ring buffer
;;;;   - Virtual Wiimote 1 (BD_ADDR 00:17:AB:00:00:01, "Nintendo RVL-CNT-01",
;;;;     ACL handle 0x000B) responding to HCI_Reset, Read_BD_ADDR, Inquiry,
;;;;     Create_Connection, Disconnect, Remote_Name_Request, Remote Features/Version,
;;;;     and configuration commands.

(in-package :sys.gc)

(defconstant +bt-evt-slots+ 16)
(defconstant +bt-evt-max+ 64)
(defconstant +bt-conn-handle+ #x000B)

(declaim (type (simple-array u8 (1024)) *bt-evt-buf*)
         (type (simple-array u8 (16)) *bt-evt-len*)
         (type (simple-array u8 (64)) *bt-tmp*)
         (type u32 *bt-evt-head* *bt-evt-tail* *bt-evt-count*
               *bt-intr-req-pa* *bt-intr-out-pa* *bt-intr-out-len*)
         (type u8 *bt-intr-pending* *bt-connected*))

(defparameter *bt-evt-buf* (make-array 1024 :element-type 'u8 :initial-element 0))
(defparameter *bt-evt-len* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *bt-tmp* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *bt-evt-head* 0)
(defparameter *bt-evt-tail* 0)
(defparameter *bt-evt-count* 0)
(defparameter *bt-intr-pending* 0)
(defparameter *bt-intr-req-pa* 0)
(defparameter *bt-intr-out-pa* 0)
(defparameter *bt-intr-out-len* 0)
(defparameter *bt-connected* 0)

(defun ios-bt-reset ()
  "reset Bluetooth HCI event ring and virtual Wiimote state"
  (setq *bt-evt-head* 0 *bt-evt-tail* 0 *bt-evt-count* 0
        *bt-intr-pending* 0 *bt-intr-req-pa* 0 *bt-intr-out-pa* 0 *bt-intr-out-len* 0
        *bt-connected* 0)
  (dotimes (i 16) (setf (aref *bt-evt-len* i) 0))
  (dotimes (i 1024) (setf (aref *bt-evt-buf* i) 0))
  nil)

(defun bt-evt-push (len)
  "push LEN bytes from *BT-TMP* into the 16-slot HCI event ring"
  (declare (type u8 len))
  (when (and (< *bt-evt-count* +bt-evt-slots+) (<= len +bt-evt-max+))
    (let ((base (* *bt-evt-tail* +bt-evt-max+)))
      (declare (type u32 base))
      (dotimes (i len)
        (setf (aref *bt-evt-buf* (+ base i)) (aref *bt-tmp* i)))
      (setf (aref *bt-evt-len* *bt-evt-tail*) len)
      (setq *bt-evt-tail* (logand (+ *bt-evt-tail* 1) 15)
            *bt-evt-count* (+ *bt-evt-count* 1))))
  nil)

(defun bt-evt-pop-to-guest (out-pa out-len)
  "pop one HCI event into guest RAM OUT-PA (clamped to OUT-LEN), returning bytes written"
  (declare (type u32 out-pa out-len))
  (if (= *bt-evt-count* 0)
      0
      (let* ((slot *bt-evt-head*)
             (elen (aref *bt-evt-len* slot))
             (n (if (< out-len elen) out-len elen))
             (base (* slot +bt-evt-max+)))
        (declare (type u32 slot n base) (type u8 elen))
        (dotimes (i n)
          (gc-write8 (+ out-pa i) (aref *bt-evt-buf* (+ base i))))
        (setq *bt-evt-head* (logand (+ *bt-evt-head* 1) 15)
              *bt-evt-count* (- *bt-evt-count* 1))
        n)))

(defun bt-clear-tmp ()
  (dotimes (i +bt-evt-max+) (setf (aref *bt-tmp* i) 0))
  nil)

(defun bt-push-cmd-complete (opcode status)
  "HCI Command Complete (0x0E) with 1-byte status"
  (declare (type u16 opcode) (type u8 status))
  (setf (aref *bt-tmp* 0) #x0E
        (aref *bt-tmp* 1) 4
        (aref *bt-tmp* 2) 1             ; num_hci_cmd_packets
        (aref *bt-tmp* 3) (logand opcode #xFF)
        (aref *bt-tmp* 4) (logand (ash opcode -8) #xFF)
        (aref *bt-tmp* 5) status)
  (bt-evt-push 6)
  nil)

(defun bt-push-cmd-status (opcode status)
  "HCI Command Status (0x0F)"
  (declare (type u16 opcode) (type u8 status))
  (setf (aref *bt-tmp* 0) #x0F
        (aref *bt-tmp* 1) 4
        (aref *bt-tmp* 2) status
        (aref *bt-tmp* 3) 1             ; num_hci_cmd_packets
        (aref *bt-tmp* 4) (logand opcode #xFF)
        (aref *bt-tmp* 5) (logand (ash opcode -8) #xFF))
  (bt-evt-push 6)
  nil)

(defun bt-write-wiimote-addr (off)
  "write virtual Wiimote 1 BD_ADDR (00:17:AB:00:00:01, LSB-first in HCI) into *BT-TMP* at OFF"
  (declare (type u32 off))
  (setf (aref *bt-tmp* off) #x01
        (aref *bt-tmp* (+ off 1)) #x00
        (aref *bt-tmp* (+ off 2)) #x00
        (aref *bt-tmp* (+ off 3)) #xAB
        (aref *bt-tmp* (+ off 4)) #x17
        (aref *bt-tmp* (+ off 5)) #x00)
  nil)

(defmacro bt-tmp-put-ascii (off s)
  `(progn
     ,@(loop for i from 0 below (length s)
             collect `(setf (aref *bt-tmp* (+ ,off ,i)) ,(char-code (char s i))))))

(defun bt-handle-hci-cmd (cmd-pa cmd-len)
  "execute an HCI command from guest RAM CMD-PA and enqueue its HCI event(s)"
  (declare (type u32 cmd-pa cmd-len))
  (when (>= cmd-len 3)
    (let ((opcode (logior (gc-read8 cmd-pa) (ash (gc-read8 (+ cmd-pa 1)) 8))))
      (declare (type u16 opcode))
      (cond
        ((= opcode #x0C03)              ; HCI_Reset
         (setq *bt-connected* 0)
         (bt-push-cmd-complete #x0C03 0))
        ((= opcode #x1009)              ; HCI_Read_BD_ADDR (host adapter 00:19:1D:00:00:01)
         (setf (aref *bt-tmp* 0) #x0E
               (aref *bt-tmp* 1) 10
               (aref *bt-tmp* 2) 1
               (aref *bt-tmp* 3) #x09
               (aref *bt-tmp* 4) #x10
               (aref *bt-tmp* 5) 0      ; status = OK
               (aref *bt-tmp* 6) #x01
               (aref *bt-tmp* 7) #x00
               (aref *bt-tmp* 8) #x00
               (aref *bt-tmp* 9) #x1D
               (aref *bt-tmp* 10) #x19
               (aref *bt-tmp* 11) #x00)
         (bt-evt-push 12))
        ((= opcode #x1001)              ; HCI_Read_Local_Version_Info
         (setf (aref *bt-tmp* 0) #x0E
               (aref *bt-tmp* 1) 12
               (aref *bt-tmp* 2) 1
               (aref *bt-tmp* 3) #x01
               (aref *bt-tmp* 4) #x10
               (aref *bt-tmp* 5) 0      ; status
               (aref *bt-tmp* 6) #x03   ; HCI version 2.0
               (aref *bt-tmp* 7) #x00
               (aref *bt-tmp* 8) #x00   ; HCI rev
               (aref *bt-tmp* 9) #x03   ; LMP version
               (aref *bt-tmp* 10) #x0F
               (aref *bt-tmp* 11) #x00  ; Broadcom (0x000F)
               (aref *bt-tmp* 12) #x0E
               (aref *bt-tmp* 13) #x22) ; LMP subver
         (bt-evt-push 14))
        ((= opcode #x1003)              ; HCI_Read_Local_Supported_Features
         (setf (aref *bt-tmp* 0) #x0E
               (aref *bt-tmp* 1) 12
               (aref *bt-tmp* 2) 1
               (aref *bt-tmp* 3) #x03
               (aref *bt-tmp* 4) #x10
               (aref *bt-tmp* 5) 0
               (aref *bt-tmp* 6) #xFF (aref *bt-tmp* 7) #xFF
               (aref *bt-tmp* 8) #x8F (aref *bt-tmp* 9) #xFE
               (aref *bt-tmp* 10) #x9B (aref *bt-tmp* 11) #xF9
               (aref *bt-tmp* 12) #x00 (aref *bt-tmp* 13) #x80)
         (bt-evt-push 14))
        ((= opcode #x1005)              ; HCI_Read_Buffer_Size
         (setf (aref *bt-tmp* 0) #x0E
               (aref *bt-tmp* 1) 11
               (aref *bt-tmp* 2) 1
               (aref *bt-tmp* 3) #x05
               (aref *bt-tmp* 4) #x10
               (aref *bt-tmp* 5) 0
               (aref *bt-tmp* 6) #x53 (aref *bt-tmp* 7) #x01  ; ACL max len = 339
               (aref *bt-tmp* 8) #x40                          ; SCO max len = 64
               (aref *bt-tmp* 9) #x0A (aref *bt-tmp* 10) #x00 ; ACL num pkts = 10
               (aref *bt-tmp* 11) #x00 (aref *bt-tmp* 12) #x00) ; SCO num pkts = 0
         (bt-evt-push 13))
        ((= opcode #x0401)              ; HCI_Inquiry
         (bt-push-cmd-status #x0401 0)
         ;; Inquiry Result (0x02): 1 Wiimote
         (setf (aref *bt-tmp* 0) #x02
               (aref *bt-tmp* 1) 15     ; 1 + 14 bytes
               (aref *bt-tmp* 2) 1)     ; num_responses = 1
         (bt-write-wiimote-addr 3)
         (setf (aref *bt-tmp* 9) #x01   ; page_scan_rep_mode
               (aref *bt-tmp* 10) #x00
               (aref *bt-tmp* 11) #x00
               (aref *bt-tmp* 12) #x04  ; CoD = 0x002504 (Wiimote)
               (aref *bt-tmp* 13) #x25
               (aref *bt-tmp* 14) #x00
               (aref *bt-tmp* 15) #x00
               (aref *bt-tmp* 16) #x00)
         (bt-evt-push 17)
         ;; Inquiry Complete (0x01)
         (setf (aref *bt-tmp* 0) #x01
               (aref *bt-tmp* 1) 1
               (aref *bt-tmp* 2) 0)
         (bt-evt-push 3))
        ((= opcode #x0405)              ; HCI_Create_Connection
         (setq *bt-connected* 1)
         (bt-push-cmd-status #x0405 0)
         ;; Connection Complete (0x03): handle 0x000B
         (setf (aref *bt-tmp* 0) #x03
               (aref *bt-tmp* 1) 11
               (aref *bt-tmp* 2) 0      ; status = OK
               (aref *bt-tmp* 3) (logand +bt-conn-handle+ #xFF)
               (aref *bt-tmp* 4) (logand (ash +bt-conn-handle+ -8) #xFF))
         (if (>= cmd-len 9)
             (dotimes (i 6) (setf (aref *bt-tmp* (+ 5 i)) (gc-read8 (+ cmd-pa 3 i))))
             (bt-write-wiimote-addr 5))
         (setf (aref *bt-tmp* 11) #x01  ; link_type = ACL
               (aref *bt-tmp* 12) #x00) ; encryption = disabled
         (bt-evt-push 13))
        ((= opcode #x0406)              ; HCI_Disconnect
         (setq *bt-connected* 0)
         (let ((h-lo (if (>= cmd-len 5) (gc-read8 (+ cmd-pa 3)) (logand +bt-conn-handle+ #xFF)))
               (h-hi (if (>= cmd-len 5) (gc-read8 (+ cmd-pa 4)) 0)))
           (declare (type u8 h-lo h-hi))
           (bt-push-cmd-status #x0406 0)
           (setf (aref *bt-tmp* 0) #x05 ; Disconnection Complete
                 (aref *bt-tmp* 1) 4
                 (aref *bt-tmp* 2) 0    ; status = OK
                 (aref *bt-tmp* 3) h-lo
                 (aref *bt-tmp* 4) h-hi
                 (aref *bt-tmp* 5) #x16) ; terminated by local host
           (bt-evt-push 6)))
        ((= opcode #x0419)              ; HCI_Remote_Name_Request
         (bt-push-cmd-status #x0419 0)
         (bt-clear-tmp)
         (setf (aref *bt-tmp* 0) #x07   ; Remote Name Request Complete
               (aref *bt-tmp* 1) 62     ; 1 status + 6 bdaddr + 55 name bytes
               (aref *bt-tmp* 2) 0)
         (if (>= cmd-len 9)
             (dotimes (i 6) (setf (aref *bt-tmp* (+ 3 i)) (gc-read8 (+ cmd-pa 3 i))))
             (bt-write-wiimote-addr 3))
         (bt-tmp-put-ascii 9 "Nintendo RVL-CNT-01")
         (bt-evt-push 64))
        ((= opcode #x041B)              ; HCI_Read_Remote_Supported_Features
         (let ((h-lo (if (>= cmd-len 5) (gc-read8 (+ cmd-pa 3)) (logand +bt-conn-handle+ #xFF)))
               (h-hi (if (>= cmd-len 5) (gc-read8 (+ cmd-pa 4)) 0)))
           (declare (type u8 h-lo h-hi))
           (bt-push-cmd-status #x041B 0)
           (setf (aref *bt-tmp* 0) #x0B
                 (aref *bt-tmp* 1) 11
                 (aref *bt-tmp* 2) 0
                 (aref *bt-tmp* 3) h-lo
                 (aref *bt-tmp* 4) h-hi
                 (aref *bt-tmp* 5) #xBC (aref *bt-tmp* 6) #x02
                 (aref *bt-tmp* 7) #x04 (aref *bt-tmp* 8) #x38
                 (aref *bt-tmp* 9) #x08 (aref *bt-tmp* 10) #x00
                 (aref *bt-tmp* 11) #x00 (aref *bt-tmp* 12) #x00)
           (bt-evt-push 13)))
        ((= opcode #x041D)              ; HCI_Read_Remote_Version_Info
         (let ((h-lo (if (>= cmd-len 5) (gc-read8 (+ cmd-pa 3)) (logand +bt-conn-handle+ #xFF)))
               (h-hi (if (>= cmd-len 5) (gc-read8 (+ cmd-pa 4)) 0)))
           (declare (type u8 h-lo h-hi))
           (bt-push-cmd-status #x041D 0)
           (setf (aref *bt-tmp* 0) #x0C
                 (aref *bt-tmp* 1) 8
                 (aref *bt-tmp* 2) 0
                 (aref *bt-tmp* 3) h-lo
                 (aref *bt-tmp* 4) h-hi
                 (aref *bt-tmp* 5) #x02 ; LMP version
                 (aref *bt-tmp* 6) #x0F (aref *bt-tmp* 7) #x00 ; Broadcom
                 (aref *bt-tmp* 8) #x09 (aref *bt-tmp* 9) #x03) ; subver
           (bt-evt-push 10)))
        (t                              ; Generic HCI config command -> Command Complete OK
         (bt-push-cmd-complete opcode 0)))))
  nil)

(defun ios-bt-ioctlv (req-pa ioctl in-cnt out-cnt vec-pa)
  "handle USBV0 IOS_Ioctlv on /dev/usb/oh1/57e/305 (0=CTRLMSG, 1=BLKMSG, 2=INTRMSG)"
  (declare (type u32 req-pa ioctl in-cnt out-cnt vec-pa))
  (cond
    ((= ioctl 0)                        ; USBV0_IOCTL_CTRLMSG -> HCI command
     (let* ((total (+ in-cnt out-cnt))
            (idx (if (>= total 7) 6 0)))
       (declare (type u32 total idx))
       (if (= total 0)
           +ipc-einval+
           (let ((cmd-pa (ipc-vec-ptr vec-pa idx))
                 (cmd-len (ipc-vec-len vec-pa idx)))
             (declare (type u32 cmd-pa cmd-len))
             (bt-handle-hci-cmd cmd-pa cmd-len)
             cmd-len))))
    ((= ioctl 1)                        ; USBV0_IOCTL_BLKMSG (EP 0x02 OUT / 0x82 IN)
     (if (< (+ in-cnt out-cnt) 3)
         +ipc-einval+
         (let ((ep (gc-read8 (ipc-vec-ptr vec-pa 0)))
               (data-len (ipc-vec-len vec-pa 2)))
           (declare (type u8 ep) (type u32 data-len))
           (if (= ep #x82)
               +ipc-pending+
               data-len))))
    ((= ioctl 2)                        ; USBV0_IOCTL_INTRMSG (EP 0x81 HCI events)
     (if (< (+ in-cnt out-cnt) 3)
         +ipc-einval+
         (let ((out-pa (ipc-vec-ptr vec-pa 2))
               (out-len (ipc-vec-len vec-pa 2)))
           (declare (type u32 out-pa out-len))
           (if (> *bt-evt-count* 0)
               (bt-evt-pop-to-guest out-pa out-len)
               (progn
                 (setq *bt-intr-pending* 1
                       *bt-intr-req-pa* req-pa
                       *bt-intr-out-pa* out-pa
                       *bt-intr-out-len* out-len)
                 +ipc-pending+)))))
    (t +ipc-einval+)))

(defun ios-bt-has-ready-intr ()
  "1 if a deferred INTRMSG can now be completed from the HCI event ring, else 0"
  (if (and (= *bt-intr-pending* 1) (> *bt-evt-count* 0)) 1 0))

(defun ios-bt-complete-intr-req ()
  "pop one HCI event into the pending INTRMSG buffer, write its result, and return its REQ-PA"
  (let* ((req-pa *bt-intr-req-pa*)
         (n (bt-evt-pop-to-guest *bt-intr-out-pa* *bt-intr-out-len*)))
    (declare (type u32 req-pa n))
    (setq *bt-intr-pending* 0)
    (gc-write32 (+ req-pa 4) n)
    req-pa))
