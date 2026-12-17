;; Homebrew service IPC additions:
;; - ns:vm NeedsUpdateVulnerability (1200)
;; - ldn:u AtmosphereCreateUserLocalCommunicationService (65000) refusal
;; - usb:ds IDsRootSession 5.0+ commands (1..11)
(in-package :os.horizon.ipc)

(kernel-reset)
(os.horizon.kernel::vm-change +msg+ #x1000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw 0 0)
(os.horizon.kernel::vm-change +buf+ #x1000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw 0 0)
(os.horizon.kernel::vm-change +name+ #x1000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw 0 0)
(ipc-reset)
(setq *thr-current* 0)

(defparameter *sm* (connect "sm:"))

(defun sm-open (name)
  (request 4 1 (name-words name))
  (let ((rc (ipc-request *sm* +msg+ +msg-size+)))
    (format t "GetService ~A: ~X~%" name rc))
  (reply-handle))

;;; ---- ns:vm NeedsUpdateVulnerability (1200) -----------------------------------------------------

(defparameter *ns-vm* (sm-open "ns:vm"))
(request 4 1200 '())
(send *ns-vm* "ns:vm NeedsUpdateVulnerability" 10)

;;; ---- ldn:u AtmosphereCreateUserLocalCommunicationService (65000) -------------------------------

(defparameter *ldn-u* (sm-open "ldn:u"))
(request 4 65000 '())
(send *ldn-u* "ldn:u Atmosphere probe (65000)" 8)

;;; ---- usb:ds IDsRootSession 5.0+ commands -------------------------------------------------------

(defparameter *usb-ds* (sm-open "usb:ds"))

(request 4 1 '() :copy (list #xFFFF8001))
(send *usb-ds* "usb:ds BindClientProcess" 8)

(request 4 2 '(0))
(send *usb-ds* "usb:ds RegisterInterface" 8)

(request 4 3 '())
(send *usb-ds* "usb:ds GetStateChangeEvent" 8)

(request 4 4 '())
(send *usb-ds* "usb:ds GetState (initial)" 10)

(request 4 10 '())
(send *usb-ds* "usb:ds Enable" 8)

(request 4 4 '())
(send *usb-ds* "usb:ds GetState (enabled)" 10)

(request 4 11 '())
(send *usb-ds* "usb:ds Disable" 8)

(request 4 4 '())
(send *usb-ds* "usb:ds GetState (disabled)" 10)

(request 4 6 '() :a (list (list +buf+ 16)))
(send *usb-ds* "usb:ds AddUsbStringDescriptor" 10)

(request 4 5 '())
(send *usb-ds* "usb:ds ClearDeviceData" 8)

;;; ---- caps:a IAlbumAccessorService -------------------------------------------------------------

(defparameter *caps-a* (sm-open "caps:a"))

(request 4 0 '(0))
(send *caps-a* "caps:a GetAlbumFileCount" 10)

(request 4 1 '(0) :b (list (list +buf+ 64)))
(send *caps-a* "caps:a GetAlbumFileList" 10)
