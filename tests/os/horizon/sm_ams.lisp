;; Atmosphere sm_user_service.hpp extensions to nn::sm::detail::IUserInterface:
;; HasService, WaitService, and the Mitm family. CMIF and TIPC paths exercised
;; for registered, unregistered, and invalid names.
(in-package :os.horizon.ipc)

(kernel-reset)
(os.horizon.kernel::vm-change +msg+ #x1000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw 0 0)
(os.horizon.kernel::vm-change +buf+ #x1000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw 0 0)
(os.horizon.kernel::vm-change +name+ #x1000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw 0 0)
(ipc-reset)
(setq *thr-current* 0)

(defparameter *sm* (connect "sm:"))

;;; ---- AtmosphereHasService (65100) CMIF ---------------------------------------------------------

(request 4 65100 (name-words "set:sys"))
(send *sm* "sm HasService set:sys" 10)

(request 4 65100 (name-words "emuiibo"))
(send *sm* "sm HasService emuiibo" 10)

;;; ---- AtmosphereHasService (65100) TIPC ---------------------------------------------------------

(tipc-request 65100 (name-words "set:sys"))
(send *sm* "sm TIPC HasService set:sys" 6)

(tipc-request 65100 (name-words "emuiibo"))
(send *sm* "sm TIPC HasService emuiibo" 6)

;;; ---- AtmosphereHasService (65100) invalid name -------------------------------------------------

(request 4 65100 (name-words ""))
(send *sm* "sm HasService \"\": InvalidServiceName" 8)

(tipc-request 65100 (name-words ""))
(send *sm* "sm TIPC HasService \"\": InvalidServiceName" 4)

;;; ---- AtmosphereWaitService (65101) CMIF --------------------------------------------------------

(request 4 65101 (name-words "set:sys"))
(send *sm* "sm WaitService set:sys" 8)

(request 4 65101 (name-words "emuiibo"))
(send *sm* "sm WaitService emuiibo: NotRegistered" 8)

;;; ---- AtmosphereWaitService (65101) TIPC --------------------------------------------------------

(tipc-request 65101 (name-words "set:sys"))
(send *sm* "sm TIPC WaitService set:sys" 4)

(tipc-request 65101 (name-words "emuiibo"))
(send *sm* "sm TIPC WaitService emuiibo: NotRegistered" 4)

;;; ---- AtmosphereHasMitm (65004) CMIF ------------------------------------------------------------

(request 4 65004 (name-words "set:sys"))
(send *sm* "sm HasMitm set:sys" 10)

;;; ---- AtmosphereInstallMitm (65000) CMIF --------------------------------------------------------

(request 4 65000 (name-words "set:sys"))
(send *sm* "sm InstallMitm set:sys: NotAllowed" 8)
