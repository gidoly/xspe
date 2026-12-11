;; svcbatch_i.lisp - consolidated Batch I end-to-end sm: + IPC checks
;; across nx and ounce (UNVERIFIED commands pending live game runs).
(in-package :sys.horizon.ipc)

(defun close-h (h)
  (when (and h (/= h 0))
    (sys.horizon.kernel::handle-close h)))

(defun close-all (&rest hs)
  (dolist (h hs) (close-h h)))

(defmacro open-iface (name)
  "open an IPC session directly on interface NAME for sub-interfaces without a named service"
  `(sys.horizon.service::session-new (sys.horizon.service::obj-new (sys.horizon.service::iface-of ,name) 0)))

(boot)

(format t "~%---- Batch I: sm: named services & promoted interfaces ----~%")
(request 4 0 '(0 0) :pid t)
(check "sm RegisterClient" (ask *sm* "sm RegisterClient" 0) 0)

(let ((psm (open-service "psm"))
      (bgtc-sc (open-service "bgtc:sc"))
      (bgtc-t (open-service "bgtc:t"))
      (bpc (open-service "bpc"))
      (audctl (open-service "audctl"))
      (omm (open-service "omm"))
      (fsp (open-service "fsp-srv"))
      (setsys (open-service "set:sys"))
      (acce (open-service "acc:e"))
      (spl (open-service "spl:"))
      (sples (open-service "spl:es"))
      (pctl (open-service "pctl"))
      (nimshp (open-service "nim:shp"))
      (olscs (open-service "olsc:s"))
      (btmsys (open-service "btm:sys"))
      (usbpd (open-service "usb:pd"))
      (clkrst (open-service "clkrst"))
      (prepo (open-service "prepo:u"))
      (wlanp (open-service "wlan:p"))
      (erptmgr (open-iface "nn::erpt::sf::IManager"))
      (gpiomgr (open-iface "nn::gpio::IManager"))
      (plres (open-iface "nn::pl::sharedresource::detail::IPlatformSharedResourceManager"))
      (srepo (open-iface "nn::srepo::detail::ipc::ISrepoService"))
      (eticket (open-iface "nn::es::IETicketService"))
      (ncm (open-iface "nn::ncm::IContentManager")))

  ;; psm: battery percentage IEEE-754 f64 (100.0 = #x4059000000000000) and info fields
  (request 4 13 '())
  (check "psm GetRawBatteryChargePercentage" (list (ask psm "psm GetRawBatt" 2) (reply64 0)) '(0 #x4059000000000000))
  (request 4 15 '())
  (check "psm GetBatteryAgePercentage" (list (ask psm "psm GetBattAge" 2) (reply64 0)) '(0 #x4059000000000000))
  (request 4 17 '())
  (check "psm GetBatteryChargeInfoFields" (list (ask psm "psm GetChargeInfo" 21) (reply32 0) (reply32 4)) '(0 100000 1))
  (request 4 3 '())
  (check "psm DisableBatteryCharging" (ask psm "psm DisableCharging" 0) 0)
  (request 4 2 '())
  (check "psm EnableBatteryCharging" (ask psm "psm EnableCharging" 0) 0)

  ;; bgtc:sc + bgtc:t
  (request 4 3 '(1))
  (check "bgtc:sc NotifyEnteringHalfAwake" (ask bgtc-sc "bgtc EnterHalf" 0) 0)
  (request 4 4 '())
  (check "bgtc:t IsInHalfAwake" (list (ask bgtc-t "bgtc IsHalf" 1) (logand (reply32 0) 1)) '(0 1))
  (request 4 6 '())
  (check "bgtc:t IsInFullAwake (while half)" (list (ask bgtc-t "bgtc IsFull" 1) (logand (reply32 0) 1)) '(0 0))
  (request 4 4 '())
  (ask bgtc-sc "bgtc LeaveHalf" 0)
  (request 4 6 '())
  (check "bgtc:t IsInFullAwake" (list (ask bgtc-t "bgtc IsFull" 1) (logand (reply32 0) 1)) '(0 1))
  (request 4 11 '(60))
  (ask bgtc-t "bgtc SchedTask" 0)
  (request 4 12 '())
  (check "bgtc:t GetScheduledTaskInterval" (list (ask bgtc-t "bgtc GetSchedIntv" 1) (reply32 0)) '(0 60))

  ;; bpc
  (request 4 2 '())
  (check "bpc GetWakeupReason" (list (ask bpc "bpc WakeReason" 1) (reply32 0)) '(0 0))
  (request 4 14 '())
  (check "bpc GetPowerButton" (list (ask bpc "bpc PwrBtn" 1) (logand (reply32 0) 1)) '(0 0))
  (request 4 15 '())
  (check "bpc SetUpRtcResetOnShutdown" (ask bpc "bpc RtcReset" 0) 0)

  ;; audctl
  (request 4 23 '(#x3F400000))
  (ask audctl "audctl SetMasterVol" 0)
  (request 4 24 '())
  (check "audctl GetSystemOutputMasterVolume" (list (ask audctl "audctl GetMasterVol" 1) (reply32 0)) '(0 #x3F400000))
  (request 4 30 '(1))
  (ask audctl "audctl SetAutoMute" 0)
  (request 4 31 '())
  (check "audctl IsSpeakerAutoMuteEnabled" (list (ask audctl "audctl IsAutoMute" 1) (logand (reply32 0) 1)) '(0 1))
  (request 4 32 '())
  (check "audctl GetActiveOutputTarget" (list (ask audctl "audctl GetActiveTgt" 1) (reply32 0)) '(0 1))

  ;; gpio manager & session
  (let ((pad (ask-h gpiomgr 7 '(1 0) "gpio OpenSession")))
    (check "gpio OpenSession obj" (/= pad 0) t)
    (request 4 0 '(1))
    (ask pad "gpio SetDirection" 0)
    (request 4 1 '())
    (check "gpio GetDirection" (list (ask pad "gpio GetDirection" 1) (reply32 0)) '(0 1))
    (request 4 12 '(1))
    (ask pad "gpio SetDebounceEnabled" 0)
    (request 4 13 '())
    (check "gpio GetDebounceEnabled" (list (ask pad "gpio GetDebounceEnabled" 1) (logand (reply32 0) 1)) '(0 1))
    (request 4 17 '())
    (check "gpio GetMaxDebounceTime" (list (ask pad "gpio GetMaxDebounce" 1) (reply32 0)) '(0 255))
    (let ((ev (ask-h pad 10 '() "gpio BindInterrupt")))
      (check "gpio BindInterrupt handle" (/= ev 0) t)
      (close-h ev))
    (close-h pad))

  ;; pl sharedresource
  (request 4 1 '(0))
  (check "pl:res GetLoadState" (list (ask plres "pl:res GetLoadState" 1) (reply32 0)) '(0 1))
  (request 4 5 '(0 0)
           :b (list (list (+ +buf+ #x100) #x40)
                    (list (+ +buf+ #x200) #x40)
                    (list (+ +buf+ #x300) #x40)))
  (check "pl:res GetSharedFontInOrderOfPriority"
         (list (ask plres "pl:res InOrder" 2) (logand (reply32 0) 1) (reply32 1))
         '(0 1 6))
  (let ((shm (ask-h plres 4 '() "pl:res GetSharedMem")))
    (check "pl:res GetSharedMemoryNativeHandle" (/= shm 0) t)
    (close-h shm))

  ;; omm
  (request 4 2 '())
  (check "omm EnableAudioVisual" (ask omm "omm EnableAV" 0) 0)
  (request 4 26 '())
  (check "omm GetOperationModeSystemInfo" (list (ask omm "omm GetOpSysInfo" 1) (reply32 0)) '(0 0))

  ;; fsp-srv free/total space & log mode
  (request 4 612 '(0))
  (check "fsp GetFreeSpaceSizeForSaveData" (list (ask fsp "fsp FreeSave" 2) (reply64 0)) '(0 #x400000000))
  ;; set:sys product model / bluetooth / nfc / auto-update
  (request 4 79 '())
  (check "set:sys GetProductModel" (list (ask setsys "set GetProductModel" 1) (reply32 0)) '(0 1))
  (request 4 89 '(0))
  (ask setsys "set SetBluetoothEnableFlag" 0)
  (request 4 88 '())
  (check "set:sys GetBluetoothEnableFlag" (list (ask setsys "set GetBtFlag" 1) (logand (reply32 0) 1)) '(0 0))
  (request 4 69 '())
  (check "set:sys GetNfcEnableFlag" (list (ask setsys "set GetNfcFlag" 1) (logand (reply32 0) 1)) '(0 1))
  (request 4 95 '())
  (check "set:sys GetAutoUpdateEnableFlag" (list (ask setsys "set GetAutoUpdFlag" 1) (logand (reply32 0) 1)) '(0 1))

  ;; acc:e
  (request 4 50 '(0 0) :pid t)
  (check "acc:e IsUserRegistrationRequestPermitted" (list (ask acce "acc:e IsRegPermitted" 1) (logand (reply32 0) 1)) '(0 1))

  ;; erpt
  (request 4 10 '())
  (check "erpt IManager GetReportSizeMax" (list (ask erptmgr "erpt MaxSize" 1) (reply32 0)) '(0 #x40000))

  ;; spl / spl:es
  (request 4 11 '())
  (check "spl IsDevelopment" (list (ask spl "spl IsDev" 1) (logand (reply32 0) 1)) '(0 0))
  (request 4 0 '(0))
  (check "spl:es GetConfig" (ask sples "spl:es GetConfig" 2) 0)

  ;; pctl async event signaled
  (let ((psvc (ask-h pctl 0 '(0 0) "pctl CreateService" :pid t)))
    (request 4 2001 '() :x (list (list (+ +buf+ #x400) #x20)))
    (check "pctl RequestPairingAsync" (ask psvc "pctl ReqPairing" 2) 0)
    (let ((ev (first *handles*)))
      (check "pctl async event signaled" (poll (list ev)) "0, index 0")
      (close-h ev))
    (close-h psvc))

  ;; nim:shp async value (move) + signaled event (copy)
  (request 4 0 '())
  (check "nim RequestDeviceAuthenticationToken" (ask nimshp "nim ReqDevAuthToken" 0) 0)
  (let ((ev (first *handles*))
        (aval (second *handles*)))
    (check "nim RequestDeviceAuthenticationToken obj" (/= aval 0) t)
    (check "nim async handle signaled" (poll (list ev)) "0, index 0")
    (close-all ev aval))

  ;; olsc:s / btm:sys / usb:pd / clkrst / prepo / srepo / es / ncm / wlan:p
  (let ((ctrl (ask-h olscs 0 '() "olsc:s GetTransferTaskListController")))
    (check "olsc:s GetTransferTaskListController" (/= ctrl 0) t)
    (close-h ctrl))
  (let ((bcore (ask-h btmsys 0 '() "btm:sys GetCore")))
    (request 4 6 '())
    (check "btm:sys IsRadioEnabled" (list (ask bcore "btm IsRadioEn" 1) (logand (reply32 0) 1)) '(0 1))
    (close-h bcore))
  (let ((pdses (ask-h usbpd 0 '() "usb:pd OpenSession")))
    (check "usb:pd OpenSession" (/= pdses 0) t)
    (close-h pdses))
  (request 4 5 '())
  (check "clkrst GetClkrstStateTableCount" (list (ask clkrst "clkrst StateTblCnt" 1) (reply32 0)) '(0 0))
  (request 4 30600 '())
  (check "prepo GetApplicationUploadSummary" (ask prepo "prepo GetUploadSum" 4) 0)
  (request 4 20401 '())
  (check "srepo GetBufferUsageInfo" (ask srepo "srepo BufUsage" 4) 0)
  (request 4 5 '())
  (check "es DeleteAllCommonTicket" (ask eticket "es DelCommonTickets" 0) 0)
  (request 4 14 '())
  (check "ncm GetMemoryReport" (ask ncm "ncm MemReport" 0) 0)
  (let ((wpriv (ask-h wlanp 0 '() "wlan:p CreateWirelessCommunicationService")))
    (check "wlan:p CreateWirelessCommunicationService" (/= wpriv 0) t)
    (close-h wpriv))

  (close-all ncm eticket srepo plres gpiomgr erptmgr wlanp prepo clkrst usbpd btmsys
             olscs nimshp pctl sples spl acce setsys fsp omm audctl bpc bgtc-t bgtc-sc psm))

(request 4 4 '(0 0) :pid t)
(check "sm DetachClient" (ask *sm* "sm DetachClient" 0) 0)

(check "no todo and no unexpected unknown" (list *ipc-todo* *ipc-unknown*) '(0 0))
(format t "requests with no body here: ~D, to undeclared commands: ~D~%" *ipc-todo* *ipc-unknown*)
