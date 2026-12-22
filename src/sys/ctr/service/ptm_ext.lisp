;;;; ptm_ext.lisp - ptm:play & extended ptm:sysm / ptm:u commands.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("PTM Services"), libctru's ptm*.h, and Azahar's
;;;; core/hle/service/ptm/ [AZAHAR] (unverified on a console):
;;;;
;;;;   * Extends snx::ctr::ptm (ptm:sysm, ptm:u, ptm:s — base queries in misc.lisp)
;;;;     with RegisterAlarmClient (#x01), GetStepHistoryEntry (#x0A),
;;;;     GetStepHistory (#x0B), GetSoftwareClosedFlag (#x0F),
;;;;     ClearSoftwareClosedFlag (#x10), SetRtcAlarm (#x0401), GetRtcAlarm (#x0402),
;;;;     CancelRtcAlarm (#x0403), IsLegacyPowerOff (#x0404), ClearLegacyPowerOff (#x0405),
;;;;     ShutdownAsync (#x0407), RebootAsync (#x0408), SetUserTime (#x0801),
;;;;     InvalidateSystemTime (#x0802), NotifySleepPreparationComplete (#x0803),
;;;;     and SetWakeupTrigger (#x0804).
;;;;   * Adds ptm:play (xspe::ctr::ptm-play) with common PTM queries plus
;;;;     GetPlayHistory (#x0807), GetPlayHistoryStart (#x0808),
;;;;     GetPlayHistoryLength (#x0809), and CalcPlayHistoryStart (#x080B).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::ptm-play" :services ("ptm:play") :commands ())

(declaim (type u32 *ptm-sw-closed* *ptm-rtc-alarm-lo* *ptm-rtc-alarm-hi* *ptm-rtc-alarm-set*
               *ptm-user-time-lo* *ptm-user-time-hi* *ptm-wakeup-mask* *ptm-sleep-ack*
               *ptm-shutdown-req* *ptm-reboot-req* *ptm-play-count*
               *ptm-play-start-lo* *ptm-play-start-hi* *ptm-pedometer-mode*))

(defparameter *ptm-sw-closed* 0)
(defparameter *ptm-rtc-alarm-lo* 0)
(defparameter *ptm-rtc-alarm-hi* 0)
(defparameter *ptm-rtc-alarm-set* 0)
(defparameter *ptm-user-time-lo* 0)
(defparameter *ptm-user-time-hi* 0)
(defparameter *ptm-wakeup-mask* 0)
(defparameter *ptm-sleep-ack* 0)
(defparameter *ptm-shutdown-req* 0)
(defparameter *ptm-reboot-req* 0)
(defparameter *ptm-play-count* 1)
(defparameter *ptm-play-start-lo* #x00010000)
(defparameter *ptm-play-start-hi* 0)
(defparameter *ptm-pedometer-mode* 0)

(defun ptm-ext-reset ()
  (setq *ptm-sw-closed* 0
        *ptm-rtc-alarm-lo* 0
        *ptm-rtc-alarm-hi* 0
        *ptm-rtc-alarm-set* 0
        *ptm-user-time-lo* 0
        *ptm-user-time-hi* 0
        *ptm-wakeup-mask* 0
        *ptm-sleep-ack* 0
        *ptm-shutdown-req* 0
        *ptm-reboot-req* 0
        *ptm-play-count* 1
        *ptm-play-start-lo* #x00010000
        *ptm-play-start-hi* 0
        *ptm-pedometer-mode* 0)
  nil)

(defun ptm-ext-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun ptm-cmd-get-step-history ()
  ;; GetStepHistory (#x0B): (in 1)=hours, (in 2)=start_lo, (in 3)=start_hi, (in 4)=desc, (in 5)=out_ea
  (let ((hours (min (in 1) 24))
        (ea (in 5)))
    (declare (type u32 hours ea))
    (unless (= ea 0)
      (dotimes (i hours)
        (wr16 (+ ea (* i 2)) (logand (+ 10 (* i 5)) #xFFFF))))
    (ptm-ext-reply 1 0))
  nil)

(defun ptm-cmd-get-play-history ()
  ;; GetPlayHistory (#x0807): (in 1)=count, (in 2)=start_lo, (in 3)=start_hi, (in 4)=desc, (in 5)=out_ea
  (let ((want (min (in 1) *ptm-play-count*))
        (ea (in 5)))
    (declare (type u32 want ea))
    (unless (= ea 0)
      (dotimes (i want)
        (let ((e (+ ea (* i 24))))
          (declare (type u32 e))
          (guest-zero e 24)
          (wr32 e #x00040000)                ; title ID hi/lo placeholder
          (wr32 (+ e 4) (+ #x00100000 i))
          (wr32 (+ e 8) 3600)                ; total play time (seconds)
          (wr32 (+ e 12) 1))))               ; launch count
    (ptm-ext-reply 2 0)
    (out 2 want))
  nil)

(defun ptm-sysm-ext-run ()
  (case *ipc-cmd*
    (#x01 (ptm-ext-reply 1 0))                                ; RegisterAlarmClient
    (#x02 (setq *ptm-rtc-alarm-lo* (in 1)                     ; SetRtcAlarm (ptm:u)
                *ptm-rtc-alarm-hi* (in 2)
                *ptm-rtc-alarm-set* 1)
          (ptm-ext-reply 1 0))
    (#x03 (ptm-ext-reply 3 0)                                 ; GetRtcAlarm (ptm:u)
          (out 2 *ptm-rtc-alarm-lo*)
          (out 3 *ptm-rtc-alarm-hi*))
    (#x04 (setq *ptm-rtc-alarm-lo* 0                          ; CancelRtcAlarm (ptm:u)
                *ptm-rtc-alarm-hi* 0
                *ptm-rtc-alarm-set* 0)
          (ptm-ext-reply 1 0))
    (#x0A (ptm-ext-reply 2 0) (out 2 42))                     ; GetStepHistoryEntry
    (#x0B (ptm-cmd-get-step-history))                         ; GetStepHistory
    (#x0D (setq *ptm-pedometer-mode* (logand (in 1) #xFF))    ; SetPedometerRecordingMode
          (ptm-ext-reply 1 0))
    (#x0E (ptm-ext-reply 2 0) (out 2 *ptm-pedometer-mode*))   ; GetPedometerRecordingMode
    (#x0F (ptm-ext-reply 2 0) (out 2 *ptm-sw-closed*))        ; GetSoftwareClosedFlag
    (#x10 (setq *ptm-sw-closed* 0) (ptm-ext-reply 1 0))       ; ClearSoftwareClosedFlag
    (#x11 (ptm-ext-reply 1 0))                                ; ClearStepHistory
    (#x12 (ptm-ext-reply 1 0))                                ; SetStepHistory
    (#x0401 (setq *ptm-rtc-alarm-lo* (in 1)                   ; SetRtcAlarm
                  *ptm-rtc-alarm-hi* (in 2)
                  *ptm-rtc-alarm-set* 1)
            (ptm-ext-reply 1 0))
    (#x0402 (ptm-ext-reply 3 0)                               ; GetRtcAlarm
            (out 2 *ptm-rtc-alarm-lo*)
            (out 3 *ptm-rtc-alarm-hi*))
    (#x0403 (setq *ptm-rtc-alarm-lo* 0                        ; CancelRtcAlarm
                  *ptm-rtc-alarm-hi* 0
                  *ptm-rtc-alarm-set* 0)
            (ptm-ext-reply 1 0))
    (#x0404 (ptm-ext-reply 2 0) (out 2 0))                    ; IsLegacyPowerOff
    (#x0405 (ptm-ext-reply 1 0))                              ; ClearLegacyPowerOff
    (#x0407 (setq *ptm-shutdown-req* 1) (ptm-ext-reply 1 0))  ; ShutdownAsync
    (#x0408 (setq *ptm-reboot-req* 1) (ptm-ext-reply 1 0))    ; RebootAsync
    (#x0801 (setq *ptm-user-time-lo* (in 1)                   ; SetUserTime
                  *ptm-user-time-hi* (in 2))
            (ptm-ext-reply 1 0))
    (#x0802 (ptm-ext-reply 1 0))                              ; InvalidateSystemTime
    (#x0803 (setq *ptm-sleep-ack* (in 1)) (ptm-ext-reply 1 0)) ; NotifySleepPreparationComplete
    (#x0804 (setq *ptm-wakeup-mask* (in 1)) (ptm-ext-reply 1 0)) ; SetWakeupTrigger
    (t (ipc-unknown (iface-of "snx::ctr::ptm") *ipc-cmd*)))
  nil)

(defun ipc-ptm-sysm-ext () (ptm-sysm-ext-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x0A #x0B #x0D #x0E #x0F #x10 #x11 #x12
               #x0401 #x0402 #x0403 #x0404 #x0405 #x0407 #x0408
               #x0801 #x0802 #x0803 #x0804))
    (ctr-body-add "snx::ctr::ptm" c 'ipc-ptm-sysm-ext)))

(defun ptm-play-run ()
  (case *ipc-cmd*
    (#x01 (ptm-ext-reply 1 0))                                ; RegisterAlarmClient
    (#x05 (ptm-ext-reply 2 0) (out 2 1))                      ; GetAdapterState
    (#x06 (ptm-ext-reply 2 0) (out 2 1))                      ; GetShellState
    (#x07 (ptm-ext-reply 2 0) (out 2 5))                      ; GetBatteryLevel
    (#x08 (ptm-ext-reply 2 0) (out 2 0))                      ; GetBatteryChargeState
    (#x09 (ptm-ext-reply 2 0) (out 2 0))                      ; GetPedometerState
    (#x0A (ptm-ext-reply 2 0) (out 2 42))                     ; GetStepHistoryEntry
    (#x0B (ptm-cmd-get-step-history))                         ; GetStepHistory
    (#x0C (ptm-ext-reply 2 0) (out 2 0))                      ; GetTotalStepCount
    (#x0D (setq *ptm-pedometer-mode* (logand (in 1) #xFF))    ; SetPedometerRecordingMode
          (ptm-ext-reply 1 0))
    (#x0E (ptm-ext-reply 2 0) (out 2 *ptm-pedometer-mode*))   ; GetPedometerRecordingMode
    (#x0F (ptm-ext-reply 2 0) (out 2 *ptm-sw-closed*))        ; GetSoftwareClosedFlag
    (#x10 (setq *ptm-sw-closed* 0) (ptm-ext-reply 1 0))       ; ClearSoftwareClosedFlag
    (#x11 (ptm-ext-reply 1 0))                                ; ClearStepHistory
    (#x0807 (ptm-cmd-get-play-history))                       ; GetPlayHistory
    (#x0808 (ptm-ext-reply 3 0)                               ; GetPlayHistoryStart
            (out 2 *ptm-play-start-lo*)
            (out 3 *ptm-play-start-hi*))
    (#x0809 (ptm-ext-reply 2 0) (out 2 *ptm-play-count*))     ; GetPlayHistoryLength
    (#x080B (let ((lo (in 1)) (hi (in 2)))                    ; CalcPlayHistoryStart
              (declare (type u32 lo hi))
              (ptm-ext-reply 3 0)
              (out 2 lo)
              (out 3 hi)))
    (t (ipc-unknown (iface-of "xspe::ctr::ptm-play") *ipc-cmd*)))
  nil)

(defun ipc-ptm-play () (ptm-play-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x0F #x10 #x11
               #x0807 #x0808 #x0809 #x080B))
    (ctr-body-add "xspe::ctr::ptm-play" c 'ipc-ptm-play)))
