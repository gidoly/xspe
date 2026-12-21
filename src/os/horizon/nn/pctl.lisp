;;;; pctl.lisp - nn::pctl without a pctl session: unrestricted parental controls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/pctl.c and pctl.hook ([SCARLETNX]). *(UNVERIFIED)*

(in-package :os.horizon.nn)

(defhook nnpctl-initialize "_ZN2nn4pctl10InitializeEv"
  :family nn-pctl :ret :u32 :args ()
  0)

(defhook nnpctl-permitted "_ZN2nn4pctl32CheckFreeCommunicationPermissionEb"
  :family nn-pctl :ret :bool :args ((show-error :bool))
  (declare (ignore show-error))
  1)

(defhook nnpctl-permitted "_ZN2nn4pctl25TryBeginFreeCommunicationEb"
  :family nn-pctl :ret :bool :args ((show-error :bool)))

(defhook nnpctl-permitted "_ZN2nn4pctl27CheckStereoVisionPermissionEb"
  :family nn-pctl :ret :bool :args ((show-error :bool)))

(defhook nnpctl-yes "_ZN2nn4pctl28IsFreeCommunicationAvailableEv"
  :family nn-pctl :ret :bool :args ()
  1)

(defhook nnpctl-yes "_ZN2nn4pctl23IsStereoVisionPermittedEv"
  :family nn-pctl :ret :bool :args ())

(defhook nnpctl-success "_ZN2nn4pctl20EndFreeCommunicationEv"
  :family nn-pctl :ret :u32 :args ()
  0)

(defhook nnpctl-success "_ZN2nn4pctl24ConfirmSnsPostPermissionEv"
  :family nn-pctl :ret :u32 :args ())

(defhook nnpctl-no "_ZN2nn4pctl20IsRestrictionEnabledEv"
  :family nn-pctl :ret :bool :args ()
  0)

(defhook nnpctl-no "_ZN2nn4pctl30IsRestrictionTemporaryUnlockedEv"
  :family nn-pctl :ret :bool :args ())

(defhook nnpctl-no "_ZN2nn4pctl33IsRestrictedSystemSettingsEnteredEv"
  :family nn-pctl :ret :bool :args ())

(defhook nnpctl-no "_ZN2nn4pctl26GetStereoVisionRestrictionEv"
  :family nn-pctl :ret :bool :args ())

(defhook nnpctl-no "_ZN2nn4pctl15IsPairingActiveEv"
  :family nn-pctl :ret :bool :args ())

(defhook nnpctl-no "_ZN2nn4pctl18IsPlayTimerEnabledEv"
  :family nn-pctl :ret :bool :args ())

(defhook nnpctl-no "_ZN2nn4pctl23IsRestrictedByPlayTimerEv"
  :family nn-pctl :ret :bool :args ())

(defhook nnpctl-none "_ZN2nn4pctl14GetSafetyLevelEv"
  :family nn-pctl :ret :u32 :args ()
  0)

(defhook nnpctl-none "_ZN2nn4pctl21GetRestrictedFeaturesEv"
  :family nn-pctl :ret :u32 :args ())

(defhook nnpctl-none "_ZN2nn4pctl40GetFreeCommunicationApplicationListCountEv"
  :family nn-pctl :ret :u32 :args ())

(defhook nnpctl-no-time "_ZN2nn4pctl25GetPlayTimerRemainingTimeEv"
  :family nn-pctl :ret :i64 :args ()
  0)

(defhook nnpctl-play-timer-display-info "_ZN2nn4pctl36GetPlayTimerRemainingTimeDisplayInfoEPNS0_33PlayTimerRemainingTimeDisplayInfoE"
  :family nn-pctl :ret :void :args ((info :addr))
  (when (/= info 0)
    (dotimes (i #x18) (ww8 (+ info i) 0))
    (ww8 info 7))
  nil)
