;;;; npparty.lisp - libSceNpParty: party state for a user not in a party.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No PSN party is active. The library keeps initialized state and a
;;;; handler registration flag; queries report NOT_IN_PARTY / state 2
;;;; (NOT_IN_PARTY) and operations that need a party fail with NOT_IN_PARTY
;;;; after argument checks. Facts only from [ANYPS5]
;;;; core/libs/prx/libSceNpParty/Export.cpp (commit 4c882c3, GPL-2.0-only).

(in-package :os.orbis)

(defconstant +npparty-error-already-initialized+ #x80552502)
(defconstant +npparty-error-not-initialized+ #x80552503)
(defconstant +npparty-error-invalid-argument+ #x80552504)
(defconstant +npparty-error-not-in-party+ #x80552506)
(defconstant +npparty-error-handler-state+ #x80552511)
(defconstant +npparty-state-not-in-party+ 2)

(declaim (type u32 *npparty-init* *npparty-handler* *npparty-private*))
(defparameter *npparty-init* 0)
(defparameter *npparty-handler* 0)     ; a handler callback was registered
(defparameter *npparty-private* 0)     ; a private handler was registered

(defun npparty-ensure-init ()
  (if (= *npparty-init* 0) +npparty-error-not-initialized+ 0))

(defhle "libSceNpParty" "sceNpPartyInitialize" :ret :i32 :args ((param :addr))
  (cond ((= param 0) +npparty-error-invalid-argument+)
        ((= (mem-read 32 param :le) 0) +npparty-error-invalid-argument+)
        ((/= *npparty-init* 0) +npparty-error-already-initialized+)
        (t (setq *npparty-init* 1 *npparty-handler* 0 *npparty-private* 0) 0)))

(defhle "libSceNpParty" "sceNpPartyTerminate" :ret :i32 :args ()
  (if (= *npparty-init* 0)
      +npparty-error-not-initialized+
      (progn (setq *npparty-init* 0 *npparty-handler* 0 *npparty-private* 0) 0)))

(defhle "libSceNpParty" "sceNpPartyCheckCallback" :ret :i32 :args ()
  (npparty-ensure-init))

(defun npparty-get-state (state)
  (declare (type u64 state))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= state 0) +npparty-error-invalid-argument+)
        (t (mem-write 16 state +npparty-state-not-in-party+ :le) 0)))

(defhle "libSceNpParty" "sceNpPartyGetState" :ret :i32 :args ((state :addr))
  (npparty-get-state state))

(defhle "libSceNpParty" "sceNpPartyGetStateAsUser" :ret :i32 :args ((user-id :i32) (state :addr))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (wrap 32 user-id) 0) +npparty-error-invalid-argument+)
        (t (npparty-get-state state))))

(defhle "libSceNpParty" "sceNpPartyGetStateAsUserA" :ret :i32 :args ((user-id :i32) (state :addr))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (wrap 32 user-id) #xFFFFFFFF) +npparty-error-invalid-argument+)
        (t (npparty-get-state state))))

(defun npparty-not-in-party-out (out)
  (declare (type u64 out))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= out 0) +npparty-error-invalid-argument+)
        (t +npparty-error-not-in-party+)))

(defhle "libSceNpParty" "sceNpPartyGetId" :ret :i32 :args ((id :addr)) (npparty-not-in-party-out id))
(defhle "libSceNpParty" "sceNpPartyGetMemberInfo" :ret :i32 :args ((a0 :u16) (member-info :addr)) (npparty-not-in-party-out member-info))
(defhle "libSceNpParty" "sceNpPartyGetMemberInfoA" :ret :i32 :args ((a0 :u16) (member-info :addr)) (npparty-not-in-party-out member-info))
(defhle "libSceNpParty" "sceNpPartyGetMemberSessionInfo" :ret :i32 :args ((a0 :u16) (info :addr)) (npparty-not-in-party-out info))
(defhle "libSceNpParty" "sceNpPartyGetMemberVoiceInfo" :ret :i32 :args ((a0 :u16) (a1 :u16) (state :addr)) (npparty-not-in-party-out state))
(defhle "libSceNpParty" "sceNpPartyGetMembers" :ret :i32 :args ((list :addr)) (npparty-not-in-party-out list))
(defhle "libSceNpParty" "sceNpPartyGetMembersA" :ret :i32 :args ((list :addr)) (npparty-not-in-party-out list))
(defhle "libSceNpParty" "sceNpPartyGetVoiceChatPriority" :ret :i32 :args ((priority :addr)) (npparty-not-in-party-out priority))
(defhle "libSceNpParty" "sceNpPartySendBinaryMessage" :ret :i32 :args ((send-params :addr)) (npparty-not-in-party-out send-params))

(defun npparty-register-handler (handlers reject-registered)
  (declare (type u64 handlers reject-registered))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= handlers 0) +npparty-error-invalid-argument+)
        ((and (= reject-registered 1) (= *npparty-handler* 1)) +npparty-error-handler-state+)
        (t (setq *npparty-handler* 1) 0)))

(defhle "libSceNpParty" "sceNpPartyRegisterHandler" :ret :i32 :args ((handlers :addr) (userdata :addr))
  (npparty-register-handler handlers 0))
(defhle "libSceNpParty" "sceNpPartyRegisterHandlerA" :ret :i32 :args ((handlers :addr) (a1 :addr))
  (npparty-register-handler handlers 1))

(defhle "libSceNpParty" "sceNpPartyRegisterPrivateHandler" :ret :i32 :args ((handler :addr))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= *npparty-handler* 0) +npparty-error-handler-state+)
        (t (setq *npparty-private* 1) 0)))

(defhle "libSceNpParty" "sceNpPartyUnregisterPrivateHandler" :ret :i32 :args ()
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= *npparty-private* 0) +npparty-error-handler-state+)
        (t (setq *npparty-private* 0) 0)))

(defun npparty-create (user-id param bad-user-id)
  (declare (type u64 user-id param bad-user-id))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (wrap 32 user-id) bad-user-id) +npparty-error-invalid-argument+)
        ((= param 0) +npparty-error-invalid-argument+)
        (t +npparty-error-not-in-party+)))

(defhle "libSceNpParty" "sceNpPartyCreate" :ret :i32 :args ((user-id :i32) (param :addr))
  (npparty-create user-id param #xFFFFFFFF))
(defhle "libSceNpParty" "sceNpPartyCreateA" :ret :i32 :args ((user-id :i32) (param :addr))
  (npparty-create user-id param #xFFFFFFFF))

(defhle "libSceNpParty" "sceNpPartyJoin" :ret :i32 :args ((user-id :i32) (param :addr))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (wrap 32 user-id) #xFFFFFFFF) +npparty-error-invalid-argument+)
        ((= param 0) +npparty-error-invalid-argument+)
        (t +npparty-error-not-in-party+)))

(defhle "libSceNpParty" "sceNpPartyLeave" :ret :i32 :args ((user-id :u16) (param :addr))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (logand user-id #xFFFF) 0) +npparty-error-invalid-argument+)
        (t +npparty-error-not-in-party+)))

(defhle "libSceNpParty" "sceNpPartySetVoiceChatPriority" :ret :i32 :args ((priority :i32))
  (let ((p (wrap 32 priority)))
    (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
          ((or (< p 1) (> p 2)) +npparty-error-invalid-argument+)
          (t +npparty-error-not-in-party+))))

(defun npparty-show-invitation (user-id param)
  (declare (type u64 user-id param))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (logand user-id #xFFFF) 0) +npparty-error-invalid-argument+)
        ((= param 0) +npparty-error-invalid-argument+)
        (t +npparty-error-not-in-party+)))

(defhle "libSceNpParty" "sceNpPartyShowInvitationList" :ret :i32 :args ((user-id :u16) (param :addr))
  (npparty-show-invitation user-id param))
(defhle "libSceNpParty" "sceNpPartyShowInvitationListA" :ret :i32 :args ((user-id :u16) (param :addr))
  (npparty-show-invitation user-id param))
