;;;; npparty.lisp - libSceNpParty: party state for a user not in a party.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No PSN party is active. The library keeps initialized state and a
;;;; handler registration flag; queries report NOT_IN_PARTY / state 2
;;;; (NOT_IN_PARTY) and operations that need a party fail with NOT_IN_PARTY
;;;; after argument checks. Create/Join/Leave/ShowInvitationList validate
;;;; guest parameter structs (sizes, zero ranges, entry uniqueness, data
;;;; bounds) before the NOT_IN_PARTY result. Facts only from [ANYPS5]
;;;; core/libs/prx/libSceNpParty/Export.cpp (commit 4c882c3, GPL-2.0-only).

(in-package :os.orbis)

(defconstant +npparty-error-already-initialized+ #x80552502)
(defconstant +npparty-error-not-initialized+ #x80552503)
(defconstant +npparty-error-invalid-argument+ #x80552504)
(defconstant +npparty-error-not-in-party+ #x80552506)
(defconstant +npparty-error-handler-state+ #x80552511)
(defconstant +npparty-state-not-in-party+ 2)
(defconstant +npparty-version-legacy+ #x054FFFFF)
(defconstant +npparty-version-reserved+ #x01700000)

(declaim (type u32 *npparty-init* *npparty-handler* *npparty-private* *npparty-version*))
(defparameter *npparty-init* 0)
(defparameter *npparty-handler* 0)     ; a handler callback was registered
(defparameter *npparty-private* 0)     ; a private handler was registered
(defparameter *npparty-version* 0)

(defun npparty-ensure-init ()
  (if (= *npparty-init* 0) +npparty-error-not-initialized+ 0))

(defhle "libSceNpParty" "sceNpPartyInitialize" :ret :i32 :args ((param :addr))
  (cond ((= param 0) +npparty-error-invalid-argument+)
        ((= (mem-read 32 param :le) 0) +npparty-error-invalid-argument+)
        ((/= *npparty-init* 0) +npparty-error-already-initialized+)
        (t (setq *npparty-version* (mem-read 32 param :le)
                 *npparty-init* 1 *npparty-handler* 0 *npparty-private* 0) 0)))

(defhle "libSceNpParty" "sceNpPartyTerminate" :ret :i32 :args ()
  (if (= *npparty-init* 0)
      +npparty-error-not-initialized+
      (progn (setq *npparty-init* 0 *npparty-handler* 0 *npparty-private* 0 *npparty-version* 0) 0)))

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
        ;; AnyPS5 reads the callback pointer at handlers+8 as a guest pointer.
        (t (progn (mem-read 64 (+ handlers 8) :le) (setq *npparty-handler* 1) 0))))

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

(defun npparty-range-zero-p (base off bytes)
  "1 when BYTES at BASE+OFF are all zero"
  (declare (type u64 base off bytes))
  (let ((i 0) (ok 1))
    (declare (type u64 i ok))
    (loop while (and (= ok 1) (< i bytes))
          do (progn (when (/= (mem-read 8 (+ base off i)) 0) (setq ok 0))
                    (setq i (+ i 1))))
    ok))

(defun npparty-entry-eq-p (base entry-size i j)
  "1 when entries I and J of ENTRY-SIZE bytes at BASE are equal"
  (declare (type u64 base entry-size i j))
  (let ((k 0) (eqv 1) (ai (+ base (* i entry-size))) (aj (+ base (* j entry-size))))
    (declare (type u64 k eqv ai aj))
    (loop while (and (= eqv 1) (< k entry-size))
          do (progn (when (/= (mem-read 8 (+ ai k)) (mem-read 8 (+ aj k))) (setq eqv 0))
                    (setq k (+ k 1))))
    eqv))

(defun npparty-entries-unique-p (addr count entry-size)
  "1 when COUNT entries of ENTRY-SIZE at ADDR are pairwise different"
  (declare (type u64 addr count entry-size))
  (let ((i 0) (ok 1))
    (declare (type u64 i ok))
    (loop while (and (= ok 1) (< i count))
          do (let ((j (+ i 1)))
               (declare (type u64 j))
               (loop while (and (= ok 1) (< j count))
                     do (progn (when (= (npparty-entry-eq-p addr entry-size i j) 1) (setq ok 0))
                               (setq j (+ j 1))))
               (setq i (+ i 1))))
    ok))

(defun npparty-blob-ok-p (addr size)
  "1 when SIZE is 0, or ADDR is readable for SIZE bytes (size <= 0x800)"
  (declare (type u64 addr size))
  (cond ((= size 0) 1)
        ((= addr 0) 0)
        ((> size #x800) 0)
        (t (let ((i 0)) (declare (type u64 i))
             (loop while (< i size) do (progn (mem-read 8 (+ addr i)) (setq i (+ i 1))))
             1))))

(defun npparty-validate-create (param variant-a)
  "1 when PARAM is a valid create param for VARIANT-A (1) or non-A (0)"
  (declare (type u64 param variant-a))
  (if (= param 0)
      0
      (let* ((entry-size (if (= variant-a 1) 8 #x14))
             (array-off (if (= variant-a 1) #xC0 #x2C0))
             (count-off (if (= variant-a 1) #xC8 #x2C8))
             (flag-off (if (= variant-a 1) #xC9 #x2C9))
             (data-off (if (= variant-a 1) #xD0 #x2D0))
             (size-off (if (= variant-a 1) #xD8 #x2D8))
             (tail-off (if (= variant-a 1) #xDA #x2DA))
             (data-size (mem-read 16 (+ param size-off) :le))
             (count (mem-read 8 (+ param count-off)))
             (flag (mem-read 8 (+ param flag-off)))
             (ok 1))
        (declare (type u64 entry-size array-off count-off flag-off data-off size-off tail-off data-size count flag ok))
        (when (> data-size #x800) (setq ok 0))
        (when (> count #x10) (setq ok 0))
        (when (= ok 1)
          (when (/= count 0)
            (let ((entries (mem-read 64 (+ param array-off) :le)))
              (declare (type u64 entries))
              (cond ((= entries 0) (setq ok 0))
                    ((= (npparty-entries-unique-p entries count entry-size) 0) (setq ok 0))))))
        (when (= ok 1)
          (let ((data (mem-read 64 (+ param data-off) :le)))
            (declare (type u64 data))
            (if (= variant-a 1)
                (progn
                  (when (and (= count 0) (/= flag 0) (> *npparty-version* +npparty-version-legacy+)) (setq ok 0))
                  (when (and (= ok 1) (/= data 0) (/= data-size 0) (= (npparty-blob-ok-p data data-size) 0)) (setq ok 0))
                  (when (and (= ok 1) (= (npparty-range-zero-p param 0 #x80) 0)) (setq ok 0))
                  (when (and (= ok 1) (= (npparty-range-zero-p param #x82 #x3E) 0)) (setq ok 0))
                  (when (and (= ok 1) (= (npparty-range-zero-p param #xCA 6) 0)) (setq ok 0))
                  (when (and (= ok 1) (= (npparty-range-zero-p param tail-off #x36) 0)) (setq ok 0)))
                (progn
                  (when (and (>= *npparty-version* +npparty-version-reserved+) (= (npparty-range-zero-p param #xC0 #x200) 0)) (setq ok 0))
                  (when (and (= ok 1) (>= *npparty-version* +npparty-version-reserved+) (/= count 0) (= data 0)) (setq ok 0))
                  (when (and (= ok 1) (/= data 0) (/= data-size 0) (= (npparty-blob-ok-p data data-size) 0)) (setq ok 0))
                  (when (and (= ok 1) (= count 0))
                    (when (= (npparty-range-zero-p param 0 #x80) 0) (setq ok 0))
                    (when (and (= ok 1) (= (npparty-range-zero-p param #x82 #x3E) 0)) (setq ok 0))
                    (when (and (= ok 1) (= (npparty-range-zero-p param (+ flag-off 1) 6) 0)) (setq ok 0))
                    (when (and (= ok 1) (= (npparty-range-zero-p param tail-off #x36) 0)) (setq ok 0)))))))
        ok)))

(defun npparty-create (user-id param bad-user-id variant-a)
  (declare (type u64 user-id param bad-user-id variant-a))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (wrap 32 user-id) bad-user-id) +npparty-error-invalid-argument+)
        ((= (npparty-validate-create param variant-a) 0) +npparty-error-invalid-argument+)
        (t +npparty-error-not-in-party+)))

(defhle "libSceNpParty" "sceNpPartyCreate" :ret :i32 :args ((user-id :i32) (param :addr))
  (npparty-create user-id param #xFFFFFFFF 0))
(defhle "libSceNpParty" "sceNpPartyCreateA" :ret :i32 :args ((user-id :i32) (param :addr))
  (npparty-create user-id param #xFFFFFFFF 1))

(defhle "libSceNpParty" "sceNpPartyJoin" :ret :i32 :args ((user-id :i32) (param :addr))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (wrap 32 user-id) #xFFFFFFFF) +npparty-error-invalid-argument+)
        ((= param 0) +npparty-error-invalid-argument+)
        ;; AnyPS5 reads param.data[0] (first byte) and rejects when it is 0.
        ((= (mem-read 8 param) 0) +npparty-error-invalid-argument+)
        (t +npparty-error-not-in-party+)))

(defhle "libSceNpParty" "sceNpPartyLeave" :ret :i32 :args ((user-id :u16) (param :addr))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (logand user-id #xFFFF) 0) +npparty-error-invalid-argument+)
        (t (if (= param 0)
               +npparty-error-not-in-party+
               (let ((data (mem-read 64 param :le))
                     (size (mem-read 16 (+ param 8) :le)))
                 (declare (type u64 data size))
                 (cond ((> size #x800) +npparty-error-invalid-argument+)
                       ((and (/= data 0) (/= size 0) (= (npparty-blob-ok-p data size) 0)) +npparty-error-invalid-argument+)
                       (t +npparty-error-not-in-party+)))))))

(defhle "libSceNpParty" "sceNpPartySetVoiceChatPriority" :ret :i32 :args ((priority :i32))
  (let ((p (wrap 32 priority)))
    (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
          ((or (< p 1) (> p 2)) +npparty-error-invalid-argument+)
          (t +npparty-error-not-in-party+))))

(defun npparty-validate-invitation (param variant-a)
  "1 when PARAM is a valid invitation-list param for VARIANT-A (1) or non-A (0)"
  (declare (type u64 param variant-a))
  (if (= param 0)
      0
      (let* ((count-off (if (= variant-a 1) #x8 #x208))
             (array-off (if (= variant-a 1) #x0 #x200))
             (size-off (if (= variant-a 1) #x18 #x218))
             (entry-size (if (= variant-a 1) 8 #x14))
             (data-size (mem-read 16 (+ param size-off) :le))
             (count (mem-read 8 (+ param count-off)))
             (ok 1))
        (declare (type u64 count-off array-off size-off entry-size data-size count ok))
        (when (> data-size #x800) (setq ok 0))
        (when (> count #x10) (setq ok 0))
        (when (and (= ok 1) (/= count 0))
          (let ((entries (mem-read 64 (+ param array-off) :le)))
            (declare (type u64 entries))
            (cond ((= entries 0) (setq ok 0))
                  ((= (npparty-entries-unique-p entries count entry-size) 0) (setq ok 0)))))
        (when (= ok 1)
          (if (= variant-a 1)
              (let ((flag (mem-read 8 (+ param #x9)))
                    (data (mem-read 64 (+ param #x10) :le)))
                (declare (type u64 flag data))
                (when (and (/= data 0) (/= data-size 0) (= (npparty-blob-ok-p data data-size) 0)) (setq ok 0))
                (when (and (= ok 1) (= count 0) (/= flag 0) (> *npparty-version* +npparty-version-legacy+)) (setq ok 0))
                (when (and (= ok 1) (= (npparty-range-zero-p param #xA 6) 0)) (setq ok 0))
                (when (and (= ok 1) (= (npparty-range-zero-p param #x1A #x36) 0)) (setq ok 0)))
              (let ((data (mem-read 64 (+ param #x210) :le)))
                (declare (type u64 data))
                (when (and (/= data 0) (/= data-size 0) (= (npparty-blob-ok-p data data-size) 0)) (setq ok 0))
                (when (and (= ok 1) (= (npparty-range-zero-p param #x20A 6) 0)) (setq ok 0))
                (when (and (= ok 1) (= (npparty-range-zero-p param #x21A #x36) 0)) (setq ok 0))
                (when (and (= ok 1) (>= *npparty-version* +npparty-version-reserved+)
                           (= (npparty-range-zero-p param #x000 #x200) 0)) (setq ok 0)))))
        ok)))

(defun npparty-show-invitation (user-id param variant-a)
  (declare (type u64 user-id param variant-a))
  (cond ((= *npparty-init* 0) +npparty-error-not-initialized+)
        ((= (logand user-id #xFFFF) 0) +npparty-error-invalid-argument+)
        ((= (npparty-validate-invitation param variant-a) 0) +npparty-error-invalid-argument+)
        (t +npparty-error-not-in-party+)))

(defhle "libSceNpParty" "sceNpPartyShowInvitationList" :ret :i32 :args ((user-id :u16) (param :addr))
  (npparty-show-invitation user-id param 0))
(defhle "libSceNpParty" "sceNpPartyShowInvitationListA" :ret :i32 :args ((user-id :u16) (param :addr))
  (npparty-show-invitation user-id param 1))
