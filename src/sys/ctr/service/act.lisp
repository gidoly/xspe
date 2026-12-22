;;;; act.lisp - act:u and act:a, Nintendo Network ID / Account service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("ACT Services") and Azahar's core/hle/service/act/act.cpp
;;;; [AZAHAR] (unverified on a console):
;;;;
;;;;   * Models a single local offline account slot (slot 1 / #xFE current)
;;;;     so commercial titles querying NNID / account metadata (PersistentId,
;;;;     TransferableIdBase, AccountId, CountryName, PrincipalId, IsCommitted,
;;;;     MiiName, UtcOffset, etc.) receive valid structured responses.
;;;;   * Exposes Initialize (#x01), GetErrorCode (#x02), GetAccountCount (#x05),
;;;;     GetAccountDataBlock (#x06), GetAccountManagerInfo (#x07),
;;;;     GetAccountIndexOfFriendAccountId (#x0B),
;;;;     AcquireIndependentServiceToken (#x0D), GetIndependentServiceToken (#x0E),
;;;;     and IsNetworkAccount (#x12).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::act" :services ("act:u" "act:a") :commands ())

(defconstant +act-current-slot+ #xFE)
(defconstant +act-persistent-id+ #x80000001)
(defconstant +act-principal-id+ #x00000001)

(declaim (type u32 *act-initialized* *act-sdk-version*))
(defparameter *act-initialized* 0)
(defparameter *act-sdk-version* 0)

(defun act-reset ()
  (setq *act-initialized* 0 *act-sdk-version* 0)
  nil)

(defun act-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun act-write-ascii-id (ea sz)
  "write ASCII account ID 'xspe_user' NUL-terminated into EA (up to SZ bytes)"
  (declare (type u32 ea sz))
  (when (>= sz 10)
    (wr8 (+ ea 0) 120) (wr8 (+ ea 1) 115) (wr8 (+ ea 2) 112) (wr8 (+ ea 3) 101)
    (wr8 (+ ea 4) 95)  (wr8 (+ ea 5) 117) (wr8 (+ ea 6) 115) (wr8 (+ ea 7) 101)
    (wr8 (+ ea 8) 114) (wr8 (+ ea 9) 0))
  nil)

(defun act-write-mii-name (ea sz)
  "write UTF-16LE Mii name 'xspe' into EA (up to SZ bytes)"
  (declare (type u32 ea sz))
  (when (>= sz 10)
    (wr16 (+ ea 0) 120) (wr16 (+ ea 2) 115) (wr16 (+ ea 4) 112) (wr16 (+ ea 6) 101)
    (wr16 (+ ea 8) 0))
  nil)

(defun act-cmd-get-data-block ()
  ;; GetAccountDataBlock: (in 1)=slot (u8), (in 2)=size, (in 3)=blk_id, (in 4)=desc, (in 5)=ea
  (let ((slot (logand (in 1) #xFF)) (sz (min (in 2) #x1000)) (blk (in 3)) (ea (in 5)))
    (declare (type u32 slot sz blk ea))
    (if (and (/= slot +act-current-slot+) (/= slot 1))
        (ipc-error +r-out-of-range+)
        (progn
          (unless (or (= ea 0) (= sz 0))
            (host-mem-zero ea sz)
            (case blk
              (#x05 (when (>= sz 4) (wr32 ea +act-persistent-id+)))       ; PersistentId
              (#x06 (when (>= sz 8) (wr32 ea 1) (wr32 (+ ea 4) #x00010000))) ; TransferableIdBase
              (#x08 (act-write-ascii-id ea sz))                           ; AccountId (NNID)
              (#x0B (when (>= sz 3) (wr8 ea 85) (wr8 (+ ea 1) 83) (wr8 (+ ea 2) 0))) ; Country "US"
              (#x0C (when (>= sz 4) (wr32 ea +act-principal-id+)))        ; PrincipalId
              (#x0D (when (>= sz 1) (wr8 ea 0)))                          ; IsPasswordCacheEnabled
              (#x11 (when (>= sz 1) (wr8 ea 1)))                          ; IsCommitted
              (#x1B (act-write-mii-name ea sz))                           ; MiiName (UTF-16LE)
              (#x1D (when (>= sz 1) (wr8 ea 0)))                          ; IsServerAccountDeleted
              (#x23 (when (>= sz 8) (wr32 ea 0) (wr32 (+ ea 4) 0)))       ; UtcOffset
              (t nil)))
          (act-reply 1 0))))
  nil)

(defun act-cmd-get-manager-info ()
  ;; GetAccountManagerInfo: (in 1)=size, (in 2)=blk_id, (in 3)=desc, (in 4)=ea
  (let ((sz (min (in 1) #x1000)) (blk (in 2)) (ea (in 4)))
    (declare (type u32 sz blk ea))
    (unless (or (= ea 0) (= sz 0))
      (host-mem-zero ea sz)
      (when (and (= blk 1) (>= sz 4)) (wr32 ea 1)))
    (act-reply 1 0))
  nil)

(defun act-run ()
  (case *ipc-cmd*
    (#x01 (setq *act-sdk-version* (in 1) *act-initialized* 1) ; Initialize
          (act-reply 1 0))
    (#x02 (let ((res (in 1)))                                 ; GetErrorCode
            (declare (type u32 res))
            (act-reply 2 0)
            (out 2 (if (= res +ok+) 0 (logior #x01600000 (logand res #xFFFF))))))
    (#x05 (act-reply 2 0) (out 2 1))                          ; GetAccountCount -> 1
    (#x06 (act-cmd-get-data-block))                           ; GetAccountDataBlock
    (#x07 (act-cmd-get-manager-info))                         ; GetAccountManagerInfo
    (#x0B (act-reply 2 0) (out 2 1))                          ; GetAccountIndexOfFriendAccountId
    (#x0D (act-reply 1 0))                                    ; AcquireIndependentServiceToken
    (#x0E (act-reply 1 0))                                    ; GetIndependentServiceToken
    (#x12 (act-reply 2 0) (out 2 0))                          ; IsNetworkAccount -> 0 (local)
    (t (ipc-unknown (iface-of "xspe::ctr::act") *ipc-cmd*)))
  nil)

(defun ipc-act () (act-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x05 #x06 #x07 #x0B #x0D #x0E #x12))
    (ctr-body-add "xspe::ctr::act" c 'ipc-act)))
