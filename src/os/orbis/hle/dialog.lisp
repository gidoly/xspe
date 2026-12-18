;;;; dialog.lisp - the system dialogs a game opens: messages, errors, text input, web pages, sign-in, VR setup, player invitations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No dialog has a picture: each is answered at once, as no one at the
;;;; console would answer it otherwise. A message finishes at its first
;;;; status update after it opens with its first button (OK or YES, id 1)
;;;; pressed; a progress bar runs until the game closes it. Text input
;;;; finishes at once, canceled, its text empty. A web page finishes closed
;;;; as it opens: the user went back. An error message finishes at its first
;;;; update (read). Sign-in (the console is offline), VR setup (no headset)
;;;; and player invitations finish canceled by the user. savedata.lisp's
;;;; dialog is the same model.
;;;;
;;;; The message and web dialogs are CommonDialog ones: statuses 0 none, 1
;;;; initialized, 2 running, 3 finished; their error codes are savedata.lisp's
;;;; +cdlg-error-...+. SceMsgDialogParam: the common base (48 bytes), size
;;;; (u64) at 48, mode (s32: 1 user message, 2 progress bar, 3 system message)
;;;; at 56. SceMsgDialogResult: mode at 0, result (s32: 0 OK) at 4, buttonId
;;;; at 8, 32 reserved bytes. The web dialog's result: its result (s32: 1
;;;; closed by the user) at 0. As [ANYPS5] core/libs/prx/libSceMsgDialog.native
;;;; and libSceWebBrowserDialog (Export.cpp) and [KYTYPS5] src/libs/dialog.cpp.
;;;;
;;;; The text input dialog has its own statuses (0 none, 1 running, 2
;;;; finished) and end statuses (0 OK, 1 canceled, 2 aborted).
;;;; SceImeDialogParam (#x60 bytes): the text's buffer (char16*) at #x28.
;;;; SceImeDialogResult (16 bytes): endstatus (u32) at 0. As [KYTYPS5]
;;;; src/libs/imeDialog.cpp and imeDialog.h.
;;;;
;;;; The error, sign-in, VR setup and player invitation dialogs have the
;;;; CommonDialog statuses too. SceErrorDialogParam (16 bytes): size (s32,
;;;; 16) at 0, errorCode at 4, userId at 8; its own error codes (#x80ED...).
;;;; SceSigninDialogResult (16 bytes): result (s32) at 0. SceVrSetupDialogParam
;;;; (56 bytes): size (u64) at 0, two reserved bytes at 8; its result one
;;;; s32; its own error codes (#x8A7C...). ScePlayerInvitationDialogResult
;;;; (40 bytes): errorCode at 0, result at 4. The web dialog's cookies
;;;; (SceWebBrowserDialogSetCookieParam: 280 bytes, ResetCookieParam: 264,
;;;; each its size at 0) are taken and kept nowhere. As [ANYPS5]
;;;; core/libs/prx (libSceErrorDialog, libSceSigninDialog, libSceVrSetupDialog,
;;;; libScePlayerInvitationDialog, libSceWebBrowserDialog,
;;;; libSceCommonDialog/CommonDialog.hpp).

(in-package :os.orbis)

(defconstant +cdlg-error-result-none+ #x80B80007)
(defconstant +cdlg-none+ 0)
(defconstant +cdlg-initialized+ 1)
(defconstant +cdlg-running+ 2)
(defconstant +cdlg-finished+ 3)

(defconstant +cdlg-error-parameter+ #x80B8000A)
(defconstant +cdlg-result-user-canceled+ 1)

(defmacro define-cdlg-init (lib name var &optional (err '+cdlg-error-already-initialized+))
  "LIB's Initialize NAME: a dialog not yet initialized becomes so (ERR when it is)"
  `(defhle ,lib ,name ()
     (if (= ,var +cdlg-none+)
         (progn (setq ,var +cdlg-initialized+) 0)
         ,err)))

(defmacro define-cdlg-term (lib name var &optional (err '+cdlg-error-not-initialized+))
  "LIB's Terminate NAME: an initialized dialog (whatever its status) becomes none (ERR when it is not)"
  `(defhle ,lib ,name ()
     (if (= ,var +cdlg-none+)
         ,err
         (progn (setq ,var +cdlg-none+) 0))))

(defmacro define-cdlg-status (lib name var)
  "LIB's UpdateStatus or GetStatus NAME: the status"
  `(defhle ,lib ,name () ,var))

;;; ---- messages ------------------------------------------------------------------------------------

(declaim (type u32 *msgd-status* *msgd-mode* *msgd-button*))
(defparameter *msgd-status* 0)
(defparameter *msgd-mode* 0)
(defparameter *msgd-button* 0)

(define-cdlg-init "libSceMsgDialog" "sceMsgDialogInitialize" *msgd-status*)
(defhle "libSceMsgDialog" "sceMsgDialogOpen" :ret :i32 :args ((param :addr))
  (cond ((= *msgd-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((= *msgd-status* +cdlg-running+) +cdlg-error-invalid-state+)
        ((= param 0) +cdlg-error-arg-null+)
        (t (setq *msgd-mode* (mem-read 32 (+ param 56) :le) *msgd-button* 0 *msgd-status* +cdlg-running+)
           (say 1 "msgdialog: opened (mode " (udec *msgd-mode*) ")")
           0)))
;; a running message is answered here; a progress bar keeps running
(defun msgd-update ()
  (when (and (= *msgd-status* +cdlg-running+) (/= *msgd-mode* 2))
    (setq *msgd-button* 1 *msgd-status* +cdlg-finished+))
  *msgd-status*)
(defhle "libSceMsgDialog" "sceMsgDialogUpdateStatus" :ret :i32 :args () (msgd-update))
(defhle "libSceMsgDialog" "sceMsgDialogGetStatus" :ret :i32 :args () *msgd-status*)
(defhle "libSceMsgDialog" "sceMsgDialogClose" :ret :i32 :args ()
  (if (= *msgd-status* +cdlg-running+)
      (progn (setq *msgd-status* +cdlg-finished+) 0)
      +cdlg-error-not-running+))
(defhle "libSceMsgDialog" "sceMsgDialogGetResult" :ret :i32 :args ((result :addr))
  (cond ((= result 0) +cdlg-error-arg-null+)
        ((/= *msgd-status* +cdlg-finished+) +cdlg-error-not-finished+)
        (t (guest-zero (wrap 32 result) 44)
           (mem-write 32 result *msgd-mode* :le)
           (mem-write 32 (+ result 8) *msgd-button* :le)
           0)))
;; a progress bar's message and value: shown nowhere, taken while it runs
(defmacro define-msgd-progress (name)
  `(defhle "libSceMsgDialog" ,name (target arg)
     (if (= *msgd-status* +cdlg-running+) 0 +cdlg-error-not-running+)))
(define-msgd-progress "sceMsgDialogProgressBarInc")
(define-msgd-progress "sceMsgDialogProgressBarSetMsg")
(define-msgd-progress "sceMsgDialogProgressBarSetValue")
(defhle "libSceMsgDialog" "sceMsgDialogTerminate" :ret :i32 :args ()
  (if (= *msgd-status* +cdlg-none+)
      +cdlg-error-not-initialized+
      (progn (setq *msgd-status* +cdlg-none+) 0)))

;;; ---- web pages -----------------------------------------------------------------------------------

(declaim (type u32 *webd-status*))
(defparameter *webd-status* 0)

(define-cdlg-init "libSceWebBrowserDialog" "sceWebBrowserDialogInitialize" *webd-status*)
(defhle "libSceWebBrowserDialog" "sceWebBrowserDialogOpen" :ret :i32 :args ((param :addr))
  (cond ((= *webd-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((= *webd-status* +cdlg-running+) +cdlg-error-invalid-state+)
        ((= param 0) +cdlg-error-arg-null+)
        (t (setq *webd-status* +cdlg-finished+)
           (say 1 "webbrowserdialog: opened, closed at once (no browser)")
           0)))
(defhle "libSceWebBrowserDialog" "sceWebBrowserDialogUpdateStatus" :ret :i32 :args () *webd-status*)
(defhle "libSceWebBrowserDialog" "sceWebBrowserDialogGetStatus" :ret :i32 :args () *webd-status*)
(defhle "libSceWebBrowserDialog" "sceWebBrowserDialogGetResult" :ret :i32 :args ((result :addr))
  (cond ((= result 0) +cdlg-error-arg-null+)
        ((/= *webd-status* +cdlg-finished+) +cdlg-error-not-finished+)
        (t (mem-write 32 result 1 :le) 0)))
(defhle "libSceWebBrowserDialog" "sceWebBrowserDialogTerminate" :ret :i32 :args ()
  (cond ((= *webd-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((= *webd-status* +cdlg-running+) +cdlg-error-result-none+)
        (t (setq *webd-status* +cdlg-none+) 0)))
(defhle "libSceWebBrowserDialog" "sceWebBrowserDialogClose" :ret :i32 :args ()
  (cond ((= *webd-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((/= *webd-status* +cdlg-running+) +cdlg-error-not-running+)
        (t (setq *webd-status* +cdlg-finished+) 0)))
;; (param allowList): a page among those listed (SceWebBrowserDialogAllowList, 424 bytes: size, 20
;; addresses, one needed), closed at once as any other
(defhle "libSceWebBrowserDialog" "sceWebBrowserDialogOpenForPredeterminedContent" :ret :i32 :args ((param :addr) (list :addr))
  (cond ((= *webd-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((= list 0) +cdlg-error-arg-null+)
        ((/= (mem-read 64 list :le) 424) +cdlg-error-parameter+)
        ((= (let ((any 0)) (dotimes (i 20) (unless (= (mem-read 64 (+ list 8 (* 8 i)) :le) 0) (setq any 1))) any) 0)
         +cdlg-error-parameter+)
        ((= param 0) +cdlg-error-arg-null+)
        ((= *webd-status* +cdlg-running+) +cdlg-error-invalid-state+)
        (t (setq *webd-status* +cdlg-finished+)
           (say 1 "webbrowserdialog: opened for predetermined content, closed at once (no browser)")
           0)))
(defmacro define-webd-cookie (name size)
  `(defhle "libSceWebBrowserDialog" ,name (param)
     (cond ((= *webd-status* +cdlg-none+) +cdlg-error-not-initialized+)
           ((= param 0) +cdlg-error-arg-null+)
           ((/= (mem-read 64 param :le) ,size) +cdlg-error-parameter+)
           (t 0))))
(define-webd-cookie "sceWebBrowserDialogSetCookie" 280)
(define-webd-cookie "sceWebBrowserDialogResetCookie" 264)

;;; ---- libSceNpProfileDialog: show a PSN profile, cancelled (not signed in) ------------------------
;;; CommonDialog status machine. Open validates param size/mode and finishes as USER_CANCELED
;;; (no PSN). AnyPS5 (core/libs/prx/libSceNpProfileDialog/Export.cpp, commit 4c882c3, facts only,
;;; GPL-2.0-only): mode 1 normal, 4 grief report; param sizes 128 (Open) / 120 (OpenA).

(defconstant +np-profile-mode-normal+ 1)
(defconstant +np-profile-mode-grief+ 4)
(declaim (type u32 *nppd-status*) (type u64 *nppd-userdata*))
(defparameter *nppd-status* 0)
(defparameter *nppd-userdata* 0)

(defhle "libSceNpProfileDialog" "sceNpProfileDialogInitialize" :ret :i32 :args ()
  (if (/= *nppd-status* +cdlg-none+) +cdlg-error-already-initialized+
      (progn (setq *nppd-status* +cdlg-initialized+ *nppd-userdata* 0) 0)))
(defhle "libSceNpProfileDialog" "sceNpProfileDialogTerminate" :ret :i32 :args ()
  (if (= *nppd-status* +cdlg-none+) +cdlg-error-not-initialized+
      (progn (setq *nppd-status* +cdlg-none+ *nppd-userdata* 0) 0)))
(defhle "libSceNpProfileDialog" "sceNpProfileDialogUpdateStatus" :ret :i32 :args () *nppd-status*)
(defhle "libSceNpProfileDialog" "sceNpProfileDialogGetStatus" :ret :i32 :args () *nppd-status*)

(defun nppd-open (param size userdata-off)
  "open the profile dialog (PARAM of SIZE bytes, userData at USERDATA-OFF); finished cancelled"
  (declare (type u64 param size userdata-off))
  (cond ((or (= *nppd-status* +cdlg-none+) (= *nppd-status* +cdlg-running+)) +cdlg-error-invalid-state+)
        ((= param 0) +cdlg-error-arg-null+)
        (t (let ((psize (mem-read 64 (+ param 48) :le))
                 (mode (mem-read 32 (+ param 56) :le)))
             (declare (type u64 psize mode))
             ;; AnyPS5 marks bad size/mode as unsettled; accept the known layouts and modes 1 and 4 only
             ;; (2 and 3 name no mode).
             (cond ((/= psize size) +cdlg-error-parameter+)
                   ((not (or (= mode +np-profile-mode-normal+) (= mode +np-profile-mode-grief+))) +cdlg-error-parameter+)
                   (t (setq *nppd-userdata* (mem-read 64 (+ param userdata-off) :le)
                            *nppd-status* +cdlg-finished+) 0))))))

(defhle "libSceNpProfileDialog" "sceNpProfileDialogOpen" :ret :i32 :args ((param :addr))
  (nppd-open param 128 88))
(defhle "libSceNpProfileDialog" "sceNpProfileDialogOpenA" :ret :i32 :args ((param :addr))
  (nppd-open param 120 80))

(defhle "libSceNpProfileDialog" "sceNpProfileDialogClose" :ret :i32 :args ()
  ;; AnyPS5: not initialized -> NOT_INITIALIZED; closing a non-running dialog is unsettled.
  (if (= *nppd-status* +cdlg-none+) +cdlg-error-not-initialized+ +cdlg-error-not-running+))
(defhle "libSceNpProfileDialog" "sceNpProfileDialogGetResult" :ret :i32 :args ((result :addr))
  (cond ((= *nppd-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((/= *nppd-status* +cdlg-finished+) +cdlg-error-not-finished+)
        ((= result 0) +cdlg-error-arg-null+)
        (t (guest-zero (wrap 32 result) 48)
           (mem-write 32 result 0 :le)   ; result OK
           (mem-write 32 (+ result 4) 1 :le) ; userAction: canceled
           (mem-write 64 (+ result 8) *nppd-userdata* :le)
           0)))

;;; ---- errors ----------------------------------------------------------------------------------------

(defconstant +errd-error-not-initialized+ #x80ED0001)
(defconstant +errd-error-already-initialized+ #x80ED0002)
(defconstant +errd-error-param+ #x80ED0003)
(defconstant +errd-error-invalid-state+ #x80ED0005)
(declaim (type u32 *errd-status*))
(defparameter *errd-status* 0)

(define-cdlg-init "libSceErrorDialog" "sceErrorDialogInitialize" *errd-status* +errd-error-already-initialized+)
(defhle "libSceErrorDialog" "sceErrorDialogOpen" :ret :i32 :args ((param :addr))
  (cond ((and (/= *errd-status* +cdlg-initialized+) (/= *errd-status* +cdlg-finished+)) +errd-error-invalid-state+)
        ((or (= param 0) (/= (mem-read 32 param :le) 16)) +errd-error-param+)
        (t (say 1 "errordialog: error " (hex (mem-read 32 (+ param 4) :le) 8) " shown, read at once")
           (setq *errd-status* +cdlg-running+)
           0)))
(defhle "libSceErrorDialog" "sceErrorDialogUpdateStatus" :ret :i32 :args ()
  (when (= *errd-status* +cdlg-running+) (setq *errd-status* +cdlg-finished+))
  *errd-status*)
(defhle "libSceErrorDialog" "sceErrorDialogGetStatus" :ret :i32 :args () *errd-status*)
;; ([KYTYPS5] dialog.cpp ErrorDialogClose)
(defhle "libSceErrorDialog" "sceErrorDialogClose" :ret :i32 :args ()
  (if (= *errd-status* +cdlg-running+) (progn (setq *errd-status* +cdlg-finished+) 0) +errd-error-invalid-state+))
(define-cdlg-term "libSceErrorDialog" "sceErrorDialogTerminate" *errd-status* +errd-error-not-initialized+)

;;; ---- sign-in -----------------------------------------------------------------------------------------

(declaim (type u32 *sind-status*))
(defparameter *sind-status* 0)

(define-cdlg-init "libSceSigninDialog" "sceSigninDialogInitialize" *sind-status*)
(defhle "libSceSigninDialog" "sceSigninDialogOpen" :ret :i32 :args ((param :addr))
  (cond ((= *sind-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((= *sind-status* +cdlg-running+) +cdlg-error-result-none+)
        ((= param 0) +cdlg-error-arg-null+)
        (t (setq *sind-status* +cdlg-finished+)
           (say 1 "signindialog: opened, canceled at once (offline)")
           0)))
(define-cdlg-status "libSceSigninDialog" "sceSigninDialogUpdateStatus" *sind-status*)
(defhle "libSceSigninDialog" "sceSigninDialogGetResult" :ret :i32 :args ((result :addr))
  (cond ((= *sind-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((/= *sind-status* +cdlg-finished+) +cdlg-error-not-finished+)
        ((= result 0) +cdlg-error-arg-null+)
        (t (guest-zero (wrap 32 result) 16) (mem-write 32 result +cdlg-result-user-canceled+ :le) 0)))
(defhle "libSceSigninDialog" "sceSigninDialogGetStatus" :ret :i32 :args () *sind-status*)
;; ([KYTYPS5] dialog.cpp SigninDialogClose: finished from any status but none)
(defhle "libSceSigninDialog" "sceSigninDialogClose" :ret :i32 :args ()
  (if (= *sind-status* +cdlg-none+) +cdlg-error-not-initialized+ (progn (setq *sind-status* +cdlg-finished+) 0)))
(define-cdlg-term "libSceSigninDialog" "sceSigninDialogTerminate" *sind-status*)

;;; ---- login ([KYTYPS5] dialog.cpp, namespace LoginDialog) --------------------------------------------------
;;; The user picked is the one logged in, or the dialog's initial focus when it names one; the dialog
;;; finishes at its first update. SceLoginDialogParam (64 bytes): size (s32, 64) at 0, mode (0 all users,
;;; 1 not logged in) at 4, initial focus (s32, -1 none) at 40. SceLoginDialogResult (16): result (0 OK),
;;; the selected user (s32), 8 reserved bytes.

(defconstant +logd-error-not-initialized+ #x81340001)
(defconstant +logd-error-already-initialized+ #x81340002)
(defconstant +logd-error-param-invalid+ #x81340003)
(defconstant +logd-error-invalid-state+ #x81340005)
(declaim (type u32 *logd-status* *logd-user*))
(defparameter *logd-status* 0)
(defparameter *logd-user* #xFFFFFFFF)

;; KytyPS5's LoginDialogParamInitialize (by NID, no name known here): size 64, the exclusion lists and the
;; initial focus -1, the rest 0
(defhle "libSceLoginDialog" "#3NPobi5lNmk" :ret :void :args ((param :addr))
  (when (/= param 0)
    (guest-zero (wrap 32 param) 64)
    (mem-write 32 param 64 :le)
    (dotimes (i 9) (mem-write 32 (+ param 8 (* 4 i)) #xFFFFFFFF :le)))
  0)
(defhle "libSceLoginDialog" "sceLoginDialogInitialize" :ret :i32 :args ()
  (if (/= *logd-status* +cdlg-none+)
      +logd-error-already-initialized+
      (progn (setq *logd-status* +cdlg-initialized+ *logd-user* +user-id+) 0)))
(defhle "libSceLoginDialog" "sceLoginDialogTerminate" :ret :i32 :args ()
  (if (= *logd-status* +cdlg-none+)
      +logd-error-not-initialized+
      (progn (setq *logd-status* +cdlg-none+ *logd-user* #xFFFFFFFF) 0)))
(defhle "libSceLoginDialog" "sceLoginDialogOpen" :ret :i32 :args ((param :addr))
  (cond ((and (/= *logd-status* +cdlg-initialized+) (/= *logd-status* +cdlg-finished+)) +logd-error-invalid-state+)
        ((or (= param 0) (/= (mem-read 32 param :le) 64) (> (mem-read 32 (+ param 4) :le) 1)) +logd-error-param-invalid+)
        (t (let ((focus (mem-read 32 (+ param 40) :le)))
             (setq *logd-user* (if (= focus #xFFFFFFFF) +user-id+ focus)))
           (setq *logd-status* +cdlg-running+)
           (say 1 "logindialog: opened, user " (udec *logd-user*) " picked at once")
           0)))
(defhle "libSceLoginDialog" "sceLoginDialogClose" :ret :i32 :args ()
  (if (= *logd-status* +cdlg-none+) +logd-error-not-initialized+ (progn (setq *logd-status* +cdlg-finished+) 0)))
(defhle "libSceLoginDialog" "sceLoginDialogUpdateStatus" :ret :i32 :args ()
  (when (= *logd-status* +cdlg-running+) (setq *logd-status* +cdlg-finished+))
  *logd-status*)
(defhle "libSceLoginDialog" "sceLoginDialogGetStatus" :ret :i32 :args () *logd-status*)
(defhle "libSceLoginDialog" "sceLoginDialogGetResult" :ret :i32 :args ((result :addr))
  (cond ((= *logd-status* +cdlg-none+) +logd-error-not-initialized+)
        ((= result 0) +logd-error-param-invalid+)
        (t (guest-zero (wrap 32 result) 16) (mem-write 32 (+ result 4) *logd-user* :le) 0)))

;;; ---- VR setup ----------------------------------------------------------------------------------------

(defconstant +vrd-error-not-initialized+ #x8A7C0001)
(defconstant +vrd-error-already-initialized+ #x8A7C0002)
(defconstant +vrd-error-invalid-argument+ #x8A7C0003)
(defconstant +vrd-error-busy+ #x8A7C0005)
(declaim (type u32 *vrd-status*))
(defparameter *vrd-status* 0)

(define-cdlg-init "libSceVrSetupDialog" "sceVrSetupDialogInitialize" *vrd-status* +vrd-error-already-initialized+)
(defhle "libSceVrSetupDialog" "sceVrSetupDialogOpen" :ret :i32 :args ((param :addr))
  (cond ((or (= param 0) (/= (mem-read 64 param :le) 56) (/= (mem-read 16 (+ param 8) :le) 0)) +vrd-error-invalid-argument+)
        ((= *vrd-status* +cdlg-none+) +vrd-error-not-initialized+)
        ((= *vrd-status* +cdlg-running+) +vrd-error-busy+)
        (t (setq *vrd-status* +cdlg-finished+)
           (say 1 "vrsetupdialog: opened, canceled at once (no headset)")
           0)))
(define-cdlg-status "libSceVrSetupDialog" "sceVrSetupDialogUpdateStatus" *vrd-status*)
(defhle "libSceVrSetupDialog" "sceVrSetupDialogGetResult" :ret :i32 :args ((result :addr))
  (cond ((= result 0) +vrd-error-invalid-argument+)
        ((= *vrd-status* +cdlg-none+) +vrd-error-not-initialized+)
        (t (mem-write 32 result +cdlg-result-user-canceled+ :le)
           (if (= *vrd-status* +cdlg-finished+) 0 +vrd-error-busy+))))
(defhle "libSceVrSetupDialog" "sceVrSetupDialogClose" :ret :i32 :args ()
  (cond ((= *vrd-status* +cdlg-none+) +vrd-error-not-initialized+)
        (t (when (= *vrd-status* +cdlg-running+) (setq *vrd-status* +cdlg-finished+)) 0)))
(define-cdlg-term "libSceVrSetupDialog" "sceVrSetupDialogTerminate" *vrd-status* +vrd-error-not-initialized+)

;;; ---- player invitations --------------------------------------------------------------------------------

(declaim (type u32 *pinvd-status*))
(defparameter *pinvd-status* 0)

(define-cdlg-init "libScePlayerInvitationDialog" "scePlayerInvitationDialogInitialize" *pinvd-status*)
(defhle "libScePlayerInvitationDialog" "scePlayerInvitationDialogOpen" :ret :i32 :args ((param :addr))
  (cond ((= *pinvd-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((= *pinvd-status* +cdlg-running+) +cdlg-error-invalid-state+)
        ((= param 0) +cdlg-error-arg-null+)
        (t (setq *pinvd-status* +cdlg-running+)
           (say 1 "playerinvitationdialog: opened, canceled at its first update (offline)")
           0)))
(defhle "libScePlayerInvitationDialog" "scePlayerInvitationDialogUpdateStatus" :ret :i32 :args ()
  (when (= *pinvd-status* +cdlg-running+) (setq *pinvd-status* +cdlg-finished+))
  *pinvd-status*)
(defhle "libScePlayerInvitationDialog" "scePlayerInvitationDialogGetResult" :ret :i32 :args ((result :addr))
  (cond ((= *pinvd-status* +cdlg-none+) +cdlg-error-not-initialized+)
        ((/= *pinvd-status* +cdlg-finished+) +cdlg-error-not-finished+)
        ((= result 0) +cdlg-error-arg-null+)
        (t (guest-zero (wrap 32 result) 40) (mem-write 32 (+ result 4) +cdlg-result-user-canceled+ :le) 0)))
(define-cdlg-term "libScePlayerInvitationDialog" "scePlayerInvitationDialogTerminate" *pinvd-status*)

;;; ---- text input ----------------------------------------------------------------------------------

(defconstant +imed-error-busy+ #x80BC0001)
(defconstant +imed-error-invalid-address+ #x80BC0031)
(defconstant +imed-error-not-running+ #x80BC0105)
(defconstant +imed-error-not-finished+ #x80BC0106)
(defconstant +imed-error-not-in-use+ #x80BC0107)
(declaim (type u32 *imed-status* *imed-end*))
(defparameter *imed-status* 0)                 ; 0 none, 1 running, 2 finished
(defparameter *imed-end* 0)                    ; 0 OK, 1 canceled, 2 aborted

;; the panel ([KYTYPS5] imeDialog.cpp ComputePanelSize, ImeDialogGetPanelSizeExtended, ...PositionAndForm):
;; SceImeDialogParam's type (u32) at 4, supported languages (u64) at 8, option (u32) at #x20, posx and posy
;; (f32) at #x30 and #x34, the alignments (u32) at #x38 and #x3C. SceImeKeyboardExtendedParam (136 bytes):
;; option at 0, priority at #x28, disableDevice at #x40, extKeyboardMode at #x44, 60 reserved bytes at #x48.
;; A panel 793 wide (370 for numbers) and 528 high (628 multiline, 522 for numbers; with an external
;; keyboard that hides it 103 / 203, 168 / 268 for the other types, 102 for numbers), twice that over 2K.
(defconstant +imed-error-invalid-type+ #x80BC0011)
(defconstant +imed-error-invalid-languages+ #x80BC0012)
(defconstant +imed-error-invalid-option+ #x80BC0015)
(defconstant +imed-error-invalid-extended+ #x80BC001C)
(declaim (type u32 *imed-type* *imed-option* *imed-ext* *imed-x* *imed-y* *imed-ha* *imed-va*))
(defparameter *imed-type* 0)
(defparameter *imed-option* 0)
(defparameter *imed-ext* 0)            ; the extended option, bit 31 set when there is one
(defparameter *imed-x* 0)
(defparameter *imed-y* 0)
(defparameter *imed-ha* 0)
(defparameter *imed-va* 0)

(defun imed-keep (param extended)
  (declare (type u64 param extended))
  (setq *imed-type* (mem-read 32 (+ param 4) :le) *imed-option* (mem-read 32 (+ param #x20) :le)
        *imed-x* (mem-read 32 (+ param #x30) :le) *imed-y* (mem-read 32 (+ param #x34) :le)
        *imed-ha* (mem-read 32 (+ param #x38) :le) *imed-va* (mem-read 32 (+ param #x3C) :le)
        *imed-ext* (if (= extended 0) 0 (logior #x80000000 (mem-read 32 extended :le)))))
(defun imed-width (type option)
  (declare (type u64 type option))
  (* (if (= type 4) 370 793) (if (logbitp 14 option) 2 1)))
(defun imed-height (type option ext)
  (declare (type u64 type option ext))
  (let ((hide (if (and (logbitp 31 ext) (logbitp 4 option) (logbitp 10 ext)) 1 0))
        (multi (logand option 1)))
    (declare (type u64 hide multi))
    (* (cond ((= type 4) (if (= hide 1) 102 522))
             ((= type 1) (if (= hide 1) (if (= multi 1) 203 103) (if (= multi 1) 628 528)))
             (t (if (= hide 1) (if (= multi 1) 268 168) (if (= multi 1) 628 528))))
       (if (logbitp 14 option) 2 1))))
(defun imed-extended-ok (e)
  "KytyPS5's ValidateExtended -> 1 when the extended parameter is valid, else 0"
  (declare (type u64 e))
  (let ((opt (mem-read 32 e :le)) (zero 1))
    (declare (type u64 opt zero))
    (dotimes (i 60) (when (/= (mem-read 8 (+ e #x48 i)) 0) (setq zero 0)))
    (if (and (= (logand opt (lognot #x5FDE)) 0)
         (or (not (logbitp 14 opt)) (logbitp 7 opt))
         (<= (mem-read 32 (+ e #x28) :le) 3) (<= (mem-read 32 (+ e #x40) :le) 7)
         (= (logand (mem-read 32 (+ e #x44) :le) (lognot #x1C000003)) 0)
         (= zero 1))
        1 0)))
(defhle "libSceImeDialog" "sceImeDialogGetPanelSizeExtended" :ret :i32
  :args ((param :addr) (extended :addr) (width :addr) (height :addr))
  (cond ((or (= param 0) (= width 0) (= height 0)) +imed-error-invalid-address+)
        ((> (mem-read 32 (+ param 4) :le) 4) +imed-error-invalid-type+)
        ((/= (logand (mem-read 32 (+ param #x20) :le) (lognot #x7BFF)) 0) +imed-error-invalid-option+)
        ((/= (logand (mem-read 64 (+ param 8) :le) (lognot #x1FF1FFFFF)) 0) +imed-error-invalid-languages+)
        ((and (/= extended 0) (= (imed-extended-ok extended) 0)) +imed-error-invalid-extended+)
        (t (let ((type (mem-read 32 (+ param 4) :le)) (option (mem-read 32 (+ param #x20) :le))
                 (ext (if (= extended 0) 0 (logior #x80000000 (mem-read 32 extended :le)))))
             (mem-write 32 width (imed-width type option) :le)
             (mem-write 32 height (imed-height type option ext) :le))
           0)))
(defhle "libSceImeDialog" "sceImeDialogGetPanelSize" :ret :i32 :args ((param :addr) (width :addr) (height :addr))
  (cond ((or (= param 0) (= width 0) (= height 0)) +imed-error-invalid-address+)
        ((> (mem-read 32 (+ param 4) :le) 4) +imed-error-invalid-type+)
        ((/= (logand (mem-read 32 (+ param #x20) :le) (lognot #x7BFF)) 0) +imed-error-invalid-option+)
        ((/= (logand (mem-read 64 (+ param 8) :le) (lognot #x1FF1FFFFF)) 0) +imed-error-invalid-languages+)
        (t (mem-write 32 width (imed-width (mem-read 32 (+ param 4) :le) (mem-read 32 (+ param #x20) :le)) :le)
           (mem-write 32 height (imed-height (mem-read 32 (+ param 4) :le) (mem-read 32 (+ param #x20) :le) 0) :le)
           0)))
;; SceImeDialogPanelPositionAndForm (28 bytes): type (2), posx, posy, the two alignments, width, height
(defhle "libSceImeDialog" "sceImeDialogGetPanelPositionAndForm" :ret :i32 :args ((form :addr))
  (cond ((= *imed-status* 0) +imed-error-not-in-use+)
        ((= form 0) +imed-error-invalid-address+)
        (t (mem-write 32 form 2 :le) (mem-write 32 (+ form 4) *imed-x* :le) (mem-write 32 (+ form 8) *imed-y* :le)
           (mem-write 32 (+ form 12) *imed-ha* :le) (mem-write 32 (+ form 16) *imed-va* :le)
           (mem-write 32 (+ form 20) (imed-width *imed-type* *imed-option*) :le)
           (mem-write 32 (+ form 24) (imed-height *imed-type* *imed-option* *imed-ext*) :le)
           0)))

(defhle "libSceImeDialog" "sceImeDialogInit" :ret :i32 :args ((param :addr) (extended :addr))
  (cond ((/= *imed-status* 0) +imed-error-busy+)
        ((= param 0) +imed-error-invalid-address+)
        (t (let ((text (mem-read 64 (+ param #x28) :le)))
             (when (/= text 0) (mem-write 16 text 0 :le)))
           (imed-keep param extended)
           (setq *imed-status* 1 *imed-end* 0)
           (say 1 "imedialog: opened, canceled at once (no keyboard)")
           0)))
(defhle "libSceImeDialog" "sceImeDialogGetStatus" :ret :i32 :args ()
  (when (= *imed-status* 1) (setq *imed-status* 2 *imed-end* 1))
  *imed-status*)
(defhle "libSceImeDialog" "sceImeDialogAbort" :ret :i32 :args ()
  (cond ((= *imed-status* 0) +imed-error-not-in-use+)
        ((/= *imed-status* 1) +imed-error-not-running+)
        (t (setq *imed-status* 2 *imed-end* 2) 0)))
(defhle "libSceImeDialog" "sceImeDialogGetResult" :ret :i32 :args ((result :addr))
  (cond ((= *imed-status* 0) +imed-error-not-in-use+)
        ((= result 0) +imed-error-invalid-address+)
        ((/= *imed-status* 2) +imed-error-not-finished+)
        (t (guest-zero (wrap 32 result) 16) (mem-write 32 result *imed-end* :le) 0)))
(defhle "libSceImeDialog" "sceImeDialogTerm" :ret :i32 :args ()
  (cond ((= *imed-status* 0) +imed-error-not-in-use+)
        ((/= *imed-status* 2) +imed-error-not-finished+)
        (t (setq *imed-status* 0) 0)))
