;;;; shot.lisp - libSceScreenShot: screenshot control, overlay validation, no capture service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No screenshot service is attached. The game can disable and enable
;;;; screenshots and their notifications, test the disabled state, and set
;;;; an overlay image (checked against the file). Capture and the service
;;;; parameter calls have no known result without that service and stay as
;;;; TODOs. Arguments, checks and error codes as [ANYPS5]
;;;; core/libs/prx/libSceScreenShot/Export.cpp (commit 4c882c3).

(in-package :os.orbis)

(defconstant +shot-error-argument+ #x80BE0001)
(defconstant +shot-error-overlay-file+ #x80BE0003)
(defconstant +shot-error-overlay-size+ #x80BE000E)
(defconstant +shot-overlay-max-path+ #x400)
(defconstant +shot-large-overlay-sdk+ #x3500000)

(declaim (type u32 *shot-disabled*))
(defparameter *shot-disabled* 0)

(defun shot-string-fits (text max-len)
  "1 when TEXT is 0 or a NUL-ended guest string of at most MAX-LEN bytes before NUL"
  (declare (type u64 text max-len))
  (if (= text 0)
      1
      (let ((i 0) (ok 0))
        (declare (type u64 i ok))
        (loop while (and (= ok 0) (<= i max-len))
              do (if (= (mem-read 8 (+ text i)) 0)
                     (setq ok 1)
                     (setq i (+ i 1))))
        ok)))

(defun shot-overlay-max (large) (declare (type u64 large)) (if (= large 0) 1919 3839))
(defun shot-overlay-max-y (large) (declare (type u64 large)) (if (= large 0) 1079 2159))
(defun shot-overlay-max-size (large)
  (declare (type u64 large))
  (if (= large 0) (* 2 1024 1024) (* 8 1024 1024)))

(defun shot-sdk-version ()
  "the process's compiled SDK version from ProcParam, or 0"
  (let ((p (aref *mod-procparam* 0))) (if (= p 0) 0 (mem-read 32 (+ p #x10) :le))))

(defun shot-set-overlay (path offset-x offset-y)
  (declare (type u64 path offset-x offset-y))
  (let* ((large (if (>= (shot-sdk-version) +shot-large-overlay-sdk+) 1 0))
         (max-x (shot-overlay-max large))
         (max-y (shot-overlay-max-y large))
         (max-size (shot-overlay-max-size large))
         (ox (sext 32 (wrap 32 offset-x)))
         (oy (sext 32 (wrap 32 offset-y))))
    (declare (type u64 large max-x max-y max-size) (type (signed-byte 64) ox oy))
    (cond ((= path 0) +shot-error-argument+)
          ((or (< ox 0) (> ox max-x) (< oy 0) (> oy max-y)) +shot-error-argument+)
          ((= (shot-string-fits path (- +shot-overlay-max-path+ 1)) 0) +shot-error-argument+)
          (t (let* ((fd (file-open path 0)))
               (declare (type (signed-byte 64) fd))
               (if (< fd 0)
                   +shot-error-overlay-file+
                   (let* ((is-dir (= (fd-dir (wrap 32 fd)) 1))
                          (size (fd-size (wrap 32 fd))))
                     (declare (type u64 size))
                     (fd-close (wrap 32 fd))
                     (cond (is-dir +shot-error-overlay-file+)
                           ((or (= size 0) (> size max-size)) +shot-error-overlay-size+)
                           (t 0)))))))))

(defhle "libSceScreenShot" "sceScreenShotDisable" :ret :i32 :args ()
  (setq *shot-disabled* 1) 0)
(defhle "libSceScreenShot" "sceScreenShotEnable" :ret :i32 :args ()
  (setq *shot-disabled* 0) 0)
(defhle "libSceScreenShot" "sceScreenShotDisableNotification" :ret :i32 :args () 0)
(defhle "libSceScreenShot" "sceScreenShotEnableNotification" :ret :i32 :args () 0)

(defhle "libSceScreenShot" "sceScreenShotIsDisabled" :ret :i32 :args ((id :i32) (out :addr))
  (cond ((or (= (wrap 32 id) #xFFFFFFFF) (= out 0)) +shot-error-argument+)
        (t (mem-write 32 out *shot-disabled* :le) 0)))

(defhle "libSceScreenShot" "sceScreenShotSetOverlayImage" :ret :i32 :args ((path :addr) (offset-x :i32) (offset-y :i32))
  (shot-set-overlay path offset-x offset-y))
(defhle "libSceScreenShot" "sceScreenShotSetOverlayImageWithOrigin" :ret :i32 :args ((path :addr) (offset-x :i32) (offset-y :i32) (origin :i32))
  (let ((o (sext 32 (wrap 32 origin))))
    (declare (type (signed-byte 64) o))
    (if (or (< o 1) (> o 9))
        +shot-error-argument+
        (shot-set-overlay path offset-x offset-y))))

(defhle-todo "libSceScreenShot"
  "sceScreenShotCapture" :ret :i32 :args ((type :u32) (result :addr) (cancel :addr) (cancel-arg :addr))
  "sceScreenShotGetAppInfo" :ret :i32 :args ((id :i32) (info :addr))
  "sceScreenShotGetDrcParam" :ret :i32 :args ((id :i32) (first :addr) (first-count :u64) (second :addr) (third :addr) (third-count :u64) (fourth :addr))
  "sceScreenShotIsVshScreenCaptureDisabled" :ret :i32 :args ((out :addr))
  "sceScreenShotSetDrcParam" :ret :i32 :args ((param :addr))
  "sceScreenShotSetParam" :ret :i32 :args ((param :addr)))
