;;;; nvn.lisp - NVN hooks and display frame count wired into ounce (ga10f, mme2, a78c, params.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.nvn)

(defvar *t-shows* nil)

(defun isa.sm53::mx-show (gva width height)
  (setq *t-shows* (append *t-shows* (list (list gva width height))))
  (if (/= gva 0) 1 0))

(defun t-put-cstr (addr text)
  (loop for c across text for i from 0 do (nw8 (+ addr i) (char-code c)))
  (nw8 (+ addr (length text)) 0)
  addr)

(t-reset)
(sys.horizon.nn:hook-install)

(t-check "gpu gpfifo class is ga10f" (isa.sm53:mx-model-value :gpfifo-class) #xC76F)
(t-check "gpu model has tsg" (isa.sm53:mx-model-has :tsg) t)
(t-check "cpu model is a78c (lse)" (isa.a64::a64-has :lse) t)

(let* ((objs (t-setup-basic))
       (dev (first objs))
       (mp (second objs))
       (q (third objs))
       (texb (+ +t-obj-base+ #x600))
       (tex0 (+ +t-obj-base+ #x680))
       (tex1 (+ +t-obj-base+ #x700))
       (winb (+ +t-obj-base+ #x800))
       (win (+ +t-obj-base+ #x840))
       (snc (+ +t-obj-base+ #xA00))
       (idx (+ +t-obj-base+ #xB40))
       (texarr (+ +t-obj-base+ #xB80))
       (strbuf (+ +t-obj-base+ #xC00))
       (shown0 sys.horizon.service::*vi-shown*))
  (let ((gpa-name (t-put-cstr strbuf "nvnDeviceGetProcAddress"))
        (init-name (t-put-cstr (+ strbuf #x40) "nvnDeviceInitialize"))
        (pres-name (t-put-cstr (+ strbuf #x80) "nvnQueuePresentTexture"))
        (miss-name (t-put-cstr (+ strbuf #xC0) "nvnNonExistentFunc")))
    (t-check "bootstrap nvnDeviceGetProcAddress nonzero" (/= (nvn-bootstrap-loader gpa-name) 0) t)
    (t-check "proc nvnDeviceInitialize nonzero" (/= (nvn-device-get-proc-address dev init-name) 0) t)
    (t-check "proc nvnQueuePresentTexture nonzero" (/= (nvn-device-get-proc-address dev pres-name) 0) t)
    (t-check "proc unknown is 0" (nvn-device-get-proc-address dev miss-name) 0))

  (let ((found0 sys.horizon.service::*nvn-found*)
        (zero0 sys.horizon.service::*nvn-zero*))
    (setq sys.horizon.service::*horizon-trace* 1
          sys.horizon.service::*nvn-said* 0
          sys.horizon.service::*nvn-found* 0
          sys.horizon.service::*nvn-zero* 0)
    (nvn-device-get-proc-address dev (+ strbuf #x80))
    (nvn-device-get-proc-address dev (+ strbuf #xC0))
    (sys.horizon.service:nvn-lookups-say)
    (t-check "trace counted found" sys.horizon.service::*nvn-found* 1)
    (t-check "trace counted zero" sys.horizon.service::*nvn-zero* 1)
    (setq sys.horizon.service::*horizon-trace* 0
          sys.horizon.service::*nvn-found* found0
          sys.horizon.service::*nvn-zero* zero0))

  (dolist (pair (list (list tex0 #x20000) (list tex1 #x24000)))
    (nvn-texture-builder-set-defaults texb)
    (nvn-texture-builder-set-device texb dev)
    (nvn-texture-builder-set-size-2d texb 64 64)
    (nvn-texture-builder-set-format texb #x25)
    (nvn-texture-builder-set-storage texb mp (second pair))
    (nvn-texture-initialize (first pair) texb))
  (nw64 texarr tex0)
  (nw64 (+ texarr 8) tex1)
  (nvn-window-builder-set-defaults winb)
  (nvn-window-builder-set-device winb dev)
  (nvn-window-builder-set-textures winb 2 texarr)
  (t-check "window initialize" (nvn-window-initialize win winb) 1)
  (nvn-sync-initialize snc dev)
  (t-check "acquire result" (nvn-window-acquire-texture win snc idx) 0)
  (t-check "acquire texture 0" (nr32 idx) 0)
  (setq *t-shows* nil)
  (nvn-queue-present-texture q win 0)
  (t-check "present shows texture 0" (car (last *t-shows*)) (list (nr64 (+ tex0 +tex-gpu+)) 64 64))
  (t-check "vi counts presented frame" (- sys.horizon.service::*vi-shown* shown0) 1))
