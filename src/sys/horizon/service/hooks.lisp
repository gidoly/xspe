;;;; hooks.lisp - the IPC area's hooks, defined again for the services: their reset, an object's last reference.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; src/sys/horizon/ipc/object.lisp declares SERVICES-RESET, SERVICES-TICK
;;;; and OBJ-FREED notinline and defines them empty; this file, after every
;;;; service, gives each service its part.

(in-package :sys.horizon.service)

(defun services-reset ()
  "the services' state as on a console fresh from the factory"
  (set-reset)
  (fsp-reset)
  (time-reset)
  (acc-reset)
  (am-reset)
  (apm-reset)
  (hid-reset)
  (nvdrv-reset)
  (gsv-reset)
  (vi-reset)
  (bsd-reset)
  (rand-reset)
  (ldn-reset)
  (nifm-reset)
  (audio-reset)
  (pl-reset)
  (ldr-reset)
  (ssl-reset)
  nil)

(defun services-tick (now)
  "the services' timed work at virtual time NOW, microseconds"
  (declare (type u64 now))
  (hid-tick now)
  (nvdrv-tick now)
  (vi-tick now)
  ;; one poll of the host's sockets for bsd and ldn: each takes what its sockets got
  (let ((changed (net-tick)))
    (bsd-tick changed)
    (ldn-tick changed))
  (audren-tick now)
  nil)

(defun obj-freed (o)
  (declare (type u32 o))
  (fsp-obj-freed o)
  (am-obj-freed o)
  (bsd-obj-freed o)
  (ldn-obj-freed o)
  (nifm-obj-freed o)
  (audio-obj-freed o)
  (ldr-obj-freed o)
  (ssl-obj-freed o)
  nil)
