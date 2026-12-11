;;;; hooks.lisp - the IPC area's hooks, defined again for the services: their reset, an object's last reference.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; src/sys/horizon/ipc/object.lisp declares SERVICES-RESET, SERVICES-TICK
;;;; and OBJ-FREED notinline and defines them empty; this file, after every
;;;; service, gives each service its part.

(in-package :sys.horizon.service)

(defun services-reset ()
  "the services' state as on a console fresh from the factory"
  (sm-reset)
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
  (prepo-reset)
  (stpl-reset)
  (mm-reset)
  (irs-reset)
  (misc-extra-reset)
  (sysmisc-reset)
  (sysbatch-g-reset)
  (sysbatch-h-reset)
  (sysbatch-i-reset)
  nil)

(defun services-timers (now)
  "the periodic service timers at virtual time NOW, microseconds"
  (declare (type u64 now))
  (hid-tick now)
  (vi-tick now)
  (audren-tick now)
  (audout-tick now)
  (nn-audio-tick now)
  nil)

(defun services-tick (now)
  "the services' timed work at virtual time NOW, microseconds"
  (declare (type u64 now))
  (nvdrv-tick now)
  (services-timers now)
  ;; one poll of the host's sockets for bsd and ldn: each takes what its sockets got
  (let ((changed (net-tick)))
    (bsd-tick changed)
    (ldn-tick changed))
  nil)

(defun os-expire (now)
  "periodic service timers due at virtual time NOW fire"
  (declare (type u64 now))
  (services-timers now)
  nil)

(defun os-next-deadline ()
  "the earliest deadline of a waited service timer or GPU turn, or NO-DEADLINE"
  (min (vi-next-deadline) (min (audren-next-deadline) (min (audout-next-deadline) (min (nn-audio-next-deadline) (nv-gpu-next-deadline))))))

(defun sys.horizon.kernel:event-signal-hook (e)
  (declare (type u32 e))
  (gsv-syncpoint-request e))

(defun nv-syncpt-hook ()
  (gsv-syncpt-changed))

(defun fsp-save-size (type journal)
  (declare (type (unsigned-byte 32) type journal))
  (am-save-size type journal))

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
  (mm-obj-freed o)
  (gsv-obj-freed o)
  nil)
