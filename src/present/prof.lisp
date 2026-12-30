;;;; prof.lisp - the presenters' profiling macros: each calls lib's profiler where the build has it, else is its body alone.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One set for every host (vk, dx12, mtl, sw, a8); in a file of its own because the CPU's presenters do not load
;;;; ../core/gfx/common.lisp. HOST-DEV-NOW-NS is each host's.

(in-package :present)

(defmacro maybe-prof-phase (phase-id &body body)
  (let ((wp (and (find-package :lib) (find-symbol "WITH-PROF-PHASE" :lib))))
    (if wp
        `(,wp ((logand ,phase-id 15)) ,@body)
        `(progn ,@body))))

(defmacro maybe-prof-phase-void (phase-id &body body)
  (let ((wp (and (find-package :lib) (find-symbol "WITH-PROF-PHASE-VOID" :lib))))
    (if wp
        `(,wp ((logand ,phase-id 15)) ,@body)
        `(progn ,@body nil))))

(defmacro maybe-prof-wait (caller &optional (form nil form-p))
  (let* ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
         (ca (and (find-package :lib) (find-symbol "*COUNTERS-ACTIVE*" :lib)))
         (fn (and (find-package :lib) (find-symbol "PROF-RECORD-WAIT" :lib)))
         (active (cond ((and en ca) `(or (/= ,en 0) (/= ,ca 0)))
                       (en `(/= ,en 0))
                       (ca `(/= ,ca 0))
                       (t nil))))
    (cond
      ((and active fn form-p)
       `(if ,active
            (let ((prof-t0 (host-dev-now-ns)))
              (declare (type u64 prof-t0))
              ,form
              (let ((prof-t1 (host-dev-now-ns)))
                (declare (type u64 prof-t1))
                (,fn (logand ,caller 15) (if (>= prof-t1 prof-t0) (- prof-t1 prof-t0) 0))))
            ,form))
      ((and active fn)
       `(when ,active
          (,fn (logand ,caller 15) 0)))
      (form-p form)
      (t nil))))

(declaim (type (unsigned-byte 64) *prof-batch-dispatches*))
(defparameter *prof-batch-dispatches* 0)

(defmacro maybe-prof-dispatch-flush (&optional (wait-ns 0))
  (let ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
        (fn (and (find-package :lib) (find-symbol "PROF-RECORD-DISPATCH" :lib))))
    (if (and en fn)
        `(when (> *prof-batch-dispatches* 0)
           (when (/= ,en 0)
             (,fn *prof-batch-dispatches* 1 ,wait-ns))
           (setq *prof-batch-dispatches* 0))
        `(setq *prof-batch-dispatches* 0))))

(defmacro maybe-prof-present (now-ns)
  (let ((in (and (find-package :lib) (find-symbol "*PROF-INITED*" :lib)))
        (en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
        (fn (and (find-package :lib) (find-symbol "PROF-PRESENT" :lib))))
    (if (and in en fn)
        `(progn
           (maybe-prof-dispatch-flush 0)
           (when (or (= ,in 0) (/= ,en 0))
             (,fn ,now-ns)))
        (if (and en fn)
            `(progn
               (maybe-prof-dispatch-flush 0)
               (when (/= ,en 0)
                 (,fn ,now-ns)))
            `(maybe-prof-dispatch-flush 0)))))

(defmacro maybe-prof-finish-void (site form)
  (let ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
        (fn (and (find-package :lib) (find-symbol "PROF-RECORD-FINISH" :lib))))
    (if (and en fn)
        `(if (/= ,en 0)
             (let ((prof-t0 (host-dev-now-ns)))
               (declare (type u64 prof-t0))
               (maybe-prof-dispatch-flush 0)
               ,form
               (let ((prof-t1 (host-dev-now-ns)))
                 (declare (type u64 prof-t1))
                 (,fn ,site (if (>= prof-t1 prof-t0) (- prof-t1 prof-t0) 0))))
             (progn
               (setq *prof-batch-dispatches* 0)
               ,form))
        form)))

(defmacro maybe-prof-finish-rc (site form)
  (let ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
        (fn (and (find-package :lib) (find-symbol "PROF-RECORD-FINISH" :lib))))
    (if (and en fn)
        `(if (/= ,en 0)
             (let* ((prof-t0 (host-dev-now-ns))
                    (prof-rc (progn (maybe-prof-dispatch-flush 0) ,form))
                    (prof-t1 (host-dev-now-ns)))
               (declare (type u64 prof-t0 prof-t1) (type s32 prof-rc))
               (,fn ,site (if (>= prof-t1 prof-t0) (- prof-t1 prof-t0) 0))
               prof-rc)
             (progn
               (setq *prof-batch-dispatches* 0)
               ,form))
        form)))

(defmacro maybe-prof-upload (bytes)
  (let* ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
         (ca (and (find-package :lib) (find-symbol "*COUNTERS-ACTIVE*" :lib)))
         (fn (and (find-package :lib) (find-symbol "PROF-RECORD-UPLOAD" :lib)))
         (active (cond ((and en ca) `(or (/= ,en 0) (/= ,ca 0)))
                       (en `(/= ,en 0))
                       (ca `(/= ,ca 0))
                       (t nil))))
    (if (and active fn)
        `(when ,active
           (,fn ,bytes))
        nil)))

(defmacro maybe-prof-dispatch ()
  (let ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib))))
    (if en
        `(when (/= ,en 0)
           (setq *prof-batch-dispatches* (wrap 64 (+ *prof-batch-dispatches* 1))))
        nil)))

(defmacro maybe-prof-dispatch-skip (reason)
  (let* ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
         (ca (and (find-package :lib) (find-symbol "*COUNTERS-ACTIVE*" :lib)))
         (fn (and (find-package :lib) (find-symbol "PROF-RECORD-DISPATCH-SKIP" :lib)))
         (active (cond ((and en ca) `(or (/= ,en 0) (/= ,ca 0)))
                       (en `(/= ,en 0))
                       (ca `(/= ,ca 0))
                       (t nil))))
    (if (and active fn)
        `(when ,active
           (,fn (logand ,reason 7)))
        nil)))
