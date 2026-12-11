;;;; syscommon.lisp - shared Horizon batch service helpers and cross-family state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: HLE buffer/handle/event helpers and shared thermal state across Horizon service modules.

(in-package :sys.horizon.service)

;;; ---- shared helpers -----------------------------------------------------------------------------

(defmacro sysmisc-give (var iface &optional obj-name)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) ,(or obj-name '(aref *obj-name* self)))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max) rc-out-of-handles (progn (setq ,var (+ ,o 1)) rc-ok)))))

(defmacro sysmisc-event (var signaled)
  `(progn (setq ,var (event-give ,signaled)) (if (= ,var 0) rc-out-of-handles rc-ok)))

(defun sysmisc-zero-buf (a size)
  (declare (type (unsigned-byte 64) a size))
  (when (/= a 0) (dotimes (i size) (ww8 (+ a i) 0)))
  nil)

(defmacro sysh-zero-out (var size)
  "zero SIZE bytes of output raw message VAR at macroexpand time via OUT-PUT"
  (let ((forms nil) (off 0) (rem size))
    (loop while (>= rem 8) do (push `(out-put (+ ,var ,off) 8 0) forms) (incf off 8) (decf rem 8))
    (loop while (>= rem 4) do (push `(out-put (+ ,var ,off) 4 0) forms) (incf off 4) (decf rem 4))
    (loop while (>= rem 2) do (push `(out-put (+ ,var ,off) 2 0) forms) (incf off 2) (decf rem 2))
    (when (= rem 1) (push `(out-put (+ ,var ,off) 1 0) forms))
    `(progn ,@(nreverse forms))))

(defmacro sysg-zero-out (var size)
  "alias of SYSH-ZERO-OUT for migrated Batch G bodies"
  `(sysh-zero-out ,var ,size))

(defmacro sysh-move-stub (var)
  "allocate a moved session handle for xspe::stub::IObject into VAR"
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of "xspe::stub::IObject") 0)))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max)
           rc-out-of-handles
           (progn (setq ,var (session-new ,o))
                  (if (= ,var 0) rc-out-of-handles rc-ok))))))

(defmacro sysh-event-and-obj (ev-var sig obj-var iface)
  "allocate event EV-VAR (signaled SIG) and child object OBJ-VAR of IFACE"
  (let ((rc (gensym "RC")))
    `(let ((,rc (sysmisc-event ,ev-var ,sig)))
       (declare (type (unsigned-byte 32) ,rc))
       (if (= ,rc rc-ok)
           (sysmisc-give ,obj-var ,iface)
           ,rc))))

(defmacro sysh-events (&rest vars)
  "allocate an unsignaled event into each handle variable in VARS"
  (let ((rc (gensym "RC")) (form 'rc-ok))
    (dolist (v (reverse vars))
      (setq form `(let ((,rc (sysmisc-event ,v 0)))
                    (declare (type (unsigned-byte 32) ,rc))
                    (if (= ,rc rc-ok) ,form ,rc))))
    form))

(defmacro si-seq (&rest forms)
  "evaluate handle/object allocation FORMS sequentially, stopping at first error"
  (let ((rc (gensym "RC")) (form 'rc-ok))
    (dolist (f (reverse forms))
      (setq form `(let ((,rc ,f))
                    (declare (type (unsigned-byte 32) ,rc))
                    (if (= ,rc rc-ok) ,form ,rc))))
    form))

;;; ---- shared cross-family state (tc / ts) --------------------------------------------------------

(declaim (type (unsigned-byte 8) *sg-tc-virt-en*)
         (type (unsigned-byte 32) *sg-tc-virt-temp*))

(defparameter *sg-tc-virt-en* 0)
(defparameter *sg-tc-virt-temp* 35000)

(defun syscommon-reset ()
  "reset cross-family Horizon service state at boot (services-reset, hooks.lisp)"
  (setq *sg-tc-virt-en* 0 *sg-tc-virt-temp* 35000)
  nil)
;;; ---- shared misc constants & helpers ----------------------------------------------------------



(defconstant rc-nifm-no-internet #x2586E)

(defconstant nfc-finalized 6)

(defun misc-zero-buf (addr size)
  "zero guest buffer [ADDR, ADDR + SIZE) when ADDR is non-zero"
  (declare (type (unsigned-byte 64) addr size))
  (when (/= addr 0) (dotimes (i size) (ww8 (+ addr i) 0)))
  nil)

(defun misc-zero-raw (off n)
  "write N zero bytes at raw reply offset OFF"
  (declare (type (unsigned-byte 32) off n))
  (dotimes (i n) (out-put (+ off i) 1 0))
  nil)

;; an object of IFACE out into VAR -> the result
(defmacro misc-give (var iface)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) (aref *obj-name* self))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max)
           rc-out-of-handles
           (progn (setf (aref *obj-data* ,o) 0) (setq ,var (+ ,o 1)) rc-ok)))))

;; a new event for one handle into VAR -> the result
(defmacro misc-event (var &optional (signaled 0))
  `(progn (setq ,var (event-give ,signaled)) (if (= ,var 0) rc-out-of-handles rc-ok)))

;; a read-only shared memory of SIZE bytes lazily allocated into SLOT, its handle into VAR -> the result
(defmacro misc-shm (var slot size)
  `(progn
     (when (= ,slot shm-max)
       (setq ,slot (shm-new ,size 1)))
     (setq ,var (if (= ,slot shm-max) 0 (shm-new-handle ,slot)))
     (if (= ,var 0) rc-out-of-handles rc-ok)))
