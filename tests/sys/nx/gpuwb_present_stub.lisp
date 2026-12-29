;;;; gpuwb_present_stub.lisp - minimal present:* cache/WPG stubs for standalone gpuwb.lisp tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defconstant +present-wpg-dirty-runs-cap+ 64)
(defmacro +present-wseen-intrajob+ () #x8000000000000000)
(defmacro present-wseen-intrajob-p (tok)
  `(/= (logand ,tok (+present-wseen-intrajob+)) 0))

(defun present-wpg-tracked-p ()
  "Standalone test stub: WPG tracking inactive."
  0)

(defun present-wpg-mark-all ()
  "Standalone test stub: no-op."
  nil)

(defun present-wpg-set-hw (on)
  "Standalone test stub: no-op."
  (declare (type (unsigned-byte 32) on) (ignore on))
  nil)

(defun present-stage-invalidate ()
  "Standalone test stub: no-op."
  nil)

(defun present-stage-invalidate-range (address bytes)
  "Standalone test stub: no-op."
  (declare (type (unsigned-byte 64) address bytes) (ignore address bytes))
  nil)

(defun present-cbuf-invalidate ()
  "Standalone test stub: no-op."
  nil)

(defun present-cbuf-invalidate-range (address bytes)
  "Standalone test stub: no-op."
  (declare (type (unsigned-byte 64) address bytes) (ignore address bytes))
  nil)
