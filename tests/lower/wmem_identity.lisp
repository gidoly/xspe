;;;; wmem_identity.lisp - verify host-wmem-is-identity, host-mem-is-identity, and wmem guard/fault offset calculation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(declaim (type u32 *wmi-faults*) (type u64 *wmi-last-ea*))
(defvar *wmi-faults* 0)
(defvar *wmi-last-ea* 0)

(define-entry wmem-fault "wmem_fault" (ea)
  (declare (type u64 ea))
  (setq *wmi-faults* (+ *wmi-faults* 1)
        *wmi-last-ea* ea)
  (cond
    ((and (>= ea #x100010000) (< ea #x100020000))
     (host-wmem-guard #x100010000 #x10000 0)
     (wmem-write 32 #x100010000 #x11223344)
     1)
    (t 0)))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (let ((w-id (host-wmem-is-identity))
        (m-id (host-mem-is-identity)))
    (declare (type u8 w-id m-id))
    (wmem-write 32 #x100010000 #x55667788)
    (let ((g (host-wmem-guard #x100010000 #x10000 1)))
      (declare (type s32 g))
      (let ((v (wmem-read 32 #x100010000)))
        (declare (type u32 v))
        (host-write-string "id ") (host-write-udec w-id)
        (host-write-string " ") (host-write-udec m-id) (host-newline)
        (host-write-string "guard ") (host-write-dec g)
        (host-write-string " ") (host-write-hex v 8)
        (host-write-string " ") (host-write-udec *wmi-faults*)
        (host-write-string " ") (host-write-hex *wmi-last-ea* 16) (host-newline)))))
