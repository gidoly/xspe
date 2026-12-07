;;;; nvnhelp.lisp - shared test harness for the NVN HLE layer tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.nvn)

(host-wmem-reserve 39)

(defconstant +t-guest+ #x1000000000)
(defconstant +t-pool-mem+ #x1000100000)
(defconstant +t-ctl-mem+ #x1000200000)
(defconstant +t-obj-base+ #x1000010000)

(defvar *t-calls* nil)

(defun t-reset ()
  (maxwell-reset)
  (nvn-reset)
  (setq *t-calls* nil)
  nil)

(defun t-check (what got want)
  (format t "~A ~A: ~A~@[ (want ~A)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))

(defun t-find-method (sub method)
  "find last recorded (sub class method value) with matching SUB and METHOD"
  (let ((found nil))
    (dolist (c *t-calls* found)
      (when (and (= (first c) sub) (= (third c) method))
        (setq found c)))))

(defun t-count-method (sub method)
  (let ((n 0))
    (dolist (c *t-calls* n)
      (when (and (= (first c) sub) (= (third c) method))
        (setq n (+ n 1))))))

(defun t-setup-basic ()
  "initialize a device (+0), memory pool (+0x100), queue (+0x200) and command buffer (+0x400)"
  (let ((devb (+ +t-obj-base+ #x000))
        (dev (+ +t-obj-base+ #x040))
        (mpb (+ +t-obj-base+ #x080))
        (mp (+ +t-obj-base+ #x100))
        (qb (+ +t-obj-base+ #x180))
        (q (+ +t-obj-base+ #x200))
        (cb (+ +t-obj-base+ #x400)))
    (nvn-device-builder-set-defaults devb)
    (nvn-device-initialize dev devb)
    (nvn-memory-pool-builder-set-defaults mpb)
    (nvn-memory-pool-builder-set-device mpb dev)
    (nvn-memory-pool-builder-set-storage mpb +t-pool-mem+ #x40000)
    (nvn-memory-pool-initialize mp mpb)
    (nvn-queue-builder-set-defaults qb)
    (nvn-queue-builder-set-device qb dev)
    (nvn-queue-initialize q qb)
    (nvn-cmd-initialize cb dev)
    (nvn-cmd-add-command-memory cb mp 0 #x10000)
    (nvn-cmd-add-control-memory cb +t-ctl-mem+ #x4000)
    (list dev mp q cb)))
