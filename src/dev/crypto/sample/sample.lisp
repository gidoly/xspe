;;;; sample.lisp - instructional crypto device: keyslot MMIO + lib:aes over guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a security/crypto accelerator under src/dev/crypto/:
;;;;   - Derive from DEV (:include dev) for keyslot/control/status MMIO registers.
;;;;   - Reuse shared cryptographic primitives from src/core/crypto/ (package :lib: AES-*, SHA256-*) instead of
;;;;     duplicating cipher logic or calling host crypto libraries.

(in-package :dev.crypto.sample)

(defconstant +reg-cmd+ #x00)       ; write 1: AES-128-ECB encrypt 16-byte block at SRC_EA
(defconstant +reg-status+ #x04)    ; bit 0: done (W1C)
(defconstant +reg-key-ea+ #x08)    ; flat guest address of 16-byte key
(defconstant +reg-src-ea+ #x0C)    ; flat guest address of 16-byte block
(defconstant +rf-bad-cmd+ 0)

(defstruct (sample-crypto (:include dev) (:conc-name scr-))
  (ops 0 :type u64))

(defun sample-crypto-reset (c)
  (declare (type sample-crypto c))
  (dev-reset c)
  (setf (scr-ops c) 0)
  nil)

(defun sample-crypto-read (c off)
  (declare (type sample-crypto c) (type u32 off))
  (dev-read c off))

(defun sample-crypto-write (c off v mask)
  (declare (type sample-crypto c) (type u32 off v mask))
  (case (logand off #xFFC)
    (#.+reg-cmd+
     (dev-store c +reg-cmd+ v mask)
     (cond ((= (logand v mask) 1)
            (aes-set-key (dev-reg c +reg-key-ea+) 128)
            (aes-ecb-encrypt (dev-reg c +reg-src-ea+) 16)
            (setf (scr-ops c) (+ (scr-ops c) 1))
            (dev-set-bits c +reg-status+ 1)
            (setf (dev-irq c) 1))
           ((/= (logand v mask) 0)
            (dev-refuse c +rf-bad-cmd+ "sample-crypto: unsupported command ~X" v))))
    (#.+reg-status+
     (dev-w1c c +reg-status+ v mask)
     (when (= (logand (dev-reg c +reg-status+) 1) 0)
       (setf (dev-irq c) 0)))
    (otherwise
     (dev-store c off v mask)))
  nil)
