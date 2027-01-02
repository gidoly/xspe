;;;; args.lisp - what the ACPI tools share: their command line's arguments, files and memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :lib.acpi)

(declaim (type u32 *arg-buf* *arg-len*))
(defparameter *arg-buf* 0 "the argument ARG-GET copied last")
(defparameter *arg-len* 0)

(defun arg-get (i)
  "command-line argument I (0 the first after the program's name) copied to *ARG-BUF* -> T, or NIL past the last"
  (declare (type u32 i))
  (when (= *arg-buf* 0) (setq *arg-buf* (stage-alloc 4096)))
  (let ((n (host-arg i *arg-buf* 4000)))
    (declare (type s32 n))
    (unless (< n 0) (setq *arg-len* n) t)))

(defmacro arg= (s) `(tok= *arg-buf* *arg-len* ,s))

(defun tool-memory ()
  "the AML pool and an empty list of tables"
  (let ((pool (stage-alloc #x1000000)))
    (declare (type u32 pool))
    (aml-reset pool #x1000000)
    (setq *in-count* 0 *in-mapped* 0)
    nil))

(defun arg-load (i)
  "the file argument I names, its tables listed -> 0, or -1 (said)"
  (declare (type u32 i))
  (arg-get i)
  (let ((ea (acpi-load-file *arg-buf* *arg-len*)))
    (declare (type u32 ea))
    (if (= ea 0) -1 (acpi-input-load ea *file-size*))))

(defun arg-load-set (i)
  "arguments I and I+1, a set's etc/acpi/tables and etc/acpi/rsdp -> 0, or -1 (said)"
  (declare (type u32 i))
  (let ((tables 0) (tlen 0) (rsdp 0))
    (declare (type u32 tables tlen rsdp))
    (when (arg-get i) (setq tables (acpi-load-file *arg-buf* *arg-len*) tlen *file-size*))
    (when (and (/= tables 0) (arg-get (+ i 1))) (setq rsdp (acpi-load-file *arg-buf* *arg-len*)))
    (cond ((or (= tables 0) (= rsdp 0)) -1)
          ((not (rsdp-p rsdp)) (host-write-string "acpi: the second file is no RSDP") (host-newline) -1)
          (t (acpi-input-set tables tlen rsdp) 0))))

(defun arg-u32 ()
  "*ARG-BUF* as a number (decimal, or hex after 0x) -> it, or #x100000000 when it is none"
  (let ((v 0) (k 0) (base 10) (bad 0))
    (declare (type u64 v) (type u32 k base) (type u8 bad))
    (when (and (> *arg-len* 2) (= (mem-read 8 *arg-buf*) 48) (= (logior (mem-read 8 (+ *arg-buf* 1)) 32) 120))
      (setq base 16 k 2))
    (when (>= k *arg-len*) (setq bad 1))
    (loop while (< k *arg-len*) do
      (let ((d (hex-digit (mem-read 8 (+ *arg-buf* k)))))
        (declare (type u32 d))
        (if (or (>= d base) (> v #xFFFFFFFF)) (setq bad 1) (setq v (+ (* v base) d))))
      (setq k (+ k 1)))
    (if (or (= bad 1) (> v #xFFFFFFFF)) #x100000000 v)))

(defun arg-acpi-option (i)
  "argument I, when it is an ACPI option (option.lisp), taken with its value -> the arguments it used (2), or 0;
   -1 when its value is wrong (said)"
  (declare (type u32 i))
  (arg-get i)
  (let ((which (cond ((arg= "--acpi-oem-id") 1) ((arg= "--acpi-oem-table-id") 2) ((arg= "--acpi-creator-id") 3)
                     ((arg= "--acpi-tables") 4) ((arg= "--acpi-merge") 5) ((arg= "--acpi-oem-revision") 6)
                     ((arg= "--acpi-creator-revision") 7) (t 0))))
    (declare (type u32 which))
    (cond ((= which 0) 0)
          ((not (arg-get (+ i 1))) (host-write-string "acpi: an option's value is missing") (host-newline) -1)
          ((>= which 6)
           (let ((v (arg-u32)))
             (declare (type u64 v))
             (if (= v #x100000000)
                 (progn (host-write-string "acpi: a revision is a number up to 0xFFFFFFFF") (host-newline) -1)
                 (progn (if (= which 6) (setq *opt-acpi-oem-revision* v) (setq *opt-acpi-creator-revision* v)) 2))))
          (t (case which
               (1 (setq *opt-acpi-oem-id* (+ i 1)))
               (2 (setq *opt-acpi-oem-table-id* (+ i 1)))
               (3 (setq *opt-acpi-creator-id* (+ i 1)))
               (4 (setq *opt-acpi-tables* (+ i 1)))
               (t (setq *opt-acpi-merge* (+ i 1))))
             2))))
