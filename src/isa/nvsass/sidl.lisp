;;;; sidl.lisp - Unified NVIDIA SASS (DocumentSASS) SIDL instruction encoding tables (SM75..SM121f).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loads generated encoding descriptors from gen/sidl-sm*.lisp (one class table per base SM
;;;; family) and provides O(1) class/mnemonic lookup, longest-prefix mask decoding over 128-bit
;;;; (lo, hi) instruction words, and multi-range operand field extraction.

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defstruct (nvsass-sidl-entry (:conc-name sidl-))
    (arch nil :type symbol)
    (class-name "" :type string)
    (mnemonic "" :type string)
    (opcode 0)
    (mask-lo 0)
    (mask-hi 0)
    (val-lo 0)
    (val-hi 0)
    (fields nil))

  (defstruct (nvsass-sidl-table (:conc-name sidlt-))
    (entries nil)
    (by-class (make-hash-table :test #'equal))
    (by-mnemonic (make-hash-table :test #'equal)))

  (defvar *nvsass-sidl-tables* (make-hash-table :test #'eq)
    "Map from SM keyword (:sm75 .. :sm120) to nvsass-sidl-table.")

  (defun %sidl-ensure-table (arch)
    (or (gethash arch *nvsass-sidl-tables*)
        (setf (gethash arch *nvsass-sidl-tables*) (make-nvsass-sidl-table))))

  (defun register-nvsass-sidl (arch class-name mnemonic opcode mask-lo mask-hi val-lo val-hi fields)
    "Register or update a SIDL class entry under ARCH (idempotent on reload)."
    (let* ((tbl (%sidl-ensure-table arch))
           (entry (make-nvsass-sidl-entry
                   :arch arch
                   :class-name class-name
                   :mnemonic mnemonic
                   :opcode opcode
                   :mask-lo mask-lo
                   :mask-hi mask-hi
                   :val-lo val-lo
                   :val-hi val-hi
                   :fields fields))
           (existing (gethash class-name (sidlt-by-class tbl))))
      (setf (gethash class-name (sidlt-by-class tbl)) entry)
      (unless existing
        (push entry (sidlt-entries tbl))
        (push entry (gethash mnemonic (sidlt-by-mnemonic tbl))))
      entry))

  (defmacro defnvsass-sidl (arch class-name mnemonic opcode mask-lo mask-hi val-lo val-hi fields)
    `(register-nvsass-sidl ',arch ,class-name ,mnemonic ,opcode ,mask-lo ,mask-hi ,val-lo ,val-hi ',fields))

  (defun nvsass-sidl-arch (&optional (model (nvsass-model)))
    "Base DocumentSASS SIDL keyword (:sm75 .. :sm120) for MODEL, or NIL (e.g. sm53)."
    (let ((cm (model-prop model :cost-model)))
      (when (symbolp cm)
        (let ((name (symbol-name cm)))
          (when (and (>= (length name) 9)
                     (string= "NVSASS-SM" name :end2 9))
            (intern (subseq name 7) :keyword))))))

  (defun nvsass-sidl-entries (&optional (arch (nvsass-sidl-arch)))
    "Ordered list of SIDL class entries for ARCH."
    (let ((tbl (and arch (gethash arch *nvsass-sidl-tables*))))
      (and tbl (reverse (sidlt-entries tbl)))))

  (defun nvsass-sidl-count (&optional (arch (nvsass-sidl-arch)))
    "Number of SIDL instruction classes registered for ARCH."
    (let ((tbl (and arch (gethash arch *nvsass-sidl-tables*))))
      (if tbl (hash-table-count (sidlt-by-class tbl)) 0)))

  (defun nvsass-sidl-by-class (class-name &optional (arch (nvsass-sidl-arch)))
    "Look up a single SIDL class entry by exact CLASS-NAME string."
    (let ((tbl (and arch (gethash arch *nvsass-sidl-tables*))))
      (and tbl (gethash class-name (sidlt-by-class tbl)))))

  (defun nvsass-sidl-by-mnemonic (mnemonic &optional (arch (nvsass-sidl-arch)))
    "List of SIDL class entries for MNEMONIC (string or symbol)."
    (let* ((tbl (and arch (gethash arch *nvsass-sidl-tables*)))
           (key (string-upcase (if (symbolp mnemonic) (symbol-name mnemonic) mnemonic))))
      (and tbl (reverse (gethash key (sidlt-by-mnemonic tbl))))))

  (defun nvsass-sidl-match-p (entry lo hi)
    "Return T if 128-bit word (LO, HI) satisfies ENTRY's fixed opcode and constant bits."
    (and (= (logand lo (sidl-mask-lo entry)) (sidl-val-lo entry))
         (= (logand hi (sidl-mask-hi entry)) (sidl-val-hi entry))))

  (defun %sidl-specificity (entry)
    (+ (logcount (sidl-mask-lo entry))
       (logcount (sidl-mask-hi entry))))

  (defun nvsass-sidl-decode-all (lo hi &optional (arch (nvsass-sidl-arch)))
    "Return all SIDL entries in ARCH matching (LO, HI), sorted by mask specificity descending."
    (let ((matches nil))
      (dolist (e (nvsass-sidl-entries arch))
        (when (nvsass-sidl-match-p e lo hi)
          (push e matches)))
      (sort (nreverse matches) #'> :key #'%sidl-specificity)))

  (defun nvsass-sidl-decode (lo hi &optional (arch (nvsass-sidl-arch)))
    "Decode 128-bit instruction (LO, HI) to its most-specific SIDL class entry in ARCH."
    (first (nvsass-sidl-decode-all lo hi arch)))

  (defun %sidl-extract-range (hi-b lo-b lo hi)
    "Extract unsigned bit range [HI-B..LO-B] from 128-bit word (LO, HI)."
    (cond ((< hi-b 64) (ldb (byte (1+ (- hi-b lo-b)) lo-b) lo))
          ((>= lo-b 64) (ldb (byte (1+ (- hi-b lo-b)) (- lo-b 64)) hi))
          (t (let* ((lo-w (- 64 lo-b))
                    (hi-w (1+ (- hi-b 64))))
               (logior (ldb (byte lo-w lo-b) lo)
                       (ash (ldb (byte hi-w 0) hi) lo-w))))))

  (defun %sidl-extract-spec (spec lo hi)
    "Extract unsigned value across flat (hi1 lo1 hi2 lo2 ...) list from (LO, HI)."
    (let ((acc 0))
      (loop for tail on (if (every #'integerp spec) spec (remove-if-not #'integerp spec)) by #'cddr
            do (let* ((hi-b (first tail))
                      (lo-b (second tail))
                      (w (1+ (- hi-b lo-b))))
                 (setq acc (logior (ash acc w) (%sidl-extract-range hi-b lo-b lo hi)))))
      acc))

  (defun nvsass-sidl-field (entry field-name lo hi)
    "Extract FIELD-NAME (symbol or string) unsigned value from (LO, HI) using ENTRY, or NIL."
    (when entry
      (let* ((key (string-downcase (if (symbolp field-name) (symbol-name field-name) field-name)))
             (fspec (find-if (lambda (f) (string-equal key (symbol-name (car f))))
                             (sidl-fields entry))))
        (and fspec (%sidl-extract-spec (cdr fspec) lo hi)))))

  (defun nvsass-sidl-extract (entry lo hi)
    "Return an alist of ((FIELD . VALUE) ...) for all operand fields of ENTRY on (LO, HI)."
    (when entry
      (mapcar (lambda (f) (cons (car f) (%sidl-extract-spec (cdr f) lo hi)))
              (sidl-fields entry)))))
