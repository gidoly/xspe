;;;; eu.lisp - the EU's encoding on the model: its fields, its opcodes, fields written and read back.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 1. The encoding's fields of each kind, with their ranges.
;;;; 2. Every opcode the encoding has, its number, its format and sources; each number names one opcode
;;;;    (i915-op-of-hw), and the opcodes the encoding has none of.
;;;; 3. Every field of every kind written with all its bits set, with a pattern, and read back (a field
;;;;    whose ranges share a bit, as Mesa's Xe3P table has one, named and not written)
;;;;    (i915-eu-put, i915-eu-get), the ranges' order (the first the most significant) seen on the
;;;;    fields of more than one range; the run-time macros on an add.

(in-package :isa.i915)

(format t "model ~(~A~): the ~A encoding~%" (i915-model) (i915-encoding))

;;; 1. the fields

(dolist (k '(:fields :sub-fields :compact-fields))
  (let ((fs (getf (rest (i915-encoding-spec (i915-encoding))) k)))
    (format t "~%~(~A~) (~D):~%" k (length fs))
    (dolist (f fs)
      (format t "  ~A~{ ~{~D..~D~}~}~%" (first f) (mapcar (lambda (r) (list (first r) (second r))) (rest f))))))

;;; 2. the opcodes

(let ((here nil) (none nil))
  (dolist (o (reverse *i915-ops*))
    (if (assoc (i915-encoding) (getf (rest o) :hw) :test #'string=)
        (push o here)
        (push (first o) none)))
  (format t "~%opcodes (~D):~%" (length here))
  (dolist (o (reverse here))
    (let ((n (i915-op-hw (first o))))
      (format t "  ~3D ~A, ~A, ~D source~:[s~;~]~@[ ~(~A~)~]~:[, its number names ~A~;~]~%" n (first o)
              (getf (rest o) :format) (getf (rest o) :srcs) (= (getf (rest o) :srcs) 1) (getf (rest o) :props)
              (string= (i915-op-of-hw n) (first o)) (i915-op-of-hw n))))
  (format t "none in ~A:~{ ~A~}~%" (i915-encoding) (reverse none))
  ;; core:definsn decoder sanity across all active model opcodes (golden-preserving)
  (unless (= (length (core:isa-insn-list 'i915-eu)) (length here))
    (error "i915-eu definsn count mismatch"))
  (dolist (o here)
    (unless (>= (i915-eu-decode (i915-op-hw (first o))) 0)
      (error "i915-eu-decode failed for opcode ~A" (first o))))
  (unless (= (i915-eu-decode #x7F) -1)
    (error "i915-eu-decode should reject unused opcode 0x7F")))

;;; 3. fields written and read back

(defun shares-bits-p (ranges)
  "whether two of RANGES hold a bit in common (gen/eu.lisp lists Mesa's fields that do)"
  (loop for (a . more) on ranges
        thereis (some (lambda (b) (and (<= (second a) (first b)) (<= (second b) (first a)))) more)))

(let ((n 0) (bad 0))
  (dolist (k '(:fields :sub-fields :compact-fields))
    (dolist (f (getf (rest (i915-encoding-spec (i915-encoding))) k))
      (if (shares-bits-p (rest f))
          (format t "~A ~A: its ranges share bits in Mesa's table, not written and read back~%" k (first f))
      (let ((w (i915-eu-width (rest f))))
        (dolist (v (list (1- (ash 1 w)) (ldb (byte w 0) #x5A3C96E1F00F1234) 1))
          (destructuring-bind (lo hi) (i915-eu-put (list (list (first f) v)) k)
            (incf n)
            (unless (= (i915-eu-get (first f) lo hi k) v)
              (incf bad)
              (format t "~A ~A: ~X read back as ~X~%" k (first f) v (i915-eu-get (first f) lo hi k)))))))))
  (format t "~%~D fields written and read back, ~D wrong~%" n bad))

;; a field of several ranges: its value's high bits in the first range
(let ((f (find-if (lambda (f) (cddr f)) (getf (rest (i915-encoding-spec (i915-encoding))) :fields))))
  (when f
    (destructuring-bind (lo hi) (i915-eu-put (list (list (first f) 1)) :fields)
      (format t "~A = 1: lo ~16,'0X hi ~16,'0X (bit ~D, the last range's lowest)~%" (first f) lo hi
              (second (first (last (rest f))))))))

(defmacro if-eu-field (name &body body)
  "BODY when the encoding has the field NAME, else a line saying it has not"
  (if (assoc name (getf (rest (i915-encoding-spec (i915-encoding))) :fields) :test #'string=)
      `(progn ,@body)
      `(format t "no ~A in the ~A encoding~%" ,name ,(i915-encoding))))

(if-eu-field "DEBUG_CONTROL"
  (format t "add, DEBUG_CONTROL 1: lo ~16,'0X hi ~16,'0X; its opcode read back ~D (~A)~%"
          (i915-eu-word :lo "add" ("DEBUG_CONTROL" 1)) (i915-eu-word :hi "add" ("DEBUG_CONTROL" 1))
          (i915-eu-opcode (i915-eu-word :lo "add" ("DEBUG_CONTROL" 1)))
          (i915-op-of-hw (i915-eu-opcode (i915-eu-word :lo "add" ("DEBUG_CONTROL" 1))))))
