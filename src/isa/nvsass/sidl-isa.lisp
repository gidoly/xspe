;;;; sidl-isa.lisp - Unified 128-bit NVIDIA SASS (DocumentSASS) SIDL definsn, encode & disasm bridge.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bridges DocumentSASS SIDL instruction tables (sidl.lisp, gen/sidl-sm*.lisp) into a unified
;;;; 128-bit core DEFISA (NVSASS-SIDL) parameterized over all 128-bit models (sm75..sm121f; sm53
;;;; is 64-bit and skipped cleanly), with scheduling control-word helpers (bits 105..125),
;;;; generic NVSASS-ENCODE, and generic NVSASS-DISASSEMBLE.

(in-package :isa.nvsass)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defconstant +nvsass-ctrl-mask+ (ash #x1FFFFF 105))
  (defconstant +nvsass-ctrl-clear-mask+ (logxor (1- (ash 1 128)) +nvsass-ctrl-mask+))

  (defun nvsass-ctrl-pack (&optional (stall 0) (yield 0) (wr-bar 7) (rd-bar 7) (wait-mask 0) (reuse 0))
    "Pack 128-bit SASS scheduling control fields into bits 105..125."
    (declare (type (unsigned-byte 4) stall reuse)
             (type (unsigned-byte 1) yield)
             (type (unsigned-byte 3) wr-bar rd-bar)
             (type (unsigned-byte 6) wait-mask))
    (logior (ash stall 105)
            (ash yield 109)
            (ash wr-bar 110)
            (ash rd-bar 113)
            (ash wait-mask 116)
            (ash reuse 122)))

  (defun nvsass-set-ctrl (word &key (stall 0) (yield 0) (wr-bar 7) (rd-bar 7) (wait-mask 0) (reuse 0))
    "Return 128-bit WORD with scheduling control bits 105..125 set."
    (declare (type (unsigned-byte 128) word)
             (type (unsigned-byte 4) stall reuse)
             (type (unsigned-byte 1) yield)
             (type (unsigned-byte 3) wr-bar rd-bar)
             (type (unsigned-byte 6) wait-mask))
    (logior (logand word +nvsass-ctrl-clear-mask+)
            (nvsass-ctrl-pack stall yield wr-bar rd-bar wait-mask reuse)))

  (defun nvsass-ctrl-unpack (word)
    "Unpack scheduling control bits 105..125 of 128-bit WORD into a plist."
    (declare (type (unsigned-byte 128) word))
    (list :stall (bit-field word 105 4)
          :yield (bit-at word 109)
          :wr-bar (bit-field word 110 3)
          :rd-bar (bit-field word 113 3)
          :wait-mask (bit-field word 116 6)
          :reuse (bit-field word 122 4)))

  (defun %sidl-spec-pairs (spec)
    "Extract clean (hi . lo) integer pairs from a SIDL field SPEC."
    (loop for tail on (if (every #'integerp spec) spec (remove-if-not #'integerp spec)) by #'cddr
          collect (cons (first tail) (second tail))))

  (defun %sidl-field-spans (entry)
    "Collect field sub-ranges of ENTRY as ((hi lo token) ...) sorted MSB-first by hi."
    (let ((spans nil))
      (dolist (field (sidl-fields entry))
        (let* ((fname (car field))
               (pairs (%sidl-spec-pairs (cdr field)))
               (multi (not (null (cdr pairs)))))
          (loop for p in pairs
                for idx from 0
                for hi = (car p)
                for lo = (cdr p)
                for w = (1+ (- hi lo))
                for tok = (if multi
                              (format nil "~(~A~)-p~D:~D" fname idx w)
                              (format nil "~(~A~):~D" fname w))
                do (push (list hi lo tok) spans))))
      (sort spans #'> :key #'first)))

  (defun nvsass-sidl-bitstring (entry)
    "Format a 128-bit MSB-first CORE:PARSE-ENCODING bitstring from SIDL ENTRY."
    (let ((mask (logior (sidl-mask-lo entry) (ash (sidl-mask-hi entry) 64)))
          (val (logior (sidl-val-lo entry) (ash (sidl-val-hi entry) 64)))
          (spans (%sidl-field-spans entry))
          (bit 127))
      (with-output-to-string (s)
        (loop while (>= bit 0) do
          (if (and spans (= bit (first (car spans))))
              (let ((sp (pop spans)))
                (write-char #\Space s)
                (write-string (third sp) s)
                (write-char #\Space s)
                (setq bit (1- (second sp))))
              (progn
                (write-char (if (logbitp bit mask) (if (logbitp bit val) #\1 #\0) #\.) s)
                (decf bit)))))))

  (defun nvsass-sidl-insn-symbol (class-name &optional (arch (nvsass-sidl-arch)))
    "Return the interned ISA instruction symbol ARCH/CLASS-NAME in :ISA.NVSASS."
    (intern (format nil "~A/~A"
                    (string-upcase (symbol-name (or arch :sidl)))
                    (string-upcase class-name))
            :isa.nvsass))

  (defisa nvsass-sidl :width 128 :endian :little
    :doc "Unified 128-bit NVIDIA SASS (SM75..SM121f) DocumentSASS SIDL encodings")

  (defun define-nvsass-sidl-isa (&optional (arch (nvsass-sidl-arch)) (isa 'nvsass-sidl))
    "Register all DocumentSASS SIDL encodings of ARCH into CORE DEFISA ISA; return registered count."
    (when (null arch)
      (return-from define-nvsass-sidl-isa 0))
    (unless (gethash isa core::*isas*)
      (setf (gethash isa core::*isas*)
            (core::make-isa-info :name isa :width 128 :endian :little
                                 :doc (format nil "Unified 128-bit NVIDIA SASS SIDL encodings (~A)" arch))))
    (let ((count 0))
      (dolist (e (nvsass-sidl-entries arch) count)
        (let ((sym (nvsass-sidl-insn-symbol (sidl-class-name e) arch)))
          (register-insn isa sym (nvsass-sidl-bitstring e) (list (sidl-mnemonic e)) (sidl-class-name e))
          (incf count)))))

  (defun %resolve-sidl-entry (class-or-mnemonic arch)
    "Resolve a SIDL entry struct, class name, or mnemonic in ARCH."
    (cond ((nvsass-sidl-entry-p class-or-mnemonic) class-or-mnemonic)
          ((null arch) (error "nvsass-encode: no SIDL arch active"))
          (t (let* ((raw (if (symbolp class-or-mnemonic) (symbol-name class-or-mnemonic) class-or-mnemonic))
                    (by-class (or (nvsass-sidl-by-class raw arch)
                                  (nvsass-sidl-by-class (string-downcase raw) arch))))
               (or by-class
                   (first (nvsass-sidl-by-mnemonic raw arch))
                   (error "nvsass-encode: unknown SIDL class or mnemonic ~S in ~S" class-or-mnemonic arch))))))

  (defun %normalize-sidl-fields (fields)
    "Accept either an alist ((rd . 1) ...) or plist (:rd 1 ...) -> alist."
    (cond ((null fields) nil)
          ((and (consp fields) (symbolp (car fields)))
           (loop for tail on fields by #'cddr collect (cons (first tail) (second tail))))
          (t fields)))

  (defun %pack-sidl-spec (spec val)
    "Pack unsigned VAL into SPEC ((hi1 lo1 hi2 lo2 ...), MSB-first): inverse of %SIDL-EXTRACT-SPEC."
    (let ((pairs (%sidl-spec-pairs spec))
          (acc 0) (mask 0) (consumed 0))
      (dolist (p (nreverse pairs) (values acc mask))
        (let* ((hi (car p)) (lo (cdr p)) (w (1+ (- hi lo))))
          (setq acc (logior acc (ash (ldb (byte w consumed) val) lo))
                mask (logior mask (ash (1- (ash 1 w)) lo)))
          (incf consumed w)))))

  (defun nvsass-encode (class-or-mnemonic &optional fields &key (arch (nvsass-sidl-arch)) ctrl)
    "Encode SIDL CLASS-OR-MNEMONIC with FIELDS (alist or plist) and optional CTRL word/plist.
     Returns (values word128 lo64 hi64)."
    (let* ((entry (%resolve-sidl-entry class-or-mnemonic arch))
           (word (logior (sidl-val-lo entry) (ash (sidl-val-hi entry) 64)))
           (all128 (1- (ash 1 128))))
      (dolist (pair (%normalize-sidl-fields fields))
        (let* ((key (string-downcase (symbol-name (car pair))))
               (fspec (find-if (lambda (f) (string-equal key (symbol-name (car f))))
                               (sidl-fields entry))))
          (unless fspec
            (error "nvsass-encode: ~A (~A) has no field ~S"
                   (sidl-class-name entry) (sidl-mnemonic entry) (car pair)))
          (multiple-value-bind (fval fmask) (%pack-sidl-spec (cdr fspec) (cdr pair))
            (setq word (logior (logand word (logxor all128 fmask)) fval)))))
      (when ctrl
        (setq word (cond ((integerp ctrl)
                          (logior (logand word +nvsass-ctrl-clear-mask+)
                                  (logand ctrl +nvsass-ctrl-mask+)))
                         ((consp ctrl)
                          (apply #'nvsass-set-ctrl word ctrl))
                         (t (error "nvsass-encode: invalid ctrl ~S" ctrl)))))
      (values word (ldb (byte 64 0) word) (ldb (byte 64 64) word))))

  (defun nvsass-disassemble (lo hi &key (arch (nvsass-sidl-arch)))
    "Decode and format 128-bit instruction (LO, HI) in ARCH.
     Returns (values text entry fields-alist ctrl-plist)."
    (let ((entry (nvsass-sidl-decode lo hi arch)))
      (unless entry
        (return-from nvsass-disassemble
          (values (format nil ".word #x~16,'0X~16,'0X" hi lo) nil nil nil)))
      (let* ((fields (nvsass-sidl-extract entry lo hi))
             (word (logior lo (ash hi 64)))
             (ctrl (nvsass-ctrl-unpack word))
             (pg (cdr (assoc 'pg fields)))
             (pg-not (cdr (assoc 'pg-not fields)))
             (text (with-output-to-string (s)
                     (when (and pg (< pg 7))
                       (format s "@~:[~;!~]P~D " (and pg-not (= pg-not 1)) pg))
                     (write-string (sidl-mnemonic entry) s)
                     (dolist (f fields)
                       (unless (or (member (car f) '(pg pg-not)) (= (cdr f) 0))
                         (format s " ~(~A~)=~D" (car f) (cdr f)))))))
        (values text entry fields ctrl))))

  (when (nvsass-sidl-arch)
    (define-nvsass-sidl-isa)))
