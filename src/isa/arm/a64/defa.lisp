;;;; defa.lisp - A64 encodings (generated, gen/enc.lisp) and DEFA64, an instruction's semantics on its encoding.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tools/sailscaf --a64 writes gen/enc.lisp from the decode clauses of
;;;; ScarletNX's a64.sail, one line per encoding:
;;;;
;;;;   (defa64enc add-addsub-imm-64 "100100010 sh:1 imm12:12 rn:5 rd:5" :sail "decode_add_...")
;;;;
;;;; The clause's fixed bits, and the fields it slices, by the Sail's names
;;;; (the Arm ARM's) in lower case. A free sf gives two encodings, -32 and
;;;; -64. DEFA64 takes the encoding from the table; DEFA64W writes both
;;;; widths of one body, W the width in it.

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *a64-encodings* nil "((name encoding sail) ...), the last defined first")

  (defun a64-encoding (name)
    (or (second (assoc name *a64-encodings*))
        (error "no A64 encoding ~S in src/isa/a64/gen" name)))

  (defun a64-encodings () (reverse *a64-encodings*))

  ;; NAME's encoding with the bits or named fields FIXES ((bit-or-field value) ...)
  ;; fixed: a bit the clause leaves free ('.' or '-'), a one-bit field (sz:1), or
  ;; a named field ((op1 3)). Every entry in FIXES must match exactly one token.
  ;; The generated encodings leave a field the decode clause fixes in part
  ;; unnamed (size<0> of a load at 30, opc<0> of a signed one at 22, opc<1>
  ;; of a pair at 31); each value of it is an instruction of its own, so
  ;; that a body has one width (docs/a64-from-sail.md, "Mapping")
  (defun a64-encoding-with (name fixes)
    (let ((pos 32) (out nil) (used nil))
      (dolist (tok (let ((enc (a64-encoding name)) (toks nil) (start 0))
                     (loop for i from 0 to (length enc)
                           do (when (or (= i (length enc)) (char= (char enc i) #\Space))
                                (when (> i start) (push (subseq enc start i) toks))
                                (setq start (+ i 1))))
                     (nreverse toks)))
        (let ((colon (position #\: tok)))
          (if colon
              (let* ((fname (subseq tok 0 colon))
                     (width (parse-integer tok :start (+ colon 1) :end (position #\! tok)))
                     (fix (assoc (- pos 1) fixes))
                     (ffix (find-if (lambda (f) (and (symbolp (car f)) (string-equal (symbol-name (car f)) fname)))
                                    fixes)))
                (when (and fix (/= width 1))
                  (error "a64-encoding-with: bit ~D of ~S is in the field ~A" (car fix) name tok))
                (when (and fix ffix)
                  (error "a64-encoding-with: ~S fixes field ~A by both bit ~D and name ~S"
                         name tok (car fix) (car ffix)))
                (cond (ffix
                       (let ((val (second ffix))
                             (bits (make-string width :initial-element #\0)))
                         (unless (and (integerp val) (<= 0 val) (< val (ash 1 width)))
                           (error "a64-encoding-with: value ~S out of range for ~A of ~S" val tok name))
                         (dotimes (i width)
                           (when (logbitp (- width 1 i) val)
                             (setf (char bits i) #\1)))
                         (push ffix used)
                         (push bits out)))
                      ((and fix (= width 1))
                       (push fix used)
                       (push (format nil "~D" (second fix)) out))
                      (t (push tok out)))
                (setq pos (- pos width)))
              (let ((chars (copy-seq tok)))
                (dotimes (i (length chars))
                  (let ((fix (assoc (- pos 1 i) fixes)))
                    (when fix
                      (unless (member (char chars i) '(#\. #\-))
                        (error "a64-encoding-with: bit ~D of ~S is fixed already" (car fix) name))
                      (push fix used)
                      (setf (char chars i) (if (= (second fix) 1) #\1 #\0)))))
                (push chars out)
                (setq pos (- pos (length chars)))))))
      (unless (= pos 0) (error "a64-encoding-with: ~S is not 32 bits" name))
      (dolist (f fixes)
        (unless (member f used)
          (error "a64-encoding-with: unmatched fix ~S for ~S" f name)))
      (format nil "~{~A~^ ~}" (nreverse out)))))

(defmacro defa64enc (name encoding &key sail)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *a64-encodings* (cons (list ',name ,encoding ,sail)
                                 (remove ',name *a64-encodings* :key #'first)))
     ',name))

;; a body as DEFINSN takes it. In the a57 model a raise leaves the body at
;; once (state.lisp's DEFEXCEPTIONS :exit), so the body is in the block
;; A64-SEM; in el0 it is the body as written (the code of before the models)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a64-body (options-and-body)
    (let ((opts (loop for f in options-and-body while (and (consp f) (keywordp (car f))) collect f))
          (body (loop for tail on options-and-body
                      unless (and (consp (car tail)) (keywordp (caar tail))) return tail)))
      (if (a64-has :el3)
          `(,@opts (block a64-sem ,@body 0))
          options-and-body))))

(defmacro defa64 (name &rest options-and-body)
  `(definsn a64 ,name ,(a64-encoding name) ,@(a64-body options-and-body)))

;; (defa64x name base ((bit-or-field value) ...) body...): NAME on BASE's encoding
;; with those bits or named fields fixed (A64-ENCODING-WITH)
(defmacro defa64x (name base fixes &rest options-and-body)
  `(definsn a64 ,name ,(a64-encoding-with base fixes) ,@(a64-body options-and-body)))

;; (defa64w base (w) body...): base-32 and base-64, W replaced by 32 and 64
(defmacro defa64w (base (w) &rest body)
  (flet ((one (width)
           (let ((name (intern (format nil "~A-~D" (symbol-name base) width) (symbol-package base))))
             `(defa64 ,name (:doc ,(string-downcase (symbol-name name))) ,@(subst width w body)))))
    `(progn ,(one 32) ,(one 64))))
