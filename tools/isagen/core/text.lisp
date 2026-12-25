;;;; text.lisp - the shared parts of isagen: settings, files, lines, tokens and C's integers
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; isagen runs as `ctil --eval` (docs/ctil.md), with its inputs named by --set NAME=VALUE. ECL loads the same
;;;; files as the oracle, its settings in *SETTINGS* (an alist that its command line binds first): both must
;;;; write the same bytes.

(in-package :isagen)

(defvar *settings* nil "the settings when ECL runs isagen: ((\"NAME\" . \"VALUE\") ...)")

(defun setting (name)
  "the value of the setting NAME, a string, or NIL"
  #+ctil (cl::%setting name)
  #-ctil (cdr (assoc name *settings* :test #'string=)))

(defun die (fmt &rest args)
  "stop the run with a message: the generator refuses its input"
  (error "isagen: ~?" fmt args))

(defun need-setting (name)
  (or (setting name) (die "the setting ~A is not given (--set ~A=...)" name name)))

(defun file-string (path)
  "the whole file at PATH, one character for each byte"
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let* ((n (file-length s))
           (bytes (make-array n :element-type '(unsigned-byte 8)))
           (out (make-string n)))
      (read-sequence bytes s)
      (dotimes (i n out)
        (setf (char out i) (code-char (aref bytes i)))))))

(defun split (string delims &key (keep-empty nil))
  "STRING's pieces between the characters of DELIMS (a string). Without KEEP-EMPTY a run of delimiters is one,
   as strtok sees it"
  (let ((out nil) (start 0) (n (length string)))
    (dotimes (i n)
      (when (find (char string i) delims)
        (when (or keep-empty (> i start))
          (push (subseq string start i) out))
        (setq start (1+ i))))
    (when (or (< start n) (and keep-empty (<= start n)))
      (push (subseq string start n) out))
    (nreverse out)))

(defun file-lines (path)
  "the lines of the file at PATH that are not empty, in order"
  (split (file-string path) (concatenate 'string (string #\Newline) (string #\Return))))

(defun trim (string &optional (chars '(#\Space #\Tab #\Return)))
  (string-trim chars string))

(defun prefixp (prefix string)
  (and (<= (length prefix) (length string)) (string= prefix string :end2 (length prefix))))

(defun c-integer (s &optional (what "a value"))
  "S as C's strtol in base 0 reads it, all of it: an optional sign, then 0x hexadecimal, 0 octal or decimal"
  (let* ((neg (and (plusp (length s)) (char= (char s 0) #\-)))
         (body (if (and (plusp (length s)) (find (char s 0) "+-")) (subseq s 1) s))
         (radix (cond ((and (> (length body) 2) (char= (char body 0) #\0) (char-equal (char body 1) #\x)) 16)
                      ((and (> (length body) 1) (char= (char body 0) #\0)) 8)
                      (t 10)))
         (digits (case radix (16 (subseq body 2)) (8 (subseq body 1)) (t body))))
    (when (or (zerop (length digits)) (notevery (lambda (c) (digit-char-p c radix)) digits))
      (die "bad ~A: ~A" what s))
    (let ((v (parse-integer digits :radix radix)))
      (if neg (- v) v))))

;;; ---- the output: the generated file on standard output (tools/isagen/isagen.cmake renames it into place)

(defun emit (fmt &rest args)
  (apply #'format t fmt args))

(defun emit-line (&optional (string ""))
  (write-string string)
  (terpri))
