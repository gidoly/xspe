;;;; read.lisp - ctil's reader and printer in Lisp (tools/ctil/src) against btil's ctil --read
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For each file of *RD-FILES* (tests/ctil/rdcmp.cmake loads their list before this file), this prints
;;;; what ctil --read prints for it: each top-level form as PRIN1 prints it, from COMMON-LISP-USER, or the
;;;; read error alone, as btil reads the whole file before it prints. rdcmp.cmake compares the two, and
;;;; the output of ECL with ctil's.

(in-package :ctil)

(defvar *rd-files* nil)

(defun rdt-name (n)
  (let ((s (make-string (nm-length n))))
    (dotimes (i (length s) s) (setf (char s i) (code-char (nm-byte-at n i))))))

(defun rdt-message (code arg arg2)
  "btil's message of failure CODE (tools/btil/src/reader.c)"
  (cond ((= code 23)
         (nth (- arg 1) '("missing object after dot" "missing object after #'" "missing object after '"
                          "missing object after `" "missing object after ,@" "missing object after ,"
                          "missing feature expression" "missing object after feature expression"
                          "missing object after #n=" "missing object after #.")))
        ((= code 25) (format nil "there is no package named ~A" (rdt-name arg)))
        ((= code 26) (format nil "symbol ~A is not external in package ~A" (rdt-name arg) (rdt-name arg2)))
        ((= code 27) "#. with *read-eval* nil")
        ((= code 24) (format nil "a capacity of ctil in Lisp is full (~D, heap ~D)" arg (rd-heap-full)))
        (t (nth (- code 1)
                '("unterminated #| comment" "unterminated |symbol|" "\\ at end of input"
                  "integer literal exceeds 1023 bits" "dot context error" "ratios are not supported"
                  "bad feature expression" "unterminated list" "dot at start of list"
                  "more than one object after dot" "#\\ at end of input" "unknown character name" "bad radix"
                  "bad digits for radix" "#= with no label number" "a #n= label defined twice"
                  "## with no label number" "#n# with no #n= before it"
                  "#n# inside its own #n= object: ctil reads no circular object" "unknown # dispatch"
                  "unexpected )" "unterminated string")))))

(defun rdt-file (path)
  "PATH read and printed as ctil --read prints it"
  (rd-reset)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let* ((n (file-length s)) (b (make-array n :element-type '(unsigned-byte 8))))
      (read-sequence b s)
      (dotimes (i n) (rd-text-byte (aref b i)))))
  (rd-read-all)
  (if (/= (rd-failed) 0)
      (format t "ctil: ~A:~D: read error: ~A~%" path (rd-fail-line)
              (rdt-message (rd-failed) (rd-fail-arg) (rd-fail-arg2)))
      (dotimes (i (rd-ntop))
        (pr-reset)
        (let ((n (pr-print (rd-top i))))
          (dotimes (j n) (write-char (code-char (pr-out-byte j)))))
        (terpri))))

(dolist (f *rd-files*) (rdt-file f))
