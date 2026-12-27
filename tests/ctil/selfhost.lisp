;;;; selfhost.lisp - driver for ctil_selfhost_core: lowers real ctilcore Lisp modules to standalone C99
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loads prelude + clsyms + a minimal :CORE defstore/define-engine-entry stub into ctilcore's heap,
;;;; loads *SH-SOURCES* (real tools/ctil/src/{package,heap,ival,read,rdnum,print}.lisp), lowers them
;;;; with LW-LOWER-ENGINE, and writes the resulting standalone C99 file to *SH-OUT-C*.

(in-package :ctil)

(defvar *sh-start* nil "start files loaded before the engine sources: prelude.lisp and clsyms.lisp")
(defvar *sh-core-stub* nil "path to canonical tools/ctil/src/core_stub.lisp")
(defvar *sh-sources* nil "real ctilcore Lisp source files to lower with lw-lower-engine")
(defvar *sh-out-c* nil "output C99 file path")

(defun sht-text (path)
  (ev-new-text)
  (loop for c across path do (ev-file-byte (char-code c)))
  (ev-add-file)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let* ((n (file-length s)) (b (make-array n :element-type '(unsigned-byte 8))))
      (read-sequence b s)
      (dotimes (i n) (rd-text-byte (aref b i))))))

(defun sht-str-load (text id)
  (ev-new-text)
  (loop for c across "<stub>" do (ev-file-byte (char-code c)))
  (ev-add-file)
  (loop for c across text do (rd-text-byte (char-code c)))
  (ev-load id))

(defun sht-err (tag r)
  (let* ((n (pr-length)) (st (if (= r 2) (ev-err-start) 0))
         (msg (make-string (max 0 (- n st)))))
    (dotimes (j (max 0 (- n st))) (setf (char msg j) (code-char (pr-out-byte (+ st j)))))
    (error "ctil_selfhost_core: ev-load failed (~D, line ~D) on ~A: ~A" r (ev-err-line) tag msg)))

(ev-reset)
(let ((r 0) (id 0))
  (dolist (p *sh-start*)
    (when (= r 0)
      (incf id)
      (sht-text p)
      (setq r (ev-load id))
      (when (/= r 0) (sht-err p r))))
  (when (= r 0)
    (ev-user-package)
    (incf id)
    (sht-text *sh-core-stub*)
    (setq r (ev-load id))
    (when (/= r 0) (sht-err *sh-core-stub* r)))
  (dolist (p *sh-sources*)
    (when (= r 0)
      (incf id)
      (sht-text p)
      (setq r (ev-load id))
      (when (/= r 0) (sht-err p r))))
  (let ((lr (lw-lower-engine)))
    (when (/= lr 0)
      (error "ctil_selfhost_core: lw-lower-engine failed (line ~D, full=~D)" (lw-fail-line) (lws full)))
    (let* ((n (lw-length))
           (buf (make-array n :element-type '(unsigned-byte 8))))
      (dotimes (i n) (setf (aref buf i) (lw-out-byte i)))
      (with-open-file (s *sh-out-c* :direction :output :if-exists :supersede
                         :element-type '(unsigned-byte 8))
        (write-sequence buf s))
      (format t "SELFHOST_EMITTED ~D~%" n))))
