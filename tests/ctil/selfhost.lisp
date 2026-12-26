;;;; selfhost.lisp - driver for ctil_selfhost_core: lowers real ctilcore Lisp modules to standalone C99
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loads prelude + clsyms + a minimal :CORE defstore/define-engine-entry stub into ctilcore's heap,
;;;; loads *SH-SOURCES* (real tools/ctil/src/{package,heap,ival,read,rdnum,print}.lisp), lowers them
;;;; with LW-LOWER-ENGINE, and writes the resulting standalone C99 file to *SH-OUT-C*.

(in-package :ctil)

(defvar *sh-start* nil "start files loaded before the engine sources: prelude.lisp and clsyms.lisp")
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
    (setq r (sht-str-load
             "(defpackage :core (:use :cl)
                (:export #:u8 #:u16 #:u32 #:u64 #:s8 #:s16 #:s32 #:s64
                         #:defstore #:define-engine-entry #:define-entry #:defhost
                         #:*ctil-engines* #:*ctil-hosts* #:%engine))
              (in-package :core)
              (deftype u8 () '(unsigned-byte 8))
              (deftype u16 () '(unsigned-byte 16))
              (deftype u32 () '(unsigned-byte 32))
              (deftype u64 () '(unsigned-byte 64))
              (deftype s8 () '(signed-byte 8))
              (deftype s16 () '(signed-byte 16))
              (deftype s32 () '(signed-byte 32))
              (deftype s64 () '(signed-byte 64))
              (defun %engine (x) (declare (ignore x)) nil)
              (defvar *ctil-hosts* nil)
              (defvar *ctil-engines* nil)
              (defmacro defhost (name params result &body reference)
                `(progn
                   (setq *ctil-hosts* (cons (list ',name ',params ',result)
                                            (remove ',name *ctil-hosts* :key #'car)))
                   (defun ,name ,(mapcar #'car params)
                     (declare (ignorable ,@(mapcar #'car params)))
                     ,@(or reference '(nil)))))
              (defmacro define-entry (name cname params &body body)
                (declare (ignore cname))
                `(defun ,name ,params ,@body))
              (defmacro define-engine-entry (engine name c-name lambda-list &body body)
                `(progn
                   (let ((e (assoc ',engine *ctil-engines*)))
                     (unless e
                       (setq e (list ',engine))
                       (setq *ctil-engines* (cons e *ctil-engines*)))
                     (rplacd e (cons (cons ',name ,c-name)
                                     (remove ',name (cdr e) :key #'car))))
                   (defun ,name ,lambda-list ,@body)))
              (defmacro defstore (name var &rest slots)
                (let ((sforms
                        (mapcar (lambda (s)
                                  (let* ((sn (car s)) (sz (cadr s))
                                         (ty (or (caddr s) '(unsigned-byte 32))))
                                    (if sz
                                        (let ((n (symbol-value sz)))
                                          `(,sn nil :type (simple-array ,ty (,n))))
                                        `(,sn 0 :type ,ty))))
                                slots)))
                  `(progn
                     (defstruct (,name (:conc-name ,(intern (format nil \"~A-\" name)))) ,@sforms)
                     (declaim (type ,name ,var))
                     (defvar ,var nil))))"
             id))
    (when (/= r 0) (sht-err "<stub>" r)))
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
