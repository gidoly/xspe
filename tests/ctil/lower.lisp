;;;; lower.lisp - driver for ctil_lower differential test (tools/ctil/src/lower.lisp vs ctil --emit)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For each (SRC . OUT-C) pair in *LW-FILES*, loads *EV-START* (prelude + clsyms),
;;;; defines a minimal :CORE package + DEFINE-ENTRY macro stub inside the ctilcore heap,
;;;; loads SRC with EV-LOAD, lowers it to C99 with LW-LOWER, and writes OUT-C.

(in-package :ctil)

(defvar *lw-files* nil "alist of (src-path . out-c-path)")
(defvar *ev-start* nil "start files loaded before each test: prelude.lisp and clsyms.lisp")

(defun lwt-text (path)
  (ev-new-text)
  (loop for c across path do (ev-file-byte (char-code c)))
  (ev-add-file)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let* ((n (file-length s)) (b (make-array n :element-type '(unsigned-byte 8))))
      (read-sequence b s)
      (dotimes (i n) (rd-text-byte (aref b i))))))

(defun lwt-str-load (text id)
  (ev-new-text)
  (loop for c across "<stub>" do (ev-file-byte (char-code c)))
  (ev-add-file)
  (loop for c across text do (rd-text-byte (char-code c)))
  (ev-load id))

(defun lwt-one (src out-c)
  (ev-reset)
  (let ((r 0) (id 0))
    (dolist (p *ev-start*)
      (when (= r 0)
        (incf id)
        (lwt-text p)
        (setq r (ev-load id))))
    (when (= r 0)
      (ev-user-package)
      (incf id)
      (setq r (lwt-str-load
               "(defpackage :core (:use :cl))
                (in-package :core)
                (defvar *ctil-hosts* nil)
                (defvar *ctil-engines* nil)
                (defmacro defhost (name params result &body reference)
                  `(progn
                     (setq *ctil-hosts* (cons (list ',name ',params ',result)
                                              (remove ',name *ctil-hosts* :key #'car)))
                     (defun ,name ,(mapcar #'car params)
                       (declare (ignorable ,@(mapcar #'car params)))
                       ,@(or reference '(nil)))))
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
                                    (let* ((sn (car s))
                                           (sz (cadr s))
                                           (ty (or (caddr s) '(unsigned-byte 32))))
                                      (if sz
                                          (let ((n (symbol-value sz)))
                                            `(,sn nil :type (simple-array ,ty (,n))))
                                          `(,sn 0 :type ,ty))))
                                  slots)))
                    `(progn
                       (defstruct (,name (:conc-name ,(intern (format nil \"~A-\" name)))) ,@sforms)
                       (declaim (type ,name ,var))
                       (defvar ,var nil))))
                (defmacro define-entry (name cname params &body body)
                  (declare (ignore cname))
                  `(defun ,name ,params ,@body))"
               id)))
    (when (= r 0)
      (incf id)
      (lwt-text src)
      (setq r (ev-load id)))
    (when (/= r 0)
      (let* ((n (pr-length)) (st (if (= r 2) (ev-err-start) 0))
             (msg (make-string (- n st))))
        (dotimes (j (- n st)) (setf (char msg j) (code-char (pr-out-byte (+ st j)))))
        (error "ctil_lower: ev-load failed (~D, line ~D) on ~A: ~A" r (ev-err-line) src msg)))
    (let* ((is-eng (and (search "engine" src) t))
           (lr (if is-eng (lw-lower-engine) (lw-lower))))
      (when (/= lr 0)
        (error "ctil_lower: lw-lower failed (line ~D) on ~A" (lw-fail-line) src))
      (let* ((n (lw-length))
             (buf (make-array n :element-type '(unsigned-byte 8))))
        (dotimes (i n) (setf (aref buf i) (lw-out-byte i)))
        (with-open-file (s out-c :direction :output :if-exists :supersede
                           :element-type '(unsigned-byte 8))
          (write-sequence buf s))))))

(dolist (pair *lw-files*)
  (lwt-one (car pair) (cdr pair)))
(format t "EMITTED ~D~%" (length *lw-files*))
