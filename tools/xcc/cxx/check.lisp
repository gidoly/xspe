;;;; check.lisp - cxx-check: a unit parsed and checked, the queue of bodies, the report and the dump
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A body that sees more than what comes before it in the unit (a member function's in its class, an
;;;; instance's) waits in a queue, checked after the unit with the names that it may see.

(in-package :xcc.cxx)

(defconstant +q-cap+ 8192)
(defarray *q-fn* +q-cap+)
(defarray *q-params* +q-cap+)
(defarray *q-body* +q-cap+)
(defarray *q-vis* +q-cap+)
(defarray *q-instance* +q-cap+)
(defvar *nq* 0)
(defvar *nq-done* 0)
(declaim (type (unsigned-byte 32) *nq* *nq-done*))

(defun queue-body (f params body)
  "the function F's body BODY, 0 for a defaulted constructor, waits"
  (declare (type (unsigned-byte 32) f params body))
  (if (>= *nq* +q-cap+)
      (fail +r-full+ 0)
      (progn (setf (aref *q-fn* *nq*) f (aref *q-params* *nq*) params (aref *q-body* *nq*) body
                   (aref *q-instance* *nq*) *instance*
                   ;; what is declared until the unit's or the class's end
                   (aref *q-vis* *nq*) 0)
             (setq *nq* (+ *nq* 1)))))

(defun queue-instance (f params body spec vis n)
  "the body of an instance waits: it sees the namespace scopes up to its template, VIS"
  (declare (type (unsigned-byte 32) f params body spec vis n))
  (let ((instance *instance*))
    (declare (type (unsigned-byte 32) instance))
    (setq *instance* spec)
    (queue-body f params body)
    (setq *instance* instance)
    (if (= *bad* 0)
        (setf (aref *q-vis* (- *nq* 1)) vis)
        (fail +r-full+ n))))

(defun close-queue (from)
  "the bodies queued from FROM see what is declared until here"
  (declare (type (unsigned-byte 32) from))
  (loop for i from from below *nq*
        do (when (= (aref *q-vis* i) 0) (setf (aref *q-vis* i) *nents*))))

(defun run-queued (i)
  (declare (type (unsigned-byte 32) i))
  (let ((f (aref *q-fn* i)) (body (aref *q-body* i)) (params (aref *q-params* i)))
    (declare (type (unsigned-byte 32) f body params))
    (setq *scope* (aref *en-scope* f) *vis* (aref *q-vis* i) *instance* (aref *q-instance* i)
          *this* 0 *cur-fn* 0
          *tscope* (if (= (sk *scope*) +s-param+) *scope* 0)
          *cur-class* (if (= (sk *scope*) +s-class+) (aref *s2-entity* *scope*) 0))
    (cond ((/= body 0) (check-body f params body))
          (t (check-defaulted f)))
    ;; an instance's member that nothing uses need not be valid: a reason there is no error of the
    ;; program, and the body is not accepted either
    (when (and (/= *bad* 0) (/= *instance* 0) (eflag f +ef-member+) (not (eflag f +ef-used+))
               (reason-error-p *bad*))
      (setq *bad* +r-instantiation+))))

(defun check-defaulted (f)
  "a constructor declared = default: each base and member is initialized by default"
  (declare (type (unsigned-byte 32) f))
  (let ((from *ntmp*) (class (aref *s2-entity* (aref *en-scope* f))))
    (declare (type (unsigned-byte 32) from class))
    (when (cflag class +cf-no-default+) (fail +r-need-init+ (aref *en-node* f)))
    (setq *this* (ptr-to (etype class)) *cur-fn* f *depth* 0)
    (check-mem-initializers f 0 (aref *en-node* class))
    (setf (aref *en-init* f) (xnew +x-block+ (s-type) +prvalue+ 0 from))
    (setq *ntmp* from *this* 0 *cur-fn* 0)))

;;; ---- the unit -----------------------------------------------------------------------------------

(defun sym-of-text (s len)
  (declare (type (unsigned-byte 32) s len))
  (xcc::sym-intern-scr s len))

(defun checker-reset ()
  (setq *bad* 0 *bad-tok* 0 *bad-sym* 0 *cur-node* 0 *nlp* 1 *ntmp* 0 *nx* 0 *ncand* 0 *nics* 0
        *cur-class* 0 *cur-fn* 0 *this* 0 *depth* 0 *nq* 0 *nq-done* 0 *instance* 0 *ncases* 0
        *no-user* 0 *found-naming* 0 *found-class* 0 *access* 0 *ret* 0 *ret-pattern* 0 *loops* 0
        *switches* 0 *inits* 0 *sub-scope* 0 *head-scope* 0 *list-auto* 0 *ndd* 0 *c-linkage* 0 *nstr* 0 *ngl* 0)
  (types-reset)
  (scopes-reset)
  (templates-reset)
  (let ((s (xcc::tx xcc::nscr)))
    (declare (type (unsigned-byte 32) s))
    (xcc::scr-lit "main")
    (setq *main-sym* (sym-of-text s 4))
    (setf (xcc::tx xcc::nscr) s)))

(defun check-unit (root)
  (declare (type (unsigned-byte 32) root))
  (dotimes (i (nn root))
    (when (= *bad* 0) (check-declaration (kid root i))))
  (loop while (and (< *nq-done* *nq*) (= *bad* 0))
        do (let ((i *nq-done*))
             (declare (type (unsigned-byte 32) i))
             (setq *nq-done* (+ i 1))
             (run-queued i)))
  ;; a default argument that no call used is checked all the same
  (dotimes (i *ndd*)
    (when (= *bad* 0) (default-arg (aref *dd-fn* i) (aref *dd-i* i))))
  (when (= *bad* 0) (check-templates)))

(defconstant +ck-ok+ 0)
(defconstant +ck-error+ 1 "the program breaks a rule")
(defconstant +ck-refused+ 2 "not checked")
(defconstant +ck-parse+ 3 "the parser did not take it")

(defvar *parse-status* 0)
(declaim (type (unsigned-byte 32) *parse-status*))

(defun cxx-check (ntok)
  "parse and check the unit that CXX-PREPROCESS made -> +CK-...+"
  (setq *parse-status* (cxx-parse ntok))
  (cond
    ((/= *parse-status* +cxx-ok+) +ck-parse+)
    (t (checker-reset)
       (check-unit *root*)
       (cond ((= *bad* 0) +ck-ok+)
             ((reason-error-p *bad*) +ck-error+)
             (t +ck-refused+)))))

(defun cxx-check-report (status)
  "one line: ok, or the place and the reason"
  (declare (type (unsigned-byte 32) status))
  (cond ((= status +ck-ok+) (host-write-string "ok") (host-newline))
        ((= status +ck-parse+) (cxx-report *parse-status*))
        (t (place-write *bad-tok*)
           (host-write-string (if (= status +ck-error+) "error: " "not checked: "))
           (reason-write *bad*)
           (when (and (/= *bad-sym* 0) (< *bad-sym* +sym-op+))
             (host-write-string ": ")
             (sym-write *bad-sym*))
           (host-newline))))
