;;;; names.lisp - the scoped name table: which names are types, templates, namespaces or concepts
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; C++'s grammar depends on this much name lookup ([stmt.ambig], [temp.names], [class.pre]): no more.
;;;; There is no type, no overload and no instantiation here. A scope is a namespace, a class, a template
;;;; parameter list, a parameter list or a block; scopes live for the whole unit, so that a qualified name
;;;; and an out-of-line member find them. A scope links to others that its lookup searches: a class to its
;;;; bases, a namespace to the ones it names with using. Each change has an entry in a log, so that trial
;;;; parsing can take it back.

(in-package :xcc.cxx)

(defconstant +nm-ty+ 1 "a type name")
(defconstant +nm-tmpl+ 2 "a template name")
(defconstant +nm-ns+ 4)
(defconstant +nm-obj+ 8 "a variable, function or enumerator: it hides a type name of its scope")
(defconstant +nm-concept+ 16)
(defconstant +nm-dep+ 32 "a template type parameter, or an alias of a dependent type: its members are not known")

(defconstant +sc-namespace+ 1)
(defconstant +sc-class+ 2)
(defconstant +sc-tparam+ 3)
(defconstant +sc-params+ 4)
(defconstant +sc-block+ 5)
(defconstant +sc-enum+ 6)

(defconstant +dependent+ #xFFFFFFFF "a scope whose names are not known")
(defconstant +in-member+ #xFFFFFFFE "after . or ->: the object's type is not known")

(defconstant +ent-cap+ (let ((s (build-setting "xcc-cxx-names"))) (if s (parse-integer s) 65536)))
(defconstant +ht-cap+ (let ((p 1)) (loop while (< p (* 2 +ent-cap+)) do (setq p (* p 2))) p))
(defconstant +scope-cap+ +ent-cap+)
(defconstant +link-cap+ +ent-cap+)
(defconstant +undo-cap+ (* 4 +ent-cap+))
(defconstant +ss-cap+ 4096 "the open scopes")

(defarray *ht-scope* +ht-cap+)        ; 0: an empty slot
(defarray *ht-sym* +ht-cap+)
(defarray *ht-bits* +ht-cap+)
(defarray *ht-member* +ht-cap+)       ; the scope of the name's members, 0 for none
(defarray *sc-kind* +scope-cap+)
(defarray *sc-name* +scope-cap+)      ; a class's name
(defarray *sc-parent* +scope-cap+)    ; the scope around it
(defarray *sc-link* +scope-cap+)      ; the first link + 1
(defarray *ln-scope* +link-cap+)
(defarray *ln-next* +link-cap+)
(defarray *undo-slot* +undo-cap+)     ; a slot, or +UNDO-LINK+ with the scope in *UNDO-BITS*
(defarray *undo-bits* +undo-cap+)
(defarray *undo-member* +undo-cap+)
(defarray *ss* +ss-cap+)
(defarray *memt* xcc::+names-cap+)    ; 1: some class has a member template of this name
(defconstant +undo-link+ #xFFFFFFFF)

(defvar *nent* 0)
(defvar *nscopes* 0)
(defvar *nlinks* 0)
(defvar *nundo* 0)
(defvar *nss* 0)
(declaim (type (unsigned-byte 32) *nent* *nscopes* *nlinks* *nundo* *nss*))

(defconstant +global+ 1)

(defun scope-new (kind name)
  (declare (type (unsigned-byte 32) kind name))
  (if (>= *nscopes* (- +scope-cap+ 1))
      (progn (refuse-tok +why-names-full+ *pos*) +global+)
      (let ((i (+ *nscopes* 1)))
        (declare (type (unsigned-byte 32) i))
        (setf (aref *sc-kind* i) kind (aref *sc-name* i) name (aref *sc-link* i) 0
              (aref *sc-parent* i) 0)
        (setq *nscopes* i)
        i)))

(defun scope-push (s)
  (declare (type (unsigned-byte 32) s))
  (if (>= *nss* +ss-cap+)
      (refuse-tok +why-too-deep+ *pos*)
      (progn (setf (aref *ss* *nss*) s) (setq *nss* (+ *nss* 1)))))

(defun scope-pop () (when (> *nss* 1) (setq *nss* (- *nss* 1))))

(defun scope-top () (aref *ss* (- *nss* 1)))
(defun scope-kind () (aref *sc-kind* (scope-top)))

(defun names-reset ()
  (dotimes (i +ht-cap+) (setf (aref *ht-scope* i) 0))
  (dotimes (i xcc::+names-cap+) (setf (aref *memt* i) 0))
  (setq *nent* 0 *nscopes* 0 *nlinks* 0 *nundo* 0 *nss* 0)
  (scope-push (scope-new +sc-namespace+ 0)))

(defun ht-slot (scope sym)
  "the slot of (SCOPE, SYM), or the empty one where it goes"
  (declare (type (unsigned-byte 32) scope sym))
  (let ((j (logand (ldb (byte 32 0) (* (ldb (byte 32 0) (+ (* sym 31) scope)) 2654435761)) (- +ht-cap+ 1))))
    (declare (type (unsigned-byte 32) j))
    (loop while (and (/= (aref *ht-scope* j) 0)
                     (not (and (= (aref *ht-scope* j) scope) (= (aref *ht-sym* j) sym))))
          do (setq j (logand (+ j 1) (- +ht-cap+ 1))))
    j))

(defun undo-push (slot bits member)
  (declare (type (unsigned-byte 32) slot bits member))
  (if (>= *nundo* +undo-cap+)
      (refuse-tok +why-names-full+ *pos*)
      (progn (setf (aref *undo-slot* *nundo*) slot (aref *undo-bits* *nundo*) bits
                   (aref *undo-member* *nundo*) member)
             (setq *nundo* (+ *nundo* 1)))))

(defun declare-in (scope sym bits member)
  "SYM in SCOPE has BITS too, and MEMBER as its members' scope when not 0"
  (declare (type (unsigned-byte 32) scope sym bits member))
  (let ((j (ht-slot scope sym)))
    (declare (type (unsigned-byte 32) j))
    (cond ((= (aref *ht-scope* j) 0)
           (if (>= *nent* (- +ent-cap+ 1))
               (refuse-tok +why-names-full+ *pos*)
               (progn (undo-push j 0 0)
                      (setf (aref *ht-scope* j) scope (aref *ht-sym* j) sym (aref *ht-bits* j) bits
                            (aref *ht-member* j) member)
                      (setq *nent* (+ *nent* 1)))))
          (t (undo-push j (aref *ht-bits* j) (aref *ht-member* j))
             (setf (aref *ht-bits* j) (logior (aref *ht-bits* j) bits))
             (when (/= member 0) (setf (aref *ht-member* j) member))))))

(defun link-add (scope to)
  "SCOPE's lookup searches TO too"
  (declare (type (unsigned-byte 32) scope to))
  (when (and (/= to 0) (/= to +dependent+) (/= to scope))
    (if (>= *nlinks* +link-cap+)
        (refuse-tok +why-names-full+ *pos*)
        (progn (undo-push +undo-link+ scope (aref *sc-link* scope))
               (setf (aref *ln-scope* *nlinks*) to (aref *ln-next* *nlinks*) (aref *sc-link* scope))
               (setq *nlinks* (+ *nlinks* 1))
               (setf (aref *sc-link* scope) *nlinks*)))))

(defun undo-to (mark)
  "take back every change since the log had MARK entries"
  (declare (type (unsigned-byte 32) mark))
  (loop while (> *nundo* mark)
        do (setq *nundo* (- *nundo* 1))
           (let ((j (aref *undo-slot* *nundo*)))
             (declare (type (unsigned-byte 32) j))
             (cond ((= j +undo-link+)
                    (setf (aref *sc-link* (aref *undo-bits* *nundo*)) (aref *undo-member* *nundo*)))
                   ((= (aref *undo-bits* *nundo*) 0)
                    ;; the newest key of a linear-probing table: emptying its slot restores the table
                    (setf (aref *ht-scope* j) 0)
                    (setq *nent* (- *nent* 1)))
                   (t (setf (aref *ht-bits* j) (aref *undo-bits* *nundo*)
                            (aref *ht-member* j) (aref *undo-member* *nundo*)))))))

(defvar *found-member* 0)
(declaim (type (unsigned-byte 32) *found-member*))

(defun lookup-in (scope sym depth)
  "the bits of SYM in SCOPE or a scope that it links to, 0 for none; *FOUND-MEMBER* its members' scope"
  (declare (type (unsigned-byte 32) scope sym depth))
  (let* ((j (ht-slot scope sym)) (r 0))
    (declare (type (unsigned-byte 32) j r))
    (if (/= (aref *ht-scope* j) 0)
        (progn (setq *found-member* (aref *ht-member* j) r (aref *ht-bits* j)))
        (when (< depth 16)
          (let ((l (aref *sc-link* scope)))
            (declare (type (unsigned-byte 32) l))
            (loop while (and (= r 0) (/= l 0))
                  do (setq r (lookup-in (aref *ln-scope* (- l 1)) sym (+ depth 1))
                           l (aref *ln-next* (- l 1)))))))
    r))

(defun lookup (scope sym)
  "the bits of SYM: unqualified when SCOPE is 0, else in SCOPE"
  (declare (type (unsigned-byte 32) scope sym))
  (setq *found-member* 0)
  (cond ((= scope +dependent+) 0)
        ((= scope +in-member+) 0)
        ((/= scope 0) (lookup-in scope sym 0))
        (t (let ((i *nss*) (r 0))
             (declare (type (unsigned-byte 32) i r))
             (loop while (and (= r 0) (> i 0))
                   do (setq i (- i 1) r (lookup-in (aref *ss* i) sym 0)))
             r))))

(defun type-bits-p (bits)
  "is a name of BITS a type name"
  (declare (type (unsigned-byte 32) bits))
  (and (/= (logand bits +nm-ty+) 0) (= (logand bits +nm-obj+) 0)))

(defun class-scope ()
  "the innermost class scope that is open (template parameter scopes in front of it skipped), or 0"
  (let ((i *nss*) (r 0) (done 0))
    (declare (type (unsigned-byte 32) i r done))
    (loop while (and (= done 0) (> i 0))
          do (setq i (- i 1))
             (let ((k (aref *sc-kind* (aref *ss* i))))
               (declare (type (unsigned-byte 32) k))
               (cond ((= k +sc-class+) (setq r (aref *ss* i) done 1))
                     ((/= k +sc-tparam+) (setq done 1)))))
    r))

(defun decl-scope ()
  "the scope that a declaration here declares into: not a template parameter list's"
  (let ((i (- *nss* 1)))
    (declare (type (unsigned-byte 32) i))
    (loop while (and (> i 0) (= (aref *sc-kind* (aref *ss* i)) +sc-tparam+))
          do (setq i (- i 1)))
    (aref *ss* i)))
