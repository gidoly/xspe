;;;; decl.lisp - the C++ checker's entities, scopes and name lookup [N4950] 6.3, 6.5
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The parser's name table (names.lisp) knows only what the grammar asks. This one holds each
;;;; declaration as an entity. A scope and a name, ordinary or a tag (a class or an enumeration, which an
;;;; object or a function of the same scope hides), give the chain of its entities, the first first.
;;;; Entities are numbered in the order of their declarations, so that a body that is checked later (a
;;;; member function's, a template's) sees at namespace scope only what came before it (*VIS*).

(in-package :xcc.cxx)

;;; ---- entities -----------------------------------------------------------------------------------

(defconstant +e-var+ 1 "an object or reference: a variable or a parameter")
(defconstant +e-func+ 2)
(defconstant +e-alias+ 3 "a typedef-name")
(defconstant +e-class+ 4)
(defconstant +e-enum+ 5)
(defconstant +e-enumerator+ 6)
(defconstant +e-field+ 7)
(defconstant +e-namespace+ 8)
(defconstant +e-using+ 9 "a using-declarator: the link is what it names")
(defconstant +e-ftmpl+ 10 "a function template")
(defconstant +e-ctmpl+ 11 "a class template")
(defconstant +e-tconst+ 12 "a non-type template parameter of an instance")

(defconstant +ef-defined+ 1)
(defconstant +ef-const+ 2 "the entity's constant value is known")
(defconstant +ef-static-member+ 4)
(defconstant +ef-static+ 8 "static storage duration")
(defconstant +ef-extern+ 16)
(defconstant +ef-constexpr+ 32)
(defconstant +ef-deleted+ 64)
(defconstant +ef-defaulted+ 128)
(defconstant +ef-inline+ 256)
(defconstant +ef-member+ 512 "a member of a class")
(defconstant +ef-explicit+ 1024)
(defconstant +ef-ctor+ 2048)
(defconstant +ef-dtor+ 4096)
(defconstant +ef-internal+ 8192 "internal linkage")
(defconstant +ef-implicit+ 16384)
(defconstant +ef-local+ 32768 "of automatic storage duration")
(defconstant +ef-used+ 65536)
(defconstant +ef-instance+ 131072 "an instance of a template")
(defconstant +ef-cname+ 262144 "a function of C language linkage")
(defconstant +ef-depconst+ 524288 "a const or constexpr variable with a value-dependent initializer")

(defconstant +cf-user-ctor+ 1 "a constructor is declared")
(defconstant +cf-not-aggregate+ 2)
(defconstant +cf-no-default+ 4 "it cannot be value- or default-initialized without a constructor")
(defconstant +cf-no-assign+ 8 "a const or reference member: no copy assignment")
(defconstant +cf-const-default+ 16 "a const object of it needs an initializer")

(defun cflag (c f)
  (declare (type (unsigned-byte 32) c f))
  (/= (logand (aref *en-cflags* c) f) 0))
(defun set-cflag (c f)
  (declare (type (unsigned-byte 32) c f))
  (setf (aref *en-cflags* c) (logior (aref *en-cflags* c) f)))

;; names that no identifier has: constructors, and operator functions by their token
(defconstant +sym-ctor+ #x7FF00000)
(defconstant +sym-op+ #x7F000000)
(defconstant +op-call+ 2000)
(defconstant +op-index+ 2001)

(defconstant +acc-public+ 0)
(defconstant +acc-protected+ 1)
(defconstant +acc-private+ 2)

(defconstant +ent2-cap+ 131072)
(defarray *en-kind* +ent2-cap+)
(defarray *en-sym* +ent2-cap+)
(defarray *en-type* +ent2-cap+)
(defarray *en-scope* +ent2-cap+)
(defarray *en-node* +ent2-cap+)      ; where it is declared
(defarray *en-flags* +ent2-cap+)
(defarray *en-next* +ent2-cap+)      ; the next entity of this scope and name
(defarray *en-members* +ent2-cap+)   ; a namespace's, class's or enumeration's scope
(defarray *en-link* +ent2-cap+)      ; a using-declarator's target; a class's base class; an enum's underlying type
(defarray *en-init* +ent2-cap+)      ; the sema node of its initializer or body
(defarray *en-access* +ent2-cap+)
(defarray *en-baseacc* +ent2-cap+)   ; a class's base's access
(defarray *en-cflags* +ent2-cap+)    ; a class's properties: +CF-...+
(defarray *en-defargs* +ent2-cap+)   ; a function's default arguments: a list in *LP* by parameter, 0 for none
(defarray *en-params* +ent2-cap+)    ; a function's parameter entities: count, then each
(defarray *en-size* +ent2-cap+)      ; a class's size; a field's offset
(defarray *en-align* +ent2-cap+)
(defarray *en-state* +ent2-cap+)     ; a class: 0 declared, 1 being defined, 2 complete
(defvar *en-val* (make-array +ent2-cap+ :element-type '(unsigned-byte 64) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 64) (131072)) *en-val*))
(defvar *nents* 0)
(declaim (type (unsigned-byte 32) *nents*))

(defun ek (e) (declare (type (unsigned-byte 32) e)) (aref *en-kind* e))
(defun etype (e) (declare (type (unsigned-byte 32) e)) (aref *en-type* e))
(defun esym (e) (declare (type (unsigned-byte 32) e)) (aref *en-sym* e))
(defun eflag (e f)
  (declare (type (unsigned-byte 32) e f))
  (/= (logand (aref *en-flags* e) f) 0))
(defun set-eflag (e f)
  (declare (type (unsigned-byte 32) e f))
  (setf (aref *en-flags* e) (logior (aref *en-flags* e) f)))

(defun new-entity (kind sym ty node)
  (declare (type (unsigned-byte 32) kind sym ty node))
  (if (>= *nents* (- +ent2-cap+ 1))
      (progn (fail +r-full+ node) 1)
      (let ((e (+ *nents* 1)))
        (declare (type (unsigned-byte 32) e))
        (setq *nents* e)
        (setf (aref *en-kind* e) kind (aref *en-sym* e) sym (aref *en-type* e) ty (aref *en-scope* e) 0
              (aref *en-node* e) node (aref *en-flags* e) 0 (aref *en-next* e) 0 (aref *en-members* e) 0
              (aref *en-link* e) 0 (aref *en-init* e) 0 (aref *en-access* e) 0 (aref *en-defargs* e) 0
              (aref *en-params* e) 0 (aref *en-size* e) 0 (aref *en-align* e) 0 (aref *en-state* e) 0
              (aref *en-val* e) 0 (aref *en-baseacc* e) 0 (aref *en-cflags* e) 0)
        e)))

;;; ---- scopes -------------------------------------------------------------------------------------

(defconstant +s-namespace+ 1)
(defconstant +s-class+ 2)
(defconstant +s-block+ 3)
(defconstant +s-param+ 4)
(defconstant +s-enum+ 5)
(defconstant +s-template+ 6)

(defconstant +sc2-cap+ 65536)
(defarray *s2-kind* +sc2-cap+)
(defarray *s2-parent* +sc2-cap+)
(defarray *s2-entity* +sc2-cap+)
(defvar *nsc2* 0)
(defconstant +global2+ 1)

(defconstant +n2-cap+ 262144)
(defarray *n2-scope* +n2-cap+)
(defarray *n2-key* +n2-cap+)
(defarray *n2-ent* +n2-cap+)
(defvar *n2-used* 0)

(defconstant +ud-cap+ 4096)
(defarray *ud-user* +ud-cap+)
(defarray *ud-target* +ud-cap+)
(defvar *nud* 0)
(declaim (type (unsigned-byte 32) *nsc2* *n2-used* *nud*))

(defvar *scope* 0 "the current scope")
(defvar *vis* #xFFFFFFFF "the last entity of a namespace scope that lookup may see")
(declaim (type (unsigned-byte 32) *scope* *vis*))

(defun sk (s) (declare (type (unsigned-byte 32) s)) (aref *s2-kind* s))
(defun sparent (s) (declare (type (unsigned-byte 32) s)) (aref *s2-parent* s))

(defun new-scope (kind parent entity)
  (declare (type (unsigned-byte 32) kind parent entity))
  (if (>= *nsc2* (- +sc2-cap+ 1))
      (progn (fail +r-full+ 0) +global2+)
      (let ((s (+ *nsc2* 1)))
        (declare (type (unsigned-byte 32) s))
        (setq *nsc2* s)
        (setf (aref *s2-kind* s) kind (aref *s2-parent* s) parent (aref *s2-entity* s) entity)
        s)))

(defun n2-slot (scope key)
  (declare (type (unsigned-byte 32) scope key))
  (let ((j (logand (ldb (byte 32 0) (* (ldb (byte 32 0) (+ (* key 31) scope)) 2654435761)) (- +n2-cap+ 1))))
    (declare (type (unsigned-byte 32) j))
    (loop while (and (/= (aref *n2-scope* j) 0)
                     (not (and (= (aref *n2-scope* j) scope) (= (aref *n2-key* j) key))))
          do (setq j (logand (+ j 1) (- +n2-cap+ 1))))
    j))

(defun scope-first (scope sym tag)
  "the first entity of SYM in SCOPE, a tag when TAG is 1, or 0"
  (declare (type (unsigned-byte 32) scope sym tag))
  (let ((j (n2-slot scope (+ (* sym 2) tag))))
    (declare (type (unsigned-byte 32) j))
    (if (= (aref *n2-scope* j) 0) 0 (aref *n2-ent* j))))

(defvar *tscope* 0 "in an instance, the scope of its template's parameters")
(defvar *in-template* 0 "1 while checking a template body at its definition")
(declaim (type (unsigned-byte 32) *tscope* *in-template*))

(defun scope-add (scope e tag)
  "E at the end of its name's chain in SCOPE"
  (declare (type (unsigned-byte 32) scope e tag))
  (let* ((key (+ (* (esym e) 2) tag)) (j (n2-slot scope key)))
    (declare (type (unsigned-byte 32) key j))
    (setf (aref *en-scope* e) scope)
    ;; a template parameter's name is not declared again inside the template ([temp.local])
    (when (and (/= *tscope* 0) (= (sk scope) +s-block+) (/= (scope-first *tscope* (esym e) 0) 0))
      (fail-name +r-redefinition+ 0 (esym e)))
    (cond ((= (aref *n2-scope* j) 0)
           (if (>= *n2-used* (ash +n2-cap+ -1))
               (fail +r-full+ 0)
               (progn (setq *n2-used* (+ *n2-used* 1))
                      (setf (aref *n2-scope* j) scope (aref *n2-key* j) key (aref *n2-ent* j) e))))
          (t (let ((p (aref *n2-ent* j)))
               (declare (type (unsigned-byte 32) p))
               (loop while (/= (aref *en-next* p) 0) do (setq p (aref *en-next* p)))
               (setf (aref *en-next* p) e))))))

(defun scopes-reset ()
  (dotimes (i +n2-cap+) (setf (aref *n2-scope* i) 0))
  (setq *nsc2* 0 *n2-used* 0 *nud* 0 *nents* 0 *vis* #xFFFFFFFF)
  (setq *scope* (new-scope +s-namespace+ 0 0)))

;;; ---- lookup -------------------------------------------------------------------------------------

(defconstant +found-cap+ 1024)
(defarray *found* +found-cap+)
(defvar *nfound* 0 "the declarations that the last lookup found")
(declaim (type (unsigned-byte 32) *nfound*))
(defvar *found-class* 0 "the class scope where it found them, or 0")
(declaim (type (unsigned-byte 32) *found-class*))

(defun resolve-using (e)
  (declare (type (unsigned-byte 32) e))
  (if (= (ek e) +e-using+) (aref *en-link* e) e))

(defun found-add (e)
  (declare (type (unsigned-byte 32) e))
  (let ((r (resolve-using e)))
    (declare (type (unsigned-byte 32) r))
    (dotimes (i *nfound*)
      (when (= (resolve-using (aref *found* i)) r) (return-from found-add)))
    (if (>= *nfound* +found-cap+)
        (fail +r-full+ 0)
        (progn (setf (aref *found* *nfound*) e) (setq *nfound* (+ *nfound* 1))))))

(defun collect-scope (s sym tag)
  "add the declarations of SYM that S itself holds"
  (declare (type (unsigned-byte 32) s sym tag))
  (let ((e (scope-first s sym tag)) (limited (= (sk s) +s-namespace+)))
    (declare (type (unsigned-byte 32) e))
    (loop while (/= e 0)
          do (unless (and limited (> e *vis*)) (found-add e))
             (setq e (aref *en-next* e)))))

(defun scope-depth (s)
  (declare (type (unsigned-byte 32) s))
  (let ((n 0) (x s))
    (declare (type (unsigned-byte 32) n x))
    (loop while (/= x 0) do (setq x (sparent x) n (+ n 1)))
    n))

(defun common-scope (a b)
  "the nearest scope that holds both A and B"
  (declare (type (unsigned-byte 32) a b))
  (let ((x a) (y b) (dx (scope-depth a)) (dy (scope-depth b)))
    (declare (type (unsigned-byte 32) x y dx dy))
    (loop while (> dx dy) do (setq x (sparent x) dx (- dx 1)))
    (loop while (> dy dx) do (setq y (sparent y) dy (- dy 1)))
    (loop while (/= x y) do (setq x (sparent x) y (sparent y)))
    x))

(defun collect-nominated (from level sym tag depth)
  "the names that the using-directives of the scope FROM bring to the namespace LEVEL ([namespace.udir])"
  (declare (type (unsigned-byte 32) from level sym tag depth))
  (when (< depth 8)
    (dotimes (i *nud*)
      (when (= (aref *ud-user* i) from)
        (let ((target (aref *ud-target* i)))
          (declare (type (unsigned-byte 32) target))
          (when (= (common-scope from target) level)
            (collect-scope target sym tag))
          (collect-nominated target level sym tag (+ depth 1)))))))

(defun class-collect (s sym tag depth)
  "member lookup in the class scope S and its bases ([class.member.lookup], single inheritance)"
  (declare (type (unsigned-byte 32) s sym tag depth))
  (collect-scope s sym tag)
  (cond ((> *nfound* 0) (setq *found-class* s))
        (t (let ((base (aref *en-link* (aref *s2-entity* s))))
             (declare (type (unsigned-byte 32) base))
             (when (and (/= base 0) (< depth 32))
               (class-collect (aref *en-members* base) sym tag (+ depth 1)))))))

(defun lookup-level (s sym)
  "the declarations of SYM at the level S alone: ordinary names, else the tag"
  (declare (type (unsigned-byte 32) s sym))
  (dotimes (tag 2)
    (when (= *nfound* 0)
      (cond ((= (sk s) +s-class+) (class-collect s sym tag 0))
            (t (collect-scope s sym tag)
               (when (= (sk s) +s-namespace+)
                 (let ((from *scope*))
                   (declare (type (unsigned-byte 32) from))
                   (loop while (/= from 0)
                         do (collect-nominated from s sym tag 0)
                            (setq from (sparent from))))))))))

(defun lookup-check (sym n)
  "after a lookup: several declarations must all be functions"
  (declare (type (unsigned-byte 32) sym n))
  (when (> *nfound* 1)
    (dotimes (i *nfound*)
      (let ((k (ek (resolve-using (aref *found* i)))))
        (declare (type (unsigned-byte 32) k))
        (unless (or (= k +e-func+) (= k +e-ftmpl+))
          (fail-name +r-ambiguous-name+ n sym))))))

(defun lookup-name (sym n)
  "unqualified lookup of SYM from the current scope: *FOUND*, *NFOUND*"
  (declare (type (unsigned-byte 32) sym n))
  (setq *nfound* 0 *found-class* 0)
  (let ((s *scope*))
    (declare (type (unsigned-byte 32) s))
    (loop while (and (/= s 0) (= *nfound* 0))
          do (lookup-level s sym)
             (setq s (sparent s))))
  (lookup-check sym n))

(defun lookup-qualified (s sym n)
  "lookup of SYM in the namespace or class scope S"
  (declare (type (unsigned-byte 32) s sym n))
  (setq *nfound* 0 *found-class* 0)
  (dotimes (tag 2)
    (when (= *nfound* 0)
      (cond ((= (sk s) +s-class+) (class-collect s sym tag 0))
            (t (collect-scope s sym tag)
               ;; [namespace.qual]: else in the namespaces that its using-directives nominate
               (when (= *nfound* 0)
                 (dotimes (i *nud*)
                   (when (= (aref *ud-user* i) s)
                     (collect-scope (aref *ud-target* i) sym tag)
                     (when (and (= *nfound* 0) (= tag 0))
                       (let ((inner (aref *ud-target* i)))
                         (declare (type (unsigned-byte 32) inner))
                         (dotimes (j *nud*)
                           (when (= (aref *ud-user* j) inner) (fail +r-using-form+ n))))))))))))
  (lookup-check sym n))

(defun found-one ()
  "the first declaration found, or 0"
  (if (= *nfound* 0) 0 (resolve-using (aref *found* 0))))

;;; ---- scopes of names -----------------------------------------------------------------------------

(defun entity-scope (e)
  "the scope that the name of E qualifies, or 0"
  (declare (type (unsigned-byte 32) e))
  (let ((k (ek e)))
    (declare (type (unsigned-byte 32) k))
    (cond ((or (= k +e-namespace+) (= k +e-class+) (= k +e-enum+)) (aref *en-members* e))
          ((= k +e-alias+)
           (let ((ty (etype e)))
             (declare (type (unsigned-byte 32) ty))
             (if (or (class-p ty) (enum-p ty)) (aref *en-members* (ta ty)) 0)))
          (t 0))))

(defun qid-name-at (n i)
  "is kid I of the qualified name N a name (not a template argument list)"
  (declare (type (unsigned-byte 32) n i))
  (/= (nk (kid n i)) +n-targs+))

(defun qid-last (n)
  "the index of the last name of the qualified name N"
  (declare (type (unsigned-byte 32) n))
  (let ((i (- (nn n) 1)))
    (declare (type (unsigned-byte 32) i))
    (when (= (nk (kid n i)) +n-targs+) (setq i (- i 1)))
    i))

(defvar *dep-qual* 0 "1 when the last qualified lookup crossed a dependent type")
(declaim (type (unsigned-byte 32) *dep-qual*))

(defun qid-qualifier (n)
  "the scope that the nested-name-specifier of the qualified name N names, 0 when it has none"
  (declare (type (unsigned-byte 32) n))
  (setq *dep-qual* 0)
  (let ((s 0) (last (qid-last n)))
    (declare (type (unsigned-byte 32) s last))
    (when (= (first-tk n) +k-coloncolon+) (setq s +global2+))
    (dotimes (i last)
      (let ((c (kid n i)))
        (declare (type (unsigned-byte 32) c))
        (when (= *bad* 0)
          (cond ((or (/= (leaf-tk c) +k-ident+) (= (nk (kid n (+ i 1))) +n-targs+))
                 (fail +r-template-form+ c))
                ((= *dep-qual* 1))
                (t (let ((sym (leaf-sym c)))
                     (declare (type (unsigned-byte 32) sym))
                     (if (= s 0) (lookup-name sym c) (lookup-qualified s sym c))
                     (let ((e (found-one)))
                       (declare (type (unsigned-byte 32) e))
                       (cond ((= e 0) (fail-name +r-undeclared+ c sym))
                             ((and (= (ek e) +e-alias+)
                                   (or (= (tkind (etype e)) +tk-tparam+)
                                       (= (tkind (etype e)) +tk-dep+)))
                              (if (= *in-template* 1)
                                  (setq *dep-qual* 1)
                                  (fail +r-dependent-call+ c)))
                             ((= (entity-scope e) 0) (fail-name +r-not-class+ c sym))
                             (t (setq s (entity-scope e)))))))))))
    s))

(defun lookup-id (n)
  "lookup of the name that the node N is: a qualified name, or a leaf -> the scope that qualified it, or 0"
  (declare (type (unsigned-byte 32) n))
  (setq *dep-qual* 0)
  (if (= (nk n) +n-qid+)
      (let* ((q (qid-qualifier n)) (c (kid n (qid-last n))))
        (declare (type (unsigned-byte 32) q c))
        (setq *nfound* 0)
        (cond ((/= *bad* 0))
              ((/= (leaf-tk c) +k-ident+) (fail +r-operator+ c))
              ((= *dep-qual* 1))
              ((= q 0) (lookup-name (leaf-sym c) c))
              (t (lookup-qualified q (leaf-sym c) c)))
        q)
      (progn (lookup-name (leaf-sym n) n) 0)))

(defun id-sym (n)
  "the last name of the qualified name or leaf N, 0 when it is no identifier"
  (declare (type (unsigned-byte 32) n))
  (let ((c (if (= (nk n) +n-qid+) (kid n (qid-last n)) n)))
    (declare (type (unsigned-byte 32) c))
    (if (= (leaf-tk c) +k-ident+) (leaf-sym c) 0)))

(defun id-targs (n)
  "the template argument list of the last name of N, or 0"
  (declare (type (unsigned-byte 32) n))
  (let ((c (if (= (nk n) +n-qid+) (last-kid n) 0)))
    (declare (type (unsigned-byte 32) c))
    (if (= (nk c) +n-targs+) c 0)))
