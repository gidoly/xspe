;;;; pt.lisp - page tables: a table's format as data, and its walk and its changes in the fine or the sparse form.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine describes the format of its page tables as data, and core
;;;; makes the walk and the changes from it (the maintainer's C3; the
;;;; maintainer chose these macros in core, lowered by ctil as it is, with
;;;; the checks as transpile-time errors):
;;;;
;;;;   (defptentry NAME (FIELD HI LO [CLASS] &key page shift denies when set default on values) ...)
;;;;       the bits of one entry: each field's bits (LSB-0) and named values
;;;;   (defptfmt NAME &key like va-bits entry-bytes order page-sizes levels classes faults walk-order
;;;;                       perm-rule sparse-attrs)
;;;;       the levels (two so far), the index bits of each level for each
;;;;       page size, the entry of each level, and a class for each field
;;;;       (CLASSES overlays the entries' fields: a generated entry gets its
;;;;       classes here). FAULTS :recoverable says that the format's
;;;;       not-present fault is part of the architecture (the i486's #PF):
;;;;       the sparse form keeps it. Without it a fault is the device's
;;;;       (the GMMU's): the sparse form has none.
;;;;   (defpt NAME &key format storage root bounds form fault miss full on-change target tlb-bits)
;;;;       one table. FORMAT is a format, or a list of formats of which the
;;;;       table takes one at run time (the GMMU's two big page sizes:
;;;;       PT-SET-LAYOUT, as A64 takes its granule from TCR). STORAGE is
;;;;       (:arena): the emulator writes the entries (PT-MAP and the other
;;;;       changes), or (:bus PREFIX [BITS]): the guest writes them in its
;;;;       memory, read through PREFIX-read32 / -read64 (and written back
;;;;       for the :hw bits), ROOT the form of the root table's address.
;;;;       BOUNDS (:cover BYTES [:leaf-bits B]): the most bytes of the
;;;;       address space that the table maps at one time; the build sizes
;;;;       each arena from it, and nothing comes into existence at run
;;;;       time. FORM :fine or :sparse, a build constant (default
;;;;       (pt-build-form 'NAME)). TARGET where PT-READ and PT-WRITE go:
;;;;       (:wide BITS), (:flat) or (:bus PREFIX).
;;;;
;;;; The classes of a field:
;;;;   :present   the entry is there when the field is not 0 (:page: of
;;;;              which page size's table, in a dual entry); :set the value
;;;;              that the changes write
;;;;   :next      the next level's table address >> :shift (:page as above)
;;;;   :target    the page's address >> :shift
;;;;   :perm      a permission: it denies the accesses :denies (of :read
;;;;              :write :exec :user) when it is :when (default 1). A
;;;;              denial at any level denies; :perm-rule (a function
;;;;              (rule access deny-mask) -> true when denied) for a rule
;;;;              that bits cannot say (the i486's CR0.WP)
;;;;   :attr      data for the device (the GMMU's kind); :default
;;;;   :hw        a bit the walk sets: :on :walk (each level) or :write
;;;;   :reserved  must be 0
;;;;
;;;; The accesses (both forms):
;;;;   (pt-translate T va access) -> the target address, or the hook's value
;;;;   (pt-read T n va [order] [access]), (pt-write T n va v [order] [access])
;;;;   (pt-span T va max access) -> one u128: the bytes from VA, at most MAX,
;;;;       whose pages are allowed and contiguous in the target, in the high
;;;;       64 bits, and VA's target in the low 64 bits; 0 when VA's page is
;;;;       not mapped or not allowed (no hook)
;;;;   (pt-entry T va) -> the leaf entry of VA's page, 0 when none
;;;;   (pt-field T entry 'NAME) -> a field of an entry
;;;; The changes, only on (:arena):
;;;;   (pt-map T va pa size &key attrs perms page) -> 1, or 0 when the arena
;;;;       is full (refused, counted: (pt-full-count T), FULL called once)
;;;;   (pt-unmap T va size &key only-target)  only the pages that still show
;;;;       ONLY-TARGET + (page - va) when given
;;;;   (pt-protect T va size &key attrs perms)
;;;;   (pt-reset T), (pt-set-layout T k) -> 1, or 0 when the table is not
;;;;       empty, (pt-layout T)
;;;; and on (:bus ...): (pt-invalidate T [va]).
;;;;
;;;; The fine form keeps the format's real words: each level read, each
;;;; permission checked, the :hw bits set, the FAULT hook called with
;;;; (va access level reason) when the walk fails. On an arena, a :next
;;;; field holds the table's place in the arena of its page size, at a
;;;; multiple of the table's bytes. Eligible fine arena tables (uniform
;;;; small-page size >= 16 B, key <= 32 bits, no :perm-rule, no :hw
;;;; writeback fields, and packed entry fitting in 64 bits) also carry a
;;;; packed 1024-entry (clamped to 2^kb) single-word L1 software TLB
;;;; caching generation, high VA tag, in-place physical small-page base,
;;;; and the 4-bit effective deny mask (root OR leaf), with inline fast
;;;; paths on PT-TRANSLATE, PT-READ, PT-WRITE and single-page PT-SPAN,
;;;; falling back to the full walk on miss or denial so FAULT hooks see
;;;; the exact level and reason, with selective per-slot invalidation and
;;;; O(1) generation-tagged flushes on mutations. The sparse form is an
;;;; index by the small page's number (a u32: a key of more bits is
;;;; refused): a directory of u16 (0 none, else 1 + a chunk) over chunks
;;;; of 2^leaf-bits u64 entries, from a fixed arena with a free list. An
;;;; entry: bit 0 present, the bits up to the small page's a run hint (how
;;;; many entries after it in its chunk are present and contiguous in the
;;;; target, saturating), the target page up to bit 55, and bits 56 to 63
;;;; the format's :sparse-attrs packed. A big page is kept as its small
;;;; pages. Each sparse table carries a 1024-entry (clamped to 2^kb) L1
;;;; software TLB in front of DIR/LEAF with an XOR-shift index that keeps
;;;; contiguous regions and power-of-2 strides conflict-free, generation-
;;;; tagged O(1) full flushes, selective per-slot invalidation for small
;;;; range updates, and an inline fast path with out-of-line miss handling
;;;; (also used inline by single-page PT-SPAN and warm-filled by SPAN). Whenever the tag, target PFN,
;;;; sparse-attrs and at least one generation bit fit in 64 bits (every
;;;; 32..44-bit format), each TLB slot is a single packed u64 word, so
;;;; concurrent readers and miss fills never observe torn tag/target pairs.
;;;; The sparse form checks no permission, sets no :hw bit, and has
;;;; no fault, except the not-present fault of a :recoverable format; else
;;;; the MISS hook (va access) gives the value. On a (:bus ...) table the
;;;; index is a cache of the guest's table, filled by a walk on a miss and
;;;; emptied by PT-INVALIDATE (and when the arena is full, as a TLB does).
;;;;
;;;; The build chooses the form: the switch pt-sparse (on in hle) and the
;;;; exceptions of XSPE_PT_FORMS, in the build model's :pt-forms
;;;; (cmake/switch.cmake). A test with no build model gets :fine.

(in-package :core)

(defconstant +pt-read+ 1)
(defconstant +pt-write+ 2)
(defconstant +pt-exec+ 4)
(defconstant +pt-user+ 8)
(defconstant +pt-not-present+ 1)
(defconstant +pt-denied+ 2)
(defconstant +pt-reserved+ 3)
(defconstant +pt-size+ 4)

;;; ---- the descriptions, at transpile time -------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *pt-entries* (make-hash-table :test 'eq) "entry name -> its fields (plists)")
  (defvar *pt-formats* (make-hash-table :test 'eq) "format name -> its plist")
  (defvar *pt-tables* (make-hash-table :test 'eq) "table name -> its plist")
  (defvar *pt-arena-bytes* 0 "the bytes of the arenas of the tables declared so far")
  (defvar *pt-classes* '(:present :next :target :perm :attr :hw :reserved))

  (defun pt-access-mask (who accesses)
    (let ((m 0))
      (dolist (a accesses m)
        (setq m (logior m (case a (:read 1) (:write 2) (:exec 4) (:user 8)
                            (t (error "~A: ~S is not an access (:read :write :exec :user)" who a))))))))

  (defun pt-name= (a b) (string= (symbol-name a) (symbol-name b)))

  (defun pt-parse-field (entry spec)
    (let ((name (first spec)) (hi (second spec)) (lo (third spec)) (rest (cdddr spec)) (class nil))
      (unless (and (symbolp name) (integerp hi) (integerp lo) (<= 0 lo) (<= lo hi))
        (error "DEFPTENTRY ~S: the field ~S needs a name and its bits HI LO, HI >= LO >= 0" entry spec))
      (when (and rest (member (car rest) *pt-classes*))
        (setq class (car rest) rest (cdr rest)))
      (list* :name name :hi hi :lo lo :class class rest)))

  (defun pt-width (f) (+ (- (getf f :hi) (getf f :lo)) 1))
  (defun pt-mask (f) (ash (- (ash 1 (pt-width f)) 1) (getf f :lo)))

  (defun pt-value (f v)
    "V (an integer or one of F's named values) as an integer"
    (cond ((integerp v) v)
          ((keywordp v) (let ((x (assoc v (getf f :values))))
                          (if x (second x) (error "the page table field ~S has no value ~S" (getf f :name) v))))
          (t (error "the page table field ~S: ~S is not a value" (getf f :name) v))))

  (defun pt-merge-classes (who entry fields overlay)
    (dolist (o overlay)
      (unless (find-if (lambda (f) (pt-name= (getf f :name) (car o))) fields)
        (error "~A: the entry ~S has no field ~S" who entry (car o)))
      (unless (member (second o) *pt-classes*)
        (error "~A: ~S is not a class of a field (~S)" who (second o) *pt-classes*)))
    (mapcar (lambda (f)
              (let ((o (find-if (lambda (x) (pt-name= (car x) (getf f :name))) overlay)))
                (cond (o (list* :class (second o) (append (cddr o) f)))
                      ((getf f :class) f)
                      (t (list* :class :attr f)))))
            fields))

  (defun pt-fields-check (who entry fields bits)
    "the ptfield checks: each field inside the entry, no two fields over the same bit"
    (dolist (f fields)
      (when (>= (getf f :hi) bits)
        (error "~A: the field ~S of the entry ~S ends at bit ~D, past the entry's ~D bits"
               who (getf f :name) entry (getf f :hi) bits)))
    (loop for tail on fields
          do (let ((f (car tail)))
               (dolist (g (cdr tail))
                 (when (and (<= (getf f :lo) (getf g :hi)) (<= (getf g :lo) (getf f :hi)))
                   (error "~A: the fields ~S and ~S of the entry ~S are over the same bits"
                          who (getf f :name) (getf g :name) entry))))))

  (defun pt-find (fields class &optional page)
    (find-if (lambda (f) (and (eq (getf f :class) class)
                              (or (null page) (null (getf f :page)) (eq (getf f :page) page))))
             fields))

  (defun pt-find-all (fields class &optional page)
    (remove-if-not (lambda (f) (and (eq (getf f :class) class)
                                    (or (null page) (null (getf f :page)) (eq (getf f :page) page))))
                   fields))

  (defun pt-field-named (fields name)
    (find-if (lambda (f) (pt-name= (getf f :name) name)) fields))

  (defun pt-make-format (name args)
    (let* ((who (format nil "DEFPTFMT ~S" name))
           (like (getf args :like))
           (a (if like (append args (getf (pt-format like) :args)) args))
           (va-bits (getf a :va-bits)) (eb (getf a :entry-bytes)) (pages (getf a :page-sizes))
           (faults (getf a :faults)) (levels nil))
      (unless (and (integerp va-bits) (<= 1 va-bits) (<= va-bits 64)) (error "~A: :va-bits ~S" who va-bits))
      (unless (member eb '(4 8)) (error "~A: :entry-bytes ~S, not 4 or 8" who eb))
      (unless (and pages (<= (length pages) 2))
        (error "~A: one or two :page-sizes, not ~S" who pages))
      (unless (member faults '(nil :recoverable)) (error "~A: :faults ~S, not nil or :recoverable" who faults))
      (unless (= (length (getf a :levels)) 2)
        (error "~A: ~D levels: a format has two levels so far" who (length (getf a :levels))))
      (dolist (l (getf a :levels))
        (let* ((lname (first l)) (ename (getf (cdr l) :entry)) (ix (getf (cdr l) :index))
               (raw (or (gethash ename *pt-entries*) (error "~A: no entry ~S (DEFPTENTRY)" who ename)))
               (fields (pt-merge-classes who ename raw (cdr (assoc ename (getf a :classes)))))
               (index (if (integerp (first ix))
                          (mapcar (lambda (p) (list (first p) (first ix) (second ix))) pages)
                          ix)))
          (pt-fields-check who ename fields (* 8 eb))
          (dolist (p pages)
            (unless (assoc (first p) index)
              (error "~A: the level ~S has no index for ~S pages" who lname (first p))))
          (setq levels (append levels (list (list :name lname :entry ename :fields fields :index index))))))
      (let ((ix0 (getf (first levels) :index)))
        (dolist (x (rest ix0))
          (unless (equal (cdr x) (cdr (first ix0)))
            (error "~A: the first level's index differs between ~S and ~S pages" who (car (first ix0)) (car x)))))
      ;; ptgap: for each page size, the levels' index bits from the top bit of the address down to the page
      (dolist (p pages)
        (let ((want (- va-bits 1)))
          (dolist (l levels)
            (let ((ix (cdr (assoc (first p) (getf l :index)))))
              (unless (= (first ix) want)
                (error "~A: the index of the level ~S for ~S pages starts at bit ~D, not at bit ~D: the index bits have a gap or an overlap"
                       who (getf l :name) (first p) (first ix) want))
              (setq want (- (second ix) 1))))
          (unless (= want (- (second p) 1))
            (error "~A: the index bits for ~S pages stop at bit ~D, not at bit ~D of the page: a gap or an overlap"
                   who (first p) (+ want 1) (second p)))))
      (let ((top (getf (first levels) :fields)) (leaf (getf (second levels) :fields)))
        (dolist (p pages)
          (unless (pt-find top :next (first p)) (error "~A: the first level has no :next field for ~S pages" who (first p)))
          (unless (pt-find top :present (first p))
            (error "~A: the first level has no :present field for ~S pages" who (first p))))
        (unless (pt-find leaf :present) (error "~A: the leaf has no :present field" who))
        (unless (pt-find leaf :target) (error "~A: the leaf has no :target field" who))
        (let ((bits 0))
          (dolist (n (getf a :sparse-attrs))
            (let ((f (pt-field-named leaf n)))
              (unless (and f (eq (getf f :class) :attr))
                (error "~A: the :sparse-attrs ~S is not an :attr field of the leaf" who n))
              (setq bits (+ bits (pt-width f)))))
          (when (> bits 8) (error "~A: the :sparse-attrs need ~D bits; the sparse entry has 8" who bits))))
      (list :name name :args a :va-bits va-bits :eb eb :order (getf a :order :le) :pages pages :faults faults
            :walk-order (or (getf a :walk-order)
                            (mapcar #'first (sort (copy-list pages) (lambda (x y) (> (second x) (second y))))))
            :perm-rule (getf a :perm-rule) :sparse-attrs (getf a :sparse-attrs) :levels levels)))

  (defun pt-format (n) (or (gethash n *pt-formats*) (error "no page table format ~S (DEFPTFMT)" n)))
  (defun pt-table (n) (or (gethash n *pt-tables*) (error "no page table ~S (DEFPT)" n)))

  (defun pt-page-bits (f page) (second (assoc page (getf f :pages))))
  (defun pt-small (f) (first (first (sort (copy-list (getf f :pages)) (lambda (x y) (< (second x) (second y)))))))
  (defun pt-big (f) (and (= (length (getf f :pages)) 2)
                         (first (first (sort (copy-list (getf f :pages)) (lambda (x y) (> (second x) (second y))))))))
  (defun pt-top (f) (getf (first (getf f :levels)) :fields))
  (defun pt-leaf (f) (getf (second (getf f :levels)) :fields))
  (defun pt-ix (f level page) (cdr (assoc page (getf (nth level (getf f :levels)) :index))))
  (defun pt-ix-bits (f level page) (let ((ix (pt-ix f level page))) (+ (- (first ix) (second ix)) 1)))
  (defun pt-utype (f) `(unsigned-byte ,(* 8 (getf f :eb))))
  (defun pt-log2 (n) (- (integer-length n) 1))

  (defun pt-join (parts)
    (let ((s ""))
      (dolist (p parts s)
        (setq s (if (string= s "") (format nil "~A" p) (format nil "~A-~A" s p))))))
  (defun pt-sym (tbl &rest parts)
    (intern (format nil "~A-PT-~A" (symbol-name tbl) (pt-join parts)) (symbol-package tbl)))
  (defun pt-var (tbl &rest parts)
    (intern (format nil "*~A-PT-~A*" (symbol-name tbl) (pt-join parts)) (symbol-package tbl)))

  ;; field forms
  (defun pt-get (f e) `(ldb (byte ,(pt-width f) ,(getf f :lo)) ,e))
  (defun pt-put (f v)
    (if (integerp v)
        (ash (ldb (byte (pt-width f) 0) v) (getf f :lo))
        `(ash (ldb (byte ,(pt-width f) 0) ,v) ,(getf f :lo))))
  (defun pt-index (f level page va) (let ((ix (pt-ix f level page))) `(ldb (byte ,(pt-ix-bits f level page) ,(second ix)) ,va)))

  (defun pt-const (form)
    "FORM's value when it is a constant made of integers, constants and LOGIOR, else NIL"
    (cond ((integerp form) form)
          ((and (symbolp form) form (not (keywordp form)) (constantp form)) (let ((v (symbol-value form))) (and (integerp v) v)))
          ((and (consp form) (eq (car form) 'logior))
           (let ((vs (mapcar #'pt-const (cdr form))))
             (and (every #'integerp vs) (apply #'logior vs))))
          (t nil)))

  (defun pt-form-of (tb) (getf tb :form))
  (defun pt-arena-p (tb) (eq (first (getf tb :storage)) :arena))
  (defun pt-formats (tb) (mapcar #'pt-format (getf tb :formats)))

  (defun pt-default-form (name)
    "the build's form of table NAME: its XSPE_PT_FORMS entry, else the pt-sparse switch"
    (let ((o (find-if (lambda (x) (string-equal (symbol-name (car x)) (symbol-name name)))
                      (getf (find-model 'build nil) :pt-forms))))
      (cond (o (cdr o))
            ((member :pt-sparse (getf (find-model 'build nil) :features)) :sparse)
            (t :fine))))

  (defun pt-forms-check ()
    "every table that the build's :pt-forms names has a DEFPT, with :fine or :sparse"
    (dolist (o (getf (find-model 'build nil) :pt-forms))
      (unless (member (cdr o) '(:fine :sparse))
        (error "XSPE_PT_FORMS: the table ~A takes ~S, not fine or sparse" (car o) (cdr o)))
      (let ((found nil))
        (maphash (lambda (k v) (declare (ignore v)) (when (string-equal (symbol-name k) (symbol-name (car o))) (setq found t)))
                 *pt-tables*)
        (unless found
          (error "XSPE_PT_FORMS names the table ~A, which no DEFPT declares" (car o))))))

  (defun pt-no-bus (tb what)
    (unless (pt-arena-p tb)
      (error "~A on the page table ~S, whose storage is ~S: the guest writes its own tables"
             what (getf tb :name) (getf tb :storage)))))

(defmacro defptentry (name &rest fields)
  "the fields of an entry: (FIELD HI LO [CLASS] &key ...), see the header"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (gethash ',name *pt-entries*) (mapcar (lambda (f) (pt-parse-field ',name f)) ',fields))
     ',name))

(defmacro defptfmt (name &rest args)
  "a page table format, see the header"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (gethash ',name *pt-formats*) (pt-make-format ',name ',args))
     ',name))

(defmacro pt-build-form (name)
  "the build's form of the table NAME: :fine or :sparse"
  (pt-default-form (if (and (consp name) (eq (car name) 'quote)) (second name) name)))

;;; ---- the forms of an access ---------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pt-bus-fn (tb dir)
    (let ((p (second (getf tb :storage))) (eb (getf (first (pt-formats tb)) :eb)))
      (intern (format nil "~A-~A~D" (symbol-name p) dir (* 8 eb)) (symbol-package p))))
  (defun pt-bus-addr (tb form) `(wrap ,(or (third (getf tb :storage)) 64) ,form))

  (defun pt-root-ref (tb f i)
    "the place of root entry I"
    (if (pt-arena-p tb)
        `(aref ,(pt-var (getf tb :name) "ROOT") ,i)
        (pt-bus-addr tb `(+ ,(getf tb :root) (* ,i ,(getf f :eb))))))

  (defun pt-leaf-ref (tb f page r j)
    "the place of entry J of the PAGE table that root entry R names"
    (let ((nf (pt-find (pt-top f) :next page)))
      (if (pt-arena-p tb)
          `(aref ,(pt-var (getf tb :name) "TAB" page)
                 (+ (ash (- (ash ,(pt-get nf r) ,(getf nf :shift 0)) ,(getf tb :arena-base))
                         ,(- (pt-log2 (getf f :eb))))
                    ,j))
          (pt-bus-addr tb `(+ (ash ,(pt-get nf r) ,(getf nf :shift 0)) (* ,j ,(getf f :eb)))))))

  (defun pt-load (tb place) (if (pt-arena-p tb) place `(,(pt-bus-fn tb "READ") ,place)))
  (defun pt-store (tb place v) (if (pt-arena-p tb) `(setf ,place ,v) `(,(pt-bus-fn tb "WRITE") ,place ,v)))

  (defun pt-deny-form (f page r e access)
    "the mask of the accesses that the permissions of root entry R and leaf entry E deny (a form), or 0"
    (let ((terms nil) (ca (and (null (getf f :perm-rule)) (pt-const access))))
      (dolist (x (list (cons r (pt-find-all (pt-top f) :perm page)) (cons e (pt-find-all (pt-leaf f) :perm))))
        (dolist (g (cdr x))
          (let ((m (pt-access-mask (format nil "the field ~S" (getf g :name)) (getf g :denies))))
            (when (or (null ca) (/= (logand m ca) 0))
              (push `(if (= ,(pt-get g (car x)) ,(getf g :when 1)) ,m 0) terms)))))
      (if terms `(logior ,@terms) 0)))

  (defun pt-walk-form (tb f va access ok fail &key (checks t) tlb-fill)
    "the fine walk of format F: OK (pa e page) and FAIL (level reason) give the forms of the results;
     when TLB-FILL (pa-var deny-var) is given, computes the full 4-bit deny mask and calls TLB-FILL on hit"
    (let* ((blk (gensym "WALK")) (r (gensym "R")) (e (gensym "E")) (i0 (gensym "I")) (i1 (gensym "J"))
           (u (pt-utype f)) (pages (getf f :walk-order)) (leaf (pt-leaf f))
           (pres (pt-find leaf :present)) (tgt (pt-find leaf :target))
           (ca (pt-const access)) (wr (if ca (/= (logand ca +pt-write+) 0) `(/= (logand ,access ,+pt-write+) 0))))
      `(block ,blk
         (let* ((,i0 ,(pt-index f 0 (first pages) va))
                (,r ,(pt-load tb (pt-root-ref tb f i0))))
           (declare (type u32 ,i0) (type ,u ,r))
           ,@(loop for p in pages
                   collect
                   (let* ((deny (if checks (pt-deny-form f p r e (if tlb-fill nil access)) 0))
                          (dv (and tlb-fill (not (eql deny 0)) (gensym "DENY")))
                          (pav (and tlb-fill (gensym "PA")))
                          (walk-hw (and checks (append (pt-find-all (pt-top f) :hw p))))
                          (leaf-hw (and checks (pt-find-all leaf :hw)))
                          (pa `(+ (ash ,(pt-get tgt e) ,(getf tgt :shift 0))
                                  (ldb (byte ,(pt-page-bits f p) 0) ,va))))
                     `(when (/= ,(pt-get (pt-find (pt-top f) :present p) r) 0)
                        (let* ((,i1 ,(pt-index f 1 p va))
                               (,e ,(pt-load tb (pt-leaf-ref tb f p r i1))))
                          (declare (type u32 ,i1) (type ,u ,e))
                          (when (/= ,(pt-get pres e) 0)
                            ,@(let ((rv (and checks (append (pt-find-all (pt-top f) :reserved p) (pt-find-all leaf :reserved)))))
                                (when rv
                                  `((when (or ,@(mapcar (lambda (g) `(/= ,(pt-get g (if (member g leaf) e r)) 0)) rv))
                                      (return-from ,blk ,(funcall fail 1 '+pt-reserved+))))))
                            ,@(if dv
                                  `((let ((,dv ,deny))
                                      (declare (type u8 ,dv))
                                      (when (/= (logand ,access ,dv) 0)
                                        (return-from ,blk ,(funcall fail 1 '+pt-denied+)))
                                      (let ((,pav ,pa))
                                        (declare (type u64 ,pav))
                                        ,(funcall tlb-fill pav dv)
                                        (return-from ,blk ,(funcall ok pav e p)))))
                                  `(,@(unless (eql deny 0)
                                        `((when ,(if (getf f :perm-rule)
                                                     `(,(getf f :perm-rule) ,access ,deny)
                                                     `(/= (logand ,access ,deny) 0))
                                            (return-from ,blk ,(funcall fail 1 '+pt-denied+)))))
                                    ,@(when walk-hw
                                        (let ((m (reduce #'logior (mapcar #'pt-mask walk-hw) :initial-value 0)))
                                          `((when (/= (logand ,r ,m) ,m)
                                              ,(pt-store tb (pt-root-ref tb f i0) `(logior ,r ,m))))))
                                    ,@(when leaf-hw
                                        (let ((mw (reduce #'logior (mapcar #'pt-mask (remove-if-not (lambda (g) (eq (getf g :on) :walk)) leaf-hw)) :initial-value 0))
                                              (mx (reduce #'logior (mapcar #'pt-mask (remove-if-not (lambda (g) (eq (getf g :on) :write)) leaf-hw)) :initial-value 0)))
                                          `((let ((m (logior ,mw (if ,wr ,mx 0))))
                                              (declare (type ,u m))
                                              (when (/= (logand ,e m) m)
                                                ,(pt-store tb (pt-leaf-ref tb f p r i1) `(logior ,e m)))))))
                                    ,@(if tlb-fill
                                          `((let ((,pav ,pa))
                                              (declare (type u64 ,pav))
                                              ,(funcall tlb-fill pav 0)
                                              (return-from ,blk ,(funcall ok pav e p))))
                                          `((return-from ,blk ,(funcall ok pa e p)))))))))))
           ,(funcall fail
                     (let ((ps (mapcar (lambda (p) `(/= ,(pt-get (pt-find (pt-top f) :present p) r) 0)) pages)))
                       `(if (or ,@ps) 1 0))
                     '+pt-not-present+)))))

  (defun pt-layouts (tb fn)
    "FN's form for each format of the table, chosen by the layout at run time when there are more"
    (let ((fs (pt-formats tb)))
      (if (= (length fs) 1)
          (funcall fn (first fs) 0)
          `(case ,(pt-var (getf tb :name) "LAYOUT")
             ,@(loop for f in fs for k from 0
                     collect `(,(if (= k (- (length fs) 1)) t k) ,(funcall fn f k)))))))

  ;; the sparse entry
  (defun pt-sbits (tb) (let ((f (first (pt-formats tb)))) (pt-page-bits f (pt-small f))))
  (defun pt-kbits (tb) (let ((f (first (pt-formats tb)))) (- (getf f :va-bits) (pt-sbits tb))))
  (defun pt-tmask (tb) (logand (ash (- (ash 1 64) 1) (pt-sbits tb)) #x00FFFFFFFFFFFFFF (- (ash 1 64) 1)))
  (defun pt-hmask (tb) (- (ash 1 (pt-sbits tb)) 2))

  (defconstant +pt-tlb-max-bits+ 10
    "default index bits for L1 software TLBs on < 36-bit VA formats (2^10 = 1024 entries = 8 KiB packed)")
  (defconstant +pt-tlb-wide-va-bits+ 36
    "minimum format :va-bits that automatically derives a wider L1 software TLB")
  (defconstant +pt-tlb-wide-bits+ 14
    "default index bits for L1 software TLBs on >= 36-bit VA formats (2^14 = 16384 entries = 128 KiB packed)")

  (defun pt-tlb-bits (tb)
    "index bits T of TB's L1 software TLB: explicit :tlb-bits when declared, else derived from
     the format's :va-bits (>= 36 -> 14, else 10), clamped to kb"
    (let* ((f (first (pt-formats tb)))
           (base (or (getf tb :tlb-bits)
                     (if (>= (getf f :va-bits) +pt-tlb-wide-va-bits+)
                         +pt-tlb-wide-bits+
                         +pt-tlb-max-bits+))))
      (min base (pt-kbits tb))))

  (defun pt-sparse-attr-layout (tb)
    "((field . bit) ...): where each kept attribute sits in a sparse entry"
    (let* ((f (first (pt-formats tb))) (pos 56) (out nil))
      (dolist (n (getf f :sparse-attrs) (reverse out))
        (let ((g (pt-field-named (pt-leaf f) n)))
          (push (cons g pos) out)
          (setq pos (+ pos (pt-width g)))))))

  (defun pt-sparse-attr-bits (tb)
    (let ((bits 0))
      (dolist (x (pt-sparse-attr-layout tb) bits)
        (setq bits (+ bits (pt-width (car x)))))))

  (defun pt-fmt-pa-bits (tb)
    "maximum target address bits declared by TB's format leaf :target field, capped at 56"
    (let* ((f (first (pt-formats tb))) (tgt (pt-find (pt-leaf f) :target)))
      (min 56 (+ (pt-width tgt) (getf tgt :shift 0)))))

  (defun pt-tlb-spec (tb)
    "compile-time layout of TB's :sparse L1 software TLB.
     When the single-word packed entry fits in 64 bits (:packed t):
       bits [63 .. tag-shift + tag-bits]     generation counter (1 .. gen-max; 0 = empty slot)
       bits [tag-shift + tag-bits - 1 .. ts] high virtual page tag (k >> T)
       bits [tag-shift - 1 .. sb]            physical page address in place (zero shift on hit)
       bits [attr-bits - 1 .. 0]             packed :sparse-attrs (when attr-bits > 0)
     Otherwise (:packed nil): generation-tagged 2-word fallback (*TLB-KEY* + *TLB-VAL*)."
    (let* ((tbits (pt-tlb-bits tb))
           (size (ash 1 tbits))
           (mask (- size 1))
           (kb (pt-kbits tb))
           (sb (pt-sbits tb))
           (tag-bits (- kb tbits))
           (pa-bits (pt-fmt-pa-bits tb))
           (attr-bits (pt-sparse-attr-bits tb))
           (tag-shift (max sb pa-bits))
           (free-top (- 64 (+ tag-shift tag-bits))))
      (if (and (>= free-top 1) (<= attr-bits sb))
          (let* ((gen-bits (min free-top 32))
                 (gen-max (- (ash 1 gen-bits) 1))
                 (pa-mask (logand (- (ash 1 tag-shift) 1) (lognot (- (ash 1 sb) 1)))))
            (list :packed t :bits tbits :size size :mask mask
                  :tag-bits tag-bits :tag-shift tag-shift
                  :gen-bits gen-bits :gen-max gen-max
                  :pa-mask pa-mask :attr-bits attr-bits))
          (list :packed nil :bits tbits :size size :mask mask
                :tag-bits kb :tag-shift 0
                :gen-bits 32 :gen-max #xFFFFFFFF
                :pa-mask (pt-tmask tb) :attr-bits attr-bits))))

  (defun pt-tlb-idx-form (spec k)
    "XOR-folded TLB slot index for page key K (u32): bijective in the low T bits for any fixed
     high bits (K >> T), keeping contiguous 2^T-page regions conflict-free while spreading
     power-of-2 strides (4 MiB, 16 MiB, 256 MiB, 4 GiB) across the full table without multiplies"
    (let* ((tbits (getf spec :bits)) (mask (getf spec :mask)) (tag-bits (getf spec :tag-bits))
           (half (ash tbits -1)) (rest (- tbits half)))
      (cond ((<= tag-bits 0) `(logand ,k ,mask))
            ((< tbits 2) `(logand (logxor ,k (ash ,k ,(- tbits))) ,mask))
            (t (let ((hi (gensym "HI")))
                 `(let ((,hi (ash ,k ,(- tbits))))
                    (declare (type u32 ,hi))
                    (logand (logxor ,k ,hi (wrap 32 (ash ,hi ,half)) (ash ,hi ,(- rest))) ,mask)))))))

  (defun pt-tlb-store-form (tb spec tlb-arr tlb-val gen-var key-var e-var)
    "store a present leaf entry E-VAR for KEY-VAR into TB's L1 software TLB under pre-shifted generation GEN-VAR"
    (if (getf spec :packed)
        (let* ((pa-mask (getf spec :pa-mask))
               (overflow-mask (logand (pt-tmask tb) (lognot pa-mask)))
               (tag-bits (getf spec :tag-bits))
               (tag-shift (getf spec :tag-shift))
               (tbits (getf spec :bits))
               (attr-bits (getf spec :attr-bits))
               (tag-expr (if (> tag-bits 0)
                             `(logior ,gen-var (ash ,key-var ,(- tbits)))
                             gen-var))
               (val-expr `(logior (wrap 64 (ash ,tag-expr ,tag-shift))
                                  (logand ,e-var ,pa-mask)
                                  ,@(when (> attr-bits 0) `((ldb (byte ,attr-bits 56) ,e-var))))))
          (if (= overflow-mask 0)
              `(setf (aref ,tlb-arr ,(pt-tlb-idx-form spec key-var)) ,val-expr)
              `(when (= (logand ,e-var ,overflow-mask) 0)
                 (setf (aref ,tlb-arr ,(pt-tlb-idx-form spec key-var)) ,val-expr))))
        (let ((idx (gensym "IDX")))
          `(let ((,idx ,(pt-tlb-idx-form spec key-var)))
             (declare (type u32 ,idx))
             (setf (aref ,tlb-arr ,idx) 0)
             (setf (aref ,tlb-val ,idx) ,e-var)
             (setf (aref ,tlb-arr ,idx) (logior ,gen-var ,key-var))))))

  (defun pt-sparse-lookup-form (tb va access ok miss)
    "the sparse lookup: inline single-word packed L1 software TLB fast path with out-of-line
     TLB-MISS cold path; OK (pa e) on present, MISS on miss"
    (let* ((name (getf tb :name)) (spec (pt-tlb-spec tb)) (sb (pt-sbits tb)) (kb (pt-kbits tb))
           (k (gensym "KEY")) (idx (gensym "IDX")) (want (gensym "WANT")) (e (gensym "E"))
           (tlb-gen (pt-var name "TLB-GEN")))
      (declare (ignore access))
      (if (getf spec :packed)
          (let* ((w (gensym "W")) (tlb (pt-var name "TLB"))
                 (tbits (getf spec :bits)) (tag-bits (getf spec :tag-bits))
                 (tag-shift (getf spec :tag-shift)) (pa-mask (getf spec :pa-mask))
                 (attr-bits (getf spec :attr-bits)))
            `(let* ((,k (ldb (byte ,kb ,sb) ,va))
                    (,idx ,(pt-tlb-idx-form spec k))
                    (,w (aref ,tlb ,idx))
                    (,want ,(if (> tag-bits 0)
                                `(logior ,tlb-gen (ash ,k ,(- tbits)))
                                tlb-gen)))
               (declare (type u32 ,k ,idx) (type u64 ,w ,want))
               (if (= (ash ,w ,(- tag-shift)) ,want)
                   ,(funcall ok
                             `(logior (logand ,w ,pa-mask) (ldb (byte ,sb 0) ,va))
                             (if (> attr-bits 0)
                                 `(logior 1 (logand ,w ,pa-mask) (ash (ldb (byte ,attr-bits 0) ,w) 56))
                                 `(logior 1 (logand ,w ,pa-mask))))
                   (let ((,e (,(pt-sym name "TLB-MISS") ,k)))
                     (declare (type u64 ,e))
                     (if (/= (logand ,e 1) 0)
                         ,(funcall ok `(logior (logand ,e ,(pt-tmask tb)) (ldb (byte ,sb 0) ,va)) e)
                         ,miss)))))
          (let ((k1 (gensym "K1")) (v1 (gensym "V1"))
                (tlb-key (pt-var name "TLB-KEY")) (tlb-val (pt-var name "TLB-VAL")))
            `(let* ((,k (ldb (byte ,kb ,sb) ,va))
                    (,idx ,(pt-tlb-idx-form spec k))
                    (,want (logior ,tlb-gen ,k))
                    (,k1 (aref ,tlb-key ,idx))
                    (,e (if (= ,k1 ,want)
                            (let ((,v1 (aref ,tlb-val ,idx)))
                              (declare (type u64 ,v1))
                              (if (= (aref ,tlb-key ,idx) ,want) ,v1 (,(pt-sym name "TLB-MISS") ,k)))
                            (,(pt-sym name "TLB-MISS") ,k))))
               (declare (type u32 ,k ,idx) (type u64 ,want ,k1 ,e))
               (if (/= (logand ,e 1) 0)
                   ,(funcall ok `(logior (logand ,e ,(pt-tmask tb)) (ldb (byte ,sb 0) ,va)) e)
                   ,miss))))))

  (defun pt-fine-tlb-spec (tb)
    "compile-time layout of TB's :fine :arena single-word packed L1 software TLB, or NIL when ineligible.
     Eligible iff TB is :fine and :arena-backed, all formats share small-page size sb >= 4, 0 < kb <= 32,
     no format has :perm-rule or :hw writeback fields, and the packed 64-bit entry fits:
       bits [63 .. tag-shift + tag-bits]     generation counter (1 .. gen-max; 0 = empty slot)
       bits [tag-shift + tag-bits - 1 .. ts] high virtual page tag (k >> T)
       bits [tag-shift - 1 .. sb]            physical small-page base in place (zero shift on hit)
       bits [3 .. 0]                         4-bit effective deny mask (root OR leaf)"
    (when (and (eq (pt-form-of tb) :fine) (pt-arena-p tb))
      (let* ((fs (pt-formats tb)) (f0 (first fs))
             (sb (pt-page-bits f0 (pt-small f0)))
             (kb (- (getf f0 :va-bits) sb)))
        (when (and (>= sb 4) (> kb 0) (<= kb 32)
                   (every (lambda (f)
                            (and (= (pt-page-bits f (pt-small f)) sb)
                                 (null (getf f :perm-rule))
                                 (null (pt-find-all (pt-top f) :hw))
                                 (null (pt-find-all (pt-leaf f) :hw))
                                 (notany (lambda (g) (getf g :on)) (pt-top f))
                                 (notany (lambda (g) (getf g :on)) (pt-leaf f))))
                          fs))
          (let* ((tbits (pt-tlb-bits tb))
                 (size (ash 1 tbits))
                 (mask (- size 1))
                 (tag-bits (- kb tbits))
                 (raw-pa-bits (reduce #'max
                                      (mapcar (lambda (f)
                                                (let ((tgt (pt-find (pt-leaf f) :target)))
                                                  (+ (pt-width tgt) (getf tgt :shift 0))))
                                              fs)))
                 (pa-bits (min 56 raw-pa-bits))
                 (tag-shift (max sb pa-bits))
                 (free-top (- 64 (+ tag-shift tag-bits))))
            (when (>= free-top 1)
              (let* ((gen-bits (min free-top 32))
                     (gen-max (- (ash 1 gen-bits) 1))
                     (pa-mask (logand (- (ash 1 tag-shift) 1) (lognot (- (ash 1 sb) 1))))
                     (overflow-mask (if (> raw-pa-bits tag-shift)
                                        (logand (lognot (- (ash 1 tag-shift) 1)) (- (ash 1 64) 1))
                                        0))
                     (has-perm (some (lambda (f)
                                       (or (pt-find-all (pt-top f) :perm)
                                           (pt-find-all (pt-leaf f) :perm)))
                                     fs)))
                (list :bits tbits :size size :mask mask
                      :tag-bits tag-bits :tag-shift tag-shift
                      :gen-bits gen-bits :gen-max gen-max
                      :pa-mask pa-mask :overflow-mask overflow-mask
                      :has-perm (if has-perm t nil)))))))))

  (defun pt-fine-tlb-store-form (spec tlb-arr idx-var want-var pa-var deny-var)
    "store resolved small-page base PA-VAR and 4-bit DENY-VAR into fine TLB slot IDX-VAR under WANT-VAR"
    (let* ((pa-mask (getf spec :pa-mask))
           (overflow-mask (getf spec :overflow-mask))
           (tag-shift (getf spec :tag-shift))
           (val-expr `(logior (wrap 64 (ash ,want-var ,tag-shift))
                              (logand ,pa-var ,pa-mask)
                              ,@(unless (eql deny-var 0) `(,deny-var)))))
      (if (= overflow-mask 0)
          `(setf (aref ,tlb-arr ,idx-var) ,val-expr)
          `(when (= (logand ,pa-var ,overflow-mask) 0)
             (setf (aref ,tlb-arr ,idx-var) ,val-expr)))))

  (defun pt-fine-tlb-lookup-form (tb spec va access ok miss)
    "inline packed L1 software TLB probe for an eligible :fine :arena table;
     calls OK (pa) on tag hit with zero permission denial, else MISS (idx want)"
    (let* ((name (getf tb :name)) (sb (pt-sbits tb)) (kb (pt-kbits tb))
           (tbits (getf spec :bits)) (tag-bits (getf spec :tag-bits))
           (tag-shift (getf spec :tag-shift)) (pa-mask (getf spec :pa-mask))
           (has-perm (getf spec :has-perm))
           (k (gensym "KEY")) (idx (gensym "IDX")) (w (gensym "W")) (want (gensym "WANT"))
           (tlb (pt-var name "TLB")) (tlb-gen (pt-var name "TLB-GEN")))
      `(let* ((,k (ldb (byte ,kb ,sb) ,va))
              (,idx ,(pt-tlb-idx-form spec k))
              (,w (aref ,tlb ,idx))
              (,want ,(if (> tag-bits 0)
                          `(logior ,tlb-gen (ash ,k ,(- tbits)))
                          tlb-gen)))
         (declare (type u32 ,k ,idx) (type u64 ,w ,want))
         (if ,(if has-perm
                  `(and (= (ash ,w ,(- tag-shift)) ,want)
                        (= (logand ,access (ldb (byte 4 0) ,w)) 0))
                  `(= (ash ,w ,(- tag-shift)) ,want))
             ,(funcall ok `(logior (logand ,w ,pa-mask) (ldb (byte ,sb 0) ,va)))
             ,(funcall miss idx want)))))

  (defun pt-sparse-tlb-hit-form (tb va ok miss)
    "inline L1 software TLB probe for a :sparse table without calling TLB-MISS;
     calls OK (pa) on hit, else MISS"
    (let* ((name (getf tb :name)) (spec (pt-tlb-spec tb)) (sb (pt-sbits tb)) (kb (pt-kbits tb))
           (k (gensym "KEY")) (idx (gensym "IDX")) (want (gensym "WANT"))
           (tlb-gen (pt-var name "TLB-GEN")))
      (if (getf spec :packed)
          (let* ((w (gensym "W")) (tlb (pt-var name "TLB"))
                 (tbits (getf spec :bits)) (tag-bits (getf spec :tag-bits))
                 (tag-shift (getf spec :tag-shift)) (pa-mask (getf spec :pa-mask)))
            `(let* ((,k (ldb (byte ,kb ,sb) ,va))
                    (,idx ,(pt-tlb-idx-form spec k))
                    (,w (aref ,tlb ,idx))
                    (,want ,(if (> tag-bits 0)
                                `(logior ,tlb-gen (ash ,k ,(- tbits)))
                                tlb-gen)))
               (declare (type u32 ,k ,idx) (type u64 ,w ,want))
               (if (= (ash ,w ,(- tag-shift)) ,want)
                   ,(funcall ok `(logior (logand ,w ,pa-mask) (ldb (byte ,sb 0) ,va)))
                   ,miss)))
          (let ((k1 (gensym "K1")) (v1 (gensym "V1"))
                (tlb-key (pt-var name "TLB-KEY")) (tlb-val (pt-var name "TLB-VAL")))
            `(let* ((,k (ldb (byte ,kb ,sb) ,va))
                    (,idx ,(pt-tlb-idx-form spec k))
                    (,want (logior ,tlb-gen ,k))
                    (,k1 (aref ,tlb-key ,idx)))
               (declare (type u32 ,k ,idx) (type u64 ,want ,k1))
               (if (= ,k1 ,want)
                   (let ((,v1 (aref ,tlb-val ,idx)))
                     (declare (type u64 ,v1))
                     (if (= (aref ,tlb-key ,idx) ,want)
                         ,(funcall ok `(logior (logand ,v1 ,(pt-tmask tb)) (ldb (byte ,sb 0) ,va)))
                         ,miss))
                   ,miss))))))

  (defun pt-access-form (tb va access ok fail)
    "an access through table TB in its form: OK (pa e) gives the result, FAIL (level reason) the result of a
     fault (in the sparse form of a format whose faults are not recoverable, the MISS hook's value instead)"
    (let* ((name (getf tb :name)) (f0 (first (pt-formats tb))))
      (if (eq (pt-form-of tb) :fine)
          (let ((spec (pt-fine-tlb-spec tb)))
            (if spec
                (pt-fine-tlb-lookup-form
                 tb spec va access
                 (lambda (pa) (funcall ok pa 0))
                 (lambda (idx want)
                   (pt-layouts tb (lambda (f k)
                                    (declare (ignore k))
                                    (pt-walk-form tb f va access
                                                  (lambda (pa e p) (declare (ignore p)) (funcall ok pa e))
                                                  fail
                                                  :tlb-fill (lambda (pav dv)
                                                              (pt-fine-tlb-store-form spec (pt-var name "TLB") idx want pav dv)))))))
                (pt-layouts tb (lambda (f k) (declare (ignore k)) (pt-walk-form tb f va access (lambda (pa e p) (declare (ignore p)) (funcall ok pa e)) fail)))))
          (let ((miss (if (getf f0 :faults) (funcall fail 1 '+pt-not-present+) (funcall fail nil nil))))
            (if (pt-arena-p tb)
                (pt-sparse-lookup-form tb va access ok miss)
                (let ((e2 (gensym "E")))
                  (pt-sparse-lookup-form
                   tb va access ok
                   `(let ((,e2 (,(pt-sym name "FILL") ,va)))
                      (declare (type u64 ,e2))
                      (if (/= (logand ,e2 1) 0)
                          ,(funcall ok `(logior (logand ,e2 ,(pt-tmask tb)) (ldb (byte ,(pt-sbits tb) 0) ,va)) e2)
                          ,(if (getf f0 :faults)
                               (funcall fail `(ldb (byte 4 4) ,(pt-var name "WHY")) `(ldb (byte 4 0) ,(pt-var name "WHY")))
                               (funcall fail nil nil)))))))))))

  (defun pt-hook-form (tb va access level reason)
    "the hook's call for a failed access: the FAULT hook, or (LEVEL nil) the MISS hook"
    (if level
        `(,(getf tb :fault) ,va ,access ,level ,reason)
        `(,(getf tb :miss) ,va ,access)))

  (defun pt-target-read (tb n pa order)
    (let ((tg (getf tb :target)))
      (ecase (first tg)
        (:wide `(wmem-read ,n (ldb (byte ,(second tg) 0) ,pa) ,order))
        (:flat `(mem-read ,n ,pa ,order))
        (:bus `(,(intern (format nil "~A-READ~D" (symbol-name (second tg)) n) (symbol-package (second tg))) ,pa)))))

  (defun pt-target-write (tb n pa v order)
    (let ((tg (getf tb :target)))
      (ecase (first tg)
        (:wide `(wmem-write ,n (ldb (byte ,(second tg) 0) ,pa) ,v ,order))
        (:flat `(mem-write ,n ,pa ,v ,order))
        (:bus `(,(intern (format nil "~A-WRITE~D" (symbol-name (second tg)) n) (symbol-package (second tg))) ,pa ,v)))))

  (defun pt-access-arg (access)
    "ACCESS as itself when constant, else NIL: the caller binds it"
    (let ((c (pt-const access))) (and c c))))

(defmacro pt-translate (tbl va access)
  (let* ((tb (pt-table tbl)) (v (gensym "VA")) (a (gensym "ACC")) (c (pt-access-arg access)) (ac (or c a)))
    `(let ((,v ,va) ,@(unless c `((,a ,access))))
       (declare (type u64 ,v) ,@(unless c `((type u8 ,a))))
       ,(pt-access-form tb v ac (lambda (pa e) (declare (ignore e)) pa)
                        (lambda (lv rs) (pt-hook-form tb v ac lv rs))))))

(defmacro pt-read (tbl n va &optional (order :le) (access '+pt-read+))
  (let* ((tb (pt-table tbl)) (v (gensym "VA")) (a (gensym "ACC")) (c (pt-access-arg access)) (ac (or c a)))
    `(let ((,v ,va) ,@(unless c `((,a ,access))))
       (declare (type u64 ,v) ,@(unless c `((type u8 ,a))))
       ,(pt-access-form tb v ac (lambda (pa e) (declare (ignore e)) (pt-target-read tb n pa order))
                        (lambda (lv rs) `(ldb (byte ,n 0) ,(pt-hook-form tb v ac lv rs)))))))

(defmacro pt-write (tbl n va val &optional (order :le) (access '+pt-write+))
  (let* ((tb (pt-table tbl)) (v (gensym "VA")) (x (gensym "V")) (a (gensym "ACC")) (c (pt-access-arg access))
         (ac (or c a)))
    `(let ((,v ,va) (,x ,val) ,@(unless c `((,a ,access))))
       (declare (type u64 ,v) (type (unsigned-byte ,n) ,x) ,@(unless c `((type u8 ,a))))
       ,(pt-access-form tb v ac (lambda (pa e) (declare (ignore e)) (pt-target-write tb n pa x order))
                        (lambda (lv rs) `(progn ,(pt-hook-form tb v ac lv rs) nil)))
       nil)))

(defmacro pt-span (tbl va max access)
  (let* ((tb (pt-table tbl)) (name (getf tb :name)) (cm (pt-const max))
         (sb (pt-sbits tb)) (page (ash 1 sb)))
    (if (eq (pt-form-of tb) :fine)
        (let ((spec (pt-fine-tlb-spec tb)))
          (cond ((or (null spec) (and cm (or (<= cm 0) (> cm page))))
                 `(,(pt-sym name "SPAN") ,va ,max ,access))
                ((eql cm 1)
                 (let* ((v (gensym "VA")) (a (gensym "ACC")) (c (pt-access-arg access)) (ac (or c a)))
                   `(let ((,v ,va) ,@(unless c `((,a ,access))))
                      (declare (type u64 ,v) ,@(unless c `((type u8 ,a))))
                      (the (unsigned-byte 128)
                           ,(pt-fine-tlb-lookup-form
                             tb spec v ac
                             (lambda (pa) `(logior ,(ash 1 64) ,pa))
                             (lambda (idx want) (declare (ignore idx want))
                               `(,(pt-sym name "SPAN") ,v 1 ,ac)))))))
                ((and cm (> cm 1))
                 (let* ((v (gensym "VA")) (a (gensym "ACC")) (c (pt-access-arg access)) (ac (or c a)))
                   `(let ((,v ,va) ,@(unless c `((,a ,access))))
                      (declare (type u64 ,v) ,@(unless c `((type u8 ,a))))
                      (the (unsigned-byte 128)
                           (if (<= ,cm (- ,page (ldb (byte ,sb 0) ,v)))
                               ,(pt-fine-tlb-lookup-form
                                 tb spec v ac
                                 (lambda (pa) `(logior ,(ash cm 64) ,pa))
                                 (lambda (idx want) (declare (ignore idx want))
                                   `(,(pt-sym name "SPAN") ,v ,cm ,ac)))
                               (,(pt-sym name "SPAN") ,v ,cm ,ac))))))
                (t
                 (let* ((v (gensym "VA")) (m (gensym "MAX")) (a (gensym "ACC")) (c (pt-access-arg access)) (ac (or c a)))
                   `(let ((,v ,va) (,m ,max) ,@(unless c `((,a ,access))))
                      (declare (type u64 ,v ,m) ,@(unless c `((type u8 ,a))))
                      (the (unsigned-byte 128)
                           (if (and (> ,m 0) (<= ,m (- ,page (ldb (byte ,sb 0) ,v))))
                               ,(pt-fine-tlb-lookup-form
                                 tb spec v ac
                                 (lambda (pa) `(logior (ash ,m 64) ,pa))
                                 (lambda (idx want) (declare (ignore idx want))
                                   `(,(pt-sym name "SPAN") ,v ,m ,ac)))
                               (,(pt-sym name "SPAN") ,v ,m ,ac))))))))
        (cond ((eql cm 1)
               ;; single-byte span (e.g. gmmu-translate): always fits within one page -> inline L1 TLB fast path
               (let ((v (gensym "VA")) (e2 (gensym "E")))
                 `(let ((,v ,va))
                    (declare (type u64 ,v))
                    (the (unsigned-byte 128)
                         ,(pt-sparse-lookup-form
                           tb v 0
                           (lambda (pa e) (declare (ignore e)) `(logior ,(ash 1 64) ,pa))
                           (if (pt-arena-p tb)
                               0
                               `(let ((,e2 (,(pt-sym name "FILL") ,v)))
                                  (declare (type u64 ,e2))
                                  (if (/= (logand ,e2 1) 0)
                                      (logior ,(ash 1 64)
                                              (logior (logand ,e2 ,(pt-tmask tb)) (ldb (byte ,sb 0) ,v)))
                                      0))))))))
              ((and cm (or (<= cm 0) (> cm page)))
               `(,(pt-sym name "SPAN") ,va ,max))
              ((and cm (> cm 1))
               (let ((v (gensym "VA")))
                 `(let ((,v ,va))
                    (declare (type u64 ,v))
                    (the (unsigned-byte 128)
                         (if (<= ,cm (- ,page (ldb (byte ,sb 0) ,v)))
                             ,(pt-sparse-tlb-hit-form
                               tb v
                               (lambda (pa) `(logior ,(ash cm 64) ,pa))
                               `(,(pt-sym name "SPAN") ,v ,cm))
                             (,(pt-sym name "SPAN") ,v ,cm))))))
              (t
               (let ((v (gensym "VA")) (m (gensym "MAX")))
                 `(let ((,v ,va) (,m ,max))
                    (declare (type u64 ,v ,m))
                    (the (unsigned-byte 128)
                         (if (and (> ,m 0) (<= ,m (- ,page (ldb (byte ,sb 0) ,v))))
                             ,(pt-sparse-tlb-hit-form
                               tb v
                               (lambda (pa) `(logior (ash ,m 64) ,pa))
                               `(,(pt-sym name "SPAN") ,v ,m))
                             (,(pt-sym name "SPAN") ,v ,m))))))))))

(defmacro pt-entry (tbl va)
  (let* ((tb (pt-table tbl)) (name (getf tb :name)) (v (gensym "VA")))
    `(let ((,v ,va))
       (declare (type u64 ,v))
       ,(if (eq (pt-form-of tb) :fine)
            (pt-layouts tb (lambda (f k) (declare (ignore k))
                             (pt-walk-form tb f v 0 (lambda (pa e p) (declare (ignore pa p)) e) (lambda (lv rs) (declare (ignore lv rs)) 0)
                                           :checks nil)))
            (pt-sparse-lookup-form tb v 0 (lambda (pa e) (declare (ignore pa)) e)
                                   (if (pt-arena-p tb) 0 `(,(pt-sym name "FILL") ,v)))))))

(defmacro pt-field (tbl entry name)
  (let* ((tb (pt-table tbl)) (n (if (and (consp name) (eq (car name) 'quote)) (second name) name))
         (f (first (pt-formats tb))) (g (pt-field-named (pt-leaf f) n)))
    (unless g (error "PT-FIELD: the leaf of the page table ~S has no field ~S" tbl n))
    (if (eq (pt-form-of tb) :fine)
        (pt-get g entry)
        (let ((at (find-if (lambda (x) (pt-name= (getf (car x) :name) n)) (pt-sparse-attr-layout tb))))
          (unless at
            (error "PT-FIELD: the field ~S (~S) of the page table ~S is not in its sparse form, which keeps only the :sparse-attrs ~S"
                   n (getf g :class) tbl (getf f :sparse-attrs)))
          `(ldb (byte ,(pt-width g) ,(cdr at)) ,entry)))))

;;; ---- the changes ----------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pt-word-form (tb attrs perms)
    "the leaf entry that PT-MAP writes, but its target: present, ATTRS, PERMS and the :default of the others"
    (let* ((f (first (pt-formats tb))) (leaf (pt-leaf f)) (const 0) (terms nil) (named nil))
      (if (eq (pt-form-of tb) :fine)
          (progn
            (let ((p (pt-find leaf :present))) (setq const (pt-put p (pt-value p (getf p :set 1)))))
            (dolist (x (list (cons :attr attrs) (cons :perm perms)))
              (dolist (a (cdr x))
                (let ((g (pt-field-named leaf (first a))))
                  (unless (and g (eq (getf g :class) (car x)))
                    (error "PT-MAP: ~S is not a ~S field of the leaf of the page table ~S" (first a) (car x) (getf tb :name)))
                  (push g named)
                  (if (or (integerp (second a)) (keywordp (second a)))
                      (setq const (logior const (pt-put g (pt-value g (second a)))))
                      (push (pt-put g (second a)) terms)))))
            (dolist (g leaf)
              (when (and (getf g :default) (not (member g named)))
                (setq const (logior const (pt-put g (pt-value g (getf g :default))))))))
          (progn
            (setq const 1)
            (dolist (a attrs)
              (let ((at (find-if (lambda (x) (pt-name= (getf (car x) :name) (first a))) (pt-sparse-attr-layout tb))))
                (when at
                  (let ((g (car at)))
                    (if (or (integerp (second a)) (keywordp (second a)))
                        (setq const (logior const (ash (pt-value g (second a)) (cdr at))))
                        (push `(ash (ldb (byte ,(pt-width g) 0) ,(second a)) ,(cdr at)) terms))))))))
      (if terms `(logior ,const ,@terms) const)))

  (defun pt-protect-masks (tb attrs perms)
    "(and . or): the masks that PT-PROTECT applies to a present entry"
    (let* ((f (first (pt-formats tb))) (leaf (pt-leaf f)) (and-m (- (ash 1 64) 1)) (const 0) (terms nil))
      (if (eq (pt-form-of tb) :fine)
          (dolist (x (list (cons :attr attrs) (cons :perm perms)))
            (dolist (a (cdr x))
              (let ((g (pt-field-named leaf (first a))))
                (unless (and g (eq (getf g :class) (car x)))
                  (error "PT-PROTECT: ~S is not a ~S field of the leaf of the page table ~S" (first a) (car x) (getf tb :name)))
                (setq and-m (logand and-m (lognot (pt-mask g))))
                (if (or (integerp (second a)) (keywordp (second a)))
                    (setq const (logior const (pt-put g (pt-value g (second a)))))
                    (push (pt-put g (second a)) terms)))))
          (dolist (a attrs)
            (let ((at (find-if (lambda (x) (pt-name= (getf (car x) :name) (first a))) (pt-sparse-attr-layout tb))))
              (when at
                (let ((g (car at)))
                  (setq and-m (logand and-m (lognot (ash (- (ash 1 (pt-width g)) 1) (cdr at)))))
                  (if (or (integerp (second a)) (keywordp (second a)))
                      (setq const (logior const (ash (pt-value g (second a)) (cdr at))))
                      (push `(ash (ldb (byte ,(pt-width g) 0) ,(second a)) ,(cdr at)) terms)))))))
      (cons (logand and-m (- (ash 1 64) 1)) (if terms `(logior ,const ,@terms) const)))))

(defmacro pt-map (tbl va pa size &key attrs perms page)
  (let* ((tb (pt-table tbl)) (f (first (pt-formats tb))) (p (or page (pt-small f))))
    (pt-no-bus tb 'pt-map)
    (unless (pt-page-bits f p) (error "PT-MAP: the page table ~S has no ~S pages" tbl p))
    (if (eq (pt-form-of tb) :fine)
        `(,(pt-sym (getf tb :name) "MAP" p) ,va ,pa ,size ,(pt-word-form tb attrs perms))
        `(,(pt-sym (getf tb :name) "MAP") ,va ,pa ,size ,(pt-word-form tb attrs perms)))))

(defmacro pt-unmap (tbl va size &key only-target)
  (let ((tb (pt-table tbl)))
    (pt-no-bus tb 'pt-unmap)
    `(,(pt-sym (getf tb :name) "CHANGE") ,va ,size 0 ,(if only-target 1 0) ,(or only-target 0) 0 0)))

(defmacro pt-protect (tbl va size &key attrs perms)
  (let* ((tb (pt-table tbl)) (m (pt-protect-masks tb attrs perms)))
    (pt-no-bus tb 'pt-protect)
    `(,(pt-sym (getf tb :name) "CHANGE") ,va ,size 1 0 0 ,(car m) ,(cdr m))))

(defmacro pt-reset (tbl)
  (let ((tb (pt-table tbl)))
    (pt-no-bus tb 'pt-reset)
    `(,(pt-sym (getf tb :name) "RESET"))))

(defmacro pt-invalidate (tbl &optional va)
  (let ((tb (pt-table tbl)))
    (when (pt-arena-p tb) (error "PT-INVALIDATE on the page table ~S, whose entries the emulator writes" tbl))
    (if (eq (pt-form-of tb) :fine)
        nil
        `(,(pt-sym (getf tb :name) "INVALIDATE") ,(or va 0) ,(if va 0 1)))))

(defmacro pt-layout (tbl) (pt-var (getf (pt-table tbl) :name) "LAYOUT"))
(defmacro pt-set-layout (tbl k) `(,(pt-sym (getf (pt-table tbl) :name) "SET-LAYOUT") ,k))
(defmacro pt-full-count (tbl) (pt-var (getf (pt-table tbl) :name) "FULL"))
(defmacro pt-form (tbl) (pt-form-of (pt-table tbl)))

;;; ---- the definitions of a table ----------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pt-garray (var type n)
    `((declaim (type (simple-array ,type (,n)) ,var))
      (defparameter ,var (make-array ,n :element-type ',type :initial-element 0))))
  (defun pt-gvar (var type &optional (init 0))
    `((declaim (type ,type ,var))
      (defparameter ,var ,init)))

  (defun pt-full-form (tb)
    (let ((v (pt-var (getf tb :name) "FULL")))
      `(progn (setq ,v (+ ,v 1))
              ,@(when (getf tb :full) `((when (= ,v 1) (,(getf tb :full)))))
              0)))

  (defun pt-change-hook (tb va size)
    (and (getf tb :on-change) `((,(getf tb :on-change) ,va ,size))))

  ;; ---- the fine form on an arena: a root table and, for each page size, an arena of tables
  (defun pt-fine-sizes (tb f p)
    "(slots . entries): the tables of P pages format F has room for, and the entries of one"
    (let* ((cover (getf tb :cover)) (span (ash 1 (second (pt-ix f 0 p))))
           (roots (ash 1 (pt-ix-bits f 0 p))))
      (cons (min roots (ceiling cover span)) (ash 1 (pt-ix-bits f 1 p)))))

  (defun pt-fine-defs (tb)
    (let* ((name (getf tb :name)) (fs (pt-formats tb)) (f0 (first fs)) (u (pt-utype f0))
           (pages (mapcar #'first (getf f0 :pages)))
           (fine-tlb (pt-fine-tlb-spec tb))
           (defs nil) (bytes 0) (eb (getf f0 :eb)))
      (let ((n (reduce #'max (mapcar (lambda (f) (ash 1 (pt-ix-bits f 0 (first pages)))) fs))))
        (dolist (d (pt-garray (pt-var name "ROOT") u n)) (push d defs))
        (incf bytes (* n eb)))
      (dolist (p pages)
        (let ((ents (reduce #'max (mapcar (lambda (f) (let ((s (pt-fine-sizes tb f p))) (* (car s) (cdr s)))) fs)))
              (slots (reduce #'max (mapcar (lambda (f) (car (pt-fine-sizes tb f p))) fs))))
          (dolist (d (append (pt-garray (pt-var name "TAB" p) u ents)
                             (pt-garray (pt-var name "FREE" p) 'u32 slots)
                             (pt-garray (pt-var name "LIVE" p) 'u32 slots)
                             (pt-gvar (pt-var name "NFREE" p) 'u32)
                             (pt-gvar (pt-var name "TOP" p) 'u32)))
            (push d defs))
          (incf bytes (+ (* ents eb) (* 8 slots)))
          ;; a slot of P's arena -> its number, or LIMIT when the arena has no free one
          (push `(defun ,(pt-sym name "ALLOC" p) (limit)
                   (declare (type u32 limit))
                   (if (> ,(pt-var name "NFREE" p) 0)
                       (progn (setq ,(pt-var name "NFREE" p) (- ,(pt-var name "NFREE" p) 1))
                              (aref ,(pt-var name "FREE" p) ,(pt-var name "NFREE" p)))
                       (if (< ,(pt-var name "TOP" p) limit)
                           (progn (setq ,(pt-var name "TOP" p) (+ ,(pt-var name "TOP" p) 1))
                                  (- ,(pt-var name "TOP" p) 1))
                           limit)))
                defs)))
      (when fine-tlb
        (let* ((tlb-arr (pt-var name "TLB"))
               (tlb-gen (pt-var name "TLB-GEN"))
               (tlb-size (getf fine-tlb :size))
               (gen-max (getf fine-tlb :gen-max))
               (gen-shift (getf fine-tlb :tag-bits))
               (gen-step (ash 1 gen-shift))
               (gen-limit (ash gen-max gen-shift))
               (flush-thresh (max 1 (ash tlb-size -2))))
          (dolist (d (append (pt-garray tlb-arr 'u64 tlb-size)
                             (pt-gvar tlb-gen 'u64 gen-step)))
            (push d defs))
          (incf bytes (* 8 tlb-size))
          ;; O(1) generation-tagged flush of the fine L1 software TLB (zeroes array only on generation wraparound)
          (push `(defun ,(pt-sym name "TLB-FLUSH") ()
                   ,(if (> gen-max 1)
                        `(if (= ,tlb-gen ,gen-limit)
                             (progn
                               (dotimes (i ,tlb-size) (setf (aref ,tlb-arr i) 0))
                               (setq ,tlb-gen ,gen-step))
                             (setq ,tlb-gen (+ ,tlb-gen ,gen-step)))
                        `(dotimes (i ,tlb-size) (setf (aref ,tlb-arr i) 0)))
                   nil)
                defs)
          ;; selective per-slot invalidation for small ranges, O(1) TLB-FLUSH for bulk ranges
          (push `(defun ,(pt-sym name "TLB-INV-RANGE") (k0 kl)
                   (declare (type u32 k0 kl))
                   (if (> (- kl k0) ,(- flush-thresh 1))
                       (,(pt-sym name "TLB-FLUSH"))
                       (let ((kk k0))
                         (declare (type u32 kk))
                         (loop
                           (setf (aref ,tlb-arr ,(pt-tlb-idx-form fine-tlb 'kk)) 0)
                           (when (>= kk kl) (return))
                           (setq kk (+ kk 1)))))
                   nil)
                defs)))
      (dolist (d (pt-gvar (pt-var name "FULL") 'u32)) (push d defs))
      (loop for f in fs for k from 0 do (dolist (d (pt-fine-format-defs tb f k)) (push d defs)))
      ;; the public functions: the layout chooses the format
      (flet ((disp (fn args)
               (if (= (length fs) 1)
                   `(,(pt-sym name fn 0) ,@args)
                   `(case ,(pt-var name "LAYOUT")
                      ,@(loop for k from 0 below (length fs)
                              collect `(,(if (= k (- (length fs) 1)) t k) (,(pt-sym name fn k) ,@args)))))))
        (dolist (p pages)
          (push `(defun ,(pt-sym name "MAP" p) (va pa size word)
                   (declare (type u64 va pa size word))
                   (if (= size 0) 1 ,(disp (format nil "MAP-~A" p) '(va pa size word))))
                defs))
        (dolist (d `((defun ,(pt-sym name "CHANGE") (va size op only pa and-m or-m)
                       (declare (type u64 va size pa and-m or-m) (type u8 op only))
                       (when (> size 0)
                         ,(disp "CHANGE" '(va size op only pa and-m or-m))
                         ,@(when fine-tlb
                             (let ((sb (pt-sbits tb)) (kb (pt-kbits tb)))
                               `((let ((k0 (ldb (byte ,kb ,sb) va))
                                       (kl (ldb (byte ,kb ,sb) (- (+ va size) 1))))
                                   (declare (type u32 k0 kl))
                                   (if (<= k0 kl)
                                       (,(pt-sym name "TLB-INV-RANGE") k0 kl)
                                       (,(pt-sym name "TLB-FLUSH")))))))
                         ,@(pt-change-hook tb 'va 'size))
                       nil)
                     (defun ,(pt-sym name "RESET") ()
                       ,(disp "RESET" nil)
                       ,@(when fine-tlb `((,(pt-sym name "TLB-FLUSH"))))
                       ,@(mapcar (lambda (p) `(setq ,(pt-var name "TOP" p) 0 ,(pt-var name "NFREE" p) 0)) pages)
                       (setq ,(pt-var name "FULL") 0)
                       nil)
                     (defun ,(pt-sym name "SPAN") (va max access)
                       (declare (type u64 va max) (type u8 access))
                       (the (unsigned-byte 128) ,(disp "SPAN" '(va max access))))
                     (defun ,(pt-sym name "SET-LAYOUT") (k)
                       (declare (type u8 k))
                       (cond ((>= k ,(length fs)) 0)
                             ((= k ,(pt-var name "LAYOUT")) 1)
                             ((or ,@(mapcar (lambda (p) `(/= ,(pt-var name "TOP" p) ,(pt-var name "NFREE" p))) pages)) 0)
                             (t ,@(when fine-tlb `((,(pt-sym name "TLB-FLUSH"))))
                                ,@(mapcar (lambda (p) `(setq ,(pt-var name "TOP" p) 0 ,(pt-var name "NFREE" p) 0)) pages)
                                (setq ,(pt-var name "LAYOUT") k)
                                1)))))
          (push d defs)))
      (cons bytes (nreverse defs))))

  (defun pt-fine-format-defs (tb f k)
    "format F's functions of a fine arena table: map, change, reset, span, suffixed K"
    (let* ((name (getf tb :name)) (u (pt-utype f)) (top (pt-top f)) (leaf (pt-leaf f))
           (pages (mapcar #'first (getf f :pages))) (small (pt-small f)) (big (pt-big f))
           (fine-tlb (pt-fine-tlb-spec tb))
           (pres (pt-find leaf :present)) (tgt (pt-find leaf :target)) (tsh (getf tgt :shift 0))
           (root-n (ash 1 (pt-ix-bits f 0 small))) (root-lo (second (pt-ix f 0 small)))
           (defs nil))
      (labels ((sym (&rest parts) (apply #'pt-sym name (append parts (list k))))
               (present-p (p r) `(/= ,(pt-get (pt-find top :present p) r) 0))
               (root (i) `(aref ,(pt-var name "ROOT") ,i))
               (slot (p r) (let ((nf (pt-find top :next p)))
                             `(ash (- (ash ,(pt-get nf r) ,(getf nf :shift 0)) ,(getf tb :arena-base))
                                   ,(- (pt-log2 (* (getf f :eb) (cdr (pt-fine-sizes tb f p))))))))
               (place (p r j) (pt-leaf-ref tb f p r j))
               (pmask (p) (reduce #'logior (mapcar #'pt-mask (remove-if-not (lambda (g) (eq (getf g :page) p)) top)) :initial-value 0))
               (tfield (e) (pt-get tgt e)))
        ;; DROP-p: entry J of root I's P table goes, the table with its last entry
        (dolist (p pages)
          (setq defs
                (append defs
                        `((defun ,(sym "DROP" p) (i j)
                            (declare (type u32 i j))
                            (let ((r ,(root 'i)))
                              (declare (type ,u r))
                              (when (and ,(present-p p 'r) (/= ,(pt-get pres (place p 'r 'j)) 0))
                                (let ((s ,(slot p 'r)))
                                  (declare (type u32 s))
                                  (setf ,(place p 'r 'j) 0)
                                  (setf (aref ,(pt-var name "LIVE" p) s) (- (aref ,(pt-var name "LIVE" p) s) 1))
                                  (when (= (aref ,(pt-var name "LIVE" p) s) 0)
                                    (setf ,(root 'i) (logand r ,(logand (lognot (pmask p)) (- (ash 1 (* 8 (getf f :eb))) 1))))
                                    (setf (aref ,(pt-var name "FREE" p) ,(pt-var name "NFREE" p)) s)
                                    (setq ,(pt-var name "NFREE" p) (+ ,(pt-var name "NFREE" p) 1))))))
                            nil)
                          ;; PUT-p: entry J of root I's P table is E; the table made when it is not there -> 1, 0 when
                          ;; the arena has no room
                          (defun ,(sym "PUT" p) (i j e)
                            (declare (type u32 i j) (type ,u e))
                            (let ((r ,(root 'i)))
                              (declare (type ,u r))
                              (unless ,(present-p p 'r)
                                (let ((s (,(pt-sym name "ALLOC" p) ,(car (pt-fine-sizes tb f p)))))
                                  (declare (type u32 s))
                                  (when (= s ,(car (pt-fine-sizes tb f p))) (return-from ,(sym "PUT" p) 0))
                                  (setf (aref ,(pt-var name "LIVE" p) s) 0)
                                  (let ((nf-v (ash (+ ,(getf tb :arena-base) (* s ,(* (getf f :eb) (cdr (pt-fine-sizes tb f p)))))
                                                   ,(- (getf (pt-find top :next p) :shift 0)))))
                                    (declare (type u64 nf-v))
                                    (setq r (logior r ,(let ((pf (pt-find top :present p))) (pt-put pf (pt-value pf (getf pf :set 1))))
                                                    ,(pt-put (pt-find top :next p) 'nf-v))))
                                  (setf ,(root 'i) r)))
                              (when (= ,(pt-get pres (place p 'r 'j)) 0)
                                (let ((s ,(slot p 'r)))
                                  (declare (type u32 s))
                                  (setf (aref ,(pt-var name "LIVE" p) s) (+ (aref ,(pt-var name "LIVE" p) s) 1))))
                              (setf ,(place p 'r 'j) e)
                              1))))))
        ;; BREAK: the big page at entry J of root I becomes its small pages -> 1, 0 when there is no small table
        (when big
          (let ((n (ash 1 (- (pt-page-bits f big) (pt-page-bits f small))))
                (step (ash 1 (- (pt-page-bits f small) tsh))))
            (setq defs
                  (append defs
                          `((defun ,(sym "BREAK") (i j)
                              (declare (type u32 i j))
                              (let* ((r ,(root 'i)) (be ,(place big 'r 'j)) (q 0))
                                (declare (type ,u r be) (type u32 q))
                                (loop
                                  (when (>= q ,n) (return))
                                  (when (= (,(sym "PUT" small) i (+ (* j ,n) q)
                                            (logior (logand be ,(logand (lognot (pt-mask tgt)) (- (ash 1 (* 8 (getf f :eb))) 1)))
                                                    ,(pt-put tgt `(+ ,(tfield 'be) (* q ,step)))))
                                           0)
                                    (return-from ,(sym "BREAK") 0))
                                  (setq q (+ q 1)))
                                (,(sym "DROP" big) i j)
                                1)))))))
        ;; MAP-p
        (dolist (p pages)
          (let* ((pb (pt-page-bits f p)) (other (and big (if (eq p big) small big))))
            (setq defs
                  (append defs
                          `((defun ,(sym "MAP" p) (va pa size word)
                              (declare (type u64 va pa size word))
                              (let* ((first (ash va ,(- pb))) (last (ash (- (+ va size) 1) ,(- pb)))
                                     (src (ash pa ,(- pb))) (i (ldb (byte ,(pt-ix-bits f 0 p) 0) (ash first ,(- pb (second (pt-ix f 0 p))))))
                                     (ilast (ldb (byte ,(pt-ix-bits f 0 p) 0) (ash last ,(- pb (second (pt-ix f 0 p))))))
                                     (need 0) (n first))
                                (declare (type u64 first last src n) (type u32 i ilast need))
                                ;; the tables the map makes: refused before any change when the arena has no room
                                (loop
                                  (unless ,(present-p p (root 'i)) (setq need (+ need 1)))
                                  (when (>= i ilast) (return))
                                  (setq i (+ i 1)))
                                (if (> need (+ ,(pt-var name "NFREE" p) (- ,(car (pt-fine-sizes tb f p)) ,(pt-var name "TOP" p))))
                                    ,(pt-full-form tb)
                                    (progn
                                      (loop
                                        (when (> n last) (return))
                                        (let* ((v (ash n ,pb))
                                               (ri ,(pt-index f 0 p 'v)) (j ,(pt-index f 1 p 'v)))
                                          (declare (type u64 v) (type u32 ri j))
                                          ,@(when other
                                              (if (eq p small)
                                                  ;; a small page over a big one: the big one becomes small pages first
                                                  `((let ((r ,(root 'ri)))
                                                      (declare (type ,u r))
                                                      (when ,(present-p big 'r)
                                                        (let ((jb ,(pt-index f 1 big 'v)))
                                                          (declare (type u32 jb))
                                                          (when (/= ,(pt-get pres (place big 'r 'jb)) 0)
                                                            (,(sym "BREAK") ri jb))))))
                                                  ;; a big page over small ones: they go
                                                  `((let ((q 0) (js ,(pt-index f 1 small 'v)))
                                                      (declare (type u32 q js))
                                                      (loop
                                                        (when (or (>= q ,(ash 1 (- pb (pt-page-bits f small))))
                                                                  (not ,(present-p small (root 'ri))))
                                                          (return))
                                                        (,(sym "DROP" small) ri (+ js q))
                                                        (setq q (+ q 1)))))))
                                          (,(sym "PUT" p) ri j (logior word ,(pt-put tgt `(ash (+ src (- n first)) ,(- pb tsh))))))
                                        (setq n (+ n 1)))
                                      ,@(when fine-tlb
                                          (let* ((sb (pt-page-bits f small))
                                                 (kb (- (getf f :va-bits) sb))
                                                 (d (- pb sb)))
                                            (if (= d 0)
                                                `((,(pt-sym name "TLB-INV-RANGE")
                                                   (ldb (byte ,kb 0) first)
                                                   (ldb (byte ,kb 0) last)))
                                                `((,(pt-sym name "TLB-INV-RANGE")
                                                   (ash (ldb (byte ,(- kb d) 0) first) ,d)
                                                   (logior (ash (ldb (byte ,(- kb d) 0) last) ,d)
                                                           ,(- (ash 1 d) 1)))))))
                                      1)))))))))
        ;; CHANGE: unmap (OP 0) or protect (OP 1) the pages of [VA, VA + SIZE), with ONLY those that show PA + (page - VA)
        (setq defs
              (append defs
                      `((defun ,(sym "CHANGE") (va size op only pa and-m or-m)
                          (declare (type u64 va size pa and-m or-m) (type u8 op only))
                          (let ((v (logand va ,(logand (lognot (- (ash 1 (pt-page-bits f small)) 1)) (- (ash 1 64) 1))))
                                (end (+ va size)) (rel (wrap 64 (- pa va))))
                            (declare (type u64 v end rel))
                            (loop
                              (when (>= v end) (return))
                              (let* ((i ,(pt-index f 0 small 'v)) (r ,(root 'i)))
                                (declare (type u32 i) (type ,u r))
                                (cond
                                  ((not (or ,@(mapcar (lambda (p) (present-p p 'r)) pages)))
                                   (setq v (ash (+ (ash v ,(- root-lo)) 1) ,root-lo)))
                                  (t
                                   (block one
                                     ,@(when big
                                         (let ((bb (pt-page-bits f big)))
                                           `((when ,(present-p big 'r)
                                               (let* ((jb ,(pt-index f 1 big 'v)) (be ,(place big 'r 'jb))
                                                      (bv (logand v ,(logand (lognot (- (ash 1 bb) 1)) (- (ash 1 64) 1)))))
                                                 (declare (type u32 jb) (type ,u be) (type u64 bv))
                                                 (when (/= ,(pt-get pres 'be) 0)
                                                   (if (and (>= bv va) (<= (+ bv ,(ash 1 bb)) end))
                                                       (progn
                                                         (when (or (= only 0)
                                                                   (= ,(tfield 'be) (ldb (byte ,(pt-width tgt) 0) (ash (wrap 64 (+ rel bv)) ,(- tsh)))))
                                                           (if (= op 0)
                                                               (,(sym "DROP" big) i jb)
                                                               (setf ,(place big 'r 'jb) (logior (logand be and-m) or-m))))
                                                         (setq v (+ bv ,(ash 1 bb)))
                                                         (return-from one))
                                                       (when (= (,(sym "BREAK") i jb) 0)
                                                         ,(pt-full-form tb)
                                                         (setq v (+ bv ,(ash 1 bb)))
                                                         (return-from one))))))
                                             (setq r ,(root 'i)))))
                                     (when ,(present-p small 'r)
                                       (let* ((j ,(pt-index f 1 small 'v)) (e ,(place small 'r 'j)))
                                         (declare (type u32 j) (type ,u e))
                                         (when (and (/= ,(pt-get pres 'e) 0)
                                                    (or (= only 0)
                                                        (= ,(tfield 'e) (ldb (byte ,(pt-width tgt) 0) (ash (wrap 64 (+ rel v)) ,(- tsh))))))
                                           (if (= op 0)
                                               (,(sym "DROP" small) i j)
                                               (setf ,(place small 'r 'j) (logior (logand e and-m) or-m))))))
                                     (setq v (+ v ,(ash 1 (pt-page-bits f small))))))))))
                          nil)
                        ;; RESET: every table of the layout empty
                        (defun ,(sym "RESET") ()
                          (dotimes (i ,root-n)
                            (let ((r ,(root 'i)))
                              (declare (type ,u r))
                              ,@(mapcar (lambda (p)
                                          `(when ,(present-p p 'r)
                                             (dotimes (j ,(cdr (pt-fine-sizes tb f p)))
                                               (setf ,(place p 'r 'j) 0))))
                                        pages)
                              (setf ,(root 'i) 0)))
                          nil)
                        ;; SPAN
                        (defun ,(sym "SPAN") (va max access)
                          (declare (type u64 va max) (type u8 access))
                          (let* ((psz 0) (bad 0)
                                 ,@(when fine-tlb
                                     (let ((tbits (getf fine-tlb :bits))
                                           (tag-bits (getf fine-tlb :tag-bits)))
                                       `((tk (ldb (byte ,(pt-kbits tb) ,(pt-sbits tb)) va))
                                         (tidx ,(pt-tlb-idx-form fine-tlb 'tk))
                                         (twant ,(if (> tag-bits 0)
                                                     `(logior ,(pt-var name "TLB-GEN") (ash tk ,(- tbits)))
                                                     (pt-var name "TLB-GEN"))))))
                                 (pa0 ,(pt-walk-form tb f 'va 'access
                                                     (lambda (pa e p) (declare (ignore e)) `(progn (setq psz ,(ash 1 (pt-page-bits f p))) ,pa))
                                                     (lambda (lv rs) (declare (ignore lv rs)) '(progn (setq bad 1) 0))
                                                     :tlb-fill (when fine-tlb
                                                                 (lambda (pav dv)
                                                                   (pt-fine-tlb-store-form fine-tlb (pt-var name "TLB") 'tidx 'twant pav dv)))))
                                 (len 0))
                            (declare (type u64 psz pa0 len) (type u8 bad)
                                     ,@(when fine-tlb `((type u32 tk tidx) (type u64 twant))))
                            (if (= bad 1)
                                0
                                (progn
                                  (setq len (- psz (logand va (- psz 1))))
                                  (loop
                                    (when (or (>= len max) (>= (+ va len) ,(ash 1 (getf f :va-bits)))) (return))
                                    (let* ((v2 (+ va len))
                                           (pa2 ,(pt-walk-form tb f 'v2 'access
                                                               (lambda (pa e p) (declare (ignore e)) `(progn (setq psz ,(ash 1 (pt-page-bits f p))) ,pa))
                                                               (lambda (lv rs) (declare (ignore lv rs)) '(progn (setq bad 1) 0)))))
                                      (declare (type u64 v2 pa2))
                                      (when (or (= bad 1) (/= pa2 (+ pa0 len))) (return))
                                      (setq len (+ len psz))))
                                  (logior (ash (min len max) 64) pa0)))))))))
      defs))

  ;; ---- the sparse form: a directory over chunks
  (defun pt-sparse-defs (tb)
    (let* ((name (getf tb :name)) (fs (pt-formats tb)) (lb (getf tb :leaf-bits)) (sb (pt-sbits tb)) (kb (pt-kbits tb))
           (lmask (- (ash 1 lb) 1)) (dirs (ash 1 (- kb lb)))
           (chunks (min dirs (ceiling (getf tb :cover) (ash 1 (+ lb sb)))))
           (hmax (- (ash 1 (- sb 1)) 1)) (hmask (pt-hmask tb)) (tmask (pt-tmask tb)) (page (ash 1 sb))
           (dir (pt-var name "DIR")) (leaf (pt-var name "LEAF")) (live (pt-var name "LIVE")) (free (pt-var name "FREE"))
           (nfree (pt-var name "NFREE")) (top (pt-var name "TOP")) (owner (pt-var name "OWNER"))
           (spec (pt-tlb-spec tb)) (packed (getf spec :packed))
           (tlb-size (getf spec :size)) (gen-max (getf spec :gen-max))
           (gen-shift (if packed (getf spec :tag-bits) 32))
           (gen-step (ash 1 gen-shift))
           (gen-limit (ash gen-max gen-shift))
           (flush-thresh (max 1 (ash tlb-size -2)))
           (tlb-arr (if packed (pt-var name "TLB") (pt-var name "TLB-KEY")))
           (tlb-val (unless packed (pt-var name "TLB-VAL")))
           (tlb-gen (pt-var name "TLB-GEN"))
           (tlb-bytes (* (if packed 8 16) tlb-size))
           (bytes (+ (* 2 dirs) (* 8 chunks (ash 1 lb)) (* 12 chunks) tlb-bytes)))
      (when (> chunks 65535) (error "DEFPT ~S: ~D chunks; the directory of u16 names 65535" name chunks))
      (labels ((sym (&rest parts) (apply #'pt-sym name parts)))
        (cons
         bytes
         (append
          (pt-garray dir 'u16 dirs) (pt-garray leaf 'u64 (* chunks (ash 1 lb)))
          (pt-garray live 'u32 chunks) (pt-garray free 'u32 chunks) (pt-garray owner 'u32 chunks)
          (pt-garray tlb-arr 'u64 tlb-size)
          (when tlb-val (pt-garray tlb-val 'u64 tlb-size))
          (pt-gvar tlb-gen 'u64 gen-step)
          (pt-gvar nfree 'u32) (pt-gvar top 'u32) (pt-gvar (pt-var name "FULL") 'u32) (pt-gvar (pt-var name "WHY") 'u8)
          `(;; O(1) generation-tagged flush of the L1 software TLB (zeroes array only on generation wraparound)
            (defun ,(sym "TLB-FLUSH") ()
              ,(if (> gen-max 1)
                   `(if (= ,tlb-gen ,gen-limit)
                        (progn
                          (dotimes (i ,tlb-size) (setf (aref ,tlb-arr i) 0))
                          (setq ,tlb-gen ,gen-step))
                        (setq ,tlb-gen (+ ,tlb-gen ,gen-step)))
                   `(dotimes (i ,tlb-size) (setf (aref ,tlb-arr i) 0)))
              nil)
            ;; out-of-line L1 TLB miss handler: walks DIR/LEAF and populates the TLB slot on present entries
            (defun ,(sym "TLB-MISS") (key)
              (declare (type u32 key))
              (let* ((gen ,tlb-gen)
                     (c (aref ,dir (ash key ,(- lb))))
                     (e (if (= c 0) 0 (aref ,leaf (logior (ash (- c 1) ,lb) (logand key ,lmask))))))
                (declare (type u64 gen e) (type u32 c))
                (when (/= (logand e 1) 0)
                  ,(pt-tlb-store-form tb spec tlb-arr tlb-val 'gen 'key 'e))
                e))
            ;; the chunk of KEY: 1 + its number, 0 when there is none (and CREATE is 0, or the arena is full)
            (defun ,(sym "CHUNK") (key create)
              (declare (type u32 key) (type u8 create))
              (let* ((d (ash key ,(- lb))) (c (aref ,dir d)))
                (declare (type u32 d c))
                (if (or (/= c 0) (= create 0))
                    c
                    (let ((n (if (> ,nfree 0)
                                 (progn (setq ,nfree (- ,nfree 1)) (aref ,free ,nfree))
                                 (if (< ,top ,chunks) (progn (setq ,top (+ ,top 1)) (- ,top 1)) ,chunks))))
                      (declare (type u32 n))
                      (if (= n ,chunks)
                          0
                          (progn (setf (aref ,dir d) (+ n 1) (aref ,owner n) d (aref ,live n) 0)
                                 (+ n 1)))))))
            (defun ,(sym "GET") (key)
              (declare (type u32 key))
              (let ((c (aref ,dir (ash key ,(- lb)))))
                (declare (type u32 c))
                (if (= c 0) 0 (aref ,leaf (logior (ash (- c 1) ,lb) (logand key ,lmask))))))
            ;; the run hints of chunk C from index HI down: all down to LO, then until one does not change
            (defun ,(sym "REHINT") (c hi lo)
              (declare (type u32 c hi lo))
              (let ((base (ash (- c 1) ,lb)) (j hi))
                (declare (type u32 base j))
                (loop
                  (let* ((e (aref ,leaf (+ base j)))
                         (nx (if (= j ,lmask) 0 (aref ,leaf (+ base j 1))))
                         (h (if (and (/= (logand e 1) 0) (/= (logand nx 1) 0)
                                     (= (logand nx ,tmask) (+ (logand e ,tmask) ,page)))
                                (min ,hmax (+ (ldb (byte ,(- sb 1) 1) nx) 1))
                                0))
                         (n (logior (logand e ,(logand (lognot hmask) (- (ash 1 64) 1))) (ash h 1))))
                    (declare (type u64 e nx n) (type u32 h))
                    (when (and (< j lo) (= n e)) (return))
                    (setf (aref ,leaf (+ base j)) n)
                    (when (= j 0) (return))
                    (setq j (- j 1)))))
              nil)
            ;; write LEAF[KEY] without touching the TLB (used by bulk MAP before a single O(1) TLB-FLUSH)
            (defun ,(sym "PUT-RAW") (c key e)
              (declare (type u32 c key) (type u64 e))
              (let ((x (logior (ash (- c 1) ,lb) (logand key ,lmask))))
                (declare (type u32 x))
                (when (= (logand (aref ,leaf x) 1) 0)
                  (setf (aref ,live (- c 1)) (+ (aref ,live (- c 1)) 1)))
                (setf (aref ,leaf x) e))
              nil)
            ;; the entry of KEY is E (present), invalidating its TLB slot
            (defun ,(sym "PUT") (c key e)
              (declare (type u32 c key) (type u64 e))
              (,(sym "PUT-RAW") c key e)
              (setf (aref ,tlb-arr ,(pt-tlb-idx-form spec 'key)) 0)
              nil)
            ;; drop LEAF[KEY] without touching the TLB (used by bulk CHANGE before a single O(1) TLB-FLUSH)
            (defun ,(sym "DROP-RAW") (c key)
              (declare (type u32 c key))
              (let ((x (logior (ash (- c 1) ,lb) (logand key ,lmask))))
                (declare (type u32 x))
                (when (/= (logand (aref ,leaf x) 1) 0)
                  (setf (aref ,leaf x) 0 (aref ,live (- c 1)) (- (aref ,live (- c 1)) 1))
                  (when (= (aref ,live (- c 1)) 0)
                    (setf (aref ,dir (ash key ,(- lb))) 0 (aref ,free ,nfree) (- c 1))
                    (setq ,nfree (+ ,nfree 1)))))
              nil)
            ;; the entry of KEY goes; its chunk with its last entry, invalidating its TLB slot
            (defun ,(sym "DROP") (c key)
              (declare (type u32 c key))
              (,(sym "DROP-RAW") c key)
              (setf (aref ,tlb-arr ,(pt-tlb-idx-form spec 'key)) 0)
              nil)
            (defun ,(sym "RESET") ()
              (dotimes (n ,top)
                (let ((d (aref ,owner n)))
                  (declare (type u32 d))
                  (when (= (aref ,dir d) (+ n 1))
                    (dotimes (j ,(ash 1 lb)) (setf (aref ,leaf (logior (ash n ,lb) j)) 0))
                    (setf (aref ,dir d) 0))))
              (,(sym "TLB-FLUSH"))
              (setq ,top 0 ,nfree 0 ,(pt-var name "FULL") 0)
              nil)
            (defun ,(sym "SPAN") (va max)
              (declare (type u64 va max))
              (let* ((off (ldb (byte ,sb 0) va)) (rem (- ,page off)))
                (declare (type u64 off rem))
                ;; single-page span: hit the L1 software TLB without reading DIR/LEAF or run hints
                (when (<= max rem)
                  ,(pt-sparse-lookup-form
                    tb 'va 0
                    (lambda (pa e)
                      (declare (ignore e))
                      `(return-from ,(sym "SPAN") (logior (ash max 64) ,pa)))
                    (if (pt-arena-p tb)
                        `(return-from ,(sym "SPAN") 0)
                        `(let ((e2 (,(sym "FILL") va)))
                           (declare (type u64 e2))
                           (if (/= (logand e2 1) 0)
                               (return-from ,(sym "SPAN")
                                 (logior (ash max 64) (logior (logand e2 ,tmask) off)))
                               (return-from ,(sym "SPAN") 0))))))
                (let* ((gen ,tlb-gen) (key (ldb (byte ,kb ,sb) va)) (e (,(sym "GET") key)))
                  (declare (type u64 gen e) (type u32 key))
                  ,(if (pt-arena-p tb)
                       `(when (/= (logand e 1) 0)
                          ,(pt-tlb-store-form tb spec tlb-arr tlb-val 'gen 'key 'e))
                       `(if (/= (logand e 1) 0)
                            ,(pt-tlb-store-form tb spec tlb-arr tlb-val 'gen 'key 'e)
                            (setq e (,(sym "FILL") va))))
                  (if (= (logand e 1) 0)
                      0
                      (let ((pa0 (logior (logand e ,tmask) off)) (len rem))
                        (declare (type u64 pa0 len))
                        (loop
                          (when (>= len max) (return))
                          (let* ((run (ldb (byte ,(- sb 1) 1) e)) (k2 (+ key run 1)))
                            (declare (type u32 run) (type u64 k2))
                            (setq len (+ len (* run ,page)))
                            (when (or (>= len max) (> k2 ,(- (ash 1 kb) 1))) (return))
                            (let ((e2 (,(sym "GET") k2)))
                              (declare (type u64 e2))
                              (when (or (= (logand e2 1) 0)
                                        (/= (logand e2 ,tmask) (+ (logand e ,tmask) (* (+ run 1) ,page))))
                                (return))
                              (setq key k2 e e2 len (+ len ,page)))))
                        (logior (ash (min len max) 64) pa0)))))))
          (if (pt-arena-p tb)
              `((defun ,(sym "MAP") (va pa size word)
                  (declare (type u64 va pa size word))
                  (if (= size 0)
                      1
                      (let* ((k0 (ldb (byte ,kb ,sb) va)) (kl (ldb (byte ,kb ,sb) (- (+ va size) 1)))
                             (t0 (ash pa ,(- sb))) (d (ash k0 ,(- lb))) (need 0)
                             (bulk (if (> (+ (- kl k0) 1) ,flush-thresh) 1 0)))
                        (declare (type u32 k0 kl d need) (type u64 t0) (type u8 bulk))
                        (loop
                          (when (= (aref ,dir d) 0) (setq need (+ need 1)))
                          (when (>= d (ash kl ,(- lb))) (return))
                          (setq d (+ d 1)))
                        (if (> need (+ ,nfree (- ,chunks ,top)))
                            ,(pt-full-form tb)
                            (progn
                              (setq d (ash k0 ,(- lb)))
                              (loop
                                (let* ((c (,(sym "CHUNK") (ash d ,lb) 1))
                                       (lo (if (= d (ash k0 ,(- lb))) (logand k0 ,lmask) 0))
                                       (hi (if (= d (ash kl ,(- lb))) (logand kl ,lmask) ,lmask))
                                       (j lo))
                                  (declare (type u32 c lo hi j))
                                  (loop
                                    (let* ((key (logior (ash d ,lb) j))
                                           (ent (logior word (logand (ash (+ t0 (- key k0)) ,sb) ,tmask))))
                                      (declare (type u32 key) (type u64 ent))
                                      (if (= bulk 0)
                                          (,(sym "PUT") c key ent)
                                          (,(sym "PUT-RAW") c key ent)))
                                    (when (>= j hi) (return))
                                    (setq j (+ j 1)))
                                  (,(sym "REHINT") c hi lo))
                                (when (>= d (ash kl ,(- lb))) (return))
                                (setq d (+ d 1)))
                              (when (= bulk 1) (,(sym "TLB-FLUSH")))
                              ,@(pt-change-hook tb 'va 'size)
                              1)))))
                (defun ,(sym "CHANGE") (va size op only pa and-m or-m)
                  (declare (type u64 va size pa and-m or-m) (type u8 op only))
                  (when (> size 0)
                    (let* ((k0 (ldb (byte ,kb ,sb) va)) (kl (ldb (byte ,kb ,sb) (- (+ va size) 1)))
                           (t0 (ash pa ,(- sb))) (d (ash k0 ,(- lb)))
                           (bulk (if (> (+ (- kl k0) 1) ,flush-thresh) 1 0)))
                      (declare (type u32 k0 kl d) (type u64 t0) (type u8 bulk))
                      (loop
                        (let ((c (aref ,dir d)))
                          (declare (type u32 c))
                          (when (/= c 0)
                            (let* ((lo (if (= d (ash k0 ,(- lb))) (logand k0 ,lmask) 0))
                                   (hi (if (= d (ash kl ,(- lb))) (logand kl ,lmask) ,lmask))
                                   (j lo) (base (ash (- c 1) ,lb)))
                              (declare (type u32 lo hi j base))
                              (loop
                                (let* ((key (logior (ash d ,lb) j)) (e (aref ,leaf (+ base j))))
                                  (declare (type u32 key) (type u64 e))
                                  (when (and (/= (logand e 1) 0)
                                             (or (= only 0)
                                                 (= (logand e ,tmask) (logand (ash (+ t0 (- key k0)) ,sb) ,tmask))))
                                    (if (= op 0)
                                        (if (= bulk 0)
                                            (,(sym "DROP") c key)
                                            (,(sym "DROP-RAW") c key))
                                        (progn
                                          (setf (aref ,leaf (+ base j)) (logior (logand e and-m) or-m))
                                          (when (= bulk 0)
                                            (setf (aref ,tlb-arr ,(pt-tlb-idx-form spec 'key)) 0))))))
                                (when (>= j hi) (return))
                                (setq j (+ j 1)))
                              (when (= (aref ,dir d) c) (,(sym "REHINT") c hi lo)))))
                        (when (>= d (ash kl ,(- lb))) (return))
                        (setq d (+ d 1)))
                      (when (= bulk 1) (,(sym "TLB-FLUSH"))))
                    ,@(pt-change-hook tb 'va 'size))
                  nil))
              ;; a guest's table: the index is a cache, filled by a walk
              `((defun ,(sym "FILL") (va)
                  (declare (type u64 va))
                  (let ((e ,(pt-layouts
                             tb (lambda (f k)
                                  (declare (ignore k))
                                  (pt-walk-form tb f 'va 0
                                                (lambda (pa le p)
                                                  (declare (ignore p))
                                                  `(logior 1 (logand ,pa ,tmask)
                                                           ,@(mapcar (lambda (x) `(ash ,(pt-get (car x) le) ,(cdr x)))
                                                                     (pt-sparse-attr-layout tb))))
                                                (lambda (lv rs) `(progn (setq ,(pt-var name "WHY") (logior (ash ,lv 4) ,rs)) 0))
                                                :checks nil)))))
                    (declare (type u64 e))
                    (when (/= e 0)
                      (let* ((key (ldb (byte ,kb ,sb) va)) (c (,(sym "CHUNK") key 1)))
                        (declare (type u32 key c))
                        (when (= c 0)                ; full: every entry goes, as a TLB's
                          (,(sym "RESET"))
                          (setq c (,(sym "CHUNK") key 1)))
                        (,(sym "PUT-RAW") c key e)
                        (,(sym "REHINT") c (logand key ,lmask) (logand key ,lmask))
                        (let ((gen ,tlb-gen))
                          (declare (type u64 gen))
                          ,(pt-tlb-store-form tb spec tlb-arr tlb-val 'gen 'key 'e))))
                    e))
                (defun ,(sym "INVALIDATE") (va all)
                  (declare (type u64 va) (type u8 all))
                  (if (= all 1)
                      (,(sym "RESET"))
                      (let* ((key (ldb (byte ,kb ,sb) va)) (c (aref ,dir (ash key ,(- lb)))))
                        (declare (type u32 key c))
                        (setf (aref ,tlb-arr ,(pt-tlb-idx-form spec 'key)) 0)
                        (when (/= c 0)
                          (,(sym "DROP-RAW") c key)
                          (when (/= (aref ,dir (ash key ,(- lb))) 0)
                            (,(sym "REHINT") c (logand key ,lmask) (logand key ,lmask))))))
                  nil)))
          `((defun ,(sym "SET-LAYOUT") (k)
              (declare (type u8 k))
              (cond ((>= k ,(length fs)) 0)
                    ((= k ,(pt-var name "LAYOUT")) 1)
                    ((/= ,top ,nfree) 0)
                    (t (,(sym "TLB-FLUSH"))
                       (setq ,top 0 ,nfree 0 ,(pt-var name "LAYOUT") k)
                       1))))))))))

(defmacro defpt (name &key format storage root (arena-base 0) bounds form fault miss full on-change (target '(:wide 64)) tlb-bits)
  "a page table, see the header"
  (let* ((who (format nil "DEFPT ~S" name))
         (fnames (if (listp format) format (list format)))
         (fs (mapcar #'pt-format fnames))
         (f0 (first fs))
         (fm (let ((x (if form
                          (if (or (keywordp form) (and (consp form) (eq (car form) 'pt-build-form)))
                              (macroexpand form)
                              (error "~A: the :form ~S is not a build constant" who form))
                          (pt-default-form name))))
               (unless (member x '(:fine :sparse)) (error "~A: the :form ~S is not :fine or :sparse" who x))
               x))
         (cover (getf bounds :cover))
         (cover-v (cond ((null cover) nil)
                        ((integerp cover) cover)
                        ((and (symbolp cover) (constantp cover)) (symbol-value cover))
                        (t (error "~A: the :cover ~S is not a constant" who cover))))
         (tb (list :name name :formats fnames :storage storage :root root :arena-base arena-base
                   :cover cover-v :leaf-bits (getf bounds :leaf-bits 12) :form fm :fault fault :miss miss
                   :full full :on-change on-change :target target :tlb-bits tlb-bits)))
    (when tlb-bits
      (unless (and (integerp tlb-bits) (<= 1 tlb-bits 20))
        (error "~A: :tlb-bits ~S is not an integer in 1..20" who tlb-bits)))
    (unless (member (first storage) '(:arena :bus)) (error "~A: the :storage ~S is not (:arena) or (:bus prefix)" who storage))
    (dolist (f (rest fs))
      (unless (and (= (getf f :va-bits) (getf f0 :va-bits)) (= (getf f :eb) (getf f0 :eb))
                   (equal (mapcar #'first (getf f :pages)) (mapcar #'first (getf f0 :pages)))
                   (eq (getf (second (getf f :levels)) :entry) (getf (second (getf f0 :levels)) :entry)))
        (error "~A: the formats ~S differ in more than their levels' bits" who fnames)))
    (when (and (eq (first storage) :bus) (null root)) (error "~A: a (:bus ...) table needs its :root" who))
    (when (and (eq (first storage) :arena) (eq fm :fine))
      (dolist (f fs)
        (dolist (p (getf f :pages))
          (let ((nf (pt-find (pt-top f) :next (first p))) (tbytes (* (getf f :eb) (ash 1 (pt-ix-bits f 1 (first p))))))
            (when (> (getf nf :shift 0) (pt-log2 tbytes))
              (error "~A: a table of ~S pages has ~D bytes, and the :next field ~S keeps addresses of ~D bits and more: the arena cannot place it"
                     who (first p) tbytes (getf nf :name) (getf nf :shift 0)))))))
    (when (and (or (eq (first storage) :arena) (eq fm :sparse)) (null cover-v))
      (error "~A: the table has an arena and no :bounds (:cover BYTES): the build cannot size it" who))
    (when (eq fm :sparse)
      (let ((kb (- (getf f0 :va-bits) (pt-page-bits f0 (pt-small f0)))))
        (when (> kb 32)
          (error "~A: the sparse form's key, the small page's number, has ~D bits: more than 32" who kb))
        (unless (< (getf tb :leaf-bits) kb) (error "~A: :leaf-bits ~S, not less than the key's ~D bits" who (getf tb :leaf-bits) kb))))
    (when (and (or (eq fm :fine) (getf f0 :faults)) (null fault)) (error "~A: the ~S form needs a :fault hook" who fm))
    (when (and (eq fm :sparse) (null (getf f0 :faults)) (null miss)) (error "~A: the sparse form needs a :miss hook" who))
    (setf (gethash name *pt-tables*) tb)
    (let* ((r (cond ((eq fm :sparse) (pt-sparse-defs tb))
                    ((eq (first storage) :arena) (pt-fine-defs tb))
                    (t (cons 0 (pt-gvar (pt-var name "FULL") 'u32)))))
           (bytes (car r)) (limit (getf (find-model 'build nil) :mem-size)))
      (setq *pt-arena-bytes* (+ *pt-arena-bytes* bytes))
      (when (and limit (> *pt-arena-bytes* limit))
        (error "~A: the page tables' arenas need ~D bytes, more than the build's ~D bytes of memory (:mem-size): smaller :bounds or the sparse form"
               who *pt-arena-bytes* limit))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (setf (gethash ',name *pt-tables*) ',tb))
         ,@(pt-gvar (pt-var name "LAYOUT") 'u8)
         ,@(cdr r)
         ',name))))
