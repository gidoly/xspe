;;;; rtti.lisp - a program's C++ classes from its vtables and type information, read as its ABI says.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The facts of a program's C++ classes, for the solver's devirtualisation
;;;; (docs/rec.md, "Solver strategies") and for hooks on virtual methods
;;;; (src/core/hook.lisp, :via :vtable). Everything about the layout is the
;;;; ABI's (src/core/abi.lisp, :object-model): where the vptr sits, the
;;;; vtable's slots, how an entry or a function pointer gives code (an
;;;; address, an address with a mode bit, a relative offset, a descriptor),
;;;; and how the type information links a class to its bases (Itanium's
;;;; __class_type_info, __si_class_type_info, __vmi_class_type_info; MSVC's
;;;; Complete Object Locator, ClassHierarchyDescriptor and BaseClassArray).
;;;; This file has no case for an architecture or a compiler: it has one for
;;;; each :kind of layout, and every offset and size comes from the facts.
;;;;
;;;;   (define-rtti PREFIX :abi ABI [:variant V] :read READ [:classes N :vtables N :bases N :sites N])
;;;;
;;;; makes the reader of ABI's model (its VARIANT's, abi-object-model) as
;;;; run-time functions and tables named from PREFIX (each %R-NAME below is
;;;; PREFIX-NAME; a machine makes one, a test one for each ABI it tries). READ
;;;; is the machine's: (READ BYTES ADDRESS), the guest's unsigned value of
;;;; BYTES bytes at ADDRESS in its byte order. The ranges a machine gives
;;;; (PREFIX-RANGES image-lo image-hi ro-lo ro-hi code-lo code-hi): the
;;;; module's image (read only inside it), its read-only data (where the
;;;; tables are looked for, and whose words are facts: docs/relaxations.md,
;;;; "Read-only data is immutable") and its code (where a slot's function
;;;; must be).
;;;;
;;;; Bounds and lookups. Each of :classes, :vtables, :bases and :sites is a
;;;; table's capacity, from 1 to +RTTI-MAX-ENTRIES+ (else DEFINE-RTTI refuses
;;;; it, naming the value and the bound), in PREFIX-MAX-CLASSES and the
;;;; others. An entry past a capacity is refused and counted in
;;;; PREFIX-REFUSED (0 vtables, 1 classes, 2 bases, 3 hook sites: each a count
;;;; of refused additions), never written past the table. The lookups by
;;;; address go through an index, not a walk: a vtable by its address point
;;;; (PREFIX-VTABLE-OF, which the scan asks at each vtable it finds and the
;;;; fold at each value it follows), a class by its type information's address
;;;; (PREFIX-CLASS) and by its name's hash (PREFIX-CLASS-BY-HASH). Each index
;;;; is open addressing over twice its table's capacity (linear probing from a
;;;; multiplicative hash, 0 an empty slot, else the entry's index + 1), so a
;;;; probe always meets an empty slot, and is bounded by the index's size
;;;; anyway; an entry whose key is already there is not added, so a lookup
;;;; answers the first entry added with that key, as a walk over the table
;;;; would.
;;;;
;;;; Discovery. With symbols the loader gives what they name: the type_info
;;;; classes' vtables (PREFIX-SET-TYPEINFO-VTABLE kind address, the _ZTV
;;;; symbol's address, from :typeinfo-vtables) and the classes' vtables
;;;; (PREFIX-ADD-VTABLE-SYMBOL, a _ZTV or ??_7 symbol). Without them
;;;; (PREFIX-LEARN, Itanium): every word of the read-only data that is
;;;; followed by a pointer to a class name (:names: a mangled name's first
;;;; characters) is a type_info's vptr; its shape (a base type_info after
;;;; the name: __si; a flags word, a count and base type_infos: __vmi; else
;;;; __class) votes for its kind, and each kind's vtable is the one with the
;;;; most votes. Then PREFIX-SCAN finds the vtables: Itanium, a slot whose
;;;; word before is a known type_info and whose word before that an offset to
;;;; top, then slots while each gives code; MSVC, a word that points at a
;;;; Complete Object Locator whose signature and self reference hold, then
;;;; slots while each gives code. PREFIX-FINISH reads each class's bases
;;;; (Itanium: from its type_info; MSVC: its ClassHierarchyDescriptor's
;;;; BaseClassArray, every base), counts each class's derived classes, and
;;;; groups the classes into hierarchies (the classes linked by bases).
;;;;
;;;; Devirtualisation (PREFIX-DEVIRT FACT VPTR SLOT-OFFSET): a virtual call
;;;; loads a slot at SLOT-OFFSET bytes from a vptr and calls it. FACT says
;;;; what the caller knows of the vptr: 1 its value, proven (a constructor
;;;; stored that vtable's address, or a constant: the call is direct, the
;;;; vtable is read-only), 2 its value seen when the code was translated (a
;;;; load from an object the solver knows: the call is guarded, the vptr
;;;; compared with that value and the indirect call where it differs), 0 not
;;;; known. -> 0 none, 1 direct, 2 guarded on the vptr = PREFIX-GUARD, 3
;;;; guarded on the slot's value = PREFIX-TARGET (several vtables, one
;;;; function); the target in PREFIX-TARGET (a descriptor's TOC in
;;;; PREFIX-TOC), and why in PREFIX-WHY: 1 the vptr proven, 2 a leaf class (no
;;;; class derives from it), 3 one implementation of the slot across its
;;;; hierarchy, 4 a vptr seen and neither, 5 the only vtable that has the
;;;; slot, 6 every vtable that has the slot gives the same function. With no
;;;; class derived from it a leaf class is final for the solver: the class
;;;; hierarchy is closed (docs/relaxations.md).
;;;;
;;;; Hooks on a virtual method (PREFIX-HOOK-SLOTS CLASS SLOT): the addresses
;;;; of the slot words to rewrite, in PREFIX-SITES: the slot in the class's
;;;; primary vtable and in each primary vtable of a class derived from it
;;;; that does not override it (docs/relaxations.md, "RTTI and vtables are
;;;; intrusive"). A declaration names its class by its name in the type
;;;; information; at run time a name is its RTTI-NAME-HASH (FNV-1a, 64 bits),
;;;; which PREFIX-CLASS-BY-HASH finds.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rtti-name-hash (name)
    "FNV-1a (64 bits) of NAME's bytes: a class's name in the type information as a run-time value"
    (let ((h #xCBF29CE484222325))
      (loop for ch across name
            do (setq h (ldb (byte 64 0) (* (logxor h (char-code ch)) #x100000001B3))))
      h))

  (defun rtti-rename (form prefix)
    "FORM with each symbol named %R-NAME made PREFIX-NAME, in PREFIX's package"
    (cond ((and (symbolp form) (not (keywordp form)) form
                (> (length (symbol-name form)) 3) (string= "%R-" (symbol-name form) :end2 3))
           (intern (format nil "~A-~A" (symbol-name prefix) (subseq (symbol-name form) 3)) (symbol-package prefix)))
          ((consp form) (cons (rtti-rename (car form) prefix) (rtti-rename (cdr form) prefix)))
          (t form)))

  (defun rtti-fact (plist key what)
    (let ((v (getf plist key :absent)))
      (when (eq v :absent) (error "define-rtti: the object model gives no ~(~A~) of ~A" key what))
      v))

  (defconstant +rtti-max-entries+ (ash 1 20)
    "the most entries of one table of a reader: indices are u32 (#xFFFFFFFF none) and each index is twice its
     table's capacity, so 2^21 slots of u32 at most")

  (defun rtti-capacity (key n)
    "N, a table's capacity given as KEY, when it is an integer from 1 to +RTTI-MAX-ENTRIES+; else refused"
    (unless (and (integerp n) (<= 1 n +rtti-max-entries+))
      (error "define-rtti: ~(~S~) ~S is outside 1 to ~D, a reader table's bound" key n +rtti-max-entries+))
    n)

  (defun rtti-index-forms (index find put clear keys capacity)
    "the forms of the index INDEX over the key array KEYS of a table of CAPACITY entries (header, \"Bounds and
     lookups\"): FIND (KEY) -> the first entry whose key is KEY, #xFFFFFFFF none; PUT (KEY I) adds entry I;
     CLEAR () empties it"
    (let* ((bits (integer-length (1- (* 2 capacity)))) (size (ash 1 bits)) (mask (1- size))
           (slot `(ash (wrap 64 (* key #x9E3779B97F4A7C15)) ,(- bits 64))))
      `((declaim (type (simple-array u32 (,size)) ,index))
        (defparameter ,index (make-array ,size :element-type '(unsigned-byte 32) :initial-element 0)
          "0 an empty slot, else an entry's index + 1")
        (defun ,find (key)
          "the first entry whose key is KEY, #xFFFFFFFF none: probed from KEY's slot to an empty one"
          (declare (type u64 key))
          (let ((s ,slot) (n 0) (r #xFFFFFFFF))
            (declare (type u32 s n r))
            (loop while (< n ,size)
                  do (let ((e (aref ,index s)))
                       (declare (type u32 e))
                       (cond ((= e 0) (setq n ,size))
                             ((= (aref ,keys (- e 1)) key) (setq r (- e 1) n ,size))
                             (t (setq s (logand (+ s 1) ,mask) n (+ n 1))))))
            r))
        (defun ,put (key i)
          "entry I, whose key is KEY, in the index, unless an entry with that key is there (the first stays)"
          (declare (type u64 key) (type u32 i))
          (let ((s ,slot) (n 0))
            (declare (type u32 s n))
            (loop while (< n ,size)
                  do (let ((e (aref ,index s)))
                       (declare (type u32 e))
                       (cond ((= e 0) (setf (aref ,index s) (+ i 1)) (setq n ,size))
                             ((= (aref ,keys (- e 1)) key) (setq n ,size))
                             (t (setq s (logand (+ s 1) ,mask) n (+ n 1))))))
            nil))
        (defun ,clear ()
          (dotimes (k ,size) (setf (aref ,index k) 0))
          nil)))))

(defmacro define-rtti (prefix &key abi variant read (classes 8192) (vtables 16384) (bases 16384) (sites 256))
  (let* ((classes (rtti-capacity :classes classes)) (vtables (rtti-capacity :vtables vtables))
         (bases (rtti-capacity :bases bases)) (sites (rtti-capacity :sites sites))
         (methods (min 16384 (max 16 (* 4 vtables))))
         (mht-sz (let ((p 32)) (loop while (< p (* 2 methods)) do (setq p (* p 2))) p))
         (om (or (abi-object-model abi variant)
                 (error "define-rtti: the ABI ~(~A~) has no C++ object model (src/core/abi.lisp)" abi)))
         (kind (getf om :kind))
         (w (rtti-fact om :pointer-bytes abi))
         (vt (rtti-fact om :vtable abi))
         (slot0 (getf vt :slot0)) (sb (getf vt :slot-bytes))
         (entries (getf om :entries))
         (rel (and (consp entries) (eq (first entries) :relative)))
         (fp (getf om :function-pointer))
         (desc (eq (getf fp :kind) :descriptor))
         (mode-bit (getf fp :mode-bit))
         (ti (getf om :typeinfo))
         (names (getf om :names))
         (r read))
    (unless (member kind '(:itanium :msvc)) (error "define-rtti: no reader for the layout ~S" kind))
    (rtti-rename
     `(progn
        (declaim (type u64 %r-img-lo %r-img-hi %r-ro-lo %r-ro-hi %r-code-lo %r-code-hi %r-target %r-guard %r-toc
                       %r-base)
                 (type u32 %r-ncls %r-nvt %r-nbase %r-nsites %r-nmethods %r-methods-refused) (type u8 %r-why)
                 (type (simple-array u64 (,methods)) %r-methods)
                 (type (simple-array u64 (,mht-sz)) %r-mht)
                 (type (simple-array u64 (,classes)) %r-cls-ti %r-cls-aux %r-cls-hash)
                 (type (simple-array u32 (,classes)) %r-cls-base0 %r-cls-nbase %r-cls-derived %r-cls-root %r-cls-vt)
                 (type (simple-array u8 (,classes)) %r-cls-kind)
                 (type (simple-array u64 (,bases)) %r-base-ti)
                 (type (simple-array u32 (,bases)) %r-base-cls)
                 (type (simple-array u64 (,vtables)) %r-vt-ap %r-vt-top)
                 (type (simple-array u32 (,vtables)) %r-vt-class %r-vt-nslots)
                 (type (simple-array u64 (4)) %r-tiv)
                 (type (simple-array u64 (,sites)) %r-sites)
                 (type (simple-array u32 (64)) %r-stack) (type (simple-array u64 (8)) %r-xs)
                 (type (simple-array u32 (32)) %r-votes) (type (simple-array u32 (4)) %r-refused))
        (defconstant %r-max-vtables ,vtables) (defconstant %r-max-classes ,classes)
        (defconstant %r-max-bases ,bases) (defconstant %r-max-sites ,sites)
        (defconstant %r-max-methods ,methods)
        (defparameter %r-methods (make-array ,methods :element-type '(unsigned-byte 64) :initial-element 0))
        (defparameter %r-mht (make-array ,mht-sz :element-type '(unsigned-byte 64) :initial-element 0))
        (defparameter %r-nmethods 0)
        (defparameter %r-methods-refused 0)
        (defparameter %r-refused (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
          "the additions refused past a capacity: 0 vtables, 1 classes, 2 bases, 3 hook sites")
        (defparameter %r-stack (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
        (defparameter %r-xs (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)
          "%R-LEARN's vptrs of type_infos")
        (defparameter %r-votes (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
          "their votes, 4 a vptr: none, __class, __si, __vmi")
        (defparameter %r-img-lo 0) (defparameter %r-img-hi 0) (defparameter %r-ro-lo 0) (defparameter %r-ro-hi 0)
        (defparameter %r-code-lo 0) (defparameter %r-code-hi 0)
        (defparameter %r-base 0 "the image base MSVC's references are relative to")
        (defparameter %r-ncls 0 "classes")
        (defparameter %r-cls-ti (make-array ,classes :element-type '(unsigned-byte 64) :initial-element 0)
          "each class's type information: Itanium its type_info, MSVC its TypeDescriptor")
        (defparameter %r-cls-aux (make-array ,classes :element-type '(unsigned-byte 64) :initial-element 0)
          "MSVC: its ClassHierarchyDescriptor (0 none read)")
        (defparameter %r-cls-hash (make-array ,classes :element-type '(unsigned-byte 64) :initial-element 0)
          "its name's RTTI-NAME-HASH")
        (defparameter %r-cls-kind (make-array ,classes :element-type '(unsigned-byte 8) :initial-element 0)
          "Itanium 1 __class, 2 __si, 3 __vmi; MSVC 4; 0 not read")
        (defparameter %r-cls-base0 (make-array ,classes :element-type '(unsigned-byte 32) :initial-element 0))
        (defparameter %r-cls-nbase (make-array ,classes :element-type '(unsigned-byte 32) :initial-element 0))
        (defparameter %r-cls-derived (make-array ,classes :element-type '(unsigned-byte 32) :initial-element 0)
          "how many classes name it as a base")
        (defparameter %r-cls-root (make-array ,classes :element-type '(unsigned-byte 32) :initial-element 0)
          "its hierarchy (a class of it)")
        (defparameter %r-cls-vt (make-array ,classes :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
          "its primary vtable, #xFFFFFFFF none found")
        (defparameter %r-nbase 0)
        (defparameter %r-base-ti (make-array ,bases :element-type '(unsigned-byte 64) :initial-element 0))
        (defparameter %r-base-cls (make-array ,bases :element-type '(unsigned-byte 32) :initial-element 0))
        (defparameter %r-nvt 0 "vtables")
        (defparameter %r-vt-ap (make-array ,vtables :element-type '(unsigned-byte 64) :initial-element 0)
          "each vtable's address point (the vptr's value)")
        (defparameter %r-vt-top (make-array ,vtables :element-type '(unsigned-byte 64) :initial-element 0)
          "its offset to top (Itanium) or the vfptr's offset in the object (MSVC): 0 a primary vtable")
        (defparameter %r-vt-class (make-array ,vtables :element-type '(unsigned-byte 32) :initial-element 0))
        (defparameter %r-vt-nslots (make-array ,vtables :element-type '(unsigned-byte 32) :initial-element 0))
        (defparameter %r-tiv (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
          "Itanium: the address points of the vtables of __class (1), __si (2) and __vmi (3) type_info")
        (define-tls %r-target %r-guard %r-toc %r-why)
        (defparameter %r-target 0) (defparameter %r-guard 0) (defparameter %r-toc 0) (defparameter %r-why 0)
        (defparameter %r-nsites 0)
        (defparameter %r-sites (make-array ,sites :element-type '(unsigned-byte 64) :initial-element 0))
        ;; the lookups' indexes (header, "Bounds and lookups")
        ,@(rtti-index-forms '%r-vt-index '%r-vt-find '%r-vt-put '%r-vt-clear '%r-vt-ap vtables)
        ,@(rtti-index-forms '%r-cls-index '%r-cls-find '%r-cls-put '%r-cls-clear '%r-cls-ti classes)
        ,@(rtti-index-forms '%r-name-index '%r-name-find '%r-name-put '%r-name-clear '%r-cls-hash classes)

        (defun %r-reset ()
          (setq %r-ncls 0 %r-nvt 0 %r-nbase 0 %r-nsites 0 %r-nmethods 0 %r-methods-refused 0)
          (dotimes (k 4) (setf (aref %r-tiv k) 0 (aref %r-refused k) 0))
          (dotimes (k ,classes) (setf (aref %r-cls-vt k) #xFFFFFFFF))
          (%r-vt-clear) (%r-cls-clear) (%r-name-clear)
          nil)

        (defun %r-refuse (k)
          "one more addition refused past the capacity K counts (%R-REFUSED)"
          (declare (type u8 k))
          (setf (aref %r-refused k) (min #xFFFFFFFF (+ (aref %r-refused k) 1)))
          nil)

        (defun %r-ranges (img-lo img-hi ro-lo ro-hi code-lo code-hi)
          (declare (type u64 img-lo img-hi ro-lo ro-hi code-lo code-hi))
          (setq %r-img-lo img-lo %r-img-hi img-hi %r-ro-lo ro-lo %r-ro-hi ro-hi %r-code-lo code-lo %r-code-hi code-hi
                %r-base img-lo)
          nil)

        (defun %r-in (a lo hi n)
          "1 when the N bytes at A are in [LO, HI)"
          (declare (type u64 a lo hi n))
          (if (and (>= a lo) (< a hi) (<= n (- hi a))) 1 0))

        (defun %r-word (a) (declare (type u64 a)) (the u64 (,r ,w a)))
        (defun %r-u32 (a) (declare (type u64 a)) (the u64 (,r 4 a)))

        (defun %r-code-p (a) (declare (type u64 a)) (%r-in a %r-code-lo %r-code-hi 1))

        (defun %r-fn (p)
          "the code a function pointer P gives (:function-pointer), 0 when none; a descriptor's TOC in %R-TOC"
          (declare (type u64 p))
          ,(cond (desc `(if (= (%r-in p %r-img-lo %r-img-hi ,(+ (max (getf fp :entry) (getf fp :toc))
                                                                    (getf fp :word-bytes))) 1)
                            (progn (setq %r-toc (,r ,(getf fp :word-bytes) (wrap 64 (+ p ,(getf fp :toc)))))
                                   (,r ,(getf fp :word-bytes) (wrap 64 (+ p ,(getf fp :entry)))))
                            0))
                 (mode-bit `(logand p ,(ldb (byte 64 0) (lognot (ash 1 mode-bit)))))
                 (t 'p)))

        (defun %r-slot-raw (ap i)
          "the I-th slot's entry of the vtable whose address point is AP, as a function pointer"
          (declare (type u64 ap) (type u32 i))
          ,(if rel
               `(wrap 64 (+ ap (sext 32 (,r 4 (wrap 64 (+ ap ,slot0 (* i ,sb)))))))
               `(,r ,sb (wrap 64 (+ ap ,slot0 (* i ,sb))))))

        (defun %r-slot (ap i)
          "the code the I-th slot of the vtable at AP gives"
          (declare (type u64 ap) (type u32 i))
          (%r-fn (%r-slot-raw ap i)))

        (defun %r-nslots (ap)
          "how many slots from AP give code, in the read-only data"
          (declare (type u64 ap))
          (let ((n 0))
            (declare (type u32 n))
            (loop while (and (< n 4096) (= (%r-in (wrap 64 (+ ap ,slot0 (* n ,sb))) %r-ro-lo %r-ro-hi ,sb) 1)
                             (= (%r-code-p (%r-slot ap n)) 1))
                  do (setq n (+ n 1)))
            n))

        (defun %r-name-p (a)
          "1 when A holds a class's name in the type information (:names, then printable bytes to a NUL)"
          (declare (type u64 a))
          (if (and (= (%r-in a %r-img-lo %r-img-hi 8) 1)
                   (or ,@(mapcar (lambda (nm)
                                   `(and ,@(loop for ch across nm for k from 0
                                                 collect `(= (,r 1 (wrap 64 (+ a ,k))) ,(char-code ch)))))
                                 names)))
              (let ((k 0) (ok 0))
                (declare (type u64 k) (type u8 ok))
                (loop while (and (< k 1024) (= ok 0) (= (%r-in (wrap 64 (+ a k)) %r-img-lo %r-img-hi 1) 1))
                      do (let ((c (,r 1 (wrap 64 (+ a k)))))
                           (cond ((= c 0) (setq ok (if (>= k 2) 1 2)))
                                 ((or (< c 33) (> c 126)) (setq ok 2))
                                 (t (setq k (+ k 1))))))
                (if (= ok 1) 1 0))
              0))

        (defun %r-hash (a)
          "the RTTI-NAME-HASH of the NUL-ended name at A"
          (declare (type u64 a))
          (let ((h #xCBF29CE484222325) (k 0))
            (declare (type u64 h k))
            (loop while (and (< k 1024) (/= (,r 1 (wrap 64 (+ a k))) 0))
                  do (setq h (wrap 64 (* (logxor h (,r 1 (wrap 64 (+ a k)))) #x100000001B3)) k (+ k 1)))
            h))

        (defun %r-class (ti kind)
          "the class whose type information is at TI (added, of KIND, when new); #xFFFFFFFF when the table is full
           (refused, counted)"
          (declare (type u64 ti) (type u8 kind))
          (let ((c (%r-cls-find ti)))
            (declare (type u32 c))
            (when (= c #xFFFFFFFF)
              (if (< %r-ncls ,classes)
                  (progn
                    (setq c %r-ncls %r-ncls (+ %r-ncls 1))
                    (setf (aref %r-cls-ti c) ti (aref %r-cls-kind c) kind (aref %r-cls-aux c) 0
                          (aref %r-cls-nbase c) 0 (aref %r-cls-derived c) 0 (aref %r-cls-root c) c
                          (aref %r-cls-vt c) #xFFFFFFFF
                          (aref %r-cls-hash c)
                          (%r-hash ,(if (eq kind :itanium)
                                        `(%r-word (wrap 64 (+ ti ,(getf ti :name))))
                                        `(wrap 64 (+ ti ,(getf (getf om :type-descriptor) :name))))))
                    (%r-cls-put ti c)
                    (%r-name-put (aref %r-cls-hash c) c))
                  (%r-refuse 1)))
            c))

        (defun %r-add-vtable (ap top c n)
          "the vtable whose address point is AP, of class C (#xFFFFFFFF none), N slots; refused, counted, when the
           table is full"
          (declare (type u64 ap top) (type u32 c n))
          (if (< %r-nvt ,vtables)
              (progn
                (setf (aref %r-vt-ap %r-nvt) ap (aref %r-vt-top %r-nvt) top (aref %r-vt-class %r-nvt) c
                      (aref %r-vt-nslots %r-nvt) n)
                (when (and (= top 0) (/= c #xFFFFFFFF) (= (aref %r-cls-vt c) #xFFFFFFFF))
                  (setf (aref %r-cls-vt c) %r-nvt))
                (%r-vt-put ap %r-nvt)
                (setq %r-nvt (+ %r-nvt 1)))
              (%r-refuse 0))
          nil)

        (defun %r-push-base (c b)
          "B, a type information's address (Itanium a type_info, MSVC a TypeDescriptor), a base of class C; refused,
           counted, when the table is full"
          (declare (type u32 c) (type u64 b))
          (if (< %r-nbase ,bases)
              (progn (setf (aref %r-base-ti %r-nbase) b)
                     (setq %r-nbase (+ %r-nbase 1))
                     (setf (aref %r-cls-nbase c) (+ (aref %r-cls-nbase c) 1)))
              (%r-refuse 2))
          nil)

        (defun %r-vtable-of (ap)
          "the vtable whose address point is AP (the first added), #xFFFFFFFF none"
          (declare (type u64 ap))
          (%r-vt-find ap))

        ,@(if (eq kind :itanium)
              (itanium-rtti-forms om ti r w rel)
              (msvc-rtti-forms om r))

        (defun %r-finish ()
          "every class's bases (and their classes), derived counts and hierarchies"
          (let ((i 0))
            (declare (type u32 i))
            (loop while (< i %r-ncls) do (%r-read-bases i) (setq i (+ i 1))))
          (dotimes (b %r-nbase) (setf (aref %r-base-cls b) (%r-class (aref %r-base-ti b) 0)))
          (dotimes (c %r-ncls)
            (dotimes (j (aref %r-cls-nbase c))
              (let ((b (aref %r-base-cls (+ (aref %r-cls-base0 c) j))))
                (when (/= b #xFFFFFFFF)
                  (setf (aref %r-cls-derived b) (+ (aref %r-cls-derived b) 1))
                  ;; one hierarchy: the roots joined
                  (let ((x (%r-root c)) (y (%r-root b)))
                    (unless (= x y) (setf (aref %r-cls-root (max x y)) (min x y))))))))
          (dotimes (c %r-ncls) (setf (aref %r-cls-root c) (%r-root c)))
          nil)

        (defun %r-root (c)
          (declare (type u32 c))
          (let ((x c))
            (declare (type u32 x))
            (loop while (/= (aref %r-cls-root x) x) do (setq x (aref %r-cls-root x)))
            x))

        (defun %r-is-a (d c)
          "1 when the class D is C or derives from it (through the bases read)"
          (declare (type u32 d c))
          (let ((stack %r-stack) (sp 1) (steps 0) (hit 0))
            (declare (type u32 sp steps) (type u8 hit))
            (setf (aref stack 0) d)
            (loop while (and (> sp 0) (= hit 0) (< steps 4096))
                  do (setq sp (- sp 1) steps (+ steps 1))
                     (let ((x (aref stack sp)))
                       (if (= x c)
                           (setq hit 1)
                           (dotimes (j (aref %r-cls-nbase x))
                             (when (< sp 64)
                               (let ((b (aref %r-base-cls (+ (aref %r-cls-base0 x) j))))
                                 (unless (= b #xFFFFFFFF) (setf (aref stack sp) b) (setq sp (+ sp 1)))))))))
            hit))

        (defun %r-single-p (v i)
          "1 when every primary vtable of the hierarchy of vtable V's class that has slot I gives V's function there"
          (declare (type u32 v i))
          (let ((c (aref %r-vt-class v)) (f (%r-slot (aref %r-vt-ap v) i)) (ok 0))
            (declare (type u32 c) (type u64 f) (type u8 ok))
            ;; a vtable of no known class (no RTTI) has no hierarchy to tell
            (unless (= c #xFFFFFFFF)
              (setq ok 1)
              (dotimes (u %r-nvt)
                (let ((d (aref %r-vt-class u)))
                  (when (and (= ok 1) (/= d #xFFFFFFFF) (= (aref %r-vt-top u) 0) (> (aref %r-vt-nslots u) i)
                             (= (aref %r-cls-root d) (aref %r-cls-root c)) (/= (%r-slot (aref %r-vt-ap u) i) f))
                    (setq ok 0)))))
            ok))

        (defun %r-devirt (fact vptr off)
          "a call through the slot OFF bytes from a vptr of value VPTR, known as FACT says (header) -> 0 none, 1 direct,
           2 guarded on the vptr, 3 guarded on the slot's value"
          (declare (type u8 fact) (type u64 vptr off))
          (setq %r-why 0 %r-target 0 %r-guard 0)
          (if (or (< off ,slot0) (/= (mod (- off ,slot0) ,sb) 0))
              0
              (let ((i (floor (- off ,slot0) ,sb)))
                (declare (type u32 i))
                (if (> fact 0)
                    (let ((v (%r-vtable-of vptr)))
                      (declare (type u32 v))
                      (cond ((or (= v #xFFFFFFFF) (<= (aref %r-vt-nslots v) i)) 0)
                            (t (setq %r-target (%r-slot vptr i))
                               (if (= fact 1)
                                   (progn (setq %r-why 1) 1)
                                   (let ((c (aref %r-vt-class v)))
                                     (setq %r-guard vptr
                                           %r-why (cond ((and (/= c #xFFFFFFFF) (= (aref %r-cls-derived c) 0)) 2)
                                                        ((= (%r-single-p v i) 1) 3)
                                                        (t 4)))
                                     2)))))
                    ;; the vptr not known: the vtables that have the slot
                    (let ((n 0) (u0 #xFFFFFFFF) (same 1) (f 0))
                      (declare (type u32 n u0) (type u8 same) (type u64 f))
                      (dotimes (u %r-nvt)
                        (when (> (aref %r-vt-nslots u) i)
                          (let ((g (%r-slot (aref %r-vt-ap u) i)))
                            (if (= n 0) (setq u0 u f g) (unless (= g f) (setq same 0)))
                            (setq n (+ n 1)))))
                      (cond ((= n 1) (setq %r-guard (aref %r-vt-ap u0) %r-target f %r-why 5) 2)
                            ((and (> n 1) (= same 1)) (setq %r-target f %r-why 6) 3)
                            (t 0)))))))

        (defun %r-class-by-hash (h)
          "the class whose name has the RTTI-NAME-HASH H (the first added), #xFFFFFFFF none"
          (declare (type u64 h))
          (%r-name-find h))

        (defun %r-hook-slots (c i)
          "the slot words a hook on slot I of class C rewrites, in %R-SITES -> how many (header)"
          (declare (type u32 c i))
          (setq %r-nsites 0)
          (let ((v (aref %r-cls-vt c)))
            (declare (type u32 v))
            (unless (or (= v #xFFFFFFFF) (<= (aref %r-vt-nslots v) i))
              (let ((f (%r-slot (aref %r-vt-ap v) i)))
                (dotimes (u %r-nvt)
                  (let ((d (aref %r-vt-class u)))
                    (when (and (/= d #xFFFFFFFF) (= (aref %r-vt-top u) 0) (> (aref %r-vt-nslots u) i)
                               (= (%r-slot (aref %r-vt-ap u) i) f) (= (%r-is-a d c) 1))
                      (if (< %r-nsites ,sites)
                          (progn (setf (aref %r-sites %r-nsites) (wrap 64 (+ (aref %r-vt-ap u) ,slot0 (* i ,sb))))
                                 (setq %r-nsites (+ %r-nsites 1)))
                          (%r-refuse 3))))))))
          %r-nsites)

        (defun %r-collect-methods ()
          "collect O(1)-hash-deduplicated valid code entrypoints from every discovered vtable into %R-METHODS -> count"
          (dotimes (j ,mht-sz) (setf (aref %r-mht j) 0))
          (setq %r-methods-refused 0)
          (let ((n 0))
            (declare (type u32 n))
            (dotimes (v %r-nvt)
              (let ((ap (aref %r-vt-ap v)) (ns (aref %r-vt-nslots v)))
                (declare (type u64 ap) (type u32 ns))
                (dotimes (i ns)
                  (let ((f (%r-slot ap i)))
                    (declare (type u64 f))
                    (when (/= f 0)
                      (let ((key (wrap 64 (+ f 1)))
                            (idx (logand (ash (wrap 64 (* f #x9E3779B97F4A7C15)) ,(- (integer-length (1- mht-sz)) 64))
                                         ,(1- mht-sz))))
                        (declare (type u64 key) (type u32 idx))
                        (when (/= key 0)
                          (dotimes (probe ,mht-sz)
                            (let ((cur (aref %r-mht idx)))
                              (declare (type u64 cur))
                              (when (= cur key) (return))
                              (when (= cur 0)
                                (if (< n ,methods)
                                    (progn
                                      (setf (aref %r-mht idx) key
                                            (aref %r-methods n) f)
                                      (setq n (+ n 1)))
                                    (setq %r-methods-refused (+ %r-methods-refused 1)))
                                (return))
                              (setq idx (logand (+ idx 1) ,(1- mht-sz))))))))))))
            (setq %r-nmethods n)
            n))

        (defun %r-method (i)
          "I-th deduplicated method entrypoint collected by %R-COLLECT-METHODS"
          (declare (type u32 i))
          (aref %r-methods i)))
     prefix)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun itanium-rtti-forms (om ti r w rel)
    "the Itanium layout's own run-time forms (DEFINE-RTTI's, %R- names)"
    (let* ((vt (getf om :vtable)) (ott (getf vt :offset-to-top)) (tio (getf vt :typeinfo))
           (name (getf ti :name)) (sib (getf ti :si-base)) (vf (getf ti :vmi-flags)) (vc (getf ti :vmi-count))
           (vb (getf ti :vmi-bases)) (bb (getf ti :base-bytes)) (proxy (getf om :typeinfo-proxy))
           (ap-off (getf vt :address-point)))
      `((defun %r-set-typeinfo-vtable (kind sym)
          "the vtable of the type_info class of KIND (1 __class, 2 __si, 3 __vmi), its _ZTV symbol at SYM"
          (declare (type u8 kind) (type u64 sym))
          (setf (aref %r-tiv kind) (wrap 64 (+ sym ,ap-off)))
          nil)

        (defun %r-ti-kind (a)
          "the kind of the class type_info at A (1 2 3), 0 when A is none"
          (declare (type u64 a))
          (if (= (%r-in a %r-img-lo %r-img-hi ,(* 2 w)) 1)
              (let ((x (%r-word a)))
                (cond ((= x 0) 0)
                      ((= x (aref %r-tiv 1)) 1) ((= x (aref %r-tiv 2)) 2) ((= x (aref %r-tiv 3)) 3)
                      (t 0)))
              0))

        (defun %r-ti-p (a)
          (declare (type u64 a))
          (if (and (= (logand a ,(1- w)) 0) (/= (%r-ti-kind a) 0) (= (%r-name-p (%r-word (wrap 64 (+ a ,name)))) 1)) 1 0))

        (defun %r-named-p (a)
          "1 when the word after A's first points to a class name: A may be a class type_info"
          (declare (type u64 a))
          (if (= (%r-in a %r-ro-lo %r-ro-hi ,(* 2 w)) 1) (%r-name-p (%r-word (wrap 64 (+ a ,name)))) 0))

        (defun %r-learn ()
          "the type_info classes' vtables from the shape of the read-only data's type_infos (header): -> how many
           of the three were found"
          (let ((xs %r-xs) (votes %r-votes) (nx 0) (a %r-ro-lo) (found 0))
            (declare (type u32 nx found) (type u64 a))
            (dotimes (m 32) (setf (aref votes m) 0))
            (loop while (< a %r-ro-hi)
                  do (when (and (= (logand a ,(1- w)) 0) (= (%r-named-p a) 1))
                       (let* ((x (%r-word a))
                              (b (%r-word (wrap 64 (+ a ,sib))))
                              (k (cond ((and (= (%r-in a %r-ro-lo %r-ro-hi ,(+ sib w)) 1) (/= b a) (= (%r-named-p b) 1)) 2)
                                       ((and (= (%r-in a %r-ro-lo %r-ro-hi ,(+ vb w)) 1)
                                             (<= (%r-u32 (wrap 64 (+ a ,vf))) 3)
                                             (>= (%r-u32 (wrap 64 (+ a ,vc))) 1) (<= (%r-u32 (wrap 64 (+ a ,vc))) 64)
                                             (= (%r-named-p (%r-word (wrap 64 (+ a ,vb)))) 1))
                                        3)
                                       (t 1)))
                              (j #xFFFFFFFF))
                         (declare (type u64 x b) (type u32 k j))
                         (when (/= x 0)
                           (dotimes (m nx) (when (= (aref xs m) x) (setq j m)))
                           (when (and (= j #xFFFFFFFF) (< nx 8)) (setq j nx) (setf (aref xs nx) x) (setq nx (+ nx 1)))
                           (unless (= j #xFFFFFFFF)
                             (setf (aref votes (+ (* j 4) k)) (+ (aref votes (+ (* j 4) k)) 1))))))
                     (setq a (wrap 64 (+ a ,w))))
            ;; each kind: the vptr whose votes are most of that kind and most for it
            (loop for k of-type u32 from 1 to 3
                  do (let ((best #xFFFFFFFF) (bv 0))
                       (declare (type u32 best bv))
                       (dotimes (m nx)
                         (let ((v (aref votes (+ (* m 4) k))))
                           (when (and (> v bv)
                                      (>= v (aref votes (+ (* m 4) 1))) (>= v (aref votes (+ (* m 4) 2)))
                                      (>= v (aref votes (+ (* m 4) 3))))
                             (setq best m bv v))))
                       (when (and (/= best #xFFFFFFFF) (= (aref %r-tiv k) 0))
                         (setf (aref %r-tiv k) (aref xs best))
                         (setq found (+ found 1)))))
            found))

        (defun %r-vt-ti (ap)
          "the type_info the vtable at AP names"
          (declare (type u64 ap))
          ,(if proxy
               `(%r-word (wrap 64 (+ ap (sext 32 (,r 4 (wrap 64 (+ ap ,tio)))))))
               `(%r-word (wrap 64 (+ ap ,tio)))))

        (defun %r-vt-ott (ap)
          "the offset to top of the vtable at AP, sign-extended to 64 bits"
          (declare (type u64 ap))
          ,(cond (rel `(wrap 64 (sext 32 (,r 4 (wrap 64 (+ ap ,ott))))))
                 ((< w 8) `(wrap 64 (sext ,(* 8 w) (%r-word (wrap 64 (+ ap ,ott))))))
                 (t `(%r-word (wrap 64 (+ ap ,ott))))))

        (defun %r-add-vtable-symbol (sym)
          "the vtable group at the _ZTV symbol SYM: its primary vtable (the address point past offset to top and
           the type_info)"
          (declare (type u64 sym))
          (let ((ap (wrap 64 (+ sym ,ap-off))))
            (cond ((= (%r-ti-p (%r-vt-ti ap)) 1)
                   (%r-add-vtable ap (%r-vt-ott ap) (%r-class (%r-vt-ti ap) (%r-ti-kind (%r-vt-ti ap))) (%r-nslots ap)))
                  ((= (%r-vt-ti ap) 0) (%r-add-vtable ap (%r-vt-ott ap) #xFFFFFFFF (%r-nslots ap)))))
          nil)

        (defun %r-scan ()
          "the vtables of the read-only data (header) -> how many were added"
          (let ((ap (wrap 64 (+ %r-ro-lo ,(- (min ott tio))))) (before %r-nvt))
            (declare (type u64 ap) (type u32 before))
            (loop while (< ap %r-ro-hi)
                  do (let ((top (%r-vt-ott ap)) (step ,w))
                       (declare (type u64 top step))
                       (when (and (or (< top #x100000) (>= top #xFFFFFFFFFFF00000))
                                  (= (logand top ,(1- (min w 4))) 0)
                                  (or (= (%r-ti-p (%r-vt-ti ap)) 1)
                                      ;; no RTTI: the type_info slot and the offset to top 0
                                      ,(if (getf om :untyped-vtables) '(and (= top 0) (= (%r-vt-ti ap) 0)) nil))
                                  (> (%r-nslots ap) 0)
                                  (= (%r-vtable-of ap) #xFFFFFFFF))
                         (let ((n (%r-nslots ap)))
                           (declare (type u32 n))
                           (when (> n 0)
                             (let ((t0 (%r-vt-ti ap)))
                               (%r-add-vtable ap top (if (= t0 0) #xFFFFFFFF (%r-class t0 (%r-ti-kind t0))) n))
                             (setq step (* n ,(getf vt :slot-bytes))))))
                       (setq ap (wrap 64 (+ ap step)))))
            (- %r-nvt before)))

        (defun %r-read-bases (c)
          "the bases of class C from its type_info (each a base's type_info, made a class by %R-FINISH)"
          (declare (type u32 c))
          (let ((a (aref %r-cls-ti c)) (kind (%r-ti-kind (aref %r-cls-ti c))))
            (setf (aref %r-cls-kind c) kind (aref %r-cls-base0 c) %r-nbase (aref %r-cls-nbase c) 0)
            (cond ((= kind 2)
                   (%r-push-base c (%r-word (wrap 64 (+ a ,sib)))))
                  ((= kind 3)
                   (dotimes (j (min 64 (%r-u32 (wrap 64 (+ a ,vc)))))
                     (%r-push-base c (%r-word (wrap 64 (+ a ,vb (* j ,bb))))))))
            ;; the bases as classes, read in their turn by %R-FINISH's loop
            (dotimes (j (aref %r-cls-nbase c))
              (let ((b (aref %r-base-ti (+ (aref %r-cls-base0 c) j))))
                (when (= (%r-ti-p b) 1) (%r-class b (%r-ti-kind b))))))
          nil))))

  (defun msvc-rtti-forms (om r)
    "MSVC's layout's own run-time forms (DEFINE-RTTI's, %R- names)"
    (let* ((vt (getf om :vtable)) (loc (getf vt :locator)) (l (getf om :locator)) (td (getf om :type-descriptor))
           (h (getf om :hierarchy)) (bd (getf om :base-descriptor)))
      `((defun %r-rva (a) "the image-relative reference at A as an address" (declare (type u64 a))
          (wrap 64 (+ %r-base (,r 4 a))))

        (defun %r-col-p (c)
          "1 when C is a Complete Object Locator: in the read-only data, its signature and its self reference hold"
          (declare (type u64 c))
          (if (and (= (%r-in c %r-ro-lo %r-ro-hi ,(+ (getf l :self) 4)) 1)
                   (= (,r 4 (wrap 64 (+ c ,(getf l :signature)))) ,(getf l :signature-value))
                   (= (%r-rva (wrap 64 (+ c ,(getf l :self)))) c)
                   (= (%r-name-p (wrap 64 (+ (%r-rva (wrap 64 (+ c ,(getf l :type)))) ,(getf td :name)))) 1))
              1 0))

        (defun %r-ti-p (a) (declare (type u64 a)) (%r-name-p (wrap 64 (+ a ,(getf td :name)))))

        (defun %r-learn () "nothing to learn: a locator is recognised by itself" 3)

        (defun %r-add-col (ap c)
          (declare (type u64 ap c))
          (let ((k (%r-class (%r-rva (wrap 64 (+ c ,(getf l :type)))) 4)))
            (declare (type u32 k))
            (unless (= k #xFFFFFFFF)
              (when (= (aref %r-cls-aux k) 0) (setf (aref %r-cls-aux k) (%r-rva (wrap 64 (+ c ,(getf l :hierarchy)))))))
            (%r-add-vtable ap (,r 4 (wrap 64 (+ c ,(getf l :offset)))) k (%r-nslots ap)))
          nil)

        (defun %r-add-vtable-symbol (sym)
          "the vftable at the ??_7 symbol SYM (its address point; the locator's pointer before it)"
          (declare (type u64 sym))
          (let ((c (%r-word (wrap 64 (+ sym ,loc)))))
            (when (= (%r-col-p c) 1) (%r-add-col sym c)))
          nil)

        (defun %r-scan ()
          "the vftables of the read-only data: a word that points at a locator, slots after it -> how many added"
          (let ((p %r-ro-lo) (before %r-nvt))
            (declare (type u64 p) (type u32 before))
            (loop while (< (wrap 64 (+ p ,(- loc))) %r-ro-hi)
                  do (let ((c (%r-word p)) (ap (wrap 64 (+ p ,(- loc)))))
                       (if (and (= (%r-col-p c) 1) (= (%r-vtable-of ap) #xFFFFFFFF) (> (%r-nslots ap) 0))
                           (progn (%r-add-col ap c)
                                  (setq p (wrap 64 (+ ap (* (%r-nslots ap) ,(getf vt :slot-bytes))))))
                           (setq p (wrap 64 (+ p 8))))))
            (- %r-nvt before)))

        (defun %r-read-bases (c)
          "the bases of class C: its ClassHierarchyDescriptor's BaseClassArray past its first entry (the class)"
          (declare (type u32 c))
          (setf (aref %r-cls-base0 c) %r-nbase (aref %r-cls-nbase c) 0)
          (let ((chd (aref %r-cls-aux c)))
            (when (= (%r-in chd %r-ro-lo %r-ro-hi ,(+ (getf h :array) 4)) 1)
              (let ((n (min 64 (,r 4 (wrap 64 (+ chd ,(getf h :count))))))
                    (arr (%r-rva (wrap 64 (+ chd ,(getf h :array))))))
                (loop for j of-type u64 from 1 below n
                      do (let ((b (%r-rva (wrap 64 (+ arr (* j 4))))))
                           (when (= (%r-in b %r-ro-lo %r-ro-hi ,(+ (getf bd :hierarchy) 4)) 1)
                             (let ((bt (%r-rva (wrap 64 (+ b ,(getf bd :type))))))
                               (%r-push-base c bt)
                               ;; the base as a class, its hierarchy descriptor too
                               (let ((k (%r-class bt 4)))
                                 (declare (type u32 k))
                                 (when (and (/= k #xFFFFFFFF) (= (aref %r-cls-aux k) 0)
                                            (/= (logand (,r 4 (wrap 64 (+ b ,(getf bd :attributes)))) ,(getf bd :has-hierarchy)) 0))
                                   (setf (aref %r-cls-aux k) (%r-rva (wrap 64 (+ b ,(getf bd :hierarchy))))))))))))))
          nil)))))
