;;;; heap.lisp - the heap of ctil in Lisp: every object, in arrays, by handle
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One heap for the reader, the evaluator and the lowering (the maintainer chose one heap, not a form
;;;; store beside it). An object is a 32-bit handle, as in btil (tools/btil/src/lisp.h, value.h): the top
;;;; bit set, an integer immediate from 0 to 2^31-1 (the word is the value with that bit); the top bit
;;;; clear, bits 27 to 30 the object's kind and bits 0 to 26 its index in that kind's arrays. The word 0 is
;;;; NIL, symbol 0; the word 1 is ABSENT, symbol 1, which no package holds (an empty slot, an unbound
;;;; value).
;;;;
;;;; Each kind has its own arrays (structures of arrays): a cons its car, cdr and line; a symbol its name,
;;;; package, value, function, property list and flags; ... Variable-sized data is in pools: the bytes of
;;;; the names (each name once: a symbol's name is an integer, and two names compare as integers), the
;;;; bytes of the strings, the limbs of the integers above the immediates, the elements of the vectors.
;;;; A full array stops with +hp-full+ and names which (+hp-cap-...+). Nothing is collected yet: the
;;;; collector comes with the evaluator, a machine with its own stack, whose handles it can all see.

(in-package :ctil)

;;; ---- kinds, as btil's (lisp.h) ------------------------------------------------------------------

(defconstant +k-sym+ 0)
(defconstant +k-cons+ 1)
(defconstant +k-int+ 2 "an integer that is no immediate: 1024 bits, two's complement, as btil's iv")
(defconstant +k-flt+ 3)
(defconstant +k-str+ 4)
(defconstant +k-chr+ 5)
(defconstant +k-prim+ 6 "a primitive: the evaluator's own function")
(defconstant +k-fn+ 7 "a closure")
(defconstant +k-vec+ 8)
(defconstant +k-struct+ 10 "compile-time defstruct instance")
(defconstant +k-pkg+ 12)

(defconstant +h-imm+ #x80000000 "the tag of an integer immediate")
(defconstant +h-kind-shift+ 27)
(defconstant +h-index-mask+ #x07FFFFFF)
(defconstant +nil+ 0)
(defconstant +absent+ 1)

;; symbol flags, btil's (lisp.h)
(defconstant +sf-special+ 1)
(defconstant +sf-const+ 2)
(defconstant +sf-bound+ 4)
(defconstant +sf-fbound+ 8)
(defconstant +sf-macro+ 16)
(defconstant +sf-specop+ 32 "a special operator, which the evaluator does itself")
(defconstant +sf-uninterned+ 64)
(defconstant +sf-external+ 128)

;;; ---- capacities ---------------------------------------------------------------------------------

(defconstant +hp-conses+ 4194304)
(defconstant +hp-symbols+ 262144)
(defconstant +hp-bigs+ 65536)
(defconstant +hp-limbs+ 2097152 "+hp-bigs+ * +big-limbs+")
(defconstant +big-limbs+ 32 "32-bit limbs of an integer that is no immediate: btil's 1024 bits")
(defconstant +hp-floats+ 262144)
(defconstant +hp-strings+ 262144)
(defconstant +hp-chars-pool+ 16777216 "bytes of all the strings")
(defconstant +hp-chars+ 65536)
(defconstant +hp-vectors+ 65536)
(defconstant +hp-elems+ 4194304 "elements of all the vectors")
(defconstant +hp-structs+ 65536)
(defconstant +hp-sslots+ 1048576 "slots of all the structures")
(defconstant +hp-packages+ 1024)
(defconstant +hp-fns+ 262144 "closures")
(defconstant +hp-prims+ 512)
(defconstant +hp-names+ 262144 "names, each once")
(defconstant +hp-name-bytes+ 4194304)
(defconstant +hp-name-slots+ 524288 "the hash table of the names: a power of 2, twice the names")
(defconstant +hp-sym-slots+ 524288 "the hash table of the packages' symbols: a power of 2, twice the symbols")

;; which capacity is full (+hp-full+)
(defconstant +hp-cap-conses+ 1)
(defconstant +hp-cap-symbols+ 2)
(defconstant +hp-cap-bigs+ 3)
(defconstant +hp-cap-floats+ 4)
(defconstant +hp-cap-strings+ 5)
(defconstant +hp-cap-chars-pool+ 6)
(defconstant +hp-cap-chars+ 7)
(defconstant +hp-cap-vectors+ 8)
(defconstant +hp-cap-packages+ 9)
(defconstant +hp-cap-names+ 10)
(defconstant +hp-cap-name-bytes+ 11)
(defconstant +hp-cap-structs+ 12)

;;; ---- the store ----------------------------------------------------------------------------------

(defstore hps *hps*
  (full)                                    ; 0, or the capacity that is full (+hp-cap-...+)
  ;; conses
  (ncons) (car +hp-conses+) (cdr +hp-conses+) (line +hp-conses+)
  ;; the file a cons was read from (CUR-FILE when it was read; 0 with no line)
  (file +hp-conses+ (unsigned-byte 16)) (cur-file)
  ;; COMMON-LISP sealed (btil's cl_sealed): from then on, only a new %-name of it is external
  (cl-sealed)
  ;; symbols: NAME a name number; HOME a package handle, NIL when uninterned
  (nsym) (sname +hp-symbols+) (home +hp-symbols+) (value +hp-symbols+) (fn +hp-symbols+)
  (plist +hp-symbols+) (flags +hp-symbols+)
  ;; integers that are no immediates: +big-limbs+ limbs each, at index * +big-limbs+
  (nbig) (limb +hp-limbs+)
  ;; floats: the IEEE bits, and 1 for a double
  (nflt) (fbits +hp-floats+ (unsigned-byte 64)) (fdbl +hp-floats+ (unsigned-byte 8))
  ;; strings: their bytes in CHARS (mutable)
  (nstr) (spos +hp-strings+) (slen +hp-strings+) (nchars) (chars +hp-chars-pool+ (unsigned-byte 8))
  ;; characters
  (nchr) (code +hp-chars+)
  ;; vectors: their elements in ELEMS
  (nvec) (vpos +hp-vectors+) (vlen +hp-vectors+) (nelems) (elems +hp-elems+)
  ;; structures: TYPE symbol, slot slice [ST-POS, ST-POS + ST-LEN) in SSLOTS
  (nstruct) (st-type +hp-structs+) (st-pos +hp-structs+) (st-len +hp-structs+) (nsslots) (sslots +hp-sslots+)
  ;; packages: NICKS a list of strings, USES a list of packages
  (npkg) (pname +hp-packages+) (nicks +hp-packages+) (uses +hp-packages+)
  ;; the names: each once, its bytes at NPOS in NAME-BYTES, found by its hash in NAME-SLOTS (number + 1)
  (nname) (npos +hp-names+) (nlen +hp-names+) (nhash +hp-names+)
  (nbytes) (name-bytes +hp-name-bytes+ (unsigned-byte 8)) (name-slots +hp-name-slots+)
  ;; the symbols of the packages: slot I holds a symbol handle + 1, keyed by its package and its name
  (sym-pkg +hp-sym-slots+) (sym-slots +hp-sym-slots+)
  ;; closures: the name (ABSENT for a LAMBDA), the lambda list, the body, the environments
  (nfn) (c-name +hp-fns+) (c-params +hp-fns+) (c-body +hp-fns+) (c-env +hp-fns+) (c-fenv +hp-fns+)
  ;; primitives: the symbol, the counts of arguments (max #xFFFF: any)
  (nprim) (p-sym +hp-prims+) (p-min +hp-prims+) (p-max +hp-prims+)
  ;; the symbols that the reader and the printer use
  (s-quote) (s-function) (s-quasi) (s-unquote) (s-splice) (s-package) (s-features) (s-t)
  ;; how the last PKG-FIND-SYMBOL found its symbol: 1 internal, 2 external, 3 inherited
  (status)
  ;; the packages made at the start
  (p-cl) (p-kw) (p-user))

(defmacro hps (slot &optional (index nil index-p))
  "the heap's counter SLOT, or element INDEX of its array SLOT"
  (let ((reader (intern (format nil "HPS-~A" slot) :ctil)))
    (if index-p `(aref (,reader *hps*) ,index) `(,reader *hps*))))

(defun hp-fail (cap)
  "capacity CAP is full: the first is kept"
  (declare (type u32 cap))
  (when (= (hps full) 0) (setf (hps full) cap))
  0)

;;; ---- handles ------------------------------------------------------------------------------------

(defun h-make (kind index)
  (declare (type u32 kind index))
  (logior (ash kind +h-kind-shift+) index))

(defun h-kind (h)
  "the kind of handle H; an immediate is an integer"
  (declare (type u32 h))
  (if (/= (logand h +h-imm+) 0) +k-int+ (ash h (- 0 +h-kind-shift+))))

(defun h-index (h)
  (declare (type u32 h))
  (logand h +h-index-mask+))

(defun h-imm-p (h)
  (declare (type u32 h))
  (/= (logand h +h-imm+) 0))

(defun h-imm (v)
  "the immediate of V, from 0 to 2^31-1"
  (declare (type u32 v))
  (logior +h-imm+ v))

(defun h-consp (h) (declare (type u32 h)) (and (not (h-imm-p h)) (= (h-kind h) +k-cons+)))
(defun h-symbolp (h) (declare (type u32 h)) (and (not (h-imm-p h)) (= (h-kind h) +k-sym+)))
(defun h-structp (h) (declare (type u32 h)) (and (not (h-imm-p h)) (= (h-kind h) +k-struct+)))

;;; ---- conses -------------------------------------------------------------------------------------

(defun hp-cons (a d line)
  "a new cons of A and D, read on LINE (0: none)"
  (declare (type u32 a d line))
  (let ((i (hps ncons)))
    (declare (type u32 i))
    (cond ((>= i +hp-conses+) (hp-fail +hp-cap-conses+))
          (t (setf (hps car i) a (hps cdr i) d (hps line i) line (hps file i) (if (= line 0) 0 (hps cur-file))
                   (hps ncons) (+ i 1))
             (h-make +k-cons+ i)))))

(defun hp-car (h) (declare (type u32 h)) (if (h-consp h) (hps car (h-index h)) +nil+))
(defun hp-cdr (h) (declare (type u32 h)) (if (h-consp h) (hps cdr (h-index h)) +nil+))
(defun hp-set-cdr (h d) (declare (type u32 h d)) (setf (hps cdr (h-index h)) d) d)
(defun hp-line (h) (declare (type u32 h)) (if (h-consp h) (hps line (h-index h)) 0))
(defun hp-file (h) (declare (type u32 h)) (if (h-consp h) (hps file (h-index h)) 0))
(defun hp-set-line (h line)
  "cons H read on LINE of the current file"
  (declare (type u32 h line))
  (when (h-consp h) (setf (hps line (h-index h)) line (hps file (h-index h)) (if (= line 0) 0 (hps cur-file))))
  h)

;;; ---- the names ----------------------------------------------------------------------------------

(defun nm-hash (pos len)
  "FNV-1a of the LEN bytes of NAME-BYTES at POS"
  (declare (type u32 pos len))
  (let ((h #x811C9DC5))
    (declare (type u32 h))
    (dotimes (i len)
      (setq h (logand (* (logxor h (hps name-bytes (+ pos i))) #x01000193) #xFFFFFFFF)))
    h))

(defun nm-same (n pos len)
  "name N is the LEN bytes of NAME-BYTES at POS"
  (declare (type u32 n pos len))
  (and (= (hps nlen n) len)
       (let ((same 1) (at (hps npos n)))
         (declare (type u32 same at))
         (dotimes (i len)
           (unless (= (hps name-bytes (+ at i)) (hps name-bytes (+ pos i))) (setq same 0)))
         (= same 1))))

(defun nm-find-tail (start)
  "the number of the name whose bytes are NAME-BYTES from START to its end, which this call takes
   back when the name is there already; 0 means none could be made (+hp-full+)"
  (declare (type u32 start))
  (let* ((len (- (hps nbytes) start)) (h (nm-hash start len))
         (mask (- +hp-name-slots+ 1)) (i (logand h mask)) (r 0) (more 1))
    (declare (type u32 len h mask i r more))
    (loop while (= more 1)
          do (let ((s (hps name-slots i)))
               (declare (type u32 s))
               (cond ((= s 0) (setq more 0))
                     ((and (= (hps nhash (- s 1)) h) (nm-same (- s 1) start len))
                      (setq r (- s 1) more 0)
                      (setf (hps nbytes) start))
                     (t (setq i (logand (+ i 1) mask))))))
    (when (= (hps name-slots i) 0)
      ;; a new name
      (let ((n (hps nname)))
        (declare (type u32 n))
        (cond ((>= n (- +hp-names+ 1)) (hp-fail +hp-cap-names+) (setf (hps nbytes) start))
              (t (setf (hps npos n) start (hps nlen n) len (hps nhash n) h (hps nname) (+ n 1)
                       (hps name-slots i) (+ n 1))
                 (setq r n)))))
    r))

(defun nm-byte (b)
  "B at the end of the name being made"
  (declare (type u32 b))
  (let ((n (hps nbytes)))
    (declare (type u32 n))
    (cond ((>= n +hp-name-bytes+) (hp-fail +hp-cap-name-bytes+))
          (t (setf (hps name-bytes n) (logand b 255) (hps nbytes) (+ n 1)) 0))))

(defmacro nm-literal (name)
  "the number of the name NAME, a string at build time"
  (let ((at (gensym)))
    `(let ((,at (hps nbytes)))
       (declare (type u32 ,at))
       ,@(loop for c across name collect `(nm-byte ,(char-code c)))
       (nm-find-tail ,at))))

(defun nm-len (n) (declare (type u32 n)) (hps nlen n))
(defun nm-at (n i) "byte I of name N" (declare (type u32 n i)) (hps name-bytes (+ (hps npos n) i)))

;;; ---- packages and their symbols -----------------------------------------------------------------

(defun sym-slot (pkg name)
  "the slot of the symbol named NAME in package PKG (an index), or of the empty slot where it goes"
  (declare (type u32 pkg name))
  (let* ((mask (- +hp-sym-slots+ 1))
         (i (logand (logxor (logand (* name #x9E3779B1) #xFFFFFFFF)
                            (logand (* (h-index pkg) #x85EBCA77) #xFFFFFFFF))
                    mask))
         (more 1))
    (declare (type u32 mask i more))
    (loop while (= more 1)
          do (let ((s (hps sym-slots i)))
               (declare (type u32 s))
               (if (or (= s 0) (and (= (hps sym-pkg i) pkg) (= (hps sname (h-index (- s 1))) name)))
                   (setq more 0)
                   (setq i (logand (+ i 1) mask)))))
    i))

(defun pkg-present (pkg name)
  "the symbol named NAME present in PKG, ABSENT when none is"
  (declare (type u32 pkg name))
  (let ((s (hps sym-slots (sym-slot pkg name))))
    (declare (type u32 s))
    (if (= s 0) +absent+ (- s 1))))

(defun pkg-put (pkg sym)
  "SYM present in PKG"
  (declare (type u32 pkg sym))
  (let ((i (sym-slot pkg (hps sname (h-index sym)))))
    (declare (type u32 i))
    (setf (hps sym-pkg i) pkg (hps sym-slots i) (+ sym 1))
    sym))

(defun hp-new-symbol (name)
  "a new symbol named NAME, in no package; NIL, and FULL set, when the heap is full"
  (declare (type u32 name))
  (let ((i (hps nsym)))
    (declare (type u32 i))
    (cond ((>= i +hp-symbols+) (hp-fail +hp-cap-symbols+) +nil+)
          (t (setf (hps sname i) name (hps home i) +nil+ (hps value i) +absent+ (hps fn i) +absent+
                   (hps plist i) +nil+ (hps flags i) 0 (hps nsym) (+ i 1))
             (h-make +k-sym+ i)))))

(defun sym-name (s) (declare (type u32 s)) (hps sname (h-index s)))
(defun sym-home (s) (declare (type u32 s)) (hps home (h-index s)))
(defun sym-flags (s) (declare (type u32 s)) (hps flags (h-index s)))
(defun sym-value (s) (declare (type u32 s)) (hps value (h-index s)))

(defun sym-set-flag (s f)
  (declare (type u32 s f))
  (setf (hps flags (h-index s)) (logior (hps flags (h-index s)) f))
  s)

(defun pkg-find-symbol (pkg name)
  "the symbol named NAME accessible in PKG (btil's pkg_find_symbol): ABSENT when none is. The store's
   STATUS tells how: 1 internal, 2 external, 3 inherited"
  (declare (type u32 pkg name))
  (let ((s (pkg-present pkg name)) (r +absent+))
    (declare (type u32 s r))
    (cond ((/= s +absent+)
           (setq r s)
           (setf (hps status) (if (and (/= (logand (sym-flags s) +sf-external+) 0) (= (sym-home s) pkg)) 2 1)))
          (t (let ((u (hps uses (h-index pkg))))
               (declare (type u32 u))
               (loop while (and (h-consp u) (= r +absent+))
                     do (let ((t1 (pkg-present (hp-car u) name)))
                          (declare (type u32 t1))
                          (when (and (/= t1 +absent+) (/= (logand (sym-flags t1) +sf-external+) 0))
                            (setq r t1)
                            (setf (hps status) 3)))
                        (setq u (hp-cdr u))))))
    r))

(defun pkg-intern (pkg name)
  "the symbol named NAME in PKG, made when none is accessible (btil's pkg_intern)"
  (declare (type u32 pkg name))
  (let ((s (pkg-find-symbol pkg name)))
    (declare (type u32 s))
    (when (= s +absent+)
      (setq s (hp-new-symbol name))
      ;; (the first symbol made, NIL, is the handle 0: a full heap shows in FULL, not in the handle)
      (when (= (hps full) 0)
        (setf (hps home (h-index s)) pkg)
        (pkg-put pkg s)
        (cond ((= pkg (hps p-kw))
               (setf (hps value (h-index s)) s)
               (sym-set-flag s (logior +sf-const+ +sf-bound+ +sf-external+)))
              ;; COMMON-LISP: every symbol is external until the prelude seals it, as btil does
              ((and (= pkg (hps p-cl)) (or (= (hps cl-sealed) 0) (= (nm-at name 0) 37)))
               (sym-set-flag s +sf-external+)))))
    s))

(defun pkg-make (name)
  "a new package named NAME, which uses none"
  (declare (type u32 name))
  (let ((i (hps npkg)))
    (declare (type u32 i))
    (cond ((>= i +hp-packages+) (hp-fail +hp-cap-packages+) +nil+)
          (t (setf (hps pname i) name (hps nicks i) +nil+ (hps uses i) +nil+ (hps npkg) (+ i 1))
             (h-make +k-pkg+ i)))))

(defun str-is-name (str name)
  "string STR's bytes are name NAME's"
  (declare (type u32 str name))
  (let ((i (h-index str)) (same 1))
    (declare (type u32 i same))
    (if (/= (hps slen i) (nm-len name))
        nil
        (progn (dotimes (k (hps slen i))
                 (unless (= (hps chars (+ (hps spos i) k)) (nm-at name k)) (setq same 0)))
               (= same 1)))))

(defun pkg-find (name)
  "the package named NAME, by its name or a nickname: NIL when none is"
  (declare (type u32 name))
  (let ((r +nil+))
    (declare (type u32 r))
    (dotimes (i (hps npkg))
      (when (= r +nil+)
        (if (= (hps pname i) name)
            (setq r (h-make +k-pkg+ i))
            (let ((n (hps nicks i)))
              (declare (type u32 n))
              (loop while (h-consp n)
                    do (when (str-is-name (hp-car n) name) (setq r (h-make +k-pkg+ i)))
                       (setq n (hp-cdr n)))))))
    r))

(defun pkg-name (p) (declare (type u32 p)) (hps pname (h-index p)))

;;; ---- numbers, strings, characters, vectors ------------------------------------------------------

(defun hp-big ()
  "a new integer that is no immediate, its limbs 0: its handle, NIL when the heap is full"
  (let ((i (hps nbig)))
    (declare (type u32 i))
    (cond ((>= i +hp-bigs+) (hp-fail +hp-cap-bigs+) +nil+)
          (t (setf (hps nbig) (+ i 1))
             (dotimes (k +big-limbs+) (setf (hps limb (+ (* i +big-limbs+) k)) 0))
             (h-make +k-int+ i)))))

(defun big-limb (h k)
  "limb K of integer H (no immediate)"
  (declare (type u32 h k))
  (hps limb (+ (* (h-index h) +big-limbs+) k)))

(defun hp-float (bits dbl)
  (declare (type u64 bits) (type u32 dbl))
  (let ((i (hps nflt)))
    (declare (type u32 i))
    (cond ((>= i +hp-floats+) (hp-fail +hp-cap-floats+) +nil+)
          (t (setf (hps fbits i) bits (hps fdbl i) dbl (hps nflt) (+ i 1))
             (h-make +k-flt+ i)))))

(defun hp-char (code)
  (declare (type u32 code))
  (let ((i (hps nchr)))
    (declare (type u32 i))
    (cond ((>= i +hp-chars+) (hp-fail +hp-cap-chars+) +nil+)
          (t (setf (hps code i) code (hps nchr) (+ i 1))
             (h-make +k-chr+ i)))))

(defun hp-char-byte (b)
  "B at the end of the bytes of the strings: 0, or 1 when they are full"
  (declare (type u32 b))
  (let ((n (hps nchars)))
    (declare (type u32 n))
    (cond ((>= n +hp-chars-pool+) (hp-fail +hp-cap-chars-pool+) 1)
          (t (setf (hps chars n) (logand b 255) (hps nchars) (+ n 1)) 0))))

(defun hp-string (pos len)
  "a new string of the LEN bytes of CHARS at POS"
  (declare (type u32 pos len))
  (let ((i (hps nstr)))
    (declare (type u32 i))
    (cond ((>= i +hp-strings+) (hp-fail +hp-cap-strings+) +nil+)
          (t (setf (hps spos i) pos (hps slen i) len (hps nstr) (+ i 1))
             (h-make +k-str+ i)))))

(defmacro hp-string-literal (s)
  "a new string of S, a string at build time"
  (let ((at (gensym)))
    `(let ((,at (hps nchars)))
       (declare (type u32 ,at))
       ,@(loop for c across s collect `(hp-char-byte ,(char-code c)))
       (hp-string ,at ,(length s)))))

(defun hp-vector-of-list (l)
  "a new vector of the elements of list L"
  (declare (type u32 l))
  (let ((i (hps nvec)) (at (hps nelems)) (n 0))
    (declare (type u32 i at n))
    (cond ((>= i +hp-vectors+) (hp-fail +hp-cap-vectors+) +nil+)
          (t (loop while (h-consp l)
                   do (cond ((>= (hps nelems) +hp-elems+) (hp-fail +hp-cap-vectors+) (setq l +nil+))
                            (t (setf (hps elems (hps nelems)) (hp-car l) (hps nelems) (+ (hps nelems) 1))
                               (setq n (+ n 1) l (hp-cdr l)))))
             (setf (hps vpos i) at (hps vlen i) n (hps nvec) (+ i 1))
             (h-make +k-vec+ i)))))

(defun hp-make-struct (type vals)
  "a new structure of TYPE with slot values from list VALS"
  (declare (type u32 type vals))
  (let ((i (hps nstruct)) (at (hps nsslots)) (n 0) (p vals))
    (declare (type u32 i at n p))
    (loop while (h-consp p) do (setq n (+ n 1) p (hp-cdr p)))
    (cond ((or (>= i +hp-structs+) (> (+ at n) +hp-sslots+))
           (hp-fail +hp-cap-structs+) +nil+)
          (t (setq p vals)
             (dotimes (j n)
               (setf (hps sslots (+ at j)) (hp-car p))
               (setq p (hp-cdr p)))
             (setf (hps nsslots) (+ at n)
                   (hps st-type i) type (hps st-pos i) at (hps st-len i) n
                   (hps nstruct) (+ i 1))
             (h-make +k-struct+ i)))))

(defun hp-copy-struct (o)
  "a shallow copy of structure O"
  (declare (type u32 o))
  (let* ((oi (h-index o)) (n (hps st-len oi)) (opos (hps st-pos oi))
         (i (hps nstruct)) (at (hps nsslots)))
    (declare (type u32 oi n opos i at))
    (cond ((or (>= i +hp-structs+) (> (+ at n) +hp-sslots+)) (hp-fail +hp-cap-structs+) +nil+)
          (t (dotimes (j n) (setf (hps sslots (+ at j)) (hps sslots (+ opos j))))
             (setf (hps nsslots) (+ at n)
                   (hps st-type i) (hps st-type oi)
                   (hps st-pos i) at
                   (hps st-len i) n
                   (hps nstruct) (+ i 1))
             (h-make +k-struct+ i)))))

;;; ---- the start ----------------------------------------------------------------------------------

(defmacro hp-cl-symbol (name)
  "the symbol of COMMON-LISP named NAME, a string at build time"
  `(pkg-intern (hps p-cl) (nm-literal ,name)))

(defun hp-reset ()
  "an empty heap with btil's start (tools/btil/src/obj.c, lisp_init_symbols): COMMON-LISP, KEYWORD and
   COMMON-LISP-USER, which uses COMMON-LISP; NIL symbol 0 and T bound to themselves; *PACKAGE* (bound to
   COMMON-LISP-USER, as ctil --read reads) and *FEATURES* (:CTIL, as btil's main adds it)"
  (setf (hps cur-file) 0 (hps cl-sealed) 0)
  (setf (hps full) 0 (hps ncons) 0 (hps nsym) 0 (hps nbig) 0 (hps nflt) 0 (hps nstr) 0 (hps nchars) 0
        (hps nchr) 0 (hps nvec) 0 (hps nelems) 0 (hps nstruct) 0 (hps nsslots) 0
        (hps npkg) 0 (hps nname) 0 (hps nbytes) 0 (hps nfn) 0 (hps nprim) 0)
  (dotimes (i +hp-name-slots+) (setf (hps name-slots i) 0))
  (dotimes (i +hp-sym-slots+) (setf (hps sym-slots i) 0))
  ;; the empty name is number 0; ABSENT is symbol 1, named by it
  (nm-find-tail 0)
  (setf (hps p-cl) (pkg-make (nm-literal "COMMON-LISP")))
  (setf (hps p-kw) (pkg-make (nm-literal "KEYWORD")))
  (let ((nil-sym (hp-cl-symbol "NIL")))
    (declare (type u32 nil-sym))
    (setf (hps value 0) nil-sym)
    (sym-set-flag nil-sym (logior +sf-const+ +sf-bound+)))
  (hp-new-symbol 0)
  (let ((tt (hp-cl-symbol "T")))
    (declare (type u32 tt))
    (setf (hps value (h-index tt)) tt (hps s-t) tt)
    (sym-set-flag tt (logior +sf-const+ +sf-bound+)))
  (setf (hps s-quote) (hp-cl-symbol "QUOTE") (hps s-quasi) (hp-cl-symbol "QUASIQUOTE")
        (hps s-unquote) (hp-cl-symbol "UNQUOTE") (hps s-splice) (hp-cl-symbol "UNQUOTE-SPLICING")
        (hps s-function) (hp-cl-symbol "FUNCTION"))
  (setf (hps nicks (h-index (hps p-cl))) (hp-cons (hp-string-literal "CL") +nil+ 0))
  (setf (hps p-user) (pkg-make (nm-literal "COMMON-LISP-USER")))
  (setf (hps nicks (h-index (hps p-user))) (hp-cons (hp-string-literal "CL-USER") +nil+ 0)
        (hps uses (h-index (hps p-user))) (hp-cons (hps p-cl) +nil+ 0))
  (let ((p (hp-cl-symbol "*PACKAGE*")) (f (hp-cl-symbol "*FEATURES*")))
    (declare (type u32 p f))
    (setf (hps value (h-index p)) (hps p-user) (hps s-package) p
          (hps value (h-index f)) (hp-cons (pkg-intern (hps p-kw) (nm-literal "CTIL")) +nil+ 0)
          (hps s-features) f)
    (sym-set-flag p (logior +sf-special+ +sf-bound+))
    (sym-set-flag f (logior +sf-special+ +sf-bound+)))
  0)

(defun cur-pkg ()
  "the value of *PACKAGE*"
  (sym-value (hps s-package)))
