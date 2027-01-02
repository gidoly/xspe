;;;; pathname.lisp - portable zero-allocation Data-Oriented Lisp pathnames (#5980).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Fixed-capacity Data-Oriented pathname representation and portable pathname operations
;;;; that run identically under Common Lisp evaluators (ctil --eval, ECL, SBCL) and ctil
;;;; lowered C99 with zero heap allocation, zero closures, and explicit upper bounds:
;;;;
;;;;   - Host path syntax facts are parameterized by PN-SYNTAX (primary separator byte,
;;;;     optional alternate separator byte, drive-letter volume prefix rule, case-folding
;;;;     rule, and UNC host prefix rule) rather than hardcoded per-host branches.
;;;;   - CORE-PATHNAME stores host, device, directory segments (kind + offset + length
;;;;     into a flat byte buffer), file name, file type, syntax facts, and explicit status
;;;;     flags (0 = invalid/empty, explicit overflow and embedded-NUL latches).
;;;;   - PN-BUF provides a fixed-capacity byte buffer for zero-allocation parsing,
;;;;     component extraction, and formatting (namestring, file-namestring,
;;;;     directory-namestring, enough-namestring).
;;;;   - Standard pathname operations: PN-PARSE, PN-MAKE-PATHNAME, PN-MERGE,
;;;;     PN-PATHNAME-HOST/DEVICE/DIRECTORY/NAME/TYPE, PN-NAMESTRING, PN-FILE-NAMESTRING,
;;;;     PN-DIRECTORY-NAMESTRING, PN-ENOUGH-NAMESTRING, PN-WILD-P, PN-EQUAL-P.
;;;;   - Portable normalization and confinement: PN-NORMALIZE ('.', '..' collapse, root
;;;;     clamping, separator normalization), PN-AS-DIRECTORY, PN-CONFINED-P, and
;;;;     PN-RESOLVE-UNDER (strict root/drive/host containment rejecting '..' escapes,
;;;;     prefix traps, backslash-delimited '..' escapes, wildcards, and NUL bytes).
;;;;
;;;; This file is no plan search's: areas that use it load XSPE_CORE_PATHNAME (src/files.cmake).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(;; explicit capacity bounds & sentinels
            +pn-max-host+ +pn-max-device+ +pn-max-dir+ +pn-max-segs+
            +pn-max-name+ +pn-max-type+ +pn-max-path+ +pn-none+
            ;; component, directory, segment, status, syntax & field constants
            +pn-comp-none+ +pn-comp-lit+ +pn-comp-wild+ +pn-comp-unspecific+
            +pn-dir-none+ +pn-dir-relative+ +pn-dir-absolute+
            +pn-seg-none+ +pn-seg-normal+ +pn-seg-up+ +pn-seg-cur+ +pn-seg-wild+ +pn-seg-wild-inf+
            +pn-flag-valid+ +pn-flag-overflow+ +pn-flag-drive-letter+ +pn-flag-has-nul+ +pn-flag-normalized+
            +pns-flag-drive-root+ +pns-flag-alt-sep+ +pns-flag-case-fold+ +pns-flag-unc-host+
            +pn-field-all+ +pn-field-host+ +pn-field-device+ +pn-field-directory+ +pn-field-name+ +pn-field-type+
            ;; syntax profile struct & presets
            pn-syntax make-pn-syntax pn-syntax-p pns-sep pns-alt-sep pns-flags
            pn-syntax-init pn-syntax-init-slash pn-syntax-init-drive
            *pn-syntax-slash* *pn-syntax-drive*
            ;; byte buffer struct & helpers
            pn-buf make-pn-buf pn-buf-p pnb-data pnb-len pnb-overflow
            pn-buf-clear pn-buf-push pn-buf-set-literal pn-buf-equal-p pn-buf-equal-ci-p
            pn-buf-write-console
            ;; core-pathname struct & accessors
            core-pathname make-core-pathname core-pathname-p
            pn-flags pn-sep pn-alt-sep pn-syntax-flags
            pn-host-kind pn-host-len pn-host-buf
            pn-dev-kind pn-dev-len pn-dev-buf
            pn-dir-kind pn-dir-count pn-dir-used pn-dir-buf pn-seg-kind pn-seg-off pn-seg-len
            pn-name-kind pn-name-len pn-name-buf
            pn-type-kind pn-type-len pn-type-buf
            ;; status predicates & lifecycle
            pn-valid-p pn-overflow-p pn-has-nul-p pn-drive-letter-p pn-normalized-p
            pn-clear pn-init pn-copy
            ;; component mutators & construction
            pn-set-host pn-set-device pn-dir-clear pn-set-dir-kind pn-dir-push-seg
            pn-set-name pn-set-type pn-make-pathname
            ;; parsing & merging
            pn-parse pn-parse-literal pn-merge pn-as-directory
            ;; component extractors
            pn-pathname-host pn-pathname-device pn-pathname-name pn-pathname-type
            pn-directory-kind pn-directory-count pn-directory-seg-kind pn-directory-seg
            ;; formatting & predicates
            pn-directory-namestring pn-file-namestring pn-namestring pn-enough-namestring
            pn-wild-p pn-equal-p
            ;; normalization & confinement
            pn-normalize pn-confined-p pn-resolve-under
            ;; eval-time CL string adapters
            pn-string->buf pn-buf->string)))

;;; ---- 1. Explicit bounds & constants --------------------------------------------------------------

(defconstant +pn-max-host+   64   "Maximum host component length in bytes.")
(defconstant +pn-max-device+ 32   "Maximum device/drive component length in bytes.")
(defconstant +pn-max-dir+    512  "Maximum packed directory segment bytes.")
(defconstant +pn-max-segs+   32   "Maximum directory segment count.")
(defconstant +pn-max-name+   256  "Maximum file name component length in bytes.")
(defconstant +pn-max-type+   64   "Maximum file type component length in bytes.")
(defconstant +pn-max-path+   1088 "Maximum formatted namestring length in bytes.")
(defconstant +pn-none+       #xFFFFFFFF "Not-found u32 index sentinel.")

(defconstant +pn-comp-none+       0 "Component absent (CL NIL).")
(defconstant +pn-comp-lit+        1 "Component holds literal bytes.")
(defconstant +pn-comp-wild+       2 "Component is :WILD (*).")
(defconstant +pn-comp-unspecific+ 3 "Component is :UNSPECIFIC.")

(defconstant +pn-dir-none+     0 "No directory component (CL NIL).")
(defconstant +pn-dir-relative+ 1 "Relative directory (:RELATIVE).")
(defconstant +pn-dir-absolute+ 2 "Absolute directory (:ABSOLUTE).")

(defconstant +pn-seg-none+     0 "Empty/unused directory segment slot.")
(defconstant +pn-seg-normal+   1 "Literal directory segment.")
(defconstant +pn-seg-up+       2 "Parent directory segment (.. / :UP).")
(defconstant +pn-seg-cur+      3 "Current directory segment (.).")
(defconstant +pn-seg-wild+     4 "Single-level wildcard segment (* / :WILD).")
(defconstant +pn-seg-wild-inf+ 5 "Multi-level wildcard segment (** / :WILD-INFERIORS).")

(defconstant +pn-flag-valid+        1  "Pathname is valid (0 = invalid/empty).")
(defconstant +pn-flag-overflow+     2  "Capacity exceeded while parsing, merging, or normalizing.")
(defconstant +pn-flag-drive-letter+ 4  "Device is a single ASCII drive letter (e.g. C:).")
(defconstant +pn-flag-has-nul+      8  "Input contained an embedded NUL byte.")
(defconstant +pn-flag-normalized+   16 "Directory segments have been normalized.")

(defconstant +pns-flag-drive-root+ 1 "Recognize single-letter drive prefix (X:).")
(defconstant +pns-flag-alt-sep+    2 "Accept secondary separator byte alongside primary separator.")
(defconstant +pns-flag-case-fold+  4 "Fold ASCII letter case when comparing components.")
(defconstant +pns-flag-unc-host+   8 "Recognize leading double-separator host prefix.")

(defconstant +pn-field-all+       0)
(defconstant +pn-field-host+      1)
(defconstant +pn-field-device+    2)
(defconstant +pn-field-directory+ 3)
(defconstant +pn-field-name+      4)
(defconstant +pn-field-type+      5)

;;; ---- 2. Host path syntax facts & fixed-capacity byte buffer --------------------------------------

(defstruct (pn-syntax (:conc-name pns-))
  "Declarative host path syntax facts (no OS-specific conditionals)."
  (sep     47 :type u8)
  (alt-sep 0  :type u8)
  (flags   0  :type u32))

(declaim (type pn-syntax *pn-syntax-slash* *pn-syntax-drive*))
(defvar *pn-syntax-slash* (make-pn-syntax :sep 47 :alt-sep 0 :flags 0))
(defvar *pn-syntax-drive*
  (make-pn-syntax :sep 92 :alt-sep 47
                  :flags (logior +pns-flag-drive-root+ +pns-flag-alt-sep+ +pns-flag-case-fold+)))

(defun pn-syntax-init (syn sep alt-sep flags)
  "Initialize SYN with primary separator SEP, alternate separator ALT-SEP, and FLAGS."
  (declare (type pn-syntax syn) (type u8 sep alt-sep) (type u32 flags))
  (setf (pns-sep syn) sep
        (pns-alt-sep syn) alt-sep
        (pns-flags syn) flags)
  syn)

(defun pn-syntax-init-slash (syn)
  "Initialize SYN for slash-separated hierarchical syntax ('/', case-sensitive, no drive prefix)."
  (declare (type pn-syntax syn))
  (pn-syntax-init syn 47 0 0))

(defun pn-syntax-init-drive (syn)
  "Initialize SYN for drive-letter backslash syntax ('\\', alt '/', drive root, case-folding)."
  (declare (type pn-syntax syn))
  (pn-syntax-init syn 92 47 (logior +pns-flag-drive-root+ +pns-flag-alt-sep+ +pns-flag-case-fold+)))

(defstruct (pn-buf (:conc-name pnb-))
  "Fixed-capacity byte buffer for zero-allocation pathname inputs, components, and formatting."
  (data     (make-array 1088 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (1088)))
  (len      0 :type u32)
  (overflow 0 :type u8))

(defun pn-buf-clear (buf)
  "Reset BUF to empty with cleared overflow latch."
  (declare (type pn-buf buf))
  (setf (pnb-len buf) 0
        (pnb-overflow buf) 0)
  nil)

(defun pn-buf-push (buf b)
  "Append byte B to BUF, latching overflow if full."
  (declare (type pn-buf buf) (type u8 b))
  (let ((n (pnb-len buf)))
    (declare (type u32 n))
    (if (< n +pn-max-path+)
        (progn
          (setf (aref (pnb-data buf) n) b
                (pnb-len buf) (wrap 32 (1+ n)))
          t)
        (progn
          (setf (pnb-overflow buf) 1)
          nil))))

(defmacro pn-buf-set-literal (buf str)
  "Fill PN-BUF BUF at run time from compile-time string literal STR with zero heap allocation."
  (unless (stringp str)
    (error "pn-buf-set-literal: expected a string literal, got ~S" str))
  (let ((n (length str))
        (bg (gensym "BUF"))
        (dg (gensym "DATA")))
    (when (> n +pn-max-path+)
      (error "pn-buf-set-literal: string length ~D exceeds +pn-max-path+ (~D)" n +pn-max-path+))
    (dotimes (i n)
      (let ((code (char-code (char str i))))
        (when (> code 255)
          (error "pn-buf-set-literal: non-byte character code ~D at index ~D" code i))))
    `(let* ((,bg ,buf)
            (,dg (pnb-data ,bg)))
       (setf (pnb-len ,bg) ,n
             (pnb-overflow ,bg) 0)
       ,@(loop for i from 0 below n
               collect `(setf (aref ,dg ,i) ,(char-code (char str i))))
       ,n)))

(defun pn-ascii-letter-p (b)
  (declare (type u8 b))
  (or (and (>= b 65) (<= b 90))
      (and (>= b 97) (<= b 122))))

(defun pn-ascii-lower (b)
  (declare (type u8 b))
  (if (and (>= b 65) (<= b 90))
      (wrap 8 (+ b 32))
      b))

(defun pn-byte-eq-p (a b fold)
  (declare (type u8 a b fold))
  (if (/= fold 0)
      (= (pn-ascii-lower a) (pn-ascii-lower b))
      (= a b)))

(defun pn-sep-byte-p (b sep alt-sep)
  (declare (type u8 b sep alt-sep))
  (or (= b sep)
      (and (/= alt-sep 0) (= b alt-sep))))

(defun pn-buf-equal-p (a b)
  "Exact byte equality between two PN-BUFs."
  (declare (type pn-buf a b))
  (let ((na (pnb-len a)) (nb (pnb-len b)))
    (declare (type u32 na nb))
    (if (/= na nb)
        nil
        (let ((da (pnb-data a)) (db (pnb-data b)) (i 0))
          (declare (type u32 i))
          (loop while (< i na) do
            (when (/= (aref da i) (aref db i))
              (return-from pn-buf-equal-p nil))
            (setq i (wrap 32 (1+ i))))
          t))))

(defun pn-buf-equal-ci-p (a b)
  "ASCII case-insensitive byte equality between two PN-BUFs."
  (declare (type pn-buf a b))
  (let ((na (pnb-len a)) (nb (pnb-len b)))
    (declare (type u32 na nb))
    (if (/= na nb)
        nil
        (let ((da (pnb-data a)) (db (pnb-data b)) (i 0))
          (declare (type u32 i))
          (loop while (< i na) do
            (when (/= (pn-ascii-lower (aref da i)) (pn-ascii-lower (aref db i)))
              (return-from pn-buf-equal-ci-p nil))
            (setq i (wrap 32 (1+ i))))
          t))))

(defun pn-buf-write-console (buf)
  "Write BUF's bytes to the console via HOST-WRITE-CHAR."
  (declare (type pn-buf buf))
  (let ((n (pnb-len buf)) (d (pnb-data buf)) (i 0))
    (declare (type u32 n i))
    (loop while (< i n) do
      (host-write-char (aref d i))
      (setq i (wrap 32 (1+ i)))))
  nil)

;;; ---- 3. Inline byte-slice macros (avoid ctil multi-array specialization blowup) ------------------

(defmacro %pn-copy-slice (dst-arr dst-off src-arr src-off len)
  (let ((da (gensym "DA")) (doff (gensym "DO")) (sa (gensym "SA")) (soff (gensym "SO"))
        (n (gensym "N")) (i (gensym "I")))
    `(let ((,da ,dst-arr) (,doff ,dst-off) (,sa ,src-arr) (,soff ,src-off) (,n ,len) (,i 0))
       (declare (type u32 ,doff ,soff ,n ,i))
       (loop while (< ,i ,n) do
         (setf (aref ,da (wrap 32 (+ ,doff ,i))) (aref ,sa (wrap 32 (+ ,soff ,i))))
         (setq ,i (wrap 32 (+ ,i 1))))
       nil)))

(defmacro %pn-slice-eq-p (arr1 off1 len1 arr2 off2 len2 fold)
  (let ((a1 (gensym "A1")) (o1 (gensym "O1")) (l1 (gensym "L1"))
        (a2 (gensym "A2")) (o2 (gensym "O2")) (l2 (gensym "L2"))
        (fl (gensym "FL")) (i (gensym "I")) (ok (gensym "OK")))
    `(let ((,a1 ,arr1) (,o1 ,off1) (,l1 ,len1)
           (,a2 ,arr2) (,o2 ,off2) (,l2 ,len2)
           (,fl ,fold) (,i 0) (,ok t))
       (declare (type u32 ,o1 ,l1 ,o2 ,l2 ,i) (type u8 ,fl))
       (if (/= ,l1 ,l2)
           nil
           (progn
             (loop while (< ,i ,l1) do
               (unless (pn-byte-eq-p (aref ,a1 (wrap 32 (+ ,o1 ,i)))
                                     (aref ,a2 (wrap 32 (+ ,o2 ,i)))
                                     ,fl)
                 (setq ,ok nil)
                 (return))
               (setq ,i (wrap 32 (+ ,i 1))))
             ,ok)))))

(defmacro %pn-slice-has-wild-p (arr off len)
  (let ((a (gensym "A")) (o (gensym "O")) (l (gensym "L")) (i (gensym "I")) (b (gensym "B")) (w (gensym "W")))
    `(let ((,a ,arr) (,o ,off) (,l ,len) (,i 0) (,w nil))
       (declare (type u32 ,o ,l ,i))
       (loop while (< ,i ,l) do
         (let ((,b (aref ,a (wrap 32 (+ ,o ,i)))))
           (declare (type u8 ,b))
           (when (or (= ,b 42) (= ,b 63))
             (setq ,w t)
             (return)))
         (setq ,i (wrap 32 (+ ,i 1))))
       ,w)))

(defmacro %pn-slice-has-nul-p (arr off len)
  "True when slice contains an embedded NUL byte (0)."
  (let ((a (gensym "A")) (o (gensym "O")) (l (gensym "L")) (i (gensym "I")) (hit (gensym "HIT")))
    `(let ((,a ,arr) (,o ,off) (,l ,len) (,i 0) (,hit nil))
       (declare (type u32 ,o ,l ,i))
       (loop while (< ,i ,l) do
         (when (= (aref ,a (wrap 32 (+ ,o ,i))) 0)
           (setq ,hit t)
           (return))
         (setq ,i (wrap 32 (+ ,i 1))))
       ,hit)))

(defmacro %pn-slice-has-sep-p (arr off len sep alt)
  "True when slice contains a raw separator byte ('/', '\\', SEP, or enabled ALT)."
  (let ((a (gensym "A")) (o (gensym "O")) (l (gensym "L"))
        (sp (gensym "SP")) (al (gensym "AL")) (i (gensym "I")) (b (gensym "B")) (hit (gensym "HIT")))
    `(let ((,a ,arr) (,o ,off) (,l ,len) (,sp ,sep) (,al ,alt) (,i 0) (,hit nil))
       (declare (type u32 ,o ,l ,i) (type u8 ,sp ,al))
       (loop while (< ,i ,l) do
         (let ((,b (aref ,a (wrap 32 (+ ,o ,i)))))
           (declare (type u8 ,b))
           (when (or (= ,b 47) (= ,b 92) (= ,b ,sp) (and (/= ,al 0) (= ,b ,al)))
             (setq ,hit t)
             (return)))
         (setq ,i (wrap 32 (+ ,i 1))))
       ,hit)))

(defmacro %pn-slice-has-sep-dotdot-p (arr off len)
  "True when slice contains a literal '..' token or a '/' or '\\'-delimited '..' sub-token."
  (let ((a (gensym "A")) (o (gensym "O")) (l (gensym "L"))
        (i (gensym "I")) (st (gensym "ST")) (tok (gensym "TOK")) (b (gensym "B")) (hit (gensym "HIT")))
    `(let ((,a ,arr) (,o ,off) (,l ,len) (,i 0) (,st 0) (,hit nil))
       (declare (type u32 ,o ,l ,i ,st))
       (loop while (<= ,i ,l) do
         (let ((,b (if (< ,i ,l) (aref ,a (wrap 32 (+ ,o ,i))) 0)))
           (declare (type u8 ,b))
           (when (or (= ,i ,l) (= ,b 47) (= ,b 92))
             (let ((,tok (wrap 32 (- ,i ,st))))
               (declare (type u32 ,tok))
               (when (and (= ,tok 2)
                          (= (aref ,a (wrap 32 (+ ,o ,st))) 46)
                          (= (aref ,a (wrap 32 (+ ,o ,st 1))) 46))
                 (setq ,hit t)
                 (return)))
             (setq ,st (wrap 32 (+ ,i 1)))))
         (setq ,i (wrap 32 (+ ,i 1))))
       ,hit)))

(defmacro %pn-push-slice (buf arr off len)
  (let ((bg (gensym "B")) (a (gensym "A")) (o (gensym "O")) (l (gensym "L")) (i (gensym "I")))
    `(let ((,bg ,buf) (,a ,arr) (,o ,off) (,l ,len) (,i 0))
       (declare (type u32 ,o ,l ,i))
       (loop while (< ,i ,l) do
         (pn-buf-push ,bg (aref ,a (wrap 32 (+ ,o ,i))))
         (setq ,i (wrap 32 (+ ,i 1))))
       nil)))

;;; ---- 4. CORE-PATHNAME Data-Oriented structure & lifecycle ----------------------------------------

(defstruct (core-pathname (:conc-name pn-))
  "Zero-allocation Data-Oriented portable pathname (0 flags = invalid/empty)."
  (flags        0  :type u32)
  (sep          47 :type u8)
  (alt-sep      0  :type u8)
  (syntax-flags 0  :type u32)
  ;; host component
  (host-kind 0 :type u8)
  (host-len  0 :type u32)
  (host-buf  (make-array 64 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (64)))
  ;; device/drive component
  (dev-kind  0 :type u8)
  (dev-len   0 :type u32)
  (dev-buf   (make-array 32 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (32)))
  ;; directory segments (flat byte pool + parallel SoA metadata)
  (dir-kind  0 :type u8)
  (dir-count 0 :type u32)
  (dir-used  0 :type u32)
  (dir-buf   (make-array 512 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (512)))
  (seg-kind  (make-array 32 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (32)))
  (seg-off   (make-array 32 :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (32)))
  (seg-len   (make-array 32 :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (32)))
  ;; file name component
  (name-kind 0 :type u8)
  (name-len  0 :type u32)
  (name-buf  (make-array 256 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (256)))
  ;; file type (extension) component
  (type-kind 0 :type u8)
  (type-len  0 :type u32)
  (type-buf  (make-array 64 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (64))))

(defun pn-valid-p (p)
  (declare (type core-pathname p))
  (logtest (pn-flags p) +pn-flag-valid+))

(defun pn-overflow-p (p)
  (declare (type core-pathname p))
  (logtest (pn-flags p) +pn-flag-overflow+))

(defun pn-has-nul-p (p)
  (declare (type core-pathname p))
  (logtest (pn-flags p) +pn-flag-has-nul+))

(defun pn-drive-letter-p (p)
  (declare (type core-pathname p))
  (logtest (pn-flags p) +pn-flag-drive-letter+))

(defun pn-normalized-p (p)
  (declare (type core-pathname p))
  (logtest (pn-flags p) +pn-flag-normalized+))

(defun pn-clear (p)
  "Reset P to the invalid/empty zero state (flags = 0)."
  (declare (type core-pathname p))
  (setf (pn-flags p) 0
        (pn-sep p) 47
        (pn-alt-sep p) 0
        (pn-syntax-flags p) 0
        (pn-host-kind p) +pn-comp-none+
        (pn-host-len p) 0
        (pn-dev-kind p) +pn-comp-none+
        (pn-dev-len p) 0
        (pn-dir-kind p) +pn-dir-none+
        (pn-dir-count p) 0
        (pn-dir-used p) 0
        (pn-name-kind p) +pn-comp-none+
        (pn-name-len p) 0
        (pn-type-kind p) +pn-comp-none+
        (pn-type-len p) 0)
  nil)

(defun pn-init (p syn)
  "Initialize P as an empty valid pathname using host path syntax SYN."
  (declare (type core-pathname p) (type pn-syntax syn))
  (pn-clear p)
  (setf (pn-flags p) +pn-flag-valid+
        (pn-sep p) (pns-sep syn)
        (pn-alt-sep p) (pns-alt-sep syn)
        (pn-syntax-flags p) (pns-flags syn))
  p)

(defun pn-copy (dst src)
  "Copy SRC into DST with zero allocation (safe when DST and SRC alias)."
  (declare (type core-pathname dst src))
  (setf (pn-flags dst) (pn-flags src)
        (pn-sep dst) (pn-sep src)
        (pn-alt-sep dst) (pn-alt-sep src)
        (pn-syntax-flags dst) (pn-syntax-flags src)
        (pn-host-kind dst) (pn-host-kind src)
        (pn-host-len dst) (pn-host-len src)
        (pn-dev-kind dst) (pn-dev-kind src)
        (pn-dev-len dst) (pn-dev-len src)
        (pn-dir-kind dst) (pn-dir-kind src)
        (pn-dir-count dst) (pn-dir-count src)
        (pn-dir-used dst) (pn-dir-used src)
        (pn-name-kind dst) (pn-name-kind src)
        (pn-name-len dst) (pn-name-len src)
        (pn-type-kind dst) (pn-type-kind src)
        (pn-type-len dst) (pn-type-len src))
  (%pn-copy-slice (pn-host-buf dst) 0 (pn-host-buf src) 0 (pn-host-len src))
  (%pn-copy-slice (pn-dev-buf dst) 0 (pn-dev-buf src) 0 (pn-dev-len src))
  (%pn-copy-slice (pn-dir-buf dst) 0 (pn-dir-buf src) 0 (pn-dir-used src))
  (let ((nc (pn-dir-count src)) (i 0))
    (declare (type u32 nc i))
    (loop while (< i nc) do
      (setf (aref (pn-seg-kind dst) i) (aref (pn-seg-kind src) i)
            (aref (pn-seg-off dst) i)  (aref (pn-seg-off src) i)
            (aref (pn-seg-len dst) i)  (aref (pn-seg-len src) i))
      (setq i (wrap 32 (1+ i)))))
  (%pn-copy-slice (pn-name-buf dst) 0 (pn-name-buf src) 0 (pn-name-len src))
  (%pn-copy-slice (pn-type-buf dst) 0 (pn-type-buf src) 0 (pn-type-len src))
  dst)

;;; ---- 5. Component mutators & declarative PN-MAKE-PATHNAME ----------------------------------------

(defun %pn-latch-overflow (p)
  (declare (type core-pathname p))
  (setf (pn-flags p)
        (logand (logior (pn-flags p) +pn-flag-overflow+)
                (logxor #xFFFFFFFF +pn-flag-valid+)))
  nil)

(defun %pn-latch-nul (p)
  (declare (type core-pathname p))
  (setf (pn-flags p)
        (logand (logior (pn-flags p) +pn-flag-has-nul+)
                (logxor #xFFFFFFFF +pn-flag-valid+)))
  nil)

(defun %pn-refresh-drive-letter-flag (p)
  (declare (type core-pathname p))
  (if (and (= (pn-dev-kind p) +pn-comp-lit+)
           (logtest (pn-syntax-flags p) +pns-flag-drive-root+)
           (= (pn-dev-len p) 1)
           (pn-ascii-letter-p (aref (pn-dev-buf p) 0)))
      (setf (pn-flags p) (logior (pn-flags p) +pn-flag-drive-letter+))
      (setf (pn-flags p) (logand (pn-flags p) (logxor #xFFFFFFFF +pn-flag-drive-letter+))))
  nil)

(defun pn-set-host (p buf kind)
  "Set P's host component to KIND, copying bytes from BUF when KIND = +PN-COMP-LIT+."
  (declare (type core-pathname p) (type pn-buf buf) (type u8 kind))
  (setf (pn-host-kind p) +pn-comp-none+
        (pn-host-len p) 0)
  (if (= kind +pn-comp-lit+)
      (let ((n (pnb-len buf)))
        (declare (type u32 n))
        (when (or (/= (pnb-overflow buf) 0) (> n +pn-max-host+))
          (return-from pn-set-host (%pn-latch-overflow p)))
        (when (%pn-slice-has-nul-p (pnb-data buf) 0 n)
          (return-from pn-set-host (%pn-latch-nul p)))
        (%pn-copy-slice (pn-host-buf p) 0 (pnb-data buf) 0 n)
        (setf (pn-host-kind p) +pn-comp-lit+
              (pn-host-len p) n)
        t)
      (progn
        (setf (pn-host-kind p) kind)
        t)))

(defun pn-set-device (p buf kind)
  "Set P's device component to KIND, copying bytes from BUF when KIND = +PN-COMP-LIT+.
   Derives +PN-FLAG-DRIVE-LETTER+ from P's syntax flags and runtime device bytes."
  (declare (type core-pathname p) (type pn-buf buf) (type u8 kind))
  (setf (pn-dev-kind p) +pn-comp-none+
        (pn-dev-len p) 0
        (pn-flags p) (logand (pn-flags p) (logxor #xFFFFFFFF +pn-flag-drive-letter+)))
  (if (= kind +pn-comp-lit+)
      (let ((n (pnb-len buf)))
        (declare (type u32 n))
        (when (or (/= (pnb-overflow buf) 0) (> n +pn-max-device+))
          (return-from pn-set-device (%pn-latch-overflow p)))
        (when (%pn-slice-has-nul-p (pnb-data buf) 0 n)
          (return-from pn-set-device (%pn-latch-nul p)))
        (%pn-copy-slice (pn-dev-buf p) 0 (pnb-data buf) 0 n)
        (setf (pn-dev-kind p) +pn-comp-lit+
              (pn-dev-len p) n)
        (%pn-refresh-drive-letter-flag p)
        t)
      (progn
        (setf (pn-dev-kind p) kind)
        t)))

(defun pn-dir-clear (p)
  "Remove all directory segments and set directory kind to +PN-DIR-NONE+."
  (declare (type core-pathname p))
  (setf (pn-flags p) (logand (pn-flags p) (logxor #xFFFFFFFF +pn-flag-normalized+))
        (pn-dir-kind p) +pn-dir-none+
        (pn-dir-count p) 0
        (pn-dir-used p) 0)
  nil)

(defun pn-set-dir-kind (p kind)
  "Set P's directory kind (+PN-DIR-NONE+, +PN-DIR-RELATIVE+, or +PN-DIR-ABSOLUTE+)."
  (declare (type core-pathname p) (type u8 kind))
  (setf (pn-flags p) (logand (pn-flags p) (logxor #xFFFFFFFF +pn-flag-normalized+))
        (pn-dir-kind p) kind)
  (when (= kind +pn-dir-none+)
    (setf (pn-dir-count p) 0
          (pn-dir-used p) 0))
  nil)

(defun %pn-dir-push-raw (p src-buf off slen kind)
  (declare (type core-pathname p) (type pn-buf src-buf) (type u32 off slen) (type u8 kind))
  (setf (pn-flags p) (logand (pn-flags p) (logxor #xFFFFFFFF +pn-flag-normalized+)))
  (let ((cnt (pn-dir-count p)) (used (pn-dir-used p)))
    (declare (type u32 cnt used))
    (when (>= cnt +pn-max-segs+)
      (return-from %pn-dir-push-raw (%pn-latch-overflow p)))
    (if (= kind +pn-seg-normal+)
        (progn
          (when (or (/= (pnb-overflow src-buf) 0)
                    (> slen (wrap 32 (- +pn-max-dir+ used))))
            (return-from %pn-dir-push-raw (%pn-latch-overflow p)))
          (when (%pn-slice-has-nul-p (pnb-data src-buf) off slen)
            (return-from %pn-dir-push-raw (%pn-latch-nul p)))
          (%pn-copy-slice (pn-dir-buf p) used (pnb-data src-buf) off slen)
          (setf (aref (pn-seg-kind p) cnt) +pn-seg-normal+
                (aref (pn-seg-off p) cnt) used
                (aref (pn-seg-len p) cnt) slen
                (pn-dir-used p) (wrap 32 (+ used slen))
                (pn-dir-count p) (wrap 32 (1+ cnt))))
        (setf (aref (pn-seg-kind p) cnt) kind
              (aref (pn-seg-off p) cnt) 0
              (aref (pn-seg-len p) cnt) 0
              (pn-dir-count p) (wrap 32 (1+ cnt))))
    t))

(defun pn-dir-push-seg (p buf kind)
  "Append one directory segment of KIND to P (using BUF's bytes when KIND = +PN-SEG-NORMAL+)."
  (declare (type core-pathname p) (type pn-buf buf) (type u8 kind))
  (%pn-dir-push-raw p buf 0 (pnb-len buf) kind))

(defun pn-set-name (p buf kind)
  "Set P's file name component to KIND, copying bytes from BUF when KIND = +PN-COMP-LIT+."
  (declare (type core-pathname p) (type pn-buf buf) (type u8 kind))
  (setf (pn-name-kind p) +pn-comp-none+
        (pn-name-len p) 0)
  (if (= kind +pn-comp-lit+)
      (let ((n (pnb-len buf)))
        (declare (type u32 n))
        (when (or (/= (pnb-overflow buf) 0) (> n +pn-max-name+))
          (return-from pn-set-name (%pn-latch-overflow p)))
        (when (%pn-slice-has-nul-p (pnb-data buf) 0 n)
          (return-from pn-set-name (%pn-latch-nul p)))
        (%pn-copy-slice (pn-name-buf p) 0 (pnb-data buf) 0 n)
        (setf (pn-name-kind p) +pn-comp-lit+
              (pn-name-len p) n)
        t)
      (progn
        (setf (pn-name-kind p) kind)
        t)))

(defun pn-set-type (p buf kind)
  "Set P's file type component to KIND, copying bytes from BUF when KIND = +PN-COMP-LIT+."
  (declare (type core-pathname p) (type pn-buf buf) (type u8 kind))
  (setf (pn-type-kind p) +pn-comp-none+
        (pn-type-len p) 0)
  (if (= kind +pn-comp-lit+)
      (let ((n (pnb-len buf)))
        (declare (type u32 n))
        (when (or (/= (pnb-overflow buf) 0) (> n +pn-max-type+))
          (return-from pn-set-type (%pn-latch-overflow p)))
        (when (%pn-slice-has-nul-p (pnb-data buf) 0 n)
          (return-from pn-set-type (%pn-latch-nul p)))
        (%pn-copy-slice (pn-type-buf p) 0 (pnb-data buf) 0 n)
        (setf (pn-type-kind p) +pn-comp-lit+
              (pn-type-len p) n)
        t)
      (progn
        (setf (pn-type-kind p) kind)
        t)))

(defmacro pn-make-pathname (dst scratch-buf &key (syntax :%omit) defaults
                                (host :%omit) (device :%omit) (directory :%omit)
                                (name :%omit) (type :%omit))
  "Zero-allocation declarative pathname constructor (CL MAKE-PATHNAME semantics).
   Populates DST using SCRATCH-BUF for any string literals; unsupplied components inherit
   from DEFAULTS if provided, else default to absent (+PN-COMP-NONE+ / +PN-DIR-NONE+)."
  (let ((dg (gensym "DST")) (bg (gensym "BUF")) (forms nil))
    (labels ((emit-comp (setter spec)
               (cond
                 ((eq spec :%omit) nil)
                 ((null spec) `(,setter ,dg ,bg +pn-comp-none+))
                 ((eq spec :wild) `(,setter ,dg ,bg +pn-comp-wild+))
                 ((eq spec :unspecific) `(,setter ,dg ,bg +pn-comp-unspecific+))
                 ((stringp spec)
                  `(progn (pn-buf-set-literal ,bg ,spec)
                          (,setter ,dg ,bg +pn-comp-lit+)))
                 (t `(,setter ,dg ,spec +pn-comp-lit+)))))
      (if defaults
          (progn
            (push `(pn-copy ,dg ,defaults) forms)
            (unless (eq syntax :%omit)
              (let ((sg (gensym "SYN")))
                (push `(let ((,sg ,syntax))
                         (setf (pn-sep ,dg) (pns-sep ,sg)
                               (pn-alt-sep ,dg) (pns-alt-sep ,sg)
                               (pn-syntax-flags ,dg) (pns-flags ,sg))
                         (%pn-refresh-drive-letter-flag ,dg))
                      forms))))
          (push `(pn-init ,dg ,(if (eq syntax :%omit) '*pn-syntax-slash* syntax)) forms))
      (let ((f (emit-comp 'pn-set-host host)))
        (when f (push f forms)))
      (let ((f (emit-comp 'pn-set-device device)))
        (when f (push f forms)))
      (unless (eq directory :%omit)
        (cond
          ((null directory)
           (push `(pn-dir-clear ,dg) forms))
          ((consp directory)
           (let ((head (car directory))
                 (segs (cdr directory)))
             (push `(pn-dir-clear ,dg) forms)
             (push `(pn-set-dir-kind ,dg ,(cond ((eq head :absolute) '+pn-dir-absolute+)
                                                ((eq head :relative) '+pn-dir-relative+)
                                                (t (error "pn-make-pathname: directory must start with :ABSOLUTE or :RELATIVE, got ~S" head))))
                   forms)
             (dolist (s segs)
               (cond
                 ((eq s :up)             (push `(pn-dir-push-seg ,dg ,bg +pn-seg-up+) forms))
                 ((eq s :cur)            (push `(pn-dir-push-seg ,dg ,bg +pn-seg-cur+) forms))
                 ((eq s :wild)           (push `(pn-dir-push-seg ,dg ,bg +pn-seg-wild+) forms))
                 ((eq s :wild-inferiors) (push `(pn-dir-push-seg ,dg ,bg +pn-seg-wild-inf+) forms))
                 ((stringp s)
                  (push `(progn (pn-buf-set-literal ,bg ,s)
                                (pn-dir-push-seg ,dg ,bg +pn-seg-normal+))
                        forms))
                 (t (push `(pn-dir-push-seg ,dg ,s +pn-seg-normal+) forms))))))
          (t (error "pn-make-pathname: invalid :directory spec ~S" directory))))
      (let ((f (emit-comp 'pn-set-name name)))
        (when f (push f forms)))
      (let ((f (emit-comp 'pn-set-type type)))
        (when f (push f forms)))
      `(let ((,dg ,dst) (,bg ,scratch-buf))
         ,@(nreverse forms)
         (pn-valid-p ,dg)))))

;;; ---- 6. Parsing (CL PARSE-NAMESTRING semantics, parameterized by PN-SYNTAX) ----------------------

(defun %pn-parse-dir-seg (dst src-buf off slen)
  (declare (type core-pathname dst) (type pn-buf src-buf) (type u32 off slen))
  (let ((d (pnb-data src-buf)))
    (cond
      ((and (= slen 1) (= (aref d off) 46))
       (%pn-dir-push-raw dst src-buf 0 0 +pn-seg-cur+))
      ((and (= slen 2) (= (aref d off) 46) (= (aref d (wrap 32 (1+ off))) 46))
       (%pn-dir-push-raw dst src-buf 0 0 +pn-seg-up+))
      ((and (= slen 1) (= (aref d off) 42))
       (%pn-dir-push-raw dst src-buf 0 0 +pn-seg-wild+))
      ((and (= slen 2) (= (aref d off) 42) (= (aref d (wrap 32 (1+ off))) 42))
       (%pn-dir-push-raw dst src-buf 0 0 +pn-seg-wild-inf+))
      (t
       (%pn-dir-push-raw dst src-buf off slen +pn-seg-normal+)))))

(defun %pn-parse-filename (dst src-buf pos n)
  (declare (type core-pathname dst) (type pn-buf src-buf) (type u32 pos n))
  (let ((d (pnb-data src-buf))
        (dot +pn-none+)
        (i pos))
    (declare (type u32 dot i))
    (loop while (< i n) do
      (when (= (aref d i) 46)
        (setq dot i))
      (setq i (wrap 32 (1+ i))))
    ;; Split on the last '.' only when it is neither leading (dotfiles like ".bashrc")
    ;; nor trailing (names like "foo."): preserves exact round-trip formatting.
    (if (and (/= dot +pn-none+) (> dot pos) (< (wrap 32 (1+ dot)) n))
        (let ((nlen (wrap 32 (- dot pos)))
              (toff (wrap 32 (1+ dot)))
              (tlen (wrap 32 (- n (wrap 32 (1+ dot))))))
          (declare (type u32 nlen toff tlen))
          (cond
            ((and (= nlen 1) (= (aref d pos) 42))
              (setf (pn-name-kind dst) +pn-comp-wild+
                    (pn-name-len dst) 0))
            ((> nlen +pn-max-name+) (%pn-latch-overflow dst))
            (t
              (%pn-copy-slice (pn-name-buf dst) 0 d pos nlen)
              (setf (pn-name-kind dst) +pn-comp-lit+
                    (pn-name-len dst) nlen)))
          (cond
            ((and (= tlen 1) (= (aref d toff) 42))
              (setf (pn-type-kind dst) +pn-comp-wild+
                    (pn-type-len dst) 0))
            ((> tlen +pn-max-type+) (%pn-latch-overflow dst))
            (t
              (%pn-copy-slice (pn-type-buf dst) 0 d toff tlen)
              (setf (pn-type-kind dst) +pn-comp-lit+
                    (pn-type-len dst) tlen))))
        (let ((flen (wrap 32 (- n pos))))
          (declare (type u32 flen))
          (cond
            ((and (= flen 1) (= (aref d pos) 42))
              (setf (pn-name-kind dst) +pn-comp-wild+
                    (pn-name-len dst) 0))
            ((> flen +pn-max-name+) (%pn-latch-overflow dst))
            (t
              (%pn-copy-slice (pn-name-buf dst) 0 d pos flen)
              (setf (pn-name-kind dst) +pn-comp-lit+
                    (pn-name-len dst) flen)))))))

(defun pn-parse (dst src-buf syn)
  "Parse bytes in SRC-BUF into CORE-PATHNAME DST using host path syntax SYN -> T if valid."
  (declare (type core-pathname dst) (type pn-buf src-buf) (type pn-syntax syn))
  (pn-init dst syn)
  (when (/= (pnb-overflow src-buf) 0)
    (return-from pn-parse (%pn-latch-overflow dst)))
  (let ((n (pnb-len src-buf))
        (d (pnb-data src-buf))
        (sep (pns-sep syn))
        (sflags (pns-flags syn))
        (alt (if (logtest (pns-flags syn) +pns-flag-alt-sep+) (pns-alt-sep syn) 0))
        (pos 0))
    (declare (type u32 n sflags pos) (type u8 sep alt))
    ;; Reject embedded NUL bytes immediately.
    (when (%pn-slice-has-nul-p d 0 n)
      (return-from pn-parse (%pn-latch-nul dst)))
    (when (= n 0)
      (return-from pn-parse t))
    ;; Optional leading double-separator host prefix (//host/...).
    (when (and (logtest sflags +pns-flag-unc-host+)
               (>= n 2)
               (pn-sep-byte-p (aref d 0) sep alt)
               (pn-sep-byte-p (aref d 1) sep alt)
               (or (= n 2) (not (pn-sep-byte-p (aref d 2) sep alt))))
      (let ((j 2))
        (declare (type u32 j))
        (loop while (and (< j n) (not (pn-sep-byte-p (aref d j) sep alt))) do
          (setq j (wrap 32 (1+ j))))
        (let ((hlen (wrap 32 (- j 2))))
          (declare (type u32 hlen))
          (if (> hlen +pn-max-host+)
              (%pn-latch-overflow dst)
              (when (> hlen 0)
                (%pn-copy-slice (pn-host-buf dst) 0 d 2 hlen)
                (setf (pn-host-kind dst) +pn-comp-lit+
                      (pn-host-len dst) hlen))))
        (setf (pn-dir-kind dst) +pn-dir-absolute+)
        (setq pos j)
        (loop while (and (< pos n) (pn-sep-byte-p (aref d pos) sep alt)) do
          (setq pos (wrap 32 (1+ pos))))))
    ;; Optional single-letter drive prefix (e.g. C:\... or C:rel).
    (when (and (= pos 0)
               (logtest sflags +pns-flag-drive-root+)
               (>= n 2)
               (pn-ascii-letter-p (aref d 0))
               (= (aref d 1) 58))
      (setf (aref (pn-dev-buf dst) 0) (aref d 0)
            (pn-dev-len dst) 1
            (pn-dev-kind dst) +pn-comp-lit+
            (pn-flags dst) (logior (pn-flags dst) +pn-flag-drive-letter+))
      (setq pos 2))
    ;; Leading separator(s) mark an absolute directory.
    (when (and (= (pn-dir-kind dst) +pn-dir-none+)
               (< pos n)
               (pn-sep-byte-p (aref d pos) sep alt))
      (setf (pn-dir-kind dst) +pn-dir-absolute+)
      (loop while (and (< pos n) (pn-sep-byte-p (aref d pos) sep alt)) do
        (setq pos (wrap 32 (1+ pos)))))
    ;; Parse remaining directory segments and optional trailing file name/type.
    (loop while (< pos n) do
      (let ((j pos))
        (declare (type u32 j))
        (loop while (and (< j n) (not (pn-sep-byte-p (aref d j) sep alt))) do
          (setq j (wrap 32 (1+ j))))
        (if (< j n)
            (progn
              (when (= (pn-dir-kind dst) +pn-dir-none+)
                (setf (pn-dir-kind dst) +pn-dir-relative+))
              (when (> j pos)
                (%pn-parse-dir-seg dst src-buf pos (wrap 32 (- j pos))))
              (setq pos (wrap 32 (1+ j)))
              (loop while (and (< pos n) (pn-sep-byte-p (aref d pos) sep alt)) do
                (setq pos (wrap 32 (1+ pos)))))
            (let ((flen (wrap 32 (- n pos))))
              (declare (type u32 flen))
              (cond
                ((and (= flen 1) (= (aref d pos) 46))
                 (when (= (pn-dir-kind dst) +pn-dir-none+)
                   (setf (pn-dir-kind dst) +pn-dir-relative+))
                 (%pn-dir-push-raw dst src-buf 0 0 +pn-seg-cur+))
                ((and (= flen 2) (= (aref d pos) 46) (= (aref d (wrap 32 (1+ pos))) 46))
                 (when (= (pn-dir-kind dst) +pn-dir-none+)
                   (setf (pn-dir-kind dst) +pn-dir-relative+))
                 (%pn-dir-push-raw dst src-buf 0 0 +pn-seg-up+))
                ((and (= flen 2) (= (aref d pos) 42) (= (aref d (wrap 32 (1+ pos))) 42))
                 (when (= (pn-dir-kind dst) +pn-dir-none+)
                   (setf (pn-dir-kind dst) +pn-dir-relative+))
                 (%pn-dir-push-raw dst src-buf 0 0 +pn-seg-wild-inf+))
                (t
                 (%pn-parse-filename dst src-buf pos n)))
              (setq pos n)))))
    (pn-valid-p dst)))

(defmacro pn-parse-literal (dst scratch-buf str &optional (syntax '*pn-syntax-slash*))
  "Parse compile-time string literal STR into DST via SCRATCH-BUF under SYNTAX."
  (let ((dg (gensym "DST")) (bg (gensym "BUF")))
    `(let ((,dg ,dst) (,bg ,scratch-buf))
       (pn-buf-set-literal ,bg ,str)
       (pn-parse ,dg ,bg ,syntax))))

;;; ---- 7. Component comparison & accessors ---------------------------------------------------------

(defun %pn-host-eq-p (a b fold)
  (declare (type core-pathname a b) (type u8 fold))
  (let ((ka (pn-host-kind a)) (kb (pn-host-kind b)))
    (declare (type u8 ka kb))
    (cond ((/= ka kb) nil)
          ((/= ka +pn-comp-lit+) t)
          (t (%pn-slice-eq-p (pn-host-buf a) 0 (pn-host-len a)
                             (pn-host-buf b) 0 (pn-host-len b) fold)))))

(defun %pn-dev-eq-p (a b fold)
  (declare (type core-pathname a b) (type u8 fold))
  (let ((ka (pn-dev-kind a)) (kb (pn-dev-kind b)))
    (declare (type u8 ka kb))
    (cond ((/= ka kb) nil)
          ((/= ka +pn-comp-lit+) t)
          (t (%pn-slice-eq-p (pn-dev-buf a) 0 (pn-dev-len a)
                             (pn-dev-buf b) 0 (pn-dev-len b) fold)))))

(defun %pn-seg-eq-p (a ia b ib fold)
  (declare (type core-pathname a b) (type u32 ia ib) (type u8 fold))
  (let ((ka (aref (pn-seg-kind a) ia))
        (kb (aref (pn-seg-kind b) ib)))
    (declare (type u8 ka kb))
    (cond ((/= ka kb) nil)
          ((/= ka +pn-seg-normal+) t)
          (t (%pn-slice-eq-p (pn-dir-buf a) (aref (pn-seg-off a) ia) (aref (pn-seg-len a) ia)
                             (pn-dir-buf b) (aref (pn-seg-off b) ib) (aref (pn-seg-len b) ib)
                             fold)))))

(defun %pn-name-eq-p (a b fold)
  (declare (type core-pathname a b) (type u8 fold))
  (let ((ka (pn-name-kind a)) (kb (pn-name-kind b)))
    (declare (type u8 ka kb))
    (cond ((/= ka kb) nil)
          ((/= ka +pn-comp-lit+) t)
          (t (%pn-slice-eq-p (pn-name-buf a) 0 (pn-name-len a)
                             (pn-name-buf b) 0 (pn-name-len b) fold)))))

(defun %pn-type-eq-p (a b fold)
  (declare (type core-pathname a b) (type u8 fold))
  (let ((ka (pn-type-kind a)) (kb (pn-type-kind b)))
    (declare (type u8 ka kb))
    (cond ((/= ka kb) nil)
          ((/= ka +pn-comp-lit+) t)
          (t (%pn-slice-eq-p (pn-type-buf a) 0 (pn-type-len a)
                             (pn-type-buf b) 0 (pn-type-len b) fold)))))

(defun pn-equal-p (a b)
  "Structural pathname equality respecting A's syntax case-fold rule."
  (declare (type core-pathname a b))
  (unless (and (pn-valid-p a) (pn-valid-p b))
    (return-from pn-equal-p nil))
  (let ((fold (if (logtest (pn-syntax-flags a) +pns-flag-case-fold+) 1 0)))
    (declare (type u8 fold))
    (unless (and (%pn-host-eq-p a b fold)
                 (%pn-dev-eq-p a b fold)
                 (= (pn-dir-kind a) (pn-dir-kind b))
                 (= (pn-dir-count a) (pn-dir-count b))
                 (%pn-name-eq-p a b fold)
                 (%pn-type-eq-p a b fold))
      (return-from pn-equal-p nil))
    (let ((nc (pn-dir-count a)) (i 0))
      (declare (type u32 nc i))
      (loop while (< i nc) do
        (unless (%pn-seg-eq-p a i b i fold)
          (return-from pn-equal-p nil))
        (setq i (wrap 32 (1+ i)))))
    t))

(defun pn-pathname-host (out p)
  "Copy P's host component into OUT -> byte length (0 if none/unspecific)."
  (declare (type pn-buf out) (type core-pathname p))
  (pn-buf-clear out)
  (cond
    ((= (pn-host-kind p) +pn-comp-lit+)
     (%pn-push-slice out (pn-host-buf p) 0 (pn-host-len p)))
    ((= (pn-host-kind p) +pn-comp-wild+)
     (pn-buf-push out 42)))
  (pnb-len out))

(defun pn-pathname-device (out p)
  "Copy P's device/drive component into OUT -> byte length."
  (declare (type pn-buf out) (type core-pathname p))
  (pn-buf-clear out)
  (cond
    ((= (pn-dev-kind p) +pn-comp-lit+)
     (%pn-push-slice out (pn-dev-buf p) 0 (pn-dev-len p)))
    ((= (pn-dev-kind p) +pn-comp-wild+)
     (pn-buf-push out 42)))
  (pnb-len out))

(defun pn-pathname-name (out p)
  "Copy P's file name component into OUT -> byte length."
  (declare (type pn-buf out) (type core-pathname p))
  (pn-buf-clear out)
  (cond
    ((= (pn-name-kind p) +pn-comp-lit+)
     (%pn-push-slice out (pn-name-buf p) 0 (pn-name-len p)))
    ((= (pn-name-kind p) +pn-comp-wild+)
     (pn-buf-push out 42)))
  (pnb-len out))

(defun pn-pathname-type (out p)
  "Copy P's file type component into OUT -> byte length."
  (declare (type pn-buf out) (type core-pathname p))
  (pn-buf-clear out)
  (cond
    ((= (pn-type-kind p) +pn-comp-lit+)
     (%pn-push-slice out (pn-type-buf p) 0 (pn-type-len p)))
    ((= (pn-type-kind p) +pn-comp-wild+)
     (pn-buf-push out 42)))
  (pnb-len out))

(defun pn-directory-kind (p)
  (declare (type core-pathname p))
  (pn-dir-kind p))

(defun pn-directory-count (p)
  (declare (type core-pathname p))
  (pn-dir-count p))

(defun pn-directory-seg-kind (p idx)
  (declare (type core-pathname p) (type u32 idx))
  (if (< idx (pn-dir-count p))
      (aref (pn-seg-kind p) idx)
      +pn-seg-none+))

(defun pn-directory-seg (out p idx)
  "Copy P's directory segment IDX into OUT -> byte length."
  (declare (type pn-buf out) (type core-pathname p) (type u32 idx))
  (pn-buf-clear out)
  (when (< idx (pn-dir-count p))
    (let ((sk (aref (pn-seg-kind p) idx)))
      (declare (type u8 sk))
      (cond
        ((= sk +pn-seg-normal+)
         (%pn-push-slice out (pn-dir-buf p) (aref (pn-seg-off p) idx) (aref (pn-seg-len p) idx)))
        ((= sk +pn-seg-cur+)
         (pn-buf-push out 46))
        ((= sk +pn-seg-up+)
         (pn-buf-push out 46)
         (pn-buf-push out 46))
        ((= sk +pn-seg-wild+)
         (pn-buf-push out 42))
        ((= sk +pn-seg-wild-inf+)
         (pn-buf-push out 42)
         (pn-buf-push out 42)))))
  (pnb-len out))

;;; ---- 8. Wildcard predicate (CL WILD-PATHNAME-P semantics) ----------------------------------------

(defun %pn-dir-wild-p (p)
  (declare (type core-pathname p))
  (let ((nc (pn-dir-count p)) (i 0))
    (declare (type u32 nc i))
    (loop while (< i nc) do
      (let ((sk (aref (pn-seg-kind p) i)))
        (declare (type u8 sk))
        (when (or (= sk +pn-seg-wild+)
                  (= sk +pn-seg-wild-inf+)
                  (and (= sk +pn-seg-normal+)
                       (%pn-slice-has-wild-p (pn-dir-buf p)
                                             (aref (pn-seg-off p) i)
                                             (aref (pn-seg-len p) i))))
          (return-from %pn-dir-wild-p t)))
      (setq i (wrap 32 (1+ i))))
    nil))

(defun pn-wild-p (p &optional (field-key +pn-field-all+))
  "True when P (or the selected FIELD-KEY component) contains a wildcard (*, ?, or **)."
  (declare (type core-pathname p) (type u32 field-key))
  (unless (pn-valid-p p)
    (return-from pn-wild-p nil))
  (let ((hw (or (= (pn-host-kind p) +pn-comp-wild+)
                (and (= (pn-host-kind p) +pn-comp-lit+)
                     (%pn-slice-has-wild-p (pn-host-buf p) 0 (pn-host-len p)))))
        (dw (or (= (pn-dev-kind p) +pn-comp-wild+)
                (and (= (pn-dev-kind p) +pn-comp-lit+)
                     (%pn-slice-has-wild-p (pn-dev-buf p) 0 (pn-dev-len p)))))
        (rw (%pn-dir-wild-p p))
        (nw (or (= (pn-name-kind p) +pn-comp-wild+)
                (and (= (pn-name-kind p) +pn-comp-lit+)
                     (%pn-slice-has-wild-p (pn-name-buf p) 0 (pn-name-len p)))))
        (tw (or (= (pn-type-kind p) +pn-comp-wild+)
                (and (= (pn-type-kind p) +pn-comp-lit+)
                     (%pn-slice-has-wild-p (pn-type-buf p) 0 (pn-type-len p))))))
    (case field-key
      (1 hw)
      (2 dw)
      (3 rw)
      (4 nw)
      (5 tw)
      (t (or hw dw rw nw tw)))))

;;; ---- 9. Formatting (NAMESTRING, FILE-NAMESTRING, DIRECTORY-NAMESTRING, ENOUGH-NAMESTRING) --------

(defun %pn-append-seg (out p idx)
  (declare (type pn-buf out) (type core-pathname p) (type u32 idx))
  (let ((sk (aref (pn-seg-kind p) idx)))
    (declare (type u8 sk))
    (cond
      ((= sk +pn-seg-normal+)
       (%pn-push-slice out (pn-dir-buf p) (aref (pn-seg-off p) idx) (aref (pn-seg-len p) idx)))
      ((= sk +pn-seg-cur+)
       (pn-buf-push out 46))
      ((= sk +pn-seg-up+)
       (pn-buf-push out 46)
       (pn-buf-push out 46))
      ((= sk +pn-seg-wild+)
       (pn-buf-push out 42))
      ((= sk +pn-seg-wild-inf+)
       (pn-buf-push out 42)
       (pn-buf-push out 42))))
  nil)

(defun %pn-append-directory (out p)
  (declare (type pn-buf out) (type core-pathname p))
  (let ((dk (pn-dir-kind p)) (nc (pn-dir-count p)) (sep (pn-sep p)))
    (declare (type u8 dk sep) (type u32 nc))
    (when (= dk +pn-dir-none+)
      (return-from %pn-append-directory nil))
    (when (= dk +pn-dir-absolute+)
      (pn-buf-push out sep))
    (let ((i 0))
      (declare (type u32 i))
      (loop while (< i nc) do
        (%pn-append-seg out p i)
        (pn-buf-push out sep)
        (setq i (wrap 32 (1+ i))))))
  nil)

(defun %pn-append-file (out p)
  (declare (type pn-buf out) (type core-pathname p))
  (let ((nk (pn-name-kind p)) (tk (pn-type-kind p)))
    (declare (type u8 nk tk))
    (cond
      ((= nk +pn-comp-lit+)  (%pn-push-slice out (pn-name-buf p) 0 (pn-name-len p)))
      ((= nk +pn-comp-wild+) (pn-buf-push out 42)))
    (when (or (= tk +pn-comp-lit+) (= tk +pn-comp-wild+))
      (pn-buf-push out 46)
      (if (= tk +pn-comp-lit+)
          (%pn-push-slice out (pn-type-buf p) 0 (pn-type-len p))
          (pn-buf-push out 42))))
  nil)

(defun pn-directory-namestring (out p)
  "Format P's directory component into OUT -> byte length."
  (declare (type pn-buf out) (type core-pathname p))
  (pn-buf-clear out)
  (when (pn-valid-p p)
    (%pn-append-directory out p))
  (pnb-len out))

(defun pn-file-namestring (out p)
  "Format P's name[.type] file component into OUT -> byte length."
  (declare (type pn-buf out) (type core-pathname p))
  (pn-buf-clear out)
  (when (pn-valid-p p)
    (%pn-append-file out p))
  (pnb-len out))

(defun pn-namestring (out p)
  "Format P's complete namestring into OUT -> byte length."
  (declare (type pn-buf out) (type core-pathname p))
  (pn-buf-clear out)
  (unless (pn-valid-p p)
    (return-from pn-namestring 0))
  (let ((sep (pn-sep p)))
    (declare (type u8 sep))
    (when (or (= (pn-host-kind p) +pn-comp-lit+) (= (pn-host-kind p) +pn-comp-wild+))
      (pn-buf-push out sep)
      (pn-buf-push out sep)
      (if (= (pn-host-kind p) +pn-comp-lit+)
          (%pn-push-slice out (pn-host-buf p) 0 (pn-host-len p))
          (pn-buf-push out 42))
      (when (or (= (pn-dev-kind p) +pn-comp-lit+)
                (= (pn-dev-kind p) +pn-comp-wild+)
                (and (/= (pn-dir-kind p) +pn-dir-absolute+)
                     (or (and (= (pn-dir-kind p) +pn-dir-relative+) (> (pn-dir-count p) 0))
                         (= (pn-name-kind p) +pn-comp-lit+)
                         (= (pn-name-kind p) +pn-comp-wild+)
                         (= (pn-type-kind p) +pn-comp-lit+)
                         (= (pn-type-kind p) +pn-comp-wild+))))
        (pn-buf-push out sep)))
    (when (or (= (pn-dev-kind p) +pn-comp-lit+) (= (pn-dev-kind p) +pn-comp-wild+))
      (if (= (pn-dev-kind p) +pn-comp-lit+)
          (%pn-push-slice out (pn-dev-buf p) 0 (pn-dev-len p))
          (pn-buf-push out 42))
      (pn-buf-push out 58))
    ;; Normalized empty relative directory with no file part formats as ".".
    (if (and (= (pn-dir-kind p) +pn-dir-relative+)
             (= (pn-dir-count p) 0)
             (= (pn-host-kind p) +pn-comp-none+)
             (= (pn-dev-kind p) +pn-comp-none+)
             (= (pn-name-kind p) +pn-comp-none+)
             (= (pn-type-kind p) +pn-comp-none+)
             (pn-normalized-p p))
        (pn-buf-push out 46)
        (progn
          (%pn-append-directory out p)
          (%pn-append-file out p))))
  (pnb-len out))

(defun pn-enough-namestring (out p defaults)
  "Format the shortest namestring into OUT that merges with DEFAULTS back to P -> byte length."
  (declare (type pn-buf out) (type core-pathname p defaults))
  (pn-buf-clear out)
  (unless (pn-valid-p p)
    (return-from pn-enough-namestring 0))
  (unless (pn-valid-p defaults)
    (return-from pn-enough-namestring (pn-namestring out p)))
  (let ((fold (if (logtest (pn-syntax-flags p) +pns-flag-case-fold+) 1 0)))
    (declare (type u8 fold))
    (unless (and (%pn-host-eq-p p defaults fold)
                 (%pn-dev-eq-p p defaults fold))
      (return-from pn-enough-namestring (pn-namestring out p)))
    (let ((pdk (pn-dir-kind p)) (ddk (pn-dir-kind defaults))
          (pc (pn-dir-count p)) (dc (pn-dir-count defaults))
          (dir-eq nil) (dir-sub nil))
      (declare (type u8 pdk ddk) (type u32 pc dc))
      (when (and (= pdk ddk)
                 (or (= pdk +pn-dir-absolute+) (= pdk +pn-dir-none+))
                 (>= pc dc))
        (let ((match t) (i 0))
          (declare (type u32 i))
          (loop while (< i dc) do
            (unless (%pn-seg-eq-p p i defaults i fold)
              (setq match nil)
              (return))
            (setq i (wrap 32 (1+ i))))
          (when match
            (if (= pc dc)
                (setq dir-eq t)
                (when (= pdk +pn-dir-absolute+)
                  (setq dir-sub t))))))
      (cond
        (dir-eq nil)
        (dir-sub
         (let ((i dc) (sep (pn-sep p)))
           (declare (type u32 i) (type u8 sep))
           (loop while (< i pc) do
             (%pn-append-seg out p i)
             (pn-buf-push out sep)
             (setq i (wrap 32 (1+ i))))))
        (t
         (%pn-append-directory out p)))
      (let ((same-file (and (%pn-name-eq-p p defaults fold)
                            (%pn-type-eq-p p defaults fold))))
        (unless (and dir-eq same-file)
          (%pn-append-file out p)))))
  (pnb-len out))

;;; ---- 10. Merging & directory conversion (CL MERGE-PATHNAMES semantics) ---------------------------

(defun pn-merge (dst path defaults)
  "Merge PATH onto DEFAULTS into DST (CL MERGE-PATHNAMES semantics, aliasing-safe) -> T if valid."
  (declare (type core-pathname dst path defaults))
  (unless (and (pn-valid-p path) (pn-valid-p defaults))
    (pn-clear dst)
    (return-from pn-merge nil))
  (let ((tmp-dir  (make-array 512 :element-type 'u8 :initial-element 0))
        (tmp-kind (make-array 32  :element-type 'u8 :initial-element 0))
        (tmp-off  (make-array 32  :element-type 'u32 :initial-element 0))
        (tmp-len  (make-array 32  :element-type 'u32 :initial-element 0))
        (out-dk   +pn-dir-none+)
        (out-cnt  0)
        (out-used 0)
        (ovf      0)
        (fold     (if (logtest (pn-syntax-flags path) +pns-flag-case-fold+) 1 0))
        (pdk      (pn-dir-kind path))
        (ddk      (pn-dir-kind defaults))
        (same-host t)
        (same-vol t))
    (declare (type u8 out-dk ovf fold pdk ddk) (type u32 out-cnt out-used))
    ;; If PATH specifies a different host or drive/device than DEFAULTS, do not merge
    ;; DEFAULTS's directory (or device across hosts) onto PATH's foreign volume.
    (when (and (/= (pn-host-kind path) +pn-comp-none+)
               (not (%pn-host-eq-p path defaults fold)))
      (setq same-host nil)
      (setq same-vol nil))
    (when (and (/= (pn-dev-kind path) +pn-comp-none+)
               (/= (pn-dev-kind defaults) +pn-comp-none+)
               (not (%pn-dev-eq-p path defaults fold)))
      (setq same-vol nil))
    ;; Stage merged directory segments on the stack so DST may alias PATH or DEFAULTS.
    (cond
      ((= pdk +pn-dir-absolute+)
       (setq out-dk +pn-dir-absolute+)
       (let ((pc (pn-dir-count path)) (i 0))
         (declare (type u32 pc i))
         (loop while (< i pc) do
           (let ((sk (aref (pn-seg-kind path) i))
                 (sl (aref (pn-seg-len path) i)))
             (declare (type u8 sk) (type u32 sl))
             (setf (aref tmp-kind out-cnt) sk)
             (if (= sk +pn-seg-normal+)
                 (progn
                   (%pn-copy-slice tmp-dir out-used (pn-dir-buf path) (aref (pn-seg-off path) i) sl)
                   (setf (aref tmp-off out-cnt) out-used
                         (aref tmp-len out-cnt) sl)
                   (setq out-used (wrap 32 (+ out-used sl))))
                 (setf (aref tmp-off out-cnt) 0
                       (aref tmp-len out-cnt) 0))
             (setq out-cnt (wrap 32 (1+ out-cnt))))
           (setq i (wrap 32 (1+ i))))))
      ((= pdk +pn-dir-none+)
       (when same-vol
         (setq out-dk ddk)
         (let ((dc (pn-dir-count defaults)) (i 0))
           (declare (type u32 dc i))
           (loop while (< i dc) do
             (let ((sk (aref (pn-seg-kind defaults) i))
                   (sl (aref (pn-seg-len defaults) i)))
               (declare (type u8 sk) (type u32 sl))
               (setf (aref tmp-kind out-cnt) sk)
               (if (= sk +pn-seg-normal+)
                   (progn
                     (%pn-copy-slice tmp-dir out-used (pn-dir-buf defaults) (aref (pn-seg-off defaults) i) sl)
                     (setf (aref tmp-off out-cnt) out-used
                           (aref tmp-len out-cnt) sl)
                     (setq out-used (wrap 32 (+ out-used sl))))
                   (setf (aref tmp-off out-cnt) 0
                         (aref tmp-len out-cnt) 0))
               (setq out-cnt (wrap 32 (1+ out-cnt))))
             (setq i (wrap 32 (1+ i)))))))
      (t
       ;; Relative directory in PATH: append onto DEFAULTS's directory when on same volume.
       (if (and same-vol (/= ddk +pn-dir-none+))
           (progn
             (setq out-dk ddk)
             (let ((dc (pn-dir-count defaults)) (i 0))
               (declare (type u32 dc i))
               (loop while (< i dc) do
                 (let ((sk (aref (pn-seg-kind defaults) i))
                       (sl (aref (pn-seg-len defaults) i)))
                   (declare (type u8 sk) (type u32 sl))
                   (setf (aref tmp-kind out-cnt) sk)
                   (if (= sk +pn-seg-normal+)
                       (progn
                         (%pn-copy-slice tmp-dir out-used (pn-dir-buf defaults) (aref (pn-seg-off defaults) i) sl)
                         (setf (aref tmp-off out-cnt) out-used
                               (aref tmp-len out-cnt) sl)
                         (setq out-used (wrap 32 (+ out-used sl))))
                       (setf (aref tmp-off out-cnt) 0
                             (aref tmp-len out-cnt) 0))
                   (setq out-cnt (wrap 32 (1+ out-cnt))))
                 (setq i (wrap 32 (1+ i))))))
           (setq out-dk +pn-dir-relative+))
       (let ((pc (pn-dir-count path)) (i 0))
         (declare (type u32 pc i))
         (loop while (< i pc) do
           (when (>= out-cnt +pn-max-segs+)
             (setq ovf 1)
             (return))
           (let ((sk (aref (pn-seg-kind path) i))
                 (sl (aref (pn-seg-len path) i)))
             (declare (type u8 sk) (type u32 sl))
             (if (= sk +pn-seg-normal+)
                 (if (> (+ out-used sl) +pn-max-dir+)
                     (progn (setq ovf 1) (return))
                     (progn
                       (%pn-copy-slice tmp-dir out-used (pn-dir-buf path) (aref (pn-seg-off path) i) sl)
                       (setf (aref tmp-kind out-cnt) sk
                             (aref tmp-off out-cnt) out-used
                             (aref tmp-len out-cnt) sl)
                       (setq out-used (wrap 32 (+ out-used sl)))))
                 (setf (aref tmp-kind out-cnt) sk
                       (aref tmp-off out-cnt) 0
                       (aref tmp-len out-cnt) 0))
             (setq out-cnt (wrap 32 (1+ out-cnt))))
           (setq i (wrap 32 (1+ i)))))))
    ;; Commit syntax, host, device, name, type, and staged directory into DST.
    (let* ((use-path-host (/= (pn-host-kind path) +pn-comp-none+))
           (use-path-dev  (/= (pn-dev-kind path) +pn-comp-none+))
           (inherit-dev   (and (not use-path-dev) same-host))
           (use-path-name (/= (pn-name-kind path) +pn-comp-none+))
           (use-path-type (/= (pn-type-kind path) +pn-comp-none+))
           (drv-bit (cond
                      (use-path-dev (logand (pn-flags path) +pn-flag-drive-letter+))
                      (inherit-dev  (logand (pn-flags defaults) +pn-flag-drive-letter+))
                      (t 0))))
      (declare (type u32 drv-bit))
      (setf (pn-sep dst) (pn-sep path)
            (pn-alt-sep dst) (pn-alt-sep path)
            (pn-syntax-flags dst) (pn-syntax-flags path))
      (if use-path-host
          (progn
            (%pn-copy-slice (pn-host-buf dst) 0 (pn-host-buf path) 0 (pn-host-len path))
            (setf (pn-host-kind dst) (pn-host-kind path)
                  (pn-host-len dst) (pn-host-len path)))
          (progn
            (%pn-copy-slice (pn-host-buf dst) 0 (pn-host-buf defaults) 0 (pn-host-len defaults))
            (setf (pn-host-kind dst) (pn-host-kind defaults)
                  (pn-host-len dst) (pn-host-len defaults))))
      (cond
        (use-path-dev
         (%pn-copy-slice (pn-dev-buf dst) 0 (pn-dev-buf path) 0 (pn-dev-len path))
         (setf (pn-dev-kind dst) (pn-dev-kind path)
               (pn-dev-len dst) (pn-dev-len path)))
        (inherit-dev
         (%pn-copy-slice (pn-dev-buf dst) 0 (pn-dev-buf defaults) 0 (pn-dev-len defaults))
         (setf (pn-dev-kind dst) (pn-dev-kind defaults)
               (pn-dev-len dst) (pn-dev-len defaults)))
        (t
         (setf (pn-dev-kind dst) +pn-comp-none+
               (pn-dev-len dst) 0)))
      (if use-path-name
          (progn
            (%pn-copy-slice (pn-name-buf dst) 0 (pn-name-buf path) 0 (pn-name-len path))
            (setf (pn-name-kind dst) (pn-name-kind path)
                  (pn-name-len dst) (pn-name-len path)))
          (progn
            (%pn-copy-slice (pn-name-buf dst) 0 (pn-name-buf defaults) 0 (pn-name-len defaults))
            (setf (pn-name-kind dst) (pn-name-kind defaults)
                  (pn-name-len dst) (pn-name-len defaults))))
      (if use-path-type
          (progn
            (%pn-copy-slice (pn-type-buf dst) 0 (pn-type-buf path) 0 (pn-type-len path))
            (setf (pn-type-kind dst) (pn-type-kind path)
                  (pn-type-len dst) (pn-type-len path)))
          (progn
            (%pn-copy-slice (pn-type-buf dst) 0 (pn-type-buf defaults) 0 (pn-type-len defaults))
            (setf (pn-type-kind dst) (pn-type-kind defaults)
                  (pn-type-len dst) (pn-type-len defaults))))
      (setf (pn-dir-kind dst) out-dk
            (pn-dir-count dst) out-cnt
            (pn-dir-used dst) out-used)
      (%pn-copy-slice (pn-dir-buf dst) 0 tmp-dir 0 out-used)
      (let ((i 0))
        (declare (type u32 i))
        (loop while (< i out-cnt) do
          (setf (aref (pn-seg-kind dst) i) (aref tmp-kind i)
                (aref (pn-seg-off dst) i)  (aref tmp-off i)
                (aref (pn-seg-len dst) i)  (aref tmp-len i))
          (setq i (wrap 32 (1+ i)))))
      (if (/= ovf 0)
          (progn
            (setf (pn-flags dst) (logior drv-bit +pn-flag-overflow+))
            nil)
          (progn
            (setf (pn-flags dst) (logior drv-bit +pn-flag-valid+))
            t)))))

(defun pn-as-directory (dst src)
  "Convert file-form SRC (e.g. '/var/data') into directory form ('/var/data/') in DST."
  (declare (type core-pathname dst src))
  (unless (pn-valid-p src)
    (pn-clear dst)
    (return-from pn-as-directory nil))
  (pn-copy dst src)
  (let ((nk (pn-name-kind dst)) (tk (pn-type-kind dst)))
    (declare (type u8 nk tk))
    (when (or (= nk +pn-comp-lit+) (= nk +pn-comp-wild+)
              (= tk +pn-comp-lit+) (= tk +pn-comp-wild+))
      (let ((fbuf (make-array 321 :element-type 'u8 :initial-element 0))
            (flen 0))
        (declare (type u32 flen))
        (cond
          ((= nk +pn-comp-lit+)
           (%pn-copy-slice fbuf 0 (pn-name-buf dst) 0 (pn-name-len dst))
           (setq flen (pn-name-len dst)))
          ((= nk +pn-comp-wild+)
           (setf (aref fbuf 0) 42)
           (setq flen 1)))
        (when (or (= tk +pn-comp-lit+) (= tk +pn-comp-wild+))
          (setf (aref fbuf flen) 46)
          (setq flen (wrap 32 (1+ flen)))
          (if (= tk +pn-comp-lit+)
              (progn
                (%pn-copy-slice fbuf flen (pn-type-buf dst) 0 (pn-type-len dst))
                (setq flen (wrap 32 (+ flen (pn-type-len dst)))))
              (progn
                (setf (aref fbuf flen) 42)
                (setq flen (wrap 32 (1+ flen))))))
        (when (> flen 0)
          (when (= (pn-dir-kind dst) +pn-dir-none+)
            (setf (pn-dir-kind dst) +pn-dir-relative+))
          (let ((sk (cond
                      ((and (= flen 1) (= (aref fbuf 0) 46)) +pn-seg-cur+)
                      ((and (= flen 2) (= (aref fbuf 0) 46) (= (aref fbuf 1) 46)) +pn-seg-up+)
                      ((and (= flen 1) (= (aref fbuf 0) 42)) +pn-seg-wild+)
                      ((and (= flen 2) (= (aref fbuf 0) 42) (= (aref fbuf 1) 42)) +pn-seg-wild-inf+)
                      (t +pn-seg-normal+)))
                (cnt (pn-dir-count dst))
                (used (pn-dir-used dst)))
            (declare (type u8 sk) (type u32 cnt used))
            (when (>= cnt +pn-max-segs+)
              (return-from pn-as-directory (%pn-latch-overflow dst)))
            (if (= sk +pn-seg-normal+)
                (if (> flen (wrap 32 (- +pn-max-dir+ used)))
                    (return-from pn-as-directory (%pn-latch-overflow dst))
                    (progn
                      (%pn-copy-slice (pn-dir-buf dst) used fbuf 0 flen)
                      (setf (aref (pn-seg-kind dst) cnt) +pn-seg-normal+
                            (aref (pn-seg-off dst) cnt) used
                            (aref (pn-seg-len dst) cnt) flen
                            (pn-dir-used dst) (wrap 32 (+ used flen))
                            (pn-dir-count dst) (wrap 32 (1+ cnt)))))
                (setf (aref (pn-seg-kind dst) cnt) sk
                      (aref (pn-seg-off dst) cnt) 0
                      (aref (pn-seg-len dst) cnt) 0
                      (pn-dir-count dst) (wrap 32 (1+ cnt))
                      (pn-flags dst) (logand (pn-flags dst)
                                             (logxor #xFFFFFFFF +pn-flag-normalized+)))))))))
  (setf (pn-name-kind dst) +pn-comp-none+
        (pn-name-len dst) 0
        (pn-type-kind dst) +pn-comp-none+
        (pn-type-len dst) 0)
  (pn-valid-p dst))

;;; ---- 11. Portable Normalization ('.', '..', root clamping, separator normalization) --------------

(defun pn-normalize (dst src)
  "Normalize SRC into DST (safe when DST and SRC alias): removes '.' segments, collapses
   normal/'..' pairs, clamps '..' at absolute roots, and marks +PN-FLAG-NORMALIZED+."
  (declare (type core-pathname dst src))
  (unless (pn-valid-p src)
    (pn-clear dst)
    (return-from pn-normalize nil))
  (let ((st-kind (make-array 32 :element-type 'u8 :initial-element 0))
        (st-src  (make-array 32 :element-type 'u32 :initial-element 0))
        (tmp-dir (make-array 512 :element-type 'u8 :initial-element 0))
        (tmp-off (make-array 32 :element-type 'u32 :initial-element 0))
        (tmp-len (make-array 32 :element-type 'u32 :initial-element 0))
        (top     0)
        (nc      (pn-dir-count src))
        (dk      (pn-dir-kind src))
        (i       0))
    (declare (type u32 top nc i) (type u8 dk))
    (loop while (< i nc) do
      (let ((sk (aref (pn-seg-kind src) i)))
        (declare (type u8 sk))
        (cond
          ((= sk +pn-seg-cur+) nil)
          ((= sk +pn-seg-up+)
           (cond
             ((and (> top 0) (= (aref st-kind (wrap 32 (1- top))) +pn-seg-normal+))
              (setq top (wrap 32 (1- top))))
             ((and (= top 0) (= dk +pn-dir-absolute+))
              ;; Absolute root clamps '..' so normalization never escapes above root.
              nil)
             (t
              (setf (aref st-kind top) +pn-seg-up+
                    (aref st-src top) i)
              (setq top (wrap 32 (1+ top))))))
          (t
           (setf (aref st-kind top) sk
                 (aref st-src top) i)
           (setq top (wrap 32 (1+ top))))))
      (setq i (wrap 32 (1+ i))))
    ;; Compact kept directory bytes into local stack buffer before writing DST.
    (let ((used 0) (k 0))
      (declare (type u32 used k))
      (loop while (< k top) do
        (let ((sk (aref st-kind k))
              (si (aref st-src k)))
          (declare (type u8 sk) (type u32 si))
          (if (= sk +pn-seg-normal+)
              (let ((sl (aref (pn-seg-len src) si)))
                (declare (type u32 sl))
                (%pn-copy-slice tmp-dir used (pn-dir-buf src) (aref (pn-seg-off src) si) sl)
                (setf (aref tmp-off k) used
                      (aref tmp-len k) sl)
                (setq used (wrap 32 (+ used sl))))
              (setf (aref tmp-off k) 0
                    (aref tmp-len k) 0)))
        (setq k (wrap 32 (1+ k))))
      (pn-copy dst src)
      (setf (pn-dir-count dst) top
            (pn-dir-used dst) used)
      (when (and (= dk +pn-dir-relative+)
                 (= top 0)
                 (or (/= (pn-name-kind dst) +pn-comp-none+)
                     (/= (pn-type-kind dst) +pn-comp-none+)))
        (setf (pn-dir-kind dst) +pn-dir-none+))
      (%pn-copy-slice (pn-dir-buf dst) 0 tmp-dir 0 used)
      (let ((m 0))
        (declare (type u32 m))
        (loop while (< m top) do
          (setf (aref (pn-seg-kind dst) m) (aref st-kind m)
                (aref (pn-seg-off dst) m)  (aref tmp-off m)
                (aref (pn-seg-len dst) m)  (aref tmp-len m))
          (setq m (wrap 32 (1+ m)))))
      (setf (pn-flags dst) (logior (pn-flags dst) +pn-flag-normalized+))
      t)))

;;; ---- 12. Portable Confinement (matching host_file_confined_p semantics cleanly) ------------------

(defun %pn-has-traversal-p (p)
  "True when P contains any '..' directory segment or '/'/'\\'-delimited '..' sub-token."
  (declare (type core-pathname p))
  (let ((nc (pn-dir-count p)) (i 0))
    (declare (type u32 nc i))
    (loop while (< i nc) do
      (let ((sk (aref (pn-seg-kind p) i)))
        (declare (type u8 sk))
        (when (= sk +pn-seg-up+)
          (return-from %pn-has-traversal-p t))
        (when (and (= sk +pn-seg-normal+)
                   (%pn-slice-has-sep-dotdot-p (pn-dir-buf p)
                                               (aref (pn-seg-off p) i)
                                               (aref (pn-seg-len p) i)))
          (return-from %pn-has-traversal-p t)))
      (setq i (wrap 32 (1+ i)))))
  ;; Assemble combined name[.type] so a '..' split across name and type (e.g. "sub\..\secret"
  ;; parsed as name="sub\." and type="\secret") cannot evade traversal detection.
  (let ((fbuf (make-array 321 :element-type 'u8 :initial-element 0))
        (flen 0))
    (declare (type u32 flen))
    (when (= (pn-name-kind p) +pn-comp-lit+)
      (%pn-copy-slice fbuf 0 (pn-name-buf p) 0 (pn-name-len p))
      (setq flen (pn-name-len p)))
    (when (= (pn-type-kind p) +pn-comp-lit+)
      (setf (aref fbuf flen) 46)
      (setq flen (wrap 32 (1+ flen)))
      (%pn-copy-slice fbuf flen (pn-type-buf p) 0 (pn-type-len p))
      (setq flen (wrap 32 (+ flen (pn-type-len p)))))
    (when (and (> flen 0) (%pn-slice-has-sep-dotdot-p fbuf 0 flen))
      (return-from %pn-has-traversal-p t)))
  nil)

(defun %pn-has-raw-sep-p (p)
  "True when any literal component of P contains a raw separator byte ('/', '\\', sep, or alt-sep)."
  (declare (type core-pathname p))
  (let ((sep (pn-sep p))
        (alt (if (logtest (pn-syntax-flags p) +pns-flag-alt-sep+) (pn-alt-sep p) 0)))
    (declare (type u8 sep alt))
    (when (and (= (pn-host-kind p) +pn-comp-lit+)
               (%pn-slice-has-sep-p (pn-host-buf p) 0 (pn-host-len p) sep alt))
      (return-from %pn-has-raw-sep-p t))
    (when (and (= (pn-dev-kind p) +pn-comp-lit+)
               (%pn-slice-has-sep-p (pn-dev-buf p) 0 (pn-dev-len p) sep alt))
      (return-from %pn-has-raw-sep-p t))
    (let ((nc (pn-dir-count p)) (i 0))
      (declare (type u32 nc i))
      (loop while (< i nc) do
        (when (and (= (aref (pn-seg-kind p) i) +pn-seg-normal+)
                   (%pn-slice-has-sep-p (pn-dir-buf p)
                                        (aref (pn-seg-off p) i)
                                        (aref (pn-seg-len p) i)
                                        sep alt))
          (return-from %pn-has-raw-sep-p t))
        (setq i (wrap 32 (1+ i)))))
    (when (and (= (pn-name-kind p) +pn-comp-lit+)
               (%pn-slice-has-sep-p (pn-name-buf p) 0 (pn-name-len p) sep alt))
      (return-from %pn-has-raw-sep-p t))
    (when (and (= (pn-type-kind p) +pn-comp-lit+)
               (%pn-slice-has-sep-p (pn-type-buf p) 0 (pn-type-len p) sep alt))
      (return-from %pn-has-raw-sep-p t))
    nil))

(defun pn-confined-p (root path)
  "True when absolute PATH is strictly confined within absolute directory ROOT.
   Rejects invalid/overflow/NUL/wildcard pathnames, relative paths, host/drive mismatches,
   prefix traps ('/root2' vs '/root'), '..' segments (including intermediate symlink traversal),
   '/'/'\\'-delimited '..' escape attempts, and raw separator bytes in literal components."
  (declare (type core-pathname root path))
  (unless (and (pn-valid-p root) (pn-valid-p path))
    (return-from pn-confined-p nil))
  (when (or (pn-overflow-p root) (pn-overflow-p path)
            (pn-has-nul-p root)  (pn-has-nul-p path)
            (pn-wild-p root +pn-field-all+)
            (pn-wild-p path +pn-field-all+))
    (return-from pn-confined-p nil))
  (unless (and (= (pn-dir-kind root) +pn-dir-absolute+)
               (= (pn-dir-kind path) +pn-dir-absolute+))
    (return-from pn-confined-p nil))
  (when (or (%pn-has-traversal-p root) (%pn-has-traversal-p path)
            (%pn-has-raw-sep-p root)   (%pn-has-raw-sep-p path))
    (return-from pn-confined-p nil))
  (let ((fold (if (logtest (pn-syntax-flags root) +pns-flag-case-fold+) 1 0)))
    (declare (type u8 fold))
    (unless (and (%pn-host-eq-p root path fold)
                 (%pn-dev-eq-p root path fold))
      (return-from pn-confined-p nil))
    ;; Build canonical component lists (non-'.' directory segments + optional combined name[.type])
    ;; on the stack so '/var/data' and '/var/data/' match identically without prefix traps.
    (let ((r-segs (make-array 32 :element-type 'u32 :initial-element 0))
          (p-segs (make-array 32 :element-type 'u32 :initial-element 0))
          (r-file (make-array 321 :element-type 'u8 :initial-element 0))
          (p-file (make-array 321 :element-type 'u8 :initial-element 0))
          (rk 0) (pk 0) (rflen 0) (pflen 0))
      (declare (type u32 rk pk rflen pflen))
      (let ((rn (pn-dir-count root)) (i 0))
        (declare (type u32 rn i))
        (loop while (< i rn) do
          (when (= (aref (pn-seg-kind root) i) +pn-seg-normal+)
            (setf (aref r-segs rk) i)
            (setq rk (wrap 32 (1+ rk))))
          (setq i (wrap 32 (1+ i)))))
      (let ((pn (pn-dir-count path)) (i 0))
        (declare (type u32 pn i))
        (loop while (< i pn) do
          (when (= (aref (pn-seg-kind path) i) +pn-seg-normal+)
            (setf (aref p-segs pk) i)
            (setq pk (wrap 32 (1+ pk))))
          (setq i (wrap 32 (1+ i)))))
      (when (= (pn-name-kind root) +pn-comp-lit+)
        (%pn-copy-slice r-file 0 (pn-name-buf root) 0 (pn-name-len root))
        (setq rflen (pn-name-len root)))
      (when (= (pn-type-kind root) +pn-comp-lit+)
        (setf (aref r-file rflen) 46)
        (setq rflen (wrap 32 (1+ rflen)))
        (%pn-copy-slice r-file rflen (pn-type-buf root) 0 (pn-type-len root))
        (setq rflen (wrap 32 (+ rflen (pn-type-len root)))))
      (when (= (pn-name-kind path) +pn-comp-lit+)
        (%pn-copy-slice p-file 0 (pn-name-buf path) 0 (pn-name-len path))
        (setq pflen (pn-name-len path)))
      (when (= (pn-type-kind path) +pn-comp-lit+)
        (setf (aref p-file pflen) 46)
        (setq pflen (wrap 32 (1+ pflen)))
        (%pn-copy-slice p-file pflen (pn-type-buf path) 0 (pn-type-len path))
        (setq pflen (wrap 32 (+ pflen (pn-type-len path)))))
      (let ((r-tot (wrap 32 (+ rk (if (> rflen 0) 1 0))))
            (p-tot (wrap 32 (+ pk (if (> pflen 0) 1 0))))
            (i 0))
        (declare (type u32 r-tot p-tot i))
        (when (< p-tot r-tot)
          (return-from pn-confined-p nil))
        (loop while (< i r-tot) do
          (let ((ok (cond
                      ((< i rk)
                        (let ((ri (aref r-segs i)))
                          (declare (type u32 ri))
                          (if (< i pk)
                              (let ((pi-idx (aref p-segs i)))
                                (declare (type u32 pi-idx))
                                (%pn-slice-eq-p (pn-dir-buf root) (aref (pn-seg-off root) ri) (aref (pn-seg-len root) ri)
                                                (pn-dir-buf path) (aref (pn-seg-off path) pi-idx) (aref (pn-seg-len path) pi-idx)
                                                fold))
                              (%pn-slice-eq-p (pn-dir-buf root) (aref (pn-seg-off root) ri) (aref (pn-seg-len root) ri)
                                              p-file 0 pflen fold))))
                      ((< i pk)
                        (let ((pi-idx (aref p-segs i)))
                          (declare (type u32 pi-idx))
                          (%pn-slice-eq-p r-file 0 rflen
                                          (pn-dir-buf path) (aref (pn-seg-off path) pi-idx) (aref (pn-seg-len path) pi-idx)
                                          fold)))
                      (t (%pn-slice-eq-p r-file 0 rflen p-file 0 pflen fold)))))
            (unless ok
              (return-from pn-confined-p nil)))
          (setq i (wrap 32 (1+ i))))
        t))))

(defun pn-resolve-under (dst root-dir candidate)
  "Merge CANDIDATE onto directory-form ROOT-DIR into DST and verify strict confinement.
   Aliasing-safe (even when DST aliases ROOT-DIR or CANDIDATE) with zero heap allocation.
   Returns T when confined; clears DST and returns NIL on any escape or invalid input."
  (declare (type core-pathname dst root-dir candidate))
  (unless (and (pn-valid-p root-dir) (pn-valid-p candidate))
    (pn-clear dst)
    (return-from pn-resolve-under nil))
  (when (or (pn-overflow-p root-dir) (pn-overflow-p candidate)
            (pn-has-nul-p root-dir)  (pn-has-nul-p candidate)
            (pn-wild-p root-dir +pn-field-all+)
            (pn-wild-p candidate +pn-field-all+)
            (/= (pn-dir-kind root-dir) +pn-dir-absolute+)
            (%pn-has-traversal-p root-dir) (%pn-has-traversal-p candidate)
            (%pn-has-raw-sep-p root-dir)   (%pn-has-raw-sep-p candidate))
    (pn-clear dst)
    (return-from pn-resolve-under nil))
  ;; Snapshot ROOT-DIR's identity and canonical components onto the stack before merging
  ;; so DST aliasing ROOT-DIR cannot overwrite ROOT-DIR prior to confinement verification.
  (let ((fold    (if (logtest (pn-syntax-flags root-dir) +pns-flag-case-fold+) 1 0))
        (r-hkind (pn-host-kind root-dir))
        (r-hlen  (pn-host-len root-dir))
        (r-hbuf  (make-array 64  :element-type 'u8  :initial-element 0))
        (r-dkind (pn-dev-kind root-dir))
        (r-dlen  (pn-dev-len root-dir))
        (r-dbuf  (make-array 32  :element-type 'u8  :initial-element 0))
        (r-dir   (make-array 512 :element-type 'u8  :initial-element 0))
        (r-off   (make-array 32  :element-type 'u32 :initial-element 0))
        (r-len   (make-array 32  :element-type 'u32 :initial-element 0))
        (r-file  (make-array 321 :element-type 'u8  :initial-element 0))
        (rk      0)
        (r-used  0)
        (rflen   0))
    (declare (type u8 fold r-hkind r-dkind) (type u32 r-hlen r-dlen rk r-used rflen))
    (when (= r-hkind +pn-comp-lit+)
      (%pn-copy-slice r-hbuf 0 (pn-host-buf root-dir) 0 r-hlen))
    (when (= r-dkind +pn-comp-lit+)
      (%pn-copy-slice r-dbuf 0 (pn-dev-buf root-dir) 0 r-dlen))
    (let ((rn (pn-dir-count root-dir)) (i 0))
      (declare (type u32 rn i))
      (loop while (< i rn) do
        (when (= (aref (pn-seg-kind root-dir) i) +pn-seg-normal+)
          (let ((sl (aref (pn-seg-len root-dir) i)))
            (declare (type u32 sl))
            (%pn-copy-slice r-dir r-used (pn-dir-buf root-dir) (aref (pn-seg-off root-dir) i) sl)
            (setf (aref r-off rk) r-used
                  (aref r-len rk) sl)
            (setq r-used (wrap 32 (+ r-used sl)))
            (setq rk (wrap 32 (1+ rk)))))
        (setq i (wrap 32 (1+ i)))))
    (when (= (pn-name-kind root-dir) +pn-comp-lit+)
      (%pn-copy-slice r-file 0 (pn-name-buf root-dir) 0 (pn-name-len root-dir))
      (setq rflen (pn-name-len root-dir)))
    (when (= (pn-type-kind root-dir) +pn-comp-lit+)
      (setf (aref r-file rflen) 46)
      (setq rflen (wrap 32 (1+ rflen)))
      (%pn-copy-slice r-file rflen (pn-type-buf root-dir) 0 (pn-type-len root-dir))
      (setq rflen (wrap 32 (+ rflen (pn-type-len root-dir)))))
    (unless (pn-merge dst candidate root-dir)
      (pn-clear dst)
      (return-from pn-resolve-under nil))
    (when (or (not (pn-valid-p dst))
              (pn-overflow-p dst)
              (pn-has-nul-p dst)
              (pn-wild-p dst +pn-field-all+)
              (/= (pn-dir-kind dst) +pn-dir-absolute+)
              (%pn-has-traversal-p dst)
              (%pn-has-raw-sep-p dst))
      (pn-clear dst)
      (return-from pn-resolve-under nil))
    (unless (and (= r-hkind (pn-host-kind dst))
                 (or (/= r-hkind +pn-comp-lit+)
                     (%pn-slice-eq-p r-hbuf 0 r-hlen (pn-host-buf dst) 0 (pn-host-len dst) fold))
                 (= r-dkind (pn-dev-kind dst))
                 (or (/= r-dkind +pn-comp-lit+)
                     (%pn-slice-eq-p r-dbuf 0 r-dlen (pn-dev-buf dst) 0 (pn-dev-len dst) fold)))
      (pn-clear dst)
      (return-from pn-resolve-under nil))
    (let ((p-segs (make-array 32  :element-type 'u32 :initial-element 0))
          (p-file (make-array 321 :element-type 'u8  :initial-element 0))
          (pk 0) (pflen 0))
      (declare (type u32 pk pflen))
      (let ((pn (pn-dir-count dst)) (i 0))
        (declare (type u32 pn i))
        (loop while (< i pn) do
          (when (= (aref (pn-seg-kind dst) i) +pn-seg-normal+)
            (setf (aref p-segs pk) i)
            (setq pk (wrap 32 (1+ pk))))
          (setq i (wrap 32 (1+ i)))))
      (when (= (pn-name-kind dst) +pn-comp-lit+)
        (%pn-copy-slice p-file 0 (pn-name-buf dst) 0 (pn-name-len dst))
        (setq pflen (pn-name-len dst)))
      (when (= (pn-type-kind dst) +pn-comp-lit+)
        (setf (aref p-file pflen) 46)
        (setq pflen (wrap 32 (1+ pflen)))
        (%pn-copy-slice p-file pflen (pn-type-buf dst) 0 (pn-type-len dst))
        (setq pflen (wrap 32 (+ pflen (pn-type-len dst)))))
      (let ((r-tot (wrap 32 (+ rk (if (> rflen 0) 1 0))))
            (p-tot (wrap 32 (+ pk (if (> pflen 0) 1 0))))
            (i 0))
        (declare (type u32 r-tot p-tot i))
        (when (< p-tot r-tot)
          (pn-clear dst)
          (return-from pn-resolve-under nil))
        (loop while (< i r-tot) do
          (let ((ok (cond
                      ((< i rk)
                        (if (< i pk)
                            (let ((pi-idx (aref p-segs i)))
                              (declare (type u32 pi-idx))
                              (%pn-slice-eq-p r-dir (aref r-off i) (aref r-len i)
                                              (pn-dir-buf dst) (aref (pn-seg-off dst) pi-idx) (aref (pn-seg-len dst) pi-idx)
                                              fold))
                            (%pn-slice-eq-p r-dir (aref r-off i) (aref r-len i)
                                            p-file 0 pflen fold)))
                      ((< i pk)
                        (let ((pi-idx (aref p-segs i)))
                          (declare (type u32 pi-idx))
                          (%pn-slice-eq-p r-file 0 rflen
                                          (pn-dir-buf dst) (aref (pn-seg-off dst) pi-idx) (aref (pn-seg-len dst) pi-idx)
                                          fold)))
                      (t (%pn-slice-eq-p r-file 0 rflen p-file 0 pflen fold)))))
            (unless ok
              (pn-clear dst)
              (return-from pn-resolve-under nil)))
          (setq i (wrap 32 (1+ i))))
        t))))

;;; ---- 13. Eval-time Common Lisp string adapters (not lowered into runtime C99) --------------------

(defun pn-string->buf (str buf)
  "Eval/build-time helper: copy CL string STR into PN-BUF BUF -> length."
  (pn-buf-clear buf)
  (let ((n (length str)))
    (dotimes (i n)
      (let ((code (char-code (char str i))))
        (when (> code 255)
          (error "pn-string->buf: non-byte character code ~D at index ~D" code i))
        (pn-buf-push buf code)))
    (pnb-len buf)))

(defun pn-buf->string (buf)
  "Eval/build-time helper: return a CL string with BUF's bytes."
  (let* ((n (pnb-len buf))
         (d (pnb-data buf))
         (s (make-string n)))
    (dotimes (i n s)
      (setf (char s i) (code-char (aref d i))))))
