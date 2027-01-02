;;;; grvenc.lisp - shared derived instruction-word writer from DEFISA/DEFINSN encodings for all grv hosts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One arch-neutral encoding writer for every grv back end (issue #3988):
;;;;   - Word geometry derived from DEFISA: word width, 32-bit word count, and byte/word order (:big or :little).
;;;;   - Build-time template words derived directly from DEFINSN encodings (single-ISA or multi-slot VLIW ISAs,
;;;;     checking that combined slot fixed bits do not conflict) without per-ISA assemblers or manual bit slicing.
;;;;   - Static-subset field writers and readers (GRV-ENC-PUT, GRV-ENC-SET, GRV-ENC-PUT-MANY, GRV-ENC-SET-MANY,
;;;;     GRV-ENC-READ) for multi-word u32 buffers, respecting :big and :little endian word order, cross-word fields,
;;;;     and full 1..64-bit fields (using u32 for width <= 32 and u64 for 33..64-bit fields with zero shift-UB).
;;;;   - Static-subset single-word u64 builder and reader (GRV-ENC-WORD-U64, GRV-ENC-READ-U64) for 32/64-bit ISAs.
;;;;   - Declarative word-buffer writer generator (DEFINE-GRV-ENC-WRITER) producing bounds-checked static-subset
;;;;     BEGIN, END, LOAD-SLOT, and STORE-SLOT functions for any host's code array.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(grv-enc-word-bits grv-enc-word-count grv-enc-endian
            grv-enc-find-field grv-enc-field-info grv-enc-field-mask
            grv-enc-split-words grv-enc-join-words grv-enc-field-parts
            grv-enc-template grv-enc-template-n grv-enc-multi-template grv-enc-template-u64
            grv-enc-put grv-enc-set grv-enc-put-many grv-enc-set-many grv-enc-read
            grv-enc-word-u64 grv-enc-read-u64
            define-grv-enc-writer)
          :core)

  (defun grv-enc-word-bits (isa)
    "Total bit width of one normalised instruction word of ISA."
    (isa-word-bits (find-isa isa)))

  (defun grv-enc-word-count (isa)
    "Number of 32-bit words needed to hold one instruction of ISA."
    (ceiling (grv-enc-word-bits isa) 32))

  (defun grv-enc-endian (isa)
    "Word order of ISA (:big -> MSB 32-bit word first; :little -> LSB 32-bit word first)."
    (isa-endian (find-isa isa)))

  (defun grv-enc-big-endian-p (isa)
    "Return T for :big endian and NIL for :little endian; signal an error for any other endianness."
    (ecase (grv-enc-endian isa)
      (:big t)
      (:little nil)))

  (defun grv-enc-find-field (isa name field)
    "Return (pos width) for FIELD of DEFINSN NAME in ISA, or nil when absent."
    (let ((f (find (string field) (insn-fields (find-insn isa name))
                   :key (lambda (entry) (string (first entry))) :test #'string-equal)))
      (and f (list (second f) (third f)))))

  (defun grv-enc-field-info (isa name field)
    "Return (pos width) for FIELD of DEFINSN NAME in ISA, signalling an error when absent."
    (or (grv-enc-find-field isa name field)
        (error "grvenc: ~A of ~S has no field ~A" name isa field)))

  (defun grv-enc-field-mask (isa name field)
    "All-ones bitmask (2^width - 1) for FIELD of DEFINSN NAME in ISA."
    (1- (ash 1 (second (grv-enc-field-info isa name field)))))

  (defun grv-enc-split-words (isa word &optional nwords)
    "Split integer instruction WORD of ISA into NWORDS (default full word count) 32-bit words
     in ISA's memory word order (:big -> MSB word first; :little -> LSB word first)."
    (let* ((n (or nwords (grv-enc-word-count isa)))
           (big (grv-enc-big-endian-p isa)))
      (loop for i below n
            for shift = (* 32 (if big (- n i 1) i))
            collect (ldb (byte 32 shift) word))))

  (defun grv-enc-join-words (isa words)
    "Combine a list of 32-bit WORDS in ISA's memory word order back into one instruction integer."
    (let* ((n (length words))
           (big (grv-enc-big-endian-p isa))
           (acc 0))
      (loop for w in words for i from 0
            for shift = (* 32 (if big (- n i 1) i))
            do (setq acc (logior acc (ash (ldb (byte 32 0) w) shift))))
      acc))

  (defun grv-enc-field-parts (isa name field &optional nwords)
    "Map FIELD of DEFINSN NAME of ISA onto 32-bit word slices in ISA's memory word order:
     ((word-idx lsb-in-word bits lsb-in-field) ...), one entry per 32-bit word touched.
     Signals an error if FIELD extends past the NWORDS * 32-bit slice."
    (destructuring-bind (pos width) (grv-enc-field-info isa name field)
      (let* ((n (or nwords (grv-enc-word-count isa)))
             (big (grv-enc-big-endian-p isa))
             (end (+ pos width)))
        (when (> end (* 32 n))
          (error "grvenc: field ~A of ~A (~S) reaches bit ~D, past ~D-bit (~D-word) slice"
                 field name isa (1- end) (* 32 n) n))
        (loop for i below n
              for base = (* 32 (if big (- n i 1) i))
              for lo = (max pos base)
              for hi = (min end (+ base 32))
              when (< lo hi)
                collect (list i (- lo base) (- hi lo) (- lo pos))))))

  (defun grv-enc-template (isa name &rest fields)
    "Encode DEFINSN NAME of ISA with plist FIELDS and return its 32-bit template words in ISA's word order."
    (grv-enc-split-words isa (apply #'isa-encode isa name fields)))

  (defun grv-enc-template-n (isa name nwords &rest fields)
    "Encode DEFINSN NAME of ISA with plist FIELDS and return its NWORDS 32-bit template words in ISA's word order."
    (grv-enc-split-words isa (apply #'isa-encode isa name fields) nwords))

  (defun grv-enc-multi-template (specs &rest fields)
    "Encode a multi-slot instruction whose word is the bitwise OR of SPECS ((isa name) ...),
     each encoded from its DEFINSN with plist FIELDS, and return its 32-bit template words.
     Verifies all slots share word width/endianness and have non-conflicting fixed bits."
    (unless specs
      (error "grvenc: GRV-ENC-MULTI-TEMPLATE needs at least one (isa name) spec"))
    (let* ((isa0 (caar specs))
           (bits0 (grv-enc-word-bits isa0))
           (end0 (grv-enc-endian isa0))
           (seen-mask 0)
           (seen-match 0)
           (word 0))
      (grv-enc-big-endian-p isa0)
      (dolist (spec specs)
        (destructuring-bind (isa name) spec
          (unless (and (= (grv-enc-word-bits isa) bits0) (eq (grv-enc-endian isa) end0))
            (error "grvenc: slot ~S (~D bits ~S) disagrees with ~S (~D bits ~S)"
                   isa (grv-enc-word-bits isa) (grv-enc-endian isa) isa0 bits0 end0))
          (let* ((info (find-insn isa name))
                 (m (insn-mask info))
                 (v (insn-match info))
                 (overlap (logand seen-mask m)))
            (when (/= (logand seen-match overlap) (logand v overlap))
              (error "grvenc: multi-slot fixed bits conflict at ~S (~A), mask #x~X" isa name overlap))
            (setq seen-mask (logior seen-mask m)
                  seen-match (logior seen-match v)))
          (setq word (logior word (apply #'isa-encode isa name fields)))))
      (grv-enc-split-words isa0 word)))

  (defun grv-enc-template-u64 (isa name &rest fields)
    "Encode DEFINSN NAME of ISA (width <= 64 bits) with plist FIELDS as one u64 integer."
    (when (> (grv-enc-word-bits isa) 64)
      (error "grvenc: ~S is ~D bits wide, exceeds u64" isa (grv-enc-word-bits isa)))
    (apply #'isa-encode isa name fields))

  (defun grv-enc-check-pairs (who pairs reject-dups)
    (unless (evenp (length pairs))
      (error "grvenc: ~A expects field/value pairs, got ~D argument(s)" who (length pairs)))
    (when reject-dups
      (let ((seen nil))
        (loop for (f nil) on pairs by #'cddr
              when f do
                (let ((fname (string f)))
                  (when (member fname seen :test #'string-equal)
                    (error "grvenc: duplicate field ~A in ~A" f who))
                  (push fname seen))))))

  (defun grv-enc-slice-expr (x wide to bits from)
    "Build a u32 expression placing BITS bits of X starting at FROM into bit position TO (0..31)."
    (let ((extracted (cond
                       (wide `(wrap 32 (ldb (byte ,bits ,from) ,x)))
                       ((and (= from 0) (= bits 32)) x)
                       (t `(ldb (byte ,bits ,from) ,x)))))
      (if (= to 0) extracted `(wrap 32 (ash ,extracted ,to))))))

;;; ---- static-subset multi-word (u32 array) field writers & reader -----------

(defmacro grv-enc-put (words isa name field v &optional nwords)
  "Write V into zero-initialized FIELD of instruction NAME (of ISA) in u32 array WORDS.
   Supports fields up to 64 bits wide (u32 for <= 32, u64 for 33..64). Expands to nil when FIELD is nil."
  (when field
    (destructuring-bind (pos width) (grv-enc-field-info isa name field)
      (declare (ignore pos))
      (when (> width 64)
        (error "grvenc: field ~A of ~A (~S) is ~D bits wide, exceeds 64" field name isa width))
      (let ((parts (grv-enc-field-parts isa name field nwords))
            (wide (> width 32)))
        (if (integerp v)
            (let ((forms (loop for (i to bits from) in parts
                               for chunk = (ldb (byte 32 0) (ash (ldb (byte bits from) v) to))
                               when (/= chunk 0)
                                 collect `(setf (aref ,words ,i) (logior (aref ,words ,i) ,chunk)))))
              (when forms `(progn ,@forms nil)))
            (let ((x (gensym "V")))
              `(let ((,x ,v))
                 (declare (type ,(if wide 'u64 'u32) ,x))
                 ,@(loop for (i to bits from) in parts
                         collect `(setf (aref ,words ,i)
                                        (logior (aref ,words ,i) ,(grv-enc-slice-expr x wide to bits from))))
                 nil)))))))

(defmacro grv-enc-set (words isa name field v &optional nwords)
  "Clear and write V into FIELD of instruction NAME (of ISA) in u32 array WORDS.
   Supports fields up to 64 bits wide (u32 for <= 32, u64 for 33..64). Expands to nil when FIELD is nil."
  (when field
    (destructuring-bind (pos width) (grv-enc-field-info isa name field)
      (declare (ignore pos))
      (when (> width 64)
        (error "grvenc: field ~A of ~A (~S) is ~D bits wide, exceeds 64" field name isa width))
      (let ((parts (grv-enc-field-parts isa name field nwords))
            (wide (> width 32)))
        (if (integerp v)
            `(progn
               ,@(loop for (i to bits from) in parts
                       for clear = (logxor #xFFFFFFFF (ash (1- (ash 1 bits)) to))
                       for chunk = (ldb (byte 32 0) (ash (ldb (byte bits from) v) to))
                       collect `(setf (aref ,words ,i)
                                      ,(if (= chunk 0)
                                           `(logand (aref ,words ,i) ,clear)
                                           `(logior (logand (aref ,words ,i) ,clear) ,chunk))))
               nil)
            (let ((x (gensym "V")))
              `(let ((,x ,v))
                 (declare (type ,(if wide 'u64 'u32) ,x))
                 ,@(loop for (i to bits from) in parts
                         for clear = (logxor #xFFFFFFFF (ash (1- (ash 1 bits)) to))
                         collect `(setf (aref ,words ,i)
                                        (logior (logand (aref ,words ,i) ,clear)
                                                ,(grv-enc-slice-expr x wide to bits from))))
                 nil)))))))

(defmacro grv-enc-put-many (words isa name &rest pairs)
  "Write multiple distinct FIELD VALUE pairs into zero-initialized fields of u32 array WORDS."
  (grv-enc-check-pairs 'grv-enc-put-many pairs t)
  `(progn
     ,@(loop for (f v) on pairs by #'cddr
             when f collect `(grv-enc-put ,words ,isa ,name ,f ,v))
     nil))

(defmacro grv-enc-set-many (words isa name &rest pairs)
  "Clear and write multiple FIELD VALUE pairs into u32 array WORDS."
  (grv-enc-check-pairs 'grv-enc-set-many pairs nil)
  `(progn
     ,@(loop for (f v) on pairs by #'cddr
             when f collect `(grv-enc-set ,words ,isa ,name ,f ,v))
     nil))

(defmacro grv-enc-read (words isa name field &optional nwords)
  "Extract FIELD of instruction NAME (of ISA) from u32 array WORDS (u32 when width <= 32, u64 when 33..64)."
  (destructuring-bind (pos width) (grv-enc-field-info isa name field)
    (declare (ignore pos))
    (when (> width 64)
      (error "grvenc: field ~A of ~A (~S) is ~D bits wide, exceeds 64" field name isa width))
    (let* ((wide (> width 32))
           (parts (grv-enc-field-parts isa name field nwords))
           (terms (loop for (i to bits from) in parts
                        for raw = `(ldb (byte ,bits ,to) (aref ,words ,i))
                        for slice = (if wide `(wrap 64 ,raw) raw)
                        collect (cond
                                  ((= from 0) slice)
                                  (wide `(wrap 64 (ash ,slice ,from)))
                                  (t `(wrap 32 (ash ,slice ,from)))))))
      `(the ,(if wide 'u64 'u32) ,(if (= (length terms) 1) (first terms) `(logior ,@terms))))))

;;; ---- static-subset single-word (u64) builder & reader ----------------------

(defmacro grv-enc-word-u64 (isa name &rest pairs)
  "Build one encoded u64 instruction word for DEFINSN NAME of ISA (width <= 64) from distinct FIELD VALUE pairs.
   Constant field values are folded into the instruction's fixed bits at build time."
  (when (> (grv-enc-word-bits isa) 64)
    (error "grvenc: ~S is ~D bits wide, exceeds u64" isa (grv-enc-word-bits isa)))
  (grv-enc-check-pairs 'grv-enc-word-u64 pairs t)
  (let* ((info (find-insn isa name))
         (const (insn-match info))
         (terms nil))
    (loop for (f v) on pairs by #'cddr
          when f do
            (destructuring-bind (pos width) (grv-enc-field-info isa name f)
              (if (integerp v)
                  (setq const (dpb v (byte width pos) const))
                  (let ((masked (if (= width 64) `(wrap 64 ,v) `(wrap 64 (ldb (byte ,width 0) ,v)))))
                    (setq const (dpb 0 (byte width pos) const))
                    (push (if (= pos 0) masked `(wrap 64 (ash ,masked ,pos))) terms)))))
    (if terms
        `(the u64 (logior ,const ,@(nreverse terms)))
        `(the u64 ,const))))

(defmacro grv-enc-read-u64 (word isa name field)
  "Extract FIELD of DEFINSN NAME of ISA from a u64 instruction WORD."
  (destructuring-bind (pos width) (grv-enc-field-info isa name field)
    (if (<= width 32)
        `(the u32 (ldb (byte ,width ,pos) ,word))
        `(the u64 (ldb (byte ,width ,pos) ,word)))))

;;; ---- shared static-subset word-buffer writer generator ---------------------

(defmacro define-grv-enc-writer (prefix &key isa word-count max-insns code count last work on-overflow)
  "Define bounds-checked static-subset multi-word instruction-buffer helpers for a grv back end:
     (<PREFIX>-BEGIN w0 ... w<N-1>)   copy template words into WORK
     (<PREFIX>-END)                   append WORK into CODE at COUNT (calling ON-OVERFLOW if full),
                                      update LAST (when given) and increment COUNT
     (<PREFIX>-LOAD-SLOT slot)        copy slot SLOT from CODE into WORK (zeros WORK and calls ON-OVERFLOW if OOB)
     (<PREFIX>-STORE-SLOT slot)       copy WORK back into slot SLOT of CODE (calls ON-OVERFLOW if OOB)
   WORD-COUNT defaults to (GRV-ENC-WORD-COUNT ISA). Requires :max-insns, :code, :count, :work, and :on-overflow."
  (unless max-insns (error "grvenc: DEFINE-GRV-ENC-WRITER requires :max-insns"))
  (unless code (error "grvenc: DEFINE-GRV-ENC-WRITER requires :code"))
  (unless count (error "grvenc: DEFINE-GRV-ENC-WRITER requires :count"))
  (unless work (error "grvenc: DEFINE-GRV-ENC-WRITER requires :work"))
  (unless on-overflow (error "grvenc: DEFINE-GRV-ENC-WRITER requires :on-overflow"))
  (let* ((n (or word-count (and isa (grv-enc-word-count isa))
                (error "grvenc: DEFINE-GRV-ENC-WRITER needs :isa or :word-count")))
         (pkg (symbol-package prefix))
         (begin-fn (intern (format nil "~A-BEGIN" prefix) pkg))
         (end-fn   (intern (format nil "~A-END" prefix) pkg))
         (load-fn  (intern (format nil "~A-LOAD-SLOT" prefix) pkg))
         (store-fn (intern (format nil "~A-STORE-SLOT" prefix) pkg))
         (wargs    (loop for i below n collect (gensym (format nil "W~D-" i))))
         (slot-v   (gensym "SLOT"))
         (at-v     (gensym "AT")))
    (flet ((idx (base i) (if (= i 0) base `(+ ,base ,i))))
      `(progn
         (defun ,begin-fn ,wargs
           (declare (type u32 ,@wargs))
           (setf ,@(loop for w in wargs for i from 0 append `((aref ,work ,i) ,w)))
           nil)
         (defun ,end-fn ()
           (if (>= ,count ,max-insns)
               ,on-overflow
               (let ((,at-v ,(if (= n 1) count `(* ,n ,count))))
                 (declare (type u32 ,at-v))
                 (setf ,@(loop for i below n append `((aref ,code ,(idx at-v i)) (aref ,work ,i))))
                 (setq ,@(when last `(,last ,count))
                       ,count (+ ,count 1))))
           nil)
         (defun ,load-fn (,slot-v)
           (declare (type u32 ,slot-v))
           (if (< ,slot-v ,max-insns)
               (let ((,at-v ,(if (= n 1) slot-v `(* ,n ,slot-v))))
                 (declare (type u32 ,at-v))
                 (setf ,@(loop for i below n append `((aref ,work ,i) (aref ,code ,(idx at-v i))))))
               (progn
                 (setf ,@(loop for i below n append `((aref ,work ,i) 0)))
                 ,on-overflow))
           nil)
         (defun ,store-fn (,slot-v)
           (declare (type u32 ,slot-v))
           (if (< ,slot-v ,max-insns)
               (let ((,at-v ,(if (= n 1) slot-v `(* ,n ,slot-v))))
                 (declare (type u32 ,at-v))
                 (setf ,@(loop for i below n append `((aref ,code ,(idx at-v i)) (aref ,work ,i)))))
               ,on-overflow)
           nil)))))
