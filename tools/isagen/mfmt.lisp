;;;; c.lisp - C parsers derived from the media formats' descriptions (src/lib/mediafmt), for a build.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/media.md, "Format descriptions". Run by buildgen.cmake (ctil --eval after core, src/lib/package.lisp and
;;;; the descriptions) into the build's gen/mfmt.h, never committed: what a build uses comes from the
;;;; descriptions, as a build-time step. For each syntax with :root t a structure of its kept elements and
;;;; `int mfmt_<name>(struct mfmt_bits *b, [params,] struct mfmt_<name> *o)` (0, or -1 for a stream the syntax
;;;; refuses: an element out of its range, a check, the bits run out); the other syntaxes as static functions
;;;; their callers' :sub reach; each table as an array; each framing as a function that finds the next unit
;;;; (and, for markers with :stuffing, one that finds where a scan's entropy-coded data ends);
;;;; the NAL unit's payload unescaped as its :payload says. tests/media/fmt.c holds the parsers to FFmpeg's
;;;; reading of the same streams, and tests/media/bench.c times them against FFmpeg's own.

(in-package :lib)

(defun mg-c (sym) (substitute #\_ #\- (string-downcase (symbol-name sym))))

(defun mg-field-p (item) (and (consp item) (symbolp (car item)) (not (keywordp (car item)))))

(defun mg-prop (item key) (getf (cddr item) key))

;;; ---- inlined sub-syntaxes: a syntax with :inline PREFIX is read in its caller's body, its fields kept in
;;; the caller's result, each name it defines (its parameters, fields, variables, loop indices) given PREFIX

(defun mg-while-props (it)
  "a :while's keywords after its condition (:index VAR :max M :count NAME), and its items"
  (let ((rest (cddr it)) (props nil))
    (loop while (and rest (keywordp (car rest)))
          do (push (pop rest) props) (push (pop rest) props))
    (values (nreverse props) rest)))

(defun mg-defined (items)
  "every name ITEMS define: fields, :let variables, :repeat and :while indices, :while counts"
  (let ((out nil))
    (dolist (it items out)
      (cond ((mg-field-p it) (pushnew (car it) out))
            ((member (car it) '(:let :set)) (pushnew (cadr it) out))
            ((eq (car it) :when) (setq out (union out (mg-defined (cddr it)))))
            ((eq (car it) :repeat) (pushnew (car (cadr it)) out) (setq out (union out (mg-defined (cddr it)))))
            ((eq (car it) :while)
             (multiple-value-bind (props body) (mg-while-props it)
               (when (getf props :index) (pushnew (getf props :index) out))
               (when (getf props :count) (pushnew (getf props :count) out))
               (setq out (union out (mg-defined body)))))))))

(defun mg-rename (tree map)
  (cond ((and (symbolp tree) (not (keywordp tree))) (let ((m (assoc tree map))) (if m (cdr m) tree)))
        ((consp tree) (cons (mg-rename (car tree) map) (mg-rename (cdr tree) map)))
        (t tree)))

(defun mg-expand (items)
  "ITEMS with every :sub of an :inline syntax read in place (its parameters bound by :let), recursively"
  (let ((out nil))
    (dolist (it items (nreverse out))
      (cond ((and (consp it) (eq (car it) :sub) (getf (second (media-syntax (cadr it))) :inline))
             (let* ((s (media-syntax (cadr it))) (prefix (getf (second s) :inline))
                    (params (getf (second s) :params))
                    (map (mapcar (lambda (n) (cons n (intern (format nil "~A-~A" prefix (symbol-name n)) :lib)))
                                 (union params (mg-defined (cddr s))))))
               (loop for p in params for a in (cddr it)
                     do (push (list :let (cdr (assoc p map)) a) out))
               (dolist (x (mg-expand (mg-rename (cddr s) map))) (push x out))))
            ((and (consp it) (eq (car it) :when))
             (push (list* :when (cadr it) (mg-expand (cddr it))) out))
            ((and (consp it) (eq (car it) :repeat))
             (push (list* :repeat (cadr it) (mg-expand (cddr it))) out))
            ((and (consp it) (eq (car it) :while))
             (multiple-value-bind (props body) (mg-while-props it)
               (push (append (list :while (cadr it)) props (mg-expand body)) out)))
            (t (push it out))))))

;;; ---- what a syntax keeps: ((name kind ctype dims nil default) ...), kind :scalar or :array, DIMS the loops
;;; it is inside ((index max) ...), outermost first

(defvar *mg-kept* nil)
(defvar *mg-locals* nil "((name . default) ...)")

(defun mg-note-local (name default)
  (unless (or (assoc name *mg-locals*) (assoc name *mg-kept*))
    (setq *mg-locals* (append *mg-locals* (list (cons name default))))))

(defun mg-ctype (type) (if (member (car type) '(se su)) "int32_t" "uint32_t"))

(defun mg-keep (name ctype dims default)
  (let ((k (assoc name *mg-kept*)))
    (cond ((null k)
           (dolist (d dims)
             (unless (second d) (error "isagen (mfmt.lisp): ~A is kept inside the loop of ~A, which has no :max" name (first d))))
           (setq *mg-kept* (append *mg-kept* (list (list name (if dims :array :scalar) ctype dims nil default)))))
          ((not (equal (fourth k) dims))
           (error "isagen (mfmt.lisp): ~A is kept in two places of different loops" name)))))

(defun mg-collect (items dims root)
  (dolist (it items)
    (cond ((mg-field-p it)
           (let ((name (car it)))
             (if (or (not root) (mg-prop it :local))
                 (mg-note-local name (or (mg-prop it :default) 0))
                 (mg-keep name (mg-ctype (cadr it)) dims (and (null dims) (mg-prop it :default))))))
          ((eq (car it) :when) (mg-collect (cddr it) dims root))
          ((eq (car it) :while)
           (multiple-value-bind (props body) (mg-while-props it)
             (let ((index (getf props :index)))
               (when (getf props :count)
                 (if root (mg-keep (getf props :count) "int64_t" dims nil) (mg-note-local (getf props :count) 0)))
               (mg-collect body (if index (append dims (list (list index (getf props :max)))) dims) root))))
          ((eq (car it) :repeat)
           (let ((spec (cadr it)))
             (mg-collect (cddr it) (append dims (list (list (car spec) (getf (cddr spec) :max)))) root)))
          ((eq (car it) :let)
           (if (and root (getf (cdddr it) :keep))
               (mg-keep (cadr it) "int64_t" dims nil)
               (mg-note-local (cadr it) 0))))))

;;; ---- expressions

(defvar *mg-params* nil)
(defvar *mg-repvars* nil)

(defun mg-index (k)
  "the C subscripts of kept array K at the loops around the reference"
  (format nil "~{[i_~a]~}"
          (mapcar (lambda (d)
                    (unless (member (first d) *mg-repvars*)
                      (error "isagen (mfmt.lisp): ~A is read outside the loop of ~A" (first k) (first d)))
                    (mg-c (first d)))
                  (fourth k))))

(defun mg-ref (sym)
  (let ((k (assoc sym *mg-kept*)))
    (cond ((member sym *mg-params*) (format nil "p_~a" (mg-c sym)))
          ((member sym *mg-repvars*) (format nil "(int64_t)i_~a" (mg-c sym)))
          ((and k (eq (second k) :array)) (format nil "(int64_t)o->~a~a" (mg-c sym) (mg-index k)))
          (k (format nil "(int64_t)o->~a" (mg-c sym)))
          ((assoc sym *mg-locals*) (format nil "v_~a" (mg-c sym)))
          (t (error "isagen (mfmt.lisp): ~A is read before it is defined" sym)))))

(defun mg-join (strings sep)
  (let ((out ""))
    (dolist (s strings out)
      (setq out (if (string= out "") s (concatenate 'string out sep s))))))

(defun mg-table-index (name idx)
  (let* ((dims (getf (media-table name) :dims)) (terms nil) (stride 1))
    (do ((d (reverse dims) (cdr d)) (i (reverse idx) (cdr i)))
        ((null d))
      (push (format nil "(~a) * ~d" (mg-expr (car i)) stride) terms)
      (setq stride (* stride (car d))))
    (format nil "mfmt_tab(mfmt_tab_~a, ~d, ~a)" (mg-c name) stride (mg-join terms " + "))))

;; S without one pair of parentheses around the whole of it: a condition's own, the if's are enough
(defun mg-cond (s)
  (let ((n (length s)) (depth 0) (outer t))
    (when (or (< n 2) (char/= (char s 0) #\() (char/= (char s (- n 1)) #\)))
      (return-from mg-cond s))
    (dotimes (i (- n 1))
      (let ((c (char s i)))
        (cond ((char= c #\() (setf depth (+ depth 1)))
              ((char= c #\)) (setf depth (- depth 1))))
        (when (and (= depth 0) (> i 0))
          (setf outer nil))
        (when (and (= depth 0) (= i 0))
          (setf outer nil))))
    (if outer (subseq s 1 (- n 1)) s)))

(defun mg-expr (e)
  (cond ((integerp e) (format nil "INT64_C(~d)" e))
        ((symbolp e) (mg-ref e))
        (t (let* ((op (car e)) (args (if (eq op :table) nil (mapcar #'mg-expr (cdr e)))))
             (case op
               (+ (format nil "(~a)" (mg-join args " + ")))
               (- (if (cdr args) (format nil "(~a)" (mg-join args " - ")) (format nil "(-~a)" (car args))))
               (* (format nil "(~a)" (mg-join args " * ")))
               (floor (format nil "mfmt_div(b, ~a, ~a)" (first args) (second args)))
               (mod (format nil "mfmt_mod(b, ~a, ~a)" (first args) (second args)))
               (logand (format nil "(~a)" (mg-join args " & ")))
               (logior (format nil "(~a)" (mg-join args " | ")))
               (ash (format nil "mfmt_ash(~a, ~a)" (first args) (second args)))
               (= (format nil "(~a == ~a)" (first args) (second args)))
               (/= (format nil "(~a != ~a)" (first args) (second args)))
               (< (format nil "(~a < ~a)" (first args) (second args)))
               (<= (format nil "(~a <= ~a)" (first args) (second args)))
               (> (format nil "(~a > ~a)" (first args) (second args)))
               (>= (format nil "(~a >= ~a)" (first args) (second args)))
               (and (format nil "(~a)" (mg-join args " && ")))
               (or (format nil "(~a)" (mg-join args " || ")))
               (not (format nil "(!~a)" (car args)))
               (if (format nil "(~a ? ~a : ~a)" (first args) (second args) (third args)))
               (member (format nil "(~a)" (mg-join (mapcar (lambda (v) (format nil "~a == ~a" (car args) v)) (cdr args))
                                                   " || ")))
               (:table (mg-table-index (cadr e) (cddr e)))
               (:ceil-log2 (format nil "mfmt_ceil_log2(~a)" (car args)))
               (:bit-pos "(int64_t)b->pos")
               (:bits-left "((int64_t)b->bits - (int64_t)b->pos)")
               (:more-rbsp-data "(int64_t)mfmt_more_rbsp(b)")
               (t (error "isagen (mfmt.lisp): no expression ~A" op)))))))

;;; ---- statements

(defun mg-line (indent fmt &rest args)
  (dotimes (i indent) (format t "	"))
  (apply #'format t fmt args)
  (format t "~%"))

(defun mg-store (name)
  (let ((k (assoc name *mg-kept*)))
    (cond ((and k (eq (second k) :array)) (format nil "o->~a~a" (mg-c name) (mg-index k)))
          (k (format nil "o->~a" (mg-c name)))
          (t (format nil "v_~a" (mg-c name))))))

(defun mg-read (type)
  (ecase (car type)
    (u (format nil "mfmt_u(b, ~a)" (mg-expr (cadr type))))
    (ul (format nil "mfmt_ul(b, ~a)" (mg-expr (cadr type))))
    (ue "mfmt_ue(b)")
    (se "mfmt_se(b)")
    (leb128 "mfmt_leb128(b)")
    (uvlc "mfmt_uvlc(b)")
    (ns (format nil "mfmt_ns(b, ~a)" (mg-expr (cadr type))))
    (su (format nil "mfmt_su(b, ~a)" (mg-expr (cadr type))))))

(defun mg-items (items indent)
  (dolist (it items)
    (cond ((mg-field-p it)
           (let ((conds nil))
             (when (mg-prop it :equal) (push (format nil "t != ~d" (mg-prop it :equal)) conds))
             (when (mg-prop it :min) (push (format nil "t < ~d" (mg-prop it :min)) conds))
             (when (mg-prop it :max) (push (format nil "t > ~d" (mg-prop it :max)) conds))
             (mg-line indent "{")
             (mg-line (+ indent 1) "int64_t t = ~a; /* ~a */" (mg-read (cadr it)) (string-downcase (symbol-name (car it))))
             (when conds (mg-line (+ indent 1) "if (~a)" (mg-join (reverse conds) " || ")))
             (when conds (mg-line (+ indent 2) "return mfmt_refuse(b, \"~a\");" (string-downcase (symbol-name (car it)))))
             (mg-line (+ indent 1) "~a = t;" (mg-store (car it)))
             (mg-line indent "}")))
          ((eq (car it) :when)
           (mg-line indent "if (~a) {" (mg-cond (mg-expr (cadr it))))
           (mg-items (cddr it) (+ indent 1))
           (mg-line indent "}"))
          ((eq (car it) :while)
           (multiple-value-bind (props body) (mg-while-props it)
             (let ((index (getf props :index)))
               (if (null index)
                   (progn (mg-line indent "while (!b->err && ~a) {" (mg-expr (cadr it)))
                          (mg-items body (+ indent 1))
                          (mg-line indent "}"))
                   (let ((v (mg-c index)))
                     ;; an indexed loop: its items kept by the iteration, at most :max of them, the count kept
                     (mg-line indent "{")
                     (mg-line (+ indent 1) "int64_t i_~a = 0;" v)
                     (mg-line (+ indent 1) "while (!b->err && ~a) {" (mg-expr (cadr it)))
                     (mg-line (+ indent 2) "if (i_~a >= ~d)" v (getf props :max))
                     (mg-line (+ indent 3) "return mfmt_refuse(b, \"~a: count\");" v)
                     (let ((*mg-repvars* (cons index *mg-repvars*)))
                       (mg-items body (+ indent 2)))
                     (mg-line (+ indent 2) "i_~a++;" v)
                     (mg-line (+ indent 1) "}")
                     (when (getf props :count)
                       (mg-line (+ indent 1) "~a = i_~a;" (mg-store (getf props :count)) v))
                     (mg-line indent "}"))))))
          ((eq (car it) :repeat)
           (let* ((spec (cadr it)) (v (mg-c (car spec))) (max (getf (cddr spec) :max)))
             (mg-line indent "{")
             (mg-line (+ indent 1) "int64_t n_~a = ~a;" v (mg-expr (cadr spec)))
             (mg-line (+ indent 1) "if (n_~a < 0~a)" v (if max (format nil " || n_~a > ~d" v max) ""))
             (mg-line (+ indent 2) "return mfmt_refuse(b, \"~a: count\");" v)
             (mg-line (+ indent 1) "for (int64_t i_~a = 0; i_~a < n_~a && !b->err; i_~a++) {" v v v v)
             (let ((*mg-repvars* (cons (car spec) *mg-repvars*)))
               (mg-items (cddr it) (+ indent 2)))
             (mg-line (+ indent 1) "}")
             (mg-line indent "}")))
          ((member (car it) '(:let :set))
           (mg-line indent "~a = ~a;" (mg-store (cadr it)) (mg-expr (caddr it))))
          ((eq (car it) :sub)
           (mg-line indent "if (mfmt_~a(b~a) < 0)" (mg-c (cadr it))
                    (mg-join (mapcar (lambda (a) (concatenate 'string ", " (mg-expr a))) (cddr it)) ""))
           (mg-line (+ indent 1) "return -1;"))
          ((eq (car it) :align)
           (mg-line indent "b->pos = (b->pos + 7) & ~~7u;"))
          ((eq (car it) :check)
           (mg-line indent "if (!~a)" (mg-expr (cadr it)))
           (mg-line (+ indent 1) "return mfmt_refuse(b, \"check\");"))
          (t (error "isagen (mfmt.lisp): no item ~A" it)))))

(defun mg-syntax (s)
  (let* ((name (first s)) (props (second s)) (items (mg-expand (cddr s))) (root (getf props :root))
         (*mg-kept* nil) (*mg-locals* nil) (*mg-params* (getf props :params)) (*mg-repvars* nil)
         (c (mg-c name)))
    (mg-collect items nil root)
    (format t "~%/* ~a: ~a */~%" c (getf props :spec))
    (when root
      (format t "struct mfmt_~a {~%" c)
      (dolist (k *mg-kept*)
        (if (eq (second k) :array)
            (format t "	~a ~a~{[~d]~};~%" (third k) (mg-c (first k)) (mapcar #'second (fourth k)))
            (format t "	~a ~a;~%" (third k) (mg-c (first k)))))
      (format t "};~%"))
    (format t "static MFMT_FN int mfmt_~a(struct mfmt_bits *b~a~a)~%{~%" c
            (mg-join (mapcar (lambda (v) (concatenate 'string ", int64_t p_" (mg-c v))) *mg-params*) "")
            (if root (concatenate 'string ", struct mfmt_" c " *o") ""))
    (dolist (l *mg-locals*)
      (format t "	int64_t v_~a = ~d;~%" (mg-c (car l)) (cdr l)))
    (when root
      (format t "	memset(o, 0, sizeof *o);~%")
      (dolist (k *mg-kept*)
        (when (sixth k) (format t "	o->~a = ~d;~%" (mg-c (first k)) (sixth k)))))
    (dolist (l *mg-locals*) (format t "	(void)v_~a;~%" (mg-c (car l))))
    (mg-items items 1)
    (format t "	return b->err ? -1 : 0;~%}~%")
    (when root
      (format t "#ifdef MFMT_PRINT~%static MFMT_FN void mfmt_~a_print(FILE *f, const struct mfmt_~a *o)~%{~%" c c)
      (dolist (k *mg-kept*)
        (unless (eq (second k) :array)
          (format t "	fprintf(f, \" ~a=%lld\", (long long)o->~a);~%" (mg-c (first k)) (mg-c (first k)))))
      (format t "	fprintf(f, \"\\n\");~%}~%#endif~%"))))

(defun mg-table (tab)
  (let ((name (car tab)) (vals (getf (cdr tab) :values)))
    (format t "~%/* ~a */~%static MFMT_FN const int64_t mfmt_tab_~a[~d] = {" (getf (cdr tab) :spec) (mg-c name) (length vals))
    (let ((i 0))
      (dolist (v vals)
        (when (= (mod i 16) 0) (format t "~%	"))
        (format t "~d," v)
        (setq i (+ i 1))))
    (format t "~%};~%")))

(defun mg-framing (fr)
  (let* ((name (car fr)) (p (cdr fr)) (c (mg-c name)))
    (format t "~%/* ~a: ~a */~%" c (getf p :spec))
    (ecase (getf p :kind)
      (:start-code
       ;; the next NAL unit from *AT: after a start code prefix, to the next one or the end, its trailing zero
       ;; bytes (B.2: the next prefix's zero_byte, trailing_zero_8bits) not counted
       (format t "static MFMT_FN int mfmt_~a_next(const uint8_t *p, uint32_t n, uint32_t *at, uint32_t *unit, uint32_t *len)~%{~%" c)
       (format t "	uint32_t i = *at, s, e;~%")
       (format t "	while (i + 3 <= n && !(p[i] == 0 && p[i + 1] == 0 && p[i + 2] == ~d))~%		i++;~%" (logand (getf p :prefix) 255))
       (format t "	if (i + 3 > n)~%		return 0;~%	s = i + ~d;~%	e = s;~%" (getf p :prefix-bytes))
       (format t "	while (e + 3 <= n && !(p[e] == 0 && p[e + 1] == 0 && p[e + 2] == ~d))~%		e++;~%" (logand (getf p :prefix) 255))
       (format t "	if (e + 3 > n)~%		e = n;~%	*at = e;~%")
       (format t "	while (e > s && p[e - 1] == 0)~%		e--;~%	*unit = s;~%	*len = e - s;~%	return 1;~%}~%"))
      (:markers
       ;; the next marker from *AT -> its code (*SEG, *LEN the segment after it, its length field first), or -1
       (format t "static MFMT_FN int mfmt_~a_next(const uint8_t *p, uint32_t n, uint32_t *at, uint32_t *seg, uint32_t *len)~%{~%" c)
       (format t "	uint32_t i = *at;~%	int code;~%")
       (format t "	while (i < n && p[i] != 0x~2,'0X)~%		i++;~%" (getf p :prefix))
       (format t "	while (i < n && p[i] == 0x~2,'0X)~%		i++;~%	if (i >= n)~%		return -1;~%	code = p[i++];~%" (getf p :prefix))
       (format t "	switch (code) {~%")
       (dolist (s (getf p :standalone)) (format t "	case 0x~2,'0X:~%" s))
       (format t "		*seg = i;~%		*len = 0;~%		*at = i;~%		return code;~%	default:~%")
       (format t "		if (i + ~d > n)~%			return -1;~%		*seg = i;~%		*len = (uint32_t)p[i] << 8 | p[i + 1];~%" (getf p :length-bytes))
       (format t "		if (*len < 2 || i + *len > n)~%			return -1;~%		*at = i + *len;~%		return code;~%	}~%}~%")
       ;; a marker's name, and what it is where :names says it -> a string, or NULL (a code :names lacks)
       (when (getf p :names)
         (format t "static MFMT_FN const char *mfmt_~a_name(int code)~%{~%	switch (code) {~%" c)
         (dolist (m (getf p :names))
           (format t "	case 0x~2,'0X:~%		return \"~a~@[ (~a)~]\";~%" (first m) (second m) (third m)))
         (format t "	default:~%		return NULL;~%	}~%}~%"))
       ;; with :stuffing, where the entropy-coded data from AT ends: the first prefix byte (fill bytes after it)
       ;; whose code is neither the stuffing nor one of :in-scan -> its offset, or N
       (when (getf p :stuffing)
         (format t "static MFMT_FN uint32_t mfmt_~a_scan_end(const uint8_t *p, uint32_t n, uint32_t at)~%{~%" c)
         (format t "	uint32_t i = at, j;~%	while (i < n) {~%		if (p[i] != 0x~2,'0X) {~%			i++;~%			continue;~%		}~%" (getf p :prefix))
         (format t "		for (j = i + 1; j < n && p[j] == 0x~2,'0X; j++)~%			;~%		if (j >= n)~%			return n;~%" (getf p :prefix))
         (format t "		switch (p[j]) {~%		case 0x~2,'0X:~%" (getf p :stuffing))
         (dolist (s (getf p :in-scan)) (format t "		case 0x~2,'0X:~%" s))
         (format t "			i = j + 1;~%			break;~%		default:~%			return i;~%		}~%	}~%	return n;~%}~%")))
       (:sync
        ;; the next frame from *AT: a sync word at a byte, its header parsed (the unit's syntax), its length taken
        (let ((u (mg-c (getf p :unit))) (bits (getf p :sync-bits)))
          (format t "static MFMT_FN int64_t mfmt_~a_next(const uint8_t *p, uint32_t n, uint32_t *at, struct mfmt_~a *o)~%{~%" c u)
          (format t "	uint32_t i;~%	for (i = *at; i + 4 <= n; i++) {~%")
          (format t "		struct mfmt_bits b = {p + i, (n - i) * 8u, 0, 0, 0, NULL};~%")
          (format t "		if ((((uint32_t)p[i] << 8 | p[i + 1]) >> ~d) != 0x~X)~%			continue;~%" (- 16 bits) (getf p :sync))
          (format t "		if (mfmt_~a(&b, o) < 0 || o->~a == 0 || i + o->~a > n)~%			continue;~%" u (mg-c (getf p :length)) (mg-c (getf p :length)))
          (format t "		*at = i + (uint32_t)o->~a;~%		return i;~%	}~%	return -1;~%}~%" (mg-c (getf p :length)))))
       (:obu
        ;; [AV1] 5.2, 5.3.1: the next OBU from *AT -> 1 on valid OBU, 0 on EOF, -1 on truncated/malformed OBU
        (format t "static MFMT_FN int mfmt_~a_next(const uint8_t *p, uint32_t n, uint32_t *at, uint32_t *unit, uint32_t *len, uint32_t *obu_type)~%{~%" c)
        (format t "	uint32_t i = *at, ext, has_size, sz = 0;~%")
        (format t "	uint8_t hdr;~%")
        (format t "	if (i >= n)~%		return 0;~%")
        (format t "	hdr = p[i++];~%")
        (format t "	if (hdr & 0x80u)~%		return -1;~%")
        (format t "	*obu_type = (hdr >> 3) & 0x0Fu;~%")
        (format t "	ext = (hdr >> 2) & 1u;~%")
        (format t "	has_size = (hdr >> 1) & 1u;~%")
        (format t "	if (ext) {~%		if (i >= n)~%			return -1;~%		i++;~%	}~%")
        (format t "	if (has_size) {~%")
        (format t "		uint64_t v = 0;~%		uint32_t k;~%		int done = 0;~%")
        (format t "		for (k = 0; k < 8u; k++) {~%")
        (format t "			uint8_t b;~%			if (i >= n)~%				return -1;~%")
        (format t "			b = p[i++];~%			v |= (uint64_t)(b & 0x7Fu) << (k * 7u);~%")
        (format t "			if (!(b & 0x80u)) {~%				done = 1;~%				break;~%			}~%")
        (format t "		}~%")
        (format t "		if (!done || v > (uint64_t)(n - i))~%			return -1;~%")
        (format t "		sz = (uint32_t)v;~%")
        (format t "	} else {~%		sz = n - i;~%	}~%")
        (format t "	*unit = i;~%	*len = sz;~%	*at = i + sz;~%	return 1;~%}~%")))))

(defun mg-unescape (s)
  ;; a syntax's escaped payload (:payload (:escaped :zeros Z :byte B)): B after Z zero bytes dropped
  (let ((pl (getf (second s) :payload)))
    (when (and pl (eq (car pl) :escaped))
      (format t "~%/* ~a's payload, unescaped (~a) */~%" (mg-c (first s)) (getf (second s) :spec))
      (format t "static MFMT_FN uint32_t mfmt_~a_unescape(const uint8_t *in, uint32_t n, uint8_t *out)~%{~%" (mg-c (first s)))
      (format t "	uint32_t i, o = 0, zeros = 0;~%	for (i = 0; i < n; i++) {~%")
      (format t "		if (zeros >= ~d && in[i] == ~d) {~%			zeros = 0;~%			continue;~%		}~%" (getf (cdr pl) :zeros) (getf (cdr pl) :byte))
      (format t "		zeros = in[i] == 0 ? zeros + 1 : 0;~%		out[o++] = in[i];~%	}~%	return o;~%}~%"))))

(format t "/* mfmt.h - parsers derived from src/lib/mediafmt by tools/isagen/mfmt.lisp. Made at build time; do not edit. */~%")
(format t "#ifndef MFMT_H~%#define MFMT_H~%#include <stdint.h>~%#include <string.h>~%#ifdef MFMT_PRINT~%#include <stdio.h>~%#endif~%#if defined(__GNUC__) || defined(__clang__)~%#define MFMT_FN __attribute__((unused))~%#else~%#define MFMT_FN~%#endif~%")
(format t "
/* a bit reader over BITS bits at P, most significant bit of each byte first; ERR set when a read runs past
 * them (the read gives 0), WHY what refused the stream */
struct mfmt_bits {
	const uint8_t *p;
	uint32_t bits, pos;
	int err;
	uint32_t rbsp_end; /* the RBSP's last 1 bit (its stop bit), found once: 0 not yet */
	const char *why;
};

static inline int mfmt_refuse(struct mfmt_bits *b, const char *why)
{
	b->err = 1;
	b->why = why;
	return -1;
}

static inline int64_t mfmt_u(struct mfmt_bits *b, int64_t n)
{
	uint64_t v = 0;
	uint32_t i, first, last;
	if (n < 0 || n > 32 || (int64_t)b->pos + n > (int64_t)b->bits) {
		b->err = 1;
		return 0;
	}
	if (n == 0)
		return 0;
	/* the bytes the N bits are in, at most 5, then shifted and masked */
	first = b->pos >> 3;
	last = (b->pos + (uint32_t)n - 1) >> 3;
	for (i = first; i <= last; i++)
		v = v << 8 | b->p[i];
	v >>= 7 - ((b->pos + (uint32_t)n - 1) & 7);
	b->pos += (uint32_t)n;
	return (int64_t)(v & ((UINT64_C(1) << n) - 1));
}

static inline int64_t mfmt_ul(struct mfmt_bits *b, int64_t n)
{
	uint64_t v = 0;
	int64_t k;
	if ((b->pos & 7) || (n & 7) || n > 32 || (int64_t)b->pos + n > (int64_t)b->bits) {
		b->err = 1;
		return 0;
	}
	for (k = 0; k < n; k += 8, b->pos += 8)
		v |= (uint64_t)b->p[b->pos >> 3] << k;
	return (int64_t)v;
}

/* [H264] 9.1: leading zero bits, a 1, as many bits */
static inline int64_t mfmt_ue(struct mfmt_bits *b)
{
	int64_t z = 0;
	while (!b->err && mfmt_u(b, 1) == 0)
		if (++z > 31) {
			b->err = 1;
			return 0;
		}
	return ((INT64_C(1) << z) - 1) + mfmt_u(b, z);
}

static inline int64_t mfmt_se(struct mfmt_bits *b)
{
	int64_t k = mfmt_ue(b);
	return (k & 1) ? (k + 1) / 2 : -(k / 2);
}

/* [AV1] 4.10.5: unsigned LEB128, at most 8 bytes, value <= UINT32_MAX */
static inline int64_t mfmt_leb128(struct mfmt_bits *b)
{
	uint64_t val = 0;
	int i;
	for (i = 0; i < 8; i++) {
		int64_t byte = mfmt_u(b, 8);
		if (b->err)
			return 0;
		val |= (uint64_t)(byte & 0x7f) << (i * 7);
		if (!(byte & 0x80)) {
			if (val > UINT32_MAX) {
				b->err = 1;
				return 0;
			}
			return (int64_t)val;
		}
	}
	b->err = 1;
	return 0;
}

/* [AV1] 4.10.3: unsigned variable-length code */
static inline int64_t mfmt_uvlc(struct mfmt_bits *b)
{
	int64_t z = 0;
	while (!b->err && mfmt_u(b, 1) == 0) {
		if (++z > 32) {
			b->err = 1;
			return 0;
		}
	}
	if (b->err)
		return 0;
	if (z >= 32)
		return (int64_t)UINT32_MAX;
	return mfmt_u(b, z) + ((INT64_C(1) << z) - 1);
}

/* [AV1] 4.10.7: non-symmetric unsigned integer in [0, n - 1] */
static inline int64_t mfmt_ns(struct mfmt_bits *b, int64_t n)
{
	int64_t w = 0, m, v, extra, x;
	if (n <= 0 || n > (INT64_C(1) << 31)) {
		b->err = 1;
		return 0;
	}
	if (n == 1)
		return 0;
	x = n;
	while (x > 0) {
		x >>= 1;
		w++;
	}
	m = (INT64_C(1) << w) - n;
	v = mfmt_u(b, w - 1);
	if (v < m)
		return v;
	extra = mfmt_u(b, 1);
	return (v << 1) - m + extra;
}

/* [AV1] 4.10.6: signed n-bit two's-complement integer */
static inline int64_t mfmt_su(struct mfmt_bits *b, int64_t n)
{
	int64_t v, sign_mask;
	if (n <= 0 || n > 32) {
		b->err = 1;
		return 0;
	}
	v = mfmt_u(b, n);
	sign_mask = INT64_C(1) << (n - 1);
	if (v & sign_mask)
		v -= INT64_C(2) * sign_mask;
	return v;
}

/* [H264] 7.2 more_rbsp_data(): bits before the RBSP's stop bit (its last 1) */
static inline int mfmt_more_rbsp(struct mfmt_bits *b)
{
	if (!b->rbsp_end) {
		uint32_t i = b->bits;
		while (i > 0 && !(b->p[(i - 1) >> 3] >> (7 - ((i - 1) & 7)) & 1))
			i--;
		b->rbsp_end = i; /* one past the stop bit */
	}
	return b->rbsp_end > 0 && b->pos + 1 < b->rbsp_end;
}

static inline int64_t mfmt_div(struct mfmt_bits *b, int64_t x, int64_t y)
{
	if (y == 0) {
		b->err = 1;
		return 0;
	}
	return x / y - ((x % y != 0) && ((x < 0) != (y < 0)));
}

static inline int64_t mfmt_mod(struct mfmt_bits *b, int64_t x, int64_t y)
{
	return x - mfmt_div(b, x, y) * y;
}

static inline int64_t mfmt_ash(int64_t x, int64_t n)
{
	return n >= 0 ? (int64_t)((uint64_t)x << n) : x >> -n;
}

static inline int64_t mfmt_ceil_log2(int64_t x)
{
	int64_t n = 0;
	while ((INT64_C(1) << n) < x)
		n++;
	return n;
}

static inline int64_t mfmt_tab(const int64_t *t, int64_t size, int64_t i)
{
	return i >= 0 && i < size ? t[i] : 0;
}
")
(dolist (tab *media-tables*) (mg-table tab))
(dolist (s *media-syntaxes*) (mg-syntax s) (mg-unescape s))
(dolist (fr *media-framings*) (mg-framing fr))
(format t "~%#endif~%")
