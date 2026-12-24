;;;; lex.lisp - the Rust lexer, edition 2024: UTF-8 bytes to token arrays [RUSTREF]
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; `<`, `>`, `&` and `|` are always tokens of one character, each with a mark that says that the next
;;;; token starts where it ends. The grammar joins them (`>>`, `<=`, `&&`, `|=`), so that `>>` closes two
;;;; generic lists with no token to split. A number after a `.` is digits only, so that `t.0.1` is two
;;;; tuple indices. The lexer stops at the first thing that it refuses (RS-WHY).

(in-package :xcc.rust)

;;; ---- the token kinds ----------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (constant text): the punctuation that is one token
  (defparameter *punct*
    '((dotdotdot "...") (dotdoteq "..=") (dotdot "..") (pathsep "::") (arrow "->") (fatarrow "=>")
      (eqeq "==") (ne "!=") (pluseq "+=") (minuseq "-=") (stareq "*=") (slasheq "/=") (pcteq "%=")
      (careteq "^=")
      (plus "+") (minus "-") (star "*") (slash "/") (pct "%") (caret "^") (bang "!") (amp "&") (pipe "|")
      (eq "=") (gt ">") (lt "<") (at "@") (dot ".") (comma ",") (semi ";") (colon ":") (pound "#")
      (dollar "$") (ques "?") (tilde "~") (lbrace "{") (rbrace "}") (lbrack "[") (rbrack "]")
      (lparen "(") (rparen ")")))
  ;; the strict keywords [RUSTREF keywords]
  (defparameter *keywords*
    '("as" "async" "await" "break" "const" "continue" "crate" "dyn" "else" "enum" "extern" "false" "fn" "for"
      "if" "impl" "in" "let" "loop" "match" "mod" "move" "mut" "pub" "ref" "return" "self" "Self" "static"
      "struct" "super" "trait" "true" "type" "unsafe" "use" "where" "while"))
  (defparameter *reserved*
    '("abstract" "become" "box" "do" "final" "gen" "macro" "override" "priv" "try" "typeof" "unsized"
      "virtual" "yield"))
  ;; the names that are keywords only at some places: an IDENT with this mark
  (defparameter *weak* '("union" "raw" "safe" "macro_rules" "auto" "default"))
  (defparameter *classes* '(eof ident lifetime int float char str byte bytestr cstr odoc idoc reserved under))
  (defun kname (x) (intern (format nil "+K-~A+" (string-upcase (string x))) :xcc.rust)))

(macrolet ((kinds ()
             (let ((i -1))
               `(progn
                  ,@(loop for c in *classes* collect `(defconstant ,(kname c) ,(incf i)))
                  ,@(loop for p in *punct* collect `(defconstant ,(kname (first p)) ,(incf i)))
                  ,@(loop for w in *keywords*
                          collect `(defconstant ,(kname (if (string= w "Self") "selfty" w)) ,(incf i)))))))
  (kinds))

;; TK-FLAGS: bit 0 joint, bits 1-3 the suffix, bits 4-7 the weak keyword (1 + its place in *WEAK*)
(defconstant +suf-none+ 0)
(defconstant +suf-int+ 1)
(defconstant +suf-float+ 2)
(defconstant +suf-other+ 3)
(defconstant +suf-unstable+ 4 "f16, f128")
(defconstant +weak-union+ 1)
(defconstant +weak-raw+ 2)
(defconstant +weak-safe+ 3)
(defconstant +weak-macro-rules+ 4)
(defconstant +weak-auto+ 5)
(defconstant +weak-default+ 6)

;;; ---- why the parser refuses ---------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *whys*
    '((source-full "the source is too long") (tokens-full "too many tokens") (tree-full "the tree is full")
      (too-deep "the source nests too deeply")
      (utf8 "the source is not UTF-8")
      (non-ascii "a non-ASCII character outside comments and literals: non-ASCII identifiers are not supported")
      (bad-char "a character that starts no token")
      (comment "a block comment has no end") (doc-cr "a bare CR in a doc comment")
      (literal-end "a literal has no end") (literal-cr "a bare CR in a literal")
      (char-literal "a character literal does not hold one character")
      (escape "a bad escape in a literal") (non-ascii-byte "a non-ASCII character in a byte literal")
      (nul-cstr "a NUL in a C string") (hashes "a raw string has more than 255 #")
      (digit "a digit that the base of the number does not have") (no-digits "a number with no digits")
      (exponent "an exponent with no digits") (float-base "a float with a base prefix is reserved")
      (reserved-prefix "a reserved literal or identifier prefix")
      (reserved-guard "a reserved token: ## or a guarded string")
      (raw-ident "crate, self, super, Self and _ cannot be raw identifiers")
      (delims "the delimiters do not match") (suffix "a literal suffix that this place does not allow")
      (no-body "a function without a body") (no-value "a constant or static without a value")
      (no-alias "a type alias without a type") (extern-body "an item of an extern block with a body or a value")
      (extern-safe "an extern block must be `unsafe extern` in edition 2024")
      (variadic "a variadic parameter outside an extern block or a function pointer type")
      (self-param "a `self` parameter that is not the first, or `&self` with a type")
      (vis "a visibility where none is allowed")
      (let-chain "a `let` with ||, a range or an assignment")
      (let-else "`let ... else` after an initializer that ends in } or is a lazy boolean")
      (neg-impl "a negative impl is unstable") (auto-trait "an auto trait is unstable")
      (default-impl "specialization (`default`) is unstable")
      (tilde-const "`~const` bounds are unstable") (dotdotdot "`...` range patterns are not edition 2024")
      (ref-range "a range pattern after & needs parentheses")
      (binding "@ follows only a name") (rest-last "`..` must be the last field")
      (field-mode "`ref` or `mut` on a field with a pattern")
      (assoc "an associated binding needs a plain name before = or :")
      (const-trait "`const` traits and impls are unstable")
      (const-bound "`const` and `[const]` bounds are unstable")
      (restriction "`impl(...)` restrictions are unstable") (trait-alias "trait aliases are unstable")
      (const-closure "`const` closures are unstable") (super-let "`super let` is unstable")
      (extern-type "extern types are unstable")
      (rest-attr "an attribute on `..`") (where-generics "`where <` is reserved")
      (keyword-lifetime "a lifetime cannot be a keyword") (float-type "the f16 and f128 types are unstable")
      (field-generics "a field takes no generic arguments")
      (macro-generics "generic arguments in the path of a macro")
      (frag "a macro matcher's $name needs a known fragment specifier"))))

(macrolet ((whys ()
             (let ((i 0))
               `(progn
                  (defconstant +why-none+ 0)
                  ,@(loop for (name) in *whys*
                          collect `(defconstant ,(intern (format nil "+WHY-~A+" (string-upcase (string name))))
                                     ,(incf i)))
                  (defun why-write (why)
                    "the text of the refusal WHY"
                    (declare (type (unsigned-byte 32) why))
                    (case why
                      ,@(loop for (nil text) in *whys* for k from 1
                              collect `((,k) (host-write-string ,text)))
                      (t (host-write-string "no refusal"))))))))
  (whys))

;;; ---- the source and the tokens ------------------------------------------------------------------

(defconstant +src-cap+ (let ((s (build-setting "xcc-rust-src"))) (if s (parse-integer s) 1048576)))
(defconstant +tk-cap+ (let ((s (build-setting "xcc-rust-tokens"))) (if s (parse-integer s) 262144)))

(declaim (type (simple-array (unsigned-byte 8) (#.+src-cap+)) *src*)
         (type (simple-array (unsigned-byte 32) (#.+tk-cap+)) *tk-kind* *tk-start* *tk-len* *tk-flags*)
         (type (unsigned-byte 32) *nsrc* *ntk* *at* *why* *why-pos*))
(defvar *src* (make-array +src-cap+ :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *nsrc* 0)
(defvar *tk-kind* (make-array +tk-cap+ :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *tk-start* (make-array +tk-cap+ :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *tk-len* (make-array +tk-cap+ :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *tk-flags* (make-array +tk-cap+ :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *ntk* 0)
;; where the source starts, and the first token it may use: after core's (check.lisp)
(declaim (type (unsigned-byte 32) *lex-at* *ntk-base*))
(defvar *lex-at* 0)
(defvar *ntk-base* 0)
(defvar *at* 0 "the lexer's byte")
(defvar *why* 0 "0, or why the source is refused (the first reason)")
(defvar *why-pos* 0 "the byte of the source where")

(defun refuse-at (why pos)
  (declare (type (unsigned-byte 32) why pos))
  (when (= *why* 0) (setq *why* why *why-pos* pos)))

(defun ch (k)
  "the byte K after the lexer's, 256 past the end"
  (declare (type (unsigned-byte 32) k))
  (let ((i (+ *at* k)))
    (declare (type (unsigned-byte 32) i))
    (if (< i *nsrc*) (aref *src* i) 256)))

(defun skip (n) (declare (type (unsigned-byte 32) n)) (setq *at* (+ *at* n)))

(defun digit-p (c) (declare (type (unsigned-byte 32) c)) (and (>= c 48) (<= c 57)))
(defun hex-value (c)
  (declare (type (unsigned-byte 32) c))
  (cond ((digit-p c) (- c 48))
        ((and (>= c 65) (<= c 70)) (- c 55))
        ((and (>= c 97) (<= c 102)) (- c 87))
        (t 255)))
(defun id-start-p (c)
  (declare (type (unsigned-byte 32) c))
  (or (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122)) (= c 95)))
(defun id-char-p (c) (declare (type (unsigned-byte 32) c)) (or (id-start-p c) (digit-p c)))

(defun utf8-length ()
  "the bytes of the character at the lexer's byte, 0 when they are not UTF-8"
  (let ((c (ch 0)))
    (declare (type (unsigned-byte 32) c))
    (if (< c 128)
        1
        (let ((n (cond ((and (>= c #xC2) (<= c #xDF)) 2)
                       ((and (>= c #xE0) (<= c #xEF)) 3)
                       ((and (>= c #xF0) (<= c #xF4)) 4)
                       (t 0)))
              (lo (cond ((= c #xE0) #xA0) ((= c #xF0) #x90) (t #x80)))
              (hi (cond ((= c #xED) #x9F) ((= c #xF4) #x8F) (t #xBF))))
          (declare (type (unsigned-byte 32) n lo hi))
          (if (= n 0)
              0
              (let ((ok 1))
                (declare (type (unsigned-byte 32) ok))
                (when (or (< (ch 1) lo) (> (ch 1) hi)) (setq ok 0))
                (dotimes (i (- n 2))
                  (let ((d (ch (+ i 2))))
                    (declare (type (unsigned-byte 32) d))
                    (when (or (< d #x80) (> d #xBF)) (setq ok 0))))
                (if (= ok 1) n 0)))))))

;;; ---- words --------------------------------------------------------------------------------------

(defmacro word-is (s n text)
  "are the N bytes of the source at S the TEXT"
  `(and (= ,n ,(length text))
        ,@(loop for c across text for i from 0
                collect `(= (aref *src* (+ ,s ,i)) ,(char-code c)))))

(defmacro word-table (s n)
  "the kind of the word of N bytes at S: its keyword's, +K-RESERVED+, or +K-IDENT+"
  `(cond ,@(loop for w in *keywords*
                 collect `((word-is ,s ,n ,w) ,(kname (if (string= w "Self") "selfty" w))))
         ,@(loop for w in *reserved* collect `((word-is ,s ,n ,w) +k-reserved+))
         (t +k-ident+)))

(defmacro weak-table (s n)
  `(cond ,@(loop for w in *weak* for i from 1 collect `((word-is ,s ,n ,w) ,i))
         (t 0)))

(defun word-kind (s n)
  (declare (type (unsigned-byte 32) s n))
  (if (and (= n 1) (= (aref *src* s) 95)) +k-under+ (word-table s n)))

(defun word-weak (s n)
  (declare (type (unsigned-byte 32) s n))
  (weak-table s n))

(defun take-word ()
  "past the identifier characters at the lexer's byte"
  (loop while (id-char-p (ch 0)) do (skip 1))
  (when (and (>= (ch 0) 128) (< (ch 0) 256)) (refuse-at +why-non-ascii+ *at*)))

(defun suffix-class (s n)
  (declare (type (unsigned-byte 32) s n))
  (cond ((= n 0) +suf-none+)
        ((or (word-is s n "i8") (word-is s n "i16") (word-is s n "i32") (word-is s n "i64")
             (word-is s n "i128") (word-is s n "isize") (word-is s n "u8") (word-is s n "u16")
             (word-is s n "u32") (word-is s n "u64") (word-is s n "u128") (word-is s n "usize"))
         +suf-int+)
        ((or (word-is s n "f32") (word-is s n "f64")) +suf-float+)
        ((or (word-is s n "f16") (word-is s n "f128")) +suf-unstable+)
        (t +suf-other+)))

(defun take-suffix ()
  "a literal's suffix at the lexer's byte -> its class"
  (if (id-start-p (ch 0))
      (let ((s *at*))
        (declare (type (unsigned-byte 32) s))
        (take-word)
        (suffix-class s (- *at* s)))
      +suf-none+))

(defun emit-token (kind start flags)
  (declare (type (unsigned-byte 32) kind start flags))
  (if (>= *ntk* +tk-cap+)
      (refuse-at +why-tokens-full+ start)
      (let ((i *ntk*))
        (declare (type (unsigned-byte 32) i))
        (setf (aref *tk-kind* i) kind (aref *tk-start* i) start (aref *tk-len* i) (- *at* start)
              (aref *tk-flags* i) flags)
        ;; the token before is joint when this one starts where it ends
        (when (and (> i 0) (= (+ (aref *tk-start* (- i 1)) (aref *tk-len* (- i 1))) start))
          (setf (aref *tk-flags* (- i 1)) (logior (aref *tk-flags* (- i 1)) 1)))
        (setq *ntk* (+ i 1)))))

(defun emit-lit (kind start suffix)
  (declare (type (unsigned-byte 32) kind start suffix))
  (emit-token kind start (ash suffix 1)))

;;; ---- comments -----------------------------------------------------------------------------------

(defun bare-cr-p ()
  (and (= (ch 0) 13) (/= (ch 1) 10)))

(defun line-comment ()
  "// to the end of the line: a doc comment is a token"
  (let ((start *at*) (kind 0))
    (declare (type (unsigned-byte 32) start kind))
    (cond ((and (= (ch 2) 47) (/= (ch 3) 47)) (setq kind +k-odoc+))
          ((= (ch 2) 33) (setq kind +k-idoc+)))
    (loop while (and (< (ch 0) 256) (/= (ch 0) 10))
          do (when (and (/= kind 0) (bare-cr-p)) (refuse-at +why-doc-cr+ *at*))
             (skip 1))
    (when (/= kind 0) (emit-token kind start 0))))

(defun block-comment ()
  "/* */, nested: a doc comment is a token"
  (let ((start *at*) (kind 0) (depth 1) (cr 0))
    (declare (type (unsigned-byte 32) start kind depth cr))
    (cond ((and (= (ch 2) 42) (/= (ch 3) 42) (/= (ch 3) 47)) (setq kind +k-odoc+))
          ((= (ch 2) 33) (setq kind +k-idoc+)))
    (skip 2)
    (loop while (and (> depth 0) (< (ch 0) 256))
          do (cond ((and (= (ch 0) 42) (= (ch 1) 47)) (setq depth (- depth 1)) (skip 2))
                   ((and (= (ch 0) 47) (= (ch 1) 42)) (setq depth (+ depth 1)) (skip 2))
                   (t (when (bare-cr-p) (setq cr 1)) (skip 1))))
    (cond ((> depth 0) (refuse-at +why-comment+ start))
          ((/= kind 0)
           (when (= cr 1) (refuse-at +why-doc-cr+ start))
           (emit-token kind start 0)))))

;;; ---- character and string literals --------------------------------------------------------------

;; MODE: what a literal holds
(defconstant +in-text+ 0 "char and str: Unicode, \\x up to 7F")
(defconstant +in-byte+ 1 "byte and byte str: ASCII, \\x to FF, no \\u")
(defconstant +in-cstr+ 2 "C str: Unicode and \\x to FF, no NUL")

(defun take-escape (mode)
  "past one escape, whose \\ is at the lexer's byte"
  (declare (type (unsigned-byte 32) mode))
  (let ((start *at*) (c (ch 1)))
    (declare (type (unsigned-byte 32) start c))
    (skip 2)
    (cond ((or (= c 110) (= c 114) (= c 116) (= c 92) (= c 39) (= c 34)) nil)
          ((= c 48) (when (= mode +in-cstr+) (refuse-at +why-nul-cstr+ start)))
          ((= c 120)
           (let ((hi (hex-value (ch 0))) (lo (hex-value (ch 1))))
             (declare (type (unsigned-byte 32) hi lo))
             (cond ((or (= hi 255) (= lo 255)) (refuse-at +why-escape+ start))
                   ((and (= mode +in-text+) (> hi 7)) (refuse-at +why-escape+ start))
                   ((and (= mode +in-cstr+) (= hi 0) (= lo 0)) (refuse-at +why-nul-cstr+ start)))
             (when (and (/= hi 255) (/= lo 255)) (skip 2))))
          ((= c 117)
           (let ((v 0) (n 0))
             (declare (type (unsigned-byte 32) v n))
             (cond ((or (= mode +in-byte+) (/= (ch 0) 123)) (refuse-at +why-escape+ start))
                   (t (skip 1)
                      (when (= (ch 0) 95) (refuse-at +why-escape+ start))
                      (loop while (or (= (ch 0) 95) (/= (hex-value (ch 0)) 255))
                            do (when (/= (ch 0) 95)
                                 (when (< n 7) (setq v (+ (* v 16) (hex-value (ch 0)))))
                                 (setq n (+ n 1)))
                               (skip 1))
                      (cond ((or (/= (ch 0) 125) (= n 0) (> n 6) (> v #x10FFFF)
                                 (and (>= v #xD800) (<= v #xDFFF)))
                             (refuse-at +why-escape+ start))
                            (t (skip 1)
                               (when (and (= mode +in-cstr+) (= v 0)) (refuse-at +why-nul-cstr+ start)))))))) 
          (t (refuse-at +why-escape+ start)))))

(defun take-plain (mode)
  "past one character of a literal that is not an escape"
  (declare (type (unsigned-byte 32) mode))
  (let ((c (ch 0)) (n (utf8-length)))
    (declare (type (unsigned-byte 32) c n))
    (cond ((= n 0) (refuse-at +why-utf8+ *at*) (skip 1))
          (t (when (bare-cr-p) (refuse-at +why-literal-cr+ *at*))
             (when (and (= mode +in-byte+) (>= c 128)) (refuse-at +why-non-ascii-byte+ *at*))
             (when (and (= mode +in-cstr+) (= c 0)) (refuse-at +why-nul-cstr+ *at*))
             (skip n)))))

(defun quoted-char (kind start mode)
  "'x' from its opening quote"
  (declare (type (unsigned-byte 32) kind start mode))
  (skip 1)
  (let ((c (ch 0)))
    (declare (type (unsigned-byte 32) c))
    (cond ((= c 92) (take-escape mode))
          ((or (= c 39) (= c 10) (= c 13) (= c 9) (= c 256)) (refuse-at +why-char-literal+ start))
          (t (take-plain mode))))
  (if (= (ch 0) 39)
      (progn (skip 1) (emit-lit kind start (take-suffix)))
      (refuse-at +why-char-literal+ start)))

(defun quoted-string (kind start mode)
  "\"...\" from its opening quote"
  (declare (type (unsigned-byte 32) kind start mode))
  (skip 1)
  (loop while (and (= *why* 0) (< (ch 0) 256) (/= (ch 0) 34))
        do (cond ((and (= (ch 0) 92) (or (= (ch 1) 10) (and (= (ch 1) 13) (= (ch 2) 10))))
                  ;; a line continuation
                  (skip 1)
                  (loop while (or (= (ch 0) 32) (= (ch 0) 9) (= (ch 0) 10) (= (ch 0) 13)) do (skip 1)))
                 ((= (ch 0) 92) (take-escape mode))
                 (t (take-plain mode))))
  (if (= (ch 0) 34)
      (progn (skip 1) (emit-lit kind start (take-suffix)))
      (refuse-at +why-literal-end+ start)))

(defun raw-string (kind start mode)
  "r#\"...\"# from its first # or quote"
  (declare (type (unsigned-byte 32) kind start mode))
  (let ((hashes 0) (done 0))
    (declare (type (unsigned-byte 32) hashes done))
    (loop while (= (ch 0) 35) do (setq hashes (+ hashes 1)) (skip 1))
    (cond ((> hashes 255) (refuse-at +why-hashes+ start))
          ((/= (ch 0) 34) (refuse-at +why-reserved-prefix+ start))
          (t (skip 1)
             (loop while (and (= done 0) (= *why* 0) (< (ch 0) 256))
                   do (if (= (ch 0) 34)
                          (let ((n 0))
                            (declare (type (unsigned-byte 32) n))
                            (skip 1)
                            (loop while (and (< n hashes) (= (ch 0) 35)) do (setq n (+ n 1)) (skip 1))
                            (when (= n hashes) (setq done 1)))
                          (take-plain mode)))
             (if (= done 1)
                 (emit-lit kind start (take-suffix))
                 (refuse-at +why-literal-end+ start))))))

(defun lifetime-or-char ()
  "' starts a lifetime, a label or a character literal"
  (let ((start *at*))
    (declare (type (unsigned-byte 32) start))
    (cond ((and (id-start-p (ch 1)) (/= (ch 2) 39))
           (skip 1)
           (let ((s *at*))
             (declare (type (unsigned-byte 32) s))
             (take-word)
             (cond ((= (ch 0) 39) (refuse-at +why-char-literal+ start))
                   ((= (ch 0) 35)
                    (cond ((and (word-is s (- *at* s) "r") (id-start-p (ch 1)))
                           (skip 1)
                           (let ((r *at*))
                             (declare (type (unsigned-byte 32) r))
                             (take-word)
                             (if (or (word-is r (- *at* r) "_") (word-is r (- *at* r) "crate")
                                     (word-is r (- *at* r) "self") (word-is r (- *at* r) "Self")
                                     (word-is r (- *at* r) "super"))
                                 (refuse-at +why-raw-ident+ start)
                                 (emit-token +k-lifetime+ start 0))))
                          (t (refuse-at +why-reserved-prefix+ start))))
                   (t (emit-token +k-lifetime+ start 0)))))
          (t (quoted-char +k-char+ start +in-text+)))))

;;; ---- numbers ------------------------------------------------------------------------------------

(defun take-digits (base)
  "past the digits and _ of BASE -> how many digits"
  (declare (type (unsigned-byte 32) base))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (or (= (ch 0) 95) (digit-p (ch 0)) (and (= base 16) (/= (hex-value (ch 0)) 255)))
          do (when (/= (ch 0) 95)
               (when (>= (hex-value (ch 0)) base) (refuse-at +why-digit+ *at*))
               (setq n (+ n 1)))
             (skip 1))
    n))

(defun take-exponent ()
  "e+12 at the lexer's byte"
  (let ((start *at*))
    (declare (type (unsigned-byte 32) start))
    (skip 1)
    (when (or (= (ch 0) 43) (= (ch 0) 45)) (skip 1))
    (when (= (take-digits 10) 0) (refuse-at +why-exponent+ start))))

(defun number (after-dot)
  "a number at the lexer's byte; AFTER-DOT 1: a tuple index, digits only"
  (declare (type (unsigned-byte 32) after-dot))
  (let ((start *at*) (kind +k-int+) (base 10))
    (declare (type (unsigned-byte 32) start kind base))
    (when (= (ch 0) 48)
      (cond ((= (ch 1) 98) (setq base 2))
            ((= (ch 1) 111) (setq base 8))
            ((= (ch 1) 120) (setq base 16))))
    (if (/= base 10)
        (progn (skip 2)
               (when (= (take-digits base) 0) (refuse-at +why-no-digits+ start))
               (when (and (< base 16) (or (= (ch 0) 101) (= (ch 0) 69))) (refuse-at +why-float-base+ start))
               (when (and (= after-dot 0) (= (ch 0) 46) (/= (ch 1) 46) (not (id-start-p (ch 1))))
                 (refuse-at +why-float-base+ start)))
        (progn (take-digits 10)
               (when (= after-dot 0)
                 (cond ((and (= (ch 0) 46) (digit-p (ch 1)))
                        (setq kind +k-float+) (skip 1) (take-digits 10)
                        (when (or (= (ch 0) 101) (= (ch 0) 69)) (take-exponent)))
                       ((and (= (ch 0) 46) (/= (ch 1) 46) (not (id-start-p (ch 1))) (< (ch 1) 128))
                        (setq kind +k-float+) (skip 1))
                       ((or (= (ch 0) 101) (= (ch 0) 69))
                        (setq kind +k-float+) (take-exponent))))))
    (emit-lit kind start (take-suffix))))

;;; ---- words, punctuation and the driver ----------------------------------------------------------

(defun word-token ()
  "an identifier, a keyword, a raw identifier or a prefixed literal"
  (let ((start *at*) (c (ch 0)) (d (ch 1)) (e (ch 2)))
    (declare (type (unsigned-byte 32) start c d e))
    (cond
      ;; b'x' b"..." br"..." c"..." cr"..." r"..." r#"..."# r#name
      ((and (= c 98) (= d 39)) (skip 1) (quoted-char +k-byte+ start +in-byte+))
      ((and (= c 98) (= d 34)) (skip 1) (quoted-string +k-bytestr+ start +in-byte+))
      ((and (= c 98) (= d 114) (or (= e 34) (= e 35))) (skip 2) (raw-string +k-bytestr+ start +in-byte+))
      ((and (= c 99) (= d 34)) (skip 1) (quoted-string +k-cstr+ start +in-cstr+))
      ((and (= c 99) (= d 114) (or (= e 34) (= e 35))) (skip 2) (raw-string +k-cstr+ start +in-cstr+))
      ((and (= c 114) (= d 35) (id-start-p e))
       (skip 2)
       (let ((s *at*))
         (declare (type (unsigned-byte 32) s))
         (take-word)
         (if (or (word-is s (- *at* s) "_") (word-is s (- *at* s) "crate") (word-is s (- *at* s) "self")
                 (word-is s (- *at* s) "Self") (word-is s (- *at* s) "super"))
             (refuse-at +why-raw-ident+ start)
             (emit-token +k-ident+ start 0))))
      ((and (= c 114) (or (= d 34) (= d 35))) (skip 1) (raw-string +k-str+ start +in-text+))
      (t (take-word)
         (cond ((or (= (ch 0) 34) (= (ch 0) 39) (= (ch 0) 35)) (refuse-at +why-reserved-prefix+ start))
               (t (let ((n (- *at* start)))
                    (declare (type (unsigned-byte 32) n))
                    (emit-token (word-kind start n) start (ash (word-weak start n) 4)))))))))

(defmacro punct-table ()
  "the kind of the punctuation at the lexer's byte, past it; +K-EOF+ when there is none"
  `(cond ,@(loop for (name text) in *punct*
                 collect `((and ,@(loop for c across text for i from 0 collect `(= (ch ,i) ,(char-code c))))
                           (skip ,(length text))
                           ,(kname name)))
         (t +k-eof+)))

(defun punct-kind () (punct-table))

(defun punct-token ()
  (cond ((and (= (ch 0) 35) (or (= (ch 1) 34) (= (ch 1) 35))) (refuse-at +why-reserved-guard+ *at*))
        (t (let ((start *at*) (kind (punct-kind)))
             (declare (type (unsigned-byte 32) start kind))
             (if (= kind +k-eof+)
                 (refuse-at +why-bad-char+ start)
                 (emit-token kind start 0))))))

(defun unicode-space-length ()
  "the bytes of a Pattern_White_Space character that is not ASCII, else 0"
  (cond ((and (= (ch 0) #xC2) (= (ch 1) #x85)) 2)
        ((and (= (ch 0) #xE2) (= (ch 1) #x80)
              (or (= (ch 2) #x8E) (= (ch 2) #x8F) (= (ch 2) #xA8) (= (ch 2) #xA9)))
         3)
        (t 0)))

(defun skip-shebang ()
  "a #! line at the start, unless [ follows it (an inner attribute)"
  (when (and (= (ch 0) 35) (= (ch 1) 33))
    (let ((start *at*) (more 1))
      (declare (type (unsigned-byte 32) start more))
      (skip 2)
      (loop while (= more 1)
            do (cond ((or (= (ch 0) 32) (and (>= (ch 0) 9) (<= (ch 0) 13))) (skip 1))
                     ((and (= (ch 0) 47) (= (ch 1) 47) (/= (ch 2) 33) (or (/= (ch 2) 47) (= (ch 3) 47)))
                      (loop while (and (< (ch 0) 256) (/= (ch 0) 10)) do (skip 1)))
                     ((and (= (ch 0) 47) (= (ch 1) 42) (/= (ch 2) 33)
                           (or (/= (ch 2) 42) (= (ch 3) 42) (= (ch 3) 47)))
                      (block-comment))
                     (t (setq more 0))))
      (if (= (ch 0) 91)
          (setq *at* start)
          (progn (setq *at* start)
                 (loop while (and (< (ch 0) 256) (/= (ch 0) 10)) do (skip 1)))))))

(defun lex ()
  "the tokens of *SRC* from *LEX-AT* to *NSRC*, numbered from *NTK-BASE*; *NTK* names the end"
  (setq *at* *lex-at* *ntk* *ntk-base*)
  (when (and (= (ch 0) #xEF) (= (ch 1) #xBB) (= (ch 2) #xBF)) (skip 3))
  (skip-shebang)
  (loop while (and (= *why* 0) (< *at* *nsrc*))
        do (let ((c (ch 0)))
             (declare (type (unsigned-byte 32) c))
             (cond ((or (= c 32) (and (>= c 9) (<= c 13))) (skip 1))
                   ((and (= c 47) (= (ch 1) 47)) (line-comment))
                   ((and (= c 47) (= (ch 1) 42)) (block-comment))
                   ((id-start-p c) (word-token))
                   ((digit-p c)
                    (number (if (and (> *ntk* 0) (= (aref *tk-kind* (- *ntk* 1)) +k-dot+)) 1 0)))
                   ((= c 34) (quoted-string +k-str+ *at* +in-text+))
                   ((= c 39) (lifetime-or-char))
                   ((>= c 128)
                    (let ((n (unicode-space-length)))
                      (declare (type (unsigned-byte 32) n))
                      (cond ((> n 0) (skip n))
                            ((= (utf8-length) 0) (refuse-at +why-utf8+ *at*))
                            (t (refuse-at +why-non-ascii+ *at*)))))
                   (t (punct-token))))))
