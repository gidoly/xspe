;;;; clex.lisp - the C grammar's token kinds: which literal of cgram.lisp a token of pp.lisp is
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A token of the preprocessor is a kind (identifier, number, character, string, punctuator) and an
;;;; interned spelling. The grammar wants a kind per literal, so each spelling is looked up once in the
;;;; table below and the answer kept by name. Words that are a keyword only in some place (C23's, where the
;;;; program declares no such name; Microsoft's, on a Windows target) are decided at each look.

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *g-words*
    ;; (kind spelling...): the first spelling is the one a message prints
    '((attribute "__attribute__" "__attribute") (declspec "__declspec") (vectorcall "__vectorcall")
      (extension "__extension__") (thread "_Thread_local" "__thread") (alignas "_Alignas")
      (typedef "typedef") (extern "extern") (static "static") (auto "auto") (register "register")
      (inline "inline" "__inline" "__inline__" "__forceinline") (noreturn "_Noreturn")
      (const "const" "__const" "__const__") (volatile "volatile" "__volatile__" "__volatile") (restrict "restrict" "__restrict" "__restrict__")
      (long "long") (signed "signed" "__signed" "__signed__") (unsigned "unsigned") (complex "_Complex")
      (bitint "_BitInt") (int128 "__int128") (typeof "__typeof__" "__typeof")
      (void "void") (char "char") (short "short") (int "int") (float "float") (double "double") (bool "_Bool")
      (struct "struct") (union "union") (enum "enum") (static-assert "_Static_assert")
      (sizeof "sizeof") (alignof "_Alignof" "__alignof__" "__alignof")
      (constant-p "__builtin_constant_p") (compatible-p "__builtin_types_compatible_p")
      (choose-expr "__builtin_choose_expr")
      (if "if") (else "else") (while "while") (do "do") (for "for") (return "return") (break "break")
      (continue "continue") (goto "goto") (switch "switch") (case "case") (default "default")
      (asm "asm" "__asm__" "__asm")
      (lparen "(") (rparen ")") (lbrace "{") (rbrace "}") (lbracket "[") (rbracket "]") (semi ";")
      (colon ":") (comma ",") (question "?") (eq "=") (ellipsis "...") (dot ".") (arrow "->")
      (inc "++") (dec "--") (amp "&") (star "*") (plus "+") (minus "-") (tilde "~") (bang "!") (bar "|")
      (oror "||") (andand "&&") (caret "^") (eqeq "==") (ne "!=") (lt "<") (gt ">") (le "<=") (ge ">=")
      (shl "<<") (shr ">>") (slash "/") (percent "%")
      (assignop "+=" "-=" "*=" "/=" "%=" "&=" "|=" "^=" "<<=" ">>=")))
  ;; a word that C23 made a keyword and C99 left to programs: only where no declaration has it
  (defparameter *g-c23*
    '((bool23 "bool") (typeof23 "typeof") (typeof-unqual23 "typeof_unqual") (alignas23 "alignas")
      (thread23 "thread_local") (constexpr23 "constexpr") (static-assert23 "static_assert")
      (alignof23 "alignof")))
  ;; a word that is a keyword on Windows targets only
  (defparameter *g-win*
    '((wincc "__stdcall" "__cdecl" "__fastcall" "__thiscall" "__unaligned") (int64 "__int64")
      (int32 "__int32") (int16 "__int16") (int8 "__int8")))
  (defun g-const (name) (intern (format nil "+G-~A+" (string-upcase (symbol-name name))) :xcc))
  (defparameter *g-classes* '(eof ident number character string other))
  (defun g-all () (append *g-classes* (mapcar #'first (append *g-words* *g-c23* *g-win*)))))

(macrolet ((kinds () `(progn ,@(loop for k in (g-all) for i from 0 collect `(defconstant ,(g-const k) ,i)))))
  (kinds))
(macrolet ((bounds ()
             `(progn (defconstant +g-first-c23+ ,(+ (length *g-classes*) (length *g-words*)))
                     (defconstant +g-first-win+ ,(+ (length *g-classes*) (length *g-words*) (length *g-c23*))))))
  (bounds))

;; by name: 0 not looked up yet, else the kind of the word + 1 (+g-other+ for a name that is no word)
(defstore gw *gw* (word +names-cap+ (unsigned-byte 8)))
(defaccess gw *gw*)

(defun g-lookup (s)
  "the kind of the spelling S: +g-other+ where it is no word of the grammar"
  (declare (type (unsigned-byte 32) s))
  (macrolet ((look ()
               `(cond ,@(loop for (kind . words) in (append *g-words* *g-c23* *g-win*)
                              collect `((or ,@(loop for w in words collect `(name-is s ,w))) ,(g-const kind)))
                      (t +g-other+))))
    (look)))

(defun g-word (s)
  (declare (type (unsigned-byte 32) s))
  (if (>= s +names-cap+)
      (g-lookup s)
      (let ((v (gw word s)))
        (declare (type (unsigned-byte 32) v))
        (if (/= v 0)
            (- v 1)
            (let ((k (g-lookup s)))
              (declare (type (unsigned-byte 32) k))
              (setf (gw word s) (+ k 1))
              k)))))

(defun g-kind (i)
  "the grammar's kind of the unit's token I: the end after an error or past the last"
  (declare (type (unsigned-byte 32) i))
  (let ((k (tkk i)))
    (declare (type (unsigned-byte 32) k))
    (cond ((= k +ck-eof+) +g-eof+)
          ((= k +ck-num+) +g-number+)
          ((= k +ck-char+) +g-character+)
          ((= k +ck-str+) +g-string+)
          (t (let* ((s (tks i)) (w (g-word s)))
               (declare (type (unsigned-byte 32) s w))
               (cond ((= w +g-other+) (if (= k +ck-id+) +g-ident+ +g-other+))
                     ((and (< w +g-first-c23+) (not (and (= w +g-restrict+) (gnu89-name-p i)))) w)
                     ((< w +g-first-c23+) +g-ident+)
                     ((< w +g-first-win+) (if (and (= *gnu89* 0) (= (sc-find s 0) 0)) w +g-ident+))
                     ((tg-win-p (ct tg)) w)
                     (t +g-ident+)))))))

(defun g-expected (kind)
  "\"expected 'X' before 'Y'\" for the literal KIND, which did not come"
  (declare (type (unsigned-byte 32) kind))
  (macrolet ((say ()
               `(cond ,@(loop for (name text) in *g-words*
                              collect `((= kind ,(g-const name))
                                        (perr "expected '" ,text "' before '" (:tok-or-end (ps i)) "'")))
                      (t (perr "syntax error before '" (:tok-or-end (ps i)) "'")))))
    (say)))
