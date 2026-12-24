;;;; pp.lisp - xcc's preprocessor and lexer (pp.c), into the unit's tokens
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; pp.c step for step: the raw lexer, object and function-like macros (# and ##, __VA_ARGS__), #if and
;;;; its kin with defined(), #include of the user's files and of the built-in headers (ppdata.lisp),
;;;; #embed, #line and a preprocessor's line markers, and the macros a compiler defines. Its messages are
;;;; pp.c's, cut where pp.c's buffers cut them (200 bytes for the message, 300 with its place).
;;;;
;;;; pp.c's token buffers (struct ptbuf, realloc'd) are ranges of one pool of tokens, a structure of arrays
;;;; in four regions: A, a stack for the raw tokens of each file, a call's arguments and an expansion's
;;;; body; B, a stack for what an expansion of a list gives (an argument, a #if line); M, the macros'
;;;; bodies, which only grow; and T, the unit's tokens (cc.h's struct cf_toks, with o0, o1 and grp), which
;;;; grow over every unit of a run. Each buffer pp.c fills is contiguous in its region: the regions are
;;;; given back at the places where nothing above them is still read (the end of an expansion of a list,
;;;; of an #include, and each time a file's reader is back to its file alone).
;;;;
;;;; pp.c's readers (struct reader, frames of tokens) are one stack of frames; a reader is the place of its
;;;; first frame, as the readers nest.

(in-package :xcc)

;;; ---- tokens ------------------------------------------------------------------------------------------

;; kinds and flags (cc.h)
(defconstant +ck-none+ 0)
(defconstant +ck-eof+ 1)
(defconstant +ck-id+ 2)
(defconstant +ck-num+ 3)
(defconstant +ck-char+ 4)
(defconstant +ck-str+ 5)
(defconstant +ck-punct+ 6)
(defconstant +ck-kw+ 7)
(defconstant +ctf-macro+ 1 "came out of a macro expansion")
(defconstant +ctf-bol+ 2 "first on its line")
(defconstant +ctf-space+ 4 "white space before")
(defconstant +ctf-builtin+ 8 "from a built-in text (the system headers)")

(defconstant +tk-a+ (cap "tok-a" 1048576) "raw tokens, arguments and bodies")
(defconstant +tk-b+ (cap "tok-b" 524288) "what an expansion of a list gives")
(defconstant +tk-m+ (cap "tok-m" 131072) "the macros' bodies")
(defconstant +tk-t+ (cap "tok-t" 12582912) "the units' tokens")
(defconstant +a0+ 0)
(defconstant +b0+ +tk-a+)
(defconstant +m0+ (+ +tk-a+ +tk-b+))
(defconstant +t0+ (+ +tk-a+ +tk-b+ +tk-m+))
(defconstant +tk-cap+ (+ +tk-a+ +tk-b+ +tk-m+ +tk-t+ 1) "the pool; its last token is written when a region is full")
(defconstant +tk-dump+ (+ +tk-a+ +tk-b+ +tk-m+ +tk-t+))

(defstore tk *tk*
  (atop) (btop) (mtop) (ttop) (full-region)
  (kind +tk-cap+ (unsigned-byte 8)) (fl +tk-cap+ (unsigned-byte 8)) (file +tk-cap+ (unsigned-byte 16))
  (off +tk-cap+) (len +tk-cap+) (line +tk-cap+) (col +tk-cap+ (unsigned-byte 16)) (sym +tk-cap+)
  ;; macro-expansion provenance is only read while preprocessing (regions A, B, M; indices < +t0+)
  (o0 +t0+) (grp +t0+))
(defaccess tk *tk*)

(defconstant +reg-a+ 0)
(defconstant +reg-b+ 1)
(defconstant +reg-m+ 2)
(defconstant +reg-t+ 3)

(defun tk-new (reg)
  "a new token at the top of region REG, every field 0 -> its place; +tk-dump+ when the region is full"
  (declare (type (unsigned-byte 32) reg))
  (let ((i (case reg
             (0 (if (< (tk atop) +b0+) (prog1 (tk atop) (setf (tk atop) (+ (tk atop) 1))) +tk-dump+))
             (1 (if (< (tk btop) +m0+) (prog1 (tk btop) (setf (tk btop) (+ (tk btop) 1))) +tk-dump+))
             (2 (if (< (tk mtop) +t0+) (prog1 (tk mtop) (setf (tk mtop) (+ (tk mtop) 1))) +tk-dump+))
             (t (if (< (tk ttop) +tk-dump+) (prog1 (tk ttop) (setf (tk ttop) (+ (tk ttop) 1))) +tk-dump+)))))
    (declare (type (unsigned-byte 32) i))
    (when (= i +tk-dump+)
      (when (= (tx full) 0) (setf (tk full-region) reg))
      (xcc-full +full-tokens+))
    (setf (tk kind i) 0 (tk fl i) 0 (tk file i) 0 (tk off i) 0 (tk len i) 0 (tk line i) 0 (tk col i) 0
          (tk sym i) 0)
    (when (< i +t0+) (setf (tk o0 i) 0 (tk grp i) 0))
    i))

(defun tk-copy (dst src)
  "token SRC's fields into DST"
  (declare (type (unsigned-byte 32) dst src))
  (unless (= dst src)
    (setf (tk kind dst) (tk kind src) (tk fl dst) (tk fl src) (tk file dst) (tk file src)
          (tk off dst) (tk off src) (tk len dst) (tk len src) (tk line dst) (tk line src)
          (tk col dst) (tk col src) (tk sym dst) (tk sym src))
    (when (< dst +t0+)
      (if (< src +t0+)
          (setf (tk o0 dst) (tk o0 src) (tk grp dst) (tk grp src))
          (setf (tk o0 dst) 0 (tk grp dst) 0)))))

(defun tk-push (reg src)
  "a copy of token SRC at the top of region REG -> its place (pp.c's pt_push)"
  (declare (type (unsigned-byte 32) reg src))
  (let ((i (tk-new reg)))
    (declare (type (unsigned-byte 32) i))
    (tk-copy i src)
    i))

;;; ---- the preprocessor's state (pp.c's PP) -----------------------------------------------------------

(defconstant +macros-cap+ (cap "macros" 65536))
(defconstant +macro-ht+ (pow2-above +macros-cap+))
(defconstant +params-cap+ (* +macros-cap+ 32) "32 parameters a macro, as pp.c's")
(defconstant +frames-cap+ 65536 "the frames of every reader, 256 each")
(defconstant +conds-cap+ (* 256 70) "the #if stack of each file being read, 256 each")
(defconstant +deps-cap+ 4096 "the files of a unit read from the disk")
(defconstant +lmh-cap+ (cap "lmh" 65536) "#line and preprocessor line-marker records across all units")
(defconstant +perr-cap+ 512)
(defconstant +incdirs-cap+ 256 "the -I directories")
(defconstant +tt-cap+ 8192 "the target's text of function-like macros")
(defconstant +embed-max+ 65536 "bytes of one #embed")
(defconstant +pack-stk-cap+ 64 "nesting depth of #pragma pack(push)")
(defconstant +packh-cap+ (cap "packh" 16384) "#pragma pack transitions of one unit")
(defconstant +msav-cap+ (cap "msav" 4096) "saved macros for #pragma push_macro/pop_macro")
(defconstant +msav-params-cap+ (* +msav-cap+ 32))
(defconstant +known-hdr-cap+ 128 "maximum built-in prelude headers tracked per unit")

(defconstant +lex-chunk-cap+ 65536 "tokens per streamed file-frame chunk in region A")
(defconstant +lex-chunk-soft+ 49152 "soft token limit per chunk before stopping at the next logical newline")

(defstore pp *pp*
  ;; the unit: its first file in the text pool's files, its first token in region T
  (fbase) (tbase) (synfile) (pragfile)
  ;; the first message (PP.err), already with its place
  (err) (nperr) (perr +perr-cap+ (unsigned-byte 8))
  ;; the message being made: (PM-START) where it starts in the scratch
  (pm-start)
  ;; the macros, by index; MAC-HT maps a name to its index + 1
  (nm) (mac-name +macros-cap+) (mac-fn +macros-cap+ (unsigned-byte 8)) (mac-variadic +macros-cap+ (unsigned-byte 8))
  (mac-nparam +macros-cap+ (unsigned-byte 8)) (mac-active +macros-cap+ (unsigned-byte 8))
  (mac-undef +macros-cap+ (unsigned-byte 8)) (mac-body +macros-cap+) (mac-nbody +macros-cap+)
  (mac-param +params-cap+) (mac-ht +macro-ht+)
  ;; the frames of the readers: the first token, the count, the next, the macro + 1, a file's frame,
  ;; and for streamed large files: fixed slice capacity, unit file id, byte cursor/end, line/lstart/bol/space/builtin
  (nf) (f-start +frames-cap+) (f-n +frames-cap+) (f-i +frames-cap+) (f-m +frames-cap+)
  (f-file +frames-cap+ (unsigned-byte 8))
  (f-cap +frames-cap+) (f-fid +frames-cap+) (f-p +frames-cap+) (f-end +frames-cap+)
  (f-line +frames-cap+) (f-lstart +frames-cap+)
  (f-bol +frames-cap+ (unsigned-byte 8)) (f-space +frames-cap+ (unsigned-byte 8))
  (f-builtin +frames-cap+ (unsigned-byte 8))
  ;; the #if stacks
  (nconds) (live +conds-cap+ (unsigned-byte 8)) (taken +conds-cap+ (unsigned-byte 8))
  (depth)
  (known-hdr +known-hdr-cap+ (unsigned-byte 8)) (known-hdr-save +known-hdr-cap+ (unsigned-byte 8))
  ;; -ffreestanding, -nostdinc: of the run, not of a unit
  (freestanding) (nostdinc)
  ;; 1: the raw lexer takes C++'s preprocessing tokens too (CXX-MORE); of the run, set by the C++ front end
  (cxx)
  ;; each file's #line: what __LINE__ adds to its lines, and the name __FILE__ gives
  (lm-delta +files-cap+ (signed-byte 64)) (lm-nstart +files-cap+) (lm-nlen +files-cap+)
  (lm-has +files-cap+ (unsigned-byte 8))
  ;; #line / line-marker history per unit (for -g DWARF line tables, C4)
  (lmh-base) (nlmh) (lmh-tok +lmh-cap+) (lmh-fi +lmh-cap+ (unsigned-byte 16))
  (lmh-delta +lmh-cap+ (signed-byte 64)) (lmh-nstart +lmh-cap+) (lmh-nlen +lmh-cap+)
  (lmh-has +lmh-cap+ (unsigned-byte 8))
  (mark)
  ;; the files read from the disk (-MD): their names, in the names of files
  (ndep) (dep-nstart +deps-cap+) (dep-nlen +deps-cap+)
  ;; files marked #pragma once in this unit: their names, in the names of files
  (nonce) (once-nstart +deps-cap+) (once-nlen +deps-cap+)
  ;; the object's mode (cf_pp_object), and the -D/-imacros/-include text: bytes in the text pool
  (object) (defs-start) (defs-len) (imac-start) (imac-len) (incl-start) (incl-len) (c23)
  ;; the target's function-like macros as text (pp.c's target_text)
  (ntt) (tt +tt-cap+ (unsigned-byte 8))
  ;; the directories of #include "..." and non-builtin #include <...>: names, in order (cf_pp_incdirs)
  ;; incdir-sys: 0 for -I, 1 for -isystem, 2 for -iquote ("..." only); mmd: 1 for -MMD/-MM (omit -isystem deps)
  (nincdirs) (incdir-nstart +incdirs-cap+) (incdir-nlen +incdirs-cap+) (incdir-sys +incdirs-cap+ (unsigned-byte 8))
  (mmd) (inc-sys) (inc-dir nil (signed-byte 32)) (win-p nil (unsigned-byte 8)) (x86-p nil (unsigned-byte 8))
  ;; per-file include-directory index (-1 main/user, 0..nincdirs-1 searched dir, 1000000 built-in prelude)
  (f-incdir +files-cap+ (signed-byte 32))
  ;; #pragma pack state and per-unit token-indexed transition history
  (pack-cur) (pack-sp) (pack-stk +pack-stk-cap+) (pack-id +pack-stk-cap+)
  (packh-base) (npackh) (packh-tok +packh-cap+) (packh-val +packh-cap+)
  ;; #pragma push_macro / pop_macro stack
  (nmsav) (msav-name +msav-cap+) (msav-had +msav-cap+ (unsigned-byte 8))
  (msav-used +msav-cap+ (unsigned-byte 8)) (msav-fn +msav-cap+ (unsigned-byte 8))
  (msav-variadic +msav-cap+ (unsigned-byte 8)) (msav-nparam +msav-cap+ (unsigned-byte 8))
  (msav-body +msav-cap+) (msav-nbody +msav-cap+) (msav-param +msav-params-cap+)
  ;; the names pp.c's pp_syms interns
  (s-define) (s-undef) (s-include) (s-include-next) (s-if) (s-ifdef) (s-ifndef) (s-elif) (s-elifdef) (s-elifndef)
  (s-embed) (s-else) (s-endif) (s-defined) (s-va) (s-pragma) (s-pragma-op) (s-has-include) (s-has-include-next)
  (s-has-builtin) (s-line) (s-error) (s-warning) (s-hash) (s-hashhash)
  (s-lp) (s-rp) (s-comma) (s-ellipsis) (s-curline) (s-curfile))
(defaccess pp *pp*)

(defun pp-syms ()
  (setf (pp s-define) (lit-sym "define") (pp s-undef) (lit-sym "undef") (pp s-include) (lit-sym "include")
        (pp s-include-next) (lit-sym "include_next")
        (pp s-if) (lit-sym "if") (pp s-ifdef) (lit-sym "ifdef") (pp s-ifndef) (lit-sym "ifndef")
        (pp s-elif) (lit-sym "elif") (pp s-elifdef) (lit-sym "elifdef") (pp s-elifndef) (lit-sym "elifndef")
        (pp s-embed) (lit-sym "embed") (pp s-else) (lit-sym "else") (pp s-endif) (lit-sym "endif")
        (pp s-defined) (lit-sym "defined") (pp s-va) (lit-sym "__VA_ARGS__") (pp s-pragma) (lit-sym "pragma")
        (pp s-pragma-op) (lit-sym "_Pragma")
        (pp s-has-include) (lit-sym "__has_include") (pp s-has-include-next) (lit-sym "__has_include_next")
        (pp s-has-builtin) (lit-sym "__has_builtin")
        (pp s-line) (lit-sym "line") (pp s-error) (lit-sym "error") (pp s-warning) (lit-sym "warning")
        (pp s-hash) (lit-sym "#") (pp s-hashhash) (lit-sym "##") (pp s-lp) (lit-sym "(") (pp s-rp) (lit-sym ")")
        (pp s-comma) (lit-sym ",") (pp s-ellipsis) (lit-sym "...") (pp s-curline) (lit-sym "__LINE__")
        (pp s-curfile) (lit-sym "__FILE__")))

(defun pp-pack-at (tok)
  "the active #pragma pack alignment (0 for default) at unit-relative token TOK"
  (declare (type (unsigned-byte 32) tok))
  (let ((lo (pp packh-base)) (hi (pp npackh)) (r 0))
    (declare (type (unsigned-byte 32) lo hi r))
    (loop while (< lo hi)
          do (let ((mid (+ lo (ash (- hi lo) -1))))
               (declare (type (unsigned-byte 32) mid))
               (if (<= (pp packh-tok mid) tok)
                   (setq r (pp packh-val mid) lo (+ mid 1))
                   (setq hi mid))))
    r))

;;; ---- text of tokens and files --------------------------------------------------------------------------

(defun file-start (f)
  "the start of the unit's file F in the text pool"
  (declare (type (unsigned-byte 32) f))
  (tx f-start (+ (pp fbase) f)))

(defun file-len (f) (declare (type (unsigned-byte 32) f)) (tx f-len (+ (pp fbase) f)))
(defun file-stream-p (f) (declare (type (unsigned-byte 32) f)) (/= (tx f-stream (+ (pp fbase) f)) 0))
(defun file-nlen (f) (declare (type (unsigned-byte 32) f)) (tx f-nlen (+ (pp fbase) f)))
(defun file-nbyte (f k)
  "byte K of the name of the unit's file F"
  (declare (type (unsigned-byte 32) f k))
  (tx fnb (+ (tx f-nstart (+ (pp fbase) f)) k)))

(defun tb (i k)
  "byte K of token I's text (pp.c's ptext(t)[k]); 0 past it, as after a C string"
  (declare (type (unsigned-byte 32) i k))
  (let ((f (tk file i)) (o (+ (tk off i) k)))
    (declare (type (unsigned-byte 32) f o))
    (cond ((= f (pp synfile))
           (let ((at (+ (tx syn-base) o))) (if (< at (tx nsyn)) (tx syn at) 0)))
          ((file-stream-p f)
           (if (and (= (tx sopen) 1) (>= o (tx spos)) (< o (+ (tx spos) (tx slen))))
               (tx sbuf (- o (tx spos)))
               (if (< k (tk len i)) (name-byte (tk sym i) k) 0)))
          ((< o (file-len f)) (tx text (+ (file-start f) o)))
          (t 0))))

(defmacro tok-is (i text)
  "is token I's text the literal TEXT"
  (let ((v (gensym "I")))
    `(let ((,v ,i))
       (declare (type (unsigned-byte 32) ,v))
       (and (= (tk len ,v) ,(length text))
            ,@(loop for c across text for k from 0 collect `(= (tb ,v ,k) ,(char-code c)))))))

(defun scr-tok (i)
  "token I's text after the scratch's"
  (declare (type (unsigned-byte 32) i))
  (dotimes (k (tk len i)) (scr-byte (tb i k))))

(defun scr-tok-cut (i most)
  "token I's text after the scratch's, its first MOST bytes (printf's %.*s)"
  (declare (type (unsigned-byte 32) i most))
  (dotimes (k (min most (tk len i))) (scr-byte (tb i k))))

(defun unit-file-add (nstart nlen start len)
  "a file of the unit, its name and text already in their pools (pp.c's add_file) -> its index in the unit"
  (declare (type (unsigned-byte 32) nstart nlen start len))
  (let ((f (- (file-add nstart nlen start len) (pp fbase))))
    (declare (type (unsigned-byte 32) f))
    ;; no #line in it yet
    (setf (pp lm-delta f) 0 (pp lm-nstart f) 0 (pp lm-nlen f) 0 (pp lm-has f) 0 (pp f-incdir f) -1)
    f))

(defun file-add-scr (off len nstart nlen)
  "a file of the unit: the scratch's LEN bytes at OFF as its text -> its index in the unit"
  (declare (type (unsigned-byte 32) off len nstart nlen))
  (unit-file-add nstart nlen (text-from-scr off len) len))

;;; ---- messages (pp.c's pp_error) ----------------------------------------------------------------------

(defun pm-begin ()
  "start the message in the scratch, above what is there"
  (setf (pp pm-start) (tx nscr)))

(defun pe-byte (c)
  (declare (type (unsigned-byte 32) c))
  (when (< (pp nperr) 299) (setf (pp perr (pp nperr)) c (pp nperr) (+ (pp nperr) 1))))

(defun pe-scr (off len)
  (declare (type (unsigned-byte 32) off len))
  (dotimes (i len) (pe-byte (tx scr (+ off i)))))

(defun pe-udec (u)
  (declare (type (unsigned-byte 64) u))
  (let ((mark (tx nscr)))
    (declare (type (unsigned-byte 32) mark))
    (scr-udec u)
    (pe-scr mark (- (tx nscr) mark))
    (setf (tx nscr) mark)))

(defun pm-end (at)
  "the message made since PM-BEGIN, at token AT (#xFFFFFFFF: no place), as the unit's error when it has
   none yet: the message cut to 199 bytes, then file:line:col: before it, the whole cut to 299"
  (declare (type (unsigned-byte 32) at))
  (let* ((s (pp pm-start)) (n (min 199 (- (tx nscr) s))))
    (declare (type (unsigned-byte 32) s n))
    (when (= (pp err) 0)
      (setf (pp nperr) 0)
      (unless (= at #xFFFFFFFF)
        (dotimes (i (file-nlen (tk file at))) (pe-byte (file-nbyte (tk file at) i)))
        (pe-byte 58) (pe-udec (tk line at)) (pe-byte 58) (pe-udec (tk col at)) (pe-byte 58) (pe-byte 32))
      (pe-scr s n)
      (setf (pp err) 1))
    (setf (tx nscr) s)))

(defmacro pp-error (at &rest parts)
  "the unit's error at token AT (#xFFFFFFFF: none), of PARTS: a string, (:name id), (:tok i), (:udec n),
   (:dec n), (:scr off len)"
  `(unless (/= (pp err) 0)
     (pm-begin)
     ,@(loop for p in parts
             collect (cond ((stringp p) `(scr-lit ,p))
                           ((eq (first p) :name) `(scr-name ,(second p)))
                           ((eq (first p) :tok) `(scr-tok ,(second p)))
                           ((eq (first p) :udec) `(scr-udec ,(second p)))
                           ((eq (first p) :dec) `(scr-dec ,(second p)))
                           ((eq (first p) :scr) `(dotimes (k ,(third p)) (scr-byte (tx scr (+ ,(second p) k)))))
                           (t (error "pp-error: ~S" p))))
     (pm-end ,at)))

(defun pp-stopped ()
  "has the unit an error, or is a capacity full"
  (or (/= (pp err) 0) (/= (tx full) 0)))

;;; ---- the raw lexer ----------------------------------------------------------------------------------

(defun c-space-p (c) (declare (type (unsigned-byte 32) c)) (or (= c 32) (and (>= c 9) (<= c 13))))
(defun c-digit-p (c) (declare (type (unsigned-byte 32) c)) (and (>= c 48) (<= c 57)))
(defun c-alpha-p (c)
  (declare (type (unsigned-byte 32) c))
  (or (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122))))
(defun c-alnum-p (c) (declare (type (unsigned-byte 32) c)) (or (c-alpha-p c) (c-digit-p c)))
(defun c-xdigit-p (c)
  (declare (type (unsigned-byte 32) c))
  (or (c-digit-p c) (and (>= c 65) (<= c 70)) (and (>= c 97) (<= c 102))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; pp.c's puncts[], in its order: the first that matches is taken
  (defparameter *puncts*
    '("..." "<<=" ">>=" "->" "++" "--" "<<" ">>" "<=" ">=" "==" "!=" "&&" "||" "*=" "/=" "%=" "+=" "-="
      "&=" "^=" "|=" "##" "[" "]" "(" ")" "{" "}" "." "&" "*" "+" "-" "~" "!" "/" "%" "<" ">" "^" "|" "?"
      ":" ";" "=" "," "#")))

(defun punct-len (base p end)
  "the length of the punctuator at P of the pool (the file's bytes end at END), or 0 for none"
  (declare (type (unsigned-byte 32) base p end))
  (macrolet ((at (k) `(if (< (+ p ,k) end) (tx text (+ p ,k)) 0))
             (tries ()
               `(cond ,@(loop for s in *puncts*
                              collect `((and ,@(loop for c across s for k from 0
                                                     collect `(= (at ,k) ,(char-code c))))
                                        ,(length s)))
                      (t 0))))
    base
    (tries)))

(defun punct-len-sbuf (p send spos)
  "the length of the punctuator at streamed offset P in (tx sbuf) [spos .. send), or 0 for none"
  (declare (type (unsigned-byte 32) p send spos))
  (macrolet ((at (k) `(if (< (+ p ,k) send) (tx sbuf (- (+ p ,k) spos)) 0))
             (tries ()
               `(cond ,@(loop for s in *puncts*
                              collect `((and ,@(loop for c across s for k from 0
                                                     collect `(= (at ,k) ,(char-code c))))
                                        ,(length s)))
                      (t 0))))
    (tries)))

(defmacro cxx-more (p end st c kind line lstart)
  "after the lexer of a token from ST (its first byte C) to P, in C++ (PP CXX): the preprocessing tokens
   that C does not have ([N4950] 5.4): a raw string literal, a user-defined literal's suffix, and ::, ->*,
   .* and <=>. CH is the lexer's macro of the byte K past P, 0 past the end. A raw string with no end is
   left a punctuator of all the rest, which the front end refuses."
  `(when (= (pp cxx) 1)
     (macrolet ((nth-byte (k)
                  `(let ((q ,',p))
                     (declare (type (unsigned-byte 32) q))
                     (setq ,',p (+ ,',st ,k))
                     (prog1 (ch 0) (setq ,',p q)))))
       (let ((n (- ,p ,st)))
         (declare (type (unsigned-byte 32) n))
         ;; R, LR, uR, UR or u8R before a quote
         (when (and (= ,kind +ck-id+) (= (ch 0) 34)
                    (= (nth-byte (- n 1)) 82)
                    (or (= n 1)
                        (and (= n 2) (or (= ,c 76) (= ,c 117) (= ,c 85)))
                        (and (= n 3) (= ,c 117) (= (nth-byte 1) 56))))
           (let ((delim (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
                 (nd 0) (done 0))
             (declare (type (unsigned-byte 32) nd done))
             (setq ,p (+ ,p 1))
             (loop while (and (< nd 16) (/= (ch 0) 40) (/= (ch 0) 34) (/= (ch 0) 10) (/= (ch 0) 0))
                   do (setf (aref delim nd) (ch 0))
                      (setq nd (+ nd 1) ,p (+ ,p 1)))
             (when (= (ch 0) 40)
               (setq ,p (+ ,p 1))
               (loop while (and (= done 0) (< ,p ,end) (/= (ch 0) 0))
                     do (cond ((= (ch 0) 41)
                               (let ((same 1))
                                 (declare (type (unsigned-byte 32) same))
                                 (dotimes (k nd) (unless (= (ch (+ k 1)) (aref delim k)) (setq same 0)))
                                 (if (and (= same 1) (= (ch (+ nd 1)) 34))
                                     (setq ,p (+ ,p nd 2) done 1)
                                     (setq ,p (+ ,p 1)))))
                              (t (when (= (ch 0) 10) (setq ,line (+ ,line 1) ,lstart (+ ,p 1)))
                                 (setq ,p (+ ,p 1))))))
             (if (= done 1)
                 (setq ,kind +ck-str+)
                 (setq ,kind +ck-punct+ ,p (if (> ,end ,p) ,end ,p)))))
         (when (and (or (= ,kind +ck-str+) (= ,kind +ck-char+))
                    (or (c-alpha-p (ch 0)) (= (ch 0) 95)))
           (loop while (or (c-alnum-p (ch 0)) (= (ch 0) 95)) do (setq ,p (+ ,p 1))))
         (when (= ,kind +ck-punct+)
           (cond ((and (= n 1) (= ,c 58) (= (ch 0) 58)) (setq ,p (+ ,p 1)))
                 ((and (= n 1) (= ,c 46) (= (ch 0) 42)) (setq ,p (+ ,p 1)))
                 ((and (= n 2) (= ,c 45) (= (ch 0) 42) (= (nth-byte 1) 62)) (setq ,p (+ ,p 1)))
                 ((and (= n 2) (= ,c 60) (= (ch 0) 62) (= (nth-byte 1) 61)) (setq ,p (+ ,p 1)))))))))

(defun lex-file-refill (fr)
  "lex the next chunk of streamed file frame FR in place into [f-start .. f-start + f-cap), stopping cleanly
   at a logical newline once past +lex-chunk-soft+ tokens (or half of +sbuf-cap+ for disk-streamed files)
   so directives are never split across chunks and raw directive lines remain live in sbuf"
  (declare (type (unsigned-byte 32) fr))
  (let* ((f (pp f-fid fr)) (stream (if (file-stream-p f) 1 0)) (base (file-start f)) (end (pp f-end fr))
         (p (pp f-p fr)) (line (pp f-line fr)) (lstart (pp f-lstart fr)) (bol (pp f-bol fr))
         (space (pp f-space fr)) (builtin (pp f-builtin fr)) (dst0 (pp f-start fr)) (cap (pp f-cap fr))
         (soft (if (> cap 16384) (- cap 16384) cap)) (cnt 0) (spos 0) (send 0) (sstop 0) (smargin 0))
    (declare (type (unsigned-byte 32) f base end p line lstart dst0 cap soft cnt spos send sstop smargin)
             (type (unsigned-byte 8) stream bol space builtin))
    (when (= stream 1)
      (stream-fill p)
      (setq end (tx ssize) spos (tx spos) send (+ spos (tx slen))
            sstop (+ spos (floor +sbuf-cap+ 2))
            smargin (min 4096 (floor +sbuf-cap+ 8))))
    (macrolet ((raw (idx) `(if (= stream 1) (tx sbuf (- ,idx spos)) (tx text ,idx)))
               (ch (k) `(if (= stream 1)
                            (if (< (+ p ,k) send) (tx sbuf (- (+ p ,k) spos)) 0)
                            (if (< (+ p ,k) end) (tx text (+ p ,k)) 0))))
      (loop while (and (< p end) (< cnt cap)
                       (not (and (= bol 1) (>= cnt soft)))
                       (not (and (= stream 1) (= bol 1) (>= p sstop)))
                       (not (and (= stream 1) (= (tx seof) 0) (> cnt 0) (>= (+ p smargin) send)))
                       (not (pp-stopped)))
            do (let ((c (ch 0)))
                 (declare (type (unsigned-byte 32) c))
                 (cond
                   ((= c 10) (setq p (+ p 1) line (+ line 1) lstart p bol 1 space 0))
                   ((and (= c 92) (= (ch 1) 10)) (setq p (+ p 2) line (+ line 1) lstart p))
                   ((and (= c 92) (= (ch 1) 13) (= (ch 2) 10))
                    (setq p (+ p 3) line (+ line 1) lstart p))
                   ((c-space-p c) (setq p (+ p 1) space 1))
                   ((and (= c 47) (= (ch 1) 47))
                    (loop while (and (< p end) (/= (ch 0) 10))
                          do (cond ((and (= (ch 0) 92) (= (ch 1) 10))
                                    (setq p (+ p 2) line (+ line 1) lstart p))
                                   ((and (= (ch 0) 92) (= (ch 1) 13) (= (ch 2) 10))
                                    (setq p (+ p 3) line (+ line 1) lstart p))
                                   (t (setq p (+ p 1)))))
                    (setq space 1))
                   ((and (= c 47) (= (ch 1) 42))
                    (setq p (+ p 2))
                    (loop while (and (< p end) (not (and (= (ch 0) 42) (= (ch 1) 47))))
                          do (when (= (ch 0) 10) (setq line (+ line 1) lstart (+ p 1)))
                             (setq p (+ p 1)))
                    (when (< p end) (setq p (+ p 2)))
                    (setq space 1))
                   (t
                    (let ((st p) (kind +ck-punct+) (i (+ dst0 cnt)))
                      (declare (type (unsigned-byte 32) st kind i))
                      (setq cnt (+ cnt 1))
                      (setf (tk kind i) 0 (tk fl i) 0 (tk file i) 0 (tk off i) 0 (tk len i) 0
                            (tk line i) 0 (tk col i) 0 (tk sym i) 0)
                      (when (< i +t0+) (setf (tk o0 i) 0 (tk grp i) 0))
                      (setf (tk file i) f (tk off i) (- p base) (tk line i) line (tk col i) (min 65535 (+ (- p lstart) 1))
                            (tk fl i) (logior (if (= bol 1) +ctf-bol+ 0) (if (= space 1) +ctf-space+ 0)
                                              (if (= builtin 1) +ctf-builtin+ 0)))
                      (let ((quoted (or (and (or (= c 76) (= c 117) (= c 85)) (or (= (ch 1) 39) (= (ch 1) 34)))
                                        (and (= c 117) (= (ch 1) 56) (or (= (ch 2) 39) (= (ch 2) 34))))))
                        (cond
                          ((and (or (c-alpha-p c) (= c 95)) (not quoted))
                           (loop while (or (c-alnum-p (ch 0)) (= (ch 0) 95) (= (ch 0) 36)) do (setq p (+ p 1)))
                           (setq kind +ck-id+))
                          ((and (not quoted) (or (c-digit-p c) (and (= c 46) (c-digit-p (ch 1)))))
                           (setq p (+ p 1))
                           (loop
                             (let ((d (ch 0)) (prev (raw (- p 1))))
                               (declare (type (unsigned-byte 32) d prev))
                               (cond ((and (or (= d 43) (= d 45))
                                           (or (= prev 101) (= prev 69) (= prev 112) (= prev 80)))
                                      (setq p (+ p 1)))
                                     ((or (c-alnum-p d) (= d 46) (= d 95)) (setq p (+ p 1)))
                                     ((and (= d 39) (or (c-alnum-p (ch 1)) (= (ch 1) 95)))
                                      (setq p (+ p 2))
                                      (unit-c23))
                                     (t (return)))))
                           (setq kind +ck-num+))
                          ((or quoted (= c 39) (= c 34))
                           (when (and (= (ch 0) 117) (= (ch 1) 56)) (unit-c23))
                           (loop while (and (/= (ch 0) 39) (/= (ch 0) 34)) do (setq p (+ p 1)))
                           (let ((q (ch 0)))
                             (declare (type (unsigned-byte 32) q))
                             (setq p (+ p 1))
                             (loop while (and (< p end) (/= (ch 0) q) (/= (ch 0) 10))
                                   do (when (and (= (ch 0) 92) (/= (ch 1) 0)) (setq p (+ p 1)))
                                      (setq p (+ p 1)))
                             (when (and (< p end) (= (ch 0) q)) (setq p (+ p 1)))
                             (setq kind (if (= q 34) +ck-str+ +ck-char+))))
                          (t (let ((n (if (= stream 1) (punct-len-sbuf p send spos) (punct-len base p end))))
                               (declare (type (unsigned-byte 32) n))
                               (setq p (+ p (if (= n 0) 1 n)) kind +ck-punct+)))))
                      (cxx-more p end st c kind line lstart)
                      (setf (tk kind i) kind (tk len i) (- p st))
                      (let ((s (tx nscr)))
                        (declare (type (unsigned-byte 32) s))
                        (dotimes (k (- p st)) (scr-byte (raw (+ st k))))
                        (setf (tk sym i) (sym-intern-scr s (- p st))
                              (tx nscr) s)
                        (when (< i +t0+) (setf (tk o0 i) (tk line i))))
                      (setq bol 0 space 0)))))))
    (when (= stream 1)
      (setf (pp f-end fr) end))
    (setf (pp f-n fr) cnt (pp f-i fr) 0 (pp f-p fr) p (pp f-line fr) line (pp f-lstart fr) lstart
          (pp f-bol fr) bol (pp f-space fr) space)))

(defun lex-file (f reg)
  "the tokens of the unit's file F at the top of region REG (pp.c's lex_file) -> their first place"
  (declare (type (unsigned-byte 32) f reg))
  (let* ((base (file-start f)) (end (+ base (file-len f))) (p base) (first (case reg (0 (tk atop)) (t (tk btop))))
         (line 1) (lstart base) (bol 1) (space 0))
    (declare (type (unsigned-byte 32) base end p first line lstart) (type (unsigned-byte 8) bol space))
    (macrolet ((ch (k) `(if (< (+ p ,k) end) (tx text (+ p ,k)) 0)))
      (loop while (and (< p end) (not (pp-stopped)))
            do (let ((c (ch 0)))
                 (declare (type (unsigned-byte 32) c))
                 (cond
                   ((= c 10) (setq p (+ p 1) line (+ line 1) lstart p bol 1 space 0))
                   ((and (= c 92) (= (ch 1) 10)) (setq p (+ p 2) line (+ line 1) lstart p))
                   ((and (= c 92) (= (ch 1) 13) (= (ch 2) 10)) (setq p (+ p 3) line (+ line 1) lstart p))
                   ((c-space-p c) (setq p (+ p 1) space 1))
                   ((and (= c 47) (= (ch 1) 47))
                    ;; a // comment continues across a spliced line (translation phase 2 is first)
                    (loop while (and (< p end) (/= (ch 0) 10))
                          do (cond ((and (= (ch 0) 92) (= (ch 1) 10)) (setq p (+ p 2) line (+ line 1) lstart p))
                                   ((and (= (ch 0) 92) (= (ch 1) 13) (= (ch 2) 10))
                                    (setq p (+ p 3) line (+ line 1) lstart p))
                                   (t (setq p (+ p 1)))))
                    (setq space 1))
                   ((and (= c 47) (= (ch 1) 42))
                    (setq p (+ p 2))
                    (loop while (and (< p end) (not (and (= (ch 0) 42) (= (ch 1) 47))))
                          do (when (= (ch 0) 10) (setq line (+ line 1) lstart (+ p 1)))
                             (setq p (+ p 1)))
                    (when (< p end) (setq p (+ p 2)))
                    (setq space 1))
                   (t
                    (let ((st p) (kind +ck-punct+) (i (tk-new reg)))
                      (declare (type (unsigned-byte 32) st kind i))
                      (setf (tk file i) f (tk off i) (- p base) (tk line i) line (tk col i) (min 65535 (+ (- p lstart) 1))
                            (tk fl i) (logior (if (= bol 1) +ctf-bol+ 0) (if (= space 1) +ctf-space+ 0)))
                      (let ((quoted (or (and (or (= c 76) (= c 117) (= c 85)) (or (= (ch 1) 39) (= (ch 1) 34)))
                                        (and (= c 117) (= (ch 1) 56) (or (= (ch 2) 39) (= (ch 2) 34))))))
                        (cond
                          ((and (or (c-alpha-p c) (= c 95)) (not quoted))
                           (loop while (or (c-alnum-p (ch 0)) (= (ch 0) 95) (= (ch 0) 36)) do (setq p (+ p 1)))
                           (setq kind +ck-id+))
                          ((and (not quoted) (or (c-digit-p c) (and (= c 46) (c-digit-p (ch 1)))))
                           (setq p (+ p 1))
                           (loop
                             (let ((d (ch 0)) (prev (tx text (- p 1))))
                               (declare (type (unsigned-byte 32) d prev))
                               (cond ((and (or (= d 43) (= d 45))
                                           (or (= prev 101) (= prev 69) (= prev 112) (= prev 80)))
                                      (setq p (+ p 1)))
                                     ((or (c-alnum-p d) (= d 46) (= d 95)) (setq p (+ p 1)))
                                     ((and (= d 39) (or (c-alnum-p (ch 1)) (= (ch 1) 95)))
                                      ;; a digit separator (C23)
                                      (setq p (+ p 2))
                                      (unit-c23))
                                     (t (return)))))
                           (setq kind +ck-num+))
                          ((or quoted (= c 39) (= c 34))
                           (when (and (= (ch 0) 117) (= (ch 1) 56)) (unit-c23))
                           (loop while (and (/= (ch 0) 39) (/= (ch 0) 34)) do (setq p (+ p 1)))
                           (let ((q (ch 0)))
                             (declare (type (unsigned-byte 32) q))
                             (setq p (+ p 1))
                             (loop while (and (< p end) (/= (ch 0) q) (/= (ch 0) 10))
                                   do (when (and (= (ch 0) 92) (/= (ch 1) 0)) (setq p (+ p 1)))
                                      (setq p (+ p 1)))
                             (when (and (< p end) (= (ch 0) q)) (setq p (+ p 1)))
                             (setq kind (if (= q 34) +ck-str+ +ck-char+))))
                          (t (let ((n (punct-len base p end)))
                               (declare (type (unsigned-byte 32) n))
                               ;; a stray character: its own token
                               (setq p (+ p (if (= n 0) 1 n)) kind +ck-punct+)))))
                      (cxx-more p end st c kind line lstart)
                      (setf (tk kind i) kind (tk len i) (- p st))
                      (let ((s (tx nscr)))
                        (declare (type (unsigned-byte 32) s))
                        (dotimes (k (- p st)) (scr-byte (tx text (+ st k))))
                        (setf (tk sym i) (sym-intern-scr s (- p st))
                              (tx nscr) s)
                        (when (< i +t0+) (setf (tk o0 i) (tk line i))))
                      (setq bol 0 space 0)))))))
    first))

;;; ---- macros ------------------------------------------------------------------------------------------

(defun mac-slot (name)
  (declare (type (unsigned-byte 32) name))
  (logand (ldb (byte 32 0) (* name 2654435761)) (- +macro-ht+ 1)))

(defun mac-find (name)
  "the macro NAME + 1, 0 for none or one #undef'd (pp.c's mac_find)"
  (declare (type (unsigned-byte 32) name))
  (let ((j (mac-slot name)) (r 0) (done 0))
    (declare (type (unsigned-byte 32) j r) (type (unsigned-byte 8) done))
    (loop while (and (= done 0) (/= (pp mac-ht j) 0))
          do (let ((m (- (pp mac-ht j) 1)))
               (declare (type (unsigned-byte 32) m))
               (if (= (pp mac-name m) name)
                   (setq done 1 r (if (= (pp mac-undef m) 1) 0 (+ m 1)))
                   (setq j (logand (+ j 1) (- +macro-ht+ 1))))))
    r))

(defun mac-new (name)
  "the macro NAME, new or defined before (#undef'd or not), with nothing in it -> its index (pp.c's mac_new)"
  (declare (type (unsigned-byte 32) name))
  (let ((j (mac-slot name)) (r #xFFFFFFFF))
    (declare (type (unsigned-byte 32) j r))
    (loop while (and (= r #xFFFFFFFF) (/= (pp mac-ht j) 0))
          do (if (= (pp mac-name (- (pp mac-ht j) 1)) name)
                 (setq r (- (pp mac-ht j) 1))
                 (setq j (logand (+ j 1) (- +macro-ht+ 1)))))
    (when (= r #xFFFFFFFF)
      (cond ((>= (pp nm) +macros-cap+) (xcc-full +full-macros+) (setq r 0))
            (t (setq r (pp nm))
               (setf (pp nm) (+ r 1) (pp mac-ht j) (+ r 1)))))
    (setf (pp mac-name r) name (pp mac-fn r) 0 (pp mac-variadic r) 0 (pp mac-nparam r) 0 (pp mac-active r) 0
          (pp mac-undef r) 0 (pp mac-body r) (tk mtop) (pp mac-nbody r) 0)
    r))

(defun mac-push (m src)
  "a copy of token SRC at the end of macro M's body (its body is at the top of region M)"
  (declare (type (unsigned-byte 32) m src))
  (tk-push +reg-m+ src)
  (setf (pp mac-nbody m) (+ (pp mac-nbody m) 1)))

(defun unit-c23 ()
  "the text uses C23 (cf_unit's c23: the host cc is asked for it)"
  (setf (pp c23) 1))

;;; ---- synthetic tokens -----------------------------------------------------------------------------

(defun synth (dst like off n)
  "token DST: LIKE's fields with the scratch's N bytes at OFF as its text, a new piece of the synthetic
   file (pp.c's synth, LIKE and DST may be one token)"
  (declare (type (unsigned-byte 32) dst like off n))
  (tk-copy dst like)
  (let* ((id (sym-intern-scr off n))
         (had (if (< id +names-cap+) (tx syn-at id) 0))
         (at (if (and (> had 0) (>= (- had 1) (tx syn-base))) (- had 1) (tx nsyn))))
    (declare (type (unsigned-byte 32) id had at))
    (cond ((< at (tx nsyn)))            ; the same text is a piece of this unit already
          ((> (+ at n 1) +syn-cap+) (xcc-full +full-syn+))
          (t (dotimes (k n) (setf (tx syn (+ at k)) (tx scr (+ off k))))
             (setf (tx syn (+ at n)) 0 (tx nsyn) (+ at n 1))
             (when (< id +names-cap+) (setf (tx syn-at id) (+ at 1)))))
    (setf (tk file dst) (pp synfile) (tk off dst) (- at (tx syn-base)) (tk len dst) n
          (tk sym dst) id)
    (let ((c (if (> n 0) (tx scr off) 0)))
      (declare (type (unsigned-byte 32) c))
      (setf (tk kind dst)
            (cond ((and (> n 0) (or (c-alpha-p c) (= c 95))) +ck-id+)
                  ((and (> n 0) (or (c-digit-p c) (and (= c 46) (> n 1)))) +ck-num+)
                  ((and (> n 0) (= c 34)) +ck-str+)
                  ((and (> n 0) (= c 39)) +ck-char+)
                  (t +ck-punct+))))))

(defmacro synth-lit (dst like text)
  "token DST: LIKE's with the literal TEXT"
  `(let ((s (tx nscr)))
     (declare (type (unsigned-byte 32) s))
     (scr-lit ,text)
     (synth ,dst ,like s ,(length text))
     (setf (tx nscr) s)))

;;; ---- dynamic macros ----------------------------------------------------------------------------------

(defun dyn-macro (i reg)
  "__LINE__ or __FILE__ at token I: their token at the top of region REG -> 1, or 0 for another token
   (pp.c's dyn_macro). Out of a macro expansion, the line and file of the invocation."
  (declare (type (unsigned-byte 32) i reg))
  (if (or (/= (tk kind i) +ck-id+) (and (/= (tk sym i) (pp s-curline)) (/= (tk sym i) (pp s-curfile))))
      0
      (let* ((invoked (and (< i +t0+) (/= (logand (tk fl i) +ctf-macro+) 0) (/= (tk grp i) 0) (/= (tk o0 i) 0)))
             (fi (if invoked 0 (tk file i)))
             (delta (pp lm-delta fi))
             (s (tx nscr)))
        (declare (type (unsigned-byte 32) fi s) (type (signed-byte 64) delta))
        (if (= (tk sym i) (pp s-curline))
            (scr-udec (ldb (byte 32 0) (+ (if invoked (tk o0 i) (tk line i)) delta)))
            ;; "\"%s\"" in pp.c's buffer of 512 bytes: 511 at most, the closing quote cut too
            (let ((n (if (= (pp lm-has fi) 1) (pp lm-nlen fi) (file-nlen fi))))
              (declare (type (unsigned-byte 32) n))
              (scr-byte 34)
              (dotimes (k (min n 510))
                (scr-byte (if (= (pp lm-has fi) 1) (tx fnb (+ (pp lm-nstart fi) k)) (file-nbyte fi k))))
              (when (<= n 509) (scr-byte 34))))
        (let ((d (tk-new reg)))
          (declare (type (unsigned-byte 32) d))
          (synth d i s (- (tx nscr) s)))
        (setf (tx nscr) s)
        1)))

;;; ---- the readers --------------------------------------------------------------------------------------

(defun rd-push (rb start n m file)
  "a frame of N tokens from START on the reader whose first frame is RB; M the macro + 1 that it expands
   (0: none), active until the frame ends (pp.c's rd_push)"
  (declare (type (unsigned-byte 32) rb start n m file))
  (cond ((= (- (pp nf) rb) 256) (pp-error #xFFFFFFFF "macro expansion too deep"))
        ((>= (pp nf) +frames-cap+) (xcc-full +full-frames+))
        (t (let ((f (pp nf)))
             (declare (type (unsigned-byte 32) f))
             (setf (pp f-start f) start (pp f-n f) n (pp f-i f) 0 (pp f-m f) m (pp f-file f) file
                   (pp f-cap f) 0 (pp f-fid f) 0 (pp f-p f) 0 (pp f-end f) 0
                   (pp f-line f) 1 (pp f-lstart f) 0 (pp f-bol f) 1 (pp f-space f) 0 (pp f-builtin f) 0
                   (pp nf) (+ f 1))
             (when (/= m 0) (setf (pp mac-active (- m 1)) 1))))))

(defun rd-push-file (rb fid builtin)
  "push a file frame for unit file FID onto reader RB; small files lex whole into region A, large files
   (> +lex-chunk-soft+ bytes) reserve a fixed +lex-chunk-cap+ window in region A and stream chunk by chunk"
  (declare (type (unsigned-byte 32) rb fid builtin))
  (let ((flen (file-len fid)))
    (declare (type (unsigned-byte 32) flen))
    (cond
      ((and (not (file-stream-p fid)) (<= flen +lex-chunk-soft+))
       (let* ((raw (lex-file fid +reg-a+)) (nraw (- (tk atop) raw)))
         (declare (type (unsigned-byte 32) raw nraw))
         (when (= builtin 1)
           (loop for i from raw below (+ raw nraw) do (setf (tk fl i) (logior (tk fl i) +ctf-builtin+))))
         (rd-push rb raw nraw 0 1)))
      ((> (+ (tk atop) +lex-chunk-cap+) +b0+)
       (when (= (tx full) 0) (setf (tk full-region) +reg-a+))
       (xcc-full +full-tokens+))
      (t
       (let ((raw (tk atop)) (base (file-start fid)) (fr (pp nf)))
         (declare (type (unsigned-byte 32) raw base fr))
         (setf (tk atop) (+ raw +lex-chunk-cap+))
         (rd-push rb raw 0 0 1)
         (when (not (pp-stopped))
           (setf (pp f-cap fr) +lex-chunk-cap+ (pp f-fid fr) fid (pp f-p fr) base (pp f-end fr) (+ base flen)
                 (pp f-line fr) 1 (pp f-lstart fr) base (pp f-bol fr) 1 (pp f-space fr) 0 (pp f-builtin fr) builtin)
           (lex-file-refill fr)))))))

(defun rd-pop ()
  (let ((f (- (pp nf) 1)))
    (declare (type (unsigned-byte 32) f))
    (when (/= (pp f-m f) 0) (setf (pp mac-active (- (pp f-m f) 1)) 0))
    (setf (pp nf) f)))

(defun rd-peek (rb)
  "the next token of the reader RB, its finished expansion frames popped (not its file frames), or
   #xFFFFFFFF (pp.c's rd_peek)"
  (declare (type (unsigned-byte 32) rb))
  (let ((r #xFFFFFFFF) (done 0))
    (declare (type (unsigned-byte 32) r) (type (unsigned-byte 8) done))
    (loop while (and (= done 0) (> (pp nf) rb))
          do (let ((f (- (pp nf) 1)))
               (declare (type (unsigned-byte 32) f))
               (cond ((< (pp f-i f) (pp f-n f)) (setq r (+ (pp f-start f) (pp f-i f)) done 1))
                     ((and (= (pp f-file f) 1) (< (pp f-p f) (pp f-end f)))
                      (lex-file-refill f)
                      (cond ((< (pp f-i f) (pp f-n f)) (setq r (+ (pp f-start f) (pp f-i f)) done 1))
                            ((or (pp-stopped) (>= (pp f-p f) (pp f-end f))) (setq done 1))))
                     ((= (pp f-file f) 1) (setq done 1))
                     (t (rd-pop)))))
    r))

(defun rd-next ()
  "past the token the top frame is at"
  (let ((f (- (pp nf) 1)))
    (declare (type (unsigned-byte 32) f))
    (setf (pp f-i f) (+ (pp f-i f) 1))))

(defun rd-infile (rb)
  (declare (type (unsigned-byte 32) rb))
  (and (> (pp nf) rb) (= (pp f-file (- (pp nf) 1)) 1)))

(defun a-release (rb amark)
  "region A given back above what the reader RB still reads (pp.c frees a frame's tokens as it pops): at
   the top of a reader's loop, nothing above AMARK (the top when the reader began) is live but the tokens
   of its frames, and the frames are in A in their order, the top one highest"
  (declare (type (unsigned-byte 32) rb amark))
  (let ((e amark))
    (declare (type (unsigned-byte 32) e))
    ;; the finished expansions popped first, as the next peek pops them
    (rd-peek rb)
    (when (> (pp nf) rb)
      (let* ((f (- (pp nf) 1)) (s (pp f-start f)) (span (max (pp f-n f) (pp f-cap f))) (end (+ s span)))
        (declare (type (unsigned-byte 32) f s span end))
        (when (and (< s +b0+) (> end e)) (setq e end))))
    (when (< e (tk atop)) (setf (tk atop) e))))

;;; ---- expansion -----------------------------------------------------------------------------------------

(defun stringize (dst start n like)
  "token DST: the N raw argument tokens from START as a string literal, LIKE's fields (pp.c's stringize)"
  (declare (type (unsigned-byte 32) dst start n like))
  (let ((s (tx nscr)))
    (declare (type (unsigned-byte 32) s))
    (scr-byte 34)
    (dotimes (i n)
      (let ((t1 (+ start i)))
        (declare (type (unsigned-byte 32) t1))
        (when (and (> i 0) (/= (logand (tk fl t1) +ctf-space+) 0)) (scr-byte 32))
        (dotimes (k (tk len t1))
          (let ((c (tb t1 k)))
            (declare (type (unsigned-byte 32) c))
            (when (and (or (= (tk kind t1) +ck-str+) (= (tk kind t1) +ck-char+)) (or (= c 34) (= c 92)))
              (scr-byte 92))
            (scr-byte c)))))
    (scr-byte 34)
    (synth dst like s (- (tx nscr) s))
    (setf (tx nscr) s)))

(defun body-push (src)
  "a copy of token SRC at the top of region A, the body being made"
  (declare (type (unsigned-byte 32) src))
  (tk-push +reg-a+ src))

(defun expand-macro (rb m nt0)
  "expand macro M (an index) whose name is token NT0; for a function-like macro the reader RB is at the
   '(' (already seen). The replacement goes on the reader as a new frame (pp.c's expand_macro)."
  (declare (type (unsigned-byte 32) rb m nt0))
  (let* ((nt (tk-push +reg-a+ nt0))
         (argstart (make-array 34 :element-type '(unsigned-byte 32) :initial-element 0))
         (nargs 0) (grp 0) (o0 0) (body 0) (fnm (pp mac-fn m)) (np (pp mac-nparam m))
         (var (pp mac-variadic m)))
    (declare (type (unsigned-byte 32) nt nargs grp o0 body np) (type (unsigned-byte 8) fnm var))
    (cond ((and (< nt +t0+) (/= (tk grp nt) 0)) (setq grp (tk grp nt) o0 (tk o0 nt)))
          (t (setq grp (if (= (tk file nt) 0) 1 0) o0 (tk line nt))))
    (when (= fnm 1)
      ;; the arguments: each a range of region A, argument K from ARGSTART[K] to ARGSTART[K+1]
      (let ((depth 0) (more 1))
        (declare (type (signed-byte 32) depth) (type (unsigned-byte 8) more))
        (rd-peek rb) (rd-next)                       ; the '('
        (setf (aref argstart 0) (tk atop))
        (loop while (= more 1)
              do (let ((t1 (rd-peek rb)))
                   (declare (type (unsigned-byte 32) t1))
                   (cond
                     ((= t1 #xFFFFFFFF)
                      (pp-error nt "unterminated call of macro " (:name (pp mac-name m)))
                      (setq more 0))
                     (t
                      (rd-next)
                      (let ((sym (tk sym t1)) (take 1))
                        (declare (type (unsigned-byte 32) sym) (type (unsigned-byte 8) take))
                        (cond ((= sym (pp s-lp)) (setq depth (+ depth 1)))
                              ((= sym (pp s-rp))
                               (if (= depth 0)
                                   (setq more 0 take 0)
                                   (setq depth (- depth 1))))
                              ((and (= sym (pp s-comma)) (= depth 0)
                                    (not (and (= var 1) (>= (+ nargs 1) np))))
                               (when (< nargs 32)
                                 (setq nargs (+ nargs 1))
                                 (setf (aref argstart nargs) (tk atop)))
                               (setq take 0)))
                        (when (= take 1)
                          (body-push t1))))))))
      (setq nargs (+ nargs 1))
      (setf (aref argstart nargs) (tk atop))
      (when (and (= np 0) (= nargs 1) (= (aref argstart 1) (aref argstart 0)))
        (setq nargs 0))
      (when (and (/= nargs np) (not (and (= var 1) (= (+ nargs 1) np))))
        (pp-error nt "macro " (:name (pp mac-name m)) ": wrong number of arguments")))
    ;; substitute: the body at the top of region A
    (setq body (tk atop))
    (let ((mb (pp mac-body m)) (mn (pp mac-nbody m)) (i 0))
      (declare (type (unsigned-byte 32) mb mn i))
      (loop while (< i mn)
            do (let ((bt (+ mb i)) (pk #xFFFFFFFF) (handled 0))
                 (declare (type (unsigned-byte 32) bt pk) (type (unsigned-byte 8) handled))
                 (when (and (= fnm 1) (= (tk sym bt) (pp s-hash)) (< (+ i 1) mn))
                   (dotimes (k np) (when (= (pp mac-param (+ (* m 32) k)) (tk sym (+ bt 1))) (setq pk k)))
                   (when (/= pk #xFFFFFFFF)
                     (let ((like (body-push bt)))
                       (declare (type (unsigned-byte 32) like))
                       (setf (tk fl like) (logior (logand (tk fl bt) +ctf-space+) +ctf-macro+))
                       (let ((pn (if (< pk nargs) (- (aref argstart (+ pk 1)) (aref argstart pk)) 0)))
                         (declare (type (unsigned-byte 32) pn))
                         (stringize like (aref argstart pk) pn like)))
                     (setq i (+ i 2) handled 1)))
                 (when (= handled 0)
                   (setq pk #xFFFFFFFF)
                   (when (and (= fnm 1) (= (tk kind bt) +ck-id+))
                     (dotimes (k np) (when (= (pp mac-param (+ (* m 32) k)) (tk sym bt)) (setq pk k))))
                   (if (/= pk #xFFFFFFFF)
                       (let* ((raw (or (and (> i 0) (= (tk sym (- bt 1)) (pp s-hashhash)))
                                       (and (< (+ i 1) mn) (= (tk sym (+ bt 1)) (pp s-hashhash)))))
                              (as (if (< pk nargs) (aref argstart pk) 0))
                              (an (if (< pk nargs) (- (aref argstart (+ pk 1)) as) 0))
                              (j0 (tk atop))
                              (tfl (logior (logand (tk fl bt) +ctf-space+) +ctf-macro+)))
                         (declare (type (unsigned-byte 32) as an j0 tfl))
                         (if raw
                             (dotimes (j an) (body-push (+ as j)))
                             (let ((bmark (tk btop)))
                               (declare (type (unsigned-byte 32) bmark))
                               (expand-into as an)
                               (dotimes (j (- (tk btop) bmark)) (body-push (+ bmark j)))
                               (setf (tk btop) bmark)))
                         (loop for j from j0 below (tk atop)
                               do (setf (tk fl j) (logior (tk fl j) +ctf-macro+)))
                         (when (< j0 (tk atop))
                           (setf (tk fl j0) (logior (logand (tk fl j0) (logxor #xFF +ctf-space+))
                                                    (logand tfl +ctf-space+))))
                         (when (and raw (= an 0))
                           ;; a placemarker: an empty token
                           (let ((e (body-push bt)))
                             (declare (type (unsigned-byte 32) e))
                             (setf (tk fl e) tfl)
                             (let ((s (tx nscr))) (synth e e s 0))))
                         (setq i (+ i 1)))
                       (let ((c (body-push bt)))
                         (declare (type (unsigned-byte 32) c))
                         (setf (tk fl c) (logior (logand (tk fl bt) +ctf-space+) +ctf-macro+))
                         (setq i (+ i 1))))))))
    ;; ##
    (let ((i 0))
      (declare (type (unsigned-byte 32) i))
      (loop while (< i (- (tk atop) body))
            do (let ((b (+ body i)) (n (- (tk atop) body)))
                 (declare (type (unsigned-byte 32) b n))
                 (if (and (= (tk sym b) (pp s-hashhash)) (> i 0) (< (+ i 1) n)
                          (/= (tk file b) (+ (pp synfile) 1)))
                     (let ((s (tx nscr)))
                       (declare (type (unsigned-byte 32) s))
                       (scr-tok (- b 1)) (scr-tok (+ b 1))
                       (synth (- b 1) (- b 1) s (- (tx nscr) s))
                       (setf (tx nscr) s)
                       (loop for j from b below (- (+ body n) 2) do (tk-copy j (+ j 2)))
                       ;; pp.c's i-- then i++: the same place, now the token after the paste
                       (setf (tk atop) (- (tk atop) 2)))
                     (setq i (+ i 1))))))
    ;; the placemarkers dropped
    (let ((j body))
      (declare (type (unsigned-byte 32) j))
      (loop for i from body below (tk atop)
            do (when (or (/= (tk len i) 0) (/= (tk kind i) +ck-punct+) (/= (tk file i) (pp synfile)))
                 (tk-copy j i)
                 (setq j (+ j 1))))
      (setf (tk atop) j))
    (loop for i from body below (tk atop)
          do (when (< i +t0+) (setf (tk grp i) grp (tk o0 i) o0))
             (setf (tk fl i) (logior (tk fl i) +ctf-macro+)))
    (when (< body (tk atop))
      (setf (tk fl body) (logior (logand (tk fl body) (logxor #xFF +ctf-space+)) (logand (tk fl nt) +ctf-space+))))
    (rd-push rb body (- (tk atop) body) (+ m 1) 0)))

(defun expand-into (start n)
  "the N tokens from START macro-expanded in isolation (an argument, a #if line), at the top of region B
   (pp.c's expand_into)"
  (declare (type (unsigned-byte 32) start n))
  (let ((rb (pp nf)) (amark (tk atop)) (more 1))
    (declare (type (unsigned-byte 32) rb amark) (type (unsigned-byte 8) more))
    (rd-push rb start n 0 1)
    (loop while (= more 1)
          do (a-release rb amark)
             (let ((t1 (rd-peek rb)))
               (declare (type (unsigned-byte 32) t1))
               (cond
                 ((= t1 #xFFFFFFFF)
                  ;; the base frame is a "file": pop it at its end
                  (when (<= (- (pp nf) rb) 1) (setq more 0)))
                 ((pp-stopped) (setq more 0))
                 (t
                  (rd-next)
                  (when (= (dyn-macro t1 +reg-b+) 0)
                    (let ((m (if (= (tk kind t1) +ck-id+) (mac-find (tk sym t1)) 0)))
                      (declare (type (unsigned-byte 32) m))
                      (if (and (/= m 0) (= (pp mac-active (- m 1)) 0))
                          (let* ((t1 (if (= (pp mac-fn (- m 1)) 1) (tk-push +reg-a+ t1) t1))
                                 (q (if (= (pp mac-fn (- m 1)) 1) (rd-peek rb) 0)))
                            (declare (type (unsigned-byte 32) t1 q))
                            (if (and (= (pp mac-fn (- m 1)) 1) (or (= q #xFFFFFFFF) (/= (tk sym q) (pp s-lp))))
                                (tk-push +reg-b+ t1)
                                (progn (expand-macro rb (- m 1) t1)
                                       (when (/= (pp err) 0) (setq more 0)))))
                          (tk-push +reg-b+ t1))))))))
    (loop while (> (pp nf) rb) do (rd-pop))
    (setf (tk atop) amark)))
