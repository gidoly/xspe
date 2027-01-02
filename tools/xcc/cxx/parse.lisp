;;;; parse.lisp - the C++ front end's entry: a unit to its tree, or why not
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The caller preprocesses the unit with xcc's preprocessor, (PP CXX) set (CXX-PREPROCESS), then calls
;;;; CXX-PARSE. A member function's body in a class is a complete-class context ([class.mem]): its tokens
;;;; are stepped over, and parsed when the outermost class is closed, in the scopes that were open there.

(in-package :xcc.cxx)

;;; ---- deferred bodies -----------------------------------------------------------------------------

(defconstant +def-cap+ 65536)
(defconstant +pool-cap+ (let ((s (build-setting "xcc-cxx-pool"))) (if s (parse-integer s) 262144)))
(defarray *def-pos* +def-cap+)
(defarray *def-node* +def-cap+)
(defarray *def-ss* +def-cap+)        ; the open scopes: *DEF-NSS* entries of *POOL* from here
(defarray *def-nss* +def-cap+)
(defarray *def-pscope* +def-cap+)
(defarray *pool* +pool-cap+)

(defun body-end (i)
  "past the function body that starts at token I with {, : or try; I when it has no such shape"
  (declare (type (unsigned-byte 32) i))
  (let ((j i) (try 0) (done 0) (ok 1))
    (declare (type (unsigned-byte 32) j try done ok))
    (when (= (tk j) +k-try+) (setq try 1 j (+ j 1)))
    (when (= (tk j) +k-colon+)
      ;; each mem-initializer: a name, maybe with template arguments, then ( ) or { }, then , or the body
      (setq j (+ j 1))
      (loop while (= done 0)
            do (let ((k (tk j)))
                 (declare (type (unsigned-byte 32) k))
                 (cond ((and (= k +k-lt+) (> (skip-angles j) 0)) (setq j (skip-angles j)))
                       ((and (= k +k-decltype+) (= (tk (+ j 1)) +k-lparen+)) (setq j (+ (match-of (+ j 1)) 1)))
                       ((or (= k +k-lparen+) (= k +k-lbrace+))
                        (setq j (+ (match-of j) 1))
                        (when (= (tk j) +k-ellipsis+) (setq j (+ j 1)))
                        (if (= (tk j) +k-comma+) (setq j (+ j 1)) (setq done 1)))
                       ((or (= k +k-semi+) (= k +k-eof+) (= k +k-rbrace+) (= k +k-rparen+)) (setq done 1 ok 0))
                       (t (setq j (+ j 1)))))))
    (if (and (= ok 1) (= (tk j) +k-lbrace+))
        (progn
          (setq j (+ (match-of j) 1))
          (when (= try 1)
            (loop while (and (= (tk j) +k-catch+) (= (tk (+ j 1)) +k-lparen+))
                  do (setq j (+ (match-of (+ j 1)) 1))
                     (when (= (tk j) +k-lbrace+) (setq j (+ (match-of j) 1)))))
          j)
        i)))

(defun defer-body ()
  "the first token of a member function's body has just been consumed: keep the place and step over it"
  (let* ((start (- *pos* 1)) (e (body-end start)) (d *ndef*) (at *npool*) (n *nss*))
    (declare (type (unsigned-byte 32) start e d at n))
    (cond ((= e start) (refuse +why-delims+))
          ((or (>= d +def-cap+) (> (+ at n) +pool-cap+)) (refuse +why-tree-full+))
          (t (setf (aref *def-pos* d) start (aref *def-node* d) 0 (aref *def-ss* d) at (aref *def-nss* d) n
                   (aref *def-pscope* d) (cxf +x-pscope+))
             (dotimes (i n) (setf (aref *pool* (+ at i)) (aref *ss* i)))
             (setq *npool* (+ at n) *ndef* (+ d 1) *pos* e)))))

(defun defer-close ()
  (n-deferred)
  (when (> *ndef* 0)
    (let ((node (top-node)) (d (- *ndef* 1)))
      (declare (type (unsigned-byte 32) node d))
      (setf (aref *def-node* d) node
            (aref *nd-op* node) d))))

(defvar *defbase* 0 "the first held body of the parse under way")
(declaim (type (unsigned-byte 32) *defbase*))

(defun parse-deferred (d)
  "the body D, in its scopes, as the child of its node"
  (declare (type (unsigned-byte 32) d))
  (let ((pos *pos*) (nss *nss*) (sp *sp*) (nmk *nmk*) (at (aref *def-ss* d)) (n (aref *def-nss* d))
        (ncls *ncls*) (node (aref *def-node* d)) (base *defbase*) (save *npool*) (ncx *ncx*) (nop *nop*))
    (declare (type (unsigned-byte 32) pos nss sp nmk at n ncls node base save ncx nop))
    ;; on the pool: a local class of the body holds back bodies of its own, and comes here again
    (if (> (+ save nss) +pool-cap+)
        (refuse +why-tree-full+)
        (progn (dotimes (i nss) (setf (aref *pool* (+ save i)) (aref *ss* i)))
               (setq *npool* (+ save nss))))
    (dotimes (i n) (setf (aref *ss* i) (aref *pool* (+ at i))))
    (setq *nss* n *pos* (aref *def-pos* d) *ncls* 0 *defbase* *ndef*)
    (cx-push 0)
    (setf (cxf +x-pscope+) (aref *def-pscope* d))
    (let ((ok (g-fn-body-now)))
      (declare (type (unsigned-byte 32) ok))
      (cond ((and (= ok 1) (> *sp* sp) (< *nlst* +node-cap+))
             (let ((body (top-node)) (f *nlst*))
               (declare (type (unsigned-byte 32) body f))
               (setf (aref *lst* f) body (aref *nd-first* node) f (aref *nd-n* node) 1
                     (aref *nd-t1* node) (aref *nd-t1* body))
               (setq *nlst* (+ f 1))))
            ((>= *nlst* +node-cap+)
             (refuse +why-tree-full+)
             (setq *dfail* 1))
            (t (setq *dfail* 1))))
    ;; a body that fails leaves what it opened: the parse outside goes on in its own context
    (setq *ncx* ncx *nop* nop)
    (setq *sp* sp *nmk* nmk *pos* pos *nss* nss *ncls* ncls *defbase* base *npool* save)
    (dotimes (i nss) (setf (aref *ss* i) (aref *pool* (+ save i))))))

(defvar *in-on-demand* 0 "1 while inside parse-body-on-demand")
(declaim (type (unsigned-byte 32) *in-on-demand*))

(defun class-done ()
  "after the outermost class: when not lazy, parse held bodies (reclaiming AST per body only in syntax-only cxxparse)"
  (when (and (= *lazy-bodies* 0) (= *ncls* 0) (> *ndef* *defbase*) (= *dfail* 0))
    (let ((n *ndef*) (i *defbase*))
      (declare (type (unsigned-byte 32) n i))
      (loop while (and (< i n) (= *dfail* 0))
            do (if (and (= *prune-ast* 1) (= *in-on-demand* 0))
                   (let ((nn0 *nnodes*) (nl0 *nlst*) (ncv0 *ncv*))
                     (declare (type (unsigned-byte 32) nn0 nl0 ncv0))
                     (parse-deferred i)
                     (setq *nnodes* nn0 *nlst* nl0 *ncv* ncv0)
                     (setf (aref *nd-n* (aref *def-node* i)) 0))
                   (parse-deferred i))
               (setq i (+ i 1)))
      (setq *ndef* *defbase*)
      (when (= *ndef* 0) (setq *npool* 0)))))

(defvar *lazy-parse-err* 0 "non-zero +CXX-REFUSED+/+CXX-SYNTAX+ when parse-body-on-demand fails")
(declaim (type (unsigned-byte 32) *lazy-parse-err*))

(defun parse-body-on-demand (body)
  "parse a lazy +N-DEFERRED+ function body on demand -> parsed +N-BODY+ node, or 0 on syntax error"
  (declare (type (unsigned-byte 32) body))
  (let ((d (aref *nd-op* body)) (save-lazy *lazy-bodies*) (save-df *dfail*) (save-od *in-on-demand*)
        (save-nck *nck*) (save-nundo *nundo*) (save-nsc *nscopes*) (save-nln *nlinks*))
    (declare (type (unsigned-byte 32) d save-lazy save-df save-od save-nck save-nundo save-nsc save-nln))
    (setq *lazy-bodies* 0 *in-on-demand* 1 *dfail* 0 *lazy-parse-err* 0 *nck* (+ save-nck 1))
    (parse-deferred d)
    ;; roll back parser name-table mutations made inside the function body's local scopes
    (undo-to save-nundo)
    (setq *nck* save-nck *nscopes* save-nsc *nlinks* save-nln *lazy-bodies* save-lazy *in-on-demand* save-od)
    (let ((res (if (and (= *dfail* 0) (= *why* 0) (> (aref *nd-n* body) 0)) (child body 0) 0)))
      (declare (type (unsigned-byte 32) res))
      (when (= res 0)
        (setq *lazy-parse-err*
              (cond ((/= *fatal* 0) (setq *why* *fatal*) +cxx-refused+)
                    ((and (/= *sticky* 0) (>= *sticky-tok* *fail-pos*))
                     (setq *why* *sticky* *why-tok* *sticky-tok*) +cxx-refused+)
                    ((/= *why* 0) +cxx-refused+)
                    (t +cxx-syntax+))))
      (setq *dfail* save-df)
      res)))

;;; the type names that GCC declares by itself
(defmacro predeclare-type (text &optional (bits '+nm-ty+))
  `(let ((s (xcc::tx xcc::nscr)))
     (declare (type (unsigned-byte 32) s))
     (xcc::scr-lit ,text)
     (declare-in +global+ (xcc::sym-intern-scr s ,(length text)) ,bits 0)
     (setf (xcc::tx xcc::nscr) s)))

(defun predeclare ()
  (predeclare-type "__int128_t")
  (predeclare-type "__uint128_t")
  (predeclare-type "__type_pack_element" (logior +nm-ty+ +nm-tmpl+))
  (predeclare-type "__make_integer_seq" (logior +nm-ty+ +nm-tmpl+))
  ;; C++17 [basic.stc.dynamic.general]/2: std::align_val_t is implicitly declared
  (let* ((s (xcc::tx xcc::nscr))
         (std-sym (progn (xcc::scr-lit "std") (prog1 (xcc::sym-intern-scr s 3) (setf (xcc::tx xcc::nscr) s))))
         (av-sym (progn (xcc::scr-lit "align_val_t") (prog1 (xcc::sym-intern-scr s 11) (setf (xcc::tx xcc::nscr) s))))
         (std-sc (scope-new +sc-namespace+ std-sym)))
    (declare (type (unsigned-byte 32) s std-sym av-sym std-sc))
    (setf (aref *sc-parent* std-sc) +global+)
    (declare-in +global+ std-sym +nm-ns+ std-sc)
    (declare-in std-sc av-sym +nm-ty+ 0)))

;;; ---- the entry -----------------------------------------------------------------------------------

(defconstant +cxx-ok+ 0)
(defconstant +cxx-refused+ 1 "*STICKY* or *WHY* says why, at token *WHY-TOK*")
(defconstant +cxx-syntax+ 2 "no rule takes token *FAIL-POS*: the expected set *FAIL-ID*")

(defvar *root* 0 "the unit's node after CXX-PARSE gave +CXX-OK+")
(defvar *cxx-tg* xcc::+host-target+ "active target index in xcc::*targets*, set by cxx-preprocess")
(declaim (type (unsigned-byte 32) *root* *cxx-tg*))

(defun parse-reset ()
  (setq *pos* 0 *nnodes* 1 *nlst* 0 *sp* 0 *nmk* 0 *ncv* 0 *ncx* 0 *nop* 0 *ndef* 0 *npool* 0 *ncls* 0 *nck* 0
        *resets* 0 *defbase* 0 *fatal* 0 *sticky* 0 *sticky-tok* 0 *fail-pos* 0 *fail-id* 0 *dfail* 0 *root* 0)
  (dotimes (k +cx-wide+) (setf (cxf k) 0))
  (names-reset)
  (predeclare)
  (setf (aref *nd-kind* 0) +n-none+ (aref *nd-n* 0) 0 (aref *nd-t0* 0) 0 (aref *nd-t1* 0) 0))

(defun cxx-parse (ntok)
  "parse the unit that CXX-PREPROCESS made, of NTOK tokens -> +CXX-OK+, +CXX-REFUSED+ or +CXX-SYNTAX+"
  (if (= *lex-streamed* 1)
      (setq *lex-streamed* 0)
      (progn (setq *why* 0 *why-tok* 0) (lex-unit ntok)))
  (if (/= *why* 0)
      (progn (setq *sticky* 0 *fatal* 0) +cxx-refused+)
      (progn
        (parse-reset)
        (let ((ok (g-unit)))
          (declare (type (unsigned-byte 32) ok))
          (cond ((/= *fatal* 0) (setq *why* *fatal*) +cxx-refused+)
                ((and (= ok 1) (= *why* 0) (= *dfail* 0)) (setq *root* (top-node)) +cxx-ok+)
                ((and (/= *sticky* 0) (>= *sticky-tok* *fail-pos*))
                 (setq *why* *sticky* *why-tok* *sticky-tok*)
                 +cxx-refused+)
                ((/= *why* 0) +cxx-refused+)
                (t +cxx-syntax+))))))

;;; ---- the preprocessor ----------------------------------------------------------------------------

(defvar *cxx-keep* 0 "1: the preprocessor's tokens stay for -E, and none are made into the parser's")
(declaim (type (unsigned-byte 32) *cxx-keep*))

(defun cxx-preprocess (nstart nlen tstart tlen tg)
  "the unit of the file named by NLEN bytes at NSTART (names of files), its text TLEN bytes at TSTART of
   xcc's text pool, for target TG: xcc's preprocessor in C++ -> the count of its tokens, 0 with a message
   in (XCC::PP XCC::PERR)"
  (declare (type (unsigned-byte 32) nstart nlen tstart tlen tg))
  (setq *cxx-tg* tg
        *fold-long-bits* (* 8 (xcc::tg-size-long tg)))
  (setf (xcc::pp xcc::cxx) 1)
  ;; -D before the unit: C++26's __cplusplus and feature-test macros, and no C version
  (macrolet ((emit-predefs (text)
               `(let ((at (xcc::tx xcc::ntext)))
                  (declare (type (unsigned-byte 32) at))
                  (when (> (+ at ,(1+ (length text)) (xcc::pp xcc::defs-len)) xcc::+text-cap+)
                    (xcc::xcc-full xcc::+full-text+)
                    (return-from cxx-preprocess 0))
                  (let ((n 0))
                    (declare (type (unsigned-byte 32) n))
                    ,@(loop for c across text
                            collect `(progn (setf (xcc::tx xcc::text (+ at n)) ,(char-code c))
                                            (setq n (+ n 1))))
                    ;; then the definitions of the command line, which the C units keep
                    (dotimes (i (xcc::pp xcc::defs-len))
                      (setf (xcc::tx xcc::text (+ at n)) (xcc::tx xcc::text (+ (xcc::pp xcc::defs-start) i))
                            n (+ n 1)))
                    (setf (xcc::tx xcc::text (+ at n)) 0 (xcc::tx xcc::ntext) (+ at n 1)
                          (xcc::pp xcc::defs-start) at (xcc::pp xcc::defs-len) n)))))
    (emit-predefs "#undef __STDC_VERSION__
#define __cplusplus 202400L
#define __GXX_WEAK__ 1
#define __STDCPP_DEFAULT_NEW_ALIGNMENT__ __BIGGEST_ALIGNMENT__
#define __STDCPP_THREADS__ 1
#ifdef __LP64__
#define __SIZEOF_INT128__ 16
#define __GLIBCXX_TYPE_INT_N_0 __int128
#define __GLIBCXX_BITSIZE_INT_N_0 128
#endif
#define __cpp_alias_templates 200704L
#define __cpp_aligned_new 201606L
#define __cpp_attributes 200809L
#define __cpp_auto_cast 202110L
#define __cpp_binary_literals 201304L
#define __cpp_capture_star_this 201603L
#define __cpp_char8_t 202207L
#define __cpp_concepts 201907L
#define __cpp_conditional_explicit 201806L
#define __cpp_consteval 201811L
#define __cpp_constexpr 201304L
#define __cpp_constexpr_dynamic_alloc 201907L
#define __cpp_constexpr_in_decltype 201711L
#define __cpp_constinit 201907L
#define __cpp_decltype 200707L
#define __cpp_decltype_auto 201304L
#define __cpp_deduction_guides 201907L
#define __cpp_delegating_constructors 200604L
#define __cpp_deleted_function 202403L
#define __cpp_designated_initializers 201707L
#define __cpp_digit_separators 201309L
#define __cpp_enumerator_attributes 201411L
#define __cpp_fold_expressions 201603L
#define __cpp_generic_lambdas 201707L
#define __cpp_guaranteed_copy_elision 201606L
#define __cpp_hex_float 201603L
#define __cpp_if_consteval 202106L
#define __cpp_if_constexpr 201606L
#define __cpp_impl_three_way_comparison 201907L
#define __cpp_implicit_move 202207L
#define __cpp_inheriting_constructors 201511L
#define __cpp_init_captures 201803L
#define __cpp_initializer_lists 200806L
#define __cpp_inline_variables 201606L
#define __cpp_lambdas 200907L
#define __cpp_namespace_attributes 201411L
#define __cpp_nested_namespace_definitions 201411L
#define __cpp_noexcept_function_type 201510L
#define __cpp_nontype_template_args 201911L
#define __cpp_nontype_template_parameter_auto 201606L
#define __cpp_nontype_template_parameter_class 201806L
#define __cpp_nsdmi 200809L
#define __cpp_pack_indexing 202311L
#define __cpp_placeholder_variables 202306L
#define __cpp_range_based_for 201603L
#define __cpp_raw_strings 200710L
#define __cpp_ref_qualifiers 200710L
#define __cpp_return_type_deduction 201304L
#define __cpp_rvalue_reference 200610L
#define __cpp_rvalue_references 200610L
#define __cpp_size_t_suffix 202011L
#define __cpp_static_assert 202306L
#define __cpp_static_call_operator 202207L
#define __cpp_structured_bindings 202411L
#define __cpp_template_auto 201606L
#define __cpp_template_template_args 201611L
#define __cpp_unicode_characters 201411L
#define __cpp_unicode_literals 200710L
#define __cpp_user_defined_literals 200809L
#define __cpp_using_enum 201907L
#define __cpp_variable_templates 201304L
#define __cpp_variadic_friend 202403L
#define __cpp_variadic_templates 200704L
"))
  (setq *lex-streamed* 0)
  (when (= *cxx-keep* 1) (return-from cxx-preprocess (xcc::cf-preprocess nstart nlen tstart tlen tg)))
  (if (= (xcc::cf-preprocess-begin nstart nlen tstart tlen tg) 0)
      0
      (progn
        (lex-unit-stream)
        (xcc::pp-stream-finish)
        (cond
          ((or (/= (xcc::pp xcc::err) 0) (/= (xcc::tx xcc::full) 0)) 0)
          ((> *ntk* 0) *ntk*)
          (t 1)))))

;;; ---- what the programs share -----------------------------------------------------------------------

(defun arg-read (i)
  "argument I's bytes after xcc's scratch -> its length"
  (declare (type (unsigned-byte 32) i))
  (let ((n (lib::host-arg i xcc::+io+ 4000)) (at (xcc::tx xcc::nscr)))
    (declare (type (signed-byte 32) n) (type (unsigned-byte 32) at))
    (if (< n 0)
        0
        (progn
          (dotimes (k n) (xcc::scr-byte (mem-read 8 (+ xcc::+io+ k))))
          (- (xcc::tx xcc::nscr) at)))))

(defun host-target ()
  "the host's default target index, derived from tools/xcc/targets.cmake (no ISA hardcoded)"
  xcc::+host-target+)

;;; ---- the report ----------------------------------------------------------------------------------

(defun tok-write (i)
  "the spelling of token I"
  (declare (type (unsigned-byte 32) i))
  (if (< i (- *ntk* 1))
      (let ((p (aref *tk-pp* i)))
        (declare (type (unsigned-byte 32) p))
        (cond ((joint i) (host-write-string ">"))
              ((and (> i 0) (joint (- i 1)))
               (host-write-string (if (= (tk i) +k-eq+) "=" ">")))
              ((>= p +tk-pp-packed+)
               (let ((s (logand p #xFFFFF)))
                 (declare (type (unsigned-byte 32) s))
                 (dotimes (k (xcc::tx xcc::nm-len s)) (host-write-char (xcc::name-byte s k)))))
              (t (dotimes (k (xcc::tk xcc::len p)) (host-write-char (xcc::tb p k))))))
      (host-write-string "<eof>")))

(defun place-write (i)
  "file:line:col: of token I"
  (declare (type (unsigned-byte 32) i))
  (let* ((ti (if (< i *ntk*) i (- *ntk* 1))) (p (aref *tk-pp* ti)) (f 0) (ln 0) (cl 0))
    (declare (type (unsigned-byte 32) ti p f ln cl))
    (if (< p +tk-pp-packed+)
        (setq f (xcc::tk xcc::file p) ln (xcc::tk xcc::line p) cl (xcc::tk xcc::col p))
        (let ((lo 0) (hi *nln*) (r 0))
          (declare (type (unsigned-byte 32) lo hi r))
          (loop while (< lo hi)
                do (let ((mid (+ lo (ash (- hi lo) -1))))
                     (declare (type (unsigned-byte 32) mid))
                     (if (<= (aref *ln-tok* mid) ti)
                         (setq r mid lo (+ mid 1))
                         (setq hi mid))))
          (setq f (if (> *nln* 0) (aref *ln-file* r) 0)
                ln (if (> *nln* 0) (aref *ln-line* r) 0)
                cl (logand (ash p -20) #x7FF))))
    (dotimes (k (xcc::file-nlen f)) (host-write-char (xcc::file-nbyte f k)))
    (host-write-string ":")
    (host-write-dec ln)
    (host-write-string ":")
    (host-write-dec cl)
    (host-write-string ": ")))

(defun cxx-report (status)
  "one line: ok, or the place and the reason"
  (declare (type (unsigned-byte 32) status))
  (cond ((= status +cxx-ok+) (host-write-string "ok"))
        ((= status +cxx-refused+) (place-write *why-tok*) (why-write *why*))
        (t (place-write *fail-pos*)
           (host-write-string "no rule takes ")
           (tok-write *fail-pos*)
           (let ((n (g-expected-count *fail-id*)))
             (declare (type (unsigned-byte 32) n))
             (when (and (> n 0) (<= n 6))
               (host-write-string ", expected")
               (dotimes (i n)
                 (host-write-string " ")
                 (kind-name-write (g-expected-at *fail-id* i)))))))
  (host-newline))

(defmacro kind-names ()
  `(case k
     ,@(loop for c in *classes* collect `((,(symbol-value (kname c))) (host-write-string ,(string-upcase c))))
     ,@(loop for w in *words* collect `((,(symbol-value (kname (first w)))) (host-write-string ,(second w))))
     (t (host-write-string "?"))))

(defun kind-name-write (k)
  (declare (type (unsigned-byte 32) k))
  (kind-names))

;;; ---- the tree as text ----------------------------------------------------------------------------

(defun cxx-dump (i depth)
  "node I as (kind child...), a leaf as its token's spelling; an operator's after the kind"
  (declare (type (unsigned-byte 32) i depth))
  (let ((kind (aref *nd-kind* i)) (n (aref *nd-n* i)))
    (declare (type (unsigned-byte 32) kind n))
    (cond ((= kind +n-leaf+) (tok-write (aref *nd-t0* i)))
          ((> depth 200) (host-write-string "..."))
          (t (host-write-string "(")
             (kind-write kind)
             (when (or (= kind +n-binary+) (= kind +n-unary+) (= kind +n-assign+) (= kind +n-postfix+)
                       (= kind +n-fold+) (= kind +n-fold-right+) (= kind +n-comma+))
               (host-write-string " ")
               (op-write (aref *nd-op* i)))
             (when (= kind +n-tt+)
               (loop for k from (aref *nd-t0* i) below (aref *nd-t1* i)
                     do (host-write-string " ") (tok-write k)))
             (dotimes (k n)
               (host-write-string " ")
               (cxx-dump (child i k) (+ depth 1)))
             (host-write-string ")")))))

(defun op-write (i)
  "the operator at token I: the joined tokens of one preprocessing token"
  (declare (type (unsigned-byte 32) i))
  (let ((k i) (more 1))
    (declare (type (unsigned-byte 32) k more))
    (loop while (= more 1)
          do (tok-write k)
             (setq more (if (joint k) 1 0) k (+ k 1)))))
