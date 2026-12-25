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
  (when (> *ndef* 0) (setf (aref *def-node* (- *ndef* 1)) (top-node))))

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
      (if (and (= ok 1) (> *sp* sp) (< *nlst* +node-cap+))
          (let ((body (top-node)) (f *nlst*))
            (declare (type (unsigned-byte 32) body f))
            (setf (aref *lst* f) body (aref *nd-first* node) f (aref *nd-n* node) 1
                  (aref *nd-t1* node) (aref *nd-t1* body))
            (setq *nlst* (+ f 1)))
          (setq *dfail* 1)))
    ;; a body that fails leaves what it opened: the parse outside goes on in its own context
    (setq *ncx* ncx *nop* nop)
    (setq *sp* sp *nmk* nmk *pos* pos *nss* nss *ncls* ncls *defbase* base *npool* save)
    (dotimes (i nss) (setf (aref *ss* i) (aref *pool* (+ save i))))))

(defun class-done ()
  "after the outermost class: the bodies that it held back, from *DEFBASE* on"
  (when (and (= *ncls* 0) (> *ndef* *defbase*) (= *dfail* 0))
    (let ((n *ndef*) (i *defbase*))
      (declare (type (unsigned-byte 32) n i))
      (loop while (and (< i n) (= *dfail* 0)) do (parse-deferred i) (setq i (+ i 1)))
      (setq *ndef* *defbase*)
      (when (= *ndef* 0) (setq *npool* 0)))))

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
  (predeclare-type "__make_integer_seq" (logior +nm-ty+ +nm-tmpl+)))

;;; ---- the entry -----------------------------------------------------------------------------------

(defconstant +cxx-ok+ 0)
(defconstant +cxx-refused+ 1 "*STICKY* or *WHY* says why, at token *WHY-TOK*")
(defconstant +cxx-syntax+ 2 "no rule takes token *FAIL-POS*: the expected set *FAIL-ID*")

(defvar *root* 0 "the unit's node after CXX-PARSE gave +CXX-OK+")
(declaim (type (unsigned-byte 32) *root*))

(defun parse-reset ()
  (setq *pos* 0 *nnodes* 1 *nlst* 0 *sp* 0 *nmk* 0 *ncx* 0 *nop* 0 *ndef* 0 *npool* 0 *ncls* 0 *nck* 0
        *resets* 0 *defbase* 0 *fatal* 0 *sticky* 0 *sticky-tok* 0 *fail-pos* 0 *fail-id* 0 *dfail* 0 *root* 0)
  (dotimes (k +cx-wide+) (setf (cxf k) 0))
  (names-reset)
  (predeclare)
  (setf (aref *nd-kind* 0) +n-none+ (aref *nd-n* 0) 0 (aref *nd-t0* 0) 0 (aref *nd-t1* 0) 0))

(defun cxx-parse (ntok)
  "parse the unit that CXX-PREPROCESS made, of NTOK tokens -> +CXX-OK+, +CXX-REFUSED+ or +CXX-SYNTAX+"
  (setq *why* 0 *why-tok* 0)
  (lex-unit ntok)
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

(defun cxx-preprocess (nstart nlen tstart tlen tg)
  "the unit of the file named by NLEN bytes at NSTART (names of files), its text TLEN bytes at TSTART of
   xcc's text pool, for target TG: xcc's preprocessor in C++ -> the count of its tokens, 0 with a message
   in (XCC::PP XCC::PERR)"
  (declare (type (unsigned-byte 32) nstart nlen tstart tlen tg))
  (setf (xcc::pp xcc::cxx) 1)
  ;; -D before the unit: C++23's __cplusplus, and no C version
  (let ((at (xcc::tx xcc::ntext)))
    (declare (type (unsigned-byte 32) at))
    (when (> (+ at 54 (xcc::pp xcc::defs-len)) xcc::+text-cap+)
      (xcc::xcc-full xcc::+full-text+)
      (return-from cxx-preprocess 0))
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (macrolet ((put (text)
                   `(progn ,@(loop for c across text
                                   collect `(progn (setf (xcc::tx xcc::text (+ at n)) ,(char-code c))
                                                   (setq n (+ n 1)))))))
        (put "#undef __STDC_VERSION__
#define __cplusplus 202302L
"))
      ;; then the definitions of the command line, which the C units keep
      (dotimes (i (xcc::pp xcc::defs-len))
        (setf (xcc::tx xcc::text (+ at n)) (xcc::tx xcc::text (+ (xcc::pp xcc::defs-start) i))
              n (+ n 1)))
      (setf (xcc::tx xcc::text (+ at n)) 0 (xcc::tx xcc::ntext) (+ at n 1)
            (xcc::pp xcc::defs-start) at (xcc::pp xcc::defs-len) n)))
  (xcc::cf-preprocess nstart nlen tstart tlen tg))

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
  (let ((s (xcc::tx xcc::nscr)))
    (declare (type (unsigned-byte 32) s))
    (xcc::scr-lit "x86_64-sysv")
    (prog1 (xcc::target-find-scr s (- (xcc::tx xcc::nscr) s)) (setf (xcc::tx xcc::nscr) s))))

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
              (t (dotimes (k (xcc::tk xcc::len p)) (host-write-char (xcc::tb p k))))))
      (host-write-string "<eof>")))

(defun place-write (i)
  "file:line:col: of token I"
  (declare (type (unsigned-byte 32) i))
  (let* ((p (aref *tk-pp* (if (< i *ntk*) i (- *ntk* 1)))) (f (xcc::tk xcc::file p)))
    (declare (type (unsigned-byte 32) p f))
    (dotimes (k (xcc::file-nlen f)) (host-write-char (xcc::file-nbyte f k)))
    (host-write-string ":")
    (host-write-dec (xcc::tk xcc::line p))
    (host-write-string ":")
    (host-write-dec (xcc::tk xcc::col p))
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
