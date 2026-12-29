;;;; ast.lisp - xcc's trees, symbols and units (cc.h's cf_ast, cf_syms, cf_unit)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One pool of nodes, one of lists and one of symbols for every unit of a run: a unit's node 0 and symbol 0
;;;; (parse.c's "no handle") are its first, at its base. A child or a symbol of 0 is none, as the pools' own
;;;; first entries are no one's. A unit keeps what reads its tokens again (pp.lisp's FBASE, TBASE, SYNFILE and
;;;; the synthetic text's base), its top-level list and its warnings; unit-use makes it the current one.

(in-package :xcc)

;; cc.h's CA_ kinds, by main.c's kind_name: the names --tree prints
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ca-kinds*
    '("num" "fnum" "charlit" "str" "id" "call" "index" "member" "arrow" "postinc" "postdec" "preinc" "predec"
      "addr" "deref" "plus" "neg" "bnot" "lnot" "sizeof-e" "sizeof-t" "cast" "bin" "land" "lor" "cond" "assign"
      "comma" "compound" "stmtexpr" "labaddr" "init" "block" "expr" "if" "while" "do" "for" "return" "break"
      "continue" "goto" "label" "switch" "case" "default" "decl" "empty" "func" "gdecl" "typedef" "desig" "asm"
      "rawinit")))

(macrolet ((kinds ()
             `(progn ,@(loop for name in *ca-kinds* for i from 0
                             collect `(defconstant ,(intern (format nil "+CA-~A+" (string-upcase name))) ,i)))))
  (kinds))

;; cc.h's CO_ operators of CA_BIN and CA_ASSIGN
(defconstant +co-shl+ 256) (defconstant +co-shr+ 257) (defconstant +co-le+ 258) (defconstant +co-ge+ 259)
(defconstant +co-eq+ 260) (defconstant +co-ne+ 261)

;; cc.h's CS_ symbol kinds and bits
(defconstant +cs-param+ 1) (defconstant +cs-local+ 2) (defconstant +cs-global+ 3) (defconstant +cs-func+ 4)
(defconstant +cs-enumc+ 5) (defconstant +cs-typedef+ 6)
(defconstant +cs-ctor-last+ 65537)
(defconstant +cs-inl-keyword+ 1) (defconstant +cs-inl-always+ 2) (defconstant +cs-inl-never+ 4)
(defconstant +cs-inl-gnu+ 8)
(defconstant +cs-attr-unused+ 1) (defconstant +cs-attr-noreturn+ 2) (defconstant +cs-attr-weak+ 4)
(defconstant +cs-attr-used+ 8)
(defconstant +cs-attr-cgoto+ 16)   ; a function with a label's address or a computed goto
(defconstant +cs-attr-sysv+ 32)
(defconstant +cs-attr-dispatch+ 64) ; target of a CBCDISP1 dispatch descriptor

;; cc.h's warning bits, and cc_warn (parse.c's: CW_DEFAULT on)
(defconstant +cw-unused-var+ 1)
(defconstant +cw-unused-param+ 2)
(defconstant +cw-unused-func+ 4)
(defconstant +cw-unused-but-set+ 8)
(defconstant +cw-conversion+ 16)
(defconstant +cw-overflow+ 32)
(defconstant +cw-return-type+ 64)
(defconstant +cw-default+ (logior +cw-return-type+ +cw-overflow+))

(defstore cw *cw* (on) (err) (noerr) (werror) (inhibit))
(defaccess cw *cw*)

(defconstant +nodes-cap+ (cap "nodes" 4194304) "the nodes of every unit")
(defconstant +lst-cap+ (cap "lists" 4194304) "the entries of the nodes' lists")
(defconstant +rawinit-cap+ (cap "rawinit" (* 1024 1024)) "bytes of flat numeric static array initialisers")
(defconstant +syms-cap+ (cap "syms" 1048576) "the symbols of every unit")
(defconstant +units-cap+ (cap "units" 4096) "the units of a run")
(defconstant +warn-cap+ (cap "warn" (* 1024 1024)) "bytes of the units' warnings")

(defconstant +cst-cap+ 524288 "direct-mapped cache for const-int (power of 2)")

(defstore ca *ca*
  (n) (nmax) (kind +nodes-cap+ (unsigned-byte 8)) (ty +nodes-cap+) (a +nodes-cap+) (b +nodes-cap+) (c +nodes-cap+)
  (d +nodes-cap+) (t0 +nodes-cap+) (t1 +nodes-cap+) (iv +nodes-cap+ (signed-byte 64))
  (nlst) (nlstmax) (lst +lst-cap+)
  (nraw) (raw +rawinit-cap+ (unsigned-byte 8))
  ;; const-int's cached answers: ckey holds (n << 2) | (1 + is_const), cval holds the value when is_const = 1
  (ckey +cst-cap+) (cval +cst-cap+ (signed-byte 64)))
(defaccess ca *ca*)

(defun ca-fv (n)
  "the double-float value of a +ca-fnum+ node, stored as IEEE bits in (ca iv n)"
  (declare (type (unsigned-byte 32) n))
  (bits-f64 (u64 (ca iv n))))

(defun ca-set-fv (n v)
  "store double-float V as IEEE bits in (ca iv n)"
  (declare (type (unsigned-byte 32) n) (type double-float v))
  (setf (ca iv n) (s64 (f64-bits v)))
  v)

(defstore sy *sy*
  (n) (name +syms-cap+) (cname +syms-cap+) (ty +syms-cap+) (scope +syms-cap+) (kind +syms-cap+ (unsigned-byte 8))
  (stclass +syms-cap+ (unsigned-byte 8)) (addr-taken +syms-cap+ (unsigned-byte 8))
  (assigned +syms-cap+ (unsigned-byte 8)) (used +syms-cap+ (unsigned-byte 8)) (attr +syms-cap+ (unsigned-byte 8))
  (val +syms-cap+ (signed-byte 64)) (decl +syms-cap+) (ntok +syms-cap+) (tls +syms-cap+ (unsigned-byte 8))
  (ctor +syms-cap+) (inl +syms-cap+ (unsigned-byte 8)) (align +syms-cap+)
  ;; an object's cleanup call (a CA_CALL node), 0 none; a function's: 1 when one of its objects has one
  (cleanup +syms-cap+)
  ;; the warnings' marks: read, set (parse.c's struct warn_ctx)
  (wread +syms-cap+ (unsigned-byte 8)) (wset +syms-cap+ (unsigned-byte 8)))
(defaccess sy *sy*)

(defstore un *un*
  ;; each unit: its tokens (pp.lisp's state that reads them: FBASE, TBASE, SYNFILE, SYN-BASE, and NTOK), its
  ;; its path (a string of the command line), node 0 and symbol 0, its symbols' end, its top-level list (TOP, NTOP), c23, its warnings in WARN
  (n) (cur)
  (fbase +units-cap+) (tbase +units-cap+) (synfile +units-cap+) (synbase +units-cap+) (ntok +units-cap+)
  (lm0 +units-cap+) (nlm +units-cap+)
  (path +units-cap+) (node0 +units-cap+) (sym0 +units-cap+) (nsym +units-cap+) (top +units-cap+) (ntop +units-cap+)
  (c23 +units-cap+ (unsigned-byte 8))
  (wstart +units-cap+) (wlen +units-cap+) (warn-err +units-cap+ (unsigned-byte 8))
  (nwarn) (warn +warn-cap+ (unsigned-byte 8)))
(defaccess un *un*)

(defun ast-init ()
  "the pools' first entries, which are no one's: node 0, list entry 0, symbol 0"
  (when (= (ca n) 0)
    (setf (ca n) 1 (ca kind 0) +ca-empty+ (ca ty 0) +ct-void+ (ca nlst) 1 (ca lst 0) 0
          (ca nraw) 0 (sy n) 1)))

(defun ca-invalidate-cst (n)
  "clear any cached const-int entry for node N"
  (declare (type (unsigned-byte 32) n))
  (let ((h (logand n (- +cst-cap+ 1))))
    (declare (type (unsigned-byte 32) h))
    (when (= (ash (ca ckey h) -2) n) (setf (ca ckey h) 0))))

(defun ca-new (kind)
  "a node of KIND, of type void, every child none (parse.c's ca_new)"
  (declare (type (unsigned-byte 32) kind))
  (if (>= (ca n) +nodes-cap+)
      (progn (xcc-full-sub +full-ast+ 1) 0)
      (let ((i (ca n)) (h (logand (ca n) (- +cst-cap+ 1))))
        (declare (type (unsigned-byte 32) i h))
        (when (= (ash (ca ckey h) -2) i) (setf (ca ckey h) 0))
        (setf (ca n) (+ i 1) (ca kind i) kind (ca ty i) (ct-basic +ct-void+) (ca a i) 0 (ca b i) 0 (ca c i) 0
              (ca d i) 0 (ca t0 i) 0 (ca t1 i) 0 (ca iv i) 0)
        (when (> (ca n) (ca nmax)) (setf (ca nmax) (ca n)))
        i)))

(defun sym-new (name ty kind depth)
  "a symbol (parse.c's sym_new)"
  (declare (type (unsigned-byte 32) name ty kind depth))
  (if (>= (sy n) +syms-cap+)
      (progn (xcc-full-sub +full-syms+ 1) 0)
      (let ((i (sy n)))
        (declare (type (unsigned-byte 32) i))
        (setf (sy n) (+ i 1) (sy name i) name (sy cname i) name (sy ty i) ty (sy scope i) depth (sy kind i) kind (sy stclass i) 0
              (sy addr-taken i) 0 (sy assigned i) 0 (sy used i) 0 (sy attr i) 0 (sy tls i) 0 (sy ctor i) 0
              (sy inl i) 0 (sy cleanup i) 0 (sy align i) 0 (sy val i) 0 (sy decl i) 0 (sy ntok i) 0
              (sy wread i) 0 (sy wset i) 0)
        i)))

(defun unit-use (k)
  "unit K as the current one: its tokens' texts read through pp.lisp's state"
  (declare (type (unsigned-byte 32) k))
  (setf (un cur) k (pp fbase) (un fbase k) (pp tbase) (un tbase k) (pp synfile) (un synfile k)
        (tx syn-base) (un synbase k)))

(defun unit-new (ntok)
  "the unit cf-preprocess has just made, of NTOK tokens, as the next unit -> its index, the current one"
  (declare (type (unsigned-byte 32) ntok))
  (if (>= (un n) +units-cap+)
      (progn (xcc-full-sub +full-syms+ 3) 0)
      (let ((k (un n)))
        (declare (type (unsigned-byte 32) k))
        (setf (un n) (+ k 1) (un cur) k (un fbase k) (pp fbase) (un tbase k) (pp tbase) (un synfile k) (pp synfile)
              (un synbase k) (tx syn-base) (un ntok k) ntok
              (un lm0 k) (pp lmh-base) (un nlm k) (- (pp nlmh) (pp lmh-base))
              (un node0 k) 0 (un sym0 k) 0 (un nsym k) 0 (un top k) 0
              (un ntop k) 0 (un c23 k) (pp c23) (un wstart k) (un nwarn) (un wlen k) 0 (un warn-err k) 0)
        k)))

(defun warn-byte (c)
  "a byte of the current unit's warnings"
  (declare (type (unsigned-byte 32) c))
  (if (>= (un nwarn) +warn-cap+)
      (xcc-full-sub +full-syms+ 4)
      (let ((k (un cur)))
        (declare (type (unsigned-byte 32) k))
        (setf (un warn (un nwarn)) (logand c 255) (un nwarn) (+ (un nwarn) 1) (un wlen k) (+ (un wlen k) 1)))))
