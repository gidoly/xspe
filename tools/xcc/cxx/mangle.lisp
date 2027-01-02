;;;; mangle.lisp - C++ symbol mangling: Itanium, MSVC and Embarcadero (Borland) ABIs
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mangles checked C++ entities (decl.lisp, types.lisp, tmpl.lisp) into a byte buffer under one of
;;;; three ABIs:
;;;;   +MANGLE-ITANIUM+  Itanium C++ ABI (_Z...) [ITANIUMCXX] 5.1
;;;;   +MANGLE-MSVC+     Microsoft Visual C++ ABI (?name@@...) [MSVCRTTI]
;;;;   +MANGLE-BORLAND+  Embarcadero / Borland C++ ABI (@name$q...)
;;;;
;;;; Everything is in the static subset (docs/lisp.md), driven by shared declarative tables for
;;;; primitive types, operators and calling conventions.

(in-package :xcc.cxx)

;;; ---- ABI, calling convention and qualifier constants --------------------------------------------

(defconstant +mangle-itanium+ 0)
(defconstant +mangle-msvc+ 1)
(defconstant +mangle-borland+ 2)

(defconstant +cc-cdecl+ 0)
(defconstant +cc-stdcall+ 1)
(defconstant +cc-fastcall+ 2)
(defconstant +cc-thiscall+ 3)
(defconstant +cc-vectorcall+ 4)
(defconstant +cc-default+ 255)

;; +volatile+ and +fn-volatile+ are defined in types.lisp.

;;; ---- declarative ABI tables ---------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (+a-...+ itanium msvc borland)
  (defparameter *mangle-arith*
    '((+a-bool+ "b" "_N" "o")
      (+a-char+ "c" "D" "c")
      (+a-schar+ "a" "C" "zc")
      (+a-uchar+ "h" "E" "uc")
      (+a-char8+ "Du" "_Q" "uc")
      (+a-char16+ "Ds" "_S" "us")
      (+a-char32+ "Di" "_U" "ui")
      (+a-wchar+ "w" "_W" "b")
      (+a-short+ "s" "F" "s")
      (+a-ushort+ "t" "G" "us")
      (+a-int+ "i" "H" "i")
      (+a-uint+ "j" "I" "ui")
      (+a-long+ "l" "J" "l")
      (+a-ulong+ "m" "K" "ul")
      (+a-llong+ "x" "_J" "j")
      (+a-ullong+ "y" "_K" "uj")
      (+a-float+ "f" "M" "f")
      (+a-int128+ "n" "_L" "j")
      (+a-uint128+ "o" "_M" "uj")
      (+a-double+ "d" "N" "d")
      (+a-ldouble+ "e" "O" "g")
      (+a-float128+ "g" "O" "g")
      (+a-float16+ "DF16_" "M" "f")
      (+a-bfloat16+ "DF16b" "M" "f")
      (+a-float32+ "DF32_" "M" "f")
      (+a-float64+ "DF64_" "N" "d")
      (+a-float32x+ "DF32x" "N" "d")
      (+a-float64x+ "DF64x" "O" "g")
      (+a-cfloat+ "Cf" "M" "f")
      (+a-cdouble+ "Cd" "N" "d")
      (+a-cldouble+ "Ce" "O" "g")))

  ;; (op-const itanium-unary itanium-binary msvc borland)
  (defparameter *mangle-ops*
    '((+op-call+ "cl" "cl" "?R" "$bcall")
      (+op-index+ "ix" "ix" "?A" "$bsubs")
      (+op-new+ "nw" "nw" "?2" "$bnew")
      (+op-new-arr+ "na" "na" "?_U" "$bnwa")
      (+op-del+ "dl" "dl" "?3" "$bdele")
      (+op-del-arr+ "da" "da" "?_V" "$bdla")
      (+k-plus+ "ps" "pl" "?H" "$badd")
      (+k-minus+ "ng" "mi" "?G" "$bsub")
      (+k-star+ "de" "ml" "?D" "$bmul")
      (+k-slash+ "dv" "dv" "?K" "$bdiv")
      (+k-percent+ "rm" "rm" "?L" "$bmod")
      (+k-amp+ "ad" "an" "?I" "$band")
      (+k-pipe+ "or" "or" "?U" "$bor")
      (+k-caret+ "eo" "eo" "?T" "$bxor")
      (+k-tilde+ "co" "co" "?S" "$bcmp")
      (+k-bang+ "nt" "nt" "?7" "$bnot")
      (+k-eq+ "aS" "aS" "?4" "$basg")
      (+k-eqeq+ "eq" "eq" "?8" "$beql")
      (+k-ne+ "ne" "ne" "?9" "$bneq")
      (+k-lt+ "lt" "lt" "?M" "$blss")
      (+k-le+ "le" "le" "?N" "$bleq")
      (+k-gt+ "gt" "gt" "?O" "$bgtr")
      (+k-ge+ "ge" "ge" "?P" "$bgeq")
      (+k-shl+ "ls" "ls" "?6" "$blsh")
      (+k-shr+ "rs" "rs" "?5" "$brsh")
      (+k-ampamp+ "aa" "aa" "?V" "$bland")
      (+k-pipepipe+ "oo" "oo" "?W" "$blor")
      (+k-inc+ "pp" "pp" "?E" "$binc")
      (+k-dec+ "mm" "mm" "?F" "$bdec")
      (+k-comma+ "cm" "cm" "?Q" "$bcom")
      (+k-andeq+ "aN" "aN" "?_4" "$baand")
      (+k-oreq+ "oR" "oR" "?_5" "$baor")
      (+k-xoreq+ "eO" "eO" "?_6" "$baxor")
      (+op-pluseq+ "pL" "pL" "?Y" "$bapl")
      (+op-minuseq+ "mI" "mI" "?Z" "$bami")
      (+op-stareq+ "mL" "mL" "?X" "$bamu")
      (+op-slasheq+ "dV" "dV" "?_0" "$badv")
      (+op-percenteq+ "rM" "rM" "?_1" "$bamd")
      (+op-shleq+ "lS" "lS" "?_3" "$balsh")
      (+op-shreq+ "rS" "rS" "?_2" "$barsh")
      (+k-arrow+ "pt" "pt" "?C" "$barow")
      (+k-arrowstar+ "pm" "pm" "?J" "$barwm")
      (+k-spaceship+ "ss" "ss" "?__M" "$bcmp"))))

;;; ---- output buffer and state --------------------------------------------------------------------

(defconstant +mg-cap+ 4096)
(defvar *mg-buf* (make-array +mg-cap+ :element-type '(unsigned-byte 8) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 8) (4096)) *mg-buf*))
(defvar *mg-len* 0)
(defvar *mg-abi* 0)
(defvar *mg-ptr64* 1)
(defvar *mg-cc* 255)
(declaim (type (unsigned-byte 32) *mg-len* *mg-abi* *mg-ptr64* *mg-cc*))

;; scope chain scratch (outermost -> innermost)
(defconstant +mg-sc-cap+ 64)
(defarray *mg-sc* +mg-sc-cap+)
(defvar *mg-nsc* 0)
(declaim (type (unsigned-byte 32) *mg-nsc*))

;; Itanium substitution table: kind 1=scope-entity, 2=type
(defconstant +mg-sub-cap+ 256)
(defarray *mg-sub-kind* +mg-sub-cap+)
(defarray *mg-sub-val* +mg-sub-cap+)
(defvar *mg-nsub* 0)
(declaim (type (unsigned-byte 32) *mg-nsub*))

;; MSVC name back-reference table (0..9)
(defconstant +mg-nb-cap+ 10)
(defarray *mg-nb-sym* +mg-nb-cap+)
(defvar *mg-nnb* 0)
(declaim (type (unsigned-byte 32) *mg-nnb*))

;; MSVC type back-reference table (0..9) and Borland parameter type table (1..9)
(defconstant +mg-tb-cap+ 10)
(defarray *mg-tb-ty* +mg-tb-cap+)
(defvar *mg-ntb* 0)
(declaim (type (unsigned-byte 32) *mg-ntb*))

(defun mg-reset ()
  (setq *mg-len* 0 *mg-nsc* 0 *mg-nsub* 0 *mg-nnb* 0 *mg-ntb* 0))

(defun mg-byte (b)
  (declare (type (unsigned-byte 32) b))
  (when (< *mg-len* +mg-cap+)
    (setf (aref *mg-buf* *mg-len*) (logand b #xFF))
    (setq *mg-len* (+ *mg-len* 1))))

(defmacro mg-str (s)
  `(progn ,@(loop for c across s collect `(mg-byte ,(char-code c)))))

(defun mg-dec (v)
  "append unsigned decimal V"
  (declare (type (unsigned-byte 32) v))
  (cond ((< v 10) (mg-byte (+ 48 v)))
        (t (mg-dec (truncate v 10))
           (mg-byte (+ 48 (rem v 10))))))

(defun mg-base36 (v)
  "append uppercase base-36 V (Itanium substitution sequence id)"
  (declare (type (unsigned-byte 32) v))
  (let ((d (rem v 36)))
    (declare (type (unsigned-byte 32) d))
    (when (>= v 36) (mg-base36 (truncate v 36)))
    (mg-byte (if (< d 10) (+ 48 d) (+ 55 d)))))

(defun mg-sym-raw (sym)
  "append the raw bytes of identifier SYM"
  (declare (type (unsigned-byte 32) sym))
  (when (/= sym 0)
    (let ((n (xcc::tx xcc::nm-len sym)))
      (declare (type (unsigned-byte 32) n))
      (dotimes (i n)
        (mg-byte (xcc::name-byte sym i))))))

(defun mg-sym-len (sym)
  (declare (type (unsigned-byte 32) sym))
  (if (= sym 0) 0 (xcc::tx xcc::nm-len sym)))

(defun mg-write ()
  "write the current mangled symbol to stdout"
  (dotimes (i *mg-len*)
    (host-write-char (aref *mg-buf* i))))

;;; ---- shared helpers over xcc.cxx entities and scopes --------------------------------------------

(defun mg-collect-scopes (s)
  "collect enclosing namespace and class entities of scope S into *MG-SC* (outermost first)"
  (declare (type (unsigned-byte 32) s))
  (setq *mg-nsc* 0)
  (let ((cur s))
    (declare (type (unsigned-byte 32) cur))
    (loop while (and (/= cur 0) (/= cur +global2+))
          do (let ((k (sk cur)) (ent (aref *s2-entity* cur)))
               (declare (type (unsigned-byte 32) k ent))
               (when (and (or (= k +s-namespace+) (= k +s-class+)) (/= ent 0) (< *mg-nsc* +mg-sc-cap+))
                 (setf (aref *mg-sc* *mg-nsc*) ent)
                 (setq *mg-nsc* (+ *mg-nsc* 1))))
             (setq cur (sparent cur))))
  ;; reverse to outermost -> innermost
  (let ((i 0) (j (if (> *mg-nsc* 0) (- *mg-nsc* 1) 0)))
    (declare (type (unsigned-byte 32) i j))
    (loop while (< i j)
          do (let ((t0 (aref *mg-sc* i)))
               (declare (type (unsigned-byte 32) t0))
               (setf (aref *mg-sc* i) (aref *mg-sc* j) (aref *mg-sc* j) t0)
               (setq i (+ i 1) j (- j 1))))))

(defun mg-find-spec (e)
  "specialization index + 1 if E is a function template instance, else 0 (O(1))"
  (declare (type (unsigned-byte 32) e))
  (let ((sp1 (aref *en-spec* e)))
    (declare (type (unsigned-byte 32) sp1))
    (when (/= sp1 0)
      (let ((tmpl (aref *sp-tmpl* (- sp1 1))))
        (declare (type (unsigned-byte 32) tmpl))
        (when (and (/= tmpl 0) (= (ek tmpl) +e-ftmpl+))
          (return-from mg-find-spec sp1)))))
  0)

(defun mg-is-ctor (e)
  (declare (type (unsigned-byte 32) e))
  (or (eflag e +ef-ctor+) (= (esym e) +sym-ctor+)))

(defun mg-is-dtor (e)
  (declare (type (unsigned-byte 32) e))
  (eflag e +ef-dtor+))

(defun mg-is-struct (c)
  "T when class entity C was declared with `struct` rather than `class`"
  (declare (type (unsigned-byte 32) c))
  (let ((n (aref *en-node* c)))
    (declare (type (unsigned-byte 32) n))
    (and (/= n 0) (= (first-tk n) +k-struct+))))

(defun mg-is-main (e)
  (declare (type (unsigned-byte 32) e))
  (and (= (ek e) +e-func+) (= (esym e) *main-sym*) (/= *main-sym* 0)
       (= (aref *en-scope* e) +global2+)))

(defun mg-is-static-member (e)
  (declare (type (unsigned-byte 32) e))
  (and (eflag e +ef-member+) (or (eflag e +ef-static+) (eflag e +ef-static-member+))))

(defun mg-operator-arity (e)
  "total arity (including implicit this for non-static members) of operator entity E"
  (declare (type (unsigned-byte 32) e))
  (let* ((ty (etype e))
         (np (fn-nparams ty))
         (mem (if (and (eflag e +ef-member+) (not (mg-is-static-member e))) 1 0)))
    (declare (type (unsigned-byte 32) ty np mem))
    (+ np mem)))

;;; ---- table-driven emitters generated from *MANGLE-ARITH* and *MANGLE-OPS* -----------------------

(macrolet ((emit-tables ()
             `(progn
                (defun mg-arith-it (a)
                  (declare (type (unsigned-byte 32) a))
                  (cond ,@(loop for (sym it nil nil) in *mangle-arith*
                                collect `((= a ,sym) (mg-str ,it)))
                        (t (mg-str "i"))))
                (defun mg-arith-msvc (a)
                  (declare (type (unsigned-byte 32) a))
                  (cond ,@(loop for (sym nil ms nil) in *mangle-arith*
                                collect `((= a ,sym) (mg-str ,ms)))
                        (t (mg-str "H"))))
                (defun mg-arith-borland (a)
                  (declare (type (unsigned-byte 32) a))
                  (cond ,@(loop for (sym nil nil bo) in *mangle-arith*
                                collect `((= a ,sym) (mg-str ,bo)))
                        (t (mg-str "i"))))
                (defun mg-op-it (op unary)
                  (declare (type (unsigned-byte 32) op unary))
                  (cond ,@(loop for (sym u b nil nil) in *mangle-ops*
                                collect `((= op ,sym) (if (= unary 1) (mg-str ,u) (mg-str ,b))))
                        (t (mg-str "op"))))
                (defun mg-op-msvc (op)
                  (declare (type (unsigned-byte 32) op))
                  (cond ,@(loop for (sym nil nil ms nil) in *mangle-ops*
                                collect `((= op ,sym) (mg-str ,ms)))
                        (t (mg-str "?_"))))
                (defun mg-op-borland (op)
                  (declare (type (unsigned-byte 32) op))
                  (cond ,@(loop for (sym nil nil nil bo) in *mangle-ops*
                                collect `((= op ,sym) (mg-str ,bo)))
                        (t (mg-str "$bop")))))))
  (emit-tables))

;;; ---- Itanium C++ ABI (_Z...) --------------------------------------------------------------------

(defun it-sub-find (kind val)
  "index + 1 in the Itanium substitution table, or 0"
  (declare (type (unsigned-byte 32) kind val))
  (dotimes (i *mg-nsub*)
    (when (and (= (aref *mg-sub-kind* i) kind) (= (aref *mg-sub-val* i) val))
      (return-from it-sub-find (+ i 1))))
  0)

(defun it-sub-add (kind val)
  (declare (type (unsigned-byte 32) kind val))
  (when (and (= (it-sub-find kind val) 0) (< *mg-nsub* +mg-sub-cap+))
    (setf (aref *mg-sub-kind* *mg-nsub*) kind (aref *mg-sub-val* *mg-nsub*) val)
    (setq *mg-nsub* (+ *mg-nsub* 1))))

(defun it-sub-emit (idx1)
  (declare (type (unsigned-byte 32) idx1))
  (mg-byte 83) ; 'S'
  (when (> idx1 1) (mg-base36 (- idx1 2)))
  (mg-byte 95)) ; '_'

(defun it-source-name (sym)
  (declare (type (unsigned-byte 32) sym))
  (mg-dec (mg-sym-len sym))
  (mg-sym-raw sym))

(defun it-unqual-name (e)
  (declare (type (unsigned-byte 32) e))
  (let ((sym (esym e)))
    (declare (type (unsigned-byte 32) sym))
    (cond ((mg-is-ctor e) (mg-str "C1"))
          ((or (mg-is-dtor e) (= sym +sym-dtor+)) (mg-str "D1"))
          ((and (>= sym +sym-conv+) (< sym +sym-ctor+))
           (mg-str "cv")
           (it-type (fn-ret (etype e))))
          ((and (>= sym +sym-udl+) (< sym +sym-conv+))
           (mg-str "li")
           (it-source-name (- sym +sym-udl+)))
          ((and (>= sym +sym-op+) (< sym +sym-udl+))
           (mg-op-it (- sym +sym-op+) (if (= (mg-operator-arity e) 1) 1 0)))
          (t (it-source-name sym)))))

(defun it-type (ty)
  "mangle type TY under the Itanium ABI"
  (declare (type (unsigned-byte 32) ty))
  (let ((k (tkind ty)) (q (cv ty)) (u (unqual ty)))
    (declare (type (unsigned-byte 32) k q u))
    (cond
      ((and (= q 0) (= k +tk-void+)) (mg-byte 118)) ; 'v'
      ((and (= q 0) (= k +tk-nullptr+)) (mg-str "Dn"))
      ((and (= q 0) (= k +tk-arith+)) (mg-arith-it (ta ty)))
      (t
       (let ((sub (if (and (= q 0) (or (= k +tk-class+) (= k +tk-enum+)))
                      (it-sub-find 1 (ta ty))
                      (it-sub-find 2 ty))))
         (declare (type (unsigned-byte 32) sub))
         (when (/= sub 0)
           (it-sub-emit sub)
           (return-from it-type)))
       (cond
         ((/= q 0)
          (when (/= (logand q +volatile+) 0) (mg-byte 86)) ; 'V'
          (when (/= (logand q +const+) 0) (mg-byte 75))    ; 'K'
          (it-type u))
         ((= k +tk-ptr+) (mg-byte 80) (it-type (elem ty)))  ; 'P'
         ((= k +tk-lref+) (mg-byte 82) (it-type (elem ty))) ; 'R'
         ((= k +tk-rref+) (mg-byte 79) (it-type (elem ty))) ; 'O'
         ((= k +tk-array+)
          (mg-byte 65) ; 'A'
          (when (/= (ta ty) +no-bound+) (mg-dec (ta ty)))
          (mg-byte 95) ; '_'
          (it-type (elem ty)))
         ((= k +tk-vector+)
          (mg-str "Dv")
          (mg-dec (ta ty))
          (mg-byte 95) ; '_'
          (it-type (elem ty)))
         ((= k +tk-complex+)
          (mg-byte 67) ; 'C'
          (it-type (elem ty)))
         ((= k +tk-func+)
          (mg-byte 70) ; 'F'
          (it-type (fn-ret ty))
          (it-params ty)
          (mg-byte 69)) ; 'E'
         ((or (= k +tk-class+) (= k +tk-enum+))
          (let ((ce (ta ty)))
            (declare (type (unsigned-byte 32) ce))
            (it-entity-name ce)
            (it-sub-add 1 ce)
            (return-from it-type)))
         (t (mg-byte 118)))
       (it-sub-add 2 ty)))))

(defun it-entity-name (e)
  "mangle a class or enum name E (scoped or unscoped)"
  (declare (type (unsigned-byte 32) e))
  (let ((saved-n *mg-nsc*))
    (declare (type (unsigned-byte 32) saved-n))
    ;; save current scope chain on stack-like local pass by re-collecting only when needed
    (let ((s (aref *en-scope* e)) (depth 0) (cur 0))
      (declare (type (unsigned-byte 32) s depth cur))
      (setq cur s)
      (loop while (and (/= cur 0) (/= cur +global2+))
            do (when (and (or (= (sk cur) +s-namespace+) (= (sk cur) +s-class+))
                          (/= (aref *s2-entity* cur) 0))
                 (setq depth (+ depth 1)))
               (setq cur (sparent cur)))
      (cond
        ((= depth 0)
         (it-source-name (esym e)))
        (t
         (mg-byte 78) ; 'N'
         (it-emit-scope-chain s)
         (it-source-name (esym e))
         (mg-byte 69)))) ; 'E'
    (setq *mg-nsc* saved-n)))

(defun it-emit-scope-chain (s)
  "emit enclosing namespace/class scopes of S outermost-first with prefix substitutions"
  (declare (type (unsigned-byte 32) s))
  (when (and (/= s 0) (/= s +global2+))
    (let ((k (sk s)) (ent (aref *s2-entity* s)))
      (declare (type (unsigned-byte 32) k ent))
      (cond
        ((and (or (= k +s-namespace+) (= k +s-class+)) (/= ent 0))
         (let ((sub (it-sub-find 1 ent)))
           (declare (type (unsigned-byte 32) sub))
           (if (/= sub 0)
               (it-sub-emit sub)
               (progn (it-emit-scope-chain (sparent s))
                      (it-source-name (esym ent))
                      (it-sub-add 1 ent)))))
        (t (it-emit-scope-chain (sparent s)))))))

(defun it-params (ty)
  "emit Itanium parameter types of function type TY"
  (declare (type (unsigned-byte 32) ty))
  (let ((np (fn-nparams ty)) (var (fn-flag ty +fn-variadic+)))
    (declare (type (unsigned-byte 32) np))
    (cond ((and (= np 0) (not var)) (mg-byte 118)) ; 'v'
          (t (dotimes (i np)
               (it-type (fn-param ty i)))
             (when var (mg-byte 122)))))) ; 'z'

(defun it-mangle-func (e)
  (declare (type (unsigned-byte 32) e))
  (let* ((ty (etype e))
         (spec (mg-find-spec e))
         (scoped 0)
         (s (aref *en-scope* e)))
    (declare (type (unsigned-byte 32) ty spec scoped s))
    (mg-collect-scopes s)
    (when (> *mg-nsc* 0) (setq scoped 1))
    (mg-str "_Z")
    (cond
      ((= scoped 1)
       (mg-byte 78) ; 'N'
       (when (fn-flag ty +fn-volatile+) (mg-byte 86)) ; 'V'
       (when (fn-flag ty +fn-const+) (mg-byte 75))    ; 'K'
       (when (fn-flag ty +fn-lref+) (mg-byte 82))     ; 'R'
       (when (fn-flag ty +fn-rref+) (mg-byte 79))     ; 'O'
       (it-emit-scope-chain s)
       (it-unqual-name e)
       (when (/= spec 0)
         (let* ((si (- spec 1)) (nargs (aref *sp-nargs* si)) (args (aref *sp-args* si)))
           (declare (type (unsigned-byte 32) si nargs args))
           (mg-byte 73) ; 'I'
           (dotimes (j nargs)
             (when (= (pl args (* 2 j)) +ta-type+) (it-type (pl args (+ (* 2 j) 1)))))
           (mg-byte 69))) ; 'E'
       (mg-byte 69)) ; 'E'
      (t
       (it-unqual-name e)
       (when (/= spec 0)
         (let* ((si (- spec 1)) (nargs (aref *sp-nargs* si)) (args (aref *sp-args* si)))
           (declare (type (unsigned-byte 32) si nargs args))
           (mg-byte 73) ; 'I'
           (dotimes (j nargs)
             (when (= (pl args (* 2 j)) +ta-type+) (it-type (pl args (+ (* 2 j) 1)))))
           (mg-byte 69))))) ; 'E'
    ;; template specializations include return type before parameters in Itanium ABI (except ctors/dtors, 5.1.4)
    (when (and (/= spec 0) (not (mg-is-ctor e)) (not (mg-is-dtor e)))
      (it-type (fn-ret ty)))
    (it-params ty)))

(defun it-mangle-var (e)
  (declare (type (unsigned-byte 32) e))
  (let ((s (aref *en-scope* e)))
    (declare (type (unsigned-byte 32) s))
    (mg-collect-scopes s)
    (cond ((= *mg-nsc* 0) (mg-sym-raw (esym e)))
          (t (mg-str "_ZN")
             (it-emit-scope-chain s)
             (it-source-name (esym e))
             (mg-byte 69))))) ; 'E'

;;; ---- MSVC C++ ABI (?name@@...) ------------------------------------------------------------------

(defun ms-name-emit (sym)
  "emit identifier SYM with MSVC 0..9 name back-references"
  (declare (type (unsigned-byte 32) sym))
  (dotimes (i *mg-nnb*)
    (when (= (aref *mg-nb-sym* i) sym)
      (mg-byte (+ 48 i))
      (return-from ms-name-emit)))
  (when (< *mg-nnb* +mg-nb-cap+)
    (setf (aref *mg-nb-sym* *mg-nnb*) sym)
    (setq *mg-nnb* (+ *mg-nnb* 1)))
  (mg-sym-raw sym)
  (mg-byte 64)) ; '@'

(defun ms-emit-scopes (s)
  "emit MSVC scope chain innermost-first, terminated by '@'"
  (declare (type (unsigned-byte 32) s))
  (let ((cur s))
    (declare (type (unsigned-byte 32) cur))
    (loop while (and (/= cur 0) (/= cur +global2+))
          do (let ((k (sk cur)) (ent (aref *s2-entity* cur)))
               (declare (type (unsigned-byte 32) k ent))
               (when (and (or (= k +s-namespace+) (= k +s-class+)) (/= ent 0))
                 (ms-name-emit (esym ent))))
             (setq cur (sparent cur))))
  (mg-byte 64)) ; '@'

(defun ms-cv-code (q)
  "MSVC CV qualifier letter: A none, B const, C volatile, D const volatile"
  (declare (type (unsigned-byte 32) q))
  (let ((c (logand q +const+)) (v (logand q +volatile+)))
    (declare (type (unsigned-byte 32) c v))
    (cond ((and (/= c 0) (/= v 0)) 68) ; 'D'
          ((/= v 0) 67)                ; 'C'
          ((/= c 0) 66)                ; 'B'
          (t 65))))                    ; 'A'

(defun ms-cc-code (cc member)
  "MSVC calling convention letter: A cdecl, G stdcall, I fastcall, E thiscall, Q vectorcall"
  (declare (type (unsigned-byte 32) cc member))
  (let ((eff (if (= cc +cc-default+)
                 (if (and (= member 1) (= *mg-ptr64* 0)) +cc-thiscall+ +cc-cdecl+)
                 cc)))
    (declare (type (unsigned-byte 32) eff))
    (cond ((= eff +cc-stdcall+) 71)    ; 'G'
          ((= eff +cc-fastcall+) 73)   ; 'I'
          ((= eff +cc-thiscall+) 69)   ; 'E'
          ((= eff +cc-vectorcall+) 81) ; 'Q'
          (t 65))))                    ; 'A'

(defun ms-type-backref-p (ty)
  "T when MSVC records parameter type TY in the 0..9 type back-reference table (multi-char encodings)"
  (declare (type (unsigned-byte 32) ty))
  (let ((k (tkind ty)))
    (declare (type (unsigned-byte 32) k))
    (cond ((= k +tk-arith+)
           (let ((a (ta ty)))
             (declare (type (unsigned-byte 32) a))
             (or (= a +a-bool+) (= a +a-char8+) (= a +a-char16+) (= a +a-char32+)
                 (= a +a-wchar+) (= a +a-llong+) (= a +a-ullong+))))
          ((= k +tk-void+) nil)
          (t t))))

(defun ms-udt-p (ty)
  (declare (type (unsigned-byte 32) ty))
  (let ((k (tkind ty)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +tk-class+) (= k +tk-enum+))))

(defun ms-type (ty)
  "mangle type TY under the MSVC ABI"
  (declare (type (unsigned-byte 32) ty))
  (let ((k (tkind ty)) (q (cv ty)))
    (declare (type (unsigned-byte 32) k q))
    (cond
      ((= k +tk-void+) (mg-byte 88)) ; 'X'
      ((= k +tk-nullptr+) (mg-str "$$T"))
      ((= k +tk-arith+) (mg-arith-msvc (ta ty)))
      ((= k +tk-ptr+)
       (let ((inner (elem ty)))
         (declare (type (unsigned-byte 32) inner))
         (cond
           ((= (tkind inner) +tk-func+)
            (mg-str "P6")
            (mg-byte (ms-cc-code +cc-cdecl+ 0))
            (ms-ret-type (fn-ret inner))
            (ms-params inner))
           (t
            ;; P=plain, Q=const, R=volatile, S=cv
            (let ((pc (cond ((and (/= (logand q +const+) 0) (/= (logand q +volatile+) 0)) 83)
                            ((/= (logand q +volatile+) 0) 82)
                            ((/= (logand q +const+) 0) 81)
                            (t 80))))
              (declare (type (unsigned-byte 32) pc))
              (mg-byte pc)
              (when (= *mg-ptr64* 1) (mg-byte 69)) ; 'E'
              (mg-byte (ms-cv-code (cv inner)))
              (if (= (tkind inner) +tk-ptr+)
                  (ms-type inner)
                  (ms-type (unqual inner))))))))
      ((= k +tk-lref+)
       (let ((inner (elem ty)))
         (declare (type (unsigned-byte 32) inner))
         (mg-byte 65) ; 'A'
         (when (= *mg-ptr64* 1) (mg-byte 69)) ; 'E'
         (mg-byte (ms-cv-code (cv inner)))
         (ms-type (unqual inner))))
      ((= k +tk-rref+)
       (let ((inner (elem ty)))
         (declare (type (unsigned-byte 32) inner))
         (mg-str "$$Q")
         (when (= *mg-ptr64* 1) (mg-byte 69)) ; 'E'
         (mg-byte (ms-cv-code (cv inner)))
         (ms-type (unqual inner))))
      ((= k +tk-array+)
       ;; parameter arrays decay to pointers; data/nested arrays use Y<dim>
       (let ((inner (elem ty)))
         (declare (type (unsigned-byte 32) inner))
         (mg-byte 80) ; 'P'
         (when (= *mg-ptr64* 1) (mg-byte 69))
         (mg-byte (ms-cv-code (cv inner)))
         (ms-type (unqual inner))))
      ((= k +tk-class+)
       (let ((ce (ta ty)))
         (declare (type (unsigned-byte 32) ce))
         (mg-byte (if (mg-is-struct ce) 85 86)) ; 'U' struct, 'V' class
         (ms-name-emit (esym ce))
         (ms-emit-scopes (aref *en-scope* ce))))
      ((= k +tk-enum+)
       (let ((ce (ta ty)))
         (declare (type (unsigned-byte 32) ce))
         (mg-str "W4")
         (ms-name-emit (esym ce))
         (ms-emit-scopes (aref *en-scope* ce))))
      (t (mg-byte 88)))))

(defun ms-ret-type (ty)
  "emit MSVC return type (UDTs carry ?<cv> prefix)"
  (declare (type (unsigned-byte 32) ty))
  (when (ms-udt-p ty)
    (mg-byte 63) ; '?'
    (mg-byte (ms-cv-code (cv ty))))
  (ms-type (unqual ty)))

(defun ms-param-type (ty)
  "emit one MSVC parameter type with 0..9 type back-references"
  (declare (type (unsigned-byte 32) ty))
  (let ((norm (unqual ty)))
    (declare (type (unsigned-byte 32) norm))
    (when (ms-type-backref-p norm)
      (dotimes (i *mg-ntb*)
        (when (= (aref *mg-tb-ty* i) norm)
          (mg-byte (+ 48 i))
          (return-from ms-param-type)))
      (when (< *mg-ntb* +mg-tb-cap+)
        (setf (aref *mg-tb-ty* *mg-ntb*) norm)
        (setq *mg-ntb* (+ *mg-ntb* 1))))
    (ms-type norm)))

(defun ms-params (ty)
  "emit MSVC parameter list + throw spec terminator"
  (declare (type (unsigned-byte 32) ty))
  (let ((np (fn-nparams ty)) (var (fn-flag ty +fn-variadic+)))
    (declare (type (unsigned-byte 32) np))
    (cond ((and (= np 0) (not var)) (mg-str "XZ"))
          (t (dotimes (i np)
               (ms-param-type (fn-param ty i)))
             (if var (mg-str "ZZ") (mg-str "@Z"))))))

(defun ms-template-name (e spec)
  "emit MSVC template unqualified name ?$name@<args>@ with its own local name backref scope"
  (declare (type (unsigned-byte 32) e spec))
  (let* ((si (- spec 1)) (nargs (aref *sp-nargs* si)) (args (aref *sp-args* si))
         (saved-nnb *mg-nnb*))
    (declare (type (unsigned-byte 32) si nargs args saved-nnb))
    (setq *mg-nnb* 0)
    (mg-str "?$")
    (ms-name-emit (esym e))
    (dotimes (j nargs)
      (when (= (pl args (* 2 j)) +ta-type+) (ms-type (pl args (+ (* 2 j) 1)))))
    (mg-byte 64) ; '@'
    (setq *mg-nnb* saved-nnb)))

(defun ms-mangle-func (e)
  (declare (type (unsigned-byte 32) e))
  (let* ((ty (etype e))
         (spec (mg-find-spec e))
         (smem (if (mg-is-static-member e) 1 0))
         (mem (if (and (eflag e +ef-member+) (= smem 0)) 1 0))
         (acc (aref *en-access* e))
         (s (aref *en-scope* e)))
    (declare (type (unsigned-byte 32) ty spec mem smem acc s))
    (mg-byte 63) ; '?'
    ;; unqualified name
    (let ((sym (esym e)))
      (declare (type (unsigned-byte 32) sym))
      (cond ((mg-is-ctor e) (mg-str "?0"))
            ((or (mg-is-dtor e) (= sym +sym-dtor+)) (mg-str "?1"))
            ((and (>= sym +sym-conv+) (< sym +sym-ctor+)) (mg-str "?B"))
            ((and (>= sym +sym-udl+) (< sym +sym-conv+))
             (mg-str "?__K")
             (ms-name-emit (- sym +sym-udl+)))
            ((and (>= sym +sym-op+) (< sym +sym-udl+)) (mg-op-msvc (- sym +sym-op+)))
            ((/= spec 0) (ms-template-name e spec))
            (t (ms-name-emit sym))))
    ;; scopes (innermost -> outermost) + '@'
    (ms-emit-scopes s)
    ;; access / member code
    (cond ((= mem 1)
           (mg-byte (cond ((= acc +acc-private+) 65)   ; 'A'
                          ((= acc +acc-protected+) 73) ; 'I'
                          (t 81)))                     ; 'Q' public
           ;; ref-qualifier (& -> G, && -> H)
           (when (fn-flag ty +fn-lref+) (mg-byte 71))
           (when (fn-flag ty +fn-rref+) (mg-byte 72))
           (when (= *mg-ptr64* 1) (mg-byte 69)) ; 'E'
           (let ((tq (logior (if (fn-flag ty +fn-const+) +const+ 0)
                             (if (fn-flag ty +fn-volatile+) +volatile+ 0))))
             (declare (type (unsigned-byte 32) tq))
             (mg-byte (ms-cv-code tq))))
          ((= smem 1)
           (mg-byte (cond ((= acc +acc-private+) 67)   ; 'C'
                          ((= acc +acc-protected+) 75) ; 'K'
                          (t 83))))                    ; 'S' public static
          (t (mg-byte 89))) ; 'Y' free function
    ;; calling convention
    (mg-byte (ms-cc-code *mg-cc* mem))
    ;; return type (@ for ctor/dtor)
    (if (or (mg-is-ctor e) (mg-is-dtor e))
        (mg-byte 64)
        (ms-ret-type (fn-ret ty)))
    ;; parameters + Z
    (ms-params ty)))

(defun ms-mangle-var (e)
  (declare (type (unsigned-byte 32) e))
  (let* ((ty (etype e))
         (smem (if (eflag e +ef-static-member+) 1 0))
         (acc (aref *en-access* e))
         (q (cv ty)))
    (declare (type (unsigned-byte 32) ty smem acc q))
    (mg-byte 63) ; '?'
    (ms-name-emit (esym e))
    (ms-emit-scopes (aref *en-scope* e))
    ;; storage class: 3 global/ns, 0 private static, 1 protected static, 2 public static
    (mg-byte (if (= smem 1)
                 (cond ((= acc +acc-private+) 48)   ; '0'
                       ((= acc +acc-protected+) 49) ; '1'
                       (t 50))                      ; '2'
                 51)) ; '3'
    (ms-type (unqual ty))
    (when (and (= *mg-ptr64* 1) (or (= (tkind ty) +tk-ptr+) (= (tkind ty) +tk-lref+) (= (tkind ty) +tk-rref+)))
      (mg-byte 69)) ; 'E'
    (mg-byte (ms-cv-code q))))

;;; ---- Embarcadero (Borland) C++ ABI (@name$q...) -------------------------------------------------

(defun bo-scope-bytes (e)
  "byte length of scoped name of entity E (with '@' separators)"
  (declare (type (unsigned-byte 32) e))
  (let ((len (mg-sym-len (esym e))) (cur (aref *en-scope* e)))
    (declare (type (unsigned-byte 32) len cur))
    (loop while (and (/= cur 0) (/= cur +global2+))
          do (let ((k (sk cur)) (ent (aref *s2-entity* cur)))
               (declare (type (unsigned-byte 32) k ent))
               (when (and (or (= k +s-namespace+) (= k +s-class+)) (/= ent 0))
                 (setq len (+ len 1 (mg-sym-len (esym ent))))))
             (setq cur (sparent cur)))
    len))

(defun bo-emit-scope-chain (s)
  "emit enclosing scopes of S outermost-first separated by '@'"
  (declare (type (unsigned-byte 32) s))
  (when (and (/= s 0) (/= s +global2+))
    (bo-emit-scope-chain (sparent s))
    (let ((k (sk s)) (ent (aref *s2-entity* s)))
      (declare (type (unsigned-byte 32) k ent))
      (when (and (or (= k +s-namespace+) (= k +s-class+)) (/= ent 0))
        (mg-sym-raw (esym ent))
        (mg-byte 64))))) ; '@'

(defun bo-type-backref-p (ty)
  "T when Borland uses t1..t9 back-reference for repeated parameter type TY"
  (declare (type (unsigned-byte 32) ty))
  (let ((k (tkind ty)) (q (cv ty)))
    (declare (type (unsigned-byte 32) k q))
    (or (/= q 0) (= k +tk-ptr+) (= k +tk-lref+) (= k +tk-rref+)
        (= k +tk-array+) (= k +tk-func+) (= k +tk-class+) (= k +tk-enum+))))

(defun bo-type (ty)
  "mangle type TY under the Embarcadero (Borland) C++ ABI"
  (declare (type (unsigned-byte 32) ty))
  (let ((k (tkind ty)) (q (cv ty)) (u (unqual ty)))
    (declare (type (unsigned-byte 32) k q u))
    (when (/= q 0)
      (when (/= (logand q +volatile+) 0) (mg-byte 119)) ; 'w'
      (when (/= (logand q +const+) 0) (mg-byte 120))    ; 'x'
      (bo-type u)
      (return-from bo-type))
    (cond
      ((= k +tk-void+) (mg-byte 118)) ; 'v'
      ((= k +tk-nullptr+) (mg-str "pv"))
      ((= k +tk-arith+) (mg-arith-borland (ta ty)))
      ((= k +tk-ptr+)
       (let ((inner (elem ty)))
         (declare (type (unsigned-byte 32) inner))
         (cond
           ((= (tkind inner) +tk-func+)
            (mg-str "pq")
            (bo-params inner 0)
            (mg-byte 36) ; '$'
            (bo-type (fn-ret inner)))
           (t (mg-byte 112) (bo-type inner))))) ; 'p'
      ((= k +tk-lref+) (mg-byte 114) (bo-type (elem ty)))  ; 'r'
      ((= k +tk-rref+) (mg-str "rr") (bo-type (elem ty)))
      ((= k +tk-array+)
       (mg-byte 97) ; 'a'
       (when (/= (ta ty) +no-bound+) (mg-dec (ta ty)))
       (mg-byte 36) ; '$'
       (bo-type (elem ty)))
      ((or (= k +tk-class+) (= k +tk-enum+))
       (let ((ce (ta ty)))
         (declare (type (unsigned-byte 32) ce))
         (mg-dec (bo-scope-bytes ce))
         (bo-emit-scope-chain (aref *en-scope* ce))
         (mg-sym-raw (esym ce))))
      (t (mg-byte 118)))))

(defun bo-params (ty use-backref)
  "emit Borland parameter types with optional t1..t9 back-references"
  (declare (type (unsigned-byte 32) ty use-backref))
  (let ((np (fn-nparams ty)) (var (fn-flag ty +fn-variadic+)))
    (declare (type (unsigned-byte 32) np))
    (cond ((and (= np 0) (not var)) (mg-byte 118)) ; 'v'
          (t (dotimes (i np)
               (let* ((pt (unqual (fn-param ty i))) (hit 0))
                 (declare (type (unsigned-byte 32) pt hit))
                 (when (and (= use-backref 1) (bo-type-backref-p pt))
                   (dotimes (j *mg-ntb*)
                     (when (and (= hit 0) (= (aref *mg-tb-ty* j) pt))
                       (mg-byte 116) ; 't'
                       (mg-byte (+ 49 j)) ; '1'..'9'
                       (setq hit 1))))
                 (when (= hit 0)
                   (bo-type pt))
                 (when (and (= use-backref 1) (< *mg-ntb* 9))
                   (setf (aref *mg-tb-ty* *mg-ntb*) pt)
                   (setq *mg-ntb* (+ *mg-ntb* 1)))))
             (when var (mg-byte 101)))))) ; 'e'

(defun bo-cc-emit (cc)
  "emit Borland calling convention introducer after '$[w][x]'"
  (declare (type (unsigned-byte 32) cc))
  (cond ((= cc +cc-fastcall+) (mg-str "qq"))
        ((= cc +cc-stdcall+) (mg-str "qs"))
        (t (mg-byte 113)))) ; 'q'

(defun bo-mangle-func (e)
  (declare (type (unsigned-byte 32) e))
  (let* ((ty (etype e))
         (spec (mg-find-spec e))
         (s (aref *en-scope* e)))
    (declare (type (unsigned-byte 32) ty spec s))
    (mg-byte 64) ; '@'
    (bo-emit-scope-chain s)
    ;; unqualified name
    (let ((sym (esym e)))
      (declare (type (unsigned-byte 32) sym))
      (cond ((mg-is-ctor e) (mg-str "$bctr"))
            ((or (mg-is-dtor e) (= sym +sym-dtor+)) (mg-str "$bdtr"))
            ((and (>= sym +sym-conv+) (< sym +sym-ctor+))
             (mg-str "$o")
             (bo-type (fn-ret ty)))
            ((and (>= sym +sym-udl+) (< sym +sym-conv+))
             (mg-str "$bul")
             (mg-sym-raw (- sym +sym-udl+)))
            ((and (>= sym +sym-op+) (< sym +sym-udl+)) (mg-op-borland (- sym +sym-op+)))
            ((/= spec 0)
             (let* ((si (- spec 1)) (nargs (aref *sp-nargs* si)) (args (aref *sp-args* si)))
               (declare (type (unsigned-byte 32) si nargs args))
               (mg-byte 37) ; '%'
               (mg-sym-raw sym)
               (dotimes (j nargs)
                 (when (= (pl args (* 2 j)) +ta-type+)
                   (mg-byte 36) ; '$'
                   (bo-type (pl args (+ (* 2 j) 1)))))
               (mg-byte 37))) ; '%'
            (t (mg-sym-raw sym))))
    ;; signature introducer: $[w][x]q[q|s]
    (mg-byte 36) ; '$'
    (when (fn-flag ty +fn-volatile+) (mg-byte 119)) ; 'w'
    (when (fn-flag ty +fn-const+) (mg-byte 120))    ; 'x'
    (bo-cc-emit *mg-cc*)
    (bo-params ty 1)))

(defun bo-mangle-var (e)
  (declare (type (unsigned-byte 32) e))
  (mg-byte 64) ; '@'
  (bo-emit-scope-chain (aref *en-scope* e))
  (mg-sym-raw (esym e)))

;;; ---- entry points -------------------------------------------------------------------------------

(defun mangle-entity (e abi ptr64 cc)
  "mangle entity E under ABI (+MANGLE-ITANIUM+/+MANGLE-MSVC+/+MANGLE-BORLAND+) into *MG-BUF* -> length"
  (declare (type (unsigned-byte 32) e abi ptr64 cc))
  (mg-reset)
  (setq *mg-abi* abi *mg-ptr64* ptr64 *mg-cc* cc)
  (let ((k (ek e)))
    (declare (type (unsigned-byte 32) k))
    (cond
      ((or (eflag e +ef-cname+) (mg-is-main e))
       (mg-sym-raw (esym e)))
      ((= k +e-func+)
       (cond ((= abi +mangle-msvc+) (ms-mangle-func e))
             ((= abi +mangle-borland+) (bo-mangle-func e))
             (t (it-mangle-func e))))
      ((= k +e-var+)
       (cond ((= abi +mangle-msvc+) (ms-mangle-var e))
             ((= abi +mangle-borland+) (bo-mangle-var e))
             (t (it-mangle-var e))))))
  *mg-len*)

(defun mangle-report-unit (abi ptr64)
  "print the mangled names of all top-level/member functions and static/global variables in the unit"
  (declare (type (unsigned-byte 32) abi ptr64))
  (loop for e from 1 to *nents*
        do (let ((k (ek e)) (s (aref *en-scope* e)))
             (declare (type (unsigned-byte 32) k s))
             (when (and (not (eflag e +ef-implicit+))
                        (or (and (= k +e-func+)
                                 (/= s 0)
                                 (or (= (sk s) +s-namespace+) (= (sk s) +s-class+)
                                     (eflag e +ef-instance+)))
                            (and (= k +e-var+)
                                 (not (eflag e +ef-local+))
                                 (/= s 0)
                                 (or (= (sk s) +s-namespace+)
                                     (eflag e +ef-static-member+)))))
               (mangle-entity e abi ptr64 +cc-default+)
               (mg-write)
               (host-newline)))))

;;; ---- self-test for features not yet accepted by the checker (volatile, dtors, calling convs) ---

(defmacro mg-intern-lit (s)
  "intern literal ASCII string S into xcc's name table -> sym"
  (let ((n (length s)))
    `(let ((at (xcc::tx xcc::nscr)))
       (declare (type (unsigned-byte 32) at))
       (xcc::scr-lit ,s)
       (let ((sym (sym-of-text at ,n)))
         (declare (type (unsigned-byte 32) sym))
         (setf (xcc::tx xcc::nscr) at)
         sym))))

(defun mg-mk-fn (ret p0 p1 flags)
  "build a function type with 0, 1 or 2 parameters (0 = omitted)"
  (declare (type (unsigned-byte 32) ret p0 p1 flags))
  (let ((from *ntmp*))
    (declare (type (unsigned-byte 32) from))
    (tmp-push ret)
    (when (/= p0 0) (tmp-push p0))
    (when (/= p1 0) (tmp-push p1))
    (mk-type +tk-func+ flags from)))

(defmacro mg-selftest-emit (label e abi ptr64 cc)
  `(progn
     (host-write-string ,label)
     (host-write-string ": ")
     (mangle-entity ,e ,abi ,ptr64 ,cc)
     (mg-write)
     (host-newline)))

(defun mangle-selftest ()
  "exercise volatile, destructors and calling conventions across Itanium, MSVC (x64/x86) and Borland"
  (types-reset)
  (scopes-reset)
  (templates-reset)
  (let* ((s-foo (mg-intern-lit "foo"))
         (s-bar (mg-intern-lit "bar"))
         (s-box (mg-intern-lit "Box"))
         (s-gv (mg-intern-lit "gvol"))
         (ti (t-int))
         (tvi (add-cv ti +volatile+))
         (tcvi (add-cv ti (logior +const+ +volatile+)))
         (tpvi (ptr-to tvi))
         (tpcvi (ptr-to tcvi))
         ;; free function: void foo(volatile int*, const volatile int*)
         (f-vol (new-entity +e-func+ s-foo (mg-mk-fn +t-void+ tpvi tpcvi 0) 0))
         ;; free function: int bar(int) for calling conventions
         (f-cc (new-entity +e-func+ s-bar (mg-mk-fn ti ti 0 0) 0))
         ;; class Box { ~Box(); int bar(int) const volatile; }
         (c-box (new-entity +e-class+ s-box 0 0))
         (sc-box (new-scope +s-class+ +global2+ c-box))
         (f-dtor (new-entity +e-func+ s-box (mg-mk-fn +t-void+ 0 0 0) 0))
         (f-cvm (new-entity +e-func+ s-bar (mg-mk-fn ti ti 0 (logior +fn-const+ +fn-volatile+)) 0))
         ;; volatile global variable
         (v-vol (new-entity +e-var+ s-gv tvi 0)))
    (declare (type (unsigned-byte 32) s-foo s-bar s-box s-gv ti tvi tcvi tpvi tpcvi
                   f-vol f-cc c-box sc-box f-dtor f-cvm v-vol))
    (setf (aref *en-scope* f-vol) +global2+
          (aref *en-scope* f-cc) +global2+
          (aref *en-scope* c-box) +global2+
          (aref *en-members* c-box) sc-box
          (aref *en-scope* f-dtor) sc-box
          (aref *en-scope* f-cvm) sc-box
          (aref *en-scope* v-vol) +global2+)
    (set-eflag f-dtor (logior +ef-member+ +ef-dtor+))
    (set-eflag f-cvm +ef-member+)
    ;; volatile pointer params
    (mg-selftest-emit "itanium vol-fn" f-vol +mangle-itanium+ 1 +cc-cdecl+)
    (mg-selftest-emit "msvc64  vol-fn" f-vol +mangle-msvc+ 1 +cc-cdecl+)
    (mg-selftest-emit "msvc32  vol-fn" f-vol +mangle-msvc+ 0 +cc-cdecl+)
    (mg-selftest-emit "borland vol-fn" f-vol +mangle-borland+ 0 +cc-cdecl+)
    ;; destructor
    (mg-selftest-emit "itanium dtor" f-dtor +mangle-itanium+ 1 +cc-default+)
    (mg-selftest-emit "msvc64  dtor" f-dtor +mangle-msvc+ 1 +cc-default+)
    (mg-selftest-emit "msvc32  dtor" f-dtor +mangle-msvc+ 0 +cc-default+)
    (mg-selftest-emit "borland dtor" f-dtor +mangle-borland+ 0 +cc-default+)
    ;; const volatile member function
    (mg-selftest-emit "itanium cv-mem" f-cvm +mangle-itanium+ 1 +cc-default+)
    (mg-selftest-emit "msvc64  cv-mem" f-cvm +mangle-msvc+ 1 +cc-default+)
    (mg-selftest-emit "msvc32  cv-mem" f-cvm +mangle-msvc+ 0 +cc-default+)
    (mg-selftest-emit "borland cv-mem" f-cvm +mangle-borland+ 0 +cc-default+)
    ;; calling conventions: __cdecl, __stdcall, __fastcall, __thiscall, __vectorcall
    (mg-selftest-emit "msvc32  cdecl" f-cc +mangle-msvc+ 0 +cc-cdecl+)
    (mg-selftest-emit "msvc32  stdcall" f-cc +mangle-msvc+ 0 +cc-stdcall+)
    (mg-selftest-emit "msvc32  fastcall" f-cc +mangle-msvc+ 0 +cc-fastcall+)
    (mg-selftest-emit "msvc32  thiscall" f-cc +mangle-msvc+ 0 +cc-thiscall+)
    (mg-selftest-emit "msvc64  vectorcall" f-cc +mangle-msvc+ 1 +cc-vectorcall+)
    (mg-selftest-emit "borland cdecl" f-cc +mangle-borland+ 0 +cc-cdecl+)
    (mg-selftest-emit "borland stdcall" f-cc +mangle-borland+ 0 +cc-stdcall+)
    (mg-selftest-emit "borland fastcall" f-cc +mangle-borland+ 0 +cc-fastcall+)
    ;; volatile global variable
    (mg-selftest-emit "itanium vol-var" v-vol +mangle-itanium+ 1 +cc-default+)
    (mg-selftest-emit "msvc64  vol-var" v-vol +mangle-msvc+ 1 +cc-default+)
    (mg-selftest-emit "borland vol-var" v-vol +mangle-borland+ 0 +cc-default+))
  0)

;;; ---- Itanium xcc-symbol-interning mangler (used by toir.lisp) ---------------------------------

;;; ---- mangler scratch & substitution table -------------------------------------------------------

(defconstant +mng-sub-cap+ 256)
(defarray *mng-sub-kind* +mng-sub-cap+)  ; 1 type, 2 entity/scope prefix
(defarray *mng-sub-key* +mng-sub-cap+)
(defvar *mng-nsub* 0)
(declaim (type (unsigned-byte 32) *mng-nsub*))

(defun mng-byte (b) (declare (type (unsigned-byte 32) b)) (xcc::scr-byte b))

(defmacro mng-lit (text)
  `(progn ,@(loop for c across text collect `(xcc::scr-byte ,(char-code c)))))

(defun mng-udec (v)
  "emit unsigned decimal V into xcc scratch"
  (declare (type (unsigned-byte 64) v))
  (if (= v 0)
      (mng-byte 48)
      (let ((at (xcc::tx xcc::nscr)) (x v))
        (declare (type (unsigned-byte 32) at) (type (unsigned-byte 64) x))
        (loop while (> x 0)
              do (mng-byte (+ 48 (wrap 32 (mod x 10))))
                 (setq x (floor x 10)))
        ;; reverse emitted digits in place
        (let ((hi (- (xcc::tx xcc::nscr) 1)) (lo at))
          (declare (type (unsigned-byte 32) hi lo))
          (loop while (< lo hi)
                do (let ((a (xcc::tx xcc::scr lo)) (b (xcc::tx xcc::scr hi)))
                     (declare (type (unsigned-byte 32) a b))
                     (setf (xcc::tx xcc::scr lo) b (xcc::tx xcc::scr hi) a)
                     (setq lo (+ lo 1) hi (- hi 1))))))))

(defun mng-base36 (idx)
  "emit Itanium substitution sequence ID (0 -> \"\", 1 -> \"0\", 11 -> \"A\", ...) followed by '_'"
  (declare (type (unsigned-byte 32) idx))
  (when (> idx 0)
    (let ((n (- idx 1)) (at (xcc::tx xcc::nscr)))
      (declare (type (unsigned-byte 32) n at))
      (if (= n 0)
          (mng-byte 48)
          (progn
            (loop while (> n 0)
                  do (let ((d (mod n 36)))
                       (declare (type (unsigned-byte 32) d))
                       (mng-byte (if (< d 10) (+ 48 d) (+ 55 d)))
                       (setq n (floor n 36))))
            (let ((hi (- (xcc::tx xcc::nscr) 1)) (lo at))
              (declare (type (unsigned-byte 32) hi lo))
              (loop while (< lo hi)
                    do (let ((a (xcc::tx xcc::scr lo)) (b (xcc::tx xcc::scr hi)))
                         (declare (type (unsigned-byte 32) a b))
                         (setf (xcc::tx xcc::scr lo) b (xcc::tx xcc::scr hi) a)
                         (setq lo (+ lo 1) hi (- hi 1)))))))))
  (mng-byte 95))

(defun mng-sub-find (kind key)
  "return 1 + index if (KIND, KEY) is already in the substitution table, else 0"
  (declare (type (unsigned-byte 32) kind key))
  (dotimes (i *mng-nsub*)
    (when (and (= (aref *mng-sub-kind* i) kind) (= (aref *mng-sub-key* i) key))
      (return-from mng-sub-find (+ i 1))))
  0)

(defun mng-sub-add (kind key)
  (declare (type (unsigned-byte 32) kind key))
  (when (and (/= key 0) (= (mng-sub-find kind key) 0) (< *mng-nsub* +mng-sub-cap+))
    (setf (aref *mng-sub-kind* *mng-nsub*) kind (aref *mng-sub-key* *mng-nsub*) key)
    (setq *mng-nsub* (+ *mng-nsub* 1))))

(defun mng-sub-emit (found)
  "emit S<seq-id>_ for 1-based FOUND index"
  (declare (type (unsigned-byte 32) found))
  (mng-byte 83) ; 'S'
  (mng-base36 (- found 1)))

(defun mng-source-name (sym)
  "emit <len><bytes> for xcc interned symbol SYM"
  (declare (type (unsigned-byte 32) sym))
  (let ((len (xcc::tx xcc::nm-len sym)))
    (declare (type (unsigned-byte 32) len))
    (mng-udec len)
    (dotimes (i len) (mng-byte (xcc::name-byte sym i)))))

(defun mng-abitag-emit (tag)
  "emit Itanium/GCC B<len><tag> ABI tag suffix when TAG /= 0"
  (declare (type (unsigned-byte 32) tag))
  (when (/= tag 0)
    (mng-byte 66) ; 'B'
    (mng-source-name tag)))

(defun mng-sym-is-std (sym)
  (declare (type (unsigned-byte 32) sym))
  (and (= (xcc::tx xcc::nm-len sym) 3)
       (= (xcc::name-byte sym 0) 115) ; s
       (= (xcc::name-byte sym 1) 116) ; t
       (= (xcc::name-byte sym 2) 100))) ; d

(defun mng-is-std-ns-p (ent)
  "T when ENT is the top-level ::std namespace entity"
  (declare (type (unsigned-byte 32) ent))
  (and (/= ent 0) (= (ek ent) +e-namespace+) (= (aref *en-scope* ent) +global2+)
       (mng-sym-is-std (esym ent))))

(defun mng-in-std-direct-p (ent)
  "T when ENT is declared directly inside ::std (not inside ::std::__cxx11)"
  (declare (type (unsigned-byte 32) ent))
  (let ((s (aref *en-scope* ent)))
    (declare (type (unsigned-byte 32) s))
    (and (/= s 0) (= (sk s) +s-namespace+) (mng-is-std-ns-p (aref *s2-entity* s)))))

;;; ---- operator & builtin tables ------------------------------------------------------------------

(defmacro def-mangle-builtins (fn-name &rest pairs)
  `(defun ,fn-name (a)
     (declare (type (unsigned-byte 32) a))
     (case a
       ,@(loop for (const code) in pairs
               collect `((,(symbol-value const)) (mng-lit ,code)))
       (t (mng-lit "i")))))

(def-mangle-builtins mng-arith
  (+a-bool+ "b") (+a-char+ "c") (+a-schar+ "a") (+a-uchar+ "h")
  (+a-char8+ "Du") (+a-char16+ "Ds") (+a-char32+ "Di") (+a-wchar+ "w")
  (+a-short+ "s") (+a-ushort+ "t") (+a-int+ "i") (+a-uint+ "j")
  (+a-long+ "l") (+a-ulong+ "m") (+a-llong+ "x") (+a-ullong+ "y")
  (+a-int128+ "n") (+a-uint128+ "o")
  (+a-float+ "f") (+a-double+ "d") (+a-ldouble+ "e") (+a-float128+ "g")
  (+a-float16+ "DF16_") (+a-bfloat16+ "DF16b") (+a-float32+ "DF32_")
  (+a-float64+ "DF64_") (+a-float32x+ "DF32x") (+a-float64x+ "DF64x")
  (+a-cfloat+ "Cf") (+a-cdouble+ "Cd") (+a-cldouble+ "Ce"))

(defmacro def-mangle-ops (fn-name &rest pairs)
  `(defun ,fn-name (op unary)
     (declare (type (unsigned-byte 32) op unary))
     (cond
       ,@(loop for (tok ucode bcode) in pairs
               collect `((= op ,(symbol-value tok))
                         ,(if (string= ucode bcode)
                              `(mng-lit ,bcode)
                              `(if (/= unary 0) (mng-lit ,ucode) (mng-lit ,bcode)))))
       (t (mng-lit "cl")))))

(def-mangle-ops mng-op-code
  (+k-plus+ "ps" "pl") (+k-minus+ "ng" "mi") (+k-star+ "de" "ml") (+k-amp+ "ad" "an")
  (+k-slash+ "dv" "dv") (+k-percent+ "rm" "rm") (+k-pipe+ "or" "or") (+k-caret+ "eo" "eo")
  (+k-tilde+ "co" "co") (+k-bang+ "nt" "nt") (+k-eq+ "aS" "aS")
  (+k-andeq+ "aN" "aN") (+k-oreq+ "oR" "oR") (+k-xoreq+ "eO" "eO")
  (+op-pluseq+ "pL" "pL") (+op-minuseq+ "mI" "mI") (+op-stareq+ "mL" "mL")
  (+op-slasheq+ "dV" "dV") (+op-percenteq+ "rM" "rM") (+op-shleq+ "lS" "lS") (+op-shreq+ "rS" "rS")
  (+k-shl+ "ls" "ls") (+k-shr+ "rs" "rs") (+k-eqeq+ "eq" "eq") (+k-ne+ "ne" "ne")
  (+k-lt+ "lt" "lt") (+k-gt+ "gt" "gt") (+k-le+ "le" "le") (+k-ge+ "ge" "ge")
  (+k-spaceship+ "ss" "ss") (+k-ampamp+ "aa" "aa") (+k-pipepipe+ "oo" "oo")
  (+k-inc+ "pp" "pp") (+k-dec+ "mm" "mm") (+k-comma+ "cm" "cm")
  (+k-arrowstar+ "pm" "pm") (+k-arrow+ "pt" "pt")
  (+k-new+ "nw" "nw") (+k-delete+ "dl" "dl"))

;;; ---- scope / nested-name & standard abbreviation mangling ---------------------------------------

(defarray *mng-chain* 1024)

(defun mng-collect-scopes (scope base &optional (stop 0))
  "collect enclosing namespace/class scopes of SCOPE up to STOP (outermost first) into *MNG-CHAIN* from BASE -> count"
  (declare (type (unsigned-byte 32) scope base stop))
  (let ((n 0) (s scope))
    (declare (type (unsigned-byte 32) n s))
    (loop while (and (/= s 0) (/= s +global2+) (/= s stop) (< n 16) (< (+ base n) 1024))
          do (when (or (= (sk s) +s-namespace+) (= (sk s) +s-class+))
               (setf (aref *mng-chain* (+ base n)) s)
               (setq n (+ n 1)))
             (setq s (sparent s)))
    ;; reverse to outermost-first
    (let ((lo 0) (hi (if (> n 0) (- n 1) 0)))
      (declare (type (unsigned-byte 32) lo hi))
      (loop while (< lo hi)
            do (let ((a (aref *mng-chain* (+ base lo))) (b (aref *mng-chain* (+ base hi))))
                 (declare (type (unsigned-byte 32) a b))
                 (setf (aref *mng-chain* (+ base lo)) b (aref *mng-chain* (+ base hi)) a)
                 (setq lo (+ lo 1) hi (- hi 1)))))
    n))

(defun mng-enclosing-fn-scope (scope)
  "return nearest enclosing function +S-BLOCK+ scope of SCOPE (with non-zero *S2-ENTITY*), or 0"
  (declare (type (unsigned-byte 32) scope))
  (let ((s scope))
    (declare (type (unsigned-byte 32) s))
    (loop while (and (/= s 0) (/= s +global2+))
          do (when (and (= (sk s) +s-block+) (/= (aref *s2-entity* s) 0))
               (return-from mng-enclosing-fn-scope s))
             (setq s (sparent s))))
  0)

(defun mng-unnamed-tag (e)
  "emit Itanium 5.1.6 <unnamed-type-name> Ut_ / Ut0_ / Ut1_ ... for unnamed entity E"
  (declare (type (unsigned-byte 32) e))
  (let ((tag (ldb (byte 32 32) (aref *en-val* e))))
    (declare (type (unsigned-byte 32) tag))
    (mng-lit "Ut")
    (when (> tag 1) (mng-udec (- tag 2)))
    (mng-byte 95))) ; '_'

(defun mng-find-spec (e)
  "return 1 + specialization index in *SP-* if entity E is a non-alias template instance, else 0 (O(1))"
  (declare (type (unsigned-byte 32) e))
  (let ((sp1 (aref *en-spec* e)))
    (declare (type (unsigned-byte 32) sp1))
    (when (/= sp1 0)
      (let ((tmpl (aref *sp-tmpl* (- sp1 1))))
        (declare (type (unsigned-byte 32) tmpl))
        (when (and (/= tmpl 0) (/= (ek tmpl) +e-atmpl+))
          (return-from mng-find-spec sp1)))))
  0)

(defun mng-is-plain-char-p (ty)
  (declare (type (unsigned-byte 32) ty))
  (and (= (cv ty) 0) (= (tkind ty) +tk-arith+) (= (ta ty) +a-char+)))

(defun mng-is-std-char-traits-char-p (ty)
  (declare (type (unsigned-byte 32) ty))
  (when (and (= (cv ty) 0) (class-p ty))
    (let ((ce (ta ty)))
      (declare (type (unsigned-byte 32) ce))
      (when (and (mng-in-std-direct-p ce) (name-is (esym ce) "char_traits"))
        (let ((sp1 (mng-find-spec ce)))
          (declare (type (unsigned-byte 32) sp1))
          (when (/= sp1 0)
            (let ((args (aref *sp-args* (- sp1 1))) (na (aref *sp-nargs* (- sp1 1))))
              (declare (type (unsigned-byte 32) args na))
              (and (= na 1) (= (pl args 0) +ta-type+) (mng-is-plain-char-p (pl args 1))))))))))

(defun mng-is-std-alloc-char-p (ty)
  (declare (type (unsigned-byte 32) ty))
  (when (and (= (cv ty) 0) (class-p ty))
    (let ((ce (ta ty)))
      (declare (type (unsigned-byte 32) ce))
      (when (and (mng-in-std-direct-p ce) (name-is (esym ce) "allocator"))
        (let ((sp1 (mng-find-spec ce)))
          (declare (type (unsigned-byte 32) sp1))
          (when (/= sp1 0)
            (let ((args (aref *sp-args* (- sp1 1))) (na (aref *sp-nargs* (- sp1 1))))
              (declare (type (unsigned-byte 32) args na))
              (and (= na 1) (= (pl args 0) +ta-type+) (mng-is-plain-char-p (pl args 1))))))))))

(defun mng-std-abbrev-tmpl (tmpl)
  "Itanium 5.1.8 standard template abbreviation: 1=Sa (std::allocator), 2=Sb (std::basic_string), else 0"
  (declare (type (unsigned-byte 32) tmpl))
  (cond ((and (/= tmpl 0) (mng-in-std-direct-p tmpl) (name-is (esym tmpl) "allocator")) 1)
        ((and (/= tmpl 0) (mng-in-std-direct-p tmpl) (name-is (esym tmpl) "basic_string")) 2)
        (t 0)))

(defun mng-std-abbrev-entity (e)
  "Itanium 5.1.8 standard class specialization abbreviation: 3=Ss, 4=Si, 5=So, 6=Sd, else 0"
  (declare (type (unsigned-byte 32) e))
  (when (and (/= e 0) (= (ek e) +e-class+) (mng-in-std-direct-p e))
    (let ((sp1 (mng-find-spec e)))
      (declare (type (unsigned-byte 32) sp1))
      (when (/= sp1 0)
        (let ((args (aref *sp-args* (- sp1 1))) (na (aref *sp-nargs* (- sp1 1))) (sym (esym e)))
          (declare (type (unsigned-byte 32) args na sym))
          (cond
            ((and (= na 2) (= (pl args 0) +ta-type+) (= (pl args 2) +ta-type+)
                  (mng-is-plain-char-p (pl args 1)) (mng-is-std-char-traits-char-p (pl args 3)))
             (return-from mng-std-abbrev-entity
               (cond ((name-is sym "basic_istream") 4)
                     ((name-is sym "basic_ostream") 5)
                     ((name-is sym "basic_iostream") 6)
                     (t 0))))
            ((and (= na 3) (name-is sym "basic_string")
                  (= (pl args 0) +ta-type+) (= (pl args 2) +ta-type+) (= (pl args 4) +ta-type+)
                  (mng-is-plain-char-p (pl args 1)) (mng-is-std-char-traits-char-p (pl args 3))
                  (mng-is-std-alloc-char-p (pl args 5)))
             (return-from mng-std-abbrev-entity 3)))))))
  0)

(defun mng-emit-std-abbrev (ab)
  (declare (type (unsigned-byte 32) ab))
  (case ab
    (1 (mng-lit "Sa"))
    (2 (mng-lit "Sb"))
    (3 (mng-lit "Ss"))
    (4 (mng-lit "Si"))
    (5 (mng-lit "So"))
    (6 (mng-lit "Sd"))))

(defun mng-entity-scope-abitag (e)
  "first abi_tag on entity E or any enclosing namespace/class scope of E, or 0"
  (declare (type (unsigned-byte 32) e))
  (let ((t0 (entity-abitag e)))
    (declare (type (unsigned-byte 32) t0))
    (when (/= t0 0) (return-from mng-entity-scope-abitag t0)))
  (let ((s (aref *en-scope* e)))
    (declare (type (unsigned-byte 32) s))
    (loop while (and (/= s 0) (/= s +global2+))
          do (let ((se (aref *s2-entity* s)))
               (declare (type (unsigned-byte 32) se))
               (when (/= se 0)
                 (let ((t1 (entity-abitag se)))
                   (declare (type (unsigned-byte 32) t1))
                   (when (/= t1 0) (return-from mng-entity-scope-abitag t1)))))
             (setq s (sparent s))))
  0)

(defun mng-type-abitag (ty depth)
  "first abi_tag referenced anywhere inside type TY (for GCC/Clang return-type abi_tag propagation), or 0"
  (declare (type (unsigned-byte 32) ty depth))
  (when (> depth 12) (return-from mng-type-abitag 0))
  (let* ((u (unqual ty)) (k (tkind u)))
    (declare (type (unsigned-byte 32) u k))
    (cond
      ((or (= k +tk-ptr+) (= k +tk-lref+) (= k +tk-rref+) (= k +tk-array+) (= k +tk-vector+) (= k +tk-complex+))
       (mng-type-abitag (elem u) (+ depth 1)))
      ((or (= k +tk-class+) (= k +tk-enum+))
       (let* ((ce (ta u)) (t0 (mng-entity-scope-abitag ce)))
         (declare (type (unsigned-byte 32) ce t0))
         (when (/= t0 0) (return-from mng-type-abitag t0))
         (let ((sp1 (mng-find-spec ce)))
           (declare (type (unsigned-byte 32) sp1))
           (when (/= sp1 0)
             (let ((args (aref *sp-args* (- sp1 1))) (na (aref *sp-nargs* (- sp1 1))))
               (declare (type (unsigned-byte 32) args na))
               (dotimes (j na)
                 (when (= (pl args (* 2 j)) +ta-type+)
                   (let ((t1 (mng-type-abitag (pl args (+ (* 2 j) 1)) (+ depth 1))))
                     (declare (type (unsigned-byte 32) t1))
                     (when (/= t1 0) (return-from mng-type-abitag t1)))))))))
       0)
      ((= k +tk-func+)
       (let ((t0 (mng-type-abitag (fn-ret u) (+ depth 1))))
         (declare (type (unsigned-byte 32) t0))
         (when (/= t0 0) (return-from mng-type-abitag t0)))
       (dotimes (i (fn-nparams u))
         (let ((t1 (mng-type-abitag (fn-param u i) (+ depth 1))))
           (declare (type (unsigned-byte 32) t1))
           (when (/= t1 0) (return-from mng-type-abitag t1))))
       0)
      (t 0))))

(defun mng-func-abitag (f spec)
  "ABI tag to emit on function entity F (explicit or GCC/Clang return-type propagation), or 0"
  (declare (type (unsigned-byte 32) f spec))
  (let ((et (entity-abitag f)))
    (declare (type (unsigned-byte 32) et))
    (when (/= et 0) (return-from mng-func-abitag et)))
  (when (and (= spec 0) (not (eflag f +ef-ctor+)) (not (eflag f +ef-dtor+)))
    (let* ((ty (etype f)) (rt (mng-type-abitag (fn-ret ty) 0)))
      (declare (type (unsigned-byte 32) ty rt))
      (when (and (/= rt 0) (/= (mng-entity-scope-abitag f) rt))
        (let ((in-param 0))
          (declare (type (unsigned-byte 32) in-param))
          (dotimes (i (fn-nparams ty))
            (when (= (mng-type-abitag (fn-param ty i) 0) rt) (setq in-param 1)))
          (when (= in-param 0) (return-from mng-func-abitag rt))))))
  0)

(defun mng-targ-list (sp depth)
  "emit Itanium <template-args> I...E for specialization index SP"
  (declare (type (unsigned-byte 32) sp depth))
  (let ((args (aref *sp-args* sp)) (nargs (aref *sp-nargs* sp)))
    (declare (type (unsigned-byte 32) args nargs))
    (mng-byte 73) ; 'I'
    (dotimes (j nargs)
      (let ((ak (pl args (* 2 j))) (av (pl args (+ (* 2 j) 1))))
        (declare (type (unsigned-byte 32) ak av))
        (cond
          ((= ak +ta-type+) (mng-type av (+ depth 1)))
          ((= ak +ta-val+)
           (let* ((vty (aref *tv-ty* av)) (val (aref *tv-val* av))
                  (sg (and (or (arith-p vty) (enum-p vty)) (a-signed (int-arith vty)))))
             (declare (type (unsigned-byte 32) vty) (type (unsigned-byte 64) val))
             (mng-byte 76) ; 'L'
             (mng-type (unqual vty) (+ depth 1))
             (if (and sg (/= (logand val #x8000000000000000) 0))
                 (progn (mng-byte 110) ; 'n'
                        (mng-udec (ldb (byte 64 0) (- 0 val))))
                 (mng-udec val))
             (mng-byte 69))) ; 'E'
          ((= ak +ta-tmpl+) (mng-entity-name av 0 0 0 (+ depth 1)))
          (t (mng-byte 118)))))
    (mng-byte 69)) ; 'E'
  0)

(defun mng-unqual-entity (e ctor-kind depth &optional (extra-abitag 0))
  "emit <unqualified-name> (plus ABI tag and <template-args> with template-name substitution) for entity E"
  (declare (type (unsigned-byte 32) e ctor-kind depth extra-abitag))
  (let ((sym (esym e)) (sp1 0))
    (declare (type (unsigned-byte 32) sym sp1))
    (when (and (= ctor-kind 0) (/= sym +sym-ctor+) (not (eflag e +ef-ctor+)) (not (eflag e +ef-dtor+)))
      (setq sp1 (mng-find-spec e)))
    (cond
      ((= ctor-kind 1) (mng-lit "C1"))
      ((= ctor-kind 2) (mng-lit "C2"))
      ((= ctor-kind 3) (mng-lit "D1"))
      ((= ctor-kind 4) (mng-lit "D2"))
      ((= ctor-kind 5) (mng-lit "D0"))
      ((or (= sym +sym-ctor+) (eflag e +ef-ctor+)) (mng-lit "C1"))
      ((or (= sym +sym-dtor+) (eflag e +ef-dtor+)) (mng-lit "D1"))
      ((and (>= sym +sym-conv+) (< sym +sym-ctor+))
       (mng-lit "cv")
       (mng-type (fn-ret (etype e)) (+ depth 1)))
      ((and (>= sym +sym-udl+) (< sym +sym-conv+))
       (mng-lit "li")
       (mng-source-name (- sym +sym-udl+)))
      ((and (>= sym +sym-op+) (< sym +sym-udl+))
       (let ((op (- sym +sym-op+)))
         (declare (type (unsigned-byte 32) op))
         (cond ((= op +op-call+) (mng-lit "cl"))
               ((= op +op-index+) (mng-lit "ix"))
               ((= op +op-new+) (mng-lit "nw"))
               ((= op +op-new-arr+) (mng-lit "na"))
               ((= op +op-del+) (mng-lit "dl"))
               ((= op +op-del-arr+) (mng-lit "da"))
               (t (let ((unary (if (and (= (ek e) +e-func+) (<= (fn-nparams (etype e)) (if (eflag e +ef-member+) 0 1))) 1 0)))
                    (declare (type (unsigned-byte 32) unary))
                    (mng-op-code op unary))))))
      ((and (= (ek e) +e-namespace+) (= sym 0)) (mng-lit "12_GLOBAL__N_1"))
      ((= sym 0) (mng-unnamed-tag e))
      (t (mng-source-name sym)))
    (when (/= (ek e) +e-namespace+)
      (let ((tag (if (/= extra-abitag 0) extra-abitag (entity-abitag e))))
        (declare (type (unsigned-byte 32) tag))
        (when (/= tag 0) (mng-abitag-emit tag))))
    (when (/= sp1 0)
      (let ((tmpl (aref *sp-tmpl* (- sp1 1))))
        (declare (type (unsigned-byte 32) tmpl))
        ;; Itanium ABI 5.1.8: template-name prefix before I...E is a substitution candidate (except Sa/Sb)
        (when (and (/= tmpl 0) (= (mng-std-abbrev-tmpl tmpl) 0))
          (mng-sub-add 3 tmpl))
        (mng-targ-list (- sp1 1) depth)))))

(defun mng-entity-name (e ctor-kind cv-qual ref-qual &optional (depth 0) (extra-abitag 0))
  "emit Itanium <name> for entity E with longest-prefix substitution and standard abbreviations"
  (declare (type (unsigned-byte 32) e ctor-kind cv-qual ref-qual depth extra-abitag))
  (when (and (= ctor-kind 0) (= cv-qual 0) (= ref-qual 0))
    (let ((eab (mng-std-abbrev-entity e)))
      (declare (type (unsigned-byte 32) eab))
      (when (/= eab 0)
        (mng-emit-std-abbrev eab)
        (return-from mng-entity-name)))
    (let ((sp1 (mng-find-spec e)))
      (declare (type (unsigned-byte 32) sp1))
      (when (/= sp1 0)
        (let* ((tmpl (aref *sp-tmpl* (- sp1 1)))
               (tab (mng-std-abbrev-tmpl tmpl))
               (ft (if (= tab 0) (mng-sub-find 3 tmpl) 0)))
          (declare (type (unsigned-byte 32) tmpl tab ft))
          (cond ((/= tab 0)
                 (mng-emit-std-abbrev tab)
                 (mng-targ-list (- sp1 1) depth)
                 (return-from mng-entity-name))
                ((/= ft 0)
                 ;; Itanium ABI 5.1.5: <unscoped-template-name> (global or direct std::) has no N...E;
                 ;; nested <template-prefix> (e.g. std::chrono::duration) MUST wrap in N <sub-prefix> <targs> E
                 (let* ((base (* (min depth 63) 16))
                        (n (mng-collect-scopes (aref *en-scope* e) base))
                        (nested (or (> n 1)
                                    (and (= n 1)
                                         (not (and (= (sk (aref *mng-chain* base)) +s-namespace+)
                                                   (mng-is-std-ns-p (aref *s2-entity* (aref *mng-chain* base)))))))))
                   (declare (type (unsigned-byte 32) base n))
                   (when nested (mng-byte 78)) ; 'N'
                   (mng-sub-emit ft)
                   (mng-targ-list (- sp1 1) depth)
                   (when nested (mng-byte 69))) ; 'E'
                 (return-from mng-entity-name)))))))
  (let* ((base (* (min depth 63) 16))
         (sc (aref *en-scope* e))
         (fsc (if (< depth 8) (mng-enclosing-fn-scope sc) 0)))
    (declare (type (unsigned-byte 32) base sc fsc))
    ;; [basic.link]/7: a block-scope non-member function declaration names a function in the enclosing namespace
    (when (and (/= fsc 0) (= (ek e) +e-func+) (not (eflag e +ef-member+)))
      (let ((ns (sparent fsc)))
        (declare (type (unsigned-byte 32) ns))
        (loop while (and (/= ns 0) (/= (sk ns) +s-namespace+))
              do (setq ns (sparent ns)))
        (setq sc (if (/= ns 0) ns +global2+) fsc 0)))
    (when (/= fsc 0)
      (let* ((fn (aref *s2-entity* fsc))
             (fty (etype fn))
             (fck (cond ((eflag fn +ef-ctor+) 1) ((eflag fn +ef-dtor+) 4) (t 0)))
             (fcv (if (and (/= fty 0) (fn-flag fty +fn-const+)) 1 0))
             (frq (cond ((and (/= fty 0) (fn-flag fty +fn-rref+)) 2)
                        ((and (/= fty 0) (fn-flag fty +fn-lref+)) 1)
                        (t 0)))
             (n (mng-collect-scopes sc base fsc)))
        (declare (type (unsigned-byte 32) fn fty fck fcv frq n))
        (mng-byte 90) ; 'Z'
        (mng-entity-name fn fck fcv frq (+ depth 1) 0)
        (when (/= fty 0)
          (when (and (/= (mng-find-spec fn) 0) (= fck 0))
            (mng-type (fn-ret fty) (+ depth 1)))
          (mng-bare-params fty (+ depth 1)))
        (mng-byte 69) ; 'E'
        (if (and (= n 0) (= cv-qual 0) (= ref-qual 0))
            (mng-unqual-entity e ctor-kind (+ depth 1) extra-abitag)
            (progn
              (mng-byte 78) ; 'N'
              (when (/= (logand cv-qual 2) 0) (mng-byte 86))
              (when (/= (logand cv-qual 1) 0) (mng-byte 75))
              (case ref-qual
                (1 (mng-byte 82))
                (2 (mng-byte 79)))
              (loop for i from 0 below n
                    do (let ((se (aref *s2-entity* (aref *mng-chain* (+ base i)))))
                         (declare (type (unsigned-byte 32) se))
                         (when (/= se 0)
                           (if (= (esym se) 0) (mng-unnamed-tag se) (mng-source-name (esym se)))
                           (mng-sub-add 2 se))))
              (mng-unqual-entity e ctor-kind (+ depth 1) extra-abitag)
              (mng-byte 69)))
        (return-from mng-entity-name)))
    (let ((n (mng-collect-scopes sc base)))
      (declare (type (unsigned-byte 32) n))
    (cond
      ((and (= n 0) (= cv-qual 0) (= ref-qual 0))
       (mng-unqual-entity e ctor-kind depth extra-abitag))
      ((and (= n 1) (= cv-qual 0) (= ref-qual 0)
            (= (sk (aref *mng-chain* base)) +s-namespace+)
            (mng-is-std-ns-p (aref *s2-entity* (aref *mng-chain* base))))
       (mng-lit "St")
       (mng-unqual-entity e ctor-kind depth extra-abitag))
      (t
       (mng-byte 78) ; 'N'
       (when (/= (logand cv-qual 2) 0) (mng-byte 86)) ; 'V'
       (when (/= (logand cv-qual 1) 0) (mng-byte 75)) ; 'K'
       (cond ((= ref-qual 1) (mng-byte 82))           ; 'R'
             ((= ref-qual 2) (mng-byte 79)))          ; 'O'
       ;; Itanium ABI 5.1.8: match the LONGEST prefix already in the substitution table (or std abbrev)
       (let ((start 0) (matched 0))
         (declare (type (unsigned-byte 32) start matched))
         (loop for k from (- n 1) downto 0
               do (let* ((sk-s (aref *mng-chain* (+ base k))) (sk-e (aref *s2-entity* sk-s))
                         (f (if (/= sk-e 0) (mng-sub-find 2 sk-e) 0))
                         (ab (if (and (= f 0) (/= sk-e 0)) (mng-std-abbrev-entity sk-e) 0)))
                    (declare (type (unsigned-byte 32) sk-s sk-e f ab))
                    (cond ((/= f 0)
                           (mng-sub-emit f)
                           (setq start (+ k 1) matched 1)
                           (return))
                          ((/= ab 0)
                           (mng-emit-std-abbrev ab)
                           (setq start (+ k 1) matched 1)
                           (return)))))
         (when (and (= matched 0) (> n 0) (= (sk (aref *mng-chain* base)) +s-namespace+)
                    (mng-is-std-ns-p (aref *s2-entity* (aref *mng-chain* base))))
           ;; Do not emit St before Sa (std::allocator) or Sb (std::basic_string) in <nested-name>
           (let ((skip-st 0))
             (declare (type (unsigned-byte 32) skip-st))
             (when (>= n 2)
               (let* ((se1 (aref *s2-entity* (aref *mng-chain* (+ base 1))))
                      (sp1 (if (/= se1 0) (mng-find-spec se1) 0)))
                 (declare (type (unsigned-byte 32) se1 sp1))
                 (when (and (/= sp1 0) (/= (mng-std-abbrev-tmpl (aref *sp-tmpl* (- sp1 1))) 0))
                   (setq skip-st 1))))
             (when (= skip-st 0) (mng-lit "St"))
             (setq start 1)))
         (loop for i from start below n
               do (let* ((s (aref *mng-chain* (+ base i))) (se (aref *s2-entity* s)))
                    (declare (type (unsigned-byte 32) s se))
                    (cond
                      ((or (= se 0) (and (= (ek se) +e-namespace+) (= (esym se) 0)))
                       (mng-lit "12_GLOBAL__N_1")
                       (when (/= se 0) (mng-sub-add 2 se)))
                      (t
                       (let ((sp1 (mng-find-spec se)))
                         (declare (type (unsigned-byte 32) sp1))
                         (if (/= sp1 0)
                             (let* ((tmpl (aref *sp-tmpl* (- sp1 1)))
                                    (tab (mng-std-abbrev-tmpl tmpl)))
                               (declare (type (unsigned-byte 32) tmpl tab))
                               (if (/= tab 0)
                                   (mng-emit-std-abbrev tab)
                                   (progn
                                     (mng-source-name (esym se))
                                     (let ((tg (entity-abitag se)))
                                       (declare (type (unsigned-byte 32) tg))
                                       (when (/= tg 0) (mng-abitag-emit tg)))
                                     (when (/= tmpl 0) (mng-sub-add 3 tmpl))))
                               (mng-targ-list (- sp1 1) (+ depth 1)))
                             (progn
                               (if (= (esym se) 0) (mng-unnamed-tag se) (mng-source-name (esym se)))
                               (when (/= (ek se) +e-namespace+)
                                 (let ((tg (entity-abitag se)))
                                   (declare (type (unsigned-byte 32) tg))
                                   (when (/= tg 0) (mng-abitag-emit tg)))))))
                       (mng-sub-add 2 se))))))
       (mng-unqual-entity e ctor-kind depth extra-abitag)
       (mng-byte 69)))))) ; 'E'

;;; ---- type mangling ------------------------------------------------------------------------------

;; Active function-template parameter substitution for mangling templates with (etype tmpl) = 0
;; (e.g. trailing return types `auto f(...) -> Char` / `-> thousands_sep_result<Char>`)
(defarray *mng-tp-ty* 8)
(defvar *mng-tp-mask* 0)
(defvar *mng-tp-cnt* 0)
(declaim (type (unsigned-byte 32) *mng-tp-mask* *mng-tp-cnt*))

(defun mng-tok-has-sym-p (lo hi sym)
  "true if token range LO..HI contains identifier SYM"
  (declare (type (unsigned-byte 32) lo hi sym))
  (let ((j lo))
    (declare (type (unsigned-byte 32) j))
    (loop while (< j hi)
          do (when (and (= (tk j) +k-ident+) (= (sym-at j) sym))
               (return-from mng-tok-has-sym-p t))
             (setq j (+ j 1))))
  nil)

(defun mng-tparam-match (u)
  "if unqualified type U matches an active template param in *MNG-TP-MASK*, return 1 + param index, else 0"
  (declare (type (unsigned-byte 32) u))
  (when (/= *mng-tp-mask* 0)
    (dotimes (i *mng-tp-cnt*)
      (when (and (/= (logand *mng-tp-mask* (ash 1 i)) 0)
                 (= (aref *mng-tp-ty* i) u))
        (return-from mng-tparam-match (+ i 1)))))
  0)

(defun mng-type (ty depth)
  "emit Itanium <type> encoding for TY"
  (declare (type (unsigned-byte 32) ty depth))
  (when (> depth 64) (mng-byte 118) (return-from mng-type 0))
  (let ((q (cv ty)) (u (unqual ty)) (k (tkind ty)))
    (declare (type (unsigned-byte 32) q u k))
    (cond
      ((/= q 0)
       (let* ((tpm (mng-tparam-match u))
              (skey (if (/= tpm 0) (add-cv (mk0 +tk-tparam+ (- tpm 1)) q) ty))
              (f (mng-sub-find 1 skey)))
         (declare (type (unsigned-byte 32) tpm skey f))
         (if (/= f 0)
             (mng-sub-emit f)
             (progn
               (when (/= (logand q 2) 0) (mng-byte 86)) ; 'V'
               (when (/= (logand q 1) 0) (mng-byte 75)) ; 'K'
               (mng-type u (+ depth 1))
               (mng-sub-add 1 skey)))))
      ((/= (mng-tparam-match u) 0)
       (let* ((idx (- (mng-tparam-match u) 1))
              (tpty (mk0 +tk-tparam+ idx))
              (f (mng-sub-find 1 tpty)))
         (declare (type (unsigned-byte 32) idx tpty f))
         (if (/= f 0)
             (mng-sub-emit f)
             (progn
               (mng-byte 84) ; 'T'
               (mng-base36 idx)
               (mng-sub-add 1 tpty)))))
      ((= k +tk-void+) (mng-byte 118))       ; 'v'
      ((= k +tk-nullptr+) (mng-lit "Dn"))
      ((= k +tk-arith+) (mng-arith (ta ty)))
      ((= k +tk-tparam+)
       (let ((f (mng-sub-find 1 ty)))
         (declare (type (unsigned-byte 32) f))
         (if (/= f 0)
             (mng-sub-emit f)
             (progn
               (mng-byte 84) ; 'T'
               (mng-base36 (ta ty))
               (mng-sub-add 1 ty)))))
      ((or (= k +tk-ptr+) (= k +tk-lref+) (= k +tk-rref+))
       (let ((f (mng-sub-find 1 ty)))
         (declare (type (unsigned-byte 32) f))
         (if (/= f 0)
             (mng-sub-emit f)
             (progn
               (cond ((= k +tk-ptr+) (mng-byte 80))   ; 'P'
                     ((= k +tk-lref+) (mng-byte 82))  ; 'R'
                     (t (mng-byte 79)))               ; 'O'
               (mng-type (elem ty) (+ depth 1))
               (mng-sub-add 1 ty)))))
      ((= k +tk-array+)
       (let ((f (mng-sub-find 1 ty)))
         (declare (type (unsigned-byte 32) f))
         (if (/= f 0)
             (mng-sub-emit f)
             (progn
               (mng-byte 65) ; 'A'
               (when (and (/= (ta ty) +no-bound+) (/= (ta ty) +dep-bound+))
                 (mng-udec (ta ty)))
               (mng-byte 95) ; '_'
               (mng-type (elem ty) (+ depth 1))
               (mng-sub-add 1 ty)))))
      ((= k +tk-vector+)
       (let ((f (mng-sub-find 1 ty)))
         (declare (type (unsigned-byte 32) f))
         (if (/= f 0)
             (mng-sub-emit f)
             (progn
               (mng-lit "Dv")
               (mng-udec (ta ty))
               (mng-byte 95)
               (mng-type (elem ty) (+ depth 1))
               (mng-sub-add 1 ty)))))
      ((= k +tk-func+)
       (let ((f (mng-sub-find 1 ty)))
         (declare (type (unsigned-byte 32) f))
         (if (/= f 0)
             (mng-sub-emit f)
             (progn
               (mng-byte 70) ; 'F'
               (mng-type (fn-ret ty) (+ depth 1))
               (mng-bare-params ty (+ depth 1))
               (mng-byte 69) ; 'E'
               (mng-sub-add 1 ty)))))
      ((or (= k +tk-class+) (= k +tk-enum+))
       (let* ((ce (ta ty)) (ab (mng-std-abbrev-entity ce)))
         (declare (type (unsigned-byte 32) ce ab))
         (cond
           ((/= ab 0) (mng-emit-std-abbrev ab))
           (t
            (let ((f (mng-sub-find 2 ce)))
              (declare (type (unsigned-byte 32) f))
              (if (/= f 0)
                  (mng-sub-emit f)
                  (progn
                    (mng-entity-name ce 0 0 0 (+ depth 1))
                    (mng-sub-add 2 ce))))))))
      (t (mng-byte 118))))
  0)

(defun mng-bare-params (fty depth)
  "emit <bare-function-type> parameter encodings for function type FTY"
  (declare (type (unsigned-byte 32) fty depth))
  (let ((np (fn-nparams fty)))
    (declare (type (unsigned-byte 32) np))
    (if (and (= np 0) (not (fn-flag fty +fn-variadic+)))
        (mng-byte 118) ; 'v'
        (progn
          (dotimes (i np) (mng-type (fn-param fty i) depth))
          (when (fn-flag fty +fn-variadic+) (mng-byte 122))))) ; 'z'
  0)

;;; ---- top-level mangling entry points ------------------------------------------------------------

(defun mng-function-sym (f &optional (ctor-kind 0))
  "return the interned xcc symbol for C++ function entity F (unmangled for main, extern \"C\", or __asm(\"label\"))"
  (declare (type (unsigned-byte 32) f ctor-kind))
  (let ((al (entity-asmlabel f)))
    (declare (type (unsigned-byte 32) al))
    (when (/= al 0) (return-from mng-function-sym al)))
  (when (or (eflag f +ef-cname+)
            (and (= (aref *en-scope* f) +global2+) (= (esym f) (main-sym))))
    (return-from mng-function-sym (esym f)))
  (let* ((s (xcc::tx xcc::nscr)) (ty (etype f)) (spec (mng-find-spec f))
         (ab (mng-func-abitag f spec))
         (sig-ty ty))
    (declare (type (unsigned-byte 32) s ty spec ab sig-ty))
    ;; Itanium ABI 5.1.6: function template specializations mangle signature using template params (T_, T0_, ...)
    (when (/= spec 0)
      (let ((tmpl (aref *sp-tmpl* (- spec 1))))
        (declare (type (unsigned-byte 32) tmpl))
        (when (and (/= tmpl 0) (= (ek tmpl) +e-ftmpl+) (/= (etype tmpl) 0)
                   (func-p (etype tmpl)) (= (fn-nparams (etype tmpl)) (fn-nparams ty)))
          (setq sig-ty (etype tmpl)))))
    (setq *mng-nsub* 0)
    (mng-lit "_Z")
    (let ((cvq (logior (if (fn-flag ty +fn-const+) 1 0)
                       (if (fn-flag ty +fn-volatile+) 2 0)))
          (rq (cond ((fn-flag ty +fn-lref+) 1) ((fn-flag ty +fn-rref+) 2) (t 0))))
      (declare (type (unsigned-byte 32) cvq rq))
      (mng-entity-name f ctor-kind cvq rq 0 ab))
    ;; Itanium ABI 5.1.4 & 5.1.6: function template specializations encode return type (except ctors/dtors)
    ;; and use T_/T0_ for template parameters even when (etype tmpl) = 0 (trailing / dependent return types)
    (setq *mng-tp-mask* 0 *mng-tp-cnt* 0)
    (let ((tp-fallback 0) (tn 0) (dp 0) (ret-mask 0))
      (declare (type (unsigned-byte 32) tp-fallback tn dp ret-mask))
      (when (and (/= spec 0) (= sig-ty ty))
        (let ((tmpl (aref *sp-tmpl* (- spec 1))))
          (declare (type (unsigned-byte 32) tmpl))
          (when (and (/= tmpl 0) (= (ek tmpl) +e-ftmpl+) (= (etype tmpl) 0))
            (setq tn (aref *en-node* tmpl))
            (let ((cnt (aref *en-size* tmpl))
                  (sp-args (aref *sp-args* (- spec 1)))
                  (sp-n (aref *sp-nargs* (- spec 1))))
              (declare (type (unsigned-byte 32) cnt sp-args sp-n))
              (when (and (/= tn 0) (> cnt 0) (<= cnt 8) (= cnt sp-n))
                (setq *mng-tp-cnt* cnt tp-fallback 1)
                (dotimes (j cnt)
                  (if (= (pl sp-args (* 2 j)) +ta-type+)
                      (setf (aref *mng-tp-ty* j) (unqual (pl sp-args (+ (* 2 j) 1))))
                      (setf (aref *mng-tp-ty* j) 0)))
                (let* ((decl (last-kid tn)) (sc (spec-count decl)) (d (if (< sc (nn decl)) (kid decl sc) 0)))
                  (declare (type (unsigned-byte 32) decl sc d))
                  (when (/= d 0) (setq dp (declarator-params-node d)))
                  ;; check return type tokens (specs before declarator, plus trailing return type if present)
                  (dotimes (j cnt)
                    (let ((psym (tparam-name-sym (kid tn j))))
                      (declare (type (unsigned-byte 32) psym))
                      (when (and (/= psym 0) (/= (aref *mng-tp-ty* j) 0))
                        (when (and (> sc 0) (mng-tok-has-sym-p (t0 decl) (t0 d) psym))
                          (setq ret-mask (logior ret-mask (ash 1 j))))
                        (when (/= dp 0)
                          (dotimes (k (nn dp))
                            (let ((ck (kid dp k)))
                              (declare (type (unsigned-byte 32) ck))
                              (when (and (= (nk ck) +n-trailing+) (mng-tok-has-sym-p (t0 ck) (t1 ck) psym))
                                (setq ret-mask (logior ret-mask (ash 1 j))))))))))))))))
      (when (and (/= spec 0) (= ctor-kind 0) (not (eflag f +ef-ctor+)) (not (eflag f +ef-dtor+)))
        (setq *mng-tp-mask* ret-mask)
        (mng-type (fn-ret sig-ty) 0)
        (setq *mng-tp-mask* 0))
      (if (and (= tp-fallback 1) (/= dp 0))
          (let ((np (fn-nparams sig-ty)) (pi 0))
            (declare (type (unsigned-byte 32) np pi))
            (if (and (= np 0) (not (fn-flag sig-ty +fn-variadic+)))
                (mng-byte 118)
                (progn
                  (dotimes (k (nn dp))
                    (let ((ck (kid dp k)))
                      (declare (type (unsigned-byte 32) ck))
                      (when (and (= (nk ck) +n-param+) (< pi np))
                        (let ((pm 0))
                          (declare (type (unsigned-byte 32) pm))
                          (dotimes (j *mng-tp-cnt*)
                            (let ((psym (tparam-name-sym (kid tn j))))
                              (declare (type (unsigned-byte 32) psym))
                              (when (and (/= psym 0) (/= (aref *mng-tp-ty* j) 0)
                                         (mng-tok-has-sym-p (t0 ck) (t1 ck) psym))
                                (setq pm (logior pm (ash 1 j))))))
                          (setq *mng-tp-mask* pm)
                          (mng-type (fn-param sig-ty pi) 0)
                          (setq *mng-tp-mask* 0 pi (+ pi 1))))))
                  (loop while (< pi np) do (mng-type (fn-param sig-ty pi) 0) (setq pi (+ pi 1)))
                  (when (fn-flag sig-ty +fn-variadic+) (mng-byte 122)))))
          (mng-bare-params sig-ty 0)))
    (setq *mng-tp-mask* 0 *mng-tp-cnt* 0)
    (let ((sym (xcc::sym-intern-scr s (- (xcc::tx xcc::nscr) s))))
      (declare (type (unsigned-byte 32) sym))
      (setf (xcc::tx xcc::nscr) s)
      sym)))

(defun mng-var-sym (v)
  "return the interned xcc symbol for C++ variable entity V (unmangled at global scope, extern \"C\", or __asm(\"label\"))"
  (declare (type (unsigned-byte 32) v))
  (let ((al (entity-asmlabel v)))
    (declare (type (unsigned-byte 32) al))
    (when (/= al 0) (return-from mng-var-sym al)))
  (when (or (eflag v +ef-cname+) (= (aref *en-scope* v) +global2+))
    (return-from mng-var-sym (esym v)))
  (let ((s (xcc::tx xcc::nscr)))
    (declare (type (unsigned-byte 32) s))
    (setq *mng-nsub* 0)
    (mng-lit "_Z")
    (mng-entity-name v 0 0 0)
    (let ((sym (xcc::sym-intern-scr s (- (xcc::tx xcc::nscr) s))))
      (declare (type (unsigned-byte 32) sym))
      (setf (xcc::tx xcc::nscr) s)
      sym)))

(defun mng-special-sym (e tag)
  "return interned symbol for Itanium special object: TAG 1=vtable(_ZTV), 2=typeinfo(_ZTI), 3=tname(_ZTS), 4=guard(_ZGV)"
  (declare (type (unsigned-byte 32) e tag))
  (let ((s (xcc::tx xcc::nscr)))
    (declare (type (unsigned-byte 32) s))
    (setq *mng-nsub* 0)
    (case tag
      (1 (mng-lit "_ZTV"))
      (2 (mng-lit "_ZTI"))
      (3 (mng-lit "_ZTS"))
      (t (mng-lit "_ZGV")))
    (mng-entity-name e 0 0 0)
    (let ((sym (xcc::sym-intern-scr s (- (xcc::tx xcc::nscr) s))))
      (declare (type (unsigned-byte 32) sym))
      (setf (xcc::tx xcc::nscr) s)
      sym)))

(defun mng-size-type ()
  "target size_t arithmetic type derived from target pointer/long/int widths"
  (let ((psz (xcc::tg-size-ptr *cxx-tg*)))
    (declare (type (unsigned-byte 32) psz))
    (arith (cond ((= psz (xcc::tg-size-long *cxx-tg*)) +a-ulong+)
                 ((= psz (xcc::tg-size-int *cxx-tg*)) +a-uint+)
                 (t +a-ullong+)))))

(defun mng-alloc-sym (kind)
  "Itanium-mangle standard global allocation/deallocation symbol: 0=new(_Znw<sz>), 1=new[](_Zna<sz>), 2=delete(_ZdlPv), 3=delete[](_ZdaPv)"
  (declare (type (unsigned-byte 32) kind))
  (let ((s (xcc::tx xcc::nscr)))
    (declare (type (unsigned-byte 32) s))
    (setq *mng-nsub* 0)
    (case kind
      (0
        (mng-lit "_Znw")
        (mng-type (mng-size-type) 0))
      (1
        (mng-lit "_Zna")
        (mng-type (mng-size-type) 0))
      (2 (mng-lit "_ZdlPv"))
      (t (mng-lit "_ZdaPv")))
    (let ((sym (xcc::sym-intern-scr s (- (xcc::tx xcc::nscr) s))))
      (declare (type (unsigned-byte 32) sym))
      (setf (xcc::tx xcc::nscr) s)
      sym)))

(defun mng-builtin-op (is-del x)
  "Itanium-mangle __builtin_operator_new (IS-DEL=0) or __builtin_operator_delete (IS-DEL=1) call X"
  (declare (type (unsigned-byte 32) is-del x))
  (let ((s (xcc::tx xcc::nscr)) (n (xn x)) (sz (mng-size-type)))
    (declare (type (unsigned-byte 32) s n sz))
    (setq *mng-nsub* 0)
    (cond
      ((= is-del 0)
       (mng-lit "_Znw")
       (mng-type sz 0)
       (loop for i from 1 below n do (mng-type (unqual (xty (xk x i))) 0)))
      (t
       (mng-lit "_ZdlPv")
       (loop for i from 1 below n
             do (let ((at (unqual (xty (xk x i)))))
                  (declare (type (unsigned-byte 32) at))
                  (mng-type (if (enum-p at) at sz) 0)))))
    (let ((sym (xcc::sym-intern-scr s (- (xcc::tx xcc::nscr) s))))
      (declare (type (unsigned-byte 32) sym))
      (setf (xcc::tx xcc::nscr) s)
      sym)))
