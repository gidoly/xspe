;;;; pdecl.lisp - xcc's C parser: what a declaration means (parse.c's)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the actions of cgram.lisp's declarations call, on parse.lisp's state: the specifiers' type, the layout
;;;; of structs, and the symbols a declarator makes. The specifiers come back in the ds store (parse.c's struct
;;;; dspec, and a declarator's name and token), which a rule copies before it parses more.

(in-package :xcc)

(defstore ds *ds*
  ;; parse.c's struct dspec: the type, the storage class (116 typedef, 115 static, 101 extern), register,
  ;; thread-local, inline, _Noreturn, constexpr, alignas (0 none)
  (ty) (stc) (reg) (tls) (inl) (noret) (cexpr) (align)
  ;; declarator's name and its token
  (name) (ntok))
(defaccess ds *ds*)

(defun spush (v)
  (declare (type (unsigned-byte 32) v))
  (if (>= (ps nstk) +stk-cap+) (xcc-full-sub +full-ast+ 4) (setf (ps stk (ps nstk)) v (ps nstk) (+ (ps nstk) 1))))

(defun spec-finish (nlong nsigned nunsigned ncomplex base q any bitn ty0 stc reg tls inl noret cexpr align)
  "the declaration specifiers, counted by the grammar, into the ds store (parse.c's decl_spec)"
  (declare (type (unsigned-byte 32) nlong nsigned nunsigned ncomplex q any ty0 stc reg tls inl noret cexpr align)
           (type (signed-byte 32) base) (type (signed-byte 64) bitn))
  (let ((ty ty0))
    (declare (type (unsigned-byte 32) ty))
    (when (and (= any 0) (= *implicit* 0)) (perr "expected a declaration"))   ; C90: no specifier is int
    (when (> bitn 0)
      (when (and (= nunsigned 0) (< bitn 2)) (perr "_BitInt(" (:dec bitn) "): a signed one needs 2 bits or more"))
      (setq ty (ct-bitint bitn nunsigned)))
    (when (= ty 0)
      (setq ty (ct-basic
                (case base
                  (0 +ct-void+)
                  (1 (cond ((= nunsigned 1) +ct-uchar+) ((= nsigned 1) +ct-schar+) (t +ct-char+)))
                  (2 (if (= nunsigned 1) +ct-ushort+ +ct-short+))
                  (4 +ct-float+)
                  (5 (if (> nlong 0) +ct-ldouble+ +ct-double+))
                  (6 +ct-bool+)
                  (t (cond ((>= nlong 2) (if (= nunsigned 1) +ct-ullong+ +ct-llong+))
                           ((= nlong 1) (if (= nunsigned 1) +ct-ulong+ +ct-long+))
                           (t (if (= nunsigned 1) +ct-uint+ +ct-int+))))))))
    (when (= ncomplex 1)
      (let ((k (ct kind (ct uq ty))))
        (declare (type (unsigned-byte 32) k))
        (when (and (/= k +ct-float+) (/= k +ct-double+) (/= k +ct-ldouble+)) (setq ty (ct-basic +ct-double+)))
        (setq ty (ct-complex ty))))
    (setf (ds ty) (if (/= q 0) (ct-qualified ty q) ty) (ds stc) stc (ds reg) reg (ds tls) tls (ds inl) inl (ds noret) noret
          (ds cexpr) cexpr (ds align) align)))

(defun need-const-msg (what)
  (declare (type (unsigned-byte 32) what))
  (case what
    (0 (perr "static_assert needs an integer constant"))
    (1 (perr "_BitInt's width needs an integer constant"))
    (2 (perr "alignas needs an integer constant"))
    (t (perr "an array designator needs an integer constant"))))

(defun need-value (what e)
  "the integer constant expression E in the place of WHAT (0 static_assert, 1 _BitInt's width, 2 alignas, 3 an
   array designator)"
  (declare (type (unsigned-byte 32) what e))
  (if (= (const-int e) 1) *cv* (progn (need-const-msg what) 0)))

(defun bitint-checked (n)
  (declare (type (signed-byte 64) n))
  (when (or (< n 1) (> n 64)) (perr "_BitInt(" (:dec n) "): a width from 1 to 64 is needed"))
  n)

(defun alignment-of (v)
  "alignas's alignment V, checked"
  (declare (type (signed-byte 64) v))
  (when (or (< v 0) (/= (logand v (- v 1)) 0)) (perr "alignas(" (:dec v) "): a power of two is needed"))
  (if (and (ps-ok) (<= v #xFFFFFFFF)) v 0))

(defun struct-layout (kind ty mk nf salign spacked spack)
  "lay out the struct or union TY of NF members, 5 entries each on the stack from MK: its own alignment SALIGN,
   SPACKED, and #pragma pack's SPACK"
  (declare (type (unsigned-byte 32) kind ty mk nf salign spack) (type (unsigned-byte 8) spacked))
  (let ((off 0) (align 1) (maxsz 0))
    (declare (type (unsigned-byte 32) off align maxsz))
      ;; Struct/union layout:
      ;; - #pragma pack(N) caps member alignment (including aligned/_Alignas) to N, matching GCC, clang, and MinGW.
      ;; - System V bit-fields pack into the storage unit of their type unless packed or under #pragma pack(N)
      ;;   (which packs directly at bitpos with no gap); :0 aligns bitpos to the natural type alignment; named
      ;;   bit-fields raise struct alignment, unnamed ones do not.
      ;; - Windows (Microsoft / MinGW) bit-fields allocate whole storage units of sizeof(T) bytes, sharing a unit
      ;;   only with an immediately preceding bit-field of the same sizeof(T) that has room; both named and
      ;;   unnamed non-zero bit-fields raise struct alignment; :0 closes an active bit-field unit and aligns to
      ;;   natural type alignment (raising struct alignment), and is a no-op outside a bit-field run.
      (let ((fst (ct nfl)) (bitpos 0) (nreal 0) (win-bf (if (tg-win-p (ct tg)) 1 0))
            (bf-usz 0) (bf-uoff 0) (bf-ubits 0))
        (declare (type (unsigned-byte 32) fst nreal bf-usz bf-uoff bf-ubits)
                 (type (unsigned-byte 64) bitpos) (type (unsigned-byte 8) win-bf))
        (dotimes (k nf)
          (let* ((at (+ mk (* 5 k))) (fname (ps stk at)) (fty (ps stk (+ at 1))) (fa (ps stk (+ at 2)))
                 (fw1 (ps stk (+ at 3))) (fpk (if (or (= spacked 1) (/= (ps stk (+ at 4)) 0)) 1 0))
                 (sz (ct size fty)) (nat-al (if (= (ct align fty) 0) 1 (ct align fty))) (al nat-al))
            (declare (type (unsigned-byte 32) at fname fty fa fw1 sz nat-al al) (type (unsigned-byte 8) fpk))
            (when (ct-vla-p fty) (perr "a member of variable length is not taken"))
            (when (> (+ (floor bitpos 8) sz al) #xFFFFFFF0) (perr "a struct of 4 GiB or more is not taken"))
            (if (= fpk 1)
                (setq al (if (> fa 0) fa 1))
                (when (> fa al) (setq al fa)))
            (when (and (> spack 0) (> al spack)) (setq al spack))
            (cond
              ((and (= kind +ct-struct+) (> fw1 0) (= win-bf 1))
               (let ((w (- fw1 1)))
                 (declare (type (unsigned-byte 32) w))
                 (cond
                   ((= w 0)
                    (when (> bf-usz 0)
                      (setq bf-usz 0 bf-ubits 0
                            off (* (floor (+ off nat-al -1) nat-al) nat-al)
                            bitpos (* off 8))
                      (when (> nat-al align) (setq align nat-al))))
                   ((and (= bf-usz sz) (<= (+ bf-ubits w) (* 8 sz)))
                    (when (/= fname 0)
                      (let ((f (ct-field fname fty bf-uoff)))
                        (declare (type (unsigned-byte 32) f))
                        (setf (ct fbits f) w (ct fbit f) (ldb (byte 8 0) bf-ubits))
                        (setq nreal (+ nreal 1))))
                    (setq bf-ubits (+ bf-ubits w)))
                   (t
                    (setq off (* (floor (+ off al -1) al) al)
                          bf-uoff off bf-usz sz bf-ubits w)
                    (when (/= fname 0)
                      (let ((f (ct-field fname fty bf-uoff)))
                        (declare (type (unsigned-byte 32) f))
                        (setf (ct fbits f) w (ct fbit f) 0)
                        (setq nreal (+ nreal 1))))
                    (setq off (+ off sz) bitpos (* off 8))
                    (when (> al align) (setq align al))))))
              ((and (= kind +ct-struct+) (> fw1 0))
               (let ((w (- fw1 1)) (u 0))
                 (declare (type (unsigned-byte 32) w) (type (unsigned-byte 64) u))
                 (cond
                   ((= w 0)
                    (setq bitpos (* (floor (+ bitpos (* 8 nat-al) -1) (* 8 nat-al)) (* 8 nat-al))
                          off (ldb (byte 32 0) (floor (+ bitpos 7) 8))))
                   ((and (or (= fpk 1) (> spack 0)) (= fa 0))
                    (setq u (floor bitpos 8))
                    (when (/= fname 0)
                      (let ((f (ct-field fname fty (ldb (byte 32 0) u))))
                        (declare (type (unsigned-byte 32) f))
                        (setf (ct fbits f) w (ct fbit f) (ldb (byte 8 0) (- bitpos (* 8 u))))
                        (setq nreal (+ nreal 1))
                        (when (> al align) (setq align al))))
                    (setq bitpos (+ bitpos w) off (ldb (byte 32 0) (floor (+ bitpos 7) 8))))
                   (t
                    (setq u (* (floor bitpos (* 8 al)) al))
                    (when (> (+ (- bitpos (* 8 u)) w) (* 8 sz))
                      (setq bitpos (* (floor (+ bitpos (* 8 al) -1) (* 8 al)) (* 8 al)) u (floor bitpos 8)))
                    (when (/= fname 0)
                      (let ((f (ct-field fname fty (ldb (byte 32 0) u))))
                        (declare (type (unsigned-byte 32) f))
                        (setf (ct fbits f) w (ct fbit f) (ldb (byte 8 0) (- bitpos (* 8 u))))
                        (setq nreal (+ nreal 1))
                        (when (> al align) (setq align al))))
                    (setq bitpos (+ bitpos w) off (ldb (byte 32 0) (floor (+ bitpos 7) 8)))))))
              ((= kind +ct-struct+)
               (setq bf-usz 0 bf-ubits 0)
               (setq off (ldb (byte 32 0) (floor (+ bitpos 7) 8)))
               (setq off (* (floor (+ off al -1) al) al))
               (if (= fname 0)
                   ;; flatten anonymous struct/union member's fields at OFF
                   (let ((uq (ct uq fty)))
                     (declare (type (unsigned-byte 32) uq))
                     (when (= (ct variadic uq) 2) (setf (ct variadic ty) 2))
                     (dotimes (j (ct nf uq))
                       (let* ((inf (+ (ct fst uq) j))
                              (nf1 (ct-field (ct fname inf) (ct fty inf) (+ off (ct foff inf)))))
                         (declare (type (unsigned-byte 32) inf nf1))
                         (setf (ct fbits nf1) (ct fbits inf) (ct fbit nf1) (ct fbit inf))
                         (setq nreal (+ nreal 1)))))
                   (progn (ct-field fname fty off) (setq nreal (+ nreal 1))))
               (setq off (+ off sz) bitpos (* off 8))
               (when (> al align) (setq align al)))
              ((> fw1 0)
               (when (and (/= fname 0) (> fw1 1))
                 (let ((f (ct-field fname fty 0)) (w (- fw1 1)))
                   (declare (type (unsigned-byte 32) f w))
                   (setf (ct fbits f) w (ct fbit f) 0)
                   (setq nreal (+ nreal 1))
                   (when (= fpk 1) (setq sz (ash (+ w 7) -3)))
                   (when (> sz maxsz) (setq maxsz sz))
                   (when (> al align) (setq align al)))))
              (t
               (if (= fname 0)
                   (let ((uq (ct uq fty)))
                     (declare (type (unsigned-byte 32) uq))
                     (when (= (ct variadic uq) 2) (setf (ct variadic ty) 2))
                     (dotimes (j (ct nf uq))
                       (let* ((inf (+ (ct fst uq) j))
                              (nf1 (ct-field (ct fname inf) (ct fty inf) (ct foff inf))))
                         (declare (type (unsigned-byte 32) inf nf1))
                         (setf (ct fbits nf1) (ct fbits inf) (ct fbit nf1) (ct fbit inf))
                         (setq nreal (+ nreal 1)))))
                   (progn (ct-field fname fty 0) (setq nreal (+ nreal 1))))
               (when (> sz maxsz) (setq maxsz sz))
               (when (> al align) (setq align al))))))
        (setf (ps nstk) mk)
        (when (= kind +ct-union+) (setq off maxsz))
        (when (> salign align) (setq align salign))
        (setq off (* (floor (+ off align -1) align) align))
        ;; unnamed bit-fields are not members
        (setf (ct fst ty) fst (ct nf ty) nreal (ct size ty) off (ct align ty) align (ct complete ty) 1))))

(defun enum-new (tag fixed)
  "a new enumerated type of TAG, of the underlying type FIXED (0 none)"
  (declare (type (unsigned-byte 32) tag fixed))
  (let ((ty (ct-new +ct-enum+)))
    (declare (type (unsigned-byte 32) ty))
    (setf (ct size ty) (tg-size-int (ct tg)) (ct align ty) (tg-size-int (ct tg)) (ct tag ty) tag)
    (when (/= fixed 0)
      (setf (ct base ty) fixed (ct size ty) (ct size fixed) (ct align ty) (ct size fixed)))
    ty))

(defun nested-decl-paren-p (i)
  "true when '(' at I starts a nested declarator rather than a parameter list (skipping leading attributes/calling-conv)"
  (declare (type (unsigned-byte 32) i))
  (let ((j (+ i 1)))
    (declare (type (unsigned-byte 32) j))
    (loop
      (cond ((or (is-at j "__attribute__") (is-at j "__attribute") (is-at j "__declspec"))
             (setq j (+ j 1))
             (when (is-at j "(")
               (let ((d 1))
                 (declare (type (unsigned-byte 32) d))
                 (setq j (+ j 1))
                 (loop while (and (/= d 0) (/= (tkk j) +ck-eof+))
                       do (cond ((is-at j "(") (setq d (+ d 1)))
                                ((is-at j ")") (setq d (- d 1))))
                          (setq j (+ j 1))))))
            ((and (tg-win-p (ct tg))
                  (or (is-at j "__stdcall") (is-at j "__cdecl") (is-at j "__fastcall") (is-at j "__thiscall")
                      (is-at j "_stdcall") (is-at j "_cdecl") (is-at j "_fastcall") (is-at j "_thiscall")))
             (setq j (+ j 1)))
            ((at-attr j)
             (let ((d 2))
               (declare (type (unsigned-byte 32) d))
               (setq j (+ j 2))
               (loop while (and (/= d 0) (/= (tkk j) +ck-eof+))
                     do (cond ((is-at j "[") (setq d (+ d 1)))
                              ((is-at j "]") (setq d (- d 1))))
                        (setq j (+ j 1)))))
            (t (return))))
    (and (not (starts-type j)) (not (is-at j ")")))))

(defun linkage (again was now)
  "the storage class a name keeps when it is declared again ([C23] 6.2.2): a static one keeps its internal
   linkage, and one declared without extern stays defined here when an extern declaration follows"
  (declare (type (unsigned-byte 32) was now))
  (if (and again (or (= was 115) (and (= was 0) (= now 101)))) was now))

(defun library-prototype (name ty stc)
  "the type of a new function NAME declared as TY: a declaration without a prototype of a library function that has a
   built-in form, with its result, takes its parameters, as GCC's does"
  (declare (type (unsigned-byte 32) name ty stc))
  (if (and (= (ct kind ty) +ct-func+) (= (ct variadic ty) 2) (= (ct nf ty) 0) (/= stc 115) (not (is "{")))
      (let ((b (builtin-symbol name)))
        (declare (type (unsigned-byte 32) b))
        (if (and (/= b 0) (= (type-compatible (ct base (sy ty b)) (ct base ty)) 1)) (sy ty b) ty))
      ty))

(defun builtin-symbol (name)
  "the function __builtin_NAME's symbol, or 0"
  (declare (type (unsigned-byte 32) name))
  (let ((at (tx nscr)) (b 0))
    (declare (type (unsigned-byte 32) at b))
    (scr-lit "__builtin_")
    (scr-name name)
    (setq b (sc-find (sym-intern-scr at (- (tx nscr) at)) 0))
    (setf (tx nscr) at)
    (if (and (/= b 0) (= (sy kind b) +cs-func+)) b 0)))

(defun declare-function (name asm-name ty stc tls dinl noret)
  "the symbol of the function NAME, of type TY, declared with these specifiers"
  (declare (type (unsigned-byte 32) name asm-name ty stc tls dinl noret))
  (when (= tls 1) (perr "a function, " (:name name) ", declared thread-local"))
  (let ((prev (sc-find name 0)) (s 0))
    (declare (type (unsigned-byte 32) prev s))
    (if (and (/= prev 0) (= (sy kind prev) +cs-func+))
        (progn
          (setq s prev)
          ;; a prototype gives a function declared without one its parameters (C23 6.2.7's composite type)
          (let ((was (sy ty s)))
            (declare (type (unsigned-byte 32) was))
            (when (and (= (ct variadic was) 2) (= (ct nf was) 0) (= (ct kind ty) +ct-func+)
                       (/= (ct variadic ty) 2))
              (setf (sy ty s) ty))))
        (progn (setq s (psym-new (if (/= asm-name 0) asm-name name)
                                 (library-prototype name ty stc) +cs-func+))
               (setf (sy cname s) name)
               (sc-bind name s 0)))
    (when (/= asm-name 0) (setf (sy name s) asm-name (sy cname s) name))
    (setf (sy stclass s) (linkage (= s prev) (sy stclass s) stc)
          (sy inl s) (logior (sy inl s) (ps inl) (if (= dinl 1) +cs-inl-keyword+ 0))
          (sy attr s) (logior (sy attr s) (ps attr) (if (= noret 1) +cs-attr-noreturn+ 0)))
    s))

(defun declare-object (name asm-name ty stc tls top)
  "the symbol of the object NAME, of type TY, at file scope with TOP 1"
  (declare (type (unsigned-byte 32) name asm-name ty stc tls top))
  (when (= (ct kind ty) +ct-void+) (perr "a variable of type void"))
  (when (/= (ps ctor) 0) (perr "the attribute constructor on " (:name name) ", which is not a function"))
  (when (and (= tls 1) (= top 0) (/= stc 115) (/= stc 101))
    (perr "the thread-local " (:name name) " in a block is not static or extern"))
  (let ((prev (if (= top 1) (sc-find name 0) 0)) (s 0))
    (declare (type (unsigned-byte 32) prev s))
    (if (and (/= prev 0) (= (sy kind prev) +cs-global+))
        (setq s prev)
        (progn
          (setq s (psym-new (if (/= asm-name 0) asm-name name) ty (if (= top 1) +cs-global+ +cs-local+)))
          (setf (sy cname s) name)
          ;; static storage
          (when (and (= top 0) (or (= stc 115) (= stc 101))) (setf (sy kind s) +cs-global+))
          (sc-bind name s 0)))
    (when (/= asm-name 0) (setf (sy name s) asm-name (sy cname s) name))
    (setf (sy stclass s) (linkage (= s prev) (sy stclass s) stc)
          (sy attr s) (logior (sy attr s) (ps attr)))
    (when (and (= s prev) (/= (sy tls s) tls)) (perr (:name name) " is declared thread-local and not"))
    (setf (sy tls s) tls)
    s))

;;; ---- a function definition's parameters ---------------------------------------------------------------------

(defun definition-prototype (s ty)
  "the prototype already declared for the function S, which its definition of type TY keeps (0 none)"
  (declare (type (unsigned-byte 32) s ty))
  (let ((was (sy ty s)))
    (declare (type (unsigned-byte 32) was))
    (if (and (/= was ty) (= (ct kind was) +ct-func+) (/= (ct variadic was) 2) (= (ct nf was) (ct nf ty))
             (= (ct variadic ty) 2) (> (ct nf ty) 0))
        was
        0)))

(defun implicit-param (name)
  "the type of an old-style parameter NAME that no declaration names"
  (declare (type (unsigned-byte 32) name))
  (when (= *implicit* 0) (perr "the parameter " (:name name) " has no declaration (C99 has no implicit int)"))
  (ct-basic +ct-int+))

(defun passed-type (own old proto k)
  "the type the caller passes for parameter K, declared OWN: the prototype PROTO's, or, in an old-style
   definition (OLD), OWN after the default argument promotions (C23 6.5.3.3)"
  (declare (type (unsigned-byte 32) own proto k))
  (cond ((/= proto 0) (ct fty (+ (ct fst proto) k)))
        ((not old) own)
        ((= (ct kind own) +ct-float+) (ct-basic +ct-double+))
        ((ct-is-int own) (ct-promote own))
        (t own)))

(defun converted-param (p name own ptok t0)
  "declare the object NAME of type OWN that takes the value of the parameter P: its declaration's node"
  (declare (type (unsigned-byte 32) p name own ptok t0))
  (let ((s (declare-object name 0 own 0 0 0)) (dn (node +ca-decl+ t0)) (x (node +ca-id+ t0)))
    (declare (type (unsigned-byte 32) s dn x))
    (setf (ca iv x) p (ca ty x) (sy ty p))
    (setf (sy ntok s) ptok (ca iv dn) s (sy decl s) dn (ca a dn) (mk-cast-node x (ct-unqual own) t0))
    dn))

(defun with-conversions (body mk t0)
  "BODY after the declarations that the stack holds from MK"
  (declare (type (unsigned-byte 32) body mk t0))
  (let ((n (node +ca-block+ t0)) (lm (lmark)))
    (declare (type (unsigned-byte 32) n lm))
    (loop for k from mk below (ps nstk) do (lpush (ps stk k)))
    (lpush body)
    (setf (ps nstk) mk (ca a n) (lfinish lm) (ca b n) *lcount* (ca iv n) 1)
    n))

(defun kr-declare (ft name ty)
  "the declaration of the old-style parameter NAME of type TY, of the function type FT"
  (declare (type (unsigned-byte 32) ft name ty))
  (let ((f 0) (pty ty))
    (declare (type (unsigned-byte 32) f pty))
    ;; arrays and functions become pointers, as in a prototype
    (cond ((= (ct kind pty) +ct-array+) (setq pty (ct-qualified (ct-ptr (ct base pty)) (ct qual pty))))
          ((= (ct kind pty) +ct-func+) (setq pty (ct-ptr pty))))
    (when (= (ct kind pty) +ct-void+) (perr "a parameter of type void"))
    (dotimes (k (ct nf ft)) (when (= (ct fname (+ (ct fst ft) k)) name) (setq f (+ (ct fst ft) k))))
    (cond ((= f 0) (perr (:name name) " is declared and is not in the parameter list"))
          ((/= (ct fty f) 0) (perr "the parameter " (:name name) " is declared twice"))
          (t (setf (ct fty f) pty)))))

(defun implicit-function (name)
  "GNU C90's implicit declaration of the function NAME that a call names first: extern int NAME(), or, for a
   library function with a built-in form, its type, as GCC has it"
  (declare (type (unsigned-byte 32) name))
  (let ((builtin (builtin-symbol name)) (ty 0))
    (declare (type (unsigned-byte 32) builtin ty))
    (if (/= builtin 0)
        (setq ty (sy ty builtin))
        (progn (setq ty (ct-new +ct-func+))
               (setf (ct base ty) (ct-basic +ct-int+) (ct variadic ty) 2 (ct fst ty) (ct nfl))))
    ;; a symbol of the file, though the call's block is the first to name it
    (let ((s (psym-new name ty +cs-func+)))
      (declare (type (unsigned-byte 32) s))
      (setf (sy cname s) name (sy stclass s) 101)
      (sc-bind name s 0)
      s)))

;;; ---- __attribute__((cleanup)) -------------------------------------------------------------------------------

(defun attach-cleanup (s t0)
  "the object S, declared from token T0, has the attribute cleanup: the call F(&S) that its scope's exits run,
   checked and typed here, where F and S are in scope"
  (declare (type (unsigned-byte 32) s t0))
  (let* ((tok (- (ps cleanup) 1)) (f (sc-find (tks tok) 0)) (ft 0) (ty (sy ty s)))
    (declare (type (unsigned-byte 32) tok f ft ty))
    (unless (= (sy kind s) +cs-local+)
      (perr "the attribute cleanup on " (:name (sy cname s)) ", which is no automatic object of a block")
      (return-from attach-cleanup 0))
    (unless (and (/= f 0) (= (sy kind f) +cs-func+))
      (perr "cleanup(" (:name (tks tok)) "): no function of that name is declared")
      (return-from attach-cleanup 0))
    (setq ft (ct-unqual (sy ty f)))
    (unless (or (and (= (ct nf ft) 1) (/= (ct variadic ft) 1)) (and (= (ct nf ft) 0) (= (ct variadic ft) 2)))
      (perr "cleanup(" (:name (tks tok)) "): the function takes one argument, a pointer to the object")
      (return-from attach-cleanup 0))
    (when (= (ct nf ft) 1)
      (let ((pt (ct-unqual (ct fty (ct fst ft)))))
        (declare (type (unsigned-byte 32) pt))
        (unless (and (= (ct kind pt) +ct-ptr+)
                     (or (= (ct kind (ct-unqual (ct base pt))) +ct-void+)
                         (= (type-compatible (ct-unqual (ct base pt)) (ct-unqual ty)) 1)))
          (perr "cleanup(" (:name (tks tok)) "): its parameter is no pointer to the object's type")
          (return-from attach-cleanup 0))))
    (let ((x (node +ca-id+ t0)) (a (node +ca-addr+ t0)) (fx (node +ca-id+ t0)) (mk (lmark)))
      (declare (type (unsigned-byte 32) x a fx mk))
      (setf (ca iv x) s (ca ty x) ty
            (ca a a) x (ca ty a) (ct-ptr ty)
            (ca iv fx) f (ca ty fx) (sy ty f)
            (sy addr-taken s) 1 (sy used f) 1 (sy wread f) 1)
      (call-arg ft 0 a)
      (setf (sy cleanup s) (node-call fx mk ft 1 t0)))
    (when (/= (ps fn-sym) 0) (setf (sy cleanup (ps fn-sym)) 1))
    0))
