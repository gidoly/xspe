;;;; softf.lisp - IEEE 754 primitives lowered to pure integer tile plans for hosts without IEEE float tiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host without hardware IEEE 754 float tiles (integer-only RV64I, the CDC 6600
;;;; whose hardware float is not IEEE, IA-32 without SSE, embedded integer CPUs)
;;;; cannot match src/core/float.lisp's primitives directly. This file lowers those
;;;; primitives into pure core-vocabulary integer steps and covers every step with
;;;; the host's own DEFINSN tiles:
;;;;
;;;;  1. Host capability detection (SOFTF-HOST-HAS-FLOAT-P, SOFTF-HOST-NEEDS-P):
;;;;     inspects the host table's own tiles, never host names. A host that already
;;;;     has hardware IEEE float tiles (x86-64, RV64F/D, A64) is left untouched.
;;;;  2. Host integer basis synthesis (SOFTF-HOST-BASIS):
;;;;     derives covered tile plans for the minimal integer basis (zero, ones,
;;;;     constants, bitwise logic, constant shifts, addition, non-borrowing
;;;;     subtraction, unsigned compare mask, branchless select, optional hardware
;;;;     multiply and variable shifts) directly from the host's own tiles via COVER,
;;;;     handling both two's-complement hosts (RV64I) and ones'-complement hosts
;;;;     (CDC 6600, where oc-add/oc-sub equal exact integer add/sub/compare on
;;;;     bounded non-negative operands below 2^(W-1)). SOFTF-PROVE-BASIS proves
;;;;     every basis plan against its core-vocabulary integer goal by SAT
;;;;     (PROVE-SAME).
;;;;  3. Host-neutral IEEE 754 binary32 lowering (SOFTF-LOWER):
;;;;     emits a flat, branchless pure-integer SSA program computing exact bit-for-bit
;;;;     IEEE 754 binary32 results (fneg, fabs, feq, flt, fle, funord, fadd, fsub,
;;;;     fmul, ffma with single rounding, int-to-f, fcvt-to-int) in every rounding
;;;;     mode (:rne :rna :rtz :rup :rdn). Every intermediate value stays in [0, 2^54),
;;;;     fitting natively in both 60-bit (CDC 6600) and 64-bit (RV64) registers.
;;;;  4. Covering & execution (SOFTF-COVER, SOFTF-COVER-EXPR, SOFTF-EVAL-PLAN):
;;;;     lowers every SSA step into real host tile plans and evaluates the covered
;;;;     host plans through PLAN-EXPR (executing the host's own DEFINSN semantics).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(softf-host-width softf-host-has-float-p softf-supported-p softf-host-needs-p
            softf-host-basis softf-prove-basis
            softf-lower softf-cover softf-cover-expr
            softf-compile-plan softf-eval-plan softf-verify softf-plan-ops))

  ;; ---- host capability detection & register width introspection -------------------

  (defun softf-host-all-tiles (host)
    "all tiles declared by HOST (:tiles, :narrow-tiles, :search-tiles when distinct)"
    (let ((out nil) (seen nil))
      (dolist (key '(:tiles :narrow-tiles :search-tiles) out)
        (let* ((fn (host-entry host key nil))
               (tls (and fn (funcall fn))))
          (when (and tls (not (member tls seen :test #'eq)))
            (push tls seen)
            (setq out (append out tls)))))))

  (defun softf-host-width (host)
    "register width W (in bits) of HOST's :i64 tiles, read as the widest outer
     (wrap W ...) (16 <= W <= 64) among its :i64 tiles, defaulting to 64"
    (let ((best 0))
      (dolist (tl (funcall (host-entry host :tiles)))
        (when (eq (getf tl :rkind) :i64)
          (let ((b (getf tl :body)))
            (when (and (consp b) (eq (car b) 'wrap) (integerp (second b)) (<= 16 (second b) 64))
              (setq best (max best (second b)))))))
      (if (> best 0) best 64)))

  (defun softf-body-has-float-p (body op fmt rm)
    "does tile BODY contain a core IEEE float primitive (OP FMT [RM] ...)?"
    (cond ((atom body) nil)
          ((eq (car body) 'quote) nil)
          ((and (eq (car body) op) (consp (cdr body)) (eq (second body) fmt)
                (or (null rm) (and (consp (cddr body)) (eq (third body) rm))))
           t)
          (t (some (lambda (x) (softf-body-has-float-p x op fmt rm)) body))))

  (defun softf-host-has-float-p (host op fmt &optional rm)
    "does HOST have at least one hardware tile implementing (OP FMT [RM] ...)?"
    (let ((check-rm (and rm (member op '(fadd fsub fmul fdiv ffma fsqrt fround-int int-to-f fcvt-to-int)))))
      (some (lambda (tl)
              (and (softf-body-has-float-p (getf tl :body) op fmt (and check-rm rm)) t))
            (softf-host-all-tiles host))))

  (defparameter *softf-ops*
    '(fneg fabs feq flt fle funord fadd fsub fmul ffma int-to-f fcvt-to-int)
    "IEEE 754 primitives lowered by softf.lisp")

  (defun softf-supported-p (op fmt &optional rm)
    "is (OP FMT [RM]) supported by softf's integer lowering?"
    (and (eq fmt :f32)
         (member op *softf-ops*)
         (or (null rm) (member rm '(:rne :rna :rtz :rup :rdn)))
         t))

  (defun softf-host-needs-p (host op fmt &optional rm)
    "should HOST lower (OP FMT [RM]) to soft-float integer plans?"
    (and (softf-supported-p op fmt rm)
         (not (softf-host-has-float-p host op fmt rm))))

  ;; ---- host-neutral integer basis synthesis from the host's own tiles -------------
  ;;
  ;; Every soft-float algorithm uses only a small universal integer basis on
  ;; W-bit unsigned registers (W >= 54, e.g. 60 on CDC 6600, 64 on RV64/x86/A64)
  ;; with all arithmetic operands strictly below 2^(W-1):
  ;;   zero, ones, const(K), and, or, xor, not, andn (optional),
  ;;   shl(x, k), shr(x, k), sar(x, k), rotl(x, k) (optional),
  ;;   add(a, b), sub(a, b), lt-mask(a, b), select(mask, tval, fval),
  ;;   mul(a, b) (optional), var-shl(x, n) (optional), var-shr(x, n) (optional).
  ;;
  ;; Each basis plan is discovered by COVER on HOST's own tiles (never host names)
  ;; using algebraic constant-field inversion (*UNIFY-HOOK*) and verified by
  ;; evaluating PLAN-EXPR (and SAT-proved in SOFTF-PROVE-BASIS).

  (defvar *softf-basis-cache* (make-hash-table :test 'eq)
    "host tiles list (eq) -> derived integer basis plist")

  (defun softf-const-val (x)
    "integer value of constant expression X (integer, constant symbol, or (ones n)), else nil"
    (cond ((integerp x) x)
          ((and (symbolp x) x (not (eq x t)) (not (keywordp x)) (constantp x)
                (boundp x) (integerp (symbol-value x)))
           (symbol-value x))
          ((and (consp x) (eq (car x) 'ones) (= (length x) 2) (integerp (second x)))
           (1- (ash 1 (second x))))
          (t nil)))

  (defun softf-unify-hook (w)
    "host-neutral *UNIFY-HOOK* inverting simple constant-field wrappers found in
     DEFINSN tile bodies: (- v), (min v N), (if (>= v N) (- v N) v), (wrap W (sext k v)),
     and constant symbols/(ones k)"
    (lambda (pattern subject vars bindings)
      (let ((pv (softf-const-val pattern))
            (sv (softf-const-val subject)))
        (cond
          ;; constant symbol / (ones k) matching equal integer
          ((and pv sv (= pv sv)) bindings)
          ;; (- v) matching negative integer -k -> v = k (e.g. SRLI/SRAI)
          ((and (consp pattern) (eq (car pattern) '-) (= (length pattern) 2)
                (member (second pattern) vars) (integerp subject) (<= subject 0))
           (unify (second pattern) (- subject) vars bindings))
          ;; (- (min v N)) matching negative integer -k (0 <= k <= N) -> v = k (e.g. AX)
          ((and (consp pattern) (eq (car pattern) '-) (= (length pattern) 2)
                (consp (second pattern)) (eq (car (second pattern)) 'min) (= (length (second pattern)) 3)
                (member (second (second pattern)) vars) (integerp (third (second pattern)))
                (integerp subject) (<= (- (third (second pattern))) subject 0))
           (unify (second (second pattern)) (- subject) vars bindings))
          ;; (min v N) matching integer 0 <= k <= N -> v = k (e.g. MX)
          ((and (consp pattern) (eq (car pattern) 'min) (= (length pattern) 3)
                (member (second pattern) vars) (integerp (third pattern))
                (integerp subject) (<= 0 subject (third pattern)))
           (unify (second pattern) subject vars bindings))
          ;; (if (>= v N) (- v N) v) matching integer 0 <= k < N -> v = k (e.g. LX)
          ((and (consp pattern) (eq (car pattern) 'if) (= (length pattern) 4)
                (consp (second pattern)) (eq (car (second pattern)) '>=) (= (length (second pattern)) 3)
                (member (second (second pattern)) vars) (integerp (third (second pattern)))
                (equal (fourth pattern) (second (second pattern)))
                (integerp subject) (<= 0 subject) (< subject (third (second pattern))))
           (unify (second (second pattern)) subject vars bindings))
          ;; (wrap W (sext k v)) matching a signed k-bit constant mod 2^W (e.g. XORI/ADDI -1)
          ((and (consp pattern) (eq (car pattern) 'wrap) (eql (second pattern) w) (= (length pattern) 3)
                (consp (third pattern)) (eq (car (third pattern)) 'sext) (integerp (second (third pattern)))
                (member (third (third pattern)) vars) (integerp subject))
           (let* ((k (second (third pattern)))
                  (s (ldb (byte k 0) subject))
                  (ext (ldb (byte w 0) (if (logbitp (1- k) s) (- s (ash 1 k)) s))))
             (if (= ext (ldb (byte w 0) subject))
                 (unify (third (third pattern)) s vars bindings)
                 :none)))
          (t :none)))))

  (defun softf-cover-pattern (host w exprs)
    "try COVER on each candidate expression in EXPRS under HOST (with SOFTF-UNIFY-HOOK);
     -> the first plan that covers, or nil"
    (let ((tiles (funcall (host-entry host :tiles))))
      (with-isel-host (host)
        (let* ((outer-hook *unify-hook*)
               (shook (softf-unify-hook w))
               (*unify-hook* (lambda (p s vars b)
                               (let ((r (funcall shook p s vars b)))
                                 (if (and (eq r :none) outer-hook)
                                     (funcall outer-hook p s vars b)
                                     r))))
               (*uwidth-leaf* (lambda (x) (when (and (consp x) (eq (car x) :reg)) w)))
               (*field-widths* nil)
               (*tile-source* (lambda () tiles)))
          (dolist (e exprs nil)
            (multiple-value-bind (c p) (cover e :i64 nil (make-hash-table :test 'equal))
              (when c (return p))))))))

  (defun softf-eval-tile-plan (plan host &optional env)
    "evaluate tile PLAN on HOST with register bindings ENV ((sym . val) ...)"
    (let* ((tiles (host-plan-tiles host))
           (operand (host-entry host :operand))
           (raw (plan-expr plan tiles operand))
           (vars (mapcar #'car env))
           (vals (mapcar #'cdr env)))
      (labels ((sub (x)
                 (cond ((atom x) x)
                       ((eq (car x) 'quote) x)
                       ((and (eq (car x) :reg) (assoc (second x) env)) (second x))
                       (t (cons (sub (car x)) (sub (cdr x)))))))
        (apply (eval `(function (lambda ,vars (declare (ignorable ,@vars)) ,(sub raw)))) vals))))

  (defun softf-subst-plan (plan alist)
    "replace (:leaf (:reg sym)) leaves in PLAN according to ALIST ((sym . replacement-plan) ...)"
    (cond ((null plan) nil)
          ((and (eq (car plan) :leaf) (consp (second plan)) (eq (car (second plan)) :reg))
           (let ((hit (assoc (second (second plan)) alist)))
             (if hit (cdr hit) plan)))
          ((member (car plan) '(:leaf :call)) plan)
          ((eq (car plan) :static)
           (list :static (second plan) (softf-subst-plan (third plan) alist) (softf-subst-plan (fourth plan) alist)))
          (t (list* (first plan) (second plan) (third plan) (fourth plan)
                    (mapcar (lambda (c) (softf-subst-plan c alist)) (cddddr plan))))))

  (defun softf-find-zero-plan (host w)
    "find a HOST tile plan producing constant 0 (direct leaf, 0-reg tile at 0, or xor r r)"
    (or (softf-cover-pattern host w '(0))
        (let ((tiles (funcall (host-entry host :tiles))))
          (dolist (tl tiles nil)
            (when (and (eq (getf tl :rkind) :i64)
                       (null (getf tl :traps))
                       (getf tl :okinds)
                       (every (lambda (k) (and (consp k) (eq (car k) :field))) (getf tl :okinds)))
              (let ((cand (list* :op (getf tl :op) :i64 (getf tl :okinds)
                                 (mapcar (lambda (k) (declare (ignore k)) '(:leaf 0)) (getf tl :okinds)))))
                (when (eql (softf-eval-tile-plan cand host) 0)
                  (return cand))))))))

  (defun softf-find-small-imm-tile (host w zero-plan)
    "find a 1-reg + 1-field HOST tile T(r, imm) such that T(0, imm) == imm for all
     0 <= imm < 2^B (B >= 8), returning (tile reg-pos field-pos bits); nil if none"
    (when zero-plan
      (let ((best nil) (best-bits 0))
        (dolist (tl (funcall (host-entry host :tiles)) best)
          (let ((okinds (getf tl :okinds)))
            (when (and (eq (getf tl :rkind) :i64) (null (getf tl :traps))
                       (= (length okinds) 2)
                       (= (count :i64 okinds) 1)
                       (= (count-if (lambda (k) (and (consp k) (eq (car k) :field))) okinds) 1))
              (let* ((rpos (position :i64 okinds))
                     (fpos (- 1 rpos))
                     (fw (second (nth fpos okinds)))
                     ;; test unsigned range up to fw bits (or fw-1 if sign-extended)
                     (make-cand (lambda (imm)
                                  (let ((args (if (= rpos 0)
                                                  (list zero-plan (list :leaf imm))
                                                  (list (list :leaf imm) zero-plan))))
                                    (list* :op (getf tl :op) :i64 okinds args)))))
                (dolist (bits (list fw (1- fw)))
                  (when (and (>= bits 8) (> bits best-bits) (<= bits w))
                    (let* ((hi (1- (ash 1 bits)))
                           (mid (ash 1 (1- bits)))
                           (samples (list 0 1 7 mid (1- mid) hi)))
                      (when (every (lambda (v) (eql (softf-eval-tile-plan (funcall make-cand v) host) v)) samples)
                        (setq best (list tl rpos fpos bits) best-bits bits))))))))))))

  (defun softf-find-top-mask-tile (host w)
    "find a 0-reg 1-field tile T(k) producing (ash (- (ash 1 k) 1) (- W k)) for 0 <= k <= W
     (e.g. CDC 6600 MX), returning the tile or nil"
    (dolist (tl (funcall (host-entry host :tiles)) nil)
      (let ((okinds (getf tl :okinds)))
        (when (and (eq (getf tl :rkind) :i64) (null (getf tl :traps))
                   (= (length okinds) 1)
                   (consp (first okinds)) (eq (caar okinds) :field)
                   (> (ash 1 (second (first okinds))) w))
          (let ((ok (every (lambda (k)
                             (let ((cand (list :op (getf tl :op) :i64 okinds (list :leaf k)))
                                   (want (ash (1- (ash 1 k)) (- w k))))
                               (eql (softf-eval-tile-plan cand host) want)))
                           (list 0 1 8 23 32 (1- w) w))))
            (when ok (return tl)))))))

  (defun softf-find-upper-imm-tile (host w)
    "find a 0-reg 1-field tile T(imm) producing (wrap W (sext 32 (ash imm 12))) (e.g. RV64 LUI),
     returning the tile or nil"
    (dolist (tl (funcall (host-entry host :tiles)) nil)
      (let ((okinds (getf tl :okinds)))
        (when (and (eq (getf tl :rkind) :i64) (null (getf tl :traps))
                   (= (length okinds) 1)
                   (consp (first okinds)) (eq (caar okinds) :field)
                   (= (second (first okinds)) 20))
          (let ((ok (every (lambda (v)
                             (let ((cand (list :op (getf tl :op) :i64 okinds (list :leaf v)))
                                   (want (ldb (byte w 0) (ash v 12))))
                               (eql (softf-eval-tile-plan cand host) want)))
                           (list 0 1 #x3F800 #x7F800 #x7FFFF))))
            (when ok (return tl)))))))

  (defun softf-derive-const-plan (basis host k)
    "build a HOST tile plan computing W-bit unsigned constant K (cached on BASIS)"
    (let* ((w (getf basis :width))
           (kv (ldb (byte w 0) k))
           (cache (getf basis :const-cache)))
      (multiple-value-bind (hit found) (gethash kv cache)
        (when found (return-from softf-derive-const-plan hit)))
      (let* ((ones-w (1- (ash 1 w)))
             (direct (and (getf basis :const-leaf) (list :leaf kv)))
             (plan
               (cond
                 (direct direct)
                 ((= kv 0) (getf basis :zero))
                 ((= kv ones-w) (getf basis :ones))
                 ;; direct top-mask tile (e.g. CDC 6600 MX m)
                 ((and (getf basis :top-mask-tile)
                       (let ((inv (logxor kv ones-w)))
                         (and (> kv 0) (= (logand inv (1+ inv)) 0))))
                  (let* ((tl (getf basis :top-mask-tile))
                         (m (- w (integer-length (logxor kv ones-w)))))
                    (list :op (getf tl :op) :i64 (getf tl :okinds) (list :leaf m))))
                 ;; direct upper-imm tile (e.g. RV64 LUI for aligned positive 31-bit constants)
                 ((and (getf basis :upper-imm-tile) (= (logand kv #xFFF) 0) (< kv #x80000000))
                  (let ((tl (getf basis :upper-imm-tile)))
                    (list :op (getf tl :op) :i64 (getf tl :okinds) (list :leaf (ash kv -12)))))
                 ;; small immediate load in one tile over zero
                 ((and (getf basis :small-imm) (< kv (ash 1 (fourth (getf basis :small-imm)))))
                  (destructuring-bind (tl rpos fpos bits) (getf basis :small-imm)
                    (declare (ignore fpos bits))
                    (let ((args (if (= rpos 0)
                                    (list (getf basis :zero) (list :leaf kv))
                                    (list (list :leaf kv) (getf basis :zero)))))
                      (list* :op (getf tl :op) :i64 (getf tl :okinds) args))))
                 ;; general assembly from B-bit chunks: hi -> shl B -> or chunk
                 ((getf basis :small-imm)
                  (let* ((bits (fourth (getf basis :small-imm)))
                         (mask (1- (ash 1 bits)))
                         (nchunks (ceiling (max 1 (integer-length kv)) bits))
                         (acc nil))
                    (loop for idx from (1- nchunks) downto 0
                          for chunk = (logand (ash kv (- (* idx bits))) mask)
                          do (cond ((null acc)
                                    (setq acc (softf-derive-const-plan basis host chunk)))
                                   (t
                                    (setq acc (funcall (getf basis :shl-plan) acc bits))
                                    (unless (= chunk 0)
                                      (setq acc (softf-subst-plan (getf basis :or)
                                                                  (list (cons '%a acc)
                                                                        (cons '%b (softf-derive-const-plan basis host chunk)))))))))
                    acc))
                 (t (error "softf: host cannot materialize constant #x~X" kv)))))
        (unless (eql (softf-eval-tile-plan plan host) kv)
          (error "softf: constant plan for #x~X evaluated to #x~X" kv (softf-eval-tile-plan plan host)))
        (setf (gethash kv cache) plan))))

  (defun softf-host-basis (host)
    "derive (from HOST's own DEFINSN tiles via COVER) and cache the integer basis
     needed to lower IEEE 754 primitives on HOST"
    (let* ((tiles (funcall (host-entry host :tiles)))
           (cached (gethash tiles *softf-basis-cache*)))
      (when cached (return-from softf-host-basis cached))
      (let* ((w (softf-host-width host))
             (ones-w (1- (ash 1 w)))
             (a '(:reg %a)) (b '(:reg %b))
             ;; bitwise logic
             (p-and (or (softf-cover-pattern host w `((wrap ,w (logand ,a ,b)) (logand ,a ,b)))
                        (error "softf: host has no ~D-bit AND tile" w)))
             (p-or  (or (softf-cover-pattern host w `((wrap ,w (logior ,a ,b)) (logior ,a ,b)))
                        (error "softf: host has no ~D-bit OR tile" w)))
             (p-xor (or (softf-cover-pattern host w `((wrap ,w (logxor ,a ,b)) (logxor ,a ,b)))
                        (error "softf: host has no ~D-bit XOR tile" w)))
             (p-andn (softf-cover-pattern host w `((wrap ,w (logand ,a (logxor ,b ,ones-w)))
                                                   (logand ,a (logxor ,b ,ones-w))
                                                   (wrap ,w (logand ,a (lognot ,b))))))
             ;; constants
             (const-leaf (and (softf-cover-pattern host w '(12345)) t))
             (p-zero (or (softf-find-zero-plan host w)
                         (error "softf: host cannot materialize constant 0")))
             (top-mask-tl (softf-find-top-mask-tile host w))
             (upper-imm-tl (softf-find-upper-imm-tile host w))
             (small-imm (softf-find-small-imm-tile host w p-zero))
             (p-not-direct (softf-cover-pattern host w `((wrap ,w (lognot ,a))
                                                         (wrap ,w (logxor ,a ,ones-w))
                                                         (logxor ,a ,ones-w))))
             (p-ones (cond (const-leaf (list :leaf ones-w))
                           (top-mask-tl (list :op (getf top-mask-tl :op) :i64 (getf top-mask-tl :okinds) (list :leaf w)))
                           (p-not-direct (softf-subst-plan p-not-direct (list (cons '%a p-zero))))
                           (t (error "softf: host cannot materialize all-ones (~D bits)" w))))
             (p-not (or p-not-direct
                        (softf-subst-plan p-xor (list (cons '%b p-ones)))))
             ;; addition & non-borrowing subtraction (two's complement OR ones' complement,
             ;; both exact for all 0 <= a, b < 2^(W-1) and b <= a for subtraction)
             (p-add (or (softf-cover-pattern host w
                                             `((wrap ,w (+ ,a ,b))
                                               (wrap ,w (- ,a (logxor ,b ,ones-w) (b2i (< ,a (logxor ,b ,ones-w)))))))
                        (error "softf: host has no ~D-bit ADD tile" w)))
             (p-sub (or (softf-cover-pattern host w
                                             `((wrap ,w (- ,a ,b))
                                               (wrap ,w (- ,a ,b (b2i (< ,a ,b))))))
                        (error "softf: host has no ~D-bit SUB tile" w)))
             ;; arithmetic right shift by constant k (1 <= k < W)
             (sar-direct (lambda (k)
                           (softf-cover-pattern host w `((wrap ,w (ash (sext ,w ,a) ,(- k)))))))
             (p-sar-top (or (funcall sar-direct (1- w))
                            (error "softf: host has no ~D-bit arithmetic right shift tile" w)))
             ;; lt-mask(a, b) = (if (< a b) (ones W) 0) for 0 <= a, b < 2^(W-1):
             ;; sign bit of sub(a, b) smeared across W bits (exact in both 2's and 1's complement!)
             (p-lt-mask (softf-subst-plan p-sar-top (list (cons '%a p-sub))))
             ;; select(mask, tval, fval) with mask in {0, ones-W}:
             ;; or(and(mask, tval), andn(fval, mask)) when andn exists, else xor(fval, and(mask, xor(tval, fval)))
             (p-select (if p-andn
                           (softf-subst-plan p-or
                                             (list (cons '%a (softf-subst-plan p-and '((%a . (:leaf (:reg %m))) (%b . (:leaf (:reg %a))))))
                                                   (cons '%b (softf-subst-plan p-andn '((%a . (:leaf (:reg %b))) (%b . (:leaf (:reg %m))))))))
                           (softf-subst-plan p-xor
                                             (list (cons '%a '(:leaf (:reg %b)))
                                                   (cons '%b (softf-subst-plan p-and
                                                                               (list (cons '%a '(:leaf (:reg %m)))
                                                                                     (cons '%b (softf-subst-plan p-xor '((%a . (:leaf (:reg %a))) (%b . (:leaf (:reg %b)))))))))))))
             ;; optional hardware multiply and variable shifts
             (p-mul (softf-cover-pattern host w `((wrap ,w (* ,a ,b)))))
             (p-var-shl (softf-cover-pattern host w `((wrap ,w (ash ,a (wrap 6 ,b))))))
             (p-var-shr (softf-cover-pattern host w `((ash ,a (- (wrap 6 ,b)))
                                                      (wrap ,w (ash ,a (- (wrap 6 ,b)))))))
             ;; test direct constant shifts and rotate
             (has-shl (and (softf-cover-pattern host w `((wrap ,w (ash ,a 1)))) t))
             (has-shr (and (softf-cover-pattern host w `((ash ,a -1) (wrap ,w (ash ,a -1)))) t))
             (has-rotl (and (softf-cover-pattern host w `((rotl ,w ,a 1))) t))
             (const-cache (make-hash-table :test 'eql))
             (rotl-cache (make-hash-table :test 'eql))
             (shl-cache (make-hash-table :test 'eql))
             (shr-cache (make-hash-table :test 'eql))
             (sar-cache (make-hash-table :test 'eql))
             (bmask-cache (make-hash-table :test 'eql))
             (basis nil))
        (labels ((rotl-tpl (r)
                   (or (gethash r rotl-cache)
                       (setf (gethash r rotl-cache)
                             (or (softf-cover-pattern host w `((rotl ,w ,a ,r)))
                                 (error "softf: host cannot rotate by ~D" r)))))
                 (rotl-plan (xplan k)
                   (let ((r (mod k w)))
                     (if (= r 0) xplan (softf-subst-plan (rotl-tpl r) (list (cons '%a xplan))))))
                 (shl-tpl (k)
                   (or (gethash k shl-cache)
                       (setf (gethash k shl-cache)
                             (cond (has-shl
                                    (or (softf-cover-pattern host w `((wrap ,w (ash ,a ,k))))
                                        (error "softf: host cannot shift left by ~D" k)))
                                   (has-rotl
                                    ;; wrap W (ash x k) = (rotl W x k) & (top (W - k) ones)
                                    (let* ((rot (rotl-tpl k))
                                           (mask (softf-derive-const-plan basis host (ash (1- (ash 1 (- w k))) k))))
                                      (softf-subst-plan p-and (list (cons '%a rot) (cons '%b mask)))))
                                   (t (error "softf: host has neither shift-left nor rotate tile"))))))
                 (shl-plan (xplan k)
                   (cond ((= k 0) xplan)
                         ((>= k w) p-zero)
                         (t (softf-subst-plan (shl-tpl k) (list (cons '%a xplan))))))
                 (shr-tpl (k)
                   (or (gethash k shr-cache)
                       (setf (gethash k shr-cache)
                             (cond (has-shr
                                    (or (softf-cover-pattern host w `((ash ,a ,(- k)) (wrap ,w (ash ,a ,(- k)))))
                                        (error "softf: host cannot shift right by ~D" k)))
                                   (has-rotl
                                    ;; ash x (- k) = (rotl W x (W - k)) & (~(top k ones))
                                    (let ((rot (rotl-tpl (- w k))))
                                      (if p-andn
                                          (let ((topm (softf-derive-const-plan basis host (ash (1- (ash 1 k)) (- w k)))))
                                            (softf-subst-plan p-andn (list (cons '%a rot) (cons '%b topm))))
                                          (let ((lowm (softf-derive-const-plan basis host (1- (ash 1 (- w k))))))
                                            (softf-subst-plan p-and (list (cons '%a rot) (cons '%b lowm)))))))
                                   (t (error "softf: host has neither shift-right nor rotate tile"))))))
                 (shr-plan (xplan k)
                   (cond ((= k 0) xplan)
                         ((>= k w) p-zero)
                         (t (softf-subst-plan (shr-tpl k) (list (cons '%a xplan))))))
                 (sar-tpl (k)
                   (or (gethash k sar-cache)
                       (setf (gethash k sar-cache)
                             (or (funcall sar-direct k)
                                 (error "softf: host cannot arithmetic shift right by ~D" k)))))
                 (sar-plan (xplan k)
                   (if (= k 0) xplan (softf-subst-plan (sar-tpl k) (list (cons '%a xplan)))))
                 (bit-mask-tpl (k)
                   (or (gethash k bmask-cache)
                       (setf (gethash k bmask-cache)
                             ;; (if (logbitp k x) (ones W) 0): move bit k to W-1, then arithmetic right shift by W-1
                             (let ((shift (- (1- w) k)))
                               (cond ((= shift 0) (sar-tpl (1- w)))
                                     (has-rotl (softf-subst-plan (sar-tpl (1- w)) (list (cons '%a (rotl-tpl shift)))))
                                     (t (softf-subst-plan (sar-tpl (1- w)) (list (cons '%a (shl-tpl shift))))))))))
                 (bit-mask-plan (xplan k)
                   (softf-subst-plan (bit-mask-tpl k) (list (cons '%a xplan)))))
          (setq basis
                (list :width w :ones-val ones-w
                      :const-leaf const-leaf :const-cache const-cache
                      :top-mask-tile top-mask-tl :upper-imm-tile upper-imm-tl :small-imm small-imm
                      :zero p-zero :ones p-ones
                      :and p-and :or p-or :xor p-xor :not p-not :andn p-andn
                      :add p-add :sub p-sub :lt-mask p-lt-mask :select p-select
                      :mul p-mul :var-shl p-var-shl :var-shr p-var-shr
                      :has-rotl has-rotl
                      :shl-plan #'shl-plan :shr-plan #'shr-plan :sar-plan #'sar-plan
                      :bit-mask-plan #'bit-mask-plan))
          (setf (gethash tiles *softf-basis-cache*) basis)))))

  (defun softf-prove-basis (host)
    "SAT-prove every derived integer basis plan of HOST against its core-vocabulary
     specification (PROVE-SAME) -> alist ((name . status) ...)"
    (let* ((basis (softf-host-basis host))
           (w (getf basis :width))
           (ones-w (getf basis :ones-val))
           (tiles (host-plan-tiles host))
           (operand (host-entry host :operand))
           (bound (ash 1 (1- w)))
           (a '(:reg %a)) (b '(:reg %b)) (m '(:reg %m))
           (bounded-ab `(and (< ,a ,bound) (< ,b ,bound)))
           (sub-ok `(and (< ,a ,bound) (< ,b ,bound) (<= ,b ,a)))
           (mask-ok `(or (= ,m 0) (= ,m ,ones-w)))
           (goals
             (append
              (list
               (list :zero 0 (getf basis :zero) nil)
               (list :ones ones-w (getf basis :ones) nil)
               (list :const-f32-inf #x7F800000 (softf-derive-const-plan basis host #x7F800000) nil)
               (list :const-f32-nan #x7FC00000 (softf-derive-const-plan basis host #x7FC00000) nil)
               (list :and `(logand ,a ,b) (getf basis :and) nil)
               (list :or `(logior ,a ,b) (getf basis :or) nil)
               (list :xor `(logxor ,a ,b) (getf basis :xor) nil)
               (list :not `(wrap ,w (lognot ,a)) (getf basis :not) nil)
               (list :shl-23 `(wrap ,w (ash ,a 23)) (funcall (getf basis :shl-plan) '(:leaf (:reg %a)) 23) nil)
               (list :shr-23 `(ash ,a -23) (funcall (getf basis :shr-plan) '(:leaf (:reg %a)) 23) nil)
               (list :sar-top `(wrap ,w (ash (sext ,w ,a) ,(- (1- w)))) (funcall (getf basis :sar-plan) '(:leaf (:reg %a)) (1- w)) nil)
               (list :bit-mask-31 `(if (= (bit-at ,a 31) 1) ,ones-w 0) (funcall (getf basis :bit-mask-plan) '(:leaf (:reg %a)) 31) nil)
               (list :add `(+ ,a ,b) (getf basis :add) bounded-ab)
               (list :sub `(- ,a ,b) (getf basis :sub) sub-ok)
               (list :lt-mask `(if (< ,a ,b) ,ones-w 0) (getf basis :lt-mask) bounded-ab)
               (list :select `(if (= ,m ,ones-w) ,a ,b) (getf basis :select) mask-ok))
              (when (getf basis :mul)
                (list (list :mul `(wrap ,w (* ,a ,b)) (getf basis :mul) nil)))
              (when (getf basis :var-shl)
                (list (list :var-shl `(wrap ,w (ash ,a (wrap 6 ,b))) (getf basis :var-shl) nil)))
              (when (getf basis :var-shr)
                (list (list :var-shr `(ash ,a (- (wrap 6 ,b))) (getf basis :var-shr) nil))))))
      (loop for (name spec plan assume) in goals
            collect (let* ((pexpr (plan-expr plan tiles operand))
                           (res (prove-same `(wrap ,w ,spec) `(wrap ,w ,pexpr)
                                            :assume assume :reg-width w :isa nil)))
                      (cons name (car res))))))

  ;; ---- host-neutral IEEE 754 binary32 pure-integer SSA lowering -------------------
  ;;
  ;; A soft-float IR program is a flat list of pure integer SSA steps:
  ;;   (:op OP :fmt :f32 :rm RM :inputs (sym ...) :steps ((var op-tag . args) ...) :result var)
  ;;
  ;; Op tags in the pure-integer IR:
  ;;   (:const K)           integer constant K >= 0
  ;;   (:and x y)           bitwise AND
  ;;   (:or x y)            bitwise OR
  ;;   (:xor x y)           bitwise XOR
  ;;   (:not x)             W-bit bitwise NOT
  ;;   (:shl x k)           logical left shift by constant k
  ;;   (:shr x k)           logical right shift by constant k
  ;;   (:bit-mask x k)      (if (logbitp k x) (ones W) 0)
  ;;   (:add x y)           exact addition (0 <= x, y < 2^(W-1))
  ;;   (:sub x y)           exact subtraction (0 <= y <= x < 2^(W-1))
  ;;   (:lt-mask x y)       (if (< x y) (ones W) 0) (0 <= x, y < 2^(W-1))
  ;;   (:select m tval fval) (if (= m (ones W)) tval fval)
  ;;   (:mul24 x y)         exact 24x24 -> 48-bit unsigned product (x, y < 2^24)

  (defstruct (sf-builder (:conc-name sfb-))
    (next 0 :type fixnum)
    (steps nil)
    (consts (make-hash-table :test 'eql)))

  (defun sfb-emit (b tag &rest args)
    (let ((v (intern (format nil "%SF~D" (sfb-next b)) :isel)))
      (incf (sfb-next b))
      (push (list* v tag args) (sfb-steps b))
      v))

  (defun sfb-const (b k)
    (or (gethash k (sfb-consts b))
        (setf (gethash k (sfb-consts b)) (sfb-emit b :const k))))

  (defun sfb-and (b x y) (sfb-emit b :and x y))
  (defun sfb-or (b x y) (sfb-emit b :or x y))
  (defun sfb-xor (b x y) (sfb-emit b :xor x y))
  (defun sfb-not (b x) (sfb-emit b :not x))
  (defun sfb-shl (b x k) (if (= k 0) x (sfb-emit b :shl x k)))
  (defun sfb-shr (b x k) (if (= k 0) x (sfb-emit b :shr x k)))
  (defun sfb-bit-mask (b x k) (sfb-emit b :bit-mask x k))
  (defun sfb-add (b x y) (sfb-emit b :add x y))
  (defun sfb-sub (b x y) (sfb-emit b :sub x y))
  (defun sfb-lt-mask (b x y) (sfb-emit b :lt-mask x y))
  (defun sfb-select (b m tv fv) (sfb-emit b :select m tv fv))
  (defun sfb-mul24 (b x y) (sfb-emit b :mul24 x y))

  (defun sfb-nz-mask (b x)
    "(if (/= x 0) (ones W) 0) for 0 <= x < 2^(W-1)"
    (sfb-lt-mask b (sfb-const b 0) x))

  (defun sfb-eq-mask (b x y)
    "(if (= x y) (ones W) 0) for 0 <= x, y < 2^(W-1)"
    (sfb-not b (sfb-nz-mask b (sfb-xor b x y))))

  (defun sfb-ge-mask (b x y)
    "(if (>= x y) (ones W) 0) for 0 <= x, y < 2^(W-1)"
    (sfb-not b (sfb-lt-mask b x y)))

  (defun sfb-gt-mask (b x y)
    "(if (> x y) (ones W) 0) for 0 <= x, y < 2^(W-1)"
    (sfb-lt-mask b y x))

  (defun sfb-le-mask (b x y)
    "(if (<= x y) (ones W) 0) for 0 <= x, y < 2^(W-1)"
    (sfb-not b (sfb-lt-mask b y x)))

  (defun sfb-min-const (b x k)
    "min(x, k) for constant k >= 0"
    (let ((ck (sfb-const b k)))
      (sfb-select b (sfb-lt-mask b x ck) x ck)))

  (defun sfb-sticky-shr (b x n nbits)
    "shift X right by NBITS-bit count N (0 <= N < 2^NBITS), returning (values q sticky)
     where q = x >> n and sticky is 0 or 1 iff any shifted-out bit is 1"
    (let ((cur x) (st-bits (sfb-const b 0)))
      (dotimes (k nbits)
        (let* ((s (ash 1 k))
               (m (sfb-bit-mask b n k))
               (dropped (sfb-and b cur (sfb-const b (1- (ash 1 s)))))
               (shifted (sfb-shr b cur s)))
          (setq st-bits (sfb-or b st-bits (sfb-and b m dropped))
                cur (sfb-select b m shifted cur))))
      (values cur (sfb-and b (sfb-nz-mask b st-bits) (sfb-const b 1)))))

  (defun sfb-var-shl-small (b x n nbits)
    "shift X left by NBITS-bit count N (0 <= N < 2^NBITS) using constant shifts + select"
    (let ((cur x))
      (dotimes (k nbits cur)
        (let* ((s (ash 1 k))
               (m (sfb-bit-mask b n k))
               (shifted (sfb-shl b cur s)))
          (setq cur (sfb-select b m shifted cur))))))

  (defun sfb-norm24 (b x)
    "normalize 24-bit nonzero unsigned X (1 <= X < 2^24) so bit 23 = 1 -> (values norm lz)
     where lz is the left-shift count in [0, 23]"
    (let ((cur x) (lz (sfb-const b 0)))
      (dolist (step '((16 8) (8 16) (4 20) (2 22) (1 23)))
        (destructuring-bind (sh test-shr) step
          (let ((zero-hi (sfb-eq-mask b (sfb-shr b cur test-shr) (sfb-const b 0))))
            (setq cur (sfb-select b zero-hi (sfb-shl b cur sh) cur)
                  lz (sfb-select b zero-hi (sfb-add b lz (sfb-const b sh)) lz)))))
      (values cur lz)))

  (defun sfb-norm53 (b x)
    "normalize 53-bit nonzero unsigned X (1 <= X < 2^53) so bit 52 = 1 -> (values norm lz)
     where lz is the left-shift count in [0, 52]"
    (let ((cur x) (lz (sfb-const b 0)))
      (dolist (step '((32 21) (16 37) (8 45) (4 49) (2 51) (1 52)))
        (destructuring-bind (sh test-shr) step
          (let ((zero-hi (sfb-eq-mask b (sfb-shr b cur test-shr) (sfb-const b 0))))
            (setq cur (sfb-select b zero-hi (sfb-shl b cur sh) cur)
                  lz (sfb-select b zero-hi (sfb-add b lz (sfb-const b sh)) lz)))))
      (values cur lz)))

  (defun sfb-unpack32 (b x)
    "unpack 32-bit IEEE binary32 X -> (values sign exp-b sig24 is-zero is-inf is-nan)
     where:
       sign    : 0 or 1
       exp-b   : biased leading-1 exponent (unbiased e + 512, in [363, 639] for finite nonzero)
       sig24   : normalized 24-bit significand (bit 23 = 1 when nonzero, 0 when zero)
       is-zero, is-inf, is-nan : full-word masks (0 or ones-W)"
    (let* ((x32 (sfb-and b x (sfb-const b #xFFFFFFFF)))
           (sign (sfb-shr b x32 31))
           (mag (sfb-and b x32 (sfb-const b #x7FFFFFFF)))
           (exp (sfb-shr b mag 23))
           (frac (sfb-and b x32 (sfb-const b #x7FFFFF)))
           (c0 (sfb-const b 0))
           (cinf (sfb-const b #x7F800000))
           (is-zero (sfb-eq-mask b mag c0))
           (is-inf (sfb-eq-mask b mag cinf))
           (is-nan (sfb-lt-mask b cinf mag))
           (is-exp0 (sfb-eq-mask b exp c0))
           (is-sub (sfb-and b is-exp0 (sfb-not b is-zero))))
      (multiple-value-bind (m-sub lz-sub) (sfb-norm24 b frac)
        (let* ((m-norm (sfb-or b frac (sfb-const b #x800000)))
               ;; normal: e = exp - 127 -> exp-b = exp + 385
               (exp-norm-b (sfb-add b exp (sfb-const b 385)))
               ;; subnormal: e = -126 - lz-sub -> exp-b = 386 - lz-sub (lz-sub <= 23 -> never borrows)
               (exp-sub-b (sfb-sub b (sfb-const b 386) lz-sub))
               (sig24 (sfb-select b is-zero c0 (sfb-select b is-sub m-sub m-norm)))
               (exp-b (sfb-select b is-sub exp-sub-b exp-norm-b)))
          (values sign exp-b sig24 is-zero is-inf is-nan)))))

  (defun sfb-round-inc (b rm sign lsb rbit sticky)
    "IEEE 754 rounding increment (0 or 1) for mode RM (:rne :rna :rtz :rup :rdn)"
    (ecase rm
      (:rne (sfb-and b rbit (sfb-or b sticky lsb)))
      (:rna rbit)
      (:rtz (sfb-const b 0))
      (:rup (sfb-and b (sfb-or b rbit sticky) (sfb-xor b sign (sfb-const b 1))))
      (:rdn (sfb-and b (sfb-or b rbit sticky) sign))))

  (defun sfb-round32 (b sign exp-b sig53 rm)
    "round nonzero normalized (-1)^SIGN * SIG53 * 2^(exp-b - 512 - 52) (bit 52 of SIG53 = 1,
     bit 0 may carry sticky) to IEEE 754 binary32 in rounding mode RM"
    (let* ((c1 (sfb-const b 1))
           (c386 (sfb-const b 386))
           (is-tiny (sfb-lt-mask b exp-b c386))
           ;; sub-extra = (if (< exp-b 386) (- 386 exp-b) 0), clamped to 25 (no borrow!)
           (exp-clamped (sfb-select b is-tiny exp-b c386))
           (sub-extra (sfb-min-const b (sfb-sub b c386 exp-clamped) 25))
           ;; collapse bottom 28 bits of sig53 into sticky bit 0 of a 26-bit value s26:
           ;; bits 25..2 = sig53[52..29], bit 1 = sig53[28], bit 0 = (sig53[27..0] != 0)
           (sig25 (sfb-shr b sig53 28))
           (low28 (sfb-and b sig53 (sfb-const b #xFFFFFFF)))
           (st0 (sfb-and b (sfb-nz-mask b low28) c1))
           (s26 (sfb-or b (sfb-shl b sig25 1) st0)))
      (multiple-value-bind (s26-sh st-extra) (sfb-sticky-shr b s26 sub-extra 5)
        (let* ((q (sfb-shr b s26-sh 2))
               (rbit (sfb-and b (sfb-shr b s26-sh 1) c1))
               (sticky (sfb-or b (sfb-and b s26-sh c1) st-extra))
               (lsb (sfb-and b q c1))
               (inc (sfb-round-inc b rm sign lsb rbit sticky))
               (q2 (sfb-add b q inc))
               ;; normal: base-exp = exp-b - 386 (>= 0); tiny: base-exp = 0
               ;; mag = (base-exp << 23) + q2 handles subnormal->normal promotion and mantissa carry!
               (exp-ge (sfb-select b is-tiny c386 exp-b))
               (base-exp (sfb-sub b exp-ge c386))
               (mag (sfb-add b (sfb-shl b base-exp 23) q2))
               (cinf (sfb-const b #x7F800000))
               (cmax (sfb-const b #x7F7FFFFF))
               (is-ovf (sfb-ge-mask b mag cinf))
               (sign-mask (sfb-bit-mask b sign 0))
               (ovf-mag (ecase rm
                          ((:rne :rna) cinf)
                          (:rtz cmax)
                          (:rup (sfb-select b sign-mask cmax cinf))
                          (:rdn (sfb-select b sign-mask cinf cmax))))
               (mag-final (sfb-select b is-ovf ovf-mag mag)))
          (sfb-or b (sfb-shl b sign 31) mag-final)))))

  (defun sfb-add48 (b sa ea-b xa48 za sb eb-b xb48 zb rm)
    "exact single-rounding IEEE binary32 sum of two signed 48-bit normalized values:
     (-1)^sa * xa48 * 2^(ea-b - 512 - 47) + (-1)^sb * xb48 * 2^(eb-b - 512 - 47).
     Used by both fadd/fsub (with 24-bit sigs shifted left 24) and ffma (48-bit exact product)."
    (let* ((c0 (sfb-const b 0))
           ;; both zero: -0 for (-0 + -0) or any in :rdn
           (both-z (sfb-and b za zb))
           (z-sign (if (eq rm :rdn) (sfb-or b sa sb) (sfb-and b sa sb)))
           (both-z-res (sfb-shl b z-sign 31))
           ;; swap so big has larger (exp, sig) -> guaranteed big >= small!
           (swap (sfb-or b (sfb-lt-mask b ea-b eb-b)
                         (sfb-and b (sfb-eq-mask b ea-b eb-b) (sfb-lt-mask b xa48 xb48))))
           (s-big (sfb-select b swap sb sa))
           (s-sm  (sfb-select b swap sa sb))
           (e-big (sfb-select b swap eb-b ea-b))
           (e-sm  (sfb-select b swap ea-b eb-b))
           (x-big (sfb-select b swap xb48 xa48))
           (x-sm  (sfb-select b swap xa48 xb48))
           ;; exponent difference d >= 0 (never borrows); clamp shift to 51
           (d (sfb-min-const b (sfb-sub b e-big e-sm) 51))
           ;; place big at bits 51..4 (scale 2^4) and shift (x-sm << 3) right by d with sticky:
           ;; small = (q51 << 1) | st51 keeps bits 51..1 exact and sticky strictly in bit 0!
           (big (sfb-shl b x-big 4))
           (s51 (sfb-shl b x-sm 3)))
      (multiple-value-bind (q51 st51) (sfb-sticky-shr b s51 d 6)
        (let* ((small (sfb-or b (sfb-shl b q51 1) st51))
               (same-sign (sfb-eq-mask b s-big s-sm))
               (raw (sfb-select b same-sign (sfb-add b big small) (sfb-sub b big small)))
               (is-cancel (sfb-eq-mask b raw c0))
               (cancel-res (if (eq rm :rdn) (sfb-const b #x80000000) c0))
               ;; guard against raw = 0 in norm53 (select overwrites anyway)
               (raw-safe (sfb-select b is-cancel (sfb-const b 1) raw)))
          (multiple-value-bind (sig53 lz53) (sfb-norm53 b raw-safe)
            (let* (;; big had leading 1 at bit 51 (weight e-big), so bit 52 has weight e-big + 1
                   (e-res-b (sfb-sub b (sfb-add b e-big (sfb-const b 1)) lz53))
                   (sum-res (sfb-round32 b s-big e-res-b sig53 rm))
                   ;; if one operand is zero, round the other alone (exact for 24-bit, rounds 48-bit FMA product!)
                   (one-z (sfb-or b za zb))
                   (nz-s (sfb-select b za sb sa))
                   (nz-e (sfb-select b za eb-b ea-b))
                   (nz-x (sfb-select b za xb48 xa48))
                   (nz-res (sfb-round32 b nz-s nz-e (sfb-shl b nz-x 5) rm))
                   (r1 (sfb-select b is-cancel cancel-res sum-res))
                   (r2 (sfb-select b one-z nz-res r1)))
              (sfb-select b both-z both-z-res r2)))))))

  (defun softf-lower (op fmt rm &key (signed t) (lo -2147483648) (hi 2147483647))
    "lower IEEE 754 primitive (OP FMT RM) to a host-neutral pure-integer SSA program"
    (unless (softf-supported-p op fmt rm)
      (error "softf: unsupported operation (~S ~S ~S)" op fmt rm))
    (let ((b (make-sf-builder))
          (inputs nil)
          (result nil))
      (ecase op
        (fneg
         (setq inputs '(%a)
               result (sfb-xor b (sfb-and b '%a (sfb-const b #xFFFFFFFF)) (sfb-const b #x80000000))))
        (fabs
         (setq inputs '(%a)
               result (sfb-and b '%a (sfb-const b #x7FFFFFFF))))
        ((feq flt fle funord)
         (setq inputs '(%a %b))
         (let* ((a32 (sfb-and b '%a (sfb-const b #xFFFFFFFF)))
                (b32 (sfb-and b '%b (sfb-const b #xFFFFFFFF)))
                (cinf (sfb-const b #x7F800000))
                (cmag (sfb-const b #x7FFFFFFF))
                (csign (sfb-const b #x80000000))
                (ma (sfb-and b a32 cmag))
                (mb (sfb-and b b32 cmag))
                (unord (sfb-or b (sfb-lt-mask b cinf ma) (sfb-lt-mask b cinf mb))))
           (if (eq op 'funord)
               (setq result (sfb-and b unord (sfb-const b 1)))
               (let* ((sa (sfb-bit-mask b a32 31))
                      (sb (sfb-bit-mask b b32 31))
                      ;; non-negative monotonic order key: 2^31 + mag (pos), 2^31 - mag (neg)
                      ;; (-0 and +0 both map to 2^31!)
                      (ka (sfb-select b sa (sfb-sub b csign ma) (sfb-add b csign ma)))
                      (kb (sfb-select b sb (sfb-sub b csign mb) (sfb-add b csign mb)))
                      (cmp (ecase op
                             (feq (sfb-eq-mask b ka kb))
                             (flt (sfb-lt-mask b ka kb))
                             (fle (sfb-le-mask b ka kb)))))
                 (setq result (sfb-and b (sfb-and b (sfb-not b unord) cmp) (sfb-const b 1)))))))
        ((fadd fsub)
         (setq inputs '(%a %b))
         (let ((b-in (if (eq op 'fsub)
                         (sfb-xor b (sfb-and b '%b (sfb-const b #xFFFFFFFF)) (sfb-const b #x80000000))
                         (sfb-and b '%b (sfb-const b #xFFFFFFFF))))
               (a-in (sfb-and b '%a (sfb-const b #xFFFFFFFF))))
           (multiple-value-bind (sa ea-b sig-a za inf-a nan-a) (sfb-unpack32 b a-in)
             (multiple-value-bind (sb eb-b sig-b zb inf-b nan-b) (sfb-unpack32 b b-in)
               (let* ((fin (sfb-add48 b sa ea-b (sfb-shl b sig-a 24) za
                                      sb eb-b (sfb-shl b sig-b 24) zb (or rm :rne)))
                      (dnan (sfb-const b #x7FC00000))
                      (inf-cancel (sfb-and b (sfb-and b inf-a inf-b) (sfb-not b (sfb-eq-mask b sa sb))))
                      (any-nan (sfb-or b nan-a (sfb-or b nan-b inf-cancel)))
                      (r1 (sfb-select b inf-b b-in fin))
                      (r2 (sfb-select b inf-a a-in r1)))
                 (setq result (sfb-select b any-nan dnan r2)))))))
        (fmul
         (setq inputs '(%a %b))
         (multiple-value-bind (sa ea-b sig-a za inf-a nan-a) (sfb-unpack32 b '%a)
           (multiple-value-bind (sb eb-b sig-b zb inf-b nan-b) (sfb-unpack32 b '%b)
             (let* ((s (sfb-xor b sa sb))
                    (p48 (sfb-mul24 b sig-a sig-b))
                    (hi-bit (sfb-bit-mask b p48 47))
                    (sig53 (sfb-select b hi-bit (sfb-shl b p48 5) (sfb-shl b p48 6)))
                    (esum (sfb-add b ea-b eb-b))
                    ;; min esum for nonzero finite is 363+363=726 > 512 -> never borrows
                    (ep-b (sfb-select b hi-bit
                                      (sfb-sub b esum (sfb-const b 511))
                                      (sfb-sub b esum (sfb-const b 512))))
                    (fin (sfb-round32 b s ep-b sig53 (or rm :rne)))
                    (dnan (sfb-const b #x7FC00000))
                    (any-inf (sfb-or b inf-a inf-b))
                    (any-z (sfb-or b za zb))
                    (inf-res (sfb-or b (sfb-shl b s 31) (sfb-const b #x7F800000)))
                    (z-res (sfb-shl b s 31))
                    (bad (sfb-or b (sfb-or b nan-a nan-b) (sfb-and b any-inf any-z)))
                    (r1 (sfb-select b any-z z-res fin))
                    (r2 (sfb-select b any-inf inf-res r1)))
               (setq result (sfb-select b bad dnan r2))))))
        (ffma
         (setq inputs '(%a %b %c))
         (let ((c-in (sfb-and b '%c (sfb-const b #xFFFFFFFF))))
           (multiple-value-bind (sa ea-b sig-a za inf-a nan-a) (sfb-unpack32 b '%a)
             (multiple-value-bind (sb eb-b sig-b zb inf-b nan-b) (sfb-unpack32 b '%b)
               (multiple-value-bind (sc ec-b sig-c zc inf-c nan-c) (sfb-unpack32 b c-in)
                 (let* ((sp (sfb-xor b sa sb))
                        (p-zero (sfb-or b za zb))
                        (p48 (sfb-mul24 b sig-a sig-b))
                        (hi-bit (sfb-bit-mask b p48 47))
                        (xp48 (sfb-select b p-zero (sfb-const b 0)
                                          (sfb-select b hi-bit p48 (sfb-shl b p48 1))))
                        (esum (sfb-add b ea-b eb-b))
                        (ep-b (sfb-select b hi-bit
                                          (sfb-sub b esum (sfb-const b 511))
                                          (sfb-sub b esum (sfb-const b 512))))
                        (fin (sfb-add48 b sp ep-b xp48 p-zero
                                        sc ec-b (sfb-shl b sig-c 24) zc (or rm :rne)))
                        (dnan (sfb-const b #x7FC00000))
                        (p-inf (sfb-or b inf-a inf-b))
                        (inf-zero (sfb-and b p-inf p-zero))
                        (inf-cancel (sfb-and b (sfb-and b p-inf inf-c) (sfb-not b (sfb-eq-mask b sp sc))))
                        (any-nan (sfb-or b nan-a (sfb-or b nan-b (sfb-or b nan-c (sfb-or b inf-zero inf-cancel)))))
                        (p-inf-res (sfb-or b (sfb-shl b sp 31) (sfb-const b #x7F800000)))
                        (r1 (sfb-select b inf-c c-in fin))
                        (r2 (sfb-select b p-inf p-inf-res r1)))
                   (setq result (sfb-select b any-nan dnan r2))))))))
        (int-to-f
         (setq inputs '(%a))
         (let* ((x32 (sfb-and b '%a (sfb-const b #xFFFFFFFF)))
                (c0 (sfb-const b 0))
                (sign (if signed (sfb-shr b x32 31) c0))
                (s-mask (if signed (sfb-bit-mask b x32 31) c0))
                ;; for signed negative x32, 2^32 - x32 is |x| in [1, 2^31] (never borrows!)
                (mag (if signed
                         (sfb-select b s-mask (sfb-sub b (sfb-const b #x100000000) x32) x32)
                         x32))
                (is-z (sfb-eq-mask b mag c0))
                (mag-safe (sfb-select b is-z (sfb-const b 1) mag)))
           (multiple-value-bind (sig53 lz53) (sfb-norm53 b mag-safe)
             ;; leading bit of mag was at 52 - lz53 -> exp-b = 512 + 52 - lz53 = 564 - lz53
             (let* ((exp-b (sfb-sub b (sfb-const b 564) lz53))
                    (res (sfb-round32 b sign exp-b sig53 (or rm :rne))))
               (setq result (sfb-select b is-z c0 res))))))
        (fcvt-to-int
         (unless (and (integerp lo) (integerp hi) (<= lo 0) (<= 0 hi)
                      (<= (- lo) #x80000000) (<= hi #xFFFFFFFF))
           (error "softf: fcvt-to-int bounds [~D, ~D] outside 32-bit range" lo hi))
         (setq inputs '(%a))
         (let* ((x32 (sfb-and b '%a (sfb-const b #xFFFFFFFF)))
                (sign (sfb-shr b x32 31))
                (s-mask (sfb-bit-mask b x32 31))
                (mag (sfb-and b x32 (sfb-const b #x7FFFFFFF)))
                (exp (sfb-shr b mag 23))
                (frac (sfb-and b x32 (sfb-const b #x7FFFFF)))
                (c0 (sfb-const b 0))
                (c1 (sfb-const b 1))
                (c126 (sfb-const b 126))
                (c150 (sfb-const b 150))
                (c159 (sfb-const b 159))
                (is-nan (sfb-lt-mask b (sfb-const b #x7F800000) mag))
                (is-lt-half (sfb-lt-mask b exp c126))
                (is-lt-23 (sfb-lt-mask b exp c150))
                (is-big (sfb-ge-mask b exp c159))
                (sig-raw (sfb-select b (sfb-eq-mask b exp c0) frac (sfb-or b frac (sfb-const b #x800000))))
                ;; Case 1: 126 <= exp < 150 -> shift (sig-raw << 1) right by (150 - exp) in [1, 24]
                (exp-s (sfb-select b is-lt-23 (sfb-select b is-lt-half c126 exp) c150))
                (rshift (sfb-sub b c150 exp-s)))
           (multiple-value-bind (qs st) (sfb-sticky-shr b (sfb-shl b sig-raw 1) rshift 5)
             (let* ((q-mid (sfb-shr b qs 1))
                    (r-mid (sfb-and b qs c1))
                    (q-sm (sfb-select b is-lt-half c0 q-mid))
                    (r-sm (sfb-select b is-lt-half c0 r-mid))
                    (st-sm (sfb-select b is-lt-half (sfb-and b (sfb-nz-mask b mag) c1) st))
                    (inc (sfb-round-inc b (or rm :rtz) sign (sfb-and b q-sm c1) r-sm st-sm))
                    (mag-sm (sfb-add b q-sm inc))
                    ;; Case 2: 150 <= exp < 159 -> shift sig-raw left by (exp - 150) in [0, 8]
                    (exp-l (sfb-select b is-lt-23 c150 (sfb-min-const b exp 158)))
                    (lshift (sfb-sub b exp-l c150))
                    (mag-ex (sfb-var-shl-small b sig-raw lshift 4))
                    (mag-fin (sfb-select b is-lt-23 mag-sm mag-ex))
                    ;; Saturation to [lo, hi] returned as 32-bit two's-complement bits
                    (hi-c (sfb-const b hi))
                    (lo-abs-c (sfb-const b (- lo)))
                    (lo-bits (sfb-const b (ldb (byte 32 0) lo)))
                    (pos-ovf (sfb-or b is-big (sfb-gt-mask b mag-fin hi-c)))
                    (pos-res (sfb-select b pos-ovf hi-c mag-fin))
                    (neg-ovf (sfb-or b is-big (sfb-ge-mask b mag-fin lo-abs-c)))
                    (neg-zero (sfb-eq-mask b mag-fin c0))
                    ;; guard subtraction against mag-fin > 2^32 (masked out by neg-ovf anyway)
                    (neg-safe (sfb-select b neg-ovf c0 mag-fin))
                    (neg-val (sfb-select b neg-zero c0 (sfb-sub b (sfb-const b #x100000000) neg-safe)))
                    (neg-res (sfb-select b neg-ovf lo-bits neg-val))
                    (sat-res (sfb-select b s-mask neg-res pos-res)))
               (setq result (sfb-select b is-nan c0 sat-res)))))))
      (list :op op :fmt fmt :rm rm :inputs inputs
            :steps (nreverse (sfb-steps b)) :result result)))

  ;; ---- covering a soft-float IR program onto ANY host's DEFINSN tiles -------------

  (defun softf-plan-tile-count (plan)
    "number of host tile (:op ...) nodes in PLAN"
    (cond ((or (null plan) (member (car plan) '(:leaf :call))) 0)
          ((eq (car plan) :static) (+ (softf-plan-tile-count (third plan)) (softf-plan-tile-count (fourth plan))))
          (t (+ 1 (loop for c in (cddddr plan) sum (softf-plan-tile-count c))))))

  (defun softf-plan-tile-cost (plan host)
    "total cost of PLAN under HOST's cost model"
    (let ((tcost (host-entry host :cost))
          (lcost (host-entry host :leaf-cost nil)))
      (labels ((walk (p kind)
                 (cond ((null p) 0)
                       ((eq (car p) :leaf) (if lcost (funcall lcost (second p) kind) 0))
                       ((eq (car p) :static) (max (walk (third p) kind) (walk (fourth p) kind)))
                       (t (+ (funcall tcost (second p) (third p))
                             (loop for c in (cddddr p) for k in (fourth p) sum (walk c k)))))))
        (walk plan :i64))))

  (defun softf-cover-ir (ir host)
    "cover every step of host-neutral soft-float IR onto HOST's own DEFINSN tiles"
    (let* ((basis (softf-host-basis host))
           (out-steps nil)
           (gen 0)
           (total-tiles 0)
           (total-cost 0))
      (flet ((emit-plan (var plan)
               (incf total-tiles (softf-plan-tile-count plan))
               (incf total-cost (softf-plan-tile-cost plan host))
               (push (cons var plan) out-steps)
               var)
             (fresh ()
               (intern (format nil "%SM~D" (incf gen)) :isel))
             (rleaf (v) (list :leaf (list :reg v))))
        (dolist (step (getf ir :steps))
          (destructuring-bind (var tag &rest args) step
            (ecase tag
              (:const
               (emit-plan var (softf-derive-const-plan basis host (first args))))
              (:and
               (emit-plan var (softf-subst-plan (getf basis :and)
                                                (list (cons '%a (rleaf (first args)))
                                                      (cons '%b (rleaf (second args)))))))
              (:or
               (emit-plan var (softf-subst-plan (getf basis :or)
                                                (list (cons '%a (rleaf (first args)))
                                                      (cons '%b (rleaf (second args)))))))
              (:xor
               (emit-plan var (softf-subst-plan (getf basis :xor)
                                                (list (cons '%a (rleaf (first args)))
                                                      (cons '%b (rleaf (second args)))))))
              (:not
               (emit-plan var (softf-subst-plan (getf basis :not)
                                                (list (cons '%a (rleaf (first args)))))))
              (:shl
               (emit-plan var (funcall (getf basis :shl-plan) (rleaf (first args)) (second args))))
              (:shr
               (emit-plan var (funcall (getf basis :shr-plan) (rleaf (first args)) (second args))))
              (:bit-mask
               (emit-plan var (funcall (getf basis :bit-mask-plan) (rleaf (first args)) (second args))))
              (:add
               (emit-plan var (softf-subst-plan (getf basis :add)
                                                (list (cons '%a (rleaf (first args)))
                                                      (cons '%b (rleaf (second args)))))))
              (:sub
               (emit-plan var (softf-subst-plan (getf basis :sub)
                                                (list (cons '%a (rleaf (first args)))
                                                      (cons '%b (rleaf (second args)))))))
              (:lt-mask
               (emit-plan var (softf-subst-plan (getf basis :lt-mask)
                                                (list (cons '%a (rleaf (first args)))
                                                      (cons '%b (rleaf (second args)))))))
              (:select
               (emit-plan var (softf-subst-plan (getf basis :select)
                                                (list (cons '%m (rleaf (first args)))
                                                      (cons '%a (rleaf (second args)))
                                                      (cons '%b (rleaf (third args)))))))
              (:mul24
               (let ((xa (first args)) (xb (second args)))
                 (if (getf basis :mul)
                     ;; host has hardware integer multiply tile: 1 tile!
                     (emit-plan var (softf-subst-plan (getf basis :mul)
                                                      (list (cons '%a (rleaf xa))
                                                            (cons '%b (rleaf xb)))))
                     ;; host has no multiply tile: 24-step branchless shift-and-add on host's own tiles
                     (let ((acc (emit-plan (fresh) (getf basis :zero))))
                       (dotimes (i 24)
                         (let* ((m (emit-plan (fresh) (funcall (getf basis :bit-mask-plan) (rleaf xb) i)))
                                (sh (if (= i 0) xa (emit-plan (fresh) (funcall (getf basis :shl-plan) (rleaf xa) i))))
                                (term (emit-plan (fresh) (softf-subst-plan (getf basis :and)
                                                                           (list (cons '%a (rleaf m))
                                                                                 (cons '%b (rleaf sh))))))
                                (dst (if (= i 23) var (fresh))))
                           (setq acc (emit-plan dst (softf-subst-plan (getf basis :add)
                                                                      (list (cons '%a (rleaf acc))
                                                                            (cons '%b (rleaf term)))))))))))))))
        (list :op (getf ir :op) :fmt (getf ir :fmt) :rm (getf ir :rm)
              :width (getf basis :width)
              :inputs (getf ir :inputs)
              :steps (nreverse out-steps)
              :result (getf ir :result)
              :tile-count total-tiles
              :cost total-cost))))

  (defun softf-cover (op fmt rm host &key (signed t) (lo -2147483648) (hi 2147483647))
    "lower IEEE 754 primitive (OP FMT RM) and cover every step onto HOST's own tiles"
    (softf-cover-ir (softf-lower op fmt rm :signed signed :lo lo :hi hi) host))

  ;; ---- expression-level lowering & covering onto host integer tiles ---------------

  (defun softf-cover-expr (expr host)
    "cover an IEEE 754 binary32 expression EXPR (e.g. (fadd :f32 :rne (:reg a) (:reg b)),
     (ffma :f32 :rne (:reg a) (:reg b) (:reg c)), (int-to-f :f32 :rne (sext 32 (:reg a))),
     (wrap 32 (fcvt-to-int :f32 :rtz (:reg a) -2147483648 2147483647)), or nested
     combinations of them) onto HOST's own integer tiles when HOST lacks hardware float
     tiles (SOFTF-HOST-NEEDS-P); returns a softf-plan or nil if HOST has native float tiles"
    (let* ((inner (if (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
                           (consp (third expr)) (eq (car (third expr)) 'fcvt-to-int))
                      (third expr)
                      expr))
           (op (and (consp inner) (car inner)))
           (fmt (and (consp inner) (second inner)))
           (rm (and (consp inner)
                    (member op '(fadd fsub fmul ffma int-to-f fcvt-to-int))
                    (third inner))))
      (when (softf-host-needs-p host op fmt rm)
        (let* ((inputs nil) (steps nil) (gen 0) (total-tiles 0) (total-cost 0)
               (basis (softf-host-basis host)))
          (labels ((fresh () (intern (format nil "%SE~D" (incf gen)) :isel))
                   (lower-sub (e)
                     (cond
                       ((and (consp e) (eq (car e) :reg))
                        (pushnew (second e) inputs)
                        (second e))
                       ((integerp e)
                        (let* ((v (fresh))
                               (p (softf-derive-const-plan basis host e)))
                          (incf total-tiles (softf-plan-tile-count p))
                          (incf total-cost (softf-plan-tile-cost p host))
                          (push (cons v p) steps)
                          v))
                       ((and (consp e) (eq (car e) 'wrap) (eql (second e) 32)
                             (consp (third e)) (eq (car (third e)) 'fcvt-to-int))
                        (lower-sub (third e)))
                       ((and (consp e) (softf-supported-p (car e) (second e)
                                                          (and (member (car e) '(fadd fsub fmul ffma int-to-f fcvt-to-int))
                                                               (third e))))
                        (let* ((sop (car e)) (sfmt (second e))
                               (has-rm (member sop '(fadd fsub fmul ffma int-to-f fcvt-to-int)))
                               (srm (and has-rm (third e)))
                               (sargs (if has-rm (cdddr e) (cddr e)))
                               (signed t) (lo -2147483648) (hi 2147483647)
                               (arg-vars
                                 (cond
                                   ((eq sop 'int-to-f)
                                    (let ((arg (first sargs)))
                                      (cond ((and (consp arg) (eq (car arg) 'sext) (eql (second arg) 32))
                                             (setq signed t) (list (lower-sub (third arg))))
                                            ((and (consp arg) (eq (car arg) 'wrap) (eql (second arg) 32))
                                             (setq signed nil) (list (lower-sub (third arg))))
                                            (t (list (lower-sub arg))))))
                                   ((eq sop 'fcvt-to-int)
                                    (setq lo (second sargs) hi (third sargs))
                                    (list (lower-sub (first sargs))))
                                   (t (mapcar #'lower-sub sargs))))
                               (sub-plan (softf-cover sop sfmt srm host :signed signed :lo lo :hi hi))
                               (rename (mapcar #'cons (getf sub-plan :inputs) arg-vars)))
                          ;; alpha-rename every intermediate step of sub-plan so nested ops never collide
                          (dolist (st (getf sub-plan :steps))
                            (let ((nv (fresh)))
                              (push (cons (car st) nv) rename)
                              (let ((rp (softf-subst-plan (cdr st)
                                                          (mapcar (lambda (p) (cons (car p) (list :leaf (list :reg (cdr p)))))
                                                                  rename))))
                                (incf total-tiles (softf-plan-tile-count rp))
                                (incf total-cost (softf-plan-tile-cost rp host))
                                (push (cons nv rp) steps))))
                          (cdr (assoc (getf sub-plan :result) rename))))
                       (t (error "softf: unsupported subexpression ~S" e)))))
            (let ((res (lower-sub expr)))
              (list :op op :fmt fmt :rm rm :width (getf basis :width)
                    :inputs (nreverse inputs)
                    :steps (nreverse steps)
                    :result res
                    :tile-count total-tiles
                    :cost total-cost)))))))

  ;; ---- compiling & executing covered host tile plans ------------------------------

  (defun softf-plan-ops (splan)
    "distinct host tile op names used across all steps of covered softf-plan SPLAN"
    (let ((ops nil))
      (labels ((walk (p)
                 (cond ((or (null p) (member (car p) '(:leaf :call))) nil)
                       ((eq (car p) :static) (walk (third p)) (walk (fourth p)))
                       (t (pushnew (second p) ops :test #'equal)
                          (mapc #'walk (cddddr p))))))
        (dolist (st (getf splan :steps) (nreverse ops))
          (walk (cdr st))))))

  (defun softf-compile-plan (splan host)
    "compile a covered softf-plan SPLAN into a Lisp function executing ONLY HOST's own
     DEFINSN tile bodies (via PLAN-EXPR) in sequence"
    (let* ((tiles (host-plan-tiles host))
           (operand (host-entry host :operand))
           (inputs (getf splan :inputs))
           (steps (getf splan :steps))
           (idx-map (make-hash-table :test 'eq))
           (n 0)
           (regs-sym (gensym "REGS"))
           (in-syms (loop for s in inputs collect (gensym (symbol-name s)))))
      (dolist (s inputs)
        (setf (gethash s idx-map) n)
        (incf n))
      (dolist (st steps)
        (setf (gethash (car st) idx-map) n)
        (incf n))
      (labels ((sub-regs (x)
                 (cond ((atom x) x)
                       ((eq (car x) 'quote) x)
                       ((and (eq (car x) :reg) (gethash (second x) idx-map))
                        `(aref ,regs-sym ,(gethash (second x) idx-map)))
                       (t (cons (sub-regs (car x)) (sub-regs (cdr x)))))))
        (let ((body-forms
                (append
                 (loop for sym in in-syms for i from 0
                       collect `(setf (aref ,regs-sym ,i) ,sym))
                 (loop for (var . plan) in steps
                       for expr = (plan-expr plan tiles operand)
                       collect `(setf (aref ,regs-sym ,(gethash var idx-map)) ,(sub-regs expr)))
                 (list `(aref ,regs-sym ,(gethash (getf splan :result) idx-map))))))
          (eval `(function (lambda ,in-syms
                             (let ((,regs-sym (make-array ,n :initial-element 0)))
                               ,@body-forms))))))))

  (defun softf-eval-plan (splan host &rest args)
    "evaluate covered softf-plan SPLAN on HOST for concrete input arguments ARGS"
    (apply (softf-compile-plan splan host) args))

  (defun softf-ref-fn (op fmt rm &key (signed t) (lo -2147483648) (hi 2147483647))
    "reference core/float.lisp function for (OP FMT RM)"
    (ecase op
      (fneg (eval `(function (lambda (a) (fneg ,fmt (wrap 32 a))))))
      (fabs (eval `(function (lambda (a) (fabs ,fmt (wrap 32 a))))))
      (feq  (eval `(function (lambda (a b) (feq ,fmt (wrap 32 a) (wrap 32 b))))))
      (flt  (eval `(function (lambda (a b) (flt ,fmt (wrap 32 a) (wrap 32 b))))))
      (fle  (eval `(function (lambda (a b) (fle ,fmt (wrap 32 a) (wrap 32 b))))))
      (funord (eval `(function (lambda (a b) (funord ,fmt (wrap 32 a) (wrap 32 b))))))
      (fadd (eval `(function (lambda (a b) (fadd ,fmt ,(or rm :rne) (wrap 32 a) (wrap 32 b))))))
      (fsub (eval `(function (lambda (a b) (fsub ,fmt ,(or rm :rne) (wrap 32 a) (wrap 32 b))))))
      (fmul (eval `(function (lambda (a b) (fmul ,fmt ,(or rm :rne) (wrap 32 a) (wrap 32 b))))))
      (ffma (eval `(function (lambda (a b c) (ffma ,fmt ,(or rm :rne) (wrap 32 a) (wrap 32 b) (wrap 32 c))))))
      (int-to-f
       (if signed
           (eval `(function (lambda (a) (int-to-f ,fmt ,(or rm :rne) (sext 32 (wrap 32 a))))))
           (eval `(function (lambda (a) (int-to-f ,fmt ,(or rm :rne) (wrap 32 a)))))))
      (fcvt-to-int
       (eval `(function (lambda (a) (wrap 32 (fcvt-to-int ,fmt ,(or rm :rtz) (wrap 32 a) ,lo ,hi))))))))

  (defun softf-verify (op fmt rm host vectors &key (signed t) (lo -2147483648) (hi 2147483647))
    "cover (OP FMT RM) onto HOST's integer tiles, run the compiled host tile plan
     against core/float.lisp on every tuple in VECTORS ->
     (values matches total first-mismatch plan)"
    (let* ((splan (softf-cover op fmt rm host :signed signed :lo lo :hi hi))
           (pfn (softf-compile-plan splan host))
           (rfn (softf-ref-fn op fmt rm :signed signed :lo lo :hi hi))
           (matches 0) (total 0) (first-bad nil))
      (dolist (vec vectors (values matches total first-bad splan))
        (incf total)
        (let ((got (apply pfn vec))
              (want (apply rfn vec)))
          (if (eql got want)
              (incf matches)
              (unless first-bad
                (setq first-bad (list :args vec :got got :want want)))))))))
