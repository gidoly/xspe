;;;; stack.lisp - generalized :stack memory subspace for HLE machines (host-neutral, ISA-neutral).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Replaces bespoke per-arch stack hacks with a generalized :stack memory subspace driven by
;;;; DEFABI (:sp), DEFMEM (:stack-subspace), and DEFINSN canonical semantics (isel::guest-writes).
;;;;
;;;; Runtime bounds check (proved exhaustively over all 192 input bits via ucas SAT for access
;;;; widths k in {1, 2, 4, 8, 16}, with stack_size <= 0xFFFFFFFF and stack_lo + stack_size <= 2^64):
;;;;
;;;;   neg_lo = wrap64(-stack_lo)
;;;;   neg_sz = wrap64(-stack_size)          ; 0 when disabled/unregistered (zero-default safe!)
;;;;   off    = wrap64(va + neg_lo)          ; va - stack_lo
;;;;   chk    = wrap64(off + (0x100000000 + k - 1) + neg_sz)
;;;;   in_bounds <=> ((off | chk) >> 32) == 0
;;;;
;;;; When in_bounds holds, [va, va + k) is guaranteed inside [stack_lo, stack_lo + stack_size) with
;;;; no 64-bit wrap, no underflow, and no partial-write straddling on 8B/16B pair accesses, so the
;;;; fast path performs direct host memory accesses at [membase + va] with zero software masking.
;;;; Any out-of-bounds, straddling, or unregistered access branches cleanly to rec-emit-fallback.

(in-package :rec)

;;; ---- per-thread :stack subspace descriptor (TLS) -------------------------------------------

(declaim (type u64 *rec-stack-lo* *rec-stack-size* *rec-stack-emitted*)
         (type u8 *rec-stack-enabled*))
(define-tls *rec-stack-lo* *rec-stack-size*)

(defparameter *rec-stack-lo* 0 "current thread's :stack subspace guest base address")
(defparameter *rec-stack-size* 0 "current thread's :stack subspace size in bytes (0: inactive)")
(defparameter *rec-stack-enabled*
  (if (and (build-has :direct-stack) (getf (find-model 'build nil) :stack-ram)) 1 0)
  "1: emit generalized :stack subspace fast paths when declared")
(defparameter *rec-stack-emitted* 0 "count of stack accesses emitted on the generalized :stack fast path")

(defun rec-stack-valid-range-p (lo size)
  "true when [LO, LO + SIZE) is a valid non-wrapping :stack subspace (1 <= SIZE <= #xFFFFFFFF)"
  (declare (type u64 lo size))
  (and (> size 0)
       (<= size #xFFFFFFFF)
       (<= lo (- #xFFFFFFFFFFFFFFFF (- size 1)))))

(defun rec-stack-invalidate ()
  "invalidate the current thread's :stack subspace TLS descriptor"
  (setq *rec-stack-lo* 0
        *rec-stack-size* 0)
  nil)

(defun rec-stack-register (lo size)
  "register [LO, LO + SIZE) as the current thread's :stack subspace in TLS -> T if valid, NIL if invalidated"
  (declare (type u64 lo size))
  (if (rec-stack-valid-range-p lo size)
      (progn
        (setq *rec-stack-lo* lo
              *rec-stack-size* size)
        t)
      (progn
        (rec-stack-invalidate)
        nil)))

(defun rec-stack-in-bounds-p (va access-bytes)
  "true when [VA, VA + ACCESS-BYTES) lies wholly within the current thread's :stack subspace"
  (declare (type u64 va) (type u32 access-bytes))
  (let ((sz *rec-stack-size*)
        (k (the u64 access-bytes)))
    (declare (type u64 sz k))
    (and (> k 0)
         (<= sz #xFFFFFFFF)
         (>= sz k)
         (<= (wrap 64 (- va *rec-stack-lo*)) (- sz k)))))

(defun rec-stack-bounds-word-check (va neg-lo neg-sz access-bytes)
  "ucas-proved branchless bitvector bounds test matching generated code (1B..16B)"
  (declare (type u64 va neg-lo neg-sz) (type u32 access-bytes))
  (let* ((off (wrap 64 (+ va neg-lo)))
         (k-add (wrap 64 (+ #x100000000 (the u64 (- access-bytes 1)))))
         (chk (wrap 64 (+ off (wrap 64 (+ k-add neg-sz))))))
    (declare (type u64 off k-add chk))
    (= (ash (logior off chk) -32) 0)))

;;; ---- compile-time ISA-neutral canonical-semantics analyzer ---------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-stack-names-p (names x)
    "true when any symbol in NAMES appears anywhere in tree X"
    (if (consp x)
        (or (rec-stack-names-p names (car x)) (rec-stack-names-p names (cdr x)))
        (and (member x names :test #'eq) t)))

  (defun rec-stack-bare (x bits)
    "strip outer (WRAP N ...) and (LDB (BYTE S 0) ...) wrappers"
    (cond ((and (consp x) (eq (car x) 'wrap) (integerp (second x)) (>= (second x) bits))
           (rec-stack-bare (third x) bits))
          ((and (consp x) (eq (car x) 'ldb) (consp (second x)) (eq (car (second x)) 'byte)
                (eql (third (second x)) 0))
           (rec-stack-bare (third x) bits))
          (t x)))

  (defun rec-stack-reg-of (x)
    "return register-field symbol when X is (:REG F), else NIL"
    (and (consp x) (eq (car x) :reg) (symbolp (second x)) (second x)))

  (defun rec-stack-static-p (x fields)
    "true when X depends only on constants and instruction FIELDS (no registers/slots)"
    (cond ((consp x) (and (not (member (car x) '(:reg :rf :slot)))
                          (every (lambda (y) (rec-stack-static-p y fields)) (cdr x))))
          ((symbolp x) (and (assoc x fields) t))
          (t t)))

  (defun rec-stack-parse-addr (expr ea-bits fields)
    "parse ADDR as (values BASE-FIELD DISP-FORM), or (values NIL NIL)"
    (let ((x (rec-stack-bare expr ea-bits)))
      (cond
        ((rec-stack-reg-of x)
         (values (rec-stack-reg-of x) 0))
        ((and (consp x) (eq (car x) '+) (= (length x) 3))
         (let ((b (rec-stack-reg-of (rec-stack-bare (second x) ea-bits)))
               (d (third x)))
           (if (and b (rec-stack-static-p d fields))
               (values b d)
               (values nil nil))))
        (t (values nil nil)))))

  (defun rec-stack-addr-plus-p (expr base-addr delta ea-bits)
    "true when EXPR (stripped) is (+ BASE-ADDR DELTA) where BASE-ADDR is stripped"
    (let ((x (rec-stack-bare expr ea-bits)))
      (and (consp x) (eq (car x) '+) (= (length x) 3)
           (equal (rec-stack-bare (second x) ea-bits) base-addr)
           (eql (third x) delta))))

  (defun rec-stack-extract-zero-val (expr width)
    "parse stored value EXPR as (values FIELD ZERO-REG), or (values NIL 255)"
    (let ((x (rec-stack-bare expr width)))
      (cond
        ((rec-stack-reg-of x)
         (values (rec-stack-reg-of x) 255))
        ((and (consp x) (eq (car x) 'if) (= (length x) 4)
              (consp (second x)) (eq (car (second x)) '=)
              (symbolp (second (second x))) (integerp (third (second x)))
              (eql (third x) 0)
              (eq (rec-stack-reg-of (fourth x)) (second (second x))))
         (values (second (second x)) (third (second x))))
        (t (values nil 255)))))

  (defun rec-stack-extract-load (lhs-reg rhs reg-bits)
    "parse (:REG RT) load RHS as (values WIDTH ADDR-EXPR ZERO-REG), or NIL"
    (let ((x rhs) (zreg 255))
      (when (and (consp x) (eq (car x) 'if) (= (length x) 4)
                 (consp (second x)) (eq (car (second x)) '=)
                 (eq (second (second x)) lhs-reg) (integerp (third (second x)))
                 (equal (third x) `(:reg ,lhs-reg)))
        (setq zreg (third (second x)) x (fourth x)))
      (let* ((w-val (and (consp x) (eq (car x) 'wrap) (integerp (second x)) (second x)))
             (inner (if w-val (third x) x)))
        (when (and (consp inner)
                   (member (car inner) '(core::wmem-read core::mem-read) :test #'eq)
                   (integerp (second inner))
                   (member (second inner) '(8 16 32 64))
                   (or (null w-val) (<= (second inner) w-val reg-bits)))
          (values (second inner) (third inner) zreg)))))

  (defun rec-stack-access-of (insn state)
    "derive generalized :stack subspace access facts for INSN on STATE from DEFINSN canonical semantics:
     (:width W :store S :pair P :mode M :base F :rt F :rt2 F :zero-reg Z :disp FORM), or NIL.
     Handles single (8/16/32/64-bit) and pair (32/64-bit) unsigned loads and stores with
     :offset (0), :pre (1), or :post (2) static displacement addressing."
    (let* ((core::*isa-context* (insn-isa insn))
           (canon (isel::insn-canon insn)))
      (unless (rec-stack-names-p '(core::wmem-read core::wmem-write core::mem-read core::mem-write) canon)
        (return-from rec-stack-access-of nil))
      ;; Exclude ordered/atomic/exclusive/unprivileged/exception-raising instructions:
      ;; check declared :order and active :atomic properties (non-relaxed or >64-bit e.g. :lse2)
      (let* ((props (insn-props insn))
             (ord (getf props :order))
             (atom (getf props :atomic))
             (atom-when (and atom (getf atom :when)))
             (atom-active (and atom (or (null atom-when)
                                        (core::model-has-all (core::isa-model (insn-isa insn)) (list atom-when))))))
        (when (or ord
                  (and atom-active
                       (or (not (eq (getf atom :order) :relaxed))
                           (> (or (getf atom :width) 0) 64)))
                  (rec-stack-names-p '(core::wmem-cas core::wmem-cas128 core::mem-cas core::cas-mem core::cas-mem128
                                       core::raise) canon))
          (return-from rec-stack-access-of nil)))
      (let* ((ea-bits (core::mem-addr-width (find-mem state) nil))
             (reg-bits (or (core::static-file-width state :gpr) 64))
             (fields (insn-fields insn))
             (acts (let ((isel::*pure-fns* (isel::guest-readers state)))
                     (isel::guest-writes insn nil))))
        (when (or (null acts) (rassoc :unknown acts))
          (return-from rec-stack-access-of nil))
        ;; Every write must be either (:REG ...) or (:EFFECT WMEM-WRITE/MEM-WRITE)
        (unless (every (lambda (w)
                         (and (consp (car w))
                              (or (eq (caar w) :reg)
                                  (and (eq (caar w) :effect)
                                       (member (cadar w) '(core::wmem-write core::mem-write) :test #'eq)))))
                       acts)
          (return-from rec-stack-access-of nil))
        (let ((stores (remove-if-not (lambda (w) (eq (caar w) :effect)) acts))
              (regs (remove-if-not (lambda (w) (eq (caar w) :reg)) acts)))
          (cond
            ;; ---- Store (single or pair) ----
            (stores
             (when (or (> (length stores) 2) (> (length regs) 1))
               (return-from rec-stack-access-of nil))
             (let* ((s-list (mapcar #'cdr stores))
                    (w0 (second (first s-list))))
               (unless (and (integerp w0) (member w0 '(8 16 32 64))
                            (every (lambda (s) (eql (second s) w0)) s-list))
                 (return-from rec-stack-access-of nil))
               (let ((pair-p (= (length s-list) 2))
                     (bytes (ash w0 -3))
                     (s1 (first s-list))
                     (s2 (second s-list)))
                 (when (and pair-p (not (member w0 '(32 64))))
                   (return-from rec-stack-access-of nil))
                 ;; Order pair stores so s1 is at addr and s2 is at addr + bytes
                 (when pair-p
                   (let ((a1 (rec-stack-bare (third s1) ea-bits))
                         (a2 (rec-stack-bare (third s2) ea-bits)))
                     (cond
                       ((rec-stack-addr-plus-p a2 a1 bytes ea-bits) nil)
                       ((rec-stack-addr-plus-p a1 a2 bytes ea-bits)
                        (rotatef s1 s2))
                       (t (return-from rec-stack-access-of nil)))))
                 (multiple-value-bind (base disp) (rec-stack-parse-addr (third s1) ea-bits fields)
                   (unless base (return-from rec-stack-access-of nil))
                   (multiple-value-bind (rt z1) (rec-stack-extract-zero-val (fourth s1) w0)
                     (unless rt (return-from rec-stack-access-of nil))
                     (let ((rt2 nil) (z2 z1))
                       (when pair-p
                         (multiple-value-bind (r2 zv2) (rec-stack-extract-zero-val (fourth s2) w0)
                           (unless (and r2 (= zv2 z1)) (return-from rec-stack-access-of nil))
                           (setq rt2 r2 z2 zv2)))
                       (let ((mode 0) (final-disp disp))
                         (when regs
                           (let ((upd (first regs)))
                             (unless (eq (cadar upd) base) (return-from rec-stack-access-of nil))
                             (multiple-value-bind (ub ud) (rec-stack-parse-addr (cdr upd) ea-bits fields)
                               (unless (eq ub base) (return-from rec-stack-access-of nil))
                               (cond
                                 ((and (eql disp 0) (not (eql ud 0)))
                                  (setq mode 2 final-disp ud))
                                 ((equal ud disp)
                                  (setq mode 1))
                                 (t (return-from rec-stack-access-of nil))))))
                         (list :width w0 :store t :pair pair-p :mode mode
                               :base base :rt rt :rt2 rt2 :zero-reg z2 :disp final-disp))))))))
            ;; ---- Load (single or pair) ----
            (t
             (let ((loads nil) (upd nil))
               (dolist (r regs)
                 (multiple-value-bind (w a z) (rec-stack-extract-load (cadar r) (cdr r) reg-bits)
                   (if w
                       (push (list (cadar r) w a z) loads)
                       (if upd
                           (return-from rec-stack-access-of nil)
                           (setq upd r)))))
               (when (or (null loads) (> (length loads) 2))
                 (return-from rec-stack-access-of nil))
               (let* ((w0 (second (first loads)))
                      (pair-p (= (length loads) 2))
                      (bytes (ash w0 -3))
                      (l1 (first loads))
                      (l2 (second loads)))
                 (unless (every (lambda (l) (and (eql (second l) w0) (eql (fourth l) (fourth l1)))) loads)
                   (return-from rec-stack-access-of nil))
                 (when (and pair-p (not (member w0 '(32 64))))
                   (return-from rec-stack-access-of nil))
                 (when pair-p
                   (let ((a1 (rec-stack-bare (third l1) ea-bits))
                         (a2 (rec-stack-bare (third l2) ea-bits)))
                     (cond
                       ((rec-stack-addr-plus-p a2 a1 bytes ea-bits) nil)
                       ((rec-stack-addr-plus-p a1 a2 bytes ea-bits)
                        (rotatef l1 l2))
                       (t (return-from rec-stack-access-of nil)))))
                 (multiple-value-bind (base disp) (rec-stack-parse-addr (third l1) ea-bits fields)
                   (unless base (return-from rec-stack-access-of nil))
                   (let ((mode 0) (final-disp disp))
                     (when upd
                       (unless (eq (cadar upd) base) (return-from rec-stack-access-of nil))
                       (multiple-value-bind (ub ud) (rec-stack-parse-addr (cdr upd) ea-bits fields)
                         (unless (eq ub base) (return-from rec-stack-access-of nil))
                         (cond
                           ((and (eql disp 0) (not (eql ud 0)))
                            (setq mode 2 final-disp ud))
                           ((equal ud disp)
                            (setq mode 1))
                           (t (return-from rec-stack-access-of nil)))))
                     (list :width w0 :store nil :pair pair-p :mode mode
                           :base base :rt (first l1) :rt2 (and pair-p (first l2))
                           :zero-reg (fourth l1) :disp final-disp))))))))))))

;;; ---- generalized host-neutral :stack subspace emitter macro --------------------------------

(defmacro define-rec-stack-subspace (name isa &key decode abi prefix)
  "define generalized :stack subspace runtime sync (<PREFIX>-STACK-SYNC / <PREFIX>-STACK-CLEAR)
   and host-neutral emitter NAME for ISA, driven by DEFABI (:sp), DEFMEM (:stack-subspace),
   and DEFINSN canonical semantics (REC-STACK-ACCESS-OF)."
  (let* ((state (isa-state (find-isa isa)))
         (m (core::find-mem state nil))
         (slots (getf m :stack-subspace))
         (abi-name (or abi (abi-of-build)))
         (sp-name (and abi-name (abi abi-name :sp)))
         (sp-reg (and sp-name (abi-reg-number abi-name sp-name)))
         (sym-pfx (if prefix (symbol-name prefix) (format nil "REC-~A" (symbol-name isa))))
         (sync-fn (intern (format nil "~A-STACK-SYNC" sym-pfx) :rec))
         (clear-fn (intern (format nil "~A-STACK-CLEAR" sym-pfx) :rec)))
    (unless (and slots (= (length slots) 2) sp-reg)
      (error "define-rec-stack-subspace: ~S requires DEFMEM :stack-subspace and DEFABI :sp (got ~S, ~S)"
             isa slots sp-reg))
    (let* ((neg-lo-slot (first slots))
           (neg-sz-slot (second slots))
           (pfx (concatenate 'string (symbol-name state) "-"))
           (neg-lo-acc (intern (concatenate 'string pfx (symbol-name neg-lo-slot)) (symbol-package state)))
           (neg-sz-acc (intern (concatenate 'string pfx (symbol-name neg-sz-slot)) (symbol-package state)))
           (cases nil))
      (dolist (n (isa-insn-list isa))
        (let ((a (rec-stack-access-of n state)))
          (when a
            (flet ((field (f)
                     (let ((d (assoc f (insn-fields n))))
                       `(ldb (byte ,(third d) ,(second d)) insn))))
              (let* ((disp-expr (sublis (mapcar (lambda (d) (cons (first d) (field (first d)))) (insn-fields n))
                                        (getf a :disp)))
                     (facts `(setq width ,(getf a :width)
                                   store ,(if (getf a :store) 1 0)
                                   pair ,(if (getf a :pair) 1 0)
                                   mode ,(getf a :mode)
                                   base ,(field (getf a :base))
                                   rt ,(field (getf a :rt))
                                   rt2 ,(if (getf a :rt2) (field (getf a :rt2)) 255)
                                   zreg ,(getf a :zero-reg)
                                   disp ,(if (eql (getf a :disp) 0) 0 `(wrap 32 ,disp-expr)))))
                (let ((c (find facts cases :key #'second :test #'equal)))
                  (if c
                      (push (insn-index n) (first c))
                      (push (list (list (insn-index n)) facts) cases))))))))
      (unless cases
        (error "define-rec-stack-subspace: no stack-candidate instructions derived for ~S" isa))
      `(progn
         (defun ,sync-fn (cpu lo size)
           "sync per-thread :stack subspace [LO, LO + SIZE) into TLS and CPU state slots"
           (declare (type ,state cpu) (type u64 lo size))
           (if (rec-stack-register lo size)
               (setf (,neg-lo-acc cpu) (wrap 64 (- lo))
                     (,neg-sz-acc cpu) (wrap 64 (- size)))
               (setf (,neg-lo-acc cpu) 0
                     (,neg-sz-acc cpu) 0))
           nil)

         (defun ,clear-fn (cpu)
           "invalidate the current thread's :stack subspace in TLS and CPU state slots"
           (declare (type ,state cpu))
           (rec-stack-invalidate)
           (setf (,neg-lo-acc cpu) 0
                 (,neg-sz-acc cpu) 0)
           nil)

         (defun ,name (at i insn step-addr emit)
           "generalized :stack subspace emitter for SP-based single/pair loads and stores;
            returns T when handled, NIL to fall through to generic REC-NATIVE."
           (declare (type u64 at step-addr) (type u32 i insn) (ignorable at i step-addr))
           (when (= *rec-stack-enabled* 0)
             (return-from ,name nil))
           ,(if (rec-i386-p)
                'nil
                `(let ((width 0) (store 0) (pair 0) (mode 0)
                       (base 255) (rt 255) (rt2 255) (zreg 255) (disp 0))
                   (declare (type u8 width store pair mode base rt rt2 zreg) (type u32 disp))
                   (case (,decode insn)
                     ,@(nreverse cases)
                     (t nil))
                   (when (or (= width 0) (/= base ,sp-reg))
                     (return-from ,name nil))
                   (when (and (/= mode 0) (= store 0) (/= ,sp-reg zreg)
                              (or (= rt ,sp-reg) (and (= pair 1) (= rt2 ,sp-reg))))
                     (return-from ,name nil))
                   (if (not emit)
                       (progn
                         ;; Pass 1: count register uses (*rec-uses* + read/write first-use), temps, and features
                         (rec-gpr-count ,sp-reg)
                         (rec-gpr-read ,sp-reg)
                         (when (/= mode 0)
                           (rec-gpr-count ,sp-reg)
                           (rec-gpr-write ,sp-reg))
                         (unless (= rt zreg)
                           (rec-gpr-count rt)
                           (if (= store 1) (rec-gpr-read rt) (rec-gpr-write rt)))
                         (when (and (= pair 1) (/= rt2 zreg))
                           (rec-gpr-count rt2)
                           (if (= store 1) (rec-gpr-read rt2) (rec-gpr-write rt2)))
                         (rec-need-temps 4)
                         (rec-note-feat (if (= store 1) +rec-feat-store+ +rec-feat-load+))
                         t)
                       (let* ((bytes (ash width -3))
                              (access-bytes (if (= pair 1) (ash bytes 1) bytes))
                              (pre-dirty *rec-dirty*)
                              (pre-vdirty *rec-vdirty*)
                              (pre-fp *rec-fp-cur-word*)
                              (oob 0)
                              (done 0))
                         (declare (type u8 bytes access-bytes)
                                  (type u64 pre-dirty)
                                  (type u32 pre-vdirty pre-fp oob done))
                         (setq *rec-reserved* 0)
                         (let ((va (rec-temp))
                               (off (rec-temp))
                               (tmp (rec-temp))
                               (c (rec-temp)))
                           (declare (type u8 va off tmp c))
                           ;; va = sp (+ disp for :offset and :pre)
                           (let ((sp-h (aref *rec-alias* ,sp-reg)))
                             (declare (type u8 sp-h))
                             (if (/= sp-h +no-reg+)
                                 (rec-mov va sp-h)
                                 (rec-load-gpr va ,sp-reg)))
                           (when (and (/= mode 2) (/= disp 0))
                             (rec-emit-stack-add va disp))
                           ;; ucas-proved bounds check: ((off | (off + (2^32 + k - 1) + neg_sz)) >> 32) != 0 -> oob
                           (rec-ctx-access 8 1 off (slot-offset ,state ,neg-lo-slot))
                           (rec-emit-add64 off off va)
                           (rec-ctx-access 8 1 tmp (slot-offset ,state ,neg-sz-slot))
                           (rec-mov-imm c (+ #x100000000 (the u64 (- access-bytes 1))))
                           (rec-emit-add64 tmp tmp c)
                           (rec-emit-add64 tmp tmp off)
                           (rec-emit-or64 tmp tmp off)
                           (rec-emit-shr64-imm tmp tmp 32)
                           (setq oob (rec-emit-u64-nz tmp))
                           (rec-temp-free c +no-reg+)
                           (rec-temp-free tmp +no-reg+)
                           (rec-temp-free off +no-reg+)
                           ;; Fast path: direct host access at [membase + va] (guaranteed in-bounds, no mask)
                           (let ((ptr (rec-temp)))
                             (declare (type u8 ptr))
                             (rec-emit-add64 ptr (rec-reg :membase) va)
                             (if (= store 1)
                                 (let ((v1 (rec-temp)))
                                   (declare (type u8 v1))
                                   (if (= rt zreg)
                                       (rec-mov-imm v1 0)
                                       (let ((h1 (aref *rec-alias* rt)))
                                         (declare (type u8 h1))
                                         (if (/= h1 +no-reg+) (rec-mov v1 h1) (rec-load-gpr v1 rt))))
                                   (rec-emit-stack-access ptr 0 width v1 0)
                                   (when (= pair 1)
                                     (if (= rt2 zreg)
                                         (rec-mov-imm v1 0)
                                         (let ((h2 (aref *rec-alias* rt2)))
                                           (declare (type u8 h2))
                                           (if (/= h2 +no-reg+) (rec-mov v1 h2) (rec-load-gpr v1 rt2))))
                                     (rec-emit-stack-access ptr 0 width v1 bytes))
                                   (rec-temp-free v1 +no-reg+))
                                 (let ((v1 (rec-temp))
                                       (v2 (if (= pair 1) (rec-temp) +no-reg+)))
                                   (declare (type u8 v1 v2))
                                   (rec-emit-stack-access ptr 1 width v1 0)
                                   (when (= pair 1)
                                     (rec-emit-stack-access ptr 1 width v2 bytes))
                                   (unless (= rt zreg) (rec-gpr-out rt v1))
                                   (when (and (= pair 1) (/= rt2 zreg)) (rec-gpr-out rt2 v2))
                                   (when (= pair 1) (rec-temp-free v2 +no-reg+))
                                   (rec-temp-free v1 +no-reg+)))
                             (rec-temp-free ptr +no-reg+))
                           ;; Writeback (:pre -> va, :post -> va + disp)
                           (cond
                             ((= mode 1) (rec-gpr-out ,sp-reg va))
                             ((= mode 2)
                              (unless (= disp 0) (rec-emit-stack-add va disp))
                              (rec-gpr-out ,sp-reg va)))
                           (rec-temp-free va +no-reg+))
                         (setq *rec-reserved* 0
                               *rec-stack-emitted* (wrap 64 (+ *rec-stack-emitted* 1)))
                         ;; Slow path: OOB / straddling / unregistered stack -> exact interpreter fallback
                         ;; Restore host FP word to chain mode on both paths so post-merge FP ops reload
                         ;; non-chain modes (e.g. FTZ/DN) accurately (matching src/rec/gen.lisp).
                         (rec-fp-restore-chain)
                         (let ((post-dirty *rec-dirty*))
                           (declare (type u64 post-dirty))
                           (setq done (rec-emit-skip))
                           (rec-patch-rel32 oob)
                           (setq *rec-dirty* pre-dirty
                                 *rec-vdirty* pre-vdirty
                                 *rec-fp-cur-word* pre-fp)
                           (rec-emit-fallback at i insn step-addr)
                           (rec-fp-restore-chain)
                           (setq *rec-dirty* (logior pre-dirty post-dirty)
                                 *rec-vdirty* pre-vdirty
                                 *rec-fp-cur-word* *rec-fp-chain-word*))
                         (rec-patch-rel32 done)
                         t)))))))))
