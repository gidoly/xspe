;;;; sm89.lisp - the SM89 (Ada Lovelace) host layer: SASS tiles, costs, and operand view.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds SM89 host tiles directly from DEFSM89 instruction semantics in
;;;; src/isa/sm89/ via symexec, priced by ISA.SM89:SM89-INSN-COST-UNITS on
;;;; the DocumentSASS SM89-SASS cost model. Defines the :sm89 scalar host
;;;; table (32-bit GPR :u32 and 1-bit predicate :bool) and SM89-INSN-HOST
;;;; for general DEFINSN covering.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*sm89-neutral-fields* *sm89-scalar-tile-specs*
            sm89-operand-value sm89-tile-cost sm89-scalar-tile-cost
            sm89-scalar-leaf-p sm89-derive-body sm89-scalar-tiles
            sm89-insn-tiles sm89-insn-host)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *sm89-neutral-fields*
    '((isa.sm89::p . 7)
      (isa.sm89::q . 7)
      (isa.sm89::pred-d . 7)
      (isa.sm89::pred-dn . 7)
      (isa.sm89::pred-s . 7)
      (isa.sm89::pred-s-not . 0)
      (isa.sm89::pred-s-all . 15)
      (isa.sm89::pred-x . 7)
      (isa.sm89::pred-x-not . 1)
      (isa.sm89::lanes . 15)
      (isa.sm89::mode . 0)
      (isa.sm89::cbuf-cx . 0)
      (isa.sm89::carry-0 . 7)
      (isa.sm89::carry-0-not . 0)
      (isa.sm89::carry-1 . 7)
      (isa.sm89::carry-1-not . 0)
      (isa.sm89::x . 0)
      (isa.sm89::a-neg . 0)
      (isa.sm89::b-neg . 0)
      (isa.sm89::c-neg . 0)
      (isa.sm89::neg . 0)
      (isa.sm89::pand . 0)
      (isa.sm89::bop . 0)
      (isa.sm89::ex . 0)
      (isa.sm89::pred-lo . 7)
      (isa.sm89::pred-lo-not . 0)
      (isa.sm89::pred-c . 7)
      (isa.sm89::pred-c-not . 0)
      (isa.sm89::pred-a-not . 0)
      (isa.sm89::pred-b-not . 0)
      (isa.sm89::c-uniform . 0)
      (isa.sm89::sr . 255)
      (isa.sm89::wide . 0))
    "Neutral SM89 field defaults that disable side predicate writes, carry-ins, negations, and raises.")

  (defun sm89-operand-value (kind expr)
    "Value view of an SM89 operand of KIND: 32-bit GPRs, 1-bit predicates, or field bits."
    (case kind
      ((:u32 :i32 :i64) `(wrap 32 ,expr))
      (:bool `(wrap 1 ,expr))
      (t (if (and (consp kind) (eq (car kind) :field))
             `(wrap ,(second kind) ,expr)
             expr))))

  (defun sm89-tile-cost (op &optional kind)
    "Instruction cost in DocumentSASS SM89-SASS cost units for OP (symbol or (symbol . fields))."
    (declare (ignore kind))
    (let* ((name (if (consp op) (car op) op))
           (u (isa.sm89:sm89-insn-cost-units name 'isa.sm89::sm89-sass)))
      (or u 1000000)))

  (defun sm89-scalar-tile-cost (op kind)
    "Cost callback for the :sm89 host table."
    (sm89-tile-cost op kind))

  (defun sm89-scalar-leaf-p (expr kind leaves)
    "True when EXPR is a valid SM89 scalar leaf of KIND (:u32 GPR/32-bit imm or :bool predicate)."
    (or (and (eq kind :u32)
             (or (member expr leaves)
                 (and (integerp expr) (<= (- #x80000000) expr) (< expr #x100000000))))
        (and (eq kind :bool)
             (or (member expr leaves) (eql expr 0) (eql expr 1)))))

  (defun sm89-find-insn (name)
    (let ((isa (core:find-isa 'isa.sm89::sm89)))
      (or (find name (core::isa-insns isa) :key #'core::insn-name)
          (error "sm89-find-insn: unknown SM89 instruction ~S" name))))

  (defun sm89-dedup-alist (pairs)
    (let ((out nil))
      (dolist (p pairs (nreverse out))
        (unless (assoc (car p) out) (push p out)))))

  (defun sm89-simplify-pred-expr (expr)
    "Fold trivial 1-bit predicate minterms from PLOP3/LUT3 expansion when inputs are boolean."
    (simp (canon expr)))

  (defun sm89-derive-body (insn-name assume params-map &key pred)
    "Derive the clean tile body expression directly from INSNS's DEFSM89 semantics."
    (let* ((insn (sm89-find-insn insn-name))
           (fields (mapcar #'car (core::insn-fields insn)))
           (extra (append assume
                          (and pred '((isa.sm89::pred-d . 1)))
                          (and (not pred) (member 'isa.sm89::rd fields) '((isa.sm89::rd . 0)))
                          (when (eq insn-name 'isa.sm89::sel-rr)
                            '((isa.sm89::pred-s . 1)))
                          (when (eq insn-name 'isa.sm89::plop3)
                            '((isa.sm89::pred-a . 1) (isa.sm89::pred-b . 2)))))
           (defaults (remove-if-not (lambda (p) (member (car p) fields)) *sm89-neutral-fields*))
           (asm (sm89-dedup-alist (append extra defaults)))
           (ws (guest-writes insn asm))
           (target (if pred
                       (find-if (lambda (w)
                                  (equal (car w) '(:place (:flag isa.sm89::pr isa.sm89::p isa.sm89::pred-d))))
                                ws)
                       (find-if (lambda (w)
                                  (equal (car w) '(:reg isa.sm89::rd)))
                                ws))))
      (unless target
        (error "sm89-derive-body: no target write found for ~S under ~S (got ~S)" insn-name asm ws))
      (let* ((s1 (sublis asm (cdr target) :test #'equal))
             (s2 (subst 0 '(:reg 255) s1 :test #'equal))
             (s3 (sublis params-map s2 :test #'equal)))
        (sm89-simplify-pred-expr s3))))

  (defparameter *sm89-reg-map-ab*
    '(((:reg isa.sm89::ra) . a) ((:reg isa.sm89::rb) . b)))
  (defparameter *sm89-reg-map-abc*
    '(((:reg isa.sm89::ra) . a) ((:reg isa.sm89::rb) . b) ((:reg isa.sm89::rc) . c)))
  (defparameter *sm89-reg-map-b*
    '(((:reg isa.sm89::rb) . b)))
  (defparameter *sm89-reg-map-a*
    '(((:reg isa.sm89::ra) . a)))
  (defparameter *sm89-reg-map-cb*
    '(((:reg isa.sm89::rc) . a) ((:reg isa.sm89::rb) . b)))

  (defparameter *sm89-scalar-tile-specs*
    (list
     ;; Constants and register moves
     (list :op 'isa.sm89::cs2r :insn 'isa.sm89::cs2r :assume nil
           :rkind :u32 :params nil :okinds nil :map nil)
     (list :op 'isa.sm89::mov-rr :insn 'isa.sm89::mov-rr :assume nil
           :rkind :u32 :params '(b) :okinds '(:u32) :map *sm89-reg-map-b*)

     ;; IADD3: 2-arg add, 2-arg sub, unary neg, 3-arg add
     (list :op '(isa.sm89::iadd3-rr (:rc . 255)) :insn 'isa.sm89::iadd3-rr
           :assume '((isa.sm89::rc . 255))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::iadd3-rr (:rc . 255) (:b-neg . 1)) :insn 'isa.sm89::iadd3-rr
           :assume '((isa.sm89::rc . 255) (isa.sm89::b-neg . 1))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*
           :alternatives '((wrap 32 (- a b))))
     (list :op '(isa.sm89::iadd3-rr (:ra . 255) (:rc . 255) (:b-neg . 1)) :insn 'isa.sm89::iadd3-rr
           :assume '((isa.sm89::ra . 255) (isa.sm89::rc . 255) (isa.sm89::b-neg . 1))
           :rkind :u32 :params '(b) :okinds '(:u32) :map *sm89-reg-map-b*
           :alternatives '((wrap 32 (- b)) (wrap 32 (- (sext 32 b)))))
     (list :op 'isa.sm89::iadd3-rr :insn 'isa.sm89::iadd3-rr :assume nil
           :rkind :u32 :params '(a b c) :okinds '(:u32 :u32 :u32) :map *sm89-reg-map-abc*)

     ;; IMAD / IMAD.HI: mul.lo, mad.lo, mul.hi.u, mul.hi.s
     (list :op '(isa.sm89::imad-rr (:rc . 255)) :insn 'isa.sm89::imad-rr
           :assume '((isa.sm89::rc . 255))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op 'isa.sm89::imad-rr :insn 'isa.sm89::imad-rr :assume nil
           :rkind :u32 :params '(a b c) :okinds '(:u32 :u32 :u32) :map *sm89-reg-map-abc*)
     (list :op '(isa.sm89::imad-hi-rr (:rc . 255) (:signed . 0)) :insn 'isa.sm89::imad-hi-rr
           :assume '((isa.sm89::rc . 255) (isa.sm89::signed . 0))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::imad-hi-rr (:rc . 255) (:signed . 1)) :insn 'isa.sm89::imad-hi-rr
           :assume '((isa.sm89::rc . 255) (isa.sm89::signed . 1))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*
           :alternatives '((bit-field (* (sext 32 a) (sext 32 b)) 32 32)))

     ;; IABS / IMNMX
     (list :op 'isa.sm89::iabs-rr :insn 'isa.sm89::iabs-rr :assume nil
           :rkind :u32 :params '(b) :okinds '(:u32) :map *sm89-reg-map-b*
           :alternatives '((wrap 32 (abs (sext 32 b)))))
     (list :op '(isa.sm89::imnmx-rr (:signed . 0) (:pred-s-not . 0)) :insn 'isa.sm89::imnmx-rr
           :assume '((isa.sm89::signed . 0) (isa.sm89::pred-s-not . 0))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*
           :alternatives '((if (< b a) b a)))
     (list :op '(isa.sm89::imnmx-rr (:signed . 0) (:pred-s-not . 1)) :insn 'isa.sm89::imnmx-rr
           :assume '((isa.sm89::signed . 0) (isa.sm89::pred-s-not . 1))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*
           :alternatives '((if (< a b) b a)))
     (list :op '(isa.sm89::imnmx-rr (:signed . 1) (:pred-s-not . 0)) :insn 'isa.sm89::imnmx-rr
           :assume '((isa.sm89::signed . 1) (isa.sm89::pred-s-not . 0))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*
           :alternatives '((if (< (sext 32 b) (sext 32 a)) b a)))
     (list :op '(isa.sm89::imnmx-rr (:signed . 1) (:pred-s-not . 1)) :insn 'isa.sm89::imnmx-rr
           :assume '((isa.sm89::signed . 1) (isa.sm89::pred-s-not . 1))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*
           :alternatives '((if (< (sext 32 a) (sext 32 b)) b a)))

     ;; LOP3: and, or, xor, not
     (list :op '(isa.sm89::lop3-rr (:lut . #xC0) (:rc . 255)) :insn 'isa.sm89::lop3-rr
           :assume '((isa.sm89::lut . #xC0) (isa.sm89::rc . 255))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::lop3-rr (:lut . #xFC) (:rc . 255)) :insn 'isa.sm89::lop3-rr
           :assume '((isa.sm89::lut . #xFC) (isa.sm89::rc . 255))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::lop3-rr (:lut . #x3C) (:rc . 255)) :insn 'isa.sm89::lop3-rr
           :assume '((isa.sm89::lut . #x3C) (isa.sm89::rc . 255))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::lop3-rr (:lut . #x0F) (:rb . 255) (:rc . 255)) :insn 'isa.sm89::lop3-rr
           :assume '((isa.sm89::lut . #x0F) (isa.sm89::rb . 255) (isa.sm89::rc . 255))
           :rkind :u32 :params '(a) :okinds '(:u32) :map *sm89-reg-map-a*)

     ;; SHF: 32-bit clamping shl, shr.u, shr.s
     (list :op '(isa.sm89::shf-rr (:dtype . 2) (:right . 0) (:hi . 0) (:w . 0) (:rc . 255))
           :insn 'isa.sm89::shf-rr
           :assume '((isa.sm89::dtype . 2) (isa.sm89::right . 0) (isa.sm89::hi . 0)
                     (isa.sm89::w . 0) (isa.sm89::rc . 255))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*
           :alternatives '((if (>= b 32) 0 (wrap 32 (ash a b)))))
     (list :op '(isa.sm89::shf-rr (:dtype . 3) (:right . 1) (:hi . 1) (:w . 0) (:ra . 255))
           :insn 'isa.sm89::shf-rr
           :assume '((isa.sm89::dtype . 3) (isa.sm89::right . 1) (isa.sm89::hi . 1)
                     (isa.sm89::w . 0) (isa.sm89::ra . 255))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-cb*
           :alternatives '((if (>= b 32) 0 (ash a (- b)))))
     (list :op '(isa.sm89::shf-rr (:dtype . 0) (:right . 1) (:hi . 1) (:w . 0) (:ra . 255))
           :insn 'isa.sm89::shf-rr
           :assume '((isa.sm89::dtype . 0) (isa.sm89::right . 1) (isa.sm89::hi . 1)
                     (isa.sm89::w . 0) (isa.sm89::ra . 255))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-cb*
           :alternatives '((if (>= b 32) (if (logbitp 31 a) (ones 32) 0) (wrap 32 (ash (sext 32 a) (- b))))))

     ;; Bit ops: BREV, POPC, FLO (bfind.u, bfind.s, leading zeros), SGXT (bfe low bits)
     (list :op 'isa.sm89::brev-rr :insn 'isa.sm89::brev-rr :assume nil
           :rkind :u32 :params '(b) :okinds '(:u32) :map *sm89-reg-map-b*
           :alternatives '((bitrev 32 b)))
     (list :op '(isa.sm89::popc-rr (:inv . 0)) :insn 'isa.sm89::popc-rr
           :assume '((isa.sm89::inv . 0))
           :rkind :u32 :params '(b) :okinds '(:u32) :map *sm89-reg-map-b*)
     (list :op '(isa.sm89::flo-rr (:sh . 0) (:signed . 0) (:inv . 0)) :insn 'isa.sm89::flo-rr
           :assume '((isa.sm89::sh . 0) (isa.sm89::signed . 0) (isa.sm89::inv . 0))
           :rkind :u32 :params '(b) :okinds '(:u32) :map *sm89-reg-map-b*
           :alternatives '((if (= b 0) (ones 32) (- 31 (clz 32 b)))))
     (list :op '(isa.sm89::flo-rr (:sh . 0) (:signed . 1) (:inv . 0)) :insn 'isa.sm89::flo-rr
           :assume '((isa.sm89::sh . 0) (isa.sm89::signed . 1) (isa.sm89::inv . 0))
           :rkind :u32 :params '(b) :okinds '(:u32) :map *sm89-reg-map-b*
           :alternatives '((if (= (if (logbitp 31 b) (wrap 32 (lognot b)) b) 0)
                               (ones 32)
                               (- 31 (clz 32 (if (logbitp 31 b) (wrap 32 (lognot b)) b))))))
     (list :op '(isa.sm89::flo-rr (:sh . 1) (:signed . 0) (:inv . 0)) :insn 'isa.sm89::flo-rr
           :assume '((isa.sm89::sh . 1) (isa.sm89::signed . 0) (isa.sm89::inv . 0))
           :rkind :u32 :params '(b) :okinds '(:u32) :map *sm89-reg-map-b*)
     (list :op '(isa.sm89::sgxt-rr (:signed . 0)) :insn 'isa.sm89::sgxt-rr
           :assume '((isa.sm89::signed . 0))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::sgxt-rr (:signed . 1)) :insn 'isa.sm89::sgxt-rr
           :assume '((isa.sm89::signed . 1))
           :rkind :u32 :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)

     ;; SEL: predicate-controlled select
     (list :op 'isa.sm89::sel-rr :insn 'isa.sm89::sel-rr :assume nil
           :rkind :u32 :params '(a b ps) :okinds '(:u32 :u32 :bool)
           :map '(((:reg isa.sm89::ra) . a)
                  ((:reg isa.sm89::rb) . b)
                  ((:flag isa.sm89::pr isa.sm89::p 1) . ps)))

     ;; ISETP: 12 integer comparisons -> :bool predicate
     (list :op '(isa.sm89::isetp-rr (:cmp . 1) (:signed . 0)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 1) (isa.sm89::signed . 0)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 2) (:signed . 0)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 2) (isa.sm89::signed . 0)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 3) (:signed . 0)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 3) (isa.sm89::signed . 0)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 4) (:signed . 0)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 4) (isa.sm89::signed . 0)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 5) (:signed . 0)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 5) (isa.sm89::signed . 0)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 6) (:signed . 0)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 6) (isa.sm89::signed . 0)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 1) (:signed . 1)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 1) (isa.sm89::signed . 1)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 2) (:signed . 1)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 2) (isa.sm89::signed . 1)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 3) (:signed . 1)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 3) (isa.sm89::signed . 1)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 4) (:signed . 1)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 4) (isa.sm89::signed . 1)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 5) (:signed . 1)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 5) (isa.sm89::signed . 1)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)
     (list :op '(isa.sm89::isetp-rr (:cmp . 6) (:signed . 1)) :insn 'isa.sm89::isetp-rr
           :assume '((isa.sm89::cmp . 6) (isa.sm89::signed . 1)) :pred t
           :rkind :bool :params '(a b) :okinds '(:u32 :u32) :map *sm89-reg-map-ab*)

     ;; PLOP3: predicate logic (and, or, xor, not); 8-bit lut = (lut0-hi << 3) | lut0-lo
     (list :op '(isa.sm89::plop3 (:lut0-lo . 0) (:lut0-hi . #x18) (:lut1 . 0) (:pred-c . 7))
           :insn 'isa.sm89::plop3
           :assume '((isa.sm89::lut0-lo . 0) (isa.sm89::lut0-hi . #x18) (isa.sm89::lut1 . 0)
                     (isa.sm89::pred-c . 7))
           :pred t :rkind :bool :params '(pa pb) :okinds '(:bool :bool)
           :map '(((:flag isa.sm89::pr isa.sm89::p 1) . pa)
                  ((:flag isa.sm89::pr isa.sm89::p 2) . pb))
           :alternatives '((logand pa pb)))
     (list :op '(isa.sm89::plop3 (:lut0-lo . 4) (:lut0-hi . #x1F) (:lut1 . 0) (:pred-c . 7))
           :insn 'isa.sm89::plop3
           :assume '((isa.sm89::lut0-lo . 4) (isa.sm89::lut0-hi . #x1F) (isa.sm89::lut1 . 0)
                     (isa.sm89::pred-c . 7))
           :pred t :rkind :bool :params '(pa pb) :okinds '(:bool :bool)
           :map '(((:flag isa.sm89::pr isa.sm89::p 1) . pa)
                  ((:flag isa.sm89::pr isa.sm89::p 2) . pb))
           :alternatives '((logior pa pb)))
     (list :op '(isa.sm89::plop3 (:lut0-lo . 4) (:lut0-hi . 7) (:lut1 . 0) (:pred-c . 7))
           :insn 'isa.sm89::plop3
           :assume '((isa.sm89::lut0-lo . 4) (isa.sm89::lut0-hi . 7) (isa.sm89::lut1 . 0)
                     (isa.sm89::pred-c . 7))
           :pred t :rkind :bool :params '(pa pb) :okinds '(:bool :bool)
           :map '(((:flag isa.sm89::pr isa.sm89::p 1) . pa)
                  ((:flag isa.sm89::pr isa.sm89::p 2) . pb))
           :alternatives '((logxor pa pb)))
     (list :op '(isa.sm89::plop3 (:lut0-lo . 7) (:lut0-hi . 1) (:lut1 . 0) (:pred-b . 7) (:pred-c . 7))
           :insn 'isa.sm89::plop3
           :assume '((isa.sm89::lut0-lo . 7) (isa.sm89::lut0-hi . 1) (isa.sm89::lut1 . 0)
                     (isa.sm89::pred-b . 7) (isa.sm89::pred-c . 7))
           :pred t :rkind :bool :params '(pa) :okinds '(:bool)
           :map '(((:flag isa.sm89::pr isa.sm89::p 1) . pa))
           :alternatives '((logxor pa 1)))))

  (defvar *sm89-scalar-tiles* nil)

  (defun sm89-scalar-tiles ()
    "Build and cache the SM89 scalar (:u32 / :bool) tiles derived from DEFSM89."
    (or *sm89-scalar-tiles*
        (setq *sm89-scalar-tiles*
              (mapcar (lambda (spec)
                        (let ((body (sm89-derive-body (getf spec :insn) (getf spec :assume)
                                                      (getf spec :map) :pred (getf spec :pred))))
                          (append (list :op (getf spec :op)
                                        :rkind (getf spec :rkind)
                                        :params (getf spec :params)
                                        :okinds (getf spec :okinds)
                                        :body body
                                        :lanes 1)
                                  (and (getf spec :alternatives)
                                       (list :alternatives (getf spec :alternatives))))))
                      *sm89-scalar-tile-specs*))))

  (define-isel-host :sm89
    :tiles sm89-scalar-tiles
    :leaf-p sm89-scalar-leaf-p
    :cost sm89-scalar-tile-cost
    :operand sm89-operand-value)

  (defvar *sm89-insn-tiles* nil)

  (defun sm89-insn-tiles ()
    "Single-GPR DEFINSN tiles of SM89 for identity pair covering."
    (or *sm89-insn-tiles*
        (setq *sm89-insn-tiles* (insn-tiles 'isa.sm89::sm89))))

  (defun sm89-insn-host ()
    "SM89 DEFINSN host plist priced by DocumentSASS SM89-SASS cost model."
    (let ((base (insn-host 'isa.sm89::sm89)))
      (list :tiles #'sm89-insn-tiles
            :leaf-p (getf base :leaf-p)
            :cost #'sm89-tile-cost
            :operand #'sm89-operand-value))))
