;;;; a32cond.lisp - Unit tests for DEFPREDICATE / A32 cond & Thumb ITSTATE guarded-block lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun a32cond-contains-p (tree sym)
  (cond ((eq tree sym) t)
        ((atom tree) nil)
        (t (or (a32cond-contains-p (car tree) sym)
               (a32cond-contains-p (cdr tree) sym)))))

(defun a32cond-assert (what ok)
  (unless ok
    (error "a32cond assertion failed: ~A" what)))

;; 1. DEFPREDICATE metadata on isa.a32::arm and its three sub-ISAs
(let ((p-arm (find-predicate 'isa.a32::arm))
      (p-a32 (find-predicate 'isa.a32::a32))
      (p-t32 (find-predicate 'isa.a32::t32))
      (p-t16 (find-predicate 'isa.a32::t16)))
  (a32cond-assert "find-predicate arm" (and p-arm (equal p-arm p-a32) (equal p-arm p-t32) (equal p-arm p-t16)))
  (a32cond-assert "predicate :field cond" (core::same-name-p (getf p-arm :field) 'cond))
  (a32cond-assert "predicate :width 4" (eql (getf p-arm :width) 4))
  (a32cond-assert "predicate :uncond 14" (eql (getf p-arm :uncond) 14))
  (a32cond-assert "predicate :test condition-holds" (eq (getf p-arm :test) 'isa.a32::condition-holds))
  (a32cond-assert "predicate :pass-field 0" (eql (getf p-arm :pass-field) 0))
  (a32cond-assert "predicate :pass-slots ((cpsr z 1))"
                  (equal (getf p-arm :pass-slots) '((isa.a32::cpsr isa.a32::z 1))))
  (let ((carried (getf p-arm :carried)))
    (a32cond-assert "carried :name itstate" (core::same-name-p (getf carried :name) 'isa.a32::itstate))
    (a32cond-assert "carried :width 8" (eql (getf carried :width) 8))
    (a32cond-assert "carried :active-mask 15" (eql (getf carried :active-mask) 15))
    (a32cond-assert "carried :cond-shift 4" (eql (getf carried :cond-shift) 4))
    (a32cond-assert "carried :advance it-advance" (eq (getf carried :advance) 'isa.a32::it-advance))
    (a32cond-assert "carried :cases (0 #xE8 #xE4)"
                    (equal (mapcar #'first (getf carried :cases)) '(0 #xE8 #xE4)))))

;; 2. guest-insn-bytes per sub-ISA
(a32cond-assert "guest-insn-bytes a32 = 4" (eql (guest-insn-bytes 'isa.a32::a32) 4))
(a32cond-assert "guest-insn-bytes t32 = 4" (eql (guest-insn-bytes 'isa.a32::t32) 4))
(a32cond-assert "guest-insn-bytes t16 = 2" (eql (guest-insn-bytes 'isa.a32::t16) 2))

;; 3. guest-predicate-canon on non-:own-cond vs :own-cond A32/Thumb forms
(let* ((add-a1 (find-insn 'isa.a32::a32 'isa.a32::add-i-a1))
       (b-a1   (find-insn 'isa.a32::a32 'isa.a32::b-a1))
       (b-t1   (find-insn 'isa.a32::t16 'isa.a32::b-t1))
       (b-t3   (find-insn 'isa.a32::t32 'isa.a32::b-t3))
       (add-t1 (find-insn 'isa.a32::t16 'isa.a32::add-i-t1))
       (it-t1  (find-insn 'isa.a32::t16 'isa.a32::it-t1))
       (pf-add-a1 (guest-predicate-field 'isa.a32::a32 add-a1))
       (pf-b-t1   (guest-predicate-field 'isa.a32::t16 b-t1))
       (pf-b-t3   (guest-predicate-field 'isa.a32::t32 b-t3))
       (c-add-a1 (guest-predicate-canon 'isa.a32::a32 add-a1))
       (c-b-a1   (guest-predicate-canon 'isa.a32::a32 b-a1))
       (c-b-t1   (guest-predicate-canon 'isa.a32::t16 b-t1 0))
       (c-b-t3   (guest-predicate-canon 'isa.a32::t32 b-t3 0))
       (c-add-t1-0  (guest-predicate-canon 'isa.a32::t16 add-t1 0))
       (c-add-t1-e8 (guest-predicate-canon 'isa.a32::t16 add-t1 #xE8)))
  (a32cond-assert "add-i-a1 has predicate field" (core::same-name-p pf-add-a1 'cond))
  (a32cond-assert "add-i-a1 is not :own-cond" (not (guest-predicate-own-p 'isa.a32::a32 add-a1)))
  (a32cond-assert "b-a1 is not :own-cond" (not (guest-predicate-own-p 'isa.a32::a32 b-a1)))
  (a32cond-assert "b-t1 is :own-cond" (guest-predicate-own-p 'isa.a32::t16 b-t1))
  (a32cond-assert "b-t3 is :own-cond" (guest-predicate-own-p 'isa.a32::t32 b-t3))
  (a32cond-assert "add-i-a1 canon removes cond" (not (a32cond-contains-p c-add-a1 pf-add-a1)))
  (a32cond-assert "b-a1 canon removes cond" (not (a32cond-contains-p c-b-a1 pf-add-a1)))
  ;; b-t1 only used cond inside (condition-holds cond) -> t
  (a32cond-assert "b-t1 canon folds condition-holds" (not (a32cond-contains-p c-b-t1 pf-b-t1)))
  ;; b-t3 also tests (= (ash cond -1) 7) -> preserves cond field!
  (a32cond-assert "b-t3 canon preserves cond field" (a32cond-contains-p c-b-t3 pf-b-t3))
  ;; add-i-t1 folds cpsr.it-hi / cpsr.it-lo reads
  (a32cond-assert "add-i-t1 is carried-active" (guest-predicate-carried-p 'isa.a32::t16 add-t1))
  (a32cond-assert "add-i-t1 canon folds it-hi/it-lo at 0"
                  (and (not (a32cond-contains-p c-add-t1-0 'isa.a32::it-hi))
                       (not (a32cond-contains-p c-add-t1-0 'isa.a32::it-lo))))
  (a32cond-assert "add-i-t1 canon differs 0 vs #xE8"
                  (not (equal c-add-t1-0 c-add-t1-e8)))
  ;; it-t1 writes static ITSTATE expression
  (a32cond-assert "it-t1 carried-written non-nil" (not (null (guest-predicate-carried-written 'isa.a32::t16 it-t1))))
  (a32cond-assert "add-i-t1 carried-written nil" (null (guest-predicate-carried-written 'isa.a32::t16 add-t1))))

;; 4. guest-predicate-carried-cases deduplication on a32 / t16 / t32
(let* ((add-a1 (find-insn 'isa.a32::a32 'isa.a32::add-i-a1))
       (cmp-t1 (find-insn 'isa.a32::t16 'isa.a32::cmp-i-t1))
       (add-t1 (find-insn 'isa.a32::t16 'isa.a32::add-i-t1))
       (b-t2   (find-insn 'isa.a32::t16 'isa.a32::b-t2))
       (b-t4   (find-insn 'isa.a32::t32 'isa.a32::b-t4))
       (cases-a1  (guest-predicate-carried-cases 'isa.a32::a32 add-a1))
       (cases-cmp (guest-predicate-carried-cases 'isa.a32::t16 cmp-t1))
       (cases-add (guest-predicate-carried-cases 'isa.a32::t16 add-t1))
       (cases-bt2 (guest-predicate-carried-cases 'isa.a32::t16 b-t2))
       (cases-bt4 (guest-predicate-carried-cases 'isa.a32::t32 b-t4)))
  (a32cond-assert "a32 carried-cases coalesced" (equal cases-a1 '((nil nil))))
  (a32cond-assert "t16 cmp-i-t1 carried-cases coalesced" (equal cases-cmp '((nil nil))))
  (a32cond-assert "t16 add-i-t1 carried-cases 0 and #xE8"
                  (equal cases-add '((0 ((= (logand itstate 15) 0)))
                                     (#xE8 ((/= (logand itstate 15) 0))))))
  (a32cond-assert "t16 b-t2 carried-cases keeps 0, #xE8, #xE4"
                  (equal (mapcar #'first cases-bt2) '(0 #xE8 #xE4)))
  (a32cond-assert "t32 b-t4 carried-cases keeps 0, #xE8, #xE4"
                  (equal (mapcar #'first cases-bt4) '(0 #xE8 #xE4))))

;; 5. guest-predicate-uncond-codes and rec-predicate-emitters structure + runtime checks
(a32cond-assert "uncond codes are (14 15)" (equal (guest-predicate-uncond-codes 'isa.a32::a32) '(14 15)))

(let ((a32-forms (rec::rec-predicate-emitters 'isa.a32::a32 'isa.a32::arm 'rec-a32s))
      (t16-forms (rec::rec-predicate-emitters 'isa.a32::t16 'isa.a32::arm 'rec-t16s)))
  (dolist (sym '(rec::rec-a32s-cond-value rec::rec-a32s-cond-uncond-p rec::rec-a32s-pred-pos
                 rec::rec-a32s-pred-own-p rec::rec-a32s-guarded-native))
    (a32cond-assert (format nil "a32 forms contain ~S" sym) (a32cond-contains-p a32-forms sym)))
  (dolist (sym '(rec::rec-t16s-cond-value rec::rec-t16s-cond-uncond-p rec::rec-t16s-pred-pos
                 rec::rec-t16s-pred-own-p rec::rec-t16s-carried-written rec::rec-t16s-carried-read
                 rec::rec-t16s-carried-write rec::rec-t16s-carried-sync rec::rec-t16s-carried-done
                 rec::rec-t16s-guarded-native))
    (a32cond-assert (format nil "t16 forms contain ~S" sym) (a32cond-contains-p t16-forms sym))))

;; Instantiate emitters on a32, t32, and t16 (t16 exercises 2-byte rec-word-type)
(rec::define-rec-emitters :a32 :isa isa.a32::a32 :prefix rec-a32t :decode isa.a32::a32-decode :plans nil)
(rec::define-rec-emitters :a32 :isa isa.a32::t32 :prefix rec-t32t :decode isa.a32::t32-decode :plans nil)
(rec::define-rec-emitters :a32 :isa isa.a32::t16 :prefix rec-t16t :decode isa.a32::t16-decode :plans nil)

(dotimes (c 16)
  (let ((want (>= c 14)))
    (a32cond-assert (format nil "a32 cond-uncond-p ~D" c) (eq (rec::rec-a32t-cond-uncond-p c) want))
    (a32cond-assert (format nil "t32 cond-uncond-p ~D" c) (eq (rec::rec-t32t-cond-uncond-p c) want))
    (a32cond-assert (format nil "t16 cond-uncond-p ~D" c) (eq (rec::rec-t16t-cond-uncond-p c) want))))

(let ((w-add-a1 (isa-encode 'isa.a32::a32 'isa.a32::add-i-a1 :cond 0 :s 0 :rn 1 :rd 2 :imm12 3))
      (w-b-a1   (isa-encode 'isa.a32::a32 'isa.a32::b-a1 :cond 0 :imm24 4))
      (w-b-t1   (isa-encode 'isa.a32::t16 'isa.a32::b-t1 :cond 0 :imm8 4))
      (w-b-t3   (isa-encode 'isa.a32::t32 'isa.a32::b-t3 :s 0 :cond 0 :imm6 0 :j1 1 :j2 1 :imm11 4))
      (w-add-t1 (isa-encode 'isa.a32::t16 'isa.a32::add-i-t1 :imm3 1 :rn 2 :rd 3))
      (w-it-t1  (isa-encode 'isa.a32::t16 'isa.a32::it-t1 :firstcond 0 :mask 8)))
  (a32cond-assert "pred-pos add-i-a1 = 28" (eql (rec::rec-a32t-pred-pos w-add-a1) 28))
  (a32cond-assert "pred-pos b-a1 = 28" (eql (rec::rec-a32t-pred-pos w-b-a1) 28))
  (a32cond-assert "pred-pos b-t1 = 8" (eql (rec::rec-t16t-pred-pos w-b-t1) 8))
  (a32cond-assert "pred-pos b-t3 = 22" (eql (rec::rec-t32t-pred-pos w-b-t3) 22))
  (a32cond-assert "pred-pos add-i-t1 = 255" (eql (rec::rec-t16t-pred-pos w-add-t1) 255))
  (a32cond-assert "pred-own-p add-i-a1 = nil" (not (rec::rec-a32t-pred-own-p w-add-a1)))
  (a32cond-assert "pred-own-p b-a1 = nil" (not (rec::rec-a32t-pred-own-p w-b-a1)))
  (a32cond-assert "pred-own-p b-t1 = t" (rec::rec-t16t-pred-own-p w-b-t1))
  (a32cond-assert "pred-own-p b-t3 = t" (rec::rec-t32t-pred-own-p w-b-t3))
  (a32cond-assert "carried-written it-t1 = #x08" (eql (rec::rec-t16t-carried-written w-it-t1) #x08))
  (a32cond-assert "carried-written add-i-t1 = #x100" (eql (rec::rec-t16t-carried-written w-add-t1) #x100))
  (let ((cpu (isa.a32:make-arm)))
    (rec::rec-t16t-carried-write cpu #xE8)
    (a32cond-assert "carried-read/write roundtrip #xE8" (eql (rec::rec-t16t-carried-read cpu) #xE8))
    (rec::rec-t16t-carried-write cpu #x3B)
    (a32cond-assert "carried-read/write roundtrip #x3B" (eql (rec::rec-t16t-carried-read cpu) #x3B))))

(format t "a32cond: PASS~%")
