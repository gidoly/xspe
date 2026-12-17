;;;; ppufloats.lisp - the PPU's float instructions under an hle build (the kit's: FPSCR's flags left out), and
;;;; what keeps each from x86-64 code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For each instruction: what it writes (the FPR, CR1 under rc), whether the cover takes the FPR's value, and
;;;; where it does not, the frontier: the smallest parts of the value with no cover whose own parts all have one
;;;; (a condition's operands are its parts, not the condition as a value). The yardstick of the float work
;;;; (docs/isel.md, "Scalar floats"): a line here changes when a step lands.

(in-package :isel)

(defun ppuf-test-values (c)
  "the value operands of test C (through and, or, not, if; a comparison's and a predicate's operands)"
  (cond ((atom c) nil)
        ((member (car c) '(and or not if)) (mapcan #'ppuf-test-values (cdr c)))
        ((member (car c) '(fzero-p fnan-p finf-p fsnan-p fsubnormal-p)) (list (third c)))
        (t (remove-if-not #'consp (cdr c)))))

(defun ppuf-frontier (e memo)
  (let ((out nil) (seen (make-hash-table :test 'equal)))
    (labels ((covered (x) (or (atom x) (not (null (cover x :i64 nil memo)))))
             (kids (x) (if (and (eq (car x) 'if) (= (length x) 4))
                           (append (ppuf-test-values (second x)) (remove-if-not #'consp (cddr x)))
                           (remove-if-not #'consp (cdr x))))
             (walk (x)
               (when (and (consp x) (not (gethash x seen)))
                 (setf (gethash x seen) t)
                 (unless (covered x)
                   (if (every #'covered (kids x))
                       (push x out)
                       (mapc #'walk (kids x)))))))
      (walk e))
    (reverse out)))

;; the host forms a variant's plans name (the op of each node), in order
(defun ppuf-plan-ops (writes)
  (let ((out nil))
    (labels ((walk (p) (when (and (consp p) (eq (car p) :op))
                         (push (let ((op (second p))) (if (and (consp op) (eq (car op) :cc)) (second op) op)) out)
                         (mapc #'walk (cddddr p)))))
      (dolist (w writes) (walk (cdr w))))
    (mapcar (lambda (op) (if (consp op) (format nil "(~A ~A)" (first op) (second op)) (format nil "~A" op))) (nreverse out))))

;; RN's read, FPSCR[RN] (bits 0-1 of the slot), as the value the seed folds it to
(defun ppuf-fold-rn (x rn)
  (cond ((atom x) x)
        ((and (eq (car x) 'bit-field) (consp (second x)) (eq (car (second x)) :slot)
              (string= (symbol-name (second (second x))) "FPSCR") (eql (third x) 0) (eql (fourth x) 2))
         rn)
        (t (cons (car x) (mapcar (lambda (y) (ppuf-fold-rn y rn)) (cdr x))))))

;; a folded mode is its keyword, as the tiles spell it
(format t "simp of modes as codes: ~(~S ~S ~S~)~%" (simp '(fadd :f64 3 a b)) (simp '(fcvt :f32 :f64 2 a))
        (simp '(fflags fmul :f64 4 a b)))

(x86-tiles)
;; every scalar float instruction (Book I chapter 4 and fsel), the FPSCR moves apart; at the end, how many
;; of them have x86-64 code in this build (one variant or more)
(defparameter *ppuf-names*
  '(fadd fadds fsub fsubs fmul fmuls fdiv fdivs fsqrt fsqrts fmadd fmadds fmsub fmsubs fnmadd fnmadds fnmsub
    fnmsubs fres frsqrte fsel frsp fctiw fctiwz fctid fctidz fcfid fcmpu fcmpo fmr fneg fabs fnabs))
(defparameter *ppuf-native* 0)
(let ((*print-pretty* nil) (*package* (find-package :isa.ppc)))
  (dolist (n *ppuf-names*)
    (let* ((insn (find-insn 'isa.ppc::ppu (intern (symbol-name n) :isa.ppc)))
           (assume (guest-assumptions insn))
           (*field-widths* (ppu-field-widths insn)))
      (with-ppu-x86
        (let* ((today (ppu-effects insn assume))
               ;; the pair's first variant, if it has one
               (v (first (rest (first (ppu-x86-search (list (insn-name insn)))))))
               ;; under the PPU's seeds, FPSCR[RN] = 0 (GUEST-SEEDS, seeds.lisp), as the pair searches it
               (seeded (guest-seeded-effects 'isa.ppc::ppu insn assume (guest-seeds 'isa.ppc::ppu)
                                             :host (isel-host :x86)))
               ;; the effects, FPSCR a slot of the pair's
               (effs today)
               (fpr (and (listp effs)
                         (find-if (lambda (e) (and (eq (caar e) :rf) (string= (symbol-name (second (car e))) "FPR")))
                                  effs)))
               (memo (make-hash-table :test 'equal)))
          (when v (incf *ppuf-native*))
          (format t "~(~A~): ~A~%" n
                  (cond ((listp seeded) (format nil "the pair takes it under its seed: ~(~{~S~^ ~}~)" (mapcar #'car seeded)))
                        ((listp today) (format nil "the pair takes it: ~(~{~S~^ ~}~)" (mapcar #'car today)))
                        (t "not taken")))
          (when fpr
            (let ((e (static-split (simp `(wrap 64 ,(ppuf-fold-rn (cdr fpr) 0))))))
              (format t "  with FPSCR[RN] = 0: ~A~%" (if (cover e :i64 nil memo) "covered" "these parts have no cover"))
              ;; the pair's variant under the seed, and its proof against the PPU's semantics
              (when (and (listp seeded) (cover e :i64 nil memo))
                (format t "  its variant: ~A~%"
                        (if v
                            (format nil "~(~:[the operand itself~;~:*~{~A~^ ~}~]~), ~(~A~)"
                                    (remove-duplicates (ppuf-plan-ops (third v)) :test #'equal :from-end t)
                                    (first (prove-ppu-variant (insn-name insn) v)))
                            "none")))
              (unless (cover e :i64 nil memo)
                (dolist (x (ppuf-frontier e memo))
                  (let ((text (format nil "~(~S~)" x)))
                    (format t "    ~A~%" (if (> (length text) 240) (concatenate 'string (subseq text 0 240) " ...") text))))))))))))

(format t "ppu -> x86-64 in an hle build (the FPSCR's flags left out), under the seed: ~D of the ~D scalar float instructions have native code~%"
        *ppuf-native* (length *ppuf-names*))

;; a single's plan whose sum toward zero is the sum to nearest even instead rounds twice (1 + 2^-24 (1 + 2^-52)
;; is 1 + 2^-23 as a single, 1 rounded twice): it must not prove. Random samples miss it (rec_diff's float
;; programs have that sum)
(defun ppuf-swap-op (from to tree)
  (cond ((eq tree from) to)
        ((consp tree) (cons (ppuf-swap-op from to (car tree)) (ppuf-swap-op from to (cdr tree))))
        (t tree)))
(with-ppu-x86
  (let ((v (first (rest (first (ppu-x86-search (list 'isa.ppc::fadds)))))))
    (format t "fadds' plan with its sum toward zero rounded to nearest even (wrong): ~(~A~)~%"
            (if v
                (first (prove-ppu-variant 'isa.ppc::fadds
                                          (ppuf-swap-op 'isa.x86::vaddsd.xmm.xmm.xmm.rz-sae
                                                        'isa.x86::vaddsd.xmm.xmm.xmm.rn-sae v)))
                "no plan"))))

;; the VMX float instructions: their VSCR reads (NJ, bit 16) under its seed (1, denormals flushed, as lv2
;; starts every thread: src/sys/ps3/start.lisp, which this test loads), and whether the pair has a plan for them
(let ((*print-pretty* nil) (*package* (find-package :isa.ppc)))
  (dolist (n '(vaddfp vsubfp vmaddfp vnmsubfp vmaxfp vminfp vcmpgtfp vcmpeqfp vcmpgefp))
    (let* ((insn (find-insn 'isa.ppc::ppu (intern (symbol-name n) :isa.ppc)))
           (assume (first (guest-variant-assumptions insn)))
           (*field-widths* (ppu-field-widths insn)))
      (with-ppu-x86
        (let ((seeded (guest-seeded-effects 'isa.ppc::ppu insn assume (guest-seeds 'isa.ppc::ppu)
                                            :host (isel-host :x86)))
              (v (first (rest (first (ppu-x86-search (list (insn-name insn))))))))
          (format t "~(~A~): ~A; ~A~%" n
                  (if (listp seeded)
                      (format nil "the pair takes it under its seed: ~(~{~S~^ ~}~)" (mapcar #'car seeded))
                      "not taken")
                  (if v (format nil "a plan, ~(~A~)" (first (prove-ppu-variant (insn-name insn) v))) "no plan")))))))
