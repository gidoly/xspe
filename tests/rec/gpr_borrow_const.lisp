;;;; gpr_borrow_const.lisp - host-neutral unit tests for dynamic GPR scratch-alias borrowing
;;;; and the 64-entry per-block constant-GPR table (src/rec/regmap.lisp, src/rec/emit.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun count-bits (m)
  (let ((c 0))
    (dotimes (i 64 c)
      (when (logbitp i m) (incf c)))))

(defun test-gpr-scratch-borrowing ()
  ;; 1. Verify +rec-fixed-scratch-mask+ matches host-fixed-scratch-regs (with body scan) + :byte-regs
  ;;    and explicitly includes implicit-body RDX on x86-64
  (assert (/= +rec-fixed-scratch-mask+ 0))
  (let* ((host (rec-host-key))
         (fixed-names (append (host-fixed-scratch-regs host nil t)
                              (host-layer host :byte-regs)))
         (rdx-idx (position "RDX" (regmap :scratch) :key #'symbol-name :test #'string=)))
    (dotimes (i +rec-nscratch+)
      (let* ((nm (symbol-name (nth i (regmap :scratch))))
             (is-fixed (and (member nm fixed-names :test #'string=) t)))
        (assert (eq (logbitp i +rec-fixed-scratch-mask+) is-fixed))))
    (when rdx-idx
      (assert (logbitp rdx-idx +rec-fixed-scratch-mask+))))

  ;; 2. Set up 12 hot guest GPRs (uses >= 2) with *rec-temps-max* = 2 (< +rec-nscratch+)
  (dotimes (g *rec-gprs-held*)
    (setf (aref *rec-uses* g) (if (< g 12) (+ 20 (- 12 g)) 0)))
  (setq *rec-aot* 0
        *rec-aot-frame* 0
        *rec-temps-max* 2
        *rec-held-host* 0)
  (rec-choose-hot)

  ;; Must borrow unused non-fixed scratch registers and NEVER alias any fixed scratch reg (incl. RDX)
  (assert (/= *rec-alias-scratch* 0))
  (assert (= (logand *rec-alias-scratch* +rec-fixed-scratch-mask+) 0))
  (let ((rdx-idx (position "RDX" (regmap :scratch) :key #'symbol-name :test #'string=)))
    (when rdx-idx
      (assert (not (logbitp rdx-idx *rec-alias-scratch*)))))

  ;; Count total aliased GPRs (must exceed dedicated *rec-nalias*) and check unique dirty slots < 64
  (let ((aliased 0) (slot-mask 0))
    (dotimes (g *rec-gprs-held*)
      (let ((a (aref *rec-alias* g)))
        (when (/= a +no-reg+)
          (incf aliased)
          (let ((s (rec-alias-slot a)))
            (assert (< s 64))
            (assert (not (logbitp s slot-mask)))
            (setq slot-mask (logior slot-mask (ash 1 s))))
          ;; rec-reg-used-p must see every dedicated and borrowed alias
          (assert (rec-reg-used-p a)))))
    (assert (> aliased *rec-nalias*))
    (assert (= aliased (+ *rec-nalias* (count-bits *rec-alias-scratch*)))))

  ;; rec-begin-insn must exclude borrowed scratch regs from *rec-tfree* and rec-temp-p
  (setq *rec-reserved* 0)
  (rec-begin-insn)
  (assert (= (logand *rec-tfree* *rec-alias-scratch*) 0))
  (dotimes (i +rec-nscratch+)
    (when (logbitp i *rec-alias-scratch*)
      (assert (not (rec-temp-p (aref *rec-scratch* i))))))

  ;; 3. When *rec-temps-max* == +rec-nscratch+ or *rec-aot* == 1, no scratch regs may be borrowed
  (setq *rec-temps-max* +rec-nscratch+)
  (rec-choose-hot)
  (assert (= *rec-alias-scratch* 0))
  (setq *rec-temps-max* 2 *rec-aot* 1)
  (rec-choose-hot)
  (assert (= *rec-alias-scratch* 0))
  (setq *rec-aot* 0)
  (format t "gpr-borrow: OK~%"))

(defun test-const-gpr-table ()
  (setq *rec-aot* 0 *rec-pred-uncond* 1 *rec-pos* 0 *rec-dirty* 0)
  (dotimes (g *rec-gprs-held*) (setf (aref *rec-alias* g) +no-reg+))
  (rec-clear-const-gpr)
  (assert (= *rec-const-valid* 0))

  ;; Record two independent constant GPRs
  (rec-note-const-gpr 2 #x10000 0)
  (rec-note-const-gpr 5 #x20000 0)
  (assert (rec-const-gpr-p 2))
  (assert (rec-const-gpr-p 5))
  (assert (= (rec-const-gpr-val 2) #x10000))
  (assert (= (rec-const-gpr-val 5) #x20000))

  ;; Zero-GPR must never be recorded
  (rec-note-const-gpr 0 #x99999 0)
  (assert (not (rec-const-gpr-p 0)))

  ;; Writing an unrelated GPR (7) via rec-gpr-out preserves both GPR 2 and GPR 5
  (rec-gpr-out 7 (aref *rec-scratch* 0))
  (assert (rec-const-gpr-p 2))
  (assert (rec-const-gpr-p 5))
  (assert (not (rec-const-gpr-p 7)))

  ;; Writing GPR 2 via rec-gpr-out invalidates ONLY GPR 2, preserving GPR 5
  (rec-gpr-out 2 (aref *rec-scratch* 0))
  (assert (not (rec-const-gpr-p 2)))
  (assert (rec-const-gpr-p 5))
  (assert (= (rec-const-gpr-val 5) #x20000))

  ;; Predicated note clears only the target bit
  (setq *rec-pred-uncond* 0)
  (rec-note-const-gpr 5 #x30000 0)
  (setq *rec-pred-uncond* 1)
  (assert (not (rec-const-gpr-p 5)))

  ;; rec-clear-const-gpr clears all 64 bits
  (rec-note-const-gpr 3 #x40000 0)
  (rec-note-const-gpr 12 #x50000 0)
  (rec-clear-const-gpr)
  (assert (= *rec-const-valid* 0))
  (format t "const-table: OK~%"))

(test-gpr-scratch-borrowing)
(test-const-gpr-table)
