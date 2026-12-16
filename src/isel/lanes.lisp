;;;; lanes.lisp - what it costs to read and write a value in a lane of a wider register, from the host's forms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A value of W bits can live in a lane of a host register view of UW bits: its bits LSB .. LSB + W - 1
;;;; (src/core/regs.lisp's slots: the upper half of x86's ymm n is the unit ymmh n). To use it, the code gets
;;;; it out, (bit-field u LSB W), and puts it back, (dpb v (byte W LSB) u). Nobody writes those moves or their
;;;; prices by hand: LANE-ACCESS asks the host table's :lane-forms for its forms of that shape, proves each with
;;;; its immediate against the expression (PROVE-SAME), and keeps the cheapest proved under the build's cost
;;;; model. A lane no form gets or puts is no place for a value (the caller leaves it out). The lane at LSB 0
;;;; of a view whose low part is a register of W bits (x86's xmm n in ymm n) is that register: no form.
;;;;
;;;; The tree cover has no kind of more than 128 bits yet, so the moves are covers of one form each, found
;;;; and proved here, as a tile's body is matched there; the prices are the cost model's, as the cover's are.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun lane-reference (op w lsb)
    "the expression of OP (:get or :put) of a W-bit lane at LSB of U, V the value put"
    (ecase op
      (:get `(bit-field u ,lsb ,w))
      (:put `(dpb v (byte ,w ,lsb) u))))

  (defun lane-access (host op uw w lsb &key (reg 0) (imms '(0 1 2 3)) (model nil model-p))
    "-> (cost form imm) of the cheapest form of HOST (a table) that does OP (:get or :put) on the W-bit lane
     at LSB of a UW-bit register view, register REG of its file, proved for its immediate (one of IMMS), or
     nil when none does. The host's :lane-forms gives the candidates: (name cost (dest . width) ((operand .
     width) ...) imm-operand body-fn room), BODY-FN of an immediate the destination's expression over the
     operands, ROOM the registers its fields name (its encoding's reach: REG below it)"
    (let ((forms (funcall (host-entry host :lane-forms (lambda () nil))))
          (runs-p (and model-p (host-entry host :lane-form-runs-p nil)))
          (best nil))
      (dolist (c forms best)
        (destructuring-bind (name cost (dest . dw) ins imm body-fn room) c
          (let ((widths (sort (mapcar #'cdr ins) #'>)))
            (when (and cost (< reg room)
                       (or (null runs-p) (funcall runs-p name model))
                       (ecase op
                         (:get (and (= dw w) (equal widths (list uw))))
                         (:put (and (= dw uw) (equal widths (list uw w))))))
              (dolist (i (if imm imms '(0)))
                (let ((e (funcall body-fn i)))
                  (when (and e (not (eq e :unknown)) (or (null best) (< cost (first best))))
                    (let* ((u (car (find uw ins :key #'cdr)))
                           (v (and (eq op :put) (car (find w ins :key #'cdr))))
                           (ref (sublis (list (cons 'u u) (cons 'v v)) (lane-reference op w lsb)))
                           ;; the destination's old bits, when the body keeps some (a write of its low
                           ;; part), are one more operand: the result must not depend on them
                           (r (prove-same ref `(wrap ,dw ,e) :fields (append ins (list (cons dest dw)))
                                                             :reg-width dw)))
                      (when (eq (car r) :proved)
                        (setq best (list cost name (and imm i))))))))))))))

  (defun lane-price (host uw w lsb &optional (reg 0) (model nil model-p))
    "-> (values get put): LANE-ACCESS's (cost form imm) of each for register REG, or nil; the lane at LSB 0
     is the view's low register, got and put by no form, (0 nil nil)"
    (if (= lsb 0)
        (values (list 0 nil nil) (list 0 nil nil))
        (if model-p
            (values (lane-access host :get uw w lsb :reg reg :model model)
                    (lane-access host :put uw w lsb :reg reg :model model))
            (values (lane-access host :get uw w lsb :reg reg)
                    (lane-access host :put uw w lsb :reg reg))))))
