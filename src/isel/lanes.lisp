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
  (export '(lane-access lane-price lane-preserve-price
            lane-write-zeroes-upper-p lane-upper-clobber-p
            host-pair-256-form host-pair-256-tile-of))

  (defun lane-reference (op w lsb)
    "the expression of OP (:get or :put) of a W-bit lane at LSB of U, V the value put"
    (ecase op
      (:get `(bit-field u ,lsb ,w))
      (:put `(dpb v (byte ,w ,lsb) u))))

  (defun lane-access (host op uw w lsb &key (reg 0) (imms '(0 1 2 3)) (model nil model-p))
    "-> (cost form imm) of the cheapest form of HOST (a table) that does OP (:get or :put) on the W-bit lane
     at LSB of a UW-bit register view, register REG of its file, proved for its immediate (one of IMMS), or
     nil when none does. At LSB 0, :put also accepts full-width UW blend forms whose low W bits come from the
     put value while bits W..UW-1 stay from the container. The host's :lane-forms gives the candidates:
     (name cost (dest . width) ((operand . width) ...) imm-operand body-fn room), BODY-FN of an immediate
     the destination's expression over the operands, ROOM the registers its fields name (its encoding's
     reach: REG below it)"
    (let ((forms (funcall (host-entry host :lane-forms (lambda () nil))))
          (runs-p (and model-p (host-entry host :lane-form-runs-p nil)))
          (best nil))
      (dolist (c forms best)
        (destructuring-bind (name cost (dest . dw) ins imm body-fn room) c
          (let* ((widths (sort (mapcar #'cdr ins) #'>))
                 (blend-p (and (eq op :put) (= lsb 0) (= dw uw) (equal widths (list uw uw)))))
            (when (and cost (< reg room)
                       (or (null best) (< cost (first best)))
                       (or (null runs-p) (funcall runs-p name model))
                       (ecase op
                         (:get (and (= dw w) (equal widths (list uw))))
                         (:put (or (and (= dw uw) (equal widths (list uw w))) blend-p))))
              (let ((cand-imms (cond ((not imm) '(0))
                                     ((and blend-p (equal imms '(0 1 2 3))) '(0 1 2 3 15))
                                     (t imms))))
                (dolist (i cand-imms)
                  (let ((e (funcall body-fn i)))
                    (when (and e (not (eq e :unknown)) (or (null best) (< cost (first best))))
                      (let ((pairs (if blend-p
                                       (list (cons (caar ins) (caadr ins))
                                             (cons (caadr ins) (caar ins)))
                                       (list (cons (car (find uw ins :key #'cdr))
                                                   (and (eq op :put) (car (find w ins :key #'cdr))))))))
                        (dolist (uv pairs)
                          (when (or (null best) (< cost (first best)))
                            (let* ((u (car uv))
                                   (v (cdr uv))
                                   (ref (if blend-p
                                            `(dpb (wrap ,w ,v) (byte ,w 0) ,u)
                                            (sublis (list (cons 'u u) (cons 'v v)) (lane-reference op w lsb))))
                                   ;; the destination's old bits, when the body keeps some (a write of its low
                                   ;; part), are one more operand: the result must not depend on them
                                   (r (prove-same ref `(wrap ,dw ,e) :fields (append ins (list (cons dest dw)))
                                                                     :reg-width dw)))
                              (when (eq (car r) :proved)
                                (setq best (list cost name (and imm i))))))))))))))))))

  (defun lane-price (host uw w lsb &optional (reg 0) (model nil model-p))
    "-> (values get put): LANE-ACCESS's (cost form imm) of each for register REG, or nil; the lane at LSB 0
     is the view's low register, got and put by no form, (0 nil nil)"
    (if (= lsb 0)
        (values (list 0 nil nil) (list 0 nil nil))
        (if model-p
            (values (lane-access host :get uw w lsb :reg reg :model model)
                    (lane-access host :put uw w lsb :reg reg :model model))
            (values (lane-access host :get uw w lsb :reg reg)
                    (lane-access host :put uw w lsb :reg reg)))))

  (defun lane-preserve-price (host uw w &optional (reg 0) (model nil model-p))
    "-> (cost form imm) of the cheapest form of HOST that writes the W-bit low lane (LSB 0) of a UW-bit
     register view while preserving bits W..UW-1, for register REG, or nil"
    (if model-p
        (lane-access host :put uw w 0 :reg reg :model model)
        (lane-access host :put uw w 0 :reg reg)))

  (defun lane-write-zeroes-upper-p (host state file w uw &optional (model nil model-p))
    "does a W-bit write to FILE (of STATE) zero bits W..UW-1 of an enclosing UW-bit view on HOST?"
    (let ((fn (host-entry host :lane-write-zeroes-p nil)))
      (and fn (if model-p
                  (funcall fn state file w uw model)
                  (funcall fn state file w uw)))))

  (defun lane-upper-clobber-p (host &optional (model nil model-p))
    "does HOST under MODEL have an instruction (such as x86 VZEROUPPER) that zeroes parked upper lanes
     while keeping lane 0?"
    (let ((fn (host-entry host :upper-clobber-p nil)))
      (and fn (if model-p
                  (funcall fn model)
                  (funcall fn)))))

  (defun host-pair-256-form (host op128 &optional (model nil model-p))
    "-> (values op256 cost256 tile256): the cheapest semantically proved 256-bit fusion form of HOST
     (under MODEL when supplied) that executes OP128 independently on both 128-bit lanes, or nil"
    (let ((fn (host-entry host :pair-256-form nil)))
      (when fn
        (if model-p
            (funcall fn op128 model)
            (funcall fn op128)))))

  (defun host-pair-256-tile-of (host op256)
    "-> the :v256 tile plist of HOST for 256-bit fusion form OP256, or nil"
    (let ((fn (host-entry host :pair-256-tile-of nil)))
      (and fn (funcall fn op256)))))
