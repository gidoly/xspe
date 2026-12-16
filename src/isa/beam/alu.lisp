;;;; alu.lisp - Erlang BEAM tagged integer arithmetic, bitwise, FP ops, and register moves.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(defbeam init
  (set-yslot rd +term-nil+))

(defbeam m_plus
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith))
  (set-xreg rd (tag-small (+ (untag-small (xreg rs1))
                             (untag-small (xreg rs2))))))

(defbeam m_minus
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith))
  (set-xreg rd (tag-small (- (untag-small (xreg rs1))
                             (untag-small (xreg rs2))))))

(defbeam m_times
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith))
  (set-xreg rd (tag-small (* (untag-small (xreg rs1))
                             (untag-small (xreg rs2))))))

(defbeam int_div
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith)
         ((= (untag-small (xreg rs2)) 0) :badarith))
  (set-xreg rd (tag-small (truncate (untag-small (xreg rs1))
                                    (untag-small (xreg rs2))))))

(defbeam int_rem
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith)
         ((= (untag-small (xreg rs2)) 0) :badarith))
  (set-xreg rd (tag-small (rem (untag-small (xreg rs1))
                               (untag-small (xreg rs2))))))

(defbeam int_band
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith))
  (set-xreg rd (tag-small (logand (untag-small (xreg rs1))
                                  (untag-small (xreg rs2))))))

(defbeam int_bor
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith))
  (set-xreg rd (tag-small (logior (untag-small (xreg rs1))
                                  (untag-small (xreg rs2))))))

(defbeam int_bxor
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith))
  (set-xreg rd (tag-small (logxor (untag-small (xreg rs1))
                                  (untag-small (xreg rs2))))))

(defbeam int_bsl
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith))
  (set-xreg rd (tag-small (ash (untag-small (xreg rs1))
                               (logand (untag-small (xreg rs2)) 63)))))

(defbeam int_bsr
  (:trap ((not (small-p (xreg rs1))) :badarith)
         ((not (small-p (xreg rs2))) :badarith))
  (set-xreg rd (tag-small (ash (untag-small (xreg rs1))
                               (- (logand (untag-small (xreg rs2)) 63))))))

(defbeam int_bnot
  (:trap ((not (small-p (xreg rs1))) :badarith))
  (set-xreg rd (tag-small (lognot (untag-small (xreg rs1))))))

(defbeam move
  (set-xreg rd (xreg rs1)))

(defbeam fmove
  (set-freg rd (freg rs1)))

(defbeam fconv
  (:trap ((not (small-p (xreg rs1))) :badarith))
  (set-freg rd (int-to-f :f64 :rne (untag-small (xreg rs1)))))

(defbeam fadd
  (set-freg rd (fadd :f64 :rne (freg rs1) (freg rs2))))

(defbeam fsub
  (set-freg rd (fsub :f64 :rne (freg rs1) (freg rs2))))

(defbeam fmul
  (set-freg rd (fmul :f64 :rne (freg rs1) (freg rs2))))

(defbeam fdiv
  (:trap ((fzero-p :f64 (freg rs2)) :badarith))
  (set-freg rd (fdiv :f64 :rne (freg rs1) (freg rs2))))

(defbeam fnegate
  (set-freg rd (fneg :f64 (freg rs1))))

(defbeam put_literal
  (set-xreg rd (wrap 64 (sext 32 imm32))))

(defbeam swap
  (let ((a (xreg rd)) (b (xreg rs1)))
    (set-xreg rd b)
    (set-xreg rs1 a)))

(defbeam get_y
  (set-xreg rd (yslot rs1)))

(defbeam put_y
  (set-yslot rd (xreg rs1)))
