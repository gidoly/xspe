;;;; flow.lisp - Erlang BEAM calls, stack frames, guard branches, and error exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(defbeam label nil)
(defbeam func_info nil)
(defbeam int_code_end (setf (beam-halt cpu) +halt-return+))

(defbeam call
  (set-reg cp (beam-npc cpu))
  (branch-to imm32))

(defbeam call_last
  (set-reg cp (wrap 32 (aref (beam-stack cpu) (logand (reg e) 4095))))
  (set-reg e (wrap 16 (logand (+ (reg e) rs1 1) 4095)))
  (branch-to imm32))

(defbeam call_only
  (branch-to imm32))

(defbeam allocate
  (let ((new-e (logand (- (+ (reg e) 4096) (+ rd 1)) 4095)))
    (declare (type (unsigned-byte 16) new-e))
    (setf (aref (beam-stack cpu) new-e) (reg cp))
    (dotimes (i rd)
      (setf (aref (beam-stack cpu) (logand (+ new-e 1 i) 4095)) +term-nil+))
    (set-reg e new-e)))

(defbeam deallocate
  (set-reg cp (wrap 32 (aref (beam-stack cpu) (logand (reg e) 4095))))
  (set-reg e (wrap 16 (logand (+ (reg e) rd 1) 4095))))

(defbeam return
  (if (= (reg cp) 0)
      (setf (beam-halt cpu) +halt-return+)
      (progn (branch-to (reg cp)) (set-reg cp 0))))

(defbeam trim
  (let ((old-cp (aref (beam-stack cpu) (logand (reg e) 4095)))
        (new-e (logand (+ (reg e) rd) 4095)))
    (declare (type (unsigned-byte 64) old-cp) (type (unsigned-byte 16) new-e))
    (setf (aref (beam-stack cpu) new-e) old-cp)
    (set-reg e new-e)))

(defbeam jump
  (branch-to imm32))

(defbeam is_lt
  (let ((a (xreg rs1)) (b (xreg rs2)))
    (unless (if (and (small-p a) (small-p b))
                (< (untag-small a) (untag-small b))
                (< a b))
      (branch-to imm32))))

(defbeam is_ge
  (let ((a (xreg rs1)) (b (xreg rs2)))
    (unless (if (and (small-p a) (small-p b))
                (>= (untag-small a) (untag-small b))
                (>= a b))
      (branch-to imm32))))

(defbeam is_eq
  (let ((a (xreg rs1)) (b (xreg rs2)))
    (unless (if (and (small-p a) (small-p b))
                (= (untag-small a) (untag-small b))
                (= a b))
      (branch-to imm32))))

(defbeam is_ne
  (let ((a (xreg rs1)) (b (xreg rs2)))
    (unless (if (and (small-p a) (small-p b))
                (/= (untag-small a) (untag-small b))
                (/= a b))
      (branch-to imm32))))

(defbeam is_eq_exact
  (unless (= (xreg rs1) (xreg rs2))
    (branch-to imm32)))

(defbeam is_ne_exact
  (unless (/= (xreg rs1) (xreg rs2))
    (branch-to imm32)))

(defbeam is_integer
  (unless (small-p (xreg rs1))
    (branch-to imm32)))

(defbeam is_atom
  (unless (atom-p (xreg rs1))
    (branch-to imm32)))

(defbeam is_nil
  (unless (= (xreg rs1) +term-nil+)
    (branch-to imm32)))

(defbeam is_list
  (unless (or (= (xreg rs1) +term-nil+) (list-p (xreg rs1)))
    (branch-to imm32)))

(defbeam is_nonempty_list
  (unless (list-p (xreg rs1))
    (branch-to imm32)))

(defbeam is_tuple
  (let ((v (xreg rs1)))
    (unless (and (boxed-p v)
                 (= (logand (mem 64 (wrap 32 (untag-boxed v))) #x3F) +hdr-tuple+))
      (branch-to imm32))))

(defbeam test_arity
  (let ((v (xreg rs1)))
    (unless (and (boxed-p v)
                 (= (mem 64 (wrap 32 (untag-boxed v))) (ash rs2 6)))
      (branch-to imm32))))

(defbeam badmatch
  (setf (beam-halt cpu) +halt-error+)
  (raise :badmatch :address (xreg rs1)))

(defbeam if_end
  (setf (beam-halt cpu) +halt-error+)
  (raise :if-clause :address (insn-pc)))

(defbeam case_end
  (setf (beam-halt cpu) +halt-error+)
  (raise :case-clause :address (xreg rs1)))
