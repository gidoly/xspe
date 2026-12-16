;;;; host.lisp - Intel 4004 as a host (src/isel/i4004.lisp): derived tiles, self-pair,
;;;;              encode/decode round-trip, and full 16-value verification of composed A program.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun i4004-run-items (a items)
  "Run assembled Intel 4004 ITEMS from accumulator A and return final A (4-bit)."
  (let ((cpu (isa.i4004:make-i4004))
        (bytes (isa.i4004:i4004-assemble items #x100)))
    (isa.i4004:i4004-reset cpu #x100)
    (setf (isa.i4004:i4004-a cpu) (logand a #xF))
    (core:with-isa (isa.i4004::i4004)
      (loop for b in bytes for addr from #x100
            do (core:set-mem 8 addr b)))
    (dotimes (i (length items))
      (isa.i4004:i4004-step cpu))
    (logand (isa.i4004:i4004-a cpu) #xF)))

(let* ((*print-pretty* nil)
       (isa 'isa.i4004::i4004)
       (h (i4004-host isa))
       (ts (i4004-tiles isa))
       (all (isa-insn-list isa))
       (enc-bad 0))
  (format t "i4004 tiles:~{ ~(~A~)~}~%" (mapcar (lambda (tl) (getf tl :op)) ts))
  ;; Encode/decode round-trip for every derived host tile
  (dolist (tl ts)
    (let* ((op (getf tl :op))
           (insn (find-insn isa op))
           (enc (isa.i4004:i4004-encoder-name op))
           (fvals (loop for fi in (insn-fields insn)
                        collect (logand 5 (1- (ash 1 (third fi))))))
           (byte (apply enc fvals)))
      (if (= byte isa.i4004:+enc-refused+)
          (incf enc-bad)
          (let ((matches (loop for i in all
                               when (= (logand byte (insn-mask i)) (insn-match i))
                                 collect (insn-name i))))
            (unless (and (= (length matches) 1) (eq (first matches) op))
              (incf enc-bad))))))
  ;; Cover each single-result guest instruction onto i4004 tiles and verify all 16 values of A
  (let ((pairs (fixed-pair-tilings isa h
                                   :result #'i4004-insn-result
                                   :target (constantly '(:gpr 0))
                                   :kind (constantly :a)
                                   :strategy :cover-or-egraph))
        (runs 0) (agree 0))
    (format t "i4004 -> i4004~%")
    (dolist (x pairs)
      (destructuring-bind (name cost plan &optional target) x
        (declare (ignore target))
        (when cost
          (let* ((insn (find-insn isa name))
                 (fields (mapcar #'first (insn-fields insn)))
                 (code (i4004-plan-code plan)))
            (format t " ~(~A~) [~D cycles]:~{ ~(~A~)~}~%" name cost code)
            (dotimes (a 16)
              (let* ((vals (mapcar (lambda (f)
                                     (ldb (byte (third (find f (insn-fields insn) :key #'first)) 0)
                                          (mod (+ (* a 5) 3) 16)))
                                   fields))
                     (env (mapcar #'cons fields vals))
                     (host (mapcar (lambda (c)
                                     (cons (car c)
                                           (mapcar (lambda (o) (eval (sublis env o))) (cdr c))))
                                   code)))
                (incf runs)
                (when (= (i4004-run-items a (list (cons name vals)))
                         (i4004-run-items a host))
                  (incf agree))))))))
    (format t " ~D covered of ~D single-result insns; ~D/~D runs agree; ~D enc mismatches~%"
            (count-if #'second pairs) (length pairs) agree runs enc-bad))
  ;; Multi-step expression composed directly from A semantics and covered by host tiles
  (let* ((prog '((isa.i4004::cma) (isa.i4004::iac)))
         (e '(:rf isa.i4004::a)))
    (dolist (it prog)
      (let* ((insn (find-insn isa (car it)))
             (x (nth-value 1 (i4004-insn-result insn))))
        (setq e (subst e '(:rf isa.i4004::a) x :test #'equal))))
    (setq e (simp e))
    (multiple-value-bind (cost plan)
        (with-isel-host (h) (cover e :a nil (make-hash-table :test 'equal)))
      (unless plan (error "i4004_host: failed to cover ~S" e))
      (let ((code (i4004-plan-code plan)) (agree 0))
        (dotimes (a 16)
          (when (= (i4004-run-items a prog) (i4004-run-items a code))
            (incf agree)))
        (format t "program on i4004: [~D cycles]~{ ~(~A~)~}, bytes~{ ~2,'0X~}; ~D/16 values of A agree~%"
                cost code (isa.i4004:i4004-assemble code #x100) agree)))))
