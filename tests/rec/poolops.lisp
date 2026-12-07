;; Which operands of a form may be read from the block's constant pool
;; (src/rec/gen.lisp's pool-operands).
(in-package :rec)

;; a pool value as a form's memory operand (gen.lisp's pool-operands): only
;; an operand the form reads as 128 bits of its r/m, with no immediate after
;; the displacement; any other is loaded into a register first
(dolist (op '(isa.x86::pand.xmm.xmm/m128 isa.x86::pandn.xmm.xmm/m128 isa.x86::pshufb.xmm.xmm/m128
              isa.x86::mulpd.xmm.xmm/m128 isa.x86::vpbroadcastb.xmm.xmm/m8 isa.x86::pshufd.xmm.xmm/m128.imm8
              isa.x86::psllq.xmm.imm8 isa.x86::movq.xmm.r/m64 isa.x86::pextrd.r/m32.xmm.imm8
              isa.x86::add.r/m64.r64))
  (let ((tile (isel::x86-tile-of op)))
    (if (null tile)
        (format t "~(~A~): no tile~%" op)
        (format t "~(~A~): from the pool~{ ~A~}~%" op
                (loop for pn in (getf tile :params) for i from 0
                      collect (format nil "~(~A~) ~:[no~;yes~]" pn (pool-operand-form-p op i)))))))

;; forms no plan uses yet, each as a tile of its own operands: a store's
;; written r/m is never the pool, and of a three-operand form only the r/m is
(dolist (op '(isa.x86::movdqa.xmm/m128.xmm isa.x86::vpaddb.xmm.xmm.xmm/m128 isa.x86::vpermi2b.xmm.xmm.xmm/m128))
  (let* ((params (mapcar #'first (x86f-operands (find-x86-form op))))
         (isel::*x86-plan-tiles* (list (cons op (list :op op :params params)))))
    (format t "~(~A~): from the pool~{ ~A~}~%" op
            (loop for pn in params for i from 0
                  collect (format nil "~(~A~) ~:[no~;yes~]" pn (pool-operand-form-p op i))))))
