;;;; cost.lisp - what each VAX instruction costs on each model: its class's cycles, the host's prices from them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A VAX model's cost is its cycles (docs/cost.md: a host whose timing
;;;; is known needs no generic model), as the SuperH's are. The maintainer
;;;; chose per-model costs of the VAX's own, so that its prices do not rest
;;;; on core's generic CPU model.
;;;;
;;;; The facts. No timing table of the four CPUs was at hand, so every
;;;; number here is an estimate *(unverified)*, of the right order and no
;;;; more:
;;;;
;;;;   - the VAX-11/780's cycles of each class of instruction (200 ns
;;;;     microcycles, register operands): from memory of the averages per
;;;;     instruction group that [EMER84] measured on the 780, whose mean is
;;;;     about 10 cycles an instruction;
;;;;   - the other models' cycles: the 780's times the model's :cycle-factor
;;;;     (a percentage, model/<name>.lisp), the ratio of its clock to its
;;;;     speed in VAX units of performance (VUP, the 780 = 1) against the
;;;;     780's 5 MHz, from memory of DEC's ratings: MicroVAX II 5 MHz and
;;;;     about 0.9 VUP, VAX 8600 12.5 MHz and about 4.2 VUP, NVAX about 83
;;;;     MHz and about 30 VUP *(unverified)*. A pipelined CPU gains more on
;;;;     simple instructions than on long ones; one factor a model does not
;;;;     say so.
;;;;
;;;; A memory operand's specifier adds cycles the class does not count, and
;;;; the string and decimal instructions take more per byte or digit: these
;;;; extras are named ((:per-specifier n) (:per-byte n) (:per-digit n)),
;;;; not added, as the SuperH's taken branches are.
;;;;
;;;; Gap (named): a table per instruction and specifier mode for each model
;;;; from DEC's timing documents, measured, is the next step.
;;;;
;;;; vax-insn-cost still gives core's generic CPU model's entry for a body
;;;; (cost-sem-entry), for comparison with the other hosts.
;;;;
;;;; [EMER84] Joel S. Emer and Douglas W. Clark, "A Characterization of
;;;; Processor Performance in the VAX-11/780", Proceedings of the 11th
;;;; International Symposium on Computer Architecture (ISCA), 1984,
;;;; pp. 301-310, doi:10.1145/800015.808199 *(unverified: the numbers used
;;;; are from memory of it)*.

(in-package :isa.vax)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (class cycles-on-the-780 extras)
  (defparameter *vax-class-cycles*
    '((:simple 2 ((:per-specifier 1)))
      (:branch 3 ())
      (:field 6 ((:per-specifier 1)))
      (:mul 15 ((:per-specifier 1)))
      (:div 40 ((:per-specifier 1)))
      (:call 40 ())
      (:queue 15 ())
      (:system 25 ())
      (:float 10 ((:per-specifier 1)))
      (:float-mul 15 ((:per-specifier 1)))
      (:float-div 30 ((:per-specifier 1)))
      (:float-h 60 ((:per-specifier 1)))
      (:string 20 ((:per-byte 4)))
      (:decimal 50 ((:per-digit 10))))
    "the VAX-11/780's cycles of each class (header: estimates, unverified)")

  (defparameter *vax-class-names*
    '((:branch brb brw bneq beql bgtr bleq bgeq blss bgtru blequ bvc bvs bcc blssu bsbb bsbw
       jmp jsb rsb bbs bbc bbss bbcs bbsc bbcc bbssi bbcci blbs blbc acbb acbw acbl
       aoblss aobleq sobgeq sobgtr caseb casew casel)
      (:field ffs ffc cmpv cmpzv extv extzv insv)
      (:mul mulb2 mulb3 mulw2 mulw3 mull2 mull3 emul)
      (:div divb2 divb3 divw2 divw3 divl2 divl3 ediv)
      (:call calls callg ret pushr popr)
      (:queue insque remque insqhi insqti remqhi remqti)
      (:system rei chmk chme chms chmu ldpctx svpctx mtpr mfpr prober probew bpt halt xfc
       bugl bugw index)
      (:string movc3 movc5 cmpc3 cmpc5 locc skpc scanc spanc matchc movtc movtuc crc)
      (:decimal addp4 addp6 subp4 subp6 mulp divp movp cmpp3 cmpp4 cvtlp cvtpl ashp cvtps
       cvtsp cvtpt cvttp editpc))
    "the instructions of each class but :simple and the floating ones")

  (defun vax-insn-class (name)
    "the class of instruction NAME (*vax-class-cycles*)"
    (let ((e (or (vax-encoding-entry name) (error "no VAX instruction ~S" name)))
          (s (string-downcase (symbol-name name))))
      (or (car (find-if (lambda (row) (member name (cdr row) :test #'string= :key #'symbol-name))
                        *vax-class-names*))
          ;; binutils' operand string: access and type letters in pairs
          (let ((types (loop for i from 1 below (length (fourth e)) by 2 collect (char (fourth e) i))))
            (cond ((member #\h types) :float-h)
                  ((notany (lambda (c) (find c "fdg")) types) :simple)
                  ((or (search "mul" s) (search "emod" s) (search "poly" s)) :float-mul)
                  ((search "div" s) :float-div)
                  (t :float))))))

  (defun vax-insn-cycles (m name)
    "-> the cycles of instruction NAME on model M (a keyword) and its extras
     (header); nil when the table has no NAME"
    (when (vax-encoding-entry name)
      (let* ((row (assoc (vax-insn-class name) *vax-class-cycles*))
             (f (model-prop (vax-model-isa m) :cycle-factor)))
        (values (max 1 (round (* (second row) f) 100))
                (mapcar (lambda (x) (list (first x) (max 1 (round (* (second x) f) 100)))) (third row))))))

  (defun vax-insn-cost-units (m name)
    "the price of instruction NAME on model M: its cycles (nil when there is no NAME)"
    (values (vax-insn-cycles m name))))

(defun vax-insn-cost (m insn &optional (model 'generic-cpu))
  "-> core's generic model's entry for instruction INSN (an insn-info or its
   name) of model M (a keyword) under MODEL, and the kind it is priced as;
   nil when INSN has no semantics in M (header)"
  (let ((i (if (symbolp insn)
               (find insn (isa-insn-list (vax-model-isa m)) :key #'insn-name)
               insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model nil i))))
