;;;; spui386.lisp - the SPU on IA-32: a 128-bit register as four 32-bit words, its coverings verified and proved.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The pair of the SPU (src/isa/spu) with the IA-32 host (i386.lisp), for
;;;; the PS3 on MS-DOS: the Pentium II baseline, i686 with MMX and no SSE
;;;; (docs/run.md, "The PS3 on MS-DOS"). The host has no 128-bit register
;;;; and the i386 ISA describes no MMX form yet (src/isa/i386/README.md,
;;;; "MMX: not modelled"), so a guest register is four places of 32 bits
;;;; in the host's terms, as the VR4300's 64-bit register is two
;;;; (mipsi386.lisp, "The VR4300: 64-bit registers in two halves"):
;;;;
;;;;   word k of register f, bits 32k .. 32k+31 (LSB-0; the SPU's word lane
;;;;   3-k, big-endian), is (:reg (+ (* 4 f) k))
;;;;
;;;; and the recompiler reads and writes it at byte 4 (4f + k) of the
;;;; state's register file (src/rec/spui386.lisp, (:word n)), where the C
;;;; keeps a 128-bit value as its low 64 bits first (ctilrt.h, u128).
;;;;
;;;; What an instruction writes to a register, V (128 bits), is four writes,
;;;; word k the value (ldb (byte 32 (* 32 k)) V) with every register it
;;;; reads in words (SPU-I386-BITS: the lanes of a VMAP, a splat, the
;;;; logical operations, a quadword load of the local store as four big-
;;;; endian words). Each word is planned, and committed, after the one
;;;; before it ((:gpr-then n), src/rec/gen.lisp): the plans hold one result
;;;; at a time, which the four scratch registers of the map allow. That is
;;;; the instruction's value only when no word reads a word of the
;;;; destination that an earlier commit changed: an instruction whose word k
;;;; reads only words k of its registers (a lane map) always; another under
;;;; the guard that its destination is none of the registers it reads
;;;; (SPU-I386-SEQUENTIAL). A write of npc (a branch) is a 32-bit slot,
;;;; planned as it is. Other writes (the FPSCR, a store and its write
;;;; filter's pages) are not split yet: such an instruction runs in the
;;;; interpreter, called from its block.
;;;;
;;;; PROVE-SPU-I386 proves every word's plan equal to its word of what the
;;;; instruction writes as symexec finds it (prove.lisp: SAT), the plan's
;;;; word leaves read back as the bits of the guest's 128-bit registers.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(spu-i386-search spu-i386-tilings prove-spu-i386 print-spu-i386 dump-spu-i386-tilings
            spu-i386-word-number))

  (defvar *spu-i386-tilings* nil
    "precomputed SPU -> IA-32 plans when generated at build time")

  ;; ---- a 128-bit value as words ------------------------------------------------------

  (defun spu-i386-word-leaf (f k)
    "word K of the register named by field F: a 32-bit register of the host's terms"
    (list :reg (if (= k 0) `(* 4 ,f) `(+ (* 4 ,f) ,k))))

  (defun spu-i386-word-number (e)
    "-> the field and the word of a word leaf's number E ((* 4 f) or (+ (* 4 f) k)),
     or nil"
    (when (consp e)
      (flet ((four (x) (and (consp x) (eq (car x) '*) (= (length x) 3)
                            (cond ((eql (second x) 4) (third x)) ((eql (third x) 4) (second x))))))
        (cond ((four e) (values (four e) 0))
              ((and (eq (car e) '+) (= (length e) 3))
               (cond ((and (four (second e)) (integerp (third e))) (values (four (second e)) (third e)))
                     ((and (four (third e)) (integerp (second e))) (values (four (third e)) (second e)))
                     (t nil)))
              (t nil)))))

  ;; ---- the writes, in the host's terms ----------------------------------------------

  (defun spu-i386-uwidth (insn)
    "the leaves' widths in the host's terms: a word 32 bits, the rest the guest's"
    (guest-wide-uwidth (guest-uwidth-leaf-for (insn-isa insn)) 32 (guest-slots 'isa.spu::spu)))

  (defun spu-i386-writes (insn)
    "-> the writes ((target . host expression) ...) of SPU instruction INSN
     in the host's terms and the guards they need, or nil, via GUEST-WIDE-WRITES."
    (let ((host (isel-host :i386))
          (slots (guest-slots 'isa.spu::spu)))
      (multiple-value-bind (effects static)
          (guest-effects 'isa.spu::spu insn (guest-assumptions insn) :host host :slots slots)
        (when (and (not (eq effects :fail))
                   (every (lambda (e)
                            (or (eq (caar e) :gpr)
                                (and (eq (caar e) :slot) (eql (third (car e)) 32))))
                          effects))
          (multiple-value-bind (writes guards)
              (guest-wide-writes 'isa.spu::spu insn effects 32 4 128 slots
                                 :reg-limb #'spu-i386-word-leaf :sequential t :allow-sext-then nil)
            (when (and writes (not (eq writes :fail)))
              (values writes (append static guards))))))))

  ;; ---- the search -----------------------------------------------------------------

  (defun spu-i386-search (&optional names)
    "for each SPU instruction (of NAMES, or all) whose writes split
     (SPU-I386-WRITES): (name variant ...), each variant (cost guards writes
     assume) of the build model's tiles; an instruction none covers has no
     variant. Searched in WORKER-COUNT workers at once"
    (let* ((host (isel-host :i386))
           (todo (remove-if-not (lambda (i) (or (null names) (member (insn-name i) names)))
                                (isa-insn-list 'isa.spu::spu))))
      (with-isel-host (host)
        (let* ((all (funcall (host-entry host :tiles)))
               ;; the local store is a declared space: its tiles, not flat memory's; none that traps
               (tiles (remove-if (lambda (tl)
                                   (or (getf tl :traps)
                                       (let ((op (getf tl :op))) (and (consp op) (eq (car op) :mem)))))
                                 all))
               (*tile-source* (lambda () tiles))
               (*static-p* #'static-p)
               (*port-cover-memo* (or *port-cover-memo* (make-hash-table :test 'equal))))
          (remove nil
                  (worker-map
                   (lambda (insn)
                     (let* ((*field-widths* (guest-field-widths 'isa.spu::spu insn))
                            (*uwidth-leaf* (spu-i386-uwidth insn))
                            (*uwidth-memo* (make-hash-table :test 'equal))
                            (*pure-fns* (guest-readers 'isa.spu::spu)))
                       (multiple-value-bind (writes guards) (spu-i386-writes insn)
                         (and writes
                              (cons (insn-name insn)
                                    (mapcar (lambda (v) (list* (first v) (append (second v) guards) (cddr v)))
                                            (search-variants insn
                                                             (lambda (i) (list (list (guest-assumptions i) writes
                                                                                     (lambda () (insn-pair-guards i)))))
                                                             (normal-cover-strategy *field-widths*))))))))
                   todo
                   :what "the spu -> i386 plan search" :name #'insn-name))))))

  (defun spu-i386-tilings ()
    "SPU-I386-SEARCH's result, from the build's file when there is one, its search limited (PAIR-SEARCH)"
    (or *spu-i386-tilings* (pair-search "SPU -> IA-32" #'spu-i386-search)))

  ;; ---- the proofs -----------------------------------------------------------------

  (defun prove-spu-i386 (&optional (tilings (spu-i386-tilings)))
    "((name status microseconds) ...): each word plan of each instruction's
     first variant proved equal to its word of what the instruction writes
     via PROVE-GUEST-WIDE-VARIANT (sequential commits and aliasing guards)."
    (let ((host (isel-host :i386)))
      (loop for (name . variants) in tilings
            when variants
              collect (multiple-value-bind (r us)
                          (timed (prove-guest-wide-variant 'isa.spu::spu host name (first variants) 32 4 128))
                        (list name r us)))))

  (defun print-spu-i386 (&optional names)
    "every SPU instruction whose writes split: its cheapest variant's plans
     on the build's i386 model, word by word, proved; the forms they hold"
    (let ((rows (if names (spu-i386-search names) (spu-i386-tilings))) (*print-pretty* nil) (forms nil))
      (format t "spu -> i386 (~(~A~), cost model ~(~A~)), registers as four 32-bit words~%"
              (isa.i386::i386-model) *cost-cpu*)
      (dolist (x rows)
        (let ((v (second x)))
          (when v
            (format t "~(~A~) [~D]~@[ when~{ ~(~A~)~}~]~%" (first x) (first v) (second v))
            (dolist (w (third v))
              (dolist (f (i386-plan-forms (cdr w))) (pushnew f forms))
              (format t "  ~(~A~):~{ ~(~A~)~}~%" (car w) (plan-ssa (cdr w)))))))
      (format t "spu: ~D instructions whose writes split, ~D covered~%" (length rows) (count-if #'second rows))
      (format t "not covered:~{ ~(~A~)~}~%" (mapcar #'first (remove-if #'second rows)))
      (prove-report (format nil "spu -> i386 (~(~A~)), words" (isa.i386::i386-model)) (prove-spu-i386 rows))
      (setq forms (sort forms #'string< :key #'symbol-name))
      (format t "forms of the plans:~{ ~(~A~)~}~%" forms)))

  (defun dump-spu-i386-tilings ()
    (dump-guest-tilings 'isel::*spu-i386-tilings* (spu-i386-search)
                        "spui386pl.lisp - the SPU -> IA-32 plans of this build. GENERATED.")))

(define-auto-pair "spui386" :guest isa.spu::spu :host :i386 :var *spui386-auto*)
