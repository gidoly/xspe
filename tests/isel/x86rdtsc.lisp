;;;; x86rdtsc.lisp - verify RDTSC tiles and SAT-proved MFTB -> RDTSC solver lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let* ((ts (remove-if-not (lambda (tl) (and (consp (getf tl :op)) (eq (second (getf tl :op)) 'isa.x86::rdtsc)))
                          (x86-scalar-tiles)))
       (pair-tile (find '(:out isa.x86::rdtsc (isa.x86::rax isa.x86::rdx)) ts :key (lambda (tl) (getf tl :op)) :test #'equal))
       (steps (and pair-tile (x86-tile-steps (getf pair-tile :op) pair-tile #'isa.x86:find-x86-form)))
       (seeds (guest-seeds 'isa.ppc::ppu)))
  (format t "rdtsc tiles: ~D~%" (length ts))
  (format t "rdtsc pair body: ~S~%" (and pair-tile (getf pair-tile :body)))
  (format t "rdtsc pair from: ~S combine: ~D~%"
          (and steps (getf (first steps) :from))
          (if (and steps (getf (first steps) :combine)) (length (getf (first steps) :combine)) 0))
  (format t "tb-mode seed: ~S~%" (find 'tb-mode seeds :key #'first :test #'core::same-name-p))
  (multiple-value-bind (plans refusals)
      (guest-plans 'isa.ppc::ppu (isel-host :x86) :names '(isa.ppc::mftb))
    (let* ((mftb (cdr (assoc 'isa.ppc::mftb plans)))
           (ops (remove-duplicates
                 (loop for c in mftb
                       append (loop for w in (third c) append (plan-ops (cdr w))))
                 :test #'equal))
           (has-rdtsc (and (find '(:out isa.x86::rdtsc (isa.x86::rax isa.x86::rdx)) ops :test #'equal) 1))
           (has-mul (and (find '(:out isa.x86::mul.r/m64 isa.x86::rdx) ops :test #'equal) 1)))
      (format t "mftb plans: ~D refusals: ~D rdtsc: ~D mulhi: ~D~%"
              (length mftb) (length refusals) (or has-rdtsc 0) (or has-mul 0))
      (unless (and (= (length ts) 3)
                   (equal (getf pair-tile :body) '(core:host-tsc))
                   (equal (getf (first steps) :from) '(0 2))
                   (= (length mftb) 1) (= (length refusals) 0)
                   (eql has-rdtsc 1) (eql has-mul 1))
        (error "isel_x86rdtsc: MFTB -> RDTSC solver check failed")))))
