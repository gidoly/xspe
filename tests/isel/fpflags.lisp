;;;; fpflags.lisp - an IEEE operation's flags word: x86-64's flag tiles, the prover's facts, the spelling of a guest's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; src/isel/x86flags.lisp reads MXCSR after each scalar float form from its description; src/isel/fpflags.lisp
;;;; gives the prover a flags word as a function of its operation and operands whose invalid, divide by zero,
;;;; overflow and inexact flags do not depend on when tininess is detected, and the cover a guest's flags word
;;;; as the host's flag tile, its flags moved to core's places. Printed: the operations with a flag tile and
;;;; where MXCSR keeps each flag; the prover's answers on the facts (the four flags equal across tininess, the
;;;; whole words not proved: one reading's underflow is not the other's); each flags word of a guest that
;;;; detects tininess after rounding against its spelling from a flag tile, and of one that detects it before
;;;; rounding, whose underflow is its own test, its other four flags against the tile's.

(in-package :isel)

(let ((tiles (x86-flag-tiles)))
  (format t "flag tiles of:~{ ~(~A~)~}~%"
          (sort (remove-duplicates (mapcar (lambda (tl) (format nil "~{~A~^ ~}" (getf tl :flags-of))) tiles) :test #'string=)
                #'string<))
  (format t "core's flag bits at MXCSR's: ~S, tininess ~(~S~)~%" (x86-flag-layout) (getf (first tiles) :tininess))
  (let ((*print-pretty* nil))
    (dolist (q (list (list "invalid, divide by zero, overflow and inexact, before = after rounding"
                           '(logand (fflags fadd :f64 :rne (:reg a) (:reg b) :tiny :before) 23)
                           '(logand (fflags fadd :f64 :rne (:reg a) (:reg b) :tiny :after) 23))
                     (list "the whole word, before = after rounding"
                           '(fflags fmul :f64 :rne (:reg a) (:reg b) :tiny :before)
                           '(fflags fmul :f64 :rne (:reg a) (:reg b) :tiny :after))
                     (list "the same operation of other operands"
                           '(logand (fflags fadd :f64 :rne (:reg a) (:reg b)) 23)
                           '(logand (fflags fadd :f64 :rne (:reg a) (:reg c)) 23))
                     ;; a sum, a product and a fused multiply-add's factors commute: one exact result, one
                     ;; rounding, the same flags (FFLAGS-SWAPPED)
                     (list "a sum's word, its operands swapped"
                           '(fflags fadd :f64 :rne (:reg a) (:reg b))
                           '(fflags fadd :f64 :rne (:reg b) (:reg a)))
                     (list "a product's word, its operands swapped"
                           '(fflags fmul :f64 :rne (:reg a) (:reg b))
                           '(fflags fmul :f64 :rne (:reg b) (:reg a)))
                     (list "a fused multiply-add's word, its factors swapped"
                           '(fflags ffma :f64 :rne (:reg a) (:reg b) (:reg c))
                           '(fflags ffma :f64 :rne (:reg b) (:reg a) (:reg c)))
                     ;; a guest's test of one flag is read through its exact spelling (fexact.lisp), a flag
                     ;; tile's word as the application: each flag of the word is its spelling where the
                     ;; question spells it (FFLAGS-NOTE-SPELLING), and both sides are one flag
                     (list "a fused multiply-add's overflow test, as its word's bit"
                           '(if (/= (logand (fflags ffma :f64 :rne (:reg a) (:reg b) (:reg c) :tiny :before) 4) 0) 1 0)
                           '(logand (ash (fflags ffma :f64 :rne (:reg a) (:reg b) (:reg c)) -2) 1))
                     (list "a fused multiply-add's invalid test, as its word's bit"
                           '(if (/= (logand (fflags ffma :f64 :rne (:reg a) (:reg b) (:reg c) :tiny :before) 1) 0) 1 0)
                           '(logand (fflags ffma :f64 :rne (:reg a) (:reg b) (:reg c)) 1))
                     (list "a product's inexact test, as its word's bit, the operands swapped"
                           '(if (/= (logand (fflags fmul :f64 :rne (:reg a) (:reg b)) 16) 0) 1 0)
                           '(logand (ash (fflags fmul :f64 :rne (:reg b) (:reg a)) -4) 1))
                     (list "a sum's overflow test, as another sum's bit (false)"
                           '(if (/= (logand (fflags fadd :f64 :rne (:reg a) (:reg b)) 4) 0) 1 0)
                           '(logand (ash (fflags fadd :f64 :rne (:reg a) (:reg c)) -2) 1))))
      (format t "~A: ~(~A~)~%" (first q) (first (prove-same (second q) (third q)))))
    (let ((*tile-source* (lambda () tiles)))
      (dolist (op '((fadd :f64 :rne a b) (fsub :f64 :rne a b) (fmul :f64 :rne a b) (fdiv :f64 :rne a b) (fsqrt :f64 :rne a)
                    (ffma :f64 :rne a b c) (fadd :f32 :rne (wrap 32 a) (wrap 32 b)) (fsqrt :f32 :rne (wrap 32 a))))
        (let ((args (mapcar (lambda (x) (subst '(:reg a) 'a (subst '(:reg b) 'b (subst '(:reg c) 'c x)))) (nthcdr 3 op))))
          (dolist (tiny '(:after :before))
            (let* ((g `(fflags ,@(subseq op 0 3) ,@args :tiny ,tiny))
                   (alt (first (fp-flag-word-alternatives g))))
              (format t "~(~A ~A~) tiny ~(~A~): ~A~%" (first op) (second op) tiny
                      (cond ((null alt) "no flag tile")
                            (t (format nil "~:[the tile's five flags~;the tile's four flags and the guest's underflow test~], ~(~A~)"
                                       (let ((z (car (last alt)))) (and (consp z) (eq (car z) 'if)))
                                       (first (if (eq tiny :after)
                                                  (prove-same g alt)
                                                  (prove-same `(logand ,g 23) `(logand ,alt 23)))))))))))))))

;; A host with no directed rounding (x86's scalar float tiles and flag tiles without the forms of {rd-sae},
;; {ru-sae} and {rz-sae}, as x86-64-v3 has them): a choice from directed results derived from the tiles to
;; nearest (HOST-DIRECTED-INST, below), and the guest's
;; underflow test before rounding from the result, its flag tile's inexact and, for a product or a quotient,
;; a residual (src/isel/fpflags.lisp's FP-FLAG-RESIDUAL-ALTERNATIVES), proved; then the whole flags word with
;; it, against the guest's
(let* ((directed '(:rup :rdn :rtz :rna))
       (tiles (remove-if (lambda (tl)
                           (labels ((has (x) (cond ((member x directed) t)
                                                   ((consp x) (or (has (car x)) (has (cdr x))))
                                                   (t nil))))
                             (has (getf tl :body))))
                         (append (x86-scalar-gpr-tiles) (x86-flag-tiles))))
       (*tile-source* (lambda () tiles))
       (*print-pretty* nil))
  (dolist (op '((fadd :f64 :rne a b) (fsub :f64 :rne a b) (fmul :f64 :rne a b) (fdiv :f64 :rne a b) (fsqrt :f64 :rne a)
                (fadd :f32 :rne (wrap 32 a) (wrap 32 b)) (fmul :f32 :rne (wrap 32 a) (wrap 32 b))
                (fdiv :f32 :rne (wrap 32 a) (wrap 32 b)) (fsqrt :f32 :rne (wrap 32 a))))
    (let* ((args (mapcar (lambda (x) (subst '(:reg a) 'a (subst '(:reg b) 'b x))) (nthcdr 3 op)))
           (g `(fflags ,@(subseq op 0 3) ,@args :tiny :before))
           (test `(if (/= (logand ,g 8) 0) 8 0))
           (alt (first (fp-flag-residual-alternatives test)))
           (word (first (fp-flag-word-alternatives g))))
      (format t "~(~A ~A~) underflow, no EVEX rounding: ~:[a~;no~] choice from directed results, ~A~%" (first op) (second op)
              (null (fp-flag-alternatives test))
              (if (null alt)
                  "no choice"
                  (format nil "from the result~:[~; and a residual~]: ~(~A~), the word ~(~A~)"
                          (labels ((fma-p (x) (and (consp x) (or (eq (car x) 'ffma) (fma-p (car x)) (fma-p (cdr x)))))) (fma-p alt)) (first (prove-same test alt))
                          (first (prove-same g (subst alt test word :test #'equal))))))))
  ;; a wrong plan is not proved: a product's choice without its clause at the least normal (the prover's
  ;; model differs; its counterexample, a product at the least normal, is not one a run of samples finds)
  (let* ((test '(if (/= (logand (fflags fmul :f64 :rne (:reg a) (:reg b) :tiny :before) 8) 0) 8 0))
         (wrong (first (fp-flag-residual-alternatives test :edge nil)))
         (r (first (prove-same test wrong))))
    (format t "fmul f64 underflow without the clause at the least normal: ~:[not proved~;proved~], ~(~A~)~%"
            (eq r :proved) r)))

;; A directed result on a host with no directed rounding (fpflags.lisp's HOST-DIRECTED-INST): from the tiles to
;; nearest left when the {rz-sae}, {ru-sae} and {rd-sae} forms are taken away, proved equal to that EVEX form's
;; own tile body (its NaN rule and indefinite NaN included), each operation, format and mode
(let* ((directed '(:rup :rdn :rtz :rna))
       (all (append (x86-scalar-gpr-tiles) (x86-flag-tiles)))
       (near (remove-if (lambda (tl)
                          (labels ((has (x) (cond ((member x directed) t)
                                                  ((consp x) (or (has (car x)) (has (cdr x))))
                                                  (t nil))))
                            (has (getf tl :body))))
                        all))
       (*print-pretty* nil))
  (dolist (fmt '(:f64 :f32))
    (dolist (o '(fadd fsub fmul fdiv fsqrt))
      (format t "~(~A ~A~) from the tiles to nearest:" o fmt)
      (dolist (rm '(:rtz :rup :rdn))
        (let* ((args (if (eq fmt :f32) '((wrap 32 (:reg a)) (wrap 32 (:reg b))) '((:reg a) (:reg b))))
               (form (list* o fmt rm (if (eq o 'fsqrt) (list (first args)) args)))
               (evex (let ((*tile-source* (lambda () all))) (values (host-exact-fmt-inst form))))
               (derived (let ((*tile-source* (lambda () near))) (values (host-exact-fmt-inst form)))))
          (format t " ~(~A~) ~(~A~)" rm
                  (cond ((null evex) "no EVEX tile") ((null derived) "none")
                        (t (first (prove-same evex derived)))))))
      (terpri))))

;; Packed 128-bit vector flag tiles (4x f32, 2x f64, fused 4x f32 ffma, :tiny :before, A64 FMLA
;; NaN-arm, wrap-32 width guard): proved equal at :reg-width 128 so all 128 bits are symbolic, while
;; partial 64-bit 2x f32 (2S), 1x f64, and :f16 are refused so upper garbage lanes never poison MXCSR.
(let ((*tile-source* #'x86-vec-flag-tiles)
      (*print-pretty* nil))
  (dolist (item
           (list (list "vec 4x f32 fadd"
                       '(logior (fflags fadd :f32 :rne (wrap 32 (:reg a)) (wrap 32 (:reg b)))
                                (fflags fadd :f32 :rne (wrap 32 (ash (:reg a) -32)) (wrap 32 (ash (:reg b) -32)))
                                (fflags fadd :f32 :rne (wrap 32 (ash (:reg a) -64)) (wrap 32 (ash (:reg b) -64)))
                                (fflags fadd :f32 :rne (ash (:reg a) -96) (ash (:reg b) -96))))
                 (list "vec 2x f64 fmul"
                       '(logior (fflags fmul :f64 :rne (wrap 64 (:reg a)) (wrap 64 (:reg b)))
                                (fflags fmul :f64 :rne (ash (:reg a) -64) (ash (:reg b) -64))))
                 (list "vec 4x f32 ffma"
                       '(logior (fflags ffma :f32 :rne (wrap 32 (:reg a)) (wrap 32 (:reg b)) (wrap 32 (:reg c)))
                                (fflags ffma :f32 :rne (wrap 32 (ash (:reg a) -32)) (wrap 32 (ash (:reg b) -32)) (wrap 32 (ash (:reg c) -32)))
                                (fflags ffma :f32 :rne (wrap 32 (ash (:reg a) -64)) (wrap 32 (ash (:reg b) -64)) (wrap 32 (ash (:reg c) -64)))
                                (fflags ffma :f32 :rne (ash (:reg a) -96) (ash (:reg b) -96) (ash (:reg c) -96))))
                 (list "vec 4x f32 fadd :tiny :before"
                       '(logior (fflags fadd :f32 :rne (wrap 32 (:reg a)) (wrap 32 (:reg b)) :tiny :before)
                                (fflags fadd :f32 :rne (wrap 32 (ash (:reg a) -32)) (wrap 32 (ash (:reg b) -32)) :tiny :before)
                                (fflags fadd :f32 :rne (wrap 32 (ash (:reg a) -64)) (wrap 32 (ash (:reg b) -64)) :tiny :before)
                                (fflags fadd :f32 :rne (ash (:reg a) -96) (ash (:reg b) -96) :tiny :before))
                       :before)
                 (list "vec 4x f32 ffma a64 nan-arm"
                       '(logior (if (or (fnan-p :f32 (wrap 32 (:reg a))) (fnan-p :f32 (wrap 32 (:reg b))) (fnan-p :f32 (wrap 32 (:reg c))))
                                    (if (and (fnan-p :f32 (wrap 32 (:reg c))) (not (fsnan-p :f32 (wrap 32 (:reg c))))
                                             (or (and (finf-p :f32 (wrap 32 (:reg a))) (fzero-p :f32 (wrap 32 (:reg b))))
                                                 (and (fzero-p :f32 (wrap 32 (:reg a))) (finf-p :f32 (wrap 32 (:reg b))))))
                                        1
                                        (if (fsnan-p :f32 (if (fsnan-p :f32 (wrap 32 (:reg c))) (wrap 32 (:reg c))
                                                              (if (fsnan-p :f32 (wrap 32 (:reg a))) (wrap 32 (:reg a)) (wrap 32 (:reg b)))))
                                            1 0))
                                    (fflags ffma :f32 :rne (wrap 32 (:reg a)) (wrap 32 (:reg b)) (wrap 32 (:reg c))))
                                (fflags ffma :f32 :rne (wrap 32 (ash (:reg a) -32)) (wrap 32 (ash (:reg b) -32)) (wrap 32 (ash (:reg c) -32)))
                                (fflags ffma :f32 :rne (wrap 32 (ash (:reg a) -64)) (wrap 32 (ash (:reg b) -64)) (wrap 32 (ash (:reg c) -64)))
                                (fflags ffma :f32 :rne (ash (:reg a) -96) (ash (:reg b) -96) (ash (:reg c) -96))))))
    (let* ((g (second item))
           (alt (first (fp-flag-word-alternatives g))))
      (format t "~A: ~:[no tile~;~A~]~%" (first item) alt
              (and alt (if (eq (third item) :before)
                           (format nil "~A, uf-terms ~(~A~)"
                                   (string-downcase (symbol-name (first (prove-same g alt :reg-width 128))))
                                   (let ((z (car (last alt)))) (and (consp z) (eq (car z) 'if))))
                           (string-downcase (symbol-name (first (prove-same g alt :reg-width 128)))))))))
  (let* ((w32-ok '(logior (wrap 32 (logior (fflags fadd :f32 :rne (wrap 32 (:reg a)) (wrap 32 (:reg b)))
                                           (fflags fadd :f32 :rne (wrap 32 (ash (:reg a) -32)) (wrap 32 (ash (:reg b) -32)))))
                          (fflags fadd :f32 :rne (wrap 32 (ash (:reg a) -64)) (wrap 32 (ash (:reg b) -64)))
                          (fflags fadd :f32 :rne (ash (:reg a) -96) (ash (:reg b) -96))))
         (w32-wide '(logior (wrap 32 (logior (:reg d)
                                             (fflags fadd :f32 :rne (wrap 32 (:reg a)) (wrap 32 (:reg b)))
                                             (fflags fadd :f32 :rne (wrap 32 (ash (:reg a) -32)) (wrap 32 (ash (:reg b) -32)))))
                            (fflags fadd :f32 :rne (wrap 32 (ash (:reg a) -64)) (wrap 32 (ash (:reg b) -64)))
                            (fflags fadd :f32 :rne (ash (:reg a) -96) (ash (:reg b) -96))))
         (half '(logior (fflags fadd :f32 :rne (wrap 32 (:reg a)) (wrap 32 (:reg b)))
                        (fflags fadd :f32 :rne (wrap 32 (ash (:reg a) -32)) (wrap 32 (ash (:reg b) -32)))))
         (one-f64 '(logior 0 (fflags fmul :f64 :rne (wrap 64 (:reg a)) (wrap 64 (:reg b)))))
         (half-f16 '(logior (fflags fadd :f16 :rne (wrap 16 (:reg a)) (wrap 16 (:reg b)))
                            (fflags fadd :f16 :rne (wrap 16 (ash (:reg a) -16)) (wrap 16 (ash (:reg b) -16))))))
    (format t "vec wrap-32 (uwidth<=32): ~A~%"
            (let ((alt (first (fp-vec-flag-word-alternatives w32-ok))))
              (if alt (string-downcase (symbol-name (first (prove-same w32-ok alt :reg-width 128)))) "no tile")))
    (format t "vec wrap-32 (uwidth>32) refused: ~(~A~)~%" (null (fp-vec-flag-word-alternatives w32-wide)))
    (format t "vec 2x f32 (64-bit) refused: ~(~A~)~%" (null (fp-vec-flag-word-alternatives half)))
    (format t "vec 1x f64 refused: ~(~A~)~%" (null (fp-vec-flag-word-alternatives one-f64)))
    (format t "vec :f16 refused: ~(~A~)~%" (null (fp-vec-flag-word-alternatives half-f16)))
    (format t "ext80 fcvt refused: ~(~A~)~%" (null (fflags-parts '(fflags fcvt :f64 :ext80 :rne (:reg a)))))))
