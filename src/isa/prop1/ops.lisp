;;;; ops.lisp - DEFPROP1-OP and DEFPROP1-ALIAS, the forms of gen/enc.lisp: a decode row and its common body.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (defprop1-op NAME PATTERN :syntax :z :c :written :clocks :note) is a row
;;;; of the Master Table as gen/enc.lisp gives it. Its DEFINSN body, for each
;;;; instruction ([P1MAN] p.239 to p.246, "effects" and "conditions"):
;;;;
;;;;   1. CON: the instruction runs when bit (2C + Z) of CON is set (the 16
;;;;      conditions of [P1MAN] table 3-3); else it is a NOP of 4 clocks;
;;;;   2. SV: S itself when I = 1, else the register S as a source (a special
;;;;      register's own value); DV: the register D, its shadow;
;;;;   3. the row's semantics (sem.lisp) gives RESULT, Z and C: WZ writes Z, WC
;;;;      writes C, and WR writes RESULT into D after the next fetch (the
;;;;      step, exec.lisp);
;;;;   4. the clocks: 4; "4 or 8" is 4 when the jump is taken, else 8; "8..23"
;;;;      is 8 and the wait for the cog's hub window; "6+" is 6, and for
;;;;      WAITCNT at least 6 and until CNT = D (*our choice*: the instruction
;;;;      ends as CNT reaches D); "4+" (WAITVID) 4, as the video generator
;;;;      takes it at once here.
;;;;
;;;; A field that the pattern fixes (R of RDBYTE .. WRLONG, I of the hub
;;;; operations) is the constant there.

(in-package :isa.prop1)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct (prop1-op (:conc-name prop1-op-)) name pattern syntax z c written clocks note)
  (defvar *prop1-ops* nil "every row, the last defined first")
  (defvar *prop1-aliases* nil "(name op r i syntax) for each alias")
  (defun prop1-ops () (reverse *prop1-ops*))
  (defun prop1-aliases () (reverse *prop1-aliases*))

  (defun prop1-pattern-bit (pattern k)
    "the field name or the constant of token K (1 Z, 2 C, 3 R, 4 I) of PATTERN"
    (let ((tok (nth k (let ((out nil) (s 0))
                        (loop for j from 0 to (length pattern)
                              do (when (or (= j (length pattern)) (char= (char pattern j) #\Space))
                                   (push (subseq pattern s j) out) (setq s (1+ j))))
                        (nreverse out)))))
      (cond ((position #\: tok) (intern (string-upcase (subseq tok 0 (position #\: tok))) :isa.prop1))
            ((string= tok "1") 1)
            (t 0)))))

(defmacro defprop1-op (name pattern &key syntax z c written clocks note)
  (let* ((nop (char= (char pattern 0) #\-))
         (sem (or (cdr (assoc name *prop1-sem*)) (error "PROP1: no semantics for ~S (sem.lisp)" name)))
         (zb (prop1-pattern-bit pattern 1)) (cb (prop1-pattern-bit pattern 2))
         (rb (prop1-pattern-bit pattern 3)) (ib (prop1-pattern-bit pattern 4))
         ;; a hub operation's fixed S[2:0] (the last token), or the field S
         (sfix (unless (or nop (search "s:9" pattern)) (parse-integer pattern :start (- (length pattern) 3) :radix 2)))
         (clk (cond ((string= clocks "4") 4)
                    ((string= clocks "4 or 8") '(if (= (prop1-taken cpu) 1) 4 8))
                    ((string= clocks "8..23") '(+ 8 (logand (- (* 2 (prop1-cogid cpu)) (prop1-cnt cpu)) 15)))
                    ((string= clocks "6+")
                     (if (eq name 'waitcnt) '(wrap 32 (+ 6 (logand (- dv (prop1-cnt cpu) 6) #xFFFFFFFF))) 6))
                    ((string= clocks "4+") 4)
                    (t (error "PROP1: the clocks ~S of ~S" clocks name)))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *prop1-ops* (cons (make-prop1-op :name ',name :pattern ,pattern :syntax ,syntax :z ,z :c ,c
                                                :written ,written :clocks ,clocks :note ,note)
                                 (remove ',name *prop1-ops* :key #'prop1-op-name))))
       (definsn prop1 ,name ,pattern
         (:doc ,(format nil "~A ~A: Z ~A, C ~A, ~:[not written~;written~], ~A clocks" name syntax z c written clocks))
         ,(if nop
              '(set-reg clocks 4)
              `(progn
                 (set-reg clocks 4)
                 (when (or (= con 15)
                           (= (logand (ash con (- (+ (* 2 (reg cf)) (reg zf)))) 1) 1))
                   (let* ((zf (reg zf)) (cf (reg cf))
                          (sv ,(or sfix `(if (= ,ib 1) s (if (< s #x1F0) (reg ram s) (prop1-special cpu s)))))
                          (dv (reg ram d)))
                     (declare (type (unsigned-byte 8) zf cf) (type (unsigned-byte 32) sv dv))
                     (multiple-value-bind (res zn cn) ,sem
                       (set-reg clocks ,clk)
                       (when (= ,zb 1) (set-reg zf zn))
                       (when (= ,cb 1) (set-reg cf cn))
                       (when (= ,rb 1)
                         (set-reg wben 1) (set-reg wbaddr d) (set-reg wbval res)))))))))))

(defmacro defprop1-alias (name op &key syntax r i)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *prop1-aliases* (cons (list ',name ',op ,r ,i ,syntax)
                                 (remove ',name *prop1-aliases* :key #'first)))))
