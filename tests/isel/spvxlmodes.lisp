;;;; spvxlmodes.lisp - float control capability/mode emission gated by :device-modes (xspe#768).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(define-spv-translator spvxlm-nan :isa isa.sm53::sm53
  :hosts (:spv-float-flush-any :spv-float-any)
  :device-modes (:nan-preserve)
  :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.sm53::exit isa.sm53::fadd-r isa.sm53::fmul-i))

(define-spv-translator spvxlm-none :isa isa.sm53::sm53
  :hosts (:spv-float-flush-any :spv-float-any)
  :device-modes ()
  :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.sm53::exit isa.sm53::fadd-r))

(define-spv-translator spvxlm-all :isa isa.sm53::sm53
  :hosts (:spv-float-flush-any :spv-float-any)
  :device-modes (:nan-preserve :denorm-preserve :denorm-flush)
  :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.sm53::exit isa.sm53::fadd-r isa.sm53::i2f-r isa.sm53::bfi-i isa.sm53::fmul-i))

(define-spv-translator spvxlm-exact :isa isa.sm53::sm53
  :hosts (:spv-float-flush :spv-float)
  :device-modes (:nan-preserve)
  :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
  :io (:handles isa.sm53::th)
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.sm53::exit isa.sm53::fadd-r isa.sm53::txq))

(define-spv-translator spvxlm-texq :isa isa.sm53::sm53
  :hosts (:spv-float-flush-any :spv-float-any)
  :device-modes (:nan-preserve :denorm-preserve :denorm-flush)
  :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
  :combine isa.sm53::*sm53-modifier-sets*
  :io (:handles isa.sm53::th)
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.sm53::exit isa.sm53::fadd-r isa.sm53::f2i-r isa.sm53::txq isa.sm53::tex))

(defun spvxlm-ext-name (words at len)
  "decode the null-terminated OpExtension string starting at AT+1"
  (let ((chars nil))
    (loop for k from 1 below len
          for w = (aref words (+ at k))
          do (dotimes (b 4)
               (let ((byte (ldb (byte 8 (* 8 b)) w)))
                 (if (= byte 0)
                     (return-from spvxlm-ext-name (coerce (nreverse chars) 'string))
                     (push (code-char byte) chars)))))
    (coerce (nreverse chars) 'string)))

(defun spvxlm-scan (words n)
  "collect float-control caps, execution modes, and whether SPV_KHR_float_controls is declared"
  (let ((caps nil) (modes nil) (ext 0))
    (loop with at = 5 while (< at n)
          for w = (aref words at)
          for len = (ash w -16)
          for op = (logand w #xFFFF)
          do (cond ((= op 17) ; OpCapability
                    (case (aref words (+ at 1))
                      (4466 (push 'nan caps))
                      (4464 (push 'denorm-preserve caps))
                      (4465 (push 'denorm-flush caps))))
                   ((= op 16) ; OpExecutionMode
                    (case (aref words (+ at 2))
                      (4461 (push 'nan modes))
                      (4459 (push 'denorm-preserve modes))
                      (4460 (push 'denorm-flush modes))))
                   ((= op 10) ; OpExtension
                    (when (string= (spvxlm-ext-name words at len) "SPV_KHR_float_controls")
                      (setq ext 1))))
             (incf at len))
    (values (nreverse caps) (nreverse modes) ext)))

(defun spvxlm-run-one (label tag n why modes-missing floats words)
  (if (= n 0)
      (format t "~A ~A: ok 0 why ~D~%" label tag why)
      (multiple-value-bind (caps modes ext) (spvxlm-scan words n)
        (format t "~A ~A: ok 1 modes-missing ~D floats ~D caps ~S modes ~S ext ~D~%"
                label tag modes-missing floats caps modes ext))))

(let ((prog-ftz (isa.sm53::sm53-program '((isa.sm53::fadd-r :rd 4 :ra 1 :rb 2 :ftz 1) (isa.sm53::exit))))
      (prog-preserve (isa.sm53::sm53-program '((isa.sm53::fadd-r :rd 4 :ra 1 :rb 2) (isa.sm53::exit)))))
  (dolist (spec `(("nan-only"
                   ,(lambda (p tag)
                      (let ((x (make-spvxlm-nan-xl)))
                        (loop for w across p for i from 0 do (setf (aref (spvxlm-nan-code x) i) w))
                        (let ((n (spvxlm-nan-translate x (length p) 0 0)))
                          (spvxlm-run-one "nan-only" tag n (spvxlm-nan-why x)
                                          (spvxlm-nan-modes-missing x) (spvxlm-nan-floats x) (spvxlm-nan-words x))))))
                  ("none"
                   ,(lambda (p tag)
                      (let ((x (make-spvxlm-none-xl)))
                        (loop for w across p for i from 0 do (setf (aref (spvxlm-none-code x) i) w))
                        (let ((n (spvxlm-none-translate x (length p) 0 0)))
                          (spvxlm-run-one "none" tag n (spvxlm-none-why x)
                                          (spvxlm-none-modes-missing x) (spvxlm-none-floats x) (spvxlm-none-words x))))))
                  ("all"
                   ,(lambda (p tag)
                      (let ((x (make-spvxlm-all-xl)))
                        (loop for w across p for i from 0 do (setf (aref (spvxlm-all-code x) i) w))
                        (let ((n (spvxlm-all-translate x (length p) 0 0)))
                          (spvxlm-run-one "all" tag n (spvxlm-all-why x)
                                          (spvxlm-all-modes-missing x) (spvxlm-all-floats x) (spvxlm-all-words x))))))
                  ("exact"
                   ,(lambda (p tag)
                      (let ((x (make-spvxlm-exact-xl)))
                        (loop for w across p for i from 0 do (setf (aref (spvxlm-exact-code x) i) w))
                        (let ((n (spvxlm-exact-translate x (length p) 0 0)))
                          (spvxlm-run-one "exact" tag n (spvxlm-exact-why x)
                                          (spvxlm-exact-modes-missing x) (spvxlm-exact-floats x) (spvxlm-exact-words x))))))))
    (funcall (second spec) prog-ftz "ftz")
    (funcall (second spec) prog-preserve "preserve")))

;; Sub-32-bit signed I2F (S8/S16 -> F32), immediate BFI_I with offset+width < 32, and :spv-scalar texture tiles.
(let ((prog-i2f-s8 (isa.sm53::sm53-program '((isa.sm53::i2f-r :rd 0 :rb 3 :signed 1 :src-fmt 0 :dst-fmt 2 :rnd 0)
                                              (isa.sm53::exit))))
      (prog-i2f-s16 (isa.sm53::sm53-program '((isa.sm53::i2f-r :rd 0 :rb 3 :signed 1 :src-fmt 1 :dst-fmt 2 :rnd 0)
                                               (isa.sm53::exit))))
      (prog-bfi-i (isa.sm53::sm53-program '((isa.sm53::bfi-i :rd 0 :ra 7 :rc 6 :imm #x0808 :imm-sign 0 :cc 0)
                                             (isa.sm53::exit))))
      (prog-txq (isa.sm53::sm53-program '((isa.sm53::txq :rd 0 :ra 1 :query 1 :mask 1 :offset 0)
                                           (isa.sm53::exit)))))
  (dolist (pair (list (cons "i2f-s8" prog-i2f-s8) (cons "i2f-s16" prog-i2f-s16) (cons "bfi-i" prog-bfi-i)))
    (let ((x (make-spvxlm-all-xl)))
      (loop for w across (cdr pair) for i from 0 do (setf (aref (spvxlm-all-code x) i) w))
      (let ((n (spvxlm-all-translate x (length (cdr pair)) 0 0)))
        (format t "all ~A: ok ~D why ~D~%" (car pair) (if (> n 0) 1 0) (spvxlm-all-why x)))))
  (let ((x (make-spvxlm-exact-xl)))
    (setf (spvxlm-exact-unit-count x) 4)
    (loop for w across prog-txq for i from 0 do (setf (aref (spvxlm-exact-code x) i) w))
    (let ((n (spvxlm-exact-translate x (length prog-txq) 0 0)))
      (format t "exact txq: ok ~D why ~D~%" (if (> n 0) 1 0) (spvxlm-exact-why x)))))

;; Mutable guest word arrays (*sm53-cb*): not a constant table, 32-bit elements under ctil,
;; and narrower (31-bit, fabs) wraps preserved while 32-bit wraps prove redundant.
(let ((*uwidth-leaf* (guest-uwidth-leaf-for 'isa.sm53::sm53))
      (a 'isa.sm53::*sm53-cb*))
  (format t "cb array: width ~D, const ~(~A~), wrap31 kept ~(~A~), wrap31=word ~(~A~), wrap32=word ~(~A~)~%"
          (word-array-width a)
          (not (null (table-constant a)))
          (equal (simp `(wrap 31 (aref ,a (:reg a))))
                 `(wrap 31 (aref ,a (:reg a))))
          (car (prove-same `(wrap 31 (aref ,a (:reg a))) `(aref ,a (:reg a))))
          (car (prove-same `(wrap 32 (aref ,a (:reg a))) `(aref ,a (:reg a))))))

;; Software FTZ fallback when :denorm :flush host lacks :denorm-flush device mode.
(defun spvxlm-flush-counts (words n)
  "Count OpULessThan and OpSelect instructions emitted in WORDS[0..N)."
  (let ((uless 0) (sel 0))
    (loop with at = 5 while (< at n)
          for w = (aref words at)
          for len = (ash w -16)
          for op = (logand w #xFFFF)
          do (cond ((= op (isa.spirv::spv-opcode isa.spirv::OpULessThan)) (incf uless))
                   ((= op (isa.spirv::spv-opcode isa.spirv::OpSelect)) (incf sel)))
             (incf at len))
    (values uless sel)))

(defun spvxlm-check-flush (label tag n why fm words)
  (multiple-value-bind (uless sel) (spvxlm-flush-counts words n)
    (format t "~A ~A: ok ~D why ~D flush-missing ~D uless ~D sel ~D~%"
            label tag (if (> n 0) 1 0) (if (> n 0) 0 why) fm uless sel)))

(let ((prog-ftz (isa.sm53::sm53-program '((isa.sm53::fadd-r :rd 4 :ra 1 :rb 2 :ftz 1) (isa.sm53::exit))))
      (prog-preserve (isa.sm53::sm53-program '((isa.sm53::fadd-r :rd 4 :ra 1 :rb 2) (isa.sm53::exit))))
      (prog-chain (isa.sm53::sm53-program '((isa.sm53::fmul-i :rd 0 :ra 1 :imm 126976 :fmz 1)
                                            (isa.sm53::fmul-i :rd 0 :ra 0 :imm 126976 :fmz 1)
                                            (isa.sm53::fmul-i :rd 0 :ra 0 :imm 342016 :fmz 1)
                                            (isa.sm53::exit)))))
  (flet ((run-nan (p tag)
           (let ((x (make-spvxlm-nan-xl)))
             (loop for w across p for i from 0 do (setf (aref (spvxlm-nan-code x) i) w))
             (let ((n (spvxlm-nan-translate x (length p) 0 0)))
               (spvxlm-check-flush "nan-only-flush" tag n (spvxlm-nan-why x)
                                   (spvxlm-nan-flush-missing x) (spvxlm-nan-words x)))))
         (run-all (p tag)
           (let ((x (make-spvxlm-all-xl)))
             (loop for w across p for i from 0 do (setf (aref (spvxlm-all-code x) i) w))
             (let ((n (spvxlm-all-translate x (length p) 0 0)))
               (spvxlm-check-flush "all-flush" tag n (spvxlm-all-why x)
                                   (spvxlm-all-flush-missing x) (spvxlm-all-words x))))))
    (run-nan prog-ftz "ftz")
    (run-nan prog-preserve "preserve")
    (run-nan prog-chain "chain")
    (run-all prog-ftz "ftz")
    (run-all prog-chain "chain")))

;; TXQ before non-2D TEX triggers TXQ-RETRY pre-declaration, and :f32 rnd=3 F2I pairs with both ftz=0 and ftz=1.
(let ((prog-txq-retry (isa.sm53::sm53-program '((isa.sm53::txq :rd 0 :ra 1 :query 1 :offset 0 :mask 15)
                                                (isa.sm53::tex :rd 4 :ra 2 :rb 255 :offset 0 :ttype 2 :array 0 :mask 15)
                                                (isa.sm53::exit))))
      (prog-pres-f2i (isa.sm53::sm53-program '((isa.sm53::fadd-r :rd 4 :ra 1 :rb 2)
                                               (isa.sm53::f2i-r :rd 5 :rb 4 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 3)
                                               (isa.sm53::exit))))
      (prog-ftz-f2i (isa.sm53::sm53-program '((isa.sm53::fadd-r :rd 4 :ra 1 :rb 2 :ftz 1)
                                              (isa.sm53::f2i-r :rd 5 :rb 4 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 3)
                                              (isa.sm53::exit)))))
  (flet ((run-texq (tag prog)
           (let ((x (make-spvxlm-texq-xl)))
             (setf (spvxlm-texq-unit-count x) 4)
             (loop for w across prog for i from 0 do (setf (aref (spvxlm-texq-code x) i) w))
             (let ((n (spvxlm-texq-translate x (length prog) 0 0)))
               (format t "texq ~A: ok ~D env ~D why ~D~%" tag (if (> n 0) 1 0)
                       (spvxlm-texq-env x) (spvxlm-texq-why x))))))
    (run-texq "retry" prog-txq-retry)
    (run-texq "preserve-f2i" prog-pres-f2i)
    (run-texq "flush-f2i" prog-ftz-f2i)))
