;;;; spvxlmodes.lisp - float control capability/mode emission gated by :device-modes (xspe#768).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(define-spv-translator spvxlm-nan :isa isa.nvsass::sm53
  :hosts (:spv-float-flush-any :spv-float-any)
  :device-modes (:nan-preserve)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :io (:in isa.nvsass::ain :out isa.nvsass::aout)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::ald isa.nvsass::ast isa.nvsass::fadd-r isa.nvsass::fmul-i))

(define-spv-translator spvxlm-none :isa isa.nvsass::sm53
  :hosts (:spv-float-flush-any :spv-float-any)
  :device-modes ()
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::fadd-r))

(define-spv-translator spvxlm-all :isa isa.nvsass::sm53
  :hosts (:spv-float-flush-any :spv-float-any)
  :device-modes (:nan-preserve :denorm-preserve :denorm-flush)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :io (:in isa.nvsass::ain :out isa.nvsass::aout)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::ald isa.nvsass::ast isa.nvsass::fadd-r isa.nvsass::i2f-r isa.nvsass::bfi-i isa.nvsass::fmul-i))

(define-spv-translator spvxlm-exact :isa isa.nvsass::sm53
  :hosts (:spv-float-flush :spv-float)
  :device-modes (:nan-preserve)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :io (:handles isa.nvsass::th)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::fadd-r isa.nvsass::txq))

(define-spv-translator spvxlm-texq :isa isa.nvsass::sm53
  :hosts (:spv-float-flush-any :spv-float-any)
  :device-modes (:nan-preserve :denorm-preserve :denorm-flush)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:handles isa.nvsass::th)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::fadd-r isa.nvsass::f2i-r isa.nvsass::txq isa.nvsass::tex))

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

(let ((prog-ftz (isa.nvsass::sm53-program '((isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2 :ftz 1) (isa.nvsass::exit))))
      (prog-preserve (isa.nvsass::sm53-program '((isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2) (isa.nvsass::exit)))))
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
(let ((prog-i2f-s8 (isa.nvsass::sm53-program '((isa.nvsass::i2f-r :rd 0 :rb 3 :signed 1 :src-fmt 0 :dst-fmt 2 :rnd 0)
                                              (isa.nvsass::exit))))
      (prog-i2f-s16 (isa.nvsass::sm53-program '((isa.nvsass::i2f-r :rd 0 :rb 3 :signed 1 :src-fmt 1 :dst-fmt 2 :rnd 0)
                                               (isa.nvsass::exit))))
      (prog-bfi-i (isa.nvsass::sm53-program '((isa.nvsass::bfi-i :rd 0 :ra 7 :rc 6 :imm #x0808 :imm-sign 0 :cc 0)
                                             (isa.nvsass::exit))))
      (prog-txq (isa.nvsass::sm53-program '((isa.nvsass::txq :rd 0 :ra 1 :query 1 :mask 1 :offset 0)
                                           (isa.nvsass::exit)))))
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
(let ((*uwidth-leaf* (guest-uwidth-leaf-for 'isa.nvsass::sm53))
      (a 'isa.nvsass::*sm53-cb*))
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

;; Live vertex inputs/outputs prevent pure-SSA DCE from eliminating the flushed float ops.
(let ((prog-ftz (isa.nvsass::sm53-program '((isa.nvsass::ald :rd 1 :ra 255 :offset #x80 :size 1 :rc 255)
                                            (isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2 :ftz 1)
                                            (isa.nvsass::ast :rd 4 :ra 255 :offset #x70 :size 0 :rc 255)
                                            (isa.nvsass::exit))))
      (prog-preserve (isa.nvsass::sm53-program '((isa.nvsass::ald :rd 1 :ra 255 :offset #x80 :size 1 :rc 255)
                                                 (isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2)
                                                 (isa.nvsass::ast :rd 4 :ra 255 :offset #x70 :size 0 :rc 255)
                                                 (isa.nvsass::exit))))
      (prog-chain (isa.nvsass::sm53-program '((isa.nvsass::ald :rd 1 :ra 255 :offset #x80 :size 0 :rc 255)
                                              (isa.nvsass::fmul-i :rd 0 :ra 1 :imm 126976 :fmz 1)
                                              (isa.nvsass::fmul-i :rd 0 :ra 0 :imm 126976 :fmz 1)
                                              (isa.nvsass::fmul-i :rd 0 :ra 0 :imm 342016 :fmz 1)
                                              (isa.nvsass::ast :rd 0 :ra 255 :offset #x70 :size 0 :rc 255)
                                              (isa.nvsass::exit)))))
  (labels ((setup-io (iface in-map out-word)
             (shade-iface-reset iface (gfx-code shade-stage vertex))
             (shade-iface-input iface 0 (gfx-code shade-slot attribute) 0 0)
             (shade-iface-output iface 0 (gfx-code shade-slot position) 0)
             (dotimes (c 4)
               (setf (aref in-map (+ 32 c)) (+ 1 c)
                     (aref out-word c) (+ 1 28 c))))
           (run-nan (p tag)
             (let ((x (make-spvxlm-nan-xl)))
               (setup-io (spvxlm-nan-iface x) (spvxlm-nan-in-map x) (spvxlm-nan-out-word x))
               (loop for w across p for i from 0 do (setf (aref (spvxlm-nan-code x) i) w))
               (let ((n (spvxlm-nan-translate x (length p) 0 0)))
                 (spvxlm-check-flush "nan-only-flush" tag n (spvxlm-nan-why x)
                                     (spvxlm-nan-flush-missing x) (spvxlm-nan-words x)))))
           (run-all (p tag)
             (let ((x (make-spvxlm-all-xl)))
               (setup-io (spvxlm-all-iface x) (spvxlm-all-in-map x) (spvxlm-all-out-word x))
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
(let ((prog-txq-retry (isa.nvsass::sm53-program '((isa.nvsass::txq :rd 0 :ra 1 :query 1 :offset 0 :mask 15)
                                                (isa.nvsass::tex :rd 4 :ra 2 :rb 255 :offset 0 :ttype 2 :array 0 :mask 15)
                                                (isa.nvsass::exit))))
      (prog-pres-f2i (isa.nvsass::sm53-program '((isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2)
                                               (isa.nvsass::f2i-r :rd 5 :rb 4 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 3)
                                               (isa.nvsass::exit))))
      (prog-ftz-f2i (isa.nvsass::sm53-program '((isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2 :ftz 1)
                                              (isa.nvsass::f2i-r :rd 5 :rb 4 :src-fmt 2 :dst-fmt 2 :signed 1 :rnd 3)
                                              (isa.nvsass::exit)))))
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

;; Under :any-nan (HLE), directed rounding on FMUL/FFMA relaxes to :rne even with modifiers,
;; and BFI-I (raw >= 32, 32-bit, cc) and BFI-R translate through shared SPV tiles.
(define-spv-translator spvxlm-hle :isa isa.nvsass::sm53
  :hosts (:spv-float-flush-any :spv-float-any)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:handles isa.nvsass::th)
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1))
  :names (isa.nvsass::exit isa.nvsass::fmul-r isa.nvsass::ffma-r isa.nvsass::ffma32i isa.nvsass::fadd-r
          isa.nvsass::fadd-i isa.nvsass::fset-r isa.nvsass::f2f-r isa.nvsass::f2i-r isa.nvsass::i2f-r
          isa.nvsass::i2i-r isa.nvsass::i2i-c isa.nvsass::isetp-i isa.nvsass::iset-i isa.nvsass::imnmx-i
          isa.nvsass::dadd-r isa.nvsass::mufu isa.nvsass::bfi-i isa.nvsass::bfi-r isa.nvsass::tex
          isa.nvsass::tlds isa.nvsass::tld))

(dolist (spec
         '(("fmul-r rz" ((isa.nvsass::fmul-r :rd 4 :ra 1 :rb 2 :rnd 3) (isa.nvsass::exit)))
           ("fmul-r rm+fmz" ((isa.nvsass::fmul-r :rd 4 :ra 1 :rb 2 :rnd 1 :fmz 1) (isa.nvsass::exit)))
           ("fmul-r rp+neg+sat" ((isa.nvsass::fmul-r :rd 4 :ra 1 :rb 2 :rnd 2 :neg-b 1 :sat 1) (isa.nvsass::exit)))
           ("ffma-r rz" ((isa.nvsass::ffma-r :rd 4 :ra 1 :rb 2 :rc 3 :rnd 3) (isa.nvsass::exit)))
           ("bfi-i 4@32" ((isa.nvsass::bfi-i :rd 4 :ra 1 :rc 2 :imm #x0420) (isa.nvsass::exit)))
           ("bfi-i 32@0+cc" ((isa.nvsass::bfi-i :rd 4 :ra 1 :rc 2 :imm #x2000 :cc 1) (isa.nvsass::exit)))
           ("bfi-r" ((isa.nvsass::bfi-r :rd 4 :ra 1 :rb 2 :rc 3) (isa.nvsass::exit)))
           ("i2f-r rm+signed" ((isa.nvsass::i2f-r :rd 4 :rb 1 :src-fmt 2 :dst-fmt 2 :rnd 1 :signed 1) (isa.nvsass::exit)))
           ("i2f-r abs+signed" ((isa.nvsass::i2f-r :rd 4 :rb 1 :src-fmt 2 :dst-fmt 2 :abs-b 1 :signed 1) (isa.nvsass::exit)))
           ("i2i-r rz+cc" ((isa.nvsass::i2i-r :rd 255 :rb 1 :src-size 2 :dst-size 2 :cc 1) (isa.nvsass::exit)))
           ("i2i-c rz+cc+signed" ((isa.nvsass::i2i-c :rd 255 :cbuf-bank 0 :cbuf-offset 4 :src-size 2 :dst-size 2 :src-signed 1 :dst-signed 1 :cc 1) (isa.nvsass::exit)))
           ("isetp-i signed ge" ((isa.nvsass::isetp-i :pred-d 0 :pred-dn 7 :ra 1 :imm 5 :cmp 6 :signed 1 :pred-s 7) (isa.nvsass::exit)))
           ("iset-i or+not-p" ((isa.nvsass::iset-i :rd 1 :ra 1 :imm 2 :cmp 5 :bop 1 :pred-s 6 :pred-s-not 1) (isa.nvsass::exit)))
           ("imnmx-i signed" ((isa.nvsass::imnmx-i :rd 4 :ra 1 :imm 3 :signed 1 :pred-s 7) (isa.nvsass::exit)))
           ("dadd-r rm" ((isa.nvsass::dadd-r :rd 4 :ra 0 :rb 2 :rnd 1) (isa.nvsass::exit)))
           ("fadd-r neg-a+sat" ((isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2 :neg-a 1 :sat 1) (isa.nvsass::exit)))
           ("fadd-r neg-a+sat+ftz" ((isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2 :neg-a 1 :sat 1 :ftz 1) (isa.nvsass::exit)))
           ("fadd-r neg-a+neg-b+sat+ftz" ((isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2 :neg-a 1 :neg-b 1 :sat 1 :ftz 1) (isa.nvsass::exit)))
           ("fadd-r abs-a+neg-a+neg-b+ftz" ((isa.nvsass::fadd-r :rd 4 :ra 1 :rb 2 :abs-a 1 :neg-a 1 :neg-b 1 :ftz 1) (isa.nvsass::exit)))
           ("fadd-i abs-a+neg-a+sat+ftz" ((isa.nvsass::fadd-i :rd 4 :ra 1 :imm #x3F800 :abs-a 1 :neg-a 1 :sat 1 :ftz 1) (isa.nvsass::exit)))
           ("fset-r ftz+bf" ((isa.nvsass::fset-r :rd 4 :ra 1 :rb 2 :ftz 1 :bf 1 :cmp 1) (isa.nvsass::exit)))
           ("fset-r ftz+bf+neg-a" ((isa.nvsass::fset-r :rd 4 :ra 1 :rb 2 :ftz 1 :bf 1 :neg-a 1 :cmp 1) (isa.nvsass::exit)))
           ("fset-r rz+ftz+cc" ((isa.nvsass::fset-r :rd 255 :ra 0 :rb 255 :ftz 1 :cc 1 :cmp 4 :pred-s 7) (isa.nvsass::exit)))
           ("ffma32i neg-a+sat" ((isa.nvsass::ffma32i :rd 4 :ra 1 :rc 2 :imm32 #x3F800000 :neg-a 1 :sat 1) (isa.nvsass::exit)))
           ("f2f-r f16+sat" ((isa.nvsass::f2f-r :rd 4 :rb 1 :src-fmt 2 :dst-fmt 1 :sat 1) (isa.nvsass::exit)))
           ("f2f-r f16->f16+sat" ((isa.nvsass::f2f-r :rd 4 :rb 1 :src-fmt 1 :dst-fmt 1 :sat 1) (isa.nvsass::exit)))
           ("f2f-r f16->f32 mods" ((isa.nvsass::f2f-r :rd 4 :rb 1 :src-fmt 1 :dst-fmt 2 :ftz 1 :abs-b 1 :neg-b 1) (isa.nvsass::exit)))
           ("f2f-r f16 hi+ftz" ((isa.nvsass::f2f-r :rd 4 :rb 1 :src-fmt 1 :dst-fmt 2 :half 1 :ftz 1) (isa.nvsass::exit)))
           ("f2f-r int-rnd+sat" ((isa.nvsass::f2f-r :rd 4 :rb 1 :src-fmt 2 :dst-fmt 2 :int-rnd 1 :sat 1) (isa.nvsass::exit)))
           ("f2i-r f16+mods" ((isa.nvsass::f2i-r :rd 4 :rb 1 :src-fmt 1 :dst-fmt 2 :signed 1 :ftz 1 :abs-b 1 :neg-b 1) (isa.nvsass::exit)))
           ("mufu rcp+abs+sat" ((isa.nvsass::mufu :rd 4 :ra 1 :fn 4 :abs-a 1 :sat 1) (isa.nvsass::exit)))
           ("tex 2d aoffi lod=3" ((isa.nvsass::tex :rd 0 :ra 0 :rb 4 :ttype 1 :lod 3 :aoffi 1 :mask 1 :offset 0) (isa.nvsass::exit)))
           ("tlds ttype=0 1d rb=rz" ((isa.nvsass::tlds :rd 0 :rd2 2 :ra 0 :rb 255 :ttype 0 :swz 4 :fp32 1 :offset 0) (isa.nvsass::exit)))
           ("tlds ttype=4 aoffi" ((isa.nvsass::tlds :rd 0 :rd2 2 :ra 0 :rb 2 :ttype 4 :swz 4 :fp32 1 :offset 0) (isa.nvsass::exit)))
           ("tlds ttype=6 2dms" ((isa.nvsass::tlds :rd 0 :rd2 2 :ra 0 :rb 2 :ttype 6 :swz 4 :fp32 1 :offset 0) (isa.nvsass::exit)))
           ("tlds ttype=12 lod+aoffi" ((isa.nvsass::tlds :rd 0 :rd2 2 :ra 0 :rb 2 :ttype 12 :swz 4 :fp32 1 :offset 0) (isa.nvsass::exit)))
           ("tld 2d aoffi+ms" ((isa.nvsass::tld :rd 0 :ra 0 :rb 2 :ttype 1 :aoffi 1 :ms 1 :mask 1 :offset 0) (isa.nvsass::exit)))))
  (let* ((x (make-spvxlm-hle-xl))
         (prog (isa.nvsass::sm53-program (second spec))))
    (setf (spvxlm-hle-stage x) 4
          (spvxlm-hle-unit-count x) 4)
    (loop for w across prog for i from 0 do (setf (aref (spvxlm-hle-code x) i) w))
    (let ((n (spvxlm-hle-translate x (length prog) 0 1)))
      (format t "hle ~A: ok ~D why ~D~%" (first spec) (if (> n 0) 1 0) (spvxlm-hle-why x)))))
