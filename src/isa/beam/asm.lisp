;;;; asm.lisp - Lisp-form Erlang BEAM assembler and memory seeder.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun beam-asm-field (val w)
    (ldb (byte w 0) val))

  (defun beam-encode-word (model form labels base-addr)
    (declare (ignore base-addr))
    (let* ((m (first form))
           (o (beam-op m))
           (fs (beam-op-fields o))
           (ops (rest form))
           (plist nil))
      (unless (= (length fs) (length ops))
        (error "beam-assemble: ~(~A~) expects ~D args ~S, got ~S" m (length fs) fs ops))
      (loop for f in fs for v in ops
            for val = (cond
                        ((and (eq f 'imm32) (eq v :nil)) +term-nil+)
                        ((and (eq f 'imm32) (symbolp v))
                         (or (cdr (assoc v labels)) (error "beam-assemble: unknown label ~S" v)))
                        ((and (eq f 'imm32) (consp v) (eq (first v) :small))
                         (ldb (byte 32 0) (logior (ash (second v) 4) +tag-small+)))
                        ((and (eq f 'imm32) (consp v) (eq (first v) :atom))
                         (ldb (byte 32 0) (logior (ash (second v) 6) +tag-atom+)))
                        (t v))
            do (setq plist (list* (intern (symbol-name f) :keyword)
                                  (beam-asm-field val (if (eq f 'imm32) 32 8))
                                  plist)))
      (apply #'isa-encode (beam-model-isa model) (beam-op-mnemonic o) plist)))

  (defun beam-assemble (model code &optional (base-addr #x1000))
    "Assemble CODE (symbol labels and 64-bit BEAM forms) at BASE-ADDR; return list of u64 words."
    (let ((labels nil) (at base-addr) (words nil))
      (dolist (x code)
        (if (symbolp x)
            (push (cons x at) labels)
            (incf at 8)))
      (setq at base-addr)
      (dolist (x code (values (nreverse words) labels))
        (unless (symbolp x)
          (push (beam-encode-word model x labels at) words)
          (incf at 8))))))

(defun beam-seed-code (base-addr words)
  "Write 64-bit BEAM instructions WORDS into little-endian memory at BASE-ADDR."
  (declare (type (unsigned-byte 32) base-addr))
  (with-isa (beam)
    (let ((i 0))
      (declare (type (unsigned-byte 32) i))
      (dolist (w words)
        (set-mem 64 (+ base-addr (* i 8)) w)
        (setq i (+ i 1)))))
  nil)
