;;;; asm.lisp - Lisp-form .NET CIL assembler with label resolution and memory seeding.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-asm-length (x)
    "Encoded byte length of CIL instruction form X."
    (let ((m (first x)))
      (cond
        ((eq m 'switch) (+ 5 (* 4 (length (rest x)))))
        (t (cil-op-length (cil-op m))))))

  (defun cil-asm-label (v labels)
    (if (symbolp v)
        (or (cdr (assoc v labels)) (error "cil-assemble: unknown label ~S" v))
        v))

  (defun cil-asm-fit (name v w signed)
    (unless (and (integerp v)
                 (if signed
                     (<= (- (ash 1 (1- w))) v (1- (ash 1 w)))
                     (<= 0 v (1- (ash 1 w)))))
      (error "cil-assemble: ~A ~S does not fit ~:[unsigned~;signed~] ~D bits"
             name v signed w))
    (ldb (byte w 0) v))

  (defun cil-le-bytes (v nbytes)
    (loop for i below nbytes collect (ldb (byte 8 (* 8 i)) v)))

  (defun cil-asm-insn (model x at labels &optional tokens)
    (let* ((m (first x))
           (o (cil-op m))
           (ops (rest x)))
      (cond
        ((eq m 'switch)
         (let* ((n (length ops))
                (next-pc (+ at 5 (* 4 n))))
           (append (list #x45)
                   (cil-le-bytes n 4)
                   (loop for tgt in ops
                         for off = (- (cil-asm-label tgt labels) next-pc)
                         append (cil-le-bytes (cil-asm-fit 'switch off 32 t) 4)))))
        ((or (eq m 'ldc.i8) (eq m 'ldc.r8))
         (unless (= (length ops) 1) (error "cil-assemble: ~A takes 1 operand" m))
         (let ((v (cil-asm-fit m (first ops) 64 (eq m 'ldc.i8))))
           (cons (cil-op-opcode o) (cil-le-bytes v 8))))
        (t
         (let* ((fields (cil-word-operands o))
                (len (cil-op-length o))
                (next-pc (+ at len))
                (plist nil))
           (unless (= (length fields) (length ops))
             (error "cil-assemble: ~(~A~) expects ~D operand(s)" (cil-op-name o) (length fields)))
           (loop for (name w kind) in fields for v in ops
                 for raw = (case kind
                             (:branch (cil-asm-fit name (- (cil-asm-label v labels) next-pc) w t))
                             (:tok (cil-asm-fit name (if (symbolp v)
                                                         (or (cdr (assoc v tokens))
                                                             (error "cil-assemble: unknown token ~S" v))
                                                         v)
                                                w nil))
                             (:imm (cil-asm-fit name v w t))
                             (t (cil-asm-fit name v w nil)))
                 do (setq plist (list* (intern (symbol-name name) :keyword) raw plist)))
           (let ((word (apply #'isa-encode (cil-model-isa model) (cil-op-name o) plist)))
             (cil-le-bytes word len)))))))

  (defun cil-assemble (model code &optional tokens)
    "Assemble CODE (symbols as labels, lists as instructions) for MODEL; returns (values bytes labels)."
    (let ((labels nil) (at 0) (bytes nil))
      (dolist (x code)
        (if (symbolp x)
            (push (cons x at) labels)
            (incf at (cil-asm-length x))))
      (setq at 0)
      (dolist (x code (values (nreverse bytes) labels))
        (unless (symbolp x)
          (let ((b (cil-asm-insn model x at labels tokens)))
            (dolist (byte b) (push byte bytes))
            (incf at (length b))))))))

(defun cil-seed-method (mth-addr code-addr nlocals nargs max-stack ret-kind bytes)
  "Write method record at MTH-ADDR and store bytecode BYTES starting at CODE-ADDR."
  (declare (type (unsigned-byte 32) mth-addr code-addr nlocals nargs max-stack ret-kind))
  (with-isa (cil)
    (set-mem 32 (+ mth-addr +mth-code+) code-addr)
    (set-mem 32 (+ mth-addr +mth-nlocals+) nlocals)
    (set-mem 32 (+ mth-addr +mth-nargs+) nargs)
    (set-mem 32 (+ mth-addr +mth-max-stack+) max-stack)
    (set-mem 32 (+ mth-addr +mth-ret-kind+) ret-kind)
    (let ((i 0))
      (declare (type (unsigned-byte 32) i))
      (dolist (b bytes)
        (set-mem 8 (+ code-addr i) b)
        (setq i (+ i 1)))))
  nil)
