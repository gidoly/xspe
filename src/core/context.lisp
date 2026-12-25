;;;; context.lisp - ahead-of-time contextual facts (ISA semantics, ABI, OS) for generalized solvers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Generalized solvers (instruction selection, algebraic/non-2C rewrites, emit discovery,
;;;; symbolic regression, parameter fitting) run with ahead-of-time knowledge of the active
;;;; ISA, ABI, and operating system. This file derives those facts directly from the data
;;;; already declared in Lisp (DEFISA, DEFREGS, DEFABI, DEFABI-RELOCS, DEFTLS, DEFMODEL,
;;;; and OS convention descriptors) — zero hardcoded architecture or host cases.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *os-fact-extractors* nil
    "Optional hooks (FN os-name abi-name) -> plist of OS facts registered by OS layers.")

  (defun register-os-fact-extractor (fn)
    "Register FN as an OS contextual-fact extractor without coupling src/core/ to src/os/."
    (pushnew fn *os-fact-extractors* :test #'eq)
    fn)

  (defun solver-infer-number-rep (isa-info)
    "Derive integer representation (:twos-complement, :ones-complement, :sign-magnitude)
     from ISA-INFO's declared instructions without naming any ISA."
    (let ((ones 0) (signmag 0))
      (when isa-info
        (dolist (insn (isa-insns isa-info))
          (let ((props (insn-props insn)))
            (when (eq (getf props :number-rep) :ones-complement) (incf ones))
            (when (eq (getf props :number-rep) :sign-magnitude) (incf signmag)))
          (labels ((scan (form)
                     (when (consp form)
                       (let ((op (car form)))
                         (when (symbolp op)
                           (let ((nm (symbol-name op)))
                             (when (or (search "ONES-COMPLEMENT" nm)
                                       (search "OC-ADD" nm)
                                       (search "OC-SUB" nm)
                                       (search "OC-NEG" nm))
                               (incf ones))
                             (when (or (search "SIGN-MAG" nm)
                                       (search "SM-ADD" nm))
                               (incf signmag)))))
                       (dolist (sub (cdr form)) (scan sub)))))
            (dolist (b (insn-body insn)) (scan b)))))
      (cond ((> ones 0) :ones-complement)
            ((> signmag 0) :sign-magnitude)
            (t :twos-complement))))

  (defun solver-infer-isa-facts (isa-name)
    "Extract ISA semantics facts directly from DEFISA and DEFREGS declarations."
    (let ((info (and isa-name (gethash isa-name *isas*))))
      (if (null info)
          nil
          (let* ((wb (isa-word-bits info))
                 (width (isa-width info))
                 (fixed-bytes (or (isa-fixed-bytes info)
                                  (and (null (isa-word info)) (null (isa-encoder info))
                                       (>= width 8) (zerop (mod width 8))
                                       (floor width 8))))
                 (has-delay nil)
                 (has-flags nil)
                 (insn-count (length (isa-insns info))))
            (dolist (insn (isa-insns info))
              (when (getf (insn-props insn) :delay-slot)
                (setq has-delay t))
              (labels ((scan (form)
                         (when (consp form)
                           (let ((op (car form)))
                             (when (and (symbolp op)
                                        (member (symbol-name op)
                                                '("CARRY-OUT" "BORROW-OUT" "ADD-OVERFLOW" "SUB-OVERFLOW")
                                                :test #'string=))
                               (setq has-flags t)))
                           (dolist (sub (cdr form)) (scan sub)))))
                (unless has-flags
                  (dolist (b (insn-body insn)) (scan b)))))
            (list :isa isa-name
                  :isa-width width
                  :isa-word-bits wb
                  :endian (isa-endian info)
                  :fixed-insn-bytes fixed-bytes
                  :variable-length (null fixed-bytes)
                  :insn-count insn-count
                  :has-delay-slot has-delay
                  :has-carry-flags has-flags
                  :number-rep (solver-infer-number-rep info))))))

  (defun solver-alist-get (name alist)
    (and name
         (cdr (assoc name alist :test (lambda (a b)
                                        (and (symbolp a) (symbolp b)
                                             (string= (symbol-name a) (symbol-name b))))))))

  (defun solver-infer-abi-facts (abi-name)
    "Extract calling convention, frame, data-model, object-model, and relocation facts from DEFABI."
    (let ((info (solver-alist-get abi-name *abis*)))
      (if (null info)
          nil
          (let* ((wb (or (getf info :word-bits) 32))
                 (fb (or (getf info :float-bits) wb))
                 (args (getf info :args))
                 (results (getf info :results))
                 (frame (getf info :frame))
                 (cmodel (getf info :c-model))
                 (omodel (getf info :object-model))
                 (reserved (getf info :reserved))
                 (zero-entry (find :zero reserved :key #'first))
                 (toc-entry (find :toc reserved :key #'first))
                 (gp-entry (find :gp reserved :key #'first))
                 (tls-entry (find :tls reserved :key #'first))
                 (relocs (and (boundp '*abi-relocs*) (solver-alist-get abi-name *abi-relocs*)))
                 (elf-r (getf relocs :elf))
                 (char-bits (or (getf cmodel :char-bits) 8))
                 (ptr-bytes (or (getf omodel :pointer-bytes) (floor wb 8))))
            (list :abi abi-name
                  :abi-isa (getf info :isa)
                  :word-bits wb
                  :float-bits fb
                  :pointer-bytes ptr-bytes
                  :char-bits char-bits
                  :char-signed (getf cmodel :char-signed)
                  :ldouble-bytes (getf cmodel :ldouble)
                  :max-align (or (getf cmodel :max-align) ptr-bytes)
                  :long-bytes (or (getf cmodel :long) ptr-bytes)
                  :sp (getf info :sp)
                  :fp (getf info :fp)
                  :fp-optional (getf info :fp-optional)
                  :link (getf info :link)
                  :link-in-reg (and (getf info :link) (not (eq (getf info :link) :stack)))
                  :stack-grows (or (getf info :grows) :down)
                  :stack-align (or (getf info :align) ptr-bytes)
                  :red-zone (or (getf info :red-zone) 0)
                  :int-arg-regs (getf args :int)
                  :int-arg-count (length (getf args :int))
                  :float-arg-regs (getf args :float)
                  :float-arg-count (length (getf args :float))
                  :vec-arg-regs (getf args :vec)
                  :int-ret-regs (getf results :int)
                  :float-ret-regs (getf results :float)
                  :callee-saved (getf info :callee-saved)
                  :callee-saved-count (length (getf info :callee-saved))
                  :zero-reg (second zero-entry)
                  :toc-reg (second toc-entry)
                  :gp-reg (second gp-entry)
                  :tls-reg (second tls-entry)
                  :frame-linkage (or (getf frame :linkage) 0)
                  :frame-param-save (or (getf frame :param-save) 0)
                  :frame-lr-off (getf frame :lr-caller-off)
                  :frame-toc-off (getf frame :toc-save)
                  :frame-fp-pair (getf frame :fp-pair)
                  :unwind-kind (getf info :unwind)
                  :object-model-kind (getf omodel :kind)
                  :reloc-kind (getf elf-r :rel-kind)
                  :elf-machine (getf elf-r :machine))))))

  (defun solver-infer-tls-facts (tls-name)
    "Extract TLS layout facts from DEFTLS when TLS-NAME is registered."
    (let ((info (and tls-name (boundp '*tlses*) (solver-alist-get tls-name *tlses*))))
      (when info
        (list :tls tls-name
              :tls-pointer-reg (getf info :reg)
              :tls-slot-bytes (getf info :slot-bytes)
              :tls-slots (length (getf info :slots))))))

  (defun solver-infer-os-facts (os-name abi-name)
    "Collect OS contextual facts from any registered *OS-FACT-EXTRACTORS*."
    (let ((acc nil))
      (when os-name
        (setq acc (list :os os-name))
        (dolist (fn *os-fact-extractors*)
          (let ((extra (funcall fn os-name abi-name)))
            (when extra (setq acc (append extra acc))))))
      acc))

  (defun derive-solver-context (&key isa abi os tls extra)
    "Build a unified plist of ahead-of-time contextual facts derived from registered
     ISA, ABI, TLS, and OS Lisp definitions (plus optional EXTRA overrides)."
    (let* ((abi-facts (solver-infer-abi-facts abi))
           (resolved-isa (or isa (getf abi-facts :abi-isa)))
           (isa-facts (solver-infer-isa-facts resolved-isa))
           (tls-facts (solver-infer-tls-facts tls))
           (os-facts (solver-infer-os-facts os abi))
           (merged nil))
      (labels ((put-plist (pl)
                 (loop for (k v) on pl by #'cddr
                       do (setf (getf merged k) v))))
        (put-plist isa-facts)
        (put-plist abi-facts)
        (put-plist tls-facts)
        (put-plist os-facts)
        (put-plist extra))
      ;; Derived composite invariants useful to all generalized solvers
      (let* ((wb (or (getf merged :word-bits) (getf merged :isa-word-bits) 64))
             (cb (or (getf merged :char-bits) 8))
             (rep (or (getf merged :number-rep) :twos-complement))
             (mask (1- (ash 1 wb))))
        (setf (getf merged :word-bits) wb
              (getf merged :word-bytes) (ceiling wb cb)
              (getf merged :word-mask) mask
              (getf merged :sign-bit) (1- wb)
              (getf merged :twos-complement-p) (eq rep :twos-complement)
              (getf merged :ones-complement-p) (eq rep :ones-complement)
              (getf merged :sign-magnitude-p) (eq rep :sign-magnitude)
              (getf merged :modular-wrap-p) (eq rep :twos-complement)
              (getf merged :has-red-zone-p) (> (or (getf merged :red-zone) 0) 0)))
      merged))

  (defun solver-context-fact (ctx key &optional default)
    "Read contextual fact KEY from solver context plist CTX, returning DEFAULT when absent."
    (if (null ctx) default (getf ctx key default)))

  (defun solver-context-numeric-features (ctx)
    "Extract a normalized numeric prior vector (alist of (name . double-float)) from CTX
     for generalized fitting and symbolic regression solvers (AdamW, Muon, SymReg)."
    (let ((wb (float (solver-context-fact ctx :word-bits 64) 1.0d0))
          (pb (float (solver-context-fact ctx :pointer-bytes 8) 1.0d0))
          (nint (float (solver-context-fact ctx :int-arg-count 0) 1.0d0))
          (nfl (float (solver-context-fact ctx :float-arg-count 0) 1.0d0))
          (ncs (float (solver-context-fact ctx :callee-saved-count 0) 1.0d0))
          (align (float (solver-context-fact ctx :stack-align 8) 1.0d0))
          (rz (float (solver-context-fact ctx :red-zone 0) 1.0d0))
          (ib (float (or (solver-context-fact ctx :fixed-insn-bytes nil) 0) 1.0d0)))
      (list (cons :word-bits wb)
            (cons :pointer-bytes pb)
            (cons :int-arg-count nint)
            (cons :float-arg-count nfl)
            (cons :callee-saved-count ncs)
            (cons :stack-align align)
            (cons :red-zone rz)
            (cons :fixed-insn-bytes ib))))
)
