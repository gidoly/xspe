;;;; mem.lisp - semantics of CUDA/PTX memory, atomic and barrier instructions ([PTXISA]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/mem.lisp: each PTX state space (:global, :shared,
;;;; :local, :const, :param) is a byte-addressed little-endian store.
;;;; (cuda-space-read space w addr) and (cuda-space-write space w addr val)
;;;; stay as calls in instantiated trees so the matcher sees them; the
;;;; reference evaluator backs them with *CUDA-SPACE-BYTES*.

(in-package :isa.cuda)

(defvar *cuda-space-bytes* (make-hash-table :test 'equal)
  "Reference byte store for PTX state spaces: (space . addr) -> byte.")

(defun cuda-space-read (space w addr)
  "Read a W-bit little-endian unsigned value at byte address ADDR in SPACE."
  (let ((n (/ w 8)) (v 0))
    (dotimes (i n v)
      (setq v (logior v (ash (gethash (cons space (+ addr i)) *cuda-space-bytes* 0) (* 8 i)))))))

(defun cuda-space-write (space w addr val)
  "Write a W-bit little-endian unsigned value VAL at byte address ADDR in SPACE."
  (let ((n (/ w 8)))
    (dotimes (i n 0)
      (setf (gethash (cons space (+ addr i)) *cuda-space-bytes*)
            (ldb (byte 8 (* 8 i)) val)))))

(defun cuda-barrier (scope)
  "CTA or device barrier (no-op in one thread's view)."
  (declare (ignorable scope))
  0)

;;; ---- loads and stores ([PTXISA] 9.7.8)

(defcuda ld.global (addr)
  "Load from global state space ([PTXISA] 9.7.8.8)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(cuda-space-read :global ,(cuda-type-bits rt) addr)))

(defcuda st.global (addr val)
  "Store to global state space ([PTXISA] 9.7.8.14)."
  (:expand (rt ts lits)
    (declare (ignore rt lits))
    `(cuda-space-write :global ,(cuda-type-bits (second ts)) addr val)))

(defcuda ld.shared (addr)
  "Load from CTA shared state space ([PTXISA] 9.7.8.8)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(cuda-space-read :shared ,(cuda-type-bits rt) addr)))

(defcuda st.shared (addr val)
  "Store to CTA shared state space ([PTXISA] 9.7.8.14)."
  (:expand (rt ts lits)
    (declare (ignore rt lits))
    `(cuda-space-write :shared ,(cuda-type-bits (second ts)) addr val)))

(defcuda ld.local (addr)
  "Load from thread-local state space ([PTXISA] 9.7.8.8)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(cuda-space-read :local ,(cuda-type-bits rt) addr)))

(defcuda st.local (addr val)
  "Store to thread-local state space ([PTXISA] 9.7.8.14)."
  (:expand (rt ts lits)
    (declare (ignore rt lits))
    `(cuda-space-write :local ,(cuda-type-bits (second ts)) addr val)))

(defcuda ld.const (addr)
  "Load from constant state space ([PTXISA] 9.7.8.8)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(cuda-space-read :const ,(cuda-type-bits rt) addr)))

(defcuda ld.param (addr)
  "Load from kernel parameter state space ([PTXISA] 9.7.8.8)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(cuda-space-read :param ,(cuda-type-bits rt) addr)))

;;; ---- integer atomics ([PTXISA] 9.7.12.4)

(defcuda atom.add (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (cuda-space-write :global ,w addr (wrap ,w (+ old val)))
         old))))

(defcuda atom.and (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (cuda-space-write :global ,w addr (logand old val))
         old))))

(defcuda atom.or (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (cuda-space-write :global ,w addr (logior old val))
         old))))

(defcuda atom.xor (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (cuda-space-write :global ,w addr (logxor old val))
         old))))

(defcuda atom.min.u (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (cuda-space-write :global ,w addr (if (< val old) val old))
         old))))

(defcuda atom.max.u (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (cuda-space-write :global ,w addr (if (< old val) val old))
         old))))

(defcuda atom.min.s (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (cuda-space-write :global ,w addr (if (< (sext ,w val) (sext ,w old)) val old))
         old))))

(defcuda atom.max.s (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (cuda-space-write :global ,w addr (if (< (sext ,w old) (sext ,w val)) val old))
         old))))

(defcuda atom.exch (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (cuda-space-write :global ,w addr val)
         old))))

(defcuda atom.cas (addr cmp val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (cuda-type-bits rt)))
      `(let ((old (cuda-space-read :global ,w addr)))
         (when (= old cmp) (cuda-space-write :global ,w addr val))
         old))))

;;; ---- barriers ([PTXISA] 9.7.13)

(defcuda bar.sync (id)
  "CTA barrier synchronisation (no-op in one thread's view)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(progn id (cuda-barrier :cta))))

(defcuda membar.cta ()
  "CTA-scope memory fence."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(cuda-barrier :cta)))

(defcuda membar.gl ()
  "Device-scope memory fence."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(cuda-barrier :gl)))
