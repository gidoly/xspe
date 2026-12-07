;;;; mem.lisp - semantics of DXBC SM 5.0/5.1 buffer memory, atomics, and sync ([DXBCSPEC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/mem.lisp and src/isa/dxil/mem.lisp:
;;;; (dxbc-space-read space w addr) and (dxbc-space-write space w addr val)
;;;; stay as calls in instantiated trees so the matcher sees them; the
;;;; reference evaluator backs them with *DXBC-SPACE-BYTES*.

(in-package :isa.dxbc)

(defvar *dxbc-space-bytes* (make-hash-table :test 'equal)
  "Reference byte store for DXBC memory spaces: (space . addr) -> byte.")

(defun dxbc-space-read (space w addr)
  "Read a W-bit little-endian unsigned value at byte address ADDR in SPACE."
  (let ((n (/ w 8)) (v 0))
    (dotimes (i n v)
      (setq v (logior v (ash (gethash (cons space (+ addr i)) *dxbc-space-bytes* 0) (* 8 i)))))))

(defun dxbc-space-write (space w addr val)
  "Write a W-bit little-endian unsigned value VAL at byte address ADDR in SPACE."
  (let ((n (/ w 8)))
    (dotimes (i n 0)
      (setf (gethash (cons space (+ addr i)) *dxbc-space-bytes*)
            (ldb (byte 8 (* 8 i)) val)))))

(defun dxbc-barrier (flags)
  "Threadgroup / device memory sync (no-op in one thread's view)."
  (declare (ignorable flags))
  0)

(defdxbc ld_structured (idx off)
  "Load 32-bit word from structured UAV at (idx * 4 + off)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(dxbc-space-read :uav ,(dxbc-type-bits rt) (+ (* idx 4) off))))

(defdxbc store_structured (idx off val)
  "Store 32-bit word to structured UAV at (idx * 4 + off)."
  (:expand (rt ts lits)
    (declare (ignore rt lits))
    `(dxbc-space-write :uav ,(dxbc-type-bits (third ts)) (+ (* idx 4) off) val)))

(defdxbc ld_raw (addr)
  "Load 32-bit word from raw byte-address UAV at byte offset ADDR."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(dxbc-space-read :uav ,(dxbc-type-bits rt) addr)))

(defdxbc store_raw (addr val)
  "Store 32-bit word to raw byte-address UAV at byte offset ADDR."
  (:expand (rt ts lits)
    (declare (ignore rt lits))
    `(dxbc-space-write :uav ,(dxbc-type-bits (second ts)) addr val)))

(defdxbc imm_atomic_iadd (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (dxbc-space-write :uav ,w addr (wrap ,w (+ old val)))
         old))))

(defdxbc imm_atomic_and (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (dxbc-space-write :uav ,w addr (logand old val))
         old))))

(defdxbc imm_atomic_or (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (dxbc-space-write :uav ,w addr (logior old val))
         old))))

(defdxbc imm_atomic_xor (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (dxbc-space-write :uav ,w addr (logxor old val))
         old))))

(defdxbc imm_atomic_imin (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (dxbc-space-write :uav ,w addr (if (< (sext ,w val) (sext ,w old)) val old))
         old))))

(defdxbc imm_atomic_imax (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (dxbc-space-write :uav ,w addr (if (< (sext ,w old) (sext ,w val)) val old))
         old))))

(defdxbc imm_atomic_umin (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (dxbc-space-write :uav ,w addr (if (< val old) val old))
         old))))

(defdxbc imm_atomic_umax (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (dxbc-space-write :uav ,w addr (if (< old val) val old))
         old))))

(defdxbc imm_atomic_exch (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (dxbc-space-write :uav ,w addr val)
         old))))

(defdxbc imm_atomic_cmp_exch (addr cmp val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxbc-type-bits rt)))
      `(let ((old (dxbc-space-read :uav ,w addr)))
         (when (= old cmp) (dxbc-space-write :uav ,w addr val))
         old))))

(defdxbc sync (flags)
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxbc-barrier flags)))
