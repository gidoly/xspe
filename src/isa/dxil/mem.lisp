;;;; mem.lisp - semantics of DXIL buffer memory, atomics and barrier instructions ([DXILSPEC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/mem.lisp and src/isa/cuda/mem.lisp:
;;;; (dxil-space-read space w addr) and (dxil-space-write space w addr val)
;;;; stay as calls in instantiated trees so the matcher sees them; the
;;;; reference evaluator backs them with *DXIL-SPACE-BYTES*.

(in-package :isa.dxil)

(defvar *dxil-space-bytes* (make-hash-table :test 'equal)
  "Reference byte store for DXIL memory spaces: (space . addr) -> byte.")

(defun dxil-space-read (space w addr)
  "Read a W-bit little-endian unsigned value at byte address ADDR in SPACE."
  (let ((n (/ w 8)) (v 0))
    (dotimes (i n v)
      (setq v (logior v (ash (gethash (cons space (+ addr i)) *dxil-space-bytes* 0) (* 8 i)))))))

(defun dxil-space-write (space w addr val)
  "Write a W-bit little-endian unsigned value VAL at byte address ADDR in SPACE."
  (let ((n (/ w 8)))
    (dotimes (i n 0)
      (setf (gethash (cons space (+ addr i)) *dxil-space-bytes*)
            (ldb (byte 8 (* 8 i)) val)))))

(defun dxil-barrier (mode)
  "Threadgroup / device memory barrier (no-op in one thread's view)."
  (declare (ignorable mode))
  0)

(defdxil bufferload (addr)
  "Load from UAV/SRV buffer (dx.op.bufferLoad, opcode 68)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(dxil-space-read :uav ,(dxil-type-bits rt) addr)))

(defdxil bufferstore (addr val)
  "Store to UAV buffer (dx.op.bufferStore, opcode 69)."
  (:expand (rt ts lits)
    (declare (ignore rt lits))
    `(dxil-space-write :uav ,(dxil-type-bits (second ts)) addr val)))

(defdxil atomic.add (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (wrap ,w (+ old val)))
         old))))

(defdxil atomic.and (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (logand old val))
         old))))

(defdxil atomic.or (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (logior old val))
         old))))

(defdxil atomic.xor (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (logxor old val))
         old))))

(defdxil atomic.imin (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (if (< (sext ,w val) (sext ,w old)) val old))
         old))))

(defdxil atomic.imax (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (if (< (sext ,w old) (sext ,w val)) val old))
         old))))

(defdxil atomic.umin (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (if (< val old) val old))
         old))))

(defdxil atomic.umax (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (if (< old val) val old))
         old))))

(defdxil atomic.exch (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr val)
         old))))

(defdxil atomic.cas (addr cmp val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (when (= old cmp) (dxil-space-write :uav ,w addr val))
         old))))

(defdxil barrier (mode)
  "Synchronize threads and memory (dx.op.barrier, opcode 80)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-barrier mode)))
