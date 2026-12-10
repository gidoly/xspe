;;;; exec.lisp - SM86 as a guest: the executor, decoder and one warp's step.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A warp step fetches the 128-bit little-endian word at the warp's pc and
;;;; runs it for each active lane in which its guard holds: the predicate at
;;;; 12-14, negated by bit 15 (ScarletNX sm86_decode.c). This loop is where
;;;; the warp width (+WARP+, state.lisp) enters. The guard of the uniform
;;;; datapath's ALU instructions and of ULDC is a uniform predicate
;;;; ([SCARLETNX] sm86.h sm86_uniform_guard; *SM86-UNIFORM-GUARDED*,
;;;; defsm.lisp): SM86-GUARD picks the file by the decoder's index.

(in-package :isa.sm86)

(defun sm86-illegal (cpu insn)
  (declare (type sm86 cpu) (type (unsigned-byte 128) insn) (ignore insn))
  (with-isa (sm86) (raise :illegal)))

(define-executor sm86-execute sm86 :illegal sm86-illegal)
(define-decoder sm86-decode sm86)

(defmacro sm86-uniform-guard-p (insn)
  "1 when INSN matches one of *SM86-UNIFORM-GUARDED*, from their encodings' fixed bits"
  (let ((pairs (mapcar (lambda (name)
                         (let ((i (find name (isa-insn-list 'sm86) :key #'insn-name)))
                           (unless i (error "no SM86 instruction ~S" name))
                           (cons (insn-mask i) (insn-match i))))
                       *sm86-uniform-guarded*)))
    (if pairs
        `(if (/= (logior ,@(mapcar (lambda (p) `(b2i (= (logand ,insn ,(car p)) ,(cdr p)))) pairs)) 0) 1 0)
        0)))

(defmacro sm86-guard (insn)
  "1 where the guard of INSN holds: its predicate, of UP for the uniform-guarded encodings"
  `(let ((n (bit-field ,insn 12 3)))
     (logxor (bit-at ,insn 15)
             (if (= (sm86-uniform-guard-p ,insn) 1) (upred n) (pred n)))))

(defun sm86-lane-step (cpu insn pc)
  (declare (type sm86 cpu) (type (unsigned-byte 128) insn) (type (unsigned-byte 64) pc))
  (with-isa (sm86)
    (setf (sm86-pc cpu) pc (sm86-exc cpu) 0)
    (step-begin)
    (when (= (sm86-guard insn) 1)
      (sm86-execute cpu insn))
    (when (= (sm86-exc cpu) 0) (step-end))))

(defun sm86-warp-start (w mask code)
  "launch W's lanes in MASK from byte address CODE with reconvergence"
  (declare (type sm86-warp w) (type (unsigned-byte 32) mask) (type (unsigned-byte 64) code))
  (setf (sm86-warp-mask w) mask (sm86-warp-exc w) 0 (sm86-warp-pc w) code (sm86-warp-started w) 1)
  (dotimes (lane +warp+)
    (let ((cpu (aref (sm86-warp-lanes w) lane)))
      (setf (sm86-pc cpu) code (sm86-done cpu) 0 (sm86-killed cpu) 0 (sm86-exc cpu) 0)))
  nil)

(defmacro sm86-live-p (w lane)
  `(and (= (bit-at (sm86-warp-mask ,w) ,lane) 1)
        (= (sm86-done (aref (sm86-warp-lanes ,w) ,lane)) 0)))

(defun sm86-warp-step (w)
  (declare (type sm86-warp w))
  (if (= (sm86-warp-started w) 0)
      (let* ((pc (sm86-warp-pc w))
             (insn (with-isa (sm86) (mem 128 pc))))
        (dotimes (lane +warp+)
          (when (and (= (sm86-warp-exc w) 0) (= (bit-at (sm86-warp-mask w) lane) 1))
            (let ((cpu (aref (sm86-warp-lanes w) lane)))
              (sm86-lane-step cpu insn pc)
              (setf (sm86-warp-exc w) (sm86-exc cpu)))))
        (when (= (sm86-warp-exc w) 0)
          (setf (sm86-warp-pc w) (wrap 64 (+ pc 16))))
        1)
      (let ((pc 0) (any 0))
        (declare (type (unsigned-byte 64) pc) (type (unsigned-byte 1) any))
        (dotimes (lane +warp+)
          (when (sm86-live-p w lane)
            (let ((p (sm86-pc (aref (sm86-warp-lanes w) lane))))
              (when (or (= any 0) (< p pc)) (setf pc p any 1)))))
        (if (or (= any 0) (/= (sm86-warp-exc w) 0))
            0
            (let ((insn (with-isa (sm86) (mem 128 pc))))
              (setf (sm86-warp-pc w) pc)
              (dotimes (lane +warp+)
                (when (and (= (sm86-warp-exc w) 0) (sm86-live-p w lane))
                  (let ((cpu (aref (sm86-warp-lanes w) lane)))
                    (when (= (sm86-pc cpu) pc)
                      (sm86-lane-step cpu insn pc)
                      (setf (sm86-warp-exc w) (sm86-exc cpu))))))
              1)))))

(defun sm86-warp-run (w limit)
  "step W until all active lanes finish, an exception occurs, or LIMIT steps"
  (declare (type sm86-warp w) (type (unsigned-byte 32) limit))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (and (< n limit) (= (sm86-warp-step w) 1)) do (setf n (+ n 1)))
    n))
