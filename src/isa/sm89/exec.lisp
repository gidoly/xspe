;;;; exec.lisp - SM89 as a guest: the executor, decoder and one warp's step.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sm89)

(defun sm89-illegal (cpu insn)
  (declare (type sm89 cpu) (type (unsigned-byte 128) insn) (ignore insn))
  (with-isa (sm89) (raise :illegal)))

(define-executor sm89-execute sm89 :illegal sm89-illegal)
(define-decoder sm89-decode sm89)

(defmacro sm89-guard (insn)
  "1 where the guard of INSN holds: its predicate, of UP for the uniform-guarded encodings"
  (let ((uniform (loop for i in (isa-insn-list 'sm89) for k from 0
                       when (member (insn-name i) *sm89-uniform-guarded*) collect k)))
    `(let ((n (bit-field ,insn 12 3)))
       (logxor (bit-at ,insn 15)
               ,(if uniform
                    `(case (sm89-decode ,insn) (,uniform (upred n)) (t (pred n)))
                    '(pred n))))))

(defun sm89-lane-step (cpu insn pc)
  (declare (type sm89 cpu) (type (unsigned-byte 128) insn) (type (unsigned-byte 64) pc))
  (with-isa (sm89)
    (setf (sm89-pc cpu) pc (sm89-exc cpu) 0)
    (step-begin)
    (when (= (sm89-guard insn) 1)
      (sm89-execute cpu insn))
    (when (= (sm89-exc cpu) 0) (step-end))))

(defmacro sm89-live-p (w lane)
  `(and (= (bit-at (sm89-warp-mask ,w) ,lane) 1)
        (= (sm89-done (aref (sm89-warp-lanes ,w) ,lane)) 0)))

(defun sm89-warp-step (w)
  "Step one 128-bit instruction of warp W. Returns 1 when any lane ran, 0 when all done or faulted."
  (declare (type sm89-warp w))
  (if (/= (sm89-warp-exc w) 0)
      0
      (let* ((pc (sm89-warp-pc w))
             (insn (with-isa (sm89) (mem 128 pc)))
             (ran 0)
             (any-next 0)
             (min-next 0)
             (max-next 0))
        (declare (type (unsigned-byte 64) pc min-next max-next)
                 (type (unsigned-byte 1) ran any-next))
        (dotimes (lane +warp+)
          (when (and (= (sm89-warp-exc w) 0) (sm89-live-p w lane))
            (let ((cpu (aref (sm89-warp-lanes w) lane)))
              (when (or (= (sm89-warp-diverged w) 0) (= (sm89-pc cpu) pc))
                (setf ran 1)
                (sm89-lane-step cpu insn pc)
                (setf (sm89-warp-exc w) (sm89-exc cpu))))))
        (when (= (sm89-warp-exc w) 0)
          (dotimes (lane +warp+)
            (when (sm89-live-p w lane)
              (let ((p (sm89-pc (aref (sm89-warp-lanes w) lane))))
                (cond ((= any-next 0) (setf min-next p max-next p any-next 1))
                      (t (when (< p min-next) (setf min-next p))
                         (when (> p max-next) (setf max-next p)))))))
          (if (= any-next 1)
              (setf (sm89-warp-pc w) min-next
                    (sm89-warp-diverged w) (if (= min-next max-next) 0 1))
              (setf (sm89-warp-pc w) (wrap 64 (+ pc 16))
                    (sm89-warp-diverged w) 0)))
        ran)))

(defun sm89-warp-run (w limit)
  "Step warp W up to LIMIT instructions until all active lanes finish or fault."
  (declare (type sm89-warp w) (type (unsigned-byte 32) limit))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (and (< n limit) (= (sm89-warp-step w) 1)) do (setf n (+ n 1)))
    n))
