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

(in-package :isa.nvsass)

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

(defun sm86-warp-collect-p (op)
  (declare (type (unsigned-byte 12) op))
  (or (= op #xF89) (= op #x589) (= op #x989) (= op #x389) ; SHFL
      (= op #x806) (= op #x886)                           ; VOTE, UVOTE
      (= op #x3A1) (= op #x3C4)                           ; MATCH, REDUX
      (= op #x23A) (= op #x83B) (= op #x23C)))            ; MOVM, LDSM, HMMA

(defun sm86-warp-prepare (w insn pc check-pc)
  "Snapshot active lanes' source registers and predicates before a collective or matrix step."
  (declare (type sm86-warp w) (type (unsigned-byte 128) insn)
           (type (unsigned-byte 64) pc) (type (unsigned-byte 1) check-pc))
  (let ((op (logand insn #xFFF)))
    (declare (type (unsigned-byte 12) op))
    (setf *sm86-warp-active* 0 *sm86-warp-p0* 0)
    (when (sm86-warp-collect-p op)
      (let* ((ra (bit-field insn 24 8))
             (rb (bit-field insn 32 8))
             (ra1 (if (< ra 255) (+ ra 1) 255))
             (ra2 (if (< ra 254) (+ ra 2) 255))
             (ra3 (if (< ra 253) (+ ra 3) 255))
             (rb1 (if (< rb 255) (+ rb 1) 255))
             (ps (bit-field insn 87 3))
             (pnot (bit-at insn 90))
             (act 0) (pm 0))
        (declare (type (unsigned-byte 8) ra rb ra1 ra2 ra3 rb1 ps pnot)
                 (type (unsigned-byte 32) act pm))
        (dotimes (lane +warp+)
          (let ((cpu (aref (sm86-warp-lanes w) lane)))
            (when (and (= (bit-at (sm86-warp-mask w) lane) 1)
                       (or (= check-pc 0) (and (= (sm86-done cpu) 0) (= (sm86-pc cpu) pc))))
              (let ((guard (with-isa (sm86) (sm86-guard insn))))
                (declare (type (unsigned-byte 1) guard))
                (when (= guard 1)
                  (let ((bit (ash 1 lane))
                        (pv (logxor pnot (if (= ps 7) 1 (bit-at (sm86-pr cpu) ps)))))
                    (declare (type (unsigned-byte 32) bit) (type (unsigned-byte 1) pv))
                    (setf act (logior act bit))
                    (when (= pv 1) (setf pm (logior pm bit)))
                    (let ((regs (sm86-r cpu)))
                      (setf (aref *sm86-warp-r0* lane) (if (= ra 255) 0 (aref regs ra)))
                      (setf (aref *sm86-warp-r1* lane) (if (= ra1 255) 0 (aref regs ra1)))
                      (setf (aref *sm86-warp-r2* lane) (if (= ra2 255) 0 (aref regs ra2)))
                      (setf (aref *sm86-warp-r3* lane) (if (= ra3 255) 0 (aref regs ra3)))
                      (setf (aref *sm86-warp-b0* lane) (if (= rb 255) 0 (aref regs rb)))
                      (setf (aref *sm86-warp-b1* lane) (if (= rb1 255) 0 (aref regs rb1))))))))))
        (setf *sm86-warp-active* act *sm86-warp-p0* pm))))
  nil)

(defun sm86-warp-step (w)
  (declare (type sm86-warp w))
  (if (= (sm86-warp-started w) 0)
      (let* ((pc (sm86-warp-pc w))
             (insn (with-isa (sm86) (mem 128 pc))))
        (sm86-warp-prepare w insn pc 0)
        (dotimes (lane +warp+)
          (when (and (= (sm86-warp-exc w) 0) (= (bit-at (sm86-warp-mask w) lane) 1))
            (let ((cpu (aref (sm86-warp-lanes w) lane)))
              (sm86-lane-step cpu insn pc)
              (setf (sm86-warp-exc w) (sm86-exc cpu)))))
        (setf *sm86-warp-active* 0 *sm86-warp-p0* 0)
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
              (sm86-warp-prepare w insn pc 1)
              (dotimes (lane +warp+)
                (when (and (= (sm86-warp-exc w) 0) (sm86-live-p w lane))
                  (let ((cpu (aref (sm86-warp-lanes w) lane)))
                    (when (= (sm86-pc cpu) pc)
                      (sm86-lane-step cpu insn pc)
                      (setf (sm86-warp-exc w) (sm86-exc cpu))))))
              (setf *sm86-warp-active* 0 *sm86-warp-p0* 0)
              1)))))

(defun sm86-warp-run (w limit)
  "step W until all active lanes finish, an exception occurs, or LIMIT steps"
  (declare (type sm86-warp w) (type (unsigned-byte 32) limit))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (and (< n limit) (= (sm86-warp-step w) 1)) do (setf n (+ n 1)))
    n))
