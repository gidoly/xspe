;;;; exec.lisp - Toshiba MeP guest executor, decoder, fetch, step (with repeat/erepeat), run, start, reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

(defun mep-illegal (cpu insn)
  (declare (type mep cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (mep)
    (block mep-sem (raise :illegal) 0)))

(define-executor mep-execute mep :illegal mep-illegal)
(define-decoder mep-decode mep)

(defun mep-fetch (addr)
  "Fetch MeP instruction at byte ADDR as unified 32-bit word:
   (w0 << 16) for 16-bit (maj 0..B), (w0 << 16) | w1 for 32-bit (maj C..F)."
  (declare (type (unsigned-byte 32) addr))
  (let* ((a (logand addr #xFFFFFFFE))
         (w0 (mep-load 16 a)))
    (if (>= (ash w0 -12) #xC)
        (logior (ash w0 16) (mep-load 16 (wrap 32 (+ a 2))))
        (ash w0 16))))

(defun mep-step (cpu)
  "Execute one Toshiba MeP instruction (16-bit or 32-bit) with hardware repeat/erepeat."
  (declare (type mep cpu))
  (if (/= (mep-stop cpu) 0)
      0
      (with-isa (mep)
        (let* ((pc0 (logand (insn-pc) #xFFFFFFFE))
               (w0 (mep-load 16 pc0))
               (wide (>= (ash w0 -12) #xC))
               (len (if wide 4 2))
               (seq-npc (wrap 32 (+ pc0 len)))
               (word (if wide
                         (logior (ash w0 16) (mep-load 16 (wrap 32 (+ pc0 2))))
                         (ash w0 16))))
          (declare (type (unsigned-byte 32) pc0 seq-npc word)
                   (type (unsigned-byte 16) w0)
                   (type (unsigned-byte 8) len))
          (step-begin len)
          (mep-execute cpu word)
          (if (/= (mep-exc cpu) 0)
              (setf (mep-stop cpu) 2)
              (progn
                ;; Hardware repeat / erepeat check when instruction completed sequentially at RPE
                (when (and (/= (mep-rep-active cpu) 0)
                           (= (mep-npc cpu) seq-npc))
                  (let* ((rpe (aref (mep-cr cpu) +cr-rpe+))
                         (rpe-addr (logand rpe #xFFFFFFFE)))
                    (when (= pc0 rpe-addr)
                      (if (/= (logand rpe 1) 0)
                          ;; erepeat: endless loop back to RPB
                          (setf (mep-npc cpu) (aref (mep-cr cpu) +cr-rpb+))
                          ;; repeat: loop while RPC > 0, decrementing RPC
                          (let ((rpc (aref (mep-cr cpu) +cr-rpc+)))
                            (if (> rpc 0)
                                (setf (aref (mep-cr cpu) +cr-rpc+) (- rpc 1)
                                      (mep-npc cpu) (aref (mep-cr cpu) +cr-rpb+))
                                (setf (mep-rep-active cpu) 0)))))))
                (step-end)))
          0))))

(defun mep-run (cpu n)
  "Run up to N steps on CPU until stopped or exception raised, returning steps executed."
  (declare (type mep cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (mep-stop cpu) 0) (= (mep-exc cpu) 0))
          do (mep-step cpu) (setq k (+ k 1)))
    k))

(defun mep-start (cpu &optional (pc 0))
  "Clear CPU state and start execution at byte address PC (halfword-aligned)."
  (declare (type mep cpu) (type (unsigned-byte 32) pc))
  (let ((a (logand pc #xFFFFFFFE)))
    (dotimes (i 16) (setf (aref (mep-r cpu) i) 0))
    (dotimes (i 32) (setf (aref (mep-cr cpu) i) 0))
    (dotimes (i 256) (setf (aref (mep-cbus cpu) i) 0))
    (setf (mep-pc cpu) a
          (mep-npc cpu) a
          (mep-rep-active cpu) 0
          (mep-swi-num cpu) 0
          (mep-exc cpu) 0
          (mep-stop cpu) 0)
    0))

(defun mep-reset (cpu)
  "Reset CPU state to PC = 0."
  (declare (type mep cpu))
  (mep-start cpu 0))
