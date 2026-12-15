;;;; exec.lisp - NEC uCOM-4 guest executor, decoder, fetch, length, step, run, start and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ucom4)

(defmacro uc-prg-mask () (uc-prop :prg-mask))

(defun ucom4-illegal (cpu insn)
  (declare (type ucom4 cpu) (type (unsigned-byte 16) insn) (ignore insn))
  (with-isa (ucom4)
    (block uc-sem (raise :illegal) 0)))

(define-executor ucom4-execute ucom4 :illegal ucom4-illegal)
(define-decoder ucom4-decode ucom4)

(defun ucom4-inc-pc (pc)
  "Increment PC within the current 256-byte page (upper bits do not roll over)."
  (declare (type (unsigned-byte 16) pc))
  (logand (logior (logandc2 pc #xFF) (logand (+ pc 1) #xFF)) (uc-prg-mask)))

(defun ucom4-fetch (cpu addr)
  "Read normalized 16-bit word (op << 8) | arg starting at ADDR."
  (declare (type ucom4 cpu) (type (unsigned-byte 16) addr))
  (with-isa (ucom4)
    (let* ((a (logand addr (uc-prg-mask)))
           (b0 (mem 8 a))
           (b1 (mem 8 (ucom4-inc-pc a))))
      (logior (ash b0 8) b1))))

(defun ucom4-insn-length (w)
  "Return byte length (1 or 2) of normalized 16-bit fetch word W."
  (declare (type (unsigned-byte 16) w))
  (let ((op (logand (ash w -8) #xFF)))
    (if (or (= (logand op #xFC) #x14)
            (= (logand op #xF0) #xA0)
            (= op #x1E))
        2 1)))

(defmacro uc-maybe-interrupt ()
  (when (uc-model-has :interrupt)
    `(when (and (/= (ucom4-int-f cpu) 0)
                (/= (ucom4-inte-f cpu) 0)
                (/= (logand (ucom4-prev-op cpu) #xF0) #x90)
                (/= (ucom4-prev-op cpu) #x31)
                (= (ucom4-skip cpu) 0))
       (uc-push-stack (ucom4-pc cpu))
       (setf (ucom4-pc cpu) #x3C
             (ucom4-npc cpu) #x3C
             (ucom4-int-f cpu) 0
             (ucom4-inte-f cpu) 0))))

(defun ucom4-step (cpu)
  "Execute one uCOM-4 instruction on CPU."
  (declare (type ucom4 cpu))
  (if (/= (ucom4-stop cpu) 0)
      0
      (progn
        (uc-maybe-interrupt)
        (let* ((pc0 (ucom4-pc cpu))
               (w (ucom4-fetch cpu pc0))
               (op (logand (ash w -8) #xFF))
               (len (ucom4-insn-length w))
               (p1 (ucom4-inc-pc pc0))
               (next-pc (if (= len 2) (ucom4-inc-pc p1) p1)))
          (if (/= (ucom4-skip cpu) 0)
              (setf (ucom4-skip cpu) 0
                    (ucom4-prev-op cpu) 0
                    (ucom4-pc cpu) next-pc
                    (ucom4-npc cpu) next-pc)
              (progn
                (setf (ucom4-npc cpu) next-pc)
                (ucom4-execute cpu w)
                (setf (ucom4-prev-op cpu) op)
                (if (= (ucom4-exc cpu) 0)
                    (setf (ucom4-pc cpu) (ucom4-npc cpu))
                    (setf (ucom4-stop cpu) 2)))))
        0)))

(defun ucom4-run (cpu n)
  "Run up to N steps on CPU, returning steps taken."
  (declare (type ucom4 cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (ucom4-stop cpu) 0))
          do (ucom4-step cpu) (setq k (+ k 1)))
    k))

(defun ucom4-start (cpu &optional (pc 0))
  "Clear CPU state and start execution at PC."
  (declare (type ucom4 cpu) (type (unsigned-byte 16) pc))
  (setf (ucom4-acc cpu) 0
        (ucom4-dpl cpu) 0
        (ucom4-dph cpu) 0
        (ucom4-carry cpu) 0
        (ucom4-carry-s cpu) 0
        (ucom4-timer-f cpu) 0
        (ucom4-int-f cpu) 0
        (ucom4-inte-f cpu) 0
        (ucom4-skip cpu) 0
        (ucom4-prev-op cpu) 0
        (ucom4-exc cpu) 0
        (ucom4-stop cpu) 0)
  (dotimes (i 3) (setf (aref (ucom4-stack cpu) i) 0))
  (dotimes (i 128) (setf (aref (ucom4-ram cpu) i) 0))
  (dotimes (i 16)
    (setf (aref (ucom4-port-in cpu) i) 0
          (aref (ucom4-port-out cpu) i) 0))
  (let ((p (logand pc (uc-prg-mask))))
    (setf (ucom4-pc cpu) p (ucom4-npc cpu) p))
  0)

(defun ucom4-reset (cpu)
  "Reset CPU state to PC = 0."
  (declare (type ucom4 cpu))
  (ucom4-start cpu 0))
