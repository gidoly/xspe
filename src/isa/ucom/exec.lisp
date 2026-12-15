;;;; exec.lisp - NEC uCOM-4 guest executor, decoder, fetch, length, step, run, start and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ucom)

(defmacro uc-prg-mask () (uc-prop :prg-mask))

(defun ucom-illegal (cpu insn)
  (declare (type ucom cpu) (type (unsigned-byte 16) insn) (ignore insn))
  (with-isa (ucom)
    (block uc-sem (raise :illegal) 0)))

(define-executor ucom-execute ucom :illegal ucom-illegal)
(define-decoder ucom-decode ucom)

(defun ucom-inc-pc (pc)
  "Increment PC within the current 256-byte page (upper bits do not roll over)."
  (declare (type (unsigned-byte 16) pc))
  (logand (logior (logandc2 pc #xFF) (logand (+ pc 1) #xFF)) (uc-prg-mask)))

(defun ucom-fetch (cpu addr)
  "Read normalized 16-bit word (op << 8) | arg starting at ADDR."
  (declare (type ucom cpu) (type (unsigned-byte 16) addr))
  (with-isa (ucom)
    (let* ((a (logand addr (uc-prg-mask)))
           (b0 (mem 8 a))
           (b1 (mem 8 (ucom-inc-pc a))))
      (logior (ash b0 8) b1))))

(defun ucom-insn-length (w)
  "Return byte length (1 or 2) of normalized 16-bit fetch word W."
  (declare (type (unsigned-byte 16) w))
  (let ((op (logand (ash w -8) #xFF)))
    (if (or (= (logand op #xFC) #x14)
            (= (logand op #xF0) #xA0)
            (= op #x1E))
        2 1)))

(defmacro uc-maybe-interrupt ()
  (when (uc-model-has :interrupt)
    `(when (and (/= (ucom-int-f cpu) 0)
                (/= (ucom-inte-f cpu) 0)
                (/= (logand (ucom-prev-op cpu) #xF0) #x90)
                (/= (ucom-prev-op cpu) #x31)
                (= (ucom-skip cpu) 0))
       (uc-push-stack (ucom-pc cpu))
       (setf (ucom-pc cpu) #x3C
             (ucom-npc cpu) #x3C
             (ucom-int-f cpu) 0
             (ucom-inte-f cpu) 0))))

(defun ucom-step (cpu)
  "Execute one uCOM-4 instruction on CPU."
  (declare (type ucom cpu))
  (if (/= (ucom-stop cpu) 0)
      0
      (progn
        (uc-maybe-interrupt)
        (let* ((pc0 (ucom-pc cpu))
               (w (ucom-fetch cpu pc0))
               (op (logand (ash w -8) #xFF))
               (len (ucom-insn-length w))
               (p1 (ucom-inc-pc pc0))
               (next-pc (if (= len 2) (ucom-inc-pc p1) p1)))
          (if (/= (ucom-skip cpu) 0)
              (setf (ucom-skip cpu) 0
                    (ucom-prev-op cpu) 0
                    (ucom-pc cpu) next-pc
                    (ucom-npc cpu) next-pc)
              (progn
                (setf (ucom-npc cpu) next-pc)
                (ucom-execute cpu w)
                (setf (ucom-prev-op cpu) op)
                (if (= (ucom-exc cpu) 0)
                    (setf (ucom-pc cpu) (ucom-npc cpu))
                    (setf (ucom-stop cpu) 2)))))
        0)))

(defun ucom-run (cpu n)
  "Run up to N steps on CPU, returning steps taken."
  (declare (type ucom cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (ucom-stop cpu) 0))
          do (ucom-step cpu) (setq k (+ k 1)))
    k))

(defun ucom-start (cpu &optional (pc 0))
  "Clear CPU state and start execution at PC."
  (declare (type ucom cpu) (type (unsigned-byte 16) pc))
  (setf (ucom-acc cpu) 0
        (ucom-dpl cpu) 0
        (ucom-dph cpu) 0
        (ucom-carry cpu) 0
        (ucom-carry-s cpu) 0
        (ucom-timer-f cpu) 0
        (ucom-int-f cpu) 0
        (ucom-inte-f cpu) 0
        (ucom-skip cpu) 0
        (ucom-prev-op cpu) 0
        (ucom-exc cpu) 0
        (ucom-stop cpu) 0)
  (dotimes (i 3) (setf (aref (ucom-stack cpu) i) 0))
  (dotimes (i 128) (setf (aref (ucom-ram cpu) i) 0))
  (dotimes (i 16)
    (setf (aref (ucom-port-in cpu) i) 0
          (aref (ucom-port-out cpu) i) 0))
  (let ((p (logand pc (uc-prg-mask))))
    (setf (ucom-pc cpu) p (ucom-npc cpu) p))
  0)

(defun ucom-reset (cpu)
  "Reset CPU state to PC = 0."
  (declare (type ucom cpu))
  (ucom-start cpu 0))
