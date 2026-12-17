;; The macro unit as a guest, lowered to C (lower_mme) as well as evaluated: a macro that branches to itself for
;; ever is cut off after +MME-STEPS+ instructions (ScarletNX's MME_STEPS, [SCARLETNX]), counted and said once; a
;; second call starts again from 0 steps. Too slow for ctil --eval, so the test is the lowered program only.

(in-package :isa.nvmme)

(defparameter *loop* 0)                 ; the word the code reads at every pc
(defparameter *words* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *prog-len* 0)
(declaim (type (unsigned-byte 32) *loop* *prog-len*))
(defun mme-fetch (pc)
  (declare (type (unsigned-byte 32) pc))
  (if (< pc *prog-len*) (aref *words* pc) *loop*))

(defvar *cpu* (make-nvmme))
(declaim (type mme *cpu*))

(defun report ()
  (host-write-string "cut ")
  (host-write-dec *mme-cut*)
  (host-write-string " steps ")
  (host-write-dec *mme-steps*)
  (host-write-string " running ")
  (host-write-dec (mme-running *cpu*))
  (host-newline))

(define-entry main "main" ()
  ;; lowered C subb borrow edge check: bv = 0xFFFFFFFF with borrow = 1 must not wrap bv + borrow to 0
  (setf (aref *words* 0) (logior 0 (ash 1 4) (ash 2 8) (ash 0 11) (ash 0 14) (ash 0 17))     ; r2 = 0 + 0 = 0
        (aref *words* 1) (logior 1 (ash 1 4) (ash 3 8) (ash 0 11) (ash (logand -1 #x3FFFF) 14)) ; r3 = -1 = 0xFFFFFFFF
        (aref *words* 2) (logior 0 (ash 1 4) (ash 4 8) (ash 2 11) (ash 3 14) (ash 2 17))     ; r4 = 0 - 0xFFFFFFFF = 1, carry 0
        (aref *words* 3) (logior 0 (ash 1 4) (ash 5 8) (ash 2 11) (ash 3 14) (ash 3 17))     ; r5 = 0 - 0xFFFFFFFF - 1 = 0, carry 0
        (aref *words* 4) (logior 0 (ash 1 4) (ash 6 8) (ash 3 11) (ash 3 14) (ash 3 17) (ash 1 7)) ; r6 = 0xFFFFFFFF - 0xFFFFFFFF - 1, carry 0; exit
        (aref *words* 5) (logior 1 (ash 1 4) (ash 0 8) (ash 0 11))
        *prog-len* 6)
  (nvmme-start *cpu* 0 0)
  (nvmme-run *cpu*)
  (host-write-string "subb-edge ")
  (host-write-hex (aref (mme-r *cpu*) 5) 8)
  (host-write-string " ")
  (host-write-hex (aref (mme-r *cpu*) 6) 8)
  (host-write-string " carry ")
  (host-write-dec (mme-flags *cpu*))
  (host-newline)
  (setq *prog-len* 0)
  ;; branch when r0 is zero, annulled, to itself (pc + 0): never ends
  (setq *loop* (logior 7 (ash 1 5)))
  (nvmme-start *cpu* 0 0)
  (nvmme-run *cpu*)
  (report)
  ;; the same with a delay slot: the slot is the branch again
  (setq *loop* 7)
  (nvmme-start *cpu* 0 0)
  (nvmme-run *cpu*)
  (report))
