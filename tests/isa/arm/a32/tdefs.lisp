;; The helpers of the AArch32 tests after a32_sem (sync.lisp, vfp.lisp,
;; neon.lisp, a9.lisp): each case is a word that llvm-mc (LLVM 23.1.5,
;; --triple=armv8a or thumbv8a, -mattr=+neon,+vfp4,+d32,+fp-armv8; the a9
;; cases --triple=armv7a -mattr=+neon,+vfp3,+d32) gave for the assembly
;; above it, run by the step at the pc 0x1000; the values are worked out by
;; hand from the Arm ARM's pseudocode (the Sail that gen/stubs.lisp quotes).
;; The state carries over from one case to the next.
(in-package :isa.a32)

(defvar *fails* 0)
(defvar *cpu* (make-arm))
(defconstant +p+ #x1000)

(defun want (what got expected)
  (format t "~44A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun rr (n) (aref (arm-r *cpu*) n))
(defun setr (n v) (setf (aref (arm-r *cpu*) n) v))
(defun nzcv () (ldb (byte 4 28) (arm-cpsr *cpu*)))
(defun flags (v) (setf (arm-cpsr *cpu*) (dpb v (byte 4 28) (arm-cpsr *cpu*))))
(defun exc () (arm-exc *cpu*))
(defun wmem (a v) (mem-write 32 a v :le))
(defun rmem (a) (mem-read 32 a :le))

;; the FP and Advanced SIMD registers: D, S (the halves of D0-D15), Q (D2n+1:D2n)
(defun dd (n) (aref (arm-d *cpu*) n))
(defun setd (n v) (setf (aref (arm-d *cpu*) n) v))
(defun ss (n) (ldb (byte 32 (* 32 (logand n 1))) (aref (arm-d *cpu*) (ash n -1))))
(defun sets (n v)
  (setf (aref (arm-d *cpu*) (ash n -1)) (dpb v (byte 32 (* 32 (logand n 1))) (aref (arm-d *cpu*) (ash n -1)))))
(defun qq-hi (n) (dd (+ (* 2 n) 1)))
(defun qq-lo (n) (dd (* 2 n)))
(defun setq2 (n hi lo) (setd (+ (* 2 n) 1) hi) (setd (* 2 n) lo))
(defun fpscr () (arm-fpscr *cpu*))
(defun setfpscr (v) (setf (arm-fpscr *cpu*) v))

(defun insn-of (set i) (insn-name (find i (isa-insns (find-isa set)) :key #'insn-index)))

;; WORD must decode as NAME (nil: as no instruction of the model; :any, as
;; any, a word with cond 1111 that an encoding with a cond field takes and
;; finds UNDEFINED); run it at +P+ in A32
(defun run (word name)
  (let* ((i (if (= (ash word -28) 15) (a32-uncond-decode word) (a32-decode word)))
         (want-i (if (and name (not (eq name :any))) (insn-index (find name (isa-insns (find-isa 'a32)) :key #'insn-name)) -1)))
    (unless (cond ((eq name :any) t)
                  (name (= i want-i))
                  (t (not (find i (isa-insns (find-isa 'a32)) :key #'insn-index))))
      (format t "~8,'0X does not decode as ~A~%" word name)
      (incf *fails*)))
  (setf (arm-cpsr *cpu*) (dpb 0 (byte 1 5) (arm-cpsr *cpu*)))
  (setf (arm-exc *cpu*) 0 (arm-pc *cpu*) +p+)
  (wmem +p+ word)
  (arm-step *cpu*))

;; HALVES at +P+ in Thumb, outside an IT block, decoding as NAME; one step
(defun run-t (halves name)
  (let* ((h0 (first halves))
         (wide (>= (ash h0 -11) #b11101))
         (set (if wide 't32 't16))
         (i (if wide (t32-decode (logior (ash h0 16) (second halves))) (t16-decode h0))))
    (unless (cond ((eq name :any) t)
                  (name (= i (insn-index (find name (isa-insns (find-isa set)) :key #'insn-name))))
                  (t (not (find i (isa-insns (find-isa set)) :key #'insn-index))))
      (format t "~4,'0X does not decode as ~A~%" h0 name)
      (incf *fails*)))
  (setf (arm-cpsr *cpu*) (dpb 1 (byte 1 5) (dpb 0 (byte 6 10) (dpb 0 (byte 2 25) (arm-cpsr *cpu*)))))
  (setf (arm-exc *cpu*) 0 (arm-pc *cpu*) +p+)
  (let ((a +p+))
    (dolist (h halves)
      (mem-write 16 a h :le)
      (setq a (+ a 2))))
  (arm-step *cpu*))

;; the encodings with semantics, per set (printed at the end of a file):
;; the Sail's encodings, and the instructions the model defines (the hand
;; written encodings of the older models, SWP, the BL halves, priv.lisp's,
;; among them)
(defun finish ()
  (dolist (set '(a32 t32 t16))
    (format t "~D ~A encodings, ~D with semantics~%"
            (count-if (lambda (e) (and (eq (third e) set) (fourth e))) (a32-encodings))
            set (length (isa-insns (find-isa set)))))
  (format t "~:[FAIL~;PASS~]~%" (= *fails* 0)))
