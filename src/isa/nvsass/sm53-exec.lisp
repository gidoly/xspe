;;;; exec.lisp - SM53 as a guest: the executor, decoder, one lane's step and one warp's step with reconvergence.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after every file with DEFSM53s. A lane's step runs the 64-bit
;;;; word at its own pc where its guard holds: the predicate at 16-18
;;;; (pred), negated by bit 19 (pred-not) (ScarletNX forms.c), except for
;;;; the encodings that have no guard (*SM53-UNGUARDED*, flow.lisp).
;;;;
;;;; The scheduling words: the code starts with one, and every fourth word
;;;; from there is one (the 32 bytes from the lane's CODE hold a scheduling
;;;; word and three instructions; [MESAGM107] emitBRA moves a target that
;;;; falls on one to the word after it). They hold the hardware's issue
;;;; hints, which are not described: a lane whose next pc falls on one goes
;;;; to the word after it, whether it got there by falling through or by a
;;;; branch, a call or a pop.
;;;;
;;;; A warp step is the reconvergence (state.lisp): of the lanes launched
;;;; (the mask) that have not ended, the ones with the lowest pc run the
;;;; instruction there, each as its own lane step; the others wait. So the
;;;; lanes of a divergent branch run one side, then the other, and run
;;;; together again from the first pc where they meet (an SSY's target, a
;;;; loop's exit). This loop is where the warp width (+WARP+) enters. A
;;;; lane's exception stops the warp with the lane's pc at the instruction.

(in-package :isa.nvsass)

(defun sm53-illegal (cpu insn)
  (declare (type sm53 cpu) (type (unsigned-byte 64) insn) (ignore insn))
  (with-isa (sm53) (raise :illegal)))

(define-executor sm53-execute sm53 :illegal sm53-illegal)
(define-decoder sm53-decode sm53)

;; 1 when INSN is one of *SM53-UNGUARDED*, from their encodings' fixed bits
(defmacro sm53-unguarded-p (insn)
  `(if (or ,@(mapcar (lambda (name)
                       (let ((i (find name (isa-insn-list 'sm53) :key #'insn-name)))
                         (unless i (error "no SM53 instruction ~S" name))
                         `(= (logand ,insn ,(insn-mask i)) ,(insn-match i))))
                     *sm53-unguarded*))
       1 0))

;; the guard of INSN: 1 where it runs. The predicate at 16-18 negated by
;; bit 19; 1 for an encoding with no guard. A translator reads the same form
;; (src/isel/spvxl.lisp, :guard)
(defmacro sm53-guard (insn)
  `(if (= (sm53-unguarded-p ,insn) 1) 1 (pred-neg (bit-field ,insn 16 3) (bit-at ,insn 19))))

;; 1 when the word at PC is a scheduling word of the code at CODE
(defmacro sm53-sched-p (pc code) `(if (= (logand (wrap 64 (- ,pc ,code)) 31) 0) 1 0))

;; one lane's step at its pc: the fall-through, the instruction where the
;; guard holds, then the scheduling word skipped
(defun sm53-lane-step (cpu insn)
  (declare (type sm53 cpu) (type (unsigned-byte 64) insn))
  (with-isa (sm53)
    (setf (sm53-exc cpu) 0)
    (step-begin)
    (when (= (sm53-guard insn) 1)
      (sm53-execute cpu insn))
    (when (= (sm53-exc cpu) 0)
      (step-end)
      (when (= (sm53-sched-p (sm53-pc cpu) (sm53-code cpu)) 1)
        (setf (sm53-pc cpu) (wrap 64 (+ (sm53-pc cpu) 8)))))))

;; the warp's lanes in MASK start at the first instruction of the code at
;; CODE (a scheduling word's address; the program's code, after its SPH),
;; with REGION the program region; their stacks empty
(defun sm53-warp-start (w mask code region)
  (declare (type sm53-warp w) (type (unsigned-byte 32) mask) (type (unsigned-byte 64) code region))
  (setf (sm53-warp-mask w) mask (sm53-warp-exc w) 0 (sm53-warp-pc w) (wrap 64 (+ code 8)))
  (dotimes (lane +warp+)
    (let ((cpu (aref (sm53-warp-lanes w) lane)))
      (setf (sm53-pc cpu) (wrap 64 (+ code 8)) (sm53-code cpu) code (sm53-region cpu) region
            (sm53-crs-depth cpu) 0 (sm53-done cpu) 0 (sm53-killed cpu) 0 (sm53-exc cpu) 0)))
  nil)

;; 1 when lane LANE of W was launched and has not ended
(defmacro sm53-live-p (w lane)
  `(and (= (bit-at (sm53-warp-mask ,w) ,lane) 1)
        (= (sm53-done (aref (sm53-warp-lanes ,w) ,lane)) 0)))

;; one step of the warp: the live lanes at the lowest pc run its
;; instruction. 1 when it ran, 0 when no lane is live or a lane's exception
;; stopped the warp before
(defun sm53-warp-step (w)
  (declare (type sm53-warp w))
  (let ((pc 0) (any 0))
    (declare (type (unsigned-byte 64) pc) (type (unsigned-byte 1) any))
    (dotimes (lane +warp+)
      (when (sm53-live-p w lane)
        (let ((p (sm53-pc (aref (sm53-warp-lanes w) lane))))
          (when (or (= any 0) (< p pc)) (setf pc p any 1)))))
    (if (or (= any 0) (/= (sm53-warp-exc w) 0))
        0
        (let ((insn (with-isa (sm53) (mem 64 pc))))
          (setf (sm53-warp-pc w) pc)
          (dotimes (lane +warp+)
            (when (and (= (sm53-warp-exc w) 0) (sm53-live-p w lane))
              (let ((cpu (aref (sm53-warp-lanes w) lane)))
                (when (= (sm53-pc cpu) pc)
                  (sm53-lane-step cpu insn)
                  (setf (sm53-warp-exc w) (sm53-exc cpu))))))
          1))))

;; steps until no lane is live, an exception, or LIMIT steps: the steps run
(defun sm53-warp-run (w limit)
  (declare (type sm53-warp w) (type (unsigned-byte 32) limit))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (and (< n limit) (= (sm53-warp-step w) 1)) do (setf n (+ n 1)))
    n))

;; The modifiers a translator plans together (GUEST-FRONT's COMBINE), on top of each one alone: the sets a
;; Switch game's 8248 programs set at once, found there as first refusals (an FFMA negated and saturated, an
;; FADD or F2F negated or rounded to an integer under FTZ, a TEXS of floats with no second destination).
;; Every pair of changes would be every field's: an IADD3's searched past ctil's cons container.
(defparameter *sm53-modifier-sets*
  '((neg-b sat) (neg-c sat) (neg-a sat) (abs-a sat) (abs-b sat)
    (neg-b ftz) (neg-a ftz) (abs-a ftz) (abs-b ftz) (ftz half) (ftz abs-b neg-b) (sat ftz)
    (neg-a neg-b ftz) (ftz int-rnd) (int-rnd sat) (neg-b int-rnd) (abs-b int-rnd)
    (fmz sat) (fmz neg-b) (fmz neg-c) (abs-a neg-b) (neg-b neg-c)
    (fp32 rd2)
    (aoffi ms) (lod aoffi) (aoffi dc) (lod aoffi dc)
    (ftz neg-b signed) (ftz abs-b signed) (ftz abs-b neg-b signed)
    (hi a-signed b-signed)))
