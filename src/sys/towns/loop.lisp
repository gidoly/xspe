;;;; loop.lisp - FM Towns Marty reset, boot, step and frame execution loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.towns)

(defun towns-reset ()
  "Reset CPU, scheduler, video, I/O hardware, RAM and Towns OS HLE state."
  (sched-reset)
  (video-reset)
  (hw-reset)
  (bus-reset)
  (dos-reset)
  (i386-cache-flush)
  (i386-reset *cpu*)
  (setq *entry-pc* +default-load+ *entry-sp* +default-sp+ *image-fmt* 0 *image-size* 0)
  nil)

(defun towns-boot ()
  "Initialise flat 32-bit protected mode for the loaded image."
  (dos-setup-pmode *cpu* *entry-pc* *entry-sp*)
  (i386-cache-flush)
  nil)

(defun trap-eip-p (pc)
  (declare (type u32 pc))
  (and (>= pc +trap-base+) (< pc (+ +trap-base+ (* +trap-count+ 4)))))

(defun towns-step ()
  "Execute one IA-32 instruction (or IDT HLE trap). Returns 0=ok, 1=halted/idle, 2=exit, 3=fault."
  (when (/= *towns-stop* 0)
    (return-from towns-step *towns-stop*))
  (let ((pc (i386-eip *cpu*)))
    (declare (type u32 pc))
    (cond
      ;; IDT trap gate hit -> dispatch Towns OS / Phar Lap / TBIOS HLE
      ((trap-eip-p pc)
       (let ((vec (ash (- pc +trap-base+) -2)))
         (declare (type u32 vec))
         (dos-handle-int *cpu* vec)
         (setq *ticks* (+ *ticks* 8))
         (if (= *towns-stop* 2) 2 0)))
      ;; CPU halted via HLT -> idle until next frame
      ((/= (i386-halted *cpu*) 0)
       1)
      ;; Normal IA-32 system-level instruction step
      (t
       (let ((st (i386-step *cpu*)))
         (declare (type u32 st))
         (setq *insns* (+ *insns* 1) *ticks* (+ *ticks* 4))
         (cond
           ((or (= st +i386-ok+) (= st +i386-delivered+))
            (if (/= *towns-stop* 0) *towns-stop* 0))
           (t
            (say 0 "towns: cpu stop " (udec st) " at eip=" (hex (i386-eip *cpu*) 8)
                 " fault=" (udec (i386-fault *cpu*)))
            (setq *towns-stop* 3)
            3)))))))

(defun towns-run-frame ()
  "Run one 60 Hz frame slice and present the framebuffer unless the program exited or faulted."
  (let ((before-frames *frames*)
        (exited 0))
    (declare (type u64 before-frames) (type u8 exited))
    (run-until-frame-end (*towns-stop* *frame-done* *insns* *insn-limit* *frames* 0)
        (let ((r (towns-step)))
          (declare (type u8 r))
          (cond
            ((= r 1)
             ;; HLT idle: advance directly to VBlank and wake CPU
             (setq *ticks* *next-vblank* *frame-done* 1)
             (setf (i386-halted *cpu*) 0))
            ((>= r 2)
             (setq exited r *frame-done* 1)
             (return))
            ((>= *ticks* *next-vblank*)
             (setq *frame-done* 1))))
      (setq *next-vblank* (+ *next-vblank* +frame-ticks+))
      ;; If TBIOS INT 90h didn't already present a frame during this slice, present now
      (when (and (= *frames* before-frames) (/= *towns-stop* 3))
        (setq *frames* (+ *frames* 1) *vblanks* (+ *vblanks* 1))
        (towns-present-frame)))
    (when (and (= *towns-stop* 0) (/= *frame-limit* 0) (>= *frames* *frame-limit*))
      (setq *towns-stop* 1))
    (when (/= exited 0)
      (setq *towns-stop* exited)))
  *towns-stop*)

(defun towns-run ()
  "Run until *FRAME-LIMIT* is reached, *INSN-LIMIT* is hit, the program exits, or a fault occurs."
  (loop while (= *towns-stop* 0) do
    (towns-run-frame))
  *towns-stop*)
