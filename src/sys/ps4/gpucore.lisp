;;;; gpucore.lisp - the PS4's GPU submissions, interrupts, and shader listing (host-agnostic).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The command processor (src/isa/pm4) runs a submitted command buffer
;;;; at once, whole: the GPU is synchronous with the CPU here, so a fence
;;;; the GPU writes is there when the submitting call returns. Its clock is
;;;; the guest's (the CPU's instructions at 1.6 GHz, scaled to the GPU's
;;;; 800 MHz). Interrupts it raised wait in *lvp* until the machine's
;;;; libraries take them (gpu-take-irq): the HLE's Gnm turns the end of
;;;; pipe into its event queues' events (src/sys/ps4/hle/gnm.lisp).
;;;; Nothing here depends on the HLE or on any host GPU API.

(in-package :sys.ps4)

(declaim (type u64 *gpu-submits*))
(defparameter *gpu-submits* 0)

(defun gpu-submit (addr dwords)
  "run the command buffer of DWORDS dwords at ADDR -> its status (+lvp-ok+, +lvp-error+)"
  (declare (type u64 addr dwords))
  (let ((g *lvp*))
    ;; the first submission finds the registers in their power-on state: the clear state
    (when (= *gpu-submits* 0) (pm4-reset g))
    (setf (lvp-clock g) (floor *cpu-insns* 2))
    (setq *gpu-submits* (+ *gpu-submits* 1))
    (let ((r (pm4-run g (wrap 32 addr) (wrap 32 dwords))))
      (say 2 "gpu: submit " (hex addr 8) " " (udec dwords) " dwords: packets " (udec (lvp-packets g))
           " draws " (udec (lvp-draws g)) " unknown " (udec (lvp-unknown g)))
      r)))

(defun gpu-take-irq ()
  "the interrupts raised since the last call (bits +irq-eop+ ...), cleared"
  (let ((i (lvp-irq *lvp*)))
    (setf (lvp-irq *lvp*) 0)
    i))

(declaim (type (simple-array u64 (256)) *gpu-listed*) (type u32 *gpu-listed-count*))
(defparameter *gpu-listed* (make-array 256 :element-type 'u64 :initial-element 0))
(defparameter *gpu-listed-count* 0)

(defmacro ps4-gcn-insn-dwords (lo)
  (let* ((pkg (find-package :isel))
         (fn (and pkg (find-symbol "GCN-INSN-DWORDS" pkg))))
    (if (and fn (fboundp fn)) `(,fn ,lo) 1)))

(defun gpu-list-program (kind address)
  "list the GCN program at ADDRESS once (to the log)"
  (declare (type u32 kind) (type u64 address))
  (when (or (= address 0) (>= *gpu-listed-count* 256)) (return-from gpu-list-program nil))
  (dotimes (i *gpu-listed-count*)
    (when (= (aref *gpu-listed* i) address) (return-from gpu-list-program nil)))
  (setf (aref *gpu-listed* *gpu-listed-count*) address)
  (setq *gpu-listed-count* (+ *gpu-listed-count* 1))
  (host-write-string (case kind (0 "gcn: vs ") (1 "gcn: ps ") (otherwise "gcn: cs "))) (host-write-hex address 8)
  (host-write-string ":")
  (let ((at (wrap 32 address)) (n 0))
    (declare (type u32 at n))
    (loop
      (when (>= n 2048) (return))
      (let* ((lo (mem-read 32 at :le)) (hi (mem-read 32 (+ at 4) :le)) (op (isa.gcn:gcn-decode lo hi)))
        (host-write-string " ")
        (isa.gcn:gcn-say-op op)
        (setq at (wrap 32 (+ at (* 4 (ps4-gcn-insn-dwords lo))))
              n (1+ n))
        (when (or (= lo #xBF810000) (< (isa.gcn::gcn-format-of lo) 0)) (return))))
    (host-newline)
    (host-write-string "gcn-words ") (host-write-hex address 8) (host-write-string ":")
    (let ((p (wrap 32 address)))
      (declare (type u32 p))
      (loop
        (when (>= p at) (return))
        (host-write-string " 0x") (host-write-hex (mem-read 32 p :le) 8)
        (setq p (wrap 32 (+ p 4))))))
  (host-newline)
  nil)
