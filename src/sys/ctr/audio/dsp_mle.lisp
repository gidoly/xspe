;;;; dsp_mle.lisp - CEVA XpertTeak DSP execution in XSPE_MODE=mle alongside HLE ARM11 kernel/services.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In MLE mode, dsp::DSP LoadComponent parses a DSP1 (.cdc) component binary, loads its program
;;;; segments into CEVA IMEM (#x00000000, 256K u16 words) and data segments into CEVA DMEM
;;;; (mirrored to ARM11 DSP DRAM #x1FF40000..#x1FF5FFFF, 128 KiB), and steps the real isa.ceva
;;;; XpertTeak core. Empty stand-in DSP1 components (0 segments) leave *MLE-DSP-LOADED* = 0 so
;;;; the HLE audio pipeline stays active for homebrew without a firmware dump.

(in-package :sys.ctr.hle)

(defconstant +mle-dsp-imem+ #x00000000)                ; CEVA IMEM flat window (512 KiB)
(defconstant +mle-dsp-dram+ (+ +dspram-base+ #x40000)) ; ARM11 DSP DRAM view (#x1FF40000..#x1FF5FFFF, 128 KiB)
(defconstant +dsp1-magic+ #x31505344)                  ; "DSP1" LE

(declaim (type isa.ceva:ceva *mle-dsp*)
         (type u64 *mle-dsp-insns*)
         (type u32 *mle-dsp-loaded* *mle-dsp-pcfg* *mle-dsp-psts*
                    *mle-dsp-psem* *mle-dsp-pmask* *mle-dsp-sem*)
         (type (simple-array u16 (3)) *mle-dsp-cmd* *mle-dsp-rep*))

(defparameter *mle-dsp* (isa.ceva:make-ceva))
(defparameter *mle-dsp-insns* 0)
(defparameter *mle-dsp-loaded* 0)
(defparameter *mle-dsp-pcfg* 1)
(defparameter *mle-dsp-psts* 0)
(defparameter *mle-dsp-psem* 0)
(defparameter *mle-dsp-pmask* 0)
(defparameter *mle-dsp-sem* 0)
(defparameter *mle-dsp-cmd* (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *mle-dsp-rep* (make-array 3 :element-type 'u16 :initial-element 0))

(defun dsp-mle-sync-dmem-in ()
  "Mirror ARM11 DSP DRAM (#x1FF40000..#x1FF5FFFF, 128 KiB) into (isa.ceva:ceva-dmem *mle-dsp*)."
  (let ((dm (isa.ceva:ceva-dmem *mle-dsp*)))
    (dotimes (i 65536)
      (setf (aref dm i) (rd16 (+ +mle-dsp-dram+ (* i 2))))))
  nil)

(defun dsp-mle-sync-dmem-out ()
  "Mirror (isa.ceva:ceva-dmem *mle-dsp*) back to ARM11 DSP DRAM (#x1FF40000..#x1FF5FFFF, 128 KiB)."
  (let ((dm (isa.ceva:ceva-dmem *mle-dsp*)))
    (dotimes (i 65536)
      (wr16 (+ +mle-dsp-dram+ (* i 2)) (aref dm i))))
  nil)

(defun dsp-mle-update-irq ()
  "Signal registered dsp::DSP interrupt events when unmasked semaphore or reply bits are set."
  (when (/= (logandc2 *mle-dsp-sem* *mle-dsp-pmask*) 0)
    (signal-obj (aref *dsp-irq* 0))
    (unless (= *dsp-sem* 0) (signal-obj *dsp-sem*)))
  (when (/= (logand *mle-dsp-psts* #x1C00) 0)
    (signal-obj (aref *dsp-irq* 1))
    (dsp-interrupt 2))
  nil)

(defun dsp-hw-active-p () *mle-dsp-loaded*)

(defun dsp-hw-reset ()
  (setq *mle-dsp-insns* 0 *mle-dsp-loaded* 0 *mle-dsp-pcfg* 1
        *mle-dsp-psts* 0 *mle-dsp-psem* 0 *mle-dsp-pmask* 0 *mle-dsp-sem* 0)
  (dotimes (i 3)
    (setf (aref *mle-dsp-cmd* i) 0 (aref *mle-dsp-rep* i) 0))
  (isa.ceva:ceva-reset *mle-dsp*)
  nil)

(defun dsp-hw-step (steps)
  "Step the CEVA XpertTeak DSP in MLE mode, syncing DMEM and APBP mailbox replies."
  (declare (type u32 steps))
  (when (and (= *mle-dsp-loaded* 1) (not (logbitp 0 *mle-dsp-pcfg*))
             (= (isa.ceva:ceva-stop *mle-dsp*) 0))
    (dsp-mle-sync-dmem-in)
    (dotimes (i steps)
      (when (= (isa.ceva:ceva-stop *mle-dsp*) 0)
        (isa.ceva:ceva-step *mle-dsp*)
        (setq *mle-dsp-insns* (+ *mle-dsp-insns* 1))))
    (let ((dm (isa.ceva:ceva-dmem *mle-dsp*)))
      (when (= (aref dm #xF000) #x5A5A)
        (setf (aref dm #xF000) 0
              (aref *mle-dsp-rep* 0) (aref dm #xF001)
              (aref *mle-dsp-rep* 1) (aref dm #xF002)
              (aref *mle-dsp-rep* 2) (aref dm #xF003))
        (setq *mle-dsp-psts* (logior *mle-dsp-psts* #x1C00)
              *mle-dsp-sem* (logior *mle-dsp-sem* 1))
        (dsp-mle-update-irq)))
    (dsp-mle-sync-dmem-out))
  nil)

(defun dsp-hw-load-component (ea size prog-mask data-mask)
  "Load a DSP1 (.cdc) component at guest address EA (SIZE bytes) into CEVA IMEM/DMEM -> 1 loaded."
  (declare (type u32 ea size prog-mask data-mask) (ignore prog-mask data-mask))
  (dsp-hw-reset)
  (when (and (/= ea 0) (>= size #x120) (= (rd32 (+ ea #x100)) +dsp1-magic+))
    (let ((nseg (min (rd8 (+ ea #x10E)) (min 10 (floor (- size #x120) #x30))))
          (dm (isa.ceva:ceva-dmem *mle-dsp*)))
      (declare (type u32 nseg))
      (when (> nseg 0)
        (dotimes (s nseg)
          (let* ((hdr (+ ea #x120 (* s #x30)))
                 (off (rd32 hdr))
                 (addr (rd32 (+ hdr 4)))
                 (bytes (rd32 (+ hdr 8)))
                 (kind (rd8 (+ hdr #x0F)))
                 (words (ash bytes -1)))
            (declare (type u32 hdr off addr bytes kind words))
            (when (and (> words 0) (<= off size) (<= bytes (- size off)))
              (cond
                ((or (= kind 0) (= kind 1))
                 (dotimes (w words)
                   (let ((wa (logand (+ addr w) #x3FFFF)))
                     (declare (type u32 wa))
                     (wr16 (+ +mle-dsp-imem+ (* wa 2)) (rd16 (+ ea off (* w 2)))))))
                ((= kind 2)
                 (dotimes (w words)
                   (let ((wa (logand (+ addr w) #xFFFF))
                         (val (rd16 (+ ea off (* w 2)))))
                     (declare (type u32 wa val))
                     (setf (aref dm wa) val)
                     (wr16 (+ +mle-dsp-dram+ (* wa 2)) val))))))))
        (isa.ceva:ceva-start *mle-dsp* 0)
        (setq *mle-dsp-pcfg* 0 *mle-dsp-loaded* 1)
        (when (= *dsp-next* 0) (setq *dsp-next* (+ *ticks* +dsp-frame-ticks+)))
        (dsp-hw-step 256))))
  1)

(defun dsp-hw-unload-component ()
  (dsp-hw-reset)
  nil)

(defun dsp-hw-set-semaphore (val)
  (declare (type u32 val))
  (setq *mle-dsp-psem* (logior *mle-dsp-psem* (logand val #xFFFF)))
  nil)

(defun dsp-hw-set-semaphore-mask (mask)
  (declare (type u32 mask))
  (setq *mle-dsp-pmask* (logand mask #xFFFF))
  (dsp-mle-update-irq)
  nil)

(defun dsp-hw-recv-data (reg)
  (declare (type u32 reg))
  (if (= *mle-dsp-loaded* 1)
      (if (< reg 3)
          (progn
            (setq *mle-dsp-psts* (logandc2 *mle-dsp-psts* (ash #x0400 reg)))
            (aref *mle-dsp-rep* reg))
          0)
      (if (= *dsp-state* 1) 0 1)))

(defun dsp-hw-recv-data-ready-p (reg)
  (declare (type u32 reg))
  (if (= *mle-dsp-loaded* 1)
      (if (and (< reg 3) (/= (logand *mle-dsp-psts* (ash #x0400 reg)) 0)) 1 0)
      1))

(defun dsp-hw-send-data (reg val)
  (declare (type u32 reg val))
  (when (and (= *mle-dsp-loaded* 1) (< reg 3))
    (setf (aref *mle-dsp-cmd* reg) (logand val #xFFFF))
    (setq *mle-dsp-psts* (logior *mle-dsp-psts* (ash #x2000 reg))))
  nil)

(defun dsp-hw-send-data-empty-p (reg)
  (declare (type u32 reg))
  (if (= *mle-dsp-loaded* 1)
      (if (and (< reg 3) (= (logand *mle-dsp-psts* (ash #x2000 reg)) 0)) 1 0)
      1))

(defun dsp-hw-get-semaphore ()
  (if (= *mle-dsp-loaded* 1) *mle-dsp-sem* 0))
