;;;; tsec.lisp - Tegra's TSEC: a Falcon microcontroller's host interface, its DMA into IMEM and DMEM, its mailboxes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As [HEKATE] bdk/sec/tsec.c and tsec_t210.h drive it (the T210 TRM "TSEC",
;;;; not read here: *unverified* beyond that use). Registers by byte:
;;;;
;;;;   1010h IRQMSET, 101Ch IRQDEST: kept
;;;;   1040h MAILBOX0, 1044h MAILBOX1: words the host and the Falcon share
;;;;   1048h ITFEN: kept
;;;;   1100h CPUCTL: STARTCPU (1) starts the Falcon at BOOTVEC; HALTED (4)
;;;;   1104h BOOTVEC
;;;;   1110h DMATRFBASE (the external base, in 256-byte units), 1114h
;;;;   DMATRFMOFFS (the offset in IMEM or DMEM), 111Ch DMATRFFBOFFS (the
;;;;   offset from the base), 1118h DMATRFCMD: IMEM (4) or DMEM, the size
;;;;   (10:8, 6: 256 bytes); writing it moves the bytes; IDLE (1) reads 1
;;;;
;;;; The DMA is described: IMEM (32 KiB) and DMEM (16 KiB) receive what it
;;;; moves (the sizes *unverified*). The Falcon itself is not: its ISA is
;;;; not in src/isa, and the firmware it runs is signed and needs keys the
;;;; model does not have. STARTCPU is refused (said once): the Falcon halts
;;;; at once (CPUCTL HALTED) and leaves the mailboxes as they were, so a
;;;; driver that waits for a mailbox times out, as on a TSEC that fails.
;;;;
;;;; An HLE answer, for now (an open issue: whether the TSEC stays HLE is
;;;; not decided; src/sys/nx/README.md): with ANSWER set (the board sets it
;;;; when it has the keys a keygen firmware leaves, sys/nx --keys), STARTCPU
;;;; halts the Falcon with MAILBOX1 B0B0B0B0h, what Atmosphere's fusee
;;;; takes for its tsec_keygen's success ([AMS] libexosphere tsec_api.cpp),
;;;; and counts the answer in ANSWERED; the board puts the keys where the
;;;; firmware would. Nothing of the firmware is run or checked.

(in-package :dev.soc.tegra)

(defstruct (tegra-tsec (:include dev) (:conc-name ttsec-))
  (imem (make-array #x8000 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32768)))
  (dmem (make-array #x4000 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (16384)))
  (irqstat 0 :type (unsigned-byte 32))     ; Falcon IRQSTAT (1008h, UNVERIFIED)
  (irqmask 0 :type (unsigned-byte 32))     ; Falcon IRQMASK (1018h, UNVERIFIED)
  (answer 0 :type (unsigned-byte 32))      ; 1: STARTCPU answered as a keygen firmware succeeds (HLE)
  (answered 0 :type (unsigned-byte 32)))   ; the STARTCPUs so answered

(defmacro ttsec-r (t0 off) `(dev-reg ,t0 ,off))

(defun ttsec-update-irq (ts)
  (declare (type tegra-tsec ts))
  (setf (dev-irq ts) (if (/= (logand (ttsec-irqstat ts) (ttsec-irqmask ts)) 0) 1 0))
  nil)

(defun ttsec-reset (ts)
  (declare (type tegra-tsec ts))
  (dev-reset ts)
  (dotimes (i #x8000) (setf (aref (ttsec-imem ts) i) 0))
  (dotimes (i #x4000) (setf (aref (ttsec-dmem ts) i) 0))
  (setf (ttsec-irqstat ts) 0 (ttsec-irqmask ts) 0 (ttsec-answered ts) 0 (dev-irq ts) 0)
  nil)

(defun ttsec-dma (ts)
  "DMATRFCMD's transfer: from ((DMATRFBASE1 << 40) + DMATRFBASE * 256 + DMATRFFBOFFS) to IMEM or DMEM at DMATRFMOFFS"
  (declare (type tegra-tsec ts))
  (let* ((cmd (ttsec-r ts #x1118)) (n (ash 4 (ldb (byte 3 8) cmd)))
         (src (+ (ash (ttsec-r ts #x112C) 40) (* 256 (ttsec-r ts #x1110)) (ttsec-r ts #x111C)))
         (dst (ttsec-r ts #x1114)))
    (if (logbitp 4 cmd)
        (dotimes (i n) (setf (aref (ttsec-imem ts) (logand (+ dst i) #x7FFF)) (dev-dma-read8 (+ src i))))
        (dotimes (i n) (setf (aref (ttsec-dmem ts) (logand (+ dst i) #x3FFF)) (dev-dma-read8 (+ src i))))))
  nil)

(defun ttsec-read (ts off)
  (declare (type tegra-tsec ts) (type u32 off))
  (cond ((= off #x1008) (ttsec-irqstat ts))
        ((= off #x1018) (ttsec-irqmask ts))
        ((= off #x104C) 0)                                  ; FALCON_IDLESTATE: idle (alula/tegra_slopemu tsec.c, UNVERIFIED)
        ((= off #x1118) (logior (ttsec-r ts off) 2))
        (t (dev-read ts off))))

(defun ttsec-write (ts off v mask)
  (declare (type tegra-tsec ts) (type u32 off v mask))
  (let ((w (logand v mask)))
    (declare (type u32 w))
    (cond ((= off #x1000) (setf (ttsec-irqstat ts) (logior (ttsec-irqstat ts) w)) (ttsec-update-irq ts))
          ((= off #x1004) (setf (ttsec-irqstat ts) (logand (ttsec-irqstat ts) (wrap 32 (lognot w)))) (ttsec-update-irq ts))
          ((or (= off #x1008) (= off #x1018)) nil)
          ((= off #x1010) (setf (ttsec-irqmask ts) (logior (ttsec-irqmask ts) w)) (ttsec-update-irq ts))
          ((= off #x1014) (setf (ttsec-irqmask ts) (logand (ttsec-irqmask ts) (wrap 32 (lognot w)))) (ttsec-update-irq ts))
          (t
           (dev-store ts off v mask)
           (cond ((= off #x1118) (ttsec-dma ts))
                 ((and (= off #x1100) (logbitp 1 (ttsec-r ts off)) (= (ttsec-answer ts) 1))
                  (dev-refuse ts 1 "tegra tsec: HLE: STARTCPU answered as a keygen firmware succeeds (MAILBOX0 0h, MAILBOX1 B0B0B0B0h), "
                              "the firmware not run (an open issue)")
                  (setf (ttsec-r ts #x1040) 0 (ttsec-r ts #x1044) #xB0B0B0B0 (ttsec-r ts off) #x10
                        (ttsec-answered ts) (+ (ttsec-answered ts) 1)
                        (ttsec-irqstat ts) (logior (ttsec-irqstat ts) #x10))
                  (ttsec-update-irq ts))
                 ((and (= off #x1100) (logbitp 1 (ttsec-r ts off)))
                  (dev-refuse ts 0 "tegra tsec: the Falcon is not described (no ISA, signed firmware): it halts at once")
                  (setf (ttsec-r ts off) #x10
                        (ttsec-irqstat ts) (logior (ttsec-irqstat ts) #x10))
                  (ttsec-update-irq ts))))))
  nil)
