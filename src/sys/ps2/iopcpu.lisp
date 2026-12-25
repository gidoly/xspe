;;;; iopcpu.lisp - the IOP's R3000A in the machine: its memory map and its interrupt controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The IOP is the PS1's CPU family: the r3000a model of src/isa/mips (its
;;;; load delay, cop0r3k.lisp's coprocessor 0), which the PS1 machine runs
;;;; too, at 36.864 MHz, an eighth of the EE's clock [PS2TEK] "IOP". It has
;;;; no GTE. Its memory map [PS2TEK] "IOP Memory Map", physical (kseg0 and
;;;; kseg1 mirror it, the top three bits dropped):
;;;;
;;;;   #x00000000  2 MiB RAM, mirrored up to #x007FFFFF (flat: +IOP-FLAT+,
;;;;               where the EE sees it at #x1C000000)
;;;;   #x1F800000  1 KiB scratchpad (flat: +IOP-SPR-FLAT+)
;;;;   #x1F801000  I/O; here the interrupt controller [PS2TEK] "IOP
;;;;               Interrupts": #x1F801070 I_STAT (a write of 0 to a bit
;;;;               clears it, as the PS1's), #x1F801074 I_MASK, #x1F801078
;;;;               I_CTRL (bit 0 lets the controller interrupt the CPU; a read
;;;;               gives it and clears it). The CPU's Cause.IP2 is
;;;;               I_STAT & I_MASK /= 0 with I_CTRL set. The DMA controller's
;;;;               registers, kept (IOP-DMA-WRITE); the root counters
;;;;               (iopcnt.lisp); the SIO2 (sio2.lisp); the USB host
;;;;               controller (usb.lisp); the i.LINK controller
;;;;               (ilink.lisp). Other registers read 0
;;;;               and keep nothing: counted, and said at --log 1 (TODO: SIF,
;;;;               SPU2, CDVD, each with its step)
;;;;   #x1FC00000  the boot ROM: absent (the kernel is HLE), reads 0
;;;;
;;;; Both CPUs use src/isa/mips's one bus: *IOP-BUS* (mem.lisp) is 1 while
;;;; the IOP runs, and mem.lisp's bus functions then turn to IOP-BUS-READ and
;;;; IOP-BUS-WRITE.
;;;;
;;;; The kernel is HLE: its traps, guest calls and exceptions are
;;;; src/os/ps2/iop/trap.lisp, the run loop ioprun.lisp.
;;;;
;;;; Time: the IOP's clock (*IOP-CYCLES*) counts a cycle a step (an
;;;; approximation, as the EE's: the R3000A's stalls are not modelled), or
;;;; the instructions of a run of recompiled blocks at once (src/rec/ps2.lisp). With
;;;; no thread to run the IOP idles: its clock goes on to the next thing due
;;;; (a delay, iopthr.lisp), and an interrupt runs its handlers from there.

(in-package :sys.ps2)

(defconstant +iop-spr-flat+ #x1C200000)  ; the IOP's scratchpad in the flat memory
(defconstant +iop-trap-base+ #x1000)
(defconstant +iop-trap-end+ #x9000)
(defconstant +iop-trap-exception+ #x1000)
(defconstant +iop-trap-return+ #x1004)
(defconstant +iop-trap-thread-exit+ #x1008) ; a thread's function returned (ExitThread)
(defconstant +iop-trap-start-return+ #x100C) ; a module's entry returned (iopk.lisp)
(defconstant +iop-trap-cdvdman+ #x1018)  ; cdvdman's interrupt handler of the CDVD line (iopk2.lisp)
(defconstant +iop-trap-timrman+ #x101C)  ; timrman's interrupt handler of a counter (iopk2.lisp)
(defconstant +iop-trap-intrman-dma+ #x1020) ; intrman's handler of the DMA line (iopk.lisp)
(defconstant +iop-trap-sifman+ #x1024)  ; sifman's handler of SIF0's channel (iopsif.lisp)
(defconstant +iop-trap-sifcmd+ #x1028)  ; sifcmd's handler of SIF1's channel (iopsif.lisp)
(defconstant +iop-trap-vblank-start+ #x102C) ; vblank's handler of the VBLANK start line (iopk2.lisp)
(defconstant +iop-trap-vblank-end+ #x1030)   ; and of the VBLANK end line
(defconstant +iop-trap-first-lib+ 16)    ; the first slot of the libraries' functions
(defconstant +iop-intr-stack+ #x0000F000) ; the kernel's stack while an interrupt handler runs

(declaim (type mips *iop*))
(defvar *iop* (make-mips) "the IOP's R3000A")

(declaim (type (unsigned-byte 32) *iop-istat* *iop-imask* *iop-ictrl* *iop-io-unknown* *iop-io-said*
               *iop-syscalls* *iop-last-syscall* *iop-intrs*)
         (type (unsigned-byte 64) *iop-insns*))
(defparameter *iop-istat* 0)
(defparameter *iop-imask* 0)
(defparameter *iop-ictrl* 0)
(defparameter *iop-io-unknown* 0)        ; accesses to registers not modelled yet
(defparameter *iop-io-said* 0)           ; how many of them were said (the first 16, --log 1)
(defparameter *iop-syscalls* 0)
(defparameter *iop-last-syscall* 0)      ; the code of the last syscall
(defparameter *iop-intrs* 0)             ; interrupts taken
(defparameter *iop-insns* 0)
(declaim (type (unsigned-byte 64) *iop-ee-mark*))
(defparameter *iop-ee-mark* 0)           ; the EE's clock the IOP has caught up to (run.lisp)

;;; ---- the memory map ----------------------------------------------------------------------------

(defun iop-flat (p)
  "the flat address of the IOP's physical P when it is memory (RAM or scratchpad), else 0"
  (declare (type (unsigned-byte 32) p))
  (cond ((< p #x00800000) (+ +iop-flat+ (logand p (- +iop-size+ 1))))
        ((and (>= p #x1F800000) (< p #x1F800400)) (+ +iop-spr-flat+ (- p #x1F800000)))
        (t 0)))

;; the SPU2's registers are halfwords: a byte is a lane of one, a word is two
(defun iop-spu2-read-lanes (off bytes)
  (declare (type (unsigned-byte 32) off bytes))
  (with-time-bucket (:dev-exit)
    (case bytes
      (2 (iop-spu2-read16 off))
      (1 (ldb (byte 8 (* 8 (logand off 1))) (iop-spu2-read16 (logand off #xFFFFFFFE))))
      (t (logior (iop-spu2-read16 off) (ash (iop-spu2-read16 (+ off 2)) 16))))))

(defun iop-spu2-write-lanes (off bytes v)
  (declare (type (unsigned-byte 32) off bytes v))
  (with-time-bucket-void (:dev-exit)
    (case bytes
      (2 (iop-spu2-write16 off v))
      (1 (let* ((a (logand off #xFFFFFFFE)) (old (iop-spu2-read16 a)))
           (iop-spu2-write16 a (dpb (logand v #xFF) (byte 8 (* 8 (logand off 1))) old))))
      (t (iop-spu2-write16 off (logand v #xFFFF))
         (iop-spu2-write16 (+ off 2) (ash v -16)))))
  nil)

;; the I/O registers are words: a narrower write reads one and writes it back with its lanes changed
(defun iop-io-write-lanes (off bytes v)
  (declare (type (unsigned-byte 32) off bytes v))
  (with-time-bucket-void (:dev-exit)
    (let ((p (+ #x1F801000 off)))
      (declare (type (unsigned-byte 32) p))
      (if (= bytes 4)
          (iop-io-write32 p v)
          (let* ((a (logand p #xFFFFFFFC)) (sh (* 8 (logand p 3))))
            (iop-io-write32 a (dpb v (byte (* 8 bytes) sh) (iop-io-read32 a)))))))
  nil)

;; the USB controller takes a narrower write by its byte lanes (usb.lisp): a word read and written back would
;; clear or set what its set and clear registers hold
(defun iop-usb-write-lanes (off bytes v)
  (declare (type (unsigned-byte 32) off bytes v))
  (with-time-bucket-void (:dev-exit)
    (let ((p (+ #x1F801600 off)))
      (declare (type (unsigned-byte 32) p))
      (if (= bytes 4)
          (iop-usb-write32 p v #xFFFFFFFF)
          (let ((sh (* 8 (logand p 3))))
            (iop-usb-write32 (logand p #xFFFFFFFC) (wrap 32 (ash v sh))
                             (wrap 32 (ash (if (= bytes 1) #xFF #xFFFF) sh)))))))
  nil)

;; by physical address (the top three bits are not decoded); a CPU access is aligned. What no line has is said and
;; counted as a register not modelled
(defbusmap iop-map (:bits 29 :order :le :sizes (8 16 32) :aligned t
                    :default (:read (progn (iop-io-unmodelled a 0) 0) :write (iop-io-unmodelled a 1)))
  (ram  #x00000000 #x800000 :ram +iop-flat+ :mirror #x200000)
  (spr  #x1F800000 #x400    :ram +iop-spr-flat+)
  (usb  #x1F801600 #x5C     :write iop-usb-write-lanes :share 100)
  (io   #x1F801000 #xF000   :read (ash (iop-io-read32 (logand a #x1FFFFFFC)) (- (* 8 (logand a 3))))
                            :write iop-io-write-lanes :share 1000)
  (spu2 #x1F900000 #x800    :read iop-spu2-read-lanes :write iop-spu2-write-lanes :share 100))

(defun iop-bus-read (bits va)
  "a read of BITS (8, 16, 32) at the IOP's VA, little-endian"
  (declare (type (unsigned-byte 8) bits) (type (unsigned-byte 32) va))
  (case bits (8 (iop-map-read8 va)) (16 (iop-map-read16 va)) (t (iop-map-read32 va))))

(defun iop-bus-write (bits va v)
  "a write of BITS of V at the IOP's VA"
  (declare (type (unsigned-byte 8) bits) (type (unsigned-byte 32) va v))
  (case bits
    (8 (iop-map-write8 va (logand v #xFF)))
    (16 (iop-map-write16 va (logand v #xFFFF)))
    (t (iop-map-write32 va v)))
  nil)

;; the bus of the processor that runs. An EE's word is a fetch too: VU0's program that a VCALLMS started runs before it (vu.lisp)
(defbusmap running-cpu (:order :le :sizes (8 16 32 64 128) :aligned t :open 0 :for ((isa.mips::mips-bus)))
  (iop      0 #x100000000 :when (= *iop-bus* 1) :sizes (8 16 32) :map iop-map)
  (ee-words 0 #x100000000 :sizes (32) :map ee
            :before-read (when (logbitp 0 (aref (mips-cop2c *ee*) 29)) (vu0-callms-pending)))
  (ee       0 #x100000000 :map ee))

;;; ---- the interrupt controller and the other registers ------------------------------------------

(defun iop-intc-update ()
  "the CPU's Cause.IP2 from the controller"
  (let ((cause (aref (mips-cop0 *iop*) 13)))
    (setf (aref (mips-cop0 *iop*) 13)
          (if (and (logbitp 0 *iop-ictrl*) (/= (logand *iop-istat* *iop-imask*) 0))
              (logior cause #x400)
              (logand cause (lognot #x400)))))
  nil)

(defun iop-intc-raise (line)
  "the IOP's interrupt line LINE is asserted: its I_STAT bit"
  (declare (type (unsigned-byte 8) line))
  (setq *iop-istat* (logior *iop-istat* (ash 1 line)))
  (iop-intc-update)
  nil)

(defun iop-io-unmodelled (p write)
  (declare (type (unsigned-byte 32) p) (type (unsigned-byte 1) write))
  (setq *iop-io-unknown* (+ *iop-io-unknown* 1))
  (when (< *iop-io-said* 16)
    (setq *iop-io-said* (+ *iop-io-said* 1))
    (if (= write 1)
        (say 1 "iop: a write to the register " (hex p 8) ", not modelled: kept nowhere")
        (say 1 "iop: a read of the register " (hex p 8) ", not modelled: it reads 0")))
  nil)

;; the DMA controller's registers [PS2TEK] "IOP DMA": channels 0-6 at #x1F801080 (MADR, BCR, CHCR, TADR every 16
;; bytes), DPCR #x1F8010F0, DICR #x1F8010F4; channels 7-12 at #x1F801500, DPCR2 #x1F801570, DICR2 #x1F801574,
;; #x1F801578 and #x1F80157C; DPCR3 #x1F8015F0. Kept as written: no device takes a transfer yet (a started
;; channel stays started, said once a channel at --log 1; SIO2 and the others with their steps)
(declaim (type (simple-array (unsigned-byte 32) (65)) *iop-dma*)
         (type (unsigned-byte 32) *iop-dma-said*))
(defparameter *iop-dma* (make-array 65 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *iop-dma-said* 0)

(defun iop-dma-index (p)
  "the register file's index of DMA register P, or 65 when P is none"
  (declare (type (unsigned-byte 32) p))
  (cond ((and (>= p #x1F801080) (< p #x1F801100)) (ash (- p #x1F801080) -2))
        ((and (>= p #x1F801500) (< p #x1F801580)) (+ 32 (ash (- p #x1F801500) -2)))
        ((= p #x1F8015F0) 64)
        (t 65)))

(defun iop-dma-irq-update ()
  "DICR's master flag (bit 31): its bus error, or its master enable (23) with a channel's flag in DICR or DICR2; its
   rise sends line 3 to the interrupt controller, unless DMACINTEN's bit 1 holds DMA interrupts back"
  (let* ((d (aref *iop-dma* 29)) (was (logbitp 31 d))
         (m (or (logbitp 15 d)
                (and (logbitp 23 d)
                     (or (/= (logand d #x7F000000) 0) (/= (logand (aref *iop-dma* 61) #x3F000000) 0))))))
    (setf (aref *iop-dma* 29) (if m (logior d #x80000000) (logand d #x7FFFFFFF)))
    (when (and m (not was) (not (logbitp 1 (aref *iop-dma* 63))))
      (iop-intc-raise 3)))
  nil)

(defun iop-dma-done (ch)
  "channel CH's transfer done: its CHCR's start bit clear, its flag raised in DICR or DICR2 when its interrupt is
   enabled there"
  (declare (type (unsigned-byte 32) ch))
  (let ((c (if (< ch 7) (+ (* 4 ch) 2) (+ 32 (* 4 (- ch 7)) 2))))
    (setf (aref *iop-dma* c) (logand (aref *iop-dma* c) (lognot #x1000000)))
    (if (< ch 7)
        (when (logbitp (+ 16 ch) (aref *iop-dma* 29))
          (setf (aref *iop-dma* 29) (logior (aref *iop-dma* 29) (ash 1 (+ 24 ch)))))
        (when (logbitp (+ 16 (- ch 7)) (aref *iop-dma* 61))
          (setf (aref *iop-dma* 61) (logior (aref *iop-dma* 61) (ash 1 (+ 24 (- ch 7))))))))
  (iop-dma-irq-update)
  nil)

(defun iop-dma-write (i v)
  (declare (type (unsigned-byte 32) i v))
  (case i
    ;; DICR, DICR2: a 1 written to a channel's flag clears it ([PS2TEK] "IOP DMA"); DICR.31 is computed
    (29 (setf (aref *iop-dma* 29) (logior (logand v #x00FFFFFF) (logand (aref *iop-dma* 29) #x7F000000 (lognot v))))
        (iop-dma-irq-update))
    (61 (setf (aref *iop-dma* 61) (logior (logand v #xC0FFFFFF) (logand (aref *iop-dma* 61) #x3F000000 (lognot v))))
        (iop-dma-irq-update))
    ;; DPCR2: bit 27 enables the USB controller's channel (usb.lisp), whose time is brought up to the clock first
    (60 (iop-usb-sync) (setf (aref *iop-dma* 60) v) (iop-usb-sync))
    (t (setf (aref *iop-dma* i) v)))
  ;; a CHCR with its start bit (24): channels 0-6 at words 2, 6 ... 26, 7-12 at 34, 38 ... 54
  (when (and (logbitp 24 v) (= (logand i 3) 2) (/= i 30) (< i 64))
    (let ((ch (if (< i 32) (ash i -2) (+ 7 (ash (- i 32) -2)))))
      (case ch
        (4 (iop-spu2-dma 0))
        (7 (iop-spu2-dma 1))
        (11 (sio2-dma-in))
        (12 (sio2-dma-out))
        (t (unless (logbitp ch *iop-dma-said*)
             (setq *iop-dma-said* (logior *iop-dma-said* (ash 1 ch)))
             (say 1 "iop: DMA channel " (udec ch) " started: no device takes it yet, it stays started (said once)"))))))
  nil)

(defun iop-io-read32 (p)
  "a word of the IOP's I/O register at physical P"
  (declare (type (unsigned-byte 32) p))
  (with-time-bucket (:dev-exit)
    (case p
      (#x1F801070 *iop-istat*)
      (#x1F801074 *iop-imask*)
      (#x1F801078 (let ((v *iop-ictrl*)) (setq *iop-ictrl* 0) (iop-intc-update) v))
      (t (let ((i (iop-dma-index p)) (c (icnt-index p)))
           (cond ((< i 65) (aref *iop-dma* i))
                 ((< c 6) (icnt-read c (logand p 15)))
                 ((and (>= p #x1F8014B0) (< p #x1F8014C0)) (aref *icnt-hold-reg* (ash (- p #x1F8014B0) -2)))
                 ((= p #x1F8014C0) *icnt-hold-mode*)
                 ((and (>= p #x1F808200) (< p #x1F808284)) (sio2-read32 p))
                 ((and (>= p #x1F801600) (< p #x1F80165C)) (iop-usb-read32 p))
                 ((and (>= p +ilink-base+) (< p +ilink-end+)) (ilink-read32 p))
                 (t (iop-io-unmodelled p 0) 0)))))))

(defun iop-io-write32 (p v)
  "a word V to the IOP's I/O register at physical P"
  (declare (type (unsigned-byte 32) p v))
  (case p
    (#x1F801070 (setq *iop-istat* (logand *iop-istat* v)) (iop-intc-update))
    (#x1F801074 (setq *iop-imask* v) (iop-intc-update))
    (#x1F801078 (setq *iop-ictrl* (logand v 1)) (iop-intc-update))
    (t (let ((i (iop-dma-index p)) (c (icnt-index p)))
         (cond ((< i 65) (iop-dma-write i v))
               ((< c 6) (icnt-write c (logand p 15) v))
               ((and (>= p #x1F8014B0) (< p #x1F8014C0)) (setf (aref *icnt-hold-reg* (ash (- p #x1F8014B0) -2)) v))
               ((= p #x1F8014C0) (setq *icnt-hold-mode* v))
               ((and (>= p #x1F808200) (< p #x1F808284)) (sio2-write32 p v))
               ((and (>= p #x1F801600) (< p #x1F80165C)) (iop-usb-write32 p v #xFFFFFFFF))
               ((and (>= p +ilink-base+) (< p +ilink-end+)) (ilink-write32 p v))
               (t (iop-io-unmodelled p 1))))))
  nil)

;;; the registers, as the traps (os/ps2/iop/trap.lisp) and the run loop (ioprun.lisp) read them
(defmacro iop-gpr (r) `(ldb (byte 32 0) (aref (mips-gpr *iop*) ,r)))
