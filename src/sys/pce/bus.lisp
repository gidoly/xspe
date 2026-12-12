;;;; bus.lisp - PC Engine 21-bit physical memory map, HuC6280 hardware I/O page (bank FFh) and m6502 bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 21-bit physical address space (MPR bank = bits 20..13, offset = bits 12..0):
;;;;   000000h..0FFFFFh  HuCard ROM (banks 00h..7Fh, up to 1 MiB, mirrored for smaller ROMs)
;;;;   1EE000h..1EFFFFh  Backup RAM (bank F7h, 8 KiB)
;;;;   1F0000h..1F7FFFh  Work RAM (banks F8h..FBh, 8 KiB mirrored)
;;;;   1FE000h..1FFFFFh  Hardware I/O Page (bank FFh):
;;;;     +0000h..+03FFh  HuC6270 VDC (ports 0, 2, 3)
;;;;     +0400h..+07FFh  HuC6260 VCE (ports 0..5)
;;;;     +0800h..+0BFFh  HuC6280 PSG (wavetable registers)
;;;;     +0C00h..+0FFFh  HuC6280 Timer (0=counter/reload, 1=enable)
;;;;     +1000h..+13FFh  Joypad I/O port (active-low mux)
;;;;     +1400h..+17FFh  Interrupt controller (2=IRQ disable, 3=IRQ status / timer ack)

(in-package :sys.pce)

(declaim (type u8 *irq-disable* *irq-status* *timer-counter* *timer-reload* *timer-enable*
               *joy-sel* *joy-pad* *io-latch*)
         (type u32 *timer-prescale*)
         (type u64 *pce-unmapped*)
         (type (simple-array (unsigned-byte 8) (16)) *psg-regs*))

(defparameter *irq-disable* 0)          ; bit0=IRQ2, bit1=IRQ1(VDC), bit2=TIMER (1=disabled)
(defparameter *irq-status* 0)           ; bit2=TIMER pending
(defparameter *timer-counter* 0)
(defparameter *timer-reload* 0)
(defparameter *timer-enable* 0)
(defparameter *timer-prescale* 0)
(defparameter *joy-sel* 0)
(defparameter *joy-pad* #xFF)           ; active-low: low nibble=dpad, high nibble=I/II/SEL/RUN
(defparameter *io-latch* 0)
(defparameter *pce-unmapped* 0)
(defparameter *psg-regs* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

(defun bus-reset ()
  (setq *irq-disable* 0 *irq-status* 0 *timer-counter* 0 *timer-reload* 0 *timer-enable* 0
        *timer-prescale* 0 *joy-sel* 0 *joy-pad* #xFF *io-latch* 0 *pce-unmapped* 0)
  (dotimes (i 16) (setf (aref *psg-regs* i) 0))
  nil)

(defun pce-update-irq ()
  "Reflect enabled IRQ sources (bit1=VDC IRQ1, bit2=Timer) onto HuC6280 m6502-irq."
  (let* ((raw (logior (if (/= *vdc-irq-line* 0) 2 0)
                      (logand *irq-status* 5)))
         (active (logandc2 raw *irq-disable*)))
    (declare (type u8 raw active))
    (setf (m6502-irq *cpu*) active))
  nil)

(defun pce-tick-cycles (n)
  "Advance PCE master timing by N CPU cycles (timer prescaler + scanline/VDC/VBlank)."
  (declare (type u32 n))
  (setq *cycles* (+ *cycles* n))
  ;; HuC6280 timer counts down every 1024 CPU cycles when enabled
  (when (/= *timer-enable* 0)
    (setq *timer-prescale* (+ *timer-prescale* n))
    (loop while (>= *timer-prescale* 1024) do
      (setq *timer-prescale* (- *timer-prescale* 1024))
      (if (= *timer-counter* 0)
          (progn
            (setq *timer-counter* *timer-reload*
                  *irq-status* (logior *irq-status* 4))
            (pce-update-irq))
          (setq *timer-counter* (- *timer-counter* 1)))))
  ;; Scanline timing (455 CPU cycles/line, 262 lines/frame)
  (setq *line-cyc* (+ *line-cyc* n))
  (loop while (>= *line-cyc* +line-cycles+) do
    (setq *line-cyc* (- *line-cyc* +line-cycles+))
    (when (< *scanline* +screen-h+)
      (when (= (+ *scanline* 64) (logand (aref *vdc-regs* #x06) #x3FF))
        (vdc-raise #x04 #x04))          ; RCR scanline compare IRQ
      (vdc-render-line *scanline*))
    (setq *scanline* (+ *scanline* 1))
    (cond ((= *scanline* +screen-h+)
           (when (/= (logand (aref *vdc-regs* #x0F) #x10) 0)
             (vdc-run-satb-dma))        ; auto VRAM->SATB DMA on VBlank
           (vdc-raise #x20 #x08)        ; VBlank IRQ
           (setq *frames* (+ *frames* 1) *frame-done* 1)
           (pce-frame))
          ((>= *scanline* +lines-per-frame+)
           (setq *scanline* 0))))
  nil)

(defun rom-offset (pa)
  "Map physical ROM address PA (< 100000h) into loaded HuCard ROM (supporting 384 KiB & pow2)."
  (declare (type u32 pa))
  (let ((sz *rom-size*))
    (declare (type u32 sz))
    (cond ((= sz 0) 0)
          ((= sz #x60000)               ; 384 KiB split HuCard: 0..3FFFFh -> 0..3FFFFh, 40000h+ -> 40000h..5FFFFh
           (if (< pa #x40000) pa (+ #x40000 (logand pa #x1FFFF))))
          (t (mod pa sz)))))

(defun hw-read8 (off)
  (declare (type u32 off))
  (cond ((< off #x0400) (vdc-read8 off))
        ((< off #x0800) (vce-read8 off))
        ((< off #x0C00) *io-latch*)     ; PSG write-only returns I/O latch
        ((< off #x1000) (logior (logand *io-latch* #x80) (logand *timer-counter* #x7F)))
        ((< off #x1400)
         (let ((nib (if (/= (logand *joy-sel* 1) 0)
                        (logand *joy-pad* #xF)
                        (ash *joy-pad* -4))))
           (declare (type u8 nib))
           (logior #x30 nib)))          ; region bit 6=0 (JP/PCE), CD=1
        ((< off #x1800)
         (case (logand off 3)
           (2 (logior (logand *io-latch* #xF8) (logand *irq-disable* 7)))
           (3 (logior (logand *io-latch* #xF8)
                      (if (/= *vdc-irq-line* 0) 2 0)
                      (logand *irq-status* 5)))
           (t *io-latch*)))
        (t #xFF)))

(defun hw-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (cond ((< off #x0400) (vdc-write8 off v))
        ((< off #x0800) (vce-write8 off v))
        ((< off #x0C00)
         (setq *io-latch* v)
         (setf (aref *psg-regs* (logand off #xF)) v))
        ((< off #x1000)
         (setq *io-latch* v)
         (if (= (logand off 1) 0)
             (setq *timer-reload* (logand v #x7F))
             (let ((en (logand v 1)))
               (declare (type u8 en))
               (when (and (= *timer-enable* 0) (= en 1))
                 (setq *timer-counter* *timer-reload* *timer-prescale* 0))
               (setq *timer-enable* en))))
        ((< off #x1400)
         (setq *io-latch* v *joy-sel* (logand v 3)))
        ((< off #x1800)
         (setq *io-latch* v)
         (case (logand off 3)
           (2 (setq *irq-disable* (logand v 7)) (pce-update-irq))
           (3 (setq *irq-status* (logand *irq-status* #xFB)) (pce-update-irq)))))
  nil)

(defun pce-read8 (pa)
  "Read byte at 21-bit physical address PA."
  (declare (type u32 pa))
  (let ((a (logand pa #x1FFFFF)))
    (declare (type u32 a))
    (cond ((< a #x100000) (mem-read 8 (+ +rom-base+ (rom-offset a))))
          ((and (>= a #x1F0000) (< a #x1F8000)) (mem-read 8 (+ +ram-base+ (logand a #x1FFF))))
          ((and (>= a #x1EE000) (< a #x1F0000)) (mem-read 8 (+ +bram-base+ (logand a #x1FFF))))
          ((>= a #x1FE000) (hw-read8 (- a #x1FE000)))
          (t (setq *pce-unmapped* (+ *pce-unmapped* 1)) #xFF))))

(defun pce-write8 (pa v)
  "Write byte V at 21-bit physical address PA."
  (declare (type u32 pa) (type u8 v))
  (let ((a (logand pa #x1FFFFF)))
    (declare (type u32 a))
    (cond ((and (>= a #x1F0000) (< a #x1F8000)) (mem-write 8 (+ +ram-base+ (logand a #x1FFF)) v))
          ((and (>= a #x1EE000) (< a #x1F0000)) (mem-write 8 (+ +bram-base+ (logand a #x1FFF)) v))
          ((>= a #x1FE000) (hw-write8 (- a #x1FE000) v))
          ((< a #x100000) nil)          ; ROM write ignored
          (t (setq *pce-unmapped* (+ *pce-unmapped* 1)))))
  nil)

(defun pce-peek8 (pa)
  "Side-effect-free peek at 21-bit physical address PA (used by instruction fetch look-ahead and --peek)."
  (declare (type u32 pa))
  (let ((a (logand pa #x1FFFFF)))
    (declare (type u32 a))
    (cond ((< a #x100000) (mem-read 8 (+ +rom-base+ (rom-offset a))))
          ((and (>= a #x1F0000) (< a #x1F8000)) (mem-read 8 (+ +ram-base+ (logand a #x1FFF))))
          ((and (>= a #x1EE000) (< a #x1F0000)) (mem-read 8 (+ +bram-base+ (logand a #x1FFF))))
          (t #xFF))))

;;; ---- XSPE_M6502_BUS hooks (cycle-by-cycle) -------------------------------------------------

(defun m6502-bus-read8 (pa)
  (declare (type u32 pa))
  (let ((v (pce-read8 pa)))
    (declare (type u8 v))
    (pce-tick-cycles 1)
    v))

(defun m6502-bus-write8 (pa v)
  (declare (type u32 pa) (type u8 v))
  (pce-write8 pa v)
  (pce-tick-cycles 1)
  nil)

(defun m6502-bus-peek8 (pa)
  (declare (type u32 pa))
  (pce-peek8 pa))

(defun m6502-bus-idle ()
  (pce-tick-cycles 1)
  nil)
