;;;; vdp.lisp - the Mega Drive's VDP (the 315-5313): its registers, its ports, DMA, the status register, the HV counter, the lines and their interrupts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [MDVDP] (Charles MacDonald's "Sega Genesis VDP documentation"), with
;;;; [GENSOFT] "VDP" and [PLUTIEDEV]; facts confirmed against [GPGX] where a
;;;; file says so. Mode 5, the Mega Drive's own; mode 4 (the Master System's)
;;;; is not described: a program that leaves mode 5 is told so once and its
;;;; lines are the backdrop.
;;;;
;;;; The ports (mem.lisp decodes C00000h-DFFFFFh):
;;;;
;;;;   C00000h, C00002h  the data port: VRAM, CRAM or VSRAM at the address
;;;;                     register, which then moves by register 15
;;;;   C00004h, C00006h  the control port: a register write (10RRRRR
;;;;                     DDDDDDDD), or a command's two words (CD1 CD0 A13-A0,
;;;;                     then 0 0 0 0 0 0 0 0 CD5-CD2 0 0 A15 A14); read, the
;;;;                     status register
;;;;   C00008h-C0000Eh   the HV counter
;;;;
;;;; The code (CD3-CD0): 0001 VRAM write, 0011 CRAM write, 0101 VSRAM write,
;;;; 0000 VRAM read, 1000 CRAM read, 0100 VSRAM read, 1100 VRAM's 8-bit read;
;;;; CD5 with register 1's M1 starts DMA. A VRAM word written at an odd
;;;; address is written to the even word with its bytes swapped [GPGX].
;;;;
;;;; DMA (registers 19-23): a 68000 transfer reads the 68000's bus (the
;;;; source's bits 16-1 count, bits 23-17 stay) and writes as the data port
;;;; does; a fill writes the high byte of the data port's next word over the
;;;; length (CRAM and VSRAM: the word) after that word's own write; a copy
;;;; moves VRAM bytes. A length of 0 is 65536. The transfer is done at once,
;;;; at the command (the fill at its data word), and the 68000 is held for
;;;; the time the VDP's bandwidth takes for it, its vertical blank's rate
;;;; (205 bytes a line in H40, 167 in H32) or its active display's (18, 16)
;;;; [MDVDP] "DMA" *(unverified)*; the DMA busy flag therefore never reads
;;;; 1. The FIFO is not modelled: the status register says it empty.
;;;;
;;;; Time (sched.lisp): a line begins (ev-line) with the H counter at 0, its
;;;; active display's first pixel; the V counter counts there and the line
;;;; is drawn there (render.lisp), with the registers and memories as they
;;;; are then. The horizontal blank begins at the active display's end
;;;; (ev-hblank: 320 pixels in H40, 256 in H32), where the H interrupt's
;;;; counter counts: on lines 0 to the last active one + 1 it counts down
;;;; and at its underflow asserts the H interrupt and is loaded from register
;;;; 10; on the other lines it is loaded [MDVDP] "HINT". The V interrupt is
;;;; asserted, its F flag set, at the first line after the active display; a
;;;; frame ends there. The real counters move the V counter in the HBlank,
;;;; about 0xA5 in H40 (a choice of this description: at the line's start).
;;;; An interrupt is taken as the 68000's acknowledge clears its pending
;;;; flag (mem.lisp's M68K-BUS-IACK).

(in-package :sys.md)

(declaim (type (simple-array (unsigned-byte 8) (32)) *vreg*))
(defparameter *vreg* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))

(declaim (type u8 *vcode* *vpending* *vfill* *vint-pending* *hint-pending* *vcol* *vovr* *said-mode4* *said-ilace*
               *said-v30*)
         (type u16 *vaddr* *vline* *hint-counter* *lines*)
         (type u64 *line-start*))
(defparameter *vcode* 0)                ; the code register, CD5-CD0
(defparameter *vaddr* 0)                ; the address register
(defparameter *vpending* 0)             ; 1: a command's second word is awaited
(defparameter *vfill* 0)                ; 1: a fill waits for the data port's word
(defparameter *vint-pending* 0)         ; the V interrupt's F flag
(defparameter *hint-pending* 0)
(defparameter *vcol* 0)                 ; the status register's sprite collision flag
(defparameter *vovr* 0)                 ; its sprite overflow flag
(defparameter *vline* 0)                ; the line now
(defparameter *hint-counter* 0)
(defparameter *lines* 262)              ; lines a frame
(defparameter *line-start* 0)           ; the master clock the line began at
(defparameter *said-mode4* 0)
(defparameter *said-ilace* 0)
(defparameter *said-v30* 0)

(defmacro vreg (n) `(aref *vreg* ,n))

(defun h40-p () (logbitp 0 (vreg 12)))
(defun display-on-p () (logbitp 6 (vreg 1)))

(defun active-lines ()
  "the active display's lines: 240 with V30 on a PAL console, else 224 (V30 on NTSC is not described: 224)"
  (if (and (logbitp 3 (vreg 1)) (= *pal* 1)) 240 224))

(defun hblank-at ()
  "master clocks into a line its horizontal blank begins: the active display's 160 or 128 H counter steps"
  (if (h40-p) (floor (* 160 +line-clocks+) 210) (* 128 20)))

;;; ---- the memories --------------------------------------------------------------------------------

(defun vram8 (a) (declare (type u32 a)) (mem-read 8 (+ +vram+ (logand a #xFFFF))))
(defun vsram16 (i) (declare (type u32 i)) (if (< i 40) (mem-read 16 (+ +vsram+ (* 2 i)) :be) 0))
(defun set-vram8 (a v)
  (declare (type u32 a) (type u8 v))
  (let ((a (logand a #xFFFF)))
    (declare (type u32 a))
    (mem-write 8 (+ +vram+ a) v)
    (mark-picture-page *md-vram-marks* 512 a))
  nil)
(defun vram16 (a) (declare (type u32 a)) (mem-read 16 (+ +vram+ (logand a #xFFFE)) :be))
(defun cram16 (i) (declare (type u32 i)) (mem-read 16 (+ +cram+ (* 2 (logand i #x3F))) :be))
;; what the picture copies anew (render.lisp): pages of 512 bytes of VRAM, VSRAM whole, and the colours' three shades
(declaim (type (simple-array (unsigned-byte 8) (128)) *md-vram-marks*) (type (simple-array (unsigned-byte 8) (1)) *md-vsram-marks*)
         (type (simple-array (unsigned-byte 8) (4)) *md-colour-marks*))
(defparameter *md-vram-marks* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *md-vsram-marks* (make-array 1 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *md-colour-marks* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 1))
(define-run-variables *md-vram-marks* *md-vsram-marks* *md-colour-marks*)

(defun set-vram16 (a v)
  (declare (type u32 a) (type u16 v))
  (let ((a (logand a #xFFFE)))
    (declare (type u32 a))
    (mem-write 16 (+ +vram+ a) v :be)
    (mark-picture-page *md-vram-marks* 512 a))
  nil)

(defun set-cram16 (i v)
  "CRAM's colour I"
  (declare (type u32 i) (type u16 v))
  (let ((i (logand i #x3F)))
    (declare (type u32 i))
    (mem-write 16 (+ +cram+ (* 2 i)) v :be)
    (dotimes (shade 3) (mark-picture-page *md-colour-marks* 64 (+ i (* 64 shade)))))
  nil)

(defun set-vsram16 (i v)
  "VSRAM's word I; there are 40"
  (declare (type u32 i) (type u16 v))
  (when (< i 40)
    (mem-write 16 (+ +vsram+ (* 2 i)) v :be)
    (mark-picture-page *md-vsram-marks* 64 i))
  nil)

(defun cram-bgr (i)
  "CRAM's colour I as BGR333 (the word's 0000BBB0GGG0RRR0)"
  (declare (type u32 i))
  (let ((w (cram16 i)))
    (declare (type u16 w))
    (logior (logand (ash w -1) 7) (ash (logand (ash w -5) 7) 3) (ash (logand (ash w -9) 7) 6))))

;;; ---- the 68000's interrupt level -----------------------------------------------------------------

(defun update-irq ()
  "the 68000's level from the pending interrupts that the registers enable: 6 V (register 1's IE0), 4 H
   (register 0's IE1)"
  (setf (m68k-irq *cpu*)
        (cond ((and (= *vint-pending* 1) (logbitp 5 (vreg 1))) 6)
              ((and (= *hint-pending* 1) (logbitp 4 (vreg 0))) 4)
              (t 0)))
  nil)

(defun vdp-iack (level)
  "the 68000 acknowledges LEVEL: its pending flag cleared"
  (declare (type u8 level))
  (cond ((= level 6) (setq *vint-pending* 0))
        ((= level 4) (setq *hint-pending* 0))
        (t nil))
  (update-irq))

;;; ---- the registers -------------------------------------------------------------------------------

(defdevice vdp-regs :size 32 :width 8)
(defdevreg vdp-regs mode-1           0 :place (vreg 0)
  :write ((update-irq)))
(defdevreg vdp-regs mode-2           1 :place (vreg 1)
  :write ((update-irq)
          (when (and (not (logbitp 2 v)) (= *said-mode4* 0))
            (setq *said-mode4* 1)
            (say 0 "md: the VDP left mode 5: mode 4 (the Master System's) is not described; its lines show the backdrop"))
          (when (and (logbitp 3 v) (= *pal* 0) (= *said-v30* 0))
            (setq *said-v30* 1)
            (say 0 "md: V30 on an NTSC console is not described (the picture rolls on the console): 224 lines"))))
(defdevreg vdp-regs plane-a          2 :place (vreg 2))
(defdevreg vdp-regs window           3 :place (vreg 3))
(defdevreg vdp-regs plane-b          4 :place (vreg 4))
(defdevreg vdp-regs sprite-table     5 :place (vreg 5))
(defdevreg vdp-regs reg-6            6 :place (vreg 6))
(defdevreg vdp-regs backdrop         7 :place (vreg 7))
(defdevreg vdp-regs reg-8            8 :place (vreg 8))
(defdevreg vdp-regs reg-9            9 :place (vreg 9))
(defdevreg vdp-regs hint-reload     10 :place (vreg 10))
(defdevreg vdp-regs mode-3          11 :place (vreg 11))
(defdevreg vdp-regs mode-4          12 :place (vreg 12)
  :write ((when (and (= (logand v 6) 6) (= *said-ilace* 0))
            (setq *said-ilace* 1)
            (say 0 "md: the VDP's interlace mode 2 (double resolution) is not described: drawn as mode 0"))))
(defdevreg vdp-regs hscroll-table   13 :place (vreg 13))
(defdevreg vdp-regs reg-14          14 :place (vreg 14))
(defdevreg vdp-regs auto-increment  15 :place (vreg 15))
(defdevreg vdp-regs plane-size      16 :place (vreg 16))
(defdevreg vdp-regs window-x        17 :place (vreg 17))
(defdevreg vdp-regs window-y        18 :place (vreg 18))
(defdevreg vdp-regs dma-length-low  19 :place (vreg 19))
(defdevreg vdp-regs dma-length-high 20 :place (vreg 20))
(defdevreg vdp-regs dma-source-low  21 :place (vreg 21))
(defdevreg vdp-regs dma-source-mid  22 :place (vreg 22))
(defdevreg vdp-regs dma-source-high 23 :place (vreg 23))
(define-device-access vdp-regs)

(defun vdp-reg-write (r v)
  "register R written with V (registers 0-23; the others do not exist and are ignored)"
  (declare (type u8 r v))
  (when (< r 24) (vdp-regs-write r v))
  nil)

;;; ---- the data port --------------------------------------------------------------------------------

(defun vdp-step-addr ()
  (setq *vaddr* (wrap 16 (+ *vaddr* (vreg 15))))
  nil)

(defun vdp-write-word (v)
  "the data port's word V written where the code and the address say; the address moves"
  (declare (type u16 v))
  (case (logand *vcode* #xF)
    (1 (set-vram16 *vaddr* (if (logbitp 0 *vaddr*) (logior (ash (logand v #xFF) 8) (ash v -8)) v)))
    (3 (set-cram16 (ash *vaddr* -1) (logand v #x0EEE)))
    (5 (set-vsram16 (logand (ash *vaddr* -1) #x3F) (logand v #x7FF)))
    (t nil))
  (vdp-step-addr))

(defun dma-length ()
  "registers 19 and 20: the words (bytes for a fill or a copy) a DMA moves, 0 meaning 65536"
  (let ((n (logior (vreg 19) (ash (vreg 20) 8))))
    (declare (type u32 n))
    (if (= n 0) #x10000 n)))

(defun dma-done (src)
  "a DMA's end: the length counted to 0, the source registers at SRC's next word, CD5 cleared"
  (declare (type u32 src))
  (setf (vreg 19) 0 (vreg 20) 0 (vreg 21) (logand (ash src -1) #xFF) (vreg 22) (logand (ash src -9) #xFF))
  (setq *vcode* (logand *vcode* #x1F) *vfill* 0)
  nil)

(defun dma-word-clocks ()
  "master clocks the VDP takes for a DMA word: a line's 3420 over the words a line moves, in the vertical blank
   (or with the display off) or in the active display"
  (let ((blank (or (not (display-on-p)) (>= *vline* (active-lines)))))
    (floor (* 2 +line-clocks+)
           (if (h40-p) (if blank 205 18) (if blank 167 16)))))

(defun dma-68k ()
  "a 68000 transfer: LENGTH words from the 68000's bus, the 68000 held for their time"
  (let ((n (dma-length))
        (src (logior (ash (vreg 21) 1) (ash (vreg 22) 9) (ash (logand (vreg 23) #x7F) 17))))
    (declare (type u32 n src))
    (dotimes (k n)
      (vdp-write-word (md-dma-read16 src))
      (setq src (logior (logand src #xFE0000) (logand (+ src 2) #x1FFFF))))
    (dma-done src)
    (md-cycles (* n (dma-word-clocks))))
  nil)

(defun dma-fill (v)
  "a fill after the data port's word V: V's high byte (CRAM, VSRAM: V) over LENGTH places, from the address the
   word's write left"
  (declare (type u16 v))
  (let ((n (dma-length)) (c (logand *vcode* #xF)))
    (declare (type u32 n) (type u8 c))
    (dotimes (k n)
      (case c
        (1 (set-vram8 *vaddr* (ash v -8)))
        (3 (set-cram16 (ash *vaddr* -1) (logand v #x0EEE)))
        (5 (set-vsram16 (logand (ash *vaddr* -1) #x3F) (logand v #x7FF)))
        (t nil))
      (vdp-step-addr))
    (dma-done 0)
    (setf (vreg 21) 0 (vreg 22) 0)
    (md-cycles (* (ash (+ n 1) -1) (dma-word-clocks))))
  nil)

(defun dma-copy ()
  "a VRAM copy: LENGTH bytes from registers 21-22's address to the address register's"
  (let ((n (dma-length)) (src (logior (vreg 21) (ash (vreg 22) 8))))
    (declare (type u32 n src))
    (dotimes (k n)
      (set-vram8 *vaddr* (vram8 src))
      (setq src (logand (+ src 1) #xFFFF))
      (vdp-step-addr))
    (setf (vreg 19) 0 (vreg 20) 0 (vreg 21) (logand src #xFF) (vreg 22) (ash src -8))
    (setq *vcode* (logand *vcode* #x1F))
    (md-cycles (* n (dma-word-clocks))))
  nil)

(defun vdp-data-write (v)
  (declare (type u16 v))
  (setq *vpending* 0)
  (vdp-write-word v)
  (when (= *vfill* 1)
    (dma-fill v))
  nil)

(defun vdp-data-read ()
  "the data port read: the word at the address in the memory the code reads; the address moves"
  (setq *vpending* 0)
  (let ((v (case (logand *vcode* #xF)
             (0 (vram16 *vaddr*))
             (8 (cram16 (ash *vaddr* -1)))
             (4 (vsram16 (logand (ash *vaddr* -1) #x3F)))
             (#xC (vram8 (logxor *vaddr* 1)))
             (t 0))))
    (declare (type u16 v))
    (vdp-step-addr)
    v))

;;; ---- the control port ----------------------------------------------------------------------------

(defun dma-start ()
  "CD5 set with M1: register 23's bits 7-6 say the DMA, a 68000 transfer (0x), a fill (10) or a copy (11)"
  (let ((mode (ash (vreg 23) -6)))
    (declare (type u8 mode))
    (cond ((< mode 2) (dma-68k))
          ((= mode 2) (setq *vfill* 1))
          (t (dma-copy))))
  nil)

(defun vdp-ctrl-write (v)
  (declare (type u16 v))
  (if (= *vpending* 0)
      (if (= (logand v #xC000) #x8000)
          (vdp-reg-write (logand (ash v -8) #x1F) (logand v #xFF))
          (setq *vcode* (logior (logand *vcode* #x3C) (ash v -14))
                *vaddr* (logior (logand *vaddr* #xC000) (logand v #x3FFF))
                *vpending* 1))
      (progn
        (setq *vpending* 0
              *vaddr* (logior (logand *vaddr* #x3FFF) (ash (logand v 3) 14))
              *vcode* (logior (logand *vcode* 3) (logand (ash v -2) #x3C)))
        (when (and (logbitp 5 *vcode*) (logbitp 4 (vreg 1)))
          (dma-start))))
  nil)

(defun line-pos ()
  "master clocks into the line now"
  (min (- *now* *line-start*) (- +line-clocks+ 1)))

(defun vdp-status-read ()
  "the status register: FIFO empty (bit 9), F (7), sprite overflow (6) and collision (5), VBlank (3), HBlank
   (2), PAL (0); a read clears the flags of 6 and 5 and a pending command. Bits 15-10 read 0 (the console's are
   the 68000's bus: not described); bit 4 (an odd interlaced frame) and bit 1 (DMA busy) read 0"
  (let ((s (logior #x200 (ash *vint-pending* 7) (ash *vovr* 6) (ash *vcol* 5)
                   (if (or (not (display-on-p)) (>= *vline* (active-lines))) 8 0)
                   (if (>= (line-pos) (hblank-at)) 4 0)
                   *pal*)))
    (declare (type u16 s))
    (setq *vpending* 0 *vovr* 0 *vcol* 0)
    s))

(defun vcounter ()
  "the V counter: the line, with its jump back at the frame's end [MDVDP] \"HV counter\" (NTSC 00-EA E5-FF; PAL
   V28 00-102 1CA-1FF, V30 00-10A 1D2-1FF)"
  (let ((l *vline*))
    (declare (type u16 l))
    (logand #xFF
            (cond ((= *pal* 0) (if (> l #xEA) (- l 6) l))
                  ((logbitp 3 (vreg 1)) (if (> l #x10A) (+ l (- #x1D2 #x10B)) l))
                  (t (if (> l #x102) (+ l (- #x1CA #x103)) l))))))

(defun hcounter ()
  "the H counter: 210 steps a line in H40 (00-B6 E4-FF), 171 in H32 (00-93 E9-FF), 0 at the line's start"
  (let ((pos (line-pos)))
    (declare (type u64 pos))
    (if (h40-p)
        (let ((s (floor (* pos 210) +line-clocks+))) (declare (type u64 s)) (if (> s #xB6) (+ s (- #xE4 #xB7)) s))
        (let ((s (floor pos 20))) (declare (type u64 s)) (if (> s #x93) (+ s (- #xE9 #x94)) s)))))

(defun vdp-hv-read ()
  "the HV counter; its latch (register 0's M3, a pad's TH) is not described: the counters as they run"
  (logior (ash (vcounter) 8) (logand (hcounter) #xFF)))

;;; ---- the lines ------------------------------------------------------------------------------------

(defun frame-end ()
  "a frame ended: counted, shown and hashed (present.lisp), and FRAME-DONE for the run loop"
  (setq *frames* (wrap 64 (+ *frames* 1)) *frame-done* 1 *screen-h* (active-lines))
  (md-frame)
  nil)

(defun line-event ()
  "a line begins: the V counter, its picture, the V interrupt at the active display's end"
  (z80-catch-up)
  (audio-catch-up)
  (setq *line-start* *now* *vline* (if (>= (+ *vline* 1) *lines*) 0 (+ *vline* 1)))
  (let ((active (active-lines)))
    (declare (type u16 active))
    (when (< *vline* active)
      (render-line *vline*))
    (when (= *vline* active)
      (setq *vint-pending* 1)
      (setf (z80-irq *z80*) 1)
      (update-irq)
      (frame-end))
    (when (= *vline* (+ active 1))
      (setf (z80-irq *z80*) 0)))
  (sched-at ev-hblank (+ *now* (hblank-at)))
  (sched-at ev-line (+ *now* +line-clocks+))
  nil)

(defun hblank-event ()
  "the HBlank begins: the H interrupt's counter"
  (if (<= *vline* (active-lines))
      (if (= *hint-counter* 0)
          (progn (setq *hint-counter* (vreg 10) *hint-pending* 1)
                 (update-irq))
          (setq *hint-counter* (- *hint-counter* 1)))
      (setq *hint-counter* (vreg 10)))
  nil)

(defun run-event (slot)
  (declare (type u8 slot))
  (if (= slot ev-line) (line-event) (hblank-event))
  nil)

(defun vdp-power-on ()
  "the VDP at power on: its registers, memories and flags 0, the first line due now"
  (dotimes (r 32) (setf (vreg r) 0))
  (dotimes (k #x10000) (set-vram8 k 0))
  (dotimes (k 64) (set-cram16 k 0) (set-vsram16 k 0))
  (setq *vcode* 0 *vaddr* 0 *vpending* 0 *vfill* 0 *vint-pending* 0 *hint-pending* 0 *vcol* 0 *vovr* 0
        *hint-counter* 0 *lines* (if (= *pal* 1) 313 262) *vline* (- *lines* 1) *line-start* 0
        *said-mode4* 0 *said-ilace* 0 *said-v30* 0 *screen-w* 320 *screen-h* 224)
  (sched-reset)
  (sched-at ev-line *now*)
  nil)
