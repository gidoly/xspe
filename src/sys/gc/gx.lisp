;;;; gx.lisp - the graphics processor's registers (CP, PE), the write-gather pipe into GX, the pixel engine's interrupts, the EFB in the memory map.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GX itself is src/isa/gx (the command stream, the reference rasterizer,
;;;; the copies); here is where the GameCube meets it ([DOLPHIN]
;;;; Source/Core/VideoCommon/CommandProcessor.h and PixelEngine.cpp for the
;;;; registers; [LIBOGC] gx.c for what the SDK does with them):
;;;;
;;;;   - what the CPU writes to the write-gather pipe at 0C008000h (any
;;;;     width, high byte first) goes to GX's stream at once: the FIFO in
;;;;     memory is never behind, so the CP's status reads idle (ReadIdle, bit
;;;;     2, and CommandIdle, bit 3) and its other registers are kept as
;;;;     written;
;;;;   - the pixel engine's registers (0C001000h, 16 bits each) are kept as
;;;;     written but for its interrupt register (0Ah: bit 0 the token's
;;;;     interrupt on, bit 1 the finish's, bits 2 and 3 their status, cleared
;;;;     by writing 1) and its token (0Eh, the last token GX met); a draw-done
;;;;     (BP 45h) sets the finish's status, a token with its interrupt (BP
;;;;     48h) the token's, and each status raises its line in the PI's cause
;;;;     (+int-pe-finish+, +int-pe-token+) while its interrupt is on;
;;;;   - the EFB is at 08000000h-0BFFFFFFh to the CPU: a word at y * 4096 + x *
;;;;     4 is pixel (x, y), its colour as #xAARRGGBB, the alpha as the pixel
;;;;     engine's alpha read (08h bits 0-1) says, or its depth with bit 22
;;;;     ([LIBOGC] GX_PeekARGB, GX_PeekZ, GX_PokeARGB, GX_PokeZ).

(in-package :sys.gc)

(declaim (type (simple-array (unsigned-byte 16) (64)) *cp-regs* *pe-regs*) (type isa.gx:flipper *gx*))
(defparameter *cp-regs* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *pe-regs* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *gx* (isa.gx:make-flipper))

(defun pe-lines ()
  "the pixel engine's interrupt lines in the PI, as its status and enables say"
  (let ((r (aref *pe-regs* 5)))
    (declare (type u16 r))
    (pi-set +int-pe-finish+ (if (and (logbitp 3 r) (logbitp 1 r)) 1 0))
    (pi-set +int-pe-token+ (if (and (logbitp 2 r) (logbitp 0 r)) 1 0))
    nil))

(defun gx-signals ()
  "what GX's stream raised since the last look: the finish and the token, in the pixel engine"
  (let ((g *gx*))
    (when (/= (isa.gx:fl-finish g) 0)
      (setf (isa.gx:fl-finish g) 0 (aref *pe-regs* 5) (logior (aref *pe-regs* 5) 8)))
    (when (/= (isa.gx:fl-token-int g) 0)
      (setf (isa.gx:fl-token-int g) 0 (aref *pe-regs* 5) (logior (aref *pe-regs* 5) 4)))
    (setf (aref *pe-regs* 7) (ldb (byte 16 0) (isa.gx:fl-token g)))
    (pe-lines)))

(defun gx-reset ()
  (dotimes (i 64) (setf (aref *cp-regs* i) 0 (aref *pe-regs* i) 0))
  (isa.gx:gx-reset *gx*)
  nil)

(defun gx-fifo-reset ()
  (isa.gx:gx-fifo-reset *gx*)
  nil)

(defun cp-lines ()
  "the command processor's interrupt line in the PI, as its status and enables say"
  (let ((sr (aref *cp-regs* 0))
        (cr (aref *cp-regs* 1)))
    (declare (type u16 sr cr))
    (pi-set +int-cp+
            (if (or (and (logbitp 0 sr) (logbitp 2 cr))
                    (and (logbitp 1 sr) (logbitp 3 cr)))
                1 0))
    nil))

(defun cp-read16 (off)
  (declare (type u32 off))
  (cond ((= off 0) (logior (aref *cp-regs* 0) #xC))
        ((< off #x80) (aref *cp-regs* (ash off -1)))
        (t (io-unknown +dev-cp+ off 16 0 0) 0)))

(defun cp-set-status (v)
  "internal helper to set CP_SR status bits and update the PI CP interrupt line"
  (declare (type u16 v))
  (setf (aref *cp-regs* 0) v)
  (cp-lines)
  nil)

(defun cp-write16 (off v)
  (declare (type u32 off) (type u16 v))
  (cond ((= off #x00) nil) ; CP_SR is read-only on hardware
        ((= off #x02)
         (setf (aref *cp-regs* 1) v)
         (cp-lines))
        ((= off #x04)
         ;; CP_CLEAR: bit 0 clears FIFO overflow, bit 1 clears FIFO underflow in CP_SR
         (setf (aref *cp-regs* 0) (logandc2 (aref *cp-regs* 0) (logand v 3)))
         (cp-lines))
        ((< off #x80) (setf (aref *cp-regs* (ash off -1)) v))
        (t (io-unknown +dev-cp+ off 16 1 v)))
  nil)

(defun pe-read16 (off)
  (declare (type u32 off))
  (if (< off #x80) (aref *pe-regs* (ash off -1)) (progn (io-unknown +dev-pe+ off 16 0 0) 0)))

(defun pe-write16 (off v)
  (declare (type u32 off) (type u16 v))
  (cond ((= off #x0A)
         ;; the enables as written; a status written 1 is cleared
         (setf (aref *pe-regs* 5) (logior (logand v 3) (logand (aref *pe-regs* 5) (logand (lognot v) #xC))))
         (pe-lines))
        ((< off #x80) (setf (aref *pe-regs* (ash off -1)) v))
        (t (io-unknown +dev-pe+ off 16 1 v)))
  nil)

(defun gx-fifo-write (bytes v)
  "BYTES (1, 2, 4 or 8) bytes V written to the write-gather pipe"
  (declare (type (unsigned-byte 4) bytes) (type u64 v))
  (isa.gx:gx-fifo-push *gx* bytes v)
  (gx-signals)
  nil)

(defmacro efb-p (pa) `(= (logand ,pa #xFC000000) #x08000000))

(defun efb-read32 (pa)
  (declare (type u32 pa))
  (let ((x (ldb (byte 10 2) pa)) (y (ldb (byte 10 12) pa)))
    (declare (type u32 x y))
    (if (logbitp 22 pa)
        (isa.gx:gx-peek-depth *gx* x y)
        (isa.gx:gx-peek-color *gx* x y (ldb (byte 2 0) (aref *pe-regs* 4))))))

(defun efb-write32 (pa v)
  (declare (type u32 pa v))
  (let ((x (ldb (byte 10 2) pa)) (y (ldb (byte 10 12) pa)))
    (declare (type u32 x y))
    (if (logbitp 22 pa) (isa.gx:gx-poke-depth *gx* x y v) (isa.gx:gx-poke-color *gx* x y v)))
  nil)
