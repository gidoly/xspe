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

(declaim (type (simple-array (unsigned-byte 16) (64)) *cp-regs* *pe-regs*)
         (type (simple-array (unsigned-byte 8) (32)) *wgp-buf*)
         (type u8 *wgp-count*)
         (type isa.gx:flipper *gx*))
(defparameter *cp-regs* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *pe-regs* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *wgp-buf* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *wgp-count* 0)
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

(defun gx-wgp-reset ()
  (setq *wgp-count* 0)
  nil)

(defun gx-reset ()
  (dotimes (i 64) (setf (aref *cp-regs* i) 0 (aref *pe-regs* i) 0))
  (setq *wgp-count* 0)
  (isa.gx:gx-reset *gx*)
  (setf (isa.gx:fl-mem2-en *gx*) +gc-wii+)
  nil)

(defun gx-fifo-reset ()
  (setq *wgp-count* 0)
  (isa.gx:gx-fifo-reset *gx*)
  nil)

(defun cp-reg32 (lo-idx)
  (declare (type u32 lo-idx))
  (logior (ash (aref *cp-regs* (+ lo-idx 1)) 16) (aref *cp-regs* lo-idx)))

(defun cp-set-reg32 (lo-idx v)
  (declare (type u32 lo-idx v))
  (setf (aref *cp-regs* lo-idx) (logand v #xFFFF)
        (aref *cp-regs* (+ lo-idx 1)) (logand (ash v -16) #xFFFF))
  nil)

(defun wgp-mask ()
  (if (= +gc-wii+ 1) #x1FFFFFE0 #x03FFFFE0))

(defun gx-ram-span-ok (pa len)
  "true if [PA, PA+LEN) lies wholly within MEM1 or (on Wii) MEM2 without u32 wraparound"
  (declare (type u32 pa len))
  (and (> len 0)
       (or (and (<= len +mem1-size+)
                (<= pa (- +mem1-size+ len)))
           (and (= +gc-wii+ 1)
                (>= pa +mem2-base+)
                (<= len +mem2-size+)
                (<= pa (- (+ +mem2-base+ +mem2-size+) len))))))

(defun wgp-advance ()
  "advance *PI-FIFO-WPTR* by 32 bytes, wrapping PI_FIFO_END -> PI_FIFO_BASE with bit 29 wrap flag"
  (let* ((mask (wgp-mask))
         (addr (logand *pi-fifo-wptr* mask))
         (next (+ addr 32)))
    (declare (type u32 mask addr next))
    (if (> next *pi-fifo-end*)
        (setq *pi-fifo-wptr* (logior *pi-fifo-base* #x20000000))
        (setq *pi-fifo-wptr* (logior next (logand *pi-fifo-wptr* #x20000000))))
    (when (logbitp 4 (aref *cp-regs* 1))
      (let ((wp (logand *pi-fifo-wptr* mask)))
        (declare (type u32 wp))
        (cp-set-reg32 26 wp)
        (cp-set-reg32 28 wp)
        (cp-set-reg32 24 0))))
  nil)

(defun cp-fifo-drain ()
  "drain [CP_FIFO_RPTR..CP_FIFO_WPTR) from RAM into GX when GPReadEnable=1 (including pre-buffered
   commands when GPLinkEnable is also set; steady-state linked mode has rptr==wptr and dist==0),
   stopping at CP_FIFO_BP when GPBPEnable=1 and raising CP_SR bit 4 (BPInt)"
  (let ((cr (aref *cp-regs* 1)))
    (declare (type u16 cr))
    (when (logbitp 0 cr)
      (let* ((amask (logior (wgp-mask) #x1F))
             (base (logand (cp-reg32 16) amask))
             (end (logand (cp-reg32 18) amask))
             (dist (cp-reg32 24))
             (wptr (logand (cp-reg32 26) amask))
             (rptr (logand (cp-reg32 28) amask))
             (bp (logand (cp-reg32 30) amask))
             (bp-en (logbitp 1 cr)))
        (declare (type u32 amask base end dist wptr rptr bp))
        (when (>= end base)
          (let* ((limit (+ end 32))
                 (ring (- limit base)))
            (declare (type u32 limit ring))
            (when (and (>= rptr base) (< rptr limit) (>= wptr base) (< wptr limit)
                       (= (logand wptr #x1F) 0))
              (let* ((n (if (/= wptr rptr)
                            (if (> wptr rptr) (- wptr rptr) (+ (- limit rptr) (- wptr base)))
                            (min dist ring)))
                     (bp-in (and bp-en (>= bp base) (< bp limit)))
                     (bp-dist (if bp-in
                                  (if (= rptr bp)
                                      0
                                      (if (> bp rptr) (- bp rptr) (+ (- limit rptr) (- bp base))))
                                  (+ n 1)))
                     (hit-bp (and bp-in (<= bp-dist n)))
                     (take (if hit-bp bp-dist n)))
                (declare (type u32 n bp-dist take))
                (when (and (not hit-bp) (logbitp 4 (aref *cp-regs* 0)))
                  (setf (aref *cp-regs* 0) (logandc2 (aref *cp-regs* 0) #x10))
                  (cp-lines))
                (when (and (> take 0) (gx-ram-span-ok base ring))
                  (dotimes (i take)
                    (isa.gx:gx-fifo-byte *gx* (gc-read8 rptr))
                    (setq rptr (+ rptr 1))
                    (when (>= rptr limit) (setq rptr base)))
                  (cp-set-reg32 28 rptr)
                  (cp-set-reg32 24 (if (>= dist take) (- dist take) 0))
                  (gx-signals))
                (when hit-bp
                  (setf (aref *cp-regs* 0) (logior (aref *cp-regs* 0) #x10))
                  (cp-lines)))))))))
  nil)

(defun cp-lines ()
  "the command processor's interrupt line in the PI, as its status and enables say"
  (let ((sr (aref *cp-regs* 0))
        (cr (aref *cp-regs* 1)))
    (declare (type u16 sr cr))
    (pi-set +int-cp+
            (if (or (and (logbitp 0 sr) (logbitp 2 cr))
                    (and (logbitp 1 sr) (logbitp 3 cr))
                    (and (logbitp 4 sr) (logbitp 5 cr)))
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
         (let ((old-link (logbitp 4 (aref *cp-regs* 1))))
           (setf (aref *cp-regs* 1) v)
           (when (not (logbitp 1 v))
             (setf (aref *cp-regs* 0) (logandc2 (aref *cp-regs* 0) #x10)))
           (when (not (eq old-link (logbitp 4 v)))
             (gx-wgp-reset)))
         (cp-lines)
         (cp-fifo-drain))
        ((= off #x04)
         ;; CP_CLEAR: bit 0 clears FIFO overflow, bit 1 clears FIFO underflow in CP_SR
         (setf (aref *cp-regs* 0) (logandc2 (aref *cp-regs* 0) (logand v 3)))
         (cp-lines))
        ((< off #x80)
         (setf (aref *cp-regs* (ash off -1)) v)
         (cond ((or (= off #x32) (= off #x36) (= off #x3E))
                (cp-fifo-drain))
               ((or (= off #x30) (= off #x34) (= off #x3C))
                (let* ((amask (logior (wgp-mask) #x1F))
                       (wptr (logand (cp-reg32 26) amask))
                       (rptr (logand (cp-reg32 28) amask)))
                  (declare (type u32 amask wptr rptr))
                  (when (and (not (logbitp 4 (aref *cp-regs* 1)))
                             (>= wptr rptr))
                    (cp-fifo-drain))))))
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
  (let* ((addr (logand *pi-fifo-wptr* (wgp-mask)))
         (linked (or (logbitp 4 (aref *cp-regs* 1))
                     (<= *pi-fifo-end* *pi-fifo-base*)
                     (< addr *pi-fifo-base*)
                     (> addr *pi-fifo-end*))))
    (declare (type u32 addr))
    (if linked
        (progn
          (isa.gx:gx-fifo-push *gx* bytes v)
          (gx-signals)
          (when (> *pi-fifo-end* *pi-fifo-base*)
            (dotimes (i bytes)
              (setq *wgp-count* (+ *wgp-count* 1))
              (when (= *wgp-count* 32)
                (setq *wgp-count* 0)
                (wgp-advance)))))
        (dotimes (i bytes)
          (setf (aref *wgp-buf* *wgp-count*) (ldb (byte 8 (* 8 (- bytes 1 i))) v)
                *wgp-count* (+ *wgp-count* 1))
          (when (= *wgp-count* 32)
            (let ((wa (logand *pi-fifo-wptr* (wgp-mask))))
              (declare (type u32 wa))
              (when (gx-ram-span-ok wa 32)
                (dotimes (j 32)
                  (gc-write8 (+ wa j) (aref *wgp-buf* j)))))
            (setq *wgp-count* 0)
            (wgp-advance)))))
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
