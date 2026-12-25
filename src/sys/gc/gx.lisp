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

(defun wgp-wrap-bit ()
  "PI_FIFO_WPTR wrap flag: bit 26 on GameCube (Flipper), bit 29 on Wii (Hollywood) ([LIBOGC] gx.c)"
  (if (= +gc-wii+ 1) #x20000000 #x04000000))

(defun wgp-configured-p ()
  "true once PI_FIFO_BASE, PI_FIFO_END, or PI_FIFO_WPTR has been set"
  (or (/= *pi-fifo-base* 0)
      (/= *pi-fifo-end* 0)
      (/= (logand *pi-fifo-wptr* (wgp-mask)) 0)))

(defun wgp-advance (sync-read)
  "advance *PI-FIFO-WPTR* by 32 bytes, wrapping PI_FIFO_END -> PI_FIFO_BASE with the hardware wrap flag;
   in linked mode, SYNC-READ 1 keeps CP_FIFO_RPTR caught up (direct fast path), 0 increments CP_FIFO_RW_DIST"
  (declare (type u8 sync-read))
  (let* ((mask (wgp-mask))
         (wbit (wgp-wrap-bit))
         (addr (logand *pi-fifo-wptr* mask))
         (ring-p (and (>= *pi-fifo-end* *pi-fifo-base*)
                      (or (/= *pi-fifo-end* 0) (/= *pi-fifo-base* 0))))
         (next (logand (+ addr 32) mask)))
    (declare (type u32 mask wbit addr next))
    (if (and ring-p (= addr *pi-fifo-end*))
        (setq *pi-fifo-wptr* (logior *pi-fifo-base* wbit))
        (setq *pi-fifo-wptr* (logior next (logand *pi-fifo-wptr* wbit))))
    (when (logbitp 4 (aref *cp-regs* 1))
      (let ((wp (logand *pi-fifo-wptr* mask)))
        (declare (type u32 wp))
        (cp-set-reg32 26 wp)
        (if (/= sync-read 0)
            (progn (cp-set-reg32 28 wp) (cp-set-reg32 24 0))
            (cp-set-reg32 24 (wrap 32 (+ (cp-reg32 24) 32)))))))
  nil)

(defun cp-fifo-drain-span (addr len)
  "feed LEN contiguous bytes from physical ADDR into GX, bypassing per-byte bus dispatch when in RAM"
  (declare (type u32 addr len))
  (let ((g *gx*))
    (if (/= (gc-ram-span-p addr len) 0)
        (let ((i 0) (n4 (logand len #xFFFFFFFC)))
          (declare (type u32 i n4))
          (gc-gx-touch-range addr len)
          (loop while (< i n4) do
            (let ((w (mem-read 32 (+ addr i))))
              (declare (type u32 w))
              (isa.gx:gx-fifo-byte g (ldb (byte 8 24) w))
              (isa.gx:gx-fifo-byte g (ldb (byte 8 16) w))
              (isa.gx:gx-fifo-byte g (ldb (byte 8 8) w))
              (isa.gx:gx-fifo-byte g (ldb (byte 8 0) w)))
            (setq i (+ i 4)))
          (loop while (< i len) do
            (isa.gx:gx-fifo-byte g (mem-read 8 (+ addr i)))
            (setq i (+ i 1))))
        (dotimes (i len)
          (isa.gx:gx-fifo-byte g (gc-read8 (+ addr i))))))
  nil)

(defun cp-fifo-drain ()
  "drain [CP_FIFO_RPTR..CP_FIFO_WPTR) from RAM into GX when GPReadEnable=1 (including pre-buffered
   commands when GPLinkEnable is also set; steady-state linked mode has rptr==wptr and dist==0),
   stopping at CP_FIFO_BP when GPBPEnable=1 and raising CP_SR bit 4 (BPInt)"
  (let ((cr (aref *cp-regs* 1)))
    (declare (type u16 cr))
    (when (logbitp 0 cr)
      (let* ((mask (wgp-mask))
             (amask (logior mask #x1F))
             (base (logand (cp-reg32 16) mask))
             (end (logand (cp-reg32 18) mask))
             (dist (cp-reg32 24))
             (wptr (logand (cp-reg32 26) amask))
             (rptr (logand (cp-reg32 28) amask))
             (bp (logand (cp-reg32 30) mask))
             (bp-en (logbitp 1 cr)))
        (declare (type u32 mask amask base end dist wptr rptr bp))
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
                (when (> take 0)
                  (with-time-bucket-void (:draw)
                    (let* ((first (min take (- limit rptr)))
                           (second (- take first)))
                      (declare (type u32 first second))
                      (cp-fifo-drain-span rptr first)
                      (when (> second 0)
                        (cp-fifo-drain-span base second))
                      (setq rptr (if (> second 0)
                                     (+ base second)
                                     (let ((nr (+ rptr first)))
                                       (declare (type u32 nr))
                                       (if (>= nr limit) base nr)))))
                    (cp-set-reg32 28 rptr)
                    (cp-set-reg32 24 (if (>= dist take) (- dist take) 0))
                    (gx-signals)))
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

(defun cp-set-status (v)
  "internal helper to set CP_SR status bits and update the PI CP interrupt line"
  (declare (type u16 v))
  (setf (aref *cp-regs* 0) v)
  (cp-lines)
  nil)

;;; the command processor's and the pixel engine's registers

(defun cp-write-cr (v)
  (declare (type u16 v))
  (let ((old-link (logbitp 4 (aref *cp-regs* 1))))
    (setf (aref *cp-regs* 1) v)
    (when (not (logbitp 1 v))
      (setf (aref *cp-regs* 0) (logandc2 (aref *cp-regs* 0) #x10)))
    (when (not (eq old-link (logbitp 4 v)))
      (gx-wgp-reset)))
  (cp-lines)
  (cp-fifo-drain))

(defun cp-drain-unlinked ()
  (let* ((mask (wgp-mask))
         (amask (logior mask #x1F))
         (base (logand (cp-reg32 16) mask))
         (end (logand (cp-reg32 18) mask))
         (wptr (logand (cp-reg32 26) amask))
         (rptr (logand (cp-reg32 28) amask)))
    (declare (type u32 mask amask base end wptr rptr))
    (when (and (not (logbitp 4 (aref *cp-regs* 1)))
               (or (>= wptr rptr)
                   (= (ash base -16) (ash end -16))))
      (cp-fifo-drain))))

;; (no offset wraps: an offset with no register is counted). Below 80h a halfword that has no register here is kept
;; as written.
(defdevice cp :size #x100000000 :aligned t :width 16 :order :be :lanes t
  :rest (if (< off #x80) (aref *cp-regs* (ash off -1)) (progn (io-unknown +dev-cp+ off 16 0 0) 0))
  :rest-write ((if (< off #x80)
                   (setf (aref *cp-regs* (ash off -1))
                         (logior (logand (aref *cp-regs* (ash off -1)) (lognot mask)) (logand v mask)))
                   (io-unknown +dev-cp+ off 16 1 v))))
(defdevreg cp sr #x00 :place (aref *cp-regs* 0) :access :ro :read (logior (aref *cp-regs* 0) #xC))
(defdevreg cp cr #x02 :place (aref *cp-regs* 1) :access :ro :write ((cp-write-cr v)))
;; CP_CLEAR: bit 0 clears FIFO overflow, bit 1 clears FIFO underflow in CP_SR
(defdevreg cp clear #x04 :place (aref *cp-regs* 2) :access :ro
  :write ((setf (aref *cp-regs* 0) (logandc2 (aref *cp-regs* 0) (logand written 3)))
          (cp-lines)))
;; the FIFO's pointers, low and high halves: base 20h, end 24h, watermarks 28h and 2Ch, distance 30h, write 34h, read
;; 38h, breakpoint 3Ch. A write of the high half of the distance, write pointer or breakpoint drains; a write
;; of a low half drains while the CP is not linked and the write pointer is not behind.
(defdevreg cp distance-lo #x30 :place (aref *cp-regs* 24) :write ((cp-drain-unlinked)))
(defdevreg cp distance-hi #x32 :place (aref *cp-regs* 25) :write ((cp-fifo-drain)))
(defdevreg cp wptr-lo     #x34 :place (aref *cp-regs* 26) :write ((cp-drain-unlinked)))
(defdevreg cp wptr-hi     #x36 :place (aref *cp-regs* 27) :write ((cp-fifo-drain)))
(defdevreg cp rptr-lo     #x38 :place (aref *cp-regs* 28))
(defdevreg cp rptr-hi     #x3A :place (aref *cp-regs* 29) :write ((cp-fifo-drain)))
(defdevreg cp bp-lo       #x3C :place (aref *cp-regs* 30) :write ((cp-drain-unlinked)))
(defdevreg cp bp-hi       #x3E :place (aref *cp-regs* 31) :write ((cp-fifo-drain)))
(define-device-access cp :read cp-read16 :write cp-write-masked :parts (cp-part-read cp-part-write))
(defun cp-write16 (off v) (declare (type u32 off) (type u16 v)) (cp-write-masked off v #xFFFF))

(defdevice pe :size #x100000000 :aligned t :width 16 :order :be :lanes t
  :rest (if (< off #x80) (aref *pe-regs* (ash off -1)) (progn (io-unknown +dev-pe+ off 16 0 0) 0))
  :rest-write ((if (< off #x80)
                   (setf (aref *pe-regs* (ash off -1))
                         (logior (logand (aref *pe-regs* (ash off -1)) (lognot mask)) (logand v mask)))
                   (io-unknown +dev-pe+ off 16 1 v))))
;; the enables as written; a status written 1 is cleared
(defdevreg pe interrupt #x0A :place (aref *pe-regs* 5)
  :fields ((token-enable 0) (finish-enable 1) (token 2 1 :w1c) (finish 3 1 :w1c))
  :write ((pe-lines)))
(define-device-access pe :read pe-read16 :write pe-write-masked :parts (pe-part-read pe-part-write))
(defun pe-write16 (off v) (declare (type u32 off) (type u16 v)) (pe-write-masked off v #xFFFF))

(defun wgp-flush-line (wa)
  "flush the 32-byte *wgp-buf* burst to 32-byte aligned physical WA"
  (declare (type u32 wa))
  (let ((ram (gc-ram-span-p wa 32)))
    (declare (type u8 ram))
    (if (/= ram 0)
        (progn
          (gc-gx-touch-range wa 32)
          (dotimes (k 4)
            (let* ((o (ash k 3))
                   (w (logior (ash (the u64 (aref *wgp-buf* o)) 56)
                              (ash (the u64 (aref *wgp-buf* (+ o 1))) 48)
                              (ash (the u64 (aref *wgp-buf* (+ o 2))) 40)
                              (ash (the u64 (aref *wgp-buf* (+ o 3))) 32)
                              (ash (the u64 (aref *wgp-buf* (+ o 4))) 24)
                              (ash (the u64 (aref *wgp-buf* (+ o 5))) 16)
                              (ash (the u64 (aref *wgp-buf* (+ o 6))) 8)
                              (the u64 (aref *wgp-buf* (+ o 7))))))
              (declare (type u32 o) (type u64 w))
              (mem-write 64 (+ wa o) w)))
          (when (= ram 1) (gc-code-range wa 32)))
        (dotimes (j 32)
          (gc-write8 (+ wa j) (aref *wgp-buf* j)))))
  nil)

(defun gx-fifo-write (bytes v)
  "BYTES (1, 2, 4 or 8) bytes V written to the write-gather pipe"
  (declare (type (unsigned-byte 4) bytes) (type u64 v))
  (with-time-bucket-void (:draw)
    (let* ((cr (aref *cp-regs* 1))
           (configured (wgp-configured-p))
           (direct (or (not configured)
                       (and (logbitp 4 cr) (logbitp 0 cr) (not (logbitp 1 cr))))))
      (declare (type u16 cr))
      (if direct
          (let ((g *gx*))
            (isa.gx:gx-fifo-push g bytes v)
            (when (or (/= (isa.gx:fl-finish g) 0)
                      (/= (isa.gx:fl-token-int g) 0)
                      (/= (ldb (byte 16 0) (isa.gx:fl-token g)) (aref *pe-regs* 7)))
              (gx-signals))
            (when configured
              (let ((next (+ *wgp-count* bytes)))
                (declare (type u8 next))
                (if (>= next 32)
                    (progn
                      (setq *wgp-count* (- next 32))
                      (wgp-advance 1))
                    (setq *wgp-count* next)))))
          (dotimes (i bytes)
            (setf (aref *wgp-buf* *wgp-count*) (ldb (byte 8 (* 8 (- bytes 1 i))) v)
                  *wgp-count* (+ *wgp-count* 1))
            (when (= *wgp-count* 32)
              (wgp-flush-line (logand *pi-fifo-wptr* (wgp-mask)))
              (setq *wgp-count* 0)
              (wgp-advance 0)
              (when (and (logbitp 4 cr) (logbitp 0 cr))
                (cp-fifo-drain)))))))
  nil)

(defmacro efb-p (pa) `(= (logand ,pa #xFC000000) #x08000000))

(defun efb-read32 (pa)
  (declare (type u32 pa))
  (with-time-bucket (:draw)
    (let ((x (ldb (byte 10 2) pa)) (y (ldb (byte 10 12) pa)))
      (declare (type u32 x y))
      (if (logbitp 22 pa)
          (isa.gx:gx-peek-depth *gx* x y)
          (isa.gx:gx-peek-color *gx* x y (ldb (byte 2 0) (aref *pe-regs* 4)))))))

(defun efb-write32 (pa v)
  (declare (type u32 pa v))
  (with-time-bucket-void (:draw)
    (let ((x (ldb (byte 10 2) pa)) (y (ldb (byte 10 12) pa)))
      (declare (type u32 x y))
      (if (logbitp 22 pa) (isa.gx:gx-poke-depth *gx* x y v) (isa.gx:gx-poke-color *gx* x y v))))
  nil)
