;;;; dma.lisp - the DMA controller: seven channels between RAM and the devices, at 1F801080h.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PSXSPX] "DMA Channels": channel n has MADR (1F801080h + 10h n), BCR and
;;;; CHCR; DPCR (1F8010F0h, a master enable bit per channel, bit 4n+3) and
;;;; DICR (1F8010F4h) are shared. Channels: 0 MDEC in, 1 MDEC out, 2 GPU,
;;;; 3 CD-ROM, 4 SPU, 5 PIO, 6 OTC (the GPU's ordering table, cleared
;;;; backwards). A transfer starts when CHCR.24 is set (SyncMode 0 also
;;;; needs bit 28, which then clears), with its channel enabled in DPCR:
;;;; SyncMode 0 moves BCR words (0 = 10000h), 1 BS x BA words in blocks, 2
;;;; a linked list (a node's header: the next node in bits 0-23, its word
;;;; count in 24-31; the end marker has bit 23 set).
;;;;
;;;; Here a transfer moves its words at once (the devices are always ready:
;;;; no DREQ is modelled but the MDEC's data in, below), and completes after one cycle per word (at least
;;;; *DMA-MIN-CYCLES*), the SPU's after the access time its Delay/Size register gives (bus.lisp,
;;;; DMA-WORD-CYCLES): then CHCR.24 clears and, when DICR enables it
;;;; (bits 16+n and 23), flag 24+n sets; DICR.31 = bit 15 OR (bit 23 AND
;;;; flags), and its 0-to-1 transition raises IRQ3. MADR ends as the
;;;; manual says: unchanged in SyncMode 0, past the data in 1, the end
;;;; marker in 2.
;;;;
;;;; Who waits for the completion ("CPU Operation during DMA"): "Any read
;;;; access from RAM or I/O registers ... will stall the CPU until the DMA
;;;; is finished", and "the CPU operation resumes during periods when DMA
;;;; gets interrupted (ie. after SyncMode 1 blocks, after SyncMode 2 list
;;;; entries) (or in SyncMode 0 with Chopping enabled)", and it "can be
;;;; kept running when accessing only cache, scratchpad, COP0 and GTE".
;;;; So a burst (SyncMode 0 without chopping, CHCR.8) completes at its
;;;; event and holds the CPU's next read of RAM or a port, and its next
;;;; fetch that is no cache hit, until then (bus.lisp DMA-WAIT): the
;;;; instructions before run from the cache meanwhile. A console reads CHCR
;;;; 00000002h in the instruction after it started an OTC transfer of 8000h
;;;; words ([PS1TESTS] dma/otc-test, testOtcControlBitsAfterTransfer): that
;;;; load waits. The other transfers complete at an event, with the CPU
;;;; running: their periods, in which a console's CPU waits, are not
;;;; described.

(in-package :sys.ps1)

(declaim (type (simple-array (unsigned-byte 32) (7)) *dma-chcr*)
         (type (simple-array (unsigned-byte 64) (7)) *dma-done-at*)
         (type u32 *dma-min-cycles*))
(defparameter *dma-chcr* (make-array 7 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dma-done-at* (make-array 7 :element-type '(unsigned-byte 64) :initial-element #xFFFFFFFFFFFFFFFF))
(defparameter *dma-min-cycles* 64)

;; the registers: the window's offsets are from 1F801080h
(defdevice dma :size #x80)
(defdevreg dma madr     (#x00 :count 7 :stride #x10) :var *dma-madr* :keep #xFFFFFF)
(defdevreg dma bcr      (#x04 :count 7 :stride #x10) :var *dma-bcr*)
(defdevreg dma chcr     (#x08 :count 6 :stride #x10) :place (aref *dma-chcr* i) :keep #x717F0703
  :write ((dma-chcr-written i (devreg dma chcr i))))
;; channel 6 (OTC) has its own bits, and its step is down (bit 1)
(defdevreg dma otc-chcr #x68 :place (aref *dma-chcr* 6) :keep #x51000000
  :write ((dma-chcr-written 6 (logior (devreg dma otc-chcr) 2))))
(defdevreg dma dpcr     #x70 :var *dpcr* :reset #x07654321
  :write ((dotimes (c 7) (when (logbitp 24 (aref *dma-chcr* c)) (dma-kick c)))))
(defdevreg dma dicr     #x74 :var *dicr*
  :fields ((unknown 0 7) (force 15) (enable 16 7) (irq-enable 23) (flags 24 7 :w1c) (master 31 1 :ro))
  :write ((dicr-written old)))
(defdevreg dma x78      #x78 :access :ro :read #x7FFAC68B)
(defdevreg dma x7c      #x7C :access :ro :read #x00FFFFF7)
(define-device-access dma :read dma-read :write dma-write)

;; the devices' ends of the channels (defined in their files)
(declaim (notinline cdrom-dma-read cdrom-dma-read-block
                    mdec-dma-write mdec-dma-read mdec-dma-write-block mdec-dma-read-block
                    spu-dma-write spu-dma-read spu-dma-write-block spu-dma-read-block))
(defun cdrom-dma-read () 0)            ; a word of the CD-ROM's data FIFO
(defun cdrom-dma-read-block (addr step words contig)
  (declare (type u32 addr words) (type s32 step) (type u8 contig) (ignore addr step words contig)) nil)
(defun mdec-dma-write (w) (declare (type u32 w) (ignore w)) nil)
(defun mdec-dma-read () 0)
(defun mdec-dma-write-block (addr step words contig)
  (declare (type u32 addr words) (type s32 step) (type u8 contig) (ignore addr step words contig)) nil)
(defun mdec-dma-read-block (addr step words contig)
  (declare (type u32 addr words) (type s32 step) (type u8 contig) (ignore addr step words contig)) nil)
(defun spu-dma-write (w) (declare (type u32 w) (ignore w)) nil)
(defun spu-dma-read () 0)
(defun spu-dma-write-block (addr step words contig)
  (declare (type u32 addr words) (type s32 step) (type u8 contig) (ignore addr step words contig)) nil)
(defun spu-dma-read-block (addr step words contig)
  (declare (type u32 addr words) (type s32 step) (type u8 contig) (ignore addr step words contig)) nil)
;; the cycles a word of channel CH's transfer takes, TO-DEV 1 into the device (bus.lisp)
(declaim (notinline dma-word-cycles))
(defun dma-word-cycles (ch to-dev) (declare (type u8 ch to-dev) (ignore ch to-dev)) 1)

(defun dicr-master (d)
  "DICR.31 of the word D"
  (declare (type u32 d))
  (if (or (logbitp 15 d) (and (logbitp 23 d) (/= (logand d #x7F000000) 0))) 1 0))

(defun dicr-written (old)
  "DICR was written over OLD: bit 31 follows, and its rise raises the interrupt"
  (declare (type u32 old))
  (setq *dicr* (logior (logand *dicr* #x7FFFFFFF) (ash (dicr-master *dicr*) 31)))
  (when (and (= (dicr-master old) 0) (= (dicr-master *dicr*) 1)) (irq-raise +irq-dma+))
  nil)

(defun dma-finish (ch)
  "channel CH's transfer completes"
  (declare (type u8 ch))
  (setf (aref *dma-chcr* ch) (logand (aref *dma-chcr* ch) (lognot #x11000000)))
  (when (and (logbitp (+ 16 ch) *dicr*) (logbitp 23 *dicr*))
    (let ((old (dicr-master *dicr*)))
      (setq *dicr* (logior *dicr* (ash 1 (+ 24 ch))))
      (setq *dicr* (logior (logand *dicr* #x7FFFFFFF) (ash (dicr-master *dicr*) 31)))
      (when (and (= old 0) (= (dicr-master *dicr*) 1)) (irq-raise +irq-dma+))))
  nil)

(declaim (type u32 *dma-retry*))
(defparameter *dma-retry* 0)            ; channels whose device became ready: tried again at the event

(defun dma-schedule ()
  (let ((m (if (= *dma-retry* 0) ev-never *now*)))
    (declare (type u64 m))
    (dotimes (ch 7) (setq m (min m (aref *dma-done-at* ch))))
    (sched-at ev-dma m))
  nil)

(defun dma-retry (ch)
  "channel CH's device can now serve a transfer that waited (the MDEC's output)"
  (declare (type u8 ch))
  (setq *dma-retry* (logior *dma-retry* (ash 1 ch)))
  (dma-schedule))

(defun dma-event ()
  (dotimes (ch 7)
    (when (<= (aref *dma-done-at* ch) *now*)
      (setf (aref *dma-done-at* ch) ev-never)
      (dma-finish ch)))
  (let ((r *dma-retry*))
    (setq *dma-retry* 0)
    (dotimes (ch 7)
      (when (logbitp ch r) (dma-kick ch))))
  (dma-schedule))

(defmacro ram-word (a) `(ram-read32 (logand ,a #x1FFFFC)))
(defmacro ram-write32-raw (p v) `(mem-write 32 ,p (bswap 32 ,v)))
(defmacro dma-code-range (p bytes) `(build-case (:interp nil) (t (code-range-check ,p ,bytes))))
;; On LV2/Horizon/DOS (connone.h) --gpu-record records nothing (gp1-command and ps1-vblank still emit the one-time notice if set)
(defmacro dma-gp0-record (w)
  (if (member (getf (find-model 'build nil) :platform :unix) '(:lv2 :horizon :dos))
      nil
      `(host-ps1-gpu-record 0 ,w)))

;;; ---- the GPU's drawing time ------------------------------------------------------------------
;;;
;;; The GPU draws in the time [BEETLEPSX] charges (psxgpu GPU-WORK, two units a CPU cycle) while its commands complete
;;; at once here: GPUSTAT.26 stays low from a command until that time has passed after the drawing before it, as a
;;; console's goes low while it draws ([PSXSPX] "GPU Status Register", "Ready Bits": bit 26 "is busy with command
;;; execution"). GP1(00h) and GP1(01h) end it, as [BEETLEPSX] does.

(declaim (type u64 *gpu-busy-until* *gpu-work-seen*))
(defparameter *gpu-busy-until* 0)       ; the cycle the drawing ends
(defparameter *gpu-work-seen* 0)        ; GPU-WORK when it was last added

(defun gpu-drawing-time ()
  "the drawing time the GPU's last words took, added to its busy time"
  (let ((w (gpu-work *gpu*)))
    (declare (type u64 w))
    (unless (= w *gpu-work-seen*)
      (setq *gpu-busy-until* (+ (max *now* *gpu-busy-until*) (ash (+ (- w *gpu-work-seen*) 1) -1))
            *gpu-work-seen* w)))
  nil)

;; the binary defines it again (show.lisp) to land GPU-owned VRAM before CPU reads or RMW transfers
(declaim (notinline ps1-vram-readback))
(defun ps1-vram-readback (x y w h)
  "ensure VRAM rectangle (X, Y, W, H) is CPU-readable before GP0(C0h)/GP0(80h)/masked-GP0(A0h); nothing without a presenter"
  (declare (type u32 x y w h) (ignore x y w h))
  nil)

(declaim (type u32 *ps1-rd-x* *ps1-rd-y* *ps1-rd-w* *ps1-rd-h*))
(defparameter *ps1-rd-x* 0)
(defparameter *ps1-rd-y* 0)
(defparameter *ps1-rd-w* 0)
(defparameter *ps1-rd-h* 0)

(defun ps1-gp0-write (w)
  "GP0 command/data word (1F801810h or DMA channel 2): land GPU-owned VRAM before GP0(80h) copy
   and mask-checked GP0(A0h) upload, and record the GP0(C0h) readback rectangle for ps1-gpu-read"
  (declare (type u32 w))
  (when (= (gpu-mode *gpu*) 0)
    (let ((cnt (gpu-count *gpu*)))
      (declare (type u32 cnt))
      (when (> cnt 0)
        (let ((op (ash (aref (gpu-fifo *gpu*) 0) -29)))
          (declare (type u32 op))
          (cond
            ;; GP0(80h) MoveImage (4th word): land source rect (and dest rect when mask-bit test is on)
            ((and (= op 4) (= cnt 3))
             (let* ((w1 (aref (gpu-fifo *gpu*) 1))
                    (w2 (aref (gpu-fifo *gpu*) 2))
                    (sx (ldb (byte 10 0) w1)) (sy (ldb (byte 9 16) w1))
                    (dx (ldb (byte 10 0) w2)) (dy (ldb (byte 9 16) w2))
                    (ww (+ (logand (- (ldb (byte 16 0) w) 1) #x3FF) 1))
                    (hh (+ (logand (- (ldb (byte 16 16) w) 1) #x1FF) 1))
                    (gfx (gpu-gfx *gpu*)))
               (declare (type u32 w1 w2 sx sy dx dy ww hh))
               (ps1-vram-readback sx sy ww hh)
               (when (= (gs mask-bit test) 1)
                 (ps1-vram-readback dx dy ww hh))))
            ;; GP0(A0h) LoadImage (3rd word): when mask-bit test is on, land dest rect for STP check
            ((and (= op 5) (= cnt 2))
             (let ((gfx (gpu-gfx *gpu*)))
               (when (= (gs mask-bit test) 1)
                 (let* ((w1 (aref (gpu-fifo *gpu*) 1))
                        (dx (ldb (byte 10 0) w1)) (dy (ldb (byte 9 16) w1))
                        (ww (+ (logand (- (ldb (byte 16 0) w) 1) #x3FF) 1))
                        (hh (+ (logand (- (ldb (byte 16 16) w) 1) #x1FF) 1)))
                   (declare (type u32 w1 dx dy ww hh))
                   (ps1-vram-readback dx dy ww hh)))))
            ;; GP0(C0h) StoreImage (3rd word): record download rect for ps1-gpu-read
            ((and (= op 6) (= cnt 2))
             (let* ((w1 (aref (gpu-fifo *gpu*) 1))
                    (rx (ldb (byte 10 0) w1)) (ry (ldb (byte 9 16) w1))
                    (ww (+ (logand (- (ldb (byte 16 0) w) 1) #x3FF) 1))
                    (hh (+ (logand (- (ldb (byte 16 16) w) 1) #x1FF) 1)))
               (declare (type u32 w1 rx ry ww hh))
               (setq *ps1-rd-x* rx *ps1-rd-y* ry *ps1-rd-w* ww *ps1-rd-h* hh))))))))
  (gp0-write *gpu* w)
  nil)

(defun ps1-gpu-read ()
  "GPUREAD (1F801810h or DMA channel 2): land any GPU-owned VRAM overlapping an active GP0(C0h)
   download (including after an intervening GP0 draw), then read"
  (when (and (logbitp 27 (gpu-status *gpu*)) (> *ps1-rd-w* 0) (> *ps1-rd-h* 0))
    (ps1-vram-readback *ps1-rd-x* *ps1-rd-y* *ps1-rd-w* *ps1-rd-h*))
  (gpu-read *gpu*))

(defun dma-device-write (ch w)
  "word W from RAM to channel CH's device"
  (declare (type u8 ch) (type u32 w))
  (case ch
    (0 (mdec-dma-write w))
    (2 (dma-gp0-record w) (ps1-gp0-write w) (gpu-drawing-time))
    (4 (spu-dma-write w))
    (t nil))
  nil)

(defun dma-device-read (ch)
  "a word from channel CH's device to RAM"
  (declare (type u8 ch))
  (case ch
    (1 (mdec-dma-read))
    (2 (ps1-gpu-read))
    (3 (cdrom-dma-read))
    (4 (spu-dma-read))
    (t 0)))

(defun dma-run-gp0-upload (addr step words)
  "fast path for DMA2 RAM->GPU while GPU-MODE is 2 (GP0(A0h) LoadImage pixel data):
   writes two 16-bit pixels per word into GPU VRAM without per-pixel division or
   px-step dispatch -> number of words consumed (<= WORDS)"
  (declare (type u32 addr words) (type s32 step))
  (let* ((gpu *gpu*)
         (vram (gpu-vram gpu))
         (x0 (isa.psxgpu::gpu-xfer-x gpu))
         (y0 (isa.psxgpu::gpu-xfer-y gpu))
         (xw (isa.psxgpu::gpu-xfer-w gpu))
         (xh (isa.psxgpu::gpu-xfer-h gpu))
         (i (isa.psxgpu::gpu-xfer-i gpu))
         (n (isa.psxgpu::gpu-xfer-n gpu))
         (stat (gpu-stat gpu))
         (mask-set (if (logbitp 11 stat) #x8000 0))
         (mask-test (logbitp 12 stat))
         (cx (if (> xw 0) (mod i xw) 0))
         (cy (if (> xw 0) (floor i xw) 0))
         (vrow (ash (logand (+ y0 cy) 511) 10))
         (p0 (logand addr #x1FFFFC))
         (contig (and (= step 4) (< words #x80000) (<= (+ p0 (* 4 words)) #x200000)))
         (p p0)
         (a addr)
         (k 0))
    (declare (type u32 x0 y0 xw xh i n stat mask-set cx cy vrow p0 p a k))
    (cond
      ((and (not mask-test) contig (<= (+ x0 xw) 1024))
       ;; Hot path: unmasked contiguous forward LoadImage with no X-wrap
       (loop while (and (< k words) (< i n)) do
         (let ((w (ram-read32 p)))
           (declare (type u32 w))
           (dma-gp0-record w)
           (if (and (<= (+ cx 2) xw) (<= (+ i 2) n))
               (let ((idx (+ vrow x0 cx)))
                 (declare (type u32 idx))
                 (setf (aref vram idx) (wrap 16 (logior (logand w #xFFFF) mask-set))
                       (aref vram (+ idx 1)) (wrap 16 (logior (ash w -16) mask-set)))
                 (setq i (+ i 2) cx (+ cx 2))
                 (when (= cx xw)
                   (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10))))
               (progn
                 (setf (aref vram (+ vrow x0 cx)) (wrap 16 (logior (logand w #xFFFF) mask-set)))
                 (setq i (+ i 1) cx (+ cx 1))
                 (when (= cx xw)
                   (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10)))
                 (when (< i n)
                   (setf (aref vram (+ vrow x0 cx)) (wrap 16 (logior (ash w -16) mask-set)))
                   (setq i (+ i 1) cx (+ cx 1))
                   (when (= cx xw)
                     (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10))))))
           (setq p (+ p 4) k (+ k 1)))))
      (mask-test
       (loop while (and (< k words) (< i n)) do
         (let ((w (if contig (ram-read32 p) (ram-word a))))
           (declare (type u32 w))
           (dma-gp0-record w)
           (let ((idx (+ vrow (logand (+ x0 cx) 1023))))
             (declare (type u32 idx))
             (unless (logbitp 15 (aref vram idx))
               (setf (aref vram idx) (wrap 16 (logior (logand w #xFFFF) mask-set)))))
           (setq i (+ i 1) cx (+ cx 1))
           (when (= cx xw)
             (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10)))
           (when (< i n)
             (let ((idx (+ vrow (logand (+ x0 cx) 1023))))
               (declare (type u32 idx))
               (unless (logbitp 15 (aref vram idx))
                 (setf (aref vram idx) (wrap 16 (logior (ash w -16) mask-set)))))
             (setq i (+ i 1) cx (+ cx 1))
             (when (= cx xw)
               (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10))))
           (if contig (setq p (+ p 4)) (setq a (wrap 24 (+ a step))))
           (setq k (+ k 1)))))
      (t
       (loop while (and (< k words) (< i n)) do
         (let ((w (if contig (ram-read32 p) (ram-word a))))
           (declare (type u32 w))
           (dma-gp0-record w)
           (setf (aref vram (+ vrow (logand (+ x0 cx) 1023)))
                 (wrap 16 (logior (logand w #xFFFF) mask-set)))
           (setq i (+ i 1) cx (+ cx 1))
           (when (= cx xw)
             (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10)))
           (when (< i n)
             (setf (aref vram (+ vrow (logand (+ x0 cx) 1023)))
                   (wrap 16 (logior (ash w -16) mask-set)))
             (setq i (+ i 1) cx (+ cx 1))
             (when (= cx xw)
               (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10))))
           (if contig (setq p (+ p 4)) (setq a (wrap 24 (+ a step))))
           (setq k (+ k 1))))))
    (setf (isa.psxgpu::gpu-xfer-i gpu) i)
    (when (>= i n)
      (setf (gpu-mode gpu) 0)
      (gpu-written gpu x0 y0 xw xh))
    k))

(defun dma-run-gp0-download (addr step words contig)
  "fast path for DMA2 GPU->RAM (GP0(C0h) StoreImage): reads two 16-bit pixels per word from GPU VRAM
   without per-pixel division, matching GPU-READ bit-for-bit including odd pixel counts and latch hold"
  (declare (type u32 addr words) (type s32 step) (type u8 contig))
  (let* ((gpu *gpu*)
         (vram (gpu-vram gpu))
         (x0 (isa.psxgpu::gpu-rd-x gpu))
         (y0 (isa.psxgpu::gpu-rd-y gpu))
         (xw (isa.psxgpu::gpu-rd-w gpu))
         (i (isa.psxgpu::gpu-rd-i gpu))
         (n (isa.psxgpu::gpu-rd-n gpu))
         (latch (isa.psxgpu::gpu-latch gpu))
         (p (if (= contig 1) (logand addr #x1FFFFC) addr))
         (k 0))
    (declare (type u32 x0 y0 xw i n latch p k))
    (when (and (< i n) (> xw 0))
      (let* ((cx (mod i xw))
             (cy (floor i xw))
             (vrow (ash (logand (+ y0 cy) 511) 10))
             (no-x-wrap (<= (+ x0 xw) 1024)))
        (declare (type u32 cx cy vrow))
        (if (and (= contig 1) (= step 4) no-x-wrap)
            (loop while (and (< k words) (< i n)) do
              (let ((w 0))
                (declare (type u32 w))
                (if (<= (+ cx 2) xw)
                    (let ((idx (+ vrow x0 cx)))
                      (declare (type u32 idx))
                      (setq w (logior (aref vram idx) (ash (aref vram (+ idx 1)) 16))
                            i (+ i 2) cx (+ cx 2))
                      (when (= cx xw)
                        (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10))))
                    (let ((p0 (aref vram (+ vrow x0 cx))))
                      (declare (type u32 p0))
                      (setq i (+ i 1) cx (+ cx 1))
                      (when (= cx xw)
                        (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10)))
                      (let ((p1 (aref vram (+ vrow x0 cx))))
                        (declare (type u32 p1))
                        (setq w (logior p0 (ash p1 16))
                              i (+ i 1) cx (+ cx 1))
                        (when (= cx xw)
                          (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10))))))
                (setq latch w)
                (ram-write32-raw p w)
                (setq p (+ p 4) k (+ k 1))))
            (loop while (and (< k words) (< i n)) do
              (let ((p0 (aref vram (+ vrow (logand (+ x0 cx) 1023)))))
                (declare (type u32 p0))
                (setq i (+ i 1) cx (+ cx 1))
                (when (= cx xw)
                  (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10)))
                (let* ((p1 (aref vram (+ vrow (logand (+ x0 cx) 1023))))
                       (w (logior p0 (ash p1 16))))
                  (declare (type u32 p1 w))
                  (setq i (+ i 1) cx (+ cx 1))
                  (when (= cx xw)
                    (setq cx 0 cy (+ cy 1) vrow (ash (logand (+ y0 cy) 511) 10)))
                  (setq latch w)
                  (if (= contig 1)
                      (ram-write32-raw p w)
                      (ram-write32 (logand p #x1FFFFC) w))
                  (setq p (if (= contig 1) (wrap 32 (+ p step)) (wrap 24 (+ p step)))
                        k (+ k 1)))))))
      (setf (isa.psxgpu::gpu-rd-i gpu) i
            (isa.psxgpu::gpu-latch gpu) latch))
    (loop while (< k words) do
      (if (= contig 1)
          (ram-write32-raw p latch)
          (ram-write32 (logand p #x1FFFFC) latch))
      (setq p (if (= contig 1) (wrap 32 (+ p step)) (wrap 24 (+ p step)))
            k (+ k 1))))
  nil)

(defmacro dma-sync-gpu-work (gpu now busy wseen)
  `(let ((gw (gpu-work ,gpu)))
     (declare (type u64 gw))
     (unless (= gw ,wseen)
       (setq ,busy (wrap 64 (+ (if (> ,now ,busy) ,now ,busy) (ash (+ (- gw ,wseen) 1) -1)))
             ,wseen gw))))

(defun dma-run-gp0-list (addr)
  "DMA2 SyncMode 2 (GP0 linked list): fast-skips empty OT nodes and batches complete GP0 commands -> words moved"
  (declare (type u32 addr))
  (let* ((gpu *gpu*)
         (fifo (gpu-fifo gpu))
         (now *now*)
         (busy *gpu-busy-until*)
         (wseen *gpu-work-seen*)
         (trace *gp0-trace*)
         (fast (and (= trace 0) (= (gpu-mode gpu) 0) (= (gpu-count gpu) 0)))
         (moved 0)
         (guard 0))
    (declare (type u64 now busy wseen) (type u32 moved guard) (type u8 trace))
    (setq addr (logand addr #x1FFFFC))
    (loop
      (let ((hdr (ram-read32 addr)))
        (declare (type u32 hdr))
        ;; Tight fast-skip for empty OT nodes: n = (hdr >> 24) == 0 and end-bit 23 == 0 iff hdr < #x800000
        (when (and (< hdr #x800000) (< guard #x100000))
          (let ((g0 guard))
            (declare (type u32 g0))
            (loop while (and (< hdr #x800000) (< guard #x100000)) do
              (setq guard (+ guard 1)
                    addr (logand hdr #x1FFFFC)
                    hdr (ram-read32 addr)))
            (setq moved (+ moved (- guard g0)))))
        (let ((n (ash hdr -24)))
          (declare (type u32 n))
          (when (> n 0)
            (let ((p0 (logand (+ addr 4) #x1FFFFC)))
              (declare (type u32 p0))
              (if (<= (+ p0 (ash n 2)) #x200000)
                  (let ((p p0) (k 0))
                    (declare (type u32 p k))
                    (loop while (< k n) do
                      (let ((w (ram-read32 p)))
                        (declare (type u32 w))
                        (if fast
                            (let ((op (ash w -29)))
                              (declare (type u32 op))
                              (cond
                                ;; GP0(E0h..FFh): always 1 word, never touches gpu-mode/count/work or fifo
                                ((= op 7)
                                 (dma-gp0-record w)
                                 (gp0-execute gpu w)
                                 (setq p (+ p 4) k (+ k 1)))
                                ((< op 4)
                                 (let ((need (gp0-words w)))
                                   (declare (type u32 need))
                                   (if (and (> need 0) (<= (+ k need) n))
                                       (progn
                                         (dma-gp0-record w)
                                         (setf (aref fifo 0) w)
                                         (setq p (+ p 4))
                                         (when (> need 1)
                                           (let ((j 1))
                                             (declare (type u32 j))
                                             (loop while (< j need) do
                                               (let ((wj (ram-read32 p)))
                                                 (declare (type u32 wj))
                                                 (dma-gp0-record wj)
                                                 (setf (aref fifo j) wj))
                                               (setq p (+ p 4) j (+ j 1)))))
                                         (gp0-execute gpu w)
                                         (when (and (= op 2) (logbitp 27 w))
                                           (setq fast nil))
                                         (dma-sync-gpu-work gpu now busy wseen)
                                         (setq k (+ k need)))
                                       (progn
                                         (dma-gp0-record w)
                                         (ps1-gp0-write w)
                                         (dma-sync-gpu-work gpu now busy wseen)
                                         (setq fast (and (= (gpu-mode gpu) 0) (= (gpu-count gpu) 0))
                                               p (+ p 4) k (+ k 1))))))
                                (t
                                 (dma-gp0-record w)
                                 (ps1-gp0-write w)
                                 (dma-sync-gpu-work gpu now busy wseen)
                                 (setq fast (and (= (gpu-mode gpu) 0) (= (gpu-count gpu) 0))
                                       p (+ p 4) k (+ k 1)))))
                            (progn
                              (dma-gp0-record w)
                              (ps1-gp0-write w)
                              (dma-sync-gpu-work gpu now busy wseen)
                              (setq fast (and (= trace 0) (= (gpu-mode gpu) 0) (= (gpu-count gpu) 0))
                                    p (+ p 4) k (+ k 1)))))))
                  (progn
                    (dotimes (k n)
                      (let ((w (ram-word (+ addr 4 (ash k 2)))))
                        (declare (type u32 w))
                        (dma-gp0-record w)
                        (ps1-gp0-write w)
                        (dma-sync-gpu-work gpu now busy wseen)))
                    (setq fast (and (= trace 0) (= (gpu-mode gpu) 0) (= (gpu-count gpu) 0)))))))
          (setq moved (+ moved n 1) guard (+ guard 1))
          (when (or (logbitp 23 hdr) (> guard #x100000))
            (setq *gpu-busy-until* busy *gpu-work-seen* wseen)
            (setf (aref *dma-madr* 2) (logand hdr #xFFFFFF))
            (return moved))
          (setq addr (logand hdr #x1FFFFC)))))))

(defun dma-run-gp0-block (addr step words)
  "DMA2 RAM->GPU SyncMode 0/1 transfer: fast bulk path for LoadImage data and complete GP0 commands -> final 24-bit ADDR"
  (declare (type u32 addr words) (type s32 step))
  (let* ((gpu *gpu*)
         (fifo (gpu-fifo gpu))
         (now *now*)
         (busy *gpu-busy-until*)
         (wseen *gpu-work-seen*)
         (trace *gp0-trace*)
         (k 0))
    (declare (type u64 now busy wseen) (type u32 k) (type u8 trace))
    (loop while (< k words) do
      (if (= (gpu-mode gpu) 2)
          (let ((done (dma-run-gp0-upload addr step (- words k))))
            (declare (type u32 done))
            (setq k (+ k done)
                  addr (if (= step 4)
                           (wrap 24 (+ addr (ash done 2)))
                           (wrap 24 (- addr (ash done 2))))))
          (let* ((left (- words k))
                 (p0 (logand addr #x1FFFFC))
                 (contig (and (= step 4) (< left #x80000) (<= (+ p0 (ash left 2)) #x200000)))
                 (fast (and (= trace 0) (= (gpu-mode gpu) 0) (= (gpu-count gpu) 0)))
                 (p p0))
            (declare (type u32 left p0 p))
            (loop while (and (< k words) (/= (gpu-mode gpu) 2)) do
              (let ((w (if contig (ram-read32 p) (ram-word addr))))
                (declare (type u32 w))
                (if fast
                    (let ((op (ash w -29)))
                      (declare (type u32 op))
                      (cond
                        ((= op 7)
                         (dma-gp0-record w)
                         (gp0-execute gpu w)
                         (when contig (setq p (+ p 4)))
                         (setq addr (wrap 24 (+ addr step)) k (+ k 1)))
                        ((< op 4)
                         (let ((need (gp0-words w)))
                           (declare (type u32 need))
                           (if (and (> need 0) (<= (+ k need) words))
                               (progn
                                 (dma-gp0-record w)
                                 (setf (aref fifo 0) w)
                                 (if contig
                                     (progn
                                       (setq p (+ p 4))
                                       (when (> need 1)
                                         (let ((j 1))
                                           (declare (type u32 j))
                                           (loop while (< j need) do
                                             (let ((wj (ram-read32 p)))
                                               (declare (type u32 wj))
                                               (dma-gp0-record wj)
                                               (setf (aref fifo j) wj))
                                             (setq p (+ p 4) j (+ j 1)))))
                                       (setq addr (wrap 24 (+ addr (ash need 2)))))
                                     (progn
                                       (setq addr (wrap 24 (+ addr step)))
                                       (when (> need 1)
                                         (let ((j 1))
                                           (declare (type u32 j))
                                           (loop while (< j need) do
                                             (let ((wj (ram-word addr)))
                                               (declare (type u32 wj))
                                               (dma-gp0-record wj)
                                               (setf (aref fifo j) wj))
                                             (setq addr (wrap 24 (+ addr step)) j (+ j 1)))))))
                                 (gp0-execute gpu w)
                                 (when (and (= op 2) (logbitp 27 w))
                                   (setq fast nil))
                                 (dma-sync-gpu-work gpu now busy wseen)
                                 (setq k (+ k need)))
                               (progn
                                 (dma-gp0-record w)
                                 (ps1-gp0-write w)
                                 (dma-sync-gpu-work gpu now busy wseen)
                                 (setq fast (and (= (gpu-mode gpu) 0) (= (gpu-count gpu) 0)))
                                 (when contig (setq p (+ p 4)))
                                 (setq addr (wrap 24 (+ addr step)) k (+ k 1))))))
                        (t
                         (dma-gp0-record w)
                         (ps1-gp0-write w)
                         (dma-sync-gpu-work gpu now busy wseen)
                         (setq fast (and (= (gpu-mode gpu) 0) (= (gpu-count gpu) 0)))
                         (when contig (setq p (+ p 4)))
                         (setq addr (wrap 24 (+ addr step)) k (+ k 1)))))
                    (progn
                      (dma-gp0-record w)
                      (ps1-gp0-write w)
                      (dma-sync-gpu-work gpu now busy wseen)
                      (setq fast (and (= trace 0) (= (gpu-mode gpu) 0) (= (gpu-count gpu) 0)))
                      (when contig (setq p (+ p 4)))
                      (setq addr (wrap 24 (+ addr step)) k (+ k 1)))))))))
    (setq *gpu-busy-until* busy *gpu-work-seen* wseen)
    addr))

(defun dma-run-otc (addr words)
  "DMA6 (OTC): link WORDS entries backwards from ADDR, ending with #xFFFFFF -> final 24-bit ADDR"
  (declare (type u32 addr words))
  (when (= words 0) (return-from dma-run-otc addr))
  (let* ((p0 (logand addr #x1FFFFC))
         (bytes (ash words 2)))
    (declare (type u32 p0 bytes))
    (if (and (< words #x80000) (>= p0 (- bytes 4)))
        (let ((base (- p0 (- bytes 4)))
              (p p0)
              (rem (- words 1)))
          (declare (type u32 base p rem))
          (dma-code-range base bytes)
          (if (= addr p0)
              ;; Common case: MADR in 0..2 MiB, p >= bytes - 4 so p - 4 never underflows
              (progn
                (loop while (> rem 0) do
                  (let ((next (- p 4)))
                    (declare (type u32 next))
                    (ram-write32-raw p next)
                    (setq p next rem (- rem 1))))
                (ram-write32-raw p #xFFFFFF)
                (wrap 24 (- p 4)))
              (let ((a addr))
                (declare (type u32 a))
                (loop while (> rem 0) do
                  (let ((next (- a 4)))
                    (declare (type u32 next))
                    (ram-write32-raw p next)
                    (setq p (- p 4) a next rem (- rem 1))))
                (ram-write32-raw p #xFFFFFF)
                (wrap 24 (- a 4)))))
        (progn
          (dotimes (k words)
            (ram-write32 (logand addr #x1FFFFC) (if (= k (- words 1)) #xFFFFFF (logand (- addr 4) #xFFFFFF)))
            (setq addr (wrap 24 (- addr 4))))
          addr))))

(defun dma-run-to-ram (ch addr step words)
  "DMA device->RAM transfer for channel CH (1 MDEC, 2 GPU, 3 CD-ROM, 4 SPU) with batched code-range check -> final 24-bit ADDR"
  (declare (type u8 ch) (type u32 addr words) (type s32 step))
  (when (= words 0) (return-from dma-run-to-ram addr))
  (when (and (= ch 2) (logbitp 27 (gpu-status *gpu*)) (> *ps1-rd-w* 0) (> *ps1-rd-h* 0))
    (ps1-vram-readback *ps1-rd-x* *ps1-rd-y* *ps1-rd-w* *ps1-rd-h*))
  (let* ((p0 (logand addr #x1FFFFC))
         (bytes (ash words 2))
         (contig (if (and (< words #x80000)
                          (if (= step 4)
                              (<= (+ p0 bytes) #x200000)
                              (>= p0 (- bytes 4))))
                     1 0)))
    (declare (type u32 p0 bytes) (type u8 contig))
    (when (= contig 1)
      (dma-code-range (if (= step 4) p0 (- p0 (- bytes 4))) bytes))
    (case ch
      (1 (mdec-dma-read-block addr step words contig))
      (2 (dma-run-gp0-download addr step words contig))
      (3 (cdrom-dma-read-block addr step words contig))
      (4 (spu-dma-read-block addr step words contig))
      (t (if (= contig 1)
             (let ((p p0))
               (declare (type u32 p))
               (dotimes (k words) (ram-write32-raw p 0) (setq p (wrap 32 (+ p step)))))
             (let ((a addr))
               (declare (type u32 a))
               (dotimes (k words) (ram-write32 (logand a #x1FFFFC) 0) (setq a (wrap 24 (+ a step))))))))
    (if (= step 4)
        (wrap 24 (+ addr bytes))
        (wrap 24 (- addr bytes)))))

(defun dma-run-to-dev-simple (ch addr step words)
  "DMA RAM->device transfer for non-GPU channels (0 MDEC, 4 SPU) -> final 24-bit ADDR"
  (declare (type u8 ch) (type u32 addr words) (type s32 step))
  (when (= words 0) (return-from dma-run-to-dev-simple addr))
  (let* ((p0 (logand addr #x1FFFFC))
         (bytes (ash words 2))
         (contig (if (and (< words #x80000)
                          (if (= step 4)
                              (<= (+ p0 bytes) #x200000)
                              (>= p0 (- bytes 4))))
                     1 0)))
    (declare (type u32 p0 bytes) (type u8 contig))
    (case ch
      (0 (mdec-dma-write-block addr step words contig))
      (4 (spu-dma-write-block addr step words contig))
      (t nil))
    (if (= step 4) (wrap 24 (+ addr bytes)) (wrap 24 (- addr bytes)))))

(defun dma-run-ch (ch to-dev step sync)
  "channel CH's transfer with hoisted CHCR fields -> the words moved"
  (declare (type u8 ch sync) (type s32 step))
  (with-time-bucket-id ((case ch (2 +tb-draw+) ((0 1) +tb-media+) (4 +tb-audio+) (t +tb-none+)))
    (let* ((addr (logand (aref *dma-madr* ch) #xFFFFFC))
           (bcr (aref *dma-bcr* ch))
           (moved 0))
      (declare (type u32 addr bcr) (type u64 moved))
      (cond
        ((= sync 2)
         ;; a linked list: nodes until the end marker (bit 23 of the next pointer)
         (if (= ch 2)
             (setq moved (dma-run-gp0-list addr))
             (let ((guard 0))
               (declare (type u32 guard))
               (loop
                 (let* ((hdr (ram-word addr)) (n (ash hdr -24)))
                   (dotimes (k n)
                     (dma-device-write ch (ram-word (+ addr 4 (* 4 k)))))
                   (setq moved (+ moved n 1) guard (+ guard 1))
                   (when (or (logbitp 23 hdr) (> guard #x100000))
                     (setf (aref *dma-madr* ch) (logand hdr #xFFFFFF))
                     (return))
                   (setq addr (logand hdr #x1FFFFC)))))))
        ((and (= ch 0) (= sync 1))
         (let* ((bs (if (= (logand bcr #xFFFF) 0) #x10000 (logand bcr #xFFFF)))
                (ba (if (= (ash bcr -16) 0) #x10000 (ash bcr -16))) (done 0))
           (declare (type u32 bs ba done))
           (loop while (and (< done ba) (mdec-dreq0)) do
             (setq addr (dma-run-to-dev-simple 0 addr step bs)
                   done (+ done 1)))
           (setq moved (wrap 64 (* (the u64 done) (the u64 bs))))
           (if (< done ba)
               (progn
                 (setq *dma-partial* 1)
                 (setf (aref *dma-madr* ch) addr (aref *dma-bcr* ch) (logior (ash (- ba done) 16) (logand bcr #xFFFF))))
               (setf (aref *dma-madr* ch) addr (aref *dma-bcr* ch) (logand bcr #xFFFF)))))
        (t
         (let ((words (if (= sync 0)
                          (if (= (logand bcr #xFFFF) 0) #x10000 (logand bcr #xFFFF))
                          (* (if (= (logand bcr #xFFFF) 0) #x10000 (logand bcr #xFFFF))
                             (if (= (ash bcr -16) 0) #x10000 (ash bcr -16))))))
           (declare (type u32 words))
           (cond
             ((= ch 6)
              (setq addr (dma-run-otc addr words)))
             ((and (= ch 2) to-dev)
              (setq addr (dma-run-gp0-block addr step words)))
             (to-dev
              (setq addr (dma-run-to-dev-simple ch addr step words)))
             (t
              (setq addr (dma-run-to-ram ch addr step words))))
           (setq moved words)
           (when (= sync 1)
             (setf (aref *dma-madr* ch) addr (aref *dma-bcr* ch) (logand bcr #xFFFF))))))
      moved)))

(defun dma-run (ch)
  "channel CH's transfer, all of it -> the words moved"
  (declare (type u8 ch))
  (let ((chcr (aref *dma-chcr* ch)))
    (declare (type u32 chcr))
    (dma-run-ch ch (logbitp 0 chcr) (if (logbitp 1 chcr) -4 4) (bit-field chcr 9 2))))

(declaim (notinline mdec-dma-ready mdec-dreq0))
(defun mdec-dma-ready (words) (declare (type u32 words) (ignore words)) t)   ; mdec.lisp
(defun mdec-dreq0 () t)                                                    ; mdec.lisp

;; SyncMode 1 into the MDEC moves a block while the MDEC asks for data in ([PSXSPX] "MDEC Status Register":
;; DREQ0, off once "Last word received"): a transfer whose blocks outnumber the command's parameters (a count of
;; 0, 10000h blocks) stops there, busy, MADR and BCR where it is, and goes on when a command is written
(declaim (type u8 *dma-partial*))
(defparameter *dma-partial* 0)

(defun dma-words (ch)
  "the words channel CH's block transfer moves"
  (declare (type u8 ch))
  (let ((bcr (aref *dma-bcr* ch)))
    (* (if (= (logand bcr #xFFFF) 0) #x10000 (logand bcr #xFFFF))
       (if (= (bit-field (aref *dma-chcr* ch) 9 2) 0) 1 (if (= (ash bcr -16) 0) #x10000 (ash bcr -16))))))

(defun dma-start-p (ch)
  "channel CH's transfer can start: enabled, started, and its device asks
   for it (MDEC out: its FIFO holds the whole transfer)"
  (declare (type u8 ch))
  (let ((c (aref *dma-chcr* ch)))
    (and (logbitp (+ 3 (* 4 ch)) *dpcr*) (logbitp 24 c)
         (or (/= (bit-field c 9 2) 0) (logbitp 28 c))
         (= (aref *dma-done-at* ch) ev-never)
         (or (/= ch 1) (mdec-dma-ready (dma-words 1))))))

(defun dma-burst-p (ch)
  "channel CH's transfer is a burst that nothing interrupts: SyncMode 0 without chopping (CHCR.8)"
  (declare (type u8 ch))
  (let ((c (aref *dma-chcr* ch)))
    (and (= (bit-field c 9 2) 0) (not (logbitp 8 c)))))

(defun dma-kick (ch)
  "start channel CH's transfer if it is due; it completes at its event, and a burst holds the CPU's reads of RAM
   and the ports until then (*DMA-BUSY-UNTIL*, bus.lisp DMA-WAIT)"
  (declare (type u8 ch))
  (let ((c (aref *dma-chcr* ch)))
    (declare (type u32 c))
    (when (and (logbitp 24 c)
               (logbitp (+ 3 (ash ch 2)) *dpcr*)
               (= (aref *dma-done-at* ch) ev-never))
      (let ((sync (bit-field c 9 2)))
        (declare (type u8 sync))
        (when (and (or (/= sync 0) (logbitp 28 c))
                   (or (/= ch 1) (mdec-dma-ready (dma-words 1))))
          (let ((to-dev (logbitp 0 c))
                (step (if (logbitp 1 c) -4 4))
                (burst (and (= sync 0) (not (logbitp 8 c)))))
            (declare (type s32 step))
            (setf (aref *dma-chcr* ch) (logand c (lognot #x10000000)))
            (setq *dma-partial* 0)
            (let* ((n (dma-run-ch ch to-dev step sync))
                   (wcyc (if (or (= ch 1) (= ch 4))
                             (dma-word-cycles ch (if to-dev 1 0))
                             1))
                   (prod (wrap 64 (* n wcyc)))
                   (minc *dma-min-cycles*)
                   (cycles (if (> prod minc) prod minc)))
              (declare (type u64 n prod cycles) (type u32 wcyc minc))
              (unless (= *dma-partial* 1)                     ; still busy: on at the MDEC's next command
                (let ((done-at (wrap 64 (+ *now* cycles))))
                  (declare (type u64 done-at))
                  (setf (aref *dma-done-at* ch) done-at)
                  (when (and burst (> done-at *dma-busy-until*))
                    (setq *dma-busy-until* done-at))
                  (dma-schedule)))))))))
  nil)

(defun dma-chcr-written (ch c)
  "CHCR of channel CH was written, and C is what it keeps"
  (declare (type u8 ch) (type u32 c))
  (when (and (logbitp 24 c) (/= (aref *dma-done-at* ch) ev-never))
    ;; started while its last transfer's end is pending: those words moved, and the program came to
    ;; this store through loads, which wait for that end ([PSXSPX] "CPU Operation during DMA")
    (setf (aref *dma-done-at* ch) ev-never)
    (dma-finish ch)
    (dma-schedule))
  (setf (aref *dma-chcr* ch) c)          ; after the end, which clears the start bits
  (dma-kick ch))
