;;;; gpu.lisp - the 3DS's GPU in the machine: its registers, the GX commands GSP runs, guest memory for the PICA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PICA200 (src/isa/pica) as the machine sees it, through the
;;;; functions agreed between the ctr and pica branches (this file and
;;;; gpulcd.lisp replaced the ctr branch's stand-ins, gpustub.lisp):
;;;;
;;;;   (ctr-gpu-io-read addr), (ctr-gpu-io-write addr value): a GPU register
;;;;     at physical #x1EF00000-#x1EF01FFF: the PICA's 0x300 internal
;;;;     registers from #x1EF01000 (a write acts as a command list's would; a
;;;;     write of CMDBUF_TRIGGER runs that channel's list), the memory fill and
;;;;     transfer engines' registers below (their triggers run them) [3DBREW]
;;;;     "GPU/External Registers" *(unverified: from memory)*;
;;;;   (ctr-gx-run cmd): the GX command of 8 words at the guest address CMD
;;;;     (1 ProcessCommandList, 2 MemoryFill, 3 DisplayTransfer, 4
;;;;     TextureCopy, 5 FlushCacheRegions) -> the GSP interrupts it raises
;;;;     (bit 0 PSC0, 1 PSC1, 4 PPF, 5 P3D) [SCARLETNX] (services/gsp.c);
;;;;   (ctr-gpu-take-irq): the interrupts register writes raised since the
;;;;     last call (a list run by a CMDBUF_TRIGGER write, a fill or a
;;;;     transfer triggered by its register), then none.
;;;;
;;;; A GX command's addresses are the process's virtual addresses: the fill
;;;; and the transfers run on them; a command list's address becomes
;;;; physical by GSP's windows (CTR-GSP-VA->PA), and the PICA reads and
;;;; writes physical addresses through CTR-PADDR->VADDR (PICA-READ32 and
;;;; PICA-WRITE32 defined again here). Before the CPU path of a fill or a
;;;; transfer reads memory the GPU may hold newer, CTR-GPU-SYNC runs: the
;;;; presenter's hook to write its images back (none here).

(in-package :sys.ctr)

(declaim (type isa.pica:pica-gpu *gpu*))
(defparameter *gpu* (isa.pica:make-pica-gpu))
(declaim (type (simple-array (unsigned-byte 32) (1024)) *gpu-ext*))
(defparameter *gpu-ext* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)) ; #x1EF00000..
(declaim (type u32 *gpu-ready* *gpu-io-irq* *gx-runs* *gx-fills* *gx-transfers* *gx-copies* *gx-lists*
               *gx-refused*))
(defparameter *gpu-ready* 0)
(defparameter *gpu-io-irq* 0)
(defparameter *gx-runs* 0)
(defparameter *gx-fills* 0)
(defparameter *gx-transfers* 0)
(defparameter *gx-copies* 0)
(defparameter *gx-lists* 0)
(defparameter *gx-refused* 0)            ; transfers of a mode not described (scaled linear input, scale 3)

(defconstant +gpu-io+ #x1EF00000)
(defconstant +gpu-pica-io+ #x1EF01000)

(defun gpu ()
  "the PICA, set up at its first use"
  (when (= *gpu-ready* 0)
    (setq *gpu-ready* 1)
    (isa.pica:pica-gpu-init *gpu*))
  *gpu*)

;;; ---- guest memory -------------------------------------------------------------------------------

(defun isa.pica:pica-read32 (pa)
  "the PICA's read of physical PA: where the process sees it, 0 where it sees none"
  (declare (type u32 pa))
  (let ((va (ctr-paddr->vaddr pa)))
    (declare (type u32 va))
    (if (= va 0) 0 (mem-read 32 va :le))))

(defun isa.pica:pica-write32 (pa v)
  "the PICA's write of physical PA: dropped where the process sees none"
  (declare (type u32 pa v))
  (let ((va (ctr-paddr->vaddr pa)))
    (declare (type u32 va))
    (unless (= va 0) (mem-write 32 va v :le)))
  nil)

(defun isa.pica:pica-triangles (g b)
  "the batch's triangles drawn by the reference PICA200 rasterizer into guest VRAM/FCRAM (present.lisp
   redefines this to use the host presenter when open, falling back here when closed)"
  (declare (type isa.pica:pica-gpu g) (type isa.pica:pica-batch b))
  (setf (isa.pica:pb-triangles b) (wrap 32 (+ (isa.pica:pb-triangles b) (floor (isa.pica:pb-count b) 3))))
  (isa.pica:pica-raster-batch g b)
  nil)

(defun ctr-gsp-va->pa (va)
  "GSP's physical address of the process's VA, 0 outside the GPU's windows: the linear heap, VRAM, the New 3DS's
   linear heap [SCARLETNX] (services/gsp.c, gx_physical)"
  (declare (type u32 va))
  (cond ((and (>= va #x14000000) (< va #x1C000000)) (+ va #x0C000000))
        ((and (>= va #x1F000000) (< va #x1F600000)) (+ (- va #x1F000000) #x18000000))
        ((and (>= va #x30000000) (< va #x40000000)) (- va #x10000000))
        (t 0)))

(declaim (notinline ctr-gpu-sync))
(defun ctr-gpu-sync (va bytes)
  "before the CPU reads or writes BYTES at VA for the GPU: the presenter writes back what it holds newer there
   (its hook; nothing here). VA 0 and BYTES 0: all of memory (a vblank shows the screens)"
  (declare (type u32 va bytes) (ignore va bytes))
  nil)

(defun va-read (va n)
  "N (1-4) bytes at VA as a little-endian value"
  (declare (type u32 va) (type (unsigned-byte 3) n))
  (case n
    (4 (mem-read 32 va :le))
    (2 (mem-read 16 va :le))
    (1 (mem-read 8 va :le))
    (otherwise (logior (mem-read 16 va :le) (ash (mem-read 8 (wrap 32 (+ va 2)) :le) 16)))))

(defun va-write (va n v)
  "the N (1-4) low bytes of V at VA, little-endian"
  (declare (type u32 va v) (type (unsigned-byte 3) n))
  (case n
    (4 (mem-write 32 va v :le))
    (2 (mem-write 16 va (ldb (byte 16 0) v) :le))
    (1 (mem-write 8 va (ldb (byte 8 0) v) :le))
    (otherwise (mem-write 16 va (ldb (byte 16 0) v) :le) (mem-write 8 (wrap 32 (+ va 2)) (ldb (byte 8 16) v) :le)))
  nil)

;;; ---- the engines --------------------------------------------------------------------------------

(defun gpu-fill (start end value control)
  "MemoryFill of [START, END) (virtual, rounded down to 8 bytes) with VALUE: 16-bit, 24-bit (CONTROL bit 8) or
   32-bit (bit 9) units; nothing without the trigger bit 0 [SCARLETNX] (gx_fill_region)"
  (declare (type u32 start end value control))
  (let ((a (logand start (lognot 7))) (b (logand end (lognot 7)))
        (n (cond ((logbitp 9 control) 4) ((logbitp 8 control) 3) (t 2))))
    (declare (type u32 a b n))
    (when (and (logbitp 0 control) (> b a))
      (ctr-gpu-sync a (- b a))
      (setq *gx-fills* (wrap 32 (+ *gx-fills* 1)))
      (loop
        (when (> (+ a n) b) (return))
        (va-write a n value)
        (setq a (+ a n)))))
  nil)

(defun gpu-display-transfer (in out insize outsize flags)
  "DisplayTransfer from IN to OUT (virtual): tiled to linear (or the other way with LINEAR, bit 1; tiled to tiled
   with NO_SWIZZLE, bit 5), the format converted (bits 8-10 to 12-14), FLIP (bit 0), a 2x1 or 2x2 box filter
   (bits 24-25) [SCARLETNX] (transfer.c, display_setup and display_offsets) -> 1, or 0 when not described"
  (declare (type u32 in out insize outsize flags))
  (let* ((in-w (ldb (byte 16 0) insize)) (in-h (ldb (byte 16 16) insize))
         (ow (ldb (byte 16 0) outsize)) (oh (ldb (byte 16 16) outsize))
         (in-fmt (ldb (byte 3 8) flags)) (out-fmt (ldb (byte 3 12) flags))
         (in-bpp (isa.pica:pica-pixel-bytes in-fmt)) (out-bpp (isa.pica:pica-pixel-bytes out-fmt))
         (scaling (ldb (byte 2 24) flags)) (flip (ldb (byte 1 0) flags)) (linear (ldb (byte 1 1) flags))
         (no-swizzle (ldb (byte 1 5) flags))
         (hs (if (/= scaling 0) 1 0)) (vs (if (= scaling 2) 1 0))
         (skew (if (and (= flip 1) (logbitp 2 flags) (>= in-w ow) (> oh 0)) (* (- in-w ow) (- oh 1) out-bpp) 0))
         (out-w (ash ow (- hs))) (out-h (ash oh (- vs))))
    (declare (type u32 in-w in-h ow oh in-bpp out-bpp scaling out-w out-h skew))
    (when (or (= in-w 0) (= in-h 0) (= out-w 0) (= out-h 0)) (return-from gpu-display-transfer 1))
    (when (or (> scaling 2) (and (= linear 1) (/= scaling 0)) (= in-bpp 0) (= out-bpp 0))
      (setq *gx-refused* (wrap 32 (+ *gx-refused* 1)))
      (return-from gpu-display-transfer 0))
    (ctr-gpu-sync in (* in-w in-h in-bpp))
    (ctr-gpu-sync out (* ow oh out-bpp))
    (setq *gx-transfers* (wrap 32 (+ *gx-transfers* 1)))
    (dotimes (y out-h)
      (dotimes (x out-w)
        (let ((ix (ash x hs)) (iy (ash y vs)))
          (declare (type u32 ix iy))
          ;; Guard out-of-bounds input reads when outsize exceeds insize (UNVERIFIED live HW clamp/skip).
          (when (and (< ix in-w) (< iy in-h))
            (let* ((oy (if (= flip 1) (- out-h y 1) y))
                   (tiled-in (isa.pica:pica-tile8-offset ix iy in-w in-bpp))
                   (linear-in (* (+ ix (* iy in-w)) in-bpp))
                   (tiled-out (isa.pica:pica-tile8-offset x oy out-w out-bpp))
                   (linear-out (* (+ x (* oy out-w)) out-bpp))
                   (src (if (= linear 1) linear-in tiled-in))
                   (dst (+ skew (if (= linear 1)
                                    (if (= no-swizzle 1) linear-out tiled-out)
                                    (if (= no-swizzle 1) tiled-out linear-out))))
                   (c (isa.pica:pica-pixel-decode in-fmt (va-read (wrap 32 (+ in src)) in-bpp))))
              (declare (type u32 oy tiled-in linear-in tiled-out linear-out src dst c))
              (when (/= scaling 0)
                ;; the box filter: the next 1 or 3 source pixels, channel by channel
                (let ((r (ldb (byte 8 0) c)) (g (ldb (byte 8 8) c)) (b (ldb (byte 8 16) c)) (a (ldb (byte 8 24) c))
                      (k (if (= scaling 2) 4 2)))
                  (declare (type u32 r g b a k))
                  (loop for i from 1 below k
                        do (let ((d (isa.pica:pica-pixel-decode in-fmt (va-read (wrap 32 (+ in src (* i in-bpp))) in-bpp))))
                             (declare (type u32 d))
                             (setq r (+ r (ldb (byte 8 0) d)) g (+ g (ldb (byte 8 8) d))
                                   b (+ b (ldb (byte 8 16) d)) a (+ a (ldb (byte 8 24) d)))))
                  (setq c (isa.pica:pica-rgba (floor r k) (floor g k) (floor b k) (floor a k)))))
              (va-write (wrap 32 (+ out dst)) out-bpp (isa.pica:pica-pixel-encode out-fmt c))))))))
  1)

(defun gpu-texture-copy (in out size in-line out-line)
  "TextureCopy of SIZE bytes (a multiple of 16) from IN to OUT (virtual): lines of a width, then a gap, each side
   in 16-byte units (a gap of 0: contiguous) [SCARLETNX] (transfer.c, copy_setup and copy_walk)"
  (declare (type u32 in out size in-line out-line))
  (let* ((remaining (logand size (lognot 15)))
         (in-gap (* 16 (ldb (byte 16 16) in-line))) (out-gap (* 16 (ldb (byte 16 16) out-line)))
         (in-width (if (/= in-gap 0) (* 16 (ldb (byte 16 0) in-line)) remaining))
         (out-width (if (/= out-gap 0) (* 16 (ldb (byte 16 0) out-line)) remaining))
         (src in) (dst out) (left-in in-width) (left-out out-width))
    (declare (type u32 remaining in-gap out-gap in-width out-width src dst left-in left-out))
    (when (or (= remaining 0) (= in-width 0) (= out-width 0)) (return-from gpu-texture-copy nil))
    (ctr-gpu-sync in remaining)
    (ctr-gpu-sync out remaining)
    (setq *gx-copies* (wrap 32 (+ *gx-copies* 1)))
    (loop
      (when (= remaining 0) (return))
      (let ((n (min left-in left-out remaining)))
        (declare (type u32 n))
        (dotimes (i (floor n 4))
          (mem-write 32 (wrap 32 (+ dst (* 4 i))) (mem-read 32 (wrap 32 (+ src (* 4 i))) :le) :le))
        (setq src (wrap 32 (+ src n)) dst (wrap 32 (+ dst n))
              left-in (- left-in n) left-out (- left-out n) remaining (- remaining n))
        (when (= left-in 0) (setq left-in in-width src (wrap 32 (+ src in-gap))))
        (when (= left-out 0) (setq left-out out-width dst (wrap 32 (+ dst out-gap)))))))
  nil)

(defun gpu-run-list (pa size)
  "the command list of SIZE bytes at physical PA -> its interrupts (P3D for each request that matched; P3D for a
   list outside GPU memory)"
  (declare (type u32 pa size))
  (let ((g (gpu)))
    (setq *gx-lists* (wrap 32 (+ *gx-lists* 1)))
    (setf (isa.pica:pg-irq g) 0)
    (if (= pa 0)
        #x20
        (progn
          (isa.pica:pica-cmd-run g (logand pa (lognot 7)) (logand size (lognot 7)))
          (isa.pica:pg-irq g)))))

;;; ---- the GX commands ----------------------------------------------------------------------------

(defun ctr-gx-run (cmd)
  "the GX command at guest address CMD -> the mask of the GSP interrupts it raises"
  (declare (type u32 cmd))
  (setq *gx-runs* (wrap 32 (+ *gx-runs* 1)))
  (let ((a1 (rd32 (+ cmd 4))) (a2 (rd32 (+ cmd 8))) (a3 (rd32 (+ cmd 12))) (a4 (rd32 (+ cmd 16)))
        (a5 (rd32 (+ cmd 20))) (a6 (rd32 (+ cmd 24))) (a7 (rd32 (+ cmd 28))))
    (declare (type u32 a1 a2 a3 a4 a5 a6 a7))
    (case (logand (rd32 cmd) #xFF)
      (1 (let ((pa (ctr-gsp-va->pa a1)) (g (gpu)))
           (declare (type u32 pa))
           (setf (aref (isa.pica:pg-regs g) #x23A) (ldb (byte 28 0) (ash pa -3))
                 (aref (isa.pica:pg-regs g) #x238) (ldb (byte 20 0) (ash a2 -3)))
           (gpu-run-list pa a2)))
      (2 ;; start1 value1 end1 start2 value2 end2 control: both triggered regions raise PSC0 once, at the second
       (let ((both (and (/= a1 0) (logbitp 0 a7) (/= a4 0) (logbitp 16 a7))) (irq 0))
         (declare (type u32 irq))
         (when (/= a1 0)
           (gpu-fill a1 a3 a2 (ldb (byte 16 0) a7))
           (when (and (not both) (logbitp 0 a7)) (setq irq 1)))
         (when (/= a4 0)
           (gpu-fill a4 a6 a5 (ldb (byte 16 16) a7))
           (when (logbitp 16 a7) (setq irq (if both 1 2))))
         irq))
      (3 ;; in out insize outsize flags
       (if (logbitp 3 a5)
           (let* ((in-w (ldb (byte 16 0) a3))
                  (in-h (ldb (byte 16 16) a3))
                  (in-bpp (isa.pica:pica-pixel-bytes (ldb (byte 3 8) a5)))
                  (bytes (* in-w in-h (if (> in-bpp 0) in-bpp 4))))
             (declare (type u32 in-w in-h in-bpp bytes))
             (gpu-texture-copy (logand a1 (lognot 7)) (logand a2 (lognot 7)) bytes 0 0))
           (gpu-display-transfer (logand a1 (lognot 7)) (logand a2 (lognot 7)) a3 a4 a5))
       #x10)
      (4 ;; in out size in-line out-line flags
       (gpu-texture-copy (logand a1 (lognot 7)) (logand a2 (lognot 7)) a3 a4 a5)
       #x10)
      (5 0) ;; CacheFlush: host memory is coherent
      (otherwise 0))))

;;; ---- the registers ------------------------------------------------------------------------------

(defun ctr-gpu-io-read (addr)
  "the GPU register at physical ADDR"
  (declare (type u32 addr))
  (cond ((and (>= addr +gpu-pica-io+) (< addr (+ +gpu-pica-io+ (* 4 #x300))))
         (aref (isa.pica:pg-regs (gpu)) (ash (- addr +gpu-pica-io+) -2)))
        ((and (>= addr +gpu-io+) (< addr +gpu-pica-io+))
         (aref *gpu-ext* (ash (- addr +gpu-io+) -2)))
        (t 0)))

(defun gpu-ext-act (i)
  "what a write of external register I does: the fill engines' controls (#x1EF00010 + 16 n + 12) and the
   transfer engine's trigger (#x1EF00C18) run them [3DBREW] *(unverified)*"
  (declare (type u32 i))
  (cond
    ((or (= i 7) (= i 11))
     (let* ((b (- i 3)) (control (aref *gpu-ext* i))
            (start-pa (wrap 32 (* 8 (aref *gpu-ext* b))))
            (end-pa (wrap 32 (* 8 (aref *gpu-ext* (+ b 1)))))
            (start-va (ctr-paddr->vaddr start-pa))
            (end-va (if (and (/= start-va 0) (> end-pa start-pa))
                        (wrap 32 (+ start-va (- end-pa start-pa)))
                        (ctr-paddr->vaddr end-pa))))
       (declare (type u32 b control start-pa end-pa start-va end-va))
       (when (and (/= start-va 0) (/= end-va 0))
         (gpu-fill start-va end-va (aref *gpu-ext* (+ b 2)) control))
       (when (logbitp 0 control)
         (setf (aref *gpu-ext* i) (logior (logand control (lognot 1)) 2)) ; finished
         (setq *gpu-io-irq* (logior *gpu-io-irq* (if (= i 7) 1 2))))))
    ((= i #x306)
     (when (logbitp 0 (aref *gpu-ext* i))
       (let ((in (ctr-paddr->vaddr (wrap 32 (* 8 (aref *gpu-ext* #x300)))))
             (out (ctr-paddr->vaddr (wrap 32 (* 8 (aref *gpu-ext* #x301)))))
             (flags (aref *gpu-ext* #x304)))
         (declare (type u32 in out flags))
         (when (and (/= in 0) (/= out 0))
           (if (logbitp 3 flags)
               (gpu-texture-copy in out (aref *gpu-ext* #x308) (aref *gpu-ext* #x309) (aref *gpu-ext* #x30A))
               (gpu-display-transfer in out (aref *gpu-ext* #x303) (aref *gpu-ext* #x302) flags)))
         (setf (aref *gpu-ext* i) 0)
         (setq *gpu-io-irq* (logior *gpu-io-irq* #x10))))))
  nil)

(defun ctr-gpu-io-write (addr value)
  "VALUE to the GPU register at physical ADDR"
  (declare (type u32 addr value))
  (cond ((and (>= addr +gpu-pica-io+) (< addr (+ +gpu-pica-io+ (* 4 #x300))))
         (let* ((g (gpu)) (id (ash (- addr +gpu-pica-io+) -2)))
           (declare (type u32 id))
           (setf (isa.pica:pg-irq g) 0)
           (isa.pica:pica-reg-write g id value 15)
           (when (/= (isa.pica:pg-irq g) 0)
             (setq *gpu-io-irq* (logior *gpu-io-irq* (isa.pica:pg-irq g))))
           ;; a trigger outside a list runs its channel's list only when bit 0 is set and self-clears (UNVERIFIED live busy)
           (when (and (or (= id #x23C) (= id #x23D)) (logbitp 0 value))
             (let* ((ch (- id #x23C))
                    (pa (wrap 32 (* 8 (ldb (byte 28 0) (aref (isa.pica:pg-regs g) (+ #x23A ch))))))
                    (sz (wrap 32 (* 8 (ldb (byte 20 0) (aref (isa.pica:pg-regs g) (+ #x238 ch)))))))
               (declare (type u32 ch pa sz))
               (when (> sz 0)
                 (setq *gpu-io-irq* (logior *gpu-io-irq* (gpu-run-list pa sz))))
               (setf (aref (isa.pica:pg-regs g) id) 0)))))
        ((and (>= addr +gpu-io+) (< addr +gpu-pica-io+))
         (let ((i (ash (- addr +gpu-io+) -2)))
           (setf (aref *gpu-ext* i) value)
           (gpu-ext-act i))))
  nil)

(defun ctr-gpu-reset ()
  "reset external GPU registers, pending IRQ mask, and mark PICA for re-initialization"
  (dotimes (i 1024) (setf (aref *gpu-ext* i) 0))
  (setq *gpu-io-irq* 0 *gpu-ready* 0)
  nil)

(defun ctr-gpu-take-irq ()
  "the GSP interrupts register writes raised since the last call"
  (let ((m *gpu-io-irq*))
    (setq *gpu-io-irq* 0)
    m))

(declaim (notinline ctr-gpu-say-host))
(defun ctr-gpu-say-host ()
  "the host's side of the GPU at the run's end (gpuvk.lisp: the presenter's draws); here nothing"
  nil)

(defun gpu-say-summary ()
  (ctr-gpu-say-host)
  (let ((g (gpu)))
    (say 0 "run: gpu GX commands " (udec *gx-runs*) ", lists " (udec *gx-lists*) ", draws "
         (udec (isa.pica:pg-draws g)) ", triangles " (udec (isa.pica:pb-triangles (isa.pica:pg-batch g)))
         ", fills " (udec *gx-fills*) ", transfers " (udec *gx-transfers*) ", copies " (udec *gx-copies*)
         ", refused " (udec *gx-refused*))))
