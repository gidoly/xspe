;;;; gpu.lisp - the 3DS's GPU in the machine: its registers, the GX commands GSP runs, guest memory for the PICA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PICA200 (src/isa/pica) as the machine sees it, through the
;;;; functions agreed between the ctr and pica branches (this file and
;;;; gpulcd.lisp replaced the ctr branch's stand-ins, gpustub.lisp):
;;;;
;;;;   (ctr-gpu-io-read32 addr), (ctr-gpu-io-write32 addr value): a GPU register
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

(defun ctr-gsp-va->pa (va)
  "GSP's physical address of the process's VA, 0 outside the GPU's windows: the linear heap, VRAM, the New 3DS's
   linear heap [SCARLETNX] (services/gsp.c, gx_physical)"
  (declare (type u32 va))
  (cond ((and (>= va #x14000000) (< va #x1C000000)) (+ va #x0C000000))
        ((and (>= va #x1F000000) (< va #x1F600000)) (+ (- va #x1F000000) #x18000000))
        ((and (>= va #x30000000) (< va #x40000000)) (- va #x10000000))
        (t 0)))

(defconstant +ctr-gx-cmd-slots+ 128)
(declaim (type (simple-array u32 (1024)) *ctr-gx-cmd-buf*)
         (type (simple-array u32 (4)) *ctr-gx-done-irq*)
         (type u32 *ctr-gx-cmd-seq*)
         (type u8 *ctr-gx-apart* *ctr-pica-refuse-mask* *ctr-vkgfx-cap-mask*))
(defparameter *ctr-gx-cmd-buf* (make-array 1024 :element-type 'u32 :initial-element 0))
(defparameter *ctr-gx-cmd-seq* 0)
;; Per-GSP-thread pending GX completion IRQ mask (persisted in save states so live pending IRQs survive save/load)
(defparameter *ctr-gx-done-irq* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *ctr-gx-apart* 0
  "1: CTR-GX may run on its own worker thread; 0: inline on main thread (default until measured to win; #5288)")
(defparameter *ctr-pica-refuse-mask* 0)
(defparameter *ctr-vkgfx-cap-mask* 0)
(define-run-variables *ctr-gx-cmd-buf* *ctr-gx-cmd-seq* *ctr-gx-apart* *ctr-pica-refuse-mask* *ctr-vkgfx-cap-mask*)

(declaim (notinline ctr-gpu-flush-cap))
(defun ctr-gpu-flush-cap (mask)
  "flush deferred presenter capability refusal messages on the main thread (defined again in present.lisp)"
  (declare (type u8 mask) (ignore mask))
  nil)

(defunit ctr-gx
  :body ctr-gx-item :items 64 :batch 8 :arity 1
  :apart (= *ctr-gx-apart* 1)
  :role :compute :work-ns 150000 :switches 1
  :reads (fcram vram) :writes (fb) :pass-op :gfx-raster
  :syncs ((gx-sync :wait-ns 15000 :late-weight 3))
  :leaves ((ctr-gx-log-flush :once () (ctr-gx-log-flush-now))))
(sched:define-unit-stream ctr-gx)

(defun ctr-gx-sync-mem ()
  (ctr-gx-sync)
  nil)

(defun ctr-gx-log-flush-now ()
  "flush deferred PICA/presenter refusal logs on the main thread"
  (let ((pm *ctr-pica-refuse-mask*) (cm *ctr-vkgfx-cap-mask*))
    (declare (type u8 pm cm))
    (setq *ctr-pica-refuse-mask* 0 *ctr-vkgfx-cap-mask* 0)
    (when (/= pm 0)
      (dotimes (why 8)
        (when (logbitp why pm)
          (isa.pica:pica-say-refuse (wrap 8 why)))))
    (when (/= cm 0)
      (ctr-gpu-flush-cap cm)))
  nil)

(defun ctr-gx-vkgfx-defer-cap (kind)
  "record a presenter capability refusal KIND on the worker thread for main-thread flush"
  (declare (type u8 kind))
  (setq *ctr-vkgfx-cap-mask* (wrap 8 (logior *ctr-vkgfx-cap-mask* (ash 1 (logand kind 1)))))
  (ctr-gx-log-flush)
  nil)

(defun isa.pica:pica-refuse-say (why)
  (declare (type u8 why))
  (if (ctr-gx-side-p)
      (progn
        (setq *ctr-pica-refuse-mask* (wrap 8 (logior *ctr-pica-refuse-mask* (ash 1 (min why 7)))))
        (ctr-gx-log-flush))
      (isa.pica:pica-say-refuse why))
  nil)

(declaim (notinline ctr-gpu-sync))
(defun ctr-gpu-sync (va bytes)
  "before the CPU reads or writes BYTES at VA for the GPU: drain queued GX commands and write back what the
   presenter holds newer there (its hook; nothing here). VA 0 and BYTES 0: all of memory (a vblank shows the screens)"
  (declare (type u32 va bytes) (ignore va bytes))
  (ctr-gx-sync)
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
        (let* ((ix (ash x hs)) (iy (ash y vs)) (oy (if (= flip 1) (- out-h y 1) y))
               (tiled-in (isa.pica:pica-tile8-offset ix iy in-w in-bpp))
               (linear-in (* (+ ix (* iy in-w)) in-bpp))
               (tiled-out (isa.pica:pica-tile8-offset x oy out-w out-bpp))
               (linear-out (* (+ x (* oy out-w)) out-bpp))
               (src (if (= linear 1) linear-in tiled-in))
               (dst (+ skew (if (= linear 1)
                                (if (= no-swizzle 1) linear-out tiled-out)
                                (if (= no-swizzle 1) tiled-out linear-out))))
               (c (isa.pica:pica-pixel-decode in-fmt (va-read (wrap 32 (+ in src)) in-bpp))))
          (declare (type u32 src dst c))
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
          (va-write (wrap 32 (+ out dst)) out-bpp (isa.pica:pica-pixel-encode out-fmt c))))))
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

(defun ctr-gx-exec-slot (slot)
  "execute the snapshotted 8-word GX command in slot SLOT -> the mask of the GSP interrupts it raises"
  (declare (type u32 slot))
  (let* ((base (* slot 8))
         (op (logand (aref *ctr-gx-cmd-buf* base) #xFF))
         (a1 (aref *ctr-gx-cmd-buf* (+ base 1))) (a2 (aref *ctr-gx-cmd-buf* (+ base 2)))
         (a3 (aref *ctr-gx-cmd-buf* (+ base 3))) (a4 (aref *ctr-gx-cmd-buf* (+ base 4)))
         (a5 (aref *ctr-gx-cmd-buf* (+ base 5))) (a6 (aref *ctr-gx-cmd-buf* (+ base 6)))
         (a7 (aref *ctr-gx-cmd-buf* (+ base 7))))
    (declare (type u32 base op a1 a2 a3 a4 a5 a6 a7))
    (setq *gx-runs* (wrap 32 (+ *gx-runs* 1)))
    (case op
      (1 (gpu-run-list (ctr-gsp-va->pa a1) a2))
      (2 ;; start1 value1 end1 start2 value2 end2 control: both regions raise PSC0 once, at the second
       (let ((both (and (/= a1 0) (/= a4 0))) (irq 0))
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
           (gpu-texture-copy (logand a1 (lognot 7)) (logand a2 (lognot 7)) 0 0 0)
           (gpu-display-transfer (logand a1 (lognot 7)) (logand a2 (lognot 7)) a3 a4 a5))
       #x10)
      (4 ;; in out size in-line out-line flags
       (gpu-texture-copy (logand a1 (lognot 7)) (logand a2 (lognot 7)) a3 a4 a5)
       #x10)
      (otherwise 0))))

(defun ctr-gx-item (arg)
  "stream worker body for CTR-GX: execute snapshotted GX command and accumulate its GSP IRQ mask for its thread"
  (declare (type u64 arg))
  (let* ((slot (logand (wrap 32 arg) (- +ctr-gx-cmd-slots+ 1)))
         (thread (logand (wrap 32 (ash arg -32)) 3))
         (irq (ctr-gx-exec-slot slot)))
    (declare (type u32 slot thread irq))
    (setf (aref *ctr-gx-done-irq* thread) (logior (aref *ctr-gx-done-irq* thread) irq)))
  nil)

(defun ctr-gx-take-irq (thread)
  "drain CTR-GX and take the accumulated GSP interrupt mask raised by completed GX commands for GSP THREAD"
  (declare (type u32 thread))
  (ctr-gx-sync)
  (let* ((tidx (logand thread 3))
         (m (aref *ctr-gx-done-irq* tidx)))
    (declare (type u32 tidx m))
    (setf (aref *ctr-gx-done-irq* tidx) 0)
    m))

(defun ctr-gx-run-for (thread cmd)
  "enqueue the 8-word GX command at guest address CMD for GSP THREAD onto CTR-GX; completion IRQs are taken via CTR-GX-TAKE-IRQ"
  (declare (type u32 thread cmd))
  (let* ((slot (logand *ctr-gx-cmd-seq* (- +ctr-gx-cmd-slots+ 1)))
         (base (* slot 8))
         (tidx (logand thread 3)))
    (declare (type u32 slot base tidx))
    (setq *ctr-gx-cmd-seq* (wrap 32 (+ *ctr-gx-cmd-seq* 1)))
    (setf (aref *ctr-gx-cmd-buf* base) (rd32 cmd)
          (aref *ctr-gx-cmd-buf* (+ base 1)) (rd32 (+ cmd 4))
          (aref *ctr-gx-cmd-buf* (+ base 2)) (rd32 (+ cmd 8))
          (aref *ctr-gx-cmd-buf* (+ base 3)) (rd32 (+ cmd 12))
          (aref *ctr-gx-cmd-buf* (+ base 4)) (rd32 (+ cmd 16))
          (aref *ctr-gx-cmd-buf* (+ base 5)) (rd32 (+ cmd 20))
          (aref *ctr-gx-cmd-buf* (+ base 6)) (rd32 (+ cmd 24))
          (aref *ctr-gx-cmd-buf* (+ base 7)) (rd32 (+ cmd 28)))
    (ctr-gx-push (logior (the u64 slot) (ash (the u64 tidx) 32)))
    0))

(defun ctr-gx-run (cmd)
  "enqueue the 8-word GX command at guest address CMD for GSP thread 0"
  (declare (type u32 cmd))
  (ctr-gx-run-for 0 cmd))

;;; ---- the registers ------------------------------------------------------------------------------

;; The external registers, 1024 words from #x1EF00000: each keeps what is written. Two fill engines and the transfer
;; engine run by their last word, with the addresses in units of 8 bytes [3DBREW] *(unverified)*.
(defdevice gpu-ext :size #x1000 :rest (aref *gpu-ext* (ash off -2))
  :rest-write ((setf (aref *gpu-ext* (ash off -2)) v)))
(defdevreg gpu-ext fill-start   (#x010 :count 2 :stride 16) :place (aref *gpu-ext* (+ 4 (* i 4))))
(defdevreg gpu-ext fill-end     (#x014 :count 2 :stride 16) :place (aref *gpu-ext* (+ 5 (* i 4))))
(defdevreg gpu-ext fill-value   (#x018 :count 2 :stride 16) :place (aref *gpu-ext* (+ 6 (* i 4))))
(defdevreg gpu-ext fill-control (#x01C :count 2 :stride 16) :place (aref *gpu-ext* (+ 7 (* i 4)))
  :write ((gpu-ext-fill i)))
(defdevreg gpu-ext transfer-in       #xC00 :place (aref *gpu-ext* #x300))
(defdevreg gpu-ext transfer-out      #xC04 :place (aref *gpu-ext* #x301))
(defdevreg gpu-ext transfer-out-size #xC08 :place (aref *gpu-ext* #x302))
(defdevreg gpu-ext transfer-in-size  #xC0C :place (aref *gpu-ext* #x303))
(defdevreg gpu-ext transfer-flags    #xC10 :place (aref *gpu-ext* #x304))
(defdevreg gpu-ext transfer-trigger  #xC18 :place (aref *gpu-ext* #x306) :write ((gpu-ext-transfer)))
(defdevreg gpu-ext copy-size         #xC20 :place (aref *gpu-ext* #x308))
(defdevreg gpu-ext copy-in-line      #xC24 :place (aref *gpu-ext* #x309))
(defdevreg gpu-ext copy-out-line     #xC28 :place (aref *gpu-ext* #x30A))
(define-device-access gpu-ext :read gpu-ext-read :write gpu-ext-write)

(defun gpu-ext-fill (i)
  "fill engine I from its registers, when bit 0 of its control starts it"
  (declare (type u32 i))
  (let* ((control (devreg gpu-ext fill-control i))
         (start-pa (wrap 32 (* 8 (devreg gpu-ext fill-start i))))
         (end-pa (wrap 32 (* 8 (devreg gpu-ext fill-end i))))
         (start-va (ctr-paddr->vaddr start-pa))
         (end-va (if (and (/= start-va 0) (> end-pa start-pa))
                     (wrap 32 (+ start-va (- end-pa start-pa)))
                     (ctr-paddr->vaddr end-pa))))
    (declare (type u32 control start-pa end-pa start-va end-va))
    (gpu-fill start-va end-va (devreg gpu-ext fill-value i) control)
    (when (logbitp 0 control)
      (setf (devreg gpu-ext fill-control i) (logior (logand control (lognot 1)) 2)) ; finished
      (setq *gpu-io-irq* (logior *gpu-io-irq* (ash 1 i)))))                         ; PSC0, PSC1
  nil)

(defun gpu-ext-transfer ()
  "the transfer engine from its registers, when its trigger's bit 0 starts it: a texture copy with bit 3 of the flags"
  (when (logbitp 0 (devreg gpu-ext transfer-trigger))
    ;; addresses are in units of 8 bytes and wrap within 32-bit physical space, as in gpu-ext-fill [3DBREW]
    (let ((in (ctr-paddr->vaddr (wrap 32 (* 8 (devreg gpu-ext transfer-in)))))
          (out (ctr-paddr->vaddr (wrap 32 (* 8 (devreg gpu-ext transfer-out)))))
          (flags (devreg gpu-ext transfer-flags)))
      (declare (type u32 in out flags))
      (if (logbitp 3 flags)
          (gpu-texture-copy in out (devreg gpu-ext copy-size) (devreg gpu-ext copy-in-line)
                            (devreg gpu-ext copy-out-line))
          (gpu-display-transfer in out (devreg gpu-ext transfer-in-size) (devreg gpu-ext transfer-out-size) flags))
      (setf (devreg gpu-ext transfer-trigger) 0)
      (setq *gpu-io-irq* (logior *gpu-io-irq* #x10))))                              ; PPF
  nil)

;; The PICA's own 768 registers, from #x1EF01000: a write acts as a command list's would. Outside a list a write of
;; CMDBUF_TRIGGER, whatever the value, runs its channel's list too, by CMDBUF_ADDR and CMDBUF_SIZE in units of 8 bytes.
(defmacro pica-word (id) "register ID of the PICA" `(aref (isa.pica:pg-regs (gpu)) ,id))
(defdevice gpu-pica :size #x1000 :rest (pica-word (ash off -2)) :rest-write ((pica-word-write (ash off -2) v)))
(defdevreg gpu-pica cmdbuf-trigger (#x8F0 :count 2) :keep 0 :read (pica-word (+ #x23C i))
  :write ((pica-word-write (+ #x23C i) v) (pica-channel-run i)))
(define-device-access gpu-pica)

(defun pica-word-write (id value)
  "VALUE to register ID of the PICA; an interrupt that this raises waits for CTR-GPU-TAKE-IRQ"
  (declare (type u32 id value))
  (let ((g (gpu)))
    (setf (isa.pica:pg-irq g) 0)
    (isa.pica:pica-reg-write g id value 15)
    (setq *gpu-io-irq* (logior *gpu-io-irq* (isa.pica:pg-irq g))))
  nil)

(defun pica-channel-run (channel)
  "the command list of CHANNEL, 0 or 1, from CMDBUF_ADDR and CMDBUF_SIZE"
  (declare (type u32 channel))
  (setq *gpu-io-irq* (logior *gpu-io-irq* (gpu-run-list (* 8 (ldb (byte 28 0) (pica-word (+ #x23A channel))))
                                                        (* 8 (ldb (byte 20 0) (pica-word (+ #x238 channel)))))))
  nil)

(defun gpu-ext-io-read (off) (declare (type u32 off)) (ctr-gx-sync) (gpu-ext-read off))
(defun gpu-ext-io-write (off v) (declare (type u32 off v)) (ctr-gx-sync) (gpu-ext-write off v))
(defun gpu-pica-io-read (off) (declare (type u32 off)) (ctr-gx-sync) (gpu-pica-read off))
(defun gpu-pica-io-write (off v) (declare (type u32 off v)) (ctr-gx-sync) (gpu-pica-write off v))

;; the GPU's registers by physical address
(defbusmap ctr-gpu-io (:bits 32 :sizes (32) :order :le :aligned :own :open 0)
  (external #x1EF00000 #x1000 :read (gpu-ext-io-read off) :write (gpu-ext-io-write off v))
  (internal #x1EF01000 #xC00  :read (gpu-pica-io-read off) :write (gpu-pica-io-write off v)))

(defun ctr-gx-reset-state ()
  "reset CTR-GX stream ring and non-persisted run accumulators after sync or state load
   (preserves *CTR-GX-DONE-IRQ* which is saved in state for live pending GSP IRQs)"
  (ctr-gx-stream-reset)
  (setq *ctr-gx-cmd-seq* 0 *ctr-pica-refuse-mask* 0 *ctr-vkgfx-cap-mask* 0)
  nil)

(defun ctr-gpu-reset ()
  "reset external GPU registers, pending IRQ mask, and mark PICA for re-initialization"
  (ctr-gx-sync)
  (ctr-gx-reset-state)
  (dotimes (i 4) (setf (aref *ctr-gx-done-irq* i) 0))
  (dotimes (i 1024) (setf (aref *gpu-ext* i) 0))
  (setq *gpu-io-irq* 0 *gpu-ready* 0)
  nil)

(defun ctr-gpu-take-irq ()
  "the GSP interrupts register writes raised since the last call"
  (ctr-gx-sync)
  (let ((m *gpu-io-irq*))
    (setq *gpu-io-irq* 0)
    m))

(declaim (notinline ctr-gpu-say-host))
(defun ctr-gpu-say-host ()
  "the host's side of the GPU at the run's end (gpuvk.lisp: the presenter's draws); here nothing"
  nil)

(defun gpu-say-summary ()
  (ctr-gx-sync)
  (ctr-gpu-say-host)
  (let ((g (gpu)))
    (say 0 "run: gpu GX commands " (udec *gx-runs*) ", lists " (udec *gx-lists*) ", draws "
         (udec (isa.pica:pg-draws g)) ", triangles " (udec (isa.pica:pb-triangles (isa.pica:pg-batch g)))
         ", fills " (udec *gx-fills*) ", transfers " (udec *gx-transfers*) ", copies " (udec *gx-copies*)
         ", refused " (udec *gx-refused*))))

(sched:define-unit-runs)
