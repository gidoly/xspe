;;;; gpudraw.lisp - the Switch's GPU drawn through the presenter: the 3D engine's events bound to src/present.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (docs/plan.md, "Presenters"): the bridge of one API to the presenter. Wanted: one for every presenter.
;;;; Copyright 2026 the ScarletNX contributors (render-target corner read in place, kept texture parts,
;;;;   and vertex-texture continuations, [SCARLETNX]).
;;;;
;;;; The 3D engine (src/dev/gpu/nvgpu/draw.lisp) derives the abstract graphics
;;;; state (src/core/gfx.lisp) at each draw and clear, and calls
;;;; (MX-EVENT CH KIND). On the Switch the presenter is its consumer, so
;;;; this file defines MX-EVENT again over the presenter's entry points, as
;;;; the PS3's src/sys/ps3/present.lisp does for the RSX. There is no pair
;;;; file between the Maxwell GPU and Vulkan: the state that reaches the
;;;; presenter is the abstract one, and the presenter's own code does the
;;;; rest, as for every GPU.
;;;;
;;;;   clear    PRESENT-CLEAR of the state: the rendering to its targets (one
;;;;            image for each address, size and format; the formats are
;;;;            src/dev/gpu/nvgpu/fmtgfx.lisp's DEFTEXFMTs, their Vulkan formats
;;;;            the build's plans), then vkCmdClearAttachments, or a draw of
;;;;            the rectangle for a clear of some colour channels only
;;;;   draw     the two programs translated (step 9f: MX-VK-PROGRAM, the presenter's program side, in
;;;;            gpuvk-prog.lisp for SPIR-V; slot 0,
;;;;            VertexA, as the vertex stage's prefix, its header joined
;;;;            with B's by MX-SPH-DUAL), cached by the program cache
;;;;            (src/present/progs.lisp), the data block of the constant
;;;;            banks bound, and the draw made by PRESENT-DRAW
;;;;            (src/present/pdraw.lisp). A draw whose program is not
;;;;            translated is refused: counted in *MX-VK-UNSHADED* by reason
;;;;            (*MX-VK-WHY*) and in the presenter's skipped draws (reason
;;;;            0), said once. A program whose control flow the translator
;;;;            refuses is refused (spvxlf.lisp), as is a draw with no pixel
;;;;            program. Integer vertex attributes, integer colour targets and
;;;;            integer textures adapt the translated SPIR-V module's interface
;;;;            types (UINT / SINT with OpBitcast) keyed by the program cache
;;;;   launch   a compute launch is not run (counted by compute.lisp)
;;;;
;;;; The GPU engines' writes to memory (MX-WROTE, puller.lisp) go to the
;;;; presenter's texture cache (src/present/texcache.lisp) by GPU address,
;;;; the address a texture header names: a texture they write over is
;;;; uploaded again at its next use, and to the program cache through the
;;;; same page buckets. The CPU's stores are not sent yet: the program cache
;;;; checks a program's bytes at each use (progs.lisp).
;;;;
;;;; A draw's vertex buffers and constant buffers are named by GPU address
;;;; in the abstract state; the presenter's generic input (src/present/
;;;; input.lisp) stages their bytes through PRESENT-GUEST-PUT, which this
;;;; file defines over the GPU's address space: page by page through the
;;;; GMMU (the pages of a buffer need not be adjacent in guest memory), a
;;;; page not mapped read as zeros (counted by the puller's MX-UNMAPPED).
;;;; The bytes go a word at a time through HOST-VKP-PUT32 (TODO: one copy
;;;; of a page from the wide space, a host of the device layer, when the
;;;; open changes to src/present/hosts.lisp are in).
;;;;
;;;; A block linear texture is laid out in rows on the GPU by the detile
;;;; shader that src/present/detile.lisp writes from MX-BL-OFFSET itself
;;;; (MX-BL-DETILE, below): its four words are the row's bytes, the rows,
;;;; and the block's height and depth (log2 GOBs).
;;;;
;;;; A texture unit is made by a handle (MX-VK-TEXTURE: which handles a
;;;; draw reads is its programs' to say, a later step; a caller gives them).
;;;; A texture goes through the presenter's generic cache: when it is new or
;;;; written over, every face (6 for a cube) and mip level is put into the
;;;; upload space page by page, laid out by MX-BL-DETILE (block linear, with
;;;; GM20B per-level block height/depth shrinking and cube layer-stride
;;;; alignment) or as it is (pitch, one put a row), and copied into its image.
;;;; Not made yet (the unit off, counted in *MX-VK-TEX-REFUSED*, said once):
;;;; a format with no Vulkan or decode plan, a non-square cube, a texture
;;;; whose level 0 exceeds the detile window (even slice by slice), or one
;;;; with no room in the frame's upload space.
;;;;
;;;; The guest memory behind a target is not read or written, as for the RSX
;;;; (src/present/README.md, "Images"): a target the CPU draws or reads
;;;; shows the presenter's image only. NVN's QueuePresentTexture shows one
;;;; (MX-SHOW, below, through vi's VI-SHOW-GPU): the target at the window
;;;; texture's GPU address, of its size, as the frame's end. The binder's
;;;; frames (vi's buffer queue) are not shown yet.

(in-package :dev.gpu.nvgpu)

(declaim (type (unsigned-byte 64) *mx-vk-unshaded* *mx-vk-drawn*)
         (type (simple-array (unsigned-byte 64) (10)) *mx-vk-why*))
(defparameter *mx-vk-unshaded* 0)        ; draws not drawn: a program not translated (the reasons in *MX-VK-WHY*)
(defparameter *mx-vk-drawn* 0)           ; draws drawn
;; the programs refused, by reason: 0 the slot off, 1 the header (MX-SPH-IFACE), 2 the translator (its reason
;; said: flow, a word with no place in the interface, ...), 3 the module, 4 a vertex attribute of an integer type,
;; 5 the data block, 6 an integer colour target, 7 a texture unit not made (MX-VK-UNITS: the handle, the header, the
;; image, or a form the texture's kind or format cannot take), 8 an integer texture (the modules sample floats)
(defparameter *mx-vk-why* (make-array 10 :element-type '(unsigned-byte 64) :initial-element 0))

(declaim (type (unsigned-byte 64) *mx-vk-corner-in-place* *mx-vk-corner-copy*)
         (type (simple-array (unsigned-byte 64) (8)) *mx-vk-corner-why*)
         (type (unsigned-byte 32) *mx-vk-fs-corner* *mx-vk-fixed-data* *mx-vk-data-at*))
(defparameter *mx-vk-corner-in-place* 0)
(defparameter *mx-vk-corner-copy* 0)
(defparameter *mx-vk-corner-why* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-vk-fs-corner* 0)
(defparameter *mx-vk-fixed-data* 0)
(defparameter *mx-vk-data-at* 0)

(defun mx-vk-unshaded (p why)
  "a draw whose programs are not translated, or whose data is not made: refused, counted, said once"
  (declare (type present:present p) (type (unsigned-byte 8) why))
  (setq *mx-vk-unshaded* (+ *mx-vk-unshaded* 1))
  (setf (aref *mx-vk-why* why) (+ (aref *mx-vk-why* why) 1))
  (present:present-skip p 0)
  (when (mx-say-once 46)
    (say 0 "maxwell: a draw is not drawn: a program of it is not translated to SPIR-V (counted by reason)"))
  nil)

(declaim (type (simple-array (unsigned-byte 32) (20)) *mx-sph-a* *mx-sph-b* *mx-sph*)
         (type (simple-array (unsigned-byte 64) (4)) *mx-vk-mask*))
(defvar *mx-sph-a* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-sph-b* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-sph* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-vk-mask* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)) ; this draw's banks
(declaim (type (simple-array (unsigned-byte 32) (4)) *mx-vk-entry*))
(defparameter *mx-vk-entry* (make-array 4 :element-type '(unsigned-byte 32) :initial-element (present::+progs-entries+))) ; their cache entries

(defun mx-vk-vs-base-key (ch)
  "bitmask of enabled vertex attribute numeric kinds (bits 0..31), fixed point-size mode (bits 40..41),
   and non-default viewport coordinate swizzle (bits 44..59, bit 60 active)"
  (declare (type (unsigned-byte 32) ch))
  (let ((gfx *mx-gfx*) (key 0))
    (declare (type (unsigned-byte 64) key))
    (dotimes (i 16)
      (when (= (gs vertex-attribute i enable) 1)
        (let ((nk (present:present-format-numeric-kind (present:present-vertex-format (gs vertex-attribute i format)))))
          (declare (type (unsigned-byte 8) nk))
          (unless (= nk 0)
            (setq key (logior key (ash nk (* 2 i))))))))
    (let ((fps (mx-fixed-point-size-p ch gfx)))
      (declare (type (unsigned-byte 8) fps))
      (unless (= fps 0)
        (setq key (logior key (ash fps 40)))))
    (logior key (mx-vs-swizzle-key ch))))

(defun mx-vk-fs-base-key ()
  "bitmask of active colour target numeric kinds (bits 16..23 for targets 0..3), alpha-test op (bits 24..26), and origin-bottom (bit 27)"
  (let ((gfx *mx-gfx*) (key 0))
    (declare (type (unsigned-byte 64) key))
    (dotimes (i (min 4 (gs color-target count)))
      (let ((nk (present:present-format-numeric-kind (present:present-surface-format (gs color-target i format)))))
        (declare (type (unsigned-byte 8) nk))
        (unless (= nk 0)
          (setq key (logior key (ash nk (+ 16 (* 2 i))))))))
    (let ((at (gfx-alpha-test-code gfx)))
      (declare (type (unsigned-byte 8) at))
      (unless (= at 0)
        (setq key (logior key (ash at 24)))))
    (unless (= (gs coordinates origin-bottom) 0)
      (setq key (logior key (ash 1 27))))
    key))

(declaim (type (unsigned-byte 8) *mx-vk-wb-fallback-said* *mx-vk-flushing-comp-wb*))
(defparameter *mx-vk-wb-fallback-said* 0)
(defparameter *mx-vk-flushing-comp-wb* 0)

;; the upload space at AT := BYTES from GPU address GVA, coalesced across contiguous pages (zeroed where unmapped)
(defun mx-vk-flush-comp-wb (p)
  "Flush pending GPU-resident Vulkan compute storage windows back to guest WMEM in one coalesced/packed readback
   (falling back to per-window readback if the batch read fails)."
  (declare (type present:present p))
  (let ((n (present:gfx-win-wb-count)))
    (declare (type (unsigned-byte 32) n))
    (when (and p (/= (present:pr-open p) 0) (> n 0))
      (let ((lo (present:present-vk-flush-win-wb p)))
        (declare (type (unsigned-byte 32) lo))
        (present:gfx-win-wb-reset)
        (if (/= lo #xFFFFFFFF)
            (progn
              (setq *mx-vk-flushing-comp-wb* 1)
              (dotimes (i n)
                (let ((gva (present:gfx-win-wb-addr i))
                      (sz (present:gfx-win-wb-size i))
                      (rel (present:gfx-win-wb-pack-off i)))
                  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) sz rel))
                  (present:gfx-paged-wb-wmem gva rel sz gmmu-translate mx-unmapped 39 present:host-vkp-wb-to-wmem)
                  (present:present-stage-invalidate-range gva sz)
                  (present:present-cbuf-invalidate-range gva sz)
                  (mx-wrote gva sz)))
              (setq *mx-vk-flushing-comp-wb* 0))
            (progn
              (when (= *mx-vk-wb-fallback-said* 0)
                (setq *mx-vk-wb-fallback-said* 1)
                (say 0 "maxwell: coalesced Vulkan compute writeback read failed; falling back to per-window readback"))
              (setq *mx-vk-flushing-comp-wb* 1)
              (dotimes (i n)
                (let ((gva (present:gfx-win-wb-addr i))
                      (sz (present:gfx-win-wb-size i))
                      (off (present:gfx-win-wb-off i)))
                  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) sz off))
                  (setq present::*present-vk-flushing-wb* 1)
                  (when (= (present:pr-cb p) 0)
                    (present:present-frame p))
                  (present:present-end-pass p)
                  (let ((rc (present:host-vkp-read-upload off sz)))
                    (declare (type (signed-byte 32) rc))
                    (present:present-flush p)
                    (present:present-gpu-wait)
                    (setq present::*present-vk-flushing-wb* 0)
                    (when (= rc 0)
                      (present:gfx-paged-wb-wmem gva 0 sz gmmu-translate mx-unmapped 39 present:host-vkp-wb-to-wmem)
                      (present:present-stage-invalidate-range gva sz)
                      (present:present-cbuf-invalidate-range gva sz)
                      (mx-wrote gva sz)))))
              (setq *mx-vk-flushing-comp-wb* 0))))))
  nil)

(defun mx-vk-flush-comp-wb-range (p addr bytes)
  "Selectively flush only pending GPU-resident Vulkan compute storage windows overlapping [ADDR, ADDR + BYTES)
   back to guest WMEM, leaving all non-overlapping windows GPU-resident in the upload ring."
  (declare (type present:present p) (type (unsigned-byte 64) addr bytes))
  (when (and p (/= (present:pr-open p) 0) (> bytes 0) (> (present:gfx-win-wb-count) 0))
    (let ((lo (present:present-vk-flush-win-wb-range p addr bytes)))
      (declare (type (unsigned-byte 32) lo))
      (if (/= lo #xFFFFFFFF)
          (let ((cnt (present:gfx-win-wb-extract-range addr bytes)))
            (declare (type (unsigned-byte 32) cnt))
            (present:present-vk-ssbo-reset-if-empty)
            (setq *mx-vk-flushing-comp-wb* 1)
            ;; Pass 1: drain all selected windows out of P.wb_buf before any invalidation/callback can reuse it.
            (dotimes (i cnt)
              (let ((gva (present:gfx-win-sel-addr i))
                    (sz (present:gfx-win-sel-size i))
                    (rel (present:gfx-win-wb-pack-off i)))
                (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) sz rel))
                (present:gfx-paged-wb-wmem gva rel sz gmmu-translate mx-unmapped 39 present:host-vkp-wb-to-wmem)))
            ;; Pass 2: invalidate caches and notify mx-wrote after all bytes are safely in guest WMEM.
            (dotimes (i cnt)
              (let ((gva (present:gfx-win-sel-addr i))
                    (sz (present:gfx-win-sel-size i)))
                (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) sz))
                (present:present-stage-invalidate-range gva sz)
                (present:present-cbuf-invalidate-range gva sz)
                (mx-wrote gva sz)))
            (setq *mx-vk-flushing-comp-wb* 0))
          (mx-vk-flush-comp-wb p))))
  nil)

(defun mx-vk-flush-comp-wb-non-resident (p)
  "Selectively flush only non-GPU-resident pending Vulkan compute writeback windows (plus any older overlapping
   windows) back to guest WMEM on semaphore release, leaving disjoint GPU-resident windows on GPU."
  (declare (type present:present p))
  (let ((n (present:gfx-win-wb-count)))
    (declare (type (unsigned-byte 32) n))
    (when (and p (/= (present:pr-open p) 0) (> n 0))
      (present:gfx-win-wb-mark-clear)
      (let ((marked 0))
        (declare (type (unsigned-byte 32) marked))
        (dotimes (i n)
          (let ((wa (present:gfx-win-wb-addr i))
                (ws (the (unsigned-byte 64) (present:gfx-win-wb-size i))))
            (declare (type (unsigned-byte 64) wa ws))
            (when (= (mx-gpu-resident-span-p wa ws) 0)
              (present:gfx-win-wb-mark-set i)
              (setq marked (+ marked 1)))))
        (when (> marked 0)
          (let ((lo (present:present-vk-flush-win-wb-marked p)))
            (declare (type (unsigned-byte 32) lo))
            (if (/= lo #xFFFFFFFF)
                (let ((cnt (present:gfx-win-wb-extract-marked)))
                  (declare (type (unsigned-byte 32) cnt))
                  (present:present-vk-ssbo-reset-if-empty)
                  (setq *mx-vk-flushing-comp-wb* 1)
                  (dotimes (i cnt)
                    (let ((gva (present:gfx-win-sel-addr i))
                          (sz (present:gfx-win-sel-size i))
                          (rel (present:gfx-win-wb-pack-off i)))
                      (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) sz rel))
                      (present:gfx-paged-wb-wmem gva rel sz gmmu-translate mx-unmapped 39 present:host-vkp-wb-to-wmem)))
                  (dotimes (i cnt)
                    (let ((gva (present:gfx-win-sel-addr i))
                          (sz (present:gfx-win-sel-size i)))
                      (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) sz))
                      (present:present-stage-invalidate-range gva sz)
                      (present:present-cbuf-invalidate-range gva sz)
                      (mx-wrote gva sz)))
                  (setq *mx-vk-flushing-comp-wb* 0))
                (mx-vk-flush-comp-wb p)))))))
  nil)

(defun present::present-before-flush (p)
  (declare (type present:present p))
  (mx-vk-flush-comp-wb p)
  nil)

;; Imports are scoped to one draw on the serial scheduler. A concurrent guest
;; needs a snapshot until writes can wait on the consuming submission.
(declaim (type (unsigned-byte 32) *mx-uma-serial* *mx-uma-cap*))
(defparameter *mx-uma-serial* 0)
(defparameter *mx-uma-cap* 0)

(defun mx-uma-open ()
  (let ((align (present:present-host-mem-import-align)))
    (declare (type (unsigned-byte 32) align))
    (setq *mx-uma-cap* (if (= *mx-uma-serial* 1)
                           (min core:+gpuuma-max+ (present::host-vkp-uma-capacity)) 0))
    (core:gpuuma-reset core:*gpuuma*)
    (core:gpuuma-configure core:*gpuuma*
                           (if (> *mx-uma-cap* 0) core:+gpuuma-model-uma+ core:+gpuuma-model-copy+)
                           core:+gpuuma-mode-auto+ align 0 0)
    (when (>= lib:*fmt-verbose* 2)
      (if (> *mx-uma-cap* 0)
          (say 0 "present: uma-import model=uma align=" (udec align))
          (say 0 "present: uma-import model=copy align=" (udec align)))))
  nil)

(defun mx-vb-wb-alias-p (gva pa lo hi)
  "A pending window may touch these physical pages outside the VA-based staging path."
  (declare (type (unsigned-byte 64) gva pa lo hi))
  (dotimes (i (present:gfx-win-wb-count) 0)
    (let* ((wa (present:gfx-win-wb-addr i))
           (ws (present:gfx-win-wb-size i))
           (wp (mx-gpuown-contiguous-pa wa ws)))
      (declare (type (unsigned-byte 64) wa wp) (type (unsigned-byte 32) ws))
      ;; Equal translations preserve VA overlap, including partial writeback merges.
      ;; Unknown or fragmented spans cannot prove disjointness.
      (when (or (= pa 0) (= wp 0)
                (and (< wp hi) (< lo (+ wp ws)) (/= (+ wp gva) (+ pa wa))))
        (return 1)))))

(defun present::present-import-vb (gva bytes)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) bytes))
  (when (or (= bytes 0) (and (= *mx-uma-cap* 0) (= (present:gfx-win-wb-count) 0)))
    (return-from present::present-import-vb 0))
  (let* ((u core:*gpuuma*)
         (pa (mx-gpuown-contiguous-pa gva bytes))
         (mask (- (ash 1 (core:gu-page-shift u)) 1))
         (lo (logand pa (lognot mask)))
         (hi (logand (+ pa bytes mask) (lognot mask))))
    (declare (type core:gpuuma u) (type (unsigned-byte 64) pa mask lo hi))
    ;; Resolve aliases before either import or a cached copy. The flush invalidates
    ;; the writer VA only. Restart the frame so the draw retries stale bindings.
    (when (= (mx-vb-wb-alias-p gva pa lo hi) 1)
      (mx-vk-flush-comp-wb present:*present*)
      (present:present-stage-invalidate-range gva bytes)
      (present:present-cbuf-invalidate-range gva bytes)
      (present:present-frame present:*present*)
      (return-from present::present-import-vb 0))
    (when (or (= *mx-uma-cap* 0) (/= (logand gva 3) 0)
              (/= (present:gfx-win-wb-overlaps-p gva bytes) 0)
              (= pa 0) (> hi (ash 1 39)) (/= (core:gpuown-trapped-p core:*gpuown* lo (- hi lo)) 0))
      (return-from present::present-import-vb 0))
    (let ((action (core:gpuuma-plan u pa bytes lo hi core:+gpuuma-use-input+ 0 0)))
      (declare (type (unsigned-byte 8) action))
      (when (= action core:+gpuuma-act-copy+) (return-from present::present-import-vb 0))
      (when (= action core:+gpuuma-act-import+)
        (let ((base (core:gu-plan-base u)) (size (core:gu-plan-size u)))
          (declare (type (unsigned-byte 64) base size))
          ;; A previous binding may still reference an overlapping buffer.
          (when (or (>= (core:gu-active-count u) *mx-uma-cap*) (< base lo)
                    (> (+ base size) hi) (> size #xFFFFFFFF))
            (return-from present::present-import-vb 0))
          (dotimes (i (core:gu-active-count u))
            (let ((slot (aref (core:gu-active u) i)))
              (declare (type (unsigned-byte 32) slot))
              (when (= (core::gpuuma-spans-overlap-p base size (aref (core:gu-base u) slot)
                                                     (aref (core:gu-size u) slot)) 1)
                (return-from present::present-import-vb 0))))
          (let ((handle (present:host-vkp-import-host-buffer (core:host-wmem-span base (wrap 32 size)) size)))
            (declare (type (unsigned-byte 64) handle))
            (when (= handle 0)
              (core:gpuuma-refuse u base size)
              (return-from present::present-import-vb 0))
            (core:gpuuma-commit u base size handle 0)
            (setf (core:gu-bytes-saved u) (+ (core:gu-bytes-saved u) bytes)))))
      (setq present::*present-import-offset* (core:gu-plan-offset u))
      (aref (core:gu-handle u) (core:gu-plan-slot u)))))

(defun mx-uma-finish (p)
  (declare (type present:present p))
  (let ((u core:*gpuuma*))
    (declare (type core:gpuuma u))
    (when (> (core:gu-active-count u) 0)
      (present:present-flush p)
      (present:present-gpu-wait)
      (core:gpuuma-invalidate u 0 (ash 1 39))
      (dotimes (i (core:gu-drop-count u))
        (present:host-vkp-free-imported-buffer (aref (core:gu-drop-handle u) i)))))
  nil)

(defun present::present-guest-put (at gva bytes)
  (declare (type (unsigned-byte 32) at bytes) (type (unsigned-byte 64) gva))
  (when (and (= present:*present-ssbo-staging* 0)
             (= *mx-vk-flushing-comp-wb* 0)
             present:*present* (> bytes 0) (= (present:gfx-win-wb-overlaps-p gva bytes) 1))
    (mx-vk-flush-comp-wb-range present:*present* gva bytes))
  (present:present-paged-put-wmem at gva bytes gmmu-translate mx-unmapped 39))

;; *PRESENT-IDX-SCRATCH* at 0 := BYTES from GPU address GVA, coalesced by physical page (zeroed where no page is)
(defun present::present-guest-get (gva bytes)
  (declare (type (unsigned-byte 32) bytes) (type (unsigned-byte 64) gva))
  (when (and (= *mx-vk-flushing-comp-wb* 0)
             present:*present* (> bytes 0) (= (present:gfx-win-wb-overlaps-p gva bytes) 1))
    (mx-vk-flush-comp-wb-range present:*present* gva bytes))
  (present:present-paged-get-wmem gva bytes gmmu-translate mx-unmapped 39))

;; the block linear layout's detile shader: (x y z) and the layout's words WB H BH BD
(present::define-detile mx-bl-detile mx-bl-offset 4)

(defmacro mx-vk-valid-va-p (addr)
  "true when ADDR is a non-zero 40-bit Maxwell GMMU virtual address"
  `(/= (isel:mxgfx-valid-va-p ,addr) 0))

(defun present::present-guest-bytes-hash (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (if (mx-vk-valid-va-p gva)
      (let ((h (isel:mxgfx-bytes-hash gva bytes)))
        (declare (type (unsigned-byte 64) h))
        (if (= h 0) 1 h))
      0))

(defun mx-vk-tex-bloom-sync ()
  (let ((c present::*texcache*))
    (cond
      ((= (present::tcx-count c) 0)
       (when (/= *mx-tex-bloom-n* 0)
         (mx-tex-bloom-clear)))
      ((or (= *mx-tex-bloom-n* 0)
           (/= *mx-tex-pa-bloom-dirty* 0)
           (>= *mx-tex-bloom-n* (+ (present::tcx-count c) 512)))
       (mx-tex-bloom-clear)
       (dotimes (i (present:+texcache-entries+))
         (when (/= (aref (present::tcx-image c) i) 0)
           (mx-tex-bloom-add (aref (present::tcx-address c) i)
                             (aref (present::tcx-bytes c) i)))))))
  nil)

(defun mx-wrote (gva bytes)
  "an engine's or CPU flush's write: invalidate textures, staged buffers, constant blocks, and any cached render target over [GVA, GVA + BYTES)"
  (declare (type (unsigned-byte 64) gva bytes))
  (when (and (= *mx-vk-flushing-comp-wb* 0)
             present:*present* (> bytes 0) (= (present:gfx-win-wb-overlaps-p gva bytes) 1))
    (mx-vk-flush-comp-wb-range present:*present* gva bytes))
  (when (/= (mx-tic-tsc-pool-overlaps-p gva bytes) 0)
    (mx-tex-units-forget 0))
  (present:texcache-wrote gva bytes)
  (when (and (> (present::tcx-count present::*texcache*) 0) (= *mx-tex-bloom-n* 0))
    (mx-vk-tex-bloom-sync))
  (when (/= (mx-tex-bloom-hit-p gva bytes) 0)
    (present:texcache-mark-dirty-range gva bytes gmmu-translate)
    (when (/= *mx-tex-pa-bloom-dirty* 0)
      (mx-vk-tex-bloom-sync)))
  (present:present-stage-invalidate-range gva bytes)
  (present:present-cbuf-invalidate-range gva bytes)
  (gfx-so-invalidate-range gva bytes)
  (mx-gpuown-touch-range gva bytes 1)
  (when (/= (mx-rt-bloom-hit-p gva bytes) 0)
    (present:present-invalidate-targets present:*present* gva bytes present:present-tex-views-drop))
  nil)

(defun mx-invalidate-shader-cache ()
  (present:progs-invalidate-code)
  nil)

(defun mx-tex-units-forget (remapped)
  "the resolved texture units are asked for again; with other memory behind the addresses, each cached texture is looked at too"
  (declare (type (unsigned-byte 8) remapped))
  (present:present-tmemo-invalidate)
  (when (= remapped 1) (setq present::*texcache-all-due* 1))
  nil)

(defun mx-vk-sync-rt-before-read (gva bytes)
  "flush any pending upload invalidation and any dirty render target overlapping [GVA, GVA + BYTES) back to guest memory"
  (declare (type (unsigned-byte 64) gva bytes))
  (mx-i2m-flush-all)
  (let ((p present:*present*))
    (when (and (= (present:pr-open p) 1) (> bytes 0)
               (/= (present:rtcache-dirty-p) 0)
               (/= (mx-rt-bloom-hit-p gva bytes) 0))
      (mx-vk-sync-targets p gva bytes 1)))
  nil)

(defun mx-before-read (gva bytes)
  "flush any overlapping GPU-resident compute writebacks, pending upload invalidations, and dirty render targets"
  (declare (type (unsigned-byte 64) gva bytes))
  (when (and (= *mx-vk-flushing-comp-wb* 0)
             present:*present* (> bytes 0) (= (present:gfx-win-wb-overlaps-p gva bytes) 1))
    (mx-vk-flush-comp-wb-range present:*present* gva bytes))
  (mx-vk-sync-rt-before-read gva bytes)
  nil)

(define-mx-try-gpu-blit)

(defun mx-vk-flush-comp-wb-and-rts (p)
  "Coalesce non-resident compute writebacks and disjoint eligible dirty non-resident color RTs into ONE
   present-flush + wait when both are pending, preserving chronological order on overlap and wb_size bounds."
  (declare (type present:present p))
  (mx-flush-comp-wb-and-rts-body p
    :enqueue-win-wb present:present-vk-enqueue-win-wb-marked
    :fallback-comp-wb (mx-vk-flush-comp-wb p)
    :flush-wait (progn (present:present-read-flush-wait p)
                       (setq present::*present-vk-flushing-wb* 0))
    :flushing-var *mx-vk-flushing-comp-wb*
    :comp-wb-to-wmem present:host-vkp-wb-to-wmem
    :fmt-sym fmt :slot-sym s :bpp-sym bpp :hbpp-sym hbpp :xfm-sym xfm
    :gva-sym gva-s :span-sym span :dst-sym dst :src-sym src
    :bpp-form (isel:mxgfx-texfmt-bytes fmt)
    :hbpp-form (present:present-tex-host-bytes fmt)
    :xfm-form (present:present-tex-host-transform fmt)
    :get-fn present:present-readback-get
    :pixel-unpack-form (mx-vk-writeback-pixel fmt src dst bpp hbpp xfm)
    :after-rt-form (progn
                     (present:texcache-mark-dirty-range gva-s span gmmu-translate)
                     (present:present-stage-invalidate-range gva-s span)
                     (present:present-cbuf-invalidate-range gva-s span)
                     (present:rtcache-finish-writeback s gva-s nil))))

(defun mx-flush-targets ()
  "flush pending upload invalidation, non-GPU-resident compute writebacks, and any dirty non-GPU-resident render target back to guest memory: before a signal"
  (mx-i2m-flush-all)
  (let ((p present:*present*))
    (when (and p (/= (present:pr-open p) 0))
      (if (and (> (present:gfx-win-wb-count) 0) (/= (present:rtcache-dirty-p) 0))
          (mx-vk-flush-comp-wb-and-rts p)
          (mx-vk-flush-comp-wb-non-resident p)))
    (present:texcache-signal)
    (present:present-rt-tmemo-invalidate)
    (when (and p (= (present:pr-open p) 1) (/= (present:rtcache-dirty-p) 0))
      (mx-vk-sync-targets p 0 0 0)))
  nil)

(defun mx-flush-all-targets ()
  "flush pending upload invalidation, GPU-resident compute writebacks, and all dirty render targets back to guest memory"
  (mx-i2m-flush-all)
  (when present:*present*
    (mx-vk-flush-comp-wb present:*present*))
  (present:texcache-signal)
  (present:present-rt-tmemo-invalidate)
  (let ((p present:*present*))
    (when (and (= (present:pr-open p) 1) (/= (present:rtcache-dirty-p) 0))
      (mx-vk-sync-targets p 0 0 1)))
  nil)

(defun mx-query-zpass-p ()
  "1 when the presenter is open and supports ZPASS_PIXEL_CNT occlusion queries"
  (if (= (present:pr-open present:*present*) 1) 1 0))

;; No draw is counted before the guest's first clear or report of the count: SET_ZPASS_PIXEL_COUNT is often on for good in
;; a guest that never reads it, which then pays for no query. A first report with no clear before it leaves the draws until
;; then out, and is said and counted as one that the kit does not count: a query for each of them is what this saves
(declaim (type (unsigned-byte 8) *mx-zpass-used*) (type (unsigned-byte 64) *mx-zpass-missed*))
(defparameter *mx-zpass-used* 0)
(defparameter *mx-zpass-missed* 0)      ; draws whose samples the guest enabled the count of before that

(defun mx-vk-zpass (ch)
  "a draw's place in the sample count of channel CH: 0 the guest does not count it, 1 it has a query, 2 it is missed"
  (declare (type (unsigned-byte 32) ch))
  (cond ((/= (mxf :3d set-zpass-pixel-count enable (reg-3d ch set-zpass-pixel-count)) 1) 0)
        ((= *mx-zpass-used* 1) 1)
        (t 2)))

(defun mx-query-zpass ()
  "flush pending draws, wait for GPU completion, and return the accumulated ZPASS_PIXEL_CNT sample count"
  (let ((p present:*present*))
    (when (= (present:pr-open p) 0)
      (return-from mx-query-zpass 0))
    (when (and (= *mx-zpass-used* 0) (/= *mx-zpass-missed* 0))
      (setq *mx-reports-uncounted* (+ *mx-reports-uncounted* 1))
      (say 0 "maxwell: the first report of the sample count, with no clear before it, leaves out " (udec *mx-zpass-missed*)
           " draws: they are counted from the first clear or report on"))
    (setq *mx-zpass-used* 1)
    (present:present-flush p)
    (present:present-gpu-wait)
    (present:present-query-count)))

(defun mx-query-zpass-clear ()
  "reset the accumulated ZPASS_PIXEL_CNT sample count"
  (when (= (present:pr-open present:*present*) 1)
    (setq *mx-zpass-used* 1)
    (present:present-query-clear))
  nil)

(declaim (type (unsigned-byte 64) *mx-vk-tex-refused* *mx-vk-tex-made*))
(defparameter *mx-vk-tex-refused* 0)    ; texture units the presenter could not make (the reasons above)
(defparameter *mx-vk-tex-made* 0)       ; images uploaded (new or written over)

(defun mx-vk-tex-refuse (gfx u why)
  "unit U not made: counted, its reason WHY said once (bits 56 to 59 of the puller's) -> 0"
  (declare (type gfx gfx) (type (unsigned-byte 32) u) (type (unsigned-byte 8) why))
  (setf (gs texture u enable) 0)
  (setq *mx-vk-tex-refused* (+ *mx-vk-tex-refused* 1))
  (when (mx-say-once (+ 56 why))
    (case why
      (0 (say 0 "maxwell: a texture whose host format needs a repack is not made yet (counted)"))
      (1 (say 0 "maxwell: a non-square cube texture is not made (counted)"))
      (2 (say 0 "maxwell: a texture past 16 MiB of guest bytes, or its image, is not made (counted)"))
      (otherwise (say 0 "maxwell: a texture with no room in the frame's upload space is not made (counted)"))))
  0)

(defun mx-vk-put-stencil-slice (sat gva y0 z0 d-slice w h bpp wb full-rows pitch bl bh bd st-off)
  "Extract and stage stencil bytes for Vulkan depth/stencil texture upload via shared mx-put-stencil-slice."
  (declare (type (unsigned-byte 32) sat y0 z0 d-slice w h bpp wb full-rows pitch bh bd)
           (type (unsigned-byte 64) gva)
           (type (unsigned-byte 8) bl)
           (type (signed-byte 32) st-off))
  (mx-put-stencil-slice present:host-vkp-put8 sat gva 0 y0 z0 d-slice w h bpp wb full-rows pitch bl bh bd st-off 0)
  nil)

(defun mx-vk-upload-region (p image gva code host-vkf dec-kind out-bpp tx-mode host-bpp bpp w h
                            base-w base-h base-d layers-total levels-total tex-flags level layer
                            d-slice y-base z-base reg-size lin-bytes dec-bytes repack-bytes
                            wb rows full-rows bl bh bd pitch srgb-astc st-off has-ds-stencil
                            can-flush gather-slice gather-band band-gy0 band-ngobs)
  "stage, detile/decode and upload a sub-region at LEVEL, LAYER, (0, Y-BASE, Z-BASE) of size W x H x D-SLICE
   (creating IMAGE if 0) -> image, 0 if upload space exhausted, or #xFFFFFFFE if texture creation fails"
  (declare (type present:present p)
           (type (unsigned-byte 32) image code host-vkf dec-kind out-bpp tx-mode host-bpp bpp w h
                 base-w base-h base-d layers-total levels-total tex-flags level layer
                 d-slice y-base z-base wb rows full-rows bh bd pitch srgb-astc band-gy0 band-ngobs)
           (type (unsigned-byte 64) gva reg-size lin-bytes dec-bytes repack-bytes)
           (type (signed-byte 32) st-off)
           (type u8 bl has-ds-stencil can-flush gather-slice gather-band))
  (present:present-upload-region-body
    (p image gva code host-vkf dec-kind out-bpp tx-mode host-bpp bpp w h
     base-w base-h base-d layers-total levels-total tex-flags level layer
     d-slice y-base z-base reg-size lin-bytes dec-bytes repack-bytes
     wb rows full-rows bl bh bd pitch srgb-astc st-off has-ds-stencil
     can-flush gather-slice gather-band band-gy0 band-ngobs)
    :offset-fn mx-bl-offset :detile-fn mx-bl-detile
    :stage-band-fn mx-stage-bl-gob-rows :stage-slice-fn mx-stage-bl-slice
    :read8-fn isel:mxgfx-read8 :read16-fn isel:mxgfx-read16
    :read32-fn isel:mxgfx-read32 :read64-fn isel:mxgfx-read64
    :bswap-fn isel:mxgfx-bswap-copy :stencil-read8-fn mx-gmmu-read8
    :stencil-slice-fn mx-vk-put-stencil-slice))

(defun mx-vk-texture-at (p ch u handle corner)
  "texture and sampler unit U of *MX-GFX* from HANDLE through channel CH's pools; when CORNER is 1, a sub-rect
   of a compatible active render target binds the target itself instead of cropping -> image, or 0"
  (declare (type present:present p) (type (unsigned-byte 32) ch u handle corner))
  (present:present-frame p)
  (let ((gfx *mx-gfx*))
    (when (= (isel:mxgfx-sync-texture ch gfx u handle) 0) (return-from mx-vk-texture-at 0))
    (when (>= (gs texture u address) #x10000000000)
      (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 1)))
    (let* ((code (gs texture u format)) (vkf (present:present-tex-format code))
           (dec-vkf (if (= vkf 0) (present:present-tex-decode-format code) 0))
           (host-vkf (if (/= vkf 0) vkf dec-vkf))
           (dec-kind (if (/= dec-vkf 0) (present:texdec-format-kind code) 0))
           (out-bpp (if (/= dec-kind 0) (present:present-tex-decode-bytes code) 0))
           (tx-mode (if (/= vkf 0) (present:present-tex-image-transform code) 0))
           (host-bpp (if (/= vkf 0) (present:present-tex-image-bytes code) 0))
           (comps (logand (mx-texfmt-gpu code) #x7F))
           (bpp (mx-tex-bytes comps))
           (fmt-bh (max 1 (mx-tex-bh comps)))
           (kind (gs texture u kind))
           (is-cube (gfx-texture-cube-p kind))
           (is-cube-arr (gfx-texture-cube-array-p kind))
           (is-d2-arr (gfx-texture-d2-array-p kind))
           (is-3d (gfx-texture-3d-p kind))
           (layers (isel:mxgfx-tex-layers is-3d is-cube (gs texture u layers)))
           (w (gs texture u width)) (h (gs texture u height)) (d (if is-3d (gs texture u depth) 1))
           (wb (mx-tex-row-bytes comps w)) (rows (mx-tex-block-rows comps h))
           (bl (= (gs texture u layout) (gfx-code texture-layout block-linear)))
           (bl-flag (if bl 1 0))
           (eff-levels (if bl (gfx-tex-levels w h (if is-3d d 1) nil (gs texture u levels)) 1))
           (tile (gs texture u tile-mode)) (bh (logand tile 15)) (bd (if is-3d (ash tile -4) 0))
           (bh0 (if bl (isel:mxgfx-mip-bh bh rows 0) 0))   ; level 0's blocks shrink too
           (bd0 (if (and bl is-3d) (isel:mxgfx-mip-bd bd d 0) 0))
           (pitch (gs texture u pitch))
           (w64 w) (h64 h) (d64 d) (wb64 wb) (rows64 rows) (pitch64 pitch) (layers64 layers)
           (out-bpp64 out-bpp) (host-bpp64 host-bpp)
           (size0 (if bl (mx-bl-size wb rows d bh0 bd0) (* pitch64 rows64 d64)))
           (lin-bytes0 (* wb64 rows64 d64))
           (dec-bytes0 (* w64 h64 d64 out-bpp64))
           (repack-bytes0 (* w64 h64 d64 host-bpp64))
           (slice-size0 (if bl (mx-bl-size wb rows 1 bh0 0) (* pitch64 rows64)))
           (slice-lin-bytes0 (* wb64 rows64))
           (slice-dec-bytes0 (* w64 h64 out-bpp64))
           (slice-repack-bytes0 (* w64 h64 host-bpp64))
           (full-fits0 (gfx-detile-region-full-fits-p present::+detile-window+ bl (/= vkf 0) dec-kind tx-mode d size0 lin-bytes0 dec-bytes0 repack-bytes0))
           (slice-fits0 (and (not full-fits0)
                             (gfx-detile-region-slice-fits-p present::+detile-window+ bl (/= vkf 0) dec-kind tx-mode d slice-size0 slice-lin-bytes0
                                                             slice-dec-bytes0 slice-repack-bytes0)))
           (band-plan0 (if (and (not full-fits0) (= d 1))
                           (mx-band-step present::+detile-window+ bl (/= vkf 0) dec-kind tx-mode w h wb rows bh0 fmt-bh out-bpp host-bpp)
                           0))
           (band-fits0 (/= band-plan0 0))
           (layer-stride (isel:mxgfx-tex-layer-bytes comps w h d eff-levels bl pitch bh bd is-3d))
           (total-bytes (* layers64 layer-stride))
           (srgb-astc (if (= dec-kind present:+texdec-astc+) (logand (gs texture u srgb) 1) 0))
           (kind-tag (cond (is-cube-arr 4) (is-d2-arr 3) (is-cube 2) (is-3d 1) (t 0)))
           (tile-key (logior (logand tile #xFF) (ash kind-tag 8) (ash (logand srgb-astc 1) 11)))
           (tex-flags (logior (if (or is-cube is-cube-arr) 1 0) (if is-3d 2 0)
                              (if (present:present-format-srgb-p host-vkf) 4 0)))
           (d24s8-alias (if (or (= comps #x0D) (= comps #x0E)) 1 0))
           (st-off (mx-tex-stencil-offset comps)))
      (declare (type (unsigned-byte 8) kind bl-flag d24s8-alias)
               (type (signed-byte 32) st-off)
               (type (unsigned-byte 32) code vkf dec-vkf host-vkf dec-kind out-bpp tx-mode host-bpp
                     comps bpp fmt-bh layers w h d wb rows eff-levels tile bh bd bh0 bd0 pitch srgb-astc kind-tag tile-key
                     tex-flags band-plan0)
               (type (unsigned-byte 64) w64 h64 d64 wb64 rows64 pitch64 layers64 out-bpp64 host-bpp64
                     size0 lin-bytes0 dec-bytes0 repack-bytes0
                     slice-size0 slice-lin-bytes0 slice-dec-bytes0 slice-repack-bytes0
                     layer-stride total-bytes))
      (when (and (/= (gs texture u srgb) 0) (= dec-kind 0) (/= vkf 0) (not (present:present-format-srgb-p vkf)))
        (mx-srgb-as-it-is (present::present-texture-name code)))
      (when (/= (gs texture u base-level) 0) (mx-view-from-level-0))
      (cond ((or (= host-vkf 0)
                 (and (= vkf 0) (= dec-kind 0))
                 (and (/= vkf 0) (/= tx-mode 0) (or (= bpp 0) (= host-bpp 0)))
                 (and (/= dec-kind 0) (> d 1) (/= (logand (* w h out-bpp) 3) 0)))
             (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 0)))
            ((and (or is-cube is-cube-arr) (/= w h))
             (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 1)))
            ((and (not full-fits0) (not slice-fits0) (not band-fits0))
             (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 2))))
      (let ((taddr (gs texture u address))
            (rt-eff-levels (if (<= (gs sampler u max-lod) 0.0) 1 eff-levels)))
        (declare (type (unsigned-byte 64) taddr) (type (unsigned-byte 32) rt-eff-levels))
        (present:gfx-rt-mip-offs-reset)
        (when (and (> eff-levels 1) (<= eff-levels 15)
                   (not is-3d) (not is-cube-arr) (= d 1)
                   (/= (present:rtcache-occupied-p) 0))
          (let ((moff 0))
            (declare (type (unsigned-byte 64) moff))
            (dotimes (lv eff-levels)
              (present:gfx-rt-mip-offs-set lv moff)
              (setq moff (+ moff (isel:mxgfx-tex-level-bytes comps w h d bl pitch bh bd lv))))))
        (setq present:*texcache-rt-ov-attached* 0)
        (multiple-value-bind (rt-hit rt-img)
            ;; a target has level 0 alone: it stands for a texture of more levels where the sampler reaches no other,
            ;; or assembles a multi-mip chain when every mip level is an active render target
            (present:present-tex-rt-lookup p gfx taddr kind w h d layers rt-eff-levels
                                           host-vkf bpp corner d24s8-alias layer-stride)
          (declare (type (unsigned-byte 8) rt-hit) (type (unsigned-byte 32) rt-img))
          (when (= rt-hit 1)
            (setq *mx-tex-apart* 0)
            (return-from mx-vk-texture-at rt-img)))
        (when (and (not is-3d) (not is-cube-arr)
                   (= d 1) (or (> layers 1) (> eff-levels 1)) (= dec-kind 0) (= tx-mode 0) (= st-off -1))
          (mx-i2m-flush-all)
          (when (= (present:gfx-win-wb-overlaps-p taddr total-bytes) 0)
            (let ((ov-gen (present:texcache-look-gen (wrap 32 (present:pr-frames p)) *mx-jobs*)))
              (declare (type (unsigned-byte 64) ov-gen))
              (multiple-value-bind (ov-hit ov-img)
                  (present:present-tex-rt-overlay p gfx taddr code w h d layers eff-levels
                                                  (gs texture u layout) tile-key pitch total-bytes
                                                  host-vkf layer-stride ov-gen)
                (declare (type (unsigned-byte 8) ov-hit) (type (unsigned-byte 32) ov-img))
                (when (= ov-hit 1)
                  (setq *mx-tex-apart* 0)
                  (return-from mx-vk-texture-at ov-img))))))
        (when (and is-3d (> d 1) (= layers 1) bl (> fmt-bh 1) (= dec-kind 0) (= tx-mode 0) (= st-off -1))
          (let ((fmt-bw (mx-tex-bw comps)))
            (declare (type (unsigned-byte 32) fmt-bw))
            (when (and (> fmt-bw 1) (or (= bpp 8) (= bpp 16)))
              (mx-i2m-flush-all)
              (when (= (present:gfx-win-wb-overlaps-p taddr total-bytes) 0)
                (let ((ov-gen (present:texcache-look-gen (wrap 32 (present:pr-frames p)) *mx-jobs*)))
                  (declare (type (unsigned-byte 64) ov-gen))
                  (multiple-value-bind (ov-hit ov-img)
                      (present:present-tex-rt-3d-comp-overlay p gfx taddr code w h d eff-levels
                                                              fmt-bw fmt-bh bpp bh bd
                                                              (gs texture u layout) tile-key pitch total-bytes
                                                              host-vkf ov-gen)
                    (declare (type (unsigned-byte 8) ov-hit) (type (unsigned-byte 32) ov-img))
                    (when (= ov-hit 1)
                      (setq *mx-tex-apart* 0)
                      (return-from mx-vk-texture-at ov-img))))))))
        (mx-before-read taddr total-bytes)
        (setq *mx-tex-apart* (if (= (mx-rt-bloom-hit-p taddr total-bytes) 0) 1 0))
        (present:present-frame p)
        (let ((gen (present:texcache-look-gen (wrap 32 (present:pr-frames p)) *mx-jobs*))
              (layout (gs texture u layout)))
          (declare (type (unsigned-byte 64) gen) (type (unsigned-byte 8) layout))
          (flet ((refuse (why)
                   (declare (type (unsigned-byte 8) why))
                   (mx-vk-tex-refuse gfx u why)))
            (present:present-tex-cache-sync
              (p taddr code vkf host-vkf dec-kind out-bpp tx-mode host-bpp bpp comps fmt-bh
               is-3d layers w h d wb rows bl bl-flag eff-levels bh bd pitch
               layout tile-key tex-flags srgb-astc st-off
               full-fits0 band-plan0 band-fits0 layer-stride total-bytes gen)
              :upload-fn mx-vk-upload-region :hash-fn mx-bytes-hash :pitch-band-hash-fn mx-pitch-band-hash
              :row-bytes-fn mx-tex-row-bytes :block-rows-fn mx-tex-block-rows
              :mip-bh-fn isel:mxgfx-mip-bh :mip-bd-fn isel:mxgfx-mip-bd
              :bl-size-fn mx-bl-size :band-step-fn mx-band-step :bl-gobs-x-fn mx-bl-gobs-x
              :on-refuse refuse :on-made (progn (setq *mx-vk-tex-made* (+ *mx-vk-tex-made* 1)) (mx-vk-tex-bloom-sync) (mx-tex-bloom-add taddr total-bytes)))))))))

(defun mx-vk-texture (p ch u handle)
  "texture and sampler unit U of *MX-GFX* from HANDLE through channel CH's pools -> image, or 0"
  (declare (type present:present p) (type (unsigned-byte 32) ch u handle))
  (mx-vk-texture-at p ch u handle 0))

;;; ---- the draw's texture units (step 9g) ----------------------------------------------------------------------
;;; A module names its units by the handle words it reads (the translator's TEX-WORD, kept by the program cache:
;;; PROGS-UNIT, the word | the sample's flags << 16 | its dimension << 24). At the draw a unit's handle is word W
;;; of the stage's constant bank SET_BINDLESS_TEXTURE selects ([SCARLETNX] the handle at c[bank][4 offset];
;;; the bank of the 3D engine's method 0x982), the texture and sampler derived from it (MX-DERIVE-TEXTURE through
;;; the TIC and TSC pools), and the image made or found (MX-VK-TEXTURE). The views and samplers are kept here,
;;; by image and by the sampler's eight TSC words. A unit that cannot be made refuses the draw (reason 7): the
;;; module reads it. So does a texture of an integer format (reason 8: the modules sample floats), a depth
;;; compare of a texture that is not a depth format, a 3D sample of a 2D texture (or the reverse), and an array
;;; (the TIC's array types are not derived yet).

(declaim (type (simple-array (unsigned-byte 32) (4)) *mx-rt-wb-px*))
(defparameter *mx-rt-wb-px* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))

(defun mx-vk-view (p image format view-type swizzle aspect &optional (levels 1) (layers 1))
  "a view of IMAGE (LEVELS mip levels, LAYERS layers), kept or made -> its handle, 0 on failure"
  (declare (type present:present p) (type (unsigned-byte 32) image format view-type swizzle aspect levels layers))
  (present:present-tex-view p image format view-type swizzle aspect levels layers))

(defun mx-vk-sampler (p u &optional (int-p 0))
  "the sampler of unit U of *MX-GFX* (derived from *MX-TSC*), kept by its TSC words or made -> its handle;
   when INT-P is 1, forces nearest filtering, no anisotropy/compare, and non-float-border addressing for integer views"
  (declare (type present:present p) (type (unsigned-byte 32) u) (type (unsigned-byte 8) int-p))
  (let* ((gfx *mx-gfx*)
         (key (isel:mxgfx-tsc-sampler-key (gs texture u unnormalized) int-p *mx-tsc*))
         (found (present:present-tex-sampler-find key)))
    (declare (type (unsigned-byte 64) key found))
    (unless (= found 0) (return-from mx-vk-sampler found))
    (let ((s 0))
      (declare (type (unsigned-byte 64) s))
      (isel:mxgfx-with-clamped-sampler gfx u 1 int-p
        (setq s (present:present-tex-sampler-make p key gfx u)))
      s)))

(defun mx-vk-swizzle (code u)
  "the view's component mapping of unit U of *MX-GFX*: the header's sources over format CODE's channels"
  (declare (type (unsigned-byte 32) code u))
  (present:present-tex-swizzle code *mx-gfx* u 0))

(defun mx-vk-target-at (p address)
  "the render target image slot + 1 at guest ADDRESS, 0 for none"
  (declare (type present:present p) (type (unsigned-byte 64) address))
  (present:present-target-at p address))

(defun mx-vk-target-attached-p (p image)
  "true when IMAGE is an active colour or depth attachment of the current state in *MX-GFX*"
  (declare (type present:present p) (type (unsigned-byte 32) image) (ignorable p))
  (present:rtcache-attached-p *mx-gfx* image nil))

(defun mx-vk-corner-refusal (p u target)
  "why a corner of target TARGET (1-based) on unit U cannot be read in place -> +mx-corner-*+"
  (declare (type present:present p) (type (unsigned-byte 32) u target))
  (let* ((gfx *mx-gfx*)
         (rw (aref (present:pr-target-width p) (- target 1)))
         (rh (aref (present:pr-target-height p) (- target 1)))
         (tvkf (present:present-target-surface-format p target))
         (vkf (present:present-tex-format (gs texture u format))))
    (declare (type (unsigned-byte 32) rw rh tvkf vkf))
    (mx-corner-refusal gfx u rw rh
                       (and (/= tvkf 0) (= tvkf vkf) (present:present-format-float-p vkf))
                       *mx-tsc*)))

(defmacro mx-wb-hget (bits base off)
  (case bits
    (8 `(present:present-readback-get (+ ,base ,off) 1))
    (16 `(present:present-readback-get (+ ,base ,off) 2))
    (32 `(present:present-readback-get (+ ,base ,off) 4))
    (64 `(logior (present:present-readback-get (+ ,base ,off) 4)
                 (ash (present:present-readback-get (+ ,base ,off 4) 4) 32)))))

(defmacro mx-wb-gput (bits base off val)
  (case bits
    (8 `(isel:mxgfx-write8 (wrap 64 (+ ,base ,off)) ,val))
    (16 `(isel:mxgfx-write16 (wrap 64 (+ ,base ,off)) ,val))
    (32 `(isel:mxgfx-write32 (wrap 64 (+ ,base ,off)) ,val))
    (64 `(let ((v64 ,val))
           (isel:mxgfx-write32 (wrap 64 (+ ,base ,off)) (ldb (byte 32 0) v64))
           (isel:mxgfx-write32 (wrap 64 (+ ,base ,off 4)) (ldb (byte 32 32) v64))))))

(defun mx-vk-writeback-pixel (fmt src dst bpp host-bpp transform)
  "write one pixel from host write-back buffer offset SRC to guest VA DST"
  (declare (type (unsigned-byte 32) fmt src bpp host-bpp transform) (type (unsigned-byte 64) dst))
  (if (and (= host-bpp bpp) (/= transform 1))
      (isel:mxgfx-wb-color-texel host-bpp transform present:present-readback-get dst src)
      (let ((px *mx-rt-wb-px*))
        (declare (ignorable px))
        (macrolet ((rd (bits off) `(mx-wb-hget ,bits src ,off))
                   (wr (bits off val) `(mx-wb-gput ,bits dst ,off ,val))
                   (put (k val) `(setf (aref px ,k) ,val))
                   (get (k) `(aref px ,k)))
          (present:present-unpack-color fmt rd wr put get))))
  nil)

(defun mx-vk-writeback-depth-slot (p rc slot)
  "write back dirty depth/stencil render target SLOT from Vulkan back into guest RAM in tiles"
  (declare (type present:present p) (type present:rtcache rc) (type (unsigned-byte 32) slot))
  (present:with-rtcache-slot (rc slot img gva w h fmt vkf layout pitch tile bh bd linear-p)
    (multiple-value-bind (zcode d-hbpp s-hbpp) (isel:mxgfx-depth-wb-info fmt)
      (let* ((bpp (isel:mxgfx-texfmt-bytes fmt))
             (wb (isel:mxgfx-surface-row-bytes w pitch linear-p bpp))
             (px-bytes (+ d-hbpp s-hbpp))
             (d32f (present:present-format-d32fs8-p vkf)))
        (declare (type (unsigned-byte 32) zcode d-hbpp s-hbpp bpp wb px-bytes))
        (when (and (mx-vk-valid-va-p gva) (/= vkf 0) (/= bpp 0) (/= px-bytes 0))
          (cond
            ((and (= zcode #x13) (= d-hbpp 2) (= s-hbpp 0))
             (let ((tile-w (present:present-read-tile-w w h 2))
                   (tile-h (present:present-read-tile-h w h 2))
                   (ty 0))
               (declare (type (unsigned-byte 32) tile-w tile-h ty))
               (loop while (< ty h) do
                 (let ((th (min tile-h (- h ty))) (tx 0))
                   (declare (type (unsigned-byte 32) th tx))
                   (loop while (< tx w) do
                     (let ((tw (min tile-w (- w tx))))
                       (declare (type (unsigned-byte 32) tw))
                       (when (= (present:present-read-depth-stencil-rect p img tx ty tw th 2 0 0) 0)
                         (mx-do-copy-u16-tile (tx ty tw th h gva wb bh bd linear-p 0)
                                              present:present-readback-get
                                              present:present-wb-to-wmem))
                       (setq tx (+ tx tw))))
                   (setq ty (+ ty th))))))
            ((and (= zcode #x0A) (= d-hbpp 4) (= s-hbpp 0))
             (let ((tile-w (present:present-read-tile-w w h 4))
                   (tile-h (present:present-read-tile-h w h 4))
                   (ty 0))
               (declare (type (unsigned-byte 32) tile-w tile-h ty))
               (loop while (< ty h) do
                 (let ((th (min tile-h (- h ty))) (tx 0))
                   (declare (type (unsigned-byte 32) th tx))
                   (loop while (< tx w) do
                     (let ((tw (min tile-w (- w tx))))
                       (declare (type (unsigned-byte 32) tw))
                       (when (= (present:present-read-depth-stencil-rect p img tx ty tw th 4 0 0) 0)
                         (mx-do-copy-u32-tile (tx ty tw th h gva wb bh bd linear-p 0)
                                              present:present-readback-get
                                              present:present-wb-to-wmem))
                       (setq tx (+ tx tw))))
                   (setq ty (+ ty th))))))
            (t
             (let ((tile-w (present:present-read-tile-w w h px-bytes))
                   (tile-h (present:present-read-tile-h w h px-bytes))
                   (cs-off 0))
               (declare (type (unsigned-byte 32) tile-w tile-h cs-off))
               (macrolet ((noop () nil)
                          (read-ds (im x y cw ch off pb asp)
                            (declare (ignore off pb asp))
                            `(progn
                               (setq cs-off (if (> d-hbpp 0) (logand (+ (* ,cw ,ch d-hbpp) 15) (lognot 15)) 0))
                               (present:present-read-depth-stencil-rect p ,im ,x ,y ,cw ,ch d-hbpp cs-off s-hbpp))))
                 (isel:mxgfx-do-wb-pixels (tile-w tile-h img w h px-bytes 0 gva bpp wb bh bd linear-p dst idx
                                           noop read-ds noop noop)
                   (when (> d-hbpp 0)
                     (isel:mxgfx-wb-depth-texel zcode dst (present:present-readback-get (* d-hbpp idx) d-hbpp) d32f))
                   (when (> s-hbpp 0)
                     (isel:mxgfx-wb-stencil-texel zcode dst (present:present-readback-get (+ cs-off idx) 1))))))))
          (let ((span (aref (present:rtc-span-bytes rc) slot)))
            (declare (type (unsigned-byte 64) span))
            (present:texcache-mark-dirty-range gva span gmmu-translate)
            (present:present-stage-invalidate-range gva span)
            (present:present-cbuf-invalidate-range gva span)))))
    (present:rtcache-finish-writeback slot gva nil))
  nil)

(defun mx-vk-copy-u32-tile (tx ty tw th h gva wb bh bd linear-p wb-base)
  "copy a TW x TH 4-bpp identity-transform rectangle at (TX, TY) from writeback offset WB-BASE into guest RAM"
  (declare (type (unsigned-byte 32) tx ty tw th h wb bh bd linear-p wb-base)
           (type (unsigned-byte 64) gva))
  (mx-do-copy-u32-tile (tx ty tw th h gva wb bh bd linear-p wb-base)
                       present:present-readback-get present:present-wb-to-wmem)
  nil)

(defun mx-vk-writeback-u16-fast (p img w h gva wb bh bd linear-p)
  "fast path for 2-bpp identity-transform colour writeback: bulk 16-byte GOB copy with cached GMMU page"
  (declare (type present:present p) (type (unsigned-byte 32) img w h wb bh bd linear-p)
           (type (unsigned-byte 64) gva))
  (let ((tile-w (present:present-read-tile-w w h 2))
        (tile-h (present:present-read-tile-h w h 2))
        (ty 0))
    (declare (type (unsigned-byte 32) tile-w tile-h ty))
    (loop while (< ty h) do
      (let ((th (min tile-h (- h ty))) (tx 0))
        (declare (type (unsigned-byte 32) th tx))
        (loop while (< tx w) do
          (let ((tw (min tile-w (- w tx))))
            (declare (type (unsigned-byte 32) tw))
            (when (= (present:present-read-rect p img tx ty tw th 0 2 0) 0)
              (mx-do-copy-u16-tile (tx ty tw th h gva wb bh bd linear-p 0)
                                   present:present-readback-get present:present-wb-to-wmem))
            (setq tx (+ tx tw))))
        (setq ty (+ ty th)))))
  nil)

(defun mx-vk-writeback-u32-fast (p img w h gva wb bh bd linear-p)
  "fast path for 4-bpp identity-transform colour writeback: hoists row block-linear offset and caches GMMU page"
  (declare (type present:present p) (type (unsigned-byte 32) img w h wb bh bd linear-p)
           (type (unsigned-byte 64) gva))
  (let ((tile-w (present:present-read-tile-w w h 4))
        (tile-h (present:present-read-tile-h w h 4))
        (ty 0))
    (declare (type (unsigned-byte 32) tile-w tile-h ty))
    (loop while (< ty h) do
      (let ((th (min tile-h (- h ty))) (tx 0))
        (declare (type (unsigned-byte 32) th tx))
        (loop while (< tx w) do
          (let ((tw (min tile-w (- w tx))))
            (declare (type (unsigned-byte 32) tw))
            (when (= (present:present-read-rect p img tx ty tw th 0 4 0) 0)
              (mx-vk-copy-u32-tile tx ty tw th h gva wb bh bd linear-p 0))
            (setq tx (+ tx tw))))
        (setq ty (+ ty th)))))
  nil)

(defun mx-vk-writeback-slot (p slot)
  "copy dirty render target SLOT back into guest RAM (linear or block linear), tiling through PRESENT-READ-RECT"
  (declare (type present:present p) (type (unsigned-byte 32) slot))
  (let ((rc present:*rtcache*))
    (when (/= (aref (present:rtc-depth-p rc) slot) 0)
      (return-from mx-vk-writeback-slot (mx-vk-writeback-depth-slot p rc slot)))
    (present:with-rtcache-slot (rc slot img gva w h fmt vkf layout pitch tile bh bd linear-p)
      (let* ((bpp (isel:mxgfx-texfmt-bytes fmt))
             (host-bpp (present:present-tex-host-bytes fmt))
             (transform (present:present-tex-host-transform fmt))
             (wb (isel:mxgfx-surface-row-bytes w pitch linear-p bpp)))
        (declare (type (unsigned-byte 32) bpp host-bpp transform wb))
        (when (and (mx-vk-valid-va-p gva) (/= bpp 0) (/= host-bpp 0))
          (cond
            ((and (= bpp 4) (= host-bpp 4) (= transform 0))
             (mx-vk-writeback-u32-fast p img w h gva wb bh bd linear-p))
            ((and (= bpp 2) (= host-bpp 2) (= transform 0))
             (mx-vk-writeback-u16-fast p img w h gva wb bh bd linear-p))
            (t
             (let ((tile-w (present:present-read-tile-w w h host-bpp))
                   (tile-h (present:present-read-tile-h w h host-bpp)))
               (declare (type (unsigned-byte 32) tile-w tile-h))
               (macrolet ((noop () nil)
                          (read-c (im x y cw ch off pb asp)
                            (declare (ignore off pb asp))
                            `(present:present-read-rect p ,im ,x ,y ,cw ,ch 0 host-bpp 0)))
                 (isel:mxgfx-do-wb-pixels (tile-w tile-h img w h host-bpp 0 gva bpp wb bh bd linear-p dst idx
                                           noop read-c noop noop)
                   (mx-vk-writeback-pixel fmt (* host-bpp idx) dst bpp host-bpp transform))))))
          (let ((span (aref (present:rtc-span-bytes rc) slot)))
            (declare (type (unsigned-byte 64) span))
            (present:texcache-mark-dirty-range gva span gmmu-translate)
            (present:present-stage-invalidate-range gva span)
            (present:present-cbuf-invalidate-range gva span))))
      (present:rtcache-finish-writeback slot gva nil)))
  nil)

(defun mx-vk-sync-targets (p gva bytes &optional (force 1))
  "write back dirty render targets overlapping [GVA, GVA + BYTES) (all if BYTES = 0); batches fitting color targets into one fence wait"
  (declare (type present:present p) (type (unsigned-byte 64) gva bytes) (type (unsigned-byte 8) force))
  (mx-sync-targets-batched p gva bytes force rc slot gva-s span
    (let* ((fmt (aref (present:rtc-guest-fmt rc) slot))
           (bpp (isel:mxgfx-texfmt-bytes fmt))
           (hbpp (present:present-tex-host-bytes fmt))
           (xfm (present:present-tex-host-transform fmt)))
      (values (mx-wb-color-batch-bytes rc slot bpp hbpp xfm) bpp hbpp xfm))
    mx-vk-writeback-slot
    present:present-readback-get
    (progn
      (present:texcache-mark-dirty-range gva-s span gmmu-translate)
      (present:present-stage-invalidate-range gva-s span)
      (present:present-cbuf-invalidate-range gva-s span)
      (present:rtcache-finish-writeback slot gva-s nil))
    fmt bpp hbpp xfm dst src
    (mx-vk-writeback-pixel fmt src dst bpp hbpp xfm)
    present:present-wb-to-wmem)
  nil)

(defun mx-vk-note-target-writes (p clear)
  "bump write generation and record layout/span of every active attachment image in present:*rtcache*: after a clear (CLEAR 1),
   which writes the depth target whatever the depth test's state says, or a draw (0)"
  (declare (type present:present p) (type (unsigned-byte 1) clear))
  (multiple-value-bind (active written) (gfx-depth-state-info *mx-gfx*)
    (declare (ignore active))
    (when (= clear 1) (setq written (/= (logand (gfx-ref *mx-gfx* clear aspects) 6) 0)))
    (present:present-note-target-writes p *mx-gfx* mx-vk-valid-va-p isel:mxgfx-texfmt-bytes isel:mxgfx-target-span written))
  (let* ((gfx *mx-gfx*)
         (pw (gfx-ref gfx pass width))
         (ph (gfx-ref gfx pass height)))
    (declare (type (unsigned-byte 32) pw ph))
    (when (and (> pw 0) (> ph 0))
      (dotimes (c (min 8 (gs color-target count)))
        (let ((addr (gfx-ref gfx attachment c address))
              (fmt (gs color-target c format)))
          (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) fmt))
          (when (and (/= addr 0) (/= fmt 0) (mx-vk-valid-va-p addr))
            (let ((bpp (isel:mxgfx-texfmt-bytes fmt)))
              (declare (type (unsigned-byte 32) bpp))
              (when (/= bpp 0)
                (let ((span (isel:mxgfx-target-span pw ph (gfx-ref gfx attachment c pitch)
                                                    (gfx-ref gfx attachment c layout)
                                                    (gfx-ref gfx attachment c tile-mode) bpp)))
                  (declare (type (unsigned-byte 64) span))
                  (mx-rt-bloom-note c addr span)))))))
      (let ((daddr (gs depth-attachment address))
            (dfmt (gs depth-target format)))
        (declare (type (unsigned-byte 64) daddr) (type (unsigned-byte 32) dfmt))
        (when (and (/= daddr 0) (/= dfmt 0) (mx-vk-valid-va-p daddr))
          (let ((dbpp (isel:mxgfx-texfmt-bytes dfmt)))
            (declare (type (unsigned-byte 32) dbpp))
            (when (/= dbpp 0)
              (let ((dspan (isel:mxgfx-target-span pw ph (gs depth-attachment pitch)
                                                   (gs depth-attachment layout)
                                                   (gs depth-attachment tile-mode) dbpp)))
                (declare (type (unsigned-byte 64) dspan))
                (mx-rt-bloom-note 8 daddr dspan))))))))
  nil)

(defun mx-vk-target-crop (p rt-image w h vkf comps)
  "a W x H crop image of render target RT-IMAGE (refreshed if RT-IMAGE was written since) -> crop image, or 0"
  (declare (type present:present p) (type (unsigned-byte 32) rt-image w h vkf comps))
  (present:present-target-crop p rt-image w h vkf (mx-tex-bytes comps)))

(defun mx-unit-handle (ch stage entry u word)
  "Texture/sampler handle for unit U of program ENTRY (STAGE) from bindless tag or bound handle WORD."
  (declare (type (unsigned-byte 32) ch entry u word) (type (unsigned-byte 8) stage))
  (isel:mxgfx-unit-handle *mx-gfx* ch stage (present::progs-unit-bindless entry u) word))

(defun mx-vk-prepare-draw (p ch e0 capable)
  "before mx-vk-data: determine eligible FS corner slots -> mask, and refresh any needed target crop copies.
   Units 0 to 15 have a corner slot in the program's key and the data block; a corner on 16 to 19 is always a copy"
  (declare (type present:present p) (type (unsigned-byte 32) ch e0 capable))
  (let ((mask 0) (gfx *mx-gfx*))
    (declare (type (unsigned-byte 32) mask))
    (dotimes (u 20)
      (let ((word (present::progs-unit e0 u)))
        (declare (type (unsigned-byte 32) word))
        (when (and (/= word #xFFFFFFFF)
                   (= (isel:mxgfx-sync-texture ch gfx u (mx-unit-handle ch (gfx-code shade-stage fragment) e0 u word)) 1))
          (let ((target (mx-vk-target-at p (gs texture u address))))
            (declare (type (unsigned-byte 32) target))
            (unless (= target 0)
              (let* ((rt-image (aref (present:pr-target-image p) (- target 1)))
                     (rw (aref (present:pr-target-width p) (- target 1)))
                     (rh (aref (present:pr-target-height p) (- target 1)))
                     (w (gs texture u width)) (h (gs texture u height))
                     (code (gs texture u format))
                     (comps (logand (mx-texfmt-gpu code) #x7F))
                     (vkf (present:present-tex-format code))
                     (tvkf (present:present-target-surface-format p target))
                     (alias-vkf (if (and (or (= comps #x0D) (= comps #x0E))
                                         (present:present-format-d24s8-p tvkf))
                                    tvkf vkf))
                     (tok (and (= (gs texture u kind) (gfx-code texture-kind d2)) (= (gs texture u depth) 1)
                               (= (gs texture u levels) 1) (/= tvkf 0) (= tvkf alias-vkf) (<= w rw) (<= h rh)))
                     (sub (and tok (or (/= w rw) (/= h rh))))
                     (fb (mx-vk-target-attached-p p rt-image)))
                (declare (type (unsigned-byte 32) rt-image rw rh w h code comps vkf tvkf alias-vkf))
                (when tok
                  (if (and (< u 16) (logbitp u capable) sub (not fb) (= (mx-vk-corner-refusal p u target) (+mx-corner-ok+)))
                      (setq mask (logior mask (ash 1 u)))
                      (when (or sub fb)
                        (mx-vk-target-crop p rt-image w h alias-vkf comps))))))))))
    mask))

(defun mx-vk-resolve-tex-format (p code comps taddr image srgb-flag)
  "Resolve Vulkan format for guest texture CODE / COMPS at TADDR / IMAGE with SRGB-FLAG -> (values vkf depth has-stencil)."
  (declare (type present:present p) (type (unsigned-byte 32) code comps image)
           (type (unsigned-byte 64) taddr) (type (unsigned-byte 8) srgb-flag))
  (present:present-resolve-tex-format p code taddr image srgb-flag (if (or (= comps #x0D) (= comps #x0E)) 1 0)))

(defun mx-vk-unit-bind (p u image arrayed)
  "make the view and sampler of unit U and give them to the presenter's units (PRESENT-TEX-SET-UNIT) -> T on success"
  (declare (type present:present p) (type (unsigned-byte 32) u image) (type (unsigned-byte 8) arrayed))
  (let* ((gfx *mx-gfx*)
         (code (gs texture u format))
         (comps (logand (mx-texfmt-gpu code) #x7F)))
    (multiple-value-bind (vkf depth has-stencil)
        (mx-vk-resolve-tex-format p code comps (gs texture u address) image (gs texture u srgb))
      (let* ((reads-stencil (and depth has-stencil (isel:mxgfx-reads-stencil-p gfx u comps)))
             (int-p (if (or reads-stencil (/= (present:present-format-numeric-kind vkf) 0)) 1 0))
             (aspect (present:present-tex-aspect (if depth 1 0) (if reads-stencil 1 0)))
             (swizzle (if depth
                          (isel:mxgfx-map-swizzle gfx u s gfx-pack4
                            (isel:mxgfx-depth-swizzle-component s (isel:mxgfx-stencil-component comps) reads-stencil
                                                                (gfx-code component-swizzle r)))
                          (mx-vk-swizzle code u)))
             (kind (gs texture u kind))
             (is-cube (gfx-texture-cube-p kind))
             (d3 (gfx-texture-3d-p kind))
             (is-2d (and (not d3) (not is-cube) (not (gfx-texture-cube-array-p kind))))
             (bl (= (gs texture u layout) (gfx-code texture-layout block-linear)))
             (eff-levels (if bl
                             (gfx-tex-levels (gs texture u width) (gs texture u height)
                                             (if d3 (gs texture u depth) 1) nil (gs texture u levels))
                             1))
             (layers (if (and is-2d (= arrayed 0)) 1 (isel:mxgfx-tex-layers d3 is-cube (gs texture u layers))))
             (view-kind (if is-2d
                            (if (/= arrayed 0) (gfx-code texture-kind d2-array) (gfx-code texture-kind d2))
                            kind))
             (view-type (present:present-tex-view-type view-kind))
             (view (mx-vk-view p image vkf view-type swizzle aspect eff-levels layers))
             (sampler (mx-vk-sampler p u int-p)))
        (declare (type (unsigned-byte 8) int-p kind view-kind)
                 (type (unsigned-byte 32) code comps vkf aspect swizzle eff-levels layers view-type)
                 (type (unsigned-byte 64) view sampler))
        (if (or (= view 0) (= sampler 0))
            nil
            (progn
              (present:present-tex-set-unit u view sampler)
              t))))))

(defun mx-vk-unit-numeric-kind (p ch stage entry u word)
  "numeric kind of unit U's texture view without modifying *MX-GFX*: 0 float/norm/depth, 1 UINT/stencil, 2 SINT"
  (declare (type present:present p) (type (unsigned-byte 32) ch entry u word) (type (unsigned-byte 8) stage))
  (let* ((tic (logand (mx-unit-handle ch stage entry u word) #xFFFFF))
         (tkey (logior tic (ash ch 20)))
         (mframe (present:texcache-submit-epoch (wrap 32 (present:pr-frames p)) *mx-jobs*))
         (cached (present:present-tkind-lookup tkey mframe)))
    (declare (type (unsigned-byte 32) tic tkey mframe cached))
    (when (/= cached 255) (return-from mx-vk-unit-numeric-kind cached))
    (multiple-value-bind (ok code comps taddr swz-r) (mx-tic-peek ch tic *mx-tic*)
      (declare (type (unsigned-byte 32) code comps swz-r) (type (unsigned-byte 64) taddr))
      (if (or (not ok) (= code 0))
          0
          (multiple-value-bind (vkf depth has-stencil) (mx-vk-resolve-tex-format p code comps taddr 0 0)
            (declare (type (unsigned-byte 32) vkf))
            (let* ((sc (isel:mxgfx-stencil-component comps))
                   (res (if (and depth has-stencil (/= sc 0) (= swz-r sc))
                            1
                            (present:present-format-numeric-kind vkf))))
              (declare (type (unsigned-byte 32) sc res))
              (when (= (present:present-target-at p taddr) 0)
                (present:present-tkind-store tkey mframe res))
              res))))))

(defun mx-vk-stage-tex-key (p ch stage entry)
  "bitmask of texture numeric kinds for STAGE's active units in ENTRY (2 bits each at bits 32..63)"
  (declare (type present:present p) (type (unsigned-byte 32) ch entry) (type (unsigned-byte 8) stage))
  (mx-pack-stage-tex-key (stage u word (present::progs-unit entry u) 32 mx-vk-stage-unit-range)
    (mx-vk-unit-numeric-kind p ch stage entry u word)))

(defun mx-vk-unit (p ch stage entry u word)
  "unit U for the module's WORD (PROGS-UNIT's) of program ENTRY (STAGE): its view, sampler and layout in
   *MX-VK-UNITS* -> 0, or the draw's reason (7)"
  (declare (type present:present p) (type (unsigned-byte 32) ch entry u word) (type (unsigned-byte 8) stage))
  (let* ((gfx *mx-gfx*) (flags (ldb (byte 8 16) word)) (dim (ldb (byte 8 24) word))
         (shadow (logtest flags +shade-sample-shadow+))
         (arrayed (logtest flags +shade-sample-array+))
         (corner (if (and (= stage (gfx-code shade-stage fragment)) (< u 16) (logbitp u *mx-vk-fs-corner*)) 1 0))
         (handle (mx-unit-handle ch stage entry u word))
         (mtag (logior flags (ash dim 8) (ash ch 16) (ash corner 24)
                       (if (= stage (gfx-code shade-stage compute)) (ash 1 25) 0)))
         (mframe (present:texcache-submit-epoch (wrap 32 (present:pr-frames p)) *mx-jobs*)))
    (declare (type (unsigned-byte 32) flags dim corner handle mtag mframe))
    (multiple-value-bind (mhit mview msmp) (present:present-tmemo-lookup handle mtag mframe)
      (declare (type (unsigned-byte 8) mhit) (type (unsigned-byte 64) mview msmp))
      (when (= mhit 1)
        (present:present-tex-set-unit u mview msmp)
        (return-from mx-vk-unit 0)))
    (when (= corner 0)
      (multiple-value-bind (rhit rview rsmp) (present:present-rt-tmemo-lookup handle mtag mframe)
        (declare (type (unsigned-byte 8) rhit) (type (unsigned-byte 64) rview rsmp))
        (when (= rhit 1)
          (present:present-tex-set-unit u rview rsmp)
          (return-from mx-vk-unit 0))))
    (let ((image (mx-vk-texture-at p ch u handle corner)))
      (declare (type (unsigned-byte 32) image))
      (when (= image 0) (return-from mx-vk-unit 7))
      (let* ((code (gs texture u format))
             (comps (logand (mx-texfmt-gpu code) #x7F))
             (target (mx-vk-target-at p (gs texture u address))))
        (multiple-value-bind (vkf depth has-stencil)
            (mx-vk-resolve-tex-format p code comps (gs texture u address) image (gs texture u srgb))
          (declare (type (unsigned-byte 32) code comps target vkf))
          (let* ((reads-st (and depth has-stencil (isel:mxgfx-reads-stencil-p gfx u comps)))
                 (int-p (if (or reads-st (/= (present:present-format-numeric-kind vkf) 0)) 1 0))
                 (srgb-p (or (/= (gs texture u srgb) 0) (present:present-format-is-srgb-p vkf)))
                 (kind (gs texture u kind))
                 (d3 (gfx-texture-3d-p kind))
                 (is-cube (or (gfx-texture-cube-p kind) (gfx-texture-cube-array-p kind)))
                 (is-array (or (gfx-texture-d2-array-p kind) (gfx-texture-cube-array-p kind))))
            (declare (type (unsigned-byte 8) int-p kind))
            (cond ((or (and shadow (or (/= int-p 0) srgb-p (not (present:present-format-compare-p vkf))))
                       (not (isel:mxgfx-unit-dim-ok-p d3 is-cube is-array dim arrayed)))
                   7)
                  (t
                   (unless (= target 0)
                     (let ((rt-image (aref (present:pr-target-image p) (- target 1)))
                           (rw (aref (present:pr-target-width p) (- target 1)))
                           (rh (aref (present:pr-target-height p) (- target 1)))
                           (w (gs texture u width)) (h (gs texture u height)))
                       (declare (type (unsigned-byte 32) rt-image rw rh w h))
                       (cond
                         ((= image rt-image)
                          (present:present-sample-image p rt-image)
                          (when (= corner 1)
                            (present:present-corner-put *mx-vk-data-at* u w h rw rh)
                            (setq *mx-vk-corner-in-place* (+ *mx-vk-corner-in-place* 1))))
                         ((and (<= w rw) (<= h rh) (or (/= w rw) (/= h rh)))
                          (setq *mx-vk-corner-copy* (+ *mx-vk-corner-copy* 1))
                          (let ((capable (present::progs-corner (aref *mx-vk-entry* 1))))
                            (when (and (= stage (gfx-code shade-stage fragment)) (< u 16) (logbitp u capable)
                                       (not (mx-vk-target-attached-p p rt-image)))
                              (let ((why (mx-vk-corner-refusal p u target)))
                                (setf (aref *mx-vk-corner-why* why) (+ (aref *mx-vk-corner-why* why) 1)))))))))
                   (if (mx-vk-unit-bind p u image (if arrayed 1 0))
                       (progn
                         (let ((vkc present::*present-vkcache*))
                           (if (and (= target 0) (= *mx-tex-apart* 1)
                                    (not (present:present-has-target-image-p p image)))
                               (present:present-tmemo-store handle mtag mframe
                                 (aref (present::vkc-views vkc) u)
                                 (aref (present::vkc-samplers vkc) u))
                               (let ((chk-img (if (/= target 0)
                                                  (aref (present:pr-target-image p) (- target 1))
                                                  image)))
                                 (declare (type (unsigned-byte 32) chk-img))
                                 (when (and (= corner 0)
                                            (= present:*texcache-rt-ov-attached* 0)
                                            (not (mx-vk-target-attached-p p chk-img)))
                                   (present:present-rt-tmemo-store handle mtag mframe
                                     (aref (present::vkc-views vkc) u)
                                     (aref (present::vkc-samplers vkc) u))))))
                         0)
                       7)))))))))

(declaim (type (unsigned-byte 64) *mx-vk-tex-part-hits* *mx-vk-tex-part-misses*
               *mx-vk-cont-vtex-kept* *mx-vk-cont-vtex-miss*)
         (type (simple-array (unsigned-byte 64) (5)) *mx-vk-tex-part-why*))
(defparameter *mx-vk-tex-part-hits* 0)
(defparameter *mx-vk-tex-part-misses* 0)
(defparameter *mx-vk-tex-part-why* (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-vk-cont-vtex-kept* 0)
(defparameter *mx-vk-cont-vtex-miss* 0)

(defun mx-vk-stage-unit-key (p ch stage entry)
  "key of STAGE's active texture units for program cache ENTRY ([SCARLETNX] PR #3173 TexPart / cont_vtex):
   0 when uncacheable, 1 when STAGE reads no unit, else >= 2"
  (declare (type present:present p) (type (unsigned-byte 32) ch entry) (type (unsigned-byte 8) stage))
  (flet ((target-p (taddr)
           (declare (type (unsigned-byte 64) taddr))
           (/= (mx-vk-target-at p taddr) 0)))
    (mx-stage-unit-key *mx-gfx* ch stage entry *mx-vk-fs-corner*
                       present::progs-unit present::progs-unit-bindless
                       isel:mxgfx-unit-handle target-p *mx-tic* *mx-tsc*)))

(defun mx-vk-unit-storage-view (p ch stage entry s w sdim)
  "Resolve storage-image slot S (progs-unit word W) for STAGE -> (values img target-p view), or (values 0 0 0)."
  (declare (type present:present p) (type (unsigned-byte 32) ch entry s w sdim) (type (unsigned-byte 8) stage))
  (let* ((pc (if present::*vkgfx* (present::vgx-pc present::*vkgfx*) present::*present-vk-cs-pc*))
         (gfx *mx-gfx*)
         (th (if (= w #xFFFFFFFF) 0 (mx-unit-handle ch stage entry s w)))
         (img (if (= w #xFFFFFFFF) 0 (mx-vk-texture-at p ch s th 0))))
    (declare (type (unsigned-byte 32) th img))
    (when (= img 0) (return-from mx-vk-unit-storage-view (values 0 0 0)))
    (let* ((code-f (gs texture s format))
           (comps (logand (mx-texfmt-gpu code-f) #x7F))
           (tgt (mx-vk-target-at p (gs texture s address)))
           (tgt-match (and (/= tgt 0) (= img (aref (present:pr-target-image p) (- tgt 1)))))
           (kind (gs texture s kind))
           (dim (cond ((or (= kind (gfx-code texture-kind d2)) (= kind (gfx-code texture-kind d2-shadow))) 3)
                      ((or (= kind (gfx-code texture-kind d2-array)) (= kind (gfx-code texture-kind d2-array-shadow))) 4)
                      ((= kind (gfx-code texture-kind d3)) 5)
                      (t 0)))
           (bad-dim (or (= dim 0) (/= dim sdim) (and (= dim 5) (/= tgt 0)) (and (/= tgt 0) (not tgt-match))))
           (layers (if (= dim 4) (max 1 (gs texture s layers)) 1))
           (vtype (cond ((= dim 5) (isa.vk:vk-value isa.vk::VK_IMAGE_VIEW_TYPE_3D))
                        ((= dim 4) (isa.vk:vk-value isa.vk::VK_IMAGE_VIEW_TYPE_2D_ARRAY))
                        (t (isa.vk:vk-value isa.vk::VK_IMAGE_VIEW_TYPE_2D)))))
      (declare (type (unsigned-byte 32) code-f comps tgt dim layers vtype) (type (unsigned-byte 8) kind))
      (multiple-value-bind (vkf depth has-st)
          (mx-vk-resolve-tex-format p code-f comps (gs texture s address) img (gs texture s srgb))
        (declare (ignore has-st) (type (unsigned-byte 32) vkf))
        (let ((vw (if (or depth bad-dim) 0 (present:pair-storage-image-view pc p img vkf vtype layers))))
          (declare (type (unsigned-byte 64) vw))
          (if (= vw 0) (values 0 0 0) (values img (if tgt-match 1 0) vw)))))))

(defun mx-vk-units (p ch)
  "the units the draw's two modules sample (*MX-VK-ENTRY*'s), made and bound at set 0 -> 0, or the draw's reason"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (let* ((gfx *mx-gfx*)
         (raw-cn (gfx-ref gfx color-target count))
         (cn (min 4 raw-cn))
         (daddr (if (gfx-depth-state-info gfx) (gfx-ref gfx depth-attachment address) 0))
         (same (if (and (= (present::pr-pass-open p) 1)
                        (<= raw-cn 4)
                        (= (present::pr-pass-count p) cn)
                        (= (present::pr-pass-daddr p) daddr))
                   1 0)))
    (declare (type (unsigned-byte 32) raw-cn cn) (type (unsigned-byte 64) daddr) (type (unsigned-byte 8) same))
    (when (= same 1)
      (dotimes (i cn)
        (when (/= (aref (present::pr-pass-caddr p) i) (gfx-ref gfx attachment i address))
          (setq same 0)
          (return))))
    (when (= same 0)
      (present:present-rt-tmemo-invalidate)))
  (let* ((e0 (aref *mx-vk-entry* 0)) (e1 (aref *mx-vk-entry* 1))
         (k0 (mx-vk-stage-unit-key p ch (gfx-code shade-stage vertex) e0))
         (k1 (mx-vk-stage-unit-key p ch (gfx-code shade-stage fragment) e1))
         (sgen (present:texcache-sync-gen (present:pr-uploads p) *mx-jobs* *mx-now*)))
    (declare (type (unsigned-byte 32) e0 e1) (type (unsigned-byte 64) k0 k1 sgen))
    (let ((fs-su (ldb (byte 8 26) (aref *mx-vk-mask* 1)))
          (fs-tu (ldb (byte 8 18) (aref *mx-vk-mask* 1))))
      (declare (type (unsigned-byte 32) fs-su fs-tu))
      (flet ((one-unit (stage entry u word)
               (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 32) entry u word))
               (if (and (= stage (gfx-code shade-stage fragment)) (< u 8)
                        (logbitp u fs-su) (not (logbitp u fs-tu)))
                   0
                   (mx-vk-unit p ch stage entry u word))))
        (let ((why (present:present-texpart-resolve
                     (p *mx-gfx* e0 e1 k0 k1 sgen *mx-vk-tex-part-hits* *mx-vk-tex-part-misses*
                        *mx-vk-tex-part-why* *mx-vk-cont-vtex-kept* *mx-vk-cont-vtex-miss*)
                     :unit-fn one-unit)))
          (declare (type (unsigned-byte 32) why))
          (when (/= why 0) (return-from mx-vk-units why))
          ;; Stage any TCS/TES texture units (units 16..19); refuse on binding collision with VS/FS/other tess stage.
          (let ((e2 (aref *mx-vk-entry* 2)) (e3 (aref *mx-vk-entry* 3)) (none (present::+progs-entries+))
                (has-fs (and (< e1 (present::+progs-entries+))
                             (/= (gfx-ref *mx-gfx* program (gfx-code shade-stage fragment) identity) 0))))
            (declare (type (unsigned-byte 32) e2 e3 none))
            (when (or (< e2 none) (< e3 none))
              (dotimes (u 4)
                (let* ((slot (+ 16 u))
                       (w0 (present::progs-unit e0 slot))
                       (w1 (if has-fs (present::progs-unit e1 slot) #xFFFFFFFF))
                       (w2 (if (< e2 none) (present::progs-unit e2 slot) #xFFFFFFFF))
                       (w3 (if (< e3 none) (present::progs-unit e3 slot) #xFFFFFFFF))
                       (nused (+ (if (/= w0 #xFFFFFFFF) 1 0) (if (/= w1 #xFFFFFFFF) 1 0)
                                 (if (/= w2 #xFFFFFFFF) 1 0) (if (/= w3 #xFFFFFFFF) 1 0))))
                  (declare (type (unsigned-byte 32) slot w0 w1 w2 w3 nused))
                  (when (> nused 1) (return-from mx-vk-units 7))
                  (when (/= w2 #xFFFFFFFF)
                    (let ((rw (mx-vk-unit p ch (gfx-code shade-stage tess-control) e2 slot w2)))
                      (declare (type (unsigned-byte 32) rw))
                      (when (/= rw 0) (return-from mx-vk-units rw))))
                  (when (/= w3 #xFFFFFFFF)
                    (let ((rw (mx-vk-unit p ch (gfx-code shade-stage tess-eval) e3 slot w3)))
                      (declare (type (unsigned-byte 32) rw))
                      (when (/= rw 0) (return-from mx-vk-units rw))))))))
          0)))))

(defun mx-vk-data (p)
  "the draw's data block: the table of the constant banks of *MX-GFX* (90 entries), the banks the programs read
   (*MX-VK-MASK*: VS group 0, TCS group 1, TES group 2, FS group 4), and any bound storage buffers when
   a stage executes global loads (bit 63 of *MX-VK-MASK*), staged and bound -> 1, 0 when there is no room"
  (declare (type present:present p))
  (let* ((m0 (aref *mx-vk-mask* 0))
         (m1 (aref *mx-vk-mask* 1))
         (m2 (aref *mx-vk-mask* 2))
         (m3 (aref *mx-vk-mask* 3))
         (vs-win (if (logbitp 63 m0) 1 0))
         (fs-win (if (logbitp 63 m1) 1 0))
         (tcs-win (if (logbitp 63 m2) 1 0))
         (tes-win (if (logbitp 63 m3) 1 0))
         (win-used (logior vs-win fs-win tcs-win tes-win)))
    (declare (type (unsigned-byte 64) m0 m1 m2 m3)
             (type (unsigned-byte 32) vs-win fs-win tcs-win tes-win win-used))
    (when (/= win-used 0)
      (present:present-win-reset)
      (when (= vs-win 1) (mx-collect-stage-ssbos (gfx-code shade-stage vertex) #x44 0 present:present-win-add))
      (when (= tcs-win 1) (mx-collect-stage-ssbos (gfx-code shade-stage tess-control) #x84 0 present:present-win-add))
      (when (= tes-win 1) (mx-collect-stage-ssbos (gfx-code shade-stage tess-eval) #xc4 0 present:present-win-add))
      (when (= fs-win 1) (mx-collect-stage-ssbos (gfx-code shade-stage fragment) #x144 0 present:present-win-add))
      (dotimes (k present::*present-win-count*)
        (let ((wa (aref present::*present-win-addr* k))
              (ws (aref present::*present-win-size* k)))
          (declare (type (unsigned-byte 64) wa ws))
          (let ((loc (present:gfx-win-wb-locate wa (wrap 32 (min ws (* 16 1024 1024))))))
            (declare (type (unsigned-byte 32) loc))
            (when (or (= loc #xFFFFFFFF) (/= (logand loc 3) 0))
              (mx-vk-sync-rt-before-read wa ws))))))
    (multiple-value-bind (ok at)
        (present:present-stage-cbufs p *mx-gfx* +gmmu-va-limit+ #x10000
                                     m0 m1 *mx-vk-fixed-data* *mx-vk-fs-corner* win-used m2 m3)
      (declare (type (unsigned-byte 8) ok) (type (unsigned-byte 32) at))
      (when (= ok 1) (setq *mx-vk-data-at* at))
      ok)))

;;; ---- multisample coverage, TIR, modulation, alpha-to-coverage, mixed depth ----------------------------------

(defun mx-vk-cov-draw (p ch vs fs)
  "extract Maxwell MSAA/TIR/coverage registers into present:*present-cov* and run present:present-cov-draw"
  (declare (type present:present p) (type (unsigned-byte 32) ch) (type (unsigned-byte 64) vs fs))
  (let* ((gfx *mx-gfx*)
         (ns (mx-raster-samples ch))
         (zt-ms (mx-depth-samples ch gfx))
         (tir (= (mxf :3d set-tir mode (reg-3d ch set-tir)) 1))
         (c2c (if (= (mxf :3d set-coverage-to-color enable (reg-3d ch set-coverage-to-color)) 1) 1 0))
         (cov-ct (mxf :3d set-coverage-to-color ct-select (reg-3d ch set-coverage-to-color)))
         (mod-mode (if tir (mxf :3d set-tir-modulation component-select (reg-3d ch set-tir-modulation)) 0))
         (mod-tab (if (and (/= mod-mode 0) (= (mxf :3d set-tir-modulation-function select (reg-3d ch set-tir-modulation-function)) 1)) 1 0))
         (aac (reg-3d ch set-anti-alias-alpha-control))
         (a2c (if (= (mxf :3d set-anti-alias-alpha-control alpha-to-coverage aac) 1) 1 0))
         (a2o (if (= (mxf :3d set-anti-alias-alpha-control alpha-to-one aac) 1) 1 0))
         (dith (if (/= (mxf :3d set-alpha-to-coverage-dither-control dither-footprint (reg-3d ch set-alpha-to-coverage-dither-control)) 0) 1 0))
         (all-mask (- (ash 1 ns) 1))
         (sm00 (logand (reg-3d ch set-sample-mask-x0-y0) all-mask))
         (sm10 (logand (reg-3d ch set-sample-mask-x1-y0) all-mask))
         (sm01 (logand (reg-3d ch set-sample-mask-x0-y1) all-mask))
         (sm11 (logand (reg-3d ch set-sample-mask-x1-y1) all-mask))
         (ru32-fmt (mx-color-texfmt (mxv :3d set-color-target-format v ru32)))
         (any-cw 0))
    (declare (type (unsigned-byte 32) ns zt-ms c2c cov-ct mod-mode mod-tab aac a2c a2o dith
                   all-mask sm00 sm10 sm01 sm11 ru32-fmt any-cw))
    (dotimes (i (min 4 (gs color-target count)))
      (when (and (/= (gs attachment i address) 0) (/= (gs color-target i format) 0)
                 (/= (gs blend i write-mask) 0))
        (setq any-cw 1)))
    (let ((pos-n (if (= any-cw 0) (max ns zt-ms) ns)))
      (declare (type (unsigned-byte 32) pos-n))
      (dotimes (s pos-n)
        (dotimes (q 4)
          (present:present-cov-set-sample-pos s q (mx-sample-pos-byte ch pos-n q s)))))
    (dotimes (w 4)
      (let ((tw (reg-3d ch set-tir-modulation-coefficient-table w)))
        (declare (type (unsigned-byte 32) tw))
        (dotimes (b 4)
          (let ((bv (min 128 (logand (ash tw (- (* 8 b))) #xFF))))
            (declare (type (unsigned-byte 32) bv))
            (present:present-cov-set-mod-coeff (+ (* 4 w) b) (/ (float bv 1.0) 128.0))))))
    (present:present-cov-draw p gfx vs fs ns zt-ms c2c cov-ct mod-mode mod-tab a2c a2o dith
                              sm00 sm10 sm01 sm11 ru32-fmt)))

(defun mx-vk-clear (p ch)
  "clear *MX-GFX*'s targets, replicating depth/stencil clears across per-sample depth images when MS depth is bound"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (let* ((gfx *mx-gfx*) (zt-ms (mx-depth-samples ch gfx)))
    (declare (type (unsigned-byte 32) zt-ms))
    (present:present-clear p gfx)
    (mx-vk-note-target-writes p 1)
    (present:present-cov-clear-ms-depth p gfx zt-ms))
  nil)

(defun mx-vk-high-units-ok-p (p ch ev ef)
  "1 unless the fragment program of entry EF samples a unit 16..19 that the draw cannot give it: the vertex program
   of entry EV samples the same binding, or the texture is an integer one (the unit kinds of the program key stop
   at 16, so the module reads floats)"
  (declare (type present:present p) (type (unsigned-byte 32) ch ev ef))
  (dotimes (k 4 1)
    (let* ((u (+ 16 k))
           (word (present::progs-unit ef u)))
      (declare (type (unsigned-byte 32) u word))
      (when (and (/= word #xFFFFFFFF)
                 (or (/= (present::progs-unit ev u) #xFFFFFFFF)
                     (/= (mx-vk-unit-numeric-kind p ch (gfx-code shade-stage fragment) ef u word) 0)))
        (return-from mx-vk-high-units-ok-p 0)))))

(defparameter *mx-vk-so-slots* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 16))
(defparameter *mx-vk-so-last-va* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 32) (4)) *mx-vk-so-slots*)
         (type (simple-array (unsigned-byte 64) (4)) *mx-vk-so-last-va*))

(defun mx-vk-so-prepare (p ch gfx)
  "Allocate/reuse stream-out buffers, apply *MX-XFB-RELOAD*, and stage binding-12 params -> 1 if active."
  (declare (type present:present p) (type (unsigned-byte 32) ch) (type gfx gfx))
  (setq present:*present-so-active* 0)
  (dotimes (b 4)
    (setf (aref present:*present-so-buf* b) 0 (aref *mx-vk-so-slots* b) +gfx-so-entries+))
  (when (= (gfx-ref gfx stream-out enable) 0)
    (return-from mx-vk-so-prepare 0))
  (let ((any 0) (reload (aref dev.gpu.nvgpu::*mx-xfb-reload* ch))
        (verts (the (unsigned-byte 64) (gfx-ref gfx draw count)))
        (first-v (if (= (gfx-ref gfx draw kind) (gfx-code draw-kind indexed))
                     (gfx-ref gfx draw vertex-offset)
                     (gfx-ref gfx draw first)))
        (first-inst (the (signed-byte 64) (gfx-ref gfx draw first-instance))))
    (declare (type (unsigned-byte 32) any reload) (type (unsigned-byte 64) verts)
             (type (signed-byte 32) first-v) (type (signed-byte 64) first-inst))
    (let ((pat (present:present-upload-block p 48)))
      (declare (type (unsigned-byte 32) pat))
      (when (= pat #xFFFFFFFF) (return-from mx-vk-so-prepare 0))
      (dotimes (b 4)
        (let ((va (gfx-ref gfx stream-out-buffer b address))
              (sz (gfx-ref gfx stream-out-buffer b size))
              (st (gfx-ref gfx stream-out-buffer b stride))
              (cc (gfx-ref gfx stream-out-buffer b comp-count))
              (base-word 0) (lim-word 0) (inst-word 0))
          (declare (type (unsigned-byte 64) va sz) (type (unsigned-byte 32) st cc base-word lim-word inst-word))
          (when (and (/= va 0) (> sz 0) (> st 0) (> cc 0))
            (let ((slot (gfx-so-alloc va sz)))
              (declare (type (unsigned-byte 32) slot))
              (when (< (aref *gfx-so-host-sz* slot) sz)
                (unless (= (aref *gfx-so-host-buf* slot) 0)
                  (present:host-vkp-so-buf-free (aref *gfx-so-host-buf* slot)))
                (let ((hb (present:host-vkp-so-buf-make sz)))
                  (declare (type (unsigned-byte 64) hb))
                  (setf (aref *gfx-so-host-buf* slot) hb
                        (aref *gfx-so-host-sz* slot) (if (= hb 0) 0 sz))))
              (unless (= (aref *gfx-so-host-buf* slot) 0)
                (let* ((base-delta (- va (aref *gfx-so-va* slot)))
                       (slot-sz (aref *gfx-so-size* slot))
                       (end-lim (min slot-sz (+ base-delta sz))))
                  (declare (type (unsigned-byte 64) base-delta slot-sz end-lim))
                  (when (or (logbitp b reload) (/= va (aref *mx-vk-so-last-va* b)))
                    (setf (aref *gfx-so-write-ptr* slot) (+ base-delta (gfx-ref gfx stream-out-buffer b offset))
                          (aref *mx-vk-so-last-va* b) va
                          (aref dev.gpu.nvgpu::*mx-xfb-reload* ch) (logand reload (lognot (ash 1 b))))
                    (setq reload (aref dev.gpu.nvgpu::*mx-xfb-reload* ch)))
                  (let* ((wp (min (aref *gfx-so-write-ptr* slot) end-lim))
                         (inst-st (* verts st))
                         (adj (- (the (signed-byte 64) wp)
                                 (* (the (signed-byte 64) first-v) (the (signed-byte 64) st))
                                 (* first-inst (the (signed-byte 64) inst-st)))))
                    (declare (type (unsigned-byte 64) wp inst-st) (type (signed-byte 64) adj))
                    (setq any 1
                          base-word (wrap 32 adj)
                          lim-word (wrap 32 end-lim)
                          inst-word (wrap 32 inst-st))
                    (setf (aref present:*present-so-buf* b) (aref *gfx-so-host-buf* slot)
                          (aref *mx-vk-so-slots* b) slot))))))
          (present:host-vkp-put32 (+ pat (* 4 b)) base-word)
          (present:host-vkp-put32 (+ pat (+ 16 (* 4 b))) lim-word)
          (present:host-vkp-put32 (+ pat (+ 32 (* 4 b))) inst-word)))
      (when (= any 1)
        (setq present:*present-so-active* 1 present:*present-so-param-off* pat))
      any)))

(defun mx-vk-so-finish (gfx)
  "Mark written stream-out slots dirty and advance write pointers after a successful draw."
  (declare (type gfx gfx))
  (let ((verts (the (unsigned-byte 64) (gfx-ref gfx draw count)))
        (insts (max 1 (the (unsigned-byte 64) (gfx-ref gfx draw instances)))))
    (declare (type (unsigned-byte 64) verts insts))
    (dotimes (b 4)
      (let ((slot (aref *mx-vk-so-slots* b)))
        (declare (type (unsigned-byte 32) slot))
        (when (< slot +gfx-so-entries+)
          (let* ((st (gfx-ref gfx stream-out-buffer b stride))
                 (sz (aref *gfx-so-size* slot))
                 (nwp (min sz (+ (aref *gfx-so-write-ptr* slot) (* verts insts st)))))
            (declare (type (unsigned-byte 32) st) (type (unsigned-byte 64) sz nwp))
            (setf (aref *gfx-so-dirty* slot) 1
                  (aref *gfx-so-stride* slot) st
                  (aref *gfx-so-write-ptr* slot) nwp
                  (aref *gfx-so-hi* slot) (max (aref *gfx-so-hi* slot) nwp)))))))
  nil)

(defun mx-vk-draw (p ch)
  "the draw of *MX-GFX*: its two programs, its data block, then the presenter's draw (src/present/pdraw.lisp)"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (let* ((gfx *mx-gfx*)
         (top (gs primitive topology))
         (pp (gs primitive patch-points))
         (tess-on (and (= top (gfx-code topology patch-list))
                       (/= (gs program (gfx-code shade-stage tess-control) identity) 0)
                       (/= (gs program (gfx-code shade-stage tess-eval) identity) 0)
                       (>= pp 1) (<= pp 32))))
    (declare (type (unsigned-byte 8) top pp))
    ;; Refuse draws with an unbound geometry shader, PATCH_LIST without tessellation, or adjacency without GS
    (when (or (/= (gs program (gfx-code shade-stage geometry) identity) 0)
              (and (= (gfx-topology-direct-p top) 0) (not tess-on))
              (and tess-on (or (= (present:host-vkp-tess-ok) 0)
                               (= (gfx-ref gfx stream-out enable) 1))))
      (return-from mx-vk-draw (mx-vk-unshaded p 2)))
    (gfx-sync-draw-inputs *mx-gfx* +gmmu-va-limit+
                          (/= (present:rtcache-dirty-p) 0)
                          mx-vk-sync-rt-before-read)
    (present:present-frame p)
    (mx-stage-look)
    (let ((zpass (mx-vk-zpass ch)))
      (declare (type (unsigned-byte 8) zpass))
      (when (and (= zpass 1) (= (present:present-query-room) 0))
        (present:present-flush p)
        (present:present-gpu-wait)
        (present:present-frame p))
      (setf (aref *mx-vk-mask* 0) 0 (aref *mx-vk-mask* 1) 0
            (aref *mx-vk-mask* 2) 0 (aref *mx-vk-mask* 3) 0
            (aref *mx-vk-entry* 2) (present::+progs-entries+)
            (aref *mx-vk-entry* 3) (present::+progs-entries+))
      (let* ((so-hash (gfx-so-layout-hash *mx-gfx*))
             (vs-base (logior (mx-vk-vs-base-key ch)
                              (if (= so-hash 0) 0 (ash (the (unsigned-byte 64) (+ 1 (mod so-hash 7))) 61))))
             (fs-base (mx-vk-fs-base-key))
             (vs 0)
             (tcs 0) (tes 0))
        (declare (type (unsigned-byte 64) so-hash vs-base fs-base vs tcs tes))
        ;; Refuse tessellated draws when VS-only fixed point-size or viewport-swizzle adaptation is active
        (when (and tess-on (or (/= (ldb (byte 2 40) vs-base) 0) (/= (ldb (byte 1 60) vs-base) 0)))
          (return-from mx-vk-draw (mx-vk-unshaded p 2)))
        (setq vs (mx-vk-program p ch (gfx-code shade-stage vertex) vs-base 0))
        (when (= vs 0) (return-from mx-vk-draw nil))
        (when tess-on
          (setq tcs (mx-vk-program p ch (gfx-code shade-stage tess-control) 0 0))
          (when (= tcs 0) (return-from mx-vk-draw nil))
          (setq tes (mx-vk-program p ch (gfx-code shade-stage tess-eval)
                                   (the (unsigned-byte 64) (reg-3d ch set-tessellation-parameters)) 0))
          (when (= tes 0) (return-from mx-vk-draw nil)))
      (let* ((gfx *mx-gfx*)
             (so-no-fs (and (= (gfx-ref gfx stream-out enable) 1)
                            (= (gs program (gfx-code shade-stage fragment) identity) 0)))
             (fs (if so-no-fs 0 (mx-vk-program p ch (gfx-code shade-stage fragment) fs-base 0)))
             (fs-sf 0))
        (declare (type (unsigned-byte 64) fs) (type (unsigned-byte 32) fs-sf))
        (when (and (= fs 0) (not so-no-fs))
          (let ((su (ldb (byte 8 26) (aref *mx-vk-mask* 1))))
            (declare (type (unsigned-byte 32) su))
            (when (/= su 0)
              (setq fs-sf (mx-comp-resolve-surf-formats *mx-gfx* ch (aref *mx-vk-entry* 1) su (gfx-code shade-stage fragment)))
              (if (/= fs-sf 0)
                  (setq fs (mx-vk-program p ch (gfx-code shade-stage fragment) fs-base fs-sf))
                  (progn
                    (present::progs-note-refusal (gs program (gfx-code shade-stage fragment) identity)
                                                 (gs program (gfx-code shade-stage fragment) prefix)
                                                 (gfx-code shade-stage fragment) 11 (aref *mx-vk-mask* 1))
                    (mx-vk-unshaded p 2))))))
        (when (and (= fs 0) (not so-no-fs)) (return-from mx-vk-draw nil))
        (let* ((ev (aref *mx-vk-entry* 0))
               (ef (if so-no-fs 0 (aref *mx-vk-entry* 1)))
               (vs-tex (mx-vk-stage-tex-key p ch (gfx-code shade-stage vertex) ev))
               (fs-tex (if so-no-fs 0 (mx-vk-stage-tex-key p ch (gfx-code shade-stage fragment) ef)))
               (corner (if so-no-fs 0 (mx-vk-prepare-draw p ch ef (present::progs-corner ef)))))
          (declare (type (unsigned-byte 32) ev ef corner)
                   (type (unsigned-byte 64) vs-tex fs-tex))
          (unless (= vs-tex 0)
            (setq vs (mx-vk-program p ch (gfx-code shade-stage vertex) (logior vs-base vs-tex) 0))
            (when (= vs 0) (return-from mx-vk-draw nil))
            (setq ev (aref *mx-vk-entry* 0)))
          (unless (and (= corner 0) (= fs-tex 0))
            (setq fs (mx-vk-program p ch (gfx-code shade-stage fragment)
                                    (logior fs-base (logand corner #xFFFF) fs-tex) fs-sf))
            (when (= fs 0) (return-from mx-vk-draw nil)))
          (when tess-on
            (let* ((etcs (aref *mx-vk-entry* 2))
                   (etes (aref *mx-vk-entry* 3))
                   (tcs-tex (mx-vk-stage-tex-key p ch (gfx-code shade-stage tess-control) etcs))
                   (tes-tex (mx-vk-stage-tex-key p ch (gfx-code shade-stage tess-eval) etes)))
              (declare (type (unsigned-byte 32) etcs etes) (type (unsigned-byte 64) tcs-tex tes-tex))
              (unless (= tcs-tex 0)
                (setq tcs (mx-vk-program p ch (gfx-code shade-stage tess-control) tcs-tex 0))
                (when (= tcs 0) (return-from mx-vk-draw nil)))
              (unless (= tes-tex 0)
                (setq tes (mx-vk-program p ch (gfx-code shade-stage tess-eval)
                                         (logior (the (unsigned-byte 64) (reg-3d ch set-tessellation-parameters)) tes-tex) 0))
                (when (= tes 0) (return-from mx-vk-draw nil)))))
          (setq *mx-vk-fs-corner* corner
                *mx-vk-fixed-data* (if (or (/= (ldb (byte 2 40) vs-base) 0)
                                           (/= (ldb (byte 3 24) fs-base) 0))
                                       1 0))
          (when (and (not so-no-fs) (= (mx-vk-high-units-ok-p p ch ev (aref *mx-vk-entry* 1)) 0))
            (when (mx-say-once 60)
              (say 0 "maxwell: a draw is not drawn: its fragment program needs a texture unit of 16 to 19 that it cannot have"))
            (return-from mx-vk-draw (mx-vk-unshaded p 7)))
          ;; the data block first: its window takes 16 MiB of a chunk, the textures' uploads less
          (when (= (mx-vk-data p) 0) (return-from mx-vk-draw (mx-vk-unshaded p 5)))
          (let ((up-gen (present:pr-uploads p))
                (why (mx-vk-units p ch)))
            (declare (type (unsigned-byte 32) up-gen why))
            (unless (= why 0) (return-from mx-vk-draw (mx-vk-unshaded p why)))
            ;; if a multi-level/cube texture upload flushed the frame, re-stage the data block and re-bind descriptors
            (when (/= (present:pr-uploads p) up-gen)
              (when (= (mx-vk-data p) 0) (return-from mx-vk-draw (mx-vk-unshaded p 5)))
              (present:present-texpart-invalidate)
              (setq why (mx-vk-units p ch))
              (unless (= why 0) (return-from mx-vk-draw (mx-vk-unshaded p why)))))
          (present:progs-prune-attrs *mx-gfx* (present:progs-in-mask ev))
          (if (mx-ms-special-p ch *mx-gfx*)
              (if tess-on
                  (return-from mx-vk-draw (mx-vk-unshaded p 2))
                  (progn
                    (setq *mx-3d-dyn-dirty* 63)
                    (when (= (mx-vk-cov-draw p ch vs fs) 1)
                      (setq *mx-vk-drawn* (+ *mx-vk-drawn* 1))
                      (mx-vk-note-target-writes p 0))))
              (progn
                (let* ((so-on (mx-vk-so-prepare p ch *mx-gfx*))
                       (fs-mask (if so-no-fs 0 (aref *mx-vk-mask* 1)))
                       (fs-su (ldb (byte 8 26) fs-mask))
                       (fs-sw (ldb (byte 8 34) fs-mask))
                       (fs-sdims (ldb (byte 16 42) fs-mask))
                       (sto-ok 1)
                       (bound-sto 0))
                  (declare (type (unsigned-byte 32) so-on fs-su fs-sw fs-sdims sto-ok bound-sto) (type (unsigned-byte 64) fs-mask))
                  (setq present:*present-frag-sto-mask* 0)
                  (when (/= fs-su 0)
                    (present:present-end-pass p)
                    (let ((max-sto (present:host-vkp-frag-sto-bindings))
                          (pc (present::vgx-pc present::*vkgfx*))
                          (ef1 (aref *mx-vk-entry* 1)))
                      (declare (type (unsigned-byte 32) max-sto ef1))
                      (dotimes (s 8)
                        (when (logbitp s fs-su)
                          (if (>= s max-sto)
                              (progn (setq sto-ok 0) (return))
                              (let ((w (present::progs-unit ef1 s)))
                                (declare (type (unsigned-byte 32) w))
                                (if (= w #xFFFFFFFF)
                                    (progn (setq sto-ok 0) (return))
                                    (multiple-value-bind (img target view)
                                        (mx-vk-unit-storage-view p ch (gfx-code shade-stage fragment) ef1 s w
                                                                 (case (logand (ash fs-sdims (- (* 2 s))) 3) (1 1) (2 4) (3 5) (t 3)))
                                      (declare (type (unsigned-byte 32) img target) (type (unsigned-byte 64) view))
                                        (if (= view 0)
                                            (progn (setq sto-ok 0) (return))
                                            (let ((sa (gfx-ref *mx-gfx* texture s address))
                                                  (fs-tu (ldb (byte 8 18) fs-mask))
                                                  (alias 0))
                                              (declare (type (unsigned-byte 64) sa) (type (unsigned-byte 32) fs-tu alias))
                                              ;; Refuse bound color/depth RT + fragment storage-image aliasing.
                                              (dotimes (c (min 8 (gfx-ref *mx-gfx* color-target count)))
                                                (when (and (/= (gfx-ref *mx-gfx* color-target c format) 0)
                                                           (/= (gfx-ref *mx-gfx* attachment c address) 0)
                                                           (= (gfx-ref *mx-gfx* attachment c address) sa))
                                                  (setq alias 1)))
                                              (when (and (gfx-depth-state-info *mx-gfx*)
                                                         (/= (gfx-ref *mx-gfx* depth-attachment address) 0)
                                                         (= (gfx-ref *mx-gfx* depth-attachment address) sa))
                                                (setq alias 1))
                                              ;; Refuse same-image sampled+storage aliasing (VUID-08600).
                                              (when (and (= alias 0) (logbitp s fs-tu)) (setq alias 1))
                                              (when (and (= alias 0) (/= sa 0))
                                                (dotimes (u 20)
                                                  (when (and (/= u s) (/= (gfx-ref *mx-gfx* texture u address) 0)
                                                             (= (gfx-ref *mx-gfx* texture u address) sa)
                                                             (or (and (< u 8) (logbitp u fs-tu))
                                                                 (and (>= u 8) (< u 16) (/= (present::progs-unit ef1 u) #xFFFFFFFF))
                                                                 (and (>= u 16) (/= (present::progs-unit ev u) #xFFFFFFFF))))
                                                    (setq alias 1))))
                                              (if (/= alias 0)
                                                  (progn (setq sto-ok 0) (return))
                                                  (progn
                                                    (setf (aref (present:pc-sto-image pc) s) img
                                                          (aref (present:pc-sto-target pc) s) target
                                                          (aref present:*present-frag-sto-views* s) view)
                                                    (present:host-vkp-image-use img 4)
                                                    (setq bound-sto (logior bound-sto (ash 1 s)))
                                                    (when (= target 1) (setf (aref (present:pr-sampled p) img) 0))))))))))))
                      (if (= sto-ok 1)
                          (setq present:*present-frag-sto-mask* fs-su)
                          (dotimes (s 8)
                            (when (logbitp s bound-sto)
                              (present:host-vkp-image-use (aref (present:pc-sto-image pc) s)
                                                          (if (= (aref (present:pc-sto-target pc) s) 1) 0 1)))))))
                  (if (or (and (/= so-hash 0) (= so-on 0)) (= sto-ok 0))
                      (progn
                        (setq present:*present-frag-sto-mask* 0)
                        (mx-vk-unshaded p (if (= sto-ok 0) 7 5)))
                      (progn
                        (setf (present:pr-zpass-count p) (if (= zpass 1) 1 0))
                        (present:present-dyn-hint-set *mx-3d-dyn-dirty*)
                        (let ((draw-up-gen (present:pr-uploads p))
                              (ok (present::present-draw p *mx-gfx* vs fs tcs tes)))
                          (declare (type (unsigned-byte 32) draw-up-gen) (type (unsigned-byte 8) ok))
                          ;; If a CPU-read fallback inside PRESENT-DRAW triggered a mid-draw flush,
                          ;; re-stage MX-VK-DATA + units + SO in the new frame and retry the draw once.
                          (when (and (= ok 0) (/= (present:pr-uploads p) draw-up-gen))
                            (present:present-frame p)
                            (when (/= (mx-vk-data p) 0)
                              (present:present-texpart-invalidate)
                              (when (= (mx-vk-units p ch) 0)
                                (when (/= so-hash 0)
                                  (setq so-on (mx-vk-so-prepare p ch *mx-gfx*)))
                                (unless (and (/= so-hash 0) (= so-on 0))
                                  (setf (present:pr-zpass-count p) (if (= zpass 1) 1 0))
                                  (present:present-dyn-hint-set *mx-3d-dyn-dirty*)
                                  (setq ok (present::present-draw p *mx-gfx* vs fs tcs tes))))))
                          (present:present-dyn-hint-reset)
                          (setf (present:pr-zpass-count p) 0
                                present:*present-so-active* 0)
                          (when (/= fs-su 0)
                            (present:present-end-pass p)
                            (let ((pc (present::vgx-pc present::*vkgfx*)))
                              (dotimes (s 8)
                                (when (logbitp s fs-su)
                                  (let ((img (aref (present:pc-sto-image pc) s))
                                        (tgt (aref (present:pc-sto-target pc) s)))
                                    (declare (type (unsigned-byte 32) img tgt))
                                    (present:host-vkp-image-use img (if (= tgt 1) 0 1))
                                    (when (and (= ok 1) (logbitp s fs-sw) (/= tgt 0))
                                      (present:rtcache-mark-dirty img))))))
                            (present:present-vkcache-invalidate-binds)
                            (present:present-rt-tmemo-invalidate)
                            (setq present:*present-frag-sto-mask* 0))
                          (when (= ok 1)
                            (setq *mx-3d-dyn-dirty* 0)
                            (when (= so-on 1) (mx-vk-so-finish *mx-gfx*))
                            (when (= zpass 2) (setq *mx-zpass-missed* (+ *mx-zpass-missed* 1)))
                            (setq *mx-vk-drawn* (+ *mx-vk-drawn* 1))
                            (mx-vk-note-target-writes p 0)))))))))))))
  nil)

(defun present::present-gpu-open (p)
  "the program cache starts empty"
  (declare (type present:present p) (ignorable p))
  (mx-uma-open)
  (present::progs-reset)
  (present:present-query-clear)
  (setq *mx-zpass-used* 0 *mx-zpass-missed* 0)
  (setq present:*progs-verbose* (if (>= lib:*fmt-verbose* 2) 1 0)
        *mx-vk-corner-in-place* 0 *mx-vk-corner-copy* 0 *mx-vk-fs-corner* 0 *mx-vk-fixed-data* 0 *mx-vk-data-at* 0)
  (dotimes (i 8) (setf (aref *mx-vk-corner-why* i) 0))
  (present:present-reset-caches)
  (mx-gpuown-release-all)
  (mx-gpuown-init-page-size)
  (mx-bloom-reset)
  (present:present-cov-open)
  nil)

(defun present::present-rtcache-evicted (slot)
  (declare (type (unsigned-byte 32) slot))
  (mx-gpuown-release-slot slot)
  nil)

(defun present::present-gpu-close (p)
  "the program cache's modules destroyed, and the units' views and samplers"
  (declare (type present:present p))
  (when (>= lib:*fmt-verbose* 2)
    (say 0 "present: uma-import windows=" (udec (core:gu-imports-made core:*gpuuma*))
         " bytes-saved=" (udec (core:gu-bytes-saved core:*gpuuma*))))
  (present:present-tex-caches-close p)
  (present:present-texpart-invalidate)
  (present:present-cov-close p)
  (mx-bl-detile-close p)
  (present:texdec-close p)
  (mx-gpuown-release-all)
  (dotimes (i +gfx-so-entries+)
    (unless (= (aref *gfx-so-host-buf* i) 0)
      (present:host-vkp-so-buf-free (aref *gfx-so-host-buf* i))))
  (gfx-so-reset)
  (dotimes (b 4) (setf (aref *mx-vk-so-last-va* b) 0))
  (present:rtcache-reset)
  (present:present-close-progs p)
  nil)

(defun mx-vk-draw-texture (p ch)
  "execute a 3D engine DRAW_TEXTURE (0x420..0x42B) on target 0 via a textured quad preserving draw state"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (present:present-frame p)
  (let ((gfx *mx-gfx*))
    (isel:mxgfx-sync-draw-texture ch gfx)
    (multiple-value-bind (handle x0 y0 w h du dv sx0 sy0) (mx-draw-texture-params ch)
      (let ((lower-left (/= (gs coordinates origin-bottom) 0)))
        (declare (type (unsigned-byte 32) handle) (type double-float x0 y0 w h du dv sx0 sy0))
        (when (or (= w 0.0d0) (= h 0.0d0))
          (return-from mx-vk-draw-texture nil))
        (when lower-left
          (setq y0 (- y0 h) sy0 (+ sy0 (* dv h)) dv (- dv)))
        (let ((image (mx-vk-texture-at p ch 0 handle 0)))
          (declare (type (unsigned-byte 32) image))
          (when (or (= image 0) (/= (gs texture 0 kind) (gfx-code texture-kind d2)))
            (return-from mx-vk-draw-texture (mx-vk-unshaded p 7)))
          (when (/= (isel:mxgfx-texfmt-num-kind (gs texture 0 format)) 0)
            (return-from mx-vk-draw-texture (mx-vk-unshaded p 8)))
          (let ((target (mx-vk-target-at p (gs texture 0 address))))
            (declare (type (unsigned-byte 32) target))
            (when (and (/= target 0) (= image (aref (present:pr-target-image p) (- target 1))))
              (present:present-sample-image p image)))
          (unless (mx-vk-unit-bind p 0 image 0)
            (return-from mx-vk-draw-texture (mx-vk-unshaded p 7)))
          (when (= (present:present-draw-unit-quad
                    p gfx x0 y0 w h sx0 sy0 du dv
                    (max 1 (gs texture 0 width)) (max 1 (gs texture 0 height))
                    (if (= (gs texture 0 unnormalized) 1) 1 0) (if lower-left 1 0)
                    (if (= (mx-vk-zpass ch) 1) 1 0))
                   1)
            (when (= (mx-vk-zpass ch) 2) (setq *mx-zpass-missed* (+ *mx-zpass-missed* 1)))
            (present:present-texpart-invalidate)
            (setq *mx-vk-drawn* (+ *mx-vk-drawn* 1))
            (mx-vk-note-target-writes p 0))))))
  nil)

(defun mx-event (ch kind)
  "the 3D and compute engines' events: clears, draws, texture draws and compute launches"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (cond ((= kind +mx-event-launch+)
           (unless (= (with-prof-phase (10) (mx-vk-comp-dispatch p ch)) 1)
             (mx-comp-on-cpu p ch)))
          ((= (present:pr-open p) 1)
           (cond ((= kind +mx-event-clear+) (mx-vk-clear p ch))
                 ((= kind +mx-event-draw+) (mx-vk-draw p ch) (mx-uma-finish p))
                 ((= kind +mx-event-draw-texture+) (mx-vk-draw-texture p ch))))))
  nil)

(defun mx-show (gva width height &optional (flip-v 0))
  "the display shows the presenter's image of the colour target the GPU drew at GVA, WIDTH x HEIGHT (vi's
   VI-SHOW-GPU, for NVN's QueuePresentTexture), the frame ended there -> 1; black when there is no such target
   (GVA 0, or one the GPU did not draw: a copy or the CPU wrote it) -> 0"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height flip-v))
  (core:gpuuma-advance-present core:*gpuuma*)
  (core:gpuown-advance-present core:*gpuown*)
  (present:present-show-target present:*present* gva width height flip-v))

(defun mx-vk-target-for-cpu (p cpu-addr width height)
  "a colour target of P whose GMMU address maps to CPU-ADDR, preferring WIDTH x HEIGHT and the highest
   write generation -> its presenter image, or 0 (ported from ScarletNX's vk_rt_for_cpu, [SCARLETNX])"
  (declare (type present:present p) (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height) (ignorable p))
  (present:rtcache-find-for-cpu cpu-addr width height mx-vk-valid-va-p gmmu-translate))

(defun mx-vs-reads-cb0-p (ch)
  "Conservative guard: returns T unless the active single-part vertex shader is already cached in *PROGS*
   and proven not to read CB0, VertexId or InstanceId."
  (declare (type (unsigned-byte 32) ch))
  (let ((va (if (= (mxf :3d set-pipeline-shader enable (reg-3d ch set-pipeline-shader 0)) 1)
                (mx-program-address ch 0)
                0))
        (vb (mx-program-address ch 1))
        (pg present:*progs*)
        (vstage (gfx-code shade-stage vertex))
        (found nil))
    (declare (type (unsigned-byte 64) va vb) (type (unsigned-byte 8) vstage))
    (when (or (/= va 0) (= vb 0) (null pg))
      (return-from mx-vs-reads-cb0-p t))
    (let ((addrs (present::pgc-address pg))
          (prefs (present::pgc-prefix pg))
          (keys (present::pgc-key pg))
          (handles (present::pgc-handle pg))
          (masks (present::pgc-mask pg)))
      (dotimes (i (present:+progs-entries+))
        (when (and (= (aref addrs i) vb) (= (aref prefs i) 0)
                   (= (logand (aref keys i) #xF) vstage)
                   (/= (aref handles i) 0) (= (present:progs-fast-hit-p i) 1))
          (setq found t)
          (when (/= (logand (aref masks i) 1) 0)
            (return-from mx-vs-reads-cb0-p t)))))
    (or (not found) (mx-vs-reads-ids-p vb))))

(defun mx-try-gpu-indirect (ch kind prim idx-type ind ib count-gva max-count stride)
  "GPU-native indirect draw fast path on Vulkan via core:gfx draw-indirect / draw-indirect-count.
   Skips CPU stall & readback when indirect args are GPU-resident (gfx-win-wb) or stageable."
  (declare (type (unsigned-byte 32) ch kind prim idx-type max-count stride)
           (type (unsigned-byte 64) ind ib count-gva))
  (let ((p present:*present*))
    (when (or (null p) (= (present:pr-open p) 0) (= ind 0) (/= (logand ind 3) 0))
      (return-from mx-try-gpu-indirect nil))
    ;; Refuse indexed indirect draws (kind 1/3): NVN programs index limit/size per direct draw and indirect records
    ;; never update them, so mx-index-buffer-size would reflect the previous draw's range. CPU path handles them.
    ;; Also require drawIndirectFirstInstance on Vulkan so non-zero firstInstance in indirect args is valid.
    (when (or (> kind 3) (= kind 1) (= kind 3)
              (= (present:host-vkp-has-draw-indirect-first-instance) 0)
              (/= (mxf :3d set-stream-output enable (reg-3d ch set-stream-output)) 0))
      (return-from mx-try-gpu-indirect nil))
    ;; Fall back to CPU when base vertex/instance may be read from CB0 or global base regs are non-zero.
    (when (or (/= (reg-3d ch set-global-base-vertex-index) 0)
              (/= (reg-3d ch set-global-base-instance-index) 0)
              (mx-vs-reads-cb0-p ch))
      (return-from mx-try-gpu-indirect nil))
    (let* ((indexed (if (or (= kind 1) (= kind 3)) 1 0))
           (multi (if (or (= kind 2) (= kind 3)) 1 0))
           (n-draws (if (= multi 1) max-count 1))
           (min-st (if (= indexed 1) 20 16))
           (step (if (> stride 0) stride min-st)))
      (declare (type (unsigned-byte 32) indexed multi n-draws min-st step))
      (when (= n-draws 0)
        (return-from mx-try-gpu-indirect t))
      (when (or (< step min-st) (/= (logand step 3) 0))
        (return-from mx-try-gpu-indirect nil))
      (when (and (= multi 1) (= (present:host-vkp-has-draw-indirect-count) 0))
        (return-from mx-try-gpu-indirect nil))
      (let ((topo (mx-draw-topology ch prim)))
        (declare (type (unsigned-byte 8) topo))
        (when (or (= topo (gfx-code topology quad-list))
                  (= topo (gfx-code topology quad-strip))
                  (= topo (gfx-code topology line-loop))
                  (= topo (gfx-code topology polygon)))
          (return-from mx-try-gpu-indirect nil))
        (when (and (= indexed 1) (or (= ib 0) (= idx-type 0)))
          (return-from mx-try-gpu-indirect nil))
        (when (and (= multi 1) (or (= count-gva 0) (/= (logand count-gva 3) 0)))
          (return-from mx-try-gpu-indirect nil))
        (let ((arg-bytes64 (+ (* (wrap 64 (- n-draws 1)) (wrap 64 step)) (wrap 64 min-st))))
          (declare (type (unsigned-byte 64) arg-bytes64))
          (when (> arg-bytes64 #xFFFFFFFF)
            (return-from mx-try-gpu-indirect nil))
          (let ((gpu-cond (mx-try-gpu-condition ch *mx-gfx*)))
            (when (and (not gpu-cond) (not (mx-render-on-p ch)))
              (setq *mx-render-off* (+ *mx-render-off* 1))
              (return-from mx-try-gpu-indirect t))
            (unless gpu-cond
              (gfx-condition *mx-gfx* (gfx-code condition-mode always) 0 0 0 0)))
          (present:present-frame p)
          (let* ((generation (present:pr-uploads p))
                 (arg-bytes (wrap 32 arg-bytes64))
                 (arg-goff (present:gfx-win-wb-locate ind arg-bytes))
                 (arg-at (if (/= arg-goff #xFFFFFFFF) arg-goff (present::present-stage p ind arg-bytes 4)))
                 (cnt-buf 0) (cnt-off 0))
            (declare (type (unsigned-byte 32) generation arg-bytes arg-goff arg-at)
                     (type (unsigned-byte 64) cnt-buf cnt-off))
            (when (= arg-at #xFFFFFFFF)
              (return-from mx-try-gpu-indirect nil))
            (when (/= arg-goff #xFFFFFFFF)
              (present:gfx-win-wb-note-direct-bind arg-bytes))
            (when (= multi 1)
              (let* ((cnt-goff (present:gfx-win-wb-locate count-gva 4))
                     (cnt-at (if (/= cnt-goff #xFFFFFFFF) cnt-goff (present::present-stage p count-gva 4 4))))
                (declare (type (unsigned-byte 32) cnt-goff cnt-at))
                (when (= cnt-at #xFFFFFFFF)
                  (return-from mx-try-gpu-indirect nil))
                (when (/= cnt-goff #xFFFFFFFF)
                  (present:gfx-win-wb-note-direct-bind 4))
                (setq cnt-buf (present:present-upload-buffer-of p cnt-at)
                      cnt-off (present:present-upload-local p cnt-at))))
            (let ((arg-buf (present:present-upload-buffer-of p arg-at))
                  (arg-off (present:present-upload-local p arg-at)))
              (declare (type (unsigned-byte 64) arg-buf arg-off))
              (when (= arg-buf 0)
                (return-from mx-try-gpu-indirect nil))
              (when (/= generation (present:pr-uploads p))
                (return-from mx-try-gpu-indirect nil))
              (mx-3d-derive-dirty ch topo)
              (setf (gfx-ref *mx-gfx* primitive topology) topo)
              (when (= indexed 1)
                (setf (gfx-ref *mx-gfx* index address) ib
                      (gfx-ref *mx-gfx* index type)
                      (if (= idx-type 1)
                          (gfx-code index-type uint16)
                          (gfx-code index-type uint32))
                      (gfx-ref *mx-gfx* index size) (mx-index-buffer-size ch ib)))
              (let ((dkind (if (= indexed 1)
                               (gfx-code draw-kind indexed-indirect)
                               (gfx-code draw-kind indirect)))
                    (before-drawn *mx-vk-drawn*))
                (declare (type (unsigned-byte 8) dkind) (type (unsigned-byte 64) before-drawn))
                (if (= multi 1)
                    (gfx-draw-indirect-count *mx-gfx* dkind arg-buf arg-off cnt-buf cnt-off n-draws step)
                    (gfx-draw-indirect *mx-gfx* dkind arg-buf arg-off n-draws step))
                (setf (gfx-ref *mx-gfx* draw upload-stamp) (+ (the u64 generation) 1))
                (mx-vk-draw p ch)
                (mx-uma-finish p)
                (when (> *mx-vk-drawn* before-drawn)
                  (setq *mx-indirect-draws-gpu* (+ *mx-indirect-draws-gpu* 1))
                  t)))))))))
(defun mx-try-gpu-dma (ch src dst bytes)
  "GPU-to-GPU linear DMA buffer copy on Vulkan via host-vkp-copy-ssbo (zero CPU stall/readback).
   Refuses on any dirty/occupied RT overlap, partial/non-resident gfx-win-wb window, or same-chunk overlap."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) src dst bytes) (ignore ch))
  (let ((p present:*present*))
    (when (or (null p) (= (present:pr-open p) 0) (= bytes 0) (> bytes #xFFFFFFFF)
              (= src 0) (= dst 0) (= src dst))
      (return-from mx-try-gpu-dma nil))
    (let ((bytes32 (wrap 32 bytes)))
      (declare (type (unsigned-byte 32) bytes32))
      (present:do-rtcache-overlapping (i src bytes32)
        (when (>= i 0) (return-from mx-try-gpu-dma nil)))
      (present:do-rtcache-overlapping (i dst bytes32)
        (when (>= i 0) (return-from mx-try-gpu-dma nil)))
      (let ((src-goff (present:gfx-win-wb-locate src bytes32))
            (dst-goff (present:gfx-win-wb-locate dst bytes32)))
        (declare (type (unsigned-byte 32) src-goff dst-goff))
        (when (or (= src-goff #xFFFFFFFF) (= dst-goff #xFFFFFFFF))
          (return-from mx-try-gpu-dma nil))
        (present:present-frame p)
        (present:present-end-pass p)
        (when (= (present:host-vkp-copy-ssbo dst-goff src-goff bytes32) 0)
          (return-from mx-try-gpu-dma nil))
        (gfx-copy-buffer *mx-gfx* dst 0 src 0 bytes)
        (present:gfx-win-wb-record dst bytes32 dst-goff)
        (present:texcache-wrote dst bytes32)
        (present:present-cbuf-invalidate)
        (present:present-stage-invalidate)
        (setq *mx-dma-gpu-copies* (+ *mx-dma-gpu-copies* 1))
        t))))
