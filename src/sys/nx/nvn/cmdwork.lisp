;;;; cmdwork.lisp - the command buffer's other work: clears, reports, texture draws, transform feedback, copied commands.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_cmd.c, nvn_draw.c and nvn_replay.c ([SCARLETNX]).
;;;;
;;;; ClearColori and ClearColorui clear as ClearColor does (draw.lisp): the
;;;; four words as the game gives them, which the target's format reads.
;;;; ClearBuffer fills the words with the copy engine's remap of constant A,
;;;; which reads no source. DrawTexture writes the 3D engine's DRAW_TEXTURE
;;;; methods: the destination and the source in 12 fractional bits, the
;;;; texels for each pixel in 32.32, and the handle's sampler and texture;
;;;; an empty destination draws nothing, as in ScarletNX.
;;;;
;;;; ReportCounter writes the 3D engine's report of the counter, 16 bytes
;;;; {counter, timestamp} (a timestamp type: no counter); ReportValue writes
;;;; a value of 4 bytes, as a signaled event (sync.lisp); ResetCounter
;;;; clears the counter's report value.
;;;;
;;;; BeginTransformFeedback starts the four stream out buffers' write
;;;; pointers at 0 and turns stream output on, ResumeTransformFeedback turns
;;;; it on, EndTransformFeedback and PauseTransformFeedback turn it off. The
;;;; write offsets in the game's control buffer are not written or read yet
;;;; (said once).
;;;;
;;;; CopyCommands copies the words of each recorded command into the
;;;; command buffer's command memory, and its calls of other commands into
;;;; its control memory, as NVN's driver copies them.
;;;;
;;;; The work that needs a macro of the macro unit (the indirect draws and
;;;; dispatches, the multi-draws, the draw of a transform feedback's count),
;;;; the work of the Switch 2's GPU (the mesh draws, the push constants, DLSS),
;;;; the acceleration structures and the clear of a texture's region are
;;;; said once and have no effect. The downsamples are a copy of the whole
;;;; texture by the 2D engine (copy.lisp), as ScarletNX resolves them.

(in-package :sys.nx.nvn)

;;; ---- clears -----------------------------------------------------------------------------------------------------

(defun nvn-cmd-clear-buffer (cb address size value)
  "fill SIZE bytes (whole words) at GPU ADDRESS with VALUE"
  (declare (type (unsigned-byte 64) cb address size) (type (unsigned-byte 32) value))
  (let ((words (min (ash size -2) #xFFFFFFFF)))
    (declare (type (unsigned-byte 64) words))
    (when (and (/= cb 0) (/= address 0) (> words 0))
      (with-nvn-emit-batch (cb 12)
        (put-1 +nvn-sub-dma+ (mxr :dma set-remap-const-a) value)
        (put-1 +nvn-sub-dma+ (mxr :dma set-remap-components)
               (mxw :dma set-remap-components (dst-x const-a) (component-size four) (num-src-components one)
                    (num-dst-components one)))
        (put-inc +nvn-sub-dma+ (mxr :dma offset-out-upper) 2)
        (put (ldb (byte 8 32) address))
        (put (ldb (byte 32 0) address))
        (put-2 +nvn-sub-dma+ (mxr :dma line-length-in) (wrap 32 words) 1)
        (put-1 +nvn-sub-dma+ (mxr :dma launch-dma)
               (mxw :dma launch-dma (data-transfer-type non-pipelined) (src-memory-layout pitch)
                    (dst-memory-layout pitch) (multi-line-enable false) (remap-enable true))))))
  nil)

;;; ---- DrawTexture ------------------------------------------------------------------------------------------------

(defun nvn-fix12 (bits)
  "the IEEE single BITS in 12 fractional bits, rounded to nearest"
  (declare (type (unsigned-byte 32) bits))
  (wrap 32 (fcvt-to-int :f32 :rne (f32-bits (* 4096.0 (bits-f32 bits))) -2147483648 2147483647)))

(defun nvn-cmd-draw-texture (cb handle dst src)
  "draw the rectangle SRC {x0 y0 x1 y1} (texels) of HANDLE's texture onto DST {x0 y0 x1 y1} (pixels)"
  (declare (type (unsigned-byte 64) cb handle dst src))
  (when (or (= cb 0) (= dst 0) (= src 0))
    (return-from nvn-cmd-draw-texture nil))
  (let* ((dx0 (bits-f32 (nr32 dst))) (dy0 (bits-f32 (nr32 (+ dst 4))))
         (dw (- (bits-f32 (nr32 (+ dst 8))) dx0)) (dh (- (bits-f32 (nr32 (+ dst 12))) dy0))
         (sw (- (bits-f32 (nr32 (+ src 8))) (bits-f32 (nr32 src))))
         (sh (- (bits-f32 (nr32 (+ src 12))) (bits-f32 (nr32 (+ src 4))))))
    (declare (type single-float dx0 dy0 dw dh sw sh))
    (when (and (> dw 0.0) (> dh 0.0))
      (let ((du (fcvt-to-int :f64 :rne (f64-bits (* 4294967296d0 (/ (float sw 1d0) (float dw 1d0))))
                             -9223372036854775808 9223372036854775807))
            (dv (fcvt-to-int :f64 :rne (f64-bits (* 4294967296d0 (/ (float sh 1d0) (float dh 1d0))))
                             -9223372036854775808 9223372036854775807)))
        (declare (type (signed-byte 64) du dv))
        (with-nvn-emit-batch (cb 13)
          (put-inc +nvn-sub-3d+ (mxr :3d draw-texture-dst-x0) 12)
          (put (nvn-fix12 (f32-bits dx0)))
          (put (nvn-fix12 (f32-bits dy0)))
          (put (nvn-fix12 (f32-bits dw)))
          (put (nvn-fix12 (f32-bits dh)))
          (put (ldb (byte 32 0) du))
          (put (ldb (byte 32 32) du))
          (put (ldb (byte 32 0) dv))
          (put (ldb (byte 32 32) dv))
          (put (ldb (byte 12 20) handle))
          (put (ldb (byte 20 0) handle))
          (put (nvn-fix12 (nr32 src)))
          (put (nvn-fix12 (nr32 (+ src 4))))))))
  nil)

;;; ---- counters and reports ---------------------------------------------------------------------------------------

(defun nvn-counter-report (counter)
  "NVNcounterType -> the 3D engine's report (SET_REPORT_SEMAPHORE_D REPORT); 0 (none) for the timestamps"
  (declare (type (unsigned-byte 32) counter))
  (case counter
    (#x1 (mxv :3d set-report-semaphore-d report zpass-pixel-cnt64))
    (#x2 (mxv :3d set-report-semaphore-d report da-vertices-generated))
    (#x3 (mxv :3d set-report-semaphore-d report da-primitives-generated))
    (#x4 (mxv :3d set-report-semaphore-d report vs-invocations))
    (#x5 (mxv :3d set-report-semaphore-d report ti-invocations))
    (#x6 (mxv :3d set-report-semaphore-d report ts-invocations))
    (#x7 (mxv :3d set-report-semaphore-d report gs-invocations))
    (#x8 (mxv :3d set-report-semaphore-d report ps-invocations))
    (#x9 (mxv :3d set-report-semaphore-d report ts-primitives-generated))
    (#xA (mxv :3d set-report-semaphore-d report gs-primitives-generated))
    (#xB (mxv :3d set-report-semaphore-d report clipper-invocations))
    (#xC (mxv :3d set-report-semaphore-d report clipper-primitives-generated))
    (#xD (mxv :3d set-report-semaphore-d report streaming-primitives-needed))
    (#xE (mxv :3d set-report-semaphore-d report streaming-primitives-succeeded))
    (#xF (mxv :3d set-report-semaphore-d report zcull-stats0))
    (otherwise 0)))

(defun nvn-counter-clear (counter)
  "NVNcounterType -> the 3D engine's CLEAR_REPORT_VALUE type; 0 for the timestamps, which have none"
  (declare (type (unsigned-byte 32) counter))
  (case counter
    (#x1 (mxv :3d clear-report-value type zpass-pixel-cnt))
    (#x2 (mxv :3d clear-report-value type da-vertices-generated))
    (#x3 (mxv :3d clear-report-value type da-primitives-generated))
    (#x4 (mxv :3d clear-report-value type vs-invocations))
    (#x5 (mxv :3d clear-report-value type ti-invocations))
    (#x6 (mxv :3d clear-report-value type ts-invocations))
    (#x7 (mxv :3d clear-report-value type gs-invocations))
    (#x8 (mxv :3d clear-report-value type ps-invocations))
    (#x9 (mxv :3d clear-report-value type ts-primitives-generated))
    (#xA (mxv :3d clear-report-value type gs-primitives-generated))
    (#xB (mxv :3d clear-report-value type clipper-invocations))
    (#xC (mxv :3d clear-report-value type clipper-primitives-generated))
    (#xD (mxv :3d clear-report-value type streaming-primitives-needed))
    (#xE (mxv :3d clear-report-value type streaming-primitives-succeeded))
    (#xF (mxv :3d clear-report-value type zcull-stats))
    (otherwise 0)))

(defun nvn-cmd-report-counter (cb counter address)
  "the 16-byte report {counter, timestamp} of NVNcounterType COUNTER at GPU ADDRESS"
  (declare (type (unsigned-byte 64) cb address) (type (unsigned-byte 32) counter))
  (when (and (/= cb 0) (/= address 0))
    (with-nvn-emit-batch (cb 5)
      (put-inc +nvn-sub-3d+ (mxr :3d set-report-semaphore-a) 4)
      (put (ldb (byte 8 32) address))
      (put (ldb (byte 32 0) address))
      (put 0)
      (put (logior (mxw :3d set-report-semaphore-d (operation report-only) (structure-size four-words)
                        (pipeline-location all))
                   (ash (nvn-counter-report counter) 23)))))
  nil)

(defun nvn-cmd-reset-counter (cb counter)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) counter))
  (when (/= cb 0)
    (let ((ty (nvn-counter-clear counter)))
      (declare (type (unsigned-byte 32) ty))
      (when (/= ty 0)
        (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d clear-report-value) ty))))
  nil)

(defun nvn-cmd-report-value (cb value address)
  "VALUE (4 bytes) written at GPU ADDRESS when the GPU reaches it, as a signaled event's write"
  (declare (type (unsigned-byte 64) cb address) (type (unsigned-byte 32) value))
  (when (and (/= cb 0) (/= address 0))
    (with-nvn-emit-batch (cb 5)
      (put-inc +nvn-sub-3d+ +p-semaphore-a+ 4)
      (put (ldb (byte 8 32) address))
      (put (ldb (byte 32 0) address))
      (put value)
      (put (logior +sem-release+ (ash 1 24)))))
  nil)

;;; ---- transform feedback ---------------------------------------------------------------------------------------

(defun nvn-cmd-transform-feedback-ctl (cb what control)
  "WHAT 0 begin, 1 end, 2 pause, 3 resume; CONTROL GPU VA of 20-byte [stride, cnt0..3] (UNVERIFIED: GPU writeback awaits presenter stream-out wiring)"
  (declare (type (unsigned-byte 64) cb control) (type (unsigned-byte 32) what))
  (unless (= cb 0)
    (if (and (/= control 0) (or (= what 0) (= what 3)))
        (nvn-ctl-write-ind cb +nvn-ind-tfb-ctl+ what 0 control 0 0 1 0)
        (progn
          (when (= what 0)
            (dotimes (i 4)
              (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-stream-out-buffer-load-write-pointer i) 0)))
          (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-stream-output) (if (or (= what 0) (= what 3)) 1 0)))))
  nil)

(defun nvn-cmd-transform-feedback (cb what)
  "WHAT 0 begin, 1 end, 2 pause, 3 resume"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) what))
  (nvn-cmd-transform-feedback-ctl cb what 0))

(defun nvn-cmd-draw-transform-feedback (cb prim control)
  "queue indirect draw from 20-byte transform feedback CONTROL buffer [stride, bytes_written] (UNVERIFIED)"
  (declare (type (unsigned-byte 64) cb control) (type (unsigned-byte 32) prim))
  (when (and (/= cb 0) (/= control 0))
    (nvn-ctl-write-ind cb +nvn-ind-tfb+ prim 0 control 0 0 1 0))
  nil)

;;; ---- CopyCommands -----------------------------------------------------------------------------------------------

(defun nvn-cmd-copy-commands (cb n handles)
  "copy the words of the N recorded commands at HANDLES into CB, and their calls into its control memory"
  (declare (type (unsigned-byte 64) cb handles) (type (signed-byte 32) n))
  (when (and (/= cb 0) (/= handles 0) (> n 0))
    (nvn-rec-invalidate cb)
    (dotimes (k n)
      (let ((cur (nr64 (+ handles (* 8 k)))))
        (declare (type (unsigned-byte 64) cur))
        (loop while (/= cur 0)
              do (let* ((raw (nr32 cur))
                        (tag (logand raw #x7FFFFFFF))
                        (last-p (/= (logand raw +nvn-ctl-last+) 0)))
                   (declare (type (unsigned-byte 32) raw tag))
                   (cond ((= tag +nvn-ctl-seg+)
                          (let ((nw (nr32 (+ cur 4)))
                                (gva (nr64 (+ cur 8))))
                            (declare (type (unsigned-byte 32) nw) (type (unsigned-byte 64) gva))
                            (when (> nw 0)
                              (nv-gpu-wait-idle)
                              (let ((cpu-cur (nr64 (+ cb +cb-cmd-cpu-cur+)))
                                    (gpu-cur (nr64 (+ cb +cb-cmd-gpu-cur+)))
                                    (gpu-end (nr64 (+ cb +cb-cmd-gpu-end+)))
                                    (bytes (* 4 (the (unsigned-byte 64) nw))))
                                (declare (type (unsigned-byte 64) cpu-cur gpu-cur gpu-end bytes))
                                (if (and (/= cpu-cur 0) (>= gpu-end gpu-cur) (>= (- gpu-end gpu-cur) bytes))
                                    (progn
                                      (dotimes (i nw)
                                        (nw32 (+ cpu-cur (* 4 (the (unsigned-byte 64) i)))
                                              (mx-read32 (+ gva (* 4 (the (unsigned-byte 64) i))))))
                                      (nvn-emit-commit-words cb cpu-cur gpu-cur nw))
                                    (dotimes (i nw)
                                      (nvn-emit-word cb (mx-read32 (+ gva (* 4 (the (unsigned-byte 64) i)))))))))
                            (setq cur (if last-p 0 (+ cur 16)))))
                         ((= tag +nvn-ctl-call+)
                          (nvn-ctl-flush-seg cb)
                          (nvn-ctl-write cb +nvn-ctl-call+ 0 (nr64 (+ cur 8)))
                          (setq cur (if last-p 0 (+ cur 16))))
                         ((= tag +nvn-ctl-jump+)
                          (setq cur (if last-p 0 (nr64 (+ cur 8)))))
                         ((= tag +nvn-ctl-ind+)
                          (let ((meta (nr32 (+ cur 4))))
                            (declare (type (unsigned-byte 32) meta))
                            (nvn-ctl-write-ind cb (ldb (byte 4 0) meta) (ldb (byte 8 8) meta) (ldb (byte 2 16) meta)
                                               (nr64 (+ cur 8)) (nr64 (+ cur 16)) (nr64 (+ cur 24))
                                               (nr32 (+ cur 32)) (nr32 (+ cur 36))))
                          (setq cur (if last-p 0 (+ cur 48))))
                         (t (setq cur 0))))))))
  nil)

;;; ---- the downsamples --------------------------------------------------------------------------------------------

(defconstant +nvn-tmp-cpu+ (+ +nvn-scratch-cpu+ #xFF800)) ; two NVNcopyRegions, past the driver's banks

(defun nvn-downsample-layers (tex view)
  "layer count to resolve for TEX (respecting optional NVNtextureView VIEW's layer range)"
  (declare (type (unsigned-byte 64) tex view))
  (let* ((target (nr32 (+ tex +tex-target+)))
         (depth (max 1 (nr32 (+ tex +tex-depth+))))
         (total (cond ((= target +nvn-tex-target-cube+) 6)
                      ((or (= target +nvn-tex-target-2d-array+)
                           (= target +nvn-tex-target-2d-ms-array+)
                           (= target +nvn-tex-target-cube-array+))
                       depth)
                      (t 1))))
    (declare (type (unsigned-byte 32) target depth total))
    (if (and (/= view 0) (logbitp 1 (nr8 view)))
        (let* ((lo (nr16 (+ view 6)))
               (n (nr16 (+ view 8)))
               (rem (max 1 (- total (min lo (- total 1))))))
          (declare (type (unsigned-byte 32) lo n rem))
          (if (> n 0) (min n rem) rem))
        total)))

(defun nvn-cmd-downsample (cb s sv d dv)
  "the whole of texture S copied onto the whole of texture D by the 2D engine, which resolves S's samples"
  (declare (type (unsigned-byte 64) cb s sv d dv))
  (when (and (/= s 0) (/= d 0))
    (let ((sr +nvn-tmp-cpu+) (dr (+ +nvn-tmp-cpu+ 32))
          (sl (if (and (/= sv 0) (logbitp 0 (nr8 sv))) (nr8 (+ sv 2)) 0))
          (dl (if (and (/= dv 0) (logbitp 0 (nr8 dv))) (nr8 (+ dv 2)) 0))
          (sd (nvn-downsample-layers s sv))
          (dd (nvn-downsample-layers d dv)))
      (declare (type (unsigned-byte 64) sr dr) (type (unsigned-byte 32) sl dl sd dd))
      (nvn-zero sr 64)
      (nw32 (+ sr 12) (max 1 (ash (max 1 (nr32 (+ s +tex-width+))) (- sl))))
      (nw32 (+ sr 16) (max 1 (ash (max 1 (nr32 (+ s +tex-height+))) (- sl))))
      (nw32 (+ sr 20) sd)
      (nw32 (+ dr 12) (max 1 (ash (max 1 (nr32 (+ d +tex-width+))) (- dl))))
      (nw32 (+ dr 16) (max 1 (ash (max 1 (nr32 (+ d +tex-height+))) (- dl))))
      (nw32 (+ dr 20) dd)
      (nvn-cmd-copy-texture-to-texture cb s sv sr d dv dr 0)))
  nil)

;;; ---- the work with no method here -------------------------------------------------------------------------------

(defun nvn-cmd-not-run (bit what)
  "say once that WHAT is not run"
  (declare (type (unsigned-byte 8) bit) (type (unsigned-byte 32) what))
  (when (nvn-refuse bit)
    (say-on 0 "nvn: ")
    (case what
      (0 (say-on 0 "an indirect draw or dispatch needs a macro of the macro unit"))
      (1 (say-on 0 "DrawTransformFeedback needs a macro of the macro unit"))
      (2 (say-on 0 "a mesh draw is work of the Switch 2's GPU"))
      (3 (say-on 0 "push constants are work of the Switch 2's GPU"))
      (4 (say-on 0 "DLSS is work of the Switch 2's GPU"))
      (5 (say-on 0 "the acceleration structures are for ray tracing, which is not described"))
      (otherwise (say-on 0 "ClearTexture cannot clear colour targets of this format")))
    (say 0 ": not run"))
  nil)

(defun nvn-cmd-clear-texture (cb tex view region rgba mask)
  "clear region REGION of colour or depth/stencil texture TEX (or VIEW) slice-by-slice with 4 words at RGBA and
   channel MASK, using Maxwell MME shadow RAM passthrough/replay so active render targets, clip and clear state stay intact"
  (declare (type (unsigned-byte 64) cb tex view region rgba) (type (unsigned-byte 32) mask))
  (let ((cmask (logand mask #xF)))
    (declare (type (unsigned-byte 32) cmask))
    (when (or (= tex 0) (= region 0) (= rgba 0) (= cmask 0))
      (return-from nvn-cmd-clear-texture nil))
    (let* ((vs (if (= view 0) 0 (nr8 view)))
           (tex-fmt (nr32 (+ tex +tex-format+)))
           (fmt (if (logbitp 2 vs) (nr16 (+ view 4)) tex-fmt))
           (cfmt (nvn-fmt-color fmt))
           (zfmt (if (= cfmt 0) (nvn-fmt-zeta fmt) 0)))
      (declare (type (unsigned-byte 8) vs) (type (unsigned-byte 32) tex-fmt fmt cfmt zfmt))
      (when (and (= cfmt 0) (= zfmt 0))
        (nvn-cmd-not-run 56 6)
        (return-from nvn-cmd-clear-texture nil))
      (let* ((orig-target (nr32 (+ tex +tex-target+)))
             (eff-target (if (logbitp 3 vs) (nr8 (+ view 1)) orig-target))
             (is-1d (or (= orig-target +nvn-tex-target-1d+) (= orig-target +nvn-tex-target-1d-array+)))
             (is-1d-arr (= eff-target +nvn-tex-target-1d-array+)))
        (declare (type (unsigned-byte 32) orig-target eff-target))
        (multiple-value-bind (sx sy)
            (nvn-tex-sample-xy orig-target (max 1 (nr32 (+ tex +tex-samples+))))
          (declare (type (unsigned-byte 32) sx sy))
          (let* ((tex-w (* (max 1 (nr32 (+ tex +tex-width+))) sx))
                 (tex-h (if is-1d 1 (* (max 1 (nr32 (+ tex +tex-height+))) sy)))
                 (level (if (logbitp 0 vs) (nr8 (+ view 2)) 0))
                 (base-layer (if (logbitp 1 vs) (nr16 (+ view 6)) 0))
                 (lw (max 1 (ash tex-w (- level))))
                 (lh (if is-1d 1 (max 1 (ash tex-h (- level)))))
                 (rx (* (sext 32 (nr32 region)) (the (signed-byte 32) sx)))
                 (ry (if is-1d 0 (* (sext 32 (nr32 (+ region 4))) (the (signed-byte 32) sy))))
                 (rz (if is-1d-arr (max 0 (sext 32 (nr32 (+ region 4)))) (max 0 (sext 32 (nr32 (+ region 8))))))
                 (rw (* (sext 32 (nr32 (+ region 12))) (the (signed-byte 32) sx)))
                 (rh (if is-1d 1 (* (sext 32 (nr32 (+ region 16))) (the (signed-byte 32) sy))))
                 (rd (if is-1d-arr (sext 32 (nr32 (+ region 16))) (sext 32 (nr32 (+ region 20))))))
            (declare (type (unsigned-byte 32) tex-w tex-h level base-layer lw lh)
                     (type (signed-byte 32) rx ry rz rw rh rd))
          (when (or (<= rw 0) (<= rh 0) (<= rd 0))
            (return-from nvn-cmd-clear-texture nil))
          (let ((x0 (max 0 rx))
                (y0 (max 0 ry))
                (x1 (min lw (+ rx rw)))
                (y1 (min lh (+ ry rh))))
            (declare (type (signed-byte 32) x0 y0 x1 y1))
            (when (or (>= x0 x1) (>= y0 y1))
              (return-from nvn-cmd-clear-texture nil))
            (let* ((flags (nr32 (+ tex +tex-flags+)))
                   (stride (nr32 (+ tex +tex-stride+)))
                   (bits (nr8 (+ tex +tex-bits+)))
                   (linear (/= (logand flags (logior +nvn-tex-flag-linear+ +nvn-tex-flag-linear-rt+)) 0))
                   (base-gpu (nr64 (+ tex +tex-gpu+))))
              (declare (type (unsigned-byte 32) flags stride bits)
                       (type (unsigned-byte 64) base-gpu))
              (when (= base-gpu 0)
                (return-from nvn-cmd-clear-texture nil))
              (let* ((is-3d (= orig-target +nvn-tex-target-3d+))
                     (tex-d (if is-3d (max 1 (nr32 (+ tex +tex-depth+))) 1))
                     (ld (if is-3d (max 1 (ash tex-d (- level))) 1))
                     (level-off (nvn-tex-level-offset tex-fmt flags bits tex-w tex-h level tex-d is-3d))
                     (layer-sz (nvn-tex-layer-size tex-fmt flags stride bits tex-w tex-h
                                                   (max 1 (min 15 (nr32 (+ tex +tex-levels+))))))
                     (lbh (if is-3d 0 (nvn-tex-bh bits tex-h)))
                     (lbd (if is-3d (nvn-tex-level-bd flags tex-d ld) 0))
                     (cs (if (/= cfmt 0)
                             (logior (if (logbitp 0 cmask) (ash 1 2) 0)
                                     (if (logbitp 1 cmask) (ash 1 3) 0)
                                     (if (logbitp 2 cmask) (ash 1 4) 0)
                                     (if (logbitp 3 cmask) (ash 1 5) 0))
                             (logior (if (and (/= fmt #x31) (logbitp 0 cmask)) 1 0)
                                     (if (and (or (= fmt #x31) (= fmt #x35) (= fmt #x36))
                                              (logbitp 1 cmask))
                                         2 0)))))
                (declare (type (unsigned-byte 64) level-off layer-sz)
                         (type (unsigned-byte 32) tex-d ld lbh lbd cs))
                (when (= cs 0)
                  (return-from nvn-cmd-clear-texture nil))
                (unless is-3d
                  (loop while (and (> lbh 0) (<= lh (ash 8 (- lbh 1)))) do (setq lbh (- lbh 1))))
                (let ((mem (if linear (ash 1 12) (logior (ash lbh 4) (ash lbd 8) (if is-3d (ash 1 16) 0))))
                      (width-reg (if linear (nvn-tex-pitch tex-fmt flags stride lw) lw)))
                  (declare (type (unsigned-byte 32) mem width-reg))
                  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-mme-shadow-ram-control)
                                (mxv :3d set-mme-shadow-ram-control mode method-passthrough))
                  (if (/= cfmt 0)
                      (progn
                        (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-color-clear-value 0) 4)
                        (dotimes (i 4) (nvn-emit-word cb (nr32 (+ rgba (* 4 i)))))
                        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-zt-select) 0)
                        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-ct-select) 1))
                      (progn
                        (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-z-clear-value) (nr32 rgba))
                        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-stencil-clear-value) (logand (nr32 (+ rgba 4)) #xFF))
                        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-ct-select) 0)
                        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-zt-select) 1)))
                  (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d set-surface-clip-horizontal)
                              (ash (logand lw #xFFFF) 16) (ash (logand lh #xFFFF) 16))
                  (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d set-clear-rect-horizontal)
                              (logior (logand x0 #xFFFF) (ash (logand x1 #xFFFF) 16))
                              (logior (logand y0 #xFFFF) (ash (logand y1 #xFFFF) 16)))
                  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-clear-surface-control)
                                (mxw :3d set-clear-surface-control (use-clear-rect true)))
                  (dotimes (k rd)
                    (let ((slice-gpu (if is-3d
                                         (+ base-gpu (nvn-tex-3d-slice-offset tex-fmt flags stride bits tex-w tex-h tex-d level (+ base-layer rz k)))
                                         (+ base-gpu level-off (* (+ base-layer rz k) layer-sz)))))
                      (declare (type (unsigned-byte 64) slice-gpu))
                      (if (/= cfmt 0)
                          (progn
                            (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-color-target-a 0) 7)
                            (nvn-emit-word cb (ldb (byte 8 32) slice-gpu))
                            (nvn-emit-word cb (ldb (byte 32 0) slice-gpu))
                            (nvn-emit-word cb width-reg)
                            (nvn-emit-word cb lh)
                            (nvn-emit-word cb cfmt)
                            (nvn-emit-word cb mem)
                            (nvn-emit-word cb 1))
                          (progn
                            (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-zt-a) 4)
                            (nvn-emit-word cb (ldb (byte 8 32) slice-gpu))
                            (nvn-emit-word cb (ldb (byte 32 0) slice-gpu))
                            (nvn-emit-word cb zfmt)
                            (nvn-emit-word cb mem)
                            (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-zt-size-a) 3)
                            (nvn-emit-word cb lw)
                            (nvn-emit-word cb lh)
                            (nvn-emit-word cb 1)))
                      (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d clear-surface) cs)))
                  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-mme-shadow-ram-control)
                                (mxv :3d set-mme-shadow-ram-control mode method-replay))
                  (if (/= cfmt 0)
                      (progn
                        (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-color-target-a 0) 7)
                        (dotimes (i 7) (nvn-emit-word cb 0)))
                      (progn
                        (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-zt-a) 4)
                        (dotimes (i 4) (nvn-emit-word cb 0))
                        (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-zt-size-a) 3)
                        (dotimes (i 3) (nvn-emit-word cb 0))))
                  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-ct-select) 0)
                  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-zt-select) 0)
                  (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d set-surface-clip-horizontal) 0 0)
                  (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d set-clear-rect-horizontal) 0 0)
                  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-clear-surface-control) 0)
                  (if (/= cfmt 0)
                      (progn
                        (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-color-clear-value 0) 4)
                        (dotimes (i 4) (nvn-emit-word cb 0)))
                      (progn
                        (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-z-clear-value) 0)
                        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-stencil-clear-value) 0)))
                  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-mme-shadow-ram-control)
                                (mxv :3d set-mme-shadow-ram-control mode method-track)))))))))))
  nil)

;;; ---- the hooks ------------------------------------------------------------------------------------------------

(defhook nvn-command-buffer-clear-colori "nvnCommandBufferClearColori"
  :family command-buffer :ret :void :args ((cb :addr) (idx :i32) (rgba :addr) (mask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-const-int* nvn-int) :weak t
  (nvn-cmd-clear-color cb (wrap 32 idx) rgba (wrap 32 mask)))
(defhook nvn-command-buffer-clear-colorui "nvnCommandBufferClearColorui"
  :family command-buffer :ret :void :args ((cb :addr) (idx :i32) (rgba :addr) (mask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-const-uint32_t* nvn-int) :weak t
  (nvn-cmd-clear-color cb (wrap 32 idx) rgba (wrap 32 mask)))
(defhook nvn-command-buffer-clear-buffer "nvnCommandBufferClearBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (addr :u64) (sz :usize) (value :u32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress nvn-size_t nvn-uint32_t)
  (nvn-cmd-clear-buffer cb addr sz value))
(defhook nvn-command-buffer-clear-texture "nvnCommandBufferClearTexture"
  :family command-buffer :ret :void :args ((cb :addr) (tex :addr) (view :addr) (region :addr) (rgba :addr) (mask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-const-float* nvn-int)
  (nvn-cmd-clear-texture cb tex view region rgba (wrap 32 mask)))
(defhook nvn-command-buffer-clear-texturei "nvnCommandBufferClearTexturei"
  :family command-buffer :ret :void :args ((cb :addr) (tex :addr) (view :addr) (region :addr) (rgba :addr) (mask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-const-int* nvn-int)
  (nvn-cmd-clear-texture cb tex view region rgba (wrap 32 mask)))
(defhook nvn-command-buffer-clear-textureui "nvnCommandBufferClearTextureui"
  :family command-buffer :ret :void :args ((cb :addr) (tex :addr) (view :addr) (region :addr) (rgba :addr) (mask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-const-uint32_t* nvn-int)
  (nvn-cmd-clear-texture cb tex view region rgba (wrap 32 mask)))
(defhook nvn-command-buffer-draw-texture "nvnCommandBufferDrawTexture"
  :family command-buffer :ret :void :args ((cb :addr) (handle :u64) (dst :addr) (src :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvntexturehandle nvn-const-nvndrawtextureregion* nvn-const-nvndrawtextureregion*)
  (nvn-cmd-draw-texture cb handle dst src))
(defhook nvn-command-buffer-report-counter "nvnCommandBufferReportCounter"
  :family command-buffer :ret :void :args ((cb :addr) (counter :i32) (addr :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvncountertype nvn-nvnbufferaddress)
  (nvn-cmd-report-counter cb (wrap 32 counter) addr))
(defhook nvn-command-buffer-report-value "nvnCommandBufferReportValue"
  :family command-buffer :ret :void :args ((cb :addr) (value :u32) (addr :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-uint32_t nvn-nvnbufferaddress)
  (nvn-cmd-report-value cb value addr))
(defhook nvn-command-buffer-reset-counter "nvnCommandBufferResetCounter"
  :family command-buffer :ret :void :args ((cb :addr) (counter :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvncountertype)
  (nvn-cmd-reset-counter cb (wrap 32 counter)))
(defhook nvn-command-buffer-begin-transform-feedback "nvnCommandBufferBeginTransformFeedback"
  :family command-buffer :ret :void :args ((cb :addr) (control :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress)
  (nvn-cmd-transform-feedback-ctl cb 0 control))
(defhook nvn-command-buffer-end-transform-feedback "nvnCommandBufferEndTransformFeedback"
  :family command-buffer :ret :void :args ((cb :addr) (control :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress)
  (nvn-cmd-transform-feedback-ctl cb 1 control))
(defhook nvn-command-buffer-pause-transform-feedback "nvnCommandBufferPauseTransformFeedback"
  :family command-buffer :ret :void :args ((cb :addr) (control :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress)
  (nvn-cmd-transform-feedback-ctl cb 2 control))
(defhook nvn-command-buffer-resume-transform-feedback "nvnCommandBufferResumeTransformFeedback"
  :family command-buffer :ret :void :args ((cb :addr) (control :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress)
  (nvn-cmd-transform-feedback-ctl cb 3 control))
(defhook nvn-command-buffer-copy-commands "nvnCommandBufferCopyCommands"
  :family command-buffer :ret :void :args ((cb :addr) (n :i32) (handles :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-const-nvncommandhandle*)
  (nvn-cmd-copy-commands cb n handles))
(defhook nvn-command-buffer-downsample "nvnCommandBufferDownsample"
  :family command-buffer :ret :void :args ((cb :addr) (s :addr) (d :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexture* nvn-const-nvntexture*)
  (nvn-cmd-downsample cb s 0 d 0))
(defhook nvn-command-buffer-downsample-texture-view "nvnCommandBufferDownsampleTextureView"
  :family command-buffer :ret :void :args ((cb :addr) (s :addr) (sv :addr) (d :addr) (dv :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvntexture* nvn-const-nvntextureview*)
  (nvn-cmd-downsample cb s sv d dv))
(defhook nvn-command-buffer-tiled-downsample "nvnCommandBufferTiledDownsample"
  :family command-buffer :ret :void :args ((cb :addr) (s :addr) (d :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexture* nvn-const-nvntexture*)
  (nvn-cmd-downsample cb s 0 d 0))
(defhook nvn-command-buffer-tiled-downsample-texture-view "nvnCommandBufferTiledDownsampleTextureView"
  :family command-buffer :ret :void :args ((cb :addr) (s :addr) (sv :addr) (d :addr) (dv :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvntexture* nvn-const-nvntextureview*)
  (nvn-cmd-downsample cb s sv d dv))

(defhook nvn-command-buffer-draw-arrays-indirect "nvnCommandBufferDrawArraysIndirect"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (ind :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-nvnbufferaddress) :weak t
  (nvn-ctl-write-ind cb +nvn-ind-arrays+ (wrap 32 prim) 0 ind 0 0 1 0))
(defhook nvn-command-buffer-draw-elements-indirect "nvnCommandBufferDrawElementsIndirect"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (ty :i32) (ib :u64) (ind :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-nvnindextype nvn-nvnbufferaddress nvn-nvnbufferaddress) :weak t
  (nvn-ctl-write-ind cb +nvn-ind-elements+ (wrap 32 prim) (wrap 32 ty) ind ib 0 1 0))
(defhook nvn-command-buffer-multi-draw-arrays-indirect-count "nvnCommandBufferMultiDrawArraysIndirectCount"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (ind :u64) (count :u64) (mx :i32) (stride :isize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-nvnbufferaddress nvn-nvnbufferaddress nvn-int nvn-ptrdiff_t) :weak t
  (when (> mx 0)
    (nvn-ctl-write-ind cb +nvn-ind-multi-arrays+ (wrap 32 prim) 0 ind 0 count (wrap 32 mx)
                       (wrap 32 (max 0 stride)))))
(defhook nvn-command-buffer-multi-draw-elements-indirect-count "nvnCommandBufferMultiDrawElementsIndirectCount"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (ty :i32) (ib :u64) (ind :u64) (count :u64) (mx :i32) (stride :isize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-nvnindextype nvn-nvnbufferaddress nvn-nvnbufferaddress nvn-nvnbufferaddress nvn-int nvn-ptrdiff_t) :weak t
  (when (> mx 0)
    (nvn-ctl-write-ind cb +nvn-ind-multi-elements+ (wrap 32 prim) (wrap 32 ty) ind ib count (wrap 32 mx)
                       (wrap 32 (max 0 stride)))))
(defhook nvn-command-buffer-dispatch-compute-indirect "nvnCommandBufferDispatchComputeIndirect"
  :family command-buffer :ret :void :args ((cb :addr) (ind :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress)
  (nvn-cmd-dispatch-compute-indirect cb ind))
(defhook nvn-command-buffer-draw-transform-feedback "nvnCommandBufferDrawTransformFeedback"
  :family command-buffer :ret :void :args ((cb :addr) (prim :i32) (control :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvndrawprimitive nvn-nvnbufferaddress)
  (nvn-cmd-draw-transform-feedback cb (wrap 32 prim) control))
(defun nvn-cmd-draw-mesh-tasks (cb first count)
  "launch COUNT mesh/task workgroups starting at FIRST on GA10F (UNVERIFIED on retail hardware)"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) first count))
  (mx-model-case
   (:ga10f
    (when (and (/= cb 0) (>= first 0) (> count 0))
      (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-mesh-control) 1)
      (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d draw-vertex-array-begin-end-a) (wrap 32 first) (wrap 32 count))))
   (t (nvn-cmd-not-run 59 2)))
  nil)

(defun nvn-cmd-draw-mesh-tasks-3d (cb x y z)
  "launch X*Y*Z 3D mesh/task workgroups on GA10F (UNVERIFIED on retail hardware)"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) x y z))
  (mx-model-case
   (:ga10f
    (when (and (/= cb 0) (> x 0) (> y 0) (> z 0))
      (let* ((prod (* (the (unsigned-byte 64) (wrap 32 x)) (wrap 32 y) (wrap 32 z)))
             (cnt (if (> prod #x7FFFFFFF) #x7FFFFFFF (wrap 32 prod))))
        (declare (type (unsigned-byte 64) prod) (type (unsigned-byte 32) cnt))
        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-mesh-control) 1)
        (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d draw-vertex-array-begin-end-a) 0 cnt))))
   (t (nvn-cmd-not-run 59 2)))
  nil)

(defun nvn-cmd-draw-mesh-tasks-indirect (cb is-3d ind count-gva max-count stride)
  "record an indirect/multi-indirect GA10F mesh task draw for submit-time expansion (UNVERIFIED on retail hardware)"
  (declare (type (unsigned-byte 64) cb ind count-gva) (type (unsigned-byte 32) is-3d)
           (type (signed-byte 32) max-count) (type (signed-byte 64) stride))
  (mx-model-case
   (:ga10f
    (when (and (/= cb 0) (/= ind 0) (> max-count 0))
      (let ((step (if (and (> stride 0) (<= stride #x7FFFFFFF)) (wrap 32 stride) 0)))
        (declare (type (unsigned-byte 32) step))
        (nvn-ctl-write-ind cb +nvn-ind-mesh+ is-3d 0 ind 0 count-gva (wrap 32 max-count) step))))
   (t (nvn-cmd-not-run 59 2)))
  nil)

(defhook nvn-command-buffer-draw-mesh-tasks "nvnCommandBufferDrawMeshTasks"
  :family command-buffer :ret :void :args ((cb :addr) (first :i32) (count :i32))
  (nvn-cmd-draw-mesh-tasks cb first count))
(defhook nvn-command-buffer-draw-mesh-tasks3-d "nvnCommandBufferDrawMeshTasks3D"
  :family command-buffer :ret :void :args ((cb :addr) (x :i32) (y :i32) (z :i32))
  (nvn-cmd-draw-mesh-tasks-3d cb x y z))
(defhook nvn-command-buffer-draw-mesh-tasks-indirect "nvnCommandBufferDrawMeshTasksIndirect"
  :family command-buffer :ret :void :args ((cb :addr) (ind :u64))
  (nvn-cmd-draw-mesh-tasks-indirect cb 0 ind 0 1 8))
(defhook nvn-command-buffer-draw-mesh-tasks3-dindirect "nvnCommandBufferDrawMeshTasks3DIndirect"
  :family command-buffer :ret :void :args ((cb :addr) (ind :u64))
  (nvn-cmd-draw-mesh-tasks-indirect cb 1 ind 0 1 12))
(defhook nvn-command-buffer-multi-draw-mesh-tasks-indirect "nvnCommandBufferMultiDrawMeshTasksIndirect"
  :family command-buffer :ret :void :args ((cb :addr) (ind :u64) (n :i32) (stride :i64))
  (nvn-cmd-draw-mesh-tasks-indirect cb 0 ind 0 n stride))
(defhook nvn-command-buffer-multi-draw-mesh-tasks3-dindirect "nvnCommandBufferMultiDrawMeshTasks3DIndirect"
  :family command-buffer :ret :void :args ((cb :addr) (ind :u64) (n :i32) (stride :i64))
  (nvn-cmd-draw-mesh-tasks-indirect cb 1 ind 0 n stride))
(defhook nvn-command-buffer-multi-draw-mesh-tasks-indirect-count "nvnCommandBufferMultiDrawMeshTasksIndirectCount"
  :family command-buffer :ret :void :args ((cb :addr) (ind :u64) (count :u64) (mx :i32) (stride :i64))
  (nvn-cmd-draw-mesh-tasks-indirect cb 0 ind count mx stride))
(defhook nvn-command-buffer-multi-draw-mesh-tasks3-dindirect-count "nvnCommandBufferMultiDrawMeshTasks3DIndirectCount"
  :family command-buffer :ret :void :args ((cb :addr) (ind :u64) (count :u64) (mx :i32) (stride :i64))
  (nvn-cmd-draw-mesh-tasks-indirect cb 1 ind count mx stride))
(defun nvn-cmd-push-constants (cb sub table off bytes data)
  "emit GA10F root-table selector and inline words for PushGraphicsConstants/PushComputeConstants"
  (declare (type (unsigned-byte 64) cb data) (type (unsigned-byte 32) sub)
           (type (signed-byte 32) table off bytes))
  (if (= os.horizon:+nvn-push-constants+ 0)
      (nvn-cmd-not-run 60 3)
      (when (and (/= cb 0) (/= data 0) (>= off 0) (< off 256) (>= bytes 4))
        (let* ((at (logand (the (unsigned-byte 32) off) #xFC))
               (room (- 256 at))
               (clamped (min (the (unsigned-byte 32) bytes) room))
               (words (ash clamped -2)))
          (declare (type (unsigned-byte 32) at room clamped words))
          (when (> words 0)
            (nvn-emit-1 cb sub +nvn-meth-root-table-sel+
                        (logior (logand (the (unsigned-byte 32) table) 7)
                                (ash (logand (the (unsigned-byte 32) off) #xFF) 8)))
            (nvn-emit-noninc cb sub +nvn-meth-load-root-table+ words)
            (dotimes (i words)
              (nvn-emit-word cb (nr32 (+ data (the (unsigned-byte 64) (ash i 2))))))))))
  nil)

(defhook nvn-command-buffer-push-graphics-constants "nvnCommandBufferPushGraphicsConstants"
  :family command-buffer :ret :void :args ((cb :addr) (table :i32) (off :i32) (bytes :i32) (data :addr))
  (nvn-cmd-push-constants cb +nvn-sub-3d+ table off bytes data))
(defhook nvn-command-buffer-push-compute-constants "nvnCommandBufferPushComputeConstants"
  :family command-buffer :ret :void :args ((cb :addr) (table :i32) (off :i32) (bytes :i32) (data :addr))
  (nvn-cmd-push-constants cb +nvn-sub-compute+ table off bytes data))
(defhook nvn-command-buffer-bind-acceleration-structure "nvnCommandBufferBindAccelerationStructure"
  :family command-buffer :ret :void :args ((cb :addr))
  (nvn-cmd-not-run 62 5))
(defhook nvn-command-buffer-build-acceleration-structures "nvnCommandBufferBuildAccelerationStructures"
  :family command-buffer :ret :void :args ((cb :addr))
  (nvn-cmd-not-run 62 5))
(defhook nvn-command-buffer-compact-acceleration-structure "nvnCommandBufferCompactAccelerationStructure"
  :family command-buffer :ret :void :args ((cb :addr))
  (nvn-cmd-not-run 62 5))
