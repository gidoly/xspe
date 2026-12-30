;;;; nx_indirect_vk.lisp - End-to-end Vulkan mx-try-gpu-indirect tests (indexed refusal,
;;;; drawIndirectFirstInstance feature gating, stream-out refusal, and mx-uma-finish cleanup).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *t-fail* 0)
(defvar *t-uma-finishes* 0)

(defun t-check (name got want)
  (unless (equal got want)
    (setq *t-fail* (+ *t-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(defun run-nx-indirect-vk-tests ()
  (when (and (find-package :isa.vk) (find-symbol "MAKE-VK-MODEL" :isa.vk))
    (let ((model (funcall (find-symbol "MAKE-VK-MODEL" :isa.vk))))
      (set (find-symbol "*PRESENT-ARENA*" :present)
           (funcall (find-symbol "VKM-ARENA" :isa.vk) model))
      (set (find-symbol "*VK-REFERENCE-MODEL*" :isa.vk) model)))
  (maxwell-reset)
  (gmmu-reset)
  (let* ((va-vs  #x10000000) (pa-vs  #x100000000)
         (va-ind #x10010000) (pa-ind #x100010000)
         (va-ib  #x10020000) (pa-ib  #x100020000)
         (va-cnt #x10030000) (pa-cnt #x100030000)
         (ch (maxwell-channel-open))
         (open-rc (present:present-open 64 64 2))
         (p present:*present*))
    (t-check "present-open rc" open-rc 0)
    (t-check "presenter opened" (if (and p (/= (present:pr-open p) 0)) 1 0) 1)
    (gmmu-map va-vs pa-vs #x10000 0)
    (gmmu-map va-ind pa-ind #x10000 0)
    (gmmu-map va-ib pa-ib #x10000 0)
    (gmmu-map va-cnt pa-cnt #x10000 0)
    ;; Zero SPH at va-vs: no VertexId/InstanceId reads, valid single-part VS at slot 1.
    (dotimes (w 32) (core:wmem-write 32 (+ pa-vs (* w 4)) 0))
    (setf (reg-3d ch set-program-region-a) (ldb (byte 32 32) va-vs)
          (reg-3d ch set-program-region-b) (ldb (byte 32 0) va-vs)
          (reg-3d ch set-pipeline-shader 0) 0
          (reg-3d ch set-pipeline-shader 1) 1
          (reg-3d ch set-pipeline-program 1) 0
          (reg-3d ch set-global-base-vertex-index) 0
          (reg-3d ch set-global-base-instance-index) 0
          (reg-3d ch set-stream-output) 0)
    ;; Write a valid non-indexed indirect record (vertexCount=6, instanceCount=1, firstVertex=0, firstInstance=2)
    (core:wmem-write 32 (+ pa-ind 0) 6)
    (core:wmem-write 32 (+ pa-ind 4) 1)
    (core:wmem-write 32 (+ pa-ind 8) 0)
    (core:wmem-write 32 (+ pa-ind 12) 2)
    (core:wmem-write 32 pa-cnt 1)
    ;; Seed a valid cached VS entry in *PROGS* with CB0 mask = 0 and a matching fast-hit slot.
    (let ((pg present:*progs*)
          (vstage (gfx-code shade-stage vertex)))
      (setf (aref (present::pgc-address pg) 0) va-vs
            (aref (present::pgc-prefix pg) 0) 0
            (aref (present::pgc-key pg) 0) vstage
            (aref (present::pgc-handle pg) 0) 1
            (aref (present::pgc-mask pg) 0) 0))
    (let ((orig-fast (symbol-function 'present:progs-fast-hit-p))
          (orig-vk-draw (symbol-function 'mx-vk-draw))
          (orig-uma (symbol-function 'mx-uma-finish))
          (orig-fi (symbol-function 'present:host-vkp-has-draw-indirect-first-instance)))
      (unwind-protect
           (progn
             (setf (symbol-function 'present:progs-fast-hit-p) (lambda (i) (if (= i 0) 1 0)))
             (setf (symbol-function 'mx-vk-draw)
                   (lambda (pr c)
                     (declare (ignore pr c))
                     (setq *mx-vk-drawn* (+ *mx-vk-drawn* 1))
                     nil))
             (setf (symbol-function 'mx-uma-finish)
                   (lambda (pr)
                     (declare (ignore pr))
                     (setq *t-uma-finishes* (+ *t-uma-finishes* 1))
                     nil))
             ;; 1. Simulate a short 36-index draw (72 bytes) then refuse indexed indirect draws (kind 1 and 3)
             ;;    so CPU nvn-exec-indirect sets the real per-draw index range instead of reusing 72 bytes.
             (setf (reg-3d ch set-index-buffer-a) (ldb (byte 32 32) va-ib)
                   (reg-3d ch set-index-buffer-b) (ldb (byte 32 0) va-ib)
                   (reg-3d ch set-index-buffer-c) (ldb (byte 32 32) (+ va-ib 71))
                   (reg-3d ch set-index-buffer-d) (ldb (byte 32 0) (+ va-ib 71)))
             (setq *mx-indirect-draws-gpu* 0 *t-uma-finishes* 0)
             (t-check "indexed indirect (kind=1) refused"
                      (mx-try-gpu-indirect ch 1 4 1 va-ind va-ib 0 1 20) nil)
             (t-check "multi indexed indirect (kind=3) refused"
                      (mx-try-gpu-indirect ch 3 4 1 va-ind va-ib va-cnt 2 20) nil)
             (t-check "indexed refusals do not bump counter" *mx-indirect-draws-gpu* 0)
             ;; 2. Non-indexed indirect draw succeeds when drawIndirectFirstInstance is supported, and calls mx-uma-finish.
             (setf (symbol-function 'present:host-vkp-has-draw-indirect-first-instance) (lambda () 1))
             (t-check "non-indexed indirect succeeds"
                      (mx-try-gpu-indirect ch 0 4 0 va-ind 0 0 1 16) t)
             (t-check "non-indexed bumps counter" *mx-indirect-draws-gpu* 1)
             (t-check "non-indexed sets gfx draw kind"
                      (gfx-ref *mx-gfx* draw kind) (gfx-code draw-kind indirect))
             (t-check "non-indexed calls mx-uma-finish" *t-uma-finishes* 1)
             ;; 3. Missing drawIndirectFirstInstance refuses the fast path cleanly.
             (setf (symbol-function 'present:host-vkp-has-draw-indirect-first-instance) (lambda () 0))
             (t-check "missing drawIndirectFirstInstance refused"
                      (mx-try-gpu-indirect ch 0 4 0 va-ind 0 0 1 16) nil)
             (t-check "missing feature does not bump counter" *mx-indirect-draws-gpu* 1)
             (t-check "missing feature does not call mx-uma-finish" *t-uma-finishes* 1)
             ;; 4. Stream-out enabled refuses the fast path cleanly.
             (setf (symbol-function 'present:host-vkp-has-draw-indirect-first-instance) (lambda () 1))
             (setf (reg-3d ch set-stream-output) 1)
             (t-check "stream-out enabled refused"
                      (mx-try-gpu-indirect ch 0 4 0 va-ind 0 0 1 16) nil)
             (setf (reg-3d ch set-stream-output) 0)
             ;; 4b. Single-draw indirect whose VS reads CB0 (mask=1) succeeds on GPU by patching CB0+#x640/#x644
             ;;     in gfx-win-wb without CPU readback; multi-draw with CB0 or missing CB0 still refuses.
             (setf (aref (present::pgc-mask present:*progs*) 0) 1)
             (setf (aref *mx-cb-addr* (* ch 90)) 0
                   (aref *mx-cb-size* (* ch 90)) 0)
             (t-check "cb0-reading indirect without bound cb0 refused"
                      (mx-try-gpu-indirect ch 0 4 0 va-ind 0 0 1 16) nil)
             (let ((va-cb0 #x10040000)
                   (pa-cb0 #x100040000))
               (gmmu-map va-cb0 pa-cb0 #x10000 0)
               (core:wmem-write 32 (+ pa-cb0 #x640) 0)
               (core:wmem-write 32 (+ pa-cb0 #x644) 0)
               (setf (aref *mx-cb-addr* (* ch 90)) va-cb0
                     (aref *mx-cb-size* (* ch 90)) #x800)
               (t-check "cb0-reading multi-draw indirect refused"
                        (mx-try-gpu-indirect ch 2 4 0 va-ind 0 va-cnt 2 16) nil)
               (t-check "cb0-reading single-draw indirect succeeds on GPU"
                        (mx-try-gpu-indirect ch 0 4 0 va-ind 0 0 1 16) t)
               (t-check "cb0-reading single-draw bumps counter" *mx-indirect-draws-gpu* 2)
               (t-check "cb0+#x640 patched in gfx-win-wb"
                        (/= (present:gfx-win-wb-locate (+ va-cb0 #x640) 8) #xFFFFFFFF) t)
               ;; Follow-up LOAD_CONSTANT_BUFFER writing (0, 0) matching WMEM must still prune gfx-win-wb
               ;; and bump *mx-cb-mem-gen* (Bug #1 regression guard).
               (setf (reg-3d ch set-constant-buffer-selector-a) #x800
                     (reg-3d ch set-constant-buffer-selector-b) (ldb (byte 8 32) va-cb0)
                     (reg-3d ch set-constant-buffer-selector-c) (ldb (byte 32 0) va-cb0)
                     (reg-3d ch load-constant-buffer-offset) #x640)
               (let ((gen0 *mx-cb-mem-gen*)
                     (pa-src #x100050000))
                 (core:wmem-write 32 pa-src 0)
                 (core:wmem-write 32 (+ pa-src 4) 0)
                 (t-check "cb-burst (0,0) consumes 2 words"
                          (mx-3d-cb-burst ch (mxr :3d load-constant-buffer 0) +pb-increasing+ 0 0 pa-src 2) 2)
                 (t-check "cb-burst (0,0) pruned gfx-win-wb"
                          (present:gfx-win-wb-overlaps-p (+ va-cb0 #x640) 8) 0)
                 (t-check "cb-burst (0,0) bumped cb-mem-gen" (> *mx-cb-mem-gen* gen0) t)
                 (t-check "cb-burst (0,0) wmem #x640=0" (core:wmem-read 32 (+ pa-cb0 #x640)) 0)
                 (t-check "cb-burst (0,0) wmem #x644=0" (core:wmem-read 32 (+ pa-cb0 #x644)) 0)
                 ;; Re-patch via indirect, then overwrite with (42, 99) via cb-burst: must prune & write (42, 99)
                 (t-check "cb0-reading single-draw re-patch succeeds"
                          (mx-try-gpu-indirect ch 0 4 0 va-ind 0 0 1 16) t)
                 (setf (reg-3d ch load-constant-buffer-offset) #x640)
                 (core:wmem-write 32 pa-src 42)
                 (core:wmem-write 32 (+ pa-src 4) 99)
                 (let ((gen1 *mx-cb-mem-gen*))
                   (t-check "cb-burst (42,99) consumes 2 words"
                            (mx-3d-cb-burst ch (mxr :3d load-constant-buffer 0) +pb-increasing+ 0 0 pa-src 2) 2)
                   (t-check "cb-burst (42,99) pruned gfx-win-wb"
                            (present:gfx-win-wb-overlaps-p (+ va-cb0 #x640) 8) 0)
                   (t-check "cb-burst (42,99) bumped cb-mem-gen" (> *mx-cb-mem-gen* gen1) t)
                   (t-check "cb-burst (42,99) wmem #x640=42" (core:wmem-read 32 (+ pa-cb0 #x640)) 42)
                   (t-check "cb-burst (42,99) wmem #x644=99" (core:wmem-read 32 (+ pa-cb0 #x644)) 99))))
             (setf (aref (present::pgc-mask present:*progs*) 0) 0)
             ;; 5. Vulkan present-draw refuses indirect draws after a 36-vertex direct draw when an active
             ;;    vertex buffer exceeds 1 MiB (not SO-resident) or has an instance divisor /= 1.
             (let ((g (core:make-gfx))
                   (vfmt (loop for k below 1024
                               for c = (mx-vertex-texfmt k)
                               when (and (/= c 0)
                                         (/= (present::vk-format-of c :vertex) 0)
                                         (= (present::vk-format-transform c :vertex) 0))
                               return c)))
               (t-check "found native vk vertex format" (not (null vfmt)) t)
               (setf (gfx-ref g viewport 0 x) 0.0
                     (gfx-ref g viewport 0 y) 0.0
                     (gfx-ref g viewport 0 width) 64.0
                     (gfx-ref g viewport 0 height) 64.0
                     (gfx-ref g viewport 0 min-depth) 0.0
                     (gfx-ref g viewport 0 max-depth) 1.0
                     (gfx-ref g scissor 0 width) 64
                     (gfx-ref g scissor 0 height) 64
                     (gfx-ref g primitive topology) (gfx-code topology triangle-list)
                     (gfx-ref g vertex-binding count) 1
                     (gfx-ref g vertex-binding 0 stride) 32
                     (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
                     (gfx-ref g vertex-binding 0 divisor) 1
                     (gfx-ref g vertex-attribute 0 enable) 1
                     (gfx-ref g vertex-attribute 0 binding) 0
                     (gfx-ref g vertex-attribute 0 offset) 0
                     (gfx-ref g vertex-attribute 0 format) vfmt
                     (gfx-ref g vertex-buffer 0 address) va-ind
                     (gfx-ref g vertex-buffer 0 size) (+ (present::present-vb-cap p) 64))
               (core:gfx-draw g (gfx-code draw-kind direct) 36 1 0 0 0)
               (core:gfx-draw-indirect g (gfx-code draw-kind indirect) 1 0 1 16)
               (t-check "vk indirect vb >cap guard"
                        (present::present-draw-indirect-verts-ok-p p g 1) nil)
               (t-check "vk indirect vb >cap refused"
                        (present::present-draw p g 1 2) 0)
               (setf (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate instance)
                     (gfx-ref g vertex-binding 0 divisor) 2
                     (gfx-ref g vertex-buffer 0 size) 256)
               (t-check "vk indirect divisor=2 guard"
                        (present::present-draw-indirect-verts-ok-p p g 1) nil)
               (t-check "vk indirect divisor=2 refused"
                        (present::present-draw p g 1 2) 0)
               (setf (gfx-ref g vertex-binding 0 divisor) 0)
               (t-check "vk indirect divisor=0 guard"
                        (present::present-draw-indirect-verts-ok-p p g 1) nil)
               (t-check "vk indirect divisor=0 refused"
                        (present::present-draw p g 1 2) 0)
               (setf (gfx-ref g vertex-binding 0 divisor) 1)
               (t-check "vk indirect small vb divisor=1 guard ok"
                        (present::present-draw-indirect-verts-ok-p p g 1) t)))
        (setf (symbol-function 'present:progs-fast-hit-p) orig-fast
              (symbol-function 'mx-vk-draw) orig-vk-draw
              (symbol-function 'mx-uma-finish) orig-uma
              (symbol-function 'present:host-vkp-has-draw-indirect-first-instance) orig-fi)))
    (present:present-close)
    (if (= *t-fail* 0)
        (format t "PASS: nx_indirect_vk~%")
        (error "nx_indirect_vk failed (~D)" *t-fail*))))

(run-nx-indirect-vk-tests)
