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
             (setf (reg-3d ch set-stream-output) 0))
        (setf (symbol-function 'present:progs-fast-hit-p) orig-fast
              (symbol-function 'mx-vk-draw) orig-vk-draw
              (symbol-function 'mx-uma-finish) orig-uma
              (symbol-function 'present:host-vkp-has-draw-indirect-first-instance) orig-fi)))
    (present:present-close)
    (if (= *t-fail* 0)
        (format t "PASS: nx_indirect_vk~%")
        (error "nx_indirect_vk failed (~D)" *t-fail*))))

(run-nx-indirect-vk-tests)
