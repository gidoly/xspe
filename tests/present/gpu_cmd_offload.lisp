;;;; gpu_cmd_offload.lisp - defhost trace tests for indirect draw, conditional rendering / predication,
;;;; topology expansion refusal, and GPU-to-GPU DMA buffer copy.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun find-trace (tag)
  (let ((out nil))
    (dolist (ev (reverse *present-dx12-trace*))
      (when (and (consp ev) (string= (car ev) tag))
        (push ev out)))
    (nreverse out)))

(defun gpu-cmd-offload-main ()
  (let ((p *present*) (g (make-gfx)))
    (present-open 64 64 2)
    (present-frame p)
    ;; Seed an active pipeline so present-draw-call records draw commands through the defhost trace.
    (setf (pr-pipeline p) 1)
    (setf (gfx-ref g primitive topology) (gfx-code topology triangle-list))

    ;; 1. DX12 topology expansion guard (triangle-fan & indexed triangle-strip with restart must fall back)
    (check "expand triangle-list"
           (not (null (present-dx12-expand-topology-p (gfx-code topology triangle-list) 0 0))) nil)
    (check "expand triangle-fan"
           (not (null (present-dx12-expand-topology-p (gfx-code topology triangle-fan) 0 0))) t)
    (check "expand indexed tri-strip no-restart"
           (not (null (present-dx12-expand-topology-p (gfx-code topology triangle-strip) 1 0))) nil)
    (check "expand indexed tri-strip with-restart"
           (not (null (present-dx12-expand-topology-p (gfx-code topology triangle-strip) 1 1))) t)

    ;; 2. Indirect draw emits execute-indirect trace; draw-count=0 is a clean no-op
    (setq *present-dx12-trace* (list :start))
    (gfx-condition g (gfx-code condition-mode always) 0 0 0 0)
    (gfx-draw-indirect g (gfx-code draw-kind indirect) 2 256 1 16)
    (check "indirect draw rc" (present-draw-call g 0 1 0 0 0 0 0 0 1 1) 1)
    (check "indirect draw trace" (find-trace "execute-indirect")
           '(("execute-indirect" 0 2 256 0 0 1 16)))

    (setq *present-dx12-trace* (list :start))
    (gfx-draw-indirect g (gfx-code draw-kind indirect) 2 256 0 16)
    (check "indirect draw-count=0 rc" (present-draw-call g 0 1 0 0 0 0 0 0 1 1) 1)
    (check "indirect draw-count=0 no-op" (find-trace "execute-indirect") nil)

    ;; A flush after staging invalidates even a well-formed indirect draw.
    (gfx-draw-indirect g (gfx-code draw-kind indirect) 1 256 1 16)
    (setf (gfx-ref g draw upload-stamp) (+ (pr-uploads p) 2))
    (unless (and (= (present-draw-call g 0 1 0 0 0 0 0 0 1 1) 0)
                 (null (find-trace "execute-indirect")))
      (error "stale upload submitted"))

    ;; 3. MultiDrawIndexedIndirectCount with custom ByteStride=32
    (setq *present-dx12-trace* (list :start))
    (gfx-draw-indirect-count g (gfx-code draw-kind indexed-indirect) 2 512 2 64 4 32)
    (check "multi-indirect-count rc" (present-draw-call g 0 1 0 0 1 0 0 0 1 1) 1)
    (check "multi-indirect-count trace" (find-trace "execute-indirect")
           '(("execute-indirect" 1 2 512 2 64 4 32)))

    ;; 4. Conditional rendering: predication set before draw and cleared after draw (ordering + zero leak)
    (setq *present-dx12-trace* (list :start))
    (gfx-condition g (gfx-code condition-mode non-zero) 0 #x10000 2 128)
    (gfx-draw-indirect g (gfx-code draw-kind indirect) 2 256 1 16)
    (check "predicated indirect rc" (present-draw-call g 0 1 0 0 0 0 0 0 1 1) 1)
    (let ((seq nil))
      (dolist (ev (reverse *present-dx12-trace*))
        (when (and (consp ev) (or (string= (car ev) "set-predication")
                                  (string= (car ev) "execute-indirect")))
          (push ev seq)))
      (check "predication bracket order" (nreverse seq)
             '(("set-predication" 2 128 0)
               ("execute-indirect" 0 2 256 0 0 1 16)
               ("set-predication" 0 0 0))))

    ;; 5. condition-mode never skips draw completely with zero predication or draw calls
    (setq *present-dx12-trace* (list :start))
    (gfx-condition g (gfx-code condition-mode never) 0 0 0 0)
    (gfx-draw-indirect g (gfx-code draw-kind indirect) 2 256 1 16)
    (check "condition never rc" (present-draw-call g 0 1 0 0 0 0 0 0 1 1) 1)
    (check "condition never skips predication" (find-trace "set-predication") nil)
    (check "condition never skips draw" (find-trace "execute-indirect") nil)

    ;; 6. GPU-to-GPU DMA linear buffer copy trace
    (setq *present-dx12-trace* (list :start))
    (check "copy-ssbo rc" (host-dx12p-copy-ssbo 4096 1024 512) 1)
    (check "copy-ssbo trace" (find-trace "copy-ssbo")
           '(("copy-ssbo" 4096 1024 512)))

    ;; 7. Short direct draw (36 vertices) followed by indirect draw over a >1 MiB vertex buffer
    ;;    must be refused (return 0) rather than truncating to 36 * stride bytes.
    (setq *dx12-vpad-mask* 0 *dx12-vrepack-count* 0 *dx12-vrepack-dst-mask* 0)
    (gfx-draw g (gfx-code draw-kind direct) 36 1 0 0 0)
    (setf (gfx-ref g vertex-binding count) 1
          (gfx-ref g vertex-binding 0 stride) 32
          (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
          (gfx-ref g vertex-binding 0 divisor) 1
          (gfx-ref g vertex-buffer 0 address) #x100000
          (gfx-ref g vertex-buffer 0 size) (* 4 1024 1024))
    (gfx-draw-indirect g (gfx-code draw-kind indirect) 2 256 1 16)
    (check "indirect vb >1MiB refused" (present-stage-input-buffers p g 1) 0)

    ;; 8. Indirect draw with instance divisor /= 1 must be refused even for a small VB (<= 1 MiB).
    (setf (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate instance)
          (gfx-ref g vertex-binding 0 divisor) 2
          (gfx-ref g vertex-buffer 0 size) 256)
    (check "indirect divisor=2 refused" (present-stage-input-buffers p g 1) 0)
    (setf (gfx-ref g vertex-binding 0 divisor) 0)
    (check "indirect divisor=0 refused" (present-stage-input-buffers p g 1) 0)

    ;; 9. Small VB (<= 1 MiB) with divisor=1 stays on the indirect fast path when resident.
    (setf (gfx-ref g vertex-binding 0 divisor) 1
          (gfx-ref g vertex-buffer 0 address) #x200000
          (gfx-ref g vertex-buffer 0 size) 256)
    (gfx-win-wb-record #x200000 256 1024)
    (check "indirect small vb divisor=1 ok" (present-stage-input-buffers p g 1) 1)

    (present-close)
    (format t "PASS present_gpu_cmd_offload_dx12~%")))

(gpu-cmd-offload-main)
