;; A draw's vertex buffers and constant buffers (src/dev/gpu/nvgpu/cbuf.lisp, src/core/gfx/input.lisp, the Switch's
;; PRESENT-GUEST-PUT in src/sys/nx/gpuvk.lisp) on the reference device: channel 0's methods bind constant buffers
;; and set two vertex streams, the 3D state is derived, and the presenter stages the buffers by GPU address into the
;; upload space. The lines give each buffer's place in the upload space.
;;
;;   GPU #x100000..#x10FFFF maps guest #x1000000000; GPU #x110000 maps guest #x1000200000 (one page: a buffer
;;   that crosses it is two copies); GPU #x200000 is not mapped.
;;   stream 0: #x100000 to #x1000FF (256 bytes, stride 16); stream 2: #x10FF80 to #x11007F (crosses the page);
;;   stream 1: off. Constant buffers: the selector at #x104000 (#x100 bytes) to the vertex group's slot 0, then
;;   #x200000 (#x40 bytes, not mapped: zeros, counted) to the fragment group's slot 3, the vertex group's slot 1
;;   bound then freed, and slot 18 (no slot: nothing).

(in-package :dev.gpu.nvgpu)

(defun present-mxinput-run ()
  (host-wmem-reserve 39)
  (let ((model (isa.vk:make-vk-model)))
    (setq present:*present-arena* (isa.vk:vkm-arena model)
          isa.vk:*vk-reference-model* model)
    (flet ((mxm (m v) (mx-3d-method 0 m v 1)))
      (maxwell-reset)
      (gmmu-map #x100000 #x1000000000 #x10000 0)
      (gmmu-map #x110000 #x1000200000 #x1000 0)

      ;; streams 0 and 2
      (mxm #x700 (logior 16 (ash 1 12))) (mxm #x701 0) (mxm #x702 #x100000)
      (mxm #x7C0 0) (mxm #x7C1 #x1000FF)
      (mxm (+ #x700 8) (logior 32 (ash 1 12))) (mxm (+ #x701 8) 0) (mxm (+ #x702 8) #x10FF80)
      (mxm (+ #x7C0 4) 0) (mxm (+ #x7C1 4) #x11007F)
      ;; constant buffers
      (mxm #x8E0 #x100) (mxm #x8E1 0) (mxm #x8E2 #x104000)
      (mxm #x904 (logior 1 (ash 0 4)))                 ; vertex group, slot 0
      (mxm #x904 (logior 1 (ash 1 4)))                 ; vertex group, slot 1
      (mxm #x904 (logior 0 (ash 1 4)))                 ; ... freed
      (mxm #x904 (logior 1 (ash 18 4)))                ; slot 18: none
      (mxm #x8E0 #x40) (mxm #x8E1 0) (mxm #x8E2 #x200000)
      (mxm (+ #x904 (* 8 4)) (logior 1 (ash 3 4)))     ; fragment group, slot 3

      (mx-3d-derive 0 (gfx-code topology triangle-list))
      (present:present-open 64 32 2)
      (let ((p present:*present*) (gfx *mx-gfx*))
        (present:present-frame p)
        (let ((n (present::present-stage-inputs p gfx)))
          (format t "staged ~D (counted ~D) refused ~D cut ~D~%" n present::*present-input-staged* present::*present-input-refused*
                  present::*present-input-cut*)
          (dotimes (b 3)
            (format t "vertex buffer ~D address ~X size ~D buffer ~X offset ~X~%" b (gs vertex-buffer b address)
                    (gs vertex-buffer b size) (gs vertex-buffer b buffer) (gs vertex-buffer b offset)))
          (dotimes (i 90)
            (unless (= (gs constant-buffer i size) 0)
              (format t "constant buffer ~D (group ~D slot ~D) address ~X size ~D buffer ~X offset ~X~%" i (floor i 18)
                      (mod i 18) (gs constant-buffer i address) (gs constant-buffer i size) (gs constant-buffer i buffer)
                      (gs constant-buffer i offset)))))
        (present:present-close)))))

(unless (and (fboundp '%setting) (equal (%setting "mx-trace-kit") "1"))
  (present-mxinput-run))
