;; The state a channel starts from (src/dev/gpu/nvgpu/m3d.lisp, mx-3d-reset): each 3D register word that is not 0
;; after maxwell-reset, as (#xMETHOD #xVALUE). tests/isa/sm53/rsref.c prints ScarletNX's reset_3d the same way
;; (tests/golden/maxwell_reset_scarletnx.out); the two differ only in the colour write words (#x680 to #x687):
;; #x1111 here, the class header's four fields, #x11111111 in ScarletNX. Then the shadow RAM and the 2D depths.

(in-package :dev.gpu.nvgpu)

(maxwell-reset)
(let ((n 0) (shadow 0))
  (dotimes (m #x1000)
    (unless (= (mx-r3d 1 m) 0)
      (incf n)
      (format t "(#x~3,'0X #x~X)~%" m (mx-r3d 1 m))))
  (dotimes (m +m3d-shadow-regs+)
    (unless (= (mx-r3d-shadow 1 m) (mx-r3d 1 m)) (incf shadow)))
  (format t "words ~D, shadow RAM words that differ ~D, 2D depths ~D ~D~%" n shadow
          (reg-2d 1 set-dst-depth) (reg-2d 1 set-src-depth)))
