;; NVN state objects and command buffer state binds -> Maxwell 3D registers.
(in-package :sys.nx.nvn)

(t-reset)

(let* ((objs (t-setup-basic))
       (dev (first objs))
       (mp (second objs))
       (q (third objs))
       (cb (fourth objs))
       (ch (nvn-queue-channel q))
       (blend (+ +t-obj-base+ #x500))
       (color (+ +t-obj-base+ #x510))
       (chm (+ +t-obj-base+ #x520))
       (ds (+ +t-obj-base+ #x530))
       (poly (+ +t-obj-base+ #x540))
       (ms (+ +t-obj-base+ #x550))
       (va (+ +t-obj-base+ #x580))
       (vs (+ +t-obj-base+ #x590))
       (bc (+ +t-obj-base+ #x5A0))
       (rt-texb (+ +t-obj-base+ #x600))
       (rt-tex (+ +t-obj-base+ #x680))
       (zt-tex (+ +t-obj-base+ #x700))
       (rt-arr (+ +t-obj-base+ #x780))
       (handles (+ +t-obj-base+ #x7A0)))
  ;; build state objects
  (nvn-blend-state-set-defaults blend)
  (nvn-blend-state-set-blend-target blend 0)
  (nvn-blend-state-set-blend-func blend #x05 #x06 #x02 #x01) ; SRC_ALPHA, 1-SRC_ALPHA, ONE, ZERO
  (nvn-blend-state-set-blend-equation blend 1 2)             ; ADD, SUB

  (nvn-color-state-set-defaults color)
  (nvn-color-state-set-blend-enable color 0 1)
  (nvn-color-state-set-logic-op color 6)                     ; XOR

  (nvn-channel-mask-state-set-defaults chm)
  (nvn-channel-mask-state-set-channel-mask chm 0 1 1 0 1)    ; R G A

  (nvn-depth-stencil-state-set-defaults ds)
  (nvn-depth-stencil-state-set-depth-test-enable ds 1)
  (nvn-depth-stencil-state-set-depth-write-enable ds 1)
  (nvn-depth-stencil-state-set-depth-func ds 4)              ; LEQUAL
  (nvn-depth-stencil-state-set-stencil-test-enable ds 1)
  (nvn-depth-stencil-state-set-stencil-func ds 1 3)          ; FRONT EQUAL
  (nvn-depth-stencil-state-set-stencil-op ds 1 1 2 3)        ; KEEP, ZERO, REPLACE

  (nvn-polygon-state-set-defaults poly)
  (nvn-polygon-state-set-cull-face poly 2)                   ; BACK
  (nvn-polygon-state-set-front-face poly 1)                  ; CCW
  (nvn-polygon-state-set-polygon-mode poly 1)                ; LINE
  (nvn-polygon-state-set-polygon-offset-enables poly 4)      ; FILL

  (nvn-multisample-state-set-defaults ms)
  (nvn-multisample-state-set-samples ms 4)
  (nvn-multisample-state-set-alpha-to-coverage-enable ms 1)

  (nvn-vertex-attrib-state-set-defaults va)
  (nvn-vertex-attrib-state-set-format va #x22 12)            ; RGB32F at offset 12
  (nvn-vertex-attrib-state-set-stream-index va 1)

  (nvn-vertex-stream-state-set-defaults vs)
  (nvn-vertex-stream-state-set-stride vs 32)
  (nvn-vertex-stream-state-set-divisor vs 2)

  ;; blend color = (1.0, 0.5, 0.25, 1.0)
  (nw32 bc (f32-bits 1.0))
  (nw32 (+ bc 4) (f32-bits 0.5))
  (nw32 (+ bc 8) (f32-bits 0.25))
  (nw32 (+ bc 12) (f32-bits 1.0))

  ;; render targets: 320x240 RGBA8 + DEPTH24_STENCIL8
  (nvn-texture-builder-set-defaults rt-texb)
  (nvn-texture-builder-set-device rt-texb dev)
  (nvn-texture-builder-set-size-2d rt-texb 320 240)
  (nvn-texture-builder-set-format rt-texb #x25)
  (nvn-texture-builder-set-storage rt-texb mp #x10000)
  (nvn-texture-initialize rt-tex rt-texb)
  (nvn-texture-builder-set-format rt-texb #x35)
  (nvn-texture-builder-set-storage rt-texb mp #x20000)
  (nvn-texture-initialize zt-tex rt-texb)
  (nw64 rt-arr rt-tex)

  ;; record all state binds and submit to Maxwell 3D engine
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-bind-blend-state cb blend)
  (nvn-cmd-bind-color-state cb color)
  (nvn-cmd-bind-channel-mask-state cb chm)
  (nvn-cmd-bind-depth-stencil-state cb ds)
  (nvn-cmd-bind-polygon-state cb poly)
  (nvn-cmd-bind-multisample-state cb ms)
  (nvn-cmd-bind-vertex-attrib-state cb 1 va)
  (nvn-cmd-bind-vertex-stream-state cb 1 vs)
  (nvn-cmd-bind-vertex-buffer cb 0 (+ (nvn-memory-pool-get-buffer-address mp) #x8000) #x400)
  (nvn-cmd-bind-uniform-buffer cb +nvn-stage-vertex+ 0 (+ (nvn-memory-pool-get-buffer-address mp) #x9000) #x100)
  (nvn-cmd-set-viewport cb 10 20 300 200)
  (nvn-cmd-set-depth-range cb (f32-bits 0.0) (f32-bits 1.0))
  (nvn-cmd-set-scissor cb 5 6 100 80)
  (nvn-cmd-set-blend-color cb bc)
  (nvn-cmd-set-stencil-ref cb 1 #x5A)
  (nvn-cmd-set-primitive-restart cb 1 #xFFFF)
  (nvn-cmd-set-render-targets cb 1 rt-arr 0 zt-tex 0)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)

  ;; inspect actual Maxwell 3D engine registers on channel CH
  (t-check "3D blend enable[0]" (mx-r3d ch (mxr :3d set-blend 0)) 1)
  (t-check "3D blend per-target src rgb" (mx-r3d ch (mxr :3d set-blend-per-target-color-source-coeff 0))
           (mxv :3d set-blend-color-source-coeff v ogl-src-alpha))
  (t-check "3D logic op enable & XOR"
           (list (mx-r3d ch (mxr :3d set-logic-op)) (mx-r3d ch (mxr :3d set-logic-op-func)))
           '(1 #x1506))
  (t-check "3D ct write mask[0] RGA" (mx-r3d ch (mxr :3d set-ct-write 0)) #x1011)
  (t-check "3D depth test/write/func"
           (list (mx-r3d ch (mxr :3d set-depth-test)) (mx-r3d ch (mxr :3d set-depth-write))
                 (mx-r3d ch (mxr :3d set-depth-func)))
           (list 1 1 (mxv :3d set-depth-func v ogl-lequal)))
  (t-check "3D stencil test & ref"
           (list (mx-r3d ch (mxr :3d set-stencil-test)) (mx-r3d ch (mxr :3d set-stencil-func-ref)))
           '(1 #x5A))
  (t-check "3D cull & front & poly mode"
           (list (mx-r3d ch (mxr :3d ogl-set-cull)) (mx-r3d ch (mxr :3d ogl-set-front-face))
                 (mx-r3d ch (mxr :3d set-front-polygon-mode)))
           (list 1 (mxv :3d ogl-set-front-face v ccw) (mxv :3d set-front-polygon-mode v line)))
  (t-check "3D multisample 4x & a2c"
           (list (mx-r3d ch (mxr :3d set-anti-alias)) (mx-r3d ch (mxr :3d set-anti-alias-alpha-control)))
           (list (mxv :3d set-anti-alias samples mode-2x2) 1))
  (t-check "3D vertex stream 0 format & freq"
           (list (mx-r3d ch (mxr :3d set-vertex-stream-a-format 0))
                 (mx-r3d ch (mxr :3d set-vertex-stream-a-frequency 0)))
           (list (logior 32 (ash 1 12)) 2))
  (t-check "3D viewport 0 scale/offset X"
           (list (mx-r3d ch (mxr :3d set-viewport-scale-x 0)) (mx-r3d ch (mxr :3d set-viewport-offset-x 0)))
           (list (f32-bits 150.0) (f32-bits 160.0)))
  (t-check "3D scissor 0"
           (list (mx-r3d ch (mxr :3d set-scissor-enable 0))
                 (mx-r3d ch (mxr :3d set-scissor-horizontal 0))
                 (mx-r3d ch (mxr :3d set-scissor-vertical 0)))
           (list 1 (logior 5 (ash 105 16)) (logior 6 (ash 86 16))))
  (t-check "3D primitive restart"
           (list (mx-r3d ch (mxr :3d set-da-primitive-restart))
                 (mx-r3d ch (mxr :3d set-da-primitive-restart-index)))
           '(1 #xFFFF))
  (t-check "3D color target 0 format & dims"
           (list (mx-r3d ch (mxr :3d set-color-target-format 0))
                 (mx-r3d ch (mxr :3d set-color-target-width 0))
                 (mx-r3d ch (mxr :3d set-color-target-height 0)))
           '(#xD5 320 240))
  (t-check "3D depth target format & select"
           (list (mx-r3d ch (mxr :3d set-zt-select)) (mx-r3d ch (mxr :3d set-zt-format)))
           '(1 #x14))
  (t-check "3D surface clip"
           (list (mx-r3d ch (mxr :3d set-surface-clip-horizontal))
                 (mx-r3d ch (mxr :3d set-surface-clip-vertical)))
           (list (ash 320 16) (ash 240 16)))
  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q)
  (nvn-device-finalize dev))
