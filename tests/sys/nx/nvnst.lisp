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
  ;; QueueInitialize sets default [0.0, 1.0] depth range for viewports 0..14 under MINUS_W
  (t-check "init MINUS_W default depth range vp 0 & 14"
           (list (mx-r3d ch (mxr :3d set-viewport-scale-z 0))
                 (mx-r3d ch (mxr :3d set-viewport-offset-z 0))
                 (mx-r3d ch (mxr :3d set-viewport-scale-z 14))
                 (mx-r3d ch (mxr :3d set-viewport-offset-z 14)))
           (list (f32-bits 0.5) (f32-bits 0.5) (f32-bits 0.5) (f32-bits 0.5)))
  (t-check "init MINUS_W default depth range vp 15"
           (list (mx-r3d ch (mxr :3d set-viewport-scale-z 15))
                 (mx-r3d ch (mxr :3d set-viewport-offset-z 15)))
           (list (f32-bits 0.5) (f32-bits 0.5)))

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

  ;; UPPER_LEFT viewport Y-flip, post-queue depth mode z-clip, 2x polygon offset units, and NVNtextureView RT offsets
  (let* ((rt-b (+ +t-obj-base+ #x3000)) (arr-tex (+ +t-obj-base+ #x3200)) (ds2-tex (+ +t-obj-base+ #x3300))
         (cv (+ +t-obj-base+ #x3400)) (dv (+ +t-obj-base+ #x3440)) (cv-arr (+ +t-obj-base+ #x3480))
         (rt2-arr (+ +t-obj-base+ #x34C0)) (dranges (+ +t-obj-base+ #x3500))
         (vports (+ +t-obj-base+ #x3520)) (h2 (+ +t-obj-base+ #x3580)))
    (nvn-device-set-window-origin-mode dev +nvn-origin-upper-left+)
    (nvn-device-set-depth-mode dev +nvn-depth-zero+)
    (nvn-texture-builder-set-defaults rt-b)
    (nvn-texture-builder-set-device rt-b dev)
    (nvn-texture-builder-set-target rt-b +nvn-tex-target-2d-array+)
    (nvn-texture-builder-set-format rt-b #x25)
    (nvn-texture-builder-set-size-3d rt-b 64 64 6)
    (nvn-texture-builder-set-levels rt-b 4)
    (nvn-texture-builder-set-storage rt-b mp #x20000)
    (nvn-texture-initialize arr-tex rt-b)
    (nvn-texture-builder-set-target rt-b +nvn-tex-target-2d+)
    (nvn-texture-builder-set-format rt-b #x34)
    (nvn-texture-builder-set-size-2d rt-b 64 64)
    (nvn-texture-builder-set-levels rt-b 4)
    (nvn-texture-builder-set-storage rt-b mp #x50000)
    (nvn-texture-initialize ds2-tex rt-b)
    (nvn-zero cv 16)
    (nw8 cv 7)
    (nw8 (+ cv 2) 1) (nw8 (+ cv 3) 1)
    (nw16 (+ cv 4) #x38)
    (nw16 (+ cv 6) 2) (nw16 (+ cv 8) 3)
    (nvn-zero dv 16)
    (nw8 dv 1)
    (nw8 (+ dv 2) 1) (nw8 (+ dv 3) 1)
    (nw64 rt2-arr arr-tex)
    (nw64 cv-arr cv)
    (nw32 dranges (f32-bits 0.25)) (nw32 (+ dranges 4) (f32-bits 0.75))
    (nw32 vports (f32-bits 4.0)) (nw32 (+ vports 4) (f32-bits 8.0))
    (nw32 (+ vports 8) (f32-bits 80.0)) (nw32 (+ vports 12) (f32-bits 40.0))

    (nvn-cmd-begin-recording cb)
    (nvn-cmd-set-viewport cb 10 20 300 200)
    (nvn-cmd-set-viewports cb 2 1 vports)
    (nvn-cmd-set-depth-range cb (f32-bits 0.0) (f32-bits 1.0))
    (nvn-cmd-set-depth-ranges cb 2 1 dranges)
    (nvn-cmd-set-polygon-offset-clamp cb (f32-bits 1.5) (f32-bits 3.0) (f32-bits 0.5))
    (nvn-cmd-set-render-targets cb 1 rt2-arr cv-arr ds2-tex dv)
    (nw64 h2 (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 h2)
    (nvn-queue-finish q)

    (t-check "3D UPPER_LEFT viewport 0 scale/offset Y"
             (list (mx-r3d ch (mxr :3d set-viewport-scale-y 0))
                   (mx-r3d ch (mxr :3d set-viewport-offset-y 0)))
             (list (f32-bits -100.0) (f32-bits 120.0)))
    (t-check "3D UPPER_LEFT viewport 2 scale/offset Y"
             (list (mx-r3d ch (mxr :3d set-viewport-scale-y 2))
                   (mx-r3d ch (mxr :3d set-viewport-offset-y 2)))
             (list (f32-bits -20.0) (f32-bits 28.0)))
    (t-check "3D ZERO_TO_ONE depth z-clip & range"
             (list (mx-r3d ch (mxr :3d set-viewport-z-clip))
                   (mx-r3d ch (mxr :3d set-viewport-scale-z 2))
                   (mx-r3d ch (mxr :3d set-viewport-offset-z 2)))
             (list (mxv :3d set-viewport-z-clip range zero-to-positive-w)
                   (f32-bits 0.5) (f32-bits 0.25)))
    (t-check "3D polygon offset 2x units"
             (list (mx-r3d ch (mxr :3d set-slope-scale-depth-bias))
                   (mx-r3d ch (mxr :3d set-depth-bias))
                   (mx-r3d ch (mxr :3d set-depth-bias-clamp)))
             (list (f32-bits 1.5) (f32-bits 6.0) (f32-bits 0.5)))
    (let ((exp-ct-gva (+ (nr64 (+ arr-tex +tex-gpu+))
                         (nvn-tex-level-offset #x25 0 0 64 64 1)
                         (* 2 (nvn-tex-layer-size #x25 0 0 0 64 64))))
          (exp-ds-gva (+ (nr64 (+ ds2-tex +tex-gpu+))
                         (nvn-tex-level-offset #x34 0 0 64 64 1))))
      (t-check "3D color target view level/layer/fmt/bh"
               (list (logior (ash (mx-r3d ch (mxr :3d set-color-target-a 0)) 32)
                             (mx-r3d ch (mxr :3d set-color-target-b 0)))
                     (mx-r3d ch (mxr :3d set-color-target-width 0))
                     (mx-r3d ch (mxr :3d set-color-target-height 0))
                     (mx-r3d ch (mxr :3d set-color-target-format 0))
                     (mx-r3d ch (mxr :3d set-color-target-memory 0))
                     (mx-r3d ch (mxr :3d set-color-target-third-dimension 0)))
               (list exp-ct-gva 32 32 (nvn-fmt-color #x38) (ash 2 4) 3))
      (t-check "3D depth target view level/bh"
               (list (logior (ash (mx-r3d ch (mxr :3d set-zt-a)) 32)
                             (mx-r3d ch (mxr :3d set-zt-b)))
                     (mx-r3d ch (mxr :3d set-zt-block-size))
                     (mx-r3d ch (mxr :3d set-zt-size-a))
                     (mx-r3d ch (mxr :3d set-zt-size-b)))
               (list exp-ds-gva (ash 2 4) 32 32))))

  ;; 32 vertex attributes, BGRA8 swap bit, expanded formats, negative count guard, negative viewport clamp
  (let ((va32 (+ +t-obj-base+ #x800)))
    (dotimes (i 32)
      (let ((s (+ va32 (* 4 i))))
        (nvn-vertex-attrib-state-set-defaults s)
        (nvn-vertex-attrib-state-set-format s (cond ((= i 16) #x9A) ; BGRA8
                                                    ((= i 31) #x69) ; RGB10A2SN
                                                    (t #x2E))       ; RGBA32F
                                            (* i 4))
        (nvn-vertex-attrib-state-set-stream-index s (mod i 16))))
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-bind-vertex-attrib-state cb 32 va32)
    (nvn-cmd-bind-vertex-attrib-state cb #xFFFFFFFF va32)
    (nvn-cmd-set-viewport cb -10 -20 100 200)
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 handles)
    (nvn-queue-finish q)
    (t-check "3D 32 vattrs 0, 16 (BGRA8 swap), 31 (RGB10A2SN)"
             (list (mx-r3d ch (mxr :3d set-vertex-attribute-a 0))
                   (mx-r3d ch (mxr :3d set-vertex-attribute-a 16))
                   (mx-r3d ch (mxr :3d set-vertex-attribute-a 31)))
             (list (logior (ash #x01 21) (ash 7 27))
                   (logior 0 (ash 64 7) (ash #x0A 21) (ash 2 27) (ash 1 30))
                   (logior 15 (ash 124 7) (ash #x30 21) (ash 1 27))))
    (t-check "expanded vertex formats non-zero"
             (list (/= (nvn-mx-vattr-fmt #x3F) 0) (/= (nvn-mx-vattr-fmt #x51) 0) (/= (nvn-mx-vattr-fmt #x71) 0))
             '(t t t))
    (t-check "negative viewport clip clamped"
             (list (mx-r3d ch (mxr :3d set-viewport-clip-horizontal 0))
                   (mx-r3d ch (mxr :3d set-viewport-clip-vertical 0)))
             (list (ash 100 16) (ash 200 16))))

  ;; texture pool register drains queued Maxwell work before overwriting a changed slot, skips wait if unchanged
  (let ((tp (+ +t-obj-base+ #x900))
        (tex-b (+ +t-obj-base+ #x980))
        (bcol (+ +t-obj-base+ #x9F0)))
    (nvn-texture-builder-set-defaults rt-texb)
    (nvn-texture-builder-set-device rt-texb dev)
    (nvn-texture-builder-set-size-2d rt-texb 32 32)
    (nvn-texture-builder-set-format rt-texb #x25)
    (nvn-texture-builder-set-storage rt-texb mp #x30000)
    (nvn-texture-initialize tex-b rt-texb)
    (nvn-texture-pool-initialize tp mp #x40000 8)
    (nvn-zero (+ +t-pool-mem+ #x40000) 256)

    (nw32 bcol #x12345678)
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-set-blend-color cb bcol)
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 handles)
    (nvn-texture-pool-register tp 2 rt-tex 0 0)
    (let ((jobs-1 *mx-njobs*)
          (reg-1 (mx-r3d ch (mxr :3d set-blend-const-red))))
      (nw32 bcol #xCAFEBABE)
      (nvn-cmd-begin-recording cb)
      (nvn-cmd-set-blend-color cb bcol)
      (nw64 handles (nvn-cmd-end-recording cb))
      (nvn-queue-submit-commands q 1 handles)
      (nvn-texture-pool-register tp 2 rt-tex 0 0)
      (let ((jobs-same *mx-njobs*)
            (reg-same (mx-r3d ch (mxr :3d set-blend-const-red))))
        (nvn-texture-pool-register tp 2 tex-b 0 0)
        (let ((jobs-2 *mx-njobs*)
              (reg-2 (mx-r3d ch (mxr :3d set-blend-const-red))))
          (nw32 bcol #xDEADBEEF)
          (nvn-cmd-begin-recording cb)
          (nvn-cmd-set-blend-color cb bcol)
          (nw64 handles (nvn-cmd-end-recording cb))
          (nvn-queue-submit-commands q 1 handles)
          (nvn-texture-pool-register tp 2 0 0 0)
          (t-check "pool overwrite drains queued jobs only when slot changes"
                   (list jobs-1 reg-1 jobs-same reg-same jobs-2 reg-2
                         *mx-njobs* (mx-r3d ch (mxr :3d set-blend-const-red)))
                   (list 0 #x12345678 1 #x12345678 0 #xCAFEBABE 0 #xDEADBEEF)))))
    (nvn-texture-pool-finalize tp))

  ;; Non-1 truthy :bool values normalize cleanly in SetDepthClamp
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-set-depth-clamp cb 2)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "non-1 truthy bool enables depth clamp"
           (mx-r3d ch (mxr :3d set-viewport-clip-control))
           (mxw :3d set-viewport-clip-control (pixel-min-z clamp) (pixel-max-z clamp)
                (geometry-clip frustum-xy-clip)))

  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q)
  ;; QueueInitialize under ZERO_TO_ONE depth mode sets default scale-z=1.0, offset-z=0.0 on viewports 0..14
  (let ((qb2 (+ +t-obj-base+ #xA00))
        (q2 (+ +t-obj-base+ #xB00)))
    (nvn-queue-builder-set-defaults qb2)
    (nvn-queue-builder-set-device qb2 dev)
    (nvn-queue-initialize q2 qb2)
    (let ((ch2 (nvn-queue-channel q2)))
      (t-check "init ZERO_TO_ONE default depth range vp 0 & 14"
               (list (mx-r3d ch2 (mxr :3d set-viewport-scale-z 0))
                     (mx-r3d ch2 (mxr :3d set-viewport-offset-z 0))
                     (mx-r3d ch2 (mxr :3d set-viewport-scale-z 14))
                     (mx-r3d ch2 (mxr :3d set-viewport-offset-z 14)))
               (list (f32-bits 1.0) 0 (f32-bits 1.0) 0))
      (t-check "init ZERO_TO_ONE default depth range vp 15"
               (list (mx-r3d ch2 (mxr :3d set-viewport-scale-z 15))
                     (mx-r3d ch2 (mxr :3d set-viewport-offset-z 15)))
               (list (f32-bits 1.0) 0))
      (t-check "init default alpha-func is ogl-always"
               (mx-r3d ch2 (mxr :3d set-alpha-func))
               (mxv :3d set-alpha-func v ogl-always)))
    (nvn-queue-finalize q2))
  (nvn-device-finalize dev))
