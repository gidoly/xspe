;; tests/core/gfx.lisp - abstract graphics state (src/core/gfx.lisp):
;; 32 vertex attributes, array/buffer texture kinds and subresources,
;; viewport swizzle, conservative rasterization, stream-out, conditional
;; rendering, and compute dispatch operations.

(in-package :core)

(setq *print-pretty* nil)
(define-gfx-pipeline-copy-fn test-pipe-copy)

(let ((g (make-gfx)))
  ;; 1. Vertex attributes: 32 slots (0..31)
  (let ((f (regs-file 'gfx 'vertex-attribute-enable)))
    (format t "vertex-attribute count ~D width ~D~%" (rf-count f) (rf-width f)))
  (setf (gfx-ref g vertex-attribute 0 enable) 1
        (gfx-ref g vertex-attribute 0 binding) 0
        (gfx-ref g vertex-attribute 0 format) #x100
        (gfx-ref g vertex-attribute 0 offset) 0
        (gfx-ref g vertex-attribute 16 enable) 1
        (gfx-ref g vertex-attribute 16 binding) 4
        (gfx-ref g vertex-attribute 16 format) #x200
        (gfx-ref g vertex-attribute 16 offset) 16
        (gfx-ref g vertex-attribute 31 enable) 1
        (gfx-ref g vertex-attribute 31 binding) 15
        (gfx-ref g vertex-attribute 31 format) #x300
        (gfx-ref g vertex-attribute 31 offset) 64)
  (format t "attr0 ~D ~D #x~X ~D | attr16 ~D ~D #x~X ~D | attr31 ~D ~D #x~X ~D~%"
          (gfx-ref g vertex-attribute 0 enable) (gfx-ref g vertex-attribute 0 binding)
          (gfx-ref g vertex-attribute 0 format) (gfx-ref g vertex-attribute 0 offset)
          (gfx-ref g vertex-attribute 16 enable) (gfx-ref g vertex-attribute 16 binding)
          (gfx-ref g vertex-attribute 16 format) (gfx-ref g vertex-attribute 16 offset)
          (gfx-ref g vertex-attribute 31 enable) (gfx-ref g vertex-attribute 31 binding)
          (gfx-ref g vertex-attribute 31 format) (gfx-ref g vertex-attribute 31 offset))

  ;; 2. Texture kinds and array/subresource/multisample fields
  (format t "texture-kinds ~D ~D ~D ~D ~D ~D ~D ~D ~D ~D ~D~%"
          (gfx-code texture-kind none) (gfx-code texture-kind d2) (gfx-code texture-kind d3)
          (gfx-code texture-kind cube) (gfx-code texture-kind d2-shadow) (gfx-code texture-kind cube-shadow)
          (gfx-code texture-kind d2-array) (gfx-code texture-kind cube-array)
          (gfx-code texture-kind d2-array-shadow) (gfx-code texture-kind cube-array-shadow)
          (gfx-code texture-kind buffer))
  (format t "tex0 defaults layers=~D base-layer=~D base-level=~D samples=~D~%"
          (gfx-ref g texture 0 layers) (gfx-ref g texture 0 base-layer)
          (gfx-ref g texture 0 base-level) (gfx-ref g texture 0 samples))
  (setf (gfx-ref g texture 2 kind) (gfx-code texture-kind d2-array)
        (gfx-ref g texture 2 layers) 64
        (gfx-ref g texture 2 base-layer) 4
        (gfx-ref g texture 2 base-level) 2
        (gfx-ref g texture 2 samples) 4)
  (format t "tex2 kind=~D layers=~D base-layer=~D base-level=~D samples=~D~%"
          (gfx-ref g texture 2 kind) (gfx-ref g texture 2 layers)
          (gfx-ref g texture 2 base-layer) (gfx-ref g texture 2 base-level)
          (gfx-ref g texture 2 samples))

  ;; 3. Viewport coordinate swizzle
  (format t "vp0 swizzle default ~D ~D ~D ~D~%"
          (gfx-ref g viewport 0 swizzle-x) (gfx-ref g viewport 0 swizzle-y)
          (gfx-ref g viewport 0 swizzle-z) (gfx-ref g viewport 0 swizzle-w))
  ;; a texture that sets no channels reads its own r g b a
  (format t "texture swizzle default ~D ~D ~D ~D, r g b a ~D ~D ~D ~D~%"
          (gfx-ref g texture 0 swizzle-r) (gfx-ref g texture 0 swizzle-g)
          (gfx-ref g texture 0 swizzle-b) (gfx-ref g texture 0 swizzle-a)
          (gfx-code component-swizzle r) (gfx-code component-swizzle g)
          (gfx-code component-swizzle b) (gfx-code component-swizzle a))
  (setf (gfx-ref g viewport 15 swizzle-x) (gfx-code viewport-swizzle negative-x)
        (gfx-ref g viewport 15 swizzle-y) (gfx-code viewport-swizzle negative-y)
        (gfx-ref g viewport 15 swizzle-z) (gfx-code viewport-swizzle positive-w)
        (gfx-ref g viewport 15 swizzle-w) (gfx-code viewport-swizzle positive-z))
  (format t "vp15 swizzle ~D ~D ~D ~D~%"
          (gfx-ref g viewport 15 swizzle-x) (gfx-ref g viewport 15 swizzle-y)
          (gfx-ref g viewport 15 swizzle-z) (gfx-ref g viewport 15 swizzle-w))

  ;; 4. Conservative rasterization
  (format t "conservative default=~D codes=~D ~D ~D~%"
          (gfx-ref g raster conservative)
          (gfx-code conservative-raster disabled)
          (gfx-code conservative-raster overestimate)
          (gfx-code conservative-raster underestimate))
  (setf (gfx-ref g raster conservative) (gfx-code conservative-raster overestimate))
  (format t "conservative set=~D~%" (gfx-ref g raster conservative))

  ;; 5. Stream-out / transform feedback
  (setf (gfx-ref g stream-out enable) 1
        (gfx-ref g stream-out-buffer 3 address) #x10002000
        (gfx-ref g stream-out-buffer 3 buffer) 7
        (gfx-ref g stream-out-buffer 3 offset) 256
        (gfx-ref g stream-out-buffer 3 size) 4096
        (gfx-ref g stream-out-buffer 3 stride) 32)
  (format t "stream-out en=~D buf3 addr=#x~X buf=~D off=~D sz=~D stride=~D~%"
          (gfx-ref g stream-out enable) (gfx-ref g stream-out-buffer 3 address)
          (gfx-ref g stream-out-buffer 3 buffer) (gfx-ref g stream-out-buffer 3 offset)
          (gfx-ref g stream-out-buffer 3 size) (gfx-ref g stream-out-buffer 3 stride))

  ;; 6. Conditional rendering / predication
  (format t "condition default mode=~D codes=~D ~D ~D ~D ~D~%"
          (gfx-ref g condition mode)
          (gfx-code condition-mode always) (gfx-code condition-mode never)
          (gfx-code condition-mode non-zero) (gfx-code condition-mode equal)
          (gfx-code condition-mode not-equal))
  (setf (gfx-ref g condition mode) (gfx-code condition-mode non-zero)
        (gfx-ref g condition invert) 1
        (gfx-ref g condition address) #x20004000
        (gfx-ref g condition buffer) 9
        (gfx-ref g condition offset) 64)
  (format t "condition mode=~D inv=~D addr=#x~X buf=~D off=~D~%"
          (gfx-ref g condition mode) (gfx-ref g condition invert)
          (gfx-ref g condition address) (gfx-ref g condition buffer)
          (gfx-ref g condition offset))

  ;; 7. Compute dispatch operations
  (setf (gfx-ref g dispatch block-x) 8
        (gfx-ref g dispatch block-y) 8
        (gfx-ref g dispatch block-z) 1
        (gfx-ref g dispatch shared-memory) 2048)
  (gfx-dispatch g 16 8 2)
  (format t "dispatch1 serial=~D kind=~D grid=(~D ~D ~D) base=(~D ~D ~D) block=(~D ~D ~D) smem=~D~%"
          (gfx-ref g dispatch serial) (gfx-ref g dispatch kind)
          (gfx-ref g dispatch x) (gfx-ref g dispatch y) (gfx-ref g dispatch z)
          (gfx-ref g dispatch base-x) (gfx-ref g dispatch base-y) (gfx-ref g dispatch base-z)
          (gfx-ref g dispatch block-x) (gfx-ref g dispatch block-y) (gfx-ref g dispatch block-z)
          (gfx-ref g dispatch shared-memory))
  (gfx-dispatch-indirect g 42 128)
  (format t "dispatch2 serial=~D kind=~D buf=~D off=~D~%"
          (gfx-ref g dispatch serial) (gfx-ref g dispatch kind)
          (gfx-ref g dispatch buffer) (gfx-ref g dispatch offset))

  ;; 8. Wave 7 shared clear-pass, scissor clamp, span align, VB sizing, and overlay quad helpers
  (let ((cg (make-gfx)))
    (setf (gfx-ref cg vertex-attribute 1 enable) 1
          (gfx-ref cg depth test) 1
          (gfx-ref cg logic-op enable) 1)
    (gfx-init-clear-gfx cg 128 96 #xD5 #xABC #x111 #x222 #x5 4 8 32 16)
    (format t "clear-gfx cnt=~D fmt=#x~X va=#x~X wmask=~D sc=(~D ~D ~D ~D) depth=~D logic=~D~%"
            (gfx-ref cg color-target count) (gfx-ref cg color-target 0 format)
            (gfx-ref cg attachment 0 view) (gfx-ref cg blend 0 write-mask)
            (gfx-ref cg scissor 0 x) (gfx-ref cg scissor 0 y)
            (gfx-ref cg scissor 0 width) (gfx-ref cg scissor 0 height)
            (gfx-ref cg depth test) (gfx-ref cg logic-op enable)))
  (setf (gfx-ref g scissor count) 2
        (gfx-ref g scissor 0 x) -4 (gfx-ref g scissor 0 y) 8
        (gfx-ref g scissor 0 width) 40 (gfx-ref g scissor 0 height) 120
        (gfx-ref g scissor 1 x) 10 (gfx-ref g scissor 1 y) 20
        (gfx-ref g scissor 1 width) 100 (gfx-ref g scissor 1 height) 100)
  (gfx-clamp-scissors g g 64 64)
  (format t "clamp-scissors s0=(~D ~D ~D ~D) s1=(~D ~D ~D ~D) align256=~D~%"
          (gfx-ref g scissor 0 x) (gfx-ref g scissor 0 y)
          (gfx-ref g scissor 0 width) (gfx-ref g scissor 0 height)
          (gfx-ref g scissor 1 x) (gfx-ref g scissor 1 y)
          (gfx-ref g scissor 1 width) (gfx-ref g scissor 1 height)
          (gfx-align-up-span 300 4))
  (setf (gfx-ref g vertex-binding 0 stride) 32
        (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
        (gfx-ref g vertex-buffer 0 size) 0
        (gfx-ref g vertex-binding 1 stride) 16
        (gfx-ref g vertex-binding 1 input-rate) (gfx-code input-rate instance)
        (gfx-ref g vertex-binding 1 divisor) 2
        (gfx-ref g draw instances) 5
        (gfx-ref g draw first-instance) 1
        (gfx-ref g vertex-buffer 1 size) 0)
  (format t "vb-bytes v=~D inst=~D~%"
          (gfx-vertex-buffer-bytes g 0 10)
          (gfx-vertex-buffer-bytes g 1 10))
  (multiple-value-bind (nx0 ny0 nx1 ny1) (gfx-overlay-ndc-rect 0.0d0 0.0d0 32.0d0 16.0d0 64 64 nil)
    (multiple-value-bind (u0 v0 u1 v1) (gfx-overlay-uv-rect 4.0d0 8.0d0 32.0d0 16.0d0 1.0d0 1.0d0 64 64)
      (format t "overlay-quad ndc=(~D ~D ~D ~D) uv=(~D ~D ~D ~D)~%"
              (f32-bits nx0) (f32-bits ny0) (f32-bits nx1) (f32-bits ny1)
              (f32-bits u0) (f32-bits v0) (f32-bits u1) (f32-bits v1))))

  ;; 9. Wave 8 shared FNV mix, VA span clamp, depth/swizzle map, target/vb clearing, pipeline key, and ring store
  (let* ((h0 (gfx-mix +gfx-fnv-offset+ #x12345678))
         (va-ok (gfx-clamp-va-span #xFFFFF000 #x2000 #x100000000))
         (va-bad (gfx-clamp-va-span 0 #x100 #x100000000))
         (pk1 (gfx-hash-graphics-pipeline g 3 1))
         (pg (make-gfx)))
    (setf (gfx-ref pg color-target count) 2
          (gfx-ref pg color-target 0 format) #x1C
          (gfx-ref pg attachment 0 view) #xDEAD
          (gfx-ref pg depth-attachment address) #x10000
          (gfx-ref pg depth-target format) #x2D
          (gfx-ref pg depth test) 1
          (gfx-ref pg depth write) 0
          (gfx-ref pg vertex-buffer 2 address) #x20000
          (gfx-ref pg vertex-buffer 2 size) 128)
    (multiple-value-bind (d-on d-dirty) (gfx-depth-state-info pg)
      (gfx-clear-targets pg 1)
      (gfx-clear-vb-slot pg 2)
      (setf (gfx-ref g texture 0 swizzle-r) (gfx-code component-swizzle r)
            (gfx-ref g texture 0 swizzle-g) (gfx-code component-swizzle g)
            (gfx-ref g texture 0 swizzle-b) (gfx-code component-swizzle zero)
            (gfx-ref g texture 0 swizzle-a) (gfx-code component-swizzle one))
      (flet ((pack4 (a b c d) (logior a (ash b 8) (ash c 16) (ash d 24))))
        (let ((sw (gfx-map-swizzle g 0 s pack4
                    (gfx-depth-swizzle-component s (gfx-code component-swizzle g) t)))
              (ids (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
              (keys (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
              (next 0)
              (freed 0))
          (flet ((free-id (x) (setq freed (+ freed x))))
            (gfx-ring-store slot 2 next ids free-id 11 (aref keys slot) 1)
            (gfx-ring-store slot 2 next ids free-id 22 (aref keys slot) 2)
            (gfx-ring-store slot 2 next ids free-id 33 (aref keys slot) 1)
            (gfx-drop-matching i 2 keys 1 ids free-id)
            (gfx-clear-table i 2 (aref ids i) free-id ((aref ids i) (aref keys i))))
          (format t "wave8 mix=#x~X va=(~D ~D) depth=(~D ~D) clr=(~D #x~X #x~X) sw=#x~X pk/=0=~D freed=~D~%"
                  h0 va-ok va-bad (if d-on 1 0) (if d-dirty 1 0)
                  (gfx-ref pg color-target count) (gfx-ref pg attachment 0 view)
                  (gfx-ref pg vertex-buffer 2 address) sw (if (/= pk1 0) 1 0) freed))))))

  ;; 10. Wave 9 shared alignment, pack4, surface row bytes, texture kinds, cbuf span, fit rect, retire/ring, pipeline copy
  (let* ((a32 (gfx-align-up-u32 300 256))
         (a64 (gfx-align-up-u64 #x100000001 4096))
         (pk4 (gfx-pack4 #x11 #x22 #x33 #x44))
         (rb-lin (gfx-surface-row-bytes 16 32 t 4))
         (rb-bl (gfx-surface-row-bytes 16 0 nil 4))
         (tk-ok (and (gfx-texture-3d-p (gfx-code texture-kind d3))
                     (gfx-texture-cube-p (gfx-code texture-kind cube-shadow))
                     (gfx-texture-d2-array-p (gfx-code texture-kind d2-array))
                     (gfx-texture-cube-array-p (gfx-code texture-kind cube-array-shadow))
                     (not (gfx-texture-cube-p (gfx-code texture-kind d2)))))
         (cb-ok (and (gfx-cbuf-span-ok-p #x1000 16 3 #x100000)
                     (not (gfx-cbuf-span-ok-p #x1000 16 4 #x100000))
                     (not (gfx-cbuf-span-ok-p 0 16 0 #x100000))))
         (ce-ok (and (gfx-clamp-edge-p (gfx-code address-mode clamp-to-edge))
                     (gfx-clamp-edge-p (gfx-code address-mode clamp))
                     (not (gfx-clamp-edge-p (gfx-code address-mode repeat)))))
         (fr (gfx-fit-rect 64 64 16 9))
         (words (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
         (cur (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
         (prev (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
         (cur-c 1) (prev-c 1) (rfree 0)
         (rcnt 0) (rnxt 0) (revict 0)
         (psrc (make-gfx)) (pdst (make-gfx)))
    (flet ((put-w (off v) (setf (aref words (ash off -2)) v))
           (free-h (h) (setq rfree (+ rfree h))))
      (gfx-put-4x32 put-w 0 10 20 30 40)
      (setf (aref cur 0) 7 (aref prev 0) 5)
      (gfx-drain-retire-queue t cur prev cur-c prev-c free-h)
      (gfx-drain-retire-queue nil cur prev cur-c prev-c free-h)
      (dotimes (step 3)
        (gfx-ring-alloc-slot s rcnt rnxt 2 (setq revict (+ revict s 1)))))
    (setf (gfx-ref psrc color-target count) 2
          (gfx-ref psrc raster cull-mode) (gfx-code cull-mode front)
          (gfx-ref psrc viewport count) 3
          (gfx-ref pdst viewport count) 1)
    (test-pipe-copy psrc pdst)
    (format t "wave9 align=(~D #x~X) pk=#x~X rb=(~D ~D) flags=(~D ~D ~D) fit=(~D ~D ~D ~D) w=(~D ~D ~D ~D) ret=~D ring=(~D ~D ~D) pipe=(~D ~D ~D)~%"
            a32 a64 pk4 rb-lin rb-bl
            (if tk-ok 1 0) (if cb-ok 1 0) (if ce-ok 1 0)
            (ldb (byte 16 0) fr) (ldb (byte 16 16) fr) (ldb (byte 16 32) fr) (ldb (byte 16 48) fr)
            (aref words 0) (aref words 1) (aref words 2) (aref words 3)
            rfree rcnt rnxt revict
            (gfx-ref pdst color-target count) (gfx-ref pdst raster cull-mode) (gfx-ref pdst viewport count)))

;; 11. rtcache dirty-box, write-epoch, and texfmt pack/unpack helpers
(let ((boxes (make-array 16 :element-type '(signed-byte 32) :initial-element 0))
      (rc (make-rtcache))
      (re (make-rtepoch)))
  (rtbox-set boxes 0 1 2 5 6)
  (rtbox-align-x boxes 4 0 2)
  (unless (and (= (rtbox-x0 boxes 4) 0) (= (rtbox-x1 boxes 4) 6)
               (= (rtbox-empty-p boxes 4) 0) (= (rtbox-empty-p boxes 8) 1))
    (error "core_gfx: rtbox check failed"))
  (rtcache-record-of rc 0 1 1 #x1000 32 32 0 0 0 32 0 0 0)
  (rtcache-mark-dirty-box rc 0 2 1 6 4)
  (unless (and (= (rtcache-dirty-box-empty-p rc 0) 0)
               (= (rtcache-dirty-rows-overlap-p rc 0 #x1040 #x1080 2 #x1000000) 1)
               (= (rtcache-dirty-rows-overlap-p rc 0 #x2000 #x2040 2 #x1000000) 0))
    (error "core_gfx: rtcache dirty-rows-overlap check failed"))
  (rtepoch-stamp-row re 1)
  (rtepoch-advance re)
  (rtepoch-mark-addr re #x1040 8)
  (unless (and (= (rtepoch-row-stale-p re 1 #x1040 #x1050 8) 1)
               (= (rtepoch-row-stale-p re 0 #x2000 #x2010 8) 0))
    (error "core_gfx: rtepoch stale check failed"))
  (unless (and (= (texfmt-rgb565-to-rgba5551 (texfmt-pack-555-to-565 31 0 31) 1) #xF83F)
               (= (texfmt-rgb565-to-abgr1555 (texfmt-pack-rgb565 31 0 0) 0) #x001F)
               (= (texfmt-555-to-rgb24 31 0 0) #xFF0000))
    (error "core_gfx: texfmt pack check failed")))

;; 12. gfx-copy-draw-state and gfx-hash-graphics-pipeline inline FNV-1a (including depth-negative-one)
(let ((src (make-gfx))
      (dst (make-gfx)))
  (setf (gfx-ref src program 0 identity) #x123456789ABCDEF0
        (gfx-ref src program 1 identity) #x0FEDCBA987654321
        (gfx-ref src raster cull-mode) (gfx-code cull-mode back)
        (gfx-ref src raster depth-negative-one) 0
        (gfx-ref src color-target count) 2
        (gfx-ref src color-target 0 format) #xD5
        (gfx-ref src viewport count) 1)
  (gfx-copy-draw-state dst src)
  (let ((k0 (gfx-hash-graphics-pipeline src (gfx-code topology triangle-list) 1))
        (kd (gfx-hash-graphics-pipeline dst (gfx-code topology triangle-list) 1)))
    (unless (and (= k0 kd)
                 (= (gfx-ref dst raster cull-mode) (gfx-code cull-mode back))
                 (= (gfx-ref dst color-target count) 2))
      (error "core_gfx: gfx-copy-draw-state / gfx-hash-graphics-pipeline mismatch"))
    (setf (gfx-ref src raster depth-negative-one) 1)
    (let ((k1 (gfx-hash-graphics-pipeline src (gfx-code topology triangle-list) 1)))
      (when (= k0 k1)
        (error "core_gfx: gfx-hash-graphics-pipeline ignored depth-negative-one")))
    ;; Verify bit-packed blend, stencil, vertex-attribute/divisor, and inactive-RTV trimming
    (let ((kb0 (gfx-hash-graphics-pipeline dst (gfx-code topology triangle-list) 1)))
      ;; Inactive color target slot beyond nrtv=1 must not perturb the hash
      (setf (gfx-ref dst blend 3 enable) 1)
      (unless (= kb0 (gfx-hash-graphics-pipeline dst (gfx-code topology triangle-list) 1))
        (error "core_gfx: gfx-hash-graphics-pipeline perturbed by inactive color target"))
      ;; Active color target blend change must change the hash
      (setf (gfx-ref dst blend 0 enable) 1
            (gfx-ref dst blend 0 src-color) 4)
      (let ((kb1 (gfx-hash-graphics-pipeline dst (gfx-code topology triangle-list) 1)))
        (when (= kb0 kb1)
          (error "core_gfx: gfx-hash-graphics-pipeline ignored active blend state"))
        ;; Stencil face change must change the hash
        (setf (gfx-ref dst stencil test) 1
              (gfx-ref dst stencil-face 1 pass-op) 3)
        (let ((kb2 (gfx-hash-graphics-pipeline dst (gfx-code topology triangle-list) 1)))
          (when (= kb1 kb2)
            (error "core_gfx: gfx-hash-graphics-pipeline ignored stencil state"))
          ;; Vertex attribute + instance divisor change must change the hash
          (setf (gfx-ref dst vertex-attribute 0 enable) 1
                (gfx-ref dst vertex-attribute 0 binding) 0
                (gfx-ref dst vertex-attribute 0 offset) 16
                (gfx-ref dst vertex-binding 0 input-rate) (gfx-code input-rate instance)
                (gfx-ref dst vertex-binding 0 divisor) 2)
          (let ((kb3 (gfx-hash-graphics-pipeline dst (gfx-code topology triangle-list) 1)))
            (when (= kb2 kb3)
              (error "core_gfx: gfx-hash-graphics-pipeline ignored vertex attribute / divisor"))))))))

;; 13. stream-out table aliasing (dirty=1 and dirty=2), layout decode, and hash
(progn
  (gfx-so-reset)
  (let ((s (gfx-so-alloc #x262803D0 #x8CA00))
        (g (make-gfx)))
    (setf (aref *gfx-so-host-buf* s) #xCAFE0001
          (aref *gfx-so-host-sz* s) #x8CA00
          (aref *gfx-so-hi* s) #x4380
          (aref *gfx-so-stride* s) 24
          (aref *gfx-so-dirty* s) 1)
    (unless (and (= (gfx-so-lookup-vb #x26280A60 24) s)
                 (= (gfx-so-lookup-vb #x26281870 24) s)
                 ;; Mismatched stride must NOT alias a shared scratch SO buffer
                 (= (gfx-so-lookup-vb #x26280A60 10) +gfx-so-entries+)
                 (= (gfx-so-lookup-vb #x26280A60 20) +gfx-so-entries+)
                 (= (gfx-so-lookup-vb #x26290000 24) +gfx-so-entries+)
                 (= (gfx-so-overlaps-p s #x26280A60 64) 1)
                 (= (gfx-so-overlaps-p s #x1000 64) 0))
      (error "core_gfx: stream-out dirty=1 lookup failed"))
    (setf (aref *gfx-so-dirty* s) 2)
    (unless (= (gfx-so-lookup-vb #x26281870 24) s)
      (error "core_gfx: stream-out dirty=2 lookup failed"))
    (gfx-so-invalidate-range #x26280A60 64)
    (unless (and (= (aref *gfx-so-dirty* s) 2)
                 (= (aref *gfx-so-hi* s) 0)
                 (= (gfx-so-lookup-vb #x26281870 24) +gfx-so-entries+))
      (error "core_gfx: stream-out invalidate-range (dirty=2) failed"))
    (setf (aref *gfx-so-dirty* s) 1 (aref *gfx-so-hi* s) #x4380)
    (gfx-so-invalidate-range #x26280A60 64)
    (unless (and (= (aref *gfx-so-dirty* s) 0)
                 (= (aref *gfx-so-hi* s) 0)
                 (= (gfx-so-lookup-vb #x26281870 24) +gfx-so-entries+))
      (error "core_gfx: stream-out invalidate-range (dirty=1) failed"))
    (unless (and (= (gfx-so-find #xFFFFFFFFFFFFFFF0 #x100) +gfx-so-entries+)
                 (= (gfx-so-overlaps-p s #xFFFFFFFFFFFFFFF0 #x100) 0))
      (error "core_gfx: stream-out u64 wrap guard failed"))
    ;; 64+ concurrent stream-out buffers stay resident without eviction
    (gfx-so-reset)
    (dotimes (k 80)
      (let* ((va (+ #x30000000 (* k #x10000)))
             (slot (gfx-so-alloc va #x8000)))
        (setf (aref *gfx-so-host-buf* slot) (+ #xCAFE1000 k)
              (aref *gfx-so-host-sz* slot) #x8000
              (aref *gfx-so-hi* slot) #x4000
              (aref *gfx-so-stride* slot) 32
              (aref *gfx-so-dirty* slot) 1)))
    (dotimes (k 80)
      (let ((slot (gfx-so-lookup-vb (+ #x30000000 (* k #x10000) #x100) 32)))
        (when (= slot +gfx-so-entries+)
          (error "core_gfx: stream-out slot ~D evicted prematurely" k))))
    ;; Same-VA larger-size replacement (sz2 > sz1): reuses slot in-place without shadowing or leaking host-buf
    (let* ((s0 (gfx-so-alloc #x50000000 #x1000)))
      (setf (aref *gfx-so-host-buf* s0) #xCAFEAA00
            (aref *gfx-so-host-sz* s0) #x1000
            (aref *gfx-so-hi* s0) #x800
            (aref *gfx-so-stride* s0) 24
            (aref *gfx-so-dirty* s0) 2)
      (let ((s1 (gfx-so-alloc #x50000000 #x4000)))
        (unless (and (= s1 s0)
                     (= (aref *gfx-so-size* s1) #x4000)
                     (= (aref *gfx-so-host-buf* s1) #xCAFEAA00)
                     (= (aref *gfx-so-host-sz* s1) #x1000)
                     (= (aref *gfx-so-dirty* s1) 2)
                     (= (aref *gfx-so-hi* s1) 0))
          (error "core_gfx: same-VA larger-size SO replacement failed"))
        (setf (aref *gfx-so-host-buf* s1) #xCAFEBB00
              (aref *gfx-so-host-sz* s1) #x4000
              (aref *gfx-so-hi* s1) #x2000
              (aref *gfx-so-dirty* s1) 1)
        (unless (= (gfx-so-lookup-vb #x50000000 0) s1)
          (error "core_gfx: same-VA larger-size SO lookup failed"))))
    ;; Multi-stride shared SO buffer (stride cleared to 0) matches any reader stride
    (let ((ms (gfx-so-alloc #x40000000 #x20000)))
      (setf (aref *gfx-so-host-buf* ms) #xCAFE9000
            (aref *gfx-so-host-sz* ms) #x20000
            (aref *gfx-so-hi* ms) #x8000
            (aref *gfx-so-stride* ms) 0
            (aref *gfx-so-dirty* ms) 1)
      (unless (and (= (gfx-so-lookup-vb #x40000000 32) ms)
                   (= (gfx-so-lookup-vb #x40004000 48) ms))
        (error "core_gfx: multi-stride stream-out lookup failed")))
    (gfx-so-reset)
    (setf (gfx-ref g stream-out enable) 1
          (gfx-ref g stream-out-buffer 0 stride) 24
          (gfx-ref g stream-out-buffer 0 comp-count) 6)
    (gfx-so-put-layout-word g 0 0 #x201E1D1C 6)
    (gfx-so-put-layout-word g 0 1 #x00002221 6)
    (unless (and (= (gfx-ref g stream-out-slot 0 kind) (gfx-code shade-slot position))
                 (= (gfx-ref g stream-out-slot 0 comp) 0)
                 (= (gfx-ref g stream-out-slot 3 kind) (gfx-code shade-slot varying))
                 (= (gfx-ref g stream-out-slot 3 index) 0)
                 (= (gfx-ref g stream-out-slot 3 comp) 0)
                 (= (gfx-ref g stream-out-slot 5 comp) 2)
                 (/= (gfx-so-layout-hash g) 0))
      (error "core_gfx: stream-out layout decode/hash failed"))
    ;; Eviction preserves dirty=2 (VB-read state) on reused host buffer while hi=0 blocks stale aliasing
    (gfx-so-reset)
    (dotimes (i +gfx-so-entries+)
      (let ((k (gfx-so-alloc (+ #x100000 (* i #x1000)) #x1000)))
        (setf (aref *gfx-so-host-buf* k) (+ #xBEEF0000 k)
              (aref *gfx-so-host-sz* k) #x1000
              (aref *gfx-so-hi* k) #x100
              (aref *gfx-so-dirty* k) 2)))
    (let ((ev (gfx-so-alloc #x200000 #x1000)))
      (unless (and (= ev 0)
                   (= (aref *gfx-so-dirty* ev) 2)
                   (= (aref *gfx-so-hi* ev) 0)
                   (= (gfx-so-lookup-vb #x200000 0) +gfx-so-entries+))
        (error "core_gfx: stream-out eviction dirty=2 preservation failed")))
    ;; Invalidation isolation across two adjacent live SO slots
    (gfx-so-reset)
    (let ((s0 (gfx-so-alloc #x300000 #x1000))
          (s1 (gfx-so-alloc #x301000 #x1000)))
      (setf (aref *gfx-so-host-buf* s0) #xCAFE0010 (aref *gfx-so-host-sz* s0) #x1000
            (aref *gfx-so-hi* s0) #x400 (aref *gfx-so-stride* s0) 24 (aref *gfx-so-dirty* s0) 1
            (aref *gfx-so-host-buf* s1) #xCAFE0020 (aref *gfx-so-host-sz* s1) #x1000
            (aref *gfx-so-hi* s1) #x400 (aref *gfx-so-stride* s1) 24 (aref *gfx-so-dirty* s1) 1)
      (gfx-so-invalidate-range #x300100 64)
      (unless (and (= (gfx-so-lookup-vb #x300000 24) +gfx-so-entries+)
                   (= (gfx-so-lookup-vb #x301000 24) s1)
                   (= (gfx-so-lookup-vb #x3013FC 24) s1)
                   (= (gfx-so-lookup-vb #x301000 10) +gfx-so-entries+)
                   (= (gfx-so-lookup-vb #x301400 24) +gfx-so-entries+))
        (error "core_gfx: stream-out invalidation isolation failed")))
    (gfx-so-reset)))
