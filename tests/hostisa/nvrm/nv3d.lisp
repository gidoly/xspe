;;;; nv3d.lisp - offline evaluated test for src/present/nv3d.lisp (refusals, counters, staging, pitch & blocklinear+depth pushbuffers).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(let ((ok 1)
      (g (make-gfx)))
  (flet ((chk (name got exp)
           (unless (equal got exp)
             (setq ok 0)
             (format t "FAIL ~A: got ~S expected ~S~%" name got exp)))
         (pb-find-method (pb-map pb-len method-byte-off)
           "Scan Pascal 3D pushbuffer words in PB-MAP[0..PB-LEN) and return (values found-p last-word) for METHOD-BYTE-OFF."
           (let ((pos 0) (found 0) (val 0)
                 (subch (hostisa.nvrm:nvrm-const "NVRM_3D_SUBCH"))
                 (m-idx (ash method-byte-off -2)))
             (loop while (< pos pb-len) do
               (let* ((hdr (hostisa.nvrm:host-nvrm-map-read32 pb-map pos))
                      (cnt (ldb (byte 13 16) hdr))
                      (sc  (ldb (byte 3 13) hdr))
                      (m0  (ldb (byte 12 0) hdr)))
                 (incf pos 4)
                 (dotimes (k cnt)
                   (when (< pos pb-len)
                     (let ((w (hostisa.nvrm:host-nvrm-map-read32 pb-map pos)))
                       (when (and (= sc subch) (= (+ m0 k) m-idx))
                         (setq found 1 val w)))
                     (incf pos 4)))))
             (values found val))))
    ;; 1. Declarative depth format table derived from core:*texfmts* + #xB197 SET_ZT_FORMAT
    (let ((zf32-code (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v zf32)))
          (z16-code  (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v z16)))
          (x8z24-code (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v x8z24)))
          (z24s8-code (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v z24s8)))
          (rgba-code (dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d set-color-target-format v a8b8g8r8))))
      (chk "dfmt-zf32"  (nv3d-depth-format zf32-code)  (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :zf32)))
      (chk "dfmt-z16"   (nv3d-depth-format z16-code)   (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :z16)))
      (chk "dfmt-x8z24" (nv3d-depth-format x8z24-code) (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :x8z24)))
      (chk "dfmt-zero"  (nv3d-depth-format 0) 0)
      (chk "cfmt-rgba"  (nv3d-color-format rgba-code)  (hostisa.nvrm:nvrm-3d-b197-word set-color-target-format (v :a8b8g8r8)))

      ;; 2. Build minimal valid SM53 VS (#x10000) and FS (#x10400) in guest RAM, plus CB (#x11000) and VB (#x12000)
      (flet ((put-prog (base word0 slot0-w64)
               (dotimes (i 20)
                 (mem-write 32 (+ base (* 4 i)) (if (= i 0) word0 0)))
               ;; Bundle 0: sched (0,0), slot 0 = slot0-w64, slot 1 = EXIT, slot 2 = BRA -8
               (mem-write 32 (+ base 80) 0)
               (mem-write 32 (+ base 84) 0)
               (mem-write 32 (+ base 88) (ldb (byte 32 0) slot0-w64))
               (mem-write 32 (+ base 92) (ldb (byte 32 32) slot0-w64))
               (let ((w-exit (isa.nvsass:sm53-assemble 'isa.nvsass::exit))
                     (w-bra  (isa.nvsass:sm53-assemble 'isa.nvsass::bra :target #xFFFFF8)))
                 (mem-write 32 (+ base 96)  (ldb (byte 32 0) w-exit))
                 (mem-write 32 (+ base 100) (ldb (byte 32 32) w-exit))
                 (mem-write 32 (+ base 104) (ldb (byte 32 0) w-bra))
                 (mem-write 32 (+ base 108) (ldb (byte 32 32) w-bra)))))
        (let ((w-nop (isa.nvsass:sm53-assemble 'isa.nvsass::nop))
              (vs-w0 #x20461)  ; SPH v3, type 1 (VTG), shader-type 1 (vertex)
              (fs-w0 #x21462)) ; SPH v3, type 2 (PS), shader-type 5 (pixel)
          (put-prog #x10000 vs-w0 w-nop)
          (put-prog #x10400 fs-w0 w-nop)
          (dotimes (i 16)
            (mem-write 32 (+ #x11000 (* 4 i)) (+ #x3F800000 i))
            (mem-write 32 (+ #x12000 (* 4 i)) (+ #x40000000 i)))

          ;; 3. Populate valid core:gfx draw state (pitch color-only first)
          (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                (gfx-ref g draw count) 3
                (gfx-ref g draw first) 0
                (gfx-ref g draw instances) 1
                (gfx-ref g draw vertex-offset) 0
                (gfx-ref g draw first-instance) 0
                (gfx-ref g immediate count) 0
                (gfx-ref g primitive topology) (gfx-code topology triangle-list)
                (gfx-ref g pass x) 0 (gfx-ref g pass y) 0
                (gfx-ref g pass width) 16 (gfx-ref g pass height) 16
                (gfx-ref g pass layers) 1
                (gfx-ref g color-target count) 1
                (gfx-ref g color-target 0 format) rgba-code
                (gfx-ref g attachment 0 read) 0
                (gfx-ref g blend count) 1
                (gfx-ref g blend 0 write-enable) 1
                (gfx-ref g blend 0 write-mask) #xF
                (gfx-ref g blend 0 enable) 0
                (gfx-ref g depth test) 0
                (gfx-ref g depth write) 0
                (gfx-ref g depth bounds-test) 0
                (gfx-ref g depth compare) (gfx-code compare-op less)
                (gfx-ref g stencil test) 0
                (gfx-ref g depth-target format) 0
                (gfx-ref g depth-target stencil-format) 0
                (gfx-ref g depth-attachment address) 0
                (gfx-ref g depth-attachment layout) (gfx-code texture-layout block-linear)
                (gfx-ref g coordinates origin-bottom) 0
                (gfx-ref g multisample samples) 1
                (gfx-ref g multisample sample-mask) #xFFFFFFFF
                (gfx-ref g multisample alpha-to-coverage) 0
                (gfx-ref g multisample alpha-to-one) 0
                (gfx-ref g stream-out enable) 0
                (gfx-ref g condition mode) (gfx-code condition-mode always)
                (gfx-ref g viewport 0 swizzle-x) (gfx-code viewport-swizzle positive-x)
                (gfx-ref g viewport 0 swizzle-y) (gfx-code viewport-swizzle positive-y)
                (gfx-ref g viewport 0 swizzle-z) (gfx-code viewport-swizzle positive-z)
                (gfx-ref g viewport 0 swizzle-w) (gfx-code viewport-swizzle positive-w)
                (gfx-ref g vertex-binding count) 1
                (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
                (gfx-ref g vertex-binding 0 stride) 16
                (gfx-ref g vertex-buffer 0 address) #x12000
                (gfx-ref g vertex-buffer 0 size) 48
                (gfx-ref g vertex-attribute 0 enable) 1
                (gfx-ref g vertex-attribute 0 binding) 0
                (gfx-ref g vertex-attribute 0 offset) 0
                (gfx-ref g vertex-attribute 0 format)
                (dev.gpu.nvgpu::mx-vertex-texfmt
                  (logior (dev.gpu.nvgpu:mxv :3d set-vertex-attribute-a component-bit-widths r32-g32-b32-a32)
                          (ash (dev.gpu.nvgpu:mxv :3d set-vertex-attribute-a numerical-type num-float) 6)))
                (gfx-ref g program (gfx-code shade-stage vertex) identity) #x10000
                (gfx-ref g program (gfx-code shade-stage fragment) identity) #x10400
                (gfx-ref g constant-buffer 0 address) #x11000
                (gfx-ref g constant-buffer 0 size) 64)

          ;; 4. Check acceptance + every refusal reason + refusal counters
          (nv3d-reset-refusals)
          (chk "accept-color" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000 #x1000000 0) +nv3d-r-ok+)
          (chk "refuse-host-sm" (nv3d-note-refusal (nv3d-draw-refusal g 89 1 #x4000 #x1000000 0)) +nv3d-r-host+)
          (chk "refuse-host-no3d" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 0 #x4000 #x1000000 0)) +nv3d-r-host+)

          (setf (gfx-ref g draw instances) 2)
          (chk "refuse-draw" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-draw+)
          (setf (gfx-ref g draw instances) 1)

          ;; Depth refusals vs depth acceptance
          (setf (gfx-ref g depth test) 1)
          (chk "refuse-depth-notgt" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-depth+)
          (setf (gfx-ref g depth-target format) zf32-code)
          (chk "refuse-depth-noaddr" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-depth+)
          (setf (gfx-ref g depth-attachment address) #x320000
                (gfx-ref g depth-attachment layout) (gfx-code texture-layout linear))
          (chk "refuse-depth-linear" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-depth+)
          (setf (gfx-ref g depth-attachment layout) (gfx-code texture-layout block-linear))
          (chk "accept-depth-zf32" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000) +nv3d-r-ok+)
          (setf (gfx-ref g depth bounds-test) 1)
          (chk "refuse-depth-bounds" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-depth+)
          (setf (gfx-ref g depth bounds-test) 0 (gfx-ref g stencil test) 1)
          (chk "refuse-stencil-test" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-depth+)
          (setf (gfx-ref g stencil test) 0 (gfx-ref g depth-target stencil-format) z24s8-code)
          (chk "refuse-stencil-fmt" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-depth+)
          (setf (gfx-ref g depth-target stencil-format) 0 (gfx-ref g depth test) 0 (gfx-ref g depth-target format) 0
                (gfx-ref g depth-attachment address) 0)

          (setf (gfx-ref g color-target count) 2)
          (chk "refuse-target" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-target+)
          (setf (gfx-ref g color-target count) 1)

          (setf (gfx-ref g coordinates origin-bottom) 1)
          (chk "refuse-state" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-state+)
          (setf (gfx-ref g coordinates origin-bottom) 0)

          (setf (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate constant))
          (chk "refuse-input" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-input+)
          (setf (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex))

          (setf (gfx-ref g texture 0 enable) 1)
          (chk "refuse-tex" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-tex+)
          (setf (gfx-ref g texture 0 enable) 0)

          (put-prog #x10000 vs-w0 (isa.nvsass:sm53-assemble 'isa.nvsass::lds :rd 0 :ra 255 :offset 0 :size 4))
          (chk "refuse-local" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-local+)
          (put-prog #x10000 (logior vs-w0 (ash 1 (mod (dev.gpu.nvgpu::mx-sph-lo :vtg 'dev.gpu.nvgpu::does-global-store) 32))) w-nop)
          (chk "refuse-global" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-global+)
          (put-prog #x10000 vs-w0 (isa.nvsass:sm53-assemble 'isa.nvsass::jmp :addr 0))
          (chk "refuse-prog" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-prog+)
          (put-prog #x10000 vs-w0 w-nop)

          (chk "refuse-space" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 32)) +nv3d-r-space+)

          ;; Verify refusal counter table and formatted summary
          (chk "cnt-host"   (aref *nv3d-refusal-counts* +nv3d-r-host+)   2)
          (chk "cnt-draw"   (aref *nv3d-refusal-counts* +nv3d-r-draw+)   1)
          (chk "cnt-depth"  (aref *nv3d-refusal-counts* +nv3d-r-depth+)  6)
          (chk "cnt-target" (aref *nv3d-refusal-counts* +nv3d-r-target+) 1)
          (chk "cnt-state"  (aref *nv3d-refusal-counts* +nv3d-r-state+)  1)
          (chk "cnt-input"  (aref *nv3d-refusal-counts* +nv3d-r-input+)  1)
          (chk "cnt-prog"   (aref *nv3d-refusal-counts* +nv3d-r-prog+)   1)
          (chk "cnt-local"  (aref *nv3d-refusal-counts* +nv3d-r-local+)  1)
          (chk "cnt-tex"    (aref *nv3d-refusal-counts* +nv3d-r-tex+)    1)
          (chk "cnt-global" (aref *nv3d-refusal-counts* +nv3d-r-global+) 1)
          (chk "cnt-space"  (aref *nv3d-refusal-counts* +nv3d-r-space+)  1)
          (nv3d-refusal-status)
          (nv3d-reset-refusals)
          (chk "cnt-reset" (aref *nv3d-refusal-counts* +nv3d-r-depth+) 0)

          ;; 5. Stage into mock nvrm map and inspect emitted #xB197 pushbuffer words
          (hostisa.nvrm:nvrm-ref-enable :device #x1C8D :arch #x0130 :impl #x07 :fb-size #x100000000)
          (let ((stg-map (hostisa.nvrm:host-nvrm-map 0 0 #x8000))
                (pb-map  (hostisa.nvrm:host-nvrm-map 0 0 #x4000))
                (st (make-nv3d-staged)))
            (chk "stage-ok" (nv3d-stage-draw g st stg-map #x10000000 0 #x8000) +nv3d-r-ok+)
            (chk "stage-used-pos" (> (nv3ds-used st) 0) t)

            ;; (a) Pitch colour-only draw (depth-va = 0, tiled-p = 0)
            (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200010000 128 0 0)))
              (chk "pb-pitch-nonzero" (> pb-len 0) t)
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-color-target-width 0))
                (chk "pitch-ct-width-f" f 1) (chk "pitch-ct-width" w 128))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-color-target-memory 0))
                (chk "pitch-ct-mem-f" f 1)
                (chk "pitch-ct-mem" w (hostisa.nvrm:nvrm-3d-b197-word set-color-target-memory
                                        (layout :pitch) (third-dimension-control :third-dimension-defines-array-size))))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-select))
                (chk "pitch-zt-sel-f" f 1) (chk "pitch-zt-sel" w 0)))

            ;; (b) Blocklinear colour + depth draw (depth-va /= 0, tiled-p = 1)
            (setf (gfx-ref g depth test) 1
                  (gfx-ref g depth write) 1
                  (gfx-ref g depth-target format) zf32-code
                  (gfx-ref g depth-attachment address) #x320000
                  (gfx-ref g depth-attachment layout) (gfx-code texture-layout block-linear))
            (chk "accept-depth-emit" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-ok+)
            ;; Omitting depth-va (or passing 0) when depth test or write is enabled must refuse (never emit ZT=0 with depth on)
            (chk "emit-depth-no-va" (nv3d-emit-draw g st pb-map 0 #x4000 #x200020000 128 0 0) 0)
            (setf (gfx-ref g depth test) 0)
            (chk "emit-dwrite-no-va" (nv3d-emit-draw g st pb-map 0 #x4000 #x200020000 128 0 0) 0)
            (setf (gfx-ref g depth test) 1)
            (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200020000 0 #x300040000 1)))
              (chk "pb-depth-nonzero" (> pb-len 0) t)
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-color-target-width 0))
                (chk "tiled-ct-width-f" f 1) (chk "tiled-ct-width" w 16))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-color-target-memory 0))
                (chk "tiled-ct-mem-f" f 1)
                (chk "tiled-ct-mem" w (hostisa.nvrm:nvrm-3d-b197-word set-color-target-memory
                                        (layout :blocklinear) (third-dimension-control :third-dimension-defines-array-size))))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-a))
                (chk "depth-zt-a-f" f 1) (chk "depth-zt-a" w 3))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-b))
                (chk "depth-zt-b-f" f 1) (chk "depth-zt-b" w #x40000))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-format))
                (chk "depth-zt-fmt-f" f 1)
                (chk "depth-zt-fmt" w (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :zf32))))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-size-a))
                (chk "depth-zt-w-f" f 1) (chk "depth-zt-w" w 16))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-size-b))
                (chk "depth-zt-h-f" f 1) (chk "depth-zt-h" w 16))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-size-c))
                (chk "depth-zt-c-f" f 1)
                (chk "depth-zt-c" w (hostisa.nvrm:nvrm-3d-b197-word set-zt-size-c (third-dimension 1) (control :array-size-is-one))))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-select))
                (chk "depth-zt-sel-f" f 1) (chk "depth-zt-sel" w 1)))

            (hostisa.nvrm:host-nvrm-unmap stg-map)
            (hostisa.nvrm:host-nvrm-unmap pb-map)))))
    (format t "nvrm_nv3d: ~A~%" (if (= ok 1) "PASS" "FAIL"))))
