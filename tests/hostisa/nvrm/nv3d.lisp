;;;; nv3d.lisp - offline evaluated test for src/present/nv3d.lisp (refusals, counters, staging, pitch & blocklinear+depth pushbuffers).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *nv3d-test-up-calls* 0)
(defparameter *nv3d-test-dn-calls* 0)
(defparameter *nv3d-test-so-reload* #xF)
(defparameter *nv3d-test-tess-params* #x301)
(declaim (type u32 *nv3d-test-up-calls* *nv3d-test-dn-calls* *nv3d-test-so-reload* *nv3d-test-tess-params*))
(defun present-sw-so-reload-mask ()
  *nv3d-test-so-reload*)
(defun present-sw-so-clear-reload (mask)
  (declare (type u32 mask))
  (setq *nv3d-test-so-reload* (logand *nv3d-test-so-reload* (logand (lognot mask) #xF)))
  nil)
(defun present-sw-tess-params ()
  *nv3d-test-tess-params*)
(defun nv3d-surf-xfer-upload (sl va bytes w h p fmt tiled bh is-depth)
  (declare (type u32 sl w h p fmt tiled bh is-depth) (type u64 va bytes)
           (ignore sl va bytes w h p fmt tiled bh is-depth))
  (setq *nv3d-test-up-calls* (wrap 32 (+ *nv3d-test-up-calls* 1)))
  1)
(defun nv3d-surf-xfer-download (sl va bytes w h p fmt tiled bh is-depth)
  (declare (type u32 sl w h p fmt tiled bh is-depth) (type u64 va bytes)
           (ignore sl va bytes w h p fmt tiled bh is-depth))
  (setq *nv3d-test-dn-calls* (wrap 32 (+ *nv3d-test-dn-calls* 1)))
  1)

(defun pb-count-method (pb-map pb-bytes target-meth)
  "Count occurrences of TARGET-METH in pushbuffer PB-MAP[0..PB-BYTES)."
  (declare (type u64 pb-map) (type u32 pb-bytes target-meth))
  (let ((off 0) (cnt 0))
    (declare (type u32 off cnt))
    (loop while (< (+ off 4) pb-bytes) do
      (let* ((hdr (nv3d-mem-read32 pb-map (wrap 64 off)))
             (mode (ldb (byte 3 29) hdr))
             (n (ldb (byte 13 16) hdr))
             (m0 (* 4 (ldb (byte 12 0) hdr))))
        (declare (type u32 hdr mode n m0))
        (incf off 4)
        (dotimes (i n)
          (when (<= (+ off 4) pb-bytes)
            (let ((m (if (= mode 1) (+ m0 (* 4 i)) m0)))
              (declare (type u32 m))
              (when (= m target-meth) (incf cnt))))
          (incf off 4))))
    cnt))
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
    ;; 1. Declarative depth & stencil format table derived from core:*texfmts* + #xB197 SET_ZT_FORMAT
    (let ((zf32-code (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v zf32)))
          (z16-code  (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v z16)))
          (x8z24-code (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v x8z24)))
          (z24s8-code (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v z24s8)))
          (s8z24-code (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v s8z24)))
          (zf32s8-code (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v zf32-x24s8)))
          (s8-code   (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d set-zt-format v s8)))
          (rgba-code (dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d set-color-target-format v a8b8g8r8)))
          (srgb-code (dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d set-color-target-format v a8bl8gl8rl8))))
      (chk "dfmt-zf32"   (nv3d-depth-format zf32-code)   (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :zf32)))
      (chk "dfmt-z16"    (nv3d-depth-format z16-code)    (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :z16)))
      (chk "dfmt-x8z24"  (nv3d-depth-format x8z24-code)  (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :x8z24)))
      (chk "dfmt-z24s8"  (nv3d-depth-format z24s8-code)  (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :z24s8)))
      (chk "dfmt-s8z24"  (nv3d-depth-format s8z24-code)  (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :s8z24)))
      (chk "dfmt-zf32s8" (nv3d-depth-format zf32s8-code) (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :zf32-x24s8)))
      (chk "dfmt-s8"     (nv3d-depth-format s8-code)     (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :s8)))
      (chk "dfmt-zero"   (nv3d-depth-format 0) 0)
      (chk "cfmt-rgba"   (nv3d-color-format rgba-code)   (hostisa.nvrm:nvrm-3d-b197-word set-color-target-format (v :a8b8g8r8)))
      (chk "cfmt-srgb"   (nv3d-color-format srgb-code)   (hostisa.nvrm:nvrm-3d-b197-word set-color-target-format (v :a8bl8gl8rl8)))
      (chk "cfmt-srgb-p" (nv3d-color-srgb-p srgb-code) 1)
      (chk "cfmt-lin-p"  (nv3d-color-srgb-p rgba-code) 0)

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
          ;; Index buffer data in guest RAM at #x13000 (U8: 0,1,2,3; U16/U32 values)
          (mem-write 32 #x13000 #x03020100)
          (mem-write 32 #x13004 #x00020001)
          (mem-write 32 #x13008 #x00000002)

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

          (setf (gfx-ref g draw instances) 65)
          (chk "refuse-draw" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-draw+)
          (setf (gfx-ref g draw instances) 1)

          ;; Depth, stencil & depth-bounds refusals vs acceptance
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
          (chk "accept-depth-bounds" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000) +nv3d-r-ok+)
          (setf (gfx-ref g depth bounds-test) 0 (gfx-ref g stencil test) 1)
          ;; Stencil test without stencil format (ZF32 is depth-only) -> refused
          (chk "refuse-stencil-nostgt" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-depth+)
          ;; Mismatched separate depth & stencil formats -> refused
          (setf (gfx-ref g depth-target stencil-format) z24s8-code)
          (chk "refuse-stencil-mismatch" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-depth+)
          ;; Combined depth+stencil formats (Z24S8, S8Z24, ZF32_X24S8) + stencil test + depth bounds -> accepted
          (setf (gfx-ref g depth-target format) z24s8-code (gfx-ref g depth-target stencil-format) z24s8-code
                (gfx-ref g depth bounds-test) 1)
          (chk "accept-z24s8-stencil-bounds" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000) +nv3d-r-ok+)
          (setf (gfx-ref g depth-target format) s8z24-code (gfx-ref g depth-target stencil-format) s8z24-code)
          (chk "accept-s8z24-stencil" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000) +nv3d-r-ok+)
          (setf (gfx-ref g depth-target format) zf32s8-code (gfx-ref g depth-target stencil-format) zf32s8-code)
          (chk "accept-zf32s8-stencil" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000) +nv3d-r-ok+)
          ;; Stencil-only target (S8) with depth test/write/bounds off -> accepted
          (setf (gfx-ref g depth test) 0 (gfx-ref g depth bounds-test) 0
                (gfx-ref g depth-target format) 0 (gfx-ref g depth-target stencil-format) s8-code)
          (chk "accept-s8-only" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000) +nv3d-r-ok+)
          ;; Invalid GOB height > 5 in depth tile-mode -> refused
          (setf (gfx-ref g depth-attachment tile-mode) 6)
          (chk "refuse-depth-gob6" (nv3d-note-refusal (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000)) +nv3d-r-depth+)
          (setf (gfx-ref g depth-attachment tile-mode) 0
                (gfx-ref g stencil test) 0 (gfx-ref g depth-target stencil-format) 0
                (gfx-ref g depth test) 0 (gfx-ref g depth-target format) 0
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

            ;; (c) Stencil & depth-bounds emit guard (depth-va = 0 refused) and combined Z24S8 emit
            (setf (gfx-ref g depth test) 0 (gfx-ref g depth write) 0
                  (gfx-ref g depth bounds-test) 1 (gfx-ref g stencil test) 0
                  (gfx-ref g depth-target format) z24s8-code (gfx-ref g depth-target stencil-format) z24s8-code)
            (chk "emit-dbounds-no-va" (nv3d-emit-draw g st pb-map 0 #x4000 #x200020000 128 0 0) 0)
            (setf (gfx-ref g depth bounds-test) 0 (gfx-ref g stencil test) 1)
            (chk "emit-stencil-no-va" (nv3d-emit-draw g st pb-map 0 #x4000 #x200020000 128 0 0) 0)
            (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200020000 0 #x300040000 1 0 0)))
              (chk "pb-stencil-nonzero" (> pb-len 0) t)
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-format))
                (chk "stencil-zt-fmt-f" f 1)
                (chk "stencil-zt-fmt" w (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :z24s8)))))

            ;; (d) Dynamic blocklinear GOB height (0..5 -> :one-gob..:thirtytwo-gobs, >5 refused)
            (chk "emit-ct-bh-oob" (nv3d-emit-draw g st pb-map 0 #x4000 #x200020000 0 #x300040000 1 6 0) 0)
            (chk "emit-zt-bh-oob" (nv3d-emit-draw g st pb-map 0 #x4000 #x200020000 0 #x300040000 1 0 6) 0)
            (dotimes (bh 6)
              (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200020000 0 #x300040000 1 bh bh)))
                (chk "gob-pb-nonzero" (> pb-len 0) t)
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-color-target-memory 0))
                  (chk "gob-ct-mem-f" f 1)
                  (chk "gob-ct-mem" w (hostisa.nvrm:nvrm-3d-b197-word set-color-target-memory
                                        (block-width :one-gob) (block-height bh) (block-depth :one-gob)
                                        (layout :blocklinear) (third-dimension-control :third-dimension-defines-array-size))))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-block-size))
                  (chk "gob-zt-blk-f" f 1)
                  (chk "gob-zt-blk" w (hostisa.nvrm:nvrm-3d-b197-word set-zt-block-size
                                        (width :one-gob) (height bh) (depth :one-gob))))))

            ;; (e) Indexed draws: U8/U16/U32 acceptance, staging, pushbuffer words, and null/0/bad-type/overflow refusals
            (setf (gfx-ref g stencil test) 0 (gfx-ref g depth-target format) 0 (gfx-ref g depth-target stencil-format) 0
                  (gfx-ref g depth-attachment address) 0
                  (gfx-ref g draw kind) (gfx-code draw-kind indexed)
                  (gfx-ref g draw first) 1 (gfx-ref g draw count) 3)
            ;; Null IB -> +nv3d-r-input+
            (setf (gfx-ref g index address) 0 (gfx-ref g index buffer) 0 (gfx-ref g index offset) 0
                  (gfx-ref g index size) 12 (gfx-ref g index type) (gfx-code index-type uint32))
            (chk "refuse-ib-null" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-input+)
            ;; Zero-size IB -> +nv3d-r-input+
            (setf (gfx-ref g index address) #x13000 (gfx-ref g index size) 0)
            (chk "refuse-ib-zero" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-input+)
            ;; Invalid index type -> +nv3d-r-input+
            (setf (gfx-ref g index size) 12 (gfx-ref g index type) 99)
            (chk "refuse-ib-type" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-input+)
            ;; Overflow IB (including u64-wrap ib-size) -> +nv3d-r-space+
            (setf (gfx-ref g index type) (gfx-code index-type uint32) (gfx-ref g index size) #x10000)
            (chk "refuse-ib-space" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000 #x10000000 0) +nv3d-r-space+)
            (setf (gfx-ref g index size) #xFFFFFFFFFFFFFFFF)
            (chk "refuse-ib-wrap" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x4000 #x10000000 0) +nv3d-r-space+)
            ;; Emit indexed draw with unstaged ib-va = 0 -> refused (0)
            (setf (nv3ds-ib-va st) 0 (gfx-ref g index size) 12)
            (chk "emit-ib-no-va" (nv3d-emit-draw g st pb-map 0 #x4000 #x200010000 128 0 0) 0)
            ;; Valid U8, U16, U32 indexed draws (including primitive restart + buffer/offset fallback for U16)
            (setf (gfx-ref g primitive restart) 1 (gfx-ref g primitive restart-index) #xFFFF)
            (dolist (spec (list (list (gfx-code index-type uint8)  4  (hostisa.nvrm:nvrm-3d-b197-word set-index-buffer-e (index-size :one-byte))   0)
                                (list (gfx-code index-type uint16) 8  (hostisa.nvrm:nvrm-3d-b197-word set-index-buffer-e (index-size :two-bytes))  1)
                                (list (gfx-code index-type uint32) 12 (hostisa.nvrm:nvrm-3d-b197-word set-index-buffer-e (index-size :four-bytes)) 0)))
              (destructuring-bind (ity isz exp-e use-buf) spec
                (setf (gfx-ref g index type) ity (gfx-ref g index size) isz)
                (if (= use-buf 1)
                    (setf (gfx-ref g index address) 0 (gfx-ref g index buffer) #x12800 (gfx-ref g index offset) #x800)
                    (setf (gfx-ref g index address) #x13000 (gfx-ref g index buffer) 0 (gfx-ref g index offset) 0))
                (chk "ib-accept" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-ok+)
                (chk "ib-stage"  (nv3d-stage-draw g st stg-map #x10000000 0 #x8000) +nv3d-r-ok+)
                (chk "ib-va-pos" (> (nv3ds-ib-va st) 0) t)
                (chk "ib-va-align16" (logand (nv3ds-ib-va st) 15) 0)
                (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200010000 128 0 0)))
                  (chk "ib-pb-nonzero" (> pb-len 0) t)
                  (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-index-buffer-e))
                    (chk "ib-e-f" f 1) (chk "ib-e" w exp-e))
                  (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-index-buffer-f))
                    (chk "ib-f-f" f 1) (chk "ib-f" w 1))
                  (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method draw-index-buffer))
                    (chk "ib-draw-f" f 1) (chk "ib-draw" w 3))
                  (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-da-primitive-restart))
                    (chk "ib-pr-f" f 1) (chk "ib-pr" w 1))
                  (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-da-primitive-restart-index))
                    (chk "ib-pri-f" f 1) (chk "ib-pri" w #xFFFF)))))

            ;; (f) TIC/TSC texture & sampler staging, dry-run parity, pushbuffer words, and refusals
            (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                  (gfx-ref g draw first) 0 (gfx-ref g draw count) 3
                  (gfx-ref g primitive restart) 0)
            ;; Populate 8x4 linear RGBA8 texels in guest RAM at #x14000 (pitch 32, 128 bytes)
            (dotimes (i 32) (mem-write 32 (+ #x14000 (* 4 i)) (+ #xFF001100 i)))
            (setf (gfx-ref g texture 0 enable) 1
                  (gfx-ref g texture 0 kind) (gfx-code texture-kind d2)
                  (gfx-ref g texture 0 format) rgba-code
                  (gfx-ref g texture 0 address) #x14000
                  (gfx-ref g texture 0 layout) (gfx-code texture-layout linear)
                  (gfx-ref g texture 0 pitch) 32
                  (gfx-ref g texture 0 width) 8
                  (gfx-ref g texture 0 height) 4
                  (gfx-ref g texture 0 depth) 1
                  (gfx-ref g texture 0 levels) 1
                  (gfx-ref g texture 0 layers) 1
                  (gfx-ref g texture 0 base-layer) 0
                  (gfx-ref g texture 0 base-level) 0
                  (gfx-ref g texture 0 view-levels) 0
                  (gfx-ref g texture 0 samples) 1
                  (gfx-ref g texture 0 border) 0
                  (gfx-ref g texture 0 srgb) 0
                  (gfx-ref g texture 0 unnormalized) 0
                  (gfx-ref g texture 0 tile-mode) 0
                  (gfx-ref g texture 0 swizzle-r) (gfx-code component-swizzle r)
                  (gfx-ref g texture 0 swizzle-g) (gfx-code component-swizzle g)
                  (gfx-ref g texture 0 swizzle-b) (gfx-code component-swizzle b)
                  (gfx-ref g texture 0 swizzle-a) (gfx-code component-swizzle a)
                  (gfx-ref g sampler 0 address-u) (gfx-code address-mode repeat)
                  (gfx-ref g sampler 0 address-v) (gfx-code address-mode repeat)
                  (gfx-ref g sampler 0 address-w) (gfx-code address-mode repeat)
                  (gfx-ref g sampler 0 min-filter) (gfx-code filter linear)
                  (gfx-ref g sampler 0 mag-filter) (gfx-code filter linear)
                  (gfx-ref g sampler 0 mipmap-mode) (gfx-code mipmap-mode none)
                  (gfx-ref g sampler 0 reduction) (gfx-code reduction-mode average)
                  (gfx-ref g sampler 0 anisotropy) 1.0
                  (gfx-ref g sampler 0 lod-bias) 0.0
                  (gfx-ref g sampler 0 min-lod) 0.0
                  (gfx-ref g sampler 0 max-lod) 15.0)
            ;; Refusal cases: unsupported format, null address, unsupported extent/pitch, scratch overflow
            (setf (gfx-ref g texture 0 format) #xDEAD)
            (chk "refuse-tex-fmt" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-tex+)
            (setf (gfx-ref g texture 0 format) rgba-code (gfx-ref g texture 0 address) 0)
            (chk "refuse-tex-null" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-tex+)
            (setf (gfx-ref g texture 0 address) #x14000 (gfx-ref g texture 0 levels) 2)
            (chk "refuse-tex-lin-mip" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-tex+)
            (setf (gfx-ref g texture 0 levels) 1 (gfx-ref g texture 0 pitch) 30)
            (chk "refuse-tex-pitch" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-tex+)
            (setf (gfx-ref g texture 0 pitch) 32)
            (chk "refuse-tex-space" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x600 #x10000000 0) +nv3d-r-space+)
            ;; Valid linear RGBA8 2D texture draw: dry-run == live used bytes, TIC/TSC descriptors, pushbuffer words
            (chk "accept-tex-rgba" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-ok+)
            ;; Emit guard: textures enabled in gfx but tex-count == 0 -> refused (0)
            (setf (nv3ds-tex-count st) 0)
            (chk "emit-tex-unstaged" (nv3d-emit-draw g st pb-map 0 #x4000 #x200010000 128 0 0) 0)
            (let ((dry-st (make-nv3d-staged))
                  (exp-words (make-array 8 :element-type 'u32 :initial-element 0)))
              (chk "tex-dry-ok" (nv3d-stage-draw g dry-st 0 #x10000000 0 #x8000 0 0) +nv3d-r-ok+)
              (chk "tex-live-ok" (nv3d-stage-draw g st stg-map #x10000000 0 #x8000 0 0) +nv3d-r-ok+)
              (chk "tex-dry-live-eq" (nv3ds-used dry-st) (nv3ds-used st))
              (chk "tex-count-1" (nv3ds-tex-count st) 1)
              (chk "tex-mask-1" (nv3ds-tex-mask st) 1)
              (chk "tex-tic-va-pos" (> (nv3ds-tic-pool-va st) 0) t)
              (chk "tex-tsc-va-pos" (> (nv3ds-tsc-pool-va st) 0) t)
              (chk "tex-va-align128" (logand (aref (nv3ds-tex-va st) 0) 127) 0)
              ;; Compare slot 1 of TIC and TSC pools against mx-texture-head / mx-sampler-head
              (let ((tic-off (wrap 32 (- (nv3ds-tic-pool-va st) #x10000000)))
                    (tsc-off (wrap 32 (- (nv3ds-tsc-pool-va st) #x10000000)))
                    (tic-nz 0) (tsc-nz 0))
                (dotimes (k 8)
                  (chk "tic-slot0-z" (hostisa.nvrm:host-nvrm-map-read32 stg-map (+ tic-off (* 4 k))) 0)
                  (chk "tsc-slot0-z" (hostisa.nvrm:host-nvrm-map-read32 stg-map (+ tsc-off (* 4 k))) 0))
                (chk "exp-tic-ok" (hostisa.nvrm:nvrm-3d-texture-head g 0 (nv3d-texture-key rgba-code) (aref (nv3ds-tex-va st) 0) exp-words) 0)
                (dotimes (k 8)
                  (let ((w (hostisa.nvrm:host-nvrm-map-read32 stg-map (+ tic-off 32 (* 4 k)))))
                    (when (/= w 0) (setq tic-nz 1))
                    (chk "tic-slot1-w" w (aref exp-words k))))
                (chk "tic-slot1-nz" tic-nz 1)
                (chk "exp-tsc-ok" (hostisa.nvrm:nvrm-3d-sampler-head g 0 exp-words) 0)
                (dotimes (k 8)
                  (let ((w (hostisa.nvrm:host-nvrm-map-read32 stg-map (+ tsc-off 32 (* 4 k)))))
                    (when (/= w 0) (setq tsc-nz 1))
                    (chk "tsc-slot1-w" w (aref exp-words k))))
                (chk "tsc-slot1-nz" tsc-nz 1))
              ;; Verify pushbuffer contains pool, sampler-binding, bindless, and cache-invalidate methods
              (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200010000 128 0 0)))
                (chk "tex-pb-nonzero" (> pb-len 0) t)
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-tex-header-pool-a))
                  (chk "pb-tic-a-f" f 1) (chk "pb-tic-a" w (wrap 32 (ash (nv3ds-tic-pool-va st) -32))))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-tex-header-pool-b))
                  (chk "pb-tic-b-f" f 1) (chk "pb-tic-b" w (wrap 32 (nv3ds-tic-pool-va st))))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-tex-header-pool-c))
                  (chk "pb-tic-c-f" f 1) (chk "pb-tic-c" w 32))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-tex-sampler-pool-a))
                  (chk "pb-tsc-a-f" f 1) (chk "pb-tsc-a" w (wrap 32 (ash (nv3ds-tsc-pool-va st) -32))))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-tex-sampler-pool-b))
                  (chk "pb-tsc-b-f" f 1) (chk "pb-tsc-b" w (wrap 32 (nv3ds-tsc-pool-va st))))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-tex-sampler-pool-c))
                  (chk "pb-tsc-c-f" f 1) (chk "pb-tsc-c" w 32))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-sampler-binding))
                  (chk "pb-sbind-f" f 1) (chk "pb-sbind" w (hostisa.nvrm:nvrm-3d-b197-word set-sampler-binding (v :independently))))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-bindless-texture))
                  (chk "pb-bindless-f" f 1) (chk "pb-bindless" w 2))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method invalidate-sampler-cache))
                  (chk "pb-inv-tsc-f" f 1) (chk "pb-inv-tsc" w 0))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method invalidate-texture-header-cache))
                  (chk "pb-inv-tic-f" f 1) (chk "pb-inv-tic" w 0))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method invalidate-texture-data-cache))
                  (chk "pb-inv-tdc-f" f 1) (chk "pb-inv-tdc" w 0)))
              ;; (f2) Guest CB texture handle remapping (PR 7):
              ;;   Block-linear texture refusal, single & multi-unit CB remap, pre-staging refusals
              ;;   (hvalid=0, unaligned, OOB offset/bank/stage, unbound CB, disagreeing bank, dup slot,
              ;;   unremapped flag), and 2-draw stale-unit clearing.
              (setf (gfx-ref g texture 0 layout) (gfx-code texture-layout block-linear))
              (chk "refuse-tex-bl" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-tex+)
              (chk "stage-refuse-bl" (nv3d-stage-draw g st stg-map #x10000000 0 #x8000 0 0) +nv3d-r-tex+)
              (setf (gfx-ref g texture 0 layout) (gfx-code texture-layout linear))
              (let ((hi-handle (logior 512 (ash 777 20)))
                    (hi-handle2 (logior 600 (ash 888 20)))
                    (fs-cb3-idx (+ (* 4 18) 3)))
                (declare (type u32 hi-handle hi-handle2 fs-cb3-idx))
                (dotimes (i 64) (mem-write 32 (+ #x15000 (* 4 i)) 0))
                (mem-write 32 (+ #x15000 #x24) hi-handle)
                (mem-write 32 (+ #x15000 #x30) hi-handle2)
                (setf (gfx-ref g constant-buffer fs-cb3-idx address) #x15000
                      (gfx-ref g constant-buffer fs-cb3-idx size) #x100)
                (sw-tx-handle-reset)
                ;; handle-valid = 0 -> refused pre-staging & in stage-draw
                (chk "remap-refuse-invalid" (nv3d-stage-draw g st stg-map #x10000000 0 #x8000 0 1) +nv3d-r-tex+)
                (chk "remap-drawref-invalid" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0 0 1) +nv3d-r-tex+)
                ;; unaligned handle-offset (#x22) -> refused
                (setf (aref *sw-tx-hvalid* 0) 1
                      (aref *sw-tx-hbank* 0) 3
                      (aref *sw-tx-hstage* 0) 1
                      (aref *sw-tx-hoff* 0) #x22)
                (chk "remap-refuse-unalign" (nv3d-stage-draw g st stg-map #x10000000 0 #x8000 0 1) +nv3d-r-tex+)
                ;; out-of-bounds handle-offset (#x100 >= size #x100) -> refused
                (setf (aref *sw-tx-hoff* 0) #x100)
                (chk "remap-refuse-oob" (nv3d-stage-draw g st stg-map #x10000000 0 #x8000 0 1) +nv3d-r-tex+)
                ;; OOB bank (18), OOB stage (3), unbound CB, and *sw-tx-unremapped* = 1 -> refused
                (setf (aref *sw-tx-hoff* 0) #x24 (aref *sw-tx-hbank* 0) 18)
                (chk "remap-refuse-bank-oob" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0 0 1) +nv3d-r-tex+)
                (setf (aref *sw-tx-hbank* 0) 3 (aref *sw-tx-hstage* 0) 3)
                (chk "remap-refuse-stage-oob" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0 0 1) +nv3d-r-tex+)
                (setf (aref *sw-tx-hstage* 0) 1 (gfx-ref g constant-buffer fs-cb3-idx address) 0)
                (chk "remap-refuse-cb-unbound" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0 0 1) +nv3d-r-tex+)
                (setf (gfx-ref g constant-buffer fs-cb3-idx address) #x15000 *sw-tx-unremapped* 1)
                (chk "remap-refuse-unremapped" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0 0 1) +nv3d-r-tex+)
                (setq *sw-tx-unremapped* 0)
                ;; valid offset #x24 in FS CB3 -> accepted, staged GPU CB patched to (1 | (1 << 20)), guest RAM untouched!
                (chk "remap-drawref-ok" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0 0 1) +nv3d-r-ok+)
                (chk "remap-dry-ok" (nv3d-stage-draw g dry-st 0 #x10000000 0 #x8000 0 1) +nv3d-r-ok+)
                (chk "remap-live-ok" (nv3d-stage-draw g st stg-map #x10000000 0 #x8000 0 1) +nv3d-r-ok+)
                (chk "remap-dry-eq" (nv3ds-used dry-st) (nv3ds-used st))
                (chk "remap-bank-3" (nv3ds-bindless-bank st) 3)
                (let* ((sidx (+ 72 3))
                       (cb-off (wrap 32 (- (aref (nv3ds-cb-va st) sidx) #x10000000)))
                       (patched (nv3d-mem-read32 stg-map (+ (wrap 64 cb-off) #x24)))
                       (guest-after (present-sw-read32 (+ #x15000 #x24))))
                  (declare (type u32 sidx cb-off patched guest-after))
                  (chk "remap-patched-h" patched (logior 1 (ash 1 20)))
                  (chk "remap-guest-intact" guest-after hi-handle))
                (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200010000 128 0 0)))
                  (chk "remap-pb-nz" (> pb-len 0) t)
                  (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-bindless-texture))
                    (chk "remap-bindless-f" f 1) (chk "remap-bindless-w" w 3)))
                ;; Multi-unit remap: enable unit 1, verify disagreeing bank + duplicate slot refusals, then 2-unit patch
                (setf (gfx-ref g texture 1 enable) 1 (gfx-ref g texture 1 kind) (gfx-code texture-kind d2)
                      (gfx-ref g texture 1 format) rgba-code (gfx-ref g texture 1 address) #x14000
                      (gfx-ref g texture 1 layout) (gfx-code texture-layout linear)
                      (gfx-ref g texture 1 width) 4 (gfx-ref g texture 1 height) 4 (gfx-ref g texture 1 depth) 1
                      (gfx-ref g texture 1 levels) 1 (gfx-ref g texture 1 layers) 1 (gfx-ref g texture 1 samples) 1
                      (gfx-ref g texture 1 pitch) 32
                      (gfx-ref g texture 1 swizzle-r) (gfx-code component-swizzle r)
                      (gfx-ref g texture 1 swizzle-g) (gfx-code component-swizzle g)
                      (gfx-ref g texture 1 swizzle-b) (gfx-code component-swizzle b)
                      (gfx-ref g texture 1 swizzle-a) (gfx-code component-swizzle a)
                      (gfx-ref g sampler 1 address-u) (gfx-code address-mode clamp-to-edge)
                      (gfx-ref g sampler 1 address-v) (gfx-code address-mode clamp-to-edge)
                      (gfx-ref g sampler 1 address-w) (gfx-code address-mode clamp-to-edge)
                      (gfx-ref g sampler 1 min-filter) (gfx-code filter nearest)
                      (gfx-ref g sampler 1 mag-filter) (gfx-code filter nearest)
                      (gfx-ref g sampler 1 mipmap-mode) (gfx-code mipmap-mode none)
                      (gfx-ref g sampler 1 reduction) (gfx-code reduction-mode average))
                ;; disagreeing bank (unit 0 bank 3 vs unit 1 bank 2) -> refused
                (setf (aref *sw-tx-hvalid* 1) 1 (aref *sw-tx-hbank* 1) 2 (aref *sw-tx-hstage* 1) 1 (aref *sw-tx-hoff* 1) #x30)
                (chk "remap-refuse-bank-diff" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0 0 1) +nv3d-r-tex+)
                ;; duplicate (stage, bank, offset) across units 0 and 1 -> refused
                (setf (aref *sw-tx-hbank* 1) 3 (aref *sw-tx-hoff* 1) #x24)
                (chk "remap-refuse-dup-slot" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0 0 1) +nv3d-r-tex+)
                ;; valid 2-unit remap at #x24 and #x30 -> both patched, guest intact
                (setf (aref *sw-tx-hoff* 1) #x30)
                (chk "remap-2u-ok" (nv3d-stage-draw g st stg-map #x10000000 0 #x8000 0 1) +nv3d-r-ok+)
                (let* ((sidx (+ 72 3))
                       (cb-off (wrap 32 (- (aref (nv3ds-cb-va st) sidx) #x10000000)))
                       (p0 (nv3d-mem-read32 stg-map (+ (wrap 64 cb-off) #x24)))
                       (p1 (nv3d-mem-read32 stg-map (+ (wrap 64 cb-off) #x30))))
                  (declare (type u32 sidx cb-off p0 p1))
                  (chk "remap-2u-p0" p0 (logior 1 (ash 1 20)))
                  (chk "remap-2u-p1" p1 (logior 2 (ash 2 20)))
                  (chk "remap-2u-g1" (present-sw-read32 (+ #x15000 #x30)) hi-handle2))
                ;; 2-draw stale-unit clearing: reset metadata, keep only unit 0 -> unit 1 cleared and draw 2 passes
                (sw-tx-handle-reset)
                (setf (gfx-ref g texture 1 enable) 0
                      (aref *sw-tx-hvalid* 0) 1 (aref *sw-tx-hbank* 0) 3 (aref *sw-tx-hstage* 0) 1 (aref *sw-tx-hoff* 0) #x24)
                (chk "remap-draw2-stale-clear" (aref *sw-tx-hvalid* 1) 0)
                (chk "remap-draw2-ok" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0 0 1) +nv3d-r-ok+)
                (sw-tx-handle-reset)
                (setf (gfx-ref g constant-buffer fs-cb3-idx address) 0
                      (gfx-ref g constant-buffer fs-cb3-idx size) 0)))
            ;; Texture opcode gating: bound TEXS accepted when tcount > 0, refused when tcount == 0;
            ;; bindless TEX_B (#xDE80000000000000) and TLD (#xDC00000000000000) refused even when tcount > 0.
            (put-prog #x10400 fs-w0 (isa.nvsass:sm53-assemble 'isa.nvsass::texs))
            (chk "accept-tex-op-with-tex" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-ok+)
            (put-prog #x10400 fs-w0 #xDE80000000000000)
            (chk "refuse-texb-with-tex" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-tex+)
            (put-prog #x10400 fs-w0 #xDC00000000000000)
            (chk "refuse-tld-with-tex" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-tex+)
            (put-prog #x10400 fs-w0 (isa.nvsass:sm53-assemble 'isa.nvsass::texs))
            (setf (gfx-ref g texture 0 enable) 0)
            (chk "refuse-tex-op-no-tex" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-tex+)
            (put-prog #x10400 fs-w0 w-nop)

            ;; (g) MRT (2-RT, 4-RT), sRGB, mixed sRGB+linear & mixed pitch+depth refusals
            (let ((tgts (make-nv3d-targets)))
              ;; nrt = 0 and nrt = 9 refused
              (setf (gfx-ref g color-target count) 0)
              (chk "refuse-mrt-0" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-target+)
              (setf (gfx-ref g color-target count) 9)
              (chk "refuse-mrt-9" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-target+)
              ;; 2-RT linear MRT
              (setf (gfx-ref g color-target count) 2
                    (gfx-ref g color-target 0 format) rgba-code
                    (gfx-ref g color-target 1 format) rgba-code
                    (gfx-ref g blend count) 2
                    (gfx-ref g blend 1 write-enable) 1 (gfx-ref g blend 1 write-mask) #xF (gfx-ref g blend 1 enable) 0)
              (chk "accept-mrt-2" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-ok+)
              (chk "stage-mrt-2" (nv3d-stage-draw g st stg-map #x10000000 0 #x8000) +nv3d-r-ok+)
              (setf (nv3dt-nrt tgts) 2 (nv3dt-z-va tgts) 0 (nv3dt-z-bh tgts) 0)
              (dotimes (rt 2)
                (setf (aref (nv3dt-rt-va tgts) rt) (+ #x200010000 (* rt #x10000))
                      (aref (nv3dt-rt-pitch tgts) rt) 128
                      (aref (nv3dt-rt-tiled tgts) rt) 0
                      (aref (nv3dt-rt-bh tgts) rt) 0))
              (let ((pb-len (nv3d-emit-draw-mrt g st tgts pb-map 0 #x4000)))
                (chk "mrt2-pb-nz" (> pb-len 0) t)
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-ct-select))
                  (chk "mrt2-sel-f" f 1)
                  (chk "mrt2-sel" w (hostisa.nvrm:nvrm-3d-b197-word set-ct-select (target-count 2) (target0 0) (target1 1)
                                      (target2 2) (target3 3) (target4 4) (target5 5) (target6 6) (target7 7))))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-color-target-b 1))
                  (chk "mrt2-rt1-b-f" f 1) (chk "mrt2-rt1-b" w #x20000))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-srgb-write))
                  (chk "mrt2-srgb-f" f 1) (chk "mrt2-srgb" w 0)))
              ;; 4-RT linear MRT
              (setf (gfx-ref g color-target count) 4 (gfx-ref g blend count) 4)
              (dotimes (rt 4)
                (setf (gfx-ref g color-target rt format) rgba-code
                      (gfx-ref g blend rt write-enable) 1 (gfx-ref g blend rt write-mask) #xF (gfx-ref g blend rt enable) 0
                      (aref (nv3dt-rt-va tgts) rt) (+ #x200010000 (* rt #x10000))
                      (aref (nv3dt-rt-pitch tgts) rt) 128 (aref (nv3dt-rt-tiled tgts) rt) 0 (aref (nv3dt-rt-bh tgts) rt) 0))
              (setf (nv3dt-nrt tgts) 4)
              (chk "accept-mrt-4" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-ok+)
              (let ((pb-len (nv3d-emit-draw-mrt g st tgts pb-map 0 #x4000)))
                (chk "mrt4-pb-nz" (> pb-len 0) t)
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-ct-select))
                  (chk "mrt4-sel-f" f 1) (chk "mrt4-sel-cnt" (logand w 15) 4))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-color-target-b 3))
                  (chk "mrt4-rt3-b-f" f 1) (chk "mrt4-rt3-b" w #x40000)))
              ;; Mixed pitch RT + active depth refused in nv3d-emit-draw-mrt
              (setf (gfx-ref g depth-target format) zf32-code (nv3dt-nrt tgts) 2 (nv3dt-z-va tgts) #x300040000
                    (aref (nv3dt-rt-tiled tgts) 0) 1 (aref (nv3dt-rt-tiled tgts) 1) 0)
              (chk "mrt-pitch-depth-refuse" (nv3d-emit-draw-mrt g st tgts pb-map 0 #x4000) 0)
              (setf (gfx-ref g depth-target format) 0 (nv3dt-z-va tgts) 0 (aref (nv3dt-rt-tiled tgts) 0) 0)
              ;; Single-RT sRGB -> SET_SRGB_WRITE = :true
              (setf (gfx-ref g color-target count) 1 (gfx-ref g blend count) 1
                    (gfx-ref g color-target 0 format) srgb-code)
              (chk "accept-srgb-1" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-ok+)
              (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200010000 128 0 0)))
                (chk "srgb1-pb-nz" (> pb-len 0) t)
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-srgb-write))
                  (chk "srgb1-wr-f" f 1) (chk "srgb1-wr" w 1)))
              ;; 2-RT all-sRGB -> accepted, SET_SRGB_WRITE = :true
              (setf (gfx-ref g color-target count) 2 (gfx-ref g blend count) 2
                    (gfx-ref g color-target 0 format) srgb-code (gfx-ref g color-target 1 format) srgb-code
                    (nv3dt-nrt tgts) 2)
              (chk "accept-srgb-2" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-ok+)
              (let ((pb-len (nv3d-emit-draw-mrt g st tgts pb-map 0 #x4000)))
                (chk "srgb2-pb-nz" (> pb-len 0) t)
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-srgb-write))
                  (chk "srgb2-wr-f" f 1) (chk "srgb2-wr" w 1)))
              ;; Mixed sRGB + linear MRT -> refused in both draw-refusal and emit-draw-mrt
              (setf (gfx-ref g color-target 1 format) rgba-code)
              (chk "refuse-mixed-srgb" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-target+)
              (chk "emit-mixed-srgb" (nv3d-emit-draw-mrt g st tgts pb-map 0 #x4000) 0)
              (setf (gfx-ref g color-target count) 1 (gfx-ref g blend count) 1
                    (gfx-ref g color-target 0 format) rgba-code))

            ;; (h) Card-resident VRAM surface cache & ownership state machine (static transfer hooks, zero funcall)
            (nv3d-surf-reset-all)
            (setq *nv3d-test-up-calls* 0 *nv3d-test-dn-calls* 0)
            ;; Clear -> Draw -> Draw on slot 0: 1 upload, 0 readbacks, stays GPU-resident & dirty
            (chk "surf-up-clear" (nv3d-surf-ensure-gpu 0 #x40000000 4096 16 16 64 #xD5 0 0 0) 1)
            (nv3d-surf-mark-gpu-dirty 0)
            (chk "surf-hit-draw1" (nv3d-surf-ensure-gpu 0 #x40000000 4096 16 16 64 #xD5 0 0 0) 1)
            (nv3d-surf-mark-gpu-dirty 0)
            (chk "surf-hit-draw2" (nv3d-surf-ensure-gpu 0 #x40000000 4096 16 16 64 #xD5 0 0 0) 1)
            (nv3d-surf-mark-gpu-dirty 0)
            (chk "surf-up-cnt1" *nv3d-test-up-calls* 1)
            (chk "surf-dn-cnt0" *nv3d-test-dn-calls* 0)
            (chk "surf-stat-up1" *nv3d-uploads* 1)
            (chk "surf-stat-rb0" *nv3d-readbacks* 0)
            ;; GPU Draw -> Refused Draw -> CPU fallback triggers exactly 1 readback
            (chk "surf-sync-1" (nv3d-surf-sync-cpu 0) 1)
            (chk "surf-dn-cnt1" *nv3d-test-dn-calls* 1)
            (chk "surf-stat-rb1" *nv3d-readbacks* 1)
            ;; Flip / write-back idempotency: second sync triggers 0 readbacks
            (chk "surf-sync-idem" (nv3d-surf-sync-cpu 0) 0)
            (chk "surf-sync-all-idem" (nv3d-surf-sync-all) 0)
            (chk "surf-dn-still1" *nv3d-test-dn-calls* 1)
            ;; forget-slot on dirty GPU-resident slot 1 triggers 0 readbacks
            (chk "surf-up-slot1" (nv3d-surf-ensure-gpu 1 #x40010000 4096 16 16 64 #xD5 0 0 0) 1)
            (nv3d-surf-mark-gpu-dirty 1)
            (nv3d-surf-forget 1)
            (chk "surf-forget-valid0" (nv3dsf-valid (aref *nv3d-surfs* 1)) 0)
            (chk "surf-forget-rb0" (nv3d-surf-sync-all) 0)
            (chk "surf-dn-final1" *nv3d-test-dn-calls* 1)
            ;; VA aliasing: Slot 0 dirty at #x40020000 -> Slot 1 claims same VA -> Slot 0 synced (readback) & forgotten first
            (chk "surf-alias-s0-up" (nv3d-surf-ensure-gpu 0 #x40020000 4096 16 16 64 #xD5 0 0 0) 1)
            (nv3d-surf-mark-gpu-dirty 0)
            (chk "surf-alias-s1-up" (nv3d-surf-ensure-gpu 1 #x40020000 4096 16 16 64 #xD5 0 0 0) 1)
            (chk "surf-alias-s0-evict" (nv3dsf-valid (aref *nv3d-surfs* 0)) 0)
            (chk "surf-alias-s1-valid" (nv3dsf-valid (aref *nv3d-surfs* 1)) 1)
            (chk "surf-alias-dn2" *nv3d-test-dn-calls* 2)
            (chk "surf-alias-rb2" *nv3d-readbacks* 2)
            ;; Self-slot dirty metadata mismatch: Slot 1 dirty at 16x16 -> re-ensured as 32x32 triggers readback before re-upload
            (nv3d-surf-mark-gpu-dirty 1)
            (chk "surf-self-up" (nv3d-surf-ensure-gpu 1 #x40020000 16384 32 32 128 #xD5 0 0 0) 1)
            (chk "surf-self-dn3" *nv3d-test-dn-calls* 3)
            (chk "surf-self-rb3" *nv3d-readbacks* 3)
            ;; Staging-range eviction: Slot 1 dirty at [#x40020000, #x40024000) -> evict-range [#x40022000, #x40028000) syncs & forgets Slot 1
            (nv3d-surf-mark-gpu-dirty 1)
            (chk "surf-evict-rng" (nv3d-surf-evict-range #x40022000 #x6000 0) 1)
            (chk "surf-evict-v0" (nv3dsf-valid (aref *nv3d-surfs* 1)) 0)
            (chk "surf-evict-dn4" *nv3d-test-dn-calls* 4)
            (chk "surf-evict-rb4" *nv3d-readbacks* 4)
            ;; MRT 2-RT + depth slot residency: non-overlapping VAs stay resident together, sync-all reads back all 3
            (chk "surf-mrt-rt0" (nv3d-surf-ensure-gpu 2 #x40030000 1024 16 16 64 #xD5 1 0 0) 1)
            (chk "surf-mrt-rt1" (nv3d-surf-ensure-gpu 3 #x40031000 1024 16 16 64 #xD5 1 0 0) 1)
            (chk "surf-mrt-zt"  (nv3d-surf-ensure-gpu 4 #x40032000 1024 16 16 64 #x0A 1 0 1) 1)
            (nv3d-surf-mark-gpu-dirty 2) (nv3d-surf-mark-gpu-dirty 3) (nv3d-surf-mark-gpu-dirty 4)
            (chk "surf-mrt-sync3" (nv3d-surf-sync-all) 3)
            (nv3d-surf-reset-all)

            ;; (i) #xC797/#xC997 (Turing/Ampere/Ada) refusal & pushbuffer emission tests
            (chk "sm-c797-89" (nv3d-c797-sm-p 89) 1)
            (chk "sm-c797-61" (nv3d-c797-sm-p 61) 0)
            (chk "sm-3d-89"   (nv3d-3d-sm-p 89) 1)
            (chk "sm-3d-100"  (nv3d-3d-sm-p 100) 0)
            ;; Raw Switch SM53 shader refused on SM89 when native-prog-p = 0, accepted when native-prog-p = 1
            (chk "refuse-sm53-on-89" (nv3d-draw-refusal g 89 1 #x8000 #x10000000 0 0) +nv3d-r-host+)
            (chk "accept-native-on-89" (nv3d-draw-refusal g 89 1 #x8000 #x10000000 0 1) +nv3d-r-ok+)
            ;; native-prog-p = 1 still enforces non-program dry-run checks (missing VS identity + scratch OOB)
            (setf (gfx-ref g program (gfx-code shade-stage vertex) identity) 0)
            (chk "refuse-native-novs" (nv3d-draw-refusal g 89 1 #x8000 #x10000000 0 1) +nv3d-r-prog+)
            (setf (gfx-ref g program (gfx-code shade-stage vertex) identity) #x10000)
            (chk "refuse-native-space" (nv3d-draw-refusal g 89 1 16 #x10000000 0 1) +nv3d-r-space+)
            ;; #xC797 9-bit register count encoding (>= 256)
            (chk "c797-reg-9bit" (hostisa.nvrm:nvrm-3d-c797-word set-pipeline-register-count (v 300)) 300)
            ;; Emit #xC797 pushbuffer (c797-p = 1) staged at > 4 GiB VA (#x1200010000): non-zero upper 32 bits (#x12)
            ;; for both VS and FS SET_PIPELINE_PROGRAM_ADDRESS_A/B, SET_VERTEX_STREAM_SIZE_B, SET_INDEX_BUFFER_SIZE_B,
            ;; and NO Pascal SET_PROGRAM_REGION_A/B
            (setf (gfx-ref g draw kind) (gfx-code draw-kind indexed)
                  (gfx-ref g draw first) 0 (gfx-ref g draw count) 3
                  (gfx-ref g index address) #x13000 (gfx-ref g index size) 12 (gfx-ref g index type) (gfx-code index-type uint32))
            (chk "c797-stage-ok" (nv3d-stage-draw g st stg-map #x1200010000 0 #x8000) +nv3d-r-ok+)
            (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200010000 128 0 0 0 0 1)))
              (chk "c797-pb-nz" (> pb-len 0) t)
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-program-region-a))
                (declare (ignore w))
                (chk "c797-no-pregion" f 0))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-c797-method set-pipeline-program-address-a 1))
                (chk "c797-vs-a-f" f 1) (chk "c797-vs-a" w #x12) (chk "c797-vs-a-eq" w (wrap 32 (ash (nv3ds-vs-va st) -32))))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-c797-method set-pipeline-program-address-b 1))
                (chk "c797-vs-b-f" f 1) (chk "c797-vs-b" w (wrap 32 (nv3ds-vs-va st))))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-c797-method set-pipeline-program-address-a 5))
                (chk "c797-fs-a-f" f 1) (chk "c797-fs-a" w #x12) (chk "c797-fs-a-eq" w (wrap 32 (ash (nv3ds-fs-va st) -32))))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-c797-method set-pipeline-program-address-b 5))
                (chk "c797-fs-b-f" f 1) (chk "c797-fs-b" w (wrap 32 (nv3ds-fs-va st))))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-c797-method set-vertex-stream-size-b 0))
                (chk "c797-vss-f" f 1) (chk "c797-vss" w 48))
              (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-c797-method set-index-buffer-size-b))
                (chk "c797-ibs-f" f 1) (chk "c797-ibs" w 12)))
            (setf (gfx-ref g draw kind) (gfx-code draw-kind direct))

            ;; (j) Masked 3D clear (mask4 = #b0101), instanced draws (instances=3, first-instance=2, vertex-offset=4 on #xB197 & #xC797),
            ;;     sRGB8 <-> linear exact round-trip, and blocklinear GOB offset sanity
            (let* ((m4 #b0101)
                   (cl-len (macrolet ((put32 (o v) `(nv3d-mem-write32 pb-map (wrap 64 ,o) ,v)))
                             (hostisa.nvrm:nvrm-3d-emit-clear-body put32 0 #x200010000 64 16 16 #xD5 0 0 16 16 0 0 0 0 m4))))
              (declare (type u32 m4 cl-len))
              (chk "mclear-len-nz" (> cl-len 0) t)
              (multiple-value-bind (f w) (pb-find-method pb-map cl-len (hostisa.nvrm:nvrm-3d-b197-method clear-surface))
                (chk "mclear-cs-f" f 1) (chk "mclear-cs-w" w #x14))
              (multiple-value-bind (f w) (pb-find-method pb-map cl-len (hostisa.nvrm:nvrm-3d-b197-method set-srgb-write))
                (chk "mclear-srgb-f" f 1) (chk "mclear-srgb-w" w 0)))
            ;; Instanced draws: refuse 0 and 65, accept 3 + first-instance=2 + vertex-offset=4 on both #xB197 and #xC797
            (setf (gfx-ref g draw instances) 0)
            (chk "inst-refuse-0" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-draw+)
            (setf (gfx-ref g draw instances) 65)
            (chk "inst-refuse-65" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-draw+)
            (setf (gfx-ref g draw instances) 3 (gfx-ref g draw first-instance) 2 (gfx-ref g draw vertex-offset) 4)
            (chk "inst-accept-3" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x8000 #x10000000 0) +nv3d-r-ok+)
            (dolist (c797 '(0 1))
              (let ((pb-len (nv3d-emit-draw g st pb-map 0 #x4000 #x200010000 128 0 0 0 0 c797)))
                (chk "inst-pb-nz" (> pb-len 0) t)
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-global-base-vertex-index))
                  (chk "inst-bv-f" f 1) (chk "inst-bv-w" w 4))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-global-base-instance-index))
                  (chk "inst-bi-f" f 1) (chk "inst-bi-w" w 2))
                (chk "inst-begin-3" (pb-count-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method begin)) 3)))
            (setf (gfx-ref g draw instances) 1 (gfx-ref g draw first-instance) 0 (gfx-ref g draw vertex-offset) 0)
            ;; sRGB8 <-> linear exact round-trip (0.0 -> 0, 0.21586 -> 128, 1.0 -> 255, and all 0..255)
            (chk "srgb-0" (nv3d-linear-to-srgb8 0.0) 0)
            (chk "srgb-128" (nv3d-linear-to-srgb8 0.21586) 128)
            (chk "srgb-255" (nv3d-linear-to-srgb8 1.0) 255)
            (let ((rt-ok 1))
              (dotimes (b 256)
                (when (/= (nv3d-linear-to-srgb8 (nv3d-srgb8-to-linear b)) b) (setq rt-ok 0)))
              (chk "srgb-rt-256" rt-ok 1))
            ;; Blocklinear GOB size & offset sanity (16x16 RGBA8 bh=0 -> 1024B = 2 GOBs)
            (chk "bl-size-16x16" (hostisa.nvrm:nvrm-3d-bl-size 64 16 0) 1024)
            (chk "bl-off-0-0" (hostisa.nvrm:nvrm-3d-bl-offset 0 0 64 0) 0)
            (chk "bl-off-0-8" (hostisa.nvrm:nvrm-3d-bl-offset 0 8 64 0) 512)
            ;; Sub-rect blocklinear layout: surface dims (rt-w/h, z-w/h) in CT/ZT registers, pass rect in SURFACE_CLIP
            (let ((sub-tgts (make-nv3d-targets)))
              (setf (gfx-ref g pass x) 2 (gfx-ref g pass y) 4 (gfx-ref g pass width) 8 (gfx-ref g pass height) 6
                    (gfx-ref g depth-target format) zf32-code
                    (nv3dt-nrt sub-tgts) 1
                    (aref (nv3dt-rt-va sub-tgts) 0) #x200010000
                    (aref (nv3dt-rt-pitch sub-tgts) 0) 128
                    (aref (nv3dt-rt-tiled sub-tgts) 0) 1
                    (aref (nv3dt-rt-bh sub-tgts) 0) 0
                    (aref (nv3dt-rt-w sub-tgts) 0) 32
                    (aref (nv3dt-rt-h sub-tgts) 0) 24
                    (nv3dt-z-va sub-tgts) #x300040000
                    (nv3dt-z-bh sub-tgts) 0
                    (nv3dt-z-w sub-tgts) 64
                    (nv3dt-z-h sub-tgts) 48)
              (let ((pb-len (nv3d-emit-draw-mrt g st sub-tgts pb-map 0 #x4000 0)))
                (chk "subrect-pb-nz" (> pb-len 0) t)
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-surface-clip-horizontal))
                  (chk "subrect-cliph-f" f 1) (chk "subrect-cliph-w" w (logior 2 (ash 8 16))))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-surface-clip-vertical))
                  (chk "subrect-clipv-f" f 1) (chk "subrect-clipv-w" w (logior 4 (ash 6 16))))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-color-target-width 0))
                  (chk "subrect-ctw-f" f 1) (chk "subrect-ctw-w" w 32))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-color-target-height 0))
                  (chk "subrect-cth-f" f 1) (chk "subrect-cth-w" w 24))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-size-a))
                  (chk "subrect-ztw-f" f 1) (chk "subrect-ztw-w" w 64))
                (multiple-value-bind (f w) (pb-find-method pb-map pb-len (hostisa.nvrm:nvrm-3d-b197-method set-zt-size-b))
                  (chk "subrect-zth-f" f 1) (chk "subrect-zth-w" w 48)))
              (setf (gfx-ref g pass x) 0 (gfx-ref g pass y) 0 (gfx-ref g pass width) 16 (gfx-ref g pass height) 16
                    (gfx-ref g depth-target format) 0))

            ;; (l) 2-slot ping-pong batching & async fence retirement (PR 8)
            (nv3d-batch-reset)
            (chk "b-idle0" (nv3d-batch-pending-p) 0)
            (chk "b-pb-off0" (nv3d-batch-slot-pb-off #x1000 #x4000 0) #x1000)
            (chk "b-pb-off1" (nv3d-batch-slot-pb-off #x1000 #x4000 1) #x3000)
            (chk "b-pb-cap"  (nv3d-batch-slot-pb-cap #x4000) (- #x2000 20))
            (chk "b-stg-off0" (nv3d-batch-slot-stg-off #x5000 #x8000 0) #x5000)
            (chk "b-stg-off1" (nv3d-batch-slot-stg-off #x5000 #x8000 1) #x9000)
            (chk "b-stg-cap"  (nv3d-batch-slot-stg-cap #x8000) #x4000)
            ;; Multi-op single-batch: Clear+Draw+Draw on resident slot 0 -> count=3, submits=0, waits=0, monotonic stg-cur
            (setf (aref *nv3d-b-pb-pos* 0) 164 (aref *nv3d-b-count* 0) 1 (aref *nv3d-b-bound* 0) 1)
            (setf (aref *nv3d-b-pb-pos* 0) 500 (aref *nv3d-b-count* 0) 2 (aref *nv3d-b-stg-cur* 0) 512)
            (setf (aref *nv3d-b-pb-pos* 0) 836 (aref *nv3d-b-count* 0) 3 (aref *nv3d-b-stg-cur* 0) 1024)
            (chk "b-multi-cnt" (aref *nv3d-b-count* 0) 3)
            (chk "b-multi-sub0" *nv3d-b-submits* 0)
            (chk "b-multi-wt0" *nv3d-b-waits* 0)
            (chk "b-multi-stg" (aref *nv3d-b-stg-cur* 0) 1024)
            (chk "b-pend1" (nv3d-batch-pending-p) 1)
            ;; Sync/Flip flush: submits=1, waits=1, flushes=1, count=0, fence=0; second flush is a no-op
            (chk "b-flush1" (nv3d-batch-flush-all 0 #x4000) 1)
            (chk "b-fl-sub1" *nv3d-b-submits* 1)
            (chk "b-fl-wt1" *nv3d-b-waits* 1)
            (chk "b-fl-cnt0" (aref *nv3d-b-count* 0) 0)
            (chk "b-fl-f0" (aref *nv3d-b-fence* 0) 0)
            (chk "b-fl-idle" (nv3d-batch-pending-p) 0)
            (chk "b-flush-noop" (nv3d-batch-flush-all 0 #x4000) 1)
            (chk "b-fl-still1" *nv3d-b-flushes* 1)
            ;; Headroom ping-pong async: advance slot 0 -> submits=2, waits STILL 1 (async!), slot flips to 1
            (setf (aref *nv3d-b-pb-pos* 0) 400 (aref *nv3d-b-count* 0) 2 (aref *nv3d-b-stg-cur* 0) 2048)
            (chk "b-adv0" (nv3d-batch-advance 0 #x4000) 1)
            (chk "b-adv0-slot" *nv3d-b-slot* 1)
            (chk "b-adv0-sub2" *nv3d-b-submits* 2)
            (chk "b-adv0-wt1" *nv3d-b-waits* 1)
            (chk "b-adv0-f0nz" (/= (aref *nv3d-b-fence* 0) 0) t)
            ;; Wrap-around advance from slot 1 back to slot 0 -> submits=3, waits=2 (retires slot 0's prior fence!)
            (setf (aref *nv3d-b-pb-pos* 1) 400 (aref *nv3d-b-count* 1) 1 (aref *nv3d-b-stg-cur* 1) 1024)
            (chk "b-adv1" (nv3d-batch-advance 0 #x4000) 1)
            (chk "b-adv1-slot" *nv3d-b-slot* 0)
            (chk "b-adv1-sub3" *nv3d-b-submits* 3)
            (chk "b-adv1-wt2" *nv3d-b-waits* 2)
            (chk "b-adv1-f0z" (aref *nv3d-b-fence* 0) 0)
            (chk "b-adv1-f1nz" (/= (aref *nv3d-b-fence* 1) 0) t)
            ;; Explicit flush retires slot 1 -> waits=3, both fences 0; reset zeroes everything
            (chk "b-flush2" (nv3d-batch-flush-all 0 #x4000) 1)
            (chk "b-fl2-wt3" *nv3d-b-waits* 3)
            (chk "b-fl2-f1z" (aref *nv3d-b-fence* 1) 0)
            (nv3d-batch-reset)
            (chk "b-rst-sub0" *nv3d-b-submits* 0)
            (chk "b-rst-wt0" *nv3d-b-waits* 0)
            (chk "b-rst-fl0" *nv3d-b-flushes* 0)

            ;; (k) present-sw-gpu-draw live sync-back guard (textured/dup-slot refused, sRGB accepted) & hook refusal recording
            (let ((saved-ncolor *sw-ncolor*)
                  (saved-c0 (aref *sw-cslot* 0))
                  (saved-c1 (aref *sw-cslot* 1))
                  (saved-dslot *sw-dslot*)
                  (srgb-code (dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d set-color-target-format v a8bl8gl8rl8)))
                  (rgba-code (dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d set-color-target-format v a8b8g8r8))))
              (setq *sw-ncolor* 1 *sw-dslot* 5)
              (setf (aref *sw-cslot* 0) 3 (aref *sw-cslot* 1) 4)
              (chk "sync-ok-notex" (nv3d-sw-sync-refusal g) +nv3d-r-ok+)
              (setf (gfx-ref g texture 0 enable) 1)
              (chk "sync-refuse-tex" (nv3d-sw-sync-refusal g) +nv3d-r-tex+)
              (setf (gfx-ref g texture 0 enable) 0)
              (setf (gfx-ref g color-target 0 format) srgb-code)
              (chk "sync-ok-srgb" (nv3d-sw-sync-refusal g) +nv3d-r-ok+)
              (setf (gfx-ref g color-target 0 format) rgba-code)
              ;; Duplicate MRT colour slot guard & colour-vs-depth slot collision guard
              (setq *sw-ncolor* 2)
              (setf (gfx-ref g color-target count) 2 (gfx-ref g color-target 1 format) rgba-code)
              (chk "sync-ok-mrt2" (nv3d-sw-sync-refusal g) +nv3d-r-ok+)
              (setf (aref *sw-cslot* 1) 3)
              (chk "sync-refuse-dupc" (nv3d-sw-sync-refusal g) +nv3d-r-target+)
              (setq *sw-ncolor* 1 *sw-dslot* 3)
              (setf (gfx-ref g color-target count) 1 (gfx-ref g depth-target format) zf32-code)
              (chk "sync-refuse-czdup" (nv3d-sw-sync-refusal g) +nv3d-r-depth+)
              (setf (gfx-ref g depth-target format) 0
                    (aref *sw-cslot* 0) saved-c0 (aref *sw-cslot* 1) saved-c1)
              (setq *sw-ncolor* saved-ncolor *sw-dslot* saved-dslot))

            ;; (m) PR 9: Hardware conditional rendering, indirect draws, blocklinear ZT/sRGB clears & dynamic GOB bh
            ;; m.1: nv3d-pick-gob-bh boundaries
            (chk "bh-1"    (nv3d-pick-gob-bh 1) 0)
            (chk "bh-8"    (nv3d-pick-gob-bh 8) 0)
            (chk "bh-9"    (nv3d-pick-gob-bh 9) 1)
            (chk "bh-16"   (nv3d-pick-gob-bh 16) 1)
            (chk "bh-17"   (nv3d-pick-gob-bh 17) 2)
            (chk "bh-32"   (nv3d-pick-gob-bh 32) 2)
            (chk "bh-33"   (nv3d-pick-gob-bh 33) 3)
            (chk "bh-64"   (nv3d-pick-gob-bh 64) 3)
            (chk "bh-65"   (nv3d-pick-gob-bh 65) 4)
            (chk "bh-128"  (nv3d-pick-gob-bh 128) 4)
            (chk "bh-129"  (nv3d-pick-gob-bh 129) 5)
            (chk "bh-1080" (nv3d-pick-gob-bh 1080) 5)

            ;; m.2: Conditional rendering (always, never, non-zero, equal, not-equal, invert, refusals, guard)
            (let ((cond-guest #x1A000)
                  (m-ren-a (hostisa.nvrm:nvrm-3d-b197-method set-render-enable-a))
                  (m-ren-b (hostisa.nvrm:nvrm-3d-b197-method set-render-enable-b))
                  (m-ren-c (hostisa.nvrm:nvrm-3d-b197-method set-render-enable-c)))
              (mem-write 32 cond-guest 1)
              (mem-write 32 (+ cond-guest 4) 0)
              (mem-write 32 (+ cond-guest 8) 1)
              (mem-write 32 (+ cond-guest 12) 0)
              ;; Restore clean direct draw on g
              (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                    (gfx-ref g draw count) 3 (gfx-ref g draw instances) 1
                    (gfx-ref g draw first) 0 (gfx-ref g draw vertex-offset) 0 (gfx-ref g draw first-instance) 0
                    (gfx-ref g color-target count) 1
                    (gfx-ref g color-target 0 format) rgba-code
                    (gfx-ref g depth-target format) 0 (gfx-ref g depth-target stencil-format) 0
                    (gfx-ref g depth test) 0 (gfx-ref g depth write) 0 (gfx-ref g depth bounds-test) 0
                    (gfx-ref g stencil test) 0
                    (gfx-ref g texture 0 enable) 0)
              ;; Refusal: non-zero + invert=1 -> +nv3d-r-state+
              (setf (gfx-ref g condition mode) (gfx-code condition-mode non-zero)
                    (gfx-ref g condition invert) 1
                    (gfx-ref g condition address) cond-guest)
              (chk "cond-nz-inv-refuse" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              ;; Refusal: equal + null address -> +nv3d-r-state+
              (setf (gfx-ref g condition mode) (gfx-code condition-mode equal)
                    (gfx-ref g condition invert) 0
                    (gfx-ref g condition address) 0
                    (gfx-ref g condition buffer) 0)
              (chk "cond-null-refuse" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              ;; Accept: never -> SET_RENDER_ENABLE_C = :false
              (setf (gfx-ref g condition mode) (gfx-code condition-mode never) (gfx-ref g condition invert) 0)
              (chk "cond-never-ok" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
              (chk "cond-never-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (let ((len (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256)))
                (chk "cond-never-emit" (> len 0) t)
                (multiple-value-bind (f v) (pb-find-method pb-map len m-ren-c)
                  (chk "cond-never-c-f" f 1)
                  (chk "cond-never-c-v" v (hostisa.nvrm:nvrm-3d-b197-word set-render-enable-c (mode :false)))))
              ;; Accept: non-zero (invert=0) with cond-guest -> dry-run == real used, SET_RENDER_ENABLE_A/B/C emitted
              (setf (gfx-ref g condition mode) (gfx-code condition-mode non-zero)
                    (gfx-ref g condition invert) 0
                    (gfx-ref g condition address) cond-guest)
              (chk "cond-nz-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
              (let ((dry-used (nv3ds-used *nv3d-dry*)))
                (chk "cond-nz-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
                (chk "cond-nz-dry-eq" (nv3ds-used st) dry-used)
                (chk "cond-nz-va" (/= (nv3ds-cond-va st) 0) t)
                (let ((len (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256)))
                  (chk "cond-nz-emit" (> len 0) t)
                  (multiple-value-bind (fa va) (pb-find-method pb-map len m-ren-a)
                    (multiple-value-bind (fb vb) (pb-find-method pb-map len m-ren-b)
                      (multiple-value-bind (fc vc) (pb-find-method pb-map len m-ren-c)
                        (chk "cond-nz-a" (and (= fa 1) (= va (wrap 32 (ash (nv3ds-cond-va st) -32)))) t)
                        (chk "cond-nz-b" (and (= fb 1) (= vb (wrap 32 (nv3ds-cond-va st)))) t)
                        (chk "cond-nz-c" (and (= fc 1) (= vc (hostisa.nvrm:nvrm-3d-b197-word set-render-enable-c (mode :conditional)))) t))))))
              ;; Equal + invert=1 -> :render-if-not-equal; not-equal + invert=1 -> :render-if-equal
              (setf (gfx-ref g condition mode) (gfx-code condition-mode equal) (gfx-ref g condition invert) 1)
              (let ((len (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256)))
                (multiple-value-bind (fc vc) (pb-find-method pb-map len m-ren-c)
                  (chk "cond-eq-inv" (and (= fc 1) (= vc (hostisa.nvrm:nvrm-3d-b197-word set-render-enable-c (mode :render-if-not-equal)))) t)))
              (setf (gfx-ref g condition mode) (gfx-code condition-mode not-equal) (gfx-ref g condition invert) 1)
              (let ((len (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256)))
                (multiple-value-bind (fc vc) (pb-find-method pb-map len m-ren-c)
                  (chk "cond-ne-inv" (and (= fc 1) (= vc (hostisa.nvrm:nvrm-3d-b197-word set-render-enable-c (mode :render-if-equal)))) t)))
              ;; Guard: cond-va == 0 when mode needs mem -> emit returns 0
              (setf (nv3ds-cond-va st) 0)
              (chk "cond-zero-va-guard" (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256) 0)
              ;; Restore condition always
              (setf (gfx-ref g condition mode) (gfx-code condition-mode always)
                    (gfx-ref g condition invert) 0 (gfx-ref g condition address) 0))

            ;; m.3: Indirect draws (indirect, indexed-indirect, indirect-count, refusals, #xB197 & #xC797)
            (let ((ind-buf #x1B000)
                  (ind-cnt-buf #x1B400)
                  (m-dva (hostisa.nvrm:nvrm-3d-b197-method draw-vertex-array))
                  (m-dib (hostisa.nvrm:nvrm-3d-b197-method draw-index-buffer))
                  (m-gbv (hostisa.nvrm:nvrm-3d-b197-method set-global-base-vertex-index))
                  (m-gbi (hostisa.nvrm:nvrm-3d-b197-method set-global-base-instance-index)))
              ;; 2-draw indirect: draw0 = (count=3, inst=2, first=0, finst=5), draw1 = (count=0, inst=1, first=0, finst=0) skipped!
              (mem-write 32 ind-buf 3) (mem-write 32 (+ ind-buf 4) 2)
              (mem-write 32 (+ ind-buf 8) 0) (mem-write 32 (+ ind-buf 12) 5)
              (mem-write 32 (+ ind-buf 16) 0) (mem-write 32 (+ ind-buf 20) 1)
              (mem-write 32 (+ ind-buf 24) 0) (mem-write 32 (+ ind-buf 28) 0)
              (setf (gfx-ref g draw kind) (gfx-code draw-kind indirect)
                    (gfx-ref g draw buffer) ind-buf (gfx-ref g draw offset) 0
                    (gfx-ref g draw draw-count) 2 (gfx-ref g draw stride) 16
                    (gfx-ref g draw count-buffer) 0 (gfx-ref g draw count-offset) 0)
              (chk "ind-2-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
              (chk "ind-2-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (chk "ind-2-n" (nv3ds-ind-n st) 2)
              (let ((len-b (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 0))
                    (len-c (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 1)))
                (chk "ind-2-b197" (> len-b 0) t)
                (chk "ind-2-c797" (> len-c 0) t)
                ;; draw0 has 2 instances, draw1 has count=0 (skipped) => exactly 2 DRAW_VERTEX_ARRAY calls
                (chk "ind-2-dva-cnt" (pb-count-method pb-map len-c m-dva) 2)
                (multiple-value-bind (f v) (pb-find-method pb-map len-c m-gbi)
                  (chk "ind-2-finst" (and (= f 1) (= v 5)) t)))
              ;; Refusals: bad stride (< 16), draw-count = 0, draw-count > 16
              (setf (gfx-ref g draw stride) 12)
              (chk "ind-stride-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-draw+)
              (setf (gfx-ref g draw stride) 16 (gfx-ref g draw draw-count) 0)
              (chk "ind-cnt0-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-draw+)
              (setf (gfx-ref g draw draw-count) 17)
              (chk "ind-cnt17-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-draw+)
              ;; indirect-count: count-buffer holds 1, draw-count holds 4 -> clamped to 1
              (mem-write 32 ind-cnt-buf 1)
              (setf (gfx-ref g draw draw-count) 4
                    (gfx-ref g draw count-buffer) ind-cnt-buf (gfx-ref g draw count-offset) 0)
              (chk "ind-cnt-ok" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
              (chk "ind-cnt-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (chk "ind-cnt-clamped" (nv3ds-ind-n st) 1)
              ;; 2-draw indexed-indirect (20B stride): draw0=(3,1,0,voff=7,finst=2), draw1=(6,1,3,voff=11,finst=4)
              (mem-write 32 ind-buf 3) (mem-write 32 (+ ind-buf 4) 1) (mem-write 32 (+ ind-buf 8) 0)
              (mem-write 32 (+ ind-buf 12) 7) (mem-write 32 (+ ind-buf 16) 2)
              (mem-write 32 (+ ind-buf 20) 6) (mem-write 32 (+ ind-buf 24) 1) (mem-write 32 (+ ind-buf 28) 3)
              (mem-write 32 (+ ind-buf 32) 11) (mem-write 32 (+ ind-buf 36) 4)
              (setf (gfx-ref g draw kind) (gfx-code draw-kind indexed-indirect)
                    (gfx-ref g draw draw-count) 2 (gfx-ref g draw stride) 20
                    (gfx-ref g draw count-buffer) 0
                    (gfx-ref g index address) #x13000 (gfx-ref g index size) 24
                    (gfx-ref g index type) (gfx-code index-type uint16))
              (chk "idx-ind-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
              (chk "idx-ind-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (let ((len (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256)))
                (chk "idx-ind-emit" (> len 0) t)
                (chk "idx-ind-dib-cnt" (pb-count-method pb-map len m-dib) 2)
                (multiple-value-bind (f v) (pb-find-method pb-map len m-gbv)
                  (chk "idx-ind-voff" (and (= f 1) (= v 11)) t)))
              ;; Restore direct draw
              (setf (gfx-ref g draw kind) (gfx-code draw-kind direct)
                    (gfx-ref g draw count) 3 (gfx-ref g draw instances) 1))

            ;; m.4: Blocklinear ZT clear + sRGB & blocklinear colour clear words
            (let* ((zva #x40000000) (cva #x41000000)
                   (zfmt-hw (hostisa.nvrm:nvrm-3d-b197-word set-zt-format (v :s8z24)))
                   (cfmt-hw (hostisa.nvrm:nvrm-3d-b197-word set-color-target-format (v :a8b8g8r8)))
                   (zlen (macrolet ((put32 (o v) `(nv3d-mem-write32 pb-map (wrap 64 ,o) ,v)))
                           (hostisa.nvrm:nvrm-3d-emit-zt-clear-body put32 0 zva 64 64 zfmt-hw 3 0 0 64 64 #x3F800000 #x5A 1 1 #xFF))))
              (chk "zt-clr-len" (> zlen 0) t)
              (multiple-value-bind (f v) (pb-find-method pb-map zlen (hostisa.nvrm:nvrm-3d-b197-method set-zt-block-size))
                (chk "zt-clr-bh3" (and (= f 1) (= v (hostisa.nvrm:nvrm-3d-b197-word set-zt-block-size (width :one-gob) (height 3) (depth :one-gob)))) t))
              (multiple-value-bind (f v) (pb-find-method pb-map zlen (hostisa.nvrm:nvrm-3d-b197-method set-stencil-clear-value))
                (chk "zt-clr-sval" (and (= f 1) (= v #x5A)) t))
              (multiple-value-bind (f v) (pb-find-method pb-map zlen (hostisa.nvrm:nvrm-3d-b197-method clear-surface))
                (chk "zt-clr-surf" (and (= f 1) (= v (hostisa.nvrm:nvrm-3d-b197-word clear-surface (z-enable 1) (stencil-enable 1) (mrt-select 0) (rt-array-index 0)))) t))
              ;; sRGB + blocklinear colour clear (bh=3)
              (let ((clen (macrolet ((put32 (o v) `(nv3d-mem-write32 pb-map (wrap 64 ,o) ,v)))
                            (hostisa.nvrm:nvrm-3d-emit-clear-body put32 0 cva 256 64 64 cfmt-hw 0 0 64 64 #x3F800000 0 0 #x3F800000 #xF 1 1 3))))
                (chk "srgb-bl-clr-len" (> clen 0) t)
                (multiple-value-bind (f v) (pb-find-method pb-map clen (hostisa.nvrm:nvrm-3d-b197-method set-srgb-write))
                  (chk "srgb-bl-clr-en" (and (= f 1) (= v 1)) t))
                (multiple-value-bind (f v) (pb-find-method pb-map clen (hostisa.nvrm:nvrm-3d-b197-method set-color-target-memory 0))
                  (chk "srgb-bl-clr-mem" (and (= f 1) (= v (hostisa.nvrm:nvrm-3d-b197-word set-color-target-memory
                                                              (block-width :one-gob) (block-height 3) (block-depth :one-gob)
                                                              (layout :blocklinear) (third-dimension-control :third-dimension-defines-array-size)))) t))))

            ;; (n) PR 10: Compute<->3D VRAM Interop, Hardware Geometry Shaders & Stream-Out
            ;; n.1: Compute<->3D VRAM interop & WFI barrier
            (nv3d-surf-reset-all)
            (nv3d-batch-reset)
            (let ((g-surf #x880000) (v-surf #x50000000))
              (chk "iop-ensure" (nv3d-surf-ensure-gpu 0 v-surf 4096 32 32 128 #xD5 0 0 0 g-surf) 1)
              (chk "iop-find" (nv3d-surf-find-guest g-surf) 0)
              (chk "iop-gpu-va" (nv3d-interop-gpu-va g-surf) v-surf)
              ;; Queue a 3D op into slot 0, then call before-compute -> flushes batch & increments counter
              (setf (aref *nv3d-b-count* 0) 1 (aref *nv3d-b-pb-pos* 0) 64)
              (chk "iop-before-comp" (nv3d-interop-before-compute) 1)
              (chk "iop-3d2c" *nv3d-interop-3d-to-comp* 1)
              ;; After-compute marks slot 0 dirty & arms WFI
              (nv3d-interop-after-compute g-surf)
              (chk "iop-dirty" (nv3dsf-dirty (aref *nv3d-surfs* 0)) 1)
              (chk "iop-wfi-arm" *nv3d-need-wfi* 1)
              (chk "iop-c23d" *nv3d-interop-comp-to-3d* 1)
              ;; Next 3D emit emits WAIT_FOR_IDLE (#x44) and clears *nv3d-need-wfi*
              (chk "iop-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (let ((len (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256)))
                (chk "iop-emit" (> len 0) t)
                (chk "iop-wfi-clr" *nv3d-need-wfi* 0)
                (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method wait-for-idle))
                  (chk "iop-wfi-m" (and (= f 1) (= v 0)) t))))
            (nv3d-surf-reset-all)
            (nv3d-batch-reset)

            ;; n.2: Hardware Geometry Shaders (#xB197 & #xC797 + invalid SPH / LDG refusals)
            (let* ((gs-ok #x10800) (gs-bad-sph #x10C00) (gs-ldg #x10E00)
                   (gs-w0 (logior (ash (hostisa.nvrm:nvrm-3d-sph-val :vtg sph-type type-01-vtg) 0)
                                  (ash 3 5)
                                  (ash (hostisa.nvrm:nvrm-3d-sph-val :vtg shader-type geometry) 10)))
                   (vs-w0 (logior (ash (hostisa.nvrm:nvrm-3d-sph-val :vtg sph-type type-01-vtg) 0)
                                  (ash 3 5)
                                  (ash (hostisa.nvrm:nvrm-3d-sph-val :vtg shader-type vertex) 10)))
                   (exit-w64 #xE30000000007000F)
                   (ldg-w64  #xEED0000000070000))
              (put-prog gs-ok gs-w0 exit-w64)
              (put-prog gs-bad-sph vs-w0 exit-w64)
              (put-prog gs-ldg gs-w0 ldg-w64)
              ;; Valid GS
              (setf (gfx-ref g program (gfx-code shade-stage geometry) identity) gs-ok)
              (chk "gs-ref-ok" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
              (let ((dry-u (nv3ds-used *nv3d-dry*)))
                (chk "gs-stg-ok" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
                (chk "gs-dry-eq" (nv3ds-used st) dry-u)
                (chk "gs-has" (nv3ds-has-gs st) 1)
                (chk "gs-va" (/= (nv3ds-gs-va st) 0) t)
                ;; #xB197 emit
                (let ((len-b (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 0)))
                  (chk "gs-b197-len" (> len-b 0) t)
                  (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-shader 4))
                    (chk "gs-b197-en" (and (= f 1) (= (logand v 1) 1)) t))
                  (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-program 4))
                    (chk "gs-b197-off" (and (= f 1) (= v (wrap 32 (- (nv3ds-gs-va st) (nv3ds-region-va st))))) t)))
                ;; #xC797 emit
                (let ((len-c (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 1)))
                  (chk "gs-c797-len" (> len-c 0) t)
                  (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-c797-method set-pipeline-program-address-b 4))
                    (chk "gs-c797-lo" (and (= f 1) (= v (wrap 32 (nv3ds-gs-va st)))) t))))
              ;; Invalid SPH -> +nv3d-r-prog+
              (setf (gfx-ref g program (gfx-code shade-stage geometry) identity) gs-bad-sph)
              (chk "gs-bad-sph" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-prog+)
              ;; LDG in GS -> +nv3d-r-global+
              (setf (gfx-ref g program (gfx-code shade-stage geometry) identity) gs-ldg)
              (chk "gs-ldg-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-global+)
              ;; GS CB texture handle remap tests (FS-only refusal, valid GS hstage=2, combined VS+FS+GS, refusals, dry-run parity)
              (let ((gs-tex #x11000) (gs-texb #x11200)
                    (vs-cb3-idx (+ (* 0 18) 3))
                    (gs-cb3-idx (+ (* 3 18) 3))
                    (fs-cb3-idx (+ (* 4 18) 3))
                    (gs-hi (logior 777 (ash 321 20)))
                    (fs-hi (logior 555 (ash 123 20)))
                    (vs-hi (logior 444 (ash 234 20))))
                (put-prog gs-tex gs-w0 (isa.nvsass:sm53-assemble 'isa.nvsass::texs))
                (put-prog gs-texb gs-w0 #xDE80000000000000)
                (dotimes (i 64)
                  (mem-write 32 (+ #x15000 (* 4 i)) 0)
                  (mem-write 32 (+ #x15400 (* 4 i)) 0)
                  (mem-write 32 (+ #x15800 (* 4 i)) 0))
                (mem-write 32 (+ #x15000 #x24) fs-hi)
                (mem-write 32 (+ #x15400 #x24) gs-hi)
                (mem-write 32 (+ #x15800 #x24) vs-hi)
                (setf (gfx-ref g program (gfx-code shade-stage geometry) identity) gs-tex
                      (gfx-ref g constant-buffer fs-cb3-idx address) #x15000 (gfx-ref g constant-buffer fs-cb3-idx size) #x100
                      (gfx-ref g constant-buffer gs-cb3-idx address) #x15400 (gfx-ref g constant-buffer gs-cb3-idx size) #x100
                      (gfx-ref g constant-buffer vs-cb3-idx address) #x15800 (gfx-ref g constant-buffer vs-cb3-idx size) #x100)
                ;; Configure valid texture unit 0
                (setf (gfx-ref g texture 0 enable) 1 (gfx-ref g texture 0 kind) (gfx-code texture-kind d2)
                      (gfx-ref g texture 0 format) rgba-code (gfx-ref g texture 0 address) #x14000
                      (gfx-ref g texture 0 layout) (gfx-code texture-layout linear)
                      (gfx-ref g texture 0 width) 4 (gfx-ref g texture 0 height) 4 (gfx-ref g texture 0 depth) 1
                      (gfx-ref g texture 0 levels) 1 (gfx-ref g texture 0 layers) 1 (gfx-ref g texture 0 samples) 1
                      (gfx-ref g texture 0 pitch) 32
                      (gfx-ref g texture 0 swizzle-r) (gfx-code component-swizzle r)
                      (gfx-ref g texture 0 swizzle-g) (gfx-code component-swizzle g)
                      (gfx-ref g texture 0 swizzle-b) (gfx-code component-swizzle b)
                      (gfx-ref g texture 0 swizzle-a) (gfx-code component-swizzle a)
                      (gfx-ref g sampler 0 address-u) (gfx-code address-mode clamp-to-edge)
                      (gfx-ref g sampler 0 address-v) (gfx-code address-mode clamp-to-edge)
                      (gfx-ref g sampler 0 min-filter) (gfx-code filter nearest)
                      (gfx-ref g sampler 0 mag-filter) (gfx-code filter nearest)
                      (gfx-ref g sampler 0 mipmap-mode) (gfx-code mipmap-mode none)
                      (gfx-ref g sampler 0 reduction) (gfx-code reduction-mode average))
                ;; FS-only unit (hstage = 1) must still refuse GS TEXS when remap-cb-p = 1
                (sw-tx-handle-reset)
                (setf (aref *sw-tx-hvalid* 0) 1 (aref *sw-tx-hbank* 0) 3 (aref *sw-tx-hstage* 0) 1 (aref *sw-tx-hoff* 0) #x24)
                (chk "gs-tex-fsonly-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0 0 1) +nv3d-r-tex+)
                (chk "gs-tex-fsonly-stg" (nv3d-stage-draw g st 0 #x30000000 0 #x40000 0 1) +nv3d-r-tex+)
                ;; Valid GS unit (hstage = 2) -> accepted, dry-run parity, staged GS CB patched, guest RAM intact
                (setf (aref *sw-tx-hstage* 0) 2)
                (chk "gs-tex-ok-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0 0 1) +nv3d-r-ok+)
                (let ((dry-u (nv3ds-used *nv3d-dry*)))
                  (chk "gs-tex-ok-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0 1) +nv3d-r-ok+)
                  (chk "gs-tex-dry-eq" (nv3ds-used st) dry-u)
                  (chk "gs-tex-bank" (nv3ds-bindless-bank st) 3)
                  (let* ((sidx (+ 54 3))
                         (cb-off (wrap 32 (- (aref (nv3ds-cb-va st) sidx) #x30000000)))
                         (patched (nv3d-mem-read32 stg-map (+ (wrap 64 cb-off) #x24))))
                    (chk "gs-tex-patched" patched (logior 1 (ash 1 20)))
                    (chk "gs-tex-guest" (present-sw-read32 (+ #x15400 #x24)) gs-hi)))
                ;; Refusals: GS CB offset OOB, GS CB unbound, bindless TEX_B in GS
                (setf (aref *sw-tx-hoff* 0) #x100)
                (chk "gs-tex-oob" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0 0 1) +nv3d-r-tex+)
                (setf (aref *sw-tx-hoff* 0) #x24 (gfx-ref g constant-buffer gs-cb3-idx address) 0)
                (chk "gs-tex-unbound" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0 0 1) +nv3d-r-tex+)
                (setf (gfx-ref g constant-buffer gs-cb3-idx address) #x15400
                      (gfx-ref g program (gfx-code shade-stage geometry) identity) gs-texb)
                (chk "gs-tex-bindless" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0 0 1) +nv3d-r-tex+)
                (setf (gfx-ref g program (gfx-code shade-stage geometry) identity) gs-tex)
                ;; Combined VS (unit 2, hstage=0) + FS (unit 0, hstage=1) + GS (unit 1, hstage=2) on same bank 3 & offset #x24
                (dotimes (u 3)
                  (setf (gfx-ref g texture u enable) 1 (gfx-ref g texture u kind) (gfx-code texture-kind d2)
                        (gfx-ref g texture u format) rgba-code (gfx-ref g texture u address) #x14000
                        (gfx-ref g texture u layout) (gfx-code texture-layout linear)
                        (gfx-ref g texture u width) 4 (gfx-ref g texture u height) 4 (gfx-ref g texture u depth) 1
                        (gfx-ref g texture u levels) 1 (gfx-ref g texture u layers) 1 (gfx-ref g texture u samples) 1
                        (gfx-ref g texture u pitch) 32
                        (gfx-ref g texture u swizzle-r) (gfx-code component-swizzle r)
                        (gfx-ref g texture u swizzle-g) (gfx-code component-swizzle g)
                        (gfx-ref g texture u swizzle-b) (gfx-code component-swizzle b)
                        (gfx-ref g texture u swizzle-a) (gfx-code component-swizzle a)
                        (gfx-ref g sampler u address-u) (gfx-code address-mode clamp-to-edge)
                        (gfx-ref g sampler u address-v) (gfx-code address-mode clamp-to-edge)
                        (gfx-ref g sampler u min-filter) (gfx-code filter nearest)
                        (gfx-ref g sampler u mag-filter) (gfx-code filter nearest)
                        (gfx-ref g sampler u mipmap-mode) (gfx-code mipmap-mode none)
                        (gfx-ref g sampler u reduction) (gfx-code reduction-mode average)))
                (setf (aref *sw-tx-hvalid* 0) 1 (aref *sw-tx-hbank* 0) 3 (aref *sw-tx-hstage* 0) 1 (aref *sw-tx-hoff* 0) #x24
                      (aref *sw-tx-hvalid* 1) 1 (aref *sw-tx-hbank* 1) 3 (aref *sw-tx-hstage* 1) 2 (aref *sw-tx-hoff* 1) #x24
                      (aref *sw-tx-hvalid* 2) 1 (aref *sw-tx-hbank* 2) 3 (aref *sw-tx-hstage* 2) 0 (aref *sw-tx-hoff* 2) #x24)
                ;; Bank mismatch between FS and GS -> refused
                (setf (aref *sw-tx-hbank* 1) 2)
                (chk "gs-tex-bank-diff" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0 0 1) +nv3d-r-tex+)
                (setf (aref *sw-tx-hbank* 1) 3)
                ;; All 3 stages valid on bank 3 -> patched into VS (gi=0), GS (gi=1), FS (gi=2)
                (chk "gs-tex-3stg-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0 0 1) +nv3d-r-ok+)
                (let ((dry-u (nv3ds-used *nv3d-dry*)))
                  (chk "gs-tex-3stg-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0 1) +nv3d-r-ok+)
                  (chk "gs-tex-3stg-dry" (nv3ds-used st) dry-u)
                  (let* ((vs-off (wrap 32 (- (aref (nv3ds-cb-va st) (+ 0 3)) #x30000000)))
                         (gs-off (wrap 32 (- (aref (nv3ds-cb-va st) (+ 54 3)) #x30000000)))
                         (fs-off (wrap 32 (- (aref (nv3ds-cb-va st) (+ 72 3)) #x30000000))))
                    (chk "gs-tex-3stg-fs" (nv3d-mem-read32 stg-map (+ (wrap 64 fs-off) #x24)) (logior 1 (ash 1 20)))
                    (chk "gs-tex-3stg-gs" (nv3d-mem-read32 stg-map (+ (wrap 64 gs-off) #x24)) (logior 2 (ash 2 20)))
                    (chk "gs-tex-3stg-vs" (nv3d-mem-read32 stg-map (+ (wrap 64 vs-off) #x24)) (logior 3 (ash 3 20)))))
                ;; Clean up texture units and CBs
                (sw-tx-handle-reset)
                (dotimes (u 3) (setf (gfx-ref g texture u enable) 0))
                (setf (gfx-ref g constant-buffer fs-cb3-idx address) 0 (gfx-ref g constant-buffer fs-cb3-idx size) 0
                      (gfx-ref g constant-buffer gs-cb3-idx address) 0 (gfx-ref g constant-buffer gs-cb3-idx size) 0
                      (gfx-ref g constant-buffer vs-cb3-idx address) 0 (gfx-ref g constant-buffer vs-cb3-idx size) 0))
              (setf (gfx-ref g program (gfx-code shade-stage geometry) identity) 0))

            ;; n.3: Hardware Stream-Out (1-buffer & 2-buffer emit across #xB197 & #xC797 + refusals)
            (let ((so0 #x1C000) (so1 #x1C400))
              (dotimes (b 4)
                (setf (gfx-ref g stream-out-buffer b address) 0 (gfx-ref g stream-out-buffer b buffer) 0
                      (gfx-ref g stream-out-buffer b offset) 0 (gfx-ref g stream-out-buffer b size) 0
                      (gfx-ref g stream-out-buffer b stride) 0 (gfx-ref g stream-out-buffer b comp-count) 0
                      (gfx-ref g stream-out-buffer b stream) 0))
              ;; Refusal: stream-out enabled with 0 active buffers -> +nv3d-r-state+
              (setf (gfx-ref g stream-out enable) 1)
              (chk "so-empty-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              ;; Configure buffer 0: 4 position comps + 4 varying0 comps (stride=32, size=512)
              (setf (gfx-ref g stream-out-buffer 0 address) so0 (gfx-ref g stream-out-buffer 0 size) 512
                    (gfx-ref g stream-out-buffer 0 stride) 32 (gfx-ref g stream-out-buffer 0 comp-count) 8
                    (gfx-ref g stream-out-buffer 0 stream) 0)
              (dotimes (c 4)
                (setf (gfx-ref g stream-out-slot c kind) (gfx-code shade-slot position)
                      (gfx-ref g stream-out-slot c index) 0 (gfx-ref g stream-out-slot c comp) c)
                (setf (gfx-ref g stream-out-slot (+ 4 c) kind) (gfx-code shade-slot varying)
                      (gfx-ref g stream-out-slot (+ 4 c) index) 0 (gfx-ref g stream-out-slot (+ 4 c) comp) c))
              ;; Refusal: unaligned stride (14) -> +nv3d-r-state+
              (setf (gfx-ref g stream-out-buffer 0 stride) 14)
              (chk "so-unalign-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              ;; Refusal: stride 0 -> +nv3d-r-state+
              (setf (gfx-ref g stream-out-buffer 0 stride) 0)
              (chk "so-str0-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              ;; Refusal: stream >= 4 -> +nv3d-r-state+
              (setf (gfx-ref g stream-out-buffer 0 stride) 32 (gfx-ref g stream-out-buffer 0 stream) 4)
              (chk "so-strm4-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              ;; Refusal: address 0 -> +nv3d-r-state+
              (setf (gfx-ref g stream-out-buffer 0 stream) 0 (gfx-ref g stream-out-buffer 0 address) 0)
              (chk "so-addr0-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              ;; Refusal: scratch OOB -> +nv3d-r-space+
              (setf (gfx-ref g stream-out-buffer 0 address) so0 (gfx-ref g stream-out-buffer 0 size) #x80000)
              (chk "so-oob-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-space+)
              ;; Valid 1-buffer & 2-buffer Stream-Out
              (setf (gfx-ref g stream-out-buffer 0 size) 512
                    (gfx-ref g stream-out-buffer 1 address) so1 (gfx-ref g stream-out-buffer 1 size) 256
                    (gfx-ref g stream-out-buffer 1 stride) 16 (gfx-ref g stream-out-buffer 1 comp-count) 4
                    (gfx-ref g stream-out-buffer 1 stream) 1)
              (dotimes (c 4)
                (setf (gfx-ref g stream-out-slot (+ 128 c) kind) (gfx-code shade-slot varying)
                      (gfx-ref g stream-out-slot (+ 128 c) index) 1 (gfx-ref g stream-out-slot (+ 128 c) comp) c))
              (chk "so-2buf-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
              (let ((dry-u (nv3ds-used *nv3d-dry*)))
                (chk "so-2buf-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
                (chk "so-2buf-dry" (nv3ds-used st) dry-u)
                (chk "so-2buf-va0" (/= (aref (nv3ds-so-va st) 0) 0) t)
                (chk "so-2buf-va1" (/= (aref (nv3ds-so-va st) 1) 0) t)
                (chk "so-2buf-va0-al" (logand (aref (nv3ds-so-va st) 0) 15) 0)
                (chk "so-2buf-va1-al" (logand (aref (nv3ds-so-va st) 1) 15) 0)
                (chk "so-2buf-rva0" (/= (aref (nv3ds-so-report-va st) 0) 0) t)
                (chk "so-2buf-rva1" (/= (aref (nv3ds-so-report-va st) 1) 0) t)
                (chk "so-2buf-rva0-al" (logand (aref (nv3ds-so-report-va st) 0) 15) 0)
                (chk "so-2buf-rva1-al" (logand (aref (nv3ds-so-report-va st) 1) 15) 0)
                (chk "so-2buf-gva0" (aref (nv3ds-so-guest-va st) 0) so0)
                (chk "so-2buf-gva1" (aref (nv3ds-so-guest-va st) 1) so1)
                (let ((len-b (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 0))
                      (exp-rep1 (hostisa.nvrm:nvrm-3d-word set-report-semaphore-d
                                  (operation :report-only) (pipeline-location :streaming-output)
                                  (report :streaming-byte-count) (sub-report 1)
                                  (structure-size :one-word) (flush-disable :false))))
                  (chk "so-b197-len" (> len-b 0) t)
                  (chk "so-b197-rep-cnt" (pb-count-method pb-map len-b (hostisa.nvrm:nvrm-3d-method set-report-semaphore-d)) 2)
                  (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-method set-report-semaphore-d))
                    (chk "so-b197-rep1-d" (and (= f 1) (= v exp-rep1)) t))
                  (let ((len-c (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 1)))
                    (chk "so-c797-len" (> len-c 0) t)
                    (chk "so-c797-rep-cnt" (pb-count-method pb-map len-c (hostisa.nvrm:nvrm-3d-method set-report-semaphore-d)) 2)
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-method set-report-semaphore-b))
                      (chk "so-c797-rep1-lo" (and (= f 1) (= v (wrap 32 (aref (nv3ds-so-report-va st) 1)))) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-method set-report-semaphore-d))
                      (chk "so-c797-rep1-d" (and (= f 1) (= v exp-rep1)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-b197-method set-stream-output))
                      (chk "so-en" (and (= f 1) (= v 1)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-b197-method set-stream-out-control-stride 0))
                      (chk "so-str0" (and (= f 1) (= v 32)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-b197-method set-stream-out-control-stride 1))
                      (chk "so-str1" (and (= f 1) (= v 16)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-b197-method set-stream-out-layout-select 0 0))
                      (chk "so-lay00" (and (= f 1) (= v #x1F1E1D1C)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-b197-method set-stream-out-layout-select 0 1))
                      (chk "so-lay01" (and (= f 1) (= v #x23222120)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-b197-method set-stream-out-layout-select 1 0))
                      (chk "so-lay10" (and (= f 1) (= v #x27262524)) t))))
                ;; Stream-Out readback tests: 4B-aligned, 13B tail, 0-byte, clamped overflow
                (let ((s0-off (wrap 64 (- (aref (nv3ds-so-va st) 0) #x30000000)))
                      (r0-off (wrap 64 (- (aref (nv3ds-so-report-va st) 0) #x30000000)))
                      (s1-off (wrap 64 (- (aref (nv3ds-so-va st) 1) #x30000000)))
                      (r1-off (wrap 64 (- (aref (nv3ds-so-report-va st) 1) #x30000000))))
                  ;; Seed guest RAM with sentinel 0xAA
                  (dotimes (i 512) (mem-write 8 (+ so0 i) #xAA))
                  (dotimes (i 256) (mem-write 8 (+ so1 i) #xBB))
                  ;; Seed GPU staging buffers with known words
                  (dotimes (w 128) (nv3d-mem-write32 stg-map (+ s0-off (* 4 w)) (wrap 32 (+ #x10000000 (* w #x01010101)))))
                  (dotimes (w 64)  (nv3d-mem-write32 stg-map (+ s1-off (* 4 w)) (wrap 32 (+ #x20000000 (* w #x04030201)))))
                  ;; Case A: 0-byte reports -> returns 0, guest RAM untouched
                  (nv3d-mem-write32 stg-map r0-off 0)
                  (nv3d-mem-write32 stg-map r1-off 0)
                  (chk "so-rb-zero" (nv3d-so-readback st stg-map #x30000000) 0)
                  (chk "so-rb-zero-g0" (mem-read 8 so0) #xAA)
                  ;; Case B: buf 0 = 16 bytes (4B aligned), buf 1 = 13 bytes (1-byte tail)
                  (nv3d-mem-write32 stg-map r0-off 16)
                  (nv3d-mem-write32 stg-map r1-off 13)
                  (chk "so-rb-16-13" (nv3d-so-readback st stg-map #x30000000) 29)
                  (chk "so-rb-b0-w0" (mem-read 32 so0) #x10000000)
                  (chk "so-rb-b0-w3" (mem-read 32 (+ so0 12)) #x13030303)
                  (chk "so-rb-b0-past" (mem-read 8 (+ so0 16)) #xAA)
                  (chk "so-rb-b1-w2" (mem-read 32 (+ so1 8)) #x28060402)
                  ;; Byte 12 is low byte of word 3 (#x2C090603 -> #x03); byte 13 remains sentinel #xBB
                  (chk "so-rb-b1-tail" (mem-read 8 (+ so1 12)) #x03)
                  (chk "so-rb-b1-past" (mem-read 8 (+ so1 13)) #xBB)
                  ;; Case C: clamped overflow (buf 0 report = 0, buf 1 report = 9999 > cap 256)
                  (nv3d-mem-write32 stg-map r0-off 0)
                  (nv3d-mem-write32 stg-map r1-off 9999)
                  (chk "so-rb-clamp" (nv3d-so-readback st stg-map #x30000000) 256)
                  (chk "so-rb-clamp-last" (mem-read 32 (+ so1 252)) (wrap 32 (+ #x20000000 (* 63 #x04030201))))))
              ;; Non-zero offset test: offset=64, size=512 -> cap=448, guest-va=so0+64; offset>=size refuses
              (setq *nv3d-test-so-reload* #xF)
              (setf (gfx-ref g stream-out-buffer 1 address) 0 (gfx-ref g stream-out-buffer 1 size) 0
                    (gfx-ref g stream-out-buffer 1 stride) 0 (gfx-ref g stream-out-buffer 1 comp-count) 0
                    (gfx-ref g stream-out-buffer 0 offset) 512)
              (chk "so-off-oob-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              (setf (gfx-ref g stream-out-buffer 0 offset) 64)
              (chk "so-off64-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
              (chk "so-off64-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (chk "so-off64-cap" (aref (nv3ds-so-size st) 0) 448)
              (chk "so-off64-gva" (aref (nv3ds-so-guest-va st) 0) (+ so0 64))
              (dotimes (i 128) (mem-write 8 (+ so0 i) #xCC))
              (nv3d-mem-write32 stg-map (wrap 64 (- (aref (nv3ds-so-va st) 0) #x30000000)) #xDEADBEEF)
              (nv3d-mem-write32 stg-map (wrap 64 (- (aref (nv3ds-so-report-va st) 0) #x30000000)) 4)
              (chk "so-off64-rb" (nv3d-so-readback st stg-map #x30000000) 4)
              (chk "so-off64-pre" (mem-read 8 so0) #xCC)
              (chk "so-off64-val" (mem-read 32 (+ so0 64)) #xDEADBEEF)
              (setf (gfx-ref g stream-out-buffer 0 offset) 0)
              ;; Multi-draw persistent write pointer test (Draw 1 -> Draw 2 appends -> Draw 3 reloads)
              (nv3d-surf-reset-all)
              (setq *nv3d-test-so-reload* #xF)
              (dotimes (i 64) (mem-write 8 (+ so0 i) #xEE))
              ;; Draw 1: reload bit 0 set -> writes 16B at so0+0, advances wp to 16, clears reload bit 0
              (chk "so-md1-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (chk "so-md1-gva" (aref (nv3ds-so-guest-va st) 0) so0)
              (chk "so-md1-cap" (aref (nv3ds-so-size st) 0) 512)
              (let ((s0o (wrap 64 (- (aref (nv3ds-so-va st) 0) #x30000000)))
                    (r0o (wrap 64 (- (aref (nv3ds-so-report-va st) 0) #x30000000))))
                (dotimes (w 4) (nv3d-mem-write32 stg-map (+ s0o (* 4 w)) (+ #xA1000000 w)))
                (nv3d-mem-write32 stg-map r0o 16)
                (chk "so-md1-rb" (nv3d-so-readback st stg-map #x30000000) 16))
              (chk "so-md1-clr" (logand *nv3d-test-so-reload* 1) 0)
              ;; Draw 2: reload bit 0 is 0, same VA/size -> appends 12B at so0+16 without overwriting Draw 1
              (chk "so-md2-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (chk "so-md2-gva" (aref (nv3ds-so-guest-va st) 0) (+ so0 16))
              (chk "so-md2-cap" (aref (nv3ds-so-size st) 0) 496)
              (let ((s0o (wrap 64 (- (aref (nv3ds-so-va st) 0) #x30000000)))
                    (r0o (wrap 64 (- (aref (nv3ds-so-report-va st) 0) #x30000000))))
                (dotimes (w 3) (nv3d-mem-write32 stg-map (+ s0o (* 4 w)) (+ #xB2000000 w)))
                (nv3d-mem-write32 stg-map r0o 12)
                (chk "so-md2-rb" (nv3d-so-readback st stg-map #x30000000) 12))
              (chk "so-md2-d1-kept" (mem-read 32 so0) #xA1000000)
              (chk "so-md2-d2-w0" (mem-read 32 (+ so0 16)) #xB2000000)
              (chk "so-md2-d2-w2" (mem-read 32 (+ so0 24)) #xB2000002)
              (chk "so-md2-past" (mem-read 8 (+ so0 28)) #xEE)
              ;; Draw 3: reload bit 0 set with offset=8 -> resets wp to 8 (cap=504)
              (setq *nv3d-test-so-reload* 1)
              (setf (gfx-ref g stream-out-buffer 0 offset) 8)
              (chk "so-md3-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (chk "so-md3-gva" (aref (nv3ds-so-guest-va st) 0) (+ so0 8))
              (chk "so-md3-cap" (aref (nv3ds-so-size st) 0) 504)
              (let ((s0o (wrap 64 (- (aref (nv3ds-so-va st) 0) #x30000000)))
                    (r0o (wrap 64 (- (aref (nv3ds-so-report-va st) 0) #x30000000))))
                (nv3d-mem-write32 stg-map s0o #xC3C3C3C3)
                (nv3d-mem-write32 stg-map r0o 4)
                (chk "so-md3-rb" (nv3d-so-readback st stg-map #x30000000) 4))
              (chk "so-md3-val" (mem-read 32 (+ so0 8)) #xC3C3C3C3)
              (setf (gfx-ref g stream-out-buffer 0 offset) 0)
              (setq *nv3d-test-so-reload* #xF)
              ;; Guard: so-va == 0 or so-report-va == 0 when stream-out enabled -> emit returns 0
              (let ((saved-rva (aref (nv3ds-so-report-va st) 0)))
                (setf (aref (nv3ds-so-report-va st) 0) 0)
                (chk "so-rva0-guard" (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256) 0)
                (setf (aref (nv3ds-so-report-va st) 0) saved-rva))
              (setf (aref (nv3ds-so-va st) 0) 0)
              (chk "so-va0-guard" (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256) 0)
              ;; Live sw-sync path now allows stream-out (+nv3d-r-ok+)
              (let ((saved-nc *sw-ncolor*) (saved-cs (aref *sw-cslot* 0)))
                (setq *sw-ncolor* 1)
                (setf (aref *sw-cslot* 0) 0)
                (chk "so-live-swsync-ok" (nv3d-sw-sync-refusal g) +nv3d-r-ok+)
                (setq *sw-ncolor* saved-nc)
                (setf (aref *sw-cslot* 0) saved-cs))
              ;; Restore stream-out disabled
              (setf (gfx-ref g stream-out enable) 0))

            ;; n.4: Hardware Tessellation (TCS/TES SPH scan, refusals, CB remap, #xB197 & #xC797 emit)
            (let* ((tcs-ok #x16000) (tes-ok #x16400) (tcs-ldg #x16800) (tes-ldg #x16C00)
                   (tcs-tex #x17000) (tes-tex #x17400)
                   (tcs-w0 (logior (ash (hostisa.nvrm:nvrm-3d-sph-val :vtg sph-type type-01-vtg) 0)
                                   (ash 3 5)
                                   (ash (hostisa.nvrm:nvrm-3d-sph-val :vtg shader-type tessellation-init) 10)))
                   (tes-w0 (logior (ash (hostisa.nvrm:nvrm-3d-sph-val :vtg sph-type type-01-vtg) 0)
                                   (ash 3 5)
                                   (ash (hostisa.nvrm:nvrm-3d-sph-val :vtg shader-type tessellation) 10)))
                   (exit-w64 #xE30000000007000F)
                   (ldg-w64  #xEED0000000070000)
                   (texs-w64 (isa.nvsass:sm53-assemble 'isa.nvsass::texs)))
              (put-prog tcs-ok  tcs-w0 exit-w64)
              (put-prog tes-ok  tes-w0 exit-w64)
              (put-prog tcs-ldg tcs-w0 ldg-w64)
              (put-prog tes-ldg tes-w0 ldg-w64)
              (put-prog tcs-tex tcs-w0 texs-w64)
              (put-prog tes-tex tes-w0 texs-w64)
              ;; (a) Direct nv3d-scan-program for stage 3 (TCS) & stage 4 (TES)
              (multiple-value-bind (w len) (nv3d-scan-program tcs-ok 3)
                (chk "tess-scan-tcs-ok" (and (= w 0) (> len +nv3d-sph-bytes+)) t))
              (multiple-value-bind (w len) (nv3d-scan-program tes-ok 4)
                (chk "tess-scan-tes-ok" (and (= w 0) (> len +nv3d-sph-bytes+)) t))
              (multiple-value-bind (w len) (nv3d-scan-program tes-ok 3)
                (declare (ignore len))
                (chk "tess-scan-tcs-mismatch" w +nv3d-r-prog+))
              (multiple-value-bind (w len) (nv3d-scan-program tcs-ok 4)
                (declare (ignore len))
                (chk "tess-scan-tes-mismatch" w +nv3d-r-prog+))
              (multiple-value-bind (w len) (nv3d-scan-program tcs-ldg 3)
                (declare (ignore len))
                (chk "tess-scan-tcs-ldg" w +nv3d-r-global+))
              (multiple-value-bind (w len) (nv3d-scan-program tes-ldg 4)
                (declare (ignore len))
                (chk "tess-scan-tes-ldg" w +nv3d-r-global+))
              ;; (b) Refusals: TES/TCS without patch-list, patch-list without TES, invalid patch-points, invalid tess-params, VertexA
              (setf (gfx-ref g primitive topology) (gfx-code topology triangle-list)
                    (gfx-ref g program (gfx-code shade-stage tess-eval) identity) tes-ok)
              (chk "tess-no-patch-tes" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-prog+)
              (setf (gfx-ref g program (gfx-code shade-stage tess-eval) identity) 0
                    (gfx-ref g program (gfx-code shade-stage tess-control) identity) tcs-ok)
              (chk "tess-no-patch-tcs" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-prog+)
              (setf (gfx-ref g primitive topology) (gfx-code topology patch-list)
                    (gfx-ref g primitive patch-points) 4
                    (gfx-ref g program (gfx-code shade-stage tess-control) identity) 0
                    (gfx-ref g program (gfx-code shade-stage tess-eval) identity) 0)
              (chk "tess-patch-no-tes" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-prog+)
              (setf (gfx-ref g program (gfx-code shade-stage tess-eval) identity) tes-ok
                    (gfx-ref g primitive patch-points) 0)
              (chk "tess-pp-0" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-draw+)
              (setf (gfx-ref g primitive patch-points) 33)
              (chk "tess-pp-33" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-draw+)
              (setf (gfx-ref g primitive patch-points) 4
                    *nv3d-test-tess-params* #x303) ; domain = 3 (invalid)
              (chk "tess-bad-dom" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              (setq *nv3d-test-tess-params* #x331) ; spacing = 3 (invalid)
              (chk "tess-bad-spc" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-state+)
              (setq *nv3d-test-tess-params* #x222) ; quad, frac-even, triangles-cw
              (setf (gfx-ref g program (gfx-code shade-stage vertex) prefix) #x10000)
              (chk "tess-vertexa-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-prog+)
              (setf (gfx-ref g program (gfx-code shade-stage vertex) prefix) 0)
              ;; (c) TCS+TES active: staging + dry-run parity + #xB197 & #xC797 pushbuffer emission
              (let ((tcs-cb2-idx (+ (* +nv3d-cb-tcs+ 18) 2))
                    (tes-cb2-idx (+ (* +nv3d-cb-tes+ 18) 2)))
                (setf (gfx-ref g program (gfx-code shade-stage tess-control) identity) tcs-ok
                      (gfx-ref g program (gfx-code shade-stage tess-eval) identity) tes-ok
                      (gfx-ref g constant-buffer tcs-cb2-idx address) #x11000 (gfx-ref g constant-buffer tcs-cb2-idx size) 64
                      (gfx-ref g constant-buffer tes-cb2-idx address) #x11000 (gfx-ref g constant-buffer tes-cb2-idx size) 64)
                (chk "tess-full-ref-ok" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
                (let ((dry-u (nv3ds-used *nv3d-dry*)))
                  (chk "tess-full-stg-ok" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
                  (chk "tess-full-dry-eq" (nv3ds-used st) dry-u)
                  (chk "tess-full-has-tcs" (nv3ds-has-tcs st) 1)
                  (chk "tess-full-has-tes" (nv3ds-has-tes st) 1)
                  (chk "tess-full-tcs-va" (/= (nv3ds-tcs-va st) 0) t)
                  (chk "tess-full-tes-va" (/= (nv3ds-tes-va st) 0) t)
                  (chk "tess-full-cb-tcs" (/= (aref (nv3ds-cb-va st) tcs-cb2-idx) 0) t)
                  (chk "tess-full-cb-tes" (/= (aref (nv3ds-cb-va st) tes-cb2-idx) 0) t)
                  ;; #xB197 emit
                  (let ((len-b (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 0)))
                    (chk "tess-b197-len" (> len-b 0) t)
                    (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-shader 2))
                      (chk "tess-b197-tcs-en" (and (= f 1) (= v (hostisa.nvrm:nvrm-3d-b197-word set-pipeline-shader (enable :true) (type :tessellation-init)))) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-program 2))
                      (chk "tess-b197-tcs-off" (and (= f 1) (= v (wrap 32 (- (nv3ds-tcs-va st) (nv3ds-region-va st))))) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-binding 2))
                      (chk "tess-b197-tcs-grp" (and (= f 1) (= v +nv3d-cb-tcs+)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-shader 3))
                      (chk "tess-b197-tes-en" (and (= f 1) (= v (hostisa.nvrm:nvrm-3d-b197-word set-pipeline-shader (enable :true) (type :tessellation)))) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-program 3))
                      (chk "tess-b197-tes-off" (and (= f 1) (= v (wrap 32 (- (nv3ds-tes-va st) (nv3ds-region-va st))))) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-binding 3))
                      (chk "tess-b197-tes-grp" (and (= f 1) (= v +nv3d-cb-tes+)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-patch))
                      (chk "tess-b197-patch" (and (= f 1) (= v 4)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method set-tessellation-parameters))
                      (chk "tess-b197-params" (and (= f 1) (= v #x222)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method begin))
                      (chk "tess-b197-begin" (and (= f 1) (= v (hostisa.nvrm:nvrm-3d-b197-word begin (op :patch)))) t))
                    (chk "tess-b197-bg1" (pb-count-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method bind-group-constant-buffer 1)) +nv3d-cb-slots+)
                    (chk "tess-b197-bg2" (pb-count-method pb-map len-b (hostisa.nvrm:nvrm-3d-b197-method bind-group-constant-buffer 2)) +nv3d-cb-slots+))
                  ;; #xC797 emit
                  (let ((len-c (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 1)))
                    (chk "tess-c797-len" (> len-c 0) t)
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-c797-method set-pipeline-shader 2))
                      (chk "tess-c797-tcs-en" (and (= f 1) (= v (hostisa.nvrm:nvrm-3d-c797-word set-pipeline-shader (enable :true) (type :tessellation-init)))) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-c797-method set-pipeline-program-address-b 2))
                      (chk "tess-c797-tcs-lo" (and (= f 1) (= v (wrap 32 (nv3ds-tcs-va st)))) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-c797-method set-pipeline-shader 3))
                      (chk "tess-c797-tes-en" (and (= f 1) (= v (hostisa.nvrm:nvrm-3d-c797-word set-pipeline-shader (enable :true) (type :tessellation)))) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-c797-method set-pipeline-program-address-b 3))
                      (chk "tess-c797-tes-lo" (and (= f 1) (= v (wrap 32 (nv3ds-tes-va st)))) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-c797-method set-patch))
                      (chk "tess-c797-patch" (and (= f 1) (= v 4)) t))
                    (multiple-value-bind (f v) (pb-find-method pb-map len-c (hostisa.nvrm:nvrm-3d-c797-method set-tessellation-parameters))
                      (chk "tess-c797-params" (and (= f 1) (= v #x222)) t)))
                  ;; Guards: tcs-va == 0 when has-tcs == 1 -> emit returns 0; tes-va == 0 -> returns 0
                  (let ((saved-tcs (nv3ds-tcs-va st)) (saved-tes (nv3ds-tes-va st)))
                    (setf (nv3ds-tcs-va st) 0)
                    (chk "tess-guard-tcs0" (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256) 0)
                    (setf (nv3ds-tcs-va st) saved-tcs (nv3ds-tes-va st) 0)
                    (chk "tess-guard-tes0" (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256) 0)
                    (setf (nv3ds-tes-va st) saved-tes)))
                (setf (gfx-ref g constant-buffer tcs-cb2-idx address) 0 (gfx-ref g constant-buffer tcs-cb2-idx size) 0
                      (gfx-ref g constant-buffer tes-cb2-idx address) 0 (gfx-ref g constant-buffer tes-cb2-idx size) 0))
              ;; (d) TES-only (no TCS) with custom default outer/inner tessellation levels on BOTH #xB197 & #xC797
              (setf (gfx-ref g program (gfx-code shade-stage tess-control) identity) 0
                    (gfx-ref g program (gfx-code shade-stage tess-eval) identity) tes-ok
                    (gfx-ref g primitive patch-points) 3
                    (gfx-ref g tess-level-outer 0 value) 2.0 (gfx-ref g tess-level-outer 1 value) 3.0
                    (gfx-ref g tess-level-outer 2 value) 4.0 (gfx-ref g tess-level-outer 3 value) 5.0
                    (gfx-ref g tess-level-inner 0 value) 6.0 (gfx-ref g tess-level-inner 1 value) 7.0)
              (setq *nv3d-test-tess-params* #x301) ; triangle, integer, triangles-ccw
              (chk "tess-tesonly-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0) +nv3d-r-ok+)
              (chk "tess-tesonly-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (chk "tess-tesonly-notcs" (nv3ds-has-tcs st) 0)
              (chk "tess-tesonly-hastes" (nv3ds-has-tes st) 1)
              (dolist (c797 '(0 1))
                (let ((len (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 c797)))
                  (chk "tess-to-len" (> len 0) t)
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-shader 2))
                    (chk "tess-to-tcs-off" (and (= f 1) (= (logand v 1) 0)) t))
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-shader 3))
                    (chk "tess-to-tes-on" (and (= f 1) (= (logand v 1) 1)) t))
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-tessellation-lod-u0-or-density))
                    (chk "tess-to-o0" (and (= f 1) (= v (f32-bits 2.0))) t))
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-tessellation-lod-v0-or-detail))
                    (chk "tess-to-o1" (and (= f 1) (= v (f32-bits 3.0))) t))
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-tessellation-lod-u1-or-w0))
                    (chk "tess-to-o2" (and (= f 1) (= v (f32-bits 4.0))) t))
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-tessellation-lod-v1))
                    (chk "tess-to-o3" (and (= f 1) (= v (f32-bits 5.0))) t))
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-tg-lod-interior-u))
                    (chk "tess-to-i0" (and (= f 1) (= v (f32-bits 6.0))) t))
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-tg-lod-interior-v))
                    (chk "tess-to-i1" (and (= f 1) (= v (f32-bits 7.0))) t))
                  (chk "tess-to-nobg1" (pb-count-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method bind-group-constant-buffer 1)) 0)
                  (chk "tess-to-bg2" (pb-count-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method bind-group-constant-buffer 2)) +nv3d-cb-slots+)))
              ;; (e) TCS & TES CB bindless texture handle remapping (hstage 3 & 4)
              (let ((tcs-cb3 (+ (* +nv3d-cb-tcs+ 18) 3))
                    (tes-cb3 (+ (* +nv3d-cb-tes+ 18) 3))
                    (tcs-hi (logior 611 (ash 211 20)))
                    (tes-hi (logior 622 (ash 222 20))))
                (dotimes (i 64)
                  (mem-write 32 (+ #x15400 (* 4 i)) 0)
                  (mem-write 32 (+ #x15800 (* 4 i)) 0))
                (mem-write 32 (+ #x15400 #x28) tcs-hi)
                (mem-write 32 (+ #x15800 #x2C) tes-hi)
                (setf (gfx-ref g program (gfx-code shade-stage tess-control) identity) tcs-tex
                      (gfx-ref g program (gfx-code shade-stage tess-eval) identity) tes-tex
                      (gfx-ref g constant-buffer tcs-cb3 address) #x15400 (gfx-ref g constant-buffer tcs-cb3 size) #x100
                      (gfx-ref g constant-buffer tes-cb3 address) #x15800 (gfx-ref g constant-buffer tes-cb3 size) #x100)
                (dotimes (u 2)
                  (setf (gfx-ref g texture u enable) 1 (gfx-ref g texture u kind) (gfx-code texture-kind d2)
                        (gfx-ref g texture u format) rgba-code (gfx-ref g texture u address) #x14000
                        (gfx-ref g texture u layout) (gfx-code texture-layout linear)
                        (gfx-ref g texture u width) 4 (gfx-ref g texture u height) 4 (gfx-ref g texture u depth) 1
                        (gfx-ref g texture u levels) 1 (gfx-ref g texture u layers) 1 (gfx-ref g texture u samples) 1
                        (gfx-ref g texture u pitch) 32
                        (gfx-ref g texture u swizzle-r) (gfx-code component-swizzle r)
                        (gfx-ref g texture u swizzle-g) (gfx-code component-swizzle g)
                        (gfx-ref g texture u swizzle-b) (gfx-code component-swizzle b)
                        (gfx-ref g texture u swizzle-a) (gfx-code component-swizzle a)
                        (gfx-ref g sampler u address-u) (gfx-code address-mode clamp-to-edge)
                        (gfx-ref g sampler u address-v) (gfx-code address-mode clamp-to-edge)
                        (gfx-ref g sampler u min-filter) (gfx-code filter nearest)
                        (gfx-ref g sampler u mag-filter) (gfx-code filter nearest)
                        (gfx-ref g sampler u mipmap-mode) (gfx-code mipmap-mode none)
                        (gfx-ref g sampler u reduction) (gfx-code reduction-mode average)))
                ;; Only TCS hstage=3 present while TES also has TEXS -> refused
                (sw-tx-handle-reset)
                (setf (gfx-ref g texture 1 enable) 0
                      (aref *sw-tx-hvalid* 0) 1 (aref *sw-tx-hbank* 0) 3 (aref *sw-tx-hstage* 0) 3 (aref *sw-tx-hoff* 0) #x28)
                (chk "tess-tex-missing-tes" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0 0 1) +nv3d-r-tex+)
                ;; Both TCS (unit 0, hstage=3) & TES (unit 1, hstage=4) on bank 3 -> accepted, patched, guest intact
                (setf (gfx-ref g texture 1 enable) 1
                      (aref *sw-tx-hvalid* 1) 1 (aref *sw-tx-hbank* 1) 3 (aref *sw-tx-hstage* 1) 4 (aref *sw-tx-hoff* 1) #x2C)
                (chk "tess-tex-ok-ref" (nv3d-draw-refusal g +nv3d-sm-gp10x+ 1 #x40000 #x30000000 0 0 1) +nv3d-r-ok+)
                (let ((dry-u (nv3ds-used *nv3d-dry*)))
                  (chk "tess-tex-ok-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0 1) +nv3d-r-ok+)
                  (chk "tess-tex-dry-eq" (nv3ds-used st) dry-u)
                  (let* ((tcs-off (wrap 32 (- (aref (nv3ds-cb-va st) tcs-cb3) #x30000000)))
                         (tes-off (wrap 32 (- (aref (nv3ds-cb-va st) tes-cb3) #x30000000))))
                    (chk "tess-tex-tcs-p" (nv3d-mem-read32 stg-map (+ (wrap 64 tcs-off) #x28)) (logior 1 (ash 1 20)))
                    (chk "tess-tex-tes-p" (nv3d-mem-read32 stg-map (+ (wrap 64 tes-off) #x2C)) (logior 2 (ash 2 20)))
                    (chk "tess-tex-tcs-g" (present-sw-read32 (+ #x15400 #x28)) tcs-hi)
                    (chk "tess-tex-tes-g" (present-sw-read32 (+ #x15800 #x2C)) tes-hi)))
                (sw-tx-handle-reset)
                (dotimes (u 2) (setf (gfx-ref g texture u enable) 0))
                (setf (gfx-ref g constant-buffer tcs-cb3 address) 0 (gfx-ref g constant-buffer tcs-cb3 size) 0
                      (gfx-ref g constant-buffer tes-cb3 address) 0 (gfx-ref g constant-buffer tes-cb3 size) 0))
              ;; (f) Disabled cleanly when inactive (back to triangle-list without TCS/TES)
              (setf (gfx-ref g primitive topology) (gfx-code topology triangle-list)
                    (gfx-ref g primitive patch-points) 0
                    (gfx-ref g program (gfx-code shade-stage tess-control) identity) 0
                    (gfx-ref g program (gfx-code shade-stage tess-eval) identity) 0)
              (chk "tess-off-stg" (nv3d-stage-draw g st stg-map #x30000000 0 #x40000 0) +nv3d-r-ok+)
              (chk "tess-off-has" (and (= (nv3ds-has-tcs st) 0) (= (nv3ds-has-tes st) 0)) t)
              (dolist (c797 '(0 1))
                (let ((len (nv3d-emit-draw g st pb-map 0 #x4000 #x20000000 256 0 0 0 0 c797)))
                  (chk "tess-off-len" (> len 0) t)
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-shader 2))
                    (chk "tess-off-s2" (and (= f 1) (= (logand v 1) 0)) t))
                  (multiple-value-bind (f v) (pb-find-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-pipeline-shader 3))
                    (chk "tess-off-s3" (and (= f 1) (= (logand v 1) 0)) t))
                  (chk "tess-off-nopatch" (pb-count-method pb-map len (hostisa.nvrm:nvrm-3d-b197-method set-patch)) 0))))

            ;; (k2) present-sw-gpu-draw hook refusal recording (zero silent drops)
            (nv3d-reset-refusals)
            (chk "hook-refuse-ret" (present-sw-gpu-draw g) 0)
            (chk "hook-refuse-cnt" (aref *nv3d-refusal-counts* +nv3d-r-host+) 1)
            (nv3d-refusal-status)

            (hostisa.nvrm:host-nvrm-unmap stg-map)
            (hostisa.nvrm:host-nvrm-unmap pb-map)))))
    (format t "nvrm_nv3d: ~A~%" (if (= ok 1) "PASS" "FAIL"))))
