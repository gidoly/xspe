;;;; gpu.lisp - Wii U Latte GPU GX2 texture view, sampler and surface-copy derivation tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(let ((ok 0) (bad 0))
  (labels ((chk (name got want)
             (if (= got want)
                 (incf ok)
                 (progn
                   (incf bad)
                   (format t "FAIL ~A: got=~A want=~A~%" name got want))))
           (chkf (name got want)
             (if (< (abs (- got want)) 0.001)
                 (incf ok)
                 (progn
                   (incf bad)
                   (format t "FAIL ~A: got=~A want=~A~%" name got want)))))
    (wiiu-reset)
    (let ((g *wiiu-gfx*)
          (tex #x10302000)
          (smp #x10302100)
          (img-va #x10400000)
          (mip-va #x10440000))
      ;; Populate a 256x128 RGBA8 (GX2 format #x1A) 2D texture with 4 mips and linear tileMode 1
      (dotimes (i 40) (wiiu-write32 (+ tex (* i 4)) 0))
      (wiiu-write32 (+ tex #x00) 1)          ; GX2_SURFACE_DIM_TEXTURE_2D
      (wiiu-write32 (+ tex #x04) 256)        ; width
      (wiiu-write32 (+ tex #x08) 128)        ; height
      (wiiu-write32 (+ tex #x0C) 1)          ; depth
      (wiiu-write32 (+ tex #x10) 4)          ; mipLevels
      (wiiu-write32 (+ tex #x14) #x1A)       ; UNORM_R8_G8_B8_A8
      (wiiu-write32 (+ tex #x24) img-va)     ; image
      (wiiu-write32 (+ tex #x2C) mip-va)     ; mipmaps
      (wiiu-write32 (+ tex #x30) 1)          ; linear
      (wiiu-write32 (+ tex #x3C) 256)        ; pitch
      (wiiu-write32 (+ tex #x44) 0)          ; mipLevelOffset[1]
      (wiiu-write32 (+ tex #x48) #x8000)     ; mipLevelOffset[2]
      (wiiu-write32 (+ tex #x4C) #xA000)     ; mipLevelOffset[3]
      (wiiu-write32 (+ tex #x74) 0)          ; viewFirstMip = 0
      (wiiu-write32 (+ tex #x78) 4)          ; viewNumMips = 4
      (wiiu-write32 (+ tex #x7C) 0)          ; viewFirstSlice = 0
      (wiiu-write32 (+ tex #x80) 1)          ; viewNumSlices = 1
      (wiiu-write32 (+ tex #x84) #x00010203) ; compMap RGBA

      ;; Sampler: repeat/mirror/clamp, linear mag/min, linear mip, maxAniso=3 (8x), compare=4,
      ;; minLOD=1.0 (64), maxLOD=4.0 (256), lodBias=-0.5 (-32 = #xFE0 in 12-bit 6.6)
      (wiiu-write32 (+ smp 0) (logior 0 (ash 1 3) (ash 2 6) (ash 1 9) (ash 1 12) (ash 2 17) (ash 3 19) (ash 4 22)))
      (wiiu-write32 (+ smp 4) (logior 64 (ash 256 10) (ash #xFE0 20)))
      (wiiu-write32 (+ smp 8) 0)

      ;; 1. Base 2D mip-0 texture + sampler derivation via latched snapshot
      (cafe-gx2-latch-ps-tex 0 tex)
      (cafe-gx2-latch-ps-smp 0 smp)
      (chk "tex2d-ok" (wiiu-derive-texture g 0 0 0) 1)
      (chk "tex2d-kind" (gfx-ref g texture 0 kind) (gfx-code texture-kind d2))
      (chk "tex2d-w" (gfx-ref g texture 0 width) 256)
      (chk "tex2d-h" (gfx-ref g texture 0 height) 128)
      (chk "tex2d-levels" (gfx-ref g texture 0 levels) 4)
      (chk "tex2d-base-lvl" (gfx-ref g texture 0 base-level) 0)
      (chk "tex2d-layers" (gfx-ref g texture 0 layers) 1)
      (chk "tex2d-base-lyr" (gfx-ref g texture 0 base-layer) 0)
      (chk "tex2d-addr" (gfx-ref g texture 0 address) (ram-backing-addr img-va))
      (chkf "smp-min-lod" (gfx-ref g sampler 0 min-lod) 1.0)
      (chkf "smp-max-lod" (gfx-ref g sampler 0 max-lod) 4.0)
      (chkf "smp-lod-bias" (gfx-ref g sampler 0 lod-bias) -0.5)
      (chkf "smp-aniso" (gfx-ref g sampler 0 anisotropy) 8.0)
      (chk "smp-cmp-en" (gfx-ref g sampler 0 compare-enable) 1)
      (chk "smp-cmp" (gfx-ref g sampler 0 compare) 4)

      ;; 2. Mip-view starting at viewFirstMip=2, viewNumMips=2 -> 64x32 at mip-va + #x8000
      (wiiu-write32 (+ tex #x74) 2)
      (wiiu-write32 (+ tex #x78) 2)
      (cafe-gx2-latch-ps-tex 1 tex)
      (cafe-gx2-latch-ps-smp 1 smp)
      (chk "mip2-ok" (wiiu-derive-texture g 1 0 1) 1)
      (chk "mip2-w" (gfx-ref g texture 1 width) 64)
      (chk "mip2-h" (gfx-ref g texture 1 height) 32)
      (chk "mip2-levels" (gfx-ref g texture 1 levels) 2)
      (chk "mip2-base-lvl" (gfx-ref g texture 1 base-level) 2)
      (chk "mip2-pitch" (gfx-ref g texture 1 pitch) 256)
      (chk "mip2-addr" (gfx-ref g texture 1 address) (ram-backing-addr (+ mip-va #x8000)))

      ;; 3. 2D-array slice view: dim=5, depth=8, viewFirstSlice=3, viewNumSlices=4 -> offset by 3 * (64*32*4)
      (wiiu-write32 (+ tex #x00) 5)
      (wiiu-write32 (+ tex #x04) 64)
      (wiiu-write32 (+ tex #x08) 32)
      (wiiu-write32 (+ tex #x0C) 8)
      (wiiu-write32 (+ tex #x10) 1)
      (wiiu-write32 (+ tex #x3C) 64)
      (wiiu-write32 (+ tex #x74) 0)
      (wiiu-write32 (+ tex #x78) 1)
      (wiiu-write32 (+ tex #x7C) 3)
      (wiiu-write32 (+ tex #x80) 4)
      (cafe-gx2-latch-ps-tex 2 tex)
      (cafe-gx2-latch-ps-smp 2 smp)
      (chk "arr-ok" (wiiu-derive-texture g 2 0 2) 1)
      (chk "arr-kind" (gfx-ref g texture 2 kind) (gfx-code texture-kind d2-array))
      (chk "arr-layers" (gfx-ref g texture 2 layers) 4)
      (chk "arr-base-lyr" (gfx-ref g texture 2 base-layer) 3)
      (chk "arr-addr" (gfx-ref g texture 2 address) (ram-backing-addr (+ img-va (* 3 64 32 4))))

      ;; 4. Cubemap vs cubemap-array classification: dim=3, depth=12 -> 6=cube, 12=cube-array
      (wiiu-write32 (+ tex #x00) 3)
      (wiiu-write32 (+ tex #x0C) 12)
      (wiiu-write32 (+ tex #x7C) 0)
      (wiiu-write32 (+ tex #x80) 6)
      (cafe-gx2-latch-ps-tex 3 tex)
      (cafe-gx2-latch-ps-smp 3 smp)
      (chk "cube-ok" (wiiu-derive-texture g 3 0 3) 1)
      (chk "cube-kind" (gfx-ref g texture 3 kind) (gfx-code texture-kind cube))
      (chk "cube-layers" (gfx-ref g texture 3 layers) 6)
      (wiiu-write32 (+ tex #x80) 12)
      (cafe-gx2-latch-ps-tex 4 tex)
      (cafe-gx2-latch-ps-smp 4 smp)
      (chk "cubearr-ok" (wiiu-derive-texture g 4 0 4) 1)
      (chk "cubearr-kind" (gfx-ref g texture 4 kind) (gfx-code texture-kind cube-array))
      (chk "cubearr-layers" (gfx-ref g texture 4 layers) 12)

      ;; 5. Non-zero mip GX2CopySurface returns 0 so caller falls back to guest RAM mip copy
      (chk "copy-mip-refuse" (cafe-hw-gx2-copy-surface tex 1 0 tex 0 0) 0)

      ;; 6. Shader cache key stability: unbound/unused texture slots must not bust *wiiu-gpu-ps-key*
      (let ((ps-va #x10304000)
            (prog-va #x10304200)
            (tex2 #x10302200))
        (dotimes (i 64) (wiiu-write32 (+ ps-va (* i 4)) 0))
        ;; Write a minimal PS that samples ONLY unit 0 (TEX at q2, EXPORT_DONE PIX0 at q1)
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf 2 'cf_inst_tex :count 0)
          (wiiu-write32 (+ prog-va 0) (logior (ash (logand w0 #xFF) 24) (ash (logand w0 #xFF00) 8)
                                              (ash (logand w0 #xFF0000) -8) (ash w0 -24)))
          (wiiu-write32 (+ prog-va 4) (logior (ash (logand w1 #xFF) 24) (ash (logand w1 #xFF00) 8)
                                              (ash (logand w1 #xFF0000) -8) (ash w1 -24))))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-export 0 0 2 :cf-inst 'cf_inst_export_done :end-of-program 1)
          (wiiu-write32 (+ prog-va 8) (logior (ash (logand w0 #xFF) 24) (ash (logand w0 #xFF00) 8)
                                              (ash (logand w0 #xFF0000) -8) (ash w0 -24)))
          (wiiu-write32 (+ prog-va 12) (logior (ash (logand w1 #xFF) 24) (ash (logand w1 #xFF00) 8)
                                               (ash (logand w1 #xFF0000) -8) (ash w1 -24))))
        (let ((tw0 (isa.r700:r700-word tex_word0 :tex_inst 16 :resource_id 0 :src_gpr 0))
              (tw1 (isa.r700:r700-word tex_word1 :dst_gpr 2 :dst_sel_x 0 :dst_sel_y 1 :dst_sel_z 2 :dst_sel_w 3))
              (tw2 (isa.r700:r700-word tex_word2 :sampler_id 0 :src_sel_x 0 :src_sel_y 1 :src_sel_z 4 :src_sel_w 5)))
          (wiiu-write32 (+ prog-va 16) (logior (ash (logand tw0 #xFF) 24) (ash (logand tw0 #xFF00) 8)
                                               (ash (logand tw0 #xFF0000) -8) (ash tw0 -24)))
          (wiiu-write32 (+ prog-va 20) (logior (ash (logand tw1 #xFF) 24) (ash (logand tw1 #xFF00) 8)
                                               (ash (logand tw1 #xFF0000) -8) (ash tw1 -24)))
          (wiiu-write32 (+ prog-va 24) (logior (ash (logand tw2 #xFF) 24) (ash (logand tw2 #xFF00) 8)
                                               (ash (logand tw2 #xFF0000) -8) (ash tw2 -24)))
          (wiiu-write32 (+ prog-va 28) 0))
        (wiiu-write32 (+ ps-va #xA4) 32)
        (wiiu-write32 (+ ps-va #xA8) prog-va)
        (wiiu-write32 (+ tex #x00) 1)  ; unit 0 = 2D
        (wiiu-write32 (+ tex #x24) img-va)
        (wiiu-write32 (+ tex2 #x00) 3) ; unused unit 5 = Cube
        (wiiu-write32 (+ tex2 #x24) img-va)
        (setq *gx2-ps* ps-va)
        (cafe-gx2-latch-ps-tex 0 tex)
        (cafe-gx2-latch-ps-tex 5 0)
        (chk "ps-prep-1" (wiiu-prepare-ps) 1)
        (let ((k1 *wiiu-gpu-ps-key*))
          ;; Bind an unrelated texture on unused unit 5 -> key must stay identical
          (cafe-gx2-latch-ps-tex 5 tex2)
          (chk "ps-prep-2" (wiiu-prepare-ps) 1)
          (chk "ps-key-stable-unused" (if (= *wiiu-gpu-ps-key* k1) 1 0) 1)
          ;; Change dim on actually-sampled unit 0 -> key must change
          (wiiu-write32 (+ tex #x00) 5)
          (cafe-gx2-latch-ps-tex 0 tex)
          (chk "ps-prep-3" (wiiu-prepare-ps) 1)
          (chk "ps-key-changes-used" (if (/= *wiiu-gpu-ps-key* k1) 1 0) 1)))

      ;; 7. Metadata hash table retains >128 shaders without eviction
      (wiiu-gpu-reset)
      (dotimes (i 256)
        (wiiu-meta-store (+ #x100000 (* i 2654435761)) (logand i #xF) (logand (+ i 1) #xF) (logand (+ i 2) #xF)))
      (let ((hits 0))
        (dotimes (i 256)
          (let ((mi (wiiu-meta-find (+ #x100000 (* i 2654435761)))))
            (when (and (>= mi 0) (= (aref *wiiu-meta-vbuf* mi) (logand i #xF)))
              (incf hits))))
        (chk "meta-256-hits" hits 256))

      ;; 8. Fetch shader native Latte little-endian microcode (GX2InitFetchShader + pre-compiled LE fetch shader)
      (let ((vs-va #x10305000)
            (vs-prog #x10305200)
            (fs-va #x10305400)
            (fs-buf #x10305500)
            (attr #x10305600))
        (dotimes (i 80) (wiiu-write32 (+ vs-va (* i 4)) 0))
        (dotimes (i 8) (wiiu-write32 (+ attr (* i 4)) 0))
        (wiiu-write32 (+ attr #x00) 0)     ; location = 0
        (wiiu-write32 (+ attr #x04) 2)     ; buffer = 2
        (wiiu-write32 (+ attr #x08) 0)     ; offset = 0
        (wiiu-write32 (+ attr #x0C) #x80D) ; GX2_ATTRIB_FORMAT_FLOAT_32_32_32
        (wiiu-write32 (+ attr #x18) #x00010205) ; xyzw mask
        (wiiu-write32 (+ attr #x1C) 3)     ; default endian swap
        (os.cafe::cafe-gx2-init-fetch-shader fs-va fs-buf 1 attr 0)
        ;; First microcode word (CF_WORD0 addr=2) must be stored little-endian (#x02000000 in BE RAM)
        (chk "fs-init-le-w0" (wiiu-read32 fs-buf) #x02000000)
        ;; Minimal VS calling CALL_FS and exporting POS0 from R1
        (flet ((put-le (va w)
                 (wiiu-write32 va (logior (ash (logand w #xFF) 24) (ash (logand w #xFF00) 8)
                                          (ash (logand w #xFF0000) -8) (ash w -24)))))
          (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf 0 'cf_inst_call_fs)
            (put-le (+ vs-prog 0) w0) (put-le (+ vs-prog 4) w1))
          (multiple-value-bind (w0 w1) (isa.r700:r700-enc-export 60 1 1 :cf-inst 'cf_inst_export_done :end-of-program 1)
            (put-le (+ vs-prog 8) w0) (put-le (+ vs-prog 12) w1)))
        (wiiu-write32 (+ vs-va #x40) 1) ; numSem = 1
        (wiiu-write32 (+ vs-va #x44) 0) ; sem 0 -> R1
        (wiiu-write32 (+ vs-va #xD0) 16)
        (wiiu-write32 (+ vs-va #xD4) vs-prog)
        (setq *gx2-vs* vs-va *gx2-fs* fs-va)
        (chk "vs-lefs-prep" (wiiu-prepare-vs 0) 1)
        (chk "vs-lefs-w0" (aref (r700grv:r7p-fs-words *wiiu-vs-prog*) 0) 2)
        (chk "vs-lefs-xl" (r700grv:r700grv-translate *wiiu-vs-prog*) 1)
        (chk "vs-lefs-vbuf" (r700grv:r7p-vbuf-mask *wiiu-vs-prog*) (ash 1 2))
        (shade-iface-copy isel:*gs-iface* r700grv:*r700grv-iface*)
        (let ((nw (isel:grvspv-compile-iface (gfx-code shade-stage vertex) :sb-set 1 :sb-base 2 :sb-readonly 1)))
          (chk "vs-lefs-spv" (if (> nw 20) 1 0) 1)
          (chk "vs-lefs-why" isel::*grvspv-why* 0))
        (chk "vs-le-ubo" (r700grv:r7p-be-ubo *wiiu-vs-prog*) 0))
      ;; 5. Front-face preserves GX2 CCW/CW under negative Vulkan viewport height, and stale MRT/DB mismatch is filtered
      (let ((cpu *core1*) (cb0 #x10040400) (cb1 #x10040500) (db #x10040600))
        (dotimes (i 32)
          (wiiu-write32 (+ cb0 (* i 4)) 0)
          (wiiu-write32 (+ cb1 (* i 4)) 0)
          (wiiu-write32 (+ db (* i 4)) 0))
        (wiiu-write32 (+ cb0 #x04) 1280) (wiiu-write32 (+ cb0 #x08) 720)
        (wiiu-write32 (+ cb0 #x14) #x001A) (wiiu-write32 (+ cb0 #x24) #x10200000)
        (wiiu-write32 (+ cb0 #x30) 1) (wiiu-write32 (+ cb0 #x3C) 1280)
        (wiiu-write32 (+ cb1 #x04) 640) (wiiu-write32 (+ cb1 #x08) 360)
        (wiiu-write32 (+ cb1 #x14) #x001A) (wiiu-write32 (+ cb1 #x24) #x10400000)
        (wiiu-write32 (+ cb1 #x30) 1) (wiiu-write32 (+ cb1 #x3C) 640)
        (wiiu-write32 (+ db #x04) 640) (wiiu-write32 (+ db #x08) 360)
        (wiiu-write32 (+ db #x14) #x0011) (wiiu-write32 (+ db #x24) #x10500000)
        (wiiu-write32 (+ db #x30) 1) (wiiu-write32 (+ db #x3C) 640)
        (dotimes (i 8) (os.cafe::cafe-gx2-set-color-buf cpu 0 i))
        (os.cafe::cafe-gx2-set-color-buf cpu cb0 0)
        (os.cafe::cafe-gx2-set-color-buf cpu cb1 1)
        (os.cafe::cafe-gx2-set-depth-buf cpu db)
        (setq *gx2-target-mask* #x000000FF *gx2-depth-ctl* 0
              *gx2-poly-ctl* 2) ; cull_back=1, face=0 (CCW)
        (chk "mrt-filter-ok" (wiiu-derive-draw-state g 4) 1)
        (chk "mrt-filter-nc" (gfx-ref g color-target count) 1)
        (chk "mrt-filter-db" (gfx-ref g depth-target format) 0)
        (chk "ff-ccw-kept" (gfx-ref g raster front-face) (gfx-code front-face counter-clockwise))
        (setq *gx2-poly-ctl* 6) ; cull_back=1, face=1 (CW)
        (wiiu-derive-draw-state g 4)
        (chk "ff-cw-kept" (gfx-ref g raster front-face) (gfx-code front-face clockwise)))

      ;; 9. GX2 display-list by-value descriptor interning survives in-place guest struct mutation
      (let ((cpu *core1*)
            (dl-va #x10310000)
            (scb #x10306000)
            (stex #x10306200)
            (ssmp #x10306400))
        (dotimes (i 40)
          (wiiu-write32 (+ scb (* i 4)) 0)
          (wiiu-write32 (+ stex (* i 4)) 0))
        (dotimes (i 4) (wiiu-write32 (+ ssmp (* i 4)) 0))
        (os.cafe::cafe-gx2-begin-dl cpu dl-va 4096)
        ;; Record CB0 + PS tex 0 + PS smp 0 from scratch structs
        (wiiu-write32 (+ scb #x00) 1) (wiiu-write32 (+ scb #x04) 256) (wiiu-write32 (+ scb #x08) 128)
        (wiiu-write32 (+ scb #x10) 1) (wiiu-write32 (+ scb #x14) #x001A)
        (wiiu-write32 (+ scb #x24) #x10200000) (wiiu-write32 (+ scb #x30) 1) (wiiu-write32 (+ scb #x3C) 256)
        (wiiu-write32 (+ stex #x00) 1) (wiiu-write32 (+ stex #x04) 64) (wiiu-write32 (+ stex #x08) 64)
        (wiiu-write32 (+ stex #x0C) 1) (wiiu-write32 (+ stex #x10) 1) (wiiu-write32 (+ stex #x14) #x001A)
        (wiiu-write32 (+ stex #x24) #x10220000) (wiiu-write32 (+ stex #x30) 1) (wiiu-write32 (+ stex #x3C) 64)
        (wiiu-write32 (+ stex #x84) #x00010203)
        (wiiu-write32 (+ ssmp #x00) #x00001249) (wiiu-write32 (+ ssmp #x04) #x0003FC00)
        (os.cafe::cafe-gx2-set-color-buf cpu scb 0)
        (os.cafe::cafe-gx2-set-tex cpu 0 0 stex)
        (os.cafe::cafe-gx2-set-smp cpu 0 0 ssmp)
        ;; Mutate the SAME guest structs in place and record CB1 + PS tex 1 + PS smp 1
        (wiiu-write32 (+ scb #x04) 256) (wiiu-write32 (+ scb #x08) 128)
        (wiiu-write32 (+ scb #x24) #x10280000)
        (wiiu-write32 (+ stex #x00) 5) (wiiu-write32 (+ stex #x04) 128) (wiiu-write32 (+ stex #x08) 32)
        (wiiu-write32 (+ stex #x0C) 4) (wiiu-write32 (+ stex #x24) #x102A0000) (wiiu-write32 (+ stex #x3C) 128)
        (wiiu-write32 (+ stex #x7C) 1) (wiiu-write32 (+ stex #x80) 3)
        (wiiu-write32 (+ ssmp #x00) #x00000000) (wiiu-write32 (+ ssmp #x04) #x00010040)
        (os.cafe::cafe-gx2-set-color-buf cpu scb 1)
        (os.cafe::cafe-gx2-set-tex cpu 0 1 stex)
        (os.cafe::cafe-gx2-set-smp cpu 0 1 ssmp)
        (let ((dl-bytes (os.cafe::cafe-gx2-end-dl cpu dl-va)))
          (chk "dl-compact-size" (if (and (> dl-bytes 0) (<= dl-bytes 96)) 1 0) 1)
          ;; Zero out guest scratch structs before replay to prove replay reads latched snapshots
          (dotimes (i 40)
            (wiiu-write32 (+ scb (* i 4)) 0)
            (wiiu-write32 (+ stex (* i 4)) 0))
          (dotimes (i 4) (wiiu-write32 (+ ssmp (* i 4)) 0))
          (dotimes (i 8) (os.cafe::cafe-gx2-set-color-buf cpu 0 i))
          (cafe-gx2-latch-ps-tex 0 0) (cafe-gx2-latch-ps-tex 1 0)
          (os.cafe::cafe-gx2-call-dl cpu dl-va dl-bytes)
          (setq *gx2-target-mask* #x000000FF)
          (chk "dl-tgt-ok" (wiiu-derive-targets g 0 0) 1)
          (chk "dl-cb0-addr" (gfx-ref g attachment 0 address) (ram-backing-addr #x10200000))
          (chk "dl-cb1-addr" (gfx-ref g attachment 1 address) (ram-backing-addr #x10280000))
          (chk "dl-tex0-ok" (wiiu-derive-texture g 0 0 0) 1)
          (chk "dl-tex0-addr" (gfx-ref g texture 0 address) (ram-backing-addr #x10220000))
          (chk "dl-tex0-kind" (gfx-ref g texture 0 kind) (gfx-code texture-kind d2))
          (chk "dl-tex1-ok" (wiiu-derive-texture g 1 0 1) 1)
          (chk "dl-tex1-kind" (gfx-ref g texture 1 kind) (gfx-code texture-kind d2-array))
          (chk "dl-tex1-layers" (gfx-ref g texture 1 layers) 3)
          (chk "dl-tex1-addr" (gfx-ref g texture 1 address) (ram-backing-addr (+ #x102A0000 (* 128 32 4))))
          (chkf "dl-smp1-min-lod" (gfx-ref g sampler 1 min-lod) 1.0)))

      ;; 10. GX2Surface copy-latch ignores OOB +0x74/+0x78, all-zero GX2Sampler stays valid, and RTT-array guards
      (let ((surf #x10306600)
            (zsmp #x10306800)
            (p present:*present*))
        (dotimes (i 40) (wiiu-write32 (+ surf (* i 4)) 0))
        (dotimes (i 4) (wiiu-write32 (+ zsmp (* i 4)) 0))
        ;; Multi-slice GX2Texture with viewFirstMip=2 at +0x74 and viewNumMips=4 at +0x78
        (wiiu-write32 (+ surf #x00) 5) (wiiu-write32 (+ surf #x04) 64) (wiiu-write32 (+ surf #x08) 32)
        (wiiu-write32 (+ surf #x0C) 6) (wiiu-write32 (+ surf #x10) 4) (wiiu-write32 (+ surf #x14) #x001A)
        (wiiu-write32 (+ surf #x24) #x102E0000) (wiiu-write32 (+ surf #x30) 1) (wiiu-write32 (+ surf #x3C) 64)
        (wiiu-write32 (+ surf #x74) 2) (wiiu-write32 (+ surf #x78) 4)
        (cafe-gx2-latch-clr-surf surf 0 0)
        (chk "copy-surf-ok" (wiiu-derive-targets g surf 0) 1)
        (chk "copy-surf-no-oob-shift" (gfx-ref g attachment 0 address) (ram-backing-addr #x102E0000))
        ;; All-zero valid GX2Sampler (WRAP + POINT + lod=0) keeps nearest filter, not fallback linear
        (cafe-gx2-latch-ps-tex 0 surf)
        (cafe-gx2-latch-ps-smp 0 zsmp)
        (wiiu-derive-texture g 0 0 0)
        (chk "zero-smp-nearest" (gfx-ref g sampler 0 mag-filter) (gfx-code filter nearest))
        ;; pair-prepare-rtt-array rejects non-square cube RT and partial-slice 2D array RT
        (setf (present::pr-target-count p) 1
              (aref (present::pr-target-address p) 0) #x102E0000
              (aref (present::pr-target-width p) 0) 64
              (aref (present::pr-target-height p) 0) 32
              (aref (present::pr-target-format p) 0) (gfx-ref g color-target 0 format)
              (aref (present::pr-target-image p) 0) 1
              (gfx-ref g texture 0 address) #x102E0000
              (gfx-ref g texture 0 kind) (gfx-code texture-kind cube)
              (gfx-ref g texture 0 layers) 6)
        (multiple-value-bind (mc ly)
            (present::pair-prepare-rtt-array p g 0 1 1 37 (gfx-code texture-kind cube) 8192)
          (chk "rtt-cube-nonsquare-reject" (logior mc ly) 0))
        (setf (gfx-ref g texture 0 kind) (gfx-code texture-kind d2-array)
              (gfx-ref g texture 0 layers) 2)
        (multiple-value-bind (mc ly)
            (present::pair-prepare-rtt-array p g 0 1 1 37 (gfx-code texture-kind d2-array) 8192)
          (chk "rtt-arr-partial-reject" (logior mc ly) 0))
        (setf (present::pr-target-count p) 0))

      ;; 11. GX2 stream-out state, DL recording/replay, discard-only VS pass, and core:gfx layout
      (let ((cpu *core1*)
            (dl-va #x10312000)
            (so-va #x10307000)
            (ctx-va #x10307100)
            (vs-va #x10307200))
        (dotimes (i 16) (wiiu-write32 (+ so-va (* i 4)) 0))
        (dotimes (i 80) (wiiu-write32 (+ vs-va (* i 4)) 0))
        (wiiu-write32 ctx-va 96)
        ;; GX2OutputStream (0x20 B): size=4096, buffer=#x10400000, stride=32, context=ctx-va
        (wiiu-write32 (+ so-va #x00) 4096)
        (wiiu-write32 (+ so-va #x04) #x10400000)
        (wiiu-write32 (+ so-va #x08) 32)
        (wiiu-write32 (+ so-va #x1C) ctx-va)
        (os.cafe::cafe-gx2-begin-dl cpu dl-va 4096)
        (os.cafe::cafe-gx2-set-so-enable cpu 1)
        (os.cafe::cafe-gx2-set-so-buf cpu 0 so-va)
        (os.cafe::cafe-gx2-set-so-ctx cpu 0 64 2) ; FromOffset = 64
        (os.cafe::cafe-gx2-set-so-ctx cpu 0 so-va 0) ; Append from ctx-va (= 96)
        (let ((dl-bytes (os.cafe::cafe-gx2-end-dl cpu dl-va)))
          (chk "so-dl-bytes" (if (> dl-bytes 0) 1 0) 1)
          ;; Zero transient GX2OutputStream struct before DL replay
          (dotimes (i 8) (wiiu-write32 (+ so-va (* i 4)) 0))
          (setq *gx2-so-enable* 0 *gx2-so-reload* 0)
          (setf (aref *gx2-so-addr* 0) 0 (aref *gx2-so-size* 0) 0 (aref *gx2-so-offset* 0) 0)
          (os.cafe::cafe-gx2-call-dl cpu dl-va dl-bytes)
          (chk "so-dl-en" *gx2-so-enable* 1)
          (chk "so-dl-addr" (aref *gx2-so-addr* 0) #x10400000)
          (chk "so-dl-size" (aref *gx2-so-size* 0) 4096)
          (chk "so-dl-stride" (aref *gx2-so-stride* 0) 32)
          (chk "so-dl-append-off" (aref *gx2-so-offset* 0) 96)
          (chk "so-dl-reload-bit" (logand *gx2-so-reload* 1) 1))
        ;; GX2SaveStreamOutContext writes *gx2-so-filled*[0] to ctx-va
        (wiiu-write32 (+ so-va #x1C) ctx-va)
        (setf (aref *gx2-so-filled* 0) 256)
        (os.cafe::cafe-gx2-save-so-ctx cpu 0 so-va)
        (chk "so-save-ctx" (wiiu-read32 ctx-va) 256)
        ;; Stream-out draw with no targets and *gx2-ps*=0 sets raster discard=1 and dummy 1x1 pass
        (wiiu-write32 (+ vs-va #x110) 1)
        (wiiu-write32 (+ vs-va #x114) 24)
        (dotimes (i 8) (os.cafe::cafe-gx2-set-color-buf cpu 0 i))
        (os.cafe::cafe-gx2-set-depth-buf cpu 0)
        (setq *gx2-vs* vs-va *gx2-ps* 0 *gx2-so-enable* 1)
        (chk "so-discard-draw-ok" (wiiu-derive-draw-state g 4) 1)
        (chk "so-discard-flag" (gfx-ref g raster discard) 1)
        (chk "so-enable-flag" (gfx-ref g stream-out enable) 1)
        ;; wiiu-fill-gfx-so-layout transfers R700 stream-out outputs to core:gfx
        (let ((prog (r700grv:make-r700-prog :stage 0)))
          (setf (aref *wiiu-vs-so-stride* 0) 24
                (aref (r700grv:r7p-so-dwords prog) 0) 6
                (aref (r700grv:r7p-so-slot-idx prog) 0) 0
                (aref (r700grv:r7p-so-slot-comp prog) 0) 0
                (aref (r700grv:r7p-so-slot-idx prog) 5) 1
                (aref (r700grv:r7p-so-slot-comp prog) 5) 1)
          (wiiu-fill-gfx-so-layout g prog)
          (chk "so-gfx-stride" (gfx-ref g stream-out-buffer 0 stride) 24)
          (chk "so-gfx-cc" (gfx-ref g stream-out-buffer 0 comp-count) 6)
          (chk "so-gfx-slot0" (gfx-ref g stream-out-slot 0 index) 0)
          (chk "so-gfx-slot5-idx" (gfx-ref g stream-out-slot 5 index) 1)
          (chk "so-gfx-slot5-comp" (gfx-ref g stream-out-slot 5 comp) 1))
        ;; wiiu-vk-so-finish clamps nwp to sub-range end-lim (base-delta + *gx2-so-size*[b])
        (core:gfx-so-reset)
        (let ((slot (core:gfx-so-alloc #x10400000 4096)))
          (setf (aref *wiiu-vk-so-slots* 0) slot
                (aref *wiiu-vs-so-stride* 0) 24
                (aref *gx2-so-addr* 0) #x10400100
                (aref *gx2-so-size* 0) 256
                (aref core:*gfx-so-write-ptr* slot) #x100)
          (sys.wiiu::wiiu-vk-so-finish 100)
          (chk "so-finish-subrange-clamp" (aref core:*gfx-so-write-ptr* slot) #x200)
          (chk "so-finish-filled-clamp" (aref *gx2-so-filled* 0) 256))
        ;; GX2SetDefaultState resets *gx2-so-enable* to 0
        (setq *gx2-so-enable* 1)
        (os.cafe::cafe-gx2-set-default-state)
        (chk "so-default-state-disable" *gx2-so-enable* 0))

      ;; 12. ureg metadata skips unused DX9 cfile table words and shader-key cache invalidates on GX2Invalidate
      (let ((g0 *gx2-shader-gen*))
        (wiiu-meta-store #x123456789ABCDEF0 1 2 0 0)
        (let ((mi (wiiu-meta-find #x123456789ABCDEF0)))
          (chk "meta-ureg-found" (if (>= mi 0) 1 0) 1)
          (chk "meta-ureg-zero" (aref *wiiu-meta-ureg* mi) 0))
        (setq *wiiu-gpu-vs-ureg* 0 *wiiu-gpu-ps-ureg* 0)
        (wiiu-fill-stages 7 3)
        (chk "vs-tn-compact" (r7s-tn *wiiu-vs-st*) 64)
        (chk "ps-tn-compact" (r7s-tn *wiiu-ps-st*) 64)
        (chk "vs-base-vtx" (aref (r7s-table *wiiu-vs-st*) 1088) 7)
        (chk "vs-base-inst" (aref (r7s-table *wiiu-vs-st*) 1089) 3)
        (setq *wiiu-gpu-vs-ureg* 1 *wiiu-gpu-ps-ureg* 1)
        (wiiu-fill-stages 0 0)
        (chk "vs-tn-full" (r7s-tn *wiiu-vs-st*) 1091)
        (chk "ps-tn-full" (r7s-tn *wiiu-ps-st*) 1088)
        (setf (aref (ppu-gpr *core1*) 3) #x08) ; GX2_INVALIDATE_MODE_SHADER
        (cafe-dispatch *core1* os.cafe:+cafe-gx2-invalidate+)
        (chk "shader-gen-bumped" (if (/= *gx2-shader-gen* g0) 1 0) 1))

      ;; 13. VB [lo, hi) range trimming for vertex-indexed VBs and non-vtx fallback
      (core:gfx-so-reset)
      (setf (aref *gx2-vbuf-addr* 0) #x10400000
            (aref *gx2-vbuf-size* 0) 65536
            (aref *gx2-vbuf-stride* 0) 32
            (aref *gx2-vbuf-addr* 1) #x10420000
            (aref *gx2-vbuf-size* 1) 65536
            (aref *gx2-vbuf-stride* 1) 32
            *wiiu-gpu-vs-vbuf* 3
            *wiiu-gpu-vs-ubo* 0
            *wiiu-gpu-ps-ubo* 0
            *wiiu-gpu-vs-ureg* 0
            *wiiu-gpu-ps-ureg* 0
            *wiiu-gpu-vs-nonvtx* 2 ; VB0 vtx-only, VB1 instanced/non-vtx
            *wiiu-gpu-vs-pad* 32
            *wiiu-gpu-draw-base* 100)
      (sys.wiiu::wiiu-pre-stage-indices present:*present* *wiiu-gfx* 10 nil 0)
      (chk "pre-idx-have-bounds" sys.wiiu::*wiiu-vb-have-bounds* 1)
      (chk "pre-idx-min" sys.wiiu::*wiiu-vb-min* 100)
      (chk "pre-idx-max" sys.wiiu::*wiiu-vb-max* 109)
      (wiiu-fill-stages 100 0)
      (chk "vb0-trimmed-lo" (aref sys.wiiu::*wiiu-vb-lo* 0) 3200)
      (chk "vb0-trimmed-bytes" (aref (sys.wiiu::r7s-buf-bytes *wiiu-vs-st*) 0) 320)
      (chk "vb1-nonvtx-lo" (aref sys.wiiu::*wiiu-vb-lo* 1) 0)
      (chk "vb1-nonvtx-bytes" (aref (sys.wiiu::r7s-buf-bytes *wiiu-vs-st*) 1) 65536)

      ;; 14. GS / HS (TCS) / DS (TES) shader loading and r700grv translation from guest RAM
      (let ((gs-va #x10500000) (gs-code #x10501000)
            (hs-va #x10502000) (hs-code #x10503000)
            (ds-va #x10504000) (ds-code #x10505000))
        ;; GS descriptor: out_prim=2 (TRISTRIP) at +0x04, sz=16 at +0x4C, prog=gs-code at +0x50, maxv=3 at +0x88
        (wiiu-write32 (+ gs-va #x04) 2)
        (wiiu-write32 (+ gs-va #x1C) 0)
        (wiiu-write32 (+ gs-va #x4C) 16)
        (wiiu-write32 (+ gs-va #x50) gs-code)
        (wiiu-write32 (+ gs-va #x88) 3)
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-export 60 1 1 :cf-inst 'isa.r700::cf_inst_export :end-of-program 0)
          (wiiu-write32 (+ gs-code 0) (bswap 32 w0))
          (wiiu-write32 (+ gs-code 4) (bswap 32 w1)))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-cf 0 'isa.r700::cf_inst_emit_cut_vertex :end-of-program 1)
          (wiiu-write32 (+ gs-code 8) (bswap 32 w0))
          (wiiu-write32 (+ gs-code 12) (bswap 32 w1)))
        (setq *gx2-gs* gs-va)
        (chk "gpu-load-gs" (sys.wiiu::wiiu-load-gs-prog) 1)
        (chk "gpu-xl-gs" (r700grv:r700grv-translate sys.wiiu::*wiiu-gs-prog*) 1)
        (chk "gpu-gs-stage" (core:sif-stage r700grv:*r700grv-iface*) (gfx-code shade-stage geometry))

        ;; HS descriptor: sz=16, prog=hs-code, pverts=3, dom=1 (tri), spc=1 (equal), wnd=2 (ccw)
        (wiiu-write32 (+ hs-va #x00) 16)
        (wiiu-write32 (+ hs-va #x04) hs-code)
        (wiiu-write32 (+ hs-va #x08) 3)
        (wiiu-write32 (+ hs-va #x0C) 1)
        (wiiu-write32 (+ hs-va #x10) 1)
        (wiiu-write32 (+ hs-va #x14) 2)
        (wiiu-write32 (+ hs-va #x18) 0)
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-export 60 1 1 :cf-inst 'isa.r700::cf_inst_export :end-of-program 0)
          (wiiu-write32 (+ hs-code 0) (bswap 32 w0))
          (wiiu-write32 (+ hs-code 4) (bswap 32 w1)))
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-export 62 1 1 :cf-inst 'isa.r700::cf_inst_export_done :end-of-program 1)
          (wiiu-write32 (+ hs-code 8) (bswap 32 w0))
          (wiiu-write32 (+ hs-code 12) (bswap 32 w1)))
        (setq *gx2-hs* hs-va)
        (chk "gpu-load-hs" (sys.wiiu::wiiu-load-hs-prog) 1)
        (chk "gpu-xl-hs" (r700grv:r700grv-translate sys.wiiu::*wiiu-hs-prog*) 1)
        (chk "gpu-hs-stage" (core:sif-stage r700grv:*r700grv-iface*) (gfx-code shade-stage tess-control))

        ;; DS descriptor: sz=8, prog=ds-code, pverts=3, dom=1, spc=1, wnd=2
        (wiiu-write32 (+ ds-va #x00) 8)
        (wiiu-write32 (+ ds-va #x04) ds-code)
        (wiiu-write32 (+ ds-va #x08) 3)
        (wiiu-write32 (+ ds-va #x0C) 1)
        (wiiu-write32 (+ ds-va #x10) 1)
        (wiiu-write32 (+ ds-va #x14) 2)
        (wiiu-write32 (+ ds-va #x18) 0)
        (multiple-value-bind (w0 w1) (isa.r700:r700-enc-export 60 1 3 :cf-inst 'isa.r700::cf_inst_export_done :end-of-program 1)
          (wiiu-write32 (+ ds-code 0) (bswap 32 w0))
          (wiiu-write32 (+ ds-code 4) (bswap 32 w1)))
        (setq *gx2-ds* ds-va)
        (chk "gpu-load-ds" (sys.wiiu::wiiu-load-ds-prog) 1)
        (chk "gpu-xl-ds" (r700grv:r700grv-translate sys.wiiu::*wiiu-ds-prog*) 1)
        (chk "gpu-ds-stage" (core:sif-stage r700grv:*r700grv-iface*) (gfx-code shade-stage tess-eval))

        ;; 15. Distinct *r7g-tbl-base* slots, GX2SetHull/DomainShader, aux UBO/ureg staging, GS failure
        (chk "tbl-base-vs" (r700grv:r700grv-stage-tbl-base r700grv:+r7g-stage-vs+) 0)
        (chk "tbl-base-ps" (r700grv:r700grv-stage-tbl-base r700grv:+r7g-stage-ps+) 8192)
        (chk "tbl-base-gs" (r700grv:r700grv-stage-tbl-base r700grv:+r7g-stage-gs+) 16384)
        (chk "tbl-base-hs" (r700grv:r700grv-stage-tbl-base r700grv:+r7g-stage-hs+) 24576)
        (chk "tbl-base-ds" (r700grv:r700grv-stage-tbl-base r700grv:+r7g-stage-ds+) 32768)
        (chk "tbl-base-ds-live" r700grv:*r7g-tbl-base* 32768)
        (chk "data-buffers-5st" r700grv:+r7g-data-buffers+ 10240)
        ;; GX2SetHullShader / GX2SetDomainShader HLE dispatch
        (setq *gx2-hs* 0 *gx2-ds* 0)
        (setf (aref (ppu-gpr *core1*) 3) hs-va)
        (cafe-dispatch *core1* os.cafe:+cafe-gx2-set-hs+)
        (chk "svc-set-hs" *gx2-hs* hs-va)
        (setf (aref (ppu-gpr *core1*) 3) ds-va)
        (cafe-dispatch *core1* os.cafe:+cafe-gx2-set-ds+)
        (chk "svc-set-ds" *gx2-ds* ds-va)
        ;; Aux stage UBO & ureg staging in wiiu-fill-stages
        (setf (aref *gx2-vs-ubo* 0) #x10400000
              (aref *gx2-vs-ubo-size* 0) 256
              sys.wiiu::*wiiu-gpu-gs-active* 1
              sys.wiiu::*wiiu-gpu-gs-ubo* 1
              sys.wiiu::*wiiu-gpu-gs-ureg* 1
              sys.wiiu::*wiiu-gpu-tess-active* 1
              sys.wiiu::*wiiu-gpu-hs-ubo* 1
              sys.wiiu::*wiiu-gpu-hs-ureg* 0
              sys.wiiu::*wiiu-gpu-ds-ubo* 1
              sys.wiiu::*wiiu-gpu-ds-ureg* 1)
        (wiiu-fill-stages 0 0)
        (chk "gs-st-nbuf" (sys.wiiu::r7s-nbuf sys.wiiu::*wiiu-gs-st*) 1)
        (chk "gs-st-tn" (sys.wiiu::r7s-tn sys.wiiu::*wiiu-gs-st*) 1088)
        (chk "hs-st-nbuf" (sys.wiiu::r7s-nbuf sys.wiiu::*wiiu-hs-st*) 1)
        (chk "hs-st-tn" (sys.wiiu::r7s-tn sys.wiiu::*wiiu-hs-st*) 64)
        (chk "ds-st-nbuf" (sys.wiiu::r7s-nbuf sys.wiiu::*wiiu-ds-st*) 1)
        (chk "ds-st-tn" (sys.wiiu::r7s-tn sys.wiiu::*wiiu-ds-st*) 1088)
        ;; GS failure handling: invalid/empty GS descriptor refuses load
        (wiiu-write32 (+ gs-va #x4C) 0)
        (setq *gx2-gs* gs-va)
        (chk "gpu-gs-fail-load" (sys.wiiu::wiiu-load-gs-prog) 0)
        (setq *gx2-gs* 0 *gx2-hs* 0 *gx2-ds* 0
              sys.wiiu::*wiiu-gpu-gs-active* 0 sys.wiiu::*wiiu-gpu-tess-active* 0)))
    (when (> bad 0) (error "wiiu_gpu: ~D failed" bad))
    (format t "wiiu_gpu: ~D checks ok~%" ok)))
