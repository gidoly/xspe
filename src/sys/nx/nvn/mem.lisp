;;;; mem.lisp - NVNmemoryPool, NVNbuffer, NVNtexture, NVNtexturePool and NVNsamplerPool.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c and nvn_tex.c ([SCARLETNX]).
;;;;
;;;; A memory pool maps its guest memory into Maxwell's GMMU (src/dev/gpu/nvgpu/mmu.lisp)
;;;; so buffers, textures, shader programs, command memory and events all carry real
;;;; 40-bit GPU virtual addresses readable by dev.gpu.nvgpu's puller and engines.

(in-package :sys.nx.nvn)

(defmacro def-nvn-field-setters (&rest specs)
  "Define single-field guest-memory setters: (FN BITS OFFSET)."
  `(progn
     ,@(mapcar (lambda (spec)
                 (let* ((fn (first spec))
                        (bits (second spec))
                        (off (third spec))
                        (wr (if (= bits 64) 'nw64 'nw32)))
                   `(defun ,fn (b val)
                      (declare (type (unsigned-byte 64) b) (type (unsigned-byte ,bits) val))
                      (,wr (+ b ,off) val)
                      nil)))
               specs)))

(defmacro def-nvn-field-getters (&rest specs)
  "Define single-field guest-memory getters: (FN READER OFFSET)."
  `(progn
     ,@(mapcar (lambda (spec)
                 `(defun ,(first spec) (obj)
                    (declare (type (unsigned-byte 64) obj))
                    (,(second spec) (+ obj ,(third spec)))))
               specs)))

;;; ---- NVNmemoryPool -----------------------------------------------------------------------------------------

(defun nvn-memory-pool-builder-set-defaults (b)
  (declare (type (unsigned-byte 64) b))
  (nvn-zero b #x20)
  nil)

(defun nvn-memory-pool-builder-set-storage (b memory size)
  (declare (type (unsigned-byte 64) b memory size))
  (nw64 (+ b +mpb-memory+) memory)
  (nw64 (+ b +mpb-size+) size)
  (nw32 (+ b +mpb-native+) 0)          ; storage, not a native image (pool.lisp)
  nil)

(def-nvn-field-setters
  (nvn-memory-pool-builder-set-device 64 +mpb-device+)
  (nvn-memory-pool-builder-set-flags  32 +mpb-flags+))

(defun nvn-pool-flags-gpu-resident-p (flags)
  "Non-nil when NVN memory pool FLAGS describe GPU-resident storage (not CPU_UNCACHED)."
  (declare (type (unsigned-byte 32) flags))
  (and (not (logtest flags +nvn-pool-cpu-uncached+))
       (or (logtest flags +nvn-pool-cpu-no-access+)
           (logtest flags +nvn-pool-cpu-cached+))))

(defun nvn-memory-pool-initialize (pool builder)
  "map the builder's guest memory into Maxwell's GMMU and initialize NVNmemoryPool -> 1"
  (declare (type (unsigned-byte 64) pool builder))
  (let ((mem (nr64 (+ builder +mpb-memory+)))
        (size (nr64 (+ builder +mpb-size+)))
        (flags (nr32 (+ builder +mpb-flags+)))
        (native (nr32 (+ builder +mpb-native+))))
    (declare (type (unsigned-byte 64) mem size) (type (unsigned-byte 32) flags native))
    ;; NvRm native-image memory pool (nvnMemoryPoolBuilderSetNativeHandleNVX, used by native video):
    ;; SetNativeHandleNVX clears storage/size to 0. Resolve backing memory/size from gsv when available, else
    ;; reserve a page-aligned GPU VA span (+gmmu-page+) so Initialize succeeds (UNVERIFIED on retail hardware).
    (when (and (= size 0) (/= native 0))
      (let ((ncpu (gsv-native-image-cpu native))
            (nsz (gsv-native-image-size native)))
        (declare (type (unsigned-byte 64) ncpu nsz))
        (if (> nsz 0)
            (setq mem ncpu size nsz)
            (setq size +gmmu-page+))))
    (let* ((lead (logand mem #xFFF))
           (page-mem (- mem lead))
           ;; Zero-size pools still reserve one page of GPU VA so GetBufferAddress is non-zero and unique
           ;; (matching ScarletNX nvn_object.c), without mapping 0 bytes into the GMMU.
           (aligned (if (= size 0)
                        +gmmu-page+
                        (logand (+ lead size (- +gmmu-page+ 1)) (lognot (- +gmmu-page+ 1)))))
           (virt (logtest flags +nvn-pool-virtual+))
           (use-cpu (and (= os.horizon:+nvn-pool-cpu-gva+ 1) (/= mem 0) (> size 0) (not virt)
                         (< (+ page-mem aligned) (ash 1 +gmmu-va-bits+))))
           (gva-base (if use-cpu page-mem *nvn-gva-next*))
           (gva (+ gva-base lead)))
      (declare (type (unsigned-byte 64) lead page-mem aligned gva-base gva))
      (unless use-cpu
        (setq *nvn-gva-next* (+ gva-base aligned)))
      (when (> size 0)
        (nv-gpu-wait-idle)
        (when (/= mem 0)
          (gmmu-map gva-base page-mem aligned +gmmu-kind-pitch+))
        (when (and (> aligned 0) (nvn-pool-flags-gpu-resident-p flags))
          (mx-gpu-resident-add gva-base aligned)))
      (nw32 (+ pool +mp-magic+) +nvn-magic-pol+)
      (nw32 (+ pool +mp-flags+) flags)
      (nw64 (+ pool +mp-memory+) mem)
      (nw64 (+ pool +mp-size+) size)
      (nw64 (+ pool +mp-gpu+) gva)
      1)))

(defun nvn-memory-pool-finalize (pool)
  (declare (type (unsigned-byte 64) pool))
  (when (= (nr32 (+ pool +mp-magic+)) +nvn-magic-pol+)
    (nv-gpu-wait-idle)
    (when (= (nr32 (+ pool +mp-magic+)) +nvn-magic-pol+)
      (let ((gva (nr64 (+ pool +mp-gpu+)))
            (size (nr64 (+ pool +mp-size+))))
        (declare (type (unsigned-byte 64) gva size))
        (when (and (/= gva 0) (> size 0))
          (let* ((lead (logand gva #xFFF))
                 (gva-base (- gva lead))
                 (aligned (logand (+ lead size (- +gmmu-page+ 1)) (lognot (- +gmmu-page+ 1)))))
            (declare (type (unsigned-byte 64) lead gva-base aligned))
            (mx-gpu-resident-remove gva-base aligned)
            (gmmu-unmap gva-base aligned 0 0))))
      (nw32 (+ pool +mp-magic+) 0)))
  nil)

(def-nvn-field-getters
  (nvn-memory-pool-get-buffer-address nr64 +mp-gpu+)
  (nvn-memory-pool-get-size           nr64 +mp-size+)
  (nvn-memory-pool-get-flags          nr32 +mp-flags+)
  (nvn-memory-pool-map                nr64 +mp-memory+))

;;; ---- NVNbuffer ---------------------------------------------------------------------------------------------

(defun nvn-buffer-builder-set-defaults (b)
  (declare (type (unsigned-byte 64) b))
  (let ((dev (nr64 (+ b +bufb-device+))))
    (declare (type (unsigned-byte 64) dev))
    (nvn-zero b #x20)
    (nw64 (+ b +bufb-device+) dev))
  nil)

(def-nvn-field-setters
  (nvn-buffer-builder-set-device 64 +bufb-device+))

(defun nvn-buffer-builder-set-storage (b pool offset size)
  (declare (type (unsigned-byte 64) b pool offset size))
  (nw64 (+ b +bufb-pool+) pool)
  (nw64 (+ b +bufb-offset+) offset)
  (nw64 (+ b +bufb-size+) size)
  nil)

(defun nvn-buffer-initialize (buf builder)
  (declare (type (unsigned-byte 64) buf builder))
  (let* ((pool (nr64 (+ builder +bufb-pool+)))
         (off (nr64 (+ builder +bufb-offset+)))
         (size (nr64 (+ builder +bufb-size+)))
         (gpu (+ (nr64 (+ pool +mp-gpu+)) off)))
    (declare (type (unsigned-byte 64) pool off size gpu))
    (nw32 (+ buf +buf-magic+) +nvn-magic-buf+)
    (nw64 (+ buf +buf-addr+) gpu)
    (nw64 (+ buf +buf-size+) size)
    (nw64 (+ buf +buf-pool+) pool)
    (nw64 (+ buf +buf-offset+) off)
    1))

(defun nvn-buffer-finalize (buf)
  (declare (type (unsigned-byte 64) buf))
  (nw32 (+ buf +buf-magic+) 0)
  nil)

(def-nvn-field-getters
  (nvn-buffer-get-address nr64 +buf-addr+)
  (nvn-buffer-get-size    nr64 +buf-size+))

(defun nvn-buffer-map (buf)
  (declare (type (unsigned-byte 64) buf))
  (let ((pool (nr64 (+ buf +buf-pool+))))
    (declare (type (unsigned-byte 64) pool))
    (if (= (nr64 (+ pool +mp-memory+)) 0)
        0
        (+ (nr64 (+ pool +mp-memory+)) (nr64 (+ buf +buf-offset+))))))

;;; ---- NVNtexture --------------------------------------------------------------------------------------------

(defun nvn-texture-builder-set-defaults (b)
  "every field to its default but the device, which the builder keeps, as ScarletNX does"
  (declare (type (unsigned-byte 64) b))
  (let ((dev (nr64 (+ b +texb-device+))))
    (declare (type (unsigned-byte 64) dev))
    (nvn-zero b +texb-bytes+)
    (nw64 (+ b +texb-device+) dev))
  (nw32 (+ b +texb-target+) +nvn-tex-target-2d+)
  (nw32 (+ b +texb-width+) 1)
  (nw32 (+ b +texb-height+) 1)
  (nw32 (+ b +texb-depth+) 1)
  (nw32 (+ b +texb-levels+) 1)
  nil)

(def-nvn-field-setters
  (nvn-texture-builder-set-device  64 +texb-device+)
  (nvn-texture-builder-set-flags   32 +texb-flags+)
  (nvn-texture-builder-set-target  32 +texb-target+)
  (nvn-texture-builder-set-width   32 +texb-width+)
  (nvn-texture-builder-set-height  32 +texb-height+)
  (nvn-texture-builder-set-depth   32 +texb-depth+)
  (nvn-texture-builder-set-levels  32 +texb-levels+)
  (nvn-texture-builder-set-format  32 +texb-format+)
  (nvn-texture-builder-set-samples 32 +texb-samples+)
  (nvn-texture-builder-set-stride  32 +texb-stride+))

(defun nvn-texture-builder-set-size-2d (b w h)
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) w h))
  (nw32 (+ b +texb-width+) w)
  (nw32 (+ b +texb-height+) h)
  nil)

(defun nvn-texture-builder-set-size-3d (b w h d)
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) w h d))
  (nw32 (+ b +texb-width+) w)
  (nw32 (+ b +texb-height+) h)
  (nw32 (+ b +texb-depth+) d)
  nil)

(defun nvn-texture-builder-set-storage (b pool offset)
  (declare (type (unsigned-byte 64) b pool offset))
  (nw64 (+ b +texb-pool+) pool)
  (nw64 (+ b +texb-offset+) offset)
  nil)

(defun nvn-tex-block-height-log2 (h)
  "default GM20B block height (log2 GOBs, 0..4) for a texture of H block rows ([SCARLETNX] nvn_tex.c:66,231)"
  (declare (type (unsigned-byte 32) h))
  (let ((gobs (ash (* h 3) -4)))
    (declare (type (unsigned-byte 32) gobs))
    (cond ((>= gobs 16) 4)
          ((>= gobs 8) 3)
          ((>= gobs 4) 2)
          ((>= gobs 2) 1)
          (t 0))))

(defun nvn-tex-linear-p (flags)
  (declare (type (unsigned-byte 32) flags))
  (if (/= (logand flags (logior +nvn-tex-flag-linear+ +nvn-tex-flag-linear-rt+)) 0) 1 0))

(defun nvn-tex-bh (bits h)
  "the block height (log2 of the GOBs) of a texture H rows high: the packaged layout's, else mem.lisp's"
  (declare (type (unsigned-byte 32) bits h))
  (let ((pkg (logand bits +nvn-tex-block-h+)))
    (declare (type (unsigned-byte 32) pkg))
    (if (> pkg 0) (- pkg 1) (nvn-tex-block-height-log2 h))))

(defun nvn-tex-level-bh (bits h lh)
  "the block height (log2 of GOBs) of a level LH rows high inside a texture of height H"
  (declare (type (unsigned-byte 32) bits h lh))
  (let ((bh (nvn-tex-bh bits (max 1 h))))
    (declare (type (unsigned-byte 32) bh))
    (loop while (and (> bh 0) (<= lh (ash 8 (- bh 1)))) do (setq bh (- bh 1)))
    bh))

(defun nvn-tex-block-depth-log2 (d)
  "block depth in log2 GOBs for a 3D texture D slices deep (ScarletNX nvn_tex.c: pick_tile(d + d/2))"
  (declare (type (unsigned-byte 32) d))
  (let ((g (+ d (ash d -1))))
    (declare (type (unsigned-byte 32) g))
    (cond ((>= g 16) 4) ((>= g 8) 3) ((>= g 4) 2) ((>= g 2) 1) (t 0))))

(defun nvn-tex-bd (flags d)
  "block depth (log2 GOBs) for a 3D texture with FLAGS and depth D;
   under MINIMAL_LAYOUT, drop to 0 only when 1-GOB blocks make the texture strictly smaller"
  (declare (type (unsigned-byte 32) flags d))
  (let* ((d1 (max 1 d))
         (bd (nvn-tex-block-depth-log2 d1)))
    (declare (type (unsigned-byte 32) d1 bd))
    (if (and (/= (logand flags +nvn-tex-flag-minimal-layout+) 0)
             (/= (logand d1 (- (ash 1 bd) 1)) 0))
        0
        bd)))

(defun nvn-tex-level-bd (flags d ld)
  "block depth (log2 GOBs) of a 3D level LD slices deep inside a texture of depth D"
  (declare (type (unsigned-byte 32) flags d ld))
  (let ((bd (nvn-tex-bd flags d)))
    (declare (type (unsigned-byte 32) bd))
    (loop while (and (> bd 0) (<= ld (ash 1 (- bd 1)))) do (setq bd (- bd 1)))
    bd))

(defun nvn-tex-sample-xy (target samples)
  "MSAA sample grid factors (values sx sy) for TARGET and sample count SAMPLES"
  (declare (type (unsigned-byte 32) target samples))
  (if (or (= target +nvn-tex-target-2d-ms+) (= target +nvn-tex-target-2d-ms-array+) (> samples 1))
      (values (cond ((>= samples 8) 4) ((>= samples 2) 2) (t 1))
              (cond ((>= samples 16) 4) ((>= samples 4) 2) (t 1)))
      (values 1 1)))

(defun nvn-tex-layer-size (fmt flags stride bits w h &optional (levels 1))
  "Byte stride of one 2D/array/cube layer across LEVELS mip levels, matching MXGFX-TEX-LAYER-BYTES."
  (declare (type (unsigned-byte 32) fmt flags stride bits w h levels))
  (let* ((bwh (nvn-tex-block-wh fmt))
         (bw (ldb (byte 8 0) bwh))
         (bhp (ldb (byte 8 8) bwh))
         (bpb (nvn-tex-block-bytes fmt))
         (uw (max 1 (floor (+ (max 1 w) bw -1) bw)))
         (uh (max 1 (floor (+ (max 1 h) bhp -1) bhp))))
    (declare (type (unsigned-byte 32) bwh bw bhp bpb uw uh))
    (if (= (nvn-tex-linear-p flags) 1)
        (* (if (> stride 0) stride (* uw bpb)) uh)
        (let ((lv (max 1 (min 15 levels)))
              (bh (nvn-tex-bh bits uh)))
          (declare (type (unsigned-byte 32) lv bh))
          (if (= lv 1)
              (mx-bl-size (* uw bpb) uh 1 bh 0)
              (let ((sz (nvn-tex-level-offset fmt flags bits w h lv 1 nil))
                    (al (ash 512 bh)))
                (declare (type (unsigned-byte 64) sz al))
                (* (floor (+ sz al -1) al) al)))))))

(defun nvn-tex-level-offset (fmt flags bits w h level &optional (depth 1) is-3d-p)
  "where LEVEL starts in a layer (or 3D texture when IS-3D-P or DEPTH > 1): the levels before it, each with its own
   block height (the texture's, shrunk to the level's block rows) and (max 1 (ash depth (- i))) slices; 0 for pitch"
  (declare (type (unsigned-byte 32) fmt flags bits w h level depth))
  (if (= (nvn-tex-linear-p flags) 1)
      0
      (let* ((bwh (nvn-tex-block-wh fmt))
             (bw (ldb (byte 8 0) bwh))
             (bhp (ldb (byte 8 8) bwh))
             (bpb (nvn-tex-block-bytes fmt))
             (uh0 (max 1 (floor (+ (max 1 h) bhp -1) bhp)))
             (is-3d (or is-3d-p (> depth 1)))
             (off 0))
        (declare (type (unsigned-byte 32) bwh bw bhp bpb uh0) (type (unsigned-byte 64) off))
        (dotimes (i (min level 15))
          (let* ((lw (max 1 (ash w (- i))))
                 (lh (max 1 (ash h (- i))))
                 (ld (max 1 (ash depth (- i))))
                 (ulw (max 1 (floor (+ lw bw -1) bw)))
                 (ulh (max 1 (floor (+ lh bhp -1) bhp)))
                 (lbh (if is-3d 0 (nvn-tex-level-bh bits uh0 ulh)))
                 (lbd (if is-3d (nvn-tex-level-bd flags depth ld) 0)))
            (declare (type (unsigned-byte 32) lw lh ld ulw ulh lbh lbd))
            (setq off (+ off (if is-3d
                                 (mx-bl-size (* ulw bpb) ulh ld lbh lbd)
                                 (mx-bl-size (* ulw bpb) ulh 1 lbh 0))))))
        off)))

(defun nvn-tex-3d-level-slice-off (ulw ulh bpb lbh lbd slice)
  "byte offset of SLICE within a block-linear 3D level of ULW x ULH blocks"
  (declare (type (unsigned-byte 32) ulw ulh bpb lbh lbd slice))
  (let* ((gobs-x (ash (+ (* ulw bpb) 63) -6))
         (rows (ash (+ ulh (ash 8 lbh) -1) (- (+ 3 lbh))))
         (slab (* gobs-x rows (ash 512 (+ lbh lbd)))))
    (declare (type (unsigned-byte 32) gobs-x rows) (type (unsigned-byte 64) slab))
    (+ (* (ash slice (- lbd)) slab)
       (* (logand slice (- (ash 1 lbd) 1)) (ash 512 lbh)))))

(defun nvn-tex-3d-slice-offset (fmt flags stride bits w h d level min-layer)
  "byte offset of slice MIN-LAYER at LEVEL of a 3D texture (ScarletNX nvn_tex.c: nvn_tex_slice_offset with th=0, td=level_bd)"
  (declare (type (unsigned-byte 32) fmt flags stride bits w h d level min-layer))
  (let ((off (nvn-tex-level-offset fmt flags bits w h level d t)))
    (declare (type (unsigned-byte 64) off))
    (if (= min-layer 0)
        off
        (let* ((bwh (nvn-tex-block-wh fmt)) (bw (ldb (byte 8 0) bwh)) (bhp (ldb (byte 8 8) bwh))
               (bpb (nvn-tex-block-bytes fmt))
               (ulw (max 1 (floor (+ (max 1 (ash w (- level))) bw -1) bw)))
               (ulh (max 1 (floor (+ (max 1 (ash h (- level))) bhp -1) bhp)))
               (ld (max 1 (ash d (- level)))))
          (declare (type (unsigned-byte 32) bwh bw bhp bpb ulw ulh ld))
          (if (= (nvn-tex-linear-p flags) 1)
              (+ off (* min-layer (if (> stride 0) stride (* ulw bpb)) ulh))
              (+ off (nvn-tex-3d-level-slice-off ulw ulh bpb 0 (nvn-tex-level-bd flags d ld) min-layer)))))))

(defun nvn-texture-builder-get-storage-alignment (b)
  (declare (type (unsigned-byte 64) b))
  (let ((flags (nr32 (+ b +texb-flags+)))
        (target (nr32 (+ b +texb-target+)))
        (fmt (nr32 (+ b +texb-format+))))
    (declare (type (unsigned-byte 32) flags target fmt))
    (cond ((= target +nvn-tex-target-buffer+)
           ;; UNVERIFIED: buffer texture alignment from ScarletNX nvn_tex.c (12-byte RGB32 -> 4, else bpb)
           (let ((bpb (nvn-tex-block-bytes fmt)))
             (declare (type (unsigned-byte 32) bpb))
             (if (= bpb 12) 4 (max 1 bpb))))
          ((/= (logand flags +nvn-tex-flag-sparse+) 0) #x10000)
          ((/= (logand flags +nvn-tex-flag-linear-rt+) 0) #x80)
          ((/= (logand flags +nvn-tex-flag-linear+) 0) #x20)
          (t #x200))))

(defun nvn-texture-builder-get-storage-size (b)
  (declare (type (unsigned-byte 64) b))
  (let* ((w0 (max 1 (nr32 (+ b +texb-width+))))
         (h0 (max 1 (nr32 (+ b +texb-height+))))
         (d0 (max 1 (nr32 (+ b +texb-depth+))))
         (target (nr32 (+ b +texb-target+)))
         (fmt (nr32 (+ b +texb-format+)))
         (flags (nr32 (+ b +texb-flags+)))
         (samples (max 1 (nr32 (+ b +texb-samples+))))
         (is-1d-arr (= target +nvn-tex-target-1d-array+))
         (is-3d (= target +nvn-tex-target-3d+))
         (is-ms (or (= target +nvn-tex-target-2d-ms+) (= target +nvn-tex-target-2d-ms-array+) (> samples 1)))
         (no-mips (or is-ms (= target +nvn-tex-target-rect+) (= target +nvn-tex-target-buffer+)))
         (sx (multiple-value-bind (x y) (nvn-tex-sample-xy target samples) (declare (ignore y)) x))
         (sy (multiple-value-bind (x y) (nvn-tex-sample-xy target samples) (declare (ignore x)) y))
         (w (* w0 sx))
         (h (* (if (or (= target +nvn-tex-target-1d+) is-1d-arr) 1 h0) sy))
         (layers (cond (is-3d 1)
                       (is-1d-arr h0)
                       ((= target +nvn-tex-target-cube+) 6)
                       (t d0)))
         (levels (if no-mips 1 (max 1 (min 15 (nr32 (+ b +texb-levels+))))))
         (bwh (nvn-tex-block-wh fmt))
         (bw (ldb (byte 8 0) bwh))
         (bhp (ldb (byte 8 8) bwh))
         (bpb (nvn-tex-block-bytes fmt))
         (uw (max 1 (floor (+ w bw -1) bw)))
         (uh (max 1 (floor (+ h bhp -1) bhp)))
         (linear (/= (logand flags (logior +nvn-tex-flag-linear+ +nvn-tex-flag-linear-rt+)) 0)))
    (declare (type (unsigned-byte 32) w0 h0 d0 target fmt flags samples sx sy w h layers levels bwh bw bhp bpb uw uh))
    (cond ((= target +nvn-tex-target-buffer+)
           ;; UNVERIFIED: buffer texture size from ScarletNX nvn_tex.c (1D texels * bpb)
           (* (max 1 (floor (+ w0 bw -1) bw)) bpb))
          (linear
           (let ((stride (if (> (nr32 (+ b +texb-stride+)) 0) (nr32 (+ b +texb-stride+)) (* uw bpb))))
             (declare (type (unsigned-byte 32) stride))
             (* stride uh (if is-3d d0 layers))))
          (t
           (let* ((pkg (logand (nr8 (+ b +texb-bits+)) +nvn-tex-block-h+))
                  (bh (if (> pkg 0) (- pkg 1) (nvn-tex-block-height-log2 uh)))
                  (layer-sz 0))
             (declare (type (unsigned-byte 32) pkg bh) (type (unsigned-byte 64) layer-sz))
             (dotimes (i levels)
               (let* ((lw (max 1 (ash w (- i))))
                      (lh (max 1 (ash h (- i))))
                      (ulw (max 1 (floor (+ lw bw -1) bw)))
                      (ulh (max 1 (floor (+ lh bhp -1) bhp)))
                      (ld (if is-3d (max 1 (ash d0 (- i))) 1))
                      (lbh (if is-3d 0 bh))
                      (lbd (if is-3d (nvn-tex-level-bd flags d0 ld) 0)))
                 (declare (type (unsigned-byte 32) lw lh ulw ulh ld lbh lbd))
                 (unless is-3d
                   (loop while (and (> lbh 0) (<= ulh (ash 8 (- lbh 1)))) do (setq lbh (- lbh 1))))
                 (setq layer-sz (+ layer-sz (mx-bl-size (* ulw bpb) ulh ld lbh lbd)))))
             (when (and (not is-3d) (> layers 1) (> levels 1))
               (let ((al (ash 512 (nvn-tex-bh (nr8 (+ b +texb-bits+)) uh))))
                 (declare (type (unsigned-byte 64) al))
                 (setq layer-sz (* (floor (+ layer-sz al -1) al) al))))
             (let* ((total (* layer-sz layers))
                    (mask (if (/= (logand flags +nvn-tex-flag-sparse+) 0) #xFFFF #x1FF)))
               (declare (type (unsigned-byte 64) total mask))
               (logand (+ total mask) (lognot mask))))))))

(defun nvn-texture-initialize (tex builder)
  (declare (type (unsigned-byte 64) tex builder))
  (let* ((pool (nr64 (+ builder +texb-pool+)))
         (off (nr64 (+ builder +texb-offset+)))
         (gpu (+ (nr64 (+ pool +mp-gpu+)) off))
         (mem (if (= (nr64 (+ pool +mp-memory+)) 0) 0 (+ (nr64 (+ pool +mp-memory+)) off)))
         (sz (nvn-texture-builder-get-storage-size builder)))
    (declare (type (unsigned-byte 64) pool off gpu mem sz))
    (nw32 (+ tex +tex-magic+) +nvn-magic-tex+)
    (nw32 (+ tex +tex-flags+) (nr32 (+ builder +texb-flags+)))
    (nw32 (+ tex +tex-target+) (nr32 (+ builder +texb-target+)))
    (nw32 (+ tex +tex-width+) (nr32 (+ builder +texb-width+)))
    (nw32 (+ tex +tex-height+) (nr32 (+ builder +texb-height+)))
    (nw32 (+ tex +tex-depth+) (nr32 (+ builder +texb-depth+)))
    (nw32 (+ tex +tex-levels+) (nr32 (+ builder +texb-levels+)))
    (nw32 (+ tex +tex-format+) (nr32 (+ builder +texb-format+)))
    (nw32 (+ tex +tex-samples+) (nr32 (+ builder +texb-samples+)))
    (nw32 (+ tex +tex-stride+) (nr32 (+ builder +texb-stride+)))
    (nw64 (+ tex +tex-gpu+) gpu)
    (nw64 (+ tex +tex-memory+) mem)
    (nw64 (+ tex +tex-size+) sz)
    (nw64 (+ tex +tex-pool+) pool)
    (nw16 (+ tex +tex-swizzle+) (nr16 (+ builder +texb-swizzle+)))
    (nw8 (+ tex +tex-bits+) (nr8 (+ builder +texb-bits+)))
    (nw64 (+ tex +tex-offset+) off)
    (nw64 (+ tex +tex-layout+) (nr64 (+ builder +texb-layout+)))
    ;; packaged texels in CPU memory, already in the texture's layout: copied as they are (texture.lisp)
    (nvn-texture-copy-packaged (nr64 (+ builder +texb-packaged+)) mem sz)
    1))

(defun nvn-texture-finalize (tex)
  (declare (type (unsigned-byte 64) tex))
  (nw32 (+ tex +tex-magic+) 0)
  nil)

(def-nvn-field-getters
  (nvn-texture-get-width           nr32 +tex-width+)
  (nvn-texture-get-height          nr32 +tex-height+)
  (nvn-texture-get-depth           nr32 +tex-depth+)
  (nvn-texture-get-format          nr32 +tex-format+)
  (nvn-texture-get-target          nr32 +tex-target+)
  (nvn-texture-get-storage-size    nr64 +tex-size+)
  (nvn-texture-get-texture-address nr64 +tex-gpu+))

;;; ---- NVNtexturePool & NVNsamplerPool -----------------------------------------------------------------------

(defun nvn-desc-pool-init (dp pool offset count)
  (declare (type (unsigned-byte 64) dp pool offset) (type (unsigned-byte 32) count))
  (if (> offset #xFFFFFFFF)
      0
      (progn
        (nw64 (+ dp +dpool-pool+) pool)
        (nw32 (+ dp +dpool-offset+) (wrap 32 offset))
        (nw32 (+ dp +dpool-count+) count)
        1)))

(defun nvn-texture-pool-initialize (tp pool offset count)
  (declare (type (unsigned-byte 64) tp pool offset) (type (unsigned-byte 32) count))
  (nvn-desc-pool-init tp pool offset count))

(defun nvn-texture-pool-finalize (tp)
  (declare (type (unsigned-byte 64) tp))
  (nw64 (+ tp +dpool-pool+) 0)
  (nw32 (+ tp +dpool-count+) 0)
  nil)

(defun nvn-sampler-pool-initialize (sp pool offset count)
  "the pool, with the driver's samplers 0 and 1 written in it (sampler.lisp)"
  (declare (type (unsigned-byte 64) sp pool offset) (type (unsigned-byte 32) count))
  (if (= (nvn-desc-pool-init sp pool offset count) 0)
      0
      (progn
        (nvn-sampler-pool-reserve sp)
        1)))

(defun nvn-sampler-pool-finalize (sp)
  (declare (type (unsigned-byte 64) sp))
  (nw64 (+ sp +dpool-pool+) 0)
  (nw32 (+ sp +dpool-count+) 0)
  nil)
