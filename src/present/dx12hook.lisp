;;;; dx12hook.lisp - what the shared replay layer asks of its host GPU, as Direct3D 12's calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; src/core/gfx/pairtab.lisp and src/core/gfx/replay.lisp name no host: they ask through the RH-* forms. Each host
;;;; defines them all, as macros, so a form costs what the call under it does (mirrors src/present/vkhook.lisp).

(in-package :present)

;;; ---- upload space helpers (mirrors tools/ctil/resolute/vulkan/guestput.h without C changes) ----

(defun present-dx12-texture (w h d layers levels format flags)
  "Create a DX12 texture translating Vulkan replay FLAGS (bit0=cube, bit1=3D, bit2=sRGB) to DX12 bits (bit1=3D, bit2=cube)."
  (declare (type u32 w h d layers levels format flags))
  (let ((dx-flags (logior (logand flags 2) (if (/= (logand flags 1) 0) 4 0))))
    (declare (type u32 dx-flags))
    (present-dx12-bump-image-gen (host-dx12p-texture w h d layers levels format dx-flags))))

(defun present-dx12-image-free (image)
  (declare (type u32 image))
  (unless (= image 0)
    (present-srvs-drop image)
    (present-dx12-free-raw-image image))
  nil)

(defun present-dx12-image-copy (src dst level layer w h)
  "Copy 2D slice SRC into DST at (LEVEL, LAYER) -> 1 ok, 0 when unsupported."
  (declare (type u32 src dst level layer w h))
  (if (and (/= src 0) (/= dst 0) (< level 256) (< layer 256))
      (host-dx12p-copy-image-mip dst (logior level (ash layer 8)) src w h)
      0))

(defun present-dx12-put-guest (at ea bytes swap)
  "Copy BYTES from guest EA into DX12 upload offset AT, reversing every full SWAP-byte chunk;
   any trailing (< SWAP) bytes are copied unswapped without reading past EA + BYTES."
  (declare (type u32 at ea bytes swap))
  (if (<= swap 1)
      (dotimes (i bytes)
        (host-dx12p-put8 (wrap 32 (+ at i)) (mem-read 8 (wrap 32 (+ ea i)) :be)))
      (let ((full (- bytes (mod bytes swap))))
        (declare (type u32 full))
        (dotimes (i full)
          (let* ((rem (mod i swap))
                 (src-off (+ (- i rem) (- swap 1 rem))))
            (host-dx12p-put8 (wrap 32 (+ at i)) (mem-read 8 (wrap 32 (+ ea src-off)) :be))))
        (do ((i full (+ i 1)))
            ((>= i bytes))
          (host-dx12p-put8 (wrap 32 (+ at i)) (mem-read 8 (wrap 32 (+ ea i)) :be)))))
  nil)

(defun present-dx12-put-guest-strided (at ea count stride bytes step swap)
  "Copy COUNT guest elements of BYTES (STRIDE apart from EA) into AT (STEP apart), byte-swapping per SWAP."
  (declare (type u32 at ea count stride bytes step swap))
  (when (or (= count 0)
            (> (the u64 (+ (* (the u64 (- count 1)) step) bytes)) #xFFFFFFFF)
            (> (the u64 (+ (the u64 ea) (* (the u64 (- count 1)) stride) bytes)) #x100000000))
    (return-from present-dx12-put-guest-strided nil))
  (dotimes (k count)
    (present-dx12-put-guest (wrap 32 (+ at (* k step))) (wrap 32 (+ ea (* k stride))) bytes swap))
  nil)

(defun present-dx12-put-constants (at words bytes)
  "Copy BYTES of little-endian u32 words from WORDS (1872 words, zero-filling past end) into DX12 upload offset AT."
  (declare (type u32 at bytes) (type (simple-array (unsigned-byte 32) (1872)) words))
  (let ((n (ash bytes -2)))
    (declare (type u32 n))
    (dotimes (i n)
      (host-dx12p-put32 (wrap 32 (+ at (* 4 i))) (if (< i 1872) (aref words i) 0))))
  nil)

(defun present-dx12-put-indices (at ea count wide restart restart-index)
  "Upload COUNT big-endian guest indices at EA (WIDE=1: u32, else u16) as u32 at AT -> the largest in
   the low word, the smallest in the high word (0 and 0 for none), all ones when they do not fit."
  (declare (type u32 at ea count wide restart restart-index))
  (let ((size (if (/= wide 0) 4 2))
        (largest 0) (smallest #xFFFFFFFF))
    (declare (type u32 size largest smallest))
    (when (or (> (* (the u64 count) 4) #xFFFFFFFF)
              (> (+ (the u64 ea) (* (the u64 count) size)) #x100000000))
      (return-from present-dx12-put-indices #xFFFFFFFFFFFFFFFF))
    (dotimes (k count (logior largest (ash (min largest smallest) 32)))
      (let* ((src (wrap 32 (+ ea (* k size))))
             (idx (if (/= wide 0) (mem-read 32 src :be) (mem-read 16 src :be))))
        (declare (type u32 src idx))
        (cond ((and (/= restart 0) (= idx restart-index)) (setq idx #xFFFFFFFF))
              ((/= idx #xFFFFFFFF) (setq largest (max largest idx) smallest (min smallest idx))))
        (host-dx12p-put32 (wrap 32 (+ at (* 4 k))) idx)))))

(defun present-dx12-put-quad-indices (at quads first)
  "Expand QUADS sequential quad-list quads from FIRST into 6*QUADS u32 triangle-list indices at AT -> 0 or -1."
  (declare (type u32 at quads first))
  (when (> (* (the u64 quads) 24) #xFFFFFFFF)
    (return-from present-dx12-put-quad-indices -1))
  (dotimes (i quads 0)
    (let ((b (wrap 32 (+ first (* i 4))))
          (o (wrap 32 (+ at (* i 24)))))
      (declare (type u32 b o))
      (host-dx12p-put32 o b)
      (host-dx12p-put32 (wrap 32 (+ o 4)) (wrap 32 (+ b 1)))
      (host-dx12p-put32 (wrap 32 (+ o 8)) (wrap 32 (+ b 2)))
      (host-dx12p-put32 (wrap 32 (+ o 12)) b)
      (host-dx12p-put32 (wrap 32 (+ o 16)) (wrap 32 (+ b 2)))
      (host-dx12p-put32 (wrap 32 (+ o 20)) (wrap 32 (+ b 3))))))

;;; ---- views, samplers, formats ----

(defun present-dx12-view-type (kind)
  "DX12 SRV view_type code (tools/ctil/resolute/dx12/present.c) for abstract gfx texture-kind KIND."
  (declare (type u8 kind))
  (cond ((gfx-texture-3d-p kind) 1)
        ((gfx-texture-cube-p kind) 2)
        ((gfx-texture-d2-array-p kind) 4)
        ((gfx-texture-cube-array-p kind) 5)
        (t 0)))

(defun present-dx12-view-make (image format view-type swizzle aspect levels layers)
  "Create a DX12 SRV for IMAGE translating packed abstract SWIZZLE and ASPECT (0=color, 1=depth, 2=stencil)."
  (declare (type u32 image format view-type swizzle aspect levels layers) (ignore layers))
  (let* ((sf (if (= aspect 2) (present-stencil-srv-format format) 0))
         (vf (if (/= sf 0) sf format))
         (mapping (dx12-shader-component-mapping
                   (ldb (byte 8 0) swizzle) (ldb (byte 8 8) swizzle)
                   (ldb (byte 8 16) swizzle) (ldb (byte 8 24) swizzle))))
    (declare (type u32 sf vf mapping))
    (host-dx12p-srv-make image vf view-type mapping levels)))

(defun present-dx12-sampler-make (p g u)
  "Create a DX12 sampler handle from core:gfx state G's sampler U -> id or 0."
  (declare (type present p) (type gfx g) (type u8 u))
  (let* ((ar (pr-arena p))
         (desc (dx12-alloc ar "Dx12SamplerDesc")))
    (declare (type u64 desc))
    (when (/= (dx12a-overflow ar) 0)
      (dx12a-reset ar)
      (return-from present-dx12-sampler-make 0))
    (dx12-fill-sampler-desc ar desc g u 0)
    (prog1 (host-dx12p-sampler-make desc)
      (dx12a-reset ar))))

(defun present-dx12-surface-format (code)
  "DXGI format of surface format CODE (color or depth), 0 for none."
  (declare (type u32 code))
  (let ((c (dx12-format-of code :color)))
    (if (/= c 0) c (dx12-format-of code :depth))))

(defun present-dx12-rtt-view-format (surface-format code)
  "Compatible DXGI view format when sampling colour render target SURFACE-FORMAT as guest format CODE."
  (declare (type u32 surface-format code))
  (declare (ignore code))
  surface-format)

(defmacro present-dx12-repack-be (use code el-src el-dst hbytes)
  "Repack one big-endian guest element of CODE for USE (:texture/:shadow/:color/:vertex) from EL-SRC to EL-DST."
  (let ((sv (gensym "SRC")) (dv (gensym "DST")) (hv (gensym "HB")))
    `(let ((,sv ,el-src) (,dv ,el-dst) (,hv ,hbytes))
       (declare (type u32 ,sv ,dv ,hv) (ignorable ,sv ,dv ,hv))
       (macrolet ((rd (bytes off)
                    (if (= bytes 3)
                        `(logior (ash (mem-read 16 (wrap 32 (+ ,',sv ,off)) :be) 8)
                                 (mem-read 8 (wrap 32 (+ ,',sv ,off 2)) :be))
                        `(mem-read ,(* bytes 8) (wrap 32 (+ ,',sv ,off)) :be)))
                  (wr (bytes off val)
                    (if (= bytes 8)
                        `(let ((v64 ,val))
                           (declare (type u64 v64))
                           (when (<= (+ ,off 4) ,',hv)
                             (host-dx12p-put32 (wrap 32 (+ ,',dv ,off)) (ldb (byte 32 0) v64)))
                           (when (<= (+ ,off 8) ,',hv)
                             (host-dx12p-put32 (wrap 32 (+ ,',dv ,off 4)) (ldb (byte 32 32) v64))))
                        `(when (<= (+ ,off ,bytes) ,',hv)
                           (,(ecase bytes (1 'host-dx12p-put8) (2 'host-dx12p-put16) (4 'host-dx12p-put32))
                            (wrap 32 (+ ,',dv ,off)) ,val)))))
         (dx12-repack ,code ,use rd wr)))))

(defun present-dx12-convert-be (use code src dst n gbytes hbytes)
  "Convert N big-endian elements/blocks of CODE for USE from guest SRC into DX12 upload offset DST."
  (declare (type u8 use) (type u32 code src dst n gbytes hbytes))
  (let ((xfm (case use
               (0 (dx12-format-transform code :texture))
               (1 (dx12-format-transform code :shadow))
               (2 (dx12-format-transform code :color))
               (otherwise (dx12-format-transform code :vertex)))))
    (declare (type u32 xfm))
    (cond ((= xfm 1)
           (dotimes (i n)
             (let ((el-src (wrap 32 (+ src (* i gbytes))))
                   (el-dst (wrap 32 (+ dst (* i hbytes)))))
               (declare (type u32 el-src el-dst))
               (case use
                 (0 (present-dx12-repack-be :texture code el-src el-dst hbytes))
                 (1 (present-dx12-repack-be :shadow code el-src el-dst hbytes))
                 (2 (present-dx12-repack-be :color code el-src el-dst hbytes))
                 (otherwise (present-dx12-repack-be :vertex code el-src el-dst hbytes))))))
          ((= gbytes hbytes)
           (present-dx12-put-guest dst src (wrap 32 (* n gbytes)) xfm))
          (t
           (let ((copy (min gbytes hbytes)))
             (declare (type u32 copy))
             (dotimes (i n)
               (let ((s (wrap 32 (+ src (* i gbytes))))
                     (d (wrap 32 (+ dst (* i hbytes)))))
                 (declare (type u32 s d))
                 (present-dx12-put-guest d s copy xfm)
                 (do ((b copy (+ b 1)))
                     ((>= b hbytes))
                   (host-dx12p-put8 (wrap 32 (+ d b)) 0))))))))
  nil)

;;; ---- the upload space ----

(defmacro rh-put32 (at v) `(host-dx12p-put32 ,at ,v))
(defmacro rh-put-guest (at ea bytes swap) `(present-dx12-put-guest ,at ,ea ,bytes ,swap))
(defmacro rh-put-guest-strided (at ea count stride bytes step swap)
  `(present-dx12-put-guest-strided ,at ,ea ,count ,stride ,bytes ,step ,swap))
(defmacro rh-put-constants (at words bytes) `(present-dx12-put-constants ,at ,words ,bytes))
(defmacro rh-put-indices (at ea count wide restart restart-index)
  "the guest's COUNT indices as u32 at AT -> the largest, the smallest in the high word; all ones when they do not fit"
  `(present-dx12-put-indices ,at ,ea ,count ,wide ,restart ,restart-index))
(defmacro rh-put-quad-indices (at quads first) `(present-dx12-put-quad-indices ,at ,quads ,first))

;;; ---- images, views, samplers, modules ----

(defmacro rh-texture (w h d layers levels format flags)
  `(present-dx12-texture ,w ,h ,d ,layers ,levels ,format ,flags))
(defmacro rh-texture-copy (image level layer w h d at)
  `(host-dx12p-texture-copy ,image ,level ,layer ,w ,h ,d ,at))
(defmacro rh-texture-copy-box (image level layer x y z w h d at)
  `(host-dx12p-texture-copy-box ,image ,level ,layer ,x ,y ,z ,w ,h ,d ,at 0))
(defmacro rh-image-use (image use) `(host-dx12p-image-use ,image ,use))
(defmacro rh-image-free (image) `(present-dx12-image-free ,image))
(defmacro rh-sampled-image (p g image self)
  "make target IMAGE readable by a draw of G, SELF when the draw renders to it -> the image to read"
  (declare (ignore g self))
  (let ((pv (gensym "P")) (iv (gensym "IMG")))
    `(let ((,pv ,p) (,iv ,image))
       (declare (type u32 ,iv))
       (present-target-touch-image ,pv ,iv)
       (rtcache-touch ,iv)
       (host-dx12p-image-use ,iv 1)
       ,iv)))
(defmacro rh-image-gen (image)
  "how often IMAGE's number was given to a new image"
  `(present-dx12-image-gen ,image))
(defmacro rh-image-copy (src dst level layer w h)
  `(present-dx12-image-copy ,src ,dst ,level ,layer ,w ,h))
(defmacro rh-view-cap ()
  "Max live SRVs held by pair-cache so pair-cache + *present-units* stay within DX12P_MAX_SRV_VIEWS (2048)."
  (max 64 (- 2048 (build-value :present-views 64))))
(defmacro rh-view-make (p image format view-type swizzle aspect levels layers &optional (storage 0))
  (declare (ignore p storage))
  `(present-dx12-view-make ,image ,format ,view-type ,swizzle ,aspect ,levels ,layers))
(defmacro rh-view-free (p view)
  (declare (ignore p))
  `(host-dx12p-srv-free (wrap 32 ,view)))
(defmacro rh-sampler-make (p g u) `(present-dx12-sampler-make ,p ,g ,u))
(defmacro rh-sampler-free (p sampler)
  (declare (ignore p))
  `(host-dx12p-sampler-free (wrap 32 ,sampler)))
(defmacro rh-module-free (device module)
  (declare (ignore device))
  `(host-dx12p-shader-free ,module))
(defmacro rh-pipeline-free (p pipeline)
  (declare (ignore p))
  `(host-dx12-release ,pipeline))

(defmacro rh-layout (use)
  "how a draw reads a texture for USE: :SAMPLED, :DEPTH (a depth target), :SELF (the target it draws to)"
  (ecase use
    (:sampled 1)
    (:depth 2)
    (:self 3)))
(defmacro rh-view-type (kind) `(present-dx12-view-type ,kind))
(defmacro rh-view-2d () 0)
(defmacro rh-view-cube () 2)
(defmacro rh-aspect (depth stencil)
  `(cond ((/= ,stencil 0) 2)
         ((/= ,depth 0) 1)
         (t 0)))

;;; ---- formats: a guest format's plan on this host (src/lib/texfmt) ----

(defmacro rh-format-of (code use) `(dx12-format-of ,code ,use))
(defmacro rh-format-transform (code use) `(dx12-format-transform ,code ,use))
(defmacro rh-format-host-bytes (code use) `(dx12-format-host-bytes ,code ,use))
(defmacro rh-texture-channel (code c) `(dx12-texture-channel ,code ,c))
(defmacro rh-srgb-format (format)
  "0 while host_dx12p_texture creates non-typeless colour resources so shaders decode sRGB cleanly."
  `(progn ,format 0))
(defmacro rh-depth-format-p (format) `(dx12-depth-format-p ,format))
(defmacro rh-surface-format (code) `(present-dx12-surface-format ,code))
(defmacro rh-rtt-view-format (surface-format code) `(present-dx12-rtt-view-format ,surface-format ,code))
(defmacro rh-dummy-depth-format () `(dx12-value "DXGI_FORMAT_D16_UNORM"))
(defmacro rh-rgba8-format () `(dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM"))
(defmacro rh-vec4-vertex-format () `(dx12-value "DXGI_FORMAT_R32G32B32A32_FLOAT"))
(defmacro rh-convert-be (use code src dst n gbytes hbytes)
  (let ((u (ecase use (:texture 0) (:shadow 1) (:color 2) (:vertex 3))))
    `(present-dx12-convert-be ,u ,code ,src ,dst ,n ,gbytes ,hbytes)))

;;; ---- a block format the device lacks (DX12 decodes via CPU in present-dx12gfx-decode-texel) ----

(defmacro rh-decode-kind (code)
  "the decoder of CODE, 0 when the device samples it"
  `(present-dx12gfx-tex-decode-kind ,code))
(defmacro rh-decode-format (code) `(dx12-decode-format-of ,code :texture))
(defmacro rh-decode-bytes (code) `(dx12-decode-host-bytes ,code :texture))
(defmacro rh-decode-slice-bytes (kind out-bpp w h)
  (declare (ignore kind))
  `(* (the (unsigned-byte 64) ,w) ,h ,out-bpp))
(defmacro rh-decode-astc-p (kind) `(= ,kind +texdec-astc+))
(defmacro rh-decode-reserve (p src-bytes out-bytes)
  (declare (ignore p src-bytes out-bytes))
  #xFFFFFFFF)
(defmacro rh-decode-dst () 0)
(defmacro rh-decode-slices (&rest args)
  (declare (ignore args))
  0)

;;; ---- clip space, the context ----

(defmacro rh-clip-y (y) "a clip-space Y scale or offset, given for Y down, negated for D3D12's Y-up clip space" `(- ,y))
(defmacro rh-ctx () "the replay state, a REPLAY" `*dx12gfx*)
