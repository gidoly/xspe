;; nvntex.lisp - the texture builder, texture, texture view and texture pool calls (src/sys/nx/nvn/texture.lisp).
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The values to check by hand:
;;  - each builder getter gives back what its setter stored; SetSize1D makes height and depth 1; a swizzle that
;;    was never set reads R G B A (2 3 4 5); STENCIL mode reads 1; a packaged layout of #x0002 reads 2, true;
;;  - the storage class is #x100 with the GMMU kind: RGBA8 block linear #xFE, pitch 0, DEPTH24 #x46 and
;;    COMPRESSIBLE DEPTH24 at 4 samples #x53; the raw class 2 (color), 1 (pitch), 4 (Z24);
;;  - the ZCull area of a 64x32 DEPTH24: two 32x32 tiles, #x20 each, and #xE0: #x120; of RGBA8: 0;
;;  - a sparse 1024x1024 RGBA8 with 11 levels: tiles of 128x128x1, levels 1024 to 128 are whole tiles: 4;
;;  - a view of level 1 of a 64x32 RGBA8 (block height 2: 4 GOBs): level 0 is 256 bytes by 32 rows, #x2000;
;;  - the header of a 64x32 RGBA8 at GPU #x10000200, 3 levels, swizzle B G R 1: word 0 #x7FA32912 is #x12912
;;    (RGBA8's components) with x B (4) y G (3) z R (2) w ONE float (7); word 2 #x00600000 (block linear),
;;    word 3 #x20070010 (block height 2, max level 2), word 4 #xE880003F (border, 2D, width 63), word 5
;;    #x8000001F (normalized, height 31), word 6 #x03000000 (spreads), word 7 #x20 (levels 0 to 2);
;;  - through a view (format R8, levels 1 and 1): word 0 #x7402491D, R8's #x1D components with B and G as R8's
;;    zeros, R as R; word 7 the view's levels 1 to 1 (#x11);
;;  - a 16x16 cube map: type CUBEMAP (3) and depth 1, block height 1; as an image: 2D_ARRAY (5), depth 6, word 2's
;;    bit 24;
;;  - a texture registered outside the pool writes nothing; no texture an empty header;
;;  - texels written through WriteTexels read back the same, and land at the block linear offsets;
;;  - every name of the group resolves (none gives 0).
(in-package :sys.nx.nvn)

(host-wmem-reserve 39)

(defconstant +b+ #x1000010000)      ; the texture builder
(defconstant +tx+ #x1000011000)     ; the texture
(defconstant +v+ #x1000012000)      ; a view
(defconstant +v2+ #x1000012100)     ; another view
(defconstant +tp+ #x1000013000)     ; the texture pool
(defconstant +mpb+ #x1000014000)    ; the memory pool builder
(defconstant +mp+ #x1000015000)     ; the memory pool
(defconstant +o+ #x1000020000)      ; the outputs, 16 bytes apart
(defconstant +str+ #x1000030000)    ; the names to look up
(defconstant +buf+ #x1000040000)    ; texels in
(defconstant +buf2+ #x1000041000)   ; texels out
(defconstant +mem+ #x1000100000)    ; the pool's storage, 64 KiB

(defun o (i) (+ +o+ (* i 16)))
(defun clear-out () (dotimes (i 8) (nw64 (o i) #xAAAAAAAAAAAAAAAA)))
(defun show (what &rest vs) (format t "~A:~{ ~X~}~%" what vs))
(defun put-name (a text)
  (loop for c across text for k from 0 do (nw8 (+ a k) (char-code c)))
  (nw8 (+ a (length text)) 0)
  a)
(hook-install)
(defun lookup (name) (nvn-device-get-proc-address 0 (put-name +str+ name)))
(defun trap (name &rest args)
  "call the stub that NAME's lookup gave, with ARGS in X0.., from 0x400000 -> X0"
  (let ((cpu (make-a64)) (stub (lookup name)))
    (loop for a in args for i from 0 do (setf (aref (a64-x cpu) i) (wrap 64 a)))
    (setf (aref (a64-x cpu) 30) #x400000)
    (hook-trap cpu (ldb (byte 16 5) (nr32 stub)))
    (aref (a64-x cpu) 0)))
(defun words (a n) (loop for i below n collect (nr32 (+ a (* 4 i)))))

;;; ---- the memory pool the texture and the pool live in -----------------------------------------------------

(nvn-memory-pool-builder-set-defaults +mpb+)
(nvn-memory-pool-builder-set-storage +mpb+ +mem+ #x10000)
(nvn-memory-pool-initialize +mp+ +mpb+)
(show "pool: GPU address" (nvn-memory-pool-get-buffer-address +mp+))

;;; ---- the texture builder ----------------------------------------------------------------------------------

(nw64 +b+ #xD0)
(trap "nvnTextureBuilderSetDefaults" +b+)
(show "builder defaults: device kept, target, w h d, levels, swizzle (R G B A), ds mode"
      (trap "nvnTextureBuilderGetDevice" +b+) (trap "nvnTextureBuilderGetTarget" +b+)
      (trap "nvnTextureBuilderGetWidth" +b+) (trap "nvnTextureBuilderGetHeight" +b+)
      (trap "nvnTextureBuilderGetDepth" +b+) (trap "nvnTextureBuilderGetLevels" +b+)
      (progn (clear-out) (trap "nvnTextureBuilderGetSwizzle" +b+ (o 0) (o 1) (o 2) (o 3))
             (logior (nr8 (o 0)) (ash (nr8 (o 1)) 4) (ash (nr8 (o 2)) 8) (ash (nr8 (o 3)) 12)))
      (trap "nvnTextureBuilderGetDepthStencilMode" +b+))
(trap "nvnTextureBuilderSetSize3D" +b+ 7 8 9)
(trap "nvnTextureBuilderSetSize1D" +b+ 300)
(show "SetSize1D 300 after 7 8 9: w h d" (trap "nvnTextureBuilderGetWidth" +b+)
      (trap "nvnTextureBuilderGetHeight" +b+) (trap "nvnTextureBuilderGetDepth" +b+))
(trap "nvnTextureBuilderSetSize2D" +b+ 64 32)
(trap "nvnTextureBuilderSetFormat" +b+ #x25)
(trap "nvnTextureBuilderSetLevels" +b+ 3)
(trap "nvnTextureBuilderSetFlags" +b+ #x4)
(trap "nvnTextureBuilderSetSamples" +b+ 1)
(trap "nvnTextureBuilderSetStride" +b+ #x140)
(trap "nvnTextureBuilderSetSwizzle" +b+ 4 3 2 1)
(trap "nvnTextureBuilderSetGLTextureName" +b+ 77)
(trap "nvnTextureBuilderSetStorage" +b+ +mp+ #x200)
(show "builder: format, levels, flags, samples, stride, GL name, pool is +mp+, offset"
      (trap "nvnTextureBuilderGetFormat" +b+) (trap "nvnTextureBuilderGetLevels" +b+)
      (trap "nvnTextureBuilderGetFlags" +b+) (trap "nvnTextureBuilderGetSamples" +b+)
      (trap "nvnTextureBuilderGetStride" +b+) (trap "nvnTextureBuilderGetGLTextureName" +b+)
      (if (= (trap "nvnTextureBuilderGetMemoryPool" +b+) +mp+) 1 0) (trap "nvnTextureBuilderGetMemoryOffset" +b+))
(clear-out)
(trap "nvnTextureBuilderGetSwizzle" +b+ (o 0) (o 1) (o 2) (o 3))
(show "builder swizzle B G R ONE (4 3 2 1), 4 bytes each" (nr64 (o 0)) (nr64 (o 1)) (nr64 (o 2)) (nr64 (o 3)))
(trap "nvnTextureBuilderSetDepthStencilMode" +b+ 1)
(show "ds mode STENCIL, then DEPTH" (trap "nvnTextureBuilderGetDepthStencilMode" +b+)
      (progn (trap "nvnTextureBuilderSetDepthStencilMode" +b+ 0) (trap "nvnTextureBuilderGetDepthStencilMode" +b+)))
(clear-out)
(show "packaged layout: none (false, 0)" (trap "nvnTextureBuilderGetPackagedTextureLayout" +b+ (o 0)) (nr64 (o 0)))
(nw64 (o 1) #x0000000000F00002)
(trap "nvnTextureBuilderSetPackagedTextureLayout" +b+ (o 1))
(clear-out)
(show "packaged layout #xF00002: true, 12 bits (2)" (trap "nvnTextureBuilderGetPackagedTextureLayout" +b+ (o 0))
      (nr64 (o 0)))
(trap "nvnTextureBuilderSetPackagedTextureLayout" +b+ 0)
(trap "nvnTextureBuilderSetPackagedTextureData" +b+ #x1234)
(show "packaged data, then layout none" (trap "nvnTextureBuilderGetPackagedTextureData" +b+)
      (trap "nvnTextureBuilderGetPackagedTextureLayout" +b+ (o 0)))
(trap "nvnTextureBuilderSetPackagedTextureData" +b+ 0)
(trap "nvnTextureBuilderSetFlags" +b+ 0)
(trap "nvnTextureBuilderSetStride" +b+ 0)
(show "RGBA8 64x32: storage class, raw class, ZCull, storage size"
      (trap "nvnTextureBuilderGetStorageClass" +b+) (trap "nvnTextureBuilderGetRawStorageClass" +b+)
      (trap "nvnTextureBuilderGetZCullStorageSize" +b+) (trap "nvnTextureBuilderGetStorageSize" +b+))
(trap "nvnTextureBuilderSetFlags" +b+ #x10)
(show "pitch: storage class, raw class" (trap "nvnTextureBuilderGetStorageClass" +b+)
      (trap "nvnTextureBuilderGetRawStorageClass" +b+))
(trap "nvnTextureBuilderSetFlags" +b+ 0)
(trap "nvnTextureBuilderSetFormat" +b+ #x33)
(show "DEPTH24: storage class, raw class, ZCull" (trap "nvnTextureBuilderGetStorageClass" +b+)
      (trap "nvnTextureBuilderGetRawStorageClass" +b+) (trap "nvnTextureBuilderGetZCullStorageSize" +b+))
(trap "nvnTextureBuilderSetFlags" +b+ #x8)
(trap "nvnTextureBuilderSetSamples" +b+ 4)
(show "COMPRESSIBLE DEPTH24 at 4 samples: storage class" (trap "nvnTextureBuilderGetStorageClass" +b+))
(trap "nvnTextureBuilderSetSamples" +b+ 0)
(trap "nvnTextureBuilderSetFormat" +b+ #x25)
(trap "nvnTextureBuilderSetFlags" +b+ #x20)
(trap "nvnTextureBuilderSetSize2D" +b+ 1024 1024)
(trap "nvnTextureBuilderSetLevels" +b+ 11)
(trap "nvnTextureBuilderGetSparseTileLayout" +b+ (o 0))
(show "sparse 1024x1024 RGBA8: levels, tile w h d" (nr32 (o 0)) (nr32 (+ (o 0) 4)) (nr32 (+ (o 0) 8))
      (nr32 (+ (o 0) 12)))
(trap "nvnTextureBuilderSetFlags" +b+ 0)
(trap "nvnTextureBuilderGetSparseTileLayout" +b+ (o 0))
(show "not sparse: four 0s" (nr32 (o 0)) (nr32 (+ (o 0) 4)) (nr32 (+ (o 0) 8)) (nr32 (+ (o 0) 12)))
(trap "nvnTextureBuilderSetSize2D" +b+ 64 32)
(trap "nvnTextureBuilderSetLevels" +b+ 3)

;;; ---- the texture view -------------------------------------------------------------------------------------

(trap "nvnTextureViewSetDefaults" +v+)
(clear-out)
(show "view defaults: levels, layers, format, target, swizzle, ds mode (each false)"
      (trap "nvnTextureViewGetLevels" +v+ (o 0) (o 1)) (trap "nvnTextureViewGetLayers" +v+ (o 0) (o 1))
      (trap "nvnTextureViewGetFormat" +v+ (o 0)) (trap "nvnTextureViewGetTarget" +v+ (o 0))
      (trap "nvnTextureViewGetSwizzle" +v+ (o 0) (o 1) (o 2) (o 3)) (trap "nvnTextureViewGetDepthStencilMode" +v+ (o 0)))
(trap "nvnTextureViewSetLevels" +v+ 1 1)
(trap "nvnTextureViewSetLayers" +v+ 0 1)
(trap "nvnTextureViewSetFormat" +v+ #x01)
(trap "nvnTextureViewSetTarget" +v+ 1)
(trap "nvnTextureViewSetSwizzle" +v+ 2 2 2 1)
(trap "nvnTextureViewSetDepthStencilMode" +v+ 1)
(clear-out)
(show "view: levels 1 1, layers 0 1, format 1, target 1, swizzle 2 2 2 1, ds 1, each true"
      (trap "nvnTextureViewGetLevels" +v+ (o 0) (o 1)) (nr32 (o 0)) (nr32 (o 1))
      (trap "nvnTextureViewGetLayers" +v+ (o 2) (o 3)) (nr32 (o 2)) (nr32 (o 3))
      (trap "nvnTextureViewGetFormat" +v+ (o 4)) (nr32 (o 4)) (trap "nvnTextureViewGetTarget" +v+ (o 5)) (nr32 (o 5))
      (trap "nvnTextureViewGetSwizzle" +v+ (o 0) (o 1) (o 2) (o 3)) (nr32 (o 0)) (nr32 (o 1)) (nr32 (o 2)) (nr32 (o 3))
      (trap "nvnTextureViewGetDepthStencilMode" +v+ (o 6)) (nr32 (o 6)))
(trap "nvnTextureViewSetDefaults" +v2+)
(show "compare: a view with itself, with defaults, defaults with defaults" (trap "nvnTextureViewCompare" +v+ +v+)
      (trap "nvnTextureViewCompare" +v+ +v2+) (progn (trap "nvnTextureViewSetDefaults" +v+)
                                                   (trap "nvnTextureViewCompare" +v+ +v2+)))
(trap "nvnTextureViewSetLevels" +v+ 1 1)
(show "view of level 1 of 64x32 RGBA8: offset (builder)" (trap "nvnTextureBuilderGetViewOffset" +b+ +v+)
      (trap "nvnTextureBuilderGetViewOffset" +b+ 0))

;;; ---- the texture ------------------------------------------------------------------------------------------

(trap "nvnTextureBuilderSetFlags" +b+ #x4)
(trap "nvnTextureInitialize" +tx+ +b+)
(show "texture: flags, levels, samples, stride, pool is +mp+, offset, view offset, GPU address"
      (trap "nvnTextureGetFlags" +tx+) (trap "nvnTextureGetLevels" +tx+) (trap "nvnTextureGetSamples" +tx+)
      (trap "nvnTextureGetStride" +tx+) (if (= (trap "nvnTextureGetMemoryPool" +tx+) +mp+) 1 0)
      (trap "nvnTextureGetMemoryOffset" +tx+) (trap "nvnTextureGetViewOffset" +tx+ +v+)
      (trap "nvnTextureGetTextureAddress" +tx+))
(clear-out)
(trap "nvnTextureGetSwizzle" +tx+ (o 0) (o 1) (o 2) (o 3))
(show "texture: swizzle, ds mode, storage class, raw class, ZCull" (nr32 (o 0)) (nr32 (o 1)) (nr32 (o 2))
      (nr32 (o 3)) (trap "nvnTextureGetDepthStencilMode" +tx+) (trap "nvnTextureGetStorageClass" +tx+)
      (trap "nvnTextureGetRawStorageClass" +tx+) (trap "nvnTextureGetZCullStorageSize" +tx+))
(trap "nvnTextureGetSparseTileLayout" +tx+ (o 0))
(show "texture: sparse layout (none)" (nr64 (o 0)) (nr64 (+ (o 0) 8)))
(show "compare: itself, with a texture of another width" (trap "nvnTextureCompare" +tx+ +tx+)
      (progn (trap "nvnTextureBuilderSetWidth" +b+ 65) (trap "nvnTextureInitialize" (+ +tx+ #x100) +b+)
             (trap "nvnTextureCompare" +tx+ (+ +tx+ #x100))))
(trap "nvnTextureBuilderSetWidth" +b+ 64)
(trap "nvnTextureGetNvRmSurfaceNVX" +tx+ 0 (o 0))
(show "NvRm surface: w h, color, layout, pitch, handle, offset, kind, block height, flags, size"
      (nr32 (o 0)) (nr32 (+ (o 0) 4)) (nr64 (+ (o 0) 8)) (nr32 (+ (o 0) #x10)) (nr32 (+ (o 0) #x14))
      (nr32 (+ (o 0) #x18)) (nr32 (+ (o 0) #x1C)) (nr32 (+ (o 0) #x20)) (nr32 (+ (o 0) #x24))
      (nr64 (+ (o 0) #x30)) (nr64 (+ (o 0) #x38)))
;; NvRm surface handle caching, pool finalize drop, *nv-d* preservation, and versioned NvColorFormat columns
(let ((h1 (nr32 (+ (o 0) #x18)))
      (mp2 (+ +mp+ #x200))
      (tx2 (+ +tx+ #x400)))
  (dotimes (i 32) (setf (aref os.horizon.service::*nv-d* i) #xA5))
  (trap "nvnTextureGetNvRmSurfaceNVX" +tx+ 0 (o 0))
  (let ((h1-again (nr32 (+ (o 0) #x18))))
    (nvn-memory-pool-builder-set-defaults +mpb+)
    (nvn-memory-pool-builder-set-storage +mpb+ +mem+ #x10000)
    (nvn-memory-pool-initialize mp2 +mpb+)
    (let ((init-h (nr32 (+ mp2 +mp-nvmap+))))
      (trap "nvnTextureBuilderSetStorage" +b+ mp2 #x200)
      (trap "nvnTextureInitialize" tx2 +b+)
      (trap "nvnTextureGetNvRmSurfaceNVX" tx2 0 (o 0))
      (let ((h2 (nr32 (+ (o 0) #x18))))
        (trap "nvnTextureGetNvRmSurfaceNVX" tx2 0 (o 0))
        (let ((h2-again (nr32 (+ (o 0) #x18)))
              (live-before (if (os.horizon.service::nvh-live-p h2) 1 0)))
          (nvn-memory-pool-finalize mp2)
          (let ((cleared-h (nr32 (+ mp2 +mp-nvmap+)))
                (live-after (if (os.horizon.service::nvh-live-p h2) 1 0))
                (nvd-ok (if (loop for i below 32 always (= (aref os.horizon.service::*nv-d* i) #xA5)) 1 0)))
            (show "NvRm nvmap: cached, init=0, h2==h2', live 1->0, cleared=0, *nv-d* intact"
                  (if (= h1 h1-again) 1 0) init-h (if (and (/= h2 0) (= h2 h2-again)) 1 0)
                  live-before live-after cleared-h nvd-ok))))))
  (trap "nvnTextureBuilderSetStorage" +b+ +mp+ #x200))
(let ((saved-mask *nvn-driver-ver-mask*)
      (saved-maj (aref *nvn-driver-ver* 0))
      (saved-min (aref *nvn-driver-ver* 1)))
  (flet ((col-for (maj min fmt)
           (setq *nvn-driver-ver-mask* 3)
           (setf (aref *nvn-driver-ver* 0) maj (aref *nvn-driver-ver* 1) min)
           (nw32 (+ +tx+ +tex-format+) fmt)
           (trap "nvnTextureGetNvRmSurfaceNVX" +tx+ 0 (o 0))
           (nr64 (+ (o 0) 8))))
    (show "NvRm NvColorFormat 53.312 (R8 RGBA8 BGRA8)"
          (col-for 53 312 #x01) (col-for 53 312 #x25) (col-for 53 312 #x9A))
    (show "NvRm NvColorFormat 55.12 (R8 RGBA8 BGRA8)"
          (col-for 55 12 #x01) (col-for 55 12 #x25) (col-for 55 12 #x9A))
    (show "NvRm NvColorFormat 55.15 (R8 RGBA8 BGRA8)"
          (col-for 55 15 #x01) (col-for 55 15 #x25) (col-for 55 15 #x9A)))
  (nw32 (+ +tx+ +tex-format+) #x25)
  (setq *nvn-driver-ver-mask* saved-mask)
  (setf (aref *nvn-driver-ver* 0) saved-maj (aref *nvn-driver-ver* 1) saved-min))

;;; ---- texels -----------------------------------------------------------------------------------------------

(dotimes (i 64) (nw8 (+ +buf+ i) (+ i 1)))
(nw32 (o 0) 3) (nw32 (+ (o 0) 4) 9) (nw32 (+ (o 0) 8) 0)
(nw32 (+ (o 0) 12) 4) (nw32 (+ (o 0) 16) 2) (nw32 (+ (o 0) 20) 1)
(trap "nvnTextureWriteTexels" +tx+ 0 (o 0) +buf+)
(trap "nvnTextureReadTexels" +tx+ 0 (o 0) +buf2+)
(show "texels: 4x2 RGBA8 at (3, 9) read back the same; texel (3, 9) and (4, 9) in the layout"
      (if (loop for i below 32 always (= (nr8 (+ +buf+ i)) (nr8 (+ +buf2+ i)))) 1 0)
      (nr32 (+ +mem+ #x200 (mx-bl-offset 12 9 0 256 32 2 0)))
      (nr32 (+ +mem+ #x200 (mx-bl-offset 16 9 0 256 32 2 0))))
(trap "nvnTextureReadTexelsStrided" +tx+ 0 (o 0) +buf2+ 32 0)
(show "strided read, rows 32 bytes apart: row 1 starts with" (nr32 (+ +buf2+ 32)) (nr32 (+ +buf+ 16)))
(trap "nvnTextureFlushTexels" +tx+ 0 (o 0))
(trap "nvnTextureInvalidateTexels" +tx+ 0 (o 0))
(nw32 (+ +buf2+ 40) #x5A5A5A5A)
(trap "nvnTextureReadTexelsStrided" +tx+ 0 (o 0) +buf2+ #xFFFFFFFFFFFFFFE0 0)
(trap "nvnTextureWriteTexelsStrided" +tx+ 0 (o 0) +buf2+ 32 #xFFFFFFFFFFFFFFE0)
(show "negative strided read/write guarded cleanly" (nr32 (+ +buf2+ 40)))

;;; ---- the texture pool -------------------------------------------------------------------------------------

(nvn-texture-pool-initialize +tp+ +mp+ #x1000 4)
(show "pool: memory pool is +mp+, offset, size" (if (= (trap "nvnTexturePoolGetMemoryPool" +tp+) +mp+) 1 0)
      (trap "nvnTexturePoolGetMemoryOffset" +tp+) (trap "nvnTexturePoolGetSize" +tp+))
(trap "nvnTexturePoolRegisterTexture" +tp+ 1 +tx+ 0)
(apply #'show "header 1: the whole texture" (words (+ +mem+ #x1020) 8))
(trap "nvnTextureViewSetDefaults" +v+)
(trap "nvnTextureViewSetFormat" +v+ #x01)
(trap "nvnTextureViewSetLevels" +v+ 1 1)
(trap "nvnTexturePoolRegisterTexture" +tp+ 2 +tx+ +v+)
(apply #'show "header 2: through a view of format R8, level 1" (words (+ +mem+ #x1040) 8))
(trap "nvnTexturePoolRegisterTexture" +tp+ 2 0 0)
(apply #'show "header 2: no texture" (words (+ +mem+ #x1040) 8))
(nw32 (+ +mem+ #x1080) #x55)
(trap "nvnTexturePoolRegisterTexture" +tp+ 4 +tx+ 0)
(trap "nvnTexturePoolRegisterTexture" +tp+ -1 +tx+ 0)
(show "IDs 4 and -1 of 4: nothing written" (nr32 (+ +mem+ #x1080)))
(trap "nvnTextureBuilderSetTarget" +b+ 8)
(trap "nvnTextureBuilderSetSize3D" +b+ 16 16 6)
(trap "nvnTextureBuilderSetLevels" +b+ 1)
(trap "nvnTextureBuilderSetSwizzle" +b+ 2 3 4 5)
(trap "nvnTextureInitialize" (+ +tx+ #x200) +b+)
(trap "nvnTexturePoolRegisterTexture" +tp+ 3 (+ +tx+ #x200) 0)
(apply #'show "header 3: a cube map (type CUBEMAP, depth 1)" (words (+ +mem+ #x1060) 8))
(trap "nvnTexturePoolRegisterImage" +tp+ 3 (+ +tx+ #x200) 0)
(apply #'show "header 3: the cube map as an image (2D_ARRAY, depth 6)" (words (+ +mem+ #x1060) 8))

;; compressed RGBA_DXT1 (4x4 block, 8 bytes/block) storage size and pool 32-bit offset guard
(trap "nvnTextureBuilderSetDefaults" +b+)
(trap "nvnTextureBuilderSetTarget" +b+ 2)
(trap "nvnTextureBuilderSetSize2D" +b+ 64 64)
(trap "nvnTextureBuilderSetLevels" +b+ 2)
(trap "nvnTextureBuilderSetFormat" +b+ #x42)
(show "compressed 64x64 RGBA_DXT1 2-level storage size" (trap "nvnTextureBuilderGetStorageSize" +b+))
(show "texture pool offset > 32 bits rejected" (trap "nvnTexturePoolInitialize" +tp+ +mp+ #x100000000 4))
;; storage size & alignment for 1D_ARRAY, CUBEMAP, 2D_MS, SPARSE, BUFFER
(trap "nvnTextureBuilderSetDefaults" +b+)
(trap "nvnTextureBuilderSetTarget" +b+ 3)
(trap "nvnTextureBuilderSetSize2D" +b+ 64 4)
(trap "nvnTextureBuilderSetFormat" +b+ #x25)
(trap "nvnTextureBuilderSetLevels" +b+ 1)
(trap "nvnTextureBuilderSetStorage" +b+ +mp+ #x2000)
(show "1D_ARRAY 64x4 RGBA8 storage size" (trap "nvnTextureBuilderGetStorageSize" +b+))
(trap "nvnTextureInitialize" (+ +tx+ #x300) +b+)
(trap "nvnTextureViewSetDefaults" +v+)
(trap "nvnTextureViewSetLayers" +v+ 2 1)
(trap "nvnTexturePoolRegisterTexture" +tp+ 0 (+ +tx+ #x300) 0)
(trap "nvnTexturePoolRegisterTexture" +tp+ 1 (+ +tx+ #x300) +v+)
(show "1D_ARRAY layer 2 view TIC: delta addr, bh=0"
      (- (nr32 (+ +mem+ #x1024)) (nr32 (+ +mem+ #x1004)))
      (ldb (byte 3 3) (nr32 (+ +mem+ #x102C))))
;; 1D_ARRAY WriteTexels / ReadTexels: region (y=1, h=2) writes/reads layers 1 and 2, leaving layer 0 untouched
(let ((reg (+ +v+ #x200)) (buf (+ +v+ #x240)))
  (nvn-zero (+ +mem+ #x2000) #x2000)
  (nw32 (+ reg 0) 0) (nw32 (+ reg 4) 1) (nw32 (+ reg 8) 0)
  (nw32 (+ reg 12) 2) (nw32 (+ reg 16) 2) (nw32 (+ reg 20) 1)
  (nw32 (+ buf 0) #x11110001) (nw32 (+ buf 4) #x11110002)
  (nw32 (+ buf 8) #x22220001) (nw32 (+ buf 12) #x22220002)
  (trap "nvnTextureWriteTexels" (+ +tx+ #x300) 0 reg buf)
  (nvn-zero (+ buf #x40) 16)
  (trap "nvnTextureReadTexels" (+ +tx+ #x300) 0 reg (+ buf #x40))
  (show "1D_ARRAY WriteTexels/ReadTexels layers [1..2] and layer 0 untouched"
        (nr32 (+ +mem+ #x2000))
        (nr32 (+ +mem+ #x2800))
        (nr32 (+ +mem+ #x3000))
        (nr32 (+ buf #x40))
        (nr32 (+ buf #x48))))
(trap "nvnTextureBuilderSetTarget" +b+ 8)
(trap "nvnTextureBuilderSetSize2D" +b+ 16 16)
(show "CUBEMAP 16x16 RGBA8 storage size" (trap "nvnTextureBuilderGetStorageSize" +b+))
(trap "nvnTextureBuilderSetTarget" +b+ 5)
(trap "nvnTextureBuilderSetSize2D" +b+ 64 32)
(trap "nvnTextureBuilderSetLevels" +b+ 3)
(trap "nvnTextureBuilderSetSamples" +b+ 4)
(show "2D_MULTISAMPLE 64x32 4x RGBA8 storage size" (trap "nvnTextureBuilderGetStorageSize" +b+))
(trap "nvnTextureBuilderSetDefaults" +b+)
(trap "nvnTextureBuilderSetTarget" +b+ 1)
(trap "nvnTextureBuilderSetSize2D" +b+ 64 32)
(trap "nvnTextureBuilderSetFormat" +b+ #x25)
(trap "nvnTextureBuilderSetFlags" +b+ #x20)
(show "SPARSE 64x32 RGBA8 align and size" (trap "nvnTextureBuilderGetStorageAlignment" +b+)
      (trap "nvnTextureBuilderGetStorageSize" +b+))
(trap "nvnTextureBuilderSetDefaults" +b+)
(trap "nvnTextureBuilderSetTarget" +b+ 10)
(trap "nvnTextureBuilderSetSize1D" +b+ 100)
(trap "nvnTextureBuilderSetFormat" +b+ #x25)
(show "BUFFER 100 RGBA8 align and size" (trap "nvnTextureBuilderGetStorageAlignment" +b+)
      (trap "nvnTextureBuilderGetStorageSize" +b+))
(apply #'show "default block-height log2 (10 11 14 20 21 22 42 43 72 85 86)"
       (mapcar #'nvn-tex-block-height-log2 '(10 11 14 20 21 22 42 43 72 85 86)))

;;; ---- the lookups ------------------------------------------------------------------------------------------

(defvar *names*
  '("nvnTextureBuilderGetDepth" "nvnTextureBuilderGetDepthStencilMode" "nvnTextureBuilderGetDevice"
    "nvnTextureBuilderGetFlags" "nvnTextureBuilderGetFormat" "nvnTextureBuilderGetGLTextureName"
    "nvnTextureBuilderGetHeight" "nvnTextureBuilderGetLevels" "nvnTextureBuilderGetMemoryOffset"
    "nvnTextureBuilderGetMemoryPool" "nvnTextureBuilderGetPackagedTextureData"
    "nvnTextureBuilderGetPackagedTextureLayout" "nvnTextureBuilderGetRawStorageClass" "nvnTextureBuilderGetSamples"
    "nvnTextureBuilderGetSparseTileLayout" "nvnTextureBuilderGetStorageClass" "nvnTextureBuilderGetStride"
    "nvnTextureBuilderGetSwizzle" "nvnTextureBuilderGetTarget" "nvnTextureBuilderGetViewOffset"
    "nvnTextureBuilderGetWidth" "nvnTextureBuilderGetZCullStorageSize" "nvnTextureBuilderSetDepthStencilMode"
    "nvnTextureBuilderSetGLTextureName" "nvnTextureBuilderSetPackagedTextureData"
    "nvnTextureBuilderSetPackagedTextureLayout" "nvnTextureBuilderSetSize1D" "nvnTextureBuilderSetSwizzle"
    "nvnTextureCompare" "nvnTextureFlushTexels" "nvnTextureGetDepthStencilMode" "nvnTextureGetFlags"
    "nvnTextureGetLevels" "nvnTextureGetMemoryOffset" "nvnTextureGetMemoryPool" "nvnTextureGetNvRmSurfaceNVX"
    "nvnTextureGetRawStorageClass" "nvnTextureGetSamples" "nvnTextureGetSparseTileLayout"
    "nvnTextureGetStorageClass" "nvnTextureGetStride" "nvnTextureGetSwizzle" "nvnTextureGetViewOffset"
    "nvnTextureGetZCullStorageSize" "nvnTextureInvalidateTexels" "nvnTexturePoolGetMemoryOffset"
    "nvnTexturePoolGetMemoryPool" "nvnTexturePoolGetSize" "nvnTexturePoolRegisterImage"
    "nvnTexturePoolRegisterTexture" "nvnTextureReadTexels" "nvnTextureReadTexelsStrided" "nvnTextureViewCompare"
    "nvnTextureViewGetDepthStencilMode" "nvnTextureViewGetFormat" "nvnTextureViewGetLayers"
    "nvnTextureViewGetLevels" "nvnTextureViewGetSwizzle" "nvnTextureViewGetTarget" "nvnTextureViewSetDefaults"
    "nvnTextureViewSetDepthStencilMode" "nvnTextureViewSetFormat" "nvnTextureViewSetLayers"
    "nvnTextureViewSetLevels" "nvnTextureViewSetSwizzle" "nvnTextureViewSetTarget" "nvnTextureWriteTexels"
    "nvnTextureWriteTexelsStrided"))
(let ((zero (remove-if-not (lambda (n) (= (lookup n) 0)) *names*)))
  (format t "lookups: ~D names, ~D give 0~{ ~A~}~%" (length *names*) (length zero) zero))
