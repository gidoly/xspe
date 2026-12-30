;;;; tic.lisp - the texture headers (TIC) and samplers (TSC) as the abstract state's textures and samplers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A texture is a header of 8 words in the texture header pool, a sampler
;;;; 8 words in the sampler pool (the 3D engine's SET_TEX_HEADER_POOL_A to _C
;;;; and SET_TEX_SAMPLER_POOL_A to _C: the GPU address and the largest
;;;; index). Their fields are those of NVIDIA's header ([OPENGPUDOC]
;;;; clb197tex.h, gen/tex.lisp: TEXHEAD_BL_, TEXHEAD_PITCH_, TEXHEAD_1D_ and
;;;; TEXSAMP), read by name with MXT. HEADER_VERSION (bits 87:85, the same
;;;; in every form) selects the form of words 1 to 7.
;;;;
;;;;   (mx-tic-texture gfx u tic)   unit U of the abstract state (TEXTURE U)
;;;;                                from the header's 8 words TIC -> 1, or 0
;;;;                                when the header is refused (the unit is
;;;;                                then off, the reason counted and said once)
;;;;   (mx-tsc-sampler gfx u tsc)   SAMPLER U from the sampler's 8 words
;;;;   (mx-derive-texture ch u handle)
;;;;                                both from the pools of channel CH: HANDLE's
;;;;                                header (bits 19:0) and sampler (bits 31:20,
;;;;                                or the header's index with SET_SAMPLER_BINDING
;;;;                                VIA_HEADER_BINDING), as a program's texture
;;;;                                instruction gives it. Which handles a draw
;;;;                                reads is its programs' to say (step 9): a
;;;;                                caller gives them
;;;;
;;;; The header, as TEXTURE U:
;;;;
;;;;   FORMAT    COMPONENTS and R_DATA_TYPE through fmtgfx.lisp's texture
;;;;             formats (MX-TEXTURE-TEXFMT). G, B and A's types must be R's,
;;;;             but for a depth or block-compressed format
;;;;   ADDRESS   the form's address fields: block linear bits 47:9, pitch 47:5
;;;;   LAYOUT    block linear: BLOCK-LINEAR with TILE-MODE GOBS_PER_BLOCK_HEIGHT
;;;;             in bits 3:0 and _DEPTH in 7:4 (gob.lisp), PITCH the row's
;;;;             bytes (the width times the format's bytes); pitch: LINEAR,
;;;;             PITCH from PITCH_BITS20TO5
;;;;   WIDTH, HEIGHT, DEPTH  the fields plus one; LEVELS MAX_MIP_LEVEL plus one
;;;;             (TWO_D_NO_MIPMAP: one)
;;;;   KIND      ONE_D and TWO_D (and TWO_D_NO_MIPMAP) d2, THREE_D d3, CUBEMAP
;;;;             cube; a sampler with DEPTH_COMPARE makes them d2-shadow and
;;;;             cube-shadow
;;;;   SWIZZLE   X_SOURCE to W_SOURCE: IN_R to IN_A the format's channels,
;;;;             IN_ZERO zero, IN_ONE_INT and IN_ONE_FLOAT one
;;;;   SRGB      S_R_G_B_CONVERSION: of R, G and B (bits 0 to 2) those that the
;;;;             unit converts in this format (MX-TIC-SRGB-MASK)
;;;;   UNNORMALIZED  NORMALIZED_COORDS clear, or the sampler's
;;;;             FLOAT_COORD_NORMALIZATION FORCE_UNNORMALIZED_COORDS
;;;;
;;;; Refused (the unit off, counted in *MX-TEX-REFUSED*, each reason said
;;;; once): unknown header versions (5 to 7; colour-key forms 1 and 4 are
;;;; decoded as pitch and block-linear), the array types (ONE_D_ARRAY,
;;;; TWO_D_ARRAY, CUBEMAP_ARRAY: the abstract state has no layers for a
;;;; texture in this base decoder), a format with no description, active
;;;; component data types that differ, and a multisampled header. An index
;;;; past its pool's largest (or outside the 40-bit GMMU VA space) yields an
;;;; all-zero TIC (1x1 zero-swizzled dummy texture) or all-zero TSC (default
;;;; sampler) independently, matching Maxwell hardware and ScarletNX.
;;;;
;;;; The sampler, as SAMPLER U: ADDRESS_U, _V and _P (WRAP repeat, MIRROR
;;;; mirrored-repeat, CLAMP_TO_EDGE, BORDER clamp-to-border, CLAMP_OGL GL's
;;;; clamp, the MIRROR_ONCE three); DEPTH_COMPARE and its function;
;;;; MAG_FILTER, MIN_FILTER (MIN_ANISO linear) and MIP_FILTER (MIP_NONE: no
;;;; mipmap); MIP_LOD_BIAS a signed 5.8 number, MIN_ and MAX_LOD_CLAMP 4.8;
;;;; MAX_ANISOTROPY's ratio; the border colour's four floats (words 4 to
;;;; 7). Not in the abstract state (said once, the sampler kept without
;;;; it): a REDUCTION_FILTER other than RED_NONE, the VCAA magnification
;;;; filters (linear here), the sRGB border colour fields.
;;;;
;;;; ScarletNX's tic_decode and tsc_decode (src/nx/gpu/texture/descriptor.h
;;;; [SCARLETNX]) read the same words; tests/isa/sm53/txref.c prints
;;;; theirs for the words of tests/isa/sm53/tic.lisp. They differ where
;;;; ScarletNX takes a whole word: the address of a block linear header
;;;; (word 1 whole, here bits 31:9) and the magnification filter (2 bits,
;;;; here the header's 3).

(in-package :dev.gpu.nvgpu)

(declaim (type (simple-array (unsigned-byte 32) (8)) *mx-tic* *mx-tsc*)
         (type (simple-array (unsigned-byte 8) (32)) *mx-unit-cache-valid*)
         (type (simple-array (unsigned-byte 32) (32)) *mx-unit-cache-ok*)
         (type (simple-array (unsigned-byte 32) (256)) *mx-unit-cache-tic* *mx-unit-cache-tsc*)
         (type (unsigned-byte 64) *mx-tex-refused* *mx-tex-derived* *mx-tic-tsc-lo* *mx-tic-tsc-hi*))
(defparameter *mx-tic* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-tsc* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-unit-cache-valid* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-unit-cache-ok* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-unit-cache-tic* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-unit-cache-tsc* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-tex-refused* 0)       ; texture units refused (the reasons above)
(defparameter *mx-tex-derived* 0)       ; texture units derived
(defparameter *mx-tic-tsc-lo* #xFFFFFFFFFFFFFFFF) ; O(1) active TIC/TSC pool envelope lower bound (inclusive)
(defparameter *mx-tic-tsc-hi* 0)                  ; O(1) active TIC/TSC pool envelope upper bound (exclusive)

(defun mx-tic-cache-reset ()
  "Invalidate per-unit decoded TIC/TSC memoization cache."
  (dotimes (i 32) (setf (aref *mx-unit-cache-valid* i) 0))
  nil)

(defun mx-tex-refuse (gfx u why)
  "unit U off: a header refused for reason WHY, counted and said once -> 0"
  (declare (type gfx gfx) (type (unsigned-byte 32) u) (type (unsigned-byte 8) why))
  (setf (gs texture u enable) 0)
  (setq *mx-tex-refused* (+ *mx-tex-refused* 1))
  (when (mx-say-once (+ 48 why))
    (case why
      (0 (say 0 "maxwell: a texture header of an unknown header version is refused (counted)"))
      (1 (say 0 "maxwell: a texture header with an unsupported type or invalid extent is refused (counted)"))
      (2 (say 0 "maxwell: a texture of a format with no description (fmtgfx.lisp) is refused (counted)"))
      (3 (say 0 "maxwell: a texture whose components' data types differ is refused (counted)"))
      (4 (say 0 "maxwell: a multisampled texture is refused (counted)"))
      (otherwise (say 0 "maxwell: a texture or sampler index past its pool's largest is refused (counted)"))))
  0)

(defun mx-tsc-note (why)
  "a sampler field the abstract state does not hold: said once"
  (declare (type (unsigned-byte 8) why))
  (when (and (= why 1) (mx-say-once 55))
    (say 0 "maxwell: a sampler's VCAA magnification filter is not in the abstract state: linear"))
  nil)

(defun mx-tic-bl-p (version)
  "Non-nil when TIC HEADER_VERSION selects block-linear layout (SELECT_BLOCKLINEAR or SELECT_BLOCKLINEAR_COLOR_KEY)."
  (declare (type (unsigned-byte 32) version))
  (or (= version (mxtv :tic-bl header-version select-blocklinear))
      (= version (mxtv :tic-bl header-version select-blocklinear-color-key))))

(defun mx-tic-pitch-p (version)
  "Non-nil when TIC HEADER_VERSION selects pitch-linear layout (SELECT_PITCH or SELECT_PITCH_COLOR_KEY)."
  (declare (type (unsigned-byte 32) version))
  (or (= version (mxtv :tic-bl header-version select-pitch))
      (= version (mxtv :tic-bl header-version select-pitch-color-key))))

(defun mx-tic-canon-type (ty)
  "Canonicalize FORCE_FP16 data types to their plain SNORM/UNORM equivalents."
  (declare (type (unsigned-byte 32) ty))
  (cond ((= ty (mxtv :tic-bl r-data-type num-snorm-force-fp16)) (mxtv :tic-bl r-data-type num-snorm))
        ((= ty (mxtv :tic-bl r-data-type num-unorm-force-fp16)) (mxtv :tic-bl r-data-type num-unorm))
        (t ty)))

(defun mx-tic-int-p (ty)
  "is the data type TY one of the integers?"
  (declare (type (unsigned-byte 32) ty))
  (or (= ty (mxtv :tic-bl r-data-type num-uint)) (= ty (mxtv :tic-bl r-data-type num-sint))))

(defun mx-tic-swizzle-mask (tic)
  "4-bit mask (R=1, G=2, B=4, A=8) of channels referenced by TIC's X/Y/Z/W swizzle sources."
  (declare (type (simple-array (unsigned-byte 32) (8)) tic))
  (flet ((bit-of (src)
           (declare (type (unsigned-byte 32) src))
           (cond ((= src (mxtv :tic-bl x-source in-r)) 1)
                 ((= src (mxtv :tic-bl x-source in-g)) 2)
                 ((= src (mxtv :tic-bl x-source in-b)) 4)
                 ((= src (mxtv :tic-bl x-source in-a)) 8)
                 (t 0))))
    (logior (bit-of (mxt :tic-bl tic x-source))
            (bit-of (mxt :tic-bl tic y-source))
            (bit-of (mxt :tic-bl tic z-source))
            (bit-of (mxt :tic-bl tic w-source)))))

(defun mx-tic-any-type-p (comps)
  "is COMPONENTS a depth, stencil, depth/stencil alias, or block-compressed format, described whatever the data types?"
  (declare (type (unsigned-byte 32) comps))
  (or (= comps (mxtv :tic-bl components sizes-g8r24))
      (= comps (mxtv :tic-bl components sizes-g24r8))
      (= comps (mxtv :tic-bl components sizes-r32-b24g8))
      (let ((c (mx-texture-texfmt comps)))
        (declare (type (unsigned-byte 32) c))
        (and (/= c 0) (= c (mx-texture-texfmt (logior comps (ash 7 7))))
             (= c (mx-texture-texfmt (logior comps (ash 4 7))))))))

(defun mx-tic-types-ok-p (tic comps rt)
  "Non-nil when every active channel of TIC matches R_DATA_TYPE (or format allows mixed types)."
  (declare (type (simple-array (unsigned-byte 32) (8)) tic) (type (unsigned-byte 32) comps rt))
  (or (mx-tic-any-type-p comps)
      (let ((mask (logand (mx-tex-channel-mask comps) (mx-tic-swizzle-mask tic)))
            (crt (mx-tic-canon-type rt)))
        (declare (type (unsigned-byte 32) mask crt))
        (and (or (not (logbitp 1 mask)) (= (mx-tic-canon-type (mxt :tic-bl tic g-data-type)) crt))
             (or (not (logbitp 2 mask)) (= (mx-tic-canon-type (mxt :tic-bl tic b-data-type)) crt))
             (or (not (logbitp 3 mask)) (= (mx-tic-canon-type (mxt :tic-bl tic a-data-type)) crt))))))

(defun mx-tic-srgb-mask (comps rt)
  "the channels (1 r, 2 g, 4 b) of COMPONENTS and R_DATA_TYPE that the texture unit turns from sRGB into linear light. It
   has the switch in every header, and it works for UNORM colours of 8 bits a channel at most, BC1 to BC3 and BC7: every
   other plain format, BC4 to BC6H and E5B9G9R9 stay as they are, and so does the second channel of G8R8 (seen on a GTX
   1050 and a GTX 1060, nvrm_nxcard3d_hw). ASTC and ETC2, which those cards lack, have sRGB forms of their own in NVN and
   deko3d"
  (declare (type (unsigned-byte 32) comps rt))
  (macrolet ((one-of (&rest names) `(or ,@(loop for n in names collect `(= comps (mxtv :tic-bl components ,n))))))
    (if (or (one-of sizes-dxt1 sizes-dxt23 sizes-dxt45 sizes-bc7u sizes-etc2-rgb sizes-etc2-rgb-pta sizes-etc2-rgba)
        (<= (mxtv :tic-bl components sizes-astc-2d-4x4) comps (mxtv :tic-bl components sizes-astc-2d-10x6))
        (and (= (mx-tic-canon-type rt) (mxtv :tic-bl r-data-type num-unorm))
             (one-of sizes-a8b8g8r8 sizes-x8b8g8r8 sizes-a4b4g4r4 sizes-a5b5g5r1 sizes-a1b5g5r5 sizes-b5g6r5 sizes-b6g5r5 sizes-g8r8 sizes-r8
                     sizes-g4r4)))
        (if (one-of sizes-g8r8) 1 7)
        0)))

(defun mx-srgb-as-it-is (name)
  "say once that the host has no sRGB form of the texture format NAME, whose channels the card would convert"
  (declare (type string name))
  (when (mx-say-once 28)
    (host-write-string "maxwell: sRGB in a texture of ") (host-write-string name)
    (host-write-string ", which has no sRGB form on this host: it and others like it are shown as they are") (host-newline))
  nil)

(defun mx-view-unread (tic levels)
  "say once each what the header TIC of a texture of LEVELS levels asks for that nothing here does:
   a clamp or a bias of the level of detail beside the sampler's"
  (declare (type (simple-array (unsigned-byte 32) (8)) tic) (type (unsigned-byte 32) levels))
  (when (> levels 1)
    (when (and (/= (logior (mxt :tic-bl tic min-lod-clamp) (mxt :tic-bl tic mip-lod-bias)) 0) (mx-say-once 54))
      (say 0 "maxwell: a texture header with a clamp or a bias of the level of detail: only the sampler's are taken")))
  nil)

(defun mx-tic-set-mip-range (gfx u tic levels buf)
  "Write clamped base-level and view-levels for unit U of GFX from TIC and total LEVELS."
  (declare (type gfx gfx) (type (unsigned-byte 32) u levels)
           (type (simple-array (unsigned-byte 32) (8)) tic) (type (unsigned-byte 8) buf))
  (let* ((base-lvl (if (/= buf 0) 0 (min (- levels 1) (mxt :tic-bl tic res-view-min-mip-level))))
         (max-lvl (if (/= buf 0) 0 (max base-lvl (min (- levels 1) (mxt :tic-bl tic res-view-max-mip-level))))))
    (declare (type (unsigned-byte 32) base-lvl max-lvl))
    (setf (gs texture u base-level) base-lvl
          (gs texture u view-levels) (+ 1 (- max-lvl base-lvl))))
  nil)

(defun mx-tic-texture (gfx u tic)
  "unit U of GFX from the texture header TIC -> 1, or 0 (refused: the unit off)"
  (declare (type gfx gfx) (type (unsigned-byte 32) u) (type (simple-array (unsigned-byte 32) (8)) tic))
  (when (= (logior (aref tic 0) (aref tic 1) (aref tic 2) (aref tic 3)
                   (aref tic 4) (aref tic 5) (aref tic 6) (aref tic 7))
           0)
    (let ((zero (gfx-code component-swizzle zero)))
      (declare (type (unsigned-byte 8) zero))
      (setf (gs texture u enable) 1
            (gs texture u kind) (gfx-code texture-kind d2)
            (gs texture u format) (mx-texture-texfmt (logior #x08 (ash 2 7)))
            (gs texture u address) 0
            (gs texture u layout) (gfx-code texture-layout linear)
            (gs texture u tile-mode) 0
            (gs texture u pitch) 4
            (gs texture u width) 1
            (gs texture u height) 1
            (gs texture u depth) 1
            (gs texture u levels) 1
            (gs texture u layers) 1
            (gs texture u base-layer) 0
            (gs texture u base-level) 0
            (gs texture u view-levels) 1
            (gs texture u border) 0
            (gs texture u swizzle-r) zero
            (gs texture u swizzle-g) zero
            (gs texture u swizzle-b) zero
            (gs texture u swizzle-a) zero
            (gs texture u srgb) 0
            (gs texture u unnormalized) 0))
    (setq *mx-tex-derived* (+ *mx-tex-derived* 1))
    (return-from mx-tic-texture 1))
  (let* ((version (mxt :tic-bl tic header-version))
         (bl (mx-tic-bl-p version))
         (buf (= version (mxtv :tic-bl header-version select-one-d-buffer)))
         (type (mxt :tic-bl tic texture-type))
         (comps (mxt :tic-bl tic components))
         (rt (mxt :tic-bl tic r-data-type))
         (code (mx-texture-texfmt (logior comps (ash rt 7)))))
    (declare (type (unsigned-byte 32) version type comps rt code))
    (cond
      ((not (or bl buf (mx-tic-pitch-p version))) (mx-tex-refuse gfx u 0))
      ((if buf
           (not (or (= type (mxtv :tic-bl texture-type one-d-buffer))
                    (= type (mxtv :tic-bl texture-type one-d))))
           (not (or (= type (mxtv :tic-bl texture-type one-d))
                    (= type (mxtv :tic-bl texture-type two-d))
                    (= type (mxtv :tic-bl texture-type two-d-no-mipmap))
                    (= type (mxtv :tic-bl texture-type three-d))
                    (= type (mxtv :tic-bl texture-type cubemap))
                    (= type (mxtv :tic-bl texture-type one-d-array))
                    (= type (mxtv :tic-bl texture-type two-d-array))
                    (= type (mxtv :tic-bl texture-type cubemap-array)))))
       (mx-tex-refuse gfx u 1))
      ((= code 0) (mx-tex-refuse gfx u 2))
      ((not (mx-tic-types-ok-p tic comps rt))
       (mx-tex-refuse gfx u 3))
      ((and bl (/= (mxt :tic-bl tic multi-sample-count) (mxtv :tic-bl multi-sample-count mode-1x1)))
       (mx-tex-refuse gfx u 4))
      (t
       (let* ((width (if buf
                         (+ 1 (logior (mxt :tic-1d tic width-minus-one-bits15to0)
                                      (ash (mxt :tic-1d tic width-minus-one-bits31to16) 16)))
                         (+ 1 (mxt :tic-bl tic width-minus-one))))
              (one-d-p (or buf
                           (= type (mxtv :tic-bl texture-type one-d))
                           (= type (mxtv :tic-bl texture-type one-d-array))))
              (height (if one-d-p 1 (+ 1 (mxt :tic-bl tic height-minus-one))))
              (raw-d (+ 1 (mxt :tic-bl tic depth-minus-one)))
              (depth (if (= type (mxtv :tic-bl texture-type three-d)) raw-d 1))
              (layers (cond ((= type (mxtv :tic-bl texture-type cubemap)) 6)
                            ((= type (mxtv :tic-bl texture-type cubemap-array)) (* raw-d 6))
                            ((or (= type (mxtv :tic-bl texture-type one-d-array))
                                 (= type (mxtv :tic-bl texture-type two-d-array)))
                             raw-d)
                            (t 1)))
              (levels (if (or buf (= type (mxtv :tic-bl texture-type two-d-no-mipmap)))
                          1
                          (let ((mx (max width height depth)) (lim 1))
                            (declare (type (unsigned-byte 32) mx lim))
                            (loop while (> mx 1) do (setq mx (ash mx -1) lim (+ lim 1)))
                            (min (+ 1 (mxt :tic-bl tic max-mip-level)) lim)))))
         (declare (type (unsigned-byte 32) width height raw-d depth layers levels))
         (when (or (> width #xFFFF) (> layers #xFFFF))
           (return-from mx-tic-texture (mx-tex-refuse gfx u 1)))
         (when bl (mx-view-unread tic levels)) ; (a texture of rows has one level)
         (setf (gs texture u enable) 1
               (gs texture u kind) (mx-tic-kind type)
               (gs texture u format) code
               (gs texture u address) (cond (bl
                                             (logior (ash (mxt :tic-bl tic address-bits47to32) 32)
                                                     (ash (mxt :tic-bl tic address-bits31to9) 9)))
                                            (buf
                                             (logior (ash (mxt :tic-1d tic address-bits47to32) 32)
                                                     (mxt :tic-1d tic address-bits31to0)))
                                            (t
                                             (logior (ash (mxt :tic-pitch tic address-bits47to32) 32)
                                                     (ash (mxt :tic-pitch tic address-bits31to5) 5))))
               (gs texture u layout) (if bl (gfx-code texture-layout block-linear) (gfx-code texture-layout linear))
               (gs texture u tile-mode) (if bl
                                            (logior (mxt :tic-bl tic gobs-per-block-height)
                                                    (ash (mxt :tic-bl tic gobs-per-block-depth) 4))
                                            0)
               (gs texture u pitch) (cond (bl (mx-tex-row-bytes comps width))
                                          (buf (* width (mx-tex-bytes comps)))
                                          (t (ash (mxt :tic-pitch tic pitch-bits20to5) 5)))
               (gs texture u width) width
               (gs texture u height) height
               (gs texture u depth) depth
               (gs texture u levels) levels
               (gs texture u layers) layers
               (gs texture u base-layer) 0
               (gs texture u border) (if (and (not buf)
                                              (/= (mxt :tic-bl tic border-size)
                                                  (mxtv :tic-bl border-size border-sampler-color)))
                                         1 0)
               (gs texture u srgb) (if (= (if buf
                                                   (mxt :tic-1d tic s-r-g-b-conversion)
                                                   (mxt :tic-bl tic s-r-g-b-conversion))
                                               1)
                                       (mx-tic-srgb-mask comps rt)
                                       0)
               (gs texture u unnormalized) (if (or buf (/= (mxt :tic-bl tic normalized-coords) 1)) 1 0))
         (mx-tic-set-mip-range gfx u tic levels (if buf 1 0))
         (mx-head-derive texture-channels tic gfx u)
         (setq *mx-tex-derived* (+ *mx-tex-derived* 1))
         1)))))

(defun mx-tsc-sampler (gfx u tsc)
  "sampler U of GFX from the sampler's words TSC"
  (declare (type gfx gfx) (type (unsigned-byte 32) u) (type (simple-array (unsigned-byte 32) (8)) tsc))
  (let ((mag (mxt :tsc tsc mag-filter)))
    (declare (type (unsigned-byte 32) mag))
    (when (or (= mag (mxtv :tsc mag-filter vcaa-4-tap)) (= mag (mxtv :tsc mag-filter vcaa-8-tap))) (mx-tsc-note 1))
    (mx-head-derive sampler tsc gfx u)
    (when (= (mxt :tsc tsc float-coord-normalization)
             (mxtv :tsc float-coord-normalization force-unnormalized-coords))
      (setf (gs texture u unnormalized) 1))
    (when (and (= (mxt :tsc tsc depth-compare) 1) (= (gs texture u enable) 1))
      (let ((k (gs texture u kind)))
        (declare (type (unsigned-byte 8) k))
        (setf (gs texture u kind)
              (cond ((or (= k (gfx-code texture-kind cube))
                         (= k (gfx-code texture-kind cube-shadow)))
                     (gfx-code texture-kind cube-shadow))
                    ((or (= k (gfx-code texture-kind cube-array))
                         (= k (gfx-code texture-kind cube-array-shadow)))
                     (gfx-code texture-kind cube-array-shadow))
                    ((or (= k (gfx-code texture-kind d2-array))
                         (= k (gfx-code texture-kind d2-array-shadow)))
                     (gfx-code texture-kind d2-array-shadow))
                    (t (gfx-code texture-kind d2-shadow)))))))
  nil)

(defun mx-pool-read (w pool at)
  "the 8 words of entry AT of the pool at GPU address POOL into W"
  (declare (type (simple-array (unsigned-byte 32) (8)) w) (type (unsigned-byte 64) pool) (type (unsigned-byte 32) at))
  (let ((base (+ pool (* at 32))))
    (declare (type (unsigned-byte 64) base))
    (when (and (<= (+ (logand base #xFFF) 32) #x1000)
               (not (and (<= #x1000000 base) (< base #x1000300))))
      (let ((cpu (gmmu-translate base)))
        (declare (type (unsigned-byte 64) cpu))
        (when (/= cpu 0)
          (let ((pa (ldb (byte 39 0) cpu)))
            (declare (type (unsigned-byte 64) pa))
            (dotimes (k 8) (setf (aref w k) (wmem-read 32 (+ pa (* k 4)))))
            (return-from mx-pool-read nil)))))
    (dotimes (k 8) (setf (aref w k) (mx-read32 (+ base (* k 4))))))
  nil)

(defun mx-pool-zero (w)
  "Zero all 8 words of descriptor buffer W."
  (declare (type (simple-array (unsigned-byte 32) (8)) w))
  (dotimes (k 8) (setf (aref w k) 0))
  nil)

(defun mx-pool-ok-p (pool idx)
  "Non-nil when TIC/TSC entry IDX in POOL lies inside Maxwell's 40-bit GMMU VA space."
  (declare (type (unsigned-byte 64) pool) (type (unsigned-byte 32) idx))
  (let ((i64 idx))
    (declare (type (unsigned-byte 64) i64))
    (and (/= (mx-valid-va-p pool) 0) (<= (+ pool (* i64 32) 32) +gmmu-va-limit+))))

(declaim (type (unsigned-byte 8) *mx-comp-pool-active*)
         (type (unsigned-byte 64) *mx-launch-tex-pool* *mx-launch-smp-pool*)
         (type (unsigned-byte 32) *mx-launch-tex-max* *mx-launch-smp-max* *mx-launch-smp-mode*))
(defparameter *mx-comp-pool-active* 0)
;; Defined here (loaded before compute.lisp) so mx-pool-fetch can read compute launch pool state.
(defparameter *mx-launch-tex-pool* 0)   ; the texture headers' GPU address
(defparameter *mx-launch-smp-pool* 0)   ; the samplers'
(defparameter *mx-launch-tex-max* 0)    ; the largest index of each
(defparameter *mx-launch-smp-max* 0)
(defparameter *mx-launch-smp-mode* 0)   ; SAMPLER_INDEX: 0 a handle's own sampler, 1 the texture's

(defun mx-pool-fetch (ch handle tic-out tsc-out)
  "Read TIC and TSC descriptors for HANDLE from channel CH's pools into TIC-OUT and TSC-OUT.
   An index past its pool's MAXIMUM_INDEX or outside Maxwell's 40-bit GMMU VA space yields an
   all-zero descriptor (null texture or default sampler) instead of reading out-of-bounds memory."
  (declare (type (unsigned-byte 32) ch handle)
           (type (simple-array (unsigned-byte 32) (8)) tic-out tsc-out))
  (let* ((comp-p (and (= *mx-comp-pool-active* 1) (/= *mx-launch-tex-pool* 0)))
         (tic (logand handle #xFFFFF))
         (tsc (if (if comp-p
                      (= *mx-launch-smp-mode* 1)
                      (mx-is :3d set-sampler-binding v via-header-binding (reg-3d ch set-sampler-binding)))
                  tic
                  (ash handle -20)))
         (tic-pool (if comp-p *mx-launch-tex-pool*
                       (mx-addr (reg-3d ch set-tex-header-pool-a) (reg-3d ch set-tex-header-pool-b))))
         (tsc-pool (if comp-p *mx-launch-smp-pool*
                       (mx-addr (reg-3d ch set-tex-sampler-pool-a) (reg-3d ch set-tex-sampler-pool-b))))
         (tic-max (if comp-p *mx-launch-tex-max*
                      (mxf :3d set-tex-header-pool-c maximum-index (reg-3d ch set-tex-header-pool-c))))
         (tsc-max (if comp-p *mx-launch-smp-max*
                      (mxf :3d set-tex-sampler-pool-c maximum-index (reg-3d ch set-tex-sampler-pool-c)))))
    (declare (type (unsigned-byte 32) tic tsc tic-max tsc-max)
             (type (unsigned-byte 64) tic-pool tsc-pool))
    (if (and (<= tic tic-max) (mx-pool-ok-p tic-pool tic))
        (mx-pool-read tic-out tic-pool tic)
        (mx-pool-zero tic-out))
    (if (and (<= tsc tsc-max) (mx-pool-ok-p tsc-pool tsc))
        (mx-pool-read tsc-out tsc-pool tsc)
        (mx-pool-zero tsc-out))
    nil))

(defun mx-derive-texture (ch u handle)
  "texture and sampler U of *MX-GFX* from HANDLE through channel CH's pools -> 1, or 0 (refused)"
  (declare (type (unsigned-byte 32) ch u handle))
  (let ((gfx *mx-gfx*))
    (mx-pool-fetch ch handle *mx-tic* *mx-tsc*)
    (when (and (< u 32)
               (= (aref *mx-unit-cache-valid* u) 1)
               (= (gs texture u enable) (if (= (aref *mx-unit-cache-ok* u) 0) 0 1)))
      (let ((base (* u 8)) (same 1))
        (declare (type (unsigned-byte 32) base) (type (unsigned-byte 8) same))
        (dotimes (k 8)
          (when (or (/= (aref *mx-tic* k) (aref *mx-unit-cache-tic* (+ base k)))
                    (/= (aref *mx-tsc* k) (aref *mx-unit-cache-tsc* (+ base k))))
            (setq same 0)
            (return)))
        (when (= same 1)
          (return-from mx-derive-texture (aref *mx-unit-cache-ok* u)))))
    (let ((ok (mx-tic-texture gfx u *mx-tic*)))
      (declare (type (unsigned-byte 32) ok))
      (mx-tsc-sampler gfx u *mx-tsc*)
      (when (< u 32)
        (let ((base (* u 8)))
          (declare (type (unsigned-byte 32) base))
          (dotimes (k 8)
            (setf (aref *mx-unit-cache-tic* (+ base k)) (aref *mx-tic* k)
                  (aref *mx-unit-cache-tsc* (+ base k)) (aref *mx-tsc* k)))
          (setf (aref *mx-unit-cache-ok* u) ok
                (aref *mx-unit-cache-valid* u) 1)))
      ok)))

(defun mx-tic-peek (ch tic tic-out)
  "Read TIC entry TIC of channel CH into TIC-OUT -> (values ok code comps taddr swz-r)."
  (declare (type (unsigned-byte 32) ch tic) (type (simple-array (unsigned-byte 32) (8)) tic-out))
  (let ((tic-max (mxf :3d set-tex-header-pool-c maximum-index (reg-3d ch set-tex-header-pool-c)))
        (tic-pool (mx-addr (reg-3d ch set-tex-header-pool-a) (reg-3d ch set-tex-header-pool-b))))
    (declare (type (unsigned-byte 32) tic-max) (type (unsigned-byte 64) tic-pool))
    (when (or (> tic tic-max) (not (mx-pool-ok-p tic-pool tic)))
      (return-from mx-tic-peek (values nil 0 0 0 0)))
    (mx-pool-read tic-out tic-pool tic)
    (let* ((hv (mxt :tic-bl tic-out header-version))
           (bl (mx-tic-bl-p hv))
           (buf (= hv (mxtv :tic-bl header-version select-one-d-buffer)))
           (comps (mxt :tic-bl tic-out components))
           (rt (mxt :tic-bl tic-out r-data-type))
           (code (mx-texture-texfmt (logior comps (ash rt 7))))
           (taddr (cond (bl (logior (ash (mxt :tic-bl tic-out address-bits47to32) 32)
                                    (ash (mxt :tic-bl tic-out address-bits31to9) 9)))
                        (buf (logior (ash (mxt :tic-1d tic-out address-bits47to32) 32)
                                     (mxt :tic-1d tic-out address-bits31to0)))
                        (t (logior (ash (mxt :tic-pitch tic-out address-bits47to32) 32)
                                   (ash (mxt :tic-pitch tic-out address-bits31to5) 5)))))
           (swz-r (mx-tic-swizzle (mxt :tic-bl tic-out x-source))))
      (declare (type (unsigned-byte 32) hv comps rt code swz-r) (type (unsigned-byte 64) taddr))
      (values t code comps taddr swz-r))))

(defun mx-stage-unit-range (stage)
  "Texture unit window (values base count) for Maxwell shader STAGE."
  (declare (type (unsigned-byte 8) stage))
  (if (or (= stage (gfx-code shade-stage vertex)) (= stage (gfx-code shade-stage tess-control))
          (= stage (gfx-code shade-stage tess-eval)) (= stage (gfx-code shade-stage geometry)))
      (values 28 4) (values 0 28)))

(defun mx-vk-stage-unit-range (stage)
  "Texture unit window (values base count) for Maxwell shader STAGE on the Vulkan presenter.
   Units 28..31 are shared by non-fragment graphics stages (vertex, tess-control, tess-eval, geometry)."
  (declare (type (unsigned-byte 8) stage))
  (if (or (= stage (gfx-code shade-stage vertex))
          (= stage (gfx-code shade-stage tess-control))
          (= stage (gfx-code shade-stage tess-eval))
          (= stage (gfx-code shade-stage geometry)))
      (values 28 4)
      (values 0 28)))

(defmacro mx-pack-stage-tex-key ((stage u-var word-var unit-word-form bit-base &optional (range-fn 'mx-stage-unit-range)) &body nk-body)
  "Accumulate 2-bit per-unit texture numeric kinds for STAGE starting at BIT-BASE."
  (let ((ubase (gensym "UBASE")) (ucount (gensym "UCOUNT")) (key (gensym "KEY"))
        (k (gensym "K")) (nk (gensym "NK")))
    `(multiple-value-bind (,ubase ,ucount) (,range-fn ,stage)
       (let ((,key 0))
         (declare (type (unsigned-byte 32) ,ubase ,ucount) (type (unsigned-byte 64) ,key))
         (dotimes (,k (min ,ucount (ash (- 64 ,bit-base) -1)) ,key)
           (let* ((,u-var (+ ,ubase ,k))
                  (,word-var ,unit-word-form))
             (declare (type (unsigned-byte 32) ,u-var ,word-var))
             (unless (= ,word-var #xFFFFFFFF)
               (let ((,nk (progn ,@nk-body)))
                 (declare (type (unsigned-byte 8) ,nk))
                 (unless (= ,nk 0)
                   (setq ,key (logior ,key (ash ,nk (+ ,bit-base (* 2 ,k))))))))))))))

(defmacro +mx-corner-wrap+ () 0)
(defmacro +mx-corner-filter+ () 1)
(defmacro +mx-corner-aniso+ () 2)
(defmacro +mx-corner-reduction+ () 3)
(defmacro +mx-corner-compare+ () 4)
(defmacro +mx-corner-unnorm+ () 5)
(defmacro +mx-corner-target+ () 6)
(defmacro +mx-corner-ok+ () 7)

(defun mx-corner-refusal (gfx u rw rh fmt-ok-p tsc)
  "Reason code (+MX-CORNER-*+) why target corner RW x RH on unit U cannot be read in place."
  (declare (type gfx gfx) (type (unsigned-byte 32) u rw rh)
           (type (simple-array (unsigned-byte 32) (8)) tsc))
  (let ((w (gs texture u width)) (h (gs texture u height)))
    (declare (type (unsigned-byte 32) w h))
    (cond ((not (and (gfx-clamp-edge-p (gs sampler u address-u))
                     (gfx-clamp-edge-p (gs sampler u address-v))))
           (+mx-corner-wrap+))
          ((/= (gs sampler u mag-filter) (gs sampler u min-filter)) (+mx-corner-filter+))
          ((> (gs sampler u anisotropy) 1.0) (+mx-corner-aniso+))
          ((/= (mxt :tsc tsc reduction-filter)
               (mxtv :tsc reduction-filter red-none))
           (+mx-corner-reduction+))
          ((/= (gs sampler u compare-enable) 0) (+mx-corner-compare+))
          ((/= (gs texture u unnormalized) 0) (+mx-corner-unnorm+))
          ((not (and (= (gs texture u kind) (gfx-code texture-kind d2)) (= (gs texture u depth) 1)
                     (= (gs texture u levels) 1) fmt-ok-p (<= w rw) (<= h rh)))
           (+mx-corner-target+))
          (t (+mx-corner-ok+)))))

(defmacro mx-stage-unit-key (gfx ch stage entry fs-corner unit-fn bindless-fn unit-handle-fn target-p-fn tic-buf tsc-buf)
  "Hash STAGE's active texture units for program cache ENTRY -> 0 uncacheable, 1 no units, else >= 2."
  (let ((gv (gensym "GFX")) (cv (gensym "CH")) (sv (gensym "STG")) (ev (gensym "ENT"))
        (sbind (gensym "SBIND")) (via-hdr (gensym "VIA")) (tic-pool (gensym "TICP"))
        (tsc-pool (gensym "TSCP")) (tsc-max (gensym "TSCM")) (h (gensym "H")) (nu (gensym "NU"))
        (u (gensym "U")) (word (gensym "W")) (handle (gensym "HND")) (tic (gensym "TIC")) (tsc (gensym "TSC"))
        (ok (gensym "OK")) (code (gensym "CODE")) (comps (gensym "COMPS")) (taddr (gensym "TADDR"))
        (swz-r (gensym "SWZR")) (k (gensym "K")) (ret (gensym "RET")))
    `(block ,ret
       (let ((,gv ,gfx) (,cv ,ch) (,sv ,stage) (,ev ,entry))
         (declare (type gfx ,gv) (type (unsigned-byte 32) ,cv ,ev) (type (unsigned-byte 8) ,sv))
         (when (and (= ,sv (gfx-code shade-stage fragment)) (/= ,fs-corner 0))
           (return-from ,ret 0))
         (let* ((,sbind (reg-3d ,cv set-sampler-binding))
                (,via-hdr (mx-is :3d set-sampler-binding v via-header-binding ,sbind))
                (,tic-pool (mx-addr (reg-3d ,cv set-tex-header-pool-a) (reg-3d ,cv set-tex-header-pool-b)))
                (,tsc-pool (mx-addr (reg-3d ,cv set-tex-sampler-pool-a) (reg-3d ,cv set-tex-sampler-pool-b)))
                (,tsc-max (mxf :3d set-tex-sampler-pool-c maximum-index (reg-3d ,cv set-tex-sampler-pool-c)))
                (,h (gfx-mix +gfx-fnv-offset+ ,ev))
                (,nu 0))
           (declare (type (unsigned-byte 32) ,sbind ,tsc-max ,nu)
                    (type (unsigned-byte 64) ,tic-pool ,tsc-pool ,h))
           (setq ,h (gfx-mix ,h (logior (if ,via-hdr 1 0) (ash (reg-3d ,cv set-bindless-texture) 1))))
           (setq ,h (gfx-mix ,h ,tic-pool))
           (setq ,h (gfx-mix ,h ,tsc-pool))
           (dotimes (,u 32)
             (let ((,word (,unit-fn ,ev ,u)))
               (declare (type (unsigned-byte 32) ,word))
               (unless (= ,word #xFFFFFFFF)
                 (let* ((,handle (,unit-handle-fn ,gv ,cv ,sv (,bindless-fn ,ev ,u) ,word))
                        (,tic (logand ,handle #xFFFFF))
                        (,tsc (if ,via-hdr ,tic (ash ,handle -20))))
                   (declare (type (unsigned-byte 32) ,handle ,tic ,tsc))
                   (when (or (> ,tsc ,tsc-max) (not (mx-pool-ok-p ,tsc-pool ,tsc)))
                     (return-from ,ret 0))
                   (multiple-value-bind (,ok ,code ,comps ,taddr ,swz-r) (mx-tic-peek ,cv ,tic ,tic-buf)
                     (declare (ignore ,code ,comps ,swz-r) (type (unsigned-byte 64) ,taddr))
                     (when (or (not ,ok) (,target-p-fn ,taddr))
                       (return-from ,ret 0)))
                   (mx-pool-read ,tsc-buf ,tsc-pool ,tsc)
                   (setq ,h (gfx-mix ,h (logior (ash ,u 48) (ash ,word 16))))
                   (setq ,h (gfx-mix ,h ,handle))
                   (dotimes (,k 8)
                     (setq ,h (gfx-mix ,h (logior (aref ,tic-buf ,k) (ash (aref ,tsc-buf ,k) 32)))))
                   (setq ,nu (+ ,nu 1))))))
           (if (= ,nu 0) 1 (logior ,h 2)))))))

(defun mx-tic-tsc-bounds-reset ()
  "Reset the active TIC/TSC descriptor pool envelope to empty (maxwell-reset)."
  (setq *mx-tic-tsc-lo* #xFFFFFFFFFFFFFFFF
        *mx-tic-tsc-hi* 0
        *mx-launch-tex-pool* 0
        *mx-launch-smp-pool* 0
        *mx-launch-tex-max* 0
        *mx-launch-smp-max* 0)
  nil)

(defun mx-tic-tsc-pool-note (base max-idx)
  "Expand [*mx-tic-tsc-lo*, *mx-tic-tsc-hi*) envelope to cover the 32-byte-entry pool at BASE with MAX-IDX."
  (declare (type (unsigned-byte 64) base) (type (unsigned-byte 32) max-idx))
  (when (/= base 0)
    (let* ((span (* 32 (+ (the (unsigned-byte 64) max-idx) 1)))
           (end (if (< (- #xFFFFFFFFFFFFFFFF base) span) #xFFFFFFFFFFFFFFFF (+ base span))))
      (declare (type (unsigned-byte 64) span end))
      (when (< base *mx-tic-tsc-lo*) (setq *mx-tic-tsc-lo* base))
      (when (> end *mx-tic-tsc-hi*) (setq *mx-tic-tsc-hi* end))))
  nil)

(defun mx-tic-tsc-pool-note-3d (ch)
  "Expand [*mx-tic-tsc-lo*, *mx-tic-tsc-hi*) envelope for channel CH's 3D TIC and TSC pools."
  (declare (type (unsigned-byte 32) ch))
  (let ((tbase (mx-addr (reg-3d ch set-tex-header-pool-a) (reg-3d ch set-tex-header-pool-b)))
        (sbase (mx-addr (reg-3d ch set-tex-sampler-pool-a) (reg-3d ch set-tex-sampler-pool-b))))
    (declare (type (unsigned-byte 64) tbase sbase))
    (when (/= tbase 0)
      (mx-tic-tsc-pool-note tbase (mxf :3d set-tex-header-pool-c maximum-index (reg-3d ch set-tex-header-pool-c))))
    (when (/= sbase 0)
      (mx-tic-tsc-pool-note sbase (mxf :3d set-tex-sampler-pool-c maximum-index (reg-3d ch set-tex-sampler-pool-c)))))
  nil)

(defun mx-pool-range-overlaps-p (gva bytes base max-idx)
  "T when [GVA, GVA + BYTES) overlaps the 32-byte-entry descriptor pool at BASE with MAX-IDX."
  (declare (type (unsigned-byte 64) gva bytes base) (type (unsigned-byte 32) max-idx))
  (when (/= base 0)
    (let ((span (* 32 (+ (the (unsigned-byte 64) max-idx) 1))))
      (declare (type (unsigned-byte 64) span))
      (if (>= gva base)
          (< (- gva base) span)
          (< (- base gva) bytes)))))

(defun mx-tic-tsc-pool-overlaps-p (gva bytes)
  "Return 1 when [GVA, GVA + BYTES) overlaps any active 3D or compute TIC/TSC descriptor pool, else 0."
  (declare (type (unsigned-byte 64) gva bytes))
  (when (= bytes 0) (return-from mx-tic-tsc-pool-overlaps-p 0))
  (let ((end (if (< (- #xFFFFFFFFFFFFFFFF gva) bytes) #xFFFFFFFFFFFFFFFF (+ gva bytes))))
    (declare (type (unsigned-byte 64) end))
    (when (or (>= *mx-tic-tsc-lo* *mx-tic-tsc-hi*)
              (<= end *mx-tic-tsc-lo*)
              (>= gva *mx-tic-tsc-hi*))
      (return-from mx-tic-tsc-pool-overlaps-p 0)))
  (when (or (mx-pool-range-overlaps-p gva bytes *mx-launch-tex-pool* *mx-launch-tex-max*)
            (mx-pool-range-overlaps-p gva bytes *mx-launch-smp-pool* *mx-launch-smp-max*))
    (return-from mx-tic-tsc-pool-overlaps-p 1))
  (dotimes (ch +channels+ 0)
    (when (or (= ch 0) (/= (aref *sp-used* ch) 0))
      (let ((tbase (mx-addr (reg-3d ch set-tex-header-pool-a) (reg-3d ch set-tex-header-pool-b)))
            (sbase (mx-addr (reg-3d ch set-tex-sampler-pool-a) (reg-3d ch set-tex-sampler-pool-b))))
        (declare (type (unsigned-byte 64) tbase sbase))
        (when (or (and (/= tbase 0)
                       (mx-pool-range-overlaps-p
                        gva bytes tbase
                        (mxf :3d set-tex-header-pool-c maximum-index (reg-3d ch set-tex-header-pool-c))))
                  (and (/= sbase 0)
                       (mx-pool-range-overlaps-p
                        gva bytes sbase
                        (mxf :3d set-tex-sampler-pool-c maximum-index (reg-3d ch set-tex-sampler-pool-c)))))
          (return 1))))))
