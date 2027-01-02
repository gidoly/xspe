;;;; derive.lisp - Liverpool's registers as the abstract graphics state, at each draw.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The registers are the GPU's state; before each draw and dispatch the
;;;; parts of the abstract state (src/core/gfx.lisp, docs/gfx.md) they make
;;;; up are derived from them, so a consumer of pm4-event reads GFX as it
;;;; reads the RSX's: the colour targets (CB_COLOR0..7: base, pitch, slice,
;;;; info, attrib; CB_TARGET_MASK), viewport 0 (PA_CL_VPORT_*), scissor 0
;;;; (the screen scissor), the topology (VGT_PRIMITIVE_TYPE), the programs
;;;; (SPI_SHADER_PGM_LO_VS/PS: the address >> 8), the index buffer and the
;;;; draw. Formats the core has no code for yet are 0 (TODO: GCN's data and
;;;; number formats in texfmt.lisp, docs/texfmt.md). Done so far: what a
;;;; draw's target, viewport and programs need; depth, stencil, blend,
;;;; cull and the vertex input (fetch shaders, V#) are to come.
;;;;
;;;; Field layouts from AMD's Sea Islands register reference as Mesa's
;;;; src/amd/common/sid.h spells them (CB_COLOR0_INFO: FORMAT [6:2],
;;;; NUMBER_TYPE [10:8], COMP_SWAP [12:11]; CB_COLOR0_ATTRIB: TILE_MODE_INDEX
;;;; [4:0]; CB_COLOR0_PITCH: TILE_MAX [10:0], pitch / 8 - 1;
;;;; CB_COLOR0_SLICE: TILE_MAX [21:0], pitch * height / 64 - 1;
;;;; PA_SC_SCREEN_SCISSOR_TL/BR: X [15:0], Y [31:16]; VGT_PRIMITIVE_TYPE
;;;; DI_PT_*) and shadPS4's src/video_core/amdgpu/regs_color.h [SHADPS4].

(in-package :isa.pm4)

(defun lvp-target-pitch (lvp i)
  "colour target I's pitch in pixels"
  (declare (type lvp lvp) (type u32 i))
  (* 8 (+ 1 (ldb (byte 11 0) (pm4-reg lvp (+ +cb-color0-base+ (* i +cb-color-stride+) 1))))))

(defun lvp-target-height (lvp i)
  (declare (type lvp lvp) (type u32 i))
  (floor (* 64 (+ 1 (ldb (byte 22 0) (pm4-reg lvp (+ +cb-color0-base+ (* i +cb-color-stride+) 2)))))
         (lvp-target-pitch lvp i)))

(defun lvp-target-format (lvp i)
  "colour target I's format as a core texel format code, 0 when none or not known"
  (declare (type lvp lvp) (type u32 i))
  (let ((info (pm4-reg lvp (+ +cb-color0-base+ (* i +cb-color-stride+) 4))))
    (gcn-color-format (ldb (byte 5 2) info) (ldb (byte 3 8) info) (ldb (byte 2 11) info))))

(defun lvp-blend-factor (f)
  "a CB_BLEND*_CONTROL factor (BLEND_ZERO 0 .. as sid.h's V_028780_BLEND_*) as the canonical blend-factor"
  (declare (type u32 f))
  (case f
    (0 (gfx-code blend-factor zero)) (1 (gfx-code blend-factor one))
    (2 (gfx-code blend-factor src-color)) (3 (gfx-code blend-factor one-minus-src-color))
    (4 (gfx-code blend-factor src-alpha)) (5 (gfx-code blend-factor one-minus-src-alpha))
    (6 (gfx-code blend-factor dst-alpha)) (7 (gfx-code blend-factor one-minus-dst-alpha))
    (8 (gfx-code blend-factor dst-color)) (9 (gfx-code blend-factor one-minus-dst-color))
    (10 (gfx-code blend-factor src-alpha-saturate))
    (13 (gfx-code blend-factor constant-color)) (14 (gfx-code blend-factor one-minus-constant-color))
    (15 (gfx-code blend-factor src1-color)) (16 (gfx-code blend-factor one-minus-src1-color))
    (17 (gfx-code blend-factor src1-alpha)) (18 (gfx-code blend-factor one-minus-src1-alpha))
    (19 (gfx-code blend-factor constant-alpha)) (20 (gfx-code blend-factor one-minus-constant-alpha))
    (otherwise (gfx-code blend-factor one))))

(defun lvp-blend-op (f)
  "COMB_FCN: DST_PLUS_SRC 0, SRC_MINUS_DST 1, MIN 2, MAX 3, DST_MINUS_SRC 4"
  (declare (type u32 f))
  (case f
    (1 (gfx-code blend-op subtract)) (2 (gfx-code blend-op min)) (3 (gfx-code blend-op max))
    (4 (gfx-code blend-op reverse-subtract)) (otherwise (gfx-code blend-op add))))

(defun lvp-topology (prim)
  (declare (type u32 prim))
  (case prim
    (1 (gfx-code topology point-list)) (2 (gfx-code topology line-list)) (3 (gfx-code topology line-strip))
    (5 (gfx-code topology triangle-fan)) (6 (gfx-code topology triangle-strip))
    (#x13 (gfx-code topology quad-list))
    (otherwise (gfx-code topology triangle-list))))     ; 4, and the rectangle list (#x11: pm4vk.lisp draws two triangles per rectangle)

;;; Stencil (a STENCIL_8 buffer: DB_STENCIL_INFO FORMAT [0]). DB_DEPTH_CONTROL: STENCIL_ENABLE [0],
;;; BACKFACE_ENABLE [7], STENCILFUNC [10:8], STENCILFUNC_BF [22:20]; DB_STENCIL_CONTROL (#xA10B): STENCILFAIL
;;; [3:0], STENCILZPASS [7:4], STENCILZFAIL [11:8], the back face's [15:12] [19:16] [23:20];
;;; DB_STENCILREFMASK(_BF) (#xA10C, #xA10D): STENCILTESTVAL [7:0], STENCILMASK [15:8], STENCILWRITEMASK
;;; [23:16], STENCILOPVAL [31:24] (sid.h; shadPS4 regs_depth.h). The ops KEEP ZERO ONES REPLACE_TEST
;;; REPLACE_OP ADD_CLAMP SUB_CLAMP INVERT ADD_WRAP SUB_WRAP AND OR XOR NAND NOR XNOR: as shadPS4's
;;; liverpool_to_vk.cpp StencilOp maps them (ONES as replace, the bitwise ones kept), a face replacing
;;; with REPLACE_OP takes STENCILOPVAL as its reference, a stencil clear draw writes no stencil
;;; (vk_rasterizer.cpp UpdateDepthStencilState [SHADPS4]).

(defun lvp-stencil-op (f)
  (declare (type u32 f))
  (case f
    (1 (gfx-code stencil-op zero)) ((2 3 4) (gfx-code stencil-op replace))
    (5 (gfx-code stencil-op increment-and-clamp)) (6 (gfx-code stencil-op decrement-and-clamp))
    (7 (gfx-code stencil-op invert)) (8 (gfx-code stencil-op increment-and-wrap))
    (9 (gfx-code stencil-op decrement-and-wrap))
    (otherwise (gfx-code stencil-op keep))))

(defun pm4-derive-stencil (lvp st)
  "the stencil test and faces of LVP's draw; ST 1 when the depth buffer has a stencil buffer"
  (declare (type lvp lvp) (type u32 st))
  (let* ((gfx (lvp-gfx lvp)) (dc (pm4-reg lvp +db-depth-control+)) (ctl (pm4-reg lvp #xA10B))
         (back (ldb (byte 1 7) dc)) (clear (ldb (byte 1 1) (pm4-reg lvp +db-render-control+))))
    (declare (type u32 dc ctl back clear))
    (setf (gs stencil test) (if (= st 1) (ldb (byte 1 0) dc) 0))
    (dotimes (face 2)
      (let* ((own (and (= face 1) (= back 1)))
             (ops (if own (ldb (byte 12 12) ctl) (ldb (byte 12 0) ctl)))
             (ref (pm4-reg lvp (if own #xA10D #xA10C)))
             (fail (ldb (byte 4 0) ops)) (zpass (ldb (byte 4 4) ops)) (zfail (ldb (byte 4 8) ops))
             (by-op (or (= fail 4) (= zpass 4) (= zfail 4))))
        (declare (type u32 ops ref fail zpass zfail))
        (setf (gs stencil-face face fail-op) (lvp-stencil-op fail)
              (gs stencil-face face pass-op) (lvp-stencil-op zpass)
              (gs stencil-face face depth-fail-op) (lvp-stencil-op zfail)
              (gs stencil-face face compare) (gcn-compare (ldb (byte 3 (if own 20 8)) dc))
              (gs stencil-face face reference) (if by-op (ldb (byte 8 24) ref) (ldb (byte 8 0) ref))
              (gs stencil-face face compare-mask) (ldb (byte 8 8) ref)
              (gs stencil-face face write-mask) (if (= clear 1) 0 (ldb (byte 8 16) ref))))))
  nil)

(defun pm4-derive (lvp)
  "the abstract state of LVP's draw from its registers"
  (declare (type lvp lvp))
  (let ((gfx (lvp-gfx lvp)) (mask (pm4-reg lvp +cb-target-mask+)) (n 0))
    (declare (type u32 mask n))
    (dotimes (i 8)
      (let ((base (pm4-reg lvp (+ +cb-color0-base+ (* i +cb-color-stride+)))))
        (when (and (/= base 0) (/= (ldb (byte 4 (* 4 i)) mask) 0))
          (setq n (1+ i)))
        (setf (gs color-target i format) (if (= base 0) 0 (lvp-target-format lvp i))
              (gs attachment i address) (ash base 8)
              (gs attachment i pitch) (* 4 (lvp-target-pitch lvp i))
              (gs attachment i layout) (gfx-code texture-layout linear))
        ;; CB_BLENDi_CONTROL: ENABLE [30], SEPARATE_ALPHA [29], factors and functions; CB_TARGET_MASK's nibble
        (let* ((b (pm4-reg lvp (+ +cb-blend0-control+ i))) (sep (ldb (byte 1 29) b)))
          (setf (gs blend i enable) (ldb (byte 1 30) b)
                (gs blend i src-color) (lvp-blend-factor (ldb (byte 5 0) b))
                (gs blend i color-op) (lvp-blend-op (ldb (byte 3 5) b))
                (gs blend i dst-color) (lvp-blend-factor (ldb (byte 5 8) b))
                (gs blend i src-alpha) (lvp-blend-factor (ldb (byte 5 (if (= sep 1) 16 0)) b))
                (gs blend i alpha-op) (lvp-blend-op (ldb (byte 3 (if (= sep 1) 21 5)) b))
                (gs blend i dst-alpha) (lvp-blend-factor (ldb (byte 5 (if (= sep 1) 24 8)) b))
                (gs blend i write-mask) (ldb (byte 4 (* 4 i)) mask)))))
    (setf (gs color-target count) n
          (gs blend count) n
          ;; the rendering's size: target 0's (its pitch, its slice's rows)
          (gs pass width) (if (= n 0) 0 (lvp-target-pitch lvp 0))
          (gs pass height) (if (= n 0) 0 (lvp-target-height lvp 0)))
    ;; viewport 0: PA_CL_VTE_CNTL's enables (VPORT_X_SCALE_ENA [0], X_OFFSET [1], Y_SCALE [2], Y_OFFSET [3],
    ;; Z_SCALE [4], Z_OFFSET [5]: a disabled scale is 1, offset 0); PA_CL_CLIP_CNTL.DX_CLIP_SPACE_DEF [19]
    ;; 0: z in [-w, w], the depth range centred on the offset (shadPS4 vk_rasterizer.cpp
    ;; UpdateViewportScissorState, after radv [SHADPS4])
    (let* ((vte (pm4-reg lvp +pa-cl-vte-cntl+))
           (x (if (logbitp 0 vte) (bits-f32 (pm4-reg lvp +pa-cl-vport-xscale+)) 1.0))
           (xo (if (logbitp 1 vte) (bits-f32 (pm4-reg lvp (+ +pa-cl-vport-xscale+ 1))) 0.0))
           (y (if (logbitp 2 vte) (bits-f32 (pm4-reg lvp (+ +pa-cl-vport-xscale+ 2))) 1.0))
           (yo (if (logbitp 3 vte) (bits-f32 (pm4-reg lvp (+ +pa-cl-vport-xscale+ 3))) 0.0))
           (z (if (logbitp 4 vte) (bits-f32 (pm4-reg lvp (+ +pa-cl-vport-xscale+ 4))) 1.0))
           (zo (if (logbitp 5 vte) (bits-f32 (pm4-reg lvp (+ +pa-cl-vport-xscale+ 5))) 0.0))
           (dx (logbitp 19 (pm4-reg lvp +pa-cl-clip-cntl+))))
      (declare (type u32 vte))
      (setf (gs viewport count) 1
            (gs viewport 0 x) (- xo x) (gs viewport 0 width) (* 2.0 x)
            (gs viewport 0 y) (- yo y) (gs viewport 0 height) (* 2.0 y)
            (gs viewport 0 min-depth) (if dx zo (- zo z)) (gs viewport 0 max-depth) (+ zo z)))
    ;; scissor 0: the screen scissor, the window and generic scissors moved by the window offset
    ;; (PA_SC_WINDOW_OFFSET: x [15:0], y [31:16], signed) unless PA_SC_WINDOW_SCISSOR_TL's
    ;; WINDOW_OFFSET_DISABLE [31], and viewport 0's scissor when PA_SC_MODE_CNTL_0.VPORT_SCISSOR_ENABLE [1],
    ;; intersected, negative corners at 0 (shadPS4 regs.h GetCombinedScissor [SHADPS4])
    (let* ((off (pm4-reg lvp +pa-sc-window-offset+))
           (on (not (logbitp 31 (pm4-reg lvp +pa-sc-window-scissor-tl+))))
           (ox (if on (sext 16 (ldb (byte 16 0) off)) 0)) (oy (if on (sext 16 (ldb (byte 16 16) off)) 0))
           (x0 0) (y0 0) (x1 16384) (y1 16384))
      (declare (type s32 ox oy x0 y0 x1 y1) (type u32 off))
      (macrolet ((cut (tl-form br-form dx dy)
                   `(let ((tl ,tl-form) (br ,br-form))
                      (declare (type u32 tl br))
                      (setq x0 (max x0 (+ (ldb (byte 15 0) tl) ,dx)) y0 (max y0 (+ (ldb (byte 15 16) tl) ,dy))
                            x1 (min x1 (+ (ldb (byte 15 0) br) ,dx)) y1 (min y1 (+ (ldb (byte 15 16) br) ,dy))))))
        (cut (pm4-reg lvp +pa-sc-screen-scissor-tl+) (pm4-reg lvp +pa-sc-screen-scissor-br+) 0 0)
        (cut (pm4-reg lvp +pa-sc-window-scissor-tl+) (pm4-reg lvp +pa-sc-window-scissor-br+) ox oy)
        (cut (pm4-reg lvp +pa-sc-generic-scissor-tl+) (pm4-reg lvp +pa-sc-generic-scissor-br+) ox oy)
        (when (logbitp 1 (pm4-reg lvp +pa-sc-mode-cntl-0+))
          (cut (pm4-reg lvp +pa-sc-vport-scissor-0-tl+) (pm4-reg lvp (+ +pa-sc-vport-scissor-0-tl+ 1)) 0 0)))
      (setq x0 (max x0 0) y0 (max y0 0))
      (setf (gs scissor count) 1
            (gs scissor 0 x) x0 (gs scissor 0 y) y0
            (gs scissor 0 width) (max 0 (- x1 x0)) (gs scissor 0 height) (max 0 (- y1 y0))))
    ;; depth (DB_Z_INFO FORMAT [1:0]; DB_Z_WRITE_BASE >> 8; DB_DEPTH_SIZE PITCH_TILE_MAX [10:0], pitch / 8
    ;; - 1; DB_DEPTH_CONTROL STENCIL_ENABLE [0], Z_ENABLE [1], Z_WRITE_ENABLE [2], ZFUNC [6:4]) and
    ;; culling (PA_SU_SC_MODE_CNTL CULL_FRONT [0], CULL_BACK [1], FACE [2]: 1 clockwise front), as
    ;; sid.h and shadPS4's regs_depth.h, regs_primitive.h [SHADPS4]
    (let* ((zi (pm4-reg lvp +db-z-info+)) (dc (pm4-reg lvp +db-depth-control+))
           (st (ldb (byte 1 0) (pm4-reg lvp +db-stencil-info+)))
           (zbase (pm4-reg lvp +db-z-write-base+)) (zf (if (= zbase 0) 0 (gcn-depth-format (ldb (byte 2 0) zi) st)))
           (sc (pm4-reg lvp +pa-su-sc-mode-cntl+)))
      (declare (type u32 zi dc st zbase zf sc))
      (pm4-derive-stencil lvp (if (= zf 0) 0 st))
      (setf (gs depth-target format) zf (gs depth-target stencil-format) (if (= st 1) zf 0)
            (gs depth-attachment address) (ash zbase 8)
            (gs depth-attachment pitch) (* 8 (+ 1 (ldb (byte 11 0) (pm4-reg lvp +db-depth-size+))))
            (gs depth-attachment layout) (gfx-code texture-layout linear)
            (gs depth test) (if (= zf 0) 0 (ldb (byte 1 1) dc))
            (gs depth write) (if (= zf 0) 0 (ldb (byte 1 2) dc))
            (gs depth compare) (gcn-compare (ldb (byte 3 4) dc))
            (gs raster cull-mode) (ldb (byte 2 0) sc)
            (gs raster front-face) (if (logbitp 2 sc) (gfx-code front-face clockwise)
                                       (gfx-code front-face counter-clockwise))))
    (setf (gs primitive topology) (lvp-topology (pm4-reg lvp +vgt-primitive-type+))
          (gs program (gfx-code shade-stage vertex) identity) (ash (logior (pm4-reg lvp +spi-shader-pgm-lo-vs+)
                                           (ash (ldb (byte 8 0) (pm4-reg lvp (+ +spi-shader-pgm-lo-vs+ 1))) 32))
                                   8)
          (gs program (gfx-code shade-stage fragment) identity) (ash (logior (pm4-reg lvp +spi-shader-pgm-lo-ps+)
                                             (ash (ldb (byte 8 0) (pm4-reg lvp (+ +spi-shader-pgm-lo-ps+ 1))) 32))
                                     8)
          (gs index address) (lvp-index-base lvp)
          (gs index type) (if (= (lvp-index-type lvp) 1) (gfx-code index-type uint32) (gfx-code index-type uint16))))
  nil)

(defun int-of (v)
  "V rounded down, or -1 when out of range"
  (declare (type single-float v))
  (if (and (< v 1.0e9) (> v -1.0e9)) (floor v) -1))

(defun pm4-trace-draw (lvp)
  "at --log 2: one line per draw: count, topology, programs, target 0, viewport, scissor"
  (declare (type lvp lvp))
  (when (>= *fmt-verbose* 2)
    (let ((gfx (lvp-gfx lvp)))
      (say 2 "pm4: draw " (udec (lvp-draws lvp)) " n " (udec (lvp-draw-count lvp)) " idx " (udec (lvp-draw-index lvp))
           " prim " (hex (pm4-reg lvp +vgt-primitive-type+) 1)
           " vs " (hex (gs program (gfx-code shade-stage vertex) identity) 8) " ps " (hex (gs program (gfx-code shade-stage fragment) identity) 8)
           " rt0 " (hex (gs attachment 0 address) 8) " " (udec (lvp-target-pitch lvp 0)) "x" (udec (lvp-target-height lvp 0))
           " info " (hex (pm4-reg lvp (+ +cb-color0-base+ 4)) 8) " tile " (udec (ldb (byte 5 0) (pm4-reg lvp (+ +cb-color0-base+ 5))))
           " mask " (hex (pm4-reg lvp +cb-target-mask+) 1)
           " vp " (dec (int-of (gs viewport 0 x))) " " (dec (int-of (gs viewport 0 y)))
           " " (dec (int-of (gs viewport 0 width))) " " (dec (int-of (gs viewport 0 height)))
           " sc " (udec (gs scissor 0 width)) "x" (udec (gs scissor 0 height)))
      ;; the depth/stencil buffer: DB_Z_INFO, DB_STENCIL_INFO, DB_DEPTH_CONTROL, DB_RENDER_CONTROL, HTILE base
      (unless (= (pm4-reg lvp +db-z-write-base+) 0)
        (say 2 "pm4:   z " (hex (ash (pm4-reg lvp +db-z-write-base+) 8) 8) " info " (hex (pm4-reg lvp +db-z-info+) 8)
             " stencil " (hex (pm4-reg lvp #xA011) 8) " control " (hex (pm4-reg lvp +db-depth-control+) 8)
             " render " (hex (pm4-reg lvp #xA000) 1) " htile " (hex (ash (pm4-reg lvp #xA005) 8) 8)
             " clear " (hex (pm4-reg lvp #xA00B) 8) " " (hex (pm4-reg lvp #xA00A) 1)))))
  nil)

;;; ---- images and samplers: a T# and an S# as texture unit U --------------------------------------------
;;;
;;; T# (8 dwords) and S# (4) as [AMDCI] 8.2.5 (tables 8.11, 8.12) and shadPS4's
;;; src/video_core/amdgpu/resource.h (Image, Sampler) [SHADPS4] lay them out:
;;;   T# 0 BASE_ADDRESS >> 8 [31:0]; 1 BASE_ADDRESS_HI [5:0], DATA_FORMAT [25:20], NUM_FORMAT [29:26];
;;;      2 WIDTH-1 [13:0], HEIGHT-1 [27:14]; 3 DST_SEL_X..W [11:0] (3 bits each: 0 zero, 1 one, 4..7
;;;      X..W), BASE_LEVEL [15:12], LAST_LEVEL [19:16], TILING_INDEX [24:20], TYPE [31:28] (8 1D,
;;;      9 2D, 10 3D, 11 cube, 12 1D array, 13 2D array); 4 DEPTH-1 [12:0], PITCH-1 [26:13]
;;;   S# 0 CLAMP_X/Y/Z [8:0] (3 bits each), MAX_ANISO_RATIO [11:9], DEPTH_COMPARE_FUNC [14:12],
;;;      FORCE_UNNORMALIZED [15]; 1 MIN_LOD [11:0], MAX_LOD [23:12] (u4.8); 2 LOD_BIAS [13:0] (s5.8),
;;;      XY_MAG_FILTER [21:20], XY_MIN_FILTER [23:22], MIP_FILTER [27:26]; 3 BORDER_COLOR_TYPE [31:30]
;;; Only the base level is a level of the unit (LEVELS 1): the levels of a tiled texture lie where
;;; addrlib's padding puts them (TODO).

(defun gcn-dst-sel (s)
  "a DST_SEL as a canonical component swizzle"
  (declare (type u32 s))
  (case s
    (0 (gfx-code component-swizzle zero)) (1 (gfx-code component-swizzle one))
    (4 (gfx-code component-swizzle r)) (5 (gfx-code component-swizzle g)) (6 (gfx-code component-swizzle b))
    (7 (gfx-code component-swizzle a))
    (otherwise (gfx-code component-swizzle zero))))

(defun gcn-clamp (c)
  "an S#'s CLAMP_* as the canonical address mode"
  (declare (type u32 c))
  (case c
    (0 (gfx-code address-mode repeat)) (1 (gfx-code address-mode mirrored-repeat))
    (2 (gfx-code address-mode clamp-to-edge)) (3 (gfx-code address-mode mirror-clamp-to-edge))
    ((5 7) (gfx-code address-mode mirror-once-clamp-to-border))
    (otherwise (gfx-code address-mode clamp-to-border))))

(defun gcn-compare (f)
  "DEPTH_COMPARE_FUNC (never less equal lequal greater notequal gequal always)"
  (declare (type u32 f))
  (case f
    (1 (gfx-code compare-op less)) (2 (gfx-code compare-op equal)) (3 (gfx-code compare-op less-or-equal))
    (4 (gfx-code compare-op greater)) (5 (gfx-code compare-op not-equal))
    (6 (gfx-code compare-op greater-or-equal)) (7 (gfx-code compare-op always))
    (otherwise (gfx-code compare-op never))))

(defun pm4-derive-sampler (gfx u s0 s1 s2 s3 shadow use-mip)
  "populate sampler U (and texture U unnormalized) of GFX from S# words S0..S3"
  (declare (type gfx gfx) (type u8 u) (type u32 s0 s1 s2 s3) (type u1 shadow use-mip))
  (setf (gs texture u unnormalized) (ldb (byte 1 15) s0)
        (gs sampler u address-u) (gcn-clamp (ldb (byte 3 0) s0))
        (gs sampler u address-v) (gcn-clamp (ldb (byte 3 3) s0))
        (gs sampler u address-w) (gcn-clamp (ldb (byte 3 6) s0))
        (gs sampler u mag-filter) (if (logbitp 20 s2) (gfx-code filter linear) (gfx-code filter nearest))
        (gs sampler u min-filter) (if (logbitp 22 s2) (gfx-code filter linear) (gfx-code filter nearest))
        (gs sampler u mipmap-mode) (if (= use-mip 0)
                                       (gfx-code mipmap-mode none)
                                       (case (ldb (byte 2 26) s2)
                                         (0 (gfx-code mipmap-mode none)) (1 (gfx-code mipmap-mode nearest))
                                         (otherwise (gfx-code mipmap-mode linear))))
        (gs sampler u lod-bias) (if (= use-mip 0) 0.0 (/ (float (sext 14 (ldb (byte 14 0) s2)) 1.0) 256.0))
        (gs sampler u min-lod) (if (= use-mip 0) 0.0 (/ (float (ldb (byte 12 0) s1) 1.0) 256.0))
        (gs sampler u max-lod) (/ (float (ldb (byte 12 12) s1) 1.0) 256.0)
        (gs sampler u anisotropy) (if (and (= use-mip 1) (logbitp 21 s2))
                                      (float (ash 1 (min 4 (ldb (byte 3 9) s0))) 1.0) 1.0)
        (gs sampler u compare-enable) shadow
        (gs sampler u compare) (gcn-compare (ldb (byte 3 12) s0)))
  ;; BORDER_COLOR_TYPE: transparent black, opaque black, white (custom: from a table, TODO: black)
  (let ((b (ldb (byte 2 30) s3)))
    (setf (gs sampler u border-r) (if (= b 2) 1.0 0.0) (gs sampler u border-g) (if (= b 2) 1.0 0.0)
          (gs sampler u border-b) (if (= b 2) 1.0 0.0) (gs sampler u border-a) (if (or (= b 1) (= b 2)) 1.0 0.0)))
  nil)

(defun gcn-derive-image (gfx u img base shadow)
  "texture unit U and sampler U of GFX from the T# at IMG[BASE..BASE+7] (a walk's 16 images of 12 dwords,
   src/isel/amdgrv.lisp) and the S# after it; SHADOW 1
   for a depth-compare sample -> 1, or 0 when the T# is not a texture this describes"
  (declare (type gfx gfx) (type u8 u) (type (simple-array u32 (192)) img) (type u32 base) (type u1 shadow))
  (let* ((t0 (aref img base)) (t1 (aref img (1+ base))) (t2 (aref img (+ base 2))) (t3 (aref img (+ base 3)))
         (t4 (aref img (+ base 4)))
         (s0 (aref img (+ base 8))) (s1 (aref img (+ base 9))) (s2 (aref img (+ base 10))) (s3 (aref img (+ base 11)))
         (ty (ldb (byte 4 28) t3)) (nfmt (ldb (byte 4 26) t1))
         (code (gcn-texture-format (ldb (byte 6 20) t1) nfmt))
         (tile (ldb (byte 5 20) t3)))
    (declare (type u32 t0 t1 t2 t3 t4 s0 s1 s2 s3 ty nfmt code tile))
    (setf (gs texture u enable) 0)
    (when (or (= code 0) (< ty 8) (= ty 11) (> ty 13))
      (return-from gcn-derive-image 0))           ; cube maps and MSAA images: TODO
    (setf (gs texture u enable) 1
          (gs texture u kind) (cond ((= ty 10) (gfx-code texture-kind d3))
                                    ((= shadow 1) (gfx-code texture-kind d2-shadow))
                                    (t (gfx-code texture-kind d2)))
          (gs texture u format) code
          (gs texture u address) (ash (logior t0 (ash (ldb (byte 6 0) t1) 32)) 8)
          (gs texture u layout) (if (<= (tile-mode-array-mode tile) 1) (gfx-code texture-layout linear)
                                    (gfx-code texture-layout amd-tiled))
          (gs texture u tile-mode) tile
          (gs texture u width) (+ 1 (ldb (byte 14 0) t2))
          (gs texture u height) (if (or (= ty 8) (= ty 12)) 1 (+ 1 (ldb (byte 14 14) t2)))
          (gs texture u depth) (if (= ty 10) (+ 1 (ldb (byte 13 0) t4)) 1)
          (gs texture u pitch) (+ 1 (ldb (byte 14 13) t4))
          (gs texture u levels) 1
          (gs texture u swizzle-r) (gcn-dst-sel (ldb (byte 3 0) t3))
          (gs texture u swizzle-g) (gcn-dst-sel (ldb (byte 3 3) t3))
          (gs texture u swizzle-b) (gcn-dst-sel (ldb (byte 3 6) t3))
          (gs texture u swizzle-a) (gcn-dst-sel (ldb (byte 3 9) t3))
          (gs texture u srgb) (if (= nfmt 9) 7 0))
    (pm4-derive-sampler gfx u s0 s1 s2 s3 shadow 1)
    1))

(defun pm4-rdna-derive-image (gfx u img base fmt-pair sw-ok)
  "gfx10 T#/S# at IMG[BASE..BASE+11] into texture/sampler U of GFX (FMT-PAIR from rdna-desc-format,
   SW-OK 1 when SW_MODE is uploadable) -> SW_MODE + 1 or 0"
  (declare (type gfx gfx) (type u8 u) (type (simple-array u32 (192)) img) (type u32 base fmt-pair sw-ok))
  (let* ((t0 (aref img base)) (t1 (aref img (1+ base))) (t2 (aref img (+ base 2))) (t3 (aref img (+ base 3)))
         (t4 (aref img (+ base 4)))
         (s0 (aref img (+ base 8))) (s1 (aref img (+ base 9))) (s2 (aref img (+ base 10))) (s3 (aref img (+ base 11)))
         (code (gcn-texture-format (ldb (byte 6 0) fmt-pair) (ldb (byte 4 8) fmt-pair)))
         (ty (ldb (byte 4 28) t3)) (sw (ldb (byte 5 20) t3))
         (side (gcn-format-block-side code)) (gbytes (gcn-format-bytes code))
         (raw-w (+ 1 (logior (ldb (byte 2 30) t1) (ash (ldb (byte 12 0) t2) 2))))
         (raw-h (if (= ty 8) 1 (+ 1 (ldb (byte 14 14) t2))))
         (t4-pitch (ldb (byte 14 0) t4))
         (raw-pitch (if (and (= sw 0) (/= t4-pitch 0)) (max (+ 1 t4-pitch) raw-w) raw-w))
         (max-lvls 1))
    (declare (type u32 t0 t1 t2 t3 t4 s0 s1 s2 s3 code ty sw side gbytes raw-w raw-h t4-pitch raw-pitch max-lvls))
    (let ((m (max raw-w raw-h)))
      (declare (type u32 m))
      (loop while (> m 1) do (setq m (ash m -1) max-lvls (1+ max-lvls))))
    (let* ((base-lvl (if (= sw 0) (min (ldb (byte 4 12) t3) (- max-lvls 1)) 0))
           (last-lvl (ldb (byte 4 16) t3))
           (raw-levels (if (>= last-lvl base-lvl) (+ 1 (- last-lvl base-lvl)) 1))
           (levels (if (= sw 0) (min raw-levels (- max-lvls base-lvl)) 1))
           (w (max 1 (ash raw-w (- base-lvl))))
           (h (max 1 (ash raw-h (- base-lvl))))
           (addr (ash (logior t0 (ash (ldb (byte 8 0) t1) 32)) 8))
           (pitch (if (and (= sw 0) (= base-lvl 0)) raw-pitch w)))
      (declare (type u32 base-lvl last-lvl raw-levels levels w h pitch) (type u64 addr))
      ;; Advance base address past mip levels 0..base-lvl-1 when BASE_LEVEL > 0 (linear sw = 0 only;
      ;; GFX10 tiled surfaces clamp to level 0 since tiled mip offsets use macro-tile alignment).
      (dotimes (k base-lvl)
        (let* ((lw (max 1 (ash raw-w (- k)))) (lh (max 1 (ash raw-h (- k))))
               (lp (if (= k 0) raw-pitch lw))
               (lwb (floor (+ lp side -1) side)) (lhb (floor (+ lh side -1) side))
               (row-b (* 256 (floor (+ (* (the u64 lwb) gbytes) 255) 256)))
               (lbytes (* row-b lhb)))
          (declare (type u32 lw lh lp lwb lhb) (type u64 row-b lbytes))
          (setq addr (wrap 64 (+ addr lbytes)))))
      (setf (gs texture u enable) 0
            (gs texture u kind) (gfx-code texture-kind d2)
            (gs texture u format) code
            (gs texture u address) addr
            (gs texture u layout) (gfx-code texture-layout linear)
            (gs texture u tile-mode) sw
            (gs texture u width) w
            (gs texture u height) h
            (gs texture u depth) 1 (gs texture u pitch) pitch (gs texture u levels) levels
            (gs texture u swizzle-r) (gcn-dst-sel (ldb (byte 3 0) t3))
            (gs texture u swizzle-g) (gcn-dst-sel (ldb (byte 3 3) t3))
            (gs texture u swizzle-b) (gcn-dst-sel (ldb (byte 3 6) t3))
            (gs texture u swizzle-a) (gcn-dst-sel (ldb (byte 3 9) t3))
            (gs texture u srgb) (if (= (ldb (byte 4 8) fmt-pair) 9) 7 0))
      (pm4-derive-sampler gfx u s0 s1 s2 s3 0 (if (> levels 1) 1 0))
      (if (and (/= code 0) (or (= ty 8) (= ty 9)) (= sw-ok 1) (or (= side 1) (= side 4))
               (or (= gbytes 1) (= gbytes 2) (= gbytes 4) (= gbytes 8) (= gbytes 16)))
          (progn (setf (gs texture u enable) 1) (1+ sw))
          0))))

(defun pm4-index (lvp k)
  "index K of LVP's draw (after DRAW_INDEX_OFFSET_2), 16 or 32-bit as VGT_INDEX_TYPE"
  (declare (type lvp lvp) (type u32 k))
  (let ((i (+ k (lvp-draw-first lvp))))
    (declare (type u32 i))
    (if (= (lvp-index-type lvp) 1) (mem-read 32 (wrap 32 (+ (lvp-index-base lvp) (* 4 i))) :le)
        (mem-read 16 (wrap 32 (+ (lvp-index-base lvp) (* 2 i))) :le))))

(defun pm4-texture-geometry (g u)
  "level-0 blocks across (low 32) and rows (high 32), aligned for the tile mode"
  (declare (type gfx g) (type u8 u))
  (let* ((code (gfx-ref g texture u format)) (side (gcn-format-block-side code))
         (bits (* 8 (gcn-format-bytes code))) (mode (gfx-ref g texture u tile-mode))
         (pa (tile-pitch-align mode bits)) (ha (tile-height-align mode bits))
         (pitch (floor (+ (max (gfx-ref g texture u pitch) (gfx-ref g texture u width)) side -1) side))
         (rows (floor (+ (gfx-ref g texture u height) side -1) side)))
    (declare (type u32 code side bits mode pa ha pitch rows))
    (when (= (gfx-ref g texture u layout) (gfx-code texture-layout amd-tiled))
      (setq pitch (* pa (floor (+ pitch pa -1) pa)) rows (* ha (floor (+ rows ha -1) ha))))
    (logior pitch (ash rows 32))))

(defun pm4-depth-clear-aspects (lvp g has-depth &optional (gfx10 0))
  "depth/stencil clear aspects (bit 1 depth, bit 2 stencil) from DB_RENDER_CONTROL and HTILE fast-clear.
   On gfx10 (GFX10=1), DB_Z_INFO bit 28 is TILE_SURFACE_ENABLE, bit 29 is ALLOW_EXPCLEAR, and
   HTILE base includes #xA01E (DB_HTILE_DATA_BASE_HI)."
  (declare (type lvp lvp) (type gfx g) (type u32 has-depth gfx10))
  (let* ((rc (pm4-reg lvp #xA000)) (zi (pm4-reg lvp +db-z-info+))
         (has-stencil (/= (gfx-ref g depth-target stencil-format) 0))
         (htile-en (if (= gfx10 0) (logbitp 29 zi) (and (logbitp 28 zi) (logbitp 29 zi))))
         (htile-base (if (= gfx10 0)
                         (ash (pm4-reg lvp #xA005) 8)
                         (ash (logior (pm4-reg lvp #xA005)
                                      (ash (ldb (byte 8 0) (pm4-reg lvp #xA01E)) 32))
                              8)))
         (fast (and (/= has-depth 0) htile-en (= (pm4-meta-take lvp htile-base) 1))))
    (declare (type u32 rc zi) (type u64 htile-base))
    (logior (if (or fast (and (logbitp 0 rc) (/= has-depth 0) (= (gfx-ref g depth test) 1) (= (gfx-ref g depth write) 1))) 2 0)
            (if (and has-stencil (/= has-depth 0) (or fast (logbitp 1 rc))) 4 0))))

(defun pm4-ps-cntl-fill (lvp base cntl)
  "copy 32 SPI_PS_INPUT_CNTL_* registers from BASE into CNTL -> FNV-1a hash"
  (declare (type lvp lvp) (type u32 base) (type (simple-array u32 (32)) cntl))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (dotimes (i 32 h)
      (let ((v (pm4-reg lvp (+ base i))))
        (declare (type u32 v))
        (setf (aref cntl i) v)
        (setq h (wrap 64 (* (logxor h v) #x100000001B3)))))))

(defun pm4-user-sgprs (lvp rsrc2)
  "user SGPR count from SPI_SHADER_PGM_RSRC2 register RSRC2: USER_SGPR [5:1] and USER_SGPR_MSB [27]"
  (declare (type lvp lvp) (type u32 rsrc2))
  (let ((v (pm4-reg lvp rsrc2)))
    (declare (type u32 v))
    (min 32 (logior (ldb (byte 5 1) v) (ash (ldb (byte 1 27) v) 5)))))

(defun pm4-rdna-derive-target (lvp g)
  "gfx10 colour targets 0..7 (CB_COLOR*_BASE/BASE_EXT/ATTRIB2/CB_TARGET_MASK) and depth/stencil target
   (DB_Z_WRITE_BASE/HI, DB_Z_INFO, DB_STENCIL_INFO, DB_DEPTH_CONTROL, DB_DEPTH_SIZE_XY) into G"
  (declare (type lvp lvp) (type gfx g))
  (let ((mask (pm4-reg lvp +cb-target-mask+)) (n 0) (pw 0) (ph 0))
    (declare (type u32 mask n pw ph))
    (dotimes (i 8)
      (let* ((base (logior (pm4-reg lvp (+ +cb-color0-base+ (* i +cb-color-stride+)))
                           (ash (ldb (byte 8 0) (pm4-reg lvp (+ #xA390 i))) 32)))
             (a2 (pm4-reg lvp (+ #xA3B0 i)))
             (on (and (/= base 0) (/= (ldb (byte 4 (* 4 i)) mask) 0)))
             (w (+ 1 (ldb (byte 14 14) a2))) (h (+ 1 (ldb (byte 14 0) a2))))
        (declare (type u64 base) (type u32 a2 w h))
        (when on
          (setq n (1+ i))
          (when (= pw 0) (setq pw w ph h)))
        (let* ((fmt (if on (lvp-target-format lvp i) 0))
               (bpp (if (/= fmt 0) (gcn-format-bytes fmt) 4)))
          (declare (type u32 fmt bpp))
          (setf (gfx-ref g color-target i format) fmt
                (gfx-ref g attachment i address) (ash base 8)
                (gfx-ref g attachment i pitch) (* bpp w)))))
    (let* ((zbase (logior (pm4-reg lvp +db-z-write-base+)
                          (ash (ldb (byte 8 0) (pm4-reg lvp #xA01C)) 32)))
           (zi (pm4-reg lvp +db-z-info+)) (st (ldb (byte 1 0) (pm4-reg lvp +db-stencil-info+)))
           (dc (pm4-reg lvp +db-depth-control+))
           (zfmt-bits (ldb (byte 2 0) zi))
           (zf (if (= zbase 0) 0 (gcn-depth-format zfmt-bits st)))
           (dbpp (if (= zfmt-bits 1) 2 4))
           (dsize (pm4-reg lvp #xA007))
           (dw (+ 1 (ldb (byte 14 0) dsize))) (dh (+ 1 (ldb (byte 14 16) dsize))))
      (declare (type u64 zbase) (type u32 zi st dc zfmt-bits zf dbpp dsize dw dh))
      (pm4-derive-stencil lvp (if (= zf 0) 0 st))
      (setf (gfx-ref g color-target count) n (gfx-ref g blend count) n
            (gfx-ref g pass width) (if (> pw 0) pw (if (/= zf 0) dw 0))
            (gfx-ref g pass height) (if (> ph 0) ph (if (/= zf 0) dh 0))
            (gfx-ref g depth-target format) zf
            (gfx-ref g depth-target stencil-format) (if (= st 1) zf 0)
            (gfx-ref g depth-attachment address) (ash zbase 8)
            (gfx-ref g depth-attachment pitch) (* dbpp dw)
            (gfx-ref g depth-attachment layout) (gfx-code texture-layout linear)
            (gfx-ref g depth test) (if (= zf 0) 0 (ldb (byte 1 1) dc))
            (gfx-ref g depth write) (if (= zf 0) 0 (ldb (byte 1 2) dc))
            (gfx-ref g depth compare) (gcn-compare (ldb (byte 3 4) dc)))))
  nil)

(defun pm4-rdna-derive-viewport (lvp g)
  "gfx10 viewport 0 from PA_CL_VPORT_XSCALE.. always (PA_CL_VTE_CNTL ignored, DX_CLIP_SPACE_DEF [19])"
  (declare (type lvp lvp) (type gfx g))
  (macrolet ((f (i) `(bits-f32 (pm4-reg lvp (+ #xA10F ,i)))))
    (let ((x (f 0)) (xo (f 1)) (y (f 2)) (yo (f 3)) (z (f 4)) (zo (f 5))
          (dx (logbitp 19 (pm4-reg lvp #xA204))))
      (setf (gfx-ref g viewport count) 1
            (gfx-ref g viewport 0 x) (- xo x) (gfx-ref g viewport 0 width) (* 2.0 x)
            (gfx-ref g viewport 0 y) (- yo y) (gfx-ref g viewport 0 height) (* 2.0 y)
            (gfx-ref g viewport 0 min-depth) (if dx zo (- zo z)) (gfx-ref g viewport 0 max-depth) (+ zo z))))
  nil)
