;;;; msaashade.lisp - Host-neutral core:grv MSAA pack, unpack, and resolve fragment shaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowers Maxwell-compatible MSAA <-> single-sampled grid pack/unpack and multisample resolve
;;;; fragment shaders into host-neutral core:grv RVSDG graphs so Vulkan (grvspv), DX12 (grvdxil),
;;;; and Metal (mtlgrv) all share one formalization without per-host shader duplication.
;;;;
;;;; Guest sample layout (envytools docs/hw/memory/g80-surface.rst):
;;;;   A W x H multisampled target with X x Y samples (MS2 2x1: lg=(1,0), MS4 2x2: lg=(1,1),
;;;;   MS8 4x2: lg=(2,1)) is laid out in guest memory as a (W << lg_x) x (H << lg_y) single-sampled grid:
;;;;     2x [2x1]: 0=(0,0), 1=(1,0)
;;;;     4x [2x2]: 0=(0,0), 1=(1,0), 2=(0,1), 3=(1,1)
;;;;     8x [4x2]: 0=(0,0), 1=(1,0), 2=(0,1), 3=(1,1), 4=(2,0), 5=(3,0), 6=(2,1), 7=(3,1)
;;;;   Unified pack/unpack formulas (mx = (1 << lg_x) - 1, my = (1 << lg_y) - 1):
;;;;     pack:   x = ((S & 1) | ((S >> 1) & 2)) & mx,  y = (S >> 1) & my
;;;;     unpack: S = (tx & 1) | ((ty & my) << 1) | ((tx & mx & 2) << 1)
;;;;
;;;; Graph binding contract (shared by grvrun, grvspv, grvdxil, and mtlgrv):
;;;;   cbank 0   u32 words: 0 = lg_x (0..2), 1 = lg_y (0..2), 2 = y0 (row-band offset for unpack)
;;;;   tex   0   2DMS image (flags=8, what=1 texelFetch) for unpack & resolve;
;;;;             2D   image (flags=0, what=1 texelFetch) for pack
;;;;   input 0   BuiltIn FragCoord
;;;;   input 1   BuiltIn SampleId (pack graphs only)
;;;;   output 0  colour 0 (depth-p = 0) or BuiltIn FragDepth (depth-p = 1)

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+msaa-resolve-average+ +msaa-resolve-sample0+
            +msaa-resolve-min-depth+ +msaa-resolve-max-depth+
            msaa-layout-log2
            msaa-unpack-fp-iface msaa-unpack-fp-graph
            msaa-pack-fp-iface msaa-pack-fp-graph
            msaa-resolve-fp-iface msaa-resolve-fp-graph)))

(defconstant +msaa-resolve-average+   0 "float RGBA box-filter average across all N samples")
(defconstant +msaa-resolve-sample0+   1 "bit-exact sample 0 copy (raw uint/sint color or depth)")
(defconstant +msaa-resolve-min-depth+ 2 "minimum depth across all N samples -> FragDepth")
(defconstant +msaa-resolve-max-depth+ 3 "maximum depth across all N samples -> FragDepth")

(defun msaa-layout-log2 (samples)
  "Map MSAA sample count SAMPLES (2, 4, 8) to Maxwell grid log2 factors -> (values lg-x lg-y).
   Returns (values 0 0) for unsupported sample counts (including 16x)."
  (declare (type u32 samples))
  (case samples
    (2  (values 1 0))
    (4  (values 1 1))
    (8  (values 2 1))
    (otherwise (values 0 0))))

(defun msaag-u (k)
  (declare (type u32 k))
  (grv "const" :imm k))

(defun msaag-cb (word)
  (declare (type u32 word))
  (grv "cbank" (msaag-u word) :imm 0))

(defun msaag-fetch (ix iy sample-or-lod ms-p)
  "Texel fetch (what=1) from unit 0 (2DMS when MS-P /= 0, else 2D) at (IX, IY, SAMPLE-OR-LOD)."
  (declare (type u32 ix iy sample-or-lod ms-p))
  (grv-stage 0 ix)
  (grv-stage 1 iy)
  (grv-stage 2 (msaag-u 0))
  (grv-stage 3 sample-or-lod)
  (grv-sample 0 (gfx-code shade-dim dim-2d) (gfx-code shade-lod explicit)
              (if (/= ms-p 0) #x108 #x100) 4))

(defun msaag-emit-out (st smp depth-p)
  "Emit FragDepth (DEPTH-P /= 0) or RGBA color 0 outputs from fetch node SMP -> updated state."
  (declare (type u32 st smp depth-p))
  (if (/= depth-p 0)
      (grv "output" st (grv-out smp 0 +grv-u32+) :imm 0)
      (let ((s st))
        (declare (type u32 s))
        (dotimes (c 4 s)
          (setq s (grv "output" s (grv-out smp c +grv-u32+) :imm c))))))

(defun msaa-unpack-fp-iface (f depth-p)
  "Populate SHADE-IFACE F for MSAA unpack (2DMS -> 2D guest grid, color or depth)."
  (declare (type shade-iface f) (type u32 depth-p))
  (shade-iface-reset f (gfx-code shade-stage fragment))
  (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
  (shade-iface-output f 0 (if (/= depth-p 0) (gfx-code shade-slot depth) (gfx-code shade-slot color)) 0)
  nil)

(defun msaa-unpack-fp-graph (depth-p)
  "Build host-neutral core:grv MSAA unpack fragment graph (2DMS -> 2D guest grid) -> 1 ok, 0 full."
  (declare (type u32 depth-p))
  (grv-reset)
  (let* ((st (grv "state0" :imm 0))
         (c1 (msaag-u 1))
         (c2 (msaag-u 2))
         (lgx (msaag-cb 0))
         (lgy (msaag-cb 1))
         (y0 (msaag-cb 2))
         (tx (grv "f2i" (grv "input" :imm 0)))
         (ty (grv "add" (grv "f2i" (grv "input" :imm 1)) y0))
         (mx (grv "sub" (grv "shl" c1 lgx) c1))
         (my (grv "sub" (grv "shl" c1 lgy) c1))
         (s0 (grv "and" tx c1))
         (s1 (grv "shl" (grv "and" ty my) c1))
         (s2 (grv "shl" (grv "and" (grv "and" tx mx) c2) c1))
         (s  (grv "or" (grv "or" s0 s1) s2))
         (px (grv "shr" tx lgx))
         (py (grv "shr" ty lgy))
         (smp (msaag-fetch px py s 1)))
    (declare (type u32 st c1 c2 lgx lgy y0 tx ty mx my s0 s1 s2 s px py smp))
    (grv-root (msaag-emit-out st smp depth-p)))
  (if (= *grv-full* 0) 1 0))

(defun msaa-pack-fp-iface (f depth-p)
  "Populate SHADE-IFACE F for MSAA pack (2D guest grid -> 2DMS per-sample, color or depth)."
  (declare (type shade-iface f) (type u32 depth-p))
  (shade-iface-reset f (gfx-code shade-stage fragment))
  (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
  (shade-iface-input f 1 (gfx-code shade-slot sample-id) 0 0)
  (shade-iface-output f 0 (if (/= depth-p 0) (gfx-code shade-slot depth) (gfx-code shade-slot color)) 0)
  nil)

(defun msaa-pack-fp-graph (depth-p)
  "Build host-neutral core:grv MSAA pack fragment graph (2D guest grid -> 2DMS per-sample) -> 1 ok, 0 full."
  (declare (type u32 depth-p))
  (grv-reset)
  (let* ((st (grv "state0" :imm 0))
         (c0 (msaag-u 0))
         (c1 (msaag-u 1))
         (c2 (msaag-u 2))
         (lgx (msaag-cb 0))
         (lgy (msaag-cb 1))
         (px (grv "f2i" (grv "input" :imm 0)))
         (py (grv "f2i" (grv "input" :imm 1)))
         (sid (grv "input" :imm 4))
         (mx (grv "sub" (grv "shl" c1 lgx) c1))
         (my (grv "sub" (grv "shl" c1 lgy) c1))
         (s-hi (grv "shr" sid c1))
         (atx (grv "and" (grv "or" (grv "and" sid c1) (grv "and" s-hi c2)) mx))
         (aty (grv "and" s-hi my))
         (tx (grv "add" (grv "shl" px lgx) atx))
         (ty (grv "add" (grv "shl" py lgy) aty))
         (smp (msaag-fetch tx ty c0 0)))
    (declare (type u32 st c0 c1 c2 lgx lgy px py sid mx my s-hi atx aty tx ty smp))
    (grv-root (msaag-emit-out st smp depth-p)))
  (if (= *grv-full* 0) 1 0))

(defun msaa-resolve-fp-iface (f depth-p)
  "Populate SHADE-IFACE F for MSAA resolve (2DMS -> 2D single-sampled color or depth)."
  (declare (type shade-iface f) (type u32 depth-p))
  (shade-iface-reset f (gfx-code shade-stage fragment))
  (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
  (shade-iface-output f 0 (if (/= depth-p 0) (gfx-code shade-slot depth) (gfx-code shade-slot color)) 0)
  nil)

(defun msaa-resolve-fp-graph (samples mode)
  "Build host-neutral core:grv MSAA resolve fragment graph for SAMPLES (2, 4, 8) and MODE
   (+MSAA-RESOLVE-AVERAGE+, +MSAA-RESOLVE-SAMPLE0+, +MSAA-RESOLVE-MIN-DEPTH+, +MSAA-RESOLVE-MAX-DEPTH+)
   -> 1 ok, 0 unsupported or full."
  (declare (type u32 samples mode))
  (unless (or (= samples 2) (= samples 4) (= samples 8))
    (return-from msaa-resolve-fp-graph 0))
  (grv-reset)
  (let* ((st (grv "state0" :imm 0))
         (n samples)
         (px (grv "f2i" (grv "input" :imm 0)))
         (py (grv "f2i" (grv "input" :imm 1))))
    (declare (type u32 st n px py))
    (cond
      ((= mode +msaa-resolve-sample0+)
       (let ((smp (msaag-fetch px py (msaag-u 0) 1)))
         (declare (type u32 smp))
         (grv-root (msaag-emit-out st smp 0))))
      ((or (= mode +msaa-resolve-min-depth+) (= mode +msaa-resolve-max-depth+))
       (let* ((smp0 (msaag-fetch px py (msaag-u 0) 1))
              (acc (grv-out smp0 0 +grv-u32+)))
         (declare (type u32 smp0 acc))
         (do ((s 1 (+ s 1)))
             ((>= s n))
           (declare (type u32 s))
           (let* ((smp (msaag-fetch px py (msaag-u s) 1))
                  (d (grv-out smp 0 +grv-u32+)))
             (declare (type u32 smp d))
             (setq acc (if (= mode +msaa-resolve-min-depth+)
                           (grv "fmin" acc d)
                           (grv "fmax" acc d)))))
         (grv-root (grv "output" st acc :imm 0))))
      (t ; +msaa-resolve-average+
       (let* ((smp0 (msaag-fetch px py (msaag-u 0) 1))
              (r (grv-out smp0 0 +grv-u32+))
              (g (grv-out smp0 1 +grv-u32+))
              (b (grv-out smp0 2 +grv-u32+))
              (a (grv-out smp0 3 +grv-u32+))
              (inv-bits (case n
                          (2  #x3F000000) ; 1/2
                          (4  #x3E800000) ; 1/4
                          (otherwise #x3E000000))) ; 1/8
              (inv (msaag-u inv-bits)))
         (declare (type u32 smp0 r g b a inv-bits inv))
         (do ((s 1 (+ s 1)))
             ((>= s n))
           (declare (type u32 s))
           (let ((smp (msaag-fetch px py (msaag-u s) 1)))
             (declare (type u32 smp))
             (setq r (grv "fadd" r (grv-out smp 0 +grv-u32+))
                   g (grv "fadd" g (grv-out smp 1 +grv-u32+))
                   b (grv "fadd" b (grv-out smp 2 +grv-u32+))
                   a (grv "fadd" a (grv-out smp 3 +grv-u32+)))))
         (setq st (grv "output" st (grv "fmul" r inv) :imm 0)
               st (grv "output" st (grv "fmul" g inv) :imm 1)
               st (grv "output" st (grv "fmul" b inv) :imm 2)
               st (grv "output" st (grv "fmul" a inv) :imm 3))
         (grv-root st)))))
  (if (= *grv-full* 0) 1 0))
