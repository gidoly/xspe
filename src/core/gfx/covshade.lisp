;;;; covshade.lisp - Host-neutral core:grv multisample coverage and MSAA pack/unpack/resolve fragment shaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Host-neutral core:grv RVSDG fragment graphs for multisample/TIR coverage emulation and
;;;; Maxwell-compatible MSAA <-> single-sampled grid pack/unpack and multisample resolve, shared
;;;; across Vulkan (grvspv), Direct3D 12 (grvdxil), Metal (mtlgrv), and CPU grvrun:
;;;;   - COV-BIT-FP-GRAPH / COV-BIT-FP-IFACE: writes uvec4(bit-mask, 0, 0, 0) to colour 0,
;;;;     optionally discarding pixels whose 2x2 FragCoord parity bit is outside phase-mask.
;;;;   - COV-RESOLVE-FP-GRAPH / COV-RESOLVE-FP-IFACE: fetches the uint coverage-mask image (unit 0)
;;;;     and n-ct scratch colour targets (units 1..n-ct), applies per-quadrant sample masks,
;;;;     optional alpha-to-coverage with 2x2 Bayer dithering, discards zero-coverage pixels,
;;;;     applies linear or table coverage modulation, alpha-to-one, and coverage-to-color, and
;;;;     writes outputs 0..n-ct-1.
;;;;   - MSAA-UNPACK-FP-GRAPH / MSAA-PACK-FP-GRAPH / MSAA-RESOLVE-FP-GRAPH (+ *-IFACE):
;;;;     MSAA <-> single-sampled guest grid pack/unpack (color & depth) and multisample resolve
;;;;     (average, sample0, min/max depth).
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
;;;; Graph binding contract (shared by all GPU backends and CPU grvrun):
;;;;   COV-BIT-FP-GRAPH:
;;;;     input   0      BuiltIn FragCoord (only read when (logand phase-mask #xF) /= #xF)
;;;;     output  0      colour 0 (uint bit-mask in x, 0 in yzw)
;;;;   COV-RESOLVE-FP-GRAPH:
;;;;     input   0      BuiltIn FragCoord
;;;;     tex     0      2D uint coverage mask image (texel fetch at (ix, iy), lod 0)
;;;;     tex     1..4   2D scratch colour targets 0..n-ct-1 (texel fetch at (ix, iy), lod 0)
;;;;     storage 1      read-only u32 word buffer (byte address = 4 * word):
;;;;                    0..3   per-quadrant sample masks (sm00, sm10, sm01, sm11)
;;;;                    4      sample count ns
;;;;                    5      flags (bit0=a2c, bit1=dither, bit2=a2o, bit3=mod-rgb,
;;;;                                  bit4=mod-a, bit5=mod-tab, bit6=c2c, bits7..9=cov-ct)
;;;;                    6..21  16 f32 modulation table entries
;;;;     output  0..3   resolved colour targets 0..n-ct-1
;;;;   MSAA-UNPACK / MSAA-PACK / MSAA-RESOLVE:
;;;;     cbank   0      u32 words: 0 = lg_x (0..2), 1 = lg_y (0..2), 2 = y0 (row-band offset for unpack)
;;;;     tex     0      2DMS image (flags=8, what=1 texelFetch) for unpack & resolve;
;;;;                    2D   image (flags=0, what=1 texelFetch) for pack
;;;;     input   0      BuiltIn FragCoord
;;;;     input   1      BuiltIn SampleId (pack graphs only)
;;;;     output  0      colour 0 (depth-p = 0) or BuiltIn FragDepth (depth-p = 1)

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(cov-bit-fp-iface cov-bit-fp-graph cov-resolve-fp-iface cov-resolve-fp-graph
            +msaa-resolve-average+ +msaa-resolve-sample0+
            +msaa-resolve-min-depth+ +msaa-resolve-max-depth+
            msaa-layout-log2
            msaa-unpack-fp-iface msaa-unpack-fp-graph
            msaa-pack-fp-iface msaa-pack-fp-graph
            msaa-resolve-fp-iface msaa-resolve-fp-graph)))

(defconstant +msaa-resolve-average+   0 "float RGBA box-filter average across all N samples")
(defconstant +msaa-resolve-sample0+   1 "bit-exact sample 0 copy (raw uint/sint color or depth)")
(defconstant +msaa-resolve-min-depth+ 2 "minimum depth across all N samples -> FragDepth")
(defconstant +msaa-resolve-max-depth+ 3 "maximum depth across all N samples -> FragDepth")

(declaim (type u32 *covg-mem*)
         (type (simple-array u32 (16)) *covg-ct*))
(defparameter *covg-mem* 0)
(defparameter *covg-ct* (make-array 16 :element-type 'u32 :initial-element 0))

(defun covg-u (k)
  (declare (type u32 k))
  (grv "const" :imm k))

(defun covg-cb (word)
  (declare (type u32 word))
  (grv "cbank" (covg-u word) :imm 0))

(defun covg-param-at (k)
  (declare (type u32 k))
  (grv "load" *covg-mem* (covg-u (* 4 k)) :imm 1))

(defun covg-param (idx)
  (declare (type u32 idx))
  (grv "load" *covg-mem* (grv "shl" idx (covg-u 2)) :imm 1))

(defun covg-fetch (unit ix iy sample-or-lod ms-p)
  "Texel fetch (what=1) from UNIT (2DMS when MS-P /= 0, else 2D) at (IX, IY, SAMPLE-OR-LOD)."
  (declare (type u32 unit ix iy sample-or-lod ms-p))
  (grv-stage 0 ix)
  (grv-stage 1 iy)
  (grv-stage 2 (covg-u 0))
  (grv-stage 3 sample-or-lod)
  (grv-sample unit (gfx-code shade-dim dim-2d) (gfx-code shade-lod explicit)
              (if (/= ms-p 0) #x108 #x100) 4))

(defun covg-fetch2d (unit ix iy dst-base)
  "texel fetch (what=1) from 2D image UNIT at integer coordinates (IX, IY), lod 0 -> *COVG-CT*[DST-BASE..+3]"
  (declare (type u32 unit ix iy dst-base))
  (let ((smp (covg-fetch unit ix iy (covg-u 0) 0)))
    (declare (type u32 smp))
    (dotimes (c 4)
      (setf (aref *covg-ct* (+ dst-base c)) (grv-out smp c +grv-u32+))))
  nil)

(defun covg-emit-out (st smp depth-p)
  "Emit FragDepth (DEPTH-P /= 0) or RGBA color 0 outputs from fetch node SMP -> updated state."
  (declare (type u32 st smp depth-p))
  (if (/= depth-p 0)
      (grv "output" st (grv-out smp 0 +grv-u32+) :imm 0)
      (let ((s st))
        (declare (type u32 s))
        (dotimes (c 4 s)
          (setq s (grv "output" s (grv-out smp c +grv-u32+) :imm c))))))

(defun covg-msaa-iface (f depth-p sample-id-p)
  "Populate SHADE-IFACE F for MSAA unpack/pack/resolve fragment shaders."
  (declare (type shade-iface f) (type u32 depth-p sample-id-p))
  (shade-iface-reset f (gfx-code shade-stage fragment))
  (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
  (when (/= sample-id-p 0)
    (shade-iface-input f 1 (gfx-code shade-slot sample-id) 0 0))
  (shade-iface-output f 0 (if (/= depth-p 0) (gfx-code shade-slot depth) (gfx-code shade-slot color)) 0)
  nil)

(defun cov-bit-fp-iface (f phase-mask)
  "populate SHADE-IFACE F for the coverage-bit fragment shader"
  (declare (type shade-iface f) (type u32 phase-mask))
  (shade-iface-reset f (gfx-code shade-stage fragment))
  (when (/= (logand phase-mask #xF) #xF)
    (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0))
  (shade-iface-output f 0 (gfx-code shade-slot color) 0)
  nil)

(defun cov-bit-fp-graph (bit-mask phase-mask)
  "build host-neutral core:grv coverage-bit fragment graph -> 1 ok, 0 full"
  (declare (type u32 bit-mask phase-mask))
  (grv-reset)
  (let ((st (grv "state0" :imm 0))
        (pm (logand phase-mask #xF))
        (c0 (covg-u 0)) (c1 (covg-u 1)))
    (declare (type u32 st pm c0 c1))
    (when (/= pm #xF)
      (let* ((ix (grv "f2i" (grv "input" :imm 0)))
             (iy (grv "f2i" (grv "input" :imm 1)))
             (px (grv "and" ix c1))
             (py (grv "and" iy c1))
             (q (grv "or" px (grv "shl" py c1)))
             (pbit (grv "shl" c1 q))
             (dead (grv "eq" (grv "and" pbit (covg-u pm)) c0)))
        (declare (type u32 ix iy px py q pbit dead))
        (setq st (grv "kill" st dead))))
    (setq st (grv "output" st (covg-u bit-mask) :imm 0)
          st (grv "output" st c0 :imm 1)
          st (grv "output" st c0 :imm 2)
          st (grv "output" st c0 :imm 3))
    (grv-root st))
  (if (= *grv-full* 0) 1 0))

(defun cov-resolve-fp-iface (f n-ct)
  "populate SHADE-IFACE F for the coverage-resolve fragment shader (FragCoord -> colours 0..N-CT-1)"
  (declare (type shade-iface f) (type u32 n-ct))
  (shade-iface-reset f (gfx-code shade-stage fragment))
  (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
  (dotimes (i (min 4 n-ct))
    (shade-iface-output f i (gfx-code shade-slot color) i))
  nil)

(defun cov-resolve-fp-graph (n-ct ct-kinds cov-to-col cov-ct)
  "build host-neutral core:grv coverage-resolve fragment graph -> 1 ok, 0 full"
  (declare (type u32 n-ct ct-kinds cov-to-col cov-ct))
  (grv-reset)
  (setq *covg-mem* (grv "state0" :imm 1))
  (let* ((st (grv "state0" :imm 0))
         (c0 (covg-u 0)) (c1 (covg-u 1)) (c2 (covg-u 2)) (c3 (covg-u 3))
         (f0 (covg-u #x00000000)) (f1 (covg-u #x3F800000)) (fhalf (covg-u #x3F000000))
         (ix (grv "f2i" (grv "input" :imm 0)))
         (iy (grv "f2i" (grv "input" :imm 1)))
         (px (grv "and" ix c1))
         (py (grv "and" iy c1))
         (q (grv "or" px (grv "shl" py c1)))
         (nc (min 4 n-ct)))
    (declare (type u32 st c0 c1 c2 c3 f0 f1 fhalf ix iy px py q nc))
    ;; fetch uint coverage mask from unit 0
    (let* ((cov-smp (covg-fetch 0 ix iy c0 0))
           (cov0 (grv-out cov-smp 0 +grv-u32+))
           (sm (covg-param q))
           (mask (grv "and" cov0 sm))
           (ns (covg-param-at 4))
           (flags (covg-param-at 5))
           (f-ns (grv "u2f" ns))
           (nk0 (logand ct-kinds 3)))
      (declare (type u32 cov-smp cov0 sm mask ns flags f-ns nk0))
      ;; fetch scratch colour targets 0..nc-1 from units 1..nc
      (dotimes (i nc)
        (covg-fetch2d (+ i 1) ix iy (* 4 i)))
      ;; alpha-to-coverage from target 0 alpha (when target 0 is float/UNORM)
      (when (and (> nc 0) (= nk0 0))
        (let* ((a2c-on (grv "ne" (grv "and" flags c1) c0))
               (dith-on (grv "ne" (grv "and" flags c2) c0))
               (a (aref *covg-ct* 3))
               (d01 (grv "select" (grv "eq" q c1) (covg-u #x3F200000) (covg-u #x3E000000)))
               (d012 (grv "select" (grv "eq" q c2) (covg-u #x3F600000) d01))
               (doff (grv "select" (grv "eq" q c3) (covg-u #x3EC00000) d012))
               (off (grv "select" dith-on doff fhalf))
               (tv (grv "fadd" (grv "fmul" a f-ns) off))
               (cnt0 (grv "f2i" tv))
               (cnt1 (grv "select" (grv "slt" cnt0 c0) c0 cnt0))
               (cnt2 (grv "select" (grv "slt" ns cnt1) ns cnt1))
               (am-mid (grv "sub" (grv "shl" c1 cnt2) c1))
               (am-full (grv "sub" (grv "shl" c1 ns) c1))
               (am1 (grv "select" (grv "fle" a f0) c0 am-mid))
               (am2 (grv "select" (grv "fle" f1 a) am-full am1)))
          (declare (type u32 a2c-on dith-on a d01 d012 doff off tv cnt0 cnt1 cnt2 am-mid am-full am1 am2))
          (setq mask (grv "select" a2c-on (grv "and" mask am2) mask))))
      ;; discard pixels with zero surviving coverage
      (setq st (grv "kill" st (grv "eq" mask c0)))
      ;; coverage modulation factor & flags
      (let* ((pop (grv "popcnt" mask))
             (mf-lin (grv "fdiv" (grv "u2f" pop) f-ns))
             (tidx0 (grv "udiv" (grv "mul" pop (covg-u 16)) ns))
             (tidx1 (grv "select" (grv "eq" tidx0 c0) c1 tidx0))
             (tidx (grv "sub" tidx1 c1))
             (mf-tab (covg-param (grv "add" tidx (covg-u 6))))
             (tab-on (grv "ne" (grv "and" flags (covg-u 32)) c0))
             (mf (grv "select" tab-on mf-tab mf-lin))
             (a2o-on (grv "ne" (grv "and" flags (covg-u 4)) c0))
             (mod-rgb (grv "ne" (grv "and" flags (covg-u 8)) c0))
             (mod-a (grv "ne" (grv "and" flags (covg-u 16)) c0)))
        (declare (type u32 pop mf-lin tidx0 tidx1 tidx mf-tab tab-on mf a2o-on mod-rgb mod-a))
        (dotimes (idx nc)
          (let ((nk (logand (ash ct-kinds (* -2 idx)) 3))
                (base (* 4 idx)))
            (declare (type u32 nk base))
            (cond
              ((and (= cov-to-col 1) (= idx cov-ct))
               (setq st (grv "output" st mask :imm base)
                     st (grv "output" st c0 :imm (+ base 1))
                     st (grv "output" st c0 :imm (+ base 2))
                     st (grv "output" st c0 :imm (+ base 3))))
              ((= nk 0)
               (let* ((r (aref *covg-ct* base))
                      (g (aref *covg-ct* (+ base 1)))
                      (b (aref *covg-ct* (+ base 2)))
                      (a (aref *covg-ct* (+ base 3)))
                      (a1 (grv "select" a2o-on f1 a))
                      (r2 (grv "select" mod-rgb (grv "fmul" r mf) r))
                      (g2 (grv "select" mod-rgb (grv "fmul" g mf) g))
                      (b2 (grv "select" mod-rgb (grv "fmul" b mf) b))
                      (a2 (grv "select" mod-a (grv "fmul" a1 mf) a1)))
                 (declare (type u32 r g b a a1 r2 g2 b2 a2))
                 (setq st (grv "output" st r2 :imm base)
                       st (grv "output" st g2 :imm (+ base 1))
                       st (grv "output" st b2 :imm (+ base 2))
                       st (grv "output" st a2 :imm (+ base 3)))))
              (t
               (dotimes (c 4)
                 (setq st (grv "output" st (aref *covg-ct* (+ base c)) :imm (+ base c))))))))))
    (grv-root st))
  (if (= *grv-full* 0) 1 0))

;;; ---- MSAA <-> single-sampled grid pack/unpack and multisample resolve ----

(defun msaa-layout-log2 (samples)
  "Map MSAA sample count SAMPLES (2, 4, 8) to Maxwell grid log2 factors -> (values lg-x lg-y).
   Returns (values 0 0) for unsupported sample counts (including 16x)."
  (declare (type u32 samples))
  (case samples
    (2  (values 1 0))
    (4  (values 1 1))
    (8  (values 2 1))
    (otherwise (values 0 0))))

(defun msaa-unpack-fp-iface (f depth-p)
  "Populate SHADE-IFACE F for MSAA unpack (2DMS -> 2D guest grid, color or depth)."
  (declare (type shade-iface f) (type u32 depth-p))
  (covg-msaa-iface f depth-p 0))

(defun msaa-unpack-fp-graph (depth-p)
  "Build host-neutral core:grv MSAA unpack fragment graph (2DMS -> 2D guest grid) -> 1 ok, 0 full."
  (declare (type u32 depth-p))
  (grv-reset)
  (let* ((st (grv "state0" :imm 0))
         (c1 (covg-u 1))
         (c2 (covg-u 2))
         (lgx (covg-cb 0))
         (lgy (covg-cb 1))
         (y0 (covg-cb 2))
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
         (smp (covg-fetch 0 px py s 1)))
    (declare (type u32 st c1 c2 lgx lgy y0 tx ty mx my s0 s1 s2 s px py smp))
    (grv-root (covg-emit-out st smp depth-p)))
  (if (= *grv-full* 0) 1 0))

(defun msaa-pack-fp-iface (f depth-p)
  "Populate SHADE-IFACE F for MSAA pack (2D guest grid -> 2DMS per-sample, color or depth)."
  (declare (type shade-iface f) (type u32 depth-p))
  (covg-msaa-iface f depth-p 1))

(defun msaa-pack-fp-graph (depth-p)
  "Build host-neutral core:grv MSAA pack fragment graph (2D guest grid -> 2DMS per-sample) -> 1 ok, 0 full."
  (declare (type u32 depth-p))
  (grv-reset)
  (let* ((st (grv "state0" :imm 0))
         (c0 (covg-u 0))
         (c1 (covg-u 1))
         (c2 (covg-u 2))
         (lgx (covg-cb 0))
         (lgy (covg-cb 1))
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
         (smp (covg-fetch 0 tx ty c0 0)))
    (declare (type u32 st c0 c1 c2 lgx lgy px py sid mx my s-hi atx aty tx ty smp))
    (grv-root (covg-emit-out st smp depth-p)))
  (if (= *grv-full* 0) 1 0))

(defun msaa-resolve-fp-iface (f depth-p)
  "Populate SHADE-IFACE F for MSAA resolve (2DMS -> 2D single-sampled color or depth)."
  (declare (type shade-iface f) (type u32 depth-p))
  (covg-msaa-iface f depth-p 0))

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
       (let ((smp (covg-fetch 0 px py (covg-u 0) 1)))
         (declare (type u32 smp))
         (grv-root (covg-emit-out st smp 0))))
      ((or (= mode +msaa-resolve-min-depth+) (= mode +msaa-resolve-max-depth+))
       (let* ((smp0 (covg-fetch 0 px py (covg-u 0) 1))
              (acc (grv-out smp0 0 +grv-u32+)))
         (declare (type u32 smp0 acc))
         (do ((s 1 (+ s 1)))
             ((>= s n))
           (declare (type u32 s))
           (let* ((smp (covg-fetch 0 px py (covg-u s) 1))
                  (d (grv-out smp 0 +grv-u32+)))
             (declare (type u32 smp d))
             (setq acc (if (= mode +msaa-resolve-min-depth+)
                           (grv "fmin" acc d)
                           (grv "fmax" acc d)))))
         (grv-root (grv "output" st acc :imm 0))))
      (t ; +msaa-resolve-average+
       (let* ((smp0 (covg-fetch 0 px py (covg-u 0) 1))
              (r (grv-out smp0 0 +grv-u32+))
              (g (grv-out smp0 1 +grv-u32+))
              (b (grv-out smp0 2 +grv-u32+))
              (a (grv-out smp0 3 +grv-u32+))
              (inv-bits (case n
                          (2  #x3F000000) ; 1/2
                          (4  #x3E800000) ; 1/4
                          (otherwise #x3E000000))) ; 1/8
              (inv (covg-u inv-bits)))
         (declare (type u32 smp0 r g b a inv-bits inv))
         (do ((s 1 (+ s 1)))
             ((>= s n))
           (declare (type u32 s))
           (let ((smp (covg-fetch 0 px py (covg-u s) 1)))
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
