;;;; shader.lisp - the placeholder shaders: untextured, coloured vertices, built as SPIR-V at run time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Until the RSX's vertex and fragment programs are translated, every draw
;;;; uses one fixed pair, written with the SPIR-V module builder of
;;;; src/isa/spirv (emit.lisp):
;;;;
;;;;   vertex    location 0 (RSX array 0, the position) goes to Position as
;;;;             it is: the arrays are taken to hold clip coordinates
;;;;             location 3 (RSX array 3, the diffuse colour) goes to
;;;;             location 0 (the presenter feeds white when array 3 is off)
;;;;   fragment  location 0 in, colour attachment 0 out; the masked clear's
;;;;             (frame.lisp) to every attachment of its rendering, 1 to 4
;;;;
;;;; The words land in the arena, then in vkCreateShaderModule.

(in-package :present)

(defmacro define-present-spv ()
  `(progn
     (declaim (type isa.spirv::spv-module *present-spv*)
              (type (simple-array (unsigned-byte 32) (,(isa.spirv::spv-total-words))) *present-spv-words*))
     (defvar *present-spv* (isa.spirv::make-spv-module))
     (defvar *present-spv-words* (isa.spirv::make-spv-words))))
(define-present-spv)

(defun present-spv-clear (m)
  "make module M empty"
  (declare (type isa.spirv::spv-module m))
  (setf (isa.spirv::spvm-cap-n m) 0 (isa.spirv::spvm-ext-n m) 0 (isa.spirv::spvm-import-n m) 0
        (isa.spirv::spvm-model-n m) 0 (isa.spirv::spvm-entry-n m) 0 (isa.spirv::spvm-mode-n m) 0
        (isa.spirv::spvm-debug-n m) 0 (isa.spirv::spvm-annot-n m) 0 (isa.spirv::spvm-types-n m) 0
        (isa.spirv::spvm-code-n m) 0 (isa.spirv::spvm-bound m) 1 (isa.spirv::spvm-overflow m) 0)
  nil)

(defun present-vertex-shader (m &optional (num-kind 0))
  "the vertex shader: position through, colour from location 3 to location 0 (float, uint or sint)"
  (declare (type isa.spirv::spv-module m) (type u8 num-kind))
  (present-spv-clear m)
  (isa.spirv:spv-op m OpCapability 'Shader)
  (isa.spirv:spv-op m OpMemoryModel 'Logical 'GLSL450)
  (let* ((main (isa.spirv::spv-id m))
         (void (isa.spirv:spv-op m OpTypeVoid :new))
         (fn (isa.spirv:spv-op m OpTypeFunction :new void))
         (f32 (isa.spirv:spv-op m OpTypeFloat :new 32))
         (fv4 (isa.spirv:spv-op m OpTypeVector :new f32 4))
         (cty (if (= num-kind 0) f32 (isa.spirv:spv-op m OpTypeInt :new 32 (if (= num-kind 2) 1 0))))
         (cv4 (if (= num-kind 0) fv4 (isa.spirv:spv-op m OpTypeVector :new cty 4)))
         (pin (isa.spirv:spv-op m OpTypePointer :new 'Input fv4))
         (pout (isa.spirv:spv-op m OpTypePointer :new 'Output fv4))
         (cin (if (= num-kind 0) pin (isa.spirv:spv-op m OpTypePointer :new 'Input cv4)))
         (cout (if (= num-kind 0) pout (isa.spirv:spv-op m OpTypePointer :new 'Output cv4)))
         (pos (isa.spirv:spv-op-in m :types OpVariable pin :new 'Input))
         (col (isa.spirv:spv-op-in m :types OpVariable cin :new 'Input))
         (glpos (isa.spirv:spv-op-in m :types OpVariable pout :new 'Output))
         (vcol (isa.spirv:spv-op-in m :types OpVariable cout :new 'Output)))
    (isa.spirv:spv-op m OpEntryPoint 'Vertex main "main" pos col glpos vcol)
    (isa.spirv:spv-op m OpDecorate pos 'Location 0)
    (isa.spirv:spv-op m OpDecorate col 'Location 3)
    (isa.spirv:spv-op m OpDecorate glpos 'BuiltIn 'Position)
    (isa.spirv:spv-op m OpDecorate vcol 'Location 0)
    (when (/= num-kind 0) (isa.spirv:spv-op m OpDecorate vcol 'Flat))
    (isa.spirv:spv-op m OpFunction void main 'None fn)
    (isa.spirv:spv-op m OpLabel :new)
    ;; (an operand is a form evaluated while the instruction is written: load first)
    (let ((p (isa.spirv:spv-op m OpLoad fv4 :new pos)) (c (isa.spirv:spv-op m OpLoad cv4 :new col)))
      (isa.spirv:spv-op m OpStore glpos p)
      (isa.spirv:spv-op m OpStore vcol c))
    (isa.spirv:spv-op m OpReturn)
    (isa.spirv:spv-op m OpFunctionEnd))
  nil)

(defun present-fragment-shader (m outputs &optional (num-kind 0) (att 0))
  "the fragment shader: colour at location 0 to attachments 0..OUTPUTS-1 (float), or to attachment ATT (uint/sint)"
  (declare (type isa.spirv::spv-module m) (type u8 outputs num-kind att))
  (present-spv-clear m)
  (isa.spirv:spv-op m OpCapability 'Shader)
  (isa.spirv:spv-op m OpMemoryModel 'Logical 'GLSL450)
  (let* ((main (isa.spirv::spv-id m))
         (void (isa.spirv:spv-op m OpTypeVoid :new))
         (fn (isa.spirv:spv-op m OpTypeFunction :new void))
         (cty (if (= num-kind 0)
                  (isa.spirv:spv-op m OpTypeFloat :new 32)
                  (isa.spirv:spv-op m OpTypeInt :new 32 (if (= num-kind 2) 1 0))))
         (v4 (isa.spirv:spv-op m OpTypeVector :new cty 4))
         (in (isa.spirv:spv-op m OpTypePointer :new 'Input v4))
         (out (isa.spirv:spv-op m OpTypePointer :new 'Output v4))
         (col (isa.spirv:spv-op-in m :types OpVariable in :new 'Input))
         (t0 (isa.spirv:spv-op-in m :types OpVariable out :new 'Output))
         (t1 (if (and (= num-kind 0) (> outputs 1)) (isa.spirv:spv-op-in m :types OpVariable out :new 'Output) 0))
         (t2 (if (and (= num-kind 0) (> outputs 2)) (isa.spirv:spv-op-in m :types OpVariable out :new 'Output) 0))
         (t3 (if (and (= num-kind 0) (> outputs 3)) (isa.spirv:spv-op-in m :types OpVariable out :new 'Output) 0)))
    (if (/= num-kind 0)
        (isa.spirv:spv-op m OpEntryPoint 'Fragment main "main" col t0)
        (case outputs
          (1 (isa.spirv:spv-op m OpEntryPoint 'Fragment main "main" col t0))
          (2 (isa.spirv:spv-op m OpEntryPoint 'Fragment main "main" col t0 t1))
          (3 (isa.spirv:spv-op m OpEntryPoint 'Fragment main "main" col t0 t1 t2))
          (otherwise (isa.spirv:spv-op m OpEntryPoint 'Fragment main "main" col t0 t1 t2 t3))))
    (isa.spirv:spv-op m OpExecutionMode main 'OriginUpperLeft)
    (isa.spirv:spv-op m OpDecorate col 'Location 0)
    (when (/= num-kind 0) (isa.spirv:spv-op m OpDecorate col 'Flat))
    (isa.spirv:spv-op m OpDecorate t0 'Location (if (/= num-kind 0) att 0))
    (when (and (= num-kind 0) (> outputs 1)) (isa.spirv:spv-op m OpDecorate t1 'Location 1))
    (when (and (= num-kind 0) (> outputs 2)) (isa.spirv:spv-op m OpDecorate t2 'Location 2))
    (when (and (= num-kind 0) (> outputs 3)) (isa.spirv:spv-op m OpDecorate t3 'Location 3))
    (isa.spirv:spv-op m OpFunction void main 'None fn)
    (isa.spirv:spv-op m OpLabel :new)
    (let ((c (isa.spirv:spv-op m OpLoad v4 :new col)))
      (isa.spirv:spv-op m OpStore t0 c)
      (when (and (= num-kind 0) (> outputs 1)) (isa.spirv:spv-op m OpStore t1 c))
      (when (and (= num-kind 0) (> outputs 2)) (isa.spirv:spv-op m OpStore t2 c))
      (when (and (= num-kind 0) (> outputs 3)) (isa.spirv:spv-op m OpStore t3 c)))
    (isa.spirv:spv-op m OpReturn)
    (isa.spirv:spv-op m OpFunctionEnd))
  nil)

(defun present-texture-compare (m boolt op a b cfalse ctrue)
  "a SPIR-V bool id: A op B (gfx compare-op OP) on f32 ids A and B"
  (declare (type isa.spirv::spv-module m) (type u32 boolt op a b cfalse ctrue))
  (case op
    (0 cfalse)
    (1 (isa.spirv:spv-op m OpFOrdLessThan boolt :new a b))
    (2 (isa.spirv:spv-op m OpFOrdEqual boolt :new a b))
    (3 (isa.spirv:spv-op m OpFOrdLessThanEqual boolt :new a b))
    (4 (isa.spirv:spv-op m OpFOrdGreaterThan boolt :new a b))
    (5 (isa.spirv:spv-op m OpFOrdNotEqual boolt :new a b))
    (6 (isa.spirv:spv-op m OpFOrdGreaterThanEqual boolt :new a b))
    (otherwise ctrue)))

(defun present-texture-fragment-shader (m &optional (alpha-test 0) (compare 7))
  "the fragment shader sampling set 0 binding 0 at interpolated UV (location 0) -> attachment 0;
   when ALPHA-TEST is 1 and COMPARE < 7, discard when c.a fails COMPARE against interpolated uv4.z"
  (declare (type isa.spirv::spv-module m) (type u8 alpha-test compare))
  (present-spv-clear m)
  (isa.spirv:spv-op m OpCapability 'Shader)
  (isa.spirv:spv-op m OpMemoryModel 'Logical 'GLSL450)
  (let* ((test-p (and (= alpha-test 1) (< compare 7)))
         (main (isa.spirv::spv-id m))
         (void (isa.spirv:spv-op m OpTypeVoid :new))
         (fn (isa.spirv:spv-op m OpTypeFunction :new void))
         (boolt (if test-p (isa.spirv:spv-op m OpTypeBool :new) 0))
         (f32 (isa.spirv:spv-op m OpTypeFloat :new 32))
         (v2 (isa.spirv:spv-op m OpTypeVector :new f32 2))
         (v4 (isa.spirv:spv-op m OpTypeVector :new f32 4))
         (in (isa.spirv:spv-op m OpTypePointer :new 'Input v4))
         (out (isa.spirv:spv-op m OpTypePointer :new 'Output v4))
         (image (isa.spirv:spv-op m OpTypeImage :new f32 (isa.spirv::spv-enum Dim "2D") 0 0 0 1 'Unknown))
         (sampled (isa.spirv:spv-op m OpTypeSampledImage :new image))
         (psampled (isa.spirv:spv-op m OpTypePointer :new 'UniformConstant sampled))
         (uv-in (isa.spirv:spv-op-in m :types OpVariable in :new 'Input))
         (smp (isa.spirv:spv-op-in m :types OpVariable psampled :new 'UniformConstant))
         (o0 (isa.spirv:spv-op-in m :types OpVariable out :new 'Output))
         (zero (isa.spirv:spv-op m OpConstant f32 :new 0))
         (cfalse (if (and test-p (= compare 0)) (isa.spirv:spv-op m OpConstantFalse boolt :new) 0))
         (ctrue 0))
    (declare (type u32 main void fn boolt f32 v2 v4 in out image sampled psampled uv-in smp o0 zero cfalse ctrue))
    (isa.spirv:spv-op m OpEntryPoint 'Fragment main "main" uv-in o0)
    (isa.spirv:spv-op m OpExecutionMode main 'OriginUpperLeft)
    (isa.spirv:spv-op m OpDecorate uv-in 'Location 0)
    (isa.spirv:spv-op m OpDecorate smp 'DescriptorSet 0)
    (isa.spirv:spv-op m OpDecorate smp 'Binding 0)
    (isa.spirv:spv-op m OpDecorate o0 'Location 0)
    (isa.spirv:spv-op m OpFunction void main 'None fn)
    (isa.spirv:spv-op m OpLabel :new)
    (let* ((uv4 (isa.spirv:spv-op m OpLoad v4 :new uv-in))
           (u (isa.spirv:spv-op m OpCompositeExtract f32 :new uv4 0))
           (v (isa.spirv:spv-op m OpCompositeExtract f32 :new uv4 1))
           (uv2 (isa.spirv:spv-op m OpCompositeConstruct v2 :new u v))
           (si (isa.spirv:spv-op m OpLoad sampled :new smp))
           (c (isa.spirv:spv-op m OpImageSampleExplicitLod v4 :new si uv2 'Lod zero)))
      (when test-p
        (let* ((a (isa.spirv:spv-op m OpCompositeExtract f32 :new c 3))
               (ref (isa.spirv:spv-op m OpCompositeExtract f32 :new uv4 2))
               (pass (present-texture-compare m boolt compare a ref cfalse ctrue))
               (kill (isa.spirv::spv-id m))
               (merge (isa.spirv::spv-id m)))
          (isa.spirv:spv-op m OpSelectionMerge merge 'None)
          (isa.spirv:spv-op m OpBranchConditional pass merge kill)
          (isa.spirv:spv-op m OpLabel kill)
          (isa.spirv:spv-op m OpKill)
          (isa.spirv:spv-op m OpLabel merge)))
      (isa.spirv:spv-op m OpStore o0 c))
    (isa.spirv:spv-op m OpReturn)
    (isa.spirv:spv-op m OpFunctionEnd))
  nil)

(defun present-emit-spv-module (a device m)
  "assemble M from *PRESENT-SPV* into a shader module on DEVICE using arena A -> handle, 0 on failure"
  (declare (type vk-arena a) (type (unsigned-byte 64) device) (type isa.spirv::spv-module m))
  (let* ((words *present-spv-words*)
         (n (isa.spirv:spv-finish m words #x00010000)))
    (if (= n 0)
        0
        (let ((code (vk-alloc a "uint32_t" n)))
          (if (= (vka-overflow a) 1)
              0
              (progn
                (dotimes (i n)
                  (vk-set a "uint32_t" (vk-elt "uint32_t" code i) (aref words i)))
                (vk-emit-shader-module a device code (* 4 n))))))))

(defun present-shader-module (a device kind &optional (num-kind 0) (att 0))
  "the vertex shader (KIND 0), the fragment shader to KIND colour attachments (1 to 4) or attachment ATT for
   integer targets, or the textured quad fragment shader (KIND 5) as a module -> its handle, 0 on failure"
  (declare (type vk-arena a) (type (unsigned-byte 64) device) (type u8 kind num-kind att))
  (let ((m *present-spv*))
    (cond ((= kind 0) (present-vertex-shader m num-kind))
          ((= kind 5) (present-texture-fragment-shader m))
          (t (present-fragment-shader m (min kind 4) num-kind att)))
    (present-emit-spv-module a device m)))

(defun present-texture-shader-module (a device alpha-test compare)
  "textured quad fragment shader with optional alpha test (ALPHA-TEST 1, COMPARE 0..7) -> handle, 0 on failure"
  (declare (type vk-arena a) (type (unsigned-byte 64) device) (type u8 alpha-test compare))
  (let ((m *present-spv*))
    (present-texture-fragment-shader m alpha-test compare)
    (present-emit-spv-module a device m)))
