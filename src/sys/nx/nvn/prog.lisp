;;;; prog.lisp - NVNprogram and nvnCommandBufferBindProgram, writing Maxwell pipeline shader methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c and docs/layers/gpu/nvn.md ([SCARLETNX]).
;;;;
;;;; nvnProgramSetShaders reads NVNshaderData pairs {u64 data, u64 control}.
;;;; A control section may be a full NVN shader control header (magic 0x98761234
;;;; or 0x12345678, or a compact test descriptor): here we read the stage from
;;;; the control section (or when control is a small stage index / descriptor
;;;; with stage at +0, code offset at +4, block size at +8..+12), storing each
;;;; stage's GPU code address in NVNprogram.
;;;;
;;;; nvnCommandBufferBindProgram writes Maxwell 3D SET_PROGRAM_REGION_A/B +
;;;; SET_PIPELINE_SHADER(slot) + SET_PIPELINE_PROGRAM(slot) (or
;;;; SET_PIPELINE_PROGRAM_ADDRESS_A/B on GA10F via mx-model-case) for each stage
;;;; in the stage mask, and records the compute stage address on the command
;;;; buffer for DispatchCompute.

(in-package :sys.nx.nvn)

;; NVN stage -> Maxwell 3D pipeline slot (0=VertexA, 1=VertexB, 2=TessCtrl, 3=TessEval, 4=Geometry, 5=Fragment)
(defun nvn-mx-shader-slot (stage)
  (declare (type (unsigned-byte 32) stage))
  (case stage
    (0 1) ; VERTEX -> VertexB (slot 1)
    (1 5) ; FRAGMENT -> Pixel (slot 5)
    (2 4) ; GEOMETRY -> Geometry (slot 4)
    (3 2) ; TESS_CONTROL -> TessCtrl (slot 2)
    (4 3) ; TESS_EVALUATION -> TessEval (slot 3)
    (otherwise 0)))

(defun nvn-mx-shader-type (slot)
  "Maxwell 3D SET_PIPELINE_SHADER TYPE field (bits 7:4) for pipeline SLOT 0..5"
  (declare (type (unsigned-byte 32) slot))
  (case slot
    (0 (mxv :3d set-pipeline-shader type vertex-cull-before-fetch))
    (1 (mxv :3d set-pipeline-shader type vertex))
    (2 (mxv :3d set-pipeline-shader type tessellation-init))
    (3 (mxv :3d set-pipeline-shader type tessellation))
    (4 (mxv :3d set-pipeline-shader type geometry))
    (5 (mxv :3d set-pipeline-shader type pixel))
    (otherwise 0)))

(defun nvn-program-initialize (prog dev)
  (declare (type (unsigned-byte 64) prog dev))
  (nvn-zero prog #x58)
  (nw32 (+ prog +prg-magic+) +nvn-magic-prg+)
  (nw64 (+ prog +prg-device+) dev)
  (nw32 (+ prog +prg-block-xy+) (logior 1 (ash 1 16)))
  (nw32 (+ prog +prg-block-z+) 1)
  1)

(defun nvn-program-finalize (prog)
  (declare (type (unsigned-byte 64) prog))
  (nw32 (+ prog +prg-magic+) 0)
  nil)

(defun nvn-program-set-shaders (prog count stage-data)
  "register COUNT NVNshaderData entries {u64 data, u64 control} on NVNprogram PROG -> 1"
  (declare (type (unsigned-byte 64) prog stage-data) (type (unsigned-byte 32) count))
  (dotimes (i count)
    (let* ((entry (+ stage-data (* 16 i)))
           (data (nr64 entry))
           (ctrl (nr64 (+ entry 8))))
      (declare (type (unsigned-byte 64) entry data ctrl))
      (when (/= ctrl 0)
        ;; Control layout: u32 stage (0..5) at +0, u32 code_offset at +4,
        ;; optional u32 vertex_a_offset (graphics) or packed block_xy/block_z+shared (compute) at +8/+12
        (let* ((stage (nr32 ctrl))
               (off (nr32 (+ ctrl 4)))
               (addr (+ data off)))
          (declare (type (unsigned-byte 32) stage off) (type (unsigned-byte 64) addr))
          (if (< stage 6)
              (progn
                (nw64 (+ prog +prg-stage-base+ (* 8 stage)) addr)
                (when (= stage +nvn-stage-vertex+)
                  (let ((va-off (nr32 (+ ctrl 8))))
                    (declare (type (unsigned-byte 32) va-off))
                    (when (/= va-off 0)
                      (nw64 (+ prog +prg-vertex-a+) (+ data va-off)))))
                (when (= stage +nvn-stage-compute+)
                  (let ((bxy (nr32 (+ ctrl 8)))
                        (bzs (nr32 (+ ctrl 12))))
                    (declare (type (unsigned-byte 32) bxy bzs))
                    (when (/= bxy 0) (nw32 (+ prog +prg-block-xy+) bxy))
                    (when (/= bzs 0) (nw32 (+ prog +prg-block-z+) bzs)))))
              (when (nvn-refuse 10)
                (say 0 "nvn: ProgramSetShaders stage " (udec stage) " is past 5 (compute): ignored")))))))
  1)

(defun nvn-emit-stage-bind (cb slot addr)
  "emit Maxwell 3D methods to enable or disable pipeline SLOT at GPU address ADDR"
  (declare (type (unsigned-byte 64) cb addr) (type (unsigned-byte 32) slot))
  (let ((stype (nvn-mx-shader-type slot)))
    (declare (type (unsigned-byte 32) stype))
    (if (= addr 0)
        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-pipeline-shader slot) (ash stype 4))
        (progn
          (mx-model-case
           (:ga10f
            (nvn-emit-addr cb +nvn-sub-3d+ (mxr :3d set-pipeline-program-address-a slot) addr))
           (t
            ;; On GM20B, SET_PROGRAM_REGION_A/B holds the 40-bit base (aligned to 4 GiB high bits)
            ;; and SET_PIPELINE_PROGRAM(slot) holds the 32-bit offset.
            (let ((hi (logand addr (lognot #xFFFFFFFF)))
                  (lo (ldb (byte 32 0) addr)))
              (declare (type (unsigned-byte 64) hi) (type (unsigned-byte 32) lo))
              (nvn-emit-addr cb +nvn-sub-3d+ (mxr :3d set-program-region-a) hi)
              (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-pipeline-program slot) lo))))
          (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-pipeline-shader slot)
                        (logior 1 (ash stype 4))))))
  nil)

(defun nvn-cmd-bind-program (cb prog stages)
  "bind stages in bitmask STAGES from NVNprogram PROG (or unbind if PROG = 0)"
  (declare (type (unsigned-byte 64) cb prog) (type (unsigned-byte 32) stages))
  ;; graphics stages 0..4
  (dotimes (st 5)
    (when (logbitp st stages)
      (let ((slot (nvn-mx-shader-slot st))
            (addr (if (= prog 0) 0 (nr64 (+ prog +prg-stage-base+ (* 8 st))))))
        (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) addr))
        (nvn-emit-stage-bind cb slot addr)
        (when (= st +nvn-stage-vertex+)
          (let ((va (if (= prog 0) 0 (nr64 (+ prog +prg-vertex-a+)))))
            (declare (type (unsigned-byte 64) va))
            (nvn-emit-stage-bind cb 0 va))))))
  ;; compute stage (bit 5)
  (when (logbitp +nvn-stage-compute+ stages)
    (if (= prog 0)
        (nw64 (+ cb +cb-comp-code+) 0)
        (progn
          (nw64 (+ cb +cb-comp-code+) (nr64 (+ prog +prg-stage-base+ (* 8 +nvn-stage-compute+))))
          (nw32 (+ cb +cb-comp-bx+) (nr32 (+ prog +prg-block-xy+)))
          (nw32 (+ cb +cb-comp-bz+) (nr32 (+ prog +prg-block-z+))))))
  nil)
