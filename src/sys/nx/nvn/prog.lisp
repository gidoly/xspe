;;;; prog.lisp - NVNprogram and nvnCommandBufferBindProgram, writing Maxwell pipeline shader methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c and docs/layers/gpu/nvn.md ([SCARLETNX]).
;;;;
;;;; nvnProgramSetShaders reads NVNshaderData pairs {u64 data, u64 control}.
;;;; Each control section is a Switch/Maxwell NVN shader control header
;;;; (ScarletNX's src/nx/gpu/nvn/nvn_object.c, stage_of): magic 0x98761234 at
;;;; +0x000, version 1 at +0x004, format 5..16 at +0x008, constant-buffer bank 1
;;;; offset at +0x700, code size at +0x704, code offset at +0x708, stage (0..5)
;;;; at +0x714, dual VertexA/VertexB at +0x748/+0x74C/+0x754/+0x758 (+0x7C0
;;;; suppress byte for format >= 7), and compute workgroup + shared memory at
;;;; +0x748..+0x754. Malformed control sections are refused naming the given and
;;;; expected values.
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
  (nvn-zero prog +prg-bytes+)
  (nw32 (+ prog +prg-magic+) +nvn-magic-prg+)
  (nw64 (+ prog +prg-device+) dev)
  (nw32 (+ prog +prg-block-xy+) (logior 1 (ash 1 16)))
  (nw32 (+ prog +prg-block-z+) 1)
  1)

(defun nvn-program-finalize (prog)
  (declare (type (unsigned-byte 64) prog))
  (nw32 (+ prog +prg-magic+) 0)
  nil)

(defconstant +nvn-ctrl-magic+ #x98761234)
(defconstant +nvn-ctrl-ver+ 1)
(defconstant +nvn-ctrl-ounce-ver+ #xC9)   ; Ounce (API 231) control section version (nvn_section.h, UNVERIFIED)
(defconstant +nvn-ctrl-ounce-stage+ #x56) ; u16 NVN shader stage (0..5, 6=task, 7=mesh)
(defconstant +nvn-ctrl-ounce-bx+ #x58)
(defconstant +nvn-ctrl-ounce-by+ #x5C)
(defconstant +nvn-ctrl-ounce-bz+ #x60)
(defconstant +nvn-ctrl-ounce-shared+ #x64)
(defconstant +nvn-ctrl-fmt-min+ 5)
(defconstant +nvn-ctrl-fmt-max+ 16)
(defconstant +nvn-ctrl-cb+ #x700)
(defconstant +nvn-ctrl-size+ #x704)
(defconstant +nvn-ctrl-off+ #x708)
(defconstant +nvn-ctrl-stage+ #x714)
(defconstant +nvn-ctrl-va-off+ #x748)
(defconstant +nvn-ctrl-va-size+ #x74C)
(defconstant +nvn-ctrl-vb-off+ #x754)
(defconstant +nvn-ctrl-vb-size+ #x758)
(defconstant +nvn-ctrl-va-skip+ #x7C0)
(defconstant +nvn-ctrl-block-x+ #x748)
(defconstant +nvn-ctrl-block-y+ #x74C)
(defconstant +nvn-ctrl-block-z+ #x750)
(defconstant +nvn-ctrl-shared+ #x754)
(defconstant +nvn-gfx-wrap+ #x30)       ; 0x30-byte graphics shader wrapper (magic 0x12345678)

(defun nvn-program-set-shaders (prog count stage-data)
  "register COUNT NVNshaderData entries {u64 data, u64 control} on NVNprogram PROG -> 1, or 0 if refused"
  (declare (type (unsigned-byte 64) prog stage-data) (type (unsigned-byte 32) count))
  (nvn-program-set-shaders-at prog count stage-data 16))

(defun nvn-program-set-shaders-at (prog count stage-data stride)
  "nvn-program-set-shaders with the entries STRIDE bytes apart (NVN 55's SetShadersExt: #x18, an NVNshaderData and
   an 8-byte extension that is not read)"
  (declare (type (unsigned-byte 64) prog stage-data) (type (unsigned-byte 32) count stride))
  (let ((ok 1)
        (sub-mask 0))
    (declare (type (unsigned-byte 32) ok sub-mask))
    (dotimes (i count)
      (let* ((entry (+ stage-data (* stride i)))
             (data (nr64 entry))
             (ctrl (nr64 (+ entry 8))))
        (declare (type (unsigned-byte 64) entry data ctrl))
        (when (/= ctrl 0)
          (let* ((magic (nr32 ctrl))
                 (ver (nr32 (+ ctrl 4)))
                 (fmt (nr32 (+ ctrl 8)))
                 (cb (nr32 (+ ctrl +nvn-ctrl-cb+)))
                 (sz (nr32 (+ ctrl +nvn-ctrl-size+)))
                 (off (nr32 (+ ctrl +nvn-ctrl-off+)))
                 (stage (nr32 (+ ctrl +nvn-ctrl-stage+))))
            (declare (type (unsigned-byte 32) magic ver fmt cb sz off stage))
            (cond ((and (= magic +nvn-ctrl-magic+) (= ver +nvn-ctrl-ounce-ver+) (/= data 0))
                   ;; Ounce control section (ver 0xC9, formats 7/11; ScarletNX nvn_object.c stage_of, UNVERIFIED)
                   (when (and (/= fmt 7) (/= fmt 11) (nvn-say-once 69))
                     (say 0 "nvn: an Ounce control section of format " (udec fmt)))
                   (let ((ostage (nr16 (+ ctrl +nvn-ctrl-ounce-stage+))))
                     (declare (type (unsigned-byte 32) ostage))
                     (cond ((> ostage 7)
                            (when (nvn-refuse 11)
                              (say 0 "nvn: ProgramSetShaders refused Ounce stage " (udec ostage)))
                            (setq ok 0))
                           ((= ostage 6) (nw64 (+ prog +prg-task+) data))
                           ((= ostage 7) (nw64 (+ prog +prg-mesh+) data))
                           (t
                            (nw64 (+ prog +prg-stage-base+ (* 8 ostage)) data)
                            (when (= ostage +nvn-stage-compute+)
                              (let ((bx (nr32 (+ ctrl +nvn-ctrl-ounce-bx+)))
                                    (by (nr32 (+ ctrl +nvn-ctrl-ounce-by+)))
                                    (bz (nr32 (+ ctrl +nvn-ctrl-ounce-bz+)))
                                    (sh (min (nr32 (+ ctrl +nvn-ctrl-ounce-shared+)) #xFFFF)))
                                (declare (type (unsigned-byte 32) bx by bz sh))
                                (when (and (/= bx 0) (/= by 0))
                                  (nw32 (+ prog +prg-block-xy+) (logior (wrap 16 bx) (ash (wrap 16 by) 16))))
                                (nw32 (+ prog +prg-block-z+)
                                      (logior (wrap 16 (if (/= bz 0) bz 1)) (ash sh 16)))))))))
                  ((or (/= magic +nvn-ctrl-magic+) (/= ver +nvn-ctrl-ver+)
                       (< fmt +nvn-ctrl-fmt-min+) (> fmt +nvn-ctrl-fmt-max+))
                   (when (nvn-refuse 10)
                     (say 0 "nvn: ProgramSetShaders refused control header magic 0x" (hex magic 8)
                          " ver " (udec ver) " fmt " (udec fmt)
                          " (expected magic 0x98761234, ver 1, fmt 5..16)"))
                   (setq ok 0))
                  ((or (> stage 5) (/= (logand cb #xFF) 0) (/= (logand sz #xFF) 0)
                       (> off cb) (> cb sz) (>= sz (ash 1 24))
                       (and (/= stage +nvn-stage-compute+) (< off +nvn-gfx-wrap+)))
                   (when (nvn-refuse 11)
                     (say 0 "nvn: ProgramSetShaders refused stage " (udec stage)
                          " off 0x" (hex off 8) " cb 0x" (hex cb 8) " size 0x" (hex sz 8)
                          " (expected stage 0..5, 256B-aligned cb/size, off <= cb <= size < 16 MiB)"))
                   (setq ok 0))
                  (t
                   (let ((code-off off) (va-off 0))
                     (declare (type (unsigned-byte 32) code-off va-off))
                     ;; dual VertexA / VertexB programs (ScarletNX nvn_object.c stage_of)
                     (when (and (= stage +nvn-stage-vertex+)
                                (/= (nr32 (+ ctrl +nvn-ctrl-va-size+)) 0)
                                (/= (nr32 (+ ctrl +nvn-ctrl-vb-size+)) 0))
                       (setq va-off (if (and (>= fmt 7) (/= (nr8 (+ ctrl +nvn-ctrl-va-skip+)) 0))
                                        0
                                        (nr32 (+ ctrl +nvn-ctrl-va-off+)))
                             code-off (nr32 (+ ctrl +nvn-ctrl-vb-off+))))
                     (nw64 (+ prog +prg-stage-base+ (* 8 stage)) (+ data code-off))
                     (when (and (>= fmt 7) (/= (nr8 (+ ctrl +nvn-ctrl-va-skip+)) 0))
                       (setq sub-mask (logior sub-mask (ash 1 stage))))
                     (when (= stage +nvn-stage-vertex+)
                       (nw64 (+ prog +prg-vertex-a+) (if (/= va-off 0) (+ data va-off) 0)))
                     (when (= stage +nvn-stage-compute+)
                       (let ((bx (nr32 (+ ctrl +nvn-ctrl-block-x+)))
                             (by (nr32 (+ ctrl +nvn-ctrl-block-y+)))
                             (bz (nr32 (+ ctrl +nvn-ctrl-block-z+)))
                             (sh (nr32 (+ ctrl +nvn-ctrl-shared+))))
                         (declare (type (unsigned-byte 32) bx by bz sh))
                         (when (and (/= bx 0) (/= by 0))
                           (nw32 (+ prog +prg-block-xy+) (logior (wrap 16 bx) (ash (wrap 16 by) 16))))
                         (when (/= bz 0)
                           (nw32 (+ prog +prg-block-z+) (logior (wrap 16 bz) (ash (wrap 16 sh) 16)))))))))))))
    (nw8 (+ prog +prg-sub-mask+) (if (= ok 1) sub-mask 0))
    ok))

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
