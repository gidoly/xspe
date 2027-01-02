;;;; mtl_texb.lisp - verify core:grv 2D shadow/array/query (aoffi) texture graphs lower to binary AIR 2.9 MTLB.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *mtl-texb-ok* 0)

(defun mt-check (msg cond)
  (unless cond (error "present_mtl_texb FAIL: ~A" msg))
  (incf *mtl-texb-ok*))

(defun mt-build-tex-graph (stage lod flags with-aoffi)
  "Build a core:grv shader graph with optional AOFFI query (what=3) + 2D sample (what=0) with LOD and FLAGS."
  (declare (type u8 stage) (type u32 lod flags with-aoffi))
  (core:grv-reset)
  (let* ((s (core:grv "state0"))
         (u0 (core:grv "const" :imm #x3F000000)) ; 0.5f
         (v0 (core:grv "const" :imm #x3E800000)) ; 0.25f
         (layer (core:grv "const" :imm #x40000000)) ; 2.0f
         (ref (core:grv "const" :imm #x3F400000)) ; 0.75f
         (lv (core:grv "const" :imm #x3F800000)) ; 1.0f
         (c0 (core:grv "const" :imm 0))
         (c1 (core:grv "const" :imm 1))
         (off-x (core:grv "const" :imm 2))
         (off-y (core:grv "const" :imm #xFFFFFFFF)) ; -1
         (cx u0) (cy v0))
    (declare (type u32 s u0 v0 layer ref lv c0 c1 off-x off-y cx cy))
    (when (= with-aoffi 1)
      (core::grv-stage 0 c0)
      (let* ((q (core::grv-make-n (core::grv-kind "sample") core::+grv-tuple+ (ash 3 24) 1))
             (qw (core::grv-out q 0 core::+grv-u32+))
             (qh (core::grv-out q 1 core::+grv-u32+))
             (dw (core:grv "select" (core:grv "eq" qw c0) c1 qw))
             (dh (core:grv "select" (core:grv "eq" qh c0) c1 qh)))
        (setq cx (core:grv "fadd" u0 (core:grv "fdiv" (core:grv "i2f" off-x) (core:grv "u2f" dw)))
              cy (core:grv "fadd" v0 (core:grv "fdiv" (core:grv "i2f" off-y) (core:grv "u2f" dh))))))
    (core::grv-stage 0 cx)
    (core::grv-stage 1 cy)
    (core::grv-stage 2 (if (logtest flags +shade-sample-array+) layer c0))
    (core::grv-stage 3 (if (logtest flags +shade-sample-shadow+) ref c0))
    (core::grv-stage 4 lv)
    (let* ((imm (logior 0 (ash (gfx-code shade-dim dim-2d) 8) (ash lod 12) (ash flags 16)))
           (smp (core::grv-make-n (core::grv-kind "sample") core::+grv-tuple+ imm 5))
           (r0 (core::grv-out smp 0 core::+grv-u32+))
           (r3 (core::grv-out smp 3 core::+grv-u32+)))
      (setq s (core:grv "output" s r0 :imm 0))
      (setq s (core:grv "output" s r3 :imm 3))
      (core:grv-root s))))

(let ((f (make-shade-iface)))
  (dolist (spec '(("fs-2d-dc"             1 0 2 0)
                  ("fs-2d-array"          1 0 4 0)
                  ("fs-2d-aoffi"          1 0 0 1)
                  ("fs-2d-dc-array"       1 0 6 0)
                  ("fs-2d-dc-aoffi"       1 0 2 1)
                  ("fs-2d-aoffi-array"    1 0 4 1)
                  ("fs-2d-dc-aoffi-arr"   1 0 6 1)
                  ("fs-2d-dc-aoffi-arr-b" 1 1 6 1)
                  ("fs-2d-dc-aoffi-arr-e" 1 2 6 1)
                  ("vs-2d-dc-aoffi-arr"   0 0 6 1)))
    (destructuring-bind (name st lod flags ao) spec
      (core:shade-iface-reset f st)
      (setf (aref (core:sif-out-kind f) 0)
            (if (= st (gfx-code shade-stage vertex))
                (gfx-code shade-slot position)
                (gfx-code shade-slot color)))
      (mt-build-tex-graph st lod flags ao)
      (let* ((nb (present-mtl-compile-grv-stage st f))
             (buf (isa.air:air-mtlb-bytes (isa.air::ash-mtlb *mtl-air-shader*))))
        (mt-check (format nil "~A why=0" name) (= *mtl-grv-why* 0))
        (mt-check (format nil "~A bytes>0" name) (> nb 64))
        (mt-check (format nil "~A MTLB magic" name)
                  (and (= (aref buf 0) (char-code #\M)) (= (aref buf 1) (char-code #\T))
                       (= (aref buf 2) (char-code #\L)) (= (aref buf 3) (char-code #\B))))
        (mt-check (format nil "~A sampler flags" name)
                  (= (aref (core:sif-sampler-flags f) 0) flags))
        (format t "~A: ok (why=0, flags=~D)~%" name flags))))
  (format t "present_mtl_texb: all checks passed (~D checks)~%" *mtl-texb-ok*))
