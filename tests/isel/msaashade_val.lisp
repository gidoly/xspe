;;;; msaashade_val.lisp - Lower all 8 MSAA pack/unpack/resolve core:grv graphs to SPIR-V and DXIL SM 6.0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defvar *msaashade-out-dir* nil)
(defvar *msaashade-spv-sh* (isa.spirv::make-spv-shader))

(defun msval-write-spv (path words n)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i n)
      (let ((w (aref words i)))
        (write-byte (logand w #xFF) s)
        (write-byte (logand (ash w -8) #xFF) s)
        (write-byte (logand (ash w -16) #xFF) s)
        (write-byte (logand (ash w -24) #xFF) s)))))

(defun msval-write-bytes (path bytes n)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i n) (write-byte (aref bytes i) s))))

(defun msval-compile-one (name iface-fn graph-fn uint-p)
  (let* ((sh *msaashade-spv-sh*)
         (f (isa.spirv::sps-iface sh)))
    ;; 1. SPIR-V via grvspv-compile-spvxl
    (unless (= (funcall graph-fn) 1)
      (error "msaashade_val: graph ~A failed to build" name))
    (funcall iface-fn f)
    (let ((nw (grvspv-compile-spvxl (gfx-code shade-stage fragment) sh *gs-words*
                                    0 1 2 1 0 1 16 0 0 0 0 0 0)))
      (declare (type u32 nw))
      (when (= nw 0)
        (error "msaashade_val: SPIR-V ~A failed (why ~D kind ~D)" name *grvspv-why* *grvspv-why-kind*))
      (when *msaashade-out-dir*
        (msval-write-spv (format nil "~A/~A.spv" *msaashade-out-dir* name) *gs-words* nw))
      ;; 2. DXIL SM 6.0 via grvdxil-compile-iface
      (unless (= (funcall graph-fn) 1)
        (error "msaashade_val: graph ~A rebuild failed" name))
      (funcall iface-fn f)
      (let* ((rt-types (if (= uint-p 1) 1 0))
             (tex-types (if (= uint-p 1) 1 0))
             (nb (grvdxil-compile-iface isa.dxil:+dxil-stage-ps+ f 0 rt-types tex-types 0 16)))
        (declare (type u32 rt-types tex-types nb))
        (when (= nb 0)
          (error "msaashade_val: DXIL ~A failed (why ~D kind ~D)" name *grvdxil-why* *grvdxil-why-kind*))
        (when *msaashade-out-dir*
          (msval-write-bytes (format nil "~A/~A.dxo" *msaashade-out-dir* name)
                             (isa.dxil:dxm-out *gd-m*) nb))
        (format t "~A: spv ~D words, dxil ~D bytes~%" name nw nb)))))

(unless (and (= (isa.dxil:dxil-sample-shape 1 8 0) isa.dxil:+dxil-shape-tex2d+)
             (= (isa.dxil:dxil-sample-shape 1 12 0) isa.dxil:+dxil-shape-tex2darray+)
             (= (isa.dxil:dxil-sample-shape 1 8 1) isa.dxil::+dxil-shape-tex2dms+)
             (= (isa.dxil:dxil-sample-shape 1 12 1) isa.dxil::+dxil-shape-tex2dmsarray+))
  (error "msaashade_val: dxil-sample-shape flag 8 gating failed"))

(msval-compile-one "msaa_unpack_color"
  (lambda (f) (msaa-unpack-fp-iface f 0))
  (lambda () (msaa-unpack-fp-graph 0)) 1)

(msval-compile-one "msaa_unpack_depth"
  (lambda (f) (msaa-unpack-fp-iface f 1))
  (lambda () (msaa-unpack-fp-graph 1)) 0)

(msval-compile-one "msaa_pack_color"
  (lambda (f) (msaa-pack-fp-iface f 0))
  (lambda () (msaa-pack-fp-graph 0)) 1)

(msval-compile-one "msaa_pack_depth"
  (lambda (f) (msaa-pack-fp-iface f 1))
  (lambda () (msaa-pack-fp-graph 1)) 0)

(msval-compile-one "msaa_resolve_avg_4x"
  (lambda (f) (msaa-resolve-fp-iface f 0))
  (lambda () (msaa-resolve-fp-graph 4 +msaa-resolve-average+)) 0)

(msval-compile-one "msaa_resolve_s0_4x"
  (lambda (f) (msaa-resolve-fp-iface f 0))
  (lambda () (msaa-resolve-fp-graph 4 +msaa-resolve-sample0+)) 1)

(msval-compile-one "msaa_resolve_min_4x"
  (lambda (f) (msaa-resolve-fp-iface f 1))
  (lambda () (msaa-resolve-fp-graph 4 +msaa-resolve-min-depth+)) 0)

(msval-compile-one "msaa_resolve_max_8x"
  (lambda (f) (msaa-resolve-fp-iface f 1))
  (lambda () (msaa-resolve-fp-graph 8 +msaa-resolve-max-depth+)) 0)
