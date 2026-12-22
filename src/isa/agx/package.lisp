;;;; package.lisp - the ISA.AGX package: Apple's GPUs (G13): the shader ISA, the command structures, the Asahi DRM uAPI.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.agx
  (:use :cl :core)
  (:export
    ;; the model (model/<name>.lisp)
    #:agx-model
    ;; the shader ISA's tables (defagx.lisp, gen/isa.lisp)
    #:defagx-enum #:defagx-encoding #:defagx-insn #:agx-insn #:agx-insn-names #:agx-encoding #:agx-enum-value
    #:agx-enum-name #:agx-decode-index #:agx-insn-length #:agx-index-name #:agx-word #:agx-encode-ct
    #:agx-decode-ct #:agx-insn-count
    ;; the command structures (defcmd.lisp, gen/cmds.lisp)
    #:defagx-cenum #:defagx-struct #:agx-struct #:agx-cenum-value #:agx-cmd-field #:agx-cmd-pack-ct
    #:agx-cmd-unpack-ct #:agx-struct-bytes
    ;; the kernel's driver (kmd.lisp)
    #:agx-ioctl-number #:agx-kmd-constant #:*agx-ioctls*
    ;; the shader as a guest (exec.lisp)
    #:agx #:make-agx #:agx-r #:+agx-simd+ #:*agx-uniforms* #:agx-run-simdgroup
    #:agx-decode #:agx-execute #:agx-execute-index
    #:agx-sem-names #:agx-insns-not-described
    ;; the device as a guest (dev.lisp, cdm.lisp)
    #:agx-dev-ioctl #:agx-dev-reset #:agx-vm-read32 #:agx-vm-write32 #:agx-cdm-run
    ;; the raw host (drm.lisp)
    #:agx-host-open #:agx-host-dispatch #:agx-host-close))
