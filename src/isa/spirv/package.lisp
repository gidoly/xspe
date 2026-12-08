;;;; package.lisp - the ISA.SPIRV package: host target SPIR-V: encodings, semantics, module builder.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.spirv
  (:use :cl :core)
  (:export
    #:defspv #:spv-eval #:spv-sem-lambda #:spv-module #:spv-op #:spv-op-in #:spv-open #:spv-close
    #:spv-finish #:spv-opt-values))
