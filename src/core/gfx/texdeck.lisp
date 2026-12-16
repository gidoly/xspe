;;;; texdeck.lisp - the compressed texture decoders' kinds, shared by texdec.lisp (SPIR-V) and texdecg.lisp (grv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +texdec-bc1+ 1)
  (defconstant +texdec-bc2+ 2)
  (defconstant +texdec-bc3+ 3)
  (defconstant +texdec-bc4-unorm+ 4)
  (defconstant +texdec-bc4-snorm+ 5)
  (defconstant +texdec-bc5-unorm+ 6)
  (defconstant +texdec-bc5-snorm+ 7)
  (defconstant +texdec-bc6h-uf16+ 8)
  (defconstant +texdec-bc6h-sf16+ 9)
  (defconstant +texdec-bc7+ 10)
  (defconstant +texdec-e5b9g9r9+ 11)
  (defconstant +texdec-astc+ 12)
  (defconstant +texdec-etc2-rgb+ 13)
  (defconstant +texdec-etc2-rgb-a1+ 14)
  (defconstant +texdec-etc2-rgba+ 15)
  (defconstant +texdec-eac-unorm+ 16)
  (defconstant +texdec-eac-snorm+ 17)
  (defconstant +texdec-eacx2-unorm+ 18)
  (defconstant +texdec-eacx2-snorm+ 19)
  (defconstant +texdec-count+ 20)

  (defun texdec-kind-of-codec (codec)
    "the +TEXDEC-*+ constant for canonical codec string CODEC, or 0 if unknown"
    (cond ((string= codec "BC1_RGBA") +texdec-bc1+)
          ((string= codec "BC2") +texdec-bc2+)
          ((string= codec "BC3") +texdec-bc3+)
          ((string= codec "BC4") +texdec-bc4-unorm+)
          ((string= codec "BC4_SNORM") +texdec-bc4-snorm+)
          ((string= codec "BC5") +texdec-bc5-unorm+)
          ((string= codec "BC5_SNORM") +texdec-bc5-snorm+)
          ((string= codec "BC6H_UF16") +texdec-bc6h-uf16+)
          ((string= codec "BC6H_SF16") +texdec-bc6h-sf16+)
          ((string= codec "BC7") +texdec-bc7+)
          ((string= codec "E5B9G9R9") +texdec-e5b9g9r9+)
          ((string= codec "ETC2_RGB") +texdec-etc2-rgb+)
          ((string= codec "ETC2_RGBA") +texdec-etc2-rgb-a1+)
          ((string= codec "ETC2_EAC_RGBA") +texdec-etc2-rgba+)
          ((string= codec "EAC_R") +texdec-eac-unorm+)
          ((string= codec "EAC_R_SNORM") +texdec-eac-snorm+)
          ((string= codec "EAC_RG") +texdec-eacx2-unorm+)
          ((string= codec "EAC_RG_SNORM") +texdec-eacx2-snorm+)
          ((and (>= (length codec) 5) (string= codec "ASTC_" :end1 5)) +texdec-astc+)
          (t 0)))

  (defun texdec-r16-kind-p (kind)
    "non-nil when decoder KIND decodes a single-channel 16-bit texture (BC4 or EAC R11)"
    (or (= kind +texdec-bc4-unorm+) (= kind +texdec-bc4-snorm+)
        (= kind +texdec-eac-unorm+) (= kind +texdec-eac-snorm+)))

  (defun texdec-snorm-kind-p (kind)
    "non-nil when decoder KIND decodes a signed normalized texture (BC4/BC5/EAC SNORM)"
    (or (= kind +texdec-bc4-snorm+) (= kind +texdec-bc5-snorm+)
        (= kind +texdec-eac-snorm+) (= kind +texdec-eacx2-snorm+)))

  (defun texdec-8byte-block-p (kind)
    "non-nil when decoder KIND uses 8-byte (64-bit) compressed blocks"
    (or (= kind +texdec-bc1+) (= kind +texdec-etc2-rgb+) (= kind +texdec-etc2-rgb-a1+))))
