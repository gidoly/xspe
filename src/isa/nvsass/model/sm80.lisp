;;;; model/sm80.lisp - NVIDIA Ampere GA100 shader ISA model (SM80)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm80 :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Ampere GA100 shader ISA model (SM80): 128-bit instructions, uniform datapath, DocumentSASS cost model nvsass-sm80"
  :word-bits 128
  :features (:uniform-datapath :tensor-mma :tf32-mma :bf16-mma :fp64-dmma :fp16x2 :fp64 :bindless-tex :sph-v4)
  :sm "sm_80"
  :arch :ampere
  :insn-bits 128
  :gpr-count 255
  :pred-count 7
  :ugpr-count 63
  :upred-count 7
  :warp-size 32
  :cost-model nvsass-sm80)
