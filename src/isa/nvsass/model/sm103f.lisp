;;;; model/sm103f.lisp - NVIDIA Blackwell Ultra family-accelerated shader ISA model (SM103f)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm103f :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Blackwell Ultra family-accelerated shader ISA model (SM103f): 128-bit instructions, uniform datapath, DocumentSASS cost model nvsass-sm103"
  :word-bits 128
  :features (:uniform-datapath :tensor-mma :fp8-qmma :fp4-mma :tcgen05 :tma :family-accelerated :fp16x2 :fp64 :bindless-tex :sph-v4)
  :sm "sm_103f"
  :arch :blackwell-ultra
  :insn-bits 128
  :gpr-count 255
  :pred-count 7
  :ugpr-count 63
  :upred-count 7
  :warp-size 32
  :cost-model nvsass-sm103)
