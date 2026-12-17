;;;; model/sm110a.lisp - NVIDIA Blackwell SM110 architecture-accelerated shader ISA model (SM110a)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm110a :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Blackwell SM110 architecture-accelerated shader ISA model (SM110a): 128-bit instructions, uniform datapath, DocumentSASS cost model nvsass-sm110"
  :word-bits 128
  :features (:uniform-datapath :tensor-mma :fp8-qmma :fp4-mma :tcgen05 :tma :arch-accelerated :fp16x2 :fp64 :bindless-tex :sph-v4)
  :sm "sm_110a"
  :arch :blackwell
  :insn-bits 128
  :gpr-count 255
  :pred-count 7
  :ugpr-count 63
  :upred-count 7
  :warp-size 32
  :cost-model nvsass-sm110)
