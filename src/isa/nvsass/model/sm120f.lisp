;;;; model/sm120f.lisp - NVIDIA Blackwell GeForce family-accelerated shader ISA model (SM120f)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm120f :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Blackwell GeForce family-accelerated shader ISA model (SM120f): 128-bit instructions, uniform datapath, DocumentSASS cost model nvsass-sm120"
  :word-bits 128
  :features (:uniform-datapath :tensor-mma :fp8-qmma :fp4-mma :tma :family-accelerated :fp16x2 :fp64 :bindless-tex :sph-v4)
  :sm "sm_120f"
  :arch :blackwell-geforce
  :insn-bits 128
  :gpr-count 255
  :pred-count 7
  :ugpr-count 63
  :upred-count 7
  :warp-size 32
  :cost-model nvsass-sm120)
