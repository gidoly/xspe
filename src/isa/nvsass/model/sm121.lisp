;;;; model/sm121.lisp - NVIDIA Blackwell DGX Spark / GB10 shader ISA model (SM121)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm121 :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Blackwell DGX Spark / GB10 shader ISA model (SM121): 128-bit instructions, uniform datapath, DocumentSASS cost model nvsass-sm120"
  :word-bits 128
  :features (:uniform-datapath :tensor-mma :fp8-qmma :fp4-mma :tma :fp16x2 :fp64 :bindless-tex :sph-v4)
  :sm "sm_121"
  :arch :blackwell-geforce
  :insn-bits 128
  :gpr-count 255
  :pred-count 7
  :ugpr-count 63
  :upred-count 7
  :warp-size 32
  :cost-model nvsass-sm120)
