;;;; model/sm90a.lisp - NVIDIA Hopper GH100 architecture-accelerated shader ISA model (SM90a)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm90a :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Hopper GH100 architecture-accelerated shader ISA model (SM90a): 128-bit instructions, uniform datapath, DocumentSASS cost model nvsass-sm90"
  :word-bits 128
  :features (:uniform-datapath :tensor-mma :fp8-qmma :wgmma :tma :dpx :arch-accelerated :fp16x2 :fp64 :bindless-tex :sph-v4)
  :sm "sm_90a"
  :arch :hopper
  :insn-bits 128
  :gpr-count 255
  :pred-count 7
  :ugpr-count 63
  :upred-count 7
  :warp-size 32
  :cost-model nvsass-sm90)
