;;;; model/sm89.lisp - NVIDIA Ada Lovelace shader ISA model (SM89)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm89 :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Ada Lovelace shader ISA (SM89): 128-bit instructions, uniform datapath, FP8 QMMA, SPH v4"
  :word-bits 128
  :features (:uniform-datapath :tensor-mma :fp8-qmma :fp16x2 :fp64 :bindless-tex :sph-v4)
  :sm "sm_89"
  :arch :ada
  :insn-bits 128
  :gpr-count 255
  :pred-count 7
  :ugpr-count 63
  :upred-count 7
  :warp-size 32
  :cost-model nvsass-sm89)
