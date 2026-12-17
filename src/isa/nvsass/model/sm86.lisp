;;;; model/sm86.lisp - NVIDIA Ampere GA10x / GA10F shader ISA model (SM86)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm86 :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Ampere GA10x shader ISA (SM86 / GA10F): 128-bit instructions, uniform datapath, tensor MMA, SPH v4"
  :word-bits 128
  :features (:uniform-datapath :tensor-mma :fp16x2 :fp64 :bindless-tex :sph-v4)
  :sm "sm_86"
  :arch :ampere
  :insn-bits 128
  :gpr-count 255
  :pred-count 7
  :ugpr-count 63
  :upred-count 7
  :warp-size 32
  :cost-model nvsass-sm86)
