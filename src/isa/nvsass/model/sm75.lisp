;;;; model/sm75.lisp - NVIDIA Turing shader ISA model (SM75, TU10x)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm75 :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Turing shader ISA model (SM75, TU10x): 128-bit instructions, uniform datapath, DocumentSASS cost model nvsass-sm75"
  :word-bits 128
  :features (:uniform-datapath :tensor-mma :fp16x2 :fp64 :bindless-tex :sph-v4)
  :sm "sm_75"
  :arch :turing
  :insn-bits 128
  :gpr-count 255
  :pred-count 7
  :ugpr-count 63
  :upred-count 7
  :warp-size 32
  :cost-model nvsass-sm75)
