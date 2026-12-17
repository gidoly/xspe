;;;; model/sm53.lisp - NVIDIA Maxwell 2nd-gen shader ISA model (SM53, Tegra X1 GM20B)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(defmodel sm53 :family nvsass :isa nvsass :role :gpu
  :doc "NVIDIA Maxwell 2nd-gen shader ISA (SM53, Tegra X1 GM20B): 64-bit instructions with 3-per-bundle control words"
  :word-bits 64
  :features (:control-words :predicate-guards :dual-issue)
  :sm "sm_53"
  :arch :maxwell
  :insn-bits 64
  :gpr-count 255
  :pred-count 7
  :ugpr-count 0
  :upred-count 0
  :warp-size 32
  :cost-model nil)
