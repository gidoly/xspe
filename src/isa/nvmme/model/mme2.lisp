;;;; model/mme2.lisp - Turing+ 96-bit macro unit model (TU104 / GA10F)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvmme)

(defmodel mme2 :family nvmme :isa nvmme :role :gpu
  :doc "NVIDIA 96-bit Turing+ macro unit (TU104 / Tegra239 GA10F): dual-ALU 96-bit bundles, 24 GPRs, 3 KiW data RAM, barrier"
  :word-bits 96
  :features (:dual-alu :dram :barrier :loop))
