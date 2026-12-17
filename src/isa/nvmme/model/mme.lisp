;;;; model/mme.lisp - Maxwell 32-bit macro unit model (GM20B)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvmme)

(defmodel mme :family nvmme :isa nvmme :role :gpu
  :doc "NVIDIA 32-bit Maxwell macro unit (Tegra X1 GM20B): single-ALU 32-bit instructions, r0..r7"
  :word-bits 32
  :features ())
