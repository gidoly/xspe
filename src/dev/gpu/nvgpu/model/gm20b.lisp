;;;; gm20b.lisp - the GPU model gm20b: the Switch's GPU, a Maxwell (the Tegra X1's GM20B), the default.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A model of this ISA (XSPE_SM53_MODEL, files.cmake; core's DEFMODEL)
;;;; is what differs between the GPUs that share the host unit, the
;;;; channels, the syncpoints and the engines' descriptions here. This one is
;;;; the Switch's. Its class tables (:methods, gen/methods.lisp: MAXWELL_B,
;;;; MAXWELL_COMPUTE_B, KEPLER_INLINE_TO_MEMORY_B, FERMI_TWOD_A,
;;;; MAXWELL_DMA_COPY_A) and its compute launch descriptor (:qmd, gen/qmd.lisp:
;;;; QMD version 1.7) are made by tools/isagen/mx.lisp from NVIDIA's headers
;;;; ([OPENGPUDOC]). The class of its channels (:gpfifo-class) is
;;;; MAXWELL_CHANNEL_GPFIFO_A, which nvdrv's characteristics give ([SCARLETNX]
;;;; src/nx/hle/services/nvdrv.c, gpu_characteristics, Eden's values).
;;;;
;;;; It has none of ga10f's features (model/ga10f.lisp): no SEND_SIGNALING_PCAS2_B,
;;;; no TSG device, and the GPU addresses of nvdrv's allocator start at
;;;; Eden's split.
;;;;
;;;; Its 3D engine's macros run on the Switch's macro unit (:macro :mme,
;;;; macro-mme.lisp on src/isa/nvmme model mme).

(in-package :dev.gpu.nvgpu)

(defmodel gm20b :family nvgpu :isa nvgpu :role :gpu
  :doc "the Switch's GPU (Tegra X1, GM20B): Maxwell classes, QMD 1.7"
  :methods :methods :qmd :qmd :macro :mme
  :gpfifo-class #xB06F
  :features ())
