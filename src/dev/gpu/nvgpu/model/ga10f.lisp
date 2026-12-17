;;;; ga10f.lisp - the GPU model ga10f: the Switch 2's GPU, an Ampere (the T239's GA10F).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Switch 2's GPU (XSPE_SM53_MODEL=ga10f, src/sys/ounce/
;;;; machine.cmake), on the host unit, the channels, the syncpoints and the
;;;; engines' descriptions of this ISA (Maty's answer to Q5 of the Switch 2's
;;;; plan: a model of src/isa/sm53). Its facts come from ScarletNX
;;;; ([SCARLETNX], the reference for each Switch 2 fact):
;;;;
;;;;   * the classes, as nvdrv's characteristics give them (src/nx/hle/
;;;;     services/nvdrv.c, gpu_characteristics_s2): AMPERE_B (0xC797),
;;;;     AMPERE_COMPUTE_B (0xC7C0), AMPERE_DMA_COPY_B (0xC7B5), and the
;;;;     Switch's FERMI_TWOD_A (0x902D) and KEPLER_INLINE_TO_MEMORY_B
;;;;     (0xA140); the channels' class AMPERE_CHANNEL_GPFIFO_B (0xC76F). A
;;;;     capture confirms the 3D class (docs/platforms/nx/ounce.md: class
;;;;     0xC797 on subchannel 0); the others are what ScarletNX answers, and
;;;;     games run with them.
;;;;   * the compute launch descriptor, QMD version 3.0 (ounce.md, "Compute
;;;;     QMDs"), and SEND_SIGNALING_PCAS2_B (0xB0) with its actions
;;;;     NOP (0), SCHEDULE (2), INVALIDATE_COPY_SCHEDULE (3),
;;;;     PREFETCH_SCHEDULE (9), INVALIDATE_PREFETCH_COPY_SCHEDULE (0xA),
;;;;     DECREMENT_DEPENDENCE (7) and INCREMENT_DEPENDENCE (0xC) on the QMD's
;;;;     dependence counter (word 4, bits 14 to 29).
;;;;   * nvdrv (src/os/horizon/service/nvdrv.lisp, nvmem.lisp): the
;;;;     characteristics of the 0xC0E04705 request, six TPCs (mask 0x3F) of
;;;;     two SMs, the engines' list, the TSG device that groups channel fds
;;;;     (/dev/nvhost-tsg-gpu), a channel's OPEN and user syncpoint, and the
;;;;     GPU addresses below the end of the guest's address space kept for
;;;;     maps at a fixed offset (a memory pool's storage has its CPU address
;;;;     as its GPU address).
;;;;
;;;; The class tables (:methods, gen/ga10f.lisp) and the QMD (:qmd,
;;;; gen/qmd3.lisp) are made by tools/isagen/mx.lisp --model ga10f from NVIDIA's
;;;; headers ([OPENGPUDOC] clc797.h, clc7c0.h, clc7b5.h, cla140.h, cl902d.h,
;;;; clc7c0qmd.h). The method numbers of the engines' descriptions are the
;;;; Ampere ones by name; where a Maxwell method has no Ampere one by name
;;;; (the program region, the limits of the vertex streams and the index
;;;; buffer), the description reads the Ampere method that the header has in
;;;; its place (draw.lisp, compute.lisp).
;;;;
;;;; The 3D engine's macros run on the Turing macro unit (:macro :mme2,
;;;; macro-mme2.lisp on src/isa/nvmme model mme2): the game uploads Turing macros with
;;;; methods 0x45 to 0x48 ([SCARLETNX] docs/platforms/nx/ounce.md, "The GPU
;;;; path").
;;;;
;;;; The T239's block linear GOB (bits 5 and 6 of a byte's offset in a GOB
;;;; swapped from the GM20B's) is this model's choice in gob.lisp ([SCARLETNX]
;;;; docs/platforms/nx/ounce.md and src/nx/gpu/texture/blocklinear.h,
;;;; g_gob_native; Eden's native_tiling).
;;;;
;;;; Not here yet (later steps of the plan): the Ampere GMMU's fine form
;;;; (mmu.lisp keeps the sparse form and refuses the fine form by name on
;;;; this model), SM86 programs.

(in-package :dev.gpu.nvgpu)

(defmodel ga10f :family nvgpu :isa nvgpu :role :gpu
  :doc "the Switch 2's GPU (T239, GA10F): Ampere classes, QMD 3.0"
  :methods :ga10f :qmd :qmd3 :macro :mme2
  :gpfifo-class #xC76F
  :features (:pcas2 :tsg :guest-va))
