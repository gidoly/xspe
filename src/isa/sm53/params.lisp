;;;; params.lisp - the bounds of the Switch's GPU that the build fixes: how much of its address space is mapped.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The build fixes each table's size, and nothing comes into existence at
;;;; run time (the maintainer's rule). The GPU's page tables (mmu.lisp) are
;;;; sized from the memory the GPU can map, the Switch's 4 GiB of DRAM
;;;; (Switchbrew "Hardware") *(unverified)*, and how many views of it a
;;;; program maps at one time: a program maps its memory pool more than once
;;;; (a pitch view and a block linear view of the same pages), so the bound
;;;; is views x pool (the maintainer's answer to question 7 of C3). A map
;;;; past it is refused, counted and said once.
;;;;
;;;; The file is the ISA's, loaded before mmu.lisp: Horizon's parameters
;;;; (src/sys/horizon/params.lisp) load after the ISAs.

(in-package :isa.sm53)

(defconstant +gmmu-pool+ #x100000000)     ; the memory the GPU maps: the 4 GiB of DRAM
(defconstant +gmmu-views+ 2)              ; the views of it mapped at one time
(defconstant +gmmu-cover+ (* +gmmu-views+ +gmmu-pool+))
