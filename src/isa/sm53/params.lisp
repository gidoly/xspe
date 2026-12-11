;;;; params.lisp - the bounds of the Switch's GPU that the build fixes: how much of its address space is mapped.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The build fixes each table's size, and nothing comes into existence at
;;;; run time (the maintainer's rule). The GPU's page tables (mmu.lisp) are
;;;; sized from the memory the GPU can map, the Switch's 4 GiB of DRAM
;;;; (Switchbrew "Hardware") *(unverified)*, and how many views of it a
;;;; program maps at one time: a program maps its memory pool more than once
;;;; (multiple page-kind views such as pitch, block linear and depth kinds,
;;;; plus virtual pool remaps, so a single program routinely maps > 8 GiB of
;;;; GPU virtual addresses at once over < 4 GiB of DRAM), so the bound is
;;;; views x pool (the maintainer's answer to question 7 of C3). A map past
;;;; it is refused, counted and said once.
;;;;
;;;; The file is the ISA's, loaded before mmu.lisp: Horizon's parameters
;;;; (src/sys/horizon/params.lisp) load after the ISAs.

(in-package :isa.sm53)

(defconstant +gmmu-pool+
  (mx-model-case (:ga10f #x300000000) (t #x100000000))) ; DRAM mapped at one time: 12 GiB (Ounce) or 4 GiB (Switch)
(defconstant +gmmu-views+
  (mx-model-case (:ga10f 2) (t 6)))        ; views mapped at one time: 24 GiB total (6 x 4 GiB Switch, 2 x 12 GiB Ounce)
(defconstant +gmmu-cover+ (* +gmmu-views+ +gmmu-pool+))

;; The modifiers a translator plans together (GUEST-FRONT's COMBINE), on top of each one alone: the sets a
;; Switch game's 8248 programs set at once, found there as first refusals (an FFMA negated and saturated, an
;; FADD or F2F negated or rounded to an integer under FTZ, a TEXS of floats with no second destination).
;; Every pair of changes would be every field's: an IADD3's searched past ctil's cons container.
(defparameter *sm53-modifier-sets*
  '((neg-b sat) (neg-c sat) (neg-b ftz) (neg-a ftz) (abs-a ftz) (sat ftz)
    (neg-a neg-b ftz) (ftz int-rnd) (fp32 rd2)
    (ftz neg-b signed) (ftz abs-b signed)
    (hi a-signed b-signed)))
