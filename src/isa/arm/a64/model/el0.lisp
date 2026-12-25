;;;; el0.lisp - the A64 model of a Switch program at EL0 under an HLE system (Horizon's): no exception levels above it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The default model (XSPE_A64_MODEL, src/isa/a64/files.cmake): A64 at EL0
;;;; as ScarletNX's nx.sail fixes it ([SCARLETNX]), with no state of EL1 to
;;;; EL3. An exception the program raises is left for the machine in
;;;; A64-EXC: SVC raises :syscall with the pc on the SVC (Horizon's HLE reads
;;;; the immediate there), BRK :breakpoint, an undefined encoding :illegal.
;;;; Memory is the core's wide space (state.lisp, DEFMEM), with no
;;;; translation; the system registers are those of EL0 (sys.lisp). None of
;;;; the a57 model's features (model/a57.lisp), so el.lisp, mmu.lisp and
;;;; bus.lisp define nothing here, and the generated code is the code of
;;;; the ISA before the models.
;;;;
;;;; The instructions are those of the Switch's Cortex-A57 at EL0 ([A57TRM]:
;;;; ARMv8.0-A with the Cryptographic Extension and CRC32), and no feature
;;;; after ARMv8.0, so that an encoding the A57 does not have is UNDEFINED
;;;; here as on the console (Maty's answer (a) to Q3 of the Switch 2's
;;;; plan). The Switch 2's Cortex-A78C, with its features after ARMv8.0, is
;;;; the a78c model (model/a78c.lisp).

(in-package :isa.a64)

(defmodel el0 :family a64 :isa a64
  :doc "A64 at EL0 under an HLE system, the Cortex-A57's instructions: no EL1-EL3, no translation, SVC left to the machine"
  :cache-line 64
  :features ())
