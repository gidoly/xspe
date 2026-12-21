;;;; bus.lisp - the a57 model's physical accesses: the machine's bus, under every translated load, store, fetch and table walk.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In the a57 model every access goes through translation (mmu.lisp) and
;;;; then here, at its physical address (48 bits at most; the A57's are 44),
;;;; with its Security attribute NS (1 Non-secure, 0 Secure: the
;;;; translation's, mmu.lisp's header), little-endian:
;;;;
;;;;   (a64-bus-read8 pa ns) .. (a64-bus-read64 pa ns)       -> the value
;;;;   (a64-bus-write8 pa ns v) .. (a64-bus-write64 pa ns v)
;;;;
;;;; An access is aligned to its size (mmu.lisp splits an unaligned one into
;;;; bytes, as the architecture's Mem[] does). The definitions here (core's
;;;; DEFBUS, src/core/bus.lisp) are the flat memory (the core's wide space,
;;;; src/core/mem.lisp, the address cut to its 39 bits, NS not looked at):
;;;; what a test of the CPU alone needs.
;;;; They are declared notinline, so a machine defines them again
;;;; (src/sys/nx: the T210's memory map, the GIC's banked views by NS, the
;;;; memory controller's TrustZone carve-outs), as src/sys/nx/bpmp/bpmp.lisp
;;;; does for AArch32's ARM-BUS-READ8. Nothing here in the el0 model.
;;;;
;;;; The exclusive monitor (ldst.lisp): the local monitor of a core is its
;;;; state (A64-EXCL-ON, A64-EXCL-ADDR, the physical address); the global
;;;; monitor of a system with more cores is the machine's, through
;;;; A64-EXCL-GLOBAL, which is 1 (passes) here.

(in-package :isa.a64)

(when-a64-has (:mmu)

;; the flat memory: the wide space at the address's low 39 bits, NS not looked at (core's DEFBUS,
;; src/core/bus.lisp); the memory (DEFMEM A64, state.lisp) is the translation's, which calls these
(defbus a64-bus a64 :order :le :addr-width 64 :sizes (8 16 32 64) :space 39 :args ((ns u1)) :addr-arg pa
  :defmem nil)

(declaim (notinline a64-excl-global))

(defun a64-excl-global (cpu pa ns size store)
  "the global exclusive monitor: a load-exclusive (STORE 0) marks PA (SIZE bytes, NS) for CPU;
   a store-exclusive (STORE 1) asks whether the mark still holds -> 1 yes, 0 no (another core
   wrote there). One core here: 1. A machine with more cores defines it again"
  (declare (type a64 cpu) (type u64 pa) (type u1 ns) (type u8 size) (type u1 store) (ignore cpu pa ns size store))
  1)

) ; when-a64-has
