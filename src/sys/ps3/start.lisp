;;;; start.lisp - the PS3's start state: what LV2 starts a PPU thread with, past the PowerPC's reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One source for every path that reads it: LV2's thread setup (lv2/thread.lisp, PPU-START-VALUE) and
;;;; instruction selection, which plans a mode field of such a register at this value, each plan guarded
;;;; by it, so that a thread that changes it runs those instructions in the interpreter (src/isel/seeds.lisp).
;;;; LV2's files load it first (lv2/files.cmake: the kit and the HLE tests), and so do the plans a PS3 kit
;;;; searches ahead (XSPE_MACHINE_START, machine.cmake: cmake/pairplans.cmake) and the tests that plan the
;;;; PPU as the PS3 runs it.

(in-package :core)

(defparameter *start-state* '((:ppu :vscr #x10000) (:ppu :tb-mode 1))
  "((isa register value) ...), ISA a DEFISA name and REGISTER a single register of its DEFREGS: the PS3's.
   LV2 starts each PPU thread with VSCR[NJ] (bit 16) set, and TB-MODE bit 0 set on host threads with invariant TSC")

(defun start-state-value (isa register)
  "the value REGISTER of ISA (symbols of any package, compared by name) starts a thread at, from
   *START-STATE*; nil where it names none (the ISA's reset value then)"
  (third (find-if (lambda (e) (and (string= (symbol-name (first e)) (symbol-name isa))
                                   (string= (symbol-name (second e)) (symbol-name register))))
                  *start-state*)))
