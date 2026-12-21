;;;; fpmode.lisp - A64's float modes declared (src/core/fmode.lisp): where FPCR's rules leave IEEE 754.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The rules are fp.lisp's (the pseudocode's FPProcessNaNs, FPUnpack, FPRoundBase, [SAILARM]
;;;; v8_base.sail); this says them as data, for isel. One mode, :fpcr: FPCR's fields select its variants
;;;; (RMode the rounding, FZ the flush of inputs and results, DN the default NaN for every NaN result,
;;;; AHP the alternative half precision). Armv8.0 as the Cortex-A57 has it ([A57TRM]): no FEAT_AFP, so no
;;;; FPCR.AH (the x86-like NaN and flush rules) and no FIZ.

(in-package :isa.a64)

(deffloat-mode a64 :fpcr
  :formats (:f16 :f32 :f64)
  :control (fpcr (rmode 22 2) (fz 24 1) (dn 25 1) (ahp 26 1) (fz16 19 1))
  :rounding (:rne :rup :rdn :rtz :field (22 2) :codes (:rne :rup :rdn :rtz))
  ;; FPProcessNaNs: the first signalling NaN in operand order quieted, else the first quiet NaN
  :nan-rule :snan-first
  ;; FPDefaultNaN: sign 0, the exponent's ones, the fraction's top bit: the core's
  :default-nan :core
  :dn (25)
  :snan :quieted
  ;; FPUnpack with FZ: a subnormal operand is a zero of its sign, IDC set; FPRoundBase with FZ: a result
  ;; tiny before rounding is a zero of its sign, UFC alone
  :daz (24) :daz-flag :idc
  :ftz (24) :ftz-tiny :before
  :tininess :before
  ;; FPSR's cumulative flags; the A57 takes no trap (FPCR's enables RAZ/WI)
  :exceptions (:slot fpsr :sticky ((:invalid 0) (:divzero 1) (:overflow 2) (:underflow 3) (:inexact 4)
                                   (:denormal 7))
               :traps nil)
  :inf-nan :ieee
  :denormals :ieee
  :fused t
  ;; FPMulAdd's NaNs (FPProcessNaNs3): the addend's first, then the factors'; and a quiet NaN addend with
  ;; infinity times zero is the default NaN (IOC), not that addend
  :fma-nan-order (:addend :first :second)
  :fma-qnan-addend-invalid t)
