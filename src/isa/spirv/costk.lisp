;;;; costk.lisp - the SPIR-V cost classes of core's kinds (ucas's classes, cost.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An item of work in core's kinds (*COST-SEM-KINDS*) is one invocation: each kind is one operation of ucas's class
;;;; for it (cost.lisp's table), priced per lane as the model's rows are. ucas has no class of its own for a fused
;;;; multiply-add, a division by width or a float compare: :fma is priced as :fmul (one issue), :div32 and :div64 as
;;;; :idiv, :fdiv64 and :fsqrt64 as their 32-bit class (the model's f64 factor is not applied: a gap, named in
;;;; docs/multigpu.md), :fcmp as :cmp. docs/multigpu.md, "Prices".

(in-package :isa.spirv)

(defcostkinds :spirv
  ;; Discrete NVIDIA GPUs cap host-visible BAR1 upload rings at 32 MiB:
  ;; larger BAR1 mappings hit kernel VA allocation failure (dmaAllocMapping_GM107)
  ;; and degrade CPU write throughput from ~5 GB/s to ~18 MB/s even with ReBAR.
  :profiles
  ((ad102 :bar-upload-cap-bytes 33554432)
   (ga104 :bar-upload-cap-bytes 33554432)
   (sm75  :bar-upload-cap-bytes 33554432)
   (gp107 :bar-upload-cap-bytes 33554432)
   (gp108 :bar-upload-cap-bytes 33554432))
  :rows ((:alu :iadd nil) (:setcc :select nil) (:shift :shift nil) (:mul :imul nil) (:mulh :imul nil)
         (:div32 :idiv nil) (:div64 :idiv nil) (:bitcnt :bitcnt nil)
         (:load :load nil) (:store :store nil) (:branch :branch nil)
         (:fadd :fadd nil) (:fmul :fmul nil) (:fma :fmul nil)
         (:fdiv32 :fdiv nil) (:fdiv64 :fdiv nil) (:fsqrt32 :fsqrt nil) (:fsqrt64 :fsqrt nil)
         (:fminmax :minmax nil) (:fcmp :cmp nil) (:fcvt :conv nil) (:cvt-f2i :conv nil) (:cvt-i2f :conv nil)
         (:fround :conv nil) (:libm :ftrans nil)))
