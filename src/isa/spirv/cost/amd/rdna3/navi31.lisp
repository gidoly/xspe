;;;; navi31.lisp - SPIR-V cost model navi31, AMD Radeon RX 7900 XT (GFX1100 / RDNA 3).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Measured empirically on hardware: Vulkan commands measured on AMD Radeon RX 7900 XT
;;;; (NAVI31, GFX1100, PCI 1002:744c rev cc, RDNA 3, 84 CUs / 42 WGPs, wave32, RADV Mesa 26.3.1)
;;;; by tools/vkcost (tools/vkcost/results/amd/rdna3/navi31/744c-cc/radv/v2/reference/fits.csv,
;;;; report.md above it). Its shader rows, latencies included, are model phoenix's
;;;; (src/isa/spirv/cost/amd/rdna3/phoenix.lisp, the empirically measured GFX11 / RDNA 3
;;;; compute unit): no ucas or shader-latency run measured navi31 yet (so :fadd-fs is omitted,
;;;; matching navi22's reuse of vangogh's RDNA 2 shader rows).

(in-package :isa.spirv)

(defcostmodel navi31 :isa :spirv :role :gpu :unit :fadd
  :doc "AMD Radeon RX 7900 XT (NAVI31, GFX1100, PCI 1002:744c, RDNA 3, 84 CUs / 42 WGPs, wave32) through SPIR-V: the shader rows, latencies included, of phoenix, the RDNA 3 chip empirically measured (the same GFX11 compute unit), as no shader-latency run measured this card; the Vulkan commands measured on the card (RADV, Mesa 26.3.1) by tools/vkcost"
  :props (:parent "rdna3" :banks 32 :bank-bytes 4 :warp 32 :subtexel 8
          :cus 84 :wgps 42 :simds-per-wgp 4 :vgpr-banks 4 :valu-raw-depth 5
          :folds ()
          :fuse ("lop3 = lut 3 : logic"
                 "imad(a: int, b: int, c: int) = a * b + c : imul"
                 "shl_add(a: int, k: const, b: int) = (a << k) + b : shift"
                 "shr_add(a: int, k: const, b: int) = (a >> k) + b : shift"
                 "ffma(a: float, b: float, c: float) = a * b + c : fmul contract"
                 "ffms(a: float, b: float, c: float) = a * b - c : fmul contract"
                 "ffmr(a: float, b: float, c: float) = c - a * b : fmul contract"
                 "fneg(a: float) = -a : 0 in fadd fmul"
                 "fabs(a: float) = abs(a) : 0 in fadd fmul"
                 "dpp_xor(v: any, lane: lane, k: const u4) = sg_shuffle(v, lane xor k) : 0 in fadd fmul iadd"
                 "dpp_quad(v: any, lane: lane, i: const u2) = sg_shuffle(v, (lane & 4294967292) | i) : 0 in fadd fmul iadd"))
  :rows
  ((:iadd (:x 5.11 1.00 nil nil :measured))
   (:logic (:x 5.11 1.00 nil nil :measured))
   (:shift (:x 5.11 1.00 nil nil :measured))
   (:imul (:x 8.25 2.25 nil nil :measured))
   (:idiv (:x nil 28.00 nil nil :derived))
   (:idivk (:x nil 6.50 nil nil :derived))
   (:cmp (:x 5.11 1.00 nil nil :measured))
   (:select (:x 5.11 1.00 nil nil :measured))
   (:minmax (:x 5.11 1.00 nil nil :measured))
   (:bitcnt (:x 5.11 1.00 nil nil :measured))
   (:conv (:x 5.11 1.00 nil nil :measured))
   (:bitcast (:x nil 0 nil nil :measured))
   (:fadd (:x 5.35 1.00 nil nil :measured))
   (:fmul (:x 5.35 1.00 nil nil :measured))
   (:fdiv (:x 10.07 3.10 nil nil :derived))
   (:fsqrt (:x 10.07 2.10 nil nil :measured))
   (:ftrans (:x 10.07 2.10 nil nil :measured))
   (:fpow (:x 15.42 4.20 nil nil :derived))
   (:f64 (:x 38.02 13.10 nil nil :measured))
   (:load (:x 110.40 44.00 nil nil :measured))
   (:store (:x 110.40 44.00 nil nil :measured))
   (:branch (:x 11.43 4.50 nil nil :measured))
   (:diverge (:x 9.45 3.80 nil nil :measured))
   (:barrier (:x 35.21 14.10 nil nil :measured))
   (:load-shared (:x 35.21 14.10 nil nil :measured))
   (:store-shared (:x 35.21 14.10 nil nil :measured))
   (:load-ubo (:x 49.20 20.00 nil nil :measured))
   (:load-stream (:x 627.00 200.00 nil nil :measured))
   (:store-stream (:x 627.00 200.00 nil nil :measured))
   (:bank-conflict (:x 30.40 12.10 nil nil :measured))
   (:sdiv (:x nil 28.00 nil nil :derived))
   (:sdivk (:x nil 6.50 nil nil :derived))
   (:irem (:x nil 28.00 nil nil :derived))
   (:iremk (:x nil 6.50 nil nil :derived))
   (:srem (:x nil 28.00 nil nil :derived))
   (:sremk (:x nil 6.50 nil nil :derived))
   (:udot4x8 (:x 5.35 1.00 nil nil :measured))
   (:sdot4x8 (:x 5.35 1.00 nil nil :measured))
   (:udot8x4 (:x 5.35 1.00 nil nil :measured))
   (:sdot8x4 (:x 5.35 1.00 nil nil :measured))
   (:udot4x8sat (:x 5.35 1.00 nil nil :measured))
   (:sdot4x8sat (:x 5.35 1.00 nil nil :measured))
   (:udot8x4sat (:x 5.35 1.00 nil nil :measured))
   (:sdot8x4sat (:x 5.35 1.00 nil nil :measured))
   (:sg-ballot (:x 27.10 11.20 nil nil :measured))
   (:sg-vote (:x 5.11 1.00 nil nil :measured))
   (:sg-shuffle (:x 3.40 1.35 nil nil :measured))
   (:sg-shuffle-xor (:x 2.51 1.00 nil nil :measured))
   (:sg-quad (:x 2.51 1.00 nil nil :measured))
   (:fdot2 (:x 5.35 0.52 nil nil :measured))))

;; Vulkan commands, measured on the card: for each command and group, the fit
;; cost = A + B1*C1 + B2*C2 ... of tools/vkcost/fit.py in ns, for the GPU time (:gpu)
;; and the CPU time (:cpu: the recording, or the call itself for one that records
;; nothing). A term is (category value-ns stderr-ns), A's category :a; :resid is the
;; worst |fit - median| / median of the group's points (core's COST-COMMAND-PRICE).
(defvkcost navi31 "pair barrier+barrier" "copy 256KiB; barrier t->t; barrier color->fragment (two calls)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 778.62 0.868)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 286.13 2.21))))
(defvkcost navi31 "pair barrier+barrier" "copy 256KiB; one barrier with both (merged)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 778.62 0.593)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 249.31 3.82))))
(defvkcost navi31 "pair barrier+barrier" "copy 4KiB; barrier t->t; barrier color->fragment (two calls)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 867.95 0.752)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 286.04 5.2))))
(defvkcost navi31 "pair barrier+barrier" "copy 4KiB; one barrier with both (merged)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 867.35 93.2)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 250.41 1.03))))
(defvkcost navi31 "pair barrier+barrier" "copy 4MiB; barrier t->t; barrier color->fragment (two calls)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 4765.45 6.28)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 287.76 1.85))))
(defvkcost navi31 "pair barrier+barrier" "copy 4MiB; one barrier with both (merged)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 4777.36 11.7)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 259.46 3.96))))
(defvkcost navi31 "pair barrier+barrier" "copy 64B; barrier t->t; barrier color->fragment (two calls)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 908.8 0.464)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 289.27 3.35))))
(defvkcost navi31 "pair barrier+barrier" "copy 64B; one barrier with both (merged)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 907.73 0.696)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 253.69 2.75))))
(defvkcost navi31 "pair barrier+barrier" "idle: barrier t->t; barrier color->fragment (two calls)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.21 0.043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 82.83 1.45))))
(defvkcost navi31 "pair barrier+barrier" "idle: one barrier with both (merged)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.22 0.0516)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 46.23 0.512))))
(defvkcost navi31 "pair barrier+copy" "copy 256KiB; barrier transfer->transfer"
  :gpu (:points 1 :resid 0.000 :terms ((:a 773.62 1.5)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 246.43 2.24))))
(defvkcost navi31 "pair barrier+copy" "copy 4KiB; barrier transfer->transfer"
  :gpu (:points 1 :resid 0.000 :terms ((:a 868.81 0.997)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 243.11 1.72))))
(defvkcost navi31 "pair barrier+copy" "copy 4MiB; barrier transfer->transfer"
  :gpu (:points 1 :resid 0.000 :terms ((:a 4770.19 9.45)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 247.78 10.7))))
(defvkcost navi31 "pair barrier+copy" "copy 64B; barrier transfer->transfer"
  :gpu (:points 1 :resid 0.000 :terms ((:a 908.31 0.512)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 243.62 1.98))))
(defvkcost navi31 "pair clear+draw" "clear-image + barriers + pass(load) + draw [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 2986.24 69.8)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 1427.99 4.16))))
(defvkcost navi31 "pair clear+draw" "pass(dontcare) + draw [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 564.83 5.7)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 239.94 2.72))))
(defvkcost navi31 "pair clear+draw" "pass(load op clear) + draw [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 3366.52 14.3)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 1123.5 2.31))))
(defvkcost navi31 "pair clear+draw" "pass(load op clear), no draw [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1551.61 18.4)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 887.97 3.71))))
(defvkcost navi31 "pair clear+draw" "pass(load) + draw [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 560.51 2.51)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 240.93 1.47))))
(defvkcost navi31 "pair clear+draw" "pass(load) + vkCmdClearAttachments + draw [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 3369.55 13.7)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 1120.25 7.77))))
(defvkcost navi31 "pair copy+copy" "one call, two regions"
  :gpu (:points 4 :resid 0.562 :terms ((:a 210.901 88.3) (:bytes 0.000433569 0.000307)))
  :cpu (:points 4 :resid 0.285 :terms ((:a 255.408 51.3) (:bytes 1.1159e-05 1.49e-05))))
(defvkcost navi31 "pair copy+copy" "two calls, disjoint"
  :gpu (:points 4 :resid 0.544 :terms ((:a 280.178 113) (:bytes 0.000445789 0.000332)))
  :cpu (:points 4 :resid 0.307 :terms ((:a 274.88 62) (:bytes 1.49484e-05 1.87e-05))))
(defvkcost navi31 "pair dispatch+barrier" "dispatch 1 groups of 64; barrier compute->compute [medium]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 813.97 1.39)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 69.32 0.632))))
(defvkcost navi31 "pair dispatch+barrier" "dispatch 1024 groups of 64; barrier compute->compute [medium]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 734.02 6.84)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 69.61 0.843))))
(defvkcost navi31 "pair dispatch+barrier" "dispatch 16 groups of 64; barrier compute->compute [medium]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 604.84 85.2)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 70.68 3.62))))
(defvkcost navi31 "pair dispatch+barrier" "dispatch 64 groups of 64; barrier compute->compute [medium]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 612.34 44)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 69.89 9.17))))
(defvkcost navi31 "reorder copies" "copy A 256KiB; barrier; copy B 256KiB; barrier"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1544.16 1.96)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 522.27 3.37))))
(defvkcost navi31 "reorder copies" "copy A 256KiB; copy B 256KiB; barrier"
  :gpu (:points 1 :resid 0.000 :terms ((:a 988.17 1.29)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 462.69 6.11))))
(defvkcost navi31 "reorder copies" "copy A 4KiB; barrier; copy B 4KiB; barrier"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1717.63 1.16)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 521.09 3.15))))
(defvkcost navi31 "reorder copies" "copy A 4KiB; copy B 4KiB; barrier"
  :gpu (:points 1 :resid 0.000 :terms ((:a 755.53 0.439)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 454.9 4.11))))
(defvkcost navi31 "reorder copies" "copy A 4MiB; barrier; copy B 4MiB; barrier"
  :gpu (:points 1 :resid 0.000 :terms ((:a 9515.39 5.36)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 518.77 1.61))))
(defvkcost navi31 "reorder copies" "copy A 4MiB; copy B 4MiB; barrier"
  :gpu (:points 1 :resid 0.000 :terms ((:a 9007.96 3.4)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 458.01 3.88))))
(defvkcost navi31 "reorder copies" "copy A 64B; barrier; copy B 64B; barrier"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1795.6 0.572)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 367.97 2.07))))
(defvkcost navi31 "reorder copies" "copy A 64B; copy B 64B; barrier"
  :gpu (:points 1 :resid 0.000 :terms ((:a 970.36 0.529)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 312.47 4.37))))
(defvkcost navi31 "vkCmdBeginRenderPass+End" "clear/dontcare"
  :gpu (:points 2 :resid 0.000 :terms ((:a 200.417 nil) (:color-attachments 1449.69 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 185.213 nil) (:color-attachments 745.217 nil))))
(defvkcost navi31 "vkCmdBeginRenderPass+End" "clear/store"
  :gpu (:points 2 :resid 0.000 :terms ((:a 266.837 nil) (:color-attachments 1416.05 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 179.34 nil) (:color-attachments 746.4 nil))))
(defvkcost navi31 "vkCmdBeginRenderPass+End" "dontcare/dontcare"
  :gpu (:points 2 :resid 0.000 :terms ((:a 59.07 nil) (:color-attachments 65.29 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 90.3367 nil) (:color-attachments 47.4433 nil))))
(defvkcost navi31 "vkCmdBeginRenderPass+End" "dontcare/store"
  :gpu (:points 2 :resid 0.000 :terms ((:a 59.2033 nil) (:color-attachments 65.4267 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 93.0867 nil) (:color-attachments 46.6533 nil))))
(defvkcost navi31 "vkCmdBeginRenderPass+End" "load/dontcare"
  :gpu (:points 2 :resid 0.000 :terms ((:a 61 nil) (:color-attachments 64.75 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 94.3633 nil) (:color-attachments 46.7867 nil))))
(defvkcost navi31 "vkCmdBeginRenderPass+End" "load/store"
  :gpu (:points 2 :resid 0.000 :terms ((:a 57.9067 nil) (:color-attachments 65.4033 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 95.3867 nil) (:color-attachments 46.2333 nil))))
(defvkcost navi31 "vkCmdBeginRendering+End" "1 color rgba8 + depth d32 1024, clear/store"
  :gpu (:points 1 :resid 0.000 :terms ((:a 2018.05 107)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 1171.99 6.39))))
(defvkcost navi31 "vkCmdBeginRendering+End" "1 color rgba8 + depth d32 1024, load/store"
  :gpu (:points 1 :resid 0.000 :terms ((:a 125.7 23.5)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 100.67 2.15))))
(defvkcost navi31 "vkCmdBeginRendering+End" "1 color rgba8 + depth, clear/store, +draw(3, half the target)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 4122.67 22.2)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 1409.99 2.47))))
(defvkcost navi31 "vkCmdBeginRendering+End" "1 color rgba8 + depth, dontcare/store, +draw(3, half the target)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 564.73 25.7)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 238.57 2.72))))
(defvkcost navi31 "vkCmdBeginRendering+End" "1 color rgba8 + depth, load/store, +draw(3, half the target)"
  :gpu (:points 1 :resid 0.000 :terms ((:a 565.19 2.55)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 240.09 0.911))))
(defvkcost navi31 "vkCmdBeginRendering+End" "clear/dontcare"
  :gpu (:points 4 :resid 0.039 :terms ((:a 182.699 96) (:color-attachments 1363.11 55)))
  :cpu (:points 4 :resid 0.004 :terms ((:a 137.304 5.67) (:color-attachments 715.746 3.21))))
(defvkcost navi31 "vkCmdBeginRendering+End" "clear/store"
  :gpu (:points 4 :resid 0.030 :terms ((:a 168.456 73.9) (:color-attachments 1363.55 42.5)))
  :cpu (:points 4 :resid 0.008 :terms ((:a 137.477 9.03) (:color-attachments 714.767 5.11))))
(defvkcost navi31 "vkCmdBeginRendering+End" "dontcare/dontcare"
  :gpu (:points 4 :resid 0.255 :terms ((:a 42.7895 31.4) (:color-attachments 49.306 16.1)))
  :cpu (:points 4 :resid 0.061 :terms ((:a 60.3104 6.48) (:color-attachments 21.2486 2.83))))
(defvkcost navi31 "vkCmdBeginRendering+End" "dontcare/store"
  :gpu (:points 4 :resid 0.169 :terms ((:a 78.3465 25.5) (:color-attachments 26.3164 11.1)))
  :cpu (:points 4 :resid 0.061 :terms ((:a 61.3396 6.86) (:color-attachments 20.8825 2.99))))
(defvkcost navi31 "vkCmdBeginRendering+End" "load/dontcare"
  :gpu (:points 4 :resid 0.225 :terms ((:a 80.4583 37.6) (:color-attachments 21.7439 16)))
  :cpu (:points 4 :resid 0.063 :terms ((:a 61.6288 6.82) (:color-attachments 20.7197 2.97))))
(defvkcost navi31 "vkCmdBeginRendering+End" "load/store"
  :gpu (:points 4 :resid 0.426 :terms ((:a 36.2949 32.2) (:color-attachments 36.3613 16)))
  :cpu (:points 4 :resid 0.051 :terms ((:a 61.8612 5.52) (:color-attachments 20.9967 2.4))))
(defvkcost navi31 "vkCmdBeginRendering+End" "only depth d32 1024, clear/store"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1035.28 7.76)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 399.72 1.73))))
(defvkcost navi31 "vkCmdBeginRendering+End" "only depth d32 1024, load/store"
  :gpu (:points 1 :resid 0.000 :terms ((:a 122.44 37)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 78.24 6.66))))
(defvkcost navi31 "vkCmdBindDescriptorBuffersEXT+Offsets" "bind buffers + set offsets [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 6.08 0.0516))))
(defvkcost navi31 "vkCmdBindDescriptorBuffersEXT+Offsets" "bind buffers + set offsets, +draw(3, 1px) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 6.39 1.95)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 21.27 0.684))))
(defvkcost navi31 "vkCmdBindDescriptorSets" "+draw"
  :gpu (:points 4 :resid 0.419 :terms ((:a 5.9361 2.12) (:sets -0.155839 0.737)))
  :cpu (:points 4 :resid 0.021 :terms ((:a 19.8996 0.516) (:sets 1.71969 0.201))))
(defvkcost navi31 "vkCmdBindDescriptorSets" "1 set, one dynamic UBO offset, alternate offsets [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 10.01 0.0903))))
(defvkcost navi31 "vkCmdBindDescriptorSets" "1 set, one dynamic UBO offset, alternate offsets, +draw(3, 1px) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 19.75 7.58)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 23.97 8.68))))
(defvkcost navi31 "vkCmdBindDescriptorSets" "alone"
  :gpu (:points 4 :resid 0.000 :terms ((:a 0 0) (:sets 0 0)))
  :cpu (:points 4 :resid 0.006 :terms ((:a 5.70355 0.0555) (:sets 1.91308 0.0241))))
(defvkcost navi31 "vkCmdBindDescriptorSets" "compute, 1 set, alternate [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 7.5 0.314))))
(defvkcost navi31 "vkCmdBindDescriptorSets" "compute, 1 set, alternate, +dispatch(1) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 13.12 0.361)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 30.25 0.761))))
(defvkcost navi31 "vkCmdBindIndexBuffer" "uint32, alternate offsets [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 3.04 0.0258))))
(defvkcost navi31 "vkCmdBindIndexBuffer" "uint32, alternate offsets, +draw(3, 1px) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 5.13 1.95)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 11.82 0.408))))
(defvkcost navi31 "vkCmdBindPipeline" "compute, same pipeline again [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 4 0.0774))))
(defvkcost navi31 "vkCmdBindPipeline" "compute, same pipeline again, +dispatch(1) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 22.87 4.75)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 25.61 0.206))))
(defvkcost navi31 "vkCmdBindPipeline" "compute, switch trivial<->medium [trivial|medium]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0.0043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 6.55 0.267))))
(defvkcost navi31 "vkCmdBindPipeline" "compute, switch trivial<->medium, +dispatch(1) [trivial|medium]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 89.17 34.1)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 35.99 0.284))))
(defvkcost navi31 "vkCmdBindPipeline" "graphics, same pipeline again [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 29.45 0.383))))
(defvkcost navi31 "vkCmdBindPipeline" "graphics, same pipeline again, +draw(3, 1px) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 9.49 1.96)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 66.89 4.38))))
(defvkcost navi31 "vkCmdBindPipeline" "graphics, switch shaders trivial<->medium [trivial|medium]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 59.61 0.714))))
(defvkcost navi31 "vkCmdBindPipeline" "graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 345.07 38.6)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 204.18 2.24))))
(defvkcost navi31 "vkCmdBindPipeline" "graphics, switch state blend off<->on [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 60.15 0.645))))
(defvkcost navi31 "vkCmdBindPipeline" "graphics, switch state blend off<->on, +draw(3, 1px) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 274.1 17.7)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 220.61 0.903))))
(defvkcost navi31 "vkCmdBindPipeline" "graphics, switch state depth off<->on [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 58.26 0.533))))
(defvkcost navi31 "vkCmdBindPipeline" "graphics, switch state depth off<->on, +draw(3, 1px) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 330.51 52.2)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 193.31 1.52))))
(defvkcost navi31 "vkCmdBindVertexBuffers" "1 binding, alternate buffers [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 8.57 0.219))))
(defvkcost navi31 "vkCmdBindVertexBuffers" "1 binding, alternate buffers, +draw(3, 1px) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 5.13 0.795)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 18.19 0.735))))
(defvkcost navi31 "vkCmdBlitImage" "rgba16f, linear"
  :gpu (:points 2 :resid 0.000 :terms ((:a 1679.87 nil) (:dst-pixels 0.00713544 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 1006.99 nil) (:dst-pixels -6.94275e-06 nil))))
(defvkcost navi31 "vkCmdBlitImage" "rgba32f, linear"
  :gpu (:points 2 :resid 0.000 :terms ((:a 4144.84 nil) (:dst-pixels 0.013668 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 995.39 nil) (:dst-pixels 5.6076e-06 nil))))
(defvkcost navi31 "vkCmdBlitImage" "rgba8, linear"
  :gpu (:points 2 :resid 0.000 :terms ((:a 857.413 nil) (:dst-pixels 0.00230376 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 1005.11 nil) (:dst-pixels 7.82013e-06 nil))))
(defvkcost navi31 "vkCmdBlitImage" "rgba8, nearest"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1460.49 1.72)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 1012.38 2.21))))
(defvkcost navi31 "vkCmdBlitImage" "rgba8->rgba16f, linear"
  :gpu (:points 1 :resid 0.000 :terms ((:a 6113.91 53.7)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 1000.13 3.9))))
(defvkcost navi31 "vkCmdClearAttachments" "color, in pass"
  :gpu (:points 2 :resid 0.000 :terms ((:a 266.997 nil) (:pixels 0.00121423 nil)))
  :cpu (:points 2 :resid 0.000 :terms ((:a 402.165 nil) (:pixels 0.000313706 nil))))
(defvkcost navi31 "vkCmdClearAttachments" "depth, in pass"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1198.75 3.16)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 376.61 2.46))))
(defvkcost navi31 "vkCmdClearColorImage" "color"
  :gpu (:points 5 :resid 0.039 :terms ((:a 217.911 12) (:bytes 0.000647366 1.02e-05)))
  :cpu (:points 5 :resid 0.006 :terms ((:a 947.506 3.28) (:bytes -1.08104e-07 1.05e-07))))
(defvkcost navi31 "vkCmdClearDepthStencilImage" "depth d32 1024x1024"
  :gpu (:points 1 :resid 0.000 :terms ((:a 517.78 2.29)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 381.78 2.84))))
(defvkcost navi31 "vkCmdCopyBuffer" "src device-local"
  :gpu (:points 6 :resid 0.840 :terms ((:a 138.563 54.7) (:bytes 0.000465597 0.000348)))
  :cpu (:points 6 :resid 0.006 :terms ((:a 184.863 0.345) (:bytes 1.27379e-07 1.31e-08))))
(defvkcost navi31 "vkCmdCopyBuffer" "src host-visible"
  :gpu (:points 6 :resid 0.999 :terms ((:a 167.99 71) (:bytes 4.47136e-05 0.000547)))
  :cpu (:points 6 :resid 0.021 :terms ((:a 186.418 1.19) (:bytes 9.48205e-07 5.56e-08))))
(defvkcost navi31 "vkCmdCopyBufferToImage" "rgba8, src device-local"
  :gpu (:points 6 :resid 0.722 :terms ((:a 374.951 86.2) (:bytes 0.000790421 0.00029)))
  :cpu (:points 6 :resid 0.006 :terms ((:a 886.626 1.65) (:bytes -6.01373e-08 5.98e-08))))
(defvkcost navi31 "vkCmdCopyBufferToImage" "rgba8, src host-visible"
  :gpu (:points 6 :resid 0.979 :terms ((:a 377.276 115) (:bytes 0.000812153 0.000485)))
  :cpu (:points 6 :resid 0.020 :terms ((:a 883.166 4.53) (:bytes 4.66845e-06 2.14e-07))))
(defvkcost navi31 "vkCmdDispatch" "1 group, alone (the +dispatch baseline) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 7.51 1.96)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 17.38 0.503))))
(defvkcost navi31 "vkCmdDispatch" "heavy"
  :gpu (:points 4 :resid 0.023 :terms ((:a 8.24963 0.302) (:groups-of-64 5.05161 0.0654)))
  :cpu (:points 4 :resid 0.121 :terms ((:a 17.9028 1.05) (:groups-of-64 0.000225962 0.000146))))
(defvkcost navi31 "vkCmdDispatch" "medium"
  :gpu (:points 4 :resid 0.031 :terms ((:a 9.56381 0.286) (:groups-of-64 0.250215 0.00513)))
  :cpu (:points 4 :resid 0.006 :terms ((:a 17.3187 0.0584) (:groups-of-64 0.000170155 7.96e-06))))
(defvkcost navi31 "vkCmdDispatch" "trivial"
  :gpu (:points 4 :resid 0.487 :terms ((:a 7.83018 2.66) (:groups-of-64 0.251392 0.0585)))
  :cpu (:points 4 :resid 0.020 :terms ((:a 17.2551 0.175) (:groups-of-64 0.000260979 2.53e-05))))
(defvkcost navi31 "vkCmdDispatchIndirect" "64 groups of 64 [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 39.17 14.6)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 15.79 0.168))))
(defvkcost navi31 "vkCmdDraw" "3 vertices, 1px, alone (the +draw baseline) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 5.15 1.96)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 9.91 2.67))))
(defvkcost navi31 "vkCmdDraw" "3 vertices, 1px, alone (the +draw baseline) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 5.9 1.96)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 9.1 0.477))))
(defvkcost navi31 "vkCmdDraw" "heavy, blend off, depth off"
  :gpu (:points 8 :resid 0.546 :terms ((:a 5.05715 1.54) (:vertices 0.0146144 0.00259) (:pixels 0.121326 0.02)))
  :cpu (:points 8 :resid 0.185 :terms ((:a 9.39883 0.689) (:vertices 3.24843e-06 1.31e-06) (:pixels 6.36583e-06 2.01e-06))))
(defvkcost navi31 "vkCmdDraw" "heavy, blend off, depth on"
  :gpu (:points 8 :resid 0.546 :terms ((:a 5.05782 1.53) (:vertices 0.0146212 0.00257) (:pixels 0.12107 0.0198)))
  :cpu (:points 8 :resid 0.156 :terms ((:a 9.97306 0.714) (:vertices 2.6479e-06 1.28e-06) (:pixels 5.76354e-06 2.02e-06))))
(defvkcost navi31 "vkCmdDraw" "heavy, blend on, depth off"
  :gpu (:points 8 :resid 0.546 :terms ((:a 5.05748 1.52) (:vertices 0.014613 0.00256) (:pixels 0.120778 0.0196)))
  :cpu (:points 8 :resid 0.186 :terms ((:a 9.78186 0.627) (:vertices 2.82348e-06 1.17e-06) (:pixels 6.44203e-06 1.83e-06))))
(defvkcost navi31 "vkCmdDraw" "heavy, blend on, depth on"
  :gpu (:points 8 :resid 0.544 :terms ((:a 5.54187 1.65) (:vertices 0.0148546 0.00259) (:pixels 0.12102 0.0195)))
  :cpu (:points 8 :resid 0.182 :terms ((:a 9.579 0.634) (:vertices 3.39404e-06 1.22e-06) (:pixels 6.2203e-06 1.86e-06))))
(defvkcost navi31 "vkCmdDraw" "medium, blend off, depth off"
  :gpu (:points 8 :resid 0.299 :terms ((:a 6.43713 1.31) (:vertices 0.0151598 0.00161) (:pixels 0.00680798 0.000853)))
  :cpu (:points 8 :resid 0.421 :terms ((:a 10.3107 1.22) (:vertices 6.42628e-07 2.09e-06) (:pixels 4.51158e-06 3.53e-06))))
(defvkcost navi31 "vkCmdDraw" "medium, blend off, depth on"
  :gpu (:points 8 :resid 0.349 :terms ((:a 5.01221 1.1) (:vertices 0.0153518 0.00175) (:pixels 0.00686435 0.00093)))
  :cpu (:points 8 :resid 0.574 :terms ((:a 10.271 1.65) (:vertices 2.18873e-07 2.93e-06) (:pixels 6.09761e-06 5.12e-06))))
(defvkcost navi31 "vkCmdDraw" "medium, blend on, depth off"
  :gpu (:points 8 :resid 0.211 :terms ((:a 9.10679 1.42) (:vertices 0.0147231 0.00122) (:pixels 0.00650661 0.000619)))
  :cpu (:points 8 :resid 0.323 :terms ((:a 10.3775 1.17) (:vertices 1.63573e-07 2.04e-06) (:pixels 6.74198e-06 3.54e-06))))
(defvkcost navi31 "vkCmdDraw" "medium, blend on, depth on"
  :gpu (:points 8 :resid 0.201 :terms ((:a 5.09663 0.754) (:vertices 0.0151504 0.00116) (:pixels 0.00660966 0.000602)))
  :cpu (:points 8 :resid 0.582 :terms ((:a 10.3628 1.61) (:vertices 2.1022e-07 2.72e-06) (:pixels 4.70073e-06 4.74e-06))))
(defvkcost navi31 "vkCmdDraw" "trivial, blend off, depth off"
  :gpu (:points 8 :resid 0.665 :terms ((:a 4.99431 2.06) (:vertices 0.0159593 0.00322) (:pixels 0.00131311 0.000393)))
  :cpu (:points 8 :resid 0.118 :terms ((:a 10.088 0.609) (:vertices 1.96676e-06 1.02e-06) (:pixels 8.80722e-07 1.59e-06))))
(defvkcost navi31 "vkCmdDraw" "trivial, blend off, depth on"
  :gpu (:points 8 :resid 0.655 :terms ((:a 4.97538 2.01) (:vertices 0.0159533 0.00315) (:pixels 0.00137955 0.000401)))
  :cpu (:points 8 :resid 0.129 :terms ((:a 9.89849 0.483) (:vertices 2.06623e-06 8.2e-07) (:pixels 1.24055e-06 1.27e-06))))
(defvkcost navi31 "vkCmdDraw" "trivial, blend on, depth off"
  :gpu (:points 8 :resid 0.439 :terms ((:a 5.01385 1.25) (:vertices 0.0154948 0.00195) (:pixels 0.00433116 0.000686)))
  :cpu (:points 8 :resid 0.121 :terms ((:a 10.3312 0.569) (:vertices 9.8542e-07 9.33e-07) (:pixels 2.24454e-06 1.52e-06))))
(defvkcost navi31 "vkCmdDraw" "trivial, blend on, depth on"
  :gpu (:points 8 :resid 0.457 :terms ((:a 5.01357 1.29) (:vertices 0.0154901 0.00202) (:pixels 0.00438343 0.000721)))
  :cpu (:points 8 :resid 0.123 :terms ((:a 10.1437 0.461) (:vertices 9.19913e-07 7.53e-07) (:pixels 2.40627e-06 1.23e-06))))
(defvkcost navi31 "vkCmdDrawIndexed" "3 vertices, 1px [trivial, blend off, depth off]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 14.61 2.34)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 9.86 0.288))))
(defvkcost navi31 "vkCmdDrawIndexed" "98304 vertices, half the target [trivial, blend off, depth off]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 6730.43 12.6)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 12.99 0.752))))
(defvkcost navi31 "vkCmdDrawIndexedIndirect" "1px"
  :gpu (:points 4 :resid 0.593 :terms ((:a 74.7074 31.4) (:draws 9.01042 3.66)))
  :cpu (:points 4 :resid 0.012 :terms ((:a 11.0736 0.0788) (:draws 0.00235637 0.0024))))
(defvkcost navi31 "vkCmdDrawIndexedIndirect" "half the target"
  :gpu (:points 4 :resid 0.011 :terms ((:a 33.1586 7.94) (:draws 598.999 3.95)))
  :cpu (:points 4 :resid 0.243 :terms ((:a 14.3248 1.9) (:draws 0.00173907 0.0569))))
(defvkcost navi31 "vkCmdDrawIndirect" "1px"
  :gpu (:points 4 :resid 0.550 :terms ((:a 90.0438 33.3) (:draws 7.9112 3.26)))
  :cpu (:points 4 :resid 0.028 :terms ((:a 11.7629 0.195) (:draws -0.00237876 0.00587))))
(defvkcost navi31 "vkCmdDrawIndirect" "half the target"
  :gpu (:points 4 :resid 0.003 :terms ((:a 2.37858 1.95) (:draws 603.194 1.01)))
  :cpu (:points 4 :resid 0.114 :terms ((:a 13.5803 1.05) (:draws 0.0198244 0.033))))
(defvkcost navi31 "vkCmdPipelineBarrier" "buffer 256B transfer->transfer, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.19 0.043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 46.14 1.2))))
(defvkcost navi31 "vkCmdPipelineBarrier" "buffer 64MiB transfer->compute, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.17 0.043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 46.95 2.93))))
(defvkcost navi31 "vkCmdPipelineBarrier" "buffer 64MiB transfer->transfer, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.19 0.0473)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 46.45 1.69))))
(defvkcost navi31 "vkCmdPipelineBarrier" "execution only all->all, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.17 0.0344)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 45.96 1.33))))
(defvkcost navi31 "vkCmdPipelineBarrier" "image 1024 d32 depth-attachment<->shader-read, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.25 0.0215)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 72.97 10.9))))
(defvkcost navi31 "vkCmdPipelineBarrier" "image 1024 rgba8 color-attachment<->shader-read, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.27 0.0387)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 83.52 1.41))))
(defvkcost navi31 "vkCmdPipelineBarrier" "image 1024 rgba8 undefined->color-attachment (discard), sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 548.12 15.3)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 281.51 3.88))))
(defvkcost navi31 "vkCmdPipelineBarrier" "image 4096 rgba8 transfer-dst<->general, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.2 0.0387)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 64.33 7.24))))
(defvkcost navi31 "vkCmdPipelineBarrier" "image 4096 rgba8 transfer-dst<->transfer-src, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.14 0.0344)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 62.1 0.662))))
(defvkcost navi31 "vkCmdPipelineBarrier" "memory all->all, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.19 0.043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 63.55 0.735))))
(defvkcost navi31 "vkCmdPipelineBarrier" "memory color-attachment->fragment, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.21 0.0473)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 47.51 4.74))))
(defvkcost navi31 "vkCmdPipelineBarrier" "memory compute->compute (same stage), sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.15 0.0258)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 47 4.73))))
(defvkcost navi31 "vkCmdPipelineBarrier" "memory compute->indirect+vertex-input, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.15 0.0344)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 46.18 1.14))))
(defvkcost navi31 "vkCmdPipelineBarrier" "memory transfer->fragment, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.17 0.043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 47.06 1.24))))
(defvkcost navi31 "vkCmdPipelineBarrier" "memory transfer->transfer (same stage), sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.19 0.0473)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 47.03 0.868))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "buffer 256B transfer->transfer, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.22 0.0473)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 39.1 0.692))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "buffer 64MiB transfer->compute, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.25 0.043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 39.81 0.576))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "buffer 64MiB transfer->transfer, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.2 0.0516)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 39.28 0.34))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "buffer barriers"
  :gpu (:points 5 :resid 0.207 :terms ((:a 0.194922 0.0224) (:buffer-barriers 0.00677543 0.00326)))
  :cpu (:points 5 :resid 0.041 :terms ((:a 30.9036 1.28) (:buffer-barriers 7.29253 0.315))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "execution only all->all, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.09 0.0301)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 38.75 0.52))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "image 1024 d32 depth-attachment<->shader-read, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.22 0.0301)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 63.91 0.705))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "image 1024 rgba8 color-attachment<->shader-read, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.22 0.0301)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 72.57 1.42))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "image 1024 rgba8 undefined->color-attachment (discard), sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 548.03 8.12)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 264.12 3.13))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "image 4096 rgba8 transfer-dst<->general, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.14 0.0387)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 55.52 0.782))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "image 4096 rgba8 transfer-dst<->transfer-src, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.15 0.0387)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 55.35 7.18))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "image barriers"
  :gpu (:points 3 :resid 0.148 :terms ((:a 0.176517 0.0441) (:image-barriers 0.0267094 0.0188)))
  :cpu (:points 3 :resid 0.002 :terms ((:a 41.1951 0.267) (:image-barriers 32.6893 0.142))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "memory all->all, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.2 0.043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 54.41 1.01))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "memory color-attachment->fragment, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.18 0.0473)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 41.07 0.314))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "memory compute->compute (same stage), sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.14 0.0301)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 41.08 5.97))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "memory compute->indirect+vertex-input, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.15 0.0301)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 40.63 4.58))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "memory transfer->fragment, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.23 0.043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 39.91 0.464))))
(defvkcost navi31 "vkCmdPipelineBarrier2" "memory transfer->transfer (same stage), sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0.19 0.0473)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 39.42 5.61))))
(defvkcost navi31 "vkCmdPushConstants" "+draw"
  :gpu (:points 3 :resid 0.138 :terms ((:a 21.5746 4.01) (:bytes -0.0759703 0.0408)))
  :cpu (:points 3 :resid 0.017 :terms ((:a 29.4478 0.651) (:bytes -0.00610274 0.00778))))
(defvkcost navi31 "vkCmdPushConstants" "alone"
  :gpu (:points 4 :resid 0.000 :terms ((:a 0 0) (:bytes 0 0)))
  :cpu (:points 4 :resid 0.101 :terms ((:a 4.01149 0.31) (:bytes 0.0165719 0.00529))))
(defvkcost navi31 "vkCmdPushDescriptorSetKHR" "1 UBO, alternate offsets [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 16.56 0.125))))
(defvkcost navi31 "vkCmdPushDescriptorSetKHR" "1 UBO, alternate offsets, +draw(3, 1px) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 5.15 1.98)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 29.58 11.4))))
(defvkcost navi31 "vkCmdSetBlendConstants" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0.0043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 4.47 0.0344))))
(defvkcost navi31 "vkCmdSetBlendConstants" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 154.25 33.2)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 26.94 0.907))))
(defvkcost navi31 "vkCmdSetColorBlendEnableEXT" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 3.02 0.176))))
(defvkcost navi31 "vkCmdSetColorBlendEnableEXT" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 160.25 30.9)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 103.06 1.37))))
(defvkcost navi31 "vkCmdSetColorWriteMaskEXT" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 3.04 0))))
(defvkcost navi31 "vkCmdSetColorWriteMaskEXT" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 163.19 3.5)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 126.9 2.51))))
(defvkcost navi31 "vkCmdSetCullMode" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 2.73 0.0215))))
(defvkcost navi31 "vkCmdSetCullMode" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 82.39 8.05)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 29.82 0.533))))
(defvkcost navi31 "vkCmdSetDepthBias" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 5 0.116))))
(defvkcost navi31 "vkCmdSetDepthBias" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 85.93 1.45)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 28.78 0.985))))
(defvkcost navi31 "vkCmdSetDepthCompareOp" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 2.56 0.606))))
(defvkcost navi31 "vkCmdSetDepthCompareOp" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 9.68 1.98)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 37.81 1.57))))
(defvkcost navi31 "vkCmdSetDepthTestEnable" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 2.55 0.628))))
(defvkcost navi31 "vkCmdSetDepthTestEnable" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 86.04 33.8)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 34.66 0.37))))
(defvkcost navi31 "vkCmdSetDepthWriteEnable" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 2.69 0.555))))
(defvkcost navi31 "vkCmdSetDepthWriteEnable" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 5.25 1.97)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 36.5 1.87))))
(defvkcost navi31 "vkCmdSetDescriptorBufferOffsetsEXT" "offsets only, alternate [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 4.84 0.0387))))
(defvkcost navi31 "vkCmdSetDescriptorBufferOffsetsEXT" "offsets only, alternate, +draw(3, 1px) [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 5.13 2.01)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 20.39 0.537))))
(defvkcost navi31 "vkCmdSetEvent/vkCmdWaitEvents" "reset, transfer->transfer, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 260.12 0.0516)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 11.91 0.0946))))
(defvkcost navi31 "vkCmdSetEvent/vkCmdWaitEvents" "set+wait+reset, transfer->transfer, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1403.05 3.14)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 128.27 1.7))))
(defvkcost navi31 "vkCmdSetEvent/vkCmdWaitEvents" "set+wait, transfer->transfer, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1323.58 2.79)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 117.07 3.46))))
(defvkcost navi31 "vkCmdSetEvent/vkCmdWaitEvents" "set, transfer->transfer, sync1"
  :gpu (:points 1 :resid 0.000 :terms ((:a 260.13 0.043)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 13.83 5.74))))
(defvkcost navi31 "vkCmdSetEvent2/vkCmdWaitEvents2" "reset, transfer->transfer, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 260.12 0.215)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 11.4 0.086))))
(defvkcost navi31 "vkCmdSetEvent2/vkCmdWaitEvents2" "set+wait+reset, transfer->transfer, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1404.39 4.14)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 76.91 2.03))))
(defvkcost navi31 "vkCmdSetEvent2/vkCmdWaitEvents2" "set+wait, transfer->transfer, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 1325.86 2.35)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 68.56 1.84))))
(defvkcost navi31 "vkCmdSetEvent2/vkCmdWaitEvents2" "set, transfer->transfer, sync2"
  :gpu (:points 1 :resid 0.000 :terms ((:a 260.21 0.0946)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 12.75 0.133))))
(defvkcost navi31 "vkCmdSetFrontFace" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 2.55 0.0258))))
(defvkcost navi31 "vkCmdSetFrontFace" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 82.46 30.6)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 29.09 0.374))))
(defvkcost navi31 "vkCmdSetScissor" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 4.47 0.0774))))
(defvkcost navi31 "vkCmdSetScissor" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 82.52 33.4)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 28.33 0.873))))
(defvkcost navi31 "vkCmdSetStencilReference" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 2.37 0.0129))))
(defvkcost navi31 "vkCmdSetStencilReference" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 5.14 1.97)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 10.6 0.469))))
(defvkcost navi31 "vkCmdSetViewport" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 0 0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 7.82 1.07))))
(defvkcost navi31 "vkCmdSetViewport" "alternate values, +draw(3, 1px) [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 163.78 31.7)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 41.58 1.09))))
(defvkcost navi31 "vkGetFenceStatus" "signaled fence"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 305.46 3.91))))
(defvkcost navi31 "vkGetSemaphoreCounterValue" "timeline"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 285.68 5.41))))
(defvkcost navi31 "vkQueueSubmit" "empty"
  :gpu nil
  :cpu (:points 7 :resid 0.015 :terms ((:a 3029.21 20.3) (:command-buffers 176.588 1.78))))
(defvkcost navi31 "vkQueueSubmit" "fill64"
  :gpu nil
  :cpu (:points 7 :resid 0.024 :terms ((:a 3201.58 37.4) (:command-buffers 176.26 3.21))))
(defvkcost navi31 "vkQueueSubmit2" "1 command buffer empty, timeline signal"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 3320.78 98))))
(defvkcost navi31 "vkQueueSubmit2" "empty"
  :gpu nil
  :cpu (:points 7 :resid 0.008 :terms ((:a 2979.86 13.4) (:command-buffers 174.066 1.17))))
(defvkcost navi31 "vkQueueSubmit2" "fill64"
  :gpu nil
  :cpu (:points 7 :resid 0.019 :terms ((:a 3198.55 29.1) (:command-buffers 176.456 2.49))))
(defvkcost navi31 "vkQueueWaitIdle" "submit+wait round trip"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 21284.7 603))))
(defvkcost navi31 "vkResetFences" "unsignaled fence"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 243.45 2.64))))
(defvkcost navi31 "vkSignalSemaphore" "host signal"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 381.39 2.98))))
(defvkcost navi31 "vkWaitForFences" "signaled fence"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 320.09 5.56))))
(defvkcost navi31 "vkWaitForFences" "submit+wait round trip"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 20957.3 83.7))))
(defvkcost navi31 "vkWaitSemaphores" "submit+wait round trip"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 21931.2 627))))
(defvkcost navi31 "vkWaitSemaphores" "value reached"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 335.5 2.78))))
