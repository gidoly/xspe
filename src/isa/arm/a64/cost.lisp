;;;; cost.lisp - AArch64 A64 instruction cost pricing and real-silicon A64 CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Prices A64 instructions through the operations each DEFA64 body performs
;;;; (COST-SEM-ENTRY, src/core/cost.lisp). By default A64-INSN-COST keeps GENERIC-CPU
;;;; for host-neutral builds, and registers four hardware-calibrated A64 silicon cost
;;;; models captured directly on real Android devices via Amberlith's universal soccost
;;;; suite (scarletnx/amberlith#272):
;;;;
;;;;   - A64-A53         : SM6115 (bengal) little cluster, 4x Cortex-A53 @ 1.805 GHz
;;;;   - A64-A73         : SM6115 (bengal) big cluster,    4x Cortex-A73 @ 2.016 GHz
;;;;   - A64-ORYON-PERF  : SM8750 (sun)    perf cluster,   6x Oryon Perf @ 3.533 GHz
;;;;   - A64-ORYON-PRIME : SM8750 (sun)    prime cluster,  2x Oryon Prime @ 4.320 GHz
;;;;
;;;; Registering these models preserves the build's *COST-CPU* so x86-64 builds keep
;;;; their own host cost model while A64-targeting planners and tests query any real
;;;; A64 core model directly via FIND-COST-MODEL or (A64-INSN-COST insn model).

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *a64-cost-models* nil
    "registered hardware-calibrated A64 cost model symbols")

  (defun register-a64-cost (name unit doc props rows)
    "Register an A64 CPU cost model in core without clobbering the build's *COST-CPU*."
    (let ((cpu *cost-cpu*))
      (core::register-cost-model name :a64 :cpu unit doc props rows)
      (setq *cost-cpu* cpu)
      (pushnew name *a64-cost-models*)
      name))

  ;; Cycle latencies and reciprocal throughputs below are converted directly from
  ;; Amberlith soccost median picosecond measurements at each cluster's peak clock
  ;; (cycles = ps * clock_mhz / 1e6; :amberlith marks directly measured operation kinds,
  ;; :scaled marks unmeasured kinds derived from the cluster's measured ALU/NEON/div ratios).

  (register-a64-cost
   'a64-a53 :cycle
   "ARM Cortex-A53 (SM6115 little cluster, 4x @ 1.805 GHz, in-order, Amberlith real-silicon calibrated)"
   '(:soc "SM6115" :platform "bengal" :cluster :little
     :cores 4 :clock-mhz 1805 :in-order t :cntfrq-hz 19200000
     :features ("a64" "neon" "fp" "crc")
     :alu-lat-ps 567 :alu-tput-ps 349 :bitfield-lat-ps 1316 :mul-lat-ps 3299
     :udiv-lat-ps 11075 :sdiv-lat-ps 9367 :branch-mispredict-ps 7623
     :neon-add-lat-ps 1259 :neon-fmla-lat-ps 2758 :neon-fmla-tput-ps 597
     :neon-tbl-lat-ps 1338 :neon-l1-bw-mbps 14177 :cas-lat-ps 12417
     :l1-hit-ps 1706 :l2-256k-ps 10265 :l2-512k-ps 139523 :llc-2m-ns 159 :ram-miss-ns 194
     :ram-read-mbps 2228 :ram-write-mbps 6847 :ram-copy-mbps 3867
     :intra-cluster-bounce-ns 357 :cross-cluster-bounce-ns 380
     :cntvct-read-ps 209175 :clock-gettime-ns 465
     :rates (((:cpu :read :lpddr) 448833) ((:cpu :write :lpddr) 146049) ((:cpu :copy :lpddr) 258598)))
   '((:alu        (:x 1.0  0.63 1 "ALU"  :amberlith))
     (:shift      (:x 2.4  0.63 1 "ALU"  :amberlith))
     (:bitmanip   (:x 2.4  0.63 1 "ALU"  :amberlith))
     (:bitcnt     (:x 2.4  0.63 1 "ALU"  :scaled))
     (:select     (:x 1.0  0.63 1 "ALU"  :scaled))
     (:setcc      (:x 1.0  0.63 1 "ALU"  :scaled))
     (:carry      (:x 1.0  0.63 1 "ALU"  :scaled))
     (:mul        (:x 6.0  2.0  1 "MAC"  :amberlith))
     (:mulh       (:x 6.0  2.0  1 "MAC"  :scaled))
     (:div32      (:x 17.0 17.0 1 "DIV"  :amberlith))
     (:div64      (:x 20.0 20.0 1 "DIV"  :amberlith))
     (:branch     (:x 1.0  1.0  1 "BR"   :amberlith))
     (:load       (:x 3.1  1.0  1 "LDST" :amberlith))
     (:store      (:x 1.0  1.0  1 "LDST" :amberlith))
     (:atomic     (:x 22.4 22.4 2 "LDST" :amberlith))
     (:fence      (:x 10.0 10.0 1 "SYS"  :scaled))
     (:timestamp  (:x 378  378  1 "SYS"  :amberlith))
     (:fadd       (:x 4.0  1.0  1 "FP"   :scaled))
     (:fmul       (:x 4.0  1.0  1 "FP"   :scaled))
     (:fma        (:x 5.0  1.08 1 "FP"   :amberlith))
     (:fdiv32     (:x 14.0 14.0 1 "FPDIV" :scaled))
     (:fdiv64     (:x 24.0 24.0 1 "FPDIV" :scaled))
     (:fsqrt32    (:x 14.0 14.0 1 "FPDIV" :scaled))
     (:fsqrt64    (:x 24.0 24.0 1 "FPDIV" :scaled))
     (:fcmp       (:x 4.0  1.0  1 "FP"   :scaled))
     (:fcvt       (:x 4.0  1.0  1 "FP"   :scaled))
     (:fround     (:x 4.0  1.0  1 "FP"   :scaled))
     (:fminmax    (:x 4.0  1.0  1 "FP"   :scaled))
     (:frcp       (:x 4.0  1.0  1 "FP"   :scaled))
     (:cvt-i2f    (:x 5.0  1.0  1 "FP"   :scaled))
     (:cvt-f2i    (:x 5.0  1.0  1 "FP"   :scaled))
     (:mov-f2i    (:x 4.0  1.0  1 "FP"   :scaled))
     (:mov-i2f    (:x 4.0  1.0  1 "FP"   :scaled))
     (:valu       (:x 2.3  1.0  1 "NEON" :amberlith))
     (:vcmp       (:x 2.3  1.0  1 "NEON" :scaled))
     (:vshift     (:x 2.4  1.0  1 "NEON" :scaled))
     (:vmul       (:x 5.0  1.08 1 "NEON" :scaled))
     (:vmul32     (:x 5.0  1.08 1 "NEON" :scaled))
     (:vmul64     (:x 6.0  2.0  1 "NEON" :scaled))
     (:vshuf      (:x 2.4  1.0  1 "NEON" :amberlith))
     (:vperm      (:x 2.4  1.0  1 "NEON" :amberlith))
     (:vblend     (:x 2.3  1.0  1 "NEON" :scaled))
     (:vselect    (:x 2.3  1.0  1 "NEON" :scaled))
     (:vextract   (:x 2.4  1.0  1 "NEON" :scaled))
     (:vinsert    (:x 2.4  1.0  1 "NEON" :scaled))
     (:vwiden     (:x 2.4  1.0  1 "NEON" :scaled))
     (:vhadd      (:x 3.0  1.0  1 "NEON" :scaled))
     (:vcvt       (:x 4.0  1.0  1 "NEON" :scaled))
     (:vbitcnt    (:x 2.4  1.0  1 "NEON" :scaled))
     (:vload      (:x 3.1  1.0  1 "LDST" :amberlith))
     (:vstore     (:x 1.0  1.0  1 "LDST" :amberlith))
     (:crc        (:x 3.0  1.0  1 "CRC"  :scaled))
     (:clmul      (:x 4.0  1.0  1 "NEON" :scaled))))

  (register-a64-cost
   'a64-a73 :cycle
   "ARM Cortex-A73 (SM6115 big cluster, 4x @ 2.016 GHz, out-of-order, Amberlith real-silicon calibrated)"
   '(:soc "SM6115" :platform "bengal" :cluster :big
     :cores 4 :clock-mhz 2016 :in-order nil :cntfrq-hz 19200000
     :features ("a64" "neon" "fp" "crc")
     :alu-lat-ps 497 :alu-tput-ps 280 :bitfield-lat-ps 747 :mul-lat-ps 2524
     :udiv-lat-ps 8442 :sdiv-lat-ps 8442 :branch-mispredict-ps 6695
     :neon-add-lat-ps 1490 :neon-fmla-lat-ps 1490 :neon-fmla-tput-ps 591
     :neon-tbl-lat-ps 2979 :neon-l1-bw-mbps 20893 :cas-lat-ps 9945
     :l1-hit-ps 1491 :l2-256k-ps 11920 :l2-512k-ps 13125 :llc-2m-ns 103 :ram-miss-ns 176
     :ram-read-mbps 8652 :ram-write-mbps 11600 :ram-copy-mbps 10521
     :intra-cluster-bounce-ns 270 :cross-cluster-bounce-ns 380
     :cntvct-read-ps 209175 :clock-gettime-ns 465
     :storage-seq-write-mbps 141 :storage-rand-read-4k-ns 2347
     :ipc-futex-ns 16342 :ipc-pipe-ns 18445 :ipc-epoll-ns 20245 :mmap-fault-4k-ns 3304
     :rates (((:cpu :read :lpddr) 115586) ((:cpu :write :lpddr) 86206) ((:cpu :copy :lpddr) 95045)
             ((:storage :seq-write) 7082621) ((:storage :seq-read) 389517)))
   '((:alu        (:x 1.0  0.56 1 "ALU"  :amberlith))
     (:shift      (:x 1.5  0.56 1 "ALU"  :amberlith))
     (:bitmanip   (:x 1.5  0.56 1 "ALU"  :amberlith))
     (:bitcnt     (:x 1.5  0.56 1 "ALU"  :scaled))
     (:select     (:x 1.0  0.56 1 "ALU"  :scaled))
     (:setcc      (:x 1.0  0.56 1 "ALU"  :scaled))
     (:carry      (:x 1.0  0.56 1 "ALU"  :scaled))
     (:mul        (:x 5.1  1.0  1 "MAC"  :amberlith))
     (:mulh       (:x 5.1  1.0  1 "MAC"  :scaled))
     (:div32      (:x 17.0 17.0 1 "DIV"  :amberlith))
     (:div64      (:x 17.0 17.0 1 "DIV"  :amberlith))
     (:branch     (:x 1.0  1.0  1 "BR"   :amberlith))
     (:load       (:x 3.0  1.0  1 "LDST" :amberlith))
     (:store      (:x 1.0  1.0  1 "LDST" :amberlith))
     (:atomic     (:x 20.0 20.0 2 "LDST" :amberlith))
     (:fence      (:x 8.0  8.0  1 "SYS"  :scaled))
     (:timestamp  (:x 422  422  1 "SYS"  :amberlith))
     (:fadd       (:x 3.0  0.60 1 "FP"   :scaled))
     (:fmul       (:x 3.0  0.60 1 "FP"   :scaled))
     (:fma        (:x 3.0  1.19 1 "FP"   :amberlith))
     (:fdiv32     (:x 11.0 11.0 1 "FPDIV" :scaled))
     (:fdiv64     (:x 18.0 18.0 1 "FPDIV" :scaled))
     (:fsqrt32    (:x 11.0 11.0 1 "FPDIV" :scaled))
     (:fsqrt64    (:x 18.0 18.0 1 "FPDIV" :scaled))
     (:fcmp       (:x 3.0  0.60 1 "FP"   :scaled))
     (:fcvt       (:x 3.0  0.60 1 "FP"   :scaled))
     (:fround     (:x 3.0  0.60 1 "FP"   :scaled))
     (:fminmax    (:x 3.0  0.60 1 "FP"   :scaled))
     (:frcp       (:x 3.0  0.60 1 "FP"   :scaled))
     (:cvt-i2f    (:x 4.0  1.0  1 "FP"   :scaled))
     (:cvt-f2i    (:x 4.0  1.0  1 "FP"   :scaled))
     (:mov-f2i    (:x 4.0  1.0  1 "FP"   :scaled))
     (:mov-i2f    (:x 4.0  1.0  1 "FP"   :scaled))
     (:valu       (:x 3.0  1.0  1 "NEON" :amberlith))
     (:vcmp       (:x 3.0  1.0  1 "NEON" :scaled))
     (:vshift     (:x 3.0  1.0  1 "NEON" :scaled))
     (:vmul       (:x 3.0  1.19 1 "NEON" :scaled))
     (:vmul32     (:x 3.0  1.19 1 "NEON" :scaled))
     (:vmul64     (:x 4.0  1.5  1 "NEON" :scaled))
     (:vshuf      (:x 6.0  2.0  1 "NEON" :amberlith))
     (:vperm      (:x 6.0  2.0  1 "NEON" :amberlith))
     (:vblend     (:x 3.0  1.0  1 "NEON" :scaled))
     (:vselect    (:x 3.0  1.0  1 "NEON" :scaled))
     (:vextract   (:x 3.0  1.0  1 "NEON" :scaled))
     (:vinsert    (:x 3.0  1.0  1 "NEON" :scaled))
     (:vwiden     (:x 3.0  1.0  1 "NEON" :scaled))
     (:vhadd      (:x 3.0  1.0  1 "NEON" :scaled))
     (:vcvt       (:x 3.0  1.0  1 "NEON" :scaled))
     (:vbitcnt    (:x 3.0  1.0  1 "NEON" :scaled))
     (:vload      (:x 3.0  1.0  1 "LDST" :amberlith))
     (:vstore     (:x 1.0  1.0  1 "LDST" :amberlith))
     (:crc        (:x 2.0  1.0  1 "CRC"  :scaled))
     (:clmul      (:x 3.0  1.0  1 "NEON" :scaled))))

  (register-a64-cost
   'a64-oryon-perf :cycle
   "Qualcomm Oryon Performance (SM8750 perf cluster, 6x @ 3.533 GHz, wide OoO, Amberlith real-silicon calibrated)"
   '(:soc "SM8750" :platform "sun" :cluster :perf
     :cores 6 :clock-mhz 3533 :in-order nil :cntfrq-hz 19200000
     :features ("a64" "neon" "fp" "lse" "crc" "dotprod" "rdm")
     :alu-lat-ps 366 :alu-tput-ps 103 :bitfield-lat-ps 365 :mul-lat-ps 1156
     :udiv-lat-ps 3737 :sdiv-lat-ps 3717 :branch-mispredict-ps 4880
     :neon-add-lat-ps 743 :neon-fmla-lat-ps 1480 :neon-fmla-tput-ps 373
     :neon-tbl-lat-ps 755 :neon-l1-bw-mbps 57327 :cas-lat-ps 12031
     :l1-hit-ps 1119 :l2-256k-ps 7048 :l2-512k-ps 7797 :llc-2m-ns 8 :ram-miss-ns 109
     :ram-read-mbps 38861 :ram-write-mbps 28373 :ram-copy-mbps 43122
     :intra-cluster-bounce-ns 48 :cross-cluster-bounce-ns 128
     :cntvct-read-ps 1446 :clock-gettime-ns 24
     :rates (((:cpu :read :lpddr) 25733) ((:cpu :write :lpddr) 35245) ((:cpu :copy :lpddr) 23190)))
   '((:alu        (:x 1.3  0.36 1 "ALU"  :amberlith))
     (:shift      (:x 1.3  0.36 1 "ALU"  :amberlith))
     (:bitmanip   (:x 1.3  0.36 1 "ALU"  :amberlith))
     (:bitcnt     (:x 1.3  0.36 1 "ALU"  :scaled))
     (:select     (:x 1.3  0.36 1 "ALU"  :scaled))
     (:setcc      (:x 1.3  0.36 1 "ALU"  :scaled))
     (:carry      (:x 1.3  0.36 1 "ALU"  :scaled))
     (:mul        (:x 4.1  0.50 1 "MAC"  :amberlith))
     (:mulh       (:x 4.1  0.50 1 "MAC"  :scaled))
     (:div32      (:x 13.1 13.1 1 "DIV"  :amberlith))
     (:div64      (:x 13.2 13.2 1 "DIV"  :amberlith))
     (:branch     (:x 1.0  0.50 1 "BR"   :amberlith))
     (:load       (:x 4.0  0.50 1 "LDST" :amberlith))
     (:store      (:x 1.0  0.50 1 "LDST" :amberlith))
     (:atomic     (:x 42.5 21.0 1 "LDST" :amberlith))
     (:fence      (:x 6.0  6.0  1 "SYS"  :scaled))
     (:timestamp  (:x 5.1  5.1  1 "SYS"  :amberlith))
     (:fadd       (:x 2.6  0.50 1 "FP"   :scaled))
     (:fmul       (:x 3.5  0.50 1 "FP"   :scaled))
     (:fma        (:x 5.2  1.32 1 "FP"   :amberlith))
     (:fdiv32     (:x 9.0  5.0  1 "FPDIV" :scaled))
     (:fdiv64     (:x 14.0 8.0  1 "FPDIV" :scaled))
     (:fsqrt32    (:x 9.0  5.0  1 "FPDIV" :scaled))
     (:fsqrt64    (:x 14.0 8.0  1 "FPDIV" :scaled))
     (:fcmp       (:x 2.6  0.50 1 "FP"   :scaled))
     (:fcvt       (:x 2.6  0.50 1 "FP"   :scaled))
     (:fround     (:x 2.6  0.50 1 "FP"   :scaled))
     (:fminmax    (:x 2.6  0.50 1 "FP"   :scaled))
     (:frcp       (:x 2.6  0.50 1 "FP"   :scaled))
     (:cvt-i2f    (:x 3.0  0.50 1 "FP"   :scaled))
     (:cvt-f2i    (:x 3.0  0.50 1 "FP"   :scaled))
     (:mov-f2i    (:x 2.0  0.50 1 "FP"   :scaled))
     (:mov-i2f    (:x 2.0  0.50 1 "FP"   :scaled))
     (:valu       (:x 2.6  0.33 1 "NEON" :amberlith))
     (:vcmp       (:x 2.6  0.33 1 "NEON" :scaled))
     (:vshift     (:x 2.6  0.33 1 "NEON" :scaled))
     (:vmul       (:x 4.0  0.50 1 "NEON" :scaled))
     (:vmul32     (:x 4.0  0.50 1 "NEON" :scaled))
     (:vmul64     (:x 4.0  0.50 1 "NEON" :scaled))
     (:vshuf      (:x 2.7  0.50 1 "NEON" :amberlith))
     (:vperm      (:x 2.7  0.50 1 "NEON" :amberlith))
     (:vblend     (:x 2.6  0.33 1 "NEON" :scaled))
     (:vselect    (:x 2.6  0.33 1 "NEON" :scaled))
     (:vextract   (:x 2.7  0.50 1 "NEON" :scaled))
     (:vinsert    (:x 2.7  0.50 1 "NEON" :scaled))
     (:vwiden     (:x 2.6  0.50 1 "NEON" :scaled))
     (:vhadd      (:x 2.6  0.50 1 "NEON" :scaled))
     (:vcvt       (:x 3.0  0.50 1 "NEON" :scaled))
     (:vbitcnt    (:x 2.6  0.50 1 "NEON" :scaled))
     (:vload      (:x 4.0  0.50 1 "LDST" :amberlith))
     (:vstore     (:x 1.0  0.50 1 "LDST" :amberlith))
     (:crc        (:x 2.0  0.50 1 "CRC"  :scaled))
     (:clmul      (:x 3.0  0.50 1 "NEON" :scaled))))

  (register-a64-cost
   'a64-oryon-prime :cycle
   "Qualcomm Oryon Prime (SM8750 prime cluster, 2x @ 4.320 GHz, wide OoO, 12 MiB L2, Amberlith real-silicon calibrated)"
   '(:soc "SM8750" :platform "sun" :cluster :prime
     :cores 2 :clock-mhz 4320 :in-order nil :cntfrq-hz 19200000
     :features ("a64" "neon" "fp" "lse" "crc" "dotprod" "rdm")
     :alu-lat-ps 245 :alu-tput-ps 48 :bitfield-lat-ps 245 :mul-lat-ps 733
     :udiv-lat-ps 2446 :sdiv-lat-ps 2445 :branch-mispredict-ps 3487
     :neon-add-lat-ps 489 :neon-fmla-lat-ps 978 :neon-fmla-tput-ps 244
     :neon-tbl-lat-ps 489 :neon-l1-bw-mbps 253241 :cas-lat-ps 7828
     :l1-hit-ps 734 :l2-256k-ps 785 :l2-512k-ps 786 :llc-2m-ns 5 :ram-miss-ns 85
     :ram-read-mbps 56453 :ram-write-mbps 46083 :ram-copy-mbps 68918
     :intra-cluster-bounce-ns 30 :cross-cluster-bounce-ns 128
     :cntvct-read-ps 1446 :clock-gettime-ns 24
     :storage-seq-write-mbps 1401 :storage-rand-read-4k-ns 432
     :ipc-futex-ns 12463 :ipc-pipe-ns 12923 :ipc-epoll-ns 14183 :mmap-fault-4k-ns 1617
     :rates (((:cpu :read :lpddr) 17714) ((:cpu :write :lpddr) 21700) ((:cpu :copy :lpddr) 14510)
             ((:storage :seq-write) 713917)))
   '((:alu        (:x 1.06 0.21 1 "ALU"  :amberlith))
     (:shift      (:x 1.06 0.21 1 "ALU"  :amberlith))
     (:bitmanip   (:x 1.06 0.21 1 "ALU"  :amberlith))
     (:bitcnt     (:x 1.06 0.21 1 "ALU"  :scaled))
     (:select     (:x 1.06 0.21 1 "ALU"  :scaled))
     (:setcc      (:x 1.06 0.21 1 "ALU"  :scaled))
     (:carry      (:x 1.06 0.21 1 "ALU"  :scaled))
     (:mul        (:x 3.17 0.33 1 "MAC"  :amberlith))
     (:mulh       (:x 3.17 0.33 1 "MAC"  :scaled))
     (:div32      (:x 10.6 10.6 1 "DIV"  :amberlith))
     (:div64      (:x 10.6 10.6 1 "DIV"  :amberlith))
     (:branch     (:x 1.0  0.33 1 "BR"   :amberlith))
     (:load       (:x 3.17 0.33 1 "LDST" :amberlith))
     (:store      (:x 1.0  0.33 1 "LDST" :amberlith))
     (:atomic     (:x 33.8 16.0 1 "LDST" :amberlith))
     (:fence      (:x 5.0  5.0  1 "SYS"  :scaled))
     (:timestamp  (:x 6.2  6.2  1 "SYS"  :amberlith))
     (:fadd       (:x 2.11 0.33 1 "FP"   :scaled))
     (:fmul       (:x 3.0  0.33 1 "FP"   :scaled))
     (:fma        (:x 4.22 1.05 1 "FP"   :amberlith))
     (:fdiv32     (:x 8.0  4.0  1 "FPDIV" :scaled))
     (:fdiv64     (:x 12.0 6.0  1 "FPDIV" :scaled))
     (:fsqrt32    (:x 8.0  4.0  1 "FPDIV" :scaled))
     (:fsqrt64    (:x 12.0 6.0  1 "FPDIV" :scaled))
     (:fcmp       (:x 2.11 0.33 1 "FP"   :scaled))
     (:fcvt       (:x 2.11 0.33 1 "FP"   :scaled))
     (:fround     (:x 2.11 0.33 1 "FP"   :scaled))
     (:fminmax    (:x 2.11 0.33 1 "FP"   :scaled))
     (:frcp       (:x 2.11 0.33 1 "FP"   :scaled))
     (:cvt-i2f    (:x 2.5  0.33 1 "FP"   :scaled))
     (:cvt-f2i    (:x 2.5  0.33 1 "FP"   :scaled))
     (:mov-f2i    (:x 2.0  0.33 1 "FP"   :scaled))
     (:mov-i2f    (:x 2.0  0.33 1 "FP"   :scaled))
     (:valu       (:x 2.11 0.25 1 "NEON" :amberlith))
     (:vcmp       (:x 2.11 0.25 1 "NEON" :scaled))
     (:vshift     (:x 2.11 0.25 1 "NEON" :scaled))
     (:vmul       (:x 3.5  0.33 1 "NEON" :scaled))
     (:vmul32     (:x 3.5  0.33 1 "NEON" :scaled))
     (:vmul64     (:x 3.5  0.33 1 "NEON" :scaled))
     (:vshuf      (:x 2.11 0.25 1 "NEON" :amberlith))
     (:vperm      (:x 2.11 0.25 1 "NEON" :amberlith))
     (:vblend     (:x 2.11 0.25 1 "NEON" :scaled))
     (:vselect    (:x 2.11 0.25 1 "NEON" :scaled))
     (:vextract   (:x 2.11 0.25 1 "NEON" :scaled))
     (:vinsert    (:x 2.11 0.25 1 "NEON" :scaled))
     (:vwiden     (:x 2.11 0.25 1 "NEON" :scaled))
     (:vhadd      (:x 2.11 0.25 1 "NEON" :scaled))
     (:vcvt       (:x 2.5  0.33 1 "NEON" :scaled))
     (:vbitcnt    (:x 2.11 0.25 1 "NEON" :scaled))
     (:vload      (:x 3.17 0.33 1 "LDST" :amberlith))
     (:vstore     (:x 1.0  0.33 1 "LDST" :amberlith))
     (:crc        (:x 2.0  0.33 1 "CRC"  :scaled))
     (:clmul      (:x 2.5  0.33 1 "NEON" :scaled)))))

;; core's kinds as A64's classes. An instruction that writes a SIMD and FP register (VREG, as the bodies' SET-V
;; writes it, src/isa/a64/state.lisp) runs on the NEON unit: its integer kinds are the vector classes (lanes of 8
;; bits at the least, 128 bits a register, [ARMARM] C7); its float kinds stay the scalar classes, which the
;; models price for the FP and NEON units alike (no A64 model has a vector float class)
(defcostkinds :a64
  :widths ((:x 128 "neon"))
  :vector-files (vreg)
  :rows ((:alu :valu 8) (:setcc :vcmp 8) (:shift :vshift 8) (:mul :vmul 8) (:mulh :vmul 8)
         (:bitcnt :vbitcnt 8) (:load :vload 8) (:store :vstore 8)
         (:cvt-f2i :vcvt 32) (:cvt-i2f :vcvt 32) (:fcvt :vcvt 32)))

(defun a64-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of A64 instruction INSN (an insn-info or its name) under
   MODEL, a model of kinds (GENERIC-CPU or a calibrated A64 model such as
   A64-A53, A64-A73, A64-ORYON-PERF, or A64-ORYON-PRIME), and the kind it is
   priced as; nil when INSN has no semantics"
  (let ((i (if (symbolp insn) (find-insn 'a64 insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model 'a64 i))))

(defun a64-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (a64-insn-cost insn model)))
