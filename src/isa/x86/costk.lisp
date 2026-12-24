;;;; costk.lisp - the x86 cost classes of core's kinds: one lane of work on the vector units.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An item of work in core's kinds (*COST-SEM-KINDS*), as a GPU slot's item, runs on the CPU as one lane of a vector
;;;; instruction: its price is the class's reciprocal throughput over its lanes, at the cheapest width the model's
;;;; :features allow (:x 128 bits, :y 256 with AVX, :z 512 with AVX-512F). The divisions, branches and libm calls have
;;;; no vector form in the classes (xclass.lisp): one item each. docs/multigpu.md, "Prices".

(in-package :isa.x86)

(defcostkinds :x86
  ;; Intel Optimization Reference Manual (Core, Skylake), Intel Technology
  ;; Journal 14(3) (18 instructions in Core's loop detector), AMD Zen 4
  ;; Software Optimization Guide 57647 and Zen 5 architecture overview.
  ;; One cycle budgets a predicted taken redirect. Intel's JCC mitigation
  ;; excludes affected blocks from the decoded cache. Model one 2-cycle
  ;; decoder switch as an estimate, with the loop detector disabled.
  ;; Counter-loop estimates reserve four vector registers and eight general
  ;; registers. Budget six bytes per lane for key and stream XORs, a six-byte
  ;; backedge and thirty shared bytes for counter updates and loop control.
  :profiles
  ((skl :ctr-layout (:gpr-budget 8 :branch-bytes 6 :vector-budget 12 :fixed-bytes 30 :lane-overhead 6)
        :requires-key :cpuid :aes-costs ((:round :aes) (:last :aes))
        :crc-costs ((:clmul :pclmul) (:crc32 :crc32))
        :feature-aliases ((:pclmulqdq . "pclmul") (:sse4-2 . "sse4.2") (:sse4-1 . "sse4.1"))
        :cache-line 64 :l1i-size 32768 :l1i-ways 8 :l1d-size 32768 :l1d-ways 8
        :load-use-latency 4 :uop-cache-size 1536 :taken-branch-penalty 1
        :branch-align-window 32 :branch-align-penalty 2
        :rob-entries 224 :int-prf 180 :vec-prf 168 :load-queue 72 :store-queue 56
        :bypass-domain-penalty 1 :store-forward-ok-lat 5 :store-forward-fail-lat 15
        :wide-pipe-mode :native :wide-freq-penalty 0.15
        :prefetch-streams 16 :prefetch-peak-lines 12 :prefetch-max-stride 2048
        :prefetch-patterns (:unit-stream :const-stride :spatial-region) :prefetch-page-stop-p t
        :dram-channels 2 :dram-subchannels 1 :dram-bank-groups 4 :dram-channel-stride 256 :dram-row-bytes 8192
        :dram-trefi-ns 7800 :dram-trfc-ns 350 :dram-trcd-rp-ns 28 :dram-tccd-s-cyc 4 :dram-tccd-l-cyc 8
        :dram-base-lat-cyc 240 :cpu-ghz-tenths 40 :tlb-l1-entries 64 :tlb-l2-entries 1536 :tlb-miss-walk-cyc 28
        :pipe-width 4 :pipe-queue 24 :macro-fusion t :vector-regs 16 :gpr-regs 16
        :port-classes ((:alu 1 0.25 1 ("p0" "p1" "p5" "p6"))
                       (:cmp 1 0.25 1 ("p0" "p1" "p5" "p6") :fusible :branch)
                       (:load 5 0.5 1 ("p2" "p3"))
                       (:store 1 1 1 ("p4"))
                       (:vec-alu 1 0.33 1 ("p0" "p1" "p5"))
                       (:vec-shuffle 1 1 1 ("p5"))
                       (:crypto-round 4 1 1 ("p0"))
                       (:branch 1 0.5 1 ("p0" "p6"))
                       (:serialize 25 25 18 ("p0" "p1" "p5" "p6") :serializing t)))
   (core2 :ctr-layout (:gpr-budget 8 :branch-bytes 6)
          :requires-key :cpuid
          :feature-aliases ((:pclmulqdq . "pclmul") (:sse4-2 . "sse4.2") (:sse4-1 . "sse4.1"))
          :cache-line 64 :l1i-size 32768 :l1i-ways 8 :l1d-size 32768 :l1d-ways 8
          :load-use-latency 3 :loop-buffer-size 18 :mispredict 15 :taken-branch-penalty 1
          :rob-entries 96 :int-prf 96 :vec-prf 96 :load-queue 32 :store-queue 20
          :bypass-domain-penalty 2 :store-forward-ok-lat 5 :store-forward-fail-lat 18
          :wide-pipe-mode :split :wide-freq-penalty 0.0
          :prefetch-streams 8 :prefetch-peak-lines 8 :prefetch-max-stride 512
          :prefetch-patterns (:unit-stream :const-stride) :prefetch-page-stop-p t
          :dram-channels 2 :dram-subchannels 1 :dram-bank-groups 1 :dram-channel-stride 64 :dram-row-bytes 8192
          :dram-trefi-ns 7800 :dram-trfc-ns 160 :dram-trcd-rp-ns 30 :dram-tccd-s-cyc 4 :dram-tccd-l-cyc 8
          :dram-base-lat-cyc 180 :cpu-ghz-tenths 26 :tlb-l1-entries 32 :tlb-l2-entries 256 :tlb-miss-walk-cyc 35
          :pipe-width 4 :pipe-queue 16 :macro-fusion t :vector-regs 16 :gpr-regs 16
          :port-classes ((:alu 1 0.33 1 ("p0" "p1" "p5"))
                         (:cmp 1 0.33 1 ("p0" "p1" "p5") :fusible :branch)
                         (:load 2 1 1 ("p2"))
                         (:store 3 1 1 ("p3" "p4"))
                         (:vec-alu 1 0.5 1 ("p0" "p5"))
                         (:vec-shuffle 3 2 3 ("p0" "p1" "p5"))
                         (:branch 1 1 1 ("p5"))
                         (:serialize 40 40 20 ("p0" "p1" "p5") :serializing t)))
   (znver4 :ctr-layout (:gpr-budget 8 :branch-bytes 6 :vector-budget 12 :fixed-bytes 30 :lane-overhead 6)
           :requires-key :cpuid :aes-costs ((:round :aes) (:last :aes))
           :crc-costs ((:clmul :pclmul) (:crc32 :crc32))
           :feature-aliases ((:pclmulqdq . "pclmul") (:sse4-2 . "sse4.2") (:sse4-1 . "sse4.1"))
           :cache-line 64 :l1i-size 32768 :l1i-ways 8 :l1d-size 32768 :l1d-ways 8
           :load-use-latency 4 :uop-cache-size 6912 :taken-branch-penalty 1
           :rob-entries 320 :int-prf 224 :vec-prf 192 :load-queue 88 :store-queue 64
           :bypass-domain-penalty 2 :store-forward-ok-lat 5 :store-forward-fail-lat 14
           :wide-pipe-mode :double-pumped :wide-freq-penalty 0.0
           :prefetch-streams 24 :prefetch-peak-lines 24 :prefetch-max-stride 4096
           :prefetch-patterns (:unit-stream :const-stride :spatial-region) :prefetch-page-stop-p t
           :dram-channels 2 :dram-subchannels 2 :dram-bank-groups 8 :dram-channel-stride 256 :dram-row-bytes 8192
           :dram-trefi-ns 3900 :dram-trfc-ns 350 :dram-trcd-rp-ns 28 :dram-tccd-s-cyc 4 :dram-tccd-l-cyc 8
           :dram-base-lat-cyc 420 :cpu-ghz-tenths 52 :tlb-l1-entries 72 :tlb-l2-entries 3072 :tlb-miss-walk-cyc 26
           :pipe-width 6 :pipe-queue 32 :macro-fusion t :vector-regs 32 :gpr-regs 16
           :port-classes ((:alu 1 0.25 1 ("ALU0" "ALU1" "ALU2" "ALU3"))
                          (:cmp 1 0.25 1 ("ALU0" "ALU1" "ALU2" "ALU3") :fusible :branch)
                          (:load 4 0.33 1 ("AGU0" "AGU1" "AGU2"))
                          (:store 1 0.5 1 ("AGU1" "AGU2"))
                          (:vec-alu 1 0.25 1 ("FP0" "FP1" "FP2" "FP3"))
                          (:vec-shuffle 1 0.5 1 ("FP1" "FP2"))
                          (:crypto-round 4 0.5 1 ("FP0" "FP1"))
                          (:branch 1 0.5 1 ("ALU0" "ALU3"))
                          (:serialize 35 35 46 ("ALU0" "ALU1" "ALU2" "ALU3") :serializing t)))
   (znver5 :ctr-layout (:gpr-budget 8 :branch-bytes 6 :vector-budget 12 :fixed-bytes 30 :lane-overhead 6)
           :requires-key :cpuid :aes-costs ((:round :aes) (:last :aes))
           :crc-costs ((:clmul :pclmul) (:crc32 :crc32))
           :feature-aliases ((:pclmulqdq . "pclmul") (:sse4-2 . "sse4.2") (:sse4-1 . "sse4.1"))
           :cache-line 64 :l1i-size 32768 :l1i-ways 8 :l1d-size 49152 :l1d-ways 12
           :load-use-latency 4 :uop-cache-size 6144 :taken-branch-penalty 1
           :rob-entries 448 :int-prf 240 :vec-prf 384 :load-queue 120 :store-queue 72
           :bypass-domain-penalty 2 :store-forward-ok-lat 5 :store-forward-fail-lat 12
           :wide-pipe-mode :native :wide-freq-penalty 0.0
           :prefetch-streams 32 :prefetch-peak-lines 28 :prefetch-max-stride 4096
           :prefetch-patterns (:unit-stream :const-stride :spatial-region) :prefetch-page-stop-p t
           :dram-channels 2 :dram-subchannels 2 :dram-bank-groups 8 :dram-channel-stride 256 :dram-row-bytes 8192
           :dram-trefi-ns 3900 :dram-trfc-ns 295 :dram-trcd-rp-ns 26 :dram-tccd-s-cyc 4 :dram-tccd-l-cyc 8
           :dram-base-lat-cyc 390 :cpu-ghz-tenths 54 :tlb-l1-entries 96 :tlb-l2-entries 4096 :tlb-miss-walk-cyc 24
           :pipe-width 8 :pipe-queue 40 :macro-fusion t :vector-regs 32 :gpr-regs 16
           :port-caps (("ALU0" . 2) ("ALU1" . 2) ("ALU2" . 1) ("ALU3" . 1))
           :port-classes ((:alu 1 0.19 1 ("ALU0" "ALU1" "ALU2" "ALU3"))
                          (:cmp 1 0.19 1 ("ALU0" "ALU1" "ALU2" "ALU3") :fusible :branch)
                          (:load 4 0.33 1 ("AGU0" "AGU1" "AGU2"))
                          (:store 1 0.5 1 ("AGU1" "AGU2"))
                          (:vec-alu 2 0.25 1 ("FP0" "FP1" "FP2" "FP3"))
                          (:vec-shuffle 2 0.25 1 ("FP0" "FP1" "FP2" "FP3"))
                          (:crypto-round 4 0.5 1 ("FP0" "FP1"))
                          (:branch 1 0.5 1 ("ALU0" "ALU3"))
                          (:serialize 35 35 46 ("ALU0" "ALU1" "ALU2" "ALU3") :serializing t))))
  :widths ((:x 128 nil) (:y 256 "avx") (:z 512 "avx512f"))
  :rows ((:alu :valu 32) (:setcc :valu 32) (:shift :vshift 32) (:mul :vmulld 32) (:mulh :vmul 32)
         (:div32 :div32 nil) (:div64 :div64 nil) (:bitcnt :vpopcnt 32)
         (:load :vload 32) (:store :vstore 32) (:branch :br nil)
         (:fadd :vfadd 32) (:fmul :vfmul 32) (:fma :vfma 32)
         (:fdiv32 :vfdivs 32) (:fdiv64 :vfdivd 64) (:fsqrt32 :vfsqrts 32) (:fsqrt64 :vfsqrtd 64)
         (:fminmax :vfminmax 32) (:fcmp :vfcmp 32) (:fcvt :vcvt 32) (:cvt-f2i :vcvt 32) (:cvt-i2f :vcvt 32)
         (:fround :vround 32) (:libm :libm nil)))
