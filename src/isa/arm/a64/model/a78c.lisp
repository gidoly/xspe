;;;; a78c.lisp - the A64 model of a program at EL0 on the Switch 2's Cortex-A78C under an HLE system (Horizon's).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As el0 (model/el0.lisp): A64 at EL0 as ScarletNX's nx.sail fixes it,
;;;; with no state of EL1 to EL3; an exception the program raises is left
;;;; for the machine in A64-EXC. Its features are the EL0 features of the
;;;; Cortex-A78C, which ScarletNX's a64.profile (target ounce, [SCARLETNX])
;;;; reads from the ID registers in the core's TRM (Arm 102226_0002_03):
;;;; ISAR0 #x0010100010211120, ISAR1 #x01200031, PFR0, MMFR1 and MMFR2.
;;;; The src/sys/ounce machine loads it (machine.cmake); a Switch program
;;;; gets el0, so that each build gives UNDEF where its console does
;;;; (Maty's answer (a) to Q3 of the Switch 2's plan).
;;;;
;;;;   :lor        LDLAR, STLLR (FEAT_LOR, ARMv8.1; ldst.lisp)
;;;;   :rcpc       LDAPR (FEAT_LRCPC, ARMv8.3; ldst.lisp)
;;;;   :rcpc2      LDAPUR, STLUR, LDAPURS* (FEAT_LRCPC2, ARMv8.4; ldst.lisp)
;;;;   :lse        CAS, CASP, LDADD .. LDUMIN, SWP (FEAT_LSE, ARMv8.1; lse.lisp)
;;;;   :rdm        SQRDMLAH, SQRDMLSH (FEAT_RDM, ARMv8.1; vint.lisp, vlong.lisp)
;;;;   :dotprod    SDOT, UDOT (FEAT_DotProd, ARMv8.2; vint.lisp, vlong.lisp)
;;;;   :flagm      CFINV, RMIF, SETF8, SETF16 (FEAT_FlagM, ARMv8.4; cond.lisp)
;;;;   :ras        ESB (FEAT_RAS, ARMv8.2; sys.lisp): at EL0 under an HLE
;;;;               system no SError is pending, so it does nothing
;;;;   :pauth      PACIA .. AUTDB, XPAC, PACGA, BRAA .. RETAB, LDRAA, LDRAB
;;;;               (FEAT_PAuth, ARMv8.3; pauth.lisp), with the keys disabled
;;;;               as ScarletNX runs them (Maty's answer (a) to Q4), unless
;;;;               the HLE system gives keys (XSPE_A64_PAC_KEYS)
;;;;   :pauth2     FEAT_PAuth2 (ARMv8.6, optional from ARMv8.3): the code
;;;;               XORed into the pointer, a failed Auth with no error code
;;;;               (ISAR1's APA 3; no FEAT_FPAC, so no fault)
;;;;   :qarma5     ComputePAC is QARMA5 for the four keys (APA) and for
;;;;               PACGA (GPA 1): ISAR1 #x01200031
;;;;
;;;; :va-bits is the size of the program's virtual addresses that XPAC
;;;; strips to: 39, Horizon's address space of a 64-bit process, with no
;;;; top-byte ignore ([SCARLETNX] nx.sail, Strip).
;;;;
;;;; What is here: ARMv8.0-A + LSE, RDM, DotProd, FP16, FlagM, RAS, PAuth2
;;;; with QARMA5, RCpc/RCpc2, LOR. The A78C also has FEAT_PAN and FEAT_UAO,
;;;; which add nothing at EL0. It has no FEAT_JSCVT (FJCVTZS), FEAT_FCMA,
;;;; FEAT_DIT or MSR SSBS (PFR1's SSBS is 1: PSTATE.SSBS without the MSR
;;;; and MRS forms), so they stay undefined (tests/isa/a64/undef.lisp).

(in-package :isa.a64)

(defmodel a78c :family a64 :isa a64
  :doc "A64 at EL0 on the Cortex-A78C under an HLE system: LSE, RDM, DotProd, FP16, FlagM, RAS, PAuth2 with QARMA5 (keys from the system), RCpc, LOR"
  ;; TRM 102226, 64 KiB configuration of both caches. A78 scheduling
  ;; estimates for latency and recovery, one cycle for a predicted redirect.
  ;; Estimate from the Cortex-A78AE Software Optimization Guide, section 4.
  ;; Latency, reciprocal throughput and operations per instruction. Reserve
  ;; twelve vector registers for keys and scratch. Two extra XORs per lane.
  :aes-costs ((:key-first 2 0.5 1) (:mix 2 0.5 1))
  :sha-costs ((:sha256-h1 6 2 1) (:sha256-h2 6 2 1) (:sha256-msg0 2 0.5 1) (:sha256-su1 4 1 1)
              (:sha1-c 4 1 1) (:sha1-p 4 1 1) (:sha1-m 4 1 1) (:sha1-h 2 0.5 1) (:sha1-su0 2 0.5 1) (:sha1-su1 2 0.5 1))
  :crc-costs ((:clmul 2 0.5 1) (:crc32 2 0.5 1))
  :ctr-layout (:vector-budget 20 :gpr-budget 8 :branch-bytes 4 :pad-step 4 :lane-overhead 8)
  :cache-line 64 :l1i-size 65536 :l1i-ways 4 :l1d-size 65536 :l1d-ways 4
  :uop-cache-size 1536 :load-use-latency 4 :mispredict 10 :taken-branch-penalty 1
  :rob-entries 160 :int-prf 160 :vec-prf 160 :load-queue 48 :store-queue 40
  :bypass-domain-penalty 2 :store-forward-ok-lat 4 :store-forward-fail-lat 14
  :wide-pipe-mode :none :wide-freq-penalty 0.0
  :prefetch-streams 16 :prefetch-peak-lines 16 :prefetch-max-stride 2048
  :prefetch-patterns (:unit-stream :const-stride :spatial-region) :prefetch-page-stop-p t
  :dram-channels 4 :dram-subchannels 1 :dram-bank-groups 4 :dram-channel-stride 256 :dram-row-bytes 4096
  :dram-trefi-ns 3900 :dram-trfc-ns 280 :dram-trcd-rp-ns 32 :dram-tccd-s-cyc 4 :dram-tccd-l-cyc 8
  :dram-base-lat-cyc 240 :cpu-ghz-tenths 30 :tlb-l1-entries 48 :tlb-l2-entries 1536 :tlb-miss-walk-cyc 30
  ;; Cortex-A78 SOG Section 4: 6-wide MOP-cache dispatch, dual load/store/branch/ASIMD+crypto pipes.
  :ports ("B0" "B1" "I0" "I1" "I2" "M" "L0" "L1" "S0" "S1" "V0" "V1")
  :pipe-width 6 :pipe-queue 24 :macro-fusion t :vector-regs 32 :gpr-regs 31
  :port-classes ((:alu 1 0.25 1 ("I0" "I1" "I2" "M"))
                 (:cmp 1 0.25 1 ("I0" "I1" "I2" "M") :fusible :branch)
                 (:load 4 0.5 1 ("L0" "L1"))
                 (:store 1 0.5 1 ("S0" "S1"))
                 (:vec-alu 2 0.5 1 ("V0" "V1"))
                 (:vec-shuffle 2 0.5 1 ("V0" "V1"))
                 (:crypto-round 2 0.5 1 ("V0" "V1"))
                 (:branch 1 0.5 1 ("B0" "B1"))
                 (:serialize 20 20 8 ("I0" "I1" "I2" "M") :serializing t))
  :features (:lor :rcpc :rcpc2 :lse :rdm :dotprod :fp16 :flagm :ras :pauth :pauth2 :qarma5)
  :va-bits 39)
