;;;; sm89.lisp - NVIDIA Ada Lovelace (SM89) SASS scheduling cost model (from [DOCUMENTSASS]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Extracted from DocumentSASS (sm_89_latencies.txt) into Lisp form.
;;;; Unit: SM cycles. Each row is (class (:x lat rtp uops ports src)),
;;;; where LAT is the self-chained GPR/UGPR true-dependency latency in cycles,
;;;; RTP is pipeline occupancy cycles (:docsass from OPERATION PIPELINE RESOURCES,
;;;; :est where the architecture table omits explicit occupancy), and PORTS
;;;; names the execution pipe (compatible with src/isel/mca.lisp).
;;;; :props holds the full pairwise scheduling matrices (TRUE/OUTPUT/ANTI for
;;;; GPR, UGPR, PRED, UPRED) and the operation-set mnemonic memberships.

(in-package :isa.nvsass)

(defcostmodel nvsass-sm89 :isa :nvsass :role :gpu :unit :cycle
  :doc "NVIDIA Ada Lovelace (SM89) SASS scheduling model from [DOCUMENTSASS]"
  :props
  (:sm "sm_89"
   :pipeline-occupancy ((:all-ops-without-bar :barwait-occupancy 1) (:bar-op :barwait-occupancy 6) (:dmma-op :fmalite-occupancy 4) (:fmai-ops :fmai-occupancy 2) (:fmalite-ops :fmalite-occupancy 2) (:fxu-ops :fxu-occupancy 2) (:hmma-op :fmalite-occupancy 2) (:imma-op :fxu-occupancy 2))
   :true-gpr
   (
    (:fxu-ops (:fxu-ops 6) (:fmai-without-imad 6) (:imad-op 6) (:fp16-ops 6) (:fp16-alu-ops 6) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 4) (:mio-slow-ops 5) (:bru-ops 4) (:op-r2ur 6) (:hmma-qmma-op 7) (:imma-op 7) (:dmma-op 7) (:hmma-qmma-op-rc 7) (:imma-op-rc 7) (:dmma-op-rc 7))
    (:fmai-without-imad (:fxu-ops 5) (:fmai-without-imad 4) (:imad-op 4) (:fp16-ops 6) (:fp16-alu-ops 6) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 4) (:mio-slow-ops 5) (:bru-ops 4) (:op-r2ur 6) (:hmma-qmma-op 7) (:imma-op 7) (:dmma-op 7) (:hmma-qmma-op-rc 7) (:imma-op-rc 7) (:dmma-op-rc 7))
    (:imad-op (:fxu-ops 5) (:fmai-without-imad 4) (:imad-op 6) (:fp16-ops 5) (:fp16-alu-ops 5) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 4) (:mio-slow-ops 5) (:bru-ops 4) (:op-r2ur 6) (:hmma-qmma-op 7) (:imma-op 7) (:dmma-op 7) (:hmma-qmma-op-rc 7) (:imma-op-rc 7) (:dmma-op-rc 7))
    (:fp16-ops (:fxu-ops 5) (:fmai-without-imad 5) (:imad-op 5) (:fp16-ops 5) (:fp16-alu-ops 5) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 4) (:mio-slow-ops 5) (:bru-ops 4) (:op-r2ur 6) (:hmma-qmma-op 7) (:imma-op 7) (:dmma-op 7) (:hmma-qmma-op-rc 7) (:imma-op-rc 7) (:dmma-op-rc 7))
    (:fp16-alu-ops (:fxu-ops 5) (:fmai-without-imad 5) (:imad-op 5) (:fp16-ops 5) (:fp16-alu-ops 4) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 4) (:mio-slow-ops 5) (:bru-ops 4) (:op-r2ur 6) (:hmma-qmma-op 7) (:imma-op 7) (:dmma-op 7) (:hmma-qmma-op-rc 7) (:imma-op-rc 7) (:dmma-op-rc 7))
    (:fmalite-ops (:fxu-ops 10) (:fmai-without-imad 10) (:imad-op 10) (:fp16-ops 10) (:fp16-alu-ops 10) (:fmalite-ops 6) (:hfma2mma-op 10) (:mio-fast-ops 6) (:mio-slow-ops 7) (:bru-ops 6) (:op-r2ur 10) (:hmma-qmma-op 11) (:imma-op 11) (:dmma-op 11) (:hmma-qmma-op-rc 11) (:imma-op-rc 11) (:dmma-op-rc 11))
    (:hfma2mma-op (:fxu-ops 10) (:fmai-without-imad 10) (:imad-op 10) (:fp16-ops 10) (:fp16-alu-ops 10) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 6) (:mio-slow-ops 7) (:bru-ops 6) (:op-r2ur 10) (:hmma-qmma-op 11) (:imma-op 11) (:dmma-op 11) (:hmma-qmma-op-rc 11) (:imma-op-rc 11) (:dmma-op-rc 11))
    (:hmma-qmma-op (:fxu-ops 27) (:fmai-without-imad 27) (:imad-op 27) (:fp16-ops 27) (:fp16-alu-ops 27) (:fmalite-ops 27) (:hfma2mma-op 27) (:mio-fast-ops 22) (:mio-slow-ops 23) (:bru-ops 22) (:op-r2ur 27) (:hmma-qmma-op 28) (:imma-op 28) (:dmma-op 28) (:hmma-qmma-op-rc 28) (:imma-op-rc 28) (:dmma-op-rc 28))
    (:imma-op (:fxu-ops 27) (:fmai-without-imad 27) (:imad-op 27) (:fp16-ops 27) (:fp16-alu-ops 27) (:fmalite-ops 27) (:hfma2mma-op 27) (:mio-fast-ops 22) (:mio-slow-ops 24) (:bru-ops 22) (:op-r2ur 27) (:hmma-qmma-op 28) (:imma-op 28) (:dmma-op 28) (:hmma-qmma-op-rc 28) (:imma-op-rc 28) (:dmma-op-rc 28))
    (:dmma-op (:fxu-ops 25) (:fmai-without-imad 25) (:imad-op 25) (:fp16-ops 25) (:fp16-alu-ops 25) (:fmalite-ops 25) (:hfma2mma-op 25) (:mio-fast-ops 23) (:mio-slow-ops 24) (:bru-ops 23) (:op-r2ur 25) (:hmma-qmma-op 26) (:imma-op 26) (:dmma-op 26) (:hmma-qmma-op-rc 26) (:imma-op-rc 26) (:dmma-op-rc 18))
    (:mio-cbu-ops (:all-ops 2))
   )
   :output-gpr
   (
    (:fxu-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:fmai-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:fp16-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:fp16-alu-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:fmalite-ops (:fxu-ops 3) (:fmai-ops 3) (:fp16-ops 3) (:fp16-alu-ops 2) (:fmalite-ops 2) (:hfma2mma-op 3) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:hfma2mma-op (:fxu-ops 3) (:fmai-ops 3) (:fp16-ops 3) (:fp16-alu-ops 3) (:fmalite-ops 2) (:hfma2mma-op 2) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:imma-op (:fxu-ops 22) (:fmai-ops 22) (:fp16-ops 22) (:fp16-alu-ops 22) (:fmalite-ops 22) (:hfma2mma-op 22) (:mio-ops 21) (:bru-ops 21) (:imma-op 18) (:hmma-qmma-op 18) (:dmma-op 18))
    (:hmma-qmma-op (:fxu-ops 22) (:fmai-ops 22) (:fp16-ops 22) (:fp16-alu-ops 22) (:fmalite-ops 22) (:hfma2mma-op 22) (:mio-ops 21) (:bru-ops 21) (:imma-op 18) (:hmma-qmma-op 18) (:dmma-op 18))
    (:dmma-op (:fxu-ops 20) (:fmai-ops 20) (:fp16-ops 20) (:fp16-alu-ops 20) (:fmalite-ops 20) (:hfma2mma-op 20) (:mio-ops 19) (:bru-ops 19) (:imma-op 17) (:hmma-qmma-op 17) (:dmma-op 16))
   )
   :anti-gpr
   (
    (:fxu-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:fmai-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:fp16-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 2) (:fp16-alu-ops 2) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:fp16-alu-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 2) (:fp16-alu-ops 2) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:fmalite-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 1) (:hmma-qmma-op 1) (:dmma-op 1))
    (:hfma2mma-op (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
    (:imma-op (:fxu-ops 7) (:fmai-ops 7) (:fp16-ops 7) (:fp16-alu-ops 7) (:fmalite-ops 1) (:hfma2mma-op 7) (:mio-ops 1) (:bru-ops 7) (:imma-op 1) (:hmma-qmma-op 1) (:dmma-op 1))
    (:hmma-qmma-op (:fxu-ops 7) (:fmai-ops 7) (:fp16-ops 7) (:fp16-alu-ops 7) (:fmalite-ops 1) (:hfma2mma-op 7) (:mio-ops 1) (:bru-ops 7) (:imma-op 1) (:hmma-qmma-op 1) (:dmma-op 1))
    (:dmma-op (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 1) (:hmma-qmma-op 1) (:dmma-op 1))
    (:cctl-op (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fp16-alu-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-qmma-op 2) (:dmma-op 2))
   )
   :true-ugpr
   (
    (:udp-subset (:udp-subset 4) (:math-ops-without-rpcmov 12) (:mio-cbu-ops 12) (:uldc-voteu 12) (:op-umov 7) (:rpcmov-op 9) (:hmma-qmma-op 12) (:mov-op 12))
    (:r2ur-s2ur (:udp-subset 2) (:math-ops-without-rpcmov 2) (:mio-cbu-ops 3) (:uldc-voteu 2) (:op-umov 2) (:rpcmov-op 2) (:hmma-qmma-op 2) (:mov-op 2))
    (:uldc-voteu-umov (:udp-subset 2) (:math-ops-without-rpcmov 5) (:mio-cbu-ops 5) (:uldc-voteu 5) (:op-umov 2) (:rpcmov-op 2) (:hmma-qmma-op 5) (:mov-op 5))
   )
   :output-ugpr
   (
    (:udp-subset (:udp-subset 1) (:r2ur-s2ur 4) (:uldc-voteu-umov 7))
    (:r2ur-s2ur (:udp-subset 2) (:r2ur-s2ur 2) (:uldc-voteu-umov 2))
    (:uldc-voteu-umov (:udp-subset 1) (:r2ur-s2ur 4) (:uldc-voteu-umov 1))
   )
   :anti-ugpr
   (
    (:udp-subset (:udp-subset 1) (:r2ur-s2ur 1) (:uldc-voteu-umov 3))
    (:math-ops (:udp-subset 1) (:r2ur-s2ur 1) (:uldc-voteu-umov 1))
    (:mio-cbu-ops (:udp-subset 1) (:r2ur-s2ur 1) (:uldc-voteu-umov 1))
    (:op-umov (:udp-subset 1) (:r2ur-s2ur 1) (:uldc-voteu-umov 1))
    (:op-uldc (:udp-subset 1) (:r2ur-s2ur 1) (:uldc-voteu-umov 1))
   )
   :true-pred
   (
    (:fxu-with-imma (:math-pred-no-fp16-fp64-ops 5) (:fp16-ops-all 13) (:fmalite-ops 13) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
    (:op-r2p (:math-pred-no-fp16-fp64-ops 5) (:fp16-ops-all 13) (:fmalite-ops 13) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
    (:fmai-ops (:math-pred-no-fp16-fp64-ops 5) (:fp16-ops-all 13) (:fmalite-ops 13) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
    (:fp16-ops-all (:math-pred-no-fp16-fp64-ops 5) (:fp16-ops-all 5) (:fmalite-ops 13) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
    (:fmalite-with-hmma (:math-pred-no-fp16-fp64-ops 6) (:fp16-ops-all 14) (:fmalite-ops 6) (:non-math-pred-readers 14) (:coupleddispoverlapwithmathops 14) (:mio-ops 14) (:op-r2ur 14) (:op-voteu 14) (:bru-ops 14) (:math-with-mma 14))
    (:mio-ops (:math-pred-no-fp16-fp64-ops 1) (:fp16-ops-all 1) (:fmalite-ops 1) (:non-math-pred-readers 1) (:coupleddispoverlapwithmathops 1) (:mio-ops 1) (:op-r2ur 1) (:op-voteu 1) (:bru-ops 1) (:math-with-mma 1))
    (:op-r2ur (:math-pred-no-fp16-fp64-ops 1) (:fp16-ops-all 1) (:fmalite-ops 1) (:non-math-pred-readers 1) (:coupleddispoverlapwithmathops 1) (:mio-ops 1) (:op-r2ur 1) (:op-voteu 1) (:bru-ops 1) (:math-with-mma 1))
   )
   :output-pred
   (
    (:fxu-with-imma (:fxu-with-imma 1) (:fmai-ops 1) (:fp16-ops-all 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:fmai-ops (:fxu-with-imma 1) (:fmai-ops 1) (:fp16-ops-all 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:fp16-ops-all (:fxu-with-imma 1) (:fmai-ops 1) (:fp16-ops-all 1) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:fmalite-with-hmma (:fxu-with-imma 2) (:fmai-ops 2) (:fp16-ops-all 2) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:op-r2p (:fxu-with-imma 1) (:fmai-ops 1) (:fp16-ops-all 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:op-r2ur (:fxu-with-imma 2) (:fmai-ops 2) (:fp16-ops-all 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
   )
   :anti-pred
   (
    (:math-pred-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops-all 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:non-math-pred-readers (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops-all 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:mio-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops-all 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:mio-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops-all 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:op-r2ur (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops-all 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:bru-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops-all 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:bru-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops-all 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:math-with-mma (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops-all 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:op-voteu (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops-all 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
   )
   :true-upred
   (
    (:upred-ops (:vector-inst 6) (:upred-ops 4) (:whole-upred-ops 4) (:udp-ops 11) (:op-bra-jmp 9) (:op-uldc 11) (:mma-ops 11))
    (:op-ur2up (:vector-inst 6) (:upred-ops 4) (:whole-upred-ops 4) (:udp-ops 11) (:op-bra-jmp 9) (:op-uldc 11) (:mma-ops 11))
    (:op-voteu (:vector-inst 1) (:upred-ops 1) (:whole-upred-ops 1) (:udp-ops 5) (:op-bra-jmp 2) (:op-uldc 5) (:mma-ops 5))
   )
   :output-upred
   (
    (:upred-ops (:upred-ops 1) (:op-ur2up 1) (:op-voteu 7))
    (:op-ur2up (:upred-ops 1) (:op-ur2up 1) (:op-voteu 7))
    (:op-voteu (:upred-ops 1) (:op-ur2up 1) (:op-voteu 1))
   )
   :anti-upred
   (
    (:upred-ops (:upred-ops 1) (:op-voteu 2))
    (:vector-inst (:upred-ops 1) (:op-voteu 2))
    (:whole-upred-ops (:upred-ops 1) (:op-voteu 2))
    (:mma-ops (:upred-ops 1) (:op-voteu 1))
    (:udp-ops (:upred-ops 1) (:op-voteu 1))
    (:op-bra-jmp (:upred-ops 1) (:op-voteu 1))
   )
   :op-sets
   (
    (:all-ops "AL2P" "ALD" "ARRIVES" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BFE" "BFI" "BMMA" "BMOV" "BMSK" "BPT" "BRA" "BREAK" "BREV" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "CCTL" "CCTLL" "CCTLT" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMMA" "DMUL" "DSETP" "ERRBAR" "EXIT" "F2F" "F2F64" "F2FP" "F2I" "F2I64" "F2IP" "FADD" "FADD32I" "FCHK" "FCMP" "FFMA" "FFMA32I" "FLO" "FMNMX" "FMUL" "FMUL32I" "FOOTPRINT" "FRND" "FRND64" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "GETLMEMBASE" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HMMA" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2F" "I2F64" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMADSP" "IMMA" "IMNMX" "IMUL" "IMUL32I" "IPA" "ISBERD" "ISBEWR" "ISCADD" "ISCADD32I" "ISET" "ISETP" "JMP" "JMX" "JMXU" "KIL" "KILL" "LD" "LDC" "LDG" "LDGDEPBAR" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LDTRAM" "LD_OLD" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MATCH" "MEMBAR" "MOV" "MOV32I" "MOVM" "MUFU" "NANOSLEEP" "NOP" "OUT" "P2R" "PIXLD" "PLOP3" "PMTRIG" "POPC" "PRMT" "PSET" "PSETP" "QMMA" "QSPC" "R2P" "R2UR" "RED" "REDUX" "RET" "RPCMOV" "RRO" "S2R" "S2UR" "SEL" "SETCTAID" "SETFPFLAGS" "SETLMEMBASE" "SGXT" "SHF" "SHFL" "SHL" "SHR" "SPMETADATA" "ST" "STG" "STL" "STP" "STS" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "UBMSK" "UBREV" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULDC" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USGXT" "USHF" "USHL" "USHR" "VABSDIFF" "VABSDIFF4" "VADD" "VILD" "VMAD" "VMNMX" "VOTE" "VOTEU" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "WARPSYNC" "XMAD" "YIELD")
    (:bru-ops "BMOV" "BPT" "BRA" "BREAK" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "EXIT" "JMP" "JMX" "JMXU" "KIL" "KILL" "NANOSLEEP" "RET" "WARPSYNC" "YIELD")
    (:cctl-op "CCTL")
    (:coupleddispoverlapwithmathops "CS2R" "DEPBAR" "LEPC" "NOP" "PMTRIG" "RPCMOV")
    (:dmma-op "DMMA")
    (:fmai-ops "FADD" "FADD32I" "FFMA" "FFMA32I" "FMUL" "FMUL32I" "FSWZADD" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMUL" "IMUL32I" "RRO")
    (:fmai-without-imad "FADD" "FADD32I" "FFMA" "FFMA32I" "FMUL" "FMUL32I" "FSWZADD" "IDP" "IDP4A" "RRO")
    (:fmalite-ops "DADD" "DFMA" "DMUL" "DSETP")
    (:fmalite-with-hmma "DADD" "DFMA" "DMMA" "DMUL" "DSETP" "HMMA" "QMMA")
    (:fp16-alu-ops "HMNMX2" "HSET2" "HSETP2")
    (:fp16-ops "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMUL2" "HMUL2_32I")
    (:fp16-ops-all "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2")
    (:fxu-ops "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DEPBAR" "F2FP" "F2IP" "FCMP" "FMNMX" "FSEL" "FSET" "FSETP" "GETFPFLAGS" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IMNMX" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:fxu-with-imma "BFE" "BFI" "BMMA" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DEPBAR" "F2FP" "F2IP" "FCMP" "FMNMX" "FSEL" "FSET" "FSETP" "GETFPFLAGS" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IMMA" "IMNMX" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:hfma2mma-op "HFMA2.MMA")
    (:hmma-op "HMMA")
    (:hmma-qmma-op "HMMA" "QMMA")
    (:imad-op "IMAD" "IMAD32I" "IMUL" "IMUL32I")
    (:imma-op "BMMA" "IMMA")
    (:math-ops "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMUL" "DSETP" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-ops-without-rpcmov "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMUL" "DSETP" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-pred-no-fp16-fp64-ops "BFE" "BFI" "BMSK" "CSET" "CSETP" "CSMTEST" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HFMA2.MMA" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "P2R" "PLOP3" "PRMT" "PSET" "PSETP" "R2P" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-pred-ops "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMUL" "DSETP" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-with-mma "BFE" "BFI" "BMMA" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMMA" "DMUL" "DSETP" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HMMA" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMMA" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "QMMA" "R2P" "RPCMOV" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:mio-cbu-ops "AL2P" "ALD" "ARRIVES" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BMOV" "BPT" "BRA" "BREAK" "BREV" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "CCTL" "CCTLL" "CCTLT" "ERRBAR" "EXIT" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "I2F" "I2F64" "IMADSP" "IPA" "ISBERD" "ISBEWR" "JMP" "JMX" "JMXU" "KIL" "KILL" "LD" "LDC" "LDG" "LDGDEPBAR" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LDTRAM" "LD_OLD" "MATCH" "MEMBAR" "MOVM" "MUFU" "NANOSLEEP" "OUT" "PIXLD" "POPC" "QSPC" "RED" "RET" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STG" "STL" "STS" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD" "WARPSYNC" "YIELD")
    (:mio-fast-ops "AL2P" "ARRIVES" "BREV" "CCTLT" "ERRBAR" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "I2F" "I2F64" "IMADSP" "LDC" "LDGDEPBAR" "LDTRAM" "MATCH" "MUFU" "POPC" "SETCTAID" "SETLMEMBASE" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD")
    (:mio-ops "AL2P" "ALD" "ARRIVES" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BREV" "CCTL" "CCTLL" "CCTLT" "ERRBAR" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "I2F" "I2F64" "IMADSP" "IPA" "ISBERD" "ISBEWR" "LD" "LDC" "LDG" "LDGDEPBAR" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LDTRAM" "LD_OLD" "MATCH" "MEMBAR" "MOVM" "MUFU" "OUT" "PIXLD" "POPC" "QSPC" "RED" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STG" "STL" "STS" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD")
    (:mio-slow-ops "ALD" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "CCTL" "CCTLL" "IPA" "ISBERD" "ISBEWR" "LD" "LDG" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LD_OLD" "MEMBAR" "MOVM" "OUT" "PIXLD" "QSPC" "RED" "S2R" "SHFL" "ST" "STG" "STL" "STS")
    (:mma-ops "BMMA" "DMMA" "HMMA" "IMMA" "QMMA")
    (:mov-op "MOV")
    (:op-bra-jmp "BRA" "JMP")
    (:op-r2p "R2P")
    (:op-r2ur "R2UR" "REDUX" "S2UR")
    (:op-uldc "ULDC")
    (:op-umov "UMOV")
    (:op-ur2up "UR2UP")
    (:op-voteu "VOTEU")
    (:qmma-op "QMMA")
    (:r2ur-s2ur "R2UR" "REDUX" "S2UR")
    (:rpcmov-op "RPCMOV")
    (:udp-ops "R2UR" "REDUX" "S2UR" "UBMSK" "UBREV" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULDC" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USGXT" "USHF" "USHL" "USHR" "VOTEU")
    (:udp-subset "UBMSK" "UBREV" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USGXT" "USHF" "USHL" "USHR")
    (:uldc-voteu "ULDC" "VOTEU")
    (:uldc-voteu-umov "ULDC" "UMOV" "VOTEU")
    (:upred-ops "R2UR" "REDUX" "S2UR" "UBMSK" "UBREV" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "USEL" "USGXT" "USHF" "USHL" "USHR")
    (:vector-inst "BMOV" "BPT" "BREAK" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "EXIT" "JMX" "JMXU" "KIL" "KILL" "NANOSLEEP" "PLOP3" "PSETP" "RET" "WARPSYNC" "YIELD")
    (:cbu-pipe "BMOV" "BPT" "BRA" "BREAK" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "EXIT" "JMP" "JMX" "JMXU" "KIL" "KILL" "NANOSLEEP" "RET" "WARPSYNC" "YIELD")
    (:fe-pipe "CSMTEST" "DEPBAR" "NOP" "PMTRIG" "STP" "VOTE_VTG")
    (:fma64heavy-pipe "DMNMX" "DSET")
    (:fma64lite-pipe "DADD" "DFMA" "DMMA" "DMUL" "DSETP" "HFMA2.MMA")
    (:fmalighter-pipe "FADD" "FADD32I" "FFMA" "FFMA32I" "FMUL" "FMUL32I" "FSWZADD" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMUL" "IMUL32I" "RRO")
    (:fp16-pipe "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMMA" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "QMMA")
    (:int-pipe "BFE" "BFI" "BMMA" "BMSK" "CS2R" "CSET" "CSETP" "F2FP" "F2IP" "FCMP" "FMNMX" "FSEL" "FSET" "FSETP" "GETFPFLAGS" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IMMA" "IMNMX" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "MOVM" "P2R" "PLOP3" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:mio-pipe "AL2P" "ALD" "ARRIVES" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BREV" "CCTL" "CCTLL" "CCTLT" "ERRBAR" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "I2F" "I2F64" "IMADSP" "IPA" "ISBERD" "ISBEWR" "LD" "LDC" "LDG" "LDGDEPBAR" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LDTRAM" "LD_OLD" "MATCH" "MEMBAR" "MUFU" "OUT" "PIXLD" "POPC" "QSPC" "RED" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STG" "STL" "STS" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD")
    (:udp-pipe "R2UR" "REDUX" "S2UR" "UBMSK" "UBREV" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULDC" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USGXT" "USHF" "USHL" "USHR" "VOTEU")
   ))
  :rows
  (
   (:fxu-ops (:x 6 2 1 "FXU" :docsass))
   (:fmai-without-imad (:x 4 2 1 "FMAI" :docsass))
   (:imad-op (:x 6 2 1 "FMAI" :docsass))
   (:fp16-ops (:x 5 2 1 "FP16" :est))
   (:fp16-alu-ops (:x 4 2 1 "FP16" :est))
   (:fmalite-ops (:x 6 2 1 "FMALITE" :docsass))
   (:hfma2mma-op (:x 6 2 1 "FMALITE" :est))
   (:hmma-qmma-op (:x 28 2 1 "FP16" :docsass))
   (:imma-op (:x 28 2 1 "FXU" :docsass))
   (:dmma-op (:x 26 4 1 "FMALITE" :docsass))
   (:mio-cbu-ops (:x 2 2 1 "MIO" :est))
   (:udp-subset (:x 4 2 1 "UDP" :est))
   (:r2ur-s2ur (:x 2 2 1 "UDP" :est))
   (:uldc-voteu-umov (:x 5 2 1 "UDP" :est))
   (:mio-fast-ops (:x 16 4 1 "MIO" :est))
   (:mio-slow-ops (:x 20 8 1 "MIO" :est))
   (:bru-ops (:x 4 2 1 "CBU" :est))
  ))
