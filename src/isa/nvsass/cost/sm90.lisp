;;;; sm90.lisp - NVIDIA Hopper (SM90; identical latencies to SM90a) SASS scheduling cost model (from [DOCUMENTSASS]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Extracted from DocumentSASS (sm_90_latencies.txt) into Lisp form.
;;;; Unit: SM cycles. Each row is (class (:x lat rtp uops ports src)),
;;;; where LAT is the self-chained GPR/UGPR true-dependency latency in cycles,
;;;; RTP is pipeline occupancy cycles (:docsass from OPERATION PIPELINE RESOURCES,
;;;; :est where the architecture table omits explicit occupancy), and PORTS
;;;; names the execution pipe (compatible with src/isel/mca.lisp).
;;;; :props holds the full pairwise scheduling matrices (TRUE/OUTPUT/ANTI for
;;;; GPR, UGPR, PRED, UPRED) and the operation-set mnemonic memberships.

(in-package :isa.nvsass)

(defcostmodel nvsass-sm90 :isa :nvsass :role :gpu :unit :cycle
  :doc "NVIDIA Hopper (SM90; identical latencies to SM90a) SASS scheduling model from [DOCUMENTSASS]"
  :props
  (:sm "sm_90"
   :aliases ("sm_90a")
   :true-gpr
   (
    (:fxu-ops (:fxu-ops 6) (:fmai-without-imad 6) (:imad-op 6) (:fp16-ops 6) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 6) (:mio-slow-ops 8) (:bru-ops 6) (:op-r2ur 6) (:hmma-op 7) (:imma-op 7) (:dmma-op 7) (:hmma-op-rc 7) (:imma-op-rc 7) (:dmma-op-rc 7) (:gmma-sb 8))
    (:fmai-without-imad (:fxu-ops 5) (:fmai-without-imad 4) (:imad-op 4) (:fp16-ops 6) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 6) (:mio-slow-ops 8) (:bru-ops 6) (:op-r2ur 6) (:hmma-op 7) (:imma-op 7) (:dmma-op 7) (:hmma-op-rc 7) (:imma-op-rc 7) (:dmma-op-rc 7) (:gmma-sb 8))
    (:imad-op (:fxu-ops 5) (:fmai-without-imad 4) (:imad-op 6) (:fp16-ops 6) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 6) (:mio-slow-ops 8) (:bru-ops 6) (:op-r2ur 6) (:hmma-op 7) (:imma-op 7) (:dmma-op 7) (:hmma-op-rc 7) (:imma-op-rc 7) (:dmma-op-rc 7) (:gmma-sb 8))
    (:fp16-ops (:fxu-ops 5) (:fmai-without-imad 5) (:imad-op 5) (:fp16-ops 5) (:fmalite-ops 6) (:hfma2mma-op 6) (:mio-fast-ops 6) (:mio-slow-ops 8) (:bru-ops 6) (:op-r2ur 6) (:hmma-op 7) (:imma-op 7) (:dmma-op 7) (:hmma-op-rc 7) (:imma-op-rc 7) (:dmma-op-rc 7) (:gmma-sb 8))
    (:fmalite-ops (:fxu-ops 10) (:fmai-without-imad 10) (:imad-op 10) (:fp16-ops 10) (:fmalite-ops 8) (:hfma2mma-op 10) (:mio-fast-ops 10) (:mio-slow-ops 10) (:bru-ops 10) (:op-r2ur 10) (:hmma-op 11) (:imma-op 11) (:dmma-op 11) (:hmma-op-rc 11) (:imma-op-rc 11) (:dmma-op-rc 11) (:gmma-sb 11))
    (:hfma2mma-op (:fxu-ops 10) (:fmai-without-imad 10) (:imad-op 10) (:fp16-ops 10) (:fmalite-ops 8) (:hfma2mma-op 8) (:mio-fast-ops 10) (:mio-slow-ops 10) (:bru-ops 10) (:op-r2ur 10) (:hmma-op 11) (:imma-op 11) (:dmma-op 11) (:hmma-op-rc 11) (:imma-op-rc 11) (:dmma-op-rc 11) (:gmma-sb 11))
    (:hmma-op (:fxu-ops 27) (:fmai-without-imad 27) (:imad-op 27) (:fp16-ops 27) (:fmalite-ops 27) (:hfma2mma-op 27) (:mio-fast-ops 27) (:mio-slow-ops 27) (:bru-ops 27) (:op-r2ur 27) (:hmma-op 28) (:imma-op 28) (:dmma-op 28) (:hmma-op-rc 28) (:imma-op-rc 28) (:dmma-op-rc 28) (:gmma-sb 28))
    (:imma-op (:fxu-ops 27) (:fmai-without-imad 27) (:imad-op 27) (:fp16-ops 27) (:fmalite-ops 27) (:hfma2mma-op 27) (:mio-fast-ops 27) (:mio-slow-ops 27) (:bru-ops 27) (:op-r2ur 27) (:hmma-op 28) (:imma-op 28) (:dmma-op 28) (:hmma-op-rc 28) (:imma-op-rc 28) (:dmma-op-rc 28) (:gmma-sb 28))
    (:dmma-op (:fxu-ops 1) (:fmai-without-imad 1) (:imad-op 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-fast-ops 1) (:mio-slow-ops 1) (:bru-ops 1) (:op-r2ur 1) (:hmma-op 1) (:imma-op 1) (:dmma-op 1) (:hmma-op-rc 1) (:imma-op-rc 1) (:dmma-op-rc 1) (:gmma-sb 1))
    (:mio-cbu-ops (:all-ops 2))
   )
   :output-gpr
   (
    (:fxu-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-op 2) (:dmma-op 2) (:gmma-sb 2))
    (:fmai-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-op 2) (:dmma-op 2) (:gmma-sb 2))
    (:fp16-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-op 2) (:dmma-op 2) (:gmma-sb 2))
    (:fmalite-ops (:fxu-ops 3) (:fmai-ops 3) (:fp16-ops 3) (:fmalite-ops 1) (:hfma2mma-op 3) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-op 2) (:dmma-op 2) (:gmma-sb 3))
    (:hfma2mma-op (:fxu-ops 3) (:fmai-ops 3) (:fp16-ops 3) (:fmalite-ops 2) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-op 2) (:dmma-op 2) (:gmma-sb 3))
    (:imma-op (:fxu-ops 22) (:fmai-ops 22) (:fp16-ops 22) (:fmalite-ops 22) (:hfma2mma-op 22) (:mio-ops 21) (:bru-ops 21) (:imma-op 1) (:hmma-op 1) (:dmma-op 18) (:gmma-sb 22))
    (:hmma-op (:fxu-ops 22) (:fmai-ops 22) (:fp16-ops 22) (:fmalite-ops 22) (:hfma2mma-op 22) (:mio-ops 21) (:bru-ops 21) (:imma-op 1) (:hmma-op 1) (:dmma-op 18) (:gmma-sb 22))
    (:dmma-op (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 1) (:hmma-op 1) (:dmma-op 1) (:gmma-sb 1))
   )
   :anti-gpr
   (
    (:fxu-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-op 2) (:dmma-op 2))
    (:fmai-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-op 2) (:dmma-op 2))
    (:op-r2ur-coupled (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-op 2) (:dmma-op 2))
    (:fp16-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 2) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-op 2) (:dmma-op 2))
    (:fmalite-ops (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 1) (:hmma-op 1) (:dmma-op 1))
    (:hfma2mma-op (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 2) (:bru-ops 2) (:imma-op 2) (:hmma-op 2) (:dmma-op 2))
    (:imma-op (:fxu-ops 7) (:fmai-ops 7) (:fp16-ops 7) (:fmalite-ops 1) (:hfma2mma-op 7) (:mio-ops 1) (:bru-ops 7) (:imma-op 1) (:hmma-op 1) (:dmma-op 1))
    (:hmma-op (:fxu-ops 7) (:fmai-ops 7) (:fp16-ops 7) (:fmalite-ops 1) (:hfma2mma-op 7) (:mio-ops 1) (:bru-ops 7) (:imma-op 1) (:hmma-op 1) (:dmma-op 1))
    (:dmma-op (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 1) (:hmma-op 1) (:dmma-op 1))
    (:cctl-op (:fxu-ops 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:hfma2mma-op 1) (:mio-ops 1) (:bru-ops 1) (:imma-op 2) (:hmma-op 2) (:dmma-op 2))
   )
   :true-ugpr
   (
    (:udp-subset (:udp-subset 4) (:math-ops-without-rpcmov-depbar 12) (:mio-cbu-ops-without-elect 12) (:op-elect 8) (:uldc-voteu 12) (:umov-ulepc 7) (:rpcmov-op 9) (:hmma-op 12) (:mov-op 12) (:depbar-op 10) (:op-tma 9))
    (:r2ur-s2ur (:udp-subset 1) (:math-ops-without-rpcmov-depbar 1) (:mio-cbu-ops-without-elect 1) (:op-elect 1) (:uldc-voteu 1) (:umov-ulepc 1) (:rpcmov-op 1) (:hmma-op 1) (:mov-op 1) (:depbar-op 1) (:op-tma 1))
    (:op-r2ur-coupled (:udp-subset 13) (:math-ops-without-rpcmov-depbar 15) (:mio-cbu-ops-without-elect 15) (:op-elect 13) (:uldc-voteu 15) (:umov-ulepc 13) (:rpcmov-op 13) (:hmma-op 15) (:mov-op 15) (:depbar-op 13) (:op-tma 13))
    (:uldc-voteu-umov-ulepc (:udp-subset 2) (:math-ops-without-rpcmov-depbar 5) (:mio-cbu-ops-without-elect 5) (:op-elect 2) (:uldc-voteu 5) (:umov-ulepc 2) (:rpcmov-op 2) (:hmma-op 5) (:mov-op 5) (:depbar-op 3) (:op-tma 2))
    (:op-elect (:udp-subset 2) (:math-ops-without-rpcmov-depbar 5) (:mio-cbu-ops-without-elect 5) (:op-elect 2) (:uldc-voteu 5) (:umov-ulepc 2) (:rpcmov-op 2) (:hmma-op 5) (:mov-op 5) (:depbar-op 3) (:op-tma 2))
    (:op-syncs (:udp-subset 2) (:math-ops-without-rpcmov-depbar 5) (:mio-cbu-ops-without-elect 5) (:op-elect 2) (:uldc-voteu 5) (:umov-ulepc 2) (:rpcmov-op 2) (:hmma-op 5) (:mov-op 5) (:depbar-op 3) (:op-tma 2))
   )
   :output-ugpr
   (
    (:udp-subset (:udp-subset 1) (:r2ur-s2ur 4) (:op-r2ur-coupled 7) (:uldc-voteu-umov-ulepc 7))
    (:r2ur-s2ur (:udp-subset 1) (:r2ur-s2ur 1) (:op-r2ur-coupled 1) (:uldc-voteu-umov-ulepc 1))
    (:op-r2ur-coupled (:udp-subset 4) (:r2ur-s2ur 4) (:op-r2ur-coupled 1) (:uldc-voteu-umov-ulepc 10))
    (:uldc-voteu-umov-ulepc (:udp-subset 1) (:r2ur-s2ur 4) (:op-r2ur-coupled 1) (:uldc-voteu-umov-ulepc 1))
   )
   :anti-ugpr
   (
    (:udp-subset (:udp-subset 1) (:r2ur-s2ur 1) (:op-r2ur-coupled 1) (:uldc-voteu-umov-ulepc 3))
    (:math-ops (:udp-subset 1) (:r2ur-s2ur 1) (:op-r2ur-coupled 1) (:uldc-voteu-umov-ulepc 1))
    (:mio-cbu-ops-without-elect (:udp-subset 1) (:r2ur-s2ur 1) (:op-r2ur-coupled 1) (:uldc-voteu-umov-ulepc 1))
    (:umov-ulepc (:udp-subset 1) (:r2ur-s2ur 1) (:op-r2ur-coupled 1) (:uldc-voteu-umov-ulepc 1))
    (:op-uldc (:udp-subset 1) (:r2ur-s2ur 1) (:op-r2ur-coupled 1) (:uldc-voteu-umov-ulepc 1))
   )
   :true-pred
   (
    (:fxu-with-imma (:math-pred-no-fp16-fp64-ops 5) (:fp16-ops 13) (:fmalite-ops 13) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur-other 13) (:op-r2ur-coupled 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
    (:op-r2p (:math-pred-no-fp16-fp64-ops 5) (:fp16-ops 13) (:fmalite-ops 13) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur-other 13) (:op-r2ur-coupled 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
    (:fmai-ops (:math-pred-no-fp16-fp64-ops 5) (:fp16-ops 13) (:fmalite-ops 13) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur-other 13) (:op-r2ur-coupled 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
    (:fp16-ops (:math-pred-no-fp16-fp64-ops 5) (:fp16-ops 5) (:fmalite-ops 13) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur-other 13) (:op-r2ur-coupled 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
    (:fmalite-with-hmma (:math-pred-no-fp16-fp64-ops 6) (:fp16-ops 14) (:fmalite-ops 6) (:non-math-pred-readers 14) (:coupleddispoverlapwithmathops 14) (:mio-ops 14) (:op-r2ur-other 14) (:op-r2ur-coupled 14) (:op-voteu 14) (:bru-ops 14) (:math-with-mma 14))
    (:mio-ops (:math-pred-no-fp16-fp64-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:non-math-pred-readers 1) (:coupleddispoverlapwithmathops 1) (:mio-ops 1) (:op-r2ur-other 1) (:op-r2ur-coupled 1) (:op-voteu 1) (:bru-ops 1) (:math-with-mma 1))
    (:op-r2ur-other (:math-pred-no-fp16-fp64-ops 1) (:fp16-ops 1) (:fmalite-ops 1) (:non-math-pred-readers 1) (:coupleddispoverlapwithmathops 1) (:mio-ops 1) (:op-r2ur-other 1) (:op-r2ur-coupled 1) (:op-voteu 1) (:bru-ops 1) (:math-with-mma 1))
    (:op-r2ur-coupled (:math-pred-no-fp16-fp64-ops 8) (:fp16-ops 13) (:fmalite-ops 8) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur-other 13) (:op-r2ur-coupled 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
    (:op-elect (:math-pred-no-fp16-fp64-ops 5) (:fp16-ops 13) (:fmalite-ops 13) (:non-math-pred-readers 13) (:coupleddispoverlapwithmathops 13) (:mio-ops 13) (:op-r2ur-other 13) (:op-r2ur-coupled 13) (:op-voteu 13) (:bru-ops 13) (:math-with-mma 13))
   )
   :output-pred
   (
    (:fxu-with-imma (:fxu-with-imma 1) (:fmai-ops 1) (:fp16-ops 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2) (:op-elect 2))
    (:fmai-ops (:fxu-with-imma 1) (:fmai-ops 1) (:fp16-ops 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2) (:op-elect 2))
    (:fp16-ops (:fxu-with-imma 1) (:fmai-ops 1) (:fp16-ops 1) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2) (:op-elect 2))
    (:fmalite-with-hmma (:fxu-with-imma 2) (:fmai-ops 2) (:fp16-ops 2) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
    (:op-r2p (:fxu-with-imma 1) (:fmai-ops 1) (:fp16-ops 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2) (:op-elect 2))
    (:op-r2ur (:fxu-with-imma 2) (:fmai-ops 2) (:fp16-ops 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2) (:op-elect 2))
    (:op-elect (:fxu-with-imma 2) (:fmai-ops 2) (:fp16-ops 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2) (:op-elect 2))
   )
   :anti-pred
   (
    (:math-pred-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
    (:non-math-pred-readers (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
    (:mio-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
    (:mio-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
    (:op-r2ur (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
    (:bru-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
    (:bru-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
    (:math-with-mma (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
    (:op-voteu (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fp16-ops 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1) (:op-elect 1))
   )
   :true-upred
   (
    (:upred-ops (:vector-inst 6) (:op-syncs 11) (:upred-ops 4) (:whole-upred-ops 4) (:udp-ops 11) (:op-bra-jmp 9) (:op-uldc 11) (:mma-ops 11))
    (:op-ur2up (:vector-inst 6) (:op-syncs 6) (:upred-ops 4) (:whole-upred-ops 4) (:udp-ops 11) (:op-bra-jmp 9) (:op-uldc 11) (:mma-ops 11))
    (:op-voteu (:vector-inst 1) (:op-syncs 5) (:upred-ops 1) (:whole-upred-ops 1) (:udp-ops 5) (:op-bra-jmp 2) (:op-uldc 5) (:mma-ops 5))
    (:usetmaxreg-op (:vector-inst 1) (:op-syncs 1) (:upred-ops 1) (:whole-upred-ops 1) (:udp-ops 1) (:op-bra-jmp 1) (:op-uldc 1) (:mma-ops 1))
   )
   :output-upred
   (
    (:upred-ops (:upred-ops 1) (:op-ur2up 1) (:op-voteu 7) (:usetmaxreg-op 8))
    (:op-ur2up (:upred-ops 1) (:op-ur2up 1) (:op-voteu 7) (:usetmaxreg-op 8))
    (:op-voteu (:upred-ops 1) (:op-ur2up 1) (:op-voteu 1) (:usetmaxreg-op 1))
    (:usetmaxreg-op (:upred-ops 1) (:op-ur2up 1) (:op-voteu 1) (:usetmaxreg-op 1))
   )
   :anti-upred
   (
    (:upred-ops (:upred-ops 1) (:op-voteu 2) (:usetmaxreg-op 1))
    (:vector-inst (:upred-ops 1) (:op-voteu 2) (:usetmaxreg-op 1))
    (:whole-upred-ops (:upred-ops 1) (:op-voteu 2) (:usetmaxreg-op 1))
    (:op-syncs (:upred-ops 1) (:op-voteu 2) (:usetmaxreg-op 1))
    (:mma-ops (:upred-ops 1) (:op-voteu 1) (:usetmaxreg-op 1))
    (:udp-ops (:upred-ops 1) (:op-voteu 1) (:usetmaxreg-op 1))
    (:op-bra-jmp (:upred-ops 1) (:op-voteu 1) (:usetmaxreg-op 1))
   )
   :op-sets
   (
    (:all-ops "ACQBULK" "AL2P" "ALD" "ARRIVES" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BFE" "BFI" "BGMMA" "BMMA" "BMOV" "BMSK" "BPT" "BRA" "BREAK" "BREV" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "CCTL" "CCTLL" "CCTLT" "CGAERRBAR" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMMA" "DMUL" "DSETP" "ELECT" "ENDCOLLECTIVE" "ERRBAR" "EXIT" "F2F" "F2F64" "F2FP" "F2I" "F2I64" "F2IP" "FADD" "FADD32I" "FCHK" "FCMP" "FENCE" "FFMA" "FFMA32I" "FLO" "FMNMX" "FMUL" "FMUL32I" "FOOTPRINT" "FRND" "FRND64" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "GETLMEMBASE" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HGMMA" "HMMA" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2F" "I2F64" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IGMMA" "IMAD" "IMAD32I" "IMADSP" "IMMA" "IMNMX" "IMUL" "IMUL32I" "IPA" "ISBERD" "ISBEWR" "ISCADD" "ISCADD32I" "ISET" "ISETP" "JMP" "JMX" "JMXU" "KIL" "KILL" "LD" "LDC" "LDG" "LDGDEPBAR" "LDGMC" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LDTRAM" "LD_OLD" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MATCH" "MEMBAR" "MOV" "MOV32I" "MOVM" "MUFU" "NANOSLEEP" "NOP" "OUT" "P2R" "PIXLD" "PLOP3" "PMTRIG" "POPC" "PREEXIT" "PRMT" "PSET" "PSETP" "QGMMA" "QSPC" "R2P" "R2UR" "RED" "REDAS" "REDG" "REDUX" "RET" "RPCMOV" "RRO" "S2R" "S2UR" "SEL" "SETCTAID" "SETFPFLAGS" "SETLMEMBASE" "SGXT" "SHF" "SHFL" "SHL" "SHR" "SPMETADATA" "ST" "STAS" "STG" "STL" "STP" "STS" "STSM" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "SYNCS" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "UBLKCP" "UBLKPF" "UBLKRED" "UBMSK" "UBREV" "UCGABARARV" "UCGABARGET" "UCGABARSET" "UCGABARWAIT" "UCGABAR_ARV" "UCGABAR_WAIT" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULDC" "ULEA" "ULEPC" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USETMAXREG" "USETSHMSZ" "USGXT" "USHF" "USHL" "USHR" "UTMACCTL" "UTMACMDFLUSH" "UTMALDG" "UTMAPF" "UTMAREDG" "UTMASTG" "VABSDIFF" "VABSDIFF4" "VADD" "VHMNMX" "VIADD" "VIADDMNMX" "VILD" "VIMNMX" "VIMNMX3" "VMAD" "VMNMX" "VOTE" "VOTEU" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "WARPGROUP" "WARPGROUPSET" "WARPSYNC" "XMAD" "YIELD")
    (:bru-ops "ACQBULK" "BMOV" "BPT" "BRA" "BREAK" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "ELECT" "ENDCOLLECTIVE" "EXIT" "JMP" "JMX" "JMXU" "KIL" "KILL" "NANOSLEEP" "PREEXIT" "RET" "WARPSYNC" "YIELD")
    (:cctl-op "CCTL")
    (:coupleddispoverlapwithmathops "CS2R" "DEPBAR" "LEPC" "NOP" "PMTRIG" "RPCMOV")
    (:depbar-op "DEPBAR")
    (:dmma-op "DMMA")
    (:fmai-ops "FADD" "FADD32I" "FFMA" "FFMA32I" "FMUL" "FMUL32I" "FSWZADD" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMUL" "IMUL32I" "RRO" "VIADD")
    (:fmai-without-imad "FADD" "FADD32I" "FFMA" "FFMA32I" "FMUL" "FMUL32I" "FSWZADD" "IDP" "IDP4A" "RRO" "VIADD")
    (:fmalite-ops "DADD" "DFMA" "DMUL" "DSETP")
    (:fmalite-with-hmma "DADD" "DFMA" "DMMA" "DMUL" "DSETP" "HMMA")
    (:fp16-ops "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "VHMNMX")
    (:fxu-ops "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DEPBAR" "F2FP" "F2IP" "FCMP" "FMNMX" "FSEL" "FSET" "FSETP" "GETFPFLAGS" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IMNMX" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VIADDMNMX" "VIMNMX" "VIMNMX3" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:fxu-with-imma "BFE" "BFI" "BMMA" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DEPBAR" "F2FP" "F2IP" "FCMP" "FMNMX" "FSEL" "FSET" "FSETP" "GETFPFLAGS" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IMMA" "IMNMX" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VIADDMNMX" "VIMNMX" "VIMNMX3" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:hfma2mma-op "HFMA2.MMA")
    (:hmma-op "HMMA")
    (:imad-op "IMAD" "IMAD32I" "IMUL" "IMUL32I")
    (:imma-op "BMMA" "IMMA")
    (:math-ops "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMUL" "DSETP" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VHMNMX" "VIADD" "VIADDMNMX" "VIMNMX" "VIMNMX3" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-ops-without-rpcmov-depbar "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DFMA" "DMUL" "DSETP" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VHMNMX" "VIADD" "VIADDMNMX" "VIMNMX" "VIMNMX3" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-pred-no-fp16-fp64-ops "BFE" "BFI" "BMSK" "CSET" "CSETP" "CSMTEST" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HFMA2.MMA" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "P2R" "PLOP3" "PRMT" "PSET" "PSETP" "R2P" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VIADD" "VIADDMNMX" "VIMNMX" "VIMNMX3" "VMAD" "VMNMX" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-pred-ops "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMUL" "DSETP" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VHMNMX" "VIADD" "VIADDMNMX" "VIMNMX" "VIMNMX3" "VMAD" "VMNMX" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-with-mma "BFE" "BFI" "BMMA" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMMA" "DMUL" "DSETP" "F2FP" "F2IP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2.MMA" "HFMA2_32I" "HMMA" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMMA" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "STP" "VABSDIFF" "VABSDIFF4" "VADD" "VHMNMX" "VIADD" "VIADDMNMX" "VIMNMX" "VIMNMX3" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:mio-cbu-ops "ACQBULK" "AL2P" "ALD" "ARRIVES" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BGMMA" "BMOV" "BPT" "BRA" "BREAK" "BREV" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "CCTL" "CCTLL" "CCTLT" "CGAERRBAR" "ELECT" "ENDCOLLECTIVE" "ERRBAR" "EXIT" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FENCE" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "HGMMA" "I2F" "I2F64" "IGMMA" "IMADSP" "IPA" "ISBERD" "ISBEWR" "JMP" "JMX" "JMXU" "KIL" "KILL" "LD" "LDC" "LDG" "LDGDEPBAR" "LDGMC" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LDTRAM" "LD_OLD" "MATCH" "MEMBAR" "MOVM" "MUFU" "NANOSLEEP" "OUT" "PIXLD" "POPC" "PREEXIT" "QGMMA" "QSPC" "RED" "REDAS" "REDG" "RET" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STAS" "STG" "STL" "STS" "STSM" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "SYNCS" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD" "WARPGROUP" "WARPGROUPSET" "WARPSYNC" "YIELD")
    (:mio-cbu-ops-without-elect "ACQBULK" "AL2P" "ALD" "ARRIVES" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BGMMA" "BMOV" "BPT" "BRA" "BREAK" "BREV" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "CCTL" "CCTLL" "CCTLT" "CGAERRBAR" "ENDCOLLECTIVE" "ERRBAR" "EXIT" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FENCE" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "HGMMA" "I2F" "I2F64" "IGMMA" "IMADSP" "IPA" "ISBERD" "ISBEWR" "JMP" "JMX" "JMXU" "KIL" "KILL" "LD" "LDC" "LDG" "LDGDEPBAR" "LDGMC" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LDTRAM" "LD_OLD" "MATCH" "MEMBAR" "MOVM" "MUFU" "NANOSLEEP" "OUT" "PIXLD" "POPC" "PREEXIT" "QGMMA" "QSPC" "RED" "REDAS" "REDG" "RET" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STAS" "STG" "STL" "STS" "STSM" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "SYNCS" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD" "WARPGROUP" "WARPGROUPSET" "WARPSYNC" "YIELD")
    (:mio-fast-ops "AL2P" "ARRIVES" "BREV" "CCTLT" "CGAERRBAR" "ERRBAR" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FENCE" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "I2F" "I2F64" "IMADSP" "LDC" "LDGDEPBAR" "LDGMC" "LDTRAM" "MATCH" "MUFU" "POPC" "REDAS" "SETCTAID" "SETLMEMBASE" "STAS" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "SYNCS" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD" "WARPGROUP" "WARPGROUPSET")
    (:mio-ops "AL2P" "ALD" "ARRIVES" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BGMMA" "BREV" "CCTL" "CCTLL" "CCTLT" "CGAERRBAR" "ERRBAR" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FENCE" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "HGMMA" "I2F" "I2F64" "IGMMA" "IMADSP" "IPA" "ISBERD" "ISBEWR" "LD" "LDC" "LDG" "LDGDEPBAR" "LDGMC" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LDTRAM" "LD_OLD" "MATCH" "MEMBAR" "MOVM" "MUFU" "OUT" "PIXLD" "POPC" "QGMMA" "QSPC" "RED" "REDAS" "REDG" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STAS" "STG" "STL" "STS" "STSM" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "SYNCS" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD" "WARPGROUP" "WARPGROUPSET")
    (:mio-slow-ops "ALD" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BGMMA" "CCTL" "CCTLL" "HGMMA" "IGMMA" "IPA" "ISBERD" "ISBEWR" "LD" "LDG" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LD_OLD" "MEMBAR" "MOVM" "OUT" "PIXLD" "QGMMA" "QSPC" "RED" "REDG" "S2R" "SHFL" "ST" "STG" "STL" "STS" "STSM")
    (:mma-ops "BGMMA" "BMMA" "DMMA" "HGMMA" "HMMA" "IGMMA" "IMMA" "QGMMA")
    (:mov-op "MOV")
    (:op-bra-jmp "BRA" "JMP")
    (:op-elect "ELECT")
    (:op-r2p "R2P")
    (:op-r2ur "R2UR" "REDUX" "S2UR")
    (:op-r2ur-coupled "R2UR")
    (:op-r2ur-other "REDUX" "S2UR")
    (:op-syncs "SYNCS")
    (:op-tma "UBLKCP" "UBLKPF" "UBLKRED" "UTMACCTL" "UTMACMDFLUSH" "UTMALDG" "UTMAPF" "UTMAREDG" "UTMASTG")
    (:op-uldc "ULDC")
    (:op-ur2up "UR2UP")
    (:op-voteu "VOTEU")
    (:r2ur-s2ur "REDUX" "S2UR")
    (:rpcmov-op "RPCMOV")
    (:udp-ops "R2UR" "REDUX" "S2UR" "UBLKCP" "UBLKPF" "UBLKRED" "UBMSK" "UBREV" "UCGABARARV" "UCGABARGET" "UCGABARSET" "UCGABARWAIT" "UCGABAR_ARV" "UCGABAR_WAIT" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULDC" "ULEA" "ULEPC" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USETMAXREG" "USETSHMSZ" "USGXT" "USHF" "USHL" "USHR" "UTMACCTL" "UTMACMDFLUSH" "UTMALDG" "UTMAPF" "UTMAREDG" "UTMASTG" "VOTEU")
    (:udp-subset "UBMSK" "UBREV" "UCGABARARV" "UCGABARGET" "UCGABARSET" "UCGABARWAIT" "UCGABAR_ARV" "UCGABAR_WAIT" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USETMAXREG" "USETSHMSZ" "USGXT" "USHF" "USHL" "USHR")
    (:uldc-voteu "ULDC" "VOTEU")
    (:uldc-voteu-umov-ulepc "ULDC" "ULEPC" "UMOV" "VOTEU")
    (:umov-ulepc "ULEPC" "UMOV")
    (:upred-ops "R2UR" "REDUX" "S2UR" "UBLKCP" "UBLKPF" "UBLKRED" "UBMSK" "UBREV" "UCGABARARV" "UCGABARGET" "UCGABARSET" "UCGABARWAIT" "UCGABAR_ARV" "UCGABAR_WAIT" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULEA" "ULEPC" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USETSHMSZ" "USGXT" "USHF" "USHL" "USHR" "UTMACCTL" "UTMACMDFLUSH" "UTMALDG" "UTMAPF" "UTMAREDG" "UTMASTG")
    (:usetmaxreg-op "USETMAXREG")
    (:vector-inst "ACQBULK" "BMOV" "BPT" "BREAK" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "ELECT" "ENDCOLLECTIVE" "EXIT" "JMX" "JMXU" "KIL" "KILL" "NANOSLEEP" "PLOP3" "PREEXIT" "PSETP" "RET" "WARPSYNC" "YIELD")
    (:cbu-pipe "ACQBULK" "BMOV" "BPT" "BRA" "BREAK" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "ELECT" "ENDCOLLECTIVE" "EXIT" "JMP" "JMX" "JMXU" "KIL" "KILL" "NANOSLEEP" "PREEXIT" "RET" "WARPSYNC" "YIELD")
    (:fe-pipe "CSMTEST" "DEPBAR" "NOP" "PMTRIG" "STP" "VOTE_VTG")
    (:fma64heavy-pipe "DMNMX" "DSET")
    (:fma64lite-pipe "DADD" "DFMA" "DMMA" "DMUL" "DSETP" "HFMA2.MMA")
    (:fmalighter-pipe "FADD" "FADD32I" "FFMA" "FFMA32I" "FMUL" "FMUL32I" "FSWZADD" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMUL" "IMUL32I" "RRO" "VIADD")
    (:fp16-pipe "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMMA" "HMNMX2" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "VHMNMX")
    (:int-pipe "BFE" "BFI" "BMMA" "BMSK" "CS2R" "CSET" "CSETP" "F2FP" "F2IP" "FCMP" "FMNMX" "FSEL" "FSET" "FSETP" "GETFPFLAGS" "I2FP" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IMMA" "IMNMX" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "MOVM" "P2R" "PLOP3" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "SPMETADATA" "VABSDIFF" "VABSDIFF4" "VADD" "VIADDMNMX" "VIMNMX" "VIMNMX3" "VMAD" "VMNMX" "VOTE" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:mio-pipe "AL2P" "ALD" "ARRIVES" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BGMMA" "BREV" "CCTL" "CCTLL" "CCTLT" "CGAERRBAR" "ERRBAR" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FENCE" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "HGMMA" "I2F" "I2F64" "IGMMA" "IMADSP" "IPA" "ISBERD" "ISBEWR" "LD" "LDC" "LDG" "LDGDEPBAR" "LDGMC" "LDGSTS" "LDG_OLD" "LDL" "LDS" "LDSM" "LDTRAM" "LD_OLD" "MATCH" "MEMBAR" "MUFU" "OUT" "PIXLD" "POPC" "QGMMA" "QSPC" "RED" "REDAS" "REDG" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STAS" "STG" "STL" "STS" "STSM" "SUATOM" "SUCCTL" "SULD" "SUQUERY" "SURED" "SUST" "SYNCS" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD" "WARPGROUP" "WARPGROUPSET")
    (:udp-pipe "R2UR" "REDUX" "S2UR" "UBLKCP" "UBLKPF" "UBLKRED" "UBMSK" "UBREV" "UCGABARARV" "UCGABARGET" "UCGABARSET" "UCGABARWAIT" "UCGABAR_ARV" "UCGABAR_WAIT" "UCLEA" "UF2FP" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULDC" "ULEA" "ULEPC" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USETMAXREG" "USETSHMSZ" "USGXT" "USHF" "USHL" "USHR" "UTMACCTL" "UTMACMDFLUSH" "UTMALDG" "UTMAPF" "UTMAREDG" "UTMASTG" "VOTEU")
   ))
  :rows
  (
   (:fxu-ops (:x 6 2 1 "FXU" :est))
   (:fmai-without-imad (:x 4 2 1 "FMAI" :est))
   (:imad-op (:x 6 2 1 "FMAI" :est))
   (:fp16-ops (:x 5 2 1 "FP16" :est))
   (:fmalite-ops (:x 8 2 1 "FMALITE" :est))
   (:hfma2mma-op (:x 8 2 1 "FMALITE" :est))
   (:hmma-op (:x 28 2 1 "FP16" :est))
   (:imma-op (:x 28 2 1 "FXU" :est))
   (:dmma-op (:x 1 4 1 "FMALITE" :est))
   (:mio-cbu-ops (:x 2 2 1 "MIO" :est))
   (:udp-subset (:x 4 2 1 "UDP" :est))
   (:r2ur-s2ur (:x 1 2 1 "UDP" :est))
   (:op-r2ur-coupled (:x 13 2 1 "UDP" :est))
   (:uldc-voteu-umov-ulepc (:x 3 2 1 "UDP" :est))
   (:op-elect (:x 2 2 1 "FXU" :est))
   (:op-syncs (:x 3 2 1 "FXU" :est))
   (:mio-fast-ops (:x 16 4 1 "MIO" :est))
   (:mio-slow-ops (:x 20 8 1 "MIO" :est))
   (:bru-ops (:x 4 2 1 "CBU" :est))
  ))
