;;;; sm75.lisp - NVIDIA Turing (SM75) SASS scheduling cost model (from [DOCUMENTSASS]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Extracted from DocumentSASS (sm_75_latencies.txt) into Lisp form.
;;;; Unit: SM cycles. Each row is (class (:x lat rtp uops ports src)),
;;;; where LAT is the self-chained GPR/UGPR true-dependency latency in cycles,
;;;; RTP is pipeline occupancy cycles (:docsass from OPERATION PIPELINE RESOURCES,
;;;; :est where the architecture table omits explicit occupancy), and PORTS
;;;; names the execution pipe (compatible with src/isel/mca.lisp).
;;;; :props holds the full pairwise scheduling matrices (TRUE/OUTPUT/ANTI for
;;;; GPR, UGPR, PRED, UPRED) and the operation-set mnemonic memberships.

(in-package :isa.nvsass)

(defcostmodel nvsass-sm75 :isa :nvsass :role :gpu :unit :cycle
  :doc "NVIDIA Turing (SM75) SASS scheduling model from [DOCUMENTSASS]"
  :props
  (:sm "sm_75"
   :pipeline-occupancy ((:fmai-ops :fmai-occupancy 2) (:fmalite-ops :fmalite-occupancy 2) (:fxu-ops :fxu-occupancy 2) (:hmma-op :fmalite-occupancy 2) (:imma-op :fxu-occupancy 2))
   :true-gpr
   (
    (:fxu-ops (:fxu-ops 6) (:fmai-without-imad 6) (:imad-op 6) (:fmalite-ops 6) (:mio-fast-ops 6) (:mio-slow-ops 8) (:bru-without-bmov 6) (:bmov-op 6) (:hmma-op 6) (:imma-op 8) (:op-r2ur 6))
    (:fmai-without-imad (:fxu-ops 5) (:fmai-without-imad 4) (:imad-op 4) (:fmalite-ops 6) (:mio-fast-ops 6) (:mio-slow-ops 8) (:bru-without-bmov 6) (:bmov-op 6) (:hmma-op 6) (:imma-op 8) (:op-r2ur 6))
    (:imad-op (:fxu-ops 5) (:fmai-without-imad 4) (:imad-op 6) (:fmalite-ops 6) (:mio-fast-ops 6) (:mio-slow-ops 8) (:bru-without-bmov 6) (:bmov-op 6) (:hmma-op 6) (:imma-op 8) (:op-r2ur 6))
    (:fmalite-ops (:fxu-ops 9) (:fmai-without-imad 9) (:imad-op 9) (:fmalite-ops 9) (:mio-fast-ops 9) (:mio-slow-ops 9) (:bru-without-bmov 9) (:bmov-op 9) (:hmma-op 9) (:imma-op 9) (:op-r2ur 9))
    (:hmma-op (:fxu-ops 22) (:fmai-without-imad 22) (:imad-op 22) (:fmalite-ops 22) (:mio-fast-ops 22) (:mio-slow-ops 22) (:bru-without-bmov 22) (:bmov-op 22) (:hmma-op 22) (:imma-op 22) (:op-r2ur 22))
    (:imma-op (:fxu-ops 10) (:fmai-without-imad 10) (:imad-op 10) (:fmalite-ops 10) (:mio-fast-ops 10) (:mio-slow-ops 10) (:bru-without-bmov 10) (:bmov-op 10) (:hmma-op 10) (:imma-op 10) (:op-r2ur 10))
    (:mio-cbu-ops (:all-ops 2))
   )
   :output-gpr
   (
    (:fxu-ops (:fxu-ops 2) (:fmai-ops 2) (:fmalite-ops 2) (:mio-ops 2) (:bru-without-bmov 2) (:bmov-op 9) (:hmma-op 2) (:imma-op 2))
    (:fmai-ops (:fxu-ops 1) (:fmai-ops 1) (:fmalite-ops 2) (:mio-ops 2) (:bru-without-bmov 2) (:bmov-op 9) (:hmma-op 2) (:imma-op 2))
    (:fmalite-ops (:fxu-ops 4) (:fmai-ops 4) (:fmalite-ops 2) (:mio-ops 2) (:bru-without-bmov 2) (:bmov-op 9) (:hmma-op 2) (:imma-op 2))
    (:hmma-op (:fxu-ops 17) (:fmai-ops 17) (:fmalite-ops 15) (:mio-ops 14) (:bru-without-bmov 14) (:bmov-op 14) (:hmma-op 16) (:imma-op 14))
    (:imma-op (:fxu-ops 10) (:fmai-ops 10) (:fmalite-ops 8) (:mio-ops 2) (:bru-without-bmov 2) (:bmov-op 9) (:hmma-op 2) (:imma-op 1))
   )
   :anti-gpr
   (
    (:math-ops (:fxu-ops 1) (:fmai-ops 1) (:fmalite-ops 2) (:mio-ops 2) (:bru-without-bmov 2) (:bmov-op 9) (:hmma-op 2) (:imma-op 2))
    (:cctl-op (:fxu-ops 1) (:fmai-ops 1) (:fmalite-ops 1) (:mio-ops 1) (:bru-without-bmov 1) (:bmov-op 9) (:hmma-op 2) (:imma-op 2))
    (:hmma-op (:fxu-ops 13) (:fmai-ops 13) (:fmalite-ops 14) (:mio-ops 14) (:bru-without-bmov 14) (:bmov-op 14) (:hmma-op 14) (:imma-op 14))
    (:imma-op (:fxu-ops 1) (:fmai-ops 1) (:fmalite-ops 2) (:mio-ops 2) (:bru-without-bmov 2) (:bmov-op 9) (:hmma-op 2) (:imma-op 1))
   )
   :true-ugpr
   (
    (:udp-subset (:udp-subset 4) (:math-ops 12) (:mio-cbu-ops 12) (:uldc-voteu 12) (:op-umov 7))
    (:r2ur-s2ur (:udp-subset 2) (:math-ops 2) (:mio-cbu-ops 2) (:uldc-voteu 2) (:op-umov 2))
    (:uldc-voteu-umov (:udp-subset 2) (:math-ops 5) (:mio-cbu-ops 5) (:uldc-voteu 5) (:op-umov 2))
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
    (:fxu-with-imma (:math-pred-no-fp16-fp64-ops 6) (:fmalite-ops 12) (:non-math-pred-readers 12) (:coupleddispoverlapwithmathops 12) (:mio-ops 12) (:op-r2ur 12) (:op-voteu 12) (:bru-ops 12) (:math-with-mma 12))
    (:fmai-ops (:math-pred-no-fp16-fp64-ops 6) (:fmalite-ops 12) (:non-math-pred-readers 12) (:coupleddispoverlapwithmathops 12) (:mio-ops 12) (:op-r2ur 12) (:op-voteu 12) (:bru-ops 12) (:math-with-mma 12))
    (:fmalite-with-hmma (:math-pred-no-fp16-fp64-ops 9) (:fmalite-ops 15) (:non-math-pred-readers 15) (:coupleddispoverlapwithmathops 15) (:mio-ops 15) (:op-r2ur 15) (:op-voteu 15) (:bru-ops 15) (:math-with-mma 15))
    (:mio-ops (:math-pred-no-fp16-fp64-ops 2) (:fmalite-ops 2) (:non-math-pred-readers 2) (:coupleddispoverlapwithmathops 2) (:mio-ops 2) (:op-r2ur 2) (:op-voteu 2) (:bru-ops 2) (:math-with-mma 2))
    (:op-r2ur (:math-pred-no-fp16-fp64-ops 2) (:fmalite-ops 2) (:non-math-pred-readers 2) (:coupleddispoverlapwithmathops 2) (:mio-ops 2) (:op-r2ur 2) (:op-voteu 2) (:bru-ops 2) (:math-with-mma 2))
    (:op-r2p (:math-pred-no-fp16-fp64-ops 6) (:fmalite-ops 12) (:non-math-pred-readers 12) (:coupleddispoverlapwithmathops 12) (:mio-ops 12) (:op-r2ur 12) (:op-voteu 12) (:bru-ops 12) (:math-with-mma 12))
   )
   :output-pred
   (
    (:fxu-with-imma (:fxu-with-imma 1) (:fmai-ops 1) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:fmai-ops (:fxu-with-imma 1) (:fmai-ops 1) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:fmalite-with-hmma (:fxu-with-imma 5) (:fmai-ops 5) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:op-r2p (:fxu-with-imma 1) (:fmai-ops 1) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:op-r2ur (:fxu-with-imma 2) (:fmai-ops 2) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
   )
   :anti-pred
   (
    (:math-pred-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:non-math-pred-readers (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:mio-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:mio-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:op-r2ur (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:bru-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fmalite-with-hmma 2) (:mio-ops 2) (:op-r2ur 2))
    (:bru-ops (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:math-with-mma (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
    (:op-voteu (:fxu-with-imma 1) (:fmai-ops 1) (:op-r2p 1) (:fmalite-with-hmma 1) (:mio-ops 1) (:op-r2ur 1))
   )
   :true-upred
   (
    (:upred-ops (:vector-inst 6) (:upred-ops 4) (:whole-upred-ops 4) (:udp-ops 11) (:op-uldc 11))
    (:op-ur2up (:vector-inst 6) (:upred-ops 4) (:whole-upred-ops 4) (:udp-ops 11) (:op-uldc 11))
    (:op-voteu (:vector-inst 1) (:upred-ops 1) (:whole-upred-ops 1) (:udp-ops 5) (:op-uldc 5))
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
    (:udp-ops (:upred-ops 1) (:op-voteu 1))
   )
   :op-sets
   (
    (:all-ops "AL2P" "ALD" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BFE" "BFI" "BMMA" "BMOV" "BMSK" "BPT" "BRA" "BREAK" "BREV" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "CCTL" "CCTLL" "CCTLT" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMUL" "DSETP" "ERRBAR" "EXIT" "F2F" "F2F64" "F2FP" "F2I" "F2I64" "FADD" "FADD32I" "FCHK" "FCMP" "FFMA" "FFMA32I" "FLO" "FMNMX" "FMUL" "FMUL32I" "FOOTPRINT" "FRND" "FRND64" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "GETLMEMBASE" "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMMA" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2F" "I2F64" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMADSP" "IMMA" "IMNMX" "IMUL" "IMUL32I" "IPA" "ISBERD" "ISBEWR" "ISCADD" "ISCADD32I" "ISET" "ISETP" "JMP" "JMX" "JMXU" "KIL" "KILL" "LD" "LDC" "LDG" "LDL" "LDS" "LDSM" "LDTRAM" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MATCH" "MEMBAR" "MOV" "MOV32I" "MOVM" "MUFU" "NANOSLEEP" "NOP" "OUT" "P2R" "PIXLD" "PLOP3" "PMTRIG" "POPC" "PRMT" "PSET" "PSETP" "QSPC" "R2P" "R2UR" "RED" "RET" "RPCMOV" "RRO" "S2R" "S2UR" "SEL" "SETCTAID" "SETFPFLAGS" "SETLMEMBASE" "SGXT" "SHF" "SHFL" "SHL" "SHR" "ST" "STG" "STL" "STP" "STS" "SUATOM" "SUCCTL" "SULD" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "UBMSK" "UBREV" "UCLEA" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULDC" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UNPACK" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USGXT" "USHF" "USHL" "USHR" "VABSDIFF" "VABSDIFF4" "VADD" "VILD" "VMAD" "VMNMX" "VOTE" "VOTEU" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "WARPSYNC" "XMAD" "YIELD")
    (:bmov-op "BMOV")
    (:bru-ops "BMOV" "BPT" "BRA" "BREAK" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "EXIT" "JMP" "JMX" "JMXU" "KIL" "KILL" "NANOSLEEP" "RET" "WARPSYNC" "YIELD")
    (:bru-without-bmov "BPT" "BRA" "BREAK" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "EXIT" "JMP" "JMX" "JMXU" "KIL" "KILL" "NANOSLEEP" "RET" "WARPSYNC" "YIELD")
    (:cctl-op "CCTL")
    (:coupleddispoverlapwithmathops "CS2R" "DEPBAR" "LEPC" "NOP" "PMTRIG" "RPCMOV")
    (:fmai-ops "FADD" "FADD32I" "FFMA" "FFMA32I" "FMUL" "FMUL32I" "FSWZADD" "IMAD" "IMAD32I" "IMUL" "IMUL32I" "RRO")
    (:fmai-without-imad "FADD" "FADD32I" "FFMA" "FFMA32I" "FMUL" "FMUL32I" "FSWZADD" "RRO")
    (:fmalite-ops "DADD" "DFMA" "DMUL" "DSETP" "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2")
    (:fmalite-with-hmma "DADD" "DFMA" "DMUL" "DSETP" "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMMA" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2")
    (:fxu-ops "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DEPBAR" "F2FP" "FCMP" "FMNMX" "FSEL" "FSET" "FSETP" "GETFPFLAGS" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMNMX" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "STP" "UNPACK" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:fxu-with-imma "BFE" "BFI" "BMMA" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DEPBAR" "F2FP" "FCMP" "FMNMX" "FSEL" "FSET" "FSETP" "GETFPFLAGS" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMMA" "IMNMX" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "STP" "UNPACK" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:hmma-op "HMMA")
    (:imad-op "IMAD" "IMAD32I" "IMUL" "IMUL32I")
    (:imma-op "BMMA" "IMMA")
    (:math-ops "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMUL" "DSETP" "F2FP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "STP" "UNPACK" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-pred-no-fp16-fp64-ops "BFE" "BFI" "BMSK" "CSET" "CSETP" "CSMTEST" "F2FP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "P2R" "PLOP3" "PRMT" "PSET" "PSETP" "R2P" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "STP" "UNPACK" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-pred-ops "BFE" "BFI" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMUL" "DSETP" "F2FP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "STP" "UNPACK" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:math-with-mma "BFE" "BFI" "BMMA" "BMSK" "CS2R" "CSET" "CSETP" "CSMTEST" "DADD" "DEPBAR" "DFMA" "DMUL" "DSETP" "F2FP" "FADD" "FADD32I" "FCMP" "FFMA" "FFMA32I" "FMNMX" "FMUL" "FMUL32I" "FSEL" "FSET" "FSETP" "FSWZADD" "GETFPFLAGS" "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMMA" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMAD" "IMAD32I" "IMMA" "IMNMX" "IMUL" "IMUL32I" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "NOP" "P2R" "PLOP3" "PMTRIG" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "RRO" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "STP" "UNPACK" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VOTE_VTG" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:mio-cbu-ops "AL2P" "ALD" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BMOV" "BPT" "BRA" "BREAK" "BREV" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "CCTL" "CCTLL" "CCTLT" "ERRBAR" "EXIT" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "I2F" "I2F64" "IMADSP" "IPA" "ISBERD" "ISBEWR" "JMP" "JMX" "JMXU" "KIL" "KILL" "LD" "LDC" "LDG" "LDL" "LDS" "LDSM" "LDTRAM" "MATCH" "MEMBAR" "MOVM" "MUFU" "NANOSLEEP" "OUT" "PIXLD" "POPC" "QSPC" "RED" "RET" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STG" "STL" "STS" "SUATOM" "SUCCTL" "SULD" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD" "WARPSYNC" "YIELD")
    (:mio-fast-ops "AL2P" "BREV" "CCTLT" "ERRBAR" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "I2F" "I2F64" "IMADSP" "LDC" "LDTRAM" "MATCH" "MUFU" "POPC" "SETCTAID" "SETLMEMBASE" "SUATOM" "SUCCTL" "SULD" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD")
    (:mio-ops "AL2P" "ALD" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BREV" "CCTL" "CCTLL" "CCTLT" "ERRBAR" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "I2F" "I2F64" "IMADSP" "IPA" "ISBERD" "ISBEWR" "LD" "LDC" "LDG" "LDL" "LDS" "LDSM" "LDTRAM" "MATCH" "MEMBAR" "MOVM" "MUFU" "OUT" "PIXLD" "POPC" "QSPC" "RED" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STG" "STL" "STS" "SUATOM" "SUCCTL" "SULD" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD")
    (:mio-slow-ops "ALD" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "CCTL" "CCTLL" "IPA" "ISBERD" "ISBEWR" "LD" "LDG" "LDL" "LDS" "LDSM" "MEMBAR" "MOVM" "OUT" "PIXLD" "QSPC" "RED" "S2R" "SHFL" "ST" "STG" "STL" "STS")
    (:op-r2p "R2P")
    (:op-r2ur "R2UR")
    (:op-uldc "ULDC")
    (:op-umov "UMOV")
    (:op-ur2up "UR2UP")
    (:op-voteu "VOTEU")
    (:r2ur-s2ur "R2UR" "S2UR")
    (:udp-ops "R2UR" "S2UR" "UBMSK" "UBREV" "UCLEA" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULDC" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USGXT" "USHF" "USHL" "USHR" "VOTEU")
    (:udp-subset "UBMSK" "UBREV" "UCLEA" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USGXT" "USHF" "USHL" "USHR")
    (:uldc-voteu "ULDC" "VOTEU")
    (:uldc-voteu-umov "ULDC" "UMOV" "VOTEU")
    (:upred-ops "R2UR" "S2UR" "UBMSK" "UBREV" "UCLEA" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "USEL" "USGXT" "USHF" "USHL" "USHR")
    (:vector-inst "PLOP3" "PSETP")
    (:cbu-pipe "BMOV" "BPT" "BRA" "BREAK" "BRX" "BRXU" "BSSY" "BSSY_OLD" "BSYNC" "CALL" "EXIT" "JMP" "JMX" "JMXU" "KIL" "KILL" "NANOSLEEP" "RET" "WARPSYNC" "YIELD")
    (:fe-pipe "CSMTEST" "DEPBAR" "NOP" "PMTRIG" "STP" "VOTE_VTG")
    (:fma64heavy-pipe "DMNMX" "DSET")
    (:fma64lite-pipe "DADD" "DFMA" "DMUL" "DSETP")
    (:fmalighter-pipe "FADD" "FADD32I" "FFMA" "FFMA32I" "FMUL" "FMUL32I" "FSWZADD" "IMAD" "IMAD32I" "IMUL" "IMUL32I" "RRO")
    (:fp16-pipe "HADD2" "HADD2_32I" "HFMA2" "HFMA2_32I" "HMMA" "HMUL2" "HMUL2_32I" "HSET2" "HSETP2")
    (:int-pipe "BFE" "BFI" "BMMA" "BMSK" "CS2R" "CSET" "CSETP" "F2FP" "FCMP" "FMNMX" "FSEL" "FSET" "FSETP" "GETFPFLAGS" "I2I" "I2IP" "IABS" "IADD" "IADD3" "IADD32I" "ICMP" "IDP" "IDP4A" "IMMA" "IMNMX" "ISCADD" "ISCADD32I" "ISET" "ISETP" "LEA" "LEPC" "LOP" "LOP3" "LOP32I" "MOV" "MOV32I" "MOVM" "P2R" "PLOP3" "PRMT" "PSET" "PSETP" "R2P" "RPCMOV" "SEL" "SETFPFLAGS" "SGXT" "SHF" "SHL" "SHR" "UNPACK" "VABSDIFF" "VABSDIFF4" "VADD" "VMAD" "VMNMX" "VOTE" "VSET" "VSETP" "VSHL" "VSHR" "XMAD")
    (:mio-pipe "AL2P" "ALD" "AST" "ATOM" "ATOMG" "ATOMS" "B2R" "BAR" "BREV" "CCTL" "CCTLL" "CCTLT" "ERRBAR" "F2F" "F2F64" "F2I" "F2I64" "FCHK" "FLO" "FOOTPRINT" "FRND" "FRND64" "GETLMEMBASE" "I2F" "I2F64" "IMADSP" "IPA" "ISBERD" "ISBEWR" "LD" "LDC" "LDG" "LDL" "LDS" "LDSM" "LDTRAM" "MATCH" "MEMBAR" "MUFU" "OUT" "PIXLD" "POPC" "QSPC" "RED" "S2R" "SETCTAID" "SETLMEMBASE" "SHFL" "ST" "STG" "STL" "STS" "SUATOM" "SUCCTL" "SULD" "SURED" "SUST" "TEX" "TEXS" "TLD" "TLD4" "TLD4S" "TLDS" "TMML" "TXA" "TXD" "TXQ" "VILD")
    (:udp-pipe "R2UR" "S2UR" "UBMSK" "UBREV" "UCLEA" "UFLO" "UIADD3" "UIADD3.64" "UIMAD" "UISETP" "ULDC" "ULEA" "ULOP" "ULOP3" "ULOP32I" "UMOV" "UMOV32I" "UP2UR" "UPLOP3" "UPOPC" "UPRMT" "UPSETP" "UR2UP" "USEL" "USGXT" "USHF" "USHL" "USHR" "VOTEU")
   ))
  :rows
  (
   (:fxu-ops (:x 6 2 1 "FXU" :docsass))
   (:fmai-without-imad (:x 4 2 1 "FMAI" :docsass))
   (:imad-op (:x 6 2 1 "FMAI" :docsass))
   (:fmalite-ops (:x 9 2 1 "FMALITE" :docsass))
   (:hmma-op (:x 22 2 1 "FMALITE" :docsass))
   (:imma-op (:x 10 2 1 "FXU" :docsass))
   (:mio-cbu-ops (:x 2 2 1 "MIO" :est))
   (:udp-subset (:x 4 2 1 "UDP" :est))
   (:r2ur-s2ur (:x 2 2 1 "UDP" :est))
   (:uldc-voteu-umov (:x 5 2 1 "UDP" :est))
   (:mio-fast-ops (:x 16 4 1 "MIO" :est))
   (:mio-slow-ops (:x 20 8 1 "MIO" :est))
   (:bru-ops (:x 4 2 1 "CBU" :est))
  ))
