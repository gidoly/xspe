;;;; cost.lisp - declarative Cell Broadband Engine PPU (PPE) cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Models the Cell PPE (64-bit PowerISA 2.02 + VMX at 3.2 GHz, dual-issue in-order,
;;;; two SMT threads, 32 KiB L1I + 32 KiB L1D + 512 KiB L2 + 256 MiB XDR main RAM).
;;;; Pipeline latencies and issue ports follow [CBEPH] (Cell Broadband Engine Programming
;;;; Handbook, PPE Execution Pipeline); interconnect latencies, streaming bandwidths, and
;;;; in-order effective IPC are calibrated against real 2006 Cell BE hardware measurements
;;;; captured via the 79.8 MHz PowerPC timebase (mftb).
;;;;
;;;; Instruction cost classes are derived automatically from DEFINSN metadata and
;;;; semantics via DERIVE-INSN-COST-CLASS (src/core/cost/derive.lisp), keeping only
;;;; genuine Cell PPE microarchitectural pipeline exceptions in *PPC-COST-EXCEPTIONS*.
;;;; Registering CELL-PPU preserves the build's *COST-CPU* and records the Cell PPU
;;;; model in *PPC-COST*.

(in-package :isa.ppc)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *ppc-cost* nil "the Cell PPU cost model symbol (CELL-PPU)")

  (defun register-ppc-cost (name unit doc props base-rows &optional extra-aliases)
    "Register a PPC cost model in core without clobbering the build's *COST-CPU*."
    (let ((cpu *cost-cpu*)
          (rows (derive-cpu-cost-rows base-rows :extra-aliases extra-aliases :derived-src nil)))
      (core::register-cost-model name :ppc :cpu unit doc props rows)
      (setq *cost-cpu* cpu *ppc-cost* name)
      name))

  (register-ppc-cost
   'cell-ppu :cycle
   "Cell Broadband Engine PPE (64-bit PowerPC + VMX, 3.2 GHz, dual-issue in-order, 32 KiB L1 / 512 KiB L2 / 256 MiB XDR)"
   '(:clock-mhz 3200
     :cores 1
     :smt-threads 2
     :issue-width 2
     :in-order t
     :features ("ppc64" "vmx" "fsqrt")
     ;; Memory hierarchy capacities and access latencies ([CBEPH])
     :l1i-bytes 32768
     :l1d-bytes 32768
     :l2-bytes 524288
     :xdr-bytes 268435456
     :cache-line-bytes 128
     :l1-hit-cycles 2
     :l2-hit-cycles 24
     :xdr-miss-cycles 280
     :xdr-peak-mbps 25600
     ;; Real 79.8 MHz mftb silicon calibration: single-PPE VMX 2 MiB XDR stream = 1.18 GB/s
     :xdr-stream-mbps 1200
     ;; 23-stage in-order PPE effective IPC (milli-IPC) calibrated from W1 scalar (374.8 ns / 356 insns)
     ;; and W2 VMX (30,965 ns / 24,584 insns + L2 misses): ~0.30-0.33 IPC
     :in-order-ipc-milli 330
     ;; Control-flow and OS penalties (23-stage in-order pipeline; [CBEPH], unverified section)
     :branch-mispredict-cycles 23
     ;; Store-to-load forwarding (LHS) stall when 8-byte std feeds 16-byte lvx or stvx feeds ld
     ;; ([CBEPH], *(unverified: to be measured on console)*)
     :lhs-stall-cycles 40
     :branch (:miss 23 :taken nil :expects :learns :hint :in-word
              :miss-source :documented :taken-source :unknown
              :ref "[CBEPH] (23-stage PPE pipeline, unverified section)")
     :syscall-cycles 1600
     :dispatch-overhead-ns 40
     ;; Cross-domain transfer & sync parameters (79.8 MHz mftb real-silicon calibrated)
     ;; PPU<->SPU mailbox kickoff+wait round-trip measured 1,568 ns (1,887.1 - 319.2 ns) -> 785 ns one-way
     :spu-mbox-kick-ns 785
     :spu-signal-ns 110
     :rsx-fifo-write-ns 80
     ;; Real-silicon 64 KiB uncached PPE GDDR3 readback measured 8,592.4 us (7.63 MB/s)
     :gddr3-read-mbps 8
     :gddr3-write-mbps 4000
     :gddr3-read-setup-ns 350
     ;; Domain descriptor for heterogeneous DAG solvers
     :domain :ppu
     :capabilities (:scalar :control :branch :syscall :vmx :dma-kick :fifo-write :coherent-xdr)
     :local-memory :l2
     :local-capacity-bytes 524288
     :backing-memory :xdr)
   '(;; Fixed-point unit (FXU) & branch unit (BRU)
     (:alu      (:x 2    1.0    1 "FXU"   :cbeph))
     (:mul      (:x 9    2.0    1 "FXU"   :cbeph))
     (:mulh     (:x 11   4.0    1 "FXU"   :cbeph))
     (:div32    (:x 36   36.0   1 "FXU"   :cbeph))
     (:div64    (:x 68   68.0   1 "FXU"   :cbeph))
     (:branch   (:x 2    1.0    1 "BRU"   :cbeph))
     (:syscall  (:x 1600 1600.0 1 "BRU"   :est))
     ;; Load/store unit (LSU): L1 hit latency; L2/XDR misses priced separately
     (:load     (:x 2    1.0    1 "LSU"   :cbeph))
     (:store    (:x 1    1.0    1 "LSU"   :cbeph))
     (:atomic   (:x 30   24.0   1 "LSU"   :est))
     ;; Scalar floating-point unit (FPU: 10-cycle pipeline, unpipelined div/sqrt)
     (:fadd     (:x 10   1.0    1 "FPU"   :cbeph))
     (:fdiv32   (:x 56   56.0   1 "FPU"   :cbeph))
     (:fdiv64   (:x 74   74.0   1 "FPU"   :cbeph))
     (:libm     (:x 48   32.0   1 "FPU"   :est))
     ;; VMX / AltiVec unit (VXU: 128-bit 4x32-bit, simple / complex / permute / FP)
     (:valu     (:x 2    1.0    1 "VSFX"  :cbeph))
     (:vcomplex (:x 7    1.0    1 "VCFX"  :cbeph))
     (:vperm    (:x 2    1.0    1 "VPERM" :cbeph))
     (:vfadd    (:x 12   1.0    1 "VFP"   :cbeph))
     (:vload    (:x 3    1.0    1 "LSU"   :cbeph))
     (:vstore   (:x 2    1.0    1 "LSU"   :cbeph)))
   '((:alu :shift :bitcnt)
     (:fadd :fmul :fma :cvt-f2i :cvt-i2f)
     (:vfadd :vfmul :vfma)))

  ;; Core kind -> Cell PPU class mapping (128-bit VMX where vectorizable, else scalar)
  (defcostkinds :ppc
    :widths ((:x 128 "vmx"))
    :vector-files (vr)
    :rows ((:alu :valu 32) (:setcc :valu 32) (:shift :valu 32)
           (:mul :vcomplex 32) (:mulh :mulh nil)
           (:div32 :div32 nil) (:div64 :div64 nil) (:bitcnt :bitcnt nil)
           (:load :vload 32) (:store :vstore 32) (:branch :branch nil)
           (:fadd :vfadd 32) (:fmul :vfmul 32) (:fma :vfma 32)
           (:fdiv32 :fdiv32 nil) (:fdiv64 :fdiv64 nil)
           (:fsqrt32 :fsqrt32 nil) (:fsqrt64 :fsqrt64 nil)
           (:fminmax :vfadd 32) (:fcmp :vfadd 32)
           (:fcvt :vfadd 32) (:cvt-f2i :vfadd 32) (:cvt-i2f :vfadd 32)
           (:fround :vfadd 32) (:libm :libm nil)))

  ;; Genuine Cell PPE microarchitectural pipeline exceptions where silicon differs
  ;; from pure DEFINSN semantics:
  ;;   - MULLD: 64-bit integer multiply runs on the 11-cycle / 4-rtp MULH pipe (MULHW/U run on 9-cycle MUL)
  ;;   - FRES/FRSQRTE: scalar FP estimates run on the 10-cycle FPU pipe (not 56-cycle FDIV from NaN/Inf/0 helper)
  ;;   - MFSPR/MFTB: emulator ppu-fast-timebase host-TSC scaling multiply is not a hardware FXU multiply
  ;;   - VSUM*: horizontal vector sums execute on the 7-cycle VCFX pipe despite only adding
  ;;   - VREFP/VRSQRTEFP/VEXPTEFP/VLOGEFP: VMX FP estimates run on the 12-cycle VFP pipe (not scalar FDIV)
  ;;   - VSL/VSR/VSLO/VSRO/VSLDOI & saturating/pixel VPK*/VUPK*PX: execute on Cell PPE's 2-cycle VPERM pipe ([CBEPH])
  ;;   - LVLX/LVRX*/LVSL/LVSR: unaligned vector loads & shift-control vector generators execute on LSU (:vload)
  (defparameter *ppc-cost-exceptions*
    '((mulld . :mulh) (mulhw . :mul) (mulhwu . :mul)
      (fres . :fadd) (frsqrte . :fadd)
      (mfspr . :alu) (mftb . :alu)
      (vsum4ubs . :vcomplex) (vsum4sbs . :vcomplex) (vsum4shs . :vcomplex)
      (vsum2sws . :vcomplex) (vsumsws . :vcomplex)
      (vrefp . :vfma) (vrsqrtefp . :vfma) (vexptefp . :vfma) (vlogefp . :vfma)
      (vsl . :vperm) (vsr . :vperm) (vslo . :vperm) (vsro . :vperm) (vsldoi . :vperm)
      (vpkuhus . :vperm) (vpkuwus . :vperm) (vpkshus . :vperm) (vpkswus . :vperm)
      (vpkshss . :vperm) (vpkswss . :vperm) (vpkpx . :vperm)
      (vupkhpx . :vperm) (vupklpx . :vperm)
      (lvsl . :vload) (lvsr . :vload)
      (lvlx . :vload) (lvlxl . :vload) (lvrx . :vload) (lvrxl . :vload)))

  (defparameter *ppc-syscall-ops* '("LV2-SYSCALL" "SC64-ACTION")
    "PPU-specific syscall hooks recognized by DERIVE-INSN-COST-CLASS.")

  (defun ppc-insn-class (insn)
    "Classify a PPU instruction (symbol or insn-info) into a CELL-PPU cost class
     automatically from DEFINSN metadata/semantics and *PPC-COST-EXCEPTIONS*."
    (values (derive-insn-cost-class insn 'cell-ppu :isa 'ppu
                                    :exceptions *ppc-cost-exceptions*
                                    :ignore-kinds '(:setcc :shift)
                                    :fp-files '(fpr)
                                    :syscall-ops *ppc-syscall-ops*
                                    :empty-class :alu)))

  (defun ppc-insn-cost (insn &optional (model 'cell-ppu))
    "-> (values cost-entry class) for PPU instruction INSN under MODEL (default CELL-PPU)."
    (let ((ppc-p (eq (costm-isa (find-cost-model model)) :ppc)))
      (derive-insn-cost insn model :isa 'ppu
                        :exceptions (and ppc-p *ppc-cost-exceptions*)
                        :ignore-kinds (and ppc-p '(:setcc :shift))
                        :fp-files (and ppc-p '(fpr))
                        :syscall-ops *ppc-syscall-ops*
                        :empty-class (and ppc-p :alu))))

  (defun ppc-insn-cost-units (insn &optional (model 'cell-ppu))
    "INSN's integer matcher price (COST-UNITS) under MODEL (default CELL-PPU)."
    (cost-units (ppc-insn-cost insn model)))

  (defun ppc-working-set-latency-cycles (bytes &optional (model 'cell-ppu))
    "Effective PPU load latency in cycles for WORKING-SET BYTES (L1 <= 32 KiB, L2 <= 512 KiB, else XDR)."
    (let ((props (costm-props (find-cost-model model))))
      (cond ((<= bytes (getf props :l1d-bytes)) (getf props :l1-hit-cycles))
            ((<= bytes (getf props :l2-bytes)) (getf props :l2-hit-cycles))
            (t (getf props :xdr-miss-cycles)))))

  (defun ppc-gddr3-transfer-ns (bytes &key (direction :read) (model 'cell-ppu))
    "Nanoseconds for PPU direct access to RSX GDDR3 VRAM (readback measured 7.63 MB/s uncached on silicon)."
    (if (<= bytes 0)
        0
        (let* ((props (costm-props (find-cost-model model)))
               (mbps (if (eq direction :read)
                         (getf props :gddr3-read-mbps)
                         (getf props :gddr3-write-mbps)))
               (setup (if (eq direction :read) (getf props :gddr3-read-setup-ns) 80)))
          (+ setup (ceiling (* bytes 1000) mbps)))))

  (defun ppc-work-cost-ns (&key (ops '((:alu . 1))) (items 1) (working-set-bytes 0)
                                (vectorizable-p nil) (branch-mispredicts 0) (syscalls 0)
                                (mem-bytes 0) (gddr3-read-bytes 0) (gddr3-write-bytes 0)
                                (model 'cell-ppu))
    "Total estimated PPU execution time in nanoseconds from declarative CELL-PPU facts:
     compute (scalar or 4-lane VMX) + cache-tier miss penalty + branch mispredicts +
     syscalls + XDR streaming + RSX GDDR3 read/write penalties."
    (let* ((m (find-cost-model model))
           (props (costm-props m))
           (mhz (getf props :clock-mhz))
           (issue-w (getf props :issue-width))
           (cycles-per-item 0.0d0))
      (dolist (op ops)
        (let* ((kind (car op))
               (cnt (cdr op))
               (u (if vectorizable-p
                      (multiple-value-bind (v why) (cost-kind-units m kind)
                        (declare (ignore why))
                        (or v 1.0d0))
                      (let ((e (cost-class-entry m kind)))
                        (if e (float (cost-rtp e) 1d0) 1.0d0)))))
          ;; Dual-issue in-order scalar gets modest ILP (~1.35x); VMX is single-pipe per unit
          (let ((eff (if vectorizable-p u (/ u (min 1.35d0 (float issue-w 1d0))))))
            (incf cycles-per-item (* cnt eff)))))
      (let* ((compute-cycles (ceiling (* items cycles-per-item)))
             ;; Cache-line miss latency scaled by working-set tier above L1
             (lines (ceiling (max 0 mem-bytes) (getf props :cache-line-bytes)))
             (mem-lat (ppc-working-set-latency-cycles working-set-bytes m))
             (miss-cycles (if (> working-set-bytes (getf props :l1d-bytes))
                              (* lines (max 0 (- mem-lat (getf props :l1-hit-cycles))))
                              0))
             ;; Sustained XDR bandwidth floor when streaming past L2
             (xdr-stream-ns (if (and (> working-set-bytes (getf props :l2-bytes)) (> mem-bytes 0))
                                (ceiling (* mem-bytes 1000) (getf props :xdr-stream-mbps))
                                0))
             (br-cycles (* branch-mispredicts (getf props :branch-mispredict-cycles)))
             (sys-cycles (* syscalls (getf props :syscall-cycles)))
             (total-cycles (+ compute-cycles miss-cycles br-cycles sys-cycles))
             (cpu-ns (max xdr-stream-ns (ceiling (* total-cycles 1000) mhz)))
             (gddr3-ns (+ (ppc-gddr3-transfer-ns gddr3-read-bytes :direction :read :model m)
                          (ppc-gddr3-transfer-ns gddr3-write-bytes :direction :write :model m))))
        (+ (getf props :dispatch-overhead-ns) cpu-ns gddr3-ns)))))
