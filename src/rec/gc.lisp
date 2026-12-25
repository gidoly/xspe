;;;; gc.lisp - the GameCube's and the Wii's PowerPC recompiled: the machine's facts (guest.lisp, DEFINE-REC-MACHINE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun gc-rec-step (cpu cpi)
  "step one interpreted instruction from the recompiler; bill to :step (no-op when already in :step)"
  (declare (type isa.ppc::ppu cpu) (type u32 cpi))
  (lib:with-time-bucket-void (:step)
    (if (= *rec-enabled* 0)
        (sys.gc::gc-interp-step cpu cpi)
        (sys.gc::gc-step-one cpu cpi)))
  nil)

(define-rec-machine :sys.gc isa.ppc::ppu
  :step ppu-step :steps sys.gc::gc-steps :insns sys.gc::*insns* :entries :guest
  :clock (:one gc-rec-step :each cpi :now sys.gc::*now* :next-event sys.gc::*next-event*
          :limit sys.gc::*insn-limit* :wait-turns sys.gc::gc-wait-try :links (not (rec-i386-p)))
  :takes sys.gc::cpu-exception
  :pending ((/= sys.gc::*gc-stop* 0) (sys.gc::interrupt-due-p cpu))
  ;; the BATs: 128 KiB is their smallest block. Native loads and stores reach MEM1 through both views (ppc.lisp)
  :translate (:by isa.ppc:ppc-translate :reads isa.ppc::bat-reads :grain #x20000
              :native (and (fboundp 'rec-emit-window-access) (not (rec-i386-p))))
  ;; what GX keeps on the GPU of a copy is written back before code is read there
  :touch (isa.gx:gx-touch sys.gc::*gx* p 4))

(defun sys.gc::gc-run-bucket ()
  "the time bucket that GC-RUN bills CPU execution to: :cpu when JIT is active, :step under --interp"
  (if (= *rec-enabled* 0) lib:+tb-step+ lib:+tb-cpu+))

(rec-ppu-guest (rec-host-tilings 'isa.ppc::ppu))
