;;;; package.lisp - package definition for Transmeta Crusoe VLIW ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.crusoe
  (:use :cl :core)
  (:export
   ;; State & model
   #:crusoe #:crusoe-cpu #:make-crusoe-cpu
   #:crusoe-r #:crusoe-shadow #:crusoe-f #:crusoe-sr
   #:crusoe-pc #:crusoe-npc #:crusoe-branch-taken
   #:crusoe-mem #:crusoe-mem-size
   #:crusoe-flag-kind #:crusoe-flag-a #:crusoe-flag-b
   #:crusoe-qcarry #:crusoe-qpublished
   #:crusoe-sb-addr #:crusoe-sb-val #:crusoe-sb-space #:crusoe-sb-width #:crusoe-sb-count
   #:crusoe-psr-cells #:crusoe-exc #:crusoe-exc-arg #:crusoe-stop
   #:crusoe-models

   ;; Helpers & execution
   #:crusoe-mem-r8 #:crusoe-mem-w8 #:crusoe-mem-r16 #:crusoe-mem-w16
   #:crusoe-mem-r32 #:crusoe-mem-w32
   #:crusoe-get-r #:crusoe-set-r #:crusoe-sr-read #:crusoe-sr-write
   #:crusoe-commit #:crusoe-rollback #:crusoe-flush-sb #:crusoe-cond-p #:crusoe-divstep
   #:crusoe-start #:crusoe-reset #:crusoe-step #:crusoe-run
   #:crusoe-slot-word #:crusoe-decode #:crusoe-execute
   #:crusoe-exec-alu #:crusoe-exec-lsu #:crusoe-exec-bru

   ;; Encoders, packers & metadata
   #:crusoe-enc-alu #:crusoe-enc-alu-imm #:crusoe-enc-lsu
   #:crusoe-enc-bru-direct #:crusoe-enc-bru-indirect #:crusoe-enc-bru-ret
   #:crusoe-nop-alu #:crusoe-nop-lsu
   #:crusoe-pack-t0 #:crusoe-pack-t0-imm32 #:crusoe-pack-t1
   #:crusoe-pack-t2 #:crusoe-pack-t2-imm32 #:crusoe-pack-t3
   #:crusoe-emit-u32 #:crusoe-emit-t0 #:crusoe-emit-t0-imm32
   #:crusoe-emit-t1 #:crusoe-emit-t2 #:crusoe-emit-t2-imm32 #:crusoe-emit-t3
   #:*crusoe-opcodes* #:defcrusoe

   ;; Architectural constants
   #:+exc-none+ #:+exc-illegal+ #:+exc-trap+ #:+exc-rollback+ #:+exc-unimplemented+
   #:+reg-sp+ #:+reg-sink+ #:+reg-zero+
   #:+flag-none+ #:+flag-sub+ #:+flag-and+
   #:+cond-o+ #:+cond-no+ #:+cond-b+ #:+cond-nb+
   #:+cond-eq+ #:+cond-ne+ #:+cond-be+ #:+cond-nbe+
   #:+cond-s+ #:+cond-ns+ #:+cond-pe+ #:+cond-po+
   #:+cond-lt+ #:+cond-ge+ #:+cond-le+ #:+cond-gt+
   #:+sel-x86+ #:+sel-86a+ #:+sel-io+ #:+sel-p95+ #:+sel-ld+ #:+sel-psr+
   #:+sel-store+ #:+sel-buffered+ #:+sel-mapped+
   #:+bru-ret+ #:+bru-ret-c1+ #:+bru-ret-c3+ #:+bru-jmp+ #:+bru-br5+ #:+bru-br7+
   #:+slot-alu0+ #:+slot-alu1+ #:+slot-lsu+ #:+slot-bru+))
