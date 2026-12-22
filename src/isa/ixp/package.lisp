;;;; package.lisp - package ISA.IXP: Intel IXP2400/IXP2800 Microengine v2 state and semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ixp
  (:use :cl :core)
  (:export
    #:ixp #:make-ixp #:ixp-p
    #:ixp-ctx #:ixp-ctx-enables #:ixp-ctx-pc #:ixp-ctx-sig #:ixp-ctx-wait
    #:ixp-gpra #:ixp-gprb
    #:ixp-sram-rd #:ixp-sram-wr #:ixp-dram-rd #:ixp-dram-wr
    #:ixp-nn #:ixp-nn-get-ptr #:ixp-nn-put-ptr
    #:ixp-lmem #:ixp-lm-addr
    #:ixp-cam-tag #:ixp-cam-state #:ixp-cam-lru
    #:ixp-crc-rem #:ixp-mul-lo #:ixp-mul-hi
    #:ixp-cc-z #:ixp-cc-n #:ixp-cc-c #:ixp-cc-v
    #:ixp-pc #:ixp-npc #:ixp-halted #:ixp-steps #:ixp-exc #:ixp-fault
    #:ixp2400 #:ixp2800 #:ixp-prop #:ixp-model-has
    #:+bank-a+ #:+bank-b+ #:+bank-none+
    #:+bank-sram-rd+ #:+bank-sram-wr+ #:+bank-dram-rd+ #:+bank-dram-wr+ #:+bank-nn+
    #:+addr-rel+ #:+addr-abs+
    #:+exc-none+ #:+exc-lmem-range+ #:+exc-sram-range+ #:+exc-dram-range+
    #:+exc-scratch-range+ #:+exc-refused+ #:+exc-ctx-range+
    #:+scratch-base+ #:+scratch-bytes+ #:+sram-base+ #:+sram-bytes+ #:+dram-base+ #:+dram-bytes+
    #:+alu-b+ #:+alu-not-b+ #:+alu-add+ #:+alu-sub+ #:+alu-rsub+
    #:+alu-adc+ #:+alu-sbb+ #:+alu-and+ #:+alu-or+ #:+alu-xor+
    #:+alu-and-not+ #:+alu-not-and+ #:+alu-add16+ #:+alu-add-sat+
    #:+alu-popcount+ #:+alu-ffs+
    #:+shf-none+ #:+shf-lsl+ #:+shf-lsr+ #:+shf-asr+ #:+shf-ror+
    #:+crc-32-be+ #:+crc-32-le+ #:+crc-ccitt+
    #:+br-always+ #:+br-eq0+ #:+br-ne0+ #:+br-lt0+ #:+br-ge0+ #:+br-cs+ #:+br-cc+
    #:ixp-reset #:ixp-gpr-get #:ixp-gpr-set
    #:ixp-byte #:ixp-set-byte #:ixp-word32 #:ixp-set-word32
    #:ixp-immed #:ixp-immed-w0 #:ixp-immed-w1 #:ixp-immed-byte
    #:ixp-alu-shf #:ixp-ld-field #:ixp-mul-32x32
    #:ixp-cam-clear #:ixp-cam-write #:ixp-cam-lookup
    #:ixp-crc-init #:ixp-crc-step
    #:ixp-lmem-read #:ixp-lmem-write
    #:ixp-sram-read #:ixp-sram-write #:ixp-dram-read #:ixp-dram-write
    #:ixp-nn-put #:ixp-nn-get
    #:ixp-ctx-signal #:ixp-br-cond #:ixp-br-bit
    #:ixp-ctx-arb #:ixp-ctx-arb-kill #:ixp-ctx-set-pc
    #:ixp-decode #:ixp-execute))
