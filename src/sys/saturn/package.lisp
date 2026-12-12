;;;; package.lisp - the SYS.SATURN package: dual SH-2, SCU, SMPC, VDP1/VDP2 and binary/ELF loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.saturn
  (:use :cl :core :lib :isa.sh)
  (:export
    ;; CPUs and clock (sched.lisp, loop.lisp)
    #:*msh2* #:*ssh2* #:*active-sh2* #:*ssh2-on*
    #:*now* #:*insns* #:*frames* #:*scanline* #:*frame-limit* #:*insn-limit* #:*saturn-stop*
    #:+cpu-hz+ #:+line-cycles+ #:+lines-per-frame+
    #:saturn-clock-usec #:saturn-reset #:saturn-step #:saturn-run-frame #:saturn-run
    ;; memory backing addresses (sched.lisp, bus.lisp)
    #:+bios-base+ #:+wraml-base+ #:+wramh-base+ #:+vdp1-vram+ #:+vdp1-fb+
    #:+vdp2-vram+ #:+vdp2-cram+ #:+scsp-ram+ #:+bup-ram+ #:+screen+
    #:sat-read8 #:sat-read16 #:sat-read32 #:sat-write8 #:sat-write16 #:sat-write32
    #:sat-peek32 #:*sat-unmapped*
    ;; SCU & SMPC (scu.lisp)
    #:*scu-ist* #:*scu-ims* #:*scu-dma-count* #:*smpc-pad1*
    #:scu-raise-irq #:scu-read32 #:scu-write32 #:smpc-read8 #:smpc-write8
    ;; VDP1 / VDP2 & picture (vdp.lisp, present.lisp)
    #:*screen-w* #:*screen-h* #:*vdp1-cmds-run* #:*vdp2-tvmd*
    #:saturn-size #:screen-pixel #:saturn-frame-hash #:saturn-show #:saturn-frame #:*hash-every*
    ;; loader (loader.lisp)
    #:*sat-entry* #:*sat-load-addr* #:*sat-image-kind*
    #:saturn-load-bytes #:saturn-load-file #:saturn-boot))
