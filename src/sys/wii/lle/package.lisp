;;;; package.lisp - the SYS.WII.LLE package: Starlet (ARM926EJ-S) LLE foundation for the Wii.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.wii.lle
  (:use :cl :core :lib :isa.a32 :sys.gc)
  (:export
   ;; Memory map constants
   #:+starlet-sram-size+ #:+starlet-boot0-size+ #:+starlet-sram-base+
   #:+starlet-high-base+ #:+starlet-hw-base+ #:+starlet-hw-mirror+
   ;; Starlet CPU & counters
   #:*starlet* #:*starlet-insns* #:*starlet-unmapped* #:*starlet-mmu-faults*
   ;; Starlet MMU / TLB helpers
   #:starlet-tlb-flush #:starlet-mmu-translate #:starlet-mmu-translate-access
   ;; Starlet SRAM / boot0 / IRQ / step helpers
   #:starlet-reset #:starlet-update-irqs
   #:starlet-load-boot0 #:starlet-boot0-write32
   #:starlet-set-otp-word #:starlet-set-seeprom-word #:starlet-nand-poke8 #:starlet-sdhc-poke8
   #:starlet-sram-read32 #:starlet-sram-write32
   #:starlet-step #:starlet-set-ipc-lle #:starlet-step-dual))
