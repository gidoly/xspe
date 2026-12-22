;;;; package.lisp - the ISA.PM4 package: the command processor of the PS4's GPU (Liverpool, gfx7), as an ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.pm4
  (:use :cl :core :lib)
  (:export
    ;; memory layouts (tile.lisp)
    #:tile-offset #:tile-pitch-align #:tile-height-align #:tile-mode-array-mode
    ;; formats (format.lisp), images and draw state (derive.lisp)
    #:gcn-texture-format #:gcn-format-block-side #:gcn-format-bytes #:gcn-derive-image
    #:pm4-index #:pm4-texture-geometry #:pm4-depth-clear-aspects #:pm4-ps-cntl-fill #:pm4-user-sgprs
    #:pm4-rdna-derive-image #:pm4-rdna-derive-target #:pm4-rdna-derive-viewport
    ;; the machine (state.lisp)
    #:lvp #:make-lvp #:*lvp* #:lvp-regs #:lvp-gfx #:lvp-status #:lvp-packets #:lvp-draws #:lvp-dispatches
    #:lvp-unknown #:lvp-irq #:lvp-irq-count #:lvp-eop-count #:lvp-waits-failed #:lvp-last-op
    #:lvp-index-base #:lvp-index-size #:lvp-index-type #:lvp-instances #:lvp-draw-count #:lvp-draw-index #:lvp-draw-first
    #:lvp-dispatch-x #:lvp-dispatch-y #:lvp-dispatch-z #:lvp-indirect-base #:lvp-refused #:lvp-event-count #:lvp-ib-depth #:lvp-clock
    #:pm4-reset #:pm4-clear-state #:pm4-meta-cleared #:pm4-meta-take #:pm4-event #:pm4-reg #:+pm4-event-draw+ #:+pm4-event-dispatch+ #:+pm4-event-eop+ #:+pm4-event-userdata+ #:+reg-userdata-2+ #:+reg-userdata-3+ #:lvp-userdata #:lvp-eop-context
    #:+lvp-ok+ #:+lvp-error+ #:+irq-eop+ #:+irq-flip+
    ;; the packets (packet.lisp, run.lisp)
    #:pm4-run #:pm4-header #:pm4-nop-header #:pm4-op-name #:pm4-decode #:pm4-execute
    ;; registers (regs.lisp)
    #:+reg-config+ #:+reg-sh+ #:+reg-context+ #:+reg-uconfig+))
