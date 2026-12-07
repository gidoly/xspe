;;;; package.lisp - the ISA.DX12 package: Direct3D 12 GPU host described as an ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.dx12
  (:use :cl :core)
  (:export
    ;; registry, commands, formats, and limits (registry.lisp)
    #:dx12-value #:dx12-find-type #:dx12-find-value #:dx12-find-member
    #:dx12-find-command #:dx12-find-format
    #:dx12-limit #:dx12-feature #:dx12-feature-level-at-least
    #:*dx12-types* #:*dx12-type-list* #:*dx12-commands* #:*dx12-command-list*
    #:*dx12-formats* #:*dx12-limits* #:*dx12-features*
    ;; C ABI struct/union layouts (layout.lisp)
    #:dx12-layout #:dx12-sizeof #:dx12-offsetof
    ;; DXGI formats as core texel formats (format.lisp)
    #:dx12-plan #:dx12-guest-formats #:dx12-format-of #:dx12-format-transform
    #:dx12-format-host-bytes #:dx12-texture-channel #:dx12-repack
    #:dx12-srgb-format #:dx12-depth-format-p #:dx12-format-report))
