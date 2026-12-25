;;;; shader_hosts.lisp - verify sm86-define-spv host selection for current build :mode.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nvsass)

(test-check-spv-hosts "sm86-spv" '(isel::sm86-define-spv))
