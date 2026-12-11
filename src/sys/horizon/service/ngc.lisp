;;;; ngc.lisp - ngc:u and ngct:u: the profanity filters, with no word list.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]; as
;;;; commit b1f75bf5 has it, before ScarletNX answered nn::ngc natively),
;;;; which is ported from Eden (src/core/hle/service/ngc/ngc.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2023 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's ngc.swipc first declared them (src/sys/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * The system has no word list (no NG word data archive is read), so
;;;;     no text has a word to filter.
;;;;   * ngc:u: GetContentVersion is 1. Check and Check2 find nothing (0).
;;;;     Mask and Mask2 mask nothing (a count of 0) and give the text back,
;;;;     as many bytes as the text and the output buffer both hold.
;;;;   * ngct:u: Match matches nothing. Filter gives the text back the same
;;;;     way.

(in-package :sys.horizon.service)

(defconstant ngc-content-version 1)

(defun ngc-copy (from from-size to to-size)
  "the text at FROM back to TO, as many bytes as both hold"
  (declare (type (unsigned-byte 64) from from-size to to-size))
  (when (and (/= from 0) (/= to 0))
    (dotimes (i (min from-size to-size))
      (ww8 (+ to i) (wr8 (+ from i)))))
  rc-ok)

(defipc-command "nn::ngc::detail::IService" 0 "GetContentVersion"
  :outs ((version u32))
  (setq version ngc-content-version) rc-ok)

(defipc-command "nn::ngc::detail::IService" 1 "Check"
  :args ((languages u32) (option "nn::ngc::detail::ProfanityFilterOption"))
  :buffers ((text #x5))
  :outs ((found u32))
  (setq found 0) rc-ok)

(defipc-command "nn::ngc::detail::IService" 2 "Mask"
  :args ((languages u32) (option "nn::ngc::detail::ProfanityFilterOption"))
  :buffers ((text #x5) (masked #x6))
  :outs ((count u32))
  (setq count 0) (ngc-copy text text-size masked masked-size))

(defipc-command "nn::ngc::detail::IService" 3 "Reload"
  rc-ok)

(defipc-command "nn::ngc::detail::IService" 4 "Check2"
  :args ((languages u32) (option "nn::ngc::detail::ProfanityFilterOption"))
  :buffers ((text #x5))
  :outs ((found u32))
  (setq found 0) rc-ok)

(defipc-command "nn::ngc::detail::IService" 5 "Mask2"
  :args ((languages u32) (option "nn::ngc::detail::ProfanityFilterOption"))
  :buffers ((text #x5) (masked #x6))
  :outs ((count u32))
  (setq count 0) (ngc-copy text text-size masked masked-size))

(defipc-command "nn::ngct::detail::IService" 0 "Match"
  :buffers ((text #x9))
  :outs ((matched b8))
  (setq matched 0) rc-ok)

(defipc-command "nn::ngct::detail::IService" 1 "Filter"
  :buffers ((text #x9) (filtered #xA))
  (ngc-copy text text-size filtered filtered-size))

;;; ---- promoted ngc family commands [UNVERIFIED] --------------------------------------------

(defipc-interface "nn::ngc::t::detail::IService" :prefix "si-ngc-iservice" :fallback "stub_ok")

(defipc-command "nn::ngc::t::detail::IService" 0 "Match"
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ngc::t::detail::IService" 1 "Filter"
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)
