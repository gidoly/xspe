;;;; nsd.lisp - nsd:u and nsd:a: placeholder FQDN expansion and retail network environment.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/network/dns.c at 3e55ae453d ([SCARLETNX]),
;;;; which is ported from Eden (src/core/hle/service/sockets/nsd.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project, GPL-3.0-or-later
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project, GPL-2.0-or-later
;;;;
;;;; Each command is declared here (DEFIPC-COMMAND) as ScarletNX's dns.swipc
;;;; first declared it; nn::nsd::detail::IManager lives in
;;;; src/sys/horizon/ipc/ifaces.lisp with :ptrbuf 0 (nsd's server has no
;;;; pointer buffer, so AutoSelect buffers go through A/B as the SDK's
;;;; proxies send them). The remaining unimplemented commands of
;;;; nn::nsd::detail::IManager stay in service/stubs/nsd.lisp.
;;;;
;;;;   * The environment identifier is "lp1" (retail), 8 bytes NUL-padded.
;;;;   * Resolve and ResolveEx replace each '%' in fqdn_in with "lp1",
;;;;     truncating cleanly at 0xFF characters plus NUL in 0x100 bytes.
;;;;   * GetApplicationServerEnvironmentType returns 1 (Lp).

(in-package :sys.horizon.service)

(defconstant +nsd-fqdn-max+ #x100)
(defconstant +nsd-env-word+ #x31706C)           ; "lp1" little-endian
(defconstant +nsd-env-type-lp+ 1)

(declaim (type (simple-array u8 (256)) *nsd-fqdn*))
(defparameter *nsd-fqdn* (make-array 256 :element-type 'u8 :initial-element 0))

(defun nsd-resolve-fqdn (in-addr in-size out-addr out-size)
  "expand '%' in the guest string at IN-ADDR (at most IN-SIZE bytes) to \"lp1\"
   and write the result into OUT-ADDR (at most OUT-SIZE bytes), matching dns.c"
  (declare (type (unsigned-byte 64) in-addr in-size out-addr out-size))
  (let ((n 0) (lim (if (= in-addr 0) 0 (min in-size (- +nsd-fqdn-max+ 1)))))
    (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) lim))
    (dotimes (i lim)
      (let ((c (wr8 (+ in-addr i))))
        (declare (type (unsigned-byte 8) c))
        (when (= c 0) (return))
        (cond ((/= c 37)                        ; not '%'
               (when (< n (- +nsd-fqdn-max+ 1))
                 (setf (aref *nsd-fqdn* n) c)
                 (setq n (+ n 1))))
              (t (when (< n (- +nsd-fqdn-max+ 1))
                   (setf (aref *nsd-fqdn* n) 108)
                   (setq n (+ n 1)))
                 (when (< n (- +nsd-fqdn-max+ 1))
                   (setf (aref *nsd-fqdn* n) 112)
                   (setq n (+ n 1)))
                 (when (< n (- +nsd-fqdn-max+ 1))
                   (setf (aref *nsd-fqdn* n) 49)
                   (setq n (+ n 1)))))))
    (setf (aref *nsd-fqdn* n) 0)
    (when (and (/= out-addr 0) (> out-size 0))
      (let ((zlim (min out-size +nsd-fqdn-max+))
            (clim (min (the (unsigned-byte 64) (+ n 1)) out-size)))
        (declare (type (unsigned-byte 64) zlim clim))
        (dotimes (i zlim) (ww8 (+ out-addr i) 0))
        (dotimes (i clim) (ww8 (+ out-addr i) (aref *nsd-fqdn* i))))))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 11 "GetEnvironmentIdentifier"
  :buffers ((identifier #x16 "nn::nsd::EnvironmentIdentifier"))
  (when (and (/= identifier 0) (>= identifier-size 8))
    (ww64 identifier +nsd-env-word+))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 20 "Resolve"
  :buffers ((fqdn-in #x15 "nn::nsd::Fqdn") (fqdn-out #x16 "nn::nsd::Fqdn"))
  (nsd-resolve-fqdn fqdn-in fqdn-in-size fqdn-out fqdn-out-size))

(defipc-command "nn::nsd::detail::IManager" 21 "ResolveEx"
  :buffers ((fqdn-in #x15 "nn::nsd::Fqdn") (fqdn-out #x16 "nn::nsd::Fqdn"))
  :outs ((inner-result u32))
  (setq inner-result 0)
  (nsd-resolve-fqdn fqdn-in fqdn-in-size fqdn-out fqdn-out-size))

(defipc-command "nn::nsd::detail::IManager" 100 "GetApplicationServerEnvironmentType"
  :outs ((type u8))
  (setq type +nsd-env-type-lp+)
  rc-ok)

;;; ---- promoted nsd family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 8) *sh-nsd-chg-disabled* *sh-nsd-env-type*)
)

(defparameter *sh-nsd-chg-disabled* 0)
(defparameter *sh-nsd-env-type* 1)

(defun nsd-reset ()
  "reset nsd batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-nsd-chg-disabled* 0 *sh-nsd-env-type* 1)
  nil)

(defipc-command "nn::nsd::detail::IManager" 5 "GetSettingUrl"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 10 "GetSettingName"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 12 "GetDeviceId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 13 "DeleteSettings"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 14 "ImportSettings"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 15 "SetChangeEnvironmentIdentifierDisabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nsd-chg-disabled* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 30 "GetNasServiceSetting"
  :buffers ((buf0 #x16) (buf1 #x15))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 31 "GetNasServiceSettingEx"
  :buffers ((buf0 #x16) (buf1 #x15))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 40 "GetNasRequestFqdn"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 41 "GetNasRequestFqdnEx"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 42 "GetNasApiFqdn"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 43 "GetNasApiFqdnEx"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 50 "GetCurrentSetting"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 51 "WriteTestParameter"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 52 "ReadTestParameter"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 60 "ReadSaveDataFromFsForTest"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 61 "WriteSaveDataToFsForTest"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 62 "DeleteSaveDataOfFsForTest"
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 63 "IsChangeEnvironmentIdentifierDisabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-nsd-chg-disabled*) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 64 "SetWithoutDomainExchangeFqdns"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 101 "SetApplicationServerEnvironmentType"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nsd-env-type* (wr8 in-raw)) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 102 "DeleteApplicationServerEnvironmentType"
  (setq *sh-nsd-env-type* 1) rc-ok)
