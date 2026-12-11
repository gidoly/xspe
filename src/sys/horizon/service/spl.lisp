;;;; spl.lisp - csrng and spl's GenerateRandomBytes: the services' random bytes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]; at
;;;; 6954af42), which fills the buffer from the host's generator.
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's misc.swipc first declared them (src/sys/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * csrng's GenerateRandomBytes (B buffer) and spl's (C buffer) fill
;;;;     the whole buffer. The bytes are RAND64's (rand.lisp), eight from
;;;;     each word, low byte first: a sequence that the deterministic
;;;;     scheduler repeats, not a console's generator.

(in-package :sys.horizon.service)

(defconstant rc-spl-invalid-argument #xCA1A)    ; 26-101 InvalidArgument
;; UNVERIFIED: retail hardware ConfigItem values across nx (+cores+ 4) and ounce (+cores+ 6)
(defconstant spl-hw-type (if (= +cores+ 6) 5 0)) ; Icosa on Switch, Switch 2 on Ounce (UNVERIFIED)
(defconstant spl-hw-state-production 1)
(defconstant spl-device-id #x0102030405060708)

(defun spl-random-bytes (a size)
  "SIZE random bytes at A"
  (declare (type (unsigned-byte 64) a size))
  (let ((w 0))
    (declare (type (unsigned-byte 64) w))
    (dotimes (i size)
      (when (= (logand i 7) 0) (setq w (rand64)))
      (ww8 (+ a i) (logand w #xFF))
      (setq w (ash w -8))))
  rc-ok)

(defipc-command "nn::spl::detail::IRandomInterface" 0 "GenerateRandomBytes"
  :buffers ((data #x6))
  (if (= data 0) rc-ok (spl-random-bytes data data-size)))

;; UNVERIFIED: retail SPL ConfigItem answers for Switch and Switch 2
(defipc-command "nn::spl::detail::IGeneralInterface" 0 "GetConfig"
  :args ((config-item u32))
  :outs ((value u64))
  (setq value
        (case config-item
          (4 spl-hw-type)
          (5 spl-hw-state-production)
          (7 spl-device-id)
          (otherwise 0)))
  rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 7 "GenerateRandomBytes"
  :buffers ((data #xA))
  (if (= data 0) rc-ok (spl-random-bytes data data-size)))

;;; ---- promoted spl family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 32) *si-kv-87* *si-kv-88* *si-kv-89* *si-kv-90* *si-kv-91* *si-kv-92*)
)

(defparameter *si-kv-87* 0)
(defparameter *si-kv-88* 0)
(defparameter *si-kv-89* 0)
(defparameter *si-kv-90* 0)
(defparameter *si-kv-91* 0)
(defparameter *si-kv-92* 0)

(defun spl-reset ()
  "reset spl batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-kv-87* 0 *si-kv-88* 0 *si-kv-89* 0 *si-kv-90* 0 *si-kv-91* 0 *si-kv-92* 0)
  nil)

(defipc-interface "nn::spl::detail::ICryptoInterface" :prefix "si-spl-icryptoint" :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IEsInterface" :prefix "si-spl-iesinterfa" :services ("spl:es") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IFsInterface" :prefix "si-spl-ifsinterfa" :services ("spl:fs") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IManuInterface" :prefix "si-spl-imanuinter" :services ("spl:manu") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::ISslInterface" :prefix "si-spl-isslinterf" :services ("spl:ssl") :fallback "stub_ok")

(defipc-command "nn::spl::detail::ICryptoInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::ICryptoInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-87* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-87*) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 13 "DecryptDeviceUniqueData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 17 "LoadEsDeviceKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 18 "PrepareEsTitleKey"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9) (buf1 #x9) (buf2 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 20 "PrepareCommonEsTitleKey"
  :args ((in-raw (bytes #x14 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::IEsInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-88* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-88*) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 28 "DecryptAndStoreDrmDeviceCertKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 29 "ModularExponentiateWithDrmDeviceCertKey"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 31 "PrepareEsArchiveKey"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9) (buf1 #x9) (buf2 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 32 "LoadPreparedAesKey"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 33 "Cmd33"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9) (buf1 #x9) (buf2 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 9 "DecryptAndStoreGcKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 10 "DecryptGcMessage"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 12 "GenerateSpecificAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 19 "LoadPreparedAesKey"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::IFsInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-89* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-89*) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 31 "GetPackage2Hash"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-90* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-90*) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 13 "DecryptDeviceUniqueData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::IManuInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-91* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-91*) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 30 "ReencryptDeviceUniqueData"
  :args ((in-raw (bytes #x44 4)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 13 "DecryptDeviceUniqueData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::ISslInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-92* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-92*) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 26 "DecryptAndStoreSslClientCertKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 27 "ModularExponentiateWithSslClientCertKey"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)
