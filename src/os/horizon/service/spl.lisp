;;;; spl.lisp - csrng and spl's GenerateRandomBytes: the services' random bytes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]; at
;;;; 6954af42), which fills the buffer from the host's generator.
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's misc.swipc first declared them (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * csrng's GenerateRandomBytes (B buffer) and spl's (C buffer) fill
;;;;     the whole buffer. The bytes are RAND64's (rand.lisp), eight from
;;;;     each word, low byte first: a sequence that the deterministic
;;;;     scheduler repeats, not a console's generator.

(in-package :os.horizon.service)

(defconstant rc-spl-invalid-size #xC81A)      ; 26-100 InvalidSize (UNVERIFIED)
(defconstant rc-spl-invalid-argument #xCA1A)    ; 26-101 InvalidArgument
(defconstant rc-spl-out-of-keyslots #xCC1A)    ; 26-102 OutOfKeySlots (UNVERIFIED)
(defconstant spl-keyslots 6)
;; UNVERIFIED: retail hardware ConfigItem values across nx (+cores+ 4) and ounce (+cores+ 6)
(defconstant spl-hw-type (if (= +cores+ 6) 5 0)) ; Icosa on Switch, Switch 2 on Ounce (UNVERIFIED)
(defconstant spl-hw-state-production 1)
(defconstant spl-device-id #x0102030405060708)

(declaim
  (type (unsigned-byte 8) *spl-slot-used*)
  (type (simple-array (unsigned-byte 8) (96)) *spl-slot-keys*)
  (type (simple-array (unsigned-byte 8) (16)) *spl-master-kek*)
  (type (unsigned-byte 32) *spl-boot-reason*)
  (type (unsigned-byte 64) *spl-mem-mode* *spl-dev-fn* *spl-kern-cfg* *spl-charger-hiz*))
(defparameter *spl-slot-used* 0)
(defparameter *spl-slot-keys* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
;; UNVERIFIED: fixed HLE sealing key for SPL GenerateAesKek/GenerateAesKey/LoadAesKey
(defparameter *spl-master-kek*
  (make-array 16 :element-type '(unsigned-byte 8)
                 :initial-contents '(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)))
(defparameter *spl-boot-reason* 0)
(defparameter *spl-mem-mode* 0)
(defparameter *spl-dev-fn* 0)
(defparameter *spl-kern-cfg* 0)
(defparameter *spl-charger-hiz* 0)

(defun spl-reset ()
  "reset spl HLE state at boot (services-reset, hooks.lisp)"
  (setq *spl-slot-used* 0 *spl-boot-reason* 0
        *spl-mem-mode* 0 *spl-dev-fn* 0 *spl-kern-cfg* 0 *spl-charger-hiz* 0)
  (dotimes (i 96) (setf (aref *spl-slot-keys* i) 0))
  nil)

(defun spl-random-bytes (a size)
  "SIZE random bytes at A"
  (declare (type (unsigned-byte 64) a size))
  (if (and (= a 0) (> size 0))
      rc-spl-invalid-argument
      (progn
        (let ((w 0))
          (declare (type (unsigned-byte 64) w))
          (dotimes (i size)
            (when (= (logand i 7) 0) (setq w (rand64)))
            (ww8 (+ a i) (logand w #xFF))
            (setq w (ash w -8))))
        rc-ok)))

(defun spl-config-value (item)
  "ConfigItem answer for ITEM across SPL interfaces (UNVERIFIED hardware values on Switch 2)"
  (declare (type (unsigned-byte 32) item))
  (case item
    (1 0)                                       ; DisableProgramVerification
    (2 0)                                       ; DramId
    (3 90)                                      ; SecurityEngineInterruptNumber
    (4 spl-hw-type)                             ; HardwareType
    (5 spl-hw-state-production)                 ; HardwareState
    (6 0)                                       ; IsRecoveryBoot
    (7 spl-device-id)                           ; DeviceId
    (8 *spl-mem-mode*)                          ; MemoryMode
    (9 *spl-dev-fn*)                            ; IsDevelopmentFunctionEnabled
    (10 *spl-kern-cfg*)                         ; KernelConfiguration
    (11 *spl-charger-hiz*)                      ; IsChargerHiZModeEnabled
    (12 0)                                      ; IsQuest
    (13 0)                                      ; RegulatorType
    (14 0)                                      ; DeviceUniqueKeyGeneration
    (15 0)                                      ; Package2Hash
    (65000 #x01090000)                          ; ExosphereApiVersion (UNVERIFIED)
    (otherwise 0)))

(defun spl-get-config-raw (in-raw out-raw)
  (declare (type (unsigned-byte 64) in-raw) (type (unsigned-byte 32) out-raw))
  (out-put out-raw 8 (spl-config-value (wr32 in-raw)))
  rc-ok)

(defun spl-set-config-raw (in-raw)
  (declare (type (unsigned-byte 64) in-raw))
  (let ((item (wr32 in-raw))
        (val (wr64 (+ in-raw 8))))
    (declare (type (unsigned-byte 32) item) (type (unsigned-byte 64) val))
    (case item
      (8 (setq *spl-mem-mode* val))
      (9 (setq *spl-dev-fn* val))
      (10 (setq *spl-kern-cfg* val))
      (11 (setq *spl-charger-hiz* val))))
  rc-ok)

(defun spl-allocate-keyslot (out-raw)
  "allocate one of SPL's 6 AES keyslots (0..5) into OUT-RAW, or OutOfKeySlots"
  (declare (type (unsigned-byte 32) out-raw))
  (dotimes (i spl-keyslots rc-spl-out-of-keyslots)
    (unless (logbitp i *spl-slot-used*)
      (setq *spl-slot-used* (logior *spl-slot-used* (ash 1 i)))
      (out-put out-raw 4 i)
      (return rc-ok))))

(defun spl-deallocate-keyslot (in-raw)
  "deallocate keyslot in IN-RAW and wipe its key bytes, or InvalidArgument"
  (declare (type (unsigned-byte 64) in-raw))
  (let ((slot (wr32 in-raw)))
    (declare (type (unsigned-byte 32) slot))
    (if (and (< slot spl-keyslots) (logbitp slot *spl-slot-used*))
        (progn
          (setq *spl-slot-used* (logand *spl-slot-used* (lognot (ash 1 slot))))
          (dotimes (i 16) (setf (aref *spl-slot-keys* (+ (* 16 slot) i)) 0))
          rc-ok)
        rc-spl-invalid-argument)))

(defun spl-out-put16 (out-raw ea)
  "write 16 bytes from flat scratch EA to IPC raw output OUT-RAW"
  (declare (type (unsigned-byte 32) out-raw ea))
  (dotimes (i 16) (out-put (+ out-raw i) 1 (mem-read 8 (+ ea i))))
  nil)

(defun spl-is-development-raw (out-raw)
  "write IsDevelopment boolean from *SPL-DEV-FN* to OUT-RAW (UNVERIFIED)"
  (declare (type (unsigned-byte 32) out-raw))
  (out-put out-raw 1 (if (/= *spl-dev-fn* 0) 1 0))
  rc-ok)

(defun spl-any-keyslot-free ()
  "return 1 if any AES keyslot is free, else 0 (UNVERIFIED)"
  (dotimes (i spl-keyslots 0)
    (unless (logbitp i *spl-slot-used*) (return 1))))

(defmacro spl-keyslot-event (out-handle)
  "allocate a readable event signaled iff a keyslot is free (UNVERIFIED)"
  `(sysmisc-event ,out-handle (spl-any-keyslot-free)))

(defun spl-prepare-common-es-title-key (in-raw out-raw)
  "derive common ES title key from 16-byte TitleKeySource + u32 KeyGeneration at IN-RAW (UNVERIFIED)"
  (declare (type (unsigned-byte 64) in-raw) (type (unsigned-byte 32) out-raw))
  (let* ((top *stage-top*) (buf (stage-alloc 32)) (gen (wr32 (+ in-raw 16))))
    (declare (type (unsigned-byte 32) top buf gen))
    (dotimes (i 16)
      (mem-write 8 (+ buf i) (logxor (aref *spl-master-kek* i) (logand gen #xFF) #xA5)))
    (dotimes (i 16) (mem-write 8 (+ buf 16 i) (wr8 (+ in-raw i))))
    (aes-set-key buf 128)
    (aes-ecb-decrypt (+ buf 16) 16)
    (spl-out-put16 out-raw (+ buf 16))
    (setq *stage-top* top))
  rc-ok)

(defun spl-generate-aes-kek (in-raw out-raw)
  "seal a 16-byte AccessKey from KeySource + generation/option at IN-RAW into OUT-RAW"
  (declare (type (unsigned-byte 64) in-raw) (type (unsigned-byte 32) out-raw))
  (let* ((top *stage-top*) (buf (stage-alloc 32)))
    (declare (type (unsigned-byte 32) top buf))
    (dotimes (i 16)
      (mem-write 8 (+ buf i) (logxor (aref *spl-master-kek* i) (wr8 (+ in-raw 16 (logand i 7))))))
    (dotimes (i 16) (mem-write 8 (+ buf 16 i) (wr8 (+ in-raw i))))
    (aes-set-key buf 128)
    (aes-ecb-decrypt (+ buf 16) 16)
    (spl-out-put16 out-raw (+ buf 16))
    (setq *stage-top* top))
  rc-ok)

(defun spl-generate-aes-key (in-raw out-raw)
  "decrypt KeySource (IN-RAW+16) under AccessKey (IN-RAW) into OUT-RAW"
  (declare (type (unsigned-byte 64) in-raw) (type (unsigned-byte 32) out-raw))
  (let* ((top *stage-top*) (buf (stage-alloc 32)))
    (declare (type (unsigned-byte 32) top buf))
    (dotimes (i 16) (mem-write 8 (+ buf i) (wr8 (+ in-raw i))))
    (dotimes (i 16) (mem-write 8 (+ buf 16 i) (wr8 (+ in-raw 16 i))))
    (aes-set-key buf 128)
    (aes-ecb-decrypt (+ buf 16) 16)
    (spl-out-put16 out-raw (+ buf 16))
    (setq *stage-top* top))
  rc-ok)

(defun spl-slot-active-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (and (< slot spl-keyslots) (logbitp slot *spl-slot-used*)))

(defun spl-load-aes-key (in-raw)
  "unwrap KeySource (IN-RAW+20) under AccessKey (IN-RAW+4) into keyslot (IN-RAW)"
  (declare (type (unsigned-byte 64) in-raw))
  (let ((slot (wr32 in-raw)))
    (declare (type (unsigned-byte 32) slot))
    (if (not (spl-slot-active-p slot))
        rc-spl-invalid-argument
        (let* ((top *stage-top*) (buf (stage-alloc 32)))
          (declare (type (unsigned-byte 32) top buf))
          (dotimes (i 16) (mem-write 8 (+ buf i) (wr8 (+ in-raw 4 i))))
          (dotimes (i 16) (mem-write 8 (+ buf 16 i) (wr8 (+ in-raw 20 i))))
          (aes-set-key buf 128)
          (aes-ecb-decrypt (+ buf 16) 16)
          (dotimes (i 16) (setf (aref *spl-slot-keys* (+ (* 16 slot) i)) (mem-read 8 (+ buf 16 i))))
          (setq *stage-top* top)
          rc-ok))))

(defun spl-load-prepared-aes-key (in-raw)
  "load 16-byte AccessKey (IN-RAW+4) directly into keyslot (IN-RAW)"
  (declare (type (unsigned-byte 64) in-raw))
  (let ((slot (wr32 in-raw)))
    (declare (type (unsigned-byte 32) slot))
    (if (not (spl-slot-active-p slot))
        rc-spl-invalid-argument
        (progn
          (dotimes (i 16) (setf (aref *spl-slot-keys* (+ (* 16 slot) i)) (wr8 (+ in-raw 4 i))))
          rc-ok))))

(defun spl-compute-ctr (in-raw dst dst-size src src-size)
  "AES-128-CTR over SRC -> DST using keyslot at IN-RAW and 16-byte IV at IN-RAW+4"
  (declare (type (unsigned-byte 64) in-raw dst dst-size src src-size))
  (let ((slot (wr32 in-raw))
        (n (min dst-size src-size)))
    (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) n))
    (cond ((not (spl-slot-active-p slot)) rc-spl-invalid-argument)
          ((or (/= dst-size src-size) (/= (logand src-size 15) 0)) rc-spl-invalid-size)
          ((= n 0) rc-ok)
          ((or (= dst 0) (= src 0)) rc-spl-invalid-argument)
          (t
           (let* ((top *stage-top*) (buf (stage-alloc 96)) (off 0))
             (declare (type (unsigned-byte 32) top buf) (type (unsigned-byte 64) off))
             (dotimes (i 16) (mem-write 8 (+ buf i) (aref *spl-slot-keys* (+ (* 16 slot) i))))
             (dotimes (i 16) (mem-write 8 (+ buf 16 i) (wr8 (+ in-raw 4 i))))
             (aes-set-key buf 128)
             (aes-set-iv (+ buf 16))
             (loop while (< off n) do
               (let ((k (min 64 (- n off))))
                 (declare (type (unsigned-byte 64) k))
                 (dotimes (i k) (mem-write 8 (+ buf 32 i) (wr8 (+ src off i))))
                 (aes-ctr (+ buf 32) (ldb (byte 32 0) k))
                 (dotimes (i k) (ww8 (+ dst off i) (mem-read 8 (+ buf 32 i))))
                 (setq off (+ off k))))
             (setq *stage-top* top)
             rc-ok)))))

(defun spl-cmac-shift (src dst)
  "RFC 4493 subkey step: left-shift 16-byte flat SRC by 1 into DST, XOR 87h if MSB was 1"
  (declare (type (unsigned-byte 32) src dst))
  (let ((msb (logbitp 7 (mem-read 8 src))))
    (dotimes (i 16)
      (let* ((cur (mem-read 8 (+ src i)))
             (nxt (if (< i 15) (ash (mem-read 8 (+ src (+ i 1))) -7) 0)))
        (declare (type (unsigned-byte 8) cur nxt))
        (mem-write 8 (+ dst i) (logior (logand (ash cur 1) #xFF) nxt))))
    (when msb (mem-write 8 (+ dst 15) (logxor (mem-read 8 (+ dst 15)) #x87))))
  nil)

(defun spl-compute-cmac (in-raw src src-size out-raw)
  "RFC 4493 AES-128-CMAC over SRC (SRC-SIZE bytes) using keyslot at IN-RAW -> 16 bytes at OUT-RAW"
  (declare (type (unsigned-byte 64) in-raw src src-size) (type (unsigned-byte 32) out-raw))
  (let ((slot (wr32 in-raw)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((not (spl-slot-active-p slot)) rc-spl-invalid-argument)
          ((and (> src-size 0) (= src 0)) rc-spl-invalid-argument)
          (t
           (let* ((top *stage-top*)
                  (buf (stage-alloc 96))
                  (l (+ buf 16))
                  (k1 (+ buf 32))
                  (k2 (+ buf 48))
                  (x (+ buf 64))
                  (m (+ buf 80))
                  (complete (and (> src-size 0) (= (mod src-size 16) 0)))
                  (blocks (if (= src-size 0) 1 (+ (floor (- src-size 1) 16) 1))))
             (declare (type (unsigned-byte 32) top buf l k1 k2 x m) (type (unsigned-byte 64) blocks))
             (dotimes (i 16)
               (mem-write 8 (+ buf i) (aref *spl-slot-keys* (+ (* 16 slot) i)))
               (mem-write 8 (+ l i) 0)
               (mem-write 8 (+ x i) 0))
             (aes-set-key buf 128)
             (aes-ecb-encrypt l 16)
             (spl-cmac-shift l k1)
             (spl-cmac-shift k1 k2)
             (dotimes (b (- blocks 1))
               (let ((base (* b 16)))
                 (declare (type (unsigned-byte 64) base))
                 (dotimes (i 16) (mem-write 8 (+ x i) (logxor (mem-read 8 (+ x i)) (wr8 (+ src base i)))))
                 (aes-ecb-encrypt x 16)))
             (let* ((last-base (* (- blocks 1) 16))
                    (rem (- src-size last-base)))
               (declare (type (unsigned-byte 64) last-base rem))
               (dotimes (i 16)
                 (mem-write 8 (+ m i) (cond ((< i rem) (wr8 (+ src last-base i)))
                                            ((= i rem) #x80)
                                            (t 0))))
               (let ((sub (if complete k1 k2)))
                 (declare (type (unsigned-byte 32) sub))
                 (dotimes (i 16)
                   (mem-write 8 (+ x i) (logxor (mem-read 8 (+ x i)) (mem-read 8 (+ m i)) (mem-read 8 (+ sub i))))))
               (aes-ecb-encrypt x 16)
               (spl-out-put16 out-raw x))
             (setq *stage-top* top)
             rc-ok)))))

(defipc-command "nn::spl::detail::IRandomInterface" 0 "GenerateRandomBytes"
  :buffers ((data #x6))
  (if (= data 0) rc-ok (spl-random-bytes data data-size)))

;; UNVERIFIED: retail SPL ConfigItem answers for Switch and Switch 2
(defipc-command "nn::spl::detail::IGeneralInterface" 0 "GetConfig"
  :args ((config-item u32))
  :outs ((value u64))
  (setq value (spl-config-value config-item))
  rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 7 "GenerateRandomBytes"
  :buffers ((data #xA))
  (if (= data 0) rc-ok (spl-random-bytes data data-size)))

;;; ---- promoted spl family commands [UNVERIFIED] --------------------------------------------

(defipc-interface "nn::spl::detail::ICryptoInterface" :prefix "si-spl-icryptoint" :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IEsInterface" :prefix "si-spl-iesinterfa" :services ("spl:es") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IFsInterface" :prefix "si-spl-ifsinterfa" :services ("spl:fs") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IManuInterface" :prefix "si-spl-imanuinter" :services ("spl:manu") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::ISslInterface" :prefix "si-spl-isslinterf" :services ("spl:ssl") :fallback "stub_ok")

(defipc-command "nn::spl::detail::ICryptoInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (spl-get-config-raw in-raw out-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  (spl-load-aes-key in-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-key in-raw out-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  (spl-set-config-raw in-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (if (= buf0 0) rc-ok (spl-random-bytes buf0 buf0-size)))

(defipc-command "nn::spl::detail::ICryptoInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (spl-is-development-raw out-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (spl-compute-ctr in-raw buf0 buf0-size buf1 buf1-size))

(defipc-command "nn::spl::detail::ICryptoInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (spl-compute-cmac in-raw buf0 buf0-size out-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (spl-allocate-keyslot out-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  (spl-deallocate-keyslot in-raw))

(defipc-command "nn::spl::detail::ICryptoInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (spl-keyslot-event out-handle0))

(defipc-command "nn::spl::detail::ICryptoInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *spl-boot-reason* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *spl-boot-reason*) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (spl-get-config-raw in-raw out-raw))

(defipc-command "nn::spl::detail::IEsInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::IEsInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  (spl-load-aes-key in-raw))

(defipc-command "nn::spl::detail::IEsInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-key in-raw out-raw))

(defipc-command "nn::spl::detail::IEsInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  (spl-set-config-raw in-raw))

(defipc-command "nn::spl::detail::IEsInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (if (= buf0 0) rc-ok (spl-random-bytes buf0 buf0-size)))

(defipc-command "nn::spl::detail::IEsInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (spl-is-development-raw out-raw))

(defipc-command "nn::spl::detail::IEsInterface" 13 "DecryptDeviceUniqueData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::IEsInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (spl-compute-ctr in-raw buf0 buf0-size buf1 buf1-size))

(defipc-command "nn::spl::detail::IEsInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (spl-compute-cmac in-raw buf0 buf0-size out-raw))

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
  (spl-prepare-common-es-title-key in-raw out-raw))

(defipc-command "nn::spl::detail::IEsInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (spl-allocate-keyslot out-raw))

(defipc-command "nn::spl::detail::IEsInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  (spl-deallocate-keyslot in-raw))

(defipc-command "nn::spl::detail::IEsInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (spl-keyslot-event out-handle0))

(defipc-command "nn::spl::detail::IEsInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *spl-boot-reason* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *spl-boot-reason*) rc-ok)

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
  (spl-load-prepared-aes-key in-raw))

(defipc-command "nn::spl::detail::IEsInterface" 33 "Cmd33"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9) (buf1 #x9) (buf2 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (spl-get-config-raw in-raw out-raw))

(defipc-command "nn::spl::detail::IFsInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::IFsInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  (spl-load-aes-key in-raw))

(defipc-command "nn::spl::detail::IFsInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-key in-raw out-raw))

(defipc-command "nn::spl::detail::IFsInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  (spl-set-config-raw in-raw))

(defipc-command "nn::spl::detail::IFsInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (if (= buf0 0) rc-ok (spl-random-bytes buf0 buf0-size)))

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
  (spl-is-development-raw out-raw))

(defipc-command "nn::spl::detail::IFsInterface" 12 "GenerateSpecificAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::IFsInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::IFsInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (spl-compute-ctr in-raw buf0 buf0-size buf1 buf1-size))

(defipc-command "nn::spl::detail::IFsInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (spl-compute-cmac in-raw buf0 buf0-size out-raw))

(defipc-command "nn::spl::detail::IFsInterface" 19 "LoadPreparedAesKey"
  :args ((in-raw (bytes #x14 4)))
  (spl-load-prepared-aes-key in-raw))

(defipc-command "nn::spl::detail::IFsInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (spl-allocate-keyslot out-raw))

(defipc-command "nn::spl::detail::IFsInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  (spl-deallocate-keyslot in-raw))

(defipc-command "nn::spl::detail::IFsInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (spl-keyslot-event out-handle0))

(defipc-command "nn::spl::detail::IFsInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *spl-boot-reason* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *spl-boot-reason*) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 31 "GetPackage2Hash"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  (spl-set-config-raw in-raw))

(defipc-command "nn::spl::detail::IGeneralInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (spl-is-development-raw out-raw))

(defipc-command "nn::spl::detail::IGeneralInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *spl-boot-reason* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *spl-boot-reason*) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (spl-get-config-raw in-raw out-raw))

(defipc-command "nn::spl::detail::IManuInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::IManuInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  (spl-load-aes-key in-raw))

(defipc-command "nn::spl::detail::IManuInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-key in-raw out-raw))

(defipc-command "nn::spl::detail::IManuInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  (spl-set-config-raw in-raw))

(defipc-command "nn::spl::detail::IManuInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (if (= buf0 0) rc-ok (spl-random-bytes buf0 buf0-size)))

(defipc-command "nn::spl::detail::IManuInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (spl-is-development-raw out-raw))

(defipc-command "nn::spl::detail::IManuInterface" 13 "DecryptDeviceUniqueData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::IManuInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (spl-compute-ctr in-raw buf0 buf0-size buf1 buf1-size))

(defipc-command "nn::spl::detail::IManuInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (spl-compute-cmac in-raw buf0 buf0-size out-raw))

(defipc-command "nn::spl::detail::IManuInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (spl-allocate-keyslot out-raw))

(defipc-command "nn::spl::detail::IManuInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  (spl-deallocate-keyslot in-raw))

(defipc-command "nn::spl::detail::IManuInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (spl-keyslot-event out-handle0))

(defipc-command "nn::spl::detail::IManuInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *spl-boot-reason* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *spl-boot-reason*) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 30 "ReencryptDeviceUniqueData"
  :args ((in-raw (bytes #x44 4)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (spl-get-config-raw in-raw out-raw))

(defipc-command "nn::spl::detail::ISslInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::ISslInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  (spl-load-aes-key in-raw))

(defipc-command "nn::spl::detail::ISslInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-key in-raw out-raw))

(defipc-command "nn::spl::detail::ISslInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  (spl-set-config-raw in-raw))

(defipc-command "nn::spl::detail::ISslInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (if (= buf0 0) rc-ok (spl-random-bytes buf0 buf0-size)))

(defipc-command "nn::spl::detail::ISslInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (spl-is-development-raw out-raw))

(defipc-command "nn::spl::detail::ISslInterface" 13 "DecryptDeviceUniqueData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (spl-generate-aes-kek in-raw out-raw))

(defipc-command "nn::spl::detail::ISslInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (spl-compute-ctr in-raw buf0 buf0-size buf1 buf1-size))

(defipc-command "nn::spl::detail::ISslInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (spl-compute-cmac in-raw buf0 buf0-size out-raw))

(defipc-command "nn::spl::detail::ISslInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (spl-allocate-keyslot out-raw))

(defipc-command "nn::spl::detail::ISslInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  (spl-deallocate-keyslot in-raw))

(defipc-command "nn::spl::detail::ISslInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (spl-keyslot-event out-handle0))

(defipc-command "nn::spl::detail::ISslInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *spl-boot-reason* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *spl-boot-reason*) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 26 "DecryptAndStoreSslClientCertKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 27 "ModularExponentiateWithSslClientCertKey"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)
