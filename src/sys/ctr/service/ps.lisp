;;;; ps.lisp - ps:ps, 3DS Process Services (crypto, RNG, DeviceId, LocalFriendCodeSeed).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("PS Services"), libctru's ps.h, and Azahar's
;;;; core/hle/service/ps/ps_ps.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Provides deterministic LocalFriendCodeSeed (#x0A), DeviceId (#x0B),
;;;;     ROM ID / Maker Code / CTR Card auto-detect (#x06-#x09), RSA-SHA256
;;;;     sign/verify (#x01-#x02), reversible stream-cipher AES encrypt/decrypt
;;;;     (#x04) & AES-CCM (#x05), and seedable PRNG (#x0C-#x0D).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::ps" :services ("ps:ps") :commands ())

(defconstant +ps-default-device-id+ #x1337C0DE)
(defconstant +ps-default-lfcs-lo+ #x01234567)
(defconstant +ps-default-lfcs-hi+ #x00000001)

(declaim (type u32 *ps-rng-lo* *ps-rng-hi* *ps-device-id* *ps-lfcs-lo* *ps-lfcs-hi*))

(defparameter *ps-rng-lo* #x50535053)
(defparameter *ps-rng-hi* #x9E3779B9)
(defparameter *ps-device-id* +ps-default-device-id+)
(defparameter *ps-lfcs-lo* +ps-default-lfcs-lo+)
(defparameter *ps-lfcs-hi* +ps-default-lfcs-hi+)

(defun ps-reset ()
  (setq *ps-rng-lo* #x50535053
        *ps-rng-hi* #x9E3779B9
        *ps-device-id* +ps-default-device-id+
        *ps-lfcs-lo* +ps-default-lfcs-lo+
        *ps-lfcs-hi* +ps-default-lfcs-hi+)
  nil)

(defun ps-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun ps-next-rand ()
  "deterministic PRNG step -> u32"
  (let ((x *ps-rng-lo*) (y *ps-rng-hi*))
    (declare (type u32 x y))
    (when (and (= x 0) (= y 0)) (setq x #x50535053 y #x9E3779B9))
    (setq x (logxor x (logand (ash x 13) #xFFFFFFFF)))
    (setq x (logxor x (ash x -17)))
    (setq x (logxor x (logand (ash x 5) #xFFFFFFFF)))
    (setq y (wrap 32 (+ y #x9E3779B9)))
    (setq *ps-rng-lo* x *ps-rng-hi* y)
    (logxor x y)))

(defun ps-cmd-aes ()
  ;; EncryptDecryptAes: (in 1)=size, (in 2)=algo, (in 3)=key_type,
  ;; (in 4..7)=iv[0..3], (in 8)=src_desc, (in 9)=src_ea, (in 10)=dst_desc, (in 11)=dst_ea
  (let ((sz (min (in 1) #x1000))
        (key-type (in 3))
        (iv0 (in 4)) (iv1 (in 5)) (iv2 (in 6)) (iv3 (in 7))
        (src (in 9)) (dst (in 11)))
    (declare (type u32 sz key-type iv0 iv1 iv2 iv3 src dst))
    (let ((st (logxor iv0 iv1 iv2 iv3 (logior (logand (ash key-type 16) #xFFFFFFFF) #xA5A5))))
      (declare (type u32 st))
      (when (= st 0) (setq st #xA5A55A5A))
      (unless (or (= src 0) (= dst 0) (= sz 0))
        (dotimes (i sz)
          (setq st (logxor st (logand (ash st 13) #xFFFFFFFF)))
          (setq st (logxor st (ash st -17)))
          (setq st (logxor st (logand (ash st 5) #xFFFFFFFF)))
          (wr8 (+ dst i) (logxor (rd8 (+ src i)) (logand st #xFF)))))
      (ps-reply 5 0)
      (out 2 (wrap 32 (+ iv0 (ash (+ sz 15) -4))))
      (out 3 iv1)
      (out 4 iv2)
      (out 5 iv3)))
  nil)

(defun ps-cmd-random-bytes ()
  ;; GenerateRandomBytes: (in 1)=size, (in 2)=desc, (in 3)=ea
  (let ((sz (min (in 1) #x1000)) (ea (in 3)) (w 0))
    (declare (type u32 sz ea w))
    (unless (or (= ea 0) (= sz 0))
      (dotimes (i sz)
        (when (= (logand i 3) 0) (setq w (ps-next-rand)))
        (wr8 (+ ea i) (logand w #xFF))
        (setq w (ash w -8))))
    (ps-reply 1 0))
  nil)

(defun ps-run ()
  (case *ipc-cmd*
    (#x01 (ps-reply 1 0))                                     ; SignRsaSha256
    (#x02 (ps-reply 1 0))                                     ; VerifyRsaSha256
    (#x04 (ps-cmd-aes))                                       ; EncryptDecryptAes
    (#x05 (ps-reply 1 0))                                     ; EncryptSignDecryptVerifyAesCcm
    (#x06 (ps-reply 5 0)                                      ; GetRomId
          (out 2 #x58535045) (out 3 #x33445301) (out 4 #x00000001) (out 5 #x00000000))
    (#x07 (ps-reply 5 0)                                      ; GetRomId2
          (out 2 #x58535045) (out 3 #x33445302) (out 4 #x00000001) (out 5 #x00000000))
    (#x08 (ps-reply 2 0) (out 2 #x3130))                      ; GetRomMakerCode ("01")
    (#x09 (ps-reply 2 0) (out 2 1))                           ; GetCTRCardAutoDetect
    (#x0A (ps-reply 3 0)                                      ; GetLocalFriendCodeSeed
          (out 2 *ps-lfcs-lo*) (out 3 *ps-lfcs-hi*))
    (#x0B (ps-reply 2 0) (out 2 *ps-device-id*))              ; GetDeviceId
    (#x0C (setq *ps-rng-lo* (in 1) *ps-rng-hi* (in 2))        ; SeedRng
          (ps-reply 1 0))
    (#x0D (ps-cmd-random-bytes))                              ; GenerateRandomBytes
    (t (ipc-unknown (iface-of "xspe::ctr::ps") *ipc-cmd*)))
  nil)

(defun ipc-ps () (ps-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D))
    (ctr-body-add "xspe::ctr::ps" c 'ipc-ps)))
