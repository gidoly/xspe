;;;; aes-gcm.lisp - runtime single-pass stitched AES-128-GCM and AES-256-GCM (NIST SP 800-38D).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Guest-memory AES-GCM authenticated encryption and decryption in the static Lisp subset
;;;; (docs/lisp.md):
;;;;   - Native stitched single-pass kernels generated at build time from core:aes-gcm-plan
;;;;     (<build>/gen/aesgcmpl.lisp, loaded before this file) fuse counter-mode AES with
;;;;     carryless-multiply GHASH in one memory pass via host-code-commit-kern / host-code-run-mem.
;;;;   - Native / fixed-model builds (*gcm-hw-static* = 1) emit ZERO runtime CPU feature checks
;;;;     (unconditional dispatch straight to the planned stitched kernel).
;;;;   - Dynamic / portable builds (*gcm-hw-static* = 0) probe host CPU features ONCE at startup
;;;;     into a single cached bitmask *gcm-hw-caps* (never probing on the hot path), gating
;;;;     dispatch with a single cached bit-test.
;;;;   - When hardware kernels are unavailable (ctil --eval, DOS, or missing host feature),
;;;;     falls back cleanly to pure software AES-CTR + 4-bit Shoup GHASH.

(in-package :lib)

;;; ---- compile-time static vs dynamic dispatch switch -----------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *gcm-hw-static* 0
    "1 on native / fixed-model builds (zero runtime feature check); 0 on dynamic/portable builds."))

;;; ---- pre-generated native kernel descriptors (populated by <build>/gen/aesgcmpl.lisp) -------

(defmacro define-gcm-bufs (definer n elem-type init &rest vars)
  "Declaim and define fixed-size static array globals VARS of N elements of ELEM-TYPE."
  `(progn
     (declaim (type (simple-array ,elem-type (,n)) ,@vars))
     ,@(mapcar (lambda (v) `(,definer ,v (make-array ,n :element-type ',elem-type :initial-element ,init))) vars)))

(declaim (type u32 *gcm-hw-kind* *gcm-hw-req* *gcm-hw-width* *gcm-hw-pad* *gcm-hw-bpv*
               *gcm128-enc-hw-len* *gcm128-dec-hw-len* *gcm256-enc-hw-len* *gcm256-dec-hw-len*
               *gcm-hw-epoch* *gcm-hw-caps-probed* *gcm-hw-caps*
               *gcm-key-ready* *gcm-cached-bits*))

(defvar *gcm-hw-kind* 0)
(defvar *gcm-hw-req* 0)
(defvar *gcm-hw-width* 0)
(defvar *gcm-hw-pad* 0)
(defvar *gcm-hw-bpv* 0)
(defvar *gcm128-enc-hw-len* 0)
(defvar *gcm128-dec-hw-len* 0)
(defvar *gcm256-enc-hw-len* 0)
(defvar *gcm256-dec-hw-len* 0)
(define-gcm-bufs defvar 4096 (unsigned-byte 8) 0
  *gcm128-enc-hw-code* *gcm128-dec-hw-code* *gcm256-enc-hw-code* *gcm256-dec-hw-code*)

(defparameter *gcm-hw-epoch* #xFFFFFFFF)
(defparameter *gcm-hw-caps-probed* 0)
(defparameter *gcm-hw-caps* 0)
(define-gcm-bufs defparameter 4 u32 #xFFFFFFFF *gcm-hw-entry*)
(defparameter *gcm-key-ready* 0)
(defparameter *gcm-cached-bits* 0)
(define-gcm-bufs defparameter 32 (unsigned-byte 8) 0 *gcm-cached-key*)
(define-gcm-bufs defparameter 16 (unsigned-byte 8) 0
  *gcm-j0* *gcm-ctr* *gcm-tag-mask* *gcm-y-in* *gcm-len-blk* *gcm-tail-blk*)

;;; ---- one-shot startup capability probe (used ONLY on dynamic/portable builds) ---------------

(defun gcm-hw-probe-caps ()
  "Probe host CPU stitched-AEAD capabilities ONCE into *gcm-hw-caps* for dynamic/portable builds.
   Host kind 1 bitmask: bit0=128b-cipher+clmul+shuf, bit1=256b-state, bit2=256b-vec-cipher+clmul,
                        bit3=512b-vec-cipher+clmul.
   Host kind 2 bitmask: bit0=HWCAP[3] (block cipher), bit1=HWCAP[4] (carryless multiply)."
  (let ((caps 0))
    (declare (type u32 caps))
    (case *gcm-hw-kind*
      (1
        (when (= (host-cpuid-ok) 1)
          (let ((max-leaf (host-cpuid 0 0 0))
                (ecx1 (host-cpuid 1 0 2))
                (xcr0 0)
                (vec-ok 0))
            (declare (type u32 max-leaf ecx1 vec-ok) (type u64 xcr0))
            ;; bit 0: 128-bit cipher + carryless multiply + byte shuffle
            (when (and (= (ldb (byte 1 25) ecx1) 1)
                       (= (ldb (byte 1 1) ecx1) 1)
                       (= (ldb (byte 1 9) ecx1) 1))
              (setq caps (logior caps 1)))
            ;; bit 1: 256-bit vector state enabled by OS
            (when (and (= (ldb (byte 1 28) ecx1) 1)
                       (= (ldb (byte 1 27) ecx1) 1))
              (setq xcr0 (host-xgetbv0))
              (when (= (logand xcr0 6) 6)
                (setq vec-ok 1 caps (logior caps 2))))
            ;; bit 2 & bit 3: wide vector cipher + carryless multiply (256-bit and 512-bit)
            (when (and (= vec-ok 1) (>= max-leaf 7))
              (let ((ebx7 (host-cpuid 7 0 1))
                    (ecx7 (host-cpuid 7 0 2)))
                (declare (type u32 ebx7 ecx7))
                (when (and (= (ldb (byte 1 5) ebx7) 1)
                           (= (ldb (byte 1 9) ecx7) 1)
                           (= (ldb (byte 1 10) ecx7) 1))
                  (setq caps (logior caps 4))
                  (when (and (= (ldb (byte 1 16) ebx7) 1)
                             (= (ldb (byte 1 30) ebx7) 1)
                             (= (logand xcr0 #xE6) #xE6))
                    (setq caps (logior caps 8)))))))))
      (2
        (when (= (host-auxv-ok) 1)
          (let ((h1 (host-auxv-hwcap 0)))
            (declare (type u64 h1))
            (when (= (ldb (byte 1 3) h1) 1) (setq caps (logior caps 1)))
            (when (= (ldb (byte 1 4) h1) 1) (setq caps (logior caps 2)))))))
    (setq *gcm-hw-caps* caps *gcm-hw-caps-probed* 1)
    caps))

(defun gcm-hw-dynamic-ok-p (req)
  "Dynamic/portable single-bit-test feature check against cached *gcm-hw-caps* (probed once)."
  (declare (type u32 req))
  (when (= *gcm-hw-caps-probed* 0) (gcm-hw-probe-caps))
  (if (= (logand *gcm-hw-caps* req) req) 1 0))

;; Native / fixed-model builds (*gcm-hw-static* = 1) expand to constant 1 (ZERO runtime check);
;; dynamic/portable builds (*gcm-hw-static* = 0) perform a single cached bit-test.
(defmacro gcm-hw-gate-ok (req)
  (if (and (boundp '*gcm-hw-static*) (= *gcm-hw-static* 1))
      1
      `(gcm-hw-dynamic-ok-p ,req)))

(defun gcm-hw-commit-slot (slot)
  "Return committed host code entry for SLOT (0=128e, 1=128d, 2=256e, 3=256d), or #xFFFFFFFF."
  (declare (type u32 slot))
  (let ((ep (host-code-epoch-kern)))
    (declare (type u32 ep))
    (when (/= ep *gcm-hw-epoch*)
      (dotimes (i 4) (setf (aref *gcm-hw-entry* i) #xFFFFFFFF))
      (setq *gcm-hw-epoch* ep)))
  (let ((entry (aref *gcm-hw-entry* slot)))
    (declare (type u32 entry))
    (when (= entry #xFFFFFFFF)
      (setq entry
            (case slot
              (0 (if (> *gcm128-enc-hw-len* 0) (host-code-commit-kern *gcm128-enc-hw-code* *gcm128-enc-hw-len*) #xFFFFFFFF))
              (1 (if (> *gcm128-dec-hw-len* 0) (host-code-commit-kern *gcm128-dec-hw-code* *gcm128-dec-hw-len*) #xFFFFFFFF))
              (2 (if (> *gcm256-enc-hw-len* 0) (host-code-commit-kern *gcm256-enc-hw-code* *gcm256-enc-hw-len*) #xFFFFFFFF))
              (3 (if (> *gcm256-dec-hw-len* 0) (host-code-commit-kern *gcm256-dec-hw-code* *gcm256-dec-hw-len*) #xFFFFFFFF))
              (otherwise #xFFFFFFFF)))
      (when (/= entry #xFFFFFFFF)
        (setf (aref *gcm-hw-entry* slot) entry)))
    entry))

;;; ---- NIST SP 800-38D helpers: H caching, inc_32, GF(2^128) linearity combiner ---------------

(defun gcm-ensure-subkey ()
  "Ensure GHASH subkey H = AES_K(0^128) and Shoup/HW GHASH tables match the active AES key."
  (let ((same *gcm-key-ready*))
    (declare (type u32 same))
    (when (/= *gcm-cached-bits* *aes-key-bits*) (setq same 0))
    (when (= same 1)
      (let ((n (ash (the u32 *aes-key-bits*) -3)))
        (declare (type u32 n))
        (dotimes (i n)
          (when (/= (aref *aes-key* i) (aref *gcm-cached-key* i))
            (setq same 0)))))
    (when (= same 0)
      (let ((n (ash (the u32 *aes-key-bits*) -3)))
        (declare (type u32 n))
        (dotimes (i n)
          (setf (aref *gcm-cached-key* i) (aref *aes-key* i))))
      (setq *gcm-cached-bits* *aes-key-bits*
            *gcm-key-ready* 1)
      ;; H = AES_K(0^128)
      (dotimes (i 16) (setf (aref *aes-state* i) 0))
      (aes-encrypt-state)
      (dotimes (i 16) (setf (aref *ghash-h* i) (aref *aes-state* i)))
      (ghash-build-tables)))
  nil)

(defun gcm-inc32-add (dst src delta)
  "Copy 16-byte counter SRC to DST and add DELTA modulo 2^32 to the big-endian rightmost 32 bits."
  (declare (type (simple-array (unsigned-byte 8) (16)) dst src)
           (type u32 delta))
  (dotimes (i 12) (setf (aref dst i) (aref src i)))
  (let* ((c (logior (ash (the u32 (aref src 12)) 24)
                    (ash (the u32 (aref src 13)) 16)
                    (ash (the u32 (aref src 14)) 8)
                    (the u32 (aref src 15))))
         (nc (wrap 32 (+ c delta))))
    (declare (type u32 c nc))
    (setf (aref dst 12) (ldb (byte 8 24) nc)
          (aref dst 13) (ldb (byte 8 16) nc)
          (aref dst 14) (ldb (byte 8 8) nc)
          (aref dst 15) (ldb (byte 8 0) nc)))
  nil)

(defun gcm-aes-encrypt-buf (dst src)
  "Encrypt 16-byte array SRC under active AES key into 16-byte array DST."
  (declare (type (simple-array (unsigned-byte 8) (16)) dst src))
  (dotimes (i 16) (setf (aref *aes-state* i) (aref src i)))
  (aes-encrypt-state)
  (dotimes (i 16) (setf (aref dst i) (aref *aes-state* i)))
  nil)

(defun gcm-ghash-1block-arr (blk)
  "Absorb one 16-byte array BLK into *ghash-state* using the active 4-bit Shoup table."
  (declare (type (simple-array (unsigned-byte 8) (16)) blk))
  (let ((xhi (logxor (ghash-pack-be64 *ghash-state* 0) (ghash-pack-be64 blk 0)))
        (xlo (logxor (ghash-pack-be64 *ghash-state* 8) (ghash-pack-be64 blk 8))))
    (declare (type u64 xhi xlo))
    (ghash-mul-block-sw xhi xlo)
    (ghash-unpack-be64 *ghash-state* 0 *ghash-mul-hi*)
    (ghash-unpack-be64 *ghash-state* 8 *ghash-mul-lo*))
  nil)

(defun gcm-put-u64-be (arr off v)
  (declare (type (simple-array (unsigned-byte 8) (16)) arr) (type u32 off) (type u64 v))
  (ghash-unpack-be64 arr off v))

(defun gcm-compute-j0 (iv-ea iv-len)
  "Compute NIST SP 800-38D initial counter block J0 into *gcm-j0*."
  (declare (type u32 iv-ea iv-len))
  (if (= iv-len 12)
      (progn
        (dotimes (i 12) (setf (aref *gcm-j0* i) (mem-read 8 (+ iv-ea i))))
        (setf (aref *gcm-j0* 12) 0
              (aref *gcm-j0* 13) 0
              (aref *gcm-j0* 14) 0
              (aref *gcm-j0* 15) 1))
      (progn
        (ghash-reset)
        (when (> iv-len 0) (ghash-update iv-ea iv-len))
        (gcm-put-u64-be *gcm-len-blk* 0 0)
        (gcm-put-u64-be *gcm-len-blk* 8 (ash (the u64 iv-len) 3))
        (gcm-ghash-1block-arr *gcm-len-blk*)
        (dotimes (i 16) (setf (aref *gcm-j0* i) (aref *ghash-state* i)))))
  nil)

(defun gcm-combine-y-in (y-in y-kern blocks)
  "Set *ghash-state* = (Y-IN * H^BLOCKS) ^ Y-KERN in GF(2^128) via O(log BLOCKS) squaring."
  (declare (type (simple-array (unsigned-byte 8) (16)) y-in y-kern)
           (type u32 blocks))
  (let ((acc-hi (ghash-pack-be64 y-in 0))
        (acc-lo (ghash-pack-be64 y-in 8))
        (base-hi (ghash-pack-be64 *ghash-h* 0))
        (base-lo (ghash-pack-be64 *ghash-h* 8))
        (e blocks))
    (declare (type u64 acc-hi acc-lo base-hi base-lo) (type u32 e))
    (loop while (> e 0) do
      (when (= (logand e 1) 1)
        (ghash-gf128-mul-u64 acc-hi acc-lo base-hi base-lo)
        (setq acc-hi *ghash-mul-hi* acc-lo *ghash-mul-lo*))
      (setq e (ash e -1))
      (when (> e 0)
        (ghash-gf128-mul-u64 base-hi base-lo base-hi base-lo)
        (setq base-hi *ghash-mul-hi* base-lo *ghash-mul-lo*)))
    (ghash-unpack-be64 *ghash-state* 0 (logxor acc-hi (ghash-pack-be64 y-kern 0)))
    (ghash-unpack-be64 *ghash-state* 8 (logxor acc-lo (ghash-pack-be64 y-kern 8))))
  nil)

(defun gcm-finish-tag (aad-len data-len)
  "Finalize GHASH with [len(A)_64 || len(C)_64] and XOR with AES_K(J0) -> *gcm-tag-mask*."
  (declare (type u32 aad-len data-len))
  (gcm-put-u64-be *gcm-len-blk* 0 (ash (the u64 aad-len) 3))
  (gcm-put-u64-be *gcm-len-blk* 8 (ash (the u64 data-len) 3))
  (gcm-ghash-1block-arr *gcm-len-blk*)
  (gcm-aes-encrypt-buf *gcm-tag-mask* *gcm-j0*)
  (dotimes (i 16)
    (setf (aref *gcm-tag-mask* i)
          (logxor (aref *gcm-tag-mask* i) (aref *ghash-state* i))))
  nil)

(defun gcm-hw-run-stitched (encrypt-p ea blocks)
  "Execute the planned native stitched AES-GCM kernel on BLOCKS full 16-byte blocks at EA.
   *gcm-ctr* holds big-endian inc_32(J0) on entry and receives Y_kern on exit.
   Returns 1 on native execution, 0 if hardware dispatch is unavailable."
  (declare (type u32 encrypt-p ea blocks))
  (let ((slot (case *aes-rounds*
                (10 (if (= encrypt-p 1) 0 1))
                (14 (if (= encrypt-p 1) 2 3))
                (t 4))))
    (declare (type u32 slot))
    (if (and (< slot 4)
             (/= *gcm-hw-kind* 0)
             (= (gcm-hw-gate-ok *gcm-hw-req*) 1))
        (let ((entry (gcm-hw-commit-slot slot)))
          (declare (type u32 entry))
          (if (/= entry #xFFFFFFFF)
              (progn
                (host-code-run-mem entry ea blocks *aes-rk* *gcm-ctr*)
                1)
              0))
        0)))

;;; ---- Software reference AES-GCM (encrypt + decrypt) -----------------------------------------

(defun gcm-payload-sw (encrypt-p data-ea data-len)
  "Pure software AES-CTR + 4-bit Shoup GHASH payload pass over DATA-LEN bytes at DATA-EA."
  (declare (type u32 encrypt-p data-ea data-len))
  (let ((off 0))
    (declare (type u32 off))
    (loop while (< off data-len) do
      (gcm-aes-encrypt-buf *gcm-tail-blk* *gcm-ctr*)
      (gcm-inc32-add *gcm-ctr* *gcm-ctr* 1)
      (let ((chunk (if (>= (- data-len off) 16) 16 (- data-len off))))
        (declare (type u32 chunk))
        (dotimes (i chunk)
          (let* ((in-b (mem-read 8 (+ data-ea off i)))
                 (out-b (logxor in-b (aref *gcm-tail-blk* i)))
                 (ct-b (if (= encrypt-p 1) out-b in-b)))
            (declare (type (unsigned-byte 8) in-b out-b ct-b))
            (mem-write 8 (+ data-ea off i) out-b)
            (setf (aref *gcm-tail-blk* i) ct-b)))
        (loop for i from chunk below 16 do
          (setf (aref *gcm-tail-blk* i) 0))
        (gcm-ghash-1block-arr *gcm-tail-blk*)
        (setq off (+ off chunk)))))
  nil)

(defmacro define-aes-gcm-op (name &key encrypt-p sw-p doc)
  "Define a guest-memory AES-128/256-GCM encrypt/decrypt entry point (SW-P selects pure software)."
  `(defun ,name (iv-ea iv-len aad-ea aad-len data-ea data-len tag-ea)
     ,doc
     (declare (type u32 iv-ea iv-len aad-ea aad-len data-ea data-len tag-ea))
     (gcm-ensure-subkey)
     (gcm-compute-j0 iv-ea iv-len)
     (gcm-inc32-add *gcm-ctr* *gcm-j0* 1)
     (ghash-reset)
     ,@(if sw-p
           `((when (> aad-len 0) (ghash-update-sw aad-ea aad-len))
             (when (> data-len 0) (gcm-payload-sw ,(if encrypt-p 1 0) data-ea data-len)))
           `((let ((has-aad 0))
               (declare (type u32 has-aad))
               (when (> aad-len 0)
                 (ghash-update aad-ea aad-len)
                 (setq has-aad 1))
               (when (> data-len 0)
                 (gcm-payload-run ,(if encrypt-p 1 0) data-ea data-len has-aad)))))
     (gcm-finish-tag aad-len data-len)
     ,@(if encrypt-p
           `((dotimes (i 16) (mem-write 8 (+ tag-ea i) (aref *gcm-tag-mask* i)))
             1)
           `((let ((diff 0))
               (declare (type u32 diff))
               (dotimes (i 16)
                 (setq diff (logior diff (logxor (aref *gcm-tag-mask* i) (mem-read 8 (+ tag-ea i))))))
               (if (= diff 0)
                   1
                   (progn
                     (dotimes (i data-len) (mem-write 8 (+ data-ea i) 0))
                     0)))))))

(define-aes-gcm-op aes-gcm-encrypt-sw :encrypt-p t :sw-p t
  :doc "Software AES-128/256-GCM encrypt in place; writes 16-byte authentication tag to TAG-EA.")

(define-aes-gcm-op aes-gcm-decrypt-sw :encrypt-p nil :sw-p t
  :doc "Software AES-128/256-GCM decrypt in place and constant-time tag verify against TAG-EA.
   Returns 1 if authentic, 0 if authentication fails (zeroing DATA-EA on failure).")

;;; ---- Stitched hardware-dispatched AES-GCM (encrypt + decrypt) -------------------------------

(defun gcm-payload-run (encrypt-p data-ea data-len has-aad-y)
  "Run stitched hardware AES-GCM over full 16-byte blocks of DATA-EA and finish any partial tail."
  (declare (type u32 encrypt-p data-ea data-len has-aad-y))
  (let ((blocks (ash data-len -4))
        (done 0))
    (declare (type u32 blocks done))
    (when (> blocks 0)
      (when (= has-aad-y 1)
        (dotimes (i 16) (setf (aref *gcm-y-in* i) (aref *ghash-state* i))))
      (when (= (gcm-hw-run-stitched encrypt-p data-ea blocks) 1)
        (if (= has-aad-y 1)
            (gcm-combine-y-in *gcm-y-in* *gcm-ctr* blocks)
            (dotimes (i 16) (setf (aref *ghash-state* i) (aref *gcm-ctr* i))))
        (setq done (ash blocks 4))
        (when (< done data-len)
          (gcm-inc32-add *gcm-ctr* *gcm-j0* (wrap 32 (1+ blocks))))))
    (when (< done data-len)
      (gcm-payload-sw encrypt-p (+ data-ea done) (- data-len done))))
  nil)

(define-aes-gcm-op aes-gcm-encrypt :encrypt-p t :sw-p nil
  :doc "Stitched single-pass AES-128/256-GCM encrypt in place; writes 16-byte tag to TAG-EA.
   Requires active key loaded via AES-SET-KEY. Returns 1.")

(define-aes-gcm-op aes-gcm-decrypt :encrypt-p nil :sw-p nil
  :doc "Stitched single-pass AES-128/256-GCM decrypt in place and constant-time tag verify.
   Requires active key loaded via AES-SET-KEY. Returns 1 if authentic, 0 on failure
   (zeroing DATA-EA on authentication failure).")
