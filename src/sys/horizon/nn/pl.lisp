;;;; pl.lisp - nn::pl: the shared fonts and Switch 2 built-in fonts mapped natively (UNVERIFIED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/nn/pl.c and src/nx/nn/pl.hook ([SCARLETNX]).
;;;;
;;;; Maps pl:u's shared font memory (*PL-SHM*, kernel/shmem.lisp) read-only into
;;;; guest memory once at first use (SHM-MAP-FREE), answering both the Switch's
;;;; SharedFont APIs and the Switch 2's BuiltInFontData / BuiltInFontDataSet.
;;;; Marked UNVERIFIED until tested against a live font-using game run.

(in-package :sys.horizon.nn)

(defconstant +pl-loaded+ 1)
(defconstant +pl-set-types+ 6)

(declaim (type (unsigned-byte 64) *pl-nn-base*)
         (type (unsigned-byte 8) *pl-said*))
(defparameter *pl-nn-base* 0)             ; guest VA of the read-only shared font mapping, 0 until mapped
(defparameter *pl-said* 0)

(defun pl-nn-reset ()
  "forget the nn::pl font mapping at hook install"
  (setq *pl-nn-base* 0 *pl-said* 0)
  nil)

(defun pl-fonts-base ()
  "guest VA of the shared fonts, mapped read-only on first use -> VA, or 0 on failure (UNVERIFIED)"
  (if (/= *pl-nn-base* 0)
      *pl-nn-base*
      (if (= (pl-make) 0)
          0
          (let ((base (let ((mapped (shm-mapped-at *pl-shm*)))
                        (declare (type (unsigned-byte 64) mapped))
                        (if (/= mapped 0) mapped (shm-map-free *pl-shm* perm-r)))))
            (declare (type (unsigned-byte 64) base))
            (if (= base 0)
                (progn
                  (when (= *pl-said* 0)
                    (setq *pl-said* 1)
                    (say 0 "hooks: nn::pl: no free guest pages for the shared fonts' 0x" (hex +pl-shm-size+ 6) " bytes"))
                  0)
                (progn
                  (setq *pl-nn-base* base)
                  (say 1 "pl: the shared fonts are at 0x" (hex base 10) " in the game, read only")
                  base))))))

(defun nnpl-font-off (kind)
  (declare (type (signed-byte 32) kind))
  (if (and (>= kind 0) (< kind +pl-fonts+)) (aref *pl-off* kind) 0))

(defun nnpl-font-size (kind)
  (declare (type (signed-byte 32) kind))
  (if (and (>= kind 0) (< kind +pl-fonts+)) (aref *pl-size* kind) 0))

(defun nnpl-in-order (count max types addresses sizes data)
  "fill shared font entries in priority order into arrays or SharedFontData structs (UNVERIFIED)"
  (declare (type (unsigned-byte 64) count types addresses sizes data) (type (signed-byte 32) max))
  (let ((base (pl-fonts-base)))
    (declare (type (unsigned-byte 64) base))
    (ww32 count +pl-fonts+)
    (dotimes (i (min (max max 0) +pl-fonts+))
      (let* ((off (aref *pl-off* i))
             (sz (aref *pl-size* i))
             (addr (if (and (/= base 0) (/= sz 0)) (+ base off) 0)))
        (declare (type (unsigned-byte 32) off sz) (type (unsigned-byte 64) addr))
        (if (/= data 0)
            (let ((d (+ data (* i #x18))))
              (declare (type (unsigned-byte 64) d))
              (ww32 d i)
              (ww64 (+ d 8) addr)
              (ww64 (+ d #x10) sz))
            (progn
              (ww32 (+ types (* i 4)) i)
              (ww64 (+ addresses (* i 8)) addr)
              (ww64 (+ sizes (* i 8)) sz))))))
  nil)

(defun nnpl-built-in-font (font kind)
  "fill one BuiltInFontDataOunce (0x18 bytes) for KIND -> 1 if available, 0 otherwise (UNVERIFIED)"
  (declare (type (unsigned-byte 64) font) (type (unsigned-byte 8) kind))
  (let ((base (pl-fonts-base)))
    (declare (type (unsigned-byte 64) base))
    (if (or (= base 0) (>= kind +pl-fonts+) (= (aref *pl-size* kind) 0))
        0
        (progn
          (ww8 font 1)
          (ww8 (+ font 1) 0)
          (ww64 (+ font 8) (+ base (aref *pl-off* kind)))
          (ww64 (+ font #x10) (aref *pl-size* kind))
          1))))

(defhook nnpl-request-shared-font-load "_ZN2nn2pl21RequestSharedFontLoadENS0_14SharedFontTypeE"
  :family nn-pl :ret :void :args ((type :i32))
  :a32 1
  (pl-fonts-base)
  nil)

(defhook nnpl-get-shared-font-load-state "_ZN2nn2pl22GetSharedFontLoadStateENS0_14SharedFontTypeE"
  :family nn-pl :ret :i32 :args ((type :i32))
  :a32 1
  +pl-loaded+)

(defhook nnpl-get-shared-font-size "_ZN2nn2pl17GetSharedFontSizeENS0_14SharedFontTypeE"
  :family nn-pl :ret :usize :args ((type :i32))
  :a32 1
  (pl-fonts-base)
  (nnpl-font-size type))

(defhook nnpl-get-shared-font-address "_ZN2nn2pl20GetSharedFontAddressENS0_14SharedFontTypeE"
  :family nn-pl :ret :addr :args ((type :i32))
  :a32 1
  (let ((base (pl-fonts-base))
        (off (nnpl-font-off type)))
    (declare (type (unsigned-byte 64) base) (type (unsigned-byte 32) off))
    (if (= base 0) 0 (+ base off))))

(defhook nnpl-get-shared-font-in-order-of-priority "_ZN2nn2pl30GetSharedFontInOrderOfPriorityEPiPNS0_14SharedFontTypeEPPKvPmiNS_8settings12LanguageCodeE"
  :family nn-pl :ret :bool :args ((count :addr) (types :addr) (addresses :addr) (sizes :addr) (max :i32) (language :u64))
  (nnpl-in-order count max types addresses sizes 0)
  1)

(defhook nnpl-get-shared-font-in-order-of-priority-for-system "_ZN2nn2pl39GetSharedFontInOrderOfPriorityForSystemEPiPNS0_23SharedFontTypeForSystemEPPKvPmiNS_8settings12LanguageCodeE"
  :family nn-pl :ret :bool :args ((count :addr) (types :addr) (addresses :addr) (sizes :addr) (max :i32) (language :u64))
  (nnpl-in-order count max types addresses sizes 0)
  1)

(defhook nnpl-get-shared-font "_ZN2nn2pl13GetSharedFontEPiPNS0_14SharedFontDataEiNS_8settings12LanguageCodeE"
  :family nn-pl :ret :bool :args ((count :addr) (data :addr) (max :i32) (language :u64))
  (nnpl-in-order count max 0 0 0 data)
  1)

(defhook nnpl-get-built-in-font-data "_ZN2nn2pl18GetBuiltInFontDataEPNS0_20BuiltInFontDataOunceENS0_20BuiltInFontTypeOunceEb"
  :family nn-pl :ret :bool :args ((font :addr) (kind :u8) (flag :bool))
  (nnpl-built-in-font font kind))

(defhook nnpl-get-built-in-font-data-set "_ZN2nn2pl21GetBuiltInFontDataSetEPiPNS0_20BuiltInFontDataOunceEPKNS0_20BuiltInFontTypeOunceEiNS_8settings12LanguageCodeEb"
  :family nn-pl :ret :bool :args ((count :addr) (fonts :addr) (types :addr) (n :i32) (language :u64) (flag :bool))
  (let ((given 0)
        (limit (if (< n +pl-set-types+) n +pl-set-types+)))
    (declare (type (unsigned-byte 32) given) (type (signed-byte 32) limit))
    (dotimes (i (max limit 0))
      (let ((k (wr8 (+ types i))))
        (declare (type (unsigned-byte 8) k))
        (setq given (+ given (nnpl-built-in-font (+ fonts (* given #x18)) k)))))
    (ww32 count given))
  1)
