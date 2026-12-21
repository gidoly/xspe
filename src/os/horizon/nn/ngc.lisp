;;;; ngc.lisp - nn::ngc::ProfanityFilter without an ngc:u session or word lists.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/ngc.c and ngc.hook ([SCARLETNX]). *(UNVERIFIED)*

(in-package :os.horizon.nn)

(defconstant +rc-ngc-not-initialized+ #x292)      ; 146-1
(defconstant +rc-ngc-already-initialized+ #x492)  ; 146-2
(defconstant +rc-ngc-null+ #x692)                 ; 146-3
(defconstant +rc-ngc-size+ #x892)                 ; 146-4
(defconstant +rc-ngc-encoding+ #xA92)             ; 146-5
(defconstant +ngc-work-min+ #x20000)
(defconstant +ngc-words-max+ #x10)
(defconstant +ngc-content-version+ 1)

(defconstant +ngc-language+ #x08)
(defconstant +ngc-initialized+ #x09)
(defconstant +ngc-modes+ #x0C)
(defconstant +ngc-work+ #x18)
(defconstant +ngc-work-size+ #x20)
(defconstant +ngc-heap+ #x28)

(defun ngc-utf8-ok-p (a)
  "true when NUL-terminated UTF-8 string at guest VA A is valid"
  (declare (type (unsigned-byte 64) a))
  (let ((p a))
    (declare (type (unsigned-byte 64) p))
    (loop
      (let ((b (wr8 p)))
        (declare (type (unsigned-byte 8) b))
        (setq p (+ p 1))
        (when (= b 0) (return t))
        (let ((more (cond ((< b #x80) 0)
                          ((and (>= b #xC2) (<= b #xDF)) 1)
                          ((and (>= b #xE0) (<= b #xEF)) 2)
                          ((and (>= b #xF0) (<= b #xF4)) 3)
                          (t -1))))
          (declare (type (signed-byte 32) more))
          (when (< more 0) (return nil))
          (dotimes (k more)
            (declare (ignore k))
            (unless (= (logand (wr8 p) #xC0) #x80)
              (return-from ngc-utf8-ok-p nil))
            (setq p (+ p 1))))))))

(defun ngc-u16 (p)
  (declare (type (unsigned-byte 64) p))
  (logior (wr8 p) (ash (wr8 (+ p 1)) 8)))

(defun ngc-utf16-ok-p (a)
  "true when NUL-terminated UTF-16 string at guest VA A has valid surrogate pairs"
  (declare (type (unsigned-byte 64) a))
  (let ((p a))
    (declare (type (unsigned-byte 64) p))
    (loop
      (let ((u (ngc-u16 p)))
        (declare (type (unsigned-byte 32) u))
        (setq p (+ p 2))
        (when (= u 0) (return t))
        (when (and (>= u #xDC00) (<= u #xDFFF)) (return nil))
        (when (and (>= u #xD800) (<= u #xDBFF))
          (let ((low (ngc-u16 p)))
            (declare (type (unsigned-byte 32) low))
            (setq p (+ p 2))
            (unless (and (>= low #xDC00) (<= low #xDFFF))
              (return nil))))))))

(defun ngc-mask-impl (self count text utf16-p)
  (declare (type (unsigned-byte 64) self count text) (type (unsigned-byte 8) utf16-p))
  (cond ((= self 0) +rc-ngc-null+)
        ((= (wr8 (+ self +ngc-initialized+)) 0) +rc-ngc-not-initialized+)
        ((= text 0) +rc-ngc-null+)
        ((not (if (/= utf16-p 0) (ngc-utf16-ok-p text) (ngc-utf8-ok-p text))) +rc-ngc-encoding+)
        (t (when (/= count 0) (ww32 count 0))
           0)))

(defun ngc-check-impl (self out words n utf16-p)
  (declare (type (unsigned-byte 64) self out words n) (type (unsigned-byte 8) utf16-p))
  (cond ((= self 0) +rc-ngc-null+)
        ((= (wr8 (+ self +ngc-initialized+)) 0) +rc-ngc-not-initialized+)
        ((or (= out 0) (= words 0)) +rc-ngc-null+)
        ((> n +ngc-words-max+) +rc-ngc-size+)
        (t (dotimes (i n)
             (let ((w (wr64 (+ words (* i 8)))))
               (declare (type (unsigned-byte 64) w))
               (when (= w 0) (return-from ngc-check-impl +rc-ngc-null+))
               (unless (if (/= utf16-p 0) (ngc-utf16-ok-p w) (ngc-utf8-ok-p w))
                 (return-from ngc-check-impl +rc-ngc-encoding+))))
           (dotimes (i n) (ww32 (+ out (* i 4)) 0))
           0)))

(defhook nnngc-initialize "_ZN2nn3ngc15ProfanityFilter10InitializeEPvmb"
  :family nn-ngc :ret :u32 :args ((self :addr) (work :addr) (size :u64) (language :bool))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF
  (cond ((or (= self 0) (= work 0)) +rc-ngc-null+)
        ((< size +ngc-work-min+) +rc-ngc-size+)
        ((/= (wr8 (+ self +ngc-initialized+)) 0) +rc-ngc-already-initialized+)
        (t (dotimes (i (- +ngc-work+ +ngc-modes+)) (ww8 (+ self +ngc-modes+ i) 0))
           (ww64 (+ self +ngc-work+) work)
           (ww64 (+ self +ngc-work-size+) size)
           (ww64 (+ self +ngc-heap+) 0)
           (ww8 (+ self +ngc-language+) (logand language 1))
           (ww8 (+ self +ngc-initialized+) 1)
           0)))

(defhook nnngc-finalize "_ZN2nn3ngc15ProfanityFilter8FinalizeEv"
  :family nn-ngc :ret :void :args ((self :addr))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF
  (when (and (/= self 0) (/= (wr8 (+ self +ngc-initialized+)) 0))
    (ww64 (+ self +ngc-heap+) 0)
    (ww8 (+ self +ngc-initialized+) 0))
  nil)

(defhook nnngc-finalize "_ZN2nn3ngc15ProfanityFilterD2Ev"
  :family nn-ngc :ret :void :args ((self :addr))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF)

(defhook nnngc-get-content-version "_ZN2nn3ngc15ProfanityFilter17GetContentVersionEv"
  :family nn-ngc :ret :u32 :args ((self :addr))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF
  (declare (ignore self))
  +ngc-content-version+)

(defhook nnngc-mask "_ZN2nn3ngc15ProfanityFilter24MaskProfanityWordsInTextEPiPcj"
  :family nn-ngc :ret :u32 :args ((self :addr) (count :addr) (text :addr) (patterns :u32))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF
  (declare (ignore patterns))
  (ngc-mask-impl self count text 0))

(defhook nnngc-mask16 "_ZN2nn3ngc15ProfanityFilter24MaskProfanityWordsInTextEPiPDsj"
  :family nn-ngc :ret :u32 :args ((self :addr) (count :addr) (text :addr) (patterns :u32))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF
  (declare (ignore patterns))
  (ngc-mask-impl self count text 1))

(defhook nnngc-mask16 "_ZN2nn3ngc15ProfanityFilter24MaskProfanityWordsInTextEPiPtj"
  :family nn-ngc :ret :u32 :args ((self :addr) (count :addr) (text :addr) (patterns :u32))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF)

(defhook nnngc-check "_ZN2nn3ngc15ProfanityFilter19CheckProfanityWordsEPjjPPKcm"
  :family nn-ngc :ret :u32 :args ((self :addr) (out :addr) (patterns :u32) (words :addr) (n :u64))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF
  (declare (ignore patterns))
  (ngc-check-impl self out words n 0))

(defhook nnngc-check16 "_ZN2nn3ngc15ProfanityFilter19CheckProfanityWordsEPjjPPKDsm"
  :family nn-ngc :ret :u32 :args ((self :addr) (out :addr) (patterns :u32) (words :addr) (n :u64))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF
  (declare (ignore patterns))
  (ngc-check-impl self out words n 1))

(defhook nnngc-check16 "_ZN2nn3ngc15ProfanityFilter19CheckProfanityWordsEPjjPPKtm"
  :family nn-ngc :ret :u32 :args ((self :addr) (out :addr) (patterns :u32) (words :addr) (n :u64))
  :key :sdk :lo #x100000 :hi #xFFFFFFFF)
