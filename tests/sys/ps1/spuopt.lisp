;;;; spuopt.lisp - bit-exact parity of batched voice-outer SPU-BATCH-RUN against scalar SPU-SAMPLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each scenario sets up SPU RAM, registers, CD ring, and voice state, snapshots
;;;; the full SPU state, runs N batches via naive scalar SPU-SAMPLE, snapshots the
;;;; reference result, restores the initial snapshot, runs N batches via SPU-BATCH-RUN,
;;;; and compares every voice field, SPU global, and all 512 KiB of SPU RAM byte-for-byte.

(in-package :sys.ps1)

(declaim (type u32 *so-fails* *so-lcg*))
(defparameter *so-fails* 0)
(defparameter *so-lcg* 1234567)

(defun so-rnd ()
  (setq *so-lcg* (logand (+ (* *so-lcg* 1103515245) 12345) #x7FFFFFFF))
  (logand (ash *so-lcg* -16) #xFFFF))

(defun so-chk (name ok)
  (declare (type string name))
  (unless ok
    (setq *so-fails* (+ *so-fails* 1))
    (host-write-string "FAIL: ")
    (host-write-string name)
    (host-newline))
  nil)

;;; ---- full SPU state snapshot (initial + reference) ----------------------------------------

(declaim (type (simple-array (unsigned-byte 8) (524288)) *so-init-ram* *so-ref-ram*)
         (type (simple-array (unsigned-byte 16) (512)) *so-init-reg*)
         (type (simple-array (unsigned-byte 32) (24))
               *so-init-addr* *so-init-rep* *so-init-ctr* *so-init-ectr* *so-init-flg*
               *so-ref-addr*  *so-ref-rep*  *so-ref-ctr*  *so-ref-ectr*  *so-ref-flg*)
         (type (simple-array (signed-byte 32) (24))
               *so-init-env* *so-init-out* *so-init-p1* *so-init-p2*
               *so-ref-env*  *so-ref-out*  *so-ref-p1*  *so-ref-p2*)
         (type (simple-array (unsigned-byte 8) (24)) *so-init-ph* *so-ref-ph*)
         (type (simple-array (signed-byte 16) (768)) *so-init-buf* *so-ref-buf*)
         (type u32 *so-init-endx* *so-init-nt* *so-init-cap* *so-init-irq* *so-init-istat*
                   *so-init-cdrd* *so-init-cdwr* *so-init-rvcur* *so-init-rvph*
                   *so-ref-endx*  *so-ref-nt*  *so-ref-cap*  *so-ref-irq*  *so-ref-istat*
                   *so-ref-cdrd*  *so-ref-cdwr* *so-ref-rvcur* *so-ref-rvph*)
         (type s32 *so-init-noise* *so-init-rvil* *so-init-rvir* *so-init-rvol* *so-init-rvor*
                   *so-ref-noise*  *so-ref-rvil*  *so-ref-rvir*  *so-ref-rvol*  *so-ref-rvor*))

(defparameter *so-init-ram* (make-array 524288 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *so-ref-ram*  (make-array 524288 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *so-init-reg* (make-array 512 :element-type '(unsigned-byte 16) :initial-element 0))

(defparameter *so-init-addr* (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-init-rep*  (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-init-ctr*  (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-init-ectr* (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-init-flg*  (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-init-env*  (make-array 24 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *so-init-out*  (make-array 24 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *so-init-p1*   (make-array 24 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *so-init-p2*   (make-array 24 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *so-init-ph*   (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *so-init-buf*  (make-array 768 :element-type '(signed-byte 16) :initial-element 0))

(defparameter *so-ref-addr* (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-ref-rep*  (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-ref-ctr*  (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-ref-ectr* (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-ref-flg*  (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *so-ref-env*  (make-array 24 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *so-ref-out*  (make-array 24 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *so-ref-p1*   (make-array 24 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *so-ref-p2*   (make-array 24 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *so-ref-ph*   (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *so-ref-buf*  (make-array 768 :element-type '(signed-byte 16) :initial-element 0))

(defparameter *so-init-endx* 0) (defparameter *so-init-nt* 0) (defparameter *so-init-noise* 1)
(defparameter *so-init-cap* 0) (defparameter *so-init-irq* 0) (defparameter *so-init-istat* 0)
(defparameter *so-init-cdrd* 0) (defparameter *so-init-cdwr* 0)
(defparameter *so-init-rvcur* 0) (defparameter *so-init-rvph* 0)
(defparameter *so-init-rvil* 0) (defparameter *so-init-rvir* 0)
(defparameter *so-init-rvol* 0) (defparameter *so-init-rvor* 0)

(defparameter *so-ref-endx* 0) (defparameter *so-ref-nt* 0) (defparameter *so-ref-noise* 1)
(defparameter *so-ref-cap* 0) (defparameter *so-ref-irq* 0) (defparameter *so-ref-istat* 0)
(defparameter *so-ref-cdrd* 0) (defparameter *so-ref-cdwr* 0)
(defparameter *so-ref-rvcur* 0) (defparameter *so-ref-rvph* 0)
(defparameter *so-ref-rvil* 0) (defparameter *so-ref-rvir* 0)
(defparameter *so-ref-rvol* 0) (defparameter *so-ref-rvor* 0)

(defun so-save-init ()
  (let ((b *spu-voices*))
    (dotimes (i 524288) (setf (aref *so-init-ram* i) (aref *spu-ram* i)))
    (dotimes (i 512) (setf (aref *so-init-reg* i) (aref *spu-reg* i)))
    (dotimes (v 24)
      (setf (aref *so-init-addr* v) (aref (spuv-addr b) v)
            (aref *so-init-rep*  v) (aref (spuv-repeat b) v)
            (aref *so-init-ctr*  v) (aref (spuv-counter b) v)
            (aref *so-init-ectr* v) (aref (spuv-envctr b) v)
            (aref *so-init-flg*  v) (aref (spuv-flags b) v)
            (aref *so-init-env*  v) (aref (spuv-env b) v)
            (aref *so-init-out*  v) (aref (spuv-out b) v)
            (aref *so-init-p1*   v) (aref (spuv-prev1 b) v)
            (aref *so-init-p2*   v) (aref (spuv-prev2 b) v)
            (aref *so-init-ph*   v) (aref (spuv-phase b) v)))
    (dotimes (i 768) (setf (aref *so-init-buf* i) (aref (spuv-buf b) i)))
    (setq *so-init-endx* (spuv-endx b) *so-init-nt* (spuv-noise-timer b) *so-init-noise* (spuv-noise b)
          *so-init-cap* *spu-capture* *so-init-irq* *spu-stat-irq* *so-init-istat* *i-stat*
          *so-init-cdrd* *cd-rd* *so-init-cdwr* *cd-wr*
          *so-init-rvcur* *rv-cur* *so-init-rvph* *rv-phase*
          *so-init-rvil* *rv-inl* *so-init-rvir* *rv-inr* *so-init-rvol* *rv-outl* *so-init-rvor* *rv-outr*))
  nil)

(defun so-restore-init ()
  (let ((b *spu-voices*))
    (dotimes (i 524288) (setf (aref *spu-ram* i) (aref *so-init-ram* i)))
    (dotimes (i 512) (setf (aref *spu-reg* i) (aref *so-init-reg* i)))
    (dotimes (v 24)
      (setf (aref (spuv-addr b) v) (aref *so-init-addr* v)
            (aref (spuv-repeat b) v) (aref *so-init-rep* v)
            (aref (spuv-counter b) v) (aref *so-init-ctr* v)
            (aref (spuv-envctr b) v) (aref *so-init-ectr* v)
            (aref (spuv-flags b) v) (aref *so-init-flg* v)
            (aref (spuv-env b) v) (aref *so-init-env* v)
            (aref (spuv-out b) v) (aref *so-init-out* v)
            (aref (spuv-prev1 b) v) (aref *so-init-p1* v)
            (aref (spuv-prev2 b) v) (aref *so-init-p2* v)
            (aref (spuv-phase b) v) (aref *so-init-ph* v)))
    (dotimes (i 768) (setf (aref (spuv-buf b) i) (aref *so-init-buf* i)))
    (setf (spuv-endx b) *so-init-endx* (spuv-noise-timer b) *so-init-nt* (spuv-noise b) *so-init-noise*)
    (setq *spu-capture* *so-init-cap* *spu-stat-irq* *so-init-irq* *i-stat* *so-init-istat*
          *cd-rd* *so-init-cdrd* *cd-wr* *so-init-cdwr*
          *rv-cur* *so-init-rvcur* *rv-phase* *so-init-rvph*
          *rv-inl* *so-init-rvil* *rv-inr* *so-init-rvir* *rv-outl* *so-init-rvol* *rv-outr* *so-init-rvor*))
  nil)

(defun so-save-ref ()
  (let ((b *spu-voices*))
    (dotimes (i 524288) (setf (aref *so-ref-ram* i) (aref *spu-ram* i)))
    (dotimes (v 24)
      (setf (aref *so-ref-addr* v) (aref (spuv-addr b) v)
            (aref *so-ref-rep*  v) (aref (spuv-repeat b) v)
            (aref *so-ref-ctr*  v) (aref (spuv-counter b) v)
            (aref *so-ref-ectr* v) (aref (spuv-envctr b) v)
            (aref *so-ref-flg*  v) (aref (spuv-flags b) v)
            (aref *so-ref-env*  v) (aref (spuv-env b) v)
            (aref *so-ref-out*  v) (aref (spuv-out b) v)
            (aref *so-ref-p1*   v) (aref (spuv-prev1 b) v)
            (aref *so-ref-p2*   v) (aref (spuv-prev2 b) v)
            (aref *so-ref-ph*   v) (aref (spuv-phase b) v)))
    (dotimes (i 768) (setf (aref *so-ref-buf* i) (aref (spuv-buf b) i)))
    (setq *so-ref-endx* (spuv-endx b) *so-ref-nt* (spuv-noise-timer b) *so-ref-noise* (spuv-noise b)
          *so-ref-cap* *spu-capture* *so-ref-irq* *spu-stat-irq* *so-ref-istat* *i-stat*
          *so-ref-cdrd* *cd-rd* *so-ref-cdwr* *cd-wr*
          *so-ref-rvcur* *rv-cur* *so-ref-rvph* *rv-phase*
          *so-ref-rvil* *rv-inl* *so-ref-rvir* *rv-inr* *so-ref-rvol* *rv-outl* *so-ref-rvor* *rv-outr*))
  nil)

(defun so-compare-ref (label)
  (declare (type string label))
  (let ((b *spu-voices*) (diffs 0))
    (declare (type u32 diffs))
    (dotimes (i 524288)
      (unless (= (aref *spu-ram* i) (aref *so-ref-ram* i))
        (setq diffs (+ diffs 1))))
    (dotimes (v 24)
      (unless (and (= (aref (spuv-addr b) v) (aref *so-ref-addr* v))
                   (= (aref (spuv-repeat b) v) (aref *so-ref-rep* v))
                   (= (aref (spuv-counter b) v) (aref *so-ref-ctr* v))
                   (= (aref (spuv-envctr b) v) (aref *so-ref-ectr* v))
                   (= (aref (spuv-flags b) v) (aref *so-ref-flg* v))
                   (= (aref (spuv-env b) v) (aref *so-ref-env* v))
                   (= (aref (spuv-out b) v) (aref *so-ref-out* v))
                   (= (aref (spuv-prev1 b) v) (aref *so-ref-p1* v))
                   (= (aref (spuv-prev2 b) v) (aref *so-ref-p2* v))
                   (= (aref (spuv-phase b) v) (aref *so-ref-ph* v)))
        (setq diffs (+ diffs 1))))
    (dotimes (i 768)
      (unless (= (aref (spuv-buf b) i) (aref *so-ref-buf* i))
        (setq diffs (+ diffs 1))))
    (unless (and (= (spuv-endx b) *so-ref-endx*)
                 (= (spuv-noise-timer b) *so-ref-nt*)
                 (= (spuv-noise b) *so-ref-noise*)
                 (= *spu-capture* *so-ref-cap*)
                 (= *spu-stat-irq* *so-ref-irq*)
                 (= *i-stat* *so-ref-istat*)
                 (= *cd-rd* *so-ref-cdrd*)
                 (= *cd-wr* *so-ref-cdwr*)
                 (= *rv-cur* *so-ref-rvcur*)
                 (= *rv-phase* *so-ref-rvph*)
                 (= *rv-inl* *so-ref-rvil*)
                 (= *rv-inr* *so-ref-rvir*)
                 (= *rv-outl* *so-ref-rvol*)
                 (= *rv-outr* *so-ref-rvor*))
      (setq diffs (+ diffs 1)))
    (so-chk label (= diffs 0)))
  nil)

(defun so-run-parity (label batches)
  (declare (type string label) (type u32 batches))
  (setq *audio-on* 0 *spu-out* 2)
  (so-save-init)
  (dotimes (n batches)
    (dotimes (k spu-batch) (spu-sample)))
  (so-save-ref)
  (so-restore-init)
  (dotimes (n batches)
    (spu-batch-run))
  (so-compare-ref label)
  nil)

(defun so-write-adpcm (addr nblocks loop-end-flags)
  "fill NBLOCKS 16-byte ADPCM blocks starting at ADDR with varied shifts/filters and deterministic payload"
  (declare (type u32 addr nblocks loop-end-flags))
  (dotimes (blk nblocks)
    (let ((a (+ addr (* 16 blk)))
          (sh (mod (+ blk 2) 13))
          (flt (mod blk 5))
          (fl (cond ((= blk 0) 4)
                    ((= blk (- nblocks 1)) loop-end-flags)
                    (t 0))))
      (declare (type u32 a sh flt fl))
      (setf (aref *spu-ram* a) (logior sh (ash flt 4))
            (aref *spu-ram* (+ a 1)) fl)
      (dotimes (j 14)
        (setf (aref *spu-ram* (+ a 2 j)) (logand (so-rnd) #xFF)))))
  nil)

(defun so-setup-voice (v start pitch adsr1 adsr2 voll volr)
  (declare (type u8 v) (type u32 start) (type u16 pitch adsr1 adsr2 voll volr))
  (setf (devreg spu ssa v) (ash start -3)
        (devreg spu pitch v) pitch
        (devreg spu adsr1 v) adsr1
        (devreg spu adsr2 v) adsr2
        (devreg spu voll v) voll
        (devreg spu volr v) volr)
  nil)

(defun so-fill-reverb-regs (esa dapf1-zero)
  (declare (type u16 esa) (type u8 dapf1-zero))
  (setf (devreg spu esa) esa
        (devreg spu evoll) #x3800
        (devreg spu evolr) #x3400)
  (setq *rv-cur* (logand (* 8 esa) #x7FFFE))
  (dotimes (i 32)
    (let ((r (so-rnd)))
      (declare (type u16 r))
      (setf (devreg spu reverb i)
            (cond ((and (= dapf1-zero 1) (= i 0)) 0)
                  ((< i 2) (logand r #x00FF))
                  ((< i 10) r)
                  ((< i 30) (logand r #x03FF))
                  (t #x6000)))))
  nil)

(defun test-ps1-spuopt ()
  ;; 1. Silent/idle voices + silent voice crossing block boundary to Loop End without Repeat & IRQ9
  (ps1-reset)
  (so-write-adpcm #x1000 4 1)
  (setf (devreg spu ram-ctrl) 4
        (devreg spu attr) #xC040
        (devreg spu irqa) (ash #x1020 -3))
  (so-setup-voice 0 #x1000 #x1000 #x0000 #x0000 #x3FFF #x3FFF)
  (setf (aref (spuv-addr *spu-voices*) 0) #x1000
        (aref (spuv-repeat *spu-voices*) 0) #x1000
        (aref (spuv-phase *spu-voices*) 0) 4
        (aref (spuv-env *spu-voices*) 0) 0
        (aref (spuv-counter *spu-voices*) 0) #x18000)
  (so-run-parity "1 silent voices + silent block fetch + IRQ9" 6)
  (so-chk "1 IRQ9 fired on silent fetch" (and (= *spu-stat-irq* 1) (= (bit-at *i-stat* +irq-spu+) 1)))

  ;; 2. Single active voice (ADPCM decode, loop start/end, ADSR attack->decay->sustain)
  (ps1-reset)
  (so-write-adpcm #x2000 6 3)
  (setf (devreg spu ram-ctrl) 4 (devreg spu attr) #xC000
        (devreg spu mvoll) #x3FFF (devreg spu mvolr) #x3FFF)
  (so-setup-voice 1 #x2000 #x1234 #x0A3C #x4D48 #x3000 #x2000)
  (spu-key-on 2)
  (so-run-parity "2 single active voice" 12)

  ;; 3. All 24 voices active simultaneously (varied pitches, ADSR, sweep vols, EON, noise, capture)
  (ps1-reset)
  (so-write-adpcm #x2000 8 3)
  (so-write-adpcm #x3000 5 1)
  (so-write-adpcm #x4000 6 3)
  (setf (devreg spu ram-ctrl) 4 (devreg spu attr) #xCE01
        (devreg spu mvoll) #x3FFF (devreg spu mvolr) #x3FFF
        (devreg spu avoll) #x4000 (devreg spu avolr) #x4000
        (devreg spu non 0) #x0104 (devreg spu non 1) #x0010
        (devreg spu eon 0) #x5555 (devreg spu eon 1) #x00AA)
  (dotimes (k 400)
    (cd-ring-push (- (so-rnd) 32768) (- (so-rnd) 32768)))
  (dotimes (v 24)
    (let ((start (cond ((= (mod v 3) 0) #x2000) ((= (mod v 3) 1) #x3000) (t #x4000)))
          (pitch (+ #x0400 (* v #x0180)))
          (adsr1 (if (logbitp 0 v) #x9318 #x0A3C))
          (adsr2 (if (logbitp 1 v) #xC724 #x7FC0))
          (voll (if (= (mod v 5) 0) #xA000 #x2800))
          (volr (if (= (mod v 5) 0) #x8000 #x3000)))
      (declare (type u32 start) (type u16 pitch adsr1 adsr2 voll volr))
      (so-setup-voice v start pitch adsr1 adsr2 voll volr)))
  (spu-key-on #xFFFFFF)
  (so-run-parity "3 24 active voices + noise + CD + sweep vols" 10)
  ;; Key off half the voices and test release transitions + ENVX written while phase=0
  (spu-key-off #x555555)
  (setf (aref (spuv-phase *spu-voices*) 6) 0 (aref (spuv-env *spu-voices*) 6) #x1234)
  (so-run-parity "3b key-off release + phase=0 nonzero ENVX" 8)

  ;; 4. Chained PMON (v0 -> v1 -> v2 -> v3 -> v4, including silent voice in chain and noise modulator)
  (ps1-reset)
  (so-write-adpcm #x2000 8 3)
  (setf (devreg spu ram-ctrl) 4 (devreg spu attr) #xCE00
        (devreg spu mvoll) #x3FFF (devreg spu mvolr) #x3FFF
        (devreg spu pmon 0) #x003E (devreg spu pmon 1) #x0000
        (devreg spu non 0) #x0004)
  (dotimes (v 6)
    (so-setup-voice v #x2000 (+ #x0C00 (* v #x0300)) #x0000 #x0000 #x3FFF #x3FFF))
  (spu-key-on #x3F)
  ;; Make voice 4 silent with nonzero pitch inside the PMON chain (v3 -> v4(silent) -> v5)
  (setf (aref (spuv-phase *spu-voices*) 4) 0 (aref (spuv-env *spu-voices*) 4) 0)
  (so-run-parity "4 chained PMON + silent voice in PMON chain + noise" 10)

  ;; 5. Reverb enabled (ATTR.7 = 1, EON, CD reverb ATTR.2, wrap-around near 7FFFEh, dapf1=0 aliasing, both rv-phase)
  (ps1-reset)
  (so-write-adpcm #x2000 6 3)
  (so-fill-reverb-regs #xE000 1)
  (setq *rv-cur* #x7FFF8 *rv-phase* 1 *rv-inl* 1234 *rv-inr* -5678)
  (dotimes (i 256)
    (setf (aref *spu-ram* (+ #x70000 i)) (logand (so-rnd) #xFF)
          (aref *spu-ram* (- #x7FFFF i)) (logand (so-rnd) #xFF)))
  (setf (devreg spu ram-ctrl) 4 (devreg spu attr) #xC085
        (devreg spu mvoll) #x3FFF (devreg spu mvolr) #x3FFF
        (devreg spu avoll) #x3000 (devreg spu avolr) #x3000
        (devreg spu eon 0) #x00FF (devreg spu eon 1) #x000F)
  (dotimes (k 300)
    (cd-ring-push (- (so-rnd) 32768) (- (so-rnd) 32768)))
  (dotimes (v 8)
    (so-setup-voice v #x2000 (+ #x0800 (* v #x0200)) #x0A3C #x4D48 #x2800 #x2400))
  (spu-key-on #xFF)
  (so-run-parity "5 reverb enabled + wrap-around + dapf1=0 + rv-phase=1 + CD reverb" 10)

  ;; 6. Reverb disabled (ATTR.7 = 0) with nonzero initial *rv-outl*/*rv-outr* and *rv-phase* = 0 / 1
  (setf (devreg spu attr) #xC000)
  (setq *rv-phase* 0 *rv-outl* 4321 *rv-outr* -8765 *rv-inl* 111 *rv-inr* -222)
  (so-run-parity "6a reverb disabled with residual rv-out and rv-phase=0" 4)
  (setq *rv-phase* 1 *rv-outl* 1234 *rv-outr* -4321 *rv-inl* 333 *rv-inr* -444)
  (so-run-parity "6b reverb disabled with residual rv-out and rv-phase=1" 4)

  ;; 7. Capture IRQ9 + voice decode IRQ9 during active reverb
  (ps1-reset)
  (so-write-adpcm #x2000 6 3)
  (so-fill-reverb-regs #xE000 0)
  (setf (devreg spu ram-ctrl) #x000C
        (devreg spu attr) #xC0C1
        (devreg spu irqa) (ash #x0820 -3)
        (devreg spu eon 0) #x000F)
  (dotimes (v 4)
    (so-setup-voice v #x2000 #x1000 #x0000 #x0000 #x3000 #x3000))
  (spu-key-on #x0F)
  (so-run-parity "7a capture IRQ9 with active reverb" 4)
  (so-chk "7a capture IRQ9 fired" (and (= *spu-stat-irq* 1) (= (bit-at *i-stat* +irq-spu+) 1)))
  ;; Voice decode IRQ9 with active reverb
  (setq *spu-stat-irq* 0 *i-stat* 0)
  (setf (devreg spu irqa) (ash #x2020 -3))
  (so-run-parity "7b voice decode IRQ9 with active reverb" 4)
  (so-chk "7b voice decode IRQ9 fired" (and (= *spu-stat-irq* 1) (= (bit-at *i-stat* +irq-spu+) 1)))

  ;; 8. RAM-aliasing fallback: voice playing from capture buffer (< 1000h) and from reverb area (>= ESA)
  (ps1-reset)
  (so-write-adpcm #x0800 4 3)
  (setf (devreg spu ram-ctrl) 4 (devreg spu attr) #xC000)
  (so-setup-voice 1 #x0800 #x1000 #x0000 #x0000 #x3FFF #x3FFF)
  (spu-key-on 2)
  (so-chk "8a spu-batch-safe-p rejects capture RAM voice" (not (spu-batch-safe-p (devreg spu attr))))
  (so-run-parity "8a RAM-aliasing fallback (capture RAM)" 4)

  (ps1-reset)
  (so-fill-reverb-regs #xE000 0)
  (so-write-adpcm #x70000 4 3)
  (setf (devreg spu ram-ctrl) 4 (devreg spu attr) #xC080 (devreg spu eon 0) 1)
  (so-setup-voice 0 #x70000 #x1000 #x0000 #x0000 #x3FFF #x3FFF)
  (spu-key-on 1)
  (so-chk "8b spu-batch-safe-p rejects reverb RAM voice" (not (spu-batch-safe-p (devreg spu attr))))
  (so-run-parity "8b RAM-aliasing fallback (reverb RAM)" 4)

  (if (= *so-fails* 0)
      (host-write-string "ps1_spuopt: PASS (0 failures)")
      (host-write-string "ps1_spuopt: FAIL"))
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-ps1-spuopt))

(main)
