;;;; errata.lisp - known faults of other x86-64 models checked against our definitions (#4068, [CRYPTONOTES-15]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Loaded with src/isa/x86/bus.lisp right after state.lisp so every x86m/ memory
;;;; operand read goes through x86-bus-read*, letting each VEX memory form run at
;;;; the exact end of a mapped page (#x1000) and fail if a single byte past its
;;;; architectural operand width is touched.

(in-package :isa.x86)

(defvar *cpu* (make-x86))
(defvar *checks* 0)
(defvar *failed* 0)

(defun echeck (what got want)
  (setq *checks* (+ *checks* 1))
  (unless (equal got want)
    (setq *failed* (+ *failed* 1))
    (format t "FAIL ~A: got ~X, want ~X~%" what got want)))

(defun lanes (w &rest values)
  (let ((v 0) (i 0))
    (dolist (x values v)
      (setq v (logior v (ash (ldb (byte w 0) x) (* w i))))
      (setq i (+ i 1)))))

(defun xmm (n) (aref (x86-xmm *cpu*) n))
(defun ymm (n) (x86-vreg *cpu* n 256))
(defun zmm (n) (x86-vreg512 *cpu* n))
(defun set-xmm (n v)
  (setf (aref (x86-xmm *cpu*) n) (ldb (byte 128 0) v)
        (aref (x86-ymmh *cpu*) n) (ldb (byte 128 128) v)))
(defun set-zmm (n v) (x86-set-vreg512 *cpu* n v))

(defmacro x86-run (form &rest args)
  `(,(x86f-fn (find-x86-form form)) *cpu* ,@args))

;;; ---- page-bounded bus window [#x0F00, #x1000) ---------------------------------------------

(defconstant +page-base+ #x0F00)
(defconstant +page-end+  #x1000)

(defvar *page* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *bus-min* #xFFFFFFFFFFFFFFFF)
(defvar *bus-max* 0)
(defvar *bus-oob* 0)

(defun bus-reset ()
  (dotimes (i 256) (setf (aref *page* i) 0))
  (setq *bus-min* #xFFFFFFFFFFFFFFFF *bus-max* 0 *bus-oob* 0))

(defun bus-poke-le (addr bytes val)
  (dotimes (i bytes)
    (setf (aref *page* (- (+ addr i) +page-base+)) (ldb (byte 8 (* 8 i)) val))))

(defun bus-read-n (a n)
  (let ((end (+ a n)))
    (when (or (< a +page-base+) (> end +page-end+))
      (setq *bus-oob* (+ *bus-oob* 1))
      (return-from bus-read-n 0))
    (when (< a *bus-min*) (setq *bus-min* a))
    (when (> end *bus-max*) (setq *bus-max* end))
    (let ((v 0))
      (dotimes (i n v)
        (setq v (logior v (ash (aref *page* (- (+ a i) +page-base+)) (* 8 i))))))))

(defun x86-bus-read8  (a) (declare (type u64 a)) (bus-read-n a 1))
(defun x86-bus-read16 (a) (declare (type u64 a)) (bus-read-n a 2))
(defun x86-bus-read32 (a) (declare (type u64 a)) (bus-read-n a 4))
(defun x86-bus-read64 (a) (declare (type u64 a)) (bus-read-n a 8))

;;; ---- Row 1: sail-x86 patch 4 (vpshufb byte granularity & EVEX opmask refusal) -------------
;;; [CRYPTONOTES-15]: sail-x86 masked vpshufb took one mask bit per 128-bit lane instead of
;;; one per byte. Verify our unmasked VEX/EVEX vpshufb forms shuffle byte-by-byte within each
;;; 128-bit lane (MSB bit 7 zeroes the byte, bits 3..0 select within the lane, bits 6..4 ignored),
;;; and that EVEX encodings with any opmask (aaa != 0) or zeroing (z != 0) are refused by
;;; x86-decode rather than silently decoded without per-byte masking.

(let ((s128 (lanes 8 #x10 #x11 #x12 #x13 #x14 #x15 #x16 #x17
                     #x18 #x19 #x1A #x1B #x1C #x1D #x1E #x1F))
      (c128 (lanes 8 #x0F #x80 #x70 #x01 #xFF #x12 #x00 #x81
                     #x08 #x09 #x2A #x0B #x9C #x0D #x0E #x3F))
      (w128 (lanes 8 #x1F #x00 #x10 #x11 #x00 #x12 #x10 #x00
                     #x18 #x19 #x1A #x1B #x00 #x1D #x1E #x1F)))
  ;; VEX.128 vpshufb
  (setq *cpu* (make-x86))
  (set-xmm 1 s128) (set-xmm 2 c128)
  (x86-run vpshufb.xmm.xmm.xmm/m128 0 1 2)
  (echeck "vpshufb vex.128" (xmm 0) w128)
  ;; EVEX.128 vpshufb (unmasked)
  (setq *cpu* (make-x86))
  (set-xmm 1 s128) (set-xmm 2 c128)
  (x86-run vpshufb.xmm.xmm.xmm/m128~2 0 1 2)
  (echeck "vpshufb evex.128" (xmm 0) w128)
  ;; VEX.256 vpshufb: two independent 128-bit lanes
  (let ((s256 (logior s128 (ash (logxor s128 (lanes 64 #x2020202020202020 #x2020202020202020)) 128)))
        (c256 (logior c128 (ash (lanes 8 #x00 #x01 #x82 #x03 #x04 #x05 #x06 #x07
                                         #x88 #x09 #x0A #x0B #x0C #x0D #x0E #x8F) 128)))
        (w256 (logior w128 (ash (lanes 8 #x30 #x31 #x00 #x33 #x34 #x35 #x36 #x37
                                         #x00 #x39 #x3A #x3B #x3C #x3D #x3E #x00) 128))))
    (setq *cpu* (make-x86))
    (set-xmm 1 s256) (set-xmm 2 c256)
    (x86-run vpshufb.ymm.ymm.ymm/m256 0 1 2)
    (echeck "vpshufb vex.256" (ymm 0) w256))
  ;; EVEX.512 vpshufb: four independent 128-bit lanes
  (let ((s512 (lanes 128 s128
                         (logxor s128 (lanes 64 #x2020202020202020 #x2020202020202020))
                         (logxor s128 (lanes 64 #x4040404040404040 #x4040404040404040))
                         (logxor s128 (lanes 64 #x6060606060606060 #x6060606060606060))))
        (c512 (lanes 128 c128 c128 c128 c128))
        (w512 (lanes 128 w128
                         (lanes 8 #x3F #x00 #x30 #x31 #x00 #x32 #x30 #x00
                                  #x38 #x39 #x3A #x3B #x00 #x3D #x3E #x3F)
                         (lanes 8 #x5F #x00 #x50 #x51 #x00 #x52 #x50 #x00
                                  #x58 #x59 #x5A #x5B #x00 #x5D #x5E #x5F)
                         (lanes 8 #x7F #x00 #x70 #x71 #x00 #x72 #x70 #x00
                                  #x78 #x79 #x7A #x7B #x00 #x7D #x7E #x7F))))
    (setq *cpu* (make-x86))
    (set-zmm 1 s512) (set-zmm 2 c512)
    (x86-run vpshufb.zmm.zmm.zmm/m512 0 1 2)
    (echeck "vpshufb evex.512" (zmm 0) w512)))

;; Encodings from llvm-mc -triple=x86_64 -mattr=+avx512bw,+avx512vl -show-encoding (LLVM 23.1.7)
(defun decode-bytes (bytes)
  (let ((buf (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
        (ins (make-x86-insn)))
    (loop for b in bytes for i from 0 do (setf (aref buf i) b))
    (x86-decode buf 0 ins)))

(echeck "vpshufb vex.128 decodes"
        (>= (decode-bytes '(#xC4 #xE2 #x71 #x00 #xC2)) 0) t)
(echeck "vpshufb evex.128 unmasked decodes"
        (>= (decode-bytes '(#x62 #xF2 #x75 #x08 #x00 #xC2)) 0) t)
(echeck "vpshufb evex.512 unmasked decodes"
        (>= (decode-bytes '(#x62 #xF2 #x75 #x48 #x00 #xC2)) 0) t)
;; Masked EVEX forms must be refused (-1), never silently decoded as unmasked
(echeck "vpshufb evex.128 {k1} refused"
        (decode-bytes '(#x62 #xF2 #x75 #x09 #x00 #xC2)) -1)
(echeck "vpshufb evex.128 {k1}{z} refused"
        (decode-bytes '(#x62 #xF2 #x75 #x89 #x00 #xC2)) -1)
(echeck "vpshufb evex.512 {k3} refused"
        (decode-bytes '(#x62 #xF2 #x75 #x4B #x00 #xC2)) -1)

;;; ---- Row 2: sail-x86 patch 11 (VEX memory operand widths at page boundary #x1000) ---------
;;; [CRYPTONOTES-15]: sail-x86 over-read 32 bytes for VEX 0F 51..5F, vpermilps, vpermilpd,
;;; vcvtpd2dq, and 16 bytes for vmovddup and vcvtdq2pd regardless of operand width.
;;; Place every memory operand flush against +page-end+ (#x1000) and verify both the exact
;;; read span [#x1000 - bytes, #x1000) with zero out-of-bounds reads and the computed result.

(defmacro check-vex-mem (form bytes mem-val src1-val want-res &key imm ymm-p)
  (let* ((f (find-x86-form form))
         (mfn (x86-mem-fn-name form))
         (ea (- +page-end+ bytes))
         (args (cond ((and src1-val imm) `(0 1 ,ea ,imm))
                     (src1-val           `(0 1 ,ea))
                     (imm                `(0 ,ea ,imm))
                     (t                  `(0 ,ea)))))
    (declare (ignore f))
    `(progn
       (setq *cpu* (make-x86))
       (setf (x86-mxcsr *cpu*) #x1F80)
       ,@(when src1-val `((set-xmm 1 ,src1-val)))
       (bus-reset)
       (bus-poke-le ,ea ,bytes ,mem-val)
       (,mfn *cpu* ,@args)
       (echeck ,(format nil "~A oob" form) *bus-oob* 0)
       (echeck ,(format nil "~A span" form) (list *bus-min* *bus-max*) (list ,ea ,+page-end+))
       ,@(when want-res
           `((echeck ,(format nil "~A res" form) ,(if ymm-p '(ymm 0) '(xmm 0)) ,want-res))))))

;; 4-byte (m32) VEX 0F 51..5F scalar single forms at #x0FFC..#x0FFF
(let ((f4 #x40800000)   ; 4.0f
      (hi #xDEADBEEFCAFEBABE))
  (let ((s1 (lanes 32 f4 #x11111111 #x22222222 #x33333333)))
    (check-vex-mem vsqrtss.xmm.xmm.xmm/m32    4 #x40800000 s1 (lanes 32 #x40000000 #x11111111 #x22222222 #x33333333))
    (check-vex-mem vrsqrtss.xmm.xmm.xmm/m32   4 #x40800000 s1 nil)
    (check-vex-mem vrcpss.xmm.xmm.xmm/m32     4 #x40000000 s1 nil)
    (check-vex-mem vaddss.xmm.xmm.xmm/m32     4 #x40000000 s1 (lanes 32 #x40C00000 #x11111111 #x22222222 #x33333333))
    (check-vex-mem vmulss.xmm.xmm.xmm/m32     4 #x40000000 s1 (lanes 32 #x41000000 #x11111111 #x22222222 #x33333333))
    (check-vex-mem vcvtss2sd.xmm.xmm.xmm/m32  4 #x40000000 (lanes 64 0 hi) (lanes 64 #x4000000000000000 hi))
    (check-vex-mem vsubss.xmm.xmm.xmm/m32     4 #x3F800000 s1 (lanes 32 #x40400000 #x11111111 #x22222222 #x33333333))
    (check-vex-mem vminss.xmm.xmm.xmm/m32     4 #x40000000 s1 (lanes 32 #x40000000 #x11111111 #x22222222 #x33333333))
    (check-vex-mem vdivss.xmm.xmm.xmm/m32     4 #x40000000 s1 (lanes 32 #x40000000 #x11111111 #x22222222 #x33333333))
    (check-vex-mem vmaxss.xmm.xmm.xmm/m32     4 #x40A00000 s1 (lanes 32 #x40A00000 #x11111111 #x22222222 #x33333333))))

;; 8-byte (m64) VEX forms at #x0FF8..#x0FFF: 0F 51..5F scalar double + vmovddup + vcvtdq2pd + vcvtps2pd
(let ((d2 #x4000000000000000)   ; 2.0
      (d4 #x4010000000000000)   ; 4.0
      (d6 #x4018000000000000)   ; 6.0
      (d8 #x4020000000000000)   ; 8.0
      (hi #x0123456789ABCDEF))
  (let ((s1 (lanes 64 d4 hi)))
    (check-vex-mem vsqrtsd.xmm.xmm.xmm/m64    8 #x4010000000000000 s1 (lanes 64 d2 hi))
    (check-vex-mem vaddsd.xmm.xmm.xmm/m64     8 #x4000000000000000 s1 (lanes 64 d6 hi))
    (check-vex-mem vmulsd.xmm.xmm.xmm/m64     8 #x4000000000000000 s1 (lanes 64 d8 hi))
    (check-vex-mem vcvtsd2ss.xmm.xmm.xmm/m64  8 #x4000000000000000 (lanes 32 0 #x11111111 #x22222222 #x33333333)
                   (lanes 32 #x40000000 #x11111111 #x22222222 #x33333333))
    (check-vex-mem vsubsd.xmm.xmm.xmm/m64     8 #x4000000000000000 s1 (lanes 64 d2 hi))
    (check-vex-mem vminsd.xmm.xmm.xmm/m64     8 #x4000000000000000 s1 (lanes 64 d2 hi))
    (check-vex-mem vdivsd.xmm.xmm.xmm/m64     8 #x4000000000000000 s1 (lanes 64 d2 hi))
    (check-vex-mem vmaxsd.xmm.xmm.xmm/m64     8 #x4018000000000000 s1 (lanes 64 d6 hi)))
  ;; Explicitly named in sail-x86 patch 11 as wrongly reading 16 bytes instead of 8:
  (check-vex-mem vmovddup.xmm.xmm/m64   8 #x1122334455667788 nil (lanes 64 #x1122334455667788 #x1122334455667788))
  (check-vex-mem vcvtdq2pd.xmm.xmm/m64  8 (lanes 32 2 #xFFFFFFFC) nil (lanes 64 #x4000000000000000 #xC010000000000000))
  (check-vex-mem vcvtps2pd.xmm.xmm/m64  8 (lanes 32 #x40000000 #xC0800000) nil
                 (lanes 64 #x4000000000000000 #xC010000000000000)))

;; 16-byte (m128) VEX.128 (and VEX.256 widening m128) forms at #x0FF0..#x0FFF
(let ((f4x4 (lanes 32 #x40800000 #x40800000 #x40800000 #x40800000)) ; [4.0f x4]
      (f2x4 (lanes 32 #x40000000 #x40000000 #x40000000 #x40000000)) ; [2.0f x4]
      (f6x4 (lanes 32 #x40C00000 #x40C00000 #x40C00000 #x40C00000)) ; [6.0f x4]
      (f8x4 (lanes 32 #x41000000 #x41000000 #x41000000 #x41000000)) ; [8.0f x4]
      (d4x2 (lanes 64 #x4010000000000000 #x4010000000000000))       ; [4.0 x2]
      (d2x2 (lanes 64 #x4000000000000000 #x4000000000000000))       ; [2.0 x2]
      (d6x2 (lanes 64 #x4018000000000000 #x4018000000000000))       ; [6.0 x2]
      (d8x2 (lanes 64 #x4020000000000000 #x4020000000000000))       ; [8.0 x2]
      (b128 (lanes 32 #x11111111 #x22222222 #x33333333 #x44444444)))
  ;; 0F 51..5F packed 128-bit
  (check-vex-mem vsqrtps.xmm.xmm/m128       16 f4x4 nil  f2x4)
  (check-vex-mem vsqrtpd.xmm.xmm/m128       16 d4x2 nil  d2x2)
  (check-vex-mem vrsqrtps.xmm.xmm/m128      16 f4x4 nil  nil)
  (check-vex-mem vrcpps.xmm.xmm/m128        16 f2x4 nil  nil)
  (check-vex-mem vandps.xmm.xmm.xmm/m128    16 #x0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F b128
                 (lanes 32 #x01010101 #x02020202 #x03030303 #x04040404))
  (check-vex-mem vandpd.xmm.xmm.xmm/m128    16 #x0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F b128
                 (lanes 32 #x01010101 #x02020202 #x03030303 #x04040404))
  (check-vex-mem vandnps.xmm.xmm.xmm/m128   16 #xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF #x0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F
                 #xF0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F0)
  (check-vex-mem vandnpd.xmm.xmm.xmm/m128   16 #xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF #x0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F
                 #xF0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F0)
  (check-vex-mem vorps.xmm.xmm.xmm/m128     16 #x00000000000000000000000000000000 b128 b128)
  (check-vex-mem vorpd.xmm.xmm.xmm/m128     16 #x00000000000000000000000000000000 b128 b128)
  (check-vex-mem vxorps.xmm.xmm.xmm/m128    16 b128 b128 0)
  (check-vex-mem vxorpd.xmm.xmm.xmm/m128    16 b128 b128 0)
  (check-vex-mem vaddps.xmm.xmm.xmm/m128    16 f2x4 f4x4 f6x4)
  (check-vex-mem vaddpd.xmm.xmm.xmm/m128    16 d2x2 d4x2 d6x2)
  (check-vex-mem vmulps.xmm.xmm.xmm/m128    16 f2x4 f4x4 f8x4)
  (check-vex-mem vmulpd.xmm.xmm.xmm/m128    16 d2x2 d4x2 d8x2)
  (check-vex-mem vcvtps2pd.ymm.xmm/m128     16 f2x4 nil (lanes 64 #x4000000000000000 #x4000000000000000
                                                                  #x4000000000000000 #x4000000000000000) :ymm-p t)
  (check-vex-mem vcvtpd2ps.xmm.xmm/m128     16 d2x2 nil (lanes 32 #x40000000 #x40000000 0 0))
  (check-vex-mem vcvtdq2ps.xmm.xmm/m128     16 (lanes 32 2 2 2 2) nil f2x4)
  (check-vex-mem vcvtps2dq.xmm.xmm/m128     16 f2x4 nil (lanes 32 2 2 2 2))
  (check-vex-mem vcvttps2dq.xmm.xmm/m128    16 f2x4 nil (lanes 32 2 2 2 2))
  (check-vex-mem vsubps.xmm.xmm.xmm/m128    16 f2x4 f4x4 f2x4)
  (check-vex-mem vsubpd.xmm.xmm.xmm/m128    16 d2x2 d4x2 d2x2)
  (check-vex-mem vminps.xmm.xmm.xmm/m128    16 f2x4 f4x4 f2x4)
  (check-vex-mem vminpd.xmm.xmm.xmm/m128    16 d2x2 d4x2 d2x2)
  (check-vex-mem vdivps.xmm.xmm.xmm/m128    16 f2x4 f4x4 f2x4)
  (check-vex-mem vdivpd.xmm.xmm.xmm/m128    16 d2x2 d4x2 d2x2)
  (check-vex-mem vmaxps.xmm.xmm.xmm/m128    16 f6x4 f4x4 f6x4)
  (check-vex-mem vmaxpd.xmm.xmm.xmm/m128    16 d6x2 d4x2 d6x2)
  ;; Explicitly named in sail-x86 patch 11: vpermilps, vpermilpd, vcvtpd2dq, vcvtdq2pd.ymm
  (check-vex-mem vpermilps.xmm.xmm.xmm/m128 16 (lanes 32 3 2 1 0) b128
                 (lanes 32 #x44444444 #x33333333 #x22222222 #x11111111))
  (check-vex-mem vpermilps.xmm.xmm/m128.imm8 16 b128 nil
                 (lanes 32 #x44444444 #x33333333 #x22222222 #x11111111) :imm #x1B)
  (check-vex-mem vpermilpd.xmm.xmm.xmm/m128 16 (lanes 64 2 0) (lanes 64 #xAAAAAAAAAAAAAAAA #xBBBBBBBBBBBBBBBB)
                 (lanes 64 #xBBBBBBBBBBBBBBBB #xAAAAAAAAAAAAAAAA))
  (check-vex-mem vpermilpd.xmm.xmm/m128.imm8 16 (lanes 64 #xAAAAAAAAAAAAAAAA #xBBBBBBBBBBBBBBBB) nil
                 (lanes 64 #xBBBBBBBBBBBBBBBB #xAAAAAAAAAAAAAAAA) :imm 1)
  (check-vex-mem vcvtpd2dq.xmm.xmm/m128     16 (lanes 64 #x4000000000000000 #xC010000000000000) nil
                 (lanes 32 2 #xFFFFFFFC 0 0))
  (check-vex-mem vcvtdq2pd.ymm.xmm/m128     16 (lanes 32 2 2 2 2) nil
                 (lanes 64 #x4000000000000000 #x4000000000000000 #x4000000000000000 #x4000000000000000) :ymm-p t))

;; vcvtpd2dq.xmm.ymm/m256 declares :mem 256 and is explicitly :unread (not silently wrong)
(let ((f (find-x86-form 'vcvtpd2dq.xmm.ymm/m256)))
  (echeck "vcvtpd2dq.ymm :mem" (x86-mem-width (x86-mem-operand (x86f-operands f))) 256)
  (echeck "vcvtpd2dq.ymm :unread" (not (null (x86f-unread f))) t))

;; Sweep all VEX memory forms: declared :mem width must match the /mN or mN suffix in :asm
(let ((vex-mem-checked 0) (vex-mem-bad 0))
  (dolist (f (x86-form-list))
    (let ((opc (x86f-opcode f)) (asm (x86f-asm f)) (m (x86-mem-operand (x86f-operands f))))
      (when (and opc asm m (search "VEX." opc))
        (let ((want (cond ((or (search "/m512" asm) (search " m512" asm)) 512)
                          ((or (search "/m256" asm) (search " m256" asm)) 256)
                          ((or (search "/m128" asm) (search " m128" asm)) 128)
                          ((or (search "/m64"  asm) (search " m64"  asm)) 64)
                          ((or (search "/m32"  asm) (search " m32"  asm)) 32)
                          ((or (search "/m16"  asm) (search " m16"  asm)) 16)
                          ((or (search "/m8"   asm) (search " m8"   asm)) 8))))
          (when want
            (setq vex-mem-checked (+ vex-mem-checked 1))
            (unless (= (x86-mem-width m) want)
              (setq vex-mem-bad (+ vex-mem-bad 1))
              (format t "FAIL vex-mem-width ~A: got ~D want ~D (~A)~%"
                      (x86f-name f) (x86-mem-width m) want asm)))))))
  (echeck "vex-mem sweep mismatches" vex-mem-bad 0)
  ;; a plan file has the forms' bodies: they must read the same in every run
  (echeck "a 256-bit map reads the same each time"
          (equal (macroexpand-1 '(x86-vmap256 64 f a b)) (macroexpand-1 '(x86-vmap256 64 f a b))) t)
  (format t "x86 errata [CRYPTONOTES-15]: ~D checks, ~D failed, ~D VEX memory forms verified~%"
          *checks* *failed* vex-mem-checked))

(unless (= *failed* 0) (error "x86 errata: ~D checks failed" *failed*))
