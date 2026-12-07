;;;; avx512vl.lisp - x86-64 EVEX 128-bit vector forms (AVX-512VL / CD / BITALG / BW / DQ)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.x86)

(defx86 vplzcntd.xmm.xmm/m128 "EVEX.128.66.0F38.W0 44 /r"
  ((dest :reg vec 128 :w) (src :rm vec 128 :r :mem 128))
  (:asm "VPLZCNTD xmm1, xmm2/m128") (:page "VPLZCNTD") (:vlen 128) (:cpuid :avx512cd :avx512vl)
  (setq dest (dpb (clz 32 (bit-field src 0 32)) (byte 32 0) dest))
  (setq dest (dpb (clz 32 (bit-field src 32 32)) (byte 32 32) dest))
  (setq dest (dpb (clz 32 (bit-field src 64 32)) (byte 32 64) dest))
  (setq dest (dpb (clz 32 (bit-field src 96 32)) (byte 32 96) dest)))

(defx86 vpopcntb.xmm.xmm/m128 "EVEX.128.66.0F38.W0 54 /r"
  ((dest :reg vec 128 :w) (src :rm vec 128 :r :mem 128))
  (:asm "VPOPCNTB xmm1, xmm2/m128") (:page "VPOPCNTB") (:vlen 128) (:cpuid :avx512bitalg :avx512vl)
  (setq dest (dpb (popcnt 8 (bit-field src 0 8)) (byte 8 0) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 8 8)) (byte 8 8) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 16 8)) (byte 8 16) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 24 8)) (byte 8 24) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 32 8)) (byte 8 32) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 40 8)) (byte 8 40) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 48 8)) (byte 8 48) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 56 8)) (byte 8 56) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 64 8)) (byte 8 64) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 72 8)) (byte 8 72) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 80 8)) (byte 8 80) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 88 8)) (byte 8 88) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 96 8)) (byte 8 96) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 104 8)) (byte 8 104) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 112 8)) (byte 8 112) dest))
  (setq dest (dpb (popcnt 8 (bit-field src 120 8)) (byte 8 120) dest)))

(defx86 vpmullq.xmm.xmm.xmm/m128 "EVEX.128.66.0F38.W1 40 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPMULLQ xmm1, xmm2, xmm3/m128") (:page "VPMULLQ") (:vlen 128) (:cpuid :avx512dq :avx512vl)
  (setq dest (dpb (wrap 64 (* (bit-field src1 0 64) (bit-field src2 0 64))) (byte 64 0) dest))
  (setq dest (dpb (wrap 64 (* (bit-field src1 64 64) (bit-field src2 64 64))) (byte 64 64) dest)))

(defx86 vprolvd.xmm.xmm.xmm/m128 "EVEX.128.66.0F38.W0 15 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPROLVD xmm1, xmm2, xmm3/m128") (:page "VPROLVD") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb (rotl 32 (bit-field src1 0 32) (logand (bit-field src2 0 32) 31)) (byte 32 0) dest))
  (setq dest (dpb (rotl 32 (bit-field src1 32 32) (logand (bit-field src2 32 32) 31)) (byte 32 32) dest))
  (setq dest (dpb (rotl 32 (bit-field src1 64 32) (logand (bit-field src2 64 32) 31)) (byte 32 64) dest))
  (setq dest (dpb (rotl 32 (bit-field src1 96 32) (logand (bit-field src2 96 32) 31)) (byte 32 96) dest)))

(defx86 vpsllvd.xmm.xmm.xmm/m128 "VEX.128.66.0F38.W0 47 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSLLVD xmm1, xmm2, xmm3/m128") (:page "VPSLLVD") (:vlen 128) (:cpuid :avx2)
  (setq dest (dpb (if (> (bit-field src2 0 32) 31) 0 (wrap 32 (ash (bit-field src1 0 32) (bit-field src2 0 32)))) (byte 32 0) dest))
  (setq dest (dpb (if (> (bit-field src2 32 32) 31) 0 (wrap 32 (ash (bit-field src1 32 32) (bit-field src2 32 32)))) (byte 32 32) dest))
  (setq dest (dpb (if (> (bit-field src2 64 32) 31) 0 (wrap 32 (ash (bit-field src1 64 32) (bit-field src2 64 32)))) (byte 32 64) dest))
  (setq dest (dpb (if (> (bit-field src2 96 32) 31) 0 (wrap 32 (ash (bit-field src1 96 32) (bit-field src2 96 32)))) (byte 32 96) dest)))

;; The SDM's text for this form reads "64THEN" (tools/sdmgen leaves the form unread) and its second ELSE clears
;; DEST[127:96]: the lane is 64 bits, cleared whole, as VPSRLVQ's text and the doubleword forms have it.
(defx86 vpsllvq.xmm.xmm.xmm/m128 "VEX.128.66.0F38.W1 47 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSLLVQ xmm1, xmm2, xmm3/m128") (:page "VPSLLVW/VPSLLVD/VPSLLVQ") (:vlen 128) (:cpuid :avx2)
  (setq dest (dpb (if (> (bit-field src2 0 64) 63) 0 (wrap 64 (ash (bit-field src1 0 64) (bit-field src2 0 64)))) (byte 64 0) dest))
  (setq dest (dpb (if (> (bit-field src2 64 64) 63) 0 (wrap 64 (ash (bit-field src1 64 64) (bit-field src2 64 64)))) (byte 64 64) dest)))

;; The SDM's form, read by tools/sdmgen, keeps its counts in local variables, which no lane map is found through:
;; the same operation, each lane its own.
(defx86 vpsrlvq.xmm.xmm.xmm/m128 "VEX.128.66.0F38.W1 45 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSRLVQ xmm1, xmm2, xmm3/m128") (:page "VPSRLVW/VPSRLVD/VPSRLVQ") (:vlen 128) (:cpuid :avx2)
  (setq dest (dpb (if (> (bit-field src2 0 64) 63) 0 (wrap 64 (ash (bit-field src1 0 64) (- (bit-field src2 0 64))))) (byte 64 0) dest))
  (setq dest (dpb (if (> (bit-field src2 64 64) 63) 0 (wrap 64 (ash (bit-field src1 64 64) (- (bit-field src2 64 64))))) (byte 64 64) dest)))

(defx86 vpsrlvd.xmm.xmm.xmm/m128 "VEX.128.66.0F38.W0 45 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSRLVD xmm1, xmm2, xmm3/m128") (:page "VPSRLVD") (:vlen 128) (:cpuid :avx2)
  (setq dest (dpb (if (> (bit-field src2 0 32) 31) 0 (wrap 32 (ash (bit-field src1 0 32) (- (bit-field src2 0 32))))) (byte 32 0) dest))
  (setq dest (dpb (if (> (bit-field src2 32 32) 31) 0 (wrap 32 (ash (bit-field src1 32 32) (- (bit-field src2 32 32))))) (byte 32 32) dest))
  (setq dest (dpb (if (> (bit-field src2 64 32) 31) 0 (wrap 32 (ash (bit-field src1 64 32) (- (bit-field src2 64 32))))) (byte 32 64) dest))
  (setq dest (dpb (if (> (bit-field src2 96 32) 31) 0 (wrap 32 (ash (bit-field src1 96 32) (- (bit-field src2 96 32))))) (byte 32 96) dest)))

(defx86 vpsravd.xmm.xmm.xmm/m128 "VEX.128.66.0F38.W0 46 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSRAVD xmm1, xmm2, xmm3/m128") (:page "VPSRAVD") (:vlen 128) (:cpuid :avx2)
  (setq dest (dpb (wrap 32 (ash (sext 32 (bit-field src1 0 32)) (- (if (> (bit-field src2 0 32) 31) 32 (bit-field src2 0 32))))) (byte 32 0) dest))
  (setq dest (dpb (wrap 32 (ash (sext 32 (bit-field src1 32 32)) (- (if (> (bit-field src2 32 32) 31) 32 (bit-field src2 32 32))))) (byte 32 32) dest))
  (setq dest (dpb (wrap 32 (ash (sext 32 (bit-field src1 64 32)) (- (if (> (bit-field src2 64 32) 31) 32 (bit-field src2 64 32))))) (byte 32 64) dest))
  (setq dest (dpb (wrap 32 (ash (sext 32 (bit-field src1 96 32)) (- (if (> (bit-field src2 96 32) 31) 32 (bit-field src2 96 32))))) (byte 32 96) dest)))

(defx86 vpsllvw.xmm.xmm.xmm/m128 "EVEX.128.66.0F38.W1 12 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSLLVW xmm1, xmm2, xmm3/m128") (:page "VPSLLVW") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (dpb (if (> (bit-field src2 0 16) 15) 0 (wrap 16 (ash (bit-field src1 0 16) (bit-field src2 0 16)))) (byte 16 0) dest))
  (setq dest (dpb (if (> (bit-field src2 16 16) 15) 0 (wrap 16 (ash (bit-field src1 16 16) (bit-field src2 16 16)))) (byte 16 16) dest))
  (setq dest (dpb (if (> (bit-field src2 32 16) 15) 0 (wrap 16 (ash (bit-field src1 32 16) (bit-field src2 32 16)))) (byte 16 32) dest))
  (setq dest (dpb (if (> (bit-field src2 48 16) 15) 0 (wrap 16 (ash (bit-field src1 48 16) (bit-field src2 48 16)))) (byte 16 48) dest))
  (setq dest (dpb (if (> (bit-field src2 64 16) 15) 0 (wrap 16 (ash (bit-field src1 64 16) (bit-field src2 64 16)))) (byte 16 64) dest))
  (setq dest (dpb (if (> (bit-field src2 80 16) 15) 0 (wrap 16 (ash (bit-field src1 80 16) (bit-field src2 80 16)))) (byte 16 80) dest))
  (setq dest (dpb (if (> (bit-field src2 96 16) 15) 0 (wrap 16 (ash (bit-field src1 96 16) (bit-field src2 96 16)))) (byte 16 96) dest))
  (setq dest (dpb (if (> (bit-field src2 112 16) 15) 0 (wrap 16 (ash (bit-field src1 112 16) (bit-field src2 112 16)))) (byte 16 112) dest)))

(defx86 vpsrlvw.xmm.xmm.xmm/m128 "EVEX.128.66.0F38.W1 10 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSRLVW xmm1, xmm2, xmm3/m128") (:page "VPSRLVW") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (dpb (if (> (bit-field src2 0 16) 15) 0 (wrap 16 (ash (bit-field src1 0 16) (- (bit-field src2 0 16))))) (byte 16 0) dest))
  (setq dest (dpb (if (> (bit-field src2 16 16) 15) 0 (wrap 16 (ash (bit-field src1 16 16) (- (bit-field src2 16 16))))) (byte 16 16) dest))
  (setq dest (dpb (if (> (bit-field src2 32 16) 15) 0 (wrap 16 (ash (bit-field src1 32 16) (- (bit-field src2 32 16))))) (byte 16 32) dest))
  (setq dest (dpb (if (> (bit-field src2 48 16) 15) 0 (wrap 16 (ash (bit-field src1 48 16) (- (bit-field src2 48 16))))) (byte 16 48) dest))
  (setq dest (dpb (if (> (bit-field src2 64 16) 15) 0 (wrap 16 (ash (bit-field src1 64 16) (- (bit-field src2 64 16))))) (byte 16 64) dest))
  (setq dest (dpb (if (> (bit-field src2 80 16) 15) 0 (wrap 16 (ash (bit-field src1 80 16) (- (bit-field src2 80 16))))) (byte 16 80) dest))
  (setq dest (dpb (if (> (bit-field src2 96 16) 15) 0 (wrap 16 (ash (bit-field src1 96 16) (- (bit-field src2 96 16))))) (byte 16 96) dest))
  (setq dest (dpb (if (> (bit-field src2 112 16) 15) 0 (wrap 16 (ash (bit-field src1 112 16) (- (bit-field src2 112 16))))) (byte 16 112) dest)))

(defx86 vpsravw.xmm.xmm.xmm/m128 "EVEX.128.66.0F38.W1 11 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSRAVW xmm1, xmm2, xmm3/m128") (:page "VPSRAVW") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (dpb (wrap 16 (ash (sext 16 (bit-field src1 0 16)) (- (if (> (bit-field src2 0 16) 15) 16 (bit-field src2 0 16))))) (byte 16 0) dest))
  (setq dest (dpb (wrap 16 (ash (sext 16 (bit-field src1 16 16)) (- (if (> (bit-field src2 16 16) 15) 16 (bit-field src2 16 16))))) (byte 16 16) dest))
  (setq dest (dpb (wrap 16 (ash (sext 16 (bit-field src1 32 16)) (- (if (> (bit-field src2 32 16) 15) 16 (bit-field src2 32 16))))) (byte 16 32) dest))
  (setq dest (dpb (wrap 16 (ash (sext 16 (bit-field src1 48 16)) (- (if (> (bit-field src2 48 16) 15) 16 (bit-field src2 48 16))))) (byte 16 48) dest))
  (setq dest (dpb (wrap 16 (ash (sext 16 (bit-field src1 64 16)) (- (if (> (bit-field src2 64 16) 15) 16 (bit-field src2 64 16))))) (byte 16 64) dest))
  (setq dest (dpb (wrap 16 (ash (sext 16 (bit-field src1 80 16)) (- (if (> (bit-field src2 80 16) 15) 16 (bit-field src2 80 16))))) (byte 16 80) dest))
  (setq dest (dpb (wrap 16 (ash (sext 16 (bit-field src1 96 16)) (- (if (> (bit-field src2 96 16) 15) 16 (bit-field src2 96 16))))) (byte 16 96) dest))
  (setq dest (dpb (wrap 16 (ash (sext 16 (bit-field src1 112 16)) (- (if (> (bit-field src2 112 16) 15) 16 (bit-field src2 112 16))))) (byte 16 112) dest)))

(defx86 vpermi2b.xmm.xmm.xmm/m128 "EVEX.128.66.0F38.W0 75 /r"
  ((dest :reg vec 128 :rw) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPERMI2B xmm1, xmm2, xmm3/m128") (:page "VPERMI2B") (:vlen 128) (:cpuid :avx512vbmi :avx512vl)
  (let ((idx dest) (b 0) (pos 0))
    (setq b (ldb (byte 8 0) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 0) dest))
    (setq b (ldb (byte 8 8) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 8) dest))
    (setq b (ldb (byte 8 16) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 16) dest))
    (setq b (ldb (byte 8 24) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 24) dest))
    (setq b (ldb (byte 8 32) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 32) dest))
    (setq b (ldb (byte 8 40) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 40) dest))
    (setq b (ldb (byte 8 48) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 48) dest))
    (setq b (ldb (byte 8 56) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 56) dest))
    (setq b (ldb (byte 8 64) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 64) dest))
    (setq b (ldb (byte 8 72) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 72) dest))
    (setq b (ldb (byte 8 80) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 80) dest))
    (setq b (ldb (byte 8 88) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 88) dest))
    (setq b (ldb (byte 8 96) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 96) dest))
    (setq b (ldb (byte 8 104) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 104) dest))
    (setq b (ldb (byte 8 112) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 112) dest))
    (setq b (ldb (byte 8 120) idx) pos (logand b 15)
          dest (dpb (if (= (logand b 16) 16) (ldb (byte 8 (* 8 pos)) src2) (ldb (byte 8 (* 8 pos)) src1)) (byte 8 120) dest))))

;; bit h of the result is bit ((dest_h << 2) | (src1_h << 1) | src2_h) of imm8, for every bit h: as the
;; OR of imm8's set bits' minterms ([SDM] VPTERNLOGD)
(defx86 vpternlogd.xmm.xmm.xmm/m128.imm8 "EVEX.128.66.0F3A.W0 25 /r ib"
  ((dest :reg vec 128 :rw) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128) (src3 :imm imm 8 :r))
  (:asm "VPTERNLOGD xmm1, xmm2, xmm3/m128, imm8") (:page "VPTERNLOGD") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (let ((a dest) (b src1) (c src2)
        (na (wrap 128 (lognot dest))) (nb (wrap 128 (lognot src1))) (nc (wrap 128 (lognot src2))))
    (setq dest (logior (if (= (bit-at src3 0) 1) (logand na nb nc) 0)
                       (if (= (bit-at src3 1) 1) (logand na nb c) 0)
                       (if (= (bit-at src3 2) 1) (logand na b nc) 0)
                       (if (= (bit-at src3 3) 1) (logand na b c) 0)
                       (if (= (bit-at src3 4) 1) (logand a nb nc) 0)
                       (if (= (bit-at src3 5) 1) (logand a nb c) 0)
                       (if (= (bit-at src3 6) 1) (logand a b nc) 0)
                       (if (= (bit-at src3 7) 1) (logand a b c) 0)))))

;; Unmasked 128-bit EVEX moves and integer vector forms (AVX-512F/BW + VL) so
;; the recompiler and instruction selector can address xmm0..xmm31 directly.
(defx86 vmovdqa32.xmm.xmm/m128 "EVEX.128.66.0F.W0 6F /r"
  ((dest :reg vec 128 :w) (src :rm vec 128 :r :mem 128))
  (:asm "VMOVDQA32 xmm1, xmm2/m128") (:page "VMOVDQA32/VMOVDQA64") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb src (byte 128 0) dest)))

(defx86 vmovdqa32.xmm/m128.xmm "EVEX.128.66.0F.W0 7F /r"
  ((dest :rm vec 128 :w :mem 128) (src :reg vec 128 :r))
  (:asm "VMOVDQA32 xmm2/m128, xmm1") (:page "VMOVDQA32/VMOVDQA64") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb src (byte 128 0) dest)))

(defx86 vmovdqu32.xmm.xmm/m128 "EVEX.128.F3.0F.W0 6F /r"
  ((dest :reg vec 128 :w) (src :rm vec 128 :r :mem 128))
  (:asm "VMOVDQU32 xmm1, xmm2/m128") (:page "VMOVDQU8/16/32/64") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb src (byte 128 0) dest)))

(defx86 vmovdqu32.xmm/m128.xmm "EVEX.128.F3.0F.W0 7F /r"
  ((dest :rm vec 128 :w :mem 128) (src :reg vec 128 :r))
  (:asm "VMOVDQU32 xmm2/m128, xmm1") (:page "VMOVDQU8/16/32/64") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb src (byte 128 0) dest)))

(defx86 vmovd.xmm.r32/m32~2 "EVEX.128.66.0F.W0 6E /r"
  ((dest :reg vec 128 :w) (src :rm gpr 32 :r :mem 32))
  (:asm "VMOVD xmm1, r32/m32") (:page "MOVD/MOVQ") (:opsize 32) (:vlen 128) (:cpuid :avx512f)
  (setq dest (dpb src (byte 32 0) dest))
  (setq dest (dpb 0 (byte 96 32) dest)))

(defx86 vmovq.xmm.r64/m64~2 "EVEX.128.66.0F.W1 6E /r"
  ((dest :reg vec 128 :w) (src :rm gpr 64 :r :mem 64))
  (:asm "VMOVQ xmm1, r64/m64") (:page "MOVD/MOVQ") (:opsize 64) (:vlen 128) (:cpuid :avx512f)
  (setq dest (dpb src (byte 64 0) dest))
  (setq dest (dpb 0 (byte 64 64) dest)))

(defx86 vmovd.r32/m32.xmm~2 "EVEX.128.66.0F.W0 7E /r"
  ((dest :rm gpr 32 :w :mem 32) (src :reg vec 128 :r))
  (:asm "VMOVD r32/m32, xmm1") (:page "MOVD/MOVQ") (:opsize 32) (:vlen 128) (:cpuid :avx512f)
  (setq dest (wrap 32 src)))

(defx86 vmovq.r64/m64.xmm~2 "EVEX.128.66.0F.W1 7E /r"
  ((dest :rm gpr 64 :w :mem 64) (src :reg vec 128 :r))
  (:asm "VMOVQ r64/m64, xmm1") (:page "MOVD/MOVQ") (:opsize 64) (:vlen 128) (:cpuid :avx512f)
  (setq dest (dpb (wrap 64 src) (byte 64 0) dest)))

(defx86 vpaddb.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.WIG FC /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPADDB xmm1, xmm2, xmm3/m128") (:page "PADDB/PADDW/PADDD/PADDQ") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (vmap 8 (lambda (a b) (+ a b)) src1 src2)))

(defx86 vpaddw.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.WIG FD /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPADDW xmm1, xmm2, xmm3/m128") (:page "PADDB/PADDW/PADDD/PADDQ") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (vmap 16 (lambda (a b) (+ a b)) src1 src2)))

(defx86 vpaddd.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.W0 FE /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPADDD xmm1, xmm2, xmm3/m128") (:page "PADDB/PADDW/PADDD/PADDQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (vmap 32 (lambda (a b) (+ a b)) src1 src2)))

(defx86 vpaddq.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.W1 D4 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPADDQ xmm1, xmm2, xmm3/m128") (:page "PADDB/PADDW/PADDD/PADDQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (vmap 64 (lambda (a b) (+ a b)) src1 src2)))

(defx86 vpsubb.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.WIG F8 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSUBB xmm1, xmm2, xmm3/m128") (:page "PSUBB/PSUBW/PSUBD") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (vmap 8 (lambda (a b) (- a b)) src1 src2)))

(defx86 vpsubw.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.WIG F9 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSUBW xmm1, xmm2, xmm3/m128") (:page "PSUBB/PSUBW/PSUBD") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (vmap 16 (lambda (a b) (- a b)) src1 src2)))

(defx86 vpsubd.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.W0 FA /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSUBD xmm1, xmm2, xmm3/m128") (:page "PSUBB/PSUBW/PSUBD") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (vmap 32 (lambda (a b) (- a b)) src1 src2)))

(defx86 vpsubq.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.W1 FB /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSUBQ xmm1, xmm2, xmm3/m128") (:page "PSUBQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (vmap 64 (lambda (a b) (- a b)) src1 src2)))

(defx86 vpandd.xmm.xmm.xmm/m128 "EVEX.128.66.0F.W0 DB /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPANDD xmm1, xmm2, xmm3/m128") (:page "PAND") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (logand src1 src2)))

(defx86 vpandnd.xmm.xmm.xmm/m128 "EVEX.128.66.0F.W0 DF /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPANDND xmm1, xmm2, xmm3/m128") (:page "PANDN") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (logand (wrap 128 (lognot src1)) src2)))

(defx86 vpord.xmm.xmm.xmm/m128 "EVEX.128.66.0F.W0 EB /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPORD xmm1, xmm2, xmm3/m128") (:page "POR") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (logior src1 src2)))

(defx86 vpxord.xmm.xmm.xmm/m128 "EVEX.128.66.0F.W0 EF /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPXORD xmm1, xmm2, xmm3/m128") (:page "PXOR") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (logxor src1 src2)))

(defx86 vpavgb.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.WIG E0 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPAVGB xmm1, xmm2, xmm3/m128") (:page "PAVGB/PAVGW") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (vmap 8 (lambda (a b) (ash (+ (+ a b) 1) -1)) src1 src2)))

(defx86 vpavgw.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.WIG E3 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPAVGW xmm1, xmm2, xmm3/m128") (:page "PAVGB/PAVGW") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (vmap 16 (lambda (a b) (ash (+ (+ a b) 1) -1)) src1 src2)))

(defx86 vpshufb.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F38.WIG 00 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSHUFB xmm1, xmm2, xmm3/m128") (:page "PSHUFB") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (let ((shufbyte 0) (srcpos 0))
    (setq shufbyte (ldb (byte 8 0) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 0) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 0) dest))))
    (setq shufbyte (ldb (byte 8 8) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 8) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 8) dest))))
    (setq shufbyte (ldb (byte 8 16) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 16) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 16) dest))))
    (setq shufbyte (ldb (byte 8 24) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 24) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 24) dest))))
    (setq shufbyte (ldb (byte 8 32) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 32) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 32) dest))))
    (setq shufbyte (ldb (byte 8 40) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 40) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 40) dest))))
    (setq shufbyte (ldb (byte 8 48) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 48) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 48) dest))))
    (setq shufbyte (ldb (byte 8 56) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 56) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 56) dest))))
    (setq shufbyte (ldb (byte 8 64) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 64) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 64) dest))))
    (setq shufbyte (ldb (byte 8 72) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 72) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 72) dest))))
    (setq shufbyte (ldb (byte 8 80) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 80) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 80) dest))))
    (setq shufbyte (ldb (byte 8 88) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 88) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 88) dest))))
    (setq shufbyte (ldb (byte 8 96) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 96) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 96) dest))))
    (setq shufbyte (ldb (byte 8 104) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 104) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 104) dest))))
    (setq shufbyte (ldb (byte 8 112) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 112) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 112) dest))))
    (setq shufbyte (ldb (byte 8 120) src2))
    (if (= (logand shufbyte 128) 128) (setq dest (dpb 0 (byte 8 120) dest))
        (progn (setq srcpos (logand shufbyte 15)) (setq dest (dpb (ldb (byte 8 (* 8 srcpos)) src1) (byte 8 120) dest))))))

(defx86 vpshufd.xmm.xmm/m128.imm8~2 "EVEX.128.66.0F.W0 70 /r ib"
  ((dest :reg vec 128 :w) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
  (:asm "VPSHUFD xmm1, xmm2/m128, imm8") (:page "PSHUFD") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb (wrap 32 (ash src1 (- (* (wrap 2 src2) 32)))) (byte 32 0) dest))
  (setq dest (dpb (wrap 32 (ash src1 (- (* (bit-field src2 2 2) 32)))) (byte 32 32) dest))
  (setq dest (dpb (wrap 32 (ash src1 (- (* (bit-field src2 4 2) 32)))) (byte 32 64) dest))
  (setq dest (dpb (wrap 32 (ash src1 (- (* (bit-field src2 6 2) 32)))) (byte 32 96) dest)))

(defx86 vpbroadcastb.xmm.xmm/m8~2 "EVEX.128.66.0F38.W0 78 /r"
  ((dest :reg vec 128 :w) (src :rm vec 128 :r :mem 8))
  (:asm "VPBROADCASTB xmm1, xmm2/m8") (:page "VPBROADCAST") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (let ((temp (wrap 8 src)))
    (setq dest (dpb temp (byte 8 0) dest))
    (setq dest (dpb temp (byte 8 8) dest))
    (setq dest (dpb temp (byte 8 16) dest))
    (setq dest (dpb temp (byte 8 24) dest))
    (setq dest (dpb temp (byte 8 32) dest))
    (setq dest (dpb temp (byte 8 40) dest))
    (setq dest (dpb temp (byte 8 48) dest))
    (setq dest (dpb temp (byte 8 56) dest))
    (setq dest (dpb temp (byte 8 64) dest))
    (setq dest (dpb temp (byte 8 72) dest))
    (setq dest (dpb temp (byte 8 80) dest))
    (setq dest (dpb temp (byte 8 88) dest))
    (setq dest (dpb temp (byte 8 96) dest))
    (setq dest (dpb temp (byte 8 104) dest))
    (setq dest (dpb temp (byte 8 112) dest))
    (setq dest (dpb temp (byte 8 120) dest))))

(defx86 vpbroadcastw.xmm.xmm/m16~2 "EVEX.128.66.0F38.W0 79 /r"
  ((dest :reg vec 128 :w) (src :rm vec 128 :r :mem 16))
  (:asm "VPBROADCASTW xmm1, xmm2/m16") (:page "VPBROADCAST") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (let ((temp (wrap 16 src)))
    (setq dest (dpb temp (byte 16 0) dest))
    (setq dest (dpb temp (byte 16 16) dest))
    (setq dest (dpb temp (byte 16 32) dest))
    (setq dest (dpb temp (byte 16 48) dest))
    (setq dest (dpb temp (byte 16 64) dest))
    (setq dest (dpb temp (byte 16 80) dest))
    (setq dest (dpb temp (byte 16 96) dest))
    (setq dest (dpb temp (byte 16 112) dest))))

(defx86 vpbroadcastd.xmm.xmm/m32~2 "EVEX.128.66.0F38.W0 58 /r"
  ((dest :reg vec 128 :w) (src :rm vec 128 :r :mem 32))
  (:asm "VPBROADCASTD xmm1, xmm2/m32") (:page "VPBROADCAST") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (let ((temp (wrap 32 src)))
    (setq dest (dpb temp (byte 32 0) dest))
    (setq dest (dpb temp (byte 32 32) dest))
    (setq dest (dpb temp (byte 32 64) dest))
    (setq dest (dpb temp (byte 32 96) dest))))

(defx86 vpbroadcastq.xmm.xmm/m64~2 "EVEX.128.66.0F38.W1 59 /r"
  ((dest :reg vec 128 :w) (src :rm vec 128 :r :mem 64))
  (:asm "VPBROADCASTQ xmm1, xmm2/m64") (:page "VPBROADCAST") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (let ((temp (wrap 64 src)))
    (setq dest (dpb temp (byte 64 0) dest))
    (setq dest (dpb temp (byte 64 64) dest))))

(defx86 vpmullw.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F.WIG D5 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPMULLW xmm1, xmm2, xmm3/m128") (:page "PMULLW") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (setq dest (vmap 16 (lambda (a b) (wrap 16 (* a b))) src1 src2)))

(defx86 vpmulld.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F38.W0 40 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPMULLD xmm1, xmm2, xmm3/m128") (:page "PMULLD/PMULLQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (vmap 32 (lambda (a b) (wrap 32 (* a b))) src1 src2)))

(defx86 vpsllw.xmm.xmm.imm8~2 "EVEX.128.66.0F.WIG 71 /6 ib"
  ((dest :vvvv vec 128 :w) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
  (:asm "VPSLLW xmm1, xmm2/m128, imm8") (:page "PSLLW/PSLLD/PSLLQ") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (let ((count src2) (temp 0))
    (if (> count 15)
        (setq temp 0)
        (setq temp (vmap 16 (lambda (a) (wrap 16 (ash a count))) src1)))
    (setq dest (dpb temp (byte 128 0) dest))))

(defx86 vpsrlw.xmm.xmm.imm8~2 "EVEX.128.66.0F.WIG 71 /2 ib"
  ((dest :vvvv vec 128 :w) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
  (:asm "VPSRLW xmm1, xmm2/m128, imm8") (:page "PSRLW/PSRLD/PSRLQ") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (let ((count src2) (temp 0))
    (if (> count 15)
        (setq temp 0)
        (setq temp (vmap 16 (lambda (a) (ash a (- count))) src1)))
    (setq dest (dpb temp (byte 128 0) dest))))

(defx86 vpsraw.xmm.xmm.imm8~2 "EVEX.128.66.0F.WIG 71 /4 ib"
  ((dest :vvvv vec 128 :w) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
  (:asm "VPSRAW xmm1, xmm2/m128, imm8") (:page "PSRAW/PSRAD/PSRAQ") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (let ((count src2) (temp 0))
    (when (> count 15) (setq count 16))
    (setq temp (vmap 16 (lambda (a) (ash (sext 16 a) (- count))) src1))
    (setq dest (dpb temp (byte 128 0) dest))))

(defx86 vpslld.xmm.xmm.imm8~2 "EVEX.128.66.0F.W0 72 /6 ib"
  ((dest :vvvv vec 128 :w) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
  (:asm "VPSLLD xmm1, xmm2/m128, imm8") (:page "PSLLW/PSLLD/PSLLQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (let ((count src2) (temp 0))
    (if (> count 31)
        (setq temp 0)
        (setq temp (vmap 32 (lambda (a) (wrap 32 (ash a count))) src1)))
    (setq dest (dpb temp (byte 128 0) dest))))

(defx86 vpsrld.xmm.xmm.imm8~2 "EVEX.128.66.0F.W0 72 /2 ib"
  ((dest :vvvv vec 128 :w) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
  (:asm "VPSRLD xmm1, xmm2/m128, imm8") (:page "PSRLW/PSRLD/PSRLQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (let ((count src2) (temp 0))
    (if (> count 31)
        (setq temp 0)
        (setq temp (vmap 32 (lambda (a) (ash a (- count))) src1)))
    (setq dest (dpb temp (byte 128 0) dest))))

(defx86 vpsrad.xmm.xmm.imm8~2 "EVEX.128.66.0F.W0 72 /4 ib"
  ((dest :vvvv vec 128 :w) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
  (:asm "VPSRAD xmm1, xmm2/m128, imm8") (:page "PSRAW/PSRAD/PSRAQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (let ((count src2) (temp 0))
    (when (> count 31) (setq count 32))
    (setq temp (vmap 32 (lambda (a) (ash (sext 32 a) (- count))) src1))
    (setq dest (dpb temp (byte 128 0) dest))))

(defx86 vpsllq.xmm.xmm.imm8~2 "EVEX.128.66.0F.W1 73 /6 ib"
  ((dest :vvvv vec 128 :w) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
  (:asm "VPSLLQ xmm1, xmm2/m128, imm8") (:page "PSLLW/PSLLD/PSLLQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (let ((count src2) (temp 0))
    (if (> count 63)
        (setq temp 0)
        (setq temp (vmap 64 (lambda (a) (wrap 64 (ash a count))) src1)))
    (setq dest (dpb temp (byte 128 0) dest))))

(defx86 vpsrlq.xmm.xmm.imm8~2 "EVEX.128.66.0F.W1 73 /2 ib"
  ((dest :vvvv vec 128 :w) (src1 :rm vec 128 :r :mem 128) (src2 :imm imm 8 :r))
  (:asm "VPSRLQ xmm1, xmm2/m128, imm8") (:page "PSRLW/PSRLD/PSRLQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (let ((count src2) (temp 0))
    (if (> count 63)
        (setq temp 0)
        (setq temp (vmap 64 (lambda (a) (ash a (- count))) src1)))
    (setq dest (dpb temp (byte 128 0) dest))))

(defx86 vpsllvd.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F38.W0 47 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSLLVD xmm1, xmm2, xmm3/m128") (:page "VPSLLVD") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb (if (> (bit-field src2 0 32) 31) 0 (wrap 32 (ash (bit-field src1 0 32) (bit-field src2 0 32)))) (byte 32 0) dest))
  (setq dest (dpb (if (> (bit-field src2 32 32) 31) 0 (wrap 32 (ash (bit-field src1 32 32) (bit-field src2 32 32)))) (byte 32 32) dest))
  (setq dest (dpb (if (> (bit-field src2 64 32) 31) 0 (wrap 32 (ash (bit-field src1 64 32) (bit-field src2 64 32)))) (byte 32 64) dest))
  (setq dest (dpb (if (> (bit-field src2 96 32) 31) 0 (wrap 32 (ash (bit-field src1 96 32) (bit-field src2 96 32)))) (byte 32 96) dest)))

(defx86 vpsllvq.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F38.W1 47 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSLLVQ xmm1, xmm2, xmm3/m128") (:page "VPSLLVW/VPSLLVD/VPSLLVQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb (if (> (bit-field src2 0 64) 63) 0 (wrap 64 (ash (bit-field src1 0 64) (bit-field src2 0 64)))) (byte 64 0) dest))
  (setq dest (dpb (if (> (bit-field src2 64 64) 63) 0 (wrap 64 (ash (bit-field src1 64 64) (bit-field src2 64 64)))) (byte 64 64) dest)))

(defx86 vpsrlvq.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F38.W1 45 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSRLVQ xmm1, xmm2, xmm3/m128") (:page "VPSRLVW/VPSRLVD/VPSRLVQ") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb (if (> (bit-field src2 0 64) 63) 0 (wrap 64 (ash (bit-field src1 0 64) (- (bit-field src2 0 64))))) (byte 64 0) dest))
  (setq dest (dpb (if (> (bit-field src2 64 64) 63) 0 (wrap 64 (ash (bit-field src1 64 64) (- (bit-field src2 64 64))))) (byte 64 64) dest)))

(defx86 vpsrlvd.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F38.W0 45 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSRLVD xmm1, xmm2, xmm3/m128") (:page "VPSRLVD") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb (if (> (bit-field src2 0 32) 31) 0 (wrap 32 (ash (bit-field src1 0 32) (- (bit-field src2 0 32))))) (byte 32 0) dest))
  (setq dest (dpb (if (> (bit-field src2 32 32) 31) 0 (wrap 32 (ash (bit-field src1 32 32) (- (bit-field src2 32 32))))) (byte 32 32) dest))
  (setq dest (dpb (if (> (bit-field src2 64 32) 31) 0 (wrap 32 (ash (bit-field src1 64 32) (- (bit-field src2 64 32))))) (byte 32 64) dest))
  (setq dest (dpb (if (> (bit-field src2 96 32) 31) 0 (wrap 32 (ash (bit-field src1 96 32) (- (bit-field src2 96 32))))) (byte 32 96) dest)))

(defx86 vpsravd.xmm.xmm.xmm/m128~2 "EVEX.128.66.0F38.W0 46 /r"
  ((dest :reg vec 128 :w) (src1 :vvvv vec 128 :r) (src2 :rm vec 128 :r :mem 128))
  (:asm "VPSRAVD xmm1, xmm2, xmm3/m128") (:page "VPSRAVD") (:vlen 128) (:cpuid :avx512f :avx512vl)
  (setq dest (dpb (wrap 32 (ash (sext 32 (bit-field src1 0 32)) (- (if (> (bit-field src2 0 32) 31) 32 (bit-field src2 0 32))))) (byte 32 0) dest))
  (setq dest (dpb (wrap 32 (ash (sext 32 (bit-field src1 32 32)) (- (if (> (bit-field src2 32 32) 31) 32 (bit-field src2 32 32))))) (byte 32 32) dest))
  (setq dest (dpb (wrap 32 (ash (sext 32 (bit-field src1 64 32)) (- (if (> (bit-field src2 64 32) 31) 32 (bit-field src2 64 32))))) (byte 32 64) dest))
  (setq dest (dpb (wrap 32 (ash (sext 32 (bit-field src1 96 32)) (- (if (> (bit-field src2 96 32) 31) 32 (bit-field src2 96 32))))) (byte 32 96) dest)))
