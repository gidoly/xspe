;;;; avx512mask.lisp - x86-64 AVX-512 opmask transfers, logic, and byte-mask conversions
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From Intel SDM Vol. 2 (325383-093US): VPMOVB2M / VPMOVM2B (EVEX.128, AVX512BW +
;;;; AVX512VL), KMOVW / KANDW / KORW / KXORW / KANDNW / KNOTW (AVX512F), and
;;;; KMOVD / KMOVQ (AVX512BW). All writes to a k register zero-extend to 64 bits.

(in-package :isa.x86)

(defx86 vpmovb2m.k.xmm "EVEX.128.F3.0F38.W0 29 /r"
  ((dest :reg kreg 16 :w) (src :rm vec 128 :r))
  (:asm "VPMOVB2M k1, xmm1") (:page "VPMOVB2M") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (let ((m 0))
    (setq m (dpb (bit-at src 7) (byte 1 0) m))
    (setq m (dpb (bit-at src 15) (byte 1 1) m))
    (setq m (dpb (bit-at src 23) (byte 1 2) m))
    (setq m (dpb (bit-at src 31) (byte 1 3) m))
    (setq m (dpb (bit-at src 39) (byte 1 4) m))
    (setq m (dpb (bit-at src 47) (byte 1 5) m))
    (setq m (dpb (bit-at src 55) (byte 1 6) m))
    (setq m (dpb (bit-at src 63) (byte 1 7) m))
    (setq m (dpb (bit-at src 71) (byte 1 8) m))
    (setq m (dpb (bit-at src 79) (byte 1 9) m))
    (setq m (dpb (bit-at src 87) (byte 1 10) m))
    (setq m (dpb (bit-at src 95) (byte 1 11) m))
    (setq m (dpb (bit-at src 103) (byte 1 12) m))
    (setq m (dpb (bit-at src 111) (byte 1 13) m))
    (setq m (dpb (bit-at src 119) (byte 1 14) m))
    (setq m (dpb (bit-at src 127) (byte 1 15) m))
    (setq dest m)))

(defx86 vpmovm2b.xmm.k "EVEX.128.F3.0F38.W0 28 /r"
  ((dest :reg vec 128 :w) (src :rm kreg 16 :r))
  (:asm "VPMOVM2B xmm1, k1") (:page "VPMOVM2B") (:vlen 128) (:cpuid :avx512bw :avx512vl)
  (let ((r 0))
    (setq r (dpb (if (= (bit-at src 0) 1) #xFF 0) (byte 8 0) r))
    (setq r (dpb (if (= (bit-at src 1) 1) #xFF 0) (byte 8 8) r))
    (setq r (dpb (if (= (bit-at src 2) 1) #xFF 0) (byte 8 16) r))
    (setq r (dpb (if (= (bit-at src 3) 1) #xFF 0) (byte 8 24) r))
    (setq r (dpb (if (= (bit-at src 4) 1) #xFF 0) (byte 8 32) r))
    (setq r (dpb (if (= (bit-at src 5) 1) #xFF 0) (byte 8 40) r))
    (setq r (dpb (if (= (bit-at src 6) 1) #xFF 0) (byte 8 48) r))
    (setq r (dpb (if (= (bit-at src 7) 1) #xFF 0) (byte 8 56) r))
    (setq r (dpb (if (= (bit-at src 8) 1) #xFF 0) (byte 8 64) r))
    (setq r (dpb (if (= (bit-at src 9) 1) #xFF 0) (byte 8 72) r))
    (setq r (dpb (if (= (bit-at src 10) 1) #xFF 0) (byte 8 80) r))
    (setq r (dpb (if (= (bit-at src 11) 1) #xFF 0) (byte 8 88) r))
    (setq r (dpb (if (= (bit-at src 12) 1) #xFF 0) (byte 8 96) r))
    (setq r (dpb (if (= (bit-at src 13) 1) #xFF 0) (byte 8 104) r))
    (setq r (dpb (if (= (bit-at src 14) 1) #xFF 0) (byte 8 112) r))
    (setq r (dpb (if (= (bit-at src 15) 1) #xFF 0) (byte 8 120) r))
    (setq dest r)))

(defx86 kmovw.k.r32 "VEX.L0.0F.W0 92 /r"
  ((dest :reg kreg 16 :w) (src :rm gpr 32 :r))
  (:asm "KMOVW k1, r32") (:page "KMOVW") (:opsize 32) (:cpuid :avx512f)
  (setq dest (wrap 16 src)))

(defx86 kmovw.r32.k "VEX.L0.0F.W0 93 /r"
  ((dest :reg gpr 32 :w) (src :rm kreg 16 :r))
  (:asm "KMOVW r32, k1") (:page "KMOVW") (:opsize 32) (:cpuid :avx512f)
  (setq dest (wrap 16 src)))

(defx86 kmovw.k.k/m16 "VEX.L0.0F.W0 90 /r"
  ((dest :reg kreg 16 :w) (src :rm kreg 16 :r :mem 16))
  (:asm "KMOVW k1, k2/m16") (:page "KMOVW") (:cpuid :avx512f)
  (setq dest (wrap 16 src)))

(defx86 kmovw.m16.k "VEX.L0.0F.W0 91 /r"
  ((dest :rm mem 16 :w) (src :reg kreg 16 :r))
  (:asm "KMOVW m16, k1") (:page "KMOVW") (:cpuid :avx512f)
  (setq dest (wrap 16 src)))

(defx86 kmovd.k.r32 "VEX.L0.F2.0F.W0 92 /r"
  ((dest :reg kreg 32 :w) (src :rm gpr 32 :r))
  (:asm "KMOVD k1, r32") (:page "KMOVD") (:opsize 32) (:cpuid :avx512bw)
  (setq dest (wrap 32 src)))

(defx86 kmovd.r32.k "VEX.L0.F2.0F.W0 93 /r"
  ((dest :reg gpr 32 :w) (src :rm kreg 32 :r))
  (:asm "KMOVD r32, k1") (:page "KMOVD") (:opsize 32) (:cpuid :avx512bw)
  (setq dest (wrap 32 src)))

(defx86 kmovq.k.r64 "VEX.L0.F2.0F.W1 92 /r"
  ((dest :reg kreg 64 :w) (src :rm gpr 64 :r))
  (:asm "KMOVQ k1, r64") (:page "KMOVQ") (:opsize 64) (:cpuid :avx512bw)
  (setq dest (wrap 64 src)))

(defx86 kmovq.r64.k "VEX.L0.F2.0F.W1 93 /r"
  ((dest :reg gpr 64 :w) (src :rm kreg 64 :r))
  (:asm "KMOVQ r64, k1") (:page "KMOVQ") (:opsize 64) (:cpuid :avx512bw)
  (setq dest (wrap 64 src)))

(defx86 kandw.k.k.k "VEX.L1.0F.W0 41 /r"
  ((dest :reg kreg 16 :w) (src1 :vvvv kreg 16 :r) (src2 :rm kreg 16 :r))
  (:asm "KANDW k1, k2, k3") (:page "KANDW") (:cpuid :avx512f)
  (setq dest (logand (wrap 16 src1) (wrap 16 src2))))

(defx86 korw.k.k.k "VEX.L1.0F.W0 45 /r"
  ((dest :reg kreg 16 :w) (src1 :vvvv kreg 16 :r) (src2 :rm kreg 16 :r))
  (:asm "KORW k1, k2, k3") (:page "KORW") (:cpuid :avx512f)
  (setq dest (logior (wrap 16 src1) (wrap 16 src2))))

(defx86 kxorw.k.k.k "VEX.L1.0F.W0 47 /r"
  ((dest :reg kreg 16 :w) (src1 :vvvv kreg 16 :r) (src2 :rm kreg 16 :r))
  (:asm "KXORW k1, k2, k3") (:page "KXORW") (:cpuid :avx512f)
  (setq dest (logxor (wrap 16 src1) (wrap 16 src2))))

(defx86 kandnw.k.k.k "VEX.L1.0F.W0 42 /r"
  ((dest :reg kreg 16 :w) (src1 :vvvv kreg 16 :r) (src2 :rm kreg 16 :r))
  (:asm "KANDNW k1, k2, k3") (:page "KANDNW") (:cpuid :avx512f)
  (setq dest (logand (wrap 16 (lognot src1)) (wrap 16 src2))))

(defx86 knotw.k.k "VEX.L0.0F.W0 44 /r"
  ((dest :reg kreg 16 :w) (src :rm kreg 16 :r))
  (:asm "KNOTW k1, k2") (:page "KNOTW") (:cpuid :avx512f)
  (setq dest (wrap 16 (lognot src))))
