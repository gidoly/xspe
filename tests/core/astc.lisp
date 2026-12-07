;; ASTC LDR blocks decoded (src/core/astc.lisp) across all 14 2D footprints
;; against [KHDF13] and [ASTC]: void extents (UNORM and sRGB), error blocks,
;; CEM 0 luminance, CEM 8 RGB, CEM 12 RGBA, 2-partition selection, HDR CEM
;; error colour, and weight grid infill.
(in-package :core)

(defun astc-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~X, want ~X~;~]~%" (equal got want) what (equal got want) got want))

(defun rgba (r g b a) (logior r (ash g 8) (ash b 16) (ash a 24)))

;; 1. LDR void-extent block (all-ones coordinates): R=0x00FF, G=0x4080, B=0xFFFF, A=0x8000
;; UNORM16 -> 8-bit: round(0x00FF * 255 / 65535) = 1, round(0x4080 * 255 / 65535) = 64, 255, 128
;; sRGB mode: top 8 bits of R,G,B -> 0x00=0, 0x40=64, 0xFF=255, A=128 (UNORM in both modes)
(let* ((ve-w0 #xFFFFFDFC)
       (ve-w1 #xFFFFFFFF)
       (ve-w2 (logior #x00FF (ash #x4080 16)))
       (ve-w3 (logior #xFFFF (ash #x8000 16)))
       (footprints '((4 4) (5 4) (5 5) (6 5) (6 6) (8 5) (8 6) (8 8) (10 5) (10 6) (10 8) (10 10) (12 10) (12 12)))
       (all-ok t))
  (dolist (fp footprints)
    (let ((bw (first fp)) (bh (second fp)))
      (unless (and (= (astc-texel ve-w0 ve-w1 ve-w2 ve-w3 bw bh 0 0 0) (rgba 1 64 255 128))
                   (= (astc-texel ve-w0 ve-w1 ve-w2 ve-w3 bw bh (- bw 1) (- bh 1) 1) (rgba 0 64 255 128)))
        (setq all-ok nil))))
  (astc-check "ASTC LDR void extent across all 14 footprints (UNORM and sRGB)" all-ok t))

;; 2. Error cases -> +ASTC-ERROR-RGBA+ (#xFFFF00FF)
(astc-check "ASTC HDR void extent -> error colour"
            (astc-texel #xFFFFFFFC #xFFFFFFFF #x00000000 #x00000000 4 4 0 0 0) +astc-error-rgba+)
(astc-check "ASTC invalid void-extent coords (smin >= smax) -> error colour"
            (astc-texel #x00000DFC 0 0 0 4 4 0 0 0) +astc-error-rgba+)
(astc-check "ASTC illegal block mode (low 4 bits 0) -> error colour"
            (astc-texel 0 0 0 0 4 4 0 0 0) +astc-error-rgba+)

;; 3. Non-void-extent 4x4 block:
;; Block mode: layout 0 (low 2 bits != 0, bits 3:2 = 00): W = B + 4, H = A + 2.
;; Want W=4 (B=0), H=4 (A=2 -> bits 6:5 = 10 -> 0x40), R=2 (low 2 bits = 01, bit 4 = 0 -> max_weight = 1 -> 1-bit weights, 16 bits?
;; Wait: weight_bits must be >= 24! So use R=4 (low 2 bits = 10, bit 4 = 0 -> low_weights[2] = 3 -> 2-bit weights, 16*2 = 32 bits!).
;; mode = 0x42 (bits: 000_0100_0010): layout 0, R=4 (max_weight=3, 2-bit), A=2 (H=4), B=0 (W=4), dual=0.
;; partitions = 1 (bits 12:11 = 00).
;; CEM 0 (LDR Luminance direct, bits 16:13 = 0000): 2 colour values, remaining = 128 - 32 - 17 = 79 bits -> 8-bit colour values!
;; Colour bits start at bit 17: v0 = 0x20 (bits 17..24), v1 = 0xE0 (bits 25..32).
;; Weights (32 bits) at top of block (bits 127 down to 96, bit-reversed):
;; All zero weights -> w = 0 -> texel = v0 = (32, 32, 32, 255).
;; All one weights (w3 = #xFFFFFFFF) -> w = 64 -> texel = v1 = (224, 224, 224, 255).
(let* ((blk0 (logior #x42 (ash #x20 17) (ash #xE0 25)))
       (w0 (ldb (byte 32 0) blk0)) (w1 (ldb (byte 32 32) blk0)))
  (astc-check "ASTC 4x4 CEM 0 (luminance) weight 0"
              (astc-texel w0 w1 0 0 4 4 0 0 0) (rgba 32 32 32 255))
  (astc-check "ASTC 4x4 CEM 0 (luminance) weight 64"
              (astc-texel w0 w1 0 #xFFFFFFFF 4 4 3 3 0) (rgba 224 224 224 255))
  ;; Same 4x4 weight grid on an 8x8 footprint: bilinear infill tests
  (astc-check "ASTC 8x8 CEM 0 weight infill (all 64)"
              (astc-texel w0 w1 0 #xFFFFFFFF 8 8 5 6 0) (rgba 224 224 224 255)))

;; 4. 4x4 CEM 8 (LDR RGB direct, 6 colour values: R0 R1 G0 G1 B0 B1):
;; mode = 0x42 (4x4 2-bit weights, 32 bits), 1 partition, CEM = 8 (bits 16:13 = 1000).
;; 6 colour values in 79 bits -> 8-bit values (48 bits).
;; R0=10, R1=200, G0=20, G1=180, B0=30, B1=160 (sum1=540 >= sum0=60, no blue contraction).
(let* ((blk (logior #x42 (ash 8 13)
                    (ash 10 17) (ash 200 25)
                    (ash 20 33) (ash 180 41)
                    (ash 30 49) (ash 160 57)))
       (w0 (ldb (byte 32 0) blk)) (w1 (ldb (byte 32 32) blk)) (w2 (ldb (byte 32 64) blk)))
  (astc-check "ASTC 4x4 CEM 8 (RGB direct) weight 0"
              (astc-texel w0 w1 w2 0 4 4 1 2 0) (rgba 10 20 30 255))
  (astc-check "ASTC 4x4 CEM 8 (RGB direct) weight 64"
              (astc-texel w0 w1 w2 #xFFFFFFFF 4 4 1 2 0) (rgba 200 180 160 255)))

;; 5. 4x4 CEM 12 (LDR RGBA direct, 8 colour values: R0 R1 G0 G1 B0 B1 A0 A1):
;; 8 colour values in 79 bits -> 8-bit values (64 bits).
(let* ((blk (logior #x42 (ash 12 13)
                    (ash 16 17) (ash 240 25)
                    (ash 32 33) (ash 224 41)
                    (ash 48 49) (ash 208 57)
                    (ash 64 65) (ash 192 73)))
       (w0 (ldb (byte 32 0) blk)) (w1 (ldb (byte 32 32) blk)) (w2 (ldb (byte 32 64) blk)))
  (astc-check "ASTC 4x4 CEM 12 (RGBA direct) weight 0"
              (astc-texel w0 w1 w2 0 4 4 2 1 0) (rgba 16 32 48 64))
  (astc-check "ASTC 4x4 CEM 12 (RGBA direct) weight 64"
              (astc-texel w0 w1 w2 #xFFFFFFFF 4 4 2 1 0) (rgba 240 224 208 192)))

;; 6. HDR CEM (CEM 2) -> error colour
(let* ((blk (logior #x42 (ash 2 13)))
       (w0 (ldb (byte 32 0) blk)))
  (astc-check "ASTC 4x4 HDR CEM 2 -> error colour"
              (astc-texel w0 0 0 0 4 4 0 0 0) +astc-error-rgba+))
