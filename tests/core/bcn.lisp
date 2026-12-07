;; BC4, BC5, BC6H, BC7 and E5B9G9R9 blocks decoded (src/core/bc.lisp) against
;; values worked out from the Khronos Data Format Specification 1.3 ([KHDF13]).
(in-package :core)

(defun bcn-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~X, want ~X~;~]~%" (equal got want) what (equal got want) got want))

;; ---- BC4 UNORM ----
;; 8-value mode: a0 = 200, a1 = 100; texel i takes index i mod 8
(let* ((idx (loop for i below 16 sum (ash (mod i 8) (* 3 i))))
       (a (logior 200 (ash 100 8) (ash idx 16)))
       (lo (ldb (byte 32 0) a)) (hi (ldb (byte 32 32) a)))
  (bcn-check "BC4 UNORM 8-value: indices 0..7"
             (loop for i below 8 collect (bc4-unorm-texel lo hi (mod i 4) (floor i 4)))
             ;; exact 257 * ((8-k)*200 + (k-1)*100) / 7 rounded half-up:
             ;; k=0: 51400, k=1: 25700, k=2: 47729, k=3: 44057, k=4: 40386, k=5: 36714, k=6: 33043, k=7: 29371
             (list 51400 25700 47729 44057 40386 36714 33043 29371)))

;; 6-value mode: a0 = 50, a1 = 150; k=6 -> 0, k=7 -> 65535
(let* ((idx (loop for i below 16 sum (ash (mod i 8) (* 3 i))))
       (a (logior 50 (ash 150 8) (ash idx 16)))
       (lo (ldb (byte 32 0) a)) (hi (ldb (byte 32 32) a)))
  (bcn-check "BC4 UNORM 6-value: indices 0..7"
             (loop for i below 8 collect (bc4-unorm-texel lo hi (mod i 4) (floor i 4)))
             (list 12850 38550 17990 23130 28270 33410 0 65535)))

;; ---- BC4 SNORM ----
;; 6-value mode: a0 = -128 (clamped to -127), a1 = 127; k=0 -> -32767 (#x8001), k=1 -> 32767 (#x7FFF),
;; k=6 -> -32767 (#x8001), k=7 -> 32767 (#x7FFF)
(let* ((idx (loop for i below 16 sum (ash (mod i 8) (* 3 i))))
       (a (logior #x80 (ash #x7F 8) (ash idx 16)))
       (lo (ldb (byte 32 0) a)) (hi (ldb (byte 32 32) a)))
  (bcn-check "BC4 SNORM 6-value: endpoints and extremes"
             (list (bc4-snorm-texel lo hi 0 0) (bc4-snorm-texel lo hi 1 0)
                   (bc4-snorm-texel lo hi 2 1) (bc4-snorm-texel lo hi 3 1))
             (list #x8001 #x7FFF #x8001 #x7FFF)))

;; 8-value mode: a0 = 127, a1 = 0
(let* ((idx (loop for i below 16 sum (ash (mod i 8) (* 3 i))))
       (a (logior #x7F (ash 0 8) (ash idx 16)))
       (lo (ldb (byte 32 0) a)) (hi (ldb (byte 32 32) a)))
  (bcn-check "BC4 SNORM 8-value: a0=127, a1=0, k=0,1,2"
             (list (bc4-snorm-texel lo hi 0 0) (bc4-snorm-texel lo hi 1 0) (bc4-snorm-texel lo hi 2 0))
             ;; k=2: 6/7 * 32767 = 28086
             (list 32767 0 28086)))

;; ---- BC5 UNORM and SNORM ----
(let* ((r0 #x000000FF) (r1 0) ; R: a0=255, a1=0, all indices 0 -> 65535
       (g0 #x0000FF00) (g1 0)) ; G: a0=0, a1=255, all indices 0 -> 0; index 1 -> 65535
  (bcn-check "BC5 UNORM R=65535 G=0" (bc5-unorm-texel r0 r1 g0 g1 0 0) #x0000FFFF)
  (bcn-check "BC5 SNORM R=-32767 G=32767"
             (bc5-snorm-texel #x00000080 0 #x0000007F 0 0 0) #x7FFF8001))

;; ---- BC6H UF16 and SF16 ----
;; Mode 11 (code = 3, 5 bits: 00011): 1 subset, 10-bit untransformed endpoints (R0 G0 B0 R1 G1 B1), 4-bit indices.
;; Bits 0..4 = 3; R0[9:0] at 5..14, G0[9:0] at 15..24, B0[9:0] at 25..34,
;; R1[9:0] at 35..44, G1[9:0] at 45..54, B1[9:0] at 55..64, indices (63 bits) at 65..127.
;; Set R0=0, G0=0, B0=0; R1=1023 (0x3FF -> unquant 0xFFFF -> finish 0x7BFF = max fp16),
;; G1=512 (0x200 -> unquant 0x8020 -> finish 0x3E0F), B1=0.
;; Texel 0 (anchor, 3 bits at 65..67) = 0; texel 1 (4 bits at 68..71) = 15 (weight 64 -> endpoint 1).
(let* ((blk (logior 3
                    (ash #x3FF 35) (ash #x200 45)
                    (ash 15 68)))
       (w0 (ldb (byte 32 0) blk)) (w1 (ldb (byte 32 32) blk))
       (w2 (ldb (byte 32 64) blk)) (w3 (ldb (byte 32 96) blk)))
  (bcn-check "BC6H UF16 mode 11: texel 0 (endpoint 0)"
             (bc6h-uf16-texel w0 w1 w2 w3 0 0) (ash #x3C00 48))
  (bcn-check "BC6H UF16 mode 11: texel 1 (endpoint 1: max fp16 R, ~1.5 G, 0 B, 1.0 A)"
             (bc6h-uf16-texel w0 w1 w2 w3 1 0)
             (logior #x7BFF (ash #x3E0F 16) (ash 0 32) (ash #x3C00 48))))

;; BC6H SF16 mode 11: R0 = -511 (10-bit 0x201 -> unquant -0x7FFF -> finish 0xFBFF = -max fp16), all indices 0
(let* ((blk (logior 3 (ash #x201 5)))
       (w0 (ldb (byte 32 0) blk)) (w1 (ldb (byte 32 32) blk))
       (w2 (ldb (byte 32 64) blk)) (w3 (ldb (byte 32 96) blk)))
  (bcn-check "BC6H SF16 mode 11: negative R0"
             (bc6h-sf16-texel w0 w1 w2 w3 0 0) (logior #xFBFF (ash #x3C00 48))))

;; BC6H reserved mode (code = 31): black RGB, alpha 1.0
(bcn-check "BC6H UF16 reserved mode -> black" (bc6h-uf16-texel #x1F 0 0 0 0 0) (ash #x3C00 48))

;; ---- BC7 ----
;; Mode 6 (first byte bit 6 set -> 0x40): 1 subset, 7-bit RGBA, 2 unique p-bits, 4-bit indices (63 bits at 65..127).
;; Bits 0..6 = 0x40; R0 at 7..13, R1 at 14..20, G0 at 21..27, G1 at 28..34,
;; B0 at 35..41, B1 at 42..48, A0 at 49..55, A1 at 56..62, p0 at 63, p1 at 64.
;; Set R0=127, p0=1 -> (255); G0=0, p0=1 -> 1; B0=0, p0=1 -> 1; A0=127, p0=1 -> 255.
;; Set R1=0, p1=0 -> 0; G1=127, p1=0 -> 254; B1=127, p1=0 -> 254; A1=127, p1=0 -> 254.
;; Texel 0 (anchor, 3 bits at 65..67) = 0 (weight 0 -> endpoint 0);
;; Texel 1 (4 bits at 68..71) = 15 (weight 64 -> endpoint 1).
(let* ((blk (logior #x40
                    (ash 127 7) (ash 0 14)
                    (ash 0 21) (ash 127 28)
                    (ash 0 35) (ash 127 42)
                    (ash 127 49) (ash 127 56)
                    (ash 1 63) (ash 0 64)
                    (ash 15 68)))
       (w0 (ldb (byte 32 0) blk)) (w1 (ldb (byte 32 32) blk))
       (w2 (ldb (byte 32 64) blk)) (w3 (ldb (byte 32 96) blk)))
  (bcn-check "BC7 mode 6: texel 0 (endpoint 0)"
             (bc7-texel w0 w1 w2 w3 0 0) (logior 255 (ash 1 8) (ash 1 16) (ash 255 24)))
  (bcn-check "BC7 mode 6: texel 1 (endpoint 1)"
             (bc7-texel w0 w1 w2 w3 1 0) (logior 0 (ash 254 8) (ash 254 16) (ash 254 24))))

;; BC7 invalid mode byte 0 -> transparent black
(bcn-check "BC7 mode byte 0 -> transparent black" (bc7-texel 0 #xFFFFFFFF #xFFFFFFFF #xFFFFFFFF 2 2) 0)

;; ---- E5B9G9R9 ----
;; e=15, r=256 -> 256 * 2^-9 = 0.5 (0x3800); g=512? max is 511; g=128 -> 0.25 (0x3400); b=0 -> 0; a=1.0 (0x3C00)
(bcn-check "E5B9G9R9 e=15 r=256 g=128 b=0"
           (e5b9g9r9-texel (logior 256 (ash 128 9) (ash 15 27)))
           (logior #x3800 (ash #x3400 16) (ash 0 32) (ash #x3C00 48)))
;; e=24, r=1 -> 1.0 (0x3C00); e=0, r=1 -> subnormal 2^-24 (0x0001)
(bcn-check "E5B9G9R9 e=24 r=1 -> 1.0"
           (e5b9g9r9-texel (logior 1 (ash 24 27)))
           (logior #x3C00 (ash #x3C00 48)))
(bcn-check "E5B9G9R9 e=0 r=1 -> subnormal"
           (e5b9g9r9-texel 1)
           (logior #x0001 (ash #x3C00 48)))
