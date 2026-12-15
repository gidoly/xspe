;;;; bc.lisp - BC1 to BC7 and E5B9G9R9 blocks decoded to texels.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For a GPU without native block-compression support (a spec-limits build,
;;;; a phone): these decoders give the exact texel value of a block, from the
;;;; Khronos Data Format Specification 1.3 ([KHDF13]):
;;;;
;;;;   BC1, BC2, BC3  "S3TC Compressed Texture Image Formats" -> R8G8B8A8 (u32)
;;;;   BC4, BC5       "RGTC Compressed Texture Image Formats" -> R16 / R16G16 UNORM or SNORM
;;;;   BC6H           "BPTC Compressed Texture Image Formats" -> R16G16B16A16_SFLOAT (u64, A = 1.0)
;;;;   BC7            "BPTC Compressed Texture Image Formats" -> R8G8B8A8 (u32)
;;;;   E5B9G9R9       "Shared Exponent" -> R16G16B16A16_SFLOAT (u64, A = 1.0)
;;;;
;;;; The packed BPTC partition, anchor and mode tables follow [SCARLETNX]
;;;; (src/nx/gpu/texture/texconv.glsl, GPL-3.0-or-later), which encodes [KHDF13]'s
;;;; tables verbatim. Each block is little-endian: texel (x, y) is index 4y + x.

(in-package :core)

(defcodec-fn bc-unorm8 (num den)
  "the 8-bit UNORM nearest NUM / DEN (in [0, 1]), half up"
  (declare (type (unsigned-byte 32) num den))
  (floor (+ (* 510 num) den) (* 2 den)))

(defcodec-fn bc-channel (a b max i four)
  "one channel of a BC1 colour: endpoints A and B (fields up to MAX), index I, in the four-colour mode (FOUR 1)
   or the three-colour one"
  (declare (type (unsigned-byte 32) a b max i four))
  (case i
    (0 (bc-unorm8 a max))
    (1 (bc-unorm8 b max))
    (2 (if (= four 1) (bc-unorm8 (+ (* 2 a) b) (* 3 max)) (bc-unorm8 (+ a b) (* 2 max))))
    (otherwise (if (= four 1) (bc-unorm8 (+ a (* 2 b)) (* 3 max)) 0))))

(defcodec-fn bc1-colour (w0 i force-four)
  "texel colour of index I of the BC1 endpoints W0, opaque; FORCE-FOUR 1 (BC2, BC3) takes the four-colour mode
   whatever the endpoints' order, else it is the one of colour 0 > colour 1 -> R | G << 8 | B << 16 | A << 24,
   index 3 of the three-colour mode transparent black"
  (declare (type (unsigned-byte 32) w0 i force-four))
  (let* ((c0 (ldb (byte 16 0) w0)) (c1 (ldb (byte 16 16) w0))
         (four (if (or (= force-four 1) (> c0 c1)) 1 0)))
    (if (and (= four 0) (= i 3))
        0
        (logior (bc-channel (ldb (byte 5 11) c0) (ldb (byte 5 11) c1) 31 i four)
                (ash (bc-channel (ldb (byte 6 5) c0) (ldb (byte 6 5) c1) 63 i four) 8)
                (ash (bc-channel (ldb (byte 5 0) c0) (ldb (byte 5 0) c1) 31 i four) 16)
                (ash 255 24)))))

(defcodec-fn bc1-texel (w0 w1 x y)
  "texel (X, Y) of the BC1 block W0 W1"
  (declare (type (unsigned-byte 32) w0 w1 x y))
  (bc1-colour w0 (ldb (byte 2 (* 2 (+ x (* 4 y)))) w1) 0))

(defcodec-fn bc-bits64 (lo hi at n)
  "N bits (0..16) from bit AT of the 64-bit word pair LO HI"
  (declare (type (unsigned-byte 32) lo hi at n))
  (bc-bits128 lo hi 0 0 at n))

(defcodec-fn bc2-texel-words (lo hi w0 w1 x y)
  "texel (X, Y) of the BC2 block: explicit alpha words LO HI, colour W0 W1"
  (declare (type (unsigned-byte 32) lo hi w0 w1 x y))
  (let ((t4 (+ x (* 4 y))))
    (declare (type (unsigned-byte 32) t4))
    (logior (ldb (byte 24 0) (bc1-colour w0 (ldb (byte 2 (* 2 t4)) w1) 1))
            (ash (* 17 (bc-bits64 lo hi (* 4 t4) 4)) 24))))

(defun bc2-texel (a w0 w1 x y)
  "texel (X, Y) of the BC2 block: explicit alpha A, colour W0 W1"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) w0 w1 x y))
  (bc2-texel-words (ldb (byte 32 0) a) (ldb (byte 32 32) a) w0 w1 x y))

(defcodec-fn bc3-alpha (a0 a1 i)
  "alpha of index I of the BC3 endpoints A0, A1"
  (declare (type (unsigned-byte 32) a0 a1 i))
  (cond ((= i 0) a0)
        ((= i 1) a1)
        ((> a0 a1) (bc-unorm8 (+ (* (- 8 i) a0) (* (- i 1) a1)) (* 7 255)))
        ((< i 6) (bc-unorm8 (+ (* (- 6 i) a0) (* (- i 1) a1)) (* 5 255)))
        ((= i 6) 0)
        (t 255)))

(defcodec-fn bc3-texel-words (lo hi w0 w1 x y)
  "texel (X, Y) of the BC3 block: interpolated alpha words LO HI, colour W0 W1"
  (declare (type (unsigned-byte 32) lo hi w0 w1 x y))
  (let ((t4 (+ x (* 4 y))))
    (declare (type (unsigned-byte 32) t4))
    (logior (ldb (byte 24 0) (bc1-colour w0 (ldb (byte 2 (* 2 t4)) w1) 1))
            (ash (bc3-alpha (ldb (byte 8 0) lo) (ldb (byte 8 8) lo) (bc-bits64 lo hi (+ 16 (* 3 t4)) 3)) 24))))

(defun bc3-texel (a w0 w1 x y)
  "texel (X, Y) of the BC3 block: interpolated alpha A, colour W0 W1"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) w0 w1 x y))
  (bc3-texel-words (ldb (byte 32 0) a) (ldb (byte 32 32) a) w0 w1 x y))

;;; ---- BC4 and BC5 (RGTC) ------------------------------------------------------------------------

(defcodec-fn bc4-unorm-texel (lo hi x y)
  "texel (X, Y) of a BC4 UNORM block (LO, HI little-endian 32-bit words) -> 16-bit UNORM"
  (declare (type (unsigned-byte 32) lo hi x y))
  (let* ((a0 (ldb (byte 8 0) lo))
         (a1 (ldb (byte 8 8) lo))
         (k (bc-bits64 lo hi (+ 16 (* 3 (+ x (* 4 y)))) 3)))
    (declare (type (unsigned-byte 32) a0 a1 k))
    (cond ((= k 0) (* a0 257))
          ((= k 1) (* a1 257))
          ((> a0 a1) (floor (+ (* 257 (+ (* (- 8 k) a0) (* (- k 1) a1))) 3) 7))
          ((< k 6) (floor (+ (* 257 (+ (* (- 6 k) a0) (* (- k 1) a1))) 2) 5))
          ((= k 6) 0)
          (t 65535))))

(defcodec-fn bc4-snorm-scale (num den)
  "signed rational NUM / (127 * DEN) rounded symmetrically to 16-bit SNORM (two's complement u16)"
  (declare (type (signed-byte 32) num) (type (unsigned-byte 32) den))
  (let* ((neg (< num 0))
         (mag (if neg (- num) num))
         (d (* 127 den))
         (v (floor (+ (* mag 32767) (ash d -1)) d)))
    (declare (type (unsigned-byte 32) mag d v))
    (ldb (byte 16 0) (if neg (- v) v))))

(defcodec-fn bc4-snorm-texel (lo hi x y)
  "texel (X, Y) of a BC4 SNORM block (LO, HI little-endian 32-bit words) -> 16-bit SNORM (two's complement)"
  (declare (type (unsigned-byte 32) lo hi x y))
  (let* ((a0 (max -127 (sext 8 (ldb (byte 8 0) lo))))
         (a1 (max -127 (sext 8 (ldb (byte 8 8) lo))))
         (k (bc-bits64 lo hi (+ 16 (* 3 (+ x (* 4 y)))) 3)))
    (declare (type (signed-byte 32) a0 a1) (type (unsigned-byte 32) k))
    (cond ((= k 0) (bc4-snorm-scale a0 1))
          ((= k 1) (bc4-snorm-scale a1 1))
          ((> a0 a1) (bc4-snorm-scale (+ (* (- 8 k) a0) (* (- k 1) a1)) 7))
          ((< k 6) (bc4-snorm-scale (+ (* (- 6 k) a0) (* (- k 1) a1)) 5))
          ((= k 6) #x8001)
          (t #x7FFF))))

(defcodec-fn bc5-unorm-texel (w0 w1 w2 w3 x y)
  "texel (X, Y) of a BC5 UNORM block (W0..W3) -> R16 | G16 << 16"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y))
  (logior (bc4-unorm-texel w0 w1 x y) (ash (bc4-unorm-texel w2 w3 x y) 16)))

(defcodec-fn bc5-snorm-texel (w0 w1 w2 w3 x y)
  "texel (X, Y) of a BC5 SNORM block (W0..W3) -> R16 | G16 << 16 (two's complement)"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y))
  (logior (bc4-snorm-texel w0 w1 x y) (ash (bc4-snorm-texel w2 w3 x y) 16)))

;;; ---- BPTC (BC6H and BC7) shared tables and helpers --------------------------------------------
;;; Tables from [KHDF13] "BPTC Compressed Texture Image Formats", packed as in [SCARLETNX]
;;; src/nx/gpu/texture/texconv.glsl.

(declaim (type (simple-array (unsigned-byte 32) (32)) *bc-part2*)
         (type (simple-array (unsigned-byte 32) (64)) *bc-part3*)
         (type (simple-array (unsigned-byte 32) (8)) *bc-anchor2* *bc-anchor3a* *bc-anchor3b* *bc7-mode*)
         (type (simple-array (unsigned-byte 32) (7)) *bc-weight*)
         (type (simple-array (unsigned-byte 32) (15)) *bc6-mode*)
         (type (simple-array (unsigned-byte 32) (118)) *bc6-field*)
         (type (simple-array (signed-byte 32) (12)) *bc6-e*)
         (type (simple-array (signed-byte 32) (24)) *bc7-e*)
         (type (simple-array (signed-byte 32) (4)) *bc7-px*)
         (type (simple-array (unsigned-byte 32) (4)) *bc6-px*))

(defcodec-table *bc-part2*
  (make-array 32 :element-type '(unsigned-byte 32) :initial-contents
              '(#x8888CCCC #xECC8EEEE #xFEECC880 #xEC80FEC8 #xFFECC800 #xE800FE80 #xFF00FFE8 #xF000FFF0
                #x008EF710 #x08CE7100 #x7310008C #x8CCE3100 #x3110088C #x366C6666 #x0FF017E8 #x399C718E
                #xF0F0AAAA #x33CC5A5A #x55AA3C3C #xA55A9696 #x13C873CE #x3BDC324C #xC33C6996 #x06609966
                #x04E40272 #x27204E40 #x936CC936 #x639C39C6 #x9CC69336 #xE718817E #x0FCCCCF0 #xEE227744)))

(defcodec-table *bc-part3*
  (make-array 64 :element-type '(unsigned-byte 32) :initial-contents
              '(#xAA685050 #x6A5A5040 #x5A5A4200 #x5450A0A8 #xA5A50000 #xA0A05050 #x5555A0A0 #x5A5A5050
                #xAA550000 #xAA555500 #xAAAA5500 #x90909090 #x94949494 #xA4A4A4A4 #xA9A59450 #x2A0A4250
                #xA5945040 #x0A425054 #xA5A5A500 #x55A0A0A0 #xA8A85454 #x6A6A4040 #xA4A45000 #x1A1A0500
                #x0050A4A4 #xAAA59090 #x14696914 #x69691400 #xA08585A0 #xAA821414 #x50A4A450 #x6A5A0200
                #xA9A58000 #x5090A0A8 #xA8A09050 #x24242424 #x00AA5500 #x24924924 #x24499224 #x50A50A50
                #x500AA550 #xAAAA4444 #x66660000 #xA5A0A5A0 #x50A050A0 #x69286928 #x44AAAA44 #x66666600
                #xAA444444 #x54A854A8 #x95809580 #x96969600 #xA85454A8 #x80959580 #xAA141414 #x96960000
                #xAAAA1414 #xA05050A0 #xA0A5A5A0 #x96000000 #x40804080 #xA9A8A9A8 #xAAAAAA44 #x2A4A5254)))

(defcodec-table *bc-anchor2*
  (make-array 8 :element-type '(unsigned-byte 32) :initial-contents
              '(#xFFFFFFFF #xFFFFFFFF #xF882282F #x22882282 #xFF8286FF #x6FF22282 #x22FF8626 #xF22FFFFF)))

(defcodec-table *bc-anchor3a*
  (make-array 8 :element-type '(unsigned-byte 32) :initial-contents
              '(#xFF38FF33 #x33566688 #xA633F833 #xFF586885 #xF8A653F8 #xFFFF5F3F #xA58555F3 #x33CFD8A5)))

(defcodec-table *bc-anchor3b*
  (make-array 8 :element-type '(unsigned-byte 32) :initial-contents
              '(#x83FF388F #x8FFFFFFF #x8F8F3F8F #x8AFFA6F3 #xA98AAF3F #x8663F8F6 #xFFFFFF3F #x8FF3FFFF)))

(defcodec-table *bc-weight*
  (make-array 7 :element-type '(unsigned-byte 32) :initial-contents
              '(#x402B1500 #x1B120900 #x40372E25 #x0D090400 #x1E1A1511 #x2F2B2622 #x403C3733)))

(defcodec-table *bc6-mode*
  (make-array 15 :element-type '(unsigned-byte 32) :initial-contents
              '(#x00555560 #x136663E1 #x2A4455E2 #x3C4545E6 #x505445EA
                #x645554EE #x77556472 #x8A565476 #x9F65547A #xB466633E
                #xCBAAA503 #xD19995C7 #xDA88864B #xE344484F #xEC000000)))

(defcodec-table *bc6-field*
  (make-array 118 :element-type '(unsigned-byte 32) :initial-contents
              '(#x04480447 #x0900044B #x09020901 #x044A0403 #x04040307 #x030A000B #x011B0405 #x04060308
                #x0409022B #x0557033B #x055A044A #x000B0600 #x0448011B #x05580601 #x0447022B #x033B0602
                #x044B055B #x03070503 #x030A0504 #x03080505 #x05090506 #x09010900 #x04030902 #x03070AA0
                #x0AA10304 #x030A000B #x0AA20305 #x0308011B #x022B0406 #x033B0409 #x09010900 #x03030902
                #x044A0AA0 #x04040307 #x030A0AA1 #x0AA20305 #x0308011B #x000B0306 #x0309022B #x033B0447
                #x09010900 #x03030902 #x04480AA0 #x03040307 #x000B0AA1 #x0405030A #x03080AA2 #x011B0306
                #x0309022B #x033B044B #x04480800 #x04470801 #x044B0802 #x044A0403 #x04040307 #x030A000B
                #x011B0405 #x04060308 #x0409022B #x0700033B #x0448044A #x022B0701 #x07020447 #x044B033B
                #x03070503 #x000B0404 #x0405030A #x0308011B #x05090506 #x000B0700 #x07010448 #x04470557
                #x055A0702 #x0403044B #x0307044A #x030A0504 #x011B0405 #x04060308 #x0409022B #x0700033B
                #x0448011B #x05580701 #x07020447 #x044B055B #x044A0403 #x04040307 #x030A000B #x03080505
                #x022B0406 #x033B0409 #x044A0500 #x011B000B #x05010448 #x05580557 #x0447022B #x055A0502
                #x055B033B #x0503044B #x05040307 #x0505030A #x05060308 #x09000509 #x09020901 #x09040903
                #x09000905 #x09020901 #x0AA00803 #x0AA10804 #x0AA20805 #x09010900 #x07030902 #x07040AB0
                #x07050AB1 #x09000AB2 #x09020901 #x0AF00303 #x0AF10304 #x0AF20305)))

(defcodec-table *bc7-mode*
  (make-array 8 :element-type '(unsigned-byte 32) :initial-contents
              '(#x03040043 #x03060062 #x02050063 #x02070062 #x32651201 #x22870201 #x04770001 #x02550062)))

(defcodec-table *bc6-e* (make-array 12 :element-type '(signed-byte 32) :initial-element 0))
(defcodec-table *bc7-e* (make-array 24 :element-type '(signed-byte 32) :initial-element 0))
(defcodec-table *bc7-px* (make-array 4 :element-type '(signed-byte 32) :initial-element 0))
(defcodec-table *bc6-px* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))

(defcodec-fn bc-bits128 (w0 w1 w2 w3 at n)
  "N bits (0..16) from bit AT of the 128-bit block W0..W3"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 at n))
  (if (= n 0)
      0
      (let* ((wi (ash at -5))
             (s (logand at 31))
             (lo (case wi (0 w0) (1 w1) (2 w2) (otherwise w3)))
             (hi (case wi (0 w1) (1 w2) (2 w3) (otherwise 0)))
             (v (if (= s 0) lo (logior (ash lo (- s)) (wrap 32 (ash hi (- 32 s)))))))
        (declare (type (unsigned-byte 32) wi s lo hi v))
        (logand v (- (ash 1 n) 1)))))

(defcodec-fn bc-expand8 (v bits)
  "expand BITS-bit unsigned value V (4..8 bits) to 8 bits by repeating its high bits"
  (declare (type (unsigned-byte 32) v bits))
  (logior (ash v (- 8 bits)) (ash v (- 8 (* 2 bits)))))

(defcodec-fn bc-weight (bits k)
  "BPTC interpolation weight (0..64) for BITS-bit index K (BITS 2, 3 or 4)"
  (declare (type (unsigned-byte 32) bits k))
  (let ((base (cond ((= bits 2) 0) ((= bits 3) 1) (t 3))))
    (declare (type (unsigned-byte 32) base))
    (logand (ash (aref *bc-weight* (+ base (ash k -2))) (- (* (logand k 3) 8))) 255)))

(defcodec-fn bc-lerp (a b w)
  "BPTC 64-step interpolation ((64 - W) * A + W * B + 32) >> 6"
  (declare (type (signed-byte 32) a b) (type (unsigned-byte 32) w))
  (ash (+ (* a (- 64 w)) (* b w) 32) -6))

(defcodec-fn bc-subset (ns p i)
  "subset of pixel I (0..15) in partition P of NS subsets (1, 2 or 3)"
  (declare (type (unsigned-byte 32) ns p i))
  (cond ((= ns 1) 0)
        ((= ns 2) (logand (ash (aref *bc-part2* (ash p -1)) (- (+ (* (logand p 1) 16) i))) 1))
        (t (logand (ash (aref *bc-part3* p) (- (* 2 i))) 3))))

(defcodec-fn bc-anchor (ns p s)
  "anchor pixel of subset S (1 or 2) in partition P of NS subsets"
  (declare (type (unsigned-byte 32) ns p s))
  (let ((tab (cond ((= ns 2) (aref *bc-anchor2* (ash p -3)))
                   ((= s 1) (aref *bc-anchor3a* (ash p -3)))
                   (t (aref *bc-anchor3b* (ash p -3))))))
    (declare (type (unsigned-byte 32) tab))
    (logand (ash tab (- (* (logand p 7) 4))) 15)))

(defcodec-fn bc-index128 (w0 w1 w2 w3 ns p at bits i)
  "pixel I's BITS-bit index starting at bit AT, accounting for anchor bits"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 ns p at bits i))
  (let* ((a1 (if (>= ns 2) (bc-anchor ns p 1) 16))
         (a2 (if (= ns 3) (bc-anchor ns p 2) 16))
         (pos (- (+ at (* i bits)) (if (> i 0) 1 0) (if (> i a1) 1 0) (if (> i a2) 1 0)))
         (anchor (or (= i 0) (= i a1) (= i a2))))
    (declare (type (unsigned-byte 32) a1 a2 pos))
    (bc-bits128 w0 w1 w2 w3 pos (if anchor (- bits 1) bits))))

;;; ---- BC6H --------------------------------------------------------------------------------------

(defcodec-fn bc-rev-bits (v n)
  "reverse the low N bits of V"
  (declare (type (unsigned-byte 32) v n))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (dotimes (k n r)
      (setq r (logior (ash r 1) (logand (ash v (- k)) 1))))))

(defcodec-fn bc6-sext (v bits)
  "sign-extend BITS-bit unsigned V to a signed 32-bit integer"
  (declare (type (unsigned-byte 32) v bits))
  (let ((sign (ash 1 (- bits 1))))
    (declare (type (unsigned-byte 32) sign))
    (the (signed-byte 32)
         (if (/= (logand v sign) 0) (- (logand v (- (ash 1 bits) 1)) (ash 1 bits)) (logand v (- (ash 1 bits) 1))))))

(defcodec-fn bc6-unquantize (v epb sf)
  "BC6H endpoint unquantization ([KHDF13] BPTC BC6H): SF 1 signed, 0 unsigned"
  (declare (type (signed-byte 32) v) (type (unsigned-byte 32) epb sf))
  (the (signed-byte 32)
       (if (= sf 0)
           (cond ((>= epb 15) v)
                 ((= v 0) 0)
                 ((= v (- (ash 1 epb) 1)) #xFFFF)
                 (t (ash (+ (ash v 16) #x8000) (- epb))))
           (if (>= epb 16)
               v
               (let* ((neg (< v 0))
                      (m (if neg (- v) v))
                      (q (cond ((= m 0) 0)
                               ((>= m (- (ash 1 (- epb 1)) 1)) #x7FFF)
                               (t (ash (+ (ash m 15) #x4000) (- (- epb 1)))))))
                 (declare (type (unsigned-byte 32) m q))
                 (if neg (- q) q))))))

(defcodec-fn bc6-finish (v sf)
  "BC6H finish-unquantize to IEEE 754 binary16 bit pattern"
  (declare (type (signed-byte 32) v) (type (unsigned-byte 32) sf))
  (if (= sf 0)
      (ash (* v 31) -6)
      (if (< v 0)
          (logior #x8000 (ash (* (- v) 31) -5))
          (ash (* v 31) -5))))

(defcodec-fn bc6h-texel-words (w0 w1 w2 w3 x y sf)
  "decode texel (X, Y) of BC6H block W0..W3 (SF 0 UF16, 1 SF16) into *BC6-PX* -> 0"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y sf))
  (let* ((code (if (< (logand w0 3) 2) (logand w0 3) (logand w0 31)))
         (m 0))
    (declare (type (unsigned-byte 32) code m))
    (loop while (and (< m 14)
                     (or (/= (logand (aref *bc6-mode* m) 31) code)
                         (not (eq (< m 2) (< code 2)))))
          do (setq m (+ m 1)))
    (when (= m 14)
      (setf (aref *bc6-px* 0) 0 (aref *bc6-px* 1) 0 (aref *bc6-px* 2) 0 (aref *bc6-px* 3) #x3C00)
      (return-from bc6h-texel-words 0))
    (dotimes (k 12) (setf (aref *bc6-e* k) 0))
    (let* ((mw (aref *bc6-mode* m))
           (s0 (ash mw -24))
           (s1 (ash (aref *bc6-mode* (+ m 1)) -24))
           (at (if (< m 2) 2 5))
           (ns 1)
           (p 0)
           (tr (/= (logand mw 64) 0))
           (epb (logand (ash mw -7) 31)))
      (declare (type (unsigned-byte 32) mw s0 s1 at ns p epb))
      (loop for s of-type (unsigned-byte 32) from s0 below s1
            do (let* ((fw (logand (ash (aref *bc6-field* (ash s -1)) (- (* (logand s 1) 16))) #xFFFF))
                      (first (logand (ash fw -4) 15))
                      (last (ash fw -8))
                      (n (+ (if (>= last first) (- last first) (- first last)) 1))
                      (v (bc-bits128 w0 w1 w2 w3 at n)))
                 (declare (type (unsigned-byte 32) fw first last n v))
                 (setq at (+ at n))
                 (when (< last first) (setq v (bc-rev-bits v n)))
                 (let ((idx (logand fw 15)))
                   (declare (type (unsigned-byte 32) idx))
                   (setf (aref *bc6-e* idx) (logior (aref *bc6-e* idx) (ash v (min first last)))))))
      (when (/= (logand mw 32) 0)
        (setq ns 2 p (bc-bits128 w0 w1 w2 w3 at 5) at (+ at 5)))
      (dotimes (c 3)
        (let ((db (logand (ash mw (- (+ 12 (* 4 c)))) 15))
              (epmask (- (ash 1 epb) 1)))
          (declare (type (unsigned-byte 32) db epmask))
          (when (= sf 1) (setf (aref *bc6-e* c) (bc6-sext (wrap 32 (aref *bc6-e* c)) epb)))
          (loop for k of-type (unsigned-byte 32) from 1 below (* 2 ns)
                do (let ((v (aref *bc6-e* (+ (* 3 k) c))))
                     (declare (type (signed-byte 32) v))
                     (when (or (= sf 1) tr) (setq v (bc6-sext (wrap 32 v) (if tr db epb))))
                     (when tr
                       (setq v (logand (+ (aref *bc6-e* c) v) epmask))
                       (when (= sf 1) (setq v (bc6-sext (wrap 32 v) epb))))
                     (setf (aref *bc6-e* (+ (* 3 k) c)) v)))
          (dotimes (k (* 2 ns))
            (setf (aref *bc6-e* (+ (* 3 k) c)) (bc6-unquantize (aref *bc6-e* (+ (* 3 k) c)) epb sf)))))
      (let* ((i (+ x (* 4 y)))
             (ib (if (= ns 2) 3 4))
             (sub (bc-subset ns p i))
             (w (bc-weight ib (bc-index128 w0 w1 w2 w3 ns p at ib i)))
             (r (bc6-finish (bc-lerp (aref *bc6-e* (* 6 sub)) (aref *bc6-e* (+ (* 6 sub) 3)) w) sf))
             (g (bc6-finish (bc-lerp (aref *bc6-e* (+ (* 6 sub) 1)) (aref *bc6-e* (+ (* 6 sub) 4)) w) sf))
             (b (bc6-finish (bc-lerp (aref *bc6-e* (+ (* 6 sub) 2)) (aref *bc6-e* (+ (* 6 sub) 5)) w) sf)))
        (declare (type (unsigned-byte 32) i ib sub w r g b))
        (setf (aref *bc6-px* 0) r (aref *bc6-px* 1) g (aref *bc6-px* 2) b (aref *bc6-px* 3) #x3C00)
        0))))

(defun bc6h-texel-1 (w0 w1 w2 w3 x y sf)
  "texel (X, Y) of a BC6H block W0..W3 (SF 0 UF16, 1 SF16) -> R16 | G16<<16 | B16<<32 | 0x3C00<<48"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y sf))
  (bc6h-texel-words w0 w1 w2 w3 x y sf)
  (logior (aref *bc6-px* 0) (ash (aref *bc6-px* 1) 16) (ash (aref *bc6-px* 2) 32) (ash (aref *bc6-px* 3) 48)))

(defun bc6h-uf16-texel (w0 w1 w2 w3 x y)
  "texel (X, Y) of a BC6H unsigned-float block W0..W3 -> packed RGBA16F (u64)"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y))
  (bc6h-texel-1 w0 w1 w2 w3 x y 0))

(defun bc6h-sf16-texel (w0 w1 w2 w3 x y)
  "texel (X, Y) of a BC6H signed-float block W0..W3 -> packed RGBA16F (u64)"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y))
  (bc6h-texel-1 w0 w1 w2 w3 x y 1))

;;; ---- BC7 ---------------------------------------------------------------------------------------

(defcodec-fn bc7-texel (w0 w1 w2 w3 x y)
  "texel (X, Y) of a BC7 block W0..W3 -> R8G8B8A8 (u32); mode byte 0 decodes as transparent black"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y))
  (let ((b0 (logand w0 255)))
    (declare (type (unsigned-byte 32) b0))
    (when (= b0 0) (return-from bc7-texel 0))
    (let* ((mode (ctz 8 b0))
           (mw (aref *bc7-mode* mode))
           (ns (logand mw 15))
           (pb (logand (ash mw -4) 15))
           (rb (logand (ash mw -8) 15))
           (sb (logand (ash mw -12) 15))
           (cb (logand (ash mw -16) 15))
           (ab (logand (ash mw -20) 15))
           (ib (logand (ash mw -24) 15))
           (ib2 (ash mw -28))
           (at (+ mode 1))
           (p (bc-bits128 w0 w1 w2 w3 at pb))
           (rot (bc-bits128 w0 w1 w2 w3 (+ at pb) rb))
           (isb (bc-bits128 w0 w1 w2 w3 (+ at pb rb) sb))
           (nend (* 2 ns)))
      (declare (type (unsigned-byte 32) mode mw ns pb rb sb cb ab ib ib2 at p rot isb nend))
      (setq at (+ at pb rb sb))
      (dotimes (c 4)
        (let ((bits (if (< c 3) cb ab)))
          (declare (type (unsigned-byte 32) bits))
          (dotimes (k nend)
            (setf (aref *bc7-e* (+ (* 4 k) c)) (if (/= bits 0) (bc-bits128 w0 w1 w2 w3 at bits) 255))
            (setq at (+ at bits)))))
      (let ((epbit (or (= mode 0) (= mode 3) (= mode 6) (= mode 7)))
            (spbit (= mode 1))
            (cprec cb)
            (aprec ab))
        (declare (type (unsigned-byte 32) cprec aprec))
        (when (or epbit spbit)
          (dotimes (k nend)
            (let ((pbit (bc-bits128 w0 w1 w2 w3 (+ at (if epbit k (ash k -1))) 1)))
              (declare (type (unsigned-byte 32) pbit))
              (dotimes (c 4)
                (when (or (< c 3) (/= ab 0))
                  (setf (aref *bc7-e* (+ (* 4 k) c)) (logior (ash (aref *bc7-e* (+ (* 4 k) c)) 1) pbit))))))
          (setq at (+ at (if epbit nend ns)) cprec (+ cprec 1))
          (when (/= ab 0) (setq aprec (+ aprec 1))))
        (dotimes (k nend)
          (dotimes (c 4)
            (when (or (< c 3) (/= ab 0))
              (setf (aref *bc7-e* (+ (* 4 k) c))
                    (bc-expand8 (aref *bc7-e* (+ (* 4 k) c)) (if (< c 3) cprec aprec))))))
        (let* ((at2 (- (+ at (* 16 ib)) ns))
               (i (+ x (* 4 y)))
               (sub (bc-subset ns p i))
               (i1 (bc-index128 w0 w1 w2 w3 ns p at ib i))
               (i2 (if (/= ib2 0) (bc-index128 w0 w1 w2 w3 1 0 at2 ib2 i) i1))
               (ci (if (/= isb 0) i2 i1))
               (cbits (if (/= isb 0) ib2 ib))
               (ai (if (/= isb 0) i1 i2))
               (abits (if (or (= ib2 0) (/= isb 0)) ib ib2))
               (cw (bc-weight cbits ci))
               (aw (bc-weight abits ai)))
          (declare (type (unsigned-byte 32) at2 i sub i1 i2 ci cbits ai abits cw aw))
          (dotimes (c 4)
            (setf (aref *bc7-px* c)
                  (bc-lerp (aref *bc7-e* (+ (* 8 sub) c)) (aref *bc7-e* (+ (* 8 sub) 4 c)) (if (< c 3) cw aw))))
          (when (/= rot 0)
            (let ((tmp (aref *bc7-px* 3)))
              (declare (type (signed-byte 32) tmp))
              (setf (aref *bc7-px* 3) (aref *bc7-px* (- rot 1))
                    (aref *bc7-px* (- rot 1)) tmp)))
          (logior (logand (aref *bc7-px* 0) 255)
                  (ash (logand (aref *bc7-px* 1) 255) 8)
                  (ash (logand (aref *bc7-px* 2) 255) 16)
                  (ash (logand (aref *bc7-px* 3) 255) 24)))))))

;;; ---- E5B9G9R9 shared-exponent ------------------------------------------------------------------

(defcodec-fn e5b9g9r9-channel-f16 (m e)
  "9-bit mantissa M with 5-bit shared exponent E (bias 15, N=9) -> IEEE 754 binary16 bits ([KHDF13])"
  (declare (type (unsigned-byte 32) m e))
  (if (= m 0)
      0
      (let* ((k (- (integer-length m) 1))     ; 0..8
             (exp (+ (- (the (signed-byte 32) e) 24) k 15))) ; biased fp16 exponent
        (declare (type (signed-byte 32) k exp))
        (cond ((> exp 0)
               ;; normalized fp16: shift M so bit K lands at bit 10
               (logior (ash exp 10) (logand (ash m (- 10 k)) #x3FF)))
              (t
               ;; subnormal fp16: value = M * 2^(e - 24) = (M << (e - 24 + 24)) * 2^-24 = (M << e) * 2^-24
               ;; e is 0..9 here, so (M << e) fits in 10 bits when exp <= 0
               (logand (ash m e) #x3FF))))))

(defcodec-fn e5b9g9r9-texel-words (w)
  "decode 32-bit E5B9G9R9_UFLOAT_PACK32 word W into *BC6-PX* -> 0"
  (declare (type (unsigned-byte 32) w))
  (let ((r (ldb (byte 9 0) w))
        (g (ldb (byte 9 9) w))
        (b (ldb (byte 9 18) w))
        (e (ldb (byte 5 27) w)))
    (declare (type (unsigned-byte 32) r g b e))
    (setf (aref *bc6-px* 0) (e5b9g9r9-channel-f16 r e)
          (aref *bc6-px* 1) (e5b9g9r9-channel-f16 g e)
          (aref *bc6-px* 2) (e5b9g9r9-channel-f16 b e)
          (aref *bc6-px* 3) #x3C00)
    0))

(defun e5b9g9r9-texel (w)
  "32-bit E5B9G9R9_UFLOAT_PACK32 word W -> packed RGBA16F (u64, alpha 1.0)"
  (declare (type (unsigned-byte 32) w))
  (e5b9g9r9-texel-words w)
  (logior (aref *bc6-px* 0) (ash (aref *bc6-px* 1) 16) (ash (aref *bc6-px* 2) 32) (ash (aref *bc6-px* 3) 48)))
