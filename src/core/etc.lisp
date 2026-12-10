;;;; etc.lisp - ETC2 and EAC block decoders in core: exact Khronos DF 1.3 arithmetic for Lisp,
;;;; SPIR-V (src/present/sxcd.lisp -> texdec.lisp), and GRV (texdecg.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;;; References: Khronos Data Format Specification 1.3, §§14.2-14.3 (ETC2, EAC), [KHDF13].
;;; Little-endian 32-bit block words w0..w1 (64-bit block) or w0..w3 (128-bit block) carry big-endian
;;; block bytes b[0..7] (or b[0..15]), so byte-swapping word k gives bits 63..32 in hi and 31..0 in lo.

(declaim (type (simple-array (signed-byte 32) (32)) *etc2-mod*)
         (type (simple-array (unsigned-byte 32) (8)) *etc2-dist*)
         (type (simple-array (signed-byte 32) (128)) *eac-mod*))

(defcodec-table *etc2-mod*
  ;; Table 14.2 intensity modifier sets (small, large, -small, -large for (msb << 1) | lsb = 0..3)
  (make-array 32 :element-type '(signed-byte 32) :initial-contents
              '(  2   8   -2   -8
                  5  17   -5  -17
                  9  29   -9  -29
                 13  42  -13  -42
                 18  60  -18  -60
                 24  80  -24  -80
                 33 106  -33 -106
                 47 183  -47 -183)))

(defcodec-table *etc2-dist*
  (make-array 8 :element-type '(unsigned-byte 32) :initial-contents
              '(3 6 11 16 23 32 41 64)))

(defcodec-table *eac-mod*
  ;; Table 14.3 EAC 16x8 modifier table
  (make-array 128 :element-type '(signed-byte 32) :initial-contents
              '(-3  -6  -9 -15  2  5  8 14
                -3  -7 -10 -13  2  6  9 12
                -2  -5  -8 -13  1  4  7 12
                -2  -4  -6 -13  1  3  5 12
                -3  -6  -8 -12  2  5  7 11
                -3  -7  -9 -11  2  6  8 10
                -4  -7  -8 -11  3  6  7 10
                -3  -5  -8 -11  2  4  7 10
                -2  -6  -8 -10  1  5  7  9
                -2  -5  -8 -10  1  4  7  9
                -2  -4  -8 -10  1  3  7  9
                -2  -5  -7 -10  1  4  6  9
                -3  -4  -7 -10  2  3  6  9
                -1  -2  -3 -10  0  1  2  9
                -4  -6  -8  -9  3  5  7  8
                -3  -5  -7  -9  2  4  6  8)))

(defcodec-fn etc-bswap32 (w)
  "reverse the 4 bytes of little-endian word W to big-endian block order"
  (declare (type (unsigned-byte 32) w))
  (logior (ash (logand w #xFF) 24)
          (ash (logand w #xFF00) 8)
          (logand (ash w -8) #xFF00)
          (ash w -24)))

(defcodec-fn etc-clamp (v lo hi)
  "clamp signed integer V to [LO, HI]"
  (declare (type (signed-byte 32) v lo hi))
  (the (signed-byte 32) (max lo (min hi v))))

(defcodec-fn etc-pack-rgba (r g b a)
  "pack signed RGBA bytes (clamped RGB, A 0 or 255) into R | G<<8 | B<<16 | A<<24"
  (declare (type (signed-byte 32) r g b) (type (unsigned-byte 32) a))
  (logior (etc-clamp r 0 255)
          (ash (etc-clamp g 0 255) 8)
          (ash (etc-clamp b 0 255) 16)
          (ash a 24)))

(defcodec-fn etc-rgb4 (v)
  "extend 4-bit color component V to 8 bits"
  (declare (type (unsigned-byte 32) v))
  (logior (ash v 4) v))

(defcodec-fn etc-rgb5 (v)
  "extend 5-bit color component V to 8 bits"
  (declare (type (unsigned-byte 32) v))
  (logior (ash v 3) (ash v -2)))

(defcodec-fn etc-rgb6 (v)
  "extend 6-bit color component V to 8 bits"
  (declare (type (unsigned-byte 32) v))
  (logior (ash v 2) (ash v -4)))

(defcodec-fn etc-rgb7 (v)
  "extend 7-bit color component V to 8 bits"
  (declare (type (unsigned-byte 32) v))
  (logior (ash v 1) (ash v -6)))

(defcodec-fn etc2-rgb-core (w0 w1 x y punch)
  "texel (X, Y) of 64-bit ETC2 RGB block W0..W1 (PUNCH 0 = opaque RGB, 1 = RGB8A1) -> R|G<<8|B<<16|A<<24"
  (declare (type (unsigned-byte 32) w0 w1 x y punch))
  (let* ((hi (etc-bswap32 w0))
         (lo (etc-bswap32 w1))
         (pidx (+ (ash x 2) y))
         (lsb (logand (ash lo (- pidx)) 1))
         (msb (logand (ash lo (- (+ pidx 16))) 1))
         (idx (logior (ash msb 1) lsb))
         (opaque (ldb (byte 1 1) hi))
         (r0 (ldb (byte 5 27) hi))
         (g0 (ldb (byte 5 19) hi))
         (b0 (ldb (byte 5 11) hi))
         (dr (sext 3 (ldb (byte 3 24) hi)))
         (dg (sext 3 (ldb (byte 3 16) hi)))
         (db (sext 3 (ldb (byte 3 8) hi)))
         (r1 (+ (the (signed-byte 32) r0) dr))
         (g1 (+ (the (signed-byte 32) g0) dg))
         (b1 (+ (the (signed-byte 32) b0) db)))
    (declare (type (unsigned-byte 32) hi lo pidx lsb msb idx opaque r0 g0 b0)
             (type (signed-byte 32) dr dg db r1 g1 b1))
    ;; Individual mode applies only to plain ETC2_RGB (punch=0) when diff bit (hi[1]) is 0
    (when (and (= punch 0) (= opaque 0))
      (let* ((sb (if (= (ldb (byte 1 0) hi) 0) (< x 2) (< y 2)))
             (tbl (if sb (ldb (byte 3 5) hi) (ldb (byte 3 2) hi)))
             (m (aref *etc2-mod* (+ (ash tbl 2) idx)))
             (r (etc-rgb4 (if sb (ldb (byte 4 28) hi) (ldb (byte 4 24) hi))))
             (g (etc-rgb4 (if sb (ldb (byte 4 20) hi) (ldb (byte 4 16) hi))))
             (b (etc-rgb4 (if sb (ldb (byte 4 12) hi) (ldb (byte 4 8) hi)))))
        (declare (type (unsigned-byte 32) tbl r g b) (type (signed-byte 32) m))
        (return-from etc2-rgb-core (etc-pack-rgba (+ r m) (+ g m) (+ b m) 255))))
    ;; T mode (R+dR outside 0..31)
    (when (or (< r1 0) (> r1 31))
      (when (and (= punch 1) (= opaque 0) (= idx 2))
        (return-from etc2-rgb-core 0))
      (let* ((d (the (signed-byte 32)
                     (aref *etc2-dist* (logior (ash (ldb (byte 2 2) hi) 1) (ldb (byte 1 0) hi)))))
             (r1a (etc-rgb4 (logior (ash (ldb (byte 2 27) hi) 2) (ldb (byte 2 24) hi))))
             (g1a (etc-rgb4 (ldb (byte 4 20) hi)))
             (b1a (etc-rgb4 (ldb (byte 4 16) hi)))
             (r1b (etc-rgb4 (ldb (byte 4 12) hi)))
             (g1b (etc-rgb4 (ldb (byte 4 8) hi)))
             (b1b (etc-rgb4 (ldb (byte 4 4) hi))))
        (declare (type (signed-byte 32) d) (type (unsigned-byte 32) r1a g1a b1a r1b g1b b1b))
        (return-from etc2-rgb-core
          (case idx
            (0 (etc-pack-rgba r1a g1a b1a 255))
            (1 (etc-pack-rgba (+ r1b d) (+ g1b d) (+ b1b d) 255))
            (2 (etc-pack-rgba r1b g1b b1b 255))
            (otherwise (etc-pack-rgba (- r1b d) (- g1b d) (- b1b d) 255))))))
    ;; H mode (G+dG outside 0..31)
    (when (or (< g1 0) (> g1 31))
      (when (and (= punch 1) (= opaque 0) (= idx 2))
        (return-from etc2-rgb-core 0))
      (let* ((ra (ldb (byte 4 27) hi))
             (ga (logior (ash (ldb (byte 3 24) hi) 1) (ldb (byte 1 20) hi)))
             (ba (logior (ash (ldb (byte 1 19) hi) 3) (ldb (byte 3 15) hi)))
             (rb (ldb (byte 4 11) hi))
             (gb (ldb (byte 4 7) hi))
             (bb (ldb (byte 4 3) hi))
             (c1a (logior (ash ra 8) (ash ga 4) ba))
             (c1b (logior (ash rb 8) (ash gb 4) bb))
             (dc (if (>= c1a c1b) 1 0))
             (d (the (signed-byte 32)
                     (aref *etc2-dist* (logior (ash (ldb (byte 1 2) hi) 2)
                                               (ash (ldb (byte 1 0) hi) 1)
                                               dc))))
             (r1a (etc-rgb4 ra)) (g1a (etc-rgb4 ga)) (b1a (etc-rgb4 ba))
             (r1b (etc-rgb4 rb)) (g1b (etc-rgb4 gb)) (b1b (etc-rgb4 bb)))
        (declare (type (unsigned-byte 32) ra ga ba rb gb bb c1a c1b dc r1a g1a b1a r1b g1b b1b)
                 (type (signed-byte 32) d))
        (return-from etc2-rgb-core
          (case idx
            (0 (etc-pack-rgba (+ r1a d) (+ g1a d) (+ b1a d) 255))
            (1 (etc-pack-rgba (- r1a d) (- g1a d) (- b1a d) 255))
            (2 (etc-pack-rgba (+ r1b d) (+ g1b d) (+ b1b d) 255))
            (otherwise (etc-pack-rgba (- r1b d) (- g1b d) (- b1b d) 255))))))
    ;; Planar mode (B+dB outside 0..31); ignores opaque bit
    (when (or (< b1 0) (> b1 31))
      (let* ((ro (etc-rgb6 (ldb (byte 6 25) hi)))
             (go (etc-rgb7 (logior (ash (ldb (byte 1 24) hi) 6) (ldb (byte 6 17) hi))))
             (bo (etc-rgb6 (logior (ash (ldb (byte 1 16) hi) 5)
                                   (ash (ldb (byte 2 11) hi) 3)
                                   (ash (ldb (byte 2 8) hi) 1)
                                   (ldb (byte 1 7) hi))))
             (rh (etc-rgb6 (logior (ash (ldb (byte 5 2) hi) 1) (ldb (byte 1 0) hi))))
             (gh (etc-rgb7 (ldb (byte 7 25) lo)))
             (bh (etc-rgb6 (ldb (byte 6 19) lo)))
             (rv (etc-rgb6 (ldb (byte 6 13) lo)))
             (gv (etc-rgb7 (ldb (byte 7 6) lo)))
             (bv (etc-rgb6 (ldb (byte 6 0) lo)))
             (ix (the (signed-byte 32) x))
             (iy (the (signed-byte 32) y))
             (r (ash (+ (* ix (- (the (signed-byte 32) rh) ro))
                        (* iy (- (the (signed-byte 32) rv) ro))
                        (ash ro 2) 2) -2))
             (g (ash (+ (* ix (- (the (signed-byte 32) gh) go))
                        (* iy (- (the (signed-byte 32) gv) go))
                        (ash go 2) 2) -2))
             (b (ash (+ (* ix (- (the (signed-byte 32) bh) bo))
                        (* iy (- (the (signed-byte 32) bv) bo))
                        (ash bo 2) 2) -2)))
        (declare (type (unsigned-byte 32) ro go bo rh gh bh rv gv bv)
                 (type (signed-byte 32) ix iy r g b))
        (return-from etc2-rgb-core (etc-pack-rgba r g b 255))))
    ;; Differential mode
    (when (and (= punch 1) (= opaque 0) (= idx 2))
      (return-from etc2-rgb-core 0))
    (let* ((sb (if (= (ldb (byte 1 0) hi) 0) (< x 2) (< y 2)))
           (tbl (if sb (ldb (byte 3 5) hi) (ldb (byte 3 2) hi)))
           (m (if (and (= punch 1) (= opaque 0) (= idx 0))
                  0
                  (aref *etc2-mod* (+ (ash tbl 2) idx))))
           (r (etc-rgb5 (if sb r0 (the (unsigned-byte 32) r1))))
           (g (etc-rgb5 (if sb g0 (the (unsigned-byte 32) g1))))
           (b (etc-rgb5 (if sb b0 (the (unsigned-byte 32) b1)))))
      (declare (type (unsigned-byte 32) tbl r g b) (type (signed-byte 32) m))
      (etc-pack-rgba (+ r m) (+ g m) (+ b m) 255))))

(defcodec-fn etc2-rgb-texel (w0 w1 x y)
  "texel (X, Y) of ETC2 RGB8 block W0..W1 -> R | G<<8 | B<<16 | 0xFF<<24"
  (declare (type (unsigned-byte 32) w0 w1 x y))
  (etc2-rgb-core w0 w1 x y 0))

(defcodec-fn etc2-rgb-a1-texel (w0 w1 x y)
  "texel (X, Y) of ETC2 RGB8A1 block W0..W1 -> R | G<<8 | B<<16 | A<<24"
  (declare (type (unsigned-byte 32) w0 w1 x y))
  (etc2-rgb-core w0 w1 x y 1))

(defcodec-fn eac-sample (w0 w1 x y)
  "extract (BASE << 16) | (MULT << 8) | ((MOD + 16) & 31) for EAC texel (X, Y) of W0..W1"
  (declare (type (unsigned-byte 32) w0 w1 x y))
  (let* ((hi (etc-bswap32 w0))
         (lo (etc-bswap32 w1))
         (pidx (+ (ash x 2) y))
         (pos (- 45 (* 3 pidx)))
         (idx (cond ((>= pos 32) (ldb (byte 3 (- pos 32)) hi))
                    ((= pos 30) (logior (ash (logand hi 1) 2) (ldb (byte 2 30) lo)))
                    (t (ldb (byte 3 pos) lo))))
         (base (ldb (byte 8 24) hi))
         (mult (ldb (byte 4 20) hi))
         (tbl (ldb (byte 4 16) hi))
         (m (aref *eac-mod* (+ (ash tbl 3) idx))))
    (declare (type (unsigned-byte 32) hi lo pidx pos idx base mult tbl) (type (signed-byte 32) m))
    (logior (ash base 16) (ash mult 8) (the (unsigned-byte 32) (+ m 16)))))

(defcodec-fn etc2-rgba-texel (w0 w1 w2 w3 x y)
  "texel (X, Y) of ETC2 EAC RGBA8 block W0..W3 (alpha in W0..W1, RGB in W2..W3) -> R|G<<8|B<<16|A<<24"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y))
  (let* ((es (eac-sample w0 w1 x y))
         (base (the (signed-byte 32) (ldb (byte 8 16) es)))
         (mult (the (signed-byte 32) (ldb (byte 4 8) es)))
         (m (- (the (signed-byte 32) (logand es 31)) 16))
         (a (etc-clamp (+ base (* m mult)) 0 255))
         (rgb (etc2-rgb-core w2 w3 x y 0)))
    (declare (type (unsigned-byte 32) es rgb) (type (signed-byte 32) base mult m a))
    (logior (logand rgb #x00FFFFFF) (ash (the (unsigned-byte 32) a) 24))))

(defcodec-fn eac-r11-unorm-texel (w0 w1 x y)
  "texel (X, Y) of EAC R11 UNORM block W0..W1 -> 16-bit UNORM"
  (declare (type (unsigned-byte 32) w0 w1 x y))
  (let* ((es (eac-sample w0 w1 x y))
         (base (the (signed-byte 32) (ldb (byte 8 16) es)))
         (mult (the (signed-byte 32) (ldb (byte 4 8) es)))
         (m (- (the (signed-byte 32) (logand es 31)) 16))
         (delta (if (= mult 0) m (* m mult 8)))
         (v11 (the (unsigned-byte 32) (etc-clamp (+ (* base 8) 4 delta) 0 2047))))
    (declare (type (unsigned-byte 32) es v11) (type (signed-byte 32) base mult m delta))
    (logior (ash v11 5) (ash v11 -6))))

(defcodec-fn eac-r11-snorm-texel (w0 w1 x y)
  "texel (X, Y) of EAC R11 SNORM block W0..W1 -> 16-bit SNORM (two's complement u16)"
  (declare (type (unsigned-byte 32) w0 w1 x y))
  (let* ((es (eac-sample w0 w1 x y))
         (sbase (max -127 (sext 8 (ldb (byte 8 16) es))))
         (mult (the (signed-byte 32) (ldb (byte 4 8) es)))
         (m (- (the (signed-byte 32) (logand es 31)) 16))
         (delta (if (= mult 0) m (* m mult 8)))
         (v11 (etc-clamp (+ (* sbase 8) delta) -1023 1023))
         (neg (< v11 0))
         (mag (the (unsigned-byte 32) (if neg (- v11) v11)))
         (u16 (logior (ash mag 5) (ash mag -5))))
    (declare (type (unsigned-byte 32) es mag u16) (type (signed-byte 32) sbase mult m delta v11))
    (ldb (byte 16 0) (if neg (- (the (signed-byte 32) u16)) (the (signed-byte 32) u16)))))

(defcodec-fn eac-rg11-unorm-texel (w0 w1 w2 w3 x y)
  "texel (X, Y) of EAC RG11 UNORM block W0..W3 -> R16 | G16 << 16"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y))
  (logior (eac-r11-unorm-texel w0 w1 x y) (ash (eac-r11-unorm-texel w2 w3 x y) 16)))

(defcodec-fn eac-rg11-snorm-texel (w0 w1 w2 w3 x y)
  "texel (X, Y) of EAC RG11 SNORM block W0..W3 -> R16 | G16 << 16 (two's complement)"
  (declare (type (unsigned-byte 32) w0 w1 w2 w3 x y))
  (logior (eac-r11-snorm-texel w0 w1 x y) (ash (eac-r11-snorm-texel w2 w3 x y) 16)))
