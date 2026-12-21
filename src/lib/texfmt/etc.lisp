;;;; etc.lisp - ETC2 and EAC block decoders in core: exact Khronos DF 1.3 arithmetic for Lisp,
;;;; SPIR-V (src/present/sxcd.lisp -> texdec.lisp), GRV (texdecg.lisp), and hoisted 4x4 block decode.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(etc2-rgb-decode-block etc2-rgba-decode-block
            eac-r11-unorm-decode-block eac-r11-snorm-decode-block
            eac-rg11-unorm-decode-block eac-rg11-snorm-decode-block)))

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
  (logior (the (unsigned-byte 32) (etc-clamp r 0 255))
          (ash (the (unsigned-byte 32) (etc-clamp g 0 255)) 8)
          (ash (the (unsigned-byte 32) (etc-clamp b 0 255)) 16)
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
         (opaque (ldb (byte 1 1) hi)))
    (declare (type (unsigned-byte 32) hi lo opaque))
    ;; Fast path: Individual mode (ETC1 / ETC2_RGB with diff=0) skips differential overflow math.
    (when (and (= punch 0) (= opaque 0))
      (let* ((pidx (+ (ash x 2) y))
             (idx (logior (logand (ash lo (- (+ pidx 15))) 2)
                          (logand (ash lo (- pidx)) 1)))
             (sb (if (= (logand hi 1) 0) (< x 2) (< y 2)))
             (tbl (if sb (ldb (byte 3 5) hi) (ldb (byte 3 2) hi)))
             (m (aref *etc2-mod* (+ (ash tbl 2) idx)))
             (r (etc-rgb4 (if sb (ldb (byte 4 28) hi) (ldb (byte 4 24) hi))))
             (g (etc-rgb4 (if sb (ldb (byte 4 20) hi) (ldb (byte 4 16) hi))))
             (b (etc-rgb4 (if sb (ldb (byte 4 12) hi) (ldb (byte 4 8) hi)))))
        (declare (type (unsigned-byte 32) pidx idx tbl r g b) (type (signed-byte 32) m))
        (return-from etc2-rgb-core (etc-pack-rgba (+ r m) (+ g m) (+ b m) 255))))
    (let* ((r0 (ldb (byte 5 27) hi))
           (g0 (ldb (byte 5 19) hi))
           (b0 (ldb (byte 5 11) hi))
           (r1 (+ (the (signed-byte 32) r0) (sext 3 (ldb (byte 3 24) hi))))
           (g1 (+ (the (signed-byte 32) g0) (sext 3 (ldb (byte 3 16) hi))))
           (b1 (+ (the (signed-byte 32) b0) (sext 3 (ldb (byte 3 8) hi)))))
      (declare (type (unsigned-byte 32) r0 g0 b0) (type (signed-byte 32) r1 g1 b1))
      ;; Planar mode check after T/H: T (R+dR outside 0..31), H (G+dG outside 0..31), Planar (B+dB outside 0..31).
      ;; (ash v -5) is 0 iff 0 <= v <= 31 (single shift+compare instead of two signed branches).
      (when (/= (ash r1 -5) 0)
        ;; T mode
        (let* ((pidx (+ (ash x 2) y))
               (idx (logior (logand (ash lo (- (+ pidx 15))) 2)
                            (logand (ash lo (- pidx)) 1))))
          (declare (type (unsigned-byte 32) pidx idx))
          (when (and (= punch 1) (= opaque 0) (= idx 2))
            (return-from etc2-rgb-core 0))
          (let* ((d (the (signed-byte 32)
                         (aref *etc2-dist* (logior (ash (ldb (byte 2 2) hi) 1) (logand hi 1)))))
                 (r1a (etc-rgb4 (logior (ash (ldb (byte 2 27) hi) 2) (ldb (byte 2 24) hi))))
                 (g1a (etc-rgb4 (ldb (byte 4 20) hi)))
                 (b1a (etc-rgb4 (ldb (byte 4 16) hi)))
                 (r1b (etc-rgb4 (ldb (byte 4 12) hi)))
                 (g1b (etc-rgb4 (ldb (byte 4 8) hi)))
                 (b1b (etc-rgb4 (ldb (byte 4 4) hi)))
                 (is0 (= idx 0))
                 (br (the (signed-byte 32) (if is0 r1a r1b)))
                 (bg (the (signed-byte 32) (if is0 g1a g1b)))
                 (bb (the (signed-byte 32) (if is0 b1a b1b)))
                 (dd (if (= idx 1) d (if (= idx 3) (- d) 0))))
            (declare (type (signed-byte 32) d br bg bb dd)
                     (type (unsigned-byte 32) r1a g1a b1a r1b g1b b1b))
            (return-from etc2-rgb-core (etc-pack-rgba (+ br dd) (+ bg dd) (+ bb dd) 255)))))
      (when (/= (ash g1 -5) 0)
        ;; H mode
        (let* ((pidx (+ (ash x 2) y))
               (idx (logior (logand (ash lo (- (+ pidx 15))) 2)
                            (logand (ash lo (- pidx)) 1))))
          (declare (type (unsigned-byte 32) pidx idx))
          (when (and (= punch 1) (= opaque 0) (= idx 2))
            (return-from etc2-rgb-core 0))
          (let* ((ra (ldb (byte 4 27) hi))
                 (ga (logior (ash (ldb (byte 3 24) hi) 1) (ldb (byte 1 20) hi)))
                 (ba (logior (ash (ldb (byte 1 19) hi) 3) (ldb (byte 3 15) hi)))
                 (rb (ldb (byte 4 11) hi))
                 (gb (ldb (byte 4 7) hi))
                 (bb-n (ldb (byte 4 3) hi))
                 (c1a (logior (ash ra 8) (ash ga 4) ba))
                 (c1b (logior (ash rb 8) (ash gb 4) bb-n))
                 (dc (if (>= c1a c1b) 1 0))
                 (d (the (signed-byte 32)
                         (aref *etc2-dist* (logior (ash (ldb (byte 1 2) hi) 2)
                                                   (ash (logand hi 1) 1)
                                                   dc))))
                 (use-a (< idx 2))
                 (br (the (signed-byte 32) (etc-rgb4 (if use-a ra rb))))
                 (bg (the (signed-byte 32) (etc-rgb4 (if use-a ga gb))))
                 (bb (the (signed-byte 32) (etc-rgb4 (if use-a ba bb-n))))
                 (dd (if (= (logand idx 1) 0) d (- d))))
            (declare (type (unsigned-byte 32) ra ga ba rb gb bb-n c1a c1b dc)
                     (type (signed-byte 32) d br bg bb dd))
            (return-from etc2-rgb-core (etc-pack-rgba (+ br dd) (+ bg dd) (+ bb dd) 255)))))
      (when (/= (ash b1 -5) 0)
        ;; Planar mode (ignores opaque bit and pixel index bits)
        (let* ((ro (etc-rgb6 (ldb (byte 6 25) hi)))
               (go (etc-rgb7 (logior (ash (ldb (byte 1 24) hi) 6) (ldb (byte 6 17) hi))))
               (bo (etc-rgb6 (logior (ash (ldb (byte 1 16) hi) 5)
                                     (ash (ldb (byte 2 11) hi) 3)
                                     (ash (ldb (byte 2 8) hi) 1)
                                     (ldb (byte 1 7) hi))))
               (rh (etc-rgb6 (logior (ash (ldb (byte 5 2) hi) 1) (logand hi 1))))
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
      (let* ((pidx (+ (ash x 2) y))
             (idx (logior (logand (ash lo (- (+ pidx 15))) 2)
                          (logand (ash lo (- pidx)) 1))))
        (declare (type (unsigned-byte 32) pidx idx))
        (when (and (= punch 1) (= opaque 0) (= idx 2))
          (return-from etc2-rgb-core 0))
        (let* ((sb (if (= (logand hi 1) 0) (< x 2) (< y 2)))
               (tbl (if sb (ldb (byte 3 5) hi) (ldb (byte 3 2) hi)))
               (m (if (and (= punch 1) (= opaque 0) (= idx 0))
                      0
                      (aref *etc2-mod* (+ (ash tbl 2) idx))))
               (r (etc-rgb5 (if sb r0 (the (unsigned-byte 32) r1))))
               (g (etc-rgb5 (if sb g0 (the (unsigned-byte 32) g1))))
               (b (etc-rgb5 (if sb b0 (the (unsigned-byte 32) b1)))))
          (declare (type (unsigned-byte 32) tbl r g b) (type (signed-byte 32) m))
          (etc-pack-rgba (+ r m) (+ g m) (+ b m) 255))))))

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

;;; ---- Hoisted 4x4 full-block decoders (zero per-pixel mode dispatch, 64-bit stores) ----
;;; Each decoder hoists byte-swapping, mode selection, palette construction, and bit-shift
;;; offsets outside the 16-pixel grid and writes packed LE texels directly to guest DST
;;; with byte row stride STRIDE (8x 64-bit stores for 32-bit RGBA/RG11, 4x for 16-bit R11).

(defmacro etc-idx-at (lo pidx)
  "2-bit ETC2 pixel selector for compile-time pixel index PIDX = 4*x + y."
  (let ((msb-shift (- (+ pidx 15)))
        (lsb-shift (- pidx)))
    `(logior (logand (ash ,lo ,msb-shift) 2)
             ,(if (= lsb-shift 0)
                  `(logand ,lo 1)
                  `(logand (ash ,lo ,lsb-shift) 1)))))

(defmacro eac-idx-at (hi lo pidx)
  "3-bit EAC pixel selector for compile-time pixel index PIDX = 4*x + y."
  (let ((pos (- 45 (* 3 pidx))))
    (cond ((>= pos 32)
           (let ((s (- 32 pos)))
             (if (= s 0) `(logand ,hi 7) `(logand (ash ,hi ,s) 7))))
          ((= pos 30)
           `(logior (ash (logand ,hi 1) 2) (ash ,lo -30)))
          ((= pos 0)
           `(logand ,lo 7))
          (t
           `(logand (ash ,lo ,(- pos)) 7)))))

(defmacro etc-sel4 (p0 p1 p2 p3 idx)
  "Branchless 4-way register select on 2-bit index IDX."
  (let ((iv (gensym "I")))
    `(let ((,iv ,idx))
       (declare (type u32 ,iv))
       (if (= (logand ,iv 2) 0)
           (if (= (logand ,iv 1) 0) ,p0 ,p1)
           (if (= (logand ,iv 1) 0) ,p2 ,p3)))))

(defmacro etc-store-row64 (ea p0 p1 p2 p3)
  "Write 4 packed LE u32 pixels (row y) as two 64-bit stores at EA."
  `(progn
     (mem-write 64 ,ea (logior (the u64 ,p0) (ash (the u64 ,p1) 32)) :le)
     (mem-write 64 (wrap 64 (+ ,ea 8)) (logior (the u64 ,p2) (ash (the u64 ,p3) 32)) :le)))

(defmacro etc-store-row16x4 (ea v0 v1 v2 v3)
  "Write 4 packed LE u16 pixels (row y) as one 64-bit store at EA."
  `(mem-write 64 ,ea
              (logior (the u64 ,v0)
                      (ash (the u64 ,v1) 16)
                      (ash (the u64 ,v2) 32)
                      (ash (the u64 ,v3) 48))
              :le))

(defmacro etc-emit-4x4-pal1 (dst stride lo p0 p1 p2 p3)
  "Emit all 16 pixels from a single 4-entry palette (T / H modes)."
  `(let ((e0 ,dst)
         (e1 (wrap 64 (+ ,dst ,stride)))
         (e2 (wrap 64 (+ ,dst (ash ,stride 1))))
         (e3 (wrap 64 (+ ,dst (+ (ash ,stride 1) ,stride)))))
     (declare (type u64 e0 e1 e2 e3))
     (etc-store-row64 e0
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 0))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 4))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 8))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 12)))
     (etc-store-row64 e1
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 1))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 5))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 9))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 13)))
     (etc-store-row64 e2
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 2))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 6))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 10))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 14)))
     (etc-store-row64 e3
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 3))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 7))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 11))
                      (etc-sel4 ,p0 ,p1 ,p2 ,p3 (etc-idx-at ,lo 15)))))

(defmacro etc-emit-4x4-pal2 (dst stride hi lo a0 a1 a2 a3 b0 b1 b2 b3)
  "Emit all 16 pixels from subblock 0/1 palettes (Individual / Differential modes) with flip hoisted."
  `(let ((e0 ,dst)
         (e1 (wrap 64 (+ ,dst ,stride)))
         (e2 (wrap 64 (+ ,dst (ash ,stride 1))))
         (e3 (wrap 64 (+ ,dst (+ (ash ,stride 1) ,stride)))))
     (declare (type u64 e0 e1 e2 e3))
     (if (= (logand ,hi 1) 0)
         (progn
           ;; flip=0: x=0,1 use subblock A; x=2,3 use subblock B
           (etc-store-row64 e0
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 0))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 4))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 8))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 12)))
           (etc-store-row64 e1
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 1))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 5))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 9))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 13)))
           (etc-store-row64 e2
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 2))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 6))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 10))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 14)))
           (etc-store-row64 e3
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 3))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 7))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 11))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 15))))
         (progn
           ;; flip=1: y=0,1 use subblock A; y=2,3 use subblock B
           (etc-store-row64 e0
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 0))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 4))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 8))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 12)))
           (etc-store-row64 e1
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 1))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 5))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 9))
                            (etc-sel4 ,a0 ,a1 ,a2 ,a3 (etc-idx-at ,lo 13)))
           (etc-store-row64 e2
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 2))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 6))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 10))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 14)))
           (etc-store-row64 e3
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 3))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 7))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 11))
                            (etc-sel4 ,b0 ,b1 ,b2 ,b3 (etc-idx-at ,lo 15)))))))

(defun etc2-rgb-decode-block (w0 w1 punch dst stride)
  "Decode an entire 4x4 ETC1/ETC2 RGB (PUNCH=0) or RGB8A1 (PUNCH=1) block into guest DST (LE RGBA8)."
  (declare (type u32 w0 w1 punch stride) (type u64 dst))
  (let* ((hi (etc-bswap32 w0))
         (lo (etc-bswap32 w1))
         (opaque (ldb (byte 1 1) hi)))
    (declare (type u32 hi lo opaque))
    ;; Individual mode
    (when (and (= punch 0) (= opaque 0))
      (let* ((ra (the s32 (etc-rgb4 (ldb (byte 4 28) hi))))
             (ga (the s32 (etc-rgb4 (ldb (byte 4 20) hi))))
             (ba (the s32 (etc-rgb4 (ldb (byte 4 12) hi))))
             (rb (the s32 (etc-rgb4 (ldb (byte 4 24) hi))))
             (gb (the s32 (etc-rgb4 (ldb (byte 4 16) hi))))
             (bb (the s32 (etc-rgb4 (ldb (byte 4 8) hi))))
             (ta (ash (ldb (byte 3 5) hi) 2))
             (tb (ash (ldb (byte 3 2) hi) 2))
             (ma0 (aref *etc2-mod* ta)) (ma1 (aref *etc2-mod* (+ ta 1)))
             (ma2 (aref *etc2-mod* (+ ta 2))) (ma3 (aref *etc2-mod* (+ ta 3)))
             (mb0 (aref *etc2-mod* tb)) (mb1 (aref *etc2-mod* (+ tb 1)))
             (mb2 (aref *etc2-mod* (+ tb 2))) (mb3 (aref *etc2-mod* (+ tb 3)))
             (a0 (etc-pack-rgba (+ ra ma0) (+ ga ma0) (+ ba ma0) 255))
             (a1 (etc-pack-rgba (+ ra ma1) (+ ga ma1) (+ ba ma1) 255))
             (a2 (etc-pack-rgba (+ ra ma2) (+ ga ma2) (+ ba ma2) 255))
             (a3 (etc-pack-rgba (+ ra ma3) (+ ga ma3) (+ ba ma3) 255))
             (b0 (etc-pack-rgba (+ rb mb0) (+ gb mb0) (+ bb mb0) 255))
             (b1 (etc-pack-rgba (+ rb mb1) (+ gb mb1) (+ bb mb1) 255))
             (b2 (etc-pack-rgba (+ rb mb2) (+ gb mb2) (+ bb mb2) 255))
             (b3 (etc-pack-rgba (+ rb mb3) (+ gb mb3) (+ bb mb3) 255)))
        (declare (type s32 ra ga ba rb gb bb ma0 ma1 ma2 ma3 mb0 mb1 mb2 mb3)
                 (type u32 ta tb a0 a1 a2 a3 b0 b1 b2 b3))
        (etc-emit-4x4-pal2 dst stride hi lo a0 a1 a2 a3 b0 b1 b2 b3)
        (return-from etc2-rgb-decode-block nil)))
    (let* ((r0 (ldb (byte 5 27) hi))
           (g0 (ldb (byte 5 19) hi))
           (b0 (ldb (byte 5 11) hi))
           (r1 (+ (the s32 r0) (sext 3 (ldb (byte 3 24) hi))))
           (g1 (+ (the s32 g0) (sext 3 (ldb (byte 3 16) hi))))
           (b1 (+ (the s32 b0) (sext 3 (ldb (byte 3 8) hi)))))
      (declare (type u32 r0 g0 b0) (type s32 r1 g1 b1))
      ;; T mode
      (when (/= (ash r1 -5) 0)
        (let* ((d (the s32 (aref *etc2-dist* (logior (ash (ldb (byte 2 2) hi) 1) (logand hi 1)))))
               (r1a (the s32 (etc-rgb4 (logior (ash (ldb (byte 2 27) hi) 2) (ldb (byte 2 24) hi)))))
               (g1a (the s32 (etc-rgb4 (ldb (byte 4 20) hi))))
               (b1a (the s32 (etc-rgb4 (ldb (byte 4 16) hi))))
               (r1b (the s32 (etc-rgb4 (ldb (byte 4 12) hi))))
               (g1b (the s32 (etc-rgb4 (ldb (byte 4 8) hi))))
               (b1b (the s32 (etc-rgb4 (ldb (byte 4 4) hi))))
               (p0 (etc-pack-rgba r1a g1a b1a 255))
               (p1 (etc-pack-rgba (+ r1b d) (+ g1b d) (+ b1b d) 255))
               (p2 (if (and (= punch 1) (= opaque 0)) 0 (etc-pack-rgba r1b g1b b1b 255)))
               (p3 (etc-pack-rgba (- r1b d) (- g1b d) (- b1b d) 255)))
          (declare (type s32 d r1a g1a b1a r1b g1b b1b) (type u32 p0 p1 p2 p3))
          (etc-emit-4x4-pal1 dst stride lo p0 p1 p2 p3)
          (return-from etc2-rgb-decode-block nil)))
      ;; H mode
      (when (/= (ash g1 -5) 0)
        (let* ((ra (ldb (byte 4 27) hi))
               (ga (logior (ash (ldb (byte 3 24) hi) 1) (ldb (byte 1 20) hi)))
               (ba (logior (ash (ldb (byte 1 19) hi) 3) (ldb (byte 3 15) hi)))
               (rb (ldb (byte 4 11) hi))
               (gb (ldb (byte 4 7) hi))
               (bb (ldb (byte 4 3) hi))
               (c1a (logior (ash ra 8) (ash ga 4) ba))
               (c1b (logior (ash rb 8) (ash gb 4) bb))
               (dc (if (>= c1a c1b) 1 0))
               (d (the s32 (aref *etc2-dist* (logior (ash (ldb (byte 1 2) hi) 2)
                                                     (ash (logand hi 1) 1) dc))))
               (r1a (the s32 (etc-rgb4 ra))) (g1a (the s32 (etc-rgb4 ga))) (b1a (the s32 (etc-rgb4 ba)))
               (r1b (the s32 (etc-rgb4 rb))) (g1b (the s32 (etc-rgb4 gb))) (b1b (the s32 (etc-rgb4 bb)))
               (p0 (etc-pack-rgba (+ r1a d) (+ g1a d) (+ b1a d) 255))
               (p1 (etc-pack-rgba (- r1a d) (- g1a d) (- b1a d) 255))
               (p2 (if (and (= punch 1) (= opaque 0)) 0 (etc-pack-rgba (+ r1b d) (+ g1b d) (+ b1b d) 255)))
               (p3 (etc-pack-rgba (- r1b d) (- g1b d) (- b1b d) 255)))
          (declare (type u32 ra ga ba rb gb bb c1a c1b dc p0 p1 p2 p3)
                   (type s32 d r1a g1a b1a r1b g1b b1b))
          (etc-emit-4x4-pal1 dst stride lo p0 p1 p2 p3)
          (return-from etc2-rgb-decode-block nil)))
      ;; Planar mode: incremental row/col additions, zero multiplies per pixel
      (when (/= (ash b1 -5) 0)
        (let* ((ro (the s32 (etc-rgb6 (ldb (byte 6 25) hi))))
               (go (the s32 (etc-rgb7 (logior (ash (ldb (byte 1 24) hi) 6) (ldb (byte 6 17) hi)))))
               (bo (the s32 (etc-rgb6 (logior (ash (ldb (byte 1 16) hi) 5)
                                              (ash (ldb (byte 2 11) hi) 3)
                                              (ash (ldb (byte 2 8) hi) 1)
                                              (ldb (byte 1 7) hi)))))
               (drx (- (the s32 (etc-rgb6 (logior (ash (ldb (byte 5 2) hi) 1) (logand hi 1)))) ro))
               (dgx (- (the s32 (etc-rgb7 (ldb (byte 7 25) lo))) go))
               (dbx (- (the s32 (etc-rgb6 (ldb (byte 6 19) lo))) bo))
               (dry (- (the s32 (etc-rgb6 (ldb (byte 6 13) lo))) ro))
               (dgy (- (the s32 (etc-rgb7 (ldb (byte 7 6) lo))) go))
               (dby (- (the s32 (etc-rgb6 (ldb (byte 6 0) lo))) bo))
               (rr (+ (ash ro 2) 2))
               (gg (+ (ash go 2) 2))
               (bb (+ (ash bo 2) 2))
               (ea dst))
          (declare (type s32 ro go bo drx dgx dbx dry dgy dby rr gg bb) (type u64 ea))
          (dotimes (y 4)
            (let* ((r0p rr) (g0p gg) (b0p bb)
                   (r1p (+ r0p drx)) (g1p (+ g0p dgx)) (b1p (+ b0p dbx))
                   (r2p (+ r1p drx)) (g2p (+ g1p dgx)) (b2p (+ b1p dbx))
                   (r3p (+ r2p drx)) (g3p (+ g2p dgx)) (b3p (+ b2p dbx)))
              (declare (type s32 r0p g0p b0p r1p g1p b1p r2p g2p b2p r3p g3p b3p))
              (etc-store-row64 ea
                               (etc-pack-rgba (ash r0p -2) (ash g0p -2) (ash b0p -2) 255)
                               (etc-pack-rgba (ash r1p -2) (ash g1p -2) (ash b1p -2) 255)
                               (etc-pack-rgba (ash r2p -2) (ash g2p -2) (ash b2p -2) 255)
                               (etc-pack-rgba (ash r3p -2) (ash g3p -2) (ash b3p -2) 255))
              (setq rr (+ rr dry) gg (+ gg dgy) bb (+ bb dby)
                    ea (wrap 64 (+ ea stride)))))
          (return-from etc2-rgb-decode-block nil)))
      ;; Differential mode
      (let* ((ra (the s32 (etc-rgb5 r0)))
             (ga (the s32 (etc-rgb5 g0)))
             (ba (the s32 (etc-rgb5 b0)))
             (rb (the s32 (etc-rgb5 (the u32 r1))))
             (gb (the s32 (etc-rgb5 (the u32 g1))))
             (bb (the s32 (etc-rgb5 (the u32 b1))))
             (ta (ash (ldb (byte 3 5) hi) 2))
             (tb (ash (ldb (byte 3 2) hi) 2))
             (pt (and (= punch 1) (= opaque 0)))
             (ma0 (if pt 0 (aref *etc2-mod* ta)))
             (ma1 (aref *etc2-mod* (+ ta 1)))
             (ma2 (aref *etc2-mod* (+ ta 2)))
             (ma3 (aref *etc2-mod* (+ ta 3)))
             (mb0 (if pt 0 (aref *etc2-mod* tb)))
             (mb1 (aref *etc2-mod* (+ tb 1)))
             (mb2 (aref *etc2-mod* (+ tb 2)))
             (mb3 (aref *etc2-mod* (+ tb 3)))
             (a0 (etc-pack-rgba (+ ra ma0) (+ ga ma0) (+ ba ma0) 255))
             (a1 (etc-pack-rgba (+ ra ma1) (+ ga ma1) (+ ba ma1) 255))
             (a2 (if pt 0 (etc-pack-rgba (+ ra ma2) (+ ga ma2) (+ ba ma2) 255)))
             (a3 (etc-pack-rgba (+ ra ma3) (+ ga ma3) (+ ba ma3) 255))
             (b0 (etc-pack-rgba (+ rb mb0) (+ gb mb0) (+ bb mb0) 255))
             (b1 (etc-pack-rgba (+ rb mb1) (+ gb mb1) (+ bb mb1) 255))
             (b2 (if pt 0 (etc-pack-rgba (+ rb mb2) (+ gb mb2) (+ bb mb2) 255)))
             (b3 (etc-pack-rgba (+ rb mb3) (+ gb mb3) (+ bb mb3) 255)))
        (declare (type s32 ra ga ba rb gb bb ma0 ma1 ma2 ma3 mb0 mb1 mb2 mb3)
                 (type u32 ta tb a0 a1 a2 a3 b0 b1 b2 b3))
        (etc-emit-4x4-pal2 dst stride hi lo a0 a1 a2 a3 b0 b1 b2 b3)
        nil))))

;; Scratch 8-entry palettes for hoisted 4x4 EAC block decode (32 bytes = half a cache line,
;; turning every 3-bit pixel selector into one indexed L1 load instead of a 7-branch tree).
(declaim (type (simple-array u32 (8)) *eac-blk-pal0* *eac-blk-pal1*))
(defparameter *eac-blk-pal0* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *eac-blk-pal1* (make-array 8 :element-type 'u32 :initial-element 0))

(defmacro etc-patch-alpha-pair (ea a-lo a-hi)
  "Merge two pre-shifted alpha bytes into a pair of LE u32 RGBA pixels at guest EA."
  (let ((qv (gensym "Q")))
    `(let ((,qv (logand (mem-read 64 ,ea :le) #x00FFFFFF00FFFFFF)))
       (declare (type u64 ,qv))
       (mem-write 64 ,ea (logior ,qv (the u64 ,a-lo) (ash (the u64 ,a-hi) 32)) :le))))

(defun etc2-rgba-decode-block (a0 a1 w0 w1 dst stride)
  "Decode an entire 4x4 ETC2 EAC RGBA8 block (alpha A0..A1, RGB W0..W1) into guest DST (LE RGBA8)."
  (declare (type u32 a0 a1 w0 w1 stride) (type u64 dst))
  (etc2-rgb-decode-block w0 w1 0 dst stride)
  (let* ((hi (etc-bswap32 a0))
         (lo (etc-bswap32 a1))
         (base (the s32 (ldb (byte 8 24) hi)))
         (mult (the s32 (ldb (byte 4 20) hi)))
         (tbase (ash (ldb (byte 4 16) hi) 3))
         (e0 dst)
         (e1 (wrap 64 (+ dst stride)))
         (e2 (wrap 64 (+ dst (ash stride 1))))
         (e3 (wrap 64 (+ dst (+ (ash stride 1) stride)))))
    (declare (type u32 hi lo tbase) (type s32 base mult) (type u64 e0 e1 e2 e3))
    (dotimes (k 8)
      (let ((a (+ base (* (aref *eac-mod* (+ tbase k)) mult))))
        (declare (type s32 a))
        (setf (aref *eac-blk-pal0* k)
              (ash (the u32 (max 0 (min 255 a))) 24))))
    (etc-patch-alpha-pair e0
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 0))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 4)))
    (etc-patch-alpha-pair (wrap 64 (+ e0 8))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 8))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 12)))
    (etc-patch-alpha-pair e1
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 1))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 5)))
    (etc-patch-alpha-pair (wrap 64 (+ e1 8))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 9))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 13)))
    (etc-patch-alpha-pair e2
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 2))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 6)))
    (etc-patch-alpha-pair (wrap 64 (+ e2 8))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 10))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 14)))
    (etc-patch-alpha-pair e3
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 3))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 7)))
    (etc-patch-alpha-pair (wrap 64 (+ e3 8))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 11))
                          (aref *eac-blk-pal0* (eac-idx-at hi lo 15))))
  nil)

(defmacro eac-r11-unorm-entry-expr (base8-4 scale m)
  "Inline 16-bit EAC R11 UNORM palette entry from BASE*8+4, SCALE, and M."
  (let ((s (gensym "S")) (v11 (gensym "V11")))
    `(let* ((,s (+ ,base8-4 (* ,m ,scale)))
            (,v11 (the u32 (max 0 (min 2047 ,s)))))
       (declare (type s32 ,s) (type u32 ,v11))
       (logior (ash ,v11 5) (ash ,v11 -6)))))

(defmacro eac-r11-snorm-entry-expr (sbase8 scale m)
  "Inline 16-bit EAC R11 SNORM palette entry (two's complement u16) from SBASE*8, SCALE, and M."
  (let ((s (gensym "S")) (v11 (gensym "V11")) (neg (gensym "NEG")) (mag (gensym "MAG")) (u16 (gensym "U16")))
    `(let* ((,s (+ ,sbase8 (* ,m ,scale)))
            (,v11 (max -1023 (min 1023 ,s)))
            (,neg (< ,v11 0))
            (,mag (the u32 (if ,neg (- ,v11) ,v11)))
            (,u16 (logior (ash ,mag 5) (ash ,mag -5))))
       (declare (type s32 ,s ,v11) (type u32 ,mag ,u16))
       (ldb (byte 16 0) (if ,neg (- (the s32 ,u16)) (the s32 ,u16))))))

(defmacro etc-emit-r11-pal (dst stride hi lo pal)
  "Emit all 16 packed LE u16 texels from 8-entry palette PAL."
  `(progn
     (etc-store-row16x4 ,dst
                        (aref ,pal (eac-idx-at ,hi ,lo 0))
                        (aref ,pal (eac-idx-at ,hi ,lo 4))
                        (aref ,pal (eac-idx-at ,hi ,lo 8))
                        (aref ,pal (eac-idx-at ,hi ,lo 12)))
     (etc-store-row16x4 (wrap 64 (+ ,dst ,stride))
                        (aref ,pal (eac-idx-at ,hi ,lo 1))
                        (aref ,pal (eac-idx-at ,hi ,lo 5))
                        (aref ,pal (eac-idx-at ,hi ,lo 9))
                        (aref ,pal (eac-idx-at ,hi ,lo 13)))
     (etc-store-row16x4 (wrap 64 (+ ,dst (ash ,stride 1)))
                        (aref ,pal (eac-idx-at ,hi ,lo 2))
                        (aref ,pal (eac-idx-at ,hi ,lo 6))
                        (aref ,pal (eac-idx-at ,hi ,lo 10))
                        (aref ,pal (eac-idx-at ,hi ,lo 14)))
     (etc-store-row16x4 (wrap 64 (+ ,dst (+ (ash ,stride 1) ,stride)))
                        (aref ,pal (eac-idx-at ,hi ,lo 3))
                        (aref ,pal (eac-idx-at ,hi ,lo 7))
                        (aref ,pal (eac-idx-at ,hi ,lo 11))
                        (aref ,pal (eac-idx-at ,hi ,lo 15)))))

(defun eac-r11-unorm-decode-block (w0 w1 dst stride)
  "Decode an entire 4x4 EAC R11 UNORM block into guest DST (LE u16, 4x 64-bit stores)."
  (declare (type u32 w0 w1 stride) (type u64 dst))
  (let* ((hi (etc-bswap32 w0))
         (lo (etc-bswap32 w1))
         (b84 (+ (ash (the s32 (ldb (byte 8 24) hi)) 3) 4))
         (mult (the s32 (ldb (byte 4 20) hi)))
         (scale (if (= mult 0) 1 (ash mult 3)))
         (tb (ash (ldb (byte 4 16) hi) 3)))
    (declare (type u32 hi lo tb) (type s32 b84 mult scale))
    (dotimes (k 8)
      (setf (aref *eac-blk-pal0* k)
            (eac-r11-unorm-entry-expr b84 scale (aref *eac-mod* (+ tb k)))))
    (etc-emit-r11-pal dst stride hi lo *eac-blk-pal0*))
  nil)

(defun eac-r11-snorm-decode-block (w0 w1 dst stride)
  "Decode an entire 4x4 EAC R11 SNORM block into guest DST (LE s16/u16, 4x 64-bit stores)."
  (declare (type u32 w0 w1 stride) (type u64 dst))
  (let* ((hi (etc-bswap32 w0))
         (lo (etc-bswap32 w1))
         (sb8 (ash (max -127 (sext 8 (ldb (byte 8 24) hi))) 3))
         (mult (the s32 (ldb (byte 4 20) hi)))
         (scale (if (= mult 0) 1 (ash mult 3)))
         (tb (ash (ldb (byte 4 16) hi) 3)))
    (declare (type u32 hi lo tb) (type s32 sb8 mult scale))
    (dotimes (k 8)
      (setf (aref *eac-blk-pal0* k)
            (eac-r11-snorm-entry-expr sb8 scale (aref *eac-mod* (+ tb k)))))
    (etc-emit-r11-pal dst stride hi lo *eac-blk-pal0*))
  nil)

(defmacro etc-emit-rg11-pal (dst stride rhi rlo ghi glo rpal gpal)
  "Emit all 16 packed R16|G16<<16 texels from 8-entry R and pre-shifted G palettes."
  `(progn
     (etc-store-row64 ,dst
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 0)) (aref ,gpal (eac-idx-at ,ghi ,glo 0)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 4)) (aref ,gpal (eac-idx-at ,ghi ,glo 4)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 8)) (aref ,gpal (eac-idx-at ,ghi ,glo 8)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 12)) (aref ,gpal (eac-idx-at ,ghi ,glo 12))))
     (etc-store-row64 (wrap 64 (+ ,dst ,stride))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 1)) (aref ,gpal (eac-idx-at ,ghi ,glo 1)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 5)) (aref ,gpal (eac-idx-at ,ghi ,glo 5)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 9)) (aref ,gpal (eac-idx-at ,ghi ,glo 9)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 13)) (aref ,gpal (eac-idx-at ,ghi ,glo 13))))
     (etc-store-row64 (wrap 64 (+ ,dst (ash ,stride 1)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 2)) (aref ,gpal (eac-idx-at ,ghi ,glo 2)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 6)) (aref ,gpal (eac-idx-at ,ghi ,glo 6)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 10)) (aref ,gpal (eac-idx-at ,ghi ,glo 10)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 14)) (aref ,gpal (eac-idx-at ,ghi ,glo 14))))
     (etc-store-row64 (wrap 64 (+ ,dst (+ (ash ,stride 1) ,stride)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 3)) (aref ,gpal (eac-idx-at ,ghi ,glo 3)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 7)) (aref ,gpal (eac-idx-at ,ghi ,glo 7)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 11)) (aref ,gpal (eac-idx-at ,ghi ,glo 11)))
                      (logior (aref ,rpal (eac-idx-at ,rhi ,rlo 15)) (aref ,gpal (eac-idx-at ,ghi ,glo 15))))))

(defun eac-rg11-unorm-decode-block (w0 w1 w2 w3 dst stride)
  "Decode an entire 4x4 EAC RG11 UNORM block into guest DST (LE R16|G16<<16, 8x 64-bit stores)."
  (declare (type u32 w0 w1 w2 w3 stride) (type u64 dst))
  (let* ((rhi (etc-bswap32 w0)) (rlo (etc-bswap32 w1))
         (ghi (etc-bswap32 w2)) (glo (etc-bswap32 w3))
         (rb84 (+ (ash (the s32 (ldb (byte 8 24) rhi)) 3) 4))
         (rm (the s32 (ldb (byte 4 20) rhi)))
         (rs (if (= rm 0) 1 (ash rm 3)))
         (rt (ash (ldb (byte 4 16) rhi) 3))
         (gb84 (+ (ash (the s32 (ldb (byte 8 24) ghi)) 3) 4))
         (gm (the s32 (ldb (byte 4 20) ghi)))
         (gs (if (= gm 0) 1 (ash gm 3)))
         (gt (ash (ldb (byte 4 16) ghi) 3)))
    (declare (type u32 rhi rlo ghi glo rt gt) (type s32 rb84 rm rs gb84 gm gs))
    (dotimes (k 8)
      (setf (aref *eac-blk-pal0* k) (eac-r11-unorm-entry-expr rb84 rs (aref *eac-mod* (+ rt k)))
            (aref *eac-blk-pal1* k) (ash (eac-r11-unorm-entry-expr gb84 gs (aref *eac-mod* (+ gt k))) 16)))
    (etc-emit-rg11-pal dst stride rhi rlo ghi glo *eac-blk-pal0* *eac-blk-pal1*))
  nil)

(defun eac-rg11-snorm-decode-block (w0 w1 w2 w3 dst stride)
  "Decode an entire 4x4 EAC RG11 SNORM block into guest DST (LE R16|G16<<16, 8x 64-bit stores)."
  (declare (type u32 w0 w1 w2 w3 stride) (type u64 dst))
  (let* ((rhi (etc-bswap32 w0)) (rlo (etc-bswap32 w1))
         (ghi (etc-bswap32 w2)) (glo (etc-bswap32 w3))
         (rsb8 (ash (max -127 (sext 8 (ldb (byte 8 24) rhi))) 3))
         (rm (the s32 (ldb (byte 4 20) rhi)))
         (rs (if (= rm 0) 1 (ash rm 3)))
         (rt (ash (ldb (byte 4 16) rhi) 3))
         (gsb8 (ash (max -127 (sext 8 (ldb (byte 8 24) ghi))) 3))
         (gm (the s32 (ldb (byte 4 20) ghi)))
         (gs (if (= gm 0) 1 (ash gm 3)))
         (gt (ash (ldb (byte 4 16) ghi) 3)))
    (declare (type u32 rhi rlo ghi glo rt gt) (type s32 rsb8 rm rs gsb8 gm gs))
    (dotimes (k 8)
      (setf (aref *eac-blk-pal0* k) (eac-r11-snorm-entry-expr rsb8 rs (aref *eac-mod* (+ rt k)))
            (aref *eac-blk-pal1* k) (ash (eac-r11-snorm-entry-expr gsb8 gs (aref *eac-mod* (+ gt k))) 16)))
    (etc-emit-rg11-pal dst stride rhi rlo ghi glo *eac-blk-pal0* *eac-blk-pal1*))
  nil)
