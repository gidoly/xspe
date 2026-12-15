;; ETC2 and EAC blocks decoded against Khronos DF 1.3 and ScarletNX tests/etc2_decode.c (src/core/codec/etc.lisp)
(in-package :core)

(defun etc-be-w (u32)
  (logior (ash (logand u32 #xFF) 24)
          (ash (logand u32 #xFF00) 8)
          (ash (logand u32 #xFF0000) -8)
          (ash (logand u32 #xFF000000) -24)))

(defun etc-check-px (tag fn hi lo w2h w2l x y want)
  (let* ((w0 (etc-be-w (ldb (byte 32 32) hi)))
         (w1 (etc-be-w (ldb (byte 32 0) hi)))
         (w2 (etc-be-w (ldb (byte 32 32) lo)))
         (w3 (etc-be-w (ldb (byte 32 0) lo)))
         (got (if w2h
                  (funcall fn w0 w1 w2 w3 x y)
                  (funcall fn w0 w1 x y))))
    (declare (ignore w2h w2l))
    (unless (= got want)
      (format t "FAIL ~A (~D,~D): got #x~8,'0X want #x~8,'0X~%" tag x y got want)
      (error "mismatch"))
    (format t "ok ~A~%" tag)))

(defun etc-pack-rgba-le (r g b a)
  (logior r (ash g 8) (ash b 16) (ash a 24)))

;; Individual: R 0xA and 0x5, G 0, B 0xF, tables 0 and 7, diff=0, flip=0
(etc-check-px "etc2-indiv-l0" #'etc2-rgb-texel #xA500FF1C00000000 0 nil nil 0 0 (etc-pack-rgba-le 172 2 255 255))
(etc-check-px "etc2-indiv-r0" #'etc2-rgb-texel #xA500FF1C00000000 0 nil nil 3 3 (etc-pack-rgba-le 132 47 255 255))
(etc-check-px "etc2-indiv-l2" #'etc2-rgb-texel #xA500FF1CFFFF0000 0 nil nil 1 2 (etc-pack-rgba-le 168 0 253 255))
(etc-check-px "etc2-indiv-r2" #'etc2-rgb-texel #xA500FF1CFFFF0000 0 nil nil 2 1 (etc-pack-rgba-le 38 0 208 255))

;; Differential (flip=1, r0=16, dr=+2, g0=8, dg=-2, b0=4, db=+1, tbl0=1 (+5/+17), tbl1=0 (+2/+8))
(let ((diff-blk (logior (ash 16 59) (ash 2 56) (ash 8 51) (ash 6 48) (ash 4 43) (ash 1 40)
                        (ash 1 37) (ash 0 34) (ash 1 33) (ash 1 32) #x00010002)))
  ;; (0,0) idx 2 (-5), sb=0 -> R=132+0? wait r0=16->132, g0=8->66, b0=4->33; idx 2 -> -5 -> 127, 61, 28
  (etc-check-px "etc2-diff-y0" #'etc2-rgb-texel diff-blk 0 nil nil 0 0 (etc-pack-rgba-le 127 61 28 255))
  ;; (0,2) sb=1 (flip=1, y>=2), idx 0 (+2): r1=18->148, g1=6->49, b1=5->41; +2 -> 150, 51, 43
  (etc-check-px "etc2-diff-y2" #'etc2-rgb-texel diff-blk 0 nil nil 0 2 (etc-pack-rgba-le 150 51 43 255)))

;; T mode: red overflows (31 + 1); C1 red 0b1101, C2 green 8, distance index 3 (16)
(etc-check-px "etc2-t-0" #'etc2-rgb-texel #xF9000807000C000A 0 nil nil 0 0 (etc-pack-rgba-le 221 0 0 255))
(etc-check-px "etc2-t-1" #'etc2-rgb-texel #xF9000807000C000A 0 nil nil 0 1 (etc-pack-rgba-le 16 152 16 255))
(etc-check-px "etc2-t-2" #'etc2-rgb-texel #xF9000807000C000A 0 nil nil 0 2 (etc-pack-rgba-le 0 136 0 255))
(etc-check-px "etc2-t-3" #'etc2-rgb-texel #xF9000807000C000A 0 nil nil 0 3 (etc-pack-rgba-le 0 120 0 255))

;; H mode: g0=0, dg=-1 (#b111 at bits 50..48) -> G overflows;
;; r1a=8(#x88), g1a=2(#x22), b1a=7(#x77, bits 49..47 are #b111), r1b=4(#x44), g1b=0(#x00), b1b=2(#x22)
;; c1a >= c1b -> dc=1, da=0, db=1 -> dist idx 3 (16). pidx 0..3 -> 0,1,2,3 (lo = #x000C000A)
(let ((h-blk (logior (ash 8 59) (ash 1 56) (ash 0 51) (ash 7 48) (ash 1 47) (ash 4 43) (ash 2 35)
                     (ash 1 33) (ash 1 32) #x000C000A)))
  (etc-check-px "etc2-h-0" #'etc2-rgb-texel h-blk 0 nil nil 0 0 (etc-pack-rgba-le (+ #x88 16) (+ #x22 16) (+ #x77 16) 255))
  (etc-check-px "etc2-h-1" #'etc2-rgb-texel h-blk 0 nil nil 0 1 (etc-pack-rgba-le (- #x88 16) (- #x22 16) (- #x77 16) 255))
  (etc-check-px "etc2-h-2" #'etc2-rgb-texel h-blk 0 nil nil 0 2 (etc-pack-rgba-le (+ #x44 16) (+ #x00 16) (+ #x22 16) 255))
  (etc-check-px "etc2-h-3" #'etc2-rgb-texel h-blk 0 nil nil 0 3 (etc-pack-rgba-le (- #x44 16) 0 (- #x22 16) 255)))

;; Planar: blue overflows (0 - 4); horizontal green = 127
(etc-check-px "etc2-planar-00" #'etc2-rgb-texel #x00000402FE000000 0 nil nil 0 0 (etc-pack-rgba-le 0 0 0 255))
(etc-check-px "etc2-planar-13" #'etc2-rgb-texel #x00000402FE000000 0 nil nil 1 3 (etc-pack-rgba-le 0 64 0 255))
(etc-check-px "etc2-planar-30" #'etc2-rgb-texel #x00000402FE000000 0 nil nil 3 0 (etc-pack-rgba-le 0 191 0 255))

;; Punch-through (opaque=0)
(etc-check-px "etc2-pta-idx2" #'etc2-rgb-a1-texel #x5000000000010004 0 nil nil 0 0 0)
(etc-check-px "etc2-pta-idx0" #'etc2-rgb-a1-texel #x5000000000010004 0 nil nil 0 1 (etc-pack-rgba-le 82 0 0 255))
(etc-check-px "etc2-pta-idx1" #'etc2-rgb-a1-texel #x5000000000010004 0 nil nil 0 2 (etc-pack-rgba-le 90 8 8 255))
(etc-check-px "etc2-pta-t-idx2" #'etc2-rgb-a1-texel #xF8000805000C000A 0 nil nil 0 2 0)

;; ETC2 RGBA: alpha base 200, mult 3, tbl 13, idx 7 (+9) -> 227; also pidx 5 straddling bit 32
(etc-check-px "etc2-rgba" #'etc2-rgba-texel #xC83DFFFFFFFFFFFF #xA500FF1C00000000 t t 0 0 (etc-pack-rgba-le 172 2 255 227))
;; Alpha pidx=5 (x=1, y=1): bit 32..30 = #b101 = idx 5 (mod +1 in tbl 13), base=100, mult=2 -> a=102
;; Put idx=5 (bits 32..30 = 101) at bit 32 (1 in hi[0]) and bits 31..30 (01 in lo[31:30]): hi[0]=1, lo=#x40000000
(etc-check-px "etc2-rgba-pidx5" #'etc2-rgba-texel #x642D000140000000 #xA500FF1C00000000 t t 1 1 (etc-pack-rgba-le 172 2 255 102))

;; EAC R11 UNORM & SNORM + pidx=5 boundary + EAC RG11
(etc-check-px "eac-r11u" #'eac-r11-unorm-texel #x6420FFFFFFFFFFFF 0 nil nil 2 2 32912)
;; pidx=5 (x=1, y=1) straddling bit 32: base=100, mult=2, tbl=0, idx=5 (mod=+5): 100*8+4 + 5*2*8 = 884 -> (884<<5)|(884>>6) = 28301
(etc-check-px "eac-r11u-pidx5" #'eac-r11-unorm-texel #x6420000140000000 0 nil nil 1 1 28301)
;; SNORM: base -128 -> -127, mult 0, tbl 13, idx 0 (-1): -1017 -> 32961
(etc-check-px "eac-r11s" #'eac-r11-snorm-texel #x800D000000000000 0 nil nil 1 0 32961)
;; RG11 UNORM & SNORM
(etc-check-px "eac-rg11u" #'eac-rg11-unorm-texel #x6420000140000000 #x6420FFFFFFFFFFFF t t 1 1 (logior 28301 (ash 32912 16)))
(etc-check-px "eac-rg11s" #'eac-rg11-snorm-texel #x800D000000000000 #x800D000000000000 t t 1 0 (logior 32961 (ash 32961 16)))
