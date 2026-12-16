(in-package :isa.cil)

(defcil add (a b)
  (wrap 64 (+ a b)))

(defcil sub (a b)
  (wrap 64 (- a b)))

(defcil mul (a b)
  (wrap 64 (* a b)))

(defcil div (a b)
  (:trap ((= b 0) :div-zero)
         ((and (= a #x8000000000000000) (= b #xFFFFFFFFFFFFFFFF)) :overflow))
  (wrap 64 (truncate (sext 64 a) (sext 64 b))))

(defcil div.un (a b)
  (:trap ((= b 0) :div-zero))
  (truncate a b))

(defcil rem (a b)
  (:trap ((= b 0) :div-zero)
         ((and (= a #x8000000000000000) (= b #xFFFFFFFFFFFFFFFF)) :overflow))
  (wrap 64 (rem (sext 64 a) (sext 64 b))))

(defcil rem.un (a b)
  (:trap ((= b 0) :div-zero))
  (rem a b))

(defcil and (a b)
  (logand a b))

(defcil or (a b)
  (logior a b))

(defcil xor (a b)
  (logxor a b))

(defcil shl (a b)
  (wrap 64 (ash a (logand b 63))))

(defcil shr (a b)
  (wrap 64 (ash (sext 64 a) (- (logand b 63)))))

(defcil shr.un (a b)
  (wrap 64 (ash a (- (logand b 63)))))

(defcil neg (a)
  (wrap 64 (- a)))

(defcil not (a)
  (lognot a))

(defcil conv.i1 (a)
  (wrap 64 (sext 8 a)))

(defcil conv.i2 (a)
  (wrap 64 (sext 16 a)))

(defcil conv.i4 (a)
  (wrap 64 (sext 32 a)))

(defcil conv.i8 (a)
  a)

(defcil conv.u1 (a)
  (wrap 8 a))

(defcil conv.u2 (a)
  (wrap 16 a))

(defcil conv.u4 (a)
  (wrap 32 a))

(defcil conv.u8 (a)
  a)

(defcil conv.i (a)
  (wrap 64 (sext 32 a)))

(defcil conv.u (a)
  (wrap 32 a))

(defcil add.ovf (a b)
  (:trap ((and (= (bit-at a 63) (bit-at b 63))
               (/= (bit-at (wrap 64 (+ a b)) 63) (bit-at a 63)))
          :overflow))
  (wrap 64 (+ a b)))

(defcil add.ovf.un (a b)
  (:trap ((< (wrap 64 (+ a b)) a) :overflow))
  (wrap 64 (+ a b)))

(defcil sub.ovf (a b)
  (:trap ((and (/= (bit-at a 63) (bit-at b 63))
               (/= (bit-at (wrap 64 (- a b)) 63) (bit-at a 63)))
          :overflow))
  (wrap 64 (- a b)))

(defcil sub.ovf.un (a b)
  (:trap ((< a b) :overflow))
  (wrap 64 (- a b)))

(defcil mul.ovf (a b)
  (:trap ((and (/= a 0)
               (/= b 0)
               (or (and (= a #x8000000000000000) (= b #xFFFFFFFFFFFFFFFF))
                   (and (= b #x8000000000000000) (= a #xFFFFFFFFFFFFFFFF))
                   (/= (truncate (sext 64 (wrap 64 (* a b))) (sext 64 a)) (sext 64 b))))
          :overflow))
  (wrap 64 (* a b)))

(defcil mul.ovf.un (a b)
  (:trap ((and (/= b 0) (> a (truncate #xFFFFFFFFFFFFFFFF b))) :overflow))
  (wrap 64 (* a b)))

(defcil ceq (a b)
  (if (= a b) 1 0))

(defcil cgt (a b)
  (if (> (sext 64 a) (sext 64 b)) 1 0))

(defcil cgt.un (a b)
  (if (> a b) 1 0))

(defcil clt (a b)
  (if (< (sext 64 a) (sext 64 b)) 1 0))

(defcil clt.un (a b)
  (if (< a b) 1 0))
