;; The prover (src/isel/prove.lisp): the bit-blaster against CL's own
;; arithmetic, identities proved and refuted, then every covering of the
;; SPU -> SPIR-V and PowerPC -> x86-64 pairs proved (no samples).
(in-package :isel)

;; 1. Each operation, blasted with symbolic inputs pinned to random values by
;;    the assumption, must equal CL's result: (op x y) = value is proved, and
;;    (op x y) = value + 1 refuted.
(defparameter *prim-forms*
  '((+ x y) (- x y) (- x) (* x y) (logand x y) (logior x y) (logxor x y) (lognot x)
    (ash x 3) (ash x -5) (ash x (ldb (byte 4 0) y)) (ash x (- (ldb (byte 4 0) y)))
    (ash x (- (ldb (byte 5 0) y) 16))
    (ldb (byte 7 3) x) (ldb (byte 9 (ldb (byte 3 0) y)) x) (dpb y (byte 5 6) x)
    (wrap 16 (* x y)) (sext 8 x) (sext 13 (- x y)) (bswap 16 x) (rotl 16 x y) (rotr 16 x y)
    (clz 16 x) (ctz 16 x) (popcnt 16 x) (integer-length (- x y)) (logcount (- x y))
    (b2i (< x y)) (b2i (= x y)) (b2i (>= (sext 16 x) (sext 16 y))) (b2i (logbitp 5 x))
    (b2i (logtest x y)) (carry-out 16 x y) (add-overflow 16 x y)
    (if (zerop (logand x 1)) x y) (min (sext 16 x) y) (max x (sext 16 y)) (abs (sext 16 x))
    (mod x 64) (floor (sext 16 x) 8) (let ((z (+ x 1))) (* z z))))

(let ((ok 0) (bad nil))
  (dolist (f *prim-forms*)
    (dotimes (k 4)
      (let* ((x (rnd 16)) (y (rnd 16))
             (v (eval `(let ((x ,x) (y ,y)) ,f)))
             (fields '((x . 16) (y . 16)))
             (pin `(and (= x ,x) (= y ,y)))
             (r1 (prove-same f v :fields fields :assume pin))
             (r2 (prove-same f (1+ v) :fields fields :assume pin)))
        (if (and (eq (car r1) :proved) (eq (car r2) :refuted))
            (incf ok)
            (push (list f x y r1 r2) bad)))))
  (format t "operations: ~D of ~D checks agree with CL~%" ok (* 4 (length *prim-forms*)))
  (dolist (b (reverse bad)) (format t "  disagrees: ~S~%" b)))

;; 2. identities: true ones proved for every input, false ones refuted
(defun show (what r)
  (let ((*print-pretty* nil))
    (format t "~A: ~(~A~)~@[ ~S~]~%" what (car r) (second r))))

(show "a + b = b + a (64)" (prove-same '(wrap 64 (+ (:reg a) (:reg b))) '(wrap 64 (+ (:reg b) (:reg a)))))
(show "~a + b + 1 = b - a" (prove-same '(wrap 64 (+ (lognot (:reg a)) (:reg b) 1)) '(wrap 64 (- (:reg b) (:reg a)))))
(show "~a + b = b - a (false)" (prove-same '(wrap 64 (+ (lognot (:reg a)) (:reg b))) '(wrap 64 (- (:reg b) (:reg a)))))
(show "carry-out = wrapped sum below an operand"
      (prove-same '(carry-out 64 (:reg a) (:reg b)) '(b2i (< (wrap 64 (+ (:reg a) (:reg b))) (wrap 64 (:reg a))))))
(show "x * 9 = (x << 3) + x" (prove-same '(wrap 64 (* (:reg a) 9)) '(wrap 64 (+ (ash (:reg a) 3) (:reg a)))))
(show "mulhw (signed) = mulhwu (false)"
      (prove-same '(wrap 32 (ash (* (sext 32 (:reg a)) (sext 32 (:reg b))) -32))
                  '(wrap 32 (ash (* (wrap 32 (:reg a)) (wrap 32 (:reg b))) -32))))
(show "rotl 32 by k = rotr 32 by 32 - k"
      (prove-same '(rotl 32 (:reg a) k) '(rotr 32 (:reg a) (- 32 k)) :fields '((k . 5))))
(show "bswap twice"
      (prove-same '(bswap 32 (bswap 32 (:reg a))) '(wrap 32 (:reg a))))
(show "a load is a function of its address"
      (prove-same '(mem-read 32 (+ (:reg a) 4)) '(mem-read 32 (+ 4 (:reg a)))))
(show "big-endian = byte-swapped little-endian"
      (prove-same '(mem-read 32 (:reg a)) '(bswap 32 (le-mem 32 (wrap 32 (:reg a))))))
(show "two loads at different addresses (false)"
      (prove-same '(mem-read 8 (:reg a)) '(mem-read 8 (+ (:reg a) 1))))
(show "a store, either byte order"
      (prove-store-same '(mem-write 32 (:reg a) (:reg b)) '(le-store 32 (wrap 32 (:reg a)) (bswap 32 (:reg b)))))
(show "under an assumption: x << k = x * 2^k for k < 8"
      (prove-same '(wrap 64 (ash (:reg a) k)) '(wrap 64 (* (:reg a) (ash 1 k))) :fields '((k . 3))))
;; a count that is the negation of a value never negative shifts down only, so an exact
;; context (no wrap around it) takes it: a 32-bit SHR's form, wrapped or not
(show "a 32-bit value shifted down by a masked count stays in 32 bits"
      (prove-same '(ash (wrap 32 (:reg a)) (- (logand (:reg b) 31)))
                  '(wrap 32 (ash (wrap 32 (:reg a)) (- (logand (:reg b) 31))))))
(show "the count masked to 4 bits (false)"
      (prove-same '(ash (wrap 32 (:reg a)) (- (logand (:reg b) 31)))
                  '(ash (wrap 32 (:reg a)) (- (logand (:reg b) 15)))))
;; the identities the cover takes of the core vocabulary for the PPU's counts, high words, rotates and
;; shifts (tile.lisp, VOCABULARY-ALTERNATIVES), each for every input, and a wrong one beside it
(show "a count of leading zeros of a word reads the low word"
      (prove-same '(clz 32 (:reg a)) '(clz 32 (wrap 32 (:reg a)))))
(show "the high word of a product of two words = the 64-bit product shifted down"
      (prove-same '(wrap 32 (ash (* (wrap 32 (:reg a)) (wrap 32 (:reg b))) -32))
                  '(ash (wrap 64 (* (wrap 32 (:reg a)) (wrap 32 (:reg b)))) -32)))
(show "  of two signed words, sign-extended = that product shifted down algebraically"
      (prove-same '(wrap 64 (sext 32 (ash (* (sext 32 (:reg a)) (sext 32 (:reg b))) -32)))
                  '(wrap 64 (ash (sext 64 (wrap 64 (* (sext 32 (:reg a)) (sext 32 (:reg b))))) -32))))
(show "  shifted down as unsigned (false)"
      (prove-same '(wrap 64 (sext 32 (ash (* (sext 32 (:reg a)) (sext 32 (:reg b))) -32)))
                  '(ash (wrap 64 (* (sext 32 (:reg a)) (sext 32 (:reg b)))) -32)))
(show "a signed word shifted down = its sign-extended register shifted down"
      (prove-same '(wrap 64 (ash (sext 32 (:reg a)) (- (bit-field (:reg b) 0 6))))
                  '(wrap 64 (ash (sext 64 (wrap 64 (sext 32 (:reg a)))) (- (bit-field (:reg b) 0 6))))))
(show "a 64-bit rotate by a register's low 6 bits = up by it, down by its negation"
      (prove-same '(rotl 64 (:reg a) (bit-field (:reg b) 0 6))
                  '(logior (wrap 64 (ash (:reg a) (bit-field (:reg b) 0 6)))
                           (ash (:reg a) (- (bit-field (wrap 64 (- (:reg b))) 0 6))))))
(show "  down by the count itself (false)"
      (prove-same '(rotl 64 (:reg a) (bit-field (:reg b) 0 6))
                  '(logior (wrap 64 (ash (:reg a) (bit-field (:reg b) 0 6)))
                           (ash (:reg a) (- (bit-field (:reg b) 0 6))))))
(show "a 32-bit rotate by a 5-bit count = up by it, down by 32 less it, in a 64-bit register"
      (prove-same '(rotl 32 (:reg a) (bit-field (:reg b) 0 5))
                  '(wrap 32 (logior (wrap 64 (ash (wrap 32 (:reg a)) (bit-field (:reg b) 0 5)))
                                    (ash (wrap 32 (:reg a)) (- (- 32 (bit-field (:reg b) 0 5))))))))
(show "a doubleword shifted up by a 7-bit count = by 6 bits of it, or 0"
      (prove-same '(wrap 64 (ash (:reg a) (bit-field (:reg b) 0 7)))
                  '(if (= (bit-at (:reg b) 6) 1) 0 (wrap 64 (ash (:reg a) (bit-field (:reg b) 0 6))))))
(show "  shifted down"
      (prove-same '(ash (:reg a) (- (bit-field (:reg b) 0 7)))
                  '(if (= (bit-at (:reg b) 6) 1) 0 (ash (:reg a) (- (bit-field (:reg b) 0 6))))))
(show "  shifted down algebraically: the sign in every bit past the width"
      (prove-same '(wrap 64 (ash (sext 64 (:reg a)) (- (bit-field (:reg b) 0 7))))
                  '(if (= (bit-at (:reg b) 6) 1) (wrap 64 (ash (sext 64 (:reg a)) -63))
                       (wrap 64 (ash (sext 64 (:reg a)) (- (bit-field (:reg b) 0 6)))))))
(show "  0 past the width (false)"
      (prove-same '(wrap 64 (ash (sext 64 (:reg a)) (- (bit-field (:reg b) 0 7))))
                  '(if (= (bit-at (:reg b) 6) 1) 0 (wrap 64 (ash (sext 64 (:reg a)) (- (bit-field (:reg b) 0 6)))))))
(show "a flag of two tests = the second's flag where the first holds"
      (prove-same '(b2i (if (< (sext 32 (:reg a)) 0) (/= (logand (:reg b) 7) 0) nil))
                  '(if (< (sext 32 (:reg a)) 0) (b2i (/= (logand (:reg b) 7) 0)) 0)))
(show "a 1 bit below bit k, any k from 64 up meaning every bit = the value cleared from bit k up is not 0"
      (prove-same '(b2i (/= (if (>= k 64) (sext 32 (:reg a)) (logand (sext 32 (:reg a)) (1- (ash 1 k)))) 0))
                  '(b2i (/= (if (< (wrap 8 k) 64)
                                (wrap 64 (dpb 0 (byte (- 64 (wrap 8 k)) (wrap 8 k)) (wrap 64 (sext 32 (:reg a)))))
                                (wrap 64 (sext 32 (:reg a))))
                            0))
                  :fields '((k . 7))))
(show "  cleared from bit k + 1 up (false)"
      (prove-same '(b2i (/= (if (>= k 64) (sext 32 (:reg a)) (logand (sext 32 (:reg a)) (1- (ash 1 k)))) 0))
                  '(b2i (/= (if (< (wrap 8 k) 63)
                                (wrap 64 (dpb 0 (byte (- 63 (wrap 8 k)) (+ (wrap 8 k) 1)) (wrap 64 (sext 32 (:reg a)))))
                                (wrap 64 (sext 32 (:reg a))))
                            0))
                  :fields '((k . 7))))
(show "  k a register's low 7 bits: its bit 6 is every bit, else the mask a shift by its low 6 makes"
      (prove-same '(b2i (/= (if (>= (bit-field (:reg b) 0 7) 64) (sext 64 (:reg a))
                                (logand (sext 64 (:reg a)) (1- (ash 1 (bit-field (:reg b) 0 7)))))
                            0))
                  '(if (= (bit-at (:reg b) 6) 1) (b2i (/= (:reg a) 0))
                       (b2i (/= (logand (:reg a) (- (wrap 64 (ash 1 (bit-field (:reg b) 0 6))) 1)) 0)))))
(show "  the mask of all 7 bits (false: 64 and more are every bit)"
      (prove-same '(b2i (/= (if (>= (bit-field (:reg b) 0 7) 64) (sext 64 (:reg a))
                                (logand (sext 64 (:reg a)) (1- (ash 1 (bit-field (:reg b) 0 7)))))
                            0))
                  '(b2i (/= (logand (:reg a) (- (wrap 64 (ash 1 (bit-field (:reg b) 0 6))) 1)) 0))))
;; a map of whole lanes as the map of their bytes (tile.lisp, VOCABULARY-ALTERNATIVES): VMX's halfword merge
(let* ((idx16 (loop for i below 8 sum (ash (- 7 i) (* 16 i))))
       (merge (lambda (hi) `(vmap 16 (lambda (l) (if (evenp l) (wrap 16 (lane-le 16 x (- ,hi (ash l -1))))
                                                     (wrap 16 (lane-le 16 y (- ,hi (ash l -1))))))
                                  ,idx16)))
       (bytes (find-if (lambda (a) (and (consp a) (eq (car a) 'vmap) (eql (second a) 8)))
                       (vocabulary-alternatives (funcall merge 7) :v128))))
  (show "a merge of halfwords = the merge of their bytes"
        (prove-same (funcall merge 7) bytes :fields '((x . 128) (y . 128))))
  (show "  the low halves' merge (false)"
        (prove-same (funcall merge 3) bytes :fields '((x . 128) (y . 128)))))
;; VMX's pack modulo (the low halves of the halfwords), and its unpack of the high bytes sign-extended, as bytes
(let* ((idx8 (loop for i below 16 sum (ash (- 15 i) (* 8 i))))
       (idx16 (loop for i below 8 sum (ash (- 7 i) (* 16 i))))
       (pack `(vmap 8 (lambda (l) (if (< l 8) (wrap 8 (lane-le 16 x (- 7 l))) (wrap 8 (lane-le 16 y (- 7 (- l 8))))))
                    ,idx8))
       (unpack `(vmap 16 (lambda (l) (wrap 16 (sext 8 (lane-le 8 x (- 15 l))))) ,idx16))
       (alt (lambda (e w) (find-if (lambda (a) (and (consp a) (eq (car a) 'vmap) (eql (second a) w)))
                                   (vocabulary-alternatives e :v128)))))
  (show "a pack of halfwords' low bytes = the gather of those bytes"
        (prove-same pack (funcall alt pack 8) :fields '((x . 128) (y . 128))))
  (show "an unpack of high bytes sign-extended = their bytes at each halfword's top, shifted down"
        (prove-same unpack (funcall alt unpack 16) :fields '((x . 128))))
  (show "  zero-extended (false)"
        (prove-same `(vmap 16 (lambda (l) (wrap 16 (lane-le 8 x (- 15 l)))) ,idx16) (funcall alt unpack 16)
                    :fields '((x . 128)))))
(show "a register's complement = its exclusive or with all ones"
      (prove-same '(wrap 128 (lognot (logior x y))) `(logxor (logior x y) ,(1- (ash 1 128))) :fields '((x . 128) (y . 128))))
(show "  with all ones but the top bit (false)"
      (prove-same '(wrap 128 (lognot (logior x y))) `(logxor (logior x y) ,(1- (ash 1 127))) :fields '((x . 128) (y . 128))))
(show "a word of a sum masked by -16 = the word of the sum, masked"
      (prove-same '(wrap 32 (logand (+ (:reg a) (:reg b)) (lognot 15)))
                  '(wrap 32 (logand (wrap 32 (+ (:reg a) (:reg b))) (lognot 15)))))
(show "  the halfword of the sum (false)"
      (prove-same '(wrap 32 (logand (+ (:reg a) (:reg b)) (lognot 15)))
                  '(wrap 32 (logand (wrap 16 (+ (:reg a) (:reg b))) (lognot 15)))))
(let ((low (find-if (lambda (a) (and (consp a) (eq (car a) 'bit-field) (equal (second a) '(wrap 64 x))))
                    (vocabulary-alternatives '(bit-field x 3 4) :i64))))
  (show "a field of a vector's low quadword = that field of the quadword (VMX's octet shifts)"
        (prove-same '(bit-field x 3 4) low :fields '((x . 128))))
  (show "  a field across bit 64 (false)"
        (prove-same '(bit-field x 62 4) '(bit-field (wrap 64 x) 62 4) :fields '((x . 128)))))
;; VMX's saturating forms set VSCR[SAT] where a lane saturates (tile.lisp, VOCABULARY-ALTERNATIVES)
(let* ((sticky '(dpb (if (/= x 0) 1 (bit-at (wrap 32 s) 0)) (byte 1 0) (wrap 32 s)))
       (alt (find-if (lambda (a) (and (consp a) (eq (car a) 'logior))) (vocabulary-alternatives sticky :i64))))
  (show "a bit set where a test holds, else kept = the value or'd with the test"
        (prove-same sticky alt :fields '((x . 128) (s . 32))))
  (show "  or'd with the test's negation (false)"
        (prove-same sticky '(logior (wrap 32 s) (b2i (= x 0))) :fields '((x . 128) (s . 32)))))
(dolist (c '((8 (satu-p 8 (+ a b))) (8 (sats-p 8 (- (sext 8 a) (sext 8 b)))) (16 (satu-p 16 (- a b)))
             (16 (sats-p 16 (+ (sext 16 a) (sext 16 b))))))
  (destructuring-bind (w flag) c
    (let ((v `(vmap ,w (lambda (a b) (wrap ,w ,flag)) x y)))
      (show (format nil "~(~S~) on any lane = the lanes clamped differ from the lanes wrapped" flag)
            (prove-same `(b2i (/= ,v 0)) `(b2i (/= ,(saturation-flags-differ v) 0)) :fields '((x . 128) (y . 128)))))))
(show "  a product's flags: none (the product reaches the clamp's bounds modulo 2^8)"
      (saturation-flags-differ '(vmap 8 (lambda (a b) (wrap 8 (satu-p 8 (* a b)))) x y)))
(show "  the clamp at 7 bits against the lanes wrapped (false)"
      (prove-same '(b2i (/= (vmap 8 (lambda (a b) (wrap 8 (satu-p 8 (+ a b)))) x y) 0))
                  '(b2i (/= (logxor (vmap 8 (lambda (a b) (wrap 8 (satu 7 (+ a b)))) x y)
                                    (vmap 8 (lambda (a b) (wrap 8 (+ a b))) x y))
                            0))
                  :fields '((x . 128) (y . 128))))
(show "a vector's high quadword = it masked to 64 bits"
      (prove-same '(ash x -64) `(logand (ash x -64) ,(1- (ash 1 64))) :fields '((x . 128))))
(show "  masked to 63 bits (false)"
      (prove-same '(ash x -64) `(logand (ash x -64) ,(1- (ash 1 63))) :fields '((x . 128))))
(show "a vector is nonzero = the or of its quadwords is"
      (prove-same '(b2i (/= x 0)) '(b2i (/= (logior (wrap 64 x) (wrap 64 (ash x -64))) 0)) :fields '((x . 128))))
(show "  its low quadword alone (false)"
      (prove-same '(b2i (/= x 0)) '(b2i (/= (wrap 64 x) 0)) :fields '((x . 128))))
(show "a word sign-extended, masked under 2^31 by a 5-bit field = the register masked"
      (prove-same '(logand (sext 32 (:reg a)) (1- (ash 1 k))) '(logand (:reg a) (1- (ash 1 k))) :fields '((k . 5))))
(show "  masked by up to 2^63 (false: the mask reads the extension)"
      (prove-same '(logand (sext 32 (:reg a)) (1- (ash 1 k))) '(logand (:reg a) (1- (ash 1 k))) :fields '((k . 6))))
;; the rounded average of two lanes (x86vec.lisp, X86-LANE-ALTERNATIVES: PAVGB and PAVGW, and the words'
;; average with no carry out of the lane), and a signed one through the sign bits flipped
(show "an average of two bytes = their sum and 1 halved"
      (prove-same '(wrap 8 (avgr 8 (wrap 8 (:reg a)) (wrap 8 (:reg b))))
                  '(wrap 8 (ash (+ (wrap 8 (:reg a)) (wrap 8 (:reg b)) 1) -1))))
(show "  their sum halved (false: the rounding)"
      (prove-same '(wrap 8 (avgr 8 (wrap 8 (:reg a)) (wrap 8 (:reg b))))
                  '(wrap 8 (ash (+ (wrap 8 (:reg a)) (wrap 8 (:reg b))) -1))))
(show "an average of two words = their or less half their exclusive or"
      (prove-same '(wrap 32 (avgr 32 (wrap 32 (:reg a)) (wrap 32 (:reg b))))
                  '(wrap 32 (- (logior (wrap 32 (:reg a)) (wrap 32 (:reg b)))
                               (ash (logxor (wrap 32 (:reg a)) (wrap 32 (:reg b))) -1)))))
(show "a signed average of two halfwords = the unsigned one of the sign bits flipped, flipped back"
      (prove-same '(wrap 16 (avgr 16 (wrap 16 (:reg a)) (wrap 16 (:reg b)) :signed))
                  '(logxor (wrap 16 (avgr 16 (logxor (wrap 16 (:reg a)) 32768) (logxor (wrap 16 (:reg b)) 32768))) 32768)))
(show "  not flipped back (false)"
      (prove-same '(wrap 16 (avgr 16 (wrap 16 (:reg a)) (wrap 16 (:reg b)) :signed))
                  '(wrap 16 (avgr 16 (logxor (wrap 16 (:reg a)) 32768) (logxor (wrap 16 (:reg b)) 32768)))))
;; sums and products in any grouping and order are one circuit: proved
;; without a search (a budget of one conflict)
(let ((*prove-budget* 1))
  (show "(a + b) + c = a + (b + c), 72-bit signed, no search"
        (prove-same '(+ (+ (sext 72 a) (sext 72 b)) (sext 72 c)) '(+ (sext 72 a) (+ (sext 72 b) (sext 72 c)))
                    :fields '((a . 72) (b . 72) (c . 72))))
  (show "a * b = b * a (32-bit operands, 64-bit product), no search"
        (prove-same '(wrap 64 (* (wrap 32 (:reg a)) (wrap 32 (:reg b))))
                    '(wrap 64 (* (wrap 64 (wrap 32 (:reg b))) (wrap 32 (:reg a))))))
  (show "mulhw's high word from a 64-bit product read as signed, no search"
        (prove-same '(wrap 64 (ash (* (sext 32 (:reg a)) (sext 32 (:reg b))) -32))
                    '(wrap 64 (ash (sext 64 (wrap 64 (* (wrap 64 (sext 32 (:reg b))) (wrap 64 (sext 32 (:reg a)))))) -32)))))
(show "two FPR fields name one register when they are equal"
      (prove-same '(:fpr fa) '(:fpr fb) :fields '((fa . 5) (fb . 5)) :assume '(= fa fb) :isa 'isa.ppc::ppu))
(show "a GPR and an FPR of one number (false)"
      (list (car (prove-same '(:reg fa) '(:fpr fa) :fields '((fa . 5)) :isa 'isa.ppc::ppu))))
;; float-to-integer conversion and round-to-integral (binary32 and binary64):
;; bit-blasted directly so SAT proves every rounding mode and refutes wrong ones
(dolist (rm '(:rne :rna :rtz :rup :rdn))
  (show (format nil "f32 fcvt-to-int ~(~A~) = fcvt-to-int :rtz of fround-int ~(~A~)" rm rm)
        (prove-same `(wrap 32 (fcvt-to-int :f32 ,rm a -2147483648 2147483647))
                    `(wrap 32 (fcvt-to-int :f32 :rtz (fround-int :f32 ,rm a) -2147483648 2147483647))
                    :fields '((a . 32)))))
(show "f32 fcvt-to-int :rne = :rtz (false)"
      (list (car (prove-same '(wrap 32 (fcvt-to-int :f32 :rne a -2147483648 2147483647))
                             '(wrap 32 (fcvt-to-int :f32 :rtz a -2147483648 2147483647))
                             :fields '((a . 32))))))
(show "f32 fcvt-to-int :rne = :rna (false)"
      (list (car (prove-same '(wrap 32 (fcvt-to-int :f32 :rne a -2147483648 2147483647))
                             '(wrap 32 (fcvt-to-int :f32 :rna a -2147483648 2147483647))
                             :fields '((a . 32))))))
(show "f32 fcvt-to-int :rne unsigned = fcvt-to-int :rtz of fround-int :rne"
      (prove-same '(wrap 32 (fcvt-to-int :f32 :rne a 0 4294967295))
                  '(wrap 32 (fcvt-to-int :f32 :rtz (fround-int :f32 :rne a) 0 4294967295))
                  :fields '((a . 32))))
(show "f64 fcvt-to-int :rne = fcvt-to-int :rtz of fround-int :rne"
      (prove-same '(wrap 64 (fcvt-to-int :f64 :rne a -9223372036854775808 9223372036854775807))
                  '(wrap 64 (fcvt-to-int :f64 :rtz (fround-int :f64 :rne a) -9223372036854775808 9223372036854775807))
                  :fields '((a . 64))))
(show "f64 fcvt-to-int :rne = :rna (false)"
      (list (car (prove-same '(wrap 64 (fcvt-to-int :f64 :rne a -9223372036854775808 9223372036854775807))
                             '(wrap 64 (fcvt-to-int :f64 :rna a -9223372036854775808 9223372036854775807))
                             :fields '((a . 64))))))

;; 3. every covering of the pairs: SPU -> SPIR-V, then PowerPC -> x86-64, each
;;    variant of each PPU instruction under its guards, every write it makes
;;    (ppcx86p.lisp)
(print-spu-spv-proofs)
(print-ppu-x86-proofs)

;; 4. a wrong plan is refuted: add's plans for subf, rlwinm's for rlwimi
(flet ((swap (good bad)
         (let ((v (second (assoc good (ppu-x86-tilings)))))
           (show (format nil "~(~A~)'s plan for ~(~A~) (false)" good bad)
                 (list (car (prove-ppu-variant bad v)))))))
  (swap 'isa.ppc::add 'isa.ppc::subf)
  (swap 'isa.ppc::rlwinm 'isa.ppc::rlwimi))
