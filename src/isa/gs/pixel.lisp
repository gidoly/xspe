;;;; pixel.lisp - the GS's pixel as an ISA: one instruction for each rule, its word the general register that rules it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pixel of a primitive goes through the rules of [GSUM] "Pixel Operation": scissor, texture, fog, the tests,
;;;; blending, the stores. Each rule is an instruction of the ISA GS-PIXEL. Its word is a stage's number (8 bits)
;;;; above a general register's value (64 bits), as the primitive's context holds it: the fields are the register's
;;;; own (regs.lisp), so TEST rules three stages and TEX0 four. A drawing state's program is the list of the words
;;;; its registers give (GS-PIXEL-PROGRAM), and every pixel of the primitive runs it.
;;;;
;;;; The state of a pixel (state.lisp) is what one stage leaves for a later one: the place, the depth, the colour, the
;;;; texel, the target's pixel, and what the tests still let it write. A rule that needs two registers is two stages
;;;; with a value between them (TEX0's size for CLAMP, FRAME's width for ZBUF). An instruction reads the state
;;;; before it: all its values are made before its first write (SET-REGISTERS).
;;;;
;;;; A memory is a register file with a name, never an array: VRAM where a texel is read, CLUT, TARGET (FRAME's
;;;; buffer) and DEPTH (ZBUF's). A host may give each one a place of its own. In the GS all but CLUT are local
;;;; memory, TARGET and DEPTH views of VRAM, so a word may be written by one name and read by another: a program
;;;; keeps the order of its reads and writes. A texture that lies where the primitive draws is read as it was before
;;;; the primitive, from the copy BEFORE (TEXEL-BEFORE).
;;;;
;;;; The first stages are what a primitive gives its pixel, from the registers of its set-up and its row, which
;;;; prim.lisp's instructions write: what is the same all over it (BEGIN), the depth, colour, fog and texture coordinates
;;;; of a triangle or a sprite in whole numbers or in floats, and a line's, whose pixels are steps until PLACE.

(in-package :isa.gs)

;;; ---- the forms of a stage -----------------------------------------------------------------------------

(defmacro defgspixel (name stage reg doc &body body)
  "the instruction NAME of stage STAGE, its word general register REG's, its fields REG's"
  (let ((e (insn-encoding (gs-reg-insn reg))))
    `(definsn gs-pixel ,name ,(format nil "~8,'0B~A" stage (subseq e (position #\Space e)))
       (:doc ,doc)
       ,@body)))

(defmacro defgspixel-each ((name n count) stage reg doc &body body)
  "NAME0 and so on at COUNT stages from STAGE on, N their number in BODY"
  `(progn ,@(loop for k below count
                  collect `(defgspixel ,(intern (format nil "~A~D" name k) :isa.gs) ,(+ stage k) ,reg ,doc ,@(subst k n body)))))

(defmacro defgspixel4 (name stage reg doc &body body)
  "NAME0 to NAME3 at stages STAGE to STAGE + 3: the filter's four texels, DU and DV 0 or 1 in BODY"
  `(progn ,@(loop for k below 4
                  collect `(defgspixel ,(intern (format nil "~A~D" name k) :isa.gs) ,(+ stage k) ,reg ,doc
                             ,@(subst (ash k -1) 'dv (subst (logand k 1) 'du body))))))

;;; ---- a pixel of a buffer: a field of a word -----------------------------------------------------------

(defmacro gs-place-word (psm bp bw x y)
  "the word of local memory that holds pixel (X, Y) of a buffer of format PSM (lmem.lisp)"
  `(case ,psm
     ((#x30 #x31) (texfmt-gs-addr32 ,bp ,bw ,x ,y 1))
     (#x02 (ash (texfmt-gs-addr16 ,bp ,bw ,x ,y 0 0) -1)) (#x0A (ash (texfmt-gs-addr16 ,bp ,bw ,x ,y 1 0) -1))
     (#x32 (ash (texfmt-gs-addr16 ,bp ,bw ,x ,y 0 1) -1)) (#x3A (ash (texfmt-gs-addr16 ,bp ,bw ,x ,y 1 1) -1))
     (#x13 (ash (texfmt-gs-addr8 ,bp ,bw ,x ,y) -2)) (#x14 (ash (texfmt-gs-addr4 ,bp ,bw ,x ,y) -3))
     (t (texfmt-gs-addr32 ,bp ,bw ,x ,y 0))))

(defmacro gs-place-bit (psm bp bw x y)
  "the bit of that word it starts at"
  `(case ,psm
     (#x02 (* 16 (logand (texfmt-gs-addr16 ,bp ,bw ,x ,y 0 0) 1))) (#x0A (* 16 (logand (texfmt-gs-addr16 ,bp ,bw ,x ,y 1 0) 1)))
     (#x32 (* 16 (logand (texfmt-gs-addr16 ,bp ,bw ,x ,y 0 1) 1))) (#x3A (* 16 (logand (texfmt-gs-addr16 ,bp ,bw ,x ,y 1 1) 1)))
     (#x13 (* 8 (logand (texfmt-gs-addr8 ,bp ,bw ,x ,y) 3))) (#x14 (* 4 (logand (texfmt-gs-addr4 ,bp ,bw ,x ,y) 7)))
     ((#x1B #x24) 24) (#x2C 28) (t 0)))

(defmacro gs-place-mask (psm)
  "the bits a pixel of format PSM has, from bit 0; a PSM the GS does not name is a word"
  `(case ,psm ((#x01 #x31) #xFFFFFF) ((#x02 #x0A #x32 #x3A) #xFFFF) ((#x13 #x1B) #xFF) ((#x14 #x24 #x2C) #xF)
     (t #xFFFFFFFF)))

(defmacro gs-place-bits (word psm bp bw x y)
  "pixel (X, Y) of a buffer out of WORD, the word that holds it: its bits alone"
  `(logand (ash ,word (- (gs-place-bit ,psm ,bp ,bw ,x ,y))) (gs-place-mask ,psm)))
(defmacro gs-place-read (memory psm bp bw x y)
  "pixel (X, Y) of a buffer in the memory named MEMORY"
  `(gs-place-bits (reg ,memory (gs-place-word ,psm ,bp ,bw ,x ,y)) ,psm ,bp ,bw ,x ,y))

(defmacro gs-place-write (allowed memory psm bp bw x y value)
  "VALUE's bits as that pixel where ALLOWED holds, the word's other bits kept"
  `(let* ((a (gs-place-word ,psm ,bp ,bw ,x ,y)) (s (gs-place-bit ,psm ,bp ,bw ,x ,y)) (m (gs-place-mask ,psm))
          (w (logior (logand (reg ,memory a) (wrap 32 (lognot (wrap 32 (ash m s))))) (wrap 32 (ash (logand ,value m) s)))))
     (declare (type (unsigned-byte 32) a m w) (type (integer 0 28) s))
     (when ,allowed (set-reg ,memory a w))
     nil))

(defmacro gs-pack16 (v)
  "the 16-bit colour of V's top bits (A8B8G8R8)"
  `(logior (ldb (byte 5 3) ,v) (ash (ldb (byte 5 11) ,v) 5) (ash (ldb (byte 5 19) ,v) 10) (ash (ldb (byte 1 31) ,v) 15)))

;;; ---- which pixels -------------------------------------------------------------------------------------

(defgspixel scissor #x01 SCISSOR "the scissor rectangle"
  (set-registers (keep (if (or (< (reg x) scax0) (> (reg x) scax1) (< (reg y) scay0) (> (reg y) scay1)) 0 (reg keep)))))

(defgspixel scanmsk #x02 SCANMSK "the lines left out: 2 the even ones, 3 the odd ones"
  (set-registers (keep (if (and (>= msk 2) (= (logand (reg y) 1) (- msk 2))) 0 (reg keep)))))

;;; ---- the texel ---------------------------------------------------------------------------------------

(defgspixel texsize #x10 TEX0 "the texture's size, for CLAMP"
  (set-registers (tw (- (ash 1 (min 10 tw)) 1)) (th (- (ash 1 (min 10 th)) 1))))

(defgspixel texpoint #x11 TEX1
    "the texel under the point; LINEAR: the first of the four around it, whose centres are at half a texel"
  (set-registers (fu (logand (- (reg u) 8) 15))
          (fv (logand (- (reg v) 8) 15))
          (iu (wrap 32 (ash (sext 32 (wrap 32 (- (reg u) (if (= mmag 1) 8 0)))) -4)))
          (iv (wrap 32 (ash (sext 32 (wrap 32 (- (reg v) (if (= mmag 1) 8 0)))) -4)))))

(defmacro gs-clamped (c mode last lo hi)
  "texel coordinate C (32 bits, signed) by CLAMP's MODE: repeat, clamp, region clamp, region repeat"
  `(let ((c (sext 32 (wrap 32 ,c))))
     (declare (type (signed-byte 32) c))
     (case ,mode (0 (logand c ,last)) (1 (max 0 (min c ,last))) (2 (max ,lo (min c ,hi))) (t (logior (logand c ,lo) ,hi)))))

(defgspixel4 clamp #x14 CLAMP "the wrap modes, on one of the four texels"
  (set-registers (tu (gs-clamped (+ (reg iu) du) wms (reg tw) minu maxu)) (tv (gs-clamped (+ (reg iv) dv) wmt (reg th) minv maxv))))

(defmacro gs-texel-of (word)
  "RAW and KIND of the texel that lies in WORD; an indexed one's are its CLUT entry's (CSA: which 16 of them a 4-bit one has)"
  `(let ((s (gs-place-bits ,word psm tbp0 tbw (reg tu) (reg tv))))
    (declare (type (unsigned-byte 32) s))
    (set-registers (raw (case psm
                   ((#x13 #x1B) (logand (reg clut (logand s 255)) (if (= cpsm 0) #xFFFFFFFF #xFFFF)))
                   ((#x14 #x24 #x2C) (logand (reg clut (logand (+ (* 16 csa) s) 255)) (if (= cpsm 0) #xFFFFFFFF #xFFFF)))
                   (t s)))
            (kind (case psm
                    ((#x01 #x31) 1) ((#x02 #x0A #x32 #x3A) 2)
                    ((#x13 #x1B #x14 #x24 #x2C) (if (= cpsm 0) 0 2))
                    (t 0))))))

(defgspixel texel #x18 TEX0 "the texel in local memory, or its CLUT entry"
  (gs-texel-of (reg vram (gs-place-word psm tbp0 tbw (reg tu) (reg tv)))))

(defgspixel texel-before #x1A TEX0
    "the same for a texture that may lie where the primitive draws: a page that it writes into is read as it was before"
  (let ((a (gs-place-word psm tbp0 tbw (reg tu) (reg tv))))
    (declare (type (unsigned-byte 32) a))
    (gs-texel-of (if (= (reg own (ldb (byte 9 11) a)) 1) (reg before a) (reg vram a)))))

(defgspixel texa #x19 TEXA "the stored texel as R G B A of 8 bits; the alpha it lacks is TA0, TA1, or 0 (AEM, a black one)"
  (set-registers ((te 0) (if (= (reg kind) 2) (ash (ldb (byte 5 0) (reg raw)) 3) (ldb (byte 8 0) (reg raw))))
          ((te 1) (if (= (reg kind) 2) (ash (ldb (byte 5 5) (reg raw)) 3) (ldb (byte 8 8) (reg raw))))
          ((te 2) (if (= (reg kind) 2) (ash (ldb (byte 5 10) (reg raw)) 3) (ldb (byte 8 16) (reg raw))))
          ((te 3) (case (reg kind)
                    (0 (ldb (byte 8 24) (reg raw)))
                    (1 (if (and (= aem 1) (= (reg raw) 0)) 0 ta0))
                    (t (if (logbitp 15 (reg raw)) ta1 (if (and (= aem 1) (= (logand (reg raw) #x7FFF) 0)) 0 ta0)))))))

(defgspixel4 filter #x1C TEX1 "LINEAR: one of the four texels by its share, and with the last the sum as the texel"
  (let ((w (* (if (= du 1) (reg fu) (- 16 (reg fu))) (if (= dv 1) (reg fv) (- 16 (reg fv))))))
    (declare (type (unsigned-byte 32) w))
    ;; DU and DV are the stage's own: one of the two is left
    (if (= (+ du dv) 2)
        (set-registers ((te i 4) (wrap 8 (ash (+ (reg sum i) (* w (reg te i))) -8))))
        (set-registers ((sum i 4) (wrap 16 (+ (if (= (+ du dv) 0) 0 (reg sum i)) (* w (reg te i)))))))))

(defgspixel tfx #x20 TEX0 "the texture function: 0 modulate, 1 decal, 2 highlight, 3 highlight2; TCC: the texel's alpha counts"
  (set-registers ((c i 3) (case tfx
                     (0 (min 255 (ash (* (reg c i) (reg te i)) -7)))
                     (1 (reg te i))
                     (t (min 255 (+ (ash (* (reg c i) (reg te i)) -7) (reg c 3))))))
          ((c 3) (if (= tcc 0)
                     (reg c 3)
                     (case tfx
                       (0 (min 255 (ash (* (reg c 3) (reg te 3)) -7)))
                       (2 (min 255 (+ (reg te 3) (reg c 3))))
                       (t (reg te 3)))))))

(defgspixel fog #x21 FOGCOL "towards the fog's colour: (F C + (255 - F) FOGCOL) >> 8"
  (set-registers ((c 0) (wrap 8 (ash (+ (* (reg f) (reg c 0)) (* (- 255 (reg f)) fcr)) -8)))
          ((c 1) (wrap 8 (ash (+ (* (reg f) (reg c 1)) (* (- 255 (reg f)) fcg)) -8)))
          ((c 2) (wrap 8 (ash (+ (* (reg f) (reg c 2)) (* (- 255 (reg f)) fcb)) -8)))))

;;; ---- the tests ---------------------------------------------------------------------------------------

(defgspixel atest #x28 TEST "the alpha test, and what AFAIL still writes: 0 nothing, 1 the colour, 2 the depth, 3 R G B"
  (let ((pass (if (or (= ate 0)
                      (case atst
                        (0 nil) (1 t) (2 (< (reg c 3) alpha-ref)) (3 (<= (reg c 3) alpha-ref)) (4 (= (reg c 3) alpha-ref))
                        (5 (>= (reg c 3) alpha-ref)) (6 (> (reg c 3) alpha-ref)) (t (/= (reg c 3) alpha-ref))))
                  1 0)))
    (declare (type (unsigned-byte 1) pass))
    (set-registers (keep (if (or (= pass 1) (/= afail 0)) (reg keep) 0))
            (wz (if (or (= pass 1) (= afail 2)) (reg wz) 0))
            (wc (if (or (= pass 1) (/= afail 2)) (reg wc) 0))
            (wa (if (or (= pass 1) (/= afail 3)) (reg wa) 0)))))

(defgspixel fload #x29 FRAME "the target's pixel: as stored, and as R G B A (a 24-bit one's alpha is 80h)"
  (let ((d (gs-place-read target psm (* 32 fbp) fbw (logand (reg x) 2047) (logand (reg y) 2047))))
    (declare (type (unsigned-byte 32) d))
    (set-registers (dst d)
            (fw fbw)
            (dbit (case psm (#x01 2) ((#x02 #x0A) (ldb (byte 1 15) d)) (t (ldb (byte 1 31) d))))
            ((dc 0) (case psm ((#x02 #x0A #x32 #x3A) (ash (ldb (byte 5 0) d) 3)) (t (ldb (byte 8 0) d))))
            ((dc 1) (case psm ((#x02 #x0A #x32 #x3A) (ash (ldb (byte 5 5) d) 3)) (t (ldb (byte 8 8) d))))
            ((dc 2) (case psm ((#x02 #x0A #x32 #x3A) (ash (ldb (byte 5 10) d) 3)) (t (ldb (byte 8 16) d))))
            ((dc 3) (case psm
                      ((#x02 #x0A #x32 #x3A) (ash (ldb (byte 1 15) d) 7)) ((#x01 #x31) #x80) (t (ldb (byte 8 24) d)))))))

(defgspixel date #x2A TEST "the destination alpha test: a target with an alpha passes where its top bit is DATM"
  (set-registers (keep (if (and (= date 1) (/= (reg dbit) 2) (/= (reg dbit) datm)) 0 (reg keep)))))

(defgspixel zload #x2B ZBUF "the depth held to what ZBUF's format keeps, and the one there; ZMSK: none is written"
  (let ((form (logior #x30 psm)))
    (declare (type (unsigned-byte 8) form))
    (set-registers (z (case form (#x30 (reg z)) (#x31 (min (reg z) #xFFFFFF)) (t (min (reg z) #xFFFF))))
            (zd (gs-place-read depth form (* 32 zbp) (reg fw) (logand (reg x) 2047) (logand (reg y) 2047)))
            (wz (if (= zmsk 1) 0 (reg wz))))))

(defgspixel ztest #x2C TEST "the depth test: never, always, not farther, nearer"
  (set-registers (keep (if (case ztst (0 nil) (1 t) (2 (>= (reg z) (reg zd))) (t (> (reg z) (reg zd)))) (reg keep) 0))))

;;; ---- the colour written ------------------------------------------------------------------------------

(defgspixel pabe #x30 PABE "blended only where the source alpha's top bit is set"
  (set-registers (mix (if (and (= pabe 1) (< (reg c 3) 128)) 0 (reg mix)))))

(defmacro gs-side (k i) "ALPHA's A, B or D: the source's channel I, the target's, or 0" `(case ,k (0 (reg c ,i)) (1 (reg dc ,i)) (t 0)))

(defgspixel blend #x31 ALPHA "((A - B) * C >> 7) + D, not held to 8 bits yet"
  (let ((k (case c (0 (reg c 3)) (1 (reg dc 3)) (t fix))))
    (declare (type (unsigned-byte 8) k))
    (set-registers ((o i 3) (if (= (reg mix) 1)
                         (wrap 32 (+ (ash (* (- (gs-side a i) (gs-side b i)) k) -7) (gs-side d i)))
                         (reg c i))))))

(defgspixel plain #x32 PRIM "no blending (ABE 0): the colour as it is"
  (set-registers ((o i 3) (reg c i))))

(defgspixel dither #x33 DIMX "the dither matrix's value for the pixel's place, signed 3 bits: two of its rows are 32 bits"
  (let* ((rows (if (= (logand (reg y) 2) 0) (ldb (byte 32 0) insn) (ldb (byte 32 32) insn)))
         (m (logand (ash rows (- (+ (* 16 (logand (reg y) 1)) (* 4 (logand (reg x) 3))))) 7)))
    (declare (type (unsigned-byte 32) rows) (type (unsigned-byte 3) m))
    (set-registers ((o i 3) (wrap 32 (+ (reg o i) (if (>= m 4) (- m 8) m)))))))

(defgspixel colclamp #x34 COLCLAMP "back to 8 bits: held at 0 and 255, or wrapped"
  (set-registers ((c i 3) (if (= clamp 1) (satu 8 (sext 32 (reg o i))) (logand (reg o i) 255)))))

(defgspixel fba #x35 FBA "the stored alpha's top bit set"
  (set-registers ((c 3) (if (= fba 1) (logior (reg c 3) #x80) (reg c 3)))))

;;; ---- the stores --------------------------------------------------------------------------------------

(defgspixel zstore #x38 ZBUF "the depth"
  (let ((form (logior #x30 psm)))
    (declare (type (unsigned-byte 8) form))
    (gs-place-write (and (= (reg keep) 1) (= (reg wz) 1))
                    depth form (* 32 zbp) (reg fw) (logand (reg x) 2047) (logand (reg y) 2047) (reg z))))

(defgspixel fstore #x39 FRAME
    "the colour as the target's format keeps it; the bits of FBMSK, and the alpha where only R G B is written, stay"
  (let* ((o (logior (reg c 0) (ash (reg c 1) 8) (ash (reg c 2) 16) (ash (reg c 3) 24)))
         ;; AFAIL's R G B alone is a rule of the 32-bit formats ([PCSX2] GSRegs.h GetAFAIL)
         (stay (if (and (= (reg wa) 0) (= (logand psm 15) 0)) (logior fbmsk #xFF000000) fbmsk))
         (new (case psm ((#x02 #x0A) (gs-pack16 o)) (t o)))
         (old (case psm ((#x02 #x0A) (gs-pack16 stay)) (t stay))))
    (declare (type (unsigned-byte 32) o stay new old))
    (gs-place-write (and (= (reg keep) 1) (= (reg wc) 1))
                    target psm (* 32 fbp) fbw (logand (reg x) 2047) (logand (reg y) 2047)
                    (logior (logand (reg dst) old) (logand new (wrap 32 (lognot old)))))))

;;; ---- what a primitive gives the pixel -----------------------------------------------------------------
;;; PRIM is the word of most: a primitive's type chooses its stages, and only BEGIN reads it once more.

(defmacro gs-kicked (file)
  "FILE's of the vertex that kicked, the last of them"
  `(case prim (0 (reg ,file 0)) ((1 2 6) (reg ,file 1)) (t (reg ,file 2))))
(defgspixel begin #x40 PRIM "what the vertex that kicked gives every pixel alike, and nothing tested yet"
  (let ((rgba (gs-kicked vc)))
    (declare (type (unsigned-byte 32) rgba))
    (set-registers (z (gs-kicked vz)) (f (gs-kicked vf)) (u (gs-kicked vu)) (v (gs-kicked vv))
                   ((c 0) (ldb (byte 8 0) rgba)) ((c 1) (ldb (byte 8 8) rgba)) ((c 2) (ldb (byte 8 16) rgba)) ((c 3) (ldb (byte 8 24) rgba))
                   (keep 1) (wc 1) (wa 1) (wz 1) (mix 1))))

(defgspixel cover #x41 PRIM "is the pixel one of those that its row covers? For who tries others as well"
  (set-registers (keep (if (and (<= (sext 32 (reg first)) (sext 32 (reg x))) (< (sext 32 (reg x)) (sext 32 (reg past)))) (reg keep) 0))))

;;; A value at pixel X of row Y is the quotient of whole numbers N / WHOLE, rounded down, N linear in X and Y. SET-UP has divided: the
;;; steps to the right and down and what stands at (0, 0) are each a whole part and a rest below WHOLE. ROW has added Y's. What
;;; is left is floor((AR + ARX X) / WHOLE), and 32 bits give it exactly:
;;;
;;;   PART = AF + AFX X              the same in 18 bits of fraction. What it is the sum of was rounded up, each by at most one
;;;                                  unit, so it is above the true quotient, by at most 1 + X + Y units: 2^13 of the 2^18 that
;;;                                  make one. So EST, its whole part, is the quotient or one more, never two, and one more
;;;                                  only where its fraction is below 2^13
;;;   REST = AR + ARX X - EST WHOLE  there it is within WHOLE / 2^5 of 0, and below 0 exactly where EST is one more. WHOLE is below
;;;                                  2^32, so the 32 bits of REST have its sign, whatever was cut above them
;;;
;;; isel_gsplane (tests/isel/gsplane.lisp) has the solver prove each step for every WHOLE below 2^32 and X + Y below 2^13: a picture
;;; has 2048 pixels each way, and a line up to 8191 steps in one row. Twice a triangle's area is at most the square that its
;;; vertices' 16 bits span.

(defmacro gs-quotient (whole part rest by)
  "WHOLE + floor(REST / BY) in 32 bits, PART the quotient in 18 bits of fraction, rounded up as said above"
  `(let* ((part (wrap 32 ,part)) (est (ash part -18)) (rest (wrap 32 (- ,rest (* est ,by)))))
     (declare (type (unsigned-byte 32) part rest) (type (unsigned-byte 14) est))
     (wrap 32 (- (+ ,whole est) (if (< (logand part #x3FFFF) 8192) (ash rest -31) 0)))))

(defmacro gs-steps () "the pixel's place in its row" '(wrap 13 (reg x)))

(defmacro gs-value (n)
  "value N at the pixel, in 32 bits"
  `(gs-quotient (+ (reg aq ,n) (* (reg aqx ,n) (gs-steps))) (+ (reg af ,n) (* (reg afx ,n) (gs-steps)))
                (+ (reg ar ,n) (* (reg arx ,n) (gs-steps))) (reg whole)))

(defgspixel depth #x42 PRIM "the depth across a triangle, or along a line"
  (set-registers (z (gs-value 0))))

(defgspixel gouraud #x43 PRIM "a triangle's colour (IIP 1)"
  (set-registers ((c 0) (wrap 8 (gs-value 1))) ((c 1) (wrap 8 (gs-value 2))) ((c 2) (wrap 8 (gs-value 3))) ((c 3) (wrap 8 (gs-value 4)))))

(defgspixel across #x44 PRIM "U in whole sixteenths of a texel (FST 1)"
  (set-registers (u (gs-value 5))))
(defgspixel down #x45 PRIM "V; a sprite's by S and T is the same all over a row, which has worked it out"
  (set-registers (v (gs-value 6))))

;;; What has the vertices' weights is worked out in floats of 32 bits, step by step in one order: another one would round
;;; otherwise. Each is the bits of a float (src/core/float.lisp).

(defmacro gs-f+ (a b) `(fadd :f32 :rne ,a ,b))
(defmacro gs-f- (a b) `(fsub :f32 :rne ,a ,b))
(defmacro gs-f* (a b) `(fmul :f32 :rne ,a ,b))
(defmacro gs-f/ (a b) `(fdiv :f32 :rne ,a ,b))
(defmacro gs-f (i) "the whole number I" `(int-to-f :f32 :rne ,i))
(defmacro gs-ffloor (a)
  "A rounded down, held to 32 bits; 0 for what is no number"
  `(fcvt-to-int :f32 :rtz (fround-int :f32 :rdn ,a) -2147483648 2147483647))
(defmacro gs-fweighed (file)
  "FILE's three by the vertices' weights"
  `(gs-f+ (gs-f+ (gs-f* (reg w 0) (reg ,file 0)) (gs-f* (reg w 1) (reg ,file 1))) (gs-f* (reg w 2) (reg ,file 2))))
(defmacro gs-ftexel (a)
  "a texture coordinate A, rounded down: past 2^30 either way it is held there, so that CLAMP's mode decides the texel as for
   any other past the texture"
  `(wrap 32 (max -1073741824 (min 1073741824 (gs-ffloor ,a)))))
(defmacro gs-fsize (n) "how many sixteenths of a texel a texture of 2^N has" `(gs-f (ash 16 (min 10 ,n))))

(defgspixel-each (weigh n 3) #x48 PRIM "vertex N's weight: its area of a triangle; a sprite's right side has weight 1's"
  (set-registers ((w n) (gs-f/ (gs-f (wrap 32 (+ (reg ew n) (* (reg ewx n) (gs-steps))))) (gs-f (reg whole))))))

(defgspixel stride #x4B PRIM "the weights of a line's two ends at the pixel's step"
  (let ((w1 (gs-f/ (gs-f (reg x)) (gs-f (reg whole)))))
    (declare (type (unsigned-byte 32) w1))
    (set-registers ((w 0) (gs-f- #x3F800000 w1)) ((w 1) w1) ((w 2) 0))))

(defgspixel haze #x4C PRIM "a triangle's fog coefficient (FGE)"
  (set-registers (f (max 0 (min 255 (gs-ffloor (gs-fweighed ff)))))))

(defmacro gs-end (k i) "channel I of a line's end K" `(ldb (byte 8 ,(* 8 i)) (reg vc ,k)))
(defmacro gs-shaded (i)
  `(max 0 (min 255 (gs-ffloor (gs-f+ (gs-f (gs-end 0 ,i)) (gs-f* (reg w 1) (gs-f (- (gs-end 1 ,i) (gs-end 0 ,i)))))))))
(defgspixel shaded #x4D PRIM "a line's colour (IIP 1): from one end by the other's difference, so that two ends of one colour give exactly it"
  (set-registers ((c 0) (gs-shaded 0)) ((c 1) (gs-shaded 1)) ((c 2) (gs-shaded 2)) ((c 3) (gs-shaded 3))))

(defgspixel along #x4E PRIM "a line's U and V (FST 1)"
  (set-registers (u (wrap 32 (gs-ffloor (gs-fweighed fs)))) (v (wrap 32 (gs-ffloor (gs-fweighed ft))))))

(defgspixel project #x4F TEX0 "S / Q and T / Q (FST 0) in sixteenths of a texel; a Q of 0 gives the first"
  (let* ((q (gs-fweighed fq)) (none (feq :f32 q 0)))
    (declare (type (unsigned-byte 32) q) (type (unsigned-byte 1) none))
    (set-registers (u (if (= none 1) 0 (gs-ftexel (gs-f* (gs-f/ (gs-fweighed fs) q) (gs-fsize tw)))))
                   (v (if (= none 1) 0 (gs-ftexel (gs-f* (gs-f/ (gs-fweighed ft) q) (gs-fsize th))))))))

(defgspixel stretch #x50 TEX0 "a sprite's S / Q, from its left side to its right one"
  (set-registers (u (gs-ftexel (gs-f* (gs-f+ (reg fs 0) (gs-f* (reg fs 1) (reg w 1))) (gs-fsize tw))))))

(defmacro gs-stepped (file)
  "a line's X or Y at the step: a vertex's is a 16-bit number less another, so 17 bits hold it"
  (let ((from `(sext 17 (wrap 17 (reg ,file 0)))) (to `(sext 17 (wrap 17 (reg ,file 1)))))
    `(wrap 32 (ash (sext 32 (wrap 32 (+ ,from (gs-ffloor (gs-f* (reg w 1) (gs-f (- ,to ,from)))) 8))) -4))))
(defgspixel place #x51 PRIM "where a line's step lies: the pixel whose corner is nearest"
  (set-registers (x (gs-stepped vx)) (y (gs-stepped vy))))

(defun gs-pixel-unassigned (p stage value)
  "a stage of no instruction, which no program of GS-PIXEL-PROGRAM's has: counted with the unknown register writes"
  (declare (type gsm p) (type (unsigned-byte 8) stage) (type (unsigned-byte 64) value) (ignore stage value))
  (setf (gsm-unknown p) (wrap 32 (+ (gsm-unknown p) 1)))
  nil)

(define-executor gs-pixel-step gs-pixel :illegal gs-pixel-unassigned :parts ((stage 8) (value 64)))

;;; ---- a drawing state's program -----------------------------------------------------------------------

(deftype gs-program () '(simple-array (unsigned-byte 128) (48)))
(declaim (type gs-program *gs-pixel-program*))
;; 48 is more than any program has
(defvar *gs-pixel-program* (make-array 48 :element-type '(unsigned-byte 128) :initial-element 0) "the words of a pixel's program")

(defmacro gs-stage (isa name) "the number of the stage NAME of ISA" (ash (insn-match (find-insn isa name)) -64))

(defun gs-pixel-program (g attr others)
  "the program of a primitive of attributes ATTR, from the registers of its context and what its set-up said of it, into
   *GS-PIXEL-PROGRAM* -> its words. A stage that its register switches off is left out. OTHERS 1: pixels are tried that the
   row does not cover"
  (declare (type gsm g) (type (unsigned-byte 32) attr) (type (unsigned-byte 1) others))
  (let* ((n 0) (ctx (gs-field PRIM ctxt attr)) (tex0 (greg tex0 ctx)) (tex1 (greg tex1 ctx)) (test (greg test ctx))
         (frame (greg frame ctx)) (fpsm (gs-field FRAME psm frame)) (zte (gs-field TEST zte test))
         (triangle nil) (sprite nil) (line nil) (kind (gs-field PRIM prim attr))
         (gouraud (= (gs-field PRIM iip attr) 1)) (textured (= (gs-field PRIM tme attr) 1)) (uv (= (gs-field PRIM fst attr) 1))
         (fogged (= (gs-field PRIM fge attr) 1)))
    (declare (type (unsigned-byte 32) n))
    (setq triangle (<= 3 kind 5) sprite (= kind 6) line (<= 1 kind 2))
    (macrolet ((stage (name value)
                 `(setf (aref *gs-pixel-program* n) (logior ,(insn-match (find-insn 'gs-pixel name)) (the (unsigned-byte 64) ,value))
                        n (+ n 1)))
               (texel (k)
                 `(progn (stage ,(intern (format nil "CLAMP~D" k) :isa.gs) (greg clamp ctx))
                         (if (= (gsm-owned g) 1) (stage texel-before tex0) (stage texel tex0))
                         (stage texa (greg texa)))))
      (stage begin attr)
      (when (= others 1) (stage cover attr))
      ;; what differs from pixel to pixel in it
      (when (and triangle (or fogged (and textured (not uv)))) (stage weigh0 attr) (stage weigh1 attr) (stage weigh2 attr))
      (when (and sprite textured (not uv)) (stage weigh1 attr))
      (when line (stage stride attr))
      (when (and (or triangle line) (= zte 1)) (stage depth attr))
      (when (and gouraud triangle) (stage gouraud attr))
      (when (and gouraud line) (stage shaded attr))
      (when (and fogged triangle) (stage haze attr))
      (when textured
        (when (and uv (or triangle sprite)) (stage across attr))
        (when (or (and uv triangle) sprite) (stage down attr))
        (when (and uv line) (stage along attr))
        (when (and (not uv) (or triangle line)) (stage project tex0))
        (when (and (not uv) sprite) (stage stretch tex0)))
      ;; the row has cut the others to the scissor
      (when line (stage place attr) (stage scissor (greg scissor ctx)))
      (when (>= (gs-field SCANMSK msk (greg scanmsk)) 2) (stage scanmsk (greg scanmsk)))
      (when textured
        (stage texsize tex0) (stage texpoint tex1)
        (if (= (gs-field TEX1 mmag tex1) 0)
            (texel 0)
            (progn (texel 0) (stage filter0 tex1) (texel 1) (stage filter1 tex1)
                   (texel 2) (stage filter2 tex1) (texel 3) (stage filter3 tex1)))
        (stage tfx tex0))
      (when fogged (stage fog (greg fogcol)))
      (when (= (gs-field TEST ate test) 1) (stage atest test))
      (stage fload frame)
      (when (= (gs-field TEST date test) 1) (stage date test))
      (when (= zte 1) (stage zload (greg zbuf ctx)) (stage ztest test))
      (if (= (gs-field PRIM abe attr) 0)
          (stage plain attr)
          (progn (when (= (gs-field PABE pabe (greg pabe)) 1) (stage pabe (greg pabe)))
                 (stage blend (greg alpha ctx))))
      ;; DIMX is for the 16-bit formats of a colour alone
      (when (and (= (gs-field DTHE dthe (greg dthe)) 1) (or (= fpsm #x02) (= fpsm #x0A))) (stage dither (greg dimx)))
      (stage colclamp (greg colclamp))
      (when (= (gs-field FBA fba (greg fba ctx)) 1) (stage fba (greg fba ctx)))
      (when (= zte 1) (stage zstore (greg zbuf ctx)))
      (stage fstore frame))
    n))
