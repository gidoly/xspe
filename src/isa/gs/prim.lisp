;;;; prim.lisp - a GS primitive as instructions: what is worked out once for it, and once for each of its rows; and its drawing by them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Which pixels a primitive covers and what they are given is said in three programs of instructions, one for each
;;;; rate, each an ISA of its own, on one state (GSM, state.lisp):
;;;;
;;;;   GS-SETUP   once a primitive: from its vertices, its rows (Y0 to Y1) and columns (X0 to X1), a triangle's edges, and
;;;;              its values as planes
;;;;   GS-ROW     once a row Y: the pixels it covers there (FIRST to PAST), and each value at the first of them
;;;;   GS-PIXEL   once a pixel: the values there, then the pixel's own rules (pixel.lisp)
;;;;
;;;; What a slower rate writes, a faster one reads, by the registers' names. SET-UP and ROW run on the processor, in
;;;; numbers of any width; a graph is made of GS-PIXEL alone. A word is a stage's number above the register that rules
;;;; it, as a pixel's is: PRIM for most, whose type chooses the stages (GS-SETUP-PROGRAM, GS-ROW-PROGRAM).
;;;;
;;;; The rules:
;;;;
;;;;   - A pixel is covered when its top left corner, (16 X, 16 Y) in the vertices' sixteenths, is on the right hand of
;;;;     all three edges of a triangle, or on a top or left one. In a row, an edge that runs down bounds the last pixel, and
;;;;     one that runs up the first: a quotient by 16 times the edge's height of a number linear in Y. SET-UP divides once;
;;;;     ROW adds quotients and remainders in 32 bits, since a remainder is below EM, EM below 2^21 and Y below 2^11.
;;;;   - A sprite covers the corners from its left and top side on to before its right and bottom one. A point is the pixel
;;;;     whose corner is nearest. A line is as many steps as it has whole pixels along its longer way, the last one left
;;;;     out: one row, whose X counts them, and the pixel's program finds where each lies (PLACE).
;;;;   - A triangle's value is V0 + (E1 (V1 - V0) + E2 (V2 - V0)) / WHOLE rounded down, E1 and E2 the pixel's areas with the
;;;;     edges beside the other two vertices and WHOLE the triangle's own. That is linear in X and Y over WHOLE, and so are
;;;;     a sprite's U and V, over its width times its height, and a line's depth over its steps: SET-UP and ROW divide, and
;;;;     the pixel has an exact way to the last quotient in 32 bits (pixel.lisp, GS-VALUE).
;;;;   - The fog, S, T and Q are weighed by the vertices in floats: a weight is E / WHOLE, both floats by then.
;;;;
;;;; The pixel's 32 bits hold a WHOLE below 2^31, a triangle of about 2900 pixels each way. One that runs farther off the
;;;; picture is WIDE: ROW gives it runs of one pixel, whose values and weights it has worked out to the end. A run has 2048
;;;; pixels at most otherwise. FROM is where it goes on, and MORE says that it does.
;;;;
;;;; Not described, for want of a source: antialiasing (AA1) and the exact line rules (draw.lisp).

(in-package :isa.gs)

(defmacro defgsprim (isa name stage reg doc &body body)
  "the instruction NAME of ISA's stage STAGE, its word general register REG's; NAME as (name K N): name0 ... at N stages
   from STAGE on, K their number in BODY"
  (let ((e (insn-encoding (gs-reg-insn reg))))
    (flet ((one (name stage body) `(definsn ,isa ,name ,(format nil "~8,'0B~A" stage (subseq e (position #\Space e))) (:doc ,doc) ,@body)))
      (if (consp name)
          `(progn ,@(loop for k below (third name) collect (one (intern (format nil "~A~D" (first name) k) :isa.gs) (+ stage k) (subst k (second name) body))))
          (one name stage body)))))

(defmacro gs-signed (file &rest n) `(sext 32 (reg ,file ,@n)))
(defmacro gs-ceil (a) "sixteenths A in whole pixels, rounded up" `(wrap 32 (ash (+ ,a 15) -4)))

;;; ---- set-up: which pixels ----------------------------------------------------------------------------

(defgsprim gs-setup wind 0 PRIM "a triangle: the order of its vertices, its area, and its rows, none without an area"
  (let* ((ax (gs-signed vx 0)) (ay (gs-signed vy 0)) (bx (gs-signed vx 1)) (by (gs-signed vy 1)) (cx (gs-signed vx 2)) (cy (gs-signed vy 2))
         (a (- (* (- bx ax) (- cy ay)) (* (- by ay) (- cx ax)))) (top (min ay by cy)) (wide (if (>= (abs a) #x80000000) 1 0)))
    (declare (type (signed-byte 32) ax ay bx by cx cy top) (type (signed-byte 64) a) (type (unsigned-byte 1) wide))
    (set-registers (i1 (if (< a 0) 2 1)) (i2 (if (< a 0) 1 2)) (whole (max 1 (abs a))) (wide wide) (area (if (= wide 1) 1 (max 1 (abs a))))
                   (x0 0) (x1 2048) (y0 (gs-ceil top)) (y1 (gs-ceil (if (= a 0) top (max ay by cy)))))))

(defgsprim gs-setup (edge k 3) 1 PRIM "edge K, from a vertex to the next: 1 to 2, 2 to 0, 0 to 1"
  (let* ((a (case k (0 (reg i1)) (1 (reg i2)) (t 0))) (b (case k (0 (reg i2)) (1 0) (t (reg i1))))
         (ax (gs-signed vx a)) (ay (gs-signed vy a)) (dx (- (gs-signed vx b) ax)) (dy (- (gs-signed vy b) ay))
         (m (if (= dy 0) 1 (* 16 (abs dy))))
         ;; down: X M <= DX (16 Y - AY) + DY AX - 1, the pixels on the edge not its own. Up: X M >= DX (AY - 16 Y) - DY AX,
         ;; rounded up, those on it its own. A level one bounds no pixel of a row, and WIND's rows have its rule
         (n (if (> dy 0) (- (* dy ax) (* dx ay) 1) (+ (* dx ay) (- (* dy ax)) m -1)))
         (ny (if (> dy 0) (* 16 dx) (* -16 dx))) (q (floor n m)) (qy (floor ny m)))
    (declare (type (unsigned-byte 2) a b) (type (signed-byte 32) ax ay dx dy m ny) (type (signed-byte 64) n q qy))
    (set-registers ((side k) (if (> dy 0) 2 (if (< dy 0) 1 0))) ((em k) m) ((eq k) (wrap 32 q)) ((er k) (wrap 32 (- n (* q m))))
                   ((eqy k) (wrap 32 qy)) ((ery k) (wrap 32 (- ny (* qy m)))))))

(defmacro gs-with-sides (&body body)
  "BODY with a sprite's left, right, top and bottom vertex L, R, TOP and LOW, and its size DX and DY in sixteenths, 1 at least"
  `(let* ((l (if (> (gs-signed vx 0) (gs-signed vx 1)) 1 0)) (r (- 1 l)) (top (if (> (gs-signed vy 0) (gs-signed vy 1)) 1 0)) (low (- 1 top))
          (dx (max 1 (- (gs-signed vx r) (gs-signed vx l)))) (dy (max 1 (- (gs-signed vy low) (gs-signed vy top)))))
     (declare (type (unsigned-byte 1) l r top low) (type (unsigned-byte 32) dx dy) (ignorable l r top low dx dy))
     ,@body))

(defgsprim gs-setup box 4 PRIM "a sprite: the corners from its left and top side on to before the others"
  (gs-with-sides
    (set-registers (x0 (gs-ceil (gs-signed vx l))) (x1 (gs-ceil (gs-signed vx r))) (y0 (gs-ceil (gs-signed vy top))) (y1 (gs-ceil (gs-signed vy low)))
                   (whole 1) (wide 0) (area 1))))

(defgsprim gs-setup dot 5 PRIM "a point: the pixel whose corner is nearest"
  (let ((x (ash (+ (gs-signed vx 0) 8) -4)) (y (ash (+ (gs-signed vy 0) 8) -4)))
    (declare (type (signed-byte 32) x y))
    (set-registers (x0 (wrap 32 x)) (x1 (wrap 32 (+ x 1))) (y0 (wrap 32 y)) (y1 (wrap 32 (+ y 1))) (whole 1) (wide 0) (area 1))))

(defgsprim gs-setup ends 6 PRIM "a line: its steps, as the pixels of one row; the end that kicked is vertex 1 and 2"
  (let* ((dx (abs (- (gs-signed vx 1) (gs-signed vx 0)))) (dy (abs (- (gs-signed vy 1) (gs-signed vy 0)))) (n (max 1 (ash (max dx dy) -4))))
    (declare (type (unsigned-byte 32) dx dy) (type (unsigned-byte 28) n))
    (set-registers (i1 1) (i2 1) (x0 0) (x1 n) (y0 0) (y1 1) (whole n) (wide 0) (area n))))

(defgsprim gs-setup clip 7 SCISSOR "the rows and columns that the scissor leaves"
  (set-registers (x0 (wrap 32 (max scax0 (gs-signed x0)))) (x1 (wrap 32 (min (+ scax1 1) (gs-signed x1))))
                 (y0 (wrap 32 (max scay0 (gs-signed y0)))) (y1 (wrap 32 (min (+ scay1 1) (gs-signed y1))))))

;;; ---- set-up: the values ------------------------------------------------------------------------------

(defmacro gs-vertex-value (n i)
  "value N (0 the depth, 1 to 4 the colour's R G B A, 5 and 6 U and V) of vertex I"
  (case n (0 `(reg vz ,i)) (5 `(reg vu ,i)) (6 `(reg vv ,i)) (t `(ldb (byte 8 ,(* 8 (- n 1))) (reg vc ,i)))))

(defmacro gs-set-plane (n v0 sx sy x y)
  "value N is V0 at the place (X, Y) in sixteenths, and SX and SY more over WHOLE for each to the right and down"
  `(let* ((sx ,sx) (sy ,sy) (whole (reg whole))
          (v (- (* (the (signed-byte 128) ,v0) whole) (* (the (signed-byte 128) sx) ,x) (* (the (signed-byte 128) sy) ,y)))
          (q (floor v whole)) (qx (floor (* 16 sx) whole)) (qy (floor (* 16 sy) whole)) (rx (- (* 16 sx) (* qx whole))))
     (declare (type (signed-byte 64) sx sy qx qy rx) (type (unsigned-byte 63) whole) (type (signed-byte 128) v q))
     (set-registers ((pq ,n) (wrap 32 q)) ((pr ,n) (wrap 64 (- v (* q whole)))) ((pqy ,n) (wrap 32 qy)) ((pry ,n) (wrap 64 (- (* 16 sy) (* qy whole))))
                    ((prx ,n) (wrap 64 rx)) ((aqx ,n) (wrap 32 qx)) ((arx ,n) (wrap 31 rx)) ((afx ,n) (+ 1 (floor (* rx 1048576) whole))))))

(defgsprim gs-setup (plane n 7) 8 PRIM "value N across a triangle"
  (let* ((i1 (reg i1)) (i2 (reg i2)) (x0 (gs-signed vx 0)) (y0 (gs-signed vy 0)) (v0 (gs-vertex-value n 0))
         (x1 (- (gs-signed vx i1) x0)) (y1 (- (gs-signed vy i1) y0)) (x2 (- (gs-signed vx i2) x0)) (y2 (- (gs-signed vy i2) y0))
         (d1 (- (gs-vertex-value n i1) v0)) (d2 (- (gs-vertex-value n i2) v0)))
    (declare (type (unsigned-byte 2) i1 i2) (type (unsigned-byte 32) v0) (type (signed-byte 32) x0 y0 x1 y1 x2 y2) (type (signed-byte 64) d1 d2))
    ;; the pixel's areas with the edges 2 to 0 and 0 to 1 are Y2 (X - X0) - X2 (Y - Y0) and X1 (Y - Y0) - Y1 (X - X0)
    (gs-set-plane n v0 (- (* y2 d1) (* y1 d2)) (- (* x1 d2) (* x2 d1)) x0 y0)))

(defgsprim gs-setup size 15 PRIM "a sprite's width times its height, which its U and V are quotients by"
  (gs-with-sides
    (let* ((whole (* dx dy)) (wide (if (>= whole #x80000000) 1 0)))
      (declare (type (unsigned-byte 63) whole) (type (unsigned-byte 1) wide))
      (set-registers (whole whole) (wide wide) (area (if (= wide 1) 1 whole))))))
(defgsprim gs-setup side-u 16 PRIM "U from a sprite's left side to its right one"
  (gs-with-sides
    (let ((d (- (gs-vertex-value 5 r) (gs-vertex-value 5 l))))
      (declare (type (signed-byte 32) d))
      (gs-set-plane 5 (gs-vertex-value 5 l) (* (the (signed-byte 64) d) dy) 0 (gs-signed vx l) 0))))
(defgsprim gs-setup side-v 17 PRIM "V from its top to its bottom"
  (gs-with-sides
    (let ((d (- (gs-vertex-value 6 low) (gs-vertex-value 6 top))))
      (declare (type (signed-byte 32) d))
      (gs-set-plane 6 (gs-vertex-value 6 top) 0 (* (the (signed-byte 64) d) dx) 0 (gs-signed vy top)))))

(defgsprim gs-setup slope 18 PRIM "the depth along a line, a step 16 sixteenths"
  (let* ((v0 (gs-vertex-value 0 0)) (d (- (gs-vertex-value 0 1) v0)) (whole (reg whole)) (qx (floor d whole)) (rx (- d (* qx whole))))
    (declare (type (unsigned-byte 32) v0) (type (signed-byte 64) d qx rx) (type (unsigned-byte 63) whole))
    (set-registers ((pq 0) v0) ((pr 0) 0) ((pqy 0) 0) ((pry 0) 0) ((prx 0) (wrap 64 rx)) ((aqx 0) (wrap 32 qx)) ((arx 0) (wrap 31 rx))
                   ((afx 0) (+ 1 (floor (* rx 1048576) whole))))))

;;; ---- set-up: what is weighed in floats ---------------------------------------------------------------

(defgsprim gs-setup (weight k 3) 19 PRIM "vertex K's weight: the pixel's area with the edge across from it, EDGE's own"
  (let* ((a (case k (0 (reg i1)) (1 (reg i2)) (t 0))) (b (case k (0 (reg i2)) (1 0) (t (reg i1))))
         (ax (gs-signed vx a)) (ay (gs-signed vy a)) (dx (- (gs-signed vx b) ax)) (dy (- (gs-signed vy b) ay)))
    (declare (type (unsigned-byte 2) a b) (type (signed-byte 32) ax ay dx dy))
    (set-registers ((ep k) (wrap 64 (- (* (the (signed-byte 64) dy) ax) (* (the (signed-byte 64) dx) ay)))) ((ewx k) (wrap 32 (* -16 dy)))
                   ((epy k) (wrap 64 (* (the (signed-byte 64) 16) dx))))))

(defmacro gs-by-weight (file form)
  "FILE's three are FORM, I the vertex that has the weight"
  `(set-registers ,@(loop for k below 3 for i in '(0 (reg i1) (reg i2)) collect `((,file ,k) ,(subst i 'i form)))))
(defgsprim gs-setup give-s 22 PRIM "the vertices' S" (gs-by-weight fs (f32-bits (reg vs i))))
(defgsprim gs-setup give-t 23 PRIM "their T" (gs-by-weight ft (f32-bits (reg vt i))))
(defgsprim gs-setup give-q 24 PRIM "their Q" (gs-by-weight fq (f32-bits (reg vq i))))
(defgsprim gs-setup give-fog 25 PRIM "their fog" (gs-by-weight ff (gs-f (reg vf i))))
(defgsprim gs-setup give-u 26 PRIM "a line's U, as S" (gs-by-weight fs (gs-f (reg vu i))))
(defgsprim gs-setup give-v 27 PRIM "a line's V, as T" (gs-by-weight ft (gs-f (reg vv i))))

(defgsprim gs-setup quotients 28 PRIM "a sprite's S / Q and T / Q, Q the vertex's that kicked and never below 10^-30; the weight of its right side"
  (gs-with-sides
    (let* ((kicked (f32-bits (reg vq 1))) (q (if (= (flt :f32 #x0DA24260 kicked) 1) kicked #x0DA24260))
           (s0 (gs-f/ (f32-bits (reg vs l)) q)) (s1 (gs-f/ (f32-bits (reg vs r)) q))
           (t0 (gs-f/ (f32-bits (reg vt top)) q)) (t1 (gs-f/ (f32-bits (reg vt low)) q)))
      (declare (type (unsigned-byte 32) kicked q s0 s1 t0 t1))
      (set-registers ((fs 0) s0) ((fs 1) (gs-f- s1 s0)) ((ft 0) t0) ((ft 1) (gs-f- t1 t0))
                     (whole dx) (area dx) ((ep 1) (wrap 64 (- (gs-signed vx l)))) ((ewx 1) 16) ((epy 1) 0)
                     ((aqx 6) 0) ((arx 6) 0) ((afx 6) 0)))))

;;; ---- a row -------------------------------------------------------------------------------------------

(defgsprim gs-row row 0 PRIM "the columns from the last run on, none in a row outside the primitive's"
  (let ((in (and (>= (gs-signed y) (gs-signed y0)) (< (gs-signed y) (gs-signed y1)))))
    (set-registers (first (if in (wrap 32 (max (gs-signed x0) (gs-signed from))) 0)) (past (if in (reg x1) 0)))))

(defgsprim gs-row (bound k 3) 1 PRIM "edge K's bound"
  (let ((b (wrap 32 (+ (reg eq k) (* (reg eqy k) (reg y)) (floor (wrap 32 (+ (reg er k) (* (reg ery k) (reg y)))) (reg em k))))))
    (declare (type (unsigned-byte 32) b))
    (set-registers (first (if (and (= (reg side k) 1) (> (sext 32 b) (gs-signed first))) b (reg first)))
                   (past (if (and (= (reg side k) 2) (< (sext 32 b) (gs-signed past))) (wrap 32 (+ b 1)) (reg past))))))

(defgsprim gs-row run 4 PRIM "a run's end: one pixel on in a wide one, else 2048, which the pixel's steps can count"
  (let* ((most (if (= (reg wide) 1) 1 2048)) (more (if (> (- (gs-signed past) (gs-signed first)) most) 1 0)))
    (declare (type (unsigned-byte 32) most) (type (unsigned-byte 1) more))
    (set-registers (more more) (past (if (= more 1) (wrap 32 (+ (reg first) most)) (reg past))))))

(defgsprim gs-row (value n 7) 5 PRIM "value N at the run's first pixel; a line has up to 8191 steps"
  (let* ((x (wrap 13 (reg first))) (y (wrap 11 (reg y))) (whole (reg whole))
         (rest (+ (reg pr n) (* (reg prx n) x) (* (reg pry n) y))) (q (floor rest whole)) (r (- rest (* q whole))))
    (declare (type (unsigned-byte 13) x y) (type (unsigned-byte 63) whole r) (type (unsigned-byte 64) rest q))
    (set-registers ((aq n) (wrap 32 (+ (reg pq n) (* (reg aqx n) x) (* (reg pqy n) y) q))) ((ar n) (if (= (reg wide) 1) 0 r))
                   ((af n) (+ 1 (floor (* r 1048576) whole))))))

(defmacro gs-weight-there (k)
  "vertex K's weight over WHOLE at the run's first pixel"
  `(sext 64 (wrap 64 (+ (reg ep ,k) (* (gs-signed ewx ,k) (the (signed-byte 64) (wrap 12 (reg first)))) (* (reg epy ,k) (wrap 11 (reg y)))))))
(defgsprim gs-row (weighed k 3) 12 PRIM "vertex K's weight there, which the pixel steps on from"
  (set-registers ((ew k) (wrap 32 (gs-weight-there k)))))
(defgsprim gs-row (all-weighed k 3) 15 PRIM "in a wide one, whose weights need more than 32 bits, the pixel's own"
  (let ((e (gs-weight-there k)))
    (declare (type (signed-byte 64) e))
    (set-registers ((w k) (gs-f/ (gs-f e) (gs-f (sext 64 (reg whole))))))))

(defgsprim gs-row level 18 TEX0 "a sprite's T / Q in the row, in sixteenths of a texel: value 6 of all its pixels"
  (gs-with-sides
    (let ((down (gs-f/ (gs-f (- (* 16 (gs-signed y)) (gs-signed vy top))) (gs-f dy))))
      (declare (type (unsigned-byte 32) down))
      (set-registers ((aq 6) (gs-ftexel (gs-f* (gs-f+ (reg ft 0) (gs-f* (reg ft 1) down)) (gs-fsize th)))) ((ar 6) 0) ((af 6) 0)))))

(define-executor gs-setup-step gs-setup :illegal gs-pixel-unassigned :parts ((stage 8) (value 64)))
(define-executor gs-row-step gs-row :illegal gs-pixel-unassigned :parts ((stage 8) (value 64)))

;;; ---- the programs --------------------------------------------------------------------------------

(declaim (type gs-program *gs-setup-program* *gs-row-program*))
(defvar *gs-setup-program* (make-array 48 :element-type '(unsigned-byte 128) :initial-element 0) "the words of a primitive's set-up")
(defvar *gs-row-program* (make-array 48 :element-type '(unsigned-byte 128) :initial-element 0) "and of its rows")

(defun gs-values (g attr)
  "the values that the pixels of a primitive of attributes ATTR read as planes: bit N for value N. A flat colour is no plane,
   nor is a depth where ZTE is 0"
  (declare (type gsm g) (type (unsigned-byte 32) attr))
  (let* ((kind (gs-field PRIM prim attr)) (triangle (<= 3 kind 5)) (line (<= 1 kind 2)) (zte (gs-field TEST zte (greg test (gs-field PRIM ctxt attr)))))
    (logior (if (and (= zte 1) (or triangle line)) 1 0)
            (if (and triangle (= (gs-field PRIM iip attr) 1)) #b11110 0)
            (if (and (not line) (/= kind 0) (= (gs-field PRIM tme attr) 1) (= (gs-field PRIM fst attr) 1)) #b1100000 0))))

(defmacro define-gs-program (name isa (&rest arguments) doc &body body)
  "(NAME g attr ...) -> how many words of ISA it put into *NAME*: BODY calls (stage name word), or (stage name word N) for name0 on by N"
  `(defun ,name (g attr ,@arguments)
     ,doc
     (declare (type gsm g) (type (unsigned-byte 32) attr))
     (let* ((n 0) (kind (gs-field PRIM prim attr)) (ctx (gs-field PRIM ctxt attr)) (values (gs-values g attr))
            (textured (= (gs-field PRIM tme attr) 1)) (uv (= (gs-field PRIM fst attr) 1)) (fogged (= (gs-field PRIM fge attr) 1))
            (weighed (or fogged (and textured (not uv)))))
       (declare (type (unsigned-byte 32) n values) (ignorable ctx uv weighed))
       (macrolet ((stage (name word &optional k)
                    `(setf (aref ,',(intern (format nil "*~A*" name) :isa.gs) n)
                           (logior ,(if k
                                        `(ash (the (unsigned-byte 128) (+ ,(ash (insn-match (find-insn ',isa (intern (format nil "~A0" name) :isa.gs))) -64) ,k)) 64)
                                        (insn-match (find-insn ',isa name)))
                                   (the (unsigned-byte 64) ,word))
                           n (+ n 1))))
         ,@body)
       n)))

(define-gs-program gs-setup-program gs-setup ()
    "the set-up of a primitive of attributes ATTR, whose vertices are queued"
  (case kind
    (0 (stage dot attr) (stage clip (greg scissor ctx)))
    ((1 2)
     (stage ends attr)
     (when (logbitp 0 values) (stage slope attr))
     (when textured
       (if uv (progn (stage give-u attr) (stage give-v attr)) (progn (stage give-s attr) (stage give-t attr) (stage give-q attr)))))
    ((3 4 5)
     (stage wind attr) (stage edge0 attr) (stage edge1 attr) (stage edge2 attr) (stage clip (greg scissor ctx))
     (dotimes (k 7) (when (logbitp k values) (stage plane attr k)))
     (when weighed (dotimes (k 3) (stage weight attr k)))
     (when fogged (stage give-fog attr))
     (when (and textured (not uv)) (stage give-s attr) (stage give-t attr) (stage give-q attr)))
    (6
     (stage box attr) (stage clip (greg scissor ctx))
     (when textured (if uv (progn (stage size attr) (stage side-u attr) (stage side-v attr)) (stage quotients attr))))
    (t nil)))

(define-gs-program gs-row-program gs-row ()
    "a row of the primitive that was set up"
  (let ((triangle (<= 3 kind 5)))
    (stage row attr)
    (when triangle (stage bound0 attr) (stage bound1 attr) (stage bound2 attr))
    (stage run attr)
    (dotimes (k 7) (when (logbitp k values) (stage value attr k)))
    (when (and triangle weighed) (dotimes (k 3) (if (= (gsm-wide g) 1) (stage all-weighed attr k) (stage weighed attr k))))
    (when (and (= kind 6) textured (not uv)) (stage weighed1 attr) (stage level (greg tex0 ctx)))))

(defmacro gs-run-program (g step program n)
  "the first N words of PROGRAM through the executor STEP on the machine G"
  `(dotimes (k ,n) (,step ,g (wrap 8 (ash (aref ,program k) -64)) (wrap 64 (aref ,program k)))))

(defun gs-row-run (g n y from)
  "row Y of the primitive, from the pixel FROM on: FIRST to PAST, and MORE"
  (declare (type gsm g) (type (unsigned-byte 32) n y from))
  (setf (gsm-y g) y (gsm-from g) from)
  (gs-run-program g gs-row-step *gs-row-program* n)
  nil)

(defmacro do-gs-runs ((g rows y first past) &body body)
  "BODY for each run of the primitive that was set up, in the order they are drawn: the pixels FIRST to PAST of row Y"
  `(loop for ,y of-type (signed-byte 32) from (sext 32 (gsm-y0 ,g)) below (sext 32 (gsm-y1 ,g)) do
     (let ((from 0) (more 1))
       (declare (type (unsigned-byte 32) from) (type (unsigned-byte 32) more))
       (loop while (= more 1) do
         (gs-row-run ,g ,rows (wrap 32 ,y) from)
         (setq from (gsm-past ,g) more (gsm-more ,g))
         (let ((,first (sext 32 (gsm-first ,g))) (,past (sext 32 (gsm-past ,g))))
           (declare (type (signed-byte 32) ,first ,past))
           ,@body)))))

(defun gs-one-by-one (g rows n)
  "the primitive that was set up a pixel at a time, by ROWS words a row and N a pixel; the colours it wrote are counted"
  (declare (type gsm g) (type (unsigned-byte 32) rows n))
  (do-gs-runs (g rows y first past)
    (loop for x of-type (signed-byte 32) from first below past do
      (setf (gsm-x g) (wrap 32 x) (gsm-y g) (wrap 32 y))
      (gs-run-program g gs-pixel-step *gs-pixel-program* n)
      (when (= (logand (gsm-keep g) (gsm-wc g)) 1) (setf (gsm-pixels g) (wrap 64 (+ (gsm-pixels g) 1))))))
  nil)

;;; a build that has the loops defines it again (line.lisp)
(declaim (notinline gs-prim-pixels))
(defun gs-prim-pixels (g attr rows n)
  "the pixels of the primitive that was set up, of attributes ATTR"
  (declare (type gsm g) (type (unsigned-byte 32) attr rows n) (ignorable attr))
  (gs-one-by-one g rows n)
  nil)

(defun gs-prim-run (g attr)
  "the primitive whose vertices are queued, of attributes ATTR, is drawn. OWNED says already whether its texels are from BEFORE"
  (declare (type gsm g) (type (unsigned-byte 32) attr))
  (let ((n (gs-setup-program g attr)))
    (gs-run-program g gs-setup-step *gs-setup-program* n))
  (let ((rows (gs-row-program g attr)))
    (gs-prim-pixels g attr rows (gs-pixel-program g attr 0)))
  nil)
