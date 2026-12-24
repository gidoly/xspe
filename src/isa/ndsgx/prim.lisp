;;;; prim.lisp - a DS polygon as instructions: what is worked out once for it, once for each of its rows, and where its pixels lie.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Which pixels a polygon covers and what they are given is said in three programs of instructions, one for each rate,
;;;; on one state (PRIM, which includes PICTURE and PIXEL), as the PS1's are (src/isa/psxgpu/prim.lisp):
;;;;
;;;;   PX-SETUP   once a polygon: from its vertices, its rows (ROW0 to before ROW1) and its sides from top to bottom
;;;;   PX-ROW     once a row Y: the two sides it lies between, the values at both, and its pixels, LEN from LEFT on
;;;;   PX         once a pixel (pixel.lisp): its values between the two ends, then the pixel's own rules
;;;;
;;;; What a slower rate writes, a faster one reads, by the registers' names. A word is a stage's number (8 bits) above
;;;; SWAP_BUFFERS' parameter as the polygon was sent, whose bit 1 (the W-buffer) says how a depth is found.
;;;;
;;;; The rules, which are [SCARLETNX-NDSGPU]'s and not all the console's (README.md, "Not described: the gaps"):
;;;;
;;;;   - A polygon of 3 to 10 vertices covers the rows from its top one to before its bottom one, or its one row where
;;;;     they are the same. In a row, each side that crosses it has an X there, linear in Y and cut toward 0: the pixels
;;;;     lie from the least to before the greatest, one at least.
;;;;   - A side's values at the row are between its two vertices', and a pixel's between the row's two ends: colour,
;;;;     texel coordinates and, with the W-buffer, depth by the share that W gives, in 16 bits of fraction (SHARE);
;;;;     depth without it by the plain one. Each is cut toward the first of the two.
;;;;   - A flat polygon's row has its leftmost and its rightmost vertex for ends.
;;;;
;;;; PX-SETUP and PX-ROW run on the processor, in numbers of any width. PX is a graph's as well, so what it works out
;;;; between a row's ends fits 32 bits at each step (pixel.lisp).

(in-package :isa.ndsgx)

(defmacro prim-file (n) `(make-array ,n :element-type '(unsigned-byte 32) :initial-element 0))
(defstruct (prim (:include picture) (:conc-name prim-))
  ;; the vertices: place, depth, W, colour #xBBGGRR, texel coordinates
  (vx (prim-file 10) :type (simple-array (unsigned-byte 32) (10))) (vy (prim-file 10) :type (simple-array (unsigned-byte 32) (10)))
  (vz (prim-file 10) :type (simple-array (unsigned-byte 32) (10))) (vw (prim-file 10) :type (simple-array (unsigned-byte 32) (10)))
  (vc (prim-file 10) :type (simple-array (unsigned-byte 32) (10)))
  (vs (prim-file 10) :type (simple-array (unsigned-byte 32) (10))) (vt (prim-file 10) :type (simple-array (unsigned-byte 32) (10)))
  (corners 0 :type u32) (row0 0 :type u32) (row1 0 :type u32) (flat 0 :type u32)
  (upper (prim-file 10) :type (simple-array (unsigned-byte 32) (10))) (lower (prim-file 10) :type (simple-array (unsigned-byte 32) (10)))
  (crossed 0 :type u32)
  (above (prim-file 2) :type (simple-array (unsigned-byte 32) (2))) (below (prim-file 2) :type (simple-array (unsigned-byte 32) (2)))
  (end-x (prim-file 2) :type (simple-array (unsigned-byte 32) (2))) (down (prim-file 2) :type (simple-array (unsigned-byte 32) (2)))
  (bound 0 :type u32))     ; 1: the textures have been taken (PX-BIND-TEXTURES)

(defregs prim
  (vx :count 10 :width 9 :slot prim-vx) (vy :count 10 :width 8 :slot prim-vy) (vz :count 10 :width 24 :slot prim-vz)
  (vw :count 10 :width 16 :slot prim-vw) (vc :count 10 :width 24 :slot prim-vc)
  (vs :count 10 :width 16 :slot prim-vs) (vt :count 10 :width 16 :slot prim-vt)            ; 12.4, signed
  (corners :width 4 :slot prim-corners)                                                    ; how many it has
  (row0 :width 8 :slot prim-row0) (row1 :width 9 :slot prim-row1) (flat :width 1 :slot prim-flat)
  (upper :count 10 :width 4 :slot prim-upper) (lower :count 10 :width 4 :slot prim-lower)  ; a side's vertices; one twice: it is level
  ;; the row's: 1 when a side crosses it; of its left and right end the vertices above and below, X, and the share of the way down
  (crossed :width 1 :slot prim-crossed) (above :count 2 :width 4 :slot prim-above) (below :count 2 :width 4 :slot prim-below)
  (end-x :count 2 :width 9 :slot prim-end-x) (down :count 2 :width 17 :slot prim-down)
  ;; the pixel's (pixel.lisp)
  (y :width 8 :slot pixel-y) (left :width 9 :slot pixel-left) (len :width 9 :slot pixel-len) (rim :width 1 :slot pixel-rim)
  (end-w :count 2 :width 16 :slot pixel-end-w) (end-z :count 2 :width 24 :slot pixel-end-z)
  (end-c :count 6 :width 9 :slot pixel-end-c) (end-t :count 4 :width 16 :slot pixel-end-t))

(defisa px-setup :width 40 :state prim :doc "a polygon's set-up, once for it: a stage's number, then SWAP_BUFFERS")
(defisa px-row :width 40 :state prim :doc "a polygon's row, once for each")

(defmacro defprim (isa name stage encoding &body body)
  "the instruction NAME of ISA's stage STAGE where SWAP_BUFFERS is ENCODING; NAME as (name K N): name0 ... at the N stages
   from STAGE on, K their number in BODY"
  (flet ((one (name stage body) `(definsn ,isa ,name ,(format nil "~8,'0B ~A" stage encoding) ,@body)))
    (if (consp name)
        `(progn ,@(loop for k below (third name)
                        collect (one (intern (format nil "~A~D" (first name) k)) (+ stage k) (subst k (second name) body))))
        (one name stage body))))

;;; ---- set-up ------------------------------------------------------------------------------------------
;;; Stages: 0 the rows, 1-10 the sides, one a corner

(defmacro corner-of (test file)
  "the first corner whose FILE is TEST (< or >) all others'"
  (let ((i (loop for k below 10 collect (gensym "I"))) (v (loop for k below 10 collect (gensym "V"))))
    `(let* ((,(first i) 0) (,(first v) (reg ,file 0))
            ,@(loop for k from 1 below 10
                    append `((,(nth k i) (if (and (< ,k (reg corners)) (,test (reg ,file ,k) ,(nth (1- k) v))) ,k ,(nth (1- k) i)))
                             (,(nth k v) (reg ,file ,(nth k i))))))
       (declare (type u4 ,@i) (type u32 ,@v))
       ,(first (last i)))))

(defprim px-setup rows 0 "--------------------------------"
  (:doc "the rows it covers, one where it is flat; and then its leftmost and its rightmost corner, which are the row's ends")
  (let* ((top (reg vy (corner-of < vy))) (bottom (reg vy (corner-of > vy))) (level (= top bottom))
         (l (corner-of < vx)) (r (corner-of > vx)))
    (declare (type u32 top bottom) (type u4 l r))
    (set-reg row0 top) (set-reg row1 (if level (+ top 1) bottom)) (set-reg flat (if level 1 0))
    (set-reg above 0 l) (set-reg below 0 l) (set-reg end-x 0 (reg vx l))
    (set-reg above 1 r) (set-reg below 1 r) (set-reg end-x 1 (reg vx r))))

(defprim px-setup (side k 10) 1 "--------------------------------"
  (:doc "the side from a corner to the next: its upper vertex and its lower one")
  (let* ((j (if (= (reg corners) (+ k 1)) 0 (mod (+ k 1) 10))) (a (reg vy k)) (b (reg vy j)))
    (declare (type u4 j) (type u32 a b))
    (set-reg upper k (if (< b a) j k)) (set-reg lower k (cond ((= a b) k) ((< b a) k) (t j)))))

;;; ---- a row -------------------------------------------------------------------------------------------
;;; Stages: 0 its start, 1-10 the sides, 11 and 12 the two ends' shares, 13 and 14 their W, 15 and 16 their depths, 17 and 18
;;; their colours, 19 and 20 their texel coordinates, 21 the pixels

(defmacro between (a b n d)
  "the value N of D from A to B, cut toward A"
  `(let ((a ,a) (b ,b) (n ,n) (d ,d))
     (declare (type s64 a b n d))
     (if (= d 0) a (+ a (truncate (* (- b a) n) d)))))

(defprim px-row start 0 "--------------------------------"
  (:doc "no side yet, but a flat polygon has its ends")
  (set-reg crossed (reg flat)))

(defprim px-row (cross k 10) 1 "--------------------------------"
  (:doc "a side that crosses the row is its left end where it lies left of the ones before, and its right end where right of them")
  (let* ((i (reg upper k)) (j (reg lower k)) (yi (reg vy i)) (yj (reg vy j)) (in (and (>= (reg y) yi) (< (reg y) yj)))
         (x (if in (between (reg vx i) (reg vx j) (- (reg y) yi) (- yj yi)) 0)) (none (= (reg crossed) 0))
         (l (and in (or none (< x (reg end-x 0))))) (r (and in (or none (> x (reg end-x 1))))))
    (declare (type u4 i j) (type u32 yi yj) (type s64 x))
    (when l (set-reg above 0 i) (set-reg below 0 j) (set-reg end-x 0 (wrap 9 x)))
    (when r (set-reg above 1 i) (set-reg below 1 j) (set-reg end-x 1 (wrap 9 x)))
    (when in (set-reg crossed 1))))

(defmacro at-end (k (a b n d) &body body)
  "BODY with end K's vertices A and B, above and below the row, and the row N of the D rows between them"
  `(let* ((,a (reg above ,k)) (,b (reg below ,k)) (,n (- (reg y) (reg vy ,a))) (,d (- (reg vy ,b) (reg vy ,a))))
     (declare (type u4 ,a ,b) (type s64 ,n ,d) (ignorable ,n ,d))
     ,@body))
(defmacro by-w (k file)
  "end K's value of FILE, a form of the vertex I, by its share of the way"
  `(at-end ,k (a b n d) (between ,(subst 'a 'i file) ,(subst 'b 'i file) (reg down ,k) 65536)))

(defprim px-row (share k 2) 11 "--------------------------------"
  (:doc "how far down its side an end is as W has it, of 65536: N WA / ((D - N) WB + N WA); N / D where that is 0 / 0")
  (at-end k (a b n d)
    (let* ((wa (reg vw a)) (wb (reg vw b)) (all (+ (* (- d n) wb) (* n wa))))
      (declare (type s64 wa wb all))
      (set-reg down k (cond ((= d 0) 0)
                            ((= all 0) (truncate (* n 65536) d))
                            (t (truncate (* n wa 65536) all)))))))
(defprim px-row (weight k 2) 13 "--------------------------------"
  (:doc "an end's W: 1 / W is linear")
  (at-end k (a b n d)
    (let* ((wa (reg vw a)) (wb (reg vw b)))
      (declare (type s64 wa wb))
      (set-reg end-w k (wrap 16 (if (or (= wa 0) (= wb 0) (= d 0))
                                    (between wa wb n d)
                                    (truncate (* wa wb d) (+ (* (- d n) wb) (* n wa)))))))))
(defprim px-row (depth k 2) 15 "------------------------------ 0 -"
  (:doc "an end's depth, linear")
  (at-end k (a b n d) (set-reg end-z k (wrap 24 (between (reg vz a) (reg vz b) n d)))))
(defprim px-row (depth-by-w k 2) 15 "------------------------------ 1 -"
  (:doc "with the W-buffer: by its share")
  (set-reg end-z k (wrap 24 (by-w k (reg vz i)))))
(defmacro channel9 (i c)
  "vertex I's channel C as the engine's 9 bits: twice what the state holds and one, 0 stays 0"
  `(let ((c (ldb (byte 8 ,(* 8 c)) (reg vc ,i)))) (if (= c 0) 0 (+ (* 2 c) 1))))
(defprim px-row (colour k 2) 17 "--------------------------------"
  (:doc "an end's colour")
  (let* ((r (by-w k (channel9 i 0))) (g (by-w k (channel9 i 1))) (b (by-w k (channel9 i 2))))
    (declare (type s64 r g b))
    (set-reg end-c k (wrap 9 r)) (set-reg end-c (+ k 2) (wrap 9 g)) (set-reg end-c (+ k 4) (wrap 9 b))))
(defprim px-row (texel k 2) 19 "--------------------------------"
  (:doc "an end's texel coordinates")
  (let* ((s (by-w k (sext 16 (reg vs i)))) (u (by-w k (sext 16 (reg vt i)))))
    (declare (type s64 s u))
    (set-reg end-t k (wrap 16 s)) (set-reg end-t (+ k 2) (wrap 16 u))))

(defprim px-row pixels 21 "--------------------------------"
  (:doc "the row's pixels: from its left end to before its right one, one at least, none where no side crosses it. All those of
         the first and of the last row are the polygon's edge")
  (let* ((l (reg end-x 0)) (n (max 1 (- (reg end-x 1) l))) (on (and (= (reg crossed) 1) (>= (reg y) (reg row0)) (< (reg y) (reg row1)))))
    (declare (type s32 n))
    (set-reg left l) (set-reg len (if on n 0))
    (set-reg rim (if (or (= (reg y) (reg row0)) (= (+ (reg y) 1) (reg row1))) 1 0))))

(defun prim-illegal (cpu insn)
  (declare (type prim cpu) (type (unsigned-byte 40) insn) (ignore cpu))
  (host-write-string "ndsgx: no instruction of a polygon has the word ") (host-write-hex insn 10) (host-newline)
  nil)
(define-executor px-setup-step px-setup :illegal prim-illegal)
(define-executor px-row-step px-row :illegal prim-illegal)

;;; ---- the two programs --------------------------------------------------------------------------------

(defun px-setup-run (p swap)
  "the set-up of P's polygon, sent under SWAP_BUFFERS' parameter SWAP"
  (declare (type prim p) (type u32 swap))
  (dotimes (k (+ (prim-corners p) 1)) (px-setup-step p (logior (ash k 32) swap)))
  nil)

(defun px-row-run (p swap y)
  "row Y of P's polygon. A value that no pixel reads is left out: the texel coordinates without a texture"
  (declare (type prim p) (type u32 swap y))
  (setf (pixel-y p) y)
  (dotimes (k 22)
    (when (or (<= k (prim-corners p)) (and (>= k 11) (or (< k 19) (= k 21) (= (pixel-textured p) 1))))
      (px-row-step p (logior (ash k 32) swap))))
  nil)
