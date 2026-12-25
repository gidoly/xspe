;;;; frag.lisp - the PICA200's fragment pipeline (DEFISA PICA-FRAG): TEV, fog, tests, blend and logic ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the fixed-function fragment units compute on a fragment's 8-bit
;;;; channels [SCARLETNX] (raster.c, its port of Azahar's sw_texturing.cpp
;;;; and sw_framebuffer.cpp) [AZAHAR]. The channel equations are declared
;;;; once as integer expressions (read by src/isel/pica.lisp's matchers and
;;;; compiled into functions); comparisons and ROPs use truth-table masks;
;;;; and the per-fragment stages (TEV, blend, logic, fog, stencil) are
;;;; declared via DEFISA PICA-FRAG / DEFINSN.

(in-package :isa.pica)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *pica-tev-op-expr*
    '(if (= op 0) a
         (if (= op 1) (floor (* a b) 255)
             (if (= op 2) (min (+ a b) 255)
                 (if (= op 3) (min (max (- (+ a b) 128) 0) 255)
                     (if (= op 4) (floor (+ (* a c) (* b (- 255 c))) 255)
                         (if (= op 5) (max (- a b) 0)
                             (if (= op 8) (min (floor (+ (* a b) (* 255 c)) 255) 255)
                                 (if (= op 9) (floor (* (min (+ a b) 255) c) 255)
                                     0))))))))
    "one channel of a TEV operation OP (0-15) on the operands A B C, 0-255 [SCARLETNX] (raster.c color_combine,
     alpha_combine); the dot products 6 and 7 are not channel-wise (PICA-TEV-DOT3), the codes 10-15 give 0")
  (defparameter *pica-tev-scale-expr* '(min (* r scale) 255)
    "a stage's result R scaled by SCALE (1, 2 or 4) and clamped [SCARLETNX] (raster.c tev)")
  (defparameter *pica-blend-expr*
    '(min (max (if (= eq 0) (floor (+ (* s sf) (* d df)) 255)
                   (if (= eq 1) (truncate (- (* s sf) (* d df)) 255)
                       (if (= eq 2) (truncate (- (* d df) (* s sf)) 255)
                           (if (= eq 3) (floor (min (* s sf) (* d df)) 255)
                               (if (= eq 4) (floor (max (* s sf) (* d df)) 255) 0)))))
               0)
          255)
    "one channel of the blend: equation EQ (0 add, 1 subtract, 2 reverse subtract, 3 min, 4 max, others 0) of
     the source S times its factor SF and the destination D times DF, all 0-255, divided by 255 toward zero,
     clamped [SCARLETNX] (raster.c blend_equation, pixel_color)")
  (defparameter *pica-blend-factor-expr*
    '(if (= f 0) 0
         (if (= f 1) 255
             (if (= f 2) s
                 (if (= f 3) (- 255 s)
                     (if (= f 4) d
                         (if (= f 5) (- 255 d)
                             (if (= f 6) sa
                                 (if (= f 7) (- 255 sa)
                                     (if (= f 8) da
                                         (if (= f 9) (- 255 da)
                                             (if (= f 10) kc
                                                 (if (= f 11) (- 255 kc)
                                                     (if (= f 12) ka
                                                         (if (= f 13) (- 255 ka)
                                                             (if (= f 14) (if (= alpha 1) 255 (min sa (- 255 da)))
                                                                 s)))))))))))))))
    "a blend factor F (4 bits) of one channel: S and D the channel's source and destination, SA and DA their
     alphas, KC the constant's channel, KA its alpha, ALPHA 1 on the alpha channel; 14 source alpha
     saturate; an unknown code the source [SCARLETNX] (raster.c blend_factor)"))

(defun pica-blend-form (eq sf df s d sa da kc ka alpha)
  "the blend of one channel as an expression of the forms S D SA DA KC KA (the channel's source and
   destination, their alphas, the constant's channel and alpha), the equation EQ and factors SF DF (integers),
   ALPHA 1 on the alpha channel: *PICA-BLEND-EXPR* with *PICA-BLEND-FACTOR-EXPR*'s factors; the matcher
   (src/isel/pica.lisp, PICA-BLEND-MATCH) proves a guest's blend equal to it"
  `(let* ((s ,s) (d ,d) (sa ,sa) (da ,da) (kc ,kc) (ka ,ka) (alpha ,alpha)
          (sf (let ((f ,sf)) ,*pica-blend-factor-expr*))
          (df (let ((f ,df)) ,*pica-blend-factor-expr*))
          (eq ,eq))
     ,*pica-blend-expr*))

(defmacro define-pica-frag-fns ()
  `(progn
     (defun pica-tev-op (op a b c)
       "one channel of TEV operation OP: *PICA-TEV-OP-EXPR*"
       (declare (type u32 op a b c))
       (let ((v ,*pica-tev-op-expr*)) (declare (type s32 v)) (ldb (byte 8 0) v)))
     (defun pica-tev-scale (r scale)
       "*PICA-TEV-SCALE-EXPR*"
       (declare (type u32 r scale))
       ,*pica-tev-scale-expr*)
     (defun pica-blend-channel (eq s d sf df)
       "*PICA-BLEND-EXPR*"
       (declare (type u32 eq s d sf df))
       (let ((v ,*pica-blend-expr*)) (declare (type s32 v)) v))
     (defun pica-blend-factor-channel (f s d sa da kc ka alpha)
       "*PICA-BLEND-FACTOR-EXPR*"
       (declare (type u32 f s d sa da kc ka alpha))
       (let ((v ,*pica-blend-factor-expr*)) (declare (type s32 v)) v))))
(define-pica-frag-fns)

(defun pica-tev-scale-of (field)
  "a scale field (2 bits): 1, 2, 4; 3 is 1"
  (declare (type u32 field))
  (let ((s (ldb (byte 2 0) field))) (if (< s 3) (ash 1 s) 1)))

(defmacro pica-chan (c k) `(ldb (byte 8 (* 8 ,k)) ,c))

(defun pica-color-mod (m c k)
  "channel K (0-2) of colour modifier M (4 bits) on C (#xAABBGGRR); unassigned -> 0 [SCARLETNX]"
  (declare (type u32 m c k))
  (let ((ch (case (ash m -1) (0 k) (1 3) (2 0) (4 1) (6 2) (otherwise 4))))
    (declare (type u32 ch))
    (if (= ch 4) 0 (let ((x (pica-chan c ch))) (declare (type u32 x)) (if (logbitp 0 m) (- 255 x) x)))))

(defun pica-alpha-mod (m c)
  "alpha modifier M (3 bits) on C: alpha, red, green, blue, each also as 255 less it [SCARLETNX]"
  (declare (type u32 m c))
  (let ((x (pica-chan c (logand (+ (ldb (byte 2 1) m) 3) 3))))
    (declare (type u32 x))
    (if (logbitp 0 m) (- 255 x) x)))

(defmacro pica-dot3-form (a0 a1 a2 b0 b1 b2)
  (flet ((term (a b) `(truncate (+ (* (- (* 2 ,a) 255) (- (* 2 ,b) 255)) 128) 256)))
    `(let ((d (+ ,(term a0 b0) ,(term a1 b1) ,(term a2 b2))))
       (declare (type s32 d))
       (min (max d 0) 255))))

(defun pica-tev-dot3 (a0 a1 a2 b0 b1 b2)
  "the dot product of operations 6 and 7: sum of ((2a - 255)(2b - 255) + 128) / 256, clamped [SCARLETNX]"
  (declare (type u32 a0 a1 a2 b0 b1 b2))
  (pica-dot3-form a0 a1 a2 b0 b1 b2))

(declaim (type (simple-array u32 (8)) *pica-tev-sources*))
(defvar *pica-tev-sources* (make-array 8 :element-type 'u32 :initial-element 0)
  "the stage's source colours: 0 primary, 1 fragment primary, 2 fragment secondary, 3-6 textures 0-3")

(defun pica-tev-source (s buffer constant previous)
  "TEV source S (4 bits): *PICA-TEV-SOURCES* 0-6, 13 buffer, 14 constant, 15 previous; others 0"
  (declare (type u32 s buffer constant previous))
  (cond ((< s 7) (aref *pica-tev-sources* s))
        ((= s 13) buffer) ((= s 14) constant) ((= s 15) previous)
        (t 0)))

(defun pica-compare-op (f a b)
  "comparison F (3 bits: never, always, ==, !=, <, <=, >, >=) of A and B -> 1 when it holds"
  (declare (type u32 f a b))
  (if (logbitp (if (< a b) 0 (if (= a b) 1 2)) (ash #o64315270 (* -3 (ldb (byte 3 0) f)))) 1 0))

(defun pica-logic (s d op)
  "logic op OP (4 bits) on bytes S and D, via 4-bit ROP truth table [SCARLETNX] (raster.c logic_op)"
  (declare (type u32 s d op))
  (let ((s (ldb (byte 8 0) s)) (d (ldb (byte 8 0) d))
        (tt (ldb (byte 4 (* 4 (ldb (byte 4 0) op))) #xBD2961E75A3FC480)))
    (declare (type u32 s d tt))
    (logior (if (logbitp 3 tt) (logand s d) 0)
            (if (logbitp 2 tt) (logand s (logxor d #xFF)) 0)
            (if (logbitp 1 tt) (logand (logxor s #xFF) d) 0)
            (if (logbitp 0 tt) (logand (logxor s #xFF) (logxor d #xFF)) 0))))

(defun pica-blend-factor-value (k f src dst constant)
  "channel K's blend factor F (4 bits) for SRC, DST and CONSTANT (#xAABBGGRR)"
  (declare (type u32 k f src dst constant))
  (pica-blend-factor-channel f (pica-chan src k) (pica-chan dst k) (pica-chan src 3) (pica-chan dst 3)
                             (pica-chan constant k) (pica-chan constant 3) (if (= k 3) 1 0)))

;;; ---- fragment pipeline stages (DEFISA PICA-FRAG) -------------------------------------------------

(defmacro define-pica-frag-state (fields)
  `(progn
     (defstruct (pica-frag (:conc-name pf-))
       ,@(loop for f in fields collect `(,f 0 :type u32)))
     (defregs pica-frag
       ,@(loop for f in fields collect `(,f :width 32 :slot ,(intern (format nil "PF-~A" f) :isa.pica))))))

(define-pica-frag-state (out buffer next config src mods ops constant scales dst cfg aux))

(defisa pica-frag :width 4 :state pica-frag
  :doc "PICA200 fragment pipeline stages: 0..5 TEV stage, 8 blend, 9 logic, 10 fog, 11 stencil")

(definsn pica-frag tev-stage "0 s:3"
  (:doc "evaluate TEV stage S on *PICA-TEV-SOURCES* and stage registers, updating OUT/BUFFER/NEXT")
  (let* ((src (reg src)) (mods (reg mods)) (ops (reg ops)) (constant (reg constant)) (scales (reg scales))
         (previous (reg out)) (buffer (reg buffer)) (next (reg next)) (config (reg config))
         (cs0 (ldb (byte 4 0) src)) (cs1 (ldb (byte 4 4) src)) (cs2 (ldb (byte 4 8) src))
         (cop (ldb (byte 4 0) ops)) (aop (ldb (byte 4 16) ops)) (rgb 0) (alpha 0))
    (declare (type u32 src mods ops constant scales previous buffer next config cs0 cs1 cs2 cop aop rgb alpha))
    (when (= s 0) (when (= cs0 15) (setq cs0 cs2)) (when (= cs1 15) (setq cs1 cs2)))
    (macrolet ((ts (x) `(pica-tev-source ,x buffer constant previous))
               (am (mo so) `(pica-alpha-mod (ldb (byte 3 ,mo) mods) (ts (ldb (byte 4 ,so) src)))))
      (let ((c0 (ts cs0)) (c1 (ts cs1)) (c2 (ts cs2))
            (m0 (ldb (byte 4 0) mods)) (m1 (ldb (byte 4 4) mods)) (m2 (ldb (byte 4 8) mods)))
        (declare (type u32 c0 c1 c2 m0 m1 m2))
        (if (or (= cop 6) (= cop 7))
            (let ((d (pica-tev-dot3 (pica-color-mod m0 c0 0) (pica-color-mod m0 c0 1) (pica-color-mod m0 c0 2)
                                    (pica-color-mod m1 c1 0) (pica-color-mod m1 c1 1) (pica-color-mod m1 c1 2))))
              (declare (type u32 d))
              (setq rgb (logior d (ash d 8) (ash d 16)))
              (when (= cop 7) (setq alpha d)))
            (dotimes (k 3)
              (setq rgb (logior rgb (ash (pica-tev-op cop (pica-color-mod m0 c0 k) (pica-color-mod m1 c1 k) (pica-color-mod m2 c2 k)) (* 8 k))))))
        (unless (= cop 7) (setq alpha (pica-tev-op aop (am 12 16) (am 16 20) (am 20 24))))))
    (let* ((cm (pica-tev-scale-of (ldb (byte 2 0) scales))) (am (pica-tev-scale-of (ldb (byte 2 16) scales)))
           (out (logior (pica-tev-scale (pica-chan rgb 0) cm) (ash (pica-tev-scale (pica-chan rgb 1) cm) 8)
                        (ash (pica-tev-scale (pica-chan rgb 2) cm) 16) (ash (pica-tev-scale alpha am) 24))))
      (declare (type u32 cm am out))
      (set-reg out out) (set-reg buffer next)
      (when (and (< s 4) (logbitp (+ 8 s) config)) (setq next (logior (logand next #xFF000000) (logand out #xFFFFFF))))
      (when (and (< s 4) (logbitp (+ 12 s) config)) (setq next (logior (logand next #xFFFFFF) (logand out #xFF000000))))
      (set-reg next next))))

(definsn pica-frag blend "1000"
  (:doc "OM_BLEND of SRC over DST using CFG and CONSTANT into OUT")
  (let ((p (reg cfg)) (src (reg src)) (dst (reg dst)) (constant (reg constant)) (out 0))
    (declare (type u32 p src dst constant out))
    (dotimes (k 4)
      (let ((sf (pica-blend-factor-value k (if (< k 3) (ldb (byte 4 16) p) (ldb (byte 4 24) p)) src dst constant))
            (df (pica-blend-factor-value k (if (< k 3) (ldb (byte 4 20) p) (ldb (byte 4 28) p)) src dst constant))
            (eq (if (< k 3) (ldb (byte 3 0) p) (ldb (byte 3 8) p))))
        (declare (type u32 sf df eq))
        (setq out (logior out (ash (pica-blend-channel eq (pica-chan src k) (pica-chan dst k) sf df) (* 8 k))))))
    (set-reg out out)))

(definsn pica-frag logic "1001"
  (:doc "4-channel OM_LOGIC of SRC and DST by OPS into OUT")
  (let ((src (reg src)) (dst (reg dst)) (op (reg ops)) (out 0))
    (declare (type u32 src dst op out))
    (dotimes (k 4) (setq out (logior out (ash (pica-logic (pica-chan src k) (pica-chan dst k) op) (* 8 k)))))
    (set-reg out out)))

(definsn pica-frag fog "1010"
  (:doc "FOG_MODE 5 lerp of OUT towards CONSTANT by float32 factor AUX into OUT")
  (let ((c (reg out)) (fc (reg constant)) (k (bits-f32 (reg aux))) (out (logand (reg out) #xFF000000)))
    (declare (type u32 c fc out) (type single-float k))
    (dotimes (ch 3)
      (setq out (logior out (ash (ldb (byte 8 0) (truncate (+ (* k (float (pica-chan c ch) 1.0))
                                                              (* (- 1.0 k) (float (pica-chan fc ch) 1.0)))))
                                 (* 8 ch)))))
    (set-reg out out)))

(definsn pica-frag stencil "1011"
  (:doc "stencil action OPS (3 bits) on DST (old) with CONSTANT (ref) into OUT")
  (let ((old (reg dst)) (ref (reg constant)))
    (declare (type u32 old ref))
    (set-reg out (case (ldb (byte 3 0) (reg ops))
                   (0 old) (1 0) (2 ref) (3 (+ (min old 254) 1)) (4 (- (max old 1) 1)) (5 (logxor old #xFF))
                   (6 (ldb (byte 8 0) (+ old 1))) (otherwise (ldb (byte 8 0) (- (+ old 256) 1)))))))

(define-executor pica-frag-step pica-frag)
(defvar *pica-frag* (make-pica-frag))
(declaim (type pica-frag *pica-frag*))

(defmacro pf-run (op &rest pairs)
  `(let ((pf *pica-frag*))
     (setf ,@(loop for (slot val) on pairs by #'cddr
                   append `((,(intern (format nil "PF-~A" slot) :isa.pica) pf) ,val)))
     (pica-frag-step pf ,op)
     (pf-out pf)))

(defun pica-tev (g)
  "the six TEV stages of G's registers on *PICA-TEV-SOURCES* -> #xAABBGGRR [SCARLETNX] (raster.c tev)"
  (declare (type pica-gpu g))
  (let ((pf *pica-frag*))
    (setf (pf-out pf) 0 (pf-buffer pf) 0 (pf-next pf) (pg-reg g +r-tev-buffer-color+) (pf-config pf) (pg-reg g +r-fog-mode+))
    (dotimes (s 6 (pf-out pf))
      (let ((at (+ (if (< s 4) #x0c0 #x0d0) (* 8 s))))
        (declare (type u32 at))
        (pf-run s src (pg-reg g at) mods (pg-reg g (+ at 1)) ops (pg-reg g (+ at 2))
                constant (pg-reg g (+ at 3)) scales (pg-reg g (+ at 4)))))))

(defun pica-stencil-action (action old ref)
  (declare (type u32 action old ref))
  (pf-run 11 ops action dst old constant ref))

(defun pica-blend (g src dst)
  (declare (type pica-gpu g) (type u32 src dst))
  (pf-run 8 src src dst dst cfg (pg-reg g +r-om-blend+) constant (pg-reg g +r-om-blend-const+)))

(defun pica-logic-color (src dst op)
  (declare (type u32 src dst op))
  (pf-run 9 src src dst dst ops op))

(defun pica-fog-apply (g depth c)
  "FOG_MODE 5's fog on C at DEPTH (0-1) [SCARLETNX] (raster.c fog)"
  (declare (type pica-gpu g) (type single-float depth) (type u32 c))
  (if (/= (ldb (byte 3 0) (pg-reg g +r-fog-mode+)) 5)
      c
      (let* ((index (if (logbitp 16 (pg-reg g +r-fog-mode+)) (* (- 1.0 depth) 128.0) (* depth 128.0)))
             (i (min (max (bits-f32 (fround-int :f32 :rdn (f32-bits index))) 0.0) 127.0))
             (e (aref (pg-lut-fog g) (truncate i)))
             (k (min (max (+ (/ (float (ldb (byte 11 13) e) 1.0) 2047.0)
                             (* (/ (float (sext 13 (ldb (byte 13 0) e)) 1.0) 2047.0) (- index i))) 0.0) 1.0)))
        (declare (type single-float index i k) (type u32 e))
        (pf-run 10 out c constant (pg-reg g +r-fog-color+) aux (f32-bits k)))))
