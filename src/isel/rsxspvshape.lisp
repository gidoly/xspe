;;;; rsxspvshape.lisp - several RSX fragment-program instructions as one expression, for the cover.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Super-matching (choice 12): a shape of several guest instructions may
;;;; match one host form. The cover already matches a tile's body of any
;;;; depth against an expression; what a shape needs is that expression.
;;;; FP-SHAPE runs a straight-line fragment program symbolically: each
;;;; instruction's lane map (rsxspv.lisp's RSXSPV-LANE-MAP) with its sources
;;;; (temporaries, inputs, constants; swizzled, absolute, negated) replaced
;;;; by the expressions the registers hold, lane by lane; a write keeps the
;;;; masked lanes. The registers' first values are the leaves R<n>.<c> and
;;;; IN<n>.<c>; a constant is its bits. What FP-SHAPE does not run (flow,
;;;; condition codes, precisions, half registers, scaling, saturation,
;;;; texture samples but TEX's plain one, indexed or perspective inputs, the
;;;; colour inputs' clamp) it refuses, naming the instruction and the
;;;; reason. TEX is a nearest sample of its unit at the first source's x y
;;;; (FP-SHAPE-TEXEL); what a shape over samples assumes of the unit (its
;;;; filter, format, size) is the draw's to hold.
;;;;
;;;;   (fp-shape address)        -> ((reg lane expression) ...) of every
;;;;                                lane the program writes, its last value
;;;;   (fp-shape-cover expr)     -> the cover of one such lane: cost and plan
;;;;                                (the SPIR-V float tiles, as RSXSPV-PLANS,
;;;;                                and the shapes below)
;;;;
;;;; A shape (DEFSHAPE name vars pattern replacement) says that an expression
;;;; of several instructions' making equals one the host covers better.
;;;; It is no identity of the vocabulary (a rewrite would apply everywhere):
;;;; it holds for its pattern, and SHAPE-CHECK proves that on the meanings,
;;;; both sides evaluated on random lanes and on every special value (both
;;;; zeros, infinities, NaNs, the smallest and largest numbers). The cover
;;;; tries a matched shape's replacement as an alternative. A shape may
;;;; carry a guard on the constants it binds (:guard), and a check of its
;;;; own where it holds within a tolerance only (:check): the bilinear shape
;;;; below.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fp-shape fp-shape-cover fp-shape-leaves)))

;; build-time only, as rsxspv.lisp's matcher: nothing here is lowered into the kit
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fp-shape-insn (word)
    "the RSX fragment-program instruction (an insn-info) WORD is"
    (or (find-if (lambda (i) (= (logand word (insn-mask i)) (insn-match i))) (isa-insn-list 'isa.rsx::rsx-fp))
        (error "fp-shape: #x~32,'0X is no fragment-program instruction" word)))

  (defun fp-shape-refuse (word what)
    (error "fp-shape: ~(~A~) ~A: not a shape FP-SHAPE runs" (insn-name (fp-shape-insn word)) what))

  (defun fp-shape-leaf (kind n lane)
    (intern (format nil "~A~D.~A" kind n (char "XYZW" lane)) :isel))

  (defun fp-shape-source (word k regs constant)
    "the four lane expressions of source K of WORD; REGS: (reg . lane) -> expression"
    (let* ((at (case k (0 64) (1 32) (otherwise 0)))
           (operand (ldb (byte 18 at) word))
           (type (ldb (byte 2 0) operand)) (index (ldb (byte 6 2) operand))
           (prec (ldb (byte 3 (case k (0 51) (1 54) (otherwise 57))) word))
           (abs (ldb (byte 1 (case k (0 93) (1 50) (otherwise 18))) word))
           (neg (ldb (byte 1 17) operand)))
      (unless (= prec 0) (fp-shape-refuse word (format nil "source ~D has a precision modifier" k)))
      (when (= (ldb (byte 1 8) operand) 1) (fp-shape-refuse word (format nil "source ~D is a half register" k)))
      (let ((raw (case type
                   (0 (loop for l below 4 collect (or (gethash (cons index l) regs) (fp-shape-leaf "R" index l))))
                   (1 (when (= (ldb (byte 1 30) word) 1) (fp-shape-refuse word "an indexed input"))
                      (let ((i (ldb (byte 4 109) word)))
                        (when (or (= i 1) (= i 2)) (fp-shape-refuse word "a colour input (clamped)"))
                        (when (and (>= i 4) (<= i 13) (= (ldb (byte 1 31) word) 1))
                          (fp-shape-refuse word "a perspective input"))
                        (loop for l below 4 collect (fp-shape-leaf "IN" i l))))
                   (2 (loop for l below 4 collect (ldb (byte 32 (* 32 (- 3 l))) constant)))
                   (otherwise (fp-shape-refuse word (format nil "source ~D has register type 3" k))))))
        (loop for l below 4
              collect (let ((x (nth (ldb (byte 2 (+ 9 (* 2 l))) operand) raw)))
                        (when (= abs 1) (setq x `(fabs :f32 ,x)))
                        (when (= neg 1) (setq x `(fneg :f32 ,x)))
                        x)))))

  (defun fp-shape (address &optional (limit 256))
    "the program at guest ADDRESS run symbolically: ((reg lane expression) ...) of each lane it
     writes (its last value), registers in order"
    (let ((regs (make-hash-table :test 'equal)) (written nil) (slot 0))
      (loop
        (when (>= slot limit) (error "fp-shape: no end within ~D slots" limit))
        (let* ((word (isa.rsx:fp-fetch address slot)) (insn (fp-shape-insn word))
               (constant (if (= (isa.rsx:fp-has-constant word) 1) (isa.rsx:fp-fetch address (+ slot 1)) 0)))
          (unless (= (ldb (byte 3 82) word) 7) (fp-shape-refuse word "a condition"))
          (dolist (f '((126 "saturation") (104 "setcc") (103 "a half destination") (125 "no destination")))
            (when (= (ldb (byte 1 (first f)) word) 1) (fp-shape-refuse word (second f))))
          (unless (= (ldb (byte 3 60) word) 0) (fp-shape-refuse word "scaling"))
          (unless (= (ldb (byte 2 118) word) 0) (fp-shape-refuse word "a precision"))
          (when (string= (symbol-name (insn-name insn)) "TEX")
            ;; a 2D sample of unit TEX at the first source's x y: each lane is the sampled texel's
            ;; (FP-SHAPE-TEXEL, a nearest sample: its sampler is the draw's to hold, GFX-BILINEAR-REFUSAL)
            (when (= (ldb (byte 1 117) word) 1) (fp-shape-refuse word "a sign expansion (bx2)"))
            (let ((c (fp-shape-source word 0 regs constant)) (unit (ldb (byte 4 113) word))
                  (dreg (ldb (byte 6 97) word)))
              (dotimes (l 4)
                (when (logbitp (+ 105 l) word)
                  (setf (gethash (cons dreg l) regs) `(fp-shape-texel ,unit ,l ,(first c) ,(second c)))
                  (pushnew (cons dreg l) written :test #'equal)))))
          (unless (member (symbol-name (insn-name insn)) '("NOP" "TEX") :test #'string=)
            (multiple-value-bind (params body sources) (rsxspv-lane-map insn)
              (unless params (fp-shape-refuse word "not a lane map (written by hand)"))
              (let ((lanes (mapcar (lambda (s)
                                     (let ((v (fp-shape-source word (second s) regs constant)))
                                       (if (string= (symbol-name (car s)) "FP-SRCX") (list (first v) (first v) (first v) (first v)) v)))
                                   sources))
                    (dreg (ldb (byte 6 97) word)))
                (dotimes (l 4)
                  (when (logbitp (+ 105 l) word)
                    (setf (gethash (cons dreg l) regs)
                          (canon (sublis (mapcar (lambda (p v) (cons p (nth l v))) params lanes) body)))
                    (pushnew (cons dreg l) written :test #'equal))))))
          (setq slot (+ slot 1 (isa.rsx:fp-has-constant word)))
          (when (= (ldb (byte 1 96) word) 1) (return))))
      (mapcar (lambda (k) (list (car k) (cdr k) (gethash k regs)))
              (sort written (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))))

  (defun fp-shape-leaves (expr)
    "the register leaves (R<n>.<c>, IN<n>.<c>) EXPR reads"
    (let ((out nil))
      (labels ((walk (x)
                 (cond ((and (symbolp x) x (let ((n (symbol-name x))) (and (> (length n) 3) (find #\. n)
                                                                           (or (string= "R" n :end2 1) (string= "IN" n :end2 2)))))
                        (pushnew x out))
                       ((consp x) (mapc #'walk x)))))
        (walk expr))
      (nreverse out)))

  (defvar *shapes* nil "((name vars pattern replacement guard) ...): DEFSHAPE's, in order")

  ;; a shape's meaning reads textures through these, on the texture its check binds: a linear
  ;; R8G8B8A8_UNORM texture (*SHAPE-TEXTURE*: address pitch width height)
  (defvar *shape-texture* (list #x40000 0 0 0))
  (defvar *shape-gfx* (make-gfx))
  (defun fp-shape-texel (unit lane u v)
    "lane LANE of unit UNIT's nearest sample at U V (single-float bits), on *SHAPE-TEXTURE*"
    (declare (ignore unit))
    (unless (find-package :isa.vk)
      (error "fp-shape-texel requires isa.vk"))
    (destructuring-bind (address pitch width height) *shape-texture*
      (let* ((pkg (find-package :isa.vk))
             (fmt (eval (list (intern "VK-VALUE" pkg) (intern "VK_FORMAT_R8G8B8A8_UNORM" pkg)))))
        (vec4-ref (funcall (intern "GFX-SAMPLE-NEAREST" :core) *shape-gfx* fmt address pitch width height u v)
                  lane))))
  (defun fp-shape-texel-linear (unit lane u v bits)
    "lane LANE of unit UNIT's linear sample at U V, weights rounded to BITS bits, on *SHAPE-TEXTURE*"
    (declare (ignore unit))
    (unless (find-package :isa.vk)
      (error "fp-shape-texel-linear requires isa.vk"))
    (destructuring-bind (address pitch width height) *shape-texture*
      (let* ((pkg (find-package :isa.vk))
             (fmt (eval (list (intern "VK-VALUE" pkg) (intern "VK_FORMAT_R8G8B8A8_UNORM" pkg)))))
        (vec4-ref (funcall (intern "GFX-SAMPLE-LINEAR" :core) *shape-gfx* fmt address pitch width height u v bits)
                  lane))))

  (defun shape-alternatives (expr kind)
    "the replacements of the shapes EXPR matches and whose guard holds on the binding (the
     cover's *ALTERNATIVES*)"
    (declare (ignore kind))
    (loop for (name vars pattern replacement guard) in *shapes*
          for b = (unify pattern expr vars nil)
          unless (or (eq b :fail)
                     (and guard (not (eval `(let ,(mapcar (lambda (v) (list v (list 'quote (cdr (assoc v b))))) vars)
                                              (declare (ignorable ,@vars))
                                              ,guard)))))
            collect (sublis b replacement)))

  (defparameter *shape-specials*
    '(0 #x80000000 #x7F800000 #xFF800000 #x7FC00000 #xFFC00000 #x7F800001 #x00000001 #x80000001
      #x00800000 #x7F7FFFFF #xFF7FFFFF #x3F800000 #xBF800000 #x3F000000 #xBF000000)
    "f32 lanes every shape is checked on: zeros, infinities, NaNs (quiet, signalling), the
     smallest subnormal and normal, the largest, 1, -1, 1/2, -1/2")

  (defun shape-check (name vars pattern replacement &optional (samples 4096))
    "the lanes on which PATTERN and REPLACEMENT differ, VARS taking every special value (and
     random ones): nil when they agree; else the first such binding"
    (let ((seed 20261203))
      (flet ((rnd () (setq seed (ldb (byte 64 0) (+ (* seed 6364136223846793005) 1442695040888963407)))
               (ldb (byte 32 16) seed))
             (run (form binding) (eval `(let ,binding (declare (ignorable ,@vars)) ,form))))
        ;; every combination of the special values (up to two variables), then random lanes
        (let ((cases (append (if (<= (length vars) 2)
                                 (let ((combos (list nil)))
                                   (dolist (v vars combos)
                                     (declare (ignore v))
                                     (setq combos (loop for c in combos append (loop for x in *shape-specials* collect (cons x c))))))
                                 (mapcar (lambda (x) (mapcar (lambda (v) (declare (ignore v)) x) vars)) *shape-specials*))
                             (loop repeat samples collect (mapcar (lambda (v) (declare (ignore v)) (rnd)) vars)))))
          (dolist (c cases nil)
            (let ((binding (mapcar #'list vars c)))
              (unless (= (run pattern binding) (run replacement binding))
                (return (list name binding)))))))))

  (defmacro defshape (name vars pattern replacement &key guard check)
    "PATTERN (over the lane variables VARS) equals REPLACEMENT where a program makes it: proved by
     SHAPE-CHECK when it is defined, refused otherwise. GUARD, a form over VARS, must hold on a
     match (constants the program bound: a size and its inverse). CHECK, a function of name,
     vars, pattern, replacement and guard returning nil or the failing case, stands in for
     SHAPE-CHECK where the shape holds only within a tolerance"
    (let ((bad (if check
                   (funcall (eval check) name vars pattern replacement guard)
                   (shape-check name vars pattern replacement))))
      (when bad
        (error "shape ~A: its pattern and replacement differ at ~S" name (second bad)))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *shapes* (append (remove ',name *shapes* :key #'first)
                                (list (list ',name ',vars ',pattern ',replacement ',guard))))
         ',name)))

  (defun fp-shape-sample-tiles (expr)
    "tiles for the texture samples of EXPR and of the shapes' replacements: for each unit and
     lane EXPR samples, its nearest sample, and its linear one at each weight precision a shape
     replaces samples with. Both are OpImageSampleExplicitLod, which ucas does not price: each
     costs the unpriced class (spirv/cost.lisp), the same for both"
    (let ((uses nil) (precisions nil) (tiles nil))
      (labels ((walk (x)
                 (when (consp x)
                   (when (eq (car x) 'fp-shape-texel) (pushnew (list (second x) (third x)) uses :test #'equal))
                   (mapc #'walk x))))
        (walk expr))
      (dolist (s *shapes*)
        (let ((r (fourth s)))
          (when (and (consp r) (eq (car r) 'fp-shape-texel-linear)) (pushnew (sixth r) precisions))))
      (dolist (u (reverse uses) (nreverse tiles))
        (push (list :op "OpImageSampleExplicitLod" :rkind :f32 :params '(su sv) :okinds '(:f32 :f32)
                    :body `(fp-shape-texel ,(first u) ,(second u) su sv))
              tiles)
        (dolist (b precisions)
          (push (list :op "OpImageSampleExplicitLod" :rkind :f32 :params '(su sv) :okinds '(:f32 :f32)
                      :body `(fp-shape-texel-linear ,(first u) ,(second u) su sv ,b))
                tiles)))))

  (defun fp-shape-cover (expr)
    "the cheapest cover of the lane EXPR by the SPIR-V float tiles, its samples' and the shapes:
     cost and plan"
    (let* ((host (spv-float-host *rsxspv-fenv*))
           (tiles (append (fp-shape-sample-tiles expr) (funcall (getf host :tiles)))))
      (with-isel-host ((list* :tiles (lambda () tiles) host))
        (let ((*alternatives* #'shape-alternatives) (*uwidth-leaf* nil))
          (cover (explicit-conditions expr) :f32 (fp-shape-leaves expr) (make-hash-table :test 'equal)))))))

;; FLR then ADD of the negated floor: FRC's x - floor(x), which SPIR-V
;; covers with one operation fewer. The first shape, to show the mechanism;
;; it happens to hold for any b as well (a NaN gives the default NaN on both
;; sides: core's IEEE-ADD), so it could be a rewrite of the vocabulary.
(defshape floor-subtract (x)
  (fadd :f32 :rne x (logxor (fround-int :f32 :rdn x) 2147483648))
  (fsub :f32 :rne x (fround-int :f32 :rdn x)))


;;; ---- the bilinear shape: four nearest taps weighted by hand, one linear sample -----------------
;;;
;;; A program that filters by hand (what a game does for a format its GPU
;;; does not filter): the texel-space position p = uv * size - 0.5, its
;;; fraction f (the weights) and floor, the centres of the four texels
;;; around p sampled with the nearest filter, and three LRPs. No real
;;; program doing it is known yet: BILINEAR-PROGRAM is a synthetic one. A
;;; linear sample makes the same value but rounds each weight to
;;; subTexelPrecisionBits bits, so the shape holds within 2^-bits of the
;;; four taps' range (half a step on each axis; a device that truncates
;;; doubles it), checked by BILINEAR-ERROR, and only where those bits are 8
;;; or more (Liz, #agents): about one step of an 8-bit UNORM, where the
;;; spec's 4 bits of Vulkan 1.3 make sixteen. A build on the spec's limits
;;; has no such shape. Whether a draw may take it (its texture's format
;;; and size, its sampler, its mipmaps, what is done to each tap) is the
;;; draw's: GFX-BILINEAR-REFUSAL (src/isa/vk/format.lisp).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun shape-f32 (n)
    "the single-float bits of the whole number N"
    (int-to-f :f32 :rne n))

  (defun shape-constant (x y z w)
    "a fragment-program constant slot of four single-float bits"
    (logior (ash x 96) (ash y 64) (ash z 32) w))

  (defun shape-store (address slots)
    "a program's SLOTS written to guest memory at ADDRESS, where FP-SHAPE reads it"
    (loop for w in (isa.rsx::fp-memory-words slots) for a from address by 4 do (mem-write 32 a w)))

  (defun bilinear-program (&key (width 13) (height 7) (unit 3) (centre t) (inverse-width width))
    "a hand-filtering program's slots (fp-assemble), its result in R0: unit UNIT's WIDTH x HEIGHT
     texels around TEX0's coordinates, weighted by the point's place among them. The defaults
     make the shape's program (sizes unlike its other constants); CENTRE nil samples the
     texels' corners and INVERSE-WIDTH sets the size whose inverse steps between texels across:
     programs the shape must not match"
    (let* ((tex (isa.rsx::fp-src-bits :input 0)) (c (isa.rsx::fp-src-bits :const 0)) (half #x3F000000)
           (iw (fdiv :f32 :rne (shape-f32 1) (shape-f32 inverse-width)))
           (ih (fdiv :f32 :rne (shape-f32 1) (shape-f32 height))))
      (flet ((op (name &rest keys) (apply #'isa.rsx::fp-assemble name keys))
             (temp (n &rest keys) (apply #'isa.rsx::fp-src-bits :temp n keys)))
        (append
         ;; R0.xy = uv * size - 0.5; R1.xy its fraction, the weights; R0.xy its floor
         (list (op 'isa.rsx::mad :dst 0 :mask "xy" :attr 4 :src0 tex :src1 c
                   :src2 (isa.rsx::fp-src-bits :const 0 :swz "zzzz" :neg t))
               (shape-constant (shape-f32 width) (shape-f32 height) half 0)
               (op 'isa.rsx::frc :dst 1 :mask "xy" :src0 (temp 0))
               (op 'isa.rsx::flr :dst 0 :mask "xy" :src0 (temp 0)))
         ;; R0.xy = (floor + 0.5) / size, the first texel's centre (its corner without CENTRE)
         (when centre
           (list (op 'isa.rsx::add :dst 0 :mask "xy" :src0 (temp 0)
                     :src1 (isa.rsx::fp-src-bits :const 0 :swz "zzzz"))
                 (shape-constant 0 0 half 0)))
         (list (op 'isa.rsx::mul :dst 0 :mask "xy" :src0 (temp 0) :src1 c)
               (shape-constant iw ih 0 0)
               ;; R3 R4 R5: the texels a step right, a step down, both
               (op 'isa.rsx::add :dst 3 :mask "xy" :src0 (temp 0) :src1 c) (shape-constant iw 0 0 0)
               (op 'isa.rsx::add :dst 4 :mask "xy" :src0 (temp 0) :src1 c) (shape-constant 0 ih 0 0)
               (op 'isa.rsx::add :dst 5 :mask "xy" :src0 (temp 0) :src1 c) (shape-constant iw ih 0 0)
               (op 'isa.rsx::tex :dst 2 :tex unit :src0 (temp 0))
               (op 'isa.rsx::tex :dst 3 :tex unit :src0 (temp 3))
               (op 'isa.rsx::tex :dst 4 :tex unit :src0 (temp 4))
               (op 'isa.rsx::tex :dst 5 :tex unit :src0 (temp 5))
               ;; R2 = lerp(t00, t10, f.x), R4 = lerp(t01, t11, f.x), R0 = lerp(R2, R4, f.y)
               (op 'isa.rsx::lrp :dst 2 :src0 (temp 1 :swz "xxxx") :src1 (temp 3) :src2 (temp 2))
               (op 'isa.rsx::lrp :dst 4 :src0 (temp 1 :swz "xxxx") :src1 (temp 5) :src2 (temp 4))
               (op 'isa.rsx::lrp :dst 0 :src0 (temp 1 :swz "yyyy") :src1 (temp 4) :src2 (temp 2) :end t))))))

  (defun bilinear-shape (bits &optional (address #x7F000))
    "the bilinear shape for weights of BITS bits: (vars pattern replacement guard). The pattern
     is any lane of BILINEAR-PROGRAM's R0, its sizes, their inverses, its unit, the lane and the
     coordinates made variables; the guard, that the inverses are the sizes'"
    (shape-store address (bilinear-program))
    (let* ((expr (third (find-if (lambda (x) (and (= (first x) 0) (= (second x) 0))) (fp-shape address))))
           (lits (list (cons (shape-f32 13) 'sw) (cons (shape-f32 7) 'sh)
                       (cons (fdiv :f32 :rne (shape-f32 1) (shape-f32 13)) 'siw)
                       (cons (fdiv :f32 :rne (shape-f32 1) (shape-f32 7)) 'sih)))
           (in-x (fp-shape-leaf "IN" 4 0)) (in-y (fp-shape-leaf "IN" 4 1)))
      (labels ((walk (x)
                 (cond ((and (integerp x) (assoc x lits)) (cdr (assoc x lits)))
                       ((eq x in-x) 'su)
                       ((eq x in-y) 'sv)
                       ((and (consp x) (eq (car x) 'fp-shape-texel))
                        (list* 'fp-shape-texel 'sunit 'slane (mapcar #'walk (cdddr x))))
                       ((consp x) (mapcar #'walk x))
                       (t x))))
        (list '(su sv sw sh siw sih sunit slane) (walk expr)
              `(fp-shape-texel-linear sunit slane su sv ,bits)
              '(and (integerp sw) (integerp sh) (integerp siw) (integerp sih)
                    (= siw (fdiv :f32 :rne #x3F800000 sw)) (= sih (fdiv :f32 :rne #x3F800000 sh)))))))

  (defun bilinear-error (bits &optional (cases 1000) (tolerance-bits bits))
    "the bilinear shape for BITS-bit weights against its replacement, on random R8G8B8A8_UNORM
     textures of 2 to 16 texels a side, coordinates from -1 to 2 (repeated) and lanes -> the
     largest difference, in hundredths of an 8-bit UNORM step, and the first case off by more
     than 2^-TOLERANCE-BITS of its four taps' range (and 2^-20 for the roundings), or nil"
    (destructuring-bind (vars pattern replacement guard) (bilinear-shape bits)
      (declare (ignore guard))
      (let ((seed 20261204) (taps nil) (worst 0) (bad nil)
            (step (ash (- 127 tolerance-bits) 23)) (slack (ash 107 23)) (texels #x40000))
        (labels ((rnd (n)
                   (setq seed (ldb (byte 64 0) (+ (* seed 6364136223846793005) 1442695040888963407)))
                   (mod (ldb (byte 32 16) seed) n))
                 (coordinate ()
                   (fsub :f32 :rne (fdiv :f32 :rne (shape-f32 (rnd 12288)) (shape-f32 4096)) (shape-f32 1)))
                 (find-taps (x)
                   (when (consp x)
                     (if (eq (car x) 'fp-shape-texel) (pushnew x taps :test #'equal) (mapc #'find-taps x)))))
          (find-taps pattern)
          (dotimes (k cases)
            (when (= (mod k 50) 0)
              (dotimes (i 1024) (mem-write 8 (+ texels i) (rnd 256))))
            (let* ((w (+ 2 (rnd 15))) (h (+ 2 (rnd 15))) (u (coordinate)) (v (coordinate)) (lane (rnd 4))
                   (binding (list (list 'su u) (list 'sv v) (list 'sw (shape-f32 w)) (list 'sh (shape-f32 h))
                                  (list 'siw (fdiv :f32 :rne (shape-f32 1) (shape-f32 w)))
                                  (list 'sih (fdiv :f32 :rne (shape-f32 1) (shape-f32 h)))
                                  (list 'sunit 0) (list 'slane lane))))
              (setq *shape-texture* (list texels (* 4 w) w h))
              (flet ((run (form) (eval `(let ,binding (declare (ignorable ,@vars)) ,form))))
                (let* ((got (run pattern)) (want (run replacement)) (tv (mapcar #'run taps))
                       (hi (first tv)) (lo (first tv)))
                  (dolist (x (rest tv))
                    (when (= (flt :f32 hi x) 1) (setq hi x))
                    (when (= (flt :f32 x lo) 1) (setq lo x)))
                  (let* ((diff (fabs :f32 (fsub :f32 :rne got want)))
                         (tol (fadd :f32 :rne (fmul :f32 :rne (fsub :f32 :rne hi lo) step) slack)))
                    (setq worst (max worst (fcvt-to-int :f32 :rne (fmul :f32 :rne diff (shape-f32 25500)) 0 100000000)))
                    (when (and (null bad) (= (flt :f32 tol diff) 1))
                      (setq bad (list :width w :height h :u u :v v :lane lane :hand got :linear want)))))))))
        (values worst bad))))

  (defun bilinear-defshape (bits &optional (cases 1000))
    "the DEFSHAPE of the bilinear shape for BITS-bit weights, checked by BILINEAR-ERROR"
    (destructuring-bind (vars pattern replacement guard) (bilinear-shape bits)
      `(defshape bilinear ,vars ,pattern ,replacement :guard ,guard
         :check (lambda (&rest args)
                  (declare (ignore args))
                  (multiple-value-bind (worst bad) (bilinear-error ,bits ,cases)
                    (declare (ignore worst))
                    (and bad (list 'bilinear bad))))))))

;; only where the device rounds weights to 8 bits or more (Liz's choice)
(defmacro define-bilinear-shape ()
  (let ((pkg (find-package :isa.vk)))
    (when pkg
      (let ((bits (funcall (intern "VK-LIMIT-VALUE" pkg) (intern "SUB-TEXEL-PRECISION-BITS" pkg))))
        (when (>= bits 8) (bilinear-defshape bits 300))))))
(define-bilinear-shape)
