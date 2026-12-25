;;;; ref.lisp - the reference SGX's draw: the programs on the USSE interpreter, a rasterizer, the surface in device memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Where the SGX is the GPU host and there is no Vita, the platform's SceGxm is this reference
;;;; (host.lisp's reference bodies): the commands set *SGX-REF*, and a draw runs here, on the
;;;; device memory (src/isa/usse/dev.lisp, a block of its own: the maintainer's answer B).
;;;;
;;;;   vertices   each index of the draw (U16 or U32 at the index address) fetches each attribute
;;;;              from its stream (address + index * stride + offset) into PA at the attribute's
;;;;              register; the vertex GXP runs on the USSE interpreter (src/isa/usse: GXP-RUN);
;;;;              O0..3 is the position, then the varyings its vo1 and vo2 name, in ScarletNX's order
;;;;              (vertex_outputs: colour 0, colour 1, fog, texture coordinates 0..9) [SCARLETNX]
;;;;   window     the viewport on: x' = x offset + x scale * x / w (and y); off: x / w, y / w, the
;;;;              position in pixels [SCARLETNX src/vita/gpu/usse.c, vertex_outputs] *(unverified)*
;;;;   raster     triangles (a list), at the pixel centres, the vertices in 1/16 pixel (the SGX's
;;;;              precision *(unverified)*); a pixel on an edge is drawn when the triangle lies to its
;;;;              right or below (the top-left rule *(unverified)*); the region clip and the cull of
;;;;              the abstract state GXM-DERIVE gives (one description of them)
;;;;   fragments  the varyings interpolated with 1 / w into PA by the fragment GXP's input
;;;;              descriptors (ScarletNX fragment_inputs: F32 ones), the fragment GXP run; its colour
;;;;              in PA (O with the native colour flag) at the output register, F32
;;;;   surface    the colour written in the surface's format, each field from its F32 channel
;;;;              (TEXFMT-F32-UNORM), blended over the stored pixel when the blend is on (blend.lisp:
;;;;              the abstract state's functions and factors, F32 steps *(unverified)*), through the
;;;;              colour mask
;;;;
;;;; What it does not do is named, counted and said once (REF-REFUSE): another topology, a format
;;;; of attribute or input other than F32, a surface not linear or not of unorm fields,
;;;; a depth or stencil surface, more than +REF-MAX-VERTICES+ indices, a program's exception.

(in-package :isa.gxm)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ref-reasons*
    '((+ref-topology+ "a topology other than a triangle list")
      (+ref-attribute+ "a vertex attribute of a format other than F32 or UNTYPED")
      (+ref-vertices+ "more indices in one draw than the reference keeps (64)")
      (+ref-surface+ "a colour surface that is not linear, or whose fields are not all unorm in one word")
      (+ref-blend+ "blending (no longer refused: blend.lisp; the reason kept for the counts' order)")
      (+ref-depth+ "a depth or stencil surface (the reference has no depth test)")
      (+ref-input+ "a fragment input that is not an F32 varying, or a texture read")
      (+ref-program+ "a program stopped with an exception (illegal or unsupported) or no GXP header"))))

(defmacro define-ref-reasons ()
  `(progn ,@(loop for (name) in *ref-reasons* for i from 0 collect `(defconstant ,name ,i))
          (defun ref-reason-say (i)
            (declare (type u8 i))
            (case i ,@(loop for (nil text) in *ref-reasons* for i from 0
                            collect `(,i (host-write-string ,text))))
            nil)))
(define-ref-reasons)

(declaim (type (simple-array u32 (8)) *ref-count*) (type u64 *ref-pixels* *ref-draws*))
(defvar *ref-count* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *ref-pixels* 0)
(defparameter *ref-draws* 0)

(defun ref-refuse (why)
  "count reason WHY, say it the first time -> nil"
  (declare (type u8 why))
  (when (= (aref *ref-count* why) 0)
    (host-write-string "sgx reference: refused, not drawn: ")
    (ref-reason-say why)
    (host-write-string " (counted; said once)")
    (host-newline))
  (setf (aref *ref-count* why) (wrap 32 (+ (aref *ref-count* why) 1)))
  nil)

(defun ref-summary ()
  "the counts at exit"
  (host-write-string "sgx reference: ") (host-write-udec *ref-draws*) (host-write-string " draws, ")
  (host-write-udec *ref-pixels*) (host-write-string " pixels")
  (host-newline)
  (dotimes (i 8)
    (unless (= (aref *ref-count* i) 0)
      (host-write-string "sgx reference: refused ") (ref-reason-say i) (host-write-string ": ")
      (host-write-udec (aref *ref-count* i)) (host-newline)))
  nil)

;;; ---- the surface's formats --------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ref-unorm-formats ()
    "every single-word unorm colour surface DEFTEXFMT (#x15400..#x154FF)"
    (loop for f in *texfmts*
          when (and (<= #x15400 (tf-code f) #x154FF) (= (length (tf-words f)) 1) (not (tf-codec f))
                    (every (lambda (fl) (string= (symbol-name (third fl)) "UNORM")) (texfmt-fields f)))
            collect f))

  (defun ref-field-shift (f name)
    (third (second (core::texfmt-field-value-form f name '((0 . p))))))

  (defun ref-ch-bit (fl)
    "colour-mask bit (0 A, 1 R, 2 G, 3 B) of field FL"
    (or (position (symbol-name (first fl)) '("A" "R" "G" "B") :test #'string=) 0)))

(defmacro define-ref-formats ()
  "Derive REF-PACK, REF-UNPACK, and REF-KEEP-MASK from GXM colour DEFTEXFMT declarations."
  (let ((fmts (ref-unorm-formats)))
    `(progn
       (defun ref-pack (code r g b a)
         "the pixel of format CODE for F32 channels R G B A (bits) -> value, bytes in bits 32..35 (0: unsupported)"
         (declare (type u32 code r g b a) (ignorable r g b a))
         (case code
           ,@(loop for f in fmts
                   collect `(,(tf-code f)
                             (logior (ash ,(texfmt-block-bytes f) 32)
                                     ,@(loop for fl in (texfmt-fields f)
                                             collect `(ash (texfmt-f32-unorm ,(nth (ref-ch-bit fl) '(a r g b)) ,(second fl))
                                                           ,(ref-field-shift f (first fl)))))))
           (otherwise 0)))
       (defun ref-unpack (code p ch)
         "channel CH (0 R, 1 G, 2 B, 3 A) of pixel P in format CODE as F32; missing: 0, alpha 1.0 *(unverified)*"
         (declare (type u32 code p ch))
         (case code
           ,@(loop for f in fmts
                   collect `(,(tf-code f)
                             (case ch
                               ,@(loop for sym in '(r g b a) for k from 0 for fl = (texfmt-field f sym)
                                       collect `(,k ,(if fl
                                                         (sgx-unorm-f32-form (core::texfmt-field-value-form f (first fl) '((0 . p)))
                                                                             (second fl))
                                                         (if (= k 3) #x3F800000 0))))
                               (otherwise 0))))
           (otherwise 0)))
       (defun ref-keep-mask (code m)
         "32-bit mask of fields kept for colour mask M (A R G B in bits 0..3) in format CODE"
         (declare (type u32 code m))
         (case code
           ,@(loop for f in fmts
                   collect `(,(tf-code f)
                             (logior ,@(loop for fl in (texfmt-fields f)
                                             collect `(if (logbitp ,(ref-ch-bit fl) m) 0
                                                          ,(ash (1- (ash 1 (second fl))) (ref-field-shift f (first fl))))))))
           (otherwise 0))))))
(define-ref-formats)

(defmacro ref-dev-read (bytes at)
  `(if (= ,bytes 2) (isa.usse:sgx-dev-read16 ,at) (isa.usse:sgx-dev-read32 ,at)))

(defmacro ref-dev-write (bytes at val)
  `(if (= ,bytes 2)
       (isa.usse:sgx-dev-write16 ,at (ldb (byte 16 0) ,val))
       (isa.usse:sgx-dev-write32 ,at (ldb (byte 32 0) ,val))))

;; the blend of a colour channel and of alpha (blend.lisp, the one description the planners match)
(defmacro define-ref-blend ()
  `(progn
     (defun ref-blend-color (op sf df s d sa da)
       (declare (type u32 op sf df s d sa da))
       ,(sgx-blend-form 'op 'sf 'df 's 'd 'sa 'da))
     (defun ref-blend-alpha (op sf df s d)
       (declare (type u32 op sf df s d))
       ,(sgx-blend-form 'op 'sf 'df 's 'd 's 'd t))))
(define-ref-blend)

;;; ---- the vertices ------------------------------------------------------------------------------

(defconstant +ref-max-vertices+ 64)
(defconstant +ref-vwords+ 64)            ; a vertex's outputs: the window position x y, 1 / w, the varyings

(declaim (type (simple-array u32 (4096)) *ref-vout*) (type (simple-array u8 (16)) *ref-loc-at* *ref-loc-n*)
         (type isa.usse:usse *ref-cpu*))
(defvar *ref-vout* (make-array 4096 :element-type 'u32 :initial-element 0))
;; varying location L (1 colour 0, 2 colour 1, 3 fog, 4..13 texture coordinates 0..9): its first word
;; in a vertex's varyings (#xFF none) and its components
(defvar *ref-loc-at* (make-array 16 :element-type 'u8 :initial-element #xFF))
(defvar *ref-loc-n* (make-array 16 :element-type 'u8 :initial-element 0))
(defvar *ref-cpu* (isa.usse:make-usse))

(defun ref-vertex-layout (vo1 vo2)
  "the varyings' places from the vertex GXP's vo1 and vo2 (ScarletNX vertex_outputs) -> their words"
  (declare (type u32 vo1 vo2))
  (let ((o 0))
    (declare (type u32 o))
    (dotimes (i 13)
      (let* ((info (if (>= i 3) (ldb (byte 3 (* 3 (- i 3))) vo2) 0))
             (present (case i (0 (ldb (byte 1 11) vo1)) (1 (ldb (byte 1 10) vo1)) (2 (ldb (byte 1 9) vo1))
                        (otherwise (if (/= info 0) 1 0))))
             (n (case i ((0 1) 4) (2 2)
                  (otherwise (+ (if (logbitp 0 info) 2 0) (if (logbitp 1 info) 1 0) (if (logbitp 2 info) 1 0))))))
        (declare (type u32 info present n))
        (if (= present 1)
            (setf (aref *ref-loc-at* (+ i 1)) o (aref *ref-loc-n* (+ i 1)) n o (+ o n))
            (setf (aref *ref-loc-at* (+ i 1)) #xFF (aref *ref-loc-n* (+ i 1)) 0))))
    o))

(defun ref-fetch (g index)
  "the attributes of vertex INDEX into PA -> 1, or 0 refused"
  (declare (type sgx g) (type u32 index))
  (dotimes (a (min (sgx-attr-count g) 16))
    (let* ((s (logand (aref (sgx-attr-stream g) a) 15))
           (at (wrap 32 (+ (aref (sgx-stream-address g) s) (* index (aref (sgx-stream-stride g) s))
                           (aref (sgx-attr-offset g) a)))))
      (declare (type u32 s at))
      ;; F32 (9) and UNTYPED (10): 32-bit words passed as they are (format.lisp)
      (unless (or (= (aref (sgx-attr-format g) a) 9) (= (aref (sgx-attr-format g) a) 10))
        (ref-refuse +ref-attribute+)
        (return-from ref-fetch 0))
      (dotimes (c (min (aref (sgx-attr-components g) a) 4))
        (let ((r (+ (aref (sgx-attr-register g) a) c)))
          (when (< r 256)
            (setf (aref (isa.usse:usse-pa *ref-cpu*) r) (isa.usse:sgx-dev-read32 (wrap 32 (+ at (* 4 c))))))))))
  1)

(defun ref-vertices (g n)
  "N vertices of the draw through the vertex program into *REF-VOUT* -> 1, or 0 refused"
  (declare (type sgx g) (type u32 n))
  (let ((p (isa.usse:gxp-parse (sgx-vertex-gxp g))) (v (sgx-viewport g)))
    (when (= (isa.usse:gxp-valid p) 0)
      (ref-refuse +ref-program+)
      (return-from ref-vertices 0))
    (let ((words (ref-vertex-layout (isa.usse:gxp-vo1 p) (isa.usse:gxp-vo2 p))))
      (declare (type u32 words))
      (dotimes (k n)
        (let* ((ibytes (if (= (sgx-index-format g) 0) 2 4))
               (index (ref-dev-read ibytes (wrap 32 (+ (sgx-indices g) (* ibytes k)))))
               (cpu *ref-cpu*) (base (* k +ref-vwords+)))
          (declare (type u32 ibytes index base))
          (isa.usse:usse-reset cpu 0)
          (when (= (ref-fetch g index) 0)
            (return-from ref-vertices 0))
          (unless (= (isa.usse:gxp-run cpu p 0 100000) 0)
            (ref-refuse +ref-program+)
            (return-from ref-vertices 0))
          (let* ((out (isa.usse:usse-out cpu))
                 (x (bits-f32 (aref out 0))) (y (bits-f32 (aref out 1))) (w (bits-f32 (aref out 3)))
                 (q (if (= w 0.0) 1.0 (/ 1.0 w))))
            (declare (type single-float x y w q))
            (if (= (sgx-viewport-on g) 1)
                (setf (aref *ref-vout* base) (f32-bits (+ (aref v 0) (* (aref v 1) x q)))
                      (aref *ref-vout* (+ base 1)) (f32-bits (+ (aref v 2) (* (aref v 3) y q))))
                (setf (aref *ref-vout* base) (f32-bits (* x q)) (aref *ref-vout* (+ base 1)) (f32-bits (* y q))))
            (setf (aref *ref-vout* (+ base 2)) (f32-bits q))
            (dotimes (i (min words (- +ref-vwords+ 3)))
              (setf (aref *ref-vout* (+ base 3 i)) (aref out (+ 4 i))))))))
    1))

;;; ---- the fragments -----------------------------------------------------------------------------

;; the fragment program's inputs: for each, its varying location, its PA register and its components
(declaim (type (simple-array u8 (16)) *ref-in-loc* *ref-in-pa* *ref-in-n*) (type u8 *ref-in-count*))
(defvar *ref-in-loc* (make-array 16 :element-type 'u8 :initial-element 0))
(defvar *ref-in-pa* (make-array 16 :element-type 'u8 :initial-element 0))
(defvar *ref-in-n* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *ref-in-count* 0)

(defun ref-varying-location (id)
  "a varying's id (info & #x4000F000) -> its location (ScarletNX fragment_inputs), 99 for none"
  (declare (type u32 id))
  (let ((k (ash id -12)))
    (cond ((/= (logand id #x40000FFF) 0) 99)
          ((<= k 9) (+ k 4))
          ((<= k 12) (- k 9))
          (t 99))))

(defun ref-inputs (p)
  "the fragment GXP P's input descriptors (ScarletNX fragment_inputs) -> 1, or 0 refused: F32
   varyings only, no texture read"
  (declare (type isa.usse:gxp p))
  (let ((pa 0) (k 0))
    (declare (type u32 pa k))
    (dotimes (i (min (isa.usse:gxp-in-count p) 16))
      (let* ((d (wrap 32 (+ (isa.usse:gxp-inputs p) (* 16 i))))
             (info (isa.usse:sgx-dev-read32 d)) (size (isa.usse:sgx-dev-read32 (wrap 32 (+ d 8))))
             (id (logand info #x4000F000)))
        (declare (type u32 d info size id))
        (unless (= (logand info #x40F) #xF)
          (ref-refuse +ref-input+)
          (return-from ref-inputs 0))
        (unless (= id #xF000)
          (let ((loc (ref-varying-location id)) (regs (+ (ldb (byte 2 4) size) 1)))
            (declare (type u32 loc regs))
            (unless (and (/= loc 99) (= (logand info #x30100000) #x100000) (< k 16))
              (ref-refuse +ref-input+)
              (return-from ref-inputs 0))
            (setf (aref *ref-in-loc* k) loc (aref *ref-in-pa* k) pa
                  (aref *ref-in-n* k) (min regs (+ (ldb (byte 2 22) info) 1)))
            (setq k (+ k 1) pa (+ pa regs))))))
    (setq *ref-in-count* k))
  1)

(defmacro ref-edge (ax ay bx by px py)
  "the edge function of A -> B at P (16ths of a pixel): positive on its right in y-down coordinates"
  `(- (* (- ,bx ,ax) (- ,py ,ay)) (* (- ,by ,ay) (- ,px ,ax))))

(defmacro ref-on-edge-in (ax ay bx by)
  "a point on the edge A -> B is drawn: the triangle lies to its right or below (top-left)"
  `(if (= ,by ,ay) (> ,bx ,ax) (< ,by ,ay)))

(defun ref-pixel (g p x y l0 l1 l2 v0 v1 v2 code bytes)
  "the fragment at X Y with weights L0 L1 L2 of vertices V0 V1 V2 (their *REF-VOUT* bases): the
   program run, its colour written -> 1, or 0 refused"
  (declare (type sgx g) (type isa.usse:gxp p) (type s64 x y) (type single-float l0 l1 l2)
           (type u32 v0 v1 v2 code bytes))
  (let* ((cpu *ref-cpu*) (vo *ref-vout*)
         (q0 (* l0 (bits-f32 (aref vo (+ v0 2))))) (q1 (* l1 (bits-f32 (aref vo (+ v1 2)))))
         (q2 (* l2 (bits-f32 (aref vo (+ v2 2))))) (qs (+ q0 q1 q2))
         (r (if (= qs 0.0) 0.0 (/ 1.0 qs))))
    (declare (type single-float q0 q1 q2 qs r))
    (isa.usse:usse-reset cpu 1)
    (dotimes (k *ref-in-count*)
      (let ((at (aref *ref-loc-at* (aref *ref-in-loc* k))))
        (dotimes (c (* 4 (aref *ref-in-n* k)))
          (setf (aref (isa.usse:usse-pa cpu) (+ (* 4 (aref *ref-in-pa* k)) c))
                (if (or (= at #xFF) (>= c (aref *ref-loc-n* (aref *ref-in-loc* k))))
                    0
                    (f32-bits (* r (+ (* q0 (bits-f32 (aref vo (+ v0 3 at c))))
                                      (* q1 (bits-f32 (aref vo (+ v1 3 at c))))
                                      (* q2 (bits-f32 (aref vo (+ v2 3 at c))))))))))))
    (unless (= (isa.usse:gxp-run cpu p 0 100000) 0)
      (ref-refuse +ref-program+)
      (return-from ref-pixel 0))
    (when (= (isa.usse::usse-killed cpu) 0)
      (let* ((native (logbitp 6 (isa.usse:gxp-flags p)))
             (o (if (and (not native) (= (isa.usse:gxp-out-type p) 1)) (isa.usse:gxp-out-reg p) 0))
             (bank (if native (isa.usse:usse-out cpu) (isa.usse:usse-pa cpu)))
             (at (wrap 32 (+ (sgx-color-data g) (* bytes (+ x (* y (sgx-color-stride g)))))))
             (sr (aref bank o)) (sg (aref bank (+ o 1))) (sb (aref bank (+ o 2))) (sa (aref bank (+ o 3)))
             (old (ref-dev-read bytes at))
             (gfx (sgx-gfx g))
             (v (if (= (gs blend 0 enable) 1)
                    ;; blended over the stored pixel (blend.lisp)
                    (let ((op (gs blend 0 color-op)) (sf (gs blend 0 src-color)) (df (gs blend 0 dst-color))
                          (da (ref-unpack code old 3)))
                      (declare (type u32 op sf df da))
                      (ref-pack code (ref-blend-color op sf df sr (ref-unpack code old 0) sa da)
                                (ref-blend-color op sf df sg (ref-unpack code old 1) sa da)
                                (ref-blend-color op sf df sb (ref-unpack code old 2) sa da)
                                (ref-blend-alpha (gs blend 0 alpha-op) (gs blend 0 src-alpha) (gs blend 0 dst-alpha) sa da)))
                    (ref-pack code sr sg sb sa)))
             (keep (ref-keep-mask code (ldb (byte 4 0) (sgx-blend-info g)))))
        (declare (type u64 v) (type u32 keep at sr sg sb sa old))
        (ref-dev-write bytes at (logior (logand v (lognot keep)) (logand keep old)))
        (setq *ref-pixels* (+ *ref-pixels* 1))))
    1))

(defmacro ref-sub (bits)
  "a window coordinate (F32 BITS) in 16ths of a pixel, the nearest"
  `(floor (+ (* 16.0 (bits-f32 ,bits)) 0.5)))

(defun ref-triangle (g p v0 v1 v2 code bytes)
  "the triangle of vertices V0 V1 V2 (*REF-VOUT* bases) -> 1, or 0 refused"
  (declare (type sgx g) (type isa.usse:gxp p) (type u32 v0 v1 v2 code bytes))
  (let* ((gfx (sgx-gfx g)) (vo *ref-vout*)
         (ax (ref-sub (aref vo v0))) (ay (ref-sub (aref vo (+ v0 1))))
         (bx (ref-sub (aref vo v1))) (by (ref-sub (aref vo (+ v1 1))))
         (cx (ref-sub (aref vo v2))) (cy (ref-sub (aref vo (+ v2 1))))
         (area (ref-edge ax ay bx by cx cy)) (t1 0) (t2 0) (tv 0))
    (declare (type s64 ax ay bx by cx cy area t1 t2) (type u32 tv))
    ;; the cull: SceGxm's clockwise is a positive area here (y down) *(unverified)*
    (when (or (= area 0)
              (and (= (gs raster cull-mode) (gfx-code cull-mode back))
                   (if (= (gs raster front-face) (gfx-code front-face clockwise)) (< area 0) (> area 0))))
      (return-from ref-triangle 1))
    ;; one winding: B and C swapped for the other
    (when (< area 0)
      (setq t1 bx t2 by tv v1 bx cx by cy v1 v2 cx t1 cy t2 v2 tv area (- area)))
    (let* ((sx (gs scissor 0 x)) (sy (gs scissor 0 y))
           (x0 (max sx 0 (floor (min ax bx cx) 16)))
           (y0 (max sy 0 (floor (min ay by cy) 16)))
           (x1 (min (+ sx (gs scissor 0 width) -1) (+ (floor (max ax bx cx) 16) 1) (- (sgx-color-width g) 1)))
           (y1 (min (+ sy (gs scissor 0 height) -1) (+ (floor (max ay by cy) 16) 1) (- (sgx-color-height g) 1)))
           (fa (float area 1.0)) (y y0))
      (declare (type s64 sx sy x0 y0 x1 y1 y) (type single-float fa))
      (loop
        (when (> y y1) (return))
        (let ((x x0))
          (declare (type s64 x))
          (loop
            (when (> x x1) (return))
            (let* ((px (+ (* 16 x) 8)) (py (+ (* 16 y) 8))
                   (e0 (ref-edge bx by cx cy px py)) (e1 (ref-edge cx cy ax ay px py))
                   (e2 (ref-edge ax ay bx by px py)))
              (declare (type s64 px py e0 e1 e2))
              (when (and (or (> e0 0) (and (= e0 0) (ref-on-edge-in bx by cx cy)))
                         (or (> e1 0) (and (= e1 0) (ref-on-edge-in cx cy ax ay)))
                         (or (> e2 0) (and (= e2 0) (ref-on-edge-in ax ay bx by))))
                (when (= (ref-pixel g p x y (/ (float e0 1.0) fa) (/ (float e1 1.0) fa) (/ (float e2 1.0) fa)
                                    v0 v1 v2 code bytes)
                         0)
                  (return-from ref-triangle 0))))
            (setq x (+ x 1))))
        (setq y (+ y 1))))
    1))

(defun gxm-ref-draw (g)
  "the draw G holds, on the reference SGX"
  (declare (type sgx g))
  (setq *ref-draws* (+ *ref-draws* 1))
  (gxm-derive g)
  (let* ((n (sgx-count g)) (code (gxm-color-format (sgx-color-format g)))
         (packed (ref-pack code 0 0 0 0)) (bytes (ldb (byte 4 32) packed)))
    (declare (type u32 n code bytes) (type u64 packed))
    (cond ((= (sgx-color-data g) 0) nil)
          ((/= (ldb (byte 3 26) (sgx-primitive g)) 0) (ref-refuse +ref-topology+))
          ((> n +ref-max-vertices+) (ref-refuse +ref-vertices+))
          ((or (/= (sgx-color-type g) 0) (= bytes 0) (> bytes 4) (= bytes 3)) (ref-refuse +ref-surface+))
          ((/= (sgx-depth-format g) 0) (ref-refuse +ref-depth+))
          ((= (ref-vertices g n) 0) nil)
          (t
           (let ((p (isa.usse:gxp-parse (sgx-fragment-gxp g))))
             (cond ((= (isa.usse:gxp-valid p) 0) (ref-refuse +ref-program+))
                   ((= (ref-inputs p) 0) nil)
                   (t
                    (dotimes (t3 (floor n 3))
                      (when (= (ref-triangle g p (* +ref-vwords+ (* 3 t3)) (* +ref-vwords+ (+ (* 3 t3) 1))
                                             (* +ref-vwords+ (+ (* 3 t3) 2)) code bytes)
                               0)
                        (return)))))))))
  nil)
