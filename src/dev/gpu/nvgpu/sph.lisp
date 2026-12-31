;;;; sph.lisp - the shader program header (SPH): its fields, the attribute words its maps name, a dual vertex program's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A Maxwell program starts with a header of +SPH-WORDS+ (20) words; its
;;;; code follows at word 20 (byte 80). The fields are NVIDIA's
;;;; ([OPENGPUDOC] cla097sph.h, gen/sph.lisp: SPHV3T1_ for type 1, the
;;;; vertex, tessellation and geometry programs, and SPHV3T2_ for type 2, the
;;;; pixel programs), read by name with MXS: (mxs :vtg words shader-type),
;;;; (mxs :ps words generic-imap-x 3). SPH_TYPE, at the same bits in both,
;;;; says which.
;;;;
;;;; Version 4 (SM73 and later: the Switch 2's SM86) is a header of
;;;; +SPH4-WORDS+ (32) words, 128 bytes ([NAK] sph.rs:
;;;; SPHV4_SHADER_HEADER_SIZE, and version 4 where sm >= 73; [SCARLETNX]
;;;; ounce.md: a graphics program starts with a 128-byte header of version
;;;; 4). Its fields are clc797sph.h's (SPHV4T1_, SPHV4T2_: the kinds :vtg4
;;;; and :ps4). Its maps are where version 3 has them, the same bits for the
;;;; same words (gen/sph.lisp; DEFINE-SPH-READERS takes each start from the
;;;; version's own fields): MX-SPH4-INPUT and MX-SPH4-OUTPUT read them.
;;;; Version 4 has no tessellation level bits (IMAP_TESSELLATION_*), and its
;;;; new words (the VMAP, the barycentrics, the viewport masks and the _EXT
;;;; maps of type 2) are fields only: no attribute word of SM86's spaces
;;;; (src/isa/nvsass/sm86-io.lisp) is read through them yet.
;;;;
;;;; The maps. IMAP says which input attribute words a program reads, OMAP
;;;; which output words it writes ([OPENGPUDOC] Shader-Program-Header.html,
;;;; Tables 8 on). In type 1 each is one bit for each 4-byte attribute word,
;;;; in address order: the word at address a is IMAP bit a/4 and OMAP bit
;;;; a/4. Two facts place them: generic vector 0 is the word at 0x80
;;;; ([SCARLETNX] sm53_io.sail's header), and GENERIC_IMAP_X(0) and
;;;; GENERIC_OMAP_X(0) are its bits (gen/sph.lisp). So IMAP starts at bit
;;;; 160 and OMAP at bit 400, as Mesa writes them ([MESANVC0]
;;;; nvc0_vtgp_gen_header: hdr[5 + a / 32] for input word a, hdr[13 + (a -
;;;; 0x10) / 32] for output word a), and the position at 0x70 is
;;;; IMAP_POSITION_X, the primitive's number at 0x60 IMAP_PRIMITIVE_ID, the
;;;; vertex at 0x2fc IMAP_VERTEX_ID, as the field order gives.
;;;;
;;;; Type 2 is not one bit for each word: a generic, colour or texture
;;;; coordinate word has two bits, its interpolation (0 unused, 1 constant,
;;;; 2 perspective, 3 screen linear), and its other words one. Its regions,
;;;; each from the first field of its kind in gen/sph.lisp and the word's
;;;; address (Mesa's nvc0_fp_gen_header writes the same places):
;;;;
;;;;   0x000-0x07c  one bit, at 160 + a/4 (as type 1)
;;;;   0x080-0x27c  the generics, two bits at GENERIC_IMAP_X(0) + 2 (a - 0x80)/4
;;;;   0x280-0x29c  the front colours, two bits at IMAP_COLOR_DIFFUSE_RED + 2 (a - 0x280)/4
;;;;   0x2c0-0x2fc  one bit at IMAP_CLIP_DISTANCE0 + (a - 0x2c0)/4
;;;;   0x300-0x39c  the texture coordinates, two bits at TEX_IMAP_S(0) + 2 (a - 0x300)/4
;;;;
;;;; A pixel program's OMAP is its colour targets' components
;;;; (OMAP_RED(i) ...), the sample mask and the depth: no attribute words.
;;;;
;;;;   (mx-sph-input words a)    type 1: 1 if the program reads the word at
;;;;                             address A; type 2: the word's interpolation
;;;;                             (two bits) or its bit
;;;;   (mx-sph-output words a)   type 1: 1 if it writes the word at A (0
;;;;                             for a word past the header's last bit,
;;;;                             0x3bc: OMAP ends with the header)
;;;;   (mx-sph-dual a b out)     OUT the header of a dual vertex program
;;;;                             (VertexA A and VertexB B, NVN's)
;;;;
;;;;   (mx-sph-iface words stage f in-map in-scale out-word out-reg)
;;;;                             the stage's interface (SHADE-IFACE F) and
;;;;                             its words' places, for the SM53
;;;;                             translator (src/isel/spvxl.lisp :io) -> 1,
;;;;                             or 0 when the header names a word that has
;;;;                             no place (below); *MX-SPH-REFUSED* then
;;;;                             says why (+SPH-REFUSED-...+) and at which
;;;;                             word
;;;;
;;;; The interface (step 9f). A vertex program's input slots are its
;;;; generic vectors 0 to 15 that IMAP names (an attribute, location = the
;;;; vector, as the abstract state's vertex attribute i), plus the instance id
;;;; (0x2f8, BuiltIn InstanceIndex; equal to InstanceId when first-instance
;;;; is 0) and vertex id (0x2fc, BuiltIn VertexIndex) when IMAP names them
;;;; ([SCARLETNX] sm53_io.sail, sm53_io_spirv.h); its output slots
;;;; the position (0x70), the point size (0x6c), the generic vectors 0 to
;;;; 31 that OMAP names (a varying, location = the vector), and the 15
;;;; legacy varyings (0x280-0x2bc front/back diffuse and specular colours,
;;;; 0x2e8 fog coordinate, 0x300-0x39c texture coordinates 0..9 -> varying
;;;; locations 17..31, [SCARLETNX] shader/translator.h and shader/forms.c).
;;;; A pixel program's input slots are the fragment's coordinates
;;;; (0x70-0x7c: x, y, z and 1/w, FragCoord), its generic vectors with an
;;;; interpolation (1 flat, 2 smooth, 3 noperspective), and the legacy
;;;; varyings IMAP names (0x280-0x29c colours, 0x2e8 fog as smooth,
;;;; 0x300-0x39c texture coordinates -> varying locations 17..31); a
;;;; perspective word is the value times 1/w (the word at 0x7c: IN-SCALE),
;;;; as IPA's multiply by w undoes ([SCARLETNX] the IPA of its translator).
;;;; Its outputs are registers at the end: four for each colour target that
;;;; word 18 enables, in target order, then the sample mask's, then the
;;;; depth (word 19 bit 1) at the register after it ([SCARLETNX]
;;;; sm86_translate.c epilogue, [MESANVC0] nvc0_fp_assign_output_slots).
;;;; The maps (each entry 1 + its value, 0 for none): IN-MAP[a/4] the input
;;;; slot's component (4 s + c), OUT-WORD the output word of slot s
;;;; component c, OUT-REG its register.
;;;;
;;;; Refused (0), so that a draw is not drawn with a part missing: an
;;;; output word other than these (the clip distances, the layer, the
;;;; viewport, the point sprites, the vertex/instance id); a pixel program
;;;; input of a clip distance, point sprite or id; a legacy varying that
;;;; collides with generic 17 + g in the same stage; a varying group whose
;;;; components have two interpolations (one location has one in Vulkan);
;;;; a type 1 header for the pixel stage, or a type 2 one for the vertex
;;;; stage. A word the header does not name has no place: a program that
;;;; reads it is refused by the translator (its interface reason).
;;;;
;;;; A dual vertex program (the maintainer's choice, step 9's Q5 (b)):
;;;; B's header with the union of A's and B's IMAP and OMAP. UNVERIFIED:
;;;; ScarletNX takes B's header alone, and no source says what the hardware
;;;; reads; an Amberlith case is to settle it.
;;;;
;;;; UNVERIFIED: IMAP_TESSELLATION_LOD_LEFT ... _INTERIOR_V are the words
;;;; 0x10-0x24 by this reading, where ScarletNX's translator has a patch's
;;;; tessellation levels at 0x00-0x1f; Mesa writes no IMAP bit for a patch
;;;; word. Tessellation is not described yet.

(in-package :dev.gpu.nvgpu)

(defconstant +sph-words+ 20)
(defconstant +sph4-words+ 32)
(defconstant +sph-type-vtg+ (mxsv :vtg sph-type type-01-vtg))
(defconstant +sph-type-ps+ (mxsv :vtg sph-type type-02-ps))

;; the W bits of WORDS at bit B (they do not cross a word)
(defmacro mx-sph-bits (words b w)
  `(logand (ash (aref ,words (ash ,b -5)) (- (logand ,b 31))) ,(- (ash 1 w) 1)))

;;; INPUT and OUTPUT, the readers of the maps of a header of N words whose
;;; kinds are VTG (type 1) and PS (type 2): each region's first bit from the
;;; version's own fields (see the header), as numbers in the code
(defmacro define-sph-readers ((vtg ps n) input output)
  (let ((imap (- (mx-sph-lo vtg 'generic-imap-x) (/ #x80 4)))
        (omap (- (mx-sph-lo vtg 'generic-omap-x) (/ #x80 4)))
        (generic (mx-sph-lo ps 'generic-imap-x))
        (color (mx-sph-lo ps 'imap-color-diffuse-red))
        (clip (mx-sph-lo ps 'imap-clip-distance0))
        (tex (mx-sph-lo ps 'tex-imap-s)))
    `(progn
       (defun ,input (words a)
         "what the header WORDS says of the input attribute word at byte address A (see the header)"
         (declare (type (simple-array (unsigned-byte 32) (,n)) words) (type (unsigned-byte 32) a))
         (let ((n (ash a -2)))
           (cond ((>= a #x400) 0)
                 ((/= (mxs ,vtg words sph-type) (mxsv ,vtg sph-type type-02-ps)) (mx-sph-bits words (+ ,imap n) 1))
                 ((< a #x80) (mx-sph-bits words (+ ,imap n) 1))
                 ((< a #x280) (mx-sph-bits words (+ ,generic (* 2 (- n #x20))) 2))
                 ((< a #x2a0) (mx-sph-bits words (+ ,color (* 2 (- n #xa0))) 2))
                 ((< a #x2c0) 0)
                 ((< a #x300) (mx-sph-bits words (+ ,clip (- n #xb0)) 1))
                 ((< a #x3a0) (mx-sph-bits words (+ ,tex (* 2 (- n #xc0))) 2))
                 (t 0))))
       (defun ,output (words a)
         "1 if the type 1 header WORDS says its program writes the output attribute word at byte address A"
         (declare (type (simple-array (unsigned-byte 32) (,n)) words) (type (unsigned-byte 32) a))
         (if (or (>= a #x400) (>= (+ ,omap (ash a -2)) (* 32 ,n))
                 (/= (mxs ,vtg words sph-type) (mxsv ,vtg sph-type type-01-vtg)))
             0
             (mx-sph-bits words (+ ,omap (ash a -2)) 1))))))

(define-sph-readers (:vtg :ps 20) mx-sph-input mx-sph-output)
(define-sph-readers (:vtg4 :ps4 32) mx-sph4-input mx-sph4-output)

;;; where version 3's maps start (MX-SPH-DUAL, MX-SPH-IFACE): generic vector 0's bit less its word's number (0x80 / 4)
(defconstant +sph-imap-bit+ (- (mx-sph-lo :vtg 'generic-imap-x) (/ #x80 4)))
(defconstant +sph-omap-bit+ (- (mx-sph-lo :vtg 'generic-omap-x) (/ #x80 4)))

(defun mx-sph-dual (a b out)
  "OUT the header of the dual vertex program of A and B: B's, its maps A's and B's (UNVERIFIED, see the header)"
  (declare (type (simple-array (unsigned-byte 32) (20)) a b out))
  (dotimes (i +sph-words+)
    (setf (aref out i)
          (if (< (* 32 i) +sph-imap-bit+) (aref b i) (logior (aref a i) (aref b i)))))
  out)

(defun mx-sph-any (words lo hi)
  "1 when a bit of WORDS from bit LO to bit HI - 1 is set"
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type (unsigned-byte 32) lo hi))
  (let ((k lo) (any 0))
    (declare (type (unsigned-byte 32) k any))
    (loop while (< k hi)
          do (setq any (logior any (logand (ash (aref words (ash k -5)) (- (logand k 31))) 1)) k (+ k 1)))
    any))

(defun mx-sph-first (words lo hi)
  "the first bit of WORDS from bit LO to bit HI - 1 that is set, or HI"
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type (unsigned-byte 32) lo hi))
  (let ((k lo))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k hi) (= (logand (ash (aref words (ash k -5)) (- (logand k 31))) 1) 0))
          do (setq k (+ k 1)))
    k))

;;; why MX-SPH-IFACE refused the last header it refused: (+ (ash KIND 12) A), the kind below and the byte address A
;;; of the attribute word (0 when the kind has none). The caller says it (src/sys/nx/gpudraw.lisp)
(defconstant +sph-refused-output+ 1)    ; an output word with no place
(defconstant +sph-refused-input+ 2)     ; an input word with no place
(defconstant +sph-refused-interp+ 3)    ; a generic vector whose components have two interpolations
(defconstant +sph-refused-type+ 4)      ; a header of the other type for the stage
(defconstant +sph-refused-room+ 5)      ; more than 32 input or output slots
(declaim (type (unsigned-byte 32) *mx-sph-refused*))
(defparameter *mx-sph-refused* 0)

(defmacro mx-sph-refuse (kind a)
  `(progn (setq *mx-sph-refused* (+ (ash ,kind 12) ,a)) (return-from mx-sph-iface 0)))

(defconstant +sph-legacy-generic+ 17)
(defconstant +sph-legacy-groups+ 15)

(defun mx-sph-legacy-base (g)
  "first attribute byte address of legacy varying group G (0..3 colours, 4 fog, 5..14 texture coordinates)"
  (declare (type (unsigned-byte 32) g))
  (cond ((< g 4) (+ #x280 (* 16 g)))
        ((= g 4) #x2e8)
        (t (+ #x300 (* 16 (- g 5))))))

(defun mx-sph-omap-gap (words lo-addr hi-addr)
  "first attribute byte address in [LO-ADDR, HI-ADDR) set in WORDS's OMAP, or #x400 when all are clear"
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type (unsigned-byte 32) lo-addr hi-addr))
  (let* ((lo (+ +sph-omap-bit+ (ash lo-addr -2)))
         (hi (min (* 32 +sph-words+) (+ +sph-omap-bit+ (ash hi-addr -2))))
         (k (mx-sph-first words lo hi)))
    (declare (type (unsigned-byte 32) lo hi k))
    (if (< k hi) (* 4 (- k +sph-omap-bit+)) #x400)))

(defun mx-sph-in (in-map in-scale a slot c scale)
  "input word at byte address A: component C of input SLOT, times the word at SCALE (0: none)"
  (declare (type (simple-array (unsigned-byte 16) (256)) in-map in-scale) (type (unsigned-byte 32) a slot c scale))
  (setf (aref in-map (ash a -2)) (+ 1 (* 4 slot) c)
        (aref in-scale (ash a -2)) (if (= scale 0) 0 (+ 1 (ash scale -2))))
  nil)

(defun mx-sph-vs-varying (words f out-word outs used-var a nwords loc)
  "if any of NWORDS from byte address A is set in WORDS's OMAP, map output slot OUTS to varying LOC -> next
   OUTS, or #xFFFFFFFE when varying LOC is already taken, #xFFFFFFFF when all 32 slots are full"
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type shade-iface f)
           (type (simple-array (unsigned-byte 16) (128)) out-word)
           (type (unsigned-byte 32) outs used-var a nwords loc))
  (let ((any 0))
    (declare (type (unsigned-byte 32) any))
    (dotimes (c nwords) (setq any (logior any (mx-sph-output words (+ a (* 4 c))))))
    (when (= any 0) (return-from mx-sph-vs-varying outs))
    (when (logbitp loc used-var) (return-from mx-sph-vs-varying #xFFFFFFFE))
    (when (>= outs 32) (return-from mx-sph-vs-varying #xFFFFFFFF))
    (shade-iface-output f outs (gfx-code shade-slot varying) loc)
    (dotimes (c nwords) (setf (aref out-word (+ (* 4 outs) c)) (+ 1 (ash a -2) c)))
    (+ outs 1)))

(defun mx-sph-ps-varying (words f in-map in-scale ins used-var a nwords loc fixed-mode)
  "if any of NWORDS from byte address A is set in WORDS's PS IMAP, map input slot INS to varying LOC
   (using FIXED-MODE when non-zero, else the header's uniform 2-bit interpolation) -> next INS, or
   #xFFFFFFFD on mixed interpolation, #xFFFFFFFE when varying LOC is taken, #xFFFFFFFF when 32 slots are full"
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type shade-iface f)
           (type (simple-array (unsigned-byte 16) (256)) in-map in-scale)
           (type (unsigned-byte 32) ins used-var a nwords loc fixed-mode))
  (let ((mode 0))
    (declare (type (unsigned-byte 32) mode))
    (if (/= fixed-mode 0)
        (unless (= (mx-sph-input words a) 0) (setq mode fixed-mode))
        (dotimes (c nwords)
          (let ((m (mx-sph-input words (+ a (* 4 c)))))
            (declare (type (unsigned-byte 32) m))
            (unless (= m 0)
              (when (and (/= mode 0) (/= mode m)) (return-from mx-sph-ps-varying #xFFFFFFFD))
              (setq mode m)))))
    (when (= mode 0) (return-from mx-sph-ps-varying ins))
    (when (logbitp loc used-var) (return-from mx-sph-ps-varying #xFFFFFFFE))
    (when (>= ins 32) (return-from mx-sph-ps-varying #xFFFFFFFF))
    (shade-iface-input f ins (gfx-code shade-slot varying) loc
                       (case mode (1 (gfx-code shade-interp flat)) (2 (gfx-code shade-interp smooth))
                         (otherwise (gfx-code shade-interp noperspective))))
    (dotimes (c nwords) (mx-sph-in in-map in-scale (+ a (* 4 c)) ins c (if (= mode 2) #x7c 0)))
    (+ ins 1)))

(defun mx-sph-gs-varying (words f in-map in-scale ins used-var a nwords loc)
  "if any of NWORDS from byte address A is set in WORDS's VTG IMAP, map input slot INS to varying LOC -> next
   INS, or #xFFFFFFFE when varying LOC is already taken, #xFFFFFFFF when all 32 slots are full"
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type shade-iface f)
           (type (simple-array (unsigned-byte 16) (256)) in-map in-scale)
           (type (unsigned-byte 32) ins used-var a nwords loc))
  (let ((any 0))
    (declare (type (unsigned-byte 32) any))
    (dotimes (c nwords) (setq any (logior any (mx-sph-input words (+ a (* 4 c))))))
    (when (= any 0) (return-from mx-sph-gs-varying ins))
    (when (logbitp loc used-var) (return-from mx-sph-gs-varying #xFFFFFFFE))
    (when (>= ins 32) (return-from mx-sph-gs-varying #xFFFFFFFF))
    (shade-iface-input f ins (gfx-code shade-slot varying) loc 0)
    (dotimes (c nwords) (mx-sph-in in-map in-scale (+ a (* 4 c)) ins c 0))
    (+ ins 1)))

(defun mx-gs-in-prim (top tess-on tess-params)
  "Canonical GS input topology class from draw topology TOP (or tessellation output when TESS-ON /= 0)."
  (declare (type (unsigned-byte 8) top tess-on) (type (unsigned-byte 32) tess-params))
  (if (/= tess-on 0)
      (let ((dom (logand tess-params 3))
            (out (logand (ash tess-params -8) 3)))
        (declare (type (unsigned-byte 32) dom out))
        (cond ((= out 0) (gfx-code topology point-list))
              ((= dom 0) (gfx-code topology line-list))
              (t (gfx-code topology triangle-list))))
      (cond ((= top (gfx-code topology point-list)) (gfx-code topology point-list))
            ((or (= top (gfx-code topology line-list)) (= top (gfx-code topology line-strip))
                 (= top (gfx-code topology line-loop)))
             (gfx-code topology line-list))
            ((or (= top (gfx-code topology line-list-with-adjacency))
                 (= top (gfx-code topology line-strip-with-adjacency)))
             (gfx-code topology line-list-with-adjacency))
            ((or (= top (gfx-code topology triangle-list-with-adjacency))
                 (= top (gfx-code topology triangle-strip-with-adjacency)))
             (gfx-code topology triangle-list-with-adjacency))
            (t (gfx-code topology triangle-list)))))

(defun mx-sph-tess-params (f params)
  "Decode Maxwell SET_TESSELLATION_PARAMETERS word PARAMS into shade-iface F's tessellation domain, spacing,
   winding, and point-mode fields."
  (declare (type shade-iface f) (type (unsigned-byte 32) params))
  (let ((dom (logand params 3))
        (spc (logand (ash params -4) 3))
        (out (logand (ash params -8) 3)))
    (declare (type (unsigned-byte 32) dom spc out))
    (setf (sif-tess-domain f)
          (case dom
            (0 (gfx-code tess-domain isoline))
            (1 (gfx-code tess-domain tri))
            (2 (gfx-code tess-domain quad))
            (otherwise 0))
          (sif-tess-spacing f)
          (case spc
            (0 (gfx-code tess-spacing equal))
            (1 (gfx-code tess-spacing frac-odd))
            (2 (gfx-code tess-spacing frac-even))
            (otherwise 0))
          (sif-tess-winding f)
          (case out
            (2 (gfx-code tess-winding cw))
            ((0 1 3) (gfx-code tess-winding ccw))
            (otherwise 0))
          (sif-tess-point-mode f) (if (= out 0) 1 0)))
  nil)

(defun mx-sph-attr-default (f out-word attr-default)
  "Apply Maxwell SET_ATTRIBUTE_DEFAULT word ATTR-DEFAULT to varying output slots of shade-iface F using OUT-WORD."
  (declare (type shade-iface f)
           (type (simple-array (unsigned-byte 16) (128)) out-word)
           (type (unsigned-byte 32) attr-default))
  (let ((gen-m (if (/= (mxf :3d set-attribute-default generic-vector attr-default) 0) 8 0))
        (dif-m (if (/= (mxf :3d set-attribute-default color-front-diffuse attr-default) 0) 15 8))
        (spc-m (if (/= (mxf :3d set-attribute-default color-front-specular attr-default) 0) 8 0))
        (tex-m (if (/= (mxf :3d set-attribute-default fixed-fnc-texture attr-default) 0) 8 0)))
    (declare (type (unsigned-byte 8) gen-m dif-m spc-m tex-m))
    (dotimes (sl 32)
      (when (= (aref (sif-out-kind f) sl) (gfx-code shade-slot varying))
        (let ((w0 (aref out-word (* 4 sl))))
          (declare (type (unsigned-byte 32) w0))
          (when (/= w0 0)
            (let ((addr (* 4 (- w0 1))))
              (declare (type (unsigned-byte 32) addr))
              (shade-iface-output-default
               f sl
               (cond ((and (>= addr #x80) (< addr #x280)) gen-m)
                     ((= addr #x280) dif-m)
                     ((= addr #x290) spc-m)
                     ((and (>= addr #x300) (< addr #x3A0)) tex-m)
                     ((= addr #x2E8) 0)
                     ;; Legacy back diffuse (#x2A0) / back specular (#x2B0) have no dedicated field in
                     ;; SET_ATTRIBUTE_DEFAULT (#x584); fall back to generic-vector default (UNVERIFIED).
                     (t gen-m)))))))))
  nil)

(defun mx-attr-default-key (stage attr-default)
  "Cache-key mixer for Maxwell SET_ATTRIBUTE_DEFAULT on pre-fragment stages (0 for fragment or reset default 0x04)."
  (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 32) attr-default))
  (let ((a (logand attr-default #xF)))
    (declare (type (unsigned-byte 32) a))
    (if (or (= stage (gfx-code shade-stage fragment)) (= a 4))
        0
        (wrap 64 (* (logior #x200000000 (the (unsigned-byte 64) a)) #x9E3779B97F4A7C15)))))

(defun mx-sph-vtg-inputs (words f in-map in-scale ins)
  "Map VTG per-primitive/per-vertex inputs (primitive-id, layer, viewport-index, point-size, position,
   generics 0..31, legacy varyings 0..14, clip distances 0..7) starting at slot INS -> (values next err-kind err-addr)."
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type shade-iface f)
           (type (simple-array (unsigned-byte 16) (256)) in-map in-scale)
           (type (unsigned-byte 32) ins))
  (let ((used-in-var 0))
    (declare (type (unsigned-byte 32) used-in-var))
    (when (= (mx-sph-input words #x60) 1)
      (when (>= ins 32) (return-from mx-sph-vtg-inputs (values ins +sph-refused-room+ 0)))
      (shade-iface-input f ins (gfx-code shade-slot primitive-id) 0 0)
      (mx-sph-in in-map in-scale #x60 ins 0 0)
      (setq ins (+ ins 1)))
    (when (= (mx-sph-input words #x64) 1)
      (when (>= ins 32) (return-from mx-sph-vtg-inputs (values ins +sph-refused-room+ 0)))
      (shade-iface-input f ins (gfx-code shade-slot layer) 0 0)
      (mx-sph-in in-map in-scale #x64 ins 0 0)
      (setq ins (+ ins 1)))
    (when (= (mx-sph-input words #x68) 1)
      (when (>= ins 32) (return-from mx-sph-vtg-inputs (values ins +sph-refused-room+ 0)))
      (shade-iface-input f ins (gfx-code shade-slot viewport-index) 0 0)
      (mx-sph-in in-map in-scale #x68 ins 0 0)
      (setq ins (+ ins 1)))
    (when (= (mx-sph-input words #x6c) 1)
      (when (>= ins 32) (return-from mx-sph-vtg-inputs (values ins +sph-refused-room+ 0)))
      (shade-iface-input f ins (gfx-code shade-slot point-size) 0 0)
      (mx-sph-in in-map in-scale #x6c ins 0 0)
      (setq ins (+ ins 1)))
    (when (/= (logior (mx-sph-input words #x70) (mx-sph-input words #x74)
                      (mx-sph-input words #x78) (mx-sph-input words #x7c))
              0)
      (when (>= ins 32) (return-from mx-sph-vtg-inputs (values ins +sph-refused-room+ 0)))
      (shade-iface-input f ins (gfx-code shade-slot position) 0 0)
      (dotimes (c 4) (mx-sph-in in-map in-scale (+ #x70 (* 4 c)) ins c 0))
      (setq ins (+ ins 1)))
    (dotimes (v 32)
      (let ((next (mx-sph-gs-varying words f in-map in-scale ins used-in-var (+ #x80 (* 16 v)) 4 v)))
        (declare (type (unsigned-byte 32) next))
        (when (= next #xFFFFFFFF) (return-from mx-sph-vtg-inputs (values ins +sph-refused-room+ 0)))
        (when (/= next ins)
          (setq ins next used-in-var (logior used-in-var (ash 1 v))))))
    (dotimes (g +sph-legacy-groups+)
      (let* ((a (mx-sph-legacy-base g))
             (loc (+ +sph-legacy-generic+ g))
             (next (mx-sph-gs-varying words f in-map in-scale ins used-in-var a (if (= g 4) 1 4) loc)))
        (declare (type (unsigned-byte 32) a loc next))
        (when (= next #xFFFFFFFE) (return-from mx-sph-vtg-inputs (values ins +sph-refused-input+ a)))
        (when (= next #xFFFFFFFF) (return-from mx-sph-vtg-inputs (values ins +sph-refused-room+ 0)))
        (when (/= next ins)
          (setq ins next used-in-var (logior used-in-var (ash 1 loc))))))
    (dotimes (c 8)
      (let ((a (+ #x2c0 (* 4 c))))
        (declare (type (unsigned-byte 32) a))
        (unless (= (mx-sph-input words a) 0)
          (when (>= ins 32) (return-from mx-sph-vtg-inputs (values ins +sph-refused-room+ 0)))
          (shade-iface-input f ins (gfx-code shade-slot clip-distance) c 0)
          (mx-sph-in in-map in-scale a ins 0 0)
          (setq ins (+ ins 1)))))
    (values ins 0 0)))

(defun mx-sph-vtg-outputs (words f out-word outs)
  "Map VTG per-vertex outputs (primitive-id, layer, viewport-index, point-size, position, generics 0..31,
   legacy varyings 0..14, clip distances 0..7) starting at slot OUTS -> (values next err-kind err-addr)."
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type shade-iface f)
           (type (simple-array (unsigned-byte 16) (128)) out-word)
           (type (unsigned-byte 32) outs))
  (let ((used-var 0))
    (declare (type (unsigned-byte 32) used-var))
    (when (= (mx-sph-output words #x60) 1)
      (when (>= outs 32) (return-from mx-sph-vtg-outputs (values outs +sph-refused-room+ 0)))
      (shade-iface-output f outs (gfx-code shade-slot primitive-id) 0)
      (setf (aref out-word (* 4 outs)) (+ 1 (ash #x60 -2)))
      (setq outs (+ outs 1)))
    (when (= (mx-sph-output words #x64) 1)
      (when (>= outs 32) (return-from mx-sph-vtg-outputs (values outs +sph-refused-room+ 0)))
      (shade-iface-output f outs (gfx-code shade-slot layer) 0)
      (setf (aref out-word (* 4 outs)) (+ 1 (ash #x64 -2)))
      (setq outs (+ outs 1)))
    (when (= (mx-sph-output words #x68) 1)
      (when (>= outs 32) (return-from mx-sph-vtg-outputs (values outs +sph-refused-room+ 0)))
      (shade-iface-output f outs (gfx-code shade-slot viewport-index) 0)
      (setf (aref out-word (* 4 outs)) (+ 1 (ash #x68 -2)))
      (setq outs (+ outs 1)))
    (when (= (mx-sph-output words #x6c) 1)
      (when (>= outs 32) (return-from mx-sph-vtg-outputs (values outs +sph-refused-room+ 0)))
      (shade-iface-output f outs (gfx-code shade-slot point-size) 0)
      (setf (aref out-word (* 4 outs)) (+ 1 (ash #x6c -2)))
      (setq outs (+ outs 1)))
    (when (/= (logior (mx-sph-output words #x70) (mx-sph-output words #x74)
                      (mx-sph-output words #x78) (mx-sph-output words #x7c))
              0)
      (when (>= outs 32) (return-from mx-sph-vtg-outputs (values outs +sph-refused-room+ 0)))
      (shade-iface-output f outs (gfx-code shade-slot position) 0)
      (dotimes (c 4) (setf (aref out-word (+ (* 4 outs) c)) (+ 1 (ash #x70 -2) c)))
      (setq outs (+ outs 1)))
    (dotimes (v 32)
      (let ((next (mx-sph-vs-varying words f out-word outs used-var (+ #x80 (* 16 v)) 4 v)))
        (declare (type (unsigned-byte 32) next))
        (when (= next #xFFFFFFFF) (return-from mx-sph-vtg-outputs (values outs +sph-refused-room+ 0)))
        (when (/= next outs)
          (setq outs next used-var (logior used-var (ash 1 v))))))
    (dotimes (g +sph-legacy-groups+)
      (let* ((a (mx-sph-legacy-base g))
             (loc (+ +sph-legacy-generic+ g))
             (next (mx-sph-vs-varying words f out-word outs used-var a (if (= g 4) 1 4) loc)))
        (declare (type (unsigned-byte 32) a loc next))
        (when (= next #xFFFFFFFE) (return-from mx-sph-vtg-outputs (values outs +sph-refused-output+ a)))
        (when (= next #xFFFFFFFF) (return-from mx-sph-vtg-outputs (values outs +sph-refused-room+ 0)))
        (when (/= next outs)
          (setq outs next used-var (logior used-var (ash 1 loc))))))
    (dotimes (c 8)
      (let ((a (+ #x2c0 (* 4 c))))
        (declare (type (unsigned-byte 32) a))
        (unless (= (mx-sph-output words a) 0)
          (when (>= outs 32) (return-from mx-sph-vtg-outputs (values outs +sph-refused-room+ 0)))
          (shade-iface-output f outs (gfx-code shade-slot clip-distance) c)
          (setf (aref out-word (* 4 outs)) (+ 1 (ash a -2)))
          (setq outs (+ outs 1)))))
    (values outs 0 0)))

(defun mx-sph-iface (words stage f in-map in-scale out-word out-reg)
  "F the interface of the program whose header is WORDS as STAGE (a shade-stage code: vertex, tess-control,
   tess-eval, geometry, or fragment), and the places of its words (see the header) -> 1, or 0 when it is refused"
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type (unsigned-byte 8) stage) (type shade-iface f)
           (type (simple-array (unsigned-byte 16) (256)) in-map in-scale)
           (type (simple-array (unsigned-byte 16) (128)) out-word out-reg))
  (shade-iface-reset f stage)
  (dotimes (i 256) (setf (aref in-map i) 0 (aref in-scale i) 0))
  (dotimes (i 128) (setf (aref out-word i) 0 (aref out-reg i) 0))
  (let ((ins 0) (outs 0) (used-var 0) (ps (= (mxs :vtg words sph-type) +sph-type-ps+)))
    (declare (type (unsigned-byte 32) ins outs used-var))
    (cond
      ((= stage (gfx-code shade-stage vertex))
       (when ps (mx-sph-refuse +sph-refused-type+ 0))
       (dotimes (v 16)
         (let ((a (+ #x80 (* 16 v))))
           (declare (type (unsigned-byte 32) a))
           (when (/= (logior (mx-sph-input words a) (mx-sph-input words (+ a 4)) (mx-sph-input words (+ a 8))
                             (mx-sph-input words (+ a 12)))
                     0)
             (shade-iface-input f ins (gfx-code shade-slot attribute) v 0)
             (dotimes (c 4) (mx-sph-in in-map in-scale (+ a (* 4 c)) ins c 0))
             (setq ins (+ ins 1)))))
       (when (= (mx-sph-input words #x2f8) 1)
         (shade-iface-input f ins (gfx-code shade-slot instance-id) 0 0)
         (mx-sph-in in-map in-scale #x2f8 ins 0 0)
         (setq ins (+ ins 1)))
       (when (= (mx-sph-input words #x2fc) 1)
         (shade-iface-input f ins (gfx-code shade-slot vertex-id) 0 0)
         (mx-sph-in in-map in-scale #x2fc ins 0 0)
         (setq ins (+ ins 1)))
       ;; the outputs: refuse unplaced ranges; keep layer, viewport-index, point-size, position, generics 0..31, legacy varyings 0..14, and clip distances 0..7
       (let ((gap (min (mx-sph-omap-gap words 0 #x64)
                       (mx-sph-omap-gap words #x2e0 #x2e8)
                       (mx-sph-omap-gap words #x2ec #x300)
                       (mx-sph-omap-gap words #x3a0 #x400))))
         (declare (type (unsigned-byte 32) gap))
         (when (< gap #x400) (mx-sph-refuse +sph-refused-output+ gap)))
       (when (= (mx-sph-output words #x64) 1)
         (shade-iface-output f outs (gfx-code shade-slot layer) 0)
         (setf (aref out-word (* 4 outs)) (+ 1 (ash #x64 -2)))
         (setq outs (+ outs 1)))
       (when (= (mx-sph-output words #x68) 1)
         (shade-iface-output f outs (gfx-code shade-slot viewport-index) 0)
         (setf (aref out-word (* 4 outs)) (+ 1 (ash #x68 -2)))
         (setq outs (+ outs 1)))
       (when (= (mx-sph-output words #x6c) 1)
         (shade-iface-output f outs (gfx-code shade-slot point-size) 0)
         (setf (aref out-word (* 4 outs)) (+ 1 (ash #x6c -2)))
         (setq outs (+ outs 1)))
       (when (/= (logior (mx-sph-output words #x70) (mx-sph-output words #x74)
                         (mx-sph-output words #x78) (mx-sph-output words #x7c))
                 0)
         (shade-iface-output f outs (gfx-code shade-slot position) 0)
         (dotimes (c 4) (setf (aref out-word (+ (* 4 outs) c)) (+ 1 (ash #x70 -2) c)))
         (setq outs (+ outs 1)))
       (dotimes (v 32)
         (let ((next (mx-sph-vs-varying words f out-word outs used-var (+ #x80 (* 16 v)) 4 v)))
           (declare (type (unsigned-byte 32) next))
           (when (= next #xFFFFFFFF) (mx-sph-refuse +sph-refused-room+ 0))
           (when (/= next outs)
             (setq outs next used-var (logior used-var (ash 1 v))))))
       (dotimes (g +sph-legacy-groups+)
         (let* ((a (mx-sph-legacy-base g))
                (loc (+ +sph-legacy-generic+ g))
                (next (mx-sph-vs-varying words f out-word outs used-var a (if (= g 4) 1 4) loc)))
           (declare (type (unsigned-byte 32) a loc next))
           (when (= next #xFFFFFFFE) (mx-sph-refuse +sph-refused-output+ a))
           (when (= next #xFFFFFFFF) (mx-sph-refuse +sph-refused-room+ 0))
           (when (/= next outs)
             (setq outs next used-var (logior used-var (ash 1 loc))))))
       (dotimes (c 8)
         (let ((a (+ #x2c0 (* 4 c))))
           (declare (type (unsigned-byte 32) a))
           (unless (= (mx-sph-output words a) 0)
             (when (>= outs 32) (mx-sph-refuse +sph-refused-room+ 0))
             (shade-iface-output f outs (gfx-code shade-slot clip-distance) c)
             (setf (aref out-word (* 4 outs)) (+ 1 (ash a -2)))
             (setq outs (+ outs 1)))))
       1)
      ((= stage (gfx-code shade-stage fragment))
       (unless ps (mx-sph-refuse +sph-refused-type+ 0))
       ;; the fragment's coordinates: always slot 0 (made only when read)
       (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
       (dotimes (c 4) (mx-sph-in in-map in-scale (+ #x70 (* 4 c)) 0 c 0))
       (setq ins 1)
       (dotimes (v 32)
         (let* ((a (+ #x80 (* 16 v)))
                (next (mx-sph-ps-varying words f in-map in-scale ins used-var a 4 v 0)))
           (declare (type (unsigned-byte 32) a next))
           (when (= next #xFFFFFFFD) (mx-sph-refuse +sph-refused-interp+ a))
           (when (= next #xFFFFFFFF) (mx-sph-refuse +sph-refused-room+ 0))
           (when (/= next ins)
             (setq ins next used-var (logior used-var (ash 1 v))))))
       (dotimes (g +sph-legacy-groups+)
         (let* ((a (mx-sph-legacy-base g))
                (loc (+ +sph-legacy-generic+ g))
                (next (mx-sph-ps-varying words f in-map in-scale ins used-var a (if (= g 4) 1 4) loc
                                         (if (= g 4) 2 0))))
           (declare (type (unsigned-byte 32) a loc next))
           (when (= next #xFFFFFFFD) (mx-sph-refuse +sph-refused-interp+ a))
           (when (= next #xFFFFFFFE) (mx-sph-refuse +sph-refused-input+ a))
           (when (= next #xFFFFFFFF) (mx-sph-refuse +sph-refused-room+ 0))
           (when (/= next ins)
             (setq ins next used-var (logior used-var (ash 1 loc))))))
       (when (or (/= (mx-sph-input words #x2e0) 0) (/= (mx-sph-input words #x2e4) 0))
         (when (>= ins 32) (mx-sph-refuse +sph-refused-room+ 0))
         (shade-iface-input f ins (gfx-code shade-slot point-coord) 0 0)
         (mx-sph-in in-map in-scale #x2e0 ins 0 0)
         (mx-sph-in in-map in-scale #x2e4 ins 1 0)
         (setq ins (+ ins 1)))
       ;; the clip distances and ids: no place yet
       (let ((a #x2c0))
         (declare (type (unsigned-byte 32) a))
         (loop while (< a #x300)
               do (when (and (/= a #x2e0) (/= a #x2e4) (/= a #x2e8) (/= (mx-sph-input words a) 0))
                    (mx-sph-refuse +sph-refused-input+ a))
                  (setq a (+ a 4))))
       ;; implicit front-facing attribute at 0x3fc (no SPH IMAP bit); bind after explicit slots when room remains
       (when (< ins 32)
         (shade-iface-input f ins (gfx-code shade-slot front-facing) 0 0)
         (mx-sph-in in-map in-scale #x3fc ins 0 0)
         (setq ins (+ ins 1)))
       ;; implicit y-direction attribute at 0x3f8 (S2R #x12, fed from SET_WINDOW_ORIGIN)
       (when (< ins 32)
         (shade-iface-input f ins (gfx-code shade-slot y-direction) 0 0)
         (mx-sph-in in-map in-scale #x3f8 ins 0 0)
         (setq ins (+ ins 1)))
       ;; implicit sample-id attribute at 0x3f4 (PIXLD.MY_INDEX mode 5)
       (when (< ins 32)
         (shade-iface-input f ins (gfx-code shade-slot sample-id) 0 0)
         (mx-sph-in in-map in-scale #x3f4 ins 0 0)
         (setq ins (+ ins 1)))
       (let ((target (aref words 18)) (reg 0))
         (declare (type (unsigned-byte 32) target reg))
         (dotimes (rt 8)
           (unless (= (logand (ash target (- (* 4 rt))) 15) 0)
             (shade-iface-output f outs (gfx-code shade-slot color) rt)
             (dotimes (k 4) (setf (aref out-reg (+ (* 4 outs) k)) (+ 1 reg k)))
             (setq outs (+ outs 1) reg (+ reg 4))))
         (unless (= (logand (aref words 19) 2) 0)
           (shade-iface-output f outs (gfx-code shade-slot depth) 0)
           (setf (aref out-reg (* 4 outs)) (+ 1 reg 1))))
       1)
      ((= stage (gfx-code shade-stage tess-control))
       (when (or ps (/= (mxs :vtg words shader-type) (mxsv :vtg shader-type tessellation-init)))
         (mx-sph-refuse +sph-refused-type+ 0))
       (let ((verts (mxs :vtg words threads-per-input-primitive)))
         (declare (type (unsigned-byte 32) verts))
         (setf (sif-tess-patch-verts f) (cond ((= verts 0) 1) ((> verts 32) 32) (t verts))
               (sif-tess-patch-attrs f) (logand (mxs :vtg words per-patch-attribute-count) #xFF)))
       (multiple-value-bind (next err-k err-a) (mx-sph-vtg-inputs words f in-map in-scale ins)
         (declare (type (unsigned-byte 32) next err-k err-a))
         (when (/= err-k 0) (mx-sph-refuse err-k err-a))
         (setq ins next))
       ;; implicit invocation-id attribute at 0x3f4 (S2R SR_INVOCATION_ID #x11)
       (when (< ins 32)
         (shade-iface-input f ins (gfx-code shade-slot invocation-id) 0 0)
         (mx-sph-in in-map in-scale #x3f4 ins 0 0)
         (setq ins (+ ins 1)))
       ;; TCS outputs: refuse unplaced ranges; accept tessellation levels (0x10..0x24) plus VTG per-vertex outputs
       (let ((gap (min (mx-sph-omap-gap words 0 #x10)
                       (mx-sph-omap-gap words #x28 #x60)
                       (mx-sph-omap-gap words #x2e0 #x2e8)
                       (mx-sph-omap-gap words #x2ec #x300)
                       (mx-sph-omap-gap words #x3a0 #x400))))
         (declare (type (unsigned-byte 32) gap))
         (when (< gap #x400) (mx-sph-refuse +sph-refused-output+ gap)))
       (when (/= (logior (mx-sph-output words #x10) (mx-sph-output words #x14)
                         (mx-sph-output words #x18) (mx-sph-output words #x1c))
                 0)
         (shade-iface-output f outs (gfx-code shade-slot tess-level-outer) 0)
         (dotimes (c 4) (setf (aref out-word (+ (* 4 outs) c)) (+ 1 (ash #x10 -2) c)))
         (setq outs (+ outs 1)))
       (when (/= (logior (mx-sph-output words #x20) (mx-sph-output words #x24)) 0)
         (shade-iface-output f outs (gfx-code shade-slot tess-level-inner) 0)
         (dotimes (c 2) (setf (aref out-word (+ (* 4 outs) c)) (+ 1 (ash #x20 -2) c)))
         (setq outs (+ outs 1)))
       (multiple-value-bind (next err-k err-a) (mx-sph-vtg-outputs words f out-word outs)
         (declare (type (unsigned-byte 32) next err-k err-a))
         (when (/= err-k 0) (mx-sph-refuse err-k err-a))
         (setq outs next))
       1)
      ((= stage (gfx-code shade-stage tess-eval))
       (when (or ps (/= (mxs :vtg words shader-type) (mxsv :vtg shader-type tessellation)))
         (mx-sph-refuse +sph-refused-type+ 0))
       (setf (sif-tess-patch-attrs f) (logand (mxs :vtg words per-patch-attribute-count) #xFF))
       ;; TES inputs: tessellation levels (0x10..0x24), tess-coord (0x2f0..0x2f4), plus VTG per-vertex inputs
       (when (/= (logior (mx-sph-input words #x10) (mx-sph-input words #x14)
                         (mx-sph-input words #x18) (mx-sph-input words #x1c))
                 0)
         (shade-iface-input f ins (gfx-code shade-slot tess-level-outer) 0 0)
         (dotimes (c 4) (mx-sph-in in-map in-scale (+ #x10 (* 4 c)) ins c 0))
         (setq ins (+ ins 1)))
       (when (/= (logior (mx-sph-input words #x20) (mx-sph-input words #x24)) 0)
         (shade-iface-input f ins (gfx-code shade-slot tess-level-inner) 0 0)
         (dotimes (c 2) (mx-sph-in in-map in-scale (+ #x20 (* 4 c)) ins c 0))
         (setq ins (+ ins 1)))
       (when (/= (logior (mx-sph-input words #x2f0) (mx-sph-input words #x2f4)) 0)
         (shade-iface-input f ins (gfx-code shade-slot tess-coord) 0 0)
         (mx-sph-in in-map in-scale #x2f0 ins 0 0)
         (mx-sph-in in-map in-scale #x2f4 ins 1 0)
         (setq ins (+ ins 1)))
       (multiple-value-bind (next err-k err-a) (mx-sph-vtg-inputs words f in-map in-scale ins)
         (declare (type (unsigned-byte 32) next err-k err-a))
         (when (/= err-k 0) (mx-sph-refuse err-k err-a))
         (setq ins next))
       ;; TES outputs: refuse unplaced ranges; accept VTG per-vertex outputs
       (let ((gap (min (mx-sph-omap-gap words 0 #x60)
                       (mx-sph-omap-gap words #x2e0 #x2e8)
                       (mx-sph-omap-gap words #x2ec #x300)
                       (mx-sph-omap-gap words #x3a0 #x400))))
         (declare (type (unsigned-byte 32) gap))
         (when (< gap #x400) (mx-sph-refuse +sph-refused-output+ gap)))
       (multiple-value-bind (next err-k err-a) (mx-sph-vtg-outputs words f out-word outs)
         (declare (type (unsigned-byte 32) next err-k err-a))
         (when (/= err-k 0) (mx-sph-refuse err-k err-a))
         (setq outs next))
       1)
      ((= stage (gfx-code shade-stage geometry))
       (when (or ps (/= (logand (aref words 0) #x1000000) 0))
         (mx-sph-refuse +sph-refused-type+ 0))
       (let ((out-topo (mxs :vtg words output-topology))
             (inv (mxs :vtg words threads-per-input-primitive)))
         (declare (type (unsigned-byte 32) out-topo inv))
         (unless (or (= out-topo 1) (= out-topo 6) (= out-topo 7))
           (mx-sph-refuse +sph-refused-type+ 0))
         (setf (sif-gs-out-prim f)
               (case out-topo
                 (1 (gfx-code topology point-list))
                 (6 (gfx-code topology line-strip))
                 (7 (gfx-code topology triangle-strip))
                 (otherwise 0))
               (sif-gs-max-verts f) (logand (mxs :vtg words max-output-vertex-count) #xFFFF)
               (sif-gs-invocations f) (logand (if (= inv 0) 1 inv) #xFF)
               (sif-gs-stream-mask f) (logand (mxs :vtg words stream-out-mask) #xF)))
       (multiple-value-bind (next err-k err-a) (mx-sph-vtg-inputs words f in-map in-scale ins)
         (declare (type (unsigned-byte 32) next err-k err-a))
         (when (/= err-k 0) (mx-sph-refuse err-k err-a))
         (setq ins next))
       ;; GS outputs: refuse unplaced ranges; accept primitive-id, layer, viewport-index, point-size, position,
       ;; generics 0..31, legacy varyings 0..14, and clip distances 0..7
       (let ((gap (min (mx-sph-omap-gap words 0 #x60)
                       (mx-sph-omap-gap words #x2e0 #x2e8)
                       (mx-sph-omap-gap words #x2ec #x300)
                       (mx-sph-omap-gap words #x3a0 #x400))))
         (declare (type (unsigned-byte 32) gap))
         (when (< gap #x400) (mx-sph-refuse +sph-refused-output+ gap)))
       (multiple-value-bind (next err-k err-a) (mx-sph-vtg-outputs words f out-word outs)
         (declare (type (unsigned-byte 32) next err-k err-a))
         (when (/= err-k 0) (mx-sph-refuse err-k err-a))
         (setq outs next))
       1)
      (t (mx-sph-refuse +sph-refused-type+ 0)))))

(defun mx-code-hash (h gva words)
  "FNV-1a 64-bit hash over WORDS 32-bit shader words at GPU address GVA within 40-bit GMMU space."
  (declare (type (unsigned-byte 64) h gva) (type (unsigned-byte 32) words))
  (let ((acc h))
    (declare (type (unsigned-byte 64) acc))
    (when (or (= (mx-valid-va-p gva) 0) (= words 0))
      (return-from mx-code-hash acc))
    (let* ((w64 words)
           (max-w (ash (- +gmmu-va-limit+ gva) -2))
           (n (if (< w64 max-w) w64 max-w))
           (total (wrap 32 n))
           (i 0))
      (declare (type (unsigned-byte 64) w64 max-w n) (type (unsigned-byte 32) total i))
      (loop while (< i total) do
        (let ((cur (wrap 64 (+ gva (* 4 (the (unsigned-byte 64) i))))))
          (declare (type (unsigned-byte 64) cur))
          (if (and (= (logand cur 3) 0)
                   (not (and (<= #x1000000 cur) (< cur #x1000300))))
              (let* ((page-words (ash (- 4096 (logand cur #xFFF)) -2))
                     (chunk (min (- total i) page-words))
                     (tr (gmmu-translate cur)))
                (declare (type (unsigned-byte 32) page-words chunk)
                         (type (unsigned-byte 64) tr))
                (if (/= tr 0)
                    (let ((pa (ldb (byte 39 0) tr)))
                      (declare (type (unsigned-byte 64) pa))
                      (dotimes (k chunk)
                        (setq acc (gfx-mix acc (wmem-read 32 (+ pa (* 4 (the (unsigned-byte 64) k)))))))
                      (setq i (+ i chunk)))
                    (setq acc (gfx-mix acc (mx-read32 cur))
                          i (+ i 1))))
              (setq acc (gfx-mix acc (mx-read32 cur))
                    i (+ i 1)))))
      acc)))

(defun mx-program-hash (b-gva b-words a-gva a-words)
  "Combined FNV-1a 64-bit hash for a program (B-GVA/B-WORDS, optional VertexA prefix A-GVA/A-WORDS)."
  (declare (type (unsigned-byte 64) b-gva a-gva) (type (unsigned-byte 32) b-words a-words))
  (let ((h (mx-code-hash +gfx-fnv-offset+ b-gva b-words)))
    (declare (type (unsigned-byte 64) h))
    (if (= a-gva 0)
        h
        (mx-code-hash (gfx-mix h #x9E3779B97F4A7C15) a-gva a-words))))

(defun mx-sph-read (gva out)
  "Read the 20-dword Maxwell SPH header at GPU address GVA into OUT."
  (declare (type (unsigned-byte 64) gva) (type (simple-array (unsigned-byte 32) (20)) out))
  (dotimes (i 20) (setf (aref out i) (mx-read32 (wrap 64 (+ gva (* 4 i))))))
  out)

(defun mx-read32-fault (gva)
  "the 32-bit word at GPU address GVA -> (values word 0), or (values 0 1) when GVA is unmapped"
  (declare (type (unsigned-byte 64) gva))
  (let ((cpu (gmmu-translate gva)))
    (declare (type (unsigned-byte 64) cpu))
    (if (= cpu 0) (values 0 1) (values (wmem-read 32 (ldb (byte 39 0) cpu)) 0))))

(defun mx-sph4-read (gva out)
  "the 32-word SPH v4 header (SM73 and later) at GPU address GVA into OUT, an unmapped word read as 0 -> the
   unmapped words"
  (declare (type (unsigned-byte 64) gva) (type (simple-array (unsigned-byte 32) (32)) out))
  (let ((faults 0))
    (declare (type (unsigned-byte 32) faults))
    (dotimes (i 32 faults)
      (multiple-value-bind (w f) (mx-read32-fault (+ gva (* 4 i)))
        (declare (type (unsigned-byte 32) w f))
        (setf (aref out i) w faults (+ faults f))))))

(defvar *mx-indirect-sph* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-indirect-sph4* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))

(defun mx-gs-sph-out-topo (gva)
  "Geometry Shader SPH OUTPUT_TOPOLOGY (1 point-list, 6 line-strip, 7 triangle-strip, 0 unmapped) at GPU address GVA."
  (declare (type (unsigned-byte 64) gva))
  (multiple-value-bind (w f) (mx-read32-fault (wrap 64 (+ gva 12)))
    (declare (type (unsigned-byte 32) w f))
    (if (/= f 0)
        0
        (progn
          (setf (aref *mx-indirect-sph* 3) w)
          (mxs :vtg *mx-indirect-sph* output-topology)))))

(defun mx-vs-reads-ids-p (vb)
  "Indirect arguments can shift VertexIndex and InstanceIndex on Vulkan while DXIL IDs stay zero-based."
  (declare (type (unsigned-byte 64) vb))
  (mx-model-case
   (:ga10f
    (or (/= (mx-sph4-read vb *mx-indirect-sph4*) 0)
        (/= (mx-sph4-input *mx-indirect-sph4* #x2fc) 0)
        (/= (mx-sph4-input *mx-indirect-sph4* #x2f8) 0)))
   (t
    (mx-sph-read vb *mx-indirect-sph*)
    (or (/= (mx-sph-input *mx-indirect-sph* #x2fc) 0)
        (/= (mx-sph-input *mx-indirect-sph* #x2f8) 0)))))

(defun mx-load-code128 (gva code start count)
  "COUNT 128-bit instructions following the 128-byte SPH v4 header at GPU address GVA into CODE from START, an
   unmapped word read as 0 -> the unmapped words"
  (declare (type (unsigned-byte 64) gva) (type (simple-array (unsigned-byte 128) (8192)) code)
           (type (unsigned-byte 32) start count))
  (let ((faults 0))
    (declare (type (unsigned-byte 32) faults))
    (dotimes (i count faults)
      (let ((addr (+ gva 128 (* 16 i))) (v 0))
        (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 128) v))
        (dotimes (k 4)
          (multiple-value-bind (w f) (mx-read32-fault (+ addr (* 4 k)))
            (declare (type (unsigned-byte 32) w f))
            (setq v (logior v (ash w (* 32 k))) faults (+ faults f))))
        (setf (aref code (+ start i)) v)))))

(defmacro mx-load-shader-part (gva code-arr entry-arr end-arr slot base words)
  "Load WORDS 64-bit SM53 instruction words from GPU VA GVA+80 into CODE-ARR[BASE..] and record entry/end."
  `(progn
     (dotimes (i ,words)
       (setf (aref ,code-arr (+ ,base i))
             (logior (mx-read32 (wrap 64 (+ ,gva 80 (* 8 i))))
                     (ash (mx-read32 (wrap 64 (+ ,gva 84 (* 8 i)))) 32))))
     (setf (aref ,entry-arr ,slot) ,base
           (aref ,end-arr ,slot) (+ ,base ,words))))

(defmacro mx-load-shader-parts (a b half code-arr entry-arr end-arr)
  "Load SM53 program B (and optional VertexA prefix A) into CODE-ARR/ENTRY-ARR/END-ARR -> part count."
  (let ((k (gensym "K")))
    `(let ((,k 0))
       (declare (type (unsigned-byte 32) ,k))
       (unless (= ,a 0)
         (mx-load-shader-part ,a ,code-arr ,entry-arr ,end-arr 0 0 ,half)
         (setq ,k 1))
       (mx-load-shader-part ,b ,code-arr ,entry-arr ,end-arr ,k (* ,k ,half) ,half)
       (+ ,k 1))))

(defun mx-prog-span-hash (a b hdr stride half why fpc last-e last-last first-last)
  "Compute read dword counts, FNV-1a program hash, and VA span -> (values wb wa hash lo span)."
  (declare (type (unsigned-byte 64) a b)
           (type (unsigned-byte 32) hdr stride half why fpc last-e last-last first-last))
  (let* ((wb (cond ((= why 0) (+ hdr (* stride (+ 1 (- last-last last-e)))))
                   ((= why 255) hdr)
                   (t (+ hdr (* stride (+ 1 (min (- half 1) (if (>= fpc last-e) (- fpc last-e) 15))))))))
         (wa (cond ((or (= a 0) (= why 255)) hdr)
                   ((= why 0) (+ hdr (* stride (+ 1 first-last))))
                   (t (+ hdr (* stride (+ 1 (min (- half 1) (if (< fpc half) fpc 15))))))))
         (hash (mx-program-hash b wb a wa))
         (lo (if (= a 0) b (min a b)))
         (hi (if (= a 0) (+ b (* 4 wb)) (max (+ a (* 4 wa)) (+ b (* 4 wb))))))
    (declare (type (unsigned-byte 32) wb wa) (type (unsigned-byte 64) hash lo hi))
    (values wb wa hash lo (- hi lo))))
