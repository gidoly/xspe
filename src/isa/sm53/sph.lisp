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
;;;; (src/isa/sm86/io.lisp) is read through them yet.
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
;;;;                             no place (below)
;;;;
;;;; The interface (step 9f). A vertex program's input slots are its
;;;; generic vectors 0 to 15 that IMAP names (an attribute, location = the
;;;; vector, as the abstract state's vertex attribute i); its output slots
;;;; the position (0x70), the point size (0x6c) and the generic vectors 0
;;;; to 31 that OMAP names (a varying, location = the vector). A pixel
;;;; program's input slots are the fragment's coordinates (0x70-0x7c: x, y,
;;;; z and 1/w, FragCoord) and its generic vectors with an interpolation
;;;; (1 flat, 2 smooth, 3 noperspective); a perspective word is the value
;;;; times 1/w (the word at 0x7c: IN-SCALE), as IPA's multiply by w undoes
;;;; ([SCARLETNX] the IPA of its translator). Its outputs are registers at
;;;; the end: four for each colour target that word 18 enables, in target
;;;; order, then the sample mask's, then the depth (word 19 bit 1) at the
;;;; register after it ([SCARLETNX] sm86_translate.c epilogue, [MESANVC0]
;;;; nvc0_fp_assign_output_slots). The maps (each entry 1 + its value, 0
;;;; for none): IN-MAP[a/4] the input slot's component (4 s + c), OUT-WORD
;;;; the output word of slot s component c, OUT-REG its register.
;;;;
;;;; Refused (0), so that a draw is not drawn with a part missing: an
;;;; output word other than these (the clip distances, the layer, the
;;;; viewport, the front and back colours, the texture coordinates, the
;;;; fog); a pixel program input of a colour, a clip distance or a texture
;;;; coordinate; a generic vector whose components have two
;;;; interpolations (one location has one in Vulkan); a type 1 header for
;;;; the pixel stage, or a type 2 one for the vertex stage. A word the
;;;; header does not name has no place: a program that reads it is
;;;; refused by the translator (its interface reason).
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

(in-package :isa.sm53)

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

(defun mx-sph-in (in-map in-scale a slot c scale)
  "input word at byte address A: component C of input SLOT, times the word at SCALE (0: none)"
  (declare (type (simple-array (unsigned-byte 16) (256)) in-map in-scale) (type (unsigned-byte 32) a slot c scale))
  (setf (aref in-map (ash a -2)) (+ 1 (* 4 slot) c)
        (aref in-scale (ash a -2)) (if (= scale 0) 0 (+ 1 (ash scale -2))))
  nil)

(defun mx-sph-iface (words stage f in-map in-scale out-word out-reg)
  "F the interface of the program whose header is WORDS as STAGE (a shade-stage code: vertex or fragment), and the
   places of its words (see the header) -> 1, or 0 when it is refused"
  (declare (type (simple-array (unsigned-byte 32) (20)) words) (type (unsigned-byte 8) stage) (type shade-iface f)
           (type (simple-array (unsigned-byte 16) (256)) in-map in-scale)
           (type (simple-array (unsigned-byte 16) (128)) out-word out-reg))
  (shade-iface-reset f stage)
  (dotimes (i 256) (setf (aref in-map i) 0 (aref in-scale i) 0))
  (dotimes (i 128) (setf (aref out-word i) 0 (aref out-reg i) 0))
  (let ((ins 0) (outs 0) (ps (= (mxs :vtg words sph-type) +sph-type-ps+)))
    (declare (type (unsigned-byte 32) ins outs))
    (cond
      ((= stage (gfx-code shade-stage vertex))
       (when ps (return-from mx-sph-iface 0))
       (dotimes (v 16)
         (let ((a (+ #x80 (* 16 v))))
           (declare (type (unsigned-byte 32) a))
           (when (/= (logior (mx-sph-input words a) (mx-sph-input words (+ a 4)) (mx-sph-input words (+ a 8))
                             (mx-sph-input words (+ a 12)))
                     0)
             (shade-iface-input f ins (gfx-code shade-slot attribute) v 0)
             (dotimes (c 4) (mx-sph-in in-map in-scale (+ a (* 4 c)) ins c 0))
             (setq ins (+ ins 1)))))
       ;; the outputs: every word OMAP names has a place (0x6c to 0x27c), or the program is refused
       (unless (and (= (mx-sph-any words +sph-omap-bit+ (+ +sph-omap-bit+ (ash #x6c -2))) 0)
                    (= (mx-sph-any words (+ +sph-omap-bit+ (ash #x280 -2)) (* 32 +sph-words+)) 0))
         (return-from mx-sph-iface 0))
       (when (= (mx-sph-output words #x6c) 1)
         (shade-iface-output f outs (gfx-code shade-slot point-size) 0)
         (setf (aref out-word (* 4 outs)) (+ 1 (ash #x6c -2)))
         (setq outs (+ outs 1)))
       (dotimes (v 33)
         ;; v 0: the position; v 1 to 32: generic vector v - 1
         (let ((a (if (= v 0) #x70 (+ #x80 (* 16 (- v 1))))))
           (declare (type (unsigned-byte 32) a))
           (when (/= (logior (mx-sph-output words a) (mx-sph-output words (+ a 4)) (mx-sph-output words (+ a 8))
                             (mx-sph-output words (+ a 12)))
                     0)
             (when (>= outs 32) (return-from mx-sph-iface 0))
             (shade-iface-output f outs (if (= v 0) (gfx-code shade-slot position) (gfx-code shade-slot varying))
                                 (if (= v 0) 0 (- v 1)))
             (dotimes (c 4) (setf (aref out-word (+ (* 4 outs) c)) (+ 1 (ash a -2) c)))
             (setq outs (+ outs 1)))))
       1)
      ((= stage (gfx-code shade-stage fragment))
       (unless ps (return-from mx-sph-iface 0))
       ;; the fragment's coordinates: always slot 0 (made only when read)
       (shade-iface-input f 0 (gfx-code shade-slot frag-coord) 0 0)
       (dotimes (c 4) (mx-sph-in in-map in-scale (+ #x70 (* 4 c)) 0 c 0))
       (setq ins 1)
       (dotimes (v 32)
         (let ((a (+ #x80 (* 16 v))) (mode 0))
           (declare (type (unsigned-byte 32) a mode))
           (dotimes (c 4)
             (let ((m (mx-sph-input words (+ a (* 4 c)))))
               (declare (type (unsigned-byte 32) m))
               (unless (= m 0)
                 (when (and (/= mode 0) (/= mode m)) (return-from mx-sph-iface 0))
                 (setq mode m))))
           (unless (= mode 0)
             (when (>= ins 32) (return-from mx-sph-iface 0))
             (shade-iface-input f ins (gfx-code shade-slot varying) v
                                (case mode (1 (gfx-code shade-interp flat)) (2 (gfx-code shade-interp smooth))
                                  (otherwise (gfx-code shade-interp noperspective))))
             (dotimes (c 4) (mx-sph-in in-map in-scale (+ a (* 4 c)) ins c (if (= mode 2) #x7c 0)))
             (setq ins (+ ins 1)))))
       ;; the colours, the clip distances and the texture coordinates: no place yet
       (let ((a #x280))
         (declare (type (unsigned-byte 32) a))
         (loop while (< a #x3a0)
               do (unless (= (mx-sph-input words a) 0) (return-from mx-sph-iface 0))
                  (setq a (+ a 4))))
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
      (t 0))))
