;; The shader program header (src/dev/gpu/nvgpu/sph.lisp, gen/sph.lisp), versions 3 and 4: our own headers, built by
;; hand from the fields' bits (no header of a game). Each line prints a field by name or what the maps say of an
;; attribute word, and the value the bits give, worked out in the comments. The same words in Mesa's form
;; (nvc0_program.c, [MESANVC0]) are the checks: hdr[0] = 0x20061 | (1 << 10) for a vertex program,
;; 0x20062 | (5 << 10) for a pixel program; the vertex id an input at hdr[10] bit 31; a pixel program's position w at
;; hdr[5] bit 31, its first target's components hdr[18] bits 0-3, the depth hdr[19] bit 1.
(in-package :dev.gpu.nvgpu)

(defvar *fails* 0)

(defun want (what got expected)
  (format t "~40A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun sph (&rest pairs)
  "a header: word i is the value after i in PAIRS, the others 0"
  (let ((w (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0)))
    (loop for (i v) on pairs by #'cddr do (setf (aref w i) v))
    w))

;; a vertex program: version 3, SASS version 1; 256 bytes of local memory (word 1); reads generic 0's four words
;; (bits 192-195: word 6 bits 0-3) and the vertex id (bit 351: word 10 bit 31); writes the position (bits 428-431:
;; word 13 bits 12-15) and generic 1 (bits 436-439: word 13 bits 20-23)
(defparameter *vs* (sph 0 (logior #x20061 (ash 1 10)) 1 #x100 6 #xF 10 #x80000000 13 #x00F0F000))
(want "vs sph-type" (mxs :vtg *vs* sph-type) +sph-type-vtg+)
(want "vs shader-type (vertex 1)" (mxs :vtg *vs* shader-type) (mxsv :vtg shader-type vertex))
(want "vs version" (mxs :vtg *vs* version) 3)
(want "vs sass-version" (mxs :vtg *vs* sass-version) 1)
(want "vs local memory low" (mxs :vtg *vs* shader-local-memory-low-size) #x100)
(want "vs generic-imap-x(0)" (mxs :vtg *vs* generic-imap-x 0) 1)
(want "vs generic-imap-x(1)" (mxs :vtg *vs* generic-imap-x 1) 0)
(want "vs imap-vertex-id" (mxs :vtg *vs* imap-vertex-id) 1)
(want "vs omap-position-w" (mxs :vtg *vs* omap-position-w) 1)
(want "vs generic-omap-z(1)" (mxs :vtg *vs* generic-omap-z 1) 1)
;; by address: a[0x80]-a[0x8c] read, a[0x90] not, a[0x2fc] (the vertex) read; a[0x70]-a[0x7c] and a[0x90]-a[0x9c]
;; written, a[0x80] not
(want "vs input a[0x80]" (mx-sph-input *vs* #x80) 1)
(want "vs input a[0x8c]" (mx-sph-input *vs* #x8c) 1)
(want "vs input a[0x90]" (mx-sph-input *vs* #x90) 0)
(want "vs input a[0x2fc]" (mx-sph-input *vs* #x2fc) 1)
(want "vs output a[0x70]" (mx-sph-output *vs* #x70) 1)
(want "vs output a[0x7c]" (mx-sph-output *vs* #x7c) 1)
(want "vs output a[0x80]" (mx-sph-output *vs* #x80) 0)
(want "vs output a[0x90]" (mx-sph-output *vs* #x90) 1)
(want "vs output a[0x9c]" (mx-sph-output *vs* #x9c) 1)
(want "vs output a[0x400]" (mx-sph-output *vs* #x400) 0)

;; a pixel program that kills pixels (bit 15): reads the position's w (bit 191: word 5 bit 31), generic 0's four
;; words in perspective (2 at bits 192-199: word 6 #xAA), generic 1's x as a constant (1 at bits 200-201: word 6 bit
;; 8), the first clip distance (bit 464: word 14 bit 16); writes target 0's components (bits 576-579: word 18 bits
;; 0-3) and the depth (bit 609: word 19 bit 1)
(defparameter *ps* (sph 0 (logior #x20062 (ash 5 10) #x8000) 5 #x80000000 6 #x1AA 14 #x10000 18 #xF 19 2))
(want "ps sph-type" (mxs :ps *ps* sph-type) +sph-type-ps+)
(want "ps shader-type (pixel 5)" (mxs :ps *ps* shader-type) (mxsv :ps shader-type pixel))
(want "ps kills-pixels" (mxs :ps *ps* kills-pixels) 1)
(want "ps generic-imap-w(0) (perspective 2)" (mxs :ps *ps* generic-imap-w 0) (mxsv :ps generic-imap-w perspective))
(want "ps generic-imap-x(1) (constant 1)" (mxs :ps *ps* generic-imap-x 1) (mxsv :ps generic-imap-x constant))
(want "ps omap-alpha(0)" (mxs :ps *ps* omap-alpha 0) 1)
(want "ps omap-red(1)" (mxs :ps *ps* omap-red 1) 0)
(want "ps omap-depth" (mxs :ps *ps* omap-depth) 1)
(want "ps omap-sample-mask" (mxs :ps *ps* omap-sample-mask) 0)
;; by address: a[0x7c] (w) 1; a[0x80] and a[0x8c] perspective 2; a[0x90] constant 1, a[0x94] unused 0; a[0x2c0]
;; (clip 0) 1; a[0x300] (texture 0's s) unused 0
(want "ps input a[0x7c]" (mx-sph-input *ps* #x7c) 1)
(want "ps input a[0x80]" (mx-sph-input *ps* #x80) 2)
(want "ps input a[0x8c]" (mx-sph-input *ps* #x8c) 2)
(want "ps input a[0x90]" (mx-sph-input *ps* #x90) 1)
(want "ps input a[0x94]" (mx-sph-input *ps* #x94) 0)
(want "ps input a[0x2c0]" (mx-sph-input *ps* #x2c0) 1)
(want "ps input a[0x300]" (mx-sph-input *ps* #x300) 0)
(want "ps output a[0x70] (none)" (mx-sph-output *ps* #x70) 0)

;; a dual vertex program: VertexA reads generic 0 and writes generic 2 (bits 440-443: word 13 bits 24-27), with
;; 512 bytes of local memory; VertexB is *VS*. The header: *VS*'s fields (local memory #x100), the maps' union
;; (word 13 #x0FF0F000)
(defparameter *va* (sph 0 (logior #x20061 (ash 1 10)) 1 #x200 6 #xF 13 #x0F000000))
(defparameter *dual* (mx-sph-dual *va* *vs* (sph)))
(want "dual local memory low (B's)" (mxs :vtg *dual* shader-local-memory-low-size) #x100)
(want "dual word 13" (aref *dual* 13) #x0FF0F000)
(want "dual output a[0xa0] (A's generic 2)" (mx-sph-output *dual* #xa0) 1)
(want "dual output a[0x90] (B's generic 1)" (mx-sph-output *dual* #x90) 1)
(want "dual input a[0x2fc] (B's vertex id)" (mx-sph-input *dual* #x2fc) 1)

;; MX-SPH-IFACE: 1 for a header whose words all have a place in the stage's interface, else 0 and *MX-SPH-REFUSED*
;; the kind (+SPH-REFUSED-...+, bits 12 up) and the word's address. Our headers: *VS* as it is; *VS* with the first
;; clip distance written (OMAP bit 400 + 0x2c0/4 = 576: word 18 bit 0) or the layer (bit 400 + 0x64/4 = 425: word 13
;; bit 9); *PS* (it reads the first clip distance) as a pixel program and as a vertex program; a pixel program whose
;; generic 0 has x in perspective (2 at bits 192-193) and y constant (1 at bits 194-195: word 6 #x6)
(defun iface (words stage)
  "MX-SPH-IFACE of WORDS as STAGE -> (result *MX-SPH-REFUSED*) as one number: result in bit 16"
  (setq *mx-sph-refused* 0)
  (let ((r (mx-sph-iface words stage (make-shade-iface)
                         (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0)
                         (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0)
                         (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)
                         (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))))
    (logior (ash r 16) *mx-sph-refused*)))
(defparameter *vs-clip* (copy-seq *vs*))
(setf (aref *vs-clip* 18) 1)
(defparameter *vs-layer* (copy-seq *vs*))
(setf (aref *vs-layer* 13) (logior (aref *vs-layer* 13) #x200))
(want "iface vs: taken" (iface *vs* (gfx-code shade-stage vertex)) #x10000)
;; *vs* reads generic 0 (slot 0) and vertex-id 0x2fc (slot 1); *vs-inst* adds instance-id 0x2f8 (word 10 bit 30)
(let ((f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (vs-inst (copy-seq *vs*)))
  (setf (aref vs-inst 10) (logior (aref vs-inst 10) #x40000000))
  (want "iface vs: slot 1 vertex-id"
        (progn (mx-sph-iface *vs* (gfx-code shade-stage vertex) f im is ow og)
               (aref (core::sif-in-kind f) 1))
        (gfx-code shade-slot vertex-id))
  (want "iface vs: in-map[0x2fc]" (aref im (ash #x2fc -2)) 5)
  (want "iface vs+inst: taken" (mx-sph-iface vs-inst (gfx-code shade-stage vertex) f im is ow og) 1)
  (want "iface vs+inst: slot 1 instance-id" (aref (core::sif-in-kind f) 1) (gfx-code shade-slot instance-id))
  (want "iface vs+inst: in-map[0x2f8]" (aref im (ash #x2f8 -2)) 5)
  (want "iface vs+inst: slot 2 vertex-id" (aref (core::sif-in-kind f) 2) (gfx-code shade-slot vertex-id))
  (want "iface vs+inst: in-map[0x2fc]" (aref im (ash #x2fc -2)) 9))
(want "iface vs, clip 0: accepted" (iface *vs-clip* (gfx-code shade-stage vertex)) #x10000)
(let ((f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  (want "iface vs, clip 0: taken" (mx-sph-iface *vs-clip* (gfx-code shade-stage vertex) f im is ow og) 1)
  (want "iface vs, clip 0: slot 2 clip-distance" (aref (core::sif-out-kind f) 2) (gfx-code shade-slot clip-distance))
  (want "iface vs, clip 0: slot 2 idx 0" (aref (core::sif-out-index f) 2) 0)
  (want "iface vs, clip 0: ow[8] (0x2c0)" (aref ow 8) (+ 1 (ash #x2c0 -2))))
(want "iface vs, layer: accepted" (iface *vs-layer* (gfx-code shade-stage vertex)) #x10000)
(let ((f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (vs-vpl (copy-seq *vs-layer*))
      (vs-prim (copy-seq *vs*)))
  (setf (aref vs-vpl 13) (logior (aref vs-vpl 13) #x400)) ; viewport-index 0x68
  (setf (aref vs-prim 13) (logior (aref vs-prim 13) #x100)) ; primitive-id 0x60 (refused in VS)
  (want "iface vs, layer+viewport: taken" (mx-sph-iface vs-vpl (gfx-code shade-stage vertex) f im is ow og) 1)
  (want "iface vs, layer+viewport: slot 0 layer" (aref (core::sif-out-kind f) 0) (gfx-code shade-slot layer))
  (want "iface vs, layer+viewport: slot 1 viewport-index" (aref (core::sif-out-kind f) 1) (gfx-code shade-slot viewport-index))
  (want "iface vs, layer+viewport: ow[0] (0x64)" (aref ow 0) (+ 1 (ash #x64 -2)))
  (want "iface vs, layer+viewport: ow[4] (0x68)" (aref ow 4) (+ 1 (ash #x68 -2)))
  (want "iface vs, primitive-id: output 0x60" (iface vs-prim (gfx-code shade-stage vertex)) #x1060))
(want "iface ps: input 0x2c0" (iface *ps* (gfx-code shade-stage fragment)) #x22C0)
(let ((ps-pt (sph 0 (logior #x20062 (ash 5 10)) 6 #x3 14 #x03000000 18 #xF))
      (f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  (want "iface ps, point-coord 0x2e0/0x2e4: taken"
        (mx-sph-iface ps-pt (gfx-code shade-stage fragment) f im is ow og) 1)
  (want "iface ps, point-coord: slot 2 point-coord"
        (aref (core::sif-in-kind f) 2) (gfx-code shade-slot point-coord))
  (want "iface ps, point-coord: in-map[0x2e0]" (aref im (ash #x2e0 -2)) 9)
  (want "iface ps, point-coord: in-map[0x2e4]" (aref im (ash #x2e4 -2)) 10))
(let ((ps-ff (sph 0 (logior #x20062 (ash 5 10)) 6 #x3 18 #xF))
      (f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  (want "iface ps, front-facing 0x3fc: taken"
        (mx-sph-iface ps-ff (gfx-code shade-stage fragment) f im is ow og) 1)
  (want "iface ps, front-facing: slot 2 kind"
        (aref (core::sif-in-kind f) 2) (gfx-code shade-slot front-facing))
  (want "iface ps, front-facing: in-map[0x3fc]" (aref im (ash #x3fc -2)) 9)
  (want "iface ps, y-direction: slot 3 kind"
        (aref (core::sif-in-kind f) 3) (gfx-code shade-slot y-direction))
  (want "iface ps, y-direction: in-map[0x3f8]" (aref im (ash #x3f8 -2)) 13)
  (want "iface ps, sample-id: slot 4 kind"
        (aref (core::sif-in-kind f) 4) (gfx-code shade-slot sample-id))
  (want "iface ps, sample-id: in-map[0x3f4]" (aref im (ash #x3f4 -2)) 17))
;; all 32 input slots full: frag-coord (slot 0) + 31 generic varyings (words 6..13) -> y-direction omitted
(let ((ps-full (sph 0 (logior #x20062 (ash 5 10)) 5 #x80000000
                    6 #x01010101 7 #x01010101 8 #x01010101 9 #x01010101
                    10 #x01010101 11 #x01010101 12 #x01010101 13 #x00010101
                    18 #xF))
      (f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  (want "iface ps, full 32 slots: taken"
        (mx-sph-iface ps-full (gfx-code shade-stage fragment) f im is ow og) 1)
  (want "iface ps, full 32 slots: in-map[0x3f8] omitted" (aref im (ash #x3f8 -2)) 0)
  (want "iface ps, full 32 slots: in-map[0x3f4] omitted" (aref im (ash #x3f4 -2)) 0))
(want "iface ps as a vertex program: the type" (iface *ps* (gfx-code shade-stage vertex)) #x4000)
(want "iface ps, two interpolations at 0x80" (iface (sph 0 (logior #x20062 (ash 5 10)) 6 #x6 18 #xF)
                                                    (gfx-code shade-stage fragment))
      #x3080)

;; legacy varyings: 0x280..0x2bc front/back colours (17..20), 0x2e8 fog (21), 0x300..0x39c texcoords (22..31)
(defparameter *vs-leg* (sph 0 (logior #x20061 (ash 1 10)) 6 #xF 13 #x0000F000 17 #x0F0F0000 18 #x000F0400 19 #x00F00000))
(let ((f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  (want "iface vs legacy: taken" (mx-sph-iface *vs-leg* (gfx-code shade-stage vertex) f im is ow og) 1)
  (want "iface vs legacy: slot 1 varying" (aref (core::sif-out-kind f) 1) (gfx-code shade-slot varying))
  (want "iface vs legacy: slot 1 idx 17 (0x280)" (aref (core::sif-out-index f) 1) 17)
  (want "iface vs legacy: slot 1 ow[0] (0x280)" (aref ow 4) (+ 1 (ash #x280 -2)))
  (want "iface vs legacy: slot 2 idx 19 (0x2a0)" (aref (core::sif-out-index f) 2) 19)
  (want "iface vs legacy: slot 3 idx 21 (0x2e8)" (aref (core::sif-out-index f) 3) 21)
  (want "iface vs legacy: slot 3 ow[1] unused" (aref ow 13) 0)
  (want "iface vs legacy: slot 4 idx 22 (0x300)" (aref (core::sif-out-index f) 4) 22)
  (want "iface vs legacy: slot 5 idx 31 (0x390)" (aref (core::sif-out-index f) 5) 31))
(want "iface vs legacy/generic 17 clash: 0x280"
      (iface (sph 0 (logior #x20061 (ash 1 10)) 15 #x00F00000 17 #x000F0000) (gfx-code shade-stage vertex))
      #x1280)
(want "iface vs point-sprite s: output 0x2e0"
      (iface (sph 0 (logior #x20061 (ash 1 10)) 18 #x00000100) (gfx-code shade-stage vertex))
      #x12E0)

(defparameter *ps-leg* (sph 0 (logior #x20062 (ash 5 10)) 14 #x040000AA 15 #x00000055 18 #xF))
(let ((f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  (want "iface ps legacy: taken" (mx-sph-iface *ps-leg* (gfx-code shade-stage fragment) f im is ow og) 1)
  (want "iface ps legacy: slot 1 idx 17 (0x280)" (aref (core::sif-in-index f) 1) 17)
  (want "iface ps legacy: slot 1 smooth" (aref (core::sif-in-interp f) 1) (gfx-code shade-interp smooth))
  (want "iface ps legacy: scale 0x280 (0x7c)" (aref is (ash #x280 -2)) (+ 1 (ash #x7c -2)))
  (want "iface ps legacy: slot 2 idx 21 (0x2e8)" (aref (core::sif-in-index f) 2) 21)
  (want "iface ps legacy: slot 2 fog smooth" (aref (core::sif-in-interp f) 2) (gfx-code shade-interp smooth))
  (want "iface ps legacy: slot 3 idx 22 (0x300)" (aref (core::sif-in-index f) 3) 22)
  (want "iface ps legacy: slot 3 flat" (aref (core::sif-in-interp f) 3) (gfx-code shade-interp flat))
  (want "iface ps legacy: scale 0x300 (none)" (aref is (ash #x300 -2)) 0))
(want "iface ps legacy, two interps at 0x280"
      (iface (sph 0 (logior #x20062 (ash 5 10)) 14 #x6 18 #xF) (gfx-code shade-stage fragment))
      #x3280)
(want "iface ps legacy/generic 17 clash: 0x280"
      (iface (sph 0 (logior #x20062 (ash 5 10)) 10 #x5500 14 #xAA 18 #xF) (gfx-code shade-stage fragment))
      #x2280)

;; Version 4 (clc797sph.h, :vtg4 and :ps4): 32 words. Word 0 of each is the one [SCARLETNX] ounce.md gives for an
;; SM86 program: 0x020c0481 a vertex program (type 1, version 4 at bits 5-9, shader type 1 at 10-13), 0x000c5482 a
;; pixel program (type 2, version 4, shader type 5, MRT enable at 14). The other words are ours, the maps of the
;; version 3 programs above: their bits are the same in version 4.
(defun sph4 (&rest pairs)
  "a version 4 header: word i is the value after i in PAIRS, the others 0"
  (let ((w (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)))
    (loop for (i v) on pairs by #'cddr do (setf (aref w i) v))
    w))

;; the vertex program: generic 0 read, the vertex id read, the position and generic 1 written (as *VS*); VMAP's
;; position w (bit 671: word 20 bit 31), a word past version 3's header
(defparameter *vs4* (sph4 0 #x020c0481 6 #xF 10 #x80000000 13 #x00F0F000 20 #x80000000))
(want "vs4 sph-type" (mxs :vtg4 *vs4* sph-type) +sph-type-vtg+)
(want "vs4 version" (mxs :vtg4 *vs4* version) 4)
(want "vs4 shader-type (vertex 1)" (mxs :vtg4 *vs4* shader-type) (mxsv :vtg4 shader-type vertex))
(want "vs4 generic-imap-x(0)" (mxs :vtg4 *vs4* generic-imap-x 0) 1)
(want "vs4 imap-vertex-id" (mxs :vtg4 *vs4* imap-vertex-id) 1)
(want "vs4 omap-position-w" (mxs :vtg4 *vs4* omap-position-w) 1)
(want "vs4 vmap-position-w (word 20)" (mxs :vtg4 *vs4* vmap-position-w) 1)
(want "vs4 vmap-position-z" (mxs :vtg4 *vs4* vmap-position-z) 0)
(want "vs4 input a[0x80]" (mx-sph4-input *vs4* #x80) 1)
(want "vs4 input a[0x90]" (mx-sph4-input *vs4* #x90) 0)
(want "vs4 input a[0x2fc]" (mx-sph4-input *vs4* #x2fc) 1)
(want "vs4 output a[0x7c]" (mx-sph4-output *vs4* #x7c) 1)
(want "vs4 output a[0x80]" (mx-sph4-output *vs4* #x80) 0)
(want "vs4 output a[0x9c]" (mx-sph4-output *vs4* #x9c) 1)

;; the pixel program: the maps of *PS*
(defparameter *ps4* (sph4 0 #x000c5482 5 #x80000000 6 #x1AA 14 #x10000 18 #xF 19 2))
(want "ps4 sph-type" (mxs :ps4 *ps4* sph-type) +sph-type-ps+)
(want "ps4 version" (mxs :ps4 *ps4* version) 4)
(want "ps4 shader-type (pixel 5)" (mxs :ps4 *ps4* shader-type) (mxsv :ps4 shader-type pixel))
(want "ps4 mrt-enable" (mxs :ps4 *ps4* mrt-enable) 1)
(want "ps4 kills-pixels" (mxs :ps4 *ps4* kills-pixels) 0)
(want "ps4 generic-imap-w(0) (perspective 2)" (mxs :ps4 *ps4* generic-imap-w 0) (mxsv :ps4 generic-imap-w perspective))
(want "ps4 omap-alpha(0)" (mxs :ps4 *ps4* omap-alpha 0) 1)
(want "ps4 omap-depth" (mxs :ps4 *ps4* omap-depth) 1)
(want "ps4 input a[0x7c]" (mx-sph4-input *ps4* #x7c) 1)
(want "ps4 input a[0x80]" (mx-sph4-input *ps4* #x80) 2)
(want "ps4 input a[0x90]" (mx-sph4-input *ps4* #x90) 1)
(want "ps4 input a[0x94]" (mx-sph4-input *ps4* #x94) 0)
(want "ps4 input a[0x2c0]" (mx-sph4-input *ps4* #x2c0) 1)
(want "ps4 output a[0x70] (none)" (mx-sph4-output *ps4* #x70) 0)

;; a geometry program: type 1, version 3, shader-type 4 (geometry), stream-out-mask 1 (word 0 bits 28-31),
;; threads-per-input-primitive 1 (word 2 bits 24-31), output-topology 7 (trianglestrip, word 3 bits 24-27),
;; max-output-vertex-count 4 (word 4 bits 0-11); reads primitive-id (0x60: word 5 bit 24), position (0x70-0x7c:
;; word 5 bits 28-31), generic 0 (0x80-0x8c: word 6 bits 0-3); writes primitive-id (0x60: word 13 bit 8),
;; layer (0x64: word 13 bit 9), viewport-index (0x68: word 13 bit 10), position (0x70-0x7c: word 13 bits 12-15),
;; and generic 0 (0x80-0x8c: word 13 bits 16-19)
(defparameter *gs*
  (sph 0 (logior #x20061 (ash 4 10) (ash 1 28))
       2 (ash 1 24)
       3 (ash 7 24)
       4 4
       5 #xF1000000
       6 #xF
       13 #x000FF700))
(let ((f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  (want "iface gs: taken" (mx-sph-iface *gs* (gfx-code shade-stage geometry) f im is ow og) 1)
  (want "iface gs: out-prim (triangle-strip)" (sif-gs-out-prim f) (gfx-code topology triangle-strip))
  (want "iface gs: max-verts" (sif-gs-max-verts f) 4)
  (want "iface gs: invocations" (sif-gs-invocations f) 1)
  (want "iface gs: stream-mask" (sif-gs-stream-mask f) 1)
  (want "iface gs: in slot 0 primitive-id" (aref (sif-in-kind f) 0) (gfx-code shade-slot primitive-id))
  (want "iface gs: in slot 1 position" (aref (sif-in-kind f) 1) (gfx-code shade-slot position))
  (want "iface gs: in slot 2 varying" (aref (sif-in-kind f) 2) (gfx-code shade-slot varying))
  (want "iface gs: in-map[0x60]" (aref im (ash #x60 -2)) 1)
  (want "iface gs: in-map[0x70]" (aref im (ash #x70 -2)) 5)
  (want "iface gs: in-map[0x80]" (aref im (ash #x80 -2)) 9)
  (want "iface gs: out slot 0 primitive-id" (aref (sif-out-kind f) 0) (gfx-code shade-slot primitive-id))
  (want "iface gs: out slot 1 layer" (aref (sif-out-kind f) 1) (gfx-code shade-slot layer))
  (want "iface gs: out slot 2 viewport-index" (aref (sif-out-kind f) 2) (gfx-code shade-slot viewport-index))
  (want "iface gs: out slot 3 position" (aref (sif-out-kind f) 3) (gfx-code shade-slot position))
  (want "iface gs: out slot 4 varying" (aref (sif-out-kind f) 4) (gfx-code shade-slot varying))
  (want "iface gs: ow[0] (0x60)" (aref ow 0) (+ 1 (ash #x60 -2)))
  (want "iface gs: ow[4] (0x64)" (aref ow 4) (+ 1 (ash #x64 -2)))
  (want "iface gs: ow[8] (0x68)" (aref ow 8) (+ 1 (ash #x68 -2))))
(want "iface ps as a geometry program: the type" (iface *ps* (gfx-code shade-stage geometry)) #x4000)

;; passthrough GS (word 0 bit 24 = 1) and invalid output-topology are refused cleanly
(defparameter *gs-pass*
  (sph 0 (logior #x10020061 (ash 4 10) #x1000000)
       3 (ash 7 24)
       4 4))
(want "iface gs passthrough refused: type" (iface *gs-pass* (gfx-code shade-stage geometry)) #x4000)
(defparameter *gs-bad-topo*
  (sph 0 (logior #x10020061 (ash 4 10))
       3 (ash 2 24)
       4 4))
(want "iface gs bad output-topology refused: type" (iface *gs-bad-topo* (gfx-code shade-stage geometry)) #x4000)

;; canonical GS input topology mapping (direct + tessellation)
(want "mx-gs-in-prim point-list" (dev.gpu.nvgpu::mx-gs-in-prim (gfx-code topology point-list) 0 0) (gfx-code topology point-list))
(want "mx-gs-in-prim line-strip -> line-list" (dev.gpu.nvgpu::mx-gs-in-prim (gfx-code topology line-strip) 0 0) (gfx-code topology line-list))
(want "mx-gs-in-prim line-loop -> line-list" (dev.gpu.nvgpu::mx-gs-in-prim (gfx-code topology line-loop) 0 0) (gfx-code topology line-list))
(want "mx-gs-in-prim tri-strip -> tri-list" (dev.gpu.nvgpu::mx-gs-in-prim (gfx-code topology triangle-strip) 0 0) (gfx-code topology triangle-list))
(want "mx-gs-in-prim line-adj" (dev.gpu.nvgpu::mx-gs-in-prim (gfx-code topology line-strip-with-adjacency) 0 0) (gfx-code topology line-list-with-adjacency))
(want "mx-gs-in-prim tri-adj" (dev.gpu.nvgpu::mx-gs-in-prim (gfx-code topology triangle-strip-with-adjacency) 0 0) (gfx-code topology triangle-list-with-adjacency))
(want "mx-gs-in-prim tess isoline" (dev.gpu.nvgpu::mx-gs-in-prim (gfx-code topology patch-list) 1 #x100) (gfx-code topology line-list))
(want "mx-gs-in-prim tess point-mode" (dev.gpu.nvgpu::mx-gs-in-prim (gfx-code topology patch-list) 1 #x001) (gfx-code topology point-list))
(want "mx-gs-in-prim tess tri" (dev.gpu.nvgpu::mx-gs-in-prim (gfx-code topology patch-list) 1 #x201) (gfx-code topology triangle-list))

;; a tessellation control program: type 1, version 3, shader-type 2 (tessellation-init),
;; per-patch-attribute-count 3 (word 1 bits 24-31), threads-per-input-primitive 4 (word 2 bits 24-31);
;; reads primitive-id (0x60: word 5 bit 24), position (0x70-0x7c: word 5 bits 28-31), generic 0 (0x80-0x8c: word 6 bits 0-3);
;; writes tess-level-outer (0x10-0x1c: word 12 bits 20-23), tess-level-inner (0x20-0x24: word 12 bits 24-25),
;; position (0x70-0x7c: word 13 bits 12-15), and generic 0 (0x80-0x8c: word 13 bits 16-19)
(defparameter *tcs*
  (sph 0 (logior #x20061 (ash 2 10))
       1 (ash 3 24)
       2 (ash 4 24)
       5 #xF1000000
       6 #xF
       12 #x03F00000
       13 #x000FF000))
(let ((f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  (want "iface tcs: taken" (mx-sph-iface *tcs* (gfx-code shade-stage tess-control) f im is ow og) 1)
  (want "iface tcs: patch-verts" (sif-tess-patch-verts f) 4)
  (want "iface tcs: patch-attrs" (sif-tess-patch-attrs f) 3)
  (want "iface tcs: in slot 0 primitive-id" (aref (sif-in-kind f) 0) (gfx-code shade-slot primitive-id))
  (want "iface tcs: in slot 1 position" (aref (sif-in-kind f) 1) (gfx-code shade-slot position))
  (want "iface tcs: in slot 2 varying" (aref (sif-in-kind f) 2) (gfx-code shade-slot varying))
  (want "iface tcs: out slot 0 tess-level-outer" (aref (sif-out-kind f) 0) (gfx-code shade-slot tess-level-outer))
  (want "iface tcs: out slot 1 tess-level-inner" (aref (sif-out-kind f) 1) (gfx-code shade-slot tess-level-inner))
  (want "iface tcs: out slot 2 position" (aref (sif-out-kind f) 2) (gfx-code shade-slot position))
  (want "iface tcs: out slot 3 varying" (aref (sif-out-kind f) 3) (gfx-code shade-slot varying))
  (want "iface tcs: ow[0] (0x10)" (aref ow 0) (+ 1 (ash #x10 -2)))
  (want "iface tcs: ow[4] (0x20)" (aref ow 4) (+ 1 (ash #x20 -2)))
  (want "iface tcs: ow[8] (0x70)" (aref ow 8) (+ 1 (ash #x70 -2))))
(want "iface vs as a tcs program: the type" (iface *vs* (gfx-code shade-stage tess-control)) #x4000)

;; a tessellation evaluation program: type 1, version 3, shader-type 3 (tessellation),
;; per-patch-attribute-count 2 (word 1 bits 24-31);
;; reads tess-level-outer (0x10-0x1c: word 5 bits 4-7), tess-level-inner (0x20-0x24: word 5 bits 8-9),
;; position (0x70-0x7c: word 5 bits 28-31), generic 0 (0x80-0x8c: word 6 bits 0-3),
;; tess-coord (0x2f0-0x2f4: word 10 bits 28-29);
;; writes position (0x70-0x7c: word 13 bits 12-15) and generic 0 (0x80-0x8c: word 13 bits 16-19)
(defparameter *tes*
  (sph 0 (logior #x20061 (ash 3 10))
       1 (ash 2 24)
       5 #xF00003F0
       6 #xF
       10 #x30000000
       13 #x000FF000))
(let ((f (make-shade-iface))
      (im (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (is (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
      (ow (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
      (og (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0)))
  (want "iface tes: taken" (mx-sph-iface *tes* (gfx-code shade-stage tess-eval) f im is ow og) 1)
  (want "iface tes: patch-attrs" (sif-tess-patch-attrs f) 2)
  (want "iface tes: in slot 0 tess-level-outer" (aref (sif-in-kind f) 0) (gfx-code shade-slot tess-level-outer))
  (want "iface tes: in slot 1 tess-level-inner" (aref (sif-in-kind f) 1) (gfx-code shade-slot tess-level-inner))
  (want "iface tes: in slot 2 tess-coord" (aref (sif-in-kind f) 2) (gfx-code shade-slot tess-coord))
  (want "iface tes: in slot 3 position" (aref (sif-in-kind f) 3) (gfx-code shade-slot position))
  (want "iface tes: in slot 4 varying" (aref (sif-in-kind f) 4) (gfx-code shade-slot varying))
  (want "iface tes: in-map[0x10]" (aref im (ash #x10 -2)) 1)
  (want "iface tes: in-map[0x20]" (aref im (ash #x20 -2)) 5)
  (want "iface tes: in-map[0x2f0]" (aref im (ash #x2f0 -2)) 9)
  (want "iface tes: in-map[0x2f4]" (aref im (ash #x2f4 -2)) 10)
  (want "iface tes: out slot 0 position" (aref (sif-out-kind f) 0) (gfx-code shade-slot position))
  (want "iface tes: out slot 1 varying" (aref (sif-out-kind f) 1) (gfx-code shade-slot varying))
  ;; SET_TESSELLATION_PARAMETERS decode: tri + frac-even + cw (point-mode 0)
  (mx-sph-tess-params f (logior 1 (ash 2 4) (ash 2 8)))
  (want "tess params: domain tri" (sif-tess-domain f) (gfx-code tess-domain tri))
  (want "tess params: spacing frac-even" (sif-tess-spacing f) (gfx-code tess-spacing frac-even))
  (want "tess params: winding cw" (sif-tess-winding f) (gfx-code tess-winding cw))
  (want "tess params: point-mode 0" (sif-tess-point-mode f) 0)
  ;; SET_TESSELLATION_PARAMETERS decode: quad + frac-odd + points (point-mode 1, ccw)
  (mx-sph-tess-params f (logior 2 (ash 1 4) (ash 0 8)))
  (want "tess params: domain quad" (sif-tess-domain f) (gfx-code tess-domain quad))
  (want "tess params: spacing frac-odd" (sif-tess-spacing f) (gfx-code tess-spacing frac-odd))
  (want "tess params: winding ccw" (sif-tess-winding f) (gfx-code tess-winding ccw))
  (want "tess params: point-mode 1" (sif-tess-point-mode f) 1))
(want "iface tcs as a tes program: the type" (iface *tcs* (gfx-code shade-stage tess-eval)) #x4000)

(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
