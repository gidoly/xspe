;;;; present.lisp - the PS3's RSX events and presenter bridge over the backend-neutral :present replay API.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The RSX (src/isa/rsx/state.lisp) calls (rsx-event rsx kind) after each
;;;; clear, draw, flip, and sync; this thin backend-neutral bridge routes RSX state,
;;;; core:grv shaders (rsxgrv.lisp), and textures through src/present/'s replay API
;;;; (present-replay-*), and provides draw tracing (--trace) and program dumping
;;;; (--dump-programs).

(defpackage :sys.ps3.present
  (:use :cl :core :isa.rsx :present)
  (:export #:ps3-present-status #:ps3-present-summary #:ps3-present-forget-uploads #:ps3-trace-until))

(in-package :sys.ps3.present)

;;; ---- RSX shader key, constant banks & program compilation (over present-replay stage-cache) ----

(defmacro rsx-fp-constants () 252)

(defstruct (rsx-shaders (:conc-name rsh-))
  (key (isel:make-rsx-shade-key) :type isel:rsx-shade-key)
  (const-slot (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (fs-slots (make-array 129024 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (129024)))
  (vs 0 :type u64) (fs 0 :type u64) (vs-entry 0 :type u32) (fs-entry 0 :type u32) (mask 0 :type u32)
  (vp-const-gen 0 :type u32) (vp-ptsize 0 :type u32) (vp-branch 0 :type u32)
  (vp-pw 0 :type u32) (vp-ph 0 :type u32) (vp-vx 0 :type u32) (vp-vy 0 :type u32) (vp-vw 0 :type u32) (vp-vh 0 :type u32)
  (vp-cache (make-rsx-vp-cache) :type rsx-vp-cache)
  (fp-entry 0 :type u32) (fp-addr 0 :type u32) (fp-aref 0 :type u32) (fp-win 0 :type u32)
  (fp-run 0 :type u32) (fp-writes 0 :type u32) (fp-has-const 0 :type u32)
  (noted 0 :type u64)                   ; the targets, run and transfers of the last RSX-NOTE-TARGETS
  (owed 0 :type u8)                     ; 1: RSX-NOTE-TARGETS noted something since RSX-GIVE-OWED last looked
  (room 0 :type u32)                    ; the targets made when RSX-MAKE-ROOM last looked
  (picture 0 :type u64)                 ; the hash of the display buffer being shown, all of it
  (refused (present::make-texrefusal) :type present::texrefusal)) ; the programs with no module, by their hash: each is said once

(declaim (type rsx-shaders *rsx-shaders*) (type u8 *present-write-back*) (type gfx *present-display-gfx*)
         (type u32 *rsx-zpass-slot-queries*) (type u1 *rsx-zpass-no-mark-said*)
         (type u32 *rsx-owed-given* *rsx-owed-unread* *rsx-owed-refused* *rsx-recast* *rsx-lines-taken* *rsx-lines-refused*
              *rsx-begun* *rsx-gives* *rsx-give-waits*)
         (type u64 *rsx-give-bytes* *rsx-give-ns* *rsx-tile-ns* *rsx-take-ns*))
(defvar *rsx-shaders* (make-rsx-shaders))
(defvar *present-write-back* 1 "1: display buffers are written back to guest memory at each flip")
(defvar *present-display-gfx* (make-gfx) "scratch: a display buffer as texture unit 0")
(defparameter *rsx-zpass-slot-queries* 0)
(defparameter *rsx-zpass-no-mark-said* 0)
(defparameter *rsx-owed-given* 0 "targets given to memory before a notice of the RSX's")
(defparameter *rsx-owed-unread* 0
  "those of them that no SPU has read: they lie in main memory, and the PPU may read them")
(defparameter *rsx-owed-refused* 0 "targets owed whose format has no way back")
(defparameter *rsx-recast* 0 "targets reinterpreted directly on the GPU at a format or shape change")
(defparameter *rsx-lines-taken* 0 "lines of 128 bytes that the SPUs wrote into a target's memory, put into the target")
(defparameter *rsx-begun* 0 "targets that began as what their memory held")
(defparameter *rsx-lines-refused* 0
  "those for which the upload buffer had no room, or the surface no image: they are lost")
(defparameter *rsx-gives* 0 "write-backs of a target, whoever wanted it, and what they came to")
(defparameter *rsx-give-bytes* 0)
(defparameter *rsx-give-ns* 0)
(defparameter *rsx-give-waits* 0 "how often the processors waited for them")
(defparameter *rsx-tile-ns* 0 "of that, putting rows into the order of a tile region")
(defparameter *rsx-take-ns* 0 "what putting the SPUs' lines into targets took")

(defun rsx-texture-kind (rsx u)
  (declare (type rsx rsx) (type u8 u))
  (let ((g (rsx-gfx rsx)))
    (if (= (gfx-ref g texture u enable) 0) (gfx-code texture-kind none) (gfx-ref g texture u kind))))

(defun rsx-depth-remap (g u)
  "unit U's remap, three bits for each of R G B A, when it reads a depth: the depth, or the constant that the remap or
   the format puts there"
  (declare (type gfx g) (type u8 u))
  (let ((r (gfx-code component-swizzle r)) (m 0))
    (declare (type u32 r m))
    (dotimes (o 4 m)
      (let* ((s (present-replay-swizzle g u o)) (c (if (< s r) s (rsx-rtt-channel (gfx-ref g texture u format) (- s r)))))
        (declare (type u32 s c))
        (setq m (logior m (ash (min c r) (* 3 o))))))))

(defun rsx-texture-depth (g u)
  "the shader's control bits of unit U when what it reads is a depth: 14, the depth's bytes are read as colours; 15
   alone, its remap has constants, which a view of a depth need not give (Vulkan: ONE is undefined), nor one of a
   compare's result"
  (declare (type gfx g) (type u8 u))
  (let* ((code (gfx-ref g texture u format)) (bytes (rsx-rtt-depth-color-bits code))
         (depth (if (rsx-depth-texture-format-p code) 1 0)))
    (declare (type u32 code) (type u16 bytes) (type u1 depth))
    (cond ((= (gfx-ref g texture u enable) 0) 0)
          ((not (or (present-replay-texture-shadow-p g u)
                    (and (or (/= bytes 0) (= depth 1) (= code #x10094))  ; X16: a depth of 16 bits read as it
                         (present-replay-depth-target-at-p *present* g u depth))))
           0)
          ((/= bytes 0) bytes)
          ((= (rsx-depth-remap g u) #x6DB) 0)            ; the depth in each of the four
          (t #x8000))))

(defun rsx-texture-texel (rsx u)
  "unit U's TEXEL (gfx.lisp) for the shader: a channel that the view decodes from sRGB is no code any more, only rounded"
  (declare (type rsx rsx) (type u8 u))
  (let* ((g (rsx-gfx rsx)) (texel (gfx-ref g texture u texel)) (by-view (present-replay-srgb-by-view g u)))
    (declare (type u16 texel) (type u32 by-view))
    (dotimes (o 4 texel)
      (when (and (logbitp o by-view) (<= 1 (ldb (byte 3 (* 3 o)) texel) 3))
        (setq texel (dpb 4 (byte 3 (* 3 o)) texel))))))

(defun rsx-texture-control (rsx u)
  (declare (type rsx rsx) (type u8 u))
  (let ((g (rsx-gfx rsx)))
    (logior (gfx-ref g texture u control)
            (ash (logand (gfx-ref g texture u srgb) (lognot (present-replay-srgb-by-view g u))) 8)
            (rsx-texture-depth g u))))

(defun rsx-texture-remap (g u control)
  (declare (type gfx g) (type u8 u) (type u16 control))
  (if (= (ldb (byte 2 14) control) 2)
      (rsx-depth-remap g u)
      (let ((m 0))
        (declare (type u32 m))
        (dotimes (o 4 m) (setq m (logior m (ash (ldb (byte 3 0) (present-replay-swizzle g u o)) (* 3 o))))))))

(defun rsx-present-key (key rsx)
  (declare (type isel:rsx-shade-key key) (type rsx rsx))
  (let ((g (rsx-gfx rsx)))
    (setf (isel:rsk-output-mask key) (mreg NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK)
          (isel:rsk-clip-control key) (mreg NV4097_SET_USER_CLIP_PLANE_CONTROL)
          (isel:rsk-shader-control key) (mreg NV4097_SET_SHADER_CONTROL)
          (isel:rsk-two-side key) (if (= (mreg NV4097_SET_TWO_SIDE_LIGHT_EN) 0) 0 1)
          (isel:rsk-flat key) (if (= (gfx-ref g raster shade-model) (gfx-code shade-model flat)) 1 0)
          (isel:rsk-targets key) (max 1 (min 4 (gfx-ref g color-target count)))
          (isel:rsk-alpha-test key) (gfx-ref g alpha-test enable)
          (isel:rsk-alpha-func key) (gfx-ref g alpha-test compare)
          (isel:rsk-window-origin key) (min 1 (ldb (byte 4 12) (mreg NV4097_SET_SHADER_WINDOW)))
          (isel:rsk-srgb-output key) (rsx-srgb-output-p rsx)
          (isel:rsk-debug key) (present-replay-shade-debug))
    (dotimes (i 10) (setf (aref (isel:rsk-texcoord-control key) i) (mreg NV4097_SET_TEX_COORD_CONTROL i)))
    (dotimes (i 16)
      (setf (aref (isel:rsk-tex-kind key) i) (rsx-texture-kind rsx i)
            (aref (isel:rsk-tex-control key) i) (rsx-texture-control rsx i)
            (aref (isel:rsk-tex-remap key) i) (rsx-texture-remap g i (aref (isel:rsk-tex-control key) i))
            (aref (isel:rsk-tex-texel key) i) (rsx-texture-texel rsx i)))
    (let ((vu 0))
      (declare (type u8 vu))
      (dotimes (i 4)
        (setf (aref (isel:rsk-vtex-kind key) i) (rsx-texture-kind rsx (+ 16 i)))
        (when (= (gfx-ref g texture (+ 16 i) unnormalized) 1) (setq vu (logior vu (ash 1 i)))))
      (setf (isel:rsk-vtex-unnorm key) vu)))
  nil)

(defun rsx-fp-fill-const-slots (address ps slot n)
  "Populate PS's inline fragment constant slot table for cache SLOT (up to N entries) from guest ADDRESS."
  (declare (type u32 address slot n) (type rsx-shaders ps))
  (let ((s 0) (k 0) (len (isa.rsx:fp-length address 4096)))
    (declare (type u32 s k len))
    (loop
      (when (or (>= s len) (>= k n)) (return))
      (let ((c (isa.rsx:fp-has-constant (isa.rsx:fp-fetch address s))))
        (declare (type u32 c))
        (when (and (= c 1) (< (1+ s) 1024))
          (setf (aref (rsh-fs-slots ps) (+ (* slot (rsx-fp-constants)) k)) (1+ s))
          (setq k (1+ k)))
        (setq s (+ s 1 c)))))
  nil)

(defun rsx-refuse-program (ps frag-p at n code)
  "the program at AT (of N slots; a vertex program's first slot, N 0) has no module, whose hash is CODE: count it, and
   say why once. What draws with it is skipped (the status line's \"programs\")"
  (declare (type rsx-shaders ps) (type u1 frag-p) (type u32 at n) (type u64 code))
  (let ((r (rsh-refused ps)))
    (present-replay-inc-failed)
    (setf (texrefusal-count r) (+ (texrefusal-count r) 1))
    (when (= (present::texrefusal-record r (ldb (byte 32 0) (logxor code (ash code -32)))) 1)
      (if (= frag-p 1)
          (lib:say 0 "present: the RSX fragment program at " (hex at 8) ", " (udec n) " slots, is refused")
          (lib:say 0 "present: the RSX vertex program from slot " (udec at) " is refused"))
      (host-write-string "present: ") (isel:rsxgrv-why-say isel:*rsxgrv-why*)
      (host-write-string "; what it would draw is skipped") (host-newline)
      (when (= (texrefusal-said r) present::+texrefusal-codes+)
        (lib:say 0 "present: more refused programs are counted in the status line alone"))))
  nil)

(defun rsx-vertex-module (p ps rsx)
  (declare (type present p) (type rsx-shaders ps) (type rsx rsx))
  (let* ((key (rsh-key ps)) (sc (present-replay-stage-cache 0)) (start (mreg NV4097_SET_TRANSFORM_PROGRAM_START))
         (serial (rsx-prog-serial rsx)) (vc (rsh-vp-cache ps)))
    (declare (type u32 start serial))
    (when (= (rsx-vp-cache-hit-p vc serial start 65536) 0)
      (rsx-vp-cache-store vc serial start 65536
                          (isel:rsxgrv-vp-hash (rsx-program rsx) start 65536)
                          (isel:rsx-vp-units (rsx-program rsx) start)))
    (let* ((code-hash (rvpx-hash vc))
           (state-hash (isel:rsx-shade-key-hash key 0 (rvpx-units vc)))
           (h (gfx-mix code-hash state-hash))
           (hit (stage-cache-find sc h)))
      (declare (type u64 code-hash state-hash h) (type u32 hit))
      (unless (= hit 0)
        (setf (rsh-vs ps) (aref (sc-handle sc) (1- hit)) (rsh-vs-entry ps) (1- hit))
        (return-from rsx-vertex-module 1))
      (let ((dhit (present-replay-stage-cache-load p sc 0 h state-hash code-hash 8704 1)))
        (declare (type u32 dhit))
        (unless (= dhit 0)
          (setf (rsh-vs ps) (aref (sc-handle sc) (1- dhit)) (rsh-vs-entry ps) (1- dhit))
          (return-from rsx-vertex-module 1)))
      (let ((ok (isel:rsxgrv-vp-stage-graph (rsx-program rsx) start 65536 key (present-replay-stage-iface) 0)))
        (declare (type u32 ok))
        (present-replay-add-untranslated isel:*rsxgrv-untranslated*)
        (when (= ok 0) (rsx-refuse-program ps 0 start 0 code-hash) (return-from rsx-vertex-module 0))
        (let ((slot1 (present-replay-compile-stage-cache p sc 0 h 0 1 state-hash code-hash 8704)))
          (when (= slot1 0) (return-from rsx-vertex-module 0))
          (setf (rsh-vs ps) (aref (sc-handle sc) (- slot1 1)) (rsh-vs-entry ps) (- slot1 1))
          1)))))

(defun rsx-fragment-module (p ps rsx)
  (declare (type present p) (type rsx-shaders ps) (type rsx rsx))
  (let* ((key (rsh-key ps)) (sc (present-replay-stage-cache 1)) (code-hash 0) (units 0) (slots 0)
         (address (wrap 32 (gfx-ref (rsx-gfx rsx) program (gfx-code shade-stage fragment) identity))))
    (declare (type u64 code-hash) (type u32 units slots))
    (when (= address 0) (return-from rsx-fragment-module 0))
    (multiple-value-setq (code-hash units slots) (isel:rsxgrv-fp-scan address (isel:rsk-shader-control key)))
    (let* ((state-hash (isel:rsx-shade-key-hash key 1 units))
           (h (gfx-mix code-hash state-hash))
           (hit (stage-cache-find sc h)))
      (declare (type u64 state-hash h) (type u32 hit))
      (unless (= hit 0)
        (setf (rsh-fs ps) (aref (sc-handle sc) (1- hit)) (rsh-fs-entry ps) (1- hit))
        (return-from rsx-fragment-module 1))
      (let* ((fp-bytes (* 16 slots))
             (dhit (present-replay-stage-cache-load p sc 1 h state-hash code-hash fp-bytes 1)))
        (declare (type u32 fp-bytes dhit))
        (unless (= dhit 0)
          (let* ((slot (1- dhit))
                 (n (aref (sc-aux sc) slot)))
            (declare (type u32 slot n))
            (setf (rsh-fs ps) (aref (sc-handle sc) slot) (rsh-fs-entry ps) slot)
            (when (> n 0)
              (rsx-fp-fill-const-slots address ps slot n))
            (return-from rsx-fragment-module 1)))
        (let ((nc (isel:rsxgrv-fp-stage-graph address key (present-replay-stage-iface) (rsh-const-slot ps))))
          (declare (type u32 nc))
          (present-replay-add-untranslated isel:*rsxgrv-untranslated*)
          (when (= nc #xFFFFFFFF)
            (rsx-refuse-program ps 1 address (ash fp-bytes -4) code-hash)
            (return-from rsx-fragment-module 0))
          (let* ((n (min nc (rsx-fp-constants)))
                 (slot1 (present-replay-compile-stage-cache p sc 1 h n 1 state-hash code-hash fp-bytes)))
            (when (= slot1 0) (return-from rsx-fragment-module 0))
            (let ((slot (- slot1 1)))
              (setf (rsh-fs ps) (aref (sc-handle sc) slot) (rsh-fs-entry ps) slot)
              (dotimes (i n)
                (setf (aref (rsh-fs-slots ps) (+ (* slot (rsx-fp-constants)) i)) (aref (rsh-const-slot ps) i)))
              1)))))))

(defun rsx-program-data (p ps rsx)
  (declare (type present p) (type rsx-shaders ps) (type rsx rsx))
  (let* ((g (rsx-gfx rsx)) (up (pr-uploads p)) (cur-buf (pr-upload-buffer p)) (cgen (rsx-const-gen rsx))
         (ptsize (f32-bits (gfx-ref g raster point-size))) (branch (mreg NV4097_SET_TRANSFORM_BRANCH_BITS))
         (pw (gfx-pass-right g)) (ph (gfx-pass-bottom g))
         (vpx (f32-bits (gfx-ref g viewport 0 x))) (vpy (f32-bits (gfx-ref g viewport 0 y)))
         (vpw (f32-bits (gfx-ref g viewport 0 width))) (vph (f32-bits (gfx-ref g viewport 0 height)))
         (vp-hit (and (/= up 0) (= (present-replay-vp-up) up) (= (present-upload-buffer-of p (present-replay-vp-off)) cur-buf)
                      (= (rsh-vp-const-gen ps) cgen) (= (rsh-vp-ptsize ps) ptsize) (= (rsh-vp-branch ps) branch)
                      (= (rsh-vp-pw ps) pw) (= (rsh-vp-ph ps) ph) (= (rsh-vp-vx ps) vpx) (= (rsh-vp-vy ps) vpy)
                      (= (rsh-vp-vw ps) vpw) (= (rsh-vp-vh ps) vph)))
         (e (rsh-fs-entry ps)) (nconst (present-replay-stage-aux 1 e))
         (address (wrap 32 (gfx-ref g program (gfx-code shade-stage fragment) identity)))
         (aref-bits (f32-bits (gfx-ref g alpha-test reference))) (win (ldb (byte 12 0) (mreg NV4097_SET_SHADER_WINDOW)))
         (run (rsx-runs rsx)) (writes (wrap 32 (+ (rsx-transfers rsx) (rsx-blits rsx))))
         (fp-hit (and (/= up 0) (= (present-replay-fp-up) up) (= (present-upload-buffer-of p (present-replay-fp-off)) cur-buf)
                      (= (rsh-fp-aref ps) aref-bits) (= (rsh-fp-win ps) win)
                      (if (= nconst 0) (= (rsh-fp-has-const ps) 0)
                          (and (= (rsh-fp-has-const ps) 1) (= (rsh-fp-entry ps) e) (= (rsh-fp-addr ps) address)
                               (= (rsh-fp-run ps) run) (= (rsh-fp-writes ps) writes)))))
         (vp (if vp-hit (present-replay-vp-off) (present-ubo-alloc p (* 16 (+ isel:+rsx-vp-params+ 4)))))
         (fp (if fp-hit (present-replay-fp-off) (present-ubo-alloc p (* 16 (+ isel:+rsx-fp-params+ (rsx-fp-constants)))))))
    (declare (type u32 up cgen ptsize branch pw ph vpx vpy vpw vph e nconst address aref-bits win run writes vp fp))
    (when (or (= vp #xFFFFFFFF) (= fp #xFFFFFFFF)) (return-from rsx-program-data 0))
    (unless vp-hit
      (present-replay-put-constants vp (rsx-constants rsx) (* 16 isel:+rsx-vp-params+))
      (let ((at (+ vp (* 16 isel:+rsx-vp-params+))))
        (present-replay-put32 at ptsize) (present-replay-put32 (+ at 4) branch)
        (present-replay-put32 (+ at 8) 0) (present-replay-put32 (+ at 12) 0) (present-replay-viewport-params g (+ at 16)))
      (present-replay-set-vp-cache up vp)
      (setf (rsh-vp-const-gen ps) cgen (rsh-vp-ptsize ps) ptsize
            (rsh-vp-branch ps) branch (rsh-vp-pw ps) pw (rsh-vp-ph ps) ph
            (rsh-vp-vx ps) vpx (rsh-vp-vy ps) vpy (rsh-vp-vw ps) vpw (rsh-vp-vh ps) vph))
    (unless fp-hit
      (present-replay-put32 fp aref-bits) (present-replay-put32 (+ fp 4) (f32-bits (float win 1.0)))
      (loop for i from 2 below (* 4 isel:+rsx-fp-params+) do (present-replay-put32 (+ fp (* 4 i)) 0))
      (dotimes (i nconst)
        (let ((slot (aref (rsh-fs-slots ps) (+ (* e (rsx-fp-constants)) i)))
              (at (+ fp (* 16 (+ isel:+rsx-fp-params+ i)))))
          (dotimes (k 4) (present-replay-put32 (+ at (* 4 k)) (fp-fetch-word (wrap 32 (+ address (* 16 slot) (* 4 k))))))))
      (present-replay-set-fp-cache up fp)
      (setf (rsh-fp-entry ps) e (rsh-fp-addr ps) address
            (rsh-fp-aref ps) aref-bits (rsh-fp-win ps) win (rsh-fp-run ps) run (rsh-fp-writes ps) writes
            (rsh-fp-has-const ps) (if (= nconst 0) 0 1)))
    (present-replay-bind-programs up vp fp)
    1))

(defun rsx-programs (p rsx)
  (declare (type present p) (type rsx rsx))
  (let ((ps *rsx-shaders*))
    (rsx-present-key (rsh-key ps) rsx)
    (if (and (= (rsx-vertex-module p ps rsx) 1) (= (rsx-fragment-module p ps rsx) 1) (= (rsx-program-data p ps rsx) 1))
        (progn (setf (rsh-mask ps) (logior (present-replay-stage-samplers 0 (rsh-vs-entry ps))
                                           (present-replay-stage-samplers 1 (rsh-fs-entry ps))))
               1)
        0)))

;;; ---- textures & vertex input (over present-replay) ----------------------------------------------

(defun rsx-unit-face-bytes (g u)
  "the guest bytes from one face of unit U's texture to the next"
  (declare (type gfx g) (type u8 u))
  (rsx-texture-face-bytes (gfx-ref g texture u format) (gfx-ref g texture u layout) (gfx-ref g texture u width)
                          (gfx-ref g texture u height) (gfx-ref g texture u depth) (gfx-ref g texture u pitch)
                          (gfx-ref g texture u border) (gfx-ref g texture u levels)))

;; a texture in a tile region of main memory (src/isa/rsx/tile.lisp): the RSX counts rows, the memory has tiles
(defun rsx-texture-tile (rsx g u)
  "the tile region + 1 that unit U's texture starts in, 0 for none. The RSX's own memory has none that counts, and what
   is shown lies there, whose unit is not the RSX's"
  (declare (type rsx rsx) (type gfx g) (type u8 u))
  (if (>= (gfx-ref g texture u address) (rsx-local-base rsx))
      0
      (rsx-tile-at rsx (ldb (byte 31 0) (if (< u 16)
                                            (mreg NV4097_SET_TEXTURE_OFFSET u)
                                            (mreg NV4097_SET_VERTEX_TEXTURE_OFFSET (- u 16)))))))

(defun rsx-texture-upload (p rsx g u use image as)
  "unit U's faces and levels from memory into IMAGE, for USE; AS, not 0: as texels of this surface format"
  (declare (type present p) (type rsx rsx) (type gfx g) (type u8 u use) (type u32 image as))
  (let ((tile (rsx-texture-tile rsx g u)))
    (declare (type u32 tile))
    (macrolet ((place (ea) `(rsx-tile-ea rsx tile ,ea))
               (run (ea n) `(rsx-tile-run tile ,ea ,n)))
      (present-replay-upload-gfx-texture
        (p g u use image
         :face-bytes-form (rsx-unit-face-bytes g u)
         :level-blocks-fn rsx-level-blocks :level-extent-fn rsx-level-extent
         :level-offset-fn rsx-texture-level-offset :texel-offset-fn rsx-texel-offset :format-bytes-fn rsx-format-bytes
         :place-fn place :run-fn run :as as)))))

(defun rsx-texture-hash (rsx tile address bytes)
  "the hash of the BYTES that the RSX counts from ADDRESS on: in tile region TILE - 1 that of the tiles they lie in, and
   of its shape"
  (declare (type rsx rsx) (type u32 tile address bytes))
  (if (= tile 0)
      (present-texture-hash address bytes)
      (let* ((span (rsx-tile-span rsx tile address bytes)) (from (ldb (byte 32 0) span)))
        (declare (type u64 span) (type u32 from))
        (present-mix (present-texture-hash from (ldb (byte 32 32) span)) (rsx-tile-shape rsx tile)))))

(defun present-texture-image (p rsx g u use)
  (declare (type present p) (type rsx rsx) (type gfx g) (type u8 u use))
  (macrolet ((upload (p g u use image) `(rsx-texture-upload ,p rsx ,g ,u ,use ,image 0)))
    (let ((bytes (* (present-replay-texture-faces g u) (rsx-unit-face-bytes g u))))
      (declare (type u32 bytes))
      (present-replay-ensure-gfx-texture
        (p g u use bytes upload :picture-hash-form (rsh-picture *rsx-shaders*)
         :content-hash-form (rsx-texture-hash rsx (rsx-texture-tile rsx g u) (wrap 32 (gfx-ref g texture u address))
                                              bytes))))))

(defun rsx-rtt-surface-format (p g u)
  "guest surface format code of the colour render target sampled by unit U, or 0"
  (declare (type present p) (type gfx g) (type u8 u))
  (let ((slot (if (gfx-texture-cube-p (gfx-ref g texture u kind))
                  (aref (present::rp-cube-slot (present::rh-ctx)) 0)
                  (present-replay-target-at-for p (gfx-ref g texture u address) 0
                                                (gfx-ref g texture u width) (gfx-ref g texture u height)
                                                (rsx-format-bytes (gfx-ref g texture u format))))))
    (declare (type u32 slot))
    (if (= slot 0) 0 (aref (pr-target-format p) (1- slot)))))

(defun rsx-tex-recast-allowed-p (p rsx g u)
  "T when unit U may GPU-recast a live dirty colour target at its address without falling back to write-back:
   both texture and target are linear/untiled and no SPU-written line overlaps the target's span."
  (declare (type present p) (type rsx rsx) (type gfx g) (type u8 u))
  (when (/= (rsx-texture-tile rsx g u) 0)
    (return-from rsx-tex-recast-allowed-p nil))
  (multiple-value-bind (ds age) (present-replay-dirty-color-target p (gfx-ref g texture u address))
    (declare (type u32 ds age) (ignore age))
    (when (= ds 0)
      (return-from rsx-tex-recast-allowed-p nil))
    (when (/= (rsx-target-tile p rsx ds) 0)
      (return-from rsx-tex-recast-allowed-p nil))
    (let ((span (rsx-target-span p rsx ds)))
      (declare (type u64 span))
      (= (rsx-shared-spu-written-p (ldb (byte 32 0) span) (ldb (byte 32 32) span)) 0))))

(defun rsx-prepare-textures (p rsx mask)
  (declare (type present p) (type rsx rsx) (type u32 mask))
  (let ((g (rsx-gfx rsx)))
    (dotimes (u 20)
      (when (logbitp u mask)
        (when (and (= (gfx-ref g texture u enable) 1)
                   (= (rsx-shared-new-p
                       (gfx-mix (logior (gfx-ref g texture u address) (ash (gfx-ref g texture u width) 32)
                                        (ash (gfx-ref g texture u height) 48))
                                (gfx-ref g texture u format)))
                      1))
          (rsx-take-slot-lines
           p rsx (present-replay-target-at-for p (gfx-ref g texture u address) 2
                                               (gfx-ref g texture u width) (gfx-ref g texture u height)
                                               (rsx-format-bytes (gfx-ref g texture u format)))))
        (present-replay-prepare-gfx-unit
          (p g u ch
           :depth-fmt-form (rsx-depth-texture-format-p (gfx-ref g texture u format))
           :rtt-channel-form (rsx-rtt-channel (gfx-ref g texture u format) ch (rsx-rtt-surface-format p g u))
           :ensure-tex-form (present-texture-image p rsx g u (if (present-replay-texture-shadow-p g u) 1 0))
           :face-bytes-form (rsx-unit-face-bytes g u) :level-offset-fn rsx-texture-level-offset
           :allow-tex-recast (rsx-tex-recast-allowed-p p rsx g u)
           :sync-dirty-rt ((ds) (if (= *present-write-back* 0) 0 (rsx-write-back-slot p rsx ds)))
           :levels-upload ((image code) (if (or (present-replay-texture-shadow-p g u)
                                                (rsx-depth-texture-format-p (gfx-ref g texture u format)))
                                            (rsx-texture-upload p rsx g u 1 image 0)
                                            (rsx-texture-upload p rsx g u 2 image code))))))))
  nil)

(defun rsx-vertex-element (g i v)
  (declare (type gfx g) (type u8 i) (type u32 v))
  (let ((f (gfx-ref g vertex-buffer i frequency)))
    (cond ((<= f 1) v) ((= (gfx-ref g vertex-buffer i modulo) 1) (mod v f)) (t (floor v f)))))

(defun rsx-arrays-advance-p (g used)
  "1 when each enabled vertex array of the attributes USED moves on by an element a vertex, none by its frequency
   divider: such a draw's arrays may start at its first vertex"
  (declare (type gfx g) (type u32 used))
  (dotimes (i 16 1)
    (when (and (logbitp i used) (= (gfx-ref g vertex-attribute i enable) 1) (> (gfx-ref g vertex-buffer i frequency) 1))
      (return-from rsx-arrays-advance-p 0))))

(defun rsx-upload-vertices (p rsx g i first-base last)
  (declare (type present p) (type rsx rsx) (type gfx g) (type u8 i) (type u32 first-base last))
  (let* ((code (gfx-ref g vertex-attribute i format)) (stride (gfx-ref g vertex-binding i stride))
         (raw-address (wrap 32 (gfx-ref g vertex-buffer i address)))
         (address (if (or (= stride 0) (= first-base 0)) raw-address (wrap 32 (+ raw-address (* stride first-base)))))
         (gbytes (rsx-format-bytes code)) (hbytes (present-replay-host-block-bytes code 3))
         (count (if (= stride 0) 1 (- (1+ last) first-base)))
         (freq (gfx-ref g vertex-buffer i frequency))
         (fmt (logior code (ash freq 8) (ash (gfx-ref g vertex-buffer i modulo) 31))))
    (declare (type u32 code stride raw-address address gbytes hbytes count freq fmt))
    (pair-upload-vertex-stream
      ((present-replay-pc) p code address count stride gbytes hbytes :freq freq :key-fmt fmt
       :run (rsx-runs rsx) :writes (wrap 32 (+ (rsx-transfers rsx) (rsx-blits rsx))) :cache-p t :v-var v :at-var at)
      :packed-form (present-replay-convert-be 3 code address at count gbytes hbytes)
      :element-form (present-replay-convert-be 3 code (wrap 32 (+ raw-address (* stride (rsx-vertex-element g i (+ first-base v)))))
                                               (+ at (* v hbytes)) 1 gbytes hbytes))))

(defun rsx-vertex-constant (p rsx i)
  (declare (type present p) (type rsx rsx) (type u8 i))
  (let* ((base (+ (ash #x1C00 -2) (* 4 i))) (regs (rsx-regs rsx))
         (w0 (aref regs base)) (w1 (aref regs (1+ base))) (w2 (aref regs (+ base 2))) (w3 (aref regs (+ base 3))))
    (if (and (= i 3) (= w0 0) (= w1 0) (= w2 0) (= w3 0))
        (present-replay-upload-const4 p #x3F800000 #x3F800000 #x3F800000 #x3F800000)
        (present-replay-upload-const4 p w0 w1 w2 w3))))

(defun rsx-vertex-input (p rsx pg first-base last)
  "the arrays and constants of the attributes that the program reads, uploaded -> 0, 1 when there was no room for them,
   2 when one has a format that nothing here has"
  (declare (type present p) (type rsx rsx) (type gfx pg) (type u32 first-base last))
  (let* ((g (rsx-gfx rsx)) (immediate (rsx-immediate-count rsx))
         (used (present-replay-stage-inputs 0 (rsh-vs-entry *rsx-shaders*))) (nbind 0))
    (declare (type u32 immediate used nbind))
    (present-reset-vertex-input pg)
    (dotimes (i 16)
      (when (logbitp i used)
        (let* ((code (gfx-ref g vertex-attribute i format))
               (on (and (= immediate 0) (= (gfx-ref g vertex-attribute i enable) 1) (/= code 0))))
          (when (and on (not (present-replay-vertex-format-ok-p code))) (return-from rsx-vertex-input 2))
          (let ((at (cond ((/= immediate 0) (present-replay-upload-imm4 (p (rsx-immediate rsx) immediate i)))
                          (on (rsx-upload-vertices p rsx g i first-base last))
                          (t (rsx-vertex-constant p rsx i)))))
            (when (= at #xFFFFFFFF) (return-from rsx-vertex-input 1))
            (present-replay-bind-vertex-attr pg i nbind code on (/= immediate 0) (gfx-ref g vertex-binding i stride) at)
            (setq nbind (1+ nbind))))))
    (setf (gfx-ref pg vertex-binding count) nbind)
    (present-replay-set-vb-count nbind)
    0))

;;; ---- batched ZPASS occlusion query reports ------------------------------------------------------

(defun rsx-zpass-resolve-pending (p)
  "Submit any open query buffer before waiting, including after a flip."
  (declare (type present p))
  (when (> *rsx-zpass-n* 0)
    (present-flush p)
    (present-gpu-wait)
    (dotimes (i *rsx-zpass-n*)
      (setf (aref *rsx-zpass-value* i) (present-query-mark-read (wrap 32 (aref *rsx-zpass-value* i)))))
    (rsx-zpass-publish)
    (present-query-marks-reset)
    (setq *rsx-zpass-slot-queries* 0))
  nil)

(defun rsx-zpass-pending-overlaps-addr-p (addr)
  "1 when any pending ZPASS report overlaps [ADDR, ADDR + 16), or ADDR = 0 with pending reports"
  (declare (type u32 addr))
  (when (= *rsx-zpass-n* 0) (return-from rsx-zpass-pending-overlaps-addr-p 0))
  (when (= addr 0) (return-from rsx-zpass-pending-overlaps-addr-p 1))
  (let ((a64 addr))
    (declare (type u64 a64))
    (dotimes (i *rsx-zpass-n* 0)
      (let ((ra (aref *rsx-zpass-addr* i)))
        (declare (type u64 ra))
        (when (and (< ra (+ a64 16)) (< a64 (+ ra 16)))
          (return 1))))))

(defun rsx-zpass-pending-overlaps-rect-p (addr stride row rows)
  "1 when any pending 16-byte ZPASS report overlaps the 2D transfer rect (ADDR, STRIDE, ROW, ROWS)"
  (declare (type u32 addr stride row rows))
  (when (or (= *rsx-zpass-n* 0) (= addr 0) (= row 0) (= rows 0))
    (return-from rsx-zpass-pending-overlaps-rect-p 0))
  (dotimes (i *rsx-zpass-n* 0)
    (when (> (present-rows-overlap (aref *rsx-zpass-addr* i) 16 16 1 addr stride row rows) 0)
      (return 1))))

(defun present:present-pair-reset ()
  "reset queued RSX ZPASS query state when the presenter opens or closes"
  (setq *rsx-zpass-n* 0 *rsx-zpass-slot-queries* 0 *rsx-zpass-no-mark-said* 0)
  nil)

(defun rsx-zpass-queue-report (p rsx)
  "queue a pending ZPASS report mark for RSX-REPORT-ADDR without stalling the GPU"
  (declare (type present p) (type rsx rsx))
  (when (>= *rsx-zpass-n* +rsx-zpass-cap+)
    (rsx-zpass-resolve-pending p))
  (let ((mark (present-query-mark)))
    (declare (type u32 mark))
    (when (= mark 0)
      ;; Drain a full pool before reusing its IDs. A stale host pool can also
      ;; outlive an RSX reset, in which case no guest reports refer to it.
      (if (> *rsx-zpass-n* 0)
          (rsx-zpass-resolve-pending p)
          (progn
            (when (> *rsx-zpass-slot-queries* 0)
              (present-flush p)
              (present-gpu-wait)
              (setq *rsx-zpass-slot-queries* 0))
            (present-query-marks-reset)))
      (setq mark (present-query-mark)))
    (if (/= mark 0)
        (rsx-zpass-enqueue rsx mark)
        ;; No mark support on this backend/device: notice once and leave *rsx-report-handled* 0
        ;; so NV4097_GET_REPORT writes its conservative fallback estimate.
        (when (= *rsx-zpass-no-mark-said* 0)
          (setq *rsx-zpass-no-mark-said* 1)
          (lib:say 0 "present: ZPASS occlusion query marks unavailable; falling back to conservative report estimates"))))
  nil)

;;; ---- draws, write-back, sync & flips ------------------------------------------------------------

(defun present-kept-wanted ()
  "vertices and indices stay in the upload space until their pages are written, where the host tells of it"
  (present-flat-watch-open))

(defun rsx-draw-try (p rsx last-try)
  "the state's draw -> 1 when the upload space has no room for what it reads, else 0. With LAST-TRY the draw is done all
   the same, without the texels that found none, or it is skipped"
  (declare (type present p) (type rsx rsx) (type u1 last-try))
  (present-frame p)
  (let* ((ps *rsx-shaders*) (g (rsx-gfx rsx)) (pg *present-gfx*)
         (zpass (if (/= (mreg NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE) 0) 1 0))
         (had-room 0) (from-first 0) (short 0)
         (guest (gfx-ref g primitive topology)) (topology (present-replay-topology guest))
         (listed (gfx-rewrite-indexed guest)) (indexed (= (gfx-ref g draw kind) (gfx-code draw-kind indexed)))
         (count (gfx-ref g draw count)) (first (gfx-ref g draw first))
         (vertex-offset (max 0 (gfx-ref g draw vertex-offset)))
         (first-base 0) (last 0) (indices 0) (index-count count))
    (declare (type u1 zpass had-room from-first short) (type u32 first-base last indices index-count))
    (when (= zpass 1)
      (when (and (= (present-query-room) 0) (> *rsx-zpass-slot-queries* 0))
        (present-flush p)
        (present-gpu-wait)
        (present-frame p)
        (setq *rsx-zpass-slot-queries* 0))
      (when (> (present-query-room) 0)
        (setq had-room 1)))
    (unless (or (= topology #xFF) (= count 0))
      (when (= (rsx-programs p rsx) 0) (present-skip p 0) (return-from rsx-draw-try 0))
      (setf (pr-want-read p) 0)
      (let ((full (pc-tex-full (present-replay-pc))))
        (declare (type u32 full))
        (rsx-prepare-textures p rsx (rsh-mask ps))
        (unless (= (pc-tex-full (present-replay-pc)) full)
          (when (= last-try 0) (return-from rsx-draw-try 1))
          (setq short 1))))
    (let ((pass-ok (if (or (= topology #xFF) (= count 0)
                           (<= (gfx-ref g viewport 0 width) 0.0) (= (gfx-ref g viewport 0 height) 0.0)
                           (= (gfx-ref g scissor 0 width) 0) (= (gfx-ref g scissor 0 height) 0))
                       0 (present-pass p g))))
      (setf (pr-want-read p) 0)
      (when (= pass-ok 0) (present-skip p 1) (return-from rsx-draw-try 0)))
    (setq from-first (if (= (rsx-immediate-count rsx) 0)
                         (rsx-arrays-advance-p g (present-replay-stage-inputs 0 (rsh-vs-entry ps)))
                         0))
    (when (and (not indexed) (= from-first 1)) (setq first-base first))
    (if (or indexed (= listed 1))
        (progn
          (multiple-value-bind (range at)
              (present-replay-upload-indices (p g guest (if indexed 1 0) count (- first first-base) k)
                (rsx-guest-index rsx k))
            (declare (type u64 range) (type u32 at))
            (when (= range #xFFFFFFFFFFFFFFFF)
              (when (= last-try 1) (present-skip p 2))
              (return-from rsx-draw-try 1))
            (let ((largest (ldb (byte 32 0) range)) (smallest (ldb (byte 32 32) range)))
              (declare (type u32 largest smallest))
              (setq indices at
                    last (+ first-base largest (if indexed vertex-offset 0))
                    index-count (gfx-rewrite-count guest count))
              ;; the arrays from the first vertex the indices name, which the draw's vertex offset takes off again
              (when (and indexed (= from-first 1) (<= smallest #x7FFFFFFF))
                (setq first-base (+ smallest vertex-offset))))))
        (setq last (+ first count -1)))
    (present-prepare-pipeline-gfx p pg g (rsh-vs ps) (rsh-fs ps))
    (let ((input (rsx-vertex-input p rsx pg first-base last)))
      (declare (type u32 input))
      (unless (= input 0)
        (when (or (= last-try 1) (= input 2)) (present-skip p 3))
        (return-from rsx-draw-try (if (= input 1) 1 0))))
    (setf (pr-zpass-count p) zpass)
    (let ((ok (present-replay-commit-draw p g pg topology indexed listed indices index-count count
                                          (if indexed 0 (- first first-base))
                                          (if indexed (the s32 (- vertex-offset first-base)) 0) (rsh-mask ps))))
      (declare (type u8 ok))
      (setf (pr-zpass-count p) 0)
      (when (= ok 0) (present-skip p 4) (return-from rsx-draw-try 0))
      (when (= had-room 1)
        (setq *rsx-zpass-slot-queries* (wrap 32 (+ *rsx-zpass-slot-queries* 1)))))
    short))

(defparameter *rsx-too-much* 0 "the frame + 1 in which a draw had no room even in the whole upload space")

(defun rsx-present-draw (p rsx)
  "the state's draw. PRESENT-FRAME leaves it a part of the upload space; one that reads more begins a frame of its own,
   which has the space alone"
  (declare (type present p) (type rsx rsx))
  (let ((frame (wrap 32 (+ (pr-frames p) 1))))
    (declare (type u32 frame))
    (when (= (rsx-draw-try p rsx (if (= *rsx-too-much* frame) 1 0)) 1)
      (unless (= *rsx-too-much* frame)
        (present-flush p)
        (when (= (rsx-draw-try p rsx 1) 1) (setq *rsx-too-much* frame)))))
  nil)

(defun rsx-surface-offset (rsx i)
  "the offset in main memory of the state's colour surface I, or of depth and stencil (4); 80000000h: the RSX's own"
  (declare (type rsx rsx) (type u8 i))
  (let ((location (if (= i 4) (mreg NV4097_SET_CONTEXT_DMA_ZETA) (rsx-surface-reg rsx 2 i))))
    (declare (type u32 location))
    (if (or (= location 1) (= location #xFEED0001))
        (if (= i 4) (mreg NV4097_SET_SURFACE_ZETA_OFFSET) (rsx-surface-reg rsx 1 i))
        #x80000000)))

(defun rsx-target-tile (p rsx slot)
  "the tile region + 1 that target SLOT - 1 lies in, 0 for none: by the RSX's offset of the surface that it was last
   drawn as (PR-TARGET-OFFSET, + 1), and not by its address (src/isa/rsx/tile.lisp)"
  (declare (type present p) (type rsx rsx) (type u32 slot))
  (let ((said (aref (pr-target-offset p) (1- slot))))
    (declare (type u32 said))
    (if (= said 0) 0 (rsx-tile-at rsx (1- said)))))

(defun rsx-surface-span (rsx tile address bytes)
  "the memory that the BYTES of a surface at ADDRESS in region TILE - 1, as the RSX counts them, lie in: its address |
   its bytes << 32"
  (declare (type rsx rsx) (type u64 address) (type u32 tile bytes))
  (let ((ea (wrap 32 address)))
    (declare (type u32 ea))
    (if (= tile 0) (logior ea (ash bytes 32)) (rsx-tile-span rsx tile ea bytes))))

(defun rsx-target-span (p rsx slot)
  "the same for target SLOT - 1"
  (declare (type present p) (type rsx rsx) (type u32 slot))
  (let ((i (1- slot)))
    (declare (type u32 i))
    (rsx-surface-span rsx (rsx-target-tile p rsx slot) (aref (pr-target-address p) i)
                      (* (aref (pr-target-height p) i)
                         (max (aref (pr-target-pitch p) i)
                              (* (aref (pr-target-width p) i) (rsx-format-bytes (aref (pr-target-format p) i))))))))

(defun rsx-target-drawn (p rsx i address w h code pitch)
  "the state's surface I (RSX-SURFACE-OFFSET), a target at ADDRESS, was drawn into -> its slot + 1, 0 for none"
  (declare (type present p) (type rsx rsx) (type u8 i) (type u64 address) (type u32 w h code pitch))
  (let ((slot (present-target-drawn p address w h code pitch)))
    (declare (type u32 slot))
    (unless (= slot 0) (setf (aref (pr-target-offset p) (1- slot)) (wrap 32 (+ (rsx-surface-offset rsx i) 1))))
    slot))

(defun rsx-note-targets (p rsx clear)
  "the RSX wrote the state's surfaces (a CLEAR's own, else those the draw's masks let it write): from now on
   they are newer than the memory under them. Nothing to add when the last to be noted were the same, in the
   same run of the FIFO, with no transfer between"
  (declare (type present p) (type rsx rsx) (type u1 clear))
  (let* ((g (rsx-gfx rsx)) (ps *rsx-shaders*) (format (mreg NV4097_SET_SURFACE_FORMAT))
         (swizzled (= (ldb (byte 4 8) format) 2)) (aspects (gfx-ref g clear aspects))
         (w (gfx-pass-right g)) (h (gfx-pass-bottom g)) (z (gfx-ref g depth-attachment address))
         (writes 0) (key +gfx-fnv-offset+))     ; WRITES: bit i colour surface i, bit 4 depth and stencil
    (declare (type u32 format aspects w h writes) (type u64 z key))
    (if (= clear 1)
        (setq writes (logior (if (logbitp 0 aspects) (ash 1 (logand (gfx-ref g clear attachment) 3)) 0)
                             (if (= (logand aspects 6) 0) 0 16)))
        (progn
          (dotimes (i (min 4 (gfx-ref g color-target count)))
            (unless (= (gfx-ref g blend i write-mask) 0) (setq writes (logior writes (ash 1 i)))))
          (when (or (= (gfx-ref g stencil test) 1) (and (= (gfx-ref g depth test) 1) (= (gfx-ref g depth write) 1)))
            (setq writes (logior writes 16)))))
    ;; a depth surface on a colour surface's memory is none in the pass (PRESENT-DEPTH-ALIASED-P)
    (dotimes (i (min 4 (gfx-ref g color-target count)))
      (when (= (gfx-ref g attachment i address) z) (setq writes (logand writes 15))))
    (setq key (gfx-mix key (logior (rsx-runs rsx) (ash w 32) (ash h 48)))
          key (gfx-mix key (logior (wrap 32 (+ (rsx-transfers rsx) (rsx-blits rsx) (present-replay-overwritten)))
                                   (ash z 32)))
          key (gfx-mix key (logior format (ash writes 32))))
    (dotimes (i 4)
      ;; the same address may be another offset's: they differ by whole MiB
      (setq key (gfx-mix key (logior (gfx-ref g attachment i address) (ash (gfx-ref g attachment i pitch) 32)
                                     (ash (ash (rsx-surface-offset rsx i) -20) 49)))))
    (when (= key (rsh-noted ps)) (return-from rsx-note-targets nil))
    (setf (rsh-noted ps) key)
    (dotimes (i 4)
      (when (logbitp i writes)
        (let ((address (gfx-ref g attachment i address)) (code (gfx-ref g color-target i format))
              (pitch (if swizzled 0 (gfx-ref g attachment i pitch))))
          (declare (type u64 address) (type u32 code pitch))
          (let ((slot (rsx-target-drawn p rsx i address w h code pitch)))
            (declare (type u32 slot))
            (unless (= slot 0)
              (let ((span (rsx-target-span p rsx slot)))
                (declare (type u64 span))
                (rsx-shared-note (ldb (byte 32 0) span) (ldb (byte 32 32) span)))))
          (setf (rsh-owed ps) 1)
          (present-replay-mark-target p address pitch (* w (rsx-format-bytes code)) h))))
    (when (logbitp 4 writes)
      (let ((code (gfx-ref g depth-target format)) (pitch (if swizzled 0 (gfx-ref g depth-attachment pitch))))
        (declare (type u32 code pitch))
        (rsx-target-drawn p rsx 4 z w h code pitch)
        (present-replay-mark-target p z pitch (* w (rsx-format-bytes code)) h))))
  nil)

(defun rsx-display-target (p rsx)
  "slot + 1 of the target at the display buffer, 0 when there is none or its memory was written since"
  (declare (type present p) (type rsx rsx))
  (let* ((b (ldb (byte 3 0) (rsx-flip-buffer rsx)))
         (address (wrap 32 (+ (rsx-local-base rsx) (aref (rsx-display-offset rsx) b)))))
    (declare (type u32 b address))
    (rsx-take-slot-lines p rsx (present-color-target-at p address))
    (if (= (present-replay-target-current-p address) 0) 0 (present-color-target-at p address))))

(defun rsx-cpu-display-image (p rsx)
  (declare (type present p) (type rsx rsx))
  (let* ((b (ldb (byte 3 0) (rsx-flip-buffer rsx))) (g *present-display-gfx*)
         (w (aref (rsx-display-width rsx) b)) (h (aref (rsx-display-height rsx) b)))
    (when (or (= w 0) (= h 0) (>= b (max 1 (rsx-display-count rsx)))) (return-from rsx-cpu-display-image 0))
    (setf (gfx-ref g texture 0 enable) 1 (gfx-ref g texture 0 kind) (gfx-code texture-kind d2)
          (gfx-ref g texture 0 format) (rsx-color-format-code 8)
          (gfx-ref g texture 0 address) (wrap 32 (+ (rsx-local-base rsx) (aref (rsx-display-offset rsx) b)))
          (gfx-ref g texture 0 layout) (gfx-code texture-layout linear) (gfx-ref g texture 0 pitch) (aref (rsx-display-pitch rsx) b)
          (gfx-ref g texture 0 width) w (gfx-ref g texture 0 height) h (gfx-ref g texture 0 depth) 1
          (gfx-ref g texture 0 levels) 1 (gfx-ref g texture 0 border) 0)
    ;; the flip hashed the buffer (RSX-DISPLAY-CHECK), but for one the RSX or a copy wrote
    (setf (rsh-picture *rsx-shaders*)
          (if (logbitp b (rsx-display-hashed rsx))
              (aref (rsx-display-hash rsx) b)
              (rsx-picture-hash (wrap 32 (gfx-ref g texture 0 address))
                                (wrap 32 (* h (max (aref (rsx-display-pitch rsx) b) (* w 4)))))))
    (let ((entry (present-texture-image p rsx g 0 2)))
      (if (= entry 0) 0 (present-replay-tex-image (1- entry))))))

;;; ---- what the SPUs write into a target's memory (src/isa/rsx/shared.lisp) ----

(defun rsx-give-rect (p rsx addr stride row rows partial-only &optional (skip-image 0))
  "each target whose rows, not all of them in memory yet, meet the ROWS rows of ROW bytes, STRIDE apart from ADDR on,
   goes to memory; with PARTIAL-ONLY 1 not when they cover it whole; SKIP-IMAGE (when non-zero) is not written back"
  (declare (type present p) (type rsx rsx) (type u32 addr stride row rows skip-image) (type u8 partial-only))
  (dotimes (i (pr-target-count p))
    (let ((base (aref (pr-target-address p) i)))
      (declare (type u64 base))
      (when (and (/= base 0) (/= (aref (pr-target-new p) i) 0)
                 (or (= skip-image 0) (/= (aref (pr-target-image p) i) skip-image)))
        (let* ((s-row (* (aref (pr-target-width p) i) (rsx-format-bytes (aref (pr-target-format p) i))))
               (ov (present-rows-overlap base (aref (pr-target-pitch p) i) s-row (aref (pr-target-height p) i)
                                         addr stride row rows)))
          (declare (type u32 s-row) (type u8 ov))
          (when (if (= partial-only 1) (= ov 1) (> ov 0)) (rsx-write-back-slot p rsx (1+ i)))))))
  nil)

(defun rsx-take-lines (p rsx slot tile address w h code pitch keep)
  "the lines that the SPUs have written into the memory of the colour surface at ADDRESS (W x H texels of CODE, its rows
   PITCH bytes apart, 0: packed, in tile region TILE - 1) go into its image, or with KEEP 0, when all of it is about to
   be cleared, nowhere. SLOT is its target; 0: the one that is about to be drawn to, which is the newest of all from
   then on. When a dirty target of another format/shape is already resident at ADDRESS, the new image is initialized on
   the GPU directly from the old image's bytes and SPU-written lines are overlaid on top without writing the old image
   back to guest memory"
  (declare (type present p) (type rsx rsx) (type u64 address) (type u32 slot tile w h code pitch) (type u1 keep))
  (let* ((bytes (rsx-format-bytes code)) (row (* w bytes)) (apart (max row pitch)) (base (wrap 32 address))
         (all (if (and (= slot 0) (= keep 1) (/= pitch 0) (/= *present-write-back* 0)
                       (= (present-target-find p address w h code) 0))
                  1 0)))
    (declare (type u32 bytes row apart base) (type u1 all))
    (when (or (= base 0) (= row 0) (= h 0)
              (and (= (rsx-shared-new-p (gfx-mix (logior address (ash (wrap 32 (* h apart)) 32))
                                                 (logior code (ash w 32))))
                      0)
                   (= all 0)))
      (return-from rsx-take-lines nil))
    (let ((image 0) (recast-w 0) (recast-h 0))
      (declare (type u32 image recast-w recast-h))
      (when (and (= all 1) (= slot 0) (= keep 1))
        (multiple-value-bind (img rw rh)
            (present-replay-target-recast p address w h code pitch (= tile 0))
          (declare (type u32 img rw rh))
          (setq image img recast-w rw recast-h rh)
          (when (> recast-w 0)
            (setf (rsh-owed *rsx-shaders*) 1))))
      (when (and (= all 1) (or (< recast-w w) (< recast-h h)))
        (rsx-give-rect p rsx base apart row h 0 image))
      (let* ((span (rsx-surface-span rsx tile address (* h apart)))
             (from-ea (ldb (byte 32 0) span)) (span-bytes (ldb (byte 32 32) span))
             (start (host-dev-now-ns)) (n (rsx-shared-take from-ea span-bytes))
             (corner (rsx-tile-corner rsx tile base row apart h)))
        (declare (type u64 span start corner) (type u32 from-ea span-bytes n))
        (when (and (= n 0) (= all 0)) (return-from rsx-take-lines nil))
        (when (and (= keep 1) (= image 0))
          (setq image (if (= slot 0) (present-replay-target p address w h code) (aref (pr-target-image p) (1- slot)))))
        (let* ((recast-x (* recast-w bytes))
               (spu-any (if (and (= all 1) (> recast-w 0) (= keep 1))
                            (rsx-shared-spu-written-p from-ea span-bytes)
                            0))
               (uncov (if (= all 1) (- (* w h) (* recast-w recast-h)) 0))
               (need (cond ((= keep 0) 0)
                           ((= spu-any 1) (* w h))
                           (t (min (* w h) (+ uncov (floor (* n 128) bytes)))))))
          (declare (type u32 recast-x uncov need) (type u1 spu-any))
          (when (and (= keep 1)
                     (or (= image 0)
                         (and (> need 0) (= (present-replay-patch-begin p image code bytes need) 0))))
            (rsx-shared-return from-ea span-bytes n)
            (setq *rsx-lines-refused* (wrap 32 (+ *rsx-lines-refused* (if (= all 1) (floor (* h row) 128) n))))
            (return-from rsx-take-lines nil))
          (when (or (> need 0) (> n 0))
            (dotimes (y h)
              (let ((ea (wrap 32 (+ base (* y apart)))) (x 0) (from row) ; FROM: where the patch began, ROW when none has
                    (in-row (wrap 32 (+ (ldb (byte 32 0) corner) y))) (first 0))
                (declare (type u32 ea x from in-row first))
                (loop while (< x row)
                      do (let* ((at (wrap 32 (+ ea x))) (in-tile (wrap 32 (+ (ldb (byte 32 32) corner) x)))
                                (place (cond ((= corner #xFFFFFFFFFFFFFFFF) (rsx-tile-ea rsx tile at))
                                             (t (when (or (= x 0) (= (logand in-tile 255) 0))
                                                  (setq first (rsx-tile-first rsx tile in-row in-tile)))
                                                (rsx-tile-in first in-row in-tile))))
                                (lim (if (and (< y recast-h) (< x recast-x)) (- recast-x x) (- row x)))
                                (k (rsx-tile-run tile at (if (and (= n 0) (= spu-any 0))
                                                             lim
                                                             (min lim (- 128 (logand place 127))))))
                                (taken (rsx-shared-taken-p place))
                                (want (if (and (= keep 1)
                                               (or (= taken 1)
                                                   (and (= spu-any 1) (= (rsx-shared-line-spu-written-p place) 1))
                                                   (and (= all 1) (or (>= y recast-h) (>= x recast-x)))))
                                          1 0)))
                           (declare (type u32 at in-tile place lim k) (type u1 taken want))
                           (if (= want 1)
                               (progn (when (= from row) (setq from x))
                                      (present-replay-patch-texels place (floor k bytes)))
                               (unless (= from row)
                                 (present-replay-patch-row (floor from bytes) y (floor (- x from) bytes))
                                 (setq from row)))
                           (setq x (+ x k))))
                (unless (= from row) (present-replay-patch-row (floor from bytes) y (floor (- row from) bytes))))))
          (rsx-shared-return from-ea span-bytes n)
          (when (= keep 1)
            (setq *rsx-lines-taken* (wrap 32 (+ *rsx-lines-taken* *shared-used*))
                  *rsx-begun* (wrap 32 (+ *rsx-begun* (if (and (= all 1) (= recast-w 0)) 1 0)))
                  *rsx-recast* (wrap 32 (+ *rsx-recast* (if (> recast-w 0) 1 0))))
            (when (> need 0)
              (present-replay-patch-flush)
              (unless (= slot 0) (present-target-touch p (1- slot))))
            (present-replay-mark-target p address 0 0 0)
            (setf (rsh-noted *rsx-shaders*) 0)
            (setq *rsx-take-ns* (wrap 64 (+ *rsx-take-ns* (- (host-dev-now-ns) start)))))))))
  nil)

(defun rsx-color-code-p (code)
  "1 when CODE is a colour surface's format (src/isa/rsx/format.lisp)"
  (declare (type u32 code))
  (if (= (ash code -8) #x120) 1 0))

(defun rsx-take-slot-lines (p rsx slot)
  "the same for target SLOT, which is about to be read. When memory has all that the RSX drew into it, memory is what is
   read, and the lines stay for the next draw into it"
  (declare (type present p) (type rsx rsx) (type u32 slot))
  (when (= slot 0) (return-from rsx-take-slot-lines nil))
  (let ((i (1- slot)))
    (declare (type u32 i))
    (when (= (rsx-color-code-p (aref (pr-target-format p) i)) 1)
      (let ((address (aref (pr-target-address p) i)) (w (aref (pr-target-width p) i)) (h (aref (pr-target-height p) i))
            (code (aref (pr-target-format p) i)) (pitch (aref (pr-target-pitch p) i)))
        (declare (type u64 address) (type u32 w h code pitch))
        (if (/= (aref (pr-target-new p) i) 0)
            (rsx-take-lines p rsx slot (rsx-target-tile p rsx slot) address w h code pitch 1)
            (let ((span (rsx-target-span p rsx slot)))
              (declare (type u64 span))
              (when (= (rsx-shared-wrote-p (ldb (byte 32 0) span) (ldb (byte 32 32) span)) 1)
                (present-replay-forget-mark address)))))))
  nil)

(defun rsx-take-surfaces (p rsx clear)
  "before a draw, or a CLEAR, into the state's colour surfaces: what the SPUs wrote there is under it. A surface that is
   not drawn into has time until it is"
  (declare (type present p) (type rsx rsx) (type u1 clear))
  (let* ((g (rsx-gfx rsx)) (w (gfx-pass-right g)) (h (gfx-pass-bottom g))
         (swizzled (= (ldb (byte 4 8) (mreg NV4097_SET_SURFACE_FORMAT)) 2))
         (whole (if (and (= clear 1) (= (gfx-ref g clear x) 0) (= (gfx-ref g clear y) 0)
                         (>= (gfx-ref g clear width) w) (>= (gfx-ref g clear height) h)
                         (logbitp 0 (gfx-ref g clear aspects)) (= (gfx-ref g clear write-mask) #xF))
                    1 0)))
    (declare (type u32 w h) (type u1 whole))
    (dotimes (i (min 4 (gfx-ref g color-target count)))
      (unless (or (= (gfx-ref g color-target i format) 0)
                  (if (= clear 1)
                      (or (not (logbitp 0 (gfx-ref g clear aspects))) (/= i (logand (gfx-ref g clear attachment) 3)))
                      (= (gfx-ref g blend i write-mask) 0)))
        (rsx-take-lines p rsx 0 (rsx-tile-at rsx (rsx-surface-offset rsx i)) (gfx-ref g attachment i address) w h
                        (gfx-ref g color-target i format)
                        (if swizzled 0 (gfx-ref g attachment i pitch))
                        (logxor whole 1)))))
  nil)

(defun rsx-write-back-units (p rsx slot tile corner row rows from)
  "the ROWS rows of ROW bytes of target SLOT, at FROM in the write-back buffer, into region TILE - 1, where they begin
   at CORNER (RSX-TILE-CORNER), one tile after another"
  (declare (type present p) (type rsx rsx) (type u32 slot tile row rows from) (type u64 corner))
  (let* ((top (ldb (byte 32 0) corner)) (left (ldb (byte 32 32) corner))
         (end (+ top rows)) (right (+ left row)) (y top))
    (declare (type u32 top left end right y))
    (loop while (< y end)
          do (let ((n (min (- end y) (- 64 (logand y 63)))) (x left))
               (declare (type u32 n x))
               (loop while (< x right)
                     do (let ((k (min (- right x) (- 256 (logand x 255)))))
                          (declare (type u32 k))
                          (present-writeback-units
                           p slot (+ from (* (- y top) row) (- x left)) row (rsx-tile-first rsx tile y x)
                           *rsx-tile-units* (logand x 255) (+ (logand x 255) k) (logand y 63) (+ (logand y 63) n))
                          (setq x (+ x k))))
               (setq y (+ y n)))))
  nil)

(defun rsx-write-back-tiles (p rsx slot tile from)
  "the rows of colour target SLOT, at FROM in the write-back buffer, into the tile region TILE - 1 that it lies in, each
   piece of a row where the region has it"
  (declare (type present p) (type rsx rsx) (type u32 slot tile from))
  (let* ((i (1- slot)) (row (* (aref (pr-target-width p) i) (rsx-format-bytes (aref (pr-target-format p) i))))
         (pitch (max row (aref (pr-target-pitch p) i))) (at from) (start (host-dev-now-ns))
         (corner (rsx-tile-corner rsx tile (wrap 32 (aref (pr-target-address p) i)) row pitch
                                  (aref (pr-target-height p) i))))
    (declare (type u32 i row pitch at) (type u64 start corner))
    (if (/= corner #xFFFFFFFFFFFFFFFF)
        (rsx-write-back-units p rsx slot tile corner row (aref (pr-target-height p) i) from)
        (dotimes (y (aref (pr-target-height p) i)) ; in rows of another length than the region's, or past its end
          (let ((ea (wrap 32 (+ (aref (pr-target-address p) i) (* y pitch)))) (left row))
            (declare (type u32 ea left))
            (loop while (> left 0)
                  do (let ((n (rsx-tile-run tile ea left)))
                       (declare (type u32 n))
                       (present-writeback-piece p slot at n (rsx-tile-ea rsx tile ea))
                       (setq ea (wrap 32 (+ ea n)) at (+ at n) left (- left n)))))))
    (setq *rsx-tile-ns* (wrap 64 (+ *rsx-tile-ns* (- (host-dev-now-ns) start)))))
  nil)

;; two targets may lie over each other in memory, where the one that was drawn last is what the memory holds. So an
;; older one goes there first, and what a write-back stores is nobody else's: a newer one over it is still the newer
(defmacro define-rsx-over ()
  (let ((n (macroexpand-1 '(present-targets))) (images (macroexpand-1 '(present-max-images)))
        (textures (macroexpand-1 '(pair-textures))))
    ;; the RSX has no number of surfaces. So the table holds as many as there are images for, beside the pair cache's
    ;; TEXTURES (src/core/gfx/pairtab.lisp): the largest power of two (a test without a build has fewer)
    (unless (or (null (core:find-model 'core::build nil)) (= n (ash 1 (- (integer-length (- images 1 textures)) 1))))
      (error "XSPE_MACHINE_RT_TARGETS is ~D, and ~D images beside ~D textures leave room for ~D targets"
             n (1- images) textures (ash 1 (- (integer-length (- images 1 textures)) 1))))
    `(progn
       (declaim (type (simple-array u8 (,n)) *rsx-over*))
       (defvar *rsx-over* (make-array ,n :element-type 'u8 :initial-element 0)
         "1: a target that keeps the memory it was drawn over (its mark) while the one in hand goes there: a newer one
          that lies over it, or one beside it in its tile region")
       ;; the targets whose rows are on their way to the write-back buffer, and where each has its own there
       (declaim (type (simple-array u32 (,n)) *rsx-asked* *rsx-asked-at*) (type u32 *rsx-asked-n* *rsx-asked-end*))
       (defvar *rsx-asked* (make-array ,n :element-type 'u32 :initial-element 0) "their slots")
       (defvar *rsx-asked-at* (make-array ,n :element-type 'u32 :initial-element 0))
       (defvar *rsx-asked-n* 0)
       (defvar *rsx-asked-end* 0 "the first free byte behind them"))))
(define-rsx-over)

(defun rsx-target-meets (p k address pitch row rows)
  "PRESENT-ROWS-OVERLAP of target K's rows, as the RSX counts them, and ROWS rows of ROW bytes at ADDRESS, PITCH apart"
  (declare (type present p) (type u64 address) (type u32 k pitch row rows))
  (present-rows-overlap address pitch row rows
                        (aref (pr-target-address p) k) (aref (pr-target-pitch p) k)
                        (* (aref (pr-target-width p) k) (rsx-format-bytes (aref (pr-target-format p) k)))
                        (aref (pr-target-height p) k)))

(defun rsx-targets-meet (p i k)
  "the same of the rows of the targets I and K"
  (declare (type present p) (type u32 i k))
  (rsx-target-meets p k (aref (pr-target-address p) i) (aref (pr-target-pitch p) i)
                    (* (aref (pr-target-width p) i) (rsx-format-bytes (aref (pr-target-format p) i)))
                    (aref (pr-target-height p) i)))

(defun rsx-target-order (p i k)
  "how target K, which memory has not got, stands to target I: 0 they do not meet in memory, 1 it is older, 2 newer"
  (declare (type present p) (type u32 i k))
  (if (or (= i k) (= (aref (pr-target-address p) k) 0) (= (aref (pr-target-new p) k) 0) (= (rsx-targets-meet p i k) 0))
      0
      (if (> (wrap 32 (- (pr-target-stamp p) (aref (pr-target-use p) k)))
             (wrap 32 (- (pr-target-stamp p) (aref (pr-target-use p) i))))
          1
          2)))

(defun rsx-target-beside-p (p i k span)
  "1 when none of target K's rows is target I's, but I's bytes lie among K's rows as the RSX counts them, which is where
   K's mark looks (PRESENT-REPLAY-MEMORY-MARK): two surfaces of one tile region share a row of tiles or the 64 KiB that
   four tiles make. SPAN: the memory that I's tiles are in (RSX-TILE-SPAN)"
  (declare (type present p) (type u32 i k) (type u64 span))
  (let ((bytes (ldb (byte 32 32) span)))
    (declare (type u32 bytes))
    (if (or (= i k) (= (aref (pr-target-address p) k) 0) (/= (rsx-targets-meet p i k) 0)
            (= (rsx-target-meets p k (ldb (byte 32 0) span) bytes bytes 1) 0))
        0
        1)))

(defun rsx-write-back-filtered (p rsx slot tile from)
  "the rows of colour target SLOT - 1, at FROM in the write-back buffer, into guest memory while skipping any 128-byte
   guest line whose SPU-written bit (bit 1 of *SHARED-DRAWN*) is set at the moment of writing"
  (declare (type present p) (type rsx rsx) (type u32 slot tile from))
  (let* ((i (1- slot))
         (bytes (rsx-format-bytes (aref (pr-target-format p) i)))
         (row (* (aref (pr-target-width p) i) bytes))
         (pitch (max row (aref (pr-target-pitch p) i)))
         (h (aref (pr-target-height p) i))
         (base (wrap 32 (aref (pr-target-address p) i)))
         (corner (rsx-tile-corner rsx tile base row pitch h)))
    (declare (type u32 i bytes row pitch h base) (type u64 corner))
    (order-accesses :ll)
    (dotimes (y h)
      (let ((ea (wrap 32 (+ base (* y pitch))))
            (row-at (+ from (* y row)))
            (in-row (wrap 32 (+ (ldb (byte 32 0) corner) y)))
            (first 0)
            (x 0))
        (declare (type u32 ea row-at in-row first x))
        (if (= tile 0)
            ;; Linear: coalesce contiguous non-SPU-written runs across 128-byte lines within the row
            (let ((run-x 0) (run-n 0))
              (declare (type u32 run-x run-n))
              (loop while (< x row)
                    do (let* ((at (wrap 32 (+ ea x)))
                              (k (min (- row x) (- 128 (logand at 127)))))
                         (declare (type u32 at k))
                         (if (= (rsx-shared-line-spu-written-p at) 0)
                             (progn
                               (when (= run-n 0) (setq run-x x))
                               (setq run-n (+ run-n k)))
                             (when (> run-n 0)
                               (present-writeback-piece p slot (+ row-at run-x) run-n (wrap 32 (+ ea run-x)))
                               (setq run-n 0)))
                         (setq x (+ x k))))
              (when (> run-n 0)
                (present-writeback-piece p slot (+ row-at run-x) run-n (wrap 32 (+ ea run-x)))))
            ;; Tiled: step by tile-run clipped to 128-byte guest line boundaries
            (loop while (< x row)
                  do (let* ((at (wrap 32 (+ ea x)))
                            (in-tile (wrap 32 (+ (ldb (byte 32 32) corner) x)))
                            (place (cond ((= corner #xFFFFFFFFFFFFFFFF) (rsx-tile-ea rsx tile at))
                                         (t (when (or (= x 0) (= (logand in-tile 255) 0))
                                              (setq first (rsx-tile-first rsx tile in-row in-tile)))
                                            (rsx-tile-in first in-row in-tile))))
                            (k (rsx-tile-run tile at (min (- row x) (- 128 (logand place 127))))))
                       (declare (type u32 at in-tile place k))
                       (when (= (rsx-shared-line-spu-written-p place) 0)
                         (present-writeback-piece p slot (+ row-at x) k place))
                       (setq x (+ x k)))))))
    nil))

(defun rsx-write-back-put (p rsx slot from)
  "the target SLOT - 1, whose rows are at FROM in the write-back buffer, into guest memory, its rows as far apart as the
   surface's that drew it; any 128-byte line that an SPU has written since the last RSX draw is skipped so write-back
   never overwrites SPU writes"
  (declare (type present p) (type rsx rsx) (type u32 slot from))
  (let ((tile (rsx-target-tile p rsx slot)) (span (rsx-target-span p rsx slot)))
    (declare (type u32 tile) (type u64 span))
    (dotimes (k (pr-target-count p))
      (setf (aref *rsx-over* k)
            (if (or (= (rsx-target-order p (1- slot) k) 2)
                    (and (/= tile 0) (= (rsx-target-beside-p p (1- slot) k span) 1)))
                (present-replay-target-current-p (aref (pr-target-address p) k))
                0)))
    (let* ((i (1- slot)) (bytes (rsx-format-bytes (aref (pr-target-format p) i))) (pitch (aref (pr-target-pitch p) i))
           (extent (* (aref (pr-target-height p) i) (max pitch (* (aref (pr-target-width p) i) bytes)))))
      (declare (type u32 i bytes pitch extent))
      (cond ((and (= (rsx-color-code-p (aref (pr-target-format p) i)) 1)
                  (= (rsx-shared-spu-written-p (ldb (byte 32 0) span) (ldb (byte 32 32) span)) 1))
             (rsx-write-back-filtered p rsx slot tile from))
            ((= tile 0)
             (present-writeback-put p slot bytes pitch from))
            (t
             (rsx-write-back-tiles p rsx slot tile from)))
      (setq *rsx-gives* (wrap 32 (+ *rsx-gives* 1)) *rsx-give-bytes* (wrap 64 (+ *rsx-give-bytes* extent)))
      (rsx-display-wrote rsx (wrap 32 (aref (pr-target-address p) i)) extent)
      (present-replay-mark-target p (aref (pr-target-address p) i) 0 0 0)
      (dotimes (k (pr-target-count p))
        (when (= (aref *rsx-over* k) 1) (present-replay-mark-target p (aref (pr-target-address p) k) 0 0 0)))
      (setf (aref (pr-target-new p) i) 0
            (rsh-noted *rsx-shaders*) 0)))      ; the next draw into it says so again, in the same run too
  nil)

(defun rsx-write-back-settle (p rsx)
  "wait, once, for the rows of all targets that were asked for, and put each where it belongs"
  (declare (type present p) (type rsx rsx))
  (unless (= *rsx-asked-n* 0)
    (let ((start (host-dev-now-ns)))
      (declare (type u64 start))
      (present-read-flush-wait p)
      (setq *rsx-give-waits* (wrap 32 (+ *rsx-give-waits* 1)))
      (dotimes (k *rsx-asked-n*) (rsx-write-back-put p rsx (aref *rsx-asked* k) (aref *rsx-asked-at* k)))
      (setq *rsx-asked-n* 0 *rsx-asked-end* 0
            *rsx-give-ns* (wrap 64 (+ *rsx-give-ns* (- (host-dev-now-ns) start))))))
  nil)

(defun rsx-write-back-ask (p rsx slot)
  "ask for the rows of target SLOT - 1, which memory has not got, for RSX-WRITE-BACK-SETTLE to put them there -> 1; 0
   when they are there already, cannot be, or the memory was written since they were drawn. One that meets another
   target in memory, which that has not got either, goes after the older of them, with nothing else on its way"
  (declare (type present p) (type rsx rsx) (type u32 slot))
  (rsx-take-slot-lines p rsx slot)
  (when (or (= (aref (pr-target-new p) (1- slot)) 0)
            (= (present-replay-target-current-p (aref (pr-target-address p) (1- slot))) 0))
    (return-from rsx-write-back-ask 0))
  (let ((meets 0) (bytes (rsx-format-bytes (aref (pr-target-format p) (1- slot)))) (n 0))
    (declare (type u1 meets) (type u32 bytes n))
    (dotimes (k (pr-target-count p))
      (unless (= (rsx-target-order p (1- slot) k) 0) (setq meets 1)))
    (when (= meets 1)
      (rsx-write-back-settle p rsx)
      (dotimes (k (pr-target-count p))
        (when (= (rsx-target-order p (1- slot) k) 1) (rsx-write-back-slot p rsx (1+ k)))))
    (setq n (present-writeback-ask p slot bytes *rsx-asked-end*))
    (when (and (= n 0) (/= *rsx-asked-n* 0)) ; no room behind the others
      (rsx-write-back-settle p rsx)
      (setq n (present-writeback-ask p slot bytes 0)))
    (when (= n 0) (return-from rsx-write-back-ask 0))
    (setf (aref *rsx-asked* *rsx-asked-n*) slot (aref *rsx-asked-at* *rsx-asked-n*) *rsx-asked-end*)
    (setq *rsx-asked-n* (+ *rsx-asked-n* 1)
          *rsx-asked-end* (logand (+ *rsx-asked-end* n +gfx-writeback-align+ -1) (- +gfx-writeback-align+)))
    (when (= meets 1) (rsx-write-back-settle p rsx)))
  1)

(defun rsx-write-back-slot (p rsx slot)
  "the target SLOT - 1 into guest memory, after each older one that it lies over -> 1, or 0 (RSX-WRITE-BACK-ASK)"
  (declare (type present p) (type rsx rsx) (type u32 slot))
  (let ((asked (rsx-write-back-ask p rsx slot)))
    (rsx-write-back-settle p rsx)
    asked))

(defun rsx-sync-rect (p rsx partial-only)
  "write back every dirty target whose rows overlap the transfer rect in RSX; PARTIAL-ONLY 1 skips whole overwrites"
  (declare (type present p) (type rsx rsx) (type u8 partial-only))
  (let ((addr (rsx-sync-addr rsx)) (stride (rsx-sync-stride rsx))
        (row (rsx-sync-row rsx)) (rows (rsx-sync-rows rsx)))
    (declare (type u32 addr stride row rows))
    (when (= (rsx-zpass-pending-overlaps-rect-p addr stride row rows) 1)
      (rsx-zpass-resolve-pending p))
    (when (or (= *present-write-back* 0) (= addr 0) (= row 0) (= rows 0))
      (return-from rsx-sync-rect nil))
    (rsx-give-rect p rsx addr stride row rows partial-only))
  nil)

(defun rsx-target-bytes (p i)
  "the memory that target I takes from its first row to its last"
  (declare (type present p) (type u32 i))
  (* (aref (pr-target-height p) i)
     (max (aref (pr-target-pitch p) i) (* (aref (pr-target-width p) i) (rsx-format-bytes (aref (pr-target-format p) i))))))

(defun rsx-put-out (p rsx i)
  "target I goes to memory, as far as that has not got it, and gives its image back"
  (declare (type present p) (type rsx rsx) (type u32 i))
  (let ((address (aref (pr-target-address p) i)))
    (declare (type u64 address))
    (unless (= *present-write-back* 0) (rsx-write-back-slot p rsx (1+ i)))
    (when (and (= (aref (pr-target-new p) i) 1) (= (present-replay-target-current-p address) 1))
      (present-target-lose p i))
    (present-target-drop p i)
    (setf (pr-target-evicted p) (wrap 32 (+ (pr-target-evicted p) 1))
          (rsh-noted *rsx-shaders*) 0)
    (when (= (present-target-at p address) 0) (present-replay-forget-mark address)))
  nil)

(defun rsx-make-room (p rsx)
  "before a draw, when targets were made since the last: surfaces lie in main memory and in the RSX's own, so when they
   take more than there is of both, some lie where others have been drawn since, and those drawn to longest ago are put
   out until they do not. So are they when the table has no room for the draw's own, four and depth"
  (declare (type present p) (type rsx rsx))
  (let ((ps *rsx-shaders*) (bytes 0))
    (declare (type u64 bytes))
    (unless (= (rsh-room ps) (pr-target-made p))
      (setf (rsh-room ps) (pr-target-made p))
      (dotimes (i (pr-target-count p)) (setq bytes (+ bytes (rsx-target-bytes p i))))
      (loop while (or (> bytes (* 65536 +rsx-shared-pieces+)) (> (pr-target-count p) (- (present-targets) 5)))
            do (let ((i (present-target-oldest p)))
                 (declare (type u32 i))
                 (setq bytes (- bytes (rsx-target-bytes p i)))
                 (rsx-put-out p rsx i)))))
  nil)

(defun rsx-give-owed (p rsx)
  "before a notice of the RSX's: the colour targets that somebody else reads go to memory. That is each in main memory,
   which both processors read at full speed (an SPU's reads are seen, the PPU's are not), and in the RSX's own memory
   each that an SPU has read before. The processors wait once for all of them"
  (declare (type present p) (type rsx rsx))
  (let ((ps *rsx-shaders*))
    (when (or (= *present-write-back* 0) (and (= (rsh-owed ps) 0) (= (rsx-shared-news) 0)))
      (return-from rsx-give-owed nil))
    (setf (rsh-owed ps) 0)
    (dotimes (i (pr-target-count p))
      (let ((address (aref (pr-target-address p) i)) (code (aref (pr-target-format p) i)))
        (declare (type u64 address) (type u32 code))
        (when (and (/= address 0) (/= (aref (pr-target-new p) i) 0) (= (rsx-color-code-p code) 1))
          (let* ((span (rsx-target-span p rsx (1+ i)))
                 (read (rsx-shared-read-p (ldb (byte 32 0) span) (ldb (byte 32 32) span))))
            (declare (type u64 span) (type u8 read))
            (when (or (= read 1) (< address (rsx-local-base rsx)))
              (cond ((= (rsx-write-back-ask p rsx (1+ i)) 1)
                     (setq *rsx-owed-given* (wrap 32 (+ *rsx-owed-given* 1)))
                     (when (= read 0) (setq *rsx-owed-unread* (wrap 32 (+ *rsx-owed-unread* 1)))))
                    ((and (/= (aref (pr-target-new p) i) 0) (= (present-replay-target-current-p address) 1))
                     (setq *rsx-owed-refused* (wrap 32 (+ *rsx-owed-refused* 1))))))))))
    (rsx-write-back-settle p rsx))
  nil)

(defun rsx-present-sync (p rsx)
  (declare (type present p) (type rsx rsx))
  (when (> (rsx-sync-rows rsx) 0)
    (rsx-sync-rect p rsx 0)
    (return-from rsx-present-sync nil))
  (when (= (rsx-zpass-pending-overlaps-addr-p (rsx-sync-addr rsx)) 1)
    (rsx-zpass-resolve-pending p))
  (rsx-give-owed p rsx)
  (let* ((req (rsx-sync-addr rsx)) (g (rsx-gfx rsx)) (c0 (gfx-ref g attachment 0 address)))
    (declare (type u32 req) (type u64 c0))
    (when (or (= *present-write-back* 0)
              (and (= req 0) (= (present-writeback-sync-p *present-write-back*) 0)))
      (return-from rsx-present-sync nil))
    (let ((address (if (/= req 0) req c0)))
      (when (= address 0) (return-from rsx-present-sync nil))
      (let ((slot (if (/= req 0) (present-replay-target-containing (p address c) (rsx-format-bytes c))
                      (present-replay-target-at-for p address 0))))
        (unless (= slot 0) (rsx-write-back-slot p rsx slot)))))
  nil)

(defun rsx-present-flip (p rsx)
  (declare (type present p) (type rsx rsx))
  (present-frame p)
  (rsx-give-owed p rsx)
  (let* ((slot (rsx-display-target p rsx)) (sync (present-writeback-sync-p *present-write-back*)))
    (declare (type u32 slot) (type u1 sync))
    (when (or (= slot 0) (= sync 1)) (present-end-pass p))
    (let* ((image (if (= slot 0) (rsx-cpu-display-image p rsx) (aref (pr-target-image p) (1- slot))))
           (written (if (and (= sync 1) (/= slot 0))
                        (present-replay-record-readback p slot (rsx-format-bytes (aref (pr-target-format p) (1- slot)))
                                                        *present-write-back*)
                        0))
           (wb-slot (if (/= written 0) written slot)))
      (present-frame-end p image)
      (setq *rsx-zpass-slot-queries* 0)
      (rsx-zpass-resolve-pending p)
      (unless (= wb-slot 0)
        (let* ((i (1- wb-slot)) (code (aref (pr-target-format p) i))
               (b (ldb (byte 3 0) (rsx-flip-buffer rsx)))
               (wrote (present-writeback-display p wb-slot (rsx-format-bytes code) (aref (rsx-display-pitch rsx) b)
                                                 *present-write-back* (/= written 0))))
          (rsx-display-wrote rsx (wrap 32 (aref (pr-target-address p) i)) wrote)
          (present-replay-mark-target p (aref (pr-target-address p) i) 0 0 0)))))
  ;; a deferred write of the picture reaches memory later (HOST-VKP-DEFER-WRITEBACK): the next draw over it, in
  ;; the same run too, notes the target again
  (setf (rsh-noted *rsx-shaders*) 0)
  nil)

(defun rsx-present-write (p rsx)
  "a transfer overwrote 2D guest rect in RSX: drop any marked target whose rows meet it"
  (declare (type present p) (type rsx rsx) (ignorable p))
  (when (> (present-replay-invalidate-rect (rsx-sync-addr rsx) (rsx-sync-stride rsx)
                                           (rsx-sync-row rsx) (rsx-sync-rows rsx)) 0)
    (setf (rsh-noted *rsx-shaders*) 0))
  nil)

(defun rsx-event (rsx kind)
  "the RSX's events while the presenter is open: clears and draws are
   recorded into the frame, a flip shows it"
  (declare (type rsx rsx) (type u8 kind))
  (when (= kind +rsx-event-draw+)
    (dump-programs rsx))
  (let ((p *present*) (skipped (pr-skipped *present*)))
    (declare (type u32 skipped))
    (when (= (pr-open p) 1)
      (cond ((= kind +rsx-event-clear+)
             (rsx-make-room p rsx) (rsx-take-surfaces p rsx 1) (present-clear p (rsx-gfx rsx)) (rsx-note-targets p rsx 1))
            ((= kind +rsx-event-draw+)
             (rsx-make-room p rsx) (rsx-take-surfaces p rsx 0) (rsx-present-draw p rsx)
             (when (= skipped (pr-skipped p)) (rsx-note-targets p rsx 0)))
            ((= kind +rsx-event-flip+) (rsx-present-flip p rsx))
            ((= kind +rsx-event-sync+) (rsx-present-sync p rsx))
            ((= kind +rsx-event-prepare-write+) (rsx-sync-rect p rsx 1))
            ((= kind +rsx-event-write+) (rsx-present-write p rsx))
            ((= kind +rsx-event-textures+) (pair-textures-stale (present-replay-pc)))
            ((= kind +rsx-event-vblank+) (rsx-zpass-resolve-pending p))
            ((= kind +rsx-event-zpass-clear+) (present-query-clear))
            ((= kind +rsx-event-zpass-report+) (rsx-zpass-queue-report p rsx))
            ((= kind +rsx-event-report-sync+)
             (when (= (rsx-zpass-pending-overlaps-addr-p *rsx-report-addr*) 1)
               (rsx-zpass-resolve-pending p))
             (rsx-give-owed p rsx))))
    (when (and (= kind +rsx-event-draw+) (< (rsx-flips rsx) *trace-until*))
      (trace-draw rsx (if (= skipped (pr-skipped p)) 0 1))))
  nil)

;;; ---- tracing draws (the control mode's trace N) -------------------------------------------------
;;; One line per draw of the frames before *TRACE-UNTIL*: the frame, the
;;; draw's serial, its programs, primitive and counts, and the state that
;;; decides whether and where it lands:
;;;   draw F S vp ID fp ADDR prim T n COUNT idx KIND first N voff N
;;;     cull C ff F z TEST WRITE CMP st TEST blend EN mask M at EN CMP
;;;     sc X Y W H view X Y W H color ADDR zeta ADDR t0 ADDR FMT a0 FMT STRIDE ADDR
;;;     attrs MASK vpn LENGTH HASH pos X Y Z W col R G B A [skipped]

(declaim (type u32 *trace-until*))
(defparameter *trace-until* 0)

(defun trace-dec (x)
  (declare (type s64 x))
  (host-write-string " ") (host-write-dec x))
(defun trace-hex (x)
  (declare (type u64 x))
  (host-write-string " ") (host-write-hex x 1))
(defun trace-f (x)
  "X rounded down to an integer"
  (declare (type single-float x))
  (trace-dec (if (and (< x 1.0e9) (> x -1.0e9)) (floor x) -999999999)))

;; The draw's first vertex through the vertex program's interpreter
;; (src/isa/rsx/vp.lisp): " pos X Y Z W", the clip position, X Y Z divided
;; by W, and " col R G B A", o[1], all in thousandths. Attributes of the
;; types F, UB, UB256, S1, S32K and SF are read; the others are 0.

(declaim (type shade *trace-shade*))
(defvar *trace-shade* (make-shade))

(defun trace-attribute (rsx sh i v)
  "attribute I of vertex V into input I of SH (missing components 0, 0, 0, 1)"
  (declare (type rsx rsx) (type shade sh) (type u8 i) (type u32 v))
  (let* ((gfx (rsx-gfx rsx)) (code (gs vertex-attribute i format))
         (type (ldb (byte 4 4) code)) (size (ldb (byte 4 0) code))
         (stride (gs vertex-binding i stride))
         (at (wrap 32 (+ (gs vertex-buffer i address) (if (= stride 0) 0 (* stride v))))))
    (dotimes (k 4)
      (setf (aref (sh-in sh) (+ (* 4 i) k))
            (if (>= k size)
                (if (= k 3) #x3F800000 0)
                (case type
                  (2 (mem-read 32 (+ at (* 4 k))))
                  (3 (bits16-f32 (mem-read 16 (+ at (* 2 k)))))
                  (4 (f32-bits (/ (float (mem-read 8 (+ at k)) 1.0) 255.0)))
                  (7 (f32-bits (float (mem-read 8 (+ at k)) 1.0)))
                  (1 (let ((x (mem-read 16 (+ at (* 2 k)))))
                       (f32-bits (/ (float (if (>= x #x8000) (- x #x10000) x) 1.0) 32767.0))))
                  (5 (let ((x (mem-read 16 (+ at (* 2 k)))))
                       (f32-bits (float (if (>= x #x8000) (- x #x10000) x) 1.0))))
                  (otherwise 0)))))
    nil))

(defun trace-position (rsx)
  (declare (type rsx rsx))
  (let* ((gfx (rsx-gfx rsx)) (sh *trace-shade*)
         (index (if (= (gs draw kind) (gfx-code draw-kind indexed))
                    (let ((a (wrap 32 (+ (gs index address)
                                         (* (gs draw first) (if (= (gs index type) (gfx-code index-type uint16)) 2 4))))))
                      (if (= (gs index type) (gfx-code index-type uint16)) (mem-read 16 a) (mem-read 32 a)))
                    (gs draw first)))
         (v (wrap 32 (+ index (gs draw vertex-offset)))))
    (shade-reset sh)
    (dotimes (i 16)
      (if (= (gs vertex-attribute i enable) 1)
          (trace-attribute rsx sh i v)
          (dotimes (k 4) (setf (aref (sh-in sh) (+ (* 4 i) k)) (aref (rsx-regs rsx) (+ (ash #x1C00 -2) (* 4 i) k))))))
    (dotimes (k 1872) (setf (aref (sh-const sh) k) (aref (rsx-constants rsx) k)))
    (setf (sh-branch-bits sh) (mreg NV4097_SET_TRANSFORM_BRANCH_BITS))
    (vp-run sh (rsx-program rsx) (ldb (byte 16 0) (gs program (gfx-code shade-stage vertex) identity)) 1000)
    (let ((w (bits-f32 (aref (sh-out sh) 3))))
      (host-write-string " pos")
      (dotimes (k 3)
        (trace-f (if (= w 0.0) 0.0 (* 1000.0 (/ (bits-f32 (aref (sh-out sh) k)) w)))))
      (trace-f (* 1000.0 w))
      (host-write-string " col")
      (dotimes (k 4) (trace-f (* 1000.0 (bits-f32 (aref (sh-out sh) (+ 4 k)))))))))

(declaim (notinline ps3-trace-draw-call))
(defun trace-draw-emit (rsx skipped)
  (declare (type rsx rsx) (type u8 skipped))
  (let ((gfx (rsx-gfx rsx)))
    (host-write-string "draw") (trace-dec (rsx-flips rsx)) (trace-dec (gs draw serial))
    (host-write-string " vp") (trace-hex (gs program (gfx-code shade-stage vertex) identity)) (host-write-string " fp") (trace-hex (gs program (gfx-code shade-stage fragment) identity))
    (host-write-string " prim") (trace-dec (gs primitive topology)) (host-write-string " n") (trace-dec (gs draw count))
    (host-write-string " idx") (trace-dec (gs draw kind)) (host-write-string " first") (trace-dec (gs draw first))
    (host-write-string " voff") (trace-dec (gs draw vertex-offset))
    (host-write-string " cull") (trace-dec (gs raster cull-mode)) (host-write-string " ff") (trace-dec (gs raster front-face))
    (host-write-string " z") (trace-dec (gs depth test)) (trace-dec (gs depth write)) (trace-dec (gs depth compare))
    (host-write-string " st") (trace-dec (gs stencil test))
    (host-write-string " blend") (trace-dec (gs blend 0 enable)) (host-write-string " mask") (trace-dec (gs blend 0 write-mask))
    (host-write-string " at") (trace-dec (gs alpha-test enable)) (trace-dec (gs alpha-test compare))
    (host-write-string " sc") (trace-dec (gs scissor 0 x)) (trace-dec (gs scissor 0 y))
    (trace-dec (gs scissor 0 width)) (trace-dec (gs scissor 0 height))
    (host-write-string " view") (trace-f (gs viewport 0 x)) (trace-f (gs viewport 0 y))
    (trace-f (gs viewport 0 width)) (trace-f (gs viewport 0 height))
    (host-write-string " color") (trace-hex (gs attachment 0 address))
    (host-write-string " zeta") (trace-hex (gs depth-attachment address))
    (host-write-string " t0") (trace-hex (gs texture 0 address)) (trace-hex (gs texture 0 format))
    (host-write-string " a0") (trace-hex (gs vertex-attribute 0 format)) (trace-dec (gs vertex-binding 0 stride))
    (trace-hex (gs vertex-buffer 0 address))
    (let ((m 0))
      (declare (type u32 m))
      (dotimes (i 16)
        (when (= (gs vertex-attribute i enable) 1) (setq m (logior m (ash 1 i)))))
      (host-write-string " attrs") (trace-hex m))
    (let* ((start (ldb (byte 16 0) (gs program (gfx-code shade-stage vertex) identity)))
           (end (vertex-program-end rsx start))
           (h (vertex-program-hash rsx start end)))
      (declare (type u64 h))
      (host-write-string " vpn") (trace-dec (- end start)) (trace-hex (ldb (byte 32 0) h)))
    (trace-position rsx)
    (when (= skipped 1) (host-write-string " skipped"))
    (host-newline))
  nil)

(defun ps3-trace-draw-call (rsx skipped)
  "Emit one draw trace line; redefined in LV2 under SCHED-UNIT-LOCKED when tracing off-lock."
  (declare (type rsx rsx) (type u8 skipped))
  (trace-draw-emit rsx skipped)
  nil)

(defun trace-draw (rsx skipped)
  (declare (type rsx rsx) (type u8 skipped))
  (ps3-trace-draw-call rsx skipped))

;;; ---- dumping the RSX programs a game uses -------------------------------------------------------
;;; With the platform setting RSX_DUMP (kit --dump-programs DIR), each
;;; vertex and fragment program is written once, when a draw first uses
;;; it, through host-rsx-dump-* (unix: DIR/vp-NNNN.txt, DIR/fp-NNNN.txt):
;;; a header line, then the words in hex, four (one instruction) a line.
;;;   vertex    "vp id <identity> start <slot> uploads <n>": the transform
;;;             program memory from the start slot to the first
;;;             instruction with the end bit (word 3, bit 0), at most 544
;;;   fragment  "fp address <guest address>": the words as they are in
;;;             memory (big-endian, 16-bit halves swapped), to the slot
;;;             with the end bit (bit 0 of the first word once its halves
;;;             are swapped back) and the constant slot after an
;;;             instruction that reads one (a source of type 2), at most 512
;;;   texture   "tx unit <u> address <guest address>" (DIR/tx-NNNN.txt): the
;;;             unit's OFFSET FORMAT ADDRESS CONTROL0 CONTROL1 FILTER
;;;             IMAGE_RECT BORDER_COLOR CONTROL3 registers, once per
;;;             address, format and size, for each enabled fragment unit
;;;             of a draw

;; KIND 0: begin vertex program ID, 1: fragment program ID (its address),
;; 2: only say whether dumping is on, 3: texture (ID: unit << 32 | address)
;; -> 0, or -1 when it is off
(defhost host-rsx-dump-open ((kind u32) (id u64)) s32
  -1)
(defhost host-rsx-dump-word ((w u32)) nil nil)
(defhost host-rsx-dump-close () nil nil)

(declaim (type (simple-array (unsigned-byte 64) (512)) *dump-seen*) (type u32 *dump-count*))
(defparameter *dump-seen* (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *dump-count* 0)

(defun dump-seen-p (key)
  "T when KEY was dumped already; else remember it"
  (declare (type u64 key))
  (dotimes (i *dump-count* nil)
    (when (= (aref *dump-seen* i) key) (return-from dump-seen-p t)))
  (when (< *dump-count* 512)
    (setf (aref *dump-seen* *dump-count*) key)
    (setq *dump-count* (+ *dump-count* 1)))
  nil)

(defun vertex-program-end (rsx start)
  "the slot after the last instruction of the vertex program from START"
  (declare (type rsx rsx) (type u32 start))
  (let ((p (rsx-program rsx)) (slot start))
    (declare (type u32 slot))
    (loop
      (when (>= slot 544) (return 544))
      (setq slot (1+ slot))
      (when (logtest (aref p (- (* 4 slot) 1)) 1) (return slot)))))

(defun vertex-program-hash (rsx start end)
  "64-bit FNV-1a hash of RSX transform program words in slots [START, END)"
  (declare (type rsx rsx) (type u32 start end))
  (let ((p (rsx-program rsx)) (h +gfx-fnv-offset+))
    (declare (type u64 h))
    (loop for i from (* 4 start) below (* 4 end) do
      (setq h (gfx-mix h (aref p i))))
    h))

(defun dump-vertex-program (rsx id)
  "dump the vertex program ID once per contents (a game uploads the same
   program again and again: the identity changes, the words do not)"
  (declare (type rsx rsx) (type u64 id))
  (let* ((p (rsx-program rsx)) (start (ldb (byte 16 0) id)) (end (vertex-program-end rsx start))
         (h (vertex-program-hash rsx start end)))
    (declare (type u64 h))
    (unless (or (dump-seen-p (logior h 1)) (< (host-rsx-dump-open 0 id) 0))
      (loop for i from (* 4 start) below (* 4 end) do (host-rsx-dump-word (aref p i)))
      (host-rsx-dump-close))))

(defun dump-fragment-program (address)
  (declare (type u64 address))
  (unless (or (= address 0) (dump-seen-p (logand address #xFFFFFFFE)) (< (host-rsx-dump-open 1 address) 0))
    (let ((slot 0) (a (wrap 32 address)))
      (declare (type u32 slot a))
      (loop
        (when (>= slot 512) (return))
        (let* ((at (wrap 32 (+ a (* 16 slot))))
               (insn (fp-fetch a slot))
               (end (= (ldb (byte 1 96) insn) 1))
               (constant (= (fp-has-constant insn) 1)))
          (dotimes (k 4) (host-rsx-dump-word (mem-read 32 (wrap 32 (+ at (* 4 k))))))
          (setq slot (1+ slot))
          (when constant
            (dotimes (k 4) (host-rsx-dump-word (mem-read 32 (wrap 32 (+ a (* 16 slot) (* 4 k))))))
            (setq slot (1+ slot)))
          (when end (return))))
      (host-rsx-dump-close))))

(defun dump-textures (rsx)
  "each enabled fragment unit's registers, once per address, format and size"
  (declare (type rsx rsx))
  (dotimes (u 16)
    (let ((format (mreg NV4097_SET_TEXTURE_FORMAT u)) (rect (mreg NV4097_SET_TEXTURE_IMAGE_RECT u))
          (offset (mreg NV4097_SET_TEXTURE_OFFSET u)))
      (when (and (logbitp 31 (mreg NV4097_SET_TEXTURE_CONTROL0 u))
                 (not (dump-seen-p (wrap 64 (logxor (ash (logxor offset (ash rect 7)) 2) (ash format 32) 2))))
                 (>= (host-rsx-dump-open 3 (logior (ash u 32) (gfx-ref (rsx-gfx rsx) texture u address))) 0))
        (host-rsx-dump-word offset) (host-rsx-dump-word format)
        (host-rsx-dump-word (mreg NV4097_SET_TEXTURE_ADDRESS u))
        (host-rsx-dump-word (mreg NV4097_SET_TEXTURE_CONTROL0 u))
        (host-rsx-dump-word (mreg NV4097_SET_TEXTURE_CONTROL1 u))
        (host-rsx-dump-word (mreg NV4097_SET_TEXTURE_FILTER u)) (host-rsx-dump-word rect)
        (host-rsx-dump-word (mreg NV4097_SET_TEXTURE_BORDER_COLOR u))
        (host-rsx-dump-word (mreg NV4097_SET_TEXTURE_CONTROL3 u))
        (host-rsx-dump-close)))))

(declaim (type u8 *dump-on*))
(defparameter *dump-on* 0)            ; 0 not asked yet, 1 on, 2 off

(defun dump-programs (rsx)
  (declare (type rsx rsx))
  (when (= *dump-on* 0)
    (setq *dump-on* (if (= (host-rsx-dump-open 2 0) 0) 1 2)))
  (when (= *dump-on* 1)
   (let ((gfx (rsx-gfx rsx)))
    (dump-vertex-program rsx (gs program (gfx-code shade-stage vertex) identity))
    (dump-fragment-program (gs program (gfx-code shade-stage fragment) identity))
    (dump-textures rsx))))

;;; ---- the entry's view of the presenter (main.lisp) ------------------------------------------------

(defun ps3-present-summary ()
  "the presenter's lines of the run's summary: every way a render target's image is freed while the run goes on, and
   what the RSX and the SPUs gave each other"
  (let ((p present:*present*))
    (unless (= (present::pr-target-made p) 0)
      (lib:say 0 "run: render targets made " (udec (present::pr-target-made p)) ", put out by another "
           (udec (pr-target-evicted p)) ", forgotten " (udec (present::pr-target-forgotten p))
           ", made again with more layers " (udec (present::pr-target-relayered p)))
      (lib:say 0 "run: render targets given to memory before a notice " (udec *rsx-owed-given*)
           ", of them read by no SPU " (udec *rsx-owed-unread*) ", with no way to memory " (udec *rsx-owed-refused*)
           ", recasted on GPU " (udec *rsx-recast*) " (textures " (udec (present-replay-tex-recasts)) ")"
           "; lines of 128 bytes that SPUs wrote, taken " (udec *rsx-lines-taken*) ", lost " (udec *rsx-lines-refused*)
           "; targets begun from memory " (udec *rsx-begun*)
           "; memory under surfaces " (udec *shared-count*)
           " pieces of 64 KiB, without a place " (udec *shared-full*))
      (lib:say 0 "run: write-backs of render targets " (udec *rsx-gives*) ", " (udec (ash *rsx-give-bytes* -20))
           " MiB in " (udec (floor *rsx-give-ns* 1000000)) " ms and " (udec *rsx-give-waits*)
           " waits, the tile regions' order "
           (udec (floor *rsx-tile-ns* 1000000)) " ms of it; the SPUs' lines taken in "
           (udec (floor *rsx-take-ns* 1000000)) " ms")))
  nil)

(defun ps3-present-status ()
  "the presenter's part of the control mode's status line: draws, those skipped and why, the shaders, the textures"
  (let ((p *present*) (pc (present-replay-pc)))
    (lib:say-on 0 " draws " (udec (pr-draws p))
                " skipped " (udec (pr-skipped p))
                " (programs " (udec (aref (pr-skip-why p) 0))
                " target " (udec (aref (pr-skip-why p) 1))
                " indices " (udec (aref (pr-skip-why p) 2))
                " vertices " (udec (aref (pr-skip-why p) 3))
                " pipeline " (udec (aref (pr-skip-why p) 4)) ")"
                " modules " (udec (present-replay-made))
                " failed " (udec (present-replay-failed))
                " untranslated " (udec (present-replay-untranslated))
                " textures " (udec (pc-tex-uploads pc))
                " without a format " (udec (present-replay-no-format))
                " decoded " (udec (present-replay-tex-decoded))
                " full " (udec (pc-tex-full pc))
                " overwritten targets " (udec (present-replay-overwritten))
                " texture KiB read " (udec (present-texture-sums-kib 0))
                " not written " (udec (present-texture-sums-kib 1))
                " vertices and indices KiB made " (udec (present-kept-kib 0))
                " kept " (udec (present-kept-kib 1))
                " times cut anew " (udec (present-kept-drains)))))

(defun ps3-present-forget-uploads ()
  "a state was loaded: the arrays the presenter keeps in the upload space for a draw to take again are forgotten,
   and queued pre-load ZPASS query marks are dropped"
  (setf (pr-uploads *present*) (wrap 32 (+ (pr-uploads *present*) 1)))
  (setq *rsx-zpass-n* 0 *rsx-zpass-slot-queries* 0)
  (present-query-clear)
  (present-query-marks-reset)
  nil)

(defun ps3-trace-until (frames)
  "trace the draws of the frames before FRAMES (the control mode's trace N)"
  (declare (type u64 frames))
  (setq *trace-until* (wrap 32 frames))
  nil)
