;;;; raster.lisp - Switch (NVGPU / SM53) 3D events on the shared software / compute-3D rasterizer (XSPE_PRESENT_SWRASTER).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Capability-driven pair of Maxwell 3D (*MX-GFX*, src/dev/gpu/nvgpu) with the shared
;;;; rasterizer (src/present/swraster.lisp, swshade.lisp), mirroring src/sys/ps3/raster.lisp:
;;;;   - 40-bit Maxwell GMMU reads for indices and vertex attributes (declarative TEXFMT-LOAD-FORM
;;;;     over all registered Maxwell vertex formats).
;;;;   - Per-worker SM53 reference interpreter (ISA.NVSASS::SM53-LANE-STEP) for VertexA/VertexB
;;;;     and Fragment stages, reading bound constant buffers into *SM53-CB* and writing clip
;;;;     position (#x70), varyings (#x80..), and fragment colour targets (R0..R15).
;;;;   - Forwards +MX-EVENT-LAUNCH+, +MX-EVENT-CLEAR+ and +MX-EVENT-DRAW+ (swshow.lisp: MX-SHOW-BUFFER) so any
;;;;     XSPE_PRESENT_SWRASTER host (sw, amdgpu/am3d, adreno/a8raster, i915, nvrm, d3dkmt_nv)
;;;;     drives Switch 3D through the shared abstract core:gfx state without per-host glue.

(in-package :dev.gpu.nvgpu)

(declaim (type u32 *nxsw-ch*)
         (type u64 *nxsw-vs-prefix* *nxsw-vs-code* *nxsw-fs-code* *nxsw-region*))
(defparameter *nxsw-ch* 0)
(defparameter *nxsw-vs-prefix* 0)
(defparameter *nxsw-vs-code* 0)
(defparameter *nxsw-fs-code* 0)
(defparameter *nxsw-region* 0)

;; the pixel program's header says of each varying's word how it is interpolated: 0 not read, 1 constant, 2 by the
;; perspective, 3 over the screen. The hardware gives a word of 2 divided by W, and the program multiplies it (IPA's mode 1)
(declaim (type (simple-array u8 (64)) *nxsw-fs-imap*))
(defvar *nxsw-fs-imap* (make-array 64 :element-type 'u8 :initial-element 0))
(defmacro nxsw-imap-byte () "the header's byte of generic varying 0" (/ (mx-sph-lo :ps 'generic-imap-x) 8))

(defconstant +nxsw-sph-bytes+ (* +sph-words+ 4) "80-byte Maxwell SPH header before SM53 code")
(defconstant +nxsw-step-limit+ 65536 "per-invocation SM53 interpreter step guard")

(declaim (type (simple-array isa.nvsass::sm53 (32)) *nxsw-lanes*))
(defvar *nxsw-lanes*
  (let ((v (make-array 32)))
    (dotimes (i 32 v) (setf (aref v i) (isa.nvsass::make-sm53)))))

;;; ---- 40-bit GMMU read hooks for swraster ------------------------------------------------------------

(defun nxsw-read16 (ea)
  (declare (type u64 ea))
  (logior (mx-read8 ea) (ash (mx-read8 (1+ ea)) 8)))

(defun nxsw-read64 (ea)
  (declare (type u64 ea))
  (logior (mx-read32 ea) (ash (mx-read32 (+ ea 4)) 32)))

(defun present::present-sw-read8 (ea)
  (declare (type u64 ea))
  (mx-read8 ea))

(defun present::present-sw-read16 (ea)
  (declare (type u64 ea))
  (nxsw-read16 ea))

(defun present::present-sw-read32 (ea)
  (declare (type u64 ea))
  (mx-read32 ea))

(defun present::present-sw-write8 (ea val)
  (declare (type u64 ea) (type u32 val))
  (mx-write8 ea (wrap 8 val))
  nil)

(defun present::present-sw-write32 (ea val)
  (declare (type u64 ea) (type u32 val))
  (if (= (logand ea 3) 0)
      (mx-write32 ea val)
      (dotimes (k 4)
        (mx-write8 (wrap 64 (+ ea k)) (wrap 8 (ash val (* -8 k))))))
  nil)

(defun present::present-sw-so-reload-mask ()
  (if (< *nxsw-ch* 128)
      (logand (aref dev.gpu.nvgpu::*mx-xfb-reload* *nxsw-ch*) #xF)
      #xF))

(defun present::present-sw-so-clear-reload (mask)
  (declare (type u32 mask))
  (when (< *nxsw-ch* 128)
    (setf (aref dev.gpu.nvgpu::*mx-xfb-reload* *nxsw-ch*)
          (logand (aref dev.gpu.nvgpu::*mx-xfb-reload* *nxsw-ch*) (logand (lognot mask) #xFF))))
  nil)

(defun present::present-sw-tess-params ()
  (if (< *nxsw-ch* 128)
      (dev.gpu.nvgpu::reg-3d *nxsw-ch* dev.gpu.nvgpu::set-tessellation-parameters)
      #x301))

;;; ---- Declarative vertex attribute decode over 40-bit GMMU ------------------------------------------

(defmacro define-nxsw-attr-load ()
  "Generate NXSW-ATTR-LOAD decoding every registered plain texture/vertex format over 40-bit GMMU."
  (let ((entries
          (loop for f in core::*texfmts*
                for form = (core::texfmt-load-form
                             f
                             (lambda (bits off)
                               (let ((addr (if (= off 0) 'ea `(+ ea ,off))))
                                 (case bits
                                   (8 `(mx-read8 ,addr))
                                   (16 `(nxsw-read16 ,addr))
                                   (32 `(mx-read32 ,addr))
                                   (64 `(nxsw-read64 ,addr)))))
                             (lambda (k val)
                               `(setf (aref ain (+ base ,k)) (ldb (byte 32 0) ,val))))
                when form collect (list (core::tf-code f) form))))
    `(defun nxsw-attr-load (code ea ain base)
       (declare (type u32 code base) (type u64 ea)
                (type (simple-array (unsigned-byte 32) (256)) ain))
       (case code
         ,@entries
         (otherwise
           (setf (aref ain base) 0 (aref ain (1+ base)) 0
                 (aref ain (+ base 2)) 0 (aref ain (+ base 3)) #x3F800000)))
       nil)))

(define-nxsw-attr-load)

;;; ---- Constant buffer loading & SM53 single-lane execution ------------------------------------------

(defun nxsw-load-stage-cbs (gfx group)
  "Load bound Maxwell constant buffers for bind GROUP (0=VS, 4=FS) into ISA.NVSASS::*SM53-CB*."
  (declare (type gfx gfx) (type u32 group))
  (dotimes (slot 18)
    (let* ((idx (+ (* group 18) slot))
           (addr (gs constant-buffer idx address))
           (bytes (gs constant-buffer idx size))
           (words (min 16384 (ash bytes -2)))
           (base (* slot 16384)))
      (declare (type u32 idx bytes words base) (type u64 addr))
      (when (and (/= addr 0) (> words 0))
        (dotimes (w words)
          (setf (aref isa.nvsass::*sm53-cb* (+ base w))
                (mx-read32 (+ addr (* w 4))))))))
  nil)

(defun nxsw-run-sm53 (lane sph-va region keep-aout)
  "Execute one SM53 shader starting at SPH-VA (+ 80-byte SPH) on LANE."
  (declare (type isa.nvsass::sm53 lane) (type u64 sph-va region) (type u8 keep-aout))
  (let ((code (+ sph-va +nxsw-sph-bytes+))
        (r (isa.nvsass::sm53-r lane)))
    (declare (type u64 code))
    (dotimes (i 256) (setf (aref r i) 0))
    (when (= keep-aout 0)
      (let ((aout (isa.nvsass::sm53-aout lane)))
        (dotimes (i 256) (setf (aref aout i) 0))))
    (setf (isa.nvsass::sm53-pr lane) #x80
          (isa.nvsass::sm53-cc lane) 0
          (isa.nvsass::sm53-crs-depth lane) 0
          (isa.nvsass::sm53-done lane) 0
          (isa.nvsass::sm53-killed lane) 0
          (isa.nvsass::sm53-exc lane) 0
          (isa.nvsass::sm53-code lane) code
          (isa.nvsass::sm53-region lane) region
          (isa.nvsass::sm53-pc lane) (+ code 8))
    (let ((steps 0))
      (declare (type u32 steps))
      (loop while (and (< steps +nxsw-step-limit+)
                       (= (isa.nvsass::sm53-done lane) 0)
                       (= (isa.nvsass::sm53-exc lane) 0))
            do (let* ((pc (isa.nvsass::sm53-pc lane))
                      (insn (logior (mx-read32 pc) (ash (mx-read32 (+ pc 4)) 32))))
                 (declare (type u64 pc insn))
                 (isa.nvsass::sm53-lane-step lane insn)
                 (setq steps (1+ steps))))))
  nil)

;;; ---- Textures ---------------------------------------------------------------------------------------

;; The programs name a texture and its sampler by a handle: the word TID of the bank that SET_BINDLESS_TEXTURE names.
;; Before a stage runs, its text is read for the texture instructions; each handle found gives a unit (the pixel program's
;; 0 to 15, the vertex program's 16 to 19) through the pools, as on the GPU hosts, and the shared sampler does the rest.
;; A level's place in the 40-bit space is worked out once a draw.
(defconstant +nxsw-text-limit+ 16384 "the most words of a program read for its texture instructions")
(declaim (type (simple-array u32 (32)) *nxsw-tx-handle* *nxsw-tx-comps*)
         (type (simple-array u8 (32)) *nxsw-tx-bh* *nxsw-tx-bd* *nxsw-tx-bl* *nxsw-tx-srgb*)
         (type (simple-array u64 (512)) *nxsw-tx-level*) (type (simple-array u64 (32)) *nxsw-tx-face*)
         (type (simple-array u32 (384)) *nxsw-memo*))
(defvar *nxsw-tx-handle* (make-array 32 :element-type 'u32 :initial-element 0))
(defvar *nxsw-tx-comps* (make-array 32 :element-type 'u32 :initial-element 0))
(defvar *nxsw-tx-bh* (make-array 32 :element-type 'u8 :initial-element 0))
(defvar *nxsw-tx-bd* (make-array 32 :element-type 'u8 :initial-element 0))
(defvar *nxsw-tx-bl* (make-array 32 :element-type 'u8 :initial-element 0))
(defvar *nxsw-tx-srgb* (make-array 32 :element-type 'u8 :initial-element 0))
(defvar *nxsw-tx-level* (make-array 512 :element-type 'u64 :initial-element 0) "each unit's 16 levels' GPU addresses")
(defvar *nxsw-tx-face* (make-array 32 :element-type 'u64 :initial-element 0) "the bytes from a face to the next")
;; a worker's last sample: a program asks for its four components one by one. 7 words of what was asked, 1 when valid, 4 of
;; the answer
(defvar *nxsw-memo* (make-array 384 :element-type 'u32 :initial-element 0))

(defmacro nxsw-tex-insn-p (w &rest names)
  "true when W is one of the instructions NAMES, whose bits 36 to 48 name a bound handle"
  (let ((x (gensym "W")))
    `(let ((,x ,w))
       (declare (type u64 ,x))
       (or ,@(loop for name in names
                   for i = (find name (core::isa-insn-list 'isa.nvsass::sm53)
                                 :key (lambda (x) (symbol-name (core::insn-name x))) :test #'string=)
                   do (unless i (error "no SM53 instruction ~A" name))
                   collect `(= (logand ,x ,(core::insn-mask i)) ,(core::insn-match i)))))))

(defmacro define-nxsw-texel ()
  "NXSW-TEXEL and NXSW-TEXEL-P over every plain format, as NXSW-ATTR-LOAD, but for the integers: a program wants those as
   they are, and the shared sampler filters floats"
  (let ((entries
          (loop for f in core::*texfmts*
                for form = (core::texfmt-load-form
                             f
                             (lambda (bits off)
                               (let ((addr (if (= off 0) 'ea `(+ ea ,off))))
                                 (ecase bits (8 `(mx-read8 ,addr)) (16 `(nxsw-read16 ,addr)) (32 `(mx-read32 ,addr)) (64 `(nxsw-read64 ,addr)))))
                             (lambda (k val) `(setq ,(nth k '(c0 c1 c2 c3)) (ldb (byte 32 0) ,val))))
                when (and form (notany (lambda (x) (and (member (symbol-name (first x)) '("R" "G" "B" "A") :test #'string=)
                                                        (member (symbol-name (third x)) '("UINT" "SINT") :test #'string=)))
                                       (core::texfmt-fields f)))
                  collect (list (core::tf-code f) form))))
    `(progn
       (defun nxsw-texel-p (code) (declare (type u32 code)) (case code (,(mapcar #'first entries) 1) (otherwise 0)))
       (defun nxsw-texel (code ea)
         "the canonical value of the texel of format CODE at GPU address EA"
         (declare (type u32 code) (type u64 ea))
         (let ((c0 0) (c1 0) (c2 0) (c3 #x3F800000))
           (declare (type u32 c0 c1 c2 c3))
           (case code ,@entries (otherwise nil))
           (vec4-bits c0 c1 c2 c3))))))
(define-nxsw-texel)

(defun nxsw-unit-places (gfx u)
  "where unit U's levels and faces lie, and what the shared sampler reads of it"
  (declare (type gfx gfx) (type u32 u))
  (let* ((fmt (gs texture u format)) (comps (logand (mx-texfmt-gpu fmt) #x7F))
         (w (gs texture u width)) (h (gs texture u height)) (d (max 1 (gs texture u depth)))
         (bl (if (= (gs texture u layout) (gfx-code texture-layout block-linear)) 1 0))
         ;; a texture of rows has one level, and only one with depth has blocks more than a slice deep
         (n (if (= bl 1) (min 16 (max 1 (gs texture u levels))) 1)) (base (min (gs texture u base-level) (1- n)))
         (bh (logand (gs texture u tile-mode) 15))
         (bd (if (= (gs texture u kind) (gfx-code texture-kind d3)) (ash (gs texture u tile-mode) -4) 0))
         (codec (aref present::*sw-tx-codec* u)) (at (gs texture u address)) (start at))
    (declare (type u32 fmt comps w h d n base bh bd) (type u8 bl codec) (type u64 at start))
    (setf (aref *nxsw-tx-comps* u) comps (aref *nxsw-tx-bh* u) bh (aref *nxsw-tx-bd* u) bd (aref *nxsw-tx-bl* u) bl
          (aref *nxsw-tx-srgb* u) (gs texture u srgb))
    (dotimes (l n)
      (let* ((lh (max 1 (ash h (- l)))) (ld (max 1 (ash d (- l))))
             (wb (mx-tex-row-bytes comps (max 1 (ash w (- l))))) (rows (mx-tex-block-rows comps lh)))
        (declare (type u32 lh ld wb rows))
        ;; a texture without memory has none for its other levels either
        (setf (aref *nxsw-tx-level* (+ (* 16 u) l)) (if (= start 0) 0 at))
        (setq at (+ at (if (= bl 1)
                           (mx-bl-size wb rows ld (mx-mip-bh bh rows l) (mx-mip-bd bd ld l))
                           (* (gs texture u pitch) rows ld))))))
    ;; with levels, a face starts at a whole block of level 0, whose blocks shrink too
    (let ((bytes (- at start)))
      (declare (type u64 bytes))
      (when (and (= bl 1) (> n 1))
        (let ((block (ash 512 (mx-mip-bh bh (mx-tex-block-rows comps h) 0))))
          (declare (type u64 block))
          (setq bytes (* (ceiling bytes block) block))))
      (setf (aref *nxsw-tx-face* u) bytes))
    (let ((raw-vl (gs texture u view-levels)))
      (declare (type u32 raw-vl))
      (setf (aref present::*sw-tx-width* u) w (aref present::*sw-tx-height* u) h (aref present::*sw-tx-depth* u) d
            (aref present::*sw-tx-levels* u) (if (and (= base 0) (/= raw-vl 0)) (max 1 (min raw-vl n)) n)
            (aref present::*sw-tx-bytes* u) (if (or (/= codec 0) (= (nxsw-texel-p fmt) 1)) (max 1 (mx-tex-bytes comps)) 0)))
    (when (> base 0)
      (setf (aref present::*sw-tx-on* u) 0)
      (when (mx-say-once 62)
        (host-write-string "nx: a texture view that starts below its base level: not sampled") (host-newline))))
  nil)

(defun nxsw-textures-drop ()
  "no unit is a stage's: neither the shared snapshot of the engine's units, which are the last draw's, nor the other stage's"
  (dotimes (u 32) (setf (aref present::*sw-tx-on* u) 0 (aref present::*sw-tx-bc-valid* u) 0))
  (dotimes (w 32) (setf (aref *nxsw-memo* (+ (* 12 w) 7)) 0))
  nil)

(defun nxsw-textures-take (gfx code group first count taken)
  "the handles that the program at CODE names in bank GROUP's constant buffer, and their units from FIRST on, COUNT at most,
   of which TAKEN are another program's of this stage already -> how many are taken then"
  (declare (type gfx gfx) (type u64 code) (type u32 group first count taken))
  (let* ((bank (mxf :3d set-bindless-texture constant-buffer-slot-select (reg-3d *nxsw-ch* set-bindless-texture)))
         (idx (+ (* group 18) bank)) (n taken))
    (declare (type u32 bank idx n))
    (when (or (>= bank 18) (= (gs constant-buffer idx address) 0)) (return-from nxsw-textures-take n))
    (dotimes (i +nxsw-text-limit+)
      ;; every fourth word is the schedule of the three behind it
      (unless (= (logand i 3) 0)
        (let* ((ea (+ code +nxsw-sph-bytes+ (* 8 i))) (w (nxsw-read64 ea)))
          (declare (type u64 ea w))
          ;; the end: nothing, or the branch to itself that a program ends in
          (when (or (= w 0) (= w #xE2400FFFFF87000F)) (return))
          ;; the core's hooks for these give 0
          (when (nxsw-tex-insn-p w "TLD" "TLDS" "TLD4" "TLD4S" "TXD" "TXQ" "TMML")
            (setq present::*sw-tx-unremapped* 1)
            (present::sw-refuse present::+sw-r-tex-op+))
          (when (nxsw-tex-insn-p w "TEX" "TEXS" "TLD" "TLDS" "TLD4" "TLD4S" "TXD" "TXQ" "TMML")
            (let ((tid (ldb (byte 13 36) w)))
              (declare (type u32 tid))
              (if (> (* 4 (1+ tid)) (gs constant-buffer idx size))
                  (setq present::*sw-tx-unremapped* 1)
                  (let ((handle (mx-read32 (+ (gs constant-buffer idx address) (* 4 tid)))) (seen 0))
                    (declare (type u32 handle) (type u8 seen))
                    (when (or (= group 0) (= group 4))
                      (setf (aref isa.nvsass::*sm53-th* tid) handle))
                    (dotimes (k n)
                      (when (= (aref *nxsw-tx-handle* (+ first k)) handle)
                        (setq seen 1)
                        (when (/= (* 4 tid) (aref present::*sw-tx-hoff* (+ first k)))
                          (setf (aref present::*sw-tx-hvalid* (+ first k)) 0))))
                    (unless (nxsw-tex-insn-p w "TEX" "TEXS")
                      (setq seen 1 present::*sw-tx-unremapped* 1))
                    (when (and (= seen 0) (= n count))
                      (setq present::*sw-tx-unremapped* 1)
                      (present::sw-refuse present::+sw-r-tex-op+))
                    (when (and (= seen 0) (< n count))
                      (let ((u (+ first n)))
                        (declare (type u32 u))
                        (setf (aref *nxsw-tx-handle* u) handle)
                        (setq n (1+ n))
                        (if (= (mx-derive-texture *nxsw-ch* u handle) 1)
                            (progn
                              (setf (aref present::*sw-tx-hbank* u) bank
                                    (aref present::*sw-tx-hoff* u) (wrap 16 (* 4 tid))
                                    (aref present::*sw-tx-hstage* u) (case group
                                                                       (0 0)
                                                                       (1 3)
                                                                       (2 4)
                                                                       (3 2)
                                                                       (t 1))
                                    (aref present::*sw-tx-hvalid* u) (if (< (* 4 tid) #x10000) 1 0))
                              (present::sw-texture-take gfx u)
                              (nxsw-unit-places gfx u))
                            (setq present::*sw-tx-unremapped* 1)))))))))))
    n))

(defun present:present-sw-layout-p (layout)
  (declare (type u8 layout))
  (if (or (= layout (gfx-code texture-layout linear)) (= layout (gfx-code texture-layout block-linear))) 1 0))

(defun present:present-sw-texels-plain-p (u)
  (declare (type u32 u) (ignore u))
  0)

(defun present:present-sw-levels-p (u cube)
  (declare (type u8 u cube) (ignorable u cube))
  1)

(defun nxsw-depth-channels (comps ea v)
  "V, a depth texel's depth in component 0, as a header of COMPONENTS names its channels: R is what lies lowest at EA"
  (declare (type u32 comps) (type u64 ea) (type (unsigned-byte 128) v))
  (cond ((= comps (mxtv :tic-bl components sizes-z24s8)) (vec4-bits (mx-read8 ea) (vec4-ref v 0) 0 #x3F800000))
        ((= comps (mxtv :tic-bl components sizes-s8z24)) (vec4-bits (vec4-ref v 0) (mx-read8 (+ ea 3)) 0 #x3F800000))
        ((= comps (mxtv :tic-bl components sizes-zf32-x24s8)) (vec4-bits (vec4-ref v 0) (mx-read8 (+ ea 4)) 0 #x3F800000))
        (t v)))

(defun nxsw-bc-block-ea (u bx by z face)
  "GPU virtual address of level-0 BC block (BX, BY, Z) on FACE for Switch texture unit U"
  (declare (type u32 u bx by z) (type u8 face))
  (let* ((comps (aref *nxsw-tx-comps* u))
         (lh (max 1 (aref present::*sw-tx-height* u)))
         (ld (max 1 (aref present::*sw-tx-depth* u)))
         (wb (mx-tex-row-bytes comps (max 1 (aref present::*sw-tx-width* u))))
         (rows (mx-tex-block-rows comps lh))
         (bytes (mx-tex-bytes comps)))
    (declare (type u32 comps lh ld wb rows bytes))
    (+ (aref *nxsw-tx-level* (* 16 u)) (* face (aref *nxsw-tx-face* u))
       (if (= (aref *nxsw-tx-bl* u) 1)
           (mx-bl-offset (* bx bytes) by z wb rows (mx-mip-bh (aref *nxsw-tx-bh* u) rows 0)
                         (mx-mip-bd (aref *nxsw-tx-bd* u) ld 0))
           (+ (* (+ (* z rows) by) (aref present::*sw-tx-pitch* u)) (* bx bytes))))))

(defun nxsw-bc-fnv-block (h ea bbytes)
  "mix one Switch GPU BC block (8 or 16 bytes at 64-bit GPU VA EA) into FNV-1a 64-bit hash H"
  (declare (type u64 h ea) (type u32 bbytes))
  (setq h (wrap 64 (* (logxor h (wrap 64 (mx-read32 ea))) #x100000001B3)))
  (setq h (wrap 64 (* (logxor h (wrap 64 (mx-read32 (+ ea 4)))) #x100000001B3)))
  (when (> bbytes 8)
    (setq h (wrap 64 (* (logxor h (wrap 64 (mx-read32 (+ ea 8)))) #x100000001B3)))
    (setq h (wrap 64 (* (logxor h (wrap 64 (mx-read32 (+ ea 12)))) #x100000001B3))))
  h)

(defun nxsw-bc-prepare-unit (u)
  "decode active Switch BC1..BC5/BC7 texture unit U once into PRESENT::*SW-BC-POOL*"
  (declare (type u32 u))
  (setf (aref present::*sw-tx-bc-valid* u) 0)
  (when (or (= (aref present::*sw-tx-on* u) 0) (= (aref *nxsw-tx-level* (* 16 u)) 0))
    (return-from nxsw-bc-prepare-unit nil))
  (let ((codec (aref present::*sw-tx-codec* u))
        (layout (aref present::*sw-tx-layout* u))
        (kind (aref present::*sw-tx-kind* u)))
    (declare (type u8 codec layout kind))
    (when (or (= codec 0) (> codec 8) (= (present:present-sw-layout-p layout) 0))
      (return-from nxsw-bc-prepare-unit nil))
    (unless (or (= kind (gfx-code texture-kind d2)) (= kind (gfx-code texture-kind d2-shadow))
                (= kind (gfx-code texture-kind cube)) (= kind (gfx-code texture-kind cube-shadow))
                (= kind (gfx-code texture-kind d3)))
      (return-from nxsw-bc-prepare-unit nil))
    (let* ((fmt (aref present::*sw-tx-format* u))
           (w (max 1 (aref present::*sw-tx-width* u)))
           (h (max 1 (aref present::*sw-tx-height* u)))
           (ld (max 1 (aref present::*sw-tx-depth* u)))
           (pitch (aref present::*sw-tx-pitch* u))
           (edge (logior (aref *nxsw-tx-bh* u) (ash (aref *nxsw-tx-bd* u) 4)))
           (levels (max 1 (aref present::*sw-tx-levels* u)))
           (cube (if (or (= kind (gfx-code texture-kind cube)) (= kind (gfx-code texture-kind cube-shadow))) 1 0))
           (dim-kind (cond
                       ((= cube 1) 1)
                       ((= kind (gfx-code texture-kind d3)) 2)
                       (t 0)))
           (nslices (cond
                      ((= cube 1) 6)
                      ((= dim-kind 2) ld)
                      (t 1)))
           (bw (ash (+ w 3) -2))
           (bh (ash (+ h 3) -2))
           (stride (* bw 4))
           (slice-stride-64 (wrap 64 (* (wrap 64 stride) (wrap 64 (* bh 4)))))
           (need-64 (wrap 64 (* (wrap 64 nslices) slice-stride-64)))
           (bbytes (present::sw-codec-bytes codec))
           (addr (aref *nxsw-tx-level* (* 16 u)))
           (last-sl (if (> nslices 0) (1- nslices) 0))
           (z-last (if (= cube 1) 0 last-sl))
           (fc-last (if (= cube 1) last-sl 0))
           (fp #xCBF29CE484222325))
      (declare (type u32 fmt w h ld pitch nslices bw bh stride bbytes last-sl z-last)
               (type u8 edge levels cube dim-kind fc-last) (type u64 slice-stride-64 need-64 addr fp))
      (when (or (= need-64 0) (> need-64 present::+sw-bc-pool-words+))
        (return-from nxsw-bc-prepare-unit nil))
      (setq fp (nxsw-bc-fnv-block fp (nxsw-bc-block-ea u 0 0 0 0) bbytes))
      (setq fp (nxsw-bc-fnv-block fp (nxsw-bc-block-ea u (ash bw -1) (ash bh -1) 0 0) bbytes))
      (setq fp (nxsw-bc-fnv-block fp (nxsw-bc-block-ea u (1- bw) (1- bh) 0 0) bbytes))
      (setq fp (nxsw-bc-fnv-block fp (nxsw-bc-block-ea u 0 (1- bh) z-last fc-last) bbytes))
      (setq fp (nxsw-bc-fnv-block fp (nxsw-bc-block-ea u (1- bw) 0 z-last fc-last) bbytes))
      (when (= fp 0) (setq fp 1))
      (let ((slice-stride (wrap 32 slice-stride-64))
            (need (wrap 32 need-64))
            (slot (present::sw-bc-cache-find addr fmt layout w h ld pitch edge levels dim-kind fp)))
        (declare (type u32 slice-stride need slot))
        (when (< slot present::+sw-bc-slots+)
          (setq present::*sw-bc-cache-hits* (+ present::*sw-bc-cache-hits* 1))
          (setf (aref present::*sw-tx-bc-base* u) (aref present::*sw-bc-base* slot)
                (aref present::*sw-tx-bc-stride* u) (aref present::*sw-bc-stride* slot)
                (aref present::*sw-tx-bc-slice* u) (aref present::*sw-bc-slice* slot)
                (aref present::*sw-tx-bc-valid* u) 1)
          (return-from nxsw-bc-prepare-unit nil))
        (setq slot (present::sw-bc-cache-alloc u addr fmt layout w h ld pitch edge levels dim-kind fp need stride slice-stride))
        (let ((base (aref present::*sw-bc-base* slot)))
          (declare (type u32 base))
          (dotimes (sl nslices)
            (let ((z (if (= cube 1) 0 sl))
                  (fc (if (= cube 1) sl 0))
                  (sbase (+ base (* sl slice-stride))))
              (declare (type u32 z sbase) (type u8 fc))
              (dotimes (by bh)
                (let ((row-off (+ sbase (* by 4 stride))))
                  (declare (type u32 row-off))
                  (dotimes (bx bw)
                    (let* ((ea (nxsw-bc-block-ea u bx by z fc))
                           (w0 (mx-read32 ea))
                           (w1 (mx-read32 (+ ea 4)))
                           (w2 (if (> bbytes 8) (mx-read32 (+ ea 8)) 0))
                           (w3 (if (> bbytes 8) (mx-read32 (+ ea 12)) 0)))
                      (declare (type u64 ea) (type u32 w0 w1 w2 w3))
                      (present::sw-bc-decode-block-words codec w0 w1 w2 w3 present::*sw-bc-pool* (+ row-off (* bx 4)) stride)))))))
          (setq present::*sw-bc-cache-misses* (+ present::*sw-bc-cache-misses* 1)
                present::*sw-bc-blocks-decoded* (+ present::*sw-bc-blocks-decoded* (* nslices bw bh)))
          (setf (aref present::*sw-tx-bc-base* u) base
                (aref present::*sw-tx-bc-stride* u) stride
                (aref present::*sw-tx-bc-slice* u) slice-stride
                (aref present::*sw-tx-bc-valid* u) 1)))))
  nil)

(defun present:present-sw-bc-prepare ()
  "decode all active Switch BC1..BC5/BC7 texture units once before CPU tile workers run"
  (dotimes (u 32) (nxsw-bc-prepare-unit u))
  nil)

(defun present:present-sw-texel-value (u level x y z face)
  "unit U's texel in the GPU's address space, an sRGB one as linear light"
  (declare (type u8 u level face) (type u32 x y z))
  (let* ((codec (aref present::*sw-tx-codec* u))
         (kind (aref present::*sw-tx-kind* u))
         (cube (if (or (= kind (gfx-code texture-kind cube)) (= kind (gfx-code texture-kind cube-shadow))) 1 0))
         (v 0))
    (declare (type u8 codec kind cube) (type (unsigned-byte 128) v))
    ;; no memory, as a header of nothing but 0 has none: a texel of 0
    (when (= (aref *nxsw-tx-level* (+ (* 16 u) level)) 0) (return-from present:present-sw-texel-value (vec4-bits 0 0 0 0)))
    (if (and (= level 0) (= (aref present::*sw-tx-bc-valid* u) 1))
        (let* ((sl (if (= cube 1) face z))
               (w (aref present::*sw-bc-pool* (+ (aref present::*sw-tx-bc-base* u)
                                                 (* sl (aref present::*sw-tx-bc-slice* u))
                                                 (* y (aref present::*sw-tx-bc-stride* u))
                                                 x))))
          (declare (type u32 sl w))
          (setq v (present::sw-bc-word-to-vec4 codec w)))
        (let* ((comps (aref *nxsw-tx-comps* u))
               (bx (if (= codec 0) x (ash x -2))) (by (if (= codec 0) y (ash y -2)))
               (lh (max 1 (ash (aref present::*sw-tx-height* u) (- level)))) (ld (max 1 (ash (aref present::*sw-tx-depth* u) (- level))))
               (wb (mx-tex-row-bytes comps (max 1 (ash (aref present::*sw-tx-width* u) (- level))))) (rows (mx-tex-block-rows comps lh))
               (bytes (mx-tex-bytes comps))
               (ea (+ (aref *nxsw-tx-level* (+ (* 16 u) level)) (* face (aref *nxsw-tx-face* u))
                      (if (= (aref *nxsw-tx-bl* u) 1)
                          (mx-bl-offset (* bx bytes) by z wb rows (mx-mip-bh (aref *nxsw-tx-bh* u) rows level)
                                        (mx-mip-bd (aref *nxsw-tx-bd* u) ld level))
                          (+ (* (+ (* z rows) by) (aref present::*sw-tx-pitch* u)) (* bx bytes))))))
          (declare (type u32 comps bx by lh ld wb rows bytes) (type u64 ea))
          (setq v (case codec
                    (0 (nxsw-depth-channels comps ea (nxsw-texel (aref present::*sw-tx-format* u) ea)))
                    (1
                      (present::sw-rgba8 (bc1-texel (mx-read32 ea) (mx-read32 (+ ea 4)) (logand x 3) (logand y 3))))
                    (2
                      (present::sw-rgba8 (bc2-texel-words (mx-read32 ea) (mx-read32 (+ ea 4)) (mx-read32 (+ ea 8))
                                                          (mx-read32 (+ ea 12)) (logand x 3) (logand y 3))))
                    (3
                      (present::sw-rgba8 (bc3-texel-words (mx-read32 ea) (mx-read32 (+ ea 4)) (mx-read32 (+ ea 8))
                                                          (mx-read32 (+ ea 12)) (logand x 3) (logand y 3))))
                    (4
                      (present::sw-bc-word-to-vec4 4 (bc4-unorm-texel (mx-read32 ea) (mx-read32 (+ ea 4)) (logand x 3) (logand y 3))))
                    (5
                      (present::sw-bc-word-to-vec4 5 (bc4-snorm-texel (mx-read32 ea) (mx-read32 (+ ea 4)) (logand x 3) (logand y 3))))
                    (6
                      (present::sw-bc-word-to-vec4 6 (bc5-unorm-texel (mx-read32 ea) (mx-read32 (+ ea 4))
                                                                      (mx-read32 (+ ea 8)) (mx-read32 (+ ea 12))
                                                                      (logand x 3) (logand y 3))))
                    (7
                      (present::sw-bc-word-to-vec4 7 (bc5-snorm-texel (mx-read32 ea) (mx-read32 (+ ea 4))
                                                                      (mx-read32 (+ ea 8)) (mx-read32 (+ ea 12))
                                                                      (logand x 3) (logand y 3))))
                    (t
                      (present::sw-rgba8 (bc7-texel (mx-read32 ea) (mx-read32 (+ ea 4))
                                                    (mx-read32 (+ ea 8)) (mx-read32 (+ ea 12))
                                                    (logand x 3) (logand y 3))))))))
    (let ((srgb (aref *nxsw-tx-srgb* u)))
      (declare (type u8 srgb))
      (macrolet ((channel (k) `(if (logbitp ,k srgb) (shade-srgb-decode (vec4-ref v ,k)) (vec4-ref v ,k))))
        (if (= srgb 0) v (vec4-bits (channel 0) (channel 1) (channel 2) (vec4-ref v 3)))))))

(defun core::shade-tex-sample (k handle dim lod-kind flags x y z ref lod)
  "component K of the texture that HANDLE names; an array's and a depth compare's are not sampled yet (0)"
  (declare (type u8 k dim lod-kind flags) (type u32 handle x y z ref lod) (ignorable ref))
  (when (/= flags 0) (present::sw-note (par-worker) present::+sw-r-tex-op+) (return-from core::shade-tex-sample 0))
  (let ((m (* 12 (par-worker))) (u 32))
    (declare (type u32 m u))
    (unless (and (= (aref *nxsw-memo* (+ m 7)) 1) (= (aref *nxsw-memo* m) handle) (= (aref *nxsw-memo* (1+ m)) x)
                 (= (aref *nxsw-memo* (+ m 2)) y) (= (aref *nxsw-memo* (+ m 3)) z) (= (aref *nxsw-memo* (+ m 4)) lod)
                 (= (aref *nxsw-memo* (+ m 5)) lod-kind) (= (aref *nxsw-memo* (+ m 6)) dim))
      (dotimes (i 32)
        (when (and (= (aref present::*sw-tx-on* i) 1) (= (aref *nxsw-tx-handle* i) handle)) (setq u i) (return)))
      (when (= u 32) (present::sw-note (par-worker) present::+sw-r-tex-op+) (return-from core::shade-tex-sample 0))
      (let ((v (present:present-sw-sample-3d u (bits-f32 x) (if (= dim (gfx-code shade-dim dim-1d)) 0.5 (bits-f32 y))   ; the middle of the one row
                                             (bits-f32 z)
                                             lod-kind lod (vec4-bits 0 0 0 0) (vec4-bits 0 0 0 0))))
        (declare (type (unsigned-byte 128) v))
        (setf (aref *nxsw-memo* m) handle (aref *nxsw-memo* (1+ m)) x (aref *nxsw-memo* (+ m 2)) y (aref *nxsw-memo* (+ m 3)) z
              (aref *nxsw-memo* (+ m 4)) lod (aref *nxsw-memo* (+ m 5)) lod-kind (aref *nxsw-memo* (+ m 6)) dim
              (aref *nxsw-memo* (+ m 7)) 1)
        (dotimes (c 4) (setf (aref *nxsw-memo* (+ m 8 c)) (vec4-ref v c)))))
    (aref *nxsw-memo* (+ m 8 k))))

;;; ---- swshade.lisp hooks ----------------------------------------------------------------------------

(defun present:present-sw-program-begin (gfx)
  "Prepare active Maxwell Vertex and Fragment programs for swraster."
  (declare (type gfx gfx))
  (setq *nxsw-vs-prefix* (gs program (gfx-code shade-stage vertex) prefix)
        *nxsw-vs-code* (gs program (gfx-code shade-stage vertex) identity)
        *nxsw-fs-code* (gs program (gfx-code shade-stage fragment) identity)
        *nxsw-region* 0)
  (when (or (= *nxsw-vs-code* 0) (= *nxsw-fs-code* 0))
    (return-from present:present-sw-program-begin 0))
  (setq present:*sw-varying-mask* #x7FFF
        present:*sw-fs-kills* 1
        present:*sw-fs-writes-depth* 0)
  (let ((flat (= (gs raster shade-model) (gfx-code shade-model flat))))
    (dotimes (k 16)
      (setf (aref present:*sw-varying-interp* k)
            (if (and flat (< k 4)) (gfx-code shade-interp flat) (gfx-code shade-interp smooth))))
    (dotimes (k 15)
      (let ((m (ldb (byte 8 0) (ash (mx-read32 (+ *nxsw-fs-code* (logandc2 (+ (nxsw-imap-byte) k) 3))) (- (* 8 (logand k 3)))))))
        (declare (type u32 m))
        (dotimes (c 4)
          (let ((how (logand (ash m (- (* 2 c))) 3)))
            (declare (type u32 how))
            (setf (aref *nxsw-fs-imap* (+ (* 4 k) c)) how)
            (when (= how 1) (setf (aref present:*sw-varying-interp* k) (gfx-code shade-interp flat)))
            (when (= how 3) (setf (aref present:*sw-varying-interp* k) (gfx-code shade-interp noperspective))))))))
  (nxsw-load-stage-cbs gfx 0)
  (dotimes (u 32) (setf (gs texture u enable) 0))
  (present::sw-tx-handle-reset)
  (nxsw-textures-drop)
  (nxsw-textures-take gfx *nxsw-vs-code* 0 28 4 (if (= *nxsw-vs-prefix* 0) 0 (nxsw-textures-take gfx *nxsw-vs-prefix* 0 28 4 0)))
  (present::present-sw-programs-ready)
  1)

(defun present:present-sw-pixels-begin (gfx)
  "the pixel program's constants and textures in the place of the vertex program's: the lanes read one bank array"
  (declare (type gfx gfx))
  (nxsw-load-stage-cbs gfx 4)
  (dotimes (u 28) (setf (gs texture u enable) 0))
  (nxsw-textures-drop)
  (let ((used (nxsw-textures-take gfx *nxsw-fs-code* 4 0 28 0))
        (tcs-code (gs program (gfx-code shade-stage tess-control) identity))
        (tes-code (gs program (gfx-code shade-stage tess-eval) identity))
        (gs-code (gs program (gfx-code shade-stage geometry) identity)))
    (declare (type u32 used) (type u64 tcs-code tes-code gs-code))
    (when (and (/= tcs-code 0) (< used 28))
      (incf used (nxsw-textures-take gfx tcs-code 1 used (- 28 used) 0)))
    (when (and (/= tes-code 0) (< used 28))
      (incf used (nxsw-textures-take gfx tes-code 2 used (- 28 used) 0)))
    (when (and (/= gs-code 0) (< used 28))
      (nxsw-textures-take gfx gs-code 3 used (- 28 used) 0)))
  nil)

(defun present:present-sw-texture-back (u)
  "a texture over a target that the rasterizer drew: its pixels do not go back into the GPU's address space yet"
  (declare (type u32 u))
  (let ((at (aref *nxsw-tx-level* (* 16 u))))
    (declare (type u64 at))
    (dotimes (i present::+sw-surfaces+)
      (when (and (= (aref present::*sw-sf-used* i) 1) (= (aref present::*sw-sf-dirty* i) 1)
                 (= (aref present::*sw-sf-address* i) at) (mx-say-once 63))
        (host-write-string "nx: a texture over a target that was drawn on the CPU: its pixels are not in the memory yet") (host-newline))))
  nil)

(defun present:present-sw-vertex (gfx w v)
  "Run Maxwell VertexA (optional) + VertexB for vertex V on worker W."
  (declare (type gfx gfx) (type u32 w v))
  (let* ((lane (aref *nxsw-lanes* w))
         (ain (isa.nvsass::sm53-ain lane))
         (aout (isa.nvsass::sm53-aout lane)))
    (dotimes (i 256) (setf (aref ain i) 0 (aref aout i) 0))
    ;; Initialize unwritten clip position.w = 1.0f (#x3F800000) and generic varyings
    ;; per Maxwell SET_ATTRIBUTE_DEFAULT before VertexA/VertexB (keeping aout intact).
    (setf (aref aout 31) #x3F800000)
    (when (/= (mxf :3d set-attribute-default generic-vector (reg-3d *nxsw-ch* set-attribute-default)) 0)
      (dotimes (k 15) (setf (aref aout (+ 32 (* 4 k) 3)) #x3F800000)))
    (setf (aref (isa.nvsass::sm53-sv lane) #x21) v)
    (dotimes (i 16)
      (when (= (gs vertex-attribute i enable) 1)
        (let* ((b (gs vertex-attribute i binding))
               (stride (gs vertex-binding b stride))
               (f (gs vertex-buffer b frequency))
               (e (if (> f 1) (if (= (gs vertex-buffer b modulo) 1) (mod v f) (floor v f)) v))
               (ea (+ (gs vertex-buffer b address) (gs vertex-attribute i offset) (* stride e))))
          (declare (type u8 b) (type u32 stride f e) (type u64 ea))
          (nxsw-attr-load (gs vertex-attribute i format) ea ain (+ 32 (* 4 i))))))
    (when (/= *nxsw-vs-prefix* 0)
      (nxsw-run-sm53 lane *nxsw-vs-prefix* *nxsw-region* 1))
    (nxsw-run-sm53 lane *nxsw-vs-code* *nxsw-region* 1)
    ;; Clip position at aout[#x70..#x7C] (words 28..31) -> sw-vs-out slot 0
    (dotimes (c 4)
      (setf (present:sw-vs-out w 0 c) (bits-f32 (aref aout (+ 28 c)))))
    ;; Generic varyings at aout[#x80..] (words 32..91) -> sw-vs-out slots 1..15
    (dotimes (k 15)
      (dotimes (c 4)
        (setf (present:sw-vs-out w (1+ k) c) (bits-f32 (aref aout (+ 32 (* 4 k) c)))))))
  nil)

(defun present:present-sw-fragment (w)
  "Run Maxwell Fragment program on worker W -> 1, or 0 if killed."
  (declare (type u32 w))
  (let* ((lane (aref *nxsw-lanes* w))
         (ain (isa.nvsass::sm53-ain lane))
         (r (isa.nvsass::sm53-r lane)))
    (dotimes (i 256) (setf (aref ain i) 0))
    ;; gl_FragCoord at ain[#x70..#x7C] (words 28..31)
    (setf (aref ain 28) (f32-bits (present:sw-fs-x w))
          (aref ain 29) (f32-bits (present:sw-fs-y w))
          (aref ain 30) (f32-bits (present:sw-fs-z w))
          (aref ain 31) (f32-bits (present:sw-fs-w w)))
    ;; Generic varyings 0..14 at ain[#x80..] (words 32..91)
    (dotimes (k 15)
      (dotimes (c 4)
        (let ((v (present:sw-fs-in w k c)))
          (declare (type single-float v))
          (setf (aref ain (+ 32 (* 4 k) c))
                (f32-bits (if (= (aref *nxsw-fs-imap* (+ (* 4 k) c)) 2) (* v (present:sw-fs-w w)) v))))))
    ;; Front-facing at ain[#x3FC] (word 255)
    (setf (aref ain 255) (if (= (present:sw-fs-facing w) 1) #xFFFFFFFF 0))
    (nxsw-run-sm53 lane *nxsw-fs-code* *nxsw-region* 0)
    (when (= (isa.nvsass::sm53-killed lane) 1)
      (return-from present:present-sw-fragment 0))
    ;; Colour outputs in R[4*tg + 0..3]
    (dotimes (tg 4)
      (dotimes (c 4)
        (setf (present:sw-fs-out w tg c) (bits-f32 (aref r (+ (* 4 tg) c)))))))
  1)

;;; ---- Maxwell events (the display: swshow.lisp) ----------------------------------------------------------

(defmacro nxsw-comp-launch (p ch)
  (let ((sym (find-symbol "MX-COMP-LAUNCH" :dev.gpu.nvgpu)))
    (if sym `(,sym ,p ,ch) 'nil)))

(defun mx-event (ch kind)
  "Forward Switch 3D and compute engine events to the shared swraster / compute-3D presenter."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (cond ((= kind +mx-event-launch+) (nxsw-comp-launch p ch))
          ((= (present:pr-open p) 1)
           (setq *nxsw-ch* ch)
           (cond ((= kind +mx-event-clear+) (present:present-sw-clear *mx-gfx*))
                 ((= kind +mx-event-draw+) (present:present-sw-draw *mx-gfx*))
                 ((= kind +mx-event-draw-texture+) (present:present-sw-draw *mx-gfx*))))))
  nil)

(defun present:present-pair-summary ()
  "Print Switch swraster presenter summary on close."
  (host-write-string "present: NVGPU on swraster: flips ") (host-write-udec *nxsw-flips*)
  (host-write-string ", shown from guest memory ") (host-write-udec *nxsw-shown-guest*)
  (host-newline)
  (present::present-sw-gpu-summary))
