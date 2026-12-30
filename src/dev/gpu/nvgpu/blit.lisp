;;;; blit.lisp - the 2D engine's blit from memory, done in guest memory via DEFISA NV2D-BLIT.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/maxwell/fermi2d.c (f2d_surface, f2d_plane, f2d_sample,
;;;; f2d_float_format, f2d_blit_memory, f2d_fixed, f2d_config, f2d_blit) and
;;;; tests/support/fermi2d_ref.c (blit_mem_ref, convert_pixel) ([SCARLETNX]), which are ported from
;;;; Eden (src/video_core/engines/fermi_2d.cpp, sw_blitter/blitter.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2022 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; PIXELS_FROM_MEMORY_SRC_Y0_INT ([OPENGPUDOC] cl902d.h) starts a blit over the destination
;;;; rectangle (SET_PIXELS_FROM_MEMORY_DST_X0/_Y0/_WIDTH/_HEIGHT) clipped to the destination
;;;; surface. Source column x is floor(SRC_X0 + (x - DST_X0 + 1/2) * DU_DX) clamped to [0, SW-1]
;;;; (half a step back for CORNER origin), computed exactly in 2^-33 units; rows use DV_DY. Blits
;;;; with |step| >= 256, |origin| >= 2^25, or destination coords >= 2^20 are refused (bounding all
;;;; intermediate positions below 2^63).
;;;;
;;;; Surfaces are pitch linear or block linear (gob.lisp's MX-BL-YZ/MX-BL-X/MX-BL-SIZE); a block
;;;; linear destination with depth > 1 selects 3D slice LAYER, while depth <= 1 offsets by LAYER
;;;; slices; the source slice is always 0. Same-format pixels copy raw bytes; differing formats
;;;; convert through canonical RGBA32F (src/core/texfmt.lisp) via DEFINE-MX-BLIT-CONVERSIONS.
;;;; Per-row Y/Z setup and per-pixel X sampling/addressing/transfer are declared as DEFISA NV2D-BLIT
;;;; instructions. Unsized/unconvertible formats are refused; bilinear sampling falls back to
;;;; nearest (said once); every SET_OPERATION is a copy.

(in-package :dev.gpu.nvgpu)

(declaim (type (unsigned-byte 64) *mx-blits* *mx-blits-gpu* *mx-blit-pixels* *mx-blits-unconverted*))
(defparameter *mx-blits* 0)             ; blits done
(defparameter *mx-blits-gpu* 0)         ; blits offloaded GPU-to-GPU via core:gfx copy-image
(defparameter *mx-blit-pixels* 0)       ; pixels written
(defparameter *mx-blits-unconverted* 0) ; blits between formats not described: nothing written

(defconstant +mx-blit-step-max+ (ash 1 40))   ; |DU_DX|, |DV_DY| below 256 pixels (2^-32 units)
(defconstant +mx-blit-origin-max+ (ash 1 57)) ; |SRC_X0|, |SRC_Y0| below 2^25 pixels
(defconstant +mx-blit-coord-max+ (ash 1 20))  ; the destination's coordinates and sizes

(declaim (type (simple-array (unsigned-byte 32) (4)) *mx-blit-px*))
(defparameter *mx-blit-px* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)) ; r g b a, f32 bits

(defmacro mx-2d-fixed (ch lo hi)
  "signed 32.32 fixed-point value from 2D _FRAC and _INT registers (units of 2^-32)"
  `(sext 64 (logior (ash (reg-2d ,ch ,hi) 32) (reg-2d ,ch ,lo))))

(defmacro mx-blit-oob (v lim) `(or (>= ,v ,lim) (<= ,v (- ,lim))))

(defmacro mx-blit-read (bits at)
  (ecase bits
    (8 `(mx-read8 ,at))
    (16 `(let ((a ,at)) (logior (mx-read8 a) (ash (mx-read8 (+ a 1)) 8))))
    (32 `(mx-read32 ,at))))

(defmacro mx-blit-write (bits at value)
  (ecase bits
    (8 `(mx-write8-raw ,at ,value))
    (16 `(let ((a ,at) (v ,value)) (mx-write8-raw a (logand v #xFF)) (mx-write8-raw (+ a 1) (ash v -8))))
    (32 `(mx-write32-raw ,at ,value))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mx-blit-texfmts ()
    (loop for (nil code) in (mx-header-values :2d 'set-src-format 'v)
          for e = (find-if (lambda (e) (and (eq (second e) :color) (= (third e) code))) *mx-gfx-texfmts*)
          when e collect (list code (texfmt-find (first e)))))

  (defun mx-blit-load-channels (tf)
    (loop for c in (tf-channels tf) for k from 0
          collect (if (and (symbolp c) (not (member (symbol-name c) '("R" "G" "B" "A") :test #'string=)))
                      (if (= k 3) 1 0) c)))

  (defun mx-blit-store-channels (tf)
    (loop for c in (tf-channels tf)
          collect (if (and (symbolp c) (member (char (symbol-name c) 0) '(#\Z #\O))) 1 c)))

  (defun mx-blit-pad (name) (if (char= (char (symbol-name name) 0) #\O) -1 0))

  (defun mx-blit-fmt-class-of (tf)
    "Classify color texfmt TF for GPU blit compatibility:
     bits 0..1: 1 = norm/float/srgb, 2 = uint, 3 = sint, 0 = unsupported;
     bit 2 (+4): format has X/Z/O/V padding channels (restricted to sfmt == dfmt)."
    (let ((cls 0) (pad 0))
      (dolist (fld (texfmt-fields tf))
        (let ((nm (symbol-name (first fld)))
              (k  (symbol-name (third fld))))
          (cond ((member nm '("R" "G" "B" "A") :test #'string=)
                 (let ((c (cond ((member k '("UNORM" "SNORM" "SFLOAT" "UFLOAT" "SRGB") :test #'string=) 1)
                                ((string= k "UINT") 2)
                                ((string= k "SINT") 3)
                                (t 0))))
                   (cond ((= c 0) (return-from mx-blit-fmt-class-of 0))
                         ((= cls 0) (setq cls c))
                         ((/= cls c) (return-from mx-blit-fmt-class-of 0)))))
                ((member (char nm 0) '(#\X #\Z #\O #\V))
                 (setq pad 4)))))
      (if (= cls 0) 0 (logior cls pad)))))

(defmacro define-mx-blit-conversions ()
  "MX-BLIT-LOAD, MX-BLIT-STORE, MX-BLIT-LOADS, MX-BLIT-STORES and MX-BLIT-FMT-CLASS over the 2D/color formats"
  (let ((loads nil) (stores nil) (cls-lists (make-array 8 :initial-element nil)))
    (loop for (code tf) in (mx-blit-texfmts)
          do (let ((l (texfmt-load-form tf (lambda (bits off) `(mx-blit-read ,bits (+ from ,off)))
                                        (lambda (k v) `(setf (aref px ,k) ,v))
                                        :channels (mx-blit-load-channels tf)))
                   (st (texfmt-store-form tf (lambda (k) `(aref px ,k))
                                          (lambda (bits off v) `(mx-blit-write ,bits (+ to ,off) ,v))
                                          :channels (mx-blit-store-channels tf) :pad #'mx-blit-pad)))
               (when l (push (list code l) loads))
               (when st (push (list code st) stores))))
    (dolist (e *mx-gfx-texfmts*)
      (when (eq (second e) :color)
        (let* ((code (third e))
               (tf (texfmt-find (first e)))
               (fc (if tf (mx-blit-fmt-class-of tf) 0)))
          (when (> fc 0)
            (pushnew code (aref cls-lists fc))))))
    `(progn
       (defun mx-blit-load (code from)
         (declare (type (unsigned-byte 32) code) (type (unsigned-byte 64) from))
         (let ((px *mx-blit-px*)) (case code ,@(reverse loads) (otherwise nil))) nil)
       (defun mx-blit-store (code to)
         (declare (type (unsigned-byte 32) code) (type (unsigned-byte 64) to))
         (let ((px *mx-blit-px*)) (case code ,@(reverse stores) (otherwise nil))) nil)
       (defun mx-blit-loads (code) (declare (type (unsigned-byte 32) code))
         (case code (,(mapcar #'first loads) 1) (otherwise 0)))
       (defun mx-blit-stores (code) (declare (type (unsigned-byte 32) code))
         (case code (,(mapcar #'first stores) 1) (otherwise 0)))
       (defun mx-blit-fmt-class (code)
         "Format class of color format CODE: bits 0..1 (1 = norm/float/srgb, 2 = uint, 3 = sint, 0 = unsupported); bit 2 = X/Z/O/V padding."
         (declare (type (unsigned-byte 32) code))
         (case code
           ,@(loop for fc from 1 below 8
                   for ks = (nreverse (aref cls-lists fc))
                   when ks collect `(,ks ,fc))
           (otherwise 0))))))

(define-mx-blit-conversions)

;; each destination format is the source format of its name (the source has one more, AY8)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (x (mx-values-of :2d 'set-dst-format 'v))
    (unless (member x (mx-values-of :2d 'set-src-format 'v) :test #'equal)
      (error "the 2D destination format ~A is not a source format" x))))

;;; ---- the blit's row and pixel rules (DEFISA NV2D-BLIT) -------------------------------------------

(defmacro define-nv2d-blit-state (u64-fields u32-fields)
  `(progn
     (defstruct (nv2d-blit (:conc-name nb-))
       ,@(loop for f in u64-fields collect `(,f 0 :type u64))
       ,@(loop for f in u32-fields collect `(,f 0 :type u32)))
     (defregs nv2d-blit
       ,@(loop for f in u64-fields collect `(,f :width 64 :slot ,(intern (format nil "NB-~A" f) :dev.gpu.nvgpu)))
       ,@(loop for f in u32-fields collect `(,f :width 32 :slot ,(intern (format nil "NB-~A" f) :dev.gpu.nvgpu))))))

(define-nv2d-blit-state
  (dbase sbase dyz syz u0 v0 du2 dv2)
  (sw shh dsh bs bd sfmt dfmt spitch dpitch swb dwb dz sbh sbd dbh dbd x y))

(defisa nv2d-blit :width 4 :state nv2d-blit
  :doc "2D engine blit stages: stage (0 row, 1 pixel), dst-pitch, src-pitch, same-format")

(defmacro nb-sample (origin step coord limit)
  `(let ((pos (+ (sext 64 (reg ,origin)) (* (the s64 (reg ,coord)) (sext 64 (reg ,step))))))
     (declare (type s64 pos))
     (if (<= pos 0) 0 (min (- (reg ,limit) 1) (ash pos -33)))))

(defmacro nb-with-pixel ((from to) &body body)
  `(let* ((sx (nb-sample u0 du2 x sw))
          (,from (wrap 64 (+ (reg syz) (if (= sp 1) (* sx (reg bs)) (mx-bl-x (* sx (reg bs)) (reg sbh) (reg sbd))))))
          (,to (wrap 64 (+ (reg dyz) (if (= dp 1) (* (reg x) (reg bd)) (mx-bl-x (* (reg x) (reg bd)) (reg dbh) (reg dbd)))))))
     (declare (type u32 sx) (type u64 ,from ,to))
     ,@body))

(definsn nv2d-blit blit-row "0 dp:1 sp:1 -"
  (:doc "sample source row SY for destination row Y and compute DST/SRC row bases")
  (let ((sy (nb-sample v0 dv2 y shh)))
    (declare (type u32 sy))
    (set-reg dyz (wrap 64 (+ (reg dbase) (if (= dp 1) (* (the u64 (reg y)) (reg dpitch))
                                             (mx-bl-yz (reg y) (reg dz) (reg dwb) (reg dsh) (reg dbh) (reg dbd))))))
    (set-reg syz (wrap 64 (+ (reg sbase) (if (= sp 1) (* (the u64 sy) (reg spitch))
                                             (mx-bl-yz sy 0 (reg swb) (reg shh) (reg sbh) (reg sbd))))))))

(definsn nv2d-blit blit-pixel-copy "1 dp:1 sp:1 1"
  (:doc "sample source column SX, compute pixel addresses, and copy raw bytes (same format)")
  (nb-with-pixel (from to)
    (dotimes (k (reg bs)) (mx-write8-raw (+ to k) (mx-read8 (+ from k))))))

(definsn nv2d-blit blit-pixel-conv "1 dp:1 sp:1 0"
  (:doc "sample source column SX, compute pixel addresses, and convert via canonical RGBA32F")
  (nb-with-pixel (from to)
    (mx-blit-load (reg sfmt) from) (mx-blit-store (reg dfmt) to)))

(define-executor nv2d-blit-step nv2d-blit)
(defvar *mx-blit* (make-nv2d-blit))
(declaim (type nv2d-blit *mx-blit*))

(defmacro mx-blit-span (ch side bpp)
  "the byte span of SIDE (\"SRC\" or \"DST\")'s active layer/plane"
  (flet ((r (n) (intern (format nil "SET-~A-~A" side n) :dev.gpu.nvgpu)))
    `(let ((w (reg-2d ,ch ,(r "WIDTH"))) (h (reg-2d ,ch ,(r "HEIGHT"))))
       (declare (type (unsigned-byte 32) w h))
       (if (mx-is :2d ,(r "MEMORY-LAYOUT") v pitch (reg-2d ,ch ,(r "MEMORY-LAYOUT")))
           (* (max 1 h) (max (* w ,bpp) (reg-2d ,ch ,(r "PITCH"))))
           (let ((blk (reg-2d ,ch ,(r "BLOCK-SIZE")))
                 (z (if (and ,(string= side "DST") (> (reg-2d ,ch set-dst-depth) 1)) (reg-2d ,ch set-dst-layer) 0)))
             (declare (type (unsigned-byte 32) blk z))
             (mx-bl-size (* w ,bpp) h (+ z 1) (mxf :2d set-dst-block-size height blk)
                         (mxf :2d set-dst-block-size depth blk)))))))

(defun mx-blit (ch)
  "the blit of channel CH's 2D registers"
  (declare (type (unsigned-byte 32) ch))
  (let* ((sfmt (mxf :2d set-src-format v (reg-2d ch set-src-format)))
         (dfmt (mxf :2d set-dst-format v (reg-2d ch set-dst-format)))
         (bs (mx-color-bytes sfmt)) (bd (mx-color-bytes dfmt))
         (dx0 (sext 32 (reg-2d ch set-pixels-from-memory-dst-x0)))
         (dy0 (sext 32 (reg-2d ch set-pixels-from-memory-dst-y0)))
         (dw (sext 32 (reg-2d ch set-pixels-from-memory-dst-width)))
         (dh (sext 32 (reg-2d ch set-pixels-from-memory-dst-height)))
         (du (mx-2d-fixed ch set-pixels-from-memory-du-dx-frac set-pixels-from-memory-du-dx-int))
         (dv (mx-2d-fixed ch set-pixels-from-memory-dv-dy-frac set-pixels-from-memory-dv-dy-int))
         (sx0 (mx-2d-fixed ch set-pixels-from-memory-src-x0-frac set-pixels-from-memory-src-x0-int))
         (sy0 (mx-2d-fixed ch set-pixels-from-memory-src-y0-frac pixels-from-memory-src-y0-int))
         (mode (reg-2d ch set-pixels-from-memory-sample-mode))
         (corner (mx-is :2d set-pixels-from-memory-sample-mode origin corner mode))
         (sw (reg-2d ch set-src-width)) (shh (reg-2d ch set-src-height))
         (dsw (reg-2d ch set-dst-width)) (dsh (reg-2d ch set-dst-height)))
    (declare (type (unsigned-byte 32) sfmt dfmt bs bd mode sw shh dsw dsh)
             (type (signed-byte 64) dx0 dy0 dw dh du dv sx0 sy0))
    (cond ((or (<= dw 0) (<= dh 0) (= sw 0) (= shh 0)) nil)
          ((or (= bs 0) (= bd 0))
           (when (mx-say-once 44)
             (say 0 "maxwell: a 2D blit of a format the class header does not size is refused: nothing is written"))
           (setq *mx-refused* (+ *mx-refused* 1)))
          ((not (or (= sfmt dfmt) (and (= (mx-blit-loads sfmt) 1) (= (mx-blit-stores dfmt) 1))))
           (setq *mx-blits-unconverted* (+ *mx-blits-unconverted* 1))
           (when (mx-say-once 42)
             (say 0 "maxwell: a 2D blit from format 0x" (hex sfmt 2) " to 0x" (hex dfmt 2)
                  " has no conversion: a format has no texel format, or no store: nothing is written")))
          ((or (mx-blit-oob du +mx-blit-step-max+) (mx-blit-oob dv +mx-blit-step-max+)
               (mx-blit-oob sx0 +mx-blit-origin-max+) (mx-blit-oob sy0 +mx-blit-origin-max+)
               (mx-blit-oob dx0 +mx-blit-coord-max+) (mx-blit-oob dy0 +mx-blit-coord-max+)
               (>= dsw +mx-blit-coord-max+) (>= dsh +mx-blit-coord-max+))
           (mx-refuse-once 2))
          (t
           (let* ((x0 (max dx0 0)) (y0 (max dy0 0)) (x1 (min (+ dx0 dw) dsw)) (y1 (min (+ dy0 dh) dsh))
                  (u0 (+ (- (* 2 sx0) (if corner du 0)) (* (+ (* -2 dx0) 1) du)))
                  (v0 (+ (- (* 2 sy0) (if corner dv 0)) (* (+ (* -2 dy0) 1) dv)))
                  (dp (if (mx-is :2d set-dst-memory-layout v pitch (reg-2d ch set-dst-memory-layout)) 1 0))
                  (sp (if (mx-is :2d set-src-memory-layout v pitch (reg-2d ch set-src-memory-layout)) 1 0))
                  (dblk (reg-2d ch set-dst-block-size)) (sblk (reg-2d ch set-src-block-size))
                  (dbh (mxf :2d set-dst-block-size height dblk)) (sbh (mxf :2d set-src-block-size height sblk))
                  (ddeep (> (reg-2d ch set-dst-depth) 1)) (sdeep (> (reg-2d ch set-src-depth) 1))
                  (dlayer (reg-2d ch set-dst-layer)) (dwb (* dsw bd)) (swb (* sw bs))
                  (daddr (mx-addr (reg-2d ch set-dst-offset-upper) (reg-2d ch set-dst-offset-lower)))
                  (dbase (if (and (= dp 0) (not ddeep) (/= dlayer 0))
                             (wrap 64 (+ daddr (* (mx-bl-size dwb dsh 1 dbh 0) dlayer))) daddr))
                  (sbase (mx-addr (reg-2d ch set-src-offset-upper) (reg-2d ch set-src-offset-lower))))
             (declare (type (signed-byte 64) x0 y0 x1 y1 u0 v0) (type (unsigned-byte 64) daddr dbase sbase)
                      (type u32 dp sp dblk sblk dbh sbh dlayer dwb swb))
             (when (and (< x0 x1) (< y0 y1))
               (let* ((b *mx-blit*)
                      (sspan (mx-blit-span ch "SRC" bs))
                      (dspan (mx-blit-span ch "DST" bd))
                      (dw-r (- x1 x0)) (dh-r (- y1 y0))
                      (spitch (reg-2d ch set-src-pitch)) (dpitch (reg-2d ch set-dst-pitch))
                      (gpu-done 0))
                 (declare (type (unsigned-byte 64) sspan dspan)
                          (type (signed-byte 64) dw-r dh-r)
                          (type u32 spitch dpitch) (type u8 gpu-done))
                 (mx-i2m-flush-all)
                 ;; Try GPU-to-GPU fast path before forcing CPU readback (mx-before-read):
                 ;; supports 1:1, scaled, flipped (du<0 / dv<0), bilinear/nearest, format-converting, texcache-source,
                 ;; clean-dst subrect, and non-zero dlayer array-slice blits gated on compatible format class,
                 ;; exact/rational integer source rect bounds, non-deep 2D surfaces, and non-overlapping guest VA spans.
                 (let* ((linear (if (mx-is :2d set-pixels-from-memory-sample-mode filter bilinear mode) 1 0))
                        (sraw (mx-blit-fmt-class sfmt))
                        (draw (mx-blit-fmt-class dfmt))
                        (scls (logand sraw 3))
                        (dcls (logand draw 3))
                        (pad-ok (or (= sfmt dfmt) (= (logand (logior sraw draw) 4) 0)))
                        (flip-h (if (< du 0) 1 0))
                        (flip-v (if (< dv 0) 1 0)))
                   (declare (type u8 linear flip-h flip-v) (type u32 sraw draw scls dcls))
                   (when (and (/= du 0) (/= dv 0) (> scls 0) (= scls dcls) pad-ok
                              (or (= linear 0) (= scls 1))
                              (or (not corner)
                                  (and (= (abs du) #x100000000) (= (abs dv) #x100000000) (= linear 0)
                                       (= (logand sx0 #xFFFFFFFF) 0) (= (logand sy0 #xFFFFFFFF) 0)))
                              (not sdeep) (not ddeep) (or (= dlayer 0) (= dp 0))
                              (> sspan 0) (> dspan 0)
                              (or (and (= sbase dbase) (= dlayer 0) (= sspan dspan) (= sfmt dfmt) (= sp dp)
                                       (= sw dsw) (= shh dsh)
                                       (if (= sp 1) (= spitch dpitch) (= sbh dbh)))
                                  (and (/= sbase dbase)
                                       (not (and (< sbase (wrap 64 (+ dbase dspan)))
                                                 (< dbase (wrap 64 (+ sbase sspan))))))))
                     (let* ((sx0-base (if (and corner (< du 0)) (+ sx0 #x100000000) sx0))
                            (sy0-base (if (and corner (< dv 0)) (+ sy0 #x100000000) sy0))
                            (sx0-fp (+ sx0-base (* (- x0 dx0) du)))
                            (sx1-fp (+ sx0-base (* (- x1 dx0) du)))
                            (sy0-fp (+ sy0-base (* (- y0 dy0) dv)))
                            (sy1-fp (+ sy0-base (* (- y1 dy0) dv)))
                            (sx-i (ash (+ sx0-fp #x80000000) -32))
                            (sx-e (ash (+ sx1-fp #x80000000) -32))
                            (sy-i (ash (+ sy0-fp #x80000000) -32))
                            (sy-e (ash (+ sy1-fp #x80000000) -32))
                            (sx-lo (min sx-i sx-e))
                            (sx-hi (max sx-i sx-e))
                            (sy-lo (min sy-i sy-e))
                            (sy-hi (max sy-i sy-e))
                            (sw-r (- sx-hi sx-lo))
                            (sh-r (- sy-hi sy-lo))
                            (tol-x (max 1 dw-r))
                            (tol-y (max 1 dh-r))
                            (exact-rect (and (<= (abs (- sx0-fp (ash sx-i 32))) tol-x)
                                             (<= (abs (- sx1-fp (ash sx-e 32))) tol-x)
                                             (<= (abs (- sy0-fp (ash sy-i 32))) tol-y)
                                             (<= (abs (- sy1-fp (ash sy-e 32))) tol-y)
                                             (>= sx-lo 0) (>= sy-lo 0) (> sw-r 0) (> sh-r 0)
                                             (<= sx-hi sw) (<= sy-hi shh))))
                       (declare (type (signed-byte 64) sx0-base sy0-base sx0-fp sx1-fp sy0-fp sy1-fp
                                      sx-i sx-e sy-i sy-e sx-lo sx-hi sy-lo sy-hi sw-r sh-r tol-x tol-y))
                       (when exact-rect
                         (when (/= (mx-try-gpu-blit sbase dbase daddr sspan dspan sfmt dfmt sp dp sbh dbh spitch dpitch
                                                    sw shh dsw dsh (wrap 32 x0) (wrap 32 y0) (wrap 32 dw-r) (wrap 32 dh-r)
                                                    (wrap 32 sx-lo) (wrap 32 sy-lo) (wrap 32 sw-r) (wrap 32 sh-r)
                                                    dlayer linear flip-h flip-v)
                                   0)
                           (setq gpu-done 1)
                           (mx-bump-rt-gen)
                           (mx-stream-note-blit sbase dbase dspan)
                           (setq *mx-blits-gpu* (+ *mx-blits-gpu* 1)
                                 *mx-blit-pixels* (+ *mx-blit-pixels* (* dw-r dh-r))))))))
                 (when (= gpu-done 0)
                   (when (and (mx-is :2d set-pixels-from-memory-sample-mode filter bilinear mode) (mx-say-once 43))
                     (say 0 "maxwell: a 2D blit with the bilinear filter samples the nearest pixel, as ScarletNX's"))
                   (let ((row-op (logior (ash dp 2) (ash sp 1)))
                         (px-op (logior 8 (logior (ash dp 2) (ash sp 1)) (if (= sfmt dfmt) 1 0))))
                     (declare (type u32 row-op px-op))
                     (mx-before-read sbase sspan) (mx-before-read dbase dspan)
                     (setf (nb-dbase b) dbase (nb-sbase b) sbase
                           (nb-u0 b) (wrap 64 u0) (nb-v0 b) (wrap 64 v0)
                           (nb-du2 b) (wrap 64 (* 2 du)) (nb-dv2 b) (wrap 64 (* 2 dv))
                           (nb-sw b) sw (nb-shh b) shh (nb-dsh b) dsh (nb-bs b) bs (nb-bd b) bd
                           (nb-sfmt b) sfmt (nb-dfmt b) dfmt
                           (nb-spitch b) spitch (nb-dpitch b) dpitch
                           (nb-swb b) swb (nb-dwb b) dwb (nb-dz b) (if ddeep dlayer 0)
                           (nb-sbh b) sbh (nb-sbd b) (if sdeep (mxf :2d set-src-block-size depth sblk) 0)
                           (nb-dbh b) dbh (nb-dbd b) (if ddeep (mxf :2d set-dst-block-size depth dblk) 0))
                     (dotimes (j dh-r)
                       (setf (nb-y b) (wrap 32 (+ y0 j)))
                       (nv2d-blit-step b row-op)
                       (dotimes (i dw-r) (setf (nb-x b) (wrap 32 (+ x0 i))) (nv2d-blit-step b px-op)))
                     (mx-bump-rt-gen)
                     (mx-wrote dbase dspan) (mx-stream-note-blit sbase dbase dspan)
                     (setq *mx-blit-pixels* (+ *mx-blit-pixels* (* dw-r dh-r))))))))
           (setq *mx-blits* (+ *mx-blits* 1)))))
  nil)

(defmethod-mx :2d pixels-from-memory-src-y0-int (ch v i last) (mx-blit ch))

(defun mx-blit-reset ()
  "the blits' counts as at power on (maxwell-reset)"
  (setq *mx-blits* 0 *mx-blits-gpu* 0 *mx-blit-pixels* 0 *mx-blits-unconverted* 0)
  nil)
