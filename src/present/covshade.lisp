;;;; covshade.lisp - Vulkan coverage, alpha-to-coverage, modulation, and coverage-to-color helper shaders (lowered via core:grv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowered from host-neutral core:grv graphs (src/core/gfx/covshade.lisp) through
;;;; src/isel/grvspv.lisp + src/present/spvadapt.lisp, with multi-pass Vulkan coverage
;;;; orchestration (present-cov-draw).
;;;;
;;;; Cached SPIR-V fragment shaders and nearest sampler used by multi-pass
;;;; multisample / target-independent-rasterization (TIR) coverage accumulation
;;;; and resolve passes over PRESENT. Completely guest-agnostic: driven only by
;;;; bit-mask, 2x2 phase mask, colour-target numeric kinds, and resolve flags.

(in-package :present)

(defconstant +present-cov-mask-addr+ #x00F0000000000000)
(defconstant +present-cov-ct-base+   #x00F1000000000000)
(defconstant +present-cov-ct-step+   #x0001000000000000)

(defstruct (present-cov (:conc-name pcov-))
  (bit-keys (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (bit-mods (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (bit-count 0 :type (unsigned-byte 32))
  (res-keys (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (res-mods (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (32)))
  (res-count 0 :type (unsigned-byte 32))
  (sampler 0 :type (unsigned-byte 64))
  (tmp-imgs (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (4)))
  (sample-pos (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (64)))
  (mod-coeff (make-array 16 :element-type 'single-float :initial-element 0.0)
   :type (simple-array single-float (16)))
  (tmp-gfx (make-gfx) :type gfx))

(declaim (type present-cov *present-cov*))
(defparameter *present-cov* (make-present-cov))

(defun present-cov-open ()
  "reset cached coverage shader handles on presenter open (old device gone)"
  (let ((c *present-cov*))
    (setf (pcov-bit-count c) 0 (pcov-res-count c) 0 (pcov-sampler c) 0))
  nil)

(defun present-cov-close (p)
  "destroy cached coverage shader modules and nearest sampler on presenter close"
  (declare (type present p))
  (let ((c *present-cov*)
        (dev (pr-device p)))
    (declare (type (unsigned-byte 64) dev))
    (flet ((free-mod (h)
             (declare (type (unsigned-byte 64) h))
             (host-vk-destroy-shader-module dev h 0)))
      (gfx-clear-table i (pcov-bit-count c) (aref (pcov-bit-mods c) i) free-mod
                       ((aref (pcov-bit-mods c) i) (aref (pcov-bit-keys c) i)))
      (gfx-clear-table i (pcov-res-count c) (aref (pcov-res-mods c) i) free-mod
                       ((aref (pcov-res-mods c) i) (aref (pcov-res-keys c) i))))
    (unless (= (pcov-sampler c) 0)
      (vk-destroy-sampler dev (pcov-sampler c))
      (setf (pcov-sampler c) 0))
    (setf (pcov-bit-count c) 0 (pcov-res-count c) 0))
  nil)

(defun present-cov-sampler (p)
  "cached nearest clamp-to-edge sampler for coverage resolve OpImageFetch"
  (declare (type present p))
  (let ((c *present-cov*))
    (unless (= (pcov-sampler c) 0)
      (return-from present-cov-sampler (pcov-sampler c)))
    (let ((cg (pcov-tmp-gfx c)))
      (setf (gfx-ref cg sampler 0 mag-filter) (gfx-code filter nearest)
            (gfx-ref cg sampler 0 min-filter) (gfx-code filter nearest)
            (gfx-ref cg sampler 0 mipmap-mode) (gfx-code mipmap-mode nearest)
            (gfx-ref cg sampler 0 address-u) (gfx-code address-mode clamp-to-edge)
            (gfx-ref cg sampler 0 address-v) (gfx-code address-mode clamp-to-edge)
            (gfx-ref cg sampler 0 address-w) (gfx-code address-mode clamp-to-edge)
            (gfx-ref cg sampler 0 anisotropy) 1.0
            (gfx-ref cg sampler 0 compare-enable) 0
            (gfx-ref cg texture 0 unnormalized) 0)
      (let ((s (vk-emit-sampler *present-arena* (pr-device p) cg 0)))
        (declare (type (unsigned-byte 64) s))
        (vka-reset *present-arena*)
        (setf (pcov-sampler c) s)
        s))))

(declaim (type isa.spirv::spv-shader *present-cov-spv*))
(defvar *present-cov-spv* (isa.spirv::make-spv-shader))

(defun present-cov-emit-module (a device n)
  "emit N SPIR-V words from ISEL:*GS-WORDS* as a Vulkan shader module -> handle, or 0"
  (declare (type vk-arena a) (type (unsigned-byte 64) device) (type u32 n))
  (if (= n 0)
      0
      (let ((code (vk-alloc a "uint32_t" n)))
        (if (= (vka-overflow a) 1)
            0
            (progn
              (dotimes (i n)
                (vk-set a "uint32_t" (vk-elt "uint32_t" code i) (aref isel:*gs-words* i)))
              (vk-emit-shader-module a device code (* 4 n)))))))

(defun present-cov-bit-fs (p bit-mask phase-mask)
  "cached fragment shader lowered from core:cov-bit-fp-graph writing uvec4(BIT-MASK,0,0,0) on pixels in PHASE-MASK"
  (declare (type present p) (type (unsigned-byte 32) bit-mask phase-mask))
  (let* ((c *present-cov*) (pm (logand phase-mask #xF))
         (key (logior (logand bit-mask #xFFFF) (ash pm 16))))
    (declare (type (unsigned-byte 32) pm key))
    (dotimes (i (pcov-bit-count c))
      (when (= (aref (pcov-bit-keys c) i) key)
        (return-from present-cov-bit-fs (aref (pcov-bit-mods c) i))))
    (let ((sh *present-cov-spv*) (n 0))
      (declare (type u32 n))
      (when (= (cov-bit-fp-graph bit-mask pm) 1)
        (cov-bit-fp-iface (isa.spirv::sps-iface sh) pm)
        (setq n (isel:grvspv-compile-spvxl (gfx-code shade-stage fragment) sh isel:*gs-words*
                                           0 1 2 1 0 1 0 0 0 0 1 0 0))
        (when (> n 0)
          (setq n (present-spv-adapt-interface sh (gfx-code shade-stage fragment)
                                               (ash 1 16) 0 0 isel:*gs-words* n))))
      (let* ((ar *present-arena*)
             (h (prog1 (present-cov-emit-module ar (pr-device p) n)
                  (vka-reset ar))))
        (declare (type (unsigned-byte 64) h))
        (when (and (/= h 0) (< (pcov-bit-count c) 32))
          (let ((idx (pcov-bit-count c)))
            (declare (type (unsigned-byte 32) idx))
            (setf (aref (pcov-bit-keys c) idx) key
                  (aref (pcov-bit-mods c) idx) h
                  (pcov-bit-count c) (+ idx 1))))
        h))))

(defun present-cov-resolve-fs (p n-ct ct-kinds cov-to-col cov-ct)
  "cached resolve fragment shader lowered from core:cov-resolve-fp-graph"
  (declare (type present p) (type (unsigned-byte 32) n-ct ct-kinds cov-to-col cov-ct))
  (let* ((c *present-cov*)
         (key (logior n-ct (ash ct-kinds 4) (ash cov-to-col 12) (ash cov-ct 13))))
    (declare (type (unsigned-byte 64) key))
    (dotimes (i (pcov-res-count c))
      (when (= (aref (pcov-res-keys c) i) key)
        (return-from present-cov-resolve-fs (aref (pcov-res-mods c) i))))
    (let ((sh *present-cov-spv*) (n 0))
      (declare (type u32 n))
      (when (= (cov-resolve-fp-graph n-ct ct-kinds cov-to-col cov-ct) 1)
        (cov-resolve-fp-iface (isa.spirv::sps-iface sh) n-ct)
        (setq n (isel:grvspv-compile-spvxl (gfx-code shade-stage fragment) sh isel:*gs-words*
                                           0 1 2 1 0 1 0 0 0 0 1 0 0))
        (when (> n 0)
          (let ((akey (logior (ash (logand ct-kinds #xFF) 16)
                              (ash 1 32)
                              (ash (logand ct-kinds #xFF) 34))))
            (declare (type (unsigned-byte 64) akey))
            (setq n (present-spv-adapt-interface sh (gfx-code shade-stage fragment)
                                                 akey 0 (+ 1 (min 4 n-ct)) isel:*gs-words* n)))))
      (let* ((ar *present-arena*)
             (h (prog1 (present-cov-emit-module ar (pr-device p) n)
                  (vka-reset ar))))
        (declare (type (unsigned-byte 64) h))
        (when (and (/= h 0) (< (pcov-res-count c) 32))
          (let ((idx (pcov-res-count c)))
            (declare (type (unsigned-byte 32) idx))
            (setf (aref (pcov-res-keys c) idx) key
                  (aref (pcov-res-mods c) idx) h
                  (pcov-res-count c) (+ idx 1))))
        h))))

(defun present-cov-set-sample-pos (s q pos-byte)
  "record 4.4 subpixel position byte (sx | (sy << 4)) for sample S (0..15), 2x2 pixel quadrant Q (0..3)"
  (declare (type (unsigned-byte 32) s q pos-byte))
  (when (and (< s 16) (< q 4))
    (setf (aref (pcov-sample-pos *present-cov*) (+ (* s 4) q)) (logand pos-byte #xFF)))
  nil)

(defun present-cov-set-mod-coeff (idx val)
  "record coverage modulation table entry IDX (0..15) as single-float VAL"
  (declare (type (unsigned-byte 32) idx) (type single-float val))
  (when (< idx 16)
    (setf (aref (pcov-mod-coeff *present-cov*) idx) val))
  nil)

(defun present-cov-clear-ms-depth (p gfx zt-ms)
  "replicate depth/stencil clears across per-sample depth images 1..ZT-MS-1 when MS depth is bound"
  (declare (type present p) (type gfx gfx) (type (unsigned-byte 32) zt-ms))
  (let ((ds-mask (logand (gfx-ref gfx clear aspects) 6))
        (base-da (gfx-ref gfx depth-attachment address)))
    (declare (type (unsigned-byte 32) ds-mask) (type (unsigned-byte 64) base-da))
    (when (and (> zt-ms 1) (/= ds-mask 0) (/= base-da 0))
      (let ((cg (pcov-tmp-gfx *present-cov*)))
        (present-copy-gfx cg gfx)
        (setf (gfx-ref cg clear aspects) ds-mask)
        (loop for s of-type (unsigned-byte 32) from 1 below zt-ms
              do (setf (gfx-ref cg depth-attachment address) (logior base-da (ash s 44)))
                 (present-clear p cg)))))
  nil)

(defun present-cov-draw (p gfx vs fs ns zt-ms c2c cov-ct mod-mode mod-tab a2c a2o dith sm00 sm10 sm01 sm11 ru32-fmt)
  "execute a multi-pass multisample/TIR/coverage-to-color/modulation/a2c/mixed-depth draw using
   sample positions in *PRESENT-COV* -> 1 on success, else 0"
  (declare (type present p) (type gfx gfx) (type (unsigned-byte 64) vs fs)
           (type (unsigned-byte 32) ns zt-ms c2c cov-ct mod-mode mod-tab a2c a2o dith sm00 sm10 sm01 sm11 ru32-fmt))
  (let* ((cov *present-cov*) (cg (pcov-tmp-gfx cov)) (vkc *present-vkcache*) (a *present-arena*)
         (spos (pcov-sample-pos cov)) (mcoeff (pcov-mod-coeff cov))
         (n-ct (min 4 (gfx-ref gfx color-target count)))
         (pw (gfx-ref gfx pass width)) (ph (gfx-ref gfx pass height))
         (sm-any (logior sm00 sm10 sm01 sm11))
         (base-da (gfx-ref gfx depth-attachment address))
         (base-vpx (gfx-ref gfx viewport 0 x)) (base-vpy (gfx-ref gfx viewport 0 y))
         (up0 (pr-uploads p))
         (any-cw 0))
    (declare (type (unsigned-byte 32) n-ct pw ph sm-any up0 any-cw)
             (type (unsigned-byte 64) base-da)
             (type single-float base-vpx base-vpy))
    (when (or (= pw 0) (= ph 0) (= sm-any 0)) (return-from present-cov-draw 1))
    (dotimes (i n-ct)
      (when (and (/= (gfx-ref gfx attachment i address) 0) (/= (gfx-ref gfx color-target i format) 0)
                 (/= (gfx-ref gfx blend i write-mask) 0))
        (setq any-cw 1)))
    ;; Depth-only / masked-color draw on multisample depth target: render directly per enabled sample
    (when (= any-cw 0)
      (when (and (/= base-da 0) (/= (gfx-ref gfx depth-target format) 0))
        (dotimes (s (max ns zt-ms))
          (when (logbitp s sm-any)
            (let* ((pb (aref spos (* s 4)))
                   (sx (logand pb 15)) (sy (ash pb -4)))
              (declare (type (unsigned-byte 32) pb sx sy))
              (present-copy-gfx cg gfx)
              (setf (gfx-ref cg multisample samples) 1
                    (gfx-ref cg multisample sample-mask) #xFFFFFFFF
                    (gfx-ref cg multisample alpha-to-coverage) 0
                    (gfx-ref cg multisample alpha-to-one) 0)
              (when (> zt-ms 1)
                (setf (gfx-ref cg depth-attachment address)
                      (if (= s 0) base-da (logior base-da (ash (mod s zt-ms) 44)))))
              (setf (gfx-ref cg viewport 0 x) (+ base-vpx (/ (- 8.0 (float sx 1.0)) 16.0))
                    (gfx-ref cg viewport 0 y) (+ base-vpy (/ (- 8.0 (float sy 1.0)) 16.0)))
              (present-draw p cg vs fs)
              (when (or (= (pr-cb p) 0) (/= (pr-uploads p) up0))
                (return-from present-cov-draw 0))))))
      (return-from present-cov-draw 1))
    (when (= n-ct 0) (return-from present-cov-draw 0))
    ;; Pass 0: clear scratch R32_UINT coverage image to 0
    (present-copy-gfx cg gfx)
    (setf (gfx-ref cg color-target count) 1
          (gfx-ref cg color-target 0 format) ru32-fmt
          (gfx-ref cg attachment 0 address) +present-cov-mask-addr+
          (gfx-ref cg depth-target format) 0
          (gfx-ref cg depth-target stencil-format) 0
          (gfx-ref cg depth-attachment address) 0)
    (gfx-clear-masked cg 1 0 #xF 0.0 0.0 0.0 0.0 1.0 0 0 0 pw ph)
    (setf (gfx-ref cg clear layer) 0)
    (present-clear p cg)
    ;; If Pass 0 target allocation evicted a dirty RT and flushed the frame, staged guest uniforms/descriptors
    ;; were invalidated: bail cleanly rather than running Pass 1/2/3 with lost state or a null command buffer.
    (when (or (= (pr-cb p) 0) (/= (pr-uploads p) up0))
      (return-from present-cov-draw 0))
    (let ((cov-img (if (and (= (pr-pass-open p) 0) (= (pr-pclear-valid p) 1))
                       (aref (pr-pclear-color p) 0)
                       (aref (pr-pass-color p) 0)))
          (need-color (or (= a2c 1) (= c2c 0) (> n-ct 1) (/= mod-mode 0) (= (gfx-ref gfx depth write) 1)))
          (tmp-imgs (pcov-tmp-imgs cov))
          (ct-kinds 0))
      (declare (type (unsigned-byte 32) cov-img ct-kinds))
      (dotimes (i 4) (setf (aref tmp-imgs i) 0))
      (when (= cov-img 0) (return-from present-cov-draw 0))
      (dotimes (i n-ct)
        (let* ((vkf (present-surface-vk-format (gfx-ref gfx color-target i format)))
               (nk (if (= vkf 0) 0 (vk-format-numeric-kind vkf))))
          (declare (type (unsigned-byte 32) vkf) (type (unsigned-byte 8) nk))
          (setq ct-kinds (logior ct-kinds (ash (logand nk 3) (* 2 i))))))
      ;; Pass 1: accumulate per-sample raster & depth/stencil coverage into cov-img (logicOp = OR)
      (dotimes (s ns)
        (when (logbitp s sm-any)
          (let ((b0 (aref spos (* s 4)))
                (b1 (aref spos (+ (* s 4) 1)))
                (b2 (aref spos (+ (* s 4) 2)))
                (b3 (aref spos (+ (* s 4) 3)))
                (done-q 0))
            (declare (type (unsigned-byte 32) b0 b1 b2 b3 done-q))
            (dotimes (q 4)
              (unless (logbitp q done-q)
                (let ((bq (case q (0 b0) (1 b1) (2 b2) (otherwise b3)))
                      (pm 0))
                  (declare (type (unsigned-byte 32) bq pm))
                  (dotimes (q2 4)
                    (when (= (case q2 (0 b0) (1 b1) (2 b2) (otherwise b3)) bq)
                      (setq pm (logior pm (ash 1 q2)))))
                  (setq done-q (logior done-q pm))
                  (let ((bit-fs (present-cov-bit-fs p (ash 1 s) pm))
                        (sx (logand bq 15)) (sy (ash bq -4)))
                    (declare (type (unsigned-byte 64) bit-fs) (type (unsigned-byte 32) sx sy))
                    (when (= bit-fs 0) (return-from present-cov-draw 0))
                    (present-copy-gfx cg gfx)
                    (setf (gfx-ref cg color-target count) 1
                          (gfx-ref cg color-target 0 format) ru32-fmt
                          (gfx-ref cg attachment 0 address) +present-cov-mask-addr+
                          (gfx-ref cg blend count) 1
                          (gfx-ref cg blend 0 enable) 0
                          (gfx-ref cg blend 0 write-mask) 1
                          (gfx-ref cg logic-op enable) 1
                          (gfx-ref cg logic-op op) (gfx-code logic-op or)
                          (gfx-ref cg depth write) 0
                          (gfx-ref cg multisample samples) 1
                          (gfx-ref cg multisample sample-mask) #xFFFFFFFF
                          (gfx-ref cg multisample alpha-to-coverage) 0
                          (gfx-ref cg multisample alpha-to-one) 0
                          (gfx-ref cg viewport 0 x) (+ base-vpx (/ (- 8.0 (float sx 1.0)) 16.0))
                          (gfx-ref cg viewport 0 y) (+ base-vpy (/ (- 8.0 (float sy 1.0)) 16.0)))
                    (when (and (> zt-ms 1) (/= base-da 0))
                      (setf (gfx-ref cg depth-attachment address)
                            (if (= s 0) base-da (logior base-da (ash (mod s zt-ms) 44)))))
                    (present-draw p cg vs bit-fs)
                    (when (or (= (pr-cb p) 0) (/= (pr-uploads p) up0))
                      (return-from present-cov-draw 0)))))))))
      ;; Pass 2: capture raw FS outputs into scratch color targets (and write depth when enabled)
      (if need-color
          (dotimes (s ns)
            (when (logbitp s sm-any)
              (let ((b0 (aref spos (* s 4)))
                    (b1 (aref spos (+ (* s 4) 1)))
                    (b2 (aref spos (+ (* s 4) 2)))
                    (b3 (aref spos (+ (* s 4) 3)))
                    (done-q 0))
                (declare (type (unsigned-byte 32) b0 b1 b2 b3 done-q))
                (dotimes (q 4)
                  (unless (logbitp q done-q)
                    (let ((bq (case q (0 b0) (1 b1) (2 b2) (otherwise b3)))
                          (pm 0))
                      (declare (type (unsigned-byte 32) bq pm))
                      (dotimes (q2 4)
                        (when (= (case q2 (0 b0) (1 b1) (2 b2) (otherwise b3)) bq)
                          (setq pm (logior pm (ash 1 q2)))))
                      (setq done-q (logior done-q pm))
                      (let ((sx (logand bq 15)) (sy (ash bq -4)))
                        (declare (type (unsigned-byte 32) sx sy))
                        (present-copy-gfx cg gfx)
                        (dotimes (i n-ct)
                          (setf (gfx-ref cg attachment i address) (+ +present-cov-ct-base+ (* i +present-cov-ct-step+))
                                (gfx-ref cg blend i enable) 0
                                (gfx-ref cg blend i write-mask) #xF))
                        (setf (gfx-ref cg logic-op enable) 0
                              (gfx-ref cg multisample samples) 1
                              (gfx-ref cg multisample sample-mask) #xFFFFFFFF
                              (gfx-ref cg multisample alpha-to-coverage) 0
                              (gfx-ref cg multisample alpha-to-one) 0
                              (gfx-ref cg viewport 0 x) (+ base-vpx (/ (- 8.0 (float sx 1.0)) 16.0))
                              (gfx-ref cg viewport 0 y) (+ base-vpy (/ (- 8.0 (float sy 1.0)) 16.0)))
                        (when (and (> zt-ms 1) (/= base-da 0))
                          (setf (gfx-ref cg depth-attachment address)
                                (if (= s 0) base-da (logior base-da (ash (mod s zt-ms) 44)))))
                        (present-draw p cg vs fs)
                        (when (or (= (pr-cb p) 0) (/= (pr-uploads p) up0))
                          (return-from present-cov-draw 0))
                        (dotimes (i n-ct)
                          (setf (aref tmp-imgs i) (aref (pr-pass-color p) i))))))))))
          (dotimes (i n-ct)
            (setf (aref tmp-imgs i) (present-target p (+ +present-cov-ct-base+ (* i +present-cov-ct-step+))
                                                    pw ph (gfx-ref gfx color-target i format)))))
      ;; If Pass 1/2 target allocation evicted a dirty RT and flushed the frame, bail cleanly before Pass 3.
      (when (or (= (pr-cb p) 0) (/= (pr-uploads p) up0))
        (return-from present-cov-draw 0))
      ;; Pass 3: resolve fullscreen quad into the real guest color targets
      (let ((res-fs (present-cov-resolve-fs p n-ct ct-kinds c2c cov-ct))
            (smp (present-cov-sampler p)))
        (declare (type (unsigned-byte 64) res-fs smp))
        (when (or (= res-fs 0) (= smp 0)) (return-from present-cov-draw 0))
        (present-end-pass p)
        (host-vkp-image-use cov-img 1)
        (when (< cov-img (present-max-images)) (setf (aref (pr-sampled p) cov-img) 1))
        (let ((cov-view (present-tex-view p cov-img (vk-value VK_FORMAT_R32_UINT)
                                              (vk-value VK_IMAGE_VIEW_TYPE_2D) #x06050403
                                              (vk-value VK_IMAGE_ASPECT_COLOR_BIT) 1 1)))
          (declare (type (unsigned-byte 64) cov-view))
          (when (= cov-view 0) (return-from present-cov-draw 0))
          (present-vkcache-set-unit 0 cov-view smp (vk-value VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)))
        (let ((bind-mask 1))
          (declare (type (unsigned-byte 32) bind-mask))
          (dotimes (i n-ct)
            (let* ((ti (aref tmp-imgs i))
                   (vkf (present-surface-vk-format (gfx-ref gfx color-target i format))))
              (declare (type (unsigned-byte 32) ti vkf))
              (when (or (= ti 0) (= vkf 0)) (return-from present-cov-draw 0))
              (host-vkp-image-use ti 1)
              (when (< ti (present-max-images)) (setf (aref (pr-sampled p) ti) 1))
              (let ((tv (present-tex-view p ti vkf (vk-value VK_IMAGE_VIEW_TYPE_2D) #x06050403
                                              (vk-value VK_IMAGE_ASPECT_COLOR_BIT) 1 1)))
                (declare (type (unsigned-byte 64) tv))
                (when (= tv 0) (return-from present-cov-draw 0))
                (present-vkcache-set-unit (+ i 1) tv smp (vk-value VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL))
                (setq bind-mask (logior bind-mask (ash 1 (+ i 1)))))))
          ;; Stage 22-word params block for set 1 binding 2 (active GCN/uniform binding window)
          (let ((pbytes (present-gcn-data-bytes)))
            (declare (type (unsigned-byte 32) pbytes))
            (present-upload-room p (+ 256 pbytes))
            (let ((pat (logand (+ (pr-upload p) 255) (lognot 255))))
              (declare (type (unsigned-byte 32) pat))
              (when (> (+ pat pbytes) (pr-upload-size p)) (return-from present-cov-draw 0))
              (host-vkp-put32 pat sm00)
              (host-vkp-put32 (+ pat 4) sm10)
              (host-vkp-put32 (+ pat 8) sm01)
              (host-vkp-put32 (+ pat 12) sm11)
              (host-vkp-put32 (+ pat 16) ns)
              (host-vkp-put32 (+ pat 20)
                              (logior a2c (ash dith 1) (ash a2o 2)
                                      (ash (logand mod-mode 3) 3) (ash mod-tab 5)
                                      (ash c2c 6) (ash (logand cov-ct 7) 7)))
              (dotimes (i 16)
                (host-vkp-put32 (+ pat 24 (* 4 i)) (f32-bits (aref mcoeff i))))
              (setf (pr-upload p) (+ pat 256))
              (host-vkp-bind-gcn pat)))
          (when (= (present-pass p gfx) 0) (return-from present-cov-draw 0))
          (present-copy-gfx cg gfx)
          (dotimes (i 8)
            (let ((vkf (if (/= (aref (pr-pass-color p) i) 0)
                           (present-surface-vk-format (gfx-ref gfx color-target i format))
                           0)))
              (declare (type (unsigned-byte 32) vkf))
              (setf (gfx-ref cg color-target i format) vkf)
              (when (and (/= vkf 0) (/= (vk-format-numeric-kind vkf) 0))
                (setf (gfx-ref cg blend i enable) 0))))
          (let ((rgba (vk-value VK_FORMAT_R32G32B32A32_SFLOAT)))
            (declare (type (unsigned-byte 32) rgba))
            (setf (gfx-ref cg color-target count) (pr-pass-count p)
                  (gfx-ref cg blend count) (pr-pass-count p)
                  (gfx-ref cg depth-target format)
                  (if (= (pr-pass-depth p) 0) 0 (present-surface-vk-format (gfx-ref gfx depth-target format)))
                  (gfx-ref cg depth-target stencil-format)
                  (if (= (pr-pass-depth p) 0) 0 (present-surface-vk-format (gfx-ref gfx depth-target stencil-format)))
                  (gfx-ref cg program (gfx-code shade-stage vertex) identity) (pr-vs p)
                  (gfx-ref cg program (gfx-code shade-stage fragment) identity) res-fs
                  (gfx-ref cg primitive topology) (gfx-code topology triangle-list)
                  (gfx-ref cg primitive restart) 0
                  (gfx-ref cg vertex-binding count) 1
                  (gfx-ref cg vertex-binding 0 stride) 32
                  (gfx-ref cg vertex-binding 0 input-rate) (gfx-code input-rate vertex)
                  (gfx-ref cg vertex-binding 0 divisor) 1
                  (gfx-ref cg raster discard) 0
                  (gfx-ref cg raster cull-mode) (gfx-code cull-mode none)
                  (gfx-ref cg raster polygon-mode-front) (gfx-code polygon-mode fill)
                  (gfx-ref cg raster polygon-mode-back) (gfx-code polygon-mode fill)
                  (gfx-ref cg depth test) 0 (gfx-ref cg depth write) 0 (gfx-ref cg depth bounds-test) 0
                  (gfx-ref cg stencil test) 0 (gfx-ref cg alpha-test enable) 0 (gfx-ref cg logic-op enable) 0
                  (gfx-ref cg multisample samples) 1 (gfx-ref cg multisample sample-mask) #xFFFFFFFF
                  (gfx-ref cg multisample alpha-to-coverage) 0 (gfx-ref cg multisample alpha-to-one) 0
                  (gfx-ref cg viewport count) 1 (gfx-ref cg scissor count) 1)
            (dotimes (i 16) (setf (gfx-ref cg vertex-attribute i enable) 0))
            (setf (gfx-ref cg vertex-attribute 0 enable) 1 (gfx-ref cg vertex-attribute 0 binding) 0
                  (gfx-ref cg vertex-attribute 0 format) rgba (gfx-ref cg vertex-attribute 0 offset) 0
                  (gfx-ref cg vertex-attribute 3 enable) 1 (gfx-ref cg vertex-attribute 3 binding) 0
                  (gfx-ref cg vertex-attribute 3 format) rgba (gfx-ref cg vertex-attribute 3 offset) 16))
          (let* ((pipeline (present-pipeline p cg))
                 (at (present-align p))
                 (cb (pr-cb p))
                 (writes (vk-texture-writes a bind-mask (vkc-views vkc) (vkc-samplers vkc) (vkc-layouts vkc) 0)))
            (declare (type (unsigned-byte 64) pipeline writes cb) (type (unsigned-byte 32) at))
            (when (or (= pipeline 0) (= writes 0) (> (+ at (* 6 32)) (pr-upload-size p)))
              (vka-reset a)
              (return-from present-cov-draw 0))
            (present-clear-vertex at -1.0 -1.0 0.0 0.0 0.0 1.0)
            (present-clear-vertex (+ at 32) 1.0 -1.0 1.0 0.0 0.0 1.0)
            (present-clear-vertex (+ at 64) 1.0 1.0 1.0 1.0 0.0 1.0)
            (present-clear-vertex (+ at 96) -1.0 -1.0 0.0 0.0 0.0 1.0)
            (present-clear-vertex (+ at 128) 1.0 1.0 1.0 1.0 0.0 1.0)
            (present-clear-vertex (+ at 160) -1.0 1.0 0.0 1.0 0.0 1.0)
            (setf (pr-upload p) (+ at (* 6 32)))
            (vk-emit-descriptors a cb (pr-layout p) (pr-device p)
                                 (host-vkp-texture-pool) (host-vkp-texture-set-layout)
                                 (logcount bind-mask) writes)
            (present-vkcache-invalidate-binds)
            (unless (= pipeline (pr-pipeline p))
              (vk-emit-bind-pipeline a cb pipeline)
              (setf (pr-pipeline p) pipeline))
            (setf (pr-kept-valid p) 0 (pr-dyn-valid p) 0 (pr-vb-valid p) 0)
            (present-texpart-invalidate)
            (present-emit-dynamic-state
             p a cb 0.0 0.0 (float pw 1.0) (float ph 1.0) 0.0 1.0
             0 0 pw ph
             0 0 (gfx-code compare-op always)
             (gfx-code cull-mode none) (gfx-code front-face counter-clockwise)
             0 0 1
             (gfx-ref gfx blend-constant r) (gfx-ref gfx blend-constant g)
             (gfx-ref gfx blend-constant b) (gfx-ref gfx blend-constant a))
            (present-emit-vertex-buffer
             p a cb 0 (present-upload-buffer-of p at) (present-upload-local p at))
            (vk-emit-draw a cb 6 1 0 0)
            (setf (pr-dyn-valid p) 0)
            (vka-reset a))))
      1)))
