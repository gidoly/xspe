;;;; pairtab.lisp - what a GPU's pair onto a host keeps between draws: modules, samplers, views, textures, vertices.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A PAIR-CACHE: shader modules by the key of the state they were written from, samplers by the key of their fields,
;;;; views by image and shape, textures by address and key (each checked against a hash of its bytes, by the pair), the
;;;; vertex arrays of a run already uploaded, and the REPLAY state over it. The host makes and frees the objects
;;;; through its RH-* forms (src/present/vkhook.lisp); no host is named here.

(in-package :present)

(defmacro pair-modules () 1024)
(defmacro pair-mod-ht-cap () 2048)
(defmacro pair-mod-ht-mask () 2047)
(defmacro pair-textures () 1024)
(defmacro pair-tex-ht-cap () 2048)
(defmacro pair-tex-ht-mask () 2047)
(defmacro pair-samplers () 128)
(defmacro pair-views () 2048)
(defmacro pair-view-limit () `(min (pair-views) (rh-view-cap)))
(defmacro pair-view-ht-cap () 4096)
(defmacro pair-view-ht-mask () 4095)
(defmacro pair-cs-pipes () 64)

(defstruct (pair-cache (:conc-name pc-))
  (mod-key (make-array 1024 :element-type 'u64 :initial-element 0) :type (simple-array u64 (1024)))
  (mod-handle (make-array 1024 :element-type 'u64 :initial-element 0) :type (simple-array u64 (1024)))
  (mod-ht (make-array 2048 :element-type 'u32 :initial-element 1024) :type (simple-array u32 (2048)))
  (mod-last 1024 :type u32)
  (mod-count 0 :type u32) (mod-next 0 :type u32)
  (cs-key (make-array 64 :element-type 'u64 :initial-element 0) :type (simple-array u64 (64)))
  (cs-pipe (make-array 64 :element-type 'u64 :initial-element 0) :type (simple-array u64 (64)))
  (cs-count 0 :type u32) (cs-next 0 :type u32)
  (tex-key (make-array 1024 :element-type 'u64 :initial-element 0) :type (simple-array u64 (1024)))
  (tex-hash (make-array 1024 :element-type 'u64 :initial-element 0) :type (simple-array u64 (1024)))
  (tex-address (make-array 1024 :element-type 'u64 :initial-element 0) :type (simple-array u64 (1024)))
  (tex-image (make-array 1024 :element-type 'u32 :initial-element 0) :type (simple-array u32 (1024)))
  (tex-format (make-array 1024 :element-type 'u32 :initial-element 0) :type (simple-array u32 (1024)))
  (tex-checked (make-array 1024 :element-type 'u32 :initial-element 0) :type (simple-array u32 (1024)))
  (tex-ht (make-array 2048 :element-type 'u32 :initial-element 1024) :type (simple-array u32 (2048)))
  (tex-last 1024 :type u32)
  (tex-count 0 :type u32) (tex-next 0 :type u32)
  (tex-uploads 0 :type u32) (tex-hits 0 :type u32) (tex-rtt 0 :type u32) (tex-full 0 :type u32) (tex-failed 0 :type u32)
  (smp-key (make-array 128 :element-type 'u64 :initial-element 0) :type (simple-array u64 (128)))
  (smp-handle (make-array 128 :element-type 'u64 :initial-element 0) :type (simple-array u64 (128)))
  (smp-count 0 :type u32) (smp-next 0 :type u32)
  (view-key (make-array 2048 :element-type 'u64 :initial-element 0) :type (simple-array u64 (2048)))
  (view-handle (make-array 2048 :element-type 'u64 :initial-element 0) :type (simple-array u64 (2048)))
  (view-image (make-array 2048 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2048)))
  (view-ht (make-array 4096 :element-type 'u32 :initial-element 2048) :type (simple-array u32 (4096)))
  (view-last 2048 :type u32)
  (view-count 0 :type u32) (view-next 0 :type u32)
  (dummy 0 :type u32)
  ;; a draw's textures: per binding its view, sampler and layout
  (views (make-array 32 :element-type 'u64 :initial-element 0) :type (simple-array u64 (32)))
  (samplers (make-array 32 :element-type 'u64 :initial-element 0) :type (simple-array u64 (32)))
  (layouts (make-array 32 :element-type 'u32 :initial-element 0) :type (simple-array u32 (32)))
  ;; a compute dispatch's storage images and buffer upload offsets
  (sto-image (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (sto-target (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (sto-view (make-array 8 :element-type 'u64 :initial-element 0) :type (simple-array u64 (8)))
  (cs-buf-off (make-array 32 :element-type 'u32 :initial-element 0) :type (simple-array u32 (32)))
  ;; a draw's vertex buffer offsets and 64-slot per-run vertex array upload reuse cache
  (vb-offsets (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (vb-count 0 :type u32)
  (va-address (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (va-count (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (va-stride (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (va-format (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (va-offset (make-array 64 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (64)))
  (va-run (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (va-writes (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (va-uploads (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  ;; small CPU-visible (main-memory) render targets pending flip/sync write-back
  (main-addrs (make-array 8 :element-type 'u64 :initial-element 0) :type (simple-array u64 (8)))
  (main-count 0 :type u32))

(defun pair-mod-ht-reset (c)
  "Clear PC-MOD-HT and MRU hint on C."
  (declare (type pair-cache c))
  (setf (pc-mod-last c) (pair-modules))
  (let ((ht (pc-mod-ht c)))
    (dotimes (b (pair-mod-ht-cap)) (setf (aref ht b) (pair-modules))))
  nil)

(defun pair-tex-ht-reset (c)
  "Clear PC-TEX-HT and MRU hint on C."
  (declare (type pair-cache c))
  (setf (pc-tex-last c) (pair-textures))
  (let ((ht (pc-tex-ht c)))
    (dotimes (b (pair-tex-ht-cap)) (setf (aref ht b) (pair-textures))))
  nil)

(defun pair-view-ht-reset (c)
  "Clear PC-VIEW-HT and MRU hint on C."
  (declare (type pair-cache c))
  (setf (pc-view-last c) (pair-views))
  (let ((ht (pc-view-ht c)))
    (dotimes (b (pair-view-ht-cap)) (setf (aref ht b) (pair-views))))
  nil)

(defun pair-cache-open (c)
  "the presenter opened: everything the cache held is gone with the old device"
  (declare (type pair-cache c))
  (setf (pc-mod-count c) 0 (pc-mod-next c) 0 (pc-cs-count c) 0 (pc-cs-next c) 0
        (pc-tex-count c) 0 (pc-tex-next c) 0 (pc-tex-uploads c) 0 (pc-tex-hits c) 0
        (pc-tex-rtt c) 0 (pc-tex-full c) 0 (pc-tex-failed c) 0
        (pc-smp-count c) 0 (pc-smp-next c) 0 (pc-view-count c) 0 (pc-view-next c) 0 (pc-dummy c) 0
        (pc-vb-count c) 0 (pc-main-count c) 0)
  (pair-mod-ht-reset c)
  (pair-tex-ht-reset c)
  (pair-view-ht-reset c)
  (dotimes (i 64) (setf (aref (pc-va-offset c) i) #xFFFFFFFF))
  nil)

(defun pair-cache-close (c p)
  "the presenter is closing: the modules, views, samplers and textures destroyed"
  (declare (type pair-cache c) (type present p))
  (dotimes (i (pc-mod-count c))
    (unless (= (aref (pc-mod-handle c) i) 0) (rh-module-free (pr-device p) (aref (pc-mod-handle c) i)))
    (setf (aref (pc-mod-handle c) i) 0 (aref (pc-mod-key c) i) 0))
  (dotimes (i (pc-cs-count c))
    (unless (= (aref (pc-cs-pipe c) i) 0) (rh-pipeline-free p (aref (pc-cs-pipe c) i)))
    (setf (aref (pc-cs-pipe c) i) 0 (aref (pc-cs-key c) i) 0))
  (dotimes (i (pc-view-count c))
    (unless (= (aref (pc-view-handle c) i) 0) (rh-view-free p (aref (pc-view-handle c) i)))
    (setf (aref (pc-view-handle c) i) 0 (aref (pc-view-image c) i) 0))
  (dotimes (i (pc-smp-count c))
    (unless (= (aref (pc-smp-handle c) i) 0) (rh-sampler-free p (aref (pc-smp-handle c) i)))
    (setf (aref (pc-smp-handle c) i) 0 (aref (pc-smp-key c) i) 0))
  (dotimes (i (pc-tex-count c))
    (unless (= (aref (pc-tex-image c) i) 0) (rh-image-free (aref (pc-tex-image c) i)))
    (setf (aref (pc-tex-image c) i) 0 (aref (pc-tex-address c) i) 0 (aref (pc-tex-key c) i) 0
          (aref (pc-tex-format c) i) 0))
  (setf (pc-mod-count c) 0 (pc-cs-count c) 0 (pc-cs-next c) 0
        (pc-view-count c) 0 (pc-view-next c) 0 (pc-tex-count c) 0 (pc-tex-next c) 0
        (pc-tex-uploads c) 0 (pc-tex-hits c) 0
        (pc-tex-rtt c) 0 (pc-tex-full c) 0 (pc-tex-failed c) 0
        (pc-smp-count c) 0 (pc-dummy c) 0)
  (pair-mod-ht-reset c)
  (pair-tex-ht-reset c)
  (pair-view-ht-reset c)
  nil)

;;; ---- samplers -------------------------------------------------------------------------------------

(defun pair-sampler-key (c p g u key)
  "the sampler of state G's sampler U keyed by KEY, from cache C or made (0 on failure)"
  (declare (type pair-cache c) (type present p) (type gfx g) (type u8 u) (type u64 key))
  (dotimes (i (pc-smp-count c))
    (when (and (/= (aref (pc-smp-handle c) i) 0) (= (aref (pc-smp-key c) i) key))
      (return-from pair-sampler-key (aref (pc-smp-handle c) i))))
  (let ((slot (if (< (pc-smp-count c) (pair-samplers)) (pc-smp-count c) (pc-smp-next c))))
    (declare (type u32 slot))
    (when (and (= (pc-smp-count c) (pair-samplers)) (/= (aref (pc-smp-handle c) slot) 0))
      (rh-sampler-free p (aref (pc-smp-handle c) slot))
      (setf (aref (pc-smp-handle c) slot) 0 (aref (pc-smp-key c) slot) 0))
    (let ((s (rh-sampler-make p g u)))
      (unless (= s 0)
        (if (< (pc-smp-count c) (pair-samplers))
            (setf (pc-smp-count c) (+ (pc-smp-count c) 1))
            (setf (pc-smp-next c) (mod (+ slot 1) (pair-samplers))))
        (setf (aref (pc-smp-key c) slot) key (aref (pc-smp-handle c) slot) s))
      s)))

(defun pair-sampler (c p g u)
  "the VkSampler of state G's sampler U, from the cache or made (0 on failure)"
  (declare (type pair-cache c) (type present p) (type gfx g) (type u8 u))
  (let* ((k0 (present-mix (present-mix #xCBF29CE484222325
                                       (logior (gfx-ref g sampler u address-u)
                                               (ash (gfx-ref g sampler u address-v) 8)
                                               (ash (gfx-ref g sampler u address-w) 16)
                                               (ash (gfx-ref g sampler u min-filter) 24)
                                               (ash (gfx-ref g sampler u mag-filter) 32)
                                               (ash (gfx-ref g sampler u mipmap-mode) 40)
                                               (ash (gfx-ref g sampler u compare-enable) 48)
                                               (ash (gfx-ref g sampler u compare) 49)
                                               (ash (gfx-ref g sampler u reduction) 53)
                                               (ash (gfx-ref g texture u unnormalized) 56)))
                          (logior (f32-bits (gfx-ref g sampler u border-r)) (ash (f32-bits (gfx-ref g sampler u border-a)) 32))))
         (k1 (present-mix k0 (logior (f32-bits (gfx-ref g sampler u border-g))
                                     (ash (f32-bits (gfx-ref g sampler u border-b)) 32))))
         (k2 (present-mix k1 (logior (f32-bits (gfx-ref g sampler u min-lod))
                                     (ash (f32-bits (gfx-ref g sampler u max-lod)) 32))))
         (key (present-mix k2 (logior (f32-bits (gfx-ref g sampler u lod-bias))
                                      (ash (f32-bits (gfx-ref g sampler u anisotropy)) 32)))))
    (declare (type u64 k0 k1 k2 key))
    (pair-sampler-key c p g u key)))

;;; ---- views and the dummy image --------------------------------------------------------------------

(defun pair-view-hash-bucket (image key)
  "0..4095 open-addressed hash bucket for view (IMAGE, KEY)"
  (declare (type u32 image) (type u64 key))
  (let ((h (logxor key (wrap 64 (* (the u64 image) #x9E3779B97F4A7C15)))))
    (declare (type u64 h))
    (setq h (logxor h (ash h -33)))
    (setq h (wrap 64 (* h #xFF51AFD7ED558CCD)))
    (logand (ash h -32) (pair-view-ht-mask))))

(defun pair-view-ht-insert (c slot image key)
  "Insert SLOT for (IMAGE, KEY) into PC-VIEW-HT."
  (declare (type pair-cache c) (type u32 slot image) (type u64 key))
  (let ((ht (pc-view-ht c))
        (b (pair-view-hash-bucket image key)))
    (declare (type u32 b))
    (dotimes (step (pair-view-ht-cap))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (or (= cur (pair-views)) (= cur slot))
          (setf (aref ht b) slot)
          (return-from pair-view-ht-insert nil)))
      (setq b (logand (+ b 1) (pair-view-ht-mask)))))
  nil)

(defun pair-view-ht-remove (c slot image key)
  "Remove SLOT from PC-VIEW-HT using backward-shift deletion so no tombstones accumulate."
  (declare (type pair-cache c) (type u32 slot image) (type u64 key))
  (when (= (pc-view-last c) slot)
    (setf (pc-view-last c) (pair-views)))
  (let ((ht (pc-view-ht c))
        (b (pair-view-hash-bucket image key))
        (hole (pair-view-ht-cap)))
    (declare (type u32 b hole))
    (dotimes (step (pair-view-ht-cap))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (= cur (pair-views)) (return-from pair-view-ht-remove nil))
        (when (= cur slot) (setq hole b) (return)))
      (setq b (logand (+ b 1) (pair-view-ht-mask))))
    (when (< hole (pair-view-ht-cap))
      (setf (aref ht hole) (pair-views))
      (let ((cur-b (logand (+ hole 1) (pair-view-ht-mask))))
        (declare (type u32 cur-b))
        (dotimes (step (pair-view-ht-cap))
          (declare (ignore step))
          (let ((e (aref ht cur-b)))
            (declare (type u32 e))
            (when (= e (pair-views)) (return))
            (let* ((home (pair-view-hash-bucket (aref (pc-view-image c) e) (aref (pc-view-key c) e)))
                   (dist-cur (logand (- cur-b home) (pair-view-ht-mask)))
                   (dist-hole (logand (- hole home) (pair-view-ht-mask))))
              (declare (type u32 home dist-cur dist-hole))
              (when (< dist-hole dist-cur)
                (setf (aref ht hole) e
                      (aref ht cur-b) (pair-views)
                      hole cur-b))))
          (setq cur-b (logand (+ cur-b 1) (pair-view-ht-mask)))))))
  nil)

(defun pair-forget-views (c p image)
  "IMAGE's views destroyed (before the image is freed)"
  (declare (type pair-cache c) (type present p) (type u32 image))
  (dotimes (i (pc-view-count c))
    (when (= (aref (pc-view-image c) i) image)
      (pair-view-ht-remove c i image (aref (pc-view-key c) i))
      (rh-view-free p (aref (pc-view-handle c) i))
      (setf (aref (pc-view-image c) i) 0 (aref (pc-view-key c) i) 0 (aref (pc-view-handle c) i) 0)))
  nil)

(defun pair-view-of (c p image format view-type swizzle aspect levels layers &optional (storage 0))
  "a view of IMAGE with FORMAT, VIEW-TYPE, SWIZZLE, ASPECT, LEVELS, LAYERS (STORAGE 1: storage-image view),
   from cache C or made -> its handle, 0 on failure. The key holds the generation of IMAGE's number: a view
   of an image that was freed is not found for the image that has its number now"
  (declare (type pair-cache c) (type present p) (type u32 image format view-type swizzle aspect levels layers)
           (type u8 storage))
  (let ((key (present-mix (present-mix (logior format (ash view-type 32) (ash aspect 40) (ash levels 48)
                                               (ash storage 56))
                                       swizzle)
                          (logior layers (ash (rh-image-gen image) 32)))))
    (declare (type u64 key))
    (let ((hint (pc-view-last c)))
      (declare (type u32 hint))
      (when (and (< hint (pc-view-count c))
                 (/= (aref (pc-view-handle c) hint) 0)
                 (= (aref (pc-view-image c) hint) image)
                 (= (aref (pc-view-key c) hint) key))
        (return-from pair-view-of (aref (pc-view-handle c) hint))))
    (let ((ht (pc-view-ht c))
          (b (pair-view-hash-bucket image key)))
      (declare (type u32 b))
      (dotimes (step (pair-view-ht-cap))
        (declare (ignore step))
        (let ((i (aref ht b)))
          (declare (type u32 i))
          (when (= i (pair-views)) (return))
          (when (and (/= (aref (pc-view-handle c) i) 0)
                     (= (aref (pc-view-image c) i) image)
                     (= (aref (pc-view-key c) i) key))
            (setf (pc-view-last c) i)
            (return-from pair-view-of (aref (pc-view-handle c) i))))
        (setq b (logand (+ b 1) (pair-view-ht-mask)))))
    (let* ((limit (pair-view-limit))
           (slot (if (< (pc-view-count c) limit) (pc-view-count c) (pc-view-next c))))
      (declare (type u32 limit slot))
      (when (and (= (pc-view-count c) limit) (/= (aref (pc-view-handle c) slot) 0))
        (pair-view-ht-remove c slot (aref (pc-view-image c) slot) (aref (pc-view-key c) slot))
        (rh-view-free p (aref (pc-view-handle c) slot))
        (setf (aref (pc-view-handle c) slot) 0 (aref (pc-view-image c) slot) 0 (aref (pc-view-key c) slot) 0))
      (let ((v (rh-view-make p image format view-type swizzle aspect levels layers storage)))
        (unless (= v 0)
          (if (< (pc-view-count c) limit)
              (setf (pc-view-count c) (+ (pc-view-count c) 1))
              (setf (pc-view-next c) (mod (+ slot 1) limit)))
          (setf (aref (pc-view-image c) slot) image (aref (pc-view-key c) slot) key
                (aref (pc-view-handle c) slot) v)
          (pair-view-ht-insert c slot image key)
          (setf (pc-view-last c) slot))
        v))))

;;; ---- decoded textures -----------------------------------------------------------------------------

(defun pair-tex-hash-bucket (address key)
  "0..2047 open-addressed hash bucket for texture (ADDRESS, KEY)"
  (declare (type u64 address key))
  (let ((h (logxor (ash address -4) key)))
    (declare (type u64 h))
    (setq h (logxor h (ash h -33)))
    (setq h (wrap 64 (* h #xFF51AFD7ED558CCD)))
    (logand (ash h -32) (pair-tex-ht-mask))))

(defun pair-tex-ht-insert (c slot address key)
  "Insert SLOT for (ADDRESS, KEY) into PC-TEX-HT."
  (declare (type pair-cache c) (type u32 slot) (type u64 address key))
  (let ((ht (pc-tex-ht c))
        (b (pair-tex-hash-bucket address key)))
    (declare (type u32 b))
    (dotimes (step (pair-tex-ht-cap))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (or (= cur (pair-textures)) (= cur slot))
          (setf (aref ht b) slot)
          (return-from pair-tex-ht-insert nil)))
      (setq b (logand (+ b 1) (pair-tex-ht-mask)))))
  nil)

(defun pair-tex-ht-remove (c slot address key)
  "Remove SLOT from PC-TEX-HT using backward-shift deletion so no tombstones accumulate."
  (declare (type pair-cache c) (type u32 slot) (type u64 address key))
  (when (= (pc-tex-last c) slot)
    (setf (pc-tex-last c) (pair-textures)))
  (let ((ht (pc-tex-ht c))
        (b (pair-tex-hash-bucket address key))
        (hole (pair-tex-ht-cap)))
    (declare (type u32 b hole))
    (dotimes (step (pair-tex-ht-cap))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (= cur (pair-textures)) (return-from pair-tex-ht-remove nil))
        (when (= cur slot) (setq hole b) (return)))
      (setq b (logand (+ b 1) (pair-tex-ht-mask))))
    (when (< hole (pair-tex-ht-cap))
      (setf (aref ht hole) (pair-textures))
      (let ((cur-b (logand (+ hole 1) (pair-tex-ht-mask))))
        (declare (type u32 cur-b))
        (dotimes (step (pair-tex-ht-cap))
          (declare (ignore step))
          (let ((e (aref ht cur-b)))
            (declare (type u32 e))
            (when (= e (pair-textures)) (return))
            (let* ((home (pair-tex-hash-bucket (aref (pc-tex-address c) e) (aref (pc-tex-key c) e)))
                   (dist-cur (logand (- cur-b home) (pair-tex-ht-mask)))
                   (dist-hole (logand (- hole home) (pair-tex-ht-mask))))
              (declare (type u32 home dist-cur dist-hole))
              (when (< dist-hole dist-cur)
                (setf (aref ht hole) e
                      (aref ht cur-b) (pair-textures)
                      hole cur-b))))
          (setq cur-b (logand (+ cur-b 1) (pair-tex-ht-mask)))))))
  nil)

(defun pair-texture-find (c address key)
  "the slot of the texture at ADDRESS of KEY, or #xFFFFFFFF"
  (declare (type pair-cache c) (type u64 address key))
  (let ((hint (pc-tex-last c)))
    (declare (type u32 hint))
    (when (and (< hint (pc-tex-count c))
               (/= (aref (pc-tex-image c) hint) 0)
               (= (aref (pc-tex-address c) hint) address)
               (= (aref (pc-tex-key c) hint) key))
      (return-from pair-texture-find hint)))
  (let ((ht (pc-tex-ht c))
        (b (pair-tex-hash-bucket address key)))
    (declare (type u32 b))
    (dotimes (step (pair-tex-ht-cap) #xFFFFFFFF)
      (declare (ignore step))
      (let ((i (aref ht b)))
        (declare (type u32 i))
        (when (= i (pair-textures)) (return-from pair-texture-find #xFFFFFFFF))
        (when (and (/= (aref (pc-tex-image c) i) 0)
                   (= (aref (pc-tex-address c) i) address)
                   (= (aref (pc-tex-key c) i) key))
          (setf (pc-tex-last c) i)
          (return-from pair-texture-find i)))
      (setq b (logand (+ b 1) (pair-tex-ht-mask))))))

(defun pair-texture-check (c slot frame)
  "1 when SLOT's texture is to be checked against its bytes (not yet this FRAME: now it is), else 0"
  (declare (type pair-cache c) (type u32 slot frame))
  (if (= (aref (pc-tex-checked c) slot) frame)
      0
      (progn (setf (aref (pc-tex-checked c) slot) frame) 1)))

(defun pair-texture-new (c p frame)
  "a slot for a new texture: a free one, or one not used this FRAME, its image and views freed -> the slot,
   or #xFFFFFFFF when every one was used this frame"
  (declare (type pair-cache c) (type present p) (type u32 frame))
  (let ((slot #xFFFFFFFF))
    (declare (type u32 slot))
    (if (< (pc-tex-count c) (pair-textures))
        (setf slot (pc-tex-count c) (pc-tex-count c) (+ (pc-tex-count c) 1))
        (dotimes (k (pair-textures))
          (let ((i (mod (+ (pc-tex-next c) k) (pair-textures))))
            (when (and (= slot #xFFFFFFFF) (/= (aref (pc-tex-checked c) i) frame)) (setq slot i)))))
    (unless (= slot #xFFFFFFFF)
      (setf (pc-tex-next c) (mod (+ slot 1) (pair-textures)))
      (unless (= (aref (pc-tex-image c) slot) 0)
        (pair-tex-ht-remove c slot (aref (pc-tex-address c) slot) (aref (pc-tex-key c) slot))
        (pair-forget-views c p (aref (pc-tex-image c) slot))
        (rh-image-free (aref (pc-tex-image c) slot))
        (setf (aref (pc-tex-image c) slot) 0
              (aref (pc-tex-address c) slot) 0
              (aref (pc-tex-key c) slot) 0)))
    slot))

;; a texture whose bytes may have changed under it this frame: checked against them at its next use
(defun pair-texture-recheck (c start end)
  "every texture at an address from START up to END to be checked against its bytes at its next use"
  (declare (type pair-cache c) (type u64 start end))
  (dotimes (i (pc-tex-count c))
    (when (and (>= (aref (pc-tex-address c) i) start) (< (aref (pc-tex-address c) i) end))
      (setf (aref (pc-tex-checked c) i) 0)))
  nil)

(defmacro pair-texture-ensure
    ((cache p address key frame img-var slot-var
      &key (check-once t) (return-slot nil) (format 37) (w 1) (h 1) (d 1) (layers 1) (levels 1) (flags 0)
           hash-form on-hit on-upload-hit on-upload-new)
     &body miss-setup)
  "Look up or allocate a texture in pair-cache CACHE for (ADDRESS, KEY) in FRAME.
   On hit: checks HASH-FORM (once per frame when CHECK-ONCE), runs ON-UPLOAD-HIT on change, runs ON-HIT, and
   returns IMG-VAR (or SLOT-VAR + 1 when RETURN-SLOT). On miss: executes MISS-SETUP (may return early from
   PAIR-TEX-ENSURE), allocates a slot, creates the VkImage, records metadata, runs ON-UPLOAD-NEW, and returns."
  (let ((cv (gensym "C")) (pv (gensym "P")) (av (gensym "ADDR")) (kv (gensym "KEY"))
        (fv (gensym "FR")) (hv (gensym "H")) (hfv (gensym "HF")))
    `(block pair-tex-ensure
       (let* ((,cv ,cache) (,pv ,p) (,av ,address) (,kv ,key) (,fv ,frame)
              (,slot-var (pair-texture-find ,cv ,av ,kv)))
         (declare (type pair-cache ,cv) (type present ,pv) (type u64 ,av ,kv) (type u32 ,fv ,slot-var))
         (if (/= ,slot-var #xFFFFFFFF)
             (let ((,img-var (aref (pc-tex-image ,cv) ,slot-var)))
               (declare (type u32 ,img-var) (ignorable ,img-var))
               ,(if check-once
                    `(when (= (pair-texture-check ,cv ,slot-var ,fv) 1)
                       (let ((,hv ,hash-form))
                         (declare (type u64 ,hv))
                         (unless (= ,hv (aref (pc-tex-hash ,cv) ,slot-var))
                           (setf (aref (pc-tex-hash ,cv) ,slot-var) ,hv)
                           ,on-upload-hit)))
                    `(let ((,hv ,hash-form))
                       (declare (type u64 ,hv))
                       (setf (aref (pc-tex-checked ,cv) ,slot-var) ,fv)
                       (unless (= ,hv (aref (pc-tex-hash ,cv) ,slot-var))
                         (setf (aref (pc-tex-hash ,cv) ,slot-var) ,hv)
                         ,on-upload-hit)))
               ,@(when on-hit `(,on-hit))
               ,(if return-slot `(+ ,slot-var 1) img-var))
             (progn
               ,@miss-setup
               (setq ,slot-var (pair-texture-new ,cv ,pv ,fv))
               (when (= ,slot-var #xFFFFFFFF) (return-from pair-tex-ensure 0))
               (let* ((,hfv ,format)
                      (,img-var (rh-texture ,w ,h ,d ,layers ,levels ,hfv ,flags)))
                 (declare (type u32 ,hfv ,img-var))
                 (setf (aref (pc-tex-address ,cv) ,slot-var) ,av (aref (pc-tex-key ,cv) ,slot-var) ,kv
                       (aref (pc-tex-image ,cv) ,slot-var) ,img-var (aref (pc-tex-format ,cv) ,slot-var) ,hfv
                       (aref (pc-tex-checked ,cv) ,slot-var) ,fv (aref (pc-tex-hash ,cv) ,slot-var) ,hash-form)
                 (when (= ,img-var 0)
                   (setf (aref (pc-tex-address ,cv) ,slot-var) 0 (aref (pc-tex-key ,cv) ,slot-var) 0)
                   (return-from pair-tex-ensure 0))
                 ,on-upload-new
                 (pair-tex-ht-insert ,cv ,slot-var ,av ,kv)
                 (setf (pc-tex-last ,cv) ,slot-var)
                 ,(if return-slot `(+ ,slot-var 1) img-var))))))))

(defun pair-vertex-binding-set (pg loc bind hf stride &optional (offset 0) (rate (gfx-code input-rate vertex)))
  "configure vertex attribute LOC and binding BIND in pipeline state PG"
  (declare (type gfx pg) (type u8 loc bind rate) (type u32 hf stride offset))
  (setf (gfx-ref pg vertex-attribute loc enable) 1 (gfx-ref pg vertex-attribute loc binding) bind
        (gfx-ref pg vertex-attribute loc format) hf (gfx-ref pg vertex-attribute loc offset) offset
        (gfx-ref pg vertex-binding bind stride) stride (gfx-ref pg vertex-binding bind input-rate) rate
        (gfx-ref pg vertex-binding bind divisor) 1)
  nil)

(defun pair-bind-upload-vbs (c p)
  "bind this draw's active upload-buffer vertex bindings from pair-cache C"
  (declare (type pair-cache c) (type present p))
  (dotimes (b (pc-vb-count c))
    (present-emit-upload-vb p b (aref (pc-vb-offsets c) b)))
  nil)

(defmacro pair-upload-vertex-stream
    ((c p code address count stride gbytes hbytes
      &key (freq 1) (key-fmt code) (run 0) (writes 0) (cache-p nil) (v-var (gensym "V")) (at-var (gensym "AT")))
     &key packed-form element-form)
  "Stage COUNT vertex elements of format CODE at ADDRESS (STRIDE/GBYTES -> HBYTES) into P's upload buffer using
   packed, strided (HOST-VKP-PUT-GUEST-STRIDED), or per-element conversion, with optional 64-slot reuse cache C
   and what is kept from frame to frame (kept.lisp)
   -> upload offset, or #xFFFFFFFF when full."
  (let ((cv (gensym "C")) (pv (gensym "P")) (cdv (gensym "CODE")) (av (gensym "ADDR")) (nv (gensym "CNT"))
        (sv (gensym "STR")) (gv (gensym "GB")) (hv (gensym "HB")) (fv (gensym "FREQ"))
        (kfv (gensym "KF")) (rv (gensym "RUN")) (wv (gensym "WR")) (slv (gensym "SLOT"))
        (spanv (gensym "SPAN")) (whatv (gensym "WHAT")) (keptv (gensym "KEPT")) (keepv (gensym "KEEP")))
    `(block pair-up-vtx
       (let* ((,cv ,c) (,pv ,p) (,cdv ,code) (,av ,address) (,nv ,count) (,sv ,stride) (,gv ,gbytes) (,hv ,hbytes)
              (,fv ,freq)
              ,@(when cache-p
                  `((,kfv ,key-fmt) (,rv ,run) (,wv ,writes)
                    (,slv (logand (logxor (ash ,av -4) (ash ,av -12) ,nv) 63))))
              (,at-var (present-align ,pv)) (,keepv 0))
         (declare (type pair-cache ,cv) (type present ,pv) (type u32 ,keepv)
                  (type u32 ,cdv ,av ,nv ,sv ,gv ,hv ,fv ,at-var ,@(when cache-p `(,kfv ,rv ,wv ,slv)))
                  (ignorable ,cv))
         ,@(when cache-p
             `((when (and (= (aref (pc-va-address ,cv) ,slv) ,av) (= (aref (pc-va-count ,cv) ,slv) ,nv)
                          (= (aref (pc-va-stride ,cv) ,slv) ,sv) (= (aref (pc-va-format ,cv) ,slv) ,kfv)
                          (= (aref (pc-va-run ,cv) ,slv) ,rv) (= (aref (pc-va-writes ,cv) ,slv) ,wv)
                          (= (aref (pc-va-uploads ,cv) ,slv) (pr-uploads ,pv))
                          (/= (aref (pc-va-offset ,cv) ,slv) #xFFFFFFFF))
                 (return-from pair-up-vtx (aref (pc-va-offset ,cv) ,slv)))
               ;; one element a vertex, in guest memory from end to end: it may be there from an earlier frame (kept.lisp)
               (when (and (<= ,fv 1) (> ,nv 0))
                 (let ((,spanv (if (= ,sv 0) (the u64 ,gv) (+ (* (the u64 ,sv) (- ,nv 1)) ,gv))))
                   (declare (type u64 ,spanv))
                   (when (<= (+ (the u64 ,av) ,spanv) #x100000000)
                     (multiple-value-bind (,whatv ,keptv)
                         (present-kept-find ,pv ,av (wrap 32 ,spanv) (present-kept-vertices ,sv ,gv ,hv ,kfv) (* ,nv ,hv))
                       (declare (type u32 ,whatv ,keptv))
                       (unless (= ,whatv 0) (setq ,at-var ,keptv ,keepv ,whatv))))))))
         (when (and (= ,keepv 0) (> (+ ,at-var (* ,nv ,hv)) (pr-upload-size ,pv)))
           (return-from pair-up-vtx #xFFFFFFFF))
         (cond ((= ,keepv 1) nil)      ; it is there
               ((and (= ,sv ,gv) (<= ,fv 1) (/= (rh-format-transform ,cdv :vertex) 1))
                ,packed-form)
               ((and (> ,sv ,gv) (> ,nv 0) (<= ,fv 1) (/= (rh-format-transform ,cdv :vertex) 1)
                     (<= (the (unsigned-byte 64) (+ ,av (* ,sv (- ,nv 1)) ,gv)) #x100000000))
                (rh-put-guest-strided ,at-var ,av ,nv ,sv ,gv ,hv (rh-format-transform ,cdv :vertex)))
               (t
                (dotimes (,v-var ,nv)
                  ,element-form)))
         (when (= ,keepv 0) (setf (pr-upload ,pv) (+ ,at-var (* ,nv ,hv))))
         ,@(when cache-p
             `((setf (aref (pc-va-address ,cv) ,slv) ,av (aref (pc-va-count ,cv) ,slv) ,nv
                     (aref (pc-va-stride ,cv) ,slv) ,sv (aref (pc-va-format ,cv) ,slv) ,kfv
                     (aref (pc-va-offset ,cv) ,slv) ,at-var (aref (pc-va-run ,cv) ,slv) ,rv
                     (aref (pc-va-writes ,cv) ,slv) ,wv (aref (pc-va-uploads ,cv) ,slv) (pr-uploads ,pv))))
         ,at-var))))

;;; ---- 512-entry staged shader module cache ---------------------------------------------------------

(defstruct (stage-cache (:conc-name sc-))
  (key (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (handle (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (inputs (make-array 512 :element-type 'u32 :initial-element 0) :type (simple-array u32 (512)))
  (samplers (make-array 512 :element-type 'u32 :initial-element 0) :type (simple-array u32 (512)))
  (aux (make-array 512 :element-type 'u16 :initial-element 0) :type (simple-array u16 (512)))
  (count 0 :type u32) (next 0 :type u32))

(defun stage-cache-reset (sc device)
  "forget every cached shader module in SC (destroying handles when DEVICE /= 0)"
  (declare (type stage-cache sc) (type u64 device))
  (unless (= device 0)
    (dotimes (i (sc-count sc)) (rh-module-free device (aref (sc-handle sc) i))))
  (setf (sc-count sc) 0 (sc-next sc) 0)
  nil)

(defun stage-cache-find (sc key)
  "find KEY in stage-cache SC -> slot + 1, or 0 on miss"
  (declare (type stage-cache sc) (type u64 key))
  (dotimes (i (sc-count sc) 0)
    (when (= (aref (sc-key sc) i) key) (return (+ i 1)))))

(defun stage-cache-store (sc p key handle inputs samplers aux)
  "insert (KEY, HANDLE, INPUTS, SAMPLERS, AUX) into stage-cache SC with round-robin eviction -> slot"
  (declare (type stage-cache sc) (type present p) (type u64 key handle) (type u32 inputs samplers) (type u16 aux))
  (let ((slot (if (< (sc-count sc) 512) (sc-count sc) (sc-next sc))))
    (declare (type u32 slot))
    (if (< (sc-count sc) 512)
        (setf (sc-count sc) (+ (sc-count sc) 1))
        (progn (rh-module-free (pr-device p) (aref (sc-handle sc) slot))
               (setf (sc-next sc) (mod (+ slot 1) 512))))
    (setf (aref (sc-key sc) slot) key (aref (sc-handle sc) slot) handle
          (aref (sc-inputs sc) slot) inputs (aref (sc-samplers sc) slot) samplers (aref (sc-aux sc) slot) aux)
    slot))

;;; ---- the replay layer's state (src/core/gfx/replay.lisp) ----

(defstruct (replay (:conc-name rp-))
  (pc (make-pair-cache) :type pair-cache)
  (vs-cache (make-stage-cache) :type stage-cache)
  (fs-cache (make-stage-cache) :type stage-cache)
  (made 0 :type u32) (failed 0 :type u32) (untranslated 0 :type u32) (tex-decoded 0 :type u32)
  (dummy (make-array 10 :element-type 'u32 :initial-element 0) :type (simple-array u32 (10)))
  (refusal (make-texrefusal) :type texrefusal)
  (vp-up 0 :type u32) (vp-off 0 :type u32)
  (fp-up 0 :type u32) (fp-off 0 :type u32)
  (bound-up 0 :type u32) (bound-vp 0 :type u32) (bound-fp 0 :type u32)
  ;; the guest memory under each target when the GPU last wrote the target (PRESENT-REPLAY-MARK-TARGET)
  (mark-address (make-array 128 :element-type 'u64 :initial-element 0) :type (simple-array u64 (128)))
  (mark-hash (make-array 128 :element-type 'u64 :initial-element 0) :type (simple-array u64 (128)))
  (mark-pitch (make-array 128 :element-type 'u32 :initial-element 0) :type (simple-array u32 (128)))
  (mark-row (make-array 128 :element-type 'u32 :initial-element 0) :type (simple-array u32 (128)))
  (mark-rows (make-array 128 :element-type 'u32 :initial-element 0) :type (simple-array u32 (128)))
  (marks 0 :type u1)                    ; the machine notes its targets
  ;; slot + 1 of the target that is face F, level L of the cube a unit reads (PRESENT-REPLAY-CUBE-LEVELS), at 6 L + F
  (cube-slot (make-array 84 :element-type 'u32 :initial-element 0) :type (simple-array u32 (84)))
  (cube-copies 0 :type u32)             ; the times one was filled from its targets
  (overwritten 0 :type u32))

(defun replay-reset (c device)
  "forget C's stage caches (the modules destroyed when DEVICE /= 0), dummy images, marks and counters"
  (declare (type replay c) (type u64 device))
  (stage-cache-reset (rp-vs-cache c) device)
  (stage-cache-reset (rp-fs-cache c) device)
  (setf (rp-tex-decoded c) 0 (rp-made c) 0 (rp-failed c) 0 (rp-untranslated c) 0
        (rp-vp-up c) 0 (rp-fp-up c) 0 (rp-bound-up c) 0)
  (texrefusal-reset (rp-refusal c))
  (dotimes (i 10) (setf (aref (rp-dummy c) i) 0))
  (dotimes (i 128) (setf (aref (rp-mark-address c) i) 0))
  (setf (rp-marks c) 0 (rp-overwritten c) 0 (rp-cube-copies c) 0)
  nil)
