;;;; paircache.lisp - what a GPU's pair onto Vulkan keeps between draws: its shader modules, samplers, image views, decoded textures, a dummy image.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The pairs src/isel/picavk.lisp (the 3DS's PICA200) and src/isel/gxvk.lisp
;;;; (the GameCube's GX) each keep one PAIR-CACHE: shader modules by the key
;;;; of the state they were written from (64; the vertex shader, made first,
;;;; keeps slot 0 when the cache is full), VkSamplers by the key of a
;;;; sampler's fields (32), image views by image (64), decoded textures by
;;;; address and key (32, each checked against a hash of its bytes once a
;;;; frame by the pair: a full cache replaces one not used this frame), the
;;;; descriptor writes of a draw's textures, and a 1 x 1 image for a unit
;;;; nothing samples. What a pair hashes and decodes is its own; what each reads
;;;; back or loads of a depth image, its texels as integers, is shared.

(in-package :present)

;;; ---- modules --------------------------------------------------------------------------------------

(defun pair-mod-hash-bucket (key)
  "0..2047 open-addressed hash bucket for shader module KEY"
  (declare (type u64 key))
  (let ((h key))
    (declare (type u64 h))
    (setq h (logxor h (ash h -33)))
    (setq h (wrap 64 (* h #xFF51AFD7ED558CCD)))
    (logand (ash h -32) (pair-mod-ht-mask))))

(defun pair-mod-ht-insert (c slot key)
  "Insert SLOT for KEY into PC-MOD-HT."
  (declare (type pair-cache c) (type u32 slot) (type u64 key))
  (let ((ht (pc-mod-ht c))
        (b (pair-mod-hash-bucket key)))
    (declare (type u32 b))
    (dotimes (step (pair-mod-ht-cap))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (or (= cur (pair-modules)) (= cur slot))
          (setf (aref ht b) slot)
          (return-from pair-mod-ht-insert nil)))
      (setq b (logand (+ b 1) (pair-mod-ht-mask)))))
  nil)

(defun pair-mod-ht-remove (c slot key)
  "Remove SLOT from PC-MOD-HT using backward-shift deletion so no tombstones accumulate."
  (declare (type pair-cache c) (type u32 slot) (type u64 key))
  (when (= (pc-mod-last c) slot)
    (setf (pc-mod-last c) (pair-modules)))
  (let ((ht (pc-mod-ht c))
        (b (pair-mod-hash-bucket key))
        (hole (pair-mod-ht-cap)))
    (declare (type u32 b hole))
    (dotimes (step (pair-mod-ht-cap))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (= cur (pair-modules)) (return-from pair-mod-ht-remove nil))
        (when (= cur slot) (setq hole b) (return)))
      (setq b (logand (+ b 1) (pair-mod-ht-mask))))
    (when (< hole (pair-mod-ht-cap))
      (setf (aref ht hole) (pair-modules))
      (let ((cur-b (logand (+ hole 1) (pair-mod-ht-mask))))
        (declare (type u32 cur-b))
        (dotimes (step (pair-mod-ht-cap))
          (declare (ignore step))
          (let ((e (aref ht cur-b)))
            (declare (type u32 e))
            (when (= e (pair-modules)) (return))
            (let* ((home (pair-mod-hash-bucket (aref (pc-mod-key c) e)))
                   (dist-cur (logand (- cur-b home) (pair-mod-ht-mask)))
                   (dist-hole (logand (- hole home) (pair-mod-ht-mask))))
              (declare (type u32 home dist-cur dist-hole))
              (when (< dist-hole dist-cur)
                (setf (aref ht hole) e
                      (aref ht cur-b) (pair-modules)
                      hole cur-b))))
          (setq cur-b (logand (+ cur-b 1) (pair-mod-ht-mask)))))))
  nil)

(defun pair-module-find (c key)
  "the module of KEY -> its slot + 1, 0 when the cache has none"
  (declare (type pair-cache c) (type u64 key))
  (let ((hint (pc-mod-last c)))
    (declare (type u32 hint))
    (when (and (< hint (pc-mod-count c))
               (/= (aref (pc-mod-handle c) hint) 0)
               (= (aref (pc-mod-key c) hint) key))
      (return-from pair-module-find (+ hint 1))))
  (let ((ht (pc-mod-ht c))
        (b (pair-mod-hash-bucket key)))
    (declare (type u32 b))
    (dotimes (step (pair-mod-ht-cap) 0)
      (declare (ignore step))
      (let ((i (aref ht b)))
        (declare (type u32 i))
        (when (= i (pair-modules)) (return-from pair-module-find 0))
        (when (and (/= (aref (pc-mod-handle c) i) 0)
                   (= (aref (pc-mod-key c) i) key))
          (setf (pc-mod-last c) i)
          (return-from pair-module-find (+ i 1))))
      (setq b (logand (+ b 1) (pair-mod-ht-mask))))))

(defun pair-module-store (c p key handle &optional (keep-first 1))
  "the module HANDLE of KEY kept -> its slot + 1; when KEEP-FIRST = 1 a full cache skips the pinned
   vertex shader (key 1) regardless of its slot, retiring what it replaces"
  (declare (type pair-cache c) (type present p) (type u64 key handle) (type u1 keep-first))
  (let ((slot 0))
    (declare (type u32 slot))
    (if (< (pc-mod-count c) (pair-modules))
        (progn
          (setq slot (pc-mod-count c))
          (setf (pc-mod-count c) (+ slot 1)))
        (progn
          (setq slot (pc-mod-next c))
          (when (and (= keep-first 1) (= (aref (pc-mod-key c) slot) 1))
            (setq slot (mod (+ slot 1) (pair-modules))))
          (setf (pc-mod-next c) (mod (+ slot 1) (pair-modules)))))
    (let ((old (aref (pc-mod-handle c) slot)))
      (declare (type u64 old))
      (unless (= old 0)
        (pair-mod-ht-remove c slot (aref (pc-mod-key c) slot))
        (present-retire-shader p old)))
    (setf (aref (pc-mod-key c) slot) key (aref (pc-mod-handle c) slot) handle)
    (pair-mod-ht-insert c slot key)
    (setf (pc-mod-last c) slot)
    (+ slot 1)))

(defun pair-cs-pipeline (c key module)
  "compute pipeline of MODULE cached in C by KEY -> its handle, 0 on failure"
  (declare (type pair-cache c) (type u64 key module))
  (dotimes (i (pc-cs-count c))
    (when (= (aref (pc-cs-key c) i) key) (return-from pair-cs-pipeline (aref (pc-cs-pipe c) i))))
  (let ((h (host-vkp-compute-pipeline module)))
    (unless (= h 0)
      (let ((slot (if (< (pc-cs-count c) (pair-cs-pipes))
                      (prog1 (pc-cs-count c) (setf (pc-cs-count c) (+ (pc-cs-count c) 1)))
                      (prog1 (pc-cs-next c) (setf (pc-cs-next c) (mod (+ (pc-cs-next c) 1) (pair-cs-pipes)))))))
        (setf (aref (pc-cs-key c) slot) key (aref (pc-cs-pipe c) slot) h)))
    h))

(defmacro define-pair-module (name cache maker g fragment-key pair)
  "(NAME p G kind): the vertex shader (KIND 0) or the fragment shader of state G -> its slot + 1 in CACHE, 0 on
   failure (said, as PAIR's); made by (MAKER arena device G kind), the fragment shader kept by FRAGMENT-KEY, a
   form of the caller's symbol G"
  `(defun ,name (p ,g kind)
     (declare (type present p) (type gfx ,g) (type u8 kind))
     (let* ((key (if (= kind 0) 1 ,fragment-key)) (found (pair-module-find ,cache key)))
       (declare (type u64 key) (type u32 found))
       (unless (= found 0) (return-from ,name found))
       (let ((h (,maker *present-arena* (pr-device p) ,g kind)))
         (declare (type u64 h))
         (vka-reset *present-arena*)
         (when (= h 0)
           (host-write-string (if (= kind 0)
                                  ,(concatenate 'string pair ": the vertex shader could not be made")
                                  ,(concatenate 'string pair ": a fragment shader could not be made")))
           (host-newline)
           (return-from ,name 0))
         (pair-module-store ,cache p key h)))))

(defun pair-module-at (c i)
  (declare (type pair-cache c) (type u32 i))
  (aref (pc-mod-handle c) i))

(defun pair-view (c p image levels cube)
  "an RGBA8 view of IMAGE's LEVELS levels (CUBE 1: its six layers as a cube), from the cache or made -> its
   handle, 0 on failure"
  (declare (type pair-cache c) (type present p) (type u32 image levels cube))
  (pair-view-of c p image 37 (if (= cube 1) (vk-value VK_IMAGE_VIEW_TYPE_CUBE) (vk-value VK_IMAGE_VIEW_TYPE_2D))
                #x06050403 (vk-value VK_IMAGE_ASPECT_COLOR_BIT) levels (if (= cube 1) 6 1)))

(defun pair-dummy (c p texel)
  "a 1 x 1 x 6 cube-compatible RGBA8 image of TEXEL (its bytes R G B A from the low one) for a unit nothing samples -> its 2D view"
  (declare (type pair-cache c) (type present p) (type u32 texel))
  (when (= (pc-dummy c) 0)
    (let ((image (host-vkp-texture 1 1 1 6 1 37 1)))
      (when (= image 0) (return-from pair-dummy 0))
      (present-end-pass p)
      (let ((at (present-align p)))
        (host-vkp-put32 at texel)
        (setf (pr-upload p) (+ at 4))
        (dotimes (layer 6)
          (host-vkp-texture-copy image 0 layer 1 1 1 at)))
      (host-vkp-image-use image 1)
      (setf (pc-dummy c) image)))
  (pair-view c p (pc-dummy c) 1 0))

(defun pair-dummy-kind (c p texel kind)
  "a 1 x 1 RGBA8 dummy view matching texture-kind KIND (2D, 2D-array, Cube, Cube-array, or 3D) -> VkImageView or 0"
  (declare (type pair-cache c) (type present p) (type u32 texel kind))
  (cond
    ((gfx-texture-3d-p kind)
     (when (= (pc-dummy-3d c) 0)
       (let ((image (host-vkp-texture 1 1 1 1 1 37 2)))
         (when (= image 0) (return-from pair-dummy-kind 0))
         (present-end-pass p)
         (let ((at (present-align p)))
           (host-vkp-put32 at texel)
           (setf (pr-upload p) (+ at 4))
           (host-vkp-texture-copy image 0 0 1 1 1 at))
         (host-vkp-image-use image 1)
         (setf (pc-dummy-3d c) image)))
     (pair-view-of c p (pc-dummy-3d c) 37 (vk-value VK_IMAGE_VIEW_TYPE_3D)
                   #x06050403 (vk-value VK_IMAGE_ASPECT_COLOR_BIT) 1 1))
    ((gfx-texture-cube-p kind)
     (when (= (pc-dummy c) 0) (pair-dummy c p texel))
     (if (= (pc-dummy c) 0) 0 (pair-view c p (pc-dummy c) 1 1)))
    ((gfx-texture-cube-array-p kind)
     (when (= (pc-dummy c) 0) (pair-dummy c p texel))
     (if (= (pc-dummy c) 0)
         0
         (pair-view-of c p (pc-dummy c) 37
                       (if (/= (host-vkp-image-cube-array) 0)
                           (vk-value VK_IMAGE_VIEW_TYPE_CUBE_ARRAY)
                           (vk-value VK_IMAGE_VIEW_TYPE_CUBE))
                       #x06050403 (vk-value VK_IMAGE_ASPECT_COLOR_BIT) 1 6)))
    ((gfx-texture-d2-array-p kind)
     (when (= (pc-dummy c) 0) (pair-dummy c p texel))
     (if (= (pc-dummy c) 0)
         0
         (pair-view-of c p (pc-dummy c) 37 (vk-value VK_IMAGE_VIEW_TYPE_2D_ARRAY)
                       #x06050403 (vk-value VK_IMAGE_ASPECT_COLOR_BIT) 1 1)))
    (t (pair-dummy c p texel))))

;;; ---- depth texels ---------------------------------------------------------------------------------
;;; A depth image's texel as a copy to or from a buffer holds it: 2 bytes for D16, 4 for the
;;; 24-bit formats (the depth in the low 24 bits) and D32_SFLOAT (its float's bits)

(defun pair-depth-texel (vkf)
  "the bytes of a texel of the depth aspect of Vulkan format VKF in a copy to or from a buffer"
  (declare (type u32 vkf))
  (if (or (= vkf (vk-value VK_FORMAT_D16_UNORM)) (= vkf (vk-value VK_FORMAT_D16_UNORM_S8_UINT))) 2 4))

(defun pair-depth-float-p (vkf)
  (declare (type u32 vkf))
  (or (= vkf (vk-value VK_FORMAT_D32_SFLOAT)) (= vkf (vk-value VK_FORMAT_D32_SFLOAT_S8_UINT))))

(defun pair-depth-to-bits (vkf texel bits)
  "a depth TEXEL of Vulkan format VKF as an integer depth of BITS (16 or 24) bits"
  (declare (type u32 vkf texel) (type u8 bits))
  (let ((top (- (ash 1 bits) 1)))
    (declare (type u32 top))
    (cond ((pair-depth-float-p vkf)
           (let ((d (min 1.0 (max 0.0 (bits-f32 texel)))))
             (declare (type single-float d))
             (min top (truncate (+ (* d (float top 1.0)) 0.5)))))
          ((= (pair-depth-texel vkf) 2)
           (if (= bits 16) (ldb (byte 16 0) texel) (logior (ash (ldb (byte 16 0) texel) 8) (ldb (byte 8 8) texel))))
          (t (let ((v (ldb (byte 24 0) texel)))
               (if (= bits 24) v (ash v -8)))))))

(defun pair-depth-from-bits (vkf v bits)
  "an integer depth V of BITS (16 or 24) bits as a texel of Vulkan format VKF's depth aspect"
  (declare (type u32 vkf v) (type u8 bits))
  (let* ((top (- (ash 1 bits) 1)) (v (min v top)))
    (declare (type u32 top v))
    (cond ((pair-depth-float-p vkf) (f32-bits (/ (float v 1.0) (float top 1.0))))
          ((= (pair-depth-texel vkf) 2) (if (= bits 16) v (ash v -8)))
          (t (if (= bits 24) v (logior (ash v 8) (ash v -8)))))))

(defun pair-put-depth-texel (at idx tb vkf v bits)
  "encode integer depth V (BITS wide) for Vulkan format VKF and write texel IDX (TB bytes) into upload AT"
  (declare (type u32 at idx tb vkf v) (type u8 bits))
  (let ((d (pair-depth-from-bits vkf v bits)) (o (+ at (* tb idx))))
    (declare (type u32 d o))
    (if (= tb 2) (host-vkp-put16 o d) (host-vkp-put32 o d)))
  nil)

(defun pair-get-depth-texel (idx tb vkf bits)
  "read depth texel IDX (TB bytes) of Vulkan format VKF from the readback buffer as a BITS-wide integer"
  (declare (type u32 idx tb vkf) (type u8 bits))
  (pair-depth-to-bits vkf (host-vkp-get (* tb idx) tb) bits))

(defun pair-ready-mask (c n)
  "bitmask of texture units 0..N-1 in pair-cache C having both a non-zero view and a non-zero sampler"
  (declare (type pair-cache c) (type u32 n))
  (let ((m 0))
    (declare (type u32 m))
    (dotimes (u n m)
      (unless (or (= (aref (pc-views c) u) 0) (= (aref (pc-samplers c) u) 0))
        (setq m (logior m (ash 1 u)))))))

;;; ---- a draw's textures ----------------------------------------------------------------------------

(defparameter *present-frag-sto-mask* 0)
(defparameter *present-frag-sto-views* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *present-frag-sto-bound-cb* 0)
(defparameter *present-frag-sto-bound-mask* 0)
(declaim (type u32 *present-frag-sto-mask* *present-frag-sto-bound-mask*)
         (type u64 *present-frag-sto-bound-cb*)
         (type (simple-array (unsigned-byte 64) (8)) *present-frag-sto-views*))

(defun pair-bind-textures (c p mask &optional (color-view 0))
  "set 0's sampler descriptors for the draw (MASK), plus set 3's optional COLOR-VIEW (binding 32, input attachment)
   and optional fragment storage images (*PRESENT-FRAG-STO-MASK*, bindings 33..40) -> 1, or 0 when none could be made"
  (declare (type pair-cache c) (type present p) (type u32 mask) (type u64 color-view))
  (let ((m mask) (sm (logand *present-frag-sto-mask* #xFF)) (ok 1))
    (declare (type u32 m sm ok))
    (dotimes (u 32)
      (when (or (= (aref (pc-views c) u) 0) (= (aref (pc-samplers c) u) 0))
        (setq m (logand m (lognot (ash 1 u))))))
    (unless (= m 0)
      (let ((writes (vk-texture-writes *present-arena* m (pc-views c) (pc-samplers c) (pc-layouts c) 0)))
        (declare (type u64 writes))
        (setq ok (if (= writes 0)
                     0
                     (prog1
                         (vk-emit-descriptors *present-arena* (pr-cb p) (pr-layout p) (pr-device p) (host-vkp-texture-pool)
                                              (host-vkp-texture-set-layout) (logcount m) writes)
                       (present-vkcache-invalidate-binds)))))
      (vka-reset *present-arena*))
    (when (and (= ok 1) (or (/= sm 0) (/= color-view 0)))
      (let ((sto-writes (vk-frag-sto-writes *present-arena* sm *present-frag-sto-views* color-view)))
        (declare (type u64 sto-writes))
        (setq ok (if (= sto-writes 0)
                     0
                     (prog1
                         (vk-emit-descriptor-set *present-arena* (pr-cb p) (pr-layout p) (pr-device p)
                                                 (host-vkp-frag-sto-pool) (host-vkp-frag-sto-set-layout)
                                                 (+ (logcount sm) (if (= color-view 0) 0 1)) sto-writes 3)
                       (present-vkcache-invalidate-binds)
                       (setq *present-frag-sto-bound-cb* (pr-cb p)
                             *present-frag-sto-bound-mask* sm)))))
      (vka-reset *present-arena*))
    ok))

(defun pair-dispatch-compute (c p pipe data mask nunits nsto sto-image sto-target sto-view gx gy gz)
  "transition NSTO storage images to GENERAL, emit set-0 descriptor writes for sampled units of MASK
   (0..NUNITS-1) plus storage images, dispatch compute PIPE at DATA over GX x GY x GZ, and restore storage
   image layouts -> 1 on dispatch, 0 if descriptor arena overflowed"
  (declare (type pair-cache c) (type present p) (type u64 pipe) (type u32 data mask nunits nsto gx gy gz)
           (type (simple-array u32 (8)) sto-image sto-target) (type (simple-array u64 (8)) sto-view))
  (let ((m mask))
    (declare (type u32 m))
    (dotimes (u nunits)
      (when (or (= (aref (pc-views c) u) 0) (= (aref (pc-samplers c) u) 0))
        (setq m (logand m (lognot (ash 1 u))))))
    (let* ((nw (+ (logcount m) nsto))
           (writes (if (= nw 0) 0
                       (present-vk-compute-writes m nunits (pc-samplers c) (pc-views c) (pc-layouts c)
                                                  nsto sto-view))))
      (declare (type u32 nw) (type u64 writes))
      (when (and (/= nw 0) (= writes 0))
        (vka-reset *present-arena*)
        (return-from pair-dispatch-compute 0))
      (dotimes (k nsto)
        (host-vkp-image-use (aref sto-image k) 4)
        (when (= (aref sto-target k) 1) (setf (aref (pr-sampled p) (aref sto-image k)) 0)))
      (let ((ok (host-vkp-compute-dispatch pipe data nw writes gx gy gz)))
        (declare (type s32 ok))
        (present-vkcache-invalidate-binds)
        (vka-reset *present-arena*)
        (dotimes (k nsto)
          (host-vkp-image-use (aref sto-image k) (if (= (aref sto-target k) 1) 0 1)))
        (if (= ok 0) 0 1)))))

(defun pair-storage-image-view (c p image vk &optional (vtype (vk-value VK_IMAGE_VIEW_TYPE_2D)) (layers 1))
  "validate IMAGE/VK as a Vulkan storage image (aliasing sRGB to linear UNORM) and return its VkImageView, or 0"
  (declare (type pair-cache c) (type present p) (type u32 image vk vtype layers))
  (let ((lin (cond ((= vk (vk-value VK_FORMAT_R8G8B8A8_SRGB)) (vk-value VK_FORMAT_R8G8B8A8_UNORM))
                   ((= vk (vk-value VK_FORMAT_B8G8R8A8_SRGB)) (vk-value VK_FORMAT_B8G8R8A8_UNORM))
                   (t vk))))
    (declare (type u32 lin))
    (when (or (= image 0) (= (present-vk-storage-format lin) 0) (not (logbitp 5 (host-vkp-format-features lin))))
      (return-from pair-storage-image-view 0))
    ;; Ensure the underlying image itself was created with VK_IMAGE_USAGE_STORAGE_BIT
    ;; (non-cube, non-depth, and its creation format's linear sibling supports STORAGE_IMAGE_BIT).
    (let ((g *present-vk-geom-buf*))
      (when (= (host-vkp-image-geom image g) 0)
        (return-from pair-storage-image-view 0))
      (let* ((ifmt (aref g 5))
             (iflags (aref g 6))
             (ilin (cond ((= ifmt (vk-value VK_FORMAT_R8G8B8A8_SRGB)) (vk-value VK_FORMAT_R8G8B8A8_UNORM))
                         ((= ifmt (vk-value VK_FORMAT_B8G8R8A8_SRGB)) (vk-value VK_FORMAT_B8G8R8A8_UNORM))
                         (t ifmt))))
        (declare (type u32 ifmt iflags ilin))
        (when (or (/= (logand iflags 1) 0)
                  (vk-depth-format-p ilin)
                  (not (logbitp 5 (host-vkp-format-features ilin))))
          (return-from pair-storage-image-view 0))))
    (pair-view-of c p image lin vtype #x06050403
                  (vk-value VK_IMAGE_ASPECT_COLOR_BIT) 1 (max 1 layers) 1)))

(defmacro pair-stage-compute-data (p nbuf buf-addr buf-bytes buf-slot table tn buf-off base-words)
  "Stage a compute stage's uniform/descriptor TABLE (TN words) and NBUF guest buffers into P's upload buffer
   at a 256-byte boundary starting after BASE-WORDS dwords, recording each buffer's byte offset in BUF-OFF
   and TABLE[BUF-SLOT] -> upload offset + 1, or 0 when there is no room."
  (let ((pv (gensym "P")) (at (gensym "AT")) (next (gensym "NEXT")) (b (gensym "B"))
        (bytes (gensym "BYTES")) (i (gensym "I")))
    `(block pair-stage-cs
       (let* ((,pv ,p) (,at (logand (+ (pr-upload ,pv) 255) (lognot 255))) (,next (* 4 ,base-words)))
         (declare (type present ,pv) (type u32 ,at ,next))
         (dotimes (,b ,nbuf)
           (let ((,bytes (logand (+ (aref ,buf-bytes ,b) 3) (lognot 3))))
             (declare (type u32 ,bytes))
             (when (or (> (+ ,next ,bytes) (present-gcn-data-bytes)) (> (+ ,at ,next ,bytes) (pr-upload-size ,pv)))
               (return-from pair-stage-cs 0))
             (host-vkp-put-guest (+ ,at ,next) (wrap 32 (aref ,buf-addr ,b)) ,bytes 0)
             (setf (aref ,table (aref ,buf-slot ,b)) ,next (aref ,buf-off ,b) ,next)
             (setq ,next (logand (+ ,next ,bytes 15) (lognot 15)))))
         (when (> (+ ,at ,next) (pr-upload-size ,pv)) (return-from pair-stage-cs 0))
         (dotimes (,i ,tn)
           (host-vkp-put32 (+ ,at (* 4 ,i)) (aref ,table ,i)))
         (setf (pr-upload ,pv) (+ ,at ,next))
         (+ ,at 1)))))

(defmacro pair-stage-draw-data
    ((p base-words table-dwords w0 w1 nbuf-fn addr-fn bytes-fn slot-fn table-fn tn-fn at-var next-var)
     &body extra-body)
  "Stage two draw stages' tables and guest buffers into P's upload buffer (256-byte aligned, starting after
   BASE-WORDS dwords), running EXTRA-BODY before writing both tables, then bind via HOST-VKP-BIND-GCN -> 1 or 0."
  (let ((pv (gensym "P")) (s (gensym "S")) (w (gensym "W")) (b (gensym "B")) (bytes (gensym "BYTES")) (i (gensym "I")))
    `(block pair-stage-draw
       (let* ((,pv ,p) (,at-var (logand (+ (pr-upload ,pv) 255) (lognot 255))) (,next-var (* 4 ,base-words)))
         (declare (type present ,pv) (type u32 ,at-var ,next-var))
         (dotimes (,s 2)
           (let ((,w (if (= ,s 0) ,w0 ,w1)))
             (dotimes (,b (,nbuf-fn ,w))
               (let ((,bytes (logand (+ (aref (,bytes-fn ,w) ,b) 3) (lognot 3))))
                 (declare (type u32 ,bytes))
                 (when (or (> (+ ,next-var ,bytes) (present-gcn-data-bytes)) (> (+ ,at-var ,next-var ,bytes) (pr-upload-size ,pv)))
                   (return-from pair-stage-draw 0))
                 (host-vkp-put-guest (+ ,at-var ,next-var) (wrap 32 (aref (,addr-fn ,w) ,b)) ,bytes 0)
                 (setf (aref (,table-fn ,w) (aref (,slot-fn ,w) ,b)) ,next-var)
                 (setq ,next-var (logand (+ ,next-var ,bytes 15) (lognot 15)))))))
         ,@extra-body
         (when (> (+ ,at-var ,next-var) (pr-upload-size ,pv)) (return-from pair-stage-draw 0))
         (dotimes (,s 2)
           (let* ((,w (if (= ,s 0) ,w0 ,w1))
                  (,b (,tn-fn ,w)))
             (declare (type u32 ,b))
             (do ((,i 0 (+ ,i 2)))
                 ((>= (+ ,i 1) ,b)
                  (when (< ,i ,b)
                    (host-vkp-put32 (+ ,at-var (* 4 (+ ,i (* ,s ,table-dwords)))) (aref (,table-fn ,w) ,i))))
               (declare (type u32 ,i))
               (host-vkp-put32x2 (+ ,at-var (* 4 (+ ,i (* ,s ,table-dwords))))
                                 (aref (,table-fn ,w) ,i)
                                 (aref (,table-fn ,w) (+ ,i 1))))))
         (setf (pr-upload ,pv) (+ ,at-var ,next-var))
         (host-vkp-bind-gcn ,at-var)
         1))))

(defun pair-prepare-rtt-array (p g u tgt img vk kd layer-stride)
  "Assemble a multi-slice 2D_ARRAY or CUBE Vulkan image from per-slice active render targets -> (values image layers),
   or (values 0 0) when single-slice, non-square cube, or any slice is not an active matching RT."
  (declare (type present p) (type gfx g) (type u8 u) (type u32 tgt img vk kd layer-stride))
  (let* ((is-cube (or (gfx-texture-cube-p kd) (gfx-texture-cube-array-p kd)))
         (is-arr (or (gfx-texture-d2-array-p kd) is-cube))
         (layers (cond ((gfx-texture-cube-p kd) 6)
                       ((gfx-texture-cube-array-p kd)
                        (let ((n (min 60 (gfx-ref g texture u layers))))
                          (declare (type u32 n))
                          (* 6 (floor n 6))))
                       (is-arr (max 1 (min 64 (gfx-ref g texture u layers))))
                       (t 1))))
    (declare (type boolean is-cube is-arr) (type u32 layers))
    (when (and is-arr (> layers 1) (> layer-stride 0))
      (let ((rw (aref (pr-target-width p) (- tgt 1)))
            (rh (aref (pr-target-height p) (- tgt 1)))
            (base-addr (gfx-ref g texture u address)))
        (declare (type u32 rw rh) (type u64 base-addr))
        (when (and is-cube (/= rw rh))
          (return-from pair-prepare-rtt-array (values 0 0)))
        (dotimes (sl layers)
          (when (> sl 0)
            (let ((mt (present-target-at-sized p (wrap 64 (+ base-addr (* (the u64 sl) (the u64 layer-stride)))) rw rh 0)))
              (declare (type u32 mt))
              (unless (and (/= mt 0)
                           (>= (aref (pr-target-width p) (- mt 1)) rw)
                           (>= (aref (pr-target-height p) (- mt 1)) rh)
                           (= (present-surface-vk-format (aref (pr-target-format p) (- mt 1))) vk))
                (return-from pair-prepare-rtt-array (values 0 0))))))
        (multiple-value-bind (mc slot)
            (present-target-mipchain-get p img rw rh layers 1 vk (if is-cube 1 0))
          (declare (type u32 mc slot) (ignore slot))
          (when (/= mc 0)
            (present-end-pass p)
            (present-frame p)
            (dotimes (sl layers)
              (let* ((mt (if (= sl 0) tgt
                             (present-target-at-sized p (wrap 64 (+ base-addr (* (the u64 sl) (the u64 layer-stride)))) rw rh 0)))
                     (mimg (aref (pr-target-image p) (- mt 1))))
                (declare (type u32 mt mimg))
                (present-target-touch p (- mt 1))
                (rtcache-touch mimg)
                (host-vkp-copy-image-slice mc sl mimg rw rh)
                (host-vkp-image-use mimg 1)
                (when (< mimg (present-max-images))
                  (setf (aref (pr-sampled p) mimg) 1))))
            (host-vkp-image-use mc 1)
            (return-from pair-prepare-rtt-array (values mc layers)))))))
  (values 0 0))

(defun pair-gfx-attaches-addr-p (g addr)
  "1 when guest address ADDR is bound as an active colour or non-aliased depth attachment in G, else 0."
  (declare (type gfx g) (type u64 addr))
  (when (= addr 0) (return-from pair-gfx-attaches-addr-p 0))
  (let ((n (min (present-max-color-targets) (gfx-ref g color-target count))))
    (declare (type u32 n))
    (dotimes (i n)
      (when (and (= (gfx-ref g attachment i address) addr)
                 (/= (gfx-ref g color-target i format) 0))
        (return-from pair-gfx-attaches-addr-p 1)))
    (let ((da (gfx-ref g depth-attachment address))
          (df (gfx-ref g depth-target format)))
      (declare (type u64 da) (type u32 df))
      (when (and (= da addr) (/= df 0) (= (present-depth-aliased-p g n da) 0))
        (return-from pair-gfx-attaches-addr-p 1))))
  0)

(defun pair-rtt-view-format (vk srgb)
  "Resolve Vulkan image view format for an active colour render target of format VK sampled with SRGB flag (7 = sRGB, 0 = linear)."
  (declare (type u32 vk srgb))
  (cond ((and (= srgb 7) (/= (vk-srgb-format vk) 0)) (vk-srgb-format vk))
        ((and (= srgb 0) (= vk (vk-value VK_FORMAT_R8G8B8A8_SRGB))) (vk-value VK_FORMAT_R8G8B8A8_UNORM))
        (t vk)))

(defun pair-target-snapshot (pc p rt-image w h vkf ro-depth-p)
  "Snapshot an attached colour or depth render target RT-IMAGE (W x H, VKF) into a cached sampled texture image.
   When RO-DEPTH-P is non-zero and the current pass keeps RT-IMAGE as its depth attachment, reuse the pass's snapshot -> image or 0."
  (declare (type pair-cache pc) (type present p) (type u32 rt-image w h vkf ro-depth-p))
  (let* ((c *present-vkcache*)
         (cur-gen (logior 1 (ash (pr-pass-serial p) 1)))
         (tb (if (vk-depth-format-p vkf) (pair-depth-texel vkf) 4))
         (ro-hit (and (/= ro-depth-p 0) (= (pr-pass-open p) 1) (= (pr-pass-depth p) rt-image))))
    (declare (type u64 cur-gen) (type u32 tb))
    (dotimes (i (+vkcache-crops+))
      (let ((crop (aref (vkc-crop-image c) i)))
        (declare (type u32 crop))
        (when (and (/= crop 0) (= (aref (vkc-crop-rt c) i) rt-image)
                   (= (aref (vkc-crop-w c) i) w) (= (aref (vkc-crop-h c) i) h)
                   (= (aref (vkc-crop-d c) i) 1)
                   (= (aref (vkc-crop-layers c) i) 1)
                   (= (aref (vkc-crop-levels c) i) 1)
                   (= (aref (vkc-crop-flags c) i) 0)
                   (= (aref (vkc-crop-vkf c) i) vkf))
          (unless (and ro-hit (= (aref (vkc-crop-rt-gen c) i) cur-gen))
            (when (= (present-refresh-crop p rt-image crop w h tb) 0)
              (return-from pair-target-snapshot 0))
            (setf (aref (vkc-crop-rt-gen c) i) (logior 1 (ash (+ (pr-pass-serial p) 1) 1))))
          (setf (aref (vkc-crop-used c) i) 1)
          (return-from pair-target-snapshot crop))))
    (let ((slot (vkc-crop-pick-slot c)))
      (declare (type u32 slot))
      (when (= slot (+vkcache-crops+)) (return-from pair-target-snapshot 0))
      (let* ((mflag (if (/= (present-vk-color-compat-class vkf) 0) 4 0))
             (img (host-vkp-texture w h 1 1 1 vkf mflag)))
        (declare (type u32 mflag img))
        (when (= img 0) (return-from pair-target-snapshot 0))
        (let ((ref (present-refresh-crop p rt-image img w h tb)))
          (declare (type u32 ref))
          (when (= ref 0)
            (host-vkp-image-free img)
            (return-from pair-target-snapshot 0))
          (let ((old (aref (vkc-crop-image c) slot)))
            (declare (type u32 old))
            (unless (= old 0)
              (pair-forget-views pc p old)
              (present-tex-views-drop p old)
              (host-vkp-image-free old)))
          (setf (aref (vkc-crop-image c) slot) img
                (aref (vkc-crop-rt c) slot) rt-image
                (aref (vkc-crop-w c) slot) w (aref (vkc-crop-h c) slot) h
                (aref (vkc-crop-d c) slot) 1
                (aref (vkc-crop-layers c) slot) 1 (aref (vkc-crop-levels c) slot) 1
                (aref (vkc-crop-flags c) slot) 0 (aref (vkc-crop-vkf c) slot) vkf
                (aref (vkc-crop-rt-gen c) slot) (logior 1 (ash (+ (pr-pass-serial p) 1) 1))
                (aref (vkc-crop-used c) slot) 1
                (vkc-crop-next c) (mod (+ slot 1) (+vkcache-crops+)))
          img)))))

(defmacro pair-prepare-sampled-unit
    ((c p g u sampler-key enabled-p &key (depth-rtt nil) (color-only-rtt nil) (allow-3d nil) (allow-cube nil) (allow-array nil) (layer-stride nil))
     texture-image-form)
  "Populate pair-cache C's layout, view, and sampler for unit U from abstract gfx G: RTT colour/depth target
   (snapshotted when also attached in G), cached texture image (from TEXTURE-IMAGE-FORM -> slot+1 or 0),
   or kind-matched 1x1 dummy fallback."
  (let ((cv (gensym "PC")) (pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (skv (gensym "KEY"))
        (en (gensym "EN")) (tgt (gensym "TGT")) (img (gensym "IMG")) (vk (gensym "VK"))
        (dp (gensym "DEPTH")) (ent (gensym "ENT")) (code (gensym "CODE")) (srgb (gensym "SRGB"))
        (cb (gensym "CUBE")) (kd (gensym "KIND")) (vt (gensym "VT")) (ly (gensym "LY"))
        (mc (gensym "MC")) (mly (gensym "MLY")) (rvk (gensym "RVK")) (got (gensym "GOT"))
        (att (gensym "ATT")) (snap (gensym "SNAP"))
        (need-kind-dummy (or allow-3d allow-cube allow-array)))
    `(let* ((,cv ,c) (,pv ,p) (,gv ,g) (,uv ,u) ,@(when sampler-key `((,skv ,sampler-key))) (,en (if ,enabled-p 1 0))
            (,tgt (if (/= ,en 0)
                      (present-target-at-sized ,pv (gfx-ref ,gv texture ,uv address)
                                               (gfx-ref ,gv texture ,uv width)
                                               (gfx-ref ,gv texture ,uv height)
                                               ,(cond
                                                  (color-only-rtt 1)
                                                  (depth-rtt `(if (/= (present-surface-depth-p (gfx-ref ,gv texture ,uv format)) 0) 2 0))
                                                  (t 0)))
                      0))
            (,rvk 0) (,got 0))
       (declare (type pair-cache ,cv) (type present ,pv) (type gfx ,gv) (type u8 ,uv)
                ,@(when sampler-key `((type u64 ,skv))) (type u32 ,en ,tgt ,rvk ,got))
       (setf (aref (pc-layouts ,cv) ,uv) (vk-value VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL))
       (cond ((= ,en 0)
              (setf (pc-tex-failed ,cv) (+ (pc-tex-failed ,cv) 1)
                    (aref (pc-views ,cv) ,uv)
                    ,(if need-kind-dummy
                         `(pair-dummy-kind ,cv ,pv 0 (gfx-ref ,gv texture ,uv kind))
                         `(pair-dummy ,cv ,pv 0))))
             (t
              (if (/= ,tgt 0)
                  (present-target-touch ,pv (- ,tgt 1))
                  (present-target-check-lost ,pv (gfx-ref ,gv texture ,uv address)))
              (when (/= ,tgt 0)
                (let* ((,img (aref (pr-target-image ,pv) (- ,tgt 1)))
                       (,vk (present-surface-vk-format (aref (pr-target-format ,pv) (- ,tgt 1))))
                       ,@(when allow-array `((,kd (gfx-ref ,gv texture ,uv kind))))
                       ,@(when depth-rtt `((,dp (if (vk-depth-format-p ,vk) 1 0)))))
                  (declare (type u32 ,img ,vk ,@(when allow-array `(,kd)) ,@(when depth-rtt `(,dp))))
                  ,(if (and allow-array layer-stride)
                       `(multiple-value-bind (,mc ,mly)
                            (pair-prepare-rtt-array ,pv ,gv ,uv ,tgt ,img ,vk ,kd ,layer-stride)
                          (declare (type u32 ,mc ,mly))
                          (cond
                            ((/= ,mc 0)
                             (setq ,rvk ,vk ,got 1)
                             (setf (pc-tex-rtt ,cv) (+ (pc-tex-rtt ,cv) 1)
                                   (aref (pc-views ,cv) ,uv)
                                   (pair-view-of ,cv ,pv ,mc
                                                 ,(if depth-rtt
                                                      `(if (/= ,dp 0) ,vk (pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                      `(pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                 (present-tex-view-type ,kd)
                                                 ,(if depth-rtt
                                                      `(if (/= ,dp 0) (present-vk-depth-swizzle (present-tex-swizzle 0 ,gv ,uv 1))
                                                           (present-tex-swizzle 0 ,gv ,uv 1))
                                                      `(present-tex-swizzle 0 ,gv ,uv 1))
                                                 ,(if depth-rtt
                                                      `(if (/= ,dp 0) (vk-value VK_IMAGE_ASPECT_DEPTH_BIT) (vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                      `(vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                 1 ,mly)))
                            ((not (or (gfx-texture-cube-p ,kd) (gfx-texture-cube-array-p ,kd)))
                             (let ((,att (pair-gfx-attaches-addr-p ,gv (gfx-ref ,gv texture ,uv address))))
                               (declare (type u32 ,att))
                               (if (/= ,att 0)
                                   (let ((,snap (pair-target-snapshot
                                                 ,cv ,pv ,img
                                                 (aref (pr-target-width ,pv) (- ,tgt 1))
                                                 (aref (pr-target-height ,pv) (- ,tgt 1))
                                                 ,vk
                                                 ,(if depth-rtt `(if (and (/= ,dp 0) (= (gfx-ref ,gv depth write) 0)) 1 0) 0))))
                                     (declare (type u32 ,snap))
                                     (when (/= ,snap 0)
                                       (setq ,rvk ,vk ,got 1)
                                       (setf (pc-tex-rtt ,cv) (+ (pc-tex-rtt ,cv) 1)
                                             (aref (pc-views ,cv) ,uv)
                                             (pair-view-of ,cv ,pv ,snap
                                                           ,(if depth-rtt
                                                                `(if (/= ,dp 0) ,vk (pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                                `(pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                           (if (gfx-texture-d2-array-p ,kd)
                                                               (vk-value VK_IMAGE_VIEW_TYPE_2D_ARRAY)
                                                               (vk-value VK_IMAGE_VIEW_TYPE_2D))
                                                           ,(if depth-rtt
                                                                `(if (/= ,dp 0) (present-vk-depth-swizzle (present-tex-swizzle 0 ,gv ,uv 1))
                                                                     (present-tex-swizzle 0 ,gv ,uv 1))
                                                                `(present-tex-swizzle 0 ,gv ,uv 1))
                                                           ,(if depth-rtt
                                                                `(if (/= ,dp 0) (vk-value VK_IMAGE_ASPECT_DEPTH_BIT) (vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                                `(vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                           1 1))))
                                   (progn
                                     (present-sample-image ,pv ,img)
                                     (setq ,rvk ,vk ,got 1)
                                     (setf (pc-tex-rtt ,cv) (+ (pc-tex-rtt ,cv) 1)
                                           (aref (pc-views ,cv) ,uv)
                                           (pair-view-of ,cv ,pv ,img
                                                         ,(if depth-rtt
                                                              `(if (/= ,dp 0) ,vk (pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                              `(pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                         (if (gfx-texture-d2-array-p ,kd)
                                                             (vk-value VK_IMAGE_VIEW_TYPE_2D_ARRAY)
                                                             (vk-value VK_IMAGE_VIEW_TYPE_2D))
                                                         ,(if depth-rtt
                                                              `(if (/= ,dp 0) (present-vk-depth-swizzle (present-tex-swizzle 0 ,gv ,uv 1))
                                                                   (present-tex-swizzle 0 ,gv ,uv 1))
                                                              `(present-tex-swizzle 0 ,gv ,uv 1))
                                                         ,(if depth-rtt
                                                              `(if (/= ,dp 0) (vk-value VK_IMAGE_ASPECT_DEPTH_BIT) (vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                              `(vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                         1 1))
                                     ,@(when depth-rtt
                                         `((when (/= ,dp 0)
                                             (setf (aref (pc-layouts ,cv) ,uv) (vk-value VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL)))))))))))
                       `(let ((,att (pair-gfx-attaches-addr-p ,gv (gfx-ref ,gv texture ,uv address))))
                          (declare (type u32 ,att))
                          (if (/= ,att 0)
                              (let ((,snap (pair-target-snapshot
                                            ,cv ,pv ,img
                                            (aref (pr-target-width ,pv) (- ,tgt 1))
                                            (aref (pr-target-height ,pv) (- ,tgt 1))
                                            ,vk
                                            ,(if depth-rtt `(if (and (/= ,dp 0) (= (gfx-ref ,gv depth write) 0)) 1 0) 0))))
                                (declare (type u32 ,snap))
                                (when (/= ,snap 0)
                                  (setq ,rvk ,vk ,got 1)
                                  (setf (pc-tex-rtt ,cv) (+ (pc-tex-rtt ,cv) 1)
                                        (aref (pc-views ,cv) ,uv)
                                        (pair-view-of ,cv ,pv ,snap
                                                      ,(if depth-rtt
                                                           `(if (/= ,dp 0) ,vk (pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                           `(pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                      ,(if allow-array
                                                           `(if (gfx-texture-d2-array-p ,kd)
                                                                (vk-value VK_IMAGE_VIEW_TYPE_2D_ARRAY)
                                                                (vk-value VK_IMAGE_VIEW_TYPE_2D))
                                                           `(vk-value VK_IMAGE_VIEW_TYPE_2D))
                                                      ,(if depth-rtt
                                                           `(if (/= ,dp 0) (present-vk-depth-swizzle (present-tex-swizzle 0 ,gv ,uv 1))
                                                                (present-tex-swizzle 0 ,gv ,uv 1))
                                                           `(present-tex-swizzle 0 ,gv ,uv 1))
                                                      ,(if depth-rtt
                                                           `(if (/= ,dp 0) (vk-value VK_IMAGE_ASPECT_DEPTH_BIT) (vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                           `(vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                      1 1))))
                              (progn
                                (present-sample-image ,pv ,img)
                                (setq ,rvk ,vk ,got 1)
                                (setf (pc-tex-rtt ,cv) (+ (pc-tex-rtt ,cv) 1)
                                      (aref (pc-views ,cv) ,uv)
                                      (pair-view-of ,cv ,pv ,img
                                                    ,(if depth-rtt
                                                         `(if (/= ,dp 0) ,vk (pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                         `(pair-rtt-view-format ,vk (gfx-ref ,gv texture ,uv srgb)))
                                                    ,(if allow-array
                                                         `(if (gfx-texture-d2-array-p ,kd)
                                                              (vk-value VK_IMAGE_VIEW_TYPE_2D_ARRAY)
                                                              (vk-value VK_IMAGE_VIEW_TYPE_2D))
                                                         `(vk-value VK_IMAGE_VIEW_TYPE_2D))
                                                    ,(if depth-rtt
                                                         `(if (/= ,dp 0) (present-vk-depth-swizzle (present-tex-swizzle 0 ,gv ,uv 1))
                                                              (present-tex-swizzle 0 ,gv ,uv 1))
                                                         `(present-tex-swizzle 0 ,gv ,uv 1))
                                                    ,(if depth-rtt
                                                         `(if (/= ,dp 0) (vk-value VK_IMAGE_ASPECT_DEPTH_BIT) (vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                         `(vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                                    1 1))
                                ,@(when depth-rtt
                                    `((when (/= ,dp 0)
                                        (setf (aref (pc-layouts ,cv) ,uv) (vk-value VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL)))))))))))
              (when (= ,got 0)
                (let ((,ent ,texture-image-form))
                  (declare (type u32 ,ent))
                  (if (= ,ent 0)
                      (setf (pc-tex-failed ,cv) (+ (pc-tex-failed ,cv) 1)
                            (aref (pc-views ,cv) ,uv)
                            ,(if need-kind-dummy
                                 `(pair-dummy-kind ,cv ,pv 0 (gfx-ref ,gv texture ,uv kind))
                                 `(pair-dummy ,cv ,pv 0)))
                      (let* ((,code (gfx-ref ,gv texture ,uv format)) (,vk (aref (pc-tex-format ,cv) (- ,ent 1)))
                             (,srgb (if (and (= (gfx-ref ,gv texture ,uv srgb) 7) (/= (vk-srgb-format ,vk) 0)) 1 0))
                             ,@(when allow-array
                                 `((,kd (gfx-ref ,gv texture ,uv kind))
                                   (,vt (present-tex-view-type ,kd))
                                   (,ly (cond ((gfx-texture-3d-p ,kd) 1)
                                              ((gfx-texture-cube-p ,kd) 6)
                                              ((or (gfx-texture-d2-array-p ,kd) (gfx-texture-cube-array-p ,kd))
                                               (max 1 (gfx-ref ,gv texture ,uv layers)))
                                              (t 1)))))
                             ,@(when (and allow-cube (not allow-array))
                                 `((,cb (if (= (gfx-ref ,gv texture ,uv kind) (gfx-code texture-kind cube)) 1 0)))))
                        (declare (type u32 ,code ,vk ,srgb
                                       ,@(when allow-array `(,kd ,vt ,ly))
                                       ,@(when (and allow-cube (not allow-array)) `(,cb))))
                        (setq ,rvk (if (/= ,srgb 0) (vk-srgb-format ,vk) ,vk))
                        (setf (aref (pc-views ,cv) ,uv)
                              (pair-view-of ,cv ,pv (aref (pc-tex-image ,cv) (- ,ent 1)) ,rvk
                                            ,(cond (allow-array vt)
                                                   (allow-3d
                                                    `(if (= (gfx-ref ,gv texture ,uv kind) (gfx-code texture-kind d3))
                                                         (vk-value VK_IMAGE_VIEW_TYPE_3D) (vk-value VK_IMAGE_VIEW_TYPE_2D)))
                                                   (allow-cube
                                                    `(if (/= ,cb 0) (vk-value VK_IMAGE_VIEW_TYPE_CUBE) (vk-value VK_IMAGE_VIEW_TYPE_2D)))
                                                   (t `(vk-value VK_IMAGE_VIEW_TYPE_2D)))
                                            (if (vk-depth-format-p ,rvk)
                                                (present-vk-depth-swizzle (present-tex-swizzle ,code ,gv ,uv 0))
                                                (present-tex-swizzle ,code ,gv ,uv 0))
                                            (if (vk-depth-format-p ,rvk)
                                                (vk-value VK_IMAGE_ASPECT_DEPTH_BIT)
                                                (vk-value VK_IMAGE_ASPECT_COLOR_BIT))
                                            ,(if (and allow-cube (not allow-array)) `(gfx-ref ,gv texture ,uv levels) 1)
                                            ,(cond (allow-array ly)
                                                   (allow-cube `(if (/= ,cb 0) 6 1))
                                                   (t 1))))))))))
       (when (and (/= (gfx-ref ,gv sampler ,uv compare-enable) 0)
                  (not (vk-depth-format-p ,rvk)))
         (setf (gfx-ref ,gv sampler ,uv compare-enable) 0))
       ,@(when sampler-key
           `((setq ,skv (present-mix ,skv (gfx-ref ,gv sampler ,uv compare-enable)))))
       (setf (aref (pc-samplers ,cv) ,uv)
             ,(if sampler-key `(pair-sampler-key ,cv ,pv ,gv ,uv ,skv) `(pair-sampler ,cv ,pv ,gv ,uv)))
       nil)))

(defmacro pair-prepare-storage-images
    ((c p g nsto sto-fmt unit-base k-var u-var &key pre-reject-form post-reject-vk) derive-form tex-image-form)
  "Resolve NSTO compute storage images into C's PC-STO-* arrays and STO-FMT[k] -> 1 on success, 0 on failure."
  (let ((cv (gensym "PC")) (pv (gensym "P")) (gv (gensym "G")) (img (gensym "IMG")) (vk (gensym "VK"))
        (tgt (gensym "TGT")) (ent (gensym "ENT")) (vw (gensym "VIEW")))
    `(block pair-sto-imgs
       (let ((,cv ,c) (,pv ,p) (,gv ,g))
         (declare (type pair-cache ,cv) (type present ,pv) (type gfx ,gv))
         (dotimes (,k-var ,nsto 1)
           (let ((,u-var (+ ,unit-base ,k-var)) (,img 0) (,vk 0) (,tgt 0))
             (declare (type u8 ,u-var) (type u32 ,img ,vk ,tgt))
             (when (= ,derive-form 0) (return-from pair-sto-imgs 0))
             (setq ,tgt (present-target-at-sized ,pv (gfx-ref ,gv texture ,u-var address)
                                                 (gfx-ref ,gv texture ,u-var width)
                                                 (gfx-ref ,gv texture ,u-var height) 0))
             (if (/= ,tgt 0)
                 (progn
                   (present-target-touch ,pv (- ,tgt 1))
                   (setq ,img (aref (pr-target-image ,pv) (- ,tgt 1))
                         ,vk (present-surface-vk-format (aref (pr-target-format ,pv) (- ,tgt 1)))))
                 (progn
                   ,@(when pre-reject-form `((when ,pre-reject-form (return-from pair-sto-imgs 0))))
                   (let ((,ent ,tex-image-form))
                     (declare (type u32 ,ent))
                     (when (= ,ent 0) (return-from pair-sto-imgs 0))
                     (setq ,img (aref (pc-tex-image ,cv) (- ,ent 1)) ,vk (aref (pc-tex-format ,cv) (- ,ent 1)))
                     ,@(when post-reject-vk `((when (/= (vk-srgb-format ,vk) 0) (return-from pair-sto-imgs 0)))))))
             (let ((,vw (pair-storage-image-view ,cv ,pv ,img ,vk)))
               (declare (type u64 ,vw))
               (when (= ,vw 0) (return-from pair-sto-imgs 0))
               (setf (aref (pc-sto-image ,cv) ,k-var) ,img (aref (pc-sto-target ,cv) ,k-var) (if (= ,tgt 0) 0 1)
                     (aref (pc-sto-view ,cv) ,k-var) ,vw (aref ,sto-fmt ,k-var) (present-vk-storage-format ,vk)))))))))

(defmacro pair-run-compute-dispatch
    ((c p nunits nsto sto-fmt base-hash rsrc2 tx ty tz lds gx gy gz extra-var)
     &key prepare-storage prepare-textures compile-module stage-data on-skip)
  "Validate LDS, prepare storage/sampled images, compile/cache compute pipeline, stage data, and dispatch
   GX x GY x GZ through PAIR-DISPATCH-COMPUTE -> data offset + 1 (> 0) on success, or 0 after running ON-SKIP."
  (let ((cv (gensym "PC")) (pv (gensym "P")) (tex (gensym "TEX")) (mod (gensym "MOD"))
        (key (gensym "KEY")) (pipe (gensym "PIPE")) (data (gensym "DATA")) (k (gensym "K")))
    `(block pair-cs-run
       (let ((,cv ,c) (,pv ,p) (,extra-var #xCBF29CE484222325) (,tex 0))
         (declare (type pair-cache ,cv) (type present ,pv) (type u64 ,extra-var) (type u32 ,tex))
         (when (> (* 4 ,lds) (or (vk-limit isa.vk::max-compute-shared-memory-size) 16384))
           (,on-skip 6) (return-from pair-cs-run 0))
         (present-end-pass ,pv)
         (dotimes (,k 4) (setf (aref ,sto-fmt ,k) 0))
         (when (= ,prepare-storage 0) (,on-skip 7) (return-from pair-cs-run 0))
         (setq ,tex ,prepare-textures
               ,extra-var (present-mix (present-mix (present-mix ,extra-var ,rsrc2)
                                                    (logior ,tx (ash ,ty 16) (ash ,tz 32)))
                                       (logior (aref ,sto-fmt 0) (ash (aref ,sto-fmt 1) 8)
                                               (ash (aref ,sto-fmt 2) 16) (ash (aref ,sto-fmt 3) 24))))
         (let* ((,mod ,compile-module) (,key (wrap 64 (logxor ,base-hash ,extra-var))))
           (declare (type u64 ,mod ,key))
           (when (= ,mod 0) (,on-skip 2) (return-from pair-cs-run 0))
           (let ((,pipe (pair-cs-pipeline ,cv ,key ,mod)) (,data ,stage-data))
             (declare (type u64 ,pipe) (type u32 ,data))
             (when (= ,pipe 0) (,on-skip 5) (return-from pair-cs-run 0))
             (when (= ,data 0) (,on-skip 3) (return-from pair-cs-run 0))
             (when (= (pair-dispatch-compute ,cv ,pv ,pipe (- ,data 1) ,tex ,nunits ,nsto
                                             (pc-sto-image ,cv) (pc-sto-target ,cv) (pc-sto-view ,cv) ,gx ,gy ,gz)
                      0)
               (,on-skip 3) (return-from pair-cs-run 0))
             ,data))))))
