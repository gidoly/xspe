;;;; frame.lisp - the presenter: the abstract graphics state's renderings, clears and pipelines on Vulkan; frames.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Machine- and GPU-neutral: what it reads is the abstract graphics state
;;;; (src/core/gfx.lisp, docs/gfx.md), whatever GPU wrote it. While the
;;;; presenter is open (PRESENT-OPEN):
;;;;
;;;;   frame    the first event after a frame was shown begins one: the
;;;;            device layer hands out a command buffer (host-vkp-frame-begin)
;;;;   pass     the colour targets and the depth target of the state are
;;;;            images, one per guest address, size and format (a cache); a
;;;;            clear or a draw for other images ends the rendering and
;;;;            begins it again (the planner's :pass :restart)
;;;;   clear    vkCmdClearAttachments in the rendering, clamped to it
;;;;   pipeline a pipeline per key (a hash of every baked field the presenter
;;;;            does not leave to dynamic state) from a cache
;;;;   show     PRESENT-FRAME-END shows an image: a target, or a picture the
;;;;            machine made (picture.lisp)
;;;;
;;;; A GPU's own lowering adds its draws (the RSX's: src/isel/rsxvk*.lisp)
;;;; and defines PRESENT-GPU-OPEN and -CLOSE again for its caches; a
;;;; rasterizer's immediate primitives are drawn by raster.lisp.

(in-package :present)

;;; ---- the states the presenter leaves dynamic, and the pipeline key -------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *present-dynamic-states*
    '("VK_DYNAMIC_STATE_VIEWPORT" "VK_DYNAMIC_STATE_SCISSOR" "VK_DYNAMIC_STATE_CULL_MODE"
      "VK_DYNAMIC_STATE_FRONT_FACE" "VK_DYNAMIC_STATE_DEPTH_TEST_ENABLE" "VK_DYNAMIC_STATE_DEPTH_WRITE_ENABLE"
      "VK_DYNAMIC_STATE_DEPTH_COMPARE_OP" "VK_DYNAMIC_STATE_STENCIL_REFERENCE" "VK_DYNAMIC_STATE_BLEND_CONSTANTS"))

  (defun present-dynamic-mask ()
    (reduce #'logior (mapcar (lambda (d) (ash 1 (isa.vk::vk-dynamic-bit d))) *present-dynamic-states*)))

  (defun present-key-fields ()
    "the baked fields no dynamic state of the presenter's covers: what a pipeline is made of"
    (let ((dynamic (present-dynamic-mask)))
      (remove-if (lambda (f) (/= 0 (logand dynamic (isa.vk::vk-field-dynamic-mask f)))) (isa.vk::gfx-baked-fields)))))

(defmacro present-dynamic () (present-dynamic-mask))

(define-present-key-fn present-pipeline-key present-key-fields)

;;; ---- opening and closing -------------------------------------------------------------------------

(defun present-reset-vk (p)
  "reset Vulkan presenter continuation, pass-memo, dynamic-state, and index-bind state"
  (declare (type present p))
  (setf (pr-pass-serial p) 0 (pr-pass-cached p) 0 (pr-pass-daddr p) 0 (pr-pass-dfmt p) 0
        (pr-pass-layers p) 1 (pr-pass-hits p) 0
        (pr-kept-valid p) 0 (pr-kept-key p) 0 (pr-kept-pipeline p) 0 (pr-kept-vs p) 0 (pr-kept-fs p) 0
        (pr-kept-pass-serial p) 0 (pr-cont-taken p) 0 (pr-dyn-valid p) 0 (pr-vb-valid p) 0
        (pr-ib-cb p) 0 (pr-ib-buf p) 0 (pr-ib-off p) 0 (pr-ib-type p) 0 (pr-ib-binds p) 0 (pr-ib-kept p) 0
        (pr-zpass-count p) 0)
  (dotimes (i 4)
    (setf (aref (pr-pass-caddr p) i) 0 (aref (pr-pass-cfmt p) i) 0 (aref (pr-cont-why p) i) 0))
  (dotimes (i 5) (setf (aref (pr-ib-why p) i) 0))
  nil)

(defun present-cb-invalidate (p)
  "invalidate per-command-buffer cached pipeline/dynamic/index bindings"
  (declare (type present p))
  (setf (pr-kept-valid p) 0 (pr-dyn-valid p) 0 (pr-vb-valid p) 0 (pr-ib-cb p) 0)
  nil)

(defun present-reset (p)
  (declare (type present p))
  (present-reset-common p)
  (present-reset-vk p))

(defun present-open (width height mode)
  "Open the device and a WIDTH x HEIGHT window (MODE 1), an offscreen image
   (2), or whichever the platform has (0) -> 0, or a negative error; MODE's
   bit 2 (4): the window full screen, bit 3 (8): its size is the user's, not
   the console's mode's (PRESENT-VIDEO-MODE), bit 4 (16): the description
   never reads the upload buffer back (HOST-VKP-UPLOAD-TO-GUEST), so it may
   be device memory the host writes (resizable BAR). From then on RSX events
   are presented."
  (declare (type u32 width height mode))
  (let ((p *present*) (a *present-arena*))
    (when (= (pr-open p) 1)
      (return-from present-open 0))
    (present-reset p)
    (let ((r (host-vkp-open width height mode)))
      (unless (= r 0)
        (return-from present-open r)))
    (vka-init a)
    (setf (pr-device p) (host-vkp-device)
          (pr-layout p) (host-vkp-pipeline-layout)
          (pr-upload-total p) (host-vkp-upload-size)
          (pr-upload-chunk p) (max 1 (min (host-vkp-upload-chunk) (host-vkp-upload-size)))
          (pr-in-flight p) (if (and (>= (host-vkp-in-flight) 2) (>= (pr-upload-total p) (* 2 1024 1024))) 2 1)
          (pr-slot p) 0
          (pr-upload-limit p) (if (= (pr-in-flight p) 2) (ash (pr-upload-total p) -1) (pr-upload-total p)))
    (dotimes (k 8)
      (setf (aref (pr-upload-buffers p) k)
            (if (< k (floor (pr-upload-total p) (pr-upload-chunk p))) (host-vkp-upload-buffer k) 0)))
    (present-upload-chunk-at p 0)
    (setf (pr-vs p) (present-shader-module a (pr-device p) 0))
    (vka-reset a)
    (setf (pr-fs p) (present-shader-module a (pr-device p) 1))
    (vka-reset a)
    (when (or (= (pr-vs p) 0) (= (pr-fs p) 0))
      (host-vkp-close)
      (return-from present-open -3))
    (setf (pr-open p) 1)
    (present-pick-depth)
    (present-pick-formats)
    (present-gpu-open p)
    0))

(defun present-close ()
  "End the frame being recorded and close the device"
  (let ((p *present*))
    (when (> (pr-no-format p) (pr-no-format-said p))
      (host-write-string "present: ")
      (host-write-udec (pr-no-format p))
      (host-write-string " times a render target was not made for want of a Vulkan format")
      (host-newline))
    (when (= (pr-open p) 1)
      (present-end-pass p)
      (unless (= (pr-cb p) 0)
        (host-vkp-frame-end 0))
      (when (= (pr-in-flight p) 2)
        (host-vkp-wait))
      (dotimes (i (pr-pipe-count p))
        (host-vk-destroy-pipeline (pr-device p) (aref (pr-pipe-handle p) i) 0))
      (present-destroy-retired p)
      (when (= (pr-in-flight p) 2)
        (present-destroy-retired p))
      (present-gpu-close p)
      (host-vk-destroy-shader-module (pr-device p) (pr-vs p) 0)
      (host-vk-destroy-shader-module (pr-device p) (pr-fs p) 0)
      (dotimes (i 5)
        (unless (= (aref (pr-cfs p) i) 0)
          (host-vk-destroy-shader-module (pr-device p) (aref (pr-cfs p) i) 0)
          (setf (aref (pr-cfs p) i) 0)))
      (dotimes (i 3)
        (unless (= (aref (pr-cvs p) i) 0)
          (host-vk-destroy-shader-module (pr-device p) (aref (pr-cvs p) i) 0)
          (setf (aref (pr-cvs p) i) 0)))
      (dotimes (i 8)
        (unless (= (aref (pr-cifs p) i) 0)
          (host-vk-destroy-shader-module (pr-device p) (aref (pr-cifs p) i) 0)
          (setf (aref (pr-cifs p) i) 0)))
      (dotimes (i 8)
        (unless (= (aref (pr-tex-fs p) i) 0)
          (host-vk-destroy-shader-module (pr-device p) (aref (pr-tex-fs p) i) 0)
          (setf (aref (pr-tex-fs p) i) 0)))
      (host-vkp-close)
      (setf (pr-open p) 0 (pr-cb p) 0))
    nil))

(defun present-poll ()
  "1 once the window was asked to close: its events are read here too, so that a guest that
   does not flip (present-frame-end reads them at each flip) still sees its window close"
  (let ((p *present*))
    (when (and (= (pr-open p) 1) (= (pr-quit p) 0) (= (host-vkp-poll) 1))
      (setf (pr-quit p) 1))
    (pr-quit p)))

;;; ---- what a GPU's lowering adds ------------------------------------------------------------------
;;; A GPU whose own objects the presenter keeps (the RSX's textures and
;;; translated programs, src/isel/rsxvk*.lisp) defines these again.

(declaim (notinline present-gpu-open present-gpu-close))

(defun present-gpu-open (p)
  "the presenter was opened: the GPU's caches start empty"
  (declare (type present p) (ignorable p))
  nil)

(defun present-gpu-close (p)
  "the presenter is closing: the GPU's objects are destroyed"
  (declare (type present p) (ignorable p))
  nil)

;;; ---- frames, images, renderings ------------------------------------------------------------------

(defun present-frame (p)
  "begin a frame unless one is being recorded; flush first when the active slot's upload space is nearly full"
  (declare (type present p))
  (when (/= (pr-cb p) 0)
    (let* ((half (if (= (pr-in-flight p) 2) (ash (pr-upload-total p) -1) (pr-upload-total p)))
           (base (if (and (= (pr-in-flight p) 2) (= (pr-slot p) 1)) half 0))
           (slot-size (- (pr-upload-limit p) base))
           (headroom (min (* 20 1024 1024) (ash slot-size -2))))
      (declare (type u32 half base slot-size headroom))
      (when (and (> (pr-upload p) base)
                 (> headroom 0)
                 (< (- (pr-upload-limit p) (pr-upload p)) headroom))
        (present-flush p))))
  (when (= (pr-cb p) 0)
    (let* ((half (if (= (pr-in-flight p) 2) (ash (pr-upload-total p) -1) (pr-upload-total p)))
           (base (if (and (= (pr-in-flight p) 2) (= (pr-slot p) 1)) half 0))
           (lim  (if (and (= (pr-in-flight p) 2) (= (pr-slot p) 0)) half (pr-upload-total p))))
      (setf (pr-cb p) (host-vkp-frame-begin)
            (pr-pipeline p) 0 (pr-pass-open p) 0 (pr-pass-cached p) 0 (pr-uploads p) (wrap 32 (+ (pr-uploads p) 1))
            (pr-upload-limit p) lim)
      (present-cb-invalidate p)
      (present-upload-chunk-at p base)
      ;; this slot's previous frame is done (host-vkp-frame-begin waited for it): what it evicted can go
      (present-destroy-retired p)))
  ;; a draw begins: with less room than a draw's in the chunk, the next chunk
  (present-upload-room p (min (* 32 1024 1024) (floor (pr-upload-chunk p) 4)))
  nil)

(defun present-destroy-retired (p)
  (declare (type present p))
  (if (= (pr-in-flight p) 2)
      (progn
        (dotimes (i (pr-pipe-retired-prev-count p))
          (host-vk-destroy-pipeline (pr-device p) (aref (pr-pipe-retired-prev p) i) 0))
        (dotimes (i (pr-pipe-retired-count p))
          (setf (aref (pr-pipe-retired-prev p) i) (aref (pr-pipe-retired p) i)))
        (setf (pr-pipe-retired-prev-count p) (pr-pipe-retired-count p)
              (pr-pipe-retired-count p) 0)
        (dotimes (i (pr-mod-retired-prev-count p))
          (host-vk-destroy-shader-module (pr-device p) (aref (pr-mod-retired-prev p) i) 0))
        (dotimes (i (pr-mod-retired-count p))
          (setf (aref (pr-mod-retired-prev p) i) (aref (pr-mod-retired p) i)))
        (setf (pr-mod-retired-prev-count p) (pr-mod-retired-count p)
              (pr-mod-retired-count p) 0))
      (progn
        (dotimes (i (pr-pipe-retired-count p))
          (host-vk-destroy-pipeline (pr-device p) (aref (pr-pipe-retired p) i) 0))
        (setf (pr-pipe-retired-count p) 0)
        (dotimes (i (pr-mod-retired-count p))
          (host-vk-destroy-shader-module (pr-device p) (aref (pr-mod-retired p) i) 0))
        (setf (pr-mod-retired-count p) 0))))

(defun present-retire-shader (p mod)
  "retire evicted shader module MOD and invalidate/retire any cached pipelines compiled with it"
  (declare (type present p) (type u64 mod))
  (when (= mod 0)
    (return-from present-retire-shader nil))
  (when (or (= (pr-kept-vs p) mod) (= (pr-kept-fs p) mod))
    (setf (pr-kept-valid p) 0 (pr-kept-pipeline p) 0))
  (dotimes (i (pr-pipe-count p))
    (when (and (/= (aref (pr-pipe-handle p) i) 0)
               (or (= (aref (pr-pipe-vs p) i) mod) (= (aref (pr-pipe-fs p) i) mod)))
      (when (>= (pr-pipe-retired-count p) (present-pipelines))
        (present-flush p)
        (host-vkp-wait)
        (present-destroy-retired p)
        (when (= (pr-in-flight p) 2)
          (present-destroy-retired p)))
      (setf (aref (pr-pipe-retired p) (pr-pipe-retired-count p)) (aref (pr-pipe-handle p) i)
            (pr-pipe-retired-count p) (+ (pr-pipe-retired-count p) 1)
            (aref (pr-pipe-key p) i) 0 (aref (pr-pipe-handle p) i) 0
            (aref (pr-pipe-vs p) i) 0 (aref (pr-pipe-fs p) i) 0)))
  (when (>= (pr-mod-retired-count p) 512)
    (present-flush p)
    (host-vkp-wait)
    (present-destroy-retired p)
    (when (= (pr-in-flight p) 2)
      (present-destroy-retired p)))
  (setf (aref (pr-mod-retired p) (pr-mod-retired-count p)) mod
        (pr-mod-retired-count p) (+ (pr-mod-retired-count p) 1))
  nil)

(defun present-video-mode (width height aspect-w aspect-h)
  "the console's output mode, as the machine sets it (the game's choice, or the console's own): a window
   whose size follows the mode takes WIDTH x HEIGHT (or the largest of that shape its display takes, the
   device layer's), and every frame is shown at ASPECT-W:ASPECT-H, centred, black around it; 0 0: the picture
   fills the shown image"
  (declare (type u32 width height aspect-w aspect-h))
  (let ((p *present*))
    (setf (pr-aspect-w p) aspect-w (pr-aspect-h p) aspect-h)
    (when (= (pr-open p) 1)
      (host-vkp-video-mode width height)))
  nil)

(defun present-place (p)
  "the picture's place in the shown image for the console's mode, given to the device layer when it changes"
  (declare (type present p))
  (let ((place (if (= (pr-aspect-w p) 0)
                   0
                   (let ((size (host-vkp-surface-size)))
                     (present-fit-rect (ldb (byte 16 0) size) (ldb (byte 16 16) size) (pr-aspect-w p) (pr-aspect-h p))))))
    (declare (type u64 place))
    (unless (= place (pr-place p))
      (setf (pr-place p) place)
      (host-vkp-show-rect (ldb (byte 16 0) place) (ldb (byte 16 16) place) (ldb (byte 16 32) place)
                          (ldb (byte 16 48) place))))
  nil)

(defun present-frame-end (p image)
  "end the frame and show IMAGE (0: black) in its place (PRESENT-PLACE); the window's close is noted"
  (declare (type present p) (type u32 image))
  (present-frame p)
  (present-end-pass p)
  (present-place p)
  (host-vkp-frame-end image)
  (when (= (pr-in-flight p) 2)
    (setf (pr-slot p) (logxor (pr-slot p) 1)))
  (setf (pr-cb p) 0 (pr-pipeline p) 0 (pr-pass-cached p) 0 (pr-frames p) (+ (pr-frames p) 1))
  (present-cb-invalidate p)
  (when (= (host-vkp-poll) 1)
    (setf (pr-quit p) 1))
  nil)

(defun present-flush (p)
  "submit what the frame recorded without showing it; the next command begins a frame on the next slot"
  (declare (type present p))
  (present-end-pass p)
  (unless (= (pr-cb p) 0)
    (host-vkp-flush)
    (when (= (pr-in-flight p) 2)
      (setf (pr-slot p) (logxor (pr-slot p) 1))))
  (setf (pr-cb p) 0 (pr-pipeline p) 0 (pr-pass-cached p) 0)
  (present-cb-invalidate p)
  nil)

(defun present-end-pass (p)
  (declare (type present p))
  (when (= (pr-pass-open p) 1)
    (vk-emit-end-rendering *present-arena* (pr-cb p))
    (host-vkp-pass-barrier)
    (setf (pr-pass-open p) 0 (pr-pass-cached p) 0 (pr-kept-valid p) 0
          (pr-pass-serial p) (+ (pr-pass-serial p) 1)))
  nil)

(defun present-surface-vk-format (code)
  "the VkFormat of the image a surface format CODE (colour or depth) becomes, 0 for none"
  (declare (type u32 code))
  (let ((c (vk-format-of code :color)))
    (if (/= c 0) c (vk-format-of code :depth))))

(defun present-image-attach (image read)
  "IMAGE is about to be an attachment again: one its draws read in place when READ (GENERAL), else in
   its attachment layout"
  (declare (type u32 image) (type u1 read))
  (let ((p *present*))
    (unless (= image 0)
      (host-vkp-image-use image (if (= read 1) 5 0))
      (when (< image (present-max-images)) (setf (aref (pr-sampled p) image) 0))))
  nil)

;; A draw that reads its pixel's colour needs (gs attachment 0 read): the attachment's layout in the pass.
;; Only vkCmdBeginRendering sets it (the vk planner's plan: a pass restart), so a rendering open without it
;; ends and begins again; one open with it serves every draw. Checked when the kit is built.
(defmacro present-read-restarts ()
  (let ((plan (isa.vk:vk-state-change-plan '((attachment read)))))
    (unless (eq (getf plan :pass) :restart)
      (error "present-pass: (attachment read) is no longer a pass restart: ~S" plan))
    1))

(defun present-no-format (p width height format)
  "say, once for each surface format, that a WIDTH x HEIGHT target of surface format FORMAT
   has no Vulkan format; for a depth format, which depth/stencil formats the device has"
  (declare (type present p) (type u32 width height format))
  (when (and (= (present-note-no-format p width height format "Vulkan") 1)
             (= (present-surface-depth-p format) 1))
    ;; on the error stream: it is the device's, and the GPU tests compare the output
    (host-vkp-say-depth-formats))
  nil)

(defmacro define-present-depth-pick ()
  "PRESENT-PICK-DEPTH: for each \"one of\" group of depth formats (*VK-SPEC-ONE-OF*) a guest
   depth format was planned on (a spec build), the first format the device attaches"
  (let ((groups (loop for grp in *vk-spec-one-of* for gi from 0
                      when (some (lambda (g) (let ((a (vk-depth-alternatives g))) (and a (= (car a) gi))))
                                 (isa.vk::vk-guest-formats :depth))
                        collect (cons gi grp))))
    `(defun present-pick-depth ()
       "each \"one of\" group's format the device has, in *VK-DEPTH-PICK*, said on the error stream
        (the device's: the GPU tests compare the output)"
       ,@(loop for (gi . names) in groups
               collect `(progn
                          (setf (aref *vk-depth-pick* ,gi)
                                (cond ,@(loop for n in names for ai from 0
                                              collect `((logbitp 0 (host-vkp-format-features ,(isa.vk::vk-find-value n nil))) ,ai))
                                      (t #xFF)))
                          (case (aref *vk-depth-pick* ,gi)
                            ,@(loop for n in names for ai from 0
                                    collect `(,ai (host-vkp-say
                                                   ,(format nil "present: depth attachments: ~A, the first the device has of the spec's \"one of\" (~{~A~^, ~})" n names))))
                            (otherwise (host-vkp-say
                                        ,(format nil "present: the device attaches none of ~{~A~^, ~} (the spec's \"one of\"): a depth surface planned on them is not made" names))))))
       nil)))
(define-present-depth-pick)

(defmacro define-present-format-pick ()
  "PRESENT-PICK-FORMATS: in a dynamic build, each optional host format (BC, ASTC LDR) a guest texture
   format has a native plan on, 1 in *VK-FORMAT-ON* when the run's device samples it and copies into it
   and no driver table line turns it off; then VK-FORMAT-OF takes the native plan, else the decode plan.
   Nothing in a baked build"
  (let ((used (remove-duplicates
               (loop for g in (isa.vk::vk-guest-formats :texture)
                     for o = (vk-optional-plan g :texture)
                     when o collect (getf o :host))))
        (hosts (vk-optional-hosts)))
    `(defun present-pick-formats ()
       "the optional formats the device has, in *VK-FORMAT-ON*, said on the error stream (the device's)"
       ,@(loop for h in hosts for i from 0
               when (member h used)
                 collect `(progn
                            (setf (aref *vk-format-on* ,i)
                                  (if (and (= (logand (host-vkp-format-features ,(tf-code h)) 20) 20)
                                           (= (host-vkp-key-off ,(string (tf-name h))) 0))
                                      1 0))
                            (host-vkp-say (if (= (aref *vk-format-on* ,i) 1)
                                              ,(format nil "present: ~A: the device's, sampled natively" (tf-name h))
                                              ,(format nil "present: ~A: not on the device, decoded on the GPU" (tf-name h))))))
       nil)))
(define-present-format-pick)

(defun present-target-layers (p address width height format layers)
  "the image of the surface at ADDRESS with at least LAYERS array layers -> its number, 0 when it cannot be made"
  (declare (type present p) (type u64 address) (type u32 width height format layers))
  (let* ((need (max 1 layers))
         (slot (present-target-find-slot p address width height format))
         (vkfmt (present-surface-vk-format format)))
    (declare (type u32 need vkfmt) (type s32 slot))
    (when (and (>= slot 0) (>= (aref (pr-target-layers p) slot) need))
      (return-from present-target-layers (aref (pr-target-image p) slot)))
    (when (= vkfmt 0)
      (present-no-format p width height format)
      (return-from present-target-layers 0))
    ;; a new image's layout moves in the frame's commands: not inside a rendering
    (present-end-pass p)
    (when (>= slot 0)
      (let ((old (aref (pr-target-image p) slot)))
        (declare (type u32 old))
        (dotimes (k 4) (when (= (aref (pr-pass-color p) k) old) (setf (aref (pr-pass-color p) k) 0)))
        (when (= (pr-pass-depth p) old) (setf (pr-pass-depth p) 0))
        (when (< old (present-max-images)) (setf (aref (pr-sampled p) old) 0))
        (setf (pr-pass-cached p) 0)
        (unless (= old 0) (host-vkp-image-free old))))
    (let ((image (if (<= need 1)
                     (host-vkp-image width height vkfmt)
                     (host-vkp-image-layers width height vkfmt need))))
      (declare (type u32 image))
      (when (= image 0)
        (when (>= slot 0)
          (setf (aref (pr-target-image p) slot) 0 (aref (pr-target-address p) slot) 0 (aref (pr-target-layers p) slot) 1))
        (return-from present-target-layers 0))
      (if (>= slot 0)
          (setf (aref (pr-target-image p) slot) image (aref (pr-target-layers p) slot) need)
          (let ((evicted (present-target-store p address width height format image need)))
            (declare (type u32 evicted))
            (unless (= evicted 0)
              (setf (pr-pass-cached p) 0)
              (host-vkp-image-free evicted))))
      image)))

(defun present-target (p address width height format)
  "the image of the surface at ADDRESS, of surface format FORMAT (a guest format code) -> its
   number, 0 when it cannot be made"
  (declare (type present p) (type u64 address) (type u32 width height format))
  (present-target-layers p address width height format 1))

(defun present-target-forget (p address)
  "the targets at ADDRESS freed (the device frees them once the frame's commands are done), their
   slots given to the others; a pair forgets its views of them first (PAIR-FORGET-VIEWS)"
  (declare (type present p) (type u64 address))
  (let ((i 0))
    (declare (type u32 i))
    (loop
      (when (>= i (pr-target-count p)) (return))
      (if (/= (aref (pr-target-address p) i) address)
          (setq i (+ i 1))
          (let ((image (aref (pr-target-image p) i)) (last (- (pr-target-count p) 1)))
            (declare (type u32 image last))
            (present-end-pass p)
            (dotimes (k 4) (when (= (aref (pr-pass-color p) k) image) (setf (aref (pr-pass-color p) k) 0)))
            (when (= (pr-pass-depth p) image) (setf (pr-pass-depth p) 0))
            (when (< image (present-max-images)) (setf (aref (pr-sampled p) image) 0))
            (unless (= image 0) (host-vkp-image-free image))
            (setf (aref (pr-target-address p) i) (aref (pr-target-address p) last)
                  (aref (pr-target-format p) i) (aref (pr-target-format p) last)
                  (aref (pr-target-width p) i) (aref (pr-target-width p) last)
                  (aref (pr-target-height p) i) (aref (pr-target-height p) last)
                  (aref (pr-target-image p) i) (aref (pr-target-image p) last)
                  (aref (pr-target-layers p) i) (aref (pr-target-layers p) last)
                  (aref (pr-target-image p) last) 0 (aref (pr-target-address p) last) 0
                  (aref (pr-target-layers p) last) 1
                  (pr-target-count p) last)
            (when (>= (pr-target-next p) (max 1 last)) (setf (pr-target-next p) 0))))))
  nil)

(defun present-pass (p g)
  "the rendering to the colour and depth targets of the state G, open -> 1, or 0 when there is
   nothing to render to"
  (declare (type present p) (type gfx g))
  (let* ((pg *present-gfx*) (want (pr-want-color p))
         (n (min 4 (gfx-ref g color-target count)))
         (w (gfx-ref g pass width)) (h (gfx-ref g pass height))
         (layers (max 1 (gfx-ref g pass layers)))
         (depth 0) (any 0) (same 1))
    (declare (type u32 layers depth) (type u1 any same))
    (when (or (= w 0) (= h 0))
      (return-from present-pass 0))
    (when (and (= (pr-pass-open p) 1) (= (pr-pass-cached p) 1)
               (= n (pr-pass-count p)) (= w (pr-pass-width p)) (= h (pr-pass-height p))
               (= layers (pr-pass-layers p))
               (or (= (pr-want-read p) 0) (= (pr-pass-read p) 1) (= (present-read-restarts) 0))
               (= (pr-pass-daddr p) (gfx-ref g depth-attachment address))
               (= (pr-pass-dfmt p) (gfx-ref g depth-target format)))
      (let ((ok 1))
        (declare (type u1 ok))
        (dotimes (i n)
          (unless (and (= (aref (pr-pass-caddr p) i) (gfx-ref g attachment i address))
                       (= (aref (pr-pass-cfmt p) i) (gfx-ref g color-target i format)))
            (setq ok 0)))
        (when (= ok 1)
          (setf (pr-pass-hits p) (+ (pr-pass-hits p) 1))
          (return-from present-pass 1))))
    (dotimes (i 4)
      (setf (aref want i) 0)
      (when (< i n)
        (let ((address (gfx-ref g attachment i address)) (format (gfx-ref g color-target i format)))
          (unless (or (= address 0) (= format 0))
            (setf (aref want i) (present-target-layers p address w h format layers))
            (unless (= (aref want i) 0) (setq any 1))))))
    (unless (or (= (gfx-ref g depth-attachment address) 0) (= (gfx-ref g depth-target format) 0))
      (setq depth (present-target-layers p (gfx-ref g depth-attachment address) w h (gfx-ref g depth-target format) layers))
      (unless (= depth 0) (setq any 1)))
    (when (= any 0)
      (return-from present-pass 0))
    (unless (and (= (pr-pass-open p) 1) (= (pr-pass-count p) n) (= (pr-pass-depth p) depth)
                 (= (pr-pass-width p) w) (= (pr-pass-height p) h) (= (pr-pass-layers p) layers))
      (setq same 0))
    (dotimes (i 4)
      (unless (= (aref want i) (aref (pr-pass-color p) i)) (setq same 0)))
    (when (and (= (pr-want-read p) 1) (= (pr-pass-read p) 0) (= (present-read-restarts) 1))
      (setq same 0))
    (when (= same 0)
      (present-end-pass p)
      (present-image-attach depth 0)
      (dotimes (i 4) (present-image-attach (aref want i) (if (= i 0) (pr-want-read p) 0)))
      (setf (pr-pass-read p) (pr-want-read p))
      (dotimes (i 8) (setf (gfx-ref pg attachment i read) 0))
      (setf (gfx-ref pg attachment 0 read) (pr-want-read p))
      (setf (gfx-ref pg color-target count) n
            (gfx-ref pg depth-attachment view) (host-vkp-image-view depth)
            (gfx-ref pg depth-target format) (if (= depth 0) 0 (present-surface-vk-format (gfx-ref g depth-target format)))
            (gfx-ref pg depth-target stencil-format) (if (= depth 0) 0 (present-surface-vk-format
                                                                         (gfx-ref g depth-target stencil-format)))
            (gfx-ref pg pass x) 0 (gfx-ref pg pass y) 0 (gfx-ref pg pass width) w (gfx-ref pg pass height) h
            (gfx-ref pg pass layers) layers)
      (dotimes (i 4)
        (setf (gfx-ref pg attachment i view) (host-vkp-image-view (aref want i))
              (aref (pr-pass-color p) i) (aref want i)))
      (let ((gfx pg))
        (vk-emit-begin-rendering *present-arena* (pr-cb p) gfx 0))
      (vka-reset *present-arena*)
      (setf (pr-pass-open p) 1 (pr-pass-count p) n (pr-pass-depth p) depth
            (pr-pass-width p) w (pr-pass-height p) h (pr-pass-layers p) layers
            (pr-pass-serial p) (+ (pr-pass-serial p) 1)))
    (dotimes (i 4)
      (setf (aref (pr-pass-caddr p) i) (if (< i n) (gfx-ref g attachment i address) 0)
            (aref (pr-pass-cfmt p) i) (if (< i n) (gfx-ref g color-target i format) 0)))
    (setf (pr-pass-daddr p) (gfx-ref g depth-attachment address)
          (pr-pass-dfmt p) (gfx-ref g depth-target format)
          (pr-pass-cached p) 1)
    1))

;;; ---- clears --------------------------------------------------------------------------------------

(defun present-clear-begin-layer (p g pg layer)
  "end the current pass and open a single-layer rendering on LAYER of P's bound targets"
  (declare (type present p) (type gfx g pg) (type u32 layer))
  (present-end-pass p)
  (let ((n (pr-pass-count p))
        (depth (pr-pass-depth p)))
    (dotimes (i 8) (setf (gfx-ref pg attachment i read) 0))
    (setf (gfx-ref pg attachment 0 read) (pr-pass-read p)
          (gfx-ref pg color-target count) n
          (gfx-ref pg depth-attachment view) (if (= depth 0) 0 (host-vkp-image-layer-view depth layer))
          (gfx-ref pg depth-target format) (if (= depth 0) 0 (present-surface-vk-format (gfx-ref g depth-target format)))
          (gfx-ref pg depth-target stencil-format) (if (= depth 0) 0 (present-surface-vk-format
                                                                       (gfx-ref g depth-target stencil-format)))
          (gfx-ref pg pass x) 0 (gfx-ref pg pass y) 0
          (gfx-ref pg pass width) (pr-pass-width p) (gfx-ref pg pass height) (pr-pass-height p)
          (gfx-ref pg pass layers) 1)
    (dotimes (i 4)
      (let ((img (aref (pr-pass-color p) i)))
        (setf (gfx-ref pg attachment i view) (if (= img 0) 0 (host-vkp-image-layer-view img layer)))))
    (let ((gfx pg))
      (vk-emit-begin-rendering *present-arena* (pr-cb p) gfx 0))
    (vka-reset *present-arena*)
    (setf (pr-pass-open p) 1 (pr-pass-cached p) 0 (pr-pass-serial p) (+ (pr-pass-serial p) 1)))
  nil)

(defun present-clear (p g)
  "the clear event of the state G, in the rendering to its targets"
  (declare (type present p) (type gfx g))
  (present-frame p)
  (let* ((pg *present-gfx*)
         (aspects (gfx-ref g clear aspects))
         (att (gfx-ref g clear attachment))
         (smask (gfx-ref g clear stencil-mask))
         (layer (gfx-ref g clear layer)))
    (declare (type u32 aspects smask layer))
    (when (= (present-pass p g) 0)
      (setf (pr-skipped p) (+ (pr-skipped p) 1))
      (return-from present-clear nil))
    (when (>= layer (pr-pass-layers p))
      (setf (pr-skipped p) (+ (pr-skipped p) 1))
      (return-from present-clear nil))
    ;; what the rendering has: the colour attachment, depth, stencil
    (if (logbitp 0 aspects)
        (when (or (>= att 4) (= (aref (pr-pass-color p) att) 0)) (setq aspects 0))
        (progn
          (when (= (pr-pass-depth p) 0) (setq aspects 0))
          (when (= (gfx-ref pg depth-target stencil-format) 0) (setq aspects (logand aspects 2)))
          (when (= smask 0) (setq aspects (logand aspects 2)))))
    (let* ((x (min (max (gfx-ref g clear x) 0) (pr-pass-width p)))
           (y (min (max (gfx-ref g clear y) 0) (pr-pass-height p)))
           (w (min (gfx-ref g clear width) (- (pr-pass-width p) x)))
           (h (min (gfx-ref g clear height) (- (pr-pass-height p) y))))
      (if (or (= aspects 0) (= w 0) (= h 0))
          (setf (pr-skipped p) (+ (pr-skipped p) 1))
          (cond
            ((and (logbitp 0 aspects) (/= (gfx-ref g clear write-mask) #xF))
             ;; Vulkan clears every channel: the masked clear is a draw (vk-op-plan's :presenter)
             (present-clear-masked p g att (gfx-ref g clear write-mask) x y w h))
            (t
             (let* ((partial-stencil (and (not (logbitp 0 aspects)) (logbitp 2 aspects) (/= smask #xFF)))
                    (direct-aspects (if partial-stencil (logand aspects 2) aspects)))
               (declare (type u32 direct-aspects))
               (when (/= direct-aspects 0)
                 (gfx-clear pg direct-aspects att (gfx-ref g clear r) (gfx-ref g clear g) (gfx-ref g clear b)
                            (gfx-ref g clear a) (gfx-ref g clear depth) (gfx-ref g clear stencil) x y w h)
                 (setf (gfx-ref pg clear layer) layer)
                 (let ((gfx pg))
                   (vk-emit-clear *present-arena* (pr-cb p) gfx))
                 (vka-reset *present-arena*)
                 (setf (pr-clears p) (+ (pr-clears p) 1)))
               (when partial-stencil
                 (present-clear-stencil p g smask x y w h layer))))))))
  nil)

(defun present-clear-vertex (at x y r g b a)
  "a vertex of the masked clear at AT: position (X Y 0 1) in clip coordinates, colour (R G B A)"
  (declare (type u32 at) (type single-float x y r g b a))
  (host-vkp-put32 at (f32-bits x)) (host-vkp-put32 (+ at 4) (f32-bits y))
  (host-vkp-put32 (+ at 8) 0) (host-vkp-put32 (+ at 12) (f32-bits 1.0))
  (host-vkp-put32 (+ at 16) (f32-bits r)) (host-vkp-put32 (+ at 20) (f32-bits g))
  (host-vkp-put32 (+ at 24) (f32-bits b)) (host-vkp-put32 (+ at 28) (f32-bits a))
  nil)

(defun present-clear-masked (p g att mask x y w h)
  "the clear event of G on colour attachment ATT, of the channels in MASK (bits R G B A) only,
   in the rectangle X Y W H of the rendering: two triangles of the clear colour drawn with
   that colour write mask (matching float, UINT or SINT shader pair; the other attachments'
   masks are 0)"
  (declare (type present p) (type gfx g) (type u8 att) (type u4 mask) (type u32 x y w h))
  (when (= mask 0)                                      ; no channel: nothing to write
    (setf (pr-skipped p) (+ (pr-skipped p) 1))
    (return-from present-clear-masked nil))
  (let* ((n (max 1 (min 4 (gfx-ref *present-gfx* color-target count))))   ; the rendering's attachments
         (nk (vk-format-numeric-kind (present-surface-vk-format (gfx-ref g color-target att format))))
         (vs (if (= nk 0) (pr-vs p) (aref (pr-cvs p) nk)))
         (cidx (if (= nk 0) 0 (+ (* (- nk 1) 4) att)))
         (fs (cond ((/= nk 0) (aref (pr-cifs p) cidx))
                   ((= n 1) (pr-fs p))
                   (t (aref (pr-cfs p) n)))))
    (declare (type u8 nk cidx) (type u64 vs fs))
    (when (and (/= nk 0) (= vs 0))
      (setq vs (present-shader-module *present-arena* (pr-device p) 0 nk))
      (vka-reset *present-arena*)
      (setf (aref (pr-cvs p) nk) vs))
    (when (= fs 0)
      (setq fs (present-shader-module *present-arena* (pr-device p) n nk att))
      (vka-reset *present-arena*)
      (if (= nk 0)
          (setf (aref (pr-cfs p) n) fs)
          (setf (aref (pr-cifs p) cidx) fs)))
    (when (or (= vs 0) (= fs 0))
      (host-write-string "present: the masked clear's shader module was not made: a clear of channels #x")
      (host-write-hex mask 1)
      (host-write-string " (bits R G B A) is not drawn")
      (host-newline)
      (setf (pr-skipped p) (+ (pr-skipped p) 1))
      (return-from present-clear-masked nil))
    (present-clear-quad p g att mask 0 0 vs fs nk x y w h (gfx-ref g clear layer)))
  nil)

(defun present-clear-stencil (p g smask x y w h layer)
  "draw a quad replacing only the stencil bits in SMASK in rectangle X Y W H on layer LAYER"
  (declare (type present p) (type gfx g) (type u32 smask x y w h layer))
  (let ((sref (logand (gfx-ref g clear stencil) #xFF)))
    (declare (type u32 sref))
    (present-clear-quad p g 0 0 smask sref (pr-vs p) (pr-fs p) 0 x y w h layer))
  nil)

(defun present-clear-quad (p g att color-mask stencil-mask stencil-ref vs fs nk x y w h layer)
  "execute a masked colour or stencil clear quad draw, opening a single-layer view when LAYER > 0"
  (declare (type present p) (type gfx g) (type u8 att nk) (type u4 color-mask)
           (type u32 stencil-mask stencil-ref x y w h layer) (type u64 vs fs))
  (if (= layer 0)
      (present-clear-draw p g att color-mask stencil-mask stencil-ref vs fs nk x y w h)
      (progn
        (present-clear-begin-layer p g *present-gfx* layer)
        (present-clear-draw p g att color-mask stencil-mask stencil-ref vs fs nk x y w h)
        (present-end-pass p)))
  nil)

(defun present-clear-draw (p g att mask stencil-mask stencil-ref vs fs nk x y w h)
  "PRESENT-CLEAR-MASKED / PRESENT-CLEAR-STENCIL draw, with vertex shader VS, fragment shader FS and numeric kind NK"
  (declare (type present p) (type gfx g) (type u8 att nk) (type u4 mask)
           (type u32 stencil-mask stencil-ref x y w h) (type u64 vs fs))
  (let* ((cg *present-clear-gfx*) (a *present-arena*) (cb (pr-cb p))
         (pw (float (pr-pass-width p) 1.0)) (ph (float (pr-pass-height p) 1.0))
         (x0 (- (/ (* 2.0 (float x 1.0)) pw) 1.0)) (x1 (- (/ (* 2.0 (float (+ x w) 1.0)) pw) 1.0))
         (y0 (- (/ (* 2.0 (float y 1.0)) ph) 1.0)) (y1 (- (/ (* 2.0 (float (+ y h) 1.0)) ph) 1.0))
         (r (gfx-ref g clear r)) (gr (gfx-ref g clear g)) (b (gfx-ref g clear b)) (al (gfx-ref g clear a))
         (rgba (vk-value VK_FORMAT_R32G32B32A32_SFLOAT))
         (colfmt (case nk
                   (1 (vk-value VK_FORMAT_R32G32B32A32_UINT))
                   (2 (vk-value VK_FORMAT_R32G32B32A32_SINT))
                   (otherwise rgba))))
    ;; the pipeline: the rendering's formats, the clear's shaders and vertices, its write mask
    (present-copy-gfx cg g)
    (dotimes (i 8)
      (setf (gfx-ref cg color-target i format)
            (if (and (< i 4) (/= (aref (pr-pass-color p) i) 0)) (present-surface-vk-format (gfx-ref g color-target i format)) 0)
            (gfx-ref cg blend i enable) 0
            (gfx-ref cg blend i write-enable) 1
            (gfx-ref cg blend i write-mask) (if (and (= i att) (/= mask 0)) mask 0)))
    (setf (gfx-ref cg color-target count) (gfx-ref *present-gfx* color-target count)
          (gfx-ref cg blend count) (gfx-ref *present-gfx* color-target count)
          (gfx-ref cg depth-target format)
          (if (= (pr-pass-depth p) 0) 0 (present-surface-vk-format (gfx-ref g depth-target format)))
          (gfx-ref cg depth-target stencil-format)
          (if (= (pr-pass-depth p) 0) 0 (present-surface-vk-format (gfx-ref g depth-target stencil-format)))
          (gfx-ref cg program (gfx-code shade-stage vertex) identity) vs (gfx-ref cg program (gfx-code shade-stage fragment) identity) fs
          (gfx-ref cg primitive topology) (gfx-code topology triangle-list) (gfx-ref cg primitive restart) 0
          (gfx-ref cg vertex-binding count) 1 (gfx-ref cg vertex-binding 0 stride) 32
          (gfx-ref cg vertex-binding 0 input-rate) (gfx-code input-rate vertex) (gfx-ref cg vertex-binding 0 divisor) 1
          (gfx-ref cg raster discard) 0 (gfx-ref cg raster cull-mode) (gfx-code cull-mode none)
          (gfx-ref cg raster polygon-mode-front) (gfx-code polygon-mode fill)
          (gfx-ref cg raster polygon-mode-back) (gfx-code polygon-mode fill)
          (gfx-ref cg depth test) 0 (gfx-ref cg depth write) 0 (gfx-ref cg depth bounds-test) 0
          (gfx-ref cg alpha-test enable) 0 (gfx-ref cg logic-op enable) 0
          (gfx-ref cg multisample samples) 1 (gfx-ref cg multisample alpha-to-coverage) 0
          (gfx-ref cg viewport count) 1 (gfx-ref cg scissor count) 1)
    (if (= stencil-mask 0)
        (setf (gfx-ref cg stencil test) 0)
        (progn
          (setf (gfx-ref cg stencil test) 1)
          (dotimes (face 2)
            (setf (gfx-ref cg stencil-face face fail-op) (gfx-code stencil-op keep)
                  (gfx-ref cg stencil-face face depth-fail-op) (gfx-code stencil-op keep)
                  (gfx-ref cg stencil-face face pass-op) (gfx-code stencil-op replace)
                  (gfx-ref cg stencil-face face compare) (gfx-code compare-op always)
                  (gfx-ref cg stencil-face face compare-mask) #xFF
                  (gfx-ref cg stencil-face face write-mask) stencil-mask
                  (gfx-ref cg stencil-face face reference) stencil-ref))))
    (dotimes (i 16)
      (setf (gfx-ref cg vertex-attribute i enable) 0))
    (setf (gfx-ref cg vertex-attribute 0 enable) 1 (gfx-ref cg vertex-attribute 0 binding) 0
          (gfx-ref cg vertex-attribute 0 format) rgba (gfx-ref cg vertex-attribute 0 offset) 0
          (gfx-ref cg vertex-attribute 3 enable) 1 (gfx-ref cg vertex-attribute 3 binding) 0
          (gfx-ref cg vertex-attribute 3 format) colfmt (gfx-ref cg vertex-attribute 3 offset) 16)
    (let ((pipeline (present-pipeline p cg)) (at (present-align p)))
      (when (or (= pipeline 0) (> (+ at (* 6 32)) (pr-upload-size p)))
        (setf (pr-skipped p) (+ (pr-skipped p) 1))
        (return-from present-clear-draw nil))
      (present-clear-vertex at x0 y0 r gr b al) (present-clear-vertex (+ at 32) x1 y0 r gr b al)
      (present-clear-vertex (+ at 64) x1 y1 r gr b al) (present-clear-vertex (+ at 96) x0 y0 r gr b al)
      (present-clear-vertex (+ at 128) x1 y1 r gr b al) (present-clear-vertex (+ at 160) x0 y1 r gr b al)
      (setf (pr-upload p) (+ at (* 6 32)))
      (unless (= pipeline (pr-pipeline p))
        (vk-emit-bind-pipeline a cb pipeline)
        (setf (pr-pipeline p) pipeline))
      (setf (pr-kept-valid p) 0 (pr-dyn-valid p) 0 (pr-vb-valid p) 0)
      ;; the dynamic state of the presenter's pipelines (*present-dynamic-states*)
      (vk-emit-viewport a cb 0 0.0 0.0 pw ph 0.0 1.0)
      (vk-emit-scissor a cb 0 x y w h)
      (vk-emit-depth a cb 0 0 (gfx-code compare-op always))
      (vk-emit-raster a cb (gfx-code cull-mode none) (gfx-code front-face counter-clockwise))
      (vk-emit-stencil-reference a cb 3 (if (/= stencil-mask 0) stencil-ref 0))
      (vk-emit-blend-constants a cb 0.0 0.0 0.0 0.0)
      (vk-emit-vertex-buffer a cb 0 (present-upload-buffer-of p at) (present-upload-local p at))
      (vk-emit-draw a cb 6 1 0 0)
      (vka-reset a)
      (setf (pr-clears p) (+ (pr-clears p) 1))))
  nil)

;;; ---- pipelines and the upload buffer ----------------------------------------------------------

(defun present-pipeline (p gfx)
  "the pipeline of state GFX, from the cache or made -> its handle, 0 on failure"
  (declare (type present p) (type gfx gfx))
  (let* ((key (present-pipeline-key gfx))
         (cached (present-pipeline-find p key)))
    (declare (type u64 key cached))
    (unless (= cached 0)
      (return-from present-pipeline cached))
    ;; the cache full and every slot already evicted once in this frame: no pipeline (a skip), as the evicted
    ;; ones may still be in the frame's commands
    (unless (present-pipeline-room-p p)
      (return-from present-pipeline 0))
    (let ((handle (vk-emit-graphics-pipeline *present-arena* (pr-device p) (pr-layout p) gfx (present-dynamic))))
      (vka-reset *present-arena*)
      (unless (= handle 0)
        (present-pipeline-store p key handle
                                (gfx-ref gfx program (gfx-code shade-stage vertex) identity)
                                (gfx-ref gfx program (gfx-code shade-stage fragment) identity)))
      handle)))

(defconstant +present-writeback-limit+ (* 16 1024 1024))
(defconstant +present-writeback-chunk+ (* 8 1024 1024))

(defun present-texture-fs (p alpha-en alpha-cmp)
  "cached textured-quad fragment shader module for alpha-test ALPHA-EN and COMPARE -> handle, or 0"
  (declare (type present p) (type u8 alpha-en alpha-cmp))
  (let* ((cmp (logand alpha-cmp 7))
         (slot (if (and (= alpha-en 1) (< cmp 7)) (1+ cmp) 0)))
    (declare (type u8 cmp slot))
    (when (= (aref (pr-tex-fs p) slot) 0)
      (setf (aref (pr-tex-fs p) slot)
            (present-texture-shader-module *present-arena* (pr-device p) alpha-en cmp))
      (vka-reset *present-arena*))
    (aref (pr-tex-fs p) slot)))

(defun present-read-tile-w (w h px-bytes)
  "tile width for reading back a W x H x PX-BYTES image within the writeback buffer limit"
  (declare (type u32 w h px-bytes))
  (let ((w64 w) (h64 h) (px64 px-bytes))
    (declare (type u64 w64 h64 px64))
    (if (<= (* w64 h64 px64) +present-writeback-limit+)
        w
        (max 1 (min w (floor +present-writeback-chunk+ px-bytes))))))

(defun present-read-tile-h (w h px-bytes)
  "tile height paired with PRESENT-READ-TILE-W"
  (declare (type u32 w h px-bytes))
  (let ((w64 w) (h64 h) (px64 px-bytes))
    (declare (type u64 w64 h64 px64))
    (if (<= (* w64 h64 px64) +present-writeback-limit+)
        h
        (let ((tw64 (present-read-tile-w w h px-bytes)))
          (declare (type u64 tw64))
          (max 1 (min h (floor +present-writeback-chunk+ (* tw64 px64))))))))

(defun present-read-rect (p img x y w h offset texel-bytes aspect)
  "copy rectangle (X, Y, W, H) of IMG into the writeback buffer and wait for completion -> 0 or -1"
  (declare (type present p) (type u32 img x y w h offset texel-bytes aspect))
  (present-frame p)
  (present-end-pass p)
  (let ((rc (host-vkp-read-image-rect img x y w h offset texel-bytes aspect)))
    (declare (type s32 rc))
    (when (= rc 0)
      (present-flush p)
      (host-vkp-wait))
    rc))

(defun present-read-depth-stencil-rect (p img x y w h d-hbpp s-off s-hbpp)
  "copy depth and/or stencil aspects of rectangle (X, Y, W, H) of IMG into the writeback buffer and wait -> 0 or -1"
  (declare (type present p) (type u32 img x y w h d-hbpp s-off s-hbpp))
  (present-frame p)
  (present-end-pass p)
  (let ((ok (and (or (= d-hbpp 0)
                     (= (host-vkp-read-image-rect img x y w h 0 d-hbpp (vk-value VK_IMAGE_ASPECT_DEPTH_BIT)) 0))
                 (or (= s-hbpp 0)
                     (= (host-vkp-read-image-rect img x y w h s-off 1 (vk-value VK_IMAGE_ASPECT_STENCIL_BIT)) 0)))))
    (if ok
        (progn (present-flush p) (host-vkp-wait) 0)
        -1)))

(defun present-reserve-upload (p image use-detile bytes-a bytes-b can-flush)
  "reserve upload/detile space, flushing the active frame once if CAN-FLUSH is 1 -> offset or #xFFFFFFFF"
  (declare (type present p) (type u32 image bytes-a bytes-b) (type u8 use-detile can-flush))
  (let ((at (if (= use-detile 1)
                (detile-reserve p bytes-a bytes-b)
                (present-upload-block p bytes-a))))
    (declare (type u32 at))
    (when (and (= at #xFFFFFFFF) (= can-flush 1))
      (present-flush p)
      (present-frame p)
      (unless (= image 0)
        (host-vkp-image-use image 3))
      (setq at (if (= use-detile 1)
                   (detile-reserve p bytes-a bytes-b)
                   (present-upload-block p bytes-a))))
    at))

