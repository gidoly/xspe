;;;; hosts.lisp - the device layer the presenter needs beyond Vulkan commands (resolute vulkan).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The instance, the device, images, the upload buffer, frames and showing
;;;; one: tools/ctil/resolute/vulkan/present.c. Handles are u64, image
;;;; numbers u32 (1-based, 0 none). The reference bodies stand for a device
;;;; that records nothing: fixed handles, counted images, pixels 0; with
;;;; *PRESENT-TRACE* they print each call, next to the Vulkan trace
;;;; (*VK-TRACE*, src/isa/vk/host.lisp).

(in-package :present)

(defvar *present-trace* nil "print each reference call of the device layer")
(defvar *ref-images* 0)
(defvar *ref-image-layers* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 1))

(defun present-ref-trace (name &rest args)
  (when *present-trace*
    (format t "vkp ~A~{ ~D~}~%" name args)))

;; MODE 0: a window when a display is there, else offscreen; 1: a window; 2:
;; offscreen; plus 4: the window full screen, at the screen's resolution; 8: the
;; window's size is the user's (it does not follow HOST-VKP-VIDEO-MODE). -> 0, or a negative error: -5 for MODE 0 with a display there
;; and a build without SDL3, which has no window to give
(defhost host-vkp-open ((width u32) (height u32) (mode u32)) s32
  (setq *ref-images* 0)
  (fill *ref-image-layers* 1)
  (present-ref-trace "open" width height mode)
  0)

(defhost host-vkp-close () nil
  (present-ref-trace "close")
  nil)

(defhost host-vkp-device () u64 #xDE71CE)
(defhost host-vkp-pipeline-layout () u64 #x1A70)

;; the frame's pool of texture sets (0 with push descriptors: the device's set layout is for pushes) and
;; the sets' layout, for the planner's other plan (src/isa/vk/sampler.lisp, VK-EMIT-DESCRIPTORS)
(defhost host-vkp-texture-pool () u64 #x9001)
(defhost host-vkp-texture-set-layout () u64 #x5E71)
(defhost host-vkp-frag-sto-bindings () u32 8)
(defhost host-vkp-frag-sto-pool () u64 #x9002)
(defhost host-vkp-frag-sto-set-layout () u64 #x5E72)

;; the window's events -> 1 once it was asked to close
(defhost host-vkp-poll () s32 0)

;; the window's title, a character a call: C joins the title being written, 0 ends it and the window takes it
;; (no window: nothing). Here the title set last is kept in *REF-TITLE*
(defvar *ref-title* "")
(defvar *ref-title-chars* nil)
(defhost host-vkp-title ((c u32)) nil
  (if (= c 0)
      (setq *ref-title* (coerce (reverse *ref-title-chars*) 'string) *ref-title-chars* nil)
      (push (code-char c) *ref-title-chars*))
  nil)

;; a fact the platform knows, to the title being written: WHICH 1 the Vulkan device's name, 2 the checkout's commit
;; (short, with a + for changes not committed). Here: "the reference device", "0000000"
(defhost host-vkp-title-fact ((which u32)) nil
  (map nil (lambda (c) (push c *ref-title-chars*))
       (case which (1 "the reference device") (2 "0000000") (t "?")))
  nil)

;; a render target image of FORMAT (a VkFormat: colour or depth), in its
;; attachment layout -> its number, 0 on failure
(defhost host-vkp-image ((width u32) (height u32) (format u32)) u32
  (setq *ref-images* (+ *ref-images* 1))
  (when (< *ref-images* (length *ref-image-layers*))
    (setf (aref *ref-image-layers* *ref-images*) 1))
  (present-ref-trace "image" width height format)
  *ref-images*)

(defhost host-vkp-image-layers ((width u32) (height u32) (format u32) (layers u32)) u32
  (setq *ref-images* (+ *ref-images* 1))
  (when (< *ref-images* (length *ref-image-layers*))
    (setf (aref *ref-image-layers* *ref-images*) (max 1 layers)))
  (present-ref-trace "image-layers" width height format layers)
  *ref-images*)

(defhost host-vkp-image-view ((image u32)) u64
  (+ #xA000 image))

(defhost host-vkp-image-layer-view ((image u32) (layer u32)) u64
  (declare (ignore layer))
  (+ #xA000 image))

;; the host-visible buffer vertex and index data are copied into
;; the buffer of the upload space's chunk K; the space's bytes; a chunk's bytes (the space's
;; when it is one allocation: present.c's make_upload)
(defhost host-vkp-upload-buffer ((k u32)) u64 (+ #xB0F k))
(defhost host-vkp-writeback-size () u32 +gfx-writeback-limit+)
(defhost host-vkp-writeback-align () u32 +gfx-writeback-align+)
(defhost host-vkp-texture-bindings () u32 32)
(defhost host-vkp-upload-size () u32 #x2000000)
(defhost host-vkp-upload-chunk () u32 #x2000000)
(defhost host-vkp-upload-cached () u32 0)
(defhost host-vkp-vram-visible () u32 0)
(defhost host-vkp-host-image-copy () u32 0)
(defhost host-vkp-astc-ldr () u32 0)
;; zero-copy host memory import (VK_EXT_external_memory_host): alignment in bytes (0 when unsupported)
(defhost host-vkp-host-mem-import-align () u32 0)
(defhost host-vkp-uma-capacity () u32 0)
(defhost host-vkp-import-host-buffer ((ptr u64) (size u64)) u64
  (declare (ignore ptr size))
  0)
(defhost host-vkp-free-imported-buffer ((handle u64)) nil
  (declare (ignore handle))
  nil)

(defun present-host-mem-import-align ()
  "Minimum host pointer and size alignment (bytes) for zero-copy import, or 0 if unsupported."
  (host-vkp-host-mem-import-align))

(defun present-cap-host-mem-import ()
  "Non-zero (+GFX-CAP-HOST-MEM-IMPORT+) when the backend supports zero-copy host memory import, else 0."
  (if (> (present-host-mem-import-align) 0)
      +gfx-cap-host-mem-import+
      0))
(defhost host-vkp-present-direct () u32 0)

(defun present-cap-uma-direct ()
  "Non-zero when the active Vulkan device supports direct host-to-image uploads or unified visible VRAM."
  (declare (values u32))
  (if (or (/= (host-vkp-vram-visible) 0) (/= (host-vkp-host-image-copy) 0)) 1 0))

(defun present-cap-astc-ldr ()
  "Non-zero when the active Vulkan device supports native hardware ASTC_LDR textures."
  (declare (values u32))
  (host-vkp-astc-ldr))
(defhost host-vkp-set-present-direct ((on u32)) nil nil)
(defhost host-vkp-frame-dump () u32 0)
(defhost host-vkp-set-frame-dump ((on u32)) nil nil)
(defhost host-vkp-sync-writeback () u32 0)
(defhost host-vkp-now-ns () u64 1000000000)
(defhost host-vkp-in-flight () u32 1)
;; before a draw that reads its pixel's colour in place (set 0 binding 20): the earlier draws' writes
;; made visible to its reads
(defhost host-vkp-read-barrier ((command-buffer u64)) nil
  (present-ref-trace "read-barrier")
  nil)

;; what the device can do with FORMAT (a VkFormat), optimal tiling: bit 0
;; depth/stencil attachment, 1 colour attachment, 2 sampled, 3 transfer
;; source, 4 transfer destination, 5 storage, 6 blit source, 7 blit destination.
;; The reference device has every format, bits 0 to 4.
(defvar *ref-missing-formats* nil "Reference only: VkFormat values the reference device lacks (a test's)")
(defhost host-vkp-format-features ((format u32)) u32
  (present-ref-trace "format-features" format)
  (if (member format *ref-missing-formats*) 0 #x1F))

;; 1 when the presenter turned KEY off (a driver table line or KIT_VK_OFF, tools/ctil/resolute/vulkan/bans.h),
;; else 0. The reference device turns nothing off
(defhost host-vkp-key-off ((key string)) u32 0)

;; 1 when the presenter marked KEY preferred (a driver table "prefer" line, tools/ctil/resolute/vulkan/bans.h),
;; else 0. The reference device prefers nothing
(defhost host-vkp-key-preferred ((key string)) u32 0)

;; a line S on the error stream (here the output): what depends on the device
(defhost host-vkp-say ((s string)) nil
  (write-string s) (terpri)
  nil)

;; which of the depth/stencil formats the device can attach, a line on the error stream (here the output)
(defhost host-vkp-say-depth-formats () nil
  (format t "present: depth/stencil formats the device has: every one (the reference device)~%")
  nil)
(defhost host-vkp-put8 ((offset u32) (value u32)) nil nil)
(defhost host-vkp-put16 ((offset u32) (value u32)) nil nil)
(defhost host-vkp-put32 ((offset u32) (value u32)) nil nil)
(defhost host-vkp-put32x2 ((offset u32) (w0 u32) (w1 u32)) nil nil)   ; W0, and W1 at OFFSET + 4
(defhost host-vkp-put64 ((offset u32) (value u64)) nil nil)
(defhost host-vkp-put-bytes ((offset u32) (src (simple-array (unsigned-byte 8) (65536))) (bytes u32)) nil
  (dotimes (i bytes)
    (host-vkp-put8 (+ offset i) (aref src i)))
  nil)
(defhost host-vkp-up-get64 ((offset u32)) u64 0)
;; COUNT words of WORDS from word FROM into the upload buffer at OFFSET: a block of a shader's parameters
;; or its bulk data in one call, not a call each word (nothing when FROM + COUNT is past the 256 words)
(defhost host-vkp-put-words ((offset u32) (words (simple-array (unsigned-byte 32) (256))) (from u32) (count u32)) nil
  (declare (ignore words))
  nil)
;; COUNT words of WORDS (up to 1048576, e.g. gsm-mem or +PUT-SPAN-WORDS+) from word FROM into
;; the upload buffer at OFFSET: bulk data or GS pages in one copy
(defconstant +put-span-words+ 262144)
(defhost host-vkp-put-span ((offset u32) (words (simple-array (unsigned-byte 32) (262144))) (from u32) (count u32)) nil
  (declare (ignore words))
  nil)
;; COUNT 32-bit words of GS local memory (1048576 words = 4 MiB) from word FROM into the upload buffer at OFFSET
(defhost host-vkp-put-pages ((offset u32) (words (simple-array (unsigned-byte 32) (1048576))) (from u32) (count u32)) nil
  (declare (ignore words))
  nil)
;; COUNT 64-bit words of WORDS (a span of +PUT-SPAN64-WORDS+, the device layer's PUT_SPAN64_WORDS) from word
;; FROM into the upload buffer at OFFSET, each as its low 32 bits then its high 32 bits: bulk data held as 64-bit
;; words (a GS transfer's) in one copy, not two calls a word (nothing when FROM + COUNT is past the span)
(defconstant +put-span64-words+ 524288)
(defhost host-vkp-put-span64 ((offset u32) (words (simple-array (unsigned-byte 64) (524288))) (from u32) (count u32))
    nil
  (declare (ignore words))
  nil)
;; the upload buffer is the host's: nothing of the description reads it back
(storeless-hosts host-vkp-put8 host-vkp-put16 host-vkp-put32 host-vkp-put32x2 host-vkp-put64 host-vkp-put-words host-vkp-put-span host-vkp-put-pages host-vkp-put-span64 host-vkp-put-wmem host-vkp-zero)

;; the frame's command buffer, recording (waits for the last frame first)
(defhost host-vkp-frame-begin () u64
  (present-ref-trace "frame-begin")
  #xC0FFEE)

;; a full memory barrier between two renderings in the frame
(defhost host-vkp-pass-barrier () nil
  (present-ref-trace "pass-barrier")
  nil)

;; a surgical memory barrier covering DOMAINS (bit 0 color, bit 1 depth, bit 2 shader/tex)
(defhost host-vkp-pass-barrier-domains ((domains u32)) nil
  (present-ref-trace "pass-barrier-domains" domains)
  nil)

;; end the frame and show IMAGE (0: black): submit, present or read back
(defhost host-vkp-frame-end ((image u32)) s32
  (present-ref-trace "frame-end" image)
  0)

;; the console's output mode is WIDTH x HEIGHT: a window whose size follows it takes that size (or the largest of its
;; shape that its display takes); full screen, a size the user gave and offscreen keep theirs
(defhost host-vkp-video-mode ((width u32) (height u32)) nil
  (present-ref-trace "video-mode" width height)
  nil)

;; the shown image's size now, width + 65536 * height (the window's in pixels, or the offscreen image's)
(defvar *ref-surface-size* (+ 640 (* 65536 480)) "Reference only: the shown image's size")
(defhost host-vkp-surface-size () u32 *ref-surface-size*)

;; the frames shown from now on fill X, Y, W x H of the shown image, the rest black; W 0: all of it
(defhost host-vkp-show-rect ((x u32) (y u32) (w u32) (h u32)) nil
  (present-ref-trace "show-rect" x y w h)
  nil)

;; vertically flip the next presented frame when FLIP is non-zero (auto-cleared on frame-end)
(defhost host-vkp-set-flip-v ((flip u32)) nil
  (present-ref-trace "set-flip-v" flip)
  nil)

;; the shown frame, offscreen: pixel (x, y) as R G B A from the top byte
(defhost host-vkp-pixel ((x u32) (y u32)) u32 0)

;; the shown frame, offscreen, as a binary PPM
(defhost host-vkp-dump ((path string)) s32
  (present-ref-trace "dump")
  0)

;;; ---- textures and write-back (texture.lisp, surface.lisp) -----------------------------------------

;; a sampled image: FLAGS bit 0 cube (LAYERS = 6 per cube), bit 1 3D (DEPTH
;; slices), bit 2 views may use another format of its size (sRGB) -> its
;; number (shared with the render targets), 0 on failure
(defhost host-vkp-texture ((width u32) (height u32) (depth u32) (layers u32) (levels u32) (format u32)
                           (flags u32)) u32
  (setq *ref-images* (+ *ref-images* 1))
  (present-ref-trace "texture" width height depth layers levels format flags)
  *ref-images*)

;; forget a texture's image
(defhost host-vkp-image-free ((image u32)) nil
  (present-ref-trace "image-free" image)
  nil)

;; the VkImage of an image number
(defhost host-vkp-image-handle ((image u32)) u64
  (+ #xB000 image))

;; the concrete VkFormat an image number was created with, or 0 if unknown/invalid
(defhost host-vkp-image-format ((image u32)) u32
  (declare (ignore image))
  0)

;; 1 when the image number was created with VK_IMAGE_CREATE_MUTABLE_FORMAT_BIT, else 0
(defhost host-vkp-image-mutable ((image u32)) u32
  (declare (ignore image))
  0)

;; the generation of an image number: a freed image's number goes to the next image made, with another generation. What
;; is kept of an image by its number (a view) is kept with this
(defhost host-vkp-image-gen ((image u32)) u32
  (declare (ignore image))
  0)

;; move an image to its next use, in the frame (outside a rendering): 0
;; attachment, 1 sampled, 2 transfer source, 3 transfer destination, 4 storage (GENERAL)
(defhost host-vkp-image-use ((image u32) (use u32)) nil
  (present-ref-trace "image-use" image use)
  nil)

;; copy the upload buffer at OFFSET (packed rows) into LEVEL and LAYER (or the
;; DEPTH slices of a 3D level) of IMAGE
(defhost host-vkp-texture-copy ((image u32) (level u32) (layer u32) (width u32) (height u32) (depth u32)
                                (offset u32)) nil
  (present-ref-trace "texture-copy" image level layer width height depth offset)
  nil)

(defhost host-vkp-texture-copy-aspect ((image u32) (level u32) (layer u32) (width u32) (height u32) (depth u32)
                                       (offset u32) (aspect u32)) nil
  (present-ref-trace "texture-copy-aspect" image level layer width height depth offset aspect)
  nil)

(defhost host-vkp-texture-copy-box ((image u32) (level u32) (layer u32) (x u32) (y u32) (z u32)
                                    (width u32) (height u32) (depth u32) (offset u32) (aspect u32)) nil
  (present-ref-trace "texture-copy-box" image level layer x y z width height depth offset aspect)
  nil)

(defhost host-vkp-tex-cpu-begin ((offset u32) (bytes u32)) nil
  (declare (ignore offset bytes))
  nil)

(defhost host-vkp-tex-cpu-end () nil
  nil)

;; BYTES of guest memory at EA into the upload buffer at OFFSET, every SWAP
;; bytes reversed (0 or 1: as they are)
(defhost host-vkp-put-guest ((offset u32) (ea u32) (bytes u32) (swap u32)) nil
  (present-ref-trace "put-guest" offset ea bytes swap)
  nil)

;; BYTES of wide guest memory at EA into the upload buffer at OFFSET
(defhost host-vkp-put-wmem ((offset u32) (ea u64) (bytes u32)) nil
  (present-ref-trace "put-wmem" offset ea bytes)
  nil)
(defhost host-vkp-get-wmem ((dst (simple-array (unsigned-byte 8) (65536))) (dst-off u32) (ea u64) (bytes u32)) nil
  (declare (ignore dst dst-off))
  (present-ref-trace "get-wmem" ea bytes)
  nil)
(defhost host-vkp-copy-ssbo ((dst-off u32) (src-off u32) (bytes u32)) s32
  (present-ref-trace "copy-ssbo" dst-off src-off bytes)
  1)
(defhost host-vkp-copy-ssbo-to-tex ((image u32) (level u32) (layer u32) (width u32) (height u32) (depth u32)
                                    (src-off u32) (row-texels u32) (texel-bytes u32)) s32
  (present-ref-trace "copy-ssbo-to-tex" image level layer width height depth src-off row-texels texel-bytes)
  1)
(defhost host-vkp-copy-image-to-upload ((image u32) (width u32) (height u32) (dst-off u32)
                                        (texel-bytes u32) (aspect u32)) s32
  (present-ref-trace "copy-image-to-upload" image width height dst-off texel-bytes aspect)
  1)
(defhost host-vkp-copy-ssbo-to-upload ((up-off u32) (ssbo-off u32) (bytes u32)) s32
  (present-ref-trace "copy-ssbo-to-upload" up-off ssbo-off bytes)
  1)
(defhost host-vkp-copy-up-to-ssbo ((ssbo-off u32) (up-off u32) (bytes u32)) s32
  (present-ref-trace "copy-up-to-ssbo" ssbo-off up-off bytes)
  1)
(defhost host-vkp-ssbo-buffer () u64 #xB20)
(defhost host-vkp-ssbo-size () u32
  (* 16 1024 1024))

(defhost host-vkp-wb-to-wmem ((wb-off u32) (ea u64) (bytes u32)) nil
  (present-ref-trace "wb-to-wmem" wb-off ea bytes)
  nil)

(defhost host-vkp-nvdec-publish ((luma-ea u64) (luma-lim u32) (chroma-ea u64) (chroma-lim u32)
                                 (y-pitch u32) (uv-pitch u32) (bh u32) (ch u32)
                                 (up-y-off u32) (up-uv-off u32)) u32
  (declare (ignore luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch up-y-off up-uv-off))
  0)
(defhost host-vkp-nvdec-find ((luma-ea u64) (chroma-ea u64)) u32
  (declare (ignore luma-ea chroma-ea))
  0)
(defhost host-vkp-nvdec-info ((slot1 u32) (field u32)) u32
  (declare (ignore slot1 field))
  0)
(defhost host-vkp-nvdec-copy-to-stage ((slot1 u32) (luma-ea u64) (chroma-ea u64) (gen u32)
                                       (dst-y-off u32) (dst-uv-off u32)) u32
  (declare (ignore slot1 luma-ea chroma-ea gen dst-y-off dst-uv-off))
  0)
(defhost host-vkp-nvdec-invalidate-va ((va u64) (bytes u64)) u32
  (declare (ignore va bytes))
  0)
(defhost host-vkp-nvdec-invalidate-ch ((ch u32)) nil
  (declare (ignore ch))
  nil)

;; zero BYTES of the upload buffer at OFFSET
(defhost host-vkp-zero ((offset u32) (bytes u32)) nil
  (present-ref-trace "zero" offset bytes)
  nil)

;; COUNT indices of guest memory at EA, big-endian, 4 bytes each when WIDE is 1
;; else 2, into the upload buffer at OFFSET as u32, RESTART-INDEX as all ones
;; when RESTART is 1 -> the largest other index but all ones in the low word, the smallest in the high
;; word (0 and 0 for none), all ones when they do not fit: a draw's index array in one call
(defhost host-vkp-put-indices ((offset u32) (ea u32) (count u32) (wide u32) (restart u32) (restart-index u32)) u64
  (present-ref-trace "put-indices" offset ea count wide restart restart-index)
  (let ((largest 0) (smallest #xFFFFFFFF))
    (dotimes (k count)
      (let ((i (if (= wide 1) (mem-read 32 (wrap 32 (+ ea (* 4 k)))) (mem-read 16 (wrap 32 (+ ea (* 2 k)))))))
        (unless (or (= i #xFFFFFFFF) (and (= restart 1) (= i restart-index)))
          (setq largest (max largest i) smallest (min smallest i)))))
    (logior largest (ash (min largest smallest) 32))))

;; QUAD-COUNT sequential quad-list quads from vertex FIRST expanded into 6 * QUAD-COUNT u32
;; triangle-list indices (0, 1, 2, 0, 2, 3 per quad) at OFFSET -> 0, or -1 if they do not fit
(defhost host-vkp-put-quad-indices ((offset u32) (quad-count u32) (first u32)) s32
  (present-ref-trace "put-quad-indices" offset quad-count first)
  0)

;; the RSX's 1872 words of transform constants into the upload buffer at
;; OFFSET, zeros after them to BYTES: a draw's vertex constant bank in one call
;; (the words come from the host's memory: the upload buffer is not read)
(defhost host-vkp-put-constants ((offset u32) (words (simple-array (unsigned-byte 32) (1872))) (bytes u32)) nil
  (declare (ignore words))
  (present-ref-trace "put-constants" offset bytes)
  nil)

;; COUNT elements of BYTES of guest memory, STRIDE apart from EA, into the upload
;; buffer STEP apart from OFFSET, every SWAP bytes reversed: an array of
;; interleaved vertices in one call
(defhost host-vkp-put-guest-strided ((offset u32) (ea u32) (count u32) (stride u32) (bytes u32) (step u32) (swap u32))
    nil
  (present-ref-trace "put-guest-strided" offset ea count stride bytes step swap)
  nil)

;; blit WIDTH x HEIGHT texels of level 0, layer 0 of colour image SRC onto LEVEL,
;; LAYER of DST, nearest: the device's own reading of SRC's format (a compressed
;; one decoded) written in DST's; SRC moved to transfer source, DST to transfer
;; destination first (both formats must blit: HOST-VKP-FORMAT-FEATURES bits 6 and
;; 7; images of one format are copied) -> 1, 0 when it was not recorded
(defhost host-vkp-image-blit ((src u32) (dst u32) (level u32) (layer u32) (width u32) (height u32)) u32
  (present-ref-trace "image-blit" src dst level layer width height)
  1)

(defhost host-vkp-copy-image-slice ((dst u32) (dst-slice u32) (src u32) (width u32) (height u32)) u32
  (present-ref-trace "copy-image-slice" dst dst-slice src width height)
  1)

(defhost host-vkp-copy-image-mip ((dst u32) (dst-level u32) (src u32) (width u32) (height u32)) u32
  (present-ref-trace "copy-image-mip" dst dst-level src width height)
  1)

(defhost host-vkp-image-geom ((image u32) (out (simple-array (unsigned-byte 32) (7)))) u32
  (if (= image 0)
      0
      (let ((ly (if (< image (length *ref-image-layers*)) (aref *ref-image-layers* image) 1)))
        (declare (type u32 ly))
        (setf (aref out 0) 16 (aref out 1) 16 (aref out 2) 1
              (aref out 3) (max 1 ly) (aref out 4) 1 (aref out 5) 37 (aref out 6) 0)
        1)))

(defhost host-vkp-copy-image-all ((dst u32) (src u32)) u32
  (present-ref-trace "copy-image-all" dst src)
  (if (or (= dst 0) (= src 0) (= dst src)) 0 1))

(defhost host-vkp-blit-image-rect ((dst u32) (src u32) (dx u32) (dy u32) (dw u32) (dh u32)
                                   (sx u32) (sy u32) (sw u32) (sh u32) (dst-layer u32) (src-layer u32)
                                   (flags u8)) u32
  (present-ref-trace "blit-image-rect" dst src dx dy dw dh sx sy sw sh dst-layer src-layer flags)
  (let ((dl (if (and (> dst 0) (< dst (length *ref-image-layers*))) (aref *ref-image-layers* dst) 1))
        (sl (if (and (> src 0) (< src (length *ref-image-layers*))) (aref *ref-image-layers* src) 1)))
    (declare (type u32 dl sl))
    (if (or (= dst 0) (= src 0) (= dw 0) (= dh 0) (= sw 0) (= sh 0)
            (>= dst-layer (max 1 dl)) (>= src-layer (max 1 sl)))
        0 1)))

;; copy level 0 of IMAGE (WIDTH x HEIGHT texels of TEXEL-BYTES; a depth
;; image's depth aspect) to the write-back buffer at OFFSET -> 0, -1 if it
;; does not fit
(defhost host-vkp-read-image ((image u32) (width u32) (height u32) (offset u32) (texel-bytes u32)) s32
  (present-ref-trace "read-image" image width height offset texel-bytes)
  0)

(defhost host-vkp-read-image-aspect ((image u32) (width u32) (height u32) (offset u32) (texel-bytes u32)
                                     (aspect u32)) s32
  (present-ref-trace "read-image-aspect" image width height offset texel-bytes aspect)
  0)

(defhost host-vkp-read-image-rect ((image u32) (x u32) (y u32) (width u32) (height u32)
                                   (offset u32) (texel-bytes u32) (aspect u32)) s32
  (present-ref-trace "read-image-rect" image x y width height offset texel-bytes aspect)
  0)

;; wait for the GPU to finish what was submitted: the write-back buffer is then filled
(defhost host-vkp-wait () nil
  (present-ref-trace "wait")
  nil)

;; wait only for the most recently submitted slot's fence (per-slot readback wait)
(defhost host-vkp-wait-last () nil
  (present-ref-trace "wait-last")
  nil)

(defparameter *ref-vk-timeline* 0)
(declaim (type u64 *ref-vk-timeline*))

(defhost host-vkp-timeline-submitted () u64
  *ref-vk-timeline*)

(defhost host-vkp-timeline-completed () u64
  *ref-vk-timeline*)

(defhost host-vkp-wait-timeline ((ticket u64)) nil
  (present-ref-trace "wait-timeline" ticket)
  nil)

;; BYTES of the write-back buffer at OFFSET into guest memory at EA, every SWAP bytes reversed
(defhost host-vkp-get-guest ((ea u32) (offset u32) (bytes u32) (swap u32)) nil
  (present-ref-trace "get-guest" ea offset bytes swap)
  nil)

;; HEIGHT packed rows of ROW-BYTES from the write-back buffer at OFFSET into guest memory at EA
;; with stride DST-PITCH, every SWAP bytes reversed, in one call
(defhost host-vkp-get-guest-rect ((ea u32) (offset u32) (row-bytes u32) (height u32) (dst-pitch u32) (swap u32)) nil
  (present-ref-trace "get-guest-rect" ea offset row-bytes height dst-pitch swap)
  nil)

;; bytes X to X-END of rows Y to Y-END of a tile of 256 bytes by 64 rows, in the write-back buffer ROW-BYTES apart from
;; OFFSET on, into the 16 KiB of guest memory that the tile's first byte, EA, lies in: unit K of 32 bytes of row R goes
;; to EA XOR word 8 R + K of PLACES. Every SWAP bytes reversed, in one call
(defhost host-vkp-get-guest-units ((ea u32) (offset u32) (row-bytes u32)
                                   (places (simple-array (unsigned-byte 16) (512)))
                                   (x u32) (x-end u32) (y u32) (y-end u32) (swap u32)) nil
  (declare (ignore places))
  (present-ref-trace "get-guest-units" ea offset row-bytes x x-end y y-end swap)
  nil)

;; defer display/surface write-back of IMAGE (WIDTH x HEIGHT x TEXEL-BYTES) to guest EA (stride DST-PITCH,
;; byte swap SWAP): elided across flips and materialized on demand before pixel/dump/free -> 0 or -1
(defhost host-vkp-defer-writeback ((image u32) (width u32) (height u32) (texel-bytes u32) (ea u32) (dst-pitch u32) (swap u32)) s32
  (present-ref-trace "defer-writeback" image width height texel-bytes ea dst-pitch swap)
  0)

;; a little-endian word of BYTES (1, 2, 4) of the write-back buffer
(defhost host-vkp-get ((offset u32) (bytes u32)) u32 0)
;; COUNT 32-bit words of the write-back buffer at OFFSET into WORDS (1048576 words = 4 MiB) from word FROM in one copy
(defhost host-vkp-get-span ((offset u32) (words (simple-array (unsigned-byte 32) (1048576))) (from u32) (count u32)) nil
  (declare (ignore offset words from count))
  nil)
;; the 64-bit FNV-1a of PIXELS RGBA8 pixels of the write-back buffer at OFFSET, each pixel's R G B as one
;; word R << 16 | G << 8 | B (the PS2's picture hash, src/sys/ps2/present.lisp); 0 when they do not fit
(defhost host-vkp-hash-rgb ((offset u32) (pixels u32)) u64 0)
;; the same hash of picture IMAGE (WIDTH x HEIGHT, RGBA8) made once its frame has run, not waited for: the
;; recording frame copies it into its slot's area of the write-back buffer (the upper half), and the hash is
;; made when that slot's fence is next waited for (its next frame's begin, host-vkp-wait), after those of
;; the frames before it -> 0, or -1 (no frame recording, the slot's frame copies one already, too large: hash
;; it now). Reference: -1
(defhost host-vkp-hash-later ((image u32) (width u32) (height u32)) s32
  (present-ref-trace "hash-later" image width height)
  -1)
;; the hashes HOST-VKP-HASH-LATER made, not yet taken; the oldest of them, taken (0 when none)
(defhost host-vkp-hashes () u32 0)
(defhost host-vkp-hash-take () u64 0)

;; the constant banks of the translated programs for the draws that follow:
;; set 1's dynamic offsets into the upload buffer (vertex, fragment)
(defhost host-vkp-bind-programs ((vp-offset u32) (fp-offset u32)) nil
  (present-ref-trace "bind-programs" vp-offset fp-offset)
  nil)

;; a GCN draw's data (set 1, binding 2: a storage buffer) from OFFSET of the upload buffer, for the
;; draws that follow (src/isel/amdspvt.lisp)
(defhost host-vkp-bind-gcn ((offset u32)) nil
  (present-ref-trace "bind-gcn" offset)
  nil)

;; GCN compute programs (src/isel/pm4vkwg.lisp): a compute pipeline of shader MODULE in the compute
;; layout (set 0: 20 combined image samplers, then 4 storage images at bindings 20..23; set 1 the
;; programs' set) -> its handle, 0 on failure
(defhost host-vkp-compute-pipeline ((module u64)) u64
  (present-ref-trace "compute-pipeline")
  #xC0DE)

;; in the frame, outside a rendering: PIPELINE over GX x GY x GZ workgroups, set 0 written by the N
;; VkWriteDescriptorSet at WRITES (their set left to fill), the data at OFFSET of the upload buffer
;; (set 1 binding 2); a barrier after: what it wrote is seen by what follows
(defhost host-vkp-compute-dispatch ((pipeline u64) (offset u32) (n u32) (writes u64) (gx u32) (gy u32) (gz u32)) s32
  (present-ref-trace "compute-dispatch" offset n gx gy gz)
  1)

(defhost host-vkp-compute-dispatch-indirect ((pipeline u64) (offset u32) (n u32) (writes u64) (arg-src u32) (arg-off u64)) s32
  (present-ref-trace "compute-dispatch-indirect" offset n arg-src (wrap 32 arg-off))
  1)

(defhost host-vkp-has-draw-indirect-count () u32 1)

(defhost host-vkp-has-draw-indirect-first-instance () u32 1)

(defhost host-vkp-has-multi-draw-indirect () u32 1)

(defhost host-vkp-max-vertex-attrib-divisor () u32 0)

(defhost host-vkp-has-vertex-attrib-zero-divisor () u32 0)

(defhost host-vkp-write-gpu-sem ((ssbo-off u32) (lo u32) (hi u32) (four-words u32) (fallback-ts u64)) u32
  (present-ref-trace "write-gpu-sem" ssbo-off lo hi four-words (wrap 32 fallback-ts))
  0)

(defhost host-vk-cmd-draw-indirect ((command-buffer u64) (buffer u64) (offset u64) (draw-count u32) (stride u32)) nil
  (declare (ignore command-buffer buffer))
  (present-ref-trace "draw-indirect" (wrap 32 offset) draw-count stride)
  nil)

(defhost host-vk-cmd-draw-indexed-indirect ((command-buffer u64) (buffer u64) (offset u64) (draw-count u32) (stride u32)) nil
  (declare (ignore command-buffer buffer))
  (present-ref-trace "draw-indexed-indirect" (wrap 32 offset) draw-count stride)
  nil)

(defhost host-vk-cmd-draw-indirect-count ((command-buffer u64) (buffer u64) (offset u64)
                                          (count-buffer u64) (count-offset u64) (max-draw-count u32) (stride u32)) nil
  (declare (ignore command-buffer buffer count-buffer))
  (present-ref-trace "draw-indirect-count" (wrap 32 offset) (wrap 32 count-offset) max-draw-count stride)
  nil)

(defhost host-vk-cmd-draw-indexed-indirect-count ((command-buffer u64) (buffer u64) (offset u64)
                                                  (count-buffer u64) (count-offset u64) (max-draw-count u32) (stride u32)) nil
  (declare (ignore command-buffer buffer count-buffer))
  (present-ref-trace "draw-indexed-indirect-count" (wrap 32 offset) (wrap 32 count-offset) max-draw-count stride)
  nil)

;; BYTES of the upload buffer at OFFSET into guest memory at EA (after host-vkp-wait: what a
;; compute program stored there)
(defhost host-vkp-upload-to-guest ((ea u32) (offset u32) (bytes u32)) nil
  (present-ref-trace "upload-to-guest" ea offset bytes)
  nil)

(defhost host-vkp-read-upload ((offset u32) (bytes u32)) s32
  (present-ref-trace "read-upload" offset bytes)
  0)

(defhost host-vkp-has-cond-render () u32 1)
(defhost host-vkp-has-sto-fmtless () u32 1)
(defmacro present-storage-fmtless-ok () `(host-vkp-has-sto-fmtless))

(defhost host-vkp-cond-begin ((buffer u64) (offset u64) (invert u32)) u32
  (declare (ignore buffer))
  (present-ref-trace "cond-begin" (wrap 32 offset) invert)
  1)

(defhost host-vkp-cond-end () nil
  (present-ref-trace "cond-end")
  nil)

(defhost host-vkp-read-upload-at ((offset u32) (dst-off u32) (bytes u32)) s32
  (present-ref-trace "read-upload-at" offset dst-off bytes)
  0)

;; a debugging mode of the translated programs (the setting SHADE_DEBUG, a
;; number): 1 every fragment magenta, to see what is rasterised. Reference: 0.
(defhost host-vkp-shade-debug () u32
  0)

;; submit what the frame recorded without showing it (host-vkp-wait waits for it)
(defhost host-vkp-flush () nil
  (present-ref-trace "flush")
  (setq *ref-vk-timeline* (+ *ref-vk-timeline* 1))
  nil)

;; submit what the frame recorded without showing it and flip the active 2-slot upload half
(defhost host-vkp-flush-flip-upload () nil
  (present-ref-trace "flush-flip-upload")
  (setq *ref-vk-timeline* (+ *ref-vk-timeline* 1))
  nil)

;; occlusion queries (SAMPLES_PASSED): begin/end inside a rendering, remaining slots, clear, read accumulated sum
(defhost host-vkp-query-begin () u32
  (present-ref-trace "query-begin")
  0)
(defhost host-vkp-query-end () nil
  (present-ref-trace "query-end")
  nil)
(defhost host-vkp-query-room () u32
  0)
(defhost host-vkp-query-clear () nil
  (present-ref-trace "query-clear")
  nil)
(defhost host-vkp-query-read () u64
  0)
;; batched occlusion query marks: snapshot current range since clear -> 1-based mark ID (0 if full/unavailable),
;; read accumulated result after flush+wait, reset all marks
(defhost host-vkp-query-mark () u32
  (present-ref-trace "query-mark")
  0)
(defhost host-vkp-query-mark-read ((id u32)) u64
  (declare (ignore id))
  0)
(defhost host-vkp-query-marks-reset () nil
  (present-ref-trace "query-marks-reset")
  nil)
(defhost host-vkp-query-copy-mark ((id u32) (dst-off u32) (max-segs u32)) u32
  (declare (ignore id dst-off max-segs))
  #xFFFFFFFF)
;; stream-out device-local buffers (set 2 bindings 8..11 + dynamic params binding 12)
(defhost host-vkp-so-buf-make ((bytes u64)) u64
  (declare (ignore bytes))
  0)
(defhost host-vkp-so-buf-free ((buf u64)) nil
  (declare (ignore buf))
  nil)
(defhost host-vkp-so-bind ((cb u64) (b0 u64) (b1 u64) (b2 u64) (b3 u64) (param-off u32)) u32
  (declare (ignore cb b0 b1 b2 b3 param-off))
  0)
(defhost host-vkp-so-barrier ((cb u64) (buf u64)) nil
  (declare (ignore cb buf))
  nil)
(defhost host-vkp-so-copy-to-upload ((cb u64) (buf u64) (src-off u64) (dst-off u32) (bytes u32)) u32
  (declare (ignore cb buf src-off dst-off bytes))
  0)

(declaim (type u64 *present-wait-gen*))
(defparameter *present-wait-gen* 0 "monotonic counter incremented whenever a GPU presenter wait completes")

(defun present-wait-gen ()
  "Return the monotonic GPU wait generation counter."
  (declare (values u64))
  *present-wait-gen*)

;; a front end's waits and occlusion queries, as neutral entries (src/sys/nx/gpudraw.lisp): over the calls above
(defmacro present-gpu-wait ()
  "the GPU's work submitted so far, finished"
  `(progn
     (maybe-prof-wait +pconc-wait-site-generic+ (host-vkp-wait))
     (setq *present-wait-gen* (wrap 64 (+ *present-wait-gen* 1)))
     nil))
(defmacro present-query-count ()
  "the samples the occlusion queries counted since their clear"
  `(host-vkp-query-read))
(defmacro present-query-clear ()
  "the occlusion queries' count back to 0"
  `(host-vkp-query-clear))
(defmacro present-query-room ()
  "the occlusion queries the frame can still begin, 0 for none"
  `(host-vkp-query-room))
(defmacro present-query-mark ()
  "snapshot the occlusion queries since the last clear -> 1-based mark ID, 0 if unavailable or full"
  `(host-vkp-query-mark))
(defmacro present-query-mark-read (id)
  "the samples accumulated for mark ID after flush + wait, or the drained total for ID 0"
  `(host-vkp-query-mark-read ,id))
(defmacro present-query-marks-reset ()
  "release all batched occlusion query marks"
  `(host-vkp-query-marks-reset))

;;; ---- the rasterizers' memory (raster.lisp) ------------------------------------------------------
;;; An R16_UINT or R32_UINT image a GPU's own memory is kept in, written by
;;; compute shaders whose parameters are blocks of the upload buffer (bulk
;;; data: the whole chunk a block lies in, binding 3); an output picture
;;; they show. The reference records nothing.

;; the memory, WIDTH x HEIGHT texels of BITS (16 or 32) bits, zero -> 0, or negative
(defhost host-vkp-raster-open ((width u32) (height u32) (bits u32)) s32
  (present-ref-trace "raster-open" width height bits)
  0)

;; dedicated batch records/states buffer of SIZE bytes in KIND (0 host-cached, 1 host-wc, 2 device-mapped) -> 0 or -1
(defhost host-vkp-recs-open ((size u32) (kind u32)) s32
  (present-ref-trace "recs-open" size kind)
  0)
(defhost host-vkp-recs-put32 ((offset u32) (value u32)) nil nil)
(defhost host-vkp-recs-put-span ((offset u32) (words (simple-array (unsigned-byte 32) (262144))) (from u32) (count u32)) nil
  (declare (ignore words))
  nil)
(storeless-hosts host-vkp-recs-put32 host-vkp-recs-put-span)

;; the bytes from an upload chunk's start that a shader's bulk data (binding 3) reaches: the chunk's, or
;; the device's maxStorageBufferRange when that is less
(defhost host-vkp-raster-data-range () u32
  #x8000000)

;; 1 when the device takes shaders with 64-bit floats (shaderFloat64), else 0
(defhost host-vkp-shader-float64 () u32
  1)

;; 1 when the device takes shaders with 64-bit integers (shaderInt64), else 0
(defhost host-vkp-shader-int64 () u32
  1)

;; 1 when the device takes cube-array image views and SampledCubeArray shaders (imageCubeArray), else 0
(defhost host-vkp-image-cube-array () u32
  1)

;; 1 when the device was created with tessellationShader, else 0
(defhost host-vkp-tess-ok () u32
  1)

;; 1 when the device was created with geometryShader, else 0
(defhost host-vkp-geom-ok () u32
  1)

;; a compute pipeline of shader MODULE in the raster layout -> its handle, 0 on failure; it
;; destroys MODULE, and the pipeline lives until the presenter closes
(defhost host-vkp-raster-pipeline ((module u64)) u64
  (present-ref-trace "raster-pipeline")
  #x7A57)

;; PR 10: hazard-driven raster barrier before a compute/transfer pass: KIND 0 :none, 1 :wait (execution only),
;; 2 :visible (memory barrier); SRC-STAGE / DST-STAGE: 1 compute, 2 transfer
(defhost host-vkp-raster-barrier ((kind u32) (src-stage u32) (dst-stage u32)) nil
  (present-ref-trace "raster-barrier" kind src-stage dst-stage)
  nil)

;; PIPELINE over GX x GY workgroups (8 x 8) with the parameters at OFFSET (caller emits pre-barrier)
(defhost host-vkp-raster-dispatch ((pipeline u64) (offset u32) (gx u32) (gy u32)) nil
  (present-ref-trace "raster-dispatch" offset gx gy)
  nil)

;; same as host-vkp-raster-dispatch, with binding 3 bound to the dedicated recs buffer
(defhost host-vkp-raster-dispatch-recs ((pipeline u64) (offset u32) (gx u32) (gy u32)) nil
  (present-ref-trace "raster-dispatch-recs" offset gx gy)
  nil)

;; the upload buffer at OFFSET (W x H texels, rows packed) into the memory at (X, Y)
(defhost host-vkp-raster-upload ((x u32) (y u32) (w u32) (h u32) (offset u32)) nil
  (present-ref-trace "raster-upload" x y w h offset)
  nil)

;; the memory's rectangle into the write-back buffer at OFFSET, rows packed -> 0, or -1
(defhost host-vkp-raster-read ((x u32) (y u32) (w u32) (h u32) (offset u32)) s32
  (present-ref-trace "raster-read" x y w h offset)
  0)

;; NRUNS disjoint runs of GS pages (STARTS[i]..STARTS[i]+COUNTS[i]-1) into wb at STARTS[i]*8192 in one copy -> 0 or -1
(defhost host-vkp-raster-read-runs ((starts (simple-array (unsigned-byte 32) (256)))
                                    (counts (simple-array (unsigned-byte 32) (256)))
                                    (nruns u32)) s32
  (declare (ignore starts counts))
  (present-ref-trace "raster-read-runs" nruns)
  0)

;; the output picture, W x H RGBA8 (binding 2) -> its image number, 0 on failure
(defhost host-vkp-raster-output ((w u32) (h u32)) u32
  (present-ref-trace "raster-output" w h)
  1)

;; VK_EXT_mesh_shader support query, pipeline creation/free, and draw command
(defhost host-vkp-mesh-supported () u32
  0)
(defhost host-vkp-mesh-pipeline ((ts-mod u64) (ms-mod u64) (fs-mod u64) (color-fmt u32) (depth-fmt u32) (flags u32)) u64
  (declare (ignore ts-mod ms-mod fs-mod color-fmt depth-fmt flags))
  0)
(defhost host-vkp-mesh-pipeline-free ((pipeline u64)) nil
  (declare (ignore pipeline))
  nil)
(defhost host-vkp-cmd-draw-mesh-tasks ((cb u64) (gx u32) (gy u32) (gz u32)) nil
  (present-ref-trace "draw-mesh-tasks" cb gx gy gz)
  nil)

;; Persistent device-local GPU buffer pool (pbuf_pool.h + pbufcache.lisp)
(defhost host-vkp-pbuf-supported-p () u32
  0)
(defhost host-vkp-pbuf-alloc ((bytes u32)) u64
  (declare (ignore bytes))
  0)
(defhost host-vkp-pbuf-free ((handle u64)) nil
  (declare (ignore handle))
  nil)
(defhost host-vkp-pbuf-patch ((handle u64) (dst-off u32) (upload-off u32) (bytes u32)) u32
  (declare (ignore handle dst-off upload-off bytes))
  0)

;;; ---- secondary Vulkan compute offload slots (XSPE_GPU_MULTI=ON, docs/multigpu.md Step 2) ----------

(defconstant +vkp-slot-spv-max+ 4096)
(defconstant +vkp-slot-params-max+ 64)
(defconstant +vkp-slot-data-max+ 65536)

(defvar *ref-vkp-slot-open* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
  "Reference only: 1 while secondary compute slot i is open")
(defvar *ref-vkp-slot-wait-fail* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
  "Reference only: 1 forces host-vkp-slot-wait on slot i to fail with -1")
(defvar *ref-vkp-slot-probe-ns* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 50000)
  "Reference only: synthetic empty-submit probe nanoseconds per secondary compute slot")
(defvar *ref-vkp-slot-last-ns* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 100000)
  "Reference only: synthetic last completed dispatch+wait nanoseconds per secondary compute slot")
(defvar *ref-vkp-slot-hook* nil
  "Reference only: optional dispatch callback (slot spv spv-n params params-n data data-off data-n gx gy gz)")

(defhost host-vkp-slot-open ((slot u32) (has-bdf u32)
                             (pci-domain u32) (pci-bus u32) (pci-dev u32) (pci-fn u32)) s32
  (present-ref-trace "slot-open" slot has-bdf pci-domain pci-bus pci-dev pci-fn)
  (cond ((>= slot 8) -1)
        ((and (/= has-bdf 0)
              (or (> pci-domain #xFFFF) (> pci-bus #xFF) (>= pci-dev 32) (>= pci-fn 8)))
         -1)
        (t (setf (aref *ref-vkp-slot-open* slot) 1) 0)))

(defhost host-vkp-slot-device ((slot u32)) u64
  (if (and (< slot 8) (= (aref *ref-vkp-slot-open* slot) 1))
      (+ #x51070000 slot)
      0))

(defhost host-vkp-slot-dispatch ((slot u32)
                                 (spv (simple-array (unsigned-byte 32) (4096))) (spv-n u32)
                                 (params (simple-array (unsigned-byte 32) (64))) (params-n u32)
                                 (data (simple-array (unsigned-byte 32) (65536))) (data-off u32) (data-n u32)
                                 (gx u32) (gy u32) (gz u32)) s32
  (present-ref-trace "slot-dispatch" slot gx gy gz)
  (if (or (>= slot 8) (= (aref *ref-vkp-slot-open* slot) 0)
          (= spv-n 0) (> spv-n +vkp-slot-spv-max+)
          (> params-n +vkp-slot-params-max+)
          (> data-off +vkp-slot-data-max+)
          (> data-n (- +vkp-slot-data-max+ data-off))
          (= gx 0) (= gy 0) (= gz 0))
      -1
      (progn
        (when *ref-vkp-slot-hook*
          (funcall *ref-vkp-slot-hook* slot spv spv-n params params-n data data-off data-n gx gy gz))
        0)))

(defhost host-vkp-slot-wait ((slot u32)) s32
  (present-ref-trace "slot-wait" slot)
  (if (and (< slot 8) (= (aref *ref-vkp-slot-open* slot) 1) (= (aref *ref-vkp-slot-wait-fail* slot) 0))
      0
      -1))

(defhost host-vkp-slot-probe-ns ((slot u32)) u64
  (if (and (< slot 8) (= (aref *ref-vkp-slot-open* slot) 1))
      (aref *ref-vkp-slot-probe-ns* slot)
      0))

(defhost host-vkp-slot-last-ns ((slot u32)) u64
  (if (and (< slot 8) (= (aref *ref-vkp-slot-open* slot) 1))
      (aref *ref-vkp-slot-last-ns* slot)
      0))

(defhost host-vkp-slot-close ((slot u32)) nil
  (present-ref-trace "slot-close" slot)
  (when (< slot 8)
    (setf (aref *ref-vkp-slot-open* slot) 0))
  nil)

;;; ---- host settings of the Vulkan presenter (tools/ctil/resolute/vulkan/present.c) ------------------

(define-host-setting "VK_DEVICE" "N"
  "the Vulkan physical device by index (default: the build's XSPE_VK_GPU in a device build, else the first discrete GPU)")
(define-host-setting "VK_OFF" "KEYS"
  "Vulkan extensions and commands turned off, a comma list, as the driver table turns them off (default: none)")
(define-host-setting "VK_UPLOAD_CHUNK" "MB"
  "the upload buffer in allocations of at most MB megabytes (default: the driver's limit)")
(define-host-setting "VK_UPLOAD_HOST" "1|cached"
  "keep the upload buffer in host RAM instead of device-local host-visible memory, cached: in RAM that the CPU caches (default 0: device-local when available)")
(define-host-setting "VK_PIPELINE_RECORDS" "DIR"
  "write each graphics pipeline's state and SPIR-V to DIR before driver creation, keeping failures for replay (default: off)")
(define-host-setting "VK_SYNC_WRITEBACK" "1"
  "wait for each GPU readback synchronously instead of reading asynchronously (default 0: async)")
(define-host-setting "PRESENT_MODE" "MODE"
  "the initial Vulkan present mode: fifo, mailbox or immediate (default: the presenter's choice)")
(define-host-setting "PRESENT_TIMING" "1"
  "enable present timing telemetry (default 0: off)")
(define-host-setting "SHADE_DEBUG" "N"
  "the presenter's shader debug view, the machine's (default 0: none)")
(define-host-setting "ASYNC_PSO" "0"
  "0 disables the off-thread cold PSO compiler and compiles pipelines synchronously (default 1: enabled, off with --deterministic)")
(define-host-setting "ASYNC_REC" "0"
  "0 disables off-thread Vulkan command recording and records inline on the caller thread (default 1: enabled, off with --deterministic)")
(define-host-setting "VKP_TIMELINE_STATS" "1"
  "print Vulkan timeline semaphore ticket, wait, wait-skip, and deferred-reclaim totals on close (default 0: off)")

(host-does :gpu-wait host-vkp-wait host-vkp-wait-last host-vkp-wait-timeline
           host-vkp-flush host-vkp-flush-flip-upload host-vkp-frame-begin
           host-vkp-frame-end host-vkp-read-image host-vkp-read-image-aspect
           host-vkp-read-image-rect host-vkp-read-upload host-vkp-read-upload-at
           host-vkp-query-read host-vkp-raster-read host-vkp-raster-read-runs
           host-vkp-slot-wait)
(host-does :compile host-vkp-compute-pipeline host-vkp-raster-pipeline host-vkp-mesh-pipeline)
