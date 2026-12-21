;;;; dx12frame.lisp - dedicated Direct3D 12 presenter frames, targets, pipelines and draws.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Matches the shared :present surface (src/present/README.md) for XSPE_GPU=dx12.
;;;; Records Direct3D 12 commands through src/isa/dx12 emitters and cost-planned
;;;; dispatch (dx12-emit-*, dx12-op-case, dx12-state-change-plan) over
;;;; tools/ctil/resolute/dx12.

(in-package :present)

(declaim (notinline present-gpu-open present-gpu-close))
(defun present-gpu-open (p) (declare (type present p) (ignorable p)) nil)
(defun present-gpu-close (p) (declare (type present p) (ignorable p)) nil)

(defun present-destroy-retired (p)
  (declare (type present p))
  (present-drain-retire-queues p (>= (max 1 (host-dx12p-in-flight)) 2)
                               host-dx12-release host-dx12p-shader-free))

(defun present-drain-retired (p &optional (flush-p t))
  "Flush and wait if requested, then drain both retired resource queues on P."
  (declare (type present p))
  (present-drain-retired-with p flush-p present-flush present-wait
                              present-destroy-retired (>= (max 1 (host-dx12p-in-flight)) 2)))

(defun present-retire-shader (p mod)
  "Retire evicted shader handle MOD and invalidate/retire cached PSOs referencing it."
  (declare (type present p) (type u64 mod))
  (when (= mod 0)
    (return-from present-retire-shader nil))
  (dotimes (i (pr-shader-count p))
    (when (= (aref (pr-shader-ptr p) i) mod)
      (setf (aref (pr-shader-ptr p) i) 0
            (aref (pr-shader-len p) i) 0
            (aref (pr-shader-owned p) i) 0)))
  (present-retire-shader-with p mod present-drain-retired))

(defun present-register-shader (ptr len &optional (owned t))
  "Register shader handle PTR of byte length LEN; retire evicted owned handles on ring wrap."
  (declare (type u64 ptr) (type u32 len))
  (when (= ptr 0)
    (return-from present-register-shader nil))
  (let ((p *present*)
        (own (if owned 1 0)))
    (declare (type u8 own))
    (dotimes (i (pr-shader-count p))
      (when (= (aref (pr-shader-ptr p) i) ptr)
        (setf (aref (pr-shader-len p) i) len
              (aref (pr-shader-owned p) i) own)
        (return-from present-register-shader nil)))
    (gfx-ring-alloc-slot slot (pr-shader-count p) (pr-shader-next p) (+dx12p-max-shaders+)
        (let ((old (aref (pr-shader-ptr p) slot))
              (old-own (aref (pr-shader-owned p) slot)))
          (declare (type u64 old) (type u8 old-own))
          (setf (aref (pr-shader-ptr p) slot) 0
                (aref (pr-shader-len p) slot) 0
                (aref (pr-shader-owned p) slot) 0)
          (when (and (/= old 0) (/= old-own 0))
            (present-retire-shader p old)))
      (setf (aref (pr-shader-ptr p) slot) ptr
            (aref (pr-shader-len p) slot) len
            (aref (pr-shader-owned p) slot) own)))
  nil)

(defun present-shader-size (p ptr)
  (declare (type present p) (type u64 ptr))
  (when (= ptr 0)
    (return-from present-shader-size 0))
  (cond ((= ptr (pr-vs-ptr p)) (pr-vs-len p))
        ((= ptr (pr-ps-ptr p)) (pr-ps-len p))
        ((= ptr (pr-clear-vs-ptr p)) (pr-clear-vs-len p))
        ((= ptr (pr-clear-ps-u-ptr p)) (pr-clear-ps-u-len p))
        ((= ptr (pr-clear-ps-i-ptr p)) (pr-clear-ps-i-len p))
        ((= ptr (pr-clear-ps-f-ptr p)) (pr-clear-ps-f-len p))
        ((= ptr (pr-tex-vs-ptr p)) (pr-tex-vs-len p))
        (t
         (dotimes (i 9)
           (when (= (aref (pr-tex-ps-ptr p) i) ptr)
             (return-from present-shader-size (aref (pr-tex-ps-len p) i))))
         (dotimes (i (pr-shader-count p) 0)
           (when (= (aref (pr-shader-ptr p) i) ptr)
             (return (aref (pr-shader-len p) i)))))))

(defun present-upload-slice ()
  "Byte capacity of a single frame-in-flight upload ring slice."
  (let ((total (host-dx12p-upload-size))
        (slots (max 1 (host-dx12p-in-flight))))
    (declare (type u32 total slots))
    (if (= total 0) 0 (floor total slots))))

(defun present-reset-upload (p)
  (declare (type present p))
  (let* ((slice (present-upload-slice))
         (base (wrap 32 (* (pr-slot p) slice))))
    (declare (type u32 slice base))
    (setf (pr-upload p) base)
    (dx12a-init (pr-arena p))))

(defun present-reset (p)
  "Reset shared and DX12-specific presenter state on P."
  (declare (type present p))
  (present-reset-common p)
  (setf (pr-device p) 0
        (pr-root-sig p) 0
        (pr-cmd p) 0
        (pr-shader-count p) 0
        (pr-shader-next p) 0
        (pr-picture-put-idx p) 0
        (pr-vs-ptr p) 0
        (pr-vs-len p) 0
        (pr-ps-ptr p) 0
        (pr-ps-len p) 0
        (pr-clear-vs-ptr p) 0
        (pr-clear-vs-len p) 0
        (pr-clear-ps-u-ptr p) 0
        (pr-clear-ps-u-len p) 0
        (pr-clear-ps-i-ptr p) 0
        (pr-clear-ps-i-len p) 0
        (pr-clear-ps-f-ptr p) 0
        (pr-clear-ps-f-len p) 0
        (pr-tex-vs-ptr p) 0
        (pr-tex-vs-len p) 0)
  (dotimes (i 9)
    (setf (aref (pr-tex-ps-ptr p) i) 0
          (aref (pr-tex-ps-len p) i) 0))
  (dotimes (i (+dx12p-max-shaders+))
    (setf (aref (pr-shader-ptr p) i) 0
          (aref (pr-shader-len p) i) 0
          (aref (pr-shader-owned p) i) 0))
  (setq *present-zero-serial* #xFFFFFFFFFFFFFFFF *present-zero-cbv* 0)
  nil)

(defun present-open (width height mode)
  (declare (type u32 width height mode))
  (let ((p *present*))
    (when (= (pr-open p) 1)
      (return-from present-open 0))
    (let ((rc (host-dx12p-open width height mode)))
      (declare (type s32 rc))
      (when (< rc 0)
        (return-from present-open rc))
      (present-reset p)
      (setf (pr-open p) 1
            (pr-width p) width
            (pr-height p) height
            (pr-device p) (host-dx12p-device)
            (pr-root-sig p) (host-dx12p-root-signature)
            (pr-in-flight p) (logand (max 1 (min 8 (host-dx12p-in-flight))) #xFF))
      (present-dx12-ensure-shaders p)
      (present-reset-upload p)
      (present-gpu-open p)
      0)))

(defun present-close ()
  (let ((p *present*))
    (when (= (pr-open p) 1)
      (present-gpu-close p)
      (dotimes (i (pr-pipe-count p))
        (unless (= (aref (pr-pipe-handle p) i) 0)
          (host-dx12-release (aref (pr-pipe-handle p) i))
          (setf (aref (pr-pipe-handle p) i) 0)))
      (present-drain-retired p nil)
      (macrolet ((free-sh (ptr-acc &optional len-acc)
                   `(progn
                      (unless (= (,ptr-acc p) 0) (host-dx12p-shader-free (,ptr-acc p)))
                      (setf (,ptr-acc p) 0 ,@(when len-acc `((,len-acc p) 0))))))
        (free-sh pr-vs-ptr) (free-sh pr-ps-ptr)
        (free-sh pr-clear-vs-ptr pr-clear-vs-len)
        (free-sh pr-clear-ps-u-ptr pr-clear-ps-u-len)
        (free-sh pr-clear-ps-i-ptr pr-clear-ps-i-len)
        (free-sh pr-clear-ps-f-ptr pr-clear-ps-f-len)
        (free-sh pr-tex-vs-ptr pr-tex-vs-len))
      (dotimes (i 9)
        (unless (= (aref (pr-tex-ps-ptr p) i) 0)
          (host-dx12p-shader-free (aref (pr-tex-ps-ptr p) i)))
        (setf (aref (pr-tex-ps-ptr p) i) 0
              (aref (pr-tex-ps-len p) i) 0))
      (dotimes (i (pr-shader-count p))
        (let ((ptr (aref (pr-shader-ptr p) i))
              (own (aref (pr-shader-owned p) i)))
          (declare (type u64 ptr) (type u8 own))
          (when (and (/= ptr 0) (/= own 0))
            (host-dx12p-shader-free ptr)))
        (setf (aref (pr-shader-ptr p) i) 0
              (aref (pr-shader-len p) i) 0
              (aref (pr-shader-owned p) i) 0))
      (setf (pr-shader-count p) 0 (pr-shader-next p) 0)
      (setf (pr-pipeline p) 0 (pr-pipe-count p) 0 (pr-pipe-next p) 0)
      (when (/= (pr-pic-image p) 0)
        (host-dx12p-image-free (pr-pic-image p))
        (setf (pr-pic-image p) 0))
      (host-dx12p-close)
      (setf (pr-open p) 0
            (pr-cmd p) 0))
    0))

(defun present-poll ()
  (host-dx12p-poll))

(defun present-video-mode (width height aw ah)
  (declare (type u32 width height aw ah))
  (let ((p *present*))
    (when (= (pr-open p) 1)
      (host-dx12p-video-mode width height)
      (let* ((sz (host-dx12p-surface-size))
             (sw (ldb (byte 16 0) sz))
             (sh (ldb (byte 16 16) sz))
             (w (if (> sw 0) sw width))
             (h (if (> sh 0) sh height))
             (asp-w (if (> aw 0) aw width))
             (asp-h (if (> ah 0) ah height))
             (rect (present-fit-rect w h asp-w asp-h)))
        (declare (type u32 sz sw sh w h asp-w asp-h) (type u64 rect))
        (if (= rect 0)
            (host-dx12p-show-rect 0 0 w h)
            (host-dx12p-show-rect (ldb (byte 16 0) rect) (ldb (byte 16 16) rect)
                                  (ldb (byte 16 32) rect) (ldb (byte 16 48) rect)))))
    0))

(defun present-frame (p)
  (declare (type present p))
  (when (= (pr-cmd p) 0)
    (present-reset-upload p)
    (let ((cmd (host-dx12p-frame-begin)))
      (declare (type u64 cmd))
      (setf (pr-cmd p) cmd
            (pr-pipeline p) 0)
      (when (/= cmd 0)
        (present-destroy-retired p)
        (host-dx12-cmd-set-graphics-root-signature cmd (pr-root-sig p)))))
  (pr-cmd p))

(defun present-end-cmd (p)
  "Reset current command-list/PSO state and advance the frame-in-flight slot on P."
  (declare (type present p))
  (setf (pr-cmd p) 0
        (pr-pipeline p) 0
        (pr-slot p) (logand (mod (+ (pr-slot p) 1) (max 1 (host-dx12p-in-flight))) #xFF))
  nil)

(defun present-frame-end (p image)
  (declare (type present p) (type u32 image))
  (let ((rc (host-dx12p-frame-end image)))
    (declare (type s32 rc))
    (setf (pr-frames p) (wrap 32 (+ (pr-frames p) 1)))
    (present-end-cmd p)
    rc))

(defun present-wait () (host-dx12p-wait))
(defun present-flush (p)
  (declare (type present p))
  (unless (= (pr-cmd p) 0)
    (host-dx12p-flush)
    (present-end-cmd p))
  nil)

(defun present-bind-cbv (slot offset)
  (declare (type u32 slot offset))
  (let ((p *present*))
    (when (/= (pr-cmd p) 0)
      (host-dx12-cmd-set-graphics-root-constant-buffer-view
       (pr-cmd p) slot (host-dx12p-upload-gpu-va offset))))
  nil)

(defun present-target (width height format)
  (declare (type u32 width height format))
  (host-dx12p-image width height format))

(defun present-target-shared (width height format)
  (declare (type u32 width height format))
  (host-dx12p-image-shared width height format))

(defun present-target-export-handle (img)
  (declare (type u32 img))
  (host-dx12p-image-export-handle img))

(defun present-target-import-handle (nt-handle width height format)
  (declare (type u64 nt-handle) (type u32 width height format))
  (host-dx12p-image-import-handle nt-handle width height format))

(defun present-handle-close (nt-handle)
  (declare (type u64 nt-handle))
  (host-dx12p-close-handle nt-handle))

(defun present-target-free (img) (declare (type u32 img)) (host-dx12p-image-free img))
(defun present-target-handle (img) (declare (type u32 img)) (host-dx12p-image-handle img))
(defun present-target-view (img) (declare (type u32 img)) (host-dx12p-image-view img))
(defun present-target-use (img use)
  (declare (type u32 img use))
  (let ((p *present*))
    (when (= (pr-cmd p) 0)
      (present-frame p)))
  (host-dx12p-image-use img use))

;;; ---- a state's targets by guest address, in the shared render-target cache ----------------------------------
;;; As the Vulkan and Metal presenters' (frame.lisp, mtlframe.lisp): PRESENT-TARGET-OF finds or makes the image of
;;; the surface at an address, and PRESENT-CLEAR clears a state's targets by their addresses. A surface's layout,
;;; pitch and tile mode are the state's own (core:gfx); a machine whose surfaces span memory otherwise, or are
;;; written back to it, defines PRESENT-TARGET-SPAN and PRESENT-TARGET-EVICTED again.

(declaim (notinline present-target-span present-target-evicted))
(defun present-target-span (width height pitch layout tile-mode format depth-p)
  "the guest bytes of a surface of FORMAT (core:gfx), WIDTH x HEIGHT: rows of PITCH bytes, or of WIDTH blocks"
  (declare (type u32 width height pitch format) (type u8 layout tile-mode depth-p) (ignorable layout tile-mode))
  (* (the (unsigned-byte 64)
          (max pitch (* width (max 1 (if (= depth-p 1)
                                         (dx12-format-host-bytes format :depth)
                                         (dx12-format-host-bytes format :color))))))
     height))

(defun present-target-evicted (p slot address)
  "render-target cache SLOT's image is freed for the surface at ADDRESS: nothing here (a machine that writes its
   targets back to memory, or keeps views of them, defines it again)"
  (declare (type present p) (type u32 slot) (type u64 address) (ignorable p slot address))
  nil)

(defun present-target-format (format depth-p)
  "the DXGI format a render target of FORMAT (core:gfx) is, 0 when Direct3D 12 cannot render to it as it is"
  (declare (type u32 format) (type u8 depth-p))
  (if (= depth-p 1)
      (let ((dxf (dx12-format-of format :depth)))
        (declare (type u32 dxf))
        (if (or (= (dx12-format-transform format :depth) 0) (= dxf (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT"))) dxf 0))
      (if (= (dx12-format-transform format :color) 1) 0 (dx12-format-of format :color))))

(defun present-target-of (p address width height format depth-p layout pitch tile-mode dirty)
  "the image of the surface at ADDRESS (FORMAT, a depth one when DEPTH-P) in the shared render-target cache, made
   when missing, used for writing and marked written when DIRTY -> its number, 0 when it cannot be made"
  (declare (type present p) (type u64 address) (type u32 width height format pitch)
           (type u8 depth-p layout tile-mode dirty))
  (let ((dxf (present-target-format format depth-p)))
    (declare (type u32 dxf))
    (when (or (= address 0) (= width 0) (= height 0) (= dxf 0))
      (return-from present-target-of 0))
    (let* ((rc *rtcache*)
           (span (present-target-span width height pitch layout tile-mode format depth-p))
           (hit (rtcache-find-match address width height dxf))
           (img (if (< hit (+rtcache-entries+))
                    (rtcache-record hit (aref (rtc-image rc) hit) 0 address width height dxf format layout pitch
                                    tile-mode span depth-p)
                    (let ((new (present-target width height dxf)) (slot (rtcache-pick-slot address)))
                      (declare (type u32 new slot))
                      (if (= new 0)
                          0
                          (let ((old (aref (rtc-image rc) slot)))
                            (declare (type u32 old))
                            (unless (= old 0)
                              (present-target-evicted p slot address)
                              (present-target-free old))
                            (rtcache-record slot new 1 address width height dxf format layout pitch tile-mode
                                            span depth-p)))))))
      (declare (type (unsigned-byte 64) span) (type u32 hit img))
      (unless (= img 0)
        (present-target-use img 0)
        (unless (= dirty 0) (rtcache-mark-dirty img)))
      img)))

(defun present-clear (p g)
  "the clear event of the state G on its targets, found or made by their guest addresses and marked written: the
   colour attachment's channels of the write mask, then depth and stencil, in the clear's rectangle within the
   pass -> the colour target's image, 0 when it has none"
  (declare (type present p) (type gfx g))
  (let ((cmask (logand (gfx-ref g clear write-mask) #xF))
        (aspects (logand (gfx-ref g clear aspects) (if (= (gfx-ref g clear stencil-mask) 0) (lognot 4) #xFF)))
        (dmask (if (/= (gfx-ref g depth-target stencil-format) 0) 6 2))
        (att (gfx-ref g clear attachment))
        (pw (max 1 (gfx-ref g pass width))) (ph (max 1 (gfx-ref g pass height)))
        (cimg 0) (dimg 0))
    (declare (type u8 cmask aspects dmask) (type u32 att pw ph cimg dimg))
    (multiple-value-bind (x y w h)
        (gfx-clamp-rect (gfx-ref g clear x) (gfx-ref g clear y) (gfx-ref g clear width) (gfx-ref g clear height) pw ph)
      (declare (type (signed-byte 32) x y) (type u32 w h))
      (when (or (= w 0) (= h 0) (= aspects 0))
        (return-from present-clear 0))
      (present-frame p)
      (when (and (/= (logand aspects 1) 0) (/= cmask 0) (< att (min 8 (gfx-ref g color-target count))))
        (setq cimg (present-target-of p (gfx-ref g attachment att address) pw ph (gfx-ref g color-target att format) 0
                                      (gfx-ref g attachment att layout) (gfx-ref g attachment att pitch)
                                      (gfx-ref g attachment att tile-mode) 1)))
      (when (/= (logand aspects dmask) 0)
        (setq dimg (present-target-of p (gfx-ref g depth-attachment address) pw ph (gfx-ref g depth-target format) 1
                                      (gfx-ref g depth-attachment layout) (gfx-ref g depth-attachment pitch)
                                      (gfx-ref g depth-attachment tile-mode) 1)))
      (unless (= cimg 0)
        (present-clear-masked cimg (gfx-ref g clear r) (gfx-ref g clear g) (gfx-ref g clear b) (gfx-ref g clear a)
                              cmask x y w h))
      (unless (= dimg 0)
        (present-clear-images 0 dimg 0.0 0.0 0.0 0.0 (gfx-ref g clear depth) (gfx-ref g clear stencil) x y w h
                              (logand aspects dmask))))
    cimg))

(defun present-pass-targets (p g)
  "the targets of the state G found or made by their guest addresses (PRESENT-TARGET-OF; colour ones written,
   depth when G tests or writes it, written when it writes depth or tests stencil): G's attachment views and
   formats become the host's, its blending off on integer targets -> (values 1 the first colour target's image),
   or (values WHY that image, 0 when not made yet), WHY 2 a format Direct3D 12 cannot render to, 6 a colour target
   or 3 the depth target that cannot be made"
  (declare (type present p) (type gfx g))
  (let ((w (max 1 (gfx-ref g pass width))) (h (max 1 (gfx-ref g pass height)))
        (n (min 8 (gfx-ref g color-target count))) (first 0))
    (declare (type u32 w h n first))
    (multiple-value-bind (depth-on depth-dirty) (gfx-depth-state-info g)
      (let ((dfmt (gfx-ref g depth-target format)) (stencil (gfx-ref g depth-target stencil-format)))
        (declare (type u32 dfmt stencil))
        (dotimes (c 8)
          (let ((addr (gfx-ref g attachment c address)) (fmt (gfx-ref g color-target c format)))
            (declare (type u64 addr) (type u32 fmt))
            (setf (gfx-ref g color-target c format) 0 (gfx-ref g attachment c view) 0)
            (when (and (< c n) (/= addr 0) (/= fmt 0))
              (let ((dxf (present-target-format fmt 0)))
                (declare (type u32 dxf))
                (when (= dxf 0) (return-from present-pass-targets (values 2 0)))
                (let ((img (present-target-of p addr w h fmt 0 (gfx-ref g attachment c layout)
                                              (gfx-ref g attachment c pitch) (gfx-ref g attachment c tile-mode) 1)))
                  (declare (type u32 img))
                  (when (= img 0) (return-from present-pass-targets (values 6 0)))
                  (when (= c 0) (setq first img))
                  (setf (gfx-ref g color-target c format) dxf (gfx-ref g attachment c view) (present-target-view img))
                  (unless (= (dx12-format-int-kind dxf) 0) (setf (gfx-ref g blend c enable) 0)))))))
        (setf (gfx-ref g color-target count) n (gfx-ref g blend count) n (gfx-ref g depth-target format) 0
              (gfx-ref g depth-target stencil-format) 0 (gfx-ref g depth-attachment view) 0)
        (when depth-on
          (let ((dxf (present-target-format dfmt 1)))
            (declare (type u32 dxf))
            (when (= dxf 0) (return-from present-pass-targets (values 2 first)))
            (let ((img (present-target-of p (gfx-ref g depth-attachment address) w h dfmt 1
                                          (gfx-ref g depth-attachment layout) (gfx-ref g depth-attachment pitch)
                                          (gfx-ref g depth-attachment tile-mode) (if depth-dirty 1 0))))
              (declare (type u32 img))
              (when (= img 0) (return-from present-pass-targets (values 3 first)))
              (setf (gfx-ref g depth-target format) dxf (gfx-ref g depth-target stencil-format) (if (/= stencil 0) dxf 0)
                    (gfx-ref g depth-attachment view) (present-target-view img)))))))
    (values 1 first)))

(defun present-pass (p g)
  "the rendering to the targets of the state G, by their guest addresses (PRESENT-PASS-TARGETS), recorded with
   its viewports and scissors (PRESENT-PASS-VIEWS) -> 1, or PRESENT-PASS-TARGETS's reason"
  (declare (type present p) (type gfx g))
  (let ((why (present-pass-targets p g)))
    (declare (type u32 why))
    (when (= why 1) (present-pass-views g))
    why))

;;; ---- a draw's inputs staged from guest memory, and the draw (as core/gfx/input.lisp's and pdraw.lisp's) -------
;;; The bytes come through (PRESENT-GUEST-PUT at address bytes) into the upload space, and the indices to bound or
;;; widen through (PRESENT-GUEST-GET address bytes) into *PRESENT-GUEST-SCRATCH*: nothing here (0), a machine
;;; defines them again over its memory. PRESENT-DRAW-BIND is the machine's bindings of a draw once its pipeline is
;;; bound (constant buffers, textures): 1 here.

(declaim (notinline present-guest-put present-guest-get present-draw-bind))
(defun present-guest-put (at address bytes)
  "BYTES of guest memory at ADDRESS into the upload space at AT -> 1, or 0 when no machine gives them (here)"
  (declare (type u32 at bytes) (type u64 address) (ignorable at address bytes))
  0)

(declaim (type (simple-array (unsigned-byte 8) (262144)) *present-guest-scratch*))
(defvar *present-guest-scratch* (make-array 262144 :element-type '(unsigned-byte 8) :initial-element 0))

(defun present-guest-get (address bytes)
  "BYTES (at most 256 KiB) of guest memory at ADDRESS into *PRESENT-GUEST-SCRATCH* -> 1, or 0 when no machine gives
   them (here)"
  (declare (type u64 address) (type u32 bytes) (ignorable address bytes))
  0)

(defun present-draw-bind (p g)
  "the machine's bindings of the draw of G on P once its pipeline is bound (its constant buffers, PRESENT-BIND-
   CONSTANTS; its textures) -> 1, or 0 when they cannot be made"
  (declare (type present p) (type gfx g) (ignorable p g))
  1)

(declaim (type u64 *present-zero-serial*) (type u32 *present-zero-cbv*))
(defparameter *present-zero-serial* #xFFFFFFFFFFFFFFFF) ; the frame of *PRESENT-ZERO-CBV*
(defparameter *present-zero-cbv* 0)                      ; a 256-byte zeroed constant buffer in its upload space

(defun present-zero-cbv (p)
  "a 256-byte zeroed constant buffer in the frame's upload space, made once a frame -> its offset, or #xFFFFFFFF"
  (declare (type present p))
  (let ((serial (pr-frames p)))
    (declare (type u64 serial))
    (when (/= *present-zero-serial* serial)
      (let ((off (present-reserve-upload p 256 256 0)))
        (declare (type u32 off))
        (when (= off #xFFFFFFFF)
          (return-from present-zero-cbv #xFFFFFFFF))
        (dotimes (k 64) (present-put32 (wrap 32 (+ off (* 4 k))) 0))
        (setq *present-zero-cbv* off *present-zero-serial* serial)))
    *present-zero-cbv*))

(defun present-bind-constants (p g first count mask root-base)
  "constant buffers FIRST + b of G, for each bit b below COUNT in MASK, staged from guest memory (PRESENT-GUEST-PUT,
   at most 64 KiB, zeroed from their last whole word to 256 bytes) and bound to root slots ROOT-BASE + b; one of
   size 0, or whose bytes the machine does not give, bound to a zeroed one -> 1, or 0 when the upload space is full"
  (declare (type present p) (type gfx g) (type u32 first count root-base) (type u64 mask))
  (dotimes (b count 1)
    (when (logbitp b mask)
      (let* ((e (+ first b))
             (addr (gfx-ref g constant-buffer e address))
             (csz (min #x10000 (gfx-ref g constant-buffer e size)))
             (off (if (or (= addr 0) (= csz 0)) #xFFFFFFFF (present-reserve-upload p (gfx-align-up-u32 csz 256) 256 0))))
        (declare (type u32 e csz off) (type u64 addr))
        (when (and (/= addr 0) (/= csz 0) (= off #xFFFFFFFF))
          (return-from present-bind-constants 0))
        (if (and (/= off #xFFFFFFFF) (= (present-guest-put off addr csz) 1))
            (progn
              (loop for k from (logand csz (lognot 3)) below (gfx-align-up-u32 csz 256) by 4
                    do (present-put32 (wrap 32 (+ off k)) 0))
              (present-bind-cbv (+ root-base b) off))
            (let ((zoff (present-zero-cbv p)))
              (declare (type u32 zoff))
              (when (= zoff #xFFFFFFFF)
                (return-from present-bind-constants 0))
              (present-bind-cbv (+ root-base b) zoff)))))))

(defun present-max-vertex (g)
  "the vertices the draw of G reads, at most #x100000: its first and count, or its indices' greatest plus its
   vertex offset (at most 65536 indices read; 1 when they cannot be)"
  (declare (type gfx g))
  (if (/= (gfx-ref g draw kind) (gfx-code draw-kind indexed))
      (the u32 (min #x100000 (+ (the (unsigned-byte 64) (gfx-ref g draw first)) (max 1 (gfx-ref g draw count)))))
      (let* ((elem (gfx-index-bytes (gfx-ref g index type))) (icnt (gfx-ref g draw count))
             (base (wrap 64 (+ (gfx-ref g index address) (* (the (unsigned-byte 64) (gfx-ref g draw first)) elem))))
             (s *present-guest-scratch*) (mx 0))
        (declare (type u32 elem icnt mx) (type (unsigned-byte 64) base))
        (cond ((= icnt 0) 1)
              ((> icnt 65536) 65536)
              ((= (present-guest-get base (* icnt elem)) 0) 1)
              (t (dotimes (k icnt)
                   (let* ((o (* k elem))
                          (idx (case elem
                                 (1 (aref s o))
                                 (2 (logior (aref s o) (ash (aref s (+ o 1)) 8)))
                                 (otherwise (logior (aref s o) (ash (aref s (+ o 1)) 8) (ash (aref s (+ o 2)) 16)
                                                    (ash (aref s (+ o 3)) 24))))))
                     (declare (type u32 o idx))
                     (when (> idx mx) (setq mx idx))))
                 (the u32 (min #x100000 (+ (the (unsigned-byte 64) (max 0 (gfx-ref g draw vertex-offset))) mx 1))))))))

(defun present-widen-u8-indices (at address count)
  "COUNT 8-bit guest indices at ADDRESS widened to 16 bits in the upload space at AT -> 1, or 0 when not given"
  (declare (type u32 at count) (type u64 address))
  (let ((done 0) (s *present-guest-scratch*))
    (declare (type u32 done))
    (loop while (< done count)
          do (let ((n (min 262144 (- count done))))
               (declare (type u32 n))
               (when (= (present-guest-get (wrap 64 (+ address done)) n) 0)
                 (return-from present-widen-u8-indices 0))
               (dotimes (k n)
                 (present-put16 (wrap 32 (+ at (* 2 (+ done k)))) (aref s k)))
               (setq done (+ done n))))
    1))

(defun present-stage-inputs (p g)
  "the draw of G's vertex attributes in their host formats, its vertex and index buffers staged from guest memory
   into the upload space (8-bit indices widened to 16) and G's buffers pointed at them -> 1, or 0 when a format has
   no host one or a buffer cannot be staged"
  (declare (type present p) (type gfx g))
  (let ((vb-mask 0) (max-v (present-max-vertex g)))
    (declare (type u32 vb-mask max-v))
    (dotimes (i 16)
      (when (/= (gfx-ref g vertex-attribute i enable) 0)
        (let* ((code (gfx-ref g vertex-attribute i format))
               (dxf (dx12-format-of code :vertex))
               (slot (gfx-ref g vertex-attribute i binding)))
          (declare (type u32 code dxf slot))
          (when (or (= dxf 0) (/= (dx12-format-transform code :vertex) 0) (>= slot 16))
            (return-from present-stage-inputs 0))
          (setf (gfx-ref g vertex-attribute i format) dxf
                vb-mask (logior vb-mask (ash 1 slot))))))
    (dotimes (b 16)
      (if (logbitp b vb-mask)
          (let* ((bytes (gfx-vertex-buffer-bytes g b max-v))
                 (off (present-reserve-upload p bytes 16 0)))
            (declare (type u32 bytes off))
            (when (or (= off #xFFFFFFFF) (= (present-guest-put off (gfx-ref g vertex-buffer b address) bytes) 0))
              (return-from present-stage-inputs 0))
            (setf (gfx-ref g vertex-buffer b address) (present-upload-gpu-va off)
                  (gfx-ref g vertex-buffer b size) bytes))
          (gfx-clear-vb-slot g b)))
    (when (= (gfx-ref g draw kind) (gfx-code draw-kind indexed))
      (let* ((u8-p (= (gfx-ref g index type) (gfx-code index-type uint8)))
             (elem (gfx-index-bytes (gfx-ref g index type)))
             (icnt (gfx-ref g draw count))
             (iaddr (wrap 64 (+ (gfx-ref g index address) (* (the (unsigned-byte 64) (gfx-ref g draw first)) elem))))
             (bytes64 (* (the (unsigned-byte 64) icnt) (if u8-p 2 elem))))
        (declare (type u32 elem icnt) (type (unsigned-byte 64) iaddr bytes64))
        (when (or (= icnt 0) (> bytes64 #xFFFFFFFF))
          (return-from present-stage-inputs 0))
        (let ((off (present-reserve-upload p (the u32 bytes64) 4 0)))
          (declare (type u32 off))
          (when (or (= off #xFFFFFFFF)
                    (= (if u8-p
                           (present-widen-u8-indices off iaddr icnt)
                           (present-guest-put off iaddr (the u32 bytes64)))
                       0))
            (return-from present-stage-inputs 0))
          (when u8-p (setf (gfx-ref g index type) (gfx-code index-type uint16)))
          (setf (gfx-ref g index address) (present-upload-gpu-va off)
                (gfx-ref g index size) (the u32 bytes64)
                (gfx-ref g draw first) 0))))
    1))

(defun present-draw (p g vs fs)
  "the draw of the state G with the vertex shader VS and the pixel shader FS (registered handles): its targets by
   guest address (PRESENT-PASS-TARGETS), its inputs staged (PRESENT-STAGE-INPUTS), the pass recorded, its pipeline
   bound, the machine's bindings (PRESENT-DRAW-BIND), then the draw -> (values 1 the first colour target's image),
   or (values WHY that image): 2, 6 or 3 a target (PRESENT-PASS-TARGETS), 4 the inputs, 3 the pipeline, 5 the
   machine's bindings, 7 the draw"
  (declare (type present p) (type gfx g) (type u64 vs fs))
  (setf (gfx-ref g program 0 identity) vs (gfx-ref g program 1 identity) fs)
  (multiple-value-bind (why img) (present-pass-targets p g)
    (declare (type u32 why img))
    (cond ((/= why 1) (values why img))
          ((= (present-stage-inputs p g) 0) (values 4 img))
          (t (present-pass-views g)
             (cond ((= (present-pipeline g) 0) (values 3 img))
                   ((= (present-draw-bind p g) 0) (values 5 img))
                   (t (present-bind-units)
                      (if (= (present-draw-call g (gfx-ref g draw count) (max 1 (gfx-ref g draw instances))
                                                (gfx-ref g draw first) (gfx-ref g draw first-instance)
                                                (if (= (gfx-ref g draw kind) (gfx-code draw-kind indexed)) 1 0)
                                                (gfx-ref g draw count) (gfx-ref g draw first)
                                                (gfx-ref g draw vertex-offset))
                             0)
                          (values 7 img)
                          (values 1 img))))))))

;;; ---- texture units: shader resource views and samplers, cached, and their binding to a draw -----------------
;;; A machine binds each unit of a draw (PRESENT-UNIT-BIND) to a view of its texture image (PRESENT-SRV) and a
;;; sampler made from the state's sampler of the unit (PRESENT-SAMPLER, its cache key the machine's); PRESENT-DRAW
;;; binds the units after the machine's bindings.

(defmacro +present-srvs+ () 64)
(defmacro +present-samplers+ () 64)
(defstruct (present-units (:conc-name pu-))
  (srv-image (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (srv-key (make-array 64 :element-type 'u64 :initial-element 0) :type (simple-array u64 (64)))
  (srv-id (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (srv-next 0 :type u32)
  (smp-key (make-array 64 :element-type 'u64 :initial-element 0) :type (simple-array u64 (64)))
  (smp-id (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (smp-next 0 :type u32)
  (unit-srvs (make-array 20 :element-type 'u32 :initial-element 0) :type (simple-array u32 (20)))
  (unit-smps (make-array 20 :element-type 'u32 :initial-element 0) :type (simple-array u32 (20)))
  (unit-mask 0 :type u32))
(declaim (type present-units *present-units*))
(defparameter *present-units* (make-present-units))

(defun present-units-reset ()
  "the cached views and samplers freed, and the units unbound"
  (let ((c *present-units*))
    (gfx-clear-table i (+present-srvs+) (aref (pu-srv-id c) i) host-dx12p-srv-free
                     ((aref (pu-srv-image c) i) (aref (pu-srv-key c) i) (aref (pu-srv-id c) i)))
    (gfx-clear-table i (+present-samplers+) (aref (pu-smp-id c) i) host-dx12p-sampler-free
                     ((aref (pu-smp-key c) i) (aref (pu-smp-id c) i)))
    (setf (pu-srv-next c) 0 (pu-smp-next c) 0 (pu-unit-mask c) 0)
    (gfx-zero-table i 20 ((aref (pu-unit-srvs c) i) (aref (pu-unit-smps c) i))))
  nil)

(defun present-srvs-drop (image)
  "the cached views of IMAGE freed"
  (declare (type u32 image))
  (let ((c *present-units*))
    (gfx-drop-matching i (+present-srvs+) (pu-srv-image c) image (pu-srv-id c) host-dx12p-srv-free
                       (pu-srv-image c) (pu-srv-key c)))
  nil)

(defun present-srv (image format view-type mapping levels)
  "a shader resource view of IMAGE (DXGI FORMAT, VIEW-TYPE, component MAPPING, LEVELS), cached -> its id, 0 when it
   cannot be made"
  (declare (type u32 image format view-type mapping levels))
  (let ((c *present-units*)
        (key (present-mix (logior format (ash view-type 32) (ash levels 40)) mapping)))
    (declare (type u64 key))
    (dotimes (i (+present-srvs+))
      (when (and (= (aref (pu-srv-image c) i) image) (/= (aref (pu-srv-id c) i) 0) (= (aref (pu-srv-key c) i) key))
        (return-from present-srv (aref (pu-srv-id c) i))))
    (gfx-ring-store slot (+present-srvs+) (pu-srv-next c) (pu-srv-id c) host-dx12p-srv-free
                    (host-dx12p-srv-make image format view-type mapping levels)
                    (aref (pu-srv-image c) slot) image
                    (aref (pu-srv-key c) slot) key)))

(defun present-sampler (p g u compare key)
  "a sampler of the state G's sampler U (compared when COMPARE), cached under the caller's KEY -> its id, 0 when it
   cannot be made"
  (declare (type present p) (type gfx g) (type u32 u) (type u8 compare) (type u64 key))
  (let ((c *present-units*))
    (dotimes (i (+present-samplers+))
      (when (and (= (aref (pu-smp-key c) i) key) (/= (aref (pu-smp-id c) i) 0))
        (return-from present-sampler (aref (pu-smp-id c) i))))
    (let* ((ar (pr-arena p))
           (desc (dx12-alloc ar "Dx12SamplerDesc")))
      (declare (type u64 desc))
      (dx12-fill-sampler-desc ar desc g u compare)
      (gfx-ring-store slot (+present-samplers+) (pu-smp-next c) (pu-smp-id c) host-dx12p-sampler-free
                      (host-dx12p-sampler-make desc)
                      (aref (pu-smp-key c) slot) key))))

(defun present-stencil-srv-format (dxf)
  "the DXGI format of a view of depth-stencil format DXF's stencil plane, 0 when it has none"
  (declare (type u32 dxf))
  (cond ((= dxf (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT")) (dx12-value "DXGI_FORMAT_X24_TYPELESS_G8_UINT"))
        ((= dxf (dx12-value "DXGI_FORMAT_D32_FLOAT_S8X24_UINT")) (dx12-value "DXGI_FORMAT_X32_TYPELESS_G8X24_UINT"))
        (t 0)))

(defun present-dx12-tex-swizzle (code g u)
  "packed D3D12 Shader4ComponentMapping for texture unit U of G over guest format CODE's channels"
  (declare (type u32 code u) (type gfx g))
  (let ((c0 (gfx-ref g texture u swizzle-r)) (c1 (gfx-ref g texture u swizzle-g))
        (c2 (gfx-ref g texture u swizzle-b)) (c3 (gfx-ref g texture u swizzle-a))
        (rc (gfx-code component-swizzle r)))
    (declare (type u8 c0 c1 c2 c3 rc))
    (flet ((ch (s)
             (declare (type u8 s))
             (if (< s rc) s
                 (let ((m (dx12-texture-channel code (- s rc))))
                   (declare (type u8 m))
                   (if (/= m 0) m (dx12-decode-channel code (- s rc)))))))
      (dx12-shader-component-mapping (ch c0) (ch c1) (ch c2) (ch c3)))))

(defun present-invalidate-targets (gva bytes)
  "drop SRVs, free host images, and clear cached DX12 render targets overlapping [GVA, GVA + BYTES)"
  (declare (type u64 gva bytes))
  (let ((rc *rtcache*))
    (do-rtcache-overlapping (i gva bytes)
      (let ((img (aref (rtc-image rc) i)))
        (declare (type u32 img))
        (present-srvs-drop img)
        (host-dx12p-image-free img)
        (rtcache-clear-slot rc i))))
  nil)

(defun present-dx12-build-gfx-root-sig (p cb-banks tex-units)
  "build and install a graphics root signature with CB-BANKS VS CBVs, CB-BANKS PS CBVs, TEX-UNITS SRV/Sampler
   tables, and a 16-slot UAV table (u0..u15) on P -> (values rs saved-rs)"
  (declare (type present p) (type u32 cb-banks tex-units))
  (let* ((ar (pr-arena p))
         (saved (pr-root-sig p))
         (nparams (+ (* 2 cb-banks) 3)))
    (declare (type u64 saved) (type u32 nparams))
    (dx12a-reset ar)
    (let ((params (dx12-alloc ar "Dx12RootParamDesc" nparams))
          (srv-range (dx12-alloc ar "Dx12DescriptorRangeDesc"))
          (smp-range (dx12-alloc ar "Dx12DescriptorRangeDesc"))
          (uav-range (dx12-alloc ar "Dx12DescriptorRangeDesc"))
          (desc (dx12-alloc ar "Dx12RootSignatureDesc")))
      (declare (type u64 params srv-range smp-range uav-range desc))
      (when (/= (dx12a-overflow ar) 0)
        (dx12a-reset ar)
        (return-from present-dx12-build-gfx-root-sig (values 0 saved)))
      (dotimes (stage 2)
        (let ((base (* stage cb-banks)) (vis (if (= stage 0) 1 5)))
          (declare (type u32 base vis))
          (dotimes (i cb-banks)
            (dx12-set ar "Dx12RootParamDesc" (dx12-elt "Dx12RootParamDesc" params (+ base i))
                      :parameter-type 2 :shader-visibility vis
                      :ranges 0 :num-ranges 0 :shader-register i :register-space 0 :num-32bit-values 0))))
      (dotimes (dt 3)
        (let ((rng (case dt (0 srv-range) (1 smp-range) (otherwise uav-range)))
              (rtype (case dt (0 0) (1 3) (otherwise 1)))
              (ndesc (if (= dt 2) 16 tex-units)))
          (declare (type u64 rng) (type u32 rtype ndesc))
          (dx12-set ar "Dx12DescriptorRangeDesc" rng
                    :range-type rtype :num-descriptors ndesc
                    :base-shader-register 0 :register-space 0 :offset-from-table-start 0)
          (dx12-set ar "Dx12RootParamDesc" (dx12-elt "Dx12RootParamDesc" params (+ (* 2 cb-banks) dt))
                    :parameter-type 0 :shader-visibility 0
                    :ranges rng :num-ranges 1 :shader-register 0 :register-space 0 :num-32bit-values 0)))
      (dx12-set ar "Dx12RootSignatureDesc" desc
                :parameters params :num-parameters nparams :static-samplers 0 :num-static-samplers 0 :flags 1)
      (let ((rs (host-dx12-create-root-signature (pr-device p) desc)))
        (declare (type u64 rs))
        (dx12a-reset ar)
        (unless (= rs 0) (setf (pr-root-sig p) rs))
        (host-dx12p-texture-slots (* 2 cb-banks) (+ (* 2 cb-banks) 1))
        (values rs saved)))))

(defun present-dx12-gpu-teardown (p custom-rs saved-rs)
  "release DX12 texture/shader/RT/unit caches, restore default texture slots, and release CUSTOM-RS if non-zero"
  (declare (type present p) (type u64 custom-rs saved-rs))
  (present-wait)
  (present-units-reset)
  (gfx-clear-table i (+texcache-entries+) (texcache-image i) host-dx12p-image-free)
  (texcache-reset)
  (gfx-clear-table i (+progs-entries+) (progs-handle i) host-dx12p-shader-free)
  (progs-reset)
  (let ((tc *rtcache*))
    (gfx-clear-table i (+rtcache-entries+) (aref (rtc-image tc) i) present-target-free))
  (rtcache-reset)
  (host-dx12p-texture-slots 2 3)
  (unless (= custom-rs 0)
    (setf (pr-root-sig p) saved-rs)
    (host-dx12-release custom-rs))
  nil)

(defun present-unit-bind (u srv smp)
  "texture unit U of the next draw bound to view SRV and sampler SMP, or unbound when SRV is 0"
  (declare (type u32 u srv smp))
  (when (< u 20)
    (let ((c *present-units*))
      (setf (aref (pu-unit-srvs c) u) srv (aref (pu-unit-smps c) u) smp
            (pu-unit-mask c) (if (= srv 0) (logand (pu-unit-mask c) (lognot (ash 1 u))) (logior (pu-unit-mask c) (ash 1 u))))))
  nil)

(defun present-bind-units ()
  "the bound texture units recorded for the draw"
  (let ((c *present-units*))
    (unless (= (pu-unit-mask c) 0)
      (host-dx12p-bind-textures (pu-unit-mask c) (pu-unit-srvs c) (pu-unit-smps c))))
  nil)

(defun present-units-unbind ()
  "every texture unit of the next draw unbound"
  (setf (pu-unit-mask *present-units*) 0)
  nil)

;;; ---- a texture's upload: its levels' texels staged in batches and copied into its image ------------------------
;;; PRESENT-TEXTURE-UPLOAD walks a texture's layers, levels and depth slices in batches that fit the frame's upload
;;; space and the texture staging buffer, and copies each into the image. The texels are the machine's, laid out
;;; as it lays them out in guest memory:
;;;   (PRESENT-TEXTURE-LEVEL layer level) -> (values width height depth row-bytes rows) of a level, its rows in
;;;                                          the host format; called for each layer's levels in order
;;;   (PRESENT-TEXTURE-PUT at layer level z count)          COUNT depth slices from Z into the upload space at AT
;;;   (PRESENT-TEXTURE-STENCIL-PUT at layer level z count)  their stencil plane, a byte a texel
;;; nothing here: a machine defines them again.

(defmacro +present-tex-stage-size+ () (* 64 1024 1024))

(declaim (notinline present-texture-level present-texture-put present-texture-stencil-put
                    present-texture-dirty-band present-texture-put-band))
(defun present-texture-level (layer level)
  (declare (type u32 layer level) (ignorable layer level))
  (values 0 0 0 0 0))
(defun present-texture-put (at layer level z count)
  (declare (type u32 at layer level z count) (ignorable at layer level z count))
  nil)
(defun present-texture-stencil-put (at layer level z count)
  (declare (type u32 at layer level z count) (ignorable at layer level z count))
  nil)
(defun present-texture-dirty-band (layer level dlo dhi)
  "Optional machine hook: narrow (LAYER, LEVEL) to dirty texel band (values y0 band-h upload-rows) for [DLO, DHI).
   Default returns (values 0 #xFFFFFFFF #xFFFFFFFF) to upload the full level."
  (declare (type u32 layer level) (type u64 dlo dhi) (ignorable layer level dlo dhi))
  (values 0 #xFFFFFFFF #xFFFFFFFF))
(defun present-texture-put-band (at layer level z count y0 band-h)
  "Optional machine hook: stage COUNT slices from Z for rows [Y0, Y0 + BAND-H) into upload space at AT."
  (declare (type u32 at layer level z count y0 band-h) (ignorable y0 band-h))
  (present-texture-put at layer level z count))

(defun present-tex-stage-fits-p (stage-bytes)
  "true when STAGE-BYTES fit in what is left of the texture staging buffer, 512-byte aligned"
  (declare (type u32 stage-bytes))
  (<= (+ (gfx-align-up-u32 (host-dx12p-tex-stage-used) 512) stage-bytes) (+present-tex-stage-size+)))

(defun present-reserve-tex-upload (p bytes align stage-bytes can-flush)
  "BYTES of the upload space, with STAGE-BYTES of the texture staging buffer (the frame ended to make room when
   CAN-FLUSH) -> their offset, or #xFFFFFFFF"
  (declare (type present p) (type u32 bytes align stage-bytes can-flush))
  (when (> stage-bytes (+present-tex-stage-size+))
    (return-from present-reserve-tex-upload #xFFFFFFFF))
  (unless (present-tex-stage-fits-p stage-bytes)
    (when (= can-flush 0)
      (return-from present-reserve-tex-upload #xFFFFFFFF))
    (present-flush p)
    (present-wait)
    (present-frame p))
  (let ((off (present-reserve-upload p bytes align can-flush)))
    (declare (type u32 off))
    (if (or (= off #xFFFFFFFF) (not (present-tex-stage-fits-p stage-bytes))) #xFFFFFFFF off)))

(defun present-tex-slice-fits-p (host-wb rows w h stencil)
  "true when one texture slice (and its stencil slice when STENCIL = 1) fits in the upload ring and staging buffer"
  (declare (type u32 host-wb rows w h) (type u8 stencil))
  (let* ((ring (let ((s (present-upload-slice))) (if (= s 0) (* 16 1024 1024) s)))
         (up (* (the u64 host-wb) rows))
         (st (gfx-align-up-span host-wb rows)))
    (declare (type u32 ring) (type u64 up st))
    (and (/= up 0) (<= up ring) (<= st (+present-tex-stage-size+))
         (or (= stencil 0)
             (and (<= (* (the u64 w) h) ring) (<= (gfx-align-up-span w h) (+present-tex-stage-size+)))))))

(defun present-batch-cap (ring stage up st)
  "the most depth slices of UP upload and ST staging bytes each in a batch, within RING and STAGE bytes; 1 at least"
  (declare (type (unsigned-byte 64) ring stage up st))
  (max 1 (min (floor ring (max 1 up)) (floor stage (max 1 st)))))

(defun present-texture-upload (p i width height depth layers levels format dim-kind stencil)
  "texture cache entry I's image (made on its first batch: WIDTH x HEIGHT x DEPTH, LAYERS, LEVELS, DXGI FORMAT,
   DIM-KIND) filled with the machine's texels, and its stencil plane too when STENCIL; then the image made a shader
   resource and the entry marked uploaded -> (values 1 0), or (values 0 why): 3 the upload space or staging buffer
   has no room, 0 the image cannot be made. When entry I already has an image and a tight dirty byte range,
   2D non-stencil levels narrow to only their dirty Y-row band via PRESENT-TEXTURE-DIRTY-BAND."
  (declare (type present p) (type u32 i width height depth layers levels format dim-kind) (type u1 stencil))
  (let* ((image (texcache-image i))
         (dlo (texcache-dirty-lo i))
         (dhi (texcache-dirty-hi i))
         (partial-p (and (/= image 0) (= stencil 0) (< dlo dhi)))
         (ring (let ((s (present-upload-slice))) (if (= s 0) (* 16 1024 1024) s))))
    (declare (type u32 image ring) (type u64 dlo dhi))
    (dotimes (layer layers)
      (dotimes (level levels)
        (multiple-value-bind (lw lh ld row-bytes rows) (present-texture-level layer level)
          (declare (type u32 lw lh ld row-bytes rows))
          (let ((y0 0) (band-h lh) (band-rows rows))
            (declare (type u32 y0 band-h band-rows))
            (when (and partial-p (= ld 1))
              (multiple-value-bind (dy dh dr) (present-texture-dirty-band layer level dlo dhi)
                (declare (type u32 dy dh dr))
                (unless (and (= dh #xFFFFFFFF) (= dr #xFFFFFFFF))
                  (setq y0 dy band-h dh band-rows dr))))
            (when (and (> band-h 0) (> band-rows 0))
              (let* ((up (* (the (unsigned-byte 64) row-bytes) band-rows))
                     (st (gfx-align-up-span row-bytes band-rows))
                     (slices (min ld (present-batch-cap ring (+present-tex-stage-size+) up st)))
                     (most (if (= stencil 1)
                               (min slices (present-batch-cap ring (+present-tex-stage-size+) (* lw lh)
                                                              (gfx-align-up-span lw lh)))
                               slices))
                     (z 0)
                     (full-band-p (and (= y0 0) (= band-h lh) (= band-rows rows))))
                (declare (type (unsigned-byte 64) up st) (type u32 slices most z))
                (loop while (< z ld)
                      do (let* ((n (min most (- ld z)))
                                (at (present-reserve-tex-upload p (wrap 32 (* n up)) 16 (wrap 32 (* n st)) 1)))
                           (declare (type u32 n at))
                           (when (= at #xFFFFFFFF) (return-from present-texture-upload (values 0 3)))
                           (if full-band-p
                               (present-texture-put at layer level z n)
                               (present-texture-put-band at layer level z n y0 band-h))
                           (when (= image 0)
                             (setq image (host-dx12p-texture width height depth layers levels format dim-kind))
                             (texcache-set-image i image))
                           (when (= image 0) (return-from present-texture-upload (values 0 0)))
                           (if (and full-band-p (= z 0) (= n ld) (= stencil 0))
                               (host-dx12p-texture-copy image level layer lw lh ld at)
                               (host-dx12p-texture-copy-box image level layer 0 y0 z lw band-h n at 0))
                           (when (= stencil 1)
                             (let ((sat (present-reserve-tex-upload p (wrap 32 (* n lw lh)) 16
                                                                    (wrap 32 (* n (gfx-align-up-span lw lh))) 1)))
                               (declare (type u32 sat))
                               (when (= sat #xFFFFFFFF) (return-from present-texture-upload (values 0 3)))
                               (present-texture-stencil-put sat layer level z n)
                               (host-dx12p-texture-copy-box image level layer 0 0 z lw lh n sat 1)))
                           (setq z (+ z n))))))))))
    (when (/= image 0)
      (host-dx12p-image-use image 1))
    (texcache-uploaded i)
    (values 1 0)))

(defun present-upload (size align)
  "Reserve SIZE bytes aligned to ALIGN in the current frame's upload ring chunk, flushing if full."
  (declare (type u32 size align))
  (let* ((p *present*)
         (al (max 1 align))
         (slice (present-upload-slice))
         (base (wrap 32 (* (pr-slot p) slice)))
         (limit (+ (the u64 base) slice))
         (off (gfx-align-up-u32 (pr-upload p) al)))
    (declare (type u32 al slice base off) (type (unsigned-byte 64) limit))
    (when (and (/= (pr-cmd p) 0) (<= size slice) (> (+ (the u64 off) size) limit))
      (present-flush p)
      (present-frame p)
      (setq base (wrap 32 (* (pr-slot p) slice)))
      (setq off (gfx-align-up-u32 (pr-upload p) al)))
    (setf (pr-upload p) (wrap 32 (+ off size)))
    (setf (pr-uploads p) (wrap 32 (+ (pr-uploads p) 1)))
    off))

(defun present-reserve-upload (p bytes align can-flush)
  "Reserve BYTES aligned to ALIGN in P's current upload ring slice -> offset, or #xFFFFFFFF."
  (declare (type present p) (type u32 bytes align can-flush))
  (let* ((slice (present-upload-slice))
         (al (max 1 align)))
    (declare (type u32 slice al))
    (when (= bytes 0)
      (return-from present-reserve-upload (present-upload 0 al)))
    (when (and (> slice 0) (> bytes slice))
      (return-from present-reserve-upload #xFFFFFFFF))
    (dotimes (try 2)
      (declare (type u32 try))
      (let* ((off (gfx-align-up-u32 (pr-upload p) al))
             (slot-base (wrap 32 (* (pr-slot p) slice)))
             (slot-end (wrap 32 (+ slot-base slice))))
        (declare (type u32 off slot-base slot-end))
        (when (or (= slice 0)
                  (and (>= off slot-base) (>= (+ off bytes) off) (<= (+ off bytes) slot-end)))
          (return-from present-reserve-upload (present-upload bytes al)))
        (when (or (= can-flush 0) (= try 1))
          (return-from present-reserve-upload #xFFFFFFFF))
        (present-flush p)
        (present-wait)
        (present-frame p)))
    #xFFFFFFFF))

(defun present-put8 (off v) (declare (type u32 off v)) (host-dx12p-put8 off v))
(defun present-put16 (off v) (declare (type u32 off v)) (host-dx12p-put16 off v))
(defun present-put32 (off v) (declare (type u32 off v)) (host-dx12p-put32 off v))
(defun present-upload-gpu-va (off) (declare (type u32 off)) (host-dx12p-upload-gpu-va off))
(defun present-shader-stage-arena () (pr-shader-arena *present*))

(define-texfmt-num-kind-fn dx12-format-int-kind
  :prefix "DXGI_FORMAT_" :host-p t
  :doc "0=float/norm, 1=UINT, 2=SINT for a DXGI_FORMAT render target.")

(defun present-dx12-clear-draw (p color-img fmt ikind r g b a mask x y w h)
  "Clear channels in MASK (bits R G B A) of COLOR-IMG in X Y W H via a fullscreen DXIL triangle."
  (declare (type present p) (type u32 color-img fmt x y w h) (type u8 ikind mask)
           (type single-float r g b a))
  (let* ((wmask (logand mask #xF))
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (declare (type u8 wmask))
    (when (= wmask 0)
      (return-from present-dx12-clear-draw 0))
    (when (= (present-dx12-ensure-clear-shaders p) 0)
      (when (= ikind 0)
        (dx12-emit-clear-rtv ar cmd (host-dx12p-image-view color-img) r g b a x y w h)
        (dx12a-reset ar))
      (return-from present-dx12-clear-draw 0))
    (let* ((sz (host-dx12p-image-size color-img))
           (iw (max 1 (ldb (byte 16 0) sz)))
           (ih (max 1 (ldb (byte 16 16) sz)))
           (off (present-upload 256 256))
           (cg *present-clear-gfx*))
      (declare (type u32 sz iw ih off))
      (setq cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
      (gfx-put-4x32 present-put32 off (f32-bits r) (f32-bits g) (f32-bits b) (f32-bits a))
      (gfx-init-clear-gfx cg iw ih fmt (host-dx12p-image-view color-img)
                          (pr-clear-vs-ptr p)
                          (cond ((= ikind 2) (pr-clear-ps-i-ptr p))
                                ((= ikind 1) (pr-clear-ps-u-ptr p))
                                (t (pr-clear-ps-f-ptr p)))
                          wmask x y w h)
      (present-pass-views cg)
      (let ((pso (present-pipeline cg)))
        (declare (type u64 pso))
        (when (/= pso 0)
          (present-bind-cbv 0 off)
          (dx12-emit-draw cmd (gfx-code topology triangle-list) 0 3 1 0)))))
  0)

(defun present-dx12-clear-color (p cmd ar color-img r g b a wmask x y w h)
  "Clear COLOR-IMG channels in WMASK via RTV clear when possible, else fullscreen DXIL triangle."
  (declare (type present p) (type u64 cmd) (type dx12-arena ar)
           (type u32 color-img x y w h) (type u8 wmask) (type single-float r g b a))
  (host-dx12p-image-use color-img 0)
  (let* ((fmt (host-dx12p-image-format color-img))
         (ikind (dx12-format-int-kind fmt)))
    (declare (type u32 fmt) (type u8 ikind))
    (cond ((and (= ikind 0) (= wmask #xF))
           (dx12-emit-clear-rtv ar cmd (host-dx12p-image-view color-img) r g b a x y w h)
           (dx12a-reset ar))
          (t
           (present-dx12-clear-draw p color-img fmt ikind r g b a wmask x y w h))))
  0)

(defun present-clear-masked (color-img r g b a mask x y w h)
  "Clear colour channels in MASK (bits R G B A) of COLOR-IMG in rectangle X Y W H."
  (declare (type u32 color-img x y w h) (type u8 mask) (type single-float r g b a))
  (let ((wmask (logand mask #xF)))
    (declare (type u8 wmask))
    (when (or (= color-img 0) (= wmask 0) (= w 0) (= h 0))
      (return-from present-clear-masked 0))
    (let* ((p *present*)
           (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p))))
      (present-dx12-clear-color p cmd (pr-arena p) color-img r g b a wmask x y w h)))
  0)

(defun present-clear-images (color-img depth-img r g b a depth stencil x y w h aspects)
  "Clear COLOR-IMG (RTV) and/or DEPTH-IMG (DSV) on the active DX12 command list."
  (declare (type u32 color-img depth-img stencil x y w h aspects)
           (type single-float r g b a depth))
  (let* ((p *present*)
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (when (and (/= color-img 0) (/= (logand aspects 1) 0))
      (present-dx12-clear-color p cmd ar color-img r g b a #xF x y w h))
    (when (and (/= depth-img 0) (/= (logand aspects 6) 0))
      (host-dx12p-image-use depth-img 0)
      (dx12-emit-clear-dsv ar cmd (host-dx12p-image-view depth-img) aspects depth stencil x y w h)
      (dx12a-reset ar))
    0))

(defun present-pass-views (g)
  "Record OMSetRenderTargets + RSSetViewports + RSSetScissorRects for core:gfx G."
  (declare (type core:gfx g))
  (let* ((p *present*)
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (dx12-emit-render-targets ar cmd g)
    (dx12-emit-viewports ar cmd g)
    (dx12-emit-scissors ar cmd g)
    (dx12a-reset ar)
    0))

(defun dx12-pipeline-key (g)
  "Compute a 64-bit key covering every field of G baked into Dx12GraphicsPipelineDesc."
  (declare (type core:gfx g))
  ;; Targets are currently single-sampled (SampleDesc.Count = 1), so key PSO sample count to 1.
  (gfx-hash-graphics-pipeline g (isa.dx12::dx12-resolve-topology-type (gfx-primitive-topology g)) 1))

(defun present-pipeline (g)
  "Ensure shaders in G and bind a cached D3D12 graphics PSO matching G."
  (declare (type core:gfx g))
  (let* ((p *present*)
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (present-dx12-ensure-shaders p)
    (when (= (gfx-ref g program 0 identity) 0)
      (setf (gfx-ref g program 0 identity) (pr-vs-ptr p)))
    (when (= (gfx-ref g program 1 identity) 0)
      (setf (gfx-ref g program 1 identity) (pr-ps-ptr p)))
    (let* ((key (dx12-pipeline-key g))
           (pso (present-pipeline-find p key)))
      (declare (type (unsigned-byte 64) key pso))
      (when (= pso 0)
        (unless (present-pipeline-room-p p)
          (present-skip p 4)
          (return-from present-pipeline 0))
        (let ((vs-sz (present-shader-size p (gfx-ref g program 0 identity)))
              (ps-sz (present-shader-size p (gfx-ref g program 1 identity)))
              (saved-samples (gfx-multisample-samples g)))
          (declare (type u32 vs-sz ps-sz) (type u8 saved-samples))
          (setf (gfx-multisample-samples g) 1)
          (setq pso (dx12-emit-graphics-pipeline ar (pr-device p) (pr-root-sig p) g vs-sz ps-sz))
          (dx12a-reset ar)
          (setf (gfx-multisample-samples g) saved-samples))
        (when (= pso 0)
          (present-skip p 4)
          (return-from present-pipeline 0))
        (present-pipeline-store p key pso
                                (gfx-ref g program 0 identity)
                                (gfx-ref g program 1 identity)))
      (unless (= pso (pr-pipeline p))
        (setf (pr-pipeline p) pso)
        (host-dx12-cmd-set-graphics-root-signature cmd (pr-root-sig p))
        (host-dx12-cmd-set-pipeline-state cmd pso))
      pso)))

(defun present-draw-call (g vertex-count instance-count first-vertex base-instance indexed index-count first-index base-vertex)
  "Bind full dynamic state matching G and issue DrawInstanced or DrawIndexedInstanced."
  (declare (type core:gfx g)
           (type u32 vertex-count instance-count first-vertex base-instance indexed index-count first-index)
           (type s32 base-vertex))
  (let* ((p *present*)
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (when (= (present-pipeline g) 0)
      (return-from present-draw-call 0))
    (dx12-emit-state ar cmd g)
    (dx12a-reset ar)
    (if (= indexed 0)
        (dx12-emit-draw cmd (gfx-primitive-topology g) first-vertex vertex-count instance-count base-instance)
        (dx12-emit-draw-indexed cmd (gfx-primitive-topology g) index-count instance-count first-index base-vertex base-instance))
    (setf (pr-draws p) (wrap 32 (+ (pr-draws p) 1)))
    1))

;; ---- CPU picture presenter (for non-GPU consoles & shots) ----

(defun present-picture (width height)
  (declare (type u32 width height))
  (let ((p *present*))
    (when (or (= (pr-open p) 0) (= width 0) (= height 0) (> (* width height) +dx12p-pic-max-pixels+))
      (return-from present-picture 0))
    (when (or (= (pr-pic-image p) 0) (/= (pr-pic-width p) width) (/= (pr-pic-height p) height))
      (when (/= (pr-pic-image p) 0)
        (host-dx12p-image-free (pr-pic-image p)))
      (let ((img (host-dx12p-texture width height 1 1 1 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM") 1)))
        (declare (type u32 img))
        (when (= img 0)
          (setf (pr-pic-image p) 0)
          (return-from present-picture 0))
        (setf (pr-pic-image p) img
              (pr-pic-width p) width
              (pr-pic-height p) height)))
    (setf (pr-picture-put-idx p) (present-upload (* width height 4) 256))
    1))

(defun present-picture-put (i rgba)
  (declare (type u32 i rgba))
  (let ((p *present*))
    (host-dx12p-put32 (wrap 32 (+ (pr-picture-put-idx p) (* i 4))) rgba)
    nil))

(defun present-picture-guest (ea)
  (declare (type u32 ea))
  (let* ((p *present*)
         (n (wrap 32 (* (pr-pic-width p) (pr-pic-height p))))
         (base (pr-picture-put-idx p)))
    (declare (type u32 n base))
    (dotimes (i n)
      (host-dx12p-put32 (wrap 32 (+ base (* i 4)))
                        (mem-read 32 (wrap 32 (+ ea (* i 4))) :le)))
    nil))

(defun present-show ()
  (let ((p *present*))
    (when (and (= (pr-open p) 1) (/= (pr-pic-image p) 0))
      (present-frame p)
      (host-dx12p-texture-copy (pr-pic-image p) 0 0 (pr-pic-width p) (pr-pic-height p) 1 (pr-picture-put-idx p))
      (present-frame-end p (pr-pic-image p)))
    0))

(defun present-show-black ()
  (let ((p *present*))
    (when (= (pr-open p) 1)
      (present-frame p)
      (let ((img (if (/= (pr-pic-image p) 0)
                     (pr-pic-image p)
                     (host-dx12p-image (max 1 (pr-width p)) (max 1 (pr-height p))
                                       (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))))
        (declare (type u32 img))
        (when (/= img 0)
          (setf (pr-pic-image p) img)
          (host-dx12p-image-use img 0)
          (dx12-emit-clear-rtv (pr-arena p) (pr-cmd p) (host-dx12p-image-view img)
                               0.0 0.0 0.0 1.0 0 0 0 0)
          (present-frame-end p img))))
    0))

(defun present-shot (path)
  (declare (type string path))
  (host-dx12p-dump path))

(defun present-pixel (x y) (declare (type u32 x y)) (host-dx12p-pixel x y))
(defun present-debug-errors () (host-dx12p-debug-errors))

(defun present-dx12-dispatch-uav (cs-bytes cs-len w0 w1 out-img)
  "create a 1-UAV Compute RootSig + PSO from DXIL CS-BYTES, run Dispatch(1,1,1) on u0, copy 4 words to OUT-IMG -> 1/0"
  (declare (type (simple-array u8 (65536)) cs-bytes) (type u32 cs-len w0 w1 out-img))
  (let* ((p *present*) (dev (pr-device p)) (ar (pr-arena p)) (sa (present-shader-stage-arena))
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p))))
    (declare (type u64 dev cmd))
    (dx12a-init sa)
    (let ((sh-ptr (dx12-copy-bytes-to-arena cs-bytes cs-len sa)))
      (declare (type u64 sh-ptr))
      (when (= sh-ptr 0) (return-from present-dx12-dispatch-uav 0))
      (let ((rp (dx12-alloc ar "Dx12RootParamDesc")) (rs-desc (dx12-alloc ar "Dx12RootSignatureDesc")))
        (dx12-set ar "Dx12RootParamDesc" rp
                  :parameter-type (dx12-value "D3D12_ROOT_PARAMETER_TYPE_UAV")
                  :shader-visibility (dx12-value "D3D12_SHADER_VISIBILITY_ALL")
                  :shader-register 0 :register-space 0)
        (dx12-set ar "Dx12RootSignatureDesc" rs-desc
                  :parameters rp :num-parameters 1 :static-samplers 0 :num-static-samplers 0 :flags 0)
        (let ((rs (host-dx12-create-root-signature dev rs-desc))
              (cso-desc (dx12-alloc ar "Dx12ComputePipelineDesc")))
          (declare (type u64 rs cso-desc))
          (when (= rs 0) (return-from present-dx12-dispatch-uav 0))
          (dx12-set ar "Dx12ComputePipelineDesc" cso-desc :root-signature rs :cs-bytecode sh-ptr :cs-size cs-len)
          (let ((pso (host-dx12-create-compute-pipeline-state dev cso-desc))
                (uav (host-dx12-create-committed-buffer
                      dev (dx12-value "D3D12_HEAP_TYPE_DEFAULT") 256
                      (dx12-value "D3D12_RESOURCE_FLAG_ALLOW_UNORDERED_ACCESS")
                      (dx12-value "D3D12_RESOURCE_STATE_COMMON")))
                (uoff (present-upload 256 256)))
            (declare (type u64 pso uav) (type u32 uoff))
            (flet ((release-all ()
                     (when (/= pso 0) (host-dx12-release pso))
                     (when (/= uav 0) (host-dx12-release uav))
                     (host-dx12-release rs)))
              (when (or (= pso 0) (= uav 0)) (release-all) (return-from present-dx12-dispatch-uav 0))
              (macrolet ((tr (from-s to-s)
                           `(host-dx12-cmd-resource-barrier-transition
                             cmd uav (dx12-value ,from-s) (dx12-value ,to-s) #xFFFFFFFF)))
                (gfx-put-4x32 present-put32 uoff w0 w1 0 0)
                (host-dx12-cmd-copy-buffer-region cmd uav 0 (host-dx12p-upload-buffer 0) uoff 256)
                (tr "D3D12_RESOURCE_STATE_COPY_DEST" "D3D12_RESOURCE_STATE_UNORDERED_ACCESS")
                (host-dx12-cmd-set-compute-root-signature cmd rs)
                (host-dx12-cmd-set-pipeline-state cmd pso)
                (host-dx12-cmd-set-compute-root-unordered-access-view cmd 0 (host-dx12-resource-gpu-virtual-address uav))
                (host-dx12-cmd-dispatch cmd 1 1 1)
                (host-dx12-cmd-resource-barrier-uav cmd uav)
                (tr "D3D12_RESOURCE_STATE_UNORDERED_ACCESS" "D3D12_RESOURCE_STATE_COPY_SOURCE"))
              (present-target-use out-img 3)
              (let ((dst-loc (dx12-alloc ar "Dx12TextureCopyLoc")) (src-loc (dx12-alloc ar "Dx12TextureCopyLoc")))
                (dx12-set ar "Dx12TextureCopyLoc" dst-loc :resource (present-target-handle out-img) :is-footprint 0 :subresource-index 0)
                (dx12-set ar "Dx12TextureCopyLoc" src-loc :resource uav :is-footprint 1 :offset 0
                          :format (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM") :width 4 :height 1 :depth 1 :row-pitch 256)
                (host-dx12-cmd-copy-texture-region cmd dst-loc 0 0 0 src-loc 0))
              (present-target-use out-img 0)
              (present-frame-end p out-img)
              (release-all)
              1)))))))
