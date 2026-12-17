;; A draw's textures made ready (src/sys/nx/gpuvk.lisp MX-VK-TEXTURE),
;; on the device. Guest memory: GPU #x100000..#x1FFFFF maps guest #x1000000000. The header pool at GPU #x100000 (2
;; entries), the sampler pool at #x101000 (1). Header 0: block linear A8B8G8R8, 64 x 40, blocks 4 GOBs high, at
;; #x140000; header 1: pitch R8, 50 x 20, pitch 64, at #x180000. Sampler 0: clamp to edge, linear (the words from
;; clb197tex.h's fields [OPENGPUDOC], as tests/isa/sm53/tic.lisp's). Byte o of the block linear surface is
;; SRC-BYTE o, byte o of the pitch one SRC-BYTE (o + 7).
;;
;; Each step is a frame of its own. Units 0 and 1 are made (two uploads), read back and checked against the CPU walk (mx-bl-offset; the pitch rows);
;; unit 0 again is a hit of the texture cache; then an engine writes one word into texture 0 (MX-WRITE32) and unit 0
;; is uploaded again, with the new byte in place. A draw with no program then is refused before it stages its
;; buffers (step 9f: its programs come first, so no input is staged). Lowered with the vulkan resolute (tests/present/gpu.cmake); mxreadytrace.lisp runs it on the
;; reference device with no check of bytes.

(defpackage :present-mxready-test
  (:use :cl :core :lib :dev.gpu.nvgpu :isa.nvsass)
  (:import-from :dev.gpu.nvgpu #:mx-vk-texture #:*mx-vk-tex-made* #:*mx-vk-unshaded* #:*mx-vk-tex-refused*
                #:mx-bl-detile-close)
  (:export #:main #:*check*))

(in-package :present-mxready-test)

(defvar *check* t)                      ; read the images back and check them (the device only)

(defun src-byte (o)
  (declare (type (unsigned-byte 32) o))
  (logand (ash (wrap 32 (* (+ o 1) 2654435761)) -13) 255))

(defun mxm (m v) (mx-3d-method 0 m v 1))

(defun gput (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
  (wmem-write 32 (ldb (byte 39 0) (gmmu-translate gva)) v))

(defun count-line (label x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string label) (host-write-string " ") (host-write-udec x) (host-newline))

(defun setup ()
  (host-wmem-reserve 39)
  (maxwell-reset)
  (gmmu-map #x100000 #x1000000000 #x100000 0)
  ;; header 0, header 1, sampler 0 (their words that are not 0)
  (gput #x100000 #x58D24908)
  (gput #x100004 #x140000)
  (gput #x100008 #x600000)
  (gput #x10000C #x10)
  (gput #x100010 #x380003F)
  (gput #x100014 #x80000027)
  (gput #x100020 #x7012491D)
  (gput #x100024 #x180000)
  (gput #x100028 #x400000)
  (gput #x10002C #x2)
  (gput #x100030 #x3800031)
  (gput #x100034 #x80000013)
  (gput #x101000 #x92)
  (gput #x101004 #x62)
  (dotimes (o (mx-bl-size 256 40 1 2 0))
    (wmem-write 8 (+ #x1000000000 #x40000 o) (src-byte o)))
  (dotimes (o (* 64 20))
    (wmem-write 8 (+ #x1000000000 #x80000 o) (src-byte (+ o 7))))
  ;; SET_TEX_HEADER_POOL_A to _C, SET_TEX_SAMPLER_POOL_A to _C
  (mxm #x55D 0) (mxm #x55E #x100000) (mxm #x55F 1)
  (mxm #x557 0) (mxm #x558 #x101000) (mxm #x559 0)
  nil)

(defun check (label image w h tb bl)
  "IMAGE's bytes against the CPU walk; the frame ends (a step a frame: a block linear upload takes a whole window
   of the upload space, src/present/detile.lisp)"
  (declare (type (unsigned-byte 32) image w h tb) (type boolean bl))
  (unless *check* (present:present-flush present:*present*))
  (when *check*
    (present:present-frame present:*present*)
    (present:host-vkp-read-image image w h 0 tb)
    (present:present-flush present:*present*)   ; in every run (main): the next step is a frame of its own
    (present:host-vkp-wait)
    (let ((differ 0) (wb (* w tb)))
      (declare (type (unsigned-byte 32) differ wb))
      (dotimes (y h)
        (dotimes (x wb)
          (let ((want (if bl
                          (wmem-read 8 (+ #x1000000000 #x40000 (wrap 32 (mx-bl-offset x y 0 wb h 2 0))))
                          (wmem-read 8 (+ #x1000000000 #x80000 (* y 64) x)))))
            (declare (type (unsigned-byte 32) want))
            (unless (= want (present:host-vkp-get (+ (* y wb) x) 1)) (setq differ (+ differ 1))))))
      (host-write-string label) (host-write-string " bytes ") (host-write-udec (* wb h))
      (host-write-string " differ ") (host-write-udec differ) (host-newline)))
  nil)

(define-entry main "main" ()
  (setup)
  (if (/= (present:present-open 64 32 2) 0)
      (progn (host-write-string "SKIP: no Vulkan device") (host-newline))
      (let ((p present:*present*))
        (let ((a (mx-vk-texture p 0 0 0)) (b (mx-vk-texture p 0 1 1)))
          (declare (type (unsigned-byte 32) a b))
          (count-line "made" *mx-vk-tex-made*)
          (check "unit 0" a 64 40 4 t)
          (check "unit 1" b 50 20 1 nil)
          (count-line "again: same image" (if (= (mx-vk-texture p 0 0 0) a) 1 0))
          (count-line "made" *mx-vk-tex-made*)
          ;; an engine's word into texture 0's first GOB
          (mx-write32 #x140000 #xA1B2C3D4)
          (count-line "written: same image" (if (= (mx-vk-texture p 0 0 0) a) 1 0))
          (count-line "made" *mx-vk-tex-made*)
          (check "unit 0 written" a 64 40 4 t))
        ;; a draw: stream 0 (#x1C0000, 64 bytes, stride 16), a constant buffer (#x1D0000, 256 bytes, vertex slot 0)
        (mxm #x700 (logior 16 (ash 1 12))) (mxm #x701 0) (mxm #x702 #x1C0000) (mxm #x7C0 0) (mxm #x7C1 #x1C003F)
        (mxm #x8E0 #x100) (mxm #x8E1 0) (mxm #x8E2 #x1D0000) (mxm #x904 1)
        (mxm #x485 (logior (ash 3 16) (ash 4 28)))
        (count-line "unshaded" *mx-vk-unshaded*)
        (count-line "inputs staged" present::*present-input-staged*)
        (count-line "textures refused" *mx-vk-tex-refused*)
        (present::texcache-say)
        (mx-bl-detile-close p)
        (present:present-close))))
