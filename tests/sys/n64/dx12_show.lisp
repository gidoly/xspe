;;;; dx12_show.lisp - N64 VI picture presentation through the shared core:gfx + DX12 presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.n64)

(defparameter *dx12-show-pass* 0)
(defparameter *dx12-show-fail* 0)

(defun dx12-show-check (label ok)
  (if ok
      (setq *dx12-show-pass* (+ *dx12-show-pass* 1))
      (progn
        (setq *dx12-show-fail* (+ *dx12-show-fail* 1))
        (format t "FAIL ~A~%" label))))

(defun dx12-show-upload-u32 (off)
  (logior (aref present::*present-dx12-upload* off)
          (ash (aref present::*present-dx12-upload* (+ off 1)) 8)
          (ash (aref present::*present-dx12-upload* (+ off 2)) 16)
          (ash (aref present::*present-dx12-upload* (+ off 3)) 24)))

(defun dx12-show-copy-count ()
  (count "texture-copy" present::*present-dx12-trace*
         :key (lambda (e) (and (consp e) (car e)))
         :test #'string=))

(defun dx12-show-last-copy ()
  (find "texture-copy" present::*present-dx12-trace*
        :key (lambda (e) (and (consp e) (car e)))
        :test #'string=))

(defun dx12-show-vi-set (ctrl origin width h-end v-end)
  (mips-bus-write32 #x04400000 ctrl)
  (mips-bus-write32 #x04400004 origin)
  (mips-bus-write32 #x04400008 width)
  (mips-bus-write32 #x04400024 h-end)
  (mips-bus-write32 #x04400028 v-end)
  (mips-bus-write32 #x04400030 #x400)
  (mips-bus-write32 #x04400034 #x400)
  nil)

(defun run-n64-dx12-show-tests ()
  (setq *fmt-verbose* 0 *rdram-size* #x800000)
  (n64-power-on)
  (n64-reset)

  ;; 1. 32-bit RGBA8888 4x2 VI framebuffer -> present-picture + present-show (slot 0)
  (present::present-dx12-trace-reset t)
  (dx12-show-check "present-open-1" (= (present:present-open 640 480 2) 0))
  (present:present-video-mode 640 480 4 3)
  (let ((p present:*present*)
        (base #x10000)
        (pixels (vector #xFF0000FF #x00FF00FF #x0000FFFF #xFFFF00FF
                        #xFF00FFFF #x00FFFFFF #x112233FF #xAABBCCFF)))
    (dotimes (i 8)
      (mem-write 32 (+ base (* i 4)) (aref pixels i)))
    (dx12-show-vi-set 3 base 4 4 4)
    (dx12-show-check "rgba32-size" (= (vi-picture-size) (+ 4 (* 65536 2))))
    (n64-show)
    (let ((cpy (dx12-show-last-copy)))
      (dx12-show-check "rgba32-frame-count" (= (present:pr-frames p) 1))
      (dx12-show-check "rgba32-pic-dims"
                       (and (= (present:pr-pic-width p) 4)
                            (= (present:pr-pic-height p) 2)))
      (dx12-show-check "rgba32-copy-logged"
                       (and cpy (= (fifth cpy) 4) (= (sixth cpy) 2)))
      (when cpy
        (let ((off (eighth cpy)) (ok t))
          (dotimes (y 2)
            (dotimes (x 4)
              (let* ((idx (+ (* y 4) x))
                     (got (dx12-show-upload-u32 (+ off (* idx 4))))
                     (want (bswap 32 (vi-pixel x y))))
                (when (/= got want)
                  (setq ok nil)))))
          (dx12-show-check "rgba32-pixels-match" ok))))

    ;; 2. Blank VI -> present-show-black path (no additional texture-copy)
    (let ((copies-before (dx12-show-copy-count)))
      (dx12-show-vi-set 0 #x10000 4 4 4)
      (dx12-show-check "blank-size-zero" (= (vi-picture-size) 0))
      (n64-show)
      (dx12-show-check "blank-frame-count" (= (present:pr-frames p) 2))
      (dx12-show-check "blank-no-tex-copy" (= (dx12-show-copy-count) copies-before)))

    (present:present-close)
    (dx12-show-check "present-closed-1" (= (present:pr-open p) 0)))

  ;; 3. 16-bit RGBA5551 4x2 VI framebuffer -> present-picture + present-show (fresh slot 0)
  (present::present-dx12-trace-reset t)
  (dx12-show-check "present-open-2" (= (present:present-open 640 480 2) 0))
  (present:present-video-mode 640 480 4 3)
  (let ((p present:*present*)
        (base #x12000)
        (pixels (vector #xF801 #x07C1 #x003F #xFFC1
                        #xF83F #x07FF #x8421 #xFFFF)))
    (dotimes (i 8)
      (mem-write 16 (+ base (* i 2)) (aref pixels i)))
    (dx12-show-vi-set 2 base 4 4 4)
    (dx12-show-check "rgba16-size" (= (vi-picture-size) (+ 4 (* 65536 2))))
    (n64-show)
    (let ((cpy (dx12-show-last-copy)))
      (dx12-show-check "rgba16-frame-count" (= (present:pr-frames p) 1))
      (dx12-show-check "rgba16-pic-dims"
                       (and (= (present:pr-pic-width p) 4)
                            (= (present:pr-pic-height p) 2)))
      (dx12-show-check "rgba16-copy-logged"
                       (and cpy (= (fifth cpy) 4) (= (sixth cpy) 2)))
      (when cpy
        (let ((off (eighth cpy)) (ok t))
          (dotimes (y 2)
            (dotimes (x 4)
              (let* ((idx (+ (* y 4) x))
                     (got (dx12-show-upload-u32 (+ off (* idx 4))))
                     (want (bswap 32 (vi-pixel x y))))
                (when (/= got want)
                  (setq ok nil)))))
          (dx12-show-check "rgba16-pixels-match" ok))))

    (present:present-close)
    (dx12-show-check "present-closed-2" (= (present:pr-open p) 0)))

  (format t "n64_dx12_show: ~D passed, ~D failed~%" *dx12-show-pass* *dx12-show-fail*)
  (when (> *dx12-show-fail* 0)
    (error "n64_dx12_show: ~D check(s) failed" *dx12-show-fail*)))

(run-n64-dx12-show-tests)
