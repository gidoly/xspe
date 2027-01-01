;;;; dx12.lisp - unit test for PS2 GS presentation over the shared DX12 presenter (showgen.lisp + dx12gfx).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps2)

(defparameter *ps2-dx12-pass* 0)
(defparameter *ps2-dx12-fail* 0)

(defun ps2-dx12-check (label ok)
  (if ok
      (setq *ps2-dx12-pass* (+ *ps2-dx12-pass* 1))
      (progn
        (setq *ps2-dx12-fail* (+ *ps2-dx12-fail* 1))
        (format t "FAIL ~A~%" label))))

(defun ps2-dx12-find (name)
  (dolist (e present::*present-dx12-trace* nil)
    (when (and (consp e) (stringp (car e)) (string= (car e) name))
      (return e))))

(defun ps2-dx12-upload-rgba-ok (off r g b a)
  (and (= (aref present::*present-dx12-upload* off) r)
       (= (aref present::*present-dx12-upload* (+ off 1)) g)
       (= (aref present::*present-dx12-upload* (+ off 2)) b)
       (= (aref present::*present-dx12-upload* (+ off 3)) a)))

(defun run-ps2-dx12-tests ()
  (present::present-dx12-trace-reset t)
  (stage-reset)
  (isa.gs:gs-reset *gsm*)
  ;; Opening the shared DX12 presenter succeeds and showgen refuses GPU GS cleanly
  (let ((rc (present:present-open 640 480 2)))
    (ps2-dx12-check "open-ok" (>= rc 0))
    (ps2-dx12-check "gs-not-loaded" (null (gs-loaded)))
    (ps2-dx12-check "gs-open-refuses-gpu" (= (gs-open) -4))
    (ps2-dx12-check "gs-drawn-elsewhere-0" (= (gs-drawn-elsewhere *gsm*) 0)))
  ;; Populate a 16x8 CPU GS picture in staging RAM (NTSC 4:3) and present via ps2-show
  (let ((buf (stage-alloc (* 4 64 64))))
    (setq *pic-buf* buf
          *pic-w* 16
          *pic-h* 8
          *pic-hash* #x123456789ABCDEF0
          *video-mode* 2
          *osd-screen* 0
          *video-told* 0)
    (mem-write 32 buf #x112233FF)
    (mem-write 32 (+ buf (* 4 127)) #xAABBCCFF)
    (ps2-show)
    (let ((tex (ps2-dx12-find "texture"))
          (cpy (ps2-dx12-find "texture-copy"))
          (fsub (ps2-dx12-find "frame-submit"))
          (fpres (ps2-dx12-find "frame-present")))
      (ps2-dx12-check "ntsc-video-told" (/= *video-told* 0))
      (ps2-dx12-check "ntsc-texture"
                      (and tex
                           (= (third tex) 16)
                           (= (fourth tex) 8)
                           (= (eighth tex) (isa.dx12:dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM"))))
      (ps2-dx12-check "ntsc-copy"
                      (and cpy
                           (= (fifth cpy) 16)
                           (= (sixth cpy) 8)))
      (ps2-dx12-check "ntsc-pixel-0"
                      (and cpy (ps2-dx12-upload-rgba-ok (eighth cpy) #x11 #x22 #x33 #xFF)))
      (ps2-dx12-check "ntsc-pixel-last"
                      (and cpy (ps2-dx12-upload-rgba-ok (+ (eighth cpy) (* 4 127)) #xAA #xBB #xCC #xFF)))
      (ps2-dx12-check "ntsc-frame-submit"
                      (and fsub tex (= (second fsub) (second tex))))
      (ps2-dx12-check "ntsc-frame-present" (not (null fpres)))
      (ps2-dx12-check "frame-hash" (= (ps2-frame-hash) #x123456789ABCDEF0)))
    ;; Switch to PAL 16:9 and resize picture to 32x16 -> presenter recreates texture cleanly
    (let ((prev-told *video-told*))
      (setq *pic-w* 32
            *pic-h* 16
            *video-mode* 3
            *osd-screen* 2)
      (mem-write 32 buf #x445566FF)
      (ps2-show)
      (let ((tex (ps2-dx12-find "texture"))
            (cpy (ps2-dx12-find "texture-copy")))
        (ps2-dx12-check "pal-video-told-updated" (/= *video-told* prev-told))
        (ps2-dx12-check "pal-texture-resized"
                        (and tex (= (third tex) 32) (= (fourth tex) 16)))
        (ps2-dx12-check "pal-pixel-0"
                        (and cpy (ps2-dx12-upload-rgba-ok (eighth cpy) #x44 #x55 #x66 #xFF))))))
  ;; Closing the DX12 presenter cleans up with zero debug errors
  (present:present-close)
  (ps2-dx12-check "close-clears-open" (= present::*present-dx12-open* 0))
  (ps2-dx12-check "zero-debug-errors" (= (present:present-debug-errors) 0))
  (format t "ps2_dx12: ~D passed, ~D failed~%" *ps2-dx12-pass* *ps2-dx12-fail*))

(run-ps2-dx12-tests)
