;;;; dx12present.lisp - verify NDS 2D/3D presentation through core:gfx + DX12 presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nds)

(defun dx12-test-io (a v)
  (declare (type u32 a v))
  (nds-gpu-io-write 32 a v))

(defun dx12-test-vtx (x y)
  (declare (type s32 x y))
  (dx12-test-io #x400048C (logior (logand x #xFFFF) (ash (logand y #xFFFF) 16)))
  (dx12-test-io #x400048C 0))

(defun dx12-test-frame ()
  (dotimes (l 263)
    (nds-gpu-line l)
    (when (= l 192) (nds-gpu-vblank))
    (when (= l 214) (nds-gpu-draw 0)))
  nil)

(defun dx12-upload-u32 (off)
  (declare (type u32 off))
  (logior (aref present::*present-dx12-upload* off)
          (ash (aref present::*present-dx12-upload* (+ off 1)) 8)
          (ash (aref present::*present-dx12-upload* (+ off 2)) 16)
          (ash (aref present::*present-dx12-upload* (+ off 3)) 24)))

(defun dx12-find-trace (name)
  (dolist (entry present::*present-dx12-trace*)
    (when (and (consp entry) (stringp (car entry)) (string= (car entry) name))
      (return-from dx12-find-trace entry)))
  nil)

(defun dx12-count-trace (name)
  (let ((n 0))
    (declare (type u32 n))
    (dolist (entry present::*present-dx12-trace* n)
      (when (and (consp entry) (stringp (car entry)) (string= (car entry) name))
        (setq n (+ n 1))))))

(defun check-eq (label got want)
  (unless (= got want)
    (error "nds_dx12_present: ~A got ~X want ~X" label got want)))

(defun main ()
  (present::present-dx12-trace-reset t)
  (present:present-video-mode 256 384 256 384)
  (check-eq "present-open" (present:present-open 256 384 2) 0)
  (check-eq "pr-open" (present:pr-open present:*present*) 1)
  (check-eq "gx-card-open" (isa.ndsgx:gx-card-open) -2)
  (check-eq "nds-pic-active-p" (nds-pic-active-p) 0)

  (nds-gpu-reset)
  ;; Engine A backdrop green (03E0), Engine B backdrop blue (7C00)
  (setf (aref *tpal* 0) #xE0 (aref *tpal* 1) #x03
        (aref *tpal* #x400) #x00 (aref *tpal* #x401) #x7C)
  (dx12-test-io #x4000000 (logior 8 (ash 1 8) (ash 1 16)))
  (dx12-test-io #x4001000 (ash 1 16))
  (dx12-test-io #x4000060 0)
  ;; Red 3D triangle across the center of Engine A
  (dx12-test-io #x4000580 (logior (ash 255 16) (ash 191 24)))
  (dx12-test-io #x40004A4 (logior #xC0 (ash 31 16)))
  (dx12-test-io #x4000500 0)
  (dx12-test-io #x4000480 #x001F)
  (dx12-test-vtx -2048 -2048)
  (dx12-test-vtx 2048 -2048)
  (dx12-test-vtx 0 2048)
  (dx12-test-io #x4000540 0)

  ;; Frame 1 (slot 0, upload offset 0): Engine A backdrop green on top
  (dx12-test-frame)
  (let ((tex (dx12-find-trace "texture"))
        (copy (dx12-find-trace "texture-copy")))
    (unless (and tex (= (nth 2 tex) 256) (= (nth 3 tex) 384))
      (error "nds_dx12_present: expected 256x384 DX12 texture, got ~S" tex))
    (unless (and copy (= (nth 4 copy) 256) (= (nth 5 copy) 384))
      (error "nds_dx12_present: expected 256x384 DX12 texture-copy, got ~S" copy))
    (let ((off (+ (nth 7 copy) (* (+ (* 10 256) 10) 4))))
      (check-eq "dx12-upload-green" (dx12-upload-u32 off) #xFF00FB00)))

  ;; Frame 2 (slot 1): 3D red triangle composed onto Engine A
  (dx12-test-frame)
  (check-eq "tri-top" (aref *nds-frame* (+ (* 100 256) 128)) #x00003F)
  (check-eq "bg-top" (aref *nds-frame* (+ (* 10 256) 10)) #x003E00)

  ;; Swap screens via POWCNT1 bit 15 clear: Engine B moves to top (blue)
  (dx12-test-io #x4000304 #x020F)
  (dx12-test-frame)
  ;; Frame 4 returns to slot 0 (upload offset 0) with swapped screens
  (setq present::*present-dx12-trace* (list :start))
  (dx12-test-frame)
  (check-eq "tri-bot" (aref *nds-frame* (+ (* 292 256) 128)) #x00003F)
  (let ((copy (dx12-find-trace "texture-copy")))
    (unless (and copy (= (nth 4 copy) 256) (= (nth 5 copy) 384))
      (error "nds_dx12_present: expected swapped 256x384 texture-copy, got ~S" copy))
    (let ((off (+ (nth 7 copy) (* (+ (* 10 256) 10) 4))))
      (check-eq "dx12-upload-blue" (dx12-upload-u32 off) #xFFFB0000)))
  (check-eq "texture-copy-count" (dx12-count-trace "texture-copy") 1)

  (present:present-close)
  (check-eq "pr-closed" (present:pr-open present:*present*) 0)
  (host-write-string "PASS: nds_dx12_present")
  (host-newline))

(main)
