;;;; dx12wire.lisp - verify PS1 Direct3D 12 presenter wiring through shared core:gfx + dx12gfx.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps1)

(defun dx12w-chk (name ok)
  (declare (type string name))
  (unless ok
    (host-write-string "FAIL: ")
    (host-write-string name)
    (host-newline))
  nil)

(defun dx12w-gp0 (w)
  (declare (type u32 w))
  (io-write32 #x1F801810 w)
  nil)

(defun dx12w-gp1 (w)
  (declare (type u32 w))
  (io-write32 #x1F801814 w)
  nil)

(defun test-ps1-dx12 ()
  (ps1-reset)

  ;; Shared core/gfx/noraster.lisp surface exported by dx12pkg.lisp:
  ;; present-raster-open returns -1 so PS1 stays on CPU reference rasterizer + picture present.
  (dx12w-chk "raster-open-fallback" (= (ps1-raster-open) -1))
  (dx12w-chk "vk-raster-stays-off" (= *vk-raster* 0))
  (dx12w-chk "raster-draw-fallback" (= (present:present-raster-draw (gpu-gfx *gpu*)) 0))
  (dx12w-chk "raster-upload-begin-fallback" (= (present:present-raster-upload-begin 16 16) 0))
  (dx12w-chk "raster-show-fallback" (= (present:present-raster-show 0 0 320 240 0) 1))
  (dx12w-chk "raster-read-fallback" (= (present:present-raster-read 0 0 16 16) -1))
  (dx12w-chk "raster-get-fallback" (= (present:present-raster-get 0 2) 0))
  (dx12w-chk "raster-want-zero"
             (and (= (present:present-raster-want-x) 0)
                  (= (present:present-raster-want-y) 0)
                  (= (present:present-raster-want-w) 0)
                  (= (present:present-raster-want-h) 0)))
  (dx12w-chk "px-card-nopixeldraws" (= (px-card *gpu* #x20000000 0 16) 2))

  ;; Shared abstract core:gfx + dx12gfx presenter state is wired and reset cleanly.
  (dx12w-chk "dx12gfx-present-closed" (= (present:pr-open present:*present*) 0))
  (dx12w-chk "dx12gfx-reset" (= (present:present-dx12gfx-reset present:*dx12gfx*) 0))
  (dx12w-chk "dx12gfx-gfx-attached" (not (null (present:dgx-gfx present:*dx12gfx*))))

  ;; Drive PS1 GP1 + GP0 (fill + flat triangle) and route ps1-show through DX12 presenter.
  (dx12w-gp1 #x00000000) ; reset GPU
  (dx12w-gp1 #x08000001) ; display mode: 320x240 NTSC 15-bit
  (dx12w-gp1 #x03000000) ; display enable
  (dx12w-gp0 #xE3000000) ; area top-left (0, 0)
  (dx12w-gp0 #xE403BCFF) ; area bottom-right (255, 239)
  (dx12w-gp0 #xE5000000) ; drawing offset (0, 0)
  (dx12w-gp0 #x02302010) ; GP0(02h) quick fill
  (dx12w-gp0 #x00000000)
  (dx12w-gp0 #x00F00140) ; 320x240
  (dx12w-gp0 #x202080F0) ; GP0(20h) flat triangle
  (dx12w-gp0 #x00100010)
  (dx12w-gp0 #x00100080)
  (dx12w-gp0 #x00800040)

  (dx12w-chk "display-size-320x240" (= (display-size) (+ 320 (* 65536 240))))
  (dx12w-chk "vram-filled" (/= (vram-ref *gpu* 0 0) 0))
  (dx12w-chk "vram-triangle" (/= (vram-ref *gpu* 48 32) (vram-ref *gpu* 0 0)))
  (let ((h1 (ps1-frame-hash))
        (h2 (ps1-frame-hash)))
    (declare (type u64 h1 h2))
    (dx12w-chk "frame-hash-nonzero-stable" (and (/= h1 0) (= h1 h2))))

  ;; ps1-show updates NTSC video mode and routes through DX12 present-picture / present-show-black.
  (ps1-show)
  (dx12w-chk "video-mode-ntsc" (= *video-told* 1))
  (dx12w-chk "vk-raster-still-off" (= *vk-raster* 0))

  (host-write-string "ps1_dx12: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-ps1-dx12))

(main)
