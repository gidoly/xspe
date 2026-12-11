;; Live Vulkan test for masked colour clears on integer targets (UINT and SINT, src/present/shader.lisp & frame.lisp):
;;   1. 16x16 R8G8B8A8_UINT full-cleared to (0, 200, 0, 7), then left half masked-cleared (R+B = #x5)
;;      to (9, 0, 9, 0) -> left holds 0709C809, right keeps 0700C800.
;;   2. 16x16 R8G8B8A8_SINT full-cleared to (-5, 20, 30, -1), then left half masked-cleared (R+A = #x9)
;;      to (-10, 0, 0, 50) -> left holds 321E14F6, right keeps FF1E14FB.
;;   3. 2-attachment MRT (att 0 UNORM, att 1 UINT): att 1 full-cleared then right half masked-cleared (G+A = #xA)
;;      with mixed float/integer attachments -> right holds 4401AA00.

(in-package :present)

(defvar *test-gfx* (make-gfx))

(defun show32 (label x)
  (declare (type (unsigned-byte 32) x))
  (host-write-string label) (host-write-string " ") (host-write-hex x 8) (host-newline))

(defun count-line (label n)
  (declare (type (unsigned-byte 64) n))
  (host-write-string label) (host-write-string " ") (host-write-udec n) (host-newline))

(define-entry main "main" ()
  (cond ((or (= (present-surface-vk-format #x100F1) 0) (= (present-surface-vk-format #x100F2) 0))
         (host-write-string "SKIP: integer color formats require device limits") (host-newline))
        ((/= (present-open 64 32 2) 0)
         (host-write-string "SKIP: no Vulkan device") (host-newline))
        (t
         (let ((p *present*)
               (g *test-gfx*))
           (setf (gfx-ref g pass width) 16
                 (gfx-ref g pass height) 16
                 (gfx-ref g pass layers) 1
                 (gfx-ref g color-target count) 1
                 (gfx-ref g attachment 0 address) #x100000
                 (gfx-ref g color-target 0 format) #x100F1
                 (gfx-ref g blend 0 write-enable) 1
                 (gfx-ref g blend 0 write-mask) #xF)
           (gfx-clear g 1 0 (bits-f32 0) (bits-f32 200) (bits-f32 0) (bits-f32 7) 1.0 0 0 0 16 16)
           (present-clear p g)
           (gfx-clear-masked g 1 0 #x5 (bits-f32 9) (bits-f32 0) (bits-f32 9) (bits-f32 0) 1.0 0 0 0 8 16)
           (present-clear p g)

           (setf (gfx-ref g attachment 0 address) #x120000
                 (gfx-ref g color-target 0 format) #x100F2)
           (gfx-clear g 1 0 (bits-f32 #xFFFFFFFB) (bits-f32 20) (bits-f32 30) (bits-f32 #xFFFFFFFF) 1.0 0 0 0 16 16)
           (present-clear p g)
           (gfx-clear-masked g 1 0 #x9 (bits-f32 #xFFFFFFF6) (bits-f32 0) (bits-f32 0) (bits-f32 50) 1.0 0 0 0 8 16)
           (present-clear p g)

           (setf (gfx-ref g color-target count) 2
                 (gfx-ref g attachment 0 address) #x140000
                 (gfx-ref g color-target 0 format) #x100F3
                 (gfx-ref g attachment 1 address) #x160000
                 (gfx-ref g color-target 1 format) #x100F1
                 (gfx-ref g blend 1 write-enable) 1
                 (gfx-ref g blend 1 write-mask) #xF)
           (gfx-clear g 1 1 (bits-f32 0) (bits-f32 2) (bits-f32 1) (bits-f32 3) 1.0 0 0 0 16 16)
           (present-clear p g)
           (gfx-clear-masked g 1 1 #xA (bits-f32 99) (bits-f32 #xAA) (bits-f32 99) (bits-f32 #x44) 1.0 0 8 0 8 16)
           (present-clear p g)

           (present-frame p)
           (present-end-pass p)
           (let ((img-ui (present-target p #x100000 16 16 #x100F1))
                 (img-si (present-target p #x120000 16 16 #x100F2))
                 (img-mrt (present-target p #x160000 16 16 #x100F1)))
             (declare (type (unsigned-byte 32) img-ui img-si img-mrt))
             (host-vkp-read-image img-ui 16 16 0 4)
             (host-vkp-read-image img-si 16 16 1024 4)
             (host-vkp-read-image img-mrt 16 16 2048 4)
             (present-flush p)
             (host-vkp-wait)
             (show32 "uint masked (2,2)" (host-vkp-get (* (+ (* 2 16) 2) 4) 4))
             (show32 "uint unmasked (12,2)" (host-vkp-get (* (+ (* 2 16) 12) 4) 4))
             (show32 "sint masked (2,2)" (host-vkp-get (+ 1024 (* (+ (* 2 16) 2) 4)) 4))
             (show32 "sint unmasked (12,2)" (host-vkp-get (+ 1024 (* (+ (* 2 16) 12) 4)) 4))
             (show32 "mrt att1 masked (12,2)" (host-vkp-get (+ 2048 (* (+ (* 2 16) 12) 4)) 4))
             (show32 "mrt att1 unmasked (2,2)" (host-vkp-get (+ 2048 (* (+ (* 2 16) 2) 4)) 4)))
           (count-line "clears" (pr-clears p))
           (count-line "skipped" (pr-skipped p))
           (present-close)))))
