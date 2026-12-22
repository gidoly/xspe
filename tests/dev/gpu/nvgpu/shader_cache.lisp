;;;; shader_cache.lisp - Maxwell 3D/compute shader-cache invalidation methods -> progs invalidation,
;;;; and mx-derive-texture per-unit TIC/TSC memoization.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

;; Wire nvgpu shader-cache invalidations directly into present:progs-invalidate-code, matching the presenters.
(defun dev.gpu.nvgpu::mx-invalidate-shader-cache ()
  (present:progs-invalidate-code)
  nil)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun write-words (pa vals)
  (loop for w in vals for i from 0
        do (wmem-write 32 (+ pa (* i 4)) w)))

;;; ---- Test A: all 4 shader-cache-invalidation methods + rewritten shader at same address ----

(maxwell-reset)
(gmmu-reset)
(present::texcache-reset)
(present:progs-reset)

(defconstant +shader-gva+ #x100000)
(defconstant +shader-cpu+ #x100000)

(gmmu-map +shader-gva+ +shader-cpu+ #x1000 0)
(write-words +shader-cpu+ '(#x11111111 #x22222222 #x33333333 #x44444444))

(let* ((h0 (mx-program-hash +shader-gva+ 4 0 0))
       (idx (present:progs-store +shader-gva+ 0 1 0 h0 +shader-gva+ 16 #x1001 0 4)))
  (check "initial progs-fast-hit-p" (present:progs-fast-hit-p idx) 1)

  (let ((cases
          (list
           (list "3d-no-wfi"
                 (lambda (on)
                   (mx-3d-method 0 (mxr :3d invalidate-shader-caches-no-wfi)
                                 (if on
                                     (mxw :3d invalidate-shader-caches-no-wfi (instruction true))
                                     (mxw :3d invalidate-shader-caches-no-wfi (instruction false)))
                                 1))
                 #xA1111111 #x1002)
           (list "3d-wfi"
                 (lambda (on)
                   (mx-3d-method 0 (mxr :3d invalidate-shader-caches)
                                 (if on
                                     (mxw :3d invalidate-shader-caches (instruction true))
                                     (mxw :3d invalidate-shader-caches (instruction false)))
                                 1))
                 #xB2222222 #x1003)
           (list "compute-no-wfi"
                 (lambda (on)
                   (mx-compute-method 0 (mxr :compute invalidate-shader-caches-no-wfi)
                                      (if on
                                          (mxw :compute invalidate-shader-caches-no-wfi (instruction true))
                                          (mxw :compute invalidate-shader-caches-no-wfi (instruction false)))
                                      1))
                 #xC3333333 #x1004)
           (list "compute-wfi"
                 (lambda (on)
                   (mx-compute-method 0 (mxr :compute invalidate-shader-caches)
                                      (if on
                                          (mxw :compute invalidate-shader-caches (instruction true))
                                          (mxw :compute invalidate-shader-caches (instruction false)))
                                      1))
                 #xD4444444 #x1005))))
    (dolist (c cases)
      (destructuring-bind (name fn new-w0 new-handle) c
        ;; 1. instruction=0 must NOT invalidate.
        (funcall fn nil)
        (check (format nil "~A instruction=0 keeps fast-hit" name)
               (present:progs-fast-hit-p idx) 1)
        ;; 2. Rewrite word 0 in guest RAM (without mx-wrote), then send instruction=1.
        (wmem-write 32 +shader-cpu+ new-w0)
        (funcall fn t)
        ;; 3. Must clear fast-hit AND reject the rewritten shader hash (no stale hit).
        (check (format nil "~A instruction=1 clears fast-hit" name)
               (present:progs-fast-hit-p idx) 0)
        (let ((h-new (mx-program-hash +shader-gva+ 4 0 0)))
          (check (format nil "~A progs-check rejects rewritten shader" name)
                 (present:progs-check idx h-new) 0)
          ;; 4. Re-store new hash and verify fast-hit recovers for the next method.
          (setq idx (present:progs-store +shader-gva+ 0 1 0 h-new +shader-gva+ 16 new-handle 0 4))
          (check (format nil "~A re-stored fast-hit" name)
                 (present:progs-fast-hit-p idx) 1)))))

  ;; Verify gmmu-map also invalidates shader cache after updating the page table.
  (gmmu-map #x101000 #x101000 #x1000 0)
  (check "gmmu-map clears fast-hit" (present:progs-fast-hit-p idx) 0))

;;; ---- Test B: mx-derive-texture per-unit TIC/TSC memoization ----

(defconstant +tic-pool+ #x200000)
(defconstant +tsc-pool+ #x201000)

(gmmu-map +tic-pool+ +tic-pool+ #x1000 0)
(gmmu-map +tsc-pool+ +tsc-pool+ #x1000 0)

(setf (reg-3d 0 set-tex-header-pool-a) 0
      (reg-3d 0 set-tex-header-pool-b) +tic-pool+
      (reg-3d 0 set-tex-header-pool-c) 3
      (reg-3d 0 set-tex-sampler-pool-a) 0
      (reg-3d 0 set-tex-sampler-pool-b) +tsc-pool+
      (reg-3d 0 set-tex-sampler-pool-c) 3
      (reg-3d 0 set-sampler-binding) (mxw :3d set-sampler-binding (v independently)))

;; TIC 0: valid 2D block-linear A8B8G8R8, width 256 (word4 low 16 bits = 255), height 128.
(write-words +tic-pool+ '(#x58D24908 #x23456000 #x600001 #x80000010 #xC000FF #x8000007F 0 #x80))
;; TIC 1: invalid header-version 7 (bits 23:21 of word 2 = #xE00000) -> mx-tex-refuse returns 0.
(write-words (+ +tic-pool+ 32) '(#x58D24908 #x23456000 #xE00001 #x80000010 #xC000FF #x8000007F 0 #x80))
;; TSC 0: valid sampler.
(write-words +tsc-pool+ '(#x700088 #x1E800E2 #xD00000 0 0 0 0 0))

(let ((gfx *mx-gfx*)
      (d0 *mx-tex-derived*))
  ;; 1. First derive populates unit 0 and increments *mx-tex-derived*.
  (let ((ok (mx-derive-texture 0 0 0)))
    (check "memo first derive ok" ok 1)
    (check "memo first derive increments count" (- *mx-tex-derived* d0) 1)
    (check "memo first derive width" (gs texture 0 width) 256))

  ;; 2. Identical TIC/TSC words hit memo without re-deriving.
  (let ((d1 *mx-tex-derived*)
        (ok (mx-derive-texture 0 0 0)))
    (check "memo hit ok" ok 1)
    (check "memo hit skips re-derive" (- *mx-tex-derived* d1) 0)
    (check "memo hit width" (gs texture 0 width) 256))

  ;; 3. Mutating TIC word 4 (width-minus-one: 255 -> 511) misses memo and re-derives.
  (wmem-write 32 (+ +tic-pool+ 16) #xC001FF)
  (let ((d2 *mx-tex-derived*)
        (ok (mx-derive-texture 0 0 0)))
    (check "memo mutated word ok" ok 1)
    (check "memo mutated word re-derives" (- *mx-tex-derived* d2) 1)
    (check "memo mutated word width" (gs texture 0 width) 512))

  ;; 4. Refused unit in between clears enable; deriving TIC 0 again restores enable and width.
  (let ((ok-bad (mx-derive-texture 0 0 1)))
    (check "memo refused unit returns 0" ok-bad 0)
    (check "memo refused unit clears enable" (gs texture 0 enable) 0))
  (let ((d3 *mx-tex-derived*)
        (ok-good (mx-derive-texture 0 0 0)))
    (check "memo after refused returns 1" ok-good 1)
    (check "memo after refused re-derives" (- *mx-tex-derived* d3) 1)
    (check "memo after refused enable" (gs texture 0 enable) 1)
    (check "memo after refused width" (gs texture 0 width) 512))

  ;; 5. External enable clear forces re-derive even with identical TIC/TSC words.
  (setf (gs texture 0 enable) 0)
  (let ((d4 *mx-tex-derived*)
        (ok-ext (mx-derive-texture 0 0 0)))
    (check "memo external enable-clear returns 1" ok-ext 1)
    (check "memo external enable-clear re-derives" (- *mx-tex-derived* d4) 1)
    (check "memo external enable-clear restores enable" (gs texture 0 enable) 1)
    (check "memo external enable-clear width" (gs texture 0 width) 512)))

;;; ---- Test C: bloom miss still invalidates progs via texcache-wrote (Must-fix 1) ----

(maxwell-reset)
(gmmu-reset)
(present::texcache-reset)
(present:progs-reset)

(gmmu-map +shader-gva+ +shader-cpu+ #x1000 0)
(gmmu-map #x300000 #x300000 #x1000 0)
(write-words +shader-cpu+ '(#x12345678 #x23456789 #x3456789A #x456789AB))

(let* ((h (mx-program-hash +shader-gva+ 4 0 0))
       (idx (present:progs-store +shader-gva+ 0 1 0 h +shader-gva+ 16 #x2001 0 4)))
  (check "bloom-miss initial progs-fast-hit-p" (present:progs-fast-hit-p idx) 1)
  (mx-tex-bloom-add #x300000 #x1000)
  (check "bloom-miss disjoint tex-bloom-hit-p" (mx-tex-bloom-hit-p +shader-gva+ 16) 0)
  ;; Simulate mx-wrote: unconditional texcache-wrote before bloom-gated texcache-mark-dirty-range.
  (present:texcache-wrote +shader-gva+ 16)
  (when (/= (mx-tex-bloom-hit-p +shader-gva+ 16) 0)
    (present:texcache-mark-dirty-range +shader-gva+ 16 gmmu-translate))
  (check "bloom-miss invalidates progs-fast-hit-p" (present:progs-fast-hit-p idx) 0))

;;; ---- Test D: gmmu-map remap dirties PA bloom so alias write marks moved texture dirty (Must-fix 2) ----

(maxwell-reset)
(gmmu-reset)
(present::texcache-reset)

(gmmu-map #x400000 #x400000 #x1000 0)
(let ((slot (present::texcache-find #x400000 1 16 16 1 1 0 0 64 #x1000)))
  (present::texcache-set-image slot 1)
  (present::texcache-uploaded slot)
  (check "moved-page initial texcache-valid" (present::texcache-valid slot) 1)
  (mx-tex-bloom-add #x400000 #x1000)
  (check "moved-page pre-remap pa-bloom-dirty" *mx-tex-pa-bloom-dirty* 0)
  ;; Remap texture GVA to a new physical page and map an alias GVA to that same physical page.
  (gmmu-map #x400000 #x410000 #x1000 0)
  (gmmu-map #x500000 #x410000 #x1000 0)
  (check "moved-page post-remap pa-bloom-dirty" *mx-tex-pa-bloom-dirty* 1)
  (check "moved-page alias bloom-hit-p" (mx-tex-bloom-hit-p #x500000 #x1000) 1)
  (present:texcache-mark-dirty-range #x500000 #x1000 gmmu-translate)
  (check "moved-page alias invalidates texcache-valid" (present::texcache-valid slot) 0)
  (check "moved-page alias dirty-lo" (present:texcache-dirty-lo slot) #x400000)
  (check "moved-page alias dirty-hi" (present:texcache-dirty-hi slot) #x401000))
