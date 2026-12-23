;;;; gfx_gpuown.lisp - unit tests for src/core/gfx/gpuown.lisp (GPU-resident ownership state machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun gpuown-chk (name ok)
  (declare (type string name))
  (unless ok
    (host-write-string "FAIL: ")
    (host-write-string name)
    (host-newline))
  nil)

(defun test-gpuown ()
  (let ((o *gpuown*))
    (declare (type gpuown o))
    (gpuown-reset o)

    ;; 1. Watch arming + idempotency
    (let ((w1 (gpuown-watch o #x10000 #x4000 11))
          (w2 (gpuown-watch o #x10000 #x4000 11)))
      (declare (type u32 w1 w2))
      (gpuown-chk "watch-arm" (= w1 1))
      (gpuown-chk "watch-idempotent" (= w2 0))
      (gpuown-chk "watch-trapped" (= (gpuown-trapped-p o #x11000 #x1000) 1))
      (gpuown-chk "watch-lookup-skips" (= (gpuown-lookup o #x11000 #x1000) +gpuown-max+)))

    ;; 2. gpuown-begin replaces overlapping watches and makes lookup succeed
    (let ((b1 (gpuown-begin o #x11000 #x2000 42 7 100)))
      (declare (type u32 b1))
      (gpuown-chk "begin-arms" (= b1 1))
      (let ((slot (gpuown-lookup o #x11000 #x1000)))
        (declare (type u32 slot))
        (gpuown-chk "lookup-hits-owner" (< slot +gpuown-max+))
        (gpuown-chk "lookup-res" (= (aref (go-resource o) slot) 42))
        (gpuown-chk "lookup-gen" (= (aref (go-gen o) slot) 100)))
      ;; Prefix & suffix watches remain outside [0x11000, 0x13000)
      (gpuown-chk "prefix-watch-trapped" (= (gpuown-trapped-p o #x10000 #x1000) 1))
      (gpuown-chk "prefix-watch-not-owner" (= (gpuown-lookup o #x10000 #x1000) +gpuown-max+))
      (gpuown-chk "suffix-watch-trapped" (= (gpuown-trapped-p o #x13000 #x1000) 1)))

    ;; 3. Gap-only watch insertion never clobbers an active owner
    (let ((w3 (gpuown-watch o #x10000 #x6000 12)))
      (declare (type u32 w3))
      (gpuown-chk "watch-gap-only-arms-tail" (= w3 1))
      (let ((slot (gpuown-lookup o #x11000 #x2000)))
        (declare (type u32 slot))
        (gpuown-chk "owner-preserved" (and (< slot +gpuown-max+) (= (aref (go-resource o) slot) 42))))
      (gpuown-chk "tail-watch-trapped" (= (gpuown-trapped-p o #x14000 #x2000) 1)))

    ;; 4. gpuown-touch lands overlapping entries, sets lower-trap=1, and arms 1200-present cpu-asked cooldown
    (let ((lc (gpuown-touch o #x11000 #x2000 0)))
      (declare (type u32 lc))
      (gpuown-chk "touch-land-count" (= lc 1))
      (gpuown-chk "touch-land-res" (= (aref (go-land-resource o) 0) 42))
      (gpuown-chk "touch-lower-trap" (= (go-lower-trap o) 1))
      (gpuown-chk "touch-untrapped-after" (= (gpuown-trapped-p o #x11000 #x2000) 0))
      (gpuown-chk "touch-cooldown-blocks-watch" (= (gpuown-watch o #x11000 #x2000 13) 0))
      (gpuown-chk "touch-counters" (and (= (go-cpu-traps o) 1) (= (go-lands o) 1) (= (go-bytes-landed o) #x2000))))

    ;; 5. Cooldown stays active at +1199 presents and expires at +1200 presents
    (dotimes (i 1199) (gpuown-advance-present o))
    (gpuown-chk "cooldown-still-active-1199" (= (gpuown-granule-cooldown-p o #x11000 #x2000) 1))
    (gpuown-chk "watch-still-blocked-1199" (= (gpuown-watch o #x11000 #x2000 13) 0))
    (gpuown-advance-present o)
    (gpuown-chk "cooldown-expired-1200" (= (gpuown-granule-cooldown-p o #x11000 #x2000) 0))
    (gpuown-chk "watch-allowed-1200" (= (gpuown-watch o #x11000 #x2000 13) 1))

    ;; 6. Write touch sets cpu-wrote cooldown on a fresh granule (#x80000)
    (gpuown-begin o #x80000 #x2000 77 3 200)
    (let ((lc (gpuown-touch o #x80000 #x1000 1)))
      (declare (type u32 lc))
      (gpuown-chk "write-touch-lands" (= lc 1))
      (gpuown-chk "write-cooldown-active" (= (gpuown-granule-cooldown-p o #x80000 #x1000) 1)))

    ;; 7. gpuown-release drops owner by resource id and signals lower-trap
    (gpuown-begin o #x40000 #x4000 99 5 300)
    (let ((rel (gpuown-release o 99)))
      (declare (type u32 rel))
      (gpuown-chk "release-count" (= rel 1))
      (gpuown-chk "release-lower-trap" (= (go-lower-trap o) 1))
      (gpuown-chk "release-untrapped" (= (gpuown-trapped-p o #x40000 #x4000) 0))
      (gpuown-chk "owners-active-zero" (= (go-owners-active o) 0)))

    ;; 8. gpuown-invalidate drops overlapping owners & watches on unmap
    (gpuown-begin o #x60000 #x2000 101 1 400)
    (gpuown-watch o #x62000 #x2000 2)
    (let ((inv (gpuown-invalidate o #x60000 #x4000)))
      (declare (type u32 inv))
      (gpuown-chk "invalidate-count" (= inv 2))
      (gpuown-chk "invalidate-lower-trap" (= (go-lower-trap o) 1))
      (gpuown-chk "invalidate-untrapped" (= (gpuown-trapped-p o #x60000 #x4000) 0))))

  (host-write-string "core_gfx_gpuown: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-gpuown))

(main)
