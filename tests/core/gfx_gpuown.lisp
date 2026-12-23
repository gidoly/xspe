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
    (gpuown-configure o +gpuown-granule-shift+ +gpuown-cpu-asked-cooldown+
                      +gpuown-cpu-wrote-cooldown+ +gpuown-default-page-size+)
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
      (gpuown-chk "suffix-watch-trapped" (= (gpuown-trapped-p o #x13000 #x1000) 1))
      ;; Splitting an existing owner does NOT double-count surviving bytes in go-bytes-saved
      (let ((saved-before (go-bytes-saved o)))
        (declare (type u64 saved-before))
        (gpuown-begin o #x11800 #x800 43 8 101)
        (gpuown-chk "split-bytes-saved-once" (= (go-bytes-saved o) (+ saved-before #x800)))))

    ;; 3. Gap-only watch insertion never clobbers an active owner
    (let ((w3 (gpuown-watch o #x10000 #x6000 12)))
      (declare (type u32 w3))
      (gpuown-chk "watch-gap-only-arms-tail" (= w3 1))
      (let ((slot (gpuown-lookup o #x11000 #x800)))
        (declare (type u32 slot))
        (gpuown-chk "owner-preserved" (and (< slot +gpuown-max+) (= (aref (go-resource o) slot) 42))))
      (gpuown-chk "tail-watch-trapped" (= (gpuown-trapped-p o #x14000 #x2000) 1)))

    ;; 4. gpuown-touch on watch only does NOT increment go-lands or go-bytes-landed
    (let ((lc-w (gpuown-touch o #x14000 #x1000 0)))
      (declare (type u32 lc-w))
      (gpuown-chk "watch-touch-removes" (= lc-w 1))
      (gpuown-chk "watch-touch-no-land-count" (and (= (go-lands o) 0) (= (go-bytes-landed o) 0))))

    ;; 5. gpuown-touch lands overlapping owners, sets lower-trap=1, and arms 1200-present cpu-asked cooldown
    (let ((lc (gpuown-touch o #x11000 #x2000 0)))
      (declare (type u32 lc))
      (gpuown-chk "touch-land-count" (= lc 3))
      (gpuown-chk "touch-lower-trap" (= (go-lower-trap o) 1))
      (gpuown-chk "touch-untrapped-after" (= (gpuown-trapped-p o #x11000 #x2000) 0))
      (gpuown-chk "touch-cooldown-blocks-watch" (= (gpuown-watch o #x11000 #x2000 13) 0))
      (gpuown-chk "touch-counters" (and (= (go-lands o) 3) (= (go-bytes-landed o) #x2000))))

    ;; 6. Write touch expires at +120 presents while read touch stays active until +1200 presents
    (gpuown-begin o #x80000 #x2000 77 3 200)
    (let ((lc (gpuown-touch o #x80000 #x1000 1)))
      (declare (type u32 lc))
      (gpuown-chk "write-touch-lands" (= lc 1))
      (gpuown-chk "write-cooldown-active" (= (gpuown-granule-cooldown-p o #x80000 #x1000) 1)))
    (dotimes (i 119) (gpuown-advance-present o))
    (gpuown-chk "write-cooldown-still-active-119" (= (gpuown-granule-cooldown-p o #x80000 #x1000) 1))
    (gpuown-advance-present o)
    (gpuown-chk "write-cooldown-expired-120" (= (gpuown-granule-cooldown-p o #x80000 #x1000) 0))
    ;; Meanwhile read touch on #x11000 is still active at +120 and +1199, expires at +1200
    (gpuown-chk "read-cooldown-still-active-120" (= (gpuown-granule-cooldown-p o #x11000 #x2000) 1))
    (dotimes (i 1079) (gpuown-advance-present o))
    (gpuown-chk "read-cooldown-still-active-1199" (= (gpuown-granule-cooldown-p o #x11000 #x2000) 1))
    (gpuown-chk "watch-still-blocked-1199" (= (gpuown-watch o #x11000 #x2000 13) 0))
    (gpuown-advance-present o)
    (gpuown-chk "read-cooldown-expired-1200" (= (gpuown-granule-cooldown-p o #x11000 #x2000) 0))
    (gpuown-chk "watch-allowed-1200" (= (gpuown-watch o #x11000 #x2000 13) 1))

    ;; 7. Host-page tail fault: owner [0x100000, 0x100100), fault at 0x100800 size 4 lands owner & sets lower-trap=1
    (gpuown-begin o #x100000 #x100 88 4 250)
    (let ((lc (gpuown-touch o #x100800 4 0)))
      (declare (type u32 lc))
      (gpuown-chk "tail-page-fault-lands" (= lc 1))
      (gpuown-chk "tail-page-fault-res" (= (aref (go-land-resource o) 0) 88))
      (gpuown-chk "tail-page-fault-lower-trap" (= (go-lower-trap o) 1))
      (gpuown-chk "tail-page-fault-cleared" (= (gpuown-lookup o #x100000 #x100) +gpuown-max+)))

    ;; 8. gpuown-release drops owner by resource id and signals lower-trap
    (gpuown-begin o #x40000 #x4000 99 5 300)
    (let ((rel (gpuown-release o 99)))
      (declare (type u32 rel))
      (gpuown-chk "release-count" (= rel 1))
      (gpuown-chk "release-lower-trap" (= (go-lower-trap o) 1))
      (gpuown-chk "release-untrapped" (= (gpuown-trapped-p o #x40000 #x4000) 0)))

    ;; 9. gpuown-invalidate drops overlapping owners & watches on unmap
    (gpuown-begin o #x60000 #x2000 101 1 400)
    (gpuown-watch o #x62000 #x2000 2)
    (let ((inv (gpuown-invalidate o #x60000 #x4000)))
      (declare (type u32 inv))
      (gpuown-chk "invalidate-count" (= inv 2))
      (gpuown-chk "invalidate-lower-trap" (= (go-lower-trap o) 1))
      (gpuown-chk "invalidate-untrapped" (= (gpuown-trapped-p o #x60000 #x4000) 0)))

    ;; 10. 512 active owners full: never silently evicts any owner; gpuown-begin returns 0 cleanly
    (gpuown-reset o)
    (dotimes (k +gpuown-max+)
      (let ((base (+ #x200000 (* k #x10000))))
        (declare (type u64 base))
        (gpuown-chk "fill-512" (= (gpuown-begin o base #x1000 (+ k 1) 1 (+ k 1)) 1))))
    (gpuown-chk "full-512-owners-active" (= (go-owners-active o) +gpuown-max+))
    (gpuown-chk "full-512-begin-refuses" (= (gpuown-begin o #x9000000 #x1000 999 1 999) 0))
    (gpuown-chk "full-512-still-512" (= (go-owners-active o) +gpuown-max+))
    (gpuown-chk "full-512-first-owner-intact" (< (gpuown-lookup o #x200000 #x1000) +gpuown-max+)))

  (host-write-string "core_gfx_gpuown: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-gpuown))

(main)
