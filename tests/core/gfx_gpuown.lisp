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
                      +gpuown-cpu-wrote-cooldown+ (host-page-size))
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
    (gpuown-chk "full-512-first-owner-intact" (< (gpuown-lookup o #x200000 #x1000) +gpuown-max+))

    ;; 11. 2D pitched rectangles (PS1 1024x512 halfwords, 2048B pitch): side-by-side targets never alias
    (gpuown-configure o 11 1200 120 0)
    (gpuown-reset o)
    (let ((b1 (gpuown-begin-rect o 0 2048 640 240 11 1 500))
          (b2 (gpuown-begin-rect o 640 2048 640 240 12 2 501)))
      (declare (type u32 b1 b2))
      (gpuown-chk "rect-side-by-side-b1" (= b1 1))
      (gpuown-chk "rect-side-by-side-b2" (= b2 1))
      (gpuown-chk "rect-side-by-side-2-owners" (= (go-owners-active o) 2))
      (gpuown-chk "rect-side-by-side-bytes-saved" (= (go-bytes-saved o) (* 2 640 240)))
      (let ((s1 (gpuown-lookup-rect o (+ (* 100 2048) 100) 2048 32 16))
            (s2 (gpuown-lookup-rect o (+ (* 100 2048) 700) 2048 32 16))
            (s3 (gpuown-lookup-rect o (+ (* 100 2048) 1400) 2048 32 16)))
        (declare (type u32 s1 s2 s3))
        (gpuown-chk "rect-lookup-left" (and (< s1 +gpuown-max+) (= (aref (go-resource o) s1) 11)))
        (gpuown-chk "rect-lookup-right" (and (< s2 +gpuown-max+) (= (aref (go-resource o) s2) 12)))
        (gpuown-chk "rect-lookup-empty" (= s3 +gpuown-max+)))
      ;; Touching Target B lands ONLY Target B, leaving Target A intact and out of cooldown
      (let ((lc (gpuown-touch-rect o (+ (* 10 2048) 700) 2048 64 32 0)))
        (declare (type u32 lc))
        (gpuown-chk "rect-touch-right-only" (= lc 1))
        (gpuown-chk "rect-touch-right-res" (= (aref (go-land-resource o) 0) 12))
        (gpuown-chk "rect-touch-right-pitch" (= (aref (go-land-pitch o) 0) 2048))
        (gpuown-chk "rect-touch-right-row-bytes" (= (aref (go-land-row-bytes o) 0) 640))
        (gpuown-chk "rect-touch-right-rows" (= (aref (go-land-rows o) 0) 240))
        (gpuown-chk "rect-touch-bytes-landed" (= (go-bytes-landed o) (* 640 240)))
        (gpuown-chk "rect-left-still-owned" (< (gpuown-lookup-rect o 0 2048 640 240) +gpuown-max+))
        (gpuown-chk "rect-right-cleared" (= (gpuown-lookup-rect o 640 2048 640 240) +gpuown-max+))
        (gpuown-chk "rect-left-not-cooled" (= (gpuown-rect-cooldown-p o 0 2048 640 240) 0))
        (gpuown-chk "rect-right-cooled" (= (gpuown-rect-cooldown-p o 640 2048 640 240) 1))))

    ;; 12. 2D box subtraction: inner rectangle splits outer owner into 4 disjoint strips + inner = 5 owners
    (gpuown-reset o)
    (gpuown-begin-rect o 0 2048 640 240 21 1 600)
    (let ((saved0 (go-bytes-saved o)))
      (declare (type u64 saved0))
      (gpuown-chk "rect-split-inner" (= (gpuown-begin-rect o (+ (* 50 2048) 200) 2048 240 80 22 2 601) 1))
      (gpuown-chk "rect-split-5-owners" (= (go-owners-active o) 5))
      (gpuown-chk "rect-split-no-double-count" (= (go-bytes-saved o) (+ saved0 (* 240 80))))
      ;; Top, bottom, left, right strips belong to 21; center belongs to 22
      (let ((st (gpuown-lookup-rect o (+ (* 10 2048) 300) 2048 16 10))
            (sb (gpuown-lookup-rect o (+ (* 200 2048) 300) 2048 16 10))
            (sl (gpuown-lookup-rect o (+ (* 80 2048) 10) 2048 16 10))
            (sr (gpuown-lookup-rect o (+ (* 80 2048) 500) 2048 16 10))
            (sc (gpuown-lookup-rect o (+ (* 80 2048) 300) 2048 16 10)))
        (declare (type u32 st sb sl sr sc))
        (gpuown-chk "rect-split-top" (and (< st +gpuown-max+) (= (aref (go-resource o) st) 21)))
        (gpuown-chk "rect-split-bot" (and (< sb +gpuown-max+) (= (aref (go-resource o) sb) 21)))
        (gpuown-chk "rect-split-left" (and (< sl +gpuown-max+) (= (aref (go-resource o) sl) 21)))
        (gpuown-chk "rect-split-right" (and (< sr +gpuown-max+) (= (aref (go-resource o) sr) 21)))
        (gpuown-chk "rect-split-center" (and (< sc +gpuown-max+) (= (aref (go-resource o) sc) 22))))
      ;; Touching center lands only 22, keeping all 4 strips of 21 intact
      (gpuown-chk "rect-split-touch-center" (= (gpuown-touch-rect o (+ (* 80 2048) 300) 2048 16 10 0) 1))
      (gpuown-chk "rect-split-4-left" (= (go-owners-active o) 4)))

    ;; 13. Page-aligned go-lower-trap on gpuown-release and gpuown-invalidate (#4247)
    (gpuown-configure o 16 1200 120 4096)
    (gpuown-reset o)
    (gpuown-begin o #x300000 #x800 31 1 700)
    (gpuown-begin o #x300800 #x800 32 1 701)
    (gpuown-chk "shared-page-release-keeps-trap"
                (and (= (gpuown-release o 31) 1) (= (go-lower-trap o) 0)))
    (gpuown-begin o #x300000 #x800 31 1 702)
    (gpuown-chk "shared-page-invalidate-keeps-trap"
                (and (= (gpuown-invalidate o #x300000 #x800) 1) (= (go-lower-trap o) 0)))
    (gpuown-chk "shared-page-release-last-lowers"
                (and (= (gpuown-release o 32) 1) (= (go-lower-trap o) 1)))

    ;; 14. Large cooldown span > 1536 granules retains beginning and end (#4247: 8 MiB / 4 KiB = 2048)
    (gpuown-configure o 12 1200 120 4096)
    (gpuown-reset o)
    (gpuown-touch o #x400000 #x800000 0)
    (gpuown-chk "large-cool-start" (= (gpuown-granule-cooldown-p o #x400000 #x1000) 1))
    (gpuown-chk "large-cool-end" (= (gpuown-granule-cooldown-p o #xBFF000 #x1000) 1))

    ;; 15. Multi-page owner sharing only its tail page sets go-lower-trap = 1 on release & invalidate (#4247)
    (gpuown-configure o 16 1200 120 4096)
    (gpuown-reset o)
    (gpuown-begin o #x10000 #x1800 41 1 800)  ; pages 0x10000 & 0x11000
    (gpuown-begin o #x11800 #x800 42 1 801)   ; shares tail page 0x11000 only
    (gpuown-chk "multipage-shared-tail-release"
                (and (= (gpuown-release o 41) 1)
                     (= (go-lower-trap o) 1)
                     (= (gpuown-trapped-p o #x10000 #x1000) 0)
                     (= (gpuown-trapped-p o #x11000 #x1000) 1)))
    (gpuown-begin o #x10000 #x1800 41 1 802)
    (gpuown-chk "multipage-shared-tail-invalidate"
                (and (= (gpuown-invalidate o #x10000 #x1800) 1)
                     (= (go-lower-trap o) 1)
                     (= (gpuown-trapped-p o #x10000 #x1000) 0)
                     (= (gpuown-trapped-p o #x11000 #x1000) 1)))

    ;; 16. 2D gpuown-subtract-rect trims into 4 strips without landing, and falls back to landing on 512 overflow
    (gpuown-configure o 11 1200 120 0)
    (gpuown-reset o)
    (gpuown-begin-rect o 0 2048 640 240 51 1 900)
    (gpuown-chk "subtract-2d-no-land" (= (gpuown-subtract-rect o (+ (* 50 2048) 200) 2048 32 8 1) 0))
    (gpuown-chk "subtract-2d-4-strips" (= (go-owners-active o) 4))
    (gpuown-chk "subtract-2d-hole-clear" (= (gpuown-lookup-rect o (+ (* 50 2048) 200) 2048 32 8) +gpuown-max+))
    (gpuown-chk "subtract-2d-unwritten-kept" (< (gpuown-lookup-rect o (+ (* 10 2048) 20) 2048 16 4) +gpuown-max+))
    ;; Overflow fallback: fill +gpuown-max+ distinct owners, subtract interior of owner 0 (+3 strips > +gpuown-max+) -> lands it
    (gpuown-reset o)
    (gpuown-begin-rect o 0 2048 64 16 100 1 910)
    (let ((r 1))
      (declare (type u32 r))
      (loop while (< r +gpuown-max+) do
        (let ((col (mod r 16))
              (row (+ 16 (* (floor r 16) 4))))
          (declare (type u32 col row))
          (gpuown-begin-rect o (+ (* row 2048) (* col 64)) 2048 32 2 (+ 100 r) 1 (+ 910 r)))
        (setq r (+ r 1))))
    (gpuown-chk "subtract-overflow-max" (= (go-owners-active o) +gpuown-max+))
    (let ((lc (gpuown-subtract-rect o (+ (* 4 2048) 16) 2048 16 4 1)))
      (declare (type u32 lc))
      (gpuown-chk "subtract-overflow-falls-back-land"
                  (and (= lc 1) (= (aref (go-land-resource o) 0) 100) (= (go-owners-active o) (- +gpuown-max+ 1)))))

    ;; 17. Watch splits never crowd out owner splits in go-split-*
    (gpuown-configure o 16 1200 120 0)
    (gpuown-reset o)
    ;; Arm 400 non-overlapping watches across [0x100000, 0x290000) and 1 owner at [0x100000, 0x300000)
    (dotimes (wi 400)
      (gpuown-watch o (+ #x100000 (* (the u64 wi) #x1000)) #x800 1))
    (gpuown-begin o #x300000 #x40000 61 1 950)
    ;; Add 400 watches inside [0x400000, 0x590000) and owner 62 spanning [0x380000, 0x600000) -> split by [0x400000, 0x590000)
    (gpuown-reset o)
    (dotimes (wi 300)
      (gpuown-watch o (+ #x400000 (* (the u64 wi) #x2000)) #x1000 1))
    (gpuown-begin o #x3F0000 #x10000 62 1 951)
    (gpuown-begin o #x700000 #x10000 63 1 952)
    ;; New owner over [0x3F8000, 0x708000) overlaps 300 watches + both owners 62 & 63
    (gpuown-chk "watch-never-crowds-owner" (= (gpuown-begin o #x3F8000 #x310000 64 1 953) 1))
    (gpuown-chk "watch-crowd-owner62-kept" (< (gpuown-lookup o #x3F0000 #x1000) +gpuown-max+))
    (gpuown-chk "watch-crowd-owner63-kept" (< (gpuown-lookup o #x70C000 #x1000) +gpuown-max+))

    ;; 18. Mixed 1D/2D overlap preserves geometry (never widens 2D to 1D or drops 1D outside 2D cols)
    (gpuown-configure o 11 1200 120 0)
    (gpuown-reset o)
    ;; 2D Target A: (0,0) 640B x 10 rows at pitch 2048; Target B side-by-side at (640,0) 640B x 10 rows
    (gpuown-begin-rect o 0 2048 640 10 71 1 960)
    ;; 1D owner covering full row 4..5 [4*2048, 6*2048) trims Target A into 2D top (rows 0..3) and bottom (rows 6..9)
    (gpuown-begin o (* 4 2048) (* 2 2048) 72 1 961)
    (gpuown-chk "mixed-1d-over-2d-gap-unowned" (= (gpuown-lookup-rect o 640 2048 640 4) +gpuown-max+))
    (gpuown-chk "mixed-1d-over-2d-top-kept" (< (gpuown-lookup-rect o 0 2048 640 4) +gpuown-max+))
    (gpuown-chk "mixed-1d-over-2d-bot-kept" (< (gpuown-lookup-rect o (* 6 2048) 2048 640 4) +gpuown-max+))
    ;; 2D owner over 1D owner leaves 1D bytes outside the 2D columns intact
    (gpuown-reset o)
    (gpuown-begin o 0 (* 8 2048) 73 1 962)
    (gpuown-begin-rect o (* 2 2048) 2048 640 4 74 1 963)
    (gpuown-chk "mixed-2d-over-1d-gap-kept" (< (gpuown-lookup o (+ (* 3 2048) 1000) 64) +gpuown-max+))

    ;; 19. 2D touch-rect, release, and invalidate-rect honour go-page-size > 0 on shared host pages
    (gpuown-configure o 16 1200 120 4096)
    (gpuown-reset o)
    ;; Two 2D rects on the same 4 KiB host page 0x20000: row 0 bytes [0..512) and [512..1024)
    (gpuown-begin-rect o #x20000 2048 512 1 81 1 970)
    (gpuown-begin-rect o #x20200 2048 512 1 82 1 971)
    (gpuown-chk "2d-shared-page-release-keeps-trap"
                (and (= (gpuown-release o 81) 1) (= (go-lower-trap o) 0)))
    (gpuown-begin-rect o #x20000 2048 512 1 81 1 972)
    (gpuown-chk "2d-shared-page-touch-keeps-trap"
                (and (= (gpuown-touch-rect o #x20000 2048 512 1 0) 1) (= (go-lower-trap o) 0)))
    (gpuown-begin-rect o #x20000 2048 512 1 81 1 973)
    (gpuown-chk "2d-shared-page-invalidate-keeps-trap"
                (and (= (gpuown-invalidate-rect o #x20000 2048 512 1) 1) (= (go-lower-trap o) 0)))
    (gpuown-chk "2d-shared-page-release-last-lowers"
                (and (= (gpuown-release o 82) 1) (= (go-lower-trap o) 1)))

    ;; 20. Runtime host page size initialization and 16 KiB / 64 KiB page-size alignment
    (dotimes (k 3)
      (let ((page (ash 1 (+ 12 (* 2 k)))))
        (declare (type u64 page))
        (gpuown-configure o 16 1200 120 page)
        (gpuown-chk "align host page" (= (gpuown-page-align-start o (+ page 1)) page))
        (gpuown-chk "cross host page" (= (gpuown-page-align-size o (- page 1) 2) (* 2 page)))))
    (let ((hps (gpuown-init-host-page-size o)))
      (declare (type u64 hps))
      (gpuown-chk "host-page-size-pow2-ge-4k"
                  (and (>= hps 4096) (= (logand hps (- hps 1)) 0)))
      (gpuown-chk "host-page-size-matches-defhost"
                  (= (go-page-size o) (host-page-size))))
    (gpuown-configure o 16 1200 120 16384)
    (gpuown-reset o)
    (gpuown-begin o #x100000 #x1000 91 1 980)
    (gpuown-begin o #x102000 #x1000 92 1 981)
    (gpuown-chk "16k-shared-page-release-keeps-trap"
                (and (= (gpuown-release o 91) 1) (= (go-lower-trap o) 0)))
    (gpuown-chk "16k-shared-page-trapped-start"
                (= (gpuown-trapped-p o #x100000 16384) 1))
    (gpuown-chk "16k-shared-page-release-last-lowers"
                (and (= (gpuown-release o 92) 1) (= (go-lower-trap o) 1)))
    (gpuown-configure o 16 1200 120 65536)
    (gpuown-reset o)
    (gpuown-begin o #x200000 #x1000 93 1 982)
    (gpuown-chk "64k-tail-fault-lands-owner"
                (and (= (gpuown-touch o #x20F000 1 0) 1)
                     (= (aref (go-land-resource o) 0) 93)
                     (= (go-lower-trap o) 1))))

  (host-write-string "core_gfx_gpuown: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-gpuown))

(main)
